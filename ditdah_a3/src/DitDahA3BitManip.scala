// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

class BitManipEvalOut extends Bundle:
  val valid   = Aligned(Bool())
  val usesRs2 = Aligned(Bool())
  val result  = Aligned(UInt(64))

class DitDahA3BitManipIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock       = Flipped(Clock())
  val reset       = Flipped(Reset())
  val instruction = Flipped(UInt(32))
  val op1         = Flipped(UInt(64))
  val op2         = Flipped(UInt(64))
  val valid       = Aligned(Bool())
  val usesRs2     = Aligned(Bool())
  val result      = Aligned(UInt(64))

@generator
object DitDahA3BitManip
    extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3BitManipIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3BitManip"

  private def regEnc(name: String, opcode: Int, fn3: Int, fn7: Int): (String, Long, Long) =
    (name, 0xfe00707fL, (fn7.toLong << 25) | (fn3.toLong << 12) | opcode.toLong)

  private def unaryEnc(name: String, opcode: Int, fn3: Int, imm12: Int): (String, Long, Long) =
    (name, 0xfff0707fL, (imm12.toLong << 20) | (fn3.toLong << 12) | opcode.toLong)

  private def shiftEnc(name: String, opcode: Int, fn3: Int, fn6: Int): (String, Long, Long) =
    (name, 0xfc00707fL, (fn6.toLong << 26) | (fn3.toLong << 12) | opcode.toLong)

  val zbaEncodings: Seq[(String, Long, Long)] =
    (for uw <- Seq(false, true); amount <- 1 to 3 yield
      regEnc(s"sh${amount}add${if uw then ".uw" else ""}", if uw then 0x3b else 0x33, amount * 2, 0x10)) ++
      Seq(regEnc("add.uw", 0x3b, 0, 0x04), shiftEnc("slli.uw", 0x1b, 1, 0x02))

  val zbbEncodings: Seq[(String, Long, Long)] =
    Seq(regEnc("andn", 0x33, 7, 0x20), regEnc("orn", 0x33, 6, 0x20), regEnc("xnor", 0x33, 4, 0x20)) ++
      (for w <- Seq(false, true); (name, off) <- Seq("clz" -> 0, "ctz" -> 1, "cpop" -> 2) yield
        unaryEnc(name + (if w then "w" else ""), if w then 0x1b else 0x13, 1, 0x600 + off)) ++
      Seq("min", "minu", "max", "maxu").zipWithIndex.map((name, i) => regEnc(name, 0x33, 4 + i, 0x05)) ++
      Seq(unaryEnc("sext.b", 0x13, 1, 0x604), unaryEnc("sext.h", 0x13, 1, 0x605), unaryEnc("zext.h", 0x3b, 4, 0x080)) ++
      (for w <- Seq(false, true); (name, fn3) <- Seq("rol" -> 1, "ror" -> 5) yield
        regEnc(name + (if w then "w" else ""), if w then 0x3b else 0x33, fn3, 0x30)) ++
      Seq(
        shiftEnc("rori", 0x13, 5, 0x18),
        regEnc("roriw", 0x1b, 5, 0x30),
        unaryEnc("orc.b", 0x13, 5, 0x287),
        unaryEnc("rev8", 0x13, 5, 0x6b8)
      )

  val zbsEncodings: Seq[(String, Long, Long)] =
    for imm <- Seq(false, true); (name, fn7, fn3) <- Seq(("bclr", 0x24, 1), ("bext", 0x24, 5), ("binv", 0x34, 1), ("bset", 0x14, 1)) yield
      if imm then shiftEnc(name + "i", 0x13, fn3, fn7 / 2) else regEnc(name, 0x33, fn3, fn7)

  val zbcEncodings: Seq[(String, Long, Long)] =
    Seq(regEnc("clmul", 0x33, 1, 0x05), regEnc("clmulr", 0x33, 2, 0x05), regEnc("clmulh", 0x33, 3, 0x05))

  val zicondEncodings: Seq[(String, Long, Long)] =
    Seq(regEnc("czero.eqz", 0x33, 5, 0x07), regEnc("czero.nez", 0x33, 7, 0x07))

  def enabledEncodings(p: DitDahA3Parameter): Seq[(String, Long, Long)] =
    (if p.enableBitManip then zbaEncodings ++ zbbEncodings ++ zbsEncodings else Seq.empty) ++
      (if p.enableZbc then zbcEncodings else Seq.empty) ++
      (if p.enableZicond then zicondEncodings else Seq.empty)

  private def xorTree(xs: Seq[Referable[Bits]])(using Arena, Context, Block, InstanceContext): Referable[Bits] =
    var cur = xs
    while cur.size > 1 do
      cur = cur.grouped(2).map(g => if g.size == 2 then g(0) ^ g(1) else g(0)).toSeq
    cur.head

  private def orTree(xs: Seq[Referable[Bits]])(using Arena, Context, Block, InstanceContext): Referable[Bits] =
    if xs.isEmpty then 0.B(64)
    else
      var cur = xs
      while cur.size > 1 do
        cur = cur.grouped(2).map(g => if g.size == 2 then g(0) | g(1) else g(0)).toSeq
      cur.head

  def eval(
    parameter: DitDahA3Parameter,
    instruction: Referable[UInt],
    op1: Referable[UInt],
    op2: Referable[UInt]
  )(using Arena, Context, Block, InstanceContext): Referable[BitManipEvalOut] =
    val insn   = instruction.asBits
    val opcode = insn.bits(6, 0)
    val shamt6 = insn.bits(25, 20).asUInt
    val shamt5 = insn.bits(24, 20).asUInt
    val a      = op1.asBits
    val b      = op2.asBits
    val encMap = enabledEncodings(parameter).map { (name, mask, value) => name -> (mask, value) }.toMap

    def hit(name: String)(using Block): Referable[Bool] =
      encMap.get(name) match
        case None                => false.B
        case Some((mask, value)) => (insn & BigInt(mask).B(32)) === BigInt(value).B(32)

    val hAddUw    = hit("add.uw")
    val hSh1Add   = hit("sh1add")
    val hSh2Add   = hit("sh2add")
    val hSh3Add   = hit("sh3add")
    val hSh1AddUw = hit("sh1add.uw")
    val hSh2AddUw = hit("sh2add.uw")
    val hSh3AddUw = hit("sh3add.uw")
    val hSlliUw   = hit("slli.uw")

    val hAndn  = hit("andn")
    val hOrn   = hit("orn")
    val hXnor  = hit("xnor")
    val hClz   = hit("clz")
    val hClzw  = hit("clzw")
    val hCtz   = hit("ctz")
    val hCtzw  = hit("ctzw")
    val hCpop  = hit("cpop")
    val hCpopw = hit("cpopw")
    val hMax   = hit("max")
    val hMaxu  = hit("maxu")
    val hMin   = hit("min")
    val hMinu  = hit("minu")
    val hSextB = hit("sext.b")
    val hSextH = hit("sext.h")
    val hZextH = hit("zext.h")
    val hRol   = hit("rol")
    val hRolw  = hit("rolw")
    val hRor   = hit("ror")
    val hRori  = hit("rori")
    val hRoriw = hit("roriw")
    val hRorw  = hit("rorw")
    val hOrcB  = hit("orc.b")
    val hRev8  = hit("rev8")

    val hBclr  = hit("bclr")
    val hBclri = hit("bclri")
    val hBext  = hit("bext")
    val hBexti = hit("bexti")
    val hBinv  = hit("binv")
    val hBinvi = hit("binvi")
    val hBset  = hit("bset")
    val hBseti = hit("bseti")

    val hClmul  = hit("clmul")
    val hClmulr = hit("clmulr")
    val hClmulh = hit("clmulh")

    val hCzeroEqz = hit("czero.eqz")
    val hCzeroNez = hit("czero.nez")

    val allHits = Seq[Referable[Bool]](
      hAddUw, hSh1Add, hSh2Add, hSh3Add, hSh1AddUw, hSh2AddUw, hSh3AddUw, hSlliUw,
      hAndn, hOrn, hXnor, hClz, hClzw, hCtz, hCtzw, hCpop, hCpopw,
      hMax, hMaxu, hMin, hMinu, hSextB, hSextH, hZextH,
      hRol, hRolw, hRor, hRori, hRoriw, hRorw, hOrcB, hRev8,
      hBclr, hBclri, hBext, hBexti, hBinv, hBinvi, hBset, hBseti,
      hClmul, hClmulr, hClmulh,
      hCzeroEqz, hCzeroNez
    )
    val anyHit  = allHits.reduce(_ | _)
    val usesRs2 = anyHit & ((opcode === 0x33.B(7)) | (opcode === 0x3b.B(7))) & !hZextH

    val choices = scala.collection.mutable.ArrayBuffer.empty[Referable[Bits]]
    def pick(cond: Referable[Bool], v: Referable[UInt])(using Block): Unit =
      choices += cond.?(v.asBits, 0.B(64))

    if parameter.enableBitManip then
      // Zba: address generation.
      val a32u     = (0.B(32) ## a.bits(31, 0)).asUInt
      val zbaUw    = hAddUw | hSh1AddUw | hSh2AddUw | hSh3AddUw
      val zbaSh1   = hSh1Add | hSh1AddUw
      val zbaSh2   = hSh2Add | hSh2AddUw
      val zbaSh3   = hSh3Add | hSh3AddUw
      val zbaAdd   = hAddUw | zbaSh1 | zbaSh2 | zbaSh3
      val zbaSrc   = zbaUw.?(a32u, op1)
      val zbaShift = zbaSh1.?(
        (zbaSrc.asBits.bits(62, 0) ## 0.B(1)).asUInt,
        zbaSh2.?(
          (zbaSrc.asBits.bits(61, 0) ## 0.B(2)).asUInt,
          zbaSh3.?((zbaSrc.asBits.bits(60, 0) ## 0.B(3)).asUInt, zbaSrc)
        )
      )
      pick(zbaAdd, (zbaShift + op2).asBits.bits(63, 0).asUInt)
      pick(hSlliUw, (a32u << shamt6).asBits.bits(63, 0).asUInt)

      // Zbb: logical with negate.
      pick(hAndn, (a & ~b).asUInt)
      pick(hOrn, (a | ~b).asUInt)
      pick(hXnor, (~(a ^ b)).asUInt)

      // Zbb: parallel reduction tree for CLZ / CTZ / CPOP (32-bit and 64-bit).
      case class Counts(zero: Referable[Bool], leading: Referable[Bits], trailing: Referable[Bits], pop: Referable[Bits])
      def combine(lo: Counts, hi: Counts)(using Block): Counts =
        val sum = (0.B(1) ## lo.pop).asUInt + (0.B(1) ## hi.pop).asUInt
        Counts(
          lo.zero & hi.zero,
          hi.zero.asBits ## hi.zero.?(lo.leading, hi.leading),
          lo.zero.asBits ## lo.zero.?(hi.trailing, lo.trailing),
          sum.asBits.bits(lo.pop.width, 0)
        )
      def pairs(xs: Seq[Counts])(using Block): Seq[Counts] =
        xs.grouped(2).map(g => combine(g(0), g(1))).toSeq
      val bitPairs = (0 until 32).map { i =>
        val lo = a.bit(2 * i)
        val hi = a.bit(2 * i + 1)
        Counts(!lo & !hi, (!hi).asBits, (!lo).asBits, (lo & hi).asBits ## (lo ^ hi).asBits)
      }
      val bytes = pairs(pairs(bitPairs))
      val words = pairs(pairs(bytes))
      val full  = combine(words.head, words.last)

      def countTriplet(c: Counts, padBits: Int)(using Block): (Referable[UInt], Referable[UInt], Referable[UInt]) =
        val clzV  = (0.B(padBits) ## c.zero.asBits ## c.zero.?(0.B(c.leading.width), c.leading)).asUInt
        val ctzV  = (0.B(padBits) ## c.zero.asBits ## c.zero.?(0.B(c.trailing.width), c.trailing)).asUInt
        val cpopV = (0.B(padBits) ## c.pop).asUInt
        (clzV, ctzV, cpopV)

      val (clz64, ctz64, cpop64) = countTriplet(full, 57)
      val (clz32, ctz32, cpop32) = countTriplet(words.head, 58)
      pick(hClz, clz64)
      pick(hCtz, ctz64)
      pick(hCpop, cpop64)
      pick(hClzw, clz32)
      pick(hCtzw, ctz32)
      pick(hCpopw, cpop32)

      // Zbb: signed / unsigned min and max.
      val sLt = a.asSInt < b.asSInt
      val uLt = op1 < op2
      pick(hMin, sLt.?(op1, op2))
      pick(hMax, sLt.?(op2, op1))
      pick(hMinu, uLt.?(op1, op2))
      pick(hMaxu, uLt.?(op2, op1))

      // Zbb: sign/zero extension and bytewise ops.
      pick(hSextB, (a.bit(7).?(BigInt("ffffffffffffff", 16).B(56), 0.B(56)) ## a.bits(7, 0)).asUInt)
      pick(hSextH, (a.bit(15).?(BigInt("ffffffffffff", 16).B(48), 0.B(48)) ## a.bits(15, 0)).asUInt)
      pick(hZextH, (0.B(48) ## a.bits(15, 0)).asUInt)
      pick(hOrcB, (0 until 8).reverse.map[Referable[Bits]](i => (a.bits(i * 8 + 7, i * 8) =/= 0.B(8)).?(255.B(8), 0.B(8))).reduce(_ ## _).asUInt)
      pick(hRev8, (0 until 8).map[Referable[Bits]](i => a.bits(i * 8 + 7, i * 8)).reduce(_ ## _).asUInt)

      // Zbb: 64-bit and 32-bit barrel rotators.
      val rotAmt6  = hRori.?(shamt6, b.bits(5, 0).asUInt)
      val invAmt6  = (0.U(6) - rotAmt6).asBits.bits(5, 0).asUInt
      val rorAmt6  = hRol.?(invAmt6, rotAmt6)
      val rorInv6  = (0.U(6) - rorAmt6).asBits.bits(5, 0).asUInt
      val rot64Val = ((op1 >> rorAmt6).asBits.bits(63, 0) | (op1 << rorInv6).asBits.bits(63, 0)).asUInt
      pick(hRol | hRor | hRori, rot64Val)

      val rotAmt5  = hRoriw.?(shamt5, b.bits(4, 0).asUInt)
      val invAmt5  = (0.U(5) - rotAmt5).asBits.bits(4, 0).asUInt
      val rorAmt5  = hRolw.?(invAmt5, rotAmt5)
      val rorInv5  = (0.U(5) - rorAmt5).asBits.bits(4, 0).asUInt
      val a32Only  = a.bits(31, 0).asUInt
      val rot32Raw = (a32Only >> rorAmt5).asBits.bits(31, 0) | (a32Only << rorInv5).asBits.bits(31, 0)
      val rot32Val = (rot32Raw.bit(31).?(BigInt("ffffffff", 16).B(32), 0.B(32)) ## rot32Raw).asUInt
      pick(hRolw | hRorw | hRoriw, rot32Val)

      // Zbs: single-bit operations.
      val zbsImm  = hBclri | hBexti | hBinvi | hBseti
      val bitIdx  = zbsImm.?(shamt6, b.bits(5, 0).asUInt)
      val bitMask = (1.U(64) << bitIdx).asBits.bits(63, 0)
      pick(hBclr | hBclri, (a & ~bitMask).asUInt)
      pick(hBset | hBseti, (a | bitMask).asUInt)
      pick(hBinv | hBinvi, (a ^ bitMask).asUInt)
      pick(hBext | hBexti, (0.B(63) ## (op1 >> bitIdx).asBits.bit(0).asBits).asUInt)

    if parameter.enableZbc then
      val clmulProd = (0 until 127).map { k =>
        val lo = math.max(0, k - 63)
        val hi = math.min(63, k)
        xorTree((lo to hi).map(i => (a.bit(i) & b.bit(k - i)).asBits))
      }.reverse.reduce(_ ## _)
      pick(hClmul, clmulProd.bits(63, 0).asUInt)
      pick(hClmulr, clmulProd.bits(126, 63).asUInt)
      pick(hClmulh, (0.B(1) ## clmulProd.bits(126, 64)).asUInt)

    if parameter.enableZicond then
      val bZero = op2 === 0.U(64)
      pick(hCzeroEqz, bZero.?(0.U(64), op1))
      pick(hCzeroNez, bZero.?(op1, 0.U(64)))

    val out = Wire(new BitManipEvalOut)
    out.valid   := anyHit
    out.usesRs2 := usesRs2
    out.result  := orTree(choices.toSeq).asUInt
    out

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3BitManipIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val evalOut = eval(parameter, io.instruction, io.op1, io.op2)
    io.valid   := evalOut.valid
    io.usesRs2 := evalOut.usesRs2
    io.result  := evalOut.result

    // Embedded Formal SVA Layers (Safety / Cover).
    val insn   = io.instruction.asBits
    val a      = io.op1.asBits
    val b      = io.op2.asBits
    val encMap = enabledEncodings(parameter).map { (name, mask, value) => name -> (mask, value) }.toMap
    def hit(name: String)(using Block): Referable[Bool] =
      encMap.get(name) match
        case None                => false.B
        case Some((mask, value)) => (insn & BigInt(mask).B(32)) === BigInt(value).B(32)

    DitDahA3Formal.safety(parameter) {
      val hitVec = enabledEncodings(parameter).map { case (_, mask, value) =>
        (insn & BigInt(mask).B(32)) === BigInt(value).B(32)
      }
      if hitVec.nonEmpty then
        val hitSum = hitVec.map(h => (0.B(5) ## h.asBits).asUInt).reduce((x, y) => (x + y).asBits.bits(5, 0).asUInt)
        DitDahA3Formal.assertActive(hitSum <= 1.U(6), "bm_encodings_onehot0")
      DitDahA3Formal.assertActive(io.valid | (io.result === 0.U(64)), "bm_result_zero_when_inactive")
      DitDahA3Formal.assertActive(!io.usesRs2 | io.valid, "bm_uses_rs2_implies_valid")

      if parameter.enableBitManip then
        val isAddUw = hit("add.uw")
        val isClz   = hit("clz")
        val isCtz   = hit("ctz")
        val isCpop  = hit("cpop")
        val isClzw  = hit("clzw")
        val isCtzw  = hit("ctzw")
        val isCpopw = hit("cpopw")
        val isMin   = hit("min")
        val isMax   = hit("max")
        val isMinu  = hit("minu")
        val isMaxu  = hit("maxu")
        val isSextB = hit("sext.b")
        val isSextH = hit("sext.h")
        val isZextH = hit("zext.h")
        val isRolw  = hit("rolw")
        val isRorw  = hit("rorw")
        val isRoriw = hit("roriw")
        val isOrcB  = hit("orc.b")
        val isRev8  = hit("rev8")
        val isBclr  = hit("bclr") | hit("bclri")
        val isBset  = hit("bset") | hit("bseti")
        val isBext  = hit("bext") | hit("bexti")
        val zbsImm  = hit("bclri") | hit("bexti") | hit("binvi") | hit("bseti")
        val bitIdx  = zbsImm.?(insn.bits(25, 20).asUInt, b.bits(5, 0).asUInt)
        val bitMask = (1.U(64) << bitIdx).asBits.bits(63, 0)

        DitDahA3Formal.assertActive(!(isAddUw & (io.op2 === 0.U(64))) | (io.result.asBits.bits(63, 32) === 0.B(32)), "bm_add_uw_zero_rs2")
        DitDahA3Formal.assertActive(!isClz | (io.result <= 64.U(64)), "bm_clz_range")
        DitDahA3Formal.assertActive(!isCtz | (io.result <= 64.U(64)), "bm_ctz_range")
        DitDahA3Formal.assertActive(!isCpop | (io.result <= 64.U(64)), "bm_cpop_range")
        DitDahA3Formal.assertActive(!isClzw | (io.result <= 32.U(64)), "bm_clzw_range")
        DitDahA3Formal.assertActive(!isCtzw | (io.result <= 32.U(64)), "bm_ctzw_range")
        DitDahA3Formal.assertActive(!isCpopw | (io.result <= 32.U(64)), "bm_cpopw_range")
        DitDahA3Formal.assertActive(!(isClz & (io.op1 === 0.U(64))) | (io.result === 64.U(64)), "bm_clz_zero")
        DitDahA3Formal.assertActive(!(isCtz & (io.op1 === 0.U(64))) | (io.result === 64.U(64)), "bm_ctz_zero")
        DitDahA3Formal.assertActive(!(isCpop & (io.op1 === 0.U(64))) | (io.result === 0.U(64)), "bm_cpop_zero")
        DitDahA3Formal.assertActive(
          !(isCpop & (io.op1 === BigInt("ffffffffffffffff", 16).U(64))) | (io.result === 64.U(64)),
          "bm_cpop_all_ones"
        )
        DitDahA3Formal.assertActive(!(isClz & a.bit(63)) | (io.result === 0.U(64)), "bm_clz_msb_set")
        DitDahA3Formal.assertActive(!(isCtz & a.bit(0)) | (io.result === 0.U(64)), "bm_ctz_lsb_set")
        DitDahA3Formal.assertActive(!isMin | ((io.result.asBits.asSInt <= a.asSInt) & (io.result.asBits.asSInt <= b.asSInt)), "bm_min_bound")
        DitDahA3Formal.assertActive(!isMax | ((io.result.asBits.asSInt >= a.asSInt) & (io.result.asBits.asSInt >= b.asSInt)), "bm_max_bound")
        DitDahA3Formal.assertActive(!isMinu | ((io.result <= io.op1) & (io.result <= io.op2)), "bm_minu_bound")
        DitDahA3Formal.assertActive(!isMaxu | ((io.result >= io.op1) & (io.result >= io.op2)), "bm_maxu_bound")
        val sextBRef = (a.bit(7).?(BigInt("ffffffffffffff", 16).B(56), 0.B(56)) ## a.bits(7, 0)).asUInt
        val sextHRef = (a.bit(15).?(BigInt("ffffffffffff", 16).B(48), 0.B(48)) ## a.bits(15, 0)).asUInt
        val zextHRef = (0.B(48) ## a.bits(15, 0)).asUInt
        val orcBRef  = (0 until 8).reverse.map[Referable[Bits]](i => (a.bits(i * 8 + 7, i * 8) =/= 0.B(8)).?(255.B(8), 0.B(8))).reduce(_ ## _).asUInt
        val rev8Ref  = (0 until 8).map[Referable[Bits]](i => a.bits(i * 8 + 7, i * 8)).reduce(_ ## _).asUInt
        DitDahA3Formal.assertActive(!isSextB | (io.result === sextBRef), "bm_sext_b_exact")
        DitDahA3Formal.assertActive(!isSextH | (io.result === sextHRef), "bm_sext_h_exact")
        DitDahA3Formal.assertActive(!isZextH | (io.result === zextHRef), "bm_zext_h_exact")
        DitDahA3Formal.assertActive(!isOrcB | (io.result === orcBRef), "bm_orc_b_exact")
        DitDahA3Formal.assertActive(!isRev8 | (io.result === rev8Ref), "bm_rev8_exact")
        DitDahA3Formal.assertActive(
          !(isRolw | isRorw | isRoriw) |
            (io.result.asBits.bits(63, 32) === io.result.asBits.bit(31).?(BigInt("ffffffff", 16).B(32), 0.B(32))),
          "bm_rot32_sign_extended"
        )
        DitDahA3Formal.assertActive(!isBext | (io.result <= 1.U(64)), "bm_bext_bool")
        DitDahA3Formal.assertActive(!isBset | ((io.result.asBits & bitMask) === bitMask), "bm_bset_sets_bit")
        DitDahA3Formal.assertActive(!isBclr | ((io.result.asBits & bitMask) === 0.B(64)), "bm_bclr_clears_bit")

      if parameter.enableZbc then
        val isClmul  = hit("clmul")
        val isClmulr = hit("clmulr")
        val isClmulh = hit("clmulh")
        val opZero   = (io.op1 === 0.U(64)) | (io.op2 === 0.U(64))
        DitDahA3Formal.assertActive(!(isClmul & opZero) | (io.result === 0.U(64)), "bm_clmul_zero")
        DitDahA3Formal.assertActive(!(isClmulr & opZero) | (io.result === 0.U(64)), "bm_clmulr_zero")
        DitDahA3Formal.assertActive(!(isClmulh & opZero) | (io.result === 0.U(64)), "bm_clmulh_zero")
        DitDahA3Formal.assertActive(!(isClmul & (io.op2 === 1.U(64))) | (io.result === io.op1), "bm_clmul_by_one")
        DitDahA3Formal.assertActive(!(isClmulh & (io.op2 === 1.U(64))) | (io.result === 0.U(64)), "bm_clmulh_by_one")
        DitDahA3Formal.assertActive(
          !(isClmulr & (io.op2 === 1.U(64))) | (io.result === (0.B(63) ## a.bit(63).asBits).asUInt),
          "bm_clmulr_by_one"
        )
        DitDahA3Formal.assertActive(!isClmulh | !io.result.asBits.bit(63), "bm_clmulh_msb_zero")
        DitDahA3Formal.assertActive(!(isClmul | isClmulr | isClmulh) | (io.valid & io.usesRs2), "bm_zbc_valid_uses_rs2")

      if parameter.enableZicond then
        val isCzeroEqz = hit("czero.eqz")
        val isCzeroNez = hit("czero.nez")
        DitDahA3Formal.assertActive(!isCzeroEqz | (io.result === (io.op2 === 0.U(64)).?(0.U(64), io.op1)), "bm_czero_eqz_exact")
        DitDahA3Formal.assertActive(!isCzeroNez | (io.result === (io.op2 =/= 0.U(64)).?(0.U(64), io.op1)), "bm_czero_nez_exact")
    }

    DitDahA3Formal.cover(parameter) {
      if parameter.enableBitManip then
        DitDahA3Formal.coverActive(hit("sh3add.uw"), "bm_cover_zba_sh3add_uw")
        DitDahA3Formal.coverActive(hit("clz") & (io.op1 =/= 0.U(64)), "bm_cover_zbb_clz")
        DitDahA3Formal.coverActive(hit("cpop") & (io.result === 32.U(64)), "bm_cover_zbb_cpop_half")
        DitDahA3Formal.coverActive(hit("rolw") & io.result.asBits.bit(31), "bm_cover_zbb_rolw_neg")
        DitDahA3Formal.coverActive(hit("rev8"), "bm_cover_zbb_rev8")
        DitDahA3Formal.coverActive(hit("bext") & (io.result === 1.U(64)), "bm_cover_zbs_bext_one")
      if parameter.enableZbc then
        DitDahA3Formal.coverActive(hit("clmul") & (io.result =/= 0.U(64)), "bm_cover_zbc_clmul")
        DitDahA3Formal.coverActive(hit("clmulr") & (io.result =/= 0.U(64)), "bm_cover_zbc_clmulr")
        DitDahA3Formal.coverActive(hit("clmulh") & (io.result =/= 0.U(64)), "bm_cover_zbc_clmulh")
      if parameter.enableZicond then
        DitDahA3Formal.coverActive(hit("czero.eqz") & (io.op2 === 0.U(64)), "bm_cover_zicond_eqz_zero")
        DitDahA3Formal.coverActive(hit("czero.nez") & (io.op2 =/= 0.U(64)), "bm_cover_zicond_nez_nonzero")
    }
