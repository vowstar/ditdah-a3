// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.Block

class MulDivReq(physBits: Int, robPtrBits: Int) extends Bundle:
  val funct3   = Aligned(UInt(3))
  val isWord   = Aligned(Bool())
  val op1      = Aligned(UInt(64))
  val op2      = Aligned(UInt(64))
  val robPtr   = Aligned(UInt(robPtrBits))
  val pdst     = Aligned(UInt(physBits))
  val writesRd = Aligned(Bool())

class MulDivResp(physBits: Int, robPtrBits: Int) extends Bundle:
  val value    = Aligned(UInt(64))
  val robPtr   = Aligned(UInt(robPtrBits))
  val pdst     = Aligned(UInt(physBits))
  val writesRd = Aligned(Bool())

class DitDahA3MulDivIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock        = Flipped(Clock())
  val reset        = Flipped(Reset())
  val req          = Flipped(new Decoupled(new MulDivReq(parameter.physRegBits, parameter.robPtrBits)))
  val resp         = Aligned(new Decoupled(new MulDivResp(parameter.physRegBits, parameter.robPtrBits)))
  val flush        = Flipped(Bool())
  val branchSquash = Flipped(Bool())
  val robHead      = Flipped(UInt(parameter.robPtrBits))
  val squashRobPtr = Flipped(UInt(parameter.robPtrBits))
  val busy         = Aligned(Bool())

@generator
object DitDahA3MulDiv extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3MulDivIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3MulDiv"

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3MulDivIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val pb  = parameter.physRegBits
    val rpb = parameter.robPtrBits

    val busy          = RegInit(false.B)
    val valid         = RegInit(false.B)
    val factor        = RegInit(0.U(64))
    val remaining     = RegInit(0.U(6))
    val work          = RegInit(0.U(128))
    val functionCode  = RegInit(0.U(3))
    val wordOperation = RegInit(false.B)
    val negateResult  = RegInit(false.B)
    val mulSum        = RegInit(0.U(128))
    val mulCarry      = RegInit(0.U(128))
    val robPtrReg     = RegInit(0.U(rpb))
    val pdstReg       = RegInit(0.U(pb))
    val writesRdReg   = RegInit(false.B)

    val active     = busy | valid
    val squashAge  = (io.squashRobPtr - io.robHead).asBits.bits(rpb - 1, 0).asUInt
    val activeAge  = (robPtrReg - io.robHead).asBits.bits(rpb - 1, 0).asUInt
    val squashHit  = io.branchSquash & (activeAge > squashAge)
    val killActive = active & (io.flush | squashHit)

    val mulStage2 = busy & !functionCode.asBits.bit(2)
    // Second cycle: 64-bit carry-select CPA (parallel lo64 + hi64+0 / hi64+1).
    val loSum65   = ((0.B(1) ## mulSum.asBits.bits(63, 0)).asUInt + (0.B(1) ## mulCarry.asBits.bits(63, 0)).asUInt).asBits
    val mulProdLo = loSum65.bits(63, 0)
    val loCarry   = loSum65.bit(64)
    val hi0       = (mulSum.asBits.bits(127, 64).asUInt + mulCarry.asBits.bits(127, 64).asUInt).asBits.bits(63, 0)
    val hi1       = (mulSum.asBits.bits(127, 64).asUInt + mulCarry.asBits.bits(127, 64).asUInt + 1.U(64)).asBits.bits(63, 0)
    val mulProdHi = loCarry.?(hi1, hi0)
    val mulProd   = (mulProdHi ## mulProdLo).asUInt

    val rawRespValid = valid | mulStage2
    io.resp.valid := rawRespValid & !killActive
    io.req.ready  := !io.flush & !io.branchSquash & ((!busy & !valid) | (io.resp.valid & io.resp.ready))
    io.busy       := active

    val activeWork = mulStage2.?(mulProd, work)
    val quotient   = activeWork.asBits.bits(63, 0).asUInt
    val remainder  = activeWork.asBits.bits(127, 64).asUInt
    val divided    = functionCode.asBits.bit(1).?(remainder, quotient)
    val corrected  = negateResult.?((0.U(64) - divided).asBits.bits(63, 0).asUInt, divided)
    val value      = functionCode.asBits.bit(2).?(corrected, (functionCode === 0.U(3)).?(quotient, remainder))
    val outValue   = wordOperation.?(
      (value.asBits.bit(31).?(BigInt("ffffffff", 16).B(32), 0.B(32)) ## value.asBits.bits(31, 0)).asUInt,
      value
    )
    io.resp.bits.value    := outValue
    io.resp.bits.robPtr   := robPtrReg
    io.resp.bits.pdst     := pdstReg
    io.resp.bits.writesRd := writesRdReg

    // Request operand preparation and Radix-4 Booth 65x65 + 3:2 CSA Wallace tree.
    val inFn     = io.req.bits.funct3
    val inWord   = io.req.bits.isWord
    val inDiv    = inFn.asBits.bit(2)
    val inSigned = inDiv & !inFn.asBits.bit(0)
    val rawA     = io.req.bits.op1
    val rawB     = io.req.bits.op2

    def extendOperand(v: Referable[UInt])(using Block): Referable[UInt] =
      val ext = ((inSigned & v.asBits.bit(31)).?(BigInt("ffffffff", 16).B(32), 0.B(32)) ## v.asBits.bits(31, 0)).asUInt
      inWord.?(ext, v)

    val a         = extendOperand(rawA)
    val b         = extendOperand(rawB)
    val negativeA = inSigned & a.asBits.bit(63)
    val negativeB = inSigned & b.asBits.bit(63)
    val absoluteA = negativeA.?((0.U(64) - a).asBits.bits(63, 0).asUInt, a)
    val absoluteB = negativeB.?((0.U(64) - b).asBits.bits(63, 0).asUInt, b)

    val allOnes64     = BigInt("ffffffffffffffff", 16).U(64)
    val int64Min      = BigInt("8000000000000000", 16).U(64)
    val int32MinExt   = BigInt("ffffffff80000000", 16).U(64)
    val inDivByZero   = inDiv & (b === 0.U(64))
    val inDivOverflow = inSigned & (b === allOnes64) & (a === inWord.?(int32MinExt, int64Min))
    val fastQuot      = inDivByZero.?(allOnes64, inWord.?(int32MinExt, int64Min))
    val fastRem       = inDivByZero.?(a, 0.U(64))

    val signedA  = ((inFn === 1.U(3)) | (inFn === 2.U(3))) & rawA.asBits.bit(63)
    val signedB  = (inFn === 1.U(3)) & rawB.asBits.bit(63)
    val aSignBit = signedA.asBits
    val a66      = aSignBit ## aSignBit ## rawA.asBits
    val a66x2    = aSignBit ## rawA.asBits ## 0.B(1)
    val bBits    = rawB.asBits

    def bBit(idx: Int)(using Block): Referable[Bool] =
      if idx < 0 then false.B
      else if idx < 64 then bBits.bit(idx)
      else signedB

    val negBits = scala.collection.mutable.ArrayBuffer.empty[Referable[Bool]]
    val ppRows = (0 until 33).map { k =>
      val b0  = bBit(2 * k - 1)
      val b1  = bBit(2 * k)
      val b2  = bBit(2 * k + 1)
      val one = b0 ^ b1
      val two = (b2 & !b1 & !b0) | (!b2 & b1 & b0)
      val neg = b2 & !(b1 & b0)
      negBits += neg
      val mag   = one.?(a66, two.?(a66x2, 0.B(66)))
      val raw   = neg.?(~mag, mag)
      val s     = raw.bit(65)
      val ns    = !s
      val shift = 2 * k
      val ext   = if k == 0 then ns.asBits ## s.asBits ## s.asBits ## raw else 1.B(1) ## ns.asBits ## raw
      val extW  = if k == 0 then 69 else 68
      val top   = shift + extW
      val trimmed  = if top > 128 then ext.bits(128 - shift - 1, 0) else ext
      val paddedHi = if top < 128 then 0.B(128 - top) ## trimmed else trimmed
      if shift == 0 then paddedHi else paddedHi ## 0.B(shift)
    }
    val negVec = 0.B(63) ## (0 until 33).reverse.map[Referable[Bits]](k =>
      if k == 32 then negBits(k).asBits else 0.B(1) ## negBits(k).asBits
    ).reduce(_ ## _)
    var rows: Seq[Referable[Bits]] = ppRows :+ negVec
    while rows.size > 2 do
      val nxt = scala.collection.mutable.ArrayBuffer.empty[Referable[Bits]]
      var idx = 0
      while idx + 2 < rows.size do
        val x = rows(idx)
        val y = rows(idx + 1)
        val z = rows(idx + 2)
        nxt += (x ^ y ^ z)
        val maj = (x & y) | (y & z) | (x & z)
        nxt += (maj.bits(126, 0) ## 0.B(1))
        idx += 3
      while idx < rows.size do
        nxt += rows(idx)
        idx += 1
      rows = nxt.toSeq
    val wallaceSum   = rows(0).asUInt
    val wallaceCarry = rows(1).asUInt

    val reqFire = io.req.valid & io.req.ready

    when(killActive) {
      busy  := false.B
      valid := false.B
    }.otherwise {
      when(valid & io.resp.ready) { valid := false.B }
      when(busy) {
        when(functionCode.asBits.bit(2)) {
          val trial         = work.asBits.bits(127, 63).asUInt
          val divisor       = (0.B(1) ## factor.asBits).asUInt
          val subtract      = trial >= divisor
          val nextRemainder = subtract.?((trial - divisor).asBits.bits(63, 0), trial.asBits.bits(63, 0))
          work      := (nextRemainder ## work.asBits.bits(62, 0) ## subtract.asBits).asUInt
          remaining := (remaining - 1.U(6)).asBits.bits(5, 0).asUInt
          when(remaining === 0.U(6)) {
            busy  := false.B
            valid := true.B
          }
        }.otherwise {
          busy := false.B
          when(!io.resp.ready) {
            work  := mulProd
            valid := true.B
          }
        }
      }
      when(reqFire) {
        functionCode  := inFn
        wordOperation := inWord
        robPtrReg     := io.req.bits.robPtr
        pdstReg       := io.req.bits.pdst
        writesRdReg   := io.req.bits.writesRd
        when(inDivByZero | inDivOverflow) {
          work         := (fastRem.asBits ## fastQuot.asBits).asUInt
          negateResult := false.B
          busy         := false.B
          valid        := true.B
        }.otherwise {
          mulSum       := wallaceSum
          mulCarry     := wallaceCarry
          factor       := absoluteB
          remaining    := inWord.?(31.U(6), 63.U(6))
          work         := (0.B(64) ## inWord.?((absoluteA.asBits.bits(31, 0) ## 0.B(32)).asUInt, absoluteA).asBits).asUInt
          negateResult := inFn.asBits.bit(1).?(negativeA, (negativeA ^ negativeB) & (b =/= 0.U(64)))
          busy         := true.B
          valid        := false.B
        }
      }
    }

    // Embedded Formal SVA Layers (Assume / Safety / Cover).
    val prevFlush       = RegInit(false.B)
    val prevKillSquash  = RegInit(false.B)
    val prevKeepSquash  = RegInit(false.B)
    val prevActiveRob   = RegInit(0.U(rpb))
    val prevActivePdst  = RegInit(0.U(pb))
    val prevActiveWrRd  = RegInit(false.B)
    val prevRespStall   = RegInit(false.B)
    val prevRespVal     = RegInit(0.U(64))
    val prevFire        = RegInit(false.B)
    val prevInFn        = RegInit(0.U(3))
    val prevInWord      = RegInit(false.B)
    val prevInDiv0      = RegInit(false.B)
    val prevInDivOv     = RegInit(false.B)
    val prevInWordA     = RegInit(0.U(64))
    val prevInRob       = RegInit(0.U(rpb))
    val prevInPdst      = RegInit(0.U(pb))
    val prevInWrRd      = RegInit(false.B)

    val inWordA = inWord.?(
      (rawA.asBits.bit(31).?(BigInt("ffffffff", 16).B(32), 0.B(32)) ## rawA.asBits.bits(31, 0)).asUInt,
      rawA
    )

    prevFlush      := io.flush
    prevKillSquash := !io.flush & active & squashHit
    prevKeepSquash := !io.flush & io.branchSquash & active & !squashHit & !(io.resp.valid & io.resp.ready)
    prevActiveRob  := robPtrReg
    prevActivePdst := pdstReg
    prevActiveWrRd := writesRdReg
    prevRespStall  := io.resp.valid & !io.resp.ready
    prevRespVal    := io.resp.bits.value
    prevFire       := reqFire
    prevInFn       := inFn
    prevInWord     := inWord
    prevInDiv0     := inDivByZero
    prevInDivOv    := inDivOverflow
    prevInWordA    := inWordA
    prevInRob      := io.req.bits.robPtr
    prevInPdst     := io.req.bits.pdst
    prevInWrRd     := io.req.bits.writesRd

    DitDahA3Formal.assume(parameter) {
      DitDahA3Formal.assumeActive(
        !io.req.valid | !io.req.bits.isWord | (io.req.bits.funct3 === 0.U(3)) | io.req.bits.funct3.asBits.bit(2),
        "assume_mdu_valid_word_op"
      )
    }

    DitDahA3Formal.safety(parameter) {
      DitDahA3Formal.assertActive(!(busy & valid), "mdu_busy_valid_mutex")
      DitDahA3Formal.assertActive(io.busy === (busy | valid), "mdu_busy_exact")
      DitDahA3Formal.assertActive(io.resp.valid === ((valid | mulStage2) & !killActive), "mdu_resp_valid_exact")
      DitDahA3Formal.assertActive(
        io.req.ready === (!io.flush & !io.branchSquash & ((!busy & !valid) | (io.resp.valid & io.resp.ready))),
        "mdu_req_ready_exact"
      )
      DitDahA3Formal.assertActive(
        !(busy & functionCode.asBits.bit(2) & wordOperation) | (remaining <= 31.U(6)),
        "mdu_word_div_remaining_bounded"
      )
      DitDahA3Formal.assertActive(
        !(io.resp.valid & wordOperation) |
          (io.resp.bits.value.asBits.bits(63, 32) === io.resp.bits.value.asBits.bit(31).?(BigInt("ffffffff", 16).B(32), 0.B(32))),
        "mdu_word_sign_extended"
      )
      DitDahA3Formal.assertActive(!prevFlush | (!busy & !valid), "mdu_flush_clears_active")
      DitDahA3Formal.assertActive(!prevKillSquash | (!busy & !valid), "mdu_squash_drops_younger")
      DitDahA3Formal.assertActive(
        !prevKeepSquash | ((busy | valid) & (robPtrReg === prevActiveRob) & (pdstReg === prevActivePdst) & (writesRdReg === prevActiveWrRd)),
        "mdu_squash_preserves_older"
      )
      DitDahA3Formal.assertActive(
        !prevRespStall | killActive |
          (io.resp.valid & (io.resp.bits.value === prevRespVal) &
            (io.resp.bits.robPtr === prevActiveRob) & (io.resp.bits.pdst === prevActivePdst) &
            (io.resp.bits.writesRd === prevActiveWrRd)),
        "mdu_resp_stable_under_backpressure"
      )
      DitDahA3Formal.assertActive(
        !prevFire | ((robPtrReg === prevInRob) & (pdstReg === prevInPdst) & (writesRdReg === prevInWrRd)),
        "mdu_metadata_passthrough"
      )
      DitDahA3Formal.assertActive(!(prevFire & !prevInFn.asBits.bit(2)) | mulStage2, "mdu_mul_single_cycle_to_stage2")
      DitDahA3Formal.assertActive(
        !(prevFire & prevInDiv0 & !prevInFn.asBits.bit(1)) | (valid & (outValue === allOnes64)),
        "mdu_div0_quot_all_ones"
      )
      DitDahA3Formal.assertActive(
        !(prevFire & prevInDiv0 & prevInFn.asBits.bit(1)) | (valid & (outValue === prevInWordA)),
        "mdu_div0_rem_dividend"
      )
      DitDahA3Formal.assertActive(
        !(prevFire & prevInDivOv & !prevInFn.asBits.bit(1)) | (valid & (outValue === prevInWord.?(int32MinExt, int64Min))),
        "mdu_div_ovf_quot_intmin"
      )
      DitDahA3Formal.assertActive(
        !(prevFire & prevInDivOv & prevInFn.asBits.bit(1)) | (valid & (outValue === 0.U(64))),
        "mdu_div_ovf_rem_zero"
      )
      val refCpa128 = (mulSum + mulCarry).asBits.bits(127, 0).asUInt
      DitDahA3Formal.assertActive(!mulStage2 | (mulProd === refCpa128), "mdu_cpa_exact_128")
    }

    DitDahA3Formal.cover(parameter) {
      DitDahA3Formal.coverActive(mulStage2 & io.resp.ready & !killActive, "mdu_cover_mul_complete")
      DitDahA3Formal.coverActive(valid & !functionCode.asBits.bit(2) & !killActive, "mdu_cover_mul_backpressure")
      DitDahA3Formal.coverActive(valid & functionCode.asBits.bit(2) & io.resp.ready & !killActive, "mdu_cover_div_complete")
      DitDahA3Formal.coverActive(busy & functionCode.asBits.bit(2) & (remaining < 60.U(6)), "mdu_cover_div_stepping")
      DitDahA3Formal.coverActive(io.resp.valid & io.resp.ready & io.req.valid & io.req.ready, "mdu_cover_back_to_back")
      DitDahA3Formal.coverActive(io.flush & active, "mdu_cover_flush_active")
      DitDahA3Formal.coverActive(!io.flush & io.branchSquash & active & (activeAge > squashAge), "mdu_cover_squash_drop_younger")
      DitDahA3Formal.coverActive(!io.flush & io.branchSquash & active & (activeAge <= squashAge), "mdu_cover_squash_keep_older")
      DitDahA3Formal.coverActive(reqFire & inDivByZero, "mdu_cover_div0")
      DitDahA3Formal.coverActive(reqFire & inDivOverflow, "mdu_cover_div_ovf")
    }
