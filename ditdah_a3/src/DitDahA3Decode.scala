// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

object DitDahA3Op:
  val UnitAlu = 0
  val UnitBr  = 1
  val UnitLsu = 2
  val UnitSys = 3

  val AluAdd   = 0
  val AluSub   = 1
  val AluSll   = 2
  val AluSlt   = 3
  val AluSltu  = 4
  val AluXor   = 5
  val AluSrl   = 6
  val AluSra   = 7
  val AluOr    = 8
  val AluAnd   = 9
  val AluCopyB = 10
  val AluAddPc = 11

  val BrBeq  = 0
  val BrBne  = 1
  val BrBlt  = 2
  val BrBge  = 3
  val BrBltu = 4
  val BrBgeu = 5
  val BrJal  = 6
  val BrJalr = 7

  val CauseInsnAddrMisaligned  = 0
  val CauseInsnAccessFault     = 1
  val CauseIllegalInsn         = 2
  val CauseBreakpoint          = 3
  val CauseLoadAddrMisaligned  = 4
  val CauseLoadAccessFault     = 5
  val CauseStoreAddrMisaligned = 6
  val CauseStoreAccessFault    = 7
  val CauseEcallM              = 11

class DecodedUop(ftqPtrBits: Int = 5) extends Bundle:
  val valid        = Aligned(Bool())
  val pc           = Aligned(UInt(64))
  val insn         = Aligned(UInt(32))
  val insnLen2     = Aligned(Bool())
  val execUnit     = Aligned(UInt(2))
  val aluOp        = Aligned(UInt(4))
  val isWord       = Aligned(Bool())
  val useImm       = Aligned(Bool())
  val brOp         = Aligned(UInt(3))
  val isBranch     = Aligned(Bool())
  val isCondBranch = Aligned(Bool())
  val isCall       = Aligned(Bool())
  val isRet        = Aligned(Bool())
  val predTaken    = Aligned(Bool())
  val predTarget   = Aligned(UInt(64))
  val ftqPtr       = Aligned(UInt(ftqPtrBits))
  val ftqEnd       = Aligned(Bool())
  val isLoad       = Aligned(Bool())
  val isStore      = Aligned(Bool())
  val isFence      = Aligned(Bool())
  val isAtomic     = Aligned(Bool())
  val amoOp        = Aligned(UInt(5))
  val memSize      = Aligned(UInt(2))
  val memUnsigned  = Aligned(Bool())
  val isSys        = Aligned(Bool())
  val rs1          = Aligned(UInt(5))
  val rs2          = Aligned(UInt(5))
  val rd           = Aligned(UInt(5))
  val usesRs1      = Aligned(Bool())
  val usesRs2      = Aligned(Bool())
  val writesRd     = Aligned(Bool())
  val imm          = Aligned(UInt(64))
  val trap         = Aligned(Bool())
  val trapCause    = Aligned(UInt(4))
  val trapTval     = Aligned(UInt(64))

object DitDahA3Decode:
  private def signExtend(raw: Referable[Bits], signBit: Referable[Bool], padBits: Int)(using
    Arena, Context, Block, InstanceContext
  ): Referable[UInt] =
    val ones = ((BigInt(1) << padBits) - 1).U(padBits).asBits
    val pad  = signBit.?(ones, 0.B(padBits))
    (pad ## raw).asUInt

  def decode(
    valid: Referable[Bool],
    pc: Referable[UInt],
    insn: Referable[UInt],
    fetchFault: Referable[Bool],
    rawInsn: Option[Referable[UInt]] = None,
    insnLen2: Option[Referable[Bool]] = None,
    ftqPtrBits: Int = 5,
    enableA: Boolean = false
  )(using
    Arena, Context, Block, InstanceContext
  ): Referable[DecodedUop] =
    val b      = insn.asBits
    val opcode = b.bits(6, 0)
    val rd     = b.bits(11, 7).asUInt
    val funct3 = b.bits(14, 12)
    val rs1    = b.bits(19, 15).asUInt
    val rs2    = b.bits(24, 20).asUInt
    val funct7 = b.bits(31, 25)
    val sign   = b.bit(31)

    val immI = signExtend(b.bits(31, 20), sign, 52)
    val immS = signExtend(b.bits(31, 25) ## b.bits(11, 7), sign, 52)
    val immB = signExtend(b.bit(31).asBits ## b.bit(7).asBits ## b.bits(30, 25) ## b.bits(11, 8) ## 0.B(1), sign, 51)
    val immU = signExtend(b.bits(31, 12) ## 0.B(12), sign, 32)
    val immJ = signExtend(b.bit(31).asBits ## b.bits(19, 12) ## b.bit(20).asBits ## b.bits(30, 21) ## 0.B(1), sign, 43)

    val isLui    = opcode === 0x37.B(7)
    val isAuipc  = opcode === 0x17.B(7)
    val isJal    = opcode === 0x6f.B(7)
    val isJalr   = (opcode === 0x67.B(7)) & (funct3 === 0.B(3))
    val isBranch = (opcode === 0x63.B(7)) & (funct3 =/= 2.B(3)) & (funct3 =/= 3.B(3))
    val isLoad   = (opcode === 0x03.B(7)) & (funct3 =/= 7.B(3))
    val isStore  = (opcode === 0x23.B(7)) & ((funct3 === 0.B(3)) | (funct3 === 1.B(3)) | (funct3 === 2.B(3)) | (funct3 === 3.B(3)))

    val f7Zero   = funct7 === 0x00.B(7)
    val f7SubSra = funct7 === 0x20.B(7)
    val f6Zero   = b.bits(31, 26) === 0x00.B(6)
    val f6Sra    = b.bits(31, 26) === 0x10.B(6)

    val isOpImmShiftOk = ((funct3 === 1.B(3)) & f6Zero) | ((funct3 === 5.B(3)) & (f6Zero | f6Sra))
    val isOpImm = (opcode === 0x13.B(7)) & (((funct3 =/= 1.B(3)) & (funct3 =/= 5.B(3))) | isOpImmShiftOk)

    val isOpImm32 = (opcode === 0x1b.B(7)) & (
      (funct3 === 0.B(3)) |
      ((funct3 === 1.B(3)) & f7Zero) |
      ((funct3 === 5.B(3)) & (f7Zero | f7SubSra))
    )

    val isOp = (opcode === 0x33.B(7)) & (
      f7Zero |
      (f7SubSra & ((funct3 === 0.B(3)) | (funct3 === 5.B(3))))
    )

    val isOp32 = (opcode === 0x3b.B(7)) & (
      ((funct3 === 0.B(3)) & (f7Zero | f7SubSra)) |
      ((funct3 === 1.B(3)) & f7Zero) |
      ((funct3 === 5.B(3)) & (f7Zero | f7SubSra))
    )

    val isFence  = (opcode === 0x0f.B(7)) & (funct3 === 0.B(3))
    val isEcall  = insn === 0x00000073.U(32)
    val isEbreak = insn === 0x00100073.U(32)

    val amoFunct5 = b.bits(31, 27)
    val amoWidthOk = (funct3 === 2.B(3)) | (funct3 === 3.B(3))
    val amoOpValid =
      (amoFunct5 === 0x00.B(5)) | (amoFunct5 === 0x01.B(5)) |
      ((amoFunct5 === 0x02.B(5)) & (rs2 === 0.U(5))) | (amoFunct5 === 0x03.B(5)) |
      (amoFunct5 === 0x04.B(5)) | (amoFunct5 === 0x08.B(5)) | (amoFunct5 === 0x0c.B(5)) |
      (amoFunct5 === 0x10.B(5)) | (amoFunct5 === 0x14.B(5)) |
      (amoFunct5 === 0x18.B(5)) | (amoFunct5 === 0x1c.B(5))
    val isAtomic = enableA.B & (opcode === 0x2f.B(7)) & amoWidthOk & amoOpValid
    val isLr     = isAtomic & (amoFunct5 === 0x02.B(5))

    val knownValid = isLui | isAuipc | isJal | isJalr | isBranch | isLoad | isStore | isAtomic |
      isOpImm | isOpImm32 | isOp | isOp32 | isFence | isEcall | isEbreak

    val isIllegal = !fetchFault & !knownValid
    val isTrap    = fetchFault | isEcall | isEbreak | isIllegal

    val aluFromF3 = Wire(UInt(4))
    aluFromF3 := DitDahA3Op.AluAnd.U(4)
    when(funct3 === 6.B(3)) { aluFromF3 := DitDahA3Op.AluOr.U(4) }
    when(funct3 === 5.B(3)) {
      val isArith = (isOpImm & f6Sra) | ((isOp | isOpImm32 | isOp32) & f7SubSra)
      aluFromF3 := isArith.?(DitDahA3Op.AluSra.U(4), DitDahA3Op.AluSrl.U(4))
    }
    when(funct3 === 4.B(3)) { aluFromF3 := DitDahA3Op.AluXor.U(4) }
    when(funct3 === 3.B(3)) { aluFromF3 := DitDahA3Op.AluSltu.U(4) }
    when(funct3 === 2.B(3)) { aluFromF3 := DitDahA3Op.AluSlt.U(4) }
    when(funct3 === 1.B(3)) { aluFromF3 := DitDahA3Op.AluSll.U(4) }
    when(funct3 === 0.B(3)) {
      aluFromF3 := ((isOp | isOp32) & f7SubSra).?(DitDahA3Op.AluSub.U(4), DitDahA3Op.AluAdd.U(4))
    }

    val brFromF3 = Wire(UInt(3))
    brFromF3 := DitDahA3Op.BrBgeu.U(3)
    when(funct3 === 6.B(3)) { brFromF3 := DitDahA3Op.BrBltu.U(3) }
    when(funct3 === 5.B(3)) { brFromF3 := DitDahA3Op.BrBge.U(3) }
    when(funct3 === 4.B(3)) { brFromF3 := DitDahA3Op.BrBlt.U(3) }
    when(funct3 === 1.B(3)) { brFromF3 := DitDahA3Op.BrBne.U(3) }
    when(funct3 === 0.B(3)) { brFromF3 := DitDahA3Op.BrBeq.U(3) }
    when(isJalr) { brFromF3 := DitDahA3Op.BrJalr.U(3) }
    when(isJal)  { brFromF3 := DitDahA3Op.BrJal.U(3) }

    val uop = Wire(new DecodedUop(ftqPtrBits))
    uop.valid    := valid
    uop.pc       := pc
    uop.insn     := fetchFault.?(0.U(32), rawInsn.getOrElse(insn))
    uop.insnLen2 := fetchFault.?(false.B, insnLen2.getOrElse(false.B))

    uop.execUnit := DitDahA3Op.UnitAlu.U(2)
    when(isLoad | isStore) { uop.execUnit := DitDahA3Op.UnitLsu.U(2) }
    when(isJal | isJalr | isBranch) { uop.execUnit := DitDahA3Op.UnitBr.U(2) }
    when(isTrap | isFence | isAtomic) { uop.execUnit := DitDahA3Op.UnitSys.U(2) }

    uop.aluOp := isLui.?(DitDahA3Op.AluCopyB.U(4), isAuipc.?(DitDahA3Op.AluAddPc.U(4), aluFromF3))
    uop.isWord := isOpImm32 | isOp32
    uop.useImm := isLui | isAuipc | isOpImm | isOpImm32
    val rdIsLink  = (rd === 1.U(5)) | (rd === 5.U(5))
    val rs1IsLink = (rs1 === 1.U(5)) | (rs1 === 5.U(5))
    uop.brOp         := brFromF3
    uop.isBranch     := !isTrap & (isJal | isJalr | isBranch)
    uop.isCondBranch := !isTrap & isBranch
    uop.isCall       := !isTrap & (isJal | isJalr) & rdIsLink
    uop.isRet        := !isTrap & isJalr & rs1IsLink & (!rdIsLink | (rd =/= rs1))
    uop.predTaken    := false.B
    uop.predTarget   := 0.U(64)
    uop.ftqPtr       := 0.U(ftqPtrBits)
    uop.ftqEnd       := false.B
    uop.isLoad      := !isTrap & isLoad
    uop.isStore     := !isTrap & isStore
    uop.isFence     := !isTrap & isFence
    uop.isAtomic    := !isTrap & isAtomic
    uop.amoOp       := amoFunct5.asUInt
    uop.memSize     := funct3.bits(1, 0).asUInt
    uop.memUnsigned := funct3.bit(2)
    uop.isSys       := isTrap | isFence

    val rawUsesRs1 = !isTrap & (isJalr | isBranch | isLoad | isStore | isAtomic | isOpImm | isOpImm32 | isOp | isOp32)
    val rawUsesRs2 = !isTrap & (isBranch | isStore | (isAtomic & !isLr) | isOp | isOp32)
    val rawWritesRd = !isTrap & (isLui | isAuipc | isJal | isJalr | isLoad | isAtomic | isOpImm | isOpImm32 | isOp | isOp32) & (rd =/= 0.U(5))

    uop.rs1 := rawUsesRs1.?(rs1, 0.U(5))
    uop.rs2 := rawUsesRs2.?(rs2, 0.U(5))
    uop.rd  := rawWritesRd.?(rd, 0.U(5))
    uop.usesRs1  := rawUsesRs1 & (rs1 =/= 0.U(5))
    uop.usesRs2  := rawUsesRs2 & (rs2 =/= 0.U(5))
    uop.writesRd := rawWritesRd

    uop.imm := immI
    when(isStore) { uop.imm := immS }
    when(isBranch) { uop.imm := immB }
    when(isJal) { uop.imm := immJ }
    when(isLui | isAuipc) { uop.imm := immU }

    uop.trap := isTrap
    uop.trapCause := fetchFault.?(
      DitDahA3Op.CauseInsnAccessFault.U(4),
      isEcall.?(
        DitDahA3Op.CauseEcallM.U(4),
        isEbreak.?(DitDahA3Op.CauseBreakpoint.U(4), DitDahA3Op.CauseIllegalInsn.U(4))
      )
    )
    val reportedInsn = rawInsn.getOrElse(insn)
    uop.trapTval := fetchFault.?(pc, isIllegal.?((0.B(32) ## reportedInsn.asBits).asUInt, 0.U(64)))
    uop
