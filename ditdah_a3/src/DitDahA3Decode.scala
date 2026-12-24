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
  val UnitMdu = 4
  val UnitFp  = 5
  val UnitVec = 6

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
  val CauseEcallU              = 8
  val CauseEcallS              = 9
  val CauseEcallVs             = 10
  val CauseEcallM              = 11
  val CauseInsnPageFault       = 12
  val CauseLoadPageFault       = 13
  val CauseStorePageFault      = 15
  val CauseInsnGuestPageFault  = 20
  val CauseLoadGuestPageFault  = 21
  val CauseVirtualInsn         = 22
  val CauseStoreGuestPageFault = 23

  val AmoCboInval = 0x15
  val AmoCboClean = 0x16
  val AmoCboFlush = 0x17
  val AmoHlvS     = 0x19
  val AmoHlvU     = 0x1a
  val AmoHlvx     = 0x1b
  val AmoHsv      = 0x1d
  val AmoCboZero  = 0x1e

class DecodedUop(ftqPtrBits: Int = 5) extends Bundle:
  val valid        = Aligned(Bool())
  val pc           = Aligned(UInt(64))
  val insn         = Aligned(UInt(32))
  val execInsn     = Aligned(UInt(32))
  val insnLen2     = Aligned(Bool())
  val execUnit     = Aligned(UInt(3))
  val aluOp        = Aligned(UInt(4))
  val isBitManip   = Aligned(Bool())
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
  val isFpMem      = Aligned(Bool())
  val isFence      = Aligned(Bool())
  val isFenceI     = Aligned(Bool())
  val isAtomic     = Aligned(Bool())
  val amoOp        = Aligned(UInt(5))
  val memSize      = Aligned(UInt(2))
  val memUnsigned  = Aligned(Bool())
  val isSys        = Aligned(Bool())
  val isCsr        = Aligned(Bool())
  val isMret       = Aligned(Bool())
  val isSret       = Aligned(Bool())
  val isMnret      = Aligned(Bool())
  val isDret       = Aligned(Bool())
  val isEbreak     = Aligned(Bool())
  val isWfi        = Aligned(Bool())
  val isSfence     = Aligned(Bool())
  val fpRm         = Aligned(UInt(3))
  val rs1          = Aligned(UInt(5))
  val rs2          = Aligned(UInt(5))
  val rd           = Aligned(UInt(5))
  val frs1         = Aligned(UInt(5))
  val frs2         = Aligned(UInt(5))
  val frs3         = Aligned(UInt(5))
  val frd          = Aligned(UInt(5))
  val usesRs1      = Aligned(Bool())
  val usesRs2      = Aligned(Bool())
  val usesFrs1     = Aligned(Bool())
  val usesFrs2     = Aligned(Bool())
  val usesFrs3     = Aligned(Bool())
  val fpUsesIntRs1 = Aligned(Bool())
  val writesRd     = Aligned(Bool())
  val writesFrd    = Aligned(Bool())
  val isVector     = Aligned(Bool())
  val vecIsLoad    = Aligned(Bool())
  val vecIsStore   = Aligned(Bool())
  val vecIsVset    = Aligned(Bool())
  val vecWritesVd  = Aligned(Bool())
  val vecVd        = Aligned(UInt(5))
  val vecVs1       = Aligned(UInt(5))
  val vecVs2       = Aligned(UInt(5))
  val vecReadsVs1  = Aligned(Bool())
  val vecReadsVs2  = Aligned(Bool())
  val imm          = Aligned(UInt(64))
  val trap         = Aligned(Bool())
  val trapCause    = Aligned(UInt(6))
  val trapTval     = Aligned(UInt(64))
  val trapGaddr    = Aligned(UInt(64))
  val trapImplicit = Aligned(Bool())

object DitDahA3Decode:
  private def signExtend(raw: Referable[Bits], signBit: Referable[Bool], padBits: Int)(using
    Arena, Context, Block, InstanceContext
  ): Referable[UInt] =
    val ones = ((BigInt(1) << padBits) - 1).U(padBits).asBits
    val pad  = signBit.?(ones, 0.B(padBits))
    (pad ## raw).asUInt

  def decode(
    parameter: DitDahA3Parameter,
    valid: Referable[Bool],
    pc: Referable[UInt],
    insn: Referable[UInt],
    fetchFault: Referable[Bool],
    privilege: Referable[UInt],
    virtualMode: Referable[Bool],
    fpEnabled: Referable[Bool],
    csrFrm: Referable[UInt],
    rawInsn: Option[Referable[UInt]] = None,
    insnLen2: Option[Referable[Bool]] = None,
    fetchCause: Option[Referable[UInt]] = None,
    fetchTval: Option[Referable[UInt]] = None,
    fetchGaddr: Option[Referable[UInt]] = None,
    fetchImplicit: Option[Referable[Bool]] = None,
    hstatusHu: Option[Referable[Bool]] = None,
    cboInvalLegal: Option[Referable[Bool]] = None,
    cboInvalVirtual: Option[Referable[Bool]] = None,
    cboCleanLegal: Option[Referable[Bool]] = None,
    cboCleanVirtual: Option[Referable[Bool]] = None,
    cboZeroLegal: Option[Referable[Bool]] = None,
    cboZeroVirtual: Option[Referable[Bool]] = None
  )(using
    Arena, Context, Block, InstanceContext
  ): Referable[DecodedUop] =
    val ftqPtrBits = parameter.ftqPtrBits
    val b          = insn.asBits
    val opcode     = b.bits(6, 0)
    val rd         = b.bits(11, 7).asUInt
    val funct3     = b.bits(14, 12)
    val rs1        = b.bits(19, 15).asUInt
    val rs2        = b.bits(24, 20).asUInt
    val rs3        = b.bits(31, 27).asUInt
    val funct7     = b.bits(31, 25)
    val funct6     = b.bits(31, 26)
    val funct5     = b.bits(31, 27)
    val mop        = b.bits(27, 26)
    val fmt        = b.bits(26, 25)
    val sign       = b.bit(31)

    val immI = signExtend(b.bits(31, 20), sign, 52)
    val immS = signExtend(b.bits(31, 25) ## b.bits(11, 7), sign, 52)
    val immB = signExtend(b.bit(31).asBits ## b.bit(7).asBits ## b.bits(30, 25) ## b.bits(11, 8) ## 0.B(1), sign, 51)
    val immU = signExtend(b.bits(31, 12) ## 0.B(12), sign, 32)
    val immJ = signExtend(b.bit(31).asBits ## b.bits(19, 12) ## b.bit(20).asBits ## b.bits(30, 21) ## 0.B(1), sign, 43)

    // Base RV64I.
    val isLui    = opcode === 0x37.B(7)
    val isAuipc  = opcode === 0x17.B(7)
    val isJal    = opcode === 0x6f.B(7)
    val isJalr   = (opcode === 0x67.B(7)) & (funct3 === 0.B(3))
    val isBranch = (opcode === 0x63.B(7)) & (funct3 =/= 2.B(3)) & (funct3 =/= 3.B(3))
    val isIntLd  = (opcode === 0x03.B(7)) & (funct3 =/= 7.B(3))
    val isIntSt  = (opcode === 0x23.B(7)) & ((funct3 === 0.B(3)) | (funct3 === 1.B(3)) | (funct3 === 2.B(3)) | (funct3 === 3.B(3)))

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

    // Zba / Zbb / Zbs / Zicond (executed single-cycle on ALU0/ALU1 via DitDahA3BitManip).
    val bmHits = DitDahA3BitManip.enabledEncodings(parameter).map[Referable[Bool]] { case (_, mask, value) =>
      (b & BigInt(mask).B(32)) === BigInt(value).B(32)
    }
    val isBitManip = if bmHits.isEmpty then false.B else bmHits.reduce(_ | _)
    val isZextH    = (b & BigInt(0xfff0707fL).B(32)) === BigInt(0x0800403bL).B(32)
    val bmUsesRs2  = isBitManip & ((opcode === 0x33.B(7)) | (opcode === 0x3b.B(7))) & !isZextH

    // RV64M Multiply / Divide.
    val isMdu64 = parameter.enableM.B & (opcode === 0x33.B(7)) & (funct7 === 0x01.B(7))
    val isMdu32 = parameter.enableM.B & (opcode === 0x3b.B(7)) & (funct7 === 0x01.B(7)) &
      ((funct3 === 0.B(3)) | (funct3 === 4.B(3)) | (funct3 === 5.B(3)) | (funct3 === 6.B(3)) | (funct3 === 7.B(3)))
    val isMdu = isMdu64 | isMdu32

    // RV64A Atomics.
    val amoWidthOk = (funct3 === 2.B(3)) | (funct3 === 3.B(3))
    val amoOpValid =
      (funct5 === 0x00.B(5)) | (funct5 === 0x01.B(5)) |
      ((funct5 === 0x02.B(5)) & (rs2 === 0.U(5))) | (funct5 === 0x03.B(5)) |
      (funct5 === 0x04.B(5)) | (funct5 === 0x08.B(5)) | (funct5 === 0x0c.B(5)) |
      (funct5 === 0x10.B(5)) | (funct5 === 0x14.B(5)) |
      (funct5 === 0x18.B(5)) | (funct5 === 0x1c.B(5))
    val isAtomic = parameter.enableA.B & (opcode === 0x2f.B(7)) & amoWidthOk & amoOpValid
    val isLr     = isAtomic & (funct5 === 0x02.B(5))

    // RV64F / D / Zfa / Zfhmin / Zfh / Zfbfmin (all gated by mstatus.FS != 0 via fpEnabled).
    val hasHalfMem = parameter.enableZfhmin || parameter.enableZfh || parameter.enableZfbfmin
    val hasHalfCvt = parameter.enableZfhmin || parameter.enableZfh
    val fpMemWidthOk = (parameter.enableF.B & (funct3 === 2.B(3))) |
      (parameter.enableD.B & (funct3 === 3.B(3))) |
      (hasHalfMem.B & (funct3 === 1.B(3)))
    val isFpLd = fpEnabled & (opcode === 0x07.B(7)) & fpMemWidthOk
    val isFpSt = fpEnabled & (opcode === 0x27.B(7)) & fpMemWidthOk

    val fmtSD      = (parameter.enableF.B & (fmt === 0.B(2))) | (parameter.enableD.B & (fmt === 1.B(2)))
    val fmtCompute = fmtSD | (parameter.enableZfh.B & (fmt === 2.B(2)))
    val rmValid    = (funct3.asUInt <= 4.U(3)) | ((funct3 === 7.B(3)) & (csrFrm <= 4.U(3)))
    val effRm      = (funct3 === 7.B(3)).?(csrFrm, funct3.asUInt)

    val isFmaOp = (opcode === 0x43.B(7)) | (opcode === 0x47.B(7)) | (opcode === 0x4b.B(7)) | (opcode === 0x4f.B(7))
    val isFma   = fpEnabled & isFmaOp & fmtCompute & rmValid

    val isOpFpBase = fpEnabled & (opcode === 0x53.B(7))
    val isFpBinArith = isOpFpBase & fmtCompute & rmValid &
      ((funct5 === 0x00.B(5)) | (funct5 === 0x01.B(5)) | (funct5 === 0x02.B(5)) | (funct5 === 0x03.B(5)))
    val isFpSqrt   = isOpFpBase & fmtCompute & rmValid & (funct5 === 0x0b.B(5)) & (rs2 === 0.U(5))
    val isFpSgnj   = isOpFpBase & fmtCompute & (funct5 === 0x04.B(5)) & (funct3.asUInt <= 2.U(3))
    val isFpMinMax = isOpFpBase & fmtCompute & (funct5 === 0x05.B(5)) &
      ((funct3.asUInt <= 1.U(3)) | (parameter.enableZfa.B & ((funct3 === 2.B(3)) | (funct3 === 3.B(3)))))

    val isCvtSD   = parameter.enableD.B & (((fmt === 0.B(2)) & (rs2 === 1.U(5))) | ((fmt === 1.B(2)) & (rs2 === 0.U(5))))
    val isCvtHalf = hasHalfCvt.B & (
      ((fmt === 0.B(2)) & (rs2 === 2.U(5))) | ((fmt === 2.B(2)) & (rs2 === 0.U(5))) |
      (parameter.enableD.B & (((fmt === 1.B(2)) & (rs2 === 2.U(5))) | ((fmt === 2.B(2)) & (rs2 === 1.U(5)))))
    )
    val isCvtBf16 = parameter.enableZfbfmin.B & (
      ((fmt === 0.B(2)) & (rs2 === 6.U(5))) | ((fmt === 2.B(2)) & (rs2 === 8.U(5)))
    )
    val isZfaRound = parameter.enableZfa.B & fmtCompute & ((rs2 === 4.U(5)) | (rs2 === 5.U(5)))
    val isFpCvtFp  = isOpFpBase & (funct5 === 0x08.B(5)) & rmValid & (isCvtSD | isCvtHalf | isCvtBf16 | isZfaRound)

    val isFpCmp = isOpFpBase & fmtCompute & (funct5 === 0x14.B(5)) &
      ((funct3.asUInt <= 2.U(3)) | (parameter.enableZfa.B & ((funct3 === 4.B(3)) | (funct3 === 5.B(3)))))

    val isFpCvtToInt = isOpFpBase & (funct5 === 0x18.B(5)) & (
      (fmtCompute & (rs2 <= 3.U(5)) & rmValid) |
      (parameter.enableZfa.B & parameter.enableD.B & (fmt === 1.B(2)) & (rs2 === 8.U(5)) & (funct3 === 1.B(3)))
    )
    val isFpCvtFromInt = isOpFpBase & fmtCompute & (funct5 === 0x1a.B(5)) & (rs2 <= 3.U(5)) & rmValid

    val fmtMvOk   = fmtSD | (hasHalfMem.B & (fmt === 2.B(2)))
    val fmtFliOk  = fmtSD | (hasHalfCvt.B & (fmt === 2.B(2)))
    val isFpMvToX = isOpFpBase & fmtMvOk & (funct5 === 0x1c.B(5)) & (rs2 === 0.U(5)) & (funct3 === 0.B(3))
    val isFpClass = isOpFpBase & fmtCompute & (funct5 === 0x1c.B(5)) & (rs2 === 0.U(5)) & (funct3 === 1.B(3))
    val isFpMvFrX = isOpFpBase & fmtMvOk & (funct5 === 0x1e.B(5)) & (rs2 === 0.U(5)) & (funct3 === 0.B(3))
    val isFpFli   = isOpFpBase & parameter.enableZfa.B & fmtFliOk & (funct5 === 0x1e.B(5)) & (rs2 === 1.U(5)) & (funct3 === 0.B(3))

    val isFpCompute  = isFma | isFpBinArith | isFpSqrt | isFpSgnj | isFpMinMax | isFpCvtFp |
      isFpCmp | isFpCvtToInt | isFpCvtFromInt | isFpMvToX | isFpClass | isFpMvFrX | isFpFli
    val fpUsesIntRs1 = isFpCvtFromInt | isFpMvFrX
    val fpUsesFrs1   = isFma | isFpBinArith | isFpSqrt | isFpSgnj | isFpMinMax | isFpCvtFp |
      isFpCmp | isFpCvtToInt | isFpMvToX | isFpClass
    val fpUsesFrs2   = isFma | isFpBinArith | isFpSgnj | isFpMinMax | isFpCmp
    val fpUsesFrs3   = isFma
    val fpWritesInt  = isFpCmp | isFpCvtToInt | isFpMvToX | isFpClass
    val fpWritesFrd  = isFpLd | (isFpCompute & !fpWritesInt)

    // RVV 1.0 vector instructions (exact legality, SEW/LMUL, and VS == Off checks execute in DitDahA3VectorTop).
    val isOpV             = parameter.enableVector.B & (opcode === 0x57.B(7))
    val isVset            = isOpV & (funct3 === 7.B(3))
    val isVsetvli         = isVset & !b.bit(31)
    val isVsetivli        = isVset & (b.bits(31, 30) === 3.B(2))
    val isVsetvl          = isVset & (funct7 === 0x40.B(7))
    val isVecArith        = isOpV & (funct3 =/= 7.B(3))
    val vecArithUsesRs1   = isVecArith & ((funct3 === 4.B(3)) | (funct3 === 6.B(3)))
    val vecArithUsesFrs1  = isVecArith & (funct3 === 5.B(3))
    val vecArithWritesRd  = isVecArith & (funct3 === 2.B(3)) & (funct6 === 0x10.B(6)) &
      ((rs1 === 0.U(5)) | (rs1 === 16.U(5)) | (rs1 === 17.U(5)))
    val vecArithWritesFrd = isVecArith & (funct3 === 1.B(3)) & (funct6 === 0x10.B(6)) & (rs1 === 0.U(5))
    val vecArithWritesVd  = isVecArith & !vecArithWritesRd & !vecArithWritesFrd
    val vecArithReadsVs1  = isVecArith & ((funct3 === 0.B(3)) | (funct3 === 1.B(3)) | (funct3 === 2.B(3)))
    val vecArithReadsVs2  = isVecArith

    val vecMemWidthOk = (funct3 === 0.B(3)) | (funct3 === 5.B(3)) | (funct3 === 6.B(3)) | (funct3 === 7.B(3))
    val isVecLd       = parameter.enableVector.B & (opcode === 0x07.B(7)) & vecMemWidthOk
    val isVecSt       = parameter.enableVector.B & (opcode === 0x27.B(7)) & vecMemWidthOk
    val isVector      = isOpV | isVecLd | isVecSt
    val vecUsesRs1    = (isVset & (isVsetvli | isVsetvl)) | vecArithUsesRs1 | isVecLd | isVecSt
    val vecUsesRs2    = (isVset & isVsetvl) | ((isVecLd | isVecSt) & (mop === 2.B(2)))
    val vecWritesRd   = (isVset & (isVsetvli | isVsetivli | isVsetvl)) | vecArithWritesRd

    // Fence / Zicbom / Zicboz / Zicsr / Zimop / Zawrs / Privileged system instructions.
    val isFence    = (opcode === 0x0f.B(7)) & (funct3 === 0.B(3))
    val isFenceI   = (opcode === 0x0f.B(7)) & (funct3 === 1.B(3))
    val isCboBase  = (opcode === 0x0f.B(7)) & (funct3 === 2.B(3)) & (rd === 0.U(5)) & (b.bits(31, 23) === 0.B(9))
    val isCboInval = parameter.enableZicbom.B & isCboBase & (b.bits(22, 20) === 0.B(3))
    val isCboClean = parameter.enableZicbom.B & isCboBase & (b.bits(22, 20) === 1.B(3))
    val isCboFlush = parameter.enableZicbom.B & isCboBase & (b.bits(22, 20) === 2.B(3))
    val isCboZero  = parameter.enableZicboz.B & isCboBase & (b.bits(22, 20) === 4.B(3))
    val isCbo      = isCboInval | isCboClean | isCboFlush | isCboZero
    val cboAmoOp   = isCboZero.?(
      DitDahA3Op.AmoCboZero.U(5),
      isCboFlush.?(
        DitDahA3Op.AmoCboFlush.U(5),
        isCboClean.?(DitDahA3Op.AmoCboClean.U(5), DitDahA3Op.AmoCboInval.U(5))
      )
    )
    val isZimopR  = (b & BigInt(0xb3c0707fL).B(32)) === BigInt(0x81c04073L).B(32)
    val isZimopRr = (b & BigInt(0xb200707fL).B(32)) === BigInt(0x82004073L).B(32)
    val isZimop   = isZimopR | isZimopRr
    val isEcall  = insn === 0x00000073.U(32)
    val isEbreak = insn === 0x00100073.U(32)
    val isMret   = insn === 0x30200073.U(32)
    val isSret   = parameter.enableSupervisor.B & (insn === 0x10200073.U(32))
    val isMnret  = parameter.enableSmrnmi.B & (insn === 0x70200073.U(32))
    val isDret   = parameter.enableDebug.B & (insn === 0x7b200073.U(32))
    val isWfi    = insn === 0x10500073.U(32)
    val isWrs    = (insn === 0x00d00073.U(32)) | (insn === 0x01d00073.U(32))
    val isSfence = parameter.enableSupervisor.B & (opcode === 0x73.B(7)) & (funct3 === 0.B(3)) & (rd === 0.U(5)) & (
      (funct7 === 0x09.B(7)) |
      (parameter.enableSvinval.B & (funct7 === 0x0b.B(7))) |
      (parameter.enableSvinval.B & (rs1 === 0.U(5)) & ((insn === 0x18000073.U(32)) | (insn === 0x18100073.U(32)))) |
      (parameter.enableHypervisor.B & (
        (funct7 === 0x11.B(7)) | (funct7 === 0x31.B(7)) |
        (parameter.enableSvinval.B & ((funct7 === 0x13.B(7)) | (funct7 === 0x33.B(7))))
      ))
    )
    val sfenceUsesRegs = isSfence & (insn =/= 0x18000073.U(32)) & (insn =/= 0x18100073.U(32))
    val isCsr = (opcode === 0x73.B(7)) &
      ((funct3 === 1.B(3)) | (funct3 === 2.B(3)) | (funct3 === 3.B(3)) |
       (funct3 === 5.B(3)) | (funct3 === 6.B(3)) | (funct3 === 7.B(3)))
    val isCsrImm = isCsr & funct3.bit(2)

    // Hypervisor virtual-machine load/store instructions (HLV.*, HLVX.*, HSV.*).
    val isHypBase = parameter.enableHypervisor.B & (opcode === 0x73.B(7)) & (funct3 === 4.B(3))
    val isHlvB    = (funct7 === 0x30.B(7)) & ((rs2 === 0.U(5)) | (rs2 === 1.U(5)))
    val isHlvH    = (funct7 === 0x32.B(7)) & ((rs2 === 0.U(5)) | (rs2 === 1.U(5)) | (rs2 === 3.U(5)))
    val isHlvW    = (funct7 === 0x34.B(7)) & ((rs2 === 0.U(5)) | (rs2 === 1.U(5)) | (rs2 === 3.U(5)))
    val isHlvD    = (funct7 === 0x36.B(7)) & (rs2 === 0.U(5))
    val isHsvOp   = ((funct7 === 0x31.B(7)) | (funct7 === 0x33.B(7)) | (funct7 === 0x35.B(7)) | (funct7 === 0x37.B(7))) & (rd === 0.U(5))
    val isHlv     = isHypBase & (isHlvB | isHlvH | isHlvW | isHlvD)
    val isHsv     = isHypBase & isHsvOp
    val isHypMem  = isHlv | isHsv
    val hypVirtual = !fetchFault & isHypMem & virtualMode
    val hypIllegal = !fetchFault & isHypMem & !virtualMode & (privilege === 0.U(2)) & !hstatusHu.getOrElse(false.B)
    val cboInvalOk = cboInvalLegal.getOrElse(true.B)
    val cboCleanOk = cboCleanLegal.getOrElse(true.B)
    val cboZeroOk  = cboZeroLegal.getOrElse(true.B)
    val cboTrap    = !fetchFault & (
      (isCboInval & !cboInvalOk) |
      ((isCboClean | isCboFlush) & !cboCleanOk) |
      (isCboZero & !cboZeroOk)
    )
    val cboVirtual = cboTrap & (
      (isCboInval & cboInvalVirtual.getOrElse(false.B)) |
      ((isCboClean | isCboFlush) & cboCleanVirtual.getOrElse(false.B)) |
      (isCboZero & cboZeroVirtual.getOrElse(false.B))
    )
    val cboIllegal = cboTrap & !cboVirtual
    val hypAmoOp  = isHsv.?(
      DitDahA3Op.AmoHsv.U(5),
      (rs2 === 3.U(5)).?(
        DitDahA3Op.AmoHlvx.U(5),
        (rs2 === 1.U(5)).?(DitDahA3Op.AmoHlvU.U(5), DitDahA3Op.AmoHlvS.U(5))
      )
    )

    val isLoad  = isIntLd | isFpLd
    val isStore = isIntSt | isFpSt

    val knownValid = isLui | isAuipc | isJal | isJalr | isBranch | isLoad | isStore | isAtomic | isHypMem | isCbo |
      isOpImm | isOpImm32 | isOp | isOp32 | isBitManip | isMdu | isFpCompute | isVector |
      isFence | isFenceI | isZimop | isEcall | isEbreak | isMret | isSret | isMnret | isDret | isWfi | isWrs | isSfence | isCsr

    val isVirtTrap = hypVirtual | cboVirtual
    val isIllegal  = !fetchFault & (!knownValid | hypIllegal | cboIllegal)
    val isTrap     = fetchFault | isEcall | isEbreak | isVirtTrap | isIllegal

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
    uop.execInsn := fetchFault.?(0.U(32), insn)
    uop.insnLen2 := fetchFault.?(false.B, insnLen2.getOrElse(false.B))

    uop.execUnit := DitDahA3Op.UnitAlu.U(3)
    when(isLoad | isStore) { uop.execUnit := DitDahA3Op.UnitLsu.U(3) }
    when(isJal | isJalr | isBranch) { uop.execUnit := DitDahA3Op.UnitBr.U(3) }
    when(isMdu) { uop.execUnit := DitDahA3Op.UnitMdu.U(3) }
    when(isFpCompute) { uop.execUnit := DitDahA3Op.UnitFp.U(3) }
    when(isVector) { uop.execUnit := DitDahA3Op.UnitVec.U(3) }
    when(isTrap | isFence | isFenceI | isAtomic | isHypMem | isCbo | isCsr | isMret | isSret | isMnret | isDret | isWfi | isWrs | isSfence) {
      uop.execUnit := DitDahA3Op.UnitSys.U(3)
    }

    uop.aluOp      := (isLui | isZimop).?(DitDahA3Op.AluCopyB.U(4), isAuipc.?(DitDahA3Op.AluAddPc.U(4), aluFromF3))
    uop.isBitManip := !isTrap & isBitManip
    uop.isWord     := isOpImm32 | isOp32 | isMdu32
    uop.useImm     := isLui | isAuipc | isOpImm | isOpImm32 | isZimop
    val rdIsLink  = (rd === 1.U(5)) | (rd === 5.U(5))
    val rs1IsLink = (rs1 === 1.U(5)) | (rs1 === 5.U(5))
    uop.brOp         := isMdu.?(funct3.asUInt, brFromF3)
    uop.isBranch     := !isTrap & (isJal | isJalr | isBranch)
    uop.isCondBranch := !isTrap & isBranch
    uop.isCall       := !isTrap & (isJal | isJalr) & rdIsLink
    uop.isRet        := !isTrap & isJalr & rs1IsLink & (!rdIsLink | (rd =/= rs1))
    uop.predTaken    := false.B
    uop.predTarget   := 0.U(64)
    uop.ftqPtr       := 0.U(ftqPtrBits)
    uop.ftqEnd       := false.B
    uop.isLoad       := !isTrap & isLoad
    uop.isStore      := !isTrap & isStore
    uop.isFpMem      := !isTrap & (isFpLd | isFpSt)
    uop.isFence      := !isTrap & isFence
    uop.isFenceI     := !isTrap & isFenceI
    uop.isAtomic     := !isTrap & (isAtomic | isHypMem | isCbo)
    uop.amoOp        := isCbo.?(cboAmoOp, isHypMem.?(hypAmoOp, funct5.asUInt))
    uop.memSize      := isCbo.?(3.U(2), isHypMem.?(funct7.bits(2, 1).asUInt, funct3.bits(1, 0).asUInt))
    uop.memUnsigned  := isFpLd | funct3.bit(2)
    uop.isSys        := isTrap | isFence | isFenceI | isCsr | isMret | isSret | isMnret | isDret | isWfi | isWrs | isSfence
    uop.isCsr        := !isTrap & isCsr
    uop.isMret       := !isTrap & isMret
    uop.isSret       := !isTrap & isSret
    uop.isMnret      := !isTrap & isMnret
    uop.isDret       := !isTrap & isDret
    uop.isEbreak     := !fetchFault & isEbreak
    uop.isWfi        := !isTrap & (isWfi | isWrs)
    uop.isSfence     := !isTrap & isSfence
    uop.fpRm         := effRm

    val rawUsesRs1 = !isTrap & (
      isJalr | isBranch | isLoad | isStore | isAtomic | isHypMem | isCbo | isOpImm | isOpImm32 | isOp | isOp32 |
      isBitManip | isMdu | fpUsesIntRs1 | vecUsesRs1 | (isCsr & !isCsrImm) | sfenceUsesRegs
    )
    val rawUsesRs2 = !isTrap & (
      isBranch | isIntSt | (isAtomic & !isLr) | isHsv | isOp | isOp32 | bmUsesRs2 | isMdu | vecUsesRs2 | sfenceUsesRegs
    )
    val rawWritesRd = !isTrap & (
      isLui | isAuipc | isJal | isJalr | isIntLd | isAtomic | isHlv | isOpImm | isOpImm32 | isOp | isOp32 |
      isBitManip | isMdu | fpWritesInt | vecWritesRd | isZimop | isCsr
    ) & (rd =/= 0.U(5))

    val rawUsesFrs1  = !isTrap & (fpUsesFrs1 | vecArithUsesFrs1)
    val rawUsesFrs2  = !isTrap & (fpUsesFrs2 | isFpSt)
    val rawUsesFrs3  = !isTrap & fpUsesFrs3
    val rawWritesFrd = !isTrap & (fpWritesFrd | vecArithWritesFrd)

    val rawVecWritesVd = !isTrap & (vecArithWritesVd | isVecLd)
    val rawVecReadsVs1 = !isTrap & vecArithReadsVs1
    val rawVecReadsVs2 = !isTrap & (vecArithReadsVs2 | ((isVecLd | isVecSt) & ((mop === 1.B(2)) | (mop === 3.B(2)))))

    uop.rs1       := rawUsesRs1.?(rs1, 0.U(5))
    uop.rs2       := rawUsesRs2.?(rs2, 0.U(5))
    uop.rd        := rawWritesRd.?(rd, 0.U(5))
    uop.frs1      := rawUsesFrs1.?(rs1, 0.U(5))
    uop.frs2      := rawUsesFrs2.?(rs2, 0.U(5))
    uop.frs3      := rawUsesFrs3.?(rs3, 0.U(5))
    uop.frd       := rawWritesFrd.?(rd, 0.U(5))
    uop.usesRs1   := rawUsesRs1 & (rs1 =/= 0.U(5))
    uop.usesRs2   := rawUsesRs2 & (rs2 =/= 0.U(5))
    uop.usesFrs1  := rawUsesFrs1
    uop.usesFrs2  := rawUsesFrs2
    uop.usesFrs3     := rawUsesFrs3
    uop.fpUsesIntRs1 := !isTrap & fpUsesIntRs1
    uop.writesRd     := rawWritesRd
    uop.writesFrd    := rawWritesFrd
    uop.isVector     := !isTrap & isVector
    uop.vecIsLoad    := !isTrap & isVecLd
    uop.vecIsStore   := !isTrap & isVecSt
    uop.vecIsVset    := !isTrap & isVset
    uop.vecWritesVd  := rawVecWritesVd
    uop.vecVd        := (!isTrap & isVector).?(rd, 0.U(5))
    uop.vecVs1       := rawVecReadsVs1.?(rs1, 0.U(5))
    uop.vecVs2       := rawVecReadsVs2.?(rs2, 0.U(5))
    uop.vecReadsVs1  := rawVecReadsVs1
    uop.vecReadsVs2  := rawVecReadsVs2

    uop.imm := immI
    when(isStore) { uop.imm := immS }
    when(isBranch) { uop.imm := immB }
    when(isJal) { uop.imm := immJ }
    when(isLui | isAuipc) { uop.imm := immU }
    when(isZimop | isCbo) { uop.imm := 0.U(64) }

    val ecallCause = Wire(UInt(6))
    ecallCause := DitDahA3Op.CauseEcallM.U(6)
    when(privilege === 0.U(2)) { ecallCause := DitDahA3Op.CauseEcallU.U(6) }
    when(privilege === 1.U(2)) {
      ecallCause := virtualMode.?(DitDahA3Op.CauseEcallVs.U(6), DitDahA3Op.CauseEcallS.U(6))
    }

    uop.trap := isTrap
    val effFetchCause = fetchCause.getOrElse(DitDahA3Op.CauseInsnAccessFault.U(6))
    uop.trapCause := fetchFault.?(
      effFetchCause,
      isEcall.?(
        ecallCause,
        isEbreak.?(
          DitDahA3Op.CauseBreakpoint.U(6),
          isVirtTrap.?(DitDahA3Op.CauseVirtualInsn.U(6), DitDahA3Op.CauseIllegalInsn.U(6))
        )
      )
    )
    val reportedInsn = rawInsn.getOrElse(insn)
    val effFetchTval = fetchTval.getOrElse(pc)
    uop.trapTval     := fetchFault.?(effFetchTval, isEbreak.?(pc, (isIllegal | isVirtTrap).?((0.B(32) ## reportedInsn.asBits).asUInt, 0.U(64))))
    uop.trapGaddr    := fetchFault.?(fetchGaddr.getOrElse(0.U(64)), 0.U(64))
    uop.trapImplicit := fetchFault & fetchImplicit.getOrElse(false.B)
    uop

  def emitFormal(
    parameter: DitDahA3Parameter,
    insn: Referable[UInt],
    fetchFault: Referable[Bool],
    fpEnabled: Referable[Bool],
    csrFrm: Referable[UInt],
    uop: Referable[DecodedUop]
  )(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope, Seq[LayerTree],
    sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    val b       = insn.asBits
    val opcode  = b.bits(6, 0)
    val rd      = b.bits(11, 7).asUInt
    val funct3  = b.bits(14, 12)
    val rs1     = b.bits(19, 15).asUInt
    val rs2     = b.bits(24, 20).asUInt
    val fmt     = b.bits(26, 25)
    val funct5  = b.bits(31, 27)
    val rmValid = (funct3.asUInt <= 4.U(3)) | ((funct3 === 7.B(3)) & (csrFrm <= 4.U(3)))

    val isWfi    = insn === 0x10500073.U(32)
    val isWrsNto = insn === 0x00d00073.U(32)
    val isWrsSto = insn === 0x01d00073.U(32)
    val isCboInv = (b & BigInt(0xfff07fffL).B(32)) === BigInt(0x0000200fL).B(32)
    val isCboCln = (b & BigInt(0xfff07fffL).B(32)) === BigInt(0x0010200fL).B(32)
    val isCboFls = (b & BigInt(0xfff07fffL).B(32)) === BigInt(0x0020200fL).B(32)
    val isCboRsv = (b & BigInt(0xfff07fffL).B(32)) === BigInt(0x0030200fL).B(32)
    val isCboZro = (b & BigInt(0xfff07fffL).B(32)) === BigInt(0x0040200fL).B(32)
    val isZbcOp  = ((b & BigInt(0xfe00707fL).B(32)) === BigInt(0x0a001033L).B(32)) |
      ((b & BigInt(0xfe00707fL).B(32)) === BigInt(0x0a002033L).B(32)) |
      ((b & BigInt(0xfe00707fL).B(32)) === BigInt(0x0a003033L).B(32))
    val isBf16S  = (opcode === 0x53.B(7)) & (funct5 === 0x08.B(5)) & (fmt === 2.B(2)) & (rs2 === 8.U(5))
    val isSBf16  = (opcode === 0x53.B(7)) & (funct5 === 0x08.B(5)) & (fmt === 0.B(2)) & (rs2 === 6.U(5))
    val isFaddH  = (opcode === 0x53.B(7)) & (funct5 === 0x00.B(5)) & (fmt === 2.B(2))
    val isFclsH  = (opcode === 0x53.B(7)) & (funct5 === 0x1c.B(5)) & (fmt === 2.B(2)) & (rs2 === 0.U(5)) & (funct3 === 1.B(3))

    DitDahA3Formal.safety(parameter) {
      DitDahA3Formal.assertActive(
        !uop.trap | (!uop.isLoad & !uop.isStore & !uop.isAtomic & !uop.isCsr & !uop.isWfi &
          !uop.isSfence & !uop.writesRd & !uop.writesFrd & !uop.isVector),
        "dec_trap_clears_side_effects"
      )
      DitDahA3Formal.assertActive(!uop.trap | (uop.execUnit === DitDahA3Op.UnitSys.U(3)), "dec_trap_unit_sys")
      DitDahA3Formal.assertActive(!uop.writesRd | (uop.rd =/= 0.U(5)), "dec_x0_no_write")
      DitDahA3Formal.assertActive(!uop.usesRs1 | (uop.rs1 =/= 0.U(5)), "dec_x0_no_rs1")
      DitDahA3Formal.assertActive(!uop.usesRs2 | (uop.rs2 =/= 0.U(5)), "dec_x0_no_rs2")

      DitDahA3Formal.assertActive(
        !(!fetchFault & (isWfi | isWrsNto | isWrsSto)) |
          (!uop.trap & uop.isWfi & uop.isSys & (uop.execUnit === DitDahA3Op.UnitSys.U(3)) &
            !uop.writesRd & !uop.usesRs1 & !uop.usesRs2),
        "dec_wfi_wrs_contract"
      )
      DitDahA3Formal.assertActive(
        !(!fetchFault & isCboRsv) | (uop.trap & (uop.trapCause === DitDahA3Op.CauseIllegalInsn.U(6))),
        "dec_cbo_reserved_illegal"
      )

      if parameter.enableZicbom then
        val cboM = isCboInv | isCboCln | isCboFls
        val expOp = isCboFls.?(
          DitDahA3Op.AmoCboFlush.U(5),
          isCboCln.?(DitDahA3Op.AmoCboClean.U(5), DitDahA3Op.AmoCboInval.U(5))
        )
        DitDahA3Formal.assertActive(
          !(!fetchFault & cboM) |
            (!uop.trap & uop.isAtomic & (uop.amoOp === expOp) & (uop.execUnit === DitDahA3Op.UnitSys.U(3)) &
              (uop.memSize === 3.U(2)) & (uop.usesRs1 === (rs1 =/= 0.U(5))) & !uop.usesRs2 & !uop.writesRd),
          "dec_zicbom_contract"
        )
      if parameter.enableZicboz then
        DitDahA3Formal.assertActive(
          !(!fetchFault & isCboZro) |
            (!uop.trap & uop.isAtomic & (uop.amoOp === DitDahA3Op.AmoCboZero.U(5)) &
              (uop.execUnit === DitDahA3Op.UnitSys.U(3)) & (uop.memSize === 3.U(2)) &
              (uop.usesRs1 === (rs1 =/= 0.U(5))) & !uop.usesRs2 & !uop.writesRd),
          "dec_zicboz_contract"
        )
      if parameter.enableZbc then
        DitDahA3Formal.assertActive(
          !(!fetchFault & isZbcOp) |
            (!uop.trap & uop.isBitManip & (uop.execUnit === DitDahA3Op.UnitAlu.U(3)) &
              (uop.usesRs1 === (rs1 =/= 0.U(5))) & (uop.usesRs2 === (rs2 =/= 0.U(5))) &
              (uop.writesRd === (rd =/= 0.U(5)))),
          "dec_zbc_contract"
        )
      if parameter.enableZfbfmin then
        val isBfCvt = isBf16S | isSBf16
        DitDahA3Formal.assertActive(
          !(!fetchFault & isBfCvt & fpEnabled & rmValid) |
            (!uop.trap & (uop.execUnit === DitDahA3Op.UnitFp.U(3)) & uop.usesFrs1 & !uop.usesFrs2 & uop.writesFrd & !uop.writesRd),
          "dec_zfbfmin_contract"
        )
        DitDahA3Formal.assertActive(!(!fetchFault & isBfCvt & !fpEnabled) | uop.trap, "dec_zfbfmin_fs_off_trap")
      if parameter.enableZfh then
        DitDahA3Formal.assertActive(
          !(!fetchFault & isFaddH & fpEnabled & rmValid) |
            (!uop.trap & (uop.execUnit === DitDahA3Op.UnitFp.U(3)) & uop.usesFrs1 & uop.usesFrs2 & uop.writesFrd & !uop.writesRd),
          "dec_zfh_fadd_contract"
        )
        DitDahA3Formal.assertActive(
          !(!fetchFault & isFclsH & fpEnabled) |
            (!uop.trap & (uop.execUnit === DitDahA3Op.UnitFp.U(3)) & uop.usesFrs1 & !uop.writesFrd & (uop.writesRd === (rd =/= 0.U(5)))),
          "dec_zfh_fclass_contract"
        )
        DitDahA3Formal.assertActive(!(!fetchFault & (isFaddH | isFclsH) & !fpEnabled) | uop.trap, "dec_zfh_fs_off_trap")
    }

    DitDahA3Formal.cover(parameter) {
      DitDahA3Formal.coverActive(!fetchFault & isWrsNto, "cov_dec_wrs_nto")
      DitDahA3Formal.coverActive(!fetchFault & isWrsSto, "cov_dec_wrs_sto")
      if parameter.enableZicbom then DitDahA3Formal.coverActive(!fetchFault & isCboInv, "cov_dec_cbo_inval")
      if parameter.enableZicboz then DitDahA3Formal.coverActive(!fetchFault & isCboZro, "cov_dec_cbo_zero")
      if parameter.enableZbc then DitDahA3Formal.coverActive(!fetchFault & isZbcOp, "cov_dec_zbc")
      if parameter.enableZfh then DitDahA3Formal.coverActive(!fetchFault & isFaddH & fpEnabled & rmValid, "cov_dec_zfh_fadd_h")
      if parameter.enableZfbfmin then
        DitDahA3Formal.coverActive(!fetchFault & isBf16S & fpEnabled & rmValid, "cov_dec_zfbfmin_bf16_s")
        DitDahA3Formal.coverActive(!fetchFault & isSBf16 & fpEnabled & rmValid, "cov_dec_zfbfmin_s_bf16")
    }

class DitDahA3DecodeUnitIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock       = Flipped(Clock())
  val reset       = Flipped(Reset())
  val valid       = Flipped(Bool())
  val pc          = Flipped(UInt(64))
  val insn        = Flipped(UInt(32))
  val fetchFault  = Flipped(Bool())
  val privilege   = Flipped(UInt(2))
  val virtualMode = Flipped(Bool())
  val fpEnabled   = Flipped(Bool())
  val csrFrm      = Flipped(UInt(3))
  val hstatusHu   = Flipped(Bool())
  val uop         = Aligned(new DecodedUop(parameter.ftqPtrBits))

@generator
object DitDahA3DecodeUnit
    extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3DecodeUnitIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3DecodeUnit"

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3DecodeUnitIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val uop = DitDahA3Decode.decode(
      parameter, io.valid, io.pc, io.insn, io.fetchFault,
      io.privilege, io.virtualMode, io.fpEnabled, io.csrFrm,
      hstatusHu = Some(io.hstatusHu)
    )
    io.uop :<= uop
    DitDahA3Decode.emitFormal(parameter, io.insn, io.fetchFault, io.fpEnabled, io.csrFrm, uop)
