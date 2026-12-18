// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*

class RobAllocEntry(physBits: Int, fpPhysBits: Int, vecPhysBits: Int = 6) extends Bundle:
  val valid       = Aligned(Bool())
  val done        = Aligned(Bool())
  val pc          = Aligned(UInt(64))
  val insn        = Aligned(UInt(32))
  val insnLen2    = Aligned(Bool())
  val ftqEnd      = Aligned(Bool())
  val rd          = Aligned(UInt(5))
  val writesRd    = Aligned(Bool())
  val pdst        = Aligned(UInt(physBits))
  val oldPdst     = Aligned(UInt(physBits))
  val frd         = Aligned(UInt(5))
  val writesFrd   = Aligned(Bool())
  val fpPdst      = Aligned(UInt(fpPhysBits))
  val fpOldPdst   = Aligned(UInt(fpPhysBits))
  val isVector     = Aligned(Bool())
  val vecIsStore   = Aligned(Bool())
  val vecWritesVd  = Aligned(Bool())
  val vecVd        = Aligned(UInt(5))
  val vecPhysVd    = Aligned(UInt(vecPhysBits))
  val vecOldPhysVd = Aligned(UInt(vecPhysBits))
  val isBranch    = Aligned(Bool())
  val isLoad      = Aligned(Bool())
  val isStore     = Aligned(Bool())
  val isFence     = Aligned(Bool())
  val isFenceI    = Aligned(Bool())
  val isAtomic    = Aligned(Bool())
  val isCsr       = Aligned(Bool())
  val isMret      = Aligned(Bool())
  val isSret      = Aligned(Bool())
  val isMnret     = Aligned(Bool())
  val isDret      = Aligned(Bool())
  val isEbreak    = Aligned(Bool())
  val isWfi       = Aligned(Bool())
  val isSfence    = Aligned(Bool())
  val amoOp       = Aligned(UInt(5))
  val memSize     = Aligned(UInt(2))
  val memUnsigned = Aligned(Bool())
  val prs1        = Aligned(UInt(physBits))
  val prs2        = Aligned(UInt(physBits))
  val usesRs1     = Aligned(Bool())
  val usesRs2     = Aligned(Bool())
  val imm         = Aligned(UInt(64))
  val trap        = Aligned(Bool())
  val trapCause   = Aligned(UInt(6))
  val trapTval    = Aligned(UInt(64))
  val trapGaddr   = Aligned(UInt(64))

class RobWbPort(robPtrBits: Int) extends Bundle:
  val valid      = Aligned(Bool())
  val robPtr     = Aligned(UInt(robPtrBits))
  val value      = Aligned(UInt(64))
  val fflags     = Aligned(UInt(5))
  val hasNextPc  = Aligned(Bool())
  val nextPc     = Aligned(UInt(64))
  val trap       = Aligned(Bool())
  val trapCause  = Aligned(UInt(6))
  val trapTval   = Aligned(UInt(64))
  val trapGaddr  = Aligned(UInt(64))
  val memValid   = Aligned(Bool())
  val memWrite   = Aligned(Bool())
  val memAddr    = Aligned(UInt(64))
  val memMask    = Aligned(UInt(8))
  val memData    = Aligned(UInt(64))

class RobRetireEntry(physBits: Int, fpPhysBits: Int, vecPhysBits: Int = 6) extends Bundle:
  val valid        = Aligned(Bool())
  val pc           = Aligned(UInt(64))
  val insn         = Aligned(UInt(32))
  val nextPc       = Aligned(UInt(64))
  val ftqEnd       = Aligned(Bool())
  val rd           = Aligned(UInt(5))
  val writesRd     = Aligned(Bool())
  val pdst         = Aligned(UInt(physBits))
  val oldPdst      = Aligned(UInt(physBits))
  val frd          = Aligned(UInt(5))
  val writesFrd    = Aligned(Bool())
  val fpPdst       = Aligned(UInt(fpPhysBits))
  val fpOldPdst    = Aligned(UInt(fpPhysBits))
  val isVector     = Aligned(Bool())
  val vecIsStore   = Aligned(Bool())
  val vecWritesVd  = Aligned(Bool())
  val vecVd        = Aligned(UInt(5))
  val vecPhysVd    = Aligned(UInt(vecPhysBits))
  val vecOldPhysVd = Aligned(UInt(vecPhysBits))
  val fflags    = Aligned(UInt(5))
  val value     = Aligned(UInt(64))
  val trap      = Aligned(Bool())
  val isEbreak  = Aligned(Bool())
  val trapCause = Aligned(UInt(6))
  val trapTval  = Aligned(UInt(64))
  val trapGaddr = Aligned(UInt(64))
  val memValid  = Aligned(Bool())
  val memWrite  = Aligned(Bool())
  val memAddr   = Aligned(UInt(64))
  val memMask   = Aligned(UInt(8))
  val memData   = Aligned(UInt(64))

class RobHeadLsuInfo(physBits: Int, robPtrBits: Int) extends Bundle:
  val valid       = Aligned(Bool())
  val robPtr      = Aligned(UInt(robPtrBits))
  val isLoad      = Aligned(Bool())
  val isStore     = Aligned(Bool())
  val isAtomic    = Aligned(Bool())
  val amoOp       = Aligned(UInt(5))
  val memSize     = Aligned(UInt(2))
  val memUnsigned = Aligned(Bool())
  val prs1        = Aligned(UInt(physBits))
  val prs2        = Aligned(UInt(physBits))
  val usesRs1     = Aligned(Bool())
  val usesRs2     = Aligned(Bool())
  val pdst        = Aligned(UInt(physBits))
  val writesRd    = Aligned(Bool())
  val imm         = Aligned(UInt(64))

class RobHeadSysInfo(physBits: Int, robPtrBits: Int) extends Bundle:
  val valid    = Aligned(Bool())
  val robPtr   = Aligned(UInt(robPtrBits))
  val pc       = Aligned(UInt(64))
  val insn     = Aligned(UInt(32))
  val isCsr    = Aligned(Bool())
  val isMret   = Aligned(Bool())
  val isSret   = Aligned(Bool())
  val isMnret  = Aligned(Bool())
  val isDret   = Aligned(Bool())
  val isWfi    = Aligned(Bool())
  val isSfence = Aligned(Bool())
  val prs1     = Aligned(UInt(physBits))
  val prs2     = Aligned(UInt(physBits))
  val usesRs1  = Aligned(Bool())
  val usesRs2  = Aligned(Bool())
  val pdst     = Aligned(UInt(physBits))
  val writesRd = Aligned(Bool())

class DitDahA3RobIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock = Flipped(Clock())
  val reset = Flipped(Reset())

  val alloc      = Flipped(Vec(4, new RobAllocEntry(parameter.physRegBits, parameter.fpPhysRegBits, parameter.vectorPhysRegBits)))
  val allocCount = Flipped(UInt(3))
  val allocFire  = Flipped(Bool())
  val canAlloc   = Aligned(Bool())
  val allocPtrs  = Aligned(Vec(4, UInt(parameter.robPtrBits)))

  val wb = Flipped(Vec(7, new RobWbPort(parameter.robPtrBits)))

  val branchSquash   = Flipped(Bool())
  val squashRobPtr   = Flipped(UInt(parameter.robPtrBits))
  val memViolation   = Flipped(Bool())
  val violRobPtr     = Flipped(UInt(parameter.robPtrBits))
  val fenceCanRetire = Flipped(Bool())
  val irqTake        = Flipped(Bool())
  val trigSerialize  = Option.when(parameter.debugTriggers > 0 || parameter.enableDebug)(Flipped(Bool()))
  val stepFlush      = Option.when(parameter.enableDebug)(Flipped(Bool()))
  val trigFire       = Option.when(parameter.debugTriggers > 0)(Flipped(Bool()))
  val trigDebug      = Option.when(parameter.debugTriggers > 0)(Flipped(Bool()))
  val trigTval       = Option.when(parameter.debugTriggers > 0)(Flipped(UInt(64)))

  val headPtr       = Aligned(UInt(parameter.robPtrBits))
  val tailPtr       = Aligned(UInt(parameter.robPtrBits))
  val empty         = Aligned(Bool())
  val headPc         = Aligned(UInt(64))
  val headDone       = Aligned(Bool())
  val headInsnLen2   = Aligned(Bool())
  val headMemValid   = Aligned(Bool())
  val headMemWrite   = Aligned(Bool())
  val headMemAddr    = Aligned(UInt(64))
  val headMemSize    = Aligned(UInt(2))
  val headTrap       = Aligned(Bool())
  val headAtomicDone = Aligned(Bool())
  val headIsFence    = Aligned(Bool())
  val headIsFenceI   = Aligned(Bool())
  val headIsVector   = Aligned(Bool())
  val hasBarrier    = Aligned(Bool())
  val barrierRobPtr = Aligned(UInt(parameter.robPtrBits))
  val headLsu       = Aligned(new RobHeadLsuInfo(parameter.physRegBits, parameter.robPtrBits))
  val headSys       = Aligned(new RobHeadSysInfo(parameter.physRegBits, parameter.robPtrBits))
  val retire        = Aligned(Vec(4, new RobRetireEntry(parameter.physRegBits, parameter.fpPhysRegBits, parameter.vectorPhysRegBits)))
  val retireRobPtr  = Aligned(Vec(4, UInt(parameter.robPtrBits)))
  val retireCount   = Aligned(UInt(3))
  val retireTrap    = Aligned(Bool())
  val trapFlush     = Aligned(Bool())
  val sysFlush      = Aligned(Bool())
  val sysNextPc     = Aligned(UInt(64))
  val replayFlush   = Aligned(Bool())
  val replayPc      = Aligned(UInt(64))

@generator
object DitDahA3Rob extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3RobIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3Rob"

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3RobIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val depth    = parameter.robEntries
    val ib       = parameter.robIdxBits
    val pb       = parameter.robPtrBits
    val physB    = parameter.physRegBits
    val fpPhysB  = parameter.fpPhysRegBits
    val vecPhysB = parameter.vectorPhysRegBits

    val head = RegInit(0.U(pb))
    val tail = RegInit(0.U(pb))

    val doneArr      = Seq.fill(depth)(RegInit(false.B))
    val pcArr        = Seq.fill(depth)(RegInit(0.U(64)))
    val insnArr      = Seq.fill(depth)(RegInit(0.U(32)))
    val insnLen2Arr  = Seq.fill(depth)(RegInit(false.B))
    val nextPcArr    = Seq.fill(depth)(RegInit(0.U(64)))
    val ftqEndArr    = Seq.fill(depth)(RegInit(false.B))
    val rdArr        = Seq.fill(depth)(RegInit(0.U(5)))
    val writesRdArr  = Seq.fill(depth)(RegInit(false.B))
    val pdstArr      = Seq.fill(depth)(RegInit(0.U(physB)))
    val oldPdstArr   = Seq.fill(depth)(RegInit(0.U(physB)))
    val frdArr       = Seq.fill(depth)(RegInit(0.U(5)))
    val writesFrdArr = Seq.fill(depth)(RegInit(false.B))
    val fpPdstArr       = Seq.fill(depth)(RegInit(0.U(fpPhysB)))
    val fpOldPdstArr    = Seq.fill(depth)(RegInit(0.U(fpPhysB)))
    val isVectorArr     = Seq.fill(depth)(RegInit(false.B))
    val vecIsStoreArr   = Seq.fill(depth)(RegInit(false.B))
    val vecWritesVdArr  = Seq.fill(depth)(RegInit(false.B))
    val vecVdArr        = Seq.fill(depth)(RegInit(0.U(5)))
    val vecPhysVdArr    = Seq.fill(depth)(RegInit(0.U(vecPhysB)))
    val vecOldPhysVdArr = Seq.fill(depth)(RegInit(0.U(vecPhysB)))
    val fflagsArr    = Seq.fill(depth)(RegInit(0.U(5)))
    val valueArr     = Seq.fill(depth)(RegInit(0.U(64)))
    val isLoadArr    = Seq.fill(depth)(RegInit(false.B))
    val isStoreArr   = Seq.fill(depth)(RegInit(false.B))
    val isFenceArr   = Seq.fill(depth)(RegInit(false.B))
    val isFenceIArr  = Seq.fill(depth)(RegInit(false.B))
    val isAtomicArr  = Seq.fill(depth)(RegInit(false.B))
    val isCsrArr     = Seq.fill(depth)(RegInit(false.B))
    val isMretArr    = Seq.fill(depth)(RegInit(false.B))
    val isSretArr    = Seq.fill(depth)(RegInit(false.B))
    val isMnretArr   = Seq.fill(depth)(RegInit(false.B))
    val isDretArr    = Seq.fill(depth)(RegInit(false.B))
    val isEbreakArr  = Seq.fill(depth)(RegInit(false.B))
    val isWfiArr     = Seq.fill(depth)(RegInit(false.B))
    val isSfenceArr  = Seq.fill(depth)(RegInit(false.B))
    val amoOpArr     = Seq.fill(depth)(RegInit(0.U(5)))
    val replayArr    = Seq.fill(depth)(RegInit(false.B))
    val memSizeArr   = Seq.fill(depth)(RegInit(0.U(2)))
    val memUnsArr    = Seq.fill(depth)(RegInit(false.B))
    val prs1Arr      = Seq.fill(depth)(RegInit(0.U(physB)))
    val prs2Arr      = Seq.fill(depth)(RegInit(0.U(physB)))
    val usesRs1Arr   = Seq.fill(depth)(RegInit(false.B))
    val usesRs2Arr   = Seq.fill(depth)(RegInit(false.B))
    val immArr       = Seq.fill(depth)(RegInit(0.U(64)))
    val trapArr      = Seq.fill(depth)(RegInit(false.B))
    val causeArr     = Seq.fill(depth)(RegInit(0.U(6)))
    val tvalArr      = Seq.fill(depth)(RegInit(0.U(64)))
    val gaddrArr     = Seq.fill(depth)(RegInit(0.U(64)))
    val memValArr    = Seq.fill(depth)(RegInit(false.B))
    val memWrArr     = Seq.fill(depth)(RegInit(false.B))
    val memAddrArr   = Seq.fill(depth)(RegInit(0.U(64)))
    val memVaddrArr  = Seq.fill(depth)(RegInit(0.U(64)))
    val memMaskArr   = Seq.fill(depth)(RegInit(0.U(8)))
    val memDataArr   = Seq.fill(depth)(RegInit(0.U(64)))

    val usedCount   = (tail - head).asBits.bits(pb - 1, 0).asUInt
    val freeSlots   = (depth.U(pb) - usedCount).asBits.bits(pb - 1, 0).asUInt
    val allocCntExt = (0.B(pb - 3) ## io.allocCount.asBits).asUInt

    io.headPtr  := head
    io.tailPtr  := tail
    io.empty    := usedCount === 0.U(pb)
    io.canAlloc := freeSlots >= allocCntExt

    for i <- 0 until 4 do
      io.allocPtrs(i) := (tail + i.U(pb)).asBits.bits(pb - 1, 0).asUInt

    def readBool(arr: Seq[Reg[Bool]], idx: Referable[UInt]): Referable[Bool] =
      val w = Wire(Bool())
      w := false.B
      for e <- 0 until depth do
        when(idx === e.U(ib)) { w := arr(e) }
      w

    def readUInt(arr: Seq[Reg[UInt]], idx: Referable[UInt], bits: Int): Referable[UInt] =
      val w = Wire(UInt(bits))
      w := 0.U(bits)
      for e <- 0 until depth do
        when(idx === e.U(ib)) { w := arr(e) }
      w

    val headIdx    = head.asBits.bits(ib - 1, 0).asUInt
    val headDone   = readBool(doneArr, headIdx)
    val headTrap   = readBool(trapArr, headIdx)
    val headLoad   = readBool(isLoadArr, headIdx)
    val headStore  = readBool(isStoreArr, headIdx)
    val headFence  = readBool(isFenceArr, headIdx)
    val headFenceI = readBool(isFenceIArr, headIdx)
    val headAtomic = readBool(isAtomicArr, headIdx)
    val headCsr    = readBool(isCsrArr, headIdx)
    val headMret   = readBool(isMretArr, headIdx)
    val headSret   = readBool(isSretArr, headIdx)
    val headMnret  = readBool(isMnretArr, headIdx)
    val headDret   = readBool(isDretArr, headIdx)
    val headWfi    = readBool(isWfiArr, headIdx)
    val headSfence = readBool(isSfenceArr, headIdx)
    val headVector = readBool(isVectorArr, headIdx)
    val headSysOp  = headCsr | headMret | headSret | headMnret | headDret | headWfi | headSfence
    val headFlushOp = headCsr | headMret | headSret | headMnret | headDret | headSfence | headFenceI
    val trigFireIn    = io.trigFire.getOrElse(false.B)
    val trigDebugIn   = io.trigDebug.getOrElse(false.B)
    val trigTrapFire  = trigFireIn & !trigDebugIn
    val stepFlushIn   = io.stepFlush.getOrElse(false.B)
    val trigSerIn     = io.trigSerialize.getOrElse(false.B) | stepFlushIn

    io.headPc         := readUInt(pcArr, headIdx, 64)
    io.headDone       := (usedCount > 0.U(pb)) & headDone
    io.headInsnLen2   := readBool(insnLen2Arr, headIdx)
    io.headMemValid   := (usedCount > 0.U(pb)) & readBool(memValArr, headIdx)
    io.headMemWrite   := readBool(memWrArr, headIdx)
    io.headMemAddr    := readUInt(memVaddrArr, headIdx, 64)
    io.headMemSize    := readUInt(memSizeArr, headIdx, 2)
    io.headTrap       := (usedCount > 0.U(pb)) & headTrap
    io.headAtomicDone := (usedCount > 0.U(pb)) & headAtomic & headDone & !headTrap
    io.headIsFence    := (usedCount > 0.U(pb)) & (headFence | headFenceI | headSfence) & !headTrap
    io.headIsFenceI   := (usedCount > 0.U(pb)) & headFenceI & !headTrap
    io.headIsVector   := (usedCount > 0.U(pb)) & headVector & !headTrap

    // Oldest live barrier (FENCE/FENCE.I/Atomic/CSR/MRET/SRET/SFENCE/VectorStore) blocks younger speculative loads.
    val hasBar = Wire(Bool())
    val barPtr = Wire(UInt(pb))
    hasBar := false.B
    barPtr := head
    for k <- (depth - 1) to 0 by -1 do
      val pK    = (head + k.U(pb)).asBits.bits(pb - 1, 0).asUInt
      val idxK  = pK.asBits.bits(ib - 1, 0).asUInt
      val liveK = k.U(pb) < usedCount
      val isBar = liveK & (
        readBool(isFenceArr, idxK) | readBool(isFenceIArr, idxK) | readBool(isAtomicArr, idxK) |
        readBool(isCsrArr, idxK) | readBool(isMretArr, idxK) | readBool(isSretArr, idxK) |
        readBool(isMnretArr, idxK) | readBool(isDretArr, idxK) |
        readBool(isSfenceArr, idxK) | readBool(vecIsStoreArr, idxK)
      )
      when(isBar) {
        hasBar := true.B
        barPtr := pK
      }
    io.hasBarrier    := hasBar
    io.barrierRobPtr := barPtr

    io.headLsu.valid       := (usedCount > 0.U(pb)) & !headDone & !headTrap & !trigFireIn & headAtomic
    io.headLsu.robPtr      := head
    io.headLsu.isLoad      := headLoad
    io.headLsu.isStore     := headStore
    io.headLsu.isAtomic    := headAtomic
    io.headLsu.amoOp       := readUInt(amoOpArr, headIdx, 5)
    io.headLsu.memSize     := readUInt(memSizeArr, headIdx, 2)
    io.headLsu.memUnsigned := readBool(memUnsArr, headIdx)
    io.headLsu.prs1        := readUInt(prs1Arr, headIdx, physB)
    io.headLsu.prs2        := readUInt(prs2Arr, headIdx, physB)
    io.headLsu.usesRs1     := readBool(usesRs1Arr, headIdx)
    io.headLsu.usesRs2     := readBool(usesRs2Arr, headIdx)
    io.headLsu.pdst        := readUInt(pdstArr, headIdx, physB)
    io.headLsu.writesRd    := readBool(writesRdArr, headIdx)
    io.headLsu.imm         := readUInt(immArr, headIdx, 64)

    io.headSys.valid    := (usedCount > 0.U(pb)) & !headDone & !headTrap & !trigFireIn & headSysOp
    io.headSys.robPtr   := head
    io.headSys.pc       := readUInt(pcArr, headIdx, 64)
    io.headSys.insn     := readUInt(insnArr, headIdx, 32)
    io.headSys.isCsr    := headCsr
    io.headSys.isMret   := headMret
    io.headSys.isSret   := headSret
    io.headSys.isMnret  := headMnret
    io.headSys.isDret   := headDret
    io.headSys.isWfi    := headWfi
    io.headSys.isSfence := headSfence
    io.headSys.prs1     := readUInt(prs1Arr, headIdx, physB)
    io.headSys.prs2     := readUInt(prs2Arr, headIdx, physB)
    io.headSys.usesRs1  := readBool(usesRs1Arr, headIdx)
    io.headSys.usesRs2  := readBool(usesRs2Arr, headIdx)
    io.headSys.pdst     := readUInt(pdstArr, headIdx, physB)
    io.headSys.writesRd := readBool(writesRdArr, headIdx)

    // 4-wide in-order retirement (traps, fences, sys-flush ops, and replays serialize on lane 0).
    val lanePtrs   = Seq.tabulate(4)(i => (head + i.U(pb)).asBits.bits(pb - 1, 0).asUInt)
    val laneIdxs   = lanePtrs.map(_.asBits.bits(ib - 1, 0).asUInt)
    val laneDone   = laneIdxs.map(readBool(doneArr, _))
    val laneTrap   = laneIdxs.map(readBool(trapArr, _))
    val laneMemV   = laneIdxs.map(readBool(memValArr, _))
    val laneFtqEnd = laneIdxs.map(readBool(ftqEndArr, _))
    val laneFence  = laneIdxs.map(idx => readBool(isFenceArr, idx) | readBool(isFenceIArr, idx) | readBool(isSfenceArr, idx))
    val laneSysSer = laneIdxs.map(idx =>
      readBool(isCsrArr, idx) | readBool(isMretArr, idx) | readBool(isSretArr, idx) |
      readBool(isMnretArr, idx) | readBool(isDretArr, idx) |
      readBool(isWfiArr, idx) | readBool(isSfenceArr, idx) | readBool(isFenceIArr, idx)
    )
    val laneReplay = laneIdxs.map(readBool(replayArr, _))
    val laneVec    = laneIdxs.map(readBool(isVectorArr, _))

    val headReplay     = (usedCount > 0.U(pb)) & laneDone(0) & !laneTrap(0) & laneReplay(0)
    val headFenceStall = (headFence | headFenceI | headSfence) & !laneTrap(0) & !io.fenceCanRetire
    val effTrap0       = laneTrap(0) | trigTrapFire

    val laneCanRet = new Array[Referable[Bool]](4)
    laneCanRet(0) = !io.irqTake & (usedCount > 0.U(pb)) & !headReplay & ((laneDone(0) & !headFenceStall) | trigTrapFire)
    for i <- 1 until 4 do
      laneCanRet(i) = laneCanRet(i - 1) & !effTrap0 & !trigSerIn & !headFlushOp & !laneFtqEnd(i - 1) & (usedCount > i.U(pb)) &
        laneDone(i) & !laneTrap(i) & !laneReplay(i) & !laneFence(i) & !laneSysSer(i) & !laneMemV(i) & !laneVec(i)

    for i <- 0 until 4 do
      val idx     = laneIdxs(i)
      val lTrap   = if i == 0 then effTrap0 else laneTrap(i)
      val lCause  = if i == 0 then trigTrapFire.?(DitDahA3Op.CauseBreakpoint.U(6), readUInt(causeArr, idx, 6)) else readUInt(causeArr, idx, 6)
      val lTval   = if i == 0 then trigTrapFire.?(io.trigTval.getOrElse(0.U(64)), readUInt(tvalArr, idx, 64)) else readUInt(tvalArr, idx, 64)
      io.retireRobPtr(i)     := lanePtrs(i)
      io.retire(i).valid     := laneCanRet(i)
      io.retire(i).pc        := readUInt(pcArr, idx, 64)
      io.retire(i).insn      := readUInt(insnArr, idx, 32)
      io.retire(i).nextPc    := readUInt(nextPcArr, idx, 64)
      io.retire(i).ftqEnd    := readBool(ftqEndArr, idx)
      io.retire(i).rd        := readUInt(rdArr, idx, 5)
      io.retire(i).writesRd  := readBool(writesRdArr, idx) & !lTrap
      io.retire(i).pdst      := readUInt(pdstArr, idx, physB)
      io.retire(i).oldPdst   := readUInt(oldPdstArr, idx, physB)
      io.retire(i).frd       := readUInt(frdArr, idx, 5)
      io.retire(i).writesFrd := readBool(writesFrdArr, idx) & !lTrap
      io.retire(i).fpPdst       := readUInt(fpPdstArr, idx, fpPhysB)
      io.retire(i).fpOldPdst    := readUInt(fpOldPdstArr, idx, fpPhysB)
      io.retire(i).isVector     := readBool(isVectorArr, idx)
      io.retire(i).vecIsStore   := readBool(vecIsStoreArr, idx)
      io.retire(i).vecWritesVd  := readBool(vecWritesVdArr, idx) & !lTrap
      io.retire(i).vecVd        := readUInt(vecVdArr, idx, 5)
      io.retire(i).vecPhysVd    := readUInt(vecPhysVdArr, idx, vecPhysB)
      io.retire(i).vecOldPhysVd := readUInt(vecOldPhysVdArr, idx, vecPhysB)
      io.retire(i).fflags    := lTrap.?(0.U(5), readUInt(fflagsArr, idx, 5))
      io.retire(i).value     := readUInt(valueArr, idx, 64)
      io.retire(i).trap      := lTrap
      io.retire(i).isEbreak  := readBool(isEbreakArr, idx) & !trigTrapFire
      io.retire(i).trapCause := lCause
      io.retire(i).trapTval  := lTval
      io.retire(i).trapGaddr := readUInt(gaddrArr, idx, 64)
      io.retire(i).memValid  := laneMemV(i)
      io.retire(i).memWrite  := readBool(memWrArr, idx)
      io.retire(i).memAddr   := readUInt(memAddrArr, idx, 64)
      io.retire(i).memMask   := readUInt(memMaskArr, idx, 8)
      io.retire(i).memData   := readUInt(memDataArr, idx, 64)

    val retCnt = Wire(UInt(3))
    retCnt := 0.U(3)
    when(laneCanRet(0)) { retCnt := 1.U(3) }
    when(laneCanRet(1)) { retCnt := 2.U(3) }
    when(laneCanRet(2)) { retCnt := 3.U(3) }
    when(laneCanRet(3)) { retCnt := 4.U(3) }

    val retireTrap = laneCanRet(0) & effTrap0
    val sysFlush   = laneCanRet(0) & !effTrap0 & (headFlushOp | stepFlushIn)
    val trapFlush  = retireTrap | io.irqTake
    val anyFlush   = trapFlush | sysFlush | headReplay
    io.retireCount := retCnt
    io.retireTrap  := retireTrap
    io.trapFlush   := trapFlush
    io.sysFlush    := sysFlush
    io.sysNextPc   := readUInt(nextPcArr, headIdx, 64)
    io.replayFlush := headReplay
    io.replayPc    := readUInt(pcArr, headIdx, 64)

    // Entry updates: allocate, replay mark, and 7-port writeback.
    val doAlloc = io.allocFire & !anyFlush & !io.branchSquash
    for e <- 0 until depth do
      val eU = e.U(ib)
      for i <- 0 until 4 do
        val hit = doAlloc & io.alloc(i).valid & (i.U(3) < io.allocCount) & (io.allocPtrs(i).asBits.bits(ib - 1, 0).asUInt === eU)
        when(hit) {
          doneArr(e)      := io.alloc(i).done
          pcArr(e)        := io.alloc(i).pc
          insnArr(e)      := io.alloc(i).insn
          insnLen2Arr(e)  := io.alloc(i).insnLen2
          nextPcArr(e)    := (io.alloc(i).pc + io.alloc(i).insnLen2.?(2.U(64), 4.U(64))).asBits.bits(63, 0).asUInt
          ftqEndArr(e)    := io.alloc(i).ftqEnd
          rdArr(e)        := io.alloc(i).rd
          writesRdArr(e)  := io.alloc(i).writesRd
          pdstArr(e)      := io.alloc(i).pdst
          oldPdstArr(e)   := io.alloc(i).oldPdst
          frdArr(e)       := io.alloc(i).frd
          writesFrdArr(e) := io.alloc(i).writesFrd
          fpPdstArr(e)       := io.alloc(i).fpPdst
          fpOldPdstArr(e)    := io.alloc(i).fpOldPdst
          isVectorArr(e)     := io.alloc(i).isVector
          vecIsStoreArr(e)   := io.alloc(i).vecIsStore
          vecWritesVdArr(e)  := io.alloc(i).vecWritesVd
          vecVdArr(e)        := io.alloc(i).vecVd
          vecPhysVdArr(e)    := io.alloc(i).vecPhysVd
          vecOldPhysVdArr(e) := io.alloc(i).vecOldPhysVd
          fflagsArr(e)    := 0.U(5)
          valueArr(e)     := 0.U(64)
          isLoadArr(e)    := io.alloc(i).isLoad
          isStoreArr(e)   := io.alloc(i).isStore
          isFenceArr(e)   := io.alloc(i).isFence
          isFenceIArr(e)  := io.alloc(i).isFenceI
          isAtomicArr(e)  := io.alloc(i).isAtomic
          isCsrArr(e)     := io.alloc(i).isCsr
          isMretArr(e)    := io.alloc(i).isMret
          isSretArr(e)    := io.alloc(i).isSret
          isMnretArr(e)   := io.alloc(i).isMnret
          isDretArr(e)    := io.alloc(i).isDret
          isEbreakArr(e)  := io.alloc(i).isEbreak
          isWfiArr(e)     := io.alloc(i).isWfi
          isSfenceArr(e)  := io.alloc(i).isSfence
          amoOpArr(e)     := io.alloc(i).amoOp
          replayArr(e)    := false.B
          memSizeArr(e)   := io.alloc(i).memSize
          memUnsArr(e)    := io.alloc(i).memUnsigned
          prs1Arr(e)      := io.alloc(i).prs1
          prs2Arr(e)      := io.alloc(i).prs2
          usesRs1Arr(e)   := io.alloc(i).usesRs1
          usesRs2Arr(e)   := io.alloc(i).usesRs2
          immArr(e)       := io.alloc(i).imm
          trapArr(e)      := io.alloc(i).trap
          causeArr(e)     := io.alloc(i).trapCause
          tvalArr(e)      := io.alloc(i).trapTval
          gaddrArr(e)     := io.alloc(i).trapGaddr
          memValArr(e)    := false.B
          memWrArr(e)     := false.B
          memAddrArr(e)   := 0.U(64)
          memVaddrArr(e)  := 0.U(64)
          memMaskArr(e)   := 0.U(8)
          memDataArr(e)   := 0.U(64)
        }
      val squashHit = !anyFlush & io.branchSquash & (io.squashRobPtr.asBits.bits(ib - 1, 0).asUInt === eU)
      when(squashHit) {
        ftqEndArr(e) := true.B
      }
      val violHit = !anyFlush & io.memViolation & (io.violRobPtr.asBits.bits(ib - 1, 0).asUInt === eU)
      when(violHit) {
        replayArr(e) := true.B
      }
      for w <- 0 until 7 do
        val wbHit = !anyFlush & io.wb(w).valid & (io.wb(w).robPtr.asBits.bits(ib - 1, 0).asUInt === eU)
        when(wbHit) {
          doneArr(e)   := true.B
          valueArr(e)  := io.wb(w).value
          fflagsArr(e) := io.wb(w).fflags
          when(io.wb(w).hasNextPc) { nextPcArr(e) := io.wb(w).nextPc }
          when(io.wb(w).trap) {
            trapArr(e)  := true.B
            causeArr(e) := io.wb(w).trapCause
            tvalArr(e)  := io.wb(w).trapTval
            gaddrArr(e) := io.wb(w).trapGaddr
          }
          when(io.wb(w).memValid) {
            memValArr(e)   := true.B
            memWrArr(e)    := io.wb(w).memWrite
            memAddrArr(e)  := io.wb(w).memAddr
            memVaddrArr(e) := io.wb(w).trapTval
            memMaskArr(e)  := io.wb(w).memMask
            memDataArr(e)  := io.wb(w).memData
          }
        }

    // Pointer transitions.
    val retCntExt  = (0.B(pb - 3) ## retCnt.asBits).asUInt
    val nextHead   = (head + retCntExt).asBits.bits(pb - 1, 0).asUInt
    val squashTail = (io.squashRobPtr + 1.U(pb)).asBits.bits(pb - 1, 0).asUInt
    when(anyFlush) {
      head := 0.U(pb)
      tail := 0.U(pb)
    }.otherwise {
      when(io.branchSquash) {
        head := nextHead
        tail := squashTail
      }.otherwise {
        head := nextHead
        when(doAlloc) {
          tail := (tail + allocCntExt).asBits.bits(pb - 1, 0).asUInt
        }
      }
    }

    // Embedded Formal SVA Layers (Assume / Safety / Cover).
    val squashAge = (io.squashRobPtr - head).asBits.bits(pb - 1, 0).asUInt
    val prevFlush = RegInit(false.B)
    prevFlush := anyFlush

    DitDahA3Formal.assume(parameter) {
      DitDahA3Formal.assumeActive(io.allocCount <= 4.U(3), "assume_alloc_count_le4")
      DitDahA3Formal.assumeActive(!io.allocFire | (io.canAlloc & (io.allocCount > 0.U(3))), "assume_alloc_legal")
      DitDahA3Formal.assumeActive(
        !io.branchSquash | ((squashAge < usedCount) & (squashAge >= retCntExt)),
        "assume_squash_in_range"
      )
      for w <- 0 until 7 do
        val wbAge = (io.wb(w).robPtr - head).asBits.bits(pb - 1, 0).asUInt
        DitDahA3Formal.assumeActive(!io.wb(w).valid | (wbAge < usedCount), s"assume_wb_in_range_$w")
    }

    DitDahA3Formal.safety(parameter) {
      DitDahA3Formal.assertActive(usedCount <= depth.U(pb), "rob_count_bounded")
      DitDahA3Formal.assertActive(retCntExt <= usedCount, "rob_retire_le_used")
      DitDahA3Formal.assertActive(retCnt <= 4.U(3), "rob_retire_le_4")
      DitDahA3Formal.assertActive(!retireTrap | (retCnt === 1.U(3)), "rob_trap_only_lane0")
      DitDahA3Formal.assertActive(!sysFlush | (retCnt === 1.U(3)), "rob_sysflush_only_lane0")
      DitDahA3Formal.assertActive(!io.irqTake | (retCnt === 0.U(3)), "rob_irq_no_retire")
      DitDahA3Formal.assertActive(!headReplay | (retCnt === 0.U(3)), "rob_replay_no_retire")
      DitDahA3Formal.assertActive((usedCount =/= 0.U(pb)) | (retCnt === 0.U(3)), "rob_empty_no_retire")
      DitDahA3Formal.assertActive(!prevFlush | (usedCount === 0.U(pb)), "rob_flush_empties")
      DitDahA3Formal.assertActive(
        !(io.branchSquash & !anyFlush) | (((squashTail - nextHead).asBits.bits(pb - 1, 0).asUInt) <= usedCount),
        "rob_squash_shrinks"
      )
    }

    DitDahA3Formal.cover(parameter) {
      DitDahA3Formal.coverActive(usedCount === depth.U(pb), "cover_rob_full")
      DitDahA3Formal.coverActive(doAlloc & (io.allocCount === 4.U(3)), "cover_rob_4alloc")
      DitDahA3Formal.coverActive(retCnt === 4.U(3), "cover_rob_4retire")
      DitDahA3Formal.coverActive(io.branchSquash & !anyFlush, "cover_rob_branch_squash")
      DitDahA3Formal.coverActive(retireTrap, "cover_rob_trap_flush")
      DitDahA3Formal.coverActive(sysFlush, "cover_rob_sys_flush")
      DitDahA3Formal.coverActive(headReplay, "cover_rob_replay_flush")
    }
