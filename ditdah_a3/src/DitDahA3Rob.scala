// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.Block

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
  val trapTval     = Aligned(UInt(64))
  val trapGaddr    = Aligned(UInt(64))
  val trapImplicit = Aligned(Bool())

class RobWbPort(robPtrBits: Int) extends Bundle:
  val valid      = Aligned(Bool())
  val robPtr     = Aligned(UInt(robPtrBits))
  val value      = Aligned(UInt(64))
  val fflags     = Aligned(UInt(5))
  val hasNextPc  = Aligned(Bool())
  val nextPc     = Aligned(UInt(64))
  val trap       = Aligned(Bool())
  val trapCause  = Aligned(UInt(6))
  val trapTval     = Aligned(UInt(64))
  val trapGaddr    = Aligned(UInt(64))
  val trapImplicit = Aligned(Bool())
  val memValid     = Aligned(Bool())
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
  val trapTval     = Aligned(UInt(64))
  val trapGaddr    = Aligned(UInt(64))
  val trapImplicit = Aligned(Bool())
  val isHypMem     = Aligned(Bool())
  val memValid     = Aligned(Bool())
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

  val wb = Flipped(Vec(DitDahA3Rob.WbPorts, new RobWbPort(parameter.robPtrBits)))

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
  private[a3] val WbPorts = 10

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
    val paB      = parameter.physicalAddressBits
    val paDwW    = paB - 3
    val sqN      = parameter.sqEntries
    val sqIdxB   = parameter.sqIdxBits
    val sqPtrB   = parameter.sqPtrBits

    val dstPhysW = Seq(
      physB,
      if parameter.enableF then fpPhysB else 1,
      if parameter.enableVector then vecPhysB else 1
    ).max
    val pcLo  = if parameter.enableC then 1 else 2
    val vaMax =
      if parameter.enableHypervisor && parameter.virtualAddressBits > 0 then parameter.virtualAddressBits + 2
      else parameter.virtualAddressBits
    val pcHi  = math.min(63, math.max(parameter.physicalAddressBits, vaMax))
    val pcW   = pcHi - pcLo + 1

    val keepFullTrace = parameter.enableTrace
    val keepNextPcArr = parameter.enableTrace || parameter.enableDebug
    val keepVaddrArr  = parameter.debugTriggers > 0
    val keepMemSize   = parameter.enableA || parameter.enableHypervisor || parameter.debugTriggers > 0
    val keepStQueue   = !keepFullTrace && parameter.enableA

    def zeroExt(x: Referable[UInt], srcW: Int, dstW: Int)(using Block): Referable[UInt] =
      if dstW == srcW then x else (0.B(dstW - srcW) ## x.asBits).asUInt

    def packPc(pc64: Referable[UInt])(using Block): Referable[UInt] =
      pc64.asBits.bits(pcHi, pcLo).asUInt

    def unpackPc(packed: Referable[UInt])(using Block): Referable[UInt] =
      val b      = packed.asBits
      val hiBits = 63 - pcHi
      val withHi: Referable[Bits] =
        if hiBits > 0 then
          val signBit = b.bit(pcW - 1)
          signBit.?(((BigInt(1) << hiBits) - 1).B(hiBits), 0.B(hiBits)) ## b
        else b
      (withHi ## 0.B(pcLo)).asUInt

    def orTreeBool(xs: Seq[Referable[Bool]])(using Block): Referable[Bool] =
      if xs.size == 1 then xs.head
      else
        val mid = xs.size / 2
        orTreeBool(xs.take(mid)) | orTreeBool(xs.drop(mid))

    def andTreeBool(xs: Seq[Referable[Bool]])(using Block): Referable[Bool] =
      if xs.size == 1 then xs.head
      else
        val mid = xs.size / 2
        andTreeBool(xs.take(mid)) & andTreeBool(xs.drop(mid))

    def orTreeBits(xs: Seq[Referable[Bits]])(using Block): Referable[Bits] =
      if xs.size == 1 then xs.head
      else
        val mid = xs.size / 2
        orTreeBits(xs.take(mid)) | orTreeBits(xs.drop(mid))

    def pickFirst[T](xs: Seq[(Referable[Bool], T)])(mux: (Referable[Bool], T, T) => T)(using Block): (Referable[Bool], T) =
      if xs.size == 1 then xs.head
      else
        val mid     = xs.size / 2
        val (lv, l) = pickFirst(xs.take(mid))(mux)
        val (rv, r) = pickFirst(xs.drop(mid))(mux)
        (lv | rv, mux(lv, l, r))

    def isPow2(n: Int): Boolean = n > 0 && (n & (n - 1)) == 0

    def muxTreeBool(xs: Seq[Referable[Bool]], sel: Referable[UInt], bit: Int)(using Block): Referable[Bool] =
      if xs.size == 1 then xs.head
      else
        val half = xs.size / 2
        val lo   = muxTreeBool(xs.take(half), sel, bit - 1)
        val hi   = muxTreeBool(xs.drop(half), sel, bit - 1)
        sel.asBits.bit(bit - 1).?(hi, lo)

    def muxTreeUInt(xs: Seq[Referable[UInt]], sel: Referable[UInt], bit: Int)(using Block): Referable[UInt] =
      if xs.size == 1 then xs.head
      else
        val half = xs.size / 2
        val lo   = muxTreeUInt(xs.take(half), sel, bit - 1)
        val hi   = muxTreeUInt(xs.drop(half), sel, bit - 1)
        sel.asBits.bit(bit - 1).?(hi, lo)

    def readBool(arr: Seq[Reg[Bool]], idx: Referable[UInt])(using Block): Referable[Bool] =
      if isPow2(depth) then muxTreeBool(arr.map[Referable[Bool]](e => e), idx, ib)
      else orTreeBool((0 until depth).map[Referable[Bool]](e => (idx === e.U(ib)) & arr(e)))

    def readUInt(arr: Seq[Reg[UInt]], idx: Referable[UInt], bits: Int)(using Block): Referable[UInt] =
      if isPow2(depth) then muxTreeUInt(arr.map[Referable[UInt]](e => e), idx, ib)
      else orTreeBits((0 until depth).map[Referable[Bits]](e => (idx === e.U(ib)).?(arr(e).asBits, 0.B(bits)))).asUInt

    def readBoolOpt(arr: Option[Seq[Reg[Bool]]], idx: Referable[UInt])(using Block): Referable[Bool] =
      arr.map(readBool(_, idx)).getOrElse(false.B)

    def readUIntOpt(arr: Option[Seq[Reg[UInt]]], idx: Referable[UInt], bits: Int)(using Block): Referable[UInt] =
      arr.map(readUInt(_, idx, bits)).getOrElse(0.U(bits))

    def readUIntSq(arr: Seq[Reg[UInt]], idx: Referable[UInt], bits: Int)(using Block): Referable[UInt] =
      if isPow2(sqN) then muxTreeUInt(arr.map[Referable[UInt]](e => e), idx, Integer.numberOfTrailingZeros(sqN))
      else orTreeBits((0 until sqN).map[Referable[Bits]](s => (idx === s.U(sqIdxB)).?(arr(s).asBits, 0.B(bits)))).asUInt

    val head = RegInit(0.U(pb))
    val tail = RegInit(0.U(pb))

    // Pre-registered pointer shadows so lane/alloc pointers and bank rows are 0-level flip-flops.
    val headPlusReg = Seq.tabulate(4)(i => RegInit(i.U(pb)))
    val tailPlusReg = Seq.tabulate(4)(i => RegInit(i.U(pb)))
    val banked4: Boolean = depth >= 8 && isPow2(depth)
    val rowW: Int = if banked4 then ib - 2 else 1
    val bankRowReg = Seq.fill(4)(RegInit(0.U(rowW)))
    val usedCountReg = RegInit(0.U(pb))
    val usedGtReg    = Seq.fill(4)(RegInit(false.B))

    // Slim per-entry ROB storage (unified destination register, canonical PC, trace-gated DV payloads).
    val doneArr       = Seq.fill(depth)(RegInit(false.B))
    val pcArr         = Seq.fill(depth)(RegInit(0.U(pcW)))
    val insnLen2Arr   = Seq.fill(depth)(RegInit(false.B))
    val ftqEndArr     = Seq.fill(depth)(RegInit(false.B))
    val dstKindArr    = Seq.fill(depth)(RegInit(0.U(2))) // 0=none, 1=Int, 2=FP, 3=Vec
    val dstArchArr    = Seq.fill(depth)(RegInit(0.U(5)))
    val dstPhysArr    = Seq.fill(depth)(RegInit(0.U(dstPhysW)))
    val dstOldPhysArr = Seq.fill(depth)(RegInit(0.U(dstPhysW)))
    val fflagsArr     = Option.when(parameter.enableF)(Seq.fill(depth)(RegInit(0.U(5))))
    val isVectorArr   = Option.when(parameter.enableVector)(Seq.fill(depth)(RegInit(false.B)))
    val vecIsStoreArr = Option.when(parameter.enableVector)(Seq.fill(depth)(RegInit(false.B)))
    val isFenceArr    = Seq.fill(depth)(RegInit(false.B))
    val isFenceIArr   = Seq.fill(depth)(RegInit(false.B))
    val isAtomicArr   = Option.when(parameter.enableA || parameter.enableHypervisor)(Seq.fill(depth)(RegInit(false.B)))
    val isCsrArr      = Seq.fill(depth)(RegInit(false.B))
    val isMretArr     = Seq.fill(depth)(RegInit(false.B))
    val isSretArr     = Option.when(parameter.enableSupervisor)(Seq.fill(depth)(RegInit(false.B)))
    val isMnretArr    = Option.when(parameter.enableSmrnmi)(Seq.fill(depth)(RegInit(false.B)))
    val isDretArr     = Option.when(parameter.enableDebug)(Seq.fill(depth)(RegInit(false.B)))
    val isEbreakArr   = Option.when(parameter.enableDebug)(Seq.fill(depth)(RegInit(false.B)))
    val isWfiArr      = Seq.fill(depth)(RegInit(false.B))
    val isSfenceArr   = Option.when(parameter.enableSupervisor)(Seq.fill(depth)(RegInit(false.B)))
    val isBarArr      = Seq.fill(depth)(RegInit(false.B))
    val amoOpArr      = Option.when(parameter.enableA || parameter.enableHypervisor)(Seq.fill(depth)(RegInit(0.U(5))))
    val replayArr     = Seq.fill(depth)(RegInit(false.B))
    val memSizeArr    = Option.when(keepMemSize)(Seq.fill(depth)(RegInit(0.U(2))))
    val prs1Arr       = Seq.fill(depth)(RegInit(0.U(physB)))
    val prs2Arr       = Seq.fill(depth)(RegInit(0.U(physB)))
    val usesRs1Arr    = Seq.fill(depth)(RegInit(false.B))
    val usesRs2Arr    = Seq.fill(depth)(RegInit(false.B))
    val trapArr       = Seq.fill(depth)(RegInit(false.B))
    val memValArr     = Seq.fill(depth)(RegInit(false.B))
    val memWrArr      = Seq.fill(depth)(RegInit(false.B))

    // Optional wide per-entry arrays (DV commit trace, debug nextPc, or Sdtrig watchpoints).
    val insnArr     = Option.when(keepFullTrace)(Seq.fill(depth)(RegInit(0.U(32))))
    val nextPcArr   = Option.when(keepNextPcArr)(Seq.fill(depth)(RegInit(0.U(64))))
    val valueArr    = Option.when(keepFullTrace)(Seq.fill(depth)(RegInit(0.U(64))))
    val memAddrArr  = Option.when(keepFullTrace)(Seq.fill(depth)(RegInit(0.U(64))))
    val memVaddrArr = Option.when(keepVaddrArr)(Seq.fill(depth)(RegInit(0.U(64))))
    val memMaskArr  = Option.when(keepFullTrace)(Seq.fill(depth)(RegInit(0.U(8))))
    val memDataArr  = Option.when(keepFullTrace)(Seq.fill(depth)(RegInit(0.U(64))))

    // Single oldest-fault side register replaces per-entry cause/tval/gaddr arrays and preserves full 64-bit fault PC.
    val faultValidReg  = RegInit(false.B)
    val faultRobPtrReg = RegInit(0.U(pb))
    val faultCauseReg  = RegInit(0.U(6))
    val faultPcReg     = RegInit(0.U(64))
    // True when faultPcReg holds the raw alloc PC (fetch fault), false when the PC is the
    // canonical value already packed in pcArr(faultRobPtrReg) (writeback load/store/exec fault).
    val faultPcIsAllocReg = RegInit(false.B)
    val faultTvalReg     = RegInit(0.U(64))
    val faultGaddrReg    = RegInit(0.U(64))
    val faultImplicitReg = RegInit(false.B)

    // Single oldest-sys instruction side register (every headSysOp flushes the ROB upon retirement).
    val sysValidReg  = Option.when(!keepFullTrace)(RegInit(false.B))
    val sysRobPtrReg = Option.when(!keepFullTrace)(RegInit(0.U(pb)))
    val sysInsnReg   = Option.when(!keepFullTrace)(RegInit(0.U(32)))

    // Single head-of-ROB nextPc side register for MRET/SRET/MNRET/DRET when nextPcArr is omitted.
    val headNpcValidReg = Option.when(!keepNextPcArr)(RegInit(false.B))
    val headNpcValReg   = Option.when(!keepNextPcArr)(RegInit(0.U(64)))

    // Compact store-address queue for same-hart LR/SC invalidation when full trace memAddrArr is omitted.
    val stHeadOpt      = Option.when(keepStQueue)(RegInit(0.U(sqPtrB)))
    val stTailOpt      = Option.when(keepStQueue)(RegInit(0.U(sqPtrB)))
    val stRobPtrOpt    = Option.when(keepStQueue)(Seq.fill(sqN)(RegInit(0.U(pb))))
    val stAddrDwOpt    = Option.when(keepStQueue)(Seq.fill(sqN)(RegInit(0.U(paDwW))))
    val headStAddrOpt  = Option.when(keepStQueue)(RegInit(0.U(paDwW)))

    val usedCount: Referable[UInt] = usedCountReg
    val freeSlots   = (depth.U(pb) - usedCount).asBits.bits(pb - 1, 0).asUInt
    val allocCntExt = (0.B(pb - 3) ## io.allocCount.asBits).asUInt

    io.headPtr  := head
    io.tailPtr  := tail
    io.empty    := !usedGtReg(0)
    io.canAlloc := freeSlots >= allocCntExt

    for i <- 0 until 4 do
      io.allocPtrs(i) := tailPlusReg(i)

    val headIdx        = head.asBits.bits(ib - 1, 0).asUInt
    val headBank: Referable[UInt] = if banked4 then headIdx.asBits.bits(1, 0).asUInt else 0.U(2)
    val bankRow: Seq[Referable[UInt]] = bankRowReg.map[Referable[UInt]](e => e)

    def readBanked4Bool(arr: Seq[Reg[Bool]], idxs: Seq[Referable[UInt]])(using Block): Seq[Referable[Bool]] =
      if banked4 then
        val bankVals = Seq.tabulate(4)(b =>
          muxTreeBool(
            (0 until (depth / 4)).map[Referable[Bool]](r => arr(4 * r + b)),
            bankRow(b),
            ib - 2
          )
        )
        Seq.tabulate(4)(i => muxTreeBool(Seq.tabulate(4)(k => bankVals((i + k) % 4)), headBank, 2))
      else idxs.map(idx => readBool(arr, idx))

    def readBanked4UInt(arr: Seq[Reg[UInt]], idxs: Seq[Referable[UInt]], bits: Int)(using Block): Seq[Referable[UInt]] =
      if banked4 then
        val bankVals = Seq.tabulate(4)(b =>
          muxTreeUInt(
            (0 until (depth / 4)).map[Referable[UInt]](r => arr(4 * r + b)),
            bankRow(b),
            ib - 2
          )
        )
        Seq.tabulate(4)(i => muxTreeUInt(Seq.tabulate(4)(k => bankVals((i + k) % 4)), headBank, 2))
      else idxs.map(idx => readUInt(arr, idx, bits))

    def readBanked4BoolOpt(arr: Option[Seq[Reg[Bool]]], idxs: Seq[Referable[UInt]])(using Block): Seq[Referable[Bool]] =
      arr match
        case Some(a) => readBanked4Bool(a, idxs)
        case None    => (0 until 4).map[Referable[Bool]](_ => false.B)

    def readBanked4UIntOpt(arr: Option[Seq[Reg[UInt]]], idxs: Seq[Referable[UInt]], bits: Int)(using Block): Seq[Referable[UInt]] =
      arr match
        case Some(a) => readBanked4UInt(a, idxs, bits)
        case None    => (0 until 4).map[Referable[UInt]](_ => 0.U(bits))

    // 4-wide in-order retirement: stores, traps, fences, atomics, sys ops, vector ops, and replays serialize on lane 0;
    // up to 4 completed loads/ALUs retire simultaneously when DV single-lane memValid trace is disabled.
    val lanePtrs        = headPlusReg
    val laneIdxs        = lanePtrs.map(_.asBits.bits(ib - 1, 0).asUInt)
    val laneDone        = readBanked4Bool(doneArr, laneIdxs)
    val laneTrap        = readBanked4Bool(trapArr, laneIdxs)
    val laneMemV        = readBanked4Bool(memValArr, laneIdxs)
    val laneMemW        = readBanked4Bool(memWrArr, laneIdxs)
    val laneFtqEnd      = readBanked4Bool(ftqEndArr, laneIdxs)
    val laneReplay      = readBanked4Bool(replayArr, laneIdxs)
    val laneBar         = readBanked4Bool(isBarArr, laneIdxs)
    val laneVec         = readBanked4BoolOpt(isVectorArr, laneIdxs)
    val laneVecIsStore  = readBanked4BoolOpt(vecIsStoreArr, laneIdxs)
    val laneEbreak      = readBanked4BoolOpt(isEbreakArr, laneIdxs)
    val laneInsnLen2    = readBanked4Bool(insnLen2Arr, laneIdxs)
    val lanePcUnpacked  = readBanked4UInt(pcArr, laneIdxs, pcW).map(p => unpackPc(p))
    val laneDstKind     = readBanked4UInt(dstKindArr, laneIdxs, 2)
    val laneDstArch     = readBanked4UInt(dstArchArr, laneIdxs, 5)
    val laneDstPhys     = readBanked4UInt(dstPhysArr, laneIdxs, dstPhysW)
    val laneDstOldPhys  = readBanked4UInt(dstOldPhysArr, laneIdxs, dstPhysW)
    val laneFflags      = readBanked4UIntOpt(fflagsArr, laneIdxs, 5)
    val laneInsnOpt     = insnArr.map(a => readBanked4UInt(a, laneIdxs, 32))
    val laneNextPcOpt   = nextPcArr.map(a => readBanked4UInt(a, laneIdxs, 64))
    val laneValue       = readBanked4UIntOpt(valueArr, laneIdxs, 64)
    val laneMemAddr     = readBanked4UIntOpt(memAddrArr, laneIdxs, 64)
    val laneMemMask     = readBanked4UIntOpt(memMaskArr, laneIdxs, 8)
    val laneMemData     = readBanked4UIntOpt(memDataArr, laneIdxs, 64)

    val headDone       = laneDone(0)
    val headTrap       = laneTrap(0)
    val headFence      = readBool(isFenceArr, headIdx)
    val headFenceI     = readBool(isFenceIArr, headIdx)
    val headAtomic     = readBoolOpt(isAtomicArr, headIdx)
    val headCsr        = readBool(isCsrArr, headIdx)
    val headMret       = readBool(isMretArr, headIdx)
    val headSret       = readBoolOpt(isSretArr, headIdx)
    val headMnret      = readBoolOpt(isMnretArr, headIdx)
    val headDret       = readBoolOpt(isDretArr, headIdx)
    val headWfi        = readBool(isWfiArr, headIdx)
    val headSfence     = readBoolOpt(isSfenceArr, headIdx)
    val headVector     = laneVec(0)
    val headSysOp      = headCsr | headMret | headSret | headMnret | headDret | headWfi | headSfence
    val headFlushOp    = headSysOp | headFenceI
    val headInsnLen2   = laneInsnLen2(0)
    val headPcUnpacked = lanePcUnpacked(0)
    val headPcFull     = (headTrap & faultPcIsAllocReg).?(faultPcReg, headPcUnpacked)
    val headSeqNextPc  = (headPcUnpacked + headInsnLen2.?(2.U(64), 4.U(64))).asBits.bits(63, 0).asUInt
    val headDstKind    = laneDstKind(0)
    val headDstPhys    = laneDstPhys(0)
    val headWritesRd   = headDstKind === 1.U(2)
    val headPdst       = headDstPhys.asBits.bits(physB - 1, 0).asUInt
    val trigFireIn     = io.trigFire.getOrElse(false.B)
    val trigDebugIn    = io.trigDebug.getOrElse(false.B)
    val trigTrapFire   = trigFireIn & !trigDebugIn
    val stepFlushIn    = io.stepFlush.getOrElse(false.B)
    val trigSerIn      = io.trigSerialize.getOrElse(false.B) | stepFlushIn

    io.headPc         := headPcFull
    io.headDone       := usedGtReg(0) & headDone
    io.headInsnLen2   := headInsnLen2
    io.headMemValid   := usedGtReg(0) & laneMemV(0)
    io.headMemWrite   := laneMemW(0)
    io.headMemAddr    := readUIntOpt(memVaddrArr, headIdx, 64)
    io.headMemSize    := readUIntOpt(memSizeArr, headIdx, 2)
    io.headTrap       := usedGtReg(0) & headTrap
    io.headAtomicDone := usedGtReg(0) & headAtomic & headDone & !headTrap
    io.headIsFence    := usedGtReg(0) & (headFence | headFenceI | headSfence) & !headTrap
    io.headIsFenceI   := usedGtReg(0) & headFenceI & !headTrap
    io.headIsVector   := usedGtReg(0) & headVector & !headTrap

    // Oldest live barrier (FENCE/FENCE.I/Atomic/CSR/MRET/SRET/MNRET/DRET/WFI/SFENCE/Vector) blocks younger speculative loads.
    val barEntryLive = Seq.tabulate(depth) { e =>
      val eU    = e.U(ib)
      val distE = (eU - headIdx).asBits.bits(ib - 1, 0).asUInt
      val liveE = (0.B(1) ## distE.asBits).asUInt < usedCount
      liveE & isBarArr(e)
    }
    val hiBarItems = Seq.tabulate(depth)(e => (barEntryLive(e) & (e.U(ib) >= headIdx), e.U(ib): Referable[UInt]))
    val loBarItems = Seq.tabulate(depth)(e => (barEntryLive(e) & (e.U(ib) < headIdx), e.U(ib): Referable[UInt]))
    val (hiBarV, hiBarIdx) = pickFirst(hiBarItems)((s, l, r) => s.?(l, r))
    val (loBarV, loBarIdx) = pickFirst(loBarItems)((s, l, r) => s.?(l, r))
    val hasBar  = hiBarV | loBarV
    val barIdx  = hiBarV.?(hiBarIdx, loBarIdx)
    val barDist = (barIdx - headIdx).asBits.bits(ib - 1, 0).asUInt
    val barPtr  = hasBar.?((head + (0.B(1) ## barDist.asBits).asUInt).asBits.bits(pb - 1, 0).asUInt, head)
    io.hasBarrier    := hasBar
    io.barrierRobPtr := barPtr

    io.headLsu.valid       := usedGtReg(0) & !headDone & !headTrap & !trigFireIn & headAtomic
    io.headLsu.robPtr      := head
    io.headLsu.isLoad      := false.B
    io.headLsu.isStore     := false.B
    io.headLsu.isAtomic    := headAtomic
    io.headLsu.amoOp       := readUIntOpt(amoOpArr, headIdx, 5)
    io.headLsu.memSize     := readUIntOpt(memSizeArr, headIdx, 2)
    io.headLsu.memUnsigned := false.B
    io.headLsu.prs1        := readUInt(prs1Arr, headIdx, physB)
    io.headLsu.prs2        := readUInt(prs2Arr, headIdx, physB)
    io.headLsu.usesRs1     := readBool(usesRs1Arr, headIdx)
    io.headLsu.usesRs2     := readBool(usesRs2Arr, headIdx)
    io.headLsu.pdst        := headPdst
    io.headLsu.writesRd    := headWritesRd
    io.headLsu.imm         := 0.U(64)

    io.headSys.valid    := usedGtReg(0) & !headDone & !headTrap & !trigFireIn & headSysOp
    io.headSys.robPtr   := head
    io.headSys.pc       := headPcUnpacked
    io.headSys.insn     := laneInsnOpt.map(_(0)).getOrElse(sysInsnReg.get)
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
    io.headSys.pdst     := headPdst
    io.headSys.writesRd := headWritesRd

    // 4-wide in-order retirement lane reads are declared above alongside the banked-read setup.

    val headReplay     = usedGtReg(0) & laneDone(0) & !laneTrap(0) & laneReplay(0)
    val headFenceStall = (headFence | headFenceI | headSfence) & !laneTrap(0) & !io.fenceCanRetire
    val effTrap0       = laneTrap(0) | trigTrapFire

    val laneCanRet = new Array[Referable[Bool]](4)
    laneCanRet(0) = !io.irqTake & usedGtReg(0) & !headReplay & ((laneDone(0) & !headFenceStall) | trigTrapFire)
    for i <- 1 until 4 do
      val memSer = if keepFullTrace then laneMemV(i) else (laneMemV(i) & laneMemW(i))
      laneCanRet(i) = laneCanRet(i - 1) & !effTrap0 & !trigSerIn & !headFlushOp & !laneFtqEnd(i - 1) & usedGtReg(i) &
        laneDone(i) & !laneTrap(i) & !laneReplay(i) & !laneBar(i) & !memSer

    val stHeadMatch: Referable[Bool] =
      if keepStQueue then
        val stH    = stHeadOpt.get
        val stT    = stTailOpt.get
        val stHIdx = stH.asBits.bits(sqIdxB - 1, 0).asUInt
        (stH =/= stT) & (readUIntSq(stRobPtrOpt.get, stHIdx, pb) === head)
      else false.B

    val ret0MemAddr: Referable[UInt] =
      if keepFullTrace then laneMemAddr(0)
      else if keepStQueue then
        val stHIdx = stHeadOpt.get.asBits.bits(sqIdxB - 1, 0).asUInt
        val dw     = stHeadMatch.?(readUIntSq(stAddrDwOpt.get, stHIdx, paDwW), headStAddrOpt.get)
        (0.B(64 - paB) ## dw.asBits ## 0.B(3)).asUInt
      else 0.U(64)

    val headAmoOp      = readUIntOpt(amoOpArr, headIdx, 5)
    val headIsHypMem   = headAtomic & (
      (headAmoOp === DitDahA3Op.AmoHlvS.U(5)) |
      (headAmoOp === DitDahA3Op.AmoHlvU.U(5)) |
      (headAmoOp === DitDahA3Op.AmoHlvx.U(5)) |
      (headAmoOp === DitDahA3Op.AmoHsv.U(5))
    )
    val headSysNextPcOut: Referable[UInt] =
      laneNextPcOpt.map(_(0)).getOrElse(headNpcValidReg.get.?(headNpcValReg.get, headSeqNextPc))

    for i <- 0 until 4 do
      val lPcUnpack  = lanePcUnpacked(i)
      val lLen2      = laneInsnLen2(i)
      val lSeqNextPc = (lPcUnpack + lLen2.?(2.U(64), 4.U(64))).asBits.bits(63, 0).asUInt
      val lTrap      = if i == 0 then effTrap0 else laneTrap(i)
      val lCause     = if i == 0 then trigTrapFire.?(DitDahA3Op.CauseBreakpoint.U(6), laneTrap(0).?(faultCauseReg, 0.U(6))) else 0.U(6)
      val lTval      = if i == 0 then trigTrapFire.?(io.trigTval.getOrElse(0.U(64)), laneTrap(0).?(faultTvalReg, 0.U(64))) else 0.U(64)
      val lGaddr     = if i == 0 then (laneTrap(0) & !trigTrapFire).?(faultGaddrReg, 0.U(64)) else 0.U(64)
      val lImplicit  = if i == 0 then laneTrap(0) & !trigTrapFire & faultImplicitReg else false.B
      val lPcOut     = if i == 0 then (laneTrap(0) & faultPcIsAllocReg).?(faultPcReg, lPcUnpack) else lPcUnpack
      val lNpcOut    = laneNextPcOpt.map(_(i)).getOrElse(if i == 0 then headSysNextPcOut else lSeqNextPc)

      val dKind    = laneDstKind(i)
      val dArch    = laneDstArch(i)
      val dPhys    = laneDstPhys(i)
      val dOldPhys = laneDstOldPhys(i)
      val isDstInt = dKind === 1.U(2)
      val isDstFp  = if parameter.enableF then dKind === 2.U(2) else false.B
      val isDstVec = if parameter.enableVector then dKind === 3.U(2) else false.B

      io.retireRobPtr(i)        := lanePtrs(i)
      io.retire(i).valid        := laneCanRet(i)
      io.retire(i).pc           := lPcOut
      io.retire(i).insn         := laneInsnOpt.map(_(i)).getOrElse(0.U(32))
      io.retire(i).nextPc       := lNpcOut
      io.retire(i).ftqEnd       := laneFtqEnd(i)
      io.retire(i).rd           := isDstInt.?(dArch, 0.U(5))
      io.retire(i).writesRd     := isDstInt & !lTrap
      io.retire(i).pdst         := dPhys.asBits.bits(physB - 1, 0).asUInt
      io.retire(i).oldPdst      := dOldPhys.asBits.bits(physB - 1, 0).asUInt
      io.retire(i).frd          := isDstFp.?(dArch, 0.U(5))
      io.retire(i).writesFrd    := isDstFp & !lTrap
      io.retire(i).fpPdst       := (if parameter.enableF then dPhys.asBits.bits(fpPhysB - 1, 0).asUInt else 0.U(fpPhysB))
      io.retire(i).fpOldPdst    := (if parameter.enableF then dOldPhys.asBits.bits(fpPhysB - 1, 0).asUInt else 0.U(fpPhysB))
      io.retire(i).isVector     := laneVec(i)
      io.retire(i).vecIsStore   := laneVecIsStore(i)
      io.retire(i).vecWritesVd  := isDstVec & !lTrap
      io.retire(i).vecVd        := isDstVec.?(dArch, 0.U(5))
      io.retire(i).vecPhysVd    := (if parameter.enableVector then dPhys.asBits.bits(vecPhysB - 1, 0).asUInt else 0.U(vecPhysB))
      io.retire(i).vecOldPhysVd := (if parameter.enableVector then dOldPhys.asBits.bits(vecPhysB - 1, 0).asUInt else 0.U(vecPhysB))
      io.retire(i).fflags       := lTrap.?(0.U(5), laneFflags(i))
      io.retire(i).value        := laneValue(i)
      io.retire(i).trap         := lTrap
      io.retire(i).isEbreak     := laneEbreak(i) & !trigTrapFire
      io.retire(i).trapCause    := lCause
      io.retire(i).trapTval     := lTval
      io.retire(i).trapGaddr    := lGaddr
      io.retire(i).trapImplicit := lImplicit
      io.retire(i).isHypMem     := (if i == 0 then headIsHypMem else false.B)
      io.retire(i).memValid     := laneMemV(i)
      io.retire(i).memWrite     := laneMemW(i)
      io.retire(i).memAddr      := (if i == 0 then ret0MemAddr else laneMemAddr(i))
      io.retire(i).memMask      := laneMemMask(i)
      io.retire(i).memData      := laneMemData(i)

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
    io.sysNextPc   := headSysNextPcOut
    io.replayFlush := headReplay
    io.replayPc    := headPcUnpacked

    val retCntExt  = (0.B(pb - 3) ## retCnt.asBits).asUInt
    val nextHead   = (head + retCntExt).asBits.bits(pb - 1, 0).asUInt
    val squashTail = (io.squashRobPtr + 1.U(pb)).asBits.bits(pb - 1, 0).asUInt
    val squashAge  = (io.squashRobPtr - head).asBits.bits(pb - 1, 0).asUInt
    val doAlloc    = io.allocFire & !anyFlush & !io.branchSquash
    val arrAlloc   = io.allocFire

    def allocIsSysOp(i: Int)(using Block): Referable[Bool] =
      io.alloc(i).isCsr | io.alloc(i).isMret |
        (if parameter.enableSupervisor then io.alloc(i).isSret | io.alloc(i).isSfence else false.B) |
        (if parameter.enableSmrnmi then io.alloc(i).isMnret else false.B) |
        (if parameter.enableDebug then io.alloc(i).isDret else false.B) |
        io.alloc(i).isWfi

    def allocIsBar(i: Int)(using Block): Referable[Bool] =
      io.alloc(i).isFence | io.alloc(i).isFenceI |
        (if parameter.enableA || parameter.enableHypervisor then io.alloc(i).isAtomic else false.B) |
        allocIsSysOp(i) |
        (if parameter.enableVector then io.alloc(i).isVector | io.alloc(i).vecIsStore else false.B)

    val wbValidArr = Seq.tabulate(WbPorts)(w => io.wb(w).valid)
    val wbIdxPre   = Seq.tabulate(WbPorts)(w => io.wb(w).robPtr.asBits.bits(ib - 1, 0).asUInt)

    // Entry updates: allocate, replay mark, and writeback.
    for e <- 0 until depth do
      val eU = e.U(ib)
      for i <- 0 until 4 do
        val slotHit = arrAlloc & (i.U(3) < io.allocCount) & (io.allocPtrs(i).asBits.bits(ib - 1, 0).asUInt === eU)
        val hit     = slotHit & io.alloc(i).valid
        when(slotHit & !io.alloc(i).valid) {
          doneArr(e)   := false.B
          trapArr(e)   := false.B
          isCsrArr(e)  := false.B
          isMretArr(e) := false.B
          isSretArr.foreach(_(e) := false.B)
          isMnretArr.foreach(_(e) := false.B)
          isDretArr.foreach(_(e) := false.B)
          isWfiArr(e)  := false.B
          isSfenceArr.foreach(_(e) := false.B)
          isBarArr(e)  := false.B
        }
        when(hit) {
          val aWrInt = io.alloc(i).writesRd
          val aWrFp  = if parameter.enableF then io.alloc(i).writesFrd else false.B
          val aWrVec = if parameter.enableVector then io.alloc(i).vecWritesVd else false.B

          doneArr(e)       := io.alloc(i).done
          pcArr(e)         := packPc(io.alloc(i).pc)
          insnLen2Arr(e)   := io.alloc(i).insnLen2
          ftqEndArr(e)     := io.alloc(i).ftqEnd
          dstKindArr(e)    := aWrInt.?(1.U(2), aWrFp.?(2.U(2), aWrVec.?(3.U(2), 0.U(2))))
          dstArchArr(e)    := aWrInt.?(io.alloc(i).rd, aWrFp.?(io.alloc(i).frd, aWrVec.?(io.alloc(i).vecVd, 0.U(5))))
          dstPhysArr(e)    := aWrInt.?(
            zeroExt(io.alloc(i).pdst, physB, dstPhysW),
            aWrFp.?(
              if parameter.enableF then zeroExt(io.alloc(i).fpPdst, fpPhysB, dstPhysW) else 0.U(dstPhysW),
              if parameter.enableVector then zeroExt(io.alloc(i).vecPhysVd, vecPhysB, dstPhysW) else 0.U(dstPhysW)
            )
          )
          dstOldPhysArr(e) := aWrInt.?(
            zeroExt(io.alloc(i).oldPdst, physB, dstPhysW),
            aWrFp.?(
              if parameter.enableF then zeroExt(io.alloc(i).fpOldPdst, fpPhysB, dstPhysW) else 0.U(dstPhysW),
              if parameter.enableVector then zeroExt(io.alloc(i).vecOldPhysVd, vecPhysB, dstPhysW) else 0.U(dstPhysW)
            )
          )
          fflagsArr.foreach(_(e) := 0.U(5))
          isVectorArr.foreach(_(e) := io.alloc(i).isVector)
          vecIsStoreArr.foreach(_(e) := io.alloc(i).vecIsStore)
          isFenceArr(e)  := io.alloc(i).isFence
          isFenceIArr(e) := io.alloc(i).isFenceI
          isAtomicArr.foreach(_(e) := io.alloc(i).isAtomic)
          isCsrArr(e)    := io.alloc(i).isCsr
          isMretArr(e)   := io.alloc(i).isMret
          isSretArr.foreach(_(e) := io.alloc(i).isSret)
          isMnretArr.foreach(_(e) := io.alloc(i).isMnret)
          isDretArr.foreach(_(e) := io.alloc(i).isDret)
          isEbreakArr.foreach(_(e) := io.alloc(i).isEbreak)
          isWfiArr(e)    := io.alloc(i).isWfi
          isSfenceArr.foreach(_(e) := io.alloc(i).isSfence)
          isBarArr(e)    := allocIsBar(i)
          amoOpArr.foreach(_(e) := io.alloc(i).amoOp)
          replayArr(e)   := false.B
          memSizeArr.foreach(_(e) := io.alloc(i).memSize)
          prs1Arr(e)     := io.alloc(i).prs1
          prs2Arr(e)     := io.alloc(i).prs2
          usesRs1Arr(e)  := io.alloc(i).usesRs1
          usesRs2Arr(e)  := io.alloc(i).usesRs2
          trapArr(e)     := io.alloc(i).trap
          memValArr(e)   := false.B
          memWrArr(e)    := false.B

          insnArr.foreach(_(e) := io.alloc(i).insn)
          nextPcArr.foreach(_(e) := (io.alloc(i).pc + io.alloc(i).insnLen2.?(2.U(64), 4.U(64))).asBits.bits(63, 0).asUInt)
          valueArr.foreach(_(e) := 0.U(64))
          memAddrArr.foreach(_(e) := 0.U(64))
          memVaddrArr.foreach(_(e) := 0.U(64))
          memMaskArr.foreach(_(e) := 0.U(8))
          memDataArr.foreach(_(e) := 0.U(64))
        }
      val squashHit = io.branchSquash & (io.squashRobPtr.asBits.bits(ib - 1, 0).asUInt === eU)
      when(squashHit) {
        ftqEndArr(e) := true.B
      }
      val violHit = io.memViolation & (io.violRobPtr.asBits.bits(ib - 1, 0).asUInt === eU)
      when(violHit) {
        replayArr(e) := true.B
      }
      for w <- 0 until WbPorts do
        val wbHit = wbValidArr(w) & (wbIdxPre(w) === eU)
        when(wbHit) {
          doneArr(e) := true.B
          valueArr.foreach(_(e) := io.wb(w).value)
          fflagsArr.foreach(_(e) := io.wb(w).fflags)
          nextPcArr.foreach { arr => when(io.wb(w).hasNextPc) { arr(e) := io.wb(w).nextPc } }
          when(io.wb(w).trap) {
            trapArr(e) := true.B
          }
          when(io.wb(w).memValid) {
            memValArr(e) := true.B
            memWrArr(e)  := io.wb(w).memWrite
            memAddrArr.foreach(_(e) := io.wb(w).memAddr)
            memVaddrArr.foreach(_(e) := io.wb(w).trapTval)
            memMaskArr.foreach(_(e) := io.wb(w).memMask)
            memDataArr.foreach(_(e) := io.wb(w).memData)
          }
        }

    // Oldest-fault side register update (tracks the oldest live trapping entry across alloc, WB, and squash).
    // Since faultRobPtrReg always points at the oldest live trap entry when faultValidReg is set, a live
    // fault at age 0 forces a trap flush (clearing faultValidReg) and a live fault at age 1..3 blocks its
    // lane from retiring, so a surviving fault is always at or beyond the retiring prefix under !anyFlush.
    def ageNotRetiring(age: Referable[UInt])(using Block): Referable[Bool] =
      (age.asBits.bits(pb - 1, 2) =/= 0.B(pb - 2)) |
        !muxTreeBool(laneCanRet.toSeq, age.asBits.bits(1, 0).asUInt, 2)

    val faultAge    = (faultRobPtrReg - head).asBits.bits(pb - 1, 0).asUInt
    val faultAgeGe4 = faultAge.asBits.bits(pb - 1, 2) =/= 0.B(pb - 2)
    val faultAgeLo2 = faultAge.asBits.bits(1, 0).asUInt
    val faultSurv   = faultValidReg & (faultAge < usedCount) &
      (!io.branchSquash | (faultAge <= squashAge))

    // Split WB fault selection by age >= 4 (in parallel with laneCanRet) vs age 0..3 (gated by
    // !laneCanRet). Rank WB >= 4 ports and faultSurv via a single parallel pairwise age matrix.
    val wbAges      = Seq.tabulate(WbPorts)(w => (io.wb(w).robPtr - head).asBits.bits(pb - 1, 0).asUInt)
    val wbBaseSurvs = Seq.tabulate(WbPorts) { w =>
      io.wb(w).valid & io.wb(w).trap & (wbAges(w) < usedCount) &
        (!io.branchSquash | (wbAges(w) <= squashAge))
    }
    val wbGe4Flags  = Seq.tabulate(WbPorts)(w => wbAges(w).asBits.bits(pb - 1, 2) =/= 0.B(pb - 2))
    val wbGe4Survs  = Seq.tabulate(WbPorts)(w => wbBaseSurvs(w) & wbGe4Flags(w))
    val wbGe4V      = orTreeBool(wbGe4Survs)

    // Parallel one-hot oldest selection among WbPorts (0..7) and faultSurv (index 8);
    // on equal age, WB beats faultSurv and higher WB index beats lower.
    val allAge   = wbAges :+ faultAge
    val allValid = wbGe4Survs :+ faultSurv
    val allPtr   = Seq.tabulate(WbPorts)(w => io.wb(w).robPtr: Referable[UInt]) :+ (faultRobPtrReg: Referable[UInt])
    val allCause = Seq.tabulate(WbPorts)(w => io.wb(w).trapCause: Referable[UInt]) :+ (faultCauseReg: Referable[UInt])
    val allTval     = Seq.tabulate(WbPorts)(w => io.wb(w).trapTval: Referable[UInt]) :+ (faultTvalReg: Referable[UInt])
    val allGaddr    = Seq.tabulate(WbPorts)(w => io.wb(w).trapGaddr: Referable[UInt]) :+ (faultGaddrReg: Referable[UInt])
    val allImplicit = Seq.tabulate(WbPorts)(w => io.wb(w).trapImplicit: Referable[Bool]) :+ (faultImplicitReg: Referable[Bool])

    val nCands = WbPorts + 1
    // Compute upper-triangular comparisons once; reuse negation for symmetric pairs.
    val ltMat = Array.ofDim[Referable[Bool]](nCands, nCands)
    val leMat = Array.ofDim[Referable[Bool]](nCands, nCands)
    for i <- 0 until nCands; j <- (i + 1) until nCands do
      ltMat(i)(j) = allAge(i) < allAge(j)
      leMat(i)(j) = allAge(i) <= allAge(j)

    // Candidate i beats candidate j if:
    // - i < WbPorts, j == WbPorts (faultSurv): age(i) <= age(j)  (WB wins ties over faultSurv)
    // - i < j < WbPorts:                       age(i) <  age(j)  (higher WB index wins ties)
    // - j < i < WbPorts:                       age(i) <= age(j)  (= !ltMat(j)(i))
    // - i == WbPorts (faultSurv), j < WbPorts: age(i) <  age(j)  (= !leMat(j)(i))
    val winOneHot = Seq.tabulate(nCands) { i =>
      val beatsAll = (0 until nCands).filter(_ != i).map[Referable[Bool]] { j =>
        val iBeatsJ =
          if i < WbPorts && j == WbPorts then leMat(i)(j)
          else if i < j then ltMat(i)(j)
          else if i < WbPorts then !ltMat(j)(i)
          else !leMat(j)(i)
        !allValid(j) | iBeatsJ
      }
      allValid(i) & andTreeBool(beatsAll)
    }
    val takeGe4Pre = orTreeBool(winOneHot.take(WbPorts))
    def ohOrUInt(flags: Seq[Referable[Bool]], vals: Seq[Referable[UInt]], w: Int)(using Block): Referable[UInt] =
      var cur = flags.zip(vals).map[Referable[Bits]] { case (f, v) => f.?(v.asBits, 0.B(w)) }
      while cur.size > 1 do
        cur = cur.grouped(2).map[Referable[Bits]](g => if g.size == 2 then g(0) | g(1) else g(0)).toSeq
      cur.head.asUInt

    val wbLt4Slots = Seq.tabulate(4) { k =>
      val items = (WbPorts - 1 to 0 by -1).map { w =>
        val hitK = wbBaseSurvs(w) & !wbGe4Flags(w) & (wbAges(w).asBits.bits(1, 0).asUInt === k.U(2))
        (
          hitK,
          (
            io.wb(w).robPtr: Referable[UInt],
            io.wb(w).trapCause: Referable[UInt],
            io.wb(w).trapTval: Referable[UInt],
            io.wb(w).trapGaddr: Referable[UInt],
            io.wb(w).trapImplicit: Referable[Bool]
          )
        )
      }
      pickFirst(items) { (sel, l, r) =>
        (sel.?(l._1, r._1), sel.?(l._2, r._2), sel.?(l._3, r._3), sel.?(l._4, r._4), sel.?(l._5, r._5))
      }
    }

    val lt4Active = Seq.tabulate(4)(k => wbLt4Slots(k)._1 & !laneCanRet(k))
    val lt4Items  = Seq.tabulate(4) { k =>
      val (_, (ptrK, causeK, tvalK, gaddrK, impK)) = wbLt4Slots(k)
      (lt4Active(k), (k.U(2): Referable[UInt], ptrK, causeK, tvalK, gaddrK, impK))
    }
    val (lt4WinV, (lt4WinAge2, lt4WinPtr, lt4WinCause, lt4WinTval, lt4WinGaddr, lt4WinImplicit)) =
      pickFirst(lt4Items) { (sel, l, r) =>
        (sel.?(l._1, r._1), sel.?(l._2, r._2), sel.?(l._3, r._3), sel.?(l._4, r._4), sel.?(l._5, r._5), sel.?(l._6, r._6))
      }

    val allocTrapItems = Seq.tabulate(4) { i =>
      val aV = io.allocFire & !io.branchSquash & io.alloc(i).valid & (i.U(3) < io.allocCount) & io.alloc(i).trap
      (
        aV,
        (
          io.allocPtrs(i): Referable[UInt],
          io.alloc(i).trapCause: Referable[UInt],
          io.alloc(i).pc: Referable[UInt],
          io.alloc(i).trapTval: Referable[UInt],
          io.alloc(i).trapGaddr: Referable[UInt],
          io.alloc(i).trapImplicit: Referable[Bool]
        )
      )
    }
    val (allocTrapV, (allocTrapPtr, allocTrapCause, allocTrapPc, allocTrapTval, allocTrapGaddr, allocTrapImplicit)) =
      pickFirst(allocTrapItems) { (sel, l, r) =>
        (sel.?(l._1, r._1), sel.?(l._2, r._2), sel.?(l._3, r._3), sel.?(l._4, r._4), sel.?(l._5, r._5), sel.?(l._6, r._6))
      }

    // Include allocTrap as the 10th one-hot candidate when neither faultSurv nor wbGe4V is valid.
    val takeAllocNoLt4 = !faultSurv & !wbGe4V & allocTrapV
    val noLt4Flags     = winOneHot :+ takeAllocNoLt4
    val noLt4Ptr       = ohOrUInt(noLt4Flags, allPtr   :+ allocTrapPtr,   pb)
    val noLt4Cause     = ohOrUInt(noLt4Flags, allCause :+ allocTrapCause, 6)
    val noLt4Tval      = ohOrUInt(noLt4Flags, allTval  :+ allocTrapTval,  64)
    val noLt4Gaddr     = ohOrUInt(noLt4Flags, allGaddr :+ allocTrapGaddr, 64)
    val noLt4Implicit  = orTreeBool(noLt4Flags.zip(allImplicit :+ allocTrapImplicit).map { case (f, v) => f & v })

    val takeLt4 = lt4WinV & (!faultSurv | faultAgeGe4 | (lt4WinAge2 <= faultAgeLo2))
    val takeGe4 = !lt4WinV & takeGe4Pre
    val takeWb  = takeLt4 | takeGe4
    val baseFaultV         = faultSurv | lt4WinV | wbGe4V
    // A writeback fault passed fetch, so its PC is canonical and lives in pcArr(faultRobPtrReg):
    // its 64-bit value is reconstructed at the ROB head from headPcUnpacked, no pcArr read here.
    val baseFaultPcIsAlloc = !takeWb & faultSurv & faultPcIsAllocReg
    val takeAlloc          = !baseFaultV & allocTrapV
    val fCandV             = baseFaultV | allocTrapV
    val fCandPcIsAlloc     = takeAlloc | baseFaultPcIsAlloc

    faultValidReg     := !anyFlush & fCandV
    faultPcIsAllocReg := !anyFlush & fCandV & fCandPcIsAlloc
    faultRobPtrReg    := takeLt4.?(lt4WinPtr,   noLt4Ptr)
    faultCauseReg     := takeLt4.?(lt4WinCause, noLt4Cause)
    faultTvalReg      := takeLt4.?(lt4WinTval,  noLt4Tval)
    faultGaddrReg     := takeLt4.?(lt4WinGaddr, noLt4Gaddr)
    faultImplicitReg  := takeLt4.?(lt4WinImplicit, noLt4Implicit)
    when(takeAllocNoLt4) {
      faultPcReg := allocTrapPc
    }

    // Oldest-sys instruction side register update (when full insnArr is omitted).
    if !keepFullTrace then
      val sValidR = sysValidReg.get
      val sPtrR   = sysRobPtrReg.get
      val sInsnR  = sysInsnReg.get
      val sysAge  = (sPtrR - head).asBits.bits(pb - 1, 0).asUInt
      val sysSurv = sValidR & ageNotRetiring(sysAge) & (sysAge < usedCount) &
        (!io.branchSquash | (sysAge <= squashAge))
      var sCandV: Referable[Bool]    = sysSurv
      var sCandPtr: Referable[UInt]  = sPtrR
      var sCandInsn: Referable[UInt] = sInsnR
      for i <- 0 until 4 do
        val takeS = doAlloc & io.alloc(i).valid & (i.U(3) < io.allocCount) & allocIsSysOp(i) & !sCandV
        sCandV    = takeS.?(true.B, sCandV)
        sCandPtr  = takeS.?(io.allocPtrs(i), sCandPtr)
        sCandInsn = takeS.?(io.alloc(i).insn, sCandInsn)
      when(anyFlush) {
        sValidR := false.B
      }.otherwise {
        sValidR := sCandV
        when(sCandV) {
          sPtrR  := sCandPtr
          sInsnR := sCandInsn
        }
      }

    // Head-of-ROB nextPc side register update (when full nextPcArr is omitted).
    if !keepNextPcArr then
      val npcV = headNpcValidReg.get
      val npcD = headNpcValReg.get
      when(anyFlush | laneCanRet(0)) {
        npcV := false.B
      }.otherwise {
        for w <- 0 until WbPorts do
          when(io.wb(w).valid & io.wb(w).hasNextPc & (io.wb(w).robPtr === head)) {
            npcV := true.B
            npcD := io.wb(w).nextPc
          }
      }

    // Compact store-address queue update (when full memAddrArr is omitted and RV64A is enabled).
    if keepStQueue then
      val stH    = stHeadOpt.get
      val stT    = stTailOpt.get
      val stRob  = stRobPtrOpt.get
      val stDw   = stAddrDwOpt.get
      val headDw = headStAddrOpt.get

      val stUsed    = (stT - stH).asBits.bits(sqPtrB - 1, 0).asUInt
      val stHeadIdx = stH.asBits.bits(sqIdxB - 1, 0).asUInt
      val stLive    = Seq.tabulate(sqN) { s =>
        val dist = (s.U(sqIdxB) - stHeadIdx).asBits.bits(sqIdxB - 1, 0).asUInt
        (0.B(1) ## dist.asBits).asUInt < stUsed
      }

      val allocIsSt = Seq.tabulate(4)(i => io.alloc(i).valid & (i.U(3) < io.allocCount) & io.alloc(i).isStore)
      val stOff     = new Array[Referable[UInt]](5)
      stOff(0) = 0.U(3)
      for i <- 0 until 4 do
        stOff(i + 1) = (stOff(i) + allocIsSt(i).?(1.U(3), 0.U(3))).asBits.bits(2, 0).asUInt
      val stAllocCnt = zeroExt(stOff(4), 3, sqPtrB)
      val stAllocPtr = Seq.tabulate(4)(i => (stT + zeroExt(stOff(i), 3, sqPtrB)).asBits.bits(sqPtrB - 1, 0).asUInt)

      val stPop      = laneCanRet(0) & !effTrap0 & stHeadMatch
      val stHeadNext = stPop.?((stH + 1.U(sqPtrB)).asBits.bits(sqPtrB - 1, 0).asUInt, stH)

      val stKillLive = Seq.tabulate(sqN) { s =>
        val sAge = (stRob(s) - head).asBits.bits(pb - 1, 0).asUInt
        stLive(s) & (sAge > squashAge)
      }
      val hiStItems = Seq.tabulate(sqN)(s => (stKillLive(s) & (s.U(sqIdxB) >= stHeadIdx), s.U(sqIdxB): Referable[UInt]))
      val loStItems = Seq.tabulate(sqN)(s => (stKillLive(s) & (s.U(sqIdxB) < stHeadIdx), s.U(sqIdxB): Referable[UInt]))
      val (hiStV, hiStIdx) = pickFirst(hiStItems)((sel, a, b) => sel.?(a, b))
      val (loStV, loStIdx) = pickFirst(loStItems)((sel, a, b) => sel.?(a, b))
      val stKillFound    = hiStV | loStV
      val stFirstKillIdx = hiStV.?(hiStIdx, loStIdx)
      val stFirstDist    = (stFirstKillIdx - stHeadIdx).asBits.bits(sqIdxB - 1, 0).asUInt
      val stFirstKillPtr = (stH + (0.B(1) ## stFirstDist.asBits).asUInt).asBits.bits(sqPtrB - 1, 0).asUInt
      val stSurvTail     = stKillFound.?(stFirstKillPtr, stT)

      val lsuStPorts = Seq(4, 5)
      for w <- lsuStPorts do
        val wbSt = io.wb(w).valid & io.wb(w).memValid & io.wb(w).memWrite
        val wbDw = io.wb(w).memAddr.asBits.bits(paB - 1, 3).asUInt
        when(wbSt & (io.wb(w).robPtr === head)) {
          headDw := wbDw
        }

      for s <- 0 until sqN do
        val sU = s.U(sqIdxB)
        for i <- 0 until 4 do
          when(io.allocFire & !io.branchSquash & allocIsSt(i) & (stAllocPtr(i).asBits.bits(sqIdxB - 1, 0).asUInt === sU)) {
            stRob(s) := io.allocPtrs(i)
            stDw(s)  := 0.U(paDwW)
          }
        for w <- lsuStPorts do
          val wbSt = io.wb(w).valid & io.wb(w).memValid & io.wb(w).memWrite
          val wbDw = io.wb(w).memAddr.asBits.bits(paB - 1, 3).asUInt
          when(wbSt & stLive(s) & (stRob(s) === io.wb(w).robPtr)) {
            stDw(s) := wbDw
          }

      when(anyFlush) {
        stH := 0.U(sqPtrB)
        stT := 0.U(sqPtrB)
      }.otherwise {
        stH := stHeadNext
        when(io.branchSquash) {
          stT := stSurvTail
        }.otherwise {
          when(doAlloc) {
            stT := (stT + stAllocCnt).asBits.bits(sqPtrB - 1, 0).asUInt
          }
        }
      }

    // Pointer transitions.
    val tailAfterAlloc = (tail + allocCntExt).asBits.bits(pb - 1, 0).asUInt
    val nextHeadFinal  = anyFlush.?(0.U(pb), nextHead)
    val nextTailFinal  = anyFlush.?(0.U(pb), io.branchSquash.?(squashTail, doAlloc.?(tailAfterAlloc, tail)))
    head := nextHeadFinal
    tail := nextTailFinal
    for i <- 0 until 4 do
      headPlusReg(i) := (nextHeadFinal + i.U(pb)).asBits.bits(pb - 1, 0).asUInt
      tailPlusReg(i) := (nextTailFinal + i.U(pb)).asBits.bits(pb - 1, 0).asUInt
    val nextUsedFinal = (nextTailFinal - nextHeadFinal).asBits.bits(pb - 1, 0).asUInt
    usedCountReg := nextUsedFinal
    for i <- 0 until 4 do
      usedGtReg(i) := nextUsedFinal > i.U(pb)
    if banked4 then
      val nextHeadIdx   = nextHeadFinal.asBits.bits(ib - 1, 0).asUInt
      val nextHeadBank  = nextHeadIdx.asBits.bits(1, 0).asUInt
      val nextHeadRow   = nextHeadIdx.asBits.bits(ib - 1, 2).asUInt
      val nextHeadRowP1 = (nextHeadRow + 1.U(rowW)).asBits.bits(rowW - 1, 0).asUInt
      for b <- 0 until 4 do
        bankRowReg(b) := (b.U(2) < nextHeadBank).?(nextHeadRowP1, nextHeadRow)

    // Embedded Formal SVA Layers (Assume / Safety / Cover).
    val prevFlush = RegInit(false.B)
    prevFlush := anyFlush

    DitDahA3Formal.assume(parameter) {
      DitDahA3Formal.assumeActive(io.allocCount <= 4.U(3), "assume_alloc_count_le4")
      DitDahA3Formal.assumeActive(!io.allocFire | (io.canAlloc & (io.allocCount > 0.U(3))), "assume_alloc_legal")
      DitDahA3Formal.assumeActive(
        !io.branchSquash | ((squashAge < usedCount) & (squashAge >= retCntExt)),
        "assume_squash_in_range"
      )
      for w <- 0 until WbPorts do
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
      for i <- 1 until 4 do
        DitDahA3Formal.assertActive(!(laneCanRet(i) & laneMemV(i) & laneMemW(i)), s"rob_no_store_lane_$i")
      for i <- 0 until 4 do
        DitDahA3Formal.assertActive(
          headPlusReg(i) === (head + i.U(pb)).asBits.bits(pb - 1, 0).asUInt,
          s"rob_head_shadow_$i"
        )
        DitDahA3Formal.assertActive(
          tailPlusReg(i) === (tail + i.U(pb)).asBits.bits(pb - 1, 0).asUInt,
          s"rob_tail_shadow_$i"
        )
      val expUsedCount = (tail - head).asBits.bits(pb - 1, 0).asUInt
      DitDahA3Formal.assertActive(usedCountReg === expUsedCount, "rob_used_count_shadow")
      for i <- 0 until 4 do
        DitDahA3Formal.assertActive(usedGtReg(i) === (expUsedCount > i.U(pb)), s"rob_used_gt_shadow_$i")
      if banked4 then
        val expHeadRow   = headIdx.asBits.bits(ib - 1, 2).asUInt
        val expHeadRowP1 = (expHeadRow + 1.U(rowW)).asBits.bits(rowW - 1, 0).asUInt
        for b <- 0 until 4 do
          DitDahA3Formal.assertActive(
            bankRowReg(b) === (b.U(2) < headBank).?(expHeadRowP1, expHeadRow),
            s"rob_bank_row_shadow_$b"
          )

      // Inductive oldest-fault side register invariant.
      val faultIdx = faultRobPtrReg.asBits.bits(ib - 1, 0).asUInt
      val anyLiveTrap = (0 until depth).map[Referable[Bool]] { k =>
        val idxK = (head + k.U(pb)).asBits.bits(ib - 1, 0).asUInt
        (k.U(pb) < usedCount) & readBool(trapArr, idxK)
      }.reduce(_ | _)
      val olderTrapThanFault = (0 until depth).map[Referable[Bool]] { k =>
        val idxK = (head + k.U(pb)).asBits.bits(ib - 1, 0).asUInt
        (k.U(pb) < faultAge) & (k.U(pb) < usedCount) & readBool(trapArr, idxK)
      }.reduce(_ | _)
      DitDahA3Formal.assertActive(faultValidReg === anyLiveTrap, "rob_fault_valid_exact")
      DitDahA3Formal.assertActive(
        !faultValidReg | ((faultAge < usedCount) & readBool(trapArr, faultIdx) & !olderTrapThanFault),
        "rob_fault_ptr_oldest"
      )

      // Inductive oldest-sys instruction side register invariant.
      if !keepFullTrace then
        val sValidR = sysValidReg.get
        val sPtrR   = sysRobPtrReg.get
        val sAge    = (sPtrR - head).asBits.bits(pb - 1, 0).asUInt
        val sIdx    = sPtrR.asBits.bits(ib - 1, 0).asUInt
        def isSysAt(idx: Referable[UInt])(using Block): Referable[Bool] =
          readBool(isCsrArr, idx) | readBool(isMretArr, idx) | readBoolOpt(isSretArr, idx) |
            readBoolOpt(isMnretArr, idx) | readBoolOpt(isDretArr, idx) |
            readBool(isWfiArr, idx) | readBoolOpt(isSfenceArr, idx)
        val anyLiveSys = (0 until depth).map[Referable[Bool]] { k =>
          val idxK = (head + k.U(pb)).asBits.bits(ib - 1, 0).asUInt
          (k.U(pb) < usedCount) & isSysAt(idxK)
        }.reduce(_ | _)
        val olderSysThanSide = (0 until depth).map[Referable[Bool]] { k =>
          val idxK = (head + k.U(pb)).asBits.bits(ib - 1, 0).asUInt
          (k.U(pb) < sAge) & (k.U(pb) < usedCount) & isSysAt(idxK)
        }.reduce(_ | _)
        val sysUncoveredByBar = (0 until depth).map[Referable[Bool]] { k =>
          val idxK = (head + k.U(pb)).asBits.bits(ib - 1, 0).asUInt
          (k.U(pb) < usedCount) & isSysAt(idxK) & !readBool(isBarArr, idxK)
        }.reduce(_ | _)
        DitDahA3Formal.assertActive(!sysUncoveredByBar, "rob_bar_covers_sys")
        DitDahA3Formal.assertActive(sValidR === anyLiveSys, "rob_sys_valid_exact")
        DitDahA3Formal.assertActive(
          !sValidR | ((sAge < usedCount) & isSysAt(sIdx) & !olderSysThanSide),
          "rob_sys_ptr_oldest"
        )
    }

    DitDahA3Formal.cover(parameter) {
      val wbOlderFaultHit = orTreeBool((0 until WbPorts).map[Referable[Bool]] { w =>
        val wbAge  = (io.wb(w).robPtr - head).asBits.bits(pb - 1, 0).asUInt
        val wbSurv = (wbAge >= retCntExt) & (wbAge < usedCount) & (!io.branchSquash | (wbAge <= squashAge))
        faultValidReg & !anyFlush & io.wb(w).valid & io.wb(w).trap & wbSurv & (wbAge < faultAge)
      })
      DitDahA3Formal.coverActive(usedCount === depth.U(pb), "cover_rob_full")
      DitDahA3Formal.coverActive(doAlloc & (io.allocCount === 4.U(3)), "cover_rob_4alloc")
      DitDahA3Formal.coverActive(retCnt === 4.U(3), "cover_rob_4retire")
      DitDahA3Formal.coverActive(io.branchSquash & !anyFlush, "cover_rob_branch_squash")
      DitDahA3Formal.coverActive(retireTrap, "cover_rob_trap_flush")
      DitDahA3Formal.coverActive(sysFlush, "cover_rob_sys_flush")
      DitDahA3Formal.coverActive(headReplay, "cover_rob_replay_flush")
      DitDahA3Formal.coverActive(wbOlderFaultHit, "cover_rob_fault_side_override")
      if !keepFullTrace then
        val twoLoadRet = laneCanRet(1) & laneMemV(0) & !laneMemW(0) & laneMemV(1) & !laneMemW(1)
        val fourLoadRet = laneCanRet(3) & laneMemV(0) & !laneMemW(0) & laneMemV(1) & !laneMemW(1) &
          laneMemV(2) & !laneMemW(2) & laneMemV(3) & !laneMemW(3)
        DitDahA3Formal.coverActive(twoLoadRet, "cover_rob_multi_load_retire")
        DitDahA3Formal.coverActive(fourLoadRet, "cover_rob_4load_retire")
    }
