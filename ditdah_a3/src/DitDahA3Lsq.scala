// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

class LsqMemReq(addrBits: Int, reqIdBits: Int) extends Bundle:
  val isWrite  = Aligned(Bool())
  val uncached = Aligned(Bool())
  val addr     = Aligned(UInt(addrBits))
  val size     = Aligned(UInt(2))
  val wmask    = Aligned(UInt(8))
  val wdata    = Aligned(UInt(64))
  val reqId    = Aligned(UInt(reqIdBits))

class LsqMemResp(reqIdBits: Int) extends Bundle:
  val isWrite  = Aligned(Bool())
  val reqId    = Aligned(UInt(reqIdBits))
  val rdata    = Aligned(UInt(64))
  val busError = Aligned(Bool())

class LsqAllocSlot(robPtrBits: Int, physBits: Int) extends Bundle:
  val valid       = Aligned(Bool())
  val isLoad      = Aligned(Bool())
  val isStore     = Aligned(Bool())
  val robPtr      = Aligned(UInt(robPtrBits))
  val pdst        = Aligned(UInt(physBits))
  val writesRd    = Aligned(Bool())
  val writesFrd   = Aligned(Bool())
  val memSize     = Aligned(UInt(2))
  val memUnsigned = Aligned(Bool())

class LsqAguInput(idxBits: Int) extends Bundle:
  val valid       = Aligned(Bool())
  val isStore     = Aligned(Bool())
  val qIdx        = Aligned(UInt(idxBits))
  val addr        = Aligned(UInt(64))
  val vaddr       = Aligned(UInt(64))
  val misaligned  = Aligned(Bool())
  val accessFault = Aligned(Bool())
  val faultCause   = Aligned(UInt(6))
  val trapGaddr    = Aligned(UInt(64))
  val trapImplicit = Aligned(Bool())
  val uncached     = Aligned(Bool())

class LsqStDataIn(sqIdxBits: Int) extends Bundle:
  val valid = Aligned(Bool())
  val qIdx  = Aligned(UInt(sqIdxBits))
  val data  = Aligned(UInt(64))

class LsqWbOut(robPtrBits: Int, physBits: Int) extends Bundle:
  val valid     = Aligned(Bool())
  val robPtr    = Aligned(UInt(robPtrBits))
  val pdst      = Aligned(UInt(physBits))
  val writesRd  = Aligned(Bool())
  val writesFrd = Aligned(Bool())
  val value     = Aligned(UInt(64))
  val trap      = Aligned(Bool())
  val trapCause = Aligned(UInt(6))
  val trapTval     = Aligned(UInt(64))
  val trapGaddr    = Aligned(UInt(64))
  val trapImplicit = Aligned(Bool())
  val memValid     = Aligned(Bool())
  val memWrite  = Aligned(Bool())
  val memAddr   = Aligned(UInt(64))
  val memMask   = Aligned(UInt(8))
  val memData   = Aligned(UInt(64))

class DitDahA3LsqIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  private val idxBits = math.max(parameter.lqIdxBits, parameter.sqIdxBits)
  private val pdstB   = math.max(parameter.physRegBits, parameter.fpPhysRegBits)

  val clock = Flipped(Clock())
  val reset = Flipped(Reset())

  val alloc      = Flipped(Vec(4, new LsqAllocSlot(parameter.robPtrBits, pdstB)))
  val allocFire  = Flipped(Bool())
  val canAlloc   = Aligned(Bool())
  val allocLqIdx = Aligned(Vec(4, UInt(parameter.lqIdxBits)))
  val allocSqIdx = Aligned(Vec(4, UInt(parameter.sqIdxBits)))

  val agu         = Flipped(Vec(2, new LsqAguInput(idxBits)))
  val stData      = Flipped(Vec(2, new LsqStDataIn(parameter.sqIdxBits)))
  val aguSpecHit  = Flipped(Vec(2, Bool()))
  val aguSpecData = Flipped(Vec(2, UInt(64)))

  val robHead      = Flipped(UInt(parameter.robPtrBits))
  val retireValid  = Flipped(Vec(4, Bool()))
  val retireRobPtr = Flipped(Vec(4, UInt(parameter.robPtrBits)))
  val retireTrap    = Flipped(Bool())
  val fenceWait     = Flipped(Bool())
  val barrierRobPtr = Flipped(UInt(parameter.robPtrBits))

  val branchSquash = Flipped(Bool())
  val squashRobPtr = Flipped(UInt(parameter.robPtrBits))
  val trapFlush    = Flipped(Bool())

  val memViolation = Aligned(Bool())
  val violRobPtr   = Aligned(UInt(parameter.robPtrBits))

  val earlyLdWake0 = Aligned(new CdbWakeupPort(parameter.physRegBits))
  val earlyLdWake1 = Aligned(new CdbWakeupPort(parameter.physRegBits))

  val wb  = Aligned(new LsqWbOut(parameter.robPtrBits, pdstB))
  val wb1 = Aligned(new LsqWbOut(parameter.robPtrBits, pdstB))

  val memReq   = Aligned(new Decoupled(new LsqMemReq(parameter.physicalAddressBits, idxBits)))
  val memResp  = Flipped(new Decoupled(new LsqMemResp(idxBits)))
  val memReq1  = Aligned(new Decoupled(new DCacheReadReq(parameter.physicalAddressBits, idxBits)))
  val memResp1 = Flipped(new Decoupled(new DCacheReadResp(idxBits)))

  val sqEmpty          = Aligned(Bool())
  val sqCommittedEmpty = Aligned(Bool())
  val memIdle            = Aligned(Bool())
  val lqEmpty            = Aligned(Bool())
  val headUncachedActive = Aligned(Bool())
  val busy               = Aligned(Bool())

/** Out-of-order speculative load queue, store-to-load forwarder, and committed store buffer. */
@generator
object DitDahA3Lsq extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3LsqIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3Lsq"

  private def zeroExt(x: Referable[UInt], srcW: Int, dstW: Int)(using
    Arena, Context, Block, InstanceContext
  ): Referable[UInt] =
    if dstW == srcW then x else (0.B(dstW - srcW) ## x.asBits).asUInt

  private def sizeMask8(sz: Referable[UInt])(using
    Arena, Context, Block, InstanceContext
  ): Referable[UInt] =
    val m = Wire(UInt(8))
    m := 0x01.U(8)
    when(sz === 1.U(2)) { m := 0x03.U(8) }
    when(sz === 2.U(2)) { m := 0x0f.U(8) }
    when(sz === 3.U(2)) { m := 0xff.U(8) }
    m

  private def shiftMask8(sz: Referable[UInt], byteOff: Referable[UInt])(using
    Arena, Context, Block, InstanceContext
  ): Referable[UInt] =
    (sizeMask8(sz) << byteOff).asBits.bits(7, 0).asUInt

  private def shiftDwordData(raw64: Referable[UInt], byteOff: Referable[UInt])(using
    Arena, Context, Block, InstanceContext
  ): Referable[UInt] =
    val sh = (byteOff.asBits ## 0.B(3)).asUInt
    (raw64 << sh).asBits.bits(63, 0).asUInt

  private def extractLoad(
    dword64: Referable[UInt],
    byteOff: Referable[UInt],
    sz: Referable[UInt],
    uns: Referable[Bool],
    isFp: Referable[Bool]
  )(using Arena, Context, Block, InstanceContext): Referable[UInt] =
    val sh      = (byteOff.asBits ## 0.B(3)).asUInt
    val shifted = (dword64 >> sh).asBits.bits(63, 0)
    val b8      = shifted.bits(7, 0)
    val h16     = shifted.bits(15, 0)
    val w32     = shifted.bits(31, 0)
    val bExt    = uns.?((0.B(56) ## b8).asUInt, (b8.bit(7).?(((BigInt(1) << 56) - 1).U(56).asBits, 0.B(56)) ## b8).asUInt)
    val hExt    = uns.?((0.B(48) ## h16).asUInt, (h16.bit(15).?(((BigInt(1) << 48) - 1).U(48).asBits, 0.B(48)) ## h16).asUInt)
    val wExt    = uns.?((0.B(32) ## w32).asUInt, (w32.bit(31).?(((BigInt(1) << 32) - 1).U(32).asBits, 0.B(32)) ## w32).asUInt)
    val hFp     = (BigInt("ffffffffffff", 16).B(48) ## h16).asUInt
    val wFp     = (BigInt("ffffffff", 16).B(32) ## w32).asUInt
    val res     = Wire(UInt(64))
    res := shifted.asUInt
    when(sz === 2.U(2)) { res := isFp.?(wFp, wExt) }
    when(sz === 1.U(2)) { res := isFp.?(hFp, hExt) }
    when(sz === 0.U(2)) { res := bExt }
    res

  // Read the four possible heads in parallel, then match the longest in-order retire subsequence.
  // Returns (headNext, retireGe(0..3), headTags(0..3)) so callers reuse prefix bits and head tags
  // without reconstructing delta or waiting on headNext before scanning the queue tail.
  private def retireQueue(
    io: Interface[DitDahA3LsqIO],
    head: Referable[UInt],
    used: Referable[UInt],
    tags: Seq[Referable[UInt]],
    idxBits: Int,
    rpb: Int
  )(using Arena, Context, Block, InstanceContext): (Referable[UInt], Seq[Referable[Bool]], Seq[Referable[UInt]]) =
    val ptrBits = idxBits + 1
    def orBits(xs: Seq[Referable[Bits]])(using Block): Referable[Bits] =
      if xs.size == 1 then xs.head
      else
        val mid = xs.size / 2
        orBits(xs.take(mid)) | orBits(xs.drop(mid))
    val headTags = Seq.tabulate(4) { offset =>
      val idx = (head + offset.U(ptrBits)).asBits.bits(idxBits - 1, 0).asUInt
      orBits(tags.zipWithIndex.map((t, e) => (idx === e.U(idxBits)).?(t.asBits, 0.B(rpb)))).asUInt
    }
    val matches = Seq.tabulate(4) { offset =>
      Seq.tabulate(4) { lane =>
        if lane < offset then (false.B: Referable[Bool])
        else io.retireValid(lane) & (headTags(offset) === io.retireRobPtr(lane))
      }
    }
    val prefix = (1 to 4).map { n =>
      val paths = (0 until 4).combinations(n).map { lanes =>
        lanes.indices.map(j => matches(j)(lanes(j))).reduce(_ & _)
      }.toSeq
      (used >= n.U(ptrBits)) & DitDahA3Rename.balancedOr(paths)
    }
    val noRet    = io.trapFlush | io.retireTrap
    val retireGe = prefix.map(p => !noRet & p)
    val odd = (prefix(0) & !prefix(1)) | (prefix(2) & !prefix(3))
    val delta = prefix(3).asBits ## (prefix(1) & !prefix(3)).asBits ## odd.asBits
    val advanced = (head + zeroExt(delta.asUInt, 3, ptrBits)).asBits.bits(ptrBits - 1, 0).asUInt
    (noRet.?(head, advanced), retireGe, headTags)

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3LsqIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val lqN    = parameter.lqEntries
    val sqN    = parameter.sqEntries
    val lqIdxB = parameter.lqIdxBits
    val lqPtrB = parameter.lqPtrBits
    val sqIdxB = parameter.sqIdxBits
    val sqPtrB = parameter.sqPtrBits
    val reqIdB = math.max(lqIdxB, sqIdxB)
    val rpb    = parameter.robPtrBits
    val pb     = math.max(parameter.physRegBits, parameter.fpPhysRegBits)
    val paB    = parameter.physicalAddressBits

    // Load Queue state (circular wrap-bit pointers).
    val lqHead = RegInit(0.U(lqPtrB))
    val lqTail = RegInit(0.U(lqPtrB))

    val lqRobPtr    = Seq.fill(lqN)(RegInit(0.U(rpb)))
    val lqPdst      = Seq.fill(lqN)(RegInit(0.U(pb)))
    val lqWritesRd  = Seq.fill(lqN)(RegInit(false.B))
    val lqWritesFrd = Seq.fill(lqN)(RegInit(false.B))
    val lqSize      = Seq.fill(lqN)(RegInit(0.U(2)))
    val lqUnsigned  = Seq.fill(lqN)(RegInit(false.B))
    val lqAddrReady = Seq.fill(lqN)(RegInit(false.B))
    val lqAddr      = Seq.fill(lqN)(RegInit(0.U(64)))
    val lqRmask     = Seq.fill(lqN)(RegInit(0.U(8)))
    val lqUncached  = Seq.fill(lqN)(RegInit(false.B))
    val lqIssued    = Seq.fill(lqN)(RegInit(false.B))
    val lqDone      = Seq.fill(lqN)(RegInit(false.B))
    val lqValue     = Seq.fill(lqN)(RegInit(0.U(64)))
    val lqTrap      = Seq.fill(lqN)(RegInit(false.B))
    val lqTrapCause = Seq.fill(lqN)(RegInit(0.U(6)))
    val lqTrapTval     = Seq.fill(lqN)(RegInit(0.U(64)))
    val lqTrapGaddr    = Seq.fill(lqN)(RegInit(0.U(64)))
    val lqTrapImplicit = Seq.fill(lqN)(RegInit(false.B))
    val lqWbSent       = Seq.fill(lqN)(RegInit(false.B))
    // In-flight tracking persists across squash/flush until the memory response drains.
    val lqInFlight  = Seq.fill(lqN)(RegInit(false.B))
    val lqKilled    = Seq.fill(lqN)(RegInit(false.B))
    val lqForceP0   = Seq.fill(lqN)(RegInit(false.B))
    // Pure-FF live bitmap: replaces the per-entry subtract/compare from lqHead_reg.
    // Maintained to be bit-identical to ((e - lqHeadIdx) mod lqN) < lqUsed (formally proven).
    val lqValidReg  = Seq.fill(lqN)(RegInit(false.B))
    // Pure-FF committed/speculative store live bitmaps.
    // Maintained to be bit-identical to the pointer-derived ranges (formally proven).
    val sqCommValidReg = Seq.fill(sqN)(RegInit(false.B))
    val sqSpecValidReg = Seq.fill(sqN)(RegInit(false.B))
    // Incremental per-load dependency on the youngest live older overlapping SQ entry.
    // Replaces the lqN x sqN combinational CAM with O(1) register lookup (exact: SQ drains oldest-first).
    val lqDepValid  = Seq.fill(lqN)(RegInit(false.B))
    val lqDepSqIdx  = Seq.fill(lqN)(RegInit(0.U(sqIdxB)))
    val lqDepFull   = Seq.fill(lqN)(RegInit(false.B))

    // Store Queue state (sqHead <= sqCommit <= sqTail modulo 2*sqN).
    val sqHead   = RegInit(0.U(sqPtrB))
    val sqCommit = RegInit(0.U(sqPtrB))
    val sqTail   = RegInit(0.U(sqPtrB))

    val sqRobPtr    = Seq.fill(sqN)(RegInit(0.U(rpb)))
    val sqSize      = Seq.fill(sqN)(RegInit(0.U(2)))
    val sqAddrReady = Seq.fill(sqN)(RegInit(false.B))
    val sqDataReady = Seq.fill(sqN)(RegInit(false.B))
    val sqAddr      = Seq.fill(sqN)(RegInit(0.U(64)))
    val sqWmask     = Seq.fill(sqN)(RegInit(0.U(8)))
    val sqData      = Seq.fill(sqN)(RegInit(0.U(64)))
    val sqUncached  = Seq.fill(sqN)(RegInit(false.B))
    val sqTrap      = Seq.fill(sqN)(RegInit(false.B))
    val sqTrapCause = Seq.fill(sqN)(RegInit(0.U(6)))
    val sqTrapTval     = Seq.fill(sqN)(RegInit(0.U(64)))
    val sqTrapGaddr    = Seq.fill(sqN)(RegInit(0.U(64)))
    val sqTrapImplicit = Seq.fill(sqN)(RegInit(false.B))
    val sqWbSent       = Seq.fill(sqN)(RegInit(false.B))

    // Registered memory request buffers guarantee Decoupled stability across squashes.
    val reqValidReg  = RegInit(false.B)
    val reqBitsReg   = Reg(new LsqMemReq(paB, reqIdB))
    val req1ValidReg = RegInit(false.B)
    val req1BitsReg  = Reg(new DCacheReadReq(paB, reqIdB))
    // Committed store drain FSM: 0=Idle, 1=InReqBuf, 2=WaitResp.
    val sqDrainState = RegInit(0.U(2))

    def orTreeBool(xs: Seq[Referable[Bool]])(using Block): Referable[Bool] =
      if xs.size == 1 then xs.head
      else
        val mid = xs.size / 2
        orTreeBool(xs.take(mid)) | orTreeBool(xs.drop(mid))

    def orTreeBits(xs: Seq[Referable[Bits]])(using Block): Referable[Bits] =
      if xs.size == 1 then xs.head
      else
        val mid = xs.size / 2
        orTreeBits(xs.take(mid)) | orTreeBits(xs.drop(mid))

    def readBoolSeq(arr: Seq[Referable[Bool]], idx: Referable[UInt], idxW: Int)(using Block): Referable[Bool] =
      orTreeBool(arr.zipWithIndex.map((v, e) => (idx === e.U(idxW)) & v))

    def readUIntSeq(arr: Seq[Referable[UInt]], idx: Referable[UInt], idxW: Int, dataW: Int)(using Block): Referable[UInt] =
      orTreeBits(arr.zipWithIndex.map((v, e) => (idx === e.U(idxW)).?(v.asBits, 0.B(dataW)))).asUInt

    def pickFirst[T](xs: Seq[(Referable[Bool], T)])(mux: (Referable[Bool], T, T) => T)(using Block): (Referable[Bool], T) =
      if xs.size == 1 then xs.head
      else
        val mid    = xs.size / 2
        val (lv, l) = pickFirst(xs.take(mid))(mux)
        val (rv, r) = pickFirst(xs.drop(mid))(mux)
        (lv | rv, mux(lv, l, r))

    def pickLast[T](xs: Seq[(Referable[Bool], T)])(mux: (Referable[Bool], T, T) => T)(using Block): (Referable[Bool], T) =
      if xs.size == 1 then xs.head
      else
        val mid    = xs.size / 2
        val (lv, l) = pickLast(xs.take(mid))(mux)
        val (rv, r) = pickLast(xs.drop(mid))(mux)
        (lv | rv, mux(rv, r, l))

    def circPickFirstByMask[T](
      geMask: Seq[Referable[Bool]],
      xs: Seq[(Referable[Bool], T)]
    )(mux: (Referable[Bool], T, T) => T)(using Block): (Referable[Bool], T) =
      val (hiV, hiD) = pickFirst(xs.zipWithIndex.map { case ((v, d), i) => (v & geMask(i), d) })(mux)
      val (loV, loD) = pickFirst(xs.zipWithIndex.map { case ((v, d), i) => (v & !geMask(i), d) })(mux)
      (hiV | loV, mux(hiV, hiD, loD))

    def circPickLastByMask[T](
      geMask: Seq[Referable[Bool]],
      xs: Seq[(Referable[Bool], T)]
    )(mux: (Referable[Bool], T, T) => T)(using Block): (Referable[Bool], T) =
      val (loV, loD) = pickLast(xs.zipWithIndex.map { case ((v, d), i) => (v & !geMask(i), d) })(mux)
      val (hiV, hiD) = pickLast(xs.zipWithIndex.map { case ((v, d), i) => (v & geMask(i), d) })(mux)
      (loV | hiV, mux(loV, loD, hiD))

    def robAge(ptr: Referable[UInt])(using Block): Referable[UInt] =
      (ptr - io.robHead).asBits.bits(rpb - 1, 0).asUInt

    // Queue occupancy and live masks.
    val lqUsed    = (lqTail - lqHead).asBits.bits(lqPtrB - 1, 0).asUInt
    val lqFree    = (lqN.U(lqPtrB) - lqUsed).asBits.bits(lqPtrB - 1, 0).asUInt
    val lqHeadIdx = lqHead.asBits.bits(lqIdxB - 1, 0).asUInt

    val sqUsed      = (sqTail - sqHead).asBits.bits(sqPtrB - 1, 0).asUInt
    val sqSpecCount = (sqTail - sqCommit).asBits.bits(sqPtrB - 1, 0).asUInt
    val sqFree      = (sqN.U(sqPtrB) - sqUsed).asBits.bits(sqPtrB - 1, 0).asUInt
    val sqHeadIdx   = sqHead.asBits.bits(sqIdxB - 1, 0).asUInt
    val sqCommitIdx = sqCommit.asBits.bits(sqIdxB - 1, 0).asUInt
    // Shared circular split masks computed once per head pointer instead of per tree.
    val lqGeHead = Seq.tabulate(lqN)(e => e.U(lqIdxB) >= lqHeadIdx)
    val sqGeHead = Seq.tabulate(sqN)(s => s.U(sqIdxB) >= sqHeadIdx)
    // FIFO rank of a live SQ entry: oldest (== sqHead) is 0, youngest (== sqTail - 1) is sqUsed - 1.
    def sqPos(idx: Referable[UInt])(using Block): Referable[UInt] =
      (idx - sqHeadIdx).asBits.bits(sqIdxB - 1, 0).asUInt

    // Live masks now read 0-level pure FF bitmaps (maintained in the LQ/SQ update loops).
    val lqLive = lqValidReg.map[Referable[Bool]](v => v)
    val sqSpecLive = sqSpecValidReg.map[Referable[Bool]](v => v)
    val sqCommS    = sqCommValidReg.map[Referable[Bool]](v => v)
    val sqLiveS    = Seq.tabulate(sqN)(s => sqCommValidReg(s) | sqSpecValidReg(s))

    val lqAddrOff = lqAddr.map(_.asBits.bits(2, 0).asUInt)
    val lqAddrPa  = lqAddr.map(_.asBits.bits(paB - 1, 0).asUInt)
    val sqAddrOff = sqAddr.map(_.asBits.bits(2, 0).asUInt)
    val sqAddrPa  = sqAddr.map(_.asBits.bits(paB - 1, 0).asUInt)
    val sqAddrDw  = sqAddr.map(_.asBits.bits(63, 3).asUInt)
    val sqAddrValid = Seq.tabulate(sqN)(s => sqLiveS(s) & sqAddrReady(s))
    val lqAge     = lqRobPtr.map(ptr => robAge(ptr))
    val sqAgeS    = Seq.tabulate(sqN)(s => robAge(sqRobPtr(s)))

    // Committed store drain completion (declared early: load dependency tracking depends on it).
    val sqHeadIdExt = zeroExt(sqHeadIdx, sqIdxB, reqIdB)
    val sqDrainDone = (sqDrainState === 2.U(2)) & (sqHead =/= sqCommit) &
      io.memResp.valid & io.memResp.bits.isWrite & (io.memResp.bits.reqId === sqHeadIdExt)

    val lqEmpty          = lqHead === lqTail
    val sqEmpty          = sqHead === sqTail
    val sqCommittedEmpty = (sqHead === sqCommit) & (sqDrainState === 0.U(2))
    val anyLqInFlight    = orTreeBool(lqInFlight)

    val stlfPipeValid = RegInit(false.B)
    val stlfPipeLqIdx = RegInit(0.U(lqIdxB))
    val stlfPipeSqIdx = RegInit(0.U(sqIdxB))

    io.lqEmpty            := lqEmpty
    io.sqEmpty            := sqEmpty
    io.sqCommittedEmpty   := sqCommittedEmpty
    io.memIdle            := sqCommittedEmpty & !reqValidReg & !req1ValidReg & !anyLqInFlight
    io.headUncachedActive := !lqEmpty & readBoolSeq(lqUncached, lqHeadIdx, lqIdxB) &
      (readBoolSeq(lqIssued, lqHeadIdx, lqIdxB) | readBoolSeq(lqDone, lqHeadIdx, lqIdxB))
    io.busy               := !lqEmpty | !sqEmpty | reqValidReg | req1ValidReg | (sqDrainState =/= 0.U(2)) | anyLqInFlight | stlfPipeValid

    // -------------------------------------------------------------------------
    // 4-wide Dispatch allocation counting and index assignment.
    // -------------------------------------------------------------------------
    val allocIsLd = Seq.tabulate(4)(i => io.alloc(i).valid & io.alloc(i).isLoad)
    val allocIsSt = Seq.tabulate(4)(i => io.alloc(i).valid & io.alloc(i).isStore)

    val ldOff = new Array[Referable[UInt]](5)
    val stOff = new Array[Referable[UInt]](5)
    ldOff(0) = 0.U(3)
    stOff(0) = 0.U(3)
    for i <- 0 until 4 do
      ldOff(i + 1) = (ldOff(i) + allocIsLd(i).?(1.U(3), 0.U(3))).asBits.bits(2, 0).asUInt
      stOff(i + 1) = (stOff(i) + allocIsSt(i).?(1.U(3), 0.U(3))).asBits.bits(2, 0).asUInt

    val allocLoadCnt = zeroExt(ldOff(4), 3, lqPtrB)
    val allocStoreCnt = zeroExt(stOff(4), 3, sqPtrB)

    val canAlloc = (lqFree >= allocLoadCnt) & (sqFree >= allocStoreCnt)
    io.canAlloc := canAlloc

    val allocLqPtrs = Seq.tabulate(4)(i => (lqTail + zeroExt(ldOff(i), 3, lqPtrB)).asBits.bits(lqPtrB - 1, 0).asUInt)
    val allocSqPtrs = Seq.tabulate(4)(i => (sqTail + zeroExt(stOff(i), 3, sqPtrB)).asBits.bits(sqPtrB - 1, 0).asUInt)
    for i <- 0 until 4 do
      io.allocLqIdx(i) := allocLqPtrs(i).asBits.bits(lqIdxB - 1, 0).asUInt
      io.allocSqIdx(i) := allocSqPtrs(i).asBits.bits(sqIdxB - 1, 0).asUInt

    val doAlloc = io.allocFire & canAlloc & !io.trapFlush & !io.branchSquash

    // -------------------------------------------------------------------------
    // Retire (in-order LQ deallocation + SQ commit advance) and Branch Squash.
    // -------------------------------------------------------------------------
    val (lqHeadNext, lqRetireGe, lqHeadTags) = retireQueue(io, lqHead, lqUsed, lqRobPtr, lqIdxB, rpb)
    val (sqCommitNext, sqCommitGe, sqCommitTags) = retireQueue(io, sqCommit, sqSpecCount, sqRobPtr, sqIdxB, rpb)

    val lqHeadPtrs = Seq.tabulate(4)(k => (lqHead + k.U(lqPtrB)).asBits.bits(lqPtrB - 1, 0).asUInt)
    val lqHeadPlus = lqHeadPtrs.map(_.asBits.bits(lqIdxB - 1, 0).asUInt)
    val lqIsHead4  = Seq.tabulate(lqN) { e =>
      val eU = e.U(lqIdxB)
      orTreeBool((0 until 4).map(k => eU === lqHeadPlus(k)))
    }
    val lqRetireHit = Seq.tabulate(lqN) { e =>
      val eU = e.U(lqIdxB)
      orTreeBool((0 until 4).map(k => lqRetireGe(k) & (eU === lqHeadPlus(k))))
    }
    val sqCommitPtrs = Seq.tabulate(4)(k => (sqCommit + k.U(sqPtrB)).asBits.bits(sqPtrB - 1, 0).asUInt)
    val sqCommitPlus = sqCommitPtrs.map(_.asBits.bits(sqIdxB - 1, 0).asUInt)
    val sqIsCommit4  = Seq.tabulate(sqN) { s =>
      val sU = s.U(sqIdxB)
      orTreeBool((0 until 4).map(k => sU === sqCommitPlus(k)))
    }
    val sqCommitHit = Seq.tabulate(sqN) { s =>
      val sU = s.U(sqIdxB)
      orTreeBool((0 until 4).map(k => sqCommitGe(k) & (sU === sqCommitPlus(k))))
    }

    val squashAge = robAge(io.squashRobPtr)

    // Parallelize the LQ tail scan with retireQueue: the 4 head entries are resolved
    // directly from lqHeadTags/lqRetireGe while the remaining entries scan from pure FFs.
    val lqHeadWrap = lqHead.asBits.bit(lqIdxB)
    val lqInRem    = Seq.tabulate(lqN)(e => lqValidReg(e) & !lqRetireHit(e))
    val (lqTailKillFound, lqTailKillPtr) = circPickFirstByMask(lqGeHead, (0 until lqN).map { e =>
      val pEWrap = lqHeadWrap ^ !lqGeHead(e)
      val pE     = (pEWrap.asBits ## e.U(lqIdxB).asBits).asUInt
      val keepE  = lqAge(e) <= squashAge
      (lqValidReg(e) & !lqIsHead4(e) & !keepE, pE)
    })((sel, a, b) => sel.?(a, b))
    val lqHeadKill = Seq.tabulate(4) { k =>
      (lqUsed > k.U(lqPtrB)) & !lqRetireGe(k) & (robAge(lqHeadTags(k)) > squashAge)
    }
    val lqKillFound = lqHeadKill(0) | lqHeadKill(1) | lqHeadKill(2) | lqHeadKill(3) | lqTailKillFound
    val lqFirstKillPtr = lqHeadKill(0).?(lqHeadPtrs(0),
      lqHeadKill(1).?(lqHeadPtrs(1),
        lqHeadKill(2).?(lqHeadPtrs(2),
          lqHeadKill(3).?(lqHeadPtrs(3), lqTailKillPtr))))
    val lqSurvTail = lqKillFound.?(lqFirstKillPtr, lqTail)

    val sqCommitWrap = sqCommit.asBits.bit(sqIdxB)
    val sqGeCommit   = Seq.tabulate(sqN)(s => s.U(sqIdxB) >= sqCommitIdx)
    val sqInRem      = Seq.tabulate(sqN)(s => sqSpecValidReg(s) & !sqCommitHit(s))
    val (sqTailKillFound, sqTailKillPtr) = circPickFirstByMask(sqGeCommit, (0 until sqN).map { s =>
      val pSWrap = sqCommitWrap ^ !sqGeCommit(s)
      val pS     = (pSWrap.asBits ## s.U(sqIdxB).asBits).asUInt
      val keepS  = sqAgeS(s) <= squashAge
      (sqSpecValidReg(s) & !sqIsCommit4(s) & !keepS, pS)
    })((sel, a, b) => sel.?(a, b))
    val sqHeadKill = Seq.tabulate(4) { k =>
      (sqSpecCount > k.U(sqPtrB)) & !sqCommitGe(k) & (robAge(sqCommitTags(k)) > squashAge)
    }
    val sqKillFound = sqHeadKill(0) | sqHeadKill(1) | sqHeadKill(2) | sqHeadKill(3) | sqTailKillFound
    val sqFirstKillPtr = sqHeadKill(0).?(sqCommitPtrs(0),
      sqHeadKill(1).?(sqCommitPtrs(1),
        sqHeadKill(2).?(sqCommitPtrs(2),
          sqHeadKill(3).?(sqCommitPtrs(3), sqTailKillPtr))))
    val sqSurvTail = sqKillFound.?(sqFirstKillPtr, sqTail)

    val lqSurvIdx    = lqSurvTail.asBits.bits(lqIdxB - 1, 0).asUInt
    val lqSurvGeHead = lqSurvIdx >= lqHeadIdx
    val lqSquashHit  = Seq.tabulate(lqN) { e =>
      val geSurv     = e.U(lqIdxB) >= lqSurvIdx
      val atOrAfter  = lqSurvGeHead.?(!lqGeHead(e) | geSurv, !lqGeHead(e) & geSurv)
      io.trapFlush | (io.branchSquash & lqKillFound & lqInRem(e) & atOrAfter)
    }
    val sqSurvIdx      = sqSurvTail.asBits.bits(sqIdxB - 1, 0).asUInt
    val sqSurvGeCommit = sqSurvIdx >= sqCommitIdx
    val sqSquashHit    = Seq.tabulate(sqN) { s =>
      val geSurv    = s.U(sqIdxB) >= sqSurvIdx
      val atOrAfter = sqSurvGeCommit.?(!sqGeCommit(s) | geSurv, !sqGeCommit(s) & geSurv)
      io.branchSquash & sqKillFound & sqInRem(s) & atOrAfter
    }

    // -------------------------------------------------------------------------
    // Dual AGU decoding and Memory-Order Violation Detection.
    // -------------------------------------------------------------------------
    val aguLqIdx = Seq.tabulate(2)(p => io.agu(p).qIdx.asBits.bits(lqIdxB - 1, 0).asUInt)
    val aguSqIdx = Seq.tabulate(2)(p => io.agu(p).qIdx.asBits.bits(sqIdxB - 1, 0).asUInt)
    val aguLdFire = Seq.tabulate(2) { p =>
      !io.trapFlush & io.agu(p).valid & !io.agu(p).isStore &
        readBoolSeq(lqLive, aguLqIdx(p), lqIdxB)
    }
    // Registered AGU stores can veto a conflicting launch. Only the SQ supplies forwarded data.
    val sqWaitingAddr = Seq.tabulate(sqN)(s => sqSpecLive(s) & !sqAddrReady(s))
    val aguStAddrNew = Seq.tabulate(2) { p =>
      io.agu(p).valid & io.agu(p).isStore & readBoolSeq(sqWaitingAddr, aguSqIdx(p), sqIdxB)
    }
    val aguStAge    = Seq.tabulate(2)(p => readUIntSeq(sqAgeS, aguSqIdx(p), sqIdxB, rpb))
    val aguStSize   = Seq.tabulate(2)(p => readUIntSeq(sqSize, aguSqIdx(p), sqIdxB, 2))
    val aguStWmask  = Seq.tabulate(2)(p => shiftMask8(aguStSize(p), io.agu(p).addr.asBits.bits(2, 0).asUInt))
    // AGU store address resolutions that really commit to the SQ this cycle (matches sqAddrHit).
    val aguStAlive = Seq.tabulate(2) { p =>
      aguStAddrNew(p) & !io.trapFlush & !(io.branchSquash & (aguStAge(p) > squashAge))
    }
    val aguStEff = Seq(
      aguStAlive(0),
      aguStAlive(1) & !(aguStAlive(0) & (aguSqIdx(0) === aguSqIdx(1)))
    )

    def incomingStoreOverlap(
      s: Int, age: Referable[UInt], dw: Referable[Bits], mask: Referable[UInt]
    )(using Block): Referable[Bool] =
      aguStAddrNew(s) & (aguStAge(s) < age) & (io.agu(s).addr.asBits.bits(63, 3) === dw) &
        ((aguStWmask(s).asBits & mask.asBits) =/= 0.B(8))

    // A newly resolved store blocks an unissued load and replays an already executed one.
    val lqStOverlap = Seq.tabulate(lqN, 2) { (e, s) =>
      incomingStoreOverlap(s, lqAge(e), lqAddr(e).asBits.bits(63, 3), lqRmask(e))
    }
    val lqStBlocked = lqStOverlap.map(row => orTreeBool(row))
    // Only stores that actually take their address this cycle enter the per-load dependency state.
    val lqStOvEff = Seq.tabulate(lqN, 2)((e, s) => lqStOverlap(e)(s) & aguStEff(s))
    val lqViol = Seq.tabulate(lqN) { e =>
      val execDone = lqLive(e) & !lqSquashHit(e) & lqAddrReady(e) & (lqIssued(e) | lqDone(e)) & !lqTrap(e)
      execDone & orTreeBool((0 until 2).map { s =>
        lqStOverlap(e)(s) & !io.agu(s).misaligned & !io.agu(s).accessFault
      })
    }

    val (violValid, violRobPtr) = circPickFirstByMask(lqGeHead, (0 until lqN).map { e =>
      (lqViol(e), lqRobPtr(e): Referable[UInt])
    })((sel, a, b) => sel.?(a, b))
    io.memViolation := violValid
    io.violRobPtr   := violRobPtr

    // -------------------------------------------------------------------------
    // Speculative Out-of-Order Load Execution & Store-to-Load Forwarding (STLF).
    // -------------------------------------------------------------------------
    val lqStlfPreHit  = new Array[Referable[Bool]](lqN)
    val lqStlfHit     = new Array[Referable[Bool]](lqN)
    val lqStlfSqIdx   = new Array[Referable[UInt]](lqN)
    val lqStoreMatch  = new Array[Referable[Bool]](lqN)
    val lqMemPreCand  = new Array[Referable[Bool]](lqN)
    val lqMem1PreCand = new Array[Referable[Bool]](lqN)
    val lqMemCand     = new Array[Referable[Bool]](lqN)
    val lqMem1Cand    = new Array[Referable[Bool]](lqN)

    val barAge = robAge(io.barrierRobPtr)
    val sqCanFwd = Seq.tabulate(sqN)(s => sqAddrValid(s) & sqDataReady(s) & !sqTrap(s))
    for e <- 0 until lqN do
      val lqAgeE  = lqAge(e)
      val blockedByBarrier = io.fenceWait & (lqAgeE > barAge)
      val orderOk = !blockedByBarrier & (!lqUncached(e) | ((lqRobPtr(e) === io.robHead) & sqCommittedEmpty))
      val baseCand = lqLive(e) & lqAddrReady(e) & !lqIssued(e) & !lqDone(e) & !lqTrap(e) & orderOk
      val cand    = baseCand & !lqStBlocked(e)

      // O(1) pure-FF lookup of the youngest live older overlapping SQ entry tracked per load.
      val mSqIdx  = lqDepSqIdx(e)
      val mValid  = lqDepValid(e) & readBoolSeq(sqAddrValid, mSqIdx, sqIdxB)
      val mFull   = mValid & lqDepFull(e)
      val mDataOk = mValid & readBoolSeq(sqCanFwd, mSqIdx, sqIdxB)

      // Pick STLF and memory-launch candidates from pure-FF readiness before applying the late
      // AGU-store overlap veto at the root (doStlfHit/queuedP0/queuedP1), keeping aguStAge off
      // the sqData/extractLoad and lqAddrPa mux datapaths.
      val inStlfPipe   = stlfPipeValid & (stlfPipeLqIdx === e.U(lqIdxB))
      lqStlfPreHit(e)  = baseCand & !inStlfPipe & mValid & mFull & mDataOk
      lqStlfHit(e)     = cand & !inStlfPipe & mValid & mFull & mDataOk
      lqStlfSqIdx(e)   = mSqIdx
      lqStoreMatch(e)  = mValid
      lqMemPreCand(e)  = baseCand & !inStlfPipe & !mValid & !lqInFlight(e)
      lqMem1PreCand(e) = lqMemPreCand(e) & !lqUncached(e) & !lqForceP0(e)
      lqMemCand(e)     = cand & !inStlfPipe & !mValid & !lqInFlight(e)
      lqMem1Cand(e)    = lqMemCand(e) & !lqUncached(e) & !lqForceP0(e)

    // Rotation-free pick-first for STLF and parity-split pick-first for dual-port memory launch:
    // opposite parity banks keep Port 0 and Port 1 strictly distinct without a 2-way circular tree.
    val (selStlfValid, selStlfPacked) = pickFirst((0 until lqN).map { e =>
      (lqStlfPreHit(e), e.U(lqIdxB).asBits ## lqStlfSqIdx(e).asBits)
    })((sel, a, b) => sel.?(a, b))
    val selStlfIdx   = selStlfValid.?(selStlfPacked.bits(lqIdxB + sqIdxB - 1, sqIdxB).asUInt, 0.U(lqIdxB))
    val selStlfSqIdx = selStlfValid.?(selStlfPacked.bits(sqIdxB - 1, 0).asUInt, 0.U(sqIdxB))

    val (evM0V, evM0Idx) = pickFirst[Referable[UInt]](
      (0 until lqN by 2).map(e => (lqMemPreCand(e), e.U(lqIdxB): Referable[UInt]))
    )((sel, a, b) => sel.?(a, b))
    val (odM0V, odM0Idx) = pickFirst[Referable[UInt]](
      (1 until lqN by 2).map(e => (lqMemPreCand(e), e.U(lqIdxB): Referable[UInt]))
    )((sel, a, b) => sel.?(a, b))
    val selMemLdValid = evM0V | odM0V
    val selMemLdIdx   = evM0V.?(evM0Idx, odM0Idx)

    val (evM1V, evM1Idx) = pickFirst[Referable[UInt]](
      (0 until lqN by 2).map(e => (lqMem1PreCand(e), e.U(lqIdxB): Referable[UInt]))
    )((sel, a, b) => sel.?(a, b))
    val (odM1V, odM1Idx) = pickFirst[Referable[UInt]](
      (1 until lqN by 2).map(e => (lqMem1PreCand(e), e.U(lqIdxB): Referable[UInt]))
    )((sel, a, b) => sel.?(a, b))

    val loadExecGate = !io.trapFlush & !io.branchSquash
    val selStlfBlocked = readBoolSeq(lqStBlocked, selStlfIdx, lqIdxB)
    val selStlfDraining = sqDrainDone & (selStlfSqIdx === sqHeadIdx)
    val doStlfLaunch = loadExecGate & selStlfValid & !selStlfBlocked & !selStlfDraining

    val stlfPipeLive    = readBoolSeq(lqLive, stlfPipeLqIdx, lqIdxB)
    val stlfPipeBlocked = readBoolSeq(lqStBlocked, stlfPipeLqIdx, lqIdxB)
    val doStlfHit       = loadExecGate & stlfPipeValid & stlfPipeLive & !stlfPipeBlocked

    // Zero-bubble direct-AGU L1D bypass candidate trees and per-load store dependency tracking.
    // Store-to-load forwarding completes on the next cycle via the pure-FF queued STLF path.
    val aguLdRob        = Seq.tabulate(2)(p => readUIntSeq(lqRobPtr, aguLqIdx(p), lqIdxB, rpb))
    val aguLdSz         = Seq.tabulate(2)(p => readUIntSeq(lqSize, aguLqIdx(p), lqIdxB, 2))
    val aguLdAddrPa     = Seq.tabulate(2)(p => io.agu(p).addr.asBits.bits(paB - 1, 0).asUInt)
    val aguDirectCand   = new Array[Referable[Bool]](2)
    val aguStoreMatch   = new Array[Referable[Bool]](2)
    val aguSpecComplete = new Array[Referable[Bool]](2)
    val aguSpecValue    = new Array[Referable[UInt]](2)
    val stAguBlocksLoad = new Array[Referable[Bool]](2)
    val aguDepValid     = new Array[Referable[Bool]](2)
    val aguDepSqIdx     = new Array[Referable[UInt]](2)
    val aguDepFull      = new Array[Referable[Bool]](2)
    val aguStlfCand     = new Array[Referable[Bool]](2)
    for p <- 0 until 2 do
      val idxP    = aguLqIdx(p)
      val ageP    = readUIntSeq(lqAge, idxP, lqIdxB, rpb)
      val ldOffP  = io.agu(p).addr.asBits.bits(2, 0).asUInt
      val rmaskP  = shiftMask8(aguLdSz(p), ldOffP)
      val dwP     = io.agu(p).addr.asBits.bits(63, 3)
      val barBlkP = io.fenceWait & (ageP > barAge)
      val dupIdx  = if p == 1 then aguLdFire(0) & (aguLqIdx(0) === idxP) else false.B
      val freshP  = !readBoolSeq(lqAddrReady, idxP, lqIdxB) & !readBoolSeq(lqIssued, idxP, lqIdxB) &
        !readBoolSeq(lqDone, idxP, lqIdxB) & !readBoolSeq(lqTrap, idxP, lqIdxB) &
        !readBoolSeq(lqInFlight, idxP, lqIdxB)
      stAguBlocksLoad(p) = incomingStoreOverlap(1 - p, ageP, dwP, rmaskP)
      val baseOkP = aguLdFire(p) & !io.agu(p).misaligned & !io.agu(p).accessFault &
        freshP & !barBlkP & !dupIdx & !stAguBlocksLoad(p) & !io.agu(p).uncached

      val hitS    = new Array[Referable[Bool]](sqN)
      val fullS   = new Array[Referable[Bool]](sqN)
      for s <- 0 until sqN do
        val isOlder = sqAddrValid(s) & (sqCommS(s) | (sqAgeS(s) < ageP))
        val sameDw  = sqAddrDw(s).asBits === dwP
        val ovMask  = sqWmask(s).asBits & rmaskP.asBits
        hitS(s)    = isOlder & sameDw & (ovMask =/= 0.B(8))
        fullS(s)   = ovMask === rmaskP.asBits

      // Select the youngest live dependency (current hits plus the sibling AGU store) directly
      // before circular pick, avoiding a post-pick sqPos compare in the critical path.
      val otherOvP   = stAguBlocksLoad(p) & aguStEff(1 - p) &
        !(sqDrainDone & (aguSqIdx(1 - p) === sqHeadIdx))
      val otherFullP = (aguStWmask(1 - p).asBits & rmaskP.asBits) === rmaskP.asBits
      val depHitS    = new Array[Referable[Bool]](sqN)
      val depPackedS = new Array[Referable[Bits]](sqN)
      for s <- 0 until sqN do
        val sIsDraining = sqDrainDone & (s.U(sqIdxB) === sqHeadIdx)
        val sIsOther    = otherOvP & (aguSqIdx(1 - p) === s.U(sqIdxB))
        val sHitAlive   = hitS(s) & !sIsDraining
        depHitS(s)    = sHitAlive | sIsOther
        val sFull     = sIsOther.?(otherFullP, fullS(s))
        val sFastFwd  = sHitAlive & !sIsOther & sqCanFwd(s) & fullS(s)
        depPackedS(s) = sFastFwd.asBits ## sFull.asBits ## s.U(sqIdxB).asBits
      val (depValidP, depPackedP) = circPickLastByMask(sqGeHead,
        (0 until sqN).map(s => (depHitS(s), depPackedS(s))))((sel, a, b) => sel.?(a, b))

      val sqAnyOvP   = orTreeBool(hitS.toSeq)
      val aguUnsP    = readBoolSeq(lqUnsigned, idxP, lqIdxB)
      val aguFpP     = readBoolSeq(lqWritesFrd, idxP, lqIdxB)

      aguStoreMatch(p)   = sqAnyOvP
      aguDirectCand(p)   = baseOkP & !sqAnyOvP
      aguSpecComplete(p) = (parameter.l1DBytes > 0).B & loadExecGate & aguDirectCand(p) & io.aguSpecHit(p)
      aguSpecValue(p)    = extractLoad(io.aguSpecData(p), ldOffP, aguLdSz(p), aguUnsP, aguFpP)

      // Next-cycle dependency state for a load whose address resolves on this AGU now.
      aguDepValid(p) = depValidP
      aguDepSqIdx(p) = depValidP.?(depPackedP.bits(sqIdxB - 1, 0).asUInt, 0.U(sqIdxB))
      aguDepFull(p)  = depValidP & depPackedP.bit(sqIdxB)
      aguStlfCand(p) = loadExecGate & baseOkP & depValidP & depPackedP.bit(sqIdxB + 1)

    // Register the selected STLF load/store indices so store-data read and byte shift run next cycle.
    val aguStlfAny   = aguStlfCand(0) | aguStlfCand(1)
    val aguStlfLqIdx = aguStlfCand(0).?(aguLqIdx(0), aguLqIdx(1))
    val aguStlfSqIdx = aguStlfCand(0).?(aguDepSqIdx(0), aguDepSqIdx(1))
    val stlfPipePush = doStlfLaunch | aguStlfAny
    stlfPipeValid := stlfPipePush
    when(stlfPipePush) {
      stlfPipeLqIdx := doStlfLaunch.?(selStlfIdx, aguStlfLqIdx)
      stlfPipeSqIdx := doStlfLaunch.?(selStlfSqIdx, aguStlfSqIdx)
    }

    val stlfRawData  = readUIntSeq(sqData, stlfPipeSqIdx, sqIdxB, 64)
    val stlfStOff    = readUIntSeq(sqAddrOff, stlfPipeSqIdx, sqIdxB, 3)
    val stlfLdOff    = readUIntSeq(lqAddrOff, stlfPipeLqIdx, lqIdxB, 3)
    val stlfRelOff   = (stlfLdOff - stlfStOff).asBits.bits(2, 0).asUInt
    val stlfLdSz     = readUIntSeq(lqSize, stlfPipeLqIdx, lqIdxB, 2)
    val stlfLdUns    = readBoolSeq(lqUnsigned, stlfPipeLqIdx, lqIdxB)
    val stlfLdFp     = readBoolSeq(lqWritesFrd, stlfPipeLqIdx, lqIdxB)
    val stlfValue    = extractLoad(stlfRawData, stlfRelOff, stlfLdSz, stlfLdUns, stlfLdFp)

    // -------------------------------------------------------------------------
    // Dual-Port Memory Request Arbitration (Port 0: Store > Load; Port 1: Read-Only Hit).
    // -------------------------------------------------------------------------
    val sqHeadAddrRdy = readBoolSeq(sqAddrReady, sqHeadIdx, sqIdxB)
    val sqHeadDataRdy = readBoolSeq(sqDataReady, sqHeadIdx, sqIdxB)
    val sqHeadTrap    = readBoolSeq(sqTrap, sqHeadIdx, sqIdxB)
    val sqHeadAddrPa  = readUIntSeq(sqAddrPa, sqHeadIdx, sqIdxB, paB)
    val sqHeadSize    = readUIntSeq(sqSize, sqHeadIdx, sqIdxB, 2)
    val sqHeadWmask   = readUIntSeq(sqWmask, sqHeadIdx, sqIdxB, 8)
    val sqHeadData    = readUIntSeq(sqData, sqHeadIdx, sqIdxB, 64)
    val sqHeadUnc     = readBoolSeq(sqUncached, sqHeadIdx, sqIdxB)

    val sqCanLaunch = (sqDrainState === 0.U(2)) & (sqHead =/= sqCommit) & sqHeadAddrRdy & sqHeadDataRdy & !sqHeadTrap

    // Select both ports before observing ready. With L1D enabled, VIPT spec hits complete in C1
    // while rare spec misses launch from pure-FF queuedP0/P1 on C2 (avoiding SRAM-to-SRAM paths).
    val aguNeedsReq    = Seq.tabulate(2)(p => aguDirectCand(p) & !aguSpecComplete(p))
    val p0Avail        = !reqValidReg & !sqCanLaunch & loadExecGate
    val selMemLdBlocked = readBoolSeq(lqStBlocked, selMemLdIdx, lqIdxB)
    val queuedP0       = p0Avail & selMemLdValid & !selMemLdBlocked
    val directP0Valid  = (parameter.l1DBytes == 0).B & p0Avail & !queuedP0 & (aguNeedsReq(0) | aguNeedsReq(1))
    val p0LoadFire     = queuedP0 | directP0Valid
    val p0LoadIdx      = queuedP0.?(selMemLdIdx, aguNeedsReq(0).?(aguLqIdx(0), aguLqIdx(1)))
    val p0LoadAddr     = queuedP0.?(readUIntSeq(lqAddrPa, selMemLdIdx, lqIdxB, paB),
      aguNeedsReq(0).?(aguLdAddrPa(0), aguLdAddrPa(1)))
    val p0LoadSize     = queuedP0.?(readUIntSeq(lqSize, selMemLdIdx, lqIdxB, 2),
      aguNeedsReq(0).?(aguLdSz(0), aguLdSz(1)))
    val p0LoadUncached = queuedP0 & readBoolSeq(lqUncached, selMemLdIdx, lqIdxB)

    // Parity-disjoint Port 1 selection: when Port 0 targets one parity bank, Port 1 draws from
    // the opposite bank without depending on the late lqStBlocked veto.
    val p0TakesEven = p0Avail & evM0V
    val p0TakesOdd  = p0Avail & !evM0V & odM0V
    val p1CandValid = p0TakesEven.?(odM1V, p0TakesOdd.?(evM1V, evM1V | odM1V))
    val p1CandIdx   = p0TakesEven.?(odM1Idx, p0TakesOdd.?(evM1Idx, evM1V.?(evM1Idx, odM1Idx)))
    val p1Avail     = (parameter.l1DBytes > 0).B & !req1ValidReg & loadExecGate
    val p1CandBlocked = readBoolSeq(lqStBlocked, p1CandIdx, lqIdxB)
    val queuedP1       = p1Avail & p1CandValid & !p1CandBlocked
    val directP1Valid  = false.B
    val p1LoadFire     = queuedP1
    val p1LoadIdx      = p1CandIdx
    val p1LoadAddr     = readUIntSeq(lqAddrPa, p1CandIdx, lqIdxB, paB)
    val p1LoadUncached = readBoolSeq(lqUncached, p1CandIdx, lqIdxB)

    val doStoreDirect = !reqValidReg & sqCanLaunch
    val sqHeadWdata   = shiftDwordData(sqHeadData, sqHeadAddrPa.asBits.bits(2, 0).asUInt)

    io.memReq.valid         := reqValidReg | doStoreDirect | p0LoadFire
    io.memReq.bits.isWrite  := reqValidReg.?(reqBitsReg.isWrite, doStoreDirect)
    io.memReq.bits.uncached := reqValidReg.?(reqBitsReg.uncached, doStoreDirect.?(sqHeadUnc, p0LoadUncached))
    io.memReq.bits.addr     := reqValidReg.?(reqBitsReg.addr, doStoreDirect.?(sqHeadAddrPa, p0LoadAddr))
    io.memReq.bits.size     := reqValidReg.?(reqBitsReg.size, doStoreDirect.?(sqHeadSize, p0LoadSize))
    io.memReq.bits.wmask    := reqValidReg.?(reqBitsReg.wmask, doStoreDirect.?(sqHeadWmask, 0.U(8)))
    io.memReq.bits.wdata    := reqValidReg.?(reqBitsReg.wdata, doStoreDirect.?(sqHeadWdata, 0.U(64)))
    io.memReq.bits.reqId    := reqValidReg.?(reqBitsReg.reqId, doStoreDirect.?(sqHeadIdExt, zeroExt(p0LoadIdx, lqIdxB, reqIdB)))
    io.memResp.ready        := true.B

    io.memReq1.valid        := req1ValidReg | p1LoadFire
    io.memReq1.bits.addr    := req1ValidReg.?(req1BitsReg.addr, p1LoadAddr)
    io.memReq1.bits.reqId   := req1ValidReg.?(req1BitsReg.reqId, zeroExt(p1LoadIdx, lqIdxB, reqIdB))
    io.memResp1.ready       := true.B

    val memReqFire    = reqValidReg & io.memReq.ready

    val memRespLoadFire = io.memResp.valid & !io.memResp.bits.isWrite
    val memRespLqIdx    = io.memResp.bits.reqId.asBits.bits(lqIdxB - 1, 0).asUInt
    val memRespLdOff    = readUIntSeq(lqAddrOff, memRespLqIdx, lqIdxB, 3)
    val memRespLdSz     = readUIntSeq(lqSize, memRespLqIdx, lqIdxB, 2)
    val memRespLdUns    = readBoolSeq(lqUnsigned, memRespLqIdx, lqIdxB)
    val memRespLdFp     = readBoolSeq(lqWritesFrd, memRespLqIdx, lqIdxB)
    val memRespLdVal    = extractLoad(io.memResp.bits.rdata, memRespLdOff, memRespLdSz, memRespLdUns, memRespLdFp)

    val memResp1Fire  = io.memResp1.valid
    val memResp1LqIdx = io.memResp1.bits.reqId.asBits.bits(lqIdxB - 1, 0).asUInt
    val memResp1LdOff = readUIntSeq(lqAddrOff, memResp1LqIdx, lqIdxB, 3)
    val memResp1LdSz  = readUIntSeq(lqSize, memResp1LqIdx, lqIdxB, 2)
    val memResp1LdUns = readBoolSeq(lqUnsigned, memResp1LqIdx, lqIdxB)
    val memResp1LdFp  = readBoolSeq(lqWritesFrd, memResp1LqIdx, lqIdxB)
    val memResp1LdVal = extractLoad(io.memResp1.bits.rdata, memResp1LdOff, memResp1LdSz, memResp1LdUns, memResp1LdFp)

    when(io.memReq.ready) { reqValidReg := false.B }
    when((p0LoadFire | doStoreDirect) & !io.memReq.ready) {
      reqValidReg := true.B
      reqBitsReg  :<= io.memReq.bits
    }
    when(io.memReq1.ready) { req1ValidReg := false.B }
    when(p1LoadFire & !io.memReq1.ready) {
      req1ValidReg := true.B
      req1BitsReg  :<= io.memReq1.bits
    }

    when(sqDrainState === 0.U(2)) {
      when(doStoreDirect) {
        sqDrainState := io.memReq.ready.?(2.U(2), 1.U(2))
      }
    }.otherwise {
      when(sqDrainState === 1.U(2)) {
        when(memReqFire) { sqDrainState := 2.U(2) }
      }.otherwise {
        when(sqDrainDone) { sqDrainState := 0.U(2) }
      }
    }

    // -------------------------------------------------------------------------
    // Load-first dual writeback.
    // -------------------------------------------------------------------------
    // A queued forward can complete alongside both AGUs. A squash can also defer writeback.
    // Reserve both advertised slots until the first cycle in which surviving loads can write.
    val wbLdPending = Seq.tabulate(lqN)(e => lqLive(e) & lqDone(e) & !lqWbSent(e))
    // Rotation-free arbitration: parity-split pick-first trees keep one candidate per bank, so
    // the arbitration depth halves. Reservations still take absolute priority (below) and ROB
    // retirement/commit stays strictly in order.
    val evenLdItems = (0 until lqN by 2).map(e => (wbLdPending(e), e.U(lqIdxB): Referable[UInt]))
    val oddLdItems  = (1 until lqN by 2).map(e => (wbLdPending(e), e.U(lqIdxB): Referable[UInt]))
    val (evLdV, evLdIdx) = pickFirst[Referable[UInt]](evenLdItems)((s, a, b) => s.?(a, b))
    val (odLdV, odLdIdx) = pickFirst[Referable[UInt]](oddLdItems)((s, a, b) => s.?(a, b))
    val intPb = parameter.physRegBits
    val earlyGate = loadExecGate
    val earlyPdst = Seq.tabulate(2) { p =>
      readUIntSeq(lqPdst, aguLqIdx(p), lqIdxB, pb).asBits.bits(intPb - 1, 0).asUInt
    }
    val earlyCand = Seq.tabulate(2) { p =>
      earlyGate & aguSpecComplete(p) &
        readBoolSeq(lqWritesRd, aguLqIdx(p), lqIdxB) & !readBoolSeq(lqWritesFrd, aguLqIdx(p), lqIdxB) &
        (earlyPdst(p) =/= 0.U(intPb))
    }
    val distinct = (aguLqIdx(0) =/= aguLqIdx(1)) & (aguLdRob(0) =/= aguLdRob(1)) & (earlyPdst(0) =/= earlyPdst(1))
    val earlyValid = Seq(earlyCand(0), earlyCand(1) & (!earlyCand(0) | distinct))
    val reservedIdx = Seq.fill(2)(RegInit(0.U(lqIdxB)))
    val reservedValid = Seq.fill(2)(RegInit(false.B))
    val reserved = Seq.tabulate(2) { p =>
      val pending = reservedValid(p) & readBoolSeq(wbLdPending, reservedIdx(p), lqIdxB)
      reservedValid(p) := earlyValid(p) | (io.branchSquash & !io.trapFlush & pending)
      when(earlyValid(p)) { reservedIdx(p) := aguLqIdx(p) }
      pending
    }
    io.earlyLdWake0.valid := earlyValid(0)
    io.earlyLdWake0.pdst  := earlyPdst(0)
    io.earlyLdWake1.valid := earlyValid(1)
    io.earlyLdWake1.pdst  := earlyPdst(1)

    val anyReserved  = reserved(0) | reserved(1)
    val bothReserved = reserved(0) & reserved(1)
    val firstEarly   = reserved(0).?(reservedIdx(0), reservedIdx(1))
    val firstEarlyIsOdd = firstEarly.asBits.bit(0)
    val otherBankV   = firstEarlyIsOdd.?(evLdV, odLdV)
    val otherBankIdx = firstEarlyIsOdd.?(evLdIdx, odLdIdx)
    // Slot 1 never outranks slot 0, and the two slots always target distinct indices: distinct
    // reservations, opposite parity banks, or the even and odd bank heads.
    val wbLd0Valid   = anyReserved | evLdV | odLdV
    val wbLd0Idx     = anyReserved.?(firstEarly, evLdV.?(evLdIdx, odLdIdx))
    val wbLd1Valid   = bothReserved | (anyReserved & otherBankV) | (!anyReserved & evLdV & odLdV)
    val wbLd1Idx     = bothReserved.?(reservedIdx(1), anyReserved.?(otherBankIdx, odLdIdx))

    // Rotation-free store writeback arbitration (stores drain/commit in order via sqCommit).
    val wbStPending = Seq.tabulate(sqN)(s => sqSpecLive(s) & sqAddrReady(s) & (sqDataReady(s) | sqTrap(s)) & !sqWbSent(s))
    val (evStV, evStIdx) = pickFirst[Referable[UInt]](
      (0 until sqN by 2).map(s => (wbStPending(s), s.U(sqIdxB): Referable[UInt]))
    )((s, a, b) => s.?(a, b))
    val (odStV, odStIdx) = pickFirst[Referable[UInt]](
      (1 until sqN by 2).map(s => (wbStPending(s), s.U(sqIdxB): Referable[UInt]))
    )((s, a, b) => s.?(a, b))
    val wbSt0Valid = evStV | odStV
    val wbSt0Idx   = evStV.?(evStIdx, odStIdx)
    val wbSt1Valid = evStV & odStV
    val wbSt1Idx   = odStIdx

    val wbLd0Rob    = readUIntSeq(lqRobPtr, wbLd0Idx, lqIdxB, rpb)
    val wbSt0Rob    = readUIntSeq(sqRobPtr, wbSt0Idx, sqIdxB, rpb)
    val wbDoLoad    = loadExecGate & wbLd0Valid
    val wbDoStore   = loadExecGate & !wbLd0Valid & wbSt0Valid
    val wb0Rob      = wbLd0Valid.?(wbLd0Rob, wbSt0Rob)
    val wb1StCandValid = wbLd0Valid.?(wbSt0Valid, wbSt1Valid)
    val wb1StCandIdx   = wbLd0Valid.?(wbSt0Idx, wbSt1Idx)
    val wb1LdRob       = readUIntSeq(lqRobPtr, wbLd1Idx, lqIdxB, rpb)
    val wb1StRob       = readUIntSeq(sqRobPtr, wb1StCandIdx, sqIdxB, rpb)
    val wb1Rob         = wbLd1Valid.?(wb1LdRob, wb1StRob)
    val wb1Distinct    = (wbDoLoad | wbDoStore) & (wb1Rob =/= wb0Rob)
    val wb1DoLoad      = wbLd1Valid & wb1Distinct
    val wb1DoStore     = !wbLd1Valid & wb1StCandValid & wb1Distinct

    def driveWb(
      out: Ref[LsqWbOut],
      doLoad: Referable[Bool],
      doStore: Referable[Bool],
      pickLoad: Referable[Bool],
      ldIdx: Referable[UInt],
      stIdx: Referable[UInt],
      ldRob: Referable[UInt],
      stRob: Referable[UInt]
    )(using Block): Unit =
      val ldTrap = readBoolSeq(lqTrap, ldIdx, lqIdxB)
      val stTrap = readBoolSeq(sqTrap, stIdx, sqIdxB)
      val ldVal  = readUIntSeq(lqValue, ldIdx, lqIdxB, 64)
      val ldAddr = readUIntSeq(lqAddr, ldIdx, lqIdxB, 64)
      val stAddr = readUIntSeq(sqAddr, stIdx, sqIdxB, 64)
      val stData = readUIntSeq(sqData, stIdx, sqIdxB, 64)
      out.valid     := doLoad | doStore
      out.robPtr    := pickLoad.?(ldRob, stRob)
      out.pdst      := pickLoad.?(readUIntSeq(lqPdst, ldIdx, lqIdxB, pb), 0.U(pb))
      out.writesRd  := pickLoad.?(readBoolSeq(lqWritesRd, ldIdx, lqIdxB) & !ldTrap, false.B)
      out.writesFrd := pickLoad.?(readBoolSeq(lqWritesFrd, ldIdx, lqIdxB) & !ldTrap, false.B)
      out.value     := pickLoad.?(ldVal, 0.U(64))
      out.trap      := pickLoad.?(ldTrap, stTrap)
      out.trapCause := pickLoad.?(readUIntSeq(lqTrapCause, ldIdx, lqIdxB, 6), readUIntSeq(sqTrapCause, stIdx, sqIdxB, 6))
      out.trapTval     := pickLoad.?(readUIntSeq(lqTrapTval, ldIdx, lqIdxB, 64), readUIntSeq(sqTrapTval, stIdx, sqIdxB, 64))
      out.trapGaddr    := pickLoad.?(readUIntSeq(lqTrapGaddr, ldIdx, lqIdxB, 64), readUIntSeq(sqTrapGaddr, stIdx, sqIdxB, 64))
      out.trapImplicit := pickLoad.?(readBoolSeq(lqTrapImplicit, ldIdx, lqIdxB), readBoolSeq(sqTrapImplicit, stIdx, sqIdxB))
      out.memValid     := pickLoad.?(!ldTrap, !stTrap)
      out.memWrite  := !pickLoad
      out.memAddr   := pickLoad.?(ldAddr, stAddr)
      out.memMask   := sizeMask8(pickLoad.?(readUIntSeq(lqSize, ldIdx, lqIdxB, 2), readUIntSeq(sqSize, stIdx, sqIdxB, 2)))
      out.memData   := pickLoad.?(ldVal, stData)

    val wbLdTrap = readBoolSeq(lqTrap, wbLd0Idx, lqIdxB)
    val wbStTrap = readBoolSeq(sqTrap, wbSt0Idx, sqIdxB)
    driveWb(io.wb, wbDoLoad, wbDoStore, wbLd0Valid, wbLd0Idx, wbSt0Idx, wbLd0Rob, wbSt0Rob)
    driveWb(io.wb1, wb1DoLoad, wb1DoStore, wbLd1Valid, wbLd1Idx, wb1StCandIdx, wb1LdRob, wb1StRob)

    // -------------------------------------------------------------------------
    // LQ Entry Updates and Pointer Transitions.
    // -------------------------------------------------------------------------
    // Hoist AGU store FIFO rank comparison outside the lqN loop (invariant across entries).
    val aguSqPos          = Seq.tabulate(2)(p => sqPos(aguSqIdx(p)))
    val aguSt1YoungerThan0 = aguSqPos(1) > aguSqPos(0)
    for e <- 0 until lqN do
      val eU = e.U(lqIdxB)

      // Live-bitmap maintenance: valid next cycle iff not flushed and either it survives
      // (live, not retired, not squashed) or it is the target of a dispatch allocation now.
      val lqAllocAnyE  = orTreeBool((0 until 4).map { i =>
        doAlloc & allocIsLd(i) & (allocLqPtrs(i).asBits.bits(lqIdxB - 1, 0).asUInt === eU)
      })
      lqValidReg(e) := !io.trapFlush &
        ((lqValidReg(e) & !lqRetireHit(e) & !lqSquashHit(e)) | lqAllocAnyE)

      // Only accepted requests can return data, including after the ID has been squashed.
      val idE         = e.U(reqIdB)
      val heldE       = (reqValidReg & !reqBitsReg.isWrite & (reqBitsReg.reqId === idE)) |
        (req1ValidReg & (req1BitsReg.reqId === idE))
      val canReturnE  = lqInFlight(e) & !heldE
      val resp0HitE   = canReturnE & memRespLoadFire & (memRespLqIdx === eU)
      val resp1HitE   = canReturnE & memResp1Fire & (memResp1LqIdx === eU)
      val respAnyHitE = resp0HitE | resp1HitE
      val launch0HitE = p0LoadFire & (p0LoadIdx === eU)
      val launch1HitE = p1LoadFire & (p1LoadIdx === eU)
      val launchHitE  = launch0HitE | launch1HitE
      when(respAnyHitE) {
        lqInFlight(e) := false.B
        lqKilled(e)   := false.B
      }.otherwise {
        when(launchHitE) {
          lqInFlight(e) := true.B
          lqKilled(e)   := false.B
        }.otherwise {
          when(lqInFlight(e) & lqSquashHit(e)) {
            lqKilled(e) := true.B
          }
        }
      }

      // Incremental store-dependency tracking for address-ready live loads (next-cycle state).
      val depCurIdx   = lqDepSqIdx(e)
      val depCurAlive = lqDepValid(e) & !(sqDrainDone & (depCurIdx === sqHeadIdx))
      val depOv0      = lqStOvEff(e)(0)
      val depOv1      = lqStOvEff(e)(1)
      val depFull0    = (aguStWmask(0).asBits & lqRmask(e).asBits) === lqRmask(e).asBits
      val depFull1    = (aguStWmask(1).asBits & lqRmask(e).asBits) === lqRmask(e).asBits
      val depUse1     = depOv1 & (!depOv0 | aguSt1YoungerThan0)
      val depIncV     = depOv0 | depOv1
      val depIncIdx   = depUse1.?(aguSqIdx(1), aguSqIdx(0))
      val depIncPos   = depUse1.?(aguSqPos(1), aguSqPos(0))
      val depIncFull  = depUse1.?(depFull1, depFull0)
      val depIncWin   = depIncV & (!depCurAlive | (depIncPos > sqPos(depCurIdx)))
      when(lqLive(e) & lqAddrReady(e)) {
        when(depIncWin) {
          lqDepValid(e) := true.B
          lqDepSqIdx(e) := depIncIdx
          lqDepFull(e)  := depIncFull
        }.otherwise {
          when(lqDepValid(e) & !depCurAlive) {
            lqDepValid(e) := false.B
          }
        }
      }

      // Allocation (4-wide).
      for i <- 0 until 4 do
        val allocHit = doAlloc & allocIsLd(i) & (allocLqPtrs(i).asBits.bits(lqIdxB - 1, 0).asUInt === eU)
        when(allocHit) {
          lqRobPtr(e)    := io.alloc(i).robPtr
          lqPdst(e)      := io.alloc(i).pdst
          lqWritesRd(e)  := io.alloc(i).writesRd
          lqWritesFrd(e) := io.alloc(i).writesFrd
          lqSize(e)      := io.alloc(i).memSize
          lqUnsigned(e)  := io.alloc(i).memUnsigned
          lqAddrReady(e) := false.B
          lqIssued(e)    := false.B
          lqForceP0(e)   := false.B
          lqDone(e)      := false.B
          lqTrap(e)      := false.B
          lqWbSent(e)    := false.B
          lqDepValid(e)  := false.B
        }

      // Dual AGU load resolution.
      for p <- 0 until 2 do
        val duplicate = if p == 1 then aguLdFire(0) & (aguLqIdx(0) === eU) else false.B
        val hit = aguLdFire(p) & (aguLqIdx(p) === eU) & !duplicate & !lqAddrReady(e) &
          !(io.branchSquash & (lqAge(e) > squashAge))
        when(hit) {
          lqAddrReady(e) := true.B
          lqAddr(e)      := io.agu(p).addr
          lqTrapTval(e)  := io.agu(p).vaddr
          lqRmask(e)     := shiftMask8(lqSize(e), io.agu(p).addr.asBits.bits(2, 0).asUInt)
          lqUncached(e)  := io.agu(p).uncached
          lqDepValid(e)  := aguDepValid(p)
          lqDepSqIdx(e)  := aguDepSqIdx(p)
          lqDepFull(e)   := aguDepFull(p)
          when(io.agu(p).misaligned | io.agu(p).accessFault) {
            val effCause = (io.agu(p).faultCause =/= 0.U(6)).?(
              io.agu(p).faultCause,
              DitDahA3Op.CauseLoadAccessFault.U(6)
            )
            lqDone(e)      := true.B
            lqTrap(e)      := true.B
            lqTrapCause(e) := io.agu(p).misaligned.?(
              DitDahA3Op.CauseLoadAddrMisaligned.U(6),
              effCause
            )
            lqTrapGaddr(e)    := io.agu(p).misaligned.?(0.U(64), io.agu(p).trapGaddr)
            lqTrapImplicit(e) := !io.agu(p).misaligned & io.agu(p).trapImplicit
          }
        }

      // Registered STLF completion.
      when(doStlfHit & (stlfPipeLqIdx === eU)) {
        lqDone(e)  := true.B
        lqValue(e) := stlfValue
        lqTrap(e)  := false.B
      }

      // Speculative memory launch.
      when(launchHitE) {
        lqIssued(e) := true.B
      }

      // Memory load responses (Port 0 and Port 1; ignore stale responses from previously killed
      // loads. Same-cycle squashed entries become dead immediately and are reinitialized on alloc,
      // keeping lqSquashHit off the lqValue payload FF cones).
      when(resp0HitE & lqLive(e) & lqIssued(e) & !lqKilled(e)) {
        lqDone(e)      := true.B
        lqValue(e)     := memRespLdVal
        lqTrap(e)      := io.memResp.bits.busError
        lqTrapCause(e)    := DitDahA3Op.CauseLoadAccessFault.U(6)
        lqTrapGaddr(e)    := 0.U(64)
        lqTrapImplicit(e) := false.B
      }.otherwise {
        when(resp1HitE & lqLive(e) & lqIssued(e) & !lqDone(e) & !lqKilled(e)) {
          when(io.memResp1.bits.miss) {
            lqIssued(e)  := false.B
            lqForceP0(e) := true.B
          }.otherwise {
            lqDone(e)  := true.B
            lqValue(e) := memResp1LdVal
            lqTrap(e)  := false.B
          }
        }
      }

      val spec0 = aguSpecComplete(0) & (aguLqIdx(0) === eU)
      val spec1 = aguSpecComplete(1) & (aguLqIdx(1) === eU)
      when(spec0 | spec1) {
        lqDone(e)     := true.B
        lqValue(e)    := spec0.?(aguSpecValue(0), aguSpecValue(1))
        lqTrap(e)     := false.B
        lqIssued(e)   := true.B
        lqInFlight(e) := false.B
      }

      // Writeback mark (Port 0 and Port 1).
      when((wbDoLoad & (wbLd0Idx === eU)) | (wb1DoLoad & (wbLd1Idx === eU))) {
        lqWbSent(e) := true.B
      }

    when(io.trapFlush) {
      lqHead := 0.U(lqPtrB)
      lqTail := 0.U(lqPtrB)
    }.otherwise {
      lqHead := lqHeadNext
      when(io.branchSquash) {
        lqTail := lqSurvTail
      }.otherwise {
        when(doAlloc) {
          lqTail := (lqTail + allocLoadCnt).asBits.bits(lqPtrB - 1, 0).asUInt
        }
      }
    }

    // -------------------------------------------------------------------------
    // SQ Entry Updates and Pointer Transitions (committed stores never squashed).
    // -------------------------------------------------------------------------
    val sqAllocHit = Seq.tabulate(sqN, 4) { (s, i) =>
      doAlloc & allocIsSt(i) & (allocSqPtrs(i).asBits.bits(sqIdxB - 1, 0).asUInt === s.U(sqIdxB))
    }
    val sqUpdateOk = Seq.tabulate(sqN) { s =>
      sqSpecLive(s) & !io.trapFlush & !(io.branchSquash & (sqAgeS(s) > squashAge))
    }
    val sqAddrHit = Seq.tabulate(sqN, 2) { (s, p) =>
      sqUpdateOk(s) & !sqAddrReady(s) & io.agu(p).valid & io.agu(p).isStore & (aguSqIdx(p) === s.U(sqIdxB))
    }
    val sqDataHit = Seq.tabulate(sqN, 2) { (s, p) =>
      sqUpdateOk(s) & !sqDataReady(s) & io.stData(p).valid & (io.stData(p).qIdx === s.U(sqIdxB))
    }
    for s <- 0 until sqN do
      val sU = s.U(sqIdxB)

      // Pure-FF committed/speculative live bitmap maintenance.
      val sqAllocAnyS   = orTreeBool(sqAllocHit(s))
      sqCommValidReg(s) := (sqCommValidReg(s) & !(sqDrainDone & (sU === sqHeadIdx))) | (!io.trapFlush & sqCommitHit(s))
      sqSpecValidReg(s) := !io.trapFlush & ((sqSpecValidReg(s) & !sqCommitHit(s) & !sqSquashHit(s)) | sqAllocAnyS)

      for i <- 0 until 4 do
        when(sqAllocHit(s)(i)) {
          sqRobPtr(s)    := io.alloc(i).robPtr
          sqSize(s)      := io.alloc(i).memSize
          sqAddrReady(s) := false.B
          sqDataReady(s) := false.B
          sqTrap(s)      := false.B
          sqWbSent(s)    := false.B
        }

      for p <- 0 until 2 do
        val duplicate = if p == 1 then sqAddrHit(s)(0) else false.B
        when(sqAddrHit(s)(p) & !duplicate) {
          sqAddrReady(s) := true.B
          sqAddr(s)      := io.agu(p).addr
          sqTrapTval(s)  := io.agu(p).vaddr
          sqWmask(s)     := shiftMask8(sqSize(s), io.agu(p).addr.asBits.bits(2, 0).asUInt)
          sqUncached(s)  := io.agu(p).uncached
          when(io.agu(p).misaligned | io.agu(p).accessFault) {
            val effCause = (io.agu(p).faultCause =/= 0.U(6)).?(
              io.agu(p).faultCause,
              DitDahA3Op.CauseStoreAccessFault.U(6)
            )
            sqTrap(s)      := true.B
            sqTrapCause(s) := io.agu(p).misaligned.?(
              DitDahA3Op.CauseStoreAddrMisaligned.U(6),
              effCause
            )
            sqTrapGaddr(s)    := io.agu(p).misaligned.?(0.U(64), io.agu(p).trapGaddr)
            sqTrapImplicit(s) := !io.agu(p).misaligned & io.agu(p).trapImplicit
          }
        }

      // The base address may still be pending. Align raw rs2 only on forwarding and drain.
      when(sqDataHit(s)(0) | sqDataHit(s)(1)) {
        sqDataReady(s) := true.B
        sqData(s)      := sqDataHit(s)(0).?(io.stData(0).data, io.stData(1).data)
      }

      when((wbDoStore & (wbSt0Idx === sU)) | (wb1DoStore & (wb1StCandIdx === sU))) {
        sqWbSent(s) := true.B
      }

    when(sqDrainDone) {
      sqHead := (sqHead + 1.U(sqPtrB)).asBits.bits(sqPtrB - 1, 0).asUInt
    }
    when(io.trapFlush) {
      // Preserve committed stores [sqHead, sqCommit); flush speculative stores only.
      sqTail := sqCommit
    }.otherwise {
      sqCommit := sqCommitNext
      when(io.branchSquash) {
        sqTail := sqSurvTail
      }.otherwise {
        when(doAlloc) {
          sqTail := (sqTail + allocStoreCnt).asBits.bits(sqPtrB - 1, 0).asUInt
        }
      }
    }

    // -------------------------------------------------------------------------
    // Embedded Formal SVA Layers (Assume / Safety / Cover).
    // -------------------------------------------------------------------------
    DitDahA3Formal.assume(parameter) {
      DitDahA3Formal.assumeActive(!io.allocFire | (canAlloc & !io.trapFlush & !io.branchSquash), "assume_alloc_legal")
      for i <- 0 until 4 do
        DitDahA3Formal.assumeActive(!(io.alloc(i).valid & io.alloc(i).isLoad & io.alloc(i).isStore), s"assume_alloc_mutex_$i")
    }

    DitDahA3Formal.safety(parameter) {
      val sqCommitted     = (sqCommit - sqHead).asBits.bits(sqPtrB - 1, 0).asUInt
      val fPastValid      = RegInit(false.B)
      val prevSqCommit    = RegInit(0.U(sqPtrB))
      val prevSqHead      = RegInit(0.U(sqPtrB))
      val prevSqCommitted = RegInit(0.U(sqPtrB))
      val prevTrapFlush   = RegInit(false.B)
      val prevReqStall    = RegInit(false.B)
      val prevReqIsWr     = RegInit(false.B)
      val prevReqUnc      = RegInit(false.B)
      val prevReqAddr     = RegInit(0.U(paB))
      val prevReqSize     = RegInit(0.U(2))
      val prevReqWmask    = RegInit(0.U(8))
      val prevReqWdata    = RegInit(0.U(64))
      val prevReqId       = RegInit(0.U(reqIdB))
      val prevReq1Stall   = RegInit(false.B)
      val prevReq1Addr    = RegInit(0.U(paB))
      val prevReq1Id      = RegInit(0.U(reqIdB))

      fPastValid      := true.B
      prevSqCommit    := sqCommit
      prevSqHead      := sqHead
      prevSqCommitted := sqCommitted
      prevTrapFlush   := io.trapFlush
      prevReqStall    := io.memReq.valid & !io.memReq.ready
      prevReqIsWr     := io.memReq.bits.isWrite
      prevReqUnc      := io.memReq.bits.uncached
      prevReqAddr     := io.memReq.bits.addr
      prevReqSize     := io.memReq.bits.size
      prevReqWmask    := io.memReq.bits.wmask
      prevReqWdata    := io.memReq.bits.wdata
      prevReqId       := io.memReq.bits.reqId
      prevReq1Stall   := io.memReq1.valid & !io.memReq1.ready
      prevReq1Addr    := io.memReq1.bits.addr
      prevReq1Id      := io.memReq1.bits.reqId

      // 1. Circular queue occupancy and pointer ordering invariants.
      DitDahA3Formal.assertActive(lqUsed <= lqN.U(lqPtrB), "lq_used_bounded")
      DitDahA3Formal.assertActive(sqUsed <= sqN.U(sqPtrB), "sq_used_bounded")
      DitDahA3Formal.assertActive(sqCommitted <= sqUsed, "sq_commit_le_used")

      // 2. Committed stores never squashed; sqCommit monotonic; sqHead never passes sqCommit.
      val sqCommitDelta = (sqCommit - prevSqCommit).asBits.bits(sqPtrB - 1, 0).asUInt
      val sqHeadDelta   = (sqHead - prevSqHead).asBits.bits(sqPtrB - 1, 0).asUInt
      DitDahA3Formal.assertActive(!fPastValid | (sqCommitDelta <= 4.U(sqPtrB)), "sq_commit_monotonic")
      DitDahA3Formal.assertActive(!(fPastValid & prevTrapFlush) | (sqCommit === prevSqCommit), "sq_flush_keeps_committed")
      DitDahA3Formal.assertActive(!fPastValid | (sqHeadDelta <= 1.U(sqPtrB)), "sq_head_step_le1")
      DitDahA3Formal.assertActive(
        !(fPastValid & (prevSqCommitted === 0.U(sqPtrB))) | (sqHead === prevSqHead),
        "sq_head_never_passes_commit"
      )

      // 3. No speculative store ever issued on memReq.
      DitDahA3Formal.assertActive(sqDrainState <= 2.U(2), "sq_drain_state_valid")
      DitDahA3Formal.assertActive((sqDrainState === 0.U(2)) | (sqHead =/= sqCommit), "sq_drain_implies_committed")
      DitDahA3Formal.assertActive((reqValidReg & reqBitsReg.isWrite) === (sqDrainState === 1.U(2)), "mem_req_wr_matches_drain")
      DitDahA3Formal.assertActive(!(io.memReq.valid & io.memReq.bits.isWrite) | (sqHead =/= sqCommit), "no_spec_store_mem_req")

      DitDahA3Formal.assertActive(!doStoreDirect | (sqHeadAddrRdy & sqHeadDataRdy & !sqHeadTrap), "sq_drain_ready")

      // Each half survives the other half's arrival until the slot is reused.
      for s <- 0 until sqN do
        val allocated = orTreeBool(sqAllocHit(s))
        val expectAddr = RegInit(false.B)
        val expectData = RegInit(false.B)
        val expectRaw  = Reg(UInt(64))
        expectAddr := !allocated & (sqAddrReady(s) | orTreeBool(sqAddrHit(s)))
        expectData := !allocated & (sqDataReady(s) | orTreeBool(sqDataHit(s)))
        expectRaw  := sqDataHit(s)(0).?(io.stData(0).data, sqDataHit(s)(1).?(io.stData(1).data, sqData(s)))
        DitDahA3Formal.assertActive(sqAddrReady(s) === expectAddr, s"sq_address_independent_$s")
        DitDahA3Formal.assertActive(sqDataReady(s) === expectData, s"sq_data_independent_$s")
        DitDahA3Formal.assertActive(!expectData | (sqData(s) === expectRaw), s"sq_data_raw_$s")
        val killed = io.trapFlush | (io.branchSquash & (sqAgeS(s) > squashAge))
        DitDahA3Formal.assertActive(!orTreeBool(sqDataHit(s)) | (sqSpecLive(s) & !killed & !sqDataReady(s)),
          s"sq_data_live_once_$s")
        val wbHit = (wbDoStore & (wbSt0Idx === s.U(sqIdxB))) | (wb1DoStore & (wb1StCandIdx === s.U(sqIdxB)))
        DitDahA3Formal.assertActive(!wbHit | (sqAddrReady(s) & (sqDataReady(s) | sqTrap(s)) & !sqWbSent(s)),
          s"sq_wb_ready_$s")

      // 4. memReq valid and payload stability while !memReq.ready.
      DitDahA3Formal.assertActive(!(fPastValid & prevReqStall) | io.memReq.valid, "mem_req_valid_stable")
      val payloadMatch =
        (io.memReq.bits.isWrite === prevReqIsWr) &
        (io.memReq.bits.uncached === prevReqUnc) &
        (io.memReq.bits.addr === prevReqAddr) &
        (io.memReq.bits.size === prevReqSize) &
        (io.memReq.bits.wmask === prevReqWmask) &
        (io.memReq.bits.wdata === prevReqWdata) &
        (io.memReq.bits.reqId === prevReqId)
      DitDahA3Formal.assertActive(!(fPastValid & prevReqStall) | payloadMatch, "mem_req_payload_stable")
      DitDahA3Formal.assertActive(!(fPastValid & prevReq1Stall) | io.memReq1.valid, "mem_req1_valid_stable")
      DitDahA3Formal.assertActive(
        !(fPastValid & prevReq1Stall) |
          ((io.memReq1.bits.addr === prevReq1Addr) & (io.memReq1.bits.reqId === prevReq1Id)),
        "mem_req1_payload_stable"
      )
      DitDahA3Formal.assertActive(
        !p1LoadFire | (readBoolSeq(lqLive, p1LoadIdx, lqIdxB) & !p1LoadUncached),
        "mem_req1_never_store"
      )
      DitDahA3Formal.assertActive(!(p0LoadFire & p1LoadFire) | (p0LoadIdx =/= p1LoadIdx), "p0_p1_distinct_load")
      DitDahA3Formal.assertActive(!(io.memReq.valid & !io.memReq.bits.isWrite & io.memReq1.valid) |
        (io.memReq.bits.reqId =/= io.memReq1.bits.reqId), "held_and_new_loads_distinct")
      val canForward = Seq.tabulate(sqN)(s => sqAddrValid(s) & sqDataReady(s) & !sqTrap(s))
      for p <- 0 until 2 do
        val id = zeroExt(aguLqIdx(p), lqIdxB, reqIdB)
        val issue0 = io.memReq.valid & !io.memReq.bits.isWrite & (io.memReq.bits.reqId === id)
        val issue1 = io.memReq1.valid & (io.memReq1.bits.reqId === id)
        DitDahA3Formal.assertActive(!aguSpecComplete(p) | !(issue0 | issue1),
          s"agu_spec_no_double_issue_$p")
        DitDahA3Formal.assertActive(!aguStoreMatch(p) | !(aguDirectCand(p) | aguSpecComplete(p)),
          s"agu_store_match_blocks_memory_$p")
        DitDahA3Formal.assertActive(!stAguBlocksLoad(p) | !(aguDirectCand(p) | aguSpecComplete(p)),
          s"agu_store_overlap_blocks_$p")
      for e <- 0 until lqN do
        val held = (reqValidReg & !reqBitsReg.isWrite & (reqBitsReg.reqId === e.U(reqIdB))) |
          (req1ValidReg & (req1BitsReg.reqId === e.U(reqIdB)))
        DitDahA3Formal.assertActive(!held | lqInFlight(e), s"held_load_in_flight_$e")
        // The pure-FF live bitmap must be bit-identical to the pointer-derived live mask.
        val lqLiveRef = {
          val distRef = (e.U(lqIdxB) - lqHeadIdx).asBits.bits(lqIdxB - 1, 0).asUInt
          (0.B(1) ## distRef.asBits).asUInt < lqUsed
        }
        DitDahA3Formal.assertActive(lqValidReg(e) === lqLiveRef, s"lq_valid_reg_matches_live_$e")
        DitDahA3Formal.assertActive(!(lqLive(e) & !lqDone(e)) | !lqWbSent(e), s"lq_wb_requires_done_$e")
        DitDahA3Formal.assertActive(
          !lqStBlocked(e) | !(lqStlfHit(e) | lqMemCand(e) |
            (doStlfLaunch & (selStlfIdx === e.U(lqIdxB))) |
            (doStlfHit & (stlfPipeLqIdx === e.U(lqIdxB))) |
            (queuedP0 & (selMemLdIdx === e.U(lqIdxB))) |
            (queuedP1 & (p1CandIdx === e.U(lqIdxB)))),
          s"lq_store_overlap_blocks_$e"
        )
        DitDahA3Formal.assertActive(
          !lqStoreMatch(e) | !(lqMemCand(e) | lqMem1Cand(e) |
            (queuedP0 & (selMemLdIdx === e.U(lqIdxB))) |
            (queuedP1 & (p1CandIdx === e.U(lqIdxB)))),
          s"lq_store_match_blocks_memory_$e"
        )
        DitDahA3Formal.assertActive(!lqStlfHit(e) | (lqStoreMatch(e) & readBoolSeq(canForward, lqStlfSqIdx(e), sqIdxB)),
          s"lq_forward_ready_$e")
        val prevSpec = RegInit(false.B)
        prevSpec := (aguSpecComplete(0) & (aguLqIdx(0) === e.U(lqIdxB))) |
          (aguSpecComplete(1) & (aguLqIdx(1) === e.U(lqIdxB)))
        DitDahA3Formal.assertActive(!prevSpec | (lqDone(e) & lqIssued(e) & !lqTrap(e) & !lqInFlight(e)),
          s"agu_spec_completed_$e")
      DitDahA3Formal.assertActive(
        !doStlfLaunch | (readBoolSeq(lqStoreMatch, selStlfIdx, lqIdxB) & readBoolSeq(canForward, selStlfSqIdx, sqIdxB)),
        "do_stlf_launch_forward_ready"
      )
      DitDahA3Formal.assertActive(
        !doStlfHit | (readBoolSeq(lqStoreMatch, stlfPipeLqIdx, lqIdxB) & readBoolSeq(canForward, stlfPipeSqIdx, sqIdxB)),
        "do_stlf_forward_ready"
      )

      // The pure-FF committed/speculative store live bitmaps must be bit-identical to the
      // pointer-derived range masks.
      for s <- 0 until sqN do
        val sqCommDistRef = (s.U(sqIdxB) - sqHeadIdx).asBits.bits(sqIdxB - 1, 0).asUInt
        val sqCommRef     = (0.B(1) ## sqCommDistRef.asBits).asUInt < sqCommitted
        val sqSpecDistRef = (s.U(sqIdxB) - sqCommitIdx).asBits.bits(sqIdxB - 1, 0).asUInt
        val sqSpecRef     = (0.B(1) ## sqSpecDistRef.asBits).asUInt < sqSpecCount
        DitDahA3Formal.assertActive(sqCommValidReg(s) === sqCommRef, s"sq_comm_valid_reg_matches_$s")
        DitDahA3Formal.assertActive(sqSpecValidReg(s) === sqSpecRef, s"sq_spec_valid_reg_matches_$s")

      // 5. Valid wb/wb1 target live entries with distinct ROB pointers; memViolation implies matching live younger LQ.
      val wbTargetsLive = wbLd0Valid.?(readBoolSeq(lqLive, wbLd0Idx, lqIdxB), readBoolSeq(sqSpecLive, wbSt0Idx, sqIdxB))
      val wb1TargetsLive = wbLd1Valid.?(readBoolSeq(lqLive, wbLd1Idx, lqIdxB), readBoolSeq(sqSpecLive, wb1StCandIdx, sqIdxB))
      DitDahA3Formal.assertActive(!io.wb.valid | (!io.trapFlush & !io.branchSquash & wbTargetsLive), "wb_targets_live")
      DitDahA3Formal.assertActive(!io.wb1.valid | (!io.trapFlush & !io.branchSquash & wb1TargetsLive), "wb1_targets_live")
      DitDahA3Formal.assertActive(
        !(io.wb.valid & io.wb1.valid) | (io.wb.robPtr =/= io.wb1.robPtr),
        "wb0_wb1_distinct_rob"
      )

      DitDahA3Formal.assertActive(!wbDoStore | !wbLd0Valid, "wb_load_priority")
      DitDahA3Formal.assertActive(!wb1DoStore | !wbLd1Valid, "wb1_load_priority")
      DitDahA3Formal.assertActive(
        !(reserved(0) & reserved(1)) |
          ((reservedIdx(0) =/= reservedIdx(1)) &
            (readUIntSeq(lqRobPtr, reservedIdx(0), lqIdxB, rpb) =/= readUIntSeq(lqRobPtr, reservedIdx(1), lqIdxB, rpb))),
        "early_load_reservations_distinct"
      )
      for p <- 0 until 2 do
        val prevWake = RegInit(false.B)
        val prevIdx  = RegInit(0.U(lqIdxB))
        val prevPdst = RegInit(0.U(intPb))
        prevWake := earlyValid(p)
        prevIdx  := aguLqIdx(p)
        prevPdst := earlyPdst(p)
        val live = readBoolSeq(lqLive, prevIdx, lqIdxB)
        val hit0 = wbDoLoad & (wbLd0Idx === prevIdx) & io.wb.writesRd &
          (io.wb.pdst.asBits.bits(intPb - 1, 0).asUInt === prevPdst)
        val hit1 = wb1DoLoad & (wbLd1Idx === prevIdx) & io.wb1.writesRd &
          (io.wb1.pdst.asBits.bits(intPb - 1, 0).asUInt === prevPdst)
        DitDahA3Formal.assertActive(!(prevWake & live & loadExecGate) | (hit0 | hit1), s"early_load_writeback_$p")
        DitDahA3Formal.assertActive(!(reserved(p) & loadExecGate) |
          ((wbDoLoad & (wbLd0Idx === reservedIdx(p))) | (wb1DoLoad & (wbLd1Idx === reservedIdx(p)))),
          s"early_load_reservation_$p")

      val existsYoungerViol = (0 until lqN).map[Referable[Bool]] { e =>
        lqLive(e) & lqViol(e) & (lqRobPtr(e) === io.violRobPtr)
      }.reduce(_ | _)
      DitDahA3Formal.assertActive(!io.memViolation | existsYoungerViol, "mem_viol_younger_lq_exists")
    }

    DitDahA3Formal.cover(parameter) {
      val sqCommitted = (sqCommit - sqHead).asBits.bits(sqPtrB - 1, 0).asUInt
      DitDahA3Formal.coverActive(io.memReq.valid & !io.memReq.bits.isWrite & io.memReq.ready, "cover_load_issue")
      DitDahA3Formal.coverActive(io.memReq1.valid & io.memReq1.ready, "cover_load1_issue")
      DitDahA3Formal.coverActive(p0LoadFire & p1LoadFire, "cover_dual_load_launch")
      DitDahA3Formal.coverActive(earlyValid(0) & earlyValid(1), "cover_dual_early_load_wake")
      DitDahA3Formal.coverActive(aguSpecComplete(0) | aguSpecComplete(1), "cover_agu_spec_hit")
      DitDahA3Formal.coverActive(queuedP0 & queuedP1, "cover_dual_queued_launch")
      DitDahA3Formal.coverActive((aguStAddrNew(0) | aguStAddrNew(1)) & (p0LoadFire | p1LoadFire),
        "cover_load_with_store_agu")
      DitDahA3Formal.coverActive(queuedP0 & io.memReq.ready, "cover_queued_p0_launch")
      DitDahA3Formal.coverActive(queuedP1 & io.memReq1.ready, "cover_queued_p1_launch")
      DitDahA3Formal.coverActive(queuedP0 & !io.memReq.ready, "cover_queued_p0_stall")
      if parameter.l1DBytes == 0 then
        DitDahA3Formal.coverActive(directP0Valid & io.memReq.ready, "cover_direct_agu_p0")
      DitDahA3Formal.coverActive(doStlfHit, "cover_stlf_hit")
      val addrArrives = sqAddrHit.map(hits => orTreeBool(hits))
      val dataArrives = sqDataHit.map(hits => orTreeBool(hits))
      DitDahA3Formal.coverActive(orTreeBool(sqData.indices.map(s => sqAddrReady(s) & !sqTrap(s) & dataArrives(s))),
        "cover_store_address_first")
      DitDahA3Formal.coverActive(orTreeBool(sqData.indices.map(s => sqDataReady(s) & addrArrives(s))),
        "cover_store_data_first")
      DitDahA3Formal.coverActive(orTreeBool(sqData.indices.map(s => addrArrives(s) & dataArrives(s))),
        "cover_store_same_cycle")
      DitDahA3Formal.coverActive(orTreeBool(sqDataHit.map(_(0))) & orTreeBool(sqDataHit.map(_(1))) &
        (io.stData(0).qIdx =/= io.stData(1).qIdx), "cover_dual_store_data")
      val waitedForData = Seq.tabulate(lqN) { e =>
        val waited = RegInit(false.B)
        val store  = Reg(UInt(sqIdxB))
        store  := lqStlfSqIdx(e)
        waited := lqLive(e) & !lqSquashHit(e) & lqAddrReady(e) & !lqDone(e) & !lqIssued(e) &
          lqStoreMatch(e) & readBoolSeq(dataArrives, lqStlfSqIdx(e), sqIdxB)
        waited & (selStlfIdx === e.U(lqIdxB)) & (selStlfSqIdx === store)
      }
      DitDahA3Formal.coverActive(doStlfLaunch & orTreeBool(waitedForData), "cover_stlf_after_store_data")
      DitDahA3Formal.coverActive(sqDrainDone, "cover_store_commit_drain")
      DitDahA3Formal.coverActive(io.memViolation, "cover_mem_violation")
      DitDahA3Formal.coverActive(
        io.branchSquash & !io.trapFlush & (sqCommitted > 0.U(sqPtrB)) & (sqSurvTail =/= sqTail),
        "cover_squash_preserves_committed"
      )
      DitDahA3Formal.coverActive(
        io.trapFlush & (sqCommitted > 0.U(sqPtrB)) & (sqSpecCount > 0.U(sqPtrB)),
        "cover_flush_preserves_committed"
      )
      DitDahA3Formal.coverActive(wbDoLoad & !wbLdTrap, "cover_wb_load")
      DitDahA3Formal.coverActive(wbDoStore & !wbStTrap, "cover_wb_store")
      DitDahA3Formal.coverActive(io.wb.valid & io.wb1.valid, "cover_dual_load_wb")
    }
