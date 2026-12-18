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
  val wdata       = Aligned(UInt(64))
  val hasData     = Aligned(Bool())
  val misaligned  = Aligned(Bool())
  val accessFault = Aligned(Bool())
  val faultCause  = Aligned(UInt(6))
  val trapGaddr   = Aligned(UInt(64))
  val uncached    = Aligned(Bool())

class LsqWbOut(robPtrBits: Int, physBits: Int) extends Bundle:
  val valid     = Aligned(Bool())
  val robPtr    = Aligned(UInt(robPtrBits))
  val pdst      = Aligned(UInt(physBits))
  val writesRd  = Aligned(Bool())
  val writesFrd = Aligned(Bool())
  val value     = Aligned(UInt(64))
  val trap      = Aligned(Bool())
  val trapCause = Aligned(UInt(6))
  val trapTval  = Aligned(UInt(64))
  val trapGaddr = Aligned(UInt(64))
  val memValid  = Aligned(Bool())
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

  val agu = Flipped(Vec(2, new LsqAguInput(idxBits)))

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

  val wb = Aligned(new LsqWbOut(parameter.robPtrBits, pdstB))

  val memReq  = Aligned(new Decoupled(new LsqMemReq(parameter.physicalAddressBits, idxBits)))
  val memResp = Flipped(new Decoupled(new LsqMemResp(idxBits)))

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
    val base = sizeMask8(sz)
    val out  = Wire(UInt(8))
    out := base
    for sh <- 1 until 8 do
      val shifted = (base.asBits.bits(7 - sh, 0) ## 0.B(sh)).asUInt
      when(byteOff === sh.U(3)) { out := shifted }
    out

  private def shiftDwordData(raw64: Referable[UInt], byteOff: Referable[UInt])(using
    Arena, Context, Block, InstanceContext
  ): Referable[UInt] =
    val out = Wire(UInt(64))
    out := raw64
    for sh <- 1 until 8 do
      val shifted = (raw64.asBits.bits(63 - sh * 8, 0) ## 0.B(sh * 8)).asUInt
      when(byteOff === sh.U(3)) { out := shifted }
    out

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
    val lqTrapTval  = Seq.fill(lqN)(RegInit(0.U(64)))
    val lqTrapGaddr = Seq.fill(lqN)(RegInit(0.U(64)))
    val lqWbSent    = Seq.fill(lqN)(RegInit(false.B))
    // In-flight tracking persists across squash/flush until the memory response drains.
    val lqInFlight  = Seq.fill(lqN)(RegInit(false.B))
    val lqKilled    = Seq.fill(lqN)(RegInit(false.B))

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
    val sqTrapTval  = Seq.fill(sqN)(RegInit(0.U(64)))
    val sqTrapGaddr = Seq.fill(sqN)(RegInit(0.U(64)))
    val sqWbSent    = Seq.fill(sqN)(RegInit(false.B))

    // Registered memory request buffer guarantees Decoupled stability across squashes.
    val reqValidReg = RegInit(false.B)
    val reqBitsReg  = Reg(new LsqMemReq(paB, reqIdB))
    // Committed store drain FSM: 0=Idle, 1=InReqBuf, 2=WaitResp.
    val sqDrainState = RegInit(0.U(2))

    def readBoolSeq(arr: Seq[Referable[Bool]], idx: Referable[UInt], idxW: Int)(using Block): Referable[Bool] =
      val w = Wire(Bool())
      w := false.B
      for e <- arr.indices do
        when(idx === e.U(idxW)) { w := arr(e) }
      w

    def readUIntSeq(arr: Seq[Referable[UInt]], idx: Referable[UInt], idxW: Int, dataW: Int)(using Block): Referable[UInt] =
      val w = Wire(UInt(dataW))
      w := 0.U(dataW)
      for e <- arr.indices do
        when(idx === e.U(idxW)) { w := arr(e) }
      w

    def robAge(ptr: Referable[UInt])(using Block): Referable[UInt] =
      (ptr - io.robHead).asBits.bits(rpb - 1, 0).asUInt

    // Queue occupancy and live masks.
    val lqUsed    = (lqTail - lqHead).asBits.bits(lqPtrB - 1, 0).asUInt
    val lqFree    = (lqN.U(lqPtrB) - lqUsed).asBits.bits(lqPtrB - 1, 0).asUInt
    val lqHeadIdx = lqHead.asBits.bits(lqIdxB - 1, 0).asUInt

    val sqUsed      = (sqTail - sqHead).asBits.bits(sqPtrB - 1, 0).asUInt
    val sqCommitted = (sqCommit - sqHead).asBits.bits(sqPtrB - 1, 0).asUInt
    val sqSpecCount = (sqTail - sqCommit).asBits.bits(sqPtrB - 1, 0).asUInt
    val sqFree      = (sqN.U(sqPtrB) - sqUsed).asBits.bits(sqPtrB - 1, 0).asUInt
    val sqHeadIdx   = sqHead.asBits.bits(sqIdxB - 1, 0).asUInt
    val sqCommitIdx = sqCommit.asBits.bits(sqIdxB - 1, 0).asUInt

    val lqLive = Seq.tabulate(lqN) { e =>
      val dist = (e.U(lqIdxB) - lqHeadIdx).asBits.bits(lqIdxB - 1, 0).asUInt
      (0.B(1) ## dist.asBits).asUInt < lqUsed
    }
    val sqSpecLive = Seq.tabulate(sqN) { s =>
      val dist = (s.U(sqIdxB) - sqCommitIdx).asBits.bits(sqIdxB - 1, 0).asUInt
      (0.B(1) ## dist.asBits).asUInt < sqSpecCount
    }

    val lqAddrOff = lqAddr.map(_.asBits.bits(2, 0).asUInt)
    val lqAddrPa  = lqAddr.map(_.asBits.bits(paB - 1, 0).asUInt)
    val sqAddrOff = sqAddr.map(_.asBits.bits(2, 0).asUInt)
    val sqAddrPa  = sqAddr.map(_.asBits.bits(paB - 1, 0).asUInt)
    val sqAddrDw  = sqAddr.map(_.asBits.bits(63, 3).asUInt)

    val lqEmpty          = lqHead === lqTail
    val sqEmpty          = sqHead === sqTail
    val sqCommittedEmpty = (sqHead === sqCommit) & (sqDrainState === 0.U(2))
    val anyLqInFlight    = lqInFlight.map[Referable[Bool]](x => x).reduce(_ | _)

    io.lqEmpty            := lqEmpty
    io.sqEmpty            := sqEmpty
    io.sqCommittedEmpty   := sqCommittedEmpty
    io.memIdle            := sqCommittedEmpty & !reqValidReg & !anyLqInFlight
    io.headUncachedActive := !lqEmpty & readBoolSeq(lqUncached, lqHeadIdx, lqIdxB) &
      (readBoolSeq(lqIssued, lqHeadIdx, lqIdxB) | readBoolSeq(lqDone, lqHeadIdx, lqIdxB))
    io.busy               := !lqEmpty | !sqEmpty | reqValidReg | (sqDrainState =/= 0.U(2)) | anyLqInFlight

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
    var curLqHead: Referable[UInt] = lqHead
    var curSqCommit: Referable[UInt] = sqCommit
    for i <- 0 until 4 do
      val lIdx   = curLqHead.asBits.bits(lqIdxB - 1, 0).asUInt
      val lMatch = (curLqHead =/= lqTail) & (readUIntSeq(lqRobPtr, lIdx, lqIdxB, rpb) === io.retireRobPtr(i))
      val lRet   = !io.trapFlush & !io.retireTrap & io.retireValid(i) & lMatch
      curLqHead  = lRet.?((curLqHead + 1.U(lqPtrB)).asBits.bits(lqPtrB - 1, 0).asUInt, curLqHead)

      val sIdx   = curSqCommit.asBits.bits(sqIdxB - 1, 0).asUInt
      val sMatch = (curSqCommit =/= sqTail) & (readUIntSeq(sqRobPtr, sIdx, sqIdxB, rpb) === io.retireRobPtr(i))
      val sCom   = !io.trapFlush & !io.retireTrap & io.retireValid(i) & sMatch
      curSqCommit = sCom.?((curSqCommit + 1.U(sqPtrB)).asBits.bits(sqPtrB - 1, 0).asUInt, curSqCommit)

    val lqHeadNext   = curLqHead
    val sqCommitNext = curSqCommit

    val squashAge = robAge(io.squashRobPtr)

    val lqRem      = (lqTail - lqHeadNext).asBits.bits(lqPtrB - 1, 0).asUInt
    val lqSurvTail = Wire(UInt(lqPtrB))
    lqSurvTail := lqHeadNext
    var lqAllSurv: Referable[Bool] = true.B
    for k <- 0 until lqN do
      val pK    = (lqHeadNext + k.U(lqPtrB)).asBits.bits(lqPtrB - 1, 0).asUInt
      val idxK  = pK.asBits.bits(lqIdxB - 1, 0).asUInt
      val inRem = k.U(lqPtrB) < lqRem
      val keepK = inRem & (robAge(readUIntSeq(lqRobPtr, idxK, lqIdxB, rpb)) <= squashAge)
      lqAllSurv = lqAllSurv & keepK
      when(lqAllSurv) {
        lqSurvTail := (pK + 1.U(lqPtrB)).asBits.bits(lqPtrB - 1, 0).asUInt
      }

    val sqSpecRem  = (sqTail - sqCommitNext).asBits.bits(sqPtrB - 1, 0).asUInt
    val sqSurvTail = Wire(UInt(sqPtrB))
    sqSurvTail := sqCommitNext
    var sqAllSurv: Referable[Bool] = true.B
    for k <- 0 until sqN do
      val pK    = (sqCommitNext + k.U(sqPtrB)).asBits.bits(sqPtrB - 1, 0).asUInt
      val idxK  = pK.asBits.bits(sqIdxB - 1, 0).asUInt
      val inRem = k.U(sqPtrB) < sqSpecRem
      val keepK = inRem & (robAge(readUIntSeq(sqRobPtr, idxK, sqIdxB, rpb)) <= squashAge)
      sqAllSurv = sqAllSurv & keepK
      when(sqAllSurv) {
        sqSurvTail := (pK + 1.U(sqPtrB)).asBits.bits(sqPtrB - 1, 0).asUInt
      }

    val lqKillCnt   = (lqTail - lqSurvTail).asBits.bits(lqPtrB - 1, 0).asUInt
    val lqSurvIdx   = lqSurvTail.asBits.bits(lqIdxB - 1, 0).asUInt
    val lqSquashHit = Seq.tabulate(lqN) { e =>
      val dist = (e.U(lqIdxB) - lqSurvIdx).asBits.bits(lqIdxB - 1, 0).asUInt
      io.trapFlush | (io.branchSquash & ((0.B(1) ## dist.asBits).asUInt < lqKillCnt))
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
    val aguStFire = Seq.tabulate(2) { p =>
      !io.trapFlush & io.agu(p).valid & io.agu(p).isStore &
        readBoolSeq(sqSpecLive, aguSqIdx(p), sqIdxB)
    }
    val aguStAddrNew = Seq.tabulate(2) { p =>
      aguStFire(p) & !readBoolSeq(sqAddrReady, aguSqIdx(p), sqIdxB)
    }
    val aguStViolCheck = Seq.tabulate(2) { p =>
      aguStAddrNew(p) & !io.agu(p).misaligned & !io.agu(p).accessFault
    }
    val anyStAguAddr = aguStAddrNew(0) | aguStAddrNew(1)

    val aguStRobPtr = Seq.tabulate(2)(p => readUIntSeq(sqRobPtr, aguSqIdx(p), sqIdxB, rpb))
    val aguStSize   = Seq.tabulate(2)(p => readUIntSeq(sqSize, aguSqIdx(p), sqIdxB, 2))
    val aguStWmask  = Seq.tabulate(2)(p => shiftMask8(aguStSize(p), io.agu(p).addr.asBits.bits(2, 0).asUInt))

    val lqViol = Seq.tabulate(lqN) { e =>
      val execDone = lqLive(e) & !lqSquashHit(e) & lqAddrReady(e) & (lqIssued(e) | lqDone(e)) & !lqTrap(e)
      val lqAgeE   = robAge(lqRobPtr(e))
      val lqDwE    = lqAddr(e).asBits.bits(63, 3)
      val hits = (0 until 2).map[Referable[Bool]] { p =>
        val older    = robAge(aguStRobPtr(p)) < lqAgeE
        val sameDw   = io.agu(p).addr.asBits.bits(63, 3) === lqDwE
        val overlap  = (aguStWmask(p).asBits & lqRmask(e).asBits) =/= 0.B(8)
        execDone & aguStViolCheck(p) & older & sameDw & overlap
      }
      hits.reduce(_ | _)
    }

    val violValid  = Wire(Bool())
    val violRobPtr = Wire(UInt(rpb))
    violValid  := false.B
    violRobPtr := 0.U(rpb)
    for k <- (lqN - 1) to 0 by -1 do
      val pK   = (lqHead + k.U(lqPtrB)).asBits.bits(lqPtrB - 1, 0).asUInt
      val idxK = pK.asBits.bits(lqIdxB - 1, 0).asUInt
      when(readBoolSeq(lqViol, idxK, lqIdxB)) {
        violValid  := true.B
        violRobPtr := readUIntSeq(lqRobPtr, idxK, lqIdxB, rpb)
      }
    io.memViolation := violValid
    io.violRobPtr   := violRobPtr

    // -------------------------------------------------------------------------
    // Speculative Out-of-Order Load Execution & Store-to-Load Forwarding (STLF).
    // -------------------------------------------------------------------------
    val lqStlfHit   = new Array[Referable[Bool]](lqN)
    val lqStlfSqIdx = new Array[Referable[UInt]](lqN)
    val lqMemCand   = new Array[Referable[Bool]](lqN)

    val barAge = robAge(io.barrierRobPtr)
    for e <- 0 until lqN do
      val lqAgeE  = robAge(lqRobPtr(e))
      val blockedByBarrier = io.fenceWait & (lqAgeE > barAge)
      val orderOk = !blockedByBarrier & (!lqUncached(e) | ((lqRobPtr(e) === io.robHead) & sqCommittedEmpty))
      val cand    = lqLive(e) & lqAddrReady(e) & !lqIssued(e) & !lqDone(e) & !lqTrap(e) & orderOk
      val lqDwE   = lqAddr(e).asBits.bits(63, 3)

      val mValid  = Wire(Bool())
      val mFull   = Wire(Bool())
      val mDataOk = Wire(Bool())
      val mSqIdx  = Wire(UInt(sqIdxB))
      mValid  := false.B
      mFull   := false.B
      mDataOk := false.B
      mSqIdx  := 0.U(sqIdxB)

      // Walk SQ oldest-to-youngest so the youngest older overlapping store wins.
      for k <- 0 until sqN do
        val pK     = (sqHead + k.U(sqPtrB)).asBits.bits(sqPtrB - 1, 0).asUInt
        val idxK   = pK.asBits.bits(sqIdxB - 1, 0).asUInt
        val isLive = k.U(sqPtrB) < sqUsed
        val isComm = k.U(sqPtrB) < sqCommitted
        val sRob   = readUIntSeq(sqRobPtr, idxK, sqIdxB, rpb)
        val sAddrR = readBoolSeq(sqAddrReady, idxK, sqIdxB)
        val sDataR = readBoolSeq(sqDataReady, idxK, sqIdxB)
        val sTrap  = readBoolSeq(sqTrap, idxK, sqIdxB)
        val sAddrDw = readUIntSeq(sqAddrDw, idxK, sqIdxB, 61)
        val sWmask  = readUIntSeq(sqWmask, idxK, sqIdxB, 8)

        val isOlder = isLive & (isComm | (robAge(sRob) < lqAgeE))
        val sameDw  = sAddrDw.asBits === lqDwE
        val ovMask  = sWmask.asBits & lqRmask(e).asBits
        val hitK    = isOlder & sAddrR & sameDw & (ovMask =/= 0.B(8))
        when(hitK) {
          mValid  := true.B
          mFull   := ovMask === lqRmask(e).asBits
          mDataOk := sDataR & !sTrap
          mSqIdx  := idxK
        }

      lqStlfHit(e)   = cand & mValid & mFull & mDataOk
      lqStlfSqIdx(e) = mSqIdx
      lqMemCand(e)   = cand & !mValid & !lqInFlight(e)

    // Pick oldest STLF-ready load and oldest memory-issue-ready load.
    val selStlfValid = Wire(Bool())
    val selStlfIdx   = Wire(UInt(lqIdxB))
    val selStlfSqIdx = Wire(UInt(sqIdxB))
    selStlfValid := false.B
    selStlfIdx   := 0.U(lqIdxB)
    selStlfSqIdx := 0.U(sqIdxB)

    val selMemLdValid = Wire(Bool())
    val selMemLdIdx   = Wire(UInt(lqIdxB))
    selMemLdValid := false.B
    selMemLdIdx   := 0.U(lqIdxB)

    for k <- (lqN - 1) to 0 by -1 do
      val pK   = (lqHead + k.U(lqPtrB)).asBits.bits(lqPtrB - 1, 0).asUInt
      val idxK = pK.asBits.bits(lqIdxB - 1, 0).asUInt
      when(readBoolSeq(lqStlfHit.toSeq, idxK, lqIdxB)) {
        selStlfValid := true.B
        selStlfIdx   := idxK
        selStlfSqIdx := readUIntSeq(lqStlfSqIdx.toSeq, idxK, lqIdxB, sqIdxB)
      }
      when(readBoolSeq(lqMemCand.toSeq, idxK, lqIdxB)) {
        selMemLdValid := true.B
        selMemLdIdx   := idxK
      }

    // Pause new load issue/STLF for one cycle when a store AGU resolves an address.
    val loadExecGate = !io.trapFlush & !io.branchSquash & !anyStAguAddr
    val doStlfHit    = loadExecGate & selStlfValid

    val stlfRawData  = readUIntSeq(sqData, selStlfSqIdx, sqIdxB, 64)
    val stlfStOff    = readUIntSeq(sqAddrOff, selStlfSqIdx, sqIdxB, 3)
    val stlfDword    = shiftDwordData(stlfRawData, stlfStOff)
    val stlfLdOff    = readUIntSeq(lqAddrOff, selStlfIdx, lqIdxB, 3)
    val stlfLdSz     = readUIntSeq(lqSize, selStlfIdx, lqIdxB, 2)
    val stlfLdUns    = readBoolSeq(lqUnsigned, selStlfIdx, lqIdxB)
    val stlfLdFp     = readBoolSeq(lqWritesFrd, selStlfIdx, lqIdxB)
    val stlfValue    = extractLoad(stlfDword, stlfLdOff, stlfLdSz, stlfLdUns, stlfLdFp)

    // -------------------------------------------------------------------------
    // Memory Request Arbitration (Committed Store Drain > Speculative Load Issue).
    // -------------------------------------------------------------------------
    io.memReq.valid := reqValidReg
    io.memReq.bits  :<= reqBitsReg
    io.memResp.ready := true.B

    val memReqFire  = reqValidReg & io.memReq.ready
    val reqBufAvail = !reqValidReg | io.memReq.ready

    val sqHeadAddrRdy = readBoolSeq(sqAddrReady, sqHeadIdx, sqIdxB)
    val sqHeadDataRdy = readBoolSeq(sqDataReady, sqHeadIdx, sqIdxB)
    val sqHeadTrap    = readBoolSeq(sqTrap, sqHeadIdx, sqIdxB)
    val sqHeadAddrPa  = readUIntSeq(sqAddrPa, sqHeadIdx, sqIdxB, paB)
    val sqHeadSize    = readUIntSeq(sqSize, sqHeadIdx, sqIdxB, 2)
    val sqHeadWmask   = readUIntSeq(sqWmask, sqHeadIdx, sqIdxB, 8)
    val sqHeadData    = readUIntSeq(sqData, sqHeadIdx, sqIdxB, 64)
    val sqHeadUnc     = readBoolSeq(sqUncached, sqHeadIdx, sqIdxB)

    val sqCanLaunch = (sqDrainState === 0.U(2)) & (sqHead =/= sqCommit) & sqHeadAddrRdy & sqHeadDataRdy & !sqHeadTrap
    val doStoreLaunch = reqBufAvail & sqCanLaunch
    val doLoadLaunch  = reqBufAvail & !sqCanLaunch & loadExecGate & selMemLdValid

    val sqHeadIdExt = zeroExt(sqHeadIdx, sqIdxB, reqIdB)
    val sqDrainDone = (sqDrainState === 2.U(2)) & (sqHead =/= sqCommit) &
      io.memResp.valid & io.memResp.bits.isWrite & (io.memResp.bits.reqId === sqHeadIdExt)

    val memRespLoadFire = io.memResp.valid & !io.memResp.bits.isWrite
    val memRespLqIdx    = io.memResp.bits.reqId.asBits.bits(lqIdxB - 1, 0).asUInt
    val memRespLdOff    = readUIntSeq(lqAddrOff, memRespLqIdx, lqIdxB, 3)
    val memRespLdSz     = readUIntSeq(lqSize, memRespLqIdx, lqIdxB, 2)
    val memRespLdUns    = readBoolSeq(lqUnsigned, memRespLqIdx, lqIdxB)
    val memRespLdFp     = readBoolSeq(lqWritesFrd, memRespLqIdx, lqIdxB)
    val memRespLdVal    = extractLoad(io.memResp.bits.rdata, memRespLdOff, memRespLdSz, memRespLdUns, memRespLdFp)

    // Update registered request buffer and store drain FSM.
    when(reqBufAvail) {
      when(doStoreLaunch) {
        reqValidReg         := true.B
        reqBitsReg.isWrite  := true.B
        reqBitsReg.uncached := sqHeadUnc
        reqBitsReg.addr     := sqHeadAddrPa
        reqBitsReg.size     := sqHeadSize
        reqBitsReg.wmask    := sqHeadWmask
        reqBitsReg.wdata    := shiftDwordData(sqHeadData, sqHeadAddrPa.asBits.bits(2, 0).asUInt)
        reqBitsReg.reqId    := sqHeadIdExt
      }.otherwise {
        when(doLoadLaunch) {
          reqValidReg         := true.B
          reqBitsReg.isWrite  := false.B
          reqBitsReg.uncached := readBoolSeq(lqUncached, selMemLdIdx, lqIdxB)
          reqBitsReg.addr     := readUIntSeq(lqAddrPa, selMemLdIdx, lqIdxB, paB)
          reqBitsReg.size     := readUIntSeq(lqSize, selMemLdIdx, lqIdxB, 2)
          reqBitsReg.wmask    := 0.U(8)
          reqBitsReg.wdata    := 0.U(64)
          reqBitsReg.reqId    := zeroExt(selMemLdIdx, lqIdxB, reqIdB)
        }.otherwise {
          reqValidReg := false.B
        }
      }
    }

    when(sqDrainState === 0.U(2)) {
      when(doStoreLaunch) { sqDrainState := 1.U(2) }
    }.otherwise {
      when(sqDrainState === 1.U(2)) {
        when(memReqFire) { sqDrainState := 2.U(2) }
      }.otherwise {
        when(sqDrainDone) { sqDrainState := 0.U(2) }
      }
    }

    // -------------------------------------------------------------------------
    // Writeback Arbiter (oldest pending Load or Store by ROB age).
    // -------------------------------------------------------------------------
    val wbLdValid = Wire(Bool())
    val wbLdIdx   = Wire(UInt(lqIdxB))
    wbLdValid := false.B
    wbLdIdx   := 0.U(lqIdxB)
    for k <- (lqN - 1) to 0 by -1 do
      val pK   = (lqHead + k.U(lqPtrB)).asBits.bits(lqPtrB - 1, 0).asUInt
      val idxK = pK.asBits.bits(lqIdxB - 1, 0).asUInt
      val rdyK = (k.U(lqPtrB) < lqUsed) & readBoolSeq(lqDone, idxK, lqIdxB) & !readBoolSeq(lqWbSent, idxK, lqIdxB)
      when(rdyK) {
        wbLdValid := true.B
        wbLdIdx   := idxK
      }

    val wbStValid = Wire(Bool())
    val wbStIdx   = Wire(UInt(sqIdxB))
    wbStValid := false.B
    wbStIdx   := 0.U(sqIdxB)
    for k <- (sqN - 1) to 0 by -1 do
      val pK    = (sqCommit + k.U(sqPtrB)).asBits.bits(sqPtrB - 1, 0).asUInt
      val idxK  = pK.asBits.bits(sqIdxB - 1, 0).asUInt
      val aRdy  = readBoolSeq(sqAddrReady, idxK, sqIdxB)
      val dRdy  = readBoolSeq(sqDataReady, idxK, sqIdxB)
      val trp   = readBoolSeq(sqTrap, idxK, sqIdxB)
      val sent  = readBoolSeq(sqWbSent, idxK, sqIdxB)
      val rdyK  = (k.U(sqPtrB) < sqSpecCount) & aRdy & (dRdy | trp) & !sent
      when(rdyK) {
        wbStValid := true.B
        wbStIdx   := idxK
      }

    val wbLdRob    = readUIntSeq(lqRobPtr, wbLdIdx, lqIdxB, rpb)
    val wbStRob    = readUIntSeq(sqRobPtr, wbStIdx, sqIdxB, rpb)
    val wbPickLoad = wbLdValid & (!wbStValid | (robAge(wbLdRob) < robAge(wbStRob)))
    val wbGate     = !io.trapFlush & !io.branchSquash
    val wbDoLoad   = wbGate & wbPickLoad
    val wbDoStore  = wbGate & !wbPickLoad & wbStValid

    val wbLdTrap = readBoolSeq(lqTrap, wbLdIdx, lqIdxB)
    val wbStTrap = readBoolSeq(sqTrap, wbStIdx, sqIdxB)
    val wbLdVal  = readUIntSeq(lqValue, wbLdIdx, lqIdxB, 64)
    val wbLdAddr = readUIntSeq(lqAddr, wbLdIdx, lqIdxB, 64)
    val wbStAddr = readUIntSeq(sqAddr, wbStIdx, sqIdxB, 64)
    val wbStData = readUIntSeq(sqData, wbStIdx, sqIdxB, 64)

    io.wb.valid     := wbDoLoad | wbDoStore
    io.wb.robPtr    := wbPickLoad.?(wbLdRob, wbStRob)
    io.wb.pdst      := wbPickLoad.?(readUIntSeq(lqPdst, wbLdIdx, lqIdxB, pb), 0.U(pb))
    io.wb.writesRd  := wbPickLoad.?(readBoolSeq(lqWritesRd, wbLdIdx, lqIdxB) & !wbLdTrap, false.B)
    io.wb.writesFrd := wbPickLoad.?(readBoolSeq(lqWritesFrd, wbLdIdx, lqIdxB) & !wbLdTrap, false.B)
    io.wb.value     := wbPickLoad.?(wbLdVal, 0.U(64))
    io.wb.trap      := wbPickLoad.?(wbLdTrap, wbStTrap)
    io.wb.trapCause := wbPickLoad.?(readUIntSeq(lqTrapCause, wbLdIdx, lqIdxB, 6), readUIntSeq(sqTrapCause, wbStIdx, sqIdxB, 6))
    io.wb.trapTval  := wbPickLoad.?(readUIntSeq(lqTrapTval, wbLdIdx, lqIdxB, 64), readUIntSeq(sqTrapTval, wbStIdx, sqIdxB, 64))
    io.wb.trapGaddr := wbPickLoad.?(readUIntSeq(lqTrapGaddr, wbLdIdx, lqIdxB, 64), readUIntSeq(sqTrapGaddr, wbStIdx, sqIdxB, 64))
    io.wb.memValid  := wbPickLoad.?(!wbLdTrap, !wbStTrap)
    io.wb.memWrite  := !wbPickLoad
    io.wb.memAddr   := wbPickLoad.?(wbLdAddr, wbStAddr)
    io.wb.memMask   := sizeMask8(wbPickLoad.?(readUIntSeq(lqSize, wbLdIdx, lqIdxB, 2), readUIntSeq(sqSize, wbStIdx, sqIdxB, 2)))
    io.wb.memData   := wbPickLoad.?(wbLdVal, wbStData)

    // -------------------------------------------------------------------------
    // LQ Entry Updates and Pointer Transitions.
    // -------------------------------------------------------------------------
    for e <- 0 until lqN do
      val eU = e.U(lqIdxB)

      // In-flight & killed tracking (never reset on squash; cleared only by memResp).
      val respHitE   = memRespLoadFire & (memRespLqIdx === eU)
      val launchHitE = doLoadLaunch & (selMemLdIdx === eU)
      when(respHitE) {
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
          lqAddr(e)      := 0.U(64)
          lqRmask(e)     := 0.U(8)
          lqUncached(e)  := false.B
          lqIssued(e)    := false.B
          lqDone(e)      := false.B
          lqValue(e)     := 0.U(64)
          lqTrap(e)      := false.B
          lqTrapCause(e) := 0.U(6)
          lqTrapTval(e)  := 0.U(64)
          lqTrapGaddr(e) := 0.U(64)
          lqWbSent(e)    := false.B
        }

      // Dual AGU load resolution.
      for p <- 0 until 2 do
        val hit = aguLdFire(p) & (aguLqIdx(p) === eU)
        when(hit) {
          lqAddrReady(e) := true.B
          lqAddr(e)      := io.agu(p).addr
          lqTrapTval(e)  := io.agu(p).vaddr
          lqRmask(e)     := shiftMask8(lqSize(e), io.agu(p).addr.asBits.bits(2, 0).asUInt)
          lqUncached(e)  := io.agu(p).uncached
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
            lqTrapGaddr(e) := io.agu(p).misaligned.?(0.U(64), io.agu(p).trapGaddr)
          }
        }

      // STLF completion.
      when(doStlfHit & (selStlfIdx === eU)) {
        lqDone(e)  := true.B
        lqValue(e) := stlfValue
        lqTrap(e)  := false.B
      }

      // Speculative memory launch.
      when(launchHitE) {
        lqIssued(e) := true.B
      }

      // Memory load response (ignore stale responses from squashed loads).
      when(respHitE & lqLive(e) & lqIssued(e) & !lqKilled(e) & !lqSquashHit(e)) {
        lqDone(e)      := true.B
        lqValue(e)     := memRespLdVal
        lqTrap(e)      := io.memResp.bits.busError
        lqTrapCause(e) := DitDahA3Op.CauseLoadAccessFault.U(6)
        lqTrapGaddr(e) := 0.U(64)
      }

      // Writeback mark.
      when(wbDoLoad & (wbLdIdx === eU)) {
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
    for s <- 0 until sqN do
      val sU = s.U(sqIdxB)

      for i <- 0 until 4 do
        val allocHit = doAlloc & allocIsSt(i) & (allocSqPtrs(i).asBits.bits(sqIdxB - 1, 0).asUInt === sU)
        when(allocHit) {
          sqRobPtr(s)    := io.alloc(i).robPtr
          sqSize(s)      := io.alloc(i).memSize
          sqAddrReady(s) := false.B
          sqDataReady(s) := false.B
          sqAddr(s)      := 0.U(64)
          sqWmask(s)     := 0.U(8)
          sqData(s)      := 0.U(64)
          sqUncached(s)  := false.B
          sqTrap(s)      := false.B
          sqTrapCause(s) := 0.U(6)
          sqTrapTval(s)  := 0.U(64)
          sqTrapGaddr(s) := 0.U(64)
          sqWbSent(s)    := false.B
        }

      for p <- 0 until 2 do
        val hit = aguStFire(p) & (aguSqIdx(p) === sU)
        when(hit) {
          when(!sqAddrReady(s)) {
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
              sqTrapGaddr(s) := io.agu(p).misaligned.?(0.U(64), io.agu(p).trapGaddr)
            }
          }
          when(io.agu(p).hasData) {
            sqDataReady(s) := true.B
            sqData(s)      := io.agu(p).wdata
          }
        }

      when(wbDoStore & (wbStIdx === sU)) {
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

      // 5. Valid wb targets a live entry; memViolation implies a matching live younger LQ entry.
      val wbTargetsLive = wbPickLoad.?(readBoolSeq(lqLive, wbLdIdx, lqIdxB), readBoolSeq(sqSpecLive, wbStIdx, sqIdxB))
      DitDahA3Formal.assertActive(!io.wb.valid | (!io.trapFlush & !io.branchSquash & wbTargetsLive), "wb_targets_live")

      val existsYoungerViol = (0 until lqN).map[Referable[Bool]] { e =>
        lqLive(e) & lqViol(e) & (lqRobPtr(e) === io.violRobPtr)
      }.reduce(_ | _)
      DitDahA3Formal.assertActive(!io.memViolation | existsYoungerViol, "mem_viol_younger_lq_exists")
    }

    DitDahA3Formal.cover(parameter) {
      DitDahA3Formal.coverActive(io.memReq.valid & !io.memReq.bits.isWrite & io.memReq.ready, "cover_load_issue")
      DitDahA3Formal.coverActive(doStlfHit, "cover_stlf_hit")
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
    }
