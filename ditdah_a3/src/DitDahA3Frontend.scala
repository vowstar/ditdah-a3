// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

private class FetchMeta(parameter: DitDahA3Parameter) extends Bundle:
  val isStraddle   = Aligned(Bool())
  val itlbFault     = Aligned(Bool())
  val faultCause    = Aligned(UInt(6))
  val faultGaddr    = Aligned(UInt(64))
  val faultImplicit = Aligned(Bool())
  val uncached      = Aligned(Bool())
  val isIo          = Aligned(Bool())
  val linePa       = Aligned(UInt(parameter.physicalAddressBits))
  val startPc      = Aligned(UInt(64))
  val ftqPtr       = Aligned(UInt(parameter.ftqPtrBits))
  val predTaken    = Aligned(Bool())
  val predTarget   = Aligned(UInt(64))
  val predOffset   = Aligned(UInt(4))
  val predGhr      = Aligned(UInt(parameter.ghrBits))
  val priorNT      = Aligned(Bool())
  val predRasTos   = Aligned(UInt(parameter.rasIdxBits))
  val predRasCount = Aligned(UInt(parameter.rasIdxBits + 1))

private class FetchLineEntry(parameter: DitDahA3Parameter) extends Bundle:
  val data         = Aligned(Bits(128))
  val busErr       = Aligned(Bool())
  val itlbFault     = Aligned(Bool())
  val faultCause    = Aligned(UInt(6))
  val faultGaddr    = Aligned(UInt(64))
  val faultImplicit = Aligned(Bool())
  val linePa        = Aligned(UInt(parameter.physicalAddressBits))
  val curPc        = Aligned(UInt(64))
  val curHalf      = Aligned(UInt(4))
  val ftqPtr       = Aligned(UInt(parameter.ftqPtrBits))
  val predTaken    = Aligned(Bool())
  val predTarget   = Aligned(UInt(64))
  val predOffset   = Aligned(UInt(4))
  val predGhr      = Aligned(UInt(parameter.ghrBits))
  val priorNT      = Aligned(Bool())
  val predRasTos   = Aligned(UInt(parameter.rasIdxBits))
  val predRasCount = Aligned(UInt(parameter.rasIdxBits + 1))

private class PreDecSlot(ftqPtrBits: Int) extends Bundle:
  val valid      = Aligned(Bool())
  val pc         = Aligned(UInt(64))
  val raw32      = Aligned(UInt(32))
  val lo16       = Aligned(UInt(16))
  val is32       = Aligned(Bool())
  val slotFault  = Aligned(Bool())
  val slotCause  = Aligned(UInt(6))
  val slotTval     = Aligned(UInt(64))
  val slotGaddr    = Aligned(UInt(64))
  val slotImplicit = Aligned(Bool())
  val predHit      = Aligned(Bool())
  val predTarget = Aligned(UInt(64))
  val ftqPtr     = Aligned(UInt(ftqPtrBits))
  val ftqEnd     = Aligned(Bool())

class FtqResEntry extends Bundle:
  val valid    = Aligned(Bool())
  val pc       = Aligned(UInt(64))
  val taken    = Aligned(Bool())
  val target   = Aligned(UInt(64))
  val isCond   = Aligned(Bool())
  val isCall   = Aligned(Bool())
  val isRet    = Aligned(Bool())
  val insnLen2 = Aligned(Bool())
  val mispred  = Aligned(Bool())

class DitDahA3FrontendIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock = Flipped(Clock())
  val reset = Flipped(Reset())

  val trapFlush      = Flipped(Bool())
  val trapTargetPc   = Flipped(UInt(64))
  val sysFlush       = Flipped(Bool())
  val sysNextPc      = Flipped(UInt(64))
  val replayFlush    = Flipped(Bool())
  val replayPc       = Flipped(UInt(64))
  val branchSquash   = Flipped(Bool())
  val redirectPc     = Flipped(UInt(64))
  val bruFtqPtr      = Flipped(Vec(2, UInt(parameter.ftqPtrBits)))
  val bruRes         = Flipped(Vec(2, new FtqResEntry))
  val ftqCommitValid = Flipped(Bool())
  val dispFire       = Flipped(Bool())
  val nonSpecReady   = Flipped(Bool())

  val privilege        = Flipped(UInt(2))
  val virtualMode      = Flipped(Bool())
  val hstatusHu        = Flipped(Bool())
  val cboInvalLegal    = Flipped(Bool())
  val cboInvalVirtual  = Flipped(Bool())
  val cboCleanLegal    = Flipped(Bool())
  val cboCleanVirtual  = Flipped(Bool())
  val cboZeroLegal     = Flipped(Bool())
  val cboZeroVirtual   = Flipped(Bool())
  val fpEnabled        = Flipped(Bool())
  val csrFrm           = Flipped(UInt(3))
  val pmpState         = Option.when(parameter.pmpEntries > 0)(Flipped(new PmpState(parameter)))
  val resetVectorStrap = Option.when(parameter.enableExternalResetVector)(Flipped(UInt(64)))
  val debugHalt        = Option.when(parameter.enableDebug || parameter.enablePowerCtrl)(Flipped(Bool()))

  val ifuArReady       = Flipped(Bool())
  val ifuArValid       = Aligned(Bool())
  val ifuArAddr        = Aligned(UInt(parameter.physicalAddressBits))
  val ifuArLen         = Aligned(UInt(8))
  val ifuRReady        = Aligned(Bool())
  val ifuRFire         = Flipped(Bool())
  val ifuRData         = Flipped(Bits(128))
  val ifuRResp         = Flipped(Bits(2))
  val ifuRLast         = Flipped(Bool())
  val icacheInvalidate = Flipped(Bool())

  val instReq  = Aligned(new MmuReq)
  val instResp = Flipped(new MmuResp(parameter.physicalAddressBits))

  val fbValid = Aligned(Bool())
  val fbCount = Aligned(UInt(3))
  val fbUops  = Aligned(Vec(4, new DecodedUop(parameter.ftqPtrBits)))
  val axiIdle = Aligned(Bool())
  val busy    = Aligned(Bool())

@generator
object DitDahA3Frontend extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3FrontendIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3Frontend"

  private def regionExecCheck(
    parameter: DitDahA3Parameter,
    addr: Referable[UInt],
    byteLen: Referable[UInt]
  )(using Arena, Context, Block, InstanceContext): Referable[Bool] =
    val endAddr = (addr + byteLen).asBits.bits(63, 0).asUInt
    val noWrap  = endAddr >= addr
    val hits = parameter.memoryRegions.filter(r => r.executable && !r.device).map[Referable[Bool]] { r =>
      val baseU = r.base.U(64)
      val limU  = (r.base + r.size).U(64)
      noWrap & (addr >= baseU) & (endAddr <= limU)
    }
    if hits.isEmpty then false.B else hits.reduce(_ | _)

  private def execCheck(
    parameter: DitDahA3Parameter,
    pmpState: Option[Referable[PmpState]],
    privilege: Referable[UInt],
    addr: Referable[UInt],
    byteLen: Referable[UInt]
  )(using Arena, Context, Block, InstanceContext): Referable[Bool] =
    val regionOk = regionExecCheck(parameter, addr, byteLen)
    val pmpSize  = (byteLen === 4.U(64)).?(2.U(3), 1.U(3))
    val pmpOk    = DitDahA3Pmp.checkAllowed(
      parameter, pmpState, addr, pmpSize, write = false.B, fetch = true.B, atomic = false.B, privilege = privilege
    )
    regionOk & pmpOk

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3FrontendIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val ftqIdxB   = parameter.ftqIdxBits
    val ftqPtrB   = parameter.ftqPtrBits
    val paB       = parameter.physicalAddressBits
    val paPadBits = 64 - paB

    val bpu    = DitDahA3Bpu.instantiate(parameter)
    val ftq    = DitDahA3Ftq.instantiate(parameter)
    val icache = DitDahA3ICache.instantiate(parameter)
    bpu.io.clock    := io.clock
    bpu.io.reset    := io.reset
    ftq.io.clock    := io.clock
    ftq.io.reset    := io.reset
    icache.io.clock := io.clock
    icache.io.reset := io.reset

    val coreFlush = io.trapFlush | io.sysFlush | io.replayFlush
    val redirect  = coreFlush | io.branchSquash

    val bpuPc          = RegInit(parameter.resetVector.U(64))
    val strapBooted    = Option.when(parameter.enableExternalResetVector)(RegInit(false.B))
    val strapPending   = strapBooted.map(!_).getOrElse(false.B)
    val debugHalted    = io.debugHalt.getOrElse(false.B)
    val ftqFetchPtr    = RegInit(0.U(ftqPtrB))
    val f0StraddleNext = RegInit(false.B)

    // Registered F3->F0 redirect and straddle-unblock signals break combinational F3->ITLB/L1I/BPU paths.
    val feRedirectReg           = RegInit(false.B)
    val feRedirectTargetReg     = RegInit(0.U(64))
    val feSquashFtqReg          = RegInit(0.U(ftqPtrB))
    val feRestoreGhrReg         = RegInit(0.U(parameter.ghrBits))
    val feRestoreRasTosReg      = RegInit(0.U(parameter.rasIdxBits))
    val feRestoreRasCountReg    = RegInit(0.U(parameter.rasIdxBits + 1))
    val straddleUnblockReg      = RegInit(false.B)
    val straddleUnblockFtqReg   = RegInit(0.U(ftqPtrB))
    val fallbackStraddlePendReg = RegInit(false.B)
    val fallbackStraddlePcReg   = RegInit(0.U(64))
    val fallbackStraddleFtqReg  = RegInit(0.U(ftqPtrB))

    // Per-FTQ-slot branch resolution buffer for non-speculative commit-time BPU training.
    val ftqRes = Reg(Vec(parameter.ftqEntries, new FtqResEntry))

    // The FTQ holds line-entry history. Only the second conditional sees the preceding zero.
    def branchHistory(
      lineGhr: Referable[UInt],
      priorNT: Referable[Bool],
      atPrediction: Referable[Bool]
    )(using Block): Referable[UInt] =
      val afterNT = (lineGhr.asBits.bits(parameter.ghrBits - 2, 0) ## 0.B(1)).asUInt
      (priorNT & atPrediction).?(afterNT, lineGhr)

    // ITLB wait state on L1 ITLB miss.
    val itlbWait            = RegInit(false.B)
    val itlbWaitIsStraddle  = RegInit(false.B)
    val itlbWaitIsProactive = RegInit(false.B)
    val itlbWaitPc          = RegInit(0.U(64))
    val itlbWaitFtqPtr      = RegInit(0.U(ftqPtrB))
    val itlbWaitEntry       = Reg(new DitDahA3FtqEntry(parameter))

    // 2-entry decoupled PA queue between ITLB and L1I.
    val f1Buf   = Reg(Vec(2, new FetchMeta(parameter)))
    val f1Head  = RegInit(0.U(1))
    val f1Tail  = RegInit(0.U(1))
    val f1Count = RegInit(0.U(2))

    // 2-entry metadata queue tracking in-flight L1I requests (S1 + S0/replay).
    val f2Buf   = Reg(Vec(2, new FetchMeta(parameter)))
    val f2Head  = RegInit(0.U(1))
    val f2Tail  = RegInit(0.U(1))
    val f2Count = RegInit(0.U(2))

    // Four fetch lines feed the mixed-width pre-scanner.
    val flb      = Reg(Vec(4, new FetchLineEntry(parameter)))
    val flbHead  = RegInit(0.U(2))
    val flbTail  = RegInit(0.U(2))
    val flbCount = RegInit(0.U(3))

    // One-shot upper-halfword cache for a predicted-taken 32-bit instruction straddling byte 14.
    val straddleHiValid     = RegInit(false.B)
    val straddleHiFtqPtr    = RegInit(0.U(ftqPtrB))
    val straddleHiHalf      = RegInit(0.B(16))
    val straddleHiBusErr    = RegInit(false.B)
    val straddleHiItlbFault = RegInit(false.B)
    val straddleHiCause     = RegInit(0.U(6))
    val straddleHiGaddr     = RegInit(0.U(64))
    val straddleHiImplicit  = RegInit(false.B)
    val straddleHiPa        = RegInit(0.U(paB))

    // F3 -> F4 pre-decode pipeline register feeding 4 parallel expand+decode lanes.
    val preDecValid = RegInit(false.B)
    val preDecCount = RegInit(0.U(3))
    val preDecSlots = Reg(Vec(4, new PreDecSlot(ftqPtrB)))

    // 8-entry compacting Decoded Uop FIFO decoupling F4 decode from 4-wide backend dispatch.
    val fifo      = Reg(Vec(8, new DecodedUop(ftqPtrB)))
    val fifoCount = RegInit(0.U(4))

    def padPa64(pa: Referable[UInt])(using Block): Referable[UInt] =
      (if paPadBits > 0 then 0.B(paPadBits) ## pa.asBits else pa.asBits).asUInt

    // Only the main prediction enters the FTQ. An override kills its younger lookup.
    bpu.io.reqValid := ftq.io.canReserve & !strapPending & !debugHalted
    bpu.io.reqPc    := bpuPc
    val bpuEntry    = bpu.io.resp
    ftq.io.enqValid := bpu.io.respValid
    ftq.io.enqEntry :<= bpuEntry

    // The backend suppresses every resolution younger than the winning redirect.
    val res0 = io.bruRes(0)
    val res1 = io.bruRes(1)
    val squash0 = res0.valid & res0.mispred
    val squashFtqPtr = squash0.?(io.bruFtqPtr(0), io.bruFtqPtr(1))
    val squashRes = squash0.?(res0, res1)

    ftq.io.fetchIdx     := ftqFetchPtr.asBits.bits(ftqIdxB - 1, 0).asUInt
    ftq.io.bruIdx       := squashFtqPtr.asBits.bits(ftqIdxB - 1, 0).asUInt
    ftq.io.commitValid  := io.ftqCommitValid
    ftq.io.branchSquash := io.branchSquash | feRedirectReg
    ftq.io.squashFtqPtr := io.branchSquash.?(squashFtqPtr, feSquashFtqReg)
    ftq.io.trapFlush    := coreFlush

    // Concurrent resolutions of one block train the redirect, then a taken branch, then the later fall-through.
    def priority(res: Referable[FtqResEntry])(using Block): Referable[UInt] =
      (res.mispred.asBits ## res.taken.asBits ## res.pc.asBits.bits(3, 1)).asUInt
    val sameBlock = io.bruFtqPtr(0) === io.bruFtqPtr(1)
    val collide = sameBlock & res0.valid & res1.valid
    val prefer1 = priority(res1) > priority(res0)
    val winners = Seq(res0.valid & !(collide & prefer1), res1.valid & !(collide & !prefer1))

    val bruIdx = Seq.tabulate(2)(i => io.bruFtqPtr(i).asBits.bits(ftqIdxB - 1, 0).asUInt)
    val enqIdx = ftq.io.enqPtr.asBits.bits(ftqIdxB - 1, 0).asUInt
    val headIdx = ftq.io.headIdx
    val headRes = ftqRes(headIdx)
    def replace(i: Int, cur: Referable[FtqResEntry])(using Block): Referable[Bool] =
      val res = io.bruRes(i)
      winners(i) & (!cur.valid | res.mispred | (!cur.mispred & (res.taken | !cur.taken)))

    val hitsHead = Seq.tabulate(2)(i => io.bruFtqPtr(i) === ftq.io.headPtr)
    val store = Seq.tabulate(2)(i => replace(i, ftqRes(bruIdx(i))) & !(io.ftqCommitValid & hitsHead(i)))
    val fwd = Seq.tabulate(2)(i => replace(i, headRes) & hitsHead(i))
    val train = fwd(0).?(res0, fwd(1).?(res1, headRes))

    // Register FTQ commit training to sever the ftq/head -> BPU combinational path.
    val bpuUpdValidReg      = RegInit(false.B)
    val bpuUpdPcReg         = RegInit(0.U(64))
    val bpuUpdTakenReg      = RegInit(false.B)
    val bpuUpdTargetReg     = RegInit(0.U(64))
    val bpuUpdIsCondReg     = RegInit(false.B)
    val bpuUpdIsCallReg     = RegInit(false.B)
    val bpuUpdIsRetReg      = RegInit(false.B)
    val bpuUpdInsnLen2Reg   = RegInit(false.B)
    val bpuUpdMispredReg    = RegInit(false.B)
    val bpuUpdMetaReg       = Reg(new DitDahA3BpuMeta)
    val bpuUpdPredOffsetReg = RegInit(0.U(4))
    val bpuUpdPredTargetReg = RegInit(0.U(64))
    val bpuUpdGhrReg        = RegInit(0.U(parameter.ghrBits))

    bpu.io.updValid      := bpuUpdValidReg & !coreFlush
    bpu.io.updPc         := bpuUpdPcReg
    bpu.io.updTaken      := bpuUpdTakenReg
    bpu.io.updTarget     := bpuUpdTargetReg
    bpu.io.updIsCond     := bpuUpdIsCondReg
    bpu.io.updIsCall     := bpuUpdIsCallReg
    bpu.io.updIsRet      := bpuUpdIsRetReg
    bpu.io.updInsnLen2   := bpuUpdInsnLen2Reg
    bpu.io.updMispred    := bpuUpdMispredReg
    bpu.io.updMeta       :<= bpuUpdMetaReg
    bpu.io.updPredOffset := bpuUpdPredOffsetReg
    bpu.io.updPredTarget := bpuUpdPredTargetReg
    bpu.io.updGhr        := bpuUpdGhrReg

    val bpuUpdFire = io.ftqCommitValid & !coreFlush & train.valid
    when(io.reset.asBool | coreFlush) {
      bpuUpdValidReg := false.B
    }.otherwise {
      bpuUpdValidReg := bpuUpdFire
      when(bpuUpdFire) {
        bpuUpdPcReg         := train.pc
        bpuUpdTakenReg      := train.taken
        bpuUpdTargetReg     := train.target
        bpuUpdIsCondReg     := train.isCond
        bpuUpdIsCallReg     := train.isCall
        bpuUpdIsRetReg      := train.isRet
        bpuUpdInsnLen2Reg   := train.insnLen2
        bpuUpdMispredReg    := train.mispred
        bpuUpdMetaReg       :<= ftq.io.headEntry.meta
        bpuUpdPredOffsetReg := ftq.io.headEntry.predOffset
        bpuUpdPredTargetReg := ftq.io.headEntry.predTarget
        bpuUpdGhrReg        := branchHistory(
          ftq.io.headEntry.predGhr, ftq.io.headEntry.meta.priorNT,
          train.pc.asBits.bits(3, 0).asUInt === ftq.io.headEntry.predOffset
        )
      }
    }

    // Fast 1-cycle speculative GHR/RAS/loop recovery on branch misprediction.
    bpu.io.brRestore         := io.branchSquash
    bpu.io.brRestorePc       := squashRes.pc
    bpu.io.brRestoreTaken    := squashRes.taken
    bpu.io.brRestoreIsCond   := squashRes.isCond
    bpu.io.brRestoreIsCall   := squashRes.isCall
    bpu.io.brRestoreIsRet    := squashRes.isRet
    bpu.io.brRestoreInsnLen2 := squashRes.insnLen2
    bpu.io.brRestoreGhr      := branchHistory(
      ftq.io.bruEntry.predGhr, ftq.io.bruEntry.meta.priorNT,
      squashRes.pc.asBits.bits(3, 0).asUInt === ftq.io.bruEntry.predOffset
    )
    bpu.io.brRestoreRasTos   := ftq.io.bruEntry.predRasTos
    bpu.io.brRestoreRasCount := ftq.io.bruEntry.predRasCount

    bpu.io.feRestore         := feRedirectReg & !io.branchSquash & !coreFlush
    bpu.io.feRestoreGhr      := feRestoreGhrReg
    bpu.io.feRestoreRasTos   := feRestoreRasTosReg
    bpu.io.feRestoreRasCount := feRestoreRasCountReg
    bpu.io.flush             := coreFlush

    when(io.reset.asBool | coreFlush) {
      for i <- 0 until parameter.ftqEntries do ftqRes(i).valid := false.B
    }.otherwise {
      for row <- 0 until parameter.ftqEntries do
        val rowIdx = row.U(ftqIdxB)
        val wr0    = store(0) & (bruIdx(0) === rowIdx)
        val wr1    = store(1) & (bruIdx(1) === rowIdx)
        val clear  = (io.ftqCommitValid & (rowIdx === headIdx)) | (ftq.io.enqFire & (rowIdx === enqIdx))
        when(clear) {
          ftqRes(row).valid := false.B
        }.otherwise {
          when(wr0) {
            ftqRes(row) :<= io.bruRes(0)
          }.otherwise {
            when(wr1) {
              ftqRes(row) :<= io.bruRes(1)
            }
          }
        }
    }

    // The scanner consumes at most two adjacent lines per cycle.
    val flbHeadNext  = (flbHead + 1.U(2)).asBits.bits(1, 0).asUInt
    val flbHeadPlus2 = (flbHead + 2.U(2)).asBits.bits(1, 0).asUInt
    val flbHeadPlus3 = (flbHead + 3.U(2)).asBits.bits(1, 0).asUInt
    val flbTailNext  = (flbTail + 1.U(2)).asBits.bits(1, 0).asUInt
    val headEntry    = flb(flbHead)
    val nextEntry    = flb(flbHeadNext)
    val flbHasWork   = flbCount =/= 0.U(3)
    val flbHasNext   = flbCount >= 2.U(3)
    val flbCanPush   = flbCount < 4.U(3)

    // Queue pointers for F1 (ITLB -> L1I) and F2 (in-flight L1I metadata).
    val f1HeadNext  = (f1Head === 0.U(1)).?(1.U(1), 0.U(1))
    val f1TailNext  = (f1Tail === 0.U(1)).?(1.U(1), 0.U(1))
    val f1HasEntry  = f1Count =/= 0.U(2)
    val f1CanPush   = f1Count < 2.U(2)
    val f1HeadEntry = f1Buf(f1Head)

    val f2HeadNext = (f2Head === 0.U(1)).?(1.U(1), 0.U(1))
    val f2TailNext = (f2Tail === 0.U(1)).?(1.U(1), 0.U(1))
    val f2HasEntry = f2Count =/= 0.U(2)
    val f2CanPush  = f2Count < 2.U(2)
    val f2HeadMeta = f2Buf(f2Head)

    // F3 pre-scanner: 4-wide mixed RV64C/RV64I alignment with seamless cross-line FLB splicing.
    val headHalves   = Seq.tabulate(8)(k => headEntry.data.bits(k * 16 + 15, k * 16))
    val nextHalves   = Seq.tabulate(8)(k => nextEntry.data.bits(k * 16 + 15, k * 16))
    val headLineNext = ((headEntry.curPc.asBits.bits(63, 4).asUInt + 1.U(60)).asBits.bits(59, 0) ## 0.B(4)).asUInt
    val headFtqP     = headEntry.ftqPtr
    val nextFtqP     = nextEntry.ftqPtr

    def pickHalfFrom(halves: Seq[Referable[Bits]], idx3: Referable[UInt])(using Block): Referable[Bits] =
      val b  = idx3.asBits
      val l0 = Seq.tabulate(4)(k => b.bit(0).?(halves(2 * k + 1), halves(2 * k)))
      val l1 = Seq.tabulate(2)(k => b.bit(1).?(l0(2 * k + 1), l0(2 * k)))
      b.bit(2).?(l1(1), l1(0))

    def pickBoolFrom(flags: Seq[Referable[Bool]], idx3: Referable[UInt])(using Block): Referable[Bool] =
      val b  = idx3.asBits
      val l0 = Seq.tabulate(4)(k => b.bit(0).?(flags(2 * k + 1), flags(2 * k)))
      val l1 = Seq.tabulate(2)(k => b.bit(1).?(l0(2 * k + 1), l0(2 * k)))
      b.bit(2).?(l1(1), l1(0))

    val canSpliceNext  = !headEntry.predTaken & flbHasNext & (nextEntry.curPc === headLineNext)
    val canCrossSplice = canSpliceNext & !headEntry.itlbFault & !nextEntry.itlbFault
    val canSpliceCarry = headEntry.predTaken & straddleHiValid & (straddleHiFtqPtr === headFtqP)
    val hasHiHalf      = canSpliceNext | canSpliceCarry

    val hiHalf8       = canSpliceNext.?(nextEntry.data.bits(15, 0), straddleHiHalf)
    val hiItlbFault8  = canSpliceNext.?(nextEntry.itlbFault, straddleHiItlbFault)
    val hiFaultCause8    = canSpliceNext.?(nextEntry.faultCause, straddleHiCause)
    val hiFaultGaddr8    = canSpliceNext.?(nextEntry.faultGaddr, straddleHiGaddr)
    val hiFaultImplicit8 = canSpliceNext.?(nextEntry.faultImplicit, straddleHiImplicit)
    val hiBusErr8        = canSpliceNext.?(nextEntry.busErr, straddleHiBusErr)

    // Precompute PMP/region execute checks for head line, next line, and carry halfword in parallel.
    val halfExecOk = Seq.tabulate(8) { k =>
      val hPa = (headEntry.linePa.asBits.bits(paB - 1, 4) ## (k * 2).B(4)).asUInt
      execCheck(parameter, io.pmpState, io.privilege, padPa64(hPa), 2.U(64))
    }
    val nextHalfExecOk = Seq.tabulate(8) { k =>
      val nPa = (nextEntry.linePa.asBits.bits(paB - 1, 4) ## (k * 2).B(4)).asUInt
      execCheck(parameter, io.pmpState, io.privilege, padPa64(nPa), 2.U(64))
    }
    val carryExecOk = execCheck(parameter, io.pmpState, io.privilege, padPa64(straddleHiPa), 2.U(64))
    val hiExecOk8   = canSpliceNext.?(nextHalfExecOk(0), carryExecOk)

    val straddleInFlight =
      (fallbackStraddlePendReg & (fallbackStraddleFtqReg === headFtqP)) |
      (f0StraddleNext & (ftqFetchPtr === headFtqP)) |
      (itlbWait & itlbWaitIsStraddle & (itlbWaitFtqPtr === headFtqP)) |
      (f1HasEntry & f1Buf(f1Head).isStraddle & (f1Buf(f1Head).ftqPtr === headFtqP)) |
      ((f1Count === 2.U(2)) & f1Buf(f1HeadNext).isStraddle & (f1Buf(f1HeadNext).ftqPtr === headFtqP)) |
      (f2HasEntry & f2Buf(f2Head).isStraddle & (f2Buf(f2Head).ftqPtr === headFtqP)) |
      ((f2Count === 2.U(2)) & f2Buf(f2HeadNext).isStraddle & (f2Buf(f2HeadNext).ftqPtr === headFtqP))

    val headHalf7Is32  = (!parameter.enableC).B | (headHalves(7).bits(1, 0) === 3.B(2))
    val headHalf7Fault = headEntry.busErr | !halfExecOk(7)
    val needStraddleFetchComb = flbHasWork & !headEntry.itlbFault & (headEntry.curHalf === 7.U(4)) &
      headHalf7Is32 & !headHalf7Fault & headEntry.predTaken & !canSpliceCarry & !straddleInFlight
    // Fallback unblock for rare false BTB hits < 14 that fall through to a 32-bit insn at byte 14.
    val straddleUnblockComb = !redirect & !feRedirectReg & !straddleUnblockReg & needStraddleFetchComb

    val scanIdx         = new Array[Referable[UInt]](5)
    val scanPc          = new Array[Referable[UInt]](5)
    val scanPreDec      = new Array[Referable[PreDecSlot]](4)
    val scanOk          = new Array[Referable[Bool]](4)
    val scanInNext      = new Array[Referable[Bool]](4)
    val scanHeadPredHit = new Array[Referable[Bool]](4)
    val scanNextPredHit = new Array[Referable[Bool]](4)
    val scanUsedNext    = new Array[Referable[Bool]](4)
    val scanFault       = new Array[Referable[Bool]](4)
    val scanIsStraddle  = new Array[Referable[Bool]](4)
    val scanLoFault     = new Array[Referable[Bool]](4)
    val scanHiFault     = new Array[Referable[Bool]](4)
    val scanIs32        = new Array[Referable[Bool]](4)
    val scanByte14      = new Array[Referable[Bool]](4)
    scanIdx(0) = headEntry.curHalf
    scanPc(0)  = headEntry.curPc

    var alive: Referable[Bool] = true.B
    for s <- 0 until 4 do
      val idx         = scanIdx(s)
      val idxNext     = (idx + 1.U(4)).asBits.bits(3, 0).asUInt
      val pcS         = scanPc(s)
      val inNext      = idx.asBits.bit(3)
      val loIdx3      = idx.asBits.bits(2, 0).asUInt
      val hiIdx3      = idxNext.asBits.bits(2, 0).asUInt
      val lo16        = inNext.?(pickHalfFrom(nextHalves, loIdx3), pickHalfFrom(headHalves, loIdx3))
      val is32        = (!parameter.enableC).B | (lo16.bits(1, 0) === 3.B(2))
      val isStraddleS = !inNext & (idx === 7.U(4)) & is32
      val hi16        = inNext.?(
        pickHalfFrom(nextHalves, hiIdx3),
        isStraddleS.?(hiHalf8, pickHalfFrom(headHalves, hiIdx3))
      )

      val execLo  = inNext.?(pickBoolFrom(nextHalfExecOk, loIdx3), pickBoolFrom(halfExecOk, loIdx3))
      val loFault = inNext.?(nextEntry.busErr | !execLo, headEntry.busErr | !execLo)

      val execHi = inNext.?(
        pickBoolFrom(nextHalfExecOk, hiIdx3),
        isStraddleS.?(hiExecOk8, pickBoolFrom(halfExecOk, hiIdx3))
      )
      val hiFault = is32 & inNext.?(
        nextEntry.busErr | !execHi,
        isStraddleS.?(hiItlbFault8 | hiBusErr8 | !execHi, headEntry.busErr | !execHi)
      )

      val slotFault  = loFault | hiFault
      val fitsLine   = inNext.?(
        canCrossSplice & !slotFault,
        is32.?((idx < 7.U(4)) | ((idx === 7.U(4)) & (loFault | hasHiHalf)), true.B)
      )
      val useHiFault = !loFault & hiFault
      val slotCause    = (useHiFault & isStraddleS & hiItlbFault8).?(hiFaultCause8, DitDahA3Op.CauseInsnAccessFault.U(6))
      val slotTval     = useHiFault.?((pcS + 2.U(64)).asBits.bits(63, 0).asUInt, pcS)
      val slotGaddr    = (useHiFault & isStraddleS & hiItlbFault8).?(hiFaultGaddr8, 0.U(64))
      val slotImplicit = useHiFault & isStraddleS & hiItlbFault8 & hiFaultImplicit8

      // Exact lightweight branch pre-classification on raw 16b/32b bits for BPU predHit matching.
      val opcode = lo16.bits(6, 0)
      val funct3 = lo16.bits(14, 12)
      val cQuad  = lo16.bits(1, 0)
      val cF3    = lo16.bits(15, 13)
      val isBr32 = (opcode === 0x6f.B(7)) |
        ((opcode === 0x67.B(7)) & (funct3 === 0.B(3))) |
        ((opcode === 0x63.B(7)) & (funct3.bits(2, 1) =/= 1.B(2)))
      val isBr16 =
        ((cQuad === 1.B(2)) & ((cF3 === 5.B(3)) | (cF3 === 6.B(3)) | (cF3 === 7.B(3)))) |
        ((cQuad === 2.B(2)) & (cF3 === 4.B(3)) & (lo16.bits(6, 2) === 0.B(5)) & (lo16.bits(11, 7) =/= 0.B(5)))
      val isBrS = !slotFault & is32.?(isBr32, isBr16)

      val keepSlot    = alive & fitsLine
      val headPredHit = keepSlot & !inNext & isBrS & headEntry.predTaken &
        (pcS.asBits.bits(3, 0).asUInt === headEntry.predOffset)
      val nextPredHit = keepSlot & inNext & isBrS & nextEntry.predTaken &
        (pcS.asBits.bits(3, 0).asUInt === nextEntry.predOffset)
      val predHit     = headPredHit | nextPredHit
      val predTargetS = inNext.?(nextEntry.predTarget, headEntry.predTarget)
      val ftqPtrS     = inNext.?(nextFtqP, headFtqP)

      val ps = Wire(new PreDecSlot(ftqPtrB))
      ps.valid      := keepSlot
      ps.pc         := keepSlot.?(pcS, 0.U(64))
      ps.raw32      := keepSlot.?((hi16 ## lo16).asUInt, 0.U(32))
      ps.lo16       := keepSlot.?(lo16.asUInt, 0.U(16))
      ps.is32       := keepSlot.?(is32, true.B)
      ps.slotFault  := keepSlot & slotFault
      ps.slotCause  := keepSlot.?(slotCause, 0.U(6))
      ps.slotTval     := keepSlot.?(slotTval, 0.U(64))
      ps.slotGaddr    := keepSlot.?(slotGaddr, 0.U(64))
      ps.slotImplicit := keepSlot & slotImplicit
      ps.predHit      := predHit
      ps.predTarget := predHit.?(predTargetS, 0.U(64))
      ps.ftqPtr     := keepSlot.?(ftqPtrS, 0.U(ftqPtrB))
      ps.ftqEnd     := false.B
      scanPreDec(s)      = ps
      scanOk(s)          = keepSlot
      scanInNext(s)      = keepSlot & inNext
      scanHeadPredHit(s) = headPredHit
      scanNextPredHit(s) = nextPredHit
      scanUsedNext(s)    = keepSlot & isStraddleS & !loFault & canSpliceNext
      scanFault(s)       = keepSlot & slotFault
      scanIsStraddle(s)  = isStraddleS
      scanLoFault(s)     = loFault
      scanHiFault(s)     = hiFault
      scanIs32(s)        = is32
      scanByte14(s)      = !inNext & (idx === 7.U(4))

      val halfStep = is32.?(2.U(4), 1.U(4))
      val byteStep = is32.?(4.U(64), 2.U(64))
      scanIdx(s + 1) = keepSlot.?((idx + halfStep).asBits.bits(3, 0).asUInt, idx)
      scanPc(s + 1)  = keepSlot.?((pcS + byteStep).asBits.bits(63, 0).asUInt, pcS)
      alive          = keepSlot & !predHit & !slotFault

    val scanCount = Wire(UInt(3))
    scanCount := 0.U(3)
    when(scanOk(0)) { scanCount := 1.U(3) }
    when(scanOk(1)) { scanCount := 2.U(3) }
    when(scanOk(2)) { scanCount := 3.U(3) }
    when(scanOk(3)) { scanCount := 4.U(3) }

    val scanAnyHeadPredHit = scanHeadPredHit.reduce(_ | _)
    val scanAnyNextPredHit = scanNextPredHit.reduce(_ | _)
    val anyInNext          = scanInNext.reduce(_ | _)
    val anyUsedNext        = scanUsedNext.reduce(_ | _)
    val anyFault           = scanFault.reduce(_ | _)
    val scanHeadDone       = scanAnyHeadPredHit | anyFault | anyInNext | (scanIdx(4) >= 8.U(4))
    val scanNextDone       = scanAnyNextPredHit
    val scanEndPc          = scanAnyHeadPredHit.?(headEntry.predTarget, scanPc(4))

    val zeroPreDec = Wire(new PreDecSlot(ftqPtrB))
    zeroPreDec.valid      := false.B
    zeroPreDec.pc         := 0.U(64)
    zeroPreDec.raw32      := 0.U(32)
    zeroPreDec.lo16       := 0.U(16)
    zeroPreDec.is32       := true.B
    zeroPreDec.slotFault  := false.B
    zeroPreDec.slotCause  := 0.U(6)
    zeroPreDec.slotTval     := 0.U(64)
    zeroPreDec.slotGaddr    := 0.U(64)
    zeroPreDec.slotImplicit := false.B
    zeroPreDec.predHit      := false.B
    zeroPreDec.predTarget := 0.U(64)
    zeroPreDec.ftqPtr     := 0.U(ftqPtrB)
    zeroPreDec.ftqEnd     := false.B

    val headItlbFaultPreDec = Wire(new PreDecSlot(ftqPtrB))
    headItlbFaultPreDec.valid      := true.B
    headItlbFaultPreDec.pc         := headEntry.curPc
    headItlbFaultPreDec.raw32      := 0.U(32)
    headItlbFaultPreDec.lo16       := 0.U(16)
    headItlbFaultPreDec.is32       := true.B
    headItlbFaultPreDec.slotFault  := true.B
    headItlbFaultPreDec.slotCause  := headEntry.faultCause
    headItlbFaultPreDec.slotTval     := headEntry.curPc
    headItlbFaultPreDec.slotGaddr    := headEntry.faultGaddr
    headItlbFaultPreDec.slotImplicit := headEntry.faultImplicit
    headItlbFaultPreDec.predHit      := false.B
    headItlbFaultPreDec.predTarget := 0.U(64)
    headItlbFaultPreDec.ftqPtr     := headFtqP
    headItlbFaultPreDec.ftqEnd     := true.B

    val outCount  = headEntry.itlbFault.?(1.U(3), scanCount)
    val outPreDec = Seq.tabulate(4) { s =>
      val ps = Wire(new PreDecSlot(ftqPtrB))
      if s == 0 then
        ps :<= headEntry.itlbFault.?(headItlbFaultPreDec, scanPreDec(0))
      else
        ps :<= headEntry.itlbFault.?(zeroPreDec, scanPreDec(s))
      val isHeadLast = scanOk(s) & !scanInNext(s) & scanHeadDone &
        (if s == 3 then true.B else (!scanOk(s + 1) | scanInNext(s + 1)))
      val isNextLast = scanNextPredHit(s)
      ps.ftqEnd := headEntry.itlbFault.?(
        (s == 0).B,
        isHeadLast | isNextLast
      )
      ps
    }

    // F4 decode: 4 parallel RVC expand and RV64 decode lanes from preDecSlots.
    val f4Uops = Seq.tabulate(4) { s =>
      val ps      = preDecSlots(s)
      val raw16   = (0.B(16) ## ps.lo16.asBits).asUInt
      val exp16   = DitDahA3Compressed.expand(ps.lo16, parameter.enableZcb, parameter.enableD).asUInt
      val decInsn = ps.is32.?(ps.raw32, exp16)
      val repInsn = ps.is32.?(ps.raw32, raw16)
      val rawDec  = DitDahA3Decode.decode(
        parameter, ps.valid, ps.pc, decInsn, ps.slotFault,
        io.privilege, io.virtualMode, io.fpEnabled, io.csrFrm,
        Some(repInsn), Some(!ps.is32),
        Some(ps.slotCause), Some(ps.slotTval), Some(ps.slotGaddr),
        Some(ps.slotImplicit), Some(io.hstatusHu),
        Some(io.cboInvalLegal), Some(io.cboInvalVirtual),
        Some(io.cboCleanLegal), Some(io.cboCleanVirtual),
        Some(io.cboZeroLegal), Some(io.cboZeroVirtual)
      )
      val u = Wire(new DecodedUop(ftqPtrB))
      u :<= rawDec
      u.valid      := ps.valid
      u.predTaken  := ps.predHit
      u.predTarget := ps.predHit.?(ps.predTarget, 0.U(64))
      u.ftqPtr     := ps.ftqPtr
      u.ftqEnd     := ps.ftqEnd
      u
    }

    // A group can contain two branches and two MDU ops. It must fit in an empty checkpoint pool.
    val branchLimit = math.min(2, parameter.branchCheckpoints)
    val outHas   = Seq.tabulate(4)(s => fifoCount > s.U(4))
    val outIsBr  = Seq.tabulate(4)(s => outHas(s) & fifo(s).isBranch)
    val outIsMdu = Seq.tabulate(4)(s => outHas(s) & (fifo(s).execUnit === DitDahA3Op.UnitMdu.U(3)))

    val outKeep = new Array[Referable[Bool]](4)
    var outAlive: Referable[Bool]   = true.B
    var outSeenBr: Referable[UInt]  = 0.U(3)
    var outSeenMdu: Referable[UInt] = 0.U(3)
    for s <- 0 until 4 do
      val excessBr = (outSeenBr >= branchLimit.U(3)) & outIsBr(s)
      val thirdMdu = (outSeenMdu >= 2.U(3)) & outIsMdu(s)
      val keep     = outAlive & outHas(s) & !excessBr & !thirdMdu
      outKeep(s)   = keep
      outSeenBr    = (outSeenBr + (keep & outIsBr(s)).?(1.U(3), 0.U(3))).asBits.bits(2, 0).asUInt
      outSeenMdu   = (outSeenMdu + (keep & outIsMdu(s)).?(1.U(3), 0.U(3))).asBits.bits(2, 0).asUInt
      outAlive     = keep

    val outDispCount = Wire(UInt(3))
    outDispCount := 0.U(3)
    when(outKeep(0)) { outDispCount := 1.U(3) }
    when(outKeep(1)) { outDispCount := 2.U(3) }
    when(outKeep(2)) { outDispCount := 3.U(3) }
    when(outKeep(3)) { outDispCount := 4.U(3) }

    val fifoFree        = (8.U(4) - fifoCount).asBits.bits(3, 0).asUInt
    val preDecCount4    = (0.B(1) ## preDecCount.asBits).asUInt
    val fifoCanAccept   = fifoFree >= preDecCount4
    val preDecReady      = preDecValid & fifoCanAccept
    val preDecFire       = preDecReady & !redirect
    val preDecCanAccept  = !preDecValid | fifoCanAccept
    val flbScanPayloadEn = flbHasWork & preDecCanAccept & !feRedirectReg & !straddleUnblockReg &
      (headEntry.itlbFault | (scanCount =/= 0.U(3)))
    val flbScanFire      = flbScanPayloadEn & !redirect
    val flbPop1         = flbScanFire & (headEntry.itlbFault | (scanHeadDone & !scanNextDone))
    val flbPop2         = flbScanFire & !headEntry.itlbFault & scanNextDone
    val flbPopAny       = flbPop1 | flbPop2
    val flbAdvance      = flbScanFire & !headEntry.itlbFault & !scanHeadDone

    // Only redirect when a completed fetch block disagrees with BPU's predicted next block PC.
    val predNextBlockPc   = headEntry.predTaken.?(headEntry.predTarget, headLineNext)
    val blockNeedsResteer = flbScanFire & !headEntry.itlbFault & scanHeadDone &
      !anyFault & !anyUsedNext & !anyInNext & (scanEndPc =/= predNextBlockPc)

    // At the tail, ftqFetchPtr already names the enqueue slot. Only the payload needs forwarding.
    val ftqHasWork = ftqFetchPtr =/= ftq.io.enqPtr
    val bpuEnqFire = ftq.io.enqFire
    val f0Entry    = Wire(new DitDahA3FtqEntry(parameter))
    f0Entry :<= ftqHasWork.?(ftq.io.fetchEntry, bpuEntry)

    val ftqStartPc            = ftq.io.fetchEntry.startPc
    val proactiveStraddlePc   = ((ftqStartPc.asBits.bits(63, 4).asUInt + 1.U(60)).asBits.bits(59, 0) ## 0.B(4)).asUInt
    val f0Ready               = !redirect & !feRedirectReg & !straddleUnblockReg & !strapPending & !debugHalted & !itlbWait & f1CanPush
    val doProactiveStraddleF0 = f0Ready & f0StraddleNext
    val doFallbackStraddleF0  = f0Ready & !f0StraddleNext & fallbackStraddlePendReg
    val doStraddleF0          = doProactiveStraddleF0 | doFallbackStraddleF0
    val doNormalF0            = f0Ready & !f0StraddleNext & !fallbackStraddlePendReg & (ftqHasWork | bpuEnqFire)
    val launchF0              = doStraddleF0 | doNormalF0
    val f0LaunchPc            = doProactiveStraddleF0.?(
      proactiveStraddlePc, doFallbackStraddleF0.?(fallbackStraddlePcReg, f0Entry.startPc)
    )
    val f0LaunchFtqPtr        = doFallbackStraddleF0.?(fallbackStraddleFtqReg, ftqFetchPtr)

    io.instReq.valid    := launchF0
    io.instReq.vaddr    := f0LaunchPc
    io.instReq.size     := 1.U(3)
    io.instReq.isWrite  := false.B
    io.instReq.isFetch  := true.B
    io.instReq.isAtomic := false.B
    io.instReq.isHypMem  := false.B
    io.instReq.isHlvx    := false.B
    io.instReq.isCboMgmt := false.B
    io.instReq.cancel    := redirect | feRedirectReg | straddleUnblockReg

    val respPa64       = padPa64(io.instResp.paddr)
    val respRegOk      = regionExecCheck(parameter, respPa64, 2.U(64))
    val respLinePa64   = (respPa64.asBits.bits(63, 6) ## 0.B(6)).asUInt
    val respLineExecOk = regionExecCheck(parameter, respLinePa64, 64.U(64))
    val respLinePmpOk  = DitDahA3Pmp.checkAllowed(
      parameter, io.pmpState, respLinePa64, 6.U(3),
      false.B, true.B, false.B, io.privilege, allowFetch16 = false, allowLine64 = true
    )
    val respOk         = !io.instResp.fault & respRegOk
    val respUncached   = !respLineExecOk | !respLinePmpOk | (io.instResp.pbmt =/= 0.U(2))
    val respIsIo       = io.instResp.pbmt === 2.U(2)
    val respCause      = io.instResp.fault.?(io.instResp.cause, DitDahA3Op.CauseInsnAccessFault.U(6))
    val respGaddr      = io.instResp.fault.?(io.instResp.gaddr, 0.U(64))
    val respImplicit   = io.instResp.fault & io.instResp.implicitRead
    val respReady      = io.instResp.hit | io.instResp.done
    val alignedRespPa  = (io.instResp.paddr.asBits.bits(paB - 1, 4) ## 0.B(4)).asUInt

    val f0Complete = !redirect & !feRedirectReg & !straddleUnblockReg & respReady & (itlbWait | launchF0)
    val f0Meta     = Wire(new FetchMeta(parameter))
    val f0IsStr    = itlbWait.?(itlbWaitIsStraddle, doStraddleF0)
    f0Meta.isStraddle    := f0IsStr
    f0Meta.itlbFault     := !respOk
    f0Meta.faultCause    := respCause
    f0Meta.faultGaddr    := respGaddr
    f0Meta.faultImplicit := respImplicit
    f0Meta.uncached     := respUncached
    f0Meta.isIo         := respIsIo
    f0Meta.linePa       := alignedRespPa
    f0Meta.startPc      := itlbWait.?(itlbWaitPc, f0LaunchPc)
    f0Meta.ftqPtr       := itlbWait.?(itlbWaitFtqPtr, f0LaunchFtqPtr)
    f0Meta.predTaken    := itlbWait.?(itlbWaitEntry.predTaken, f0Entry.predTaken)
    f0Meta.predTarget   := itlbWait.?(itlbWaitEntry.predTarget, f0Entry.predTarget)
    f0Meta.predOffset   := itlbWait.?(itlbWaitEntry.predOffset, f0Entry.predOffset)
    f0Meta.predGhr      := itlbWait.?(itlbWaitEntry.predGhr, f0Entry.predGhr)
    f0Meta.priorNT      := itlbWait.?(itlbWaitEntry.meta.priorNT, f0Entry.meta.priorNT)
    f0Meta.predRasTos   := itlbWait.?(itlbWaitEntry.predRasTos, f0Entry.predRasTos)
    f0Meta.predRasCount := itlbWait.?(itlbWaitEntry.predRasCount, f0Entry.predRasCount)

    // Gate PBMT=2 (non-idempotent IO) fetches until all older frontend and backend uops retire.
    val f1StrForHead   = flbHasWork & (headFtqP === f1HeadEntry.ftqPtr)
    val f1StrForNext   = flbHasNext & (nextFtqP === f1HeadEntry.ftqPtr)
    val f1StrForThird  = (flbCount >= 3.U(3)) & (flb(flbHeadPlus2).ftqPtr === f1HeadEntry.ftqPtr)
    val f1StrForFourth = (flbCount === 4.U(3)) & (flb(flbHeadPlus3).ftqPtr === f1HeadEntry.ftqPtr)
    val f1StrOwned     = f1StrForHead | f1StrForNext | f1StrForThird | f1StrForFourth
    val f1IoOrphanDrop = !redirect & !feRedirectReg & !straddleUnblockReg & f1HasEntry &
      !f1HeadEntry.itlbFault & f1HeadEntry.isIo & f1HeadEntry.isStraddle & !f1StrOwned
    val f1IoStraddleNeed = (flbCount === 1.U(3)) & !headEntry.itlbFault & !headEntry.predTaken &
      (headEntry.curHalf === 7.U(4)) & headHalf7Is32 & (f1HeadEntry.startPc === headLineNext)
    val f1IoNonSpecOk  = io.nonSpecReady & (fifoCount === 0.U(4)) & !preDecValid & !f2HasEntry &
      f1HeadEntry.isStraddle.?(
        f1StrForHead & !headEntry.itlbFault & (headEntry.curHalf === 7.U(4)) & headHalf7Is32,
        (flbCount === 0.U(3)) | f1IoStraddleNeed
      )
    val f1IoBlocked    = f1HeadEntry.isIo & !f1IoNonSpecOk

    // Only registered translations can issue to L1I.
    val f1ReqValid = !redirect & !feRedirectReg & !straddleUnblockReg & f1HasEntry &
      !f1HeadEntry.itlbFault & !f1IoBlocked & f2CanPush

    icache.io.flush             := redirect | feRedirectReg | straddleUnblockReg
    icache.io.invalidate        := io.icacheInvalidate
    icache.io.req.valid         := f1ReqValid
    icache.io.req.bits.addr     := f1HeadEntry.linePa
    icache.io.req.bits.uncached := f1HeadEntry.uncached
    icache.io.resp.ready        := f2HasEntry & f2HeadMeta.isStraddle.?(!straddleHiValid, flbCanPush)

    io.ifuArValid             := icache.io.axi.ar.valid
    io.ifuArAddr              := icache.io.axi.ar.bits.addr
    io.ifuArLen               := icache.io.axi.ar.bits.len
    icache.io.axi.ar.ready    := io.ifuArReady
    io.ifuRReady              := icache.io.axi.r.ready
    icache.io.axi.r.valid     := io.ifuRFire
    icache.io.axi.r.bits.data := io.ifuRData
    icache.io.axi.r.bits.resp := io.ifuRResp
    icache.io.axi.r.bits.last := io.ifuRLast
    icache.io.axi.r.bits.id   := 0.U(parameter.axiIdBits)

    val f1ReqFire      = f1ReqValid & icache.io.req.ready
    val icacheRespFire = icache.io.resp.valid & icache.io.resp.ready & !redirect & !feRedirectReg & !straddleUnblockReg
    val f1ItlbBypass   = !redirect & !feRedirectReg & !straddleUnblockReg & f1HasEntry & f1HeadEntry.itlbFault & !f2HasEntry &
      f1HeadEntry.isStraddle.?(!straddleHiValid, flbCanPush)

    val f1Push = f0Complete
    val f1Pop  = f1ReqFire | f1ItlbBypass | f1IoOrphanDrop
    val f2Push = f1ReqFire
    val f2Pop  = icacheRespFire

    val flbPush          = (icacheRespFire & !f2HeadMeta.isStraddle) | (f1ItlbBypass & !f1HeadEntry.isStraddle)
    val straddleComplete = (icacheRespFire & f2HeadMeta.isStraddle) | (f1ItlbBypass & f1HeadEntry.isStraddle)

    val flbPushEntry = Wire(new FetchLineEntry(parameter))
    val pushMeta     = Wire(new FetchMeta(parameter))
    pushMeta :<= icacheRespFire.?(f2HeadMeta, f1HeadEntry)
    flbPushEntry.data         := icacheRespFire.?(icache.io.resp.bits.data, 0.B(128))
    flbPushEntry.busErr       := icacheRespFire.?(icache.io.resp.bits.busError, false.B)
    flbPushEntry.itlbFault     := icacheRespFire.?(false.B, true.B)
    flbPushEntry.faultCause    := pushMeta.faultCause
    flbPushEntry.faultGaddr    := pushMeta.faultGaddr
    flbPushEntry.faultImplicit := pushMeta.faultImplicit
    flbPushEntry.linePa       := pushMeta.linePa
    flbPushEntry.curPc        := pushMeta.startPc
    flbPushEntry.curHalf      := (0.B(1) ## pushMeta.startPc.asBits.bits(3, 1)).asUInt
    flbPushEntry.ftqPtr       := pushMeta.ftqPtr
    flbPushEntry.predTaken    := pushMeta.predTaken
    flbPushEntry.predTarget   := pushMeta.predTarget
    flbPushEntry.predOffset   := pushMeta.predOffset
    flbPushEntry.predGhr      := pushMeta.predGhr
    flbPushEntry.priorNT      := pushMeta.priorNT
    flbPushEntry.predRasTos   := pushMeta.predRasTos
    flbPushEntry.predRasCount := pushMeta.predRasCount

    val straddleForHead   = flbHasWork & (headFtqP === pushMeta.ftqPtr)
    val straddleForNext   = flbHasNext & (nextFtqP === pushMeta.ftqPtr)
    val straddleForThird  = (flbCount >= 3.U(3)) & (flb(flbHeadPlus2).ftqPtr === pushMeta.ftqPtr)
    val straddleForFourth = (flbCount === 4.U(3)) & (flb(flbHeadPlus3).ftqPtr === pushMeta.ftqPtr)
    val straddleKeep = (straddleForHead & !flbPopAny) | (straddleForNext & !flbPop2) |
      straddleForThird | straddleForFourth

    val nextFtqFetchPtr         = (ftqFetchPtr + 1.U(ftqPtrB)).asBits.bits(ftqPtrB - 1, 0).asUInt
    val bruNextFtqPtr           = (squashFtqPtr + 1.U(ftqPtrB)).asBits.bits(ftqPtrB - 1, 0).asUInt
    val feNextFtqPtr            = (feSquashFtqReg + 1.U(ftqPtrB)).asBits.bits(ftqPtrB - 1, 0).asUInt
    val straddleUnblockNextFtqP = (straddleUnblockFtqReg + 1.U(ftqPtrB)).asBits.bits(ftqPtrB - 1, 0).asUInt
    val alignBits               = if parameter.enableC then 1 else 2

    val f0NeedProactive   = parameter.enableC.B & respOk & f0Entry.predTaken &
      (f0Entry.predOffset === 14.U(4))
    val itlbNeedProactive = parameter.enableC.B & !itlbWaitIsStraddle & respOk &
      itlbWaitEntry.predTaken & (itlbWaitEntry.predOffset === 14.U(4))

    // F4 -> 8-entry compacting Decoded Uop FIFO updates.
    val popCnt4       = io.dispFire.?((0.B(1) ## outDispCount.asBits).asUInt, 0.U(4))
    val remain        = (fifoCount - popCnt4).asBits.bits(3, 0).asUInt
    val pushCnt4      = preDecReady.?(preDecCount4, 0.U(4))
    val nextFifoCount = (remain + pushCnt4).asBits.bits(3, 0).asUInt

    def pickF4(idx: Referable[UInt])(using Block): Referable[DecodedUop] =
      val b  = idx.asBits
      val lo = b.bit(0).?(f4Uops(1), f4Uops(0))
      val hi = b.bit(0).?(f4Uops(3), f4Uops(2))
      b.bit(1).?(hi, lo)

    when(!redirect) {
      fifoCount := nextFifoCount
    }
    // Payload FFs update without redirect gating; redirect clears fifoCount to 0 so stale slots are never read.
    for k <- 0 until 8 do
      val inPush  = preDecReady & (k.U(4) >= remain) & (k.U(4) < nextFifoCount)
      val wrOff   = (k.U(4) - remain).asBits.bits(1, 0).asUInt
      val shifted = Wire(new DecodedUop(ftqPtrB))
      shifted :<= fifo(k)
      if k + 1 < 8 then when(outDispCount === 1.U(3)) { shifted :<= fifo(k + 1) }
      if k + 2 < 8 then when(outDispCount === 2.U(3)) { shifted :<= fifo(k + 2) }
      if k + 3 < 8 then when(outDispCount === 3.U(3)) { shifted :<= fifo(k + 3) }
      if k + 4 < 8 then when(outDispCount === 4.U(3)) { shifted :<= fifo(k + 4) }
      when(inPush) {
        fifo(k) :<= pickF4(wrOff)
      }.otherwise {
        when(io.dispFire) {
          fifo(k) :<= shifted
        }
      }

    // F3 -> F4 pre-decode pipeline register updates (redirect clears preDecValid only, keeping payload CEs fanout-free).
    when(preDecFire) { preDecValid := false.B }
    when(flbScanFire) {
      preDecValid := true.B
      preDecCount := outCount
    }
    when(flbScanPayloadEn) {
      for s <- 0 until 4 do preDecSlots(s) :<= outPreDec(s)
    }

    // Registered F3->F0 redirect and straddle-unblock latches.
    when(coreFlush | io.branchSquash) {
      feRedirectReg           := false.B
      straddleUnblockReg      := false.B
      fallbackStraddlePendReg := false.B
    }.otherwise {
      feRedirectReg := blockNeedsResteer
      when(blockNeedsResteer) {
        feRedirectTargetReg  := scanEndPc
        feSquashFtqReg       := headFtqP
        feRestoreGhrReg      := branchHistory(headEntry.predGhr, headEntry.priorNT, true.B)
        feRestoreRasTosReg   := headEntry.predRasTos
        feRestoreRasCountReg := headEntry.predRasCount
      }
      when(feRedirectReg) {
        straddleUnblockReg      := false.B
        fallbackStraddlePendReg := false.B
      }.otherwise {
        straddleUnblockReg := straddleUnblockComb
        when(straddleUnblockComb) {
          straddleUnblockFtqReg   := headFtqP
          fallbackStraddlePendReg := true.B
          fallbackStraddlePcReg   := headLineNext
          fallbackStraddleFtqReg  := headFtqP
        }
        when(launchF0 & doFallbackStraddleF0) {
          fallbackStraddlePendReg := false.B
        }
      }
    }

    // Pipeline control and state updates.
    when(coreFlush) {
      bpuPc           := io.trapFlush.?(io.trapTargetPc, io.sysFlush.?(io.sysNextPc, io.replayPc))
      strapBooted.foreach(_ := true.B)
      ftqFetchPtr     := 0.U(ftqPtrB)
      f0StraddleNext  := false.B
      itlbWait        := false.B
      f1Head          := 0.U(1)
      f1Tail          := 0.U(1)
      f1Count         := 0.U(2)
      f2Head          := 0.U(1)
      f2Tail          := 0.U(1)
      f2Count         := 0.U(2)
      flbHead         := 0.U(2)
      flbTail         := 0.U(2)
      flbCount        := 0.U(3)
      straddleHiValid := false.B
      preDecValid     := false.B
      fifoCount       := 0.U(4)
    }.otherwise {
      when(io.branchSquash) {
        bpuPc           := io.redirectPc
        ftqFetchPtr     := bruNextFtqPtr
        f0StraddleNext  := false.B
        itlbWait        := false.B
        f1Head          := 0.U(1)
        f1Tail          := 0.U(1)
        f1Count         := 0.U(2)
        f2Head          := 0.U(1)
        f2Tail          := 0.U(1)
        f2Count         := 0.U(2)
        flbHead         := 0.U(2)
        flbTail         := 0.U(2)
        flbCount        := 0.U(3)
        straddleHiValid := false.B
        preDecValid     := false.B
        fifoCount       := 0.U(4)
      }.otherwise {
        when(strapPending) {
          strapBooted.foreach(_ := true.B)
          io.resetVectorStrap.foreach { rv =>
            bpuPc := (rv.asBits.bits(63, alignBits) ## 0.B(alignBits)).asUInt
          }
        }.otherwise {
          when(feRedirectReg) {
            bpuPc := feRedirectTargetReg
          }.otherwise {
            when(bpu.io.overrideValid) {
              bpuPc := bpu.io.overridePc
            }.otherwise {
              when(bpu.io.reqFire) { bpuPc := bpu.io.fastNextPc }
            }
          }
        }

        when(feRedirectReg) {
          ftqFetchPtr     := feNextFtqPtr
          f0StraddleNext  := false.B
          itlbWait        := false.B
          f1Head          := 0.U(1)
          f1Tail          := 0.U(1)
          f1Count         := 0.U(2)
          f2Head          := 0.U(1)
          f2Tail          := 0.U(1)
          f2Count         := 0.U(2)
          flbHead         := 0.U(2)
          flbTail         := 0.U(2)
          flbCount        := 0.U(3)
          straddleHiValid := false.B
        }.otherwise {
          when(straddleUnblockReg) {
            ftqFetchPtr     := straddleUnblockNextFtqP
            f0StraddleNext  := false.B
            itlbWait        := false.B
            f1Head          := 0.U(1)
            f1Tail          := 0.U(1)
            f1Count         := 0.U(2)
            f2Head          := 0.U(1)
            f2Tail          := 0.U(1)
            f2Count         := 0.U(2)
            flbTail         := flbHeadNext
            flbCount        := 1.U(3)
            straddleHiValid := false.B
          }.otherwise {
            // ITLB translation tracking with proactive byte-14 straddle launch.
            when(itlbWait) {
              when(respReady) {
                itlbWait := false.B
                when(itlbNeedProactive) {
                  f0StraddleNext := true.B
                }.otherwise {
                  when(!itlbWaitIsStraddle | itlbWaitIsProactive) {
                    ftqFetchPtr := nextFtqFetchPtr
                  }
                }
              }
            }.otherwise {
              when(launchF0) {
                when(doProactiveStraddleF0) { f0StraddleNext := false.B }
                when(respReady) {
                  when(doNormalF0) {
                    when(f0NeedProactive) {
                      f0StraddleNext := true.B
                    }.otherwise {
                      ftqFetchPtr := nextFtqFetchPtr
                    }
                  }.otherwise {
                    when(doProactiveStraddleF0) { ftqFetchPtr := nextFtqFetchPtr }
                  }
                }.otherwise {
                  itlbWait            := true.B
                  itlbWaitIsStraddle  := doStraddleF0
                  itlbWaitIsProactive := doProactiveStraddleF0
                  itlbWaitPc          := f0LaunchPc
                  itlbWaitFtqPtr      := f0LaunchFtqPtr
                  itlbWaitEntry       :<= f0Entry
                }
              }
            }

            // Decoupled PA queue.
            when(f1Push) {
              f1Buf(f1Tail) :<= f0Meta
              f1Tail        := f1TailNext
            }
            when(f1Pop) {
              f1Head := f1HeadNext
            }
            when(f1Push & !f1Pop) { f1Count := (f1Count + 1.U(2)).asBits.bits(1, 0).asUInt }
            when(!f1Push & f1Pop) { f1Count := (f1Count - 1.U(2)).asBits.bits(1, 0).asUInt }

            // 2-entry in-flight L1I metadata queue.
            when(f2Push) {
              f2Buf(f2Tail) :<= f1HeadEntry
              f2Tail        := f2TailNext
            }
            when(f2Pop) {
              f2Head := f2HeadNext
            }
            when(f2Push & !f2Pop) { f2Count := (f2Count + 1.U(2)).asBits.bits(1, 0).asUInt }
            when(!f2Push & f2Pop) { f2Count := (f2Count - 1.U(2)).asBits.bits(1, 0).asUInt }

            // One-shot straddle carry buffer keyed by owning FTQ pointer.
            when(
              (flbPopAny & straddleHiValid & (straddleHiFtqPtr === headFtqP)) |
              (flbPop2 & straddleHiValid & (straddleHiFtqPtr === nextFtqP))
            ) {
              straddleHiValid := false.B
            }
            when(straddleComplete & straddleKeep) {
              straddleHiValid     := true.B
              straddleHiFtqPtr    := pushMeta.ftqPtr
              straddleHiHalf      := icacheRespFire.?(icache.io.resp.bits.data.bits(15, 0), 0.B(16))
              straddleHiBusErr    := icacheRespFire.?(icache.io.resp.bits.busError, false.B)
              straddleHiItlbFault := icacheRespFire.?(false.B, true.B)
              straddleHiCause     := icacheRespFire.?(0.U(6), f1HeadEntry.faultCause)
              straddleHiGaddr     := icacheRespFire.?(0.U(64), f1HeadEntry.faultGaddr)
              straddleHiImplicit  := !icacheRespFire & f1HeadEntry.faultImplicit
              straddleHiPa        := icacheRespFire.?(f2HeadMeta.linePa, f1HeadEntry.linePa)
            }

            // A second-line prediction can consume two lines while a younger response arrives.
            when(flbPush) {
              flb(flbTail) :<= flbPushEntry
              flbTail      := flbTailNext
            }
            when(flbPop2) {
              flbHead := flbHeadPlus2
            }
            when(flbPop1) {
              flbHead := flbHeadNext
              when(!headEntry.itlbFault & !anyFault & !nextEntry.itlbFault & canSpliceNext & (scanIdx(4) > 8.U(4))) {
                flb(flbHeadNext).curHalf := (scanIdx(4) - 8.U(4)).asBits.bits(3, 0).asUInt
                flb(flbHeadNext).curPc   := scanPc(4)
              }
            }
            when(flbAdvance) {
              flb(flbHead).curHalf := scanIdx(4)
              flb(flbHead).curPc   := scanPc(4)
            }

            val flbInc  = (flbCount + 1.U(3)).asBits.bits(2, 0).asUInt
            val flbDec  = (flbCount - 1.U(3)).asBits.bits(2, 0).asUInt
            val flbDec2 = (flbCount - 2.U(3)).asBits.bits(2, 0).asUInt
            when(flbPop2) {
              flbCount := flbPush.?(flbDec, flbDec2)
            }.otherwise {
              when(flbPush & !flbPop1) { flbCount := flbInc }
              when(!flbPush & flbPop1) { flbCount := flbDec }
            }
          }
        }
      }
    }

    io.fbValid := fifoCount =/= 0.U(4)
    io.fbCount := outDispCount
    for s <- 0 until 4 do
      io.fbUops(s)       :<= fifo(s)
      io.fbUops(s).valid := outKeep(s)
    io.axiIdle := icache.io.axiIdle & !itlbWait
    io.busy := bpu.io.respValid | (fifoCount =/= 0.U(4)) | preDecValid | flbHasWork | f1HasEntry | f2HasEntry |
      itlbWait | icache.io.busy | f0StraddleNext | straddleHiValid | feRedirectReg | straddleUnblockReg |
      fallbackStraddlePendReg

    DitDahA3Formal.safety(parameter):
      DitDahA3Formal.assertActive(!(sameBlock & store(0) & store(1)), "ftq_single_write_per_block")
      DitDahA3Formal.assertActive(!bpu.io.respValid | ftq.io.enqFire, "prediction_has_reserved_slot")
      DitDahA3Formal.assertActive(!(bpu.io.overrideValid & bpu.io.reqFire), "override_discards_lookup")
      DitDahA3Formal.assertActive(!f1Push | f1CanPush, "translation_has_queue_space")
      DitDahA3Formal.assertActive(!f2Push | (f1HasEntry & f1Pop & !f1HeadEntry.itlbFault), "registered_fetch")
      for s <- 0 until 4 do
        def count(flags: Seq[Referable[Bool]])(using Block): Referable[UInt] =
          flags.take(s + 1).map(b => (0.B(2) ## b.asBits).asUInt)
            .reduce((a, b) => (a + b).asBits.bits(2, 0).asUInt)
        val fits = (count(outIsBr) <= branchLimit.U(3)) & (count(outIsMdu) <= 2.U(3))
        DitDahA3Formal.assertActive(io.fbUops(s).valid === (outHas(s) & fits), s"dispatch_prefix_$s")
      // Unbounded RVC cross-page/cross-line straddling invariants.
      for s <- 0 until 4 do
        val scanLive = flbScanFire & !headEntry.itlbFault & scanOk(s)
        val pcS      = scanPc(s)
        val pcPlus2  = (pcS + 2.U(64)).asBits.bits(63, 0).asUInt
        val hiStrFlt = scanLive & scanIsStraddle(s) & !scanLoFault(s) & scanHiFault(s)
        val expCause = hiItlbFault8.?(hiFaultCause8, DitDahA3Op.CauseInsnAccessFault.U(6))
        val expGaddr = hiItlbFault8.?(hiFaultGaddr8, 0.U(64))
        val expImpl  = hiItlbFault8 & hiFaultImplicit8
        val youngerDead =
          if s == 3 then true.B
          else ((s + 1) until 4).map[Referable[Bool]](k => !outPreDec(k).valid).reduce(_ & _)
        DitDahA3Formal.assertActive(
          !hiStrFlt | (
            outPreDec(s).slotFault & (outPreDec(s).pc === pcS) & (outPreDec(s).slotTval === pcPlus2) &
            (outPreDec(s).slotCause === expCause) & (outPreDec(s).slotGaddr === expGaddr) &
            (outPreDec(s).slotImplicit === expImpl) & youngerDead
          ),
          s"fe_rvc_straddle_hi_fault_metadata_$s"
        )
        DitDahA3Formal.assertActive(
          !(scanLive & scanLoFault(s)) | (
            outPreDec(s).slotFault & (outPreDec(s).slotTval === pcS) &
            (outPreDec(s).slotCause === DitDahA3Op.CauseInsnAccessFault.U(6)) &
            (outPreDec(s).slotGaddr === 0.U(64)) & !outPreDec(s).slotImplicit
          ),
          s"fe_rvc_p0_fault_priority_$s"
        )
        DitDahA3Formal.assertActive(
          !(scanLive & scanByte14(s) & !scanIs32(s) & !scanLoFault(s)) | !outPreDec(s).slotFault,
          s"fe_rvc_16b_byte14_no_hi_fault_leak_$s"
        )
        val xpageHiStrFlt = hiStrFlt & (pcS.asBits.bits(11, 0) === 0xffe.B(12))
        DitDahA3Formal.assertActive(
          !xpageHiStrFlt | (
            outPreDec(s).slotFault & (outPreDec(s).pc === pcS) &
            (outPreDec(s).slotTval === pcPlus2) & (outPreDec(s).slotTval.asBits.bits(11, 0) === 0.B(12))
          ),
          s"fe_rvc_xpage_straddle_tval_pc_plus_2_$s"
        )
        val psS       = preDecSlots(s)
        val f4PcPlus2 = (psS.pc + 2.U(64)).asBits.bits(63, 0).asUInt
        val f4XpageHi = preDecValid & psS.valid & psS.slotFault & psS.is32 &
          (psS.pc.asBits.bits(11, 0) === 0xffe.B(12)) & (psS.slotTval === f4PcPlus2)
        DitDahA3Formal.assertActive(
          !f4XpageHi | (
            f4Uops(s).valid & f4Uops(s).trap & !f4Uops(s).insnLen2 &
            (f4Uops(s).pc === psS.pc) & (f4Uops(s).trapTval === f4PcPlus2) &
            (f4Uops(s).trapCause === psS.slotCause)
          ),
          s"fe_rvc_xpage_f4_tval_pc_plus_2_$s"
        )
      for s <- 0 until 3 do
        val pairLive = flbScanFire & !headEntry.itlbFault & outPreDec(s).valid & outPreDec(s + 1).valid
        val nextExp  = (outPreDec(s).pc + outPreDec(s).is32.?(4.U(64), 2.U(64))).asBits.bits(63, 0).asUInt
        DitDahA3Formal.assertActive(!pairLive | (outPreDec(s + 1).pc === nextExp), s"fe_rvc_scan_pc_monotonic_$s")
      val prevAnyRedirect   = RegInit(false.B)
      val prevCoreOrBrRedir = RegInit(false.B)
      val prevPopFaultNext  = RegInit(false.B)
      val prevNextCurPc     = RegInit(0.U(64))
      prevAnyRedirect   := redirect | feRedirectReg | straddleUnblockReg
      prevCoreOrBrRedir := redirect
      prevPopFaultNext  := !redirect & !feRedirectReg & !straddleUnblockReg & flbPop1 & flbHasNext & (anyFault | nextEntry.itlbFault)
      prevNextCurPc     := nextEntry.curPc
      DitDahA3Formal.assertActive(
        !prevAnyRedirect | (!straddleHiValid & !f0StraddleNext & !itlbWait & (f1Count === 0.U(2)) & (f2Count === 0.U(2))),
        "fe_rvc_flush_clears_straddle_state"
      )
      DitDahA3Formal.assertActive(
        !prevCoreOrBrRedir | (!fallbackStraddlePendReg & !straddleUnblockReg),
        "fe_rvc_redirect_clears_fallback_straddle"
      )
      DitDahA3Formal.assertActive(flbCount <= 4.U(3), "fe_flb_count_bounded")
      DitDahA3Formal.assertActive(
        (flbTail - flbHead).asBits.bits(1, 0) === flbCount.asBits.bits(1, 0),
        "fe_flb_ptr_consistent"
      )
      DitDahA3Formal.assertActive(f1Count <= 2.U(2), "fe_f1_count_bounded")
      DitDahA3Formal.assertActive((f1Tail - f1Head).asBits.bit(0) === f1Count.asBits.bit(0), "fe_f1_ptr_consistent")
      DitDahA3Formal.assertActive(!itlbWait | (f1Count < 2.U(2)), "fe_itlb_wait_has_f1_space")
      DitDahA3Formal.assertActive(f2Count <= 2.U(2), "fe_f2_count_bounded")
      DitDahA3Formal.assertActive((f2Tail - f2Head).asBits.bit(0) === f2Count.asBits.bit(0), "fe_f2_ptr_consistent")
      DitDahA3Formal.assertActive(
        !prevPopFaultNext | (flb(flbHead).curPc === prevNextCurPc),
        "fe_rvc_no_mutate_faulting_next"
      )
      DitDahA3Formal.assertActive(!(f0Complete & !respLinePmpOk) | f0Meta.uncached, "fe_pmp_line_boundary_uncached")
      DitDahA3Formal.assertActive(!(f1ReqFire & f1HeadEntry.isIo) | f1IoNonSpecOk, "fe_pbmt_io_non_speculative")

    DitDahA3Formal.cover(parameter):
      DitDahA3Formal.coverActive(f1Push, "cov_fe_f1_push")
      DitDahA3Formal.coverActive(f2Push, "cov_fe_f2_push")
      DitDahA3Formal.coverActive(io.fbValid, "cov_fe_dispatch_valid")
      DitDahA3Formal.coverActive(flbScanFire & !headEntry.itlbFault & scanOk(0) & scanIsStraddle(0) & !scanLoFault(0) & scanHiFault(0), "cov_fe_rvc_straddle_hi_fault")
      DitDahA3Formal.coverActive(flbScanFire & !headEntry.itlbFault & scanOk(0) & scanByte14(0) & !scanIs32(0) & hiItlbFault8, "cov_fe_rvc_16b_byte14_ignore_hi_fault")
      val scanPc0Plus2 = (scanPc(0) + 2.U(64)).asBits.bits(63, 0).asUInt
      DitDahA3Formal.coverActive(
        flbScanFire & !headEntry.itlbFault & scanOk(0) & scanIsStraddle(0) & !scanLoFault(0) & scanHiFault(0) &
          (scanPc(0).asBits.bits(11, 0) === 0xffe.B(12)) & (outPreDec(0).slotTval === scanPc0Plus2),
        "cov_fe_rvc_xpage_straddle_mtval_pc_plus_2"
      )
      val f4Pc0Plus2 = (preDecSlots(0).pc + 2.U(64)).asBits.bits(63, 0).asUInt
      DitDahA3Formal.coverActive(
        preDecValid & preDecSlots(0).valid & preDecSlots(0).slotFault & preDecSlots(0).is32 &
          (preDecSlots(0).pc.asBits.bits(11, 0) === 0xffe.B(12)) & (f4Uops(0).trapTval === f4Pc0Plus2),
        "cov_fe_rvc_xpage_f4_tval_pc_plus_2"
      )
