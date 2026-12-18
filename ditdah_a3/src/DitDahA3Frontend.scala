// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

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
  val bruFtqPtr      = Flipped(UInt(parameter.ftqPtrBits))
  val bruFire        = Flipped(Bool())
  val bruTrap        = Flipped(Bool())
  val bruPc          = Flipped(UInt(64))
  val bruTaken       = Flipped(Bool())
  val bruTargetPc    = Flipped(UInt(64))
  val bruIsCond      = Flipped(Bool())
  val bruIsCall      = Flipped(Bool())
  val bruIsRet       = Flipped(Bool())
  val bruInsnLen2    = Flipped(Bool())
  val bruMispred     = Flipped(Bool())
  val ftqCommitValid = Flipped(Bool())
  val dispFire       = Flipped(Bool())

  val privilege   = Flipped(UInt(2))
  val virtualMode = Flipped(Bool())
  val fpEnabled   = Flipped(Bool())
  val csrFrm      = Flipped(UInt(3))
  val pmpState    = Option.when(parameter.pmpEntries > 0)(Flipped(new PmpState(parameter)))

  val ifuArReady = Flipped(Bool())
  val ifuArValid = Aligned(Bool())
  val ifuArAddr  = Aligned(UInt(parameter.physicalAddressBits))
  val ifuRFire   = Flipped(Bool())
  val ifuRData   = Flipped(Bits(128))
  val ifuRResp   = Flipped(Bits(2))

  val fbValid = Aligned(Bool())
  val fbCount = Aligned(UInt(3))
  val fbUops  = Aligned(Vec(4, new DecodedUop(parameter.ftqPtrBits)))
  val busy    = Aligned(Bool())

@generator
object DitDahA3Frontend extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3FrontendIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3Frontend"

  private def execCheck(
    parameter: DitDahA3Parameter,
    pmpState: Option[Referable[PmpState]],
    privilege: Referable[UInt],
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
    val regionOk = if hits.isEmpty then false.B else hits.reduce(_ | _)
    val pmpSize  = (byteLen === 4.U(64)).?(2.U(3), 1.U(3))
    val pmpOk    = DitDahA3Pmp.checkAllowed(
      parameter, pmpState, addr, pmpSize, write = false.B, fetch = true.B, atomic = false.B, privilege = privilege
    )
    regionOk & pmpOk

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3FrontendIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val ftqIdxB = parameter.ftqIdxBits
    val ftqPtrB = parameter.ftqPtrBits
    val paB     = parameter.physicalAddressBits

    val bpu = DitDahA3Bpu.instantiate(parameter)
    val ftq = DitDahA3Ftq.instantiate(parameter)
    bpu.io.clock := io.clock
    bpu.io.reset := io.reset
    ftq.io.clock := io.clock
    ftq.io.reset := io.reset

    val coreFlush = io.trapFlush | io.sysFlush | io.replayFlush
    val redirect  = coreFlush | io.branchSquash

    val bpuPc         = RegInit(parameter.resetVector.U(64))
    val ftqFetchPtr   = RegInit(0.U(ftqPtrB))
    val ifuArPending  = RegInit(false.B)
    val ifuArAddrReg  = RegInit(0.U(paB))
    val fetchInFlight = RegInit(false.B)
    val fetchDiscard  = RegInit(false.B)
    val fetchReqFtqP  = RegInit(0.U(ftqPtrB))
    val fetchReqPc    = RegInit(0.U(64))
    val fetchPredTkn  = RegInit(false.B)
    val fetchPredTgt  = RegInit(0.U(64))
    val fetchPredOff  = RegInit(0.U(4))
    val fetchPredGhr  = RegInit(0.U(parameter.ghrBits))
    val fetchPredRTos = RegInit(0.U(parameter.rasIdxBits))
    val fetchPredRCnt = RegInit(0.U(parameter.rasIdxBits + 1))

    val carryValid = RegInit(false.B)
    val carryHalf  = RegInit(0.U(16))
    val carryFault = RegInit(false.B)

    val fbValid = RegInit(false.B)
    val fbCount = RegInit(0.U(3))
    val fbUops  = Reg(Vec(4, new DecodedUop(ftqPtrB)))

    val feRedirect   = Wire(Bool())
    val feRedirectPc = Wire(UInt(64))
    val feSquashFtqP = Wire(UInt(ftqPtrB))

    // BPU prediction and FTQ enqueue.
    val bpuReqValid = !redirect & !feRedirect & ftq.io.canEnq
    bpu.io.reqValid := bpuReqValid
    bpu.io.reqPc    := bpuPc
    bpu.io.specFire := ftq.io.enqFire

    val bpuNextLine = ((bpuPc.asBits.bits(63, 4).asUInt + 1.U(60)).asBits.bits(59, 0) ## 0.B(4)).asUInt
    val bpuNextPc   = bpu.io.respTaken.?(bpu.io.respTarget, bpuNextLine)

    ftq.io.enqValid              := bpuReqValid
    ftq.io.enqEntry.startPc      := bpuPc
    ftq.io.enqEntry.predTaken    := bpu.io.respTaken
    ftq.io.enqEntry.predTarget   := bpu.io.respTarget
    ftq.io.enqEntry.predOffset   := bpu.io.respOffset
    ftq.io.enqEntry.predGhr      := bpu.io.respGhr
    ftq.io.enqEntry.predRasTos   := bpu.io.respRasTos
    ftq.io.enqEntry.predRasCount := bpu.io.respRasCount

    ftq.io.fetchIdx     := ftqFetchPtr.asBits.bits(ftqIdxB - 1, 0).asUInt
    ftq.io.bruIdx       := io.bruFtqPtr.asBits.bits(ftqIdxB - 1, 0).asUInt
    ftq.io.commitValid  := io.ftqCommitValid
    ftq.io.branchSquash := io.branchSquash | feRedirect
    ftq.io.squashFtqPtr := io.branchSquash.?(io.bruFtqPtr, feSquashFtqP)
    ftq.io.trapFlush    := coreFlush

    // BPU training and recovery on BRU resolution.
    bpu.io.updValid           := io.bruFire & !io.bruTrap
    bpu.io.updPc              := io.bruPc
    bpu.io.updTaken           := io.bruTaken
    bpu.io.updTarget          := io.bruTargetPc
    bpu.io.updIsCond          := io.bruIsCond
    bpu.io.updIsCall          := io.bruIsCall
    bpu.io.updIsRet           := io.bruIsRet
    bpu.io.updInsnLen2        := io.bruInsnLen2
    bpu.io.updMispred         := io.bruMispred
    bpu.io.updRestoreGhr      := ftq.io.bruEntry.predGhr
    bpu.io.updRestoreRasTos   := ftq.io.bruEntry.predRasTos
    bpu.io.updRestoreRasCount := ftq.io.bruEntry.predRasCount
    bpu.io.feRestore          := feRedirect & !io.branchSquash & !coreFlush
    bpu.io.feRestoreGhr       := fetchPredGhr
    bpu.io.feRestoreRasTos    := fetchPredRTos
    bpu.io.feRestoreRasCount  := fetchPredRCnt
    bpu.io.flush              := coreFlush

    // 4-wide mixed RV64C/RV64I fetch scanner + 16B straddle completion + BTB check.
    val rHalves = Seq.tabulate(8)(k => io.ifuRData.bits(k * 16 + 15, k * 16))
    val rBusErr = io.ifuRResp =/= 0.B(2)

    def pickHalf(idx: Referable[UInt])(using Block): Referable[Bits] =
      val h = Wire(Bits(16))
      h := rHalves(0)
      for k <- 1 until 8 do
        when(idx === k.U(4)) { h := rHalves(k) }
      h

    val startHalf          = (0.B(1) ## fetchReqPc.asBits.bits(3, 1)).asUInt
    val straddleExecOk0    = execCheck(parameter, io.pmpState, io.privilege, fetchReqPc, 2.U(64))
    val straddleHiOk       = execCheck(parameter, io.pmpState, io.privilege, (fetchReqPc + 2.U(64)).asBits.bits(63, 0).asUInt, 2.U(64))
    val rawSlot0Straddle   = !carryValid & (startHalf === 7.U(4)) &
      ((!parameter.enableC).B | (rHalves(7).bits(1, 0) === 3.B(2)))
    val slot0StraddleFault = rawSlot0Straddle & (rBusErr | !straddleExecOk0 | !straddleHiOk)
    val slot0Straddle      = rawSlot0Straddle & !slot0StraddleFault

    val straddleRaw32 = (rHalves(0) ## carryHalf.asBits).asUInt
    val straddleDec   = DitDahA3Decode.decode(
      parameter, true.B, fetchReqPc, straddleRaw32, carryFault | rBusErr | !straddleHiOk,
      io.privilege, io.virtualMode, io.fpEnabled, io.csrFrm,
      Some(straddleRaw32), Some(false.B)
    )
    val straddlePredHit  = straddleDec.isBranch & fetchPredTkn & (fetchReqPc.asBits.bits(3, 0).asUInt === fetchPredOff)
    val straddleFaultUop = Wire(new DecodedUop(ftqPtrB))
    straddleFaultUop :<= DitDahA3Decode.decode(
      parameter, true.B, fetchReqPc, 0.U(32), true.B,
      io.privilege, io.virtualMode, io.fpEnabled, io.csrFrm,
      None, Some(false.B)
    )
    straddleFaultUop.ftqPtr := fetchReqFtqP
    straddleFaultUop.ftqEnd := true.B

    val scanIdx     = new Array[Referable[UInt]](5)
    val scanPc      = new Array[Referable[UInt]](5)
    val scanUops    = new Array[Referable[DecodedUop]](4)
    val scanOk      = new Array[Referable[Bool]](4)
    val scanPredHit = new Array[Referable[Bool]](4)
    scanIdx(0) = startHalf
    scanPc(0)  = fetchReqPc

    var alive: Referable[Bool] = true.B
    var seenBr: Referable[Bool] = false.B
    var seenMdu: Referable[UInt] = 0.U(3)
    for s <- 0 until 4 do
      val idx      = scanIdx(s)
      val pcS      = scanPc(s)
      val lo16     = pickHalf(idx)
      val hi16     = pickHalf((idx + 1.U(4)).asBits.bits(3, 0).asUInt)
      val inLine   = idx < 8.U(4)
      val is32     = (!parameter.enableC).B | (lo16.bits(1, 0) === 3.B(2))
      val fitsLine = is32.?(idx < 7.U(4), inLine)

      val raw32   = (hi16 ## lo16).asUInt
      val raw16   = (0.B(16) ## lo16).asUInt
      val exp16   = DitDahA3Compressed.expand(lo16.asUInt, parameter.enableZcb, parameter.enableD).asUInt
      val decInsn = is32.?(raw32, exp16)
      val repInsn = is32.?(raw32, raw16)
      val execLo  = execCheck(parameter, io.pmpState, io.privilege, pcS, 2.U(64))
      val execHi  = execCheck(parameter, io.pmpState, io.privilege, (pcS + 2.U(64)).asBits.bits(63, 0).asUInt, 2.U(64))
      val execOk  = is32.?(execLo & execHi, execLo)
      val rawDec  = DitDahA3Decode.decode(
        parameter, alive & fitsLine, pcS, decInsn, rBusErr | !execOk,
        io.privilege, io.virtualMode, io.fpEnabled, io.csrFrm,
        Some(repInsn), Some(!is32)
      )

      val isMduS   = rawDec.valid & (rawDec.execUnit === DitDahA3Op.UnitMdu.U(3))
      val secondBr = seenBr & rawDec.valid & rawDec.isBranch
      val thirdMdu = (seenMdu >= 2.U(3)) & isMduS
      val keepSlot = alive & fitsLine & !secondBr & !thirdMdu
      val predHit  = keepSlot & rawDec.isBranch & fetchPredTkn & (pcS.asBits.bits(3, 0).asUInt === fetchPredOff)

      val u = Wire(new DecodedUop(ftqPtrB))
      u :<= rawDec
      u.valid      := keepSlot
      u.predTaken  := predHit
      u.predTarget := predHit.?(fetchPredTgt, 0.U(64))
      u.ftqPtr     := fetchReqFtqP
      u.ftqEnd     := false.B
      scanUops(s)    = u
      scanOk(s)      = keepSlot
      scanPredHit(s) = predHit

      val halfStep = is32.?(2.U(4), 1.U(4))
      val byteStep = is32.?(4.U(64), 2.U(64))
      scanIdx(s + 1) = keepSlot.?((idx + halfStep).asBits.bits(3, 0).asUInt, idx)
      scanPc(s + 1)  = keepSlot.?((pcS + byteStep).asBits.bits(63, 0).asUInt, pcS)
      seenBr  = seenBr | (keepSlot & rawDec.isBranch)
      seenMdu = (seenMdu + (keepSlot & isMduS).?(1.U(3), 0.U(3))).asBits.bits(2, 0).asUInt
      alive   = keepSlot & !predHit

    val scanCount = Wire(UInt(3))
    scanCount := 0.U(3)
    when(scanOk(0)) { scanCount := 1.U(3) }
    when(scanOk(1)) { scanCount := 2.U(3) }
    when(scanOk(2)) { scanCount := 3.U(3) }
    when(scanOk(3)) { scanCount := 4.U(3) }

    val scanAnyPredHit = scanPredHit.reduce(_ | _)
    val scanEndPc      = scanAnyPredHit.?(fetchPredTgt, scanPc(4))

    val straddleUop = Wire(new DecodedUop(ftqPtrB))
    straddleUop :<= straddleDec
    straddleUop.valid      := true.B
    straddleUop.predTaken  := straddlePredHit
    straddleUop.predTarget := straddlePredHit.?(fetchPredTgt, 0.U(64))
    straddleUop.ftqPtr     := fetchReqFtqP
    straddleUop.ftqEnd     := true.B
    val straddleEndPc      = straddlePredHit.?(fetchPredTgt, (fetchReqPc + 4.U(64)).asBits.bits(63, 0).asUInt)

    val zeroUop = DitDahA3Decode.decode(
      parameter, false.B, 0.U(64), 0.U(32), false.B,
      io.privilege, io.virtualMode, io.fpEnabled, io.csrFrm
    )
    val finalCount = (carryValid | slot0StraddleFault).?(1.U(3), scanCount)
    val finalEndPc = carryValid.?(straddleEndPc, slot0StraddleFault.?((fetchReqPc + 4.U(64)).asBits.bits(63, 0).asUInt, scanEndPc))
    val finalUops  = Seq.tabulate(4) { s =>
      val u = Wire(new DecodedUop(ftqPtrB))
      if s == 0 then
        u :<= carryValid.?(straddleUop, slot0StraddleFault.?(straddleFaultUop, scanOk(0).?(scanUops(0), zeroUop)))
      else
        u :<= (carryValid | slot0StraddleFault).?(zeroUop, scanOk(s).?(scanUops(s), zeroUop))
      u.ftqEnd := (finalCount === (s + 1).U(3))
      u
    }

    val fetchLineNext     = ((fetchReqPc.asBits.bits(63, 4).asUInt + 1.U(60)).asBits.bits(59, 0) ## 0.B(4)).asUInt
    val predNextBlockPc   = fetchPredTkn.?(fetchPredTgt, fetchLineNext)
    val beatCompletesBlk  = io.ifuRFire & !fetchDiscard & !redirect & !slot0Straddle
    val blockNeedsResteer = beatCompletesBlk & (finalEndPc =/= predNextBlockPc)

    val ftqHasWork    = ftqFetchPtr =/= ftq.io.enqPtr
    val ftqStartPc    = ftq.io.fetchEntry.startPc
    val ftqExecOk     = execCheck(parameter, io.pmpState, io.privilege, ftqStartPc, 2.U(64))
    val fetchFaultUop = Wire(new DecodedUop(ftqPtrB))
    fetchFaultUop :<= DitDahA3Decode.decode(
      parameter, true.B, ftqStartPc, 0.U(32), true.B,
      io.privilege, io.virtualMode, io.fpEnabled, io.csrFrm,
      None, Some(false.B)
    )
    fetchFaultUop.ftqPtr := ftqFetchPtr
    fetchFaultUop.ftqEnd := true.B

    feRedirect   := blockNeedsResteer
    feRedirectPc := finalEndPc
    feSquashFtqP := fetchReqFtqP

    val nextFtqFetchPtr = (ftqFetchPtr + 1.U(ftqPtrB)).asBits.bits(ftqPtrB - 1, 0).asUInt
    val bruNextFtqPtr   = (io.bruFtqPtr + 1.U(ftqPtrB)).asBits.bits(ftqPtrB - 1, 0).asUInt
    val ifuArFire       = ifuArPending & io.ifuArReady

    when(io.dispFire) { fbValid := false.B }

    when(ifuArFire) {
      ifuArPending  := false.B
      fetchInFlight := true.B
    }

    when(io.ifuRFire) {
      fetchInFlight := false.B
      fetchDiscard  := false.B
      when(!fetchDiscard & !redirect) {
        when(slot0Straddle) {
          carryValid   := true.B
          carryHalf    := rHalves(7).asUInt
          carryFault   := rBusErr | !straddleExecOk0
          ifuArPending := true.B
          ifuArAddrReg := fetchLineNext.asBits.bits(paB - 1, 0).asUInt
        }.otherwise {
          carryValid  := false.B
          fbValid     := true.B
          fbCount     := finalCount
          for s <- 0 until 4 do fbUops(s) :<= finalUops(s)
          ftqFetchPtr := nextFtqFetchPtr
        }
      }
    }

    when(coreFlush) {
      bpuPc       := io.trapFlush.?(io.trapTargetPc, io.sysFlush.?(io.sysNextPc, io.replayPc))
      ftqFetchPtr := 0.U(ftqPtrB)
      carryValid  := false.B
      fbValid     := false.B
      when(ifuArPending | (fetchInFlight & !io.ifuRFire)) { fetchDiscard := true.B }
    }.otherwise {
      when(io.branchSquash) {
        bpuPc       := io.redirectPc
        ftqFetchPtr := bruNextFtqPtr
        carryValid  := false.B
        fbValid     := false.B
        when(ifuArPending | (fetchInFlight & !io.ifuRFire)) { fetchDiscard := true.B }
      }.otherwise {
        when(feRedirect) {
          bpuPc := feRedirectPc
        }.otherwise {
          when(ftq.io.enqFire) { bpuPc := bpuNextPc }
        }
        when(!ifuArPending & !fetchInFlight & !carryValid & (!fbValid | io.dispFire) & ftqHasWork) {
          when(ftqExecOk) {
            ifuArPending  := true.B
            ifuArAddrReg  := (ftqStartPc.asBits.bits(paB - 1, 4) ## 0.B(4)).asUInt
            fetchReqFtqP  := ftqFetchPtr
            fetchReqPc    := ftqStartPc
            fetchPredTkn  := ftq.io.fetchEntry.predTaken
            fetchPredTgt  := ftq.io.fetchEntry.predTarget
            fetchPredOff  := ftq.io.fetchEntry.predOffset
            fetchPredGhr  := ftq.io.fetchEntry.predGhr
            fetchPredRTos := ftq.io.fetchEntry.predRasTos
            fetchPredRCnt := ftq.io.fetchEntry.predRasCount
            fetchDiscard  := false.B
          }.otherwise {
            fbValid     := true.B
            fbCount     := 1.U(3)
            fbUops(0)   :<= fetchFaultUop
            fbUops(1)   :<= zeroUop
            fbUops(2)   :<= zeroUop
            fbUops(3)   :<= zeroUop
            ftqFetchPtr := nextFtqFetchPtr
          }
        }
      }
    }

    io.ifuArValid := ifuArPending
    io.ifuArAddr  := ifuArAddrReg
    io.fbValid    := fbValid
    io.fbCount    := fbCount
    for s <- 0 until 4 do io.fbUops(s) :<= fbUops(s)
    io.busy := fbValid | fetchInFlight | ifuArPending | carryValid
