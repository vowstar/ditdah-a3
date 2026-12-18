// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

class DitDahA3PowerCtrlIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock          = Flipped(Clock())
  val alwaysOnClock  = Flipped(Clock())
  val reset          = Flipped(Reset())
  val qchannel       = Aligned(new PowerQChannel)
  val allHartsSleep  = Flipped(Bool())
  val fabricIdle     = Flipped(Bool())
  val wakePending    = Flipped(Bool())
  val needL2Flush    = Flipped(Bool())
  val dftScanEnable  = Flipped(Bool())
  val dftClockBypass = Flipped(Bool())
  val dftResetBypass = Flipped(Bool())
  val dftMbistMode   = Flipped(Bool())
  val coreClockOut   = Aligned(Clock())
  val syscoReq       = Option.when(parameter.enableChiSysco)(Aligned(Bool()))
  val syscoAck       = Option.when(parameter.enableChiSysco)(Flipped(Bool()))

/** Four-phase Q-Channel low-power controller with quiesce, L2 flush, optional CHI SYSCOREQ/SYSCOACK,
  * DFT bypasses, and always-on clock muxing.
  */
@generator
object DitDahA3PowerCtrl
    extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3PowerCtrlIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3PowerCtrl"

  val QStopped      = 0
  val QRun          = 1
  val QRequest      = 2
  val QFlush        = 3
  val QDenied       = 4
  val QSyscoDisconn = 5
  val QSyscoConn    = 6

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3PowerCtrlIO]]
    given ClockScope = ClockScope.posedge(io.alwaysOnClock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val state = RegInit((if parameter.enableChiSysco then QSyscoConn else QRun).U(3))
    val syscoConnFromStop = Option.when(parameter.enableChiSysco)(RegInit(false.B))
    val canStop = io.allHartsSleep & io.fabricIdle & !io.wakePending
    val hartsSleepNoWake = io.allHartsSleep & !io.wakePending
    val qreqn = io.qchannel.qreqn
    val nextAfterFlush = (if parameter.enableChiSysco then QSyscoDisconn else QStopped).U(3)

    when(state === QRun.U(3)) {
      when(!qreqn) { state := QRequest.U(3) }
    }
    when(state === QRequest.U(3)) {
      when(qreqn) {
        state := QRun.U(3)
      }.otherwise {
        when(canStop) {
          state := io.needL2Flush.?(QFlush.U(3), nextAfterFlush)
        }.otherwise {
          state := QDenied.U(3)
        }
      }
    }
    when(state === QFlush.U(3)) {
      when(qreqn) {
        state := QRun.U(3)
      }.otherwise {
        when(!hartsSleepNoWake) {
          state := QDenied.U(3)
        }.otherwise {
          when(io.qchannel.l2FlushDone & canStop) { state := nextAfterFlush }
        }
      }
    }
    if parameter.enableChiSysco then
      val syscoAck = io.syscoAck.get
      val fromStop = syscoConnFromStop.get
      when(state === QSyscoDisconn.U(3)) {
        when(!syscoAck) {
          when(!qreqn & canStop) {
            state := QStopped.U(3)
          }.otherwise {
            fromStop := false.B
            state    := QSyscoConn.U(3)
          }
        }
      }
      when(state === QSyscoConn.U(3)) {
        when(syscoAck) {
          fromStop := false.B
          state    := QRun.U(3)
        }
      }
    when(state === QStopped.U(3)) {
      when(qreqn) {
        if parameter.enableChiSysco then
          syscoConnFromStop.get := true.B
          state := QSyscoConn.U(3)
        else
          state := QRun.U(3)
      }
    }
    when(state === QDenied.U(3)) {
      when(qreqn) { state := QRun.U(3) }
    }

    val isStopped      = state === QStopped.U(3)
    val isRequest      = state === QRequest.U(3)
    val isFlush        = state === QFlush.U(3)
    val isDenied       = state === QDenied.U(3)
    val isSyscoDisconn: Referable[Bool] = if parameter.enableChiSysco then state === QSyscoDisconn.U(3) else false.B
    val isSyscoConn: Referable[Bool]    = if parameter.enableChiSysco then state === QSyscoConn.U(3) else false.B
    val holdAcceptLow  = isStopped | (isSyscoConn & syscoConnFromStop.getOrElse(false.B))
    val bypassClockGate = io.dftClockBypass | io.dftScanEnable | io.dftMbistMode

    io.qchannel.qacceptn    := !holdAcceptLow
    io.qchannel.qdeny       := isDenied
    io.qchannel.qactive     := !canStop | isFlush | isSyscoConn
    io.qchannel.l2FlushReq  := isFlush
    io.qchannel.quiesceReq  := isRequest | isFlush | isSyscoDisconn | holdAcceptLow
    io.qchannel.clockGateEn := isStopped & !bypassClockGate
    io.syscoReq.foreach(_ := !isStopped & !isSyscoDisconn)

    // Static DFT-bypassable clock mux: selects alwaysOnClock when dftClockBypass is asserted.
    val clkMux = DitDahA3ClockMux.instantiate(DitDahA3ClockMuxParameter(invertClk0 = false))
    clkMux.io.clk0  := io.clock
    clkMux.io.clk1  := io.alwaysOnClock
    clkMux.io.sel   := io.dftClockBypass
    io.coreClockOut := clkMux.io.clkOut

    DitDahA3DebugFormal.powerCtrl(parameter, io, state, canStop, bypassClockGate)
