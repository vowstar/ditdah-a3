// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

class DitDahA3DmiBridgeIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock          = Flipped(Clock())
  val tck            = Flipped(Clock())
  val reset          = Flipped(Reset())
  val trstN          = Flipped(Bool())
  val upstream       = Flipped(new DmiPort)
  val downstream     = Aligned(new DmiPort)
  val dftClockBypass = Option.when(parameter.enableDftPins)(Flipped(Bool()))
  val dftResetBypass = Option.when(parameter.enableDftPins)(Flipped(Bool()))
  val wake           = Option.when(parameter.enablePowerCtrl)(Aligned(Bool()))

@generator
object DitDahA3DmiBridge
    extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3DmiBridgeIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3DmiBridge"

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3DmiBridgeIO]]
    val tckEff: Ref[Clock] =
      if parameter.enableDftPins then
        val m = DitDahA3ClockMux.instantiate(DitDahA3ClockMuxParameter(invertClk0 = false))
        m.io.clk0 := io.tck
        m.io.clk1 := io.clock
        m.io.sel  := io.dftClockBypass.get
        m.io.clkOut
      else io.tck
    val resetBypassBool = io.dftResetBypass.getOrElse(false.B)
    val tapResetIn = Wire(new DebugReset.Signal)
    tapResetIn.value := (io.reset.asBool | (!io.trstN & !resetBypassBool)).asReset
    val tapReset = DebugReset.release(tckEff, tapResetIn.value, io.dftResetBypass)

    val acknowledged    = Wire(Bool())
    val responsePayload = Wire(Bits(34))

    val (requestToggle, requestPayload) = ClockScope.posedge(tckEff) {
      val busyWire = Wire(Bool())
      val (toggle, payload, ackSync) = ResetScope.syncActiveHigh(io.reset) {
        val toggleR  = RegInit(false.B)
        val payloadR = RegInit(0.B(41))
        val ackMeta  = RegInit(false.B)
        val ackSyncR = RegInit(false.B)
        ackMeta  := acknowledged
        ackSyncR := ackMeta

        io.upstream.request.ready        := !busyWire & !tapReset.asBool & (ackSyncR === toggleR)
        io.upstream.response.valid       := busyWire & (ackSyncR === toggleR)
        io.upstream.response.bits.data   := responsePayload.bits(33, 2).asUInt
        io.upstream.response.bits.status := responsePayload.bits(1, 0).asUInt
        when(io.upstream.request.valid & io.upstream.request.ready) {
          payloadR := io.upstream.request.bits.address.asBits ## io.upstream.request.bits.data.asBits ## io.upstream.request.bits.op.asBits
          toggleR  := !toggleR
        }
        (toggleR, payloadR, ackSyncR)
      }
      ResetScope.asyncActiveHigh(tapReset) {
        val busy = RegInit(false.B)
        busyWire := busy
        when(io.upstream.request.valid & io.upstream.request.ready) { busy := true.B }
        when(io.upstream.response.valid & io.upstream.response.ready) { busy := false.B }

        DitDahA3DebugFormal.dmiBridgeUpstream(parameter, io, tapReset, busy, ackSync, toggle, payload)
      }
      (toggle, payload)
    }

    ClockScope.posedge(io.clock) {
      ResetScope.syncActiveHigh(io.reset) {
        val requestMeta = RegInit(false.B)
        val requestSync = RegInit(false.B)
        val ack         = RegInit(false.B)
        val response    = RegInit(0.B(34))
        val waiting     = RegInit(false.B)
        requestMeta := requestToggle
        requestSync := requestMeta
        acknowledged    := ack
        responsePayload := response

        io.downstream.request.valid        := (requestSync =/= ack) & !waiting
        io.wake.foreach(_ := (requestSync =/= ack) | waiting)
        io.downstream.request.bits.address := requestPayload.bits(40, 34).asUInt
        io.downstream.request.bits.data    := requestPayload.bits(33, 2).asUInt
        io.downstream.request.bits.op      := requestPayload.bits(1, 0).asUInt
        val accepted = io.downstream.request.valid & io.downstream.request.ready
        io.downstream.response.ready := waiting | accepted
        when(accepted) { waiting := true.B }
        when(io.downstream.response.valid & io.downstream.response.ready) {
          response := io.downstream.response.bits.data.asBits ## io.downstream.response.bits.status.asBits
          ack      := requestSync
          waiting  := false.B
        }

        DitDahA3DebugFormal.dmiBridgeDownstream(parameter, io, requestSync, ack, waiting, accepted)
      }
    }
