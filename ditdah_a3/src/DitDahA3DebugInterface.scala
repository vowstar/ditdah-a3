// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import com.vowstar.ditdah.a3.protocol.{AxiAddress, AxiParameter, AxiRead, AxiResponse, AxiWrite}
import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

class DmiReq extends Bundle:
  val address = Aligned(UInt(7))
  val data    = Aligned(UInt(32))
  val op      = Aligned(UInt(2))

class DmiResp extends Bundle:
  val data   = Aligned(UInt(32))
  val status = Aligned(UInt(2))

class DmiPort extends Bundle:
  val request  = Aligned(new Decoupled(new DmiReq))
  val response = Flipped(new Decoupled(new DmiResp))

class JtagPort extends Bundle:
  val tck       = Flipped(Clock())
  val trstN     = Flipped(Bool())
  val tms       = Flipped(Bool())
  val tdi       = Flipped(Bool())
  val tdo       = Aligned(Bool())
  val tdoEnable = Aligned(Bool())

class DebugHartControl extends Bundle:
  val haltReq      = Aligned(Bool())
  val resumeReq    = Aligned(Bool())
  val ackHaveReset = Aligned(Bool())
  val resetHaltReq = Aligned(Bool())

class DebugHartStatus extends Bundle:
  val halted    = Aligned(Bool())
  val running   = Aligned(Bool())
  val resumeAck = Aligned(Bool())
  val haveReset = Aligned(Bool())

class DebugRegAccess extends Bundle:
  val valid = Aligned(Bool())
  val write = Aligned(Bool())
  val regno = Aligned(UInt(16))
  val size  = Aligned(UInt(3))
  val wdata = Aligned(UInt(64))
  val done  = Flipped(Bool())
  val error = Flipped(Bool())
  val rdata = Flipped(UInt(64))

class DebugHartPort extends Bundle:
  val ctrl   = Aligned(new DebugHartControl)
  val status = Flipped(new DebugHartStatus)
  val reg    = Aligned(new DebugRegAccess)

class SbaAxiPort(addrBits: Int) extends Bundle:
  private val axiParam = AxiParameter(addrBits, 64, 1)
  val aw = Aligned(new Decoupled(new AxiAddress(axiParam)))
  val w  = Aligned(new Decoupled(new AxiWrite(axiParam)))
  val b  = Flipped(new Decoupled(new AxiResponse(axiParam)))
  val ar = Aligned(new Decoupled(new AxiAddress(axiParam)))
  val r  = Flipped(new Decoupled(new AxiRead(axiParam)))

class TriggerCsrPort extends Bundle:
  val readAddress  = Aligned(UInt(12))
  val writeAddress = Aligned(UInt(12))
  val writeData    = Aligned(UInt(64))
  val write        = Aligned(Bool())
  val debugMode    = Aligned(Bool())
  val mTrap        = Aligned(Bool())
  val mret         = Aligned(Bool())
  val trapDestPriv = Aligned(UInt(2))
  val trapDestVirt = Aligned(Bool())
  val csrHit       = Flipped(Bool())
  val csrReadData  = Flipped(UInt(64))

class PowerQChannel extends Bundle:
  val qreqn       = Flipped(Bool())
  val qacceptn    = Aligned(Bool())
  val qdeny       = Aligned(Bool())
  val qactive     = Aligned(Bool())
  val l2FlushReq  = Aligned(Bool())
  val l2FlushDone = Flipped(Bool())
  val quiesceReq  = Aligned(Bool())
  val clockGateEn = Aligned(Bool())

class DftPins extends Bundle:
  val dftScanEnable  = Flipped(Bool())
  val dftClockBypass = Flipped(Bool())
  val dftResetBypass = Flipped(Bool())
  val dftMbistMode   = Flipped(Bool())

class HartStatusPins extends Bundle:
  val halted   = Aligned(Bool())
  val sleeping = Aligned(Bool())
  val trapped  = Aligned(Bool())
  val busy     = Aligned(Bool())

case class DitDahA3ClockMuxParameter(invertClk0: Boolean = false) extends Parameter
object DitDahA3ClockMuxParameter:
  given upickle.default.ReadWriter[DitDahA3ClockMuxParameter] = upickle.default.macroRW

class DitDahA3ClockMuxLayers(parameter: DitDahA3ClockMuxParameter) extends LayerInterface(parameter):
  def layers = Seq.empty

class DitDahA3ClockMuxProbe(parameter: DitDahA3ClockMuxParameter)
    extends DVBundle[DitDahA3ClockMuxParameter, DitDahA3ClockMuxLayers](parameter)

class DitDahA3ClockMuxIO(parameter: DitDahA3ClockMuxParameter) extends HWBundle(parameter):
  val clk0   = Flipped(Clock())
  val clk1   = Flipped(Clock())
  val sel    = Flipped(Bool())
  val clkOut = Aligned(Clock())

case class DitDahA3ClockMuxVerilogParameter(INVERT_CLK0: Int) extends VerilogParameter

@generator
object DitDahA3ClockMux
    extends VerilogWrapper[
      DitDahA3ClockMuxParameter,
      DitDahA3ClockMuxLayers,
      DitDahA3ClockMuxIO,
      DitDahA3ClockMuxProbe,
      DitDahA3ClockMuxVerilogParameter
    ]:
  def verilogModuleName(parameter: DitDahA3ClockMuxParameter) = "DitDahA3ClockMux"
  def verilogParameter(parameter: DitDahA3ClockMuxParameter) =
    DitDahA3ClockMuxVerilogParameter(if parameter.invertClk0 then 1 else 0)

private[a3] object DebugReset:
  class Signal extends Bundle:
    val value = Aligned(Reset())

  def release(
    clock: Ref[Clock],
    reset: Ref[Reset],
    resetBypass: Option[Referable[Bool]] = None
  )(using Arena, Context, Block, InstanceContext) =
    given ClockScope = ClockScope.posedge(clock)
    given ResetScope = ResetScope.asyncActiveHigh(reset)
    val meta = RegInit(true.B)
    val held = RegInit(true.B)
    meta := false.B
    held := meta
    val released = Wire(new Signal)
    released.value := resetBypass.map(bp => bp.?(reset.asBool, held)).getOrElse(held).asReset
    released.value
