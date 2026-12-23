// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.valuetpe.*

object DitDahA3LayerSchema:
  def formalLayer: Layer = Layer(
    "Formal",
    Seq(Layer("Safety"), Layer("Assume"), Layer("Cover"), Layer("Liveness"))
  )

  def unitLayers(enableFormal: Boolean): Seq[Layer] =
    if enableFormal then Seq(formalLayer) else Seq.empty

  def topLayers(enableTrace: Boolean, enableFormal: Boolean): Seq[Layer] =
    (if enableTrace then Seq(Layer("DV")) else Seq.empty) ++
      (if enableFormal then Seq(formalLayer) else Seq.empty)

class DitDahA3UnitLayers(parameter: DitDahA3Parameter) extends LayerInterface(parameter):
  def layers = DitDahA3LayerSchema.unitLayers(parameter.enableFormalLayers)

class DitDahA3UnitProbe(parameter: DitDahA3Parameter)
    extends DVBundle[DitDahA3Parameter, DitDahA3UnitLayers](parameter)

class DitDahA3Layers(parameter: DitDahA3Parameter) extends LayerInterface(parameter):
  def layers = DitDahA3LayerSchema.topLayers(parameter.enableTrace, parameter.enableFormalLayers)

class Decoupled[T <: Data](gen: T) extends Bundle:
  val ready = Flipped(Bool())
  val valid = Aligned(Bool())
  val bits  = Aligned(gen)

class DitDahA3Probe(parameter: DitDahA3Parameter)
    extends DVBundle[DitDahA3Parameter, DitDahA3Layers](parameter):
  private def dv = layers("DV")
  private val w  = parameter.retireWidth
  val valid       = Option.when(parameter.enableTrace)(ProbeRead(Bool(), dv))
  val retireCount = Option.when(parameter.enableTrace)(ProbeRead(UInt(3), dv))
  val order       = Option.when(parameter.enableTrace)(ProbeRead(UInt(64), dv))
  val pc          = Option.when(parameter.enableTrace)(ProbeRead(UInt(w * 64), dv))
  val instruction = Option.when(parameter.enableTrace)(ProbeRead(UInt(w * 32), dv))
  val nextPc      = Option.when(parameter.enableTrace)(ProbeRead(UInt(w * 64), dv))
  val rd          = Option.when(parameter.enableTrace)(ProbeRead(UInt(w * 5), dv))
  val rdWrite     = Option.when(parameter.enableTrace)(ProbeRead(UInt(w), dv))
  val frdWrite    = Option.when(parameter.enableTrace)(ProbeRead(UInt(w), dv))
  val fflags      = Option.when(parameter.enableTrace)(ProbeRead(UInt(w * 5), dv))
  val priv        = Option.when(parameter.enableTrace)(ProbeRead(UInt(2), dv))
  val value       = Option.when(parameter.enableTrace)(ProbeRead(UInt(w * 64), dv))
  val trap        = Option.when(parameter.enableTrace)(ProbeRead(UInt(w), dv))
  val cause       = Option.when(parameter.enableTrace)(ProbeRead(UInt(w * 64), dv))
  val tval        = Option.when(parameter.enableTrace)(ProbeRead(UInt(w * 64), dv))
  val memValid    = Option.when(parameter.enableTrace)(ProbeRead(Bool(), dv))
  val memWrite    = Option.when(parameter.enableTrace)(ProbeRead(Bool(), dv))
  val memAddr     = Option.when(parameter.enableTrace)(ProbeRead(UInt(64), dv))
  val memMask     = Option.when(parameter.enableTrace)(ProbeRead(UInt(8), dv))
  val memData     = Option.when(parameter.enableTrace)(ProbeRead(UInt(64), dv))

class AxiAddrChannel(addrBits: Int, idBits: Int) extends Bundle:
  val addr  = Aligned(UInt(addrBits))
  val id    = Aligned(UInt(idBits))
  val len   = Aligned(UInt(8))
  val size  = Aligned(UInt(3))
  val burst = Aligned(Bits(2))

class AxiWriteDataChannel(dataBits: Int) extends Bundle:
  val data = Aligned(Bits(dataBits))
  val strb = Aligned(Bits(dataBits / 8))
  val last = Aligned(Bool())

class AxiWriteRespChannel(idBits: Int) extends Bundle:
  val id   = Aligned(UInt(idBits))
  val resp = Aligned(Bits(2))

class AxiReadDataChannel(dataBits: Int, idBits: Int) extends Bundle:
  val data = Aligned(Bits(dataBits))
  val id   = Aligned(UInt(idBits))
  val resp = Aligned(Bits(2))
  val last = Aligned(Bool())

class AxiMasterBundle(addrBits: Int, dataBits: Int, idBits: Int) extends Bundle:
  val ar = Aligned(new Decoupled(new AxiAddrChannel(addrBits, idBits)))
  val r  = Flipped(new Decoupled(new AxiReadDataChannel(dataBits, idBits)))
  val aw = Aligned(new Decoupled(new AxiAddrChannel(addrBits, idBits)))
  val w  = Aligned(new Decoupled(new AxiWriteDataChannel(dataBits)))
  val b  = Flipped(new Decoupled(new AxiWriteRespChannel(idBits)))

class DitDahA3StatusBundle extends Bundle:
  val trapped = Aligned(Bool())
  val busy    = Aligned(Bool())

class DitDahA3Interface(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock        = Flipped(Clock())
  val reset        = Flipped(Reset())
  val hartId       = Flipped(UInt(64))
  val timeValue    = Flipped(UInt(64))
  val irqTimer     = Flipped(Bool())
  val irqSoftware  = Flipped(Bool())
  val irqExternalM = Flipped(Bool())
  val irqExternalS = Flipped(Bool())
  val axi          = Aligned(new AxiMasterBundle(parameter.physicalAddressBits, parameter.axiDataBits, parameter.axiIdBits))
  val status       = Aligned(new DitDahA3StatusBundle)
  private val hasCoherence = parameter.chiInterconnect || parameter.l2CacheBytes > 0
  val backInvReq       = Option.when(hasCoherence)(Flipped(new Decoupled(new L2BackInvReq(parameter.physicalAddressBits))))
  val backInvResp      = Option.when(hasCoherence)(Aligned(new Decoupled(new L2BackInvResp)))
  val alwaysOnClock    = Option.when(parameter.enablePowerCtrl)(Flipped(Clock()))
  val resetVectorStrap = Option.when(parameter.enableExternalResetVector)(Flipped(UInt(64)))
  val rnmi             = Option.when(parameter.enableSmrnmi)(Flipped(Bool()))
  val coreSleeping     = Option.when(parameter.enablePowerCtrl)(Aligned(Bool()))
  val qChannel         = Option.when(parameter.enablePowerCtrl)(Aligned(new PowerQChannel))
  val dft              = Option.when(parameter.enableDftPins)(Aligned(new DftPins))
  val debugCtrl        = Option.when(parameter.enableDebug)(Flipped(new DebugHartControl))
  val debugStatus      = Option.when(parameter.enableDebug)(Aligned(new DebugHartStatus))
  val debugReg         = Option.when(parameter.enableDebug)(Flipped(new DebugRegAccess))
  val eccEvent         = Option.when(parameter.enableEcc)(Aligned(new DitDahA3ReriEvent))
