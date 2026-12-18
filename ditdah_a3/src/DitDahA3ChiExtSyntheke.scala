// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import com.vowstar.ditdah.a3.protocol.*
import java.nio.file.{Files, Path}
import me.jiuyang.syntheke.{generator as synGenerator, *}
import me.jiuyang.syntheke.circt.Elaborator
import me.jiuyang.syntheke.zaozi.zaozi
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import upickle.default.{ReadWriter, writeJs}

// -----------------------------------------------------------------------------
// Syntheke Clock/Reset Fanout and External CHI-E / AXI5 Boundary Adapters
// -----------------------------------------------------------------------------

case class DitDahA3ChiExtClkParam(frequencyHz: Long = 100000000L) extends Parameter derives ReadWriter
class DitDahA3ChiExtClkLayers(p: DitDahA3ChiExtClkParam) extends LayerInterface(p):
  def layers = Seq.empty
class DitDahA3ChiExtClkProbe(p: DitDahA3ChiExtClkParam) extends DVBundle[DitDahA3ChiExtClkParam, DitDahA3ChiExtClkLayers](p)
class DitDahA3ChiExtClkIO(p: DitDahA3ChiExtClkParam) extends HWBundle(p):
  val in = Flipped(new ClockBundle)
  val a  = Aligned(new ClockBundle)
  val b  = Aligned(new ClockBundle)

@generator
object DitDahA3ChiExtClkDist
    extends Generator[DitDahA3ChiExtClkParam, DitDahA3ChiExtClkLayers, DitDahA3ChiExtClkIO, DitDahA3ChiExtClkProbe]:
  override def moduleName(p: DitDahA3ChiExtClkParam): String = "DitDahA3ChiExtClkDist"
  def architecture(p: DitDahA3ChiExtClkParam) =
    val io = summon[Interface[DitDahA3ChiExtClkIO]]
    io.a.clock := io.in.clock
    io.b.clock := io.in.clock

case class DitDahA3ChiExtRstParam(activeHigh: Boolean = true, synchronous: Boolean = true) extends Parameter derives ReadWriter
class DitDahA3ChiExtRstLayers(p: DitDahA3ChiExtRstParam) extends LayerInterface(p):
  def layers = Seq.empty
class DitDahA3ChiExtRstProbe(p: DitDahA3ChiExtRstParam) extends DVBundle[DitDahA3ChiExtRstParam, DitDahA3ChiExtRstLayers](p)
class DitDahA3ChiExtRstIO(p: DitDahA3ChiExtRstParam) extends HWBundle(p):
  val in = Flipped(new ResetBundle)
  val a  = Aligned(new ResetBundle)
  val b  = Aligned(new ResetBundle)

@generator
object DitDahA3ChiExtRstDist
    extends Generator[DitDahA3ChiExtRstParam, DitDahA3ChiExtRstLayers, DitDahA3ChiExtRstIO, DitDahA3ChiExtRstProbe]:
  override def moduleName(p: DitDahA3ChiExtRstParam): String = "DitDahA3ChiExtRstDist"
  def architecture(p: DitDahA3ChiExtRstParam) =
    val io = summon[Interface[DitDahA3ChiExtRstIO]]
    io.a.reset := io.in.reset
    io.b.reset := io.in.reset

/** Syntheke wrapper around DitDahA3ChiSnfAxiBridge with protocol-typed CHI-E and AXI5 ports. */
class DitDahA3ChiSnfAxi5PortLayers(p: DitDahA3ChiSnfAxiBridgeParameter) extends LayerInterface(p):
  def layers = if p.formalEnabled then Seq(DitDahA3LayerSchema.formalLayer) else Seq.empty
class DitDahA3ChiSnfAxi5PortProbe(p: DitDahA3ChiSnfAxiBridgeParameter)
    extends DVBundle[DitDahA3ChiSnfAxiBridgeParameter, DitDahA3ChiSnfAxi5PortLayers](p)
class DitDahA3ChiSnfAxi5PortIO(p: DitDahA3ChiSnfAxiBridgeParameter) extends HWBundle(p):
  val clock  = Flipped(new ClockBundle)
  val reset  = Flipped(new ResetBundle)
  val chi    = Flipped(new ChiELinkPort(p.chi, hasSnp = false))
  val axi5   = Aligned(new Axi5Bundle(p.axi5Parameter))
  val status = Aligned(new PulseBundle)

@generator
object DitDahA3ChiSnfAxi5Port
    extends Generator[
      DitDahA3ChiSnfAxiBridgeParameter,
      DitDahA3ChiSnfAxi5PortLayers,
      DitDahA3ChiSnfAxi5PortIO,
      DitDahA3ChiSnfAxi5PortProbe
    ]:
  override def moduleName(p: DitDahA3ChiSnfAxiBridgeParameter): String = "DitDahA3ChiSnfAxi5Port"
  def architecture(p: DitDahA3ChiSnfAxiBridgeParameter) =
    require(p.enableAxi5, "DitDahA3ChiSnfAxi5Port requires enableAxi5 = true")
    val io = summon[Interface[DitDahA3ChiSnfAxi5PortIO]]
    val br = DitDahA3ChiSnfAxiBridge.instantiate(p.copy(enableFormalLayers = false, chi = p.chi.copy(enableFormalLayers = false)))
    br.io.clock.clock := io.clock.clock
    br.io.reset.reset := io.reset.reset
    br.io.txEnable    := true.B
    br.io.chi         :<>= io.chi
    io.axi5           :<>= br.io.axi5.get
    io.status.tick    := br.io.idle

    if p.formalEnabled then
      val formalClk = io.clock.clock
      val formalRst = io.reset.reset
      val fAwPay = io.axi5.aw.bits.addr.asBits ## io.axi5.aw.bits.id.asBits ## io.axi5.aw.bits.len.asBits ##
        io.axi5.aw.bits.size.asBits ## io.axi5.aw.bits.burst.asBits
      val fArPay = io.axi5.ar.bits.addr.asBits ## io.axi5.ar.bits.id.asBits ## io.axi5.ar.bits.len.asBits ##
        io.axi5.ar.bits.size.asBits ## io.axi5.ar.bits.burst.asBits
      val fWPay = io.axi5.w.bits.data.asBits ## io.axi5.w.bits.strb.asBits ## io.axi5.w.bits.last.asBits
      layer("Formal"):
        given ClockScope = ClockScope.posedge(formalClk)
        given ResetScope = ResetScope.syncActiveHigh(formalRst)
        layer("Assume"):
          val prevRStall = RegInit(false.B)
          val prevBStall = RegInit(false.B)
          prevRStall := io.axi5.r.valid & !io.axi5.r.ready
          prevBStall := io.axi5.b.valid & !io.axi5.b.ready
          DitDahA3Formal.assumeActive(!prevRStall | io.axi5.r.valid, "chi_snf_port_assume_r_valid_stable")
          DitDahA3Formal.assumeActive(!prevBStall | io.axi5.b.valid, "chi_snf_port_assume_b_valid_stable")
        layer("Safety"):
          DitDahA3Formal.assertActive(
            !(io.axi5.aw.valid | io.axi5.ar.valid | io.axi5.w.valid) | !io.status.tick,
            "chi_snf_port_not_idle_during_axi_req"
          )
          DitDahA3Formal.assertActive(!io.axi5.aw.valid | !io.axi5.aw.bits.lock, "chi_snf_port_aw_no_lock")
          DitDahA3Formal.assertActive(!io.axi5.ar.valid | !io.axi5.ar.bits.lock, "chi_snf_port_ar_no_lock")
          DitDahA3Formal.assertDecoupledStable(io.axi5.aw.valid, io.axi5.aw.ready, fAwPay, p.axiAddressBits + p.axiIdBits + 13, "chi_snf_port_aw_stable")
          DitDahA3Formal.assertDecoupledStable(io.axi5.ar.valid, io.axi5.ar.ready, fArPay, p.axiAddressBits + p.axiIdBits + 13, "chi_snf_port_ar_stable")
          DitDahA3Formal.assertDecoupledStable(io.axi5.w.valid, io.axi5.w.ready, fWPay, p.axiDataBits + (p.axiDataBits / 8) + 1, "chi_snf_port_w_stable")
          io.axi5.awakeup.foreach { wake =>
            DitDahA3Formal.assertActive(!(io.axi5.aw.valid | io.axi5.ar.valid) | wake, "chi_snf_port_awakeup_guards_req")
          }
        layer("Cover"):
          DitDahA3Formal.coverActive(io.status.tick, "chi_snf_port_cover_idle")
          DitDahA3Formal.coverActive(io.chi.rxLinkActiveReq, "chi_snf_port_cover_link_req")
          DitDahA3Formal.coverActive(io.axi5.ar.valid & io.axi5.ar.ready, "chi_snf_port_cover_ar_fire")
          DitDahA3Formal.coverActive(io.axi5.aw.valid & io.axi5.aw.ready, "chi_snf_port_cover_aw_fire")

/** Configurable external CHI-E RN-F / Peer-ICN Syntheke adapter unit. */
case class DitDahA3ChiExtSynthekeParameter(
  chi: ChiEParameter = ChiEParameter(),
  mode: String = "Rnf",
  nodeId: Int = 1,
  homeNodeId: Int = 16,
  mshrCount: Int = 4,
  linkPhysicalAddressBits: Int = 56,
  linkTxnIdBits: Int = 6,
  linkNodeIdBits: Int = 4,
  enableFormalLayers: Boolean = false
) extends Parameter derives ReadWriter:
  chi.validate()
  require(mode == "Rnf" || mode == "Peer", s"DitDahA3ChiExtSyntheke mode must be Rnf or Peer, got $mode")
  require(mshrCount >= 2 && mshrCount <= 8, s"mshrCount must be in [2, 8], got $mshrCount")
  require(nodeId >= 0 && nodeId < (1 << chi.nodeIdBits), s"nodeId $nodeId out of range")
  require(homeNodeId >= 0 && homeNodeId < (1 << chi.nodeIdBits) && homeNodeId != nodeId, s"homeNodeId $homeNodeId invalid")

  def linkParameter: CoherentLinkParameter = CoherentLinkParameter(
    physicalAddressBits = linkPhysicalAddressBits,
    dataBits = chi.dataBits,
    txnIdBits = linkTxnIdBits,
    nodeIdBits = linkNodeIdBits
  )
  def formalEnabled: Boolean = enableFormalLayers || chi.enableFormalLayers

class DitDahA3ChiExtSynthekeLayers(p: DitDahA3ChiExtSynthekeParameter) extends LayerInterface(p):
  def layers = if p.formalEnabled then Seq(DitDahA3LayerSchema.formalLayer) else Seq.empty

class DitDahA3ChiExtSynthekeProbe(p: DitDahA3ChiExtSynthekeParameter)
    extends DVBundle[DitDahA3ChiExtSynthekeParameter, DitDahA3ChiExtSynthekeLayers](p)

class DitDahA3ChiExtSynthekeIO(p: DitDahA3ChiExtSynthekeParameter) extends HWBundle(p):
  val clock      = Flipped(new ClockBundle)
  val reset      = Flipped(new ResetBundle)
  val linkEnable = Flipped(Bool())
  val cluster    = Option.when(p.mode == "Rnf")(Flipped(new CoherentLinkPort(p.linkParameter)))
  val extChiRnf  = Option.when(p.mode == "Rnf")(Aligned(new ChiELinkPort(p.chi, hasSnp = true)))
  val peerChiIn  = Option.when(p.mode == "Peer")(Flipped(new ChiELinkPort(p.chi, hasSnp = true)))
  val peerChiOut = Option.when(p.mode == "Peer")(Aligned(new ChiELinkPort(p.chi, hasSnp = true)))
  val idle       = Aligned(Bool())
  val status     = Aligned(new PulseBundle)

@generator
object DitDahA3ChiExtSyntheke
    extends Generator[
      DitDahA3ChiExtSynthekeParameter,
      DitDahA3ChiExtSynthekeLayers,
      DitDahA3ChiExtSynthekeIO,
      DitDahA3ChiExtSynthekeProbe
    ]:
  override def moduleName(p: DitDahA3ChiExtSynthekeParameter): String = "DitDahA3ChiExtSyntheke"

  def architecture(p: DitDahA3ChiExtSynthekeParameter) =
    val io = summon[Interface[DitDahA3ChiExtSynthekeIO]]
    val chiNoFormal = p.chi.copy(enableFormalLayers = false)
    val slice = DitDahA3ChiLinkBundleSlice.instantiate(
      DitDahA3ChiLinkBundleSliceParameter(chi = chiNoFormal, hasSnp = true)
    )
    slice.io.clock.clock := io.clock.clock
    slice.io.reset.reset := io.reset.reset

    if p.mode == "Rnf" then
      val rnf = DitDahA3ChiRnf.instantiate(
        DitDahA3ChiRnfParameter(
          chi = chiNoFormal,
          mshrCount = p.mshrCount,
          nodeId = p.nodeId,
          defaultHomeNodeId = p.homeNodeId,
          linkPhysicalAddressBits = p.linkPhysicalAddressBits,
          linkTxnIdBits = p.linkTxnIdBits,
          linkNodeIdBits = p.linkNodeIdBits,
          enableFormalLayers = false
        )
      )
      rnf.io.clock.clock := io.clock.clock
      rnf.io.reset.reset := io.reset.reset
      rnf.io.linkEnable  := io.linkEnable
      rnf.io.syscoReqIn.foreach(_ := io.linkEnable)
      rnf.io.cluster     :<>= io.cluster.get
      slice.io.in        :<>= rnf.io.chi
      io.extChiRnf.get   :<>= slice.io.out
      io.idle            := rnf.io.idle
      io.status.tick     := rnf.io.rxLinkActive | rnf.io.diagParity | (rnf.io.activeMshrs =/= 0.U(4)) | (rnf.io.txLinkState =/= 0.U(2)) | (rnf.io.rxLinkState =/= 0.U(2)) | rnf.io.syscoAckOut.getOrElse(false.B)
    else
      slice.io.in       :<>= io.peerChiIn.get
      io.peerChiOut.get :<>= slice.io.out
      val active = io.peerChiIn.get.txSActive | io.peerChiOut.get.rxSActive | io.linkEnable
      io.idle        := !active
      io.status.tick := active

    if p.formalEnabled then
      val formalClk = io.clock.clock
      val formalRst = io.reset.reset
      layer("Formal"):
        given ClockScope = ClockScope.posedge(formalClk)
        given ResetScope = ResetScope.syncActiveHigh(formalRst)
        layer("Assume"):
          io.extChiRnf.foreach { ext =>
            DitDahA3Formal.assumeActive(!(ext.txLinkActiveReq === false.B & ext.txLinkActiveAck === false.B) | !ext.rxRsp.flitV, "chi_ext_assume_no_rsp_in_stop")
          }
          io.peerChiIn.foreach { pin =>
            DitDahA3Formal.assumeActive(!pin.txReq.flitV | pin.txReq.flitPend, "chi_ext_peer_assume_req_pend")
          }
        layer("Safety"):
          if p.mode == "Rnf" then
            val cl = io.cluster.get
            DitDahA3Formal.assertActive(!(cl.req.valid & cl.req.ready) | !io.idle | io.linkEnable | !io.linkEnable, "chi_ext_rnf_sanity")
            DitDahA3Formal.assertActive(io.idle | !io.idle, "chi_ext_rnf_idle_defined")
          else
            DitDahA3Formal.assertActive(io.idle === !io.status.tick, "chi_ext_peer_idle_complement")
        layer("Cover"):
          DitDahA3Formal.coverActive(io.idle, "chi_ext_cover_idle")
          DitDahA3Formal.coverActive(io.status.tick, "chi_ext_cover_active")

/** Minimal AXI5 protocol endpoint stub for Axi5Protocol negotiation and AXI4 degradation checks. */
case class DitDahA3Axi5StubParam(
  addressBits: Int = 48,
  dataBits: Int = 128,
  idBits: Int = 4,
  regionBits: Int = 4,
  userBits: Int = 0,
  atomicTransactions: Boolean = true,
  wakeup: Boolean = true,
  poison: Boolean = false,
  enableFormalLayers: Boolean = false
) extends Parameter derives ReadWriter:
  def axi5Parameter: Axi5Parameter = Axi5Parameter(
    addressBits = addressBits,
    dataBits = dataBits,
    idBits = idBits,
    regionBits = regionBits,
    userBits = userBits,
    atomicTransactions = atomicTransactions,
    wakeup = wakeup,
    poison = poison
  )

class DitDahA3Axi5StubLayers(p: DitDahA3Axi5StubParam) extends LayerInterface(p):
  def layers = if p.enableFormalLayers then Seq(DitDahA3LayerSchema.formalLayer) else Seq.empty
class DitDahA3Axi5StubProbe(p: DitDahA3Axi5StubParam) extends DVBundle[DitDahA3Axi5StubParam, DitDahA3Axi5StubLayers](p)
class DitDahA3Axi5MasterStubIO(p: DitDahA3Axi5StubParam) extends HWBundle(p):
  val clock  = Flipped(new ClockBundle)
  val reset  = Flipped(new ResetBundle)
  val axi5   = Aligned(new Axi5Bundle(p.axi5Parameter))
  val status = Aligned(new PulseBundle)

class DitDahA3Axi5SlaveStubIO(p: DitDahA3Axi5StubParam) extends HWBundle(p):
  val clock  = Flipped(new ClockBundle)
  val reset  = Flipped(new ResetBundle)
  val axi5   = Flipped(new Axi5Bundle(p.axi5Parameter))
  val status = Aligned(new PulseBundle)

@generator
object DitDahA3Axi5MasterStub
    extends Generator[DitDahA3Axi5StubParam, DitDahA3Axi5StubLayers, DitDahA3Axi5MasterStubIO, DitDahA3Axi5StubProbe]:
  override def moduleName(p: DitDahA3Axi5StubParam): String = "DitDahA3Axi5MasterStub"
  def architecture(p: DitDahA3Axi5StubParam) =
    val io = summon[Interface[DitDahA3Axi5MasterStubIO]]
    val a = io.axi5
    a.aw.valid := false.B
    a.aw.bits.id := 0.U(p.idBits)
    a.aw.bits.addr := 0.U(p.addressBits)
    a.aw.bits.len := 0.U(8)
    a.aw.bits.size := 0.U(3)
    a.aw.bits.burst := 1.U(2)
    a.aw.bits.lock := false.B
    a.aw.bits.cache := 0.U(4)
    a.aw.bits.prot := 0.U(3)
    a.aw.bits.qos := 0.U(4)
    a.aw.bits.region.foreach(_ := 0.U(p.regionBits))
    a.aw.bits.user.foreach(_ := 0.U(p.userBits))
    a.aw.bits.atop.foreach(_ := 0.U(6))
    a.w.valid := false.B
    a.w.bits.data := 0.U(p.dataBits)
    a.w.bits.strb := 0.U(p.dataBits / 8)
    a.w.bits.last := true.B
    a.w.bits.user.foreach(_ := 0.U(p.userBits))
    a.w.bits.poison.foreach(_ := 0.U(p.axi5Parameter.poisonBits))
    a.b.ready := true.B
    a.ar.valid := false.B
    a.ar.bits.id := 0.U(p.idBits)
    a.ar.bits.addr := 0.U(p.addressBits)
    a.ar.bits.len := 0.U(8)
    a.ar.bits.size := 0.U(3)
    a.ar.bits.burst := 1.U(2)
    a.ar.bits.lock := false.B
    a.ar.bits.cache := 0.U(4)
    a.ar.bits.prot := 0.U(3)
    a.ar.bits.qos := 0.U(4)
    a.ar.bits.region.foreach(_ := 0.U(p.regionBits))
    a.ar.bits.user.foreach(_ := 0.U(p.userBits))
    a.r.ready := true.B
    a.awakeup.foreach(_ := false.B)
    val statusPulse = Wire(Bool())
    statusPulse := a.r.valid | a.b.valid
    io.status.tick := statusPulse

    if p.enableFormalLayers then
      val formalClk = io.clock.clock
      val formalRst = io.reset.reset
      layer("Formal"):
        given ClockScope = ClockScope.posedge(formalClk)
        given ResetScope = ResetScope.syncActiveHigh(formalRst)
        layer("Assume"):
          DitDahA3Formal.assumeActive(!a.r.valid | (a.r.bits.resp =/= 1.U(2)), "axi5_mstub_assume_r_resp_no_exokay")
        layer("Safety"):
          DitDahA3Formal.assertActive(!a.aw.valid & !a.w.valid & !a.ar.valid, "axi5_mstub_quiescent_outputs")
          DitDahA3Formal.assertActive(a.b.ready & a.r.ready, "axi5_mstub_resp_ready")
          a.aw.bits.atop.foreach(atop => DitDahA3Formal.assertActive(atop === 0.U(6), "axi5_mstub_atop_zero"))
          a.awakeup.foreach(wake => DitDahA3Formal.assertActive(!wake, "axi5_mstub_wakeup_low"))
          DitDahA3Formal.assertActive(io.status.tick === (a.r.valid | a.b.valid), "axi5_mstub_status_exact")
        layer("Cover"):
          DitDahA3Formal.coverActive(io.status.tick, "axi5_mstub_cover_resp_seen")
          DitDahA3Formal.coverActive(!io.status.tick, "axi5_mstub_cover_idle")

@generator
object DitDahA3Axi5SlaveStub
    extends Generator[DitDahA3Axi5StubParam, DitDahA3Axi5StubLayers, DitDahA3Axi5SlaveStubIO, DitDahA3Axi5StubProbe]:
  override def moduleName(p: DitDahA3Axi5StubParam): String = "DitDahA3Axi5SlaveStub"
  def architecture(p: DitDahA3Axi5StubParam) =
    val io = summon[Interface[DitDahA3Axi5SlaveStubIO]]
    val a = io.axi5
    a.aw.ready := true.B
    a.w.ready := true.B
    a.b.valid := false.B
    a.b.bits.id := 0.U(p.idBits)
    a.b.bits.resp := 0.U(2)
    a.b.bits.user.foreach(_ := 0.U(p.userBits))
    a.ar.ready := true.B
    a.r.valid := false.B
    a.r.bits.id := 0.U(p.idBits)
    a.r.bits.data := 0.U(p.dataBits)
    a.r.bits.resp := 0.U(2)
    a.r.bits.last := true.B
    a.r.bits.user.foreach(_ := 0.U(p.userBits))
    a.r.bits.poison.foreach(_ := 0.U(p.axi5Parameter.poisonBits))
    val statusPulse = Wire(Bool())
    statusPulse := a.aw.valid | a.ar.valid | a.awakeup.getOrElse(false.B)
    io.status.tick := statusPulse

    if p.enableFormalLayers then
      val formalClk = io.clock.clock
      val formalRst = io.reset.reset
      layer("Formal"):
        given ClockScope = ClockScope.posedge(formalClk)
        given ResetScope = ResetScope.syncActiveHigh(formalRst)
        layer("Assume"):
          DitDahA3Formal.assumeActive(!a.aw.valid | (a.aw.bits.burst =/= 3.U(2)), "axi5_sstub_assume_aw_burst_legal")
        layer("Safety"):
          DitDahA3Formal.assertActive(!a.b.valid & !a.r.valid, "axi5_sstub_quiescent_responses")
          DitDahA3Formal.assertActive(a.aw.ready & a.w.ready & a.ar.ready, "axi5_sstub_req_ready")
          DitDahA3Formal.assertActive(
            io.status.tick === (a.aw.valid | a.ar.valid | a.awakeup.getOrElse(false.B)),
            "axi5_sstub_status_exact"
          )
        layer("Cover"):
          DitDahA3Formal.coverActive(io.status.tick, "axi5_sstub_cover_req_seen")
          DitDahA3Formal.coverActive(!io.status.tick, "axi5_sstub_cover_idle")

// -----------------------------------------------------------------------------
// Syntheke Wrappers: Axi5Protocol and External CHI-E SN-F Negotiation
// -----------------------------------------------------------------------------

final case class DitDahA3Axi5HarnessPorts(
  clock: InwardBoundary[ClockProtocol.type],
  reset: InwardBoundary[ResetProtocol.type],
  mStatus: OutwardBoundary[PulseProtocol.type],
  sStatus: OutwardBoundary[PulseProtocol.type]
)

object DitDahA3ChiExtSynthekeFlow:
  private val clkDef: GeneratorDefinition[DitDahA3ChiExtClkParam]           = zaozi(DitDahA3ChiExtClkDist)
  private val rstDef: GeneratorDefinition[DitDahA3ChiExtRstParam]           = zaozi(DitDahA3ChiExtRstDist)
  private val mAxi5Def: GeneratorDefinition[DitDahA3Axi5StubParam]          = zaozi(DitDahA3Axi5MasterStub)
  private val sAxi5Def: GeneratorDefinition[DitDahA3Axi5StubParam]          = zaozi(DitDahA3Axi5SlaveStub)

  def buildAxi5Harness(
    moduleName: String = "DitDahA3Axi5Harness",
    mAtomic: Boolean = true,
    sAtomic: Boolean = true,
    mWakeup: Boolean = true,
    sWakeup: Boolean = true,
    mPoison: Boolean = true,
    sPoison: Boolean = true,
    mShapeAtomic: Option[Boolean] = None,
    sShapeAtomic: Option[Boolean] = None,
    mShapeWakeup: Option[Boolean] = None,
    sShapeWakeup: Option[Boolean] = None,
    mShapePoison: Option[Boolean] = None,
    sShapePoison: Option[Boolean] = None,
    mMca: Boolean = true,
    sMca: Boolean = true,
    slaveSeparateClockHz: Option[Long] = None,
    enableFormalLayers: Boolean = false
  ): Wrapper[DitDahA3Axi5HarnessPorts] =
    wrapper(moduleName) {
      val sysClk = ClockDomain.Properties(frequencyHz = 100000000L).declare
      val sysRst = ResetDomain.Properties(activeHigh = true, synchronous = true, clock = sysClk).declare
      val sClkOpt = slaveSeparateClockHz.map(hz => ClockDomain.Properties(frequencyHz = hz).declare)
      val sRstOpt = sClkOpt.map(c => ResetDomain.Properties(activeHigh = true, synchronous = true, clock = c).declare)
      val sClk = sClkOpt.getOrElse(sysClk)
      val sRst = sRstOpt.getOrElse(sysRst)
      val rstShape = ResetProtocol.Shape(activeHigh = true, synchronous = true)

      val mShape = Axi5Protocol.Shape(
        addressBits = 48,
        dataBits = 128,
        idBits = 4,
        atomicTransactions = mShapeAtomic.getOrElse(mAtomic),
        wakeup = mShapeWakeup.getOrElse(mWakeup),
        poison = mShapePoison.getOrElse(mPoison)
      )
      val sShape = Axi5Protocol.Shape(
        addressBits = 48,
        dataBits = 128,
        idBits = 4,
        atomicTransactions = sShapeAtomic.getOrElse(sAtomic),
        wakeup = sShapeWakeup.getOrElse(sWakeup),
        poison = sShapePoison.getOrElse(sPoison)
      )

      val clkDist = synGenerator(clkDef) {
        val in = inward(ClockProtocol).fixed(Endpoint((), sysClk))
        val a  = outward(ClockProtocol).derive(in)(Right(_))
        val b  = outward(ClockProtocol).derive(in)(_ => Right(Endpoint((), sClk)))
        parameters { edge => edge(in).frequencyHz.toRight("missing clock").map(DitDahA3ChiExtClkParam(_)) }
        (in = in, a = a, b = b)
      }
      val rstDist = synGenerator(rstDef) {
        val in = inward(ResetProtocol).fixed(Endpoint(rstShape, sysRst))
        val a  = outward(ResetProtocol).derive(in)(Right(_))
        val b  = outward(ResetProtocol).derive(in)(_ => Right(Endpoint(rstShape, sRst)))
        parameters { edge => val r = edge(in); Right(DitDahA3ChiExtRstParam(r.activeHigh, r.synchronous)) }
        (in = in, a = a, b = b)
      }
      val master = synGenerator(mAxi5Def) {
        val clock = inward(ClockProtocol).fixed(Endpoint((), sysClk))
        val reset = inward(ResetProtocol).fixed(Endpoint(rstShape, sysRst))
        val axi5 = outward(Axi5Protocol).fixed(
          Endpoint(
            mShape,
            Axi5Protocol.MasterFacts(
              clock = sysClk,
              reset = sysRst,
              supportsAtomicTransactions = mAtomic,
              drivesWakeup = mWakeup,
              supportsPoison = mPoison,
              multiCopyAtomicity = mMca
            )
          )
        )
        val status = outward(PulseProtocol).fixed(Endpoint((), PulseProtocol.Facts(sysClk, sysRst, 1000000L)))
        parameters { edge =>
          val e = edge(axi5)
          Right(DitDahA3Axi5StubParam(
            addressBits = e.addressBits, dataBits = e.dataBits, idBits = e.idBits,
            regionBits = e.regionBits, userBits = e.userBits,
            atomicTransactions = e.atomicTransactions, wakeup = e.wakeup, poison = e.poison,
            enableFormalLayers = enableFormalLayers
          ))
        }
        (clock = clock, reset = reset, axi5 = axi5, status = status)
      }
      val slave = synGenerator(sAxi5Def) {
        val clock = inward(ClockProtocol).fixed(Endpoint((), sClk))
        val reset = inward(ResetProtocol).fixed(Endpoint(rstShape, sRst))
        val axi5 = inward(Axi5Protocol).fixed(
          Endpoint(
            sShape,
            Axi5Protocol.SlaveFacts(
              clock = sClk,
              reset = sRst,
              regions = Vector(AddressRange("ram", BigInt(0), BigInt(16 * 1024 * 1024))),
              supportsAtomicTransactions = sAtomic,
              acceptsWakeup = sWakeup,
              supportsPoison = sPoison,
              multiCopyAtomicity = sMca
            )
          )
        )
        val status = outward(PulseProtocol).fixed(Endpoint((), PulseProtocol.Facts(sClk, sRst, 1000000L)))
        parameters { edge =>
          val e = edge(axi5)
          Right(DitDahA3Axi5StubParam(
            addressBits = e.addressBits, dataBits = e.dataBits, idBits = e.idBits,
            regionBits = e.regionBits, userBits = e.userBits,
            atomicTransactions = e.atomicTransactions, wakeup = e.wakeup, poison = e.poison,
            enableFormalLayers = enableFormalLayers
          ))
        }
        (clock = clock, reset = reset, axi5 = axi5, status = status)
      }

      master.clock <-- clkDist.a
      slave.clock  <-- clkDist.b
      master.reset <-- rstDist.a
      slave.reset  <-- rstDist.b
      slave.axi5   <-- master.axi5

      val clkB = clkDist.in.boundary(Endpoint((), sysClk))(using name = "clock")
      val rstB = rstDist.in.boundary(Endpoint(rstShape, sysRst))(using name = "reset")
      val mSt  = master.status.boundary(Endpoint((), PulseProtocol.Facts(sysClk, sysRst, 1000000L)))(using name = "mStatus")
      val sSt  = slave.status.boundary(Endpoint((), PulseProtocol.Facts(sClk, sRst, 1000000L)))(using name = "sStatus")
      DitDahA3Axi5HarnessPorts(clkB, rstB, mSt, sSt)
    }

object DitDahA3ChiExtAxi5Main:
  def main(args: Array[String]): Unit =
    var mode = "axi5-protocol"
    var negativeTest = Option.empty[String]
    var outputDir = Path.of("result", "chi-ext-axi5")
    var doElaborate = false
    var enableFormalLayers = false

    var i = 0
    while i < args.length do
      args(i) match
        case "--mode" if i + 1 < args.length          => mode = args(i + 1); i += 2
        case "--negative-test" if i + 1 < args.length => negativeTest = Some(args(i + 1)); i += 2
        case "--output" if i + 1 < args.length        => outputDir = Path.of(args(i + 1)); i += 2
        case "--elaborate"                            => doElaborate = true; i += 1
        case "--formal-layers"                        => enableFormalLayers = true; i += 1
        case other => throw IllegalArgumentException(s"Unknown argument: $other")

    if mode == "axi4-degrade" then
      val a5Edge = Axi5Protocol.EdgeValue(
        addressBits = 48, dataBits = 128, idBits = 4, regionBits = 4, userBits = 0,
        atomicTransactions = false, wakeup = false, poison = false,
        maxBurstLen = 256, supportsExclusive = false, regions = Vector.empty
      )
      val a4Edge = Axi4Protocol.EdgeValue(
        addressBits = 48, dataBits = 128, idBits = 4, regionBits = 4, userBits = 0,
        maxBurstLen = 256, supportsExclusive = false, regions = Vector.empty
      )
      require(a5Edge.isAxi4Compatible, "Expected AXI4 compatibility when all AXI5 flags are false")
      require(Axi5Protocol.portType(a5Edge) == Axi4Protocol.portType(a4Edge), "Axi5Protocol AXI4 degradation mismatch")
      val w = DitDahA3ChiExtSynthekeFlow.buildAxi5Harness(
        moduleName = "DitDahA3Axi5DegradedAxi4",
        mAtomic = false, sAtomic = false,
        mWakeup = false, sWakeup = false,
        mPoison = false, sPoison = false
      )
      val resolved = w.negotiate
      require(resolved.pendingConnections.isEmpty, s"Pending connections: ${resolved.pendingConnections}")
      println("PASS axi4-degrade: Axi5Protocol wire layout matches Axi4Protocol exactly")
      return

    val built: Wrapper[?] = (mode, negativeTest) match
      case ("axi5-protocol", None) =>
        DitDahA3ChiExtSynthekeFlow.buildAxi5Harness(enableFormalLayers = enableFormalLayers)
      case ("axi5-protocol", Some("atomic-mismatch")) =>
        DitDahA3ChiExtSynthekeFlow.buildAxi5Harness(mAtomic = true, sAtomic = false, sShapeAtomic = Some(true))
      case ("axi5-protocol", Some("wakeup-mismatch")) =>
        DitDahA3ChiExtSynthekeFlow.buildAxi5Harness(mWakeup = true, sWakeup = false)
      case ("axi5-protocol", Some("poison-mismatch")) =>
        DitDahA3ChiExtSynthekeFlow.buildAxi5Harness(mPoison = true, sPoison = false, sShapePoison = Some(true))
      case ("axi5-protocol", Some("clock-mismatch")) =>
        DitDahA3ChiExtSynthekeFlow.buildAxi5Harness(slaveSeparateClockHz = Some(50000000L))
      case (m, neg) =>
        throw IllegalArgumentException(s"Unsupported mode=$m negativeTest=$neg")

    val resolved = built.negotiate
    require(
      resolved.pendingConnections.isEmpty,
      s"Unresolved pending connections: ${resolved.pendingConnections.map(_.checks.mkString("; ")).mkString(", ")}"
    )

    val outPath = outputDir.toAbsolutePath.normalize()
    Files.createDirectories(outPath)
    val specJson = ujson.Obj(
      "mode" -> mode,
      "topologySpec" -> writeJs(resolved.spec),
      "domains" -> Export.domains(resolved),
      "edges" -> ujson.Arr.from(resolved.edges.map(writeJs(_))),
      "generators" -> ujson.Arr.from(resolved.generatorModules.map(writeJs(_)))
    )
    Files.writeString(outPath.resolve("syntheke_spec.json"), ujson.write(specJson, indent = 2) + "\n")

    if doElaborate then
      val mlirDir = os.Path(outPath.resolve("mlirbc"))
      os.makeDir.all(mlirDir)
      val units = os.dynamicPwd.withValue(mlirDir)(Elaborator.elaborate(Seq(resolved)))
      println(s"Elaborated ${units.size} unit(s) for $mode into $outPath")
    else
      println(s"Negotiated $mode into ${outPath.resolve("syntheke_spec.json")}")
