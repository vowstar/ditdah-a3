// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.Block

class L2SnoopReq(paBits: Int) extends Bundle:
  val addr       = Aligned(UInt(paBits))
  val invalidate = Aligned(Bool())

class L2SnoopResp extends Bundle:
  val hit   = Aligned(Bool())
  val dirty = Aligned(Bool())
  val data  = Aligned(Vec(4, UInt(128)))

class L2BackInvReq(paBits: Int) extends Bundle:
  val addr       = Aligned(UInt(paBits))
  val invalidate = Aligned(Bool())

class L2BackInvResp extends Bundle:
  val dirty = Aligned(Bool())
  val data  = Aligned(Vec(4, UInt(128)))

class DitDahA3L2CacheIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock       = Flipped(Clock())
  val reset       = Flipped(Reset())
  val upAxi       = Flipped(new AxiMasterBundle(parameter.physicalAddressBits, 128, parameter.axiIdBits))
  val downAxi     = Aligned(new AxiMasterBundle(parameter.physicalAddressBits, 128, parameter.axiIdBits))
  val snoopReq    = Flipped(new Decoupled(new L2SnoopReq(parameter.physicalAddressBits)))
  val snoopResp   = Aligned(new Decoupled(new L2SnoopResp))
  val backInvReq  = Aligned(new Decoupled(new L2BackInvReq(parameter.physicalAddressBits)))
  val backInvResp = Flipped(new Decoupled(new L2BackInvResp))
  val flushReq    = Flipped(Bool())
  val flushDone     = Aligned(Bool())
  val busy          = Aligned(Bool())
  val activeMshrs   = Aligned(UInt(4))
  val fillPassDirty = Option.when(parameter.chiInterconnect)(Flipped(Bool()))
  val eccEvent      = Option.when(parameter.enableEcc)(Aligned(new DitDahA3ReriEvent))

private class L2Miss(paBits: Int, idBits: Int) extends Bundle:
  val line    = Aligned(UInt(paBits - 6))
  val id      = Aligned(UInt(idBits))
  val offset  = Aligned(UInt(2))
  val single  = Aligned(Bool())
  val isWrite = Aligned(Bool())

@generator
object DitDahA3L2Cache extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3L2CacheIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3L2Cache"

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3L2CacheIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    require(parameter.axiDataBits == 128, "L2 requires 128-bit beats")
    val paBits   = parameter.physicalAddressBits
    val idBits   = parameter.axiIdBits
    val effBytes = if parameter.l2CacheBytes == 0 then 8192 else parameter.l2CacheBytes
    val sets     = effBytes / (8 * 64)
    val setBits  = Integer.numberOfTrailingZeros(sets)
    val tagBits  = paBits - 6 - setBits
    val ways     = 0 until 8
    val beats    = 0 until 4
    val entries  = if sets <= 16 then 2 else 8
    val slots    = 0 until entries
    val ptrBits  = Integer.numberOfTrailingZeros(entries)
    val up       = io.upAxi
    val down     = io.downAxi
    val reset    = io.reset.asBool

    def advance(value: Referable[UInt])(using Block) =
      val n = value.width
      (value + 1.U(n)).asBits.bits(n - 1, 0).asUInt

    def lineOf(addr: Referable[UInt])(using Block) = addr.asBits.bits(paBits - 1, 6).asUInt

    // A refill must be entirely contained in one cacheable region.
    def cacheable(addr: Referable[UInt])(using Block) =
      val line = lineOf(addr)
      val ranges = parameter.memoryRegions.filter(_.dataCacheable).flatMap { r =>
        val first = (r.base + 63) >> 6
        val last  = ((r.base + r.size) >> 6) - 1
        Option.when(first <= last)((line >= first.U(paBits - 6)) & (line <= last.U(paBits - 6)))
      }
      ranges.foldLeft[Referable[Bool]](false.B)(_ | _)

    // The SRAM port serves lookups and completed fills. A conflicting victim is
    // evicted into the 1-entry writeback buffer, returning the SRAM FSM to idle
    // (or probe) so snoops and uncached transfers proceed orthogonally.
    val idle      = 0.U(3)
    val collect   = 1.U(3)
    val probe     = 2.U(3)
    val compare   = 3.U(3)
    val sendInv   = 4.U(3)
    val waitInv   = 5.U(3)
    val sendSnoop = 6.U(3)
    val state     = RegInit(0.U(3))
    val read       = 0.U(3)
    val write      = 1.U(3)
    val fill       = 2.U(3)
    val snoop      = 3.U(3)
    val flush      = 4.U(3)
    val bypassRead = 5.U(3)
    val bypassWr   = 6.U(3)
    val kind       = Reg(UInt(3))
    val req        = Reg(new AxiAddrChannel(paBits, idBits))
    val invalidate = Reg(Bool())
    val lookup     = state === compare
    val bypass     = (kind === bypassRead) | (kind === bypassWr)
    val scanning   = kind === flush
    val snooping   = kind === snoop

    // Orthogonal uncached engine (runs concurrently with snoopReq).
    val uIdle     = 0.U(2)
    val uAr       = 1.U(2)
    val uR        = 2.U(2)
    val uW        = 3.U(2)
    val uncState  = RegInit(0.U(2))
    val uncReq    = Reg(new AxiAddrChannel(paBits, idBits))
    val uncActive = uncState =/= uIdle
    val uncIsAr   = uncState === uAr
    val uncIsR    = uncState === uR
    val uncIsRd   = uncIsAr | uncIsR
    val uncIsWr   = uncState === uW

    // Orthogonal 1-entry writeback buffer and downstream write channel owner.
    val dwNone      = 0.U(2)
    val dwWb        = 1.U(2)
    val dwUnc       = 2.U(2)
    val downWrOwner = RegInit(0.U(2))
    val dwIsWb      = downWrOwner === dwWb
    val dwIsUnc     = downWrOwner === dwUnc
    val dwActive    = dwIsWb | dwIsUnc
    val wbValid     = RegInit(false.B)
    val wbAddr      = Reg(UInt(paBits))
    val wbData      = Reg(Vec(4, UInt(128)))

    // Victim / snoop response payload registers.
    val victimWay   = Reg(UInt(3))
    val victimAddr  = Reg(UInt(paBits))
    val victimDirty = Reg(Bool())
    val victimData  = Reg(Vec(4, UInt(128)))
    val snoopHit    = Reg(Bool())

    // Allocation, AR issue and retirement move independently. The common
    // downstream fill ID orders R bursts even when all eight are outstanding.
    val misses      = Reg(Vec(entries, new L2Miss(paBits, idBits)))
    val active      = Reg(Vec(entries, Bool()))
    val issued      = Reg(Vec(entries, Bool()))
    val head        = RegInit(0.U(ptrBits))
    val tail        = RegInit(0.U(ptrBits))
    val issue       = RegInit(0.U(ptrBits))
    val oldest      = misses(head)
    val pending     = active(head)
    val full        = active(tail)
    val allocate    = Wire(Bool())
    val retire      = Wire(Bool())
    val requeueFill = Wire(Bool())
    val partial     = RegInit(false.B)
    val count       = slots.map[Referable[UInt]](i => active(i).asBits.pad(4).asUInt).reduce(_ + _)
    io.activeMshrs := count.asBits.bits(3, 0).asUInt

    def conflict(addr: Referable[UInt])(using Block) =
      val line = lineOf(addr)
      slots.map[Referable[Bool]](i => active(i) & (misses(i).line === line)).reduce(_ | _)

    when(reset) {
      for i <- slots do
        active(i) := false.B
        issued(i) := false.B
    }.otherwise {
      when(allocate) {
        val entry = misses(tail)
        entry.line    := lineOf(req.addr)
        entry.id      := req.id
        entry.offset  := req.addr.asBits.bits(5, 4).asUInt
        entry.single  := req.len === 0.U(8)
        entry.isWrite := kind === write
        active(tail)  := true.B
        tail          := advance(tail)
        when(kind === write) { partial := true.B }
      }
      when(retire) {
        active(head) := false.B
        issued(head) := false.B
        head         := advance(head)
        when(oldest.isWrite) { partial := false.B }
      }
      when(requeueFill) {
        active(head) := false.B
        issued(head) := false.B
        head         := advance(head)
        misses(tail) :<= oldest
        active(tail) := true.B
        issued(tail) := false.B
        tail         := advance(tail)
      }
    }

    // Hold each upstream response through its final handshake. An uncached read
    // uses one beat of the same buffer and forwards the downstream RLAST.
    val rValid  = RegInit(false.B)
    val rId     = Reg(UInt(idBits))
    val rData   = Reg(Vec(4, UInt(128)))
    val rBeat   = Reg(UInt(2))
    val rSingle = Reg(Bool())
    val rResp   = Reg(Bits(2))
    val rLine   = RegInit(0.U(paBits - 6))
    val rCache  = RegInit(false.B)
    val bValid  = RegInit(false.B)
    val bId     = Reg(UInt(idBits))
    val bResp   = Reg(Bits(2))
    up.r.valid     := rValid
    up.r.bits.id   := rId
    up.r.bits.data := rData(rBeat).asBits
    up.r.bits.resp := rResp
    up.r.bits.last := rSingle | (rBeat === 3.U(2))
    up.b.valid     := bValid
    up.b.bits.id   := bId
    up.b.bits.resp := bResp
    when(up.r.ready & rValid) {
      rBeat  := advance(rBeat)
      rValid := !up.r.bits.last & !uncIsR
    }
    when(up.b.ready) { bValid := false.B }

    val refilling = active(issue) & !issued(issue) & !uncIsRd
    val fillData  = Reg(Vec(4, UInt(128)))
    val fillBeat  = RegInit(0.U(2))
    val filled    = RegInit(false.B)
    val fillError = RegInit(false.B)
    val fillDirty = RegInit(false.B)
    down.ar.valid      := uncIsAr | refilling
    down.ar.bits.addr  := uncIsAr ? (uncReq.addr, (misses(issue).line.asBits ## 0.B(6)).asUInt)
    down.ar.bits.id    := uncIsAr ? (uncReq.id, 0.U(idBits))
    down.ar.bits.len   := uncIsAr ? (uncReq.len, 3.U(8))
    down.ar.bits.size  := uncIsAr ? (uncReq.size, 4.U(3))
    down.ar.bits.burst := uncIsAr ? (uncReq.burst, 1.B(2))
    down.r.ready       := uncIsR ? (!rValid, issued(head) & !filled)
    val arFire = down.ar.valid & down.ar.ready
    val rFire  = down.r.valid & down.r.ready
    when(arFire & uncIsAr) { uncState := uR }
    when(!reset & arFire & !uncIsAr) {
      issued(issue) := true.B
      issue := advance(issue)
    }
    when(rFire & uncIsR) {
      rValid   := true.B
      rData(0) := down.r.bits.data.asUInt
      rBeat    := 0.U(2)
      rSingle  := down.r.bits.last
      rResp    := down.r.bits.resp
      rId      := uncReq.id
      rCache   := false.B
      when(down.r.bits.last) { uncState := uIdle }
    }
    when(rFire & !uncIsR) {
      fillData(fillBeat) := down.r.bits.data.asUInt
      fillBeat  := advance(fillBeat)
      fillError := fillError | (down.r.bits.resp =/= 0.B(2)) | (down.r.bits.id =/= 0.U(idBits)) |
        (down.r.bits.last ^ (fillBeat === 3.U(2)))
      fillDirty := fillDirty | io.fillPassDirty.getOrElse(false.B)
      filled := down.r.bits.last
    }
    when(retire | requeueFill) {
      filled    := false.B
      fillBeat  := 0.U(2)
      fillError := false.B
      fillDirty := false.B
    }

    // A hit with an older miss on the same ID waits for ordered delivery.
    // A miss found with a full ring also retries here, leaving hits on other
    // IDs free to complete even when every entry was occupied at acceptance.
    val retry       = RegInit(false.B)
    val saved       = Reg(new AxiAddrChannel(paBits, idBits))
    val olderRead   = slots.map[Referable[Bool]](i =>
      active(i) & !misses(i).isWrite & (misses(i).id === req.id)).reduce(_ | _)
    val flushHeld   = RegInit(false.B)
    val flushing    = RegInit(false.B)
    val flushDone   = RegInit(false.B)
    val scanSet     = RegInit(0.U(setBits))
    val request     = io.flushReq & !flushHeld
    val ar          = up.ar.bits
    val aw          = up.aw.bits
    val cacheRead   = cacheable(ar.addr) & (ar.size === 4.U(3)) &
      (((ar.len === 3.U(8)) & (ar.addr.asBits.bits(5, 0) === 0.B(6))) | (ar.len === 0.U(8)))
    val cacheWrite  = cacheable(aw.addr) & (aw.size === 4.U(3)) &
      (aw.len === 3.U(8)) & (aw.addr.asBits.bits(5, 0) === 0.B(6))
    io.busy      := (state =/= idle) | rValid | bValid | uncActive | wbValid | pending | retry | request | flushing
    io.flushDone := flushDone
    flushHeld    := io.flushReq
    flushDone    := false.B
    when(request) { flushing := true.B }

    // Split channel availability: snoopReq never blocks on rValid/bValid/uncActive/unrelated wbValid;
    // up.aw and write fills never block on rValid/uncIsRd; up.ar and read fills never block on bValid/uncIsWr.
    val fillReady  = filled & !wbValid & (oldest.isWrite ? (!bValid & !uncIsWr, !rValid & !uncIsRd))
    val retryReady = retry & !pending & !rValid & !uncIsRd
    val flushReady = flushing & !pending & !retry & !wbValid & !uncActive

    val snoopLine      = lineOf(io.snoopReq.bits.addr)
    val snoopConflict  = conflict(io.snoopReq.bits.addr)
    val snoopHitFilled = filled & (oldest.line === snoopLine)
    val snoopHitUnfill = snoopConflict & !snoopHitFilled
    val sameIdBehind   = slots.map[Referable[Bool]](i =>
      active(i) & (i.U(ptrBits) =/= head) & (misses(i).id === oldest.id)).reduce(_ | _)
    val wbHitSnoop     = wbValid & (lineOf(wbAddr) === snoopLine)
    val wbBusySnoop    = wbHitSnoop & dwIsWb

    val awSameAsSaved = retry & (lineOf(aw.addr) === lineOf(saved.addr))
    val awBaseReady   = (state === idle) & !reset & !bValid & !uncIsWr & !wbValid &
      !io.flushReq & !flushing & !fillReady & !retryReady & !awSameAsSaved &
      !partial & !full & !conflict(aw.addr) & (cacheWrite | (!pending & !uncActive))
    val upAwSameLine  = up.aw.valid & awBaseReady & (lineOf(aw.addr) === snoopLine)

    val rValidSameLine = rValid & rCache & (rLine === snoopLine)
    val takeFill       = (state === idle) & !reset & fillReady
    io.snoopReq.ready := (state === idle) & !reset &
      !fillReady &
      !rValidSameLine &
      !(snoopHitFilled & sameIdBehind) &
      !wbBusySnoop &
      !(parameter.chiInterconnect.B & upAwSameLine)
    val takeSnoop = io.snoopReq.valid & io.snoopReq.ready
    val takeRetry = (state === idle) & !reset & !takeFill & !takeSnoop & retryReady
    val takeFlush = (state === idle) & !reset & !takeFill & !takeSnoop & !takeRetry & flushReady
    up.aw.ready  := awBaseReady & !takeFill & !takeSnoop
    val takeWrite = up.aw.ready & up.aw.valid
    val arBaseReady = (state === idle) & !reset & !rValid & !uncIsRd &
      !io.flushReq & !flushing & !fillReady & !retry &
      !conflict(ar.addr) & !(wbValid & (lineOf(wbAddr) === lineOf(ar.addr))) &
      (cacheRead | (!pending & !wbValid & !uncActive))
    up.ar.ready  := arBaseReady & !takeSnoop & !takeWrite
    val takeRead  = up.ar.ready & up.ar.valid

    requeueFill := takeSnoop & !wbHitSnoop & snoopHitFilled & io.snoopReq.bits.invalidate

    when(takeRead) {
      req :<= ar
      kind  := cacheRead ? (read, bypassRead)
      state := probe
    }
    when(takeWrite) {
      req :<= aw
      kind  := cacheWrite ? (write, bypassWr)
      state := cacheWrite ? (collect, probe)
    }
    when(takeSnoop) {
      req.addr   := io.snoopReq.bits.addr
      invalidate := io.snoopReq.bits.invalidate
      kind       := snoop
      when(wbHitSnoop) {
        wbValid     := false.B
        snoopHit    := true.B
        victimDirty := true.B
        for b <- beats do victimData(b) := wbData(b)
        state       := sendSnoop
      }.otherwise {
        when(snoopHitFilled) {
          snoopHit    := !fillError
          victimDirty := !fillError & fillDirty
          for b <- beats do victimData(b) := fillData(b)
          when(!io.snoopReq.bits.invalidate) { fillDirty := false.B }
          state       := sendSnoop
        }.otherwise {
          when(snoopHitUnfill) {
            snoopHit    := false.B
            victimDirty := false.B
            state       := sendSnoop
          }.otherwise {
            state := probe
          }
        }
      }
    }
    when(takeRetry) {
      req :<= saved
      kind  := read
      state := probe
      retry := false.B
    }
    when(takeFill) {
      req.addr := (oldest.line.asBits ## 0.B(6)).asUInt
      kind     := fill
      state    := probe
    }
    when(takeFlush) {
      kind  := flush
      state := probe
    }
    when(state === probe) { state := compare }

    // A complete writeback supplies the replacement without a memory read.
    // Keep partial strobes until the matching hit or read-modify-write fill.
    val storeData = Reg(Vec(4, UInt(128)))
    val strobes   = Reg(Vec(4, Bits(16)))
    val storeBeat = RegInit(0.U(2))
    val whole     = beats.map[Referable[Bool]](i => strobes(i).andR).reduce(_ & _)
    val buffered  = RegInit(false.B)
    val wBuffer   = Reg(new AxiWriteDataChannel(128))
    val awSent    = RegInit(false.B)
    val wBeat     = RegInit(0.U(2))
    val wDone     = RegInit(false.B)
    val uncWAccept = uncIsWr & !buffered & !(dwIsUnc & wDone)
    up.w.ready := (state === collect) | uncWAccept
    when(up.w.valid & up.w.ready & (state === collect)) {
      storeData(storeBeat) := up.w.bits.data.asUInt
      strobes(storeBeat)   := up.w.bits.strb
      storeBeat := advance(storeBeat)
      when(up.w.bits.last | (storeBeat === 3.U(2))) {
        storeBeat := 0.U(2)
        state := probe
        when(up.w.bits.last ^ (storeBeat === 3.U(2))) {
          state  := idle
          bValid := true.B
          bId    := req.id
          bResp  := 2.B(2)
        }
      }
    }
    when(up.w.valid & up.w.ready & uncIsWr) {
      buffered := true.B
      wBuffer :<= up.w.bits
    }

    // Arbitrate downstream AW/W/B exclusively between the WB buffer and uncached writes.
    when(downWrOwner === dwNone) {
      when(wbValid & !(takeSnoop & wbHitSnoop)) {
        downWrOwner := dwWb
      }.otherwise {
        when(uncIsWr) {
          downWrOwner := dwUnc
        }
      }
    }
    down.aw.valid      := dwActive & !awSent
    down.aw.bits.addr  := dwIsUnc ? (uncReq.addr, wbAddr)
    down.aw.bits.id    := dwIsUnc ? (uncReq.id, 0.U(idBits))
    down.aw.bits.len   := dwIsUnc ? (uncReq.len, 3.U(8))
    down.aw.bits.size  := dwIsUnc ? (uncReq.size, 4.U(3))
    down.aw.bits.burst := dwIsUnc ? (uncReq.burst, 1.B(2))
    down.w.valid       := (dwIsWb | (dwIsUnc & buffered)) & !wDone
    down.w.bits.data   := dwIsUnc ? (wBuffer.data, wbData(wBeat).asBits)
    down.w.bits.strb   := dwIsUnc ? (wBuffer.strb, 65535.B(16))
    down.w.bits.last   := dwIsUnc ? (wBuffer.last, wBeat === 3.U(2))
    // Register BREADY separately from the independent AW and W handshakes.
    val bReady = RegInit(false.B)
    down.b.ready := bReady
    val awFire = down.aw.valid & down.aw.ready
    val wFire  = down.w.valid & down.w.ready
    val bFire  = down.b.valid & down.b.ready
    val wbDone = dwIsWb & bFire & (down.b.bits.resp === 0.B(2)) & (down.b.bits.id === 0.U(idBits))
    bReady := awSent & wDone & !bFire
    when(awFire) { awSent := true.B }
    when(wFire) {
      wBeat := advance(wBeat)
      wDone := down.w.bits.last
      when(dwIsUnc) { buffered := false.B }
    }
    when(bFire) {
      awSent := false.B
      wBeat  := 0.U(2)
      wDone  := false.B
      when(dwIsUnc) {
        uncState    := uIdle
        downWrOwner := dwNone
        bValid      := true.B
        bId         := uncReq.id
        bResp       := down.b.bits.resp
      }
      when(wbDone) {
        wbValid     := false.B
        downWrOwner := dwNone
      }
    }

    io.backInvReq.valid           := state === sendInv
    io.backInvReq.bits.addr       := victimAddr
    io.backInvReq.bits.invalidate := !snooping | invalidate
    io.backInvResp.ready          := (state === waitInv) & (snooping | !wbValid)
    io.snoopResp.valid            := state === sendSnoop
    io.snoopResp.bits.hit         := snoopHit
    io.snoopResp.bits.dirty       := snoopHit & victimDirty
    for b <- beats do
      io.snoopResp.bits.data(b) := snoopHit ? (victimData(b), 0.U(128))
    when(io.snoopResp.valid & io.snoopResp.ready) { state := idle }
    when(io.backInvReq.valid & io.backInvReq.ready) { state := waitInv }
    val invFire     = io.backInvResp.ready & io.backInvResp.valid
    val l1Dirty     = io.backInvResp.bits.dirty
    val needWrite   = victimDirty | l1Dirty
    val pushWb      = invFire & !snooping & needWrite
    val removed     = invFire & !snooping
    val drop        = removed | (invFire & snooping & invalidate)
    val snoopShared = invFire & snooping & !invalidate
    // Shared snoops transfer dirty ownership to CHI and clear L2 dirty state
    // while retaining the newest L1 data in the shared L2 line.
    val merge       = snoopShared & l1Dirty
    when(invFire) {
      when(l1Dirty) {
        victimDirty := true.B
        for b <- beats do
          victimData(b) := io.backInvResp.bits.data(b)
      }
      when(pushWb) {
        wbValid := true.B
        wbAddr  := victimAddr
        for b <- beats do
          wbData(b) := l1Dirty ? (io.backInvResp.bits.data(b), victimData(b))
      }
      state := snooping ? (sendSnoop, (scanning & needWrite) ? (idle, probe))
    }

    val set      = scanning ? (scanSet, req.addr.asBits.bits(setBits + 5, 6).asUInt)
    val tag      = req.addr.asBits.bits(paBits - 1, setBits + 6).asUInt
    val valid    = Reg(Vec(sets, Bits(8)))
    val dirty    = Reg(Vec(sets, Bits(8)))
    val plru     = Reg(Vec(sets, Bits(7)))
    val present  = valid(set)
    val modified = dirty(set)
    val tree     = plru(set)
    val readEn   = state === probe
    val install  = Wire(Bool())
    val writeEn  = Wire(Bool())
    val writeWay = Wire(UInt(3))
    val dataIn   = Wire(UInt(512))
    val tags     = Wire(Vec(8, UInt(tagBits)))
    val lines    = Wire(Vec(8, UInt(512)))
    val eccIn    = Option.when(parameter.enableEcc)(Wire(UInt(64)))
    val eccLines = Option.when(parameter.enableEcc)(Wire(Vec(8, UInt(64))))
    for w <- ways do
      val selected = writeWay === w.U(3)
      tags(w) := StorageArray(s"l2Tag_w$w", sets, tagBits, set, set, tag, install & selected, readEn, io.clock)
      lines(w) := StorageArray(s"l2Data_w$w", sets, 512, set, set, dataIn, writeEn & selected, readEn, io.clock)
      eccLines.foreach { el =>
        el(w) := StorageArray(s"l2Ecc_w$w", sets, 64, set, set, eccIn.get, writeEn & selected, readEn, io.clock)
      }

    // Tree nodes are numbered in breadth-first order, root at bit zero.
    val right   = tree.bit(0)
    val upper   = right ? (tree.bit(2), tree.bit(1))
    val odd     = right ? (upper ? (tree.bit(6), tree.bit(5)), upper ? (tree.bit(4), tree.bit(3)))
    val replace = Wire(UInt(3))
    val hitWay  = Wire(UInt(3))
    val scanWay = Wire(UInt(3))
    val matches = ways.map[Referable[Bool]](w => present.bit(w) & (tags(w) === tag))
    val hit     = matches.reduce(_ | _)
    replace := (right.asBits ## upper.asBits ## odd.asBits).asUInt
    hitWay  := 0.U(3)
    scanWay := 0.U(3)
    for w <- ways.reverse do
      when(matches(w)) { hitWay := w.U(3) }
      when(!present.bit(w)) { replace := w.U(3) }
      when(present.bit(w)) { scanWay := w.U(3) }

    val readHit   = lookup & (kind === read) & hit
    val readMiss  = lookup & (kind === read) & !hit
    val writeMiss = lookup & (kind === write) & !hit & !whole
    val defer     = (readHit & olderRead) | (readMiss & full)
    allocate := (readMiss & !full) | writeMiss
    when(allocate | defer) { state := idle }
    when(defer) {
      retry := true.B
      saved :<= req
    }

    val filling     = lookup & (kind === fill)
    val staleWb     = parameter.chiInterconnect.B & lookup & (kind === write) & whole & !hit
    val storing     = lookup & (kind === write) & (hit | (whole & !parameter.chiInterconnect.B))
    val replaceLine = (storing | (filling & !fillError)) & !hit
    val evict       = replaceLine & present.andR
    val capture     = evict | (lookup & ((scanning & present.orR) | ((snooping | bypass) & hit)))
    val way         = scanning ? (scanWay, hit ? (hitWay, replace))
    val rawLine     = lines(way).asBits
    val (line, l2EccAnySbe, l2EccAnyDbe, l2EccSyn) =
      if parameter.enableEcc then
        val rawEcc = eccLines.get(way).asBits
        val decs = (0 until 8).map { k =>
          DitDahA3EccCodec.decode64(
            rawLine.bits(k * 64 + 63, k * 64).asUInt,
            rawEcc.bits(k * 8 + 7, k * 8).asUInt
          )
        }
        val corrLine = decs.reverse.map[Referable[Bits]](_.data.asBits).reduce(_ ## _)
        val anySbe   = decs.map(_.sbe).reduce(_ | _)
        val anyDbe   = decs.map(_.dbe).reduce(_ | _)
        val firstSbeSyn = decs.reverse.foldLeft[Referable[UInt]](0.U(8))((acc, d) => d.sbe ? (d.syndrome, acc))
        val firstDbeSyn = decs.reverse.foldLeft[Referable[UInt]](0.U(8))((acc, d) => d.dbe ? (d.syndrome, acc))
        (corrLine, anySbe, anyDbe, anyDbe ? (firstDbeSyn, firstSbeSyn))
      else
        (rawLine, false.B, false.B, 0.U(8))
    when(capture) {
      victimWay   := way
      victimAddr  := (tags(way).asBits ## set.asBits ## 0.B(6)).asUInt
      victimDirty := ways.map[Referable[Bool]](w => modified.bit(w) & (way === w.U(3))).reduce(_ | _)
      snoopHit    := true.B
      for b <- beats do
        victimData(b) := line.bits(b * 128 + 127, b * 128).asUInt
      state := sendInv
    }
    when(lookup & snooping & !hit) {
      snoopHit := false.B
      state    := sendSnoop
    }
    when(lookup & bypass & !hit) {
      uncReq   :<= req
      uncState := (kind === bypassRead) ? (uAr, uW)
      state    := idle
    }
    when(lookup & scanning & !present.orR) {
      scanSet := advance(scanSet)
      state   := probe
      when(scanSet === (sets - 1).U(setBits)) {
        flushing  := false.B
        flushDone := true.B
        state     := idle
      }
    }

    // Retire only after any victim has left the set. The repeated lookup
    // also supplies a fresh tag comparison on the exact cycle of installation.
    retire  := filling & !evict
    install := replaceLine & !evict
    val storeHit        = storing & hit
    val storePartialDbe = storeHit & !whole & l2EccAnyDbe
    val storeDone       = (storing & !evict) | (retire & oldest.isWrite) | staleWb
    val readDone        = (readHit & !olderRead) | (retire & !oldest.isWrite)
    val error           = filling & fillError
    val resultId        = filling ? (oldest.id, req.id)
    val wrResponse      = (error | storePartialDbe) ? (2.B(2), 0.B(2))
    val rdResponse      = (error | (!filling & l2EccAnyDbe)) ? (2.B(2), 0.B(2))
    io.eccEvent.foreach { e =>
      val l2CheckActive = (readHit & !olderRead) | capture | storeHit
      val lineAddr      = (tags(way).asBits ## set.asBits ## 0.B(6)).asUInt
      e.valid       := l2CheckActive & (l2EccAnySbe | l2EccAnyDbe)
      e.uncorrected := l2EccAnyDbe
      e.addrValid   := l2CheckActive & (l2EccAnySbe | l2EccAnyDbe)
      e.addr        := (if paBits == 64 then lineAddr else (0.B(64 - paBits) ## lineAddr.asBits).asUInt)
      e.syndrome    := l2EccSyn
      e.errorCode   := 2.U(8)
      e.sourceId    := 2.U(8)
    }
    when(storeDone) {
      bId    := resultId
      bResp  := wrResponse
      bValid := true.B
      state  := idle
    }
    when(readDone) {
      rId     := resultId
      rResp   := rdResponse
      rValid  := true.B
      rCache  := true.B
      rLine   := filling ? (oldest.line, lineOf(req.addr))
      rSingle := filling ? (oldest.single, req.len === 0.U(8))
      rBeat   := filling ? (oldest.offset, req.addr.asBits.bits(5, 4).asUInt)
      state   := idle
    }
    val data = Wire(Vec(4, UInt(128)))
    for b <- beats do
      val source = filling ? (fillData(b).asBits, line.bits(b * 128 + 127, b * 128))
      when(readDone) { rData(b) := source.asUInt }
      val masked = (15 to 0 by -1).map[Referable[Bits]] { i =>
        val lo = 8 * i
        strobes(b).bit(i) ? (storeData(b).asBits.bits(lo + 7, lo), source.bits(lo + 7, lo))
      }.reduce(_ ## _)
      data(b) := merge ? (io.backInvResp.bits.data(b), storeDone ? (masked.asUInt, source.asUInt))
    dataIn   := (data(3).asBits ## data(2).asBits ## data(1).asBits ## data(0).asBits).asUInt
    eccIn.foreach { ei =>
      val dinBits = dataIn.asBits
      ei := (7 to 0 by -1)
        .map[Referable[Bits]](k => DitDahA3EccCodec.encodeCheck64(dinBits.bits(k * 64 + 63, k * 64).asUInt).asBits)
        .reduce(_ ## _)
        .asUInt
    }
    writeEn  := install | (storeHit & !storePartialDbe) | merge
    writeWay := (merge | drop | snoopShared) ? (victimWay, way)

    val path = way.asBits
    val nextTree = (6 to 0 by -1).map[Referable[Bits]] { node =>
      val child = if node == 0 then 2 else if node < 3 then 1 else 0
      val visit =
        if node == 0 then true.B
        else if node < 3 then path.bit(2) === (node == 2).B
        else path.bits(2, 1) === (node - 3).B(2)
      (visit ? (!path.bit(child), tree.bit(node))).asBits
    }.reduce(_ ## _)
    val wayMask = ways.reverse.map[Referable[Bits]](w => (writeWay === w.U(3)).asBits).reduce(_ ## _)
    when(reset) {
      for s <- 0 until sets do
        valid(s) := 0.B(8)
        dirty(s) := 0.B(8)
        plru(s)  := 0.B(7)
    }.otherwise {
      when(install | storeHit | (readHit & !olderRead)) { plru(set) := nextTree }
      when(install | drop) { valid(set) := drop ? (present & ~wayMask, present | wayMask) }
      when(writeEn | drop | snoopShared) {
        dirty(set) := ((storeDone & !error) | (install & fillDirty)) ? (modified | wayMask, modified & ~wayMask)
      }
    }

    def stable(valid: Referable[Bool], ready: Referable[Bool], payload: Referable[Bits])(using Block) =
      val stalled  = RegInit(false.B)
      val previous = Reg(Bits(payload.width))
      stalled  := valid & !ready
      previous := payload
      !stalled | (valid & (previous === payload))

    def address(bits: Referable[AxiAddrChannel])(using Block) =
      bits.addr.asBits ## bits.id.asBits ## bits.len.asBits ## bits.size.asBits ## bits.burst

    DitDahA3Formal.assume(parameter):
      val w = up.w.bits
      val r = down.r.bits
      val b = down.b.bits
      val sn = io.snoopReq.bits
      val inv = io.backInvResp.bits
      val returned = beats.map[Referable[Bits]](i => inv.data(i).asBits).reduce(_ ## _)
      DitDahA3Formal.assumeActive(stable(up.ar.valid, up.ar.ready, address(ar)), "up_ar_stable")
      DitDahA3Formal.assumeActive(stable(up.aw.valid, up.aw.ready, address(aw)), "up_aw_stable")
      DitDahA3Formal.assumeActive(stable(up.w.valid, up.w.ready, w.data ## w.strb ## w.last.asBits), "up_w_stable")
      DitDahA3Formal.assumeActive(stable(down.r.valid, down.r.ready,
        r.id.asBits ## r.data ## r.resp ## r.last.asBits), "down_r_stable")
      DitDahA3Formal.assumeActive(stable(down.b.valid, down.b.ready, b.id.asBits ## b.resp), "down_b_stable")
      DitDahA3Formal.assumeActive(stable(io.snoopReq.valid, io.snoopReq.ready,
        sn.addr.asBits ## sn.invalidate.asBits), "snoop_request_stable")
      DitDahA3Formal.assumeActive(stable(io.backInvResp.valid, io.backInvResp.ready,
        inv.dirty.asBits ## returned), "invalidation_response_stable")

    DitDahA3Formal.safety(parameter):
      val w = down.w.bits
      val r = up.r.bits
      val b = up.b.bits
      val sn = io.snoopResp.bits
      val inv = io.backInvReq.bits
      val returned = beats.map[Referable[Bits]](i => sn.data(i).asBits).reduce(_ ## _)
      DitDahA3Formal.assertActive(stable(down.ar.valid, down.ar.ready, address(down.ar.bits)), "down_ar_stable")
      DitDahA3Formal.assertActive(stable(down.aw.valid, down.aw.ready, address(down.aw.bits)), "down_aw_stable")
      DitDahA3Formal.assertActive(stable(down.w.valid, down.w.ready,
        w.data ## w.strb ## w.last.asBits), "down_w_stable")
      DitDahA3Formal.assertActive(stable(up.r.valid, up.r.ready,
        r.id.asBits ## r.data ## r.resp ## r.last.asBits), "up_r_stable")
      DitDahA3Formal.assertActive(stable(up.b.valid, up.b.ready, b.id.asBits ## b.resp), "up_b_stable")
      DitDahA3Formal.assertActive(stable(io.snoopResp.valid, io.snoopResp.ready,
        sn.hit.asBits ## sn.dirty.asBits ## returned), "snoop_response_stable")
      DitDahA3Formal.assertActive(stable(io.backInvReq.valid, io.backInvReq.ready,
        inv.addr.asBits ## inv.invalidate.asBits), "invalidation_request_stable")

      val allocated = (tail - head).asBits.bits(ptrBits - 1, 0).asUInt
      val sent     = (issue - head).asBits.bits(ptrBits - 1, 0).asUInt
      DitDahA3Formal.assertActive(io.activeMshrs <= entries.U(4), "mshr_bound")
      for i <- slots do
        val distance = (i.U(ptrBits) - head).asBits.bits(ptrBits - 1, 0).asUInt
        val live = (distance < allocated) | ((head === tail) & pending)
        val out  = (distance < sent) | ((head === issue) & issued(head))
        DitDahA3Formal.assertActive(active(i) === live, s"allocated_slot_$i")
        DitDahA3Formal.assertActive((issued(i) === out) & (!out | live), s"issued_slot_$i")
        for j <- slots if j > i do
          DitDahA3Formal.assertActive(!active(i) | !active(j) | (misses(i).line =/= misses(j).line),
            s"distinct_lines_${i}_$j")
      val occupied  = state =/= idle
      val locked    = (state === sendInv) | (state === waitInv)
      val resident  = ways.map[Referable[Bool]](w => present.bit(w) & (victimWay === w.U(3))).reduce(_ | _)
      val anyIssued = slots.map[Referable[Bool]](i => issued(i)).reduce(_ | _)
      DitDahA3Formal.assertActive(state =/= 7.U(3), "state_legal")
      DitDahA3Formal.assertActive(downWrOwner =/= 3.U(2), "down_wr_owner_legal")
      DitDahA3Formal.assertActive(!locked | resident, "victim_resident")
      DitDahA3Formal.assertActive(!locked | (victimAddr.asBits.bits(5, 0) === 0.B(6)), "victim_addr_aligned")
      DitDahA3Formal.assertActive(!wbValid | (wbAddr.asBits.bits(5, 0) === 0.B(6)), "wb_addr_aligned")
      DitDahA3Formal.assertActive((state =/= collect) | (kind === write), "store_owner")
      DitDahA3Formal.assertActive((state =/= sendSnoop) | snooping, "snoop_resp_owner")
      DitDahA3Formal.assertActive(!dwIsWb | wbValid, "wb_owner_valid")
      DitDahA3Formal.assertActive(!dwIsUnc | uncIsWr, "unc_owner_valid")
      DitDahA3Formal.assertActive((downWrOwner =/= dwNone) | (!awSent & !wDone & !bReady & (wBeat === 0.U(2))), "write_idle_clean")
      DitDahA3Formal.assertActive(!buffered | (uncIsWr & !(dwIsUnc & wDone)), "bypass_data_owner")
      DitDahA3Formal.assertActive(!(awSent | wDone) | dwActive, "write_owner")
      DitDahA3Formal.assertActive(!bReady | (awSent & wDone), "write_channels_complete")
      DitDahA3Formal.assertActive(!uncIsRd | !anyIssued, "unc_rd_no_issued_mshr")
      DitDahA3Formal.assertActive(!uncIsAr | !rValid, "unc_ar_reserves_r")
      DitDahA3Formal.assertActive(!uncIsWr | !bValid, "unc_wr_reserves_b")
      DitDahA3Formal.assertActive(!(uncIsWr & (state === collect)), "unc_wr_no_collect")
      DitDahA3Formal.assertActive(!occupied | !bypass | !uncActive, "bypass_unc_idle")
      val access = occupied & ((kind === read) | (kind === write) | (snooping & (state =/= sendSnoop)))
      DitDahA3Formal.assertActive(!access | !conflict(req.addr), "locked_line")
      DitDahA3Formal.assertActive(!occupied | (kind =/= write) | !full, "store_reserves_slot")
      DitDahA3Formal.assertActive(!occupied | (kind =/= fill) | filled, "fill_has_data")
      DitDahA3Formal.assertActive(!filled | issued(head), "fill_has_owner")
      DitDahA3Formal.assertActive(!occupied | !(bypass | scanning) | (!pending & !uncActive), "drained")
      DitDahA3Formal.assertActive(!occupied | !scanning | !retry, "scan_no_retry")
      DitDahA3Formal.assertActive(
        !rValid | !occupied | ((kind =/= read) & (kind =/= bypassRead) & ((kind =/= fill) | oldest.isWrite)),
        "read_response_reserved"
      )
      DitDahA3Formal.assertActive(
        !bValid | !occupied | ((kind =/= write) & (kind =/= bypassWr) & ((kind =/= fill) | !oldest.isWrite)),
        "write_response_reserved"
      )
      DitDahA3Formal.assertActive(
        !uncIsRd | !occupied | ((kind =/= read) & (kind =/= bypassRead) & ((kind =/= fill) | oldest.isWrite)),
        "unc_rd_exclusive"
      )
      DitDahA3Formal.assertActive(
        !uncIsWr | !occupied | ((kind =/= write) & (kind =/= bypassWr) & ((kind =/= fill) | !oldest.isWrite)),
        "unc_wr_exclusive"
      )
      DitDahA3Formal.assertActive(!readEn | !writeEn, "exclusive_array_access")
      DitDahA3Formal.assertActive(!install | (lookup & !present.andR & !error), "install_in_empty_way")
      // A tag can only become valid on installation. Check the actual tag
      // read ports against every other resident way on that transition.
      for w <- ways do
        DitDahA3Formal.assertActive(!install | !present.bit(w) | (tags(w) =/= tag), s"no_duplicate_tag_$w")
      val walking = (state === probe) | lookup | (state === sendInv) | (state === waitInv)
      DitDahA3Formal.assertActive((scanSet === 0.U(setBits)) | flushing, "scan_owner")
      DitDahA3Formal.assertActive((scanSet === 0.U(setBits)) | (!pending & !retry & !uncActive), "scan_drained")
      DitDahA3Formal.assertActive((scanSet === 0.U(setBits)) | !occupied | snooping | scanning, "scan_fsm_kind")
      DitDahA3Formal.assertActive(!occupied | !scanning | (walking & flushing), "scan_active")
      for s <- 0 until sets do
        DitDahA3Formal.assertActive(!(dirty(s) & ~valid(s)).orR, s"dirty_valid_$s")
        DitDahA3Formal.assertActive((scanSet <= s.U(setBits)) | !valid(s).orR, s"scanned_empty_$s")
      val dirtyLeft = (0 until sets).map[Referable[Bool]](s => dirty(s).orR).reduce(_ | _)
      DitDahA3Formal.assertActive(!io.flushDone | !dirtyLeft, "flush_no_dirty")

    DitDahA3Formal.cover(parameter):
      DitDahA3Formal.coverActive(readHit & !olderRead, "hit")
      DitDahA3Formal.coverActive(retire & !fillError & !oldest.isWrite, "miss_fill")
      DitDahA3Formal.coverActive(wbDone, "dirty_evict_with_backinv")
      DitDahA3Formal.coverActive(pushWb, "wb_buf_push")
      DitDahA3Formal.coverActive(takeSnoop & wbHitSnoop, "snoop_hit_wb_buf")
      DitDahA3Formal.coverActive(invFire & snooping & !needWrite, "snoop_hit_clean")
      DitDahA3Formal.coverActive(merge, "snoop_hit_dirty_l1_merge")
      DitDahA3Formal.coverActive((rFire & uncIsR) | (bFire & dwIsUnc), "uncached_bypass")
      DitDahA3Formal.coverActive(io.flushDone, "flush_clean")
