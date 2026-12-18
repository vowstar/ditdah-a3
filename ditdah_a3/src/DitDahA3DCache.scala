// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.Block

/** Byte enables and write data are already positioned within the addressed dword. */
class DCacheReq(addrBits: Int, reqIdBits: Int) extends Bundle:
  val isWrite  = Aligned(Bool())
  val uncached = Aligned(Bool())
  val addr     = Aligned(UInt(addrBits))
  val size     = Aligned(UInt(2))
  val wmask    = Aligned(UInt(8))
  val wdata    = Aligned(UInt(64))
  val reqId    = Aligned(UInt(reqIdBits))

class DCacheResp(reqIdBits: Int) extends Bundle:
  val isWrite  = Aligned(Bool())
  val reqId    = Aligned(UInt(reqIdBits))
  val rdata    = Aligned(UInt(64))
  val busError = Aligned(Bool())

class DitDahA3DCacheIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock     = Flipped(Clock())
  val reset     = Flipped(Reset())
  val reqIdBits = math.max(parameter.lqIdxBits, parameter.sqIdxBits) + 1
  val req       = Flipped(new Decoupled(new DCacheReq(parameter.physicalAddressBits, reqIdBits)))
  val resp      = Aligned(new Decoupled(new DCacheResp(reqIdBits)))
  val flushReq  = Flipped(Bool())
  val flushDone = Aligned(Bool())
  val busy      = Aligned(Bool())
  val axi       = Aligned(new AxiMasterBundle(parameter.physicalAddressBits, parameter.axiDataBits, parameter.axiIdBits))

private class DCacheMiss(addrBits: Int, reqIdBits: Int) extends Bundle:
  val line    = Aligned(UInt(addrBits - 6))
  val word    = Aligned(UInt(3))
  val isWrite = Aligned(Bool())
  val wmask   = Aligned(UInt(8))
  val wdata   = Aligned(UInt(64))
  val reqId   = Aligned(UInt(reqIdBits))

@generator
object DitDahA3DCache extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3DCacheIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3DCache"

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3DCacheIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    require(parameter.axiDataBits == 128, "Data cache requires 128-bit beats")
    val addrBits = parameter.physicalAddressBits
    val idBits   = math.max(parameter.lqIdxBits, parameter.sqIdxBits) + 1
    val axiId    = 0.U(parameter.axiIdBits)
    val axi      = io.axi
    val req      = Reg(new DCacheReq(addrBits, idBits))
    val accept   = io.req.valid & io.req.ready
    when(accept) { req :<= io.req.bits }

    // A lookup reserves the response slot for the following cycle. Misses release
    // that reservation and compete for the slot again at retirement.
    val resp      = Reg(new DCacheResp(idBits))
    val respValid = RegInit(false.B)
    val space     = !respValid | io.resp.ready
    io.resp.valid := respValid
    io.resp.bits :<= resp
    when(io.resp.ready) { respValid := false.B }

    def respond(
      write: Referable[Bool], id: Referable[UInt], data: Referable[UInt], error: Referable[Bool]
    )(using Block): Unit =
      respValid     := true.B
      resp.isWrite  := write
      resp.reqId    := id
      resp.rdata    := (write | error) ? (0.U(64), data)
      resp.busError := error

    // A level request is acknowledged once. Pulses during the drain coalesce.
    val flushHeld    = RegInit(false.B)
    val flushing     = RegInit(false.B)
    val flushDone    = RegInit(false.B)
    val finishFlush  = Wire(Bool())
    val requestFlush = io.flushReq & !flushHeld
    flushHeld    := io.flushReq
    flushDone    := finishFlush
    io.flushDone := flushDone
    when(requestFlush) { flushing := true.B }
    when(finishFlush) { flushing := false.B }

    // Uncached transactions serialize with older requests, including their responses.
    val direct     = RegInit(false.B)
    val readSent   = RegInit(false.B)
    val writeback  = Wire(Bool())
    val writing    = writeback | (direct & req.isWrite)
    val awSent     = RegInit(false.B)
    val wDone      = RegInit(false.B)
    val wBeat      = RegInit(0.U(2))
    // Address bits 2:0 are already reflected in the dword mask and data.
    val highLane   = req.addr.asBits.bit(3)
    val size       = req.size.asBits.pad(3).asUInt
    val canAccept  = !io.reset.asBool & !io.flushReq & !flushing & !direct & space &
      (!io.req.bits.uncached | !respValid)
    val busy       = flushing | requestFlush | direct | respValid

    axi.ar.valid      := direct & !req.isWrite & !readSent
    axi.ar.bits.addr  := req.addr
    axi.ar.bits.id    := axiId
    axi.ar.bits.len   := 0.U(8)
    axi.ar.bits.size  := size
    axi.ar.bits.burst := 1.B(2)
    axi.r.ready       := direct & readSent

    // AW and W progress independently, including when all data precedes AW.
    axi.aw.valid      := writing & !awSent
    axi.aw.bits.addr  := req.addr
    axi.aw.bits.id    := axiId
    axi.aw.bits.len   := 0.U(8)
    axi.aw.bits.size  := size
    axi.aw.bits.burst := 1.B(2)
    axi.w.valid       := writing & !wDone
    axi.w.bits.data   := highLane ? (req.wdata.asBits ## 0.B(64), 0.B(64) ## req.wdata.asBits)
    axi.w.bits.strb   := highLane ? (req.wmask.asBits ## 0.B(8), 0.B(8) ## req.wmask.asBits)
    axi.w.bits.last   := true.B
    axi.b.ready       := writing & awSent & wDone

    val arFire = axi.ar.valid & axi.ar.ready
    val rFire  = axi.r.valid & axi.r.ready
    val awFire = axi.aw.valid & axi.aw.ready
    val wFire  = axi.w.valid & axi.w.ready
    val bFire  = axi.b.valid & axi.b.ready
    val rError = (axi.r.bits.resp =/= 0.B(2)) | (axi.r.bits.id =/= axiId)
    val bError = (axi.b.bits.resp =/= 0.B(2)) | (axi.b.bits.id =/= axiId)

    when(awFire) { awSent := true.B }
    when(wFire) {
      wDone := axi.w.bits.last
      wBeat := (wBeat + 1.U(2)).asBits.bits(1, 0).asUInt
    }
    when(bFire) {
      awSent := false.B
      wDone  := false.B
      wBeat  := 0.U(2)
    }
    when(direct & arFire) { readSent := true.B }
    when(direct & rFire) {
      val data = highLane ? (axi.r.bits.data.bits(127, 64), axi.r.bits.data.bits(63, 0))
      respond(false.B, req.reqId, data.asUInt, rError | !axi.r.bits.last)
      readSent := false.B
      direct   := false.B
    }
    when(direct & bFire) {
      respond(true.B, req.reqId, 0.U(64), bError)
      direct := false.B
    }

    if parameter.l1DBytes == 0 then
      writeback    := false.B
      io.req.ready := canAccept
      io.busy      := busy
      finishFlush  := flushing & !direct & !respValid
      when(accept) { direct := true.B }
    else
      val sets     = parameter.l1DSets
      val setBits  = Integer.numberOfTrailingZeros(sets)
      val tagBits  = addrBits - 6 - setBits
      val ways     = 0 until parameter.l1DWays
      val entries  = parameter.l1DMshrEntries
      val ptrBits  = parameter.mshrIdxBits
      val slots    = 0 until entries

      // One AXI ID permits multiple outstanding bursts with ordered returns.
      // Allocate, issue and retire advance independently around the same ring.
      val misses   = Reg(Vec(entries, new DCacheMiss(addrBits, idBits)))
      val active   = Reg(Vec(entries, Bool()))
      val issued   = Reg(Vec(entries, Bool()))
      val tail     = RegInit(0.U(ptrBits))
      val issue    = RegInit(0.U(ptrBits))
      val head     = RegInit(0.U(ptrBits))
      val oldest   = misses(head)
      val pending  = active(head)
      val lookup   = RegInit(false.B)
      val deferred = RegInit(false.B)
      val incoming = io.req.bits.addr.asBits.bits(addrBits - 1, 6).asUInt
      val conflict = slots.map[Referable[Bool]](i => active(i) & (misses(i).line === incoming)).reduce(_ | _)
      val allocate = Wire(Bool())
      val retire   = Wire(Bool())

      def advance(ptr: Referable[UInt])(using Block) =
        (ptr + 1.U(ptrBits)).asBits.bits(ptrBits - 1, 0).asUInt

      when(io.reset.asBool) {
        for i <- slots do
          active(i) := false.B
          issued(i) := false.B
      }.otherwise {
        when(allocate) {
          val entry = misses(tail)
          entry.line    := req.addr.asBits.bits(addrBits - 1, 6).asUInt
          entry.word    := req.addr.asBits.bits(5, 3).asUInt
          entry.isWrite := req.isWrite
          entry.wmask   := req.wmask
          entry.wdata   := req.wdata
          entry.reqId   := req.reqId
          active(tail)  := true.B
          tail          := advance(tail)
        }
        when(arFire & !direct) {
          issued(issue) := true.B
          issue         := advance(issue)
        }
        when(retire) {
          active(head) := false.B
          issued(head) := false.B
          head         := advance(head)
        }
      }

      // Hold the next burst off at R until the complete head line is consumed.
      val refill    = Reg(Vec(4, UInt(128)))
      val rBeat     = RegInit(0.U(2))
      val filled    = RegInit(false.B)
      val fillError = RegInit(false.B)
      when(!direct) {
        axi.ar.valid     := active(issue) & !issued(issue)
        axi.ar.bits.addr := (misses(issue).line.asBits ## 0.B(6)).asUInt
        axi.ar.bits.len  := 3.U(8)
        axi.ar.bits.size := 4.U(3)
        axi.r.ready      := issued(head) & !filled
      }
      when(rFire & !direct) {
        refill(rBeat) := axi.r.bits.data.asUInt
        fillError := fillError | rError | (axi.r.bits.last ^ (rBeat === 3.U(2)))
        rBeat     := (rBeat + 1.U(2)).asBits.bits(1, 0).asUInt
        filled    := axi.r.bits.last
      }
      when(retire) {
        filled    := false.B
        fillError := false.B
        rBeat     := 0.U(2)
      }

      // A victim is chosen only after its replacement has arrived intact.
      // Keep the old line resident and locked until a successful write response.
      val idle        = 0.U(3)
      val readVictim  = 1.U(3)
      val evict       = 2.U(3)
      val evicted     = 3.U(3)
      val cleanAlias  = 4.U(3)
      val cleanFlush  = 5.U(3)
      val state       = RegInit(0.U(3))
      val victimWay   = Reg(UInt(2))
      val victimLine  = Reg(UInt(addrBits - 6))
      val victimData  = Reg(Vec(4, UInt(128)))
      val evictError  = RegInit(false.B)
      val scanSet     = RegInit(0.U(setBits))
      val scanning    = flushing & !pending & !lookup & !deferred & !direct & !respValid & (state === idle)
      val locked      = (state === evict) & (victimLine === incoming)
      val canLookup   = ((state === idle) & !filled) | (state === evict)

      io.req.ready := canAccept & canLookup & !lookup & !deferred & !conflict & !locked &
        (!io.req.bits.uncached | !pending)
      io.busy := busy | pending | lookup | deferred | (state =/= idle)
      lookup := accept

      writeback := (state === evict) | (state === cleanAlias) | (state === cleanFlush)
      when(writeback) {
        axi.aw.bits.addr := (victimLine.asBits ## 0.B(6)).asUInt
        axi.aw.bits.len  := 3.U(8)
        axi.aw.bits.size := 4.U(3)
        axi.w.bits.data  := victimData(wBeat).asBits
        axi.w.bits.strb  := 65535.B(16)
        axi.w.bits.last  := wBeat === 3.U(2)
      }

      // Metadata is read for exactly one of lookup, retirement or flush.
      val lookupSet = req.addr.asBits.bits(setBits + 5, 6).asUInt
      val lookupTag = req.addr.asBits.bits(addrBits - 1, setBits + 6).asUInt
      val fillSet   = oldest.line.asBits.bits(setBits - 1, 0).asUInt
      val fillTag   = oldest.line.asBits.bits(addrBits - 7, setBits).asUInt
      val set       = (lookup | (state === cleanAlias)) ? (lookupSet, pending ? (fillSet, scanSet))
      val valid     = ways.map(_ => Reg(Vec(sets, Bool())))
      val dirty     = ways.map(_ => Reg(Vec(sets, Bool())))
      val plru      = Reg(Vec(sets, UInt(3)))
      val tree      = plru(set).asBits
      val wayValid  = Wire(Vec(4, Bool()))
      val wayDirty  = Wire(Vec(4, Bool()))
      val replace   = Wire(UInt(2))
      val flushWay  = Wire(UInt(2))

      // Each tree bit points at the less recently used child. Prefer an empty way.
      replace  := (tree.bit(2).asBits ## (tree.bit(2) ? (tree.bit(1), tree.bit(0))).asBits).asUInt
      flushWay := 0.U(2)
      for w <- ways.reverse do
        wayValid(w) := valid(w)(set)
        wayDirty(w) := dirty(w)(set)
        when(!wayValid(w)) { replace := w.U(2) }
        when(wayDirty(w)) { flushWay := w.U(2) }
      val hasDirty   = ways.map[Referable[Bool]](w => wayDirty(w)).reduce(_ | _)
      val resolve    = filled & !lookup & space
      val needVictim = resolve & (state === idle) & !fillError & wayDirty(replace)
      val readOld    = needVictim | (scanning & hasDirty)
      val fillWay    = (state === evicted) ? (victimWay, replace)
      val failed     = fillError | ((state === evicted) & evictError)
      retire := resolve & (((state === idle) & !needVictim) | (state === evicted))
      val install = retire & !failed

      // Accept and readOld are the only SRAM reads. Their results are used one
      // cycle later. Neither read can coincide with a hit write or installation.
      val readSet   = accept ? (io.req.bits.addr.asBits.bits(setBits + 5, 6).asUInt, set)
      val readEn    = accept | readOld
      val writeEn   = Wire(Bool())
      val writeWay  = Wire(UInt(2))
      val writeLine = Wire(UInt(512))
      val tags      = Wire(Vec(4, UInt(tagBits)))
      val lines     = Wire(Vec(4, UInt(512)))
      for w <- ways do
        val selected = writeWay === w.U(2)
        tags(w) := StorageArray(s"l1dTag_w$w", sets, tagBits, readSet, set, fillTag,
          install & selected, readEn, io.clock)
        lines(w) := StorageArray(s"l1dData_w$w", sets, 512, readSet, set, writeLine,
          writeEn & selected, readEn, io.clock)

      val matches = ways.map[Referable[Bool]](w => wayValid(w) & (tags(w) === lookupTag))
      val hit     = matches.reduce(_ | _)
      val hitWay  = Wire(UInt(2))
      hitWay := 0.U(2)
      for w <- ways do
        when(matches(w)) { hitWay := w.U(2) }
      val cacheHit  = lookup & !req.uncached & hit
      val cacheMiss = lookup & !req.uncached & !hit

      // A miss discovered with a full ring stays in the lookup register until
      // the head retires. A hit needs no free entry, even with every AR issued.
      allocate := (cacheMiss | deferred) & !active(tail)
      deferred := (cacheMiss | deferred) & active(tail)

      val aliasLookup = lookup & req.uncached
      val aliasDirty  = aliasLookup & hit & wayDirty(hitWay)
      val aliasDone   = (state === cleanAlias) & bFire
      val dropAlias   = (aliasLookup & hit & !wayDirty(hitWay)) | (aliasDone & !bError)
      val aliasWay    = aliasDone ? (victimWay, hitWay)
      when((aliasLookup & !aliasDirty) | (aliasDone & !bError)) {
        direct := true.B
      }
      when(aliasDone) {
        state := idle
        when(bError) { respond(req.isWrite, req.reqId, 0.U(64), true.B) }
      }

      when(readOld) {
        victimWay := scanning ? (flushWay, replace)
        state     := readVictim
      }
      val capture = state === readVictim
      val dataWay = capture ? (victimWay, hitWay)
      val line    = lines(dataWay).asBits
      when(capture | aliasDirty) {
        victimLine := (tags(dataWay).asBits ## set.asBits).asUInt
        for b <- 0 until 4 do
          victimData(b) := line.bits(128 * b + 127, 128 * b).asUInt
        state := pending ? (evict, cleanFlush)
        when(aliasDirty) {
          victimWay := hitWay
          state     := cleanAlias
        }
      }
      when((state === evict) & bFire) {
        evictError := bError
        state      := evicted
      }

      // There is no flush error channel. Retry the buffered line on a failed B
      // and acknowledge only when every set has been drained successfully.
      val flushed = (state === cleanFlush) & bFire & !bError
      when(flushed) { state := idle }
      finishFlush := scanning & !hasDirty & (scanSet === (sets - 1).U(setBits))
      when(scanning & !hasDirty) {
        scanSet := (scanSet + 1.U(setBits)).asBits.bits(setBits - 1, 0).asUInt
      }

      // Share one byte-merge path between a store hit and a write allocation.
      val fillLine = refill(3).asBits ## refill(2).asBits ## refill(1).asBits ## refill(0).asBits
      val source   = retire ? (fillLine, line)
      val word     = retire ? (oldest.word, req.addr.asBits.bits(5, 3).asUInt)
      val isWrite  = retire ? (oldest.isWrite, req.isWrite)
      val mask     = retire ? (oldest.wmask, req.wmask)
      val data     = retire ? (oldest.wdata, req.wdata)
      val words    = Wire(Vec(8, UInt(64)))
      for i <- 0 until 8 do
        words(i) := source.bits(i * 64 + 63, i * 64).asUInt
      val rdata = words(word)
      val merged = (7 to 0 by -1).map[Referable[Bits]] { i =>
        mask.asBits.bit(i) ? (data.asBits.bits(8 * i + 7, 8 * i), rdata.asBits.bits(8 * i + 7, 8 * i))
      }.reduce(_ ## _)
      writeLine := (7 to 0 by -1).map[Referable[Bits]] { i =>
        (isWrite & (word === i.U(3))) ? (merged, words(i).asBits)
      }.reduce(_ ## _).asUInt
      writeEn  := install | (cacheHit & req.isWrite)
      writeWay := install ? (fillWay, hitWay)

      when(cacheHit) { respond(req.isWrite, req.reqId, rdata, false.B) }
      when(retire) {
        respond(oldest.isWrite, oldest.reqId, rdata, failed)
        state := idle
      }

      val right = writeWay.asBits.bit(1)
      val other = !writeWay.asBits.bit(0)
      val nextTree = (!right).asBits ## (right ? (other, tree.bit(1))).asBits ##
        (right ? (tree.bit(0), other)).asBits
      when(io.reset.asBool | finishFlush) {
        for s <- 0 until sets do
          plru(s) := 0.U(3)
          for w <- ways do
            valid(w)(s) := false.B
            dirty(w)(s) := false.B
      }.otherwise {
        when(cacheHit | install) { plru(set) := nextTree.asUInt }
        for w <- ways do
          when(writeEn & (writeWay === w.U(2))) {
            valid(w)(set) := true.B
            dirty(w)(set) := isWrite
          }
          when(dropAlias & (aliasWay === w.U(2))) {
            valid(w)(set) := false.B
            dirty(w)(set) := false.B
          }
          when(flushed & (victimWay === w.U(2))) { dirty(w)(set) := false.B }
      }

      DitDahA3Formal.safety(parameter):
        // The issued prefix and the allocated prefix start at the same head.
        // When pointers coincide, the head bit distinguishes full from empty.
        val allocatedCount = (tail - head).asBits.bits(ptrBits - 1, 0).asUInt
        val issuedCount    = (issue - head).asBits.bits(ptrBits - 1, 0).asUInt
        val lookupLine     = req.addr.asBits.bits(addrBits - 1, 6).asUInt
        for i <- slots do
          val distance = (i.U(ptrBits) - head).asBits.bits(ptrBits - 1, 0).asUInt
          val allocatedSlot = (distance < allocatedCount) | ((head === tail) & pending)
          val issuedSlot    = (distance < issuedCount) | ((head === issue) & issued(head))
          DitDahA3Formal.assertActive(!(active(i) ^ allocatedSlot), s"allocated_slot_$i")
          DitDahA3Formal.assertActive(!(issued(i) ^ issuedSlot) & (!issued(i) | active(i)), s"issued_slot_$i")
          DitDahA3Formal.assertActive(!(lookup | deferred) | !active(i) | (lookupLine =/= misses(i).line),
            s"lookup_distinct_$i")
        DitDahA3Formal.assertActive(!filled | issued(head), "refill_has_owner")
        DitDahA3Formal.assertActive(!direct | (!pending & !lookup & !deferred & (state === idle)),
          "bypass_exclusive")
        DitDahA3Formal.assertActive(!lookup | (!respValid & !deferred &
          ((state === idle) | (state === evict) | (state === evicted))), "lookup_reserves_response")
        DitDahA3Formal.assertActive(!lookup | !req.uncached | (!pending & (state === idle)), "alias_drained")
        DitDahA3Formal.assertActive(!((state === cleanAlias) | (state === cleanFlush)) |
          (!pending & !deferred & !respValid), "cleaning_exclusive")
        DitDahA3Formal.assertActive(!((state === evict) | (state === evicted)) | filled, "victim_has_replacement")
        DitDahA3Formal.assertActive((state =/= readVictim) | (pending & filled) |
          (!pending & !deferred & !respValid), "victim_read_owner")
        for i <- slots; j <- slots if i < j do
          DitDahA3Formal.assertActive(
            !active(i) | !active(j) | (misses(i).line =/= misses(j).line), s"distinct_miss_${i}_$j"
          )
        for w <- ways do
          val invalidDirty = (0 until sets).map[Referable[Bool]](s => dirty(w)(s) & !valid(w)(s)).reduce(_ | _)
          DitDahA3Formal.assertActive(!invalidDirty, s"dirty_implies_valid_$w")
        DitDahA3Formal.assertActive(!readEn | !writeEn, "exclusive_array_access")
        DitDahA3Formal.assertActive(!install | !fillError, "refill_integrity")

      DitDahA3Formal.cover(parameter):
        DitDahA3Formal.coverActive(cacheHit, "cache_hit")
        DitDahA3Formal.coverActive(cacheHit & pending, "hit_under_miss")
        DitDahA3Formal.coverActive(allocate & pending, "miss_under_miss")
        DitDahA3Formal.coverActive(install, "miss_refilled")
        DitDahA3Formal.coverActive((state === evict) & bFire & !bError, "dirty_victim_written")

    def stable(valid: Referable[Bool], ready: Referable[Bool], payload: Referable[Bits])(using Block) =
      val stalled  = RegInit(false.B)
      val previous = Reg(Bits(payload.width))
      stalled  := valid & !ready
      previous := payload
      !stalled | (valid & (previous === payload))

    DitDahA3Formal.assume(parameter):
      val rPayload = axi.r.bits.data ## axi.r.bits.id.asBits ## axi.r.bits.resp ## axi.r.bits.last.asBits
      val bPayload = axi.b.bits.id.asBits ## axi.b.bits.resp
      DitDahA3Formal.assumeActive(stable(axi.r.valid, axi.r.ready, rPayload), "r_stable")
      DitDahA3Formal.assumeActive(stable(axi.b.valid, axi.b.ready, bPayload), "b_stable")

      // Outstanding reads share one burst length because bypass drains the ring.
      val countBits = parameter.mshrIdxBits + 1
      val reads     = RegInit(0.U(countBits))
      val lastBeat  = RegInit(0.U(8))
      val beat      = RegInit(0.U(8))
      val rLast     = rFire & axi.r.bits.last
      when(arFire) { lastBeat := axi.ar.bits.len }
      when(arFire & !rLast) { reads := (reads + 1.U(countBits)).asBits.bits(countBits - 1, 0).asUInt }
      when(!arFire & rLast) { reads := (reads - 1.U(countBits)).asBits.bits(countBits - 1, 0).asUInt }
      when(rFire) {
        beat := axi.r.bits.last ? (0.U(8), (beat + 1.U(8)).asBits.bits(7, 0).asUInt)
      }
      DitDahA3Formal.assumeActive(!axi.r.valid | ((reads =/= 0.U(countBits)) &
        (axi.r.bits.id === axiId) & !(axi.r.bits.last ^ (beat === lastBeat))), "r_matches_burst")

      val addressSeen = RegInit(false.B)
      val dataSeen    = RegInit(false.B)
      when(awFire) { addressSeen := true.B }
      when(wFire & axi.w.bits.last) { dataSeen := true.B }
      when(bFire) {
        addressSeen := false.B
        dataSeen    := false.B
      }
      DitDahA3Formal.assumeActive(!axi.b.valid | (addressSeen & dataSeen & (axi.b.bits.id === axiId)),
        "b_follows_address_and_data")

    DitDahA3Formal.safety(parameter):
      val ar = axi.ar.bits
      val aw = axi.aw.bits
      val arPayload = ar.addr.asBits ## ar.id.asBits ## ar.len.asBits ## ar.size.asBits ## ar.burst
      val awPayload = aw.addr.asBits ## aw.id.asBits ## aw.len.asBits ## aw.size.asBits ## aw.burst
      val wPayload  = axi.w.bits.data ## axi.w.bits.strb ## axi.w.bits.last.asBits
      val result    = resp.isWrite.asBits ## resp.reqId.asBits ## resp.rdata.asBits ## resp.busError.asBits
      DitDahA3Formal.assertActive(!direct | !respValid, "bypass_reserves_response")
      DitDahA3Formal.assertActive(!readSent | (direct & !req.isWrite), "single_read_outstanding")
      DitDahA3Formal.assertActive(writing | (!awSent & !wDone & (wBeat === 0.U(2))), "write_has_owner")
      DitDahA3Formal.assertActive(stable(axi.ar.valid, axi.ar.ready, arPayload), "ar_stable")
      DitDahA3Formal.assertActive(stable(axi.aw.valid, axi.aw.ready, awPayload), "aw_stable")
      DitDahA3Formal.assertActive(stable(axi.w.valid, axi.w.ready, wPayload), "w_stable")
      DitDahA3Formal.assertActive(stable(io.resp.valid, io.resp.ready, result), "response_stable")

    DitDahA3Formal.cover(parameter):
      DitDahA3Formal.coverActive(direct & (rFire | bFire), "uncached_completed")
