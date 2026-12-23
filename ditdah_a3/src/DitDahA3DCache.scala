// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

/** Byte enables and write data are already positioned within the addressed dword. */
class DCacheReq(addrBits: Int, reqIdBits: Int) extends Bundle:
  val isWrite  = Aligned(Bool())
  val isSc     = Aligned(Bool())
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
  val scFailed = Aligned(Bool())

class DCacheReadReq(addrBits: Int, reqIdBits: Int) extends Bundle:
  val addr  = Aligned(UInt(addrBits))
  val reqId = Aligned(UInt(reqIdBits))

class DCacheReadResp(reqIdBits: Int) extends Bundle:
  val reqId = Aligned(UInt(reqIdBits))
  val rdata = Aligned(UInt(64))
  val miss  = Aligned(Bool())

class DCacheSpecLoadReq(parameter: DitDahA3Parameter) extends Bundle:
  val valid    = Aligned(Bool())
  val vaddrLow = Aligned(UInt(14))

class DCacheSpecLoadChk(parameter: DitDahA3Parameter) extends Bundle:
  val valid = Aligned(Bool())
  val paddr = Aligned(UInt(parameter.physicalAddressBits))

class DCacheSpecLoadResp extends Bundle:
  val hit   = Aligned(Bool())
  val rdata = Aligned(UInt(64))

class DitDahA3DCacheIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock         = Flipped(Clock())
  val reset         = Flipped(Reset())
  val reqIdBits     = math.max(parameter.lqIdxBits, parameter.sqIdxBits) + 1
  val req           = Flipped(new Decoupled(new DCacheReq(parameter.physicalAddressBits, reqIdBits)))
  val resp          = Aligned(new Decoupled(new DCacheResp(reqIdBits)))
  val req1          = Flipped(new Decoupled(new DCacheReadReq(parameter.physicalAddressBits, reqIdBits)))
  val resp1         = Aligned(new Decoupled(new DCacheReadResp(reqIdBits)))
  val specLd0   = Flipped(new DCacheSpecLoadReq(parameter))
  val specLd1   = Flipped(new DCacheSpecLoadReq(parameter))
  val specChk0  = Flipped(new DCacheSpecLoadChk(parameter))
  val specChk1  = Flipped(new DCacheSpecLoadChk(parameter))
  val specResp0 = Aligned(new DCacheSpecLoadResp)
  val specResp1 = Aligned(new DCacheSpecLoadResp)
  val flushReq      = Flipped(Bool())
  val flushDone     = Aligned(Bool())
  val busy          = Aligned(Bool())
  val axi           = Aligned(new AxiMasterBundle(parameter.physicalAddressBits, parameter.axiDataBits, parameter.axiIdBits))
  private val hasCoherence = parameter.chiInterconnect || parameter.l2CacheBytes > 0
  val backInvReq    = Option.when(hasCoherence)(Flipped(new Decoupled(new L2BackInvReq(parameter.physicalAddressBits))))
  val backInvResp   = Option.when(hasCoherence)(Aligned(new Decoupled(new L2BackInvResp)))
  val amoLock       = Option.when(hasCoherence)(Flipped(Bool()))
  val snoopInvValid = Option.when(hasCoherence)(Aligned(Bool()))
  val snoopInvAddr  = Option.when(hasCoherence)(Aligned(UInt(parameter.physicalAddressBits)))
  val eccEvent      = Option.when(parameter.enableEcc)(Aligned(new DitDahA3ReriEvent))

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

  private def encodeEccBeat128(beat: Referable[UInt])(using
    Arena, Context, Block, InstanceContext
  ): Referable[UInt] =
    val beatBits = beat.asBits
    val loChk    = DitDahA3EccCodec.encodeCheck64(beatBits.bits(63, 0).asUInt)
    val hiChk    = DitDahA3EccCodec.encodeCheck64(beatBits.bits(127, 64).asUInt)
    (hiChk.asBits ## loChk.asBits).asUInt

  private def wireEccArrays(
    sets: Int,
    w: Int,
    readSet: Referable[UInt],
    read1Set: Referable[UInt],
    dataWrSet: Referable[UInt],
    eccWrBeats: Referable[Vec[UInt]],
    dataWrBeatEn: Referable[Vec[Bool]],
    dataSelected: Referable[Bool],
    readBeatEn: Seq[Referable[Bool]],
    read1BeatEn: Seq[Referable[Bool]],
    clock: Referable[Clock]
  )(using Arena, Context, Block, InstanceContext): (Referable[UInt], Referable[UInt]) =
    val p0EccBeats = (0 until 4).map { b =>
      StorageArray(s"l1dEcc_w${w}_b$b", sets, 16, readSet, dataWrSet, eccWrBeats(b),
        dataWrBeatEn(b) & dataSelected, readBeatEn(b), clock)
    }
    val p1EccBeats = (0 until 4).map { b =>
      StorageArray(s"l1dEcc1_w${w}_b$b", sets, 16, read1Set, dataWrSet, eccWrBeats(b),
        dataWrBeatEn(b) & dataSelected, read1BeatEn(b), clock)
    }
    (
      (p0EccBeats(3).asBits ## p0EccBeats(2).asBits ## p0EccBeats(1).asBits ## p0EccBeats(0).asBits).asUInt,
      (p1EccBeats(3).asBits ## p1EccBeats(2).asBits ## p1EccBeats(1).asBits ## p1EccBeats(0).asBits).asUInt
    )

  private def wireCachedSafety(
    parameter: DitDahA3Parameter,
    io: Interface[DitDahA3DCacheIO],
    addrBits: Int,
    sets: Int,
    setBits: Int,
    ptrBits: Int,
    slots: Range,
    ways: Range,
    autonomousFill: Boolean,
    hasCoherence: Boolean,
    head: Referable[UInt],
    tail: Referable[UInt],
    issue: Referable[UInt],
    pending: Referable[Bool],
    active: Referable[Vec[Bool]],
    issued: Referable[Vec[Bool]],
    misses: Referable[Vec[DCacheMiss]],
    oldest: Referable[DCacheMiss],
    lookup: Referable[Bool],
    deferred: Referable[Bool],
    lookupLine: Referable[UInt],
    lookupDw: Referable[UInt],
    filled: Referable[Bool],
    headActiveReg: Referable[Bool],
    headSet: Referable[UInt],
    headPrefetch: Referable[Bool],
    headKilled: Referable[Bool],
    isPrefetch: Option[Referable[Vec[Bool]]],
    direct: Referable[Bool],
    state: Referable[UInt],
    idle: Referable[UInt],
    evict: Referable[UInt],
    evicted: Referable[UInt],
    cleanAlias: Referable[UInt],
    cleanFlush: Referable[UInt],
    readVictim: Referable[UInt],
    respValid: Referable[Bool],
    reqUncached: Referable[Bool],
    reqIsWrite: Referable[Bool],
    valid: Seq[Referable[Vec[Bool]]],
    dirty: Seq[Referable[Vec[Bool]]],
    install: Referable[Bool],
    stWrValid: Referable[Bool],
    stWrFire: Referable[Bool],
    s1WrActive: Referable[Bool],
    stWrAged: Referable[Bool],
    readEn: Referable[Bool],
    read1En: Referable[Bool],
    readBeatEn: Seq[Referable[Bool]],
    read1BeatEn: Seq[Referable[Bool]],
    dataWrBeatEn: Referable[Vec[Bool]],
    spec0Accept: Referable[Bool],
    spec1Accept: Referable[Bool],
    readOld: Referable[Bool],
    snoopAccept: Referable[Bool],
    spec0Beat: Referable[UInt],
    spec1Beat: Referable[UInt],
    stWrBeat: Referable[UInt],
    spec0S1Valid: Referable[Bool],
    spec1S1Valid: Referable[Bool],
    spec0S1Set: Referable[UInt],
    spec1S1Set: Referable[UInt],
    p1Valid: Referable[Bool],
    p1HoldValid: Referable[Bool],
    p1Hit: Referable[Bool],
    p1Dw: Referable[UInt],
    flushActive: Referable[Bool],
    invSpec0: Referable[Bool],
    invSpec1: Referable[Bool],
    writeEn: Referable[Bool],
    set: Referable[UInt],
    fillSet: Referable[UInt],
    dropAlias: Referable[Bool],
    cacheHit: Referable[Bool],
    fillError: Referable[Bool],
    retire: Referable[Bool],
    space: Referable[Bool],
    scMiss: Referable[Bool],
    allocate: Referable[Bool],
    snoopState: Referable[UInt],
    snoopCompare: Referable[UInt],
    refillInv: Referable[Bool]
  )(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope, Seq[LayerTree],
    DitDahA3UnitLayers, sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    DitDahA3Formal.safety(parameter):
      val allocatedCount = (tail - head).asBits.bits(ptrBits - 1, 0).asUInt
      val issuedCount    = (issue - head).asBits.bits(ptrBits - 1, 0).asUInt
      for i <- slots do
        val distance      = (i.U(ptrBits) - head).asBits.bits(ptrBits - 1, 0).asUInt
        val allocatedSlot = (distance < allocatedCount) | ((head === tail) & pending)
        val issuedSlot    = (distance < issuedCount) | ((head === issue) & issued(head))
        DitDahA3Formal.assertActive(!(active(i) ^ allocatedSlot), s"allocated_slot_$i")
        DitDahA3Formal.assertActive(!(issued(i) ^ issuedSlot) & (!issued(i) | active(i)), s"issued_slot_$i")
        DitDahA3Formal.assertActive(!(lookup | deferred) | !active(i) | (lookupLine =/= misses(i).line),
          s"lookup_distinct_$i")
      DitDahA3Formal.assertActive(!filled | issued(head), "refill_has_owner")
      DitDahA3Formal.assertActive(!(headActiveReg ^ active(head)), "head_active_shadow")
      DitDahA3Formal.assertActive(!pending | (headSet === oldest.line.asBits.bits(setBits - 1, 0).asUInt), "head_set_shadow")
      if autonomousFill then
        DitDahA3Formal.assertActive(!pending | !(headPrefetch ^ isPrefetch.get(head)), "head_prefetch_shadow")
      DitDahA3Formal.assertActive(!direct | (!pending & !lookup & !deferred & (state === idle)),
        "bypass_exclusive")
      DitDahA3Formal.assertActive(!lookup | (!respValid & !deferred &
        ((state === idle) | (state === evict) | (state === evicted))), "lookup_reserves_response")
      DitDahA3Formal.assertActive(!lookup | !reqUncached | (!pending & (state === idle)), "alias_drained")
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
      DitDahA3Formal.assertActive(!(install & stWrValid), "install_stwr_mutex")
      DitDahA3Formal.assertActive(!(stWrValid & !stWrFire & s1WrActive), "stwr_no_overwrite")
      DitDahA3Formal.assertActive(!stWrAged | stWrValid, "stwr_aged_implies_valid")
      DitDahA3Formal.assertActive(!(readEn & install), "tag_read_install_mutex")
      DitDahA3Formal.assertActive(!(read1En & install), "port1_tag_install_mutex")
      for b <- 0 until 4 do
        DitDahA3Formal.assertActive(!(readBeatEn(b) & dataWrBeatEn(b)), s"p0_data_b${b}_rw_mutex")
        DitDahA3Formal.assertActive(!(read1BeatEn(b) & dataWrBeatEn(b)), s"p1_data_b${b}_rw_mutex")
      DitDahA3Formal.assertActive(!spec0Accept | !(io.req.valid | readOld | snoopAccept | install |
        (stWrFire & (spec0Beat === stWrBeat))), "spec0_read_exclusive")
      DitDahA3Formal.assertActive(!spec1Accept | !(io.req1.valid | install |
        (stWrFire & (spec1Beat === stWrBeat))), "spec1_read_exclusive")
      DitDahA3Formal.assertActive(!spec0S1Valid | !lookup, "spec0_lookup_exclusive")
      DitDahA3Formal.assertActive(!spec1S1Valid | !p1Valid, "spec1_lookup_exclusive")
      DitDahA3Formal.assertActive(!io.specResp0.hit | (spec0S1Valid & io.specChk0.valid & !flushActive &
        (io.specChk0.paddr.asBits.bits(setBits + 5, 6).asUInt === spec0S1Set) &
        !invSpec0 & !(writeEn & (set === spec0S1Set))), "spec0_checked_hit")
      DitDahA3Formal.assertActive(!io.specResp1.hit | (spec1S1Valid & io.specChk1.valid & !flushActive &
        (io.specChk1.paddr.asBits.bits(setBits + 5, 6).asUInt === spec1S1Set) &
        !invSpec1 & !(install & (fillSet === spec1S1Set)) &
        !(dropAlias & (lookupLine === io.specChk1.paddr.asBits.bits(addrBits - 1, 6).asUInt)) &
        !(cacheHit & reqIsWrite & (lookupDw === io.specChk1.paddr.asBits.bits(addrBits - 1, 3).asUInt))),
        "spec1_checked_hit")
      DitDahA3Formal.assertActive(!(p1Valid & p1HoldValid), "port1_hold_exclusive")
      DitDahA3Formal.assertActive(!(cacheHit & reqIsWrite & p1Hit & (lookupDw === p1Dw)), "port1_no_same_dw_store_hit")
      DitDahA3Formal.assertActive(!install | !fillError, "refill_integrity")
      if autonomousFill then
        DitDahA3Formal.assertActive(!pending | !headPrefetch | !oldest.isWrite, "prefetch_read_only")
        DitDahA3Formal.assertActive(!install | !headKilled, "prefetch_invalidation_drops_fill")
        val silentRetire = RegInit(false.B)
        silentRetire := retire & headPrefetch & space
        DitDahA3Formal.assertActive(!silentRetire | !respValid, "prefetch_no_response")
      DitDahA3Formal.assertActive(!scMiss | (!allocate & !writeEn), "sc_miss_no_alloc")
      if hasCoherence then
        DitDahA3Formal.assertActive((snoopState =/= snoopCompare) | (!lookup & !readEn & !writeEn & !stWrValid), "snoop_compare_exclusive")
        DitDahA3Formal.assertActive(!refillInv | filled, "refill_inv_requires_filled")
        DitDahA3Formal.assertActive(!refillInv | !install, "refill_inv_suppresses_install")

  private def wireCachedCover(
    parameter: DitDahA3Parameter,
    io: Interface[DitDahA3DCacheIO],
    hasCoherence: Boolean,
    s1FastRdHit: Referable[Bool],
    cacheHit: Referable[Bool],
    p1Hit: Referable[Bool],
    reqIsWrite: Referable[Bool],
    lookupLine: Referable[UInt],
    p1Line: Referable[UInt],
    lookupDw: Referable[UInt],
    p1Dw: Referable[UInt],
    pending: Referable[Bool],
    allocate: Referable[Bool],
    install: Referable[Bool],
    state: Referable[UInt],
    evict: Referable[UInt],
    bFire: Referable[Bool],
    bError: Referable[Bool],
    snoopState: Referable[UInt],
    snoopCompare: Referable[UInt],
    snoopHitDirty: Referable[Bool]
  )(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope, Seq[LayerTree],
    DitDahA3UnitLayers, sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    DitDahA3Formal.cover(parameter):
      val prevFastRdHit = RegInit(false.B)
      prevFastRdHit := s1FastRdHit
      DitDahA3Formal.coverActive(cacheHit, "cache_hit")
      DitDahA3Formal.coverActive(s1FastRdHit & prevFastRdHit, "port0_b2b_read_hit")
      DitDahA3Formal.coverActive(p1Hit, "port1_hit")
      DitDahA3Formal.coverActive(io.specResp0.hit & io.specResp1.hit, "dual_spec_hit")
      DitDahA3Formal.coverActive(s1FastRdHit & p1Hit, "dual_port_hit")
      DitDahA3Formal.coverActive(
        cacheHit & reqIsWrite & p1Hit & (lookupLine === p1Line) & (lookupDw =/= p1Dw),
        "port1_hit_same_line_diff_dw"
      )
      DitDahA3Formal.coverActive(cacheHit & pending, "hit_under_miss")
      DitDahA3Formal.coverActive(allocate & pending, "miss_under_miss")
      DitDahA3Formal.coverActive(install, "miss_refilled")
      DitDahA3Formal.coverActive((state === evict) & bFire & !bError, "dirty_victim_written")
      if hasCoherence then
        DitDahA3Formal.coverActive((snoopState === snoopCompare) & snoopHitDirty, "snoop_hit_dirty")

  private def wireDataArrays(
    parameter: DitDahA3Parameter,
    sets: Int,
    tagBits: Int,
    readSet: Referable[UInt],
    read1Set: Referable[UInt],
    fillSet: Referable[UInt],
    fillTag: Referable[UInt],
    fillWay: Referable[UInt],
    install: Referable[Bool],
    readEn: Referable[Bool],
    read1En: Referable[Bool],
    dataWrSet: Referable[UInt],
    dataWrWay: Referable[UInt],
    dataWrBeats: Referable[Vec[UInt]],
    dataWrBeatEn: Referable[Vec[Bool]],
    readBeatEn: Seq[Referable[Bool]],
    read1BeatEn: Seq[Referable[Bool]],
    clock: Referable[Clock],
    tags: Wire[Vec[UInt]],
    lines: Wire[Vec[UInt]],
    tags1: Wire[Vec[UInt]],
    lines1: Wire[Vec[UInt]],
    eccWrBeats: Option[Referable[Vec[UInt]]],
    eccLines: Option[Wire[Vec[UInt]]],
    eccLines1: Option[Wire[Vec[UInt]]]
  )(using Arena, Context, Block, InstanceContext): Unit =
    for w <- 0 until 4 do
      val tagSelected  = fillWay === w.U(2)
      val dataSelected = dataWrWay === w.U(2)
      tags(w) := StorageArray(s"l1dTag_w$w", sets, tagBits, readSet, fillSet, fillTag,
        install & tagSelected, readEn, clock)
      tags1(w) := StorageArray(s"l1dTag1_w$w", sets, tagBits, read1Set, fillSet, fillTag,
        install & tagSelected, read1En, clock)
      val p0Beats = (0 until 4).map { b =>
        StorageArray(s"l1dData_w${w}_b$b", sets, 128, readSet, dataWrSet, dataWrBeats(b),
          dataWrBeatEn(b) & dataSelected, readBeatEn(b), clock)
      }
      val p1Beats = (0 until 4).map { b =>
        StorageArray(s"l1dData1_w${w}_b$b", sets, 128, read1Set, dataWrSet, dataWrBeats(b),
          dataWrBeatEn(b) & dataSelected, read1BeatEn(b), clock)
      }
      lines(w)  := (p0Beats(3).asBits ## p0Beats(2).asBits ## p0Beats(1).asBits ## p0Beats(0).asBits).asUInt
      lines1(w) := (p1Beats(3).asBits ## p1Beats(2).asBits ## p1Beats(1).asBits ## p1Beats(0).asBits).asUInt
      if parameter.enableEcc then
        val (e0, e1) = wireEccArrays(
          sets, w, readSet, read1Set, dataWrSet, eccWrBeats.get, dataWrBeatEn, dataSelected,
          readBeatEn, read1BeatEn, clock
        )
        eccLines.get(w)  := e0
        eccLines1.get(w) := e1

  private def decodeLine512Opt(
    enableEcc: Boolean,
    rawLine: Referable[Bits],
    eccLinesOpt: Option[Referable[Vec[UInt]]],
    wayIdx: Referable[UInt],
    active: Referable[Bool]
  )(using Arena, Context, Block, InstanceContext): (Referable[Bits], Referable[Bool], Referable[Bool], Referable[UInt]) =
    if enableEcc then
      val (corr, anySbe, anyDbe, syn) = decodeLine512Ecc(rawLine, eccLinesOpt.get(wayIdx).asBits)
      (corr, active & (anySbe | anyDbe), anyDbe, syn)
    else
      (rawLine, false.B, false.B, 0.U(8))

  private def wireSpecLoadCheck(
    parameter: DitDahA3Parameter,
    addrBits: Int,
    setBits: Int,
    chk: Ref[DCacheSpecLoadChk],
    result: Ref[DCacheSpecLoadResp],
    s1Valid: Referable[Bool],
    s1Set: Referable[UInt],
    s1Beat: Referable[UInt],
    rdSet: Referable[UInt],
    valid: Seq[Referable[Vec[Bool]]],
    tagQ: Referable[Vec[UInt]],
    dataQ: Referable[Vec[UInt]],
    eccQOpt: Option[Referable[Vec[UInt]]],
    aliasProbe: Referable[Bool],
    lookupSet: Referable[UInt],
    lookup: Referable[Bool],
    reqIsWrite: Referable[Bool],
    lookupDw: Referable[UInt],
    lookupLine: Referable[UInt],
    p0MayWrite: Referable[Bool],
    fillSet: Referable[UInt],
    flushActive: Referable[Bool],
    resetBool: Referable[Bool],
    s1Inv: Referable[Bool]
  )(using Arena, Context, Block, InstanceContext, ClockScope): Unit =
    val pa          = chk.paddr.asBits
    val chkSet      = pa.bits(setBits + 5, 6).asUInt
    val chkTag      = pa.bits(addrBits - 1, setBits + 6).asUInt
    val chkWord     = pa.bits(5, 3).asUInt
    val chkBeat     = pa.bits(5, 4).asUInt
    val aliasAtRead = aliasProbe & (rdSet === lookupSet)
    val wayHits     = (0 until 4).map[Referable[Bool]] { w =>
      val wasValid = Reg(Bool())
      wasValid := valid(w)(rdSet) & !aliasAtRead
      wasValid & (tagQ(w) === chkTag)
    }
    val selected = (0 until 4).map[Referable[Bits]] { w =>
      val dwords = Wire(Vec(8, UInt(64)))
      for i <- 0 until 8 do dwords(i) := dataQ(w).asBits.bits(i * 64 + 63, i * 64).asUInt
      wayHits(w) ? (dwords(chkWord).asBits, 0.B(64))
    }
    val storeSameDw = lookup & reqIsWrite & (lookupDw === pa.bits(addrBits - 1, 3).asUInt)
    val aliasSame   = aliasProbe & (lookupLine === pa.bits(addrBits - 1, 6).asUInt)
    val replaceSet  = p0MayWrite & !lookup & (fillSet === s1Set)
    val coherent    = !s1Inv & !storeSameDw & !aliasSame & !replaceSet
    val specRawData = ((selected(0) | selected(1)) | (selected(2) | selected(3))).asUInt
    val (specDataEff, specDbe) =
      if parameter.enableEcc then decodeSpecEcc(eccQOpt.get, wayHits, chkWord, specRawData)
      else (specRawData, false.B)
    result.hit   := s1Valid & chk.valid & !flushActive & !resetBool & (chkSet === s1Set) &
      (chkBeat === s1Beat) & coherent & wayHits.reduce(_ | _) & !specDbe
    result.rdata := specDataEff

  private def decodeLine512Ecc(
    rawLine: Referable[Bits],
    rawEcc: Referable[Bits]
  )(using Arena, Context, Block, InstanceContext): (Referable[Bits], Referable[Bool], Referable[Bool], Referable[UInt]) =
    val decs = (0 until 8).map { k =>
      DitDahA3EccCodec.decode64(
        rawLine.bits(k * 64 + 63, k * 64).asUInt,
        rawEcc.bits(k * 8 + 7, k * 8).asUInt
      )
    }
    val corrLine    = decs.reverse.map[Referable[Bits]](_.data.asBits).reduce(_ ## _)
    val anySbe      = decs.map(_.sbe).reduce(_ | _)
    val anyDbe      = decs.map(_.dbe).reduce(_ | _)
    val firstSbeSyn = decs.reverse.foldLeft[Referable[UInt]](0.U(8))((acc, d) => d.sbe ? (d.syndrome, acc))
    val firstDbeSyn = decs.reverse.foldLeft[Referable[UInt]](0.U(8))((acc, d) => d.dbe ? (d.syndrome, acc))
    (corrLine, anySbe, anyDbe, anyDbe ? (firstDbeSyn, firstSbeSyn))

  private def decodeP0Ecc(
    eccLines: Referable[Vec[UInt]],
    matches: Seq[Referable[Bool]],
    lookupBeat: Referable[UInt],
    s1RawBeat: Referable[UInt],
    s1Word: Referable[UInt],
    cacheHit: Referable[Bool],
    isWrite: Referable[Bool]
  )(using Arena, Context, Block, InstanceContext): (Referable[UInt], Referable[UInt], Referable[Bool], Referable[Bool], Referable[UInt]) =
    val s1WayEccBeats = (0 until 4).map[Referable[Bits]] { w =>
      val eBits = eccLines(w).asBits
      val lo    = lookupBeat.asBits.bit(0) ? (eBits.bits(31, 16), eBits.bits(15, 0))
      val hi    = lookupBeat.asBits.bit(0) ? (eBits.bits(63, 48), eBits.bits(47, 32))
      lookupBeat.asBits.bit(1) ? (hi, lo)
    }
    val s1RawEcc = (((matches(0) ? (s1WayEccBeats(0), 0.B(16))) | (matches(1) ? (s1WayEccBeats(1), 0.B(16)))) |
      ((matches(2) ? (s1WayEccBeats(2), 0.B(16))) | (matches(3) ? (s1WayEccBeats(3), 0.B(16))))).asBits
    val loDec = DitDahA3EccCodec.decode64(s1RawBeat.asBits.bits(63, 0).asUInt, s1RawEcc.bits(7, 0).asUInt)
    val hiDec = DitDahA3EccCodec.decode64(s1RawBeat.asBits.bits(127, 64).asUInt, s1RawEcc.bits(15, 8).asUInt)
    val selHi = s1Word.asBits.bit(0)
    val selErr = selHi ? (hiDec.sbe | hiDec.dbe, loDec.sbe | loDec.dbe)
    val selDbe = selHi ? (hiDec.dbe, loDec.dbe)
    val selSyn = selHi ? (hiDec.syndrome, loDec.syndrome)
    // Store-hit RMW re-encodes both 64-bit halves of the 128-bit beat, so check both halves.
    val bothErr = loDec.sbe | loDec.dbe | hiDec.sbe | hiDec.dbe
    val bothDbe = loDec.dbe | hiDec.dbe
    val bothSyn = loDec.dbe ? (loDec.syndrome, hiDec.dbe ? (hiDec.syndrome, loDec.sbe ? (loDec.syndrome, hiDec.syndrome)))
    (
      selHi ? (hiDec.data, loDec.data),
      (hiDec.data.asBits ## loDec.data.asBits).asUInt,
      cacheHit & (isWrite ? (bothErr, selErr)),
      isWrite ? (bothDbe, selDbe),
      isWrite ? (bothSyn, selSyn)
    )

  private def decodeP1Ecc(
    eccLines1: Referable[Vec[UInt]],
    p1Matches: Seq[Referable[Bool]],
    p1Word: Referable[UInt],
    p1RdataRaw: Referable[UInt],
    p1HitBase: Referable[Bool]
  )(using Arena, Context, Block, InstanceContext): (Referable[UInt], Referable[Bool], Referable[Bool], Referable[UInt]) =
    val p1WayChecks = (0 until 4).map[Referable[Bits]] { w =>
      val eBits   = eccLines1(w).asBits
      val eChecks = Wire(Vec(8, UInt(8)))
      for i <- 0 until 8 do eChecks(i) := eBits.bits(i * 8 + 7, i * 8).asUInt
      eChecks(p1Word).asBits
    }
    val p1Chk = (((p1Matches(0) ? (p1WayChecks(0), 0.B(8))) | (p1Matches(1) ? (p1WayChecks(1), 0.B(8)))) |
      ((p1Matches(2) ? (p1WayChecks(2), 0.B(8))) | (p1Matches(3) ? (p1WayChecks(3), 0.B(8))))).asUInt
    val dec = DitDahA3EccCodec.decode64(p1RdataRaw, p1Chk)
    (dec.data, p1HitBase & (dec.sbe | dec.dbe), dec.dbe, dec.syndrome)

  private def decodeSpecEcc(
    eccQ: Referable[Vec[UInt]],
    wayHits: Seq[Referable[Bool]],
    chkWord: Referable[UInt],
    specRawData: Referable[UInt]
  )(using Arena, Context, Block, InstanceContext): (Referable[UInt], Referable[Bool]) =
    val selChk = (0 until 4).map[Referable[Bits]] { w =>
      val chks = Wire(Vec(8, UInt(8)))
      for i <- 0 until 8 do chks(i) := eccQ(w).asBits.bits(i * 8 + 7, i * 8).asUInt
      wayHits(w) ? (chks(chkWord).asBits, 0.B(8))
    }
    val specChk = ((selChk(0) | selChk(1)) | (selChk(2) | selChk(3))).asUInt
    val spDec   = DitDahA3EccCodec.decode64(specRawData, specChk)
    (spDec.data, spDec.dbe)

  private def driveEccEvent(
    e: Ref[DitDahA3ReriEvent],
    addrBits: Int,
    p0EccValid: Referable[Bool],
    p0EccDbe: Referable[Bool],
    p0EccSyn: Referable[UInt],
    p0Addr: Referable[UInt],
    evictEccValid: Referable[Bool],
    evictEccDbe: Referable[Bool],
    evictEccSyn: Referable[UInt],
    evictAddr: Referable[UInt],
    snpEccValid: Referable[Bool],
    snpEccDbe: Referable[Bool],
    snpEccSyn: Referable[UInt],
    snpAddr: Referable[UInt],
    p1EccValid: Referable[Bool],
    p1EccDbe: Referable[Bool],
    p1EccSyn: Referable[UInt],
    p1Addr: Referable[UInt]
  )(using Arena, Context, Block, InstanceContext): Unit =
    def ext64(a: Referable[UInt]): Referable[UInt] =
      if addrBits == 64 then a else (0.B(64 - addrBits) ## a.asBits).asUInt
    val anyV = p0EccValid | evictEccValid | snpEccValid | p1EccValid
    e.valid       := anyV
    e.uncorrected := p0EccValid ? (p0EccDbe, evictEccValid ? (evictEccDbe, snpEccValid ? (snpEccDbe, p1EccDbe)))
    e.addrValid   := anyV
    e.addr        := p0EccValid ? (ext64(p0Addr), evictEccValid ? (ext64(evictAddr), snpEccValid ? (ext64(snpAddr), ext64(p1Addr))))
    e.syndrome    := p0EccValid ? (p0EccSyn, evictEccValid ? (evictEccSyn, snpEccValid ? (snpEccSyn, p1EccSyn)))
    e.errorCode   := 1.U(8)
    e.sourceId    := 1.U(8)

  private def wireBypassMode(
    io: Interface[DitDahA3DCacheIO],
    addrBits: Int,
    idBits: Int,
    hasCoherence: Boolean,
    s1FastRdHit: Wire[Bool],
    s1FastRdData: Wire[UInt],
    writeback: Wire[Bool],
    finishFlush: Wire[Bool],
    canAccept: Referable[Bool],
    busy: Referable[Bool],
    flushing: Referable[Bool],
    direct: Reg[Bool],
    respValid: Referable[Bool],
    accept: Referable[Bool]
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope): Unit =
    io.specResp0.hit    := false.B
    io.specResp0.rdata  := 0.U(64)
    io.specResp1.hit    := false.B
    io.specResp1.rdata  := 0.U(64)
    s1FastRdHit         := false.B
    s1FastRdData        := 0.U(64)
    writeback           := false.B
    io.req.ready        := canAccept
    io.req1.ready       := false.B
    io.resp1.valid      := false.B
    io.resp1.bits.reqId := 0.U(idBits)
    io.resp1.bits.rdata := 0.U(64)
    io.resp1.bits.miss  := false.B
    io.eccEvent.foreach { e =>
      e.valid       := false.B
      e.uncorrected := false.B
      e.addrValid   := false.B
      e.addr        := 0.U(64)
      e.syndrome    := 0.U(8)
      e.errorCode   := 0.U(8)
      e.sourceId    := 0.U(8)
    }
    io.busy             := busy
    finishFlush         := flushing & !direct & !respValid
    when(accept) { direct := true.B }
    if hasCoherence then
      val snoopPend    = RegInit(false.B)
      val snoopInvOut  = RegInit(false.B)
      val snoopAddrOut = RegInit(0.U(addrBits))
      val invReq       = io.backInvReq.get
      val invResp      = io.backInvResp.get
      invReq.ready     := !io.reset.asBool & !snoopPend
      val takeSnoop    = invReq.valid & invReq.ready
      val takeInv      = takeSnoop & invReq.bits.invalidate
      snoopInvOut      := false.B
      when(takeSnoop) {
        snoopPend    := true.B
        snoopInvOut  := invReq.bits.invalidate
        snoopAddrOut := invReq.bits.addr
      }.otherwise {
        when(invResp.ready) { snoopPend := false.B }
      }
      invResp.valid      := snoopPend
      invResp.bits.dirty := false.B
      for b <- 0 until 4 do invResp.bits.data(b) := 0.U(128)
      io.snoopInvValid.get := takeInv | snoopInvOut
      io.snoopInvAddr.get  := takeInv ? (invReq.bits.addr, snoopAddrOut)
      io.busy              := busy | snoopPend

  private def wireAxiFormal(
    parameter: DitDahA3Parameter,
    io: Interface[DitDahA3DCacheIO],
    axiId: Referable[UInt],
    hasCoherence: Boolean,
    req: Reg[DCacheReq],
    direct: Referable[Bool],
    respValid: Referable[Bool],
    readSent: Referable[Bool],
    writing: Referable[Bool],
    awSent: Referable[Bool],
    wDone: Referable[Bool],
    wBeat: Referable[UInt],
    arFire: Referable[Bool],
    rFire: Referable[Bool],
    awFire: Referable[Bool],
    wFire: Referable[Bool],
    bFire: Referable[Bool]
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope, DitDahA3UnitLayers): Unit =
    val axi = io.axi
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
      if hasCoherence then
        val invReq = io.backInvReq.get
        DitDahA3Formal.assumeActive(
          stable(invReq.valid, invReq.ready, invReq.bits.addr.asBits ## invReq.bits.invalidate.asBits),
          "backinv_req_stable"
        )

    DitDahA3Formal.safety(parameter):
      val ar = axi.ar.bits
      val aw = axi.aw.bits
      val arPayload = ar.addr.asBits ## ar.id.asBits ## ar.len.asBits ## ar.size.asBits ## ar.burst
      val awPayload = aw.addr.asBits ## aw.id.asBits ## aw.len.asBits ## aw.size.asBits ## aw.burst
      val wPayload  = axi.w.bits.data ## axi.w.bits.strb ## axi.w.bits.last.asBits
      val result    = io.resp.bits.isWrite.asBits ## io.resp.bits.reqId.asBits ## io.resp.bits.rdata.asBits ##
        io.resp.bits.busError.asBits ## io.resp.bits.scFailed.asBits
      val resp1Pay  = io.resp1.bits.reqId.asBits ## io.resp1.bits.rdata.asBits ## io.resp1.bits.miss.asBits
      DitDahA3Formal.assertActive(!direct | !respValid, "bypass_reserves_response")
      DitDahA3Formal.assertActive(!readSent | (direct & !req.isWrite), "single_read_outstanding")
      DitDahA3Formal.assertActive(writing | (!awSent & !wDone & (wBeat === 0.U(2))), "write_has_owner")
      DitDahA3Formal.assertActive(stable(axi.ar.valid, axi.ar.ready, arPayload), "ar_stable")
      DitDahA3Formal.assertActive(stable(axi.aw.valid, axi.aw.ready, awPayload), "aw_stable")
      DitDahA3Formal.assertActive(stable(axi.w.valid, axi.w.ready, wPayload), "w_stable")
      DitDahA3Formal.assertActive(stable(io.resp.valid, io.resp.ready, result), "response_stable")
      DitDahA3Formal.assertActive(stable(io.resp1.valid, io.resp1.ready, resp1Pay), "port1_resp_stable")
      if hasCoherence then
        val invResp = io.backInvResp.get
        val invDat  = (0 until 4).map[Referable[Bits]](b => invResp.bits.data(b).asBits).reduce(_ ## _)
        DitDahA3Formal.assertActive(
          stable(invResp.valid, invResp.ready, invResp.bits.dirty.asBits ## invDat),
          "backinv_resp_stable"
        )

    DitDahA3Formal.cover(parameter):
      DitDahA3Formal.coverActive(direct & (rFire | bFire), "uncached_completed")

  private def wireStridePrefetcher(
    parameter: DitDahA3Parameter,
    io: Interface[DitDahA3DCacheIO],
    addrBits: Int,
    setBits: Int,
    ways: Range,
    slots: Range,
    ptrBits: Int,
    hasCoherence: Boolean,
    autonomousFill: Boolean,
    req: Reg[DCacheReq],
    lookup: Referable[Bool],
    accept: Referable[Bool],
    incoming: Referable[UInt],
    amoLock: Referable[Bool],
    flushActive: Referable[Bool],
    active: Reg[Vec[Bool]],
    tail: Referable[UInt],
    misses: Reg[Vec[DCacheMiss]],
    oldest: Referable[DCacheMiss],
    install: Referable[Bool],
    s0Blocked: Referable[Bool],
    snoopState: Referable[UInt],
    snoopIdle: Referable[UInt],
    state: Referable[UInt],
    idle: Referable[UInt],
    spec0Accept: Referable[Bool],
    snoopAccept: Referable[Bool],
    readOld: Referable[Bool],
    writeEn: Referable[Bool],
    conflict: Referable[Bool],
    valid: Seq[Reg[Vec[Bool]]],
    tags: Wire[Vec[UInt]],
    probeSet: Referable[UInt],
    predictedLine: Wire[UInt],
    probe: Wire[Bool],
    prefetchAlloc: Wire[Bool],
    earlyMiss: Wire[Bool]
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope, DitDahA3UnitLayers): Unit =
    def advance(p: Referable[UInt])(using Block) =
      (p + 1.U(ptrBits)).asBits.bits(ptrBits - 1, 0).asUInt
    val pageBits     = addrBits - 12
    val lastPageTag  = Reg(Vec(4, UInt(pageBits)))
    val lastLineOff  = Reg(Vec(4, UInt(6)))
    val signedStride = Reg(Vec(4, UInt(4)))
    val conf         = Reg(Vec(4, UInt(2)))
    val tracked      = Seq.fill(4)(RegInit(false.B))
    val replacePage  = RegInit(0.U(2))
    val page         = req.addr.asBits.bits(addrBits - 1, 12).asUInt
    val offset       = req.addr.asBits.bits(11, 6).asUInt
    val pageHits     = (0 until 4).map[Referable[Bool]](i => tracked(i) & (lastPageTag(i) === page))
    val known        = pageHits.reduce(_ | _)
    val index        = Wire(UInt(2))
    index := replacePage
    for i <- 0 until 4 do
      when(pageHits(i)) { index := i.U(2) }

    // Seven bits retain both the signed delta and carry out of the page offset.
    val current    = (0.B(1) ## offset.asBits).asUInt
    val previous   = (0.B(1) ## lastLineOff(index).asBits).asUInt
    val delta      = (current - previous).asBits.bits(6, 0).asUInt
    val inRange    = ((delta >= 1.U(7)) & (delta <= 4.U(7))) | (delta >= 124.U(7))
    val stride     = delta.asBits.bits(3, 0).asUInt
    val repeat     = known & inRange & (signedStride(index) === stride)
    val confidence = conf(index)
    val increment  = (confidence + 1.U(2)).asBits.bits(1, 0).asUInt
    val stronger   = (confidence === 3.U(2)) ? (confidence, increment)
    val nextConf   = (known & inRange) ? (repeat ? (stronger, 1.U(2)), 0.U(2))
    val nextOffset = (current + delta).asBits.bits(6, 0)
    val earlyPrev  = RegInit(false.B)
    earlyPrev := earlyMiss
    val train = (lookup | earlyPrev) & !req.uncached & !req.isSc & !amoLock & !flushActive
    val advanceLine = train & (!known | (offset =/= lastLineOff(index)))
    when(advanceLine) {
      lastPageTag(index)  := page
      lastLineOff(index)  := offset
      signedStride(index) := (known & inRange) ? (stride, 0.U(4))
      conf(index)         := nextConf
      when(!known) {
        for i <- 0 until 4 do
          when(replacePage === i.U(2)) { tracked(i) := true.B }
        replacePage := (replacePage + 1.U(2)).asBits.bits(1, 0).asUInt
      }
    }

    // A physical memory region can start or end partway through a page.
    val pages = parameter.memoryRegions.filter(r => r.readable && r.dataCacheable && !r.device).flatMap { r =>
      val first = (r.base + 4095) >> 12
      val limit = (r.base + r.size) >> 12
      Option.when(first < limit)((page >= first.U(pageBits)) & (page <= (limit - 1).U(pageBits)))
    }
    val cacheablePage = pages.foldLeft[Referable[Bool]](false.B)(_ | _)
    val predict = advanceLine & (nextConf >= 2.U(2)) & !nextOffset.bit(6) & cacheablePage
    val target  = Reg(UInt(addrBits - 6))
    val waiting = RegInit(false.B)
    val probed  = RegInit(false.B)
    predictedLine := target
    when(advanceLine) {
      waiting := predict
      when(predict) { target := (page.asBits ## nextOffset.bits(5, 0)).asUInt }
    }
    val spare = !active(tail) & !active(advance(tail))
    val outstanding = slots.map[Referable[Bool]](i => active(i) & (misses(i).line === target)).reduce(_ | _)
    val snoopBusy = if hasCoherence then io.backInvReq.get.valid | (snoopState =/= snoopIdle) else false.B
    val idlePort = !io.req.valid & !s0Blocked & !lookup & !amoLock & !snoopBusy & (state === idle)
    val available = idlePort & spare & !outstanding
    probe  := waiting & available & !spec0Accept & !earlyPrev
    probed := probe
    when(probe | flushActive) { waiting := false.B }
    when(flushActive) {
      replacePage := 0.U(2)
      for i <- 0 until 4 do tracked(i) := false.B
    }

    val targetTag = target.asBits.bits(addrBits - 7, setBits).asUInt
    val resident = ways.map[Referable[Bool]](w => valid(w)(probeSet) & (tags(w) === targetTag)).reduce(_ | _)
    if autonomousFill then
      prefetchAlloc := probed & available & !resident
    else
      // Cache a negative tag probe until the line is installed or a demand consumes it.
      val absent = RegInit(false.B)
      when(probed) { absent := !resident & !outstanding }
      when(flushActive | predict | (install & (oldest.line === target)) | (accept & (incoming === target))) {
        absent := false.B
      }
      earlyMiss := accept & absent & (incoming === target) & !lookup & !active(tail) & !amoLock &
        !io.req.bits.isWrite & !io.req.bits.isSc & !io.req.bits.uncached

    DitDahA3Formal.safety(parameter):
      DitDahA3Formal.assertActive(!probe | !(accept | spec0Accept | snoopAccept | readOld | writeEn),
        "prefetch_probe_exclusive")
      DitDahA3Formal.assertActive(!prefetchAlloc | (spare & !outstanding & !resident & idlePort),
        "prefetch_allocation_safe")
      DitDahA3Formal.assertActive(!earlyMiss | (accept & !lookup & !active(tail) & !conflict & !io.req.bits.isWrite &
        !io.req.bits.isSc & !io.req.bits.uncached), "prefetch_demand_authorized")
      DitDahA3Formal.assertActive(!predict | (cacheablePage & inRange & !nextOffset.bit(6)),
        "prefetch_within_page")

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
    val resp         = Reg(new DCacheResp(idBits))
    val respValid    = RegInit(false.B)
    val s1FastRdHit  = Wire(Bool())
    val s1FastRdData = Wire(UInt(64))
    val s1FastRdErr  = Wire(Bool()); s1FastRdErr := false.B
    val space        = !respValid | io.resp.ready
    io.resp.valid         := respValid | s1FastRdHit
    io.resp.bits.isWrite  := respValid ? (resp.isWrite, req.isWrite)
    io.resp.bits.reqId    := respValid ? (resp.reqId, req.reqId)
    io.resp.bits.rdata    := respValid ? (resp.rdata, (req.isWrite | s1FastRdErr) ? (0.U(64), s1FastRdData))
    io.resp.bits.busError := respValid ? (resp.busError, s1FastRdErr)
    io.resp.bits.scFailed := respValid ? (resp.scFailed, false.B)
    when(io.resp.ready) { respValid := false.B }

    def respond(
      write: Referable[Bool], id: Referable[UInt], data: Referable[UInt], error: Referable[Bool],
      scFail: Referable[Bool]
    )(using Block): Unit =
      respValid     := true.B
      resp.isWrite  := write
      resp.reqId    := id
      resp.rdata    := (write | error | scFail) ? (0.U(64), data)
      resp.busError := error
      resp.scFailed := scFail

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
      respond(false.B, req.reqId, data.asUInt, rError | !axi.r.bits.last, false.B)
      readSent := false.B
      direct   := false.B
    }
    when(direct & bFire) {
      respond(true.B, req.reqId, 0.U(64), bError, false.B)
      direct := false.B
    }

    val hasCoherence = parameter.chiInterconnect || parameter.l2CacheBytes > 0
    val amoLock      = io.amoLock.getOrElse(false.B)

    if parameter.l1DBytes == 0 then
      wireBypassMode(
        io, addrBits, idBits, hasCoherence, s1FastRdHit, s1FastRdData, writeback, finishFlush,
        canAccept, busy, flushing, direct, respValid, accept
      )
    else
      wireCachedMode(
        parameter, io, addrBits, idBits, axiId, req, accept, resp, respValid,
        s1FastRdHit, s1FastRdData, s1FastRdErr, space, flushing, finishFlush,
        direct, writeback, wBeat, canAccept, busy, arFire, rFire, bFire, rError, bError,
        hasCoherence, amoLock
      )

    wireAxiFormal(
      parameter, io, axiId, hasCoherence, req, direct, respValid, readSent,
      writing, awSent, wDone, wBeat, arFire, rFire, awFire, wFire, bFire
    )

  private def wireCachedMode(
    parameter: DitDahA3Parameter,
    io: Interface[DitDahA3DCacheIO],
    addrBits: Int,
    idBits: Int,
    axiId: Referable[UInt],
    req: Reg[DCacheReq],
    accept: Referable[Bool],
    resp: Reg[DCacheResp],
    respValid: Reg[Bool],
    s1FastRdHit: Wire[Bool],
    s1FastRdData: Wire[UInt],
    s1FastRdErr: Wire[Bool],
    space: Referable[Bool],
    flushing: Referable[Bool],
    finishFlush: Wire[Bool],
    direct: Reg[Bool],
    writeback: Wire[Bool],
    wBeat: Referable[UInt],
    canAccept: Referable[Bool],
    busy: Referable[Bool],
    arFire: Referable[Bool],
    rFire: Referable[Bool],
    bFire: Referable[Bool],
    rError: Referable[Bool],
    bError: Referable[Bool],
    hasCoherence: Boolean,
    amoLock: Referable[Bool]
  )(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope, Seq[LayerTree],
    DitDahA3UnitLayers, sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    val axi = io.axi
    def respond(
      write: Referable[Bool], id: Referable[UInt], data: Referable[UInt], error: Referable[Bool],
      scFail: Referable[Bool]
    )(using Block): Unit =
      respValid     := true.B
      resp.isWrite  := write
      resp.reqId    := id
      resp.rdata    := (write | error | scFail) ? (0.U(64), data)
      resp.busError := error
      resp.scFailed := scFail

    val sets     = parameter.l1DSets
    val setBits  = Integer.numberOfTrailingZeros(sets)
    val tagBits  = addrBits - 6 - setBits
    val ways     = 0 until parameter.l1DWays
    val entries  = parameter.l1DMshrEntries
    val ptrBits  = parameter.mshrIdxBits
    val slots    = 0 until entries
    val prefetchEnabled = parameter.enableL1DPrefetch && parameter.l1DBytes > 0
    // PMP can split a physical page. Without target permission, wait for an authorized demand.
    val autonomousFill = prefetchEnabled && parameter.pmpEntries == 0

    // Orthogonal coherence back-invalidation FSM (never deadlocks behind evict/direct/pending).
    val snoopIdle       = 0.U(2)
    val snoopCompare    = 1.U(2)
    val snoopSend       = 2.U(2)
    val snoopState      = RegInit(0.U(2))
    val snoopAddr       = RegInit(0.U(addrBits))
    val snoopInv        = RegInit(false.B)
    val snoopDirty      = RegInit(false.B)
    val snoopData       = Reg(Vec(4, UInt(128)))
    val snoopInvPulse   = RegInit(false.B)
    val snoopInvAddrReg = RegInit(0.U(addrBits))
    val snoopWant       = Wire(Bool())
    val snoopHold       = Wire(Bool())
    val snoopAccept     = Wire(Bool())
    val snoopReqSet     = Wire(UInt(setBits))
    snoopWant   := false.B
    snoopHold   := false.B
    snoopAccept := false.B
    snoopReqSet := 0.U(setBits)

    // One AXI ID permits multiple outstanding bursts with ordered returns.
    // Allocate, issue and retire advance independently around the same ring.
    val misses   = Reg(Vec(entries, new DCacheMiss(addrBits, idBits)))
    val active   = Reg(Vec(entries, Bool()))
    val issued   = Reg(Vec(entries, Bool()))
    val tail            = RegInit(0.U(ptrBits))
    val issue           = RegInit(0.U(ptrBits))
    val head            = RegInit(0.U(ptrBits))
    val headSet         = RegInit(0.U(setBits))
    val headActiveReg   = RegInit(false.B)
    val headPrefetchReg = Option.when(autonomousFill)(RegInit(false.B))
    val oldest          = misses(head)
    val pending         = headActiveReg
    val lookup          = RegInit(false.B)
    val deferred        = RegInit(false.B)
    val incoming        = io.req.bits.addr.asBits.bits(addrBits - 1, 6).asUInt
    val conflict        = slots.map[Referable[Bool]](i => active(i) & (misses(i).line === incoming)).reduce(_ | _)
    val allocate        = Wire(Bool())
    val retire          = Wire(Bool())
    val prefetchAlloc   = Wire(Bool())
    val earlyMiss       = Wire(Bool())
    val predictedLine   = Wire(UInt(addrBits - 6))
    val isPrefetch      = Option.when(autonomousFill)(Reg(Vec(entries, Bool())))
    val headPrefetch    = headPrefetchReg.getOrElse(false.B)
    val killedPrefetch = Option.when(autonomousFill && hasCoherence)(Reg(Vec(entries, Bool())))
    val headKilled     = killedPrefetch.map(_(head)).getOrElse(false.B)
    prefetchAlloc := false.B
    earlyMiss     := false.B
    predictedLine := 0.U(addrBits - 6)

    def advance(ptr: Referable[UInt])(using Block) =
      (ptr + 1.U(ptrBits)).asBits.bits(ptrBits - 1, 0).asUInt

    when(io.reset.asBool) {
      for i <- slots do
        active(i) := false.B
        issued(i) := false.B
    }.otherwise {
      val allocAddr = earlyMiss ? (io.req.bits.addr, req.addr)
      val allocLine = prefetchAlloc ? (predictedLine, allocAddr.asBits.bits(addrBits - 1, 6).asUInt)
      when(allocate) {
        val entry = misses(tail)
        entry.line    := allocLine
        entry.word    := allocAddr.asBits.bits(5, 3).asUInt
        entry.isWrite := req.isWrite & !prefetchAlloc & !earlyMiss
        entry.wmask   := req.wmask
        entry.wdata   := req.wdata
        entry.reqId   := earlyMiss ? (io.req.bits.reqId, req.reqId)
        isPrefetch.foreach(flags => flags(tail) := prefetchAlloc)
        killedPrefetch.foreach(flags => flags(tail) := false.B)
        active(tail)  := true.B
        tail          := advance(tail)
        headActiveReg := true.B
        when(!pending) {
          headSet := allocLine.asBits.bits(setBits - 1, 0).asUInt
          headPrefetchReg.foreach(_ := prefetchAlloc)
        }
      }
      when(arFire & !direct) {
        issued(issue) := true.B
        issue         := advance(issue)
      }
      when(retire) {
        val nextHead = advance(head)
        active(head) := false.B
        issued(head) := false.B
        head         := nextHead
        when(active(nextHead)) {
          headActiveReg := true.B
          headSet       := misses(nextHead).line.asBits.bits(setBits - 1, 0).asUInt
          headPrefetchReg.foreach(_ := isPrefetch.get(nextHead))
        }.otherwise {
          when(allocate) {
            headActiveReg := true.B
            headSet       := allocLine.asBits.bits(setBits - 1, 0).asUInt
            headPrefetchReg.foreach(_ := prefetchAlloc)
          }.otherwise {
            headActiveReg := false.B
          }
        }
      }
    }

    // Hold the next burst off at R until the complete head line is consumed.
    val refill    = Reg(Vec(4, UInt(128)))
    val rBeat     = RegInit(0.U(2))
    val filled    = RegInit(false.B)
    val fillError = RegInit(false.B)
    val refillInv = RegInit(false.B)
    when(!direct) {
      axi.ar.valid     := active(issue) & !issued(issue)
      axi.ar.bits.addr := (misses(issue).line.asBits ## 0.B(6)).asUInt
      axi.ar.bits.len  := 3.U(8)
      axi.ar.bits.size := 4.U(3)
      axi.r.ready      := issued(head) & !filled
    }
    when(rFire & !direct) {
      // Merge store-miss write bytes directly as the matching 128-bit beat arrives so SRAM install reads pure FFs.
      val rawBeat    = axi.r.bits.data
      val beatMatch  = oldest.isWrite & (rBeat === oldest.word.asBits.bits(2, 1).asUInt)
      val hiHalf     = oldest.word.asBits.bit(0)
      val targetDw   = hiHalf ? (rawBeat.bits(127, 64), rawBeat.bits(63, 0))
      val mergedDw   = (7 to 0 by -1).map[Referable[Bits]] { b =>
        oldest.wmask.asBits.bit(b) ? (oldest.wdata.asBits.bits(8 * b + 7, 8 * b), targetDw.bits(8 * b + 7, 8 * b))
      }.reduce(_ ## _)
      val mergedBeat = hiHalf ? (mergedDw ## rawBeat.bits(63, 0), rawBeat.bits(127, 64) ## mergedDw)
      refill(rBeat) := (beatMatch ? (mergedBeat, rawBeat)).asUInt
      fillError := fillError | rError | (axi.r.bits.last ^ (rBeat === 3.U(2)))
      rBeat     := (rBeat + 1.U(2)).asBits.bits(1, 0).asUInt
      filled    := axi.r.bits.last
    }
    when(retire) {
      filled    := false.B
      fillError := false.B
      refillInv := false.B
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
    val p1Valid     = RegInit(false.B)
    val p1Addr      = Reg(UInt(addrBits))
    val p1ReqId     = Reg(UInt(idBits))
    val p1HoldValid = RegInit(false.B)
    val p1HoldBits  = Reg(new DCacheReadResp(idBits))
    // Registered S2 store-hit writeback buffer (single 128-bit beat) breaks Tag->Data SRAM path.
    // Load-priority deferred drain lets concurrent reads to other sets on the same 128-bit slice
    // proceed without stalling for up to one cycle on 1RW high-speed SRAM slices.
    val stWrValid   = RegInit(false.B)
    val stWrAged    = RegInit(false.B)
    val stWrSet     = Reg(UInt(setBits))
    val stWrWay     = Reg(UInt(2))
    val stWrBeat    = Reg(UInt(2))
    val stWrBeatDat = Reg(UInt(128))
    val stWrHiHalf  = Reg(Bool())
    val stWrData    = Reg(UInt(64))
    val stWrMask    = Reg(UInt(8))
    val scanning    = flushing & !pending & !lookup & !deferred & !direct & !respValid &
      !p1Valid & !p1HoldValid & !stWrValid & (state === idle) & !snoopHold & (snoopState === snoopIdle)
    val locked      = (state === evict) & (victimLine === incoming)
    val canLookup   = ((state === idle) & !filled) | (state === evict)
    val lookupLine  = req.addr.asBits.bits(addrBits - 1, 6).asUInt
    val lookupSet   = req.addr.asBits.bits(setBits + 5, 6).asUInt
    val lookupBeat  = req.addr.asBits.bits(5, 4).asUInt
    val sameAsLookup = lookup & (incoming === lookupLine)
    // Pipelined Port 0 read streaming gated purely on FFs/inputs (zero SRAM-to-SRAM path).
    val pipeOk = !lookup | (!req.isWrite & !req.uncached & !req.isSc & !io.req.bits.uncached &
      !sameAsLookup & !active(tail) & io.resp.ready)
    // Per-128b-beat 1RW mutex guards with load-priority deferred store-hit drain.
    val p0MayWrite = filled & !lookup & ((state === idle) | (state === evicted))
    val s1WrActive = lookup & req.isWrite

    if hasCoherence then
      val invReq = io.backInvReq.get
      invReq.ready := !io.reset.asBool & (snoopState === snoopIdle) & !amoLock & !lookup & !stWrValid &
        (state =/= readVictim) & !snoopInvPulse
      snoopWant    := invReq.valid & (snoopState === snoopIdle) & !amoLock & !io.reset.asBool
      snoopHold    := snoopWant | (snoopState === snoopCompare)
      snoopAccept  := invReq.valid & invReq.ready
      snoopReqSet  := invReq.bits.addr.asBits.bits(setBits + 5, 6).asUInt

    val demandSet     = io.req.bits.addr.asBits.bits(setBits + 5, 6).asUInt
    val reqDemandBeat = io.req.bits.addr.asBits.bits(5, 4).asUInt
    val req1Set       = io.req1.bits.addr.asBits.bits(setBits + 5, 6).asUInt
    val req1Beat      = io.req1.bits.addr.asBits.bits(5, 4).asUInt
    val spec0Set      = io.specLd0.vaddrLow.asBits.bits(setBits + 5, 6).asUInt
    val spec1Set      = io.specLd1.vaddrLow.asBits.bits(setBits + 5, 6).asUInt
    val spec0Beat     = io.specLd0.vaddrLow.asBits.bits(5, 4).asUInt
    val spec1Beat     = io.specLd1.vaddrLow.asBits.bits(5, 4).asUInt
    val stWrMustDrain = stWrValid & (stWrAged | s1WrActive | filled | flushing | io.flushReq | snoopWant |
      (io.req.valid & io.req.bits.uncached))
    val p0WantsStBeat =
      (io.req.valid & (reqDemandBeat === stWrBeat) & (demandSet =/= stWrSet)) |
        (io.specLd0.valid & !io.req.valid & (spec0Beat === stWrBeat) & (spec0Set =/= stWrSet))
    val p1WantsStBeat =
      (io.req1.valid & (req1Beat === stWrBeat) & (req1Set =/= stWrSet)) |
        (io.specLd1.valid & !io.req1.valid & (spec1Beat === stWrBeat) & (spec1Set =/= stWrSet))
    val stWrDefer     = stWrValid & !stWrMustDrain & (p0WantsStBeat | p1WantsStBeat)
    val stWrFire      = stWrValid & !stWrDefer
    def beatStoreHazard(candSet: Referable[UInt], candBeat: Referable[UInt])(using Block): Referable[Bool] =
      (stWrMustDrain & (candBeat === stWrBeat)) |
        (stWrValid & (candSet === stWrSet) & (candBeat === stWrBeat)) |
        (s1WrActive & (candSet === lookupSet) & (candBeat === lookupBeat))

    val reqStHazard   = (stWrMustDrain & (reqDemandBeat === stWrBeat)) |
      (stWrValid & (io.req.bits.uncached | ((demandSet === stWrSet) & (reqDemandBeat === stWrBeat))))
    io.req.ready := canAccept & canLookup & pipeOk & !deferred & !conflict & !locked & !snoopHold &
      !reqStHazard & (!io.req.bits.uncached | (!pending & !stWrValid))
    val flushActive = io.flushReq | flushing
    val p1Blocked   = io.reset.asBool | flushActive | snoopHold | p1HoldValid | (p1Valid & !io.resp1.ready)
    io.req1.ready := !p0MayWrite & !p1Blocked & !beatStoreHazard(req1Set, req1Beat)
    val p1Accept = io.req1.valid & io.req1.ready
    p1Valid := p1Accept
    when(p1Accept) {
      p1Addr  := io.req1.bits.addr
      p1ReqId := io.req1.bits.reqId
    }

    io.busy := busy | pending | lookup | deferred | stWrValid | (state =/= idle) | (snoopState =/= snoopIdle) |
      p1Valid | p1HoldValid
    lookup := accept & !earlyMiss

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
    val lookupTag = req.addr.asBits.bits(addrBits - 1, setBits + 6).asUInt
    val fillSet   = headSet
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
    val resolve    = filled & !lookup & !stWrValid & (space | headPrefetch) & !snoopHold
    val needVictim = resolve & (state === idle) & !fillError & !refillInv & !headPrefetch & wayDirty(replace)
    val readOld    = !stWrValid & (needVictim | (scanning & hasDirty))
    val fillWay    = (state === evicted) ? (victimWay, replace)
    val failed     = fillError | ((state === evicted) & evictError)
    retire := resolve & (((state === idle) & !needVictim) | (state === evicted))
    val install = retire & !failed & !refillInv & !headKilled & !(headPrefetch & wayDirty(replace))

    // The write guard covers both store hits and installs without using the SRAM outputs.
    val s0Blocked   = io.reset.asBool | flushActive | direct | deferred | !canLookup | snoopHold |
      (lookup & req.uncached) | p0MayWrite
    val spec0Accept = io.specLd0.valid & !io.req.valid & !s0Blocked & !snoopAccept & !readOld & !beatStoreHazard(spec0Set, spec0Beat)
    val spec1Accept = io.specLd1.valid & !io.req1.valid & !p0MayWrite & !p1Blocked & !beatStoreHazard(spec1Set, spec1Beat)
    val spec0S1Set   = Reg(UInt(setBits))
    val spec1S1Set   = Reg(UInt(setBits))
    val spec0S1Beat  = Reg(UInt(2))
    val spec1S1Beat  = Reg(UInt(2))
    val spec0S1Valid = RegInit(false.B)
    val spec1S1Valid = RegInit(false.B)
    val aliasProbe   = (lookup & req.uncached) | (state === cleanAlias)
    spec0S1Valid := spec0Accept
    spec1S1Valid := spec1Accept
    when(spec0Accept) {
      spec0S1Set  := spec0Set
      spec0S1Beat := spec0Beat
    }
    when(spec1Accept) {
      spec1S1Set  := spec1Set
      spec1S1Beat := spec1Beat
    }

    val probe     = Wire(Bool())
    probe := false.B
    val probeSet  = predictedLine.asBits.bits(setBits - 1, 0).asUInt
    val idleSet   = spec0Accept ? (spec0Set, probe ? (probeSet, set))
    val readSet   = snoopAccept ? (snoopReqSet, accept ? (demandSet, idleSet))
    val readEn    = (accept & !earlyMiss) | readOld | snoopAccept | spec0Accept | probe
    val read1Set  = io.req1.valid ? (io.req1.bits.addr.asBits.bits(setBits + 5, 6).asUInt, spec1Set)
    val read1En   = p1Accept | spec1Accept
    val readAllP0 = readOld | snoopAccept | (accept & !earlyMiss & io.req.bits.uncached)
    val readBeatP0 = (accept & !earlyMiss) ? (reqDemandBeat, spec0Beat)
    val readBeatP1 = p1Accept ? (req1Beat, spec1Beat)
    val readBeatEn = (0 until 4).map[Referable[Bool]](b =>
      readAllP0 | (((accept & !earlyMiss & !io.req.bits.uncached) | spec0Accept) & (readBeatP0 === b.U(2)))
    )
    val read1BeatEn = (0 until 4).map[Referable[Bool]](b => read1En & (readBeatP1 === b.U(2)))
    val writeEn      = Wire(Bool())
    val writeWay     = Wire(UInt(2))
    val dataWrSet    = Wire(UInt(setBits))
    val dataWrWay    = Wire(UInt(2))
    val dataWrBeatEn = Wire(Vec(4, Bool()))
    val dataWrBeats  = Wire(Vec(4, UInt(128)))
    val tags         = Wire(Vec(4, UInt(tagBits)))
    val lines        = Wire(Vec(4, UInt(512)))
    val tags1        = Wire(Vec(4, UInt(tagBits)))
    val lines1       = Wire(Vec(4, UInt(512)))
    val eccWrBeats   = Option.when(parameter.enableEcc)(Wire(Vec(4, UInt(16))))
    val eccLines     = Option.when(parameter.enableEcc)(Wire(Vec(4, UInt(64))))
    val eccLines1    = Option.when(parameter.enableEcc)(Wire(Vec(4, UInt(64))))
    wireDataArrays(
      parameter, sets, tagBits, readSet, read1Set, fillSet, fillTag, fillWay, install,
      readEn, read1En, dataWrSet, dataWrWay, dataWrBeats, dataWrBeatEn, readBeatEn, read1BeatEn,
      io.clock, tags, lines, tags1, lines1, eccWrBeats, eccLines, eccLines1
    )

    val matches = ways.map[Referable[Bool]](w => wayValid(w) & (tags(w) === lookupTag))
    val hit     = matches.reduce(_ | _)
    // Tags are unique within a set, so matches(0..3) is one-hot: encode in one gate level.
    val hitWay  = ((matches(2) | matches(3)).asBits ## (matches(1) | matches(3)).asBits).asUInt
    val cacheHit  = lookup & !req.uncached & hit
    val scMiss    = lookup & !req.uncached & req.isSc & !hit
    val cacheMiss = lookup & !req.uncached & !req.isSc & !hit

    if prefetchEnabled then
      wireStridePrefetcher(
        parameter, io, addrBits, setBits, ways, slots, ptrBits, hasCoherence, autonomousFill,
        req, lookup, accept, incoming, amoLock, flushActive, active, tail, misses, oldest, install,
        s0Blocked, snoopState, snoopIdle, state, idle, spec0Accept, snoopAccept, readOld, writeEn,
        conflict, valid, tags, probeSet, predictedLine, probe, prefetchAlloc, earlyMiss
      )

    // A miss discovered with a full ring stays in the lookup register until
    // the head retires. A hit needs no free entry, even with every AR issued.
    allocate := ((cacheMiss | deferred) & !active(tail)) | prefetchAlloc | earlyMiss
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
      when(bError) { respond(req.isWrite, req.reqId, 0.U(64), true.B, false.B) }
    }

    when(readOld) {
      victimWay := scanning ? (flushWay, replace)
      state     := readVictim
    }
    val capture = state === readVictim
    val dataWay = capture ? (victimWay, hitWay)
    val (line, evictEccValid, evictEccDbe, evictEccSyn) =
      decodeLine512Opt(parameter.enableEcc, lines(dataWay).asBits, eccLines, dataWay, capture | aliasDirty)
    val evictEccAddr = (tags(dataWay).asBits ## set.asBits ## 0.B(6)).asUInt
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

    // Store-miss bytes are merged on beat arrival into refill(0..3), so installLine is a pure-FF bus.
    val fillLine = refill(3).asBits ## refill(2).asBits ## refill(1).asBits ## refill(0).asBits
    val fillWords = Wire(Vec(8, UInt(64)))
    for i <- 0 until 8 do
      fillWords(i) := fillLine.bits(i * 64 + 63, i * 64).asUInt
    val fillRdata   = fillWords(oldest.word)
    val installLine = fillLine.asUInt

    // Select only the addressed 128-bit beat of the matching way; store byte merge runs on that beat in S2.
    val s1Word = req.addr.asBits.bits(5, 3).asUInt
    val s1WayBeats = ways.map[Referable[Bits]] { w =>
      val wBits = lines(w).asBits
      val lo    = lookupBeat.asBits.bit(0) ? (wBits.bits(255, 128), wBits.bits(127, 0))
      val hi    = lookupBeat.asBits.bit(0) ? (wBits.bits(511, 384), wBits.bits(383, 256))
      lookupBeat.asBits.bit(1) ? (hi, lo)
    }
    val s1RawBeat = (((matches(0) ? (s1WayBeats(0), 0.B(128))) | (matches(1) ? (s1WayBeats(1), 0.B(128)))) |
      ((matches(2) ? (s1WayBeats(2), 0.B(128))) | (matches(3) ? (s1WayBeats(3), 0.B(128))))).asUInt
    val s1WayRdatas = ways.map[Referable[Bits]] { w =>
      val bBits = s1WayBeats(w)
      s1Word.asBits.bit(0) ? (bBits.bits(127, 64), bBits.bits(63, 0))
    }
    val s1RdataRaw = (((matches(0) ? (s1WayRdatas(0), 0.B(64))) | (matches(1) ? (s1WayRdatas(1), 0.B(64)))) |
      ((matches(2) ? (s1WayRdatas(2), 0.B(64))) | (matches(3) ? (s1WayRdatas(3), 0.B(64))))).asUInt

    val (s1Rdata, s1RawBeatCorr, p0EccValid, p0EccDbe, p0EccSyn) =
      if parameter.enableEcc then
        decodeP0Ecc(eccLines.get, matches, lookupBeat, s1RawBeat, s1Word, cacheHit, req.isWrite)
      else
        (s1RdataRaw, s1RawBeat, false.B, false.B, 0.U(8))

    val useRefill = retire | (snoopState === snoopCompare)
    val isWrite   = useRefill ? (oldest.isWrite, req.isWrite)
    val rdata     = useRefill ? (fillRdata, s1Rdata)

    // Abort store-hit RMW on DBE so corrupted data is never merged and re-encoded with valid ECC.
    val s1StoreHit = cacheHit & req.isWrite & !p0EccDbe
    // s1StoreHit depends on the tag SRAM compare, so only stWrValid is enabled by it.
    // Payload registers use s1WrActive (FF-only) and capture only the addressed 128-bit beat.
    stWrValid := !io.reset.asBool & ((stWrValid & !stWrFire) | s1StoreHit)
    stWrAged  := !io.reset.asBool & (stWrValid & !stWrFire)
    when(s1WrActive) {
      stWrSet     := lookupSet
      stWrWay     := hitWay
      stWrBeat    := lookupBeat
      stWrBeatDat := s1RawBeatCorr
      stWrHiHalf  := s1Word.asBits.bit(0)
      stWrData    := req.wdata
      stWrMask    := req.wmask
    }

    // Single 64-bit byte merge on the registered 128-bit beat, entirely from writeback FFs.
    val stWrBeatBits = stWrBeatDat.asBits
    val stWrTargetDw = stWrHiHalf ? (stWrBeatBits.bits(127, 64), stWrBeatBits.bits(63, 0))
    val stWrMergedDw = (7 to 0 by -1).map[Referable[Bits]] { b =>
      stWrMask.asBits.bit(b) ? (stWrData.asBits.bits(8 * b + 7, 8 * b), stWrTargetDw.bits(8 * b + 7, 8 * b))
    }.reduce(_ ## _)
    val stWrMergedBeat = (stWrHiHalf ? (stWrMergedDw ## stWrBeatBits.bits(63, 0), stWrBeatBits.bits(127, 64) ## stWrMergedDw)).asUInt

    writeEn    := install | s1StoreHit
    writeWay   := install ? (fillWay, hitWay)
    // install and stWrValid are proven mutually exclusive, so selecting on pure-FF stWrValid
    // decouples SRAM write data/address muxes from the late install cone.
    dataWrSet  := stWrValid ? (stWrSet, fillSet)
    dataWrWay  := stWrValid ? (stWrWay, fillWay)
    for b <- 0 until 4 do
      dataWrBeatEn(b) := install | (stWrFire & (stWrBeat === b.U(2)))
      dataWrBeats(b)  := stWrValid ? (stWrMergedBeat, refill(b))
      eccWrBeats.foreach(ew => ew(b) := encodeEccBeat128(dataWrBeats(b)))

    val s1HitErr = p0EccDbe
    s1FastRdHit  := cacheHit & !respValid
    s1FastRdData := rdata
    s1FastRdErr  := s1FastRdHit & s1HitErr
    when(cacheHit & (respValid | !io.resp.ready)) { respond(req.isWrite, req.reqId, rdata, s1HitErr, false.B) }
    when(scMiss) { respond(req.isWrite, req.reqId, 0.U(64), false.B, true.B) }
    when(retire) {
      when(!headPrefetch) { respond(oldest.isWrite, oldest.reqId, rdata, failed, false.B) }
      state := idle
    }

    val snoopLine        = snoopAddr.asBits.bits(addrBits - 1, 6).asUInt
    val snoopSet         = snoopAddr.asBits.bits(setBits + 5, 6).asUInt
    val snoopTag         = snoopAddr.asBits.bits(addrBits - 1, setBits + 6).asUInt
    val snoopMatches     = ways.map[Referable[Bool]](w => valid(w)(snoopSet) & (tags(w) === snoopTag))
    val snoopHit         = snoopMatches.reduce(_ | _)
    val snoopHitWay      = Wire(UInt(2))
    snoopHitWay := 0.U(2)
    for w <- ways do
      when(snoopMatches(w)) { snoopHitWay := w.U(2) }
    val snoopWayDirty    = Wire(Bool())
    snoopWayDirty := false.B
    for w <- ways do
      when(snoopHitWay === w.U(2)) { snoopWayDirty := dirty(w)(snoopSet) }
    val snoopHitDirty    = snoopHit & snoopWayDirty
    val snoopRefillHit   = filled & !fillError & !refillInv & (oldest.line === snoopLine)
    val snoopRefillDirty = snoopRefillHit & oldest.isWrite
    val snpActive        = if hasCoherence then (snoopState === snoopCompare) & snoopHitDirty & !snoopRefillDirty else false.B
    val (snoopLineBits, snpEccValid, snpEccDbe, snpEccSyn) =
      decodeLine512Opt(parameter.enableEcc, lines(snoopHitWay).asBits, eccLines, snoopHitWay, snpActive)
    val snoopRespDirty   = snoopHitDirty | snoopRefillDirty
    val snoopRespBits    = snoopRefillDirty ? (installLine.asBits, snoopLineBits)

    if hasCoherence then
      val invReq    = io.backInvReq.get
      val invResp   = io.backInvResp.get
      val acceptInv = snoopAccept & invReq.bits.invalidate
      val retireInv = retire & refillInv & !oldest.isWrite & !headPrefetch
      val retireAdr = (oldest.line.asBits ## 0.B(6)).asUInt
      // An invalidation may precede even the first beat. Drain the burst without installing it.
      killedPrefetch.foreach { killed =>
        val invLine = invReq.bits.addr.asBits.bits(addrBits - 1, 6).asUInt
        for i <- slots do
          when(acceptInv & active(i) & isPrefetch.get(i) & (misses(i).line === invLine)) {
            killed(i) := true.B
          }
      }
      snoopInvPulse := false.B
      when(snoopAccept) {
        snoopAddr       := invReq.bits.addr
        snoopInv        := invReq.bits.invalidate
        snoopState      := snoopCompare
        snoopInvPulse   := invReq.bits.invalidate
        snoopInvAddrReg := invReq.bits.addr
      }
      when(retireInv) {
        snoopInvPulse   := true.B
        snoopInvAddrReg := retireAdr
      }
      when(snoopState === snoopCompare) {
        snoopDirty := snoopRespDirty
        for b <- 0 until 4 do
          snoopData(b) := snoopRespDirty ? (snoopRespBits.bits(128 * b + 127, 128 * b).asUInt, 0.U(128))
        when(snoopRefillHit & (snoopInv | oldest.isWrite)) {
          refillInv := true.B
        }
        snoopState := snoopSend
      }
      when((snoopState === snoopSend) & invResp.ready) {
        snoopState := snoopIdle
      }
      invResp.valid      := snoopState === snoopSend
      invResp.bits.dirty := snoopDirty
      for b <- 0 until 4 do invResp.bits.data(b) := snoopData(b)
      io.snoopInvValid.get := acceptInv | retireInv | snoopInvPulse
      io.snoopInvAddr.get  := acceptInv ? (invReq.bits.addr, retireInv ? (retireAdr, snoopInvAddrReg))

    // Port 1 read-only S1 lookup on mirror arrays: pre-select p1Word per way in parallel with
    // tag compare, then fold by one-hot p1Matches to keep tag SRAMs to one OR-AND gate level.
    val p1Line     = p1Addr.asBits.bits(addrBits - 1, 6).asUInt
    val p1Set      = p1Addr.asBits.bits(setBits + 5, 6).asUInt
    val p1Tag      = p1Addr.asBits.bits(addrBits - 1, setBits + 6).asUInt
    val p1Word     = p1Addr.asBits.bits(5, 3).asUInt
    val p1Matches  = ways.map[Referable[Bool]](w => valid(w)(p1Set) & (tags1(w) === p1Tag))
    val p1AnyHit   = p1Matches.reduce(_ | _)
    val p1WayRdatas = ways.map[Referable[Bits]] { w =>
      val wBits  = lines1(w).asBits
      val wWords = Wire(Vec(8, UInt(64)))
      for i <- 0 until 8 do wWords(i) := wBits.bits(i * 64 + 63, i * 64).asUInt
      wWords(p1Word).asBits
    }
    val p1RdataRaw = (((p1Matches(0) ? (p1WayRdatas(0), 0.B(64))) | (p1Matches(1) ? (p1WayRdatas(1), 0.B(64)))) |
      ((p1Matches(2) ? (p1WayRdatas(2), 0.B(64))) | (p1Matches(3) ? (p1WayRdatas(3), 0.B(64))))).asUInt
    def invalidating(index: Referable[UInt])(using Block): Referable[Bool] =
      if hasCoherence then
        ((snoopState === snoopCompare) & snoopInv & (snoopSet === index)) |
          (snoopAccept & io.backInvReq.get.bits.invalidate & (snoopReqSet === index))
      else false.B
    val snoopInvP1 = invalidating(p1Set)
    val p1Dw          = p1Addr.asBits.bits(addrBits - 1, 3).asUInt
    val lookupDw      = req.addr.asBits.bits(addrBits - 1, 3).asUInt
    val p0StoreHazard = (cacheHit & req.isWrite & (lookupDw === p1Dw)) |
      (dropAlias & (lookupLine === p1Line)) |
      (install & (oldest.line === p1Line))
    val p1HitBase = p1Valid & p1AnyHit & !snoopInvP1 & !p0StoreHazard
    val (p1Rdata, p1EccValid, p1EccDbe, p1EccSyn) =
      if parameter.enableEcc then
        decodeP1Ecc(eccLines1.get, p1Matches, p1Word, p1RdataRaw, p1HitBase)
      else
        (p1RdataRaw, false.B, false.B, 0.U(8))
    val p1Hit  = p1HitBase & !p1EccDbe
    val p1Miss = p1Valid & !p1Hit

    io.eccEvent.foreach { e =>
      driveEccEvent(
        e, addrBits,
        p0EccValid, p0EccDbe, p0EccSyn, req.addr,
        evictEccValid, evictEccDbe, evictEccSyn, evictEccAddr,
        snpEccValid, snpEccDbe, snpEccSyn, snoopAddr,
        p1EccValid, p1EccDbe, p1EccSyn, p1Addr
      )
    }

    // Snapshot validity alongside the virtual read. Select a dword in parallel with tag comparison.
    wireSpecLoadCheck(
      parameter, addrBits, setBits, io.specChk0, io.specResp0,
      spec0S1Valid, spec0S1Set, spec0S1Beat, spec0Set, valid, tags, lines, eccLines,
      aliasProbe, lookupSet, lookup, req.isWrite, lookupDw, lookupLine,
      p0MayWrite, fillSet, flushActive, io.reset.asBool, invalidating(spec0S1Set)
    )
    wireSpecLoadCheck(
      parameter, addrBits, setBits, io.specChk1, io.specResp1,
      spec1S1Valid, spec1S1Set, spec1S1Beat, spec1Set, valid, tags1, lines1, eccLines1,
      aliasProbe, lookupSet, lookup, req.isWrite, lookupDw, lookupLine,
      p0MayWrite, fillSet, flushActive, io.reset.asBool, invalidating(spec1S1Set)
    )

    io.resp1.valid      := p1HoldValid | p1Valid
    io.resp1.bits.reqId := p1HoldValid ? (p1HoldBits.reqId, p1ReqId)
    io.resp1.bits.rdata := p1HoldValid ? (p1HoldBits.rdata, p1Hit ? (p1Rdata, 0.U(64)))
    io.resp1.bits.miss  := p1HoldValid ? (p1HoldBits.miss, p1Miss)

    when(p1HoldValid & io.resp1.ready) {
      p1HoldValid := false.B
    }
    when(p1Valid & !io.resp1.ready) {
      p1HoldValid      := true.B
      p1HoldBits.reqId := p1ReqId
      p1HoldBits.rdata := p1Hit ? (p1Rdata, 0.U(64))
      p1HoldBits.miss  := p1Miss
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
        if hasCoherence then
          when((snoopState === snoopCompare) & snoopMatches(w)) {
            dirty(w)(snoopSet) := false.B
            when(snoopInv) { valid(w)(snoopSet) := false.B }
          }
    }

    wireCachedSafety(
      parameter, io, addrBits, sets, setBits, ptrBits, slots, ways, autonomousFill, hasCoherence,
      head, tail, issue, pending, active, issued, misses, oldest, lookup, deferred,
      lookupLine, lookupDw, filled, headActiveReg, headSet, headPrefetch, headKilled, isPrefetch,
      direct, state, idle, evict, evicted, cleanAlias, cleanFlush, readVictim,
      respValid, req.uncached, req.isWrite, valid, dirty, install, stWrValid, stWrFire, s1WrActive, stWrAged,
      readEn, read1En, readBeatEn, read1BeatEn, dataWrBeatEn,
      spec0Accept, spec1Accept, readOld, snoopAccept, spec0Beat, spec1Beat, stWrBeat,
      spec0S1Valid, spec1S1Valid, spec0S1Set, spec1S1Set, p1Valid, p1HoldValid, p1Hit, p1Dw,
      flushActive, invalidating(spec0S1Set), invalidating(spec1S1Set),
      writeEn, set, fillSet, dropAlias, cacheHit, fillError, retire, space, scMiss, allocate,
      snoopState, snoopCompare, refillInv
    )

    wireCachedCover(
      parameter, io, hasCoherence, s1FastRdHit, cacheHit, p1Hit, req.isWrite,
      lookupLine, p1Line, lookupDw, p1Dw, pending, allocate, install,
      state, evict, bFire, bError, snoopState, snoopCompare, snoopHitDirty
    )

