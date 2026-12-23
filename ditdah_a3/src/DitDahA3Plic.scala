// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import com.vowstar.ditdah.a3.protocol.*
import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

class DitDahA3PlicIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock         = Flipped(Clock())
  val reset         = Flipped(Reset())
  val axi           = Flipped(new AxiBundle(parameter.axi5Parameter.toAxi4Parameter))
  val sourceIrq     = Flipped(UInt(parameter.plicSources))
  val edgeTriggered = Flipped(UInt(parameter.plicSources))
  val meip          = Aligned(UInt(parameter.hartCount))
  val seip          = Aligned(UInt(parameter.hartCount))

/** Standard RISC-V Platform-Level Interrupt Controller (PLIC 1.0) over AXI4.
  *
  * Memory map (26-bit offset from PLIC base):
  * - 0x000000                    : source 0 priority (hardwired 0)
  * - 0x000004 + 4*(s-1)          : source s priority (s = 1..plicSources)
  * - 0x001000 + 4*w              : pending bits (read-only, bit 0 = 0)
  * - 0x002000 + 0x80*ctx + 4*w   : context ctx enable bits (bit 0 = 0)
  * - 0x200000 + 0x1000*ctx       : context ctx priority threshold
  * - 0x200004 + 0x1000*ctx       : context ctx atomic claim (read) / complete (write)
  *
  * Contexts: 2 * hartCount (2*h = hart h M-mode -> meip[h], 2*h+1 = hart h S-mode -> seip[h]).
  */
@generator
object DitDahA3Plic
    extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3PlicIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3Plic"

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3PlicIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val numSources  = parameter.plicSources
    val prioBits    = parameter.plicPriorityBits
    val numHarts    = parameter.hartCount
    val numContexts = 2 * numHarts
    val enableWords = (numSources / 32) + 1
    val srcIdBits   = math.max(1, 32 - Integer.numberOfLeadingZeros(numSources))

    val axiP      = parameter.axi5Parameter.toAxi4Parameter
    val busBits   = axiP.dataBits
    val busBytes  = busBits / 8
    val busShift  = Integer.numberOfTrailingZeros(busBytes)
    val wordCount = busBits / 32
    val wordShift = math.max(1, Integer.numberOfTrailingZeros(wordCount))

    val priorities = Seq.fill(numSources)(RegInit(0.U(prioBits)))
    val thresholds = Seq.fill(numContexts)(RegInit(0.U(prioBits)))
    val enables    = Seq.fill(numContexts)(Seq.fill(numSources)(RegInit(false.B)))
    val pending    = Seq.fill(numSources)(RegInit(false.B))
    val active     = Seq.fill(numSources)(RegInit(false.B))
    val prevIrq    = RegInit(0.U(numSources))
    prevIrq := io.sourceIrq

    // Per-context best enabled pending source: highest priority wins, lowest ID breaks ties.
    val bestPrio = Wire(Vec(numContexts, UInt(prioBits)))
    val bestSrc  = Wire(Vec(numContexts, UInt(srcIdBits)))
    val notify   = Wire(Vec(numContexts, Bool()))
    val levels   = if prioBits <= 4 then (1 << prioBits) - 1 else 0
    val above = Option.when(levels > 0)(priorities.map { priority =>
      (0 until levels).reverse.map(t => (priority > t.U(prioBits)).asBits).reduce(_ ## _)
    })
    for ctx <- 0 until numContexts do
      type Winner = (Referable[UInt], Referable[UInt], Referable[Bool], Option[Referable[Bits]])
      def tournament(lo: Int, hi: Int): Winner =
        if hi - lo == 1 then
          val pendEn   = pending(lo) & enables(ctx)(lo)
          val eligible = pendEn & (priorities(lo) =/= 0.U(prioBits))
          (
            pendEn.?(priorities(lo), 0.U(prioBits)),
            eligible.?((lo + 1).U(srcIdBits), 0.U(srcIdBits)),
            pendEn & (priorities(lo) > thresholds(ctx)),
            above.map(bits => pendEn.?(bits(lo), 0.B(levels)))
          )
        else
          val mid = (lo + hi) / 2
          val (lp, ls, ln, lm) = tournament(lo, mid)
          val (rp, rs, rn, rm) = tournament(mid, hi)
          val left = lm.map(mask => (rm.get & ~mask) === 0.B(levels)).getOrElse(lp >= rp)
          (left.?(lp, rp), left.?(ls, rs), ln | rn, lm.map(_ | rm.get))
      val (priority, source, aboveThreshold, _) = tournament(0, numSources)
      bestPrio(ctx) := priority
      bestSrc(ctx)  := source
      notify(ctx)   := aboveThreshold

    io.meip := (0 until numHarts).reverse.map[Referable[Bits]](h => notify(2 * h).asBits).reduce(_ ## _).asUInt
    io.seip := (0 until numHarts).reverse.map[Referable[Bits]](h => notify(2 * h + 1).asBits).reduce(_ ## _).asUInt

    // 4-state AXI4 slave FSM: 0=IDLE, 1=WAIT_W, 2=SEND_B, 3=SEND_R
    val sIdle  = 0.U(2)
    val sWaitW = 1.U(2)
    val sSendB = 2.U(2)
    val sSendR = 3.U(2)

    val state     = RegInit(0.U(2))
    val addrReg   = RegInit(0.U(26))
    val idReg     = RegInit(0.U(axiP.idBits))
    val sizeReg   = RegInit(2.U(3))
    val beatsLeft = RegInit(0.U(8))
    val burstErr  = RegInit(false.B)
    val rDataReg  = RegInit(0.U(busBits))
    val respErr   = RegInit(false.B)

    def extractWord32(data: Referable[UInt], addr: Referable[UInt])(using Block): Wire[UInt] =
      val lane = addr.asBits.bits(busShift - 1, 2).asUInt
      val out  = Wire(UInt(32)); out := 0.U(32)
      for w <- 0 until wordCount do
        when(lane === w.U(wordShift)) { out := data.asBits.bits(32 * w + 31, 32 * w).asUInt }
      out

    def extractStrb4(strb: Referable[UInt], addr: Referable[UInt])(using Block): Wire[UInt] =
      val lane = addr.asBits.bits(busShift - 1, 2).asUInt
      val out  = Wire(UInt(4)); out := 0.U(4)
      for w <- 0 until wordCount do
        when(lane === w.U(wordShift)) { out := strb.asBits.bits(4 * w + 3, 4 * w).asUInt }
      out

    def placeWord32(word: Referable[UInt], addr: Referable[UInt])(using Block): Wire[UInt] =
      val lane = addr.asBits.bits(busShift - 1, 2).asUInt
      val out  = Wire(UInt(busBits)); out := 0.U(busBits)
      for w <- 0 until wordCount do
        when(lane === w.U(wordShift)) {
          val hiBits = busBits - 32 * (w + 1)
          val loBits = 32 * w
          val placed = (hiBits > 0, loBits > 0) match
            case (true, true)   => (0.B(hiBits) ## word.asBits ## 0.B(loBits)).asUInt
            case (true, false)  => (0.B(hiBits) ## word.asBits).asUInt
            case (false, true)  => (word.asBits ## 0.B(loBits)).asUInt
            case (false, false) => word
          out := placed
        }
      out

    val axi = io.axi
    val acceptWrite = !io.reset.asBool & (state === sIdle) & axi.aw.valid
    val acceptRead  = !io.reset.asBool & (state === sIdle) & !axi.aw.valid & axi.ar.valid
    axi.aw.ready := !io.reset.asBool & (state === sIdle)
    axi.ar.ready := !io.reset.asBool & (state === sIdle) & !axi.aw.valid
    axi.w.ready  := !io.reset.asBool & ((state === sWaitW) | acceptWrite)

    val writeNowSame = acceptWrite & axi.w.valid & axi.w.bits.last & (axi.aw.bits.len === 0.U(8))
    val writeNowWait = (state === sWaitW) & axi.w.valid & axi.w.bits.last & !burstErr
    val writeExec    = writeNowSame | writeNowWait
    val readExec     = acceptRead & (axi.ar.bits.len === 0.U(8))

    val offset = writeNowSame.?(axi.aw.bits.addr.asBits.bits(25, 0).asUInt,
      writeNowWait.?(addrReg, axi.ar.bits.addr.asBits.bits(25, 0).asUInt))
    val activeSize = writeNowSame.?(axi.aw.bits.size,
      writeNowWait.?(sizeReg, axi.ar.bits.size))
    val wWord = extractWord32(axi.w.bits.data, offset)
    val wStrb = extractStrb4(axi.w.bits.strb, offset)

    val permitted = (activeSize === 2.U(3)) & (offset.asBits.bits(1, 0) === 0.B(2)) & (!writeExec | (wStrb === 15.U(4)))
    val doRead    = readExec & permitted
    val doWrite   = writeExec & permitted

    val readData    = Wire(UInt(32)); readData := 0.U(32)
    val addrValid   = Wire(Bool()); addrValid := false.B
    val claimId     = Wire(UInt(srcIdBits)); claimId := 0.U(srcIdBits)
    val claimFired  = Wire(Bool()); claimFired := false.B
    val completeId  = Wire(UInt(srcIdBits)); completeId := 0.U(srcIdBits)
    val completeHit = Wire(Bool()); completeHit := false.B

    // Source 0 priority (read-only 0) and sources 1..numSources priorities
    when(offset === 0.U(26)) { addrValid := true.B; readData := 0.U(32) }
    for s <- 0 until numSources do
      when(offset === (4 * (s + 1)).U(26)) {
        addrValid := true.B
        readData  := (0.B(32 - prioBits) ## priorities(s).asBits).asUInt
        when(doWrite) { priorities(s) := wWord.asBits.bits(prioBits - 1, 0).asUInt }
      }

    // Pending bits (read-only, bit 0 hardwired 0)
    for w <- 0 until enableWords do
      when(offset === (0x001000 + 4 * w).U(26)) {
        addrValid := true.B
        val bits32 = (0 until 32).reverse.map { b =>
          val src = w * 32 + b
          if src >= 1 && src <= numSources then pending(src - 1).asBits else 0.B(1)
        }.reduce(_ ## _)
        readData := bits32.asUInt
      }

    // Per-context enables, priority threshold, and atomic claim/complete
    for ctx <- 0 until numContexts do
      for w <- 0 until enableWords do
        when(offset === (0x002000 + 0x80 * ctx + 4 * w).U(26)) {
          addrValid := true.B
          val bits32 = (0 until 32).reverse.map { b =>
            val src = w * 32 + b
            if src >= 1 && src <= numSources then enables(ctx)(src - 1).asBits else 0.B(1)
          }.reduce(_ ## _)
          readData := bits32.asUInt
          when(doWrite) {
            for b <- 0 until 32 do
              val src = w * 32 + b
              if src >= 1 && src <= numSources then
                enables(ctx)(src - 1) := wWord.asBits.bit(b)
          }
        }
      when(offset === (0x200000 + 0x1000 * ctx).U(26)) {
        addrValid := true.B
        readData  := (0.B(32 - prioBits) ## thresholds(ctx).asBits).asUInt
        when(doWrite) { thresholds(ctx) := wWord.asBits.bits(prioBits - 1, 0).asUInt }
      }
      when(offset === (0x200004 + 0x1000 * ctx).U(26)) {
        addrValid := true.B
        val claimable = bestSrc(ctx)
        readData := (0.B(32 - srcIdBits) ## claimable.asBits).asUInt
        when(doRead & (claimable =/= 0.U(srcIdBits))) {
          claimId    := claimable
          claimFired := true.B
        }
        when(doWrite & (wWord >= 1.U(32)) & (wWord <= numSources.U(32))) {
          val id = wWord.asBits.bits(srcIdBits - 1, 0).asUInt
          val canComplete = (0 until numSources)
            .map[Referable[Bool]](s => (id === (s + 1).U(srcIdBits)) & enables(ctx)(s) & active(s))
            .reduce(_ | _)
          when(canComplete) {
            completeId  := id
            completeHit := true.B
          }
        }
      }

    // Interrupt gateways: latch pending when triggered and not active; claim clears pending & sets active.
    for s <- 0 until numSources do
      val raw        = io.sourceIrq.asBits.bit(s)
      val edge       = io.edgeTriggered.asBits.bit(s)
      val trig       = edge.?(raw & !prevIrq.asBits.bit(s), raw)
      val claimedS   = claimFired & (claimId === (s + 1).U(srcIdBits))
      val completedS = completeHit & (completeId === (s + 1).U(srcIdBits))
      val levelRearm = !edge & raw & completedS
      when((trig & !active(s)) | levelRearm) { pending(s) := true.B }
      when(completedS) { active(s) := false.B }
      when(claimedS) {
        pending(s) := false.B
        active(s)  := true.B
      }

    when(state === sIdle) {
      when(acceptWrite) {
        val wBurst = axi.aw.bits.len =/= 0.U(8)
        addrReg  := axi.aw.bits.addr.asBits.bits(25, 0).asUInt
        idReg    := axi.aw.bits.id
        sizeReg  := axi.aw.bits.size
        burstErr := wBurst
        when(axi.w.valid & axi.w.bits.last) {
          respErr := wBurst | !(permitted & addrValid)
          state   := sSendB
        }.otherwise {
          state := sWaitW
        }
      }.otherwise {
        when(acceptRead) {
          val rBurst = axi.ar.bits.len =/= 0.U(8)
          addrReg   := axi.ar.bits.addr.asBits.bits(25, 0).asUInt
          idReg     := axi.ar.bits.id
          sizeReg   := axi.ar.bits.size
          beatsLeft := axi.ar.bits.len
          burstErr  := rBurst
          respErr   := rBurst | !(permitted & addrValid)
          rDataReg  := (!rBurst & permitted & addrValid).?(placeWord32(readData, offset), 0.U(busBits))
          state     := sSendR
        }
      }
    }
    when(state === sWaitW) {
      when(axi.w.valid & axi.w.bits.last) {
        respErr := burstErr | !(permitted & addrValid)
        state   := sSendB
      }
    }
    when(state === sSendB) {
      when(axi.b.ready) {
        burstErr := false.B
        state    := sIdle
      }
    }
    when(state === sSendR) {
      when(axi.r.ready) {
        when(beatsLeft === 0.U(8)) {
          burstErr := false.B
          state    := sIdle
        }.otherwise {
          beatsLeft := (beatsLeft - 1.U(8)).asBits.bits(7, 0).asUInt
        }
      }
    }

    axi.b.valid     := state === sSendB
    axi.b.bits.id   := idReg
    axi.b.bits.resp := respErr.?(2.U(2), 0.U(2))
    axi.b.bits.user.foreach(_ := 0.U(axiP.userBits))

    axi.r.valid     := state === sSendR
    axi.r.bits.id   := idReg
    axi.r.bits.data := rDataReg
    axi.r.bits.resp := respErr.?(2.U(2), 0.U(2))
    axi.r.bits.last := beatsLeft === 0.U(8)
    axi.r.bits.user.foreach(_ := 0.U(axiP.userBits))

    DitDahA3Formal.safety(parameter) {
      val bBits = axi.b.bits.id.asBits ## axi.b.bits.resp.asBits
      DitDahA3Formal.assertDecoupledStable(axi.b.valid, axi.b.ready, bBits, axiP.idBits + 2, "plic_axi_b_stable")
      val rBits = axi.r.bits.id.asBits ## axi.r.bits.data.asBits ## axi.r.bits.resp.asBits ## axi.r.bits.last.asBits
      DitDahA3Formal.assertDecoupledStable(axi.r.valid, axi.r.ready, rBits, axiP.idBits + busBits + 3, "plic_axi_r_stable")
      DitDahA3Formal.assertActive(!(axi.b.valid & burstErr) | (axi.b.bits.resp === 2.U(2)), "plic_burst_write_slverr")
      DitDahA3Formal.assertActive(!(axi.r.valid & burstErr) | (axi.r.bits.resp === 2.U(2)), "plic_burst_read_slverr")
      val curBurst = (state === sIdle).?(
        acceptWrite.?(axi.aw.bits.len =/= 0.U(8), acceptRead & (axi.ar.bits.len =/= 0.U(8))),
        burstErr
      )
      DitDahA3Formal.assertActive(!(curBurst & (doRead | doWrite)), "plic_burst_never_mutates_state")

      // Reference specification: highest priority among enabled pending sources, lowest ID wins ties.
      def refWinner(lo: Int, hi: Int, ctx: Int): (Referable[UInt], Referable[UInt]) =
        if hi - lo == 1 then
          val elig = pending(lo) & enables(ctx)(lo) & (priorities(lo) =/= 0.U(prioBits))
          (elig.?(priorities(lo), 0.U(prioBits)), elig.?((lo + 1).U(srcIdBits), 0.U(srcIdBits)))
        else
          val mid = (lo + hi) / 2
          val (lp, li) = refWinner(lo, mid, ctx)
          val (rp, ri) = refWinner(mid, hi, ctx)
          val left = lp >= rp
          (left.?(lp, rp), left.?(li, ri))

      val prevClaim       = RegInit(false.B)
      val prevClaimId     = RegInit(0.U(srcIdBits))
      val prevCompleteHit = RegInit(false.B)
      val prevCompleteId  = RegInit(0.U(srcIdBits))
      val prevActive      = Seq.fill(numSources)(RegInit(false.B))
      val prevPending     = Seq.fill(numSources)(RegInit(false.B))
      prevClaim       := claimFired
      prevClaimId     := claimId
      prevCompleteHit := completeHit
      prevCompleteId  := completeId
      for s <- 0 until numSources do
        prevActive(s)  := active(s)
        prevPending(s) := pending(s)
        val wasClaimed   = prevClaim & (prevClaimId === (s + 1).U(srcIdBits))
        val wasCompleted = prevCompleteHit & (prevCompleteId === (s + 1).U(srcIdBits)) & !wasClaimed
        DitDahA3Formal.assertActive(!wasClaimed | (!pending(s) & active(s)), s"plic_claim_clears_pending_sets_active_s$s")
        DitDahA3Formal.assertActive(!wasCompleted | !active(s), s"plic_complete_clears_active_s$s")
        // Active clears ONLY when that exact claimed ID is completed (never for any other ID).
        DitDahA3Formal.assertActive(!(prevActive(s) & !active(s)) | wasCompleted, s"plic_complete_clears_only_claimed_id_s$s")
        // Gateway must not re-pend while source remains active (level rearm allowed on completion).
        DitDahA3Formal.assertActive(!(prevActive(s) & !prevPending(s) & !wasCompleted) | !pending(s), s"plic_no_repend_while_active_s$s")

      val prevSrc0Rd = RegInit(false.B)
      prevSrc0Rd := doRead & (offset === 0.U(26))
      DitDahA3Formal.assertActive(
        !prevSrc0Rd | (axi.r.valid & (axi.r.bits.resp === 0.U(2)) & (axi.r.bits.data === 0.U(busBits))),
        "plic_src0_prio_zero"
      )

      for h <- 0 until numHarts do
        DitDahA3Formal.assertActive(io.meip.asBits.bit(h) === notify(2 * h), s"plic_meip_exact_h$h")
        DitDahA3Formal.assertActive(io.seip.asBits.bit(h) === notify(2 * h + 1), s"plic_seip_exact_h$h")

      val events = (0 until numContexts).map { ctx =>
        val hit      = offset === (0x200004 + 0x1000 * ctx).U(26)
        val claimHit = doRead & hit
        val (highest, id) = refWinner(0, numSources, ctx)
        val claim = claimHit & (id =/= 0.U(srcIdBits))
        val validComplete = (0 until numSources)
          .map[Referable[Bool]](s => enables(ctx)(s) & active(s) & (wWord === (s + 1).U(32)))
          .reduce(_ | _)
        val complete = doWrite & hit & validComplete
        DitDahA3Formal.assertActive(notify(ctx) === (highest > thresholds(ctx)), s"plic_threshold_gating_ctx_$ctx")
        DitDahA3Formal.assertActive((bestSrc(ctx) === id) & (bestPrio(ctx) === highest), s"plic_priority_tiebreak_ctx_$ctx")
        DitDahA3Formal.assertActive(!claimHit | (claimId === id), s"plic_claim_ignores_threshold_ctx_$ctx")
        (claim, complete)
      }
      val expectClaim    = events.map(_._1).reduce(_ | _)
      val expectComplete = events.map(_._2).reduce(_ | _)
      DitDahA3Formal.assertActive((claimFired === expectClaim) & (expectClaim | (claimId === 0.U(srcIdBits))), "plic_claim_exact")
      DitDahA3Formal.assertActive(
        (completeHit === expectComplete) &
          (completeId === expectComplete.?(wWord.asBits.bits(srcIdBits - 1, 0).asUInt, 0.U(srcIdBits))),
        "plic_complete_exact"
      )
      // Single-access AXI FSM guarantees claim and complete never collide on the same cycle.
      DitDahA3Formal.assertActive(!(claimFired & completeHit), "plic_claim_complete_mutex")
    }

    DitDahA3Formal.cover(parameter) {
      DitDahA3Formal.coverActive(claimFired, "plic_cover_claim_fire")
      DitDahA3Formal.coverActive(claimFired & !notify(0) & (offset === 0x200004.U(26)), "plic_cover_poll_claim_below_thresh")
      DitDahA3Formal.coverActive(completeHit, "plic_cover_complete_fire")
      DitDahA3Formal.coverActive(io.meip.asBits.bit(0), "plic_cover_meip0_asserted")
      DitDahA3Formal.coverActive(io.seip.asBits.bit(0), "plic_cover_seip0_asserted")
    }
