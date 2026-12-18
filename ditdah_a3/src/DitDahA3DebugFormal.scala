// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import com.vowstar.ditdah.a3.protocol.{AxiAddress, AxiParameter}
import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

/** Whitebox Formal-layer SVA properties for JTAG DTM, DMI Bridge, Debug Module,
  * Sdtrig Triggers, Q-Channel PowerCtrl, and Smrnmi CSRs.
  */
object DitDahA3DebugFormal:
  private def packAxiAddress(bus: AxiParameter, ch: Referable[AxiAddress])(using
    Arena, Context, Block, InstanceContext
  ): (Referable[Bits], Int) =
    val base = ch.id.asBits ## ch.addr.asBits ## ch.len.asBits ## ch.size.asBits ##
      ch.burst.asBits ## ch.lock.asBits ## ch.cache.asBits ## ch.prot.asBits ## ch.qos.asBits
    val baseW = bus.idBits + bus.addressBits + 8 + 3 + 2 + 1 + 4 + 3 + 4
    ch.region match
      case Some(reg) => (base ## reg.asBits, baseW + bus.regionBits)
      case None      => (base, baseW)

  def jtagDtm(
    parameter: DitDahA3Parameter,
    io: Interface[DitDahA3JtagDtmIO],
    state: Referable[UInt],
    ir: Referable[UInt],
    drShift: Referable[Bits],
    sticky: Referable[UInt],
    waiting: Referable[Bool],
    reqValid: Referable[Bool],
    responseData: Referable[UInt],
    address: Referable[UInt],
    effectiveTrstReset: Referable[Bool],
    attempt: Referable[Bool],
    completing: Referable[Bool]
  )(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope, Seq[LayerTree],
    sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    DitDahA3Formal.assume(parameter):
      DitDahA3Formal.assumeActive(
        !io.dmi.response.valid | (io.dmi.response.bits.status =/= 1.U(2)),
        "jtag_dtm_assume_resp_status_legal"
      )
    DitDahA3Formal.safety(parameter):
      val rawReset = io.reset.asBool | effectiveTrstReset
      DitDahA3Formal.assertActive(rawReset | io.dmi.response.ready, "jtag_dtm_resp_always_ready")
      DitDahA3Formal.assertActive(rawReset | (sticky =/= 1.U(2)), "jtag_dtm_sticky_never_reserved")
      DitDahA3Formal.assertActive(
        rawReset | !io.dmi.request.valid |
          (waiting & ((io.dmi.request.bits.op === 1.U(2)) | (io.dmi.request.bits.op === 2.U(2)))),
        "jtag_dtm_req_valid_preconditions"
      )
      val prevTlr         = RegInit(false.B)
      val prevHardReset   = RegInit(false.B)
      val prevDmiReset    = RegInit(false.B)
      val prevBusyOverrun = RegInit(false.B)
      val prevReqLaunch   = RegInit(false.B)
      val prevReqAddr     = RegInit(0.U(7))
      val prevReqStall    = RegInit(false.B)
      val prevStallBits   = RegInit(0.B(41))
      val hardReset       = (state === 8.U(4)) & (ir === 16.U(5)) & drShift.bit(17)
      val dmiReset        = (state === 8.U(4)) & (ir === 16.U(5)) & drShift.bit(16)
      val reqBitsNow      = io.dmi.request.bits.address.asBits ## io.dmi.request.bits.data.asBits ## io.dmi.request.bits.op.asBits
      prevTlr         := state === 0.U(4)
      prevHardReset   := hardReset
      prevDmiReset    := dmiReset & !hardReset & (state =/= 0.U(4))
      prevBusyOverrun := attempt & (waiting | reqValid) & !hardReset & (state =/= 0.U(4))
      prevReqLaunch   := attempt & !waiting & !reqValid & !hardReset & (state =/= 0.U(4))
      prevReqAddr     := drShift.bits(40, 34).asUInt
      prevReqStall    := reqValid & !io.dmi.request.ready & !hardReset & (state =/= 0.U(4))
      prevStallBits   := reqBitsNow
      DitDahA3Formal.assertActive(
        rawReset | !(prevTlr | prevHardReset) |
          (!waiting & !reqValid & (sticky === 0.U(2)) & (responseData === 0.U(32)) & (address === 0.U(7))),
        "jtag_dtm_reset_clears_state"
      )
      DitDahA3Formal.assertActive(rawReset | !prevDmiReset | (sticky === 0.U(2)), "jtag_dtm_dmireset_clears_sticky")
      DitDahA3Formal.assertActive(rawReset | !prevBusyOverrun | (sticky === 3.U(2)), "jtag_dtm_overrun_sets_busy_sticky")
      DitDahA3Formal.assertActive(
        rawReset | !prevReqLaunch | (waiting & reqValid & (address === prevReqAddr)),
        "jtag_dtm_req_sets_waiting_and_addr"
      )
      DitDahA3Formal.assertActive(
        rawReset | !prevReqStall | (reqValid & (reqBitsNow === prevStallBits)),
        "jtag_dtm_req_stable_while_stalled"
      )
    DitDahA3Formal.cover(parameter):
      DitDahA3Formal.coverActive(io.dmi.request.valid & (io.dmi.request.bits.op === 1.U(2)), "jtag_dtm_cover_dmi_read")
      DitDahA3Formal.coverActive(io.dmi.request.valid & (io.dmi.request.bits.op === 2.U(2)), "jtag_dtm_cover_dmi_write")
      DitDahA3Formal.coverActive(completing, "jtag_dtm_cover_dmi_complete")
      DitDahA3Formal.coverActive(sticky === 3.U(2), "jtag_dtm_cover_sticky_busy")
      DitDahA3Formal.coverActive((state === 8.U(4)) & (ir === 16.U(5)) & drShift.bit(16), "jtag_dtm_cover_dmireset")

  def dmiBridgeUpstream(
    parameter: DitDahA3Parameter,
    io: Interface[DitDahA3DmiBridgeIO],
    tapReset: Ref[Reset],
    busy: Referable[Bool],
    ackSync: Referable[Bool],
    toggle: Referable[Bool],
    payload: Referable[Bits]
  )(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope, Seq[LayerTree],
    sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    DitDahA3Formal.assume(parameter):
      val prevUpStall = RegInit(false.B)
      prevUpStall := io.upstream.request.valid & !io.upstream.request.ready
      DitDahA3Formal.assumeActive(!prevUpStall | io.upstream.request.valid, "dmi_bridge_assume_up_req_stable")
    DitDahA3Formal.safety(parameter):
      DitDahA3Formal.assertActive(
        io.upstream.request.ready === (!busy & !tapReset.asBool & (ackSync === toggle)),
        "dmi_bridge_up_ready_exact"
      )
      DitDahA3Formal.assertActive(io.upstream.response.valid === (busy & (ackSync === toggle)), "dmi_bridge_up_resp_valid_exact")
      DitDahA3Formal.assertActive(!(busy & io.upstream.request.ready), "dmi_bridge_no_req_while_busy")
      DitDahA3Formal.assertActive(!((ackSync =/= toggle) & io.upstream.request.ready), "dmi_bridge_no_req_while_cdc_inflight")
      DitDahA3Formal.assertActive(!(!busy & io.upstream.response.valid), "dmi_bridge_no_resp_when_idle")
      val prevBusyHold = RegInit(false.B)
      val prevPayload  = RegInit(0.B(41))
      val prevToggle   = RegInit(false.B)
      prevBusyHold := busy & !(io.upstream.response.valid & io.upstream.response.ready)
      prevPayload  := payload
      prevToggle   := toggle
      DitDahA3Formal.assertActive(
        io.reset.asBool | !prevBusyHold | (busy & (payload === prevPayload) & (toggle === prevToggle)),
        "dmi_bridge_cdc_payload_stable_while_busy"
      )
    DitDahA3Formal.cover(parameter):
      DitDahA3Formal.coverActive(io.upstream.request.valid & io.upstream.request.ready, "dmi_bridge_cover_up_req_fire")
      DitDahA3Formal.coverActive(io.upstream.response.valid & io.upstream.response.ready, "dmi_bridge_cover_up_resp_fire")

  def dmiBridgeDownstream(
    parameter: DitDahA3Parameter,
    io: Interface[DitDahA3DmiBridgeIO],
    requestSync: Referable[Bool],
    ack: Referable[Bool],
    waiting: Referable[Bool],
    accepted: Referable[Bool]
  )(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope, Seq[LayerTree],
    sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    DitDahA3Formal.assume(parameter):
      DitDahA3Formal.assumeActive(
        !io.downstream.response.valid | waiting | accepted,
        "dmi_bridge_assume_down_resp_only_when_active"
      )
    DitDahA3Formal.safety(parameter):
      DitDahA3Formal.assertActive(
        io.downstream.request.valid === ((requestSync =/= ack) & !waiting),
        "dmi_bridge_down_req_valid_exact"
      )
      DitDahA3Formal.assertActive(
        io.downstream.response.ready === (waiting | accepted),
        "dmi_bridge_down_resp_ready_exact"
      )
      DitDahA3Formal.assertActive(
        !(waiting & io.downstream.request.valid),
        "dmi_bridge_no_down_req_while_waiting"
      )
    DitDahA3Formal.cover(parameter):
      DitDahA3Formal.coverActive(io.downstream.request.valid & io.downstream.request.ready, "dmi_bridge_cover_down_req_fire")
      DitDahA3Formal.coverActive(io.downstream.response.valid & io.downstream.response.ready, "dmi_bridge_cover_down_resp_fire")

  def debugModule(
    parameter: DitDahA3Parameter,
    io: Interface[DitDahA3DebugModuleIO],
    active: Referable[Bool],
    controlClear: Referable[Bool],
    busy: Referable[Bool],
    completing: Referable[Bool],
    error: Referable[UInt],
    command: Referable[UInt],
    blockedAccess: Referable[Bool],
    commandWrite: Referable[Bool],
    dmiAccess: Referable[Bool],
    dmiAddress: Referable[UInt],
    dmiReadData: Referable[UInt],
    resetHaltReq: Seq[Referable[Bool]],
    resetHaltPending: Seq[Referable[Bool]],
    clrResetHaltMask: Seq[Referable[Bool]],
    sbBusy: Referable[Bool],
    sbBusyError: Referable[Bool],
    sbError: Referable[UInt],
    sbBusErr: Referable[Bool]
  )(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope, Seq[LayerTree],
    sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    val harts = parameter.hartCount
    DitDahA3Formal.safety(parameter):
      val seen             = RegInit(false.B)
      val prevActive       = RegInit(false.B)
      val prevControlClear = RegInit(false.B)
      val prevHartsReset   = RegInit(false.B)
      val prevBusy         = RegInit(false.B)
      val prevCompleting   = RegInit(false.B)
      val prevError        = RegInit(0.U(3))
      val prevCommand      = RegInit(0.U(32))
      val prevBlocked      = RegInit(false.B)
      val prevCmdWrite     = RegInit(false.B)
      seen             := true.B
      prevActive       := active
      prevControlClear := controlClear
      prevHartsReset   := io.hartsReset
      prevBusy         := busy
      prevCompleting   := completing
      prevError        := error
      prevCommand      := command
      prevBlocked      := blockedAccess
      prevCmdWrite     := commandWrite

      val stayActive = seen & prevActive & !prevControlClear
      DitDahA3Formal.assertActive(
        !(seen & (!prevActive | prevControlClear)) | (!busy & (error === 0.U(3))),
        "dm_inactive_clears_busy_and_error"
      )
      DitDahA3Formal.assertActive(
        !(stayActive & !prevHartsReset & prevBusy & prevBlocked & (prevError === 0.U(3))) | (error === 1.U(3)),
        "dm_busy_blocks_state_sets_cmderr1"
      )
      DitDahA3Formal.assertActive(
        !(stayActive & !prevHartsReset & prevBusy & !prevCompleting) | (command === prevCommand),
        "dm_busy_preserves_command"
      )
      DitDahA3Formal.assertActive(
        !(stayActive & !prevHartsReset & !prevBusy & (prevError =/= 0.U(3)) & prevCmdWrite) | (!busy & (error === prevError)),
        "dm_cmderr_nonzero_blocks_new_command"
      )

      val haltsumBits = (0 until harts).reverse.map(n => io.harts(n).status.halted.asBits).reduce(_ ## _)
      val expectedHaltsum = (if harts < 32 then (0.B(32 - harts) ## haltsumBits) else haltsumBits).asUInt
      DitDahA3Formal.assertActive(
        !(dmiAccess & (dmiAddress === 0x40.U(7))) | (dmiReadData === expectedHaltsum),
        "dm_haltsum0_matches_hart_modes"
      )

      for n <- 0 until harts do
        val prevRhr = RegInit(false.B)
        val prevClr = RegInit(false.B)
        prevRhr := resetHaltReq(n)
        prevClr := clrResetHaltMask(n)
        DitDahA3Formal.assertActive(
          !(stayActive & prevHartsReset & prevRhr & !prevClr) | (resetHaltReq(n) & resetHaltPending(n)),
          s"dm_resethaltreq_persists_hart_$n"
        )
        DitDahA3Formal.assertActive(
          !(active & resetHaltPending(n)) | io.harts(n).ctrl.haltReq,
          s"dm_resethaltreq_asserts_haltreq_$n"
        )

      val axi = io.sba
      val bus = AxiParameter(parameter.physicalAddressBits, 64, 1)
      for (name, channel) <- Seq(("ar", axi.ar), ("aw", axi.aw)) do
        val (bits, width) = packAxiAddress(bus, channel.bits)
        DitDahA3Formal.assertDecoupledStable(channel.valid, channel.ready, bits, width, s"dm_sba_${name}_valid_stable")
      val w = axi.w.bits
      val wPayload = w.data.asBits ## w.strb.asBits ## w.last.asBits
      DitDahA3Formal.assertDecoupledStable(axi.w.valid, axi.w.ready, wPayload, 73, "dm_sba_w_valid_stable")
      DitDahA3Formal.assertActive(!axi.w.valid | w.last, "dm_sba_single_beat")

      val prevDmiAccess   = RegInit(false.B)
      val prevDmiOp       = RegInit(0.U(2))
      val prevSbBusyError = RegInit(false.B)
      val prevSbBusErr    = RegInit(false.B)
      prevDmiAccess   := dmiAccess
      prevDmiOp       := io.dmi.request.bits.op
      prevSbBusyError := sbBusyError
      prevSbBusErr    := sbBusErr
      DitDahA3Formal.assertActive(
        !(stayActive & prevDmiAccess & (prevDmiOp === 0.U(2)) & !prevSbBusyError) | !sbBusyError,
        "dm_sba_nop_no_busyerror"
      )
      DitDahA3Formal.assertActive(
        !(stayActive & prevSbBusErr) | (sbError === 2.U(3)),
        "dm_sba_bus_err_not_dropped"
      )

    DitDahA3Formal.cover(parameter):
      DitDahA3Formal.coverActive(active & resetHaltPending(0) & !io.hartsReset, "dm_cover_resethaltreq_asserts_halt")
      DitDahA3Formal.coverActive(dmiAccess & (dmiAddress === 0x40.U(7)) & (dmiReadData =/= 0.U(32)), "dm_cover_haltsum0_nonzero")
      DitDahA3Formal.coverActive(blockedAccess & (error === 0.U(3)), "dm_cover_busy_cmderr1")
      DitDahA3Formal.coverActive(completing, "dm_cover_abstract_complete")
      val abortPending = RegInit(false.B)
      val sbaDone = (io.sba.r.valid & io.sba.r.ready & io.sba.r.bits.last) | (io.sba.b.valid & io.sba.b.ready)
      abortPending := (abortPending | (!active & sbBusy)) & !sbaDone
      DitDahA3Formal.coverActive(abortPending & sbaDone, "dm_cover_sba_abort_drains")

  def triggers(
    parameter: DitDahA3Parameter,
    io: Interface[DitDahA3TriggersIO],
    tselect: Referable[UInt],
    tType: Seq[Referable[UInt]],
    tDmode: Seq[Referable[Bool]],
    tAction: Seq[Referable[Bool]],
    tChain: Seq[Referable[Bool]],
    tMatch: Seq[Referable[UInt]],
    tPriv: Seq[Referable[UInt]],
    tAccess: Seq[Referable[UInt]],
    tPending: Seq[Referable[Bool]],
    tdata2: Seq[Referable[UInt]],
    tMselect: Seq[Referable[Bool]],
    tMvalue: Seq[Referable[UInt]],
    tSselect: Seq[Referable[Bool]],
    tSvalue: Seq[Referable[UInt]],
    mcontext: Referable[UInt],
    scontext: Referable[UInt],
    regCtxMatch: Seq[Referable[Bool]],
    mte: Referable[Bool],
    rawChain: Seq[Referable[Bool]],
    isChain: Seq[Referable[Bool]],
    rawMatch: Seq[Referable[Bool]],
    mcFires: Seq[Referable[Bool]],
    icountFireNow: Seq[Referable[Bool]],
    etriggerFireNow: Seq[Referable[Bool]],
    trapDestM: Referable[Bool],
    nextSlotPending: Seq[Referable[Bool]]
  )(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope, Seq[LayerTree],
    sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    val n       = parameter.triggerCount
    val idxBits = math.max(1, 32 - Integer.numberOfLeadingZeros(n - 1))
    DitDahA3Formal.safety(parameter):
      val seen         = RegInit(false.B)
      val prevTselect  = RegInit(0.U(idxBits))
      val prevOobWrite = RegInit(false.B)
      seen         := true.B
      prevTselect  := tselect
      prevOobWrite := io.csr.write & (io.csr.writeAddress === 0x7a0.U(12)) & (io.csr.writeData >= n.U(64))

      DitDahA3Formal.assertActive((0.B(1) ## tselect.asBits).asUInt < n.U(idxBits + 1), "triggers_tselect_in_bounds")
      DitDahA3Formal.assertActive(!(seen & prevOobWrite) | (tselect === prevTselect), "triggers_tselect_oob_write_ignored")
      DitDahA3Formal.assertActive(!tChain(n - 1), "triggers_last_chain_zero")
      DitDahA3Formal.assertActive(!io.csr.debugMode | (!io.matchFire & !io.postTriggerDebug), "triggers_suppressed_in_debug_mode")

      val mMode = !io.csr.debugMode & (io.priv === 3.U(2)) & !io.virt
      DitDahA3Formal.assertActive(!(mMode & !mte & io.matchFire) | io.matchDebug, "triggers_mte_gates_m_action0")

      val prevDebug = RegInit(false.B)
      prevDebug := io.csr.debugMode
      var predecessorsMatch: Referable[Bool] = true.B
      for i <- 0 until n do
        val prevDmode  = RegInit(false.B)
        val prevType   = RegInit(15.U(4))
        val prevAct    = RegInit(false.B)
        val prevCh     = RegInit(false.B)
        val prevMt     = RegInit(0.U(2))
        val prevPv     = RegInit(0.U(5))
        val prevAcc    = RegInit(0.U(3))
        val prevData2  = RegInit(0.U(64))
        val prevMsel   = RegInit(false.B)
        val prevMvalue = RegInit(0.U(13))
        val prevSsel   = RegInit(false.B)
        val prevSvalue = RegInit(0.U(32))
        prevDmode  := tDmode(i)
        prevType   := tType(i)
        prevAct    := tAction(i)
        prevCh     := tChain(i)
        prevMt     := tMatch(i)
        prevPv     := tPriv(i)
        prevAcc    := tAccess(i)
        prevData2  := tdata2(i)
        prevMsel   := tMselect(i)
        prevMvalue := tMvalue(i)
        prevSsel   := tSselect(i)
        prevSvalue := tSvalue(i)

        val expectedCtx = (!tMselect(i) | (mcontext === tMvalue(i))) &
          (if parameter.enableSupervisor then (!tSselect(i) | (scontext === tSvalue(i))) else true.B)
        DitDahA3Formal.assertActive(regCtxMatch(i) === expectedCtx, s"triggers_ctxmatch_exact_$i")

        val nonDebugOnDmode = seen & !prevDebug & prevDmode
        val stateStable = (tDmode(i) === prevDmode) & (tType(i) === prevType) & (tAction(i) === prevAct) &
          (tChain(i) === prevCh) & (tMatch(i) === prevMt) & (tPriv(i) === prevPv) & (tAccess(i) === prevAcc) &
          (tdata2(i) === prevData2) & (tMselect(i) === prevMsel) & (tMvalue(i) === prevMvalue) &
          (tSselect(i) === prevSsel) & (tSvalue(i) === prevSvalue)
        DitDahA3Formal.assertActive(!nonDebugOnDmode | stateStable, s"triggers_dmode_protects_slot_$i")
        DitDahA3Formal.assertActive(!(seen & !prevDebug & !prevDmode) | !tDmode(i), s"triggers_nondebug_cannot_set_dmode_$i")
        DitDahA3Formal.assertActive(!tAction(i) | tDmode(i), s"triggers_action1_requires_dmode_$i")

        DitDahA3Formal.assertActive(!(io.commitTriggerFire & etriggerFireNow(i)), s"triggers_etrigger_no_self_loop_$i")
        DitDahA3Formal.assertActive(
          !(etriggerFireNow(i) & !tAction(i) & trapDestM & !tPending(i) & !io.csr.write & !icountFireNow(i)) | !nextSlotPending(i),
          s"triggers_etrigger_no_m_ghost_pending_$i"
        )
        DitDahA3Formal.assertActive(!rawChain(i) | !mcFires(i), s"triggers_chain_nonterminal_no_fire_$i")
        if i > 0 then
          val currIsMc = (tType(i) === 2.U(4)) | (tType(i) === 6.U(4))
          DitDahA3Formal.assertActive(!tChain(i - 1) | currIsMc, s"triggers_chain_next_is_mc_$i")
          DitDahA3Formal.assertActive(!(tChain(i - 1) & (tDmode(i - 1) =/= tDmode(i))), s"triggers_no_nondebug_chain_into_dmode_$i")
          DitDahA3Formal.assertActive(!(tDmode(i - 1) =/= tDmode(i)) | !isChain(i - 1), s"triggers_chain_dmode_boundary_$i")
          predecessorsMatch = !isChain(i - 1) | (predecessorsMatch & rawMatch(i - 1))
          DitDahA3Formal.assertActive(!mcFires(i) | predecessorsMatch, s"triggers_chain_requires_pred_$i")

    DitDahA3Formal.cover(parameter):
      val curDmode = (0 until n).map(i => (tselect === i.U(idxBits)) & tDmode(i)).reduce(_ | _)
      DitDahA3Formal.coverActive(
        !io.csr.debugMode & io.csr.write & (io.csr.writeAddress === 0x7a1.U(12)) & curDmode,
        "triggers_cover_dmode_write_blocked"
      )
      if n >= 2 then
        DitDahA3Formal.coverActive(isChain(0) & mcFires(1), "triggers_cover_chain_fire")
        DitDahA3Formal.coverActive(
          !io.csr.debugMode & io.csr.write & (io.csr.writeAddress === 0x7a1.U(12)) & (tselect === 0.U(idxBits)) &
            io.csr.writeData.asBits.bit(11) & tDmode(1),
          "triggers_cover_dmode_chain_blocked"
        )
      DitDahA3Formal.coverActive(mcFires(0) & (tMatch(0) === 1.U(2)), "triggers_cover_napot_match")
      DitDahA3Formal.coverActive(icountFireNow.reduce(_ | _), "triggers_cover_icount_fire")

  def powerCtrl(
    parameter: DitDahA3Parameter,
    io: Interface[DitDahA3PowerCtrlIO],
    state: Referable[UInt],
    canStop: Referable[Bool],
    bypassClockGate: Referable[Bool]
  )(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope, Seq[LayerTree],
    sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    if parameter.enableChiSysco then
      DitDahA3Formal.assume(parameter):
        val q             = io.qchannel
        val prevValidA    = RegInit(false.B)
        val prevSyscoReqA = RegInit(true.B)
        val prevSyscoAckA = RegInit(false.B)
        val prevReqnA     = RegInit(true.B)
        val prevAcceptnA  = RegInit(true.B)
        val prevDenyA     = RegInit(false.B)
        prevValidA    := true.B
        prevSyscoReqA := io.syscoReq.get
        prevSyscoAckA := io.syscoAck.get
        prevReqnA     := q.qreqn
        prevAcceptnA  := q.qacceptn
        prevDenyA     := q.qdeny
        DitDahA3Formal.assumeActive(
          !prevValidA | !(prevSyscoAckA === false.B & io.syscoAck.get) | prevSyscoReqA,
          "qch_assume_sysco_ack_rise_requires_req"
        )
        DitDahA3Formal.assumeActive(
          !prevValidA | !(prevSyscoAckA & !io.syscoAck.get) | !prevSyscoReqA,
          "qch_assume_sysco_ack_fall_requires_no_req"
        )
        DitDahA3Formal.assumeActive(
          !prevValidA | !(!prevReqnA & prevAcceptnA & !prevDenyA) | !q.qreqn,
          "qch_assume_qreqn_hold_low_until_resp"
        )
        DitDahA3Formal.assumeActive(
          !prevValidA | !(prevReqnA & !prevAcceptnA) | q.qreqn,
          "qch_assume_qreqn_hold_high_until_accept"
        )

    DitDahA3Formal.safety(parameter):
      val q             = io.qchannel
      val prevValid     = RegInit(false.B)
      val prevAcceptn   = RegInit(true.B)
      val prevDeny      = RegInit(false.B)
      val prevReqn      = RegInit(true.B)
      val prevCanStop   = RegInit(false.B)
      val prevNeedFlush = RegInit(false.B)
      val prevFlushDone = RegInit(false.B)
      val prevState     = RegInit((if parameter.enableChiSysco then DitDahA3PowerCtrl.QSyscoConn else DitDahA3PowerCtrl.QRun).U(3))

      prevValid     := true.B
      prevAcceptn   := q.qacceptn
      prevDeny      := q.qdeny
      prevReqn      := q.qreqn
      prevCanStop   := canStop
      prevNeedFlush := io.needL2Flush
      prevFlushDone := q.l2FlushDone
      prevState     := state

      val maxState = if parameter.enableChiSysco then DitDahA3PowerCtrl.QSyscoConn else DitDahA3PowerCtrl.QDenied
      DitDahA3Formal.assertActive(state <= maxState.U(3), "qch_state_legal")
      DitDahA3Formal.assertActive(!(!q.qacceptn & q.qdeny), "qch_no_accept_and_deny")
      DitDahA3Formal.assertActive(!(q.clockGateEn & bypassClockGate), "qch_dft_clock_bypass_blocks_gate")
      DitDahA3Formal.assertActive(!(q.clockGateEn & q.qacceptn), "qch_clock_gate_only_when_stopped")

      val acceptFall = prevValid & prevAcceptn & !q.qacceptn
      val acceptRise = prevValid & !prevAcceptn & q.qacceptn
      val denyRise   = prevValid & !prevDeny & q.qdeny
      val denyFall   = prevValid & prevDeny & !q.qdeny

      DitDahA3Formal.assertActive(!(acceptFall & (denyRise | denyFall)), "qch_no_simultaneous_edges_fall")
      DitDahA3Formal.assertActive(!(acceptRise & (denyRise | denyFall)), "qch_no_simultaneous_edges_rise")
      DitDahA3Formal.assertActive(!acceptFall | (!prevReqn & !prevDeny & prevCanStop), "qch_accept_fall_requires_req_and_idle")
      if !parameter.enableChiSysco then
        DitDahA3Formal.assertActive(
          !acceptFall | ((prevState === DitDahA3PowerCtrl.QRequest.U(3)) & !prevNeedFlush) |
            ((prevState === DitDahA3PowerCtrl.QFlush.U(3)) & prevFlushDone),
          "qch_accept_fall_requires_flush_complete"
        )
      else
        val prevSyscoReq = RegInit(true.B)
        val prevSyscoAck = RegInit(false.B)
        prevSyscoReq := io.syscoReq.get
        prevSyscoAck := io.syscoAck.get
        val syscoReqRise = prevValid & !prevSyscoReq & io.syscoReq.get
        val syscoReqFall = prevValid & prevSyscoReq & !io.syscoReq.get
        val inConnectedStates = (state === DitDahA3PowerCtrl.QRun.U(3)) |
          (state === DitDahA3PowerCtrl.QRequest.U(3)) |
          (state === DitDahA3PowerCtrl.QFlush.U(3)) |
          (state === DitDahA3PowerCtrl.QDenied.U(3))
        DitDahA3Formal.assertActive(!inConnectedStates | io.syscoAck.get, "qch_connected_states_have_sysco_ack")
        DitDahA3Formal.assertActive(!(state === DitDahA3PowerCtrl.QStopped.U(3)) | !io.syscoAck.get, "qch_stopped_has_sysco_ack_low")
        DitDahA3Formal.assertActive(!((state === DitDahA3PowerCtrl.QSyscoConn.U(3)) & !q.qacceptn) | q.qreqn, "qch_reconn_from_stop_has_qreqn_high")
        DitDahA3Formal.assertActive(!syscoReqFall | prevSyscoAck, "qch_sysco_req_fall_requires_ack_high")
        DitDahA3Formal.assertActive(!syscoReqRise | !prevSyscoAck, "qch_sysco_req_rise_requires_ack_low")
        DitDahA3Formal.assertActive(
          !acceptFall | ((prevState === DitDahA3PowerCtrl.QSyscoDisconn.U(3)) & !prevSyscoReq & !prevSyscoAck),
          "qch_accept_fall_requires_sysco_disconnected"
        )
        DitDahA3Formal.assertActive(
          !acceptRise | ((prevState === DitDahA3PowerCtrl.QSyscoConn.U(3)) & prevSyscoReq & prevSyscoAck),
          "qch_accept_rise_requires_sysco_connected"
        )
        DitDahA3Formal.assertActive(
          !syscoReqFall | ((prevState === DitDahA3PowerCtrl.QRequest.U(3)) & !prevNeedFlush & prevCanStop) |
            ((prevState === DitDahA3PowerCtrl.QFlush.U(3)) & prevFlushDone & prevCanStop),
          "qch_sysco_disconn_requires_flush_complete"
        )
        DitDahA3Formal.assertActive(!(q.clockGateEn & (io.syscoReq.get | io.syscoAck.get)), "qch_clock_gate_requires_sysco_idle")
      DitDahA3Formal.assertActive(!acceptRise | (prevReqn & !prevDeny), "qch_accept_rise_requires_req_high")
      DitDahA3Formal.assertActive(!denyRise | (!prevReqn & prevAcceptn & !prevCanStop), "qch_deny_rise_requires_req_and_active")
      DitDahA3Formal.assertActive(!denyFall | (prevReqn & prevAcceptn), "qch_deny_fall_requires_req_high")

    DitDahA3Formal.cover(parameter):
      val q = io.qchannel
      DitDahA3Formal.coverActive(!q.qacceptn & q.clockGateEn, "qch_cover_stopped_clock_gated")
      DitDahA3Formal.coverActive(q.qdeny, "qch_cover_denied")
      DitDahA3Formal.coverActive(q.l2FlushReq, "qch_cover_l2_flush")
      if parameter.enableChiSysco then
        DitDahA3Formal.coverActive(state === DitDahA3PowerCtrl.QSyscoDisconn.U(3), "qch_cover_sysco_disconn")
        DitDahA3Formal.coverActive((state === DitDahA3PowerCtrl.QSyscoConn.U(3)) & !q.qacceptn, "qch_cover_sysco_reconn")
        DitDahA3Formal.coverActive((state === DitDahA3PowerCtrl.QRun.U(3)) & io.syscoReq.get & io.syscoAck.get, "qch_cover_sysco_run")

  def smrnmiCsr(
    parameter: DitDahA3Parameter,
    io: Interface[DitDahA3CsrIO],
    csrWriteEn: Referable[Bool],
    nmie: Referable[Bool],
    mnpp: Referable[UInt],
    mnpv: Referable[Bool],
    rnmiTrap: Referable[Bool],
    mnret: Referable[Bool]
  )(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope, Seq[LayerTree],
    sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    if parameter.enableSmrnmi then
      DitDahA3Formal.safety(parameter):
        val prevNmie      = RegInit(false.B)
        val prevRnmiTrap  = RegInit(false.B)
        val prevMnret     = RegInit(false.B)
        val prevSwSetNmie = RegInit(false.B)
        prevNmie      := nmie
        prevRnmiTrap  := rnmiTrap
        prevMnret     := mnret
        prevSwSetNmie := csrWriteEn & (io.writeAddress === 0x744.U(12)) & io.writeData.asBits.bit(3)

        DitDahA3Formal.assertActive(mnpp =/= 2.U(2), "smrnmi_mnpp_valid")
        DitDahA3Formal.assertActive(!(prevNmie & !nmie) | prevRnmiTrap, "smrnmi_nmie_cleared_only_by_rnmi")
        DitDahA3Formal.assertActive(!prevRnmiTrap | !nmie, "smrnmi_rnmi_trap_clears_nmie")
        val expectedResetMnpp = if parameter.enableSupervisor then 0.U(2) else 3.U(2)
        DitDahA3Formal.assertActive(!(prevMnret & !prevRnmiTrap) | nmie, "smrnmi_mnret_sets_nmie")
        DitDahA3Formal.assertActive(!(prevMnret & !prevRnmiTrap) | (mnpp === expectedResetMnpp), "smrnmi_mnret_resets_mnpp")
        DitDahA3Formal.assertActive(!(prevMnret & !prevRnmiTrap) | !mnpv, "smrnmi_mnret_resets_mnpv")
        DitDahA3Formal.assertActive(!(prevSwSetNmie & !prevRnmiTrap) | nmie, "smrnmi_sw_sets_nmie")
        DitDahA3Formal.assertActive(!(!nmie) | !io.rnmiPending.get, "smrnmi_defers_rnmi_when_nmie_zero")
        DitDahA3Formal.assertActive(!(!nmie) | !io.interruptPending, "smrnmi_masks_regular_irq_when_nmie_zero")

      DitDahA3Formal.cover(parameter):
        val prevNmie  = RegInit(false.B)
        val prevMnret = RegInit(false.B)
        prevNmie  := nmie
        prevMnret := mnret
        DitDahA3Formal.coverActive(prevNmie & !nmie, "smrnmi_cover_nmie_cleared_by_rnmi")
        DitDahA3Formal.coverActive(!prevNmie & nmie & prevMnret, "smrnmi_cover_mnret_re_enables_nmie")
