// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

/** Whitebox Formal-layer properties for RVV 1.0 execution and memory units. */
object DitDahA3VectorFormal:
  def vectorTopCtrl(
    parameter: DitDahA3Parameter,
    faultInFlight: Referable[Bool],
    lsuCommitFire: Referable[Bool],
    lsuRespFault: Referable[Bool],
    lsuCanLaunch: Referable[Bool],
    permCanLaunch: Referable[Bool],
    canStreamChain: Referable[Bool],
    lsuActive: Referable[Bool],
    permR2Cnt: Option[Referable[UInt]]
  )(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope, Seq[LayerTree],
    sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    DitDahA3Formal.safety(parameter):
      val faultBlocks = faultInFlight | (lsuCommitFire & lsuRespFault)
      DitDahA3Formal.assertActive(!faultBlocks | !lsuCanLaunch, "vtop_fault_blocks_lsu_launch")
      DitDahA3Formal.assertActive(!faultBlocks | !permCanLaunch, "vtop_fault_blocks_perm_launch")
      DitDahA3Formal.assertActive(!faultBlocks | !canStreamChain, "vtop_fault_blocks_stream_chain")
      permR2Cnt.foreach { r2 =>
        DitDahA3Formal.assertActive((r2 === 0.U(2)) | !canStreamChain, "vtop_perm_r2_blocks_stream_chain")
      }

    DitDahA3Formal.cover(parameter):
      DitDahA3Formal.coverActive(faultInFlight, "vtop_cover_fault_in_flight")
      DitDahA3Formal.coverActive(lsuCanLaunch, "vtop_cover_lsu_launch")
      DitDahA3Formal.coverActive(canStreamChain, "vtop_cover_stream_chain")

    DitDahA3Formal.liveness(parameter):
      DitDahA3Formal.assertEventually(lsuActive, !lsuActive, "vtop_live_lsu_completes")

  def vectorTopR1DecPop(
    parameter: DitDahA3Parameter,
    canUseR1Req: Referable[Bool],
    decPopQ: Referable[Bool]
  )(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope, Seq[LayerTree],
    sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    DitDahA3Formal.safety(parameter):
      DitDahA3Formal.assertActive(!(canUseR1Req & decPopQ), "vtop_no_r1_req_with_dec_pop")

  def vectorTopPermOlderLsu(
    parameter: DitDahA3Parameter,
    numBusy: Int,
    lsuActive: Referable[Bool],
    permOlderLsuReg: Referable[Bool],
    allWrBeatBusy: Referable[Bits],
    sqPreLsuBusyOut: Referable[Bits]
  )(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope, Seq[LayerTree],
    sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    DitDahA3Formal.safety(parameter):
      DitDahA3Formal.assertActive(
        !(lsuActive & permOlderLsuReg) | ((allWrBeatBusy & ~sqPreLsuBusyOut) === 0.B(numBusy)),
        "vtop_perm_older_lsu_busy_subset"
      )

  def vectorTopStreamPreLsu(
    parameter: DitDahA3Parameter,
    numBusy: Int,
    olderLsuDispIn: Referable[Bool],
    sqPreLsuBusyOut: Referable[Bits],
    sqPreLsuBusy: Referable[Bits]
  )(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope, Seq[LayerTree],
    sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    DitDahA3Formal.safety(parameter):
      DitDahA3Formal.assertActive(
        !olderLsuDispIn | ((sqPreLsuBusyOut & ~sqPreLsuBusy) === 0.B(numBusy)),
        "vtop_pre_lsu_busy_subset"
      )

  def vectorTopAuxArb(
    parameter: DitDahA3Parameter,
    permDirectFire: Referable[Bool],
    auxReqReady: Referable[Bool],
    sbAuxReqValid: Referable[Bool],
    pPop: Option[Referable[Bool]],
    pEffBusy: Option[Referable[Bool]]
  )(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope, Seq[LayerTree],
    sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    DitDahA3Formal.safety(parameter):
      DitDahA3Formal.assertActive(
        !permDirectFire | (auxReqReady & !sbAuxReqValid),
        "vec_perm_direct_ready_respects_vrf_grant"
      )
      pPop.foreach { pop =>
        DitDahA3Formal.assertActive(
          !pop | (auxReqReady & !sbAuxReqValid),
          "vec_perm_red_pop_respects_vrf_grant"
        )
        pEffBusy.foreach { busy =>
          DitDahA3Formal.assertActive(
            !pop | !busy,
            "vec_perm_red_pop_no_eff_busy"
          )
        }
      }

    DitDahA3Formal.cover(parameter):
      DitDahA3Formal.coverActive(permDirectFire, "vec_cover_perm_direct_fire")
      pPop.foreach(pop => DitDahA3Formal.coverActive(pop, "vec_cover_perm_red_pop"))

  def vectorTopStoreSnoop(
    parameter: DitDahA3Parameter,
    sbSnoopHitReqPri: Referable[Bool],
    sbReqInRem: Referable[Bool],
    sbSnoopHitRetryPri: Referable[Bool],
    specRetryInRem: Referable[Bool],
    sbSnoopHitSpec1Pri: Referable[Bool],
    spec1InRem: Referable[Bool]
  )(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope, Seq[LayerTree],
    sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    DitDahA3Formal.safety(parameter):
      DitDahA3Formal.assertActive(
        !(sbSnoopHitReqPri & sbReqInRem) &
          !(sbSnoopHitRetryPri & specRetryInRem) &
          !(sbSnoopHitSpec1Pri & spec1InRem),
        "vec_store_snoop_no_stream_rem"
      )

    DitDahA3Formal.cover(parameter):
      DitDahA3Formal.coverActive(
        sbSnoopHitReqPri | sbSnoopHitRetryPri | sbSnoopHitSpec1Pri,
        "vec_cover_store_snoop_pri"
      )

  def vectorTopFastUnit(
    parameter: DitDahA3Parameter,
    valid: Referable[Bool],
    entry: Referable[VectorDecEntry]
  )(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope, Seq[LayerTree],
    sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    DitDahA3Formal.safety(parameter):
      val nf = entry.disp.instruction.asBits.bits(31, 29).asUInt
      DitDahA3Formal.assertActive(
        !(valid & (entry.isFastUnitLoad | entry.isFastUnitStore)) | ((nf === 0.U(3)) & (entry.lsuNf === 0.U(3))),
        "vtop_fast_unit_requires_nf_zero"
      )

  def vectorTopDecodeLegality(
    parameter: DitDahA3Parameter,
    d1Valid: Referable[Bool],
    idxEmulLt1Ov: Referable[Bool],
    lsuIndexedLegal: Referable[Bool],
    lsuLegal: Referable[Bool],
    vlrOnVill: Referable[Bool],
    vmv1rOnVill: Referable[Bool],
    permLegal: Referable[Bool],
    fpOnReservedFrm: Referable[Bool],
    fpLegal: Referable[Bool]
  )(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope, Seq[LayerTree],
    sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    DitDahA3Formal.safety(parameter):
      DitDahA3Formal.assertActive(
        !idxEmulLt1Ov | !lsuIndexedLegal,
        "vec_idx_overlap_requires_emul_ge1"
      )
      DitDahA3Formal.assertActive(
        !(d1Valid & idxEmulLt1Ov) | !lsuLegal,
        "vec_idx_overlap_lsu_illegal"
      )
      DitDahA3Formal.assertActive(
        !(d1Valid & vlrOnVill) | lsuLegal,
        "vec_vlr_legal_on_vill"
      )
      DitDahA3Formal.assertActive(
        !(d1Valid & vmv1rOnVill) | !permLegal,
        "vec_vmvr_traps_on_vill"
      )
      DitDahA3Formal.assertActive(
        !(d1Valid & fpOnReservedFrm) | !fpLegal,
        "vec_fp_traps_on_reserved_frm"
      )

    DitDahA3Formal.cover(parameter):
      DitDahA3Formal.coverActive(d1Valid & idxEmulLt1Ov & !lsuLegal, "vec_cover_idx_overlap_rejected")
      DitDahA3Formal.coverActive(d1Valid & vlrOnVill & lsuLegal, "vec_cover_vlr_on_vill")
      DitDahA3Formal.coverActive(d1Valid & vmv1rOnVill & !permLegal, "vec_cover_vmvr_traps_on_vill")
      DitDahA3Formal.coverActive(d1Valid & fpOnReservedFrm & !fpLegal, "vec_cover_fp_traps_on_reserved_frm")

  def vectorTopFpExtLegality(
    parameter: DitDahA3Parameter,
    d1Valid: Referable[Bool],
    isBf16Cvt: Referable[Bool],
    isBf16Wma: Referable[Bool],
    sewIs16: Referable[Bool],
    lmulIs8: Referable[Bool],
    fpLegal: Referable[Bool]
  )(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope, Seq[LayerTree],
    sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    DitDahA3Formal.safety(parameter):
      DitDahA3Formal.assertActive(
        !(d1Valid & isBf16Cvt & (!parameter.enableZvfbfmin.B | !sewIs16 | lmulIs8)) | !fpLegal,
        "vec_zvfbfmin_requires_ext_sew16_lmul_lt8"
      )
      DitDahA3Formal.assertActive(
        !(d1Valid & isBf16Wma & (!parameter.enableZvfbfwma.B | !sewIs16 | lmulIs8)) | !fpLegal,
        "vec_zvfbfwma_requires_ext_sew16_lmul_lt8"
      )

    DitDahA3Formal.cover(parameter):
      if parameter.enableZvfbfmin then
        DitDahA3Formal.coverActive(d1Valid & isBf16Cvt & fpLegal, "vec_cover_zvfbfmin_legal")
      if parameter.enableZvfbfwma then
        DitDahA3Formal.coverActive(d1Valid & isBf16Wma & fpLegal, "vec_cover_zvfbfwma_legal")

  def vectorTopDispatchTagAssume(
    parameter: DitDahA3Parameter,
    flush: Referable[Bool],
    dispatchValid: Referable[Bool],
    dispatchReady: Referable[Bool],
    dispatchTag: Referable[UInt],
    commitValid: Referable[Bool],
    commitReady: Referable[Bool]
  )(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope, Seq[LayerTree],
    sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    DitDahA3Formal.assume(parameter):
      val qDepth   = parameter.vectorQueueEntries
      val tagW     = parameter.vectorQueueIdBits
      val cntW     = tagW + 1
      val nextTag  = RegInit(0.U(tagW))
      val inflight = RegInit(0.U(cntW))
      val dispFire = dispatchValid & dispatchReady & !flush
      val commFire = commitValid & commitReady & !flush
      val dispAdd  = dispFire.?(1.U(cntW), 0.U(cntW))
      val commSub  = commFire.?(1.U(cntW), 0.U(cntW))
      DitDahA3Formal.assumeActive(!dispatchValid | (dispatchTag === nextTag), "vtop_assume_dispatch_tag_seq")
      DitDahA3Formal.assumeActive(!dispatchValid | (inflight < qDepth.U(cntW)), "vtop_assume_inflight_bounded")
      when(flush) {
        nextTag  := 0.U(tagW)
        inflight := 0.U(cntW)
      }.otherwise {
        when(dispFire) {
          nextTag := (if qDepth == 1 then 0.U(tagW) else (nextTag + 1.U(tagW)).asBits.bits(tagW - 1, 0).asUInt)
        }
        inflight := ((inflight + dispAdd).asBits.bits(cntW - 1, 0).asUInt - commSub).asBits.bits(cntW - 1, 0).asUInt
      }

  def vectorTopSrcOverlapLegality(
    parameter: DitDahA3Parameter,
    d1Valid: Referable[Bool],
    intWvSrcOvPre: Referable[Bool],
    intMaskV0SrcPre: Referable[Bool],
    intNarDestHiBad: Referable[Bool],
    intMaskV0DestBad: Referable[Bool],
    intWmacHiVdPre: Referable[Bool],
    intWmacLoVdBad: Referable[Bool],
    intLegal: Referable[Bool],
    fpWvSrcOvPre: Referable[Bool],
    fpWredSrcOvPre: Referable[Bool],
    fpMaskV0SrcPre: Referable[Bool],
    fpDestOvBad: Referable[Bool],
    fpWmacHiVdPre: Referable[Bool],
    fpWmacLoVdBad: Referable[Bool],
    fpLegal: Referable[Bool],
    permRg16SrcOvPre: Referable[Bool],
    permCompSrcOvPre: Referable[Bool],
    permWredSrcOvPre: Referable[Bool],
    permMaskV0SrcPre: Referable[Bool],
    permDestOvBad: Referable[Bool],
    permLegal: Referable[Bool],
    lsuIdxMaskV0SrcPre: Referable[Bool],
    lsuIdxMaskV0DestBad: Referable[Bool],
    lsuMaskStoreV0SrcPre: Referable[Bool],
    lsuMaskLoadV0DestBad: Referable[Bool],
    lsuIndexedLegal: Referable[Bool],
    lsuLegal: Referable[Bool]
  )(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope, Seq[LayerTree],
    sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    DitDahA3Formal.safety(parameter):
      DitDahA3Formal.assertActive(!(d1Valid & intWvSrcOvPre) | intLegal, "vec_int_wv_src_overlap_legal")
      DitDahA3Formal.assertActive(!(d1Valid & intMaskV0SrcPre) | intLegal, "vec_int_masked_v0_src_legal")
      DitDahA3Formal.assertActive(!(d1Valid & intNarDestHiBad) | !intLegal, "vec_int_nar_dest_hi_overlap_illegal")
      DitDahA3Formal.assertActive(!(d1Valid & intMaskV0DestBad) | !intLegal, "vec_int_masked_v0_dest_illegal")
      DitDahA3Formal.assertActive(!(d1Valid & intWmacHiVdPre) | intLegal, "vec_int_wmac_hi_vd_overlap_legal")
      DitDahA3Formal.assertActive(!(d1Valid & intWmacLoVdBad) | !intLegal, "vec_int_wmac_lo_vd_overlap_illegal")
      DitDahA3Formal.assertActive(!(d1Valid & fpWvSrcOvPre) | fpLegal, "vec_fp_wv_src_overlap_legal")
      DitDahA3Formal.assertActive(!(d1Valid & fpWredSrcOvPre) | fpLegal, "vec_fp_wred_src_overlap_legal")
      DitDahA3Formal.assertActive(!(d1Valid & fpMaskV0SrcPre) | fpLegal, "vec_fp_masked_v0_src_legal")
      DitDahA3Formal.assertActive(!(d1Valid & fpDestOvBad) | !fpLegal, "vec_fp_dest_overlap_illegal")
      DitDahA3Formal.assertActive(!(d1Valid & fpWmacHiVdPre) | fpLegal, "vec_fp_wmac_hi_vd_overlap_legal")
      DitDahA3Formal.assertActive(!(d1Valid & fpWmacLoVdBad) | !fpLegal, "vec_fp_wmac_lo_vd_overlap_illegal")
      DitDahA3Formal.assertActive(!(d1Valid & permRg16SrcOvPre) | permLegal, "vec_perm_rgatherei16_src_overlap_legal")
      DitDahA3Formal.assertActive(!(d1Valid & permCompSrcOvPre) | permLegal, "vec_perm_compress_src_overlap_legal")
      DitDahA3Formal.assertActive(!(d1Valid & permWredSrcOvPre) | permLegal, "vec_perm_wred_src_overlap_legal")
      DitDahA3Formal.assertActive(!(d1Valid & permMaskV0SrcPre) | permLegal, "vec_perm_masked_v0_src_legal")
      DitDahA3Formal.assertActive(!(d1Valid & permDestOvBad) | !permLegal, "vec_perm_dest_overlap_illegal")
      DitDahA3Formal.assertActive(!(d1Valid & lsuIdxMaskV0SrcPre) | (lsuIndexedLegal & lsuLegal), "vec_lsu_indexed_masked_v0_src_legal")
      DitDahA3Formal.assertActive(!(d1Valid & lsuIdxMaskV0DestBad) | !lsuIndexedLegal, "vec_lsu_masked_v0_dest_illegal")
      DitDahA3Formal.assertActive(!(d1Valid & lsuMaskStoreV0SrcPre) | lsuLegal, "vec_lsu_masked_store_v0_src_legal")
      DitDahA3Formal.assertActive(!(d1Valid & lsuMaskLoadV0DestBad) | !lsuLegal, "vec_lsu_masked_load_v0_dest_illegal")

    DitDahA3Formal.cover(parameter):
      DitDahA3Formal.coverActive(d1Valid & intWvSrcOvPre & intLegal, "vec_cover_int_wv_src_overlap_legal")
      DitDahA3Formal.coverActive(d1Valid & intMaskV0SrcPre & intLegal, "vec_cover_int_masked_v0_src_legal")
      DitDahA3Formal.coverActive(d1Valid & intNarDestHiBad & !intLegal, "vec_cover_int_nar_dest_hi_overlap_illegal")
      DitDahA3Formal.coverActive(d1Valid & intWmacHiVdPre & intLegal, "vec_cover_int_wmac_hi_vd_overlap_legal")
      DitDahA3Formal.coverActive(d1Valid & intWmacLoVdBad & !intLegal, "vec_cover_int_wmac_lo_vd_overlap_illegal")
      DitDahA3Formal.coverActive(d1Valid & fpWvSrcOvPre & fpLegal, "vec_cover_fp_wv_src_overlap_legal")
      DitDahA3Formal.coverActive(d1Valid & fpWredSrcOvPre & fpLegal, "vec_cover_fp_wred_src_overlap_legal")
      DitDahA3Formal.coverActive(d1Valid & fpMaskV0SrcPre & fpLegal, "vec_cover_fp_masked_v0_src_legal")
      DitDahA3Formal.coverActive(d1Valid & fpDestOvBad & !fpLegal, "vec_cover_fp_dest_overlap_illegal")
      DitDahA3Formal.coverActive(d1Valid & fpWmacHiVdPre & fpLegal, "vec_cover_fp_wmac_hi_vd_overlap_legal")
      DitDahA3Formal.coverActive(d1Valid & fpWmacLoVdBad & !fpLegal, "vec_cover_fp_wmac_lo_vd_overlap_illegal")
      DitDahA3Formal.coverActive(d1Valid & permRg16SrcOvPre & permLegal, "vec_cover_perm_rgatherei16_src_overlap_legal")
      DitDahA3Formal.coverActive(d1Valid & permCompSrcOvPre & permLegal, "vec_cover_perm_compress_src_overlap_legal")
      DitDahA3Formal.coverActive(d1Valid & permWredSrcOvPre & permLegal, "vec_cover_perm_wred_src_overlap_legal")
      DitDahA3Formal.coverActive(d1Valid & permMaskV0SrcPre & permLegal, "vec_cover_perm_masked_v0_src_legal")
      DitDahA3Formal.coverActive(d1Valid & permDestOvBad & !permLegal, "vec_cover_perm_dest_overlap_illegal")
      DitDahA3Formal.coverActive(d1Valid & lsuIdxMaskV0SrcPre & lsuIndexedLegal, "vec_cover_lsu_indexed_masked_v0_src_legal")
      DitDahA3Formal.coverActive(d1Valid & lsuIdxMaskV0DestBad & !lsuIndexedLegal, "vec_cover_lsu_masked_v0_dest_illegal")
      DitDahA3Formal.coverActive(d1Valid & lsuMaskStoreV0SrcPre & lsuLegal, "vec_cover_lsu_masked_store_v0_src_legal")
      DitDahA3Formal.coverActive(d1Valid & lsuMaskLoadV0DestBad & !lsuLegal, "vec_cover_lsu_masked_load_v0_dest_illegal")

  def vectorFpTiming(
    parameter: DitDahA3Parameter,
    io: Interface[DitDahA3VectorFpIO]
  )(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope, Seq[LayerTree],
    sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    DitDahA3Formal.safety(parameter):
      val accept = io.req.valid & io.req.ready & !io.flush
      val op = io.req.bits.op
      val sew = io.req.bits.sew
      val wid = io.req.bits.widening
      val sewOk = (sew === 2.U(2)) | (sew === 3.U(2)) | (parameter.enableZvfh.B & (sew === 1.U(2)))
      val isStream = !wid & sewOk &
        ((op <= VectorFpOp.Mul.U(6)) | ((op >= VectorFpOp.Macc.U(6)) & (op <= VectorFpOp.Nmsub.U(6))))
      val isCvt = ((op >= VectorFpOp.CvtXuF.U(6)) & (op <= VectorFpOp.CvtRodFF.U(6))) |
        (parameter.enableZvfbfmin.B & ((op === VectorFpOp.CvtBf16W.U(6)) | (op === VectorFpOp.CvtBf16N.U(6))))
      val isWidenFmaCore = (op <= VectorFpOp.Mul.U(6)) | ((op >= VectorFpOp.Macc.U(6)) & (op <= VectorFpOp.Nmsac.U(6))) |
        (op === VectorFpOp.AddW.U(6)) | (op === VectorFpOp.SubW.U(6))
      val isWidenFma = wid & (
        ((sew === 2.U(2)) & isWidenFmaCore) |
        (parameter.enableZvfh.B & (sew === 1.U(2)) & isWidenFmaCore) |
        (parameter.enableZvfbfwma.B & (sew === 1.U(2)) & (op === VectorFpOp.WmaccBf16.U(6)))
      )
      val isDiv = !wid & sewOk &
        ((op === VectorFpOp.Div.U(6)) | (op === VectorFpOp.RDiv.U(6)) | (op === VectorFpOp.Sqrt.U(6)))
      val isEstOrCmp = !wid & sewOk &
        ((op === VectorFpOp.Rsqrt7.U(6)) | (op === VectorFpOp.Rec7.U(6)) |
          (op === VectorFpOp.Min.U(6)) | (op === VectorFpOp.Max.U(6)) |
          ((op >= VectorFpOp.CmpEq.U(6)) & (op <= VectorFpOp.CmpGe.U(6))))
      val isFastMiscOrMove = !wid & sewOk &
        ((op === VectorFpOp.Sgnj.U(6)) | (op === VectorFpOp.Sgnjn.U(6)) |
          (op === VectorFpOp.Sgnjx.U(6)) | (op === VectorFpOp.Class.U(6)) |
          (op === VectorFpOp.Merge.U(6)) | (op === VectorFpOp.MoveBits.U(6)))
      val legalNonStream = isCvt | isWidenFma | isDiv | isEstOrCmp | isFastMiscOrMove

      // Track non-streaming single-outstanding request for data-independent completion latency.
      val trackActive = RegInit(false.B)
      val trackCnt = RegInit(0.U(6))
      val trackTarget = RegInit(0.U(6))
      val nonStreamTarget = isCvt.?(6.U(6),
        isWidenFma.?(10.U(6),
          isDiv.?((sew === 1.U(2)).?(13.U(6), (sew === 2.U(2)).?(19.U(6), 34.U(6))),
            isEstOrCmp.?(4.U(6), 3.U(6)))))

      val start = accept & !isStream & legalNonStream
      val retire = io.resp.valid & io.resp.ready
      val due = trackActive & !io.flush & (trackCnt === trackTarget)
      DitDahA3Formal.assertActive(!trackActive | !accept | retire, "vfp_nonstream_single_outstanding")
      DitDahA3Formal.assertActive(!due | io.resp.valid, "vfp_nonstream_target_valid")
      val resp = io.resp.bits
      val payload = resp.tag.asBits ## resp.result.asBits ## resp.resultHi.asBits ##
        resp.maskResult.asBits ## resp.byteMask.asBits ## resp.byteMaskHi.asBits ## resp.fflags.asBits
      val stalled = RegInit(false.B)
      val held = Reg(Bits(payload.width))
      stalled := due & io.resp.valid & !io.resp.ready
      when(due & io.resp.valid & !io.resp.ready) { held := payload }
      DitDahA3Formal.assertActive(!stalled | io.flush | (io.resp.valid & (payload === held)), "vfp_nonstream_resp_stable")

      when(io.flush) {
        trackActive := false.B
        trackCnt := 0.U(6)
      }.otherwise {
        when(start & (!trackActive | retire)) {
          trackActive := true.B
          trackCnt := 1.U(6)
          trackTarget := nonStreamTarget
        }.otherwise {
          when(trackActive) {
            when(io.resp.valid) {
              when(io.resp.ready) { trackActive := false.B }
            }.otherwise {
              trackCnt := (trackCnt + 1.U(6)).asBits.bits(5, 0).asUInt
            }
          }
        }
      }
      DitDahA3Formal.assertActive(
        !trackActive | !io.resp.valid | (trackCnt === trackTarget),
        "vfp_zvkt_nonstream_exact_latency"
      )
      DitDahA3Formal.assertActive(
        !trackActive | (trackCnt <= trackTarget),
        "vfp_zvkt_nonstream_no_late_completion"
      )

    DitDahA3Formal.cover(parameter):
      val accept = io.req.valid & io.req.ready & !io.flush
      val op = io.req.bits.op
      if parameter.enableZvfbfmin then
        DitDahA3Formal.coverActive(accept & (op === VectorFpOp.CvtBf16W.U(6)), "vfp_cover_bf16_widen_cvt")
        DitDahA3Formal.coverActive(accept & (op === VectorFpOp.CvtBf16N.U(6)), "vfp_cover_bf16_narrow_cvt")
      if parameter.enableZvfbfwma then
        DitDahA3Formal.coverActive(accept & (op === VectorFpOp.WmaccBf16.U(6)), "vfp_cover_bf16_wmacc")
      DitDahA3Formal.coverActive(accept & (io.req.bits.sew === 1.U(2)), "vfp_cover_fp16_req")

  def vectorLsu(
    parameter: DitDahA3Parameter,
    io: Interface[DitDahA3VectorLsuIO],
    fast512Burst: Boolean,
    fastRespBypass: Referable[Bool],
    vrfDrainCnt: Referable[UInt],
    inWideVrfWr: Referable[Bool],
    inResp: Referable[Bool],
    inWideMemResp: Referable[Bool],
    inGatherIdxRd: Referable[Bool],
    wStreamLastFire: Referable[Bool],
    reqIsStore: Referable[Bool],
    respSetVsDirty: Referable[Bool],
    groupReadActive: Referable[Bool],
    anyFastTlbValid: Referable[Bool],
    splitDraining: Referable[Bool],
    vtlbFlush: Referable[Bool],
    anyVtlbValid: Referable[Bool],
    vtlbPageHit: Referable[Bool],
    vtlbRoStoreHit: Referable[Bool],
    vtlbCrossPrivHit: Referable[Bool],
    vtlbRefillOk: Referable[Bool],
    fastLaunchGo: Referable[Bool],
    anyFastSplitValid: Referable[Bool]
  )(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope, Seq[LayerTree],
    sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    DitDahA3Formal.safety(parameter):
      if fast512Burst then
        DitDahA3Formal.assertActive(
          !fastRespBypass | (io.wideMem.response.valid & io.wideMem.response.ready),
          "vlsu_fast_bypass_requires_wide_resp_fire"
        )
        val prevFlushWStreamLast = RegInit(false.B)
        prevFlushWStreamLast := io.flush & wStreamLastFire
        DitDahA3Formal.assertActive(
          !prevFlushWStreamLast | inWideMemResp,
          "vlsu_flush_wstream_last_advances_resp"
        )
        DitDahA3Formal.assertActive(
          !(inGatherIdxRd & groupReadActive),
          "vlsu_no_stale_group_read_in_gather"
        )
        val prevFlush = RegInit(false.B)
        prevFlush := io.flush
        DitDahA3Formal.assertActive(
          !prevFlush | (!anyFastTlbValid & !splitDraining),
          "vlsu_flush_clears_fast_tlb_and_split"
        )
      DitDahA3Formal.assertActive(
        !io.req.ready | (vrfDrainCnt === 0.U(2)),
        "vlsu_req_ready_requires_vrf_drained"
      )
      DitDahA3Formal.assertActive(
        !(io.slowMem.request.valid & io.req.ready),
        "vlsu_no_slow_mem_while_idle_ready"
      )
      val prevWideVrfWr = RegInit(false.B)
      prevWideVrfWr := inWideVrfWr & !io.flush
      DitDahA3Formal.assertActive(
        !(prevWideVrfWr & !reqIsStore & inResp) | respSetVsDirty,
        "vec_gather_last_beat_sets_vs_dirty"
      )
      if parameter.enableTranslation then
        val prevVtlbFlush = RegInit(false.B)
        prevVtlbFlush := vtlbFlush
        DitDahA3Formal.assertActive(
          !prevVtlbFlush | (!anyVtlbValid & !anyFastTlbValid & !vtlbRefillOk & !anyFastSplitValid),
          "vlsu_vtlb_flush_clears_all"
        )
        if fast512Burst then
          DitDahA3Formal.assertActive(
            !(vtlbFlush & fastLaunchGo),
            "vlsu_vtlb_flush_suppresses_fast_launch"
          )
        DitDahA3Formal.assertActive(!vtlbRoStoreHit, "vlsu_vtlb_no_ro_store_hit")
        DitDahA3Formal.assertActive(!vtlbCrossPrivHit, "vlsu_vtlb_no_cross_priv_hit")

    DitDahA3Formal.cover(parameter):
      if fast512Burst then
        DitDahA3Formal.coverActive(fastRespBypass, "vlsu_cover_fast_resp_bypass")
      if VectorParam.hasNativeVectorMemory(parameter) then
        val prevWideVrfWrCov = RegInit(false.B)
        prevWideVrfWrCov := inWideVrfWr & !io.flush
        DitDahA3Formal.coverActive(
          prevWideVrfWrCov & !reqIsStore & inResp & respSetVsDirty,
          "vec_cover_wide_wr_to_resp_dirty"
        )
      if parameter.enableTranslation then
        val prevVtlbFlushCov = RegInit(false.B)
        prevVtlbFlushCov := vtlbFlush
        DitDahA3Formal.coverActive(vtlbPageHit, "vlsu_cover_vtlb_hit")
        DitDahA3Formal.coverActive(prevVtlbFlushCov & !anyVtlbValid, "vlsu_cover_vtlb_flush_clear")

    DitDahA3Formal.liveness(parameter):
      DitDahA3Formal.assertEventually(!io.req.ready, io.req.ready, "vlsu_live_returns_idle")
