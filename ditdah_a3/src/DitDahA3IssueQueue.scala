// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*

class IqEntryPayload(
  physBits: Int,
  robPtrBits: Int,
  ckptIdxBits: Int,
  ftqPtrBits: Int,
  lsuIdxBits: Int = 4,
  fpPhysBits: Int = 6
) extends Bundle:
  private val src2Bits = math.max(physBits, fpPhysBits)
  val robPtr       = Aligned(UInt(robPtrBits))
  val pc           = Aligned(UInt(64))
  val insn         = Aligned(UInt(32))
  val insnLen2     = Aligned(Bool())
  val aluOp        = Aligned(UInt(4))
  val isBitManip   = Aligned(Bool())
  val isWord       = Aligned(Bool())
  val useImm       = Aligned(Bool())
  val brOp         = Aligned(UInt(3))
  val isCondBranch = Aligned(Bool())
  val isCall       = Aligned(Bool())
  val isRet        = Aligned(Bool())
  val predTaken    = Aligned(Bool())
  val predTarget   = Aligned(UInt(64))
  val ckptId       = Aligned(UInt(ckptIdxBits))
  val ftqPtr       = Aligned(UInt(ftqPtrBits))
  val isStore      = Aligned(Bool())
  val isFpSrc2     = Aligned(Bool())
  val memSize      = Aligned(UInt(2))
  val memUnsigned  = Aligned(Bool())
  val lsuIdx       = Aligned(UInt(lsuIdxBits))
  val prs1         = Aligned(UInt(physBits))
  val prs2         = Aligned(UInt(src2Bits))
  val rdy1         = Aligned(Bool())
  val rdy2         = Aligned(Bool())
  val pdst         = Aligned(UInt(physBits))
  val writesRd     = Aligned(Bool())
  val imm          = Aligned(UInt(64))

class CdbWakeupPort(physBits: Int) extends Bundle:
  val valid = Aligned(Bool())
  val pdst  = Aligned(UInt(physBits))

class DitDahA3IssueQueueIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock = Flipped(Clock())
  val reset = Flipped(Reset())

  val inOrderOnly = Flipped(Bool())

  private val lsuIdxB = math.max(parameter.lqIdxBits, parameter.sqIdxBits)

  val enqValid = Flipped(Vec(2, Bool()))
  val enqBits  = Flipped(Vec(2, new IqEntryPayload(parameter.physRegBits, parameter.robPtrBits, parameter.ckptIdxBits, parameter.ftqPtrBits, lsuIdxB, parameter.fpPhysRegBits)))
  val enqFire  = Flipped(Bool())
  val canEnq   = Aligned(Bool())

  val cdb   = Flipped(Vec(5, new CdbWakeupPort(parameter.physRegBits)))
  val fpCdb = Flipped(Vec(3, new CdbWakeupPort(parameter.fpPhysRegBits)))

  val flush        = Flipped(Bool())
  val branchSquash = Flipped(Bool())
  val robHead      = Flipped(UInt(parameter.robPtrBits))
  val squashRobPtr = Flipped(UInt(parameter.robPtrBits))

  val issue = Aligned(new Decoupled(new IqEntryPayload(parameter.physRegBits, parameter.robPtrBits, parameter.ckptIdxBits, parameter.ftqPtrBits, lsuIdxB, parameter.fpPhysRegBits)))

@generator
object DitDahA3IssueQueue
    extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3IssueQueueIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3IssueQueue"

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3IssueQueueIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val depth = parameter.intIqEntries
    val pb    = parameter.physRegBits
    val fpb   = parameter.fpPhysRegBits
    val rpb   = parameter.robPtrBits
    val cb    = parameter.ckptIdxBits
    val fb    = parameter.ftqPtrBits
    val lb    = math.max(parameter.lqIdxBits, parameter.sqIdxBits)
    val cntB  = 32 - Integer.numberOfLeadingZeros(depth)
    val idxB  = math.max(1, 32 - Integer.numberOfLeadingZeros(depth - 1))

    val validArr = Seq.fill(depth)(RegInit(false.B))
    val payload  = Seq.fill(depth)(Reg(new IqEntryPayload(pb, rpb, cb, fb, lb, fpb)))
    val count    = RegInit(0.U(cntB))

    def cdbHit(preg: Referable[UInt])(using org.llvm.mlir.scalalib.capi.ir.Block): Referable[Bool] =
      val pInt = preg.asBits.bits(pb - 1, 0).asUInt
      (pInt =/= 0.U(pb)) &
        (0 until 5).map[Referable[Bool]](k => io.cdb(k).valid & (io.cdb(k).pdst === pInt)).reduce(_ | _)

    def fpCdbHit(preg: Referable[UInt])(using org.llvm.mlir.scalalib.capi.ir.Block): Referable[Bool] =
      val pFp = preg.asBits.bits(fpb - 1, 0).asUInt
      (0 until 3).map[Referable[Bool]](k => io.fpCdb(k).valid & (io.fpCdb(k).pdst === pFp)).reduce(_ | _)

    // Enqueue count and capacity check (registered count avoids issue->dispatch comb loop).
    val enqCount = Wire(UInt(2))
    enqCount := 0.U(2)
    when(io.enqValid(0) | io.enqValid(1)) { enqCount := 1.U(2) }
    when(io.enqValid(0) & io.enqValid(1)) { enqCount := 2.U(2) }

    val enqCntExt = (0.B(cntB - 2) ## enqCount.asBits).asUInt
    val freeSlots = (depth.U(cntB) - count).asBits.bits(cntB - 1, 0).asUInt
    io.canEnq := freeSlots >= enqCntExt

    // Oldest-first ready select (or strictly slot 0 when inOrderOnly is asserted).
    val entryReady = Seq.tabulate(depth)(i => validArr(i) & payload(i).rdy1 & payload(i).rdy2)
    val selValid   = Wire(Bool())
    val selIdx     = Wire(UInt(idxB))
    selValid := false.B
    selIdx   := 0.U(idxB)
    for i <- (depth - 1) to 0 by -1 do
      val eligible = entryReady(i) & (!io.inOrderOnly | (i == 0).B)
      when(eligible) {
        selValid := true.B
        selIdx   := i.U(idxB)
      }

    io.issue.valid := selValid & !io.flush & !io.branchSquash
    val selBits = Wire(new IqEntryPayload(pb, rpb, cb, fb, lb, fpb))
    selBits :<= payload(0)
    for i <- 0 until depth do
      when(selIdx === i.U(idxB)) { selBits :<= payload(i) }
    io.issue.bits :<= selBits

    val doIssue = io.issue.valid & io.issue.ready
    val doEnq   = io.enqFire & !io.flush & !io.branchSquash

    // Compact up to 2 incoming enqueues with same-cycle CDB wakeup snooping.
    def snoopEntry(in: Referable[IqEntryPayload]): Referable[IqEntryPayload] =
      val out = Wire(new IqEntryPayload(pb, rpb, cb, fb, lb, fpb))
      out :<= in
      val s2Wake = in.isFpSrc2.?(fpCdbHit(in.prs2), (in.prs2.asBits.bits(pb - 1, 0).asUInt === 0.U(pb)) | cdbHit(in.prs2))
      out.rdy1 := in.rdy1 | (in.prs1 === 0.U(pb)) | cdbHit(in.prs1)
      out.rdy2 := in.rdy2 | s2Wake
      out

    val enq0Snooped = snoopEntry(io.enqBits(0))
    val enq1Snooped = snoopEntry(io.enqBits(1))
    val pack0 = Wire(new IqEntryPayload(pb, rpb, cb, fb, lb, fpb))
    pack0 :<= io.enqValid(0).?(enq0Snooped, enq1Snooped)
    val pack1 = enq1Snooped

    // Selective ROB-age squash mask (entries are strictly age-ordered; squashed entries form a tail suffix).
    val squashAge = (io.squashRobPtr - io.robHead).asBits.bits(rpb - 1, 0).asUInt
    val squashed  = Seq.tabulate(depth) { i =>
      val entryAge = (payload(i).robPtr - io.robHead).asBits.bits(rpb - 1, 0).asUInt
      validArr(i) & (entryAge > squashAge)
    }
    val survCount = Wire(UInt(cntB))
    survCount := 0.U(cntB)
    for i <- 0 until depth do
      when(validArr(i) & !squashed(i)) { survCount := (i + 1).U(cntB) }

    val baseCount = doIssue.?((count - 1.U(cntB)).asBits.bits(cntB - 1, 0).asUInt, count)
    val nextCount = doEnq.?((baseCount + enqCntExt).asBits.bits(cntB - 1, 0).asUInt, baseCount)
    val slotWake1 = Seq.tabulate(depth)(i => cdbHit(payload(i).prs1))
    val slotWake2 = Seq.tabulate(depth)(i => payload(i).isFpSrc2.?(fpCdbHit(payload(i).prs2), cdbHit(payload(i).prs2)))

    when(io.flush) {
      count := 0.U(cntB)
      for i <- 0 until depth do validArr(i) := false.B
    }.otherwise {
      when(io.branchSquash) {
        count := survCount
        for i <- 0 until depth do
          val keep = i.U(cntB) < survCount
          validArr(i) := keep
          when(keep) {
            payload(i).rdy1 := payload(i).rdy1 | slotWake1(i)
            payload(i).rdy2 := payload(i).rdy2 | slotWake2(i)
          }
      }.otherwise {
        count := nextCount
        for i <- 0 until depth do
          val iExt = i.U(cntB)
          val isApp0 = doEnq & (enqCount >= 1.U(2)) & (iExt === baseCount)
          val isApp1 = doEnq & (enqCount === 2.U(2)) & (iExt === (baseCount + 1.U(cntB)).asBits.bits(cntB - 1, 0).asUInt)
          val shiftFromNext = doIssue & (i.U(idxB) >= selIdx)

          when(isApp0) {
            validArr(i) := true.B
            payload(i) :<= pack0
          }.otherwise {
            when(isApp1) {
              validArr(i) := true.B
              payload(i) :<= pack1
            }.otherwise {
              when(shiftFromNext) {
                if i + 1 < depth then
                  validArr(i) := validArr(i + 1)
                  payload(i) :<= payload(i + 1)
                  payload(i).rdy1 := payload(i + 1).rdy1 | slotWake1(i + 1)
                  payload(i).rdy2 := payload(i + 1).rdy2 | slotWake2(i + 1)
                else
                  validArr(i) := false.B
              }.otherwise {
                validArr(i) := iExt < baseCount
                when(validArr(i)) {
                  payload(i).rdy1 := payload(i).rdy1 | slotWake1(i)
                  payload(i).rdy2 := payload(i).rdy2 | slotWake2(i)
                }
              }
            }
          }
      }
    }

    // Embedded Formal SVA Layers (Assume / Safety / Cover).
    val prevFlush = RegInit(false.B)
    prevFlush := io.flush

    DitDahA3Formal.assume(parameter) {
      DitDahA3Formal.assumeActive(!io.enqFire | io.canEnq, "assume_iq_enq_space")
      // Monotonic ROB-age order across enqueues and existing entries (guaranteed by in-order dispatch).
      for i <- 0 until depth do
        val eAge = (payload(i).robPtr - io.robHead).asBits.bits(rpb - 1, 0).asUInt
        if i + 1 < depth then
          val nAge = (payload(i + 1).robPtr - io.robHead).asBits.bits(rpb - 1, 0).asUInt
          DitDahA3Formal.assumeActive(!(validArr(i) & validArr(i + 1)) | (eAge < nAge), s"assume_iq_age_mono_$i")
    }

    DitDahA3Formal.safety(parameter) {
      DitDahA3Formal.assertActive(count <= depth.U(cntB), "iq_count_bounded")
      DitDahA3Formal.assertActive(!prevFlush | (count === 0.U(cntB)), "iq_flush_empties")
      for i <- 0 until depth do
        DitDahA3Formal.assertActive(validArr(i) === (i.U(cntB) < count), s"iq_dense_prefix_$i")
      val selRdy = (0 until depth).map(i => (selIdx === i.U(idxB)) & entryReady(i)).reduce(_ | _)
      DitDahA3Formal.assertActive(!io.issue.valid | selRdy, "iq_issue_only_ready")
      for i <- 0 until depth do
        DitDahA3Formal.assertActive(
          !(io.issue.valid & (i.U(idxB) < selIdx)) | !entryReady(i),
          s"iq_oldest_first_$i"
        )
      DitDahA3Formal.assertActive(!(io.issue.valid & io.inOrderOnly) | (selIdx === 0.U(idxB)), "iq_inorder_slot0")
      for i <- 0 until depth do
        DitDahA3Formal.assertActive(!(io.branchSquash & (i.U(cntB) < survCount)) | !squashed(i), s"iq_squash_keeps_older_$i")
        DitDahA3Formal.assertActive(!(io.branchSquash & validArr(i) & (i.U(cntB) >= survCount)) | squashed(i), s"iq_squash_drops_younger_$i")
    }

    val coverSnoopHit = doEnq & io.enqValid(0) & !io.enqBits(0).rdy1 & cdbHit(io.enqBits(0).prs1)
    DitDahA3Formal.cover(parameter) {
      DitDahA3Formal.coverActive(count === depth.U(cntB), "cover_iq_full")
      DitDahA3Formal.coverActive(io.issue.valid & (selIdx > 0.U(idxB)), "cover_iq_ooo_issue")
      DitDahA3Formal.coverActive(coverSnoopHit, "cover_iq_dispatch_cdb_snoop")
      DitDahA3Formal.coverActive(io.branchSquash & (survCount < count), "cover_iq_branch_squash")
      DitDahA3Formal.coverActive(io.flush & (count > 0.U(cntB)), "cover_iq_flush")
    }
