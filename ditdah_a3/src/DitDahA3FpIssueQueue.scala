// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*

class FpIqEntryPayload(
  intPhysBits: Int,
  fpPhysBits: Int,
  robPtrBits: Int
) extends Bundle:
  private val pdstB = math.max(intPhysBits, fpPhysBits)
  val robPtr     = Aligned(UInt(robPtrBits))
  val insn       = Aligned(UInt(32))
  val rm         = Aligned(UInt(3))
  val usesIntRs1 = Aligned(Bool())
  val prs1       = Aligned(UInt(pdstB))
  val prs2       = Aligned(UInt(fpPhysBits))
  val prs3       = Aligned(UInt(fpPhysBits))
  val rdy1       = Aligned(Bool())
  val rdy2       = Aligned(Bool())
  val rdy3       = Aligned(Bool())
  val pdst       = Aligned(UInt(pdstB))
  val writesRd   = Aligned(Bool())
  val writesFrd  = Aligned(Bool())

class DitDahA3FpIssueQueueIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock = Flipped(Clock())
  val reset = Flipped(Reset())

  val enqValid = Flipped(Vec(2, Bool()))
  val enqBits  = Flipped(Vec(2, new FpIqEntryPayload(parameter.physRegBits, parameter.fpPhysRegBits, parameter.robPtrBits)))
  val enqFire  = Flipped(Bool())
  val canEnq   = Aligned(Bool())

  val intCdb = Flipped(Vec(7, new CdbWakeupPort(parameter.physRegBits)))
  val fpCdb  = Flipped(Vec(4, new CdbWakeupPort(parameter.fpPhysRegBits)))

  val flush        = Flipped(Bool())
  val branchSquash = Flipped(Bool())
  val robHead      = Flipped(UInt(parameter.robPtrBits))
  val squashRobPtr = Flipped(UInt(parameter.robPtrBits))

  val issue = Aligned(new Decoupled(new FpIqEntryPayload(parameter.physRegBits, parameter.fpPhysRegBits, parameter.robPtrBits)))

@generator
object DitDahA3FpIssueQueue
    extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3FpIssueQueueIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3FpIssueQueue"

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3FpIssueQueueIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val depth = parameter.fpIqEntries
    val ipb   = parameter.physRegBits
    val fpb   = parameter.fpPhysRegBits
    val rpb   = parameter.robPtrBits
    val cntB  = 32 - Integer.numberOfLeadingZeros(depth)
    val idxB  = math.max(1, 32 - Integer.numberOfLeadingZeros(depth - 1))

    val validArr = Seq.fill(depth)(RegInit(false.B))
    val payload  = Seq.fill(depth)(Reg(new FpIqEntryPayload(ipb, fpb, rpb)))
    val count    = RegInit(0.U(cntB))

    def intCdbHit(preg: Referable[UInt])(using org.llvm.mlir.scalalib.capi.ir.Block): Referable[Bool] =
      val pInt = preg.asBits.bits(ipb - 1, 0).asUInt
      (pInt =/= 0.U(ipb)) &
        DitDahA3Rename.balancedOr((0 until 7).map(k => io.intCdb(k).valid & (io.intCdb(k).pdst === pInt)))

    // Note: FP physical register 0 is a real mutable register (f0 is not hardwired zero).
    def fpCdbHit(preg: Referable[UInt])(using org.llvm.mlir.scalalib.capi.ir.Block): Referable[Bool] =
      val pFp = preg.asBits.bits(fpb - 1, 0).asUInt
      DitDahA3Rename.balancedOr((0 until 4).map(k => io.fpCdb(k).valid & (io.fpCdb(k).pdst === pFp)))

    val enqCount = Wire(UInt(2))
    enqCount := 0.U(2)
    when(io.enqValid(0) | io.enqValid(1)) { enqCount := 1.U(2) }
    when(io.enqValid(0) & io.enqValid(1)) { enqCount := 2.U(2) }

    val enqCntExt = (0.B(cntB - 2) ## enqCount.asBits).asUInt
    val freeSlots = (depth.U(cntB) - count).asBits.bits(cntB - 1, 0).asUInt
    io.canEnq := freeSlots >= enqCntExt

    // Oldest-first ready select and payload mux via O(log N) balanced binary tree.
    def pickFirst[T](items: Seq[(Referable[Bool], T)])(mux: (Referable[Bool], T, T) => T): (Referable[Bool], T) =
      if items.size == 1 then items.head
      else
        val mid = items.size / 2
        val (lv, ld) = pickFirst(items.take(mid))(mux)
        val (rv, rd) = pickFirst(items.drop(mid))(mux)
        (lv | rv, mux(lv, ld, rd))

    val entryReady = Seq.tabulate(depth)(i => validArr(i) & payload(i).rdy1 & payload(i).rdy2 & payload(i).rdy3)
    val (selValid, selPair) = pickFirst(
      (0 until depth).map(i => (entryReady(i), (i.U(idxB): Referable[UInt], payload(i): Referable[FpIqEntryPayload])))
    ) { (s, a, b) =>
      val mp = Wire(new FpIqEntryPayload(ipb, fpb, rpb))
      mp :<= s.?(a._2, b._2)
      (s.?(a._1, b._1), mp)
    }
    val selIdx  = selValid.?(selPair._1, 0.U(idxB))
    val selBits = selPair._2

    io.issue.valid := selValid & !io.flush & !io.branchSquash
    io.issue.bits  :<= selBits

    val doIssue = io.issue.valid & io.issue.ready
    val doEnq   = io.enqFire & !io.flush & !io.branchSquash

    def snoopEntry(in: Referable[FpIqEntryPayload]): Referable[FpIqEntryPayload] =
      val out = Wire(new FpIqEntryPayload(ipb, fpb, rpb))
      out :<= in
      val s1Wake = in.usesIntRs1.?((in.prs1.asBits.bits(ipb - 1, 0).asUInt === 0.U(ipb)) | intCdbHit(in.prs1), fpCdbHit(in.prs1))
      out.rdy1 := in.rdy1 | s1Wake
      out.rdy2 := in.rdy2 | fpCdbHit(in.prs2)
      out.rdy3 := in.rdy3 | fpCdbHit(in.prs3)
      out

    val enq0Snooped = snoopEntry(io.enqBits(0))
    val enq1Snooped = snoopEntry(io.enqBits(1))
    val pack0 = Wire(new FpIqEntryPayload(ipb, fpb, rpb))
    pack0 :<= io.enqValid(0).?(enq0Snooped, enq1Snooped)
    val pack1 = enq1Snooped

    val squashAge = (io.squashRobPtr - io.robHead).asBits.bits(rpb - 1, 0).asUInt
    val squashed  = Seq.tabulate(depth) { i =>
      val entryAge = (payload(i).robPtr - io.robHead).asBits.bits(rpb - 1, 0).asUInt
      validArr(i) & (entryAge > squashAge)
    }
    val (firstSquashFound, firstSquashIdx) = pickFirst(
      (0 until depth).map(i => (squashed(i), i.U(cntB): Referable[UInt]))
    )((s, a, b) => s.?(a, b))
    val survCount = firstSquashFound.?(firstSquashIdx, count)

    val baseCount = doIssue.?((count - 1.U(cntB)).asBits.bits(cntB - 1, 0).asUInt, count)
    val nextCount = doEnq.?((baseCount + enqCntExt).asBits.bits(cntB - 1, 0).asUInt, baseCount)
    val slotWake1 = Seq.tabulate(depth)(i => payload(i).usesIntRs1.?(intCdbHit(payload(i).prs1), fpCdbHit(payload(i).prs1)))
    val slotWake2 = Seq.tabulate(depth)(i => fpCdbHit(payload(i).prs2))
    val slotWake3 = Seq.tabulate(depth)(i => fpCdbHit(payload(i).prs3))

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
            payload(i).rdy3 := payload(i).rdy3 | slotWake3(i)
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
                  payload(i).rdy3 := payload(i + 1).rdy3 | slotWake3(i + 1)
                else
                  validArr(i) := false.B
              }.otherwise {
                validArr(i) := iExt < baseCount
                when(validArr(i)) {
                  payload(i).rdy1 := payload(i).rdy1 | slotWake1(i)
                  payload(i).rdy2 := payload(i).rdy2 | slotWake2(i)
                  payload(i).rdy3 := payload(i).rdy3 | slotWake3(i)
                }
              }
            }
          }
      }
    }

    val prevFlush = RegInit(false.B)
    prevFlush := io.flush

    DitDahA3Formal.assume(parameter) {
      DitDahA3Formal.assumeActive(!io.enqFire | io.canEnq, "assume_fpiq_enq_space")
      for i <- 0 until depth do
        val eAge = (payload(i).robPtr - io.robHead).asBits.bits(rpb - 1, 0).asUInt
        if i + 1 < depth then
          val nAge = (payload(i + 1).robPtr - io.robHead).asBits.bits(rpb - 1, 0).asUInt
          DitDahA3Formal.assumeActive(!(validArr(i) & validArr(i + 1)) | (eAge < nAge), s"assume_fpiq_age_mono_$i")
    }

    DitDahA3Formal.safety(parameter) {
      DitDahA3Formal.assertActive(count <= depth.U(cntB), "fpiq_count_bounded")
      DitDahA3Formal.assertActive(!prevFlush | (count === 0.U(cntB)), "fpiq_flush_empties")
      for i <- 0 until depth do
        DitDahA3Formal.assertActive(validArr(i) === (i.U(cntB) < count), s"fpiq_dense_prefix_$i")
      val selRdy = (0 until depth).map(i => (selIdx === i.U(idxB)) & entryReady(i)).reduce(_ | _)
      DitDahA3Formal.assertActive(!io.issue.valid | selRdy, "fpiq_issue_only_ready")
      for i <- 0 until depth do
        DitDahA3Formal.assertActive(
          !(io.issue.valid & (i.U(idxB) < selIdx)) | !entryReady(i),
          s"fpiq_oldest_first_$i"
        )
        DitDahA3Formal.assertActive(!(io.branchSquash & (i.U(cntB) < survCount)) | !squashed(i), s"fpiq_squash_keeps_older_$i")
        DitDahA3Formal.assertActive(!(io.branchSquash & validArr(i) & (i.U(cntB) >= survCount)) | squashed(i), s"fpiq_squash_drops_younger_$i")
    }

    val coverFpP0Wake = doEnq & io.enqValid(0) & !io.enqBits(0).usesIntRs1 & !io.enqBits(0).rdy1 &
      (io.enqBits(0).prs1.asBits.bits(fpb - 1, 0).asUInt === 0.U(fpb)) & fpCdbHit(io.enqBits(0).prs1)
    DitDahA3Formal.cover(parameter) {
      val wokeIntHead = RegInit(false.B)
      wokeIntHead := !io.flush & !io.branchSquash & validArr(0) & payload(0).usesIntRs1 &
        !payload(0).rdy1 & slotWake1(0) & payload(0).rdy2 & payload(0).rdy3
      DitDahA3Formal.coverActive(wokeIntHead & io.issue.valid & (selIdx === 0.U(idxB)), "cover_fpiq_int_registered_wakeup")
      DitDahA3Formal.coverActive(count === depth.U(cntB), "cover_fpiq_full")
      DitDahA3Formal.coverActive(io.issue.valid & (selIdx > 0.U(idxB)), "cover_fpiq_ooo_issue")
      DitDahA3Formal.coverActive(coverFpP0Wake, "cover_fpiq_p0_wakeup")
      DitDahA3Formal.coverActive(io.branchSquash & (survCount < count), "cover_fpiq_branch_squash")
      DitDahA3Formal.coverActive(io.flush & (count > 0.U(cntB)), "cover_fpiq_flush")
    }
