// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

class RenameDispIn(archBits: Int) extends Bundle:
  val valid    = Aligned(Bool())
  val rs1      = Aligned(UInt(archBits))
  val rs2      = Aligned(UInt(archBits))
  val rd       = Aligned(UInt(archBits))
  val writesRd = Aligned(Bool())
  val isBranch = Aligned(Bool())

class RenameDispOut(physBits: Int) extends Bundle:
  val prs1    = Aligned(UInt(physBits))
  val prs2    = Aligned(UInt(physBits))
  val pdst    = Aligned(UInt(physBits))
  val oldPdst = Aligned(UInt(physBits))

class RenameRetireIn(archBits: Int, physBits: Int) extends Bundle:
  val valid    = Aligned(Bool())
  val rd       = Aligned(UInt(archBits))
  val writesRd = Aligned(Bool())
  val pdst     = Aligned(UInt(physBits))
  val oldPdst  = Aligned(UInt(physBits))

class DitDahA3RenameIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock = Flipped(Clock())
  val reset = Flipped(Reset())

  val disp     = Flipped(Vec(4, new RenameDispIn(parameter.archRegBits)))
  val dispFire = Flipped(Bool())
  val dispOut  = Aligned(Vec(4, new RenameDispOut(parameter.physRegBits)))

  val canAlloc     = Aligned(Bool())
  val ckptCanAlloc = Aligned(Bool())
  val allocCkptId  = Aligned(UInt(parameter.ckptIdxBits))

  val retire = Flipped(Vec(4, new RenameRetireIn(parameter.archRegBits, parameter.physRegBits)))

  val branchResolve = Flipped(Bool())
  val branchRestore = Flipped(Bool())
  val trapFlush     = Flipped(Bool())

  // Next-cycle freed physical registers (used by PRF to clear stale busy bits on branch squash).
  val restoredFreeMask = Aligned(Vec(parameter.intPrfEntries, Bool()))

@generator
object DitDahA3Rename extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3RenameIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3Rename"

  private def firstFree(mask: Seq[Referable[Bool]], pb: Int)(using
    Arena, Context, Block, InstanceContext
  ): (Referable[Bool], Referable[UInt]) =
    val found = Wire(Bool())
    val idx   = Wire(UInt(pb))
    found := false.B
    idx   := 0.U(pb)
    for p <- (mask.size - 1) to 1 by -1 do
      when(mask(p)) {
        found := true.B
        idx   := p.U(pb)
      }
    (found, idx)

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3RenameIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val archN = parameter.archRegs
    val physN = parameter.intPrfEntries
    val ckptN = parameter.branchCheckpoints
    val ab    = parameter.archRegBits
    val pb    = parameter.physRegBits
    val cb    = parameter.ckptIdxBits
    val cntB  = 32 - Integer.numberOfLeadingZeros(ckptN)

    val sRat     = Seq.tabulate(archN)(a => RegInit(a.U(pb)))
    val aRat     = Seq.tabulate(archN)(a => RegInit(a.U(pb)))
    val freeMask = Seq.tabulate(physN)(p => RegInit((p >= archN).B))

    val ckptRat  = Seq.tabulate(ckptN)(_ => Seq.tabulate(archN)(a => RegInit(a.U(pb))))
    val ckptFree = Seq.tabulate(ckptN)(_ => Seq.tabulate(physN)(p => RegInit((p >= archN).B)))
    val ckptHead  = RegInit(0.U(cb))
    val ckptTail  = RegInit(0.U(cb))
    val ckptCount = RegInit(0.U(cntB))

    def readTable(tbl: Seq[Referable[UInt]], idx: Referable[UInt])(using Block): Referable[UInt] =
      val out = Wire(UInt(pb))
      out := 0.U(pb)
      for a <- 1 until archN do
        when(idx === a.U(ab)) { out := tbl(a) }
      out

    // Cascaded 4-wide free register allocation (p0 never allocated).
    val needAlloc = Seq.tabulate(4)(i => io.disp(i).valid & io.disp(i).writesRd & (io.disp(i).rd =/= 0.U(ab)))
    val candOk    = new Array[Referable[Bool]](4)
    val allocPdst = new Array[Referable[UInt]](4)
    var curMask: Seq[Referable[Bool]] = freeMask
    for i <- 0 until 4 do
      val (ok, idx) = firstFree(curMask, pb)
      candOk(i)    = ok
      allocPdst(i) = needAlloc(i).?(idx, 0.U(pb))
      val takenIdx = idx
      val take     = needAlloc(i)
      curMask = (0 until physN).map { p =>
        if p == 0 then false.B
        else curMask(p) & !(take & (takenIdx === p.U(pb)))
      }

    io.canAlloc := (0 until 4).map(i => !needAlloc(i) | candOk(i)).reduce(_ & _)
    io.ckptCanAlloc := ckptCount < ckptN.U(cntB)
    io.allocCkptId  := ckptTail

    // Intra-group RAW and WAW 6-pair bypass.
    val baseRs1 = Seq.tabulate(4)(i => readTable(sRat, io.disp(i).rs1))
    val baseRs2 = Seq.tabulate(4)(i => readTable(sRat, io.disp(i).rs2))
    val baseOld = Seq.tabulate(4)(i => readTable(sRat, io.disp(i).rd))

    for i <- 0 until 4 do
      val prs1 = Wire(UInt(pb))
      val prs2 = Wire(UInt(pb))
      val oldP = Wire(UInt(pb))
      prs1 := baseRs1(i)
      prs2 := baseRs2(i)
      oldP := baseOld(i)
      for j <- 0 until i do
        when(needAlloc(j) & (io.disp(j).rd === io.disp(i).rs1)) { prs1 := allocPdst(j) }
        when(needAlloc(j) & (io.disp(j).rd === io.disp(i).rs2)) { prs2 := allocPdst(j) }
        when(needAlloc(j) & (io.disp(j).rd === io.disp(i).rd))  { oldP := allocPdst(j) }
      io.dispOut(i).prs1    := (io.disp(i).rs1 === 0.U(ab)).?(0.U(pb), prs1)
      io.dispOut(i).prs2    := (io.disp(i).rs2 === 0.U(ab)).?(0.U(pb), prs2)
      io.dispOut(i).pdst    := allocPdst(i)
      io.dispOut(i).oldPdst := needAlloc(i).?(oldP, 0.U(pb))

    // Retire updates to aRAT and freed physical register mask.
    val retWrites = Seq.tabulate(4)(i => io.retire(i).valid & io.retire(i).writesRd & (io.retire(i).rd =/= 0.U(ab)))
    val nextARat  = Seq.tabulate(archN) { a =>
      val v = Wire(UInt(pb))
      v := (if a == 0 then 0.U(pb) else aRat(a))
      if a != 0 then
        for i <- 0 until 4 do
          when(retWrites(i) & (io.retire(i).rd === a.U(ab))) { v := io.retire(i).pdst }
      v
    }
    for a <- 0 until archN do aRat(a) := nextARat(a)

    val retireFreedMask = Seq.tabulate(physN) { p =>
      if p == 0 then false.B
      else (0 until 4).map(i => retWrites(i) & (io.retire(i).oldPdst === p.U(pb))).reduce(_ | _)
    }

    // Speculative sRAT after full dispatch group.
    val postDispSRat = Seq.tabulate(archN) { a =>
      val v = Wire(UInt(pb))
      v := (if a == 0 then 0.U(pb) else sRat(a))
      if a != 0 then
        for i <- 0 until 4 do
          when(io.dispFire & needAlloc(i) & (io.disp(i).rd === a.U(ab))) { v := allocPdst(i) }
      v
    }

    // Branch checkpoint snapshot (includes lanes 0..branchLane inclusive, excludes younger lanes).
    val dispBranchMask = Seq.tabulate(4)(i => io.disp(i).valid & io.disp(i).isBranch)
    val dispHasBranch  = dispBranchMask.reduce(_ | _)
    val branchLane = Wire(UInt(2))
    branchLane := 0.U(2)
    for i <- 0 until 4 do
      when(dispBranchMask(i)) { branchLane := i.U(2) }

    val snapSRat = Seq.tabulate(archN) { a =>
      val v = Wire(UInt(pb))
      v := (if a == 0 then 0.U(pb) else sRat(a))
      if a != 0 then
        for i <- 0 until 4 do
          when(needAlloc(i) & (i.U(2) <= branchLane) & (io.disp(i).rd === a.U(ab))) { v := allocPdst(i) }
      v
    }
    val snapAllocMask = Seq.tabulate(physN) { p =>
      if p == 0 then false.B
      else (0 until 4).map(i => needAlloc(i) & (i.U(2) <= branchLane) & (allocPdst(i) === p.U(pb))).reduce(_ | _)
    }
    val fullAllocMask = Seq.tabulate(physN) { p =>
      if p == 0 then false.B
      else (0 until 4).map(i => io.dispFire & needAlloc(i) & (allocPdst(i) === p.U(pb))).reduce(_ | _)
    }

    // Read active checkpoint at ckptHead for branchRestore.
    val headCkptRat = Seq.tabulate(archN) { a =>
      val v = Wire(UInt(pb))
      v := (if a == 0 then 0.U(pb) else ckptRat(0)(a))
      if a != 0 then
        for c <- 0 until ckptN do
          when(ckptHead === c.U(cb)) { v := ckptRat(c)(a) }
      v
    }
    val headCkptFree = Seq.tabulate(physN) { p =>
      val v = Wire(Bool())
      v := (if p == 0 then false.B else ckptFree(0)(p))
      if p != 0 then
        for c <- 0 until ckptN do
          when(ckptHead === c.U(cb)) { v := ckptFree(c)(p) }
      v
    }
    for p <- 0 until physN do
      io.restoredFreeMask(p) := (if p == 0 then false.B else headCkptFree(p) | retireFreedMask(p))

    // Exact inverse of nextARat for trap flush.
    val trapFreeMask = Seq.tabulate(physN) { p =>
      if p == 0 then false.B
      else !(1 until archN).map(a => nextARat(a) === p.U(pb)).reduce(_ | _)
    }

    // State transitions.
    val allocBranch = io.dispFire & dispHasBranch & !io.trapFlush & !io.branchRestore
    val nextHead    = if ckptN == 1 then 0.U(cb) else (ckptHead + 1.U(cb)).asBits.bits(cb - 1, 0).asUInt
    val nextTail    = if ckptN == 1 then 0.U(cb) else (ckptTail + 1.U(cb)).asBits.bits(cb - 1, 0).asUInt

    when(io.trapFlush) {
      for a <- 0 until archN do sRat(a) := nextARat(a)
      for p <- 0 until physN do freeMask(p) := trapFreeMask(p)
      ckptHead  := 0.U(cb)
      ckptTail  := 0.U(cb)
      ckptCount := 0.U(cntB)
    }.otherwise {
      when(io.branchRestore) {
        for a <- 0 until archN do sRat(a) := headCkptRat(a)
        for p <- 0 until physN do freeMask(p) := (if p == 0 then false.B else headCkptFree(p) | retireFreedMask(p))
        ckptHead  := 0.U(cb)
        ckptTail  := 0.U(cb)
        ckptCount := 0.U(cntB)
      }.otherwise {
        for a <- 0 until archN do sRat(a) := postDispSRat(a)
        for p <- 0 until physN do
          freeMask(p) := (if p == 0 then false.B else (freeMask(p) & !fullAllocMask(p)) | retireFreedMask(p))
        for c <- 0 until ckptN do
          for p <- 0 until physN do
            ckptFree(c)(p) := (if p == 0 then false.B else ckptFree(c)(p) | retireFreedMask(p))
          when(allocBranch & (ckptTail === c.U(cb))) {
            for a <- 0 until archN do ckptRat(c)(a) := snapSRat(a)
            for p <- 0 until physN do
              ckptFree(c)(p) := (if p == 0 then false.B else (freeMask(p) & !snapAllocMask(p)) | retireFreedMask(p))
          }
        when(io.branchResolve) { ckptHead := nextHead }
        when(allocBranch) { ckptTail := nextTail }
        when(allocBranch & !io.branchResolve) {
          ckptCount := (ckptCount + 1.U(cntB)).asBits.bits(cntB - 1, 0).asUInt
        }.otherwise {
          when(!allocBranch & io.branchResolve) {
            ckptCount := (ckptCount - 1.U(cntB)).asBits.bits(cntB - 1, 0).asUInt
          }
        }
      }
    }

    // Embedded Formal SVA Layers (Assume / Safety / Cover).
    DitDahA3Formal.assume(parameter) {
      DitDahA3Formal.assumeActive(!io.dispFire | (io.canAlloc & !io.trapFlush & !io.branchRestore), "assume_disp_legal")
      val brCnt = (0 until 4).map(i => (0.B(2) ## dispBranchMask(i).asBits).asUInt).reduce((a, b) => (a + b).asBits.bits(2, 0).asUInt)
      DitDahA3Formal.assumeActive(brCnt <= 1.U(3), "assume_at_most_one_branch")
      DitDahA3Formal.assumeActive(!(io.dispFire & dispHasBranch) | io.ckptCanAlloc, "assume_ckpt_space")
      DitDahA3Formal.assumeActive(!(io.branchResolve | io.branchRestore) | (ckptCount > 0.U(cntB)), "assume_ckpt_nonempty")
      DitDahA3Formal.assumeActive(!(io.branchResolve & io.branchRestore), "assume_resolve_restore_mutex")
      DitDahA3Formal.assumeActive(!(io.trapFlush & (io.branchResolve | io.branchRestore)), "assume_flush_branch_mutex")

      // ROB retirement contract: retiring entries come strictly from live committed mappings.
      val ckptActive = Seq.tabulate(ckptN) { c =>
        val off = if ckptN == 1 then 0.U(cb) else (c.U(cb) - ckptHead).asBits.bits(cb - 1, 0).asUInt
        val offExt = if cntB > cb then (0.B(cntB - cb) ## off.asBits).asUInt else off
        offExt < ckptCount
      }
      var curARat: Seq[Referable[UInt]] = aRat
      for i <- 0 until 4 do
        val rw = retWrites(i)
        val expectedOld = readTable(curARat, io.retire(i).rd)
        val pdstFree = (0 until physN).map(p => (io.retire(i).pdst === p.U(pb)) & freeMask(p)).reduce(_ | _)
        val oldFree  = (0 until physN).map(p => (io.retire(i).oldPdst === p.U(pb)) & freeMask(p)).reduce(_ | _)
        val oldInSRat = (1 until archN).map(a => sRat(a) === io.retire(i).oldPdst).reduce(_ | _)
        val oldInCkpt = (0 until ckptN).map { c =>
          ckptActive(c) & (1 until archN).map(a => ckptRat(c)(a) === io.retire(i).oldPdst).reduce(_ | _)
        }.reduce(_ | _)
        val pdstFreeInCkpt = (0 until ckptN).map { c =>
          ckptActive(c) & (0 until physN).map(p => (io.retire(i).pdst === p.U(pb)) & ckptFree(c)(p)).reduce(_ | _)
        }.reduce(_ | _)
        val pdstReclaimedSameCycle =
          if i == 0 then false.B
          else (0 until i).map(j => retWrites(j) & (io.retire(j).oldPdst === io.retire(i).pdst)).reduce(_ | _)
        val pdstInOtherARat = (1 until archN).map { a =>
          (io.retire(i).rd =/= a.U(ab)) & (curARat(a) === io.retire(i).pdst)
        }.reduce(_ | _)
        DitDahA3Formal.assumeActive(!rw | (io.retire(i).oldPdst === expectedOld), s"assume_ret_old_matches_arat_$i")
        DitDahA3Formal.assumeActive(!rw | ((io.retire(i).pdst =/= 0.U(pb)) & (io.retire(i).pdst =/= io.retire(i).oldPdst)), s"assume_ret_pdst_valid_$i")
        DitDahA3Formal.assumeActive(!rw | (!pdstFree & !oldFree & !oldInSRat & !oldInCkpt & !pdstFreeInCkpt & !pdstReclaimedSameCycle & !pdstInOtherARat), s"assume_ret_live_$i")
        curARat = Seq.tabulate(archN) { a =>
          if a == 0 then 0.U(pb)
          else (rw & (io.retire(i).rd === a.U(ab))).?(io.retire(i).pdst, curARat(a))
        }
    }

    DitDahA3Formal.safety(parameter) {
      DitDahA3Formal.assertActive(!freeMask(0), "p0_never_free")
      DitDahA3Formal.assertActive(sRat(0) === 0.U(pb), "x0_srat_zero")
      DitDahA3Formal.assertActive(aRat(0) === 0.U(pb), "x0_arat_zero")
      DitDahA3Formal.assertActive(ckptCount <= ckptN.U(cntB), "ckpt_count_bounded")
      if ckptN > 1 then
        val ptrDiff = (ckptTail - ckptHead).asBits.bits(cb - 1, 0).asUInt
        DitDahA3Formal.assertActive(ptrDiff === ckptCount.asBits.bits(cb - 1, 0).asUInt, "ckpt_ptrs_match_count")

      for a <- 1 until archN do
        DitDahA3Formal.assertActive(sRat(a) =/= 0.U(pb), s"srat_nonzero_$a")
        DitDahA3Formal.assertActive(aRat(a) =/= 0.U(pb), s"arat_nonzero_$a")
        val sFree = (0 until physN).map(p => (sRat(a) === p.U(pb)) & freeMask(p)).reduce(_ | _)
        val aFree = (0 until physN).map(p => (aRat(a) === p.U(pb)) & freeMask(p)).reduce(_ | _)
        DitDahA3Formal.assertActive(!sFree, s"srat_not_free_$a")
        DitDahA3Formal.assertActive(!aFree, s"arat_not_free_$a")
        for b <- (a + 1) until archN do
          DitDahA3Formal.assertActive(sRat(a) =/= sRat(b), s"srat_distinct_${a}_${b}")
          DitDahA3Formal.assertActive(aRat(a) =/= aRat(b), s"arat_distinct_${a}_${b}")

      for i <- 0 until 4 do
        val pFree = (0 until physN).map(p => (allocPdst(i) === p.U(pb)) & freeMask(p)).reduce(_ | _)
        DitDahA3Formal.assertActive(!(io.dispFire & needAlloc(i)) | ((allocPdst(i) =/= 0.U(pb)) & pFree), s"alloc_nonzero_free_$i")
        for j <- (i + 1) until 4 do
          DitDahA3Formal.assertActive(!(io.dispFire & needAlloc(i) & needAlloc(j)) | (allocPdst(i) =/= allocPdst(j)), s"alloc_distinct_${i}_${j}")

      // Active checkpoint invariants ensure restored states preserve bijection and non-free mappings.
      val ckptActive = Seq.tabulate(ckptN) { c =>
        val off = if ckptN == 1 then 0.U(cb) else (c.U(cb) - ckptHead).asBits.bits(cb - 1, 0).asUInt
        val offExt = if cntB > cb then (0.B(cntB - cb) ## off.asBits).asUInt else off
        offExt < ckptCount
      }
      for c <- 0 until ckptN do
        DitDahA3Formal.assertActive(!ckptActive(c) | !ckptFree(c)(0), s"ckpt_p0_never_free_$c")
        DitDahA3Formal.assertActive(!ckptActive(c) | (ckptRat(c)(0) === 0.U(pb)), s"ckpt_x0_zero_$c")
        for a <- 1 until archN do
          val cFree = (0 until physN).map(p => (ckptRat(c)(a) === p.U(pb)) & ckptFree(c)(p)).reduce(_ | _)
          val aFreeInCkpt = (0 until physN).map(p => (aRat(a) === p.U(pb)) & ckptFree(c)(p)).reduce(_ | _)
          DitDahA3Formal.assertActive(!ckptActive(c) | ((ckptRat(c)(a) =/= 0.U(pb)) & !cFree), s"ckpt_srat_not_free_${c}_${a}")
          DitDahA3Formal.assertActive(!ckptActive(c) | !aFreeInCkpt, s"ckpt_arat_not_free_${c}_${a}")
          for b <- (a + 1) until archN do
            DitDahA3Formal.assertActive(!ckptActive(c) | (ckptRat(c)(a) =/= ckptRat(c)(b)), s"ckpt_srat_distinct_${c}_${a}_${b}")
    }

    DitDahA3Formal.cover(parameter) {
      val all4Alloc = io.dispFire & needAlloc.reduce(_ & _)
      val rawBypass = io.dispFire & needAlloc(0) & io.disp(1).valid & (io.disp(1).rs1 === io.disp(0).rd)
      val wawBypass = io.dispFire & needAlloc(0) & needAlloc(1) & (io.disp(1).rd === io.disp(0).rd)
      val ret4      = retWrites.reduce(_ & _)
      DitDahA3Formal.coverActive(all4Alloc, "cover_4wide_alloc")
      DitDahA3Formal.coverActive(rawBypass, "cover_raw_bypass")
      DitDahA3Formal.coverActive(wawBypass, "cover_waw_bypass")
      DitDahA3Formal.coverActive(ret4, "cover_4wide_retire")
      DitDahA3Formal.coverActive(io.branchRestore, "cover_branch_restore")
      DitDahA3Formal.coverActive(io.trapFlush, "cover_trap_flush")
    }
