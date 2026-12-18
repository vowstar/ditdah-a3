// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

class FpRenameDispIn(archBits: Int) extends Bundle:
  val valid     = Aligned(Bool())
  val frs1      = Aligned(UInt(archBits))
  val frs2      = Aligned(UInt(archBits))
  val frs3      = Aligned(UInt(archBits))
  val frd       = Aligned(UInt(archBits))
  val writesFrd = Aligned(Bool())
  val isBranch  = Aligned(Bool())

class FpRenameDispOut(physBits: Int) extends Bundle:
  val prs1    = Aligned(UInt(physBits))
  val prs2    = Aligned(UInt(physBits))
  val prs3    = Aligned(UInt(physBits))
  val pdst    = Aligned(UInt(physBits))
  val oldPdst = Aligned(UInt(physBits))

class FpRenameRetireIn(archBits: Int, physBits: Int) extends Bundle:
  val valid     = Aligned(Bool())
  val frd       = Aligned(UInt(archBits))
  val writesFrd = Aligned(Bool())
  val pdst      = Aligned(UInt(physBits))
  val oldPdst   = Aligned(UInt(physBits))

class DitDahA3FpRenameIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock = Flipped(Clock())
  val reset = Flipped(Reset())

  val disp             = Flipped(Vec(4, new FpRenameDispIn(parameter.archRegBits)))
  val dispFire         = Flipped(Bool())
  val dispBranchRobPtr = Flipped(UInt(parameter.robPtrBits))
  val dispOut          = Aligned(Vec(4, new FpRenameDispOut(parameter.fpPhysRegBits)))

  val canAlloc     = Aligned(Bool())
  val ckptCanAlloc = Aligned(Bool())
  val allocCkptId  = Aligned(UInt(parameter.ckptIdxBits))

  val retire = Flipped(Vec(4, new FpRenameRetireIn(parameter.archRegBits, parameter.fpPhysRegBits)))

  val robHead       = Flipped(UInt(parameter.robPtrBits))
  val branchResolve = Flipped(Bool())
  val resolveCkptId = Flipped(UInt(parameter.ckptIdxBits))
  val branchRestore = Flipped(Bool())
  val restoreCkptId = Flipped(UInt(parameter.ckptIdxBits))
  val squashRobPtr  = Flipped(UInt(parameter.robPtrBits))
  val trapFlush     = Flipped(Bool())

  val restoredFreeMask = Aligned(Vec(parameter.fpPrfEntries, Bool()))
  val debugArchReg     = Option.when(parameter.enableDebug)(Flipped(UInt(parameter.archRegBits)))
  val debugPhysReg     = Option.when(parameter.enableDebug)(Aligned(UInt(parameter.fpPhysRegBits)))

@generator
object DitDahA3FpRename extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3FpRenameIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3FpRename"

  private def firstFree(mask: Seq[Referable[Bool]], bits: Int)(using
    Arena, Context, Block, InstanceContext
  ): (Referable[Bool], Referable[UInt]) =
    val idx = Wire(UInt(bits))
    idx := 0.U(bits)
    for p <- mask.indices.reverse do
      when(mask(p)) { idx := p.U(bits) }
    (mask.reduce(_ | _), idx)

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3FpRenameIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val archN = parameter.archRegs
    val physN = parameter.fpPrfEntries
    val ckptN = parameter.branchCheckpoints
    val ab    = parameter.archRegBits
    val pb    = parameter.fpPhysRegBits
    val cb    = parameter.ckptIdxBits
    val rpb   = parameter.robPtrBits
    val lanes = 0 until 4

    val sRat     = Seq.tabulate(archN)(a => RegInit(a.U(pb)))
    val aRat     = Seq.tabulate(archN)(a => RegInit(a.U(pb)))
    val freeMask = Seq.tabulate(physN)(p => RegInit((p >= archN).B))

    val ckptValid  = Seq.fill(ckptN)(RegInit(false.B))
    val ckptRobPtr = Seq.fill(ckptN)(RegInit(0.U(rpb)))
    val ckptRat    = Seq.fill(ckptN)(Seq.tabulate(archN)(a => RegInit(a.U(pb))))
    val ckptFree   = Seq.fill(ckptN)(Seq.tabulate(physN)(p => RegInit((p >= archN).B)))

    def readTable(table: Seq[Referable[UInt]], addr: Referable[UInt])(using Block): Referable[UInt] =
      val value = Wire(UInt(pb))
      value := table.head
      for a <- 1 until archN do
        when(addr === a.U(ab)) { value := table(a) }
      value

    for (dArch, dPhys) <- io.debugArchReg.zip(io.debugPhysReg) do
      dPhys := readTable(aRat, dArch)

    // Both rename units choose the lowest slot that was free before this cycle.
    val (ckptFound, ckptSlot) = firstFree(ckptValid.map(c => !c), cb)
    io.ckptCanAlloc := ckptFound
    io.allocCkptId  := ckptSlot

    // Each writing lane consumes one physical register, including writes to f0.
    val needAlloc = lanes.map(i => io.disp(i).valid & io.disp(i).writesFrd)
    var remaining: Seq[Referable[Bool]] = freeMask
    val candidates = lanes.map { i =>
      val (found, idx) = firstFree(remaining, pb)
      remaining = remaining.indices.map(p => remaining(p) & !(needAlloc(i) & (idx === p.U(pb))))
      (!needAlloc(i) | found, needAlloc(i).?(idx, 0.U(pb)))
    }
    val allocPdst = candidates.map(_._2)
    io.canAlloc := candidates.map[Referable[Bool]](_._1).reduce(_ & _)

    // The youngest older writer supplies all three sources and the displaced mapping.
    def forwarded(lane: Int, addr: Referable[UInt])(using Block): Referable[UInt] =
      val value = Wire(UInt(pb))
      value := readTable(sRat, addr)
      for j <- 0 until lane do
        when(needAlloc(j) & (io.disp(j).frd === addr)) { value := allocPdst(j) }
      value

    for i <- lanes do
      io.dispOut(i).prs1    := forwarded(i, io.disp(i).frs1)
      io.dispOut(i).prs2    := forwarded(i, io.disp(i).frs2)
      io.dispOut(i).prs3    := forwarded(i, io.disp(i).frs3)
      io.dispOut(i).pdst    := allocPdst(i)
      io.dispOut(i).oldPdst := needAlloc(i).?(forwarded(i, io.disp(i).frd), 0.U(pb))

    val retWrites = lanes.map(i => io.retire(i).valid & io.retire(i).writesFrd)
    val nextARat = Seq.tabulate(archN) { a =>
      val value = Wire(UInt(pb))
      value := aRat(a)
      for i <- lanes do
        when(retWrites(i) & (io.retire(i).frd === a.U(ab))) { value := io.retire(i).pdst }
      value
    }
    for a <- 0 until archN do aRat(a) := nextARat(a)

    val retireFreedMask = Seq.tabulate(physN) { p =>
      lanes.map[Referable[Bool]](i => retWrites(i) & (io.retire(i).oldPdst === p.U(pb))).reduce(_ | _)
    }
    val trapFreeMask = Seq.tabulate(physN) { p =>
      !nextARat.map[Referable[Bool]](v => v === p.U(pb)).reduce(_ | _)
    }

    // The checkpoint includes the branch and excludes all younger lanes.
    val branches = lanes.map[Referable[Bool]](i => io.disp(i).valid & io.disp(i).isBranch)
    val dispHasBranch = branches.reduce(_ | _)
    val throughBranch = lanes.map(i => branches.drop(i).reduce(_ | _))
    val snapWrites = lanes.map(i => needAlloc(i) & throughBranch(i))
    val snapAllocMask = Seq.tabulate(physN) { p =>
      lanes.map[Referable[Bool]](i => snapWrites(i) & (allocPdst(i) === p.U(pb))).reduce(_ | _)
    }
    def dispatchTable(writes: Seq[Referable[Bool]])(using Block): Seq[Referable[UInt]] =
      Seq.tabulate(archN) { a =>
        val value = Wire(UInt(pb))
        value := sRat(a)
        for i <- lanes do
          when(writes(i) & (io.disp(i).frd === a.U(ab))) { value := allocPdst(i) }
        value
      }
    val postDispSRat = dispatchTable(needAlloc)
    val snapSRat = dispatchTable(snapWrites)

    val restoreSlot = Seq.tabulate(ckptN)(c => io.restoreCkptId === c.U(cb))
    val resolveSlot = Seq.tabulate(ckptN)(c => io.resolveCkptId === c.U(cb))
    val restoredRat = Seq.tabulate(archN) { a =>
      val value = Wire(UInt(pb))
      value := ckptRat.head(a)
      for c <- 1 until ckptN do
        when(restoreSlot(c)) { value := ckptRat(c)(a) }
      value
    }
    val restoredFree = Seq.tabulate(physN) { p =>
      val value = Wire(Bool())
      value := ckptFree.head(p)
      for c <- 1 until ckptN do
        when(restoreSlot(c)) { value := ckptFree(c)(p) }
      value | retireFreedMask(p)
    }
    for p <- 0 until physN do io.restoredFreeMask(p) := restoredFree(p)

    // Compare ages modulo the full ROB pointer width, including the wrap bit.
    val squashAge = (io.squashRobPtr - io.robHead).asBits.bits(rpb - 1, 0).asUInt
    val ckptKillOnRestore = Seq.tabulate(ckptN) { c =>
      val age = (ckptRobPtr(c) - io.robHead).asBits.bits(rpb - 1, 0).asUInt
      restoreSlot(c) | (age > squashAge)
    }

    when(io.trapFlush) {
      for a <- 0 until archN do sRat(a) := nextARat(a)
      for p <- 0 until physN do freeMask(p) := trapFreeMask(p)
    }.otherwise {
      when(io.branchRestore) {
        for a <- 0 until archN do sRat(a) := restoredRat(a)
        for p <- 0 until physN do freeMask(p) := restoredFree(p)
      }.otherwise {
        when(io.dispFire) {
          for a <- 0 until archN do sRat(a) := postDispSRat(a)
        }
        for p <- 0 until physN do
          freeMask(p) := io.dispFire.?(remaining(p), freeMask(p)) | retireFreedMask(p)
      }
    }

    // Retirement also releases old mappings in every surviving or new checkpoint.
    for c <- 0 until ckptN do
      val kill = io.trapFlush | io.branchRestore.?(ckptKillOnRestore(c), io.branchResolve & resolveSlot(c))
      val save = !io.trapFlush & !io.branchRestore & io.dispFire & dispHasBranch & (ckptSlot === c.U(cb))
      when(kill) { ckptValid(c) := false.B }
      when(save) {
        ckptValid(c) := true.B
        ckptRobPtr(c) := io.dispBranchRobPtr
        for a <- 0 until archN do ckptRat(c)(a) := snapSRat(a)
      }
      for p <- 0 until physN do
        val snapshot = freeMask(p) & !snapAllocMask(p)
        ckptFree(c)(p) := save.?(snapshot, ckptFree(c)(p)) | retireFreedMask(p)

    def isFree(mask: Seq[Referable[Bool]], addr: Referable[UInt])(using Block): Referable[Bool] =
      mask.indices.map[Referable[Bool]](p => mask(p) & (addr === p.U(pb))).reduce(_ | _)

    DitDahA3Formal.assume(parameter) {
      val restoreValid = ckptValid.indices.map[Referable[Bool]](c => restoreSlot(c) & ckptValid(c)).reduce(_ | _)
      val resolveValid = ckptValid.indices.map[Referable[Bool]](c => resolveSlot(c) & ckptValid(c)).reduce(_ | _)
      DitDahA3Formal.assumeActive(!io.dispFire | (io.canAlloc & !io.trapFlush & !io.branchRestore), "assume_disp_legal")
      for i <- lanes; j <- i + 1 until 4 do
        DitDahA3Formal.assumeActive(!(branches(i) & branches(j)), s"assume_one_branch_${i}_$j")
      DitDahA3Formal.assumeActive(!(io.dispFire & dispHasBranch) | io.ckptCanAlloc, "assume_ckpt_space")
      DitDahA3Formal.assumeActive(!io.branchRestore | restoreValid, "assume_restore_valid")
      DitDahA3Formal.assumeActive(!io.branchResolve | resolveValid, "assume_resolve_valid")
      DitDahA3Formal.assumeActive(!(io.branchResolve & io.branchRestore), "assume_resolve_restore_mutex")
      DitDahA3Formal.assumeActive(!(io.trapFlush & (io.branchResolve | io.branchRestore)), "assume_flush_branch_mutex")

      // The ROB commits distinct live destinations in order, ahead of all unresolved branches.
      var committed: Seq[Referable[UInt]] = aRat
      for i <- lanes do
        val rw = retWrites(i)
        val dst = io.retire(i).pdst
        val old = io.retire(i).oldPdst
        val expected = readTable(committed, io.retire(i).frd)
        DitDahA3Formal.assumeActive(!rw | (old === expected), s"assume_ret_old_$i")
        DitDahA3Formal.assumeActive(!rw | !isFree(freeMask, dst), s"assume_ret_allocated_$i")
        if physN < (1 << pb) then
          DitDahA3Formal.assumeActive(!rw | (dst < physN.U(pb)), s"assume_ret_range_$i")
        for j <- 0 until i do
          DitDahA3Formal.assumeActive(!(rw & retWrites(j)) | (dst =/= io.retire(j).pdst), s"assume_ret_unique_${i}_$j")
        val wasCommitted = aRat.map[Referable[Bool]](v => v === dst).reduce(_ | _)
        val stillMapped = sRat.map[Referable[Bool]](v => v === old).reduce(_ | _)
        DitDahA3Formal.assumeActive(!rw | (!wasCommitted & !stillMapped), s"assume_ret_live_$i")
        for c <- ckptValid.indices do
          val saved = ckptRat(c).map[Referable[Bool]](v => v === old).reduce(_ | _)
          val free = isFree(ckptFree(c), dst)
          DitDahA3Formal.assumeActive(!(rw & ckptValid(c)) | (!saved & !free), s"assume_ret_older_${i}_$c")
        committed = Seq.tabulate(archN) { a =>
          (rw & (io.retire(i).frd === a.U(ab))).?(dst, committed(a))
        }
    }

    DitDahA3Formal.safety(parameter) {
      // Old destinations of unretired instructions can occupy the remaining slots.
      val countBits = pb + 1
      val freeCount = freeMask.map(m => (0.B(pb) ## m.asBits).asUInt)
        .reduce((x, y) => (x + y).asBits.bits(countBits - 1, 0).asUInt)
      DitDahA3Formal.assertActive(freeCount <= (physN - archN).U(countBits), "fp_free_conservation")

      def checkTable(table: Seq[Referable[UInt]], mask: Seq[Referable[Bool]], valid: Referable[Bool],
                     label: String)(using Block): Unit =
        for a <- table.indices do
          if physN < (1 << pb) then
            DitDahA3Formal.assertActive(!valid | (table(a) < physN.U(pb)), s"${label}_range_$a")
          DitDahA3Formal.assertActive(!valid | !isFree(mask, table(a)), s"${label}_not_free_$a")
          for b <- a + 1 until archN do
            DitDahA3Formal.assertActive(!valid | (table(a) =/= table(b)), s"${label}_distinct_${a}_$b")

      checkTable(sRat, freeMask, true.B, "fp_srat")
      checkTable(aRat, freeMask, true.B, "fp_arat")
      for c <- ckptValid.indices do
        checkTable(ckptRat(c), ckptFree(c), ckptValid(c), s"fp_ckpt_$c")
        for a <- aRat.indices do
          val free = isFree(ckptFree(c), aRat(a))
          DitDahA3Formal.assertActive(!ckptValid(c) | !free, s"fp_ckpt_arat_not_free_${c}_$a")

      // Check bypass outputs against the mapping at each lane boundary.
      var before: Seq[Referable[UInt]] = sRat
      for i <- lanes do
        val active = io.dispFire & io.disp(i).valid
        val take = io.dispFire & needAlloc(i)
        val out = io.dispOut(i)
        DitDahA3Formal.assertActive(!take | isFree(freeMask, out.pdst), s"fp_alloc_free_$i")
        for j <- 0 until i do
          val distinct = out.pdst =/= io.dispOut(j).pdst
          DitDahA3Formal.assertActive(!(take & needAlloc(j)) | distinct, s"fp_alloc_distinct_${i}_$j")
        DitDahA3Formal.assertActive(!active | (out.prs1 === readTable(before, io.disp(i).frs1)), s"fp_prs1_$i")
        DitDahA3Formal.assertActive(!active | (out.prs2 === readTable(before, io.disp(i).frs2)), s"fp_prs2_$i")
        DitDahA3Formal.assertActive(!active | (out.prs3 === readTable(before, io.disp(i).frs3)), s"fp_prs3_$i")
        DitDahA3Formal.assertActive(!take | (out.oldPdst === readTable(before, io.disp(i).frd)), s"fp_old_pdst_$i")
        before = Seq.tabulate(archN) { a =>
          (needAlloc(i) & (io.disp(i).frd === a.U(ab))).?(out.pdst, before(a))
        }
    }

    DitDahA3Formal.cover(parameter) {
      val writesF0 = io.dispFire & needAlloc(0) & (io.disp(0).frd === 0.U(ab))
      val reuseP0 = io.dispFire & needAlloc(0) & freeMask(0) & (io.dispOut(0).pdst === 0.U(pb))
      DitDahA3Formal.coverActive(writesF0, "cover_fp_write_f0")
      DitDahA3Formal.coverActive(retireFreedMask(0), "cover_fp_retire_p0")
      DitDahA3Formal.coverActive(reuseP0, "cover_fp_reuse_p0")
      DitDahA3Formal.coverActive(writesF0 & io.disp(1).valid & (io.disp(1).frs3 === 0.U(ab)), "cover_fp_raw_frs3")
      DitDahA3Formal.coverActive(writesF0 & needAlloc(1) & (io.disp(1).frd === 0.U(ab)), "cover_fp_waw_f0")
      DitDahA3Formal.coverActive(io.dispFire & needAlloc.reduce(_ & _), "cover_fp_4wide_alloc")
      DitDahA3Formal.coverActive(retWrites.reduce(_ & _), "cover_fp_4wide_retire")
      DitDahA3Formal.coverActive(io.branchRestore, "cover_fp_restore")
      if ckptN > 1 then
        val restoreYounger = io.branchRestore & ckptValid(0) & restoreSlot(1) & !ckptKillOnRestore(0)
        DitDahA3Formal.coverActive(restoreYounger, "cover_fp_restore_younger")
      DitDahA3Formal.coverActive(io.trapFlush, "cover_fp_trap_flush")
    }
