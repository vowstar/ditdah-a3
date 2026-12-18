// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

class VectorRenameDispIn(archBits: Int) extends Bundle:
  val valid    = Aligned(Bool())
  val vs1      = Aligned(UInt(archBits))
  val vs2      = Aligned(UInt(archBits))
  val vd       = Aligned(UInt(archBits))
  val writesVd = Aligned(Bool())
  val isBranch = Aligned(Bool())

class VectorRenameDispOut(physBits: Int) extends Bundle:
  val physVs1   = Aligned(UInt(physBits))
  val physVs2   = Aligned(UInt(physBits))
  val physVd    = Aligned(UInt(physBits))
  val oldPhysVd = Aligned(UInt(physBits))

class VectorRenameRetireIn(archBits: Int, physBits: Int) extends Bundle:
  val valid     = Aligned(Bool())
  val vd        = Aligned(UInt(archBits))
  val writesVd  = Aligned(Bool())
  val physVd    = Aligned(UInt(physBits))
  val oldPhysVd = Aligned(UInt(physBits))

class DitDahA3VectorRenameIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock = Flipped(Clock())
  val reset = Flipped(Reset())

  val disp             = Flipped(Vec(4, new VectorRenameDispIn(parameter.archRegBits)))
  val dispFire         = Flipped(Bool())
  val dispBranchRobPtr = Flipped(UInt(parameter.robPtrBits))
  val dispOut          = Aligned(Vec(4, new VectorRenameDispOut(parameter.vectorPhysRegBits)))

  val canAlloc     = Aligned(Bool())
  val ckptCanAlloc = Aligned(Bool())
  val allocCkptId  = Aligned(UInt(parameter.ckptIdxBits))

  val retire = Flipped(Vec(4, new VectorRenameRetireIn(parameter.archRegBits, parameter.vectorPhysRegBits)))

  val robHead       = Flipped(UInt(parameter.robPtrBits))
  val branchResolve = Flipped(Bool())
  val resolveCkptId = Flipped(UInt(parameter.ckptIdxBits))
  val branchRestore = Flipped(Bool())
  val restoreCkptId = Flipped(UInt(parameter.ckptIdxBits))
  val squashRobPtr  = Flipped(UInt(parameter.robPtrBits))
  val trapFlush     = Flipped(Bool())

  val restoredFreeMask = Aligned(Vec(parameter.vectorPrfEntries, Bool()))

@generator
object DitDahA3VectorRename
    extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3VectorRenameIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3VectorRename"

  private def firstFree(mask: Seq[Referable[Bool]], bits: Int)(using
    Arena, Context, Block, InstanceContext
  ): (Referable[Bool], Referable[UInt]) =
    val idx = Wire(UInt(bits))
    idx := 0.U(bits)
    for p <- mask.indices.reverse do
      when(mask(p)) { idx := p.U(bits) }
    (mask.reduce(_ | _), idx)

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3VectorRenameIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val archN = parameter.vectorArchRegs
    val physN = parameter.vectorPrfEntries
    val ckptN = parameter.branchCheckpoints
    val ab    = parameter.archRegBits
    val pb    = parameter.vectorPhysRegBits
    val cb    = parameter.ckptIdxBits
    val rpb   = parameter.robPtrBits
    val lanes = 0 until 4

    val specMap  = Seq.tabulate(archN)(a => RegInit(a.U(pb)))
    val archMap  = Seq.tabulate(archN)(a => RegInit(a.U(pb)))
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

    // Select the lowest free checkpoint slot in lockstep with scalar and FP rename units.
    val (ckptFound, ckptSlot) = firstFree(ckptValid.map(c => !c), cb)
    io.ckptCanAlloc := ckptFound
    io.allocCkptId  := ckptSlot

    // Each writing lane allocates one physical register, including writes to v0.
    val needAlloc = lanes.map(i => io.disp(i).valid & io.disp(i).writesVd)
    var remaining: Seq[Referable[Bool]] = freeMask
    val candidates = lanes.map { i =>
      val (found, idx) = firstFree(remaining, pb)
      remaining = remaining.indices.map(p => remaining(p) & !(needAlloc(i) & (idx === p.U(pb))))
      (!needAlloc(i) | found, needAlloc(i).?(idx, 0.U(pb)))
    }
    val allocPhysVd = candidates.map(_._2)
    io.canAlloc := candidates.map[Referable[Bool]](_._1).reduce(_ & _)

    // Intra-bundle RAW and WAW bypass from the youngest older writer.
    def forwarded(lane: Int, addr: Referable[UInt])(using Block): Referable[UInt] =
      val value = Wire(UInt(pb))
      value := readTable(specMap, addr)
      for j <- 0 until lane do
        when(needAlloc(j) & (io.disp(j).vd === addr)) { value := allocPhysVd(j) }
      value

    for i <- lanes do
      io.dispOut(i).physVs1   := forwarded(i, io.disp(i).vs1)
      io.dispOut(i).physVs2   := forwarded(i, io.disp(i).vs2)
      io.dispOut(i).physVd    := allocPhysVd(i)
      io.dispOut(i).oldPhysVd := needAlloc(i).?(forwarded(i, io.disp(i).vd), 0.U(pb))

    val retWrites = lanes.map(i => io.retire(i).valid & io.retire(i).writesVd)
    val nextArchMap = Seq.tabulate(archN) { a =>
      val value = Wire(UInt(pb))
      value := archMap(a)
      for i <- lanes do
        when(retWrites(i) & (io.retire(i).vd === a.U(ab))) { value := io.retire(i).physVd }
      value
    }
    for a <- 0 until archN do archMap(a) := nextArchMap(a)

    val retireFreedMask = Seq.tabulate(physN) { p =>
      lanes.map[Referable[Bool]](i => retWrites(i) & (io.retire(i).oldPhysVd === p.U(pb))).reduce(_ | _)
    }
    val trapFreeMask = Seq.tabulate(physN) { p =>
      !nextArchMap.map[Referable[Bool]](v => v === p.U(pb)).reduce(_ | _)
    }

    // The checkpoint includes the branch and excludes all younger lanes.
    val branches      = lanes.map[Referable[Bool]](i => io.disp(i).valid & io.disp(i).isBranch)
    val dispHasBranch = branches.reduce(_ | _)
    val throughBranch = lanes.map(i => branches.drop(i).reduce(_ | _))
    val snapWrites    = lanes.map(i => needAlloc(i) & throughBranch(i))
    val snapAllocMask = Seq.tabulate(physN) { p =>
      lanes.map[Referable[Bool]](i => snapWrites(i) & (allocPhysVd(i) === p.U(pb))).reduce(_ | _)
    }
    def dispatchTable(writes: Seq[Referable[Bool]])(using Block): Seq[Referable[UInt]] =
      Seq.tabulate(archN) { a =>
        val value = Wire(UInt(pb))
        value := specMap(a)
        for i <- lanes do
          when(writes(i) & (io.disp(i).vd === a.U(ab))) { value := allocPhysVd(i) }
        value
      }
    val postDispSpecMap = dispatchTable(needAlloc)
    val snapSpecMap     = dispatchTable(snapWrites)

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

    val squashAge = (io.squashRobPtr - io.robHead).asBits.bits(rpb - 1, 0).asUInt
    val ckptKillOnRestore = Seq.tabulate(ckptN) { c =>
      val age = (ckptRobPtr(c) - io.robHead).asBits.bits(rpb - 1, 0).asUInt
      restoreSlot(c) | (age > squashAge)
    }

    when(io.trapFlush) {
      for a <- 0 until archN do specMap(a) := nextArchMap(a)
      for p <- 0 until physN do freeMask(p) := trapFreeMask(p)
    }.otherwise {
      when(io.branchRestore) {
        for a <- 0 until archN do specMap(a) := restoredRat(a)
        for p <- 0 until physN do freeMask(p) := restoredFree(p)
      }.otherwise {
        when(io.dispFire) {
          for a <- 0 until archN do specMap(a) := postDispSpecMap(a)
        }
        for p <- 0 until physN do
          freeMask(p) := io.dispFire.?(remaining(p), freeMask(p)) | retireFreedMask(p)
      }
    }

    for c <- 0 until ckptN do
      val kill = io.trapFlush | io.branchRestore.?(ckptKillOnRestore(c), io.branchResolve & resolveSlot(c))
      val save = !io.trapFlush & !io.branchRestore & io.dispFire & dispHasBranch & (ckptSlot === c.U(cb))
      when(kill) { ckptValid(c) := false.B }
      when(save) {
        ckptValid(c) := true.B
        ckptRobPtr(c) := io.dispBranchRobPtr
        for a <- 0 until archN do ckptRat(c)(a) := snapSpecMap(a)
      }
      for p <- 0 until physN do
        val snapshot = freeMask(p) & !snapAllocMask(p)
        ckptFree(c)(p) := save.?(snapshot, ckptFree(c)(p)) | retireFreedMask(p)

    def isFree(mask: Seq[Referable[Bool]], addr: Referable[UInt])(using Block): Referable[Bool] =
      mask.indices.map[Referable[Bool]](p => mask(p) & (addr === p.U(pb))).reduce(_ | _)

    DitDahA3Formal.assume(parameter) {
      val restoreValid = ckptValid.indices.map[Referable[Bool]](c => restoreSlot(c) & ckptValid(c)).reduce(_ | _)
      val resolveValid = ckptValid.indices.map[Referable[Bool]](c => resolveSlot(c) & ckptValid(c)).reduce(_ | _)
      DitDahA3Formal.assumeActive(!io.dispFire | (io.canAlloc & !io.trapFlush & !io.branchRestore), "assume_vec_disp_legal")
      for i <- lanes; j <- i + 1 until 4 do
        DitDahA3Formal.assumeActive(!(branches(i) & branches(j)), s"assume_vec_one_branch_${i}_$j")
      DitDahA3Formal.assumeActive(!(io.dispFire & dispHasBranch) | io.ckptCanAlloc, "assume_vec_ckpt_space")
      DitDahA3Formal.assumeActive(!io.branchRestore | restoreValid, "assume_vec_restore_valid")
      DitDahA3Formal.assumeActive(!io.branchResolve | resolveValid, "assume_vec_resolve_valid")
      DitDahA3Formal.assumeActive(!(io.branchResolve & io.branchRestore), "assume_vec_resolve_restore_mutex")
      DitDahA3Formal.assumeActive(!(io.trapFlush & (io.branchResolve | io.branchRestore)), "assume_vec_flush_branch_mutex")

      var committed: Seq[Referable[UInt]] = archMap
      for i <- lanes do
        val rw       = retWrites(i)
        val dst      = io.retire(i).physVd
        val old      = io.retire(i).oldPhysVd
        val expected = readTable(committed, io.retire(i).vd)
        DitDahA3Formal.assumeActive(!rw | (old === expected), s"assume_vec_ret_old_$i")
        DitDahA3Formal.assumeActive(!rw | !isFree(freeMask, dst), s"assume_vec_ret_allocated_$i")
        if physN < (1 << pb) then
          DitDahA3Formal.assumeActive(!rw | (dst < physN.U(pb)), s"assume_vec_ret_range_$i")
        for j <- 0 until i do
          DitDahA3Formal.assumeActive(!(rw & retWrites(j)) | (dst =/= io.retire(j).physVd), s"assume_vec_ret_unique_${i}_$j")
        val wasCommitted = archMap.map[Referable[Bool]](v => v === dst).reduce(_ | _)
        val stillMapped  = specMap.map[Referable[Bool]](v => v === old).reduce(_ | _)
        DitDahA3Formal.assumeActive(!rw | (!wasCommitted & !stillMapped), s"assume_vec_ret_live_$i")
        for c <- ckptValid.indices do
          val saved = ckptRat(c).map[Referable[Bool]](v => v === old).reduce(_ | _)
          val free  = isFree(ckptFree(c), dst)
          DitDahA3Formal.assumeActive(!(rw & ckptValid(c)) | (!saved & !free), s"assume_vec_ret_older_${i}_$c")
        committed = Seq.tabulate(archN) { a =>
          (rw & (io.retire(i).vd === a.U(ab))).?(dst, committed(a))
        }
    }

    DitDahA3Formal.safety(parameter) {
      val countBits = pb + 1
      val freeCount = freeMask.map(m => (0.B(pb) ## m.asBits).asUInt)
        .reduce((x, y) => (x + y).asBits.bits(countBits - 1, 0).asUInt)
      DitDahA3Formal.assertActive(freeCount <= (physN - archN).U(countBits), "vec_free_conservation")

      def checkTable(table: Seq[Referable[UInt]], mask: Seq[Referable[Bool]], valid: Referable[Bool],
                     label: String)(using Block): Unit =
        for a <- table.indices do
          if physN < (1 << pb) then
            DitDahA3Formal.assertActive(!valid | (table(a) < physN.U(pb)), s"${label}_range_$a")
          DitDahA3Formal.assertActive(!valid | !isFree(mask, table(a)), s"${label}_not_free_$a")
          for b <- a + 1 until archN do
            DitDahA3Formal.assertActive(!valid | (table(a) =/= table(b)), s"${label}_distinct_${a}_$b")

      checkTable(specMap, freeMask, true.B, "vec_spec_map")
      checkTable(archMap, freeMask, true.B, "vec_arch_map")
      for c <- ckptValid.indices do
        checkTable(ckptRat(c), ckptFree(c), ckptValid(c), s"vec_ckpt_$c")
        for a <- archMap.indices do
          val free = isFree(ckptFree(c), archMap(a))
          DitDahA3Formal.assertActive(!ckptValid(c) | !free, s"vec_ckpt_arch_not_free_${c}_$a")

      // Checkpoint restore and trap rollback produce distinct, non-free maps.
      checkTable(restoredRat, restoredFree, io.branchRestore, "vec_restore_exact")
      checkTable(nextArchMap, trapFreeMask, io.trapFlush, "vec_trap_rollback_exact")

      var before: Seq[Referable[UInt]] = specMap
      for i <- lanes do
        val active = io.dispFire & io.disp(i).valid
        val take   = io.dispFire & needAlloc(i)
        val out    = io.dispOut(i)
        DitDahA3Formal.assertActive(!take | isFree(freeMask, out.physVd), s"vec_alloc_free_$i")
        for j <- 0 until i do
          val distinct = out.physVd =/= io.dispOut(j).physVd
          DitDahA3Formal.assertActive(!(take & needAlloc(j)) | distinct, s"vec_alloc_distinct_${i}_$j")
        DitDahA3Formal.assertActive(!active | (out.physVs1 === readTable(before, io.disp(i).vs1)), s"vec_phys_vs1_$i")
        DitDahA3Formal.assertActive(!active | (out.physVs2 === readTable(before, io.disp(i).vs2)), s"vec_phys_vs2_$i")
        DitDahA3Formal.assertActive(!take | (out.oldPhysVd === readTable(before, io.disp(i).vd)), s"vec_old_phys_vd_$i")
        before = Seq.tabulate(archN) { a =>
          (needAlloc(i) & (io.disp(i).vd === a.U(ab))).?(out.physVd, before(a))
        }
    }

    DitDahA3Formal.cover(parameter) {
      val writesV0 = io.dispFire & needAlloc(0) & (io.disp(0).vd === 0.U(ab))
      val reuseP0  = io.dispFire & needAlloc(0) & freeMask(0) & (io.dispOut(0).physVd === 0.U(pb))
      DitDahA3Formal.coverActive(writesV0, "cover_vec_write_v0")
      DitDahA3Formal.coverActive(retireFreedMask(0), "cover_vec_retire_p0")
      DitDahA3Formal.coverActive(reuseP0, "cover_vec_reuse_p0")
      DitDahA3Formal.coverActive(writesV0 & io.disp(1).valid & (io.disp(1).vs1 === 0.U(ab)), "cover_vec_raw_vs1")
      DitDahA3Formal.coverActive(writesV0 & io.disp(1).valid & (io.disp(1).vs2 === 0.U(ab)), "cover_vec_raw_vs2")
      DitDahA3Formal.coverActive(writesV0 & needAlloc(1) & (io.disp(1).vd === 0.U(ab)), "cover_vec_waw_v0")
      DitDahA3Formal.coverActive(io.dispFire & needAlloc.reduce(_ & _), "cover_vec_4wide_alloc")
      DitDahA3Formal.coverActive(retWrites.reduce(_ & _), "cover_vec_4wide_retire")
      DitDahA3Formal.coverActive(io.branchRestore, "cover_vec_restore")
      if ckptN > 1 then
        val restoreYounger = io.branchRestore & ckptValid(0) & restoreSlot(1) & !ckptKillOnRestore(0)
        DitDahA3Formal.coverActive(restoreYounger, "cover_vec_restore_younger")
      DitDahA3Formal.coverActive(io.trapFlush, "cover_vec_trap_flush")
    }
