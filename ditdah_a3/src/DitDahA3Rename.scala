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

  val disp              = Flipped(Vec(4, new RenameDispIn(parameter.archRegBits)))
  val dispFire          = Flipped(Bool())
  val dispBranchRobPtr  = Flipped(UInt(parameter.robPtrBits))
  val dispBranch1RobPtr = Flipped(UInt(parameter.robPtrBits))
  val dispOut           = Aligned(Vec(4, new RenameDispOut(parameter.physRegBits)))

  val canAlloc      = Aligned(Bool())
  val ckptCanAlloc  = Aligned(Bool())
  val ckptCanAlloc2 = Aligned(Bool())
  val allocCkptId   = Aligned(UInt(parameter.ckptIdxBits))
  val allocCkptId1  = Aligned(UInt(parameter.ckptIdxBits))

  val retire = Flipped(Vec(4, new RenameRetireIn(parameter.archRegBits, parameter.physRegBits)))

  val robHead        = Flipped(UInt(parameter.robPtrBits))
  val branchResolve  = Flipped(Bool())
  val resolveCkptId  = Flipped(UInt(parameter.ckptIdxBits))
  val branchResolve1 = Flipped(Bool())
  val resolveCkptId1 = Flipped(UInt(parameter.ckptIdxBits))
  val branchRestore  = Flipped(Bool())
  val restoreCkptId  = Flipped(UInt(parameter.ckptIdxBits))
  val squashRobPtr   = Flipped(UInt(parameter.robPtrBits))
  val trapFlush      = Flipped(Bool())

  // Next-cycle freed physical registers (used by PRF to clear stale busy bits on branch squash).
  val restoredFreeMask = Aligned(Vec(parameter.intPrfEntries, Bool()))
  val debugArchReg     = Option.when(parameter.enableDebug)(Flipped(UInt(parameter.archRegBits)))
  val debugPhysReg     = Option.when(parameter.enableDebug)(Aligned(UInt(parameter.physRegBits)))

@generator
object DitDahA3Rename extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3RenameIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3Rename"

  private[a3] def balancedOr(xs: Seq[Referable[Bool]])(using
    Arena, Context, Block, InstanceContext
  ): Referable[Bool] =
    if xs.isEmpty then false.B
    else
      var cur = xs
      while cur.size > 1 do
        cur = cur.grouped(2).map[Referable[Bool]](g => if g.size == 2 then g(0) | g(1) else g(0)).toSeq
      cur.head

  private[a3] def muxTreeUInt(sel: Referable[UInt], items: Seq[Referable[UInt]])(using
    Arena, Context, Block, InstanceContext
  ): Referable[UInt] =
    if items.size == 1 then items.head
    else
      var cur    = items
      var bitIdx = 0
      while cur.size > 1 do
        val s = sel.asBits.bit(bitIdx)
        cur = cur.grouped(2).map[Referable[UInt]](g => if g.size == 2 then s.?(g(1), g(0)) else g(0)).toSeq
        bitIdx += 1
      cur.head

  private[a3] def muxTreeBool(sel: Referable[UInt], items: Seq[Referable[Bool]])(using
    Arena, Context, Block, InstanceContext
  ): Referable[Bool] =
    if items.size == 1 then items.head
    else
      var cur    = items
      var bitIdx = 0
      while cur.size > 1 do
        val s = sel.asBits.bit(bitIdx)
        cur = cur.grouped(2).map[Referable[Bool]](g => if g.size == 2 then s.?(g(1), g(0)) else g(0)).toSeq
        bitIdx += 1
      cur.head

  // Merge the first two hits from each half in index order.
  private[a3] def pickFirstTwo(mask: Seq[Referable[Bool]], bits: Int)(using
    Arena, Context, Block, InstanceContext
  ): (Referable[Bool], Referable[UInt], Referable[Bool], Referable[UInt]) =
    val zero: Referable[UInt] = 0.U(bits)
    def pick(lo: Int, hi: Int): (Referable[Bool], Referable[UInt], Referable[Bool], Referable[UInt]) =
      if hi - lo == 1 then (mask(lo), lo.U(bits), false.B, zero)
      else
        val mid = (lo + hi) / 2
        val (lv0, li0, lv1, li1) = pick(lo, mid)
        val (rv0, ri0, rv1, ri1) = pick(mid, hi)
        val first  = lv0.?(li0, ri0)
        val second = lv1.?(li1, lv0.?(ri0, ri1))
        (lv0 | rv0, first, lv1 | (lv0 & rv0) | rv1, second)
    val (v0, i0, v1, i1) = pick(0, mask.size)
    (v0, v0.?(i0, zero), v1, v1.?(i1, zero))

  private[a3] final case class DispatchState(rat: Seq[Referable[UInt]], allocMask: Seq[Referable[Bool]])

  // A link write belongs to its own checkpoint. A later WAW changes the map but keeps both allocations.
  private[a3] def dispatchStates(
    sRat: Seq[Referable[UInt]], rd: Seq[Referable[UInt]], needAlloc: Seq[Referable[Bool]],
    allocPdst: Seq[Referable[UInt]], ab: Int, pb: Int, physN: Int,
    br0Lane: Referable[UInt], br1Lane: Referable[UInt]
  )(using Arena, Context, Block, InstanceContext): (DispatchState, DispatchState, DispatchState) =
    val initial = DispatchState(sRat, Seq.fill(physN)(false.B))
    val afterLane = needAlloc.indices.scanLeft(initial) { (prev, i) =>
      val rat = sRat.indices.map[Referable[UInt]] { a =>
        (needAlloc(i) & (rd(i) === a.U(ab))).?(allocPdst(i), prev.rat(a))
      }
      val allocMask = (0 until physN).map[Referable[Bool]] { p =>
        prev.allocMask(p) | (needAlloc(i) & (allocPdst(i) === p.U(pb)))
      }
      DispatchState(rat, allocMask)
    }.tail
    def snapshot(lane: Referable[UInt]): DispatchState =
      DispatchState(
        sRat.indices.map(a => muxTreeUInt(lane, afterLane.map(_.rat(a)))),
        (0 until physN).map(p => muxTreeBool(lane, afterLane.map(_.allocMask(p))))
      )
    (afterLane.last, snapshot(br0Lane), snapshot(br1Lane))

  private[a3] final case class CheckpointWrite(
    valid: Referable[Bool], slot: Referable[UInt], robPtr: Referable[UInt], snapshot: DispatchState
  )

  private[a3] def writeCheckpoints(
    ckptValid: Seq[Reg[Bool]], ckptRobPtr: Seq[Reg[UInt]],
    ckptRat: Seq[Seq[Reg[UInt]]], ckptFree: Seq[Seq[Reg[Bool]]],
    freeMask: Seq[Referable[Bool]], retireFreedMask: Seq[Referable[Bool]],
    kill: Seq[Referable[Bool]], first: CheckpointWrite, second: CheckpointWrite, cb: Int
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope): Unit =
    val free0 = freeMask.indices.map(p => freeMask(p) & !first.snapshot.allocMask(p))
    val free1 = freeMask.indices.map(p => freeMask(p) & !second.snapshot.allocMask(p))
    for c <- ckptValid.indices do
      val save0 = first.valid & (first.slot === c.U(cb))
      val save1 = second.valid & (second.slot === c.U(cb))
      ckptValid(c) := (ckptValid(c) & !kill(c)) | save0 | save1
      when(save0 | save1) {
        ckptRobPtr(c) := save1.?(second.robPtr, first.robPtr)
        for a <- ckptRat(c).indices do
          ckptRat(c)(a) := save1.?(second.snapshot.rat(a), first.snapshot.rat(a))
      }
      // Retired mappings become free in both new and surviving snapshots.
      for p <- freeMask.indices do
        val next = save1.?(free1(p), save0.?(free0(p), ckptFree(c)(p)))
        ckptFree(c)(p) := next | retireFreedMask(p)

  private[a3] def checkCheckpointSelection(
    branches: Seq[Referable[Bool]], has0: Referable[Bool], lane0: Referable[UInt],
    has1: Referable[Bool], lane1: Referable[UInt], ckptValid: Seq[Referable[Bool]],
    canAlloc: Referable[Bool], slot0: Referable[UInt], canAlloc2: Referable[Bool], slot1: Referable[UInt],
    dispatch: Referable[Bool], kill: Seq[Referable[Bool]], cb: Int
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope): Unit =
    DitDahA3Formal.assertActive(!has1 | (has0 & (lane0 < lane1)), "ckpt_branch_order")
    for i <- branches.indices do
      val selected = (has0 & (lane0 === i.U(2))) | (has1 & (lane1 === i.U(2)))
      DitDahA3Formal.assertActive(branches(i) === selected, s"ckpt_branch_lane_$i")
    val free = ckptValid.map[Referable[Bool]](v => !v)
    val remaining = free.indices.map[Referable[Bool]](c => free(c) & (slot0 =/= c.U(cb)))
    DitDahA3Formal.assertActive(canAlloc === balancedOr(free), "ckpt_space_exact")
    DitDahA3Formal.assertActive(canAlloc2 === balancedOr(remaining), "ckpt_space2_exact")
    DitDahA3Formal.assertActive(!canAlloc2 | (canAlloc & (slot0 =/= slot1)), "ckpt_slots_distinct")
    for c <- ckptValid.indices do
      val chosen = (canAlloc & (slot0 === c.U(cb))) | (canAlloc2 & (slot1 === c.U(cb)))
      DitDahA3Formal.assertActive(!chosen | free(c), s"ckpt_slot_free_$c")
      val claim = dispatch & ((has0 & (slot0 === c.U(cb))) | (has1 & (slot1 === c.U(cb))))
      val expectedValid = RegInit(false.B)
      expectedValid := free(c).?(claim, !kill(c))
      DitDahA3Formal.assertActive(ckptValid(c) === expectedValid, s"ckpt_valid_next_$c")

  // Check the selected prefix independently of the per-lane state muxes.
  private[a3] def checkSnapshot(
    sRat: Seq[Referable[UInt]], rd: Seq[Referable[UInt]], needAlloc: Seq[Referable[Bool]],
    allocPdst: Seq[Referable[UInt]], ab: Int, pb: Int, lane: Referable[UInt], snap: DispatchState, label: String
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope): Unit =
    val writes = rd.indices.map(i => needAlloc(i) & (i.U(2) <= lane))
    for a <- sRat.indices do
      val expected = rd.indices.foldLeft[Referable[UInt]](sRat(a)) { (prev, i) =>
        (writes(i) & (rd(i) === a.U(ab))).?(allocPdst(i), prev)
      }
      DitDahA3Formal.assertActive(snap.rat(a) === expected, s"${label}_rat_$a")
    for p <- snap.allocMask.indices do
      val allocated = balancedOr(rd.indices.map[Referable[Bool]](i => writes(i) & (allocPdst(i) === p.U(pb))))
      DitDahA3Formal.assertActive(snap.allocMask(p) === allocated, s"${label}_alloc_$p")

  private final case class Pick4Node(valid: Seq[Referable[Bool]], idx: Seq[Referable[UInt]])

  // Single-pass O(log N) parallel 4-way free-list picker returning the 4 lowest free indices.
  private[a3] def allocFour(
    freeMask: Seq[Referable[Bool]],
    needAlloc: Seq[Referable[Bool]],
    pb: Int
  )(using Arena, Context, Block, InstanceContext): (Referable[Bool], Seq[Referable[UInt]]) =
    val zeroIdx: Referable[UInt] = 0.U(pb)
    val fBit: Referable[Bool]    = false.B
    var level: Seq[Pick4Node] = freeMask.indices.map { p =>
      Pick4Node(
        Seq[Referable[Bool]](freeMask(p), fBit, fBit, fBit),
        Seq[Referable[UInt]](p.U(pb), zeroIdx, zeroIdx, zeroIdx)
      )
    }
    var maxCount = 1
    while level.size > 1 do
      val prevMax = maxCount
      val nextMax = math.min(4, prevMax * 2)
      level = level.grouped(2).map { pair =>
        if pair.size == 1 then pair.head
        else
          val l = pair(0)
          val r = pair(1)
          val v0: Referable[Bool] = l.valid(0) | r.valid(0)
          val i0: Referable[UInt] = l.valid(0).?(l.idx(0), r.idx(0))

          val v1: Referable[Bool] =
            if nextMax < 2 then fBit
            else if prevMax == 1 then l.valid(0) & r.valid(0)
            else l.valid(1) | (l.valid(0) & r.valid(0)) | r.valid(1)
          val i1: Referable[UInt] =
            if nextMax < 2 then zeroIdx
            else if prevMax == 1 then r.idx(0)
            else l.valid(1).?(l.idx(1), l.valid(0).?(r.idx(0), r.idx(1)))

          val v2: Referable[Bool] =
            if nextMax < 3 then fBit
            else if prevMax == 2 then (l.valid(1) & r.valid(0)) | (l.valid(0) & r.valid(1))
            else l.valid(2) | (l.valid(1) & r.valid(0)) | (l.valid(0) & r.valid(1)) | r.valid(2)
          val i2: Referable[UInt] =
            if nextMax < 3 then zeroIdx
            else if prevMax == 2 then l.valid(1).?(r.idx(0), r.idx(1))
            else l.valid(1).?(l.valid(2).?(l.idx(2), r.idx(0)), l.valid(0).?(r.idx(1), r.idx(2)))

          val v3: Referable[Bool] =
            if nextMax < 4 then fBit
            else if prevMax == 2 then l.valid(1) & r.valid(1)
            else
              l.valid(3) | (l.valid(2) & r.valid(0)) | (l.valid(1) & r.valid(1)) |
                (l.valid(0) & r.valid(2)) | r.valid(3)
          val i3: Referable[UInt] =
            if nextMax < 4 then zeroIdx
            else if prevMax == 2 then r.idx(1)
            else
              l.valid(1).?(
                l.valid(3).?(l.idx(3), l.valid(2).?(r.idx(0), r.idx(1))),
                l.valid(0).?(r.idx(2), r.idx(3))
              )

          Pick4Node(Seq[Referable[Bool]](v0, v1, v2, v3), Seq[Referable[UInt]](i0, i1, i2, i3))
      }.toSeq
      maxCount = nextMax

    val root = level.head
    val fVal = root.valid
    val fIdx = (0 until 4).map[Referable[UInt]](k => fVal(k).?(root.idx(k), zeroIdx))
    val n0   = needAlloc(0)
    val n1   = needAlloc(1)
    val n2   = needAlloc(2)
    val n3   = needAlloc(3)

    val ok0  = fVal(0)
    val idx0 = fIdx(0)

    val ok1  = n0.?(fVal(1), fVal(0))
    val idx1 = n0.?(fIdx(1), fIdx(0))

    val both01 = n0 & n1
    val any01  = n0 | n1
    val ok2    = both01.?(fVal(2), any01.?(fVal(1), fVal(0)))
    val idx2   = both01.?(fIdx(2), any01.?(fIdx(1), fIdx(0)))

    val cnt012Is3 = n0 & n1 & n2
    val cnt012Ge2 = (n0 & n1) | (n0 & n2) | (n1 & n2)
    val cnt012Ge1 = n0 | n1 | n2
    val ok3  = cnt012Ge2.?(cnt012Is3.?(fVal(3), fVal(2)), cnt012Ge1.?(fVal(1), fVal(0)))
    val idx3 = cnt012Ge2.?(cnt012Is3.?(fIdx(3), fIdx(2)), cnt012Ge1.?(fIdx(1), fIdx(0)))

    val canAlloc: Referable[Bool] = (!n0 | ok0) & (!n1 | ok1) & (!n2 | ok2) & (!n3 | ok3)
    val allocPdst = Seq[Referable[UInt]](
      n0.?(idx0, zeroIdx),
      n1.?(idx1, zeroIdx),
      n2.?(idx2, zeroIdx),
      n3.?(idx3, zeroIdx)
    )
    (canAlloc, allocPdst)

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
    val rpb   = parameter.robPtrBits
    val lanes = 0 until 4

    val sRat     = Seq.tabulate(archN)(a => RegInit(a.U(pb)))
    val aRat     = Seq.tabulate(archN)(a => RegInit(a.U(pb)))
    val freeMask = Seq.tabulate(physN)(p => RegInit((p >= archN).B))

    val ckptValid  = Seq.fill(ckptN)(RegInit(false.B))
    val ckptRobPtr = Seq.fill(ckptN)(RegInit(0.U(rpb)))
    val ckptRat    = Seq.tabulate(ckptN)(_ => Seq.tabulate(archN)(a => RegInit(a.U(pb))))
    val ckptFree   = Seq.tabulate(ckptN)(_ => Seq.tabulate(physN)(p => RegInit((p >= archN).B)))

    def readTable(tbl: Seq[Referable[UInt]], idx: Referable[UInt])(using Block): Referable[UInt] =
      muxTreeUInt(idx, Seq[Referable[UInt]](0.U(pb)) ++ tbl.drop(1))

    for (dArch, dPhys) <- io.debugArchReg.zip(io.debugPhysReg) do
      dPhys := readTable(aRat, dArch)

    // A slot freed by either resolver becomes eligible next cycle.
    val (ckptFound, ckptSlot0, ckptFound2, ckptSlot1) =
      pickFirstTwo(ckptValid.map[Referable[Bool]](c => !c), cb)
    io.ckptCanAlloc  := ckptFound
    io.ckptCanAlloc2 := ckptFound2
    io.allocCkptId   := ckptSlot0
    io.allocCkptId1  := ckptSlot1

    // Parallel O(log N) 4-wide free register allocation (p0 never allocated).
    val needAlloc = Seq.tabulate(4)(i => io.disp(i).valid & io.disp(i).writesRd & (io.disp(i).rd =/= 0.U(ab)))
    val allocPool = Seq.tabulate(physN)(p => if p == 0 then (false.B: Referable[Bool]) else freeMask(p))
    val (canAlloc, allocPdst) = allocFour(allocPool, needAlloc, pb)
    io.canAlloc := canAlloc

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
      else (0 until 4).map[Referable[Bool]](i => retWrites(i) & (io.retire(i).oldPdst === p.U(pb))).reduce(_ | _)
    }

    val branches = lanes.map[Referable[Bool]](i => io.disp(i).valid & io.disp(i).isBranch)
    val (dispHasBranch, br0Lane, dispHasBranch1, br1Lane) = pickFirstTwo(branches, 2)
    val dstArch = lanes.map[Referable[UInt]](i => io.disp(i).rd)
    val (postDisp, snap0, snap1) = dispatchStates(
      sRat, dstArch, needAlloc, allocPdst, ab, pb, physN, br0Lane, br1Lane
    )

    val restoreSlot  = Seq.tabulate(ckptN)(c => io.restoreCkptId === c.U(cb))
    val resolveSlot  = Seq.tabulate(ckptN)(c => io.resolveCkptId === c.U(cb))
    val resolveSlot1 = Seq.tabulate(ckptN)(c => io.resolveCkptId1 === c.U(cb))

    // Select restoring checkpoint via O(log N) balanced mux trees.
    val restCkptRat = Seq.tabulate(archN) { a =>
      if a == 0 then (0.U(pb): Referable[UInt])
      else muxTreeUInt(io.restoreCkptId, (0 until ckptN).map[Referable[UInt]](c => ckptRat(c)(a)))
    }
    val restCkptFree = Seq.tabulate(physN) { p =>
      if p == 0 then (false.B: Referable[Bool])
      else muxTreeBool(io.restoreCkptId, (0 until ckptN).map[Referable[Bool]](c => ckptFree(c)(p)))
    }
    for p <- 0 until physN do
      io.restoredFreeMask(p) := (if p == 0 then false.B else restCkptFree(p) | retireFreedMask(p))

    // Exact inverse of nextARat for trap flush.
    val trapFreeMask = Seq.tabulate(physN) { p =>
      if p == 0 then (false.B: Referable[Bool])
      else !balancedOr((1 until archN).map[Referable[Bool]](a => nextARat(a) === p.U(pb)))
    }

    val squashAge = (io.squashRobPtr - io.robHead).asBits.bits(rpb - 1, 0).asUInt
    val ckptKillOnRestore = Seq.tabulate(ckptN) { c =>
      val cAge = (ckptRobPtr(c) - io.robHead).asBits.bits(rpb - 1, 0).asUInt
      restoreSlot(c) | (cAge > squashAge)
    }

    when(io.trapFlush) {
      for a <- 0 until archN do sRat(a) := nextARat(a)
      for p <- 0 until physN do freeMask(p) := trapFreeMask(p)
    }.otherwise {
      when(io.branchRestore) {
        for a <- 0 until archN do sRat(a) := restCkptRat(a)
        for p <- 0 until physN do freeMask(p) := io.restoredFreeMask(p)
      }.otherwise {
        when(io.dispFire) {
          for a <- 0 until archN do sRat(a) := postDisp.rat(a)
        }
        for p <- 0 until physN do
          freeMask(p) := (if p == 0 then false.B else (freeMask(p) & !(io.dispFire & postDisp.allocMask(p))) | retireFreedMask(p))
      }
    }

    // An older correct branch can resolve while a younger branch redirects.
    val kill = Seq.tabulate(ckptN) { c =>
      val resolved = (io.branchResolve & resolveSlot(c)) | (io.branchResolve1 & resolveSlot1(c))
      io.trapFlush | (io.branchRestore & ckptKillOnRestore(c)) | resolved
    }
    val dispatch = io.dispFire & !io.trapFlush & !io.branchRestore
    val allocBranch0 = dispatch & dispHasBranch
    val allocBranch1 = dispatch & dispHasBranch1
    writeCheckpoints(
      ckptValid, ckptRobPtr, ckptRat, ckptFree, freeMask, retireFreedMask, kill,
      CheckpointWrite(allocBranch0, ckptSlot0, io.dispBranchRobPtr, snap0),
      CheckpointWrite(allocBranch1, ckptSlot1, io.dispBranch1RobPtr, snap1), cb
    )

    DitDahA3Formal.assume(parameter) {
      val restoreValid = ckptValid.indices.map[Referable[Bool]](c => restoreSlot(c) & ckptValid(c)).reduce(_ | _)
      val resolveValid = ckptValid.indices.map[Referable[Bool]](c => resolveSlot(c) & ckptValid(c)).reduce(_ | _)
      val resolveValid1 = ckptValid.indices.map[Referable[Bool]](c => resolveSlot1(c) & ckptValid(c)).reduce(_ | _)
      val brCnt = branches.map(b => (0.B(2) ## b.asBits).asUInt).reduce((a, b) => (a + b).asBits.bits(2, 0).asUInt)
      DitDahA3Formal.assumeActive(!io.dispFire | (io.canAlloc & !io.trapFlush & !io.branchRestore), "assume_disp_legal")
      DitDahA3Formal.assumeActive(brCnt <= 2.U(3), "assume_at_most_two_branches")
      DitDahA3Formal.assumeActive(!(io.dispFire & dispHasBranch) | io.ckptCanAlloc, "assume_ckpt_space")
      DitDahA3Formal.assumeActive(!(io.dispFire & dispHasBranch1) | (dispHasBranch & io.ckptCanAlloc2), "assume_ckpt_space2")
      DitDahA3Formal.assumeActive(!io.branchRestore | restoreValid, "assume_restore_slot_valid")
      DitDahA3Formal.assumeActive(!io.branchResolve | resolveValid, "assume_resolve_slot_valid")
      DitDahA3Formal.assumeActive(!io.branchResolve1 | resolveValid1, "assume_resolve1_slot_valid")
      DitDahA3Formal.assumeActive(!(io.branchResolve & io.branchResolve1) | (io.resolveCkptId =/= io.resolveCkptId1),
        "assume_distinct_resolves")
      DitDahA3Formal.assumeActive(!(io.trapFlush & (io.branchResolve | io.branchResolve1 | io.branchRestore)),
        "assume_flush_branch_mutex")

      // ROB retirement contract: retiring entries are older than every active unresolved checkpoint.
      var curARat: Seq[Referable[UInt]] = aRat
      for i <- 0 until 4 do
        val rw = retWrites(i)
        val expectedOld = readTable(curARat, io.retire(i).rd)
        val pdstFree = (0 until physN).map[Referable[Bool]](p => (io.retire(i).pdst === p.U(pb)) & freeMask(p)).reduce(_ | _)
        val oldFree  = (0 until physN).map[Referable[Bool]](p => (io.retire(i).oldPdst === p.U(pb)) & freeMask(p)).reduce(_ | _)
        val oldInSRat = (1 until archN).map[Referable[Bool]](a => sRat(a) === io.retire(i).oldPdst).reduce(_ | _)
        val oldInCkpt = (0 until ckptN).map[Referable[Bool]] { c =>
          ckptValid(c) & (1 until archN).map[Referable[Bool]](a => ckptRat(c)(a) === io.retire(i).oldPdst).reduce(_ | _)
        }.reduce(_ | _)
        val pdstFreeInCkpt = (0 until ckptN).map[Referable[Bool]] { c =>
          ckptValid(c) & (0 until physN).map[Referable[Bool]](p => (io.retire(i).pdst === p.U(pb)) & ckptFree(c)(p)).reduce(_ | _)
        }.reduce(_ | _)
        val pdstReclaimedSameCycle =
          if i == 0 then false.B
          else (0 until i).map[Referable[Bool]](j => retWrites(j) & (io.retire(j).oldPdst === io.retire(i).pdst)).reduce(_ | _)
        val pdstInOtherARat = (1 until archN).map[Referable[Bool]] { a =>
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
      checkCheckpointSelection(
        branches, dispHasBranch, br0Lane, dispHasBranch1, br1Lane, ckptValid,
        io.ckptCanAlloc, io.allocCkptId, io.ckptCanAlloc2, io.allocCkptId1, dispatch, kill, cb
      )
      checkSnapshot(sRat, dstArch, needAlloc, allocPdst, ab, pb, br0Lane, snap0, "ckpt0")
      checkSnapshot(sRat, dstArch, needAlloc, allocPdst, ab, pb, br1Lane, snap1, "ckpt1")

      DitDahA3Formal.assertActive(!freeMask(0), "p0_never_free")
      DitDahA3Formal.assertActive(sRat(0) === 0.U(pb), "x0_srat_zero")
      DitDahA3Formal.assertActive(aRat(0) === 0.U(pb), "x0_arat_zero")

      for a <- 1 until archN do
        DitDahA3Formal.assertActive(sRat(a) =/= 0.U(pb), s"srat_nonzero_$a")
        DitDahA3Formal.assertActive(aRat(a) =/= 0.U(pb), s"arat_nonzero_$a")
        val sFree = (0 until physN).map[Referable[Bool]](p => (sRat(a) === p.U(pb)) & freeMask(p)).reduce(_ | _)
        val aFree = (0 until physN).map[Referable[Bool]](p => (aRat(a) === p.U(pb)) & freeMask(p)).reduce(_ | _)
        DitDahA3Formal.assertActive(!sFree, s"srat_not_free_$a")
        DitDahA3Formal.assertActive(!aFree, s"arat_not_free_$a")
        for b <- (a + 1) until archN do
          DitDahA3Formal.assertActive(sRat(a) =/= sRat(b), s"srat_distinct_${a}_${b}")
          DitDahA3Formal.assertActive(aRat(a) =/= aRat(b), s"arat_distinct_${a}_${b}")

      for i <- 0 until 4 do
        val pFree = (0 until physN).map[Referable[Bool]](p => (allocPdst(i) === p.U(pb)) & freeMask(p)).reduce(_ | _)
        DitDahA3Formal.assertActive(!(io.dispFire & needAlloc(i)) | ((allocPdst(i) =/= 0.U(pb)) & pFree), s"alloc_nonzero_free_$i")
        for j <- (i + 1) until 4 do
          DitDahA3Formal.assertActive(!(io.dispFire & needAlloc(i) & needAlloc(j)) | (allocPdst(i) =/= allocPdst(j)), s"alloc_distinct_${i}_${j}")

      for c <- 0 until ckptN do
        DitDahA3Formal.assertActive(!ckptValid(c) | !ckptFree(c)(0), s"ckpt_p0_never_free_$c")
        DitDahA3Formal.assertActive(!ckptValid(c) | (ckptRat(c)(0) === 0.U(pb)), s"ckpt_x0_zero_$c")
        for a <- 1 until archN do
          val cFree = (0 until physN).map[Referable[Bool]](p => (ckptRat(c)(a) === p.U(pb)) & ckptFree(c)(p)).reduce(_ | _)
          val aFreeInCkpt = (0 until physN).map[Referable[Bool]](p => (aRat(a) === p.U(pb)) & ckptFree(c)(p)).reduce(_ | _)
          DitDahA3Formal.assertActive(!ckptValid(c) | ((ckptRat(c)(a) =/= 0.U(pb)) & !cFree), s"ckpt_srat_not_free_${c}_${a}")
          DitDahA3Formal.assertActive(!ckptValid(c) | !aFreeInCkpt, s"ckpt_arat_not_free_${c}_${a}")
          for b <- (a + 1) until archN do
            DitDahA3Formal.assertActive(!ckptValid(c) | (ckptRat(c)(a) =/= ckptRat(c)(b)), s"ckpt_srat_distinct_${c}_${a}_${b}")
    }

    DitDahA3Formal.cover(parameter) {
      if ckptN >= 2 then
        DitDahA3Formal.coverActive(allocBranch0 & allocBranch1, "cover_dual_ckpt_alloc")
        DitDahA3Formal.coverActive(io.branchResolve & io.branchResolve1, "cover_dual_resolve")
        DitDahA3Formal.coverActive(io.branchRestore & io.branchResolve1 & (io.restoreCkptId =/= io.resolveCkptId1),
          "cover_restore_and_resolve")
        if ckptN >= 4 then
          DitDahA3Formal.coverActive(allocBranch1 & io.branchResolve & io.branchResolve1, "cover_dual_alloc_and_resolve")
      val all4Alloc = io.dispFire & needAlloc.reduce(_ & _)
      val rawBypass = io.dispFire & needAlloc(0) & io.disp(1).valid & (io.disp(1).rs1 === io.disp(0).rd)
      val wawBypass = io.dispFire & needAlloc(0) & needAlloc(1) & (io.disp(1).rd === io.disp(0).rd)
      val ret4      = retWrites.reduce(_ & _)
      val multiCkpt = if ckptN >= 2 then ckptValid(0) & ckptValid(1) else ckptValid(0)
      val oooRestore = io.branchRestore & multiCkpt & (if ckptN >= 2 then !ckptKillOnRestore(0) else true.B)
      DitDahA3Formal.coverActive(all4Alloc, "cover_4wide_alloc")
      DitDahA3Formal.coverActive(rawBypass, "cover_raw_bypass")
      DitDahA3Formal.coverActive(wawBypass, "cover_waw_bypass")
      DitDahA3Formal.coverActive(ret4, "cover_4wide_retire")
      DitDahA3Formal.coverActive(io.branchRestore, "cover_branch_restore")
      DitDahA3Formal.coverActive(oooRestore, "cover_ooo_younger_branch_restore")
      DitDahA3Formal.coverActive(io.trapFlush, "cover_trap_flush")
    }
