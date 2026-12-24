// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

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
  val occCount = Aligned(UInt(6))

  val cdb         = Flipped(Vec(7, new CdbWakeupPort(parameter.physRegBits)))
  val earlyLdWake = Flipped(Vec(2, new CdbWakeupPort(parameter.physRegBits)))
  val fpCdb       = Flipped(Vec(4, new CdbWakeupPort(parameter.fpPhysRegBits)))

  val flush        = Flipped(Bool())
  val branchSquash = Flipped(Bool())
  val robHead      = Flipped(UInt(parameter.robPtrBits))
  val squashRobPtr = Flipped(UInt(parameter.robPtrBits))

  val issue = Aligned(new Decoupled(new IqEntryPayload(parameter.physRegBits, parameter.robPtrBits, parameter.ckptIdxBits, parameter.ftqPtrBits, lsuIdxB, parameter.fpPhysRegBits)))

/** Per-pipe compact internal issue-queue entry storage. */
private[a3] class SlimIqPayload(parameter: DitDahA3Parameter, kind: String) extends Bundle:
  require(Set("full", "alu", "br", "lsu", "std", "mdu").contains(kind), s"Unsupported issue queue kind: $kind")
  private val isFull  = kind == "full"
  private val isAlu   = kind == "alu"
  private val isBr    = kind == "br"
  private val isLsu   = kind == "lsu"
  private val isStd   = kind == "std"
  private val isMdu   = kind == "mdu"
  private val pb      = parameter.physRegBits
  private val fpb     = parameter.fpPhysRegBits
  private val rpb     = parameter.robPtrBits
  private val cb      = parameter.ckptIdxBits
  private val fb      = parameter.ftqPtrBits
  private val lb      = if isStd then parameter.sqIdxBits else math.max(parameter.lqIdxBits, parameter.sqIdxBits)
  private val hasFpS2 = isFull || isStd
  private val s2Bits  = if hasFpS2 then math.max(pb, fpb) else pb
  private val pcRange = DitDahA3IssueQueueImpl.pcBounds(parameter)
  private val pcW     = pcRange._2 - pcRange._1 + 1
  private val hasBm   = parameter.enableBitManip || parameter.enableZicond || parameter.enableZbc

  val robPtr       = Aligned(UInt(rpb))
  val pc           = Option.when(isFull || isAlu || isBr)(Aligned(UInt(if isFull then 64 else pcW)))
  val insnFull     = Option.when(isFull)(Aligned(UInt(32)))
  val insnBm       = Option.when(isAlu && hasBm)(Aligned(UInt(22)))
  val insnLen2     = Option.when(isFull || isBr)(Aligned(Bool()))
  val aluOp        = Option.when(isFull || isAlu)(Aligned(UInt(4)))
  val isBitManip   = Option.when(isFull || (isAlu && hasBm))(Aligned(Bool()))
  val isWord       = Option.when(isFull || isAlu || isMdu)(Aligned(Bool()))
  val useImm       = Option.when(isFull || isAlu)(Aligned(Bool()))
  val brOp         = Option.when(isFull || isBr || isMdu)(Aligned(UInt(3)))
  val isCondBranch = Option.when(isFull || isBr)(Aligned(Bool()))
  val isCall       = Option.when(isFull || isBr)(Aligned(Bool()))
  val isRet        = Option.when(isFull || isBr)(Aligned(Bool()))
  val predTaken    = Option.when(isFull || isBr)(Aligned(Bool()))
  val predTarget   = Option.when(isFull || isBr)(Aligned(UInt(64)))
  val ckptId       = Option.when(isFull || isBr)(Aligned(UInt(cb)))
  val ftqPtr       = Option.when(isFull || isBr)(Aligned(UInt(fb)))
  val isStore      = Option.when(isFull || isLsu)(Aligned(Bool()))
  val isFpSrc2     = Option.when(hasFpS2)(Aligned(Bool()))
  val memSize      = Option.when(isFull || isLsu)(Aligned(UInt(2)))
  val memUnsigned  = Option.when(isFull)(Aligned(Bool()))
  val lsuIdx       = Option.when(isFull || isLsu || isStd)(Aligned(UInt(lb)))
  val prs1         = Option.when(!isStd)(Aligned(UInt(pb)))
  val prs2         = Option.when(!isLsu)(Aligned(UInt(s2Bits)))
  val rdy1         = Option.when(!isStd)(Aligned(Bool()))
  val rdy2         = Option.when(!isLsu)(Aligned(Bool()))
  val pdst         = Option.when(!isLsu && !isStd)(Aligned(UInt(pb)))
  val writesRd     = Option.when(!isLsu && !isStd)(Aligned(Bool()))
  val imm64        = Option.when(isFull)(Aligned(UInt(64)))
  val imm32        = Option.when(isAlu)(Aligned(UInt(32)))
  val imm21        = Option.when(isBr)(Aligned(UInt(21)))
  val imm12        = Option.when(isLsu)(Aligned(UInt(12)))

private[a3] object DitDahA3IssueQueueImpl:
  def pcBounds(parameter: DitDahA3Parameter): (Int, Int) =
    val pcLo = if parameter.enableC then 1 else 2
    val vaMax =
      if parameter.enableHypervisor && parameter.virtualAddressBits > 0 then parameter.virtualAddressBits + 2
      else parameter.virtualAddressBits
    (pcLo, math.min(63, math.max(parameter.physicalAddressBits, vaMax)))

  def packPayload(
    parameter: DitDahA3Parameter,
    kind: String,
    in: Referable[IqEntryPayload],
    rdy1: Referable[Bool],
    rdy2: Referable[Bool]
  )(using Arena, Context, Block, InstanceContext): Referable[SlimIqPayload] =
    val isFull = kind == "full"
    val pb     = parameter.physRegBits
    val s2Bits = if isFull || kind == "std" then math.max(pb, parameter.fpPhysRegBits) else pb
    val (pcLo, pcHi) = pcBounds(parameter)
    def packPc(pc64: Referable[UInt])(using Block): Referable[UInt] =
      pc64.asBits.bits(pcHi, pcLo).asUInt

    val out = Wire(new SlimIqPayload(parameter, kind))
    out.robPtr := in.robPtr
    out.pc.foreach(_ := (if isFull then in.pc else packPc(in.pc)))
    out.insnFull.foreach(_ := in.insn)
    out.insnBm.foreach { bm =>
      val ib = in.insn.asBits
      bm := (ib.bits(31, 20) ## ib.bits(14, 12) ## ib.bits(6, 0)).asUInt
    }
    out.insnLen2.foreach(_ := in.insnLen2)
    out.aluOp.foreach(_ := in.aluOp)
    out.isBitManip.foreach(_ := in.isBitManip)
    out.isWord.foreach(_ := in.isWord)
    out.useImm.foreach(_ := in.useImm)
    out.brOp.foreach(_ := in.brOp)
    out.isCondBranch.foreach(_ := in.isCondBranch)
    out.isCall.foreach(_ := in.isCall)
    out.isRet.foreach(_ := in.isRet)
    out.predTaken.foreach(_ := in.predTaken)
    out.predTarget.foreach(_ := in.predTarget)
    out.ckptId.foreach(_ := in.ckptId)
    out.ftqPtr.foreach(_ := in.ftqPtr)
    out.isStore.foreach(_ := in.isStore)
    out.isFpSrc2.foreach(_ := in.isFpSrc2)
    out.memSize.foreach(_ := in.memSize)
    out.memUnsigned.foreach(_ := in.memUnsigned)
    out.lsuIdx.foreach(_ := (if kind == "std" then in.lsuIdx.asBits.bits(parameter.sqIdxBits - 1, 0).asUInt else in.lsuIdx))
    out.prs1.foreach(_ := in.prs1)
    out.prs2.foreach(_ := in.prs2.asBits.bits(s2Bits - 1, 0).asUInt)
    out.rdy1.foreach(_ := rdy1)
    out.rdy2.foreach(_ := rdy2)
    out.pdst.foreach(_ := in.pdst)
    out.writesRd.foreach(_ := in.writesRd)
    out.imm64.foreach(_ := in.imm)
    out.imm32.foreach(_ := in.imm.asBits.bits(31, 0).asUInt)
    out.imm21.foreach(_ := in.imm.asBits.bits(20, 0).asUInt)
    out.imm12.foreach(_ := in.imm.asBits.bits(11, 0).asUInt)
    out

  def unpackPayload(
    parameter: DitDahA3Parameter,
    kind: String,
    in: Referable[SlimIqPayload]
  )(using Arena, Context, Block, InstanceContext): Referable[IqEntryPayload] =
    val isFull  = kind == "full"
    val hasFpS2 = isFull || kind == "std"
    val pb       = parameter.physRegBits
    val fpb      = parameter.fpPhysRegBits
    val src2Bits = math.max(pb, fpb)
    val s2Bits   = if hasFpS2 then src2Bits else pb
    val rpb      = parameter.robPtrBits
    val cb       = parameter.ckptIdxBits
    val fb       = parameter.ftqPtrBits
    val lb       = math.max(parameter.lqIdxBits, parameter.sqIdxBits)
    val (pcLo, pcHi) = pcBounds(parameter)
    val pcW = pcHi - pcLo + 1

    def unpackPc(packed: Referable[UInt])(using Block): Referable[UInt] =
      val b      = packed.asBits
      val hiBits = 63 - pcHi
      val withHi: Referable[Bits] =
        if hiBits > 0 then
          val signBit = b.bit(pcW - 1)
          signBit.?(((BigInt(1) << hiBits) - 1).B(hiBits), 0.B(hiBits)) ## b
        else b
      (withHi ## 0.B(pcLo)).asUInt

    def sextTo64(v: Referable[UInt], w: Int)(using Block): Referable[UInt] =
      val b   = v.asBits
      val pad = 64 - w
      (b.bit(w - 1).?(((BigInt(1) << pad) - 1).B(pad), 0.B(pad)) ## b).asUInt

    val out = Wire(new IqEntryPayload(pb, rpb, cb, fb, lb, fpb))
    out.robPtr := in.robPtr
    out.pc     := in.pc.map(p => if isFull then p else unpackPc(p)).getOrElse(0.U(64))
    out.insn := in.insnFull.getOrElse(
      in.insnBm.map { bm =>
        val b = bm.asBits
        (b.bits(21, 10) ## 0.B(5) ## b.bits(9, 7) ## 0.B(5) ## b.bits(6, 0)).asUInt
      }.getOrElse(0.U(32))
    )
    out.insnLen2     := in.insnLen2.getOrElse(false.B)
    out.aluOp        := in.aluOp.getOrElse(0.U(4))
    out.isBitManip   := in.isBitManip.getOrElse(false.B)
    out.isWord       := in.isWord.getOrElse(false.B)
    out.useImm       := in.useImm.getOrElse(false.B)
    out.brOp         := in.brOp.getOrElse(0.U(3))
    out.isCondBranch := in.isCondBranch.getOrElse(false.B)
    out.isCall       := in.isCall.getOrElse(false.B)
    out.isRet        := in.isRet.getOrElse(false.B)
    out.predTaken    := in.predTaken.getOrElse(false.B)
    out.predTarget   := in.predTarget.getOrElse(0.U(64))
    out.ckptId       := in.ckptId.getOrElse(0.U(cb))
    out.ftqPtr       := in.ftqPtr.getOrElse(0.U(fb))
    out.isStore      := in.isStore.getOrElse(false.B)
    out.isFpSrc2     := in.isFpSrc2.getOrElse(false.B)
    out.memSize      := in.memSize.getOrElse(0.U(2))
    out.memUnsigned  := in.memUnsigned.getOrElse(false.B)
    out.lsuIdx       := in.lsuIdx.map { idx =>
      if kind == "std" && lb > parameter.sqIdxBits then (0.B(lb - parameter.sqIdxBits) ## idx.asBits).asUInt else idx
    }.getOrElse(0.U(lb))
    out.prs1         := in.prs1.getOrElse(0.U(pb))
    out.prs2         := in.prs2.map { tag =>
      if s2Bits == src2Bits then tag else (0.B(src2Bits - s2Bits) ## tag.asBits).asUInt
    }.getOrElse(0.U(src2Bits))
    out.rdy1         := in.rdy1.getOrElse(true.B)
    out.rdy2         := in.rdy2.getOrElse(true.B)
    out.pdst         := in.pdst.getOrElse(0.U(pb))
    out.writesRd     := in.writesRd.getOrElse(false.B)
    out.imm := in.imm64.getOrElse(
      in.imm32.map(sextTo64(_, 32)).getOrElse(
        in.imm21.map(sextTo64(_, 21)).getOrElse(
          in.imm12.map(sextTo64(_, 12)).getOrElse(0.U(64))
        )
      )
    )
    out

  def architecture(
    parameter: DitDahA3Parameter,
    io: Interface[DitDahA3IssueQueueIO],
    kind: String = "full",
    depthOverride: Option[Int] = None
  )(using
    Arena, Context, Block, InstanceContext, Seq[LayerTree],
    sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val isFull  = kind == "full"
    val isAlu   = kind == "alu"
    val isBr    = kind == "br"
    val isLsu   = kind == "lsu"
    val isStd   = kind == "std"
    val hasFpS2 = isFull || isStd

    val depth    = depthOverride.getOrElse(parameter.intIqEntries)
    val pb       = parameter.physRegBits
    val fpb      = parameter.fpPhysRegBits
    val rpb      = parameter.robPtrBits
    val cntB     = 32 - Integer.numberOfLeadingZeros(depth)
    val idxB     = math.max(1, 32 - Integer.numberOfLeadingZeros(depth - 1))

    def orTreeBool(xs: Seq[Referable[Bool]])(using Block): Referable[Bool] =
      if xs.size == 1 then xs.head
      else
        val mid = xs.size / 2
        orTreeBool(xs.take(mid)) | orTreeBool(xs.drop(mid))

    def pickFirst[T](xs: Seq[(Referable[Bool], T)])(mux: (Referable[Bool], T, T) => T)(using Block): (Referable[Bool], T) =
      if xs.size == 1 then xs.head
      else
        val mid     = xs.size / 2
        val (lv, l) = pickFirst(xs.take(mid))(mux)
        val (rv, r) = pickFirst(xs.drop(mid))(mux)
        (lv | rv, mux(lv, l, r))

    def muxSlimPayload(
      sel: Referable[Bool],
      a: Referable[SlimIqPayload],
      b: Referable[SlimIqPayload]
    )(using Block): Referable[SlimIqPayload] =
      val out = Wire(new SlimIqPayload(parameter, kind))
      out.robPtr := sel.?(a.robPtr, b.robPtr)
      out.pc.foreach(o => o := sel.?(a.pc.get, b.pc.get))
      out.insnFull.foreach(o => o := sel.?(a.insnFull.get, b.insnFull.get))
      out.insnBm.foreach(o => o := sel.?(a.insnBm.get, b.insnBm.get))
      out.insnLen2.foreach(o => o := sel.?(a.insnLen2.get, b.insnLen2.get))
      out.aluOp.foreach(o => o := sel.?(a.aluOp.get, b.aluOp.get))
      out.isBitManip.foreach(o => o := sel.?(a.isBitManip.get, b.isBitManip.get))
      out.isWord.foreach(o => o := sel.?(a.isWord.get, b.isWord.get))
      out.useImm.foreach(o => o := sel.?(a.useImm.get, b.useImm.get))
      out.brOp.foreach(o => o := sel.?(a.brOp.get, b.brOp.get))
      out.isCondBranch.foreach(o => o := sel.?(a.isCondBranch.get, b.isCondBranch.get))
      out.isCall.foreach(o => o := sel.?(a.isCall.get, b.isCall.get))
      out.isRet.foreach(o => o := sel.?(a.isRet.get, b.isRet.get))
      out.predTaken.foreach(o => o := sel.?(a.predTaken.get, b.predTaken.get))
      out.predTarget.foreach(o => o := sel.?(a.predTarget.get, b.predTarget.get))
      out.ckptId.foreach(o => o := sel.?(a.ckptId.get, b.ckptId.get))
      out.ftqPtr.foreach(o => o := sel.?(a.ftqPtr.get, b.ftqPtr.get))
      out.isStore.foreach(o => o := sel.?(a.isStore.get, b.isStore.get))
      out.isFpSrc2.foreach(o => o := sel.?(a.isFpSrc2.get, b.isFpSrc2.get))
      out.memSize.foreach(o => o := sel.?(a.memSize.get, b.memSize.get))
      out.memUnsigned.foreach(o => o := sel.?(a.memUnsigned.get, b.memUnsigned.get))
      out.lsuIdx.foreach(o => o := sel.?(a.lsuIdx.get, b.lsuIdx.get))
      out.prs1.foreach(o => o := sel.?(a.prs1.get, b.prs1.get))
      out.prs2.foreach(o => o := sel.?(a.prs2.get, b.prs2.get))
      out.rdy1.foreach(o => o := sel.?(a.rdy1.get, b.rdy1.get))
      out.rdy2.foreach(o => o := sel.?(a.rdy2.get, b.rdy2.get))
      out.pdst.foreach(o => o := sel.?(a.pdst.get, b.pdst.get))
      out.writesRd.foreach(o => o := sel.?(a.writesRd.get, b.writesRd.get))
      out.imm64.foreach(o => o := sel.?(a.imm64.get, b.imm64.get))
      out.imm32.foreach(o => o := sel.?(a.imm32.get, b.imm32.get))
      out.imm21.foreach(o => o := sel.?(a.imm21.get, b.imm21.get))
      out.imm12.foreach(o => o := sel.?(a.imm12.get, b.imm12.get))
      out

    val validArr = Seq.fill(depth)(RegInit(false.B))
    val payload  = Seq.fill(depth)(Reg(new SlimIqPayload(parameter, kind)))
    val count    = RegInit(0.U(cntB))
    io.occCount := (if cntB == 6 then count else (0.B(6 - cntB) ## count.asBits).asUInt)

    def cdbHit(preg: Referable[UInt])(using Block): Referable[Bool] =
      val pInt = preg.asBits.bits(pb - 1, 0).asUInt
      val wakes = (0 until 7).map[Referable[Bool]](k => io.cdb(k).valid & (io.cdb(k).pdst === pInt))
      val early =
        if isAlu || isBr || isLsu || isStd then (0 until 2).map[Referable[Bool]](k => io.earlyLdWake(k).valid & (io.earlyLdWake(k).pdst === pInt))
        else Seq.empty[Referable[Bool]]
      (pInt =/= 0.U(pb)) & orTreeBool(wakes ++ early)

    def fpCdbHit(preg: Referable[UInt])(using Block): Referable[Bool] =
      val pFp = preg.asBits.bits(fpb - 1, 0).asUInt
      orTreeBool((0 until 4).map[Referable[Bool]](k => io.fpCdb(k).valid & (io.fpCdb(k).pdst === pFp)))

    def snoopPack(in: Referable[IqEntryPayload])(using Block): Referable[SlimIqPayload] =
      val rdy1 = if isStd then true.B else in.rdy1 | (in.prs1 === 0.U(pb)) | cdbHit(in.prs1)
      val rdy2 =
        if isLsu then true.B
        else
          val intWake = (in.prs2.asBits.bits(pb - 1, 0).asUInt === 0.U(pb)) | cdbHit(in.prs2)
          in.rdy2 | (if hasFpS2 then in.isFpSrc2.?(fpCdbHit(in.prs2), intWake) else intWake)
      packPayload(parameter, kind, in, rdy1, rdy2)

    // Enqueue count and capacity check (registered count avoids issue->dispatch comb loop).
    val enqCount = Wire(UInt(2))
    enqCount := 0.U(2)
    when(io.enqValid(0) | io.enqValid(1)) { enqCount := 1.U(2) }
    when(io.enqValid(0) & io.enqValid(1)) { enqCount := 2.U(2) }

    val enqCntExt = (0.B(cntB - 2) ## enqCount.asBits).asUInt
    val freeSlots = (depth.U(cntB) - count).asBits.bits(cntB - 1, 0).asUInt
    io.canEnq := freeSlots >= enqCntExt

    // Wakeups update the next payload, keeping issue selection independent of broadcasts.
    val slotWake1 = payload.map(_.prs1.map(tag => cdbHit(tag)).getOrElse(false.B))
    val slotWake2 = payload.map { entry =>
      entry.prs2.map { tag =>
        entry.isFpSrc2 match
          case Some(fpS2) => fpS2.?(fpCdbHit(tag), cdbHit(tag))
          case None       => cdbHit(tag)
      }.getOrElse(false.B)
    }
    def wakeSlot(dst: Int, src: Int)(using Block): Unit =
      payload(dst).rdy1.foreach(_ := payload(src).rdy1.get | slotWake1(src))
      payload(dst).rdy2.foreach(_ := payload(src).rdy2.get | slotWake2(src))

    val entryReady = Seq.tabulate(depth) { i =>
      validArr(i) & payload(i).rdy1.getOrElse(true.B) & payload(i).rdy2.getOrElse(true.B)
    }

    val selectItems = Seq.tabulate(depth) { i =>
      val eligible = entryReady(i) & (!io.inOrderOnly | (i == 0).B)
      (eligible, (i.U(idxB): Referable[UInt], payload(i): Referable[SlimIqPayload]))
    }
    val (selValid, (selIdxRaw, selSlim)) =
      pickFirst(selectItems) { (sel, l, r) =>
        (sel.?(l._1, r._1), muxSlimPayload(sel, l._2, r._2))
      }
    val selIdx = selValid.?(selIdxRaw, 0.U(idxB))

    io.issue.valid := selValid & !io.flush & !io.branchSquash
    io.issue.bits :<= unpackPayload(parameter, kind, selSlim)

    val doIssue = io.issue.valid & io.issue.ready
    val doEnq   = io.enqFire & !io.flush & !io.branchSquash

    // Compact up to 2 incoming enqueues with same-cycle CDB wakeup snooping.
    val enq0Snooped = snoopPack(io.enqBits(0))
    val enq1Snooped = snoopPack(io.enqBits(1))
    val pack0 = Wire(new SlimIqPayload(parameter, kind))
    pack0 :<= enq1Snooped
    when(io.enqValid(0)) { pack0 :<= enq0Snooped }
    val pack1 = enq1Snooped

    // Selective ROB-age squash mask (entries are strictly age-ordered; first squashed index is survCount).
    val squashAge = (io.squashRobPtr - io.robHead).asBits.bits(rpb - 1, 0).asUInt
    val squashed  = Seq.tabulate(depth) { i =>
      val entryAge = (payload(i).robPtr - io.robHead).asBits.bits(rpb - 1, 0).asUInt
      validArr(i) & (entryAge > squashAge)
    }
    val (hasSquash, firstSquashIdx) =
      pickFirst(Seq.tabulate(depth)(i => (squashed(i): Referable[Bool], i.U(cntB): Referable[UInt])))((s, l, r) => s.?(l, r))
    val survCount = hasSquash.?(firstSquashIdx, count)

    val baseCount = doIssue.?((count - 1.U(cntB)).asBits.bits(cntB - 1, 0).asUInt, count)
    val nextCount = doEnq.?((baseCount + enqCntExt).asBits.bits(cntB - 1, 0).asUInt, baseCount)

    when(io.flush) {
      count := 0.U(cntB)
      for i <- 0 until depth do validArr(i) := false.B
    }.otherwise {
      when(io.branchSquash) {
        count := survCount
        for i <- 0 until depth do
          val keep = i.U(cntB) < survCount
          validArr(i) := keep
          when(keep) { wakeSlot(i, i) }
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
                  wakeSlot(i, i + 1)
                else
                  validArr(i) := false.B
              }.otherwise {
                validArr(i) := iExt < baseCount
                when(validArr(i)) { wakeSlot(i, i) }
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
      val selRdy = orTreeBool((0 until depth).map[Referable[Bool]](i => (selIdx === i.U(idxB)) & entryReady(i)))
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

    val coverSnoopHit = doEnq & io.enqValid(0) & (
      if isStd then !io.enqBits(0).rdy2 & !io.enqBits(0).isFpSrc2 & cdbHit(io.enqBits(0).prs2)
      else !io.enqBits(0).rdy1 & cdbHit(io.enqBits(0).prs1)
    )
    DitDahA3Formal.cover(parameter) {
      val wokeHead = RegInit(false.B)
      val headWake =
        if isStd then !payload(0).rdy2.get & slotWake2(0)
        else !payload(0).rdy1.get & slotWake1(0) & payload(0).rdy2.getOrElse(true.B)
      wokeHead := !io.flush & !io.branchSquash & validArr(0) & headWake
      DitDahA3Formal.coverActive(count === depth.U(cntB), "cover_iq_full")
      DitDahA3Formal.coverActive(io.issue.valid & (selIdx > 0.U(idxB)), "cover_iq_ooo_issue")
      DitDahA3Formal.coverActive(coverSnoopHit, "cover_iq_dispatch_cdb_snoop")
      DitDahA3Formal.coverActive(wokeHead & io.issue.valid & (selIdx === 0.U(idxB)), "cover_iq_registered_wakeup")
      DitDahA3Formal.coverActive(io.branchSquash & (survCount < count), "cover_iq_branch_squash")
      DitDahA3Formal.coverActive(io.flush & (count > 0.U(cntB)), "cover_iq_flush")
    }

@generator
object DitDahA3IssueQueue
    extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3IssueQueueIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3IssueQueue"

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3IssueQueueIO]]
    DitDahA3IssueQueueImpl.architecture(parameter, io, "full")

@generator
object DitDahA3AluIssueQueue
    extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3IssueQueueIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3IssueQueueAlu"

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3IssueQueueIO]]
    DitDahA3IssueQueueImpl.architecture(parameter, io, "alu")

@generator
object DitDahA3BrIssueQueue
    extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3IssueQueueIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3IssueQueueBr"

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3IssueQueueIO]]
    DitDahA3IssueQueueImpl.architecture(parameter, io, "br", Some(parameter.brIqEntries))

@generator
object DitDahA3LsuIssueQueue
    extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3IssueQueueIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3IssueQueueLsu"

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3IssueQueueIO]]
    DitDahA3IssueQueueImpl.architecture(parameter, io, "lsu", Some(parameter.lsuIqEntries))

@generator
object DitDahA3StdIssueQueue
    extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3IssueQueueIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3IssueQueueStd"

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3IssueQueueIO]]
    DitDahA3IssueQueueImpl.architecture(parameter, io, "std", Some(math.min(16, parameter.sqEntries)))

@generator
object DitDahA3MduIssueQueue
    extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3IssueQueueIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3IssueQueueMdu"

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3IssueQueueIO]]
    DitDahA3IssueQueueImpl.architecture(parameter, io, "mdu")
