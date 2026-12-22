// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.Block

private class DitDahA3BtbEntry extends Bundle:
  val tag          = Aligned(UInt(16))
  val target       = Aligned(UInt(64))
  val branchOffset = Aligned(UInt(4))
  val isCond       = Aligned(Bool())
  val isCall       = Aligned(Bool())
  val isRet        = Aligned(Bool())
  val isIndirect   = Aligned(Bool())
  val insnLen2     = Aligned(Bool())

private class DitDahA3MicroBranch extends Bundle:
  val valid    = Aligned(Bool())
  val targetLo = Aligned(UInt(16))
  val far      = Aligned(Bool())
  val off3     = Aligned(UInt(3))
  val isCond   = Aligned(Bool())
  val isCall   = Aligned(Bool())
  val isRet    = Aligned(Bool())
  val insnLen2 = Aligned(Bool())
  val base     = Aligned(UInt(2))
  val chooser  = Aligned(UInt(2))

private class DitDahA3FastPrediction extends Bundle:
  val valid        = Aligned(Bool())
  val target       = Aligned(UInt(64))
  val branchOffset = Aligned(UInt(4))
  val isCond       = Aligned(Bool())
  val isCall       = Aligned(Bool())
  val isRet        = Aligned(Bool())
  val insnLen2     = Aligned(Bool())
  val taken        = Aligned(Bool())
  val priorNT      = Aligned(Bool())

private class DitDahA3ItbEntry extends Bundle:
  val valid  = Aligned(Bool())
  val tag    = Aligned(UInt(12))
  val target = Aligned(UInt(64))

private class DitDahA3LoopEntry extends Bundle:
  val valid    = Aligned(Bool())
  val tag      = Aligned(UInt(12))
  val tripCnt  = Aligned(UInt(10))
  val curIter  = Aligned(UInt(10))
  val conf     = Aligned(UInt(2))
  val specIter = Aligned(UInt(10))

class DitDahA3BpuIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock = Flipped(Clock())
  val reset = Flipped(Reset())

  val reqValid      = Flipped(Bool())
  val reqPc         = Flipped(UInt(64))
  val reqFire       = Aligned(Bool())
  val fastNextPc    = Aligned(UInt(64))
  val respValid     = Aligned(Bool())
  val resp          = Aligned(new DitDahA3FtqEntry(parameter))
  val overrideValid = Aligned(Bool())
  val overridePc    = Aligned(UInt(64))

  // Non-speculative commit-time table training.
  val updValid      = Flipped(Bool())
  val updPc         = Flipped(UInt(64))
  val updTaken      = Flipped(Bool())
  val updTarget     = Flipped(UInt(64))
  val updIsCond     = Flipped(Bool())
  val updIsCall     = Flipped(Bool())
  val updIsRet      = Flipped(Bool())
  val updInsnLen2   = Flipped(Bool())
  val updMispred    = Flipped(Bool())
  val updGhr        = Flipped(UInt(parameter.ghrBits))
  val updMeta       = Flipped(new DitDahA3BpuMeta)
  val updPredOffset = Flipped(UInt(4))
  val updPredTarget = Flipped(UInt(64))

  // Fast speculative GHR/RAS/loop recovery on branch misprediction.
  val brRestore         = Flipped(Bool())
  val brRestorePc       = Flipped(UInt(64))
  val brRestoreTaken    = Flipped(Bool())
  val brRestoreIsCond   = Flipped(Bool())
  val brRestoreIsCall   = Flipped(Bool())
  val brRestoreIsRet    = Flipped(Bool())
  val brRestoreInsnLen2 = Flipped(Bool())
  val brRestoreGhr      = Flipped(UInt(parameter.ghrBits))
  val brRestoreRasTos   = Flipped(UInt(parameter.rasIdxBits))
  val brRestoreRasCount = Flipped(UInt(parameter.rasIdxBits + 1))

  // Frontend redirect GHR/RAS/loop recovery.
  val feRestore         = Flipped(Bool())
  val feRestoreGhr      = Flipped(UInt(parameter.ghrBits))
  val feRestoreRasTos   = Flipped(UInt(parameter.rasIdxBits))
  val feRestoreRasCount = Flipped(UInt(parameter.rasIdxBits + 1))
  val flush             = Flipped(Bool())

@generator
object DitDahA3Bpu extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3BpuIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3Bpu"

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3BpuIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    require(
      parameter.btbEntries >= 4 && (parameter.btbEntries & (parameter.btbEntries - 1)) == 0,
      "btbEntries must be a power of two >= 4"
    )
    require(
      parameter.tageEntries >= 4 && (parameter.tageEntries & (parameter.tageEntries - 1)) == 0,
      "tageEntries must be a power of two >= 4"
    )

    val btbSets       = parameter.btbEntries / 2
    val btbSetBits    = parameter.btbIdxBits - 1
    val tageIdxB      = parameter.tageIdxBits
    val useDeepTage   = parameter.tageEntries >= 64
    val histLengths   = if useDeepTage then Seq(4, 8, 16, 28, 44, 68, 96, 128) else Seq(4, 12)
    val numTables     = histLengths.size
    val taggedEntries = if useDeepTage then 256 else math.max(4, parameter.tageEntries / numTables)
    val taggedIdxB    = Integer.numberOfTrailingZeros(taggedEntries)
    val tageTagBits   = if useDeepTage then 10 else 9
    val itbEntries    = math.max(4, math.min(64, parameter.btbEntries / 2))
    val itbIdxB       = Integer.numberOfTrailingZeros(itbEntries)
    val rasBits       = parameter.rasIdxBits
    val countBits     = rasBits + 1
    val capacity      = parameter.rasEntries.U(countBits)
    val useLoopPred   = parameter.tageEntries >= 64
    val useSC         = parameter.tageEntries >= 64
    val loopEntries   = 32

    val microEntries = if parameter.btbEntries >= 64 then 64 else 8
    val microIdxBits = Integer.numberOfTrailingZeros(microEntries)
    val uValid       = Reg(Vec(microEntries, Bool()))
    val uTags        = Reg(Vec(microEntries, UInt(16)))
    val uBtb         = Seq.fill(2)(Reg(Vec(microEntries, new DitDahA3MicroBranch)))
    val uFarHigh     = Seq.fill(2)(Reg(Vec(8, UInt(48))))
    val uVictim      = RegInit(0.U(microIdxBits))
    val uPhtRows     = if parameter.btbEntries >= 64 then 512 else 4
    val uPhtRowBits  = Integer.numberOfTrailingZeros(uPhtRows)
    val uPht         = Seq.fill(2)(Reg(Vec(uPhtRows, UInt(2))))
    val btbValid0    = Reg(Vec(btbSets, Bool()))
    val btbValid1    = Reg(Vec(btbSets, Bool()))
    val btbLru       = Reg(Vec(btbSets, Bool()))

    val bimodal    = Reg(Vec(parameter.tageEntries, UInt(2)))
    val banks      = 0 until 2
    val tables     = 0 until numTables
    val tageValid  = banks.map(_ => tables.map(_ => Reg(Vec(taggedEntries, Bool()))))
    val tageUseful = banks.map(_ => tables.map(_ => Reg(Vec(taggedEntries, UInt(2)))))
    val tageCtr    = banks.map(_ => tables.map(_ => Reg(Vec(taggedEntries, UInt(3)))))
    val useAltOnNa = Option.when(useDeepTage)(RegInit(8.U(4)))
    val uDecayCnt  = RegInit(0.U(11))
    val scOpt      = Option.when(useSC)(Reg(Vec(256, UInt(5))))
    val loopOpt    = Option.when(useLoopPred)(Reg(Vec(loopEntries, new DitDahA3LoopEntry)))

    // Compact indirect branch target buffer indexed by branch PC XOR folded GHR.
    val itb = Reg(Vec(itbEntries, new DitDahA3ItbEntry))

    val ras           = Reg(Vec(parameter.rasEntries, UInt(64)))
    val rasTos        = RegInit(0.U(rasBits))
    val rasValidCount = RegInit(0.U(countBits))
    val ghr           = RegInit(0.U(parameter.ghrBits))

    // Lookup and resolution share the same 16-byte block tag even for mid-line branches.
    def blockTag(pc: Referable[Bits])(using Block) =
      ((pc.bits(19, 4) ^ pc.bits(35, 20)) ^ (pc.bits(51, 36) ^ pc.bits(63, 52).pad(16))).asUInt

    def xorTree(parts: Seq[Referable[Bits]])(using Block): Referable[Bits] =
      if parts.size == 1 then parts.head
      else
        val (left, right) = parts.splitAt(parts.size / 2)
        xorTree(left) ^ xorTree(right)

    def orTree(parts: Seq[Referable[Bool]])(using Block): Referable[Bool] =
      if parts.isEmpty then false.B
      else if parts.size == 1 then parts.head
      else
        val (left, right) = parts.splitAt(parts.size / 2)
        orTree(left) | orTree(right)

    def foldBits(src: Referable[Bits], srcW: Int, dstW: Int)(using Block): Referable[Bits] =
      val chunks = (0 until srcW by dstW).map[Referable[Bits]] { lo =>
        val hi    = math.min(lo + dstW - 1, srcW - 1)
        val w     = hi - lo + 1
        val slice = if hi == lo then src.bit(lo).asBits else src.bits(hi, lo)
        if w == dstW then slice else (0.B(dstW - w) ## slice)
      }
      xorTree(chunks)

    final case class TageKey(idx: Referable[UInt], tag: Referable[Bits])

    def tageKeys(block: Referable[UInt], history: Referable[UInt])(using Block): Seq[TageKey] =
      val pcIdx = foldBits(block.asBits, 16, taggedIdxB)
      val pcTag = foldBits(block.asBits, 16, tageTagBits)
      histLengths.map { len =>
        val hist = history.asBits.bits(len - 1, 0)
        val idx  = pcIdx ^ foldBits(hist, len, taggedIdxB)
        val tag  = foldBits(hist, len, tageTagBits) ^ (foldBits(hist, len, tageTagBits - 1) ## 0.B(1))
        TageKey(idx.asUInt, pcTag ^ tag)
      }

    // The BTB supplies the halfword offset one cycle after the block lookup.
    def offsetTag(tag: Referable[Bits], off3: Referable[Bits])(using Block) =
      (tag ^ (off3 ## 0.B(tageTagBits - 3))).asUInt

    def bimodalIndex(pc: Referable[Bits], off3: Referable[Bits])(using Block) =
      (pc.bits(tageIdxB + 3, 4) ^ foldBits(off3, 3, tageIdxB)).asUInt

    def scIndex(pc: Referable[Bits], off3: Referable[Bits], history: Referable[UInt])(using Block) =
      (pc.bits(11, 4) ^ (0.B(5) ## off3) ^ history.asBits.bits(7, 0)).asUInt

    def itbKeys(bPc: Referable[Bits], ghrIdx: Referable[Bits], ghrTag: Referable[Bits])(using Block) =
      val pcLow  = bPc.bits(itbIdxB, 1)
      val pcMid  = bPc.bits(itbIdxB + 6, 7)
      val idx    = (pcLow ^ pcMid ^ ghrIdx).asUInt
      val tag    = (foldBits(bPc.bits(31, 1), 31, 12) ^ ghrTag).asUInt
      (idx, tag)

    def loopKeys(bPc: Referable[Bits])(using Block) =
      val idx = (bPc.bits(5, 1) ^ bPc.bits(10, 6)).asUInt
      val tag = (bPc.bits(17, 6) ^ bPc.bits(29, 18)).asUInt
      (idx, tag)

    def satStep(counter: Referable[UInt], up: Referable[Bool], width: Int)(using Block): Referable[UInt] =
      val cur    = Wire(UInt(width))
      cur       := counter
      val higher = (cur + 1.U(width)).asBits.bits(width - 1, 0).asUInt
      val lower  = (cur - 1.U(width)).asBits.bits(width - 1, 0).asUInt
      val inc    = (cur === ((1 << width) - 1).U(width)) ? (cur, higher)
      val dec    = (cur === 0.U(width)) ? (cur, lower)
      val out    = Wire(UInt(width))
      out       := up ? (inc, dec)
      out

    def linkAddress(pc: Referable[UInt], len2: Referable[Bool])(using Block) =
      (pc + (len2 ? (2.U(64), 4.U(64)))).asBits.bits(63, 0).asUInt

    def nextLine(pc: Referable[Bits])(using Block) =
      ((pc.bits(63, 4).asUInt + 1.U(60)).asBits.bits(59, 0) ## 0.B(4)).asUInt

    def postHistory(
      history: Referable[UInt], priorNT: Referable[Bool], cond: Referable[Bool], taken: Referable[Bool]
    )(using Block) =
      val afterNT = (history.asBits.bits(parameter.ghrBits - 2, 0) ## 0.B(1)).asUInt
      val base    = priorNT ? (afterNT, history)
      cond ? ((base.asBits.bits(parameter.ghrBits - 2, 0) ## taken.asBits).asUInt, base)

    // A combined return and call pops before pushing the new link.
    def postRas(
      top: Referable[UInt], count: Referable[UInt], push: Referable[Bool], pop: Referable[Bool]
    )(using Block) =
      val doPop     = pop & (count =/= 0.U(countBits))
      val popTos    = (top - 1.U(rasBits)).asBits.bits(rasBits - 1, 0).asUInt
      val popCount  = (count - 1.U(countBits)).asBits.bits(countBits - 1, 0).asUInt
      val baseTos   = doPop ? (popTos, top)
      val baseCount = doPop ? (popCount, count)
      val pushTos   = (baseTos + 1.U(rasBits)).asBits.bits(rasBits - 1, 0).asUInt
      val incCount  = (baseCount + 1.U(countBits)).asBits.bits(countBits - 1, 0).asUInt
      val pushCount = (baseCount === capacity) ? (capacity, incCount)
      (push.?(pushTos, baseTos), push.?(pushCount, baseCount))

    val restore   = io.brRestore
    val doFeRest  = io.feRestore & !restore & !io.flush
    val kill      = io.reset.asBool | io.flush | restore | io.feRestore
    val lookup    = io.reqValid & !kill
    val reqPc     = io.reqPc.asBits
    val reqTag    = blockTag(reqPc)
    val reqSet    = reqPc.bits(btbSetBits + 3, 4).asUInt
    val reqOff    = reqPc.bits(3, 0).asUInt
    def afterNT(history: Referable[UInt])(using Block) =
      (history.asBits.bits(parameter.ghrBits - 2, 0) ## 0.B(1)).asUInt

    val s0Keys = Seq(tageKeys(reqTag, ghr), tageKeys(reqTag, afterNT(ghr)))

    val s1Valid     = RegInit(false.B)
    val s1Pc        = Reg(UInt(64))
    val s1Tag       = Reg(UInt(16))
    val s1Ghr       = Reg(UInt(parameter.ghrBits))
    val s1RasTos    = Reg(UInt(rasBits))
    val s1RasCount  = Reg(UInt(countBits))
    val s1RasTarget = Reg(UInt(64))
    val s1UPred     = Reg(new DitDahA3FastPrediction)
    val s1TageIdx   = s0Keys.map(_.map { key =>
      val idx = Reg(UInt(taggedIdxB))
      idx := key.idx
      idx
    })
    val s1TageTag   = s0Keys.map(_.map { key =>
      val tag = Reg(Bits(tageTagBits))
      tag := key.tag
      tag
    })
    val s1ItbIdxFold = Reg(Bits(itbIdxB))
    val s1ItbTagFold = Reg(Bits(12))
    s1ItbIdxFold := foldBits(ghr.asBits, parameter.ghrBits, itbIdxB)
    s1ItbTagFold := foldBits(ghr.asBits, parameter.ghrBits, 12)
    val respValid = s1Valid & !kill
    val pc        = s1Pc.asBits
    val s1Set     = pc.bits(btbSetBits + 3, 4).asUInt
    val s1Off     = pc.bits(3, 0).asUInt

    // The first branch indexes via PC XOR GHR; the second uses the opposite bank of the same row.
    val uPhtIdx   = reqPc.bits(uPhtRowBits + 2, 2) ^ ghr.asBits.bits(uPhtRowBits, 0)
    val uPhtRow   = uPhtIdx.bits(uPhtRowBits - 1, 0).asUInt
    val uPhtBank  = uPhtIdx.bit(uPhtRowBits)
    val uPht0     = uPht(0)(uPhtRow).asBits.bit(1)
    val uPht1     = uPht(1)(uPhtRow).asBits.bit(1)
    val s1PhtIdx  = Reg(Bits(uPhtRowBits + 1))
    s1PhtIdx := uPhtIdx

    // Select both payloads in the match tree to avoid a second indexed read.
    def microRead(lo: Int, size: Int)(using Block):
      (Referable[Bool], Referable[DitDahA3MicroBranch], Referable[DitDahA3MicroBranch]) =
      if size == 1 then
        (uValid(lo) & (uTags(lo) === reqTag), uBtb(0)(lo), uBtb(1)(lo))
      else
        val (leftHit, l0, l1)  = microRead(lo, size / 2)
        val (rightHit, r0, r1) = microRead(lo + size / 2, size / 2)
        (leftHit | rightHit, leftHit.?(l0, r0), leftHit.?(l1, r1))

    val (uMatch, u0, u1) = microRead(0, microEntries)
    val uOff0     = (u0.off3.asBits ## 0.B(1)).asUInt
    val uOff1     = (u1.off3.asBits ## 0.B(1)).asUInt
    val uHit0     = uMatch & u0.valid & (uOff0 >= reqOff)
    val uHit1     = uMatch & u1.valid & (uOff1 >= reqOff)
    val uHit      = uHit0 | uHit1
    val uFirst1   = uHit1 & (!uHit0 | (uOff1 < uOff0))
    val uWay0Bank = uPhtBank ^ uFirst1
    def microDir(b: Referable[DitDahA3MicroBranch], global: Referable[Bool])(using Block) =
      !b.isCond | b.chooser.asBits.bit(1).?(global, b.base.asBits.bit(1))
    val uDir0    = microDir(u0, uWay0Bank.?(uPht1, uPht0))
    val uDir1    = microDir(u1, uWay0Bank.?(uPht0, uPht1))
    val uPriorNT = uHit0 & uHit1 & (uOff0 =/= uOff1) & uFirst1.?(!uDir1, !uDir0)
    val uPick1   = uFirst1 ^ uPriorNT
    val uEntry   = uPick1 ? (u1, u0)
    val uTaken   = uHit & uPick1.?(uDir1, uDir0)

    // Nearby targets reuse the fetch region. S1 checks the full address on a far-region alias.
    val uRegionIdx = reqTag.asBits.bits(2, 0).asUInt
    val uFar       = uPick1 ? (uFarHigh(1)(uRegionIdx), uFarHigh(0)(uRegionIdx))
    val uHigh      = uEntry.far ? (uFar.asBits, reqPc.bits(63, 16))
    val uBtbTarget = (uHigh ## uEntry.targetLo.asBits).asUInt

    // Defer physical pushes until confirmation and forward the pending link to a following return.
    val pendingPush = s1Valid & s1UPred.taken & s1UPred.isCall
    val pendingPc   = (pc.bits(63, 4) ## s1UPred.branchOffset.asBits).asUInt
    val fastRasTop  = pendingPush ? (linkAddress(pendingPc, s1UPred.insnLen2), ras(rasTos))
    val uRasHit     = uEntry.isRet & (rasValidCount =/= 0.U(countBits))
    val uTarget     = uRasHit ? (fastRasTop, uBtbTarget)
    val uNextLine   = nextLine(reqPc)
    val uGhr        = postHistory(ghr, uPriorNT, uHit & uEntry.isCond, uTaken)
    val (uTos, uCount) = postRas(rasTos, rasValidCount, uTaken & uEntry.isCall, uTaken & uEntry.isRet)
    io.fastNextPc := uTaken ? (uTarget, uNextLine)

    when(lookup) {
      s1Pc                 := io.reqPc
      s1Tag                := reqTag
      s1Ghr                := ghr
      s1RasTos             := rasTos
      s1RasCount           := rasValidCount
      s1RasTarget          := fastRasTop
      s1UPred.isCond       := uEntry.isCond
      s1UPred.isCall       := uEntry.isCall
      s1UPred.isRet        := uEntry.isRet
      s1UPred.insnLen2     := uEntry.insnLen2
      s1UPred.priorNT      := uPriorNT
      s1UPred.valid        := uHit
      s1UPred.taken        := uTaken
      s1UPred.target       := uHit ? (uTarget, uNextLine)
      s1UPred.branchOffset := uHit ? (uPick1.?(uOff1, uOff0), 0.U(4))
    }

    // Mask the physical read on a collision and return the new row at normal read latency.
    def readPayload(
      name: String, depth: Int, width: Int, useSram: Boolean,
      readIdx: Referable[UInt], writeIdx: Referable[UInt], data: Referable[UInt], writeEn: Referable[Bool]
    )(using Block): Referable[UInt] =
      val collision = writeEn & (readIdx === writeIdx)
      val readEn    = lookup & !collision
      val bypass    = RegInit(false.B)
      val forwarded = Reg(UInt(width))
      bypass := lookup & collision
      when(lookup & collision) { forwarded := data }
      val raw: Referable[UInt] =
        if useSram then
          StorageArray(name, depth, width, readIdx, writeIdx, data, writeEn, readEn, io.clock)
        else
          val rows = Reg(Vec(depth, UInt(width)))
          val out  = Reg(UInt(width))
          when(writeEn) { rows(writeIdx) := data }
          when(readEn) { out := rows(readIdx) }
          out
      bypass ? (forwarded, raw)

    // Training uses the prediction checkpoint and never consumes a payload read port.
    val train       = io.updValid & !io.reset.asBool
    val trainCond   = train & io.updIsCond
    val updPc       = io.updPc.asBits
    val updTag      = blockTag(updPc)
    val updSet      = updPc.bits(btbSetBits + 3, 4).asUInt
    val updOff3     = updPc.bits(3, 1)
    val updOff      = (updOff3 ## 0.B(1)).asUInt
    val meta        = io.updMeta
    val offsetMatch = meta.predBtbHit & (io.updPredOffset === updOff)
    val firstMatch  = meta.predBtbHit & meta.priorNT & (meta.firstOff === updOff3.asUInt)
    val writeWay1   = offsetMatch ? (meta.predWay, firstMatch.?(!meta.predWay, btbLru(updSet)))
    val updIsIndirect = !io.updIsCond & !io.updIsRet &
      (!io.updIsCall | (offsetMatch & (meta.predIsIndirect | (io.updPredTarget =/= io.updTarget))))
    val (uItbIdx, uItbTag) = itbKeys(
      updPc, foldBits(io.updGhr.asBits, parameter.ghrBits, itbIdxB), foldBits(io.updGhr.asBits, parameter.ghrBits, 12)
    )

    val btbData = (updTag.asBits ## io.updTarget.asBits ## updOff3 ## io.updIsCond.asBits ##
      updIsIndirect.asBits ## io.updIsCall.asBits ## io.updIsRet.asBits ## io.updInsnLen2.asBits).asUInt

    def readWay(way: Int, write: Referable[Bool])(using Block) =
      val raw = readPayload(
        s"bpuBtb_w$way", btbSets, 88, parameter.btbEntries >= 64, reqSet, updSet, btbData, train & write
      ).asBits
      val entry = Wire(new DitDahA3BtbEntry)
      entry.tag          := raw.bits(87, 72).asUInt
      entry.target       := raw.bits(71, 8).asUInt
      entry.branchOffset := (raw.bits(7, 5) ## 0.B(1)).asUInt
      entry.isCond       := raw.bit(4)
      entry.isIndirect   := raw.bit(3)
      entry.isCall       := raw.bit(2)
      entry.isRet        := raw.bit(1)
      entry.insnLen2     := raw.bit(0)
      entry

    val e0 = readWay(0, !writeWay1)
    val e1 = readWay(1, writeWay1)

    // The frontend supplies the pre-branch GHR, including any earlier fall-through.
    val updBaseIdx = bimodalIndex(updPc, updOff3)
    val updBase    = bimodal(updBaseIdx)
    val updSecond  = offsetMatch & meta.priorNT
    val predCond   = offsetMatch & meta.predIsCond
    val provider   = firstMatch ? (meta.firstProvId, predCond.?(meta.provId, 0.U(4)))
    val predWeak   = firstMatch ? (meta.firstProvWeak, meta.provIsWeak)
    val predAlt    = firstMatch ? (meta.firstAltPred, meta.altPred)
    val diffAlt    = firstMatch.?(meta.firstProvPred, meta.provPred) ^ predAlt
    val initCtr    = io.updTaken ? (4.U(3), 3.U(3))
    // Walking 1-row scrubber: decays one row per table per step while preserving the 1/2048 rate.
    require(taggedIdxB <= 11, s"uDecayCnt scrubber requires taggedIdxB <= 11, got $taggedIdxB")
    val decayScrub = taggedIdxB > 0 && taggedIdxB < 11
    val (doDecay, decayRow): (Referable[Bool], Referable[UInt]) =
      if decayScrub then
        val decaySubBits = 11 - taggedIdxB
        val rowSel  = uDecayCnt.asBits.bits(10, decaySubBits).asUInt
        val rowStep = uDecayCnt.asBits.bits(decaySubBits - 1, 0).asUInt === ((1 << decaySubBits) - 1).U(decaySubBits)
        (trainCond & rowStep, rowSel)
      else if taggedIdxB == 11 then
        (trainCond, uDecayCnt)
      else
        (trainCond & (uDecayCnt === 2047.U(11)), 0.U(1))
    val updKeys    = tageKeys(updTag, io.updGhr)
    val updIdx     = updKeys.map(_.idx)
    val updCtr     = tables.map(i => updSecond.?(tageCtr(1)(i)(updIdx(i)), tageCtr(0)(i)(updIdx(i))))
    val isProvider = tables.map[Referable[Bool]](i => provider === (i + 1).U(4))
    val liveTagged = orTree(tables.map(i => isProvider(i) & updCtr(i).asBits.bit(2)))
    val livePred   = (provider === 0.U(4)).?(updBase.asBits.bit(1), liveTagged)
    val provWrong  = livePred ^ io.updTaken
    val longer     = tables.map[Referable[Bool]](i => provider < (i + 1).U(4))
    val eligible   = tables.map[Referable[Bool]] { i =>
      val idx    = updIdx(i)
      val valid  = updSecond ? (tageValid(1)(i)(idx), tageValid(0)(i)(idx))
      val useful = updSecond ? (tageUseful(1)(i)(idx), tageUseful(0)(i)(idx))
      longer(i) & (!valid | (useful === 0.U(2)))
    }
    val anyFree    = orTree(eligible)
    val wantAlloc  = trainCond & provWrong
    val allocate   = tables.map[Referable[Bool]] { i =>
      val shorterFree = orTree(eligible.take(i))
      wantAlloc & eligible(i) & !shorterFree
    }

    // Latch the TAGE array write command; the arrays update one cycle after the decision.
    val t1bDoDecay   = RegInit(false.B)
    val t1bDecayRow  = RegInit(0.U(math.max(1, taggedIdxB)))
    val t1bSecond    = RegInit(false.B)
    val t1bTaken     = RegInit(false.B)
    val t1bDiffAlt   = RegInit(false.B)
    val t1bProvWrong = RegInit(false.B)
    val t1bInitCtr   = RegInit(3.U(3))
    val t1bIdx       = tables.map(_ => RegInit(0.U(math.max(1, taggedIdxB))))
    val t1bTagOff    = tables.map(_ => RegInit(0.U(tageTagBits)))
    val t1bAlloc     = tables.map(_ => RegInit(false.B))
    val t1bUpdate    = tables.map(_ => RegInit(false.B))
    val t1bDecUseful = tables.map(_ => RegInit(false.B))
    t1bDecayRow := decayRow
    t1bSecond   := updSecond
    t1bTaken    := io.updTaken
    t1bDiffAlt  := diffAlt
    t1bProvWrong := provWrong
    t1bInitCtr  := initCtr
    for i <- tables do
      t1bIdx(i)    := updIdx(i)
      t1bTagOff(i) := offsetTag(updKeys(i).tag, updOff3)
    when(io.reset.asBool) {
      t1bDoDecay := false.B
      for i <- tables do
        t1bAlloc(i)     := false.B
        t1bUpdate(i)    := false.B
        t1bDecUseful(i) := false.B
    }.otherwise {
      t1bDoDecay := doDecay
      for i <- tables do
        t1bAlloc(i)     := allocate(i)
        t1bUpdate(i)    := trainCond & isProvider(i)
        t1bDecUseful(i) := wantAlloc & longer(i) & !anyFree
    }

    // Independent tag banks let each history read and allocate without a masked write.
    val tageData = banks.map { slot =>
      val selected = if slot == 0 then !t1bSecond else t1bSecond
      tables.map { i =>
        val idx    = t1bIdx(i)
        val valid  = tageValid(slot)(i)
        val useful = tageUseful(slot)(i)
        val ctr    = tageCtr(slot)(i)
        val alloc     = selected & t1bAlloc(i)
        val update    = selected & t1bUpdate(i)
        val decUseful = selected & t1bDecUseful(i)
        when(io.reset.asBool) {
          for row <- 0 until taggedEntries do
            valid(row)  := false.B
            useful(row) := 0.U(2)
        }.otherwise {
          for row <- 0 until taggedEntries do
            val hitRow = idx === row.U(taggedIdxB)
            val decayCond = if taggedIdxB > 0 then (t1bDoDecay & (t1bDecayRow === row.U(taggedIdxB))) else t1bDoDecay
            when(alloc & hitRow) {
              valid(row)  := true.B
              useful(row) := 0.U(2)
              ctr(row)    := t1bInitCtr
            }.otherwise {
              when(update & hitRow) {
                ctr(row) := satStep(ctr(row), t1bTaken, 3)
              }
              when(decUseful & hitRow) {
                useful(row) := satStep(useful(row), false.B, 2)
              }.otherwise {
                when(update & t1bDiffAlt & hitRow) {
                  useful(row) := satStep(useful(row), !t1bProvWrong, 2)
                }.otherwise {
                  when(decayCond) {
                    useful(row) := (0.B(1) ## useful(row).asBits.bit(1).asBits).asUInt
                  }
                }
              }
            }
        }
        readPayload(
          s"bpuTage_t${slot * numTables + i}", taggedEntries, tageTagBits, useDeepTage,
          s0Keys(slot)(i).idx, idx, t1bTagOff(i), alloc
        )
      }
    }

    val hit0   = respValid & btbValid0(s1Set) & (e0.tag === s1Tag) & (e0.branchOffset >= s1Off)
    val hit1   = respValid & btbValid1(s1Set) & (e1.tag === s1Tag) & (e1.branchOffset >= s1Off)
    val btbHit = hit0 | hit1
    val way1Earlier = e1.branchOffset < e0.branchOffset
    val firstWay1   = hit1 & (!hit0 | way1Earlier)
    val twoBranches = hit0 & hit1 & (e0.branchOffset =/= e1.branchOffset)
    val condPair    = twoBranches & e0.isCond & e1.isCond
    val off0        = e0.branchOffset.asBits.bits(3, 1)
    val off1        = e1.branchOffset.asBits.bits(3, 1)
    val firstOff    = firstWay1 ? (off1, off0)
    val base0       = bimodal(bimodalIndex(pc, off0))
    val base1       = bimodal(bimodalIndex(pc, off1))
    val firstBase   = firstWay1 ? (base1, base0)

    final case class Direction(
      hits: Seq[Referable[Bool]], id: Referable[UInt], pred: Referable[Bool], alt: Referable[Bool],
      provIsWeak: Referable[Bool], selectAlt: Referable[Bool], tage: Referable[Bool], corrected: Referable[Bool]
    )

    final case class Providers(
      hit: Referable[Bool], pair: Referable[Bool], id: Referable[UInt], ctr: Referable[UInt], alt: Referable[Bool]
    )

    def predict(slot: Int, off: Referable[Bits], base: Referable[UInt], history: Referable[UInt])(using Block) =
      val hits = tables.map[Referable[Bool]] { i =>
        val idx = s1TageIdx(slot)(i)
        tageValid(slot)(i)(idx) & (tageData(slot)(i) === offsetTag(s1TageTag(slot)(i), off))
      }

      // Merge the two longest hits from each half. Bimodal fills any missing prediction at the root.
      def providers(lo: Int, size: Int)(using Block): Providers =
        if size == 1 then
          Providers(hits(lo), false.B, (lo + 1).U(4), tageCtr(slot)(lo)(s1TageIdx(slot)(lo)), false.B)
        else
          val short = providers(lo, size / 2)
          val long  = providers(lo + size / 2, size / 2)
          val pair  = long.pair | short.pair | (long.hit & short.hit)
          val alt   = long.pair ? (long.alt, long.hit.?(short.ctr.asBits.bit(2), short.alt))
          Providers(long.hit | short.hit, pair, long.hit.?(long.id, short.id), long.hit.?(long.ctr, short.ctr), alt)

      val best = providers(0, numTables)
      val id   = best.hit ? (best.id, 0.U(4))
      val ctr  = best.ctr
      val pred = best.hit ? (ctr.asBits.bit(2), base.asBits.bit(1))
      val alt  = best.pair ? (best.alt, base.asBits.bit(1))
      val provIsWeak = best.hit & ((ctr === 3.U(3)) | (ctr === 4.U(3)))
      val useAlt = useAltOnNa.map[Referable[Bool]](bias => provIsWeak & bias.asBits.bit(3)).getOrElse(false.B)
      val tage = useAlt ? (alt, pred)
      val corrected = scOpt.map[Referable[Bool]] { table =>
        val sc      = table(scIndex(pc, off, history))
        val scTaken = sc >= 25.U(5)
        val scStrong  = scTaken | (sc <= 6.U(5))
        val lowConf = (!best.hit).?(
          base.asBits.bit(1) ^ base.asBits.bit(0), ctr.asBits.bit(2) ^ ctr.asBits.bit(1)
        )
        (lowConf & scStrong).?(scTaken, tage)
      }.getOrElse(tage)
      Direction(hits, id, pred, alt, provIsWeak, useAlt, tage, corrected)

    val first  = predict(0, firstOff, firstBase, s1Ghr)
    val second = predict(1, firstWay1.?(off0, off1), firstWay1.?(base0, base1), afterNT(s1Ghr))

    def evalItb(off: Referable[UInt])(using Block) =
      val bPc        = pc.bits(63, 4) ## off.asBits
      val (idx, tag) = itbKeys(bPc, s1ItbIdxFold, s1ItbTagFold)
      val entry      = itb(idx)
      (entry.valid & (entry.tag === tag), entry.target)

    def evalLoop(off: Referable[UInt])(using Block): (Referable[Bool], Referable[Bool], Referable[UInt]) =
      loopOpt match
        case Some(loopTbl) =>
          val bPc        = pc.bits(63, 4) ## off.asBits
          val (idx, tag) = loopKeys(bPc)
          val le         = loopTbl(idx)
          val lHit       = le.valid & (le.tag === tag) & (le.conf === 3.U(2)) & (le.tripCnt =/= 0.U(10))
          val lExit      = le.specIter === le.tripCnt
          (lHit, lExit, idx)
        case None =>
          (false.B, false.B, 0.U(5))

    val (loopHit0, loopExit0, loopIdx0) = evalLoop(e0.branchOffset)
    val (loopHit1, loopExit1, loopIdx1) = evalLoop(e1.branchOffset)
    val condTaken0 = loopHit0 ? (!loopExit0, (condPair & way1Earlier).?(second.corrected, first.corrected))
    val condTaken1 = loopHit1 ? (!loopExit1, (condPair & !way1Earlier).?(second.corrected, first.corrected))
    val (itbMatch0, itbTgt0) = evalItb(e0.branchOffset)
    val (itbMatch1, itbTgt1) = evalItb(e1.branchOffset)

    val w0Taken = hit0 & (!e0.isCond | condTaken0)
    val w1Taken = hit1 & (!e1.isCond | condTaken1)
    val taken   = w0Taken | w1Taken
    val priorNT = twoBranches & way1Earlier.?(!w1Taken, !w0Taken)

    // Keep the later offset for history recovery even when both conditionals fall through.
    val pickWay1 = taken ? (
      w1Taken & (!w0Taken | way1Earlier),
      condPair ? (!way1Earlier, firstWay1)
    )
    val branch = Wire(new DitDahA3BtbEntry)
    branch :<= pickWay1 ? (e1, e0)

    val rasHit    = branch.isRet & (s1RasCount =/= 0.U(countBits))
    val itbMatch  = pickWay1 ? (itbMatch1, itbMatch0)
    val itbTarget = pickWay1 ? (itbTgt1, itbTgt0)
    val itbHit    = !rasHit & branch.isIndirect & itbMatch
    val target    = rasHit ? (s1RasTarget, itbHit ? (itbTarget, branch.target))
    val lineNext  = nextLine(pc)
    val predOff   = btbHit ? (branch.branchOffset, 0.U(4))
    val predTgt   = btbHit ? (target, lineNext)
    val condHit   = btbHit & branch.isCond

    io.respValid            := respValid
    io.resp.startPc         := s1Pc
    io.resp.predTaken       := taken
    io.resp.predTarget      := predTgt
    io.resp.predOffset      := predOff
    io.resp.predGhr         := s1Ghr
    io.resp.predRasTos      := s1RasTos
    io.resp.predRasCount    := s1RasCount
    io.resp.meta.predBtbHit     := btbHit
    io.resp.meta.predWay        := pickWay1
    io.resp.meta.predIsIndirect := btbHit & branch.isIndirect
    io.resp.meta.predIsCond     := condHit
    io.resp.meta.priorNT        := priorNT
    io.resp.meta.provId         := condHit ? (priorNT.?(second.id, first.id), 0.U(4))
    io.resp.meta.provPred       := condHit & priorNT.?(second.pred, first.pred)
    io.resp.meta.altPred        := condHit & priorNT.?(second.alt, first.alt)
    io.resp.meta.provIsWeak     := condHit & priorNT.?(second.provIsWeak, first.provIsWeak)
    io.resp.meta.firstOff       := firstOff.asUInt
    io.resp.meta.firstProvId    := first.id
    io.resp.meta.firstProvPred  := first.pred
    io.resp.meta.firstAltPred   := first.alt
    io.resp.meta.firstProvWeak  := first.provIsWeak

    // State-only mismatches also require replay of the younger history-indexed lookup.
    val typeMismatch = btbHit & ((branch.isCond ^ s1UPred.isCond) | (priorNT ^ s1UPred.priorNT) |
      (branch.isCall ^ s1UPred.isCall) | (branch.isRet ^ s1UPred.isRet) | (branch.insnLen2 ^ s1UPred.insnLen2))
    val overrideValid = respValid & ((btbHit ^ s1UPred.valid) | (taken ^ s1UPred.taken) |
      (predTgt =/= s1UPred.target) | (predOff =/= s1UPred.branchOffset) | typeMismatch)
    val reqFire = lookup & !overrideValid
    io.overrideValid := overrideValid
    io.overridePc    := taken ? (predTgt, lineNext)
    io.reqFire       := reqFire
    s1Valid          := reqFire

    val speculate   = respValid & btbHit
    val push        = taken & branch.isCall
    val pop         = taken & branch.isRet
    val branchPc    = (pc.bits(63, 4) ## branch.branchOffset.asBits).asUInt
    val postGhr     = postHistory(s1Ghr, priorNT, condHit, taken)
    val (postTos, postCount) = postRas(s1RasTos, s1RasCount, push, pop)
    val savedCount  = (io.brRestoreRasCount > capacity) ? (capacity, io.brRestoreRasCount)
    val feClamped   = (io.feRestoreRasCount > capacity) ? (capacity, io.feRestoreRasCount)
    val (restTos, restCount) = postRas(io.brRestoreRasTos, savedCount, io.brRestoreIsCall, io.brRestoreIsRet)

    when(io.flush) {
      ghr           := 0.U(parameter.ghrBits)
      rasTos        := 0.U(rasBits)
      rasValidCount := 0.U(countBits)
    }.otherwise {
      when(restore) {
        ghr           := postHistory(io.brRestoreGhr, false.B, io.brRestoreIsCond, io.brRestoreTaken)
        rasTos        := restTos
        rasValidCount := restCount
        when(io.brRestoreIsCall) {
          ras(restTos) := linkAddress(io.brRestorePc, io.brRestoreInsnLen2)
        }
      }.otherwise {
        when(push) { ras(postTos) := linkAddress(branchPc, branch.insnLen2) }
        when(doFeRest) {
          ghr           := io.feRestoreGhr
          rasTos        := io.feRestoreRasTos
          rasValidCount := feClamped
        }.otherwise {
          when(overrideValid) {
            ghr           := postGhr
            rasTos        := postTos
            rasValidCount := postCount
          }.otherwise {
            when(reqFire) {
              ghr           := uGhr
              rasTos        := uTos
              rasValidCount := uCount
            }
          }
        }
      }
    }

    // Recheck residency after the previous response's fill or eviction.
    def microLookup(lo: Int, size: Int)(using Block): (Referable[Bool], Referable[UInt]) =
      if size == 1 then
        (uValid(lo) & (uTags(lo) === s1Tag), lo.U(microIdxBits))
      else
        val (leftHit, left)   = microLookup(lo, size / 2)
        val (rightHit, right) = microLookup(lo + size / 2, size / 2)
        (leftHit | rightHit, leftHit.?(left, right))

    val (uPresent, uIndex) = microLookup(0, microEntries)
    val fillIdx = uPresent ? (uIndex, uVictim)
    when(io.reset.asBool) {
      for i <- 0 until microEntries do uValid(i) := false.B
    }.otherwise {
      when(respValid & uPresent & !btbHit & s1UPred.valid) { uValid(uIndex) := false.B }
      when(btbHit) {
        uValid(fillIdx) := true.B
        uTags(fillIdx)  := s1Tag
        when(!uPresent) {
          uVictim := (uVictim + 1.U(microIdxBits)).asBits.bits(microIdxBits - 1, 0).asUInt
        }
      }
    }

    // A reached earlier branch contributes a zero even when the selected branch is unconditional.
    val s1PhtRow  = s1PhtIdx.bits(uPhtRowBits - 1, 0).asUInt
    val s1PhtBank = s1PhtIdx.bit(uPhtRowBits)
    val s1PhtCtr  = uPht.map(_(s1PhtRow))
    for bank <- banks do
      val later   = if bank == 0 then s1PhtBank else !s1PhtBank
      val reached = later ? (priorNT & condHit, priorNT | condHit)
      val dir     = taken & (later === priorNT)
      when(io.reset.asBool) {
        for row <- 0 until uPhtRows do uPht(bank)(row) := 1.U(2)
      }.otherwise {
        for row <- 0 until uPhtRows do
          when(reached & (s1PhtRow === row.U(uPhtRowBits))) {
            uPht(bank)(row) := satStep(uPht(bank)(row), dir, 2)
          }
      }

    def trainMicro(way: Int, src: Referable[DitDahA3BtbEntry], valid: Referable[Bool],
                   hit: Referable[Bool], selected: Referable[Bool])(using Block): Unit =
      val off3      = src.branchOffset.asBits.bits(3, 1).asUInt
      val reached   = hit & src.isCond & (selected | priorNT)
      val dir       = selected & taken
      val bank      = s1PhtBank ^ (selected & priorNT)
      val globalDir = bank ? (s1PhtCtr(1).asBits.bit(1), s1PhtCtr(0).asBits.bit(1))
      val tgt       = (selected & itbHit).?(itbTarget, src.target).asBits
      val far       = tgt.bits(63, 16) =/= pc.bits(63, 16)
      val install   = valid & (src.tag === s1Tag)
      when(btbHit) {
        when(install & far) { uFarHigh(way)(s1Tag.asBits.bits(2, 0).asUInt) := tgt.bits(63, 16).asUInt }
        for row <- 0 until microEntries do
          val b    = uBtb(way)(row)
          val same = uPresent & b.valid & (b.off3 === off3) & (b.isCond === src.isCond)
          when(fillIdx === row.U(microIdxBits)) {
            b.valid    := install
            b.targetLo := tgt.bits(15, 0).asUInt
            b.far      := far
            b.off3     := off3
            b.isCond   := src.isCond
            b.isCall   := src.isCall
            b.isRet    := src.isRet
            b.insnLen2 := src.insnLen2
            when(!same) {
              b.base    := (reached & dir).?(2.U(2), 1.U(2))
              b.chooser := 1.U(2)
            }.otherwise {
              when(reached) {
                b.base := satStep(b.base, dir, 2)
                when(globalDir ^ b.base.asBits.bit(1)) {
                  b.chooser := satStep(b.chooser, globalDir === dir, 2)
                }
              }
            }
          }
      }
    trainMicro(0, e0, btbValid0(s1Set), hit0, !pickWay1)
    trainMicro(1, e1, btbValid1(s1Set), hit1, pickWay1)

    when(io.reset.asBool) {
      for i <- 0 until btbSets do
        btbValid0(i) := false.B
        btbValid1(i) := false.B
        btbLru(i)    := false.B
      for i <- 0 until parameter.tageEntries do
        bimodal(i) := 1.U(2)
      scOpt.foreach { table =>
        for i <- 0 until 256 do table(i) := 16.U(5)
      }
      for i <- 0 until itbEntries do
        itb(i).valid := false.B
      loopOpt.foreach { loopTbl =>
        for i <- 0 until loopEntries do
          loopTbl(i).valid    := false.B
          loopTbl(i).tag      := 0.U(12)
          loopTbl(i).tripCnt  := 0.U(10)
          loopTbl(i).curIter  := 0.U(10)
          loopTbl(i).conf     := 0.U(2)
          loopTbl(i).specIter := 0.U(10)
      }
    }.otherwise {
      when(io.updValid) {
        btbLru(updSet) := !writeWay1
        when(writeWay1) {
          btbValid1(updSet) := true.B
        }.otherwise {
          btbValid0(updSet) := true.B
        }

        when(updIsIndirect) {
          itb(uItbIdx).valid  := true.B
          itb(uItbIdx).tag    := uItbTag
          itb(uItbIdx).target := io.updTarget
        }

        when(io.updIsCond) {
          uDecayCnt := (uDecayCnt + 1.U(11)).asBits.bits(10, 0).asUInt

          useAltOnNa.foreach { bias =>
            when((provider =/= 0.U(4)) & predWeak & diffAlt) {
              bias := satStep(bias, predAlt === io.updTaken, 4)
            }
          }
          scOpt.foreach { table =>
            val idx = scIndex(updPc, updPc.bits(3, 1), io.updGhr)
            for row <- 0 until 256 do
              when(idx === row.U(8)) { table(row) := satStep(table(row), io.updTaken, 5) }
          }

          when(provider === 0.U(4)) {
            for row <- 0 until parameter.tageEntries do
              when(updBaseIdx === row.U(tageIdxB)) { bimodal(row) := satStep(bimodal(row), io.updTaken, 2) }
          }
        }
      }

      // Recover speculative iterations from the latest committed loop state.
      loopOpt.foreach { loopTbl =>
        val (uLoopIdx, uLoopTag) = loopKeys(updPc)
        val loopResync           = io.flush | restore | doFeRest
        val w0SpecLoop           = speculate & hit0 & e0.isCond & loopHit0 & (!w1Taken | (e0.branchOffset < e1.branchOffset))
        val w1SpecLoop           = speculate & hit1 & e1.isCond & loopHit1 & (!w0Taken | (e1.branchOffset < e0.branchOffset))

        for i <- 0 until loopEntries do
          val le       = loopTbl(i)
          val uHitI    = io.updValid & io.updIsCond & (uLoopIdx === i.U(5))
          val curMatch = le.valid & (le.tag === uLoopTag)
          val canAlloc = io.updTaken & (!le.valid | (le.conf === 0.U(2)) | io.updMispred)
          val iterMax  = le.curIter === 1023.U(10)
          val iterInc  = (le.curIter + 1.U(10)).asBits.bits(9, 0).asUInt
          val tripHit  = (le.curIter === le.tripCnt) & (le.curIter =/= 0.U(10))
          val overTrip = (le.conf === 3.U(2)) & (le.tripCnt =/= 0.U(10)) & (le.curIter >= le.tripCnt)

          val nextCurIter = Wire(UInt(10))
          val nextConf    = Wire(UInt(2))
          nextCurIter := le.curIter
          nextConf    := le.conf

          when(uHitI) {
            when(curMatch) {
              when(io.updTaken) {
                when(iterMax) {
                  le.curIter  := 0.U(10)
                  le.tripCnt  := 0.U(10)
                  le.conf     := 0.U(2)
                  nextCurIter := 0.U(10)
                  nextConf    := 0.U(2)
                }.otherwise {
                  le.curIter  := iterInc
                  nextCurIter := iterInc
                  when(overTrip) {
                    le.conf  := 0.U(2)
                    nextConf := 0.U(2)
                  }
                }
              }.otherwise {
                le.curIter  := 0.U(10)
                nextCurIter := 0.U(10)
                when(tripHit) {
                  val cUp = satStep(le.conf, true.B, 2)
                  le.conf  := cUp
                  nextConf := cUp
                }.otherwise {
                  val cInit = (le.curIter =/= 0.U(10)) ? (1.U(2), 0.U(2))
                  le.tripCnt := le.curIter
                  le.conf    := cInit
                  nextConf   := cInit
                }
              }
            }.otherwise {
              when(canAlloc) {
                le.valid    := true.B
                le.tag      := uLoopTag
                le.tripCnt  := 0.U(10)
                le.curIter  := 1.U(10)
                le.conf     := 0.U(2)
                nextCurIter := 1.U(10)
                nextConf    := 0.U(2)
              }.otherwise {
                when(io.updMispred & le.valid) {
                  val cDn = satStep(le.conf, false.B, 2)
                  le.conf  := cDn
                  nextConf := cDn
                }
              }
            }
          }

          val gradConf3  = uHitI & curMatch & !io.updTaken & (le.conf === 2.U(2)) & (nextConf === 3.U(2))
          val syncSpec   = loopResync | (uHitI & ((nextConf < 3.U(2)) | gradConf3))
          val specInc    = (le.specIter === 1023.U(10)) ? (0.U(10), (le.specIter + 1.U(10)).asBits.bits(9, 0).asUInt)
          val hitW0      = w0SpecLoop & (loopIdx0 === i.U(5))
          val hitW1      = w1SpecLoop & (loopIdx1 === i.U(5))

          when(syncSpec) {
            le.specIter := nextCurIter
          }.otherwise {
            when(hitW0) {
              le.specIter := loopExit0 ? (0.U(10), specInc)
            }.otherwise {
              when(hitW1) {
                le.specIter := loopExit1 ? (0.U(10), specInc)
              }
            }
          }
      }
    }

    DitDahA3Formal.assume(parameter):
      DitDahA3Formal.assumeActive(!io.reqValid | !reqPc.bit(0), "aligned_fetch_pc")
      DitDahA3Formal.assumeActive(!io.updValid | !updPc.bit(0), "aligned_branch_pc")
      DitDahA3Formal.assumeActive(!io.brRestore | !io.brRestorePc.asBits.bit(0), "aligned_restore_pc")

    DitDahA3Formal.safety(parameter):
      val wasFlush      = RegInit(false.B)
      val wasRestore    = RegInit(false.B)
      val expectedGhr   = Reg(UInt(parameter.ghrBits))
      val expectedCount = Reg(UInt(countBits))
      val replayGhr     = (io.brRestoreGhr.asBits.bits(parameter.ghrBits - 2, 0) ## io.brRestoreTaken.asBits).asUInt
      val savedPop      = io.brRestoreIsRet & (savedCount =/= 0.U(countBits))
      wasFlush      := io.flush
      wasRestore    := restore & !io.flush
      expectedGhr   := io.brRestoreIsCond ? (replayGhr, io.brRestoreGhr)
      expectedCount := savedCount
      when(io.brRestoreIsCall & !savedPop & (savedCount < capacity)) {
        expectedCount := (savedCount + 1.U(countBits)).asBits.bits(countBits - 1, 0).asUInt
      }
      when(!io.brRestoreIsCall & savedPop) {
        expectedCount := (savedCount - 1.U(countBits)).asBits.bits(countBits - 1, 0).asUInt
      }

      DitDahA3Formal.assertActive(rasValidCount <= capacity, "ras_count_in_range")
      DitDahA3Formal.assertActive(
        !respValid | ((io.resp.meta.provId <= numTables.U(4)) &
          (!priorNT | (io.resp.meta.firstProvId <= numTables.U(4)))), "provider_in_range"
      )
      DitDahA3Formal.assertActive(
        !wasFlush | ((ghr === 0.U(parameter.ghrBits)) & (rasTos === 0.U(rasBits)) &
          (rasValidCount === 0.U(countBits))), "flush_clears_history_and_ras"
      )
      DitDahA3Formal.assertActive(
        !wasRestore | ((rasValidCount === expectedCount) & (rasValidCount <= capacity)), "mispred_restore_count"
      )
      DitDahA3Formal.assertActive(!wasRestore | (ghr === expectedGhr), "mispred_restore_ghr")

      val wasOverride = RegInit(false.B)
      val overrideGhr = Reg(UInt(parameter.ghrBits))
      val overrideTos = Reg(UInt(rasBits))
      val overrideCnt = Reg(UInt(countBits))
      wasOverride := overrideValid
      overrideGhr := postGhr
      overrideTos := postTos
      overrideCnt := postCount
      DitDahA3Formal.assertActive(
        !wasOverride | (!s1Valid & (ghr === overrideGhr) & (rasTos === overrideTos) &
          (rasValidCount === overrideCnt)), "override_recovers_history_and_ras"
      )
      DitDahA3Formal.assertActive(
        !respValid | overrideValid | ((ghr === postGhr) & (rasTos === postTos) &
          (rasValidCount === postCount)), "confirmed_fast_state"
      )
      DitDahA3Formal.assertActive(!kill | (!io.respValid & !io.reqFire), "redirect_cancels_predictions")
      val wasFeRest = RegInit(false.B)
      val feGhr     = Reg(UInt(parameter.ghrBits))
      wasFeRest := doFeRest
      feGhr     := io.feRestoreGhr
      DitDahA3Formal.assertActive(!wasFeRest | (ghr === feGhr), "frontend_restore_ghr")

      val wasPair     = RegInit(false.B)
      val pairGhr     = Reg(UInt(parameter.ghrBits))
      val firstTaken  = way1Earlier ? (w1Taken, w0Taken)
      val laterOffset = way1Earlier ? (e0.branchOffset, e1.branchOffset)
      wasPair := condPair & !firstTaken
      pairGhr := (s1Ghr.asBits.bits(parameter.ghrBits - 3, 0) ## 0.B(1) ## taken.asBits).asUInt
      DitDahA3Formal.assertActive(
        !(condPair & !firstTaken) | (io.resp.meta.priorNT & (io.resp.predOffset === laterOffset)),
        "second_cond_checkpoint"
      )
      DitDahA3Formal.assertActive(!wasPair | (s1Valid.?(s1Ghr, ghr) === pairGhr), "two_cond_spec_ghr")

      DitDahA3Formal.assertActive(
        !(e0.branchOffset.asBits.bit(0) | e1.branchOffset.asBits.bit(0)), "btb_offsets_aligned"
      )
      DitDahA3Formal.assertActive(
        !btbHit | ((io.resp.predOffset === branch.branchOffset) & !io.resp.predOffset.asBits.bit(0)), "btb_hit_offset"
      )
      DitDahA3Formal.assertActive(!btbHit | rasHit | itbHit | (io.resp.predTarget === branch.target), "btb_hit_target")
      DitDahA3Formal.assertActive(!btbHit | !itbHit | (io.resp.predTarget === itbTarget), "itb_hit_target")
      DitDahA3Formal.assertActive(!btbHit | !rasHit | (io.resp.predTarget === s1RasTarget), "ras_hit_target")

    DitDahA3Formal.cover(parameter):
      DitDahA3Formal.coverActive(overrideValid, "main_override")
      DitDahA3Formal.coverActive(reqFire & taken & !overrideValid, "fast_taken_followed")
      DitDahA3Formal.coverActive(btbHit, "btb_hit")
      val loopHit = pickWay1 ? (loopHit1, loopHit0)
      val taggedHits = tables.map(i => priorNT.?(second.hits(i), first.hits(i)))
      DitDahA3Formal.coverActive(condHit & orTree(taggedHits), "tage_tagged_hit")
      for i <- tables.drop(1) do
        DitDahA3Formal.coverActive(condHit & taggedHits(i), s"tage_t${i + 1}_hit")
      if useDeepTage then
        def altUsed(d: Direction)(using Block) = d.selectAlt & (d.pred ^ d.alt) & (d.corrected === d.tage)
        DitDahA3Formal.coverActive(condHit & !loopHit & priorNT.?(altUsed(second), altUsed(first)), "use_alt_on_na")
      DitDahA3Formal.coverActive(condPair & priorNT & taken, "two_cond_taken")
      DitDahA3Formal.coverActive(condPair & priorNT & !taken, "two_cond_fallthrough")
      DitDahA3Formal.coverActive(condPair & priorNT & (second.id =/= 0.U(4)), "second_cond_tagged")
      if useSC then
        val scOverride = priorNT.?(second.corrected ^ second.tage, first.corrected ^ first.tage)
        DitDahA3Formal.coverActive(condHit & !loopHit & scOverride, "sc_override")
      if useLoopPred then
        DitDahA3Formal.coverActive(condHit & loopHit & pickWay1.?(loopExit1, loopExit0), "loop_pred_exit")
      DitDahA3Formal.coverActive(btbHit & itbHit, "itb_hit")
      DitDahA3Formal.coverActive(speculate & push, "ras_call")
      DitDahA3Formal.coverActive(speculate & pop & (s1RasCount =/= 0.U(countBits)), "ras_ret")
      DitDahA3Formal.coverActive(restore & !io.flush, "mispred_restore")
      DitDahA3Formal.coverActive(io.updValid & !io.flush, "commit_train")
