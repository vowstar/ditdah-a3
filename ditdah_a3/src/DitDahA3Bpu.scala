// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.Block

private class DitDahA3BtbEntry extends Bundle:
  val valid        = Aligned(Bool())
  val tag          = Aligned(UInt(16))
  val target       = Aligned(UInt(64))
  val branchOffset = Aligned(UInt(4))
  val isCond       = Aligned(Bool())
  val isCall       = Aligned(Bool())
  val isRet        = Aligned(Bool())
  val insnLen2     = Aligned(Bool())

private class DitDahA3TageEntry extends Bundle:
  val valid   = Aligned(Bool())
  val tag     = Aligned(UInt(8))
  val counter = Aligned(UInt(3))

class DitDahA3BpuIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock = Flipped(Clock())
  val reset = Flipped(Reset())

  val reqValid     = Flipped(Bool())
  val reqPc        = Flipped(UInt(64))
  val respTaken    = Aligned(Bool())
  val respTarget   = Aligned(UInt(64))
  val respOffset   = Aligned(UInt(4))
  val respIsCall   = Aligned(Bool())
  val respIsRet    = Aligned(Bool())
  val respGhr      = Aligned(UInt(parameter.ghrBits))
  val respRasTos   = Aligned(UInt(parameter.rasIdxBits))
  val respRasCount = Aligned(UInt(parameter.rasIdxBits + 1))
  val specFire     = Flipped(Bool())

  val updValid           = Flipped(Bool())
  val updPc              = Flipped(UInt(64))
  val updTaken           = Flipped(Bool())
  val updTarget          = Flipped(UInt(64))
  val updIsCond          = Flipped(Bool())
  val updIsCall          = Flipped(Bool())
  val updIsRet           = Flipped(Bool())
  val updInsnLen2        = Flipped(Bool())
  val updMispred         = Flipped(Bool())
  val updRestoreGhr      = Flipped(UInt(parameter.ghrBits))
  val updRestoreRasTos   = Flipped(UInt(parameter.rasIdxBits))
  val updRestoreRasCount = Flipped(UInt(parameter.rasIdxBits + 1))
  val feRestore          = Flipped(Bool())
  val feRestoreGhr       = Flipped(UInt(parameter.ghrBits))
  val feRestoreRasTos    = Flipped(UInt(parameter.rasIdxBits))
  val feRestoreRasCount  = Flipped(UInt(parameter.rasIdxBits + 1))
  val flush              = Flipped(Bool())

@generator
object DitDahA3Bpu extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3BpuIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3Bpu"

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3BpuIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val rasBits       = parameter.rasIdxBits
    val countBits     = rasBits + 1
    val capacity      = parameter.rasEntries.U(countBits)
    val btb           = Reg(Vec(parameter.btbEntries, new DitDahA3BtbEntry))
    val bimodal       = Reg(Vec(parameter.tageEntries, UInt(2)))
    val tage          = Reg(Vec(parameter.tageEntries, new DitDahA3TageEntry))
    val ras           = Reg(Vec(parameter.rasEntries, UInt(64)))
    val rasTos        = RegInit(0.U(rasBits))
    val rasValidCount = RegInit(0.U(countBits))
    val ghr           = RegInit(0.U(parameter.ghrBits))

    // Lookup and resolution use the same block key even if the branch starts mid-line.
    def blockTag(pc: Referable[Bits])(using Block) =
      (pc.bits(19, 4) ^ pc.bits(35, 20) ^ pc.bits(51, 36) ^ pc.bits(63, 52).pad(16)).asUInt

    def directionKey(pc: Referable[Bits], tag: Referable[UInt], history: Referable[UInt])(using Block) =
      val base    = pc.bits(parameter.tageIdxBits + 3, 4)
      val index   = base ^ history.asBits.bits(parameter.tageIdxBits - 1, 0)
      val pcFold  = tag.asBits.bits(15, 8) ^ tag.asBits.bits(7, 0)
      val ghrFold = history.asBits.bits(11, 4) ^ (history.asBits.bits(3, 0) ## 0.B(4))
      (base.asUInt, index.asUInt, (pcFold ^ ghrFold).asUInt)

    def trainCounter(counter: Referable[UInt], width: Int)(using Block) =
      val higher = (counter + 1.U(width)).asBits.bits(width - 1, 0).asUInt
      val lower  = (counter - 1.U(width)).asBits.bits(width - 1, 0).asUInt
      val inc    = (counter === ((1 << width) - 1).U(width)) ? (counter, higher)
      val dec    = (counter === 0.U(width)) ? (counter, lower)
      io.updTaken ? (inc, dec)

    def linkAddress(pc: Referable[UInt], len2: Referable[Bool])(using Block) =
      (pc + (len2 ? (2.U(64), 4.U(64)))).asBits.bits(63, 0).asUInt

    val reqPc  = io.reqPc.asBits
    val reqTag = blockTag(reqPc)
    val branch = btb(reqPc.bits(parameter.btbIdxBits + 3, 4).asUInt)
    val btbHit = io.reqValid & branch.valid & (branch.tag === reqTag) &
      (branch.branchOffset >= reqPc.bits(3, 0).asUInt)

    val (baseIdx, tageIdx, tageTag) = directionKey(reqPc, reqTag, ghr)
    val provider  = tage(tageIdx)
    val tageHit   = provider.valid & (provider.tag === tageTag)
    val condTaken = tageHit ? (provider.counter.asBits.bit(2), bimodal(baseIdx).asBits.bit(1))
    val taken     = btbHit & (!branch.isCond | condTaken)
    val rasHit    = branch.isRet & (rasValidCount =/= 0.U(countBits))
    val rasTarget = ras(rasTos)
    val target    = rasHit ? (rasTarget, branch.target)
    val nextLine  = ((reqPc.bits(63, 4).asUInt + 1.U(60)).asBits.bits(59, 0) ## 0.B(4)).asUInt

    io.respTaken    := taken
    io.respTarget   := btbHit ? (target, nextLine)
    io.respOffset   := btbHit ? (branch.branchOffset, 0.U(4))
    io.respIsCall   := btbHit & branch.isCall
    io.respIsRet    := btbHit & branch.isRet
    io.respGhr      := ghr
    io.respRasTos   := rasTos
    io.respRasCount := rasValidCount

    // Train at the checkpoint history, independent of younger speculative branches.
    val updPc    = io.updPc.asBits
    val updTag   = blockTag(updPc)
    val writeBtb = btb(updPc.bits(parameter.btbIdxBits + 3, 4).asUInt)
    val (updBaseIdx, updTageIdx, updTageTag) = directionKey(updPc, updTag, io.updRestoreGhr)
    val writeTage = tage(updTageIdx)
    val tagMatch  = writeTage.valid & (writeTage.tag === updTageTag)
    val baseNext  = trainCounter(bimodal(updBaseIdx), 2)

    // Offset binary encodes signed confidence -4..+3 as 0..7. Allocate weakly in the resolved direction.
    val initialCounter = io.updTaken ? (4.U(3), 3.U(3))
    val tageNext       = tagMatch ? (trainCounter(writeTage.counter, 3), initialCounter)

    when(io.reset.asBool) {
      for i <- 0 until parameter.btbEntries do
        btb(i).valid := false.B
      for i <- 0 until parameter.tageEntries do
        bimodal(i)    := 1.U(2)
        tage(i).valid := false.B
    }.otherwise {
      when(io.updValid) {
        writeBtb.valid        := true.B
        writeBtb.tag          := updTag
        writeBtb.target       := io.updTarget
        writeBtb.branchOffset := (updPc.bits(3, 1) ## 0.B(1)).asUInt
        writeBtb.isCond       := io.updIsCond
        writeBtb.isCall       := io.updIsCall
        writeBtb.isRet        := io.updIsRet
        writeBtb.insnLen2     := io.updInsnLen2
        when(io.updIsCond) {
          bimodal(updBaseIdx) := baseNext
          writeTage.valid     := true.B
          writeTage.tag       := updTageTag
          writeTage.counter   := tageNext
        }
      }
    }

    // Recovery replays the resolved branch on its pre-branch checkpoint exactly once.
    val restore    = io.updValid & io.updMispred
    val doFeRest   = io.feRestore & !restore & !io.flush
    val speculate  = io.specFire & btbHit & !restore & !doFeRest & !io.flush
    val feClamped  = (io.feRestoreRasCount > capacity) ? (capacity, io.feRestoreRasCount)
    val history    = restore ? (io.updRestoreGhr, doFeRest ? (io.feRestoreGhr, ghr))
    val shift      = restore ? (io.updIsCond, speculate & branch.isCond)
    val outcome    = restore ? (io.updTaken, taken)
    val shifted    = (history.asBits.bits(parameter.ghrBits - 2, 0) ## outcome.asBits).asUInt

    val branchPc     = (reqPc.bits(63, 4) ## branch.branchOffset.asBits).asUInt
    val specPushAddr = linkAddress(branchPc, branch.insnLen2)
    val updPushAddr  = linkAddress(io.updPc, io.updInsnLen2)
    val push         = restore ? (io.updIsCall, speculate & taken & branch.isCall)
    val pop          = restore ? (io.updIsRet, speculate & taken & branch.isRet)
    val savedCount   = (io.updRestoreRasCount > capacity) ? (capacity, io.updRestoreRasCount)
    val baseCount    = restore ? (savedCount, doFeRest ? (feClamped, rasValidCount))
    val baseTos      = restore ? (io.updRestoreRasTos, doFeRest ? (io.feRestoreRasTos, rasTos))

    // TOS addresses the newest link. For a combined return and call, pop before pushing.
    val doPop     = pop & (baseCount =/= 0.U(countBits))
    val popTos    = (baseTos - 1.U(rasBits)).asBits.bits(rasBits - 1, 0).asUInt
    val popCount  = (baseCount - 1.U(countBits)).asBits.bits(countBits - 1, 0).asUInt
    val tos       = doPop ? (popTos, baseTos)
    val count     = doPop ? (popCount, baseCount)
    val pushTos   = (tos + 1.U(rasBits)).asBits.bits(rasBits - 1, 0).asUInt
    val incCount  = (count + 1.U(countBits)).asBits.bits(countBits - 1, 0).asUInt
    val pushCount = (count === capacity) ? (capacity, incCount)

    when(io.flush) {
      ghr           := 0.U(parameter.ghrBits)
      rasTos        := 0.U(rasBits)
      rasValidCount := 0.U(countBits)
    }.otherwise {
      ghr           := shift ? (shifted, history)
      rasTos        := push ? (pushTos, tos)
      rasValidCount := push ? (pushCount, count)
      when(push) {
        ras(pushTos) := restore ? (updPushAddr, specPushAddr)
      }
    }

    DitDahA3Formal.assume(parameter):
      DitDahA3Formal.assumeActive(!io.reqValid | !reqPc.bit(0), "aligned_fetch_pc")
      DitDahA3Formal.assumeActive(!io.updValid | !updPc.bit(0), "aligned_branch_pc")

    DitDahA3Formal.safety(parameter):
      val wasFlush      = RegInit(false.B)
      val wasRestore    = RegInit(false.B)
      val expectedGhr   = Reg(UInt(parameter.ghrBits))
      val expectedCount = Reg(UInt(countBits))
      val replayGhr     = (io.updRestoreGhr.asBits.bits(parameter.ghrBits - 2, 0) ## io.updTaken.asBits).asUInt
      val savedPop      = io.updIsRet & (savedCount =/= 0.U(countBits))
      wasFlush      := io.flush
      wasRestore    := restore & !io.flush
      expectedGhr   := io.updIsCond ? (replayGhr, io.updRestoreGhr)
      expectedCount := savedCount
      when(io.updIsCall & !savedPop & (savedCount < capacity)) {
        expectedCount := (savedCount + 1.U(countBits)).asBits.bits(countBits - 1, 0).asUInt
      }
      when(!io.updIsCall & savedPop) {
        expectedCount := (savedCount - 1.U(countBits)).asBits.bits(countBits - 1, 0).asUInt
      }

      DitDahA3Formal.assertActive(rasValidCount <= capacity, "ras_count_in_range")
      DitDahA3Formal.assertActive(
        !wasFlush | ((ghr === 0.U(parameter.ghrBits)) & (rasTos === 0.U(rasBits)) &
          (rasValidCount === 0.U(countBits))), "flush_clears_history_and_ras"
      )
      DitDahA3Formal.assertActive(
        !wasRestore | ((rasValidCount === expectedCount) & (rasValidCount <= capacity)), "mispred_restore_count"
      )
      DitDahA3Formal.assertActive(!wasRestore | (ghr === expectedGhr), "mispred_restore_ghr")

      val oddOffset = (0 until parameter.btbEntries)
        .map[Referable[Bool]](i => btb(i).valid & btb(i).branchOffset.asBits.bit(0))
        .reduce(_ | _)
      DitDahA3Formal.assertActive(!oddOffset, "btb_offsets_aligned")
      DitDahA3Formal.assertActive(
        !btbHit | ((io.respOffset === branch.branchOffset) & !io.respOffset.asBits.bit(0)), "btb_hit_offset"
      )
      DitDahA3Formal.assertActive(!btbHit | rasHit | (io.respTarget === branch.target), "btb_hit_target")
      DitDahA3Formal.assertActive(!btbHit | !rasHit | (io.respTarget === rasTarget), "ras_hit_target")

    DitDahA3Formal.cover(parameter):
      DitDahA3Formal.coverActive(btbHit, "btb_hit")
      DitDahA3Formal.coverActive(btbHit & branch.isCond & tageHit, "tage_tagged_hit")
      DitDahA3Formal.coverActive(speculate & push, "ras_call")
      DitDahA3Formal.coverActive(speculate & doPop, "ras_ret")
      DitDahA3Formal.coverActive(restore & !io.flush, "mispred_restore")
