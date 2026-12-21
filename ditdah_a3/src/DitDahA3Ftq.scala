// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*

/** Provider zero denotes bimodal. Tagged providers are numbered from shortest to longest. */
class DitDahA3BpuMeta extends Bundle:
  val predBtbHit     = Aligned(Bool())
  val predWay        = Aligned(Bool())
  val predIsIndirect = Aligned(Bool())
  val predIsCond     = Aligned(Bool())
  val priorNT        = Aligned(Bool())
  val provId         = Aligned(UInt(4))
  val provPred       = Aligned(Bool())
  val altPred        = Aligned(Bool())
  val provIsWeak     = Aligned(Bool())
  // An earlier fall-through can itself resolve taken and squash the selected branch.
  val firstOff       = Aligned(UInt(3))
  val firstProvId    = Aligned(UInt(4))
  val firstProvPred  = Aligned(Bool())
  val firstAltPred   = Aligned(Bool())
  val firstProvWeak  = Aligned(Bool())

/** Prediction and pre-branch checkpoint for one fetch block. */
class DitDahA3FtqEntry(parameter: DitDahA3Parameter) extends Bundle:
  val startPc      = Aligned(UInt(64))
  val predTaken    = Aligned(Bool())
  val predTarget   = Aligned(UInt(64))
  val predOffset   = Aligned(UInt(4))
  val predGhr      = Aligned(UInt(parameter.ghrBits))
  val predRasTos   = Aligned(UInt(parameter.rasIdxBits))
  val predRasCount = Aligned(UInt(parameter.rasIdxBits + 1))
  val meta         = Aligned(new DitDahA3BpuMeta)

class DitDahA3FtqIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock = Flipped(Clock())
  val reset = Flipped(Reset())

  val enqValid   = Flipped(Bool())
  val enqEntry   = Flipped(new DitDahA3FtqEntry(parameter))
  val canEnq     = Aligned(Bool())
  val canReserve = Aligned(Bool())
  val enqFire    = Aligned(Bool())
  val enqPtr     = Aligned(UInt(parameter.ftqPtrBits))

  val fetchIdx   = Flipped(UInt(parameter.ftqIdxBits))
  val fetchEntry = Aligned(new DitDahA3FtqEntry(parameter))
  val bruIdx     = Flipped(UInt(parameter.ftqIdxBits))
  val bruEntry   = Aligned(new DitDahA3FtqEntry(parameter))
  val headIdx    = Aligned(UInt(parameter.ftqIdxBits))
  val headPtr    = Aligned(UInt(parameter.ftqPtrBits))
  val headEntry  = Aligned(new DitDahA3FtqEntry(parameter))

  val commitValid  = Flipped(Bool())
  val branchSquash = Flipped(Bool())
  val squashFtqPtr = Flipped(UInt(parameter.ftqPtrBits))
  val trapFlush    = Flipped(Bool())

@generator
object DitDahA3Ftq extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3FtqIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3Ftq"

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3FtqIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val width   = parameter.ftqPtrBits
    val depth   = parameter.ftqEntries.U(width)
    val entries = Reg(Vec(parameter.ftqEntries, new DitDahA3FtqEntry(parameter)))
    val head    = RegInit(0.U(width))
    val tail    = RegInit(0.U(width))

    // All distances are modulo twice the depth, including across pointer wrap.
    val usedCount = (tail - head).asBits.bits(width - 1, 0).asUInt
    val empty     = head === tail
    val full      = usedCount === depth
    val commit    = io.commitValid & !empty & !io.trapFlush
    val canEnq    = !io.reset.asBool & !io.trapFlush & !io.branchSquash & (!full | commit)
    val enqFire   = io.enqValid & canEnq
    val headIdx   = head.asBits.bits(parameter.ftqIdxBits - 1, 0).asUInt
    val tailIdx   = tail.asBits.bits(parameter.ftqIdxBits - 1, 0).asUInt

    // Reserve space for the synchronous prediction after this edge's enqueue and commit.
    val spare      = usedCount < (parameter.ftqEntries - 1).U(width)
    val canReserve = canEnq & (!enqFire | (!full & (spare | commit)))

    io.canEnq     := canEnq
    io.canReserve := canReserve
    io.enqFire    := enqFire
    io.enqPtr     := tail
    io.headIdx    := headIdx
    io.headPtr    := head

    // Readers select live slots. A simultaneous replacement becomes visible after the edge.
    io.fetchEntry :<= entries(io.fetchIdx)
    io.bruEntry   :<= entries(io.bruIdx)
    io.headEntry  :<= entries(headIdx)
    when(enqFire) {
      entries(tailIdx) :<= io.enqEntry
    }

    val squashDistance = (io.squashFtqPtr - head).asBits.bits(width - 1, 0).asUInt
    val squashLive     = squashDistance < usedCount
    val squashTail     = (io.squashFtqPtr + 1.U(width)).asBits.bits(width - 1, 0).asUInt
    val headNext       = (head + 1.U(width)).asBits.bits(width - 1, 0).asUInt
    val tailNext       = (tail + 1.U(width)).asBits.bits(width - 1, 0).asUInt

    // Retire independently of a squash. The resolving block is the last survivor.
    when(io.trapFlush) {
      head := 0.U(width)
      tail := 0.U(width)
    }.otherwise {
      when(commit) {
        head := headNext
      }
      when(enqFire) {
        tail := tailNext
      }
      when(io.branchSquash & squashLive) {
        tail := squashTail
      }
    }

    DitDahA3Formal.assume(parameter):
      DitDahA3Formal.assumeActive(!io.branchSquash | io.trapFlush | squashLive, "squash_live_block")

    DitDahA3Formal.safety(parameter):
      val wasEmpty   = RegInit(false.B)
      val wasSquash  = RegInit(false.B)
      val wasFlush   = RegInit(false.B)
      val reserved   = RegInit(false.B)
      val prevHead   = Reg(UInt(width))
      val prevUsed   = Reg(UInt(width))
      val prevPtr    = Reg(UInt(width))
      wasEmpty   := empty & !io.trapFlush
      wasSquash  := io.branchSquash & !io.trapFlush
      wasFlush   := io.trapFlush
      reserved   := canReserve
      prevHead   := head
      prevUsed   := usedCount
      prevPtr    := io.squashFtqPtr

      val lastPtr = (tail - 1.U(width)).asBits.bits(width - 1, 0).asUInt
      DitDahA3Formal.assertActive(usedCount <= depth, "used_count_in_range")
      DitDahA3Formal.assertActive(!reserved | !full, "reserved_slot_available")
      DitDahA3Formal.assertActive(!wasEmpty | (head === prevHead), "empty_no_commit")
      DitDahA3Formal.assertActive(
        !wasSquash | ((lastPtr === prevPtr) & (usedCount <= prevUsed)), "squash_shrinks_tail"
      )
      DitDahA3Formal.assertActive(
        !wasFlush | (empty & (head === 0.U(width)) & (tail === 0.U(width))), "flush_empties_ftq"
      )

    DitDahA3Formal.cover(parameter):
      DitDahA3Formal.coverActive(full, "ftq_full")
      DitDahA3Formal.coverActive(io.branchSquash & !io.trapFlush & (squashTail =/= tail), "branch_squash")
      DitDahA3Formal.coverActive(io.trapFlush & !empty, "trap_flush")
