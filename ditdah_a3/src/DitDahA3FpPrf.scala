// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

class DitDahA3FpPrfIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock = Flipped(Clock())
  val reset = Flipped(Reset())

  // Each execution unit reads three operands. The last two ports supply store data.
  val readAddr = Flipped(Vec(8, UInt(parameter.fpPhysRegBits)))
  val readData = Aligned(Vec(8, UInt(64)))

  // Two FP execution units + dual LSU load ports (port 2 also shared with vector scalar FP writes).
  val write = Flipped(Vec(4, new PrfWritePort(parameter.fpPhysRegBits)))

  val allocValid = Flipped(Vec(4, Bool()))
  val allocPdst  = Flipped(Vec(4, UInt(parameter.fpPhysRegBits)))

  val freeReadyMask = Flipped(Vec(parameter.fpPrfEntries, Bool()))
  val restoreReady  = Flipped(Bool())
  val flushAll      = Flipped(Bool())
  val readyMask     = Aligned(Vec(parameter.fpPrfEntries, Bool()))

@generator
object DitDahA3FpPrf extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3FpPrfIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3FpPrf"

  private def orTree(xs: Seq[Referable[Bits]])(using Arena, Context, Block, InstanceContext): Referable[Bits] =
    if xs.size == 1 then xs.head
    else
      val mid = xs.size / 2
      orTree(xs.take(mid)) | orTree(xs.drop(mid))

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3FpPrfIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val n  = parameter.fpPrfEntries
    val pb = parameter.fpPhysRegBits
    val regs  = Seq.fill(n)(RegInit(0.U(64)))
    val ready = Seq.fill(n)(RegInit(true.B))

    for port <- 0 until 8 do
      val terms = (0 until n).map { p =>
        (io.readAddr(port) === p.U(pb)).?(regs(p).asBits, 0.B(64))
      }
      io.readData(port) := orTree(terms).asUInt

    val written = Seq.tabulate(n) { p =>
      val hits = (0 until 4).map[Referable[Bool]](w => io.write(w).valid & (io.write(w).pdst === p.U(pb)))
      for w <- 0 until 4 do
        when(hits(w)) { regs(p) := io.write(w).data }
      hits.reduce(_ | _)
    }
    val allocated = Seq.tabulate(n) { p =>
      (0 until 4).map[Referable[Bool]](i => io.allocValid(i) & (io.allocPdst(i) === p.U(pb))).reduce(_ | _)
    }

    // Recovery preserves completed writes. Ordinary allocation takes priority over completion.
    for p <- 0 until n do
      val completed = ready(p) | written(p)
      ready(p) := io.flushAll | io.restoreReady.?(completed | io.freeReadyMask(p), completed & !allocated(p))
      io.readyMask(p) := ready(p)

    DitDahA3Formal.assume(parameter) {
      // A live physical destination has one producer.
      for w <- 0 until 4; v <- w + 1 until 4 do
        val conflict = io.write(w).valid & io.write(v).valid & (io.write(w).pdst === io.write(v).pdst)
        DitDahA3Formal.assumeActive(!conflict, s"assume_unique_write_${w}_$v")
    }

    DitDahA3Formal.safety(parameter) {
      for w <- 0 until 4 do
        val wroteZero = RegInit(false.B)
        val data = RegInit(0.U(64))
        wroteZero := io.write(w).valid & (io.write(w).pdst === 0.U(pb))
        data := io.write(w).data
        DitDahA3Formal.assertActive(!wroteZero | (regs(0) === data), s"fp_prf_write_p0_$w")
      for port <- 0 until 8 do
        val readZero = io.readAddr(port) === 0.U(pb)
        DitDahA3Formal.assertActive(!readZero | (io.readData(port) === regs(0)), s"fp_prf_read_p0_$port")

      val flushed = RegInit(false.B)
      flushed := io.flushAll
      val allReady = (0 until n).map[Referable[Bool]](p => io.readyMask(p)).reduce(_ & _)
      DitDahA3Formal.assertActive(!flushed | allReady, "fp_prf_flush_all_ready")
      for p <- 0 until n do
        val restored = RegInit(false.B)
        val busy = RegInit(false.B)
        val completed = RegInit(false.B)
        restored := io.restoreReady & io.freeReadyMask(p)
        busy := !io.flushAll & !io.restoreReady & allocated(p)
        completed := written(p) & (!allocated(p) | io.restoreReady | io.flushAll)
        DitDahA3Formal.assertActive(!restored | io.readyMask(p), s"fp_prf_restore_ready_$p")
        DitDahA3Formal.assertActive(!busy | !io.readyMask(p), s"fp_prf_alloc_busy_$p")
        DitDahA3Formal.assertActive(!completed | io.readyMask(p), s"fp_prf_write_ready_$p")
    }

    DitDahA3Formal.cover(parameter) {
      val wroteP0 = RegInit(false.B)
      wroteP0 := written(0) & !ready(0)
      DitDahA3Formal.coverActive(wroteP0 & ready(0) & (regs(0) =/= 0.U(64)), "cover_fp_prf_write_p0")
      DitDahA3Formal.coverActive(io.flushAll & !ready(0), "cover_fp_prf_flush")
      val restoreP0 = io.restoreReady & io.freeReadyMask(0) & !io.flushAll & !written(0) & !ready(0)
      DitDahA3Formal.coverActive(restoreP0, "cover_fp_prf_restore")
    }
