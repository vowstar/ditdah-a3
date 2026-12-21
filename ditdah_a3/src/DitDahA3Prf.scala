// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

class PrfWritePort(physBits: Int) extends Bundle:
  val valid = Aligned(Bool())
  val pdst  = Aligned(UInt(physBits))
  val data  = Aligned(UInt(64))

class DitDahA3PrfIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock = Flipped(Clock())
  val reset = Flipped(Reset())

  val readAddr = Flipped(Vec(14, UInt(parameter.physRegBits)))
  val readData = Aligned(Vec(14, UInt(64)))

  val write = Flipped(Vec(7, new PrfWritePort(parameter.physRegBits)))

  val allocValid = Flipped(Vec(4, Bool()))
  val allocPdst  = Flipped(Vec(4, UInt(parameter.physRegBits)))

  val freeReadyMask = Flipped(Vec(parameter.intPrfEntries, Bool()))
  val restoreReady  = Flipped(Bool())
  val flushAll      = Flipped(Bool())

  val readyMask = Aligned(Vec(parameter.intPrfEntries, Bool()))

@generator
object DitDahA3Prf extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3PrfIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3Prf"

  private def orTree(xs: Seq[Referable[Bits]])(using Arena, Context, Block, InstanceContext): Referable[Bits] =
    if xs.size == 1 then xs.head
    else
      val mid = xs.size / 2
      orTree(xs.take(mid)) | orTree(xs.drop(mid))

  private def orTreeBool(xs: Seq[Referable[Bool]])(using Arena, Context, Block, InstanceContext): Referable[Bool] =
    if xs.size == 1 then xs.head
    else
      val mid = xs.size / 2
      orTreeBool(xs.take(mid)) | orTreeBool(xs.drop(mid))

  private def pickLastUInt(xs: Seq[(Referable[Bool], Referable[UInt])])(using
    Arena, Context, Block, InstanceContext
  ): (Referable[Bool], Referable[UInt]) =
    if xs.size == 1 then xs.head
    else
      val mid     = xs.size / 2
      val (lv, l) = pickLastUInt(xs.take(mid))
      val (rv, r) = pickLastUInt(xs.drop(mid))
      (lv | rv, rv.?(r, l))

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3PrfIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val n = parameter.intPrfEntries
    val pb = parameter.physRegBits

    val regs = Seq.tabulate(n)(i => RegInit(0.U(64)))
    val ready = Seq.tabulate(n)(_ => RegInit(true.B))

    // Balanced binary OR-tree read muxes; p0 is hardwired zero.
    for port <- 0 until 14 do
      val addr = io.readAddr(port)
      val terms = (1 until n).map { p =>
        val hit = addr === p.U(pb)
        hit.?(regs(p).asBits, 0.B(64))
      }
      io.readData(port) := orTree(terms).asUInt

    // Register file writes (p0 ignored) and busy/ready tracking.
    ready(0) := true.B
    regs(0)  := 0.U(64)
    for p <- 1 until n do
      val pU = p.U(pb)
      val writeItems = (0 until 7).map(w => (io.write(w).valid & (io.write(w).pdst === pU), io.write(w).data: Referable[UInt]))
      val (anyWrite, writeVal) = pickLastUInt(writeItems)
      when(anyWrite) { regs(p) := writeVal }

      val allocHit = orTreeBool((0 until 4).map[Referable[Bool]](a => io.allocValid(a) & (io.allocPdst(a) === pU)))
      when(io.flushAll) {
        ready(p) := true.B
      }.otherwise {
        when(io.restoreReady) {
          ready(p) := ready(p) | anyWrite | io.freeReadyMask(p)
        }.otherwise {
          when(allocHit) {
            ready(p) := false.B
          }.otherwise {
            when(anyWrite) {
              ready(p) := true.B
            }
          }
        }
      }

    for p <- 0 until n do
      io.readyMask(p) := (if p == 0 then true.B else ready(p))

    val prevFlushAll = RegInit(false.B)
    prevFlushAll := io.flushAll

    DitDahA3Formal.safety(parameter) {
      DitDahA3Formal.assertActive(regs(0) === 0.U(64), "prf_p0_zero")
      DitDahA3Formal.assertActive(io.readyMask(0), "prf_p0_always_ready")
      for port <- 0 until 14 do
        DitDahA3Formal.assertActive((io.readAddr(port) =/= 0.U(pb)) | (io.readData(port) === 0.U(64)), s"prf_read_p0_zero_$port")
      val allReady = (0 until n).map[Referable[Bool]](p => io.readyMask(p)).reduce(_ & _)
      DitDahA3Formal.assertActive(!prevFlushAll | allReady, "prf_flush_all_ready")
    }

    DitDahA3Formal.cover(parameter) {
      val anyWr = orTreeBool((0 until 7).map[Referable[Bool]](w => io.write(w).valid & (io.write(w).pdst =/= 0.U(pb))))
      DitDahA3Formal.coverActive(anyWr, "cover_prf_write")
      DitDahA3Formal.coverActive(io.flushAll, "cover_prf_flush_all")
      DitDahA3Formal.coverActive(io.restoreReady, "cover_prf_restore_ready")
    }
