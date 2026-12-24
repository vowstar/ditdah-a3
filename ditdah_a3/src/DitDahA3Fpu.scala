// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*

class DitDahA3NoLayers(parameter: DitDahA3Parameter) extends LayerInterface(parameter):
  def layers = Seq.empty

class DitDahA3NoProbe(parameter: DitDahA3Parameter)
    extends DVBundle[DitDahA3Parameter, DitDahA3NoLayers](parameter)

class FpuRawReq extends Bundle:
  val instruction  = Aligned(UInt(32))
  val a            = Aligned(UInt(64))
  val b            = Aligned(UInt(64))
  val c            = Aligned(UInt(64))
  val roundingMode = Aligned(UInt(3))

class FpuRawResp extends Bundle:
  val value = Aligned(UInt(64))
  val flags = Aligned(UInt(5))

class DitDahA3FpuBlackBoxIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock  = Flipped(Clock())
  val reset  = Flipped(Reset())
  val input  = Flipped(new Decoupled(new FpuRawReq))
  val output = Aligned(new Decoupled(new FpuRawResp))

case class DitDahA3FpuParameters(
  FLEN: Int,
  ZFA: Int = 0,
  ZFHMIN: Int = 0,
  ZFH: Int = 0,
  ZFBFMIN: Int = 0
) extends VerilogParameter

@generator
object DitDahA3FpuBlackBox
    extends VerilogWrapper[
      DitDahA3Parameter,
      DitDahA3NoLayers,
      DitDahA3FpuBlackBoxIO,
      DitDahA3NoProbe,
      DitDahA3FpuParameters
    ]:
  def verilogModuleName(parameter: DitDahA3Parameter): String = "DitDahA3Fpu"
  def verilogParameter(parameter: DitDahA3Parameter): DitDahA3FpuParameters =
    DitDahA3FpuParameters(
      FLEN = if parameter.enableD then 64 else if parameter.enableF then 32 else 0,
      ZFA = if parameter.enableZfa then 1 else 0,
      ZFHMIN = if parameter.enableZfhmin then 1 else 0,
      ZFH = if parameter.enableZfh then 1 else 0,
      ZFBFMIN = if parameter.enableZfbfmin then 1 else 0
    )

class FpuPipeReq(robPtrBits: Int, pdstBits: Int) extends Bundle:
  val instruction  = Aligned(UInt(32))
  val a            = Aligned(UInt(64))
  val b            = Aligned(UInt(64))
  val c            = Aligned(UInt(64))
  val roundingMode = Aligned(UInt(3))
  val robPtr       = Aligned(UInt(robPtrBits))
  val pdst         = Aligned(UInt(pdstBits))
  val writesRd     = Aligned(Bool())
  val writesFrd    = Aligned(Bool())

class FpuPipeResp(robPtrBits: Int, pdstBits: Int) extends Bundle:
  val value     = Aligned(UInt(64))
  val flags     = Aligned(UInt(5))
  val robPtr    = Aligned(UInt(robPtrBits))
  val pdst      = Aligned(UInt(pdstBits))
  val writesRd  = Aligned(Bool())
  val writesFrd = Aligned(Bool())

class DitDahA3FpuIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  private val pdstB = math.max(parameter.physRegBits, parameter.fpPhysRegBits)

  val clock        = Flipped(Clock())
  val reset        = Flipped(Reset())
  val req          = Flipped(new Decoupled(new FpuPipeReq(parameter.robPtrBits, pdstB)))
  val resp         = Aligned(new Decoupled(new FpuPipeResp(parameter.robPtrBits, pdstB)))
  val flush        = Flipped(Bool())
  val branchSquash = Flipped(Bool())
  val robHead      = Flipped(UInt(parameter.robPtrBits))
  val squashRobPtr = Flipped(UInt(parameter.robPtrBits))
  val busy         = Aligned(Bool())

@generator
object DitDahA3Fpu
    extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3FpuIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3FpuPipe"

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3FpuIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val rpb   = parameter.robPtrBits
    val pdstB = math.max(parameter.physRegBits, parameter.fpPhysRegBits)

    val core = DitDahA3FpuBlackBox.instantiate(parameter)
    core.io.clock := io.clock
    core.io.reset := io.reset

    val inflight      = RegInit(false.B)
    val killed        = RegInit(false.B)
    val metaRobPtr    = RegInit(0.U(rpb))
    val metaPdst      = RegInit(0.U(pdstB))
    val metaWritesRd  = RegInit(false.B)
    val metaWritesFrd = RegInit(false.B)

    val squashAge = (io.squashRobPtr - io.robHead).asBits.bits(rpb - 1, 0).asUInt
    val metaAge   = (metaRobPtr - io.robHead).asBits.bits(rpb - 1, 0).asUInt
    val isYounger = metaAge > squashAge
    val squashNow = io.flush | (io.branchSquash & isYounger)

    val canAccept = !inflight & core.io.input.ready & !io.flush & !io.branchSquash
    io.req.ready := canAccept

    core.io.input.valid             := io.req.valid & canAccept
    core.io.input.bits.instruction  := io.req.bits.instruction
    core.io.input.bits.a            := io.req.bits.a
    core.io.input.bits.b            := io.req.bits.b
    core.io.input.bits.c            := io.req.bits.c
    core.io.input.bits.roundingMode := io.req.bits.roundingMode

    val dropResp = killed | squashNow
    val outValid = inflight & core.io.output.valid & !dropResp
    io.resp.valid          := outValid
    io.resp.bits.value     := core.io.output.bits.value
    io.resp.bits.flags     := core.io.output.bits.flags
    io.resp.bits.robPtr    := metaRobPtr
    io.resp.bits.pdst      := metaPdst
    io.resp.bits.writesRd  := metaWritesRd
    io.resp.bits.writesFrd := metaWritesFrd

    // Drain squashed results immediately so the blackbox never stalls.
    core.io.output.ready := inflight & (dropResp | io.resp.ready)
    io.busy              := inflight

    val doAccept = io.req.valid & canAccept
    val doDrain  = inflight & core.io.output.valid & dropResp
    val doResp   = outValid & io.resp.ready

    when(doAccept) {
      inflight      := true.B
      killed        := false.B
      metaRobPtr    := io.req.bits.robPtr
      metaPdst      := io.req.bits.pdst
      metaWritesRd  := io.req.bits.writesRd
      metaWritesFrd := io.req.bits.writesFrd
    }
    when(doDrain | doResp) {
      inflight := false.B
      killed   := false.B
    }
    when(inflight & !core.io.output.valid & squashNow) {
      killed := true.B
    }

    if parameter.enableFormalLayers then
      DitDahA3Formal.safety(parameter):
        DitDahA3Formal.assertActive(!(io.flush & io.resp.valid), "fpu_flush_suppresses_resp")
        DitDahA3Formal.assertActive(!(!inflight & io.resp.valid), "fpu_no_spurious_resp")
        DitDahA3Formal.assertActive(!(io.busy & io.req.ready), "fpu_no_accept_when_busy")
      DitDahA3Formal.cover(parameter):
        DitDahA3Formal.coverActive(doAccept, "cov_fpu_accept")
        DitDahA3Formal.coverActive(doResp, "cov_fpu_resp")
        DitDahA3Formal.coverActive(doDrain, "cov_fpu_squashed_drain")
