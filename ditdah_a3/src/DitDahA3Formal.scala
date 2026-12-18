// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.ltltpe.*
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

/** Dual-engine formal SVA helpers emitted into the top-level Formal layer. */
object DitDahA3Formal:
  def safetyEnabled(enabled: Boolean)(
    body: (Arena, Context, Block, LayerTree, Seq[LayerTree], sourcecode.File, sourcecode.Line) ?=> Unit
  )(using Arena, Context, Block, Seq[LayerTree], sourcecode.File, sourcecode.Line): Unit =
    if enabled then
      layer("Formal"):
        layer("Safety"):
          body

  def assumeEnabled(enabled: Boolean)(
    body: (Arena, Context, Block, LayerTree, Seq[LayerTree], sourcecode.File, sourcecode.Line) ?=> Unit
  )(using Arena, Context, Block, Seq[LayerTree], sourcecode.File, sourcecode.Line): Unit =
    if enabled then
      layer("Formal"):
        layer("Assume"):
          body

  def livenessEnabled(enabled: Boolean)(
    body: (Arena, Context, Block, LayerTree, Seq[LayerTree], sourcecode.File, sourcecode.Line) ?=> Unit
  )(using Arena, Context, Block, Seq[LayerTree], sourcecode.File, sourcecode.Line): Unit =
    if enabled then
      layer("Formal"):
        layer("Liveness"):
          body

  def coverEnabled(enabled: Boolean)(
    body: (Arena, Context, Block, LayerTree, Seq[LayerTree], sourcecode.File, sourcecode.Line) ?=> Unit
  )(using Arena, Context, Block, Seq[LayerTree], sourcecode.File, sourcecode.Line): Unit =
    if enabled then
      layer("Formal"):
        layer("Cover"):
          body

  def safety(p: DitDahA3Parameter)(
    body: (Arena, Context, Block, LayerTree, Seq[LayerTree], sourcecode.File, sourcecode.Line) ?=> Unit
  )(using Arena, Context, Block, Seq[LayerTree], sourcecode.File, sourcecode.Line): Unit =
    safetyEnabled(p.enableFormalLayers)(body)

  def assume(p: DitDahA3Parameter)(
    body: (Arena, Context, Block, LayerTree, Seq[LayerTree], sourcecode.File, sourcecode.Line) ?=> Unit
  )(using Arena, Context, Block, Seq[LayerTree], sourcecode.File, sourcecode.Line): Unit =
    assumeEnabled(p.enableFormalLayers)(body)

  def liveness(p: DitDahA3Parameter)(
    body: (Arena, Context, Block, LayerTree, Seq[LayerTree], sourcecode.File, sourcecode.Line) ?=> Unit
  )(using Arena, Context, Block, Seq[LayerTree], sourcecode.File, sourcecode.Line): Unit =
    livenessEnabled(p.enableFormalLayers)(body)

  def cover(p: DitDahA3Parameter)(
    body: (Arena, Context, Block, LayerTree, Seq[LayerTree], sourcecode.File, sourcecode.Line) ?=> Unit
  )(using Arena, Context, Block, Seq[LayerTree], sourcecode.File, sourcecode.Line): Unit =
    coverEnabled(p.enableFormalLayers)(body)

  def assertActive(pred: Referable[Bool], label: String)(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope,
    sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    given ClockEvent = posedge(summon[ClockScope].clock)
    Assert((summon[ResetScope].reset.asBool | pred).S, label)

  def assumeActive(pred: Referable[Bool], label: String)(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope,
    sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    given ClockEvent = posedge(summon[ClockScope].clock)
    Assume((summon[ResetScope].reset.asBool | pred).S, label)

  def coverActive(pred: Referable[Bool], label: String)(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope,
    sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    given ClockEvent = posedge(summon[ClockScope].clock)
    Cover((!summon[ResetScope].reset.asBool & pred).S, label)

  def assertEventually(trigger: Referable[Bool], response: Referable[Bool], label: String)(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope,
    sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    given ClockEvent = posedge(summon[ClockScope].clock)
    Assert((trigger.S |-> eventually(response.S)), !summon[ResetScope].reset.asBool, label)

  def assertDecoupledStable(
    valid: Referable[Bool],
    ready: Referable[Bool],
    payload: Referable[Bits],
    width: Int,
    label: String
  )(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope,
    sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    val stalled = RegInit(false.B)
    val heldPayload = Reg(Bits(width))
    stalled := valid & !ready
    when(valid & !ready) { heldPayload := payload }
    assertActive(!stalled | (valid & (payload === heldPayload)), label)

  def assumeDecoupledStable(
    valid: Referable[Bool],
    ready: Referable[Bool],
    payload: Referable[Bits],
    width: Int,
    label: String
  )(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope,
    sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    val stalled = RegInit(false.B)
    val heldPayload = Reg(Bits(width))
    stalled := valid & !ready
    when(valid & !ready) { heldPayload := payload }
    assumeActive(!stalled | (valid & (payload === heldPayload)), label)

  def assumeConst(
    signal: Referable[Bits],
    width: Int,
    label: String
  )(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope,
    sourcecode.File, sourcecode.Line, sourcecode.Name.Machine
  ): Unit =
    val seen = RegInit(false.B)
    val prev = Reg(Bits(width))
    seen := true.B
    prev := signal
    assumeActive(!seen | (signal === prev), label)
