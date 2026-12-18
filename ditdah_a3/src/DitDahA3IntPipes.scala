// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

class BruResult extends Bundle:
  val value        = Aligned(UInt(64))
  val nextPc       = Aligned(UInt(64))
  val targetPc     = Aligned(UInt(64))
  val taken        = Aligned(Bool())
  val mispredicted = Aligned(Bool())
  val trap         = Aligned(Bool())
  val trapCause    = Aligned(UInt(4))
  val trapTval     = Aligned(UInt(64))

object DitDahA3IntPipes:
  private def signExtend32(v32: Referable[Bits])(using Arena, Context, Block, InstanceContext): Referable[UInt] =
    val s   = v32.bit(31)
    val pad = s.?(((BigInt(1) << 32) - 1).U(32).asBits, 0.B(32))
    (pad ## v32).asUInt

  def evalAlu(
    aluOp: Referable[UInt],
    isWord: Referable[Bool],
    useImm: Referable[Bool],
    pc: Referable[UInt],
    rs1: Referable[UInt],
    rs2: Referable[UInt],
    imm: Referable[UInt]
  )(using Arena, Context, Block, InstanceContext): Referable[UInt] =
    val opA = (aluOp === DitDahA3Op.AluAddPc.U(4)).?(pc, rs1)
    val opB = useImm.?(imm, rs2)

    val add64  = (opA + opB).asBits.bits(63, 0).asUInt
    val sub64  = (opA - opB).asBits.bits(63, 0).asUInt
    val shamt6 = opB.asBits.bits(5, 0).asUInt
    val shamt5 = opB.asBits.bits(4, 0).asUInt

    val sll64 = (opA << shamt6).asBits.bits(63, 0).asUInt
    val srl64 = (opA >> shamt6).asBits.bits(63, 0).asUInt
    val sra64 = (opA.asBits.asSInt >> shamt6).asBits.bits(63, 0).asUInt

    val opA32u = opA.asBits.bits(31, 0).asUInt
    val opA32s = opA.asBits.bits(31, 0).asSInt
    val sll32  = signExtend32((opA32u << shamt5).asBits.bits(31, 0))
    val srl32  = signExtend32((opA32u >> shamt5).asBits.bits(31, 0))
    val sra32  = signExtend32((opA32s >> shamt5).asBits.bits(31, 0))
    val add32  = signExtend32(add64.asBits.bits(31, 0))
    val sub32  = signExtend32(sub64.asBits.bits(31, 0))

    val sltRes  = (opA.asBits.asSInt < opB.asBits.asSInt).?(1.U(64), 0.U(64))
    val sltuRes = (opA < opB).?(1.U(64), 0.U(64))
    val xorRes  = (opA.asBits ^ opB.asBits).asUInt
    val orRes   = (opA.asBits | opB.asBits).asUInt
    val andRes  = (opA.asBits & opB.asBits).asUInt

    val out = Wire(UInt(64))
    out := isWord.?(add32, add64)
    when(aluOp === DitDahA3Op.AluAnd.U(4))   { out := andRes }
    when(aluOp === DitDahA3Op.AluOr.U(4))    { out := orRes }
    when(aluOp === DitDahA3Op.AluSra.U(4))   { out := isWord.?(sra32, sra64) }
    when(aluOp === DitDahA3Op.AluSrl.U(4))   { out := isWord.?(srl32, srl64) }
    when(aluOp === DitDahA3Op.AluXor.U(4))   { out := xorRes }
    when(aluOp === DitDahA3Op.AluSltu.U(4))  { out := sltuRes }
    when(aluOp === DitDahA3Op.AluSlt.U(4))   { out := sltRes }
    when(aluOp === DitDahA3Op.AluSll.U(4))   { out := isWord.?(sll32, sll64) }
    when(aluOp === DitDahA3Op.AluSub.U(4))   { out := isWord.?(sub32, sub64) }
    when(aluOp === DitDahA3Op.AluAddPc.U(4)) { out := add64 }
    when(aluOp === DitDahA3Op.AluCopyB.U(4)) { out := opB }
    out

  def evalBru(
    brOp: Referable[UInt],
    pc: Referable[UInt],
    insnLen2: Referable[Bool],
    enableC: Boolean,
    predTaken: Referable[Bool],
    predTarget: Referable[UInt],
    rs1: Referable[UInt],
    rs2: Referable[UInt],
    imm: Referable[UInt]
  )(using Arena, Context, Block, InstanceContext): Referable[BruResult] =
    val stepBytes = insnLen2.?(2.U(64), 4.U(64))
    val linkPc    = (pc + stepBytes).asBits.bits(63, 0).asUInt
    val pcRel     = (pc + imm).asBits.bits(63, 0).asUInt
    val jalrSum   = (rs1 + imm).asBits.bits(63, 0)
    val jalrTgt   = (jalrSum.bits(63, 1) ## 0.B(1)).asUInt

    val isJalr = brOp === DitDahA3Op.BrJalr.U(3)

    val condTaken = Wire(Bool())
    condTaken := true.B
    when(brOp === DitDahA3Op.BrBgeu.U(3)) { condTaken := rs1 >= rs2 }
    when(brOp === DitDahA3Op.BrBltu.U(3)) { condTaken := rs1 < rs2 }
    when(brOp === DitDahA3Op.BrBge.U(3))  { condTaken := rs1.asBits.asSInt >= rs2.asBits.asSInt }
    when(brOp === DitDahA3Op.BrBlt.U(3))  { condTaken := rs1.asBits.asSInt < rs2.asBits.asSInt }
    when(brOp === DitDahA3Op.BrBne.U(3))  { condTaken := rs1 =/= rs2 }
    when(brOp === DitDahA3Op.BrBeq.U(3))  { condTaken := rs1 === rs2 }

    val targetPc   = isJalr.?(jalrTgt, pcRel)
    val misaligned = condTaken & (if enableC then targetPc.asBits.bit(0) else targetPc.asBits.bits(1, 0) =/= 0.B(2))
    val nextPc     = condTaken.?(targetPc, linkPc)
    val predWrong  = (condTaken =/= predTaken) | (condTaken & (targetPc =/= predTarget))

    val res = Wire(new BruResult)
    res.value        := linkPc
    res.nextPc       := nextPc
    res.targetPc     := targetPc
    res.taken        := condTaken
    res.mispredicted := !misaligned & predWrong
    res.trap         := misaligned
    res.trapCause    := DitDahA3Op.CauseInsnAddrMisaligned.U(4)
    res.trapTval     := targetPc
    res
