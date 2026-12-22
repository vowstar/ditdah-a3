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

    // One shared 65-bit adder/subtractor covers add, sub, slt and sltu.
    val isSub = (aluOp === DitDahA3Op.AluSub.U(4)) | (aluOp === DitDahA3Op.AluSlt.U(4)) |
      (aluOp === DitDahA3Op.AluSltu.U(4))
    val opBInv   = isSub.?(~opB.asBits, opB.asBits)
    val sum65    = ((0.B(1) ## opA.asBits).asUInt + (0.B(1) ## opBInv).asUInt +
      isSub.?(1.U(65), 0.U(65))).asBits
    val addSub64 = sum65.bits(63, 0).asUInt
    val addSub32 = signExtend32(sum65.bits(31, 0))
    // Carry out of A + ~B + 1 is set exactly when A >= B, so unsigned A < B is its inverse.
    val sltuBit = !sum65.bit(64)
    // Equal signs make signed and unsigned compare agree; unequal signs leave the negative
    // operand smaller.
    val sltBit = (opA.asBits.bit(63) === opB.asBits.bit(63)).?(sltuBit, opA.asBits.bit(63))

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

    val addRes = isWord.?(addSub32, addSub64)
    val sllRes = isWord.?(sll32, sll64)
    val srlRes = isWord.?(srl32, srl64)
    val sraRes = isWord.?(sra32, sra64)

    val xorRes  = (opA.asBits ^ opB.asBits).asUInt
    val orRes   = (opA.asBits | opB.asBits).asUInt
    val andRes  = (opA.asBits & opB.asBits).asUInt
    val sltRes  = sltBit.?(1.U(64), 0.U(64))
    val sltuRes = sltuBit.?(1.U(64), 0.U(64))

    // Balanced mux tree over aluOp[3:0]; leaf index follows the DitDahA3Op.Alu* encoding.
    require(
      DitDahA3Op.AluAdd == 0 && DitDahA3Op.AluSub == 1 && DitDahA3Op.AluSll == 2 &&
        DitDahA3Op.AluSlt == 3 && DitDahA3Op.AluSltu == 4 && DitDahA3Op.AluXor == 5 &&
        DitDahA3Op.AluSrl == 6 && DitDahA3Op.AluSra == 7 && DitDahA3Op.AluOr == 8 &&
        DitDahA3Op.AluAnd == 9 && DitDahA3Op.AluCopyB == 10 && DitDahA3Op.AluAddPc == 11,
      "DitDahA3Op.Alu* encoding mismatch"
    )
    val sel0 = aluOp.asBits.bit(0)
    val sel1 = aluOp.asBits.bit(1)
    val sel2 = aluOp.asBits.bit(2)
    val sel3 = aluOp.asBits.bit(3)

    val leaf0 = sel0.?(sltRes, sllRes)
    val leaf1 = sel0.?(xorRes, sltuRes)
    val leaf2 = sel0.?(sraRes, srlRes)
    val leaf3 = sel0.?(andRes, orRes)
    val leaf4 = sel0.?(addSub64, opB)

    val quad0 = sel1.?(leaf0, addRes)
    val quad1 = sel1.?(leaf2, leaf1)
    val quad2 = sel1.?(leaf4, leaf3)

    val half0 = sel2.?(quad1, quad0)
    val half1 = sel2.?(addRes, quad2)

    sel3.?(half1, half0)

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

    // One shared 65-bit rs1 - rs2 subtractor drives every branch predicate.
    val diff65 = ((0.B(1) ## rs1.asBits).asUInt + (0.B(1) ## ~rs2.asBits).asUInt + 1.U(65))
    // Carry out is set exactly when rs1 >= rs2, so unsigned rs1 < rs2 is its inverse.
    val ltu = !diff65.asBits.bit(64)
    val eq  = rs1 === rs2
    // Equal signs make signed and unsigned compare agree; unequal signs leave the negative
    // operand smaller.
    val lts = (rs1.asBits.bit(63) === rs2.asBits.bit(63)).?(ltu, rs1.asBits.bit(63))

    // brOp decode: Beq/Bne, Blt/Bge, Bltu/Bgeu, Jal/Jalr in brOp[2:1], polarity in brOp[0].
    require(
      DitDahA3Op.BrBeq == 0 && DitDahA3Op.BrBne == 1 && DitDahA3Op.BrBlt == 2 &&
        DitDahA3Op.BrBge == 3 && DitDahA3Op.BrBltu == 4 && DitDahA3Op.BrBgeu == 5 &&
        DitDahA3Op.BrJal == 6 && DitDahA3Op.BrJalr == 7,
      "DitDahA3Op.Br* encoding mismatch"
    )
    val brBit0 = brOp.asBits.bit(0)
    val brBit1 = brOp.asBits.bit(1)
    val brBit2 = brOp.asBits.bit(2)

    val condEqPolarity  = brBit0.?(!eq, eq)
    val condLtPolarity  = brBit0.?(!lts, lts)
    val condLtuPolarity = brBit0.?(!ltu, ltu)

    val condGroupLo = brBit1.?(condLtPolarity, condEqPolarity)
    val condGroupHi = brBit1.?(true.B, condLtuPolarity)
    val condTaken   = brBit2.?(condGroupHi, condGroupLo)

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
