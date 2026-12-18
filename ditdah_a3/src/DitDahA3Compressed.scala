// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

/** Combinational RV64C (and optional RV64D / Zcb) 16-bit to 32-bit instruction expander (returns 0 on illegal encoding). */
object DitDahA3Compressed:
  def expand(raw: Referable[UInt], enableZcb: Boolean = false, enableD: Boolean = false)(using Arena, Context, Block, InstanceContext): Referable[Bits] =
    val c         = raw.asBits
    val rd        = c.bits(11, 7)
    val rs2       = c.bits(6, 2)
    val compact   = 1.B(2) ## c.bits(9, 7)
    val target    = 1.B(2) ## c.bits(4, 2)
    val immediate = c.bit(12).?(63.B(6), 0.B(6)) ## c.bits(12, 12) ## c.bits(6, 2)
    val shift     = 0.B(6) ## c.bits(12, 12) ## c.bits(6, 2)

    def encI(d: Referable[Bits], a: Referable[Bits], imm: Referable[Bits], f: Int = 0, word: Boolean = false)(using Block) =
      imm ## a ## f.B(3) ## d ## (if word then 0x1b else 0x13).B(7)
    def encR(d: Referable[Bits], a: Referable[Bits], b: Referable[Bits], f: Referable[Bits], upper: Int = 0, word: Boolean = false)(using Block) =
      upper.B(7) ## b ## a ## f ## d ## (if word then 0x3b else 0x33).B(7)
    def encLoad(d: Referable[Bits], a: Referable[Bits], imm: Referable[Bits], f: Int, fp: Boolean = false)(using Block) =
      imm ## a ## f.B(3) ## d ## (if fp then 0x07 else 0x03).B(7)
    def encStore(a: Referable[Bits], b: Referable[Bits], imm: Referable[Bits], f: Int, fp: Boolean = false)(using Block) =
      imm.bits(11, 5) ## b ## a ## f.B(3) ## imm.bits(4, 0) ## (if fp then 0x27 else 0x23).B(7)

    val out = Wire(Bits(32))
    out := 0.B(32)

    // Quadrant 00
    when(c.bits(1, 0) === 0.B(2)) {
      val spOffset = 0.B(2) ## c.bits(10, 7) ## c.bits(12, 11) ## c.bits(5, 5) ## c.bits(6, 6) ## 0.B(2)
      when((c.bits(15, 13) === 0.B(3)) & (spOffset =/= 0.B(12))) { out := encI(target, 2.B(5), spOffset) }
      val offW = 0.B(5) ## c.bits(5, 5) ## c.bits(12, 10) ## c.bits(6, 6) ## 0.B(2)
      val offD = 0.B(4) ## c.bits(6, 5) ## c.bits(12, 10) ## 0.B(3)
      if enableD then
        when(c.bits(15, 13) === 1.B(3)) { out := encLoad(target, compact, offD, 3, fp = true) }
        when(c.bits(15, 13) === 5.B(3)) { out := encStore(compact, target, offD, 3, fp = true) }
      when(c.bits(15, 13) === 2.B(3)) { out := encLoad(target, compact, offW, 2) }
      when(c.bits(15, 13) === 3.B(3)) { out := encLoad(target, compact, offD, 3) }
      when(c.bits(15, 13) === 6.B(3)) { out := encStore(compact, target, offW, 2) }
      when(c.bits(15, 13) === 7.B(3)) { out := encStore(compact, target, offD, 3) }
      if enableZcb then
        val offB = 0.B(10) ## c.bits(5, 5) ## c.bits(6, 6)
        val offH = 0.B(10) ## c.bits(5, 5) ## 0.B(1)
        when(c.bits(15, 10) === 0x20.B(6)) { out := encLoad(target, compact, offB, 4) }
        when((c.bits(15, 10) === 0x21.B(6)) & !c.bit(6)) { out := encLoad(target, compact, offH, 5) }
        when((c.bits(15, 10) === 0x21.B(6)) & c.bit(6)) { out := encLoad(target, compact, offH, 1) }
        when(c.bits(15, 10) === 0x22.B(6)) { out := encStore(compact, target, offB, 0) }
        when((c.bits(15, 10) === 0x23.B(6)) & !c.bit(6)) { out := encStore(compact, target, offH, 1) }
    }

    // Quadrant 01
    when(c.bits(1, 0) === 1.B(2)) {
      when(c.bits(15, 13) === 0.B(3)) { out := encI(rd, rd, immediate) }
      when((c.bits(15, 13) === 1.B(3)) & (rd =/= 0.B(5))) { out := encI(rd, rd, immediate, word = true) }
      when(c.bits(15, 13) === 2.B(3)) { out := encI(rd, 0.B(5), immediate) }
      when((c.bits(15, 13) === 3.B(3)) & (immediate =/= 0.B(12))) {
        out := (c.bit(12).?(((BigInt(1) << 15) - 1).B(15), 0.B(15)) ## c.bits(6, 2) ## rd ## 0x37.B(7))
        when(rd === 2.B(5)) {
          val offset = c.bit(12).?(7.B(3), 0.B(3)) ## c.bits(4, 3) ## c.bits(5, 5) ## c.bits(2, 2) ## c.bits(6, 6) ## 0.B(4)
          out := encI(rd, rd, offset)
        }
      }
      // Zcmop: c.mop.1/3/5/7/9/11/13/15 expand to ADDI x0, x0, 0.
      when((c.bits(15, 11) === 0x0c.B(5)) & c.bit(7) & (c.bits(6, 2) === 0.B(5))) {
        out := encI(0.B(5), 0.B(5), 0.B(12))
      }
      when(c.bits(15, 13) === 4.B(3)) {
        when(c.bits(11, 10) === 0.B(2)) { out := encI(compact, compact, shift, 5) }
        when(c.bits(11, 10) === 1.B(2)) { out := encI(compact, compact, 0x10.B(6) ## shift.bits(5, 0), 5) }
        when(c.bits(11, 10) === 2.B(2)) { out := encI(compact, compact, immediate, 7) }
        when(c.bits(11, 10) === 3.B(2)) {
          val fn = Wire(Bits(3))
          fn := 0.B(3)
          when(c.bits(6, 5) === 1.B(2)) { fn := 4.B(3) }
          when(c.bits(6, 5) === 2.B(2)) { fn := 6.B(3) }
          when(c.bits(6, 5) === 3.B(2)) { fn := 7.B(3) }
          when(!c.bit(12)) {
            out := encR(compact, compact, target, fn)
            when(c.bits(6, 5) === 0.B(2)) { out := encR(compact, compact, target, fn, 32) }
          }
          when(c.bit(12) & !c.bit(6)) {
            out := encR(compact, compact, target, 0.B(3), word = true)
            when(!c.bit(5)) { out := encR(compact, compact, target, 0.B(3), 32, word = true) }
          }
          if enableZcb then
            when(c.bit(12) & (c.bits(6, 5) === 2.B(2))) {
              out := encR(compact, compact, target, 0.B(3), upper = 1)
            }
            when(c.bit(12) & (c.bits(6, 5) === 3.B(2))) {
              when(c.bits(4, 2) === 0.B(3)) { out := encI(compact, compact, 0x0ff.B(12), f = 7) }
              when(c.bits(4, 2) === 1.B(3)) { out := encI(compact, compact, 0x604.B(12), f = 1) }
              when(c.bits(4, 2) === 2.B(3)) { out := encR(compact, compact, 0.B(5), 4.B(3), upper = 4, word = true) }
              when(c.bits(4, 2) === 3.B(3)) { out := encI(compact, compact, 0x605.B(12), f = 1) }
              when(c.bits(4, 2) === 4.B(3)) { out := encR(compact, compact, 0.B(5), 0.B(3), upper = 4, word = true) }
              when(c.bits(4, 2) === 5.B(3)) { out := encI(compact, compact, 0xfff.B(12), f = 4) }
            }
        }
      }
      when(c.bits(15, 13) === 5.B(3)) {
        val offset = c.bits(12, 12) ## c.bits(8, 8) ## c.bits(10, 9) ## c.bits(6, 6) ## c.bits(7, 7) ## c.bits(2, 2) ## c.bits(11, 11) ## c.bits(5, 3) ## 0.B(1)
        val full   = c.bit(12).?(511.B(9), 0.B(9)) ## offset
        out := full.bits(20, 20) ## full.bits(10, 1) ## full.bits(11, 11) ## full.bits(19, 12) ## 0.B(5) ## 0x6f.B(7)
      }
      when((c.bits(15, 13) === 6.B(3)) | (c.bits(15, 13) === 7.B(3))) {
        val offset = c.bit(12).?(31.B(5), 0.B(5)) ## c.bits(6, 5) ## c.bits(2, 2) ## c.bits(11, 10) ## c.bits(4, 3) ## 0.B(1)
        out := offset.bits(12, 12) ## offset.bits(10, 5) ## 0.B(5) ## compact ## (0.B(2) ## c.bits(13, 13)) ## offset.bits(4, 1) ## offset.bits(11, 11) ## 0x63.B(7)
      }
    }

    // Quadrant 10
    when(c.bits(1, 0) === 2.B(2)) {
      when(c.bits(15, 13) === 0.B(3)) { out := encI(rd, rd, shift, 1) }
      val ldOffW = 0.B(4) ## c.bits(3, 2) ## c.bits(12, 12) ## c.bits(6, 4) ## 0.B(2)
      val ldOffD = 0.B(3) ## c.bits(4, 2) ## c.bits(12, 12) ## c.bits(6, 5) ## 0.B(3)
      if enableD then
        when(c.bits(15, 13) === 1.B(3)) { out := encLoad(rd, 2.B(5), ldOffD, 3, fp = true) }
      when((c.bits(15, 13) === 2.B(3)) & (rd =/= 0.B(5))) { out := encLoad(rd, 2.B(5), ldOffW, 2) }
      when((c.bits(15, 13) === 3.B(3)) & (rd =/= 0.B(5))) { out := encLoad(rd, 2.B(5), ldOffD, 3) }
      val stOffW = 0.B(4) ## c.bits(8, 7) ## c.bits(12, 9) ## 0.B(2)
      val stOffD = 0.B(3) ## c.bits(9, 7) ## c.bits(12, 10) ## 0.B(3)
      if enableD then
        when(c.bits(15, 13) === 5.B(3)) { out := encStore(2.B(5), rs2, stOffD, 3, fp = true) }
      when(c.bits(15, 13) === 6.B(3)) { out := encStore(2.B(5), rs2, stOffW, 2) }
      when(c.bits(15, 13) === 7.B(3)) { out := encStore(2.B(5), rs2, stOffD, 3) }
      when(c.bits(15, 13) === 4.B(3)) {
        when(rs2 =/= 0.B(5)) { out := encR(rd, c.bit(12).?(rd, 0.B(5)), rs2, 0.B(3)) }
        when((rs2 === 0.B(5)) & (rd =/= 0.B(5))) { out := 0.B(12) ## rd ## 0.B(3) ## (0.B(4) ## c.bits(12, 12)) ## 0x67.B(7) }
        when(c.bit(12) & (rs2 === 0.B(5)) & (rd === 0.B(5))) { out := 0x00100073.B(32) }
      }
    }
    out
