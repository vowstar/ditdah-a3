// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

/** Hardware fault-injection input for SECDED ECC and RERI verification. */
class DitDahA3EccInject extends Bundle:
  val valid    = Aligned(Bool())
  val data     = Aligned(UInt(64))
  val flipMask = Aligned(UInt(72))
  val addr     = Aligned(UInt(64))
  val sourceId = Aligned(UInt(8))

/** Decoded result of a 72-bit SECDED Hamming(72,64) codeword. */
final case class EccDecodeResult(
  data: Referable[UInt],
  check: Referable[UInt],
  codeword: Referable[UInt],
  syndrome: Referable[UInt],
  sbe: Referable[Bool],
  dbe: Referable[Bool]
)

/** Balanced odd-weight-column Hsiao SECDED Hamming(72,64) combinational codec. */
object DitDahA3EccCodec:
  private val dataColumns64: Seq[Int] =
    val w3 = (0 until 256).filter(v => Integer.bitCount(v) == 3)
    val w5 = (0 until 8).map { i =>
      val clearMask = (1 << i) | (1 << ((i + 1) % 8)) | (1 << ((i + 3) % 8))
      0xff ^ clearMask
    }
    val cols = w3 ++ w5
    require(
      cols.size == 64 &&
        cols.distinct.size == 64 &&
        cols.forall(c => (Integer.bitCount(c) & 1) == 1 && Integer.bitCount(c) >= 3),
      "SECDED(72,64) H-matrix requires 64 distinct odd-weight columns of weight >= 3"
    )
    cols

  private def xorTree(bits: Seq[Referable[Bool]])(using
    Arena, Context, Block, InstanceContext
  ): Referable[Bool] =
    if bits.isEmpty then false.B
    else if bits.size == 1 then bits.head
    else
      val (left, right) = bits.splitAt(bits.size / 2)
      xorTree(left) ^ xorTree(right)

  private def orTree(bits: Seq[Referable[Bool]])(using
    Arena, Context, Block, InstanceContext
  ): Referable[Bool] =
    if bits.isEmpty then false.B
    else if bits.size == 1 then bits.head
    else
      val (left, right) = bits.splitAt(bits.size / 2)
      orTree(left) | orTree(right)

  private def packBits(bits: Seq[Referable[Bool]])(using
    Arena, Context, Block, InstanceContext
  ): Referable[UInt] =
    bits.reverse.map[Referable[Bits]](_.asBits).reduce(_ ## _).asUInt

  /** Compute 8 SECDED check bits for a 64-bit data word. */
  def encodeCheck64(data: Referable[UInt])(using
    Arena, Context, Block, InstanceContext
  ): Referable[UInt] =
    val dBits = data.asBits
    val checks = (0 until 8).map { r =>
      val rowInputs = (0 until 64).collect { case j if ((dataColumns64(j) >> r) & 1) == 1 => dBits.bit(j) }
      xorTree(rowInputs)
    }
    packBits(checks)

  /** Encode 64-bit data into a 72-bit SECDED codeword: {check[7:0], data[63:0]}. */
  def encode64(data: Referable[UInt])(using
    Arena, Context, Block, InstanceContext
  ): Referable[UInt] =
    val check = encodeCheck64(data)
    (check.asBits ## data.asBits).asUInt

  /** Decode 64-bit data and 8-bit check bits with single-bit correction and double-bit detection. */
  def decode64(dataIn: Referable[UInt], checkIn: Referable[UInt])(using
    Arena, Context, Block, InstanceContext
  ): EccDecodeResult =
    val dBits = dataIn.asBits
    val cBits = checkIn.asBits
    val synBits = (0 until 8).map { r =>
      val rowInputs = (0 until 64).collect { case j if ((dataColumns64(j) >> r) & 1) == 1 => dBits.bit(j) } :+ cBits.bit(r)
      xorTree(rowInputs)
    }
    val syndrome  = packBits(synBits)
    // All 72 H-matrix columns have odd weight, so XOR(syndrome) equals overall codeword parity.
    val oddParity = xorTree(synBits)
    val anyErr    = orTree(synBits)
    val sbe       = anyErr & oddParity
    val dbe       = anyErr & !oddParity

    val low       = syndrome.asBits.bits(3, 0)
    val high      = syndrome.asBits.bits(7, 4)
    val lowMatch  = Seq.tabulate(16)(k => low === k.B(4))
    val highMatch = Seq.tabulate(16)(k => high === k.B(4))
    def hit(column: Int): Referable[Bool] = lowMatch(column & 15) & highMatch(column >> 4)

    val corrData  = packBits((0 until 64).map(j => dBits.bit(j) ^ hit(dataColumns64(j))))
    val corrCheck = packBits((0 until 8).map(r => cBits.bit(r) ^ hit(1 << r)))
    val corrCw    = (corrCheck.asBits ## corrData.asBits).asUInt
    EccDecodeResult(corrData, corrCheck, corrCw, syndrome, sbe, dbe)

  /** Decode a packed 72-bit codeword {check[7:0], data[63:0]}. */
  def decode72(codeword: Referable[UInt])(using
    Arena, Context, Block, InstanceContext
  ): EccDecodeResult =
    val cwBits = codeword.asBits
    decode64(cwBits.bits(63, 0).asUInt, cwBits.bits(71, 64).asUInt)

class DitDahA3EccIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock       = Flipped(Clock())
  val reset       = Flipped(Reset())
  val encData     = Flipped(UInt(64))
  val encCheck    = Aligned(UInt(8))
  val encCodeword = Aligned(UInt(72))
  val decCodeword = Flipped(UInt(72))
  val decData     = Aligned(UInt(64))
  val decCheck    = Aligned(UInt(8))
  val syndrome    = Aligned(UInt(8))
  val sbe         = Aligned(Bool())
  val dbe         = Aligned(Bool())

@generator
object DitDahA3Ecc
    extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3EccIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3Ecc"

  private def weightFlags(bits: Seq[Referable[Bool]])(using
    Arena, Context, Block, InstanceContext
  ): (Referable[Bool], Referable[Bool], Referable[Bool]) =
    if bits.isEmpty then (false.B, false.B, false.B)
    else if bits.size == 1 then (bits.head, false.B, false.B)
    else
      val (left, right) = bits.splitAt(bits.size / 2)
      val (a1, a2, a3) = weightFlags(left)
      val (b1, b2, b3) = weightFlags(right)
      (a1 | b1, a2 | b2 | (a1 & b1), a3 | b3 | (a2 & b1) | (a1 & b2))

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3EccIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val encChk = DitDahA3EccCodec.encodeCheck64(io.encData)
    val encCw  = (encChk.asBits ## io.encData.asBits).asUInt
    val dec    = DitDahA3EccCodec.decode72(io.decCodeword)

    io.encCheck    := encChk
    io.encCodeword := encCw
    io.decData     := dec.data
    io.decCheck    := dec.check
    io.syndrome    := dec.syndrome
    io.sbe         := dec.sbe
    io.dbe         := dec.dbe

    DitDahA3Formal.safety(parameter) {
      val errCw    = (io.decCodeword.asBits ^ encCw.asBits).asUInt
      val errBits  = (0 until 72).map(errCw.asBits.bit)
      val (ge1, ge2, ge3) = weightFlags(errBits)
      val weight0  = !ge1
      val weight1  = ge1 & !ge2
      val weight2  = ge2 & !ge3
      val zeroData = io.encData === 0.U(64)

      // GF(2) linearity across all 2^64 codewords: syndrome, flags, and correction depend only on errCw.
      val errDec = DitDahA3EccCodec.decode72(errCw)
      val linearOk = (dec.syndrome === errDec.syndrome) &
        (dec.sbe === errDec.sbe) &
        (dec.dbe === errDec.dbe) &
        ((dec.data.asBits ^ io.encData.asBits).asUInt === errDec.data) &
        ((dec.check.asBits ^ encChk.asBits).asUInt === errDec.check)

      DitDahA3Formal.assertActive(!(dec.sbe & dec.dbe), "ecc_sbe_dbe_mutex")
      DitDahA3Formal.assertActive(linearOk, "ecc_gf2_linearity_all_data")
      DitDahA3Formal.assertActive(
        !weight0 | (!dec.sbe & !dec.dbe & (dec.syndrome === 0.U(8)) &
          (dec.data === io.encData) & (dec.check === encChk)),
        "ecc_zero_flip_clean"
      )
      DitDahA3Formal.assertActive(
        !(zeroData & weight1) | (dec.sbe & !dec.dbe & (dec.syndrome =/= 0.U(8)) &
          (dec.data === io.encData) & (dec.check === encChk)),
        "ecc_any_single_bit_flip_corrected"
      )
      DitDahA3Formal.assertActive(
        !(zeroData & weight2) | (!dec.sbe & dec.dbe & (dec.syndrome =/= 0.U(8))),
        "ecc_any_double_bit_flip_detected"
      )
    }

    DitDahA3Formal.cover(parameter) {
      val errCw   = io.decCodeword.asBits ^ encCw.asBits
      val errBits = (0 until 72).map(errCw.bit)
      val (ge1, ge2, ge3) = weightFlags(errBits)
      val weight0 = !ge1
      val weight1 = ge1 & !ge2
      val weight2 = ge2 & !ge3
      DitDahA3Formal.coverActive(weight0 & (io.encData =/= 0.U(64)), "ecc_cover_zero_flip")
      DitDahA3Formal.coverActive(weight1 & (errCw.bits(63, 0) =/= 0.B(64)), "ecc_cover_sbe_data")
      DitDahA3Formal.coverActive(weight1 & (errCw.bits(71, 64) =/= 0.B(8)), "ecc_cover_sbe_check")
      DitDahA3Formal.coverActive(weight2 & dec.dbe, "ecc_cover_dbe")
    }
