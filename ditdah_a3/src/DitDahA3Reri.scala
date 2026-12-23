// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import com.vowstar.ditdah.a3.protocol.*
import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

/** Hardware error event delivered to a RERI 1.0 error record. */
class DitDahA3ReriEvent extends Bundle:
  val valid       = Aligned(Bool())
  val uncorrected = Aligned(Bool())
  val addrValid   = Aligned(Bool())
  val addr        = Aligned(UInt(64))
  val syndrome    = Aligned(UInt(8))
  val errorCode   = Aligned(UInt(8))
  val sourceId    = Aligned(UInt(8))

class DitDahA3ReriIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  private val nRecords = math.max(1, parameter.reriRecords)
  val clock        = Flipped(Clock())
  val reset        = Flipped(Reset())
  val axi          = Flipped(new AxiBundle(parameter.axi5Parameter.toAxi4Parameter))
  val errorIn      = Flipped(Vec(nRecords, new DitDahA3ReriEvent))
  val ceIrq        = Aligned(Bool())
  val ueFatal      = Aligned(Bool())
  val validSummary = Aligned(UInt(nRecords))

/** Standard RISC-V RAS Error-Record Register Interface (RERI 1.0) AXI4 MMIO bank.
  *
  * Register map (12-bit offset from bank base, 64-bit registers, 32/64-bit AXI4 access):
  * - 0x000               : vendor_imp_id (RO)
  * - 0x008               : bank_info     (RO: version=1, n_err_recs)
  * - 0x010               : valid_summary (RO: bit 0 = 1, bit i+1 = status_i.v)
  * - 0x040 + i*0x40 + 00 : control_i     (else, cece, ces, ues, sinv, srdp)
  * - 0x040 + i*0x40 + 08 : status_i      (v, ce, ue, mo, iv, av, ceco, rdip, ec, cec)
  * - 0x040 + i*0x40 + 10 : addr_i        (RO: captured physical address)
  * - 0x040 + i*0x40 + 18 : info_i        (RO: syndrome, errorCode, sourceId, ceCount, ueCount)
  */
@generator
object DitDahA3Reri
    extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3ReriIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3Reri"

  private def orTreeBits(items: Seq[Referable[Bits]], width: Int)(using
    Arena, Context, Block, InstanceContext
  ): Referable[Bits] =
    if items.isEmpty then 0.B(width)
    else if items.size == 1 then items.head
    else
      val (left, right) = items.splitAt(items.size / 2)
      orTreeBits(left, width) | orTreeBits(right, width)

  private def orTreeBool(items: Seq[Referable[Bool]])(using
    Arena, Context, Block, InstanceContext
  ): Referable[Bool] =
    if items.isEmpty then false.B
    else if items.size == 1 then items.head
    else
      val (left, right) = items.splitAt(items.size / 2)
      orTreeBool(left) | orTreeBool(right)

  private def satInc16(v: Referable[UInt])(using
    Arena, Context, Block, InstanceContext
  ): Referable[UInt] =
    val lo     = v.asBits.bits(7, 0).asUInt
    val hi     = v.asBits.bits(15, 8).asUInt
    val loAll1 = lo === 0xff.U(8)
    val hiAll1 = hi === 0xff.U(8)
    val loNext = (lo + 1.U(8)).asBits.bits(7, 0)
    val hiInc  = (hi + 1.U(8)).asBits.bits(7, 0)
    val hiNext = loAll1.?(hiInc, hi.asBits)
    (loAll1 & hiAll1).?(0xffff.U(16), (hiNext ## loNext).asUInt)

  def architecture(parameter: DitDahA3Parameter) =
    val nRecords = math.max(1, parameter.reriRecords)
    val io       = summon[Interface[DitDahA3ReriIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val axiP       = parameter.axi5Parameter.toAxi4Parameter
    val busBits    = axiP.dataBits
    val busBytes   = busBits / 8
    val busShift   = Integer.numberOfTrailingZeros(busBytes)
    val wordCount  = busBits / 32
    val wordShift  = math.max(1, Integer.numberOfTrailingZeros(wordCount))
    val dwordCount = busBits / 64
    val dwordShift = math.max(1, Integer.numberOfTrailingZeros(dwordCount))

    // Control defaults: logging enabled, CE counter enabled, CE->IRQ(1), UE->Fatal/RNMI(2).
    val ctrlLogEn   = Seq.fill(nRecords)(RegInit(true.B))
    val ctrlCeCntEn = Seq.fill(nRecords)(RegInit(true.B))
    val ctrlCes     = Seq.fill(nRecords)(RegInit(1.U(2)))
    val ctrlUes     = Seq.fill(nRecords)(RegInit(2.U(2)))

    val stV     = Seq.fill(nRecords)(RegInit(false.B))
    val stRdip  = Seq.fill(nRecords)(RegInit(false.B))
    val stCeco  = Seq.fill(nRecords)(RegInit(false.B))
    val stCe    = Seq.fill(nRecords)(RegInit(false.B))
    val stUe    = Seq.fill(nRecords)(RegInit(false.B))
    val stMo    = Seq.fill(nRecords)(RegInit(false.B))
    val stAv    = Seq.fill(nRecords)(RegInit(false.B))
    val stIv    = Seq.fill(nRecords)(RegInit(false.B))
    val stEc    = Seq.fill(nRecords)(RegInit(0.U(8)))
    val stSrc   = Seq.fill(nRecords)(RegInit(0.U(8)))
    val stSyn   = Seq.fill(nRecords)(RegInit(0.U(8)))
    val stAddr  = Seq.fill(nRecords)(RegInit(0.U(64)))
    val ceCount = Seq.fill(nRecords)(RegInit(0.U(16)))
    val ueCount = Seq.fill(nRecords)(RegInit(0.U(16)))

    // 4-state AXI4 slave FSM: 0=IDLE, 1=WAIT_W, 2=SEND_B, 3=SEND_R
    val sIdle  = 0.U(2)
    val sWaitW = 1.U(2)
    val sSendB = 2.U(2)
    val sSendR = 3.U(2)

    val state     = RegInit(0.U(2))
    val addrReg   = RegInit(0.U(12))
    val idReg     = RegInit(0.U(axiP.idBits))
    val sizeReg   = RegInit(3.U(3))
    val beatsLeft = RegInit(0.U(8))
    val burstErr  = RegInit(false.B)
    val rDataReg  = RegInit(0.U(busBits))
    val respErr   = RegInit(false.B)

    def extractWord32(data: Referable[UInt], addr: Referable[UInt])(using Block): Wire[UInt] =
      val lane = addr.asBits.bits(busShift - 1, 2).asUInt
      val out  = Wire(UInt(32)); out := 0.U(32)
      for w <- 0 until wordCount do
        when(lane === w.U(wordShift)) { out := data.asBits.bits(32 * w + 31, 32 * w).asUInt }
      out

    def extractStrb4(strb: Referable[UInt], addr: Referable[UInt])(using Block): Wire[UInt] =
      val lane = addr.asBits.bits(busShift - 1, 2).asUInt
      val out  = Wire(UInt(4)); out := 0.U(4)
      for w <- 0 until wordCount do
        when(lane === w.U(wordShift)) { out := strb.asBits.bits(4 * w + 3, 4 * w).asUInt }
      out

    def extractDword64(data: Referable[UInt], addr: Referable[UInt])(using Block): Wire[UInt] =
      val out = Wire(UInt(64)); out := data.asBits.bits(63, 0).asUInt
      if dwordCount > 1 then
        val lane = addr.asBits.bits(busShift - 1, 3).asUInt
        for d <- 0 until dwordCount do
          when(lane === d.U(dwordShift)) { out := data.asBits.bits(64 * d + 63, 64 * d).asUInt }
      out

    def extractStrb8(strb: Referable[UInt], addr: Referable[UInt])(using Block): Wire[UInt] =
      val out = Wire(UInt(8)); out := strb.asBits.bits(7, 0).asUInt
      if dwordCount > 1 then
        val lane = addr.asBits.bits(busShift - 1, 3).asUInt
        for d <- 0 until dwordCount do
          when(lane === d.U(dwordShift)) { out := strb.asBits.bits(8 * d + 7, 8 * d).asUInt }
      out

    def placeWord32(word: Referable[UInt], addr: Referable[UInt])(using Block): Wire[UInt] =
      val lane = addr.asBits.bits(busShift - 1, 2).asUInt
      val out  = Wire(UInt(busBits)); out := 0.U(busBits)
      for w <- 0 until wordCount do
        when(lane === w.U(wordShift)) {
          val hiBits = busBits - 32 * (w + 1)
          val loBits = 32 * w
          val placed = (hiBits > 0, loBits > 0) match
            case (true, true)   => (0.B(hiBits) ## word.asBits ## 0.B(loBits)).asUInt
            case (true, false)  => (0.B(hiBits) ## word.asBits).asUInt
            case (false, true)  => (word.asBits ## 0.B(loBits)).asUInt
            case (false, false) => word
          out := placed
        }
      out

    def placeDword64(dword: Referable[UInt], addr: Referable[UInt])(using Block): Wire[UInt] =
      val out = Wire(UInt(busBits)); out := 0.U(busBits)
      if dwordCount == 1 then
        out := dword
      else
        val lane = addr.asBits.bits(busShift - 1, 3).asUInt
        for d <- 0 until dwordCount do
          when(lane === d.U(dwordShift)) {
            val hiBits = busBits - 64 * (d + 1)
            val loBits = 64 * d
            val placed = (hiBits > 0, loBits > 0) match
              case (true, true)   => (0.B(hiBits) ## dword.asBits ## 0.B(loBits)).asUInt
              case (true, false)  => (0.B(hiBits) ## dword.asBits).asUInt
              case (false, true)  => (dword.asBits ## 0.B(loBits)).asUInt
              case (false, false) => dword
            out := placed
          }
      out

    val axi = io.axi
    val acceptWrite = !io.reset.asBool & (state === sIdle) & axi.aw.valid
    val acceptRead  = !io.reset.asBool & (state === sIdle) & !axi.aw.valid & axi.ar.valid
    axi.aw.ready := !io.reset.asBool & (state === sIdle)
    axi.ar.ready := !io.reset.asBool & (state === sIdle) & !axi.aw.valid
    axi.w.ready  := !io.reset.asBool & ((state === sWaitW) | acceptWrite)

    val writeNowSame = acceptWrite & axi.w.valid & axi.w.bits.last & (axi.aw.bits.len === 0.U(8))
    val writeNowWait = (state === sWaitW) & axi.w.valid & axi.w.bits.last & !burstErr
    val writeExec    = writeNowSame | writeNowWait
    val readExec     = acceptRead & (axi.ar.bits.len === 0.U(8))

    val activeAddr = writeNowSame.?(axi.aw.bits.addr.asBits.bits(11, 0).asUInt,
      writeNowWait.?(addrReg, axi.ar.bits.addr.asBits.bits(11, 0).asUInt))
    val activeSize = writeNowSame.?(axi.aw.bits.size,
      writeNowWait.?(sizeReg, axi.ar.bits.size))
    val wWord32  = extractWord32(axi.w.bits.data, activeAddr)
    val wStrb4   = extractStrb4(axi.w.bits.strb, activeAddr)
    val wDword64 = extractDword64(axi.w.bits.data, activeAddr)
    val wStrb8   = extractStrb8(axi.w.bits.strb, activeAddr)

    val isWord    = (activeSize === 2.U(3)) & (activeAddr.asBits.bits(1, 0) === 0.B(2)) & (!writeExec | (wStrb4 === 15.U(4)))
    val isDword   = (activeSize === 3.U(3)) & (activeAddr.asBits.bits(2, 0) === 0.B(3)) & (!writeExec | (wStrb8 === 255.U(8)))
    val permitted = isWord | isDword
    val upperHalf = isWord & activeAddr.asBits.bit(2)
    val doWrite   = writeExec & permitted

    val summaryBits = stV.reverse.map[Referable[Bits]](_.asBits).reduce(_ ## _).asUInt
    io.validSummary := summaryBits

    val vendorImpId    = BigInt("0000010000030001", 16).B(64)
    val bankInfo       = ((BigInt(1) << 56) | (BigInt(nRecords) << 16)).B(64)
    val summaryPacked  = summaryBits.asBits ## 1.B(1)
    val validSummary64 = if nRecords == 63 then summaryPacked else 0.B(63 - nRecords) ## summaryPacked

    val offBits  = activeAddr.asBits
    val blockIdx = offBits.bits(11, 6)
    val inLow4   = !offBits.bit(5)
    val fieldSel = offBits.bits(4, 3)

    val isHeaderBlock = (blockIdx === 0.B(6)) & inLow4
    val hitVendor     = isHeaderBlock & (fieldSel === 0.B(2))
    val hitBankInfo   = isHeaderBlock & (fieldSel === 1.B(2))
    val hitValidSum   = isHeaderBlock & (fieldSel === 2.B(2))
    val hdrWord = hitVendor.?(vendorImpId, 0.B(64)) |
      hitBankInfo.?(bankInfo, 0.B(64)) |
      hitValidSum.?(validSummary64, 0.B(64))

    val invalidate = Wire(Vec(nRecords, Bool()))
    val hwLogged   = Wire(Vec(nRecords, Bool()))
    val writeLo32  = isWord.?(wWord32.asBits, wDword64.asBits.bits(31, 0))
    val writeHi32  = isWord.?(wWord32.asBits, wDword64.asBits.bits(63, 32))

    val recReadTerms = scala.collection.mutable.ArrayBuffer[Referable[Bits]](hdrWord)

    for i <- 0 until nRecords do
      val ctrlReg = 0.B(56) ## ctrlUes(i).asBits ## 0.B(2) ## ctrlCes(i).asBits ## ctrlCeCntEn(i).asBits ## ctrlLogEn(i).asBits
      val statusReg = ceCount(i).asBits ## 0.B(16) ## stEc(i).asBits ##
        stRdip(i).asBits ## 0.B(1) ## stCeco(i).asBits ## 0.B(5) ##
        0.B(3) ## stAv(i).asBits ## stIv(i).asBits ## 0.B(4) ## stMo(i).asBits ##
        0.B(2) ## stUe(i).asBits ## 0.B(1) ## stCe(i).asBits ## stV(i).asBits
      val infoReg = ueCount(i).asBits ## ceCount(i).asBits ## 0.B(8) ## stSrc(i).asBits ## stEc(i).asBits ## stSyn(i).asBits

      val hitRec    = (blockIdx === (i + 1).B(6)) & inLow4
      val hitCtrl   = hitRec & (fieldSel === 0.B(2))
      val hitStatus = hitRec & (fieldSel === 1.B(2))
      val recWord = fieldSel.bit(1).?(
        fieldSel.bit(0).?(infoReg, stAddr(i).asBits),
        fieldSel.bit(0).?(statusReg, ctrlReg)
      )
      recReadTerms += hitRec.?(recWord, 0.B(64))

      val wrCtrlLo = doWrite & hitCtrl & !upperHalf
      when(wrCtrlLo) {
        val cesIn = writeLo32.bits(3, 2)
        val uesIn = writeLo32.bits(7, 6)
        ctrlLogEn(i)   := writeLo32.bit(0)
        ctrlCeCntEn(i) := writeLo32.bit(1)
        ctrlCes(i)     := (cesIn === 3.B(2)).?(0.U(2), cesIn.asUInt)
        ctrlUes(i)     := (uesIn === 3.B(2)).?(0.U(2), uesIn.asUInt)
      }

      val wrCtrlHi = doWrite & hitCtrl & (isDword | upperHalf)
      val srdp     = wrCtrlHi & writeHi32.bit(17)
      val sinv     = wrCtrlHi & writeHi32.bit(16)
      invalidate(i) := sinv & (stRdip(i) | srdp)
      val clrV     = invalidate(i)

      val ev     = io.errorIn(i)
      hwLogged(i) := ev.valid & ctrlLogEn(i)
      val logEvt = hwLogged(i)
      val logCe  = logEvt & !ev.uncorrected
      val logUe  = logEvt & ev.uncorrected

      val vSurvive       = stV(i) & !clrV
      val capturePayload = logEvt & (!vSurvive | (!stUe(i) & ev.uncorrected))
      val sameSeverity   = logEvt & (stUe(i) === ev.uncorrected)
      stV(i)    := vSurvive | logEvt
      stRdip(i) := logEvt.?(!vSurvive, stRdip(i) | srdp)
      stCe(i)   := (vSurvive & stCe(i)) | logCe
      stUe(i)   := (vSurvive & stUe(i)) | logUe
      stMo(i)   := vSurvive & !capturePayload & (stMo(i) | sameSeverity)
      stAv(i)   := capturePayload.?(ev.addrValid, vSurvive & stAv(i))
      stIv(i)   := capturePayload | (vSurvive & stIv(i))

      when(capturePayload) {
        stEc(i)   := ev.errorCode
        stSrc(i)  := ev.sourceId
        stSyn(i)  := ev.syndrome
        stAddr(i) := ev.addrValid.?(ev.addr, 0.U(64))
      }.otherwise {
        when(clrV) {
          stEc(i)   := 0.U(8)
          stSrc(i)  := 0.U(8)
          stSyn(i)  := 0.U(8)
          stAddr(i) := 0.U(64)
        }
      }

      when(doWrite & hitStatus & !stV(i) & !logEvt) {
        when(!upperHalf) { stCeco(i) := writeLo32.bit(21) }
        when(isDword | upperHalf) { ceCount(i) := writeHi32.bits(31, 16).asUInt }
      }
      when(logCe & ctrlCeCntEn(i)) {
        ceCount(i) := (ceCount(i) + 1.U(16)).asBits.bits(15, 0).asUInt
        when(ceCount(i) === 0xffff.U(16)) { stCeco(i) := true.B }
      }
      when(logUe) {
        ueCount(i) := clrV.?(1.U(16), satInc16(ueCount(i)))
      }.otherwise {
        when(clrV) { ueCount(i) := 0.U(16) }
      }

    val readVal64 = orTreeBits(recReadTerms.toSeq, 64).asUInt
    val readWord32 = upperHalf.?(readVal64.asBits.bits(63, 32).asUInt, readVal64.asBits.bits(31, 0).asUInt)
    val placedRead = isWord.?(placeWord32(readWord32, activeAddr), placeDword64(readVal64, activeAddr))

    val ceSignal = (0 until nRecords).map(i => ctrlCeCntEn(i).?(stCeco(i), stV(i) & stCe(i)))
    def signalLevel(level: Int): Referable[Bool] = orTreeBool((0 until nRecords).map { i =>
      (ceSignal(i) & (ctrlCes(i) === level.U(2))) | (stV(i) & stUe(i) & (ctrlUes(i) === level.U(2)))
    })
    io.ceIrq   := signalLevel(1)
    io.ueFatal := signalLevel(2)

    when(state === sIdle) {
      when(acceptWrite) {
        val wBurst = axi.aw.bits.len =/= 0.U(8)
        addrReg  := axi.aw.bits.addr.asBits.bits(11, 0).asUInt
        idReg    := axi.aw.bits.id
        sizeReg  := axi.aw.bits.size
        burstErr := wBurst
        when(axi.w.valid & axi.w.bits.last) {
          respErr := wBurst | !permitted
          state   := sSendB
        }.otherwise {
          state := sWaitW
        }
      }.otherwise {
        when(acceptRead) {
          val rBurst = axi.ar.bits.len =/= 0.U(8)
          addrReg   := axi.ar.bits.addr.asBits.bits(11, 0).asUInt
          idReg     := axi.ar.bits.id
          sizeReg   := axi.ar.bits.size
          beatsLeft := axi.ar.bits.len
          burstErr  := rBurst
          respErr   := rBurst | !permitted
          rDataReg  := (!rBurst & permitted).?(placedRead, 0.U(busBits))
          state     := sSendR
        }
      }
    }
    when(state === sWaitW) {
      when(axi.w.valid & axi.w.bits.last) {
        respErr := burstErr | !permitted
        state   := sSendB
      }
    }
    when(state === sSendB) {
      when(axi.b.ready) {
        burstErr := false.B
        state    := sIdle
      }
    }
    when(state === sSendR) {
      when(axi.r.ready) {
        when(beatsLeft === 0.U(8)) {
          burstErr := false.B
          state    := sIdle
        }.otherwise {
          beatsLeft := (beatsLeft - 1.U(8)).asBits.bits(7, 0).asUInt
        }
      }
    }

    axi.b.valid     := state === sSendB
    axi.b.bits.id   := idReg
    axi.b.bits.resp := respErr.?(2.U(2), 0.U(2))
    axi.b.bits.user.foreach(_ := 0.U(axiP.userBits))

    axi.r.valid     := state === sSendR
    axi.r.bits.id   := idReg
    axi.r.bits.data := rDataReg
    axi.r.bits.resp := respErr.?(2.U(2), 0.U(2))
    axi.r.bits.last := beatsLeft === 0.U(8)
    axi.r.bits.user.foreach(_ := 0.U(axiP.userBits))

    DitDahA3Formal.safety(parameter) {
      val bBits = axi.b.bits.id.asBits ## axi.b.bits.resp.asBits
      DitDahA3Formal.assertDecoupledStable(axi.b.valid, axi.b.ready, bBits, axiP.idBits + 2, "reri_axi_b_stable")
      val rBits = axi.r.bits.id.asBits ## axi.r.bits.data.asBits ## axi.r.bits.resp.asBits ## axi.r.bits.last.asBits
      DitDahA3Formal.assertDecoupledStable(axi.r.valid, axi.r.ready, rBits, axiP.idBits + busBits + 3, "reri_axi_r_stable")
      DitDahA3Formal.assertActive(!(axi.b.valid & burstErr) | (axi.b.bits.resp === 2.U(2)), "reri_burst_write_slverr")
      DitDahA3Formal.assertActive(!(axi.r.valid & burstErr) | (axi.r.bits.resp === 2.U(2)), "reri_burst_read_slverr")
      val curBurst = (state === sIdle).?(
        acceptWrite.?(axi.aw.bits.len =/= 0.U(8), acceptRead & (axi.ar.bits.len =/= 0.U(8))),
        burstErr
      )
      DitDahA3Formal.assertActive(!(curBurst & doWrite), "reri_burst_never_writes_regs")

      val ce = (0 until nRecords).map(i => (ctrlCeCntEn(i) & stCeco(i)) | (!ctrlCeCntEn(i) & stV(i) & stCe(i)))
      val anyCeIrq = (0 until nRecords)
        .map[Referable[Bool]](i => (ce(i) & (ctrlCes(i) === 1.U(2))) | (stV(i) & stUe(i) & (ctrlUes(i) === 1.U(2))))
        .reduce(_ | _)
      val anyUeFatal = (0 until nRecords)
        .map[Referable[Bool]](i => (ce(i) & (ctrlCes(i) === 2.U(2))) | (stV(i) & stUe(i) & (ctrlUes(i) === 2.U(2))))
        .reduce(_ | _)
      DitDahA3Formal.assertActive(io.ceIrq === anyCeIrq, "reri_ce_irq_exact")
      DitDahA3Formal.assertActive(io.ueFatal === anyUeFatal, "reri_ue_fatal_exact")

      for i <- 0 until nRecords do
        DitDahA3Formal.assertActive(io.validSummary.asBits.bit(i) === stV(i), s"reri_valid_summary_parity_$i")
        val prevV          = RegInit(false.B)
        val prevInvalidate = RegInit(false.B)
        val prevCe         = RegInit(false.B)
        val prevUe         = RegInit(false.B)
        val prevEvUe       = RegInit(false.B)
        val prevCount      = RegInit(0.U(16))
        val prevCeco       = RegInit(false.B)
        val prevIncrement  = RegInit(false.B)
        val prevHwLog      = RegInit(false.B)
        val prevEvAv       = RegInit(false.B)
        val prevEvSyn      = RegInit(0.U(8))
        val prevEvAddr     = RegInit(0.U(64))
        prevV          := stV(i)
        prevInvalidate := invalidate(i)
        prevCe         := stCe(i)
        prevUe         := stUe(i)
        prevEvUe       := io.errorIn(i).uncorrected
        prevCount      := ceCount(i)
        prevCeco       := stCeco(i)
        prevIncrement  := hwLogged(i) & !io.errorIn(i).uncorrected & ctrlCeCntEn(i)
        prevHwLog      := hwLogged(i)
        prevEvAv       := io.errorIn(i).addrValid
        prevEvSyn      := io.errorIn(i).syndrome
        prevEvAddr     := io.errorIn(i).addr

        val retained   = prevV & !prevInvalidate
        val capture    = prevHwLog & (!retained | (prevEvUe & !prevUe))
        val expectedCe = (retained & prevCe) | (prevHwLog & !prevEvUe)
        val expectedUe = (retained & prevUe) | (prevHwLog & prevEvUe)
        DitDahA3Formal.assertActive((stCe(i) === expectedCe) & (stUe(i) === expectedUe), s"reri_capture_severity_$i")
        DitDahA3Formal.assertActive(stV(i) === (retained | prevHwLog), s"reri_valid_transition_$i")
        DitDahA3Formal.assertActive(!prevHwLog | (stRdip(i) === !retained), s"reri_rdip_on_log_$i")
        DitDahA3Formal.assertActive(!(retained & prevHwLog & (prevEvUe === prevUe)) | stMo(i), s"reri_repeat_sets_mo_$i")
        DitDahA3Formal.assertActive(
          !(prevInvalidate & !prevHwLog) | (!stV(i) & !stCe(i) & !stUe(i) & !stMo(i) & !stAv(i) & !stIv(i)),
          s"reri_invalidate_clears_record_$i"
        )
        DitDahA3Formal.assertActive(
          !capture | (stV(i) & !stMo(i) & stIv(i) & (stAv(i) === prevEvAv) &
            (stSyn(i) === prevEvSyn) & (stAddr(i) === prevEvAv.?(prevEvAddr, 0.U(64)))),
          s"reri_capture_payload_$i"
        )
        DitDahA3Formal.assertActive(
          !prevIncrement | ((ceCount(i) === (prevCount + 1.U(16)).asBits.bits(15, 0).asUInt) &
            (stCeco(i) === (prevCeco | (prevCount === 0xffff.U(16))))),
          s"reri_cec_wrap_$i"
        )
        DitDahA3Formal.assertActive(
          !((prevV | prevInvalidate) & !prevIncrement) | ((ceCount(i) === prevCount) & (stCeco(i) === prevCeco)),
          s"reri_preserve_cec_$i"
        )
    }

    DitDahA3Formal.cover(parameter) {
      DitDahA3Formal.coverActive(io.ceIrq, "reri_cover_ce_irq")
      DitDahA3Formal.coverActive(io.ueFatal, "reri_cover_ue_fatal")
      DitDahA3Formal.coverActive(invalidate(0) & stV(0), "reri_cover_invalidate")
      DitDahA3Formal.coverActive(invalidate(0) & hwLogged(0), "reri_cover_simultaneous_invalidate_hw")
      DitDahA3Formal.coverActive(stMo(0), "reri_cover_multiple_error_overflow")
    }
