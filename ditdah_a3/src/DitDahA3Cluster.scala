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

// -----------------------------------------------------------------------------
// L2 Cache <-> CHI-E RN-F CoherentLinkPort Adapter
// -----------------------------------------------------------------------------

class DitDahA3L2ChiAdapterIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val linkParam = CoherentLinkParameter(
    physicalAddressBits = 56,
    dataBits = parameter.chiDataBits,
    txnIdBits = 6,
    nodeIdBits = 4
  )
  val clock           = Flipped(Clock())
  val reset           = Flipped(Reset())
  val l2Axi           = Flipped(new AxiMasterBundle(parameter.physicalAddressBits, 128, parameter.axiIdBits))
  val l2FillPassDirty = Aligned(Bool())
  val l2SnoopReq      = Aligned(new Decoupled(new L2SnoopReq(parameter.physicalAddressBits)))
  val l2SnoopResp     = Flipped(new Decoupled(new L2SnoopResp))
  val link            = Aligned(new CoherentLinkPort(linkParam))

@generator
object DitDahA3L2ChiAdapter
    extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3L2ChiAdapterIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3L2ChiAdapter"

  private def zeroExt(x: Referable[UInt], srcW: Int, dstW: Int)(using
    Arena, Context, Block, InstanceContext
  ): Referable[UInt] =
    if dstW == srcW then x else (0.B(dstW - srcW) ## x.asBits).asUInt

  private def packBeat(
    chiDataBits: Int,
    beatIdx: Referable[UInt],
    beatBits: Int,
    words: Seq[Referable[UInt]]
  )(using Arena, Context, Block, InstanceContext): Referable[UInt] =
    chiDataBits match
      case 512 =>
        (words(3).asBits ## words(2).asBits ## words(1).asBits ## words(0).asBits).asUInt
      case 256 =>
        val lo = (words(1).asBits ## words(0).asBits).asUInt
        val hi = (words(3).asBits ## words(2).asBits).asUInt
        beatIdx.asBits.bit(0).?(hi, lo)
      case 128 =>
        val out = Wire(UInt(128))
        out := words(0)
        for i <- 1 until 4 do when(beatIdx === i.U(beatBits)) { out := words(i) }
        out
      case other =>
        throw IllegalArgumentException(s"Unsupported chiDataBits: $other")

  private def shiftLeftBytes64(word: Referable[UInt], byteOff: Referable[UInt])(using
    Arena, Context, Block, InstanceContext
  ): Referable[UInt] =
    val w = word.asBits
    val out = Wire(UInt(64))
    out := word
    for k <- 1 until 8 do
      when(byteOff === k.U(3)) {
        out := (w.bits(63 - k * 8, 0) ## 0.B(k * 8)).asUInt
      }
    out

  private def shiftRightBytes64(word: Referable[UInt], byteOff: Referable[UInt])(using
    Arena, Context, Block, InstanceContext
  ): Referable[UInt] =
    val w = word.asBits
    val out = Wire(UInt(64))
    out := word
    for k <- 1 until 8 do
      when(byteOff === k.U(3)) {
        out := (0.B(k * 8) ## w.bits(63, k * 8)).asUInt
      }
    out

  private def shiftRightBits8(mask: Referable[UInt], byteOff: Referable[UInt])(using
    Arena, Context, Block, InstanceContext
  ): Referable[UInt] =
    val m = mask.asBits
    val out = Wire(UInt(8))
    out := mask
    for k <- 1 until 8 do
      when(byteOff === k.U(3)) {
        out := (0.B(k) ## m.bits(7, k)).asUInt
      }
    out

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3L2ChiAdapterIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val paBits       = parameter.physicalAddressBits
    val idBits       = parameter.axiIdBits
    val chiDataBits  = parameter.chiDataBits
    val chiDataBytes = chiDataBits / 8
    val chiLineBeats = 64 / chiDataBytes
    val chiBeatBits  = math.max(1, Integer.numberOfTrailingZeros(chiLineBeats))
    val allChiMask   = ((1 << chiLineBeats) - 1).U(chiLineBeats)
    val fullChiBe    = ((BigInt(1) << chiDataBytes) - 1).U(chiDataBytes)
    val txnIdBits    = 6
    val nodeIdBits   = 4
    val axi          = io.l2Axi
    val link         = io.link

    // -------------------------------------------------------------------------
    // 1. Ordered 8-Slot Read FIFO (in-order CHI issue at rdHead -> zero HoL!)
    // -------------------------------------------------------------------------
    val rEmpty   = 0.U(2)
    val rSendReq = 1.U(2)
    val rWaitDat = 2.U(2)
    val rDrain   = 3.U(2)

    val rdSlots    = 8
    val rdPtrW     = 3
    val rdState    = Seq.fill(rdSlots)(RegInit(0.U(2)))
    val rdAddr     = Seq.fill(rdSlots)(RegInit(0.U(paBits)))
    val rdAxiId    = Seq.fill(rdSlots)(RegInit(0.U(idBits)))
    val rdSize     = Seq.fill(rdSlots)(RegInit(0.U(3)))
    val rdIsLine   = Seq.fill(rdSlots)(RegInit(false.B))
    val rdWideUnc  = Seq.fill(rdSlots)(RegInit(false.B))
    val rdGotMask  = Seq.fill(rdSlots)(RegInit(0.U(chiLineBeats)))
    val rdDirty    = Seq.fill(rdSlots)(RegInit(false.B))
    val rdFault    = Seq.fill(rdSlots)(RegInit(false.B))
    val rdData     = Seq.fill(rdSlots)(Seq.fill(4)(RegInit(0.U(128))))

    val rdHead      = RegInit(0.U(rdPtrW))
    val rdTail      = RegInit(0.U(rdPtrW))
    val rdDrainBeat = RegInit(0.U(2))

    def inc2(x: Referable[UInt])(using Block): Referable[UInt] =
      (x + 1.U(2)).asBits.bits(1, 0).asUInt

    def inc3(x: Referable[UInt])(using Block): Referable[UInt] =
      (x + 1.U(rdPtrW)).asBits.bits(rdPtrW - 1, 0).asUInt

    val rdTailEmpty = Wire(Bool()); rdTailEmpty := false.B
    for s <- 0 until rdSlots do
      when(rdTail === s.U(rdPtrW)) { rdTailEmpty := rdState(s) === rEmpty }

    axi.ar.ready := !io.reset.asBool & rdTailEmpty
    val arFire = axi.ar.valid & axi.ar.ready
    when(arFire) {
      for s <- 0 until rdSlots do
        when(rdTail === s.U(rdPtrW)) {
          rdState(s)   := rSendReq
          rdAddr(s)    := axi.ar.bits.addr
          rdAxiId(s)   := axi.ar.bits.id
          rdSize(s)    := axi.ar.bits.size
          rdIsLine(s)  := (axi.ar.bits.len === 3.U(8)) & (axi.ar.bits.size === 4.U(3))
          rdWideUnc(s) := (axi.ar.bits.len === 0.U(8)) & (axi.ar.bits.size === 4.U(3))
          rdGotMask(s) := 0.U(chiLineBeats)
          rdDirty(s)   := false.B
          rdFault(s)   := false.B
        }
      rdTail := inc3(rdTail)
    }

    val hdValid  = Wire(Bool()); hdValid := false.B
    val hdIsLine = Wire(Bool()); hdIsLine := false.B
    val hdWide   = Wire(Bool()); hdWide := false.B
    val hdAxiId  = Wire(UInt(idBits)); hdAxiId := 0.U(idBits)
    val hdDirty  = Wire(Bool()); hdDirty := false.B
    val hdFault  = Wire(Bool()); hdFault := false.B
    val hdSel    = Wire(UInt(2)); hdSel := 0.U(2)
    val hdBeats  = Seq.fill(4)(Wire(UInt(128)))
    for b <- 0 until 4 do hdBeats(b) := 0.U(128)
    for s <- 0 until rdSlots do
      when(rdHead === s.U(rdPtrW)) {
        hdValid  := rdState(s) === rDrain
        hdIsLine := rdIsLine(s)
        hdWide   := rdWideUnc(s)
        hdAxiId  := rdAxiId(s)
        hdDirty  := rdDirty(s)
        hdFault  := rdFault(s)
        hdSel    := rdAddr(s).asBits.bits(5, 4).asUInt
        for b <- 0 until 4 do hdBeats(b) := rdData(s)(b)
      }

    // -------------------------------------------------------------------------
    // 2. Single Write Slot (txnId 8): WriteBackFull (64B) & WriteNoSnp
    // -------------------------------------------------------------------------
    val wIdle    = 0.U(3)
    val wSendReq = 1.U(3)
    val wSendDat = 2.U(3)
    val wWaitRsp = 3.U(3)
    val wSendB   = 4.U(3)

    val wrState   = RegInit(0.U(3))
    val wrGotAw   = RegInit(false.B)
    val wrGotW    = RegInit(false.B)
    val wrAddr    = RegInit(0.U(paBits))
    val wrAxiId   = RegInit(0.U(idBits))
    val wrLen     = RegInit(0.U(8))
    val wrSize    = RegInit(0.U(3))
    val wrIsFull  = RegInit(false.B)
    val wrWBeat   = RegInit(0.U(2))
    val wrData    = Seq.fill(4)(RegInit(0.U(128)))
    val wrStrb    = Seq.fill(4)(RegInit(0.U(16)))
    val wrDatBeat = RegInit(0.U(chiBeatBits))
    val wrFault   = RegInit(false.B)

    axi.aw.ready := !io.reset.asBool & (wrState === wIdle) & !wrGotAw
    axi.w.ready  := !io.reset.asBool & (wrState === wIdle) & !wrGotW
    val awFire = axi.aw.valid & axi.aw.ready
    val wFire  = axi.w.valid & axi.w.ready
    val wrGotAwNext = wrGotAw | awFire
    val wrGotWNext  = wrGotW | (wFire & axi.w.bits.last)

    when(awFire) {
      wrGotAw  := true.B
      wrAddr   := axi.aw.bits.addr
      wrAxiId  := axi.aw.bits.id
      wrLen    := axi.aw.bits.len
      wrSize   := axi.aw.bits.size
      wrIsFull := (axi.aw.bits.len === 3.U(8)) & (axi.aw.bits.size === 4.U(3))
    }
    when(wFire) {
      for b <- 0 until 4 do
        when(wrWBeat === b.U(2)) {
          wrData(b) := axi.w.bits.data.asUInt
          wrStrb(b) := axi.w.bits.strb.asUInt
        }
      when(axi.w.bits.last) {
        wrGotW  := true.B
        wrWBeat := 0.U(2)
      }.otherwise {
        wrWBeat := inc2(wrWBeat)
      }
    }
    when((wrState === wIdle) & wrGotAwNext & wrGotWNext) {
      wrState := wSendReq
    }

    // -------------------------------------------------------------------------
    // 3. Snoop FSM (with L2 MSHR-miss short-circuit, drain-0 bypass & WB fwd)
    // -------------------------------------------------------------------------
    val sIdle    = 0.U(2)
    val sWaitL2  = 1.U(2)
    val sSendDat = 2.U(2)
    val sSendRsp = 3.U(2)

    val snpState    = RegInit(0.U(2))
    val snpRetToSrc = RegInit(false.B)
    val snpInv      = RegInit(false.B)
    val snpHit      = RegInit(false.B)
    val snpDirty    = RegInit(false.B)
    val snpData     = Seq.fill(4)(RegInit(0.U(128)))
    val snpDatBeat  = RegInit(0.U(chiBeatBits))
    val l2SnpLock   = RegInit(false.B)
    val reqLock     = RegInit(false.B)
    val reqLockIsWr = RegInit(false.B)

    val snpLine = link.snp.bits.addr.asBits.bits(paBits - 1, 6).asUInt
    val snpHitsIncomingAr = axi.ar.valid & (axi.ar.bits.len === 3.U(8)) & (axi.ar.bits.size === 4.U(3)) &
      (axi.ar.bits.addr.asBits.bits(paBits - 1, 6).asUInt === snpLine)
    val snpHitsPendRd = snpHitsIncomingAr | (0 until rdSlots).map[Referable[Bool]] { s =>
      ((rdState(s) === rSendReq) | (rdState(s) === rWaitDat)) & rdIsLine(s) &
        (rdAddr(s).asBits.bits(paBits - 1, 6).asUInt === snpLine)
    }.reduce(_ | _)
    val snpHitsDrainRd = (0 until rdSlots).map[Referable[Bool]] { s =>
      (rdState(s) === rDrain) & rdIsLine(s) &
        (rdAddr(s).asBits.bits(paBits - 1, 6).asUInt === snpLine)
    }.reduce(_ | _)
    val snpHitsIncomingAw = axi.aw.valid & (axi.aw.bits.len === 3.U(8)) & (axi.aw.bits.size === 4.U(3)) &
      (axi.aw.bits.addr.asBits.bits(paBits - 1, 6).asUInt === snpLine)
    val snpCollectingWb = snpHitsIncomingAw | ((wrState === wIdle) & wrGotAw & wrIsFull &
      (wrAddr.asBits.bits(paBits - 1, 6).asUInt === snpLine))
    val snpHitsPendWb = (wrState === wSendReq) & wrIsFull &
      (wrAddr.asBits.bits(paBits - 1, 6).asUInt === snpLine)
    val snpWaitWrDat = (wrState === wSendDat) & wrIsFull &
      (wrAddr.asBits.bits(paBits - 1, 6).asUInt === snpLine)

    // Serve same-line snoop directly from rDrain beat 0 when L2 is not draining R,
    // preventing circular wait between rDrain and snoop completion.
    val snpDrainAtZero = snpHitsDrainRd & (rdDrainBeat === 0.U(2)) & !axi.r.ready
    val snpStallDrain  = snpHitsDrainRd & !snpDrainAtZero

    val snpBypassMiss  = !l2SnpLock & snpHitsPendRd & !snpHitsDrainRd & !snpHitsPendWb & !snpWaitWrDat & !snpCollectingWb
    val snpBypassWb    = !l2SnpLock & snpHitsPendWb & !snpWaitWrDat
    val snpBypassDrain = !l2SnpLock & snpDrainAtZero & !snpHitsPendWb & !snpWaitWrDat & !snpCollectingWb
    val snpForwardL2   = l2SnpLock | (!snpBypassMiss & !snpBypassWb & !snpBypassDrain & !snpStallDrain & !snpWaitWrDat & !snpCollectingWb)

    io.l2SnoopReq.valid           := (snpState === sIdle) & link.snp.valid & snpForwardL2
    io.l2SnoopReq.bits.addr       := link.snp.bits.addr.asBits.bits(paBits - 1, 0).asUInt
    io.l2SnoopReq.bits.invalidate := link.snp.bits.invalidate
    when(io.l2SnoopReq.valid & !io.l2SnoopReq.ready) { l2SnpLock := true.B }
    when(io.l2SnoopReq.valid & io.l2SnoopReq.ready)  { l2SnpLock := false.B }
    link.snp.ready := (snpState === sIdle) & !io.reset.asBool &
      (snpBypassMiss | snpBypassWb | snpBypassDrain | (snpForwardL2 & io.l2SnoopReq.ready))

    val snpAccept = link.snp.valid & link.snp.ready
    when(snpAccept) {
      snpRetToSrc := link.snp.bits.retToSrc
      snpInv      := link.snp.bits.invalidate
      snpDatBeat  := 0.U(chiBeatBits)
      when(snpBypassMiss) {
        snpHit   := false.B
        snpDirty := false.B
        snpState := sSendRsp
      }.otherwise {
        when(snpBypassWb) {
          snpHit   := true.B
          snpDirty := true.B
          for b <- 0 until 4 do snpData(b) := wrData(b)
          snpState := sSendDat
          when(link.snp.bits.invalidate) {
            wrFault := false.B
            wrState := wSendB
            when(reqLock & reqLockIsWr) { reqLock := false.B }
          }
        }.otherwise {
          when(snpBypassDrain) {
            val hitNow   = !hdFault
            val dirtyNow = hitNow & hdDirty
            val needDat  = hitNow & (link.snp.bits.retToSrc | dirtyNow)
            snpHit   := hitNow
            snpDirty := dirtyNow
            for b <- 0 until 4 do snpData(b) := hdBeats(b)
            snpState := needDat.?(sSendDat, sSendRsp)
            for s <- 0 until rdSlots do
              when(rdHead === s.U(rdPtrW)) {
                when(link.snp.bits.invalidate) {
                  rdState(s)   := rSendReq
                  rdGotMask(s) := 0.U(chiLineBeats)
                  rdDirty(s)   := false.B
                  rdFault(s)   := false.B
                }.otherwise {
                  rdDirty(s) := false.B
                }
              }
          }.otherwise {
            snpState := sWaitL2
          }
        }
      }
    }

    io.l2SnoopResp.ready := snpState === sWaitL2
    when((snpState === sWaitL2) & io.l2SnoopResp.valid) {
      val hitNow   = io.l2SnoopResp.bits.hit
      val dirtyNow = io.l2SnoopResp.bits.dirty
      val needDat  = hitNow & (snpRetToSrc | dirtyNow)
      snpHit     := hitNow
      snpDirty   := dirtyNow
      snpDatBeat := 0.U(chiBeatBits)
      for b <- 0 until 4 do snpData(b) := io.l2SnoopResp.bits.data(b)
      snpState := needDat.?(sSendDat, sSendRsp)
    }

    // -------------------------------------------------------------------------
    // 4. CoherentLink REQ Arbitration (Stall-locked; Write priority; Read at rdHead)
    // -------------------------------------------------------------------------
    val rdIssueValid = Wire(Bool()); rdIssueValid := false.B
    val rdIssueAddr  = Wire(UInt(paBits)); rdIssueAddr := 0.U(paBits)
    val rdIssueSize  = Wire(UInt(3)); rdIssueSize := 0.U(3)
    val rdIssueLine  = Wire(Bool()); rdIssueLine := false.B
    val rdIssueWide  = Wire(Bool()); rdIssueWide := false.B
    for s <- 0 until rdSlots do
      when(rdHead === s.U(rdPtrW)) {
        rdIssueValid := rdState(s) === rSendReq
        rdIssueAddr  := rdAddr(s)
        rdIssueSize  := rdSize(s)
        rdIssueLine  := rdIsLine(s)
        rdIssueWide  := rdWideUnc(s)
      }

    // Drive link.req purely from registered state (no combinational path from link.snp).
    val rawWrReq  = wrState === wSendReq
    val wrReqWant = reqLock.?(reqLockIsWr, rawWrReq)
    val rdReqWant = reqLock.?(!reqLockIsWr, !rawWrReq & rdIssueValid)

    val rdLineAligned = (rdIssueAddr.asBits.bits(paBits - 1, 6) ## 0.B(6)).asUInt
    val rdReqAddr64   = zeroExt(rdIssueLine.?(rdLineAligned, rdIssueAddr), paBits, 64)
    val wrReqAddr64   = zeroExt(wrAddr, paBits, 64)

    link.req.valid           := wrReqWant | rdReqWant
    link.req.bits.opcode     := wrReqWant.?(
      wrIsFull.?(CoherentReqOp.WriteBackFull.U(4), CoherentReqOp.WriteNoSnp.U(4)),
      rdIssueLine.?(CoherentReqOp.ReadUnique.U(4), CoherentReqOp.ReadNoSnp.U(4))
    )
    link.req.bits.addr       := wrReqWant.?(wrReqAddr64, rdReqAddr64)
    link.req.bits.txnId      := wrReqWant.?(8.U(txnIdBits), zeroExt(rdHead, rdPtrW, txnIdBits))
    link.req.bits.srcId      := 0.U(nodeIdBits)
    link.req.bits.dstId      := 0.U(nodeIdBits)
    link.req.bits.size       := wrReqWant.?(
      wrIsFull.?(6.U(3), wrSize),
      rdIssueLine.?(6.U(3), rdIssueWide.?(4.U(3), rdIssueSize))
    )
    link.req.bits.mask       := 0.U(8)
    link.req.bits.data       := 0.U(64)
    link.req.bits.atomicOp   := 0.U(5)
    link.req.bits.pbmt       := 0.U(2)
    link.req.bits.fetch      := false.B
    link.req.bits.privileged := true.B
    link.req.bits.scEligible := false.B
    link.req.bits.write      := wrReqWant
    link.req.bits.cacheOp    := 0.U(2)

    val reqFire     = link.req.valid & link.req.ready
    val wbCancelled = snpAccept & snpBypassWb & link.snp.bits.invalidate
    when(link.req.valid & !link.req.ready & !(wrReqWant & wbCancelled)) {
      reqLock     := true.B
      reqLockIsWr := wrReqWant
    }
    when(reqFire | (wrReqWant & wbCancelled)) {
      reqLock := false.B
    }
    when(reqFire & wrReqWant) {
      wrState   := wSendDat
      wrDatBeat := 0.U(chiBeatBits)
    }
    when(reqFire & rdReqWant) {
      for s <- 0 until rdSlots do
        when(rdHead === s.U(rdPtrW)) { rdState(s) := rWaitDat }
    }

    // -------------------------------------------------------------------------
    // 5. CoherentLink DAT_OUT & RSP_OUT (Frame-locked; Snoop Data priority)
    // -------------------------------------------------------------------------
    val datOutLock      = RegInit(false.B)
    val datOutLockIsSnp = RegInit(false.B)
    val rawSnpDat       = snpState === sSendDat
    val rawWrDat        = wrState === wSendDat
    val snpDatWant      = datOutLock.?(datOutLockIsSnp & rawSnpDat, rawSnpDat)
    val wrDatWant       = datOutLock.?(!datOutLockIsSnp & rawWrDat, !rawSnpDat & rawWrDat)

    val snpPacked = packBeat(chiDataBits, snpDatBeat, chiBeatBits, snpData)
    val wrPacked  = packBeat(chiDataBits, wrDatBeat, chiBeatBits, wrData)

    val wrHighLane = wrAddr.asBits.bit(3)
    val wrByteOff  = wrAddr.asBits.bits(2, 0).asUInt
    val wrDword    = wrHighLane.?(wrData(0).asBits.bits(127, 64).asUInt, wrData(0).asBits.bits(63, 0).asUInt)
    val wrDstrb    = wrHighLane.?(wrStrb(0).asBits.bits(15, 8).asUInt, wrStrb(0).asBits.bits(7, 0).asUInt)
    val wrPtlWord  = shiftRightBytes64(wrDword, wrByteOff)
    val wrPtlMask  = shiftRightBits8(wrDstrb, wrByteOff)
    val wrPtlData  = zeroExt(wrPtlWord, 64, chiDataBits)
    val wrPtlBe    = zeroExt(wrPtlMask, 8, chiDataBytes)

    val snpLast = snpDatBeat === (chiLineBeats - 1).U(chiBeatBits)
    val wrLast  = !wrIsFull | (wrDatBeat === (chiLineBeats - 1).U(chiBeatBits))

    link.datOut.valid            := snpDatWant | wrDatWant
    link.datOut.bits.opcode      := snpDatWant.?(
      CoherentDatOp.SnpRespData.U(3),
      wrIsFull.?(CoherentDatOp.CopyBackWrData.U(3), CoherentDatOp.NonCopyBackWrData.U(3))
    )
    link.datOut.bits.txnId       := snpDatWant.?(0.U(txnIdBits), 8.U(txnIdBits))
    link.datOut.bits.srcId       := 0.U(nodeIdBits)
    link.datOut.bits.dstId       := 0.U(nodeIdBits)
    link.datOut.bits.beat        := snpDatWant.?(snpDatBeat, wrIsFull.?(wrDatBeat, 0.U(chiBeatBits)))
    link.datOut.bits.last        := snpDatWant.?(snpLast, wrLast)
    link.datOut.bits.data        := snpDatWant.?(snpPacked, wrIsFull.?(wrPacked, wrPtlData))
    link.datOut.bits.mask        := snpDatWant.?(fullChiBe, wrIsFull.?(fullChiBe, wrPtlBe))
    link.datOut.bits.dirty       := snpDatWant.?(snpDirty, wrIsFull)
    link.datOut.bits.fault       := false.B
    link.datOut.bits.exclusiveOk := false.B

    when(link.datOut.valid) {
      when(link.datOut.ready & link.datOut.bits.last) {
        datOutLock := false.B
      }.otherwise {
        datOutLock      := true.B
        datOutLockIsSnp := snpDatWant
      }
    }

    val datOutFire = link.datOut.valid & link.datOut.ready
    when(datOutFire & snpDatWant) {
      when(snpLast) {
        snpState := sSendRsp
      }.otherwise {
        snpDatBeat := (snpDatBeat + 1.U(chiBeatBits)).asBits.bits(chiBeatBits - 1, 0).asUInt
      }
    }
    when(datOutFire & wrDatWant) {
      when(wrLast) {
        wrState := wWaitRsp
      }.otherwise {
        wrDatBeat := (wrDatBeat + 1.U(chiBeatBits)).asBits.bits(chiBeatBits - 1, 0).asUInt
      }
    }

    link.rspOut.valid            := snpState === sSendRsp
    link.rspOut.bits.opcode      := (!snpHit | snpInv).?(CoherentRspOp.SnpRespI.U(3), CoherentRspOp.SnpRespS.U(3))
    link.rspOut.bits.txnId       := 0.U(txnIdBits)
    link.rspOut.bits.srcId       := 0.U(nodeIdBits)
    link.rspOut.bits.dstId       := 0.U(nodeIdBits)
    link.rspOut.bits.fault       := false.B
    link.rspOut.bits.exclusiveOk := false.B
    link.rspOut.bits.dirty       := snpHit & snpDirty
    when(link.rspOut.valid & link.rspOut.ready) {
      snpState := sIdle
    }

    // -------------------------------------------------------------------------
    // 6. CoherentLink DAT_IN & RSP_IN -> L2 downAxi.r / downAxi.b
    // -------------------------------------------------------------------------
    link.datIn.ready := true.B
    when(link.datIn.valid) {
      val rxTxn   = link.datIn.bits.txnId
      val rxBeat  = link.datIn.bits.beat
      val rxData  = link.datIn.bits.data
      val rxDirty = link.datIn.bits.dirty
      val rxFault = link.datIn.bits.fault
      val beatBit = Wire(UInt(chiLineBeats))
      beatBit := 1.U(chiLineBeats)
      for b <- 1 until chiLineBeats do
        when(rxBeat === b.U(chiBeatBits)) { beatBit := (1 << b).U(chiLineBeats) }

      for s <- 0 until rdSlots do
        when((rdState(s) === rWaitDat) & (rxTxn === s.U(txnIdBits))) {
          rdDirty(s) := rdDirty(s) | rxDirty
          rdFault(s) := rdFault(s) | rxFault
          when(rdIsLine(s)) {
            chiDataBits match
              case 512 =>
                for k <- 0 until 4 do
                  rdData(s)(k) := rxData.asBits.bits(128 * k + 127, 128 * k).asUInt
              case 256 =>
                when(!rxBeat.asBits.bit(0)) {
                  rdData(s)(0) := rxData.asBits.bits(127, 0).asUInt
                  rdData(s)(1) := rxData.asBits.bits(255, 128).asUInt
                }.otherwise {
                  rdData(s)(2) := rxData.asBits.bits(127, 0).asUInt
                  rdData(s)(3) := rxData.asBits.bits(255, 128).asUInt
                }
              case 128 =>
                for k <- 0 until 4 do
                  when(rxBeat === k.U(chiBeatBits)) { rdData(s)(k) := rxData }
              case other =>
                throw IllegalArgumentException(s"Unsupported chiDataBits: $other")
            val nextMask = (rdGotMask(s).asBits | beatBit.asBits).asUInt
            rdGotMask(s) := nextMask
            when(nextMask === allChiMask) {
              rdState(s) := rDrain
            }
          }.otherwise {
            when(rdWideUnc(s)) {
              rdData(s)(0) := rxData.asBits.bits(127, 0).asUInt
              rdState(s)   := rDrain
            }.otherwise {
              val subOff  = rdAddr(s).asBits.bits(2, 0).asUInt
              val subHigh = rdAddr(s).asBits.bit(3)
              val shifted = shiftLeftBytes64(rxData.asBits.bits(63, 0).asUInt, subOff)
              rdData(s)(0) := subHigh.?(
                (shifted.asBits ## 0.B(64)).asUInt,
                (0.B(64) ## shifted.asBits).asUInt
              )
              rdState(s) := rDrain
            }
          }
        }
    }

    link.rspIn.ready := true.B
    when(link.rspIn.valid & (wrState === wWaitRsp) & (link.rspIn.bits.txnId === 8.U(txnIdBits))) {
      wrFault := link.rspIn.bits.fault
      wrState := wSendB
    }

    val rBeatSel = hdIsLine.?(rdDrainBeat, 0.U(2))
    val rBeatVal = Wire(UInt(128)); rBeatVal := hdBeats(0)
    for b <- 1 until 4 do when(rBeatSel === b.U(2)) { rBeatVal := hdBeats(b) }
    val rLastOut = !hdIsLine | (rdDrainBeat === 3.U(2))

    axi.r.valid        := hdValid
    axi.r.bits.data    := rBeatVal.asBits
    axi.r.bits.id      := hdAxiId
    axi.r.bits.resp    := hdFault.?(2.B(2), 0.B(2))
    axi.r.bits.last    := rLastOut
    io.l2FillPassDirty := hdValid & hdIsLine & hdDirty

    when(axi.r.valid & axi.r.ready) {
      when(rLastOut) {
        for s <- 0 until rdSlots do
          when(rdHead === s.U(rdPtrW)) { rdState(s) := rEmpty }
        rdHead      := inc3(rdHead)
        rdDrainBeat := 0.U(2)
      }.otherwise {
        rdDrainBeat := inc2(rdDrainBeat)
      }
    }

    axi.b.valid     := wrState === wSendB
    axi.b.bits.id   := wrAxiId
    axi.b.bits.resp := wrFault.?(2.B(2), 0.B(2))
    when(axi.b.valid & axi.b.ready) {
      wrState := wIdle
      wrGotAw := false.B
      wrGotW  := false.B
      wrFault := false.B
    }

// -----------------------------------------------------------------------------
// Coherent Intra-Group Mux (for clusters with 5..16 harts sharing 4 RN-F ports)
// -----------------------------------------------------------------------------

case class DitDahA3GroupMuxParameter(
  chiDataBits: Int = 256,
  memberCount: Int = 2
) extends Parameter derives upickle.default.ReadWriter:
  require(memberCount >= 2 && memberCount <= 4, s"memberCount must be in [2, 4], got $memberCount")
  def linkParam: CoherentLinkParameter = CoherentLinkParameter(
    physicalAddressBits = 56,
    dataBits = chiDataBits,
    txnIdBits = 6,
    nodeIdBits = 4
  )

class DitDahA3GroupMuxLayers(parameter: DitDahA3GroupMuxParameter) extends LayerInterface(parameter):
  def layers = Seq.empty

class DitDahA3GroupMuxProbe(parameter: DitDahA3GroupMuxParameter)
    extends DVBundle[DitDahA3GroupMuxParameter, DitDahA3GroupMuxLayers](parameter)

class DitDahA3GroupMuxIO(parameter: DitDahA3GroupMuxParameter) extends HWBundle(parameter):
  val clock = Flipped(Clock())
  val reset = Flipped(Reset())
  val down  = Flipped(Vec(parameter.memberCount, new CoherentLinkPort(parameter.linkParam)))
  val up    = Aligned(new CoherentLinkPort(parameter.linkParam))

@generator
object DitDahA3GroupMux
    extends Generator[DitDahA3GroupMuxParameter, DitDahA3GroupMuxLayers, DitDahA3GroupMuxIO, DitDahA3GroupMuxProbe]:
  override def moduleName(parameter: DitDahA3GroupMuxParameter): String =
    s"DitDahA3GroupMux_m${parameter.memberCount}"

  def architecture(parameter: DitDahA3GroupMuxParameter) =
    val io = summon[Interface[DitDahA3GroupMuxIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val n         = parameter.memberCount
    val idxW      = if n <= 2 then 1 else 2
    val linkP     = parameter.linkParam
    val lineBeats = linkP.lineBeats
    val beatBits  = linkP.beatBits
    val fullBe    = ((BigInt(1) << linkP.dataBytes) - 1).U(linkP.dataBytes)

    // Two-FSM orthogonal coherent group controller:
    // - extState handles upstream io.up.snp independently of reqState (never stalls on uUpReq/uUpWrDat/uUpWait).
    // - reqState serializes local member requests, snoops local peers first, and buffers write data locally.
    val uIdle         = 0.U(4)
    val uCollectWr    = 1.U(4)
    val uLocSnpSend   = 2.U(4)
    val uLocSnpWait   = 3.U(4)
    val uLocAbsorbWb  = 4.U(4)
    val uLocAbsorbRsp = 5.U(4)
    val uLocP2pDat    = 6.U(4)
    val uUpReq        = 7.U(4)
    val uUpWrDat      = 8.U(4)
    val uUpWait       = 9.U(4)
    val uCancelWbRsp  = 10.U(4)

    val eIdle      = 0.U(3)
    val eWaitSame  = 1.U(3)
    val eSnpSend   = 2.U(3)
    val eSnpWait   = 3.U(3)
    val eAbsorbWb  = 4.U(3)
    val eAbsorbRsp = 5.U(3)
    val eSendDat   = 6.U(3)
    val eSendRsp   = 7.U(3)

    val sbNone = 0.U(2)
    val sbExt  = 1.U(2)
    val sbLoc  = 2.U(2)

    val reqState      = RegInit(0.U(4))
    val extState      = RegInit(0.U(3))
    val snpBus        = RegInit(0.U(2))
    val snpOutLock    = RegInit(false.B)
    val upDatLock     = RegInit(false.B)
    val upDatLockExt  = RegInit(false.B)

    val rrPtr         = RegInit(0.U(idxW))
    val owner         = RegInit(0.U(idxW))
    val savedReq      = Reg(new CoherentReq(linkP))
    val wrBufData     = Seq.fill(lineBeats)(RegInit(0.U(linkP.dataBits)))
    val wrBufMask     = Seq.fill(lineBeats)(RegInit(0.U(linkP.dataBytes)))
    val wrBufOp       = RegInit(0.U(3))
    val wrBufTxnId    = RegInit(0.U(linkP.txnIdBits))
    val wrBufDirty    = RegInit(false.B)
    val wrBufSingle   = RegInit(false.B)
    val wrColBeat     = RegInit(0.U(beatBits))
    val wrSendBeat    = RegInit(0.U(beatBits))

    val locPeerIdx    = RegInit(0.U(idxW))
    val locBufHit     = RegInit(false.B)
    val locBufDirty   = RegInit(false.B)
    val locBufData    = Seq.fill(lineBeats)(RegInit(0.U(linkP.dataBits)))
    val locDatBeat    = RegInit(0.U(beatBits))
    val locAbsTxnId   = RegInit(0.U(linkP.txnIdBits))

    val savedSnp      = Reg(new CoherentSnp(linkP))
    val extPeerIdx    = RegInit(0.U(idxW))
    val extBufHit     = RegInit(false.B)
    val extBufDirty   = RegInit(false.B)
    val extBufData    = Seq.fill(lineBeats)(RegInit(0.U(linkP.dataBits)))
    val extDatBeat    = RegInit(0.U(beatBits))
    val extAbsTxnId   = RegInit(0.U(linkP.txnIdBits))

    def incIdx(x: Referable[UInt])(using Block): Referable[UInt] =
      (x + 1.U(idxW)).asBits.bits(idxW - 1, 0).asUInt

    def incBeat(x: Referable[UInt])(using Block): Referable[UInt] =
      (x + 1.U(beatBits)).asBits.bits(beatBits - 1, 0).asUInt

    def lineOf56(addr: Referable[UInt])(using Block): Referable[UInt] =
      addr.asBits.bits(55, 6).asUInt

    def isWrReqOp(op: Referable[UInt])(using Block): Referable[Bool] =
      (op === CoherentReqOp.WriteBackFull.U(4)) |
        (op === CoherentReqOp.WriteNoSnp.U(4)) |
        (op === CoherentReqOp.WriteUnique.U(4))

    def isMemberWbMatch(i: Int, addr: Referable[UInt])(using Block): Referable[Bool] =
      !snpOutLock & io.down(i).req.valid &
        (io.down(i).req.bits.opcode === CoherentReqOp.WriteBackFull.U(4)) &
        (lineOf56(io.down(i).req.bits.addr) === lineOf56(addr))

    val extActive      = extState =/= eIdle
    val isWrReq        = isWrReqOp(savedReq.opcode)
    val reqIsWbFull    = savedReq.opcode === CoherentReqOp.WriteBackFull.U(4)
    val extSameLineReq = lineOf56(savedReq.addr) === lineOf56(savedSnp.addr)
    val extCancelUpWb  = (extState === eWaitSame) & (reqState === uUpReq) & reqIsWbFull & extSameLineReq

    // -------------------------------------------------------------------------
    // A. Orthogonal External Snoop Acceptance (io.up.snp) & Same-Line Check
    // -------------------------------------------------------------------------
    io.up.snp.ready := (extState === eIdle) & !io.reset.asBool
    when(io.up.snp.valid & io.up.snp.ready) {
      savedSnp    :<= io.up.snp.bits
      extPeerIdx  := 0.U(idxW)
      extBufHit   := false.B
      extBufDirty := false.B
      extDatBeat  := 0.U(beatBits)
      extState    := eWaitSame
    }

    when(extState === eWaitSame) {
      val waitCollect = (reqState === uCollectWr) & reqIsWbFull & extSameLineReq
      val waitP2p     = (reqState === uLocP2pDat) & extSameLineReq
      val waitWrDat   = (reqState === uUpWrDat) & reqIsWbFull & extSameLineReq
      when(extCancelUpWb) {
        for b <- 0 until lineBeats do extBufData(b) := wrBufData(b)
        extBufHit   := true.B
        extBufDirty := true.B
        extDatBeat  := 0.U(beatBits)
        extState    := eSendDat
        reqState    := uCancelWbRsp
      }.otherwise {
        when(!waitCollect & !waitP2p & !waitWrDat) {
          extState := eSnpSend
        }
      }
    }

    // -------------------------------------------------------------------------
    // B. Downstream Snoop-Bus Arbitration (extState priority, never depends on io.up.*)
    // -------------------------------------------------------------------------
    val extWaitP2p = (reqState === uLocP2pDat) & extSameLineReq
    when(snpBus === sbNone) {
      when((extState === eSnpSend) & !extWaitP2p) {
        snpBus := sbExt
      }.otherwise {
        when(reqState === uLocSnpSend) {
          snpBus := sbLoc
        }
      }
    }

    // -------------------------------------------------------------------------
    // C. Downstream Member Request Acceptance (uIdle + WB-absorb during snoops)
    // -------------------------------------------------------------------------
    val reqEligible = (0 until n).map[Referable[Bool]] { i =>
      val blockedByExt = extActive & (lineOf56(io.down(i).req.bits.addr) === lineOf56(savedSnp.addr))
      io.down(i).req.valid & !blockedByExt
    }
    val anyReqElig = reqEligible.reduce(_ | _)
    val pickIdx    = DitDahA3BusHelpers.roundRobinSelect(reqEligible, rrPtr)

    val downSnpValids = Wire(Vec(n, Bool()))
    val downSnpFires  = Wire(Vec(n, Bool()))

    for i <- 0 until n do
      val acceptNormal = (reqState === uIdle) & !io.reset.asBool & anyReqElig & (pickIdx === i.U(idxW))
      val extAbsWbNow  = (extState === eSnpSend) & (snpBus === sbExt) & (extPeerIdx === i.U(idxW)) &
        isMemberWbMatch(i, savedSnp.addr)
      val locAbsWbNow  = (reqState === uLocSnpSend) & (snpBus === sbLoc) & (locPeerIdx === i.U(idxW)) &
        isMemberWbMatch(i, savedReq.addr)

      io.down(i).req.ready := acceptNormal | extAbsWbNow | locAbsWbNow

      when(acceptNormal) {
        owner       := i.U(idxW)
        rrPtr       := ((i + 1) % n).U(idxW)
        savedReq    :<= io.down(i).req.bits
        wrColBeat  := 0.U(beatBits)
        wrSendBeat := 0.U(beatBits)
        locBufHit  := false.B
        locBufDirty := false.B
        locDatBeat := 0.U(beatBits)
        val op    = io.down(i).req.bits.opcode
        val cohRd = (op === CoherentReqOp.ReadUnique.U(4)) | (op === CoherentReqOp.ReadShared.U(4))
        locPeerIdx := (i == 0).B.?(1.U(idxW), 0.U(idxW))
        reqState   := isWrReqOp(op).?(uCollectWr, cohRd.?(uLocSnpSend, uUpReq))
      }
      when(extAbsWbNow) {
        extAbsTxnId := io.down(i).req.bits.txnId
        extState    := eAbsorbWb
      }
      when(locAbsWbNow) {
        locAbsTxnId := io.down(i).req.bits.txnId
        reqState    := uLocAbsorbWb
      }

      // Drive downstream snoop requests
      val isExtTgt = (extState === eSnpSend) & (snpBus === sbExt) & (extPeerIdx === i.U(idxW)) &
        !isMemberWbMatch(i, savedSnp.addr)
      val isLocTgt = (reqState === uLocSnpSend) & (snpBus === sbLoc) & (locPeerIdx === i.U(idxW)) &
        !isMemberWbMatch(i, savedReq.addr)
      val snpV = isExtTgt | isLocTgt
      downSnpValids(i) := snpV
      downSnpFires(i)  := snpV & io.down(i).snp.ready
      io.down(i).snp.valid           := snpV
      io.down(i).snp.bits.opcode     := isExtTgt.?(savedSnp.opcode, CoherentSnpOp.SnpUnique.U(3))
      io.down(i).snp.bits.addr       := isExtTgt.?(savedSnp.addr, savedReq.addr)
      io.down(i).snp.bits.txnId      := 0.U(linkP.txnIdBits)
      io.down(i).snp.bits.srcId      := 0.U(linkP.nodeIdBits)
      io.down(i).snp.bits.dstId      := 0.U(linkP.nodeIdBits)
      io.down(i).snp.bits.fwdId      := 0.U(linkP.nodeIdBits)
      io.down(i).snp.bits.retToSrc   := isExtTgt.?(savedSnp.retToSrc, true.B)
      io.down(i).snp.bits.invalidate := isExtTgt.?(savedSnp.invalidate, true.B)

      when(isExtTgt & io.down(i).snp.ready) { extState := eSnpWait }
      when(isLocTgt & io.down(i).snp.ready) { reqState := uLocSnpWait }

    val anyDownSnpV    = (0 until n).map[Referable[Bool]](i => downSnpValids(i)).reduce(_ | _)
    val anyDownSnpFire = (0 until n).map[Referable[Bool]](i => downSnpFires(i)).reduce(_ | _)
    when(anyDownSnpV & !anyDownSnpFire) { snpOutLock := true.B }
    when(anyDownSnpFire)                { snpOutLock := false.B }

    // -------------------------------------------------------------------------
    // D. Downstream DAT_OUT / RSP_OUT Demux (explicitly keyed by CHI DAT opcode)
    // -------------------------------------------------------------------------
    for i <- 0 until n do
      val dOutBits = io.down(i).datOut.bits
      val dOutOp   = dOutBits.opcode
      val dIsSnpD  = (dOutOp === CoherentDatOp.SnpRespData.U(3)) | (dOutOp === CoherentDatOp.CompDataFwd.U(3))
      val dIsWrD   = (dOutOp === CoherentDatOp.CopyBackWrData.U(3)) | (dOutOp === CoherentDatOp.NonCopyBackWrData.U(3))

      val extWaitI = (extState === eSnpWait) & (extPeerIdx === i.U(idxW))
      val locWaitI = (reqState === uLocSnpWait) & (locPeerIdx === i.U(idxW))
      val extAbsI  = (extState === eAbsorbWb) & (extPeerIdx === i.U(idxW))
      val locAbsI  = (reqState === uLocAbsorbWb) & (locPeerIdx === i.U(idxW))
      val colWrI   = (reqState === uCollectWr) & (owner === i.U(idxW))

      io.down(i).rspOut.ready := extWaitI | locWaitI
      io.down(i).datOut.ready := ((extWaitI | locWaitI) & dIsSnpD) | ((extAbsI | locAbsI | colWrI) & dIsWrD)

      // Collect write data into wrBuf before issuing upstream REQ
      when(colWrI & io.down(i).datOut.valid & dIsWrD) {
        for b <- 0 until lineBeats do
          when(dOutBits.beat === b.U(beatBits)) {
            wrBufData(b) := dOutBits.data
            wrBufMask(b) := dOutBits.mask
          }
        wrBufOp     := dOutOp
        wrBufTxnId  := dOutBits.txnId
        wrBufDirty  := dOutBits.dirty
        wrBufSingle := (wrColBeat === 0.U(beatBits)) & dOutBits.last
        when(dOutBits.last) {
          wrSendBeat := 0.U(beatBits)
          reqState   := uUpReq
        }.otherwise {
          wrColBeat := incBeat(wrColBeat)
        }
      }

      // External snoop data & absorbed WB data
      when(extWaitI & io.down(i).datOut.valid & dIsSnpD) {
        when(!extBufDirty | dOutBits.dirty) {
          for b <- 0 until lineBeats do
            when(dOutBits.beat === b.U(beatBits)) { extBufData(b) := dOutBits.data }
        }
        extBufHit   := true.B
        extBufDirty := extBufDirty | dOutBits.dirty
      }
      when(extAbsI & io.down(i).datOut.valid & dIsWrD) {
        for b <- 0 until lineBeats do
          when(dOutBits.beat === b.U(beatBits)) { extBufData(b) := dOutBits.data }
        extBufHit   := true.B
        extBufDirty := true.B
        when(dOutBits.last) { extState := eAbsorbRsp }
      }

      // Local peer snoop data & absorbed WB data
      when(locWaitI & io.down(i).datOut.valid & dIsSnpD) {
        when(!locBufDirty | dOutBits.dirty) {
          for b <- 0 until lineBeats do
            when(dOutBits.beat === b.U(beatBits)) { locBufData(b) := dOutBits.data }
        }
        locBufHit   := true.B
        locBufDirty := locBufDirty | dOutBits.dirty
      }
      when(locAbsI & io.down(i).datOut.valid & dIsWrD) {
        for b <- 0 until lineBeats do
          when(dOutBits.beat === b.U(beatBits)) { locBufData(b) := dOutBits.data }
        locBufHit   := true.B
        locBufDirty := true.B
        when(dOutBits.last) { reqState := uLocAbsorbRsp }
      }

      // External snoop rspOut completion
      when(extWaitI & io.down(i).rspOut.valid) {
        val hitThis   = (io.down(i).rspOut.bits.opcode =/= CoherentRspOp.SnpRespI.U(3)) | extBufHit
        val dirtyThis = extBufDirty | io.down(i).rspOut.bits.dirty
        extBufHit   := hitThis
        extBufDirty := dirtyThis
        when(extPeerIdx === (n - 1).U(idxW)) {
          val needDat = hitThis & (savedSnp.retToSrc | dirtyThis)
          snpBus     := sbNone
          extDatBeat := 0.U(beatBits)
          extState   := needDat.?(eSendDat, eSendRsp)
        }.otherwise {
          extPeerIdx := incIdx(extPeerIdx)
          extState   := eSnpSend
        }
      }

      // Local peer snoop rspOut completion (always sweep all peers != owner)
      when(locWaitI & io.down(i).rspOut.valid) {
        val hitThis   = (io.down(i).rspOut.bits.opcode =/= CoherentRspOp.SnpRespI.U(3)) | locBufHit
        val dirtyThis = locBufDirty | io.down(i).rspOut.bits.dirty
        locBufHit   := hitThis
        locBufDirty := dirtyThis
        val nextPeer = incIdx(locPeerIdx)
        val skipOwn  = (nextPeer === owner).?(incIdx(nextPeer), nextPeer)
        val atLast   = (locPeerIdx === (n - 1).U(idxW)) | ((nextPeer === owner) & (owner === (n - 1).U(idxW)))
        when(atLast) {
          snpBus := sbNone
          val canP2p = hitThis
          when(canP2p) {
            locDatBeat := 0.U(beatBits)
            reqState   := uLocP2pDat
          }.otherwise {
            reqState := uUpReq
          }
        }.otherwise {
          locPeerIdx := skipOwn
          reqState   := uLocSnpSend
        }
      }

    // -------------------------------------------------------------------------
    // E. Upstream REQ, Frame-Locked DAT_OUT, and RSP_OUT
    // -------------------------------------------------------------------------
    io.up.req.valid := (reqState === uUpReq) & !extCancelUpWb
    io.up.req.bits  :<= savedReq
    when(io.up.req.valid & io.up.req.ready) {
      wrSendBeat := 0.U(beatBits)
      reqState   := isWrReq.?(uUpWrDat, uUpWait)
    }

    val extDatBeatVal = Wire(UInt(linkP.dataBits)); extDatBeatVal := extBufData(0)
    val wrDatBeatVal  = Wire(UInt(linkP.dataBits)); wrDatBeatVal  := wrBufData(0)
    val wrDatMaskVal  = Wire(UInt(linkP.dataBytes)); wrDatMaskVal := wrBufMask(0)
    for b <- 1 until lineBeats do
      when(extDatBeat === b.U(beatBits)) { extDatBeatVal := extBufData(b) }
      when(wrSendBeat === b.U(beatBits)) {
        wrDatBeatVal := wrBufData(b)
        wrDatMaskVal := wrBufMask(b)
      }
    val extDatLast = extDatBeat === (lineBeats - 1).U(beatBits)
    val wrDatLast  = wrBufSingle | (wrSendBeat === (lineBeats - 1).U(beatBits))

    val rawExtDat   = extState === eSendDat
    val rawUpWrDat  = reqState === uUpWrDat
    val grantExtDat = upDatLock.?(upDatLockExt & rawExtDat, rawExtDat)
    val grantWrDat  = upDatLock.?(!upDatLockExt & rawUpWrDat, !rawExtDat & rawUpWrDat)

    io.up.datOut.valid            := grantExtDat | grantWrDat
    io.up.datOut.bits.opcode      := grantExtDat.?(CoherentDatOp.SnpRespData.U(3), wrBufOp)
    io.up.datOut.bits.txnId       := grantExtDat.?(0.U(linkP.txnIdBits), wrBufTxnId)
    io.up.datOut.bits.srcId       := 0.U(linkP.nodeIdBits)
    io.up.datOut.bits.dstId       := 0.U(linkP.nodeIdBits)
    io.up.datOut.bits.beat        := grantExtDat.?(extDatBeat, wrBufSingle.?(0.U(beatBits), wrSendBeat))
    io.up.datOut.bits.last        := grantExtDat.?(extDatLast, wrDatLast)
    io.up.datOut.bits.data        := grantExtDat.?(extDatBeatVal, wrDatBeatVal)
    io.up.datOut.bits.mask        := grantExtDat.?(fullBe, wrDatMaskVal)
    io.up.datOut.bits.dirty       := grantExtDat.?(extBufDirty, wrBufDirty)
    io.up.datOut.bits.fault       := false.B
    io.up.datOut.bits.exclusiveOk := false.B

    when(io.up.datOut.valid) {
      when(io.up.datOut.ready & io.up.datOut.bits.last) {
        upDatLock := false.B
      }.otherwise {
        upDatLock    := true.B
        upDatLockExt := grantExtDat
      }
    }
    when(grantExtDat & io.up.datOut.ready) {
      when(extDatLast) { extState := eSendRsp }
        .otherwise { extDatBeat := incBeat(extDatBeat) }
    }
    when(grantWrDat & io.up.datOut.ready) {
      when(wrDatLast) { reqState := uUpWait }
        .otherwise { wrSendBeat := incBeat(wrSendBeat) }
    }

    io.up.rspOut.valid            := extState === eSendRsp
    io.up.rspOut.bits.opcode      := (!extBufHit | savedSnp.invalidate).?(CoherentRspOp.SnpRespI.U(3), CoherentRspOp.SnpRespS.U(3))
    io.up.rspOut.bits.txnId       := 0.U(linkP.txnIdBits)
    io.up.rspOut.bits.srcId       := 0.U(linkP.nodeIdBits)
    io.up.rspOut.bits.dstId       := 0.U(linkP.nodeIdBits)
    io.up.rspOut.bits.fault       := false.B
    io.up.rspOut.bits.exclusiveOk := false.B
    io.up.rspOut.bits.dirty       := extBufHit & extBufDirty
    when(io.up.rspOut.valid & io.up.rspOut.ready) {
      extState := eIdle
    }

    // -------------------------------------------------------------------------
    // F. Upstream DAT_IN / RSP_IN (never blocked by extState) & P2P / WB-Absorb Rsp
    // -------------------------------------------------------------------------
    val locDatBeatVal = Wire(UInt(linkP.dataBits)); locDatBeatVal := locBufData(0)
    for b <- 1 until lineBeats do
      when(locDatBeat === b.U(beatBits)) { locDatBeatVal := locBufData(b) }
    val locDatLast = locDatBeat === (lineBeats - 1).U(beatBits)

    val ownerDatRdy = Wire(Bool()); ownerDatRdy := true.B
    val ownerRspRdy = Wire(Bool()); ownerRspRdy := true.B
    for i <- 0 until n do
      val isOwn = owner === i.U(idxW)
      when(isOwn) {
        ownerDatRdy := io.down(i).datIn.ready
        ownerRspRdy := io.down(i).rspIn.ready
      }
      val sendP2p = (reqState === uLocP2pDat) & isOwn
      val fwdDat  = (reqState === uUpWait) & isOwn & io.up.datIn.valid
      io.down(i).datIn.valid            := sendP2p | fwdDat
      io.down(i).datIn.bits.opcode      := sendP2p.?(CoherentDatOp.CompData.U(3), io.up.datIn.bits.opcode)
      io.down(i).datIn.bits.txnId       := sendP2p.?(savedReq.txnId, io.up.datIn.bits.txnId)
      io.down(i).datIn.bits.srcId       := 0.U(linkP.nodeIdBits)
      io.down(i).datIn.bits.dstId       := 0.U(linkP.nodeIdBits)
      io.down(i).datIn.bits.beat        := sendP2p.?(locDatBeat, io.up.datIn.bits.beat)
      io.down(i).datIn.bits.last        := sendP2p.?(locDatLast, io.up.datIn.bits.last)
      io.down(i).datIn.bits.data        := sendP2p.?(locDatBeatVal, io.up.datIn.bits.data)
      io.down(i).datIn.bits.mask        := sendP2p.?(fullBe, io.up.datIn.bits.mask)
      io.down(i).datIn.bits.dirty       := sendP2p.?(locBufDirty, io.up.datIn.bits.dirty)
      io.down(i).datIn.bits.fault       := sendP2p.?(false.B, io.up.datIn.bits.fault)
      io.down(i).datIn.bits.exclusiveOk := sendP2p.?(true.B, io.up.datIn.bits.exclusiveOk)

      val fwdRsp    = (reqState === uUpWait) & isOwn & io.up.rspIn.valid
      val cancelRsp = (reqState === uCancelWbRsp) & isOwn
      val extAbsRsp = (extState === eAbsorbRsp) & (extPeerIdx === i.U(idxW)) & !fwdRsp & !cancelRsp
      val locAbsRsp = (reqState === uLocAbsorbRsp) & (locPeerIdx === i.U(idxW)) & !fwdRsp & !cancelRsp
      val localWrRsp = cancelRsp | extAbsRsp | locAbsRsp
      io.down(i).rspIn.valid            := fwdRsp | localWrRsp
      io.down(i).rspIn.bits.opcode      := localWrRsp.?(CoherentRspOp.WriteResp.U(3), io.up.rspIn.bits.opcode)
      io.down(i).rspIn.bits.txnId       := localWrRsp.?(
        cancelRsp.?(savedReq.txnId, extAbsRsp.?(extAbsTxnId, locAbsTxnId)),
        io.up.rspIn.bits.txnId
      )
      io.down(i).rspIn.bits.srcId       := localWrRsp.?(0.U(linkP.nodeIdBits), io.up.rspIn.bits.srcId)
      io.down(i).rspIn.bits.dstId       := localWrRsp.?(0.U(linkP.nodeIdBits), io.up.rspIn.bits.dstId)
      io.down(i).rspIn.bits.fault       := localWrRsp.?(false.B, io.up.rspIn.bits.fault)
      io.down(i).rspIn.bits.exclusiveOk := localWrRsp.?(false.B, io.up.rspIn.bits.exclusiveOk)
      io.down(i).rspIn.bits.dirty       := localWrRsp.?(false.B, io.up.rspIn.bits.dirty)

      when(cancelRsp & io.down(i).rspIn.ready) {
        reqState := uIdle
      }
      when(extAbsRsp & io.down(i).rspIn.ready) {
        when(extPeerIdx === (n - 1).U(idxW)) {
          snpBus     := sbNone
          extDatBeat := 0.U(beatBits)
          extState   := eSendDat
        }.otherwise {
          extPeerIdx := incIdx(extPeerIdx)
          extState   := eSnpSend
        }
      }
      when(locAbsRsp & io.down(i).rspIn.ready) {
        val nextPeer = incIdx(locPeerIdx)
        val skipOwn  = (nextPeer === owner).?(incIdx(nextPeer), nextPeer)
        val atLast   = (locPeerIdx === (n - 1).U(idxW)) | ((nextPeer === owner) & (owner === (n - 1).U(idxW)))
        when(atLast) {
          snpBus     := sbNone
          locDatBeat := 0.U(beatBits)
          reqState   := uLocP2pDat
        }.otherwise {
          locPeerIdx := skipOwn
          reqState   := uLocSnpSend
        }
      }

    io.up.datIn.ready := (reqState === uUpWait) & ownerDatRdy
    io.up.rspIn.ready := (reqState === uUpWait) & ownerRspRdy

    when((reqState === uLocP2pDat) & ownerDatRdy) {
      when(locDatLast) { reqState := uIdle }
        .otherwise { locDatBeat := incBeat(locDatBeat) }
    }
    when((reqState === uUpWait) & io.up.datIn.valid & ownerDatRdy & io.up.datIn.bits.last) {
      reqState := uIdle
    }
    when((reqState === uUpWait) & io.up.rspIn.valid & ownerRspRdy) {
      reqState := uIdle
    }

// -----------------------------------------------------------------------------
// Integrated Multi-Hart CLINT (0x0200_0000 .. 0x0200_FFFF)
// -----------------------------------------------------------------------------

class DitDahA3ClintIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock       = Flipped(Clock())
  val reset       = Flipped(Reset())
  val axi         = Flipped(new AxiBundle(parameter.axi5Parameter.toAxi4Parameter))
  val timeValue   = Aligned(UInt(64))
  val irqSoftware = Aligned(UInt(parameter.hartCount))
  val irqTimer    = Aligned(UInt(parameter.hartCount))

@generator
object DitDahA3Clint
    extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3ClintIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3Clint"

  private def writeMasked64(oldVal: Referable[UInt], newVal: Referable[UInt], strb: Referable[UInt])(using
    Arena, Context, Block, InstanceContext
  ): Referable[UInt] =
    (7 to 0 by -1).map[Referable[Bits]] { b =>
      strb.asBits.bit(b).?(newVal.asBits.bits(8 * b + 7, 8 * b), oldVal.asBits.bits(8 * b + 7, 8 * b))
    }.reduce(_ ## _).asUInt

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3ClintIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val harts   = parameter.hartCount
    val axiP    = parameter.axi5Parameter.toAxi4Parameter
    val axi     = io.axi

    val msip     = Seq.fill(harts)(RegInit(false.B))
    val mtimecmp = Seq.fill(harts)(RegInit(((BigInt(1) << 64) - 1).U(64)))
    val mtime    = RegInit(0.U(64))
    val tickDiv  = RegInit(0.U(2))

    tickDiv := (tickDiv + 1.U(2)).asBits.bits(1, 0).asUInt
    val mtimeInc = tickDiv === 3.U(2)

    val rdValid  = RegInit(false.B)
    val rdId     = RegInit(0.U(axiP.idBits))
    val rdAddr   = RegInit(0.U(16))
    val rdRemLen = RegInit(0.U(8))
    val rdData   = RegInit(0.U(128))
    val wrGotAw  = RegInit(false.B)
    val wrAwId   = RegInit(0.U(axiP.idBits))
    val wrAddr   = RegInit(0.U(16))
    val bValid   = RegInit(false.B)
    val bId      = RegInit(0.U(axiP.idBits))

    def readClintBeat(base: Referable[UInt])(using Block): Referable[UInt] =
      val msipLo = (0 until harts).filter(h => ((h * 4) & 15) < 8).foldLeft[Referable[UInt]](0.U(64)) { (acc, h) =>
        val mBase = ((h * 4) & ~15).U(16)
        val sh    = ((h * 4) & 15) * 8
        val bit   = ((base === mBase) & msip(h)).?((BigInt(1) << sh).U(64), 0.U(64))
        (acc.asBits | bit.asBits).asUInt
      }
      val msipHi = (0 until harts).filter(h => ((h * 4) & 15) >= 8).foldLeft[Referable[UInt]](0.U(64)) { (acc, h) =>
        val mBase = ((h * 4) & ~15).U(16)
        val sh    = (((h * 4) & 15) - 8) * 8
        val bit   = ((base === mBase) & msip(h)).?((BigInt(1) << sh).U(64), 0.U(64))
        (acc.asBits | bit.asBits).asUInt
      }
      val lo = Wire(UInt(64)); lo := msipLo
      val hi = Wire(UInt(64)); hi := msipHi
      for h <- 0 until harts do
        val cmpBase = ((0x4000 + h * 8) & ~15).U(16)
        when(base === cmpBase) {
          if ((h * 8) & 15) == 0 then lo := mtimecmp(h)
          else hi := mtimecmp(h)
        }
      when(base === 0xbff0.U(16)) {
        hi := mtime
      }
      (hi.asBits ## lo.asBits).asUInt

    // Read channel (honors ar.len burst length, advancing 16B per beat)
    axi.ar.ready := !io.reset.asBool & !rdValid
    when(axi.ar.valid & axi.ar.ready) {
      val off  = axi.ar.bits.addr.asBits.bits(15, 0).asUInt
      val base = (off.asBits.bits(15, 4) ## 0.B(4)).asUInt
      rdValid  := true.B
      rdId     := axi.ar.bits.id
      rdAddr   := base
      rdRemLen := axi.ar.bits.len
      rdData   := readClintBeat(base)
    }
    axi.r.valid     := rdValid
    axi.r.bits.id   := rdId
    axi.r.bits.data := rdData
    axi.r.bits.resp := 0.U(2)
    axi.r.bits.last := rdRemLen === 0.U(8)
    axi.r.bits.user.foreach(_ := 0.U(axiP.userBits))
    when(rdValid & axi.r.ready) {
      when(rdRemLen === 0.U(8)) {
        rdValid := false.B
      }.otherwise {
        val nextBase = (rdAddr + 16.U(16)).asBits.bits(15, 0).asUInt
        rdAddr   := nextBase
        rdRemLen := (rdRemLen - 1.U(8)).asBits.bits(7, 0).asUInt
        rdData   := readClintBeat(nextBase)
      }
    }

    // Write channel (advances 16B per beat for multi-beat bursts)
    axi.aw.ready := !io.reset.asBool & !wrGotAw & !bValid
    axi.w.ready  := !io.reset.asBool & wrGotAw & !bValid
    when(axi.aw.valid & axi.aw.ready) {
      wrGotAw := true.B
      wrAwId  := axi.aw.bits.id
      wrAddr  := axi.aw.bits.addr.asBits.bits(15, 0).asUInt
    }

    val mtimeWritten = Wire(Bool()); mtimeWritten := false.B
    when(axi.w.valid & axi.w.ready) {
      val base   = (wrAddr.asBits.bits(15, 4) ## 0.B(4)).asUInt
      val loData = axi.w.bits.data.asBits.bits(63, 0).asUInt
      val hiData = axi.w.bits.data.asBits.bits(127, 64).asUInt
      val loStrb = axi.w.bits.strb.asBits.bits(7, 0).asUInt
      val hiStrb = axi.w.bits.strb.asBits.bits(15, 8).asUInt

      for h <- 0 until harts do
        val mBase = ((h * 4) & ~15).U(16)
        val lane  = (h * 4) & 15
        when(base === mBase) {
          when(axi.w.bits.strb.asBits.bit(lane)) {
            msip(h) := axi.w.bits.data.asBits.bit(lane * 8)
          }
        }
        val cmpBase = ((0x4000 + h * 8) & ~15).U(16)
        when(base === cmpBase) {
          if ((h * 8) & 15) == 0 then
            when(loStrb =/= 0.U(8)) { mtimecmp(h) := writeMasked64(mtimecmp(h), loData, loStrb) }
          else
            when(hiStrb =/= 0.U(8)) { mtimecmp(h) := writeMasked64(mtimecmp(h), hiData, hiStrb) }
        }
      when((base === 0xbff0.U(16)) & (hiStrb =/= 0.U(8))) {
        mtime        := writeMasked64(mtime, hiData, hiStrb)
        mtimeWritten := true.B
      }

      when(axi.w.bits.last) {
        wrGotAw := false.B
        bValid  := true.B
        bId     := wrAwId
      }.otherwise {
        wrAddr := (wrAddr + 16.U(16)).asBits.bits(15, 0).asUInt
      }
    }
    when(!mtimeWritten & mtimeInc) {
      mtime := (mtime + 1.U(64)).asBits.bits(63, 0).asUInt
    }

    axi.b.valid     := bValid
    axi.b.bits.id   := bId
    axi.b.bits.resp := 0.U(2)
    axi.b.bits.user.foreach(_ := 0.U(axiP.userBits))
    when(bValid & axi.b.ready) { bValid := false.B }

    io.timeValue   := mtime
    io.irqSoftware := msip.reverse.map[Referable[Bits]](_.asBits).reduce(_ ## _).asUInt
    io.irqTimer    := (0 until harts).reverse.map[Referable[Bits]](h => (mtime >= mtimecmp(h)).asBits).reduce(_ ## _).asUInt

// -----------------------------------------------------------------------------
// Top-Level Multi-Core DitDahA3Cluster (1..16 Harts, Private L2, CHI-E, CLINT)
// -----------------------------------------------------------------------------

class DitDahA3ClusterLayers(parameter: DitDahA3Parameter) extends LayerInterface(parameter):
  def layers = DitDahA3LayerSchema.unitLayers(parameter.enableFormalLayers)

class DitDahA3ClusterProbe(parameter: DitDahA3Parameter)
    extends DVBundle[DitDahA3Parameter, DitDahA3ClusterLayers](parameter)

class DitDahA3ClusterInterface(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock        = Flipped(Clock())
  val reset        = Flipped(Reset())
  val irqExternalM = Flipped(UInt(parameter.hartCount))
  val irqExternalS = Flipped(UInt(parameter.hartCount))
  val axi          = Option.when(!parameter.externalAxi5)(Aligned(new AxiBundle(parameter.axi5Parameter.toAxi4Parameter)))
  val axi5         = Option.when(parameter.externalAxi5)(Aligned(new Axi5Bundle(parameter.axi5Parameter)))
  val dmaAxi       = Option.when(parameter.enableCoherentDma)(Flipped(new AxiBundle(parameter.axi5Parameter.toAxi4Parameter)))
  val hartTrapped  = Aligned(UInt(parameter.hartCount))
  val hartBusy     = Aligned(UInt(parameter.hartCount))
  val fabricIdle       = Aligned(Bool())
  val snoopCount       = Aligned(UInt(32))
  val l3HitCount       = Option.when(parameter.l3CacheBytes > 0)(Aligned(UInt(32)))
  val alwaysOnClock    = Option.when(parameter.enablePowerCtrl)(Flipped(Clock()))
  val jtag             = Option.when(parameter.enableDebug)(Aligned(new JtagPort))
  val ndmreset         = Option.when(parameter.enableDebug)(Aligned(Bool()))
  val qChannel         = Option.when(parameter.enablePowerCtrl)(Aligned(new PowerQChannel))
  val dft              = Option.when(parameter.enableDftPins)(Aligned(new DftPins))
  val resetVectorStrap = Option.when(parameter.enableExternalResetVector)(Flipped(UInt(64)))
  val perHartReset     = Option.when(parameter.enablePerHartReset)(Flipped(UInt(parameter.hartCount)))
  val rnmi             = Option.when(parameter.enableSmrnmi)(Flipped(UInt(parameter.hartCount)))
  val coreSleeping     = Option.when(parameter.enablePowerCtrl)(Aligned(UInt(parameter.hartCount)))
  val hartHalted       = Option.when(parameter.enableDebug)(Aligned(UInt(parameter.hartCount)))
  val plicSourceIrq    = Option.when(parameter.enablePlic)(Flipped(UInt(parameter.plicSources)))
  val plicEdgeTriggered = Option.when(parameter.enablePlic)(Flipped(UInt(parameter.plicSources)))
  val eccInject        = Option.when(parameter.enableEcc)(Flipped(new DitDahA3EccInject))
  val eccCorrected     = Option.when(parameter.enableEcc)(Aligned(UInt(64)))
  val reriCeIrq        = Option.when(parameter.enableEcc)(Aligned(Bool()))
  val reriUeFatal      = Option.when(parameter.enableEcc)(Aligned(Bool()))
  val reriValidSummary = Option.when(parameter.enableEcc)(Aligned(UInt(math.max(1, parameter.reriRecords))))

@generator
object DitDahA3Cluster
    extends Generator[DitDahA3Parameter, DitDahA3ClusterLayers, DitDahA3ClusterInterface, DitDahA3ClusterProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3Cluster"

  private def wireChiLink(src: Ref[ChiELinkPort], dst: Ref[ChiELinkPort], hasSnp: Boolean, hasSysco: Boolean)(using
    Arena, Context, Block, InstanceContext
  ): Unit =
    dst.txSActive       := src.txSActive
    dst.txLinkActiveReq := src.txLinkActiveReq
    src.txLinkActiveAck := dst.txLinkActiveAck
    src.rxSActive       := dst.rxSActive
    src.rxLinkActiveReq := dst.rxLinkActiveReq
    dst.rxLinkActiveAck := src.rxLinkActiveAck

    dst.txReq.flitPend := src.txReq.flitPend
    dst.txReq.flitV    := src.txReq.flitV
    dst.txReq.flit     := src.txReq.flit
    src.txReq.lcrdv    := dst.txReq.lcrdv

    dst.txRsp.flitPend := src.txRsp.flitPend
    dst.txRsp.flitV    := src.txRsp.flitV
    dst.txRsp.flit     := src.txRsp.flit
    src.txRsp.lcrdv    := dst.txRsp.lcrdv

    dst.txDat.flitPend := src.txDat.flitPend
    dst.txDat.flitV    := src.txDat.flitV
    dst.txDat.flit     := src.txDat.flit
    src.txDat.lcrdv    := dst.txDat.lcrdv

    src.rxRsp.flitPend := dst.rxRsp.flitPend
    src.rxRsp.flitV    := dst.rxRsp.flitV
    src.rxRsp.flit     := dst.rxRsp.flit
    dst.rxRsp.lcrdv    := src.rxRsp.lcrdv

    src.rxDat.flitPend := dst.rxDat.flitPend
    src.rxDat.flitV    := dst.rxDat.flitV
    src.rxDat.flit     := dst.rxDat.flit
    dst.rxDat.lcrdv    := src.rxDat.lcrdv

    if hasSnp then
      val sSnp = src.rxSnp.get
      val dSnp = dst.rxSnp.get
      sSnp.flitPend := dSnp.flitPend
      sSnp.flitV    := dSnp.flitV
      sSnp.flit     := dSnp.flit
      dSnp.lcrdv    := sSnp.lcrdv

    if hasSysco then
      dst.txSyscoReq.get := src.txSyscoReq.get
      src.txSyscoAck.get := dst.txSyscoAck.get
      src.rxSyscoReq.get := dst.rxSyscoReq.get
      dst.rxSyscoAck.get := src.rxSyscoAck.get

  private def wireCoherentLink(src: Ref[CoherentLinkPort], dst: Ref[CoherentLinkPort])(using
    Arena, Context, Block, InstanceContext
  ): Unit =
    dst.req.valid    := src.req.valid
    dst.req.bits     :<= src.req.bits
    src.req.ready    := dst.req.ready

    src.snp.valid    := dst.snp.valid
    src.snp.bits     :<= dst.snp.bits
    dst.snp.ready    := src.snp.ready

    dst.rspOut.valid := src.rspOut.valid
    dst.rspOut.bits  :<= src.rspOut.bits
    src.rspOut.ready := dst.rspOut.ready

    src.rspIn.valid  := dst.rspIn.valid
    src.rspIn.bits   :<= dst.rspIn.bits
    dst.rspIn.ready  := src.rspIn.ready

    dst.datOut.valid := src.datOut.valid
    dst.datOut.bits  :<= src.datOut.bits
    src.datOut.ready := dst.datOut.ready

    src.datIn.valid  := dst.datIn.valid
    src.datIn.bits   :<= dst.datIn.bits
    dst.datIn.ready  := src.datIn.ready

  private def wireSbaOnlyToRni(
    axiP: Axi5Parameter,
    sba: Ref[SbaAxiPort],
    dst: Ref[AxiBundle]
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope): Unit =
    val sbaRdHi   = RegInit(false.B)
    val sbaWrHi   = RegInit(false.B)
    val sbaAwSeen = RegInit(false.B)
    val wrHiEff   = sbaAwSeen.?(sbaWrHi, sba.aw.bits.addr.asBits.bit(3))

    dst.ar.valid      := sba.ar.valid
    dst.ar.bits.id    := (0.B(axiP.idBits - 1) ## sba.ar.bits.id.asBits).asUInt
    dst.ar.bits.addr  := sba.ar.bits.addr
    dst.ar.bits.len   := sba.ar.bits.len
    dst.ar.bits.size  := sba.ar.bits.size
    dst.ar.bits.burst := sba.ar.bits.burst
    dst.ar.bits.lock  := sba.ar.bits.lock
    dst.ar.bits.cache := sba.ar.bits.cache
    dst.ar.bits.prot  := sba.ar.bits.prot
    dst.ar.bits.qos   := sba.ar.bits.qos
    dst.ar.bits.region.foreach(_ := 0.U(axiP.regionBits))
    dst.ar.bits.user.foreach(_ := 0.U(axiP.userBits))
    sba.ar.ready := dst.ar.ready
    when(sba.ar.valid & sba.ar.ready) { sbaRdHi := sba.ar.bits.addr.asBits.bit(3) }

    sba.r.valid     := dst.r.valid
    sba.r.bits.id   := 0.U(1)
    sba.r.bits.data := sbaRdHi.?(dst.r.bits.data.asBits.bits(127, 64).asUInt, dst.r.bits.data.asBits.bits(63, 0).asUInt)
    sba.r.bits.resp := dst.r.bits.resp
    sba.r.bits.last := dst.r.bits.last
    dst.r.ready     := sba.r.ready

    dst.aw.valid      := sba.aw.valid
    dst.aw.bits.id    := (0.B(axiP.idBits - 1) ## sba.aw.bits.id.asBits).asUInt
    dst.aw.bits.addr  := sba.aw.bits.addr
    dst.aw.bits.len   := sba.aw.bits.len
    dst.aw.bits.size  := sba.aw.bits.size
    dst.aw.bits.burst := sba.aw.bits.burst
    dst.aw.bits.lock  := sba.aw.bits.lock
    dst.aw.bits.cache := sba.aw.bits.cache
    dst.aw.bits.prot  := sba.aw.bits.prot
    dst.aw.bits.qos   := sba.aw.bits.qos
    dst.aw.bits.region.foreach(_ := 0.U(axiP.regionBits))
    dst.aw.bits.user.foreach(_ := 0.U(axiP.userBits))
    sba.aw.ready := dst.aw.ready
    when(sba.aw.valid & sba.aw.ready) {
      sbaWrHi   := sba.aw.bits.addr.asBits.bit(3)
      sbaAwSeen := !(sba.w.valid & dst.w.ready)
    }

    dst.w.valid     := sba.w.valid
    dst.w.bits.data := wrHiEff.?((sba.w.bits.data.asBits ## 0.B(64)).asUInt, (0.B(64) ## sba.w.bits.data.asBits).asUInt)
    dst.w.bits.strb := wrHiEff.?((sba.w.bits.strb.asBits ## 0.B(8)).asUInt, (0.B(8) ## sba.w.bits.strb.asBits).asUInt)
    dst.w.bits.last := sba.w.bits.last
    dst.w.bits.user.foreach(_ := 0.U(axiP.userBits))
    sba.w.ready := dst.w.ready
    when(sba.w.valid & sba.w.ready) { sbaAwSeen := false.B }

    sba.b.valid     := dst.b.valid
    sba.b.bits.id   := 0.U(1)
    sba.b.bits.resp := dst.b.bits.resp
    dst.b.ready     := sba.b.ready

  private def wireDmaAndSbaToRni(
    axiP: Axi5Parameter,
    extDma: Ref[AxiBundle],
    sba: Ref[SbaAxiPort],
    dst: Ref[AxiBundle]
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope): Unit =
    val extIdW    = axiP.idBits
    val sbaIdVal  = (1.B(1) ## 0.B(extIdW)).asUInt
    val sbaRdHi   = RegInit(false.B)
    val sbaWrHi   = RegInit(false.B)
    val wrOwner   = RegInit(0.U(2)) // 0=idle, 1=dma, 2=sba
    val arLock    = RegInit(false.B)
    val arLockSba = RegInit(false.B)
    val pickSbaAr = arLock.?(arLockSba, !extDma.ar.valid & sba.ar.valid)
    val arOutV    = arLock.?(arLockSba.?(sba.ar.valid, extDma.ar.valid), extDma.ar.valid | sba.ar.valid)
    dst.ar.valid      := arOutV
    dst.ar.bits.id    := pickSbaAr.?(sbaIdVal, (0.B(1) ## extDma.ar.bits.id.asBits).asUInt)
    dst.ar.bits.addr  := pickSbaAr.?(sba.ar.bits.addr, extDma.ar.bits.addr)
    dst.ar.bits.len   := pickSbaAr.?(sba.ar.bits.len, extDma.ar.bits.len)
    dst.ar.bits.size  := pickSbaAr.?(sba.ar.bits.size, extDma.ar.bits.size)
    dst.ar.bits.burst := pickSbaAr.?(sba.ar.bits.burst, extDma.ar.bits.burst)
    dst.ar.bits.lock  := pickSbaAr.?(sba.ar.bits.lock, extDma.ar.bits.lock)
    dst.ar.bits.cache := pickSbaAr.?(sba.ar.bits.cache, extDma.ar.bits.cache)
    dst.ar.bits.prot  := pickSbaAr.?(sba.ar.bits.prot, extDma.ar.bits.prot)
    dst.ar.bits.qos   := pickSbaAr.?(sba.ar.bits.qos, extDma.ar.bits.qos)
    dst.ar.bits.region.foreach(_ := 0.U(axiP.regionBits))
    dst.ar.bits.user.foreach(_ := 0.U(axiP.userBits))
    extDma.ar.ready := !pickSbaAr & dst.ar.ready
    sba.ar.ready    := pickSbaAr & dst.ar.ready
    when(dst.ar.valid & !dst.ar.ready) {
      arLock    := true.B
      arLockSba := pickSbaAr
    }.otherwise {
      arLock := false.B
    }
    when(sba.ar.valid & sba.ar.ready) { sbaRdHi := sba.ar.bits.addr.asBits.bit(3) }

    val rIsSba = dst.r.bits.id.asBits.bit(extIdW)
    extDma.r.valid     := dst.r.valid & !rIsSba
    extDma.r.bits.id   := dst.r.bits.id.asBits.bits(extIdW - 1, 0).asUInt
    extDma.r.bits.data := dst.r.bits.data
    extDma.r.bits.resp := dst.r.bits.resp
    extDma.r.bits.last := dst.r.bits.last
    extDma.r.bits.user.foreach(_ := 0.U(axiP.userBits))
    sba.r.valid     := dst.r.valid & rIsSba
    sba.r.bits.id   := 0.U(1)
    sba.r.bits.data := sbaRdHi.?(dst.r.bits.data.asBits.bits(127, 64).asUInt, dst.r.bits.data.asBits.bits(63, 0).asUInt)
    sba.r.bits.resp := dst.r.bits.resp
    sba.r.bits.last := dst.r.bits.last
    dst.r.ready     := rIsSba.?(sba.r.ready, extDma.r.ready)

    val awLock    = RegInit(false.B)
    val awLockSba = RegInit(false.B)
    val pickSbaAw = (wrOwner === 0.U(2)) & awLock.?(awLockSba & sba.aw.valid, !extDma.aw.valid & sba.aw.valid)
    val pickDmaAw = (wrOwner === 0.U(2)) & awLock.?(!awLockSba & extDma.aw.valid, extDma.aw.valid)
    dst.aw.valid      := pickDmaAw | pickSbaAw
    dst.aw.bits.id    := pickSbaAw.?(sbaIdVal, (0.B(1) ## extDma.aw.bits.id.asBits).asUInt)
    dst.aw.bits.addr  := pickSbaAw.?(sba.aw.bits.addr, extDma.aw.bits.addr)
    dst.aw.bits.len   := pickSbaAw.?(sba.aw.bits.len, extDma.aw.bits.len)
    dst.aw.bits.size  := pickSbaAw.?(sba.aw.bits.size, extDma.aw.bits.size)
    dst.aw.bits.burst := pickSbaAw.?(sba.aw.bits.burst, extDma.aw.bits.burst)
    dst.aw.bits.lock  := pickSbaAw.?(sba.aw.bits.lock, extDma.aw.bits.lock)
    dst.aw.bits.cache := pickSbaAw.?(sba.aw.bits.cache, extDma.aw.bits.cache)
    dst.aw.bits.prot  := pickSbaAw.?(sba.aw.bits.prot, extDma.aw.bits.prot)
    dst.aw.bits.qos   := pickSbaAw.?(sba.aw.bits.qos, extDma.aw.bits.qos)
    dst.aw.bits.region.foreach(_ := 0.U(axiP.regionBits))
    dst.aw.bits.user.foreach(_ := 0.U(axiP.userBits))
    extDma.aw.ready := pickDmaAw & dst.aw.ready
    sba.aw.ready    := pickSbaAw & dst.aw.ready
    when(dst.aw.valid & !dst.aw.ready) {
      awLock    := true.B
      awLockSba := pickSbaAw
    }.otherwise {
      awLock := false.B
    }
    when(extDma.aw.valid & extDma.aw.ready) { wrOwner := 1.U(2) }
    when(sba.aw.valid & sba.aw.ready) {
      wrOwner := 2.U(2)
      sbaWrHi := sba.aw.bits.addr.asBits.bit(3)
    }

    val wIsSba = wrOwner === 2.U(2)
    val wIsDma = wrOwner === 1.U(2)
    dst.w.valid     := (wIsDma & extDma.w.valid) | (wIsSba & sba.w.valid)
    dst.w.bits.data := wIsSba.?(
      sbaWrHi.?((sba.w.bits.data.asBits ## 0.B(64)).asUInt, (0.B(64) ## sba.w.bits.data.asBits).asUInt),
      extDma.w.bits.data
    )
    dst.w.bits.strb := wIsSba.?(
      sbaWrHi.?((sba.w.bits.strb.asBits ## 0.B(8)).asUInt, (0.B(8) ## sba.w.bits.strb.asBits).asUInt),
      extDma.w.bits.strb
    )
    dst.w.bits.last := wIsSba.?(sba.w.bits.last, extDma.w.bits.last)
    dst.w.bits.user.foreach(_ := 0.U(axiP.userBits))
    extDma.w.ready := wIsDma & dst.w.ready
    sba.w.ready    := wIsSba & dst.w.ready
    when(dst.w.valid & dst.w.ready & dst.w.bits.last) { wrOwner := 0.U(2) }

    val bIsSba = dst.b.bits.id.asBits.bit(extIdW)
    extDma.b.valid     := dst.b.valid & !bIsSba
    extDma.b.bits.id   := dst.b.bits.id.asBits.bits(extIdW - 1, 0).asUInt
    extDma.b.bits.resp := dst.b.bits.resp
    extDma.b.bits.user.foreach(_ := 0.U(axiP.userBits))
    sba.b.valid     := dst.b.valid & bIsSba
    sba.b.bits.id   := 0.U(1)
    sba.b.bits.resp := dst.b.bits.resp
    dst.b.ready     := bIsSba.?(sba.b.ready, extDma.b.ready)

  def architecture(parameter: DitDahA3Parameter) =
    parameter.validateRtl()
    require(parameter.chiInterconnect, "DitDahA3Cluster requires chiInterconnect = true")
    require(parameter.archRegs == 32, "DitDahA3Cluster requires archRegs == 32")

    val io = summon[Interface[DitDahA3ClusterInterface]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val harts      = parameter.hartCount
    val l2Bytes    = if parameter.l2CacheBytes == 0 then 65536 else parameter.l2CacheBytes
    val coreParam  = parameter.copy(l2CacheBytes = l2Bytes, enableTrace = false, enableFormalLayers = false)
    val chiParam   = parameter.chiParameter.copy(enableFormalLayers = false)
    val chiNoSysco = chiParam.copy(enableSysco = false)

    val numRnf    = math.min(harts, 4)
    val rnfIds    = (0 until numRnf).toVector
    val needRni   = parameter.enableCoherentDma || parameter.enableDebug
    val rniIds    = if needRni then Vector(8) else Vector.empty[Int]
    val hnfId     = 16
    val snfId     = 32
    val samSize   = BigInt(1) << (chiParam.addrBits - 1)
    val hasL3      = parameter.l3CacheBytes > 0
    val dirEntries = if hasL3 then parameter.l3CacheBytes / 64 else if harts >= 4 then 256 else 128

    // -------------------------------------------------------------------------
    // 1. Integrated CLINT, Optional PLIC 1.0, and Optional RERI 1.0 Error Bank
    // -------------------------------------------------------------------------
    val clint = DitDahA3Clint.instantiate(coreParam)
    clint.io.clock := io.clock
    clint.io.reset := io.reset

    val plicOpt = Option.when(parameter.enablePlic) {
      val plic = DitDahA3Plic.instantiate(coreParam)
      plic.io.clock         := io.clock
      plic.io.reset         := io.reset
      plic.io.sourceIrq     := io.plicSourceIrq.get
      plic.io.edgeTriggered := io.plicEdgeTriggered.get
      plic
    }

    val reriOpt = Option.when(parameter.enableEcc) {
      val reri = DitDahA3Reri.instantiate(coreParam)
      reri.io.clock := io.clock
      reri.io.reset := io.reset
      reri
    }

    // -------------------------------------------------------------------------
    // 2. Per-Hart Core + Private 8-Way L2 Cache + L2-CHI Adapter
    // -------------------------------------------------------------------------
    val cores = (0 until harts).map { _ =>
      val coreInst = DitDahA3Module.instantiate(coreParam)
      coreInst
    }
    val l2s = (0 until harts).map { _ =>
      val l2Inst = DitDahA3L2Cache.instantiate(coreParam)
      l2Inst
    }
    val adapters = (0 until harts).map { _ =>
      val l2AdapterInst = DitDahA3L2ChiAdapter.instantiate(coreParam)
      l2AdapterInst
    }

    val dftResetBypass = io.dft.map(_.dftResetBypass).getOrElse(false.B)
    val ndmresetWire   = Wire(Bool()); ndmresetWire := false.B
    val ndmResetActive = !dftResetBypass & ndmresetWire
    val l2ResetSig     = Wire(new DebugReset.Signal)
    l2ResetSig.value  := (io.reset.asBool | ndmResetActive).asReset
    val perHartRstMask = (0 until harts).map { h =>
      val ph = io.perHartReset.map(_.asBits.bit(h)).getOrElse(false.B)
      !dftResetBypass & (ph | ndmresetWire)
    }

    for h <- 0 until harts do
      val c = cores(h)
      val l = l2s(h)
      val a = adapters(h)
      val coreRstH = perHartRstMask(h)

      val hartResetSig = Wire(new DebugReset.Signal)
      hartResetSig.value := (io.reset.asBool | coreRstH).asReset
      c.io.clock        := io.clock
      c.io.reset        := hartResetSig.value
      c.io.hartId       := h.U(64)
      c.io.timeValue    := clint.io.timeValue
      c.io.irqSoftware  := clint.io.irqSoftware.asBits.bit(h)
      c.io.irqTimer     := clint.io.irqTimer.asBits.bit(h)
      c.io.irqExternalM := io.irqExternalM.asBits.bit(h) | plicOpt.map(_.io.meip.asBits.bit(h)).getOrElse(false.B)
      c.io.irqExternalS := io.irqExternalS.asBits.bit(h) | plicOpt.map(_.io.seip.asBits.bit(h)).getOrElse(false.B)
      c.io.resetVectorStrap.foreach(_ := io.resetVectorStrap.get)
      c.io.rnmi.foreach(_ := io.rnmi.get.asBits.bit(h) | (if h == 0 then reriOpt.map(_.io.ueFatal).getOrElse(false.B) else false.B))
      c.io.alwaysOnClock.foreach(_ := io.alwaysOnClock.get)
      c.io.qChannel.foreach { q =>
        q.qreqn       := true.B
        q.l2FlushDone := false.B
      }
      c.io.dft.foreach { d =>
        val src = io.dft.get
        d.dftScanEnable  := src.dftScanEnable
        d.dftClockBypass := src.dftClockBypass
        d.dftResetBypass := src.dftResetBypass
        d.dftMbistMode   := src.dftMbistMode
      }

      l.io.clock    := io.clock
      l.io.reset    := l2ResetSig.value
      l.io.flushReq := false.B

      // Core AXI -> L2 upAxi (isolated while hart is held in per-hart/ndm reset)
      l.io.upAxi.ar.valid := !coreRstH & c.io.axi.ar.valid
      l.io.upAxi.ar.bits  :<= c.io.axi.ar.bits
      c.io.axi.ar.ready   := !coreRstH & l.io.upAxi.ar.ready
      c.io.axi.r.valid    := !coreRstH & l.io.upAxi.r.valid
      c.io.axi.r.bits     :<= l.io.upAxi.r.bits
      l.io.upAxi.r.ready  := coreRstH | c.io.axi.r.ready
      l.io.upAxi.aw.valid := !coreRstH & c.io.axi.aw.valid
      l.io.upAxi.aw.bits  :<= c.io.axi.aw.bits
      c.io.axi.aw.ready   := !coreRstH & l.io.upAxi.aw.ready
      l.io.upAxi.w.valid  := !coreRstH & c.io.axi.w.valid
      l.io.upAxi.w.bits   :<= c.io.axi.w.bits
      c.io.axi.w.ready    := !coreRstH & l.io.upAxi.w.ready
      c.io.axi.b.valid    := !coreRstH & l.io.upAxi.b.valid
      c.io.axi.b.bits     :<= l.io.upAxi.b.bits
      l.io.upAxi.b.ready  := coreRstH | c.io.axi.b.ready

      // L2 back-invalidation <-> Core L1D (auto-ack clean when core is held in reset)
      val autoInvPend = RegInit(false.B)
      val useAutoInv  = coreRstH | autoInvPend
      when(ndmResetActive) {
        autoInvPend := false.B
      }.otherwise {
        when(autoInvPend & l.io.backInvResp.ready) { autoInvPend := false.B }
        when(coreRstH & l.io.backInvReq.valid & !autoInvPend) { autoInvPend := true.B }
      }
      c.io.backInvReq.get.valid  := !useAutoInv & l.io.backInvReq.valid
      c.io.backInvReq.get.bits   :<= l.io.backInvReq.bits
      l.io.backInvReq.ready      := useAutoInv.?(coreRstH & !autoInvPend, c.io.backInvReq.get.ready)
      l.io.backInvResp.valid     := autoInvPend | (!coreRstH & c.io.backInvResp.get.valid)
      l.io.backInvResp.bits.dirty := !useAutoInv & c.io.backInvResp.get.bits.dirty
      for b <- 0 until 4 do
        l.io.backInvResp.bits.data(b) := useAutoInv.?(0.U(128), c.io.backInvResp.get.bits.data(b))
      c.io.backInvResp.get.ready := !useAutoInv & l.io.backInvResp.ready

      // L2 downAxi + snoop <-> Adapter
      a.io.clock := io.clock
      a.io.reset := l2ResetSig.value
      a.io.l2Axi.ar.valid := l.io.downAxi.ar.valid
      a.io.l2Axi.ar.bits  :<= l.io.downAxi.ar.bits
      l.io.downAxi.ar.ready := a.io.l2Axi.ar.ready
      l.io.downAxi.r.valid  := a.io.l2Axi.r.valid
      l.io.downAxi.r.bits   :<= a.io.l2Axi.r.bits
      a.io.l2Axi.r.ready    := l.io.downAxi.r.ready
      a.io.l2Axi.aw.valid := l.io.downAxi.aw.valid
      a.io.l2Axi.aw.bits  :<= l.io.downAxi.aw.bits
      l.io.downAxi.aw.ready := a.io.l2Axi.aw.ready
      a.io.l2Axi.w.valid  := l.io.downAxi.w.valid
      a.io.l2Axi.w.bits   :<= l.io.downAxi.w.bits
      l.io.downAxi.w.ready  := a.io.l2Axi.w.ready
      l.io.downAxi.b.valid  := a.io.l2Axi.b.valid
      l.io.downAxi.b.bits   :<= a.io.l2Axi.b.bits
      a.io.l2Axi.b.ready    := l.io.downAxi.b.ready

      l.io.fillPassDirty.get := a.io.l2FillPassDirty
      l.io.snoopReq.valid    := a.io.l2SnoopReq.valid
      l.io.snoopReq.bits     :<= a.io.l2SnoopReq.bits
      a.io.l2SnoopReq.ready  := l.io.snoopReq.ready
      a.io.l2SnoopResp.valid := l.io.snoopResp.valid
      a.io.l2SnoopResp.bits  :<= l.io.snoopResp.bits
      l.io.snoopResp.ready   := a.io.l2SnoopResp.ready

    // -------------------------------------------------------------------------
    // 3. CHI-E Fabric: RN-Fs (1..4), ICN (Crossbar/Ring), HN-F, SN-F, opt RN-I
    // -------------------------------------------------------------------------
    val rnfs = rnfIds.map { nid =>
      val chiRnfInst = DitDahA3ChiRnf.instantiate(
        DitDahA3ChiRnfParameter(
          chi = chiParam,
          mshrCount = 4,
          nodeId = nid,
          defaultHomeNodeId = hnfId,
          linkPhysicalAddressBits = 56,
          linkTxnIdBits = 6,
          linkNodeIdBits = 4,
          enableFormalLayers = false,
          moduleNameOverride = s"DitDahA3ChiRnf_n$nid"
        )
      )
      chiRnfInst
    }

    val clusterSyscoReq = Wire(Bool()); clusterSyscoReq := !io.reset.asBool
    for g <- 0 until numRnf do
      val rnf = rnfs(g)
      rnf.io.clock.clock := io.clock
      rnf.io.reset.reset := io.reset
      rnf.io.linkEnable  := !io.reset.asBool
      rnf.io.syscoReqIn.foreach(_ := clusterSyscoReq)

      val members = (0 until harts).filter(_ % numRnf == g)
      if members.size == 1 then
        wireCoherentLink(adapters(members.head).io.link, rnf.io.cluster)
      else
        val gmux = DitDahA3GroupMux.instantiate(DitDahA3GroupMuxParameter(parameter.chiDataBits, members.size))
        gmux.io.clock := io.clock
        gmux.io.reset := io.reset
        for (h, idx) <- members.zipWithIndex do
          wireCoherentLink(adapters(h).io.link, gmux.io.down(idx))
        wireCoherentLink(gmux.io.up, rnf.io.cluster)

    val icn = DitDahA3ChiIcn.instantiate(
      DitDahA3ChiIcnParameter(
        chi = chiParam,
        topology = parameter.chiTopology,
        rnfNodeIds = rnfIds,
        rniNodeIds = rniIds,
        hnfNodeIds = Vector(hnfId),
        snfNodeIds = Vector(snfId),
        samRanges = Vector(AddressRange("cluster0", BigInt(0), samSize)),
        samHnfIndex = Vector(0),
        enableFormalLayers = false,
        exportIdle = true
      )
    )
    icn.io.clock.clock := io.clock
    icn.io.reset.reset := io.reset

    val hnf = DitDahA3ChiHnf.instantiate(
      DitDahA3ChiHnfParameter(
        chi = chiParam,
        hnfNodeId = hnfId,
        snfNodeId = snfId,
        rnfNodeIds = rnfIds,
        rniNodeIds = rniIds,
        pocEntries = 8,
        dirEntries = dirEntries,
        dirWays = 4,
        l3CacheBytes = parameter.l3CacheBytes,
        enableEcc = parameter.enableEcc,
        enableFormalLayers = false,
        exportIdle = true
      )
    )
    hnf.io.clock.clock := io.clock
    hnf.io.reset.reset := io.reset

    val axiP = parameter.axi5Parameter
    val snf = DitDahA3ChiSnfAxiBridge.instantiate(
      DitDahA3ChiSnfAxiBridgeParameter(
        chi = chiNoSysco,
        axiAddressBits = axiP.addressBits,
        axiDataBits = axiP.dataBits,
        axiIdBits = axiP.idBits,
        axiRegionBits = axiP.regionBits,
        slots = 4,
        nodeId = snfId,
        enableEarlyWriteAck = false,
        enableAxi5 = parameter.externalAxi5,
        enableAxi5Atomic = parameter.externalAxi5,
        enableAxi5Wakeup = parameter.externalAxi5,
        enableAxi5Poison = false,
        enableFormalLayers = false
      )
    )
    snf.io.clock.clock := io.clock
    snf.io.reset.reset := io.reset
    snf.io.txEnable    := !io.reset.asBool

    val dmaAndSba    = parameter.enableCoherentDma && parameter.enableDebug
    val rniAxiIdBits = axiP.idBits + (if dmaAndSba then 1 else 0)
    val rniOpt = Option.when(needRni) {
      val rni = DitDahA3ChiRniDmaBridge.instantiate(
        DitDahA3ChiRniDmaBridgeParameter(
          chi = chiNoSysco,
          axiAddressBits = axiP.addressBits,
          axiDataBits = axiP.dataBits,
          axiIdBits = rniAxiIdBits,
          axiRegionBits = axiP.regionBits,
          maxOutstanding = 4,
          srcNodeId = 8,
          homeNodeId = hnfId,
          homeNodeCount = 1,
          memoryRegions = parameter.memoryRegions,
          enableFormalLayers = false
        )
      )
      rni.io.clock.clock := io.clock
      rni.io.reset.reset := io.reset
      rni.io.txEnable    := !io.reset.asBool
      rni
    }

    val icnRnfPorts = Seq(icn.io.rnf0) ++ icn.io.rnf1 ++ icn.io.rnf2 ++ icn.io.rnf3
    for g <- 0 until numRnf do
      wireChiLink(rnfs(g).io.chi, icnRnfPorts(g), hasSnp = true, hasSysco = chiParam.enableSysco)

    // Optional JTAG DTM + DMI Bridge + Debug Module (1..16 harts + SBA AXI4 master).
    val debugWakeSig = Wire(Bool()); debugWakeSig := false.B
    val dbgModOpt = Option.when(parameter.enableDebug) {
      val dtm = DitDahA3JtagDtm.instantiate(coreParam)
      val br  = DitDahA3DmiBridge.instantiate(coreParam)
      val dm  = DitDahA3DebugModule.instantiate(coreParam)
      val j   = io.jtag.get

      dtm.io.tck   := j.tck
      dtm.io.reset := io.reset
      dtm.io.trstN := j.trstN
      dtm.io.tms   := j.tms
      dtm.io.tdi   := j.tdi
      j.tdo        := dtm.io.tdo
      j.tdoEnable  := dtm.io.tdoEnable
      dtm.io.dftClockBypass.foreach(_ := io.dft.get.dftClockBypass)
      dtm.io.dftResetBypass.foreach(_ := io.dft.get.dftResetBypass)
      dtm.io.scanClock.foreach(_ := io.clock)

      br.io.clock := io.clock
      br.io.tck   := j.tck
      br.io.reset := io.reset
      br.io.trstN := j.trstN
      br.io.upstream :<>= dtm.io.dmi
      br.io.dftClockBypass.foreach(_ := io.dft.get.dftClockBypass)
      br.io.dftResetBypass.foreach(_ := io.dft.get.dftResetBypass)

      dm.io.clock      := io.clock
      dm.io.reset      := io.reset
      dm.io.hartsReset := io.reset.asBool
      for h <- 0 until harts do
        dm.io.hartsResetVec(h) := perHartRstMask(h)
        cores(h).io.debugCtrl.get   :<= dm.io.harts(h).ctrl
        dm.io.harts(h).status       :<= cores(h).io.debugStatus.get
        cores(h).io.debugReg.get    :<>= dm.io.harts(h).reg
      dm.io.dmi :<>= br.io.downstream
      ndmresetWire    := dm.io.ndmreset
      io.ndmreset.get := dm.io.ndmreset
      debugWakeSig    := br.io.wake.getOrElse(false.B) | dm.io.debugWake.getOrElse(false.B)
      dm
    }

    rniOpt.foreach { rni =>
      wireChiLink(rni.io.chi, icn.io.rni0.get, hasSnp = false, hasSysco = false)
      val dst = rni.io.dmaAxi
      if parameter.enableCoherentDma && !parameter.enableDebug then
        val extDma = io.dmaAxi.get
        dst.ar.valid    := extDma.ar.valid
        dst.ar.bits     :<= extDma.ar.bits
        extDma.ar.ready := dst.ar.ready
        extDma.r.valid  := dst.r.valid
        extDma.r.bits   :<= dst.r.bits
        dst.r.ready     := extDma.r.ready
        dst.aw.valid    := extDma.aw.valid
        dst.aw.bits     :<= extDma.aw.bits
        extDma.aw.ready := dst.aw.ready
        dst.w.valid     := extDma.w.valid
        dst.w.bits      :<= extDma.w.bits
        extDma.w.ready  := dst.w.ready
        extDma.b.valid  := dst.b.valid
        extDma.b.bits   :<= dst.b.bits
        dst.b.ready     := extDma.b.ready
      else if !parameter.enableCoherentDma && parameter.enableDebug then
        wireSbaOnlyToRni(axiP, dbgModOpt.get.io.sba, dst)
      else
        wireDmaAndSbaToRni(axiP, io.dmaAxi.get, dbgModOpt.get.io.sba, dst)
    }

    wireChiLink(icn.io.hnf0, hnf.io.icn, hasSnp = true, hasSysco = chiParam.enableSysco)
    icn.io.hnfSnpTgt0.nodeId := hnf.io.snpTgt.nodeId
    wireChiLink(hnf.io.mem, icn.io.hnfMem0, hasSnp = false, hasSysco = false)
    wireChiLink(icn.io.snf0, snf.io.chi, hasSnp = false, hasSysco = false)

    reriOpt.foreach { reri =>
      val nRecs = math.max(1, parameter.reriRecords)
      val inj   = io.eccInject.get
      val encCw = DitDahA3EccCodec.encode64(inj.data)
      val corCw = (encCw.asBits ^ inj.flipMask.asBits).asUInt
      val dec   = DitDahA3EccCodec.decode72(corCw)
      io.eccCorrected.get := dec.data

      val injEvt = Wire(new DitDahA3ReriEvent)
      injEvt.valid       := inj.valid & (dec.sbe | dec.dbe)
      injEvt.uncorrected := dec.dbe
      injEvt.addrValid   := inj.valid
      injEvt.addr        := inj.addr
      injEvt.syndrome    := dec.syndrome
      injEvt.errorCode   := dec.dbe.?(2.U(8), 1.U(8))
      injEvt.sourceId    := inj.sourceId

      def pickEvent(evts: Seq[Ref[DitDahA3ReriEvent]])(using Block): Wire[DitDahA3ReriEvent] =
        val out = Wire(new DitDahA3ReriEvent)
        out.valid       := false.B
        out.uncorrected := false.B
        out.addrValid   := false.B
        out.addr        := 0.U(64)
        out.syndrome    := 0.U(8)
        out.errorCode   := 0.U(8)
        out.sourceId    := 0.U(8)
        for e <- evts.reverse do
          when(e.valid) { out :<= e }
        out

      // Each hart's L1D and L2 event maps to exactly one RERI record (no double-counting).
      // Record 2*h owns hart h L1D and 2*h+1 owns hart h L2 when within nRecs; overflow harts fold into 0/1.
      val rec0L1Evts = (0 until harts).filter(h => h == 0 || (2 * h) >= nRecs).map(h => cores(h).io.eccEvent.get)
      val rec1L2Evts = (0 until harts).filter(h => h == 0 || (2 * h + 1) >= nRecs).map(h => l2s(h).io.eccEvent.get) ++
        (if 2 * harts >= nRecs then hnf.io.eccEvent.toSeq else Seq.empty)
      val rec0L1     = pickEvent(rec0L1Evts)
      val rec1L2     = pickEvent(rec1L2Evts)

      for i <- 0 until nRecs do
        if i == 0 then
          val r0 = Wire(new DitDahA3ReriEvent)
          r0.valid       := false.B
          r0.uncorrected := false.B
          r0.addrValid   := false.B
          r0.addr        := 0.U(64)
          r0.syndrome    := 0.U(8)
          r0.errorCode   := 0.U(8)
          r0.sourceId    := 0.U(8)
          if nRecs == 1 then
            when(rec1L2.valid) { r0 :<= rec1L2 }
          when(rec0L1.valid) { r0 :<= rec0L1 }
          when(injEvt.valid) { r0 :<= injEvt }
          reri.io.errorIn(0) :<= r0
        else if i == 1 then
          reri.io.errorIn(1) :<= rec1L2
        else if i < 2 * harts then
          val hIdx = i / 2
          if (i & 1) == 0 then reri.io.errorIn(i) :<= cores(hIdx).io.eccEvent.get
          else reri.io.errorIn(i) :<= l2s(hIdx).io.eccEvent.get
        else if i == 2 * harts && hnf.io.eccEvent.isDefined then
          reri.io.errorIn(i) :<= hnf.io.eccEvent.get
        else
          reri.io.errorIn(i).valid       := false.B
          reri.io.errorIn(i).uncorrected := false.B
          reri.io.errorIn(i).addrValid   := false.B
          reri.io.errorIn(i).addr        := 0.U(64)
          reri.io.errorIn(i).syndrome    := 0.U(8)
          reri.io.errorIn(i).errorCode   := 0.U(8)
          reri.io.errorIn(i).sourceId    := 0.U(8)

      io.reriCeIrq.get        := reri.io.ceIrq
      io.reriUeFatal.get      := reri.io.ueFatal
      io.reriValidSummary.get := reri.io.validSummary
    }

    // -------------------------------------------------------------------------
    // 4. SN-F Downstream AXI4/AXI5 Splitter (CLINT, opt PLIC, opt RERI vs Ext)
    // -------------------------------------------------------------------------
    val tgtExt   = 0.U(2)
    val tgtClint = 1.U(2)
    val tgtPlic  = 2.U(2)
    val tgtReri  = 3.U(2)

    def isClintAddr(addr: Referable[UInt])(using Block): Referable[Bool] =
      addr.asBits.bits(axiP.addressBits - 1, 16) === 0x0200.B(axiP.addressBits - 16)

    def isPlicAddr(addr: Referable[UInt])(using Block): Referable[Bool] =
      if parameter.enablePlic then addr.asBits.bits(axiP.addressBits - 1, 26) === 0x03.B(axiP.addressBits - 26)
      else false.B

    def isReriAddr(addr: Referable[UInt])(using Block): Referable[Bool] =
      if parameter.enableEcc then addr.asBits.bits(axiP.addressBits - 1, 12) === 0x02010.B(axiP.addressBits - 12)
      else false.B

    def decodeTarget(addr: Referable[UInt])(using Block): Referable[UInt] =
      isClintAddr(addr).?(tgtClint, isPlicAddr(addr).?(tgtPlic, isReriAddr(addr).?(tgtReri, tgtExt)))

    // Tiny 8-entry AW target FIFO so W beats strictly follow AW order
    val wFifoMem   = Seq.fill(8)(RegInit(0.U(2)))
    val wFifoRd    = RegInit(0.U(3))
    val wFifoWr    = RegInit(0.U(3))
    val wFifoCnt   = RegInit(0.U(4))
    val wFifoFull  = wFifoCnt === 8.U(4)
    val wFifoEmpty = wFifoCnt === 0.U(4)
    val wFifoHead  = Wire(UInt(2)); wFifoHead := wFifoMem(0)
    for k <- 1 until 8 do when(wFifoRd === k.U(3)) { wFifoHead := wFifoMem(k) }

    // Record R burst owner so multi-beat ext reads never interleave with MMIO reads
    val rLock    = RegInit(false.B)
    val rLockTgt = RegInit(0.U(2))

    val snfArValid = snf.io.axi.map(_.ar.valid).getOrElse(snf.io.axi5.get.ar.valid)
    val snfArBits  = snf.io.axi.map(_.ar.bits).getOrElse(snf.io.axi5.get.ar.bits)
    val snfRReady  = snf.io.axi.map(_.r.ready).getOrElse(snf.io.axi5.get.r.ready)
    val snfAwValid = snf.io.axi.map(_.aw.valid).getOrElse(snf.io.axi5.get.aw.valid)
    val snfAwAddr  = snf.io.axi.map(_.aw.bits.addr).getOrElse(snf.io.axi5.get.aw.bits.addr)
    val snfAwId    = snf.io.axi.map(_.aw.bits.id).getOrElse(snf.io.axi5.get.aw.bits.id)
    val snfAwLen   = snf.io.axi.map(_.aw.bits.len).getOrElse(snf.io.axi5.get.aw.bits.len)
    val snfAwSize  = snf.io.axi.map(_.aw.bits.size).getOrElse(snf.io.axi5.get.aw.bits.size)
    val snfAwBurst = snf.io.axi.map(_.aw.bits.burst).getOrElse(snf.io.axi5.get.aw.bits.burst)
    val snfAwLock  = snf.io.axi.map(_.aw.bits.lock).getOrElse(snf.io.axi5.get.aw.bits.lock)
    val snfAwCache = snf.io.axi.map(_.aw.bits.cache).getOrElse(snf.io.axi5.get.aw.bits.cache)
    val snfAwProt  = snf.io.axi.map(_.aw.bits.prot).getOrElse(snf.io.axi5.get.aw.bits.prot)
    val snfAwQos   = snf.io.axi.map(_.aw.bits.qos).getOrElse(snf.io.axi5.get.aw.bits.qos)
    val snfWValid  = snf.io.axi.map(_.w.valid).getOrElse(snf.io.axi5.get.w.valid)
    val snfWData   = snf.io.axi.map(_.w.bits.data).getOrElse(snf.io.axi5.get.w.bits.data)
    val snfWStrb   = snf.io.axi.map(_.w.bits.strb).getOrElse(snf.io.axi5.get.w.bits.strb)
    val snfWLast   = snf.io.axi.map(_.w.bits.last).getOrElse(snf.io.axi5.get.w.bits.last)
    val snfBReady  = snf.io.axi.map(_.b.ready).getOrElse(snf.io.axi5.get.b.ready)

    val arTgt     = decodeTarget(snfArBits.addr)
    val awTgt     = decodeTarget(snfAwAddr)
    val arToClint = arTgt === tgtClint
    val arToPlic  = arTgt === tgtPlic
    val arToReri  = arTgt === tgtReri
    val arToExt   = arTgt === tgtExt
    val awToClint = awTgt === tgtClint
    val awToPlic  = awTgt === tgtPlic
    val awToReri  = awTgt === tgtReri
    val awToExt   = awTgt === tgtExt

    val extArReady = io.axi.map(_.ar.ready).getOrElse(io.axi5.get.ar.ready)
    val extAwReady = io.axi.map(_.aw.ready).getOrElse(io.axi5.get.aw.ready)
    val extWReady  = io.axi.map(_.w.ready).getOrElse(io.axi5.get.w.ready)
    val extRValid  = io.axi.map(_.r.valid).getOrElse(io.axi5.get.r.valid)
    val extRId     = io.axi.map(_.r.bits.id).getOrElse(io.axi5.get.r.bits.id)
    val extRData   = io.axi.map(_.r.bits.data).getOrElse(io.axi5.get.r.bits.data)
    val extRResp   = io.axi.map(_.r.bits.resp).getOrElse(io.axi5.get.r.bits.resp)
    val extRLast   = io.axi.map(_.r.bits.last).getOrElse(io.axi5.get.r.bits.last)
    val extBValid  = io.axi.map(_.b.valid).getOrElse(io.axi5.get.b.valid)
    val extBId     = io.axi.map(_.b.bits.id).getOrElse(io.axi5.get.b.bits.id)
    val extBResp   = io.axi.map(_.b.bits.resp).getOrElse(io.axi5.get.b.bits.resp)

    def driveMmioSlaveReq(
      slave: Ref[AxiBundle],
      arSel: Referable[Bool],
      awSel: Referable[Bool],
      wSel: Referable[Bool]
    )(using Block): Unit =
      slave.ar.valid := snfArValid & arSel
      slave.ar.bits  :<= snfArBits
      slave.aw.valid       := snfAwValid & awSel & !wFifoFull
      slave.aw.bits.id     := snfAwId
      slave.aw.bits.addr   := snfAwAddr
      slave.aw.bits.len    := snfAwLen
      slave.aw.bits.size   := snfAwSize
      slave.aw.bits.burst  := snfAwBurst
      slave.aw.bits.lock   := snfAwLock
      slave.aw.bits.cache  := snfAwCache
      slave.aw.bits.prot   := snfAwProt
      slave.aw.bits.qos    := snfAwQos
      slave.aw.bits.region.foreach(_ := 0.U(axiP.regionBits))
      slave.aw.bits.user.foreach(_ := 0.U(axiP.userBits))
      slave.w.valid     := snfWValid & wSel
      slave.w.bits.data := snfWData
      slave.w.bits.strb := snfWStrb
      slave.w.bits.last := snfWLast
      slave.w.bits.user.foreach(_ := 0.U(axiP.userBits))

    val wRouteExt   = !wFifoEmpty & (wFifoHead === tgtExt)
    val wRouteClint = !wFifoEmpty & (wFifoHead === tgtClint)
    val wRoutePlic  = !wFifoEmpty & (wFifoHead === tgtPlic)
    val wRouteReri  = !wFifoEmpty & (wFifoHead === tgtReri)

    driveMmioSlaveReq(clint.io.axi, arToClint, awToClint, wRouteClint)
    plicOpt.foreach(p => driveMmioSlaveReq(p.io.axi, arToPlic, awToPlic, wRoutePlic))
    reriOpt.foreach(r => driveMmioSlaveReq(r.io.axi, arToReri, awToReri, wRouteReri))

    val plicArReady = plicOpt.map(_.io.axi.ar.ready).getOrElse(false.B)
    val plicAwReady = plicOpt.map(_.io.axi.aw.ready).getOrElse(false.B)
    val plicWReady  = plicOpt.map(_.io.axi.w.ready).getOrElse(false.B)
    val reriArReady = reriOpt.map(_.io.axi.ar.ready).getOrElse(false.B)
    val reriAwReady = reriOpt.map(_.io.axi.aw.ready).getOrElse(false.B)
    val reriWReady  = reriOpt.map(_.io.axi.w.ready).getOrElse(false.B)

    val snfArReadyVal = arToClint.?(clint.io.axi.ar.ready, arToPlic.?(plicArReady, arToReri.?(reriArReady, extArReady)))
    val snfAwReadyVal = !wFifoFull & awToClint.?(clint.io.axi.aw.ready, awToPlic.?(plicAwReady, awToReri.?(reriAwReady, extAwReady)))
    val snfAwFire     = snfAwValid & snfAwReadyVal

    val snfWReadyVal = !wFifoEmpty &
      (wFifoHead === tgtClint).?(clint.io.axi.w.ready,
        (wFifoHead === tgtPlic).?(plicWReady,
          (wFifoHead === tgtReri).?(reriWReady, extWReady)))
    val snfWLastFire = snfWValid & snfWReadyVal & snfWLast

    when(snfAwFire) {
      for k <- 0 until 8 do when(wFifoWr === k.U(3)) { wFifoMem(k) := awTgt }
      wFifoWr := (wFifoWr + 1.U(3)).asBits.bits(2, 0).asUInt
    }
    when(snfWLastFire) {
      wFifoRd := (wFifoRd + 1.U(3)).asBits.bits(2, 0).asUInt
    }
    when(snfAwFire & !snfWLastFire) {
      wFifoCnt := (wFifoCnt + 1.U(4)).asBits.bits(3, 0).asUInt
    }
    when(!snfAwFire & snfWLastFire) {
      wFifoCnt := (wFifoCnt - 1.U(4)).asBits.bits(3, 0).asUInt
    }

    val plicRValid = plicOpt.map(_.io.axi.r.valid).getOrElse(false.B)
    val plicRId    = plicOpt.map(_.io.axi.r.bits.id).getOrElse(0.U(axiP.idBits))
    val plicRData  = plicOpt.map(_.io.axi.r.bits.data).getOrElse(0.U(axiP.dataBits))
    val plicRResp  = plicOpt.map(_.io.axi.r.bits.resp).getOrElse(0.U(2))
    val plicRLast  = plicOpt.map(_.io.axi.r.bits.last).getOrElse(true.B)
    val reriRValid = reriOpt.map(_.io.axi.r.valid).getOrElse(false.B)
    val reriRId    = reriOpt.map(_.io.axi.r.bits.id).getOrElse(0.U(axiP.idBits))
    val reriRData  = reriOpt.map(_.io.axi.r.bits.data).getOrElse(0.U(axiP.dataBits))
    val reriRResp  = reriOpt.map(_.io.axi.r.bits.resp).getOrElse(0.U(2))
    val reriRLast  = reriOpt.map(_.io.axi.r.bits.last).getOrElse(true.B)

    val rFreeTgt = clint.io.axi.r.valid.?(tgtClint, plicRValid.?(tgtPlic, reriRValid.?(tgtReri, tgtExt)))
    val rWinTgt  = rLock.?(rLockTgt, rFreeTgt)
    val rWinClint = rWinTgt === tgtClint
    val rWinPlic  = rWinTgt === tgtPlic
    val rWinReri  = rWinTgt === tgtReri
    val rWinExt   = rWinTgt === tgtExt

    val rOutValid = rWinClint.?(clint.io.axi.r.valid, rWinPlic.?(plicRValid, rWinReri.?(reriRValid, extRValid)))
    val rOutId    = rWinClint.?(clint.io.axi.r.bits.id, rWinPlic.?(plicRId, rWinReri.?(reriRId, extRId)))
    val rOutData  = rWinClint.?(clint.io.axi.r.bits.data, rWinPlic.?(plicRData, rWinReri.?(reriRData, extRData)))
    val rOutResp  = rWinClint.?(clint.io.axi.r.bits.resp, rWinPlic.?(plicRResp, rWinReri.?(reriRResp, extRResp)))
    val rOutLast  = rWinClint.?(clint.io.axi.r.bits.last, rWinPlic.?(plicRLast, rWinReri.?(reriRLast, extRLast)))
    clint.io.axi.r.ready := rWinClint & snfRReady
    plicOpt.foreach(_.io.axi.r.ready := rWinPlic & snfRReady)
    reriOpt.foreach(_.io.axi.r.ready := rWinReri & snfRReady)
    val extRReadyVal     = rWinExt & snfRReady
    when(rOutValid & snfRReady) {
      when(rOutLast) {
        rLock := false.B
      }.otherwise {
        rLock    := true.B
        rLockTgt := rWinTgt
      }
    }

    val plicBValid = plicOpt.map(_.io.axi.b.valid).getOrElse(false.B)
    val plicBId    = plicOpt.map(_.io.axi.b.bits.id).getOrElse(0.U(axiP.idBits))
    val plicBResp  = plicOpt.map(_.io.axi.b.bits.resp).getOrElse(0.U(2))
    val reriBValid = reriOpt.map(_.io.axi.b.valid).getOrElse(false.B)
    val reriBId    = reriOpt.map(_.io.axi.b.bits.id).getOrElse(0.U(axiP.idBits))
    val reriBResp  = reriOpt.map(_.io.axi.b.bits.resp).getOrElse(0.U(2))

    val bWinClint = clint.io.axi.b.valid
    val bWinPlic  = !bWinClint & plicBValid
    val bWinReri  = !bWinClint & !plicBValid & reriBValid
    val bWinExt   = !bWinClint & !plicBValid & !reriBValid
    val bOutValid = bWinClint | plicBValid | reriBValid | extBValid
    val bOutId    = bWinClint.?(clint.io.axi.b.bits.id, bWinPlic.?(plicBId, bWinReri.?(reriBId, extBId)))
    val bOutResp  = bWinClint.?(clint.io.axi.b.bits.resp, bWinPlic.?(plicBResp, bWinReri.?(reriBResp, extBResp)))
    clint.io.axi.b.ready := bWinClint & snfBReady
    plicOpt.foreach(_.io.axi.b.ready := bWinPlic & snfBReady)
    reriOpt.foreach(_.io.axi.b.ready := bWinReri & snfBReady)
    val extBReadyVal     = bWinExt & snfBReady

    if !parameter.externalAxi5 then
      val s = snf.io.axi.get
      val e = io.axi.get
      s.ar.ready     := snfArReadyVal
      s.aw.ready     := snfAwReadyVal
      s.w.ready      := snfWReadyVal
      s.r.valid      := rOutValid
      s.r.bits.id    := rOutId
      s.r.bits.data  := rOutData
      s.r.bits.resp  := rOutResp
      s.r.bits.last  := rOutLast
      s.r.bits.user.foreach(_ := 0.U(axiP.userBits))
      s.b.valid      := bOutValid
      s.b.bits.id    := bOutId
      s.b.bits.resp  := bOutResp
      s.b.bits.user.foreach(_ := 0.U(axiP.userBits))

      e.ar.valid := s.ar.valid & arToExt
      e.ar.bits  :<= s.ar.bits
      e.aw.valid := s.aw.valid & awToExt & !wFifoFull
      e.aw.bits  :<= s.aw.bits
      e.w.valid  := s.w.valid & wRouteExt
      e.w.bits   :<= s.w.bits
      e.r.ready  := extRReadyVal
      e.b.ready  := extBReadyVal
    else
      val s = snf.io.axi5.get
      val e = io.axi5.get
      s.ar.ready     := snfArReadyVal
      s.aw.ready     := snfAwReadyVal
      s.w.ready      := snfWReadyVal
      s.r.valid      := rOutValid
      s.r.bits.id    := rOutId
      s.r.bits.data  := rOutData
      s.r.bits.resp  := rOutResp
      s.r.bits.last  := rOutLast
      s.r.bits.user.foreach(_ := 0.U(axiP.userBits))
      s.r.bits.poison.foreach(_ := 0.U(axiP.poisonBits))
      s.b.valid      := bOutValid
      s.b.bits.id    := bOutId
      s.b.bits.resp  := bOutResp
      s.b.bits.user.foreach(_ := 0.U(axiP.userBits))

      e.ar.valid := s.ar.valid & arToExt
      e.ar.bits  :<= s.ar.bits
      e.aw.valid := s.aw.valid & awToExt & !wFifoFull
      e.aw.bits  :<= s.aw.bits
      e.w.valid  := s.w.valid & wRouteExt
      e.w.bits   :<= s.w.bits
      e.r.ready  := extRReadyVal
      e.b.ready  := extBReadyVal
      e.awakeup.foreach(_ := s.awakeup.get)

    // -------------------------------------------------------------------------
    // 5. Status & CHI-E Snoop Activity Counter
    // -------------------------------------------------------------------------
    val snpCntReg = RegInit(0.U(32))
    val snpFlitsThisCyc = rnfs
      .map[Referable[UInt]](r => r.io.chi.rxSnp.get.flitV.?(1.U(32), 0.U(32)))
      .reduce((a, b) => (a + b).asBits.bits(31, 0).asUInt)
    snpCntReg := (snpCntReg + snpFlitsThisCyc).asBits.bits(31, 0).asUInt

    io.hartTrapped := cores.reverse.map[Referable[Bits]](_.io.status.trapped.asBits).reduce(_ ## _).asUInt
    io.hartBusy    := cores.reverse.map[Referable[Bits]](_.io.status.busy.asBits).reduce(_ ## _).asUInt
    val rnfsIdle   = rnfs.map[Referable[Bool]](_.io.idle).reduce(_ & _)
    val l2sIdle    = l2s.map[Referable[Bool]](l => !l.io.busy).reduce(_ & _)
    val rniIdle    = rniOpt.map[Referable[Bool]](_.io.idle).getOrElse(true.B)
    val clusterFabricIdle = rnfsIdle & l2sIdle & icn.io.idle.get & hnf.io.idle.get & snf.io.idle & rniIdle
    io.fabricIdle  := clusterFabricIdle
    io.snoopCount  := snpCntReg
    io.l3HitCount.foreach { out =>
      val l3HitCntReg = RegInit(0.U(32))
      when(hnf.io.l3HitPulse.get) {
        l3HitCntReg := (l3HitCntReg + 1.U(32)).asBits.bits(31, 0).asUInt
      }
      out := l3HitCntReg
    }
    io.hartHalted.foreach(_ := cores.reverse.map[Referable[Bits]](_.io.debugStatus.get.halted.asBits).reduce(_ ## _).asUInt)
    io.coreSleeping.foreach(_ := cores.reverse.map[Referable[Bits]](_.io.coreSleeping.get.asBits).reduce(_ ## _).asUInt)

    if parameter.enablePowerCtrl then
      val pwr = DitDahA3PowerCtrl.instantiate(coreParam)
      val allSleep = cores.map[Referable[Bool]](_.io.coreSleeping.get).reduce(_ & _)
      val anyIrq = (io.irqExternalM =/= 0.U(harts)) | (io.irqExternalS =/= 0.U(harts)) |
        plicOpt.map(p => (p.io.meip =/= 0.U(harts)) | (p.io.seip =/= 0.U(harts))).getOrElse(false.B) |
        reriOpt.map(r => r.io.ceIrq | r.io.ueFatal).getOrElse(false.B) |
        (clint.io.irqSoftware =/= 0.U(harts)) | (clint.io.irqTimer =/= 0.U(harts))
      val anyRnmi = io.rnmi.map(_ =/= 0.U(harts)).getOrElse(false.B)
      pwr.io.clock          := io.clock
      pwr.io.alwaysOnClock  := io.alwaysOnClock.get
      pwr.io.reset          := io.reset
      pwr.io.allHartsSleep  := allSleep
      pwr.io.fabricIdle     := clusterFabricIdle
      pwr.io.wakePending    := debugWakeSig | anyIrq | anyRnmi
      pwr.io.needL2Flush    := false.B
      pwr.io.dftScanEnable  := io.dft.map(_.dftScanEnable).getOrElse(false.B)
      pwr.io.dftClockBypass := io.dft.map(_.dftClockBypass).getOrElse(false.B)
      pwr.io.dftResetBypass := io.dft.map(_.dftResetBypass).getOrElse(false.B)
      pwr.io.dftMbistMode   := io.dft.map(_.dftMbistMode).getOrElse(false.B)
      if parameter.enableChiSysco then
        val sreq = pwr.io.syscoReq.get
        clusterSyscoReq := sreq
        val allAckHigh = rnfs.map[Referable[Bool]](_.io.syscoAckOut.get).reduce(_ & _)
        val allAckLow  = rnfs.map[Referable[Bool]](r => !r.io.syscoAckOut.get).reduce(_ & _)
        pwr.io.syscoAck.get := sreq.?(allAckHigh, !allAckLow)
      io.qChannel.get :<>= pwr.io.qchannel
