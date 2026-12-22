// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.Block

/** Physical 16-byte fetch request into the L1 instruction cache. */
class ICacheReq(addrBits: Int) extends Bundle:
  val addr     = Aligned(UInt(addrBits))
  val uncached = Aligned(Bool())

/** 16-byte fetch response returned from the L1 instruction cache. */
class ICacheResp extends Bundle:
  val data     = Aligned(Bits(128))
  val busError = Aligned(Bool())

/** Read-only AXI4 master interface for instruction refills and uncached fetches. */
class AxiReadMasterBundle(addrBits: Int, dataBits: Int, idBits: Int) extends Bundle:
  val ar = Aligned(new Decoupled(new AxiAddrChannel(addrBits, idBits)))
  val r  = Flipped(new Decoupled(new AxiReadDataChannel(dataBits, idBits)))

class DitDahA3ICacheIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock      = Flipped(Clock())
  val reset      = Flipped(Reset())
  val req        = Flipped(new Decoupled(new ICacheReq(parameter.physicalAddressBits)))
  val resp       = Aligned(new Decoupled(new ICacheResp))
  val flush      = Flipped(Bool())
  val invalidate = Flipped(Bool())
  val axi        = Aligned(new AxiReadMasterBundle(parameter.physicalAddressBits, parameter.axiDataBits, parameter.axiIdBits))
  val axiIdle    = Aligned(Bool())
  val busy       = Aligned(Bool())

@generator
object DitDahA3ICache extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3ICacheIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3ICache"

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3ICacheIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    require(parameter.axiDataBits == 128, "Instruction cache requires 128-bit beats")
    val addrBits  = parameter.physicalAddressBits
    val waysCount = 4
    val lineBytes = 64
    require(
      parameter.l1IBytes == 0 ||
        (parameter.l1IBytes >= 512 && (parameter.l1IBytes % (waysCount * lineBytes)) == 0),
      "l1IBytes must be 0 or a power-of-two multiple of 256 >= 512"
    )

    val axiId = 0.U(parameter.axiIdBits)
    val axi   = io.axi

    val sIdle    = 0.U(2)
    val sMissAr  = 1.U(2)
    val sMissR   = 2.U(2)
    val sInstall = 3.U(2)

    val missState   = RegInit(0.U(2))
    val missAddr    = RegInit(0.U(addrBits))
    val missAborted = RegInit(false.B)
    val s1HoldValid = RegInit(false.B)
    val s1HoldData  = RegInit(0.B(128))
    val s1HoldErr   = RegInit(false.B)

    val inIdle    = missState === sIdle
    val inMissAr  = missState === sMissAr
    val inMissR   = missState === sMissR
    val inInstall = missState === sInstall

    val arFire = axi.ar.valid & axi.ar.ready
    val rFire  = axi.r.valid & axi.r.ready
    val rErr   = (axi.r.bits.resp =/= 0.B(2)) | (axi.r.bits.id =/= axiId)

    def stable(valid: Referable[Bool], ready: Referable[Bool], payload: Referable[Bits])(using Block) =
      val stalled  = RegInit(false.B)
      val previous = Reg(Bits(payload.width))
      stalled  := valid & !ready
      previous := payload
      !stalled | (valid & (previous === payload))

    if parameter.l1IBytes == 0 then
      // Uncached 1-entry bypass when L1I storage is disabled.
      io.req.ready := !io.reset.asBool & !io.flush & inIdle & !s1HoldValid
      val accept = io.req.valid & io.req.ready

      axi.ar.valid      := inMissAr
      axi.ar.bits.addr  := (missAddr.asBits.bits(addrBits - 1, 4) ## 0.B(4)).asUInt
      axi.ar.bits.id    := axiId
      axi.ar.bits.len   := 0.U(8)
      axi.ar.bits.size  := 4.U(3)
      axi.ar.bits.burst := 1.B(2)
      axi.r.ready       := inMissR

      io.resp.valid         := s1HoldValid & !io.flush
      io.resp.bits.data     := s1HoldData
      io.resp.bits.busError := s1HoldErr

      when(io.flush) {
        s1HoldValid := false.B
        when(inMissAr | inMissR) { missAborted := true.B }
      }.otherwise {
        when(s1HoldValid & io.resp.ready) { s1HoldValid := false.B }
      }

      when(accept) {
        missState   := sMissAr
        missAddr    := io.req.bits.addr
        missAborted := false.B
      }
      when(inMissAr & arFire) {
        missState := sMissR
      }
      when(inMissR & rFire) {
        val beatErr = rErr | !axi.r.bits.last
        when(axi.r.bits.last) {
          missState := sIdle
          when(!missAborted & !io.flush) {
            s1HoldValid := true.B
            s1HoldData  := axi.r.bits.data
            s1HoldErr   := beatErr
          }
        }
      }

      io.axiIdle := inIdle
      io.busy    := !inIdle | s1HoldValid

      DitDahA3Formal.assume(parameter):
        val rPayload = axi.r.bits.data ## axi.r.bits.id.asBits ## axi.r.bits.resp ## axi.r.bits.last.asBits
        DitDahA3Formal.assumeActive(stable(axi.r.valid, axi.r.ready, rPayload), "r_stable")
        val arOut = RegInit(false.B)
        when(arFire) { arOut := true.B }
        when(rFire & axi.r.bits.last) { arOut := false.B }
        DitDahA3Formal.assumeActive(
          !axi.r.valid | (arOut & (axi.r.bits.id === axiId) & axi.r.bits.last),
          "r_matches_uncached_burst"
        )

      DitDahA3Formal.safety(parameter):
        val ar        = axi.ar.bits
        val arPayload = ar.addr.asBits ## ar.id.asBits ## ar.len.asBits ## ar.size.asBits ## ar.burst
        val respPay   = io.resp.bits.data ## io.resp.bits.busError.asBits
        val rStalled  = RegInit(false.B)
        val rPrev     = Reg(Bits(respPay.width))
        rStalled := io.resp.valid & !io.resp.ready & !io.flush
        rPrev    := respPay
        DitDahA3Formal.assertActive(missState =/= sInstall, "bypass_no_install")
        DitDahA3Formal.assertActive(!((inMissAr | inMissR) & s1HoldValid), "bypass_resp_exclusive")
        DitDahA3Formal.assertActive(stable(axi.ar.valid, axi.ar.ready, arPayload), "ar_stable")
        DitDahA3Formal.assertActive(
          !rStalled | io.flush | (io.resp.valid & (respPay === rPrev)),
          "resp_stable"
        )

      DitDahA3Formal.cover(parameter):
        DitDahA3Formal.coverActive(inMissR & rFire & !missAborted & !io.flush, "uncached_fetch")
    else
      val sets    = parameter.l1IBytes / (waysCount * lineBytes)
      require((sets & (sets - 1)) == 0 && sets > 1, "L1I set count must be a power of two greater than one")
      val setBits = Integer.numberOfTrailingZeros(sets)
      val tagBits = addrBits - 6 - setBits
      require(tagBits > 0, "L1I tag width must be positive")
      val ways    = 0 until waysCount

      val s1Valid        = RegInit(false.B)
      val s1Addr         = RegInit(0.U(addrBits))
      val s1Uncached     = RegInit(false.B)
      val replayValid    = RegInit(false.B)
      val replayAddr     = RegInit(0.U(addrBits))
      val replayUncached = RegInit(false.B)
      val missUncached   = RegInit(false.B)
      val missWay      = RegInit(0.U(2))
      val missInv      = RegInit(false.B)
      val missErr      = RegInit(false.B)
      val missNoDup    = RegInit(false.B)
      val rBeat        = RegInit(0.U(2))
      val refillBuf    = Reg(Vec(4, Bits(128)))

      val valid = ways.map(_ => Reg(Vec(sets, Bool())))
      val plru  = Reg(Vec(sets, UInt(3)))

      val s1Set     = s1Addr.asBits.bits(setBits + 5, 6).asUInt
      val s1Tag     = s1Addr.asBits.bits(addrBits - 1, setBits + 6).asUInt
      val s1Chunk   = s1Addr.asBits.bits(5, 4).asUInt
      val missSet   = missAddr.asBits.bits(setBits + 5, 6).asUInt
      val missTag   = missAddr.asBits.bits(addrBits - 1, setBits + 6).asUInt
      val missChunk = missAddr.asBits.bits(5, 4).asUInt

      val reqSet    = io.req.bits.addr.asBits.bits(setBits + 5, 6).asUInt
      val replaySet = replayAddr.asBits.bits(setBits + 5, 6).asUInt
      val readSet   = replayValid.?(replaySet, reqSet)
      val readEn    = Wire(Bool())
      val writeEn   = inInstall & !io.invalidate & !missInv & !missErr & !missUncached & !missAborted
      val writeLine = (refillBuf(3) ## refillBuf(2) ## refillBuf(1) ## refillBuf(0)).asUInt

      val tags  = Wire(Vec(waysCount, UInt(tagBits)))
      val lines = Wire(Vec(waysCount, UInt(512)))
      for w <- ways do
        val waySel = missWay === w.U(2)
        tags(w) := StorageArray(
          s"l1iTag_w$w", sets, tagBits, readSet, missSet, missTag, writeEn & waySel, readEn, io.clock
        )
        lines(w) := StorageArray(
          s"l1iData_w$w", sets, 512, readSet, missSet, writeLine, writeEn & waySel, readEn, io.clock
        )

      val wayValid = Wire(Vec(waysCount, Bool()))
      for w <- ways do
        wayValid(w) := valid(w)(s1Set) & !io.invalidate
      val matches  = ways.map[Referable[Bool]](w => wayValid(w) & (tags(w) === s1Tag))
      val anyMatch = matches.reduce(_ | _)

      // Tags of the ways in one set are unique, so matches is one-hot; encode it with one OR level.
      val hitWay = Wire(UInt(2))
      hitWay := ((matches(2) | matches(3)).asBits ## (matches(1) | matches(3)).asBits).asUInt

      val s1Hit  = s1Valid & !io.flush & !s1Uncached & anyMatch
      val s1Miss = s1Valid & !io.flush & (s1Uncached | !anyMatch)

      // Each way's 128-bit chunk is pre-selected from the s1Chunk register in parallel with tag
      // compare, then folded by the one-hot matches, so the tag SRAM only drives one OR-AND level.
      val chunkLow  = s1Chunk.asBits.bit(0)
      val chunkHigh = s1Chunk.asBits.bit(1)
      val wayChunks = ways.map[Referable[Bits]] { w =>
        val line = lines(w).asBits
        val lo   = chunkLow.?(line.bits(255, 128), line.bits(127, 0))
        val hi   = chunkLow.?(line.bits(511, 384), line.bits(383, 256))
        chunkHigh.?(hi, lo)
      }
      val hitChunk = ways.map[Referable[Bits]](w => matches(w).?(wayChunks(w), 0.B(128))).reduce(_ | _)

      val metaSet    = inInstall ? (missSet, s1Set)
      val tree       = plru(metaSet).asBits
      val plruVictim = (tree.bit(2).asBits ## (tree.bit(2) ? (tree.bit(1), tree.bit(0))).asBits).asUInt
      val replaceWay = Wire(UInt(2))
      replaceWay := plruVictim
      for w <- ways.reverse do
        when(!valid(w)(s1Set)) { replaceWay := w.U(2) }

      // Pipelined 1-cycle-hit interface: deliver hit in S1 while accepting the next S0 request.
      io.resp.valid         := !io.flush & (s1HoldValid | s1Hit)
      io.resp.bits.data     := s1HoldValid ? (s1HoldData, hitChunk)
      io.resp.bits.busError := s1HoldValid ? (s1HoldErr, false.B)

      // Pure flop-based ready breaks the l1iTag -> s1Hit -> req.ready -> readEn single-cycle path.
      io.req.ready := !io.reset.asBool & !io.flush & !io.invalidate & inIdle & !s1HoldValid & !replayValid &
        (!s1Valid | io.resp.ready)
      val accept     = io.req.valid & io.req.ready
      val replayFire = !io.reset.asBool & !io.flush & !io.invalidate & inIdle &
        (!s1HoldValid | io.resp.ready) & !s1Valid & replayValid
      readEn := accept | replayFire

      val lineAddr = (missAddr.asBits.bits(addrBits - 1, 6) ## 0.B(6)).asUInt
      val beatAddr = (missAddr.asBits.bits(addrBits - 1, 4) ## 0.B(4)).asUInt
      axi.ar.valid      := inMissAr
      axi.ar.bits.addr  := missUncached ? (beatAddr, lineAddr)
      axi.ar.bits.id    := axiId
      axi.ar.bits.len   := missUncached ? (0.U(8), 3.U(8))
      axi.ar.bits.size  := 4.U(3)
      axi.ar.bits.burst := 1.B(2)
      axi.r.ready       := inMissR

      when(io.flush) {
        s1Valid     := false.B
        s1HoldValid := false.B
        replayValid := false.B
        when(inMissAr | inMissR) { missAborted := true.B }
      }.otherwise {
        when(s1HoldValid & io.resp.ready) {
          s1HoldValid := false.B
        }
        when(s1Hit & !io.resp.ready) {
          s1HoldValid := true.B
          s1HoldData  := hitChunk
          s1HoldErr   := false.B
        }
        when(accept & s1Miss) {
          s1Valid        := false.B
          replayValid    := true.B
          replayAddr     := io.req.bits.addr
          replayUncached := io.req.bits.uncached
        }.otherwise {
          when(accept) {
            s1Valid    := true.B
            s1Addr     := io.req.bits.addr
            s1Uncached := io.req.bits.uncached
          }.otherwise {
            when(replayFire) {
              s1Valid     := true.B
              s1Addr      := replayAddr
              s1Uncached  := replayUncached
              replayValid := false.B
            }.otherwise {
              when(s1Valid) { s1Valid := false.B }
            }
          }
        }
      }

      when(io.invalidate & (inMissAr | inMissR)) {
        missInv := true.B
      }

      when(inIdle & s1Miss) {
        missState    := sMissAr
        missAddr     := s1Addr
        missUncached := s1Uncached
        missWay      := replaceWay
        missAborted  := false.B
        missInv      := io.invalidate
        missErr      := false.B
        missNoDup    := !anyMatch
        rBeat        := 0.U(2)
      }

      when(inMissAr & arFire) {
        missState := sMissR
        rBeat     := 0.U(2)
        missErr   := false.B
      }

      when(inMissR & rFire) {
        val beatErr = rErr | (axi.r.bits.last ^ (missUncached | (rBeat === 3.U(2))))
        val nextErr = missErr | beatErr
        missErr          := nextErr
        refillBuf(rBeat) := axi.r.bits.data
        rBeat            := (rBeat + 1.U(2)).asBits.bits(1, 0).asUInt

        val reqBeatData = Wire(Bits(128))
        reqBeatData := refillBuf(0)
        when(missChunk === 1.U(2)) { reqBeatData := refillBuf(1) }
        when(missChunk === 2.U(2)) { reqBeatData := refillBuf(2) }
        when(missChunk === 3.U(2)) { reqBeatData := refillBuf(3) }
        val deliverData = (missUncached | (rBeat === missChunk)) ? (axi.r.bits.data, reqBeatData)

        when(axi.r.bits.last) {
          val abortNow = missAborted | io.flush
          val invNow   = missInv | io.invalidate
          when(!abortNow) {
            s1HoldValid := true.B
            s1HoldData  := deliverData
            s1HoldErr   := nextErr
          }
          when(!abortNow & !missUncached & !nextErr & !invNow) {
            missState := sInstall
          }.otherwise {
            missState := sIdle
          }
        }
      }

      when(inInstall) {
        missState := sIdle
      }

      val usedWay  = inInstall ? (missWay, hitWay)
      val uRight   = usedWay.asBits.bit(1)
      val uOther   = !usedWay.asBits.bit(0)
      val nextTree = ((!uRight).asBits ## (uRight ? (uOther, tree.bit(1))).asBits ##
        (uRight ? (tree.bit(0), uOther)).asBits).asUInt

      when(io.reset.asBool | io.invalidate) {
        for s <- 0 until sets do
          for w <- ways do
            valid(w)(s) := false.B
          when(io.reset.asBool) {
            plru(s) := 0.U(3)
          }
      }.otherwise {
        when(s1Hit | writeEn) {
          plru(metaSet) := nextTree
        }
        for w <- ways do
          when(writeEn & (missWay === w.U(2))) {
            valid(w)(missSet) := true.B
          }
      }

      io.axiIdle := inIdle | inInstall
      io.busy    := !inIdle | s1Valid | s1HoldValid | replayValid

      DitDahA3Formal.assume(parameter):
        val rPayload = axi.r.bits.data ## axi.r.bits.id.asBits ## axi.r.bits.resp ## axi.r.bits.last.asBits
        DitDahA3Formal.assumeActive(stable(axi.r.valid, axi.r.ready, rPayload), "r_stable")
        val arOut    = RegInit(false.B)
        val lastBeat = RegInit(0.U(8))
        val beatCnt  = RegInit(0.U(8))
        when(arFire) {
          arOut    := true.B
          lastBeat := axi.ar.bits.len
          beatCnt  := 0.U(8)
        }
        when(rFire) {
          beatCnt := axi.r.bits.last ? (0.U(8), (beatCnt + 1.U(8)).asBits.bits(7, 0).asUInt)
          when(axi.r.bits.last) { arOut := false.B }
        }
        DitDahA3Formal.assumeActive(
          !axi.r.valid | (arOut & (axi.r.bits.id === axiId) & !(axi.r.bits.last ^ (beatCnt === lastBeat))),
          "r_matches_burst"
        )

      DitDahA3Formal.safety(parameter):
        val ar         = axi.ar.bits
        val arPayload  = ar.addr.asBits ## ar.id.asBits ## ar.len.asBits ## ar.size.asBits ## ar.burst
        val respPay    = io.resp.bits.data ## io.resp.bits.busError.asBits
        val rStalled   = RegInit(false.B)
        val rPrev      = Reg(Bits(respPay.width))
        val wasFlush   = RegInit(false.B)
        val wasInv     = RegInit(false.B)
        rStalled := io.resp.valid & !io.resp.ready & !io.flush
        rPrev    := respPay
        wasFlush := io.flush
        wasInv   := io.invalidate

        val anyValid = (0 until sets).map[Referable[Bool]] { s =>
          ways.map[Referable[Bool]](w => valid(w)(s)).reduce(_ | _)
        }.reduce(_ | _)

        DitDahA3Formal.assertActive(!readEn | !writeEn, "exclusive_array_access")
        DitDahA3Formal.assertActive(!(s1Valid & s1HoldValid), "s1_hold_exclusive")
        DitDahA3Formal.assertActive(!(s1Valid & replayValid), "replay_s1_exclusive")
        DitDahA3Formal.assertActive(!(!inIdle & s1Valid), "miss_s1_exclusive")
        DitDahA3Formal.assertActive(!((inMissAr | inMissR) & s1HoldValid), "miss_hold_exclusive")
        DitDahA3Formal.assertActive(inIdle | missUncached | missNoDup, "install_tag_unique")
        DitDahA3Formal.assertActive(
          !writeEn | (!missErr & !missInv & !missUncached & !missAborted & !io.invalidate & missNoDup),
          "install_clean_unique"
        )
        DitDahA3Formal.assertActive(!io.flush | !io.resp.valid, "flush_suppresses_resp")
        DitDahA3Formal.assertActive(!wasFlush | (!s1Valid & !s1HoldValid & !replayValid), "flush_clears_s1")
        DitDahA3Formal.assertActive(!wasInv | !anyValid, "invalidate_clears_valid")
        DitDahA3Formal.assertActive(stable(axi.ar.valid, axi.ar.ready, arPayload), "ar_stable")
        DitDahA3Formal.assertActive(
          !rStalled | io.flush | (io.resp.valid & (respPay === rPrev)),
          "resp_stable"
        )

      DitDahA3Formal.cover(parameter):
        val prevHit  = RegInit(false.B)
        val anyValid = (0 until sets).map[Referable[Bool]] { s =>
          ways.map[Referable[Bool]](w => valid(w)(s)).reduce(_ | _)
        }.reduce(_ | _)
        prevHit := s1Hit
        DitDahA3Formal.coverActive(s1Hit, "hit")
        DitDahA3Formal.coverActive(writeEn, "miss_fill")
        DitDahA3Formal.coverActive(io.invalidate & anyValid, "invalidate_clear")
        DitDahA3Formal.coverActive(s1Hit & prevHit, "back_to_back_hit")
        DitDahA3Formal.coverActive(replayFire, "miss_replay")
