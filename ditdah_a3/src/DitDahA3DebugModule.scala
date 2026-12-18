// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

class DitDahA3DebugModuleIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock         = Flipped(Clock())
  val reset         = Flipped(Reset())
  val hartsReset    = Flipped(Bool())
  val hartsResetVec = Flipped(Vec(parameter.hartCount, Bool()))
  val ndmreset      = Aligned(Bool())
  val harts         = Aligned(Vec(parameter.hartCount, new DebugHartPort))
  val dmi           = Flipped(new DmiPort)
  val sba           = Aligned(new SbaAxiPort(parameter.physicalAddressBits))
  val debugWake     = Option.when(parameter.enablePowerCtrl)(Aligned(Bool()))

@generator
object DitDahA3DebugModule
    extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3DebugModuleIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3DebugModule"

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3DebugModuleIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val harts      = parameter.hartCount
    val selectBits = math.max(1, 32 - Integer.numberOfLeadingZeros(harts - 1))
    val paBits     = parameter.physicalAddressBits

    val active          = RegInit(false.B)
    val ndmreset        = RegInit(false.B)
    val selected        = RegInit(0.U(selectBits))
    val hasel           = RegInit(false.B)
    val hawindow        = RegInit(0.U(harts))
    val halt            = Seq.fill(harts)(RegInit(false.B))
    val resume          = Seq.fill(harts)(RegInit(false.B))
    val ackHaveResetReg = Seq.fill(harts)(RegInit(false.B))
    val resetHaltReq    = Seq.fill(harts)(RegInit(false.B))
    val resetHaltPend   = Seq.fill(harts)(RegInit(false.B))

    val data        = RegInit(0.U(64))
    val command     = RegInit(0.U(32))
    val autoexec    = RegInit(0.U(2))
    val owner       = RegInit(0.U(selectBits))
    val busy        = RegInit(false.B)
    val error       = RegInit(0.U(3))

    io.ndmreset := ndmreset

    val hartReset = (0 until harts).map(n => io.hartsReset | io.hartsResetVec(n))

    for n <- 0 until harts do
      io.harts(n).ctrl.haltReq      := active & (halt(n) | resetHaltPend(n))
      io.harts(n).ctrl.resumeReq    := active & resume(n) & !halt(n)
      io.harts(n).ctrl.ackHaveReset := active & ackHaveResetReg(n)
      io.harts(n).ctrl.resetHaltReq := active & resetHaltPend(n)
      ackHaveResetReg(n) := false.B
      when(io.harts(n).status.halted) {
        resetHaltPend(n) := false.B
      }
      when(resume(n) & !io.harts(n).status.halted & io.harts(n).status.resumeAck) {
        resume(n) := false.B
      }
      when(hartReset(n)) {
        resume(n) := false.B
        when(active & resetHaltReq(n)) { resetHaltPend(n) := true.B }
      }

    val exists = (0.B(1) ## selected.asBits).asUInt < harts.U(selectBits + 1)
    val selMask = (0 until harts).map(n => (selected === n.U(selectBits)) | (hasel & hawindow.asBits.bit(n)))
    val anySelExist    = selMask.reduce(_ | _)
    val haltedPrimary  = (0 until harts).map(n => (selected === n.U(selectBits)) & io.harts(n).status.halted).reduce(_ | _)
    val primaryReset   = (0 until harts).map(n => (selected === n.U(selectBits)) & hartReset(n)).reduce(_ | _)
    val anyHalted      = (0 until harts).map(n => selMask(n) & !hartReset(n) & io.harts(n).status.halted).reduce(_ | _)
    val allHalted      = exists & (0 until harts).map(n => !selMask(n) | (!hartReset(n) & io.harts(n).status.halted)).reduce(_ & _)
    val anyRunning     = (0 until harts).map(n => selMask(n) & !hartReset(n) & !io.harts(n).status.halted).reduce(_ | _)
    val allRunning     = exists & (0 until harts).map(n => !selMask(n) | (!hartReset(n) & !io.harts(n).status.halted)).reduce(_ & _)
    val anyUnavail     = (0 until harts).map(n => selMask(n) & hartReset(n)).reduce(_ | _)
    val allUnavail     = exists & (0 until harts).map(n => !selMask(n) | hartReset(n)).reduce(_ & _)
    val anyNonexistent = !exists
    val allNonexistent = !anySelExist
    val anyAck         = (0 until harts).map(n => selMask(n) & io.harts(n).status.resumeAck).reduce(_ | _)
    val allAck         = exists & (0 until harts).map(n => !selMask(n) | io.harts(n).status.resumeAck).reduce(_ & _)
    val anyHaveReset   = (0 until harts).map(n => selMask(n) & io.harts(n).status.haveReset).reduce(_ | _)
    val allHaveReset   = exists & (0 until harts).map(n => !selMask(n) | io.harts(n).status.haveReset).reduce(_ & _)

    // dmstatus: version=2 (0.13.2), authenticated=1 (bit 7) => lower 8 bits = 0x82.
    val dmstatusVal = (0.B(12) ## allHaveReset.asBits ## anyHaveReset.asBits ##
      allAck.asBits ## anyAck.asBits ## allNonexistent.asBits ## anyNonexistent.asBits ##
      allUnavail.asBits ## anyUnavail.asBits ##
      allRunning.asBits ## anyRunning.asBits ## allHalted.asBits ## anyHalted.asBits ## 0x82.B(8)).asUInt

    val haltsum0Bits = (0 until harts).reverse.map(n => io.harts(n).status.halted.asBits).reduce(_ ## _)
    val haltsum0 = (if harts < 32 then (0.B(32 - harts) ## haltsum0Bits) else haltsum0Bits).asUInt

    val request     = io.dmi.request
    val replyValid  = RegInit(false.B)
    val replyData   = RegInit(0.U(32))
    val replyStatus = RegInit(0.U(2))
    request.ready              := !replyValid
    io.dmi.response.valid      := replyValid
    io.dmi.response.bits.data  := replyData
    io.dmi.response.bits.status := replyStatus

    val access       = request.valid & request.ready
    val reading      = access & (request.bits.op === 1.U(2))
    val writing      = access & (request.bits.op === 2.U(2))
    val address      = request.bits.address
    val value        = request.bits.data
    val controlWrite = writing & (address === 0x10.U(7))
    val controlClear = controlWrite & !value.asBits.bit(0)
    val dataAccess   = (address === 0x04.U(7)) | (address === 0x05.U(7))

    // System Bus Access (SBA) AXI4 master (8/16/32/64-bit, sbcs 0x38..sbdata1 0x3d).
    val axi          = io.sba
    val sbState      = RegInit(0.U(3)) // 0=idle, 1=ar, 2=r, 3=aw/w, 4=b
    val sbAwDone     = RegInit(false.B)
    val sbWDone      = RegInit(false.B)
    val sbAbort      = RegInit(false.B)
    val sbAddr       = RegInit(0.U(64))
    val sbData       = RegInit(0.U(64))
    val sbAccess     = RegInit(2.U(3))
    val sbReadOnAddr = RegInit(false.B)
    val sbAutoInc    = RegInit(false.B)
    val sbReadOnData = RegInit(false.B)
    val sbError      = RegInit(0.U(3))
    val sbBusyError  = RegInit(false.B)
    val sbBusy       = sbState =/= 0.U(3)
    val sbDeactivate = !active | controlClear

    val sbCsVal = (1.B(3) ## 0.B(6) ## sbBusyError.asBits ## sbBusy.asBits ## sbReadOnAddr.asBits ##
      sbAccess.asBits ## sbAutoInc.asBits ## sbReadOnData.asBits ## sbError.asBits ##
      paBits.B(7) ## 0.B(1) ## 15.B(4)).asUInt

    val sbaHit      = Wire(Bool()); sbaHit := false.B
    val sbaReadData = Wire(UInt(32)); sbaReadData := 0.U(32)
    when(address === 0x38.U(7)) { sbaHit := true.B; sbaReadData := sbCsVal }
    when(address === 0x39.U(7)) { sbaHit := true.B; sbaReadData := sbAddr.asBits.bits(31, 0).asUInt }
    when(address === 0x3a.U(7)) { sbaHit := true.B; sbaReadData := sbAddr.asBits.bits(63, 32).asUInt }
    when(address === 0x3c.U(7)) { sbaHit := true.B; sbaReadData := sbData.asBits.bits(31, 0).asUInt }
    when(address === 0x3d.U(7)) { sbaHit := true.B; sbaReadData := sbData.asBits.bits(63, 32).asUInt }

    val sbShift = (sbAddr.asBits.bits(2, 0) ## 0.B(3)).asUInt
    val sbInc   = (1.U(4) << sbAccess).asBits.bits(3, 0).asUInt
    val sbNext  = (sbAddr.asBits.bits(paBits - 1, 0).asUInt + (0.B(paBits - 4) ## sbInc.asBits).asUInt).asBits.bits(paBits - 1, 0)
    val incrementedAddr = (0.B(64 - paBits) ## sbNext).asUInt
    val sbStrbBase = (sbAccess === 0.U(3)).?(1.U(8), (sbAccess === 1.U(3)).?(3.U(8), (sbAccess === 2.U(3)).?(15.U(8), 255.U(8))))

    axi.ar.valid      := sbState === 1.U(3)
    axi.ar.bits.addr  := sbAddr.asBits.bits(paBits - 1, 0).asUInt
    axi.ar.bits.id    := 0.U(1)
    axi.ar.bits.len   := 0.U(8)
    axi.ar.bits.size  := sbAccess
    axi.ar.bits.burst := 1.U(2)
    axi.ar.bits.lock  := false.B
    axi.ar.bits.cache := 0.U(4)
    axi.ar.bits.prot  := 0.U(3)
    axi.ar.bits.qos   := 0.U(4)
    axi.ar.bits.region.foreach(_ := 0.U(4))
    axi.r.ready       := sbState === 2.U(3)

    axi.aw.valid      := (sbState === 3.U(3)) & !sbAwDone
    axi.aw.bits.addr  := sbAddr.asBits.bits(paBits - 1, 0).asUInt
    axi.aw.bits.id    := 0.U(1)
    axi.aw.bits.len   := 0.U(8)
    axi.aw.bits.size  := sbAccess
    axi.aw.bits.burst := 1.U(2)
    axi.aw.bits.lock  := false.B
    axi.aw.bits.cache := 0.U(4)
    axi.aw.bits.prot  := 0.U(3)
    axi.aw.bits.qos   := 0.U(4)
    axi.aw.bits.region.foreach(_ := 0.U(4))
    axi.w.valid       := (sbState === 3.U(3)) & !sbWDone
    axi.w.bits.data   := (sbData << sbShift).asBits.bits(63, 0).asUInt
    axi.w.bits.strb   := (sbStrbBase << sbAddr.asBits.bits(2, 0).asUInt).asBits.bits(7, 0).asUInt
    axi.w.bits.last   := true.B
    axi.b.ready       := sbState === 4.U(3)

    val rFire        = axi.r.valid & axi.r.ready
    val bFire        = axi.b.valid & axi.b.ready
    val sbDone       = rFire | bFire
    val sbBusErr     = !sbAbort & !sbDeactivate & ((rFire & (axi.r.bits.resp =/= 0.U(2))) | (bFire & (axi.b.bits.resp =/= 0.U(2))))
    val sbErrCleared = (active & writing & (address === 0x38.U(7))).?((sbError.asBits & ~value.asBits.bits(14, 12)).asUInt, sbError)
    sbError := sbBusErr.?(2.U(3), sbErrCleared)

    when(axi.ar.valid & axi.ar.ready) { sbState := 2.U(3) }
    when(rFire) {
      when(!sbAbort & !sbDeactivate) {
        val raw = (axi.r.bits.data >> sbShift).asBits.bits(63, 0)
        val masked = (sbAccess === 0.U(3)).?(0.B(56) ## raw.bits(7, 0),
          (sbAccess === 1.U(3)).?(0.B(48) ## raw.bits(15, 0),
          (sbAccess === 2.U(3)).?(0.B(32) ## raw.bits(31, 0), raw)))
        sbData := masked.asUInt
        when((axi.r.bits.resp === 0.U(2)) & sbAutoInc) { sbAddr := incrementedAddr }
      }.otherwise {
        sbAbort := false.B; sbAddr := 0.U(64); sbData := 0.U(64); sbAccess := 2.U(3)
      }
      sbState := 0.U(3)
    }
    when(sbState === 3.U(3)) {
      val awNow = sbAwDone | (axi.aw.valid & axi.aw.ready)
      val wNow  = sbWDone | (axi.w.valid & axi.w.ready)
      sbAwDone := awNow
      sbWDone  := wNow
      when(awNow & wNow) { sbState := 4.U(3); sbAwDone := false.B; sbWDone := false.B }
    }
    when(bFire) {
      when(!sbAbort & !sbDeactivate) {
        when((axi.b.bits.resp === 0.U(2)) & sbAutoInc) { sbAddr := incrementedAddr }
      }.otherwise {
        sbAbort := false.B; sbAddr := 0.U(64); sbData := 0.U(64); sbAccess := 2.U(3)
      }
      sbState := 0.U(3)
    }

    val sbAddrWrite = writing & ((address === 0x39.U(7)) | (address === 0x3a.U(7)))
    val sbDataTouch = (reading | writing) & ((address === 0x3c.U(7)) | (address === 0x3d.U(7)))
    when(active & sbBusy & (sbAddrWrite | sbDataTouch)) { sbBusyError := true.B }
    when(active & writing & (address === 0x38.U(7))) {
      when(value.asBits.bit(22)) { sbBusyError := false.B }
      when(!sbBusy) {
        sbReadOnAddr := value.asBits.bit(20)
        sbAccess     := value.asBits.bits(19, 17).asUInt
        sbAutoInc    := value.asBits.bit(16)
        sbReadOnData := value.asBits.bit(15)
      }
    }

    val nextAddrLo = (sbAddr.asBits.bits(63, 32) ## value.asBits).asUInt
    val launchAddr = (writing & (address === 0x39.U(7))).?(nextAddrLo, sbAddr)
    val badSize    = sbAccess > 3.U(3)
    val badAlign = ((sbAccess === 1.U(3)) & launchAddr.asBits.bit(0)) |
      ((sbAccess === 2.U(3)) & (launchAddr.asBits.bits(1, 0) =/= 0.B(2))) |
      ((sbAccess === 3.U(3)) & (launchAddr.asBits.bits(2, 0) =/= 0.B(3)))
    val sbReadyToStart = active & !sbBusy & !sbBusyError & (sbError === 0.U(3))
    when(active & !sbBusy & writing) {
      when(address === 0x39.U(7)) {
        sbAddr := nextAddrLo
        when(sbReadOnAddr & !sbBusyError & (sbError === 0.U(3))) {
          when(badSize) { sbError := 4.U(3) }
            .otherwise { when(badAlign) { sbError := 3.U(3) }.otherwise { sbState := 1.U(3) } }
        }
      }
      if paBits > 32 then
        when(address === 0x3a.U(7)) {
          sbAddr := (0.B(64 - paBits) ## value.asBits.bits(paBits - 33, 0) ## sbAddr.asBits.bits(31, 0)).asUInt
        }
    }
    when(sbReadyToStart & writing) {
      when(address === 0x3c.U(7)) {
        sbData := (sbData.asBits.bits(63, 32) ## value.asBits).asUInt
        when(badSize) { sbError := 4.U(3) }
          .otherwise { when(badAlign) { sbError := 3.U(3) }.otherwise { sbState := 3.U(3); sbAwDone := false.B; sbWDone := false.B } }
      }
      when(address === 0x3d.U(7)) { sbData := (value.asBits ## sbData.asBits.bits(31, 0)).asUInt }
    }
    when(sbReadyToStart & reading & (address === 0x3c.U(7)) & sbReadOnData) {
      when(badSize) { sbError := 4.U(3) }
        .otherwise { when(badAlign) { sbError := 3.U(3) }.otherwise { sbState := 1.U(3) } }
    }
    when(sbDeactivate) {
      sbReadOnAddr := false.B; sbAutoInc := false.B; sbReadOnData := false.B
      sbError := 0.U(3); sbBusyError := false.B
      when(sbBusy & !sbDone) {
        sbAbort := true.B
      }.otherwise {
        sbAbort := false.B; sbState := 0.U(3); sbAwDone := false.B; sbWDone := false.B
        sbAddr := 0.U(64); sbData := 0.U(64); sbAccess := 2.U(3)
      }
    }

    // DMI register readback mux
    val readData = Wire(UInt(32))
    readData := 0.U(32)
    when(address === 0x10.U(7)) {
      val haselBit = if harts > 1 then hasel.asBits else 0.B(1)
      readData := (0.B(5) ## haselBit ## 0.B(10 - selectBits) ## selected.asBits ## 0.B(14) ## ndmreset.asBits ## active.asBits).asUInt
    }
    when(address === 0x11.U(7)) { readData := dmstatusVal }
    when(address === 0x12.U(7)) { readData := exists.?(0x00200000L.U(32), 0.U(32)) }
    when(address === 0x14.U(7)) { readData := 0.U(32) }
    when(address === 0x15.U(7)) { readData := (if harts < 32 then (0.B(32 - harts) ## hawindow.asBits) else hawindow.asBits).asUInt }
    when(address === 0x16.U(7)) { readData := (0.B(19) ## busy.asBits ## 0.B(1) ## error.asBits ## 0.B(4) ## 2.B(4)).asUInt }
    when(address === 0x18.U(7)) { readData := (0.B(30) ## autoexec.asBits).asUInt }
    when(address === 0x40.U(7)) { readData := haltsum0 }
    when(sbaHit) { readData := sbaReadData }
    when(address === 0x04.U(7)) { readData := data.asBits.bits(31, 0).asUInt }
    when(address === 0x05.U(7)) { readData := data.asBits.bits(63, 32).asUInt }

    when(io.dmi.response.valid & io.dmi.response.ready) { replyValid := false.B }
    when(access) {
      replyValid  := true.B
      replyData   := readData
      replyStatus := ((request.bits.op === 1.U(2)) | (request.bits.op === 2.U(2))).?(0.U(2), 2.U(2))
    }

    // Abstract register access dispatch to selected halted hart
    val ownerReset  = (0 until harts).map(n => (owner === n.U(selectBits)) & hartReset(n)).reduce(_ | _)
    val ownerHalted = (0 until harts).map(n => (owner === n.U(selectBits)) & io.harts(n).status.halted).reduce(_ | _)
    val ownerDone   = (0 until harts).map(n => (owner === n.U(selectBits)) & io.harts(n).reg.done).reduce(_ | _)
    val ownerErr    = (0 until harts).map(n => (owner === n.U(selectBits)) & io.harts(n).reg.error).reduce(_ | _)
    val ownerRdata  = Wire(UInt(64)); ownerRdata := 0.U(64)
    for n <- 0 until harts do
      when(owner === n.U(selectBits)) { ownerRdata := io.harts(n).reg.rdata }
      io.harts(n).reg.valid := active & busy & (owner === n.U(selectBits)) & !hartReset(n) & io.harts(n).status.halted
      io.harts(n).reg.write := command.asBits.bit(16)
      io.harts(n).reg.regno := command.asBits.bits(15, 0).asUInt
      io.harts(n).reg.size  := command.asBits.bits(22, 20).asUInt
      io.harts(n).reg.wdata := data

    val abortCommand  = busy & (ownerReset | !ownerHalted)
    val completing    = active & busy & !abortCommand & ownerDone
    val blockedAccess = active & access & busy & !abortCommand & !completing &
      (dataAccess | (writing & ((address === 0x16.U(7)) | (address === 0x17.U(7)) | (address === 0x18.U(7)))))
    when(blockedAccess & (error === 0.U(3))) { error := 1.U(3) }

    val clrResetHaltMask = Seq.fill(harts)(Wire(Bool()))
    for n <- 0 until harts do clrResetHaltMask(n) := false.B

    when(controlWrite) {
      active := value.asBits.bit(0)
      when(active & value.asBits.bit(0)) {
        ndmreset := value.asBits.bit(1)
        when(!busy) {
          val nextSelected = if harts == 1 then 0.U(selectBits) else value.asBits.bits(16 + selectBits - 1, 16).asUInt
          val nextHasel    = if harts > 1 then value.asBits.bit(26) else false.B
          selected := nextSelected
          hasel    := nextHasel
          for n <- 0 until harts do
            val hit = (nextSelected === n.U(selectBits)) | (nextHasel & hawindow.asBits.bit(n))
            when(hit) {
              halt(n) := value.asBits.bit(31)
              when(value.asBits.bit(30) & !value.asBits.bit(31) & !hartReset(n)) {
                resume(n) := true.B
              }
              when(value.asBits.bit(28) & !hartReset(n)) {
                ackHaveResetReg(n) := true.B
              }
              when(value.asBits.bit(3)) {
                resetHaltReq(n) := true.B
                when(hartReset(n)) { resetHaltPend(n) := true.B }
              }
              when(value.asBits.bit(2)) {
                resetHaltReq(n)     := false.B
                resetHaltPend(n)    := false.B
                clrResetHaltMask(n) := true.B
              }
            }
        }
      }
    }

    when(active & !busy & writing) {
      when(address === 0x04.U(7)) { data := (data.asBits.bits(63, 32) ## value.asBits).asUInt }
      when(address === 0x05.U(7)) { data := (value.asBits ## data.asBits.bits(31, 0)).asUInt }
      when(address === 0x15.U(7)) { hawindow := value.asBits.bits(harts - 1, 0).asUInt }
      when(address === 0x18.U(7)) { autoexec := value.asBits.bits(1, 0).asUInt }
      when(address === 0x16.U(7)) { error := (error.asBits & ~value.asBits.bits(10, 8)).asUInt }
    }

    val commandWrite  = writing & (address === 0x17.U(7))
    val repeatData    = (autoexec.asBits.bit(0) & (address === 0x04.U(7))) | (autoexec.asBits.bit(1) & (address === 0x05.U(7)))
    val repeatCommand = access & ((request.bits.op === 1.U(2)) | (request.bits.op === 2.U(2))) & repeatData
    when(active & !busy & (commandWrite | repeatCommand) & (error === 0.U(3))) {
      val nextCommand = commandWrite.?(value, command)
      val bits        = nextCommand.asBits
      val cmdType     = bits.bits(31, 24).asUInt
      val size        = bits.bits(22, 20).asUInt
      val postexec    = bits.bit(18)
      val transfer    = bits.bit(17)
      val isCsr       = bits.bits(15, 12) === 0.B(4)
      val isGpr       = bits.bits(15, 5) === 0x80.B(11)
      val isFpr       = parameter.enableF.B & (bits.bits(15, 5) === 0x81.B(11)) &
        ((size === 2.U(3)) | (parameter.enableD.B & (size === 3.U(3))))
      val regSizeOk   = (size === 2.U(3)) | (size === 3.U(3))
      val supported   = (cmdType === 0.U(8)) & !bits.bit(23) & !postexec &
        (!transfer | ((isGpr | isCsr) & regSizeOk) | isFpr)
      command := nextCommand
      when(!supported) {
        error := 2.U(3)
      }.otherwise {
        when(!exists | !haltedPrimary | primaryReset) {
          error := 4.U(3)
        }.otherwise {
          when(transfer) {
            busy  := true.B
            owner := selected
          }
        }
      }
    }

    when(completing) {
      busy := false.B
      when(ownerErr) {
        when(error === 0.U(3)) { error := 3.U(3) }
      }.otherwise {
        when(!command.asBits.bit(16)) {
          val is32 = command.asBits.bits(22, 20).asUInt === 2.U(3)
          data := is32.?((data.asBits.bits(63, 32) ## ownerRdata.asBits.bits(31, 0)).asUInt, ownerRdata)
        }
        when((error === 0.U(3)) & command.asBits.bit(19)) {
          val incReg = (command.asBits.bits(15, 0).asUInt + 1.U(16)).asBits.bits(15, 0)
          command := (command.asBits.bits(31, 16) ## incReg).asUInt
        }
      }
    }

    when(abortCommand) {
      busy  := false.B
      error := 4.U(3)
    }

    when(!active | controlClear) {
      ndmreset := false.B; selected := 0.U(selectBits); hasel := false.B; hawindow := 0.U(harts)
      data := 0.U(64); command := 0.U(32); autoexec := 0.U(2); busy := false.B; error := 0.U(3)
      for n <- 0 until harts do
        halt(n) := false.B; resume(n) := false.B
        resetHaltReq(n) := false.B; resetHaltPend(n) := false.B
    }

    io.debugWake.foreach { w =>
      val anyHalt = (0 until harts).map(n => halt(n) | resetHaltPend(n) | resume(n)).reduce(_ | _)
      w := request.valid | replyValid | busy | sbBusy | (active & anyHalt)
    }

    DitDahA3DebugFormal.debugModule(
      parameter, io, active, controlClear, busy, completing, error, command,
      blockedAccess, commandWrite, access, address, readData,
      resetHaltReq, resetHaltPend, clrResetHaltMask,
      sbBusy, sbBusyError, sbError, sbBusErr
    )
