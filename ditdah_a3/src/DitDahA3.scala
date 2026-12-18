// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

class ExPipeReg(physBits: Int, robPtrBits: Int) extends Bundle:
  val valid    = Aligned(Bool())
  val robPtr   = Aligned(UInt(robPtrBits))
  val pc       = Aligned(UInt(64))
  val aluOp    = Aligned(UInt(4))
  val isWord   = Aligned(Bool())
  val useImm   = Aligned(Bool())
  val brOp     = Aligned(UInt(3))
  val pdst     = Aligned(UInt(physBits))
  val writesRd = Aligned(Bool())
  val op1      = Aligned(UInt(64))
  val op2      = Aligned(UInt(64))
  val imm      = Aligned(UInt(64))

@generator
object DitDahA3Module extends Generator[DitDahA3Parameter, DitDahA3Layers, DitDahA3Interface, DitDahA3Probe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3"

  private def regionCheck(
    parameter: DitDahA3Parameter,
    addr: Referable[UInt],
    byteLen: Referable[UInt],
    needExec: Boolean,
    needRead: Boolean,
    needWrite: Boolean
  )(using Arena, Context, Block, InstanceContext): Referable[Bool] =
    val endAddr = (addr + byteLen).asBits.bits(63, 0).asUInt
    val noWrap  = endAddr >= addr
    val hits = parameter.memoryRegions.filter { r =>
      (!needExec || (r.executable && !r.device)) &&
      (!needRead || r.readable) &&
      (!needWrite || r.writable)
    }.map { r =>
      val baseU = r.base.U(64)
      val limU  = (r.base + r.size).U(64)
      noWrap & (addr >= baseU) & (endAddr <= limU)
    }
    if hits.isEmpty then false.B else hits.reduce(_ | _)

  def architecture(parameter: DitDahA3Parameter) =
    parameter.validateRtl()
    val io    = summon[Interface[DitDahA3Interface]]
    val probe = summon[ProbeInterface[DitDahA3Probe]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val physN = parameter.intPrfEntries
    val pb    = parameter.physRegBits
    val rpb   = parameter.robPtrBits
    val ab    = parameter.archRegBits
    val paB   = parameter.physicalAddressBits

    // Core OoO submodules.
    val rename = DitDahA3Rename.instantiate(parameter)
    val rob    = DitDahA3Rob.instantiate(parameter)
    val iq0    = DitDahA3IssueQueue.instantiate(parameter)
    val iq1    = DitDahA3IssueQueue.instantiate(parameter)
    val brIq   = DitDahA3IssueQueue.instantiate(parameter)
    val prf    = DitDahA3Prf.instantiate(parameter)

    for sub <- Seq(rename.io.clock, rob.io.clock, iq0.io.clock, iq1.io.clock, brIq.io.clock, prf.io.clock) do
      sub := io.clock
    for sub <- Seq(rename.io.reset, rob.io.reset, iq0.io.reset, iq1.io.reset, brIq.io.reset, prf.io.reset) do
      sub := io.reset

    iq0.io.inOrderOnly  := false.B
    iq1.io.inOrderOnly  := false.B
    brIq.io.inOrderOnly := true.B

    // Global control signals declared as wires for cross-stage connection.
    val trappedReg   = RegInit(false.B)
    val trapFlush    = rob.io.trapFlush
    val branchSquash = Wire(Bool())
    val branchResolve = Wire(Bool())
    val squashRobPtr = Wire(UInt(rpb))
    val redirectPc   = Wire(UInt(64))
    val redirect     = trapFlush | branchSquash

    when(trapFlush) { trappedReg := true.B }

    // Execution pipeline registers (1-cycle Issue -> Execute).
    val exAlu0 = Reg(new ExPipeReg(pb, rpb))
    val exAlu1 = Reg(new ExPipeReg(pb, rpb))
    val exBru  = Reg(new ExPipeReg(pb, rpb))
    val exAlu0Valid = RegInit(false.B)
    val exAlu1Valid = RegInit(false.B)
    val exBruValid  = RegInit(false.B)

    // Evaluate BRU first so branchSquash gates younger EX ops in the same cycle.
    val bruRes = DitDahA3IntPipes.evalBru(exBru.brOp, exBru.pc, exBru.op1, exBru.op2, exBru.imm)
    val bruFire = exBruValid & !trapFlush
    branchSquash  := bruFire & bruRes.mispredicted
    branchResolve := bruFire & !bruRes.mispredicted
    squashRobPtr  := exBru.robPtr
    redirectPc    := bruRes.nextPc

    def isYoungerThanSquash(ptr: Referable[UInt]): Referable[Bool] =
      val aAge = (ptr - rob.io.headPtr).asBits.bits(rpb - 1, 0).asUInt
      val sAge = (squashRobPtr - rob.io.headPtr).asBits.bits(rpb - 1, 0).asUInt
      aAge > sAge

    val alu0Fire = exAlu0Valid & !trapFlush & !(branchSquash & isYoungerThanSquash(exAlu0.robPtr))
    val alu1Fire = exAlu1Valid & !trapFlush & !(branchSquash & isYoungerThanSquash(exAlu1.robPtr))
    val alu0Val  = DitDahA3IntPipes.evalAlu(exAlu0.aluOp, exAlu0.isWord, exAlu0.useImm, exAlu0.pc, exAlu0.op1, exAlu0.op2, exAlu0.imm)
    val alu1Val  = DitDahA3IntPipes.evalAlu(exAlu1.aluOp, exAlu1.isWord, exAlu1.useImm, exAlu1.pc, exAlu1.op1, exAlu1.op2, exAlu1.imm)

    // -------------------------------------------------------------------------
    // Head-of-ROB non-speculative LSU (AXI4 ID=1 read/write).
    // -------------------------------------------------------------------------
    val lsuState      = RegInit(0.U(3)) // 0=Idle, 1=RdReq, 2=RdResp, 3=WrReq, 4=WrResp
    val lsuAwDone     = RegInit(false.B)
    val lsuWDone      = RegInit(false.B)
    val lsuRobPtrReg  = RegInit(0.U(rpb))
    val lsuPdstReg    = RegInit(0.U(pb))
    val lsuWrRdReg    = RegInit(false.B)
    val lsuAddrReg    = RegInit(0.U(64))
    val lsuSizeReg    = RegInit(0.U(2))
    val lsuUnsReg     = RegInit(false.B)
    val lsuStDataReg  = RegInit(0.U(64))

    def prfReadyRead(preg: Referable[UInt]): Referable[Bool] =
      val r = Wire(Bool())
      r := true.B
      for p <- 1 until physN do
        when(preg === p.U(pb)) { r := prf.io.readyMask(p) }
      r

    val headLsu    = rob.io.headLsu
    val lsuRdy1    = !headLsu.usesRs1 | prfReadyRead(headLsu.prs1)
    val lsuRdy2    = !headLsu.usesRs2 | prfReadyRead(headLsu.prs2)
    val lsuStart   = (lsuState === 0.U(3)) & headLsu.valid & !trapFlush & !trappedReg & lsuRdy1 & lsuRdy2
    val lsuEffAddr = (prf.io.readData(6) + headLsu.imm).asBits.bits(63, 0).asUInt
    val lsuByteLen = Wire(UInt(64))
    lsuByteLen := 1.U(64)
    when(headLsu.memSize === 1.U(2)) { lsuByteLen := 2.U(64) }
    when(headLsu.memSize === 2.U(2)) { lsuByteLen := 4.U(64) }
    when(headLsu.memSize === 3.U(2)) { lsuByteLen := 8.U(64) }

    val lsuMisaligned =
      ((headLsu.memSize === 1.U(2)) & lsuEffAddr.asBits.bit(0)) |
      ((headLsu.memSize === 2.U(2)) & (lsuEffAddr.asBits.bits(1, 0) =/= 0.B(2))) |
      ((headLsu.memSize === 3.U(2)) & (lsuEffAddr.asBits.bits(2, 0) =/= 0.B(3)))

    val lsuReadPerm  = regionCheck(parameter, lsuEffAddr, lsuByteLen, needExec = false, needRead = true, needWrite = false)
    val lsuWritePerm = regionCheck(parameter, lsuEffAddr, lsuByteLen, needExec = false, needRead = false, needWrite = true)
    val lsuAccFault  = headLsu.isStore.?(!lsuWritePerm, !lsuReadPerm)
    val lsuEarlyTrap = lsuStart & (lsuMisaligned | lsuAccFault)

    val lsuWbValid   = Wire(Bool())
    val lsuWbRobPtr  = Wire(UInt(rpb))
    val lsuWbPdst    = Wire(UInt(pb))
    val lsuWbWrRd    = Wire(Bool())
    val lsuWbValue   = Wire(UInt(64))
    val lsuWbTrap    = Wire(Bool())
    val lsuWbCause   = Wire(UInt(4))
    val lsuWbTval    = Wire(UInt(64))
    val lsuWbMemVal  = Wire(Bool())
    val lsuWbMemWr   = Wire(Bool())
    val lsuWbMemAddr = Wire(UInt(64))
    val lsuWbMemMask = Wire(UInt(8))
    val lsuWbMemData = Wire(UInt(64))

    lsuWbValid   := false.B
    lsuWbRobPtr  := lsuRobPtrReg
    lsuWbPdst    := lsuPdstReg
    lsuWbWrRd    := false.B
    lsuWbValue   := 0.U(64)
    lsuWbTrap    := false.B
    lsuWbCause   := 0.U(4)
    lsuWbTval    := 0.U(64)
    lsuWbMemVal  := false.B
    lsuWbMemWr   := false.B
    lsuWbMemAddr := lsuAddrReg
    lsuWbMemMask := 0.U(8)
    lsuWbMemData := 0.U(64)

    def sizeMask8(sz: Referable[UInt]): Referable[UInt] =
      val m = Wire(UInt(8))
      m := 0x01.U(8)
      when(sz === 1.U(2)) { m := 0x03.U(8) }
      when(sz === 2.U(2)) { m := 0x0f.U(8) }
      when(sz === 3.U(2)) { m := 0xff.U(8) }
      m

    // -------------------------------------------------------------------------
    // Fetch Unit (4-wide 128-bit aligned AXI4 read, ID=0, stable ARVALID).
    // -------------------------------------------------------------------------
    val fetchPc       = RegInit(parameter.resetVector.U(64))
    val ifuArPending  = RegInit(false.B)
    val ifuArAddrReg  = RegInit(0.U(paB))
    val fetchInFlight = RegInit(false.B)
    val fetchDiscard  = RegInit(false.B)
    val fetchReqPc    = RegInit(0.U(64))

    val fbValid = RegInit(false.B)
    val fbCount = RegInit(0.U(3))
    val fbUops  = Reg(Vec(4, new DecodedUop))

    // -------------------------------------------------------------------------
    // 2-Port AXI4 Arbiter (AR: LSU ID=1 > IFU ID=0; R: route by RID; AW/W/B: LSU).
    // -------------------------------------------------------------------------
    val lsuArValid = lsuState === 1.U(3)
    val ifuArValid = ifuArPending
    // Hold AR grant locked once presented until ARREADY to keep ARADDR/ARID stable under AXI4.
    val arLockReg  = RegInit(0.U(2)) // 0=none, 1=IFU, 2=LSU
    val pickLsuAr  = (arLockReg === 2.U(2)) | ((arLockReg === 0.U(2)) & lsuArValid)
    val pickIfuAr  = (arLockReg === 1.U(2)) | ((arLockReg === 0.U(2)) & !lsuArValid & ifuArValid)

    io.axi.ar.valid      := pickLsuAr | pickIfuAr
    io.axi.ar.bits.addr  := pickLsuAr.?((lsuAddrReg.asBits.bits(paB - 1, 4) ## 0.B(4)).asUInt, ifuArAddrReg)
    io.axi.ar.bits.id    := pickLsuAr.?(1.U(parameter.axiIdBits), 0.U(parameter.axiIdBits))
    io.axi.ar.bits.len   := 0.U(8)
    io.axi.ar.bits.size  := 4.U(3)
    io.axi.ar.bits.burst := 1.B(2)

    val lsuArFire = pickLsuAr & io.axi.ar.ready
    val ifuArFire = pickIfuAr & io.axi.ar.ready
    when(io.axi.ar.valid & !io.axi.ar.ready) {
      arLockReg := pickLsuAr.?(2.U(2), 1.U(2))
    }.otherwise {
      when(io.axi.ar.valid & io.axi.ar.ready) {
        arLockReg := 0.U(2)
      }
    }

    io.axi.r.ready := true.B
    val ifuRFire = io.axi.r.valid & (io.axi.r.bits.id === 0.U(parameter.axiIdBits))
    val lsuRFire = io.axi.r.valid & (io.axi.r.bits.id === 1.U(parameter.axiIdBits))

    // AXI Write channels (LSU only).
    val lsuWrShiftBytes = lsuAddrReg.asBits.bits(3, 0).asUInt
    val lsuWrShiftBits  = (lsuWrShiftBytes.asBits ## 0.B(3)).asUInt
    val lsuRawStrb16    = (0.B(8) ## sizeMask8(lsuSizeReg).asBits).asUInt
    val lsuShiftedStrb  = (lsuRawStrb16 << lsuWrShiftBytes).asBits.bits(15, 0)
    val lsuRawData128   = (0.B(64) ## lsuStDataReg.asBits).asUInt
    val lsuShiftedData  = (lsuRawData128 << lsuWrShiftBits).asBits.bits(127, 0)

    io.axi.aw.valid      := (lsuState === 3.U(3)) & !lsuAwDone
    io.axi.aw.bits.addr  := (lsuAddrReg.asBits.bits(paB - 1, 4) ## 0.B(4)).asUInt
    io.axi.aw.bits.id    := 1.U(parameter.axiIdBits)
    io.axi.aw.bits.len   := 0.U(8)
    io.axi.aw.bits.size  := 4.U(3)
    io.axi.aw.bits.burst := 1.B(2)

    io.axi.w.valid     := (lsuState === 3.U(3)) & !lsuWDone
    io.axi.w.bits.data := lsuShiftedData
    io.axi.w.bits.strb := lsuShiftedStrb
    io.axi.w.bits.last := true.B

    io.axi.b.ready := lsuState === 4.U(3)
    val lsuAwFire = io.axi.aw.valid & io.axi.aw.ready
    val lsuWFire  = io.axi.w.valid & io.axi.w.ready
    val lsuBFire  = io.axi.b.valid & io.axi.b.ready

    // Extract load data from 128-bit R beat.
    val lsuRdShiftBits = (lsuAddrReg.asBits.bits(3, 0) ## 0.B(3)).asUInt
    val lsuShiftedRd   = (io.axi.r.bits.data.asUInt >> lsuRdShiftBits).asBits.bits(63, 0)
    val ldB8  = lsuShiftedRd.bits(7, 0)
    val ldH16 = lsuShiftedRd.bits(15, 0)
    val ldW32 = lsuShiftedRd.bits(31, 0)
    val ldBExt = lsuUnsReg.?((0.B(56) ## ldB8).asUInt, (ldB8.bit(7).?(((BigInt(1) << 56) - 1).U(56).asBits, 0.B(56)) ## ldB8).asUInt)
    val ldHExt = lsuUnsReg.?((0.B(48) ## ldH16).asUInt, (ldH16.bit(15).?(((BigInt(1) << 48) - 1).U(48).asBits, 0.B(48)) ## ldH16).asUInt)
    val ldWExt = lsuUnsReg.?((0.B(32) ## ldW32).asUInt, (ldW32.bit(31).?(((BigInt(1) << 32) - 1).U(32).asBits, 0.B(32)) ## ldW32).asUInt)
    val ldVal  = Wire(UInt(64))
    ldVal := lsuShiftedRd.asUInt
    when(lsuSizeReg === 2.U(2)) { ldVal := ldWExt }
    when(lsuSizeReg === 1.U(2)) { ldVal := ldHExt }
    when(lsuSizeReg === 0.U(2)) { ldVal := ldBExt }

    val lsuSizeMask8 = sizeMask8(lsuSizeReg)
    // LSU FSM transitions & writeback outputs.
    when(lsuEarlyTrap) {
      lsuWbValid  := true.B
      lsuWbRobPtr := headLsu.robPtr
      lsuWbPdst   := headLsu.pdst
      lsuWbWrRd   := false.B
      lsuWbTrap   := true.B
      lsuWbCause  := lsuMisaligned.?(
        headLsu.isStore.?(DitDahA3Op.CauseStoreAddrMisaligned.U(4), DitDahA3Op.CauseLoadAddrMisaligned.U(4)),
        headLsu.isStore.?(DitDahA3Op.CauseStoreAccessFault.U(4), DitDahA3Op.CauseLoadAccessFault.U(4))
      )
      lsuWbTval := lsuEffAddr
    }.otherwise {
      when(lsuStart) {
        lsuRobPtrReg := headLsu.robPtr
        lsuPdstReg   := headLsu.pdst
        lsuWrRdReg   := headLsu.writesRd
        lsuAddrReg   := lsuEffAddr
        lsuSizeReg   := headLsu.memSize
        lsuUnsReg    := headLsu.memUnsigned
        lsuStDataReg := prf.io.readData(7)
        lsuAwDone    := false.B
        lsuWDone     := false.B
        lsuState     := headLsu.isStore.?(3.U(3), 1.U(3))
      }.otherwise {
        when(lsuState === 1.U(3)) {
          when(lsuArFire) { lsuState := 2.U(3) }
        }
        when(lsuState === 2.U(3)) {
          when(lsuRFire) {
            val busErr = io.axi.r.bits.resp =/= 0.B(2)
            lsuWbValid   := true.B
            lsuWbRobPtr  := lsuRobPtrReg
            lsuWbPdst    := lsuPdstReg
            lsuWbWrRd    := lsuWrRdReg & !busErr
            lsuWbValue   := ldVal
            lsuWbTrap    := busErr
            lsuWbCause   := DitDahA3Op.CauseLoadAccessFault.U(4)
            lsuWbTval    := lsuAddrReg
            lsuWbMemVal  := !busErr
            lsuWbMemWr   := false.B
            lsuWbMemAddr := lsuAddrReg
            lsuWbMemMask := lsuSizeMask8
            lsuWbMemData := ldVal
            lsuState     := 0.U(3)
          }
        }
        when(lsuState === 3.U(3)) {
          val nextAw = lsuAwDone | lsuAwFire
          val nextW  = lsuWDone | lsuWFire
          lsuAwDone := nextAw
          lsuWDone  := nextW
          when(nextAw & nextW) { lsuState := 4.U(3) }
        }
        when(lsuState === 4.U(3)) {
          when(lsuBFire) {
            val busErr = io.axi.b.bits.resp =/= 0.B(2)
            lsuWbValid   := true.B
            lsuWbRobPtr  := lsuRobPtrReg
            lsuWbPdst    := 0.U(pb)
            lsuWbWrRd    := false.B
            lsuWbValue   := 0.U(64)
            lsuWbTrap    := busErr
            lsuWbCause   := DitDahA3Op.CauseStoreAccessFault.U(4)
            lsuWbTval    := lsuAddrReg
            lsuWbMemVal  := !busErr
            lsuWbMemWr   := true.B
            lsuWbMemAddr := lsuAddrReg
            lsuWbMemMask := lsuSizeMask8
            lsuWbMemData := lsuStDataReg
            lsuState     := 0.U(3)
          }
        }
      }
    }

    // -------------------------------------------------------------------------
    // Fetch decode + 16B alignment left-pack + max-1-branch truncation.
    // -------------------------------------------------------------------------
    val fetchExecOk = regionCheck(parameter, fetchPc, 4.U(64), needExec = true, needRead = false, needWrite = false)
    val startLane   = fetchReqPc.asBits.bits(3, 2).asUInt
    val rWords = Seq.tabulate(4)(k => io.axi.r.bits.data.bits(k * 32 + 31, k * 32).asUInt)
    val rBusErr = io.axi.r.bits.resp =/= 0.B(2)

    val rawDecoded = Seq.tabulate(4) { s =>
      val idxSum = (startLane + s.U(2)).asBits.bits(1, 0).asUInt
      val slotOk = (0.B(1) ## startLane.asBits).asUInt + s.U(3) < 4.U(3)
      val wSel   = Wire(UInt(32))
      wSel := rWords(0)
      for k <- 0 until 4 do
        when(idxSum === k.U(2)) { wSel := rWords(k) }
      val sPc = (fetchReqPc + (s * 4).U(64)).asBits.bits(63, 0).asUInt
      val sExecOk = regionCheck(parameter, sPc, 4.U(64), needExec = true, needRead = false, needWrite = false)
      DitDahA3Decode.decode(slotOk, sPc, wSel, rBusErr | !sExecOk)
    }

    // Enforce at most 1 branch per rename group by truncating before a second branch.
    val packValid = new Array[Referable[Bool]](4)
    var seenBr: Referable[Bool] = false.B
    var cutPrev: Referable[Bool] = false.B
    for s <- 0 until 4 do
      val secondBr = seenBr & rawDecoded(s).valid & rawDecoded(s).isBranch
      val cutHere  = cutPrev | secondBr
      packValid(s) = rawDecoded(s).valid & !cutHere
      seenBr  = seenBr | (packValid(s) & rawDecoded(s).isBranch)
      cutPrev = cutHere

    val packCount = Wire(UInt(3))
    packCount := 0.U(3)
    when(packValid(0)) { packCount := 1.U(3) }
    when(packValid(1)) { packCount := 2.U(3) }
    when(packValid(2)) { packCount := 3.U(3) }
    when(packValid(3)) { packCount := 4.U(3) }

    // -------------------------------------------------------------------------
    // Rename & Dispatch Wiring.
    // -------------------------------------------------------------------------
    val dispHasBranch = (0 until 4).map(i => fbValid & fbUops(i).valid & fbUops(i).isBranch).reduce(_ | _)
    val dispFire = fbValid & !trappedReg & !redirect &
      rename.io.canAlloc & rob.io.canAlloc &
      iq0.io.canEnq & iq1.io.canEnq &
      (!dispHasBranch | (brIq.io.canEnq & rename.io.ckptCanAlloc))

    for i <- 0 until 4 do
      rename.io.disp(i).valid    := fbValid & fbUops(i).valid
      rename.io.disp(i).rs1      := fbUops(i).rs1.asBits.bits(ab - 1, 0).asUInt
      rename.io.disp(i).rs2      := fbUops(i).rs2.asBits.bits(ab - 1, 0).asUInt
      rename.io.disp(i).rd       := fbUops(i).rd.asBits.bits(ab - 1, 0).asUInt
      rename.io.disp(i).writesRd := fbUops(i).writesRd
      rename.io.disp(i).isBranch := fbUops(i).isBranch
    rename.io.dispFire      := dispFire
    rename.io.branchResolve := branchResolve
    rename.io.branchRestore := branchSquash
    rename.io.trapFlush     := trapFlush

    for i <- 0 until 4 do
      rename.io.retire(i).valid    := rob.io.retire(i).valid & !rob.io.retire(i).trap
      rename.io.retire(i).rd       := rob.io.retire(i).rd.asBits.bits(ab - 1, 0).asUInt
      rename.io.retire(i).writesRd := rob.io.retire(i).writesRd
      rename.io.retire(i).pdst     := rob.io.retire(i).pdst
      rename.io.retire(i).oldPdst  := rob.io.retire(i).oldPdst

    // Intra-group RAW flags prevent reading stale PRF ready bits for freshly allocated pdsts.
    val src1Ready = Seq.tabulate(4) { i =>
      val raw =
        if i == 0 then false.B
        else (0 until i).map { j =>
          fbUops(j).valid & fbUops(j).writesRd & (fbUops(j).rd === fbUops(i).rs1) & (fbUops(i).rs1 =/= 0.U(5))
        }.reduce(_ | _)
      !fbUops(i).usesRs1 | (!raw & prfReadyRead(rename.io.dispOut(i).prs1))
    }
    val src2Ready = Seq.tabulate(4) { i =>
      val raw =
        if i == 0 then false.B
        else (0 until i).map { j =>
          fbUops(j).valid & fbUops(j).writesRd & (fbUops(j).rd === fbUops(i).rs2) & (fbUops(i).rs2 =/= 0.U(5))
        }.reduce(_ | _)
      !fbUops(i).usesRs2 | (!raw & prfReadyRead(rename.io.dispOut(i).prs2))
    }

    def makeIqPayload(lane: Int): Referable[IqEntryPayload] =
      val p = Wire(new IqEntryPayload(pb, rpb))
      p.robPtr   := rob.io.allocPtrs(lane)
      p.pc       := fbUops(lane).pc
      p.aluOp    := fbUops(lane).aluOp
      p.isWord   := fbUops(lane).isWord
      p.useImm   := fbUops(lane).useImm
      p.brOp     := fbUops(lane).brOp
      p.prs1     := rename.io.dispOut(lane).prs1
      p.prs2     := rename.io.dispOut(lane).prs2
      p.rdy1     := src1Ready(lane)
      p.rdy2     := src2Ready(lane)
      p.pdst     := rename.io.dispOut(lane).pdst
      p.writesRd := fbUops(lane).writesRd
      p.imm      := fbUops(lane).imm
      p

    // Distribute ALU lanes: even (0, 2) -> IntIQ0, odd (1, 3) -> IntIQ1; single branch -> BrIQ.
    val isAluLane    = Seq.tabulate(4)(i => fbValid & fbUops(i).valid & (fbUops(i).execUnit === DitDahA3Op.UnitAlu.U(2)))
    val isBrLane     = Seq.tabulate(4)(i => fbValid & fbUops(i).valid & (fbUops(i).execUnit === DitDahA3Op.UnitBr.U(2)))
    val lanePayloads = Seq.tabulate(4)(makeIqPayload)

    iq0.io.enqValid(0) := isAluLane(0)
    iq0.io.enqValid(1) := isAluLane(2)
    iq0.io.enqBits(0)  :<= lanePayloads(0)
    iq0.io.enqBits(1)  :<= lanePayloads(2)
    iq0.io.enqFire     := dispFire

    iq1.io.enqValid(0) := isAluLane(1)
    iq1.io.enqValid(1) := isAluLane(3)
    iq1.io.enqBits(0)  :<= lanePayloads(1)
    iq1.io.enqBits(1)  :<= lanePayloads(3)
    iq1.io.enqFire     := dispFire

    val brPayload = Wire(new IqEntryPayload(pb, rpb))
    brPayload :<= lanePayloads(0)
    for i <- 1 until 4 do
      when(isBrLane(i)) { brPayload :<= lanePayloads(i) }
    brIq.io.enqValid(0) := dispHasBranch
    brIq.io.enqValid(1) := false.B
    brIq.io.enqBits(0)  :<= brPayload
    brIq.io.enqBits(1)  :<= brPayload
    brIq.io.enqFire     := dispFire

    for iq <- Seq(iq0, iq1, brIq) do
      iq.io.flush        := trapFlush
      iq.io.branchSquash := branchSquash
      iq.io.robHead      := rob.io.headPtr
      iq.io.squashRobPtr := squashRobPtr
      iq.io.cdb(0).valid := alu0Fire & exAlu0.writesRd
      iq.io.cdb(0).pdst  := exAlu0.pdst
      iq.io.cdb(1).valid := alu1Fire & exAlu1.writesRd
      iq.io.cdb(1).pdst  := exAlu1.pdst
      iq.io.cdb(2).valid := bruFire & exBru.writesRd & !bruRes.trap
      iq.io.cdb(2).pdst  := exBru.pdst
      iq.io.cdb(3).valid := lsuWbValid & lsuWbWrRd & !lsuWbTrap
      iq.io.cdb(3).pdst  := lsuWbPdst

    // ROB allocation & writeback wiring.
    for i <- 0 until 4 do
      rob.io.alloc(i).valid       := fbValid & fbUops(i).valid
      rob.io.alloc(i).done        := fbUops(i).isSys | fbUops(i).trap
      rob.io.alloc(i).pc          := fbUops(i).pc
      rob.io.alloc(i).insn        := fbUops(i).insn
      rob.io.alloc(i).rd          := fbUops(i).rd
      rob.io.alloc(i).writesRd    := fbUops(i).writesRd
      rob.io.alloc(i).pdst        := rename.io.dispOut(i).pdst
      rob.io.alloc(i).oldPdst     := rename.io.dispOut(i).oldPdst
      rob.io.alloc(i).isBranch    := fbUops(i).isBranch
      rob.io.alloc(i).isLoad      := fbUops(i).isLoad
      rob.io.alloc(i).isStore     := fbUops(i).isStore
      rob.io.alloc(i).memSize     := fbUops(i).memSize
      rob.io.alloc(i).memUnsigned := fbUops(i).memUnsigned
      rob.io.alloc(i).prs1        := rename.io.dispOut(i).prs1
      rob.io.alloc(i).prs2        := rename.io.dispOut(i).prs2
      rob.io.alloc(i).usesRs1     := fbUops(i).usesRs1
      rob.io.alloc(i).usesRs2     := fbUops(i).usesRs2
      rob.io.alloc(i).imm         := fbUops(i).imm
      rob.io.alloc(i).trap        := fbUops(i).trap
      rob.io.alloc(i).trapCause   := fbUops(i).trapCause
      rob.io.alloc(i).trapTval    := fbUops(i).trapTval
    rob.io.allocCount   := fbCount
    rob.io.allocFire    := dispFire
    rob.io.branchSquash := branchSquash
    rob.io.squashRobPtr := squashRobPtr

    def clearWb(w: Ref[RobWbPort]): Unit =
      w.valid     := false.B
      w.robPtr    := 0.U(rpb)
      w.value     := 0.U(64)
      w.hasNextPc := false.B
      w.nextPc    := 0.U(64)
      w.trap      := false.B
      w.trapCause := 0.U(4)
      w.trapTval  := 0.U(64)
      w.memValid  := false.B
      w.memWrite  := false.B
      w.memAddr   := 0.U(64)
      w.memMask   := 0.U(8)
      w.memData   := 0.U(64)

    for w <- 0 until 4 do clearWb(rob.io.wb(w))
    rob.io.wb(0).valid  := alu0Fire
    rob.io.wb(0).robPtr := exAlu0.robPtr
    rob.io.wb(0).value  := exAlu0.writesRd.?(alu0Val, 0.U(64))

    rob.io.wb(1).valid  := alu1Fire
    rob.io.wb(1).robPtr := exAlu1.robPtr
    rob.io.wb(1).value  := exAlu1.writesRd.?(alu1Val, 0.U(64))

    rob.io.wb(2).valid     := bruFire
    rob.io.wb(2).robPtr    := exBru.robPtr
    rob.io.wb(2).value     := exBru.writesRd.?(bruRes.value, 0.U(64))
    rob.io.wb(2).hasNextPc := true.B
    rob.io.wb(2).nextPc    := bruRes.nextPc
    rob.io.wb(2).trap      := bruRes.trap
    rob.io.wb(2).trapCause := bruRes.trapCause
    rob.io.wb(2).trapTval  := bruRes.trapTval

    rob.io.wb(3).valid     := lsuWbValid
    rob.io.wb(3).robPtr    := lsuWbRobPtr
    rob.io.wb(3).value     := lsuWbWrRd.?(lsuWbValue, 0.U(64))
    rob.io.wb(3).trap      := lsuWbTrap
    rob.io.wb(3).trapCause := lsuWbCause
    rob.io.wb(3).trapTval  := lsuWbTval
    rob.io.wb(3).memValid  := lsuWbMemVal
    rob.io.wb(3).memWrite  := lsuWbMemWr
    rob.io.wb(3).memAddr   := lsuWbMemAddr
    rob.io.wb(3).memMask   := lsuWbMemMask
    rob.io.wb(3).memData   := lsuWbMemData

    // PRF wiring (8R4W).
    prf.io.readAddr(0) := iq0.io.issue.bits.prs1
    prf.io.readAddr(1) := iq0.io.issue.bits.prs2
    prf.io.readAddr(2) := iq1.io.issue.bits.prs1
    prf.io.readAddr(3) := iq1.io.issue.bits.prs2
    prf.io.readAddr(4) := brIq.io.issue.bits.prs1
    prf.io.readAddr(5) := brIq.io.issue.bits.prs2
    prf.io.readAddr(6) := headLsu.prs1
    prf.io.readAddr(7) := headLsu.prs2

    prf.io.write(0).valid := alu0Fire & exAlu0.writesRd
    prf.io.write(0).pdst  := exAlu0.pdst
    prf.io.write(0).data  := alu0Val

    prf.io.write(1).valid := alu1Fire & exAlu1.writesRd
    prf.io.write(1).pdst  := exAlu1.pdst
    prf.io.write(1).data  := alu1Val

    prf.io.write(2).valid := bruFire & exBru.writesRd & !bruRes.trap
    prf.io.write(2).pdst  := exBru.pdst
    prf.io.write(2).data  := bruRes.value

    prf.io.write(3).valid := lsuWbValid & lsuWbWrRd & !lsuWbTrap
    prf.io.write(3).pdst  := lsuWbPdst
    prf.io.write(3).data  := lsuWbValue

    for i <- 0 until 4 do
      prf.io.allocValid(i) := dispFire & fbUops(i).valid & fbUops(i).writesRd
      prf.io.allocPdst(i)  := rename.io.dispOut(i).pdst
    prf.io.freeReadyMask :<= rename.io.restoredFreeMask
    prf.io.restoreReady  := branchSquash
    prf.io.flushAll      := trapFlush

    // Issue -> Execute latches.
    iq0.io.issue.ready  := true.B
    iq1.io.issue.ready  := true.B
    brIq.io.issue.ready := true.B

    def latchEx(
      validReg: Reg[Bool],
      pipeReg: Reg[ExPipeReg],
      iss: Ref[Decoupled[IqEntryPayload]],
      r1: Referable[UInt],
      r2: Referable[UInt]
    ): Unit =
      val fire = iss.valid & iss.ready & !redirect
      validReg := fire
      when(fire) {
        pipeReg.valid    := true.B
        pipeReg.robPtr   := iss.bits.robPtr
        pipeReg.pc       := iss.bits.pc
        pipeReg.aluOp    := iss.bits.aluOp
        pipeReg.isWord   := iss.bits.isWord
        pipeReg.useImm   := iss.bits.useImm
        pipeReg.brOp     := iss.bits.brOp
        pipeReg.pdst     := iss.bits.pdst
        pipeReg.writesRd := iss.bits.writesRd
        pipeReg.op1      := r1
        pipeReg.op2      := r2
        pipeReg.imm      := iss.bits.imm
      }

    latchEx(exAlu0Valid, exAlu0, iq0.io.issue, prf.io.readData(0), prf.io.readData(1))
    latchEx(exAlu1Valid, exAlu1, iq1.io.issue, prf.io.readData(2), prf.io.readData(3))
    latchEx(exBruValid, exBru, brIq.io.issue, prf.io.readData(4), prf.io.readData(5))

    // Fetch buffer and IFU FSM updates.
    val fetchFaultUop = DitDahA3Decode.decode(true.B, fetchPc, 0.U(32), true.B)
    val zeroUop       = DitDahA3Decode.decode(false.B, 0.U(64), 0.U(32), false.B)

    when(dispFire) { fbValid := false.B }

    when(ifuArFire) {
      ifuArPending  := false.B
      fetchInFlight := true.B
    }
    when(ifuRFire) {
      fetchInFlight := false.B
      fetchDiscard  := false.B
      when(!fetchDiscard & !redirect & !trappedReg) {
        fbValid := true.B
        fbCount := packCount
        for s <- 0 until 4 do
          fbUops(s) :<= packValid(s).?(rawDecoded(s), zeroUop)
        val byteAdv = (0.B(59) ## packCount.asBits ## 0.B(2)).asUInt
        fetchPc := (fetchReqPc + byteAdv).asBits.bits(63, 0).asUInt
      }
    }

    when(trapFlush) {
      fbValid := false.B
      when(ifuArPending | (fetchInFlight & !ifuRFire)) { fetchDiscard := true.B }
    }.otherwise {
      when(branchSquash) {
        fbValid := false.B
        fetchPc := redirectPc
        when(ifuArPending | (fetchInFlight & !ifuRFire)) { fetchDiscard := true.B }
      }.otherwise {
        when(!trappedReg & !ifuArPending & !fetchInFlight & (!fbValid | dispFire)) {
          when(fetchExecOk) {
            ifuArPending := true.B
            ifuArAddrReg := (fetchPc.asBits.bits(paB - 1, 4) ## 0.B(4)).asUInt
            fetchReqPc   := fetchPc
            fetchDiscard := false.B
          }.otherwise {
            fbValid   := true.B
            fbCount   := 1.U(3)
            fbUops(0) :<= fetchFaultUop
            fbUops(1) :<= zeroUop
            fbUops(2) :<= zeroUop
            fbUops(3) :<= zeroUop
            fetchPc   := (fetchPc + 4.U(64)).asBits.bits(63, 0).asUInt
          }
        }
      }
    }

    // Status outputs.
    io.status.trapped := trappedReg
    io.status.busy    := !rob.io.empty | fbValid | fetchInFlight | ifuArPending | (lsuState =/= 0.U(3))

    // -------------------------------------------------------------------------
    // DV Retirement Probe Layer (emitted only when enableTrace = true).
    // -------------------------------------------------------------------------
    if parameter.enableTrace then
      val orderReg = RegInit(0.U(64))
      val retValid = rob.io.retireCount > 0.U(3)
      when(retValid) {
        orderReg := (orderReg + (0.B(61) ## rob.io.retireCount.asBits).asUInt).asBits.bits(63, 0).asUInt
      }

      def packLanes(f: Referable[RobRetireEntry] => Referable[Bits]): Referable[UInt] =
        (f(rob.io.retire(3)) ## f(rob.io.retire(2)) ## f(rob.io.retire(1)) ## f(rob.io.retire(0))).asUInt

      val pcPack    = packLanes(r => r.valid.?(r.pc.asBits, 0.B(64)))
      val insnPack  = packLanes(r => r.valid.?(r.insn.asBits, 0.B(32)))
      val npcPack   = packLanes(r => r.valid.?(r.nextPc.asBits, 0.B(64)))
      val rdPack    = packLanes(r => (r.valid & r.writesRd).?(r.rd.asBits, 0.B(5)))
      val rdWrPack  = packLanes(r => (r.valid & r.writesRd).asBits)
      val valPack   = packLanes(r => (r.valid & r.writesRd).?(r.value.asBits, 0.B(64)))
      val trapPack  = packLanes(r => (r.valid & r.trap).asBits)
      val causePack = packLanes(r => (r.valid & r.trap).?((0.B(60) ## r.trapCause.asBits), 0.B(64)))
      val tvalPack  = packLanes(r => (r.valid & r.trap).?(r.trapTval.asBits, 0.B(64)))

      layer("DV") {
        probe.valid.get       <== retValid
        probe.retireCount.get <== rob.io.retireCount
        probe.order.get       <== orderReg
        probe.pc.get          <== pcPack
        probe.instruction.get <== insnPack
        probe.nextPc.get      <== npcPack
        probe.rd.get          <== rdPack
        probe.rdWrite.get     <== rdWrPack
        probe.value.get       <== valPack
        probe.trap.get        <== trapPack
        probe.cause.get       <== causePack
        probe.tval.get        <== tvalPack
        probe.memValid.get    <== (rob.io.retire(0).valid & rob.io.retire(0).memValid)
        probe.memWrite.get    <== rob.io.retire(0).memWrite
        probe.memAddr.get     <== rob.io.retire(0).memAddr
        probe.memMask.get     <== rob.io.retire(0).memMask
        probe.memData.get     <== rob.io.retire(0).memData
      }
