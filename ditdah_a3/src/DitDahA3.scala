// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

class ExPipeReg(
  physBits: Int,
  robPtrBits: Int,
  ckptIdxBits: Int,
  ftqPtrBits: Int,
  lsuIdxBits: Int
) extends Bundle:
  val valid        = Aligned(Bool())
  val robPtr       = Aligned(UInt(robPtrBits))
  val pc           = Aligned(UInt(64))
  val insnLen2     = Aligned(Bool())
  val aluOp        = Aligned(UInt(4))
  val isWord       = Aligned(Bool())
  val useImm       = Aligned(Bool())
  val brOp         = Aligned(UInt(3))
  val isCondBranch = Aligned(Bool())
  val isCall       = Aligned(Bool())
  val isRet        = Aligned(Bool())
  val predTaken    = Aligned(Bool())
  val predTarget   = Aligned(UInt(64))
  val ckptId       = Aligned(UInt(ckptIdxBits))
  val ftqPtr       = Aligned(UInt(ftqPtrBits))
  val isStore      = Aligned(Bool())
  val memSize      = Aligned(UInt(2))
  val lsuIdx       = Aligned(UInt(lsuIdxBits))
  val pdst         = Aligned(UInt(physBits))
  val writesRd     = Aligned(Bool())
  val op1          = Aligned(UInt(64))
  val op2          = Aligned(UInt(64))
  val imm          = Aligned(UInt(64))

@generator
object DitDahA3Module extends Generator[DitDahA3Parameter, DitDahA3Layers, DitDahA3Interface, DitDahA3Probe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3"

  private def zeroExt(x: Referable[UInt], srcW: Int, dstW: Int)(using
    Arena, Context, Block, InstanceContext
  ): Referable[UInt] =
    if dstW == srcW then x else (0.B(dstW - srcW) ## x.asBits).asUInt

  private def regionCheck(
    parameter: DitDahA3Parameter,
    addr: Referable[UInt],
    byteLen: Referable[UInt],
    needRead: Boolean,
    needWrite: Boolean
  )(using Arena, Context, Block, InstanceContext): Referable[Bool] =
    val endAddr = (addr + byteLen).asBits.bits(63, 0).asUInt
    val noWrap  = endAddr >= addr
    val hits = parameter.memoryRegions.filter { r =>
      (!needRead || r.readable) && (!needWrite || r.writable)
    }.map[Referable[Bool]] { r =>
      val baseU = r.base.U(64)
      val limU  = (r.base + r.size).U(64)
      noWrap & (addr >= baseU) & (endAddr <= limU)
    }
    if hits.isEmpty then false.B else hits.reduce(_ | _)

  private def regionCacheable(
    parameter: DitDahA3Parameter,
    addr: Referable[UInt],
    byteLen: Referable[UInt]
  )(using Arena, Context, Block, InstanceContext): Referable[Bool] =
    val endAddr = (addr + byteLen).asBits.bits(63, 0).asUInt
    val noWrap  = endAddr >= addr
    val hits = parameter.memoryRegions.filter(r => r.dataCacheable && !r.device).map[Referable[Bool]] { r =>
      val baseU = r.base.U(64)
      val limU  = (r.base + r.size).U(64)
      noWrap & (addr >= baseU) & (endAddr <= limU)
    }
    if hits.isEmpty then false.B else hits.reduce(_ | _)

  private def wireAxiArbiter(
    parameter: DitDahA3Parameter,
    axi: Ref[AxiMasterBundle],
    dcAxi: Ref[AxiMasterBundle],
    feIo: Interface[DitDahA3FrontendIO]
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope): Unit =
    val dcArValid  = dcAxi.ar.valid
    val ifuArValid = feIo.ifuArValid
    val arLockReg  = RegInit(0.U(2))
    val pickDcAr   = (arLockReg === 2.U(2)) | ((arLockReg === 0.U(2)) & dcArValid)
    val pickIfuAr  = (arLockReg === 1.U(2)) | ((arLockReg === 0.U(2)) & !dcArValid & ifuArValid)

    axi.ar.valid        := pickDcAr | pickIfuAr
    axi.ar.bits.addr    := pickDcAr.?(dcAxi.ar.bits.addr, feIo.ifuArAddr)
    axi.ar.bits.id      := pickDcAr.?(1.U(parameter.axiIdBits), 0.U(parameter.axiIdBits))
    axi.ar.bits.len     := pickDcAr.?(dcAxi.ar.bits.len, 0.U(8))
    axi.ar.bits.size    := pickDcAr.?(dcAxi.ar.bits.size, 4.U(3))
    axi.ar.bits.burst   := pickDcAr.?(dcAxi.ar.bits.burst, 1.B(2))
    dcAxi.ar.ready      := pickDcAr & axi.ar.ready
    feIo.ifuArReady     := pickIfuAr & axi.ar.ready

    when(axi.ar.valid & !axi.ar.ready) {
      arLockReg := pickDcAr.?(2.U(2), 1.U(2))
    }.otherwise {
      when(axi.ar.valid & axi.ar.ready) { arLockReg := 0.U(2) }
    }

    val rIsIfu = axi.r.bits.id === 0.U(parameter.axiIdBits)
    val rIsDc  = axi.r.bits.id === 1.U(parameter.axiIdBits)
    axi.r.ready         := rIsIfu.?(true.B, dcAxi.r.ready)
    dcAxi.r.valid       := axi.r.valid & rIsDc
    dcAxi.r.bits.data   := axi.r.bits.data
    dcAxi.r.bits.id     := 0.U(parameter.axiIdBits)
    dcAxi.r.bits.resp   := axi.r.bits.resp
    dcAxi.r.bits.last   := axi.r.bits.last
    feIo.ifuRFire       := axi.r.valid & rIsIfu
    feIo.ifuRData       := axi.r.bits.data
    feIo.ifuRResp       := axi.r.bits.resp

    axi.aw.valid        := dcAxi.aw.valid
    axi.aw.bits.addr    := dcAxi.aw.bits.addr
    axi.aw.bits.id      := 1.U(parameter.axiIdBits)
    axi.aw.bits.len     := dcAxi.aw.bits.len
    axi.aw.bits.size    := dcAxi.aw.bits.size
    axi.aw.bits.burst   := dcAxi.aw.bits.burst
    dcAxi.aw.ready      := axi.aw.ready

    axi.w.valid         := dcAxi.w.valid
    axi.w.bits.data     := dcAxi.w.bits.data
    axi.w.bits.strb     := dcAxi.w.bits.strb
    axi.w.bits.last     := dcAxi.w.bits.last
    dcAxi.w.ready       := axi.w.ready

    dcAxi.b.valid       := axi.b.valid & (axi.b.bits.id === 1.U(parameter.axiIdBits))
    dcAxi.b.bits.id     := 0.U(parameter.axiIdBits)
    dcAxi.b.bits.resp   := axi.b.bits.resp
    axi.b.ready         := dcAxi.b.ready

  private def wireCacheMux(
    amoIo: Interface[DitDahA3AtomicIO],
    lsqIo: Interface[DitDahA3LsqIO],
    dcIo: Interface[DitDahA3DCacheIO]
  )(using Arena, Context, Block, InstanceContext): Unit =
    val amoOwns = amoIo.ownsCache
    dcIo.req.valid         := amoOwns.?(amoIo.memReq.valid, lsqIo.memReq.valid)
    dcIo.req.bits.isWrite  := amoOwns.?(amoIo.memReq.bits.isWrite, lsqIo.memReq.bits.isWrite)
    dcIo.req.bits.uncached := amoOwns.?(amoIo.memReq.bits.uncached, lsqIo.memReq.bits.uncached)
    dcIo.req.bits.addr     := amoOwns.?(amoIo.memReq.bits.addr, lsqIo.memReq.bits.addr)
    dcIo.req.bits.size     := amoOwns.?(amoIo.memReq.bits.size, lsqIo.memReq.bits.size)
    dcIo.req.bits.wmask    := amoOwns.?(amoIo.memReq.bits.wmask, lsqIo.memReq.bits.wmask)
    dcIo.req.bits.wdata    := amoOwns.?(amoIo.memReq.bits.wdata, lsqIo.memReq.bits.wdata)
    dcIo.req.bits.reqId    := amoOwns.?(amoIo.memReq.bits.reqId, lsqIo.memReq.bits.reqId)

    amoIo.memReq.ready        := amoOwns & dcIo.req.ready
    amoIo.memResp.valid       := amoOwns & dcIo.resp.valid
    amoIo.memResp.bits        :<= dcIo.resp.bits
    lsqIo.memReq.ready        := !amoOwns & dcIo.req.ready
    lsqIo.memResp.valid       := !amoOwns & dcIo.resp.valid
    lsqIo.memResp.bits.isWrite  := dcIo.resp.bits.isWrite
    lsqIo.memResp.bits.reqId    := dcIo.resp.bits.reqId
    lsqIo.memResp.bits.rdata    := dcIo.resp.bits.rdata
    lsqIo.memResp.bits.busError := dcIo.resp.bits.busError
    dcIo.resp.ready           := amoOwns.?(amoIo.memResp.ready, lsqIo.memResp.ready)
    dcIo.flushReq             := false.B

  private def wireAguPort(
    parameter: DitDahA3Parameter,
    aguPort: Ref[LsqAguInput],
    fire: Referable[Bool],
    ex: Reg[ExPipeReg]
  )(using Arena, Context, Block, InstanceContext): Unit =
    val effAddr = (ex.op1 + ex.imm).asBits.bits(63, 0).asUInt
    val bLen    = Wire(UInt(64))
    bLen := 1.U(64)
    when(ex.memSize === 1.U(2)) { bLen := 2.U(64) }
    when(ex.memSize === 2.U(2)) { bLen := 4.U(64) }
    when(ex.memSize === 3.U(2)) { bLen := 8.U(64) }
    val mis = ((ex.memSize === 1.U(2)) & effAddr.asBits.bit(0)) |
      ((ex.memSize === 2.U(2)) & (effAddr.asBits.bits(1, 0) =/= 0.B(2))) |
      ((ex.memSize === 3.U(2)) & (effAddr.asBits.bits(2, 0) =/= 0.B(3)))
    val rdPerm  = regionCheck(parameter, effAddr, bLen, needRead = true, needWrite = false)
    val wrPerm  = regionCheck(parameter, effAddr, bLen, needRead = false, needWrite = true)
    val permOk  = ex.isStore.?(wrPerm, rdPerm)
    val cacheOk = regionCacheable(parameter, effAddr, bLen)
    aguPort.valid       := fire
    aguPort.isStore     := ex.isStore
    aguPort.qIdx        := ex.lsuIdx
    aguPort.addr        := effAddr
    aguPort.wdata       := ex.op2
    aguPort.hasData     := true.B
    aguPort.misaligned  := mis
    aguPort.accessFault := !mis & !permOk
    aguPort.uncached    := !cacheOk

  private def wireRobAlloc(
    fbValid: Referable[Bool],
    fbCount: Referable[UInt],
    fbUops: Ref[Vec[DecodedUop]],
    renIo: Interface[DitDahA3RenameIO],
    robIo: Interface[DitDahA3RobIO],
    lsqIo: Interface[DitDahA3LsqIO],
    dispFire: Referable[Bool],
    branchSquash: Referable[Bool],
    squashRobPtr: Referable[UInt],
    dcBusy: Referable[Bool]
  )(using Arena, Context, Block, InstanceContext): Unit =
    for i <- 0 until 4 do
      robIo.alloc(i).valid       := fbValid & fbUops(i).valid
      robIo.alloc(i).done        := fbUops(i).isSys | fbUops(i).trap
      robIo.alloc(i).pc          := fbUops(i).pc
      robIo.alloc(i).insn        := fbUops(i).insn
      robIo.alloc(i).insnLen2    := fbUops(i).insnLen2
      robIo.alloc(i).ftqEnd      := fbUops(i).ftqEnd
      robIo.alloc(i).rd          := fbUops(i).rd
      robIo.alloc(i).writesRd    := fbUops(i).writesRd
      robIo.alloc(i).pdst        := renIo.dispOut(i).pdst
      robIo.alloc(i).oldPdst     := renIo.dispOut(i).oldPdst
      robIo.alloc(i).isBranch    := fbUops(i).isBranch
      robIo.alloc(i).isLoad      := fbUops(i).isLoad
      robIo.alloc(i).isStore     := fbUops(i).isStore
      robIo.alloc(i).isFence     := fbUops(i).isFence
      robIo.alloc(i).isAtomic    := fbUops(i).isAtomic
      robIo.alloc(i).amoOp       := fbUops(i).amoOp
      robIo.alloc(i).memSize     := fbUops(i).memSize
      robIo.alloc(i).memUnsigned := fbUops(i).memUnsigned
      robIo.alloc(i).prs1        := renIo.dispOut(i).prs1
      robIo.alloc(i).prs2        := renIo.dispOut(i).prs2
      robIo.alloc(i).usesRs1     := fbUops(i).usesRs1
      robIo.alloc(i).usesRs2     := fbUops(i).usesRs2
      robIo.alloc(i).imm         := fbUops(i).imm
      robIo.alloc(i).trap        := fbUops(i).trap
      robIo.alloc(i).trapCause   := fbUops(i).trapCause
      robIo.alloc(i).trapTval    := fbUops(i).trapTval
    robIo.allocCount     := fbCount
    robIo.allocFire      := dispFire
    robIo.branchSquash   := branchSquash
    robIo.squashRobPtr   := squashRobPtr
    robIo.memViolation   := lsqIo.memViolation
    robIo.violRobPtr     := lsqIo.violRobPtr
    robIo.fenceCanRetire := lsqIo.memIdle & !dcBusy

  private def wireRenameAndLsq(
    parameter: DitDahA3Parameter,
    fbValid: Referable[Bool],
    fbUops: Ref[Vec[DecodedUop]],
    renIo: Interface[DitDahA3RenameIO],
    robIo: Interface[DitDahA3RobIO],
    lsqIo: Interface[DitDahA3LsqIO],
    dispFire: Referable[Bool],
    branchResolve: Referable[Bool],
    branchSquash: Referable[Bool],
    squashRobPtr: Referable[UInt],
    bruCkptId: Referable[UInt],
    coreFlush: Referable[Bool],
    amoBusy: Referable[Bool]
  )(using Arena, Context, Block, InstanceContext): Unit =
    val ab  = parameter.archRegBits
    val rpb = parameter.robPtrBits
    val dispBranchRobPtr = Wire(UInt(rpb))
    dispBranchRobPtr := robIo.allocPtrs(0)
    for i <- 1 until 4 do
      when(fbValid & fbUops(i).valid & fbUops(i).isBranch) { dispBranchRobPtr := robIo.allocPtrs(i) }

    for i <- 0 until 4 do
      renIo.disp(i).valid    := fbValid & fbUops(i).valid
      renIo.disp(i).rs1      := fbUops(i).rs1.asBits.bits(ab - 1, 0).asUInt
      renIo.disp(i).rs2      := fbUops(i).rs2.asBits.bits(ab - 1, 0).asUInt
      renIo.disp(i).rd       := fbUops(i).rd.asBits.bits(ab - 1, 0).asUInt
      renIo.disp(i).writesRd := fbUops(i).writesRd
      renIo.disp(i).isBranch := fbUops(i).isBranch

      renIo.retire(i).valid    := robIo.retire(i).valid & !robIo.retire(i).trap
      renIo.retire(i).rd       := robIo.retire(i).rd.asBits.bits(ab - 1, 0).asUInt
      renIo.retire(i).writesRd := robIo.retire(i).writesRd
      renIo.retire(i).pdst     := robIo.retire(i).pdst
      renIo.retire(i).oldPdst  := robIo.retire(i).oldPdst

      lsqIo.alloc(i).valid       := fbValid & fbUops(i).valid
      lsqIo.alloc(i).isLoad      := fbUops(i).isLoad
      lsqIo.alloc(i).isStore     := fbUops(i).isStore
      lsqIo.alloc(i).robPtr      := robIo.allocPtrs(i)
      lsqIo.alloc(i).pdst        := renIo.dispOut(i).pdst
      lsqIo.alloc(i).writesRd    := fbUops(i).writesRd
      lsqIo.alloc(i).memSize     := fbUops(i).memSize
      lsqIo.alloc(i).memUnsigned := fbUops(i).memUnsigned
      lsqIo.retireValid(i)       := robIo.retire(i).valid & !robIo.retire(i).trap
      lsqIo.retireRobPtr(i)      := robIo.retireRobPtr(i)

    renIo.dispFire         := dispFire
    renIo.dispBranchRobPtr := dispBranchRobPtr
    renIo.robHead          := robIo.headPtr
    renIo.branchResolve    := branchResolve
    renIo.resolveCkptId    := bruCkptId
    renIo.branchRestore    := branchSquash
    renIo.restoreCkptId    := bruCkptId
    renIo.squashRobPtr     := squashRobPtr
    renIo.trapFlush        := coreFlush

    lsqIo.allocFire     := dispFire
    lsqIo.robHead       := robIo.headPtr
    lsqIo.retireTrap    := robIo.retireTrap
    lsqIo.fenceWait     := robIo.hasBarrier | amoBusy
    lsqIo.barrierRobPtr := robIo.hasBarrier.?(robIo.barrierRobPtr, robIo.headPtr)
    lsqIo.branchSquash  := branchSquash
    lsqIo.squashRobPtr := squashRobPtr
    lsqIo.trapFlush    := coreFlush

  private def wireIssueQueues(
    parameter: DitDahA3Parameter,
    fbValid: Referable[Bool],
    fbUops: Ref[Vec[DecodedUop]],
    dispHasBranch: Referable[Bool],
    dispFire: Referable[Bool],
    renIo: Interface[DitDahA3RenameIO],
    robIo: Interface[DitDahA3RobIO],
    lsqIo: Interface[DitDahA3LsqIO],
    prfReadyMask: Ref[Vec[Bool]],
    iqs: Seq[Interface[DitDahA3IssueQueueIO]],
    coreFlush: Referable[Bool],
    branchSquash: Referable[Bool],
    squashRobPtr: Referable[UInt],
    cdbValids: Seq[Referable[Bool]],
    cdbPdsts: Seq[Referable[UInt]]
  )(using Arena, Context, Block, InstanceContext): Unit =
    val physN   = parameter.intPrfEntries
    val pb      = parameter.physRegBits
    val rpb     = parameter.robPtrBits
    val cb      = parameter.ckptIdxBits
    val ftqPtrB = parameter.ftqPtrBits
    val lqIdxB  = parameter.lqIdxBits
    val sqIdxB  = parameter.sqIdxBits
    val lsuIdxB = math.max(lqIdxB, sqIdxB)

    def prfReady(preg: Referable[UInt]): Referable[Bool] =
      val r = Wire(Bool())
      r := true.B
      for p <- 1 until physN do when(preg === p.U(pb)) { r := prfReadyMask(p) }
      r

    val src1Ready = Seq.tabulate(4) { i =>
      val raw =
        if i == 0 then false.B
        else (0 until i).map[Referable[Bool]] { j =>
          fbUops(j).valid & fbUops(j).writesRd & (fbUops(j).rd === fbUops(i).rs1) & (fbUops(i).rs1 =/= 0.U(5))
        }.reduce(_ | _)
      !fbUops(i).usesRs1 | (!raw & prfReady(renIo.dispOut(i).prs1))
    }
    val src2Ready = Seq.tabulate(4) { i =>
      val raw =
        if i == 0 then false.B
        else (0 until i).map[Referable[Bool]] { j =>
          fbUops(j).valid & fbUops(j).writesRd & (fbUops(j).rd === fbUops(i).rs2) & (fbUops(i).rs2 =/= 0.U(5))
        }.reduce(_ | _)
      !fbUops(i).usesRs2 | (!raw & prfReady(renIo.dispOut(i).prs2))
    }

    val lanePayloads = Seq.tabulate(4) { lane =>
      val p = Wire(new IqEntryPayload(pb, rpb, cb, ftqPtrB, lsuIdxB))
      p.robPtr       := robIo.allocPtrs(lane)
      p.pc           := fbUops(lane).pc
      p.insnLen2     := fbUops(lane).insnLen2
      p.aluOp        := fbUops(lane).aluOp
      p.isWord       := fbUops(lane).isWord
      p.useImm       := fbUops(lane).useImm
      p.brOp         := fbUops(lane).brOp
      p.isCondBranch := fbUops(lane).isCondBranch
      p.isCall       := fbUops(lane).isCall
      p.isRet        := fbUops(lane).isRet
      p.predTaken    := fbUops(lane).predTaken
      p.predTarget   := fbUops(lane).predTarget
      p.ckptId       := renIo.allocCkptId
      p.ftqPtr       := fbUops(lane).ftqPtr
      p.isStore      := fbUops(lane).isStore
      p.memSize      := fbUops(lane).memSize
      p.memUnsigned  := fbUops(lane).memUnsigned
      p.lsuIdx       := fbUops(lane).isStore.?(
        zeroExt(lsqIo.allocSqIdx(lane), sqIdxB, lsuIdxB),
        zeroExt(lsqIo.allocLqIdx(lane), lqIdxB, lsuIdxB)
      )
      p.prs1     := renIo.dispOut(lane).prs1
      p.prs2     := renIo.dispOut(lane).prs2
      p.rdy1     := src1Ready(lane)
      p.rdy2     := src2Ready(lane)
      p.pdst     := renIo.dispOut(lane).pdst
      p.writesRd := fbUops(lane).writesRd
      p.imm      := fbUops(lane).imm
      p
    }

    val isAluLane = Seq.tabulate(4)(i => fbValid & fbUops(i).valid & (fbUops(i).execUnit === DitDahA3Op.UnitAlu.U(2)))
    val isBrLane  = Seq.tabulate(4)(i => fbValid & fbUops(i).valid & (fbUops(i).execUnit === DitDahA3Op.UnitBr.U(2)))
    val isLsuLane = Seq.tabulate(4)(i => fbValid & fbUops(i).valid & (fbUops(i).execUnit === DitDahA3Op.UnitLsu.U(2)))

    val Seq(iq0Io, iq1Io, brIqIo, lsuIq0Io, lsuIq1Io) = iqs
    iq0Io.enqValid(0) := isAluLane(0); iq0Io.enqValid(1) := isAluLane(2)
    iq0Io.enqBits(0)  :<= lanePayloads(0); iq0Io.enqBits(1) :<= lanePayloads(2); iq0Io.enqFire := dispFire
    iq1Io.enqValid(0) := isAluLane(1); iq1Io.enqValid(1) := isAluLane(3)
    iq1Io.enqBits(0)  :<= lanePayloads(1); iq1Io.enqBits(1) :<= lanePayloads(3); iq1Io.enqFire := dispFire
    lsuIq0Io.enqValid(0) := isLsuLane(0); lsuIq0Io.enqValid(1) := isLsuLane(2)
    lsuIq0Io.enqBits(0)  :<= lanePayloads(0); lsuIq0Io.enqBits(1) :<= lanePayloads(2); lsuIq0Io.enqFire := dispFire
    lsuIq1Io.enqValid(0) := isLsuLane(1); lsuIq1Io.enqValid(1) := isLsuLane(3)
    lsuIq1Io.enqBits(0)  :<= lanePayloads(1); lsuIq1Io.enqBits(1) :<= lanePayloads(3); lsuIq1Io.enqFire := dispFire

    val brPayload = Wire(new IqEntryPayload(pb, rpb, cb, ftqPtrB, lsuIdxB))
    brPayload :<= lanePayloads(0)
    for i <- 1 until 4 do when(isBrLane(i)) { brPayload :<= lanePayloads(i) }
    brIqIo.enqValid(0) := dispHasBranch; brIqIo.enqValid(1) := false.B
    brIqIo.enqBits(0)  :<= brPayload; brIqIo.enqBits(1) :<= brPayload; brIqIo.enqFire := dispFire

    for iq <- iqs do
      iq.inOrderOnly  := false.B
      iq.flush        := coreFlush
      iq.branchSquash := branchSquash
      iq.robHead      := robIo.headPtr
      iq.squashRobPtr := squashRobPtr
      for c <- 0 until 4 do
        iq.cdb(c).valid := cdbValids(c)
        iq.cdb(c).pdst  := cdbPdsts(c)

  private def wireDvProbe(
    parameter: DitDahA3Parameter,
    robIo: Interface[DitDahA3RobIO],
    probe: ProbeInterface[DitDahA3Probe]
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope, Seq[LayerTree]): Unit =
    if parameter.enableTrace then
      val orderReg = RegInit(0.U(64))
      val retValid = robIo.retireCount > 0.U(3)
      when(retValid) {
        orderReg := (orderReg + (0.B(61) ## robIo.retireCount.asBits).asUInt).asBits.bits(63, 0).asUInt
      }

      def packLanes(f: Referable[RobRetireEntry] => Referable[Bits]): Referable[UInt] =
        (f(robIo.retire(3)) ## f(robIo.retire(2)) ## f(robIo.retire(1)) ## f(robIo.retire(0))).asUInt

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
        probe.retireCount.get <== robIo.retireCount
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
        probe.memValid.get    <== (robIo.retire(0).valid & robIo.retire(0).memValid)
        probe.memWrite.get    <== robIo.retire(0).memWrite
        probe.memAddr.get     <== robIo.retire(0).memAddr
        probe.memMask.get     <== robIo.retire(0).memMask
        probe.memData.get     <== robIo.retire(0).memData
      }

  private def latchEx(
    validReg: Reg[Bool],
    pipeReg: Reg[ExPipeReg],
    iss: Ref[Decoupled[IqEntryPayload]],
    r1: Referable[UInt],
    r2: Referable[UInt],
    redirect: Referable[Bool]
  )(using Arena, Context, Block, InstanceContext): Unit =
    val fire = iss.valid & iss.ready & !redirect
    validReg := fire
    when(fire) {
      pipeReg.valid        := true.B
      pipeReg.robPtr       := iss.bits.robPtr
      pipeReg.pc           := iss.bits.pc
      pipeReg.insnLen2     := iss.bits.insnLen2
      pipeReg.aluOp        := iss.bits.aluOp
      pipeReg.isWord       := iss.bits.isWord
      pipeReg.useImm       := iss.bits.useImm
      pipeReg.brOp         := iss.bits.brOp
      pipeReg.isCondBranch := iss.bits.isCondBranch
      pipeReg.isCall       := iss.bits.isCall
      pipeReg.isRet        := iss.bits.isRet
      pipeReg.predTaken    := iss.bits.predTaken
      pipeReg.predTarget   := iss.bits.predTarget
      pipeReg.ckptId       := iss.bits.ckptId
      pipeReg.ftqPtr       := iss.bits.ftqPtr
      pipeReg.isStore      := iss.bits.isStore
      pipeReg.memSize      := iss.bits.memSize
      pipeReg.lsuIdx       := iss.bits.lsuIdx
      pipeReg.pdst         := iss.bits.pdst
      pipeReg.writesRd     := iss.bits.writesRd
      pipeReg.op1          := r1
      pipeReg.op2          := r2
      pipeReg.imm          := iss.bits.imm
    }

  def architecture(parameter: DitDahA3Parameter) =
    parameter.validateRtl()
    require(parameter.archRegs == 32, "Top-level DitDahA3 requires archRegs == 32")
    val io    = summon[Interface[DitDahA3Interface]]
    val probe = summon[ProbeInterface[DitDahA3Probe]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val physN   = parameter.intPrfEntries
    val pb      = parameter.physRegBits
    val rpb     = parameter.robPtrBits
    val cb      = parameter.ckptIdxBits
    val ftqPtrB = parameter.ftqPtrBits
    val lsuIdxB = math.max(parameter.lqIdxBits, parameter.sqIdxBits)

    val frontend = DitDahA3Frontend.instantiate(parameter)
    val rename   = DitDahA3Rename.instantiate(parameter)
    val rob      = DitDahA3Rob.instantiate(parameter)
    val iq0      = DitDahA3IssueQueue.instantiate(parameter)
    val iq1      = DitDahA3IssueQueue.instantiate(parameter)
    val brIq     = DitDahA3IssueQueue.instantiate(parameter)
    val lsuIq0   = DitDahA3IssueQueue.instantiate(parameter)
    val lsuIq1   = DitDahA3IssueQueue.instantiate(parameter)
    val prf      = DitDahA3Prf.instantiate(parameter)
    val lsq      = DitDahA3Lsq.instantiate(parameter)
    val dcache   = DitDahA3DCache.instantiate(parameter)
    val atomic   = DitDahA3Atomic.instantiate(parameter)

    for sub <- Seq(
      frontend.io.clock, rename.io.clock, rob.io.clock,
      iq0.io.clock, iq1.io.clock, brIq.io.clock, lsuIq0.io.clock, lsuIq1.io.clock,
      prf.io.clock, lsq.io.clock, dcache.io.clock, atomic.io.clock
    ) do sub := io.clock
    for sub <- Seq(
      frontend.io.reset, rename.io.reset, rob.io.reset,
      iq0.io.reset, iq1.io.reset, brIq.io.reset, lsuIq0.io.reset, lsuIq1.io.reset,
      prf.io.reset, lsq.io.reset, dcache.io.reset, atomic.io.reset
    ) do sub := io.reset

    val trappedReg    = RegInit(false.B)
    val trapFlush     = rob.io.trapFlush
    val replayFlush   = rob.io.replayFlush
    val coreFlush     = trapFlush | replayFlush
    val branchSquash  = Wire(Bool())
    val branchResolve = Wire(Bool())
    val squashRobPtr  = Wire(UInt(rpb))
    val redirectPc    = Wire(UInt(64))
    val redirect      = coreFlush | branchSquash
    when(trapFlush) { trappedReg := true.B }

    val exAlu0      = Reg(new ExPipeReg(pb, rpb, cb, ftqPtrB, lsuIdxB))
    val exAlu1      = Reg(new ExPipeReg(pb, rpb, cb, ftqPtrB, lsuIdxB))
    val exBru       = Reg(new ExPipeReg(pb, rpb, cb, ftqPtrB, lsuIdxB))
    val exAgu0      = Reg(new ExPipeReg(pb, rpb, cb, ftqPtrB, lsuIdxB))
    val exAgu1      = Reg(new ExPipeReg(pb, rpb, cb, ftqPtrB, lsuIdxB))
    val exAlu0Valid = RegInit(false.B)
    val exAlu1Valid = RegInit(false.B)
    val exBruValid  = RegInit(false.B)
    val exAgu0Valid = RegInit(false.B)
    val exAgu1Valid = RegInit(false.B)

    val bruRes = DitDahA3IntPipes.evalBru(
      exBru.brOp, exBru.pc, exBru.insnLen2, parameter.enableC,
      exBru.predTaken, exBru.predTarget, exBru.op1, exBru.op2, exBru.imm
    )
    val bruFire = exBruValid & !coreFlush
    branchSquash  := bruFire & bruRes.mispredicted
    branchResolve := bruFire & !bruRes.mispredicted
    squashRobPtr  := exBru.robPtr
    redirectPc    := bruRes.nextPc

    def isYounger(ptr: Referable[UInt]): Referable[Bool] =
      ((ptr - rob.io.headPtr).asBits.bits(rpb - 1, 0).asUInt) >
        ((squashRobPtr - rob.io.headPtr).asBits.bits(rpb - 1, 0).asUInt)

    val alu0Fire = exAlu0Valid & !coreFlush & !(branchSquash & isYounger(exAlu0.robPtr))
    val alu1Fire = exAlu1Valid & !coreFlush & !(branchSquash & isYounger(exAlu1.robPtr))
    val agu0Fire = exAgu0Valid & !coreFlush & !(branchSquash & isYounger(exAgu0.robPtr))
    val agu1Fire = exAgu1Valid & !coreFlush & !(branchSquash & isYounger(exAgu1.robPtr))

    val alu0Val = DitDahA3IntPipes.evalAlu(exAlu0.aluOp, exAlu0.isWord, exAlu0.useImm, exAlu0.pc, exAlu0.op1, exAlu0.op2, exAlu0.imm)
    val alu1Val = DitDahA3IntPipes.evalAlu(exAlu1.aluOp, exAlu1.isWord, exAlu1.useImm, exAlu1.pc, exAlu1.op1, exAlu1.op2, exAlu1.imm)

    wireAguPort(parameter, lsq.io.agu(0), agu0Fire, exAgu0)
    wireAguPort(parameter, lsq.io.agu(1), agu1Fire, exAgu1)
    wireCacheMux(atomic.io, lsq.io, dcache.io)
    wireAxiArbiter(parameter, io.axi, dcache.io.axi, frontend.io)

    // Head-of-ROB RV64A Atomic control.
    def prfReadyRead(preg: Referable[UInt]): Referable[Bool] =
      val r = Wire(Bool())
      r := true.B
      for p <- 1 until physN do when(preg === p.U(pb)) { r := prf.io.readyMask(p) }
      r
    val headLsu    = rob.io.headLsu
    val amoRdy1    = !headLsu.usesRs1 | prfReadyRead(headLsu.prs1)
    val amoRdy2    = !headLsu.usesRs2 | prfReadyRead(headLsu.prs2)
    val amoWantPrf = !atomic.io.busy & headLsu.valid & !coreFlush & !trappedReg &
      lsq.io.memIdle & !dcache.io.busy
    atomic.io.headLsu       :<= headLsu
    atomic.io.op1           := prf.io.readData(8)
    atomic.io.op2           := prf.io.readData(9)
    atomic.io.start         := amoWantPrf & amoRdy1 & amoRdy2
    atomic.io.coreFlush     := coreFlush
    atomic.io.trapFlush     := trapFlush
    atomic.io.retStoreValid := rob.io.retire(0).valid & !rob.io.retire(0).trap &
      rob.io.retire(0).memValid & rob.io.retire(0).memWrite
    atomic.io.retStoreAddr  := rob.io.retire(0).memAddr
    atomic.io.lsqWbValid    := lsq.io.wb.valid

    val lsuWbValid   = lsq.io.wb.valid | atomic.io.wb.valid
    val lsuWbRobPtr  = lsq.io.wb.valid.?(lsq.io.wb.robPtr, atomic.io.wb.robPtr)
    val lsuWbPdst    = lsq.io.wb.valid.?(lsq.io.wb.pdst, atomic.io.wb.pdst)
    val lsuWbWrRd    = lsq.io.wb.valid.?(lsq.io.wb.writesRd, atomic.io.wb.writesRd)
    val lsuWbValue   = lsq.io.wb.valid.?(lsq.io.wb.value, atomic.io.wb.value)
    val lsuWbTrap    = lsq.io.wb.valid.?(lsq.io.wb.trap, atomic.io.wb.trap)
    val lsuWbCause   = lsq.io.wb.valid.?(lsq.io.wb.trapCause, atomic.io.wb.trapCause)
    val lsuWbTval    = lsq.io.wb.valid.?(lsq.io.wb.trapTval, atomic.io.wb.trapTval)
    val lsuWbMemVal  = lsq.io.wb.valid.?(lsq.io.wb.memValid, atomic.io.wb.memValid)
    val lsuWbMemWr   = lsq.io.wb.valid.?(lsq.io.wb.memWrite, atomic.io.wb.memWrite)
    val lsuWbMemAddr = lsq.io.wb.valid.?(lsq.io.wb.memAddr, atomic.io.wb.memAddr)
    val lsuWbMemMask = lsq.io.wb.valid.?(lsq.io.wb.memMask, atomic.io.wb.memMask)
    val lsuWbMemData = lsq.io.wb.valid.?(lsq.io.wb.memData, atomic.io.wb.memData)

    val fbValid = frontend.io.fbValid
    val fbCount = frontend.io.fbCount
    val fbUops  = frontend.io.fbUops
    val dispHasBranch = (0 until 4).map[Referable[Bool]](i => fbValid & fbUops(i).valid & fbUops(i).isBranch).reduce(_ | _)
    val dispFire = fbValid & !trappedReg & !redirect &
      rename.io.canAlloc & rob.io.canAlloc & lsq.io.canAlloc &
      iq0.io.canEnq & iq1.io.canEnq & lsuIq0.io.canEnq & lsuIq1.io.canEnq &
      (!dispHasBranch | (brIq.io.canEnq & rename.io.ckptCanAlloc))

    frontend.io.trapped        := trappedReg
    frontend.io.trapFlush      := trapFlush
    frontend.io.replayFlush    := replayFlush
    frontend.io.replayPc       := rob.io.replayPc
    frontend.io.branchSquash   := branchSquash
    frontend.io.redirectPc     := redirectPc
    frontend.io.bruFtqPtr      := exBru.ftqPtr
    frontend.io.bruFire        := bruFire
    frontend.io.bruTrap        := bruRes.trap
    frontend.io.bruPc          := exBru.pc
    frontend.io.bruTaken       := bruRes.taken
    frontend.io.bruTargetPc    := bruRes.targetPc
    frontend.io.bruIsCond      := exBru.isCondBranch
    frontend.io.bruIsCall      := exBru.isCall
    frontend.io.bruIsRet       := exBru.isRet
    frontend.io.bruInsnLen2    := exBru.insnLen2
    frontend.io.bruMispred     := bruRes.mispredicted
    frontend.io.ftqCommitValid := (0 until 4).map[Referable[Bool]](i => rob.io.retire(i).valid & rob.io.retire(i).ftqEnd).reduce(_ | _)
    frontend.io.dispFire       := dispFire

    wireRenameAndLsq(
      parameter, fbValid, fbUops, rename.io, rob.io, lsq.io,
      dispFire, branchResolve, branchSquash, squashRobPtr, exBru.ckptId, coreFlush, atomic.io.busy
    )
    wireRobAlloc(fbValid, fbCount, fbUops, rename.io, rob.io, lsq.io, dispFire, branchSquash, squashRobPtr, dcache.io.busy)
    wireIssueQueues(
      parameter, fbValid, fbUops, dispHasBranch, dispFire, rename.io, rob.io, lsq.io, prf.io.readyMask,
      Seq(iq0.io, iq1.io, brIq.io, lsuIq0.io, lsuIq1.io),
      coreFlush, branchSquash, squashRobPtr,
      Seq(alu0Fire & exAlu0.writesRd, alu1Fire & exAlu1.writesRd, bruFire & exBru.writesRd & !bruRes.trap, lsuWbValid & lsuWbWrRd & !lsuWbTrap),
      Seq(exAlu0.pdst, exAlu1.pdst, exBru.pdst, lsuWbPdst)
    )

    // ROB writeback & PRF 10R4W wiring.
    for w <- 0 until 4 do
      rob.io.wb(w).valid := false.B; rob.io.wb(w).robPtr := 0.U(rpb); rob.io.wb(w).value := 0.U(64)
      rob.io.wb(w).hasNextPc := false.B; rob.io.wb(w).nextPc := 0.U(64)
      rob.io.wb(w).trap := false.B; rob.io.wb(w).trapCause := 0.U(4); rob.io.wb(w).trapTval := 0.U(64)
      rob.io.wb(w).memValid := false.B; rob.io.wb(w).memWrite := false.B
      rob.io.wb(w).memAddr := 0.U(64); rob.io.wb(w).memMask := 0.U(8); rob.io.wb(w).memData := 0.U(64)

    rob.io.wb(0).valid := alu0Fire; rob.io.wb(0).robPtr := exAlu0.robPtr; rob.io.wb(0).value := exAlu0.writesRd.?(alu0Val, 0.U(64))
    rob.io.wb(1).valid := alu1Fire; rob.io.wb(1).robPtr := exAlu1.robPtr; rob.io.wb(1).value := exAlu1.writesRd.?(alu1Val, 0.U(64))
    rob.io.wb(2).valid := bruFire;  rob.io.wb(2).robPtr := exBru.robPtr;  rob.io.wb(2).value := exBru.writesRd.?(bruRes.value, 0.U(64))
    rob.io.wb(2).hasNextPc := true.B; rob.io.wb(2).nextPc := bruRes.nextPc
    rob.io.wb(2).trap := bruRes.trap; rob.io.wb(2).trapCause := bruRes.trapCause; rob.io.wb(2).trapTval := bruRes.trapTval
    rob.io.wb(3).valid := lsuWbValid; rob.io.wb(3).robPtr := lsuWbRobPtr; rob.io.wb(3).value := lsuWbWrRd.?(lsuWbValue, 0.U(64))
    rob.io.wb(3).trap := lsuWbTrap; rob.io.wb(3).trapCause := lsuWbCause; rob.io.wb(3).trapTval := lsuWbTval
    rob.io.wb(3).memValid := lsuWbMemVal; rob.io.wb(3).memWrite := lsuWbMemWr
    rob.io.wb(3).memAddr := lsuWbMemAddr; rob.io.wb(3).memMask := lsuWbMemMask; rob.io.wb(3).memData := lsuWbMemData

    prf.io.readAddr(0) := iq0.io.issue.bits.prs1;    prf.io.readAddr(1) := iq0.io.issue.bits.prs2
    prf.io.readAddr(2) := iq1.io.issue.bits.prs1;    prf.io.readAddr(3) := iq1.io.issue.bits.prs2
    prf.io.readAddr(4) := brIq.io.issue.bits.prs1;   prf.io.readAddr(5) := brIq.io.issue.bits.prs2
    prf.io.readAddr(6) := lsuIq0.io.issue.bits.prs1; prf.io.readAddr(7) := lsuIq0.io.issue.bits.prs2
    prf.io.readAddr(8) := amoWantPrf.?(headLsu.prs1, lsuIq1.io.issue.bits.prs1)
    prf.io.readAddr(9) := amoWantPrf.?(headLsu.prs2, lsuIq1.io.issue.bits.prs2)

    prf.io.write(0).valid := alu0Fire & exAlu0.writesRd;              prf.io.write(0).pdst := exAlu0.pdst; prf.io.write(0).data := alu0Val
    prf.io.write(1).valid := alu1Fire & exAlu1.writesRd;              prf.io.write(1).pdst := exAlu1.pdst; prf.io.write(1).data := alu1Val
    prf.io.write(2).valid := bruFire & exBru.writesRd & !bruRes.trap; prf.io.write(2).pdst := exBru.pdst;  prf.io.write(2).data := bruRes.value
    prf.io.write(3).valid := lsuWbValid & lsuWbWrRd & !lsuWbTrap;     prf.io.write(3).pdst := lsuWbPdst;   prf.io.write(3).data := lsuWbValue

    for i <- 0 until 4 do
      prf.io.allocValid(i) := dispFire & fbUops(i).valid & fbUops(i).writesRd
      prf.io.allocPdst(i)  := rename.io.dispOut(i).pdst
    prf.io.freeReadyMask :<= rename.io.restoredFreeMask
    prf.io.restoreReady  := branchSquash
    prf.io.flushAll      := coreFlush

    iq0.io.issue.ready := true.B; iq1.io.issue.ready := true.B; brIq.io.issue.ready := true.B
    lsuIq0.io.issue.ready := true.B; lsuIq1.io.issue.ready := !amoWantPrf
    latchEx(exAlu0Valid, exAlu0, iq0.io.issue, prf.io.readData(0), prf.io.readData(1), redirect)
    latchEx(exAlu1Valid, exAlu1, iq1.io.issue, prf.io.readData(2), prf.io.readData(3), redirect)
    latchEx(exBruValid, exBru, brIq.io.issue, prf.io.readData(4), prf.io.readData(5), redirect)
    latchEx(exAgu0Valid, exAgu0, lsuIq0.io.issue, prf.io.readData(6), prf.io.readData(7), redirect)
    latchEx(exAgu1Valid, exAgu1, lsuIq1.io.issue, prf.io.readData(8), prf.io.readData(9), redirect)

    io.status.trapped := trappedReg
    io.status.busy    := !rob.io.empty | frontend.io.busy | lsq.io.busy | dcache.io.busy | atomic.io.busy
    wireDvProbe(parameter, rob.io, probe)
