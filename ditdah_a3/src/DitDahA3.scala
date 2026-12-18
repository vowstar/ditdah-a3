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
  val insn         = Aligned(UInt(32))
  val insnLen2     = Aligned(Bool())
  val aluOp        = Aligned(UInt(4))
  val isBitManip   = Aligned(Bool())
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

class SysExecOut extends Bundle:
  val fire        = Aligned(Bool())
  val trap        = Aligned(Bool())
  val cause       = Aligned(UInt(6))
  val tval        = Aligned(UInt(64))
  val rdVal       = Aligned(UInt(64))
  val hasNpc      = Aligned(Bool())
  val nextPc      = Aligned(UInt(64))
  val pending     = Aligned(Bool())
  val execPriv    = Aligned(UInt(2))
  val wfiSleeping = Aligned(Bool())

class DebugCtrlOut(archBits: Int) extends Bundle:
  val rnmiTake       = Aligned(Bool())
  val irqTake        = Aligned(Bool())
  val ebreakDebug    = Aligned(Bool())
  val trigDebugEnter = Aligned(Bool())
  val debugHaltFlush = Aligned(Bool())
  val robAsyncFlush  = Aligned(Bool())
  val debugHaltReq   = Aligned(Bool())
  val debugResume    = Aligned(Bool())
  val wfiWakeAny     = Aligned(Bool())
  val stepPending    = Aligned(Bool())
  val dbgIsCsr       = Aligned(Bool())
  val dbgIsGpr       = Aligned(Bool())
  val dbgIsFpr       = Aligned(Bool())
  val dbgRegWrite    = Aligned(Bool())
  val dbgCsrAddr     = Aligned(UInt(12))
  val dbgRegWdata    = Aligned(UInt(64))
  val dbgArchIdx     = Aligned(UInt(archBits))
  val dbgGprWval     = Aligned(UInt(64))
  val dbgFprWval     = Aligned(UInt(64))

class VecQueueEntry(parameter: DitDahA3Parameter) extends Bundle:
  val robPtr       = Aligned(UInt(parameter.robPtrBits))
  val instruction  = Aligned(UInt(32))
  val pc           = Aligned(UInt(64))
  val rs1Valid     = Aligned(Bool())
  val physRs1      = Aligned(UInt(parameter.physRegBits))
  val rs2Valid     = Aligned(Bool())
  val physRs2      = Aligned(UInt(parameter.physRegBits))
  val fpRs1Valid   = Aligned(Bool())
  val physFrs1     = Aligned(UInt(parameter.fpPhysRegBits))
  val isLoad       = Aligned(Bool())
  val isStore      = Aligned(Bool())
  val isVset       = Aligned(Bool())
  val writesRd     = Aligned(Bool())
  val physRd       = Aligned(UInt(parameter.physRegBits))
  val writesFd     = Aligned(Bool())
  val physFd       = Aligned(UInt(parameter.fpPhysRegBits))
  val done         = Aligned(Bool())
  val fault        = Aligned(Bool())
  val writeVtypeVl = Aligned(Bool())
  val nextVl       = Aligned(UInt(parameter.vectorVlBits))
  val nextVtype    = Aligned(UInt(64))
  val writeVstart  = Aligned(Bool())
  val nextVstart   = Aligned(UInt(parameter.vectorVstartBits))
  val setVxsat     = Aligned(Bool())
  val setVsDirty   = Aligned(Bool())
  val setFpDirty   = Aligned(Bool())

class VecDcReqBundle(paBits: Int) extends Bundle:
  val valid    = Aligned(Bool())
  val isWrite  = Aligned(Bool())
  val uncached = Aligned(Bool())
  val addr     = Aligned(UInt(paBits))
  val size     = Aligned(UInt(2))
  val wmask    = Aligned(UInt(8))
  val wdata    = Aligned(UInt(64))

class VecDcRespBundle extends Bundle:
  val valid    = Aligned(Bool())
  val rdata    = Aligned(UInt(64))
  val busError = Aligned(Bool())

class VecSubOut(parameter: DitDahA3Parameter) extends Bundle:
  val idle        = Aligned(Bool())
  val anySent     = Aligned(Bool())
  val retFpDirty  = Aligned(Bool())
  val queueCanEnq = Aligned(Bool())
  val wantPrf     = Aligned(Bool())
  val physRs1     = Aligned(UInt(parameter.physRegBits))
  val physRs2     = Aligned(UInt(parameter.physRegBits))
  val physFrs1    = Aligned(UInt(parameter.fpPhysRegBits))
  val xlatWant    = Aligned(Bool())
  val xlatWait    = Aligned(Bool())
  val xlatStart   = Aligned(Bool())
  val xlatVaddr   = Aligned(UInt(64))
  val xlatWrite   = Aligned(Bool())
  val xlatAtomic  = Aligned(Bool())
  val winsWb4     = Aligned(Bool())
  val winsInt     = Aligned(Bool())
  val winsFp      = Aligned(Bool())
  val commitRob   = Aligned(UInt(parameter.robPtrBits))
  val commitPrd   = Aligned(UInt(parameter.physRegBits))
  val commitPfd   = Aligned(UInt(parameter.fpPhysRegBits))
  val commitVal   = Aligned(UInt(64))
  val commitFflg  = Aligned(UInt(5))
  val commitFault = Aligned(Bool())
  val commitCause = Aligned(UInt(6))
  val commitTval  = Aligned(UInt(64))
  val commitGaddr = Aligned(UInt(64))

object DitDahA3VectorBridge:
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

  def wireVectorMemBridge(
    parameter: DitDahA3Parameter,
    slowMem: Ref[VectorSlowMemPort],
    wideMem: Ref[VectorWideMemPort],
    vecDcReq: Wire[VecDcReqBundle],
    vecDcReady: Referable[Bool],
    vecDcResp: Referable[VecDcRespBundle],
    vecDcRespReady: Wire[Bool]
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope): Unit =
    val paB       = parameter.physicalAddressBits
    val wideBeats = parameter.vectorMemBits / 64
    val beatBits  = math.max(1, Integer.numberOfTrailingZeros(math.max(2, wideBeats)))

    val vmState        = RegInit(0.U(2)) // 0=Idle, 1=Req, 2=Wait, 3=Resp
    val vmIsWide       = RegInit(false.B)
    val vmWrite        = RegInit(false.B)
    val vmAddr         = RegInit(0.U(64))
    val vmSize         = RegInit(0.U(2))
    val vmTag          = RegInit(0.U(8))
    val vmPbmt         = RegInit(0.U(2))
    val vmSlowMask     = RegInit(0.U(8))
    val vmSlowData     = RegInit(0.U(64))
    val vmSlowRespData = RegInit(0.U(64))
    val vmWideMask     = RegInit(0.U(parameter.vectorMemBytes.max(1)))
    val vmWideData     = RegInit(0.U(parameter.vectorMemBits))
    val vmWideResp     = Seq.fill(wideBeats)(RegInit(0.U(64)))
    val vmBeat         = RegInit(0.U(beatBits))
    val vmFault        = RegInit(false.B)

    val inIdle = vmState === 0.U(2)
    val inReq  = vmState === 1.U(2)
    val inWait = vmState === 2.U(2)
    val inResp = vmState === 3.U(2)

    slowMem.request.ready := inIdle
    wideMem.request.ready := inIdle & !slowMem.request.valid
    wideMem.writeBeat.foreach(_.ready := false.B)

    val slowFire = slowMem.request.valid & slowMem.request.ready
    val wideFire = wideMem.request.valid & wideMem.request.ready

    val wideBeatAddr = (vmAddr + (0.B(64 - beatBits - 3) ## vmBeat.asBits ## 0.B(3)).asUInt).asBits.bits(63, 0).asUInt
    val beatAddr     = vmIsWide.?(wideBeatAddr, vmAddr)
    val slowBLen     = Wire(UInt(64))
    slowBLen := 1.U(64)
    when(vmSize === 1.U(2)) { slowBLen := 2.U(64) }
    when(vmSize === 2.U(2)) { slowBLen := 4.U(64) }
    when(vmSize === 3.U(2)) { slowBLen := 8.U(64) }
    val beatLen      = vmIsWide.?(8.U(64), slowBLen)
    val slowOff      = vmAddr.asBits.bits(2, 0).asUInt
    val slowBitShift = (slowOff.asBits ## 0.B(3)).asUInt
    val slowMaskPos  = (vmSlowMask << slowOff).asBits.bits(7, 0).asUInt
    val slowDataPos  = (vmSlowData << slowBitShift).asBits.bits(63, 0).asUInt

    val wideMaskBeat = Wire(UInt(8))
    val wideDataBeat = Wire(UInt(64))
    wideMaskBeat := vmWideMask.asBits.bits(7, 0).asUInt
    wideDataBeat := vmWideData.asBits.bits(63, 0).asUInt
    for b <- 1 until wideBeats do
      when(vmBeat === b.U(beatBits)) {
        wideMaskBeat := vmWideMask.asBits.bits(8 * b + 7, 8 * b).asUInt
        wideDataBeat := vmWideData.asBits.bits(64 * b + 63, 64 * b).asUInt
      }

    val beatWmask    = vmIsWide.?(wideMaskBeat, slowMaskPos)
    val beatWdata    = vmIsWide.?(wideDataBeat, slowDataPos)
    val beatSkip     = vmIsWide & vmWrite & (beatWmask === 0.U(8))
    val beatRdPerm   = regionCheck(parameter, beatAddr, beatLen, needRead = true, needWrite = false)
    val beatWrPerm   = regionCheck(parameter, beatAddr, beatLen, needRead = false, needWrite = true)
    val beatRegOk    = vmWrite.?(beatWrPerm, beatRdPerm)
    val beatCacheOk  = regionCacheable(parameter, beatAddr, beatLen)
    val beatUncached = !beatCacheOk | (vmPbmt =/= 0.U(2))
    val isLastBeat   = !vmIsWide | (vmBeat === (wideBeats - 1).U(beatBits))
    val nextBeat     = (vmBeat + 1.U(beatBits)).asBits.bits(beatBits - 1, 0).asUInt

    vecDcReq.valid    := inReq & !beatSkip & beatRegOk
    vecDcReq.isWrite  := vmWrite
    vecDcReq.uncached := beatUncached
    vecDcReq.addr     := beatAddr.asBits.bits(paB - 1, 0).asUInt
    vecDcReq.size     := vmIsWide.?(3.U(2), vmSize)
    vecDcReq.wmask    := vmWrite.?(beatWmask, 0.U(8))
    vecDcReq.wdata    := beatWdata
    vecDcRespReady    := inWait

    when(slowFire) {
      val r = slowMem.request.bits
      vmState    := 1.U(2)
      vmIsWide   := false.B
      vmWrite    := r.write
      vmAddr     := r.address
      vmSize     := r.size.asBits.bits(1, 0).asUInt
      vmTag      := r.tag
      vmPbmt     := r.pbmt.getOrElse(0.U(2))
      vmSlowMask := r.mask
      vmSlowData := r.data
      vmBeat     := 0.U(beatBits)
      vmFault    := false.B
    }.otherwise {
      when(wideFire) {
        val r = wideMem.request.bits
        vmState    := 1.U(2)
        vmIsWide   := true.B
        vmWrite    := r.write
        vmAddr     := r.address
        vmSize     := 3.U(2)
        vmTag      := r.tag
        vmPbmt     := r.pbmt.getOrElse(0.U(2))
        vmWideMask := r.mask
        vmWideData := r.data
        vmBeat     := 0.U(beatBits)
        vmFault    := false.B
      }
    }

    when(inReq) {
      when(beatSkip) {
        when(isLastBeat) { vmState := 3.U(2) }.otherwise { vmBeat := nextBeat }
      }.otherwise {
        when(!beatRegOk) {
          vmFault := true.B
          vmState := 3.U(2)
        }.otherwise {
          when(vecDcReady) { vmState := 2.U(2) }
        }
      }
    }

    when(inWait & vecDcResp.valid) {
      when(!vmIsWide) {
        vmSlowRespData := (vecDcResp.rdata >> slowBitShift).asBits.bits(63, 0).asUInt
        vmFault        := vecDcResp.busError
        vmState        := 3.U(2)
      }.otherwise {
        for b <- 0 until wideBeats do
          when(vmBeat === b.U(beatBits)) { vmWideResp(b) := vecDcResp.rdata }
        vmFault := vmFault | vecDcResp.busError
        when(isLastBeat | vecDcResp.busError) {
          vmState := 3.U(2)
        }.otherwise {
          vmBeat  := nextBeat
          vmState := 1.U(2)
        }
      }
    }

    slowMem.response.valid      := inResp & !vmIsWide
    slowMem.response.bits.data  := vmSlowRespData
    slowMem.response.bits.fault := vmFault
    slowMem.response.bits.tag   := vmTag
    slowMem.response.bits.last  := true.B

    wideMem.response.valid      := inResp & vmIsWide
    wideMem.response.bits.data  := vmWideResp.reverse.map(_.asBits).reduce(_ ## _).asUInt
    wideMem.response.bits.fault := vmFault
    wideMem.response.bits.tag   := vmTag
    wideMem.response.bits.last.foreach(_ := true.B)

    when(inResp & ((!vmIsWide & slowMem.response.ready) | (vmIsWide & wideMem.response.ready))) {
      vmState := 0.U(2)
    }

  def wireVectorXlatBridge(
    parameter: DitDahA3Parameter,
    xlatOpt: Option[Ref[VectorTranslationPort]],
    mmuIo: Interface[DitDahA3MmuIO],
    mmu0Ready: Referable[Bool],
    exAgu0Valid: Referable[Bool],
    amoTryMmu: Referable[Bool],
    amoMissReg: Referable[Bool],
    coreFlush: Referable[Bool],
    out: Wire[VecSubOut]
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope): Unit =
    xlatOpt match
      case Some(xlat) =>
        val paB     = parameter.physicalAddressBits
        val vxState = RegInit(0.U(2)) // 0=Idle, 1=Wait, 2=Resp
        val vxPaddr = RegInit(0.U(paB))
        val vxPbmt  = RegInit(0.U(2))
        val vxFault = RegInit(false.B)
        val vxCause = RegInit(0.U(6))
        val vxGaddr = RegInit(0.U(64))

        val vxIdle = vxState === 0.U(2)
        val vxWait = vxState === 1.U(2)
        val vxResp = vxState === 2.U(2)

        out.xlatWant := vxIdle & xlat.request.valid
        out.xlatWait := vxWait
        val canStartX = vxIdle & !exAgu0Valid & !amoTryMmu & !amoMissReg & !coreFlush
        xlat.request.ready := canStartX
        val vxFire = xlat.request.valid & xlat.request.ready
        out.xlatStart  := vxFire
        out.xlatVaddr  := xlat.request.bits.address
        out.xlatWrite  := xlat.request.bits.write
        out.xlatAtomic := xlat.request.bits.atomic

        when(vxFire) {
          when(mmu0Ready) {
            vxState := 2.U(2)
            vxPaddr := mmuIo.mem0Resp.paddr
            vxPbmt  := mmuIo.mem0Resp.pbmt
            vxFault := mmuIo.mem0Resp.fault
            vxCause := mmuIo.mem0Resp.cause
            vxGaddr := mmuIo.mem0Resp.gaddr
          }.otherwise {
            vxState := 1.U(2)
          }
        }
        when(vxWait) {
          when(coreFlush) {
            vxState := 2.U(2)
            vxFault := true.B
            vxCause := 0.U(6)
          }.otherwise {
            when(mmu0Ready) {
              vxState := 2.U(2)
              vxPaddr := mmuIo.mem0Resp.paddr
              vxPbmt  := mmuIo.mem0Resp.pbmt
              vxFault := mmuIo.mem0Resp.fault
              vxCause := mmuIo.mem0Resp.cause
              vxGaddr := mmuIo.mem0Resp.gaddr
            }
          }
        }
        xlat.response.valid        := vxResp
        xlat.response.bits.address := zeroExt(vxPaddr, paB, 64)
        xlat.response.bits.fault   := vxFault
        xlat.response.bits.cause   := zeroExt(vxCause, 6, 64)
        xlat.response.bits.pbmt.foreach(_ := vxPbmt)
        xlat.response.bits.guestValue.foreach(_ := vxGaddr.asBits.bits(61, 0).asUInt)
        xlat.response.bits.implicitRead.foreach(_ := false.B)
        when(vxResp & xlat.response.ready) { vxState := 0.U(2) }
      case None =>
        out.xlatWant   := false.B
        out.xlatWait   := false.B
        out.xlatStart  := false.B
        out.xlatVaddr  := 0.U(64)
        out.xlatWrite  := false.B
        out.xlatAtomic := false.B

  def wireVectorSubsystem(
    parameter: DitDahA3Parameter,
    vtopOpt: Option[Interface[DitDahA3VectorTopIO]],
    robIo: Interface[DitDahA3RobIO],
    csrIo: Interface[DitDahA3CsrIO],
    lsqIo: Interface[DitDahA3LsqIO],
    mmuIo: Interface[DitDahA3MmuIO],
    renIo: Interface[DitDahA3RenameIO],
    fpRenIo: Interface[DitDahA3FpRenameIO],
    prfIo: Interface[DitDahA3PrfIO],
    fpPrfIo: Interface[DitDahA3FpPrfIO],
    fbValid: Referable[Bool],
    fbUops: Ref[Vec[DecodedUop]],
    dispFire: Referable[Bool],
    coreFlush: Referable[Bool],
    branchSquash: Referable[Bool],
    squashRobPtr: Referable[UInt],
    irqTake: Referable[Bool],
    atomicBusy: Referable[Bool],
    sysWantPrf: Referable[Bool],
    amoWantPrf: Referable[Bool],
    exAgu0Valid: Referable[Bool],
    amoTryMmu: Referable[Bool],
    amoMissReg: Referable[Bool],
    mmu0Ready: Referable[Bool],
    sysWinsWb4: Referable[Bool],
    mduWinsWb4: Referable[Bool],
    fpu0WinsInt: Referable[Bool],
    fpu1WinsInt: Referable[Bool],
    lsuFpWr: Referable[Bool],
    vecDcReq: Wire[VecDcReqBundle],
    vecDcReady: Referable[Bool],
    vecDcResp: Referable[VecDcRespBundle],
    vecDcRespReady: Wire[Bool],
    out: Wire[VecSubOut]
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope): Unit =
    val pb  = parameter.physRegBits
    val fpb = parameter.fpPhysRegBits
    val rpb = parameter.robPtrBits

    def prfReady(preg: Referable[UInt]): Referable[Bool] =
      val r = Wire(Bool())
      r := true.B
      for p <- 1 until parameter.intPrfEntries do when(preg === p.U(pb)) { r := prfIo.readyMask(p) }
      r
    def fpPrfReady(preg: Referable[UInt]): Referable[Bool] =
      val r = Wire(Bool())
      r := fpPrfIo.readyMask(0)
      for p <- 1 until parameter.fpPrfEntries do when(preg === p.U(fpb)) { r := fpPrfIo.readyMask(p) }
      r
    def isYounger(ptr: Referable[UInt]): Referable[Bool] =
      ((ptr - robIo.headPtr).asBits.bits(rpb - 1, 0).asUInt) >
        ((squashRobPtr - robIo.headPtr).asBits.bits(rpb - 1, 0).asUInt)

    vtopOpt match
      case Some(vtop) =>
        val vqDepth   = 8
        val vqIdxB    = 3
        val vqPtrB    = 4
        val vqIdB     = parameter.vectorQueueIdBits
        val vqEntries = Seq.fill(vqDepth)(Reg(new VecQueueEntry(parameter)))
        val vHead     = RegInit(0.U(vqPtrB))
        val vCommit   = RegInit(0.U(vqPtrB))
        val vSend     = RegInit(0.U(vqPtrB))
        val vTail     = RegInit(0.U(vqPtrB))
        val vDispTag  = RegInit(0.U(vqIdB))

        def readVq(idx: Referable[UInt]): Referable[VecQueueEntry] =
          val w = Wire(new VecQueueEntry(parameter))
          w :<= vqEntries.head
          for k <- 1 until vqDepth do when(idx === k.U(vqIdxB)) { w :<= vqEntries(k) }
          w

        val vHeadIdx   = vHead.asBits.bits(vqIdxB - 1, 0).asUInt
        val vCommitIdx = vCommit.asBits.bits(vqIdxB - 1, 0).asUInt
        val vSendIdx   = vSend.asBits.bits(vqIdxB - 1, 0).asUInt
        val vHeadEnt   = readVq(vHeadIdx)
        val vCommitEnt = readVq(vCommitIdx)
        val vSendEnt   = readVq(vSendIdx)

        val vCount     = (vTail - vHead).asBits.bits(vqPtrB - 1, 0).asUInt
        val vFreeSlots = (vqDepth.U(vqPtrB) - vCount).asBits.bits(vqPtrB - 1, 0).asUInt
        val vInFlight  = (vSend - vCommit).asBits.bits(vqPtrB - 1, 0).asUInt
        val vSentCount = (vSend - vHead).asBits.bits(vqPtrB - 1, 0).asUInt
        val isVecLane  = Seq.tabulate(4)(i => fbValid & fbUops(i).valid & fbUops(i).isVector)
        val dispVecCnt = isVecLane.map(v => (0.B(vqPtrB - 1) ## v.asBits).asUInt)
          .reduce((a, b) => (a + b).asBits.bits(vqPtrB - 1, 0).asUInt)
        out.queueCanEnq := vFreeSlots >= dispVecCnt
        out.idle        := vtop.idle & (vHead === vSend)
        out.anySent     := vHead =/= vSend

        val vecRetireFire = robIo.retire(0).valid & robIo.retire(0).isVector
        out.retFpDirty := vecRetireFire & !robIo.retire(0).trap & vHeadEnt.setFpDirty

        val hasUnsent     = vSend =/= vTail
        val topHasSpace   = vInFlight < parameter.vectorQueueEntries.U(vqPtrB)
        val sendOpsReady  = (!vSendEnt.rs1Valid | prfReady(vSendEnt.physRs1)) &
          (!vSendEnt.rs2Valid | prfReady(vSendEnt.physRs2)) &
          (!vSendEnt.fpRs1Valid | fpPrfReady(vSendEnt.physFrs1))
        val sendAtRobHead = vSendEnt.robPtr === robIo.headPtr
        val sendRobAge    = (vSendEnt.robPtr - robIo.headPtr).asBits.bits(rpb - 1, 0).asUInt
        val allOlderVec   = zeroExt(vSentCount, vqPtrB, rpb) === sendRobAge
        val olderSpecial = (0 until vqDepth).map[Referable[Bool]] { k =>
          val inSent = k.U(vqPtrB) < vSentCount
          val e = readVq((vHead + k.U(vqPtrB)).asBits.bits(vqIdxB - 1, 0).asUInt)
          inSent & (e.isVset | e.isLoad | e.isStore | (e.done & e.fault))
        }.reduce(_ | _)
        val vstartZero  = csrIo.vecView.get.vstart === 0.U(parameter.vectorVstartBits)
        val sendIsMem   = vSendEnt.isLoad | vSendEnt.isStore
        val sendSpecial = vSendEnt.isVset | sendIsMem
        val headIssueOk = sendAtRobHead & (!vSendEnt.isVset | vtop.idle) &
          (!sendIsMem | (lsqIo.sqCommittedEmpty & !atomicBusy & vtop.idle))
        val streamOk    = !sendSpecial & vstartZero & allOlderVec & !olderSpecial
        val canSendVec  = hasUnsent & topHasSpace & sendOpsReady & (headIssueOk | streamOk) &
          !coreFlush & !branchSquash & !irqTake & !sysWantPrf & !amoWantPrf

        out.wantPrf  := canSendVec
        out.physRs1  := vSendEnt.physRs1
        out.physRs2  := vSendEnt.physRs2
        out.physFrs1 := vSendEnt.physFrs1

        val vecDispFire = vtop.dispatch.valid & vtop.dispatch.ready
        vtop.flush := coreFlush
        vtop.storeAllowed := (vHead =/= vTail) & robIo.headIsVector &
          (robIo.headPtr === vHeadEnt.robPtr) & lsqIo.sqCommittedEmpty & !coreFlush & !irqTake
        vtop.pmp.foreach(_ :<= csrIo.pmp.get)
        vtop.tlbInvalidate.foreach(_ := mmuIo.maint.valid | coreFlush)

        val dataPaged = (parameter.virtualAddressBits != 0).B & (csrIo.dataPrivilege =/= 3.U(2)) &
          (((parameter.enableHypervisor.B & csrIo.dataVirtualMode).?(csrIo.vsatp, csrIo.satp)).asBits.bits(63, 60) =/= 0.B(4))
        vtop.dispatch.valid            := canSendVec
        vtop.dispatch.bits.tag         := vDispTag
        vtop.dispatch.bits.retryStore.foreach(_ := false.B)
        vtop.dispatch.bits.instruction := vSendEnt.instruction
        vtop.dispatch.bits.pc          := vSendEnt.pc
        vtop.dispatch.bits.scalar1     := vSendEnt.rs1Valid.?(prfIo.readData(8), 0.U(64))
        vtop.dispatch.bits.scalar2     := vSendEnt.rs2Valid.?(prfIo.readData(9), 0.U(64))
        vtop.dispatch.bits.fpScalar.foreach(_ := vSendEnt.fpRs1Valid.?(fpPrfIo.readData(7), 0.U(64)))
        vtop.dispatch.bits.csr         :<= csrIo.vecView.get
        vtop.dispatch.bits.privilege   := csrIo.dataPrivilege
        vtop.dispatch.bits.virtualMode.foreach(_ := csrIo.dataVirtualMode)
        vtop.dispatch.bits.pointerMask.foreach(_ := csrIo.pmm)
        vtop.dispatch.bits.virtualPointers.foreach(_ := dataPaged)
        vtop.dispatch.bits.debugMode.foreach(_ := false.B)

        val vcBits       = vtop.commit.bits
        val vecRobWbFree = !sysWinsWb4 & !mduWinsWb4
        val vecIntWbFree = vecRobWbFree & !fpu0WinsInt & !fpu1WinsInt
        val vecFpWbFree  = !lsuFpWr
        val vecNeedsInt  = vcBits.rdWrite & !vcBits.fault & (vcBits.rd =/= 0.U(5))
        val vecNeedsFp   = vcBits.fpWrite.getOrElse(false.B) & !vcBits.fault
        vtop.commit.ready := vecRobWbFree & (!vecNeedsInt | vecIntWbFree) & (!vecNeedsFp | vecFpWbFree) & !coreFlush

        val vecCommitFire = vtop.commit.valid & vtop.commit.ready
        out.winsWb4     := vecCommitFire
        out.winsInt     := vecCommitFire & vecNeedsInt
        out.winsFp      := vecCommitFire & vecNeedsFp
        out.commitRob   := vCommitEnt.robPtr
        out.commitPrd   := vCommitEnt.physRd
        out.commitPfd   := vCommitEnt.physFd
        out.commitVal   := vcBits.scalarResult
        out.commitFflg  := vcBits.fault.?(0.U(5), vcBits.fpFlags.getOrElse(0.U(5)))
        out.commitFault := vcBits.fault
        out.commitCause := vcBits.cause.asBits.bits(5, 0).asUInt
        out.commitTval  := vcBits.tval
        out.commitGaddr := vcBits.guestValue.map(g => (0.B(2) ## g.asBits).asUInt).getOrElse(0.U(64))

        csrIo.vecUpdate.foreach { u =>
          u.valid        := vecRetireFire
          u.writeVtypeVl := !robIo.retire(0).trap & vHeadEnt.writeVtypeVl
          u.nextVl       := vHeadEnt.nextVl
          u.nextVtype    := vHeadEnt.nextVtype
          u.writeVstart  := vHeadEnt.writeVstart
          u.nextVstart   := vHeadEnt.nextVstart
          u.setVxsat     := !robIo.retire(0).trap & vHeadEnt.setVxsat
          u.setVsDirty   := vHeadEnt.setVsDirty
        }

        val laneOff = Seq(
          0.U(vqPtrB),
          (0.B(vqPtrB - 1) ## isVecLane(0).asBits).asUInt,
          ((0.B(vqPtrB - 1) ## isVecLane(0).asBits).asUInt + (0.B(vqPtrB - 1) ## isVecLane(1).asBits).asUInt).asBits.bits(vqPtrB - 1, 0).asUInt,
          ((0.B(vqPtrB - 1) ## isVecLane(0).asBits).asUInt + (0.B(vqPtrB - 1) ## isVecLane(1).asBits).asUInt +
            (0.B(vqPtrB - 1) ## isVecLane(2).asBits).asUInt).asBits.bits(vqPtrB - 1, 0).asUInt
        )
        val surviveCnt = (0 until vqDepth).map { k =>
          val live = k.U(vqPtrB) < vCount
          val e    = readVq((vHead + k.U(vqPtrB)).asBits.bits(vqIdxB - 1, 0).asUInt)
          val keep = live & !isYounger(e.robPtr)
          (0.B(vqPtrB - 1) ## keep.asBits).asUInt
        }.reduce((a, b) => (a + b).asBits.bits(vqPtrB - 1, 0).asUInt)

        for e <- 0 until vqDepth do
          val eU = e.U(vqIdxB)
          for i <- 0 until 4 do
            val slot = (vTail + laneOff(i)).asBits.bits(vqIdxB - 1, 0).asUInt
            when(dispFire & !coreFlush & !branchSquash & isVecLane(i) & (slot === eU)) {
              val u = fbUops(i)
              vqEntries(e).robPtr       := robIo.allocPtrs(i)
              vqEntries(e).instruction  := u.execInsn
              vqEntries(e).pc           := u.pc
              vqEntries(e).rs1Valid     := u.usesRs1
              vqEntries(e).physRs1      := renIo.dispOut(i).prs1
              vqEntries(e).rs2Valid     := u.usesRs2
              vqEntries(e).physRs2      := renIo.dispOut(i).prs2
              vqEntries(e).fpRs1Valid   := u.usesFrs1
              vqEntries(e).physFrs1     := fpRenIo.dispOut(i).prs1
              vqEntries(e).isLoad       := u.vecIsLoad
              vqEntries(e).isStore      := u.vecIsStore
              vqEntries(e).isVset       := u.vecIsVset
              vqEntries(e).writesRd     := u.writesRd
              vqEntries(e).physRd       := renIo.dispOut(i).pdst
              vqEntries(e).writesFd     := u.writesFrd
              vqEntries(e).physFd       := fpRenIo.dispOut(i).pdst
              vqEntries(e).done         := false.B
              vqEntries(e).fault        := false.B
              vqEntries(e).writeVtypeVl := false.B
              vqEntries(e).nextVl       := 0.U(parameter.vectorVlBits)
              vqEntries(e).nextVtype    := 0.U(64)
              vqEntries(e).writeVstart  := false.B
              vqEntries(e).nextVstart   := 0.U(parameter.vectorVstartBits)
              vqEntries(e).setVxsat     := false.B
              vqEntries(e).setVsDirty   := false.B
              vqEntries(e).setFpDirty   := false.B
            }
          when(!coreFlush & vecCommitFire & (vCommitIdx === eU)) {
            vqEntries(e).done         := true.B
            vqEntries(e).fault        := vcBits.fault
            vqEntries(e).writeVtypeVl := vcBits.writeVtypeVl
            vqEntries(e).nextVl       := vcBits.nextVl
            vqEntries(e).nextVtype    := vcBits.nextVtype
            vqEntries(e).writeVstart  := vcBits.writeVstart
            vqEntries(e).nextVstart   := vcBits.nextVstart
            vqEntries(e).setVxsat     := vcBits.setVxsat
            vqEntries(e).setVsDirty   := vcBits.setVsDirty
            vqEntries(e).setFpDirty   := vcBits.setFpDirty.getOrElse(false.B)
          }

        when(coreFlush) {
          vHead    := 0.U(vqPtrB)
          vCommit  := 0.U(vqPtrB)
          vSend    := 0.U(vqPtrB)
          vTail    := 0.U(vqPtrB)
          vDispTag := 0.U(vqIdB)
        }.otherwise {
          when(vecRetireFire) { vHead := (vHead + 1.U(vqPtrB)).asBits.bits(vqPtrB - 1, 0).asUInt }
          when(vecCommitFire) { vCommit := (vCommit + 1.U(vqPtrB)).asBits.bits(vqPtrB - 1, 0).asUInt }
          when(vecDispFire) {
            vSend := (vSend + 1.U(vqPtrB)).asBits.bits(vqPtrB - 1, 0).asUInt
            vDispTag := (if parameter.vectorQueueEntries == 1 then 0.U(vqIdB)
                         else (vDispTag + 1.U(vqIdB)).asBits.bits(vqIdB - 1, 0).asUInt)
          }
          when(branchSquash) {
            vTail := (vHead + surviveCnt).asBits.bits(vqPtrB - 1, 0).asUInt
          }.otherwise {
            when(dispFire) { vTail := (vTail + dispVecCnt).asBits.bits(vqPtrB - 1, 0).asUInt }
          }
        }

        wireVectorXlatBridge(parameter, vtop.translation, mmuIo, mmu0Ready, exAgu0Valid, amoTryMmu, amoMissReg, coreFlush, out)
        wireVectorMemBridge(parameter, vtop.slowMem, vtop.wideMem, vecDcReq, vecDcReady, vecDcResp, vecDcRespReady)

      case None =>
        out.idle        := true.B
        out.anySent     := false.B
        out.retFpDirty  := false.B
        out.queueCanEnq := true.B
        out.wantPrf     := false.B
        out.physRs1     := 0.U(pb)
        out.physRs2     := 0.U(pb)
        out.physFrs1    := 0.U(fpb)
        out.xlatWant    := false.B
        out.xlatWait    := false.B
        out.xlatStart   := false.B
        out.xlatVaddr   := 0.U(64)
        out.xlatWrite   := false.B
        out.xlatAtomic  := false.B
        out.winsWb4     := false.B
        out.winsInt     := false.B
        out.winsFp      := false.B
        out.commitRob   := 0.U(rpb)
        out.commitPrd   := 0.U(pb)
        out.commitPfd   := 0.U(fpb)
        out.commitVal   := 0.U(64)
        out.commitFflg  := 0.U(5)
        out.commitFault := false.B
        out.commitCause := 0.U(6)
        out.commitTval  := 0.U(64)
        out.commitGaddr := 0.U(64)
        vecDcReq.valid    := false.B
        vecDcReq.isWrite  := false.B
        vecDcReq.uncached := false.B
        vecDcReq.addr     := 0.U(parameter.physicalAddressBits)
        vecDcReq.size     := 0.U(2)
        vecDcReq.wmask    := 0.U(8)
        vecDcReq.wdata    := 0.U(64)
        vecDcRespReady    := true.B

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
    parameter: DitDahA3Parameter,
    amoIo: Interface[DitDahA3AtomicIO],
    lsqIo: Interface[DitDahA3LsqIO],
    mmuIo: Interface[DitDahA3MmuIO],
    dcIo: Interface[DitDahA3DCacheIO],
    dcFlushReq: Referable[Bool],
    vecDcReq: Referable[VecDcReqBundle],
    vecDcReady: Wire[Bool],
    vecDcResp: Wire[VecDcRespBundle],
    vecDcRespReady: Referable[Bool]
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope): Unit =
    val lsuIdxB     = math.max(parameter.lqIdxBits, parameter.sqIdxBits)
    val paB         = parameter.physicalAddressBits
    val ptwPa64     = zeroExt(mmuIo.ptwReq.bits.paddr, paB, 64)
    val ptwRegionOk = regionCheck(parameter, ptwPa64, 8.U(64), needRead = true, needWrite = false)
    val ptwCacheOk  = regionCacheable(parameter, ptwPa64, 8.U(64))

    val ptwErrValid = RegInit(false.B)
    val ptwErrId    = RegInit(0.U(1))

    // Priority: amo > lsqWr > vecMem > ptw > lsqRd.
    val amoOwns    = amoIo.ownsCache
    val lsqWrReq   = !amoOwns & lsqIo.memReq.valid & lsqIo.memReq.bits.isWrite
    val vecMemReq  = !amoOwns & !lsqWrReq & vecDcReq.valid
    val ptwWant    = !amoOwns & !lsqWrReq & !vecMemReq & lsqIo.sqCommittedEmpty & mmuIo.ptwReq.valid & !ptwErrValid
    val ptwToDc    = ptwWant & ptwRegionOk
    val lsqRdReq   = !amoOwns & !lsqWrReq & !vecMemReq & !ptwToDc & lsqIo.memReq.valid

    val amoIdExt = (0.B(1) ## amoIo.memReq.bits.reqId.asBits).asUInt
    val lsqIdExt = (0.B(1) ## lsqIo.memReq.bits.reqId.asBits).asUInt
    val vecIdExt = (1.B(1) ## 1.B(1) ## 0.B(lsuIdxB - 1)).asUInt
    val ptwIdExt = (1.B(1) ## 0.B(lsuIdxB - 1) ## mmuIo.ptwReq.bits.walkerId.asBits).asUInt

    dcIo.req.valid         := amoOwns.?(amoIo.memReq.valid, lsqWrReq.?(true.B, vecMemReq.?(true.B, ptwToDc.?(true.B, lsqRdReq))))
    dcIo.req.bits.isWrite  := amoOwns.?(amoIo.memReq.bits.isWrite, lsqWrReq.?(true.B, vecMemReq.?(vecDcReq.isWrite, ptwToDc.?(false.B, lsqIo.memReq.bits.isWrite))))
    dcIo.req.bits.isSc     := amoOwns.?(amoIo.memReq.bits.isSc, false.B)
    dcIo.req.bits.uncached := amoOwns.?(amoIo.memReq.bits.uncached, lsqWrReq.?(lsqIo.memReq.bits.uncached, vecMemReq.?(vecDcReq.uncached, ptwToDc.?(!ptwCacheOk, lsqIo.memReq.bits.uncached))))
    dcIo.req.bits.addr     := amoOwns.?(amoIo.memReq.bits.addr, lsqWrReq.?(lsqIo.memReq.bits.addr, vecMemReq.?(vecDcReq.addr, ptwToDc.?(mmuIo.ptwReq.bits.paddr, lsqIo.memReq.bits.addr))))
    dcIo.req.bits.size     := amoOwns.?(amoIo.memReq.bits.size, lsqWrReq.?(lsqIo.memReq.bits.size, vecMemReq.?(vecDcReq.size, ptwToDc.?(3.U(2), lsqIo.memReq.bits.size))))
    dcIo.req.bits.wmask    := amoOwns.?(amoIo.memReq.bits.wmask, lsqWrReq.?(lsqIo.memReq.bits.wmask, vecMemReq.?(vecDcReq.wmask, ptwToDc.?(0.U(8), lsqIo.memReq.bits.wmask))))
    dcIo.req.bits.wdata    := amoOwns.?(amoIo.memReq.bits.wdata, lsqWrReq.?(lsqIo.memReq.bits.wdata, vecMemReq.?(vecDcReq.wdata, ptwToDc.?(0.U(64), lsqIo.memReq.bits.wdata))))
    dcIo.req.bits.reqId    := amoOwns.?(amoIdExt, lsqWrReq.?(lsqIdExt, vecMemReq.?(vecIdExt, ptwToDc.?(ptwIdExt, lsqIdExt))))

    amoIo.memReq.ready  := amoOwns & dcIo.req.ready
    lsqIo.memReq.ready  := (lsqWrReq | lsqRdReq) & dcIo.req.ready
    vecDcReady          := vecMemReq & dcIo.req.ready
    mmuIo.ptwReq.ready  := !amoOwns & !lsqWrReq & !vecMemReq & lsqIo.sqCommittedEmpty & !ptwErrValid & (ptwRegionOk.?(dcIo.req.ready, true.B))

    val respIsHigh = dcIo.resp.bits.reqId.asBits.bit(lsuIdxB)
    val respIsVec  = respIsHigh & dcIo.resp.bits.reqId.asBits.bit(lsuIdxB - 1)
    val respIsPtw  = respIsHigh & !dcIo.resp.bits.reqId.asBits.bit(lsuIdxB - 1)
    val dcPtwValid = dcIo.resp.valid & respIsPtw
    val ptwErrFire = ptwErrValid & !dcPtwValid & mmuIo.ptwResp.ready
    when(ptwWant & !ptwRegionOk) {
      ptwErrValid := true.B
      ptwErrId    := mmuIo.ptwReq.bits.walkerId
    }.otherwise {
      when(ptwErrFire) { ptwErrValid := false.B }
    }

    vecDcResp.valid    := dcIo.resp.valid & respIsVec
    vecDcResp.rdata    := dcIo.resp.bits.rdata
    vecDcResp.busError := dcIo.resp.bits.busError

    mmuIo.ptwResp.valid         := dcPtwValid | ptwErrValid
    mmuIo.ptwResp.bits.rdata    := dcPtwValid.?(dcIo.resp.bits.rdata, 0.U(64))
    mmuIo.ptwResp.bits.busError := dcPtwValid.?(dcIo.resp.bits.busError, true.B)
    mmuIo.ptwResp.bits.walkerId := dcPtwValid.?(dcIo.resp.bits.reqId.asBits.bits(0, 0).asUInt, ptwErrId)

    amoIo.memResp.valid         := !respIsHigh & amoOwns & dcIo.resp.valid
    amoIo.memResp.bits.isWrite  := dcIo.resp.bits.isWrite
    amoIo.memResp.bits.reqId    := dcIo.resp.bits.reqId.asBits.bits(lsuIdxB - 1, 0).asUInt
    amoIo.memResp.bits.rdata    := dcIo.resp.bits.rdata
    amoIo.memResp.bits.busError := dcIo.resp.bits.busError
    amoIo.memResp.bits.scFailed := dcIo.resp.bits.scFailed

    lsqIo.memResp.valid         := !respIsHigh & !amoOwns & dcIo.resp.valid
    lsqIo.memResp.bits.isWrite  := dcIo.resp.bits.isWrite
    lsqIo.memResp.bits.reqId    := dcIo.resp.bits.reqId.asBits.bits(lsuIdxB - 1, 0).asUInt
    lsqIo.memResp.bits.rdata    := dcIo.resp.bits.rdata
    lsqIo.memResp.bits.busError := dcIo.resp.bits.busError

    dcIo.resp.ready := respIsVec.?(vecDcRespReady, respIsPtw.?(mmuIo.ptwResp.ready, amoOwns.?(amoIo.memResp.ready, lsqIo.memResp.ready)))
    dcIo.flushReq   := dcFlushReq

  private def maskedDataVa(
    parameter: DitDahA3Parameter,
    csrIo: Interface[DitDahA3CsrIO],
    va: Referable[UInt]
  )(using Arena, Context, Block, InstanceContext): Referable[UInt] =
    if !parameter.enableSsnpm then va
    else
      val enabled = (parameter.virtualAddressBits != 0).B & (csrIo.dataPrivilege =/= 3.U(2))
      val guest   = enabled & parameter.enableHypervisor.B & csrIo.dataVirtualMode
      val satpB   = guest.?(csrIo.vsatp, csrIo.satp).asBits
      val paged   = enabled & (satpB.bits(63, 60) =/= 0.B(4))
      val vaB     = va.asBits
      def ext(n: Int): Referable[Bits] =
        (paged & vaB.bit(63 - n)).?(((BigInt(1) << n) - 1).B(n), 0.B(n)) ## vaB.bits(63 - n, 0)
      (csrIo.pmm === 2.U(2)).?(ext(7), (csrIo.pmm === 3.U(2)).?(ext(16), vaB)).asUInt

  private def wireAguPort(
    parameter: DitDahA3Parameter,
    csrIo: Interface[DitDahA3CsrIO],
    aguPort: Ref[LsqAguInput],
    mmuResp: Ref[MmuResp],
    effAddr: Referable[UInt],
    mis: Referable[Bool],
    fire: Referable[Bool],
    ex: Reg[ExPipeReg]
  )(using Arena, Context, Block, InstanceContext): Unit =
    val paB   = parameter.physicalAddressBits
    val pa64  = zeroExt(mmuResp.paddr, paB, 64)
    val bLen  = Wire(UInt(64))
    bLen := 1.U(64)
    when(ex.memSize === 1.U(2)) { bLen := 2.U(64) }
    when(ex.memSize === 2.U(2)) { bLen := 4.U(64) }
    when(ex.memSize === 3.U(2)) { bLen := 8.U(64) }
    val rdPerm   = regionCheck(parameter, pa64, bLen, needRead = true, needWrite = false)
    val wrPerm   = regionCheck(parameter, pa64, bLen, needRead = false, needWrite = true)
    val regOk    = ex.isStore.?(wrPerm, rdPerm)
    val cacheOk  = regionCacheable(parameter, pa64, bLen)
    val mmuFault = mmuResp.fault
    val accFault = !mis & (mmuFault | !regOk)
    val fbCause  = ex.isStore.?(DitDahA3Op.CauseStoreAccessFault.U(6), DitDahA3Op.CauseLoadAccessFault.U(6))
    aguPort.valid       := fire
    aguPort.isStore     := ex.isStore
    aguPort.qIdx        := ex.lsuIdx
    aguPort.addr        := mis.?(effAddr, pa64)
    aguPort.vaddr       := maskedDataVa(parameter, csrIo, effAddr)
    aguPort.wdata       := ex.op2
    aguPort.hasData     := true.B
    aguPort.misaligned  := mis
    aguPort.accessFault := accFault
    aguPort.faultCause  := mmuFault.?(mmuResp.cause, fbCause)
    aguPort.trapGaddr   := mmuFault.?(mmuResp.gaddr, 0.U(64))
    aguPort.uncached    := !cacheOk | (mmuResp.pbmt =/= 0.U(2))

  private def wireHeadSysAndCsr(
    parameter: DitDahA3Parameter,
    io: Interface[DitDahA3Interface],
    robIo: Interface[DitDahA3RobIO],
    csrIo: Interface[DitDahA3CsrIO],
    lsqIo: Interface[DitDahA3LsqIO],
    mmuMaint: Ref[MmuMaintReq],
    prfReadyMask: Ref[Vec[Bool]],
    src1Val: Referable[UInt],
    src2Val: Referable[UInt],
    dcBusy: Referable[Bool],
    amoBusy: Referable[Bool],
    vecIdle: Referable[Bool],
    vecRetFpDirty: Referable[Bool],
    irqTake: Referable[Bool],
    rnmiTake: Referable[Bool],
    ebreakDebug: Referable[Bool],
    wfiWakeAny: Referable[Bool],
    debugHalted: Referable[Bool],
    debugResume: Referable[Bool],
    debugCsrEn: Referable[Bool],
    debugCsrWr: Referable[Bool],
    debugCsrAddr: Referable[UInt],
    debugCsrWdata: Referable[UInt],
    coreFlush: Referable[Bool]
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope): Referable[SysExecOut] =
    val physN = parameter.intPrfEntries
    val pb    = parameter.physRegBits

    def prfReady(preg: Referable[UInt]): Referable[Bool] =
      val r = Wire(Bool())
      r := true.B
      for p <- 1 until physN do when(preg === p.U(pb)) { r := prfReadyMask(p) }
      r

    val headSys           = robIo.headSys
    val pendingReg        = RegInit(false.B)
    val wroteMinstretReg  = RegInit(false.B)
    val execPrivReg       = RegInit(3.U(2))
    val rdy1              = !headSys.usesRs1 | prfReady(headSys.prs1)
    val rdy2              = !headSys.usesRs2 | prfReady(headSys.prs2)
    val wfiOkEarly        = (csrIo.privilege === 3.U(2)) | (!csrIo.tw & !(csrIo.virtualMode & csrIo.vtw))
    val wfiSleeping       = parameter.enablePowerCtrl.B & headSys.valid & headSys.isWfi & wfiOkEarly &
      !wfiWakeAny & !pendingReg & !coreFlush & !irqTake & !rnmiTake & !debugHalted &
      lsqIo.memIdle & !dcBusy & !amoBusy & vecIdle
    val canExec           = headSys.valid & !pendingReg & !coreFlush & !irqTake & !rnmiTake & !debugHalted & !wfiSleeping &
      rdy1 & rdy2 & lsqIo.memIdle & !dcBusy & !amoBusy & vecIdle

    val insnB       = headSys.insn.asBits
    val csrAddr     = insnB.bits(31, 20).asUInt
    val funct3      = insnB.bits(14, 12)
    val funct7      = insnB.bits(31, 25)
    val rs1Field    = insnB.bits(19, 15).asUInt
    val rs2Field    = insnB.bits(24, 20).asUInt
    val isCsrImm    = funct3.bit(2)
    val csrOp       = funct3.bits(1, 0)
    val csrWrIntent = (csrOp === 1.B(2)) | (rs1Field =/= 0.U(5))
    val csrSrc      = isCsrImm.?((0.B(59) ## rs1Field.asBits).asUInt, src1Val)

    csrIo.hartId    := io.hartId
    csrIo.timeValue := io.timeValue
    csrIo.irqTimer     := io.irqTimer
    csrIo.irqSoftware  := io.irqSoftware
    csrIo.irqExternalM := io.irqExternalM
    csrIo.irqExternalS := io.irqExternalS

    // 4-wide retire counter & non-speculative commit-time FP dirty/fflags accumulation.
    // Explicit writes to minstret (0xb02) suppress the self-increment on that retire cycle.
    csrIo.retireCount := (robIo.retireTrap | wroteMinstretReg).?(0.U(3), robIo.retireCount)
    val retFpDirty = (0 until 4).map[Referable[Bool]] { i =>
      robIo.retire(i).valid & !robIo.retire(i).trap &
        (robIo.retire(i).writesFrd | (robIo.retire(i).fflags =/= 0.U(5)))
    }.reduce(_ | _) | vecRetFpDirty
    val retFflags = (0 until 4).map[Referable[Bits]] { i =>
      (robIo.retire(i).valid & !robIo.retire(i).trap).?(robIo.retire(i).fflags.asBits, 0.B(5))
    }.reduce(_ | _).asUInt
    csrIo.retireFpDirty := retFpDirty
    csrIo.retireFflags  := retFflags

    csrIo.readAddress  := debugCsrEn.?(debugCsrAddr, csrAddr)
    csrIo.writeAddress := debugCsrEn.?(debugCsrAddr, csrAddr)
    val oldCsrData = csrIo.readData
    val newCsrData = Wire(UInt(64))
    newCsrData := csrSrc
    when(csrOp === 2.B(2)) { newCsrData := (oldCsrData.asBits | csrSrc.asBits).asUInt }
    when(csrOp === 3.B(2)) { newCsrData := (oldCsrData.asBits & (csrSrc.asBits ^ BigInt("ffffffffffffffff", 16).B(64))).asUInt }
    csrIo.writeData := debugCsrEn.?(debugCsrWdata, newCsrData)

    val csrOk   = csrWrIntent.?(csrIo.writeLegal, csrIo.legal)
    val mretOk  = csrIo.mretLegal
    val sretOk  = csrIo.sretLegal
    val mnretOk = csrIo.mnretLegal.getOrElse(false.B)
    val dretOk  = csrIo.dretLegal.getOrElse(false.B)
    val wfiOk   = (csrIo.privilege === 3.U(2)) | (!csrIo.tw & !(csrIo.virtualMode & csrIo.vtw))
    val isSvinvalBar = funct7 === 0x0c.B(7)
    val isHfenceV    = (funct7 === 0x11.B(7)) | (funct7 === 0x13.B(7))
    val isHfenceG    = (funct7 === 0x31.B(7)) | (funct7 === 0x33.B(7))
    val isHfence     = isHfenceV | isHfenceG
    val sfenceOk     = isSvinvalBar.?(
      csrIo.privilege =/= 0.U(2),
      isHfence.?(
        !csrIo.virtualMode & (csrIo.privilege =/= 0.U(2)) & !(isHfenceG & (csrIo.privilege === 1.U(2)) & csrIo.tvm),
        (csrIo.privilege =/= 0.U(2)) &
          !(csrIo.privilege === 1.U(2) & !csrIo.virtualMode & csrIo.tvm) &
          !(csrIo.privilege === 1.U(2) & csrIo.virtualMode & csrIo.vtvm)
      )
    )

    val sysLegal = (headSys.isCsr & csrOk) | (headSys.isMret & mretOk) | (headSys.isSret & sretOk) |
      (headSys.isMnret & mnretOk) | (headSys.isDret & dretOk) |
      (headSys.isWfi & wfiOk) | (headSys.isSfence & sfenceOk)
    val sysTrap = !sysLegal
    val isVirtTrap = csrIo.virtualMode & (
      (headSys.isCsr & csrIo.guestTvmTrap) |
      (headSys.isSret & csrIo.guestSretTrap) |
      (headSys.isWfi & !csrIo.tw & csrIo.vtw) |
      (headSys.isSfence & (
        (!isHfence & (csrIo.privilege === 0.U(2))) |
        (isHfence & (csrIo.privilege === 1.U(2))) |
        (!isSvinvalBar & !isHfence & (csrIo.privilege === 1.U(2)) & csrIo.vtvm)
      ))
    )

    mmuMaint.valid    := canExec & headSys.isSfence & sfenceOk & !isSvinvalBar
    mmuMaint.isGuest  := isHfenceG
    mmuMaint.isVs     := isHfenceV
    mmuMaint.hasVaddr := rs1Field =/= 0.U(5)
    mmuMaint.hasAsid  := rs2Field =/= 0.U(5)
    mmuMaint.vaddr    := src1Val
    mmuMaint.asid     := src2Val.asBits.bits(15, 0).asUInt
    mmuMaint.vmid     := src2Val.asBits.bits(13, 0).asUInt

    val doCsrWrite = canExec & headSys.isCsr & csrWrIntent & csrOk
    csrIo.write := debugCsrEn.?(debugCsrWr & csrIo.writeLegal, doCsrWrite)
    csrIo.mret  := canExec & headSys.isMret & mretOk
    csrIo.sret  := canExec & headSys.isSret & sretOk
    csrIo.mnret.foreach(_ := canExec & headSys.isMnret & mnretOk)
    csrIo.dret.foreach(_ := debugResume | (canExec & headSys.isDret & dretOk))
    csrIo.rnmiTrap.foreach(_ := rnmiTake)

    // Trap / asynchronous interrupt entry into CSR on retire.
    csrIo.trap          := (robIo.retireTrap & !ebreakDebug) | irqTake
    csrIo.trapPc        := (irqTake | rnmiTake).?(robIo.headPc, robIo.retire(0).pc)
    csrIo.trapCause     := irqTake.?(csrIo.interruptCause, (0.B(58) ## robIo.retire(0).trapCause.asBits).asUInt)
    csrIo.trapValue     := irqTake.?(0.U(64), robIo.retire(0).trapTval)
    csrIo.trapGuestAddr := irqTake.?(0.U(64), robIo.retire(0).trapGaddr)

    when(coreFlush | (robIo.retire(0).valid & pendingReg)) {
      pendingReg       := false.B
      wroteMinstretReg := false.B
    }.otherwise {
      when(canExec) {
        pendingReg       := true.B
        wroteMinstretReg := doCsrWrite & (csrAddr === 0xb02.U(12))
        execPrivReg      := csrIo.privilege
      }
    }

    val out = Wire(new SysExecOut)
    out.fire        := canExec
    out.trap        := sysTrap
    out.cause       := isVirtTrap.?(DitDahA3Op.CauseVirtualInsn.U(6), DitDahA3Op.CauseIllegalInsn.U(6))
    out.tval        := (0.B(32) ## headSys.insn.asBits).asUInt
    out.rdVal       := oldCsrData
    out.hasNpc      := !sysTrap & (headSys.isMret | headSys.isSret | headSys.isMnret | headSys.isDret)
    out.nextPc      := headSys.isMnret.?(csrIo.mnretTargetPc.getOrElse(0.U(64)),
      headSys.isDret.?(csrIo.dpc.getOrElse(0.U(64)), csrIo.retTargetPc))
    out.pending     := pendingReg
    out.execPriv    := execPrivReg
    out.wfiSleeping := wfiSleeping
    out

  private def wireRobAlloc(
    parameter: DitDahA3Parameter,
    fbValid: Referable[Bool],
    fbCount: Referable[UInt],
    fbUops: Ref[Vec[DecodedUop]],
    renIo: Interface[DitDahA3RenameIO],
    fpRenIo: Interface[DitDahA3FpRenameIO],
    vecRenIo: Option[Interface[DitDahA3VectorRenameIO]],
    robIo: Interface[DitDahA3RobIO],
    lsqIo: Interface[DitDahA3LsqIO],
    dispFire: Referable[Bool],
    branchSquash: Referable[Bool],
    squashRobPtr: Referable[UInt],
    dcBusy: Referable[Bool],
    vecIdle: Referable[Bool],
    fenceIFlushed: Referable[Bool],
    irqTake: Referable[Bool]
  )(using Arena, Context, Block, InstanceContext): Unit =
    for i <- 0 until 4 do
      val u = fbUops(i)
      val headDeferred = u.isAtomic | u.isCsr | u.isMret | u.isSret | u.isMnret | u.isDret | u.isWfi | u.isSfence
      robIo.alloc(i).valid       := fbValid & u.valid
      robIo.alloc(i).done        := (u.isSys | u.trap) & !headDeferred
      robIo.alloc(i).pc          := u.pc
      robIo.alloc(i).insn        := u.insn
      robIo.alloc(i).insnLen2    := u.insnLen2
      robIo.alloc(i).ftqEnd      := u.ftqEnd
      robIo.alloc(i).rd          := u.rd
      robIo.alloc(i).writesRd    := u.writesRd
      robIo.alloc(i).pdst        := renIo.dispOut(i).pdst
      robIo.alloc(i).oldPdst     := renIo.dispOut(i).oldPdst
      robIo.alloc(i).frd         := u.frd
      robIo.alloc(i).writesFrd   := u.writesFrd
      robIo.alloc(i).fpPdst      := fpRenIo.dispOut(i).pdst
      robIo.alloc(i).fpOldPdst   := fpRenIo.dispOut(i).oldPdst
      robIo.alloc(i).isVector     := u.isVector
      robIo.alloc(i).vecIsStore   := u.vecIsStore
      robIo.alloc(i).vecWritesVd  := u.vecWritesVd
      robIo.alloc(i).vecVd        := u.vecVd
      robIo.alloc(i).vecPhysVd    := vecRenIo.map(_.dispOut(i).physVd).getOrElse(0.U(parameter.vectorPhysRegBits))
      robIo.alloc(i).vecOldPhysVd := vecRenIo.map(_.dispOut(i).oldPhysVd).getOrElse(0.U(parameter.vectorPhysRegBits))
      robIo.alloc(i).isBranch    := u.isBranch
      robIo.alloc(i).isLoad      := u.isLoad
      robIo.alloc(i).isStore     := u.isStore
      robIo.alloc(i).isFence     := u.isFence
      robIo.alloc(i).isFenceI    := u.isFenceI
      robIo.alloc(i).isAtomic    := u.isAtomic
      robIo.alloc(i).isCsr       := u.isCsr
      robIo.alloc(i).isMret      := u.isMret
      robIo.alloc(i).isSret      := u.isSret
      robIo.alloc(i).isMnret     := u.isMnret
      robIo.alloc(i).isDret      := u.isDret
      robIo.alloc(i).isEbreak    := u.isEbreak
      robIo.alloc(i).isWfi       := u.isWfi
      robIo.alloc(i).isSfence    := u.isSfence
      robIo.alloc(i).amoOp       := u.amoOp
      robIo.alloc(i).memSize     := u.memSize
      robIo.alloc(i).memUnsigned := u.memUnsigned
      robIo.alloc(i).prs1        := renIo.dispOut(i).prs1
      robIo.alloc(i).prs2        := renIo.dispOut(i).prs2
      robIo.alloc(i).usesRs1     := u.usesRs1
      robIo.alloc(i).usesRs2     := u.usesRs2
      robIo.alloc(i).imm         := u.imm
      robIo.alloc(i).trap        := u.trap
      robIo.alloc(i).trapCause   := u.trapCause
      robIo.alloc(i).trapTval    := u.trapTval
      robIo.alloc(i).trapGaddr   := u.trapGaddr
    robIo.allocCount     := fbCount
    robIo.allocFire      := dispFire
    robIo.branchSquash   := branchSquash
    robIo.squashRobPtr   := squashRobPtr
    robIo.memViolation   := lsqIo.memViolation
    robIo.violRobPtr     := lsqIo.violRobPtr
    robIo.fenceCanRetire := lsqIo.memIdle & !dcBusy & vecIdle & (!robIo.headIsFenceI | fenceIFlushed)
    robIo.irqTake        := irqTake

  private def wireRenamesAndLsq(
    parameter: DitDahA3Parameter,
    fbValid: Referable[Bool],
    fbUops: Ref[Vec[DecodedUop]],
    renIo: Interface[DitDahA3RenameIO],
    fpRenIo: Interface[DitDahA3FpRenameIO],
    vecRenIo: Option[Interface[DitDahA3VectorRenameIO]],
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
    val ab    = parameter.archRegBits
    val rpb   = parameter.robPtrBits
    val pb    = parameter.physRegBits
    val fpb   = parameter.fpPhysRegBits
    val pdstB = math.max(pb, fpb)

    val dispBranchRobPtr = Wire(UInt(rpb))
    dispBranchRobPtr := robIo.allocPtrs(0)
    for i <- 1 until 4 do
      when(fbValid & fbUops(i).valid & fbUops(i).isBranch) { dispBranchRobPtr := robIo.allocPtrs(i) }

    for i <- 0 until 4 do
      val u = fbUops(i)
      renIo.disp(i).valid    := fbValid & u.valid
      renIo.disp(i).rs1      := u.rs1.asBits.bits(ab - 1, 0).asUInt
      renIo.disp(i).rs2      := u.rs2.asBits.bits(ab - 1, 0).asUInt
      renIo.disp(i).rd       := u.rd.asBits.bits(ab - 1, 0).asUInt
      renIo.disp(i).writesRd := u.writesRd
      renIo.disp(i).isBranch := u.isBranch

      fpRenIo.disp(i).valid     := fbValid & u.valid
      fpRenIo.disp(i).frs1      := u.frs1.asBits.bits(ab - 1, 0).asUInt
      fpRenIo.disp(i).frs2      := u.frs2.asBits.bits(ab - 1, 0).asUInt
      fpRenIo.disp(i).frs3      := u.frs3.asBits.bits(ab - 1, 0).asUInt
      fpRenIo.disp(i).frd       := u.frd.asBits.bits(ab - 1, 0).asUInt
      fpRenIo.disp(i).writesFrd := u.writesFrd
      fpRenIo.disp(i).isBranch  := u.isBranch

      val retOk = robIo.retire(i).valid & !robIo.retire(i).trap
      renIo.retire(i).valid    := retOk
      renIo.retire(i).rd       := robIo.retire(i).rd.asBits.bits(ab - 1, 0).asUInt
      renIo.retire(i).writesRd := robIo.retire(i).writesRd
      renIo.retire(i).pdst     := robIo.retire(i).pdst
      renIo.retire(i).oldPdst  := robIo.retire(i).oldPdst

      fpRenIo.retire(i).valid     := retOk
      fpRenIo.retire(i).frd       := robIo.retire(i).frd.asBits.bits(ab - 1, 0).asUInt
      fpRenIo.retire(i).writesFrd := robIo.retire(i).writesFrd
      fpRenIo.retire(i).pdst      := robIo.retire(i).fpPdst
      fpRenIo.retire(i).oldPdst   := robIo.retire(i).fpOldPdst

      vecRenIo.foreach { vr =>
        vr.disp(i).valid       := fbValid & u.valid
        vr.disp(i).vs1         := u.vecVs1.asBits.bits(ab - 1, 0).asUInt
        vr.disp(i).vs2         := u.vecVs2.asBits.bits(ab - 1, 0).asUInt
        vr.disp(i).vd          := u.vecVd.asBits.bits(ab - 1, 0).asUInt
        vr.disp(i).writesVd    := u.vecWritesVd
        vr.disp(i).isBranch    := u.isBranch
        vr.retire(i).valid     := retOk
        vr.retire(i).vd        := robIo.retire(i).vecVd.asBits.bits(ab - 1, 0).asUInt
        vr.retire(i).writesVd  := robIo.retire(i).vecWritesVd
        vr.retire(i).physVd    := robIo.retire(i).vecPhysVd
        vr.retire(i).oldPhysVd := robIo.retire(i).vecOldPhysVd
      }

      lsqIo.alloc(i).valid       := fbValid & u.valid
      lsqIo.alloc(i).isLoad      := u.isLoad
      lsqIo.alloc(i).isStore     := u.isStore
      lsqIo.alloc(i).robPtr      := robIo.allocPtrs(i)
      lsqIo.alloc(i).pdst        := u.writesFrd.?(zeroExt(fpRenIo.dispOut(i).pdst, fpb, pdstB), zeroExt(renIo.dispOut(i).pdst, pb, pdstB))
      lsqIo.alloc(i).writesRd    := u.writesRd
      lsqIo.alloc(i).writesFrd   := u.writesFrd
      lsqIo.alloc(i).memSize     := u.memSize
      lsqIo.alloc(i).memUnsigned := u.memUnsigned
      lsqIo.retireValid(i)       := retOk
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

    fpRenIo.dispFire         := dispFire
    fpRenIo.dispBranchRobPtr := dispBranchRobPtr
    fpRenIo.robHead          := robIo.headPtr
    fpRenIo.branchResolve    := branchResolve
    fpRenIo.resolveCkptId    := bruCkptId
    fpRenIo.branchRestore    := branchSquash
    fpRenIo.restoreCkptId    := bruCkptId
    fpRenIo.squashRobPtr     := squashRobPtr
    fpRenIo.trapFlush        := coreFlush

    vecRenIo.foreach { vr =>
      vr.dispFire         := dispFire
      vr.dispBranchRobPtr := dispBranchRobPtr
      vr.robHead          := robIo.headPtr
      vr.branchResolve    := branchResolve
      vr.resolveCkptId    := bruCkptId
      vr.branchRestore    := branchSquash
      vr.restoreCkptId    := bruCkptId
      vr.squashRobPtr     := squashRobPtr
      vr.trapFlush        := coreFlush
    }

    lsqIo.allocFire     := dispFire
    lsqIo.robHead       := robIo.headPtr
    lsqIo.retireTrap    := robIo.retireTrap
    lsqIo.fenceWait     := robIo.hasBarrier | amoBusy
    lsqIo.barrierRobPtr := robIo.hasBarrier.?(robIo.barrierRobPtr, robIo.headPtr)
    lsqIo.branchSquash  := branchSquash
    lsqIo.squashRobPtr  := squashRobPtr
    lsqIo.trapFlush     := coreFlush

  private def wireIssueQueues(
    parameter: DitDahA3Parameter,
    fbValid: Referable[Bool],
    fbUops: Ref[Vec[DecodedUop]],
    dispHasBranch: Referable[Bool],
    dispFire: Referable[Bool],
    renIo: Interface[DitDahA3RenameIO],
    fpRenIo: Interface[DitDahA3FpRenameIO],
    robIo: Interface[DitDahA3RobIO],
    lsqIo: Interface[DitDahA3LsqIO],
    prfReadyMask: Ref[Vec[Bool]],
    fpPrfReadyMask: Ref[Vec[Bool]],
    iqs: Seq[Interface[DitDahA3IssueQueueIO]],
    fpIqs: Seq[Interface[DitDahA3FpIssueQueueIO]],
    coreFlush: Referable[Bool],
    branchSquash: Referable[Bool],
    squashRobPtr: Referable[UInt],
    intCdbValids: Seq[Referable[Bool]],
    intCdbPdsts: Seq[Referable[UInt]],
    fpCdbValids: Seq[Referable[Bool]],
    fpCdbPdsts: Seq[Referable[UInt]]
  )(using Arena, Context, Block, InstanceContext): Unit =
    val physN   = parameter.intPrfEntries
    val fpPhysN = parameter.fpPrfEntries
    val pb      = parameter.physRegBits
    val fpb     = parameter.fpPhysRegBits
    val pdstB   = math.max(pb, fpb)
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

    def fpPrfReady(preg: Referable[UInt]): Referable[Bool] =
      val r = Wire(Bool())
      r := fpPrfReadyMask(0)
      for p <- 1 until fpPhysN do when(preg === p.U(fpb)) { r := fpPrfReadyMask(p) }
      r

    def intRaw(lane: Int, reg: Referable[UInt]): Referable[Bool] =
      if lane == 0 then false.B
      else (0 until lane).map[Referable[Bool]] { j =>
        fbUops(j).valid & fbUops(j).writesRd & (fbUops(j).rd === reg) & (reg =/= 0.U(5))
      }.reduce(_ | _)

    def fpRaw(lane: Int, reg: Referable[UInt]): Referable[Bool] =
      if lane == 0 then false.B
      else (0 until lane).map[Referable[Bool]] { j =>
        fbUops(j).valid & fbUops(j).writesFrd & (fbUops(j).frd === reg)
      }.reduce(_ | _)

    val intPayloads = Seq.tabulate(4) { lane =>
      val u    = fbUops(lane)
      val fpS2 = u.isStore & u.isFpMem
      val r1   = !u.usesRs1 | (!intRaw(lane, u.rs1) & prfReady(renIo.dispOut(lane).prs1))
      val r2   = fpS2.?(
        !u.usesFrs2 | (!fpRaw(lane, u.frs2) & fpPrfReady(fpRenIo.dispOut(lane).prs2)),
        !u.usesRs2 | (!intRaw(lane, u.rs2) & prfReady(renIo.dispOut(lane).prs2))
      )
      val p = Wire(new IqEntryPayload(pb, rpb, cb, ftqPtrB, lsuIdxB, fpb))
      p.robPtr       := robIo.allocPtrs(lane)
      p.pc           := u.pc
      p.insn         := u.execInsn
      p.insnLen2     := u.insnLen2
      p.aluOp        := u.aluOp
      p.isBitManip   := u.isBitManip
      p.isWord       := u.isWord
      p.useImm       := u.useImm
      p.brOp         := u.brOp
      p.isCondBranch := u.isCondBranch
      p.isCall       := u.isCall
      p.isRet        := u.isRet
      p.predTaken    := u.predTaken
      p.predTarget   := u.predTarget
      p.ckptId       := renIo.allocCkptId
      p.ftqPtr       := u.ftqPtr
      p.isStore      := u.isStore
      p.isFpSrc2     := fpS2
      p.memSize      := u.memSize
      p.memUnsigned  := u.memUnsigned
      p.lsuIdx       := u.isStore.?(
        zeroExt(lsqIo.allocSqIdx(lane), sqIdxB, lsuIdxB),
        zeroExt(lsqIo.allocLqIdx(lane), lqIdxB, lsuIdxB)
      )
      p.prs1     := renIo.dispOut(lane).prs1
      p.prs2     := fpS2.?(zeroExt(fpRenIo.dispOut(lane).prs2, fpb, pdstB), zeroExt(renIo.dispOut(lane).prs2, pb, pdstB))
      p.rdy1     := r1
      p.rdy2     := r2
      p.pdst     := renIo.dispOut(lane).pdst
      p.writesRd := u.writesRd
      p.imm      := u.imm
      p
    }

    val fpPayloads = Seq.tabulate(4) { lane =>
      val u     = fbUops(lane)
      val intS1 = u.fpUsesIntRs1
      val r1    = intS1.?(
        !u.usesRs1 | (!intRaw(lane, u.rs1) & prfReady(renIo.dispOut(lane).prs1)),
        !u.usesFrs1 | (!fpRaw(lane, u.frs1) & fpPrfReady(fpRenIo.dispOut(lane).prs1))
      )
      val r2 = !u.usesFrs2 | (!fpRaw(lane, u.frs2) & fpPrfReady(fpRenIo.dispOut(lane).prs2))
      val r3 = !u.usesFrs3 | (!fpRaw(lane, u.frs3) & fpPrfReady(fpRenIo.dispOut(lane).prs3))
      val p  = Wire(new FpIqEntryPayload(pb, fpb, rpb))
      p.robPtr     := robIo.allocPtrs(lane)
      p.insn       := u.execInsn
      p.rm         := u.fpRm
      p.usesIntRs1 := intS1
      p.prs1       := intS1.?(zeroExt(renIo.dispOut(lane).prs1, pb, pdstB), zeroExt(fpRenIo.dispOut(lane).prs1, fpb, pdstB))
      p.prs2       := fpRenIo.dispOut(lane).prs2
      p.prs3       := fpRenIo.dispOut(lane).prs3
      p.rdy1       := r1
      p.rdy2       := r2
      p.rdy3       := r3
      p.pdst       := u.writesFrd.?(zeroExt(fpRenIo.dispOut(lane).pdst, fpb, pdstB), zeroExt(renIo.dispOut(lane).pdst, pb, pdstB))
      p.writesRd   := u.writesRd
      p.writesFrd  := u.writesFrd
      p
    }

    val isAluLane = Seq.tabulate(4)(i => fbValid & fbUops(i).valid & (fbUops(i).execUnit === DitDahA3Op.UnitAlu.U(3)))
    val isBrLane  = Seq.tabulate(4)(i => fbValid & fbUops(i).valid & (fbUops(i).execUnit === DitDahA3Op.UnitBr.U(3)))
    val isLsuLane = Seq.tabulate(4)(i => fbValid & fbUops(i).valid & (fbUops(i).execUnit === DitDahA3Op.UnitLsu.U(3)))
    val isMduLane = Seq.tabulate(4)(i => fbValid & fbUops(i).valid & (fbUops(i).execUnit === DitDahA3Op.UnitMdu.U(3)))
    val isFpLane  = Seq.tabulate(4)(i => fbValid & fbUops(i).valid & (fbUops(i).execUnit === DitDahA3Op.UnitFp.U(3)))

    val Seq(iq0Io, iq1Io, brIqIo, lsuIq0Io, lsuIq1Io, mduIqIo) = iqs
    val Seq(fpIq0Io, fpIq1Io) = fpIqs

    iq0Io.enqValid(0) := isAluLane(0); iq0Io.enqValid(1) := isAluLane(2)
    iq0Io.enqBits(0)  :<= intPayloads(0); iq0Io.enqBits(1) :<= intPayloads(2); iq0Io.enqFire := dispFire
    iq1Io.enqValid(0) := isAluLane(1); iq1Io.enqValid(1) := isAluLane(3)
    iq1Io.enqBits(0)  :<= intPayloads(1); iq1Io.enqBits(1) :<= intPayloads(3); iq1Io.enqFire := dispFire

    lsuIq0Io.enqValid(0) := isLsuLane(0); lsuIq0Io.enqValid(1) := isLsuLane(2)
    lsuIq0Io.enqBits(0)  :<= intPayloads(0); lsuIq0Io.enqBits(1) :<= intPayloads(2); lsuIq0Io.enqFire := dispFire
    lsuIq1Io.enqValid(0) := isLsuLane(1); lsuIq1Io.enqValid(1) := isLsuLane(3)
    lsuIq1Io.enqBits(0)  :<= intPayloads(1); lsuIq1Io.enqBits(1) :<= intPayloads(3); lsuIq1Io.enqFire := dispFire

    // Route up to 2 MDU ops per dispatch group cleanly into mduIq (dispatch stalls if >2 MDU ops).
    val mduSlot0V = isMduLane(0) | isMduLane(1)
    val mduSlot0P = isMduLane(0).?(intPayloads(0), intPayloads(1))
    val mduSlot1V = isMduLane(2) | isMduLane(3)
    val mduSlot1P = isMduLane(2).?(intPayloads(2), intPayloads(3))
    val mduTwo01  = isMduLane(0) & isMduLane(1)
    val mduTwo23  = isMduLane(2) & isMduLane(3)
    mduIqIo.enqValid(0) := mduTwo01.?(true.B, mduTwo23.?(true.B, mduSlot0V))
    mduIqIo.enqValid(1) := mduTwo01.?(true.B, mduTwo23.?(true.B, mduSlot1V))
    mduIqIo.enqBits(0)  :<= mduTwo01.?(intPayloads(0), mduTwo23.?(intPayloads(2), mduSlot0P))
    mduIqIo.enqBits(1)  :<= mduTwo01.?(intPayloads(1), mduTwo23.?(intPayloads(3), mduSlot1P))
    mduIqIo.enqFire     := dispFire

    val brPayload = Wire(new IqEntryPayload(pb, rpb, cb, ftqPtrB, lsuIdxB, fpb))
    brPayload :<= intPayloads(0)
    for i <- 1 until 4 do when(isBrLane(i)) { brPayload :<= intPayloads(i) }
    brIqIo.enqValid(0) := dispHasBranch; brIqIo.enqValid(1) := false.B
    brIqIo.enqBits(0)  :<= brPayload; brIqIo.enqBits(1) :<= brPayload; brIqIo.enqFire := dispFire

    fpIq0Io.enqValid(0) := isFpLane(0); fpIq0Io.enqValid(1) := isFpLane(2)
    fpIq0Io.enqBits(0)  :<= fpPayloads(0); fpIq0Io.enqBits(1) :<= fpPayloads(2); fpIq0Io.enqFire := dispFire
    fpIq1Io.enqValid(0) := isFpLane(1); fpIq1Io.enqValid(1) := isFpLane(3)
    fpIq1Io.enqBits(0)  :<= fpPayloads(1); fpIq1Io.enqBits(1) :<= fpPayloads(3); fpIq1Io.enqFire := dispFire

    for iq <- iqs do
      iq.inOrderOnly  := false.B
      iq.flush        := coreFlush
      iq.branchSquash := branchSquash
      iq.robHead      := robIo.headPtr
      iq.squashRobPtr := squashRobPtr
      for c <- 0 until 5 do
        iq.cdb(c).valid := intCdbValids(c)
        iq.cdb(c).pdst  := intCdbPdsts(c)
      for c <- 0 until 3 do
        iq.fpCdb(c).valid := fpCdbValids(c)
        iq.fpCdb(c).pdst  := fpCdbPdsts(c)

    for fiq <- fpIqs do
      fiq.flush        := coreFlush
      fiq.branchSquash := branchSquash
      fiq.robHead      := robIo.headPtr
      fiq.squashRobPtr := squashRobPtr
      for c <- 0 until 5 do
        fiq.intCdb(c).valid := intCdbValids(c)
        fiq.intCdb(c).pdst  := intCdbPdsts(c)
      for c <- 0 until 3 do
        fiq.fpCdb(c).valid := fpCdbValids(c)
        fiq.fpCdb(c).pdst  := fpCdbPdsts(c)

  private def wireDvProbe(
    parameter: DitDahA3Parameter,
    robIo: Interface[DitDahA3RobIO],
    csrIo: Interface[DitDahA3CsrIO],
    sysExecOut: Referable[SysExecOut],
    irqTake: Referable[Bool],
    probe: ProbeInterface[DitDahA3Probe]
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope, Seq[LayerTree]): Unit =
    if parameter.enableTrace then
      val orderReg = RegInit(0.U(64))
      val retValid = (robIo.retireCount > 0.U(3)) | irqTake
      val effCount = irqTake.?(1.U(3), robIo.retireCount)
      when(retValid) {
        orderReg := (orderReg + (0.B(61) ## effCount.asBits).asUInt).asBits.bits(63, 0).asUInt
      }

      def packLanes(f: Referable[RobRetireEntry] => Referable[Bits]): Referable[UInt] =
        (f(robIo.retire(3)) ## f(robIo.retire(2)) ## f(robIo.retire(1)) ## f(robIo.retire(0))).asUInt

      val pc0      = irqTake.?(robIo.headPc.asBits, robIo.retire(0).valid.?(robIo.retire(0).pc.asBits, 0.B(64)))
      val insn0    = irqTake.?(0.B(32), robIo.retire(0).valid.?(robIo.retire(0).insn.asBits, 0.B(32)))
      val npc0     = (irqTake | robIo.retireTrap).?(csrIo.trapTargetPc.asBits, robIo.retire(0).valid.?(robIo.retire(0).nextPc.asBits, 0.B(64)))
      val trap0    = irqTake | (robIo.retire(0).valid & robIo.retire(0).trap)
      val cause0   = irqTake.?(csrIo.interruptCause.asBits, (robIo.retire(0).valid & robIo.retire(0).trap).?((0.B(58) ## robIo.retire(0).trapCause.asBits), 0.B(64)))
      val tval0    = irqTake.?(0.B(64), (robIo.retire(0).valid & robIo.retire(0).trap).?(robIo.retire(0).trapTval.asBits, 0.B(64)))

      val pcPack    = (robIo.retire(3).valid.?(robIo.retire(3).pc.asBits, 0.B(64)) ## robIo.retire(2).valid.?(robIo.retire(2).pc.asBits, 0.B(64)) ## robIo.retire(1).valid.?(robIo.retire(1).pc.asBits, 0.B(64)) ## pc0).asUInt
      val insnPack  = (robIo.retire(3).valid.?(robIo.retire(3).insn.asBits, 0.B(32)) ## robIo.retire(2).valid.?(robIo.retire(2).insn.asBits, 0.B(32)) ## robIo.retire(1).valid.?(robIo.retire(1).insn.asBits, 0.B(32)) ## insn0).asUInt
      val npcPack   = (robIo.retire(3).valid.?(robIo.retire(3).nextPc.asBits, 0.B(64)) ## robIo.retire(2).valid.?(robIo.retire(2).nextPc.asBits, 0.B(64)) ## robIo.retire(1).valid.?(robIo.retire(1).nextPc.asBits, 0.B(64)) ## npc0).asUInt
      val rdPack    = packLanes(r => (r.valid & !irqTake).?(r.writesFrd.?(r.frd.asBits, r.writesRd.?(r.rd.asBits, 0.B(5))), 0.B(5)))
      val rdWrPack  = packLanes(r => (r.valid & !irqTake & r.writesRd).asBits)
      val frdWrPack = packLanes(r => (r.valid & !irqTake & r.writesFrd).asBits)
      val fflgPack  = packLanes(r => (r.valid & !irqTake).?(r.fflags.asBits, 0.B(5)))
      val valPack   = packLanes(r => (r.valid & !irqTake & (r.writesRd | r.writesFrd)).?(r.value.asBits, 0.B(64)))
      val trapPack  = ((robIo.retire(3).valid & robIo.retire(3).trap).asBits ## (robIo.retire(2).valid & robIo.retire(2).trap).asBits ## (robIo.retire(1).valid & robIo.retire(1).trap).asBits ## trap0.asBits).asUInt
      val causePack = (0.B(192) ## cause0).asUInt
      val tvalPack  = (0.B(192) ## tval0).asUInt

      layer("DV") {
        probe.valid.get       <== retValid
        probe.retireCount.get <== effCount
        probe.order.get       <== orderReg
        probe.pc.get          <== pcPack
        probe.instruction.get <== insnPack
        probe.nextPc.get      <== npcPack
        probe.rd.get          <== rdPack
        probe.rdWrite.get     <== rdWrPack
        probe.frdWrite.get    <== frdWrPack
        probe.fflags.get      <== fflgPack
        probe.priv.get        <== (sysExecOut.pending & !irqTake).?(sysExecOut.execPriv, csrIo.privilege)
        probe.value.get       <== valPack
        probe.trap.get        <== trapPack
        probe.cause.get       <== causePack
        probe.tval.get        <== tvalPack
        probe.memValid.get    <== (!irqTake & robIo.retire(0).valid & robIo.retire(0).memValid)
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
    redirect: Referable[Bool],
    hold: Option[Referable[Bool]] = None
  )(using Arena, Context, Block, InstanceContext): Unit =
    val fire   = iss.valid & iss.ready & !redirect
    val doHold = hold.getOrElse(false.B)
    when(!doHold) {
      validReg := fire
      when(fire) {
        pipeReg.valid        := true.B
        pipeReg.robPtr       := iss.bits.robPtr
        pipeReg.pc           := iss.bits.pc
        pipeReg.insn         := iss.bits.insn
        pipeReg.insnLen2     := iss.bits.insnLen2
        pipeReg.aluOp        := iss.bits.aluOp
        pipeReg.isBitManip   := iss.bits.isBitManip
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
    }

  private def wireFpuPipe(
    parameter: DitDahA3Parameter,
    fpIqIo: Interface[DitDahA3FpIssueQueueIO],
    fpuIo: Interface[DitDahA3FpuIO],
    intData: Referable[UInt],
    fpA: Referable[UInt],
    fpB: Referable[UInt],
    fpC: Referable[UInt],
    robHead: Referable[UInt],
    coreFlush: Referable[Bool],
    branchSquash: Referable[Bool],
    squashRobPtr: Referable[UInt],
    respReady: Referable[Bool]
  )(using Arena, Context, Block, InstanceContext): Unit =
    fpIqIo.issue.ready            := fpuIo.req.ready
    fpuIo.req.valid               := fpIqIo.issue.valid
    fpuIo.req.bits.instruction    := fpIqIo.issue.bits.insn
    fpuIo.req.bits.a              := fpIqIo.issue.bits.usesIntRs1.?(intData, fpA)
    fpuIo.req.bits.b              := fpB
    fpuIo.req.bits.c              := fpC
    fpuIo.req.bits.roundingMode   := fpIqIo.issue.bits.rm
    fpuIo.req.bits.robPtr         := fpIqIo.issue.bits.robPtr
    fpuIo.req.bits.pdst           := fpIqIo.issue.bits.pdst
    fpuIo.req.bits.writesRd       := fpIqIo.issue.bits.writesRd
    fpuIo.req.bits.writesFrd      := fpIqIo.issue.bits.writesFrd
    fpuIo.resp.ready              := respReady
    fpuIo.flush                   := coreFlush
    fpuIo.branchSquash            := branchSquash
    fpuIo.robHead                 := robHead
    fpuIo.squashRobPtr            := squashRobPtr

  private def wireFrontendControl(
    feIo: Interface[DitDahA3FrontendIO],
    robIo: Interface[DitDahA3RobIO],
    csrIo: Interface[DitDahA3CsrIO],
    exBru: Reg[ExPipeReg],
    bruRes: Referable[BruResult],
    bruFire: Referable[Bool],
    branchSquash: Referable[Bool],
    redirectPc: Referable[UInt],
    dispFire: Referable[Bool],
    rnmiTake: Referable[Bool],
    rnmiTargetPc: Referable[UInt],
    debugResume: Referable[Bool],
    debugResumePc: Referable[UInt],
    debugPauseFetch: Referable[Bool]
  )(using Arena, Context, Block, InstanceContext): Unit =
    feIo.trapFlush      := robIo.trapFlush
    feIo.trapTargetPc   := rnmiTake.?(rnmiTargetPc, csrIo.trapTargetPc)
    feIo.sysFlush       := robIo.sysFlush | debugResume
    feIo.sysNextPc      := debugResume.?(debugResumePc, robIo.sysNextPc)
    feIo.debugHalt.foreach(_ := debugPauseFetch)
    feIo.replayFlush    := robIo.replayFlush
    feIo.replayPc       := robIo.replayPc
    feIo.branchSquash   := branchSquash
    feIo.redirectPc     := redirectPc
    feIo.bruFtqPtr      := exBru.ftqPtr
    feIo.bruFire        := bruFire
    feIo.bruTrap        := bruRes.trap
    feIo.bruPc          := exBru.pc
    feIo.bruTaken       := bruRes.taken
    feIo.bruTargetPc    := bruRes.targetPc
    feIo.bruIsCond      := exBru.isCondBranch
    feIo.bruIsCall      := exBru.isCall
    feIo.bruIsRet       := exBru.isRet
    feIo.bruInsnLen2    := exBru.insnLen2
    feIo.bruMispred     := bruRes.mispredicted
    feIo.ftqCommitValid := (0 until 4).map[Referable[Bool]](i => robIo.retire(i).valid & robIo.retire(i).ftqEnd).reduce(_ | _)
    feIo.dispFire       := dispFire
    feIo.privilege      := csrIo.privilege
    feIo.virtualMode    := csrIo.virtualMode
    feIo.fpEnabled      := csrIo.fpEnabled
    feIo.csrFrm         := csrIo.frm
    feIo.pmpState.foreach(_ :<= csrIo.pmp.get)

  private def wireRobWritebacks(
    parameter: DitDahA3Parameter,
    robIo: Interface[DitDahA3RobIO],
    exAlu0: Reg[ExPipeReg], alu0Fire: Referable[Bool], alu0Val: Referable[UInt],
    exAlu1: Reg[ExPipeReg], alu1Fire: Referable[Bool], alu1Val: Referable[UInt],
    exBru: Reg[ExPipeReg], bruFire: Referable[Bool], bruRes: Referable[BruResult],
    lsqIo: Interface[DitDahA3LsqIO], amoIo: Interface[DitDahA3AtomicIO],
    sysWinsWb4: Referable[Bool], sysExecOut: Referable[SysExecOut],
    mduWinsWb4: Referable[Bool], mduIo: Interface[DitDahA3MulDivIO],
    vecWinsWb4: Referable[Bool], vecRobPtr: Referable[UInt],
    vecScalarValid: Referable[Bool], vecScalarVal: Referable[UInt], vecFflags: Referable[UInt],
    vecFault: Referable[Bool], vecCause: Referable[UInt], vecTval: Referable[UInt], vecGaddr: Referable[UInt],
    fpu0WbFire: Referable[Bool], fpu0Io: Interface[DitDahA3FpuIO],
    fpu1WbFire: Referable[Bool], fpu1Io: Interface[DitDahA3FpuIO]
  )(using Arena, Context, Block, InstanceContext): Unit =
    val rpb = parameter.robPtrBits
    for w <- 0 until 7 do
      robIo.wb(w).valid := false.B; robIo.wb(w).robPtr := 0.U(rpb); robIo.wb(w).value := 0.U(64)
      robIo.wb(w).fflags := 0.U(5)
      robIo.wb(w).hasNextPc := false.B; robIo.wb(w).nextPc := 0.U(64)
      robIo.wb(w).trap := false.B; robIo.wb(w).trapCause := 0.U(6); robIo.wb(w).trapTval := 0.U(64); robIo.wb(w).trapGaddr := 0.U(64)
      robIo.wb(w).memValid := false.B; robIo.wb(w).memWrite := false.B
      robIo.wb(w).memAddr := 0.U(64); robIo.wb(w).memMask := 0.U(8); robIo.wb(w).memData := 0.U(64)

    val lsuV = lsqIo.wb.valid | amoIo.wb.valid
    val lsuWrAny = lsqIo.wb.valid.?(lsqIo.wb.writesRd | lsqIo.wb.writesFrd, amoIo.wb.writesRd)
    robIo.wb(0).valid := alu0Fire; robIo.wb(0).robPtr := exAlu0.robPtr; robIo.wb(0).value := exAlu0.writesRd.?(alu0Val, 0.U(64))
    robIo.wb(1).valid := alu1Fire; robIo.wb(1).robPtr := exAlu1.robPtr; robIo.wb(1).value := exAlu1.writesRd.?(alu1Val, 0.U(64))
    robIo.wb(2).valid := bruFire;  robIo.wb(2).robPtr := exBru.robPtr;  robIo.wb(2).value := exBru.writesRd.?(bruRes.value, 0.U(64))
    robIo.wb(2).hasNextPc := true.B; robIo.wb(2).nextPc := bruRes.nextPc
    robIo.wb(2).trap := bruRes.trap; robIo.wb(2).trapCause := (0.B(2) ## bruRes.trapCause.asBits).asUInt; robIo.wb(2).trapTval := bruRes.trapTval
    robIo.wb(3).valid     := lsuV
    robIo.wb(3).robPtr    := lsqIo.wb.valid.?(lsqIo.wb.robPtr, amoIo.wb.robPtr)
    robIo.wb(3).value     := lsuWrAny.?(lsqIo.wb.valid.?(lsqIo.wb.value, amoIo.wb.value), 0.U(64))
    robIo.wb(3).trap      := lsqIo.wb.valid.?(lsqIo.wb.trap, amoIo.wb.trap)
    robIo.wb(3).trapCause := lsqIo.wb.valid.?(lsqIo.wb.trapCause, amoIo.wb.trapCause)
    robIo.wb(3).trapTval  := lsqIo.wb.valid.?(lsqIo.wb.trapTval, amoIo.wb.trapTval)
    robIo.wb(3).trapGaddr := lsqIo.wb.valid.?(lsqIo.wb.trapGaddr, amoIo.wb.trapGaddr)
    robIo.wb(3).memValid  := lsqIo.wb.valid.?(lsqIo.wb.memValid, amoIo.wb.memValid)
    robIo.wb(3).memWrite  := lsqIo.wb.valid.?(lsqIo.wb.memWrite, amoIo.wb.memWrite)
    robIo.wb(3).memAddr   := lsqIo.wb.valid.?(lsqIo.wb.memAddr, amoIo.wb.memAddr)
    robIo.wb(3).memMask   := lsqIo.wb.valid.?(lsqIo.wb.memMask, amoIo.wb.memMask)
    robIo.wb(3).memData   := lsqIo.wb.valid.?(lsqIo.wb.memData, amoIo.wb.memData)
    robIo.wb(4).valid     := sysWinsWb4 | mduWinsWb4 | vecWinsWb4
    robIo.wb(4).robPtr    := sysWinsWb4.?(robIo.headSys.robPtr, mduWinsWb4.?(mduIo.resp.bits.robPtr, vecRobPtr))
    robIo.wb(4).value     := sysWinsWb4.?(sysExecOut.rdVal, mduWinsWb4.?(mduIo.resp.bits.writesRd.?(mduIo.resp.bits.value, 0.U(64)), vecScalarValid.?(vecScalarVal, 0.U(64))))
    robIo.wb(4).fflags    := vecWinsWb4.?(vecFflags, 0.U(5))
    robIo.wb(4).hasNextPc := sysWinsWb4 & sysExecOut.hasNpc
    robIo.wb(4).nextPc    := sysExecOut.nextPc
    robIo.wb(4).trap      := (sysWinsWb4 & sysExecOut.trap) | (vecWinsWb4 & vecFault)
    robIo.wb(4).trapCause := sysWinsWb4.?(sysExecOut.cause, vecCause)
    robIo.wb(4).trapTval  := sysWinsWb4.?(sysExecOut.tval, vecTval)
    robIo.wb(4).trapGaddr := vecWinsWb4.?(vecGaddr, 0.U(64))
    robIo.wb(5).valid     := fpu0WbFire
    robIo.wb(5).robPtr    := fpu0Io.resp.bits.robPtr
    robIo.wb(5).value     := fpu0Io.resp.bits.value
    robIo.wb(5).fflags    := fpu0Io.resp.bits.flags
    robIo.wb(6).valid     := fpu1WbFire
    robIo.wb(6).robPtr    := fpu1Io.resp.bits.robPtr
    robIo.wb(6).value     := fpu1Io.resp.bits.value
    robIo.wb(6).fflags    := fpu1Io.resp.bits.flags

  private def wirePrfPorts(
    parameter: DitDahA3Parameter,
    prfIo: Interface[DitDahA3PrfIO],
    fpPrfIo: Interface[DitDahA3FpPrfIO],
    iqs: Seq[Interface[DitDahA3IssueQueueIO]],
    fpIqs: Seq[Interface[DitDahA3FpIssueQueueIO]],
    robIo: Interface[DitDahA3RobIO],
    renIo: Interface[DitDahA3RenameIO],
    fpRenIo: Interface[DitDahA3FpRenameIO],
    fbUops: Ref[Vec[DecodedUop]],
    dispFire: Referable[Bool],
    sysWantPrf: Referable[Bool],
    amoWantPrf: Referable[Bool],
    vecWantPrf: Referable[Bool],
    vecPhysRs1: Referable[UInt],
    vecPhysRs2: Referable[UInt],
    vecPhysFrs1: Referable[UInt],
    fpu0NeedInt: Referable[Bool],
    fpu1NeedInt: Referable[Bool],
    branchSquash: Referable[Bool],
    coreFlush: Referable[Bool],
    intCdbValids: Seq[Referable[Bool]],
    intCdbPdsts: Seq[Referable[UInt]],
    intWbDatas: Seq[Referable[UInt]],
    fpCdbValids: Seq[Referable[Bool]],
    fpCdbPdsts: Seq[Referable[UInt]],
    fpWbDatas: Seq[Referable[UInt]]
  )(using Arena, Context, Block, InstanceContext): Unit =
    val pb  = parameter.physRegBits
    val fpb = parameter.fpPhysRegBits
    val Seq(iq0Io, iq1Io, brIqIo, lsuIq0Io, lsuIq1Io, mduIqIo) = iqs
    val Seq(fpIq0Io, fpIq1Io) = fpIqs

    prfIo.readAddr(0)  := iq0Io.issue.bits.prs1
    prfIo.readAddr(1)  := iq0Io.issue.bits.prs2.asBits.bits(pb - 1, 0).asUInt
    prfIo.readAddr(2)  := iq1Io.issue.bits.prs1
    prfIo.readAddr(3)  := iq1Io.issue.bits.prs2.asBits.bits(pb - 1, 0).asUInt
    prfIo.readAddr(4)  := brIqIo.issue.bits.prs1
    prfIo.readAddr(5)  := brIqIo.issue.bits.prs2.asBits.bits(pb - 1, 0).asUInt
    prfIo.readAddr(6)  := lsuIq0Io.issue.bits.prs1
    prfIo.readAddr(7)  := lsuIq0Io.issue.bits.prs2.asBits.bits(pb - 1, 0).asUInt
    prfIo.readAddr(8)  := sysWantPrf.?(robIo.headSys.prs1, amoWantPrf.?(robIo.headLsu.prs1, vecWantPrf.?(vecPhysRs1, lsuIq1Io.issue.bits.prs1)))
    prfIo.readAddr(9)  := sysWantPrf.?(robIo.headSys.prs2, amoWantPrf.?(robIo.headLsu.prs2, vecWantPrf.?(vecPhysRs2, lsuIq1Io.issue.bits.prs2.asBits.bits(pb - 1, 0).asUInt)))
    prfIo.readAddr(10) := fpu0NeedInt.?(fpIq0Io.issue.bits.prs1.asBits.bits(pb - 1, 0).asUInt, mduIqIo.issue.bits.prs1)
    prfIo.readAddr(11) := fpu1NeedInt.?(fpIq1Io.issue.bits.prs1.asBits.bits(pb - 1, 0).asUInt, mduIqIo.issue.bits.prs2.asBits.bits(pb - 1, 0).asUInt)

    fpPrfIo.readAddr(0) := fpIq0Io.issue.bits.prs1.asBits.bits(fpb - 1, 0).asUInt
    fpPrfIo.readAddr(1) := fpIq0Io.issue.bits.prs2
    fpPrfIo.readAddr(2) := fpIq0Io.issue.bits.prs3
    fpPrfIo.readAddr(3) := fpIq1Io.issue.bits.prs1.asBits.bits(fpb - 1, 0).asUInt
    fpPrfIo.readAddr(4) := fpIq1Io.issue.bits.prs2
    fpPrfIo.readAddr(5) := fpIq1Io.issue.bits.prs3
    fpPrfIo.readAddr(6) := lsuIq0Io.issue.bits.prs2.asBits.bits(fpb - 1, 0).asUInt
    fpPrfIo.readAddr(7) := vecWantPrf.?(vecPhysFrs1, lsuIq1Io.issue.bits.prs2.asBits.bits(fpb - 1, 0).asUInt)

    for w <- 0 until 5 do
      prfIo.write(w).valid := intCdbValids(w)
      prfIo.write(w).pdst  := intCdbPdsts(w)
      prfIo.write(w).data  := intWbDatas(w)
    for w <- 0 until 3 do
      fpPrfIo.write(w).valid := fpCdbValids(w)
      fpPrfIo.write(w).pdst  := fpCdbPdsts(w)
      fpPrfIo.write(w).data  := fpWbDatas(w)

    for i <- 0 until 4 do
      prfIo.allocValid(i)   := dispFire & fbUops(i).valid & fbUops(i).writesRd
      prfIo.allocPdst(i)    := renIo.dispOut(i).pdst
      fpPrfIo.allocValid(i) := dispFire & fbUops(i).valid & fbUops(i).writesFrd
      fpPrfIo.allocPdst(i)  := fpRenIo.dispOut(i).pdst

    prfIo.freeReadyMask   :<= renIo.restoredFreeMask
    prfIo.restoreReady    := branchSquash
    prfIo.flushAll        := coreFlush
    fpPrfIo.freeReadyMask :<= fpRenIo.restoredFreeMask
    fpPrfIo.restoreReady  := branchSquash
    fpPrfIo.flushAll      := coreFlush

  private def wireTriggerPowerAndArchPc(
    parameter: DitDahA3Parameter,
    io: Interface[DitDahA3Interface],
    robIo: Interface[DitDahA3RobIO],
    csrIo: Interface[DitDahA3CsrIO],
    frontendIo: Interface[DitDahA3FrontendIO],
    lsqIo: Interface[DitDahA3LsqIO],
    dcacheIo: Interface[DitDahA3DCacheIO],
    atomicIo: Interface[DitDahA3AtomicIO],
    vecIdle: Referable[Bool],
    triggers: Option[Instance[DitDahA3TriggersIO, DitDahA3UnitProbe]],
    powerCtrl: Option[Instance[DitDahA3PowerCtrlIO, DitDahA3UnitProbe]],
    debugHalted: Referable[Bool],
    debugResume: Referable[Bool],
    ebreakDebug: Referable[Bool],
    rnmiTake: Referable[Bool],
    irqTake: Referable[Bool],
    debugHaltFlush: Referable[Bool],
    trigFire: Referable[Bool],
    trigDebug: Referable[Bool],
    trigDebugEnter: Referable[Bool],
    wfiSleeping: Referable[Bool],
    wfiWakeAny: Referable[Bool],
    archPcReg: Reg[UInt],
    archBooted: Option[Reg[Bool]],
    effArchPc: Referable[UInt]
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope): Unit =
    when(debugResume) {
      archPcReg := csrIo.dpc.getOrElse(0.U(64))
    }.otherwise {
      when(rnmiTake) {
        archPcReg := csrIo.rnmiTargetPc.getOrElse(0.U(64))
      }.otherwise {
        when((robIo.retireTrap & !ebreakDebug) | irqTake) {
          archPcReg := csrIo.trapTargetPc
        }.otherwise {
          val anyRet = (0 until 4).map[Referable[Bool]](i => robIo.retire(i).valid & !robIo.retire(i).trap).reduce(_ | _)
          when(anyRet) {
            for i <- 0 until 4 do
              when(robIo.retire(i).valid & !robIo.retire(i).trap) {
                archPcReg := robIo.retire(i).nextPc
              }
          }.otherwise {
            archBooted.foreach { b =>
              when(!b) { archPcReg := effArchPc }
            }
          }
        }
      }
    }
    archBooted.foreach { b => when(!b) { b := true.B } }

    triggers.foreach { t =>
      t.io.commitTriggerFire := (robIo.retireTrap & trigFire & !trigDebug) | trigDebugEnter
      t.io.commitTriggerMask := t.io.matchMask
      t.io.commitRetire      := (robIo.retireCount > 0.U(3)) & !robIo.retireTrap & !debugHaltFlush
      t.io.commitTrap        := ((robIo.retireTrap & !ebreakDebug) | irqTake) & !debugHaltFlush
      t.io.commitTrapCause   := irqTake.?(csrIo.interruptCause, (0.B(58) ## robIo.retire(0).trapCause.asBits).asUInt)
    }

    io.coreSleeping.foreach(_ := wfiSleeping)
    powerCtrl.foreach { pc =>
      pc.io.clock          := io.clock
      pc.io.alwaysOnClock  := io.alwaysOnClock.get
      pc.io.reset          := io.reset
      pc.io.allHartsSleep  := wfiSleeping
      pc.io.fabricIdle     := frontendIo.axiIdle & lsqIo.memIdle & !dcacheIo.busy & !atomicIo.busy & vecIdle
      pc.io.wakePending    := wfiWakeAny
      pc.io.needL2Flush    := false.B
      pc.io.dftScanEnable  := io.dft.map(_.dftScanEnable).getOrElse(false.B)
      pc.io.dftClockBypass := io.dft.map(_.dftClockBypass).getOrElse(false.B)
      pc.io.dftResetBypass := io.dft.map(_.dftResetBypass).getOrElse(false.B)
      pc.io.dftMbistMode   := io.dft.map(_.dftMbistMode).getOrElse(false.B)
      pc.io.syscoAck.foreach(_ := pc.io.syscoReq.get)
      io.qChannel.get :<>= pc.io.qchannel
    }

  private def wireTriggerCheck(
    robIo: Interface[DitDahA3RobIO],
    csrIo: Interface[DitDahA3CsrIO],
    triggers: Option[Instance[DitDahA3TriggersIO, DitDahA3UnitProbe]],
    debugHalted: Referable[Bool],
    stepPending: Referable[Bool],
    trigFire: Wire[Bool],
    trigDebug: Wire[Bool],
    postTrigDebug: Wire[Bool],
    trigTval: Wire[UInt],
    trigActive: Wire[Bool]
  )(using Arena, Context, Block, InstanceContext): Unit =
    trigFire      := false.B
    trigDebug     := false.B
    postTrigDebug := false.B
    trigTval      := 0.U(64)
    trigActive    := false.B
    triggers.foreach { t =>
      t.io.csr :<>= csrIo.triggerCsr.get
      t.io.priv              := csrIo.privilege
      t.io.virt              := csrIo.virtualMode
      t.io.dataPriv          := csrIo.dataPrivilege
      t.io.dataVirt          := csrIo.dataVirtualMode
      t.io.checkExecValid    := !robIo.empty & !debugHalted & !robIo.headTrap
      t.io.checkExecHalfword := robIo.headInsnLen2
      t.io.checkPc           := robIo.headPc
      t.io.checkMemValid     := !robIo.empty & !debugHalted & !robIo.headTrap & robIo.headDone & robIo.headMemValid
      t.io.checkLoad         := !robIo.headMemWrite
      t.io.checkStore        := robIo.headMemWrite
      t.io.checkAddr         := robIo.headMemAddr
      t.io.checkSize         := (0.B(1) ## robIo.headMemSize.asBits).asUInt
      trigFire      := t.io.matchFire
      trigDebug     := t.io.matchDebug
      postTrigDebug := t.io.postTriggerDebug
      trigTval      := t.io.matchTval
      trigActive    := t.io.anyActive
    }
    robIo.trigFire.foreach(_ := trigFire)
    robIo.trigDebug.foreach(_ := trigDebug)
    robIo.trigTval.foreach(_ := trigTval)
    robIo.trigSerialize.foreach(_ := trigActive | stepPending)
    robIo.stepFlush.foreach(_ := stepPending)

  private def wireDebugAndIrq(
    parameter: DitDahA3Parameter,
    io: Interface[DitDahA3Interface],
    robIo: Interface[DitDahA3RobIO],
    csrIo: Interface[DitDahA3CsrIO],
    frontendIo: Interface[DitDahA3FrontendIO],
    lsqIo: Interface[DitDahA3LsqIO],
    dcacheIo: Interface[DitDahA3DCacheIO],
    atomicIo: Interface[DitDahA3AtomicIO],
    prfIo: Interface[DitDahA3PrfIO],
    fpPrfIo: Interface[DitDahA3FpPrfIO],
    renIo: Interface[DitDahA3RenameIO],
    fpRenIo: Interface[DitDahA3FpRenameIO],
    sysExecOut: Referable[SysExecOut],
    vecAnySent: Referable[Bool],
    trigFire: Referable[Bool],
    trigDebug: Referable[Bool],
    postTrigDebug: Referable[Bool],
    effArchPc: Referable[UInt]
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope): Referable[DebugCtrlOut] =
    val debugHalted       = csrIo.debugMode.getOrElse(false.B)
    val stepPending       = Option.when(parameter.enableDebug)(RegInit(false.B))
    val stepTrapPend      = Option.when(parameter.enableDebug)(RegInit(false.B))
    val postTrigDebugPend = Option.when(parameter.enableDebug && parameter.debugTriggers > 0)(RegInit(false.B))
    val haveResetReg      = Option.when(parameter.enableDebug)(RegInit(true.B))
    val resumeAckReg      = Option.when(parameter.enableDebug)(RegInit(false.B))
    val rnmiHeld          = Option.when(parameter.enableSmrnmi)(RegInit(false.B))

    val debugHaltReq     = io.debugCtrl.map(c => c.haltReq | c.resetHaltReq).getOrElse(false.B)
    val debugResumeReq   = io.debugCtrl.map(c => c.resumeReq & !c.haltReq).getOrElse(false.B)
    val debugResume      = parameter.enableDebug.B & debugHalted & debugResumeReq
    val ebreakDebug =
      if parameter.enableDebug then
        val isVirt = csrIo.virtualMode
        val ebrAllow = ((csrIo.privilege === 3.U(2)) & csrIo.dcsrEbreakM.get) |
          ((csrIo.privilege === 1.U(2)) & !isVirt & csrIo.dcsrEbreakS.get) |
          ((csrIo.privilege === 0.U(2)) & !isVirt & csrIo.dcsrEbreakU.get) |
          ((csrIo.privilege === 1.U(2)) & isVirt & csrIo.dcsrEbreakVS.get) |
          ((csrIo.privilege === 0.U(2)) & isVirt & csrIo.dcsrEbreakVU.get)
        !debugHalted & robIo.retire(0).valid & robIo.retire(0).trap & robIo.retire(0).isEbreak & ebrAllow
      else false.B
    val trigDebugEnter   = parameter.enableDebug.B & !debugHalted & !robIo.empty & trigFire & trigDebug
    val postTrigDebugNow = parameter.enableDebug.B & !debugHalted & postTrigDebugPend.getOrElse(false.B)
    val stepRetireOk = parameter.enableDebug.B & !debugHalted & stepPending.getOrElse(false.B) &
      robIo.retire(0).valid & !robIo.retire(0).trap
    val stepRetireTrap = parameter.enableDebug.B & !debugHalted & stepPending.getOrElse(false.B) &
      robIo.retire(0).valid & robIo.retire(0).trap & !ebreakDebug
    val stepTrapNow = parameter.enableDebug.B & !debugHalted & stepTrapPend.getOrElse(false.B)
    val extHaltTake = parameter.enableDebug.B & !debugHalted & debugHaltReq &
      !atomicIo.busy & !robIo.headAtomicDone & !lsqIo.headUncachedActive &
      !sysExecOut.pending & !vecAnySent & lsqIo.sqCommittedEmpty & !dcacheIo.busy & frontendIo.axiIdle
    val debugHaltFlush = trigDebugEnter | postTrigDebugNow | stepTrapNow | extHaltTake
    val debugEnterNow  = debugHaltFlush | ebreakDebug | stepRetireOk

    val rnmiPending: Referable[Bool] =
      if parameter.enableSmrnmi then
        csrIo.rnmi.get := io.rnmi.get | rnmiHeld.get
        csrIo.rnmiPending.get
      else false.B
    val rnmiTake = rnmiPending & !debugHalted & !debugHaltFlush & !robIo.empty & !robIo.headTrap & !robIo.replayFlush &
      !atomicIo.busy & !robIo.headAtomicDone & !lsqIo.headUncachedActive &
      !(robIo.headSys.valid & !robIo.headSys.isWfi) & !sysExecOut.pending & !vecAnySent
    rnmiHeld.foreach { h => h := (h | io.rnmi.get) & !rnmiTake }

    val stepMaskIrq = stepPending.getOrElse(false.B) & !csrIo.dcsrStepIe.getOrElse(false.B)
    val irqTake = csrIo.interruptPending & !rnmiTake & !debugHalted & !debugHaltFlush & !stepMaskIrq &
      !robIo.empty & !robIo.headTrap & !robIo.replayFlush &
      !atomicIo.busy & !robIo.headAtomicDone & !lsqIo.headUncachedActive &
      !robIo.headSys.valid & !sysExecOut.pending & !vecAnySent

    val dbgRegValid = io.debugReg.map(r => debugHalted & r.valid).getOrElse(false.B)
    val dbgRegWrite = io.debugReg.map(_.write).getOrElse(false.B)
    val dbgRegNo    = io.debugReg.map(_.regno).getOrElse(0.U(16))
    val dbgRegSize  = io.debugReg.map(_.size).getOrElse(3.U(3))
    val dbgRegWdata = io.debugReg.map(_.wdata).getOrElse(0.U(64))
    val dbgIsCsr    = dbgRegValid & (dbgRegNo.asBits.bits(15, 12) === 0.B(4))
    val dbgIsGpr    = dbgRegValid & (dbgRegNo.asBits.bits(15, 5) === 0x80.B(11))
    val dbgIsFpr    = parameter.enableF.B & dbgRegValid & (dbgRegNo.asBits.bits(15, 5) === 0x81.B(11))
    val dbgArchIdx  = dbgRegNo.asBits.bits(parameter.archRegBits - 1, 0).asUInt
    val dbgGprWval  = (dbgRegSize === 2.U(3)).?((0.B(32) ## dbgRegWdata.asBits.bits(31, 0)).asUInt, dbgRegWdata)
    val dbgFprWval  = (dbgRegSize === 2.U(3)).?((0xffffffffL.B(32) ## dbgRegWdata.asBits.bits(31, 0)).asUInt, dbgRegWdata)
    renIo.debugArchReg.foreach(_ := dbgArchIdx)
    fpRenIo.debugArchReg.foreach(_ := dbgArchIdx)

    if parameter.enableDebug then
      val enterCause = (trigDebugEnter | postTrigDebugNow).?(2.U(3),
        ebreakDebug.?(1.U(3),
        (stepRetireOk | stepTrapNow).?(4.U(3),
        io.debugCtrl.get.resetHaltReq.?(5.U(3), 3.U(3)))))
      val enterPc = trigDebugEnter.?(robIo.headPc,
        postTrigDebugNow.?(effArchPc,
        ebreakDebug.?(robIo.retire(0).pc,
        stepRetireOk.?(robIo.retire(0).nextPc,
        stepTrapNow.?(effArchPc,
        (!robIo.empty).?(robIo.headPc, effArchPc))))))
      csrIo.debugEnter.get      := debugEnterNow
      csrIo.debugEnterPc.get    := enterPc
      csrIo.debugEnterCause.get := enterCause

      when(debugResume) {
        stepPending.get  := csrIo.dcsrStep.get
        stepTrapPend.get := false.B
        postTrigDebugPend.foreach(_ := false.B)
        resumeAckReg.get := true.B
      }.otherwise {
        when(stepRetireTrap | (stepPending.get & (irqTake | rnmiTake))) {
          stepPending.get  := false.B
          stepTrapPend.get := true.B
        }
        postTrigDebugPend.foreach { p => when(postTrigDebug) { p := true.B } }
        when(debugEnterNow) {
          stepPending.get  := false.B
          stepTrapPend.get := false.B
          postTrigDebugPend.foreach(_ := false.B)
          resumeAckReg.get := false.B
        }
        when(debugHaltReq) { resumeAckReg.get := false.B }
      }
      when(io.debugCtrl.get.ackHaveReset) { haveResetReg.get := false.B }

      io.debugStatus.get.halted    := debugHalted
      io.debugStatus.get.running   := !debugHalted
      io.debugStatus.get.resumeAck := resumeAckReg.get
      io.debugStatus.get.haveReset := haveResetReg.get

      val csrErr = dbgRegWrite.?(!csrIo.writeLegal, !csrIo.legal)
      io.debugReg.get.done  := dbgRegValid
      io.debugReg.get.error := dbgIsCsr.?(csrErr, !(dbgIsGpr | dbgIsFpr))
      io.debugReg.get.rdata := dbgIsCsr.?(csrIo.readData, dbgIsGpr.?(prfIo.readData(0), fpPrfIo.readData(0)))

    val out = Wire(new DebugCtrlOut(parameter.archRegBits))
    out.rnmiTake       := rnmiTake
    out.irqTake        := irqTake
    out.ebreakDebug    := ebreakDebug
    out.trigDebugEnter := trigDebugEnter
    out.debugHaltFlush := debugHaltFlush
    out.robAsyncFlush  := irqTake | rnmiTake | debugHaltFlush
    out.debugHaltReq   := debugHaltReq
    out.debugResume    := debugResume
    out.wfiWakeAny     := csrIo.wfiWake | rnmiPending | debugHaltReq
    out.stepPending    := stepPending.getOrElse(false.B)
    out.dbgIsCsr       := dbgIsCsr
    out.dbgIsGpr       := dbgIsGpr
    out.dbgIsFpr       := dbgIsFpr
    out.dbgRegWrite    := dbgRegWrite
    out.dbgCsrAddr     := dbgRegNo.asBits.bits(11, 0).asUInt
    out.dbgRegWdata    := dbgGprWval
    out.dbgArchIdx     := dbgArchIdx
    out.dbgGprWval     := dbgGprWval
    out.dbgFprWval     := dbgFprWval
    out

  def architecture(parameter: DitDahA3Parameter) =
    parameter.validateRtl()
    require(parameter.archRegs == 32, "Top-level DitDahA3 requires archRegs == 32")
    val io    = summon[Interface[DitDahA3Interface]]
    val probe = summon[ProbeInterface[DitDahA3Probe]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val physN   = parameter.intPrfEntries
    val pb      = parameter.physRegBits
    val fpb     = parameter.fpPhysRegBits
    val rpb     = parameter.robPtrBits
    val cb      = parameter.ckptIdxBits
    val ftqPtrB = parameter.ftqPtrBits
    val lsuIdxB = math.max(parameter.lqIdxBits, parameter.sqIdxBits)

    val frontend  = DitDahA3Frontend.instantiate(parameter)
    val rename    = DitDahA3Rename.instantiate(parameter)
    val fpRename  = DitDahA3FpRename.instantiate(parameter)
    val vecRename = Option.when(parameter.enableVector)(DitDahA3VectorRename.instantiate(parameter))
    val rob       = DitDahA3Rob.instantiate(parameter)
    val iq0       = DitDahA3IssueQueue.instantiate(parameter)
    val iq1       = DitDahA3IssueQueue.instantiate(parameter)
    val brIq      = DitDahA3IssueQueue.instantiate(parameter)
    val lsuIq0    = DitDahA3IssueQueue.instantiate(parameter)
    val lsuIq1    = DitDahA3IssueQueue.instantiate(parameter)
    val mduIq     = DitDahA3IssueQueue.instantiate(parameter)
    val fpIq0     = DitDahA3FpIssueQueue.instantiate(parameter)
    val fpIq1     = DitDahA3FpIssueQueue.instantiate(parameter)
    val prf       = DitDahA3Prf.instantiate(parameter)
    val fpPrf     = DitDahA3FpPrf.instantiate(parameter)
    val mdu       = DitDahA3MulDiv.instantiate(parameter)
    val fpu0      = DitDahA3Fpu.instantiate(parameter)
    val fpu1      = DitDahA3Fpu.instantiate(parameter)
    val lsq       = DitDahA3Lsq.instantiate(parameter)
    val dcache    = DitDahA3DCache.instantiate(parameter)
    val atomic    = DitDahA3Atomic.instantiate(parameter)
    val csr       = DitDahA3Csr.instantiate(parameter)
    val mmu       = DitDahA3Mmu.instantiate(parameter)
    val vectorTop = Option.when(parameter.enableVector)(DitDahA3VectorTop.instantiate(parameter))
    val triggers  = Option.when(parameter.debugTriggers > 0)(DitDahA3Triggers.instantiate(parameter))
    val powerCtrl = Option.when(parameter.enablePowerCtrl)(DitDahA3PowerCtrl.instantiate(parameter))

    for sub <- Seq(
      frontend.io.clock, rename.io.clock, fpRename.io.clock, rob.io.clock,
      iq0.io.clock, iq1.io.clock, brIq.io.clock, lsuIq0.io.clock, lsuIq1.io.clock, mduIq.io.clock,
      fpIq0.io.clock, fpIq1.io.clock, prf.io.clock, fpPrf.io.clock,
      mdu.io.clock, fpu0.io.clock, fpu1.io.clock,
      lsq.io.clock, dcache.io.clock, atomic.io.clock, csr.io.clock, mmu.io.clock
    ) ++ vecRename.map(_.io.clock) ++ vectorTop.map(_.io.clock) ++ triggers.map(_.io.clock) do sub := io.clock
    for sub <- Seq(
      frontend.io.reset, rename.io.reset, fpRename.io.reset, rob.io.reset,
      iq0.io.reset, iq1.io.reset, brIq.io.reset, lsuIq0.io.reset, lsuIq1.io.reset, mduIq.io.reset,
      fpIq0.io.reset, fpIq1.io.reset, prf.io.reset, fpPrf.io.reset,
      mdu.io.reset, fpu0.io.reset, fpu1.io.reset,
      lsq.io.reset, dcache.io.reset, atomic.io.reset, csr.io.reset, mmu.io.reset
    ) ++ vecRename.map(_.io.reset) ++ vectorTop.map(_.io.reset) ++ triggers.map(_.io.reset) do sub := io.reset

    frontend.io.resetVectorStrap.foreach(_ := io.resetVectorStrap.get)

    mmu.io.csr.satp          := csr.io.satp
    mmu.io.csr.vsatp         := csr.io.vsatp
    mmu.io.csr.hgatp         := csr.io.hgatp
    mmu.io.csr.privilege       := csr.io.privilege
    mmu.io.csr.dataPrivilege   := csr.io.dataPrivilege
    mmu.io.csr.virtualMode     := csr.io.virtualMode
    mmu.io.csr.dataVirtualMode := csr.io.dataVirtualMode
    mmu.io.csr.sum           := csr.io.sum
    mmu.io.csr.mxr           := csr.io.mxr
    mmu.io.csr.hsMxr         := csr.io.hsMxr
    mmu.io.csr.pbmte         := csr.io.pbmte
    mmu.io.csr.hpbmte        := csr.io.hpbmte
    mmu.io.csr.pmm           := csr.io.pmm
    mmu.io.pmp.foreach(_ :<= csr.io.pmp.get)
    mmu.io.instReq       :<= frontend.io.instReq
    frontend.io.instResp :<= mmu.io.instResp

    val trapFlush     = rob.io.trapFlush
    val sysFlush      = rob.io.sysFlush
    val replayFlush   = rob.io.replayFlush
    val coreFlush     = trapFlush | sysFlush | replayFlush
    val branchSquash  = Wire(Bool())
    val branchResolve = Wire(Bool())
    val squashRobPtr  = Wire(UInt(rpb))
    val redirectPc    = Wire(UInt(64))
    val redirect      = coreFlush | branchSquash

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

    val alu0Fire  = exAlu0Valid & !coreFlush & !(branchSquash & isYounger(exAlu0.robPtr))
    val alu1Fire  = exAlu1Valid & !coreFlush & !(branchSquash & isYounger(exAlu1.robPtr))
    val agu0Live  = exAgu0Valid & !coreFlush & !(branchSquash & isYounger(exAgu0.robPtr))
    val agu1Live  = exAgu1Valid & !coreFlush & !(branchSquash & isYounger(exAgu1.robPtr))
    val agu0Kill  = exAgu0Valid & (coreFlush | (branchSquash & isYounger(exAgu0.robPtr)))
    val agu1Kill  = exAgu1Valid & (coreFlush | (branchSquash & isYounger(exAgu1.robPtr)))

    val bm0     = DitDahA3BitManip.eval(parameter, exAlu0.insn, exAlu0.op1, exAlu0.op2)
    val bm1     = DitDahA3BitManip.eval(parameter, exAlu1.insn, exAlu1.op1, exAlu1.op2)
    val alu0Val = exAlu0.isBitManip.?(bm0.result, DitDahA3IntPipes.evalAlu(exAlu0.aluOp, exAlu0.isWord, exAlu0.useImm, exAlu0.pc, exAlu0.op1, exAlu0.op2, exAlu0.imm))
    val alu1Val = exAlu1.isBitManip.?(bm1.result, DitDahA3IntPipes.evalAlu(exAlu1.aluOp, exAlu1.isWord, exAlu1.useImm, exAlu1.pc, exAlu1.op1, exAlu1.op2, exAlu1.imm))

    // Forward wires for vector subsystem coordination.
    val vecSub         = Wire(new VecSubOut(parameter))
    val vecDcReq       = Wire(new VecDcReqBundle(parameter.physicalAddressBits))
    val vecDcReady     = Wire(Bool())
    val vecDcResp      = Wire(new VecDcRespBundle)
    val vecDcRespReady = Wire(Bool())

    // FENCE.I dirty L1D writeback flush control (ensures I-fetch coherence over writeback L1D).
    val fenceIFlushed = RegInit(false.B)
    val fenceIFlushReq = rob.io.headIsFenceI & lsq.io.memIdle & !atomic.io.busy & vecSub.idle & !fenceIFlushed
    when(coreFlush | rob.io.retire(0).valid) {
      fenceIFlushed := false.B
    }.otherwise {
      when(dcache.io.flushDone) { fenceIFlushed := true.B }
    }

    // Precise asynchronous interrupt, Smrnmi, Sdtrig, and External Debug Mode control.
    val sysExecOut    = Wire(new SysExecOut)
    val debugHalted   = csr.io.debugMode.getOrElse(false.B)
    val archPcReg     = RegInit(parameter.resetVector.U(64))
    val archBooted    = Option.when(parameter.enableExternalResetVector)(RegInit(false.B))
    val alignBits     = if parameter.enableC then 1 else 2
    val alignedStrap  = io.resetVectorStrap
      .map(rv => (rv.asBits.bits(63, alignBits) ## 0.B(alignBits)).asUInt)
      .getOrElse(parameter.resetVector.U(64))
    val effArchPc     = archBooted.map(b => b.?(archPcReg, alignedStrap)).getOrElse(archPcReg)
    val trigFire      = Wire(Bool())
    val trigDebug     = Wire(Bool())
    val postTrigDebug = Wire(Bool())
    val trigTval      = Wire(UInt(64))
    val trigActive    = Wire(Bool())
    val dbgOut = wireDebugAndIrq(
      parameter, io, rob.io, csr.io, frontend.io, lsq.io, dcache.io, atomic.io,
      prf.io, fpPrf.io, rename.io, fpRename.io, sysExecOut, vecSub.anySent,
      trigFire, trigDebug, postTrigDebug, effArchPc
    )
    wireTriggerCheck(
      rob.io, csr.io, triggers, debugHalted, dbgOut.stepPending,
      trigFire, trigDebug, postTrigDebug, trigTval, trigActive
    )
    val rnmiTake       = dbgOut.rnmiTake
    val irqTake        = dbgOut.irqTake
    val ebreakDebug    = dbgOut.ebreakDebug
    val trigDebugEnter = dbgOut.trigDebugEnter
    val debugHaltFlush = dbgOut.debugHaltFlush
    val robAsyncFlush  = dbgOut.robAsyncFlush
    val debugHaltReq   = dbgOut.debugHaltReq
    val debugResume    = dbgOut.debugResume
    val wfiWakeAny     = dbgOut.wfiWakeAny
    val dbgIsGpr       = dbgOut.dbgIsGpr
    val dbgIsFpr       = dbgOut.dbgIsFpr
    val dbgRegWrite    = dbgOut.dbgRegWrite
    val dbgArchIdx     = dbgOut.dbgArchIdx
    val dbgGprWval     = dbgOut.dbgGprWval
    val dbgFprWval     = dbgOut.dbgFprWval

    sysExecOut :<= wireHeadSysAndCsr(
      parameter, io, rob.io, csr.io, lsq.io, mmu.io.maint, prf.io.readyMask, prf.io.readData(8), prf.io.readData(9),
      dcache.io.busy, atomic.io.busy, vecSub.idle, vecSub.retFpDirty, irqTake, rnmiTake, ebreakDebug, wfiWakeAny,
      debugHalted, debugResume, dbgOut.dbgIsCsr, dbgRegWrite, dbgOut.dbgCsrAddr, dbgOut.dbgRegWdata, coreFlush
    )

    wireTriggerPowerAndArchPc(
      parameter, io, rob.io, csr.io, frontend.io, lsq.io, dcache.io, atomic.io, vecSub.idle,
      triggers, powerCtrl, debugHalted, debugResume, ebreakDebug, rnmiTake, irqTake,
      debugHaltFlush, trigFire, trigDebug, trigDebugEnter, sysExecOut.wfiSleeping, wfiWakeAny,
      archPcReg, archBooted, effArchPc
    )

    // Head-of-ROB RV64A Atomic + Dual AGU0/AGU1 + Vector DTLB translation (atomic and vector share mem0Req when exAgu0 is idle).
    def prfReadyRead(preg: Referable[UInt]): Referable[Bool] =
      val r = Wire(Bool())
      r := true.B
      for p <- 1 until physN do when(preg === p.U(pb)) { r := prf.io.readyMask(p) }
      r
    val agu0MissReg = RegInit(false.B)
    val agu1MissReg = RegInit(false.B)
    val amoMissReg  = RegInit(false.B)

    val headLsu    = rob.io.headLsu
    val amoRdy1    = !headLsu.usesRs1 | prfReadyRead(headLsu.prs1)
    val amoRdy2    = !headLsu.usesRs2 | prfReadyRead(headLsu.prs2)
    val amoWantPrf = !atomic.io.busy & headLsu.valid & !coreFlush & lsq.io.memIdle & (!dcache.io.busy | amoMissReg)
    val sysWantPrf = rob.io.headSys.valid & !sysExecOut.pending & !coreFlush
    val amoIsLr    = headLsu.amoOp === 0x02.U(5)
    val amoEffVa   = maskedDataVa(parameter, csr.io, prf.io.readData(8))
    val amoMis     = (headLsu.memSize === 2.U(2)).?(amoEffVa.asBits.bits(1, 0) =/= 0.B(2), amoEffVa.asBits.bits(2, 0) =/= 0.B(3))
    val amoTryMmu  = amoWantPrf & amoRdy1 & amoRdy2 & !irqTake & !exAgu0Valid & !vecSub.xlatWait

    val agu0Eff = (exAgu0.op1 + exAgu0.imm).asBits.bits(63, 0).asUInt
    val agu1Eff = (exAgu1.op1 + exAgu1.imm).asBits.bits(63, 0).asUInt
    val agu0Mis = ((exAgu0.memSize === 1.U(2)) & agu0Eff.asBits.bit(0)) |
      ((exAgu0.memSize === 2.U(2)) & (agu0Eff.asBits.bits(1, 0) =/= 0.B(2))) |
      ((exAgu0.memSize === 3.U(2)) & (agu0Eff.asBits.bits(2, 0) =/= 0.B(3)))
    val agu1Mis = ((exAgu1.memSize === 1.U(2)) & agu1Eff.asBits.bit(0)) |
      ((exAgu1.memSize === 2.U(2)) & (agu1Eff.asBits.bits(1, 0) =/= 0.B(2))) |
      ((exAgu1.memSize === 3.U(2)) & (agu1Eff.asBits.bits(2, 0) =/= 0.B(3)))

    val agu0NeedMmu = agu0Live & !agu0Mis
    val agu1NeedMmu = agu1Live & !agu1Mis
    val amoNeedMmu  = amoTryMmu & !amoMis

    mmu.io.mem0Req.valid    := exAgu0Valid.?(agu0NeedMmu & !agu0MissReg, amoNeedMmu.?(!amoMissReg, vecSub.xlatStart))
    mmu.io.mem0Req.vaddr    := exAgu0Valid.?(agu0Eff, amoNeedMmu.?(prf.io.readData(8), vecSub.xlatVaddr))
    mmu.io.mem0Req.size     := exAgu0Valid.?((0.B(1) ## exAgu0.memSize.asBits).asUInt, amoNeedMmu.?((0.B(1) ## headLsu.memSize.asBits).asUInt, 0.U(3)))
    mmu.io.mem0Req.isWrite  := exAgu0Valid.?(exAgu0.isStore, amoNeedMmu.?(!amoIsLr, vecSub.xlatWrite))
    mmu.io.mem0Req.isFetch  := false.B
    mmu.io.mem0Req.isAtomic := exAgu0Valid.?(false.B, amoNeedMmu.?(!amoIsLr, vecSub.xlatAtomic))
    mmu.io.mem0Req.cancel   := exAgu0Valid.?(agu0Kill, coreFlush | irqTake)

    mmu.io.mem1Req.valid    := agu1NeedMmu & !agu1MissReg
    mmu.io.mem1Req.vaddr    := agu1Eff
    mmu.io.mem1Req.size     := (0.B(1) ## exAgu1.memSize.asBits).asUInt
    mmu.io.mem1Req.isWrite  := exAgu1.isStore
    mmu.io.mem1Req.isFetch  := false.B
    mmu.io.mem1Req.isAtomic := false.B
    mmu.io.mem1Req.cancel   := agu1Kill

    val mmu0Ready = mmu.io.mem0Resp.hit | mmu.io.mem0Resp.done
    val mmu1Ready = mmu.io.mem1Resp.hit | mmu.io.mem1Resp.done
    val agu0Fire  = agu0Live & (agu0Mis | mmu0Ready)
    val agu1Fire  = agu1Live & (agu1Mis | mmu1Ready)
    val agu0Hold  = agu0NeedMmu & !mmu0Ready
    val agu1Hold  = agu1NeedMmu & !mmu1Ready
    val amoStart  = amoTryMmu & (amoMis | mmu0Ready)

    agu0MissReg := agu0Hold
    agu1MissReg := agu1Hold
    amoMissReg  := amoNeedMmu & !mmu0Ready

    wireAguPort(parameter, csr.io, lsq.io.agu(0), mmu.io.mem0Resp, agu0Eff, agu0Mis, agu0Fire, exAgu0)
    wireAguPort(parameter, csr.io, lsq.io.agu(1), mmu.io.mem1Resp, agu1Eff, agu1Mis, agu1Fire, exAgu1)
    wireCacheMux(
      parameter, atomic.io, lsq.io, mmu.io, dcache.io, fenceIFlushReq,
      vecDcReq, vecDcReady, vecDcResp, vecDcRespReady
    )
    wireAxiArbiter(parameter, io.axi, dcache.io.axi, frontend.io)
    io.backInvReq.foreach { req =>
      dcache.io.backInvReq.get.valid := req.valid
      dcache.io.backInvReq.get.bits  :<= req.bits
      req.ready                      := dcache.io.backInvReq.get.ready
    }
    io.backInvResp.foreach { resp =>
      resp.valid                      := dcache.io.backInvResp.get.valid
      resp.bits                       :<= dcache.io.backInvResp.get.bits
      dcache.io.backInvResp.get.ready := resp.ready
    }
    dcache.io.amoLock.foreach(_ := atomic.io.lockLine.get)
    atomic.io.extInvValid.foreach(_ := dcache.io.snoopInvValid.get)
    atomic.io.extInvAddr.foreach(_ := dcache.io.snoopInvAddr.get)

    val amoPa64 = zeroExt(mmu.io.mem0Resp.paddr, parameter.physicalAddressBits, 64)
    atomic.io.headLsu       :<= headLsu
    atomic.io.op1           := amoEffVa
    atomic.io.paddr         := amoMis.?(amoEffVa, amoPa64)
    atomic.io.op2           := prf.io.readData(9)
    atomic.io.pmpAllowed    := !mmu.io.mem0Resp.fault
    atomic.io.mmuFault      := !amoMis & mmu.io.mem0Resp.fault
    atomic.io.mmuCause      := mmu.io.mem0Resp.cause
    atomic.io.mmuGaddr      := mmu.io.mem0Resp.gaddr
    atomic.io.mmuUncached   := !amoMis & (mmu.io.mem0Resp.pbmt =/= 0.U(2))
    atomic.io.start         := amoStart
    atomic.io.coreFlush     := coreFlush
    atomic.io.trapFlush     := trapFlush
    atomic.io.retStoreValid := rob.io.retire(0).valid & !rob.io.retire(0).trap &
      rob.io.retire(0).memValid & rob.io.retire(0).memWrite
    atomic.io.retStoreAddr     := rob.io.retire(0).memAddr
    atomic.io.retVecStoreValid := rob.io.retire(0).valid & !rob.io.retire(0).trap & rob.io.retire(0).vecIsStore
    atomic.io.lsqWbValid       := lsq.io.wb.valid

    // MDU + Dual FP Pipes + Int WB Port 4 Arbitration.
    val sysWinsWb4  = sysExecOut.fire
    val mduWinsWb4  = !sysWinsWb4 & mdu.io.resp.valid
    val fpu0WinsInt = !sysWinsWb4 & !mduWinsWb4 & fpu0.io.resp.valid & fpu0.io.resp.bits.writesRd
    val fpu1WinsInt = !sysWinsWb4 & !mduWinsWb4 & !fpu0WinsInt & fpu1.io.resp.valid & fpu1.io.resp.bits.writesRd

    val fpu0NeedInt = fpIq0.io.issue.valid & fpu0.io.req.ready & fpIq0.io.issue.bits.usesIntRs1
    val fpu1NeedInt = fpIq1.io.issue.valid & fpu1.io.req.ready & fpIq1.io.issue.bits.usesIntRs1

    mduIq.io.issue.ready        := mdu.io.req.ready & !fpu0NeedInt & !fpu1NeedInt
    mdu.io.req.valid            := mduIq.io.issue.valid & !fpu0NeedInt & !fpu1NeedInt
    mdu.io.req.bits.funct3      := mduIq.io.issue.bits.brOp
    mdu.io.req.bits.isWord      := mduIq.io.issue.bits.isWord
    mdu.io.req.bits.op1         := prf.io.readData(10)
    mdu.io.req.bits.op2         := prf.io.readData(11)
    mdu.io.req.bits.robPtr      := mduIq.io.issue.bits.robPtr
    mdu.io.req.bits.pdst        := mduIq.io.issue.bits.pdst
    mdu.io.req.bits.writesRd    := mduIq.io.issue.bits.writesRd
    mdu.io.resp.ready           := !sysWinsWb4
    mdu.io.flush                := coreFlush
    mdu.io.branchSquash         := branchSquash
    mdu.io.robHead              := rob.io.headPtr
    mdu.io.squashRobPtr         := squashRobPtr

    wireFpuPipe(
      parameter, fpIq0.io, fpu0.io, prf.io.readData(10),
      fpPrf.io.readData(0), fpPrf.io.readData(1), fpPrf.io.readData(2),
      rob.io.headPtr, coreFlush, branchSquash, squashRobPtr,
      !fpu0.io.resp.bits.writesRd | fpu0WinsInt
    )
    wireFpuPipe(
      parameter, fpIq1.io, fpu1.io, prf.io.readData(11),
      fpPrf.io.readData(3), fpPrf.io.readData(4), fpPrf.io.readData(5),
      rob.io.headPtr, coreFlush, branchSquash, squashRobPtr,
      !fpu1.io.resp.bits.writesRd | fpu1WinsInt
    )

    val lsuWbValid = lsq.io.wb.valid | atomic.io.wb.valid
    val lsuWbPdst  = lsq.io.wb.valid.?(lsq.io.wb.pdst.asBits.bits(pb - 1, 0).asUInt, atomic.io.wb.pdst)
    val lsuWbWrRd  = lsq.io.wb.valid.?(lsq.io.wb.writesRd, atomic.io.wb.writesRd)
    val lsuWbWrFrd = lsq.io.wb.valid & lsq.io.wb.writesFrd
    val lsuWbValue = lsq.io.wb.valid.?(lsq.io.wb.value, atomic.io.wb.value)
    val lsuWbTrap  = lsq.io.wb.valid.?(lsq.io.wb.trap, atomic.io.wb.trap)

    val fbValid = frontend.io.fbValid
    val fbCount = frontend.io.fbCount
    val fbUops  = frontend.io.fbUops
    val dispHasBranch = (0 until 4).map[Referable[Bool]](i => fbValid & fbUops(i).valid & fbUops(i).isBranch).reduce(_ | _)
    val dispFire = fbValid & !redirect &
      rename.io.canAlloc & fpRename.io.canAlloc & vecRename.map(_.io.canAlloc).getOrElse(true.B) &
      vecSub.queueCanEnq & rob.io.canAlloc & lsq.io.canAlloc &
      iq0.io.canEnq & iq1.io.canEnq & lsuIq0.io.canEnq & lsuIq1.io.canEnq &
      mduIq.io.canEnq & fpIq0.io.canEnq & fpIq1.io.canEnq &
      (!dispHasBranch | (brIq.io.canEnq & rename.io.ckptCanAlloc & fpRename.io.ckptCanAlloc & vecRename.map(_.io.ckptCanAlloc).getOrElse(true.B)))

    val lsuFpWr = lsuWbValid & lsuWbWrFrd & !lsuWbTrap
    DitDahA3VectorBridge.wireVectorSubsystem(
      parameter, vectorTop.map(_.io), rob.io, csr.io, lsq.io, mmu.io, rename.io, fpRename.io, prf.io, fpPrf.io,
      fbValid, fbUops, dispFire, coreFlush, branchSquash, squashRobPtr, irqTake, atomic.io.busy,
      sysWantPrf, amoWantPrf, exAgu0Valid, amoTryMmu, amoMissReg, mmu0Ready,
      sysWinsWb4, mduWinsWb4, fpu0WinsInt, fpu1WinsInt, lsuFpWr,
      vecDcReq, vecDcReady, vecDcResp, vecDcRespReady, vecSub
    )

    val wb4IntValid = (sysWinsWb4 & rob.io.headSys.writesRd & !sysExecOut.trap) |
      (mduWinsWb4 & mdu.io.resp.bits.writesRd) | fpu0WinsInt | fpu1WinsInt | vecSub.winsInt
    val wb4IntPdst = sysWinsWb4.?(
      rob.io.headSys.pdst,
      mduWinsWb4.?(
        mdu.io.resp.bits.pdst,
        fpu0WinsInt.?(
          fpu0.io.resp.bits.pdst.asBits.bits(pb - 1, 0).asUInt,
          fpu1WinsInt.?(fpu1.io.resp.bits.pdst.asBits.bits(pb - 1, 0).asUInt, vecSub.commitPrd)
        )
      )
    )
    val wb4IntData = sysWinsWb4.?(
      sysExecOut.rdVal,
      mduWinsWb4.?(
        mdu.io.resp.bits.value,
        fpu0WinsInt.?(fpu0.io.resp.bits.value, fpu1WinsInt.?(fpu1.io.resp.bits.value, vecSub.commitVal))
      )
    )

    val fpu0WbFire = fpu0.io.resp.valid & fpu0.io.resp.ready
    val fpu1WbFire = fpu1.io.resp.valid & fpu1.io.resp.ready

    val debugPauseFetch = debugHalted | debugHaltReq | sysExecOut.wfiSleeping
    wireFrontendControl(
      frontend.io, rob.io, csr.io, exBru, bruRes, bruFire, branchSquash, redirectPc, dispFire,
      rnmiTake, csr.io.rnmiTargetPc.getOrElse(0.U(64)), debugResume, csr.io.dpc.getOrElse(0.U(64)), debugPauseFetch
    )
    wireRenamesAndLsq(
      parameter, fbValid, fbUops, rename.io, fpRename.io, vecRename.map(_.io), rob.io, lsq.io,
      dispFire, branchResolve, branchSquash, squashRobPtr, exBru.ckptId, coreFlush, atomic.io.busy
    )
    wireRobAlloc(
      parameter, fbValid, fbCount, fbUops, rename.io, fpRename.io, vecRename.map(_.io), rob.io, lsq.io,
      dispFire, branchSquash, squashRobPtr, dcache.io.busy, vecSub.idle, fenceIFlushed, robAsyncFlush
    )

    val dbgGprWr = dbgIsGpr & dbgRegWrite & (dbgArchIdx =/= 0.U(parameter.archRegBits))
    val dbgFprWr = dbgIsFpr & dbgRegWrite
    val intCdbValids = Seq(
      dbgGprWr | (alu0Fire & exAlu0.writesRd),
      alu1Fire & exAlu1.writesRd,
      bruFire & exBru.writesRd & !bruRes.trap,
      lsuWbValid & lsuWbWrRd & !lsuWbTrap,
      wb4IntValid
    )
    val intCdbPdsts = Seq(
      dbgGprWr.?(rename.io.debugPhysReg.getOrElse(0.U(pb)), exAlu0.pdst),
      exAlu1.pdst, exBru.pdst, lsuWbPdst, wb4IntPdst
    )
    val fpCdbValids = Seq(
      dbgFprWr | (fpu0WbFire & fpu0.io.resp.bits.writesFrd),
      fpu1WbFire & fpu1.io.resp.bits.writesFrd,
      lsuFpWr | vecSub.winsFp
    )
    val fpCdbPdsts = Seq(
      dbgFprWr.?(fpRename.io.debugPhysReg.getOrElse(0.U(fpb)), fpu0.io.resp.bits.pdst.asBits.bits(fpb - 1, 0).asUInt),
      fpu1.io.resp.bits.pdst.asBits.bits(fpb - 1, 0).asUInt,
      lsuFpWr.?(lsq.io.wb.pdst.asBits.bits(fpb - 1, 0).asUInt, vecSub.commitPfd)
    )
    val allIqs   = Seq(iq0.io, iq1.io, brIq.io, lsuIq0.io, lsuIq1.io, mduIq.io)
    val allFpIqs = Seq(fpIq0.io, fpIq1.io)

    wireIssueQueues(
      parameter, fbValid, fbUops, dispHasBranch, dispFire, rename.io, fpRename.io, rob.io, lsq.io,
      prf.io.readyMask, fpPrf.io.readyMask, allIqs, allFpIqs,
      coreFlush, branchSquash, squashRobPtr,
      intCdbValids, intCdbPdsts, fpCdbValids, fpCdbPdsts
    )
    wireRobWritebacks(
      parameter, rob.io,
      exAlu0, alu0Fire, alu0Val, exAlu1, alu1Fire, alu1Val, exBru, bruFire, bruRes,
      lsq.io, atomic.io, sysWinsWb4, sysExecOut, mduWinsWb4, mdu.io,
      vecSub.winsWb4, vecSub.commitRob, vecSub.winsInt | vecSub.winsFp, vecSub.commitVal, vecSub.commitFflg,
      vecSub.commitFault, vecSub.commitCause, vecSub.commitTval, vecSub.commitGaddr,
      fpu0WbFire, fpu0.io, fpu1WbFire, fpu1.io
    )
    wirePrfPorts(
      parameter, prf.io, fpPrf.io, allIqs, allFpIqs, rob.io, rename.io, fpRename.io, fbUops,
      dispFire, sysWantPrf, amoWantPrf, vecSub.wantPrf, vecSub.physRs1, vecSub.physRs2, vecSub.physFrs1,
      fpu0NeedInt, fpu1NeedInt, branchSquash, coreFlush,
      intCdbValids, intCdbPdsts, Seq(dbgGprWr.?(dbgGprWval, alu0Val), alu1Val, bruRes.value, lsuWbValue, wb4IntData),
      fpCdbValids, fpCdbPdsts, Seq(dbgFprWr.?(dbgFprWval, fpu0.io.resp.bits.value), fpu1.io.resp.bits.value, lsuFpWr.?(lsq.io.wb.value, vecSub.commitVal))
    )
    if parameter.enableDebug then
      when(dbgIsGpr) { prf.io.readAddr(0) := rename.io.debugPhysReg.get }
      when(dbgIsFpr) { fpPrf.io.readAddr(0) := fpRename.io.debugPhysReg.get }

    iq0.io.issue.ready    := true.B
    iq1.io.issue.ready    := true.B
    brIq.io.issue.ready   := true.B
    lsuIq0.io.issue.ready := !agu0Hold & !amoWantPrf & !vecSub.xlatWait & !vecSub.xlatWant
    lsuIq1.io.issue.ready := !agu1Hold & !amoWantPrf & !sysWantPrf & !vecSub.wantPrf
    val agu0Op2 = lsuIq0.io.issue.bits.isFpSrc2.?(fpPrf.io.readData(6), prf.io.readData(7))
    val agu1Op2 = lsuIq1.io.issue.bits.isFpSrc2.?(fpPrf.io.readData(7), prf.io.readData(9))
    latchEx(exAlu0Valid, exAlu0, iq0.io.issue, prf.io.readData(0), prf.io.readData(1), redirect)
    latchEx(exAlu1Valid, exAlu1, iq1.io.issue, prf.io.readData(2), prf.io.readData(3), redirect)
    latchEx(exBruValid, exBru, brIq.io.issue, prf.io.readData(4), prf.io.readData(5), redirect)
    latchEx(exAgu0Valid, exAgu0, lsuIq0.io.issue, prf.io.readData(6), agu0Op2, redirect, Some(agu0Hold))
    latchEx(exAgu1Valid, exAgu1, lsuIq1.io.issue, prf.io.readData(8), agu1Op2, redirect, Some(agu1Hold))

    io.status.trapped := trapFlush
    io.status.busy    := !rob.io.empty | frontend.io.busy | lsq.io.busy | dcache.io.busy | atomic.io.busy | mdu.io.busy | fpu0.io.busy | fpu1.io.busy | mmu.io.busy | !vecSub.idle
    wireDvProbe(parameter, rob.io, csr.io, sysExecOut, irqTake, probe)
