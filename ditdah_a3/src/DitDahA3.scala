// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

private[a3] class RnDpLane(parameter: DitDahA3Parameter) extends Bundle:
  private val dstBits = math.max(parameter.vectorPhysRegBits, math.max(parameter.physRegBits, parameter.fpPhysRegBits))
  val valid        = Aligned(Bool())
  val pc           = Aligned(UInt(64))
  val execInsn     = Aligned(UInt(32))
  val insnLen2     = Aligned(Bool())
  val execUnit     = Aligned(UInt(3))
  val aluOp        = Aligned(UInt(4))
  val isBitManip   = Aligned(Bool())
  val isWord       = Aligned(Bool())
  val useImm       = Aligned(Bool())
  val brOp         = Aligned(UInt(3))
  val isBranch     = Aligned(Bool())
  val isCondBranch = Aligned(Bool())
  val isCall       = Aligned(Bool())
  val isRet        = Aligned(Bool())
  val predTaken    = Aligned(Bool())
  val ftqPtr       = Aligned(UInt(parameter.ftqPtrBits))
  val ftqEnd       = Aligned(Bool())
  val isLoad       = Aligned(Bool())
  val isStore      = Aligned(Bool())
  val isFpMem      = Aligned(Bool())
  val isFence      = Aligned(Bool())
  val isFenceI     = Aligned(Bool())
  val isAtomic     = Aligned(Bool())
  val memSize      = Aligned(UInt(2))
  val memUnsigned  = Aligned(Bool())
  val isSys        = Aligned(Bool())
  val isCsr        = Aligned(Bool())
  val isMret       = Aligned(Bool())
  val isSret       = Aligned(Bool())
  val isMnret      = Aligned(Bool())
  val isDret       = Aligned(Bool())
  val isEbreak     = Aligned(Bool())
  val isWfi        = Aligned(Bool())
  val isSfence     = Aligned(Bool())
  val fpRm         = Aligned(UInt(3))
  val usesRs1      = Aligned(Bool())
  val usesRs2      = Aligned(Bool())
  val usesFrs1     = Aligned(Bool())
  val usesFrs2     = Aligned(Bool())
  val usesFrs3     = Aligned(Bool())
  val fpUsesIntRs1 = Aligned(Bool())
  val writesRd     = Aligned(Bool())
  val writesFrd    = Aligned(Bool())
  val isVector     = Aligned(Bool())
  val vecIsLoad    = Aligned(Bool())
  val vecIsStore   = Aligned(Bool())
  val vecIsVset    = Aligned(Bool())
  val vecWritesVd  = Aligned(Bool())
  val trap         = Aligned(Bool())
  val trapCause    = Aligned(UInt(6))
  val raw16        = Aligned(UInt(16))
  val imm32        = Aligned(UInt(32))
  val prs1         = Aligned(UInt(parameter.physRegBits))
  val prs2         = Aligned(UInt(parameter.physRegBits))
  val fprs1        = Aligned(UInt(parameter.fpPhysRegBits))
  val fprs2        = Aligned(UInt(parameter.fpPhysRegBits))
  val fprs3        = Aligned(UInt(parameter.fpPhysRegBits))
  val pdst         = Aligned(UInt(dstBits))
  val oldPdst      = Aligned(UInt(dstBits))
  val intRaw1      = Aligned(Bool())
  val intRaw2      = Aligned(Bool())
  val fpRaw1       = Aligned(Bool())
  val fpRaw2       = Aligned(Bool())
  val fpRaw3       = Aligned(Bool())

private[a3] class RnDpGroup(parameter: DitDahA3Parameter) extends Bundle:
  val count       = Aligned(UInt(3))
  val hasBranch0  = Aligned(Bool())
  val hasBranch1  = Aligned(Bool())
  val br0Lane     = Aligned(UInt(2))
  val br1Lane     = Aligned(UInt(2))
  val ckptId0     = Aligned(UInt(parameter.ckptIdxBits))
  val ckptId1     = Aligned(UInt(parameter.ckptIdxBits))
  val predTarget0 = Aligned(UInt(64))
  val predTarget1 = Aligned(UInt(64))
  val trapTval     = Aligned(UInt(64))
  val trapGaddr    = Aligned(UInt(64))
  val trapImplicit = Aligned(Bool())
  val uops         = Aligned(Vec(4, new RnDpLane(parameter)))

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

class AguPipeReg(robPtrBits: Int, lsuIdxBits: Int) extends Bundle:
  val robPtr      = Aligned(UInt(robPtrBits))
  val isStore     = Aligned(Bool())
  val qIdx        = Aligned(UInt(lsuIdxBits))
  val addr        = Aligned(UInt(64))
  val vaddr       = Aligned(UInt(64))
  val misaligned  = Aligned(Bool())
  val accessFault = Aligned(Bool())
  val faultCause   = Aligned(UInt(6))
  val trapGaddr    = Aligned(UInt(64))
  val trapImplicit = Aligned(Bool())
  val uncached     = Aligned(Bool())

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
  val commitTval     = Aligned(UInt(64))
  val commitGaddr    = Aligned(UInt(64))
  val commitImplicit = Aligned(Bool())

object DitDahA3VectorBridge:
  private def zeroExt(x: Referable[UInt], srcW: Int, dstW: Int)(using
    Arena, Context, Block, InstanceContext
  ): Referable[UInt] =
    if dstW == srcW then x else (0.B(dstW - srcW) ## x.asBits).asUInt

  private def orTreeBool(xs: Seq[Referable[Bool]])(using
    Arena, Context, Block, InstanceContext
  ): Referable[Bool] =
    if xs.size == 1 then xs.head
    else
      val mid = xs.size / 2
      orTreeBool(xs.take(mid)) | orTreeBool(xs.drop(mid))

  private def orTreeBits(xs: Seq[Referable[Bits]])(using
    Arena, Context, Block, InstanceContext
  ): Referable[Bits] =
    if xs.size == 1 then xs.head
    else
      val mid = xs.size / 2
      orTreeBits(xs.take(mid)) | orTreeBits(xs.drop(mid))

  private def bypassInt(
    preg: Referable[UInt],
    pb: Int,
    prfVal: Referable[UInt],
    cdbValids: Seq[Referable[Bool]],
    cdbPdsts: Seq[Referable[UInt]],
    cdbDatas: Seq[Referable[UInt]]
  )(using Arena, Context, Block, InstanceContext): Referable[UInt] =
    val hits = cdbValids.indices.map(k => (preg =/= 0.U(pb)) & cdbValids(k) & (cdbPdsts(k) === preg))
    val anyHit = orTreeBool(hits)
    val bypVal = orTreeBits(cdbValids.indices.map(k => hits(k).?(cdbDatas(k).asBits, 0.B(64)))).asUInt
    anyHit.?(bypVal, prfVal)

  def bypassFp(
    preg: Referable[UInt],
    prfVal: Referable[UInt],
    cdbValids: Seq[Referable[Bool]],
    cdbPdsts: Seq[Referable[UInt]],
    cdbDatas: Seq[Referable[UInt]]
  )(using Arena, Context, Block, InstanceContext): Referable[UInt] =
    val hits = cdbValids.indices.map(k => cdbValids(k) & (cdbPdsts(k) === preg))
    val anyHit = orTreeBool(hits)
    val bypVal = orTreeBits(cdbValids.indices.map(k => hits(k).?(cdbDatas(k).asBits, 0.B(64)))).asUInt
    anyHit.?(bypVal, prfVal)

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
    amoPrepValid: Referable[Bool],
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
        val vxFault    = RegInit(false.B)
        val vxCause    = RegInit(0.U(6))
        val vxGaddr    = RegInit(0.U(64))
        val vxImplicit = RegInit(false.B)

        val vxIdle = vxState === 0.U(2)
        val vxWait = vxState === 1.U(2)
        val vxResp = vxState === 2.U(2)

        out.xlatWant := vxIdle & xlat.request.valid
        out.xlatWait := vxWait
        val canStartX = vxIdle & !exAgu0Valid & !amoPrepValid & !amoTryMmu & !amoMissReg & !coreFlush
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
            vxFault    := mmuIo.mem0Resp.fault
            vxCause    := mmuIo.mem0Resp.cause
            vxGaddr    := mmuIo.mem0Resp.gaddr
            vxImplicit := mmuIo.mem0Resp.implicitRead
          }.otherwise {
            vxState := 1.U(2)
          }
        }
        when(vxWait) {
          when(coreFlush) {
            vxState    := 2.U(2)
            vxFault    := true.B
            vxCause    := 0.U(6)
            vxImplicit := false.B
          }.otherwise {
            when(mmu0Ready) {
              vxState    := 2.U(2)
              vxPaddr    := mmuIo.mem0Resp.paddr
              vxPbmt     := mmuIo.mem0Resp.pbmt
              vxFault    := mmuIo.mem0Resp.fault
              vxCause    := mmuIo.mem0Resp.cause
              vxGaddr    := mmuIo.mem0Resp.gaddr
              vxImplicit := mmuIo.mem0Resp.implicitRead
            }
          }
        }
        xlat.response.valid        := vxResp
        xlat.response.bits.address := zeroExt(vxPaddr, paB, 64)
        xlat.response.bits.fault   := vxFault
        xlat.response.bits.cause   := zeroExt(vxCause, 6, 64)
        xlat.response.bits.pbmt.foreach(_ := vxPbmt)
        xlat.response.bits.guestValue.foreach(_ := vxGaddr.asBits.bits(61, 0).asUInt)
        xlat.response.bits.implicitRead.foreach(_ := vxImplicit)
        when(vxResp & xlat.response.ready) { vxState := 0.U(2) }
      case None =>
        out.xlatWant   := false.B
        out.xlatWait   := false.B
        out.xlatStart  := false.B
        out.xlatVaddr  := 0.U(64)
        out.xlatWrite  := false.B
        out.xlatAtomic := false.B

  private[a3] def wireVectorSubsystem(
    parameter: DitDahA3Parameter,
    vtopOpt: Option[Interface[DitDahA3VectorTopIO]],
    robIo: Interface[DitDahA3RobIO],
    csrIo: Interface[DitDahA3CsrIO],
    lsqIo: Interface[DitDahA3LsqIO],
    mmuIo: Interface[DitDahA3MmuIO],
    dp: Reg[RnDpGroup],
    prfIo: Interface[DitDahA3PrfIO],
    fpPrfIo: Interface[DitDahA3FpPrfIO],
    dpValid: Referable[Bool],
    dpFire: Referable[Bool],
    coreFlush: Referable[Bool],
    branchSquash: Referable[Bool],
    squashRobPtr: Referable[UInt],
    irqTake: Referable[Bool],
    atomicBusy: Referable[Bool],
    sysWantPrf: Referable[Bool],
    amoWantPrf: Referable[Bool],
    amoPrepValid: Referable[Bool],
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
      (preg === 0.U(pb)) | orTreeBool((1 until parameter.intPrfEntries).map(p => (preg === p.U(pb)) & prfIo.readyMask(p)))
    def fpPrfReady(preg: Referable[UInt]): Referable[Bool] =
      orTreeBool((0 until parameter.fpPrfEntries).map(p => (preg === p.U(fpb)) & fpPrfIo.readyMask(p)))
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
        val isVecLane  = Seq.tabulate(4)(i => dpValid & dp.uops(i).valid & dp.uops(i).isVector)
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
        vtop.dispatch.bits.scalar1     := vSendEnt.rs1Valid.?(prfIo.readData(10), 0.U(64))
        vtop.dispatch.bits.scalar2     := vSendEnt.rs2Valid.?(prfIo.readData(11), 0.U(64))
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
        out.commitTval     := vcBits.tval
        out.commitGaddr    := vcBits.guestValue.map(g => (0.B(2) ## g.asBits).asUInt).getOrElse(0.U(64))
        out.commitImplicit := vcBits.implicitRead.getOrElse(false.B)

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
            when(dpFire & !coreFlush & !branchSquash & isVecLane(i) & (slot === eU)) {
              val u = dp.uops(i)
              vqEntries(e).robPtr       := robIo.allocPtrs(i)
              vqEntries(e).instruction  := u.execInsn
              vqEntries(e).pc           := u.pc
              vqEntries(e).rs1Valid     := u.usesRs1
              vqEntries(e).physRs1      := u.prs1
              vqEntries(e).rs2Valid     := u.usesRs2
              vqEntries(e).physRs2      := u.prs2
              vqEntries(e).fpRs1Valid   := u.usesFrs1
              vqEntries(e).physFrs1     := u.fprs1
              vqEntries(e).isLoad       := u.vecIsLoad
              vqEntries(e).isStore      := u.vecIsStore
              vqEntries(e).isVset       := u.vecIsVset
              vqEntries(e).writesRd     := u.writesRd
              vqEntries(e).physRd       := u.pdst.asBits.bits(pb - 1, 0).asUInt
              vqEntries(e).writesFd     := u.writesFrd
              vqEntries(e).physFd       := u.pdst.asBits.bits(fpb - 1, 0).asUInt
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
            when(dpFire) { vTail := (vTail + dispVecCnt).asBits.bits(vqPtrB - 1, 0).asUInt }
          }
        }

        wireVectorXlatBridge(parameter, vtop.translation, mmuIo, mmu0Ready, exAgu0Valid, amoPrepValid, amoTryMmu, amoMissReg, coreFlush, out)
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
        out.commitTval     := 0.U(64)
        out.commitGaddr    := 0.U(64)
        out.commitImplicit := false.B
        vecDcReq.valid    := false.B
        vecDcReq.isWrite  := false.B
        vecDcReq.uncached := false.B
        vecDcReq.addr     := 0.U(parameter.physicalAddressBits)
        vecDcReq.size     := 0.U(2)
        vecDcReq.wmask    := 0.U(8)
        vecDcReq.wdata    := 0.U(64)
        vecDcRespReady    := true.B

@generator
object DitDahA3BrIssueQueueBank
    extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3IssueQueueIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3IssueQueueBrBank"

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3IssueQueueIO]]
    val depth = math.max(4, parameter.brIqEntries / 2)
    DitDahA3IssueQueueImpl.architecture(parameter, io, "br", Some(depth))

private object DitDahA3CoreWiring:
  final case class BranchCompletion(
    ex: Reg[ExPipeReg], result: Referable[BruResult], survives: Referable[Bool], resolve: Referable[Bool]
  )

  final case class BranchResolution(
    bru0: BranchCompletion, bru1: BranchCompletion,
    branchSquash: Referable[Bool], squashRobPtr: Referable[UInt],
    restoreCkptId: Referable[UInt], redirectPc: Referable[UInt]
  )

  def resolveBranches(
    parameter: DitDahA3Parameter, head: Referable[UInt], coreFlush: Referable[Bool],
    exBru0: Reg[ExPipeReg], exBru0Valid: Reg[Bool], exBru1: Reg[ExPipeReg], exBru1Valid: Reg[Bool]
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope, Seq[LayerTree]): BranchResolution =
    def evaluate(ex: Reg[ExPipeReg]): Referable[BruResult] =
      DitDahA3IntPipes.evalBru(
        ex.brOp, ex.pc, ex.insnLen2, parameter.enableC, ex.predTaken, ex.predTarget, ex.op1, ex.op2, ex.imm
      )
    def age(ex: Reg[ExPipeReg]): Referable[UInt] =
      (ex.robPtr - head).asBits.bits(parameter.robPtrBits - 1, 0).asUInt

    val bru0Res = evaluate(exBru0)
    val bru1Res = evaluate(exBru1)
    val bru0Live = exBru0Valid & !coreFlush
    val bru1Live = exBru1Valid & !coreFlush
    val bru0Mis = bru0Live & bru0Res.mispredicted
    val bru1Mis = bru1Live & bru1Res.mispredicted
    val bru0Older = age(exBru0) < age(exBru1)
    val pick0Squash = bru0Mis & (!bru1Mis | bru0Older)
    val pick1Squash = bru1Mis & !pick0Squash
    val branchSquash = pick0Squash | pick1Squash
    val squashRobPtr = pick0Squash.?(exBru0.robPtr, exBru1.robPtr)
    val restoreCkptId = pick0Squash.?(exBru0.ckptId, exBru1.ckptId)
    val redirectPc = pick0Squash.?(bru0Res.nextPc, bru1Res.nextPc)

    val bru0Survives = bru0Live & !(pick1Squash & !bru0Older)
    val bru1Survives = bru1Live & !(pick0Squash & bru0Older)
    val branchResolve  = bru0Survives & !bru0Res.mispredicted
    val branchResolve1 = bru1Survives & !bru1Res.mispredicted

    DitDahA3Formal.safety(parameter) {
      DitDahA3Formal.assertActive(!bru1Live | !exBru1.writesRd, "bru1_no_link_write")
      DitDahA3Formal.assertActive(!(bru0Live & bru1Live) | (exBru0.ckptId =/= exBru1.ckptId), "bru_distinct_checkpoints")
      DitDahA3Formal.assertActive(!(branchSquash & branchResolve) | (restoreCkptId =/= exBru0.ckptId), "bru0_resolve_not_restore")
      DitDahA3Formal.assertActive(!(branchSquash & branchResolve1) | (restoreCkptId =/= exBru1.ckptId), "bru1_resolve_not_restore")
    }
    BranchResolution(
      BranchCompletion(exBru0, bru0Res, bru0Survives, branchResolve),
      BranchCompletion(exBru1, bru1Res, bru1Survives, branchResolve1),
      branchSquash, squashRobPtr, restoreCkptId, redirectPc
    )

  def zeroExt(x: Referable[UInt], srcW: Int, dstW: Int)(using
    Arena, Context, Block, InstanceContext
  ): Referable[UInt] =
    if dstW == srcW then x else (0.B(dstW - srcW) ## x.asBits).asUInt

  def orTreeBool(xs: Seq[Referable[Bool]])(using
    Arena, Context, Block, InstanceContext
  ): Referable[Bool] =
    if xs.size == 1 then xs.head
    else
      val mid = xs.size / 2
      orTreeBool(xs.take(mid)) | orTreeBool(xs.drop(mid))

  def orTreeBits(xs: Seq[Referable[Bits]])(using
    Arena, Context, Block, InstanceContext
  ): Referable[Bits] =
    if xs.size == 1 then xs.head
    else
      val mid = xs.size / 2
      orTreeBits(xs.take(mid)) | orTreeBits(xs.drop(mid))

  def bypassInt(
    preg: Referable[UInt],
    pb: Int,
    prfVal: Referable[UInt],
    cdbValids: Seq[Referable[Bool]],
    cdbPdsts: Seq[Referable[UInt]],
    cdbDatas: Seq[Referable[UInt]]
  )(using Arena, Context, Block, InstanceContext): Referable[UInt] =
    val hits = cdbValids.indices.map(k => (preg =/= 0.U(pb)) & cdbValids(k) & (cdbPdsts(k) === preg))
    val anyHit = orTreeBool(hits)
    val bypVal = orTreeBits(cdbValids.indices.map(k => hits(k).?(cdbDatas(k).asBits, 0.B(64)))).asUInt
    anyHit.?(bypVal, prfVal)

  def bypassFp(
    preg: Referable[UInt],
    prfVal: Referable[UInt],
    cdbValids: Seq[Referable[Bool]],
    cdbPdsts: Seq[Referable[UInt]],
    cdbDatas: Seq[Referable[UInt]]
  )(using Arena, Context, Block, InstanceContext): Referable[UInt] =
    val hits = cdbValids.indices.map(k => cdbValids(k) & (cdbPdsts(k) === preg))
    val anyHit = orTreeBool(hits)
    val bypVal = orTreeBits(cdbValids.indices.map(k => hits(k).?(cdbDatas(k).asBits, 0.B(64)))).asUInt
    anyHit.?(bypVal, prfVal)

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

  def wireAxiArbiter(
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
    axi.ar.bits.len     := pickDcAr.?(dcAxi.ar.bits.len, feIo.ifuArLen)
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
    axi.r.ready         := rIsIfu.?(feIo.ifuRReady, dcAxi.r.ready)
    dcAxi.r.valid       := axi.r.valid & rIsDc
    dcAxi.r.bits.data   := axi.r.bits.data
    dcAxi.r.bits.id     := 0.U(parameter.axiIdBits)
    dcAxi.r.bits.resp   := axi.r.bits.resp
    dcAxi.r.bits.last   := axi.r.bits.last
    feIo.ifuRFire       := axi.r.valid & rIsIfu
    feIo.ifuRData       := axi.r.bits.data
    feIo.ifuRResp       := axi.r.bits.resp
    feIo.ifuRLast       := axi.r.bits.last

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

  def wireCacheMux(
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

    // Parallel read-only L1D load-hit Port 1 <-> LSQ Port 1.
    dcIo.req1.valid            := !amoOwns & lsqIo.memReq1.valid
    dcIo.req1.bits.addr        := lsqIo.memReq1.bits.addr
    dcIo.req1.bits.reqId       := (0.B(1) ## lsqIo.memReq1.bits.reqId.asBits).asUInt
    lsqIo.memReq1.ready        := !amoOwns & dcIo.req1.ready
    lsqIo.memResp1.valid       := dcIo.resp1.valid
    lsqIo.memResp1.bits.reqId  := dcIo.resp1.bits.reqId.asBits.bits(lsuIdxB - 1, 0).asUInt
    lsqIo.memResp1.bits.rdata  := dcIo.resp1.bits.rdata
    lsqIo.memResp1.bits.miss   := dcIo.resp1.bits.miss
    dcIo.resp1.ready           := lsqIo.memResp1.ready

  def maskedDataVa(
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

  def maskedHypVa(
    parameter: DitDahA3Parameter,
    csrIo: Interface[DitDahA3CsrIO],
    va: Referable[UInt]
  )(using Arena, Context, Block, InstanceContext): Referable[UInt] =
    if !parameter.enableSsnpm || !parameter.enableHypervisor then va
    else
      val paged = (parameter.virtualAddressBits != 0).B & (csrIo.vsatp.asBits.bits(63, 60) =/= 0.B(4))
      val vaB   = va.asBits
      def ext(n: Int): Referable[Bits] =
        (paged & vaB.bit(63 - n)).?(((BigInt(1) << n) - 1).B(n), 0.B(n)) ## vaB.bits(63 - n, 0)
      (csrIo.hypPmm === 2.U(2)).?(ext(7), (csrIo.hypPmm === 3.U(2)).?(ext(16), vaB)).asUInt

  def latchAguPipe(
    parameter: DitDahA3Parameter,
    csrIo: Interface[DitDahA3CsrIO],
    pipeValid: Reg[Bool],
    pipeReg: Reg[AguPipeReg],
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
    pipeValid := fire
    when(fire) {
      pipeReg.robPtr      := ex.robPtr
      pipeReg.isStore     := ex.isStore
      pipeReg.qIdx        := ex.lsuIdx
      pipeReg.addr        := mis.?(effAddr, pa64)
      pipeReg.vaddr       := maskedDataVa(parameter, csrIo, effAddr)
      pipeReg.misaligned  := mis
      pipeReg.accessFault := accFault
      pipeReg.faultCause   := mmuFault.?(mmuResp.cause, fbCause)
      pipeReg.trapGaddr    := mmuFault.?(mmuResp.gaddr, 0.U(64))
      pipeReg.trapImplicit := mmuFault & mmuResp.implicitRead
      pipeReg.uncached     := !cacheOk | (mmuResp.pbmt =/= 0.U(2))
    }

  def driveLsqAguPort(
    aguPort: Ref[LsqAguInput],
    pipeReg: Reg[AguPipeReg],
    fire: Referable[Bool]
  )(using Arena, Context, Block, InstanceContext): Unit =
    aguPort.valid        := fire
    aguPort.isStore      := pipeReg.isStore
    aguPort.qIdx         := pipeReg.qIdx
    aguPort.addr         := pipeReg.addr
    aguPort.vaddr        := pipeReg.vaddr
    aguPort.misaligned   := pipeReg.misaligned
    aguPort.accessFault  := pipeReg.accessFault
    aguPort.faultCause   := pipeReg.faultCause
    aguPort.trapGaddr    := pipeReg.trapGaddr
    aguPort.trapImplicit := pipeReg.trapImplicit
    aguPort.uncached     := pipeReg.uncached

  def wireSpecLoadPath(
    parameter: DitDahA3Parameter,
    dcIo: Interface[DitDahA3DCacheIO],
    lsqIo: Interface[DitDahA3LsqIO],
    exAgu0Valid: Referable[Bool],
    exAgu0: Reg[ExPipeReg],
    exAgu1Valid: Referable[Bool],
    exAgu1: Reg[ExPipeReg],
    aguPipe0Fire: Referable[Bool],
    aguPipe0: Reg[AguPipeReg],
    aguPipe1Fire: Referable[Bool],
    aguPipe1: Reg[AguPipeReg]
  )(using Arena, Context, Block, InstanceContext): Unit =
    val paB = parameter.physicalAddressBits
    val agu0Low14 = (exAgu0.op1.asBits.bits(13, 0).asUInt + exAgu0.imm.asBits.bits(13, 0).asUInt).asBits.bits(13, 0).asUInt
    val agu1Low14 = (exAgu1.op1.asBits.bits(13, 0).asUInt + exAgu1.imm.asBits.bits(13, 0).asUInt).asBits.bits(13, 0).asUInt

    // Launch speculative L1D VIPT lookup from pure EX-AGU FF state (no squash/flush gating).
    dcIo.specLd0.valid    := exAgu0Valid & !exAgu0.isStore
    dcIo.specLd0.vaddrLow := agu0Low14
    dcIo.specLd1.valid    := exAgu1Valid & !exAgu1.isStore
    dcIo.specLd1.vaddrLow := agu1Low14

    dcIo.specChk0.valid := aguPipe0Fire & !aguPipe0.isStore & !aguPipe0.misaligned & !aguPipe0.accessFault & !aguPipe0.uncached
    dcIo.specChk0.paddr := aguPipe0.addr.asBits.bits(paB - 1, 0).asUInt
    dcIo.specChk1.valid := aguPipe1Fire & !aguPipe1.isStore & !aguPipe1.misaligned & !aguPipe1.accessFault & !aguPipe1.uncached
    dcIo.specChk1.paddr := aguPipe1.addr.asBits.bits(paB - 1, 0).asUInt

    lsqIo.aguSpecHit(0)  := dcIo.specResp0.hit
    lsqIo.aguSpecData(0) := dcIo.specResp0.rdata
    lsqIo.aguSpecHit(1)  := dcIo.specResp1.hit
    lsqIo.aguSpecData(1) := dcIo.specResp1.rdata

  def wireHeadSysAndCsr(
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
    atomicResValid: Referable[Bool],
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
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope, Seq[LayerTree]): Referable[SysExecOut] =
    val physN = parameter.intPrfEntries
    val pb    = parameter.physRegBits

    def prfReady(preg: Referable[UInt]): Referable[Bool] =
      (preg === 0.U(pb)) | orTreeBool((1 until physN).map(p => (preg === p.U(pb)) & prfReadyMask(p)))

    val headSys           = robIo.headSys
    val pendingReg        = RegInit(false.B)
    val wroteMinstretReg  = RegInit(false.B)
    val execPrivReg       = RegInit(3.U(2))
    // Two-cycle CSR execute stage: latch read/legal/writeData so CSR write ports are flop-driven.
    val csrStageValidReg  = RegInit(false.B)
    val csrStageAddrReg   = RegInit(0.U(12))
    val csrStageOldReg    = RegInit(0.U(64))
    val csrStageNewReg    = RegInit(0.U(64))
    val csrStageWrReg     = RegInit(false.B)
    val csrStageTrapReg   = RegInit(false.B)
    val csrStageVirtReg   = RegInit(false.B)
    val csrStagePrivReg   = RegInit(3.U(2))
    val rdy1              = !headSys.usesRs1 | prfReady(headSys.prs1)
    val rdy2              = !headSys.usesRs2 | prfReady(headSys.prs2)
    val isWrsNto          = headSys.isWfi & (headSys.insn === 0x00d00073.U(32))
    val isWrsSto          = headSys.isWfi & (headSys.insn === 0x01d00073.U(32))
    val isWrs             = isWrsNto | isWrsSto
    val isRealWfi         = headSys.isWfi & !isWrs
    val wrsElapsedReg     = RegInit(0.U(6))
    val wrsIdleOk         = headSys.valid & isWrs & !pendingReg & !coreFlush & !irqTake & !rnmiTake & !debugHalted &
      lsqIo.memIdle & !dcBusy & !amoBusy & vecIdle
    val wrsWaiting        = wrsIdleOk & atomicResValid & !wfiWakeAny
    val wrsExpired        = wrsElapsedReg === 63.U(6)
    val wrsStall          = wrsWaiting & !wrsExpired
    val wrsTrapNow        = wrsWaiting & wrsExpired & isWrsNto & csrIo.wrsTimeout
    when(coreFlush | !wrsStall) {
      wrsElapsedReg := 0.U(6)
    }.otherwise {
      wrsElapsedReg := (wrsElapsedReg + 1.U(6)).asBits.bits(5, 0).asUInt
    }
    val wfiOkEarly        = csrIo.wfiLegal
    val wfiSleeping       = parameter.enablePowerCtrl.B & headSys.valid & isRealWfi & wfiOkEarly &
      !wfiWakeAny & !pendingReg & !coreFlush & !irqTake & !rnmiTake & !debugHalted &
      lsqIo.memIdle & !dcBusy & !amoBusy & vecIdle
    val canExec           = headSys.valid & !pendingReg & !coreFlush & !irqTake & !rnmiTake & !debugHalted & !wfiSleeping & !wrsStall &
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
    csrIo.writeAddress := debugCsrEn.?(debugCsrAddr, csrStageAddrReg)
    val oldCsrData = csrIo.readData
    val rmwCsrData = csrIo.rmwReadData
    val newCsrData = Wire(UInt(64))
    newCsrData := csrSrc
    when(csrOp === 2.B(2)) { newCsrData := (rmwCsrData.asBits | csrSrc.asBits).asUInt }
    when(csrOp === 3.B(2)) { newCsrData := (rmwCsrData.asBits & (csrSrc.asBits ^ BigInt("ffffffffffffffff", 16).B(64))).asUInt }
    csrIo.writeData := debugCsrEn.?(debugCsrWdata, csrStageNewReg)

    val csrOk       = csrWrIntent.?(csrIo.writeLegal, csrIo.legal)
    val csrRoTrap   = csrWrIntent & (csrAddr.asBits.bits(11, 10) === 3.B(2))
    val csrVirtTrap = !csrOk & !csrRoTrap & csrIo.csrVirtual
    val mretOk      = csrIo.mretLegal
    val sretOk      = csrIo.sretLegal
    val mnretOk     = csrIo.mnretLegal.getOrElse(false.B)
    val dretOk      = csrIo.dretLegal.getOrElse(false.B)
    val wfiOk       = isRealWfi.?(csrIo.wfiLegal, !wrsTrapNow)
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
    val isVirtTrap = (headSys.isCsr & csrVirtTrap) |
      (csrIo.virtualMode & (
        (headSys.isSret & csrIo.guestSretTrap) |
        (isRealWfi & !csrIo.wfiLegal & csrIo.wfiVirtual) |
        (isWrsNto & wrsTrapNow & csrIo.wrsVirtual) |
        (headSys.isSfence & (
          isHfence |
          (csrIo.privilege === 0.U(2)) |
          (!isSvinvalBar & (csrIo.privilege === 1.U(2)) & csrIo.vtvm)
        ))
      ))

    val csrStageAbort = coreFlush | irqTake | rnmiTake | debugHalted
    val csrStageStart = canExec & headSys.isCsr & !csrStageValidReg
    val csrStageFire  = csrStageValidReg & !csrStageAbort
    val nonCsrExec    = canExec & !headSys.isCsr & !csrStageValidReg
    val sysFire       = nonCsrExec | csrStageFire

    when(csrStageAbort) {
      csrStageValidReg := false.B
    }.otherwise {
      csrStageValidReg := csrStageStart
      when(csrStageStart) {
        csrStageAddrReg := csrAddr
        csrStageOldReg  := oldCsrData
        csrStageNewReg  := newCsrData
        csrStageWrReg   := csrWrIntent & csrOk
        csrStageTrapReg := !csrOk
        csrStageVirtReg := csrVirtTrap
        csrStagePrivReg := csrIo.privilege
      }
    }

    // Register TLB maintenance one cycle so ROB/CSR -> MMU maintenance is never combinational;
    // the SFENCE retires with sysFlush on the same cycle mmuMaintReg fires.
    val maintValidReg    = RegInit(false.B)
    val maintIsGuestReg  = RegInit(false.B)
    val maintIsVsReg     = RegInit(false.B)
    val maintHasVaddrReg = RegInit(false.B)
    val maintHasAsidReg  = RegInit(false.B)
    val maintVaddrReg    = RegInit(0.U(64))
    val maintAsidReg     = RegInit(0.U(16))
    val maintVmidReg     = RegInit(0.U(14))
    val fireMaint        = nonCsrExec & headSys.isSfence & sfenceOk & !isSvinvalBar
    maintValidReg := fireMaint
    when(fireMaint) {
      maintIsGuestReg  := isHfenceG
      maintIsVsReg     := isHfenceV
      maintHasVaddrReg := rs1Field =/= 0.U(5)
      maintHasAsidReg  := rs2Field =/= 0.U(5)
      maintVaddrReg    := src1Val
      maintAsidReg     := src2Val.asBits.bits(15, 0).asUInt
      maintVmidReg     := src2Val.asBits.bits(13, 0).asUInt
    }
    mmuMaint.valid    := maintValidReg
    mmuMaint.isGuest  := maintIsGuestReg
    mmuMaint.isVs     := maintIsVsReg
    mmuMaint.hasVaddr := maintHasVaddrReg
    mmuMaint.hasAsid  := maintHasAsidReg
    mmuMaint.vaddr    := maintVaddrReg
    mmuMaint.asid     := maintAsidReg
    mmuMaint.vmid     := maintVmidReg

    val doCsrWrite = csrStageFire & csrStageWrReg
    csrIo.write := debugCsrEn.?(debugCsrWr & csrIo.writeLegal, doCsrWrite)
    csrIo.mret  := nonCsrExec & headSys.isMret & mretOk
    csrIo.sret  := nonCsrExec & headSys.isSret & sretOk
    csrIo.mnret.foreach(_ := nonCsrExec & headSys.isMnret & mnretOk)
    csrIo.dret.foreach(_ := debugResume | (nonCsrExec & headSys.isDret & dretOk))
    csrIo.rnmiTrap.foreach(_ := rnmiTake)

    // Trap / asynchronous interrupt entry into CSR on retire.
    csrIo.trap          := (robIo.retireTrap & !ebreakDebug) | irqTake
    csrIo.trapPc        := (irqTake | rnmiTake).?(robIo.headPc, robIo.retire(0).pc)
    csrIo.trapCause     := irqTake.?(csrIo.interruptCause, (0.B(58) ## robIo.retire(0).trapCause.asBits).asUInt)
    csrIo.trapValue        := irqTake.?(0.U(64), robIo.retire(0).trapTval)
    csrIo.trapGuestAddr    := irqTake.?(0.U(64), robIo.retire(0).trapGaddr)
    csrIo.trapImplicitRead := !irqTake & robIo.retire(0).trapImplicit
    csrIo.trapHypMem       := !irqTake & robIo.retire(0).isHypMem

    when(coreFlush | (robIo.retire(0).valid & pendingReg)) {
      pendingReg       := false.B
      wroteMinstretReg := false.B
    }.otherwise {
      when(sysFire) {
        pendingReg       := true.B
        wroteMinstretReg := doCsrWrite & (csrStageAddrReg === 0xb02.U(12))
        execPrivReg      := csrStageFire.?(csrStagePrivReg, csrIo.privilege)
      }
    }

    val out = Wire(new SysExecOut)
    out.fire        := sysFire
    out.trap        := csrStageFire.?(csrStageTrapReg, sysTrap)
    out.cause       := csrStageFire.?(
      csrStageVirtReg.?(DitDahA3Op.CauseVirtualInsn.U(6), DitDahA3Op.CauseIllegalInsn.U(6)),
      isVirtTrap.?(DitDahA3Op.CauseVirtualInsn.U(6), DitDahA3Op.CauseIllegalInsn.U(6))
    )
    out.tval        := (0.B(32) ## headSys.insn.asBits).asUInt
    out.rdVal       := csrStageFire.?(csrStageOldReg, oldCsrData)
    out.hasNpc      := !csrStageFire & !sysTrap & (headSys.isMret | headSys.isSret | headSys.isMnret | headSys.isDret)
    out.nextPc      := headSys.isMnret.?(csrIo.mnretTargetPc.getOrElse(0.U(64)),
      headSys.isDret.?(csrIo.dpc.getOrElse(0.U(64)), csrIo.retTargetPc))
    out.pending     := pendingReg
    out.execPriv    := execPrivReg
    out.wfiSleeping := wfiSleeping

    DitDahA3Formal.safety(parameter) {
      val inVirtMode = csrIo.virtualMode & (csrIo.privilege <= 1.U(2))
      val isRoAddr   = csrAddr.asBits.bits(11, 10) === 3.B(2)
      val roWrStart  = csrStageStart & inVirtMode & headSys.isCsr & csrWrIntent & isRoAddr
      val roRdVirt   = csrStageStart & inVirtMode & headSys.isCsr & !csrWrIntent & isRoAddr & !csrIo.legal & csrIo.csrVirtual
      val fRoWrReg   = RegInit(false.B)
      val fRoRdReg   = RegInit(false.B)
      when(csrStageAbort) {
        fRoWrReg := false.B
        fRoRdReg := false.B
      }.otherwise {
        fRoWrReg := roWrStart
        fRoRdReg := roRdVirt
      }
      DitDahA3Formal.assertActive(!roWrStart | (!csrOk & csrRoTrap & !csrVirtTrap), "csr_vu_vs_ro_write_beats_virtual_stage")
      DitDahA3Formal.assertActive(
        !(csrStageFire & fRoWrReg) | (out.fire & out.trap & (out.cause === DitDahA3Op.CauseIllegalInsn.U(6)) & !doCsrWrite),
        "csr_vu_vs_ro_write_mcause2_not_22"
      )
      DitDahA3Formal.assertActive(
        !(csrStageFire & fRoRdReg) | (out.fire & out.trap & (out.cause === DitDahA3Op.CauseVirtualInsn.U(6))),
        "csr_vu_vs_ro_read_allows_mcause22"
      )
      val onlySfence   = headSys.isSfence & !headSys.isMret & !headSys.isSret & !headSys.isMnret & !headSys.isDret & !headSys.isWfi
      val hfenceInVirt = nonCsrExec & onlySfence & isHfence & inVirtMode
      DitDahA3Formal.assertActive(
        !hfenceInVirt | (out.fire & out.trap & (out.cause === DitDahA3Op.CauseVirtualInsn.U(6))),
        "hfence_vu_vs_raises_mcause22"
      )
      DitDahA3Formal.assertActive(
        !(hfenceInVirt & (csrIo.privilege === 0.U(2))) | (out.fire & out.trap & (out.cause === DitDahA3Op.CauseVirtualInsn.U(6))),
        "hfence_vu_raises_mcause22"
      )
      DitDahA3Formal.assertActive(
        !(nonCsrExec & onlySfence & isHfence & !csrIo.virtualMode & (csrIo.privilege === 0.U(2))) |
          (out.fire & out.trap & (out.cause === DitDahA3Op.CauseIllegalInsn.U(6))),
        "hfence_nonvirt_u_raises_mcause2"
      )
    }

    DitDahA3Formal.cover(parameter) {
      val inVirtMode = csrIo.virtualMode & (csrIo.privilege <= 1.U(2))
      val isRoAddr   = csrAddr.asBits.bits(11, 10) === 3.B(2)
      val roWrStart  = csrStageStart & inVirtMode & headSys.isCsr & csrWrIntent & isRoAddr
      val roRdVirt   = csrStageStart & inVirtMode & headSys.isCsr & !csrWrIntent & isRoAddr & !csrIo.legal & csrIo.csrVirtual
      val fRoWrCov   = RegInit(false.B)
      val fRoVirtCov = RegInit(false.B)
      val fRoRdCov   = RegInit(false.B)
      when(csrStageAbort) {
        fRoWrCov   := false.B
        fRoVirtCov := false.B
        fRoRdCov   := false.B
      }.otherwise {
        fRoWrCov   := roWrStart
        fRoVirtCov := csrIo.csrVirtual
        fRoRdCov   := roRdVirt
      }
      DitDahA3Formal.coverActive(roWrStart & csrIo.csrVirtual, "cov_csr_vu_vs_ro_write_with_virtual")
      DitDahA3Formal.coverActive(
        csrStageFire & fRoWrCov & fRoVirtCov & out.trap & (out.cause === DitDahA3Op.CauseIllegalInsn.U(6)),
        "cov_csr_vu_vs_ro_write_mcause2"
      )
      DitDahA3Formal.coverActive(
        csrStageFire & fRoRdCov & out.trap & (out.cause === DitDahA3Op.CauseVirtualInsn.U(6)),
        "cov_csr_vu_vs_ro_read_mcause22"
      )
      DitDahA3Formal.coverActive(
        nonCsrExec & headSys.isSfence & isHfence & csrIo.virtualMode & (csrIo.privilege === 0.U(2)) &
          out.trap & (out.cause === DitDahA3Op.CauseVirtualInsn.U(6)),
        "cov_hfence_vu_raises_mcause22"
      )
      DitDahA3Formal.coverActive(
        nonCsrExec & headSys.isSfence & isHfence & csrIo.virtualMode & (csrIo.privilege === 1.U(2)) &
          out.trap & (out.cause === DitDahA3Op.CauseVirtualInsn.U(6)),
        "cov_hfence_vs_raises_mcause22"
      )
      DitDahA3Formal.coverActive(
        nonCsrExec & headSys.isSfence & isHfence & !csrIo.virtualMode & (csrIo.privilege === 0.U(2)) &
          out.trap & (out.cause === DitDahA3Op.CauseIllegalInsn.U(6)),
        "cov_hfence_nonvirt_u_raises_mcause2"
      )
    }
    out

  private def captureLane(
    parameter: DitDahA3Parameter,
    lane: Ref[RnDpLane],
    u: Referable[DecodedUop],
    intTags: Referable[RenameDispOut],
    fpTags: Referable[FpRenameDispOut],
    vecTags: Option[Referable[VectorRenameDispOut]]
  )(using Arena, Context, Block, InstanceContext): Unit =
    val pb  = parameter.physRegBits
    val fpb = parameter.fpPhysRegBits
    val vpb = parameter.vectorPhysRegBits
    val dstBits = math.max(vpb, math.max(pb, fpb))
    def destination(rd: Referable[UInt], frd: Referable[UInt], vd: Referable[UInt]): Referable[UInt] =
      u.writesFrd.?(zeroExt(frd, fpb, dstBits),
        u.vecWritesVd.?(zeroExt(vd, vpb, dstBits), zeroExt(rd, pb, dstBits)))

    lane.valid        := u.valid
    lane.pc           := u.pc
    lane.execInsn     := u.execInsn
    lane.insnLen2     := u.insnLen2
    lane.execUnit     := u.execUnit
    lane.aluOp        := u.aluOp
    lane.isBitManip   := u.isBitManip
    lane.isWord       := u.isWord
    lane.useImm       := u.useImm
    lane.brOp         := u.brOp
    lane.isBranch     := u.isBranch
    lane.isCondBranch := u.isCondBranch
    lane.isCall       := u.isCall
    lane.isRet        := u.isRet
    lane.predTaken    := u.predTaken
    lane.ftqPtr       := u.ftqPtr
    lane.ftqEnd       := u.ftqEnd
    lane.isLoad       := u.isLoad
    lane.isStore      := u.isStore
    lane.isFpMem      := u.isFpMem
    lane.isFence      := u.isFence
    lane.isFenceI     := u.isFenceI
    lane.isAtomic     := u.isAtomic
    lane.memSize      := u.memSize
    lane.memUnsigned  := u.memUnsigned
    lane.isSys        := u.isSys
    lane.isCsr        := u.isCsr
    lane.isMret       := u.isMret
    lane.isSret       := u.isSret
    lane.isMnret      := u.isMnret
    lane.isDret       := u.isDret
    lane.isEbreak     := u.isEbreak
    lane.isWfi        := u.isWfi
    lane.isSfence     := u.isSfence
    lane.fpRm         := u.fpRm
    lane.usesRs1      := u.usesRs1
    lane.usesRs2      := u.usesRs2
    lane.usesFrs1     := u.usesFrs1
    lane.usesFrs2     := u.usesFrs2
    lane.usesFrs3     := u.usesFrs3
    lane.fpUsesIntRs1 := u.fpUsesIntRs1
    lane.writesRd     := u.writesRd
    lane.writesFrd    := u.writesFrd
    lane.isVector     := u.isVector
    lane.vecIsLoad    := u.vecIsLoad
    lane.vecIsStore   := u.vecIsStore
    lane.vecIsVset    := u.vecIsVset
    lane.vecWritesVd  := u.vecWritesVd
    lane.trap         := u.trap
    lane.trapCause    := u.trapCause
    lane.raw16        := u.insn.asBits.bits(15, 0).asUInt
    lane.imm32        := u.imm.asBits.bits(31, 0).asUInt
    lane.prs1         := intTags.prs1
    lane.prs2         := intTags.prs2
    lane.fprs1        := fpTags.prs1
    lane.fprs2        := fpTags.prs2
    lane.fprs3        := fpTags.prs3
    lane.pdst         := destination(intTags.pdst, fpTags.pdst, vecTags.map(_.physVd).getOrElse(0.U(vpb)))
    lane.oldPdst      := destination(intTags.oldPdst, fpTags.oldPdst, vecTags.map(_.oldPhysVd).getOrElse(0.U(vpb)))

  private def dispatchImm(u: Referable[RnDpLane])(using Arena, Context, Block, InstanceContext): Referable[UInt] =
    val b = u.imm32.asBits
    (b.bit(31).?(BigInt("ffffffff", 16).B(32), 0.B(32)) ## b).asUInt

  def wireRobAlloc(
    parameter: DitDahA3Parameter,
    dpValid: Referable[Bool],
    dp: Reg[RnDpGroup],
    robIo: Interface[DitDahA3RobIO],
    lsqIo: Interface[DitDahA3LsqIO],
    dpFire: Referable[Bool],
    branchSquash: Referable[Bool],
    squashRobPtr: Referable[UInt],
    dcBusy: Referable[Bool],
    vecIdle: Referable[Bool],
    fenceIFlushed: Referable[Bool],
    irqTake: Referable[Bool],
    robMemViol: Referable[Bool],
    robViolPtr: Referable[UInt]
  )(using Arena, Context, Block, InstanceContext): Unit =
    val pb  = parameter.physRegBits
    val fpb = parameter.fpPhysRegBits
    val vpb = parameter.vectorPhysRegBits
    for i <- 0 until 4 do
      val u = dp.uops(i)
      val dst = u.execInsn.asBits.bits(11, 7).asUInt
      val headDeferred = u.isAtomic | u.isCsr | u.isMret | u.isSret | u.isMnret | u.isDret | u.isWfi | u.isSfence
      robIo.alloc(i).valid       := dpValid & u.valid
      robIo.alloc(i).done        := (u.isSys | u.trap) & !headDeferred
      robIo.alloc(i).pc          := u.pc
      robIo.alloc(i).insn        := u.insnLen2.?((0.B(16) ## u.raw16.asBits).asUInt, u.execInsn)
      robIo.alloc(i).insnLen2    := u.insnLen2
      robIo.alloc(i).ftqEnd      := u.ftqEnd
      robIo.alloc(i).rd          := u.writesRd.?(dst, 0.U(5))
      robIo.alloc(i).writesRd    := u.writesRd
      robIo.alloc(i).pdst        := u.pdst.asBits.bits(pb - 1, 0).asUInt
      robIo.alloc(i).oldPdst     := u.oldPdst.asBits.bits(pb - 1, 0).asUInt
      robIo.alloc(i).frd         := u.writesFrd.?(dst, 0.U(5))
      robIo.alloc(i).writesFrd   := u.writesFrd
      robIo.alloc(i).fpPdst      := u.pdst.asBits.bits(fpb - 1, 0).asUInt
      robIo.alloc(i).fpOldPdst   := u.oldPdst.asBits.bits(fpb - 1, 0).asUInt
      robIo.alloc(i).isVector     := u.isVector
      robIo.alloc(i).vecIsStore   := u.vecIsStore
      robIo.alloc(i).vecWritesVd  := u.vecWritesVd
      robIo.alloc(i).vecVd        := u.isVector.?(dst, 0.U(5))
      robIo.alloc(i).vecPhysVd    := u.pdst.asBits.bits(vpb - 1, 0).asUInt
      robIo.alloc(i).vecOldPhysVd := u.oldPdst.asBits.bits(vpb - 1, 0).asUInt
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
      val uInsnB  = u.execInsn.asBits
      val uIsHyp  = parameter.enableHypervisor.B & (uInsnB.bits(6, 0) === 0x73.B(7))
      val uIsCbo  = (parameter.enableZicbom || parameter.enableZicboz).B &
        (uInsnB.bits(6, 0) === 0x0f.B(7)) & (uInsnB.bits(14, 12) === 2.B(3))
      val uCboImm = uInsnB.bits(31, 20).asUInt
      val uCboOp  = (uCboImm === 4.U(12)).?(
        DitDahA3Op.AmoCboZero.U(5),
        (uCboImm === 2.U(12)).?(
          DitDahA3Op.AmoCboFlush.U(5),
          (uCboImm === 1.U(12)).?(DitDahA3Op.AmoCboClean.U(5), DitDahA3Op.AmoCboInval.U(5))
        )
      )
      val uHypHsv = uInsnB.bit(25)
      val uHypRs2 = uInsnB.bits(24, 20).asUInt
      val uHypOp  = uHypHsv.?(
        DitDahA3Op.AmoHsv.U(5),
        (uHypRs2 === 3.U(5)).?(
          DitDahA3Op.AmoHlvx.U(5),
          (uHypRs2 === 1.U(5)).?(DitDahA3Op.AmoHlvU.U(5), DitDahA3Op.AmoHlvS.U(5))
        )
      )
      robIo.alloc(i).amoOp        := uIsCbo.?(uCboOp, uIsHyp.?(uHypOp, uInsnB.bits(31, 27).asUInt))
      robIo.alloc(i).memSize      := u.memSize
      robIo.alloc(i).memUnsigned  := u.memUnsigned
      robIo.alloc(i).prs1         := u.prs1
      robIo.alloc(i).prs2         := u.prs2
      robIo.alloc(i).usesRs1      := u.usesRs1
      robIo.alloc(i).usesRs2      := u.usesRs2
      robIo.alloc(i).imm          := dispatchImm(u)
      robIo.alloc(i).trap         := u.trap
      robIo.alloc(i).trapCause    := u.trapCause
      robIo.alloc(i).trapTval     := dp.trapTval
      robIo.alloc(i).trapGaddr    := dp.trapGaddr
      robIo.alloc(i).trapImplicit := dp.trapImplicit
    robIo.allocCount     := dpValid.?(dp.count, 0.U(3))
    robIo.allocFire      := dpFire
    robIo.branchSquash   := branchSquash
    robIo.squashRobPtr   := squashRobPtr
    robIo.memViolation   := robMemViol
    robIo.violRobPtr     := robViolPtr
    robIo.fenceCanRetire := lsqIo.memIdle & !dcBusy & vecIdle & (!robIo.headIsFenceI | fenceIFlushed)
    robIo.irqTake        := irqTake

  def wireRenameDispatch(
    parameter: DitDahA3Parameter,
    feIo: Interface[DitDahA3FrontendIO],
    renIo: Interface[DitDahA3RenameIO],
    fpRenIo: Interface[DitDahA3FpRenameIO],
    vecRenIo: Option[Interface[DitDahA3VectorRenameIO]],
    robIo: Interface[DitDahA3RobIO],
    lsqIo: Interface[DitDahA3LsqIO],
    iqs: Seq[Interface[DitDahA3IssueQueueIO]],
    fpIqs: Seq[Interface[DitDahA3FpIssueQueueIO]],
    vecCanEnq: Referable[Bool],
    rnDpValid: Reg[Bool],
    rnDpBuf: Reg[RnDpGroup],
    br: BranchResolution,
    coreFlush: Referable[Bool]
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope): (Referable[Bool], Referable[Bool]) =
    val ab       = parameter.archRegBits
    val rpb      = parameter.robPtrBits
    val fbValid  = feIo.fbValid
    val fbUops   = feIo.fbUops
    val redirect = coreFlush | br.branchSquash
    val iqSpace  = !orTreeBool(iqs.map[Referable[Bool]](q => !q.canEnq) ++ fpIqs.map[Referable[Bool]](q => !q.canEnq))
    val dpFire   = rnDpValid & !redirect & robIo.canAlloc & lsqIo.canAlloc & vecCanEnq & iqSpace
    val rnCanAccept = !rnDpValid | dpFire
    val branches = Seq.tabulate(4)(i => fbUops(i).valid & fbUops(i).isBranch)
    val (br0Valid, br0Lane, br1Valid, br1Lane) = DitDahA3Rename.pickFirstTwo(branches, 2)
    val ckptCanAlloc  = renIo.ckptCanAlloc & fpRenIo.ckptCanAlloc & vecRenIo.map(_.ckptCanAlloc).getOrElse(true.B)
    val ckptCanAlloc2 = renIo.ckptCanAlloc2 & fpRenIo.ckptCanAlloc2 & vecRenIo.map(_.ckptCanAlloc2).getOrElse(true.B)
    val rnFire = fbValid & !redirect & rnCanAccept & renIo.canAlloc & fpRenIo.canAlloc &
      vecRenIo.map(_.canAlloc).getOrElse(true.B) & (!br0Valid | ckptCanAlloc) & (!br1Valid | ckptCanAlloc2)

    // A stalled group owns the current tail. A simultaneous replacement starts just beyond it.
    val rnDpCount = zeroExt(rnDpBuf.count, 3, rpb)
    val rnRobBase = dpFire.?((robIo.tailPtr + rnDpCount).asBits.bits(rpb - 1, 0).asUInt, robIo.tailPtr)
    val dispBranchRobPtr  = (rnRobBase + zeroExt(br0Lane, 2, rpb)).asBits.bits(rpb - 1, 0).asUInt
    val dispBranch1RobPtr = (rnRobBase + zeroExt(br1Lane, 2, rpb)).asBits.bits(rpb - 1, 0).asUInt

    rnDpValid := !redirect & (rnFire | (rnDpValid & !dpFire))
    when(rnFire) {
      rnDpBuf.count       := feIo.fbCount
      rnDpBuf.hasBranch0  := br0Valid
      rnDpBuf.hasBranch1  := br1Valid
      rnDpBuf.br0Lane     := br0Lane
      rnDpBuf.br1Lane     := br1Lane
      rnDpBuf.ckptId0     := renIo.allocCkptId
      rnDpBuf.ckptId1     := renIo.allocCkptId1
      rnDpBuf.predTarget0 := fbUops(br0Lane).predTarget
      rnDpBuf.predTarget1 := fbUops(br1Lane).predTarget
      for i <- 3 to 0 by -1 do
        when(fbUops(i).valid & fbUops(i).trap) {
          rnDpBuf.trapTval     := fbUops(i).trapTval
          rnDpBuf.trapGaddr    := fbUops(i).trapGaddr
          rnDpBuf.trapImplicit := fbUops(i).trapImplicit
        }
    }

    def intRaw(lane: Int, reg: Referable[UInt])(using Block): Referable[Bool] =
      if lane == 0 then false.B
      else (0 until lane).map[Referable[Bool]] { j =>
        fbUops(j).valid & fbUops(j).writesRd & (fbUops(j).rd === reg) & (reg =/= 0.U(5))
      }.reduce(_ | _)

    def fpRaw(lane: Int, reg: Referable[UInt])(using Block): Referable[Bool] =
      if lane == 0 then false.B
      else (0 until lane).map[Referable[Bool]] { j =>
        fbUops(j).valid & fbUops(j).writesFrd & (fbUops(j).frd === reg)
      }.reduce(_ | _)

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

      when(rnFire) {
        val lane = rnDpBuf.uops(i)
        captureLane(parameter, lane, u, renIo.dispOut(i), fpRenIo.dispOut(i), vecRenIo.map(_.dispOut(i)))
        lane.intRaw1 := intRaw(i, u.rs1)
        lane.intRaw2 := intRaw(i, u.rs2)
        lane.fpRaw1  := fpRaw(i, u.frs1)
        lane.fpRaw2  := fpRaw(i, u.frs2)
        lane.fpRaw3  := fpRaw(i, u.frs3)
      }

    renIo.dispFire          := rnFire
    renIo.dispBranchRobPtr  := dispBranchRobPtr
    renIo.dispBranch1RobPtr := dispBranch1RobPtr
    renIo.robHead           := robIo.headPtr
    renIo.branchResolve     := br.bru0.resolve
    renIo.resolveCkptId     := br.bru0.ex.ckptId
    renIo.branchResolve1    := br.bru1.resolve
    renIo.resolveCkptId1    := br.bru1.ex.ckptId
    renIo.branchRestore     := br.branchSquash
    renIo.restoreCkptId     := br.restoreCkptId
    renIo.squashRobPtr      := br.squashRobPtr
    renIo.trapFlush         := coreFlush

    fpRenIo.dispFire          := rnFire
    fpRenIo.dispBranchRobPtr  := dispBranchRobPtr
    fpRenIo.dispBranch1RobPtr := dispBranch1RobPtr
    fpRenIo.robHead           := robIo.headPtr
    fpRenIo.branchResolve     := br.bru0.resolve
    fpRenIo.resolveCkptId     := br.bru0.ex.ckptId
    fpRenIo.branchResolve1    := br.bru1.resolve
    fpRenIo.resolveCkptId1    := br.bru1.ex.ckptId
    fpRenIo.branchRestore     := br.branchSquash
    fpRenIo.restoreCkptId     := br.restoreCkptId
    fpRenIo.squashRobPtr      := br.squashRobPtr
    fpRenIo.trapFlush         := coreFlush

    vecRenIo.foreach { vr =>
      vr.dispFire          := rnFire
      vr.dispBranchRobPtr  := dispBranchRobPtr
      vr.dispBranch1RobPtr := dispBranch1RobPtr
      vr.robHead           := robIo.headPtr
      vr.branchResolve     := br.bru0.resolve
      vr.resolveCkptId     := br.bru0.ex.ckptId
      vr.branchResolve1    := br.bru1.resolve
      vr.resolveCkptId1    := br.bru1.ex.ckptId
      vr.branchRestore     := br.branchSquash
      vr.restoreCkptId     := br.restoreCkptId
      vr.squashRobPtr      := br.squashRobPtr
      vr.trapFlush         := coreFlush
    }

    (rnFire, dpFire)

  def wireLsqAlloc(
    parameter: DitDahA3Parameter,
    dpValid: Referable[Bool],
    dp: Reg[RnDpGroup],
    robIo: Interface[DitDahA3RobIO],
    lsqIo: Interface[DitDahA3LsqIO],
    dpFire: Referable[Bool],
    branchSquash: Referable[Bool],
    squashRobPtr: Referable[UInt],
    coreFlush: Referable[Bool],
    amoBusy: Referable[Bool]
  )(using Arena, Context, Block, InstanceContext): Unit =
    val pb    = parameter.physRegBits
    val fpb   = parameter.fpPhysRegBits
    val pdstB = math.max(pb, fpb)
    for i <- 0 until 4 do
      val u = dp.uops(i)
      lsqIo.alloc(i).valid       := dpValid & u.valid
      lsqIo.alloc(i).isLoad      := u.isLoad
      lsqIo.alloc(i).isStore     := u.isStore
      lsqIo.alloc(i).robPtr      := robIo.allocPtrs(i)
      lsqIo.alloc(i).pdst        := u.pdst.asBits.bits(pdstB - 1, 0).asUInt
      lsqIo.alloc(i).writesRd    := u.writesRd
      lsqIo.alloc(i).writesFrd   := u.writesFrd
      lsqIo.alloc(i).memSize     := u.memSize
      lsqIo.alloc(i).memUnsigned := u.memUnsigned
      lsqIo.retireValid(i)       := robIo.retire(i).valid & !robIo.retire(i).trap
      lsqIo.retireRobPtr(i)      := robIo.retireRobPtr(i)

    lsqIo.allocFire     := dpFire
    lsqIo.robHead       := robIo.headPtr
    lsqIo.retireTrap    := robIo.retireTrap
    lsqIo.fenceWait     := robIo.hasBarrier | amoBusy
    lsqIo.barrierRobPtr := robIo.hasBarrier.?(robIo.barrierRobPtr, robIo.headPtr)
    lsqIo.branchSquash  := branchSquash
    lsqIo.squashRobPtr  := squashRobPtr
    lsqIo.trapFlush     := coreFlush

  // Alternate by rank among eligible lanes. Each adjacent pair contributes at most one entry per queue.
  private def wireLsuPair(
    iq0: Interface[DitDahA3IssueQueueIO],
    iq1: Interface[DitDahA3IssueQueueIO],
    lanes: Seq[Referable[Bool]],
    payloads: Seq[Referable[IqEntryPayload]],
    dpFire: Referable[Bool],
    coreFlush: Referable[Bool],
    addrOnly: Boolean,
    src2Bits: Int
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope): Unit =
    val lsuSteer = RegInit(false.B)
    val anyLsu = orTreeBool(lanes)
    when(coreFlush) {
      lsuSteer := false.B
    }.otherwise {
      when(dpFire & anyLsu) { lsuSteer := !lsuSteer }
    }
    val lsuPrefer1 = (iq0.occCount > iq1.occCount) | ((iq0.occCount === iq1.occCount) & lsuSteer)
    val odd2 = lanes(0) =/= lanes(1)
    val rankOdd = Seq[Referable[Bool]](false.B, lanes(0), odd2, odd2 =/= lanes(2))
    val go1 = rankOdd.map(odd => lsuPrefer1 =/= odd)
    for (iq, side) <- Seq(iq0, iq1).zipWithIndex do
      val routed = lanes.indices.map(i => lanes(i) & (if side == 1 then go1(i) else !go1(i)))
      for port <- 0 until 2 do
        val i = port * 2
        iq.enqValid(port) := routed(i) | routed(i + 1)
        iq.enqBits(port)  :<= routed(i).?(payloads(i), payloads(i + 1))
        if addrOnly then
          iq.enqBits(port).prs2     := 0.U(src2Bits)
          iq.enqBits(port).isFpSrc2 := false.B
          iq.enqBits(port).rdy2     := true.B
      iq.enqFire := dpFire

  private def wireBranchPair(
    iq0: Interface[DitDahA3IssueQueueIO], iq1: Interface[DitDahA3IssueQueueIO],
    dpValid: Referable[Bool], dp: Reg[RnDpGroup], dpFire: Referable[Bool],
    payloads: Seq[Referable[IqEntryPayload]]
  )(using Arena, Context, Block, InstanceContext): Unit =
    def select(lane: Referable[UInt]): Referable[IqEntryPayload] =
      val hi = lane.asBits.bit(1)
      val lo = lane.asBits.bit(0)
      hi.?(lo.?(payloads(3), payloads(2)), lo.?(payloads(1), payloads(0)))

    val first  = select(dp.br0Lane)
    val second = select(dp.br1Lane)
    // Split pairs unless both require the link port. Preserve program order on a double enqueue.
    val prefer1   = iq0.occCount > iq1.occCount
    val firstTo1  = !first.writesRd & (prefer1 | (dp.hasBranch1 & second.writesRd))
    val secondTo1 = !second.writesRd & !firstTo1
    val valid0 = dpValid & dp.hasBranch0
    val valid1 = dpValid & dp.hasBranch1
    iq0.enqValid(0) := valid0 & !firstTo1
    iq0.enqValid(1) := valid1 & !secondTo1
    iq1.enqValid(0) := valid0 & firstTo1
    iq1.enqValid(1) := valid1 & secondTo1
    for iq <- Seq(iq0, iq1) do
      iq.enqBits(0) :<= first
      iq.enqBits(1) :<= second
      iq.enqFire    := dpFire

  def wireIssueQueues(
    parameter: DitDahA3Parameter,
    dpValid: Referable[Bool],
    dp: Reg[RnDpGroup],
    dpFire: Referable[Bool],
    aluProducers: Seq[(Referable[Bool], Referable[UInt])],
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
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope): Unit =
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
      (preg === 0.U(pb)) | orTreeBool((1 until physN).map(p => (preg === p.U(pb)) & prfReadyMask(p))) |
        orTreeBool(aluProducers.map { case (valid, pdst) => valid & (pdst === preg) })

    def fpPrfReady(preg: Referable[UInt]): Referable[Bool] =
      orTreeBool((0 until fpPhysN).map(p => (preg === p.U(fpb)) & fpPrfReadyMask(p)))

    val intReady1 = Seq.tabulate(4) { lane =>
      val u = dp.uops(lane)
      !u.usesRs1 | (!u.intRaw1 & prfReady(u.prs1))
    }
    val fpReady2 = Seq.tabulate(4) { lane =>
      val u = dp.uops(lane)
      !u.usesFrs2 | (!u.fpRaw2 & fpPrfReady(u.fprs2))
    }
    val intPayloads = Seq.tabulate(4) { lane =>
      val u    = dp.uops(lane)
      val isSecondBr = dp.hasBranch1 & (dp.br1Lane === lane.U(2))
      val fpS2 = u.isStore & u.isFpMem
      val r2   = fpS2.?(fpReady2(lane), !u.usesRs2 | (!u.intRaw2 & prfReady(u.prs2)))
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
      p.predTarget   := isSecondBr.?(dp.predTarget1, dp.predTarget0)
      p.ckptId       := isSecondBr.?(dp.ckptId1, dp.ckptId0)
      p.ftqPtr       := u.ftqPtr
      p.isStore      := u.isStore
      p.isFpSrc2     := fpS2
      p.memSize      := u.memSize
      p.memUnsigned  := u.memUnsigned
      p.lsuIdx       := u.isStore.?(
        zeroExt(lsqIo.allocSqIdx(lane), sqIdxB, lsuIdxB),
        zeroExt(lsqIo.allocLqIdx(lane), lqIdxB, lsuIdxB)
      )
      p.prs1     := u.prs1
      p.prs2     := fpS2.?(zeroExt(u.fprs2, fpb, pdstB), zeroExt(u.prs2, pb, pdstB))
      p.rdy1     := intReady1(lane)
      p.rdy2     := r2
      p.pdst     := u.pdst.asBits.bits(pb - 1, 0).asUInt
      p.writesRd := u.writesRd
      p.imm      := dispatchImm(u)
      p
    }

    val fpPayloads = Seq.tabulate(4) { lane =>
      val u     = dp.uops(lane)
      val intS1 = u.fpUsesIntRs1
      val r1    = intS1.?(intReady1(lane), !u.usesFrs1 | (!u.fpRaw1 & fpPrfReady(u.fprs1)))
      val r3    = !u.usesFrs3 | (!u.fpRaw3 & fpPrfReady(u.fprs3))
      val p     = Wire(new FpIqEntryPayload(pb, fpb, rpb))
      p.robPtr     := robIo.allocPtrs(lane)
      p.insn       := u.execInsn
      p.rm         := u.fpRm
      p.usesIntRs1 := intS1
      p.prs1       := intS1.?(zeroExt(u.prs1, pb, pdstB), zeroExt(u.fprs1, fpb, pdstB))
      p.prs2       := u.fprs2
      p.prs3       := u.fprs3
      p.rdy1       := r1
      p.rdy2       := fpReady2(lane)
      p.rdy3       := r3
      p.pdst       := u.pdst.asBits.bits(pdstB - 1, 0).asUInt
      p.writesRd   := u.writesRd
      p.writesFrd  := u.writesFrd
      p
    }

    val isAluLane = Seq.tabulate(4)(i => dpValid & dp.uops(i).valid & (dp.uops(i).execUnit === DitDahA3Op.UnitAlu.U(3)))
    val isLsuLane = Seq.tabulate(4)(i => dpValid & dp.uops(i).valid & (dp.uops(i).execUnit === DitDahA3Op.UnitLsu.U(3)))
    val isMduLane = Seq.tabulate(4)(i => dpValid & dp.uops(i).valid & (dp.uops(i).execUnit === DitDahA3Op.UnitMdu.U(3)))
    val isFpLane  = Seq.tabulate(4)(i => dpValid & dp.uops(i).valid & (dp.uops(i).execUnit === DitDahA3Op.UnitFp.U(3)))

    val Seq(iq0Io, iq1Io, iq2Io, brIq0Io, brIq1Io, lsuIq0Io, lsuIq1Io, mduIqIo, stdIq0Io, stdIq1Io) = iqs
    val Seq(fpIq0Io, fpIq1Io) = fpIqs

    // Balanced round-robin ALU steering across 3 ALU issue queues (up to 4 ALU ops/cycle).
    val aluSteer = RegInit(0.U(2))
    val anyAlu   = isAluLane(0) | isAluLane(1) | isAluLane(2) | isAluLane(3)
    when(dpFire & anyAlu) {
      aluSteer := (aluSteer === 2.U(2)).?(0.U(2), (aluSteer + 1.U(2)).asBits.bits(1, 0).asUInt)
    }
    val steer0 = aluSteer === 0.U(2)
    val steer1 = aluSteer === 1.U(2)
    val steer2 = aluSteer === 2.U(2)
    iq0Io.enqValid(0) := steer0.?(isAluLane(0), steer1.?(isAluLane(2), isAluLane(1)))
    iq0Io.enqBits(0)  :<= steer0.?(intPayloads(0), steer1.?(intPayloads(2), intPayloads(1)))
    iq0Io.enqValid(1) := steer0 & isAluLane(3)
    iq0Io.enqBits(1)  :<= intPayloads(3)
    iq0Io.enqFire     := dpFire

    iq1Io.enqValid(0) := steer0.?(isAluLane(1), steer1.?(isAluLane(0), isAluLane(2)))
    iq1Io.enqBits(0)  :<= steer0.?(intPayloads(1), steer1.?(intPayloads(0), intPayloads(2)))
    iq1Io.enqValid(1) := steer1 & isAluLane(3)
    iq1Io.enqBits(1)  :<= intPayloads(3)
    iq1Io.enqFire     := dpFire

    iq2Io.enqValid(0) := steer0.?(isAluLane(2), steer1.?(isAluLane(1), isAluLane(0)))
    iq2Io.enqBits(0)  :<= steer0.?(intPayloads(2), steer1.?(intPayloads(1), intPayloads(0)))
    iq2Io.enqValid(1) := steer2 & isAluLane(3)
    iq2Io.enqBits(1)  :<= intPayloads(3)
    iq2Io.enqFire     := dpFire

    val isStdLane = isLsuLane.indices.map(i => isLsuLane(i) & dp.uops(i).isStore)
    wireLsuPair(lsuIq0Io, lsuIq1Io, isLsuLane, intPayloads, dpFire, coreFlush, addrOnly = true, src2Bits = pdstB)
    wireLsuPair(stdIq0Io, stdIq1Io, isStdLane, intPayloads, dpFire, coreFlush, addrOnly = false, src2Bits = pdstB)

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
    mduIqIo.enqFire     := dpFire

    wireBranchPair(brIq0Io, brIq1Io, dpValid, dp, dpFire, intPayloads)

    fpIq0Io.enqValid(0) := isFpLane(0); fpIq0Io.enqValid(1) := isFpLane(2)
    fpIq0Io.enqBits(0)  :<= fpPayloads(0); fpIq0Io.enqBits(1) :<= fpPayloads(2); fpIq0Io.enqFire := dpFire
    fpIq1Io.enqValid(0) := isFpLane(1); fpIq1Io.enqValid(1) := isFpLane(3)
    fpIq1Io.enqBits(0)  :<= fpPayloads(1); fpIq1Io.enqBits(1) :<= fpPayloads(3); fpIq1Io.enqFire := dpFire

    val earlyIqs = Seq(iq0Io, iq1Io, iq2Io, brIq0Io, brIq1Io, lsuIq0Io, lsuIq1Io, stdIq0Io, stdIq1Io)
    for (wake, port) <- Seq(lsqIo.earlyLdWake0, lsqIo.earlyLdWake1).zipWithIndex do
      for iq <- earlyIqs do iq.earlyLdWake(port) :<= wake
      mduIqIo.earlyLdWake(port).valid := false.B
      mduIqIo.earlyLdWake(port).pdst  := 0.U(pb)

    for iq <- iqs do
      iq.inOrderOnly  := false.B
      iq.flush        := coreFlush
      iq.branchSquash := branchSquash
      iq.robHead      := robIo.headPtr
      iq.squashRobPtr := squashRobPtr
      for c <- 0 until 7 do
        iq.cdb(c).valid := intCdbValids(c)
        iq.cdb(c).pdst  := intCdbPdsts(c)
      for c <- 0 until 4 do
        iq.fpCdb(c).valid := fpCdbValids(c)
        iq.fpCdb(c).pdst  := fpCdbPdsts(c)

    for fiq <- fpIqs do
      fiq.flush        := coreFlush
      fiq.branchSquash := branchSquash
      fiq.robHead      := robIo.headPtr
      fiq.squashRobPtr := squashRobPtr
      for c <- 0 until 7 do
        fiq.intCdb(c).valid := intCdbValids(c)
        fiq.intCdb(c).pdst  := intCdbPdsts(c)
      for c <- 0 until 4 do
        fiq.fpCdb(c).valid := fpCdbValids(c)
        fiq.fpCdb(c).pdst  := fpCdbPdsts(c)

  def wireDvProbe(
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

  def wireRegisterRead(
    parameter: DitDahA3Parameter,
    iqs: Seq[Interface[DitDahA3IssueQueueIO]],
    fpIqs: Seq[Interface[DitDahA3FpIssueQueueIO]],
    prfIo: Interface[DitDahA3PrfIO],
    fpPrfIo: Interface[DitDahA3FpPrfIO],
    robIo: Interface[DitDahA3RobIO],
    lsqIo: Interface[DitDahA3LsqIO],
    mduIo: Interface[DitDahA3MulDivIO],
    fpus: Seq[Interface[DitDahA3FpuIO]],
    exValids: Seq[Reg[Bool]],
    ex: Seq[Reg[ExPipeReg]],
    sysWinsWb4: Referable[Bool],
    fpuWinsInt: Seq[Referable[Bool]],
    agu0Hold: Referable[Bool], agu1Hold: Referable[Bool],
    amoWantPrf: Referable[Bool], amoPrepValid: Referable[Bool], amoMmuValid: Referable[Bool],
    sysWantPrf: Referable[Bool], vec: Referable[VecSubOut],
    coreFlush: Referable[Bool], branchSquash: Referable[Bool], squashRobPtr: Referable[UInt],
    intPrfWrValids: Seq[Referable[Bool]], intCdbPdsts: Seq[Referable[UInt]], intWbDatas: Seq[Referable[UInt]],
    fpCdbValids: Seq[Referable[Bool]], fpCdbPdsts: Seq[Referable[UInt]], fpWbDatas: Seq[Referable[UInt]]
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope): Seq[(Referable[Bool], Referable[UInt])] =
    val pb  = parameter.physRegBits
    val fpb = parameter.fpPhysRegBits
    val rpb = parameter.robPtrBits
    val head = robIo.headPtr
    val squashAge = (squashRobPtr - head).asBits.bits(rpb - 1, 0).asUInt

    // A kill takes precedence over a hold. Older RF occupants can drain during a redirect.
    def rfLive(valid: Reg[Bool], ptr: Referable[UInt], hold: Referable[Bool], take: Referable[Bool]): Referable[Bool] =
      val age = (ptr - head).asBits.bits(rpb - 1, 0).asUInt
      val kill = coreFlush | (branchSquash & (age > squashAge))
      val live = valid & !kill
      valid := take | (live & hold)
      live

    def intSlot(iq: Interface[DitDahA3IssueQueueIO], kind: String, hold: Referable[Bool]): (Referable[IqEntryPayload], Referable[Bool]) =
      val valid = RegInit(false.B)
      val bits  = Reg(new SlimIqPayload(parameter, kind))
      iq.issue.ready := !valid | !hold
      val take = iq.issue.valid & iq.issue.ready
      val live = rfLive(valid, bits.robPtr, hold, take)
      val next = DitDahA3IssueQueueImpl.packPayload(parameter, kind, iq.issue.bits, true.B, true.B)
      when(take) { bits :<= next }
      (DitDahA3IssueQueueImpl.unpackPayload(parameter, kind, bits), live)

    val (rfBru0, rfBru0Live) = intSlot(iqs(3), "br", false.B)
    val (rfBru1, rfBru1Live) = intSlot(iqs(4), "br", false.B)

    def fpSlot(i: Int): (Reg[FpIqEntryPayload], Referable[Bool], Referable[Bool]) =
      val valid   = RegInit(false.B)
      val bits    = Reg(new FpIqEntryPayload(pb, fpb, rpb))
      val issue   = fpIqs(i).issue
      val blocked = rfBru1Live & bits.usesIntRs1
      val hold    = !fpus(i).req.ready | blocked
      issue.ready := !valid | !hold
      val take = issue.valid & issue.ready
      val live = rfLive(valid, bits.robPtr, hold, take)
      when(take) { bits :<= issue.bits }
      (bits, live & !blocked, live & bits.usesIntRs1)

    val (rfFpu0, fpu0Live, rfFpu0NeedInt) = fpSlot(0)
    val (rfFpu1, fpu1Live, rfFpu1NeedInt) = fpSlot(1)
    val mduBlocked = rfBru1Live | rfFpu0NeedInt | rfFpu1NeedInt
    val rfAgu0Hold = agu0Hold | amoWantPrf | amoPrepValid | amoMmuValid | vec.xlatWait | vec.xlatWant
    val rfStd1Hold = sysWantPrf | amoWantPrf | vec.wantPrf
    val rfAgu1Hold = agu1Hold | rfStd1Hold
    val (rfAlu0, alu0Live) = intSlot(iqs(0), "alu", false.B)
    val (rfAlu1, alu1Live) = intSlot(iqs(1), "alu", false.B)
    val (rfAlu2, alu2Live) = intSlot(iqs(2), "alu", false.B)
    val (rfAgu0, agu0Live) = intSlot(iqs(5), "lsu", rfAgu0Hold)
    val (rfAgu1, agu1Live) = intSlot(iqs(6), "lsu", rfAgu1Hold)
    val (rfMdu,  mduLive)  = intSlot(iqs(7), "mdu", !mduIo.req.ready | mduBlocked)
    val (rfStd0, std0Live) = intSlot(iqs(8), "std", false.B)
    val (rfStd1, std1Live) = intSlot(iqs(9), "std", rfStd1Hold)
    val stdRf = Seq(rfStd0, rfStd1)
    val intRf = Seq(rfAlu0, rfAlu1, rfAlu2, rfBru0, rfBru1, rfAgu0, rfAgu1, rfMdu)
    val fpRf  = Seq[Referable[FpIqEntryPayload]](rfFpu0, rfFpu1)
    wirePrfPorts(
      parameter, prfIo, fpPrfIo, intRf, stdRf, fpRf, robIo, sysWantPrf, amoWantPrf,
      vec.wantPrf, vec.physRs1, vec.physRs2, vec.physFrs1, rfBru1Live, rfFpu0NeedInt, rfFpu1NeedInt
    )

    // Stalled slots retain tags and re-read the PRF after any intervening writeback.
    def intRead(tag: Referable[UInt], port: Int): Referable[UInt] =
      bypassInt(tag.asBits.bits(pb - 1, 0).asUInt, pb, prfIo.readData(port), intPrfWrValids, intCdbPdsts, intWbDatas)
    def fpRead(tag: Referable[UInt], port: Int): Referable[UInt] =
      bypassFp(tag.asBits.bits(fpb - 1, 0).asUInt, fpPrfIo.readData(port), fpCdbValids, fpCdbPdsts, fpWbDatas)

    val simpleLive = Seq(alu0Live, alu1Live, alu2Live, rfBru0Live)
    for i <- 0 until 4 do
      val rf = intRf(i)
      latchEx(exValids(i), ex(i), rf, simpleLive(i), intRead(rf.prs1, 2 * i), intRead(rf.prs2, 2 * i + 1))

    // The port owner selects both the array address and the bypass tag.
    val sharedData = Seq.tabulate(2)(i => intRead(prfIo.readAddr(12 + i), 12 + i))
    latchEx(exValids(4), ex(4), rfBru1, rfBru1Live, sharedData(0), sharedData(1))

    val aguAdvance = Seq(agu0Live & !rfAgu0Hold, agu1Live & !rfAgu1Hold)
    val aguHold    = Seq(agu0Hold, agu1Hold)
    val stdAdvance = Seq(std0Live, std1Live & !rfStd1Hold)
    val fpLive     = Seq(fpu0Live, fpu1Live)
    for i <- 0 until 2 do
      val agu = intRf(5 + i)
      latchEx(exValids(5 + i), ex(5 + i), agu, aguAdvance(i), intRead(agu.prs1, 8 + 2 * i), 0.U(64), Some(aguHold(i)))

      val std = stdRf(i)
      val data = std.isFpSrc2.?(fpRead(std.prs2, 6 + i), intRead(std.prs2, 9 + 2 * i))
      latchStoreData(lsqIo.stData(i), parameter.sqIdxBits, stdAdvance(i), std.lsuIdx, data)

      val fp = fpRf(i)
      wireFpuPipe(
        fp, fpLive(i), fpus(i), sharedData(i),
        fpRead(fp.prs1, 3 * i), fpRead(fp.prs2, 3 * i + 1), fpRead(fp.prs3, 3 * i + 2),
        head, coreFlush, branchSquash, squashRobPtr, !fpus(i).resp.bits.writesRd | fpuWinsInt(i)
      )

    mduIo.req.valid          := mduLive & !mduBlocked
    mduIo.req.bits.funct3    := rfMdu.brOp
    mduIo.req.bits.isWord    := rfMdu.isWord
    mduIo.req.bits.op1       := sharedData(0)
    mduIo.req.bits.op2       := sharedData(1)
    mduIo.req.bits.robPtr    := rfMdu.robPtr
    mduIo.req.bits.pdst      := rfMdu.pdst
    mduIo.req.bits.writesRd  := rfMdu.writesRd
    mduIo.resp.ready         := !sysWinsWb4
    mduIo.flush              := coreFlush
    mduIo.branchSquash       := branchSquash
    mduIo.robHead            := head
    mduIo.squashRobPtr       := squashRobPtr

    (0 until 3).map(i => (simpleLive(i) & intRf(i).writesRd, intRf(i).pdst))

  private def latchStoreData(
    port: Ref[LsqStDataIn],
    sqIdxBits: Int,
    fire: Referable[Bool],
    idx: Referable[UInt],
    data: Referable[UInt]
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope): Unit =
    val exStdValid = RegInit(false.B)
    val exStdIdx   = Reg(UInt(sqIdxBits))
    val exStdData  = Reg(UInt(64))
    exStdValid := fire
    when(fire) {
      exStdIdx  := idx.asBits.bits(sqIdxBits - 1, 0).asUInt
      exStdData := data
    }
    port.valid := exStdValid
    port.qIdx  := exStdIdx
    port.data  := exStdData

  private def wirePrfPorts(
    parameter: DitDahA3Parameter,
    prfIo: Interface[DitDahA3PrfIO],
    fpPrfIo: Interface[DitDahA3FpPrfIO],
    intRf: Seq[Referable[IqEntryPayload]],
    stdRf: Seq[Referable[IqEntryPayload]],
    fpRf: Seq[Referable[FpIqEntryPayload]],
    robIo: Interface[DitDahA3RobIO],
    sysWantPrf: Referable[Bool],
    amoWantPrf: Referable[Bool],
    vecWantPrf: Referable[Bool],
    vecPhysRs1: Referable[UInt],
    vecPhysRs2: Referable[UInt],
    vecPhysFrs1: Referable[UInt],
    rfBru1Live: Referable[Bool],
    fpu0NeedInt: Referable[Bool],
    fpu1NeedInt: Referable[Bool]
  )(using Arena, Context, Block, InstanceContext): Unit =
    val pb  = parameter.physRegBits
    val fpb = parameter.fpPhysRegBits
    val rfBru1 = intRf(4)
    val rfAgu1 = intRf(6)
    val rfMdu  = intRf(7)
    val rfFpu0 = fpRf(0)
    val rfFpu1 = fpRf(1)
    for i <- 0 until 4 do
      prfIo.readAddr(2 * i)     := intRf(i).prs1
      prfIo.readAddr(2 * i + 1) := intRf(i).prs2.asBits.bits(pb - 1, 0).asUInt
    prfIo.readAddr(8)  := intRf(5).prs1
    prfIo.readAddr(9)  := stdRf(0).prs2.asBits.bits(pb - 1, 0).asUInt
    prfIo.readAddr(10) := sysWantPrf.?(robIo.headSys.prs1, amoWantPrf.?(robIo.headLsu.prs1, vecWantPrf.?(vecPhysRs1, rfAgu1.prs1)))
    prfIo.readAddr(11) := sysWantPrf.?(robIo.headSys.prs2, amoWantPrf.?(robIo.headLsu.prs2, vecWantPrf.?(vecPhysRs2, stdRf(1).prs2.asBits.bits(pb - 1, 0).asUInt)))
    val sharedRs1 = fpu0NeedInt.?(rfFpu0.prs1.asBits.bits(pb - 1, 0).asUInt, rfMdu.prs1)
    val sharedRs2 = fpu1NeedInt.?(rfFpu1.prs1.asBits.bits(pb - 1, 0).asUInt, rfMdu.prs2.asBits.bits(pb - 1, 0).asUInt)
    prfIo.readAddr(12) := rfBru1Live.?(rfBru1.prs1, sharedRs1)
    prfIo.readAddr(13) := rfBru1Live.?(rfBru1.prs2.asBits.bits(pb - 1, 0).asUInt, sharedRs2)

    fpPrfIo.readAddr(0) := rfFpu0.prs1.asBits.bits(fpb - 1, 0).asUInt
    fpPrfIo.readAddr(1) := rfFpu0.prs2
    fpPrfIo.readAddr(2) := rfFpu0.prs3
    fpPrfIo.readAddr(3) := rfFpu1.prs1.asBits.bits(fpb - 1, 0).asUInt
    fpPrfIo.readAddr(4) := rfFpu1.prs2
    fpPrfIo.readAddr(5) := rfFpu1.prs3
    fpPrfIo.readAddr(6) := stdRf(0).prs2.asBits.bits(fpb - 1, 0).asUInt
    fpPrfIo.readAddr(7) := vecWantPrf.?(vecPhysFrs1, stdRf(1).prs2.asBits.bits(fpb - 1, 0).asUInt)

  def wirePrfWrites(
    prfIo: Interface[DitDahA3PrfIO],
    fpPrfIo: Interface[DitDahA3FpPrfIO],
    renIo: Interface[DitDahA3RenameIO],
    fpRenIo: Interface[DitDahA3FpRenameIO],
    fbUops: Ref[Vec[DecodedUop]],
    rnFire: Referable[Bool],
    branchSquash: Referable[Bool],
    coreFlush: Referable[Bool],
    intPrfWrValids: Seq[Referable[Bool]],
    intCdbPdsts: Seq[Referable[UInt]],
    intWbDatas: Seq[Referable[UInt]],
    fpCdbValids: Seq[Referable[Bool]],
    fpCdbPdsts: Seq[Referable[UInt]],
    fpWbDatas: Seq[Referable[UInt]]
  )(using Arena, Context, Block, InstanceContext): Unit =
    for w <- 0 until 7 do
      prfIo.write(w).valid := intPrfWrValids(w)
      prfIo.write(w).pdst  := intCdbPdsts(w)
      prfIo.write(w).data  := intWbDatas(w)
    for w <- 0 until 4 do
      fpPrfIo.write(w).valid := fpCdbValids(w)
      fpPrfIo.write(w).pdst  := fpCdbPdsts(w)
      fpPrfIo.write(w).data  := fpWbDatas(w)

    for i <- 0 until 4 do
      prfIo.allocValid(i)   := rnFire & fbUops(i).valid & fbUops(i).writesRd
      prfIo.allocPdst(i)    := renIo.dispOut(i).pdst
      fpPrfIo.allocValid(i) := rnFire & fbUops(i).valid & fbUops(i).writesFrd
      fpPrfIo.allocPdst(i)  := fpRenIo.dispOut(i).pdst

    prfIo.freeReadyMask   :<= renIo.restoredFreeMask
    prfIo.restoreReady    := branchSquash
    prfIo.flushAll        := coreFlush
    fpPrfIo.freeReadyMask :<= fpRenIo.restoredFreeMask
    fpPrfIo.restoreReady  := branchSquash
    fpPrfIo.flushAll      := coreFlush

  private def latchEx(
    validReg: Reg[Bool],
    pipeReg: Reg[ExPipeReg],
    rf: Referable[IqEntryPayload],
    fire: Referable[Bool],
    r1: Referable[UInt],
    r2: Referable[UInt],
    hold: Option[Referable[Bool]] = None
  )(using Arena, Context, Block, InstanceContext): Unit =
    val doHold = hold.getOrElse(false.B)
    when(!doHold) {
      validReg := fire
      when(fire) {
        pipeReg.valid        := true.B
        pipeReg.robPtr       := rf.robPtr
        pipeReg.pc           := rf.pc
        pipeReg.insn         := rf.insn
        pipeReg.insnLen2     := rf.insnLen2
        pipeReg.aluOp        := rf.aluOp
        pipeReg.isBitManip   := rf.isBitManip
        pipeReg.isWord       := rf.isWord
        pipeReg.useImm       := rf.useImm
        pipeReg.brOp         := rf.brOp
        pipeReg.isCondBranch := rf.isCondBranch
        pipeReg.isCall       := rf.isCall
        pipeReg.isRet        := rf.isRet
        pipeReg.predTaken    := rf.predTaken
        pipeReg.predTarget   := rf.predTarget
        pipeReg.ckptId       := rf.ckptId
        pipeReg.ftqPtr       := rf.ftqPtr
        pipeReg.isStore      := rf.isStore
        pipeReg.memSize      := rf.memSize
        pipeReg.lsuIdx       := rf.lsuIdx
        pipeReg.pdst         := rf.pdst
        pipeReg.writesRd     := rf.writesRd
        pipeReg.op1          := r1
        pipeReg.op2          := r2
        pipeReg.imm          := rf.imm
      }
    }

  private def wireFpuPipe(
    rf: Referable[FpIqEntryPayload],
    live: Referable[Bool],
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
    fpuIo.req.valid               := live
    fpuIo.req.bits.instruction    := rf.insn
    fpuIo.req.bits.a              := rf.usesIntRs1.?(intData, fpA)
    fpuIo.req.bits.b              := fpB
    fpuIo.req.bits.c              := fpC
    fpuIo.req.bits.roundingMode   := rf.rm
    fpuIo.req.bits.robPtr         := rf.robPtr
    fpuIo.req.bits.pdst           := rf.pdst
    fpuIo.req.bits.writesRd       := rf.writesRd
    fpuIo.req.bits.writesFrd      := rf.writesFrd
    fpuIo.resp.ready              := respReady
    fpuIo.flush                   := coreFlush
    fpuIo.branchSquash            := branchSquash
    fpuIo.robHead                 := robHead
    fpuIo.squashRobPtr            := squashRobPtr

@generator
object DitDahA3Module extends Generator[DitDahA3Parameter, DitDahA3Layers, DitDahA3Interface, DitDahA3Probe]:
  import DitDahA3CoreWiring.*

  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3"

  private def wireFrontendControl(
    feIo: Interface[DitDahA3FrontendIO],
    robIo: Interface[DitDahA3RobIO],
    csrIo: Interface[DitDahA3CsrIO],
    br: BranchResolution,
    rnFire: Referable[Bool],
    nonSpecReady: Referable[Bool],
    rnmiTake: Referable[Bool],
    rnmiTargetPc: Referable[UInt],
    debugResume: Referable[Bool],
    debugResumePc: Referable[UInt],
    debugPauseFetch: Referable[Bool]
  )(using Arena, Context, Block, InstanceContext): Unit =
    feIo.trapFlush        := robIo.trapFlush
    feIo.trapTargetPc     := rnmiTake.?(rnmiTargetPc, csrIo.trapTargetPc)
    feIo.sysFlush         := robIo.sysFlush | debugResume
    feIo.sysNextPc        := debugResume.?(debugResumePc, robIo.sysNextPc)
    feIo.icacheInvalidate := robIo.sysFlush & robIo.headIsFenceI
    feIo.debugHalt.foreach(_ := debugPauseFetch)
    feIo.replayFlush    := robIo.replayFlush
    feIo.replayPc       := robIo.replayPc
    feIo.branchSquash   := br.branchSquash
    feIo.redirectPc     := br.redirectPc
    for (bru, i) <- Seq(br.bru0, br.bru1).zipWithIndex do
      val res = feIo.bruRes(i)
      feIo.bruFtqPtr(i) := bru.ex.ftqPtr
      res.valid    := bru.survives & !bru.result.trap
      res.pc       := bru.ex.pc
      res.taken    := bru.result.taken
      res.target   := bru.result.targetPc
      res.isCond   := bru.ex.isCondBranch
      res.isCall   := bru.ex.isCall
      res.isRet    := bru.ex.isRet
      res.insnLen2 := bru.ex.insnLen2
      res.mispred  := bru.result.mispredicted
    feIo.ftqCommitValid := (0 until 4).map[Referable[Bool]](i => robIo.retire(i).valid & robIo.retire(i).ftqEnd).reduce(_ | _)
    feIo.dispFire        := rnFire
    feIo.nonSpecReady    := nonSpecReady
    feIo.privilege       := csrIo.privilege
    feIo.virtualMode     := csrIo.virtualMode
    feIo.hstatusHu       := csrIo.hstatusHu
    feIo.cboInvalLegal   := csrIo.cboInvalLegal
    feIo.cboInvalVirtual := csrIo.cboInvalVirtual
    feIo.cboCleanLegal   := csrIo.cboCleanLegal
    feIo.cboCleanVirtual := csrIo.cboCleanVirtual
    feIo.cboZeroLegal    := csrIo.cboZeroLegal
    feIo.cboZeroVirtual  := csrIo.cboZeroVirtual
    feIo.fpEnabled       := csrIo.fpEnabled
    feIo.csrFrm         := csrIo.frm
    feIo.pmpState.foreach(_ :<= csrIo.pmp.get)

  private def wireRobWritebacks(
    parameter: DitDahA3Parameter,
    robIo: Interface[DitDahA3RobIO],
    exAlu0: Reg[ExPipeReg], alu0Fire: Referable[Bool], alu0Val: Referable[UInt],
    exAlu1: Reg[ExPipeReg], alu1Fire: Referable[Bool], alu1Val: Referable[UInt],
    exAlu2: Reg[ExPipeReg], alu2Fire: Referable[Bool], alu2Val: Referable[UInt],
    br: BranchResolution,
    lsqIo: Interface[DitDahA3LsqIO], amoIo: Interface[DitDahA3AtomicIO],
    sysWinsWb4: Referable[Bool], sysExecOut: Referable[SysExecOut],
    mduWinsWb4: Referable[Bool], mduIo: Interface[DitDahA3MulDivIO],
    vecWinsWb4: Referable[Bool], vecRobPtr: Referable[UInt],
    vecScalarValid: Referable[Bool], vecScalarVal: Referable[UInt], vecFflags: Referable[UInt],
    vecFault: Referable[Bool], vecCause: Referable[UInt], vecTval: Referable[UInt], vecGaddr: Referable[UInt],
    vecImplicit: Referable[Bool],
    fpu0WbFire: Referable[Bool], fpu0Io: Interface[DitDahA3FpuIO],
    fpu1WbFire: Referable[Bool], fpu1Io: Interface[DitDahA3FpuIO]
  )(using Arena, Context, Block, InstanceContext): Unit =
    val rpb = parameter.robPtrBits
    for w <- 0 until DitDahA3Rob.WbPorts do
      robIo.wb(w).valid := false.B; robIo.wb(w).robPtr := 0.U(rpb); robIo.wb(w).value := 0.U(64)
      robIo.wb(w).fflags := 0.U(5)
      robIo.wb(w).hasNextPc := false.B; robIo.wb(w).nextPc := 0.U(64)
      robIo.wb(w).trap := false.B; robIo.wb(w).trapCause := 0.U(6); robIo.wb(w).trapTval := 0.U(64)
      robIo.wb(w).trapGaddr := 0.U(64); robIo.wb(w).trapImplicit := false.B
      robIo.wb(w).memValid := false.B; robIo.wb(w).memWrite := false.B
      robIo.wb(w).memAddr := 0.U(64); robIo.wb(w).memMask := 0.U(8); robIo.wb(w).memData := 0.U(64)

    val lsu0V     = lsqIo.wb.valid | amoIo.wb.valid
    val lsu0WrAny = lsqIo.wb.valid.?(lsqIo.wb.writesRd | lsqIo.wb.writesFrd, amoIo.wb.writesRd)
    val lsu1WrAny = lsqIo.wb1.writesRd | lsqIo.wb1.writesFrd
    robIo.wb(0).valid := alu0Fire; robIo.wb(0).robPtr := exAlu0.robPtr; robIo.wb(0).value := exAlu0.writesRd.?(alu0Val, 0.U(64))
    robIo.wb(1).valid := alu1Fire; robIo.wb(1).robPtr := exAlu1.robPtr; robIo.wb(1).value := exAlu1.writesRd.?(alu1Val, 0.U(64))
    robIo.wb(2).valid := alu2Fire; robIo.wb(2).robPtr := exAlu2.robPtr; robIo.wb(2).value := exAlu2.writesRd.?(alu2Val, 0.U(64))
    for (bru, port) <- Seq((br.bru0, 3), (br.bru1, 9)) do
      val wb = robIo.wb(port)
      wb.valid     := bru.survives
      wb.robPtr    := bru.ex.robPtr
      wb.hasNextPc := true.B
      wb.nextPc    := bru.result.nextPc
      wb.trap      := bru.result.trap
      wb.trapCause := (0.B(2) ## bru.result.trapCause.asBits).asUInt
      wb.trapTval  := bru.result.trapTval
    robIo.wb(3).value := br.bru0.ex.writesRd.?(br.bru0.result.value, 0.U(64))
    robIo.wb(4).valid        := lsu0V
    robIo.wb(4).robPtr       := lsqIo.wb.valid.?(lsqIo.wb.robPtr, amoIo.wb.robPtr)
    robIo.wb(4).value        := lsu0WrAny.?(lsqIo.wb.valid.?(lsqIo.wb.value, amoIo.wb.value), 0.U(64))
    robIo.wb(4).trap         := lsqIo.wb.valid.?(lsqIo.wb.trap, amoIo.wb.trap)
    robIo.wb(4).trapCause    := lsqIo.wb.valid.?(lsqIo.wb.trapCause, amoIo.wb.trapCause)
    robIo.wb(4).trapTval     := lsqIo.wb.valid.?(lsqIo.wb.trapTval, amoIo.wb.trapTval)
    robIo.wb(4).trapGaddr    := lsqIo.wb.valid.?(lsqIo.wb.trapGaddr, amoIo.wb.trapGaddr)
    robIo.wb(4).trapImplicit := lsqIo.wb.valid.?(lsqIo.wb.trapImplicit, amoIo.wb.trapImplicit)
    robIo.wb(4).memValid     := lsqIo.wb.valid.?(lsqIo.wb.memValid, amoIo.wb.memValid)
    robIo.wb(4).memWrite     := lsqIo.wb.valid.?(lsqIo.wb.memWrite, amoIo.wb.memWrite)
    robIo.wb(4).memAddr      := lsqIo.wb.valid.?(lsqIo.wb.memAddr, amoIo.wb.memAddr)
    robIo.wb(4).memMask      := lsqIo.wb.valid.?(lsqIo.wb.memMask, amoIo.wb.memMask)
    robIo.wb(4).memData      := lsqIo.wb.valid.?(lsqIo.wb.memData, amoIo.wb.memData)
    robIo.wb(5).valid        := lsqIo.wb1.valid
    robIo.wb(5).robPtr       := lsqIo.wb1.robPtr
    robIo.wb(5).value        := lsu1WrAny.?(lsqIo.wb1.value, 0.U(64))
    robIo.wb(5).trap         := lsqIo.wb1.trap
    robIo.wb(5).trapCause    := lsqIo.wb1.trapCause
    robIo.wb(5).trapTval     := lsqIo.wb1.trapTval
    robIo.wb(5).trapGaddr    := lsqIo.wb1.trapGaddr
    robIo.wb(5).trapImplicit := lsqIo.wb1.trapImplicit
    robIo.wb(5).memValid     := lsqIo.wb1.memValid
    robIo.wb(5).memWrite     := lsqIo.wb1.memWrite
    robIo.wb(5).memAddr      := lsqIo.wb1.memAddr
    robIo.wb(5).memMask      := lsqIo.wb1.memMask
    robIo.wb(5).memData      := lsqIo.wb1.memData
    robIo.wb(6).valid        := sysWinsWb4 | mduWinsWb4 | vecWinsWb4
    robIo.wb(6).robPtr       := sysWinsWb4.?(robIo.headSys.robPtr, mduWinsWb4.?(mduIo.resp.bits.robPtr, vecRobPtr))
    robIo.wb(6).value        := sysWinsWb4.?(sysExecOut.rdVal, mduWinsWb4.?(mduIo.resp.bits.writesRd.?(mduIo.resp.bits.value, 0.U(64)), vecScalarValid.?(vecScalarVal, 0.U(64))))
    robIo.wb(6).fflags       := vecWinsWb4.?(vecFflags, 0.U(5))
    robIo.wb(6).hasNextPc    := sysWinsWb4 & sysExecOut.hasNpc
    robIo.wb(6).nextPc       := sysExecOut.nextPc
    robIo.wb(6).trap         := (sysWinsWb4 & sysExecOut.trap) | (vecWinsWb4 & vecFault)
    robIo.wb(6).trapCause    := sysWinsWb4.?(sysExecOut.cause, vecCause)
    robIo.wb(6).trapTval     := sysWinsWb4.?(sysExecOut.tval, vecTval)
    robIo.wb(6).trapGaddr    := vecWinsWb4.?(vecGaddr, 0.U(64))
    robIo.wb(6).trapImplicit := vecWinsWb4 & vecImplicit
    robIo.wb(7).valid     := fpu0WbFire
    robIo.wb(7).robPtr    := fpu0Io.resp.bits.robPtr
    robIo.wb(7).value     := fpu0Io.resp.bits.value
    robIo.wb(7).fflags    := fpu0Io.resp.bits.flags
    robIo.wb(8).valid     := fpu1WbFire
    robIo.wb(8).robPtr    := fpu1Io.resp.bits.robPtr
    robIo.wb(8).value     := fpu1Io.resp.bits.value
    robIo.wb(8).fflags    := fpu1Io.resp.bits.flags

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
      !(robIo.headSys.valid & !robIo.headSys.isWfi) & !sysExecOut.pending & !vecAnySent & !robIo.headIsFence
    rnmiHeld.foreach { h => h := (h | io.rnmi.get) & !rnmiTake }

    val stepMaskIrq = stepPending.getOrElse(false.B) & !csrIo.dcsrStepIe.getOrElse(false.B)
    val irqTake = csrIo.interruptPending & !rnmiTake & !debugHalted & !debugHaltFlush & !stepMaskIrq &
      !robIo.empty & !robIo.headTrap & !robIo.replayFlush &
      !atomicIo.busy & !robIo.headAtomicDone & !lsqIo.headUncachedActive &
      !robIo.headSys.valid & !sysExecOut.pending & !vecAnySent & !robIo.headIsFence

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

  private def wireAtomicAndBackInv(
    parameter: DitDahA3Parameter,
    io: Interface[DitDahA3Interface],
    dcacheIo: Interface[DitDahA3DCacheIO],
    atomicIo: Interface[DitDahA3AtomicIO],
    mmuIo: Interface[DitDahA3MmuIO],
    robIo: Interface[DitDahA3RobIO],
    lsqIo: Interface[DitDahA3LsqIO],
    amoEffVa: Referable[UInt], amoMis: Referable[Bool], amoPrepOp2: Referable[UInt],
    amoStart: Referable[Bool], coreFlush: Referable[Bool], trapFlush: Referable[Bool],
    irqTake: Referable[Bool], amoMmuValidOut: Wire[Bool]
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope): Unit =
    io.backInvReq.foreach { req =>
      dcacheIo.backInvReq.get.valid := req.valid
      dcacheIo.backInvReq.get.bits  :<= req.bits
      req.ready                     := dcacheIo.backInvReq.get.ready
    }
    io.backInvResp.foreach { resp =>
      resp.valid                     := dcacheIo.backInvResp.get.valid
      resp.bits                      :<= dcacheIo.backInvResp.get.bits
      dcacheIo.backInvResp.get.ready := resp.ready
    }
    dcacheIo.amoLock.foreach(_ := atomicIo.lockLine.get)
    atomicIo.extInvValid.foreach(_ := dcacheIo.snoopInvValid.get)
    atomicIo.extInvAddr.foreach(_ := dcacheIo.snoopInvAddr.get)

    // Register MMU translation output before atomic start to cut the MMU-to-atomic path.
    val amoMmuValidReg = RegInit(false.B)
    val amoMmuPa       = RegInit(0.U(64))
    val amoMmuVa       = RegInit(0.U(64))
    val amoMmuOp2      = RegInit(0.U(64))
    val amoMmuFault    = RegInit(false.B)
    val amoMmuCause    = RegInit(0.U(6))
    val amoMmuGaddr    = RegInit(0.U(64))
    val amoMmuImplicit = RegInit(false.B)
    val amoMmuUncached = RegInit(false.B)
    val amoPa64        = zeroExt(mmuIo.mem0Resp.paddr, parameter.physicalAddressBits, 64)
    when(coreFlush | irqTake) {
      amoMmuValidReg := false.B
    }.otherwise {
      amoMmuValidReg := amoStart
      when(amoStart) {
        amoMmuPa       := amoMis.?(amoEffVa, amoPa64)
        amoMmuVa       := amoEffVa
        amoMmuOp2      := amoPrepOp2
        amoMmuFault    := !amoMis & mmuIo.mem0Resp.fault
        amoMmuCause    := mmuIo.mem0Resp.cause
        amoMmuGaddr    := mmuIo.mem0Resp.gaddr
        amoMmuImplicit := !amoMis & mmuIo.mem0Resp.implicitRead
        amoMmuUncached := !amoMis & (mmuIo.mem0Resp.pbmt =/= 0.U(2))
      }
    }
    amoMmuValidOut := amoMmuValidReg

    atomicIo.headLsu          :<= robIo.headLsu
    atomicIo.op1              := amoMmuVa
    atomicIo.paddr            := amoMmuPa
    atomicIo.op2              := amoMmuOp2
    atomicIo.pmpAllowed       := !amoMmuFault
    atomicIo.mmuFault         := amoMmuFault
    atomicIo.mmuCause         := amoMmuCause
    atomicIo.mmuGaddr         := amoMmuGaddr
    atomicIo.mmuImplicit      := amoMmuImplicit
    atomicIo.mmuUncached      := amoMmuUncached
    atomicIo.start            := amoMmuValidReg & !coreFlush & !irqTake
    atomicIo.coreFlush        := coreFlush
    atomicIo.trapFlush        := trapFlush
    atomicIo.retStoreValid    := robIo.retire(0).valid & !robIo.retire(0).trap &
      robIo.retire(0).memValid & robIo.retire(0).memWrite
    atomicIo.retStoreAddr     := robIo.retire(0).memAddr
    atomicIo.retVecStoreValid := robIo.retire(0).valid & !robIo.retire(0).trap & robIo.retire(0).vecIsStore
    atomicIo.lsqWbValid       := lsqIo.wb.valid
    atomicIo.cboFlushDone     := dcacheIo.flushDone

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
    val iq0       = DitDahA3AluIssueQueue.instantiate(parameter)
    val iq1       = DitDahA3AluIssueQueue.instantiate(parameter)
    val iq2       = DitDahA3AluIssueQueue.instantiate(parameter)
    val brIq0     = DitDahA3BrIssueQueueBank.instantiate(parameter)
    val brIq1     = DitDahA3BrIssueQueueBank.instantiate(parameter)
    val lsuIq0    = DitDahA3LsuIssueQueue.instantiate(parameter)
    val lsuIq1    = DitDahA3LsuIssueQueue.instantiate(parameter)
    val stdIq0    = DitDahA3StdIssueQueue.instantiate(parameter)
    val stdIq1    = DitDahA3StdIssueQueue.instantiate(parameter)
    val mduIq     = DitDahA3MduIssueQueue.instantiate(parameter)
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
      iq0.io.clock, iq1.io.clock, iq2.io.clock, brIq0.io.clock, brIq1.io.clock, lsuIq0.io.clock, lsuIq1.io.clock, mduIq.io.clock,
      stdIq0.io.clock, stdIq1.io.clock, fpIq0.io.clock, fpIq1.io.clock, prf.io.clock, fpPrf.io.clock,
      mdu.io.clock, fpu0.io.clock, fpu1.io.clock,
      lsq.io.clock, dcache.io.clock, atomic.io.clock, csr.io.clock, mmu.io.clock
    ) ++ vecRename.map(_.io.clock) ++ vectorTop.map(_.io.clock) ++ triggers.map(_.io.clock) do sub := io.clock
    for sub <- Seq(
      frontend.io.reset, rename.io.reset, fpRename.io.reset, rob.io.reset,
      iq0.io.reset, iq1.io.reset, iq2.io.reset, brIq0.io.reset, brIq1.io.reset, lsuIq0.io.reset, lsuIq1.io.reset, mduIq.io.reset,
      stdIq0.io.reset, stdIq1.io.reset, fpIq0.io.reset, fpIq1.io.reset, prf.io.reset, fpPrf.io.reset,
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
    mmu.io.csr.spvp          := csr.io.hstatusSpvp
    mmu.io.csr.vsSum         := csr.io.vsSum
    mmu.io.csr.vsMxr         := csr.io.vsMxr
    mmu.io.csr.hypPmm        := csr.io.hypPmm
    mmu.io.pmp.foreach(_ :<= csr.io.pmp.get)
    mmu.io.instReq       :<= frontend.io.instReq
    frontend.io.instResp :<= mmu.io.instResp

    val trapFlush     = rob.io.trapFlush
    val sysFlush      = rob.io.sysFlush
    val replayFlush   = rob.io.replayFlush
    val coreFlush     = trapFlush | sysFlush | replayFlush

    val exAlu0      = Reg(new ExPipeReg(pb, rpb, cb, ftqPtrB, lsuIdxB))
    val exAlu1      = Reg(new ExPipeReg(pb, rpb, cb, ftqPtrB, lsuIdxB))
    val exAlu2      = Reg(new ExPipeReg(pb, rpb, cb, ftqPtrB, lsuIdxB))
    val exBru0      = Reg(new ExPipeReg(pb, rpb, cb, ftqPtrB, lsuIdxB))
    val exBru1      = Reg(new ExPipeReg(pb, rpb, cb, ftqPtrB, lsuIdxB))
    val exAgu0      = Reg(new ExPipeReg(pb, rpb, cb, ftqPtrB, lsuIdxB))
    val exAgu1      = Reg(new ExPipeReg(pb, rpb, cb, ftqPtrB, lsuIdxB))
    val exAlu0Valid = RegInit(false.B)
    val exAlu1Valid = RegInit(false.B)
    val exAlu2Valid = RegInit(false.B)
    val exBru0Valid = RegInit(false.B)
    val exBru1Valid = RegInit(false.B)
    val exAgu0Valid = RegInit(false.B)
    val exAgu1Valid = RegInit(false.B)

    val br = resolveBranches(parameter, rob.io.headPtr, coreFlush, exBru0, exBru0Valid, exBru1, exBru1Valid)
    val branchSquash = br.branchSquash
    val squashRobPtr = br.squashRobPtr

    def isYounger(ptr: Referable[UInt])(using Block): Referable[Bool] =
      ((ptr - rob.io.headPtr).asBits.bits(rpb - 1, 0).asUInt) >
        ((squashRobPtr - rob.io.headPtr).asBits.bits(rpb - 1, 0).asUInt)

    val alu0Fire  = exAlu0Valid & !coreFlush & !(branchSquash & isYounger(exAlu0.robPtr))
    val alu1Fire  = exAlu1Valid & !coreFlush & !(branchSquash & isYounger(exAlu1.robPtr))
    val alu2Fire  = exAlu2Valid & !coreFlush & !(branchSquash & isYounger(exAlu2.robPtr))
    val agu0Live  = exAgu0Valid & !coreFlush & !(branchSquash & isYounger(exAgu0.robPtr))
    val agu1Live  = exAgu1Valid & !coreFlush & !(branchSquash & isYounger(exAgu1.robPtr))
    val agu0Kill  = exAgu0Valid & (coreFlush | (branchSquash & isYounger(exAgu0.robPtr)))
    val agu1Kill  = exAgu1Valid & (coreFlush | (branchSquash & isYounger(exAgu1.robPtr)))

    val bm0     = DitDahA3BitManip.eval(parameter, exAlu0.insn, exAlu0.op1, exAlu0.op2)
    val bm1     = DitDahA3BitManip.eval(parameter, exAlu1.insn, exAlu1.op1, exAlu1.op2)
    val bm2     = DitDahA3BitManip.eval(parameter, exAlu2.insn, exAlu2.op1, exAlu2.op2)
    val alu0Val = exAlu0.isBitManip.?(bm0.result, DitDahA3IntPipes.evalAlu(exAlu0.aluOp, exAlu0.isWord, exAlu0.useImm, exAlu0.pc, exAlu0.op1, exAlu0.op2, exAlu0.imm))
    val alu1Val = exAlu1.isBitManip.?(bm1.result, DitDahA3IntPipes.evalAlu(exAlu1.aluOp, exAlu1.isWord, exAlu1.useImm, exAlu1.pc, exAlu1.op1, exAlu1.op2, exAlu1.imm))
    val alu2Val = exAlu2.isBitManip.?(bm2.result, DitDahA3IntPipes.evalAlu(exAlu2.aluOp, exAlu2.isWord, exAlu2.useImm, exAlu2.pc, exAlu2.op1, exAlu2.op2, exAlu2.imm))

    // Forward wires for vector subsystem coordination.
    val vecSub         = Wire(new VecSubOut(parameter))
    val vecDcReq       = Wire(new VecDcReqBundle(parameter.physicalAddressBits))
    val vecDcReady     = Wire(Bool())
    val vecDcResp      = Wire(new VecDcRespBundle)
    val vecDcRespReady = Wire(Bool())

    // FENCE.I dirty L1D writeback flush control (ensures I-fetch coherence over writeback L1D).
    val aguPipe0Valid  = RegInit(false.B)
    val aguPipe1Valid  = RegInit(false.B)
    val amoMmuValid    = Wire(Bool())
    val memAllIdle     = lsq.io.memIdle & !aguPipe0Valid & !aguPipe1Valid & !amoMmuValid
    val fenceIFlushed  = RegInit(false.B)
    val fenceIFlushReq = rob.io.headIsFenceI & memAllIdle & !atomic.io.busy & !amoMmuValid & vecSub.idle & !fenceIFlushed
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
      parameter, io, rob.io, csr.io, lsq.io, mmu.io.maint, prf.io.readyMask, prf.io.readData(10), prf.io.readData(11),
      dcache.io.busy, atomic.io.busy | amoMmuValid, atomic.io.resValid, vecSub.idle, vecSub.retFpDirty, irqTake, rnmiTake, ebreakDebug, wfiWakeAny,
      debugHalted, debugResume, dbgOut.dbgIsCsr, dbgRegWrite, dbgOut.dbgCsrAddr, dbgOut.dbgRegWdata, coreFlush
    )

    wireTriggerPowerAndArchPc(
      parameter, io, rob.io, csr.io, frontend.io, lsq.io, dcache.io, atomic.io, vecSub.idle,
      triggers, powerCtrl, debugHalted, debugResume, ebreakDebug, rnmiTake, irqTake,
      debugHaltFlush, trigFire, trigDebug, trigDebugEnter, sysExecOut.wfiSleeping, wfiWakeAny,
      archPcReg, archBooted, effArchPc
    )

    // Head-of-ROB RV64A Atomic (1-cycle PRF prep breaks ROB->PRF->MMU) + Dual AGU0/AGU1 + Vector DTLB.
    def prfReadyRead(preg: Referable[UInt]): Referable[Bool] =
      (preg === 0.U(pb)) | orTreeBool((1 until physN).map(p => (preg === p.U(pb)) & prf.io.readyMask(p)))
    val agu0MissReg    = RegInit(false.B)
    val agu1MissReg    = RegInit(false.B)
    val amoMissReg     = RegInit(false.B)
    val amoPrepValid   = RegInit(false.B)
    val amoPrepOp1     = RegInit(0.U(64))
    val amoPrepOp2     = RegInit(0.U(64))
    val aguPipe0       = Reg(new AguPipeReg(rpb, lsuIdxB))
    val aguPipe1       = Reg(new AguPipeReg(rpb, lsuIdxB))

    val headLsu    = rob.io.headLsu
    val amoRdy1    = !headLsu.usesRs1 | prfReadyRead(headLsu.prs1)
    val amoRdy2    = !headLsu.usesRs2 | prfReadyRead(headLsu.prs2)
    val amoWantPrf = !atomic.io.busy & !amoPrepValid & !amoMmuValid & headLsu.valid & !coreFlush & lsq.io.memIdle & !dcache.io.busy
    val sysWantPrf = rob.io.headSys.valid & !sysExecOut.pending & !coreFlush
    val amoIsLr       = headLsu.amoOp === 0x02.U(5)
    val amoIsHlvS     = headLsu.amoOp === DitDahA3Op.AmoHlvS.U(5)
    val amoIsHlvU     = headLsu.amoOp === DitDahA3Op.AmoHlvU.U(5)
    val amoIsHlvx     = headLsu.amoOp === DitDahA3Op.AmoHlvx.U(5)
    val amoIsHsv      = headLsu.amoOp === DitDahA3Op.AmoHsv.U(5)
    val amoIsHlv      = amoIsHlvS | amoIsHlvU | amoIsHlvx
    val amoIsHyp      = amoIsHlv | amoIsHsv
    val amoIsCboInval = headLsu.amoOp === DitDahA3Op.AmoCboInval.U(5)
    val amoIsCboClean = headLsu.amoOp === DitDahA3Op.AmoCboClean.U(5)
    val amoIsCboFlush = headLsu.amoOp === DitDahA3Op.AmoCboFlush.U(5)
    val amoIsCboZero  = headLsu.amoOp === DitDahA3Op.AmoCboZero.U(5)
    val amoIsCboMgmt  = amoIsCboInval | amoIsCboClean | amoIsCboFlush
    val amoIsCbo      = amoIsCboMgmt | amoIsCboZero
    val amoPrepFire   = amoWantPrf & amoRdy1 & amoRdy2 & !irqTake & !sysWantPrf

    val amoEffVa   = amoIsHlvx.?(amoPrepOp1, amoIsHyp.?(maskedHypVa(parameter, csr.io, amoPrepOp1), maskedDataVa(parameter, csr.io, amoPrepOp1)))
    val amoMmuVa   = amoIsCbo.?((amoEffVa.asBits.bits(63, 6) ## 0.B(6)).asUInt, amoPrepOp1)
    val amoMis     = !amoIsCbo & (
      ((headLsu.memSize === 1.U(2)) & amoEffVa.asBits.bit(0)) |
      ((headLsu.memSize === 2.U(2)) & (amoEffVa.asBits.bits(1, 0) =/= 0.B(2))) |
      ((headLsu.memSize === 3.U(2)) & (amoEffVa.asBits.bits(2, 0) =/= 0.B(3)))
    )
    val amoTryMmu  = amoPrepValid & headLsu.valid & !atomic.io.busy & !amoMmuValid & !coreFlush & !irqTake & !exAgu0Valid &
      !vecSub.xlatWait & lsq.io.memIdle & (!dcache.io.busy | amoMissReg)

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

    mmu.io.mem0Req.valid     := exAgu0Valid.?(agu0NeedMmu & !agu0MissReg, amoNeedMmu.?(!amoMissReg, vecSub.xlatStart))
    mmu.io.mem0Req.vaddr     := exAgu0Valid.?(agu0Eff, amoPrepValid.?(amoMmuVa, vecSub.xlatVaddr))
    mmu.io.mem0Req.size      := exAgu0Valid.?((0.B(1) ## exAgu0.memSize.asBits).asUInt, amoPrepValid.?(amoIsCbo.?(6.U(3), (0.B(1) ## headLsu.memSize.asBits).asUInt), 0.U(3)))
    mmu.io.mem0Req.isWrite   := exAgu0Valid.?(exAgu0.isStore, amoPrepValid.?(!(amoIsLr | amoIsHlv), vecSub.xlatWrite))
    mmu.io.mem0Req.isFetch   := false.B
    mmu.io.mem0Req.isAtomic  := exAgu0Valid.?(false.B, amoPrepValid.?(!(amoIsLr | amoIsHyp | amoIsCbo), vecSub.xlatAtomic))
    mmu.io.mem0Req.isHypMem  := !exAgu0Valid & amoPrepValid & amoIsHyp
    mmu.io.mem0Req.isHlvx    := !exAgu0Valid & amoPrepValid & amoIsHlvx
    mmu.io.mem0Req.isCboMgmt := !exAgu0Valid & amoPrepValid & amoIsCboMgmt
    mmu.io.mem0Req.cancel    := exAgu0Valid.?(agu0Kill, coreFlush | irqTake)

    mmu.io.mem1Req.valid     := agu1NeedMmu & !agu1MissReg
    mmu.io.mem1Req.vaddr     := agu1Eff
    mmu.io.mem1Req.size      := (0.B(1) ## exAgu1.memSize.asBits).asUInt
    mmu.io.mem1Req.isWrite   := exAgu1.isStore
    mmu.io.mem1Req.isFetch   := false.B
    mmu.io.mem1Req.isAtomic  := false.B
    mmu.io.mem1Req.isHypMem  := false.B
    mmu.io.mem1Req.isHlvx    := false.B
    mmu.io.mem1Req.isCboMgmt := false.B
    mmu.io.mem1Req.cancel    := agu1Kill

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

    when(coreFlush | irqTake | amoStart) {
      amoPrepValid := false.B
    }.otherwise {
      when(amoPrepFire) {
        amoPrepValid := true.B
        amoPrepOp1   := prf.io.readData(10)
        amoPrepOp2   := prf.io.readData(11)
      }
    }

    latchAguPipe(parameter, csr.io, aguPipe0Valid, aguPipe0, mmu.io.mem0Resp, agu0Eff, agu0Mis, agu0Fire, exAgu0)
    latchAguPipe(parameter, csr.io, aguPipe1Valid, aguPipe1, mmu.io.mem1Resp, agu1Eff, agu1Mis, agu1Fire, exAgu1)
    val aguPipe0Fire = aguPipe0Valid & !coreFlush & !(branchSquash & isYounger(aguPipe0.robPtr))
    val aguPipe1Fire = aguPipe1Valid & !coreFlush & !(branchSquash & isYounger(aguPipe1.robPtr))
    // The LSQ checks age locally so its store interlock sees only registered AGU inputs.
    driveLsqAguPort(lsq.io.agu(0), aguPipe0, aguPipe0Valid)
    driveLsqAguPort(lsq.io.agu(1), aguPipe1, aguPipe1Valid)
    wireSpecLoadPath(
      parameter, dcache.io, lsq.io,
      exAgu0Valid, exAgu0, exAgu1Valid, exAgu1,
      aguPipe0Fire, aguPipe0, aguPipe1Fire, aguPipe1
    )

    // Register LSQ -> ROB memory-order violation one cycle to break LSQ CAM -> ROB replayArr.
    val memViolReg    = RegInit(false.B)
    val violRobPtrReg = RegInit(0.U(rpb))
    val memViolNext   = lsq.io.memViolation & !(branchSquash & isYounger(lsq.io.violRobPtr))
    when(coreFlush) {
      memViolReg := false.B
    }.otherwise {
      memViolReg    := memViolNext
      violRobPtrReg := lsq.io.violRobPtr
    }
    val robMemViol = memViolReg & !coreFlush & !(branchSquash & isYounger(violRobPtrReg))
    wireCacheMux(
      parameter, atomic.io, lsq.io, mmu.io, dcache.io, fenceIFlushReq | atomic.io.cboFlushReq,
      vecDcReq, vecDcReady, vecDcResp, vecDcRespReady
    )
    wireAxiArbiter(parameter, io.axi, dcache.io.axi, frontend.io)
    wireAtomicAndBackInv(
      parameter, io, dcache.io, atomic.io, mmu.io, rob.io, lsq.io,
      amoEffVa, amoMis, amoPrepOp2, amoStart, coreFlush, trapFlush, irqTake, amoMmuValid
    )

    // MDU + Dual FP Pipes + Int WB Port 6 Arbitration + 7-Port Int / 4-Port FP CDB & EX Bypass.
    val sysWinsWb4  = sysExecOut.fire
    val mduWinsWb4  = !sysWinsWb4 & mdu.io.resp.valid
    val fpu0WinsInt = !sysWinsWb4 & !mduWinsWb4 & fpu0.io.resp.valid & fpu0.io.resp.bits.writesRd
    val fpu1WinsInt = !sysWinsWb4 & !mduWinsWb4 & !fpu0WinsInt & fpu1.io.resp.valid & fpu1.io.resp.bits.writesRd

    val lsuWbValid  = lsq.io.wb.valid | atomic.io.wb.valid
    val lsuWbPdst   = lsq.io.wb.valid.?(lsq.io.wb.pdst.asBits.bits(pb - 1, 0).asUInt, atomic.io.wb.pdst)
    val lsuWbWrRd   = lsq.io.wb.valid.?(lsq.io.wb.writesRd, atomic.io.wb.writesRd)
    val lsuWbWrFrd  = lsq.io.wb.valid & lsq.io.wb.writesFrd
    val lsuWbValue  = lsq.io.wb.valid.?(lsq.io.wb.value, atomic.io.wb.value)
    val lsuWbTrap   = lsq.io.wb.valid.?(lsq.io.wb.trap, atomic.io.wb.trap)
    val lsu1WbValid = lsq.io.wb1.valid
    val lsu1WbPdst  = lsq.io.wb1.pdst.asBits.bits(pb - 1, 0).asUInt
    val lsu1FpWr    = lsu1WbValid & lsq.io.wb1.writesFrd & !lsq.io.wb1.trap

    val allIqs   = Seq(iq0.io, iq1.io, iq2.io, brIq0.io, brIq1.io, lsuIq0.io, lsuIq1.io, mduIq.io, stdIq0.io, stdIq1.io)
    val allFpIqs = Seq(fpIq0.io, fpIq1.io)
    val rnDpValid = RegInit(false.B)
    val rnDpBuf   = Reg(new RnDpGroup(parameter))
    val (rnFire, dpFire) = wireRenameDispatch(
      parameter, frontend.io, rename.io, fpRename.io, vecRename.map(_.io), rob.io, lsq.io,
      allIqs, allFpIqs, vecSub.queueCanEnq, rnDpValid, rnDpBuf,
      br, coreFlush
    )

    val lsuFpWr = lsuWbValid & lsuWbWrFrd & !lsuWbTrap
    DitDahA3VectorBridge.wireVectorSubsystem(
      parameter, vectorTop.map(_.io), rob.io, csr.io, lsq.io, mmu.io, rnDpBuf, prf.io, fpPrf.io,
      rnDpValid, dpFire, coreFlush, branchSquash, squashRobPtr, irqTake, atomic.io.busy | amoMmuValid,
      sysWantPrf, amoWantPrf, amoPrepValid, exAgu0Valid, amoTryMmu, amoMissReg, mmu0Ready,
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
      frontend.io, rob.io, csr.io, br, rnFire, rob.io.empty & !rnDpValid,
      rnmiTake, csr.io.rnmiTargetPc.getOrElse(0.U(64)), debugResume, csr.io.dpc.getOrElse(0.U(64)), debugPauseFetch
    )
    wireLsqAlloc(
      parameter, rnDpValid, rnDpBuf, rob.io, lsq.io, dpFire, branchSquash, squashRobPtr,
      coreFlush, atomic.io.busy | amoPrepValid | amoMmuValid
    )
    wireRobAlloc(
      parameter, rnDpValid, rnDpBuf, rob.io, lsq.io,
      dpFire, branchSquash, squashRobPtr, dcache.io.busy, vecSub.idle, fenceIFlushed, robAsyncFlush,
      robMemViol, violRobPtrReg
    )

    val dbgGprWr = dbgIsGpr & dbgRegWrite & (dbgArchIdx =/= 0.U(parameter.archRegBits))
    val dbgFprWr = dbgIsFpr & dbgRegWrite
    // A squashed destination is reclaimed before reuse and cannot feed a surviving older consumer.
    val intPrfWrValids = Seq(
      dbgGprWr | (exAlu0Valid & exAlu0.writesRd),
      exAlu1Valid & exAlu1.writesRd,
      exAlu2Valid & exAlu2.writesRd,
      exBru0Valid & exBru0.writesRd & !br.bru0.result.trap,
      lsuWbValid & lsuWbWrRd & !lsuWbTrap,
      lsu1WbValid & lsq.io.wb1.writesRd & !lsq.io.wb1.trap,
      wb4IntValid
    )
    val intCdbPdsts = Seq(
      dbgGprWr.?(rename.io.debugPhysReg.getOrElse(0.U(pb)), exAlu0.pdst),
      exAlu1.pdst, exAlu2.pdst, exBru0.pdst, lsuWbPdst, lsu1WbPdst, wb4IntPdst
    )
    DitDahA3Formal.safety(parameter) {
      val robWrites = Seq(alu0Fire, alu1Fire, alu2Fire, br.bru0.survives)
      for i <- 0 until 4 do
        val discarded = branchSquash & intPrfWrValids(i) & !robWrites(i)
        DitDahA3Formal.assertActive(
          !discarded | rename.io.restoredFreeMask(intCdbPdsts(i)), s"squashed_prf_write_reclaimed_$i"
        )
      DitDahA3Formal.assertActive(
        !((irqTake | rnmiTake) & rob.io.headIsFence), "async_irq_deferred_at_fence"
      )
      DitDahA3Formal.assertActive(
        !(rob.io.headIsFenceI & csr.io.interruptPending & !debugHaltFlush) | !robAsyncFlush,
        "fence_i_no_async_flush_under_irq"
      )
      val fPrevFenceIFlushed = RegInit(false.B)
      fPrevFenceIFlushed := rob.io.headIsFenceI & fenceIFlushed & !debugHaltFlush & !rob.io.replayFlush & !rob.io.retire(0).valid
      DitDahA3Formal.assertActive(!fPrevFenceIFlushed | fenceIFlushed, "fence_i_flush_preserved_under_irq")
      val fenceIReadyWithIrq = rob.io.headIsFenceI & rob.io.headDone & fenceIFlushed & lsq.io.memIdle &
        !dcache.io.busy & vecSub.idle & csr.io.interruptPending & !debugHaltFlush & !rob.io.replayFlush & !trigFire
      DitDahA3Formal.assertActive(
        !fenceIReadyWithIrq | (!irqTake & rob.io.fenceCanRetire & rob.io.retire(0).valid & !rob.io.retire(0).trap & frontend.io.icacheInvalidate),
        "fence_i_retires_when_flushed_with_irq"
      )
      val fStepMaskIrq = dbgOut.stepPending & !csr.io.dcsrStepIe.getOrElse(false.B)
      val irqEligible  = csr.io.interruptPending & !rnmiTake & !debugHalted & !debugHaltFlush & !fStepMaskIrq &
        !rob.io.empty & !rob.io.headTrap & !rob.io.replayFlush &
        !atomic.io.busy & !rob.io.headAtomicDone & !lsq.io.headUncachedActive &
        !rob.io.headSys.valid & !sysExecOut.pending & !vecSub.anySent & !rob.io.headIsFence
      DitDahA3Formal.assertActive(
        !irqEligible | (irqTake & csr.io.trap & (csr.io.trapCause === csr.io.interruptCause)),
        "irq_not_dropped_after_fence_retires"
      )
      DitDahA3Formal.assertActive(
        !(rob.io.retireTrap & !irqTake & !ebreakDebug) | (csr.io.trap & (csr.io.trapValue === rob.io.retire(0).trapTval)),
        "sync_fetch_fault_tval_to_csr"
      )
    }
    DitDahA3Formal.cover(parameter) {
      val fenceIRetireNow = rob.io.headIsFenceI & rob.io.retire(0).valid & !rob.io.retire(0).trap
      val fSawFenceIRet   = RegInit(false.B)
      fSawFenceIRet := (fSawFenceIRet | fenceIRetireNow) & !irqTake
      DitDahA3Formal.coverActive(rob.io.headIsFenceI & csr.io.interruptPending & !irqTake, "cov_async_irq_deferred_at_fence_i")
      DitDahA3Formal.coverActive(fenceIRetireNow & csr.io.interruptPending & !irqTake, "cov_fence_i_retires_under_pending_irq")
      DitDahA3Formal.coverActive(fSawFenceIRet & irqTake & csr.io.trap, "cov_irq_taken_after_fence_retire")
      val retPcPlus2 = (rob.io.retire(0).pc + 2.U(64)).asBits.bits(63, 0).asUInt
      DitDahA3Formal.coverActive(
        rob.io.retireTrap & !irqTake & !ebreakDebug & (rob.io.retire(0).trapTval === retPcPlus2),
        "cov_sync_fetch_fault_tval_pc_plus_2_to_csr"
      )
    }
    val intWbDatas = Seq(
      dbgGprWr.?(dbgGprWval, alu0Val), alu1Val, alu2Val, br.bru0.result.value, lsuWbValue, lsq.io.wb1.value, wb4IntData
    )
    val fpCdbValids = Seq(
      dbgFprWr | (fpu0WbFire & fpu0.io.resp.bits.writesFrd),
      fpu1WbFire & fpu1.io.resp.bits.writesFrd,
      lsuFpWr | vecSub.winsFp,
      lsu1FpWr
    )
    val fpCdbPdsts = Seq(
      dbgFprWr.?(fpRename.io.debugPhysReg.getOrElse(0.U(fpb)), fpu0.io.resp.bits.pdst.asBits.bits(fpb - 1, 0).asUInt),
      fpu1.io.resp.bits.pdst.asBits.bits(fpb - 1, 0).asUInt,
      lsuFpWr.?(lsq.io.wb.pdst.asBits.bits(fpb - 1, 0).asUInt, vecSub.commitPfd),
      lsq.io.wb1.pdst.asBits.bits(fpb - 1, 0).asUInt
    )
    val fpWbDatas = Seq(
      dbgFprWr.?(dbgFprWval, fpu0.io.resp.bits.value),
      fpu1.io.resp.bits.value,
      lsuFpWr.?(lsq.io.wb.value, vecSub.commitVal),
      lsq.io.wb1.value
    )
    wirePrfWrites(
      prf.io, fpPrf.io, rename.io, fpRename.io, frontend.io.fbUops, rnFire, branchSquash, coreFlush,
      intPrfWrValids, intCdbPdsts, intWbDatas, fpCdbValids, fpCdbPdsts, fpWbDatas
    )
    val rfProducers = wireRegisterRead(
      parameter, allIqs, allFpIqs, prf.io, fpPrf.io, rob.io, lsq.io, mdu.io, Seq(fpu0.io, fpu1.io),
      Seq(exAlu0Valid, exAlu1Valid, exAlu2Valid, exBru0Valid, exBru1Valid, exAgu0Valid, exAgu1Valid),
      Seq(exAlu0, exAlu1, exAlu2, exBru0, exBru1, exAgu0, exAgu1),
      sysWinsWb4, Seq(fpu0WinsInt, fpu1WinsInt), agu0Hold, agu1Hold,
      amoWantPrf, amoPrepValid, amoMmuValid, sysWantPrf, vecSub, coreFlush, branchSquash, squashRobPtr,
      intPrfWrValids, intCdbPdsts, intWbDatas, fpCdbValids, fpCdbPdsts, fpWbDatas
    )
    // ALUs always advance. Link writes wait for the branch trap check at EX.
    val specWake = allIqs.take(3).map[Referable[Bool]] { iq =>
      iq.issue.valid & iq.issue.ready & iq.issue.bits.writesRd
    }
    val specPdst = allIqs.take(3).map[Referable[UInt]](_.issue.bits.pdst)
    val aluProducers = rfProducers ++ intPrfWrValids.take(3).zip(intCdbPdsts.take(3))
    wireIssueQueues(
      parameter, rnDpValid, rnDpBuf, dpFire, aluProducers, rob.io, lsq.io,
      prf.io.readyMask, fpPrf.io.readyMask, allIqs, allFpIqs,
      coreFlush, branchSquash, squashRobPtr,
      specWake ++ intPrfWrValids.drop(3), specPdst ++ intCdbPdsts.drop(3), fpCdbValids, fpCdbPdsts
    )
    wireRobWritebacks(
      parameter, rob.io,
      exAlu0, alu0Fire, alu0Val, exAlu1, alu1Fire, alu1Val, exAlu2, alu2Fire, alu2Val,
      br,
      lsq.io, atomic.io, sysWinsWb4, sysExecOut, mduWinsWb4, mdu.io,
      vecSub.winsWb4, vecSub.commitRob, vecSub.winsInt | vecSub.winsFp, vecSub.commitVal, vecSub.commitFflg,
      vecSub.commitFault, vecSub.commitCause, vecSub.commitTval, vecSub.commitGaddr, vecSub.commitImplicit,
      fpu0WbFire, fpu0.io, fpu1WbFire, fpu1.io
    )
    if parameter.enableDebug then
      when(dbgIsGpr) { prf.io.readAddr(0) := rename.io.debugPhysReg.get }
      when(dbgIsFpr) { fpPrf.io.readAddr(0) := fpRename.io.debugPhysReg.get }

    io.status.trapped := trapFlush
    io.status.busy    := rnDpValid | !rob.io.empty | frontend.io.busy | lsq.io.busy | dcache.io.busy | atomic.io.busy | mdu.io.busy | fpu0.io.busy | fpu1.io.busy | mmu.io.busy | !vecSub.idle | aguPipe0Valid | aguPipe1Valid | amoPrepValid | amoMmuValid
    io.eccEvent.foreach(_ :<= dcache.io.eccEvent.get)
    wireDvProbe(parameter, rob.io, csr.io, sysExecOut, irqTake, probe)
