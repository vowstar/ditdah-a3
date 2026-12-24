// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

class DitDahA3AtomicIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  private val lsuIdxB = math.max(parameter.lqIdxBits, parameter.sqIdxBits)
  private val pdstB   = math.max(parameter.physRegBits, parameter.fpPhysRegBits)

  val clock = Flipped(Clock())
  val reset = Flipped(Reset())

  val headLsu      = Flipped(new RobHeadLsuInfo(parameter.physRegBits, parameter.robPtrBits))
  val op1          = Flipped(UInt(64))
  val paddr        = Flipped(UInt(64))
  val op2          = Flipped(UInt(64))
  val pmpAllowed   = Flipped(Bool())
  val mmuFault     = Flipped(Bool())
  val mmuCause     = Flipped(UInt(6))
  val mmuGaddr     = Flipped(UInt(64))
  val mmuImplicit  = Flipped(Bool())
  val mmuUncached  = Flipped(Bool())
  val start        = Flipped(Bool())
  val coreFlush    = Flipped(Bool())
  val trapFlush    = Flipped(Bool())
  val retStoreValid    = Flipped(Bool())
  val retStoreAddr     = Flipped(UInt(64))
  val retVecStoreValid = Flipped(Bool())
  val lsqWbValid       = Flipped(Bool())

  val memReq  = Aligned(new Decoupled(new DCacheReq(parameter.physicalAddressBits, lsuIdxB)))
  val memResp = Flipped(new Decoupled(new DCacheResp(lsuIdxB)))

  val wb           = Aligned(new LsqWbOut(parameter.robPtrBits, parameter.physRegBits))
  val ownsCache    = Aligned(Bool())
  val busy         = Aligned(Bool())
  val resValid     = Aligned(Bool())
  val cboFlushReq  = Aligned(Bool())
  val cboFlushDone = Flipped(Bool())
  private val hasCoherence = parameter.chiInterconnect || parameter.l2CacheBytes > 0
  val extInvValid = Option.when(hasCoherence)(Flipped(Bool()))
  val extInvAddr  = Option.when(hasCoherence)(Flipped(UInt(parameter.physicalAddressBits)))
  val lockLine    = Option.when(hasCoherence)(Aligned(Bool()))

@generator
object DitDahA3Atomic extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3AtomicIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3Atomic"

  private def regionAtomic(
    parameter: DitDahA3Parameter,
    addr: Referable[UInt],
    byteLen: Referable[UInt]
  )(using Arena, Context, Block, InstanceContext): Referable[Bool] =
    val endAddr = (addr + byteLen).asBits.bits(63, 0).asUInt
    val noWrap  = endAddr >= addr
    val hits = parameter.memoryRegions.filter(r => r.atomic && !r.device && r.readable && r.writable).map[Referable[Bool]] { r =>
      val baseU = r.base.U(64)
      val limU  = (r.base + r.size).U(64)
      noWrap & (addr >= baseU) & (endAddr <= limU)
    }
    if hits.isEmpty then false.B else hits.reduce(_ | _)

  private def regionAccess(
    parameter: DitDahA3Parameter,
    addr: Referable[UInt],
    byteLen: Referable[UInt],
    needRead: Boolean,
    needWrite: Boolean,
    needExec: Boolean
  )(using Arena, Context, Block, InstanceContext): Referable[Bool] =
    val endAddr = (addr + byteLen).asBits.bits(63, 0).asUInt
    val noWrap  = endAddr >= addr
    val hits = parameter.memoryRegions
      .filter(r => (!needRead || r.readable) && (!needWrite || r.writable) && (!needExec || (r.executable && !r.device)))
      .map[Referable[Bool]] { r =>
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

  private def evalAmo(
    op: Referable[UInt],
    isWord: Referable[Bool],
    oldRaw: Referable[UInt],
    srcRaw: Referable[UInt]
  )(using Arena, Context, Block, InstanceContext): Referable[UInt] =
    val oldW = oldRaw.asBits.bits(31, 0)
    val srcW = srcRaw.asBits.bits(31, 0)
    val oldS = isWord.?((oldW.bit(31).?(((BigInt(1) << 32) - 1).U(32).asBits, 0.B(32)) ## oldW), oldRaw.asBits).asSInt
    val srcS = isWord.?((srcW.bit(31).?(((BigInt(1) << 32) - 1).U(32).asBits, 0.B(32)) ## srcW), srcRaw.asBits).asSInt
    val oldU = isWord.?((0.B(32) ## oldW).asUInt, oldRaw)
    val srcU = isWord.?((0.B(32) ## srcW).asUInt, srcRaw)

    val sum   = (oldU + srcU).asBits.bits(63, 0).asUInt
    val xored = (oldU.asBits ^ srcU.asBits).asUInt
    val anded = (oldU.asBits & srcU.asBits).asUInt
    val ored  = (oldU.asBits | srcU.asBits).asUInt
    val sMin  = (oldS < srcS).?(oldU, srcU)
    val sMax  = (oldS > srcS).?(oldU, srcU)
    val uMin  = (oldU < srcU).?(oldU, srcU)
    val uMax  = (oldU > srcU).?(oldU, srcU)

    val res = Wire(UInt(64))
    res := srcU
    when(op === 0x00.U(5)) { res := sum }
    when(op === 0x01.U(5)) { res := srcU }
    when(op === 0x04.U(5)) { res := xored }
    when(op === 0x08.U(5)) { res := ored }
    when(op === 0x0c.U(5)) { res := anded }
    when(op === 0x10.U(5)) { res := sMin }
    when(op === 0x14.U(5)) { res := sMax }
    when(op === 0x18.U(5)) { res := uMin }
    when(op === 0x1c.U(5)) { res := uMax }
    isWord.?((0.B(32) ## res.asBits.bits(31, 0)).asUInt, res)

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3AtomicIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val pb      = parameter.physRegBits
    val rpb     = parameter.robPtrBits
    val paB     = parameter.physicalAddressBits
    val lsuIdxB = math.max(parameter.lqIdxBits, parameter.sqIdxBits)

    val state     = RegInit(0.U(3)) // 0=Idle, 1=SendRd, 2=WaitRd, 3=SendWr, 4=WaitWr, 5=WaitWb, 6=WaitCboFlush
    val cboBeatReg = RegInit(0.U(3))
    val robPtrReg = RegInit(0.U(rpb))
    val pdstReg   = RegInit(0.U(pb))
    val wrRdReg   = RegInit(false.B)
    val opReg     = RegInit(0.U(5))
    val sizeReg   = RegInit(2.U(2))
    val addrReg   = RegInit(0.U(64))
    val vaddrReg  = RegInit(0.U(64))
    val rs2Reg    = RegInit(0.U(64))
    val uncReg    = RegInit(false.B)
    val retValReg = RegInit(0.U(64))
    val wrDataReg = RegInit(0.U(64))
    val trapReg     = RegInit(false.B)
    val causeReg    = RegInit(0.U(6))
    val gaddrReg    = RegInit(0.U(64))
    val implicitReg = RegInit(false.B)
    val memValReg   = RegInit(false.B)
    val memWrReg  = RegInit(false.B)
    val memDatReg = RegInit(0.U(64))

    // Single-hart LR/SC reservation set (exact address/size match, dword overlap invalidation)
    // plus a bounded reservation hold (20 cycles) and snoop-service cooldown (8 cycles).
    val resValid   = RegInit(false.B)
    val resAddr    = RegInit(0.U(64))
    val resSize    = RegInit(2.U(2))
    val resLockCnt = RegInit(0.U(5))
    val resCoolCnt = RegInit(0.U(4))

    val startHlvS     = io.headLsu.amoOp === DitDahA3Op.AmoHlvS.U(5)
    val startHlvU     = io.headLsu.amoOp === DitDahA3Op.AmoHlvU.U(5)
    val startHlvx     = io.headLsu.amoOp === DitDahA3Op.AmoHlvx.U(5)
    val startHsv      = io.headLsu.amoOp === DitDahA3Op.AmoHsv.U(5)
    val startHlv      = startHlvS | startHlvU | startHlvx
    val startHyp      = startHlv | startHsv
    val startCboInval = io.headLsu.amoOp === DitDahA3Op.AmoCboInval.U(5)
    val startCboClean = io.headLsu.amoOp === DitDahA3Op.AmoCboClean.U(5)
    val startCboFlush = io.headLsu.amoOp === DitDahA3Op.AmoCboFlush.U(5)
    val startCboZero  = io.headLsu.amoOp === DitDahA3Op.AmoCboZero.U(5)
    val startCboMgmt  = startCboInval | startCboClean | startCboFlush
    val startCbo      = startCboMgmt | startCboZero
    val startLr       = io.headLsu.amoOp === 0x02.U(5)
    val startSc       = io.headLsu.amoOp === 0x03.U(5)
    val startRead     = startLr | startHlv

    val startPa = startCbo.?((io.paddr.asBits.bits(63, 6) ## 0.B(6)).asUInt, io.paddr)
    val startLen = startCbo.?(64.U(64),
      (io.headLsu.memSize === 0.U(2)).?(1.U(64),
        (io.headLsu.memSize === 1.U(2)).?(2.U(64),
          (io.headLsu.memSize === 2.U(2)).?(4.U(64), 8.U(64)))))
    val startMis = !startCbo & (
      ((io.headLsu.memSize === 1.U(2)) & io.op1.asBits.bit(0)) |
      ((io.headLsu.memSize === 2.U(2)) & (io.op1.asBits.bits(1, 0) =/= 0.B(2))) |
      ((io.headLsu.memSize === 3.U(2)) & (io.op1.asBits.bits(2, 0) =/= 0.B(3)))
    )
    val startRegOk = startCboZero.?(
      regionAccess(parameter, startPa, 64.U(64), needRead = false, needWrite = true, needExec = false),
      startCboMgmt.?(
        regionAccess(parameter, startPa, 64.U(64), needRead = true, needWrite = false, needExec = false) |
          regionAccess(parameter, startPa, 64.U(64), needRead = false, needWrite = true, needExec = false),
        startHlvx.?(
          regionAccess(parameter, io.paddr, startLen, needRead = true, needWrite = false, needExec = true),
          startHlv.?(
            regionAccess(parameter, io.paddr, startLen, needRead = true, needWrite = false, needExec = false),
            startHsv.?(
              regionAccess(parameter, io.paddr, startLen, needRead = false, needWrite = true, needExec = false),
              regionAtomic(parameter, io.paddr, startLen)
            )
          )
        )
      )
    )
    val startPerm = !io.mmuFault & startRegOk & io.pmpAllowed
    val startUnc  = !regionCacheable(parameter, startPa, startLen) | io.mmuUncached

    val retStoreHitRes = io.retStoreValid & (io.retStoreAddr.asBits.bits(63, 3).asUInt === resAddr.asBits.bits(63, 3).asUInt)
    val extInvHit = io.extInvValid.map { v =>
      v & (io.extInvAddr.get.asBits.bits(paB - 1, 6).asUInt === resAddr.asBits.bits(paB - 1, 6).asUInt)
    }.getOrElse(false.B)
    val extInvHitAddr = io.extInvValid.map { v =>
      v & (io.extInvAddr.get.asBits.bits(paB - 1, 6).asUInt === addrReg.asBits.bits(paB - 1, 6).asUInt)
    }.getOrElse(false.B)

    val ownsCache = (state === 1.U(3)) | (state === 2.U(3)) | (state === 3.U(3)) | (state === 4.U(3))
    val isScOp    = opReg === 0x03.U(5)
    val isHlvS    = opReg === DitDahA3Op.AmoHlvS.U(5)
    val isHlvU    = opReg === DitDahA3Op.AmoHlvU.U(5)
    val isHlvx    = opReg === DitDahA3Op.AmoHlvx.U(5)
    val isHsv     = opReg === DitDahA3Op.AmoHsv.U(5)
    val isHlv     = isHlvS | isHlvU | isHlvx
    val isHyp     = isHlv | isHsv
    val isCboZero = opReg === DitDahA3Op.AmoCboZero.U(5)
    val isCboMgmt = (opReg === DitDahA3Op.AmoCboInval.U(5)) |
      (opReg === DitDahA3Op.AmoCboClean.U(5)) |
      (opReg === DitDahA3Op.AmoCboFlush.U(5))
    val isCbo     = isCboZero | isCboMgmt
    val scAbort   = (state === 3.U(3)) & isScOp & (extInvHit | extInvHitAddr)
    val isAmoRmw  = !uncReg & (opReg =/= 0x02.U(5)) & (opReg =/= 0x03.U(5)) & !isHyp & !isCbo
    val scInProg  = isScOp & ((state === 3.U(3)) | (state === 4.U(3)))
    val resHold   = (resLockCnt =/= 0.U(5)) & (resValid | scInProg)
    io.lockLine.foreach { l =>
      l := (isAmoRmw & (((state === 2.U(3)) & io.memResp.valid & !io.memResp.bits.busError) | (state === 3.U(3)) | (state === 4.U(3)))) | resHold
    }
    val byteOff   = addrReg.asBits.bits(2, 0).asUInt
    val shiftBits = (byteOff.asBits ## 0.B(3)).asUInt
    val baseMask  = (sizeReg === 0.U(2)).?(0x01.U(8),
      (sizeReg === 1.U(2)).?(0x03.U(8),
        (sizeReg === 2.U(2)).?(0x0f.U(8), 0xff.U(8))))
    val wmask     = (baseMask << byteOff).asBits.bits(7, 0).asUInt
    val wdata     = (wrDataReg << shiftBits).asBits.bits(63, 0).asUInt

    io.ownsCache            := ownsCache
    io.busy                 := state =/= 0.U(3)
    io.resValid             := resValid
    io.cboFlushReq          := state === 6.U(3)
    io.memReq.valid         := (state === 1.U(3)) | ((state === 3.U(3)) & !scAbort)
    io.memReq.bits.isWrite  := state === 3.U(3)
    io.memReq.bits.isSc     := (state === 3.U(3)) & isScOp
    io.memReq.bits.uncached := uncReg
    io.memReq.bits.addr     := addrReg.asBits.bits(paB - 1, 0).asUInt
    io.memReq.bits.size     := sizeReg
    io.memReq.bits.wmask    := wmask
    io.memReq.bits.wdata    := wdata
    io.memReq.bits.reqId    := 0.U(lsuIdxB)
    io.memResp.ready        := ownsCache

    val reqFire      = io.memReq.valid & io.memReq.ready
    val respFire     = ownsCache & io.memResp.valid
    val shiftedR     = (io.memResp.bits.rdata >> shiftBits).asBits.bits(63, 0)
    val wordFlag     = sizeReg === 2.U(2)
    val loadUnsigned = isHlvU | isHlvx
    val rawByte      = shiftedR.bits(7, 0)
    val rawHalf      = shiftedR.bits(15, 0)
    val rawWord      = shiftedR.bits(31, 0)
    val extByte      = ((!loadUnsigned & rawByte.bit(7)).?(BigInt("ffffffffffffff", 16).B(56), 0.B(56)) ## rawByte).asUInt
    val extHalf      = ((!loadUnsigned & rawHalf.bit(15)).?(BigInt("ffffffffffff", 16).B(48), 0.B(48)) ## rawHalf).asUInt
    val extWord      = ((!loadUnsigned & rawWord.bit(31)).?(BigInt("ffffffff", 16).B(32), 0.B(32)) ## rawWord).asUInt
    val oldExt       = (sizeReg === 0.U(2)).?(extByte,
      (sizeReg === 1.U(2)).?(extHalf,
        wordFlag.?(extWord, shiftedR.asUInt)))
    val computed = evalAmo(opReg, wordFlag, shiftedR.asUInt, rs2Reg)

    val wbFire = (state === 5.U(3)) & !io.lsqWbValid & !io.coreFlush
    io.wb.valid        := wbFire
    io.wb.robPtr       := robPtrReg
    io.wb.pdst         := pdstReg
    io.wb.writesRd     := wrRdReg & !trapReg
    io.wb.writesFrd    := false.B
    io.wb.value        := retValReg
    io.wb.trap         := trapReg
    io.wb.trapCause    := causeReg
    io.wb.trapTval     := vaddrReg
    io.wb.trapGaddr    := gaddrReg
    io.wb.trapImplicit := implicitReg
    io.wb.memValid  := memValReg
    io.wb.memWrite  := memWrReg
    io.wb.memAddr   := addrReg
    io.wb.memMask   := baseMask
    io.wb.memData   := memDatReg

    when(resLockCnt =/= 0.U(5)) {
      val nextLock = (resLockCnt - 1.U(5)).asBits.bits(4, 0).asUInt
      resLockCnt := nextLock
      when(nextLock === 0.U(5)) { resCoolCnt := 8.U(4) }
    }.otherwise {
      when(resCoolCnt =/= 0.U(4)) {
        resCoolCnt := (resCoolCnt - 1.U(4)).asBits.bits(3, 0).asUInt
      }
    }
    when(io.coreFlush) {
      state := 0.U(3)
    }.otherwise {
      when((state === 0.U(3)) & io.start) {
        robPtrReg := io.headLsu.robPtr
        pdstReg   := io.headLsu.pdst
        wrRdReg   := io.headLsu.writesRd
        opReg       := io.headLsu.amoOp
        sizeReg     := startCbo.?(3.U(2), io.headLsu.memSize)
        addrReg     := startPa
        vaddrReg    := io.op1
        rs2Reg      := io.op2
        cboBeatReg  := 0.U(3)
        uncReg    := startUnc
        trapReg     := false.B
        causeReg    := 0.U(6)
        gaddrReg    := 0.U(64)
        implicitReg := false.B
        memValReg   := false.B
        memWrReg    := false.B
        memDatReg   := 0.U(64)

        when(startMis | !startPerm) {
          trapReg  := true.B
          causeReg := startMis.?(
            startRead.?(DitDahA3Op.CauseLoadAddrMisaligned.U(6), DitDahA3Op.CauseStoreAddrMisaligned.U(6)),
            io.mmuFault.?(
              io.mmuCause,
              startRead.?(DitDahA3Op.CauseLoadAccessFault.U(6), DitDahA3Op.CauseStoreAccessFault.U(6))
            )
          )
          gaddrReg    := (!startMis & io.mmuFault).?(io.mmuGaddr, 0.U(64))
          implicitReg := !startMis & io.mmuFault & io.mmuImplicit
          state := 5.U(3)
        }.otherwise {
          when(startSc) {
            val scOk = resValid & !extInvHit & !retStoreHitRes & !io.retVecStoreValid &
              (io.paddr === resAddr) & (io.headLsu.memSize === resSize)
            resValid := false.B
            when(scOk) {
              retValReg := 0.U(64)
              wrDataReg := io.op2
              state     := 3.U(3)
            }.otherwise {
              retValReg := 1.U(64)
              state     := 5.U(3)
            }
          }.otherwise {
            when(startHsv) {
              retValReg := 0.U(64)
              wrDataReg := io.op2
              when(resValid & (io.paddr.asBits.bits(63, 3).asUInt === resAddr.asBits.bits(63, 3).asUInt)) {
                resValid := false.B
              }
              state := 3.U(3)
            }.otherwise {
              when(startCboZero) {
                retValReg := 0.U(64)
                wrDataReg := 0.U(64)
                when(resValid & (startPa.asBits.bits(63, 6).asUInt === resAddr.asBits.bits(63, 6).asUInt)) {
                  resValid := false.B
                }
                state := 3.U(3)
              }.otherwise {
                when(startCboMgmt) {
                  retValReg := 0.U(64)
                  when(startCboInval & resValid & (startPa.asBits.bits(63, 6).asUInt === resAddr.asBits.bits(63, 6).asUInt)) {
                    resValid := false.B
                  }
                  state := 6.U(3)
                }.otherwise {
                  state := 1.U(3)
                }
              }
            }
          }
        }
      }.otherwise {
        when(state === 1.U(3)) {
          when(reqFire) { state := 2.U(3) }
        }
        when(state === 2.U(3)) {
          when(respFire) {
            val isLr = opReg === 0x02.U(5)
            when(io.memResp.bits.busError) {
              trapReg     := true.B
              causeReg    := (isLr | isHlv).?(DitDahA3Op.CauseLoadAccessFault.U(6), DitDahA3Op.CauseStoreAccessFault.U(6))
              gaddrReg    := 0.U(64)
              implicitReg := false.B
              state       := 5.U(3)
            }.otherwise {
              retValReg := oldExt
              when(isLr) {
                val grantLock = !extInvHitAddr & !resValid & (resLockCnt === 0.U(5)) & (resCoolCnt === 0.U(4))
                resValid   := !extInvHitAddr
                resAddr    := addrReg
                resSize    := sizeReg
                when(grantLock) { resLockCnt := 20.U(5) }
                memValReg  := true.B
                memWrReg   := false.B
                memDatReg  := oldExt
                state      := 5.U(3)
              }.otherwise {
                when(isHlv) {
                  memValReg := true.B
                  memWrReg  := false.B
                  memDatReg := oldExt
                  state     := 5.U(3)
                }.otherwise {
                  when(resValid & (addrReg.asBits.bits(63, 3).asUInt === resAddr.asBits.bits(63, 3).asUInt)) {
                    resValid := false.B
                  }
                  wrDataReg := computed
                  state     := 3.U(3)
                }
              }
            }
          }
        }
        when(state === 3.U(3)) {
          when(scAbort) {
            retValReg := 1.U(64)
            state     := 5.U(3)
          }.otherwise {
            when(reqFire) { state := 4.U(3) }
          }
        }
        when(state === 4.U(3)) {
          when(respFire) {
            val bErr   = io.memResp.bits.busError
            val scFail = isScOp & io.memResp.bits.scFailed & !bErr
            when(isCboZero & !bErr & (cboBeatReg =/= 7.U(3))) {
              cboBeatReg := (cboBeatReg + 1.U(3)).asBits.bits(2, 0).asUInt
              addrReg    := (addrReg + 8.U(64)).asBits.bits(63, 0).asUInt
              state      := 3.U(3)
            }.otherwise {
              trapReg     := bErr
              causeReg    := DitDahA3Op.CauseStoreAccessFault.U(6)
              gaddrReg    := 0.U(64)
              implicitReg := false.B
              when(scFail) { retValReg := 1.U(64) }
              when(isScOp) {
                resLockCnt := 0.U(5)
                resCoolCnt := 8.U(4)
              }
              memValReg := !bErr & !scFail
              memWrReg  := true.B
              memDatReg := wrDataReg
              state     := 5.U(3)
            }
          }
        }
        when(state === 6.U(3)) {
          when(io.cboFlushDone) {
            state := 5.U(3)
          }
        }
        when(wbFire) {
          state := 0.U(3)
        }
      }
    }
    when(io.trapFlush | retStoreHitRes | io.retVecStoreValid | extInvHit) {
      resValid   := false.B
      resLockCnt := 0.U(5)
      when(resLockCnt =/= 0.U(5)) { resCoolCnt := 8.U(4) }
    }

    // Embedded Formal SVA Layers (Assume / Safety / Cover).
    val prevTrapFlush   = RegInit(false.B)
    val prevRetVecStore = RegInit(false.B)
    val prevReqStall    = RegInit(false.B)
    val prevReqIsWr     = RegInit(false.B)
    val prevReqIsSc     = RegInit(false.B)
    val prevReqAddr     = RegInit(0.U(paB))
    val prevReqWmask    = RegInit(0.U(8))
    val prevReqWdata    = RegInit(0.U(64))
    val prevScFail      = RegInit(false.B)
    prevTrapFlush   := io.trapFlush
    prevRetVecStore := io.retVecStoreValid
    prevReqStall  := io.memReq.valid & !io.memReq.ready & !io.coreFlush
    prevReqIsWr   := io.memReq.bits.isWrite
    prevReqIsSc   := io.memReq.bits.isSc
    prevReqAddr   := io.memReq.bits.addr
    prevReqWmask  := io.memReq.bits.wmask
    prevReqWdata  := io.memReq.bits.wdata
    prevScFail    := !io.coreFlush & (state === 4.U(3)) & respFire & isScOp & io.memResp.bits.scFailed & !io.memResp.bits.busError

    DitDahA3Formal.assume(parameter) {
      DitDahA3Formal.assumeActive(
        !io.start | ((state === 0.U(3)) & (startHyp | startCbo | (io.headLsu.memSize === 2.U(2)) | (io.headLsu.memSize === 3.U(2)))),
        "assume_amo_start_idle"
      )
      DitDahA3Formal.assumeActive(!io.memResp.valid | ownsCache, "assume_amo_resp_owned")
      DitDahA3Formal.assumeActive(!io.trapFlush | io.coreFlush, "assume_trap_implies_core_flush")
    }

    DitDahA3Formal.safety(parameter) {
      DitDahA3Formal.assertActive(state <= 6.U(3), "amo_state_valid")
      DitDahA3Formal.assertActive(ownsCache === ((state >= 1.U(3)) & (state <= 4.U(3))), "amo_owns_cache_match")
      DitDahA3Formal.assertActive(!io.wb.valid | ((state === 5.U(3)) & !io.lsqWbValid & !io.coreFlush), "amo_wb_state_valid")
      DitDahA3Formal.assertActive(!prevTrapFlush | !resValid, "amo_trap_clears_res")
      DitDahA3Formal.assertActive(resLockCnt <= 20.U(5), "amo_res_lock_bounded")
      DitDahA3Formal.assertActive(resCoolCnt <= 8.U(4), "amo_res_cool_bounded")
      DitDahA3Formal.assertActive(!prevRetVecStore | !resValid, "amo_vec_store_clears_res")
      DitDahA3Formal.assertActive(!io.memReq.bits.isSc | (io.memReq.bits.isWrite & isScOp), "amo_req_is_sc_valid")
      DitDahA3Formal.assertActive(!scAbort | !io.memReq.valid, "amo_sc_abort_blocks_req")
      DitDahA3Formal.assertActive(!prevScFail | (retValReg === 1.U(64)), "amo_sc_fail_returns_one")
      DitDahA3Formal.assertActive(
        !prevReqStall | io.coreFlush | scAbort | (io.memReq.valid & (io.memReq.bits.isWrite === prevReqIsWr) &
          (io.memReq.bits.isSc === prevReqIsSc) &
          (io.memReq.bits.addr === prevReqAddr) & (io.memReq.bits.wmask === prevReqWmask) &
          (io.memReq.bits.wdata === prevReqWdata)),
        "amo_req_stable"
      )
    }

    DitDahA3Formal.cover(parameter) {
      DitDahA3Formal.coverActive(io.wb.valid & !trapReg & (opReg === 0x02.U(5)), "cover_amo_lr")
      DitDahA3Formal.coverActive(io.wb.valid & !trapReg & (opReg === 0x03.U(5)) & (retValReg === 0.U(64)), "cover_amo_sc_ok")
      DitDahA3Formal.coverActive(io.wb.valid & !trapReg & (opReg === 0x03.U(5)) & (retValReg === 1.U(64)), "cover_amo_sc_fail")
      DitDahA3Formal.coverActive(io.wb.valid & !trapReg & (opReg === 0x00.U(5)), "cover_amo_add")
      DitDahA3Formal.coverActive(io.wb.valid & !trapReg & isHlv, "cover_amo_hlv")
      DitDahA3Formal.coverActive(io.wb.valid & !trapReg & isHlvx, "cover_amo_hlvx")
      DitDahA3Formal.coverActive(io.wb.valid & !trapReg & isHsv, "cover_amo_hsv")
      DitDahA3Formal.coverActive(io.wb.valid & trapReg, "cover_amo_trap")
      DitDahA3Formal.coverActive(resValid & io.retVecStoreValid, "cover_amo_vec_store_inv")
    }
