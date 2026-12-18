// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

class DitDahA3TriggersIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  private val n = math.max(1, parameter.triggerCount)
  val clock              = Flipped(Clock())
  val reset              = Flipped(Reset())
  val csr                = Flipped(new TriggerCsrPort)
  val priv               = Flipped(UInt(2))
  val virt               = Flipped(Bool())
  val dataPriv           = Flipped(UInt(2))
  val dataVirt           = Flipped(Bool())
  val checkExecValid     = Flipped(Bool())
  val checkExecHalfword  = Flipped(Bool())
  val checkMemValid      = Flipped(Bool())
  val checkPc            = Flipped(UInt(64))
  val checkLoad          = Flipped(Bool())
  val checkStore         = Flipped(Bool())
  val checkAddr          = Flipped(UInt(64))
  val checkSize          = Flipped(UInt(3))
  val matchFire          = Aligned(Bool())
  val matchDebug         = Aligned(Bool())
  val matchTval          = Aligned(UInt(64))
  val matchGva           = Aligned(Bool())
  val matchMask          = Aligned(UInt(n))
  val anyActive          = Aligned(Bool())
  val commitTriggerFire  = Flipped(Bool())
  val commitTriggerMask  = Flipped(UInt(n))
  val commitRetire       = Flipped(Bool())
  val commitTrap         = Flipped(Bool())
  val commitTrapCause    = Flipped(UInt(64))
  val postTriggerDebug   = Aligned(Bool())
  val icountFlush        = Aligned(Bool())

@generator
object DitDahA3Triggers
    extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3TriggersIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3Triggers"

  def architecture(parameter: DitDahA3Parameter) =
    val n = parameter.triggerCount
    require(n > 0 && (n & (n - 1)) == 0, "DitDahA3Triggers requires power-of-two debugTriggers > 0")
    val io = summon[Interface[DitDahA3TriggersIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val idxBits   = math.max(1, 32 - Integer.numberOfLeadingZeros(n - 1))
    val selection = Option.when(n > 1)(RegInit(0.U(idxBits)))
    val tselect   = selection.getOrElse(0.U(1))

    val tType        = Seq.fill(n)(RegInit(15.U(4)))
    val tDmode       = Seq.fill(n)(RegInit(false.B))
    val tHit         = Seq.fill(n)(RegInit(false.B))
    val tAction      = Seq.fill(n)(RegInit(false.B))
    val tChain       = Seq.fill(n)(RegInit(false.B))
    val tMatch       = Seq.fill(n)(RegInit(0.U(2)))
    val tSize        = Seq.fill(n)(RegInit(0.U(3)))
    val tPriv        = Seq.fill(n)(RegInit(0.U(5)))
    val tAccess      = Seq.fill(n)(RegInit(0.U(3)))
    val tCount       = Seq.fill(n)(RegInit(0.U(14)))
    val tPending     = Seq.fill(n)(RegInit(false.B))
    val tTrapPending = Seq.fill(n)(RegInit(false.B))
    val tdata2       = Seq.fill(n)(RegInit(0.U(64)))
    val napotMask    = Seq.fill(n)(RegInit(BigInt("fffffffffffffffe", 16).U(64)))
    val tMselect     = Seq.fill(n)(RegInit(false.B))
    val tMvalue      = Seq.fill(n)(RegInit(0.U(13)))
    val tSselect     = Seq.fill(n)(RegInit(false.B))
    val tSvalue      = Seq.fill(n)(RegInit(0.U(32)))
    val regCtxMatch  = Seq.fill(n)(RegInit(true.B))
    val regAnyActive = RegInit(false.B)

    val mte      = RegInit(false.B)
    val mpte     = RegInit(false.B)
    val mcontext = RegInit(0.U(13))
    val scontext = RegInit(0.U(32))

    val rAddr     = io.csr.readAddress
    val wAddr     = io.csr.writeAddress
    val wData     = io.csr.writeData
    val wBits     = wData.asBits
    val csrWrite  = io.csr.write
    val debugMode = io.csr.debugMode

    val privMaskVal =
      (if parameter.enableHypervisor then 24 else 0) |
      4 |
      (if parameter.enableSupervisor then 3 else 0)
    val privMask = privMaskVal.B(5)

    // CSR read decoding
    val csrHit      = Wire(Bool())
    val csrReadData = Wire(UInt(64))
    csrHit      := false.B
    csrReadData := 0.U(64)

    def formatTdata1(i: Int)(using Arena, Context, Block, InstanceContext): Referable[UInt] =
      val ty  = tType(i)
      val dm  = tDmode(i).asBits
      val ht  = tHit(i).asBits
      val ac  = 0.B(3) ## tAction(i).asBits
      val ac6 = 0.B(5) ## tAction(i).asBits
      val ch  = (if i == n - 1 then false.B else tChain(i)).asBits
      val mt  = 0.B(2) ## tMatch(i).asBits
      val sz  = tSize(i).asBits
      val pv  = tPriv(i).asBits
      val acc = tAccess(i).asBits
      val mc = 2.B(4) ## dm ## 63.B(6) ## 0.B(30) ## 0.B(1) ## sz.bit(2).asBits ## ht ## 0.B(2) ##
        sz.bits(1, 0) ## ac ## ch ## mt ## pv.bit(2).asBits ## 0.B(1) ## pv.bit(1).asBits ## pv.bit(0).asBits ## acc
      val mc6 = 6.B(4) ## dm ## 0.B(34) ## pv.bits(4, 3) ## ht ##
        0.B(2) ## 0.B(1) ## sz ## ac ## ch ## mt ## pv.bit(2).asBits ## 0.B(1) ## pv.bit(1).asBits ## pv.bit(0).asBits ## acc
      val ic = 3.B(4) ## dm ## 0.B(32) ## pv.bit(4).asBits ## pv.bit(3).asBits ## ht ## tCount(i).asBits ##
        pv.bit(2).asBits ## tPending(i).asBits ## pv.bit(1).asBits ## pv.bit(0).asBits ## ac6
      val ie = ty.asBits ## dm ## ht ## 0.B(45) ## pv.bit(4).asBits ## pv.bit(3).asBits ## 0.B(1) ##
        pv.bit(2).asBits ## 0.B(1) ## pv.bit(1).asBits ## pv.bit(0).asBits ## ac6
      val dis = 15.B(4) ## dm ## 0.B(59)
      val out = Wire(UInt(64))
      out := dis.asUInt
      when(ty === 2.U(4)) { out := mc.asUInt }
      when(ty === 6.U(4)) { out := mc6.asUInt }
      when(ty === 3.U(4)) { out := ic.asUInt }
      when((ty === 4.U(4)) | (ty === 5.U(4))) { out := ie.asUInt }
      out

    val selTdata1 = Wire(UInt(64)); selTdata1 := 0.U(64)
    val selTdata2 = Wire(UInt(64)); selTdata2 := 0.U(64)
    val selTdata3 = Wire(UInt(64)); selTdata3 := 0.U(64)
    for i <- 0 until n do
      when(tselect === i.U(idxBits)) {
        selTdata1 := formatTdata1(i)
        selTdata2 := tdata2(i)
        selTdata3 := (tMvalue(i).asBits ## tMselect(i).asBits ## 0.B(16) ## tSvalue(i).asBits ## 0.B(1) ## tSselect(i).asBits).asUInt
      }

    when(rAddr === 0x7a0.U(12)) { csrHit := true.B; csrReadData := (0.B(64 - idxBits) ## tselect.asBits).asUInt }
    when(rAddr === 0x7a1.U(12)) { csrHit := true.B; csrReadData := selTdata1 }
    when(rAddr === 0x7a2.U(12)) { csrHit := true.B; csrReadData := selTdata2 }
    when(rAddr === 0x7a3.U(12)) { csrHit := true.B; csrReadData := selTdata3 }
    when(rAddr === 0x7a4.U(12)) { csrHit := true.B; csrReadData := 0x0100807cL.U(64) }
    when(rAddr === 0x7a5.U(12)) { csrHit := true.B; csrReadData := (0.B(56) ## mpte.asBits ## 0.B(3) ## mte.asBits ## 0.B(3)).asUInt }
    when(rAddr === 0x7a8.U(12)) { csrHit := true.B; csrReadData := (0.B(51) ## mcontext.asBits).asUInt }
    if parameter.enableSupervisor then
      when(rAddr === 0x5a8.U(12)) { csrHit := true.B; csrReadData := (0.B(32) ## scontext.asBits).asUInt }
    if parameter.enableHypervisor then
      when(rAddr === 0x6a8.U(12)) { csrHit := true.B; csrReadData := (0.B(51) ## mcontext.asBits).asUInt }

    io.csr.csrHit      := csrHit
    io.csr.csrReadData := csrReadData

    def matchPriv(priv: Referable[UInt], virt: Referable[Bool], pv: Referable[Bits]): Referable[Bool] =
      if parameter.enableHypervisor then
        virt.?((priv === 1.U(2)).?(pv.bit(4), pv.bit(3)),
          (priv === 3.U(2)).?(pv.bit(2), (priv === 1.U(2)).?(pv.bit(1), pv.bit(0))))
      else
        (priv === 3.U(2)).?(pv.bit(2), (priv === 1.U(2)).?(pv.bit(1), pv.bit(0)))

    val execPrivMatch    = (0 until n).map(i => !debugMode & matchPriv(io.priv, io.virt, tPriv(i).asBits))
    val memPrivMatch     = (0 until n).map(i => !debugMode & matchPriv(io.dataPriv, io.dataVirt, tPriv(i).asBits))
    val mModeNow         = (io.priv === 3.U(2)) & !io.virt
    val actionAllowedNow = (0 until n).map(i => tAction(i) | !mModeNow | mte)
    val trapDestM        = (io.csr.trapDestPriv === 3.U(2)) & !io.csr.trapDestVirt

    // Shallow 6-level binary tree comparator sharing diff = a ^ b across eq, napot, lt, and ge = !lt.
    def compareAddr(addr: Referable[UInt], i: Int)(using Arena, Context, Block, InstanceContext): Referable[Bool] =
      val a    = addr.asBits
      val b    = tdata2(i).asBits
      val diff = a ^ b
      def merge(eqs: Seq[Referable[Bool]], lts: Seq[Referable[Bool]]): (Referable[Bool], Referable[Bool]) =
        if eqs.size == 1 then (eqs.head, lts.head)
        else
          val next = (0 until eqs.size by 2).map { j =>
            val hiEq = eqs(j + 1); val hiLt = lts(j + 1)
            val loEq = eqs(j);     val loLt = lts(j)
            (hiEq & loEq, hiLt | (hiEq & loLt))
          }
          merge(next.map(_._1), next.map(_._2))
      val eq1 = (0 until 64).map(k => !diff.bit(k))
      val lt1 = (0 until 64).map(k => !a.bit(k) & b.bit(k))
      val (eq, lt) = merge(eq1, lt1)
      val ge       = !lt
      val napot    = (diff & napotMask(i).asBits) === 0.B(64)
      (tMatch(i) === 0.U(2)).?(eq, (tMatch(i) === 1.U(2)).?(napot, (tMatch(i) === 2.U(2)).?(ge, lt)))

    val sizeCode = (io.checkSize === 3.U(3)).?(5.U(3), (io.checkSize + 1.U(3)).asBits.bits(2, 0).asUInt)
    val isMc     = (0 until n).map(i => (tType(i) === 2.U(4)) | (tType(i) === 6.U(4)))
    val rawChain = (0 until n).map(i => if i == n - 1 then false.B else isMc(i) & tChain(i))
    val isChain = (0 until n).map { i =>
      if i == n - 1 then false.B
      else rawChain(i) & isMc(i + 1) & (tDmode(i) === tDmode(i + 1))
    }

    val execHit = (0 until n).map { i =>
      val execSizeOk = (tSize(i) === 0.U(3)) | ((tSize(i) === 2.U(3)) & io.checkExecHalfword) |
        ((tSize(i) === 3.U(3)) & !io.checkExecHalfword)
      io.checkExecValid & isMc(i) & tAccess(i).asBits.bit(2) & execSizeOk & execPrivMatch(i) & regCtxMatch(i) & compareAddr(io.checkPc, i)
    }
    val memHit = (0 until n).map { i =>
      val sizeOk = (tSize(i) === 0.U(3)) | (tSize(i) === sizeCode)
      val rwOk   = (io.checkLoad & tAccess(i).asBits.bit(0)) | (io.checkStore & tAccess(i).asBits.bit(1))
      io.checkMemValid & isMc(i) & rwOk & sizeOk & memPrivMatch(i) & regCtxMatch(i) & compareAddr(io.checkAddr, i)
    }
    val rawMatch = (0 until n).map(i => execHit(i) | memHit(i))

    def chainSuffix(k: Int, target: Int)(using Arena, Context, Block, InstanceContext): Referable[Bool] =
      if k >= target then true.B
      else (k until target).map(isChain).reduce(_ & _)

    val chainOk = (0 until n).map { i =>
      if i == 0 then true.B
      else (0 until i).map(k => !chainSuffix(k, i) | rawMatch(k)).reduce(_ & _)
    }
    val chainExec = (0 until n).map { i =>
      if i == 0 then false.B
      else (0 until i).map(k => chainSuffix(k, i) & execHit(k)).reduce(_ | _)
    }
    val chainMem = (0 until n).map { i =>
      if i == 0 then false.B
      else (0 until i).map(k => chainSuffix(k, i) & memHit(k)).reduce(_ | _)
    }

    val mcFires = (0 until n).map(i => rawMatch(i) & chainOk(i) & !isChain(i) & actionAllowedNow(i))
    val pendingFires = (0 until n).map { i =>
      val countReady = tPending(i) & execPrivMatch(i) & regCtxMatch(i)
      io.checkExecValid & !debugMode & actionAllowedNow(i) & (countReady | tTrapPending(i))
    }
    val anyFires = (0 until n).map(i => mcFires(i) | pendingFires(i))
    val hitBit = (0 until n).map { i =>
      pendingFires(i) | (i until n).map(j => chainSuffix(i, j) & mcFires(j)).reduce(_ | _)
    }
    val anyDebugFire = (0 until n).map(i => anyFires(i) & tAction(i)).reduce(_ | _)
    val matchFire    = anyFires.reduce(_ | _)

    val anySelectedExec = (0 until n).map { i =>
      val sel = mcFires(i) & (!anyDebugFire | tAction(i))
      sel & (execHit(i) | chainExec(i))
    }.reduce(_ | _)
    val anySelectedMem = (0 until n).map { i =>
      val sel = mcFires(i) & (!anyDebugFire | tAction(i))
      sel & (memHit(i) | chainMem(i))
    }.reduce(_ | _)
    val anySelectedPend = (0 until n).map(i => pendingFires(i) & (!anyDebugFire | tAction(i))).reduce(_ | _)

    io.matchFire  := matchFire
    io.matchDebug := anyDebugFire
    io.matchTval  := anySelectedExec.?(io.checkPc, anySelectedMem.?(io.checkAddr, anySelectedPend.?(0.U(64), io.checkPc)))
    io.matchGva   := anySelectedExec.?(io.virt, anySelectedMem.?(io.dataVirt, false.B))
    io.matchMask  := (0 until n).reverse.map[Referable[Bits]](i => hitBit(i).asBits).reduce(_ ## _).asUInt
    io.anyActive  := regAnyActive & !debugMode

    val causeIsIrq = io.commitTrapCause.asBits.bit(63)
    val causeLow   = io.commitTrapCause.asBits.bits(62, 6) === 0.B(57)
    val causeCode  = io.commitTrapCause.asBits.bits(5, 0).asUInt
    val icountDec = (0 until n).map { i =>
      (io.commitRetire | io.commitTrap) & !debugMode & (tType(i) === 3.U(4)) &
        execPrivMatch(i) & regCtxMatch(i) & actionAllowedNow(i) & (tCount(i) =/= 0.U(14))
    }
    val icountFireNow = (0 until n).map(i => icountDec(i) & (tCount(i) === 1.U(14)))
    val itriggerFireNow = (0 until n).map { i =>
      val bitHit = (tdata2(i) >> causeCode).asBits.bit(0)
      io.commitTrap & causeIsIrq & causeLow & !debugMode & (tType(i) === 4.U(4)) & execPrivMatch(i) & regCtxMatch(i) & bitHit
    }
    val etriggerFireNow = (0 until n).map { i =>
      val bitHit = (tdata2(i) >> causeCode).asBits.bit(0)
      io.commitTrap & !causeIsIrq & causeLow & !io.commitTriggerFire & !debugMode &
        (tType(i) === 5.U(4)) & execPrivMatch(i) & regCtxMatch(i) & bitHit
    }
    val postDebug = (0 until n).map(i => (itriggerFireNow(i) | etriggerFireNow(i)) & tAction(i)).reduce(_ | _)
    io.postTriggerDebug := postDebug
    io.icountFlush      := icountFireNow.reduce(_ | _)

    def computeNapotMask(bits: Referable[Bits])(using Arena, Context, Block, InstanceContext): Referable[UInt] =
      val inv = ~bits
      val s1  = inv | (inv.bits(62, 0) ## 0.B(1))
      val s2  = s1 | (s1.bits(61, 0) ## 0.B(2))
      val s4  = s2 | (s2.bits(59, 0) ## 0.B(4))
      val s8  = s4 | (s4.bits(55, 0) ## 0.B(8))
      val s16 = s8 | (s8.bits(47, 0) ## 0.B(16))
      val s32 = s16 | (s16.bits(31, 0) ## 0.B(32))
      (s32.bits(62, 0) ## 0.B(1)).asUInt

    val writeMctx    = csrWrite & ((wAddr === 0x7a8.U(12)) | (parameter.enableHypervisor.B & (wAddr === 0x6a8.U(12))))
    val writeSctx    = parameter.enableSupervisor.B & csrWrite & (wAddr === 0x5a8.U(12))
    val nextMcontext = writeMctx.?(wBits.bits(12, 0).asUInt, mcontext)
    val nextScontext = writeSctx.?(wBits.bits(31, 0).asUInt, scontext)

    when(io.csr.mTrap) {
      mpte := mte
      mte  := false.B
    }
    when(io.csr.mret) {
      mte := mpte
    }
    selection.foreach { index =>
      when(csrWrite & (wAddr === 0x7a0.U(12)) & (wBits.bits(63, idxBits) === 0.B(64 - idxBits))) {
        index := wBits.bits(idxBits - 1, 0).asUInt
      }
    }
    when(csrWrite & (wAddr === 0x7a5.U(12))) {
      mte  := wBits.bit(3)
      mpte := wBits.bit(7)
    }
    when(writeMctx) { mcontext := wBits.bits(12, 0).asUInt }
    if parameter.enableSupervisor then
      when(writeSctx) { scontext := wBits.bits(31, 0).asUInt }

    val reqType = wBits.bits(63, 60).asUInt
    val supportedType = (reqType === 2.U(4)) | (reqType === 3.U(4)) |
      (reqType === 4.U(4)) | (reqType === 5.U(4)) | (reqType === 6.U(4)) | (reqType === 15.U(4))
    val parsedType      = supportedType.?(reqType, 15.U(4))
    val parsedMc        = (parsedType === 2.U(4)) | (parsedType === 6.U(4))
    val parsedDmode     = debugMode & wBits.bit(59)
    val nextSlotActive  = Array.ofDim[Referable[Bool]](n)
    val nextSlotPending = Array.ofDim[Referable[Bool]](n)

    for i <- 0 until n do
      val sel      = tselect === i.U(idxBits)
      val canWrite = sel & (debugMode | !tDmode(i))
      val writeT1  = csrWrite & (wAddr === 0x7a1.U(12)) & canWrite & (debugMode | !wBits.bit(59))
      val writeT2  = csrWrite & (wAddr === 0x7a2.U(12)) & canWrite
      val writeT3  = csrWrite & (wAddr === 0x7a3.U(12)) & canWrite

      val nextTy     = writeT1.?(parsedType, tType(i))
      val mcAct      = (wBits.bits(15, 12) === 1.B(4)) & parsedDmode & parameter.enableDebug.B
      val mcMatchRaw = wBits.bits(10, 7).asUInt
      val mcMatch    = (mcMatchRaw <= 3.U(4)).?(mcMatchRaw.asBits.bits(1, 0).asUInt, 0.U(2))
      val mcChain    = if i == n - 1 then false.B else wBits.bit(11) & isMc(i + 1) & (parsedDmode === tDmode(i + 1))

      val rawSz2 = (wBits.bits(22, 21) ## wBits.bits(17, 16)).asUInt
      val sz2Ok  = (rawSz2 === 0.U(4)) | (rawSz2 === 1.U(4)) | (rawSz2 === 2.U(4)) | (rawSz2 === 3.U(4)) | (rawSz2 === 5.U(4))
      val rawSz6 = wBits.bits(19, 16).asUInt
      val sz6Ok  = (rawSz6 === 0.U(4)) | (rawSz6 === 1.U(4)) | (rawSz6 === 2.U(4)) | (rawSz6 === 3.U(4)) | (rawSz6 === 5.U(4))

      val priv2  = ((0.B(2) ## wBits.bit(6).asBits ## wBits.bit(4).asBits ## wBits.bit(3).asBits) & privMask).asUInt
      val priv6  = ((wBits.bits(24, 23) ## wBits.bit(6).asBits ## wBits.bits(4, 3)) & privMask).asUInt
      val priv3  = ((wBits.bit(26).asBits ## wBits.bit(25).asBits ## wBits.bit(9).asBits ## wBits.bit(7).asBits ## wBits.bit(6).asBits) & privMask).asUInt
      val priv45 = ((wBits.bit(12).asBits ## wBits.bit(11).asBits ## wBits.bit(9).asBits ## wBits.bit(7).asBits ## wBits.bit(6).asBits) & privMask).asUInt

      val wrPriv = (parsedType === 2.U(4)).?(priv2, (parsedType === 6.U(4)).?(priv6,
        (parsedType === 3.U(4)).?(priv3, ((parsedType === 4.U(4)) | (parsedType === 5.U(4))).?(priv45, 0.U(5)))))
      val wrAcc  = parsedMc.?(wBits.bits(2, 0).asUInt, 0.U(3))
      val wrCnt  = (parsedType === 3.U(4)).?(wBits.bits(23, 10).asUInt, 0.U(14))
      val wrPend = (parsedType === 3.U(4)) & wBits.bit(8)

      val decCnt  = (tCount(i) - 1.U(14)).asBits.bits(13, 0).asUInt
      val rtCnt   = icountDec(i).?(decCnt, tCount(i))
      val nextCnt = writeT1.?(wrCnt, rtCnt)

      val clrPend      = io.commitTriggerFire & io.commitTriggerMask.asBits.bit(i)
      val nextPend     = writeT1.?(wrPend, (tPending(i) & !clrPend) | icountFireNow(i))
      val setIePend    = (itriggerFireNow(i) | etriggerFireNow(i)) & !tAction(i) & !trapDestM
      val nextTrapPend = !writeT1 & ((tTrapPending(i) & !clrPend) | setIePend)
      nextSlotPending(i) = nextPend | nextTrapPend

      val nextPriv  = writeT1.?(wrPriv, tPriv(i))
      val nextAcc   = writeT1.?(wrAcc, tAccess(i))
      val nextData2 = writeT2.?(wData, tdata2(i))

      val nextMsel = writeT3.?(wBits.bit(50), tMselect(i))
      val nextMval = writeT3.?(wBits.bits(63, 51).asUInt, tMvalue(i))
      val nextSsel = if parameter.enableSupervisor then writeT3.?(wBits.bits(1, 0) === 1.B(2), tSselect(i)) else false.B
      val nextSval = if parameter.enableSupervisor then writeT3.?(wBits.bits(33, 2).asUInt, tSvalue(i)) else 0.U(32)

      regCtxMatch(i) := (!nextMsel | (nextMcontext === nextMval)) &
        (if parameter.enableSupervisor then (!nextSsel | (nextScontext === nextSval)) else true.B)

      val armedMc = ((nextTy === 2.U(4)) | (nextTy === 6.U(4))) & (nextAcc =/= 0.U(3)) & (nextPriv =/= 0.U(5))
      val armedIc = (nextTy === 3.U(4)) & ((nextCnt =/= 0.U(14)) | nextPend) & (nextPriv =/= 0.U(5))
      val armedIe = ((nextTy === 4.U(4)) | (nextTy === 5.U(4))) & ((nextData2 =/= 0.U(64)) | nextTrapPend) & (nextPriv =/= 0.U(5))
      nextSlotActive(i) = armedMc | armedIc | armedIe

      when(io.commitTriggerFire & io.commitTriggerMask.asBits.bit(i)) { tHit(i) := true.B }
      when((itriggerFireNow(i) | etriggerFireNow(i)) & tAction(i)) { tHit(i) := true.B }
      tCount(i)       := nextCnt
      tPending(i)     := nextPend
      tTrapPending(i) := nextTrapPend

      when(writeT1) {
        if i > 0 then
          when(!parsedMc | (tDmode(i - 1) =/= parsedDmode)) { tChain(i - 1) := false.B }
        tType(i)   := parsedType
        tDmode(i)  := parsedDmode
        tHit(i)    := false.B
        tAction(i) := false.B
        tChain(i)  := false.B
        tMatch(i)  := 0.U(2)
        tSize(i)   := 0.U(3)
        tPriv(i)   := wrPriv
        tAccess(i) := wrAcc

        when(parsedType === 2.U(4)) {
          tHit(i)    := wBits.bit(20)
          tSize(i)   := sz2Ok.?(rawSz2.asBits.bits(2, 0).asUInt, 0.U(3))
          tAction(i) := mcAct
          tChain(i)  := mcChain
          tMatch(i)  := mcMatch
        }
        when(parsedType === 6.U(4)) {
          tHit(i)    := wBits.bit(22)
          tSize(i)   := sz6Ok.?(rawSz6.asBits.bits(2, 0).asUInt, 0.U(3))
          tAction(i) := mcAct
          tChain(i)  := mcChain
          tMatch(i)  := mcMatch
        }
        when(parsedType === 3.U(4)) {
          tHit(i)    := wBits.bit(24)
          tAction(i) := (wBits.bits(5, 0) === 1.B(6)) & parsedDmode & parameter.enableDebug.B
        }
        when((parsedType === 4.U(4)) | (parsedType === 5.U(4))) {
          tHit(i)    := wBits.bit(58)
          tAction(i) := (wBits.bits(5, 0) === 1.B(6)) & parsedDmode & parameter.enableDebug.B
        }
      }
      when(writeT2) {
        tdata2(i)    := wData
        napotMask(i) := computeNapotMask(wBits)
      }
      when(writeT3) {
        tMvalue(i)  := nextMval
        tMselect(i) := nextMsel
        tSvalue(i)  := nextSval
        tSselect(i) := nextSsel
      }

    regAnyActive := nextSlotActive.toSeq.reduce(_ | _)

    DitDahA3DebugFormal.triggers(
      parameter, io, tselect, tType, tDmode, tAction, tChain, tMatch, tPriv, tAccess,
      (0 until n).map(i => tPending(i) | tTrapPending(i)), tdata2, tMselect, tMvalue, tSselect, tSvalue,
      mcontext, scontext, regCtxMatch, mte, rawChain, isChain, rawMatch, mcFires,
      icountFireNow, etriggerFireNow, trapDestM, nextSlotPending.toSeq
    )
