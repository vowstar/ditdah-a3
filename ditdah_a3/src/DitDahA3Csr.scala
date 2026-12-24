// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

class DitDahA3CsrIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock = Flipped(Clock())
  val reset = Flipped(Reset())

  val hartId    = Flipped(UInt(64))
  val timeValue = Flipped(UInt(64))

  // 4-wide retire counter and commit-time FP accumulation.
  val retireCount   = Flipped(UInt(3))
  val retireFpDirty = Flipped(Bool())
  val retireFflags  = Flipped(UInt(5))

  // External interrupts.
  val irqTimer     = Flipped(Bool())
  val irqSoftware  = Flipped(Bool())
  val irqExternalM = Flipped(Bool())
  val irqExternalS = Flipped(Bool())

  // CSR read/write port.
  val readAddress  = Flipped(UInt(12))
  val readData     = Aligned(UInt(64))
  val rmwReadData  = Aligned(UInt(64))
  val legal        = Aligned(Bool())
  val writeLegal   = Aligned(Bool())
  val csrVirtual   = Aligned(Bool())
  val write        = Flipped(Bool())
  val writeAddress = Flipped(UInt(12))
  val writeData    = Flipped(UInt(64))

  // Trap entry and MRET/SRET control.
  val trap         = Flipped(Bool())
  val trapPc       = Flipped(UInt(64))
  val trapCause    = Flipped(UInt(64))
  val trapValue        = Flipped(UInt(64))
  val trapGuestAddr    = Flipped(UInt(64))
  val trapImplicitRead = Flipped(Bool())
  val trapHypMem       = Flipped(Bool())
  val mret         = Flipped(Bool())
  val sret         = Flipped(Bool())
  val mretLegal    = Aligned(Bool())
  val sretLegal    = Aligned(Bool())
  val trapTargetPc = Aligned(UInt(64))
  val retTargetPc  = Aligned(UInt(64))

  // Privilege, FP, translation, interrupt, and PMP state outputs.
  val privilege        = Aligned(UInt(2))
  val dataPrivilege    = Aligned(UInt(2))
  val virtualMode      = Aligned(Bool())
  val dataVirtualMode  = Aligned(Bool())
  val fpEnabled        = Aligned(Bool())
  val frm              = Aligned(UInt(3))
  val fflags           = Aligned(UInt(5))
  val satp             = Aligned(UInt(64))
  val vsatp            = Aligned(UInt(64))
  val hgatp            = Aligned(UInt(64))
  val sum              = Aligned(Bool())
  val mxr              = Aligned(Bool())
  val hsMxr            = Aligned(Bool())
  val pbmte            = Aligned(Bool())
  val hpbmte           = Aligned(Bool())
  val pmm              = Aligned(UInt(2))
  val hstatusSpvp      = Aligned(Bool())
  val hstatusHu        = Aligned(Bool())
  val vsSum            = Aligned(Bool())
  val vsMxr            = Aligned(Bool())
  val hypPmm           = Aligned(UInt(2))
  val tvm              = Aligned(Bool())
  val tw               = Aligned(Bool())
  val vtvm             = Aligned(Bool())
  val vtw              = Aligned(Bool())
  val guestTvmTrap     = Aligned(Bool())
  val guestSretTrap    = Aligned(Bool())
  val wfiLegal         = Aligned(Bool())
  val wfiVirtual       = Aligned(Bool())
  val wrsTimeout       = Aligned(Bool())
  val wrsVirtual       = Aligned(Bool())
  val cboInvalLegal    = Aligned(Bool())
  val cboInvalVirtual  = Aligned(Bool())
  val cboCleanLegal    = Aligned(Bool())
  val cboCleanVirtual  = Aligned(Bool())
  val cboZeroLegal     = Aligned(Bool())
  val cboZeroVirtual   = Aligned(Bool())
  val interruptPending = Aligned(Bool())
  val interruptCause   = Aligned(UInt(64))
  val wfiWake          = Aligned(Bool())
  val pmp              = Option.when(parameter.pmpEntries > 0)(Aligned(new PmpState(parameter)))
  val vecView          = Option.when(parameter.enableVector)(Aligned(new VectorCsrView(parameter)))
  val vecUpdate        = Option.when(parameter.enableVector)(Flipped(new VectorCsrUpdate(parameter)))
  val triggerCsr       = Option.when(parameter.debugTriggers > 0)(Aligned(new TriggerCsrPort))
  val rnmi             = Option.when(parameter.enableSmrnmi)(Flipped(Bool()))
  val rnmiTrap         = Option.when(parameter.enableSmrnmi)(Flipped(Bool()))
  val mnret            = Option.when(parameter.enableSmrnmi)(Flipped(Bool()))
  val mnretLegal       = Option.when(parameter.enableSmrnmi)(Aligned(Bool()))
  val rnmiPending      = Option.when(parameter.enableSmrnmi)(Aligned(Bool()))
  val rnmiTargetPc     = Option.when(parameter.enableSmrnmi)(Aligned(UInt(64)))
  val mnretTargetPc    = Option.when(parameter.enableSmrnmi)(Aligned(UInt(64)))
  val debugEnter       = Option.when(parameter.enableDebug)(Flipped(Bool()))
  val debugEnterPc     = Option.when(parameter.enableDebug)(Flipped(UInt(64)))
  val debugEnterCause  = Option.when(parameter.enableDebug)(Flipped(UInt(3)))
  val dret             = Option.when(parameter.enableDebug)(Flipped(Bool()))
  val debugMode        = Option.when(parameter.enableDebug)(Aligned(Bool()))
  val dretLegal        = Option.when(parameter.enableDebug)(Aligned(Bool()))
  val dpc              = Option.when(parameter.enableDebug)(Aligned(UInt(64)))
  val dcsrStep         = Option.when(parameter.enableDebug)(Aligned(Bool()))
  val dcsrEbreakM      = Option.when(parameter.enableDebug)(Aligned(Bool()))
  val dcsrEbreakS      = Option.when(parameter.enableDebug)(Aligned(Bool()))
  val dcsrEbreakU      = Option.when(parameter.enableDebug)(Aligned(Bool()))
  val dcsrEbreakVS     = Option.when(parameter.enableDebug)(Aligned(Bool()))
  val dcsrEbreakVU     = Option.when(parameter.enableDebug)(Aligned(Bool()))
  val dcsrStepIe       = Option.when(parameter.enableDebug)(Aligned(Bool()))

@generator
object DitDahA3Csr
    extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3CsrIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3Csr"

  private case class FpBundle(
    fs: Referable[UInt],
    vsFs: Option[Referable[UInt]],
    fcsr: Referable[UInt],
    fpEnabled: Referable[Bool],
    fpStatus: Referable[UInt],
    vsFpStatus: Referable[UInt]
  )

  private case class VecBundle(
    vs: Referable[UInt],
    vsVs: Option[Referable[UInt]],
    vstart: Referable[UInt],
    vxsat: Referable[Bool],
    vxrm: Referable[UInt],
    vl: Referable[UInt],
    vtype: Referable[UInt],
    vectorEnabled: Referable[Bool],
    vecStatus: Referable[UInt],
    vsVecStatus: Referable[UInt]
  )

  private case class CounterBundle(
    stimeExpired: Referable[Bool],
    vstimeExpired: Referable[Bool],
    stce: Referable[Bool],
    hstce: Option[Referable[Bool]],
    pbmte: Referable[Bool],
    hpbmte: Referable[Bool],
    mPmm: Referable[UInt],
    sPmm: Referable[UInt],
    hPmm: Referable[UInt],
    menvcfgFiom: Referable[Bool],
    senvcfgFiom: Option[Referable[Bool]],
    henvcfgFiom: Option[Referable[Bool]],
    overflowReq: Referable[Bool],
    virtualAccess: Referable[Bool]
  )

  private case class PmpRegs(
    config: Seq[Referable[UInt]],
    address: Seq[Referable[UInt]],
    napotMask: Seq[Referable[UInt]],
    torNonempty: Referable[UInt]
  )

  private def wireFpCsrs(
    parameter: DitDahA3Parameter,
    io: Interface[DitDahA3CsrIO],
    readAddr: Referable[UInt],
    writeAddr: Referable[UInt],
    csrWriteEn: Referable[Bool],
    virtualMode: Referable[Bool],
    readData: Wire[UInt],
    implementedLegal: Wire[Bool]
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope): FpBundle =
    val fs         = RegInit(0.U(2))
    val vsFs       = Option.when(parameter.enableHypervisor)(RegInit(0.U(2)))
    val fcsr       = RegInit(0.U(8))
    val fpStatus   = Wire(UInt(64))
    val vsFpStatus = Wire(UInt(64))
    val fpEnabled  = Wire(Bool())

    if parameter.enableF then
      fpStatus   := ((fs === 3.U(2)).asBits ## 0.B(48) ## fs.asBits ## 0.B(13)).asUInt
      vsFpStatus := ((vsFs.getOrElse(0.U(2)) === 3.U(2)).asBits ## 0.B(48) ## vsFs.getOrElse(0.U(2)).asBits ## 0.B(13)).asUInt
      fpEnabled  := (fs =/= 0.U(2)) & (!virtualMode | (vsFs.getOrElse(0.U(2)) =/= 0.U(2)))

      io.fpEnabled := fpEnabled
      io.frm       := fcsr.asBits.bits(7, 5).asUInt
      io.fflags    := fcsr.asBits.bits(4, 0).asUInt

      val statusWrite = csrWriteEn & ((writeAddr === 0x300.U(12)) |
        (parameter.enableSupervisor.B & (writeAddr === 0x100.U(12))))
      when(statusWrite) { fs := io.writeData.asBits.bits(14, 13).asUInt }
      vsFs.foreach { gfs =>
        when(csrWriteEn & (writeAddr === 0x200.U(12))) { gfs := io.writeData.asBits.bits(14, 13).asUInt }
      }

      // Commit-time FP dirty/flags accumulation (only when FP is enabled).
      when(io.retireFpDirty & fpEnabled) {
        fcsr := (fcsr.asBits.bits(7, 5) ## (fcsr.asBits.bits(4, 0) | io.retireFflags.asBits)).asUInt
        fs   := 3.U(2)
        vsFs.foreach(gfs => when(virtualMode) { gfs := 3.U(2) })
      }

      // CSR 0x001 (fflags), 0x002 (frm), 0x003 (fcsr).
      when(readAddr === 0x001.U(12)) {
        readData         := (0.B(59) ## fcsr.asBits.bits(4, 0)).asUInt
        implementedLegal := fpEnabled
      }
      when(readAddr === 0x002.U(12)) {
        readData         := (0.B(61) ## fcsr.asBits.bits(7, 5)).asUInt
        implementedLegal := fpEnabled
      }
      when(readAddr === 0x003.U(12)) {
        readData         := (0.B(56) ## fcsr.asBits).asUInt
        implementedLegal := fpEnabled
      }

      val fpCsrWr = csrWriteEn & fpEnabled
      when(fpCsrWr & (writeAddr === 0x001.U(12))) {
        fcsr := (fcsr.asBits.bits(7, 5) ## io.writeData.asBits.bits(4, 0)).asUInt
        fs   := 3.U(2)
        vsFs.foreach(gfs => when(virtualMode) { gfs := 3.U(2) })
      }
      when(fpCsrWr & (writeAddr === 0x002.U(12))) {
        fcsr := (io.writeData.asBits.bits(2, 0) ## fcsr.asBits.bits(4, 0)).asUInt
        fs   := 3.U(2)
        vsFs.foreach(gfs => when(virtualMode) { gfs := 3.U(2) })
      }
      when(fpCsrWr & (writeAddr === 0x003.U(12))) {
        fcsr := io.writeData.asBits.bits(7, 0).asUInt
        fs   := 3.U(2)
        vsFs.foreach(gfs => when(virtualMode) { gfs := 3.U(2) })
      }
    else
      fpStatus     := 0.U(64)
      vsFpStatus   := 0.U(64)
      fpEnabled    := false.B
      io.fpEnabled := false.B
      io.frm       := 0.U(3)
      io.fflags    := 0.U(5)

    FpBundle(fs, vsFs, fcsr, fpEnabled, fpStatus, vsFpStatus)

  private def wireVecCsrs(
    parameter: DitDahA3Parameter,
    io: Interface[DitDahA3CsrIO],
    readAddr: Referable[UInt],
    writeAddr: Referable[UInt],
    csrWriteEn: Referable[Bool],
    virtualMode: Referable[Bool],
    fp: FpBundle,
    readData: Wire[UInt],
    implementedLegal: Wire[Bool]
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope): VecBundle =
    val vs            = RegInit(0.U(2))
    val vsVs          = Option.when(parameter.enableHypervisor)(RegInit(0.U(2)))
    val vstart        = RegInit(0.U(parameter.vectorVstartBits))
    val vxsat         = RegInit(false.B)
    val vxrm          = RegInit(0.U(2))
    val vl            = RegInit(0.U(parameter.vectorVlBits))
    val vtype         = RegInit((BigInt(1) << 63).U(64))
    val vecStatus     = Wire(UInt(64))
    val vsVecStatus   = Wire(UInt(64))
    val vectorEnabled = Wire(Bool())

    if parameter.enableVector then
      vecStatus     := ((vs === 3.U(2)).asBits ## 0.B(52) ## vs.asBits ## 0.B(9)).asUInt
      vsVecStatus   := ((vsVs.getOrElse(0.U(2)) === 3.U(2)).asBits ## 0.B(52) ## vsVs.getOrElse(0.U(2)).asBits ## 0.B(9)).asUInt
      vectorEnabled := (vs =/= 0.U(2)) & (!virtualMode | (vsVs.getOrElse(0.U(2)) =/= 0.U(2)))

      val statusWrite = csrWriteEn & ((writeAddr === 0x300.U(12)) |
        (parameter.enableSupervisor.B & (writeAddr === 0x100.U(12))))
      when(statusWrite) { vs := io.writeData.asBits.bits(10, 9).asUInt }
      vsVs.foreach { gvs =>
        when(csrWriteEn & (writeAddr === 0x200.U(12))) { gvs := io.writeData.asBits.bits(10, 9).asUInt }
      }

      val view = io.vecView.get
      view.vstart        := vstart
      view.vxsat         := vxsat
      view.vxrm          := vxrm
      view.vl            := vl
      view.vtype         := vtype
      view.vlenb         := parameter.vectorVlenBytes.U(16)
      view.vsState       := virtualMode.?(vsVs.getOrElse(vs), vs)
      view.fsState       := virtualMode.?(fp.vsFs.getOrElse(fp.fs), fp.fs)
      view.fflags        := fp.fcsr.asBits.bits(4, 0).asUInt
      view.vectorEnabled := vectorEnabled
      view.fpEnabled     := fp.fpEnabled
      view.frm           := fp.fcsr.asBits.bits(7, 5).asUInt

      // Architectural vector CSR updates on commit/trap (gated by VS != Off).
      val upd = io.vecUpdate.get
      when(upd.valid & vectorEnabled) {
        when(upd.writeVtypeVl) {
          vl    := upd.nextVl
          vtype := upd.nextVtype
        }
        when(upd.writeVstart) { vstart := upd.nextVstart }
        when(upd.setVxsat) { vxsat := true.B }
        when(upd.setVsDirty) {
          vs := 3.U(2)
          vsVs.foreach(gvs => when(virtualMode) { gvs := 3.U(2) })
        }
      }

      // RVV 1.0 CSRs: 0x008 vstart, 0x009 vxsat, 0x00a vxrm, 0x00f vcsr, 0xc20 vl, 0xc21 vtype, 0xc22 vlenb.
      val vstartPad = 64 - parameter.vectorVstartBits
      val vlPad     = 64 - parameter.vectorVlBits
      when(readAddr === 0x008.U(12)) {
        readData         := (0.B(vstartPad) ## vstart.asBits).asUInt
        implementedLegal := vectorEnabled
      }
      when(readAddr === 0x009.U(12)) {
        readData         := (0.B(63) ## vxsat.asBits).asUInt
        implementedLegal := vectorEnabled
      }
      when(readAddr === 0x00a.U(12)) {
        readData         := (0.B(62) ## vxrm.asBits).asUInt
        implementedLegal := vectorEnabled
      }
      when(readAddr === 0x00f.U(12)) {
        readData         := (0.B(61) ## vxrm.asBits ## vxsat.asBits).asUInt
        implementedLegal := vectorEnabled
      }
      when(readAddr === 0xc20.U(12)) {
        readData         := (0.B(vlPad) ## vl.asBits).asUInt
        implementedLegal := vectorEnabled
      }
      when(readAddr === 0xc21.U(12)) {
        readData         := vtype
        implementedLegal := vectorEnabled
      }
      when(readAddr === 0xc22.U(12)) {
        readData         := parameter.vectorVlenBytes.U(64)
        implementedLegal := vectorEnabled
      }

      val vecCsrWr = csrWriteEn & vectorEnabled
      when(vecCsrWr & (writeAddr === 0x008.U(12))) {
        vstart := io.writeData.asBits.bits(parameter.vectorVstartBits - 1, 0).asUInt
        vs     := 3.U(2)
        vsVs.foreach(gvs => when(virtualMode) { gvs := 3.U(2) })
      }
      when(vecCsrWr & (writeAddr === 0x009.U(12))) {
        vxsat := io.writeData.asBits.bit(0)
        vs    := 3.U(2)
        vsVs.foreach(gvs => when(virtualMode) { gvs := 3.U(2) })
      }
      when(vecCsrWr & (writeAddr === 0x00a.U(12))) {
        vxrm := io.writeData.asBits.bits(1, 0).asUInt
        vs   := 3.U(2)
        vsVs.foreach(gvs => when(virtualMode) { gvs := 3.U(2) })
      }
      when(vecCsrWr & (writeAddr === 0x00f.U(12))) {
        vxsat := io.writeData.asBits.bit(0)
        vxrm  := io.writeData.asBits.bits(2, 1).asUInt
        vs    := 3.U(2)
        vsVs.foreach(gvs => when(virtualMode) { gvs := 3.U(2) })
      }
    else
      vecStatus     := 0.U(64)
      vsVecStatus   := 0.U(64)
      vectorEnabled := false.B

    VecBundle(vs, vsVs, vstart, vxsat, vxrm, vl, vtype, vectorEnabled, vecStatus, vsVecStatus)

  private val HpmCount = 8

  private def wireCountersAndEnv(
    parameter: DitDahA3Parameter,
    io: Interface[DitDahA3CsrIO],
    readAddr: Referable[UInt],
    writeAddr: Referable[UInt],
    csrWriteEn: Referable[Bool],
    privilege: Referable[UInt],
    virtualMode: Referable[Bool],
    debugStopCount: Referable[Bool],
    debugStopTime: Referable[Bool],
    readData: Wire[UInt],
    implementedLegal: Wire[Bool]
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope): CounterBundle =
    val hpmEn        = parameter.enableSscofpmf
    val cntMaskVal   = if hpmEn then ((BigInt(1) << (3 + HpmCount)) - 1) else BigInt(7)
    val inhMaskVal   = cntMaskVal & ~BigInt(2)
    val mcycle        = RegInit(0.U(64))
    val minstret      = RegInit(0.U(64))
    val mcountinhibit = RegInit(0.U(32)) // bit 0=CY, bit 2=IR, bits 3..10=HPM3..10
    val mcounteren    = RegInit(0.U(32)) // bit 0=CY, bit 1=TM, bit 2=IR, bits 3..10=HPM3..10
    val scounteren    = Option.when(parameter.enableSupervisor)(RegInit(0.U(32)))
    val hcounteren    = Option.when(parameter.enableHypervisor)(RegInit(0.U(32)))
    val htimedelta    = Option.when(parameter.enableHypervisor)(RegInit(0.U(64)))

    val hpmCounters  = Option.when(hpmEn)(Seq.fill(HpmCount)(RegInit(0.U(64))))
    val hpmSelectors = Option.when(hpmEn)(Seq.fill(HpmCount)(RegInit(0.U(5))))
    val filterBits   = if parameter.enableHypervisor then 5 else 3
    val hpmFilters   = Option.when(hpmEn)(Seq.fill(HpmCount)(RegInit(0.U(filterBits))))
    val hpmFlags     = Option.when(hpmEn)(Seq.fill(HpmCount)(RegInit(false.B)))
    val overflowReqR = Option.when(hpmEn)(RegInit(false.B))

    val stce        = RegInit(false.B)
    val hstce       = Option.when(parameter.enableHypervisor)(RegInit(false.B))
    val pbmte       = RegInit(false.B)
    val hpbmte      = Option.when(parameter.enableHypervisor)(RegInit(false.B))
    val mPmm        = RegInit(0.U(2))
    val sPmm        = Option.when(parameter.enableSupervisor)(RegInit(0.U(2)))
    val hPmm        = Option.when(parameter.enableHypervisor)(RegInit(0.U(2)))
    val menvcfgFiom = RegInit(false.B)
    val senvcfgFiom = Option.when(parameter.enableSupervisor)(RegInit(false.B))
    val henvcfgFiom = Option.when(parameter.enableHypervisor)(RegInit(false.B))
    val hasCbo      = parameter.enableZicbom || parameter.enableZicboz
    val mCboEn      = Option.when(hasCbo)(RegInit(0.U(4))) // [3]=CBZE, [2]=CBCFE, [1:0]=CBIE
    val sCboEn      = Option.when(parameter.enableSupervisor && hasCbo)(RegInit(0.U(4)))
    val hCboEn      = Option.when(parameter.enableHypervisor && hasCbo)(RegInit(0.U(4)))
    val stimecmp    = Option.when(parameter.enableSupervisor)(RegInit(((BigInt(1) << 64) - 1).U(64)))
    val vstimecmp   = Option.when(parameter.enableHypervisor)(RegInit(((BigInt(1) << 64) - 1).U(64)))

    val retireExt = (0.B(61) ## io.retireCount.asBits).asUInt
    when(!mcountinhibit.asBits.bit(0) & !debugStopCount) { mcycle := (mcycle + 1.U(64)).asBits.bits(63, 0).asUInt }
    when(!mcountinhibit.asBits.bit(2) & !debugStopCount) { minstret := (minstret + retireExt).asBits.bits(63, 0).asUInt }

    when(readAddr === 0xb00.U(12)) { readData := mcycle; implementedLegal := true.B }
    when(readAddr === 0xb02.U(12)) { readData := minstret; implementedLegal := true.B }
    when(csrWriteEn & (writeAddr === 0xb00.U(12))) { mcycle := io.writeData }
    when(csrWriteEn & (writeAddr === 0xb02.U(12))) { minstret := io.writeData }

    when(readAddr === 0x320.U(12)) {
      readData         := (0.B(32) ## mcountinhibit.asBits).asUInt
      implementedLegal := true.B
    }
    when(csrWriteEn & (writeAddr === 0x320.U(12))) {
      mcountinhibit := (io.writeData.asBits.bits(31, 0) & inhMaskVal.B(32)).asUInt
    }

    when(readAddr === 0x306.U(12)) { readData := (0.B(32) ## mcounteren.asBits).asUInt; implementedLegal := true.B }
    when(csrWriteEn & (writeAddr === 0x306.U(12))) { mcounteren := (io.writeData.asBits.bits(31, 0) & cntMaskVal.B(32)).asUInt }

    scounteren.foreach { sc =>
      when(readAddr === 0x106.U(12)) { readData := (0.B(32) ## sc.asBits).asUInt; implementedLegal := true.B }
      when(csrWriteEn & (writeAddr === 0x106.U(12))) { sc := (io.writeData.asBits.bits(31, 0) & cntMaskVal.B(32)).asUInt }
    }
    hcounteren.foreach { hc =>
      when(readAddr === 0x606.U(12)) { readData := (0.B(32) ## hc.asBits).asUInt; implementedLegal := true.B }
      when(csrWriteEn & (writeAddr === 0x606.U(12))) { hc := (io.writeData.asBits.bits(31, 0) & cntMaskVal.B(32)).asUInt }
    }
    htimedelta.foreach { td =>
      when(readAddr === 0x605.U(12)) { readData := td; implementedLegal := true.B }
      when(csrWriteEn & (writeAddr === 0x605.U(12))) { td := io.writeData }
    }

    // Zihpm + Sscofpmf: mhpmcounter3..31 (0xb03..0xb1f), mhpmevent3..31 (0x323..0x33f), scountovf (0xda0).
    if hpmEn then
      val hpms = hpmCounters.get
      val sels = hpmSelectors.get
      val flts = hpmFilters.get
      val flgs = hpmFlags.get
      val isExcEv = io.trap & !io.trapCause.asBits.bit(63)
      val isIrqEv = io.trap & io.trapCause.asBits.bit(63)
      val reqs = (0 until HpmCount).map { idx =>
        val fB = flts(idx).asBits
        val hostBlk = (privilege === 3.U(2)).?(fB.bit(filterBits - 1),
          (privilege === 1.U(2)).?(fB.bit(filterBits - 2), fB.bit(filterBits - 3)))
        val blk = if parameter.enableHypervisor then virtualMode.?((privilege === 1.U(2)).?(fB.bit(1), fB.bit(0)), hostBlk) else hostBlk
        val delta = Wire(UInt(3))
        delta := 0.U(3)
        when(sels(idx) === 1.U(5)) { delta := 1.U(3) }
        when(sels(idx) === 2.U(5)) { delta := io.retireCount }
        when(sels(idx) === 3.U(5)) { delta := io.trap.?(1.U(3), 0.U(3)) }
        when(sels(idx) === 4.U(5)) { delta := isExcEv.?(1.U(3), 0.U(3)) }
        when(sels(idx) === 5.U(5)) { delta := isIrqEv.?(1.U(3), 0.U(3)) }
        val sum65 = ((0.B(1) ## hpms(idx).asBits).asUInt + (0.B(62) ## delta.asBits).asUInt).asBits
        val wrCnt = csrWriteEn & (writeAddr === (0xb03 + idx).U(12))
        val wrEvt = csrWriteEn & (writeAddr === (0x323 + idx).U(12))
        val ovfReq = Wire(Bool())
        ovfReq := false.B
        when(!mcountinhibit.asBits.bit(idx + 3) & !debugStopCount & !blk & !wrCnt) {
          hpms(idx) := sum65.bits(63, 0).asUInt
          when(sum65.bit(64)) {
            flgs(idx) := true.B
            ovfReq := !flgs(idx) & !wrEvt
          }
        }
        when(wrCnt) { hpms(idx) := io.writeData }
        when(wrEvt) {
          val selIn = io.writeData.asBits.bits(4, 0).asUInt
          val hiZero = io.writeData.asBits.bits(57, 5) === 0.B(53)
          sels(idx) := (hiZero & (selIn <= 5.U(5))).?(selIn, 0.U(5))
          val fMask = if parameter.enableHypervisor then 31 else if parameter.enableSupervisor then 7 else 4
          flts(idx) := (io.writeData.asBits.bits(62, 63 - filterBits) & fMask.B(filterBits)).asUInt
          flgs(idx) := io.writeData.asBits.bit(63)
        }
        ovfReq
      }
      overflowReqR.get := reqs.map(r => r: Referable[Bool]).reduce(_ | _)
      // Read mhpmcounter3..31 and mhpmevent3..31 (11..31 read 0, writes ignored).
      when((readAddr >= 0xb03.U(12)) & (readAddr <= 0xb1f.U(12))) {
        readData         := 0.U(64)
        implementedLegal := true.B
        for idx <- 0 until HpmCount do
          when(readAddr === (0xb03 + idx).U(12)) { readData := hpms(idx) }
      }
      when((readAddr >= 0x323.U(12)) & (readAddr <= 0x33f.U(12))) {
        readData         := 0.U(64)
        implementedLegal := true.B
        for idx <- 0 until HpmCount do
          when(readAddr === (0x323 + idx).U(12)) {
            readData := (flgs(idx).asBits ## flts(idx).asBits ## 0.B(58 - filterBits) ## sels(idx).asBits).asUInt
          }
      }
      if parameter.enableSupervisor then
        val ovfBits = (0 until HpmCount).foldLeft[Referable[Bits]](0.B(32)) { (acc, idx) =>
          acc | flgs(idx).?((BigInt(1) << (idx + 3)).B(32), 0.B(32))
        }
        val ovfMask = (privilege === 3.U(2)).?(cntMaskVal.B(32), mcounteren.asBits) &
          virtualMode.?(hcounteren.map(_.asBits).getOrElse(0.B(32)), BigInt("ffffffff", 16).B(32))
        when(readAddr === 0xda0.U(12)) {
          readData         := (0.B(32) ## (ovfBits & ovfMask)).asUInt
          implementedLegal := true.B
        }

    def legalPmm(bits2: Referable[Bits])(using Block): Referable[UInt] =
      if !parameter.enableSsnpm then 0.U(2)
      else (bits2 === 1.B(2)).?(0.U(2), bits2.asUInt)

    // menvcfg (0x30a), senvcfg (0x10a), henvcfg (0x60a) including Zicbom/Zicboz CBIE/CBCFE/CBZE.
    val effPbmte  = parameter.enableSvpbmt.B & pbmte
    val effMPmm   = parameter.enableSsnpm.B.?(mPmm, 0.U(2))
    val effSPmm   = parameter.enableSsnpm.B.?(sPmm.getOrElse(0.U(2)), 0.U(2))
    val effHPmm   = parameter.enableSsnpm.B.?(hPmm.getOrElse(0.U(2)), 0.U(2))
    val effHpbmte = parameter.enableSvpbmt.B & hpbmte.getOrElse(false.B) & pbmte
    val cboMask4  = ((if parameter.enableZicboz then 8 else 0) | (if parameter.enableZicbom then 7 else 0)).B(4)
    def legalCboFields(w: Referable[Bits])(using Block): Referable[UInt] =
      val cbie = w.bits(5, 4)
      ((w.bits(7, 6) ## (cbie === 2.B(2)).?(0.B(2), cbie)) & cboMask4).asUInt

    val mCboBits = mCboEn.map(_.asBits).getOrElse(0.B(4))
    val sCboBits = sCboEn.map(_.asBits).getOrElse(0.B(4))
    val hCboBits = hCboEn.map(_.asBits).getOrElse(0.B(4))

    when(readAddr === 0x30a.U(12)) {
      readData         := (stce.asBits ## effPbmte.asBits ## 0.B(28) ## effMPmm.asBits ## 0.B(24) ## mCboBits ## 0.B(3) ## menvcfgFiom.asBits).asUInt
      implementedLegal := true.B
    }
    when(csrWriteEn & (writeAddr === 0x30a.U(12))) {
      stce        := io.writeData.asBits.bit(63)
      if parameter.enableSvpbmt then pbmte := io.writeData.asBits.bit(62)
      if parameter.enableSsnpm then mPmm   := legalPmm(io.writeData.asBits.bits(33, 32))
      mCboEn.foreach(_ := legalCboFields(io.writeData.asBits))
      menvcfgFiom := io.writeData.asBits.bit(0)
    }
    senvcfgFiom.foreach { sf =>
      when(readAddr === 0x10a.U(12)) {
        readData         := (0.B(30) ## effSPmm.asBits ## 0.B(24) ## sCboBits ## 0.B(3) ## sf.asBits).asUInt
        implementedLegal := true.B
      }
      when(csrWriteEn & (writeAddr === 0x10a.U(12))) {
        if parameter.enableSsnpm then sPmm.get := legalPmm(io.writeData.asBits.bits(33, 32))
        sCboEn.foreach(_ := legalCboFields(io.writeData.asBits))
        sf := io.writeData.asBits.bit(0)
      }
    }
    henvcfgFiom.foreach { hf =>
      val effHstce = hstce.get & stce
      when(readAddr === 0x60a.U(12)) {
        readData         := (effHstce.asBits ## effHpbmte.asBits ## 0.B(28) ## effHPmm.asBits ## 0.B(24) ## hCboBits ## 0.B(3) ## hf.asBits).asUInt
        implementedLegal := true.B
      }
      when(csrWriteEn & (writeAddr === 0x60a.U(12))) {
        hstce.get := io.writeData.asBits.bit(63) & stce
        if parameter.enableSvpbmt then hpbmte.get := io.writeData.asBits.bit(62) & pbmte
        if parameter.enableSsnpm then hPmm.get    := legalPmm(io.writeData.asBits.bits(33, 32))
        hCboEn.foreach(_ := legalCboFields(io.writeData.asBits))
        hf        := io.writeData.asBits.bit(0)
      }
    }

    // Zicbom / Zicboz legality and virtual-instruction trap outputs.
    if hasCbo then
      val isM = privilege === 3.U(2)
      val isS = privilege === 1.U(2)
      val mZero  = mCboBits.bit(3); val hZero  = hCboBits.bit(3); val sZero  = sCboBits.bit(3)
      val mClean = mCboBits.bit(2); val hClean = hCboBits.bit(2); val sClean = sCboBits.bit(2)
      val mInv   = mCboBits.bits(1, 0) =/= 0.B(2)
      val hInv   = hCboBits.bits(1, 0) =/= 0.B(2)
      val sInv   = sCboBits.bits(1, 0) =/= 0.B(2)
      val zAllow = isM | (mZero & (!virtualMode | hZero) & (isS | sZero))
      val cAllow = isM | (mClean & (!virtualMode | hClean) & (isS | sClean))
      val iAllow = isM | (mInv & (!virtualMode | hInv) & (isS | sInv))
      io.cboZeroLegal    := zAllow
      io.cboZeroVirtual  := virtualMode & mZero & !zAllow
      io.cboCleanLegal   := cAllow
      io.cboCleanVirtual := virtualMode & mClean & !cAllow
      io.cboInvalLegal   := iAllow
      io.cboInvalVirtual := virtualMode & mInv & !iAllow
    else
      io.cboZeroLegal    := false.B; io.cboZeroVirtual  := false.B
      io.cboCleanLegal   := false.B; io.cboCleanVirtual := false.B
      io.cboInvalLegal   := false.B; io.cboInvalVirtual := false.B

    // Unprivileged read-only shadows: cycle(0xc00), time(0xc01), instret(0xc02), hpmcounter3..31(0xc03..0xc1f).
    // Register timeValue (frozen when dcsr.stoptime in Debug Mode), guestTime, and Sstc expiries.
    val timeValueReg = RegInit(0.U(64))
    when(!debugStopTime) { timeValueReg := io.timeValue }
    val guestTimeReg = Option.when(parameter.enableHypervisor)(RegInit(0.U(64)))
    guestTimeReg.foreach { gt =>
      gt := (timeValueReg + htimedelta.get).asBits.bits(63, 0).asUInt
    }
    val effTime       = virtualMode.?(guestTimeReg.getOrElse(timeValueReg), timeValueReg)
    val virtualAccess = Wire(Bool())
    virtualAccess := false.B
    val cntSlot       = readAddr.asBits.bits(4, 0).asUInt
    val mCntAllow     = (mcounteren >> cntSlot).asBits.bit(0)
    val sCntAllow     = (privilege =/= 0.U(2)) | scounteren.map(sc => (sc >> cntSlot).asBits.bit(0)).getOrElse(true.B)
    val hCntAllow     = !virtualMode | hcounteren.map(hc => (hc >> cntSlot).asBits.bit(0)).getOrElse(true.B)
    val shadowLegal   = (privilege === 3.U(2)) | (mCntAllow & sCntAllow & hCntAllow)
    val isShadowCnt   = (readAddr.asBits.bits(11, 5) === (0xc00 >> 5).B(7)) &
      (if hpmEn then true.B else (cntSlot <= 2.U(5)))
    when(isShadowCnt) {
      readData := 0.U(64)
      when(cntSlot === 0.U(5)) { readData := mcycle }
      when(cntSlot === 1.U(5)) { readData := effTime }
      when(cntSlot === 2.U(5)) { readData := minstret }
      hpmCounters.foreach { hpms =>
        for idx <- 0 until HpmCount do
          when(cntSlot === (3 + idx).U(5)) { readData := hpms(idx) }
      }
      implementedLegal := shadowLegal
      virtualAccess    := virtualMode & mCntAllow & (!hCntAllow | !sCntAllow)
    }

    // Sstc: stimecmp (0x14d) and vstimecmp (0x24d).
    val stimeExpiredReg  = Option.when(parameter.enableSupervisor)(RegInit(false.B))
    val vstimeExpiredReg = Option.when(parameter.enableHypervisor)(RegInit(false.B))

    stimecmp.foreach { stc =>
      val stcAllow = (privilege === 3.U(2)) | ((privilege === 1.U(2)) & stce & mcounteren.asBits.bit(1))
      when(readAddr === 0x14d.U(12)) { readData := stc; implementedLegal := stcAllow }
      when(csrWriteEn & (writeAddr === 0x14d.U(12)) & stcAllow) { stc := io.writeData }
      stimeExpiredReg.get := stce & (timeValueReg >= stc)
    }
    vstimecmp.foreach { vstc =>
      val hostQual  = stce & mcounteren.asBits.bit(1)
      val guestQual = (privilege === 1.U(2)) & hostQual & hstce.get & hcounteren.get.asBits.bit(1)
      val vstcAllow = virtualMode.?(guestQual, (privilege === 3.U(2)) | hostQual)
      when(readAddr === 0x24d.U(12)) {
        readData         := vstc
        implementedLegal := vstcAllow
        virtualAccess    := virtualMode & hostQual & !guestQual
      }
      when(csrWriteEn & (writeAddr === 0x24d.U(12)) & vstcAllow) { vstc := io.writeData }
      vstimeExpiredReg.get := stce & hstce.get & (guestTimeReg.get >= vstc)
    }

    val stimeExpired: Referable[Bool]  = stimeExpiredReg.map(r => stce & r).getOrElse(false.B)
    val vstimeExpired: Referable[Bool] = vstimeExpiredReg.map(r => stce & hstce.get & r).getOrElse(false.B)

    CounterBundle(
      stimeExpired, vstimeExpired, stce, hstce, effPbmte, effHpbmte, effMPmm, effSPmm, effHPmm,
      menvcfgFiom, senvcfgFiom, henvcfgFiom, overflowReqR.getOrElse(false.B), virtualAccess
    )

  private def wirePmpCsrs(
    parameter: DitDahA3Parameter,
    io: Interface[DitDahA3CsrIO],
    readAddr: Referable[UInt],
    writeAddr: Referable[UInt],
    csrWriteEn: Referable[Bool],
    readData: Wire[UInt],
    implementedLegal: Wire[Bool]
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope): Option[PmpRegs] =
    if parameter.pmpEntries == 0 then None
    else
      val n           = parameter.pmpEntries
      val width       = parameter.physicalAddressBits - 2
      val maskWidth   = width + 1
      val allOnesMask = ((BigInt(1) << maskWidth) - 1).U(maskWidth)

      val config      = Seq.fill(n)(RegInit(0.U(6))) // {L[5], A[4:3], X[2], W[1], R[0]}
      val address     = Seq.fill(n)(RegInit(0.U(width)))
      val napotMask   = Seq.fill(n)(RegInit(allOnesMask))
      val torNonempty = RegInit(0.U(n))
      val anyActive   = RegInit(false.B)

      val encoded = config.map(c => (c.asBits.bits(5, 5) ## 0.B(2) ## c.asBits.bits(4, 0)).asUInt)
      val pmpOut  = io.pmp.get
      pmpOut.config      := encoded.reverse.map(_.asBits).reduce(_ ## _).asUInt
      pmpOut.address     := address.reverse.map(_.asBits).reduce(_ ## _).asUInt
      pmpOut.napotMask   := napotMask.reverse.map(_.asBits).reduce(_ ## _).asUInt
      pmpOut.torNonempty := torNonempty
      pmpOut.anyActive   := anyActive

      // RV64 even pmpcfg0/2/4/6..14 (0x3a0..0x3ae even) and pmpaddr0..63 (0x3b0..0x3ef).
      val cfgCsr  = (readAddr.asBits.bits(11, 4) === 0x3a.B(8)) & !readAddr.asBits.bit(0)
      val addrCsr = (readAddr >= 0x3b0.U(12)) & (readAddr < 0x3f0.U(12))
      when(cfgCsr | addrCsr) { implementedLegal := true.B }

      // Readback for each 64-bit pmpcfg register (pads with 0 when n == 4).
      val numCfgRegs = (n + 7) / 8
      for g <- 0 until numCfgRegs do
        val csrAddr = 0x3a0 + g * 2
        val bytes = (0 until 8).map { slot =>
          val idx = g * 8 + slot
          if idx < n then encoded(idx).asBits else 0.B(8)
        }
        when(readAddr === csrAddr.U(12)) {
          readData := bytes.reverse.reduce(_ ## _).asUInt
        }

      val nextCfg  = Wire(Vec(n, UInt(6)))
      val nextAddr = Wire(Vec(n, UInt(width)))
      val wrCfg    = Wire(Vec(n, Bool()))
      val wrAddr   = Wire(Vec(n, Bool()))

      val padAddrBits = 64 - width
      for i <- 0 until n do
        val slot   = i % 8
        val cfgCsrAddr = 0x3a0 + (i / 8) * 2
        val locked = config(i).asBits.bit(5)
        val predLocked =
          if i + 1 == n then false.B
          else config(i + 1).asBits.bit(5) & (config(i + 1).asBits.bits(4, 3) === 1.B(2))

        when(readAddr === (0x3b0 + i).U(12)) {
          readData := (0.B(padAddrBits) ## address(i).asBits).asUInt
        }

        val wCfg  = csrWriteEn & (writeAddr === cfgCsrAddr.U(12)) & !locked
        val wAddr = csrWriteEn & (writeAddr === (0x3b0 + i).U(12)) & !locked & !predLocked
        val rawByte = io.writeData.asBits.bits(slot * 8 + 7, slot * 8)
        // Reserved R=0, W=1 cleared to R=0, W=0 per RISC-V spec.
        val newCfg  = (rawByte.bits(7, 7) ## (rawByte.bits(4, 0) & rawByte.bit(0).?(31.B(5), 29.B(5)))).asUInt
        val newAddr = io.writeData.asBits.bits(width - 1, 0).asUInt

        wrCfg(i)    := wCfg
        wrAddr(i)   := wAddr
        nextCfg(i)  := wCfg.?(newCfg, config(i))
        nextAddr(i) := wAddr.?(newAddr, address(i))

        when(wCfg) { config(i) := newCfg }
        when(wAddr) { address(i) := newAddr }
        when(wCfg | wAddr) {
          napotMask(i) := DitDahA3Pmp.napotCmpMask(0.B(1) ## nextAddr(i).asBits, nextCfg(i).asBits.bit(3)).asUInt
        }

      val anyWrAddr = (0 until n).map[Referable[Bool]](wrAddr(_)).reduce(_ | _)
      val anyWrCfg  = (0 until n).map[Referable[Bool]](wrCfg(_)).reduce(_ | _)
      when(anyWrAddr) {
        torNonempty := (0 until n).reverse
          .map { i =>
            val ne = if i == 0 then nextAddr(0) =/= 0.U(width) else nextAddr(i - 1) < nextAddr(i)
            ne.asBits
          }
          .reduce(_ ## _)
          .asUInt
      }
      when(anyWrCfg) {
        anyActive := (0 until n)
          .map[Referable[Bool]](i => nextCfg(i).asBits.bit(5) | (nextCfg(i).asBits.bits(4, 3) =/= 0.B(2)))
          .reduce(_ | _)
      }

      Some(PmpRegs(config, address, napotMask, torNonempty))

  private case class IrqFormalSignals(
    mip: Referable[Bits],
    swSeip: Referable[Bool],
    hvip: Option[Referable[UInt]]
  )

  private def wireInterrupts(
    parameter: DitDahA3Parameter,
    io: Interface[DitDahA3CsrIO],
    readAddr: Referable[UInt],
    writeAddr: Referable[UInt],
    csrWriteEn: Referable[Bool],
    privilege: Referable[UInt],
    virtualMode: Referable[Bool],
    status: Referable[UInt],
    vsstatus: Option[Referable[UInt]],
    mideleg: Option[Referable[UInt]],
    hideleg: Option[Referable[UInt]],
    counters: CounterBundle,
    irqGate: Referable[Bool],
    readData: Wire[UInt],
    rmwReadData: Wire[UInt],
    implementedLegal: Wire[Bool]
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope, Seq[LayerTree]): IrqFormalSignals =
    val lcofiMask = if parameter.enableSscofpmf then 0x2000 else 0
    val supportedMask = 0x888 |
      (if parameter.enableSupervisor then 0x222 else 0) |
      (if parameter.enableHypervisor then 0x444 else 0) |
      lcofiMask
    val mie   = RegInit(0.U(14))
    val swMip = Option.when(parameter.enableSupervisor)(RegInit(0.U(3))) // [2]=SEIP, [1]=STIP, [0]=SSIP
    val hvip  = Option.when(parameter.enableHypervisor)(RegInit(0.U(14)))
    val ovfPend = Option.when(parameter.enableSscofpmf)(RegInit(false.B))

    val mLevels = 0.B(2) ## io.irqExternalM.asBits ## 0.B(3) ## io.irqTimer.asBits ## 0.B(3) ## io.irqSoftware.asBits ## 0.B(3)
    val swSeipBit = Wire(Bool())
    swSeipBit := false.B
    val sLevels = swMip match
      case Some(sw) =>
        val swB  = sw.asBits
        val stip = counters.stce.?(counters.stimeExpired, swB.bit(1))
        val seip = swB.bit(2) | io.irqExternalS
        swSeipBit := swB.bit(2)
        0.B(4) ## seip.asBits ## 0.B(3) ## stip.asBits ## 0.B(3) ## swB.bits(0, 0) ## 0.B(1)
      case None => 0.B(14)
    val hLevels = hvip.map(_.asBits).getOrElse(0.B(14)) |
      counters.vstimeExpired.?(0x040.B(14), 0.B(14))
    val lLevels = ovfPend.map(p => p.asBits ## 0.B(13)).getOrElse(0.B(14))
    val mip     = mLevels | sLevels | hLevels | lLevels
    val mipRmw  = mip.bits(13, 10) ## swSeipBit.asBits ## mip.bits(8, 0)

    val delegM    = mideleg.map(_.asBits.bits(13, 0)).getOrElse(0.B(14))
    val sCsrMask  = delegM & (if parameter.enableHypervisor then 0x2bbb.B(14) else 0x3fff.B(14))
    val delegH    = hideleg.map(_.asBits.bits(13, 0)).getOrElse(0.B(14))
    val active    = mie.asBits & mip
    val mPending  = active & (delegM ^ 0x3fff.B(14))
    val sPending  = active & delegM & (delegH ^ 0x3fff.B(14))
    val vsPending = active & delegM & delegH

    val mEnabled = ((privilege =/= 3.U(2)) | status.asBits.bit(3)) & (mPending =/= 0.B(14))
    val sEnabled = parameter.enableSupervisor.B &
      (virtualMode | (privilege === 0.U(2)) | ((privilege === 1.U(2)) & status.asBits.bit(1))) &
      (sPending =/= 0.B(14))
    val vsEnabled = virtualMode &
      ((privilege === 0.U(2)) | vsstatus.map(_.asBits.bit(1)).getOrElse(false.B)) &
      (vsPending =/= 0.B(14))

    // Priority (lowest to highest): LCOFI(13), VSTI(6), VSSI(2), VSEI(10), STI(5), SSI(1), SEI(9), MTI(7), MSI(3), MEI(11).
    def pickCause(bits: Referable[Bits])(using Block): Referable[UInt] =
      Seq(13, 6, 2, 10, 5, 1, 9, 7, 3, 11).foldLeft[Referable[UInt]](BigInt("8000000000000007", 16).U(64)) { (acc, b) =>
        bits.bit(b).?((BigInt("8000000000000000", 16) | b).U(64), acc)
      }

    io.interruptPending := (mEnabled | sEnabled | vsEnabled) & irqGate
    io.interruptCause   := mEnabled.?(pickCause(mPending), sEnabled.?(pickCause(sPending), pickCause(vsPending)))
    io.wfiWake          := active =/= 0.B(14)

    // CSR reads: mie(0x304), mip(0x344), sie(0x104), sip(0x144), hie(0x604), hip(0x644), hvip(0x645),
    // vsie(0x204), vsip(0x244), hgeie(0x607), hgeip(0xe12).
    when(readAddr === 0x304.U(12)) { readData := (0.B(50) ## mie.asBits).asUInt; implementedLegal := true.B }
    when(readAddr === 0x344.U(12)) {
      readData         := (0.B(50) ## mip).asUInt
      rmwReadData      := (0.B(50) ## mipRmw).asUInt
      implementedLegal := true.B
    }
    if parameter.enableSupervisor then
      when(readAddr === 0x104.U(12)) { readData := (0.B(50) ## (mie.asBits & sCsrMask)).asUInt; implementedLegal := true.B }
      when(readAddr === 0x144.U(12)) { readData := (0.B(50) ## (mip & sCsrMask)).asUInt; implementedLegal := true.B }
    if parameter.enableHypervisor then
      when(readAddr === 0x604.U(12)) { readData := (0.B(50) ## (mie.asBits & 0x444.B(14))).asUInt; implementedLegal := true.B }
      when(readAddr === 0x644.U(12)) { readData := (0.B(50) ## (mip & 0x444.B(14))).asUInt; implementedLegal := true.B }
      when(readAddr === 0x645.U(12)) { readData := (0.B(50) ## hvip.get.asBits).asUInt; implementedLegal := true.B }
      when(readAddr === 0x204.U(12)) { readData := (0.B(50) ## ((mie.asBits & delegH) >> 1.U)).asUInt; implementedLegal := true.B }
      when(readAddr === 0x244.U(12)) { readData := (0.B(50) ## ((mip & delegH) >> 1.U)).asUInt; implementedLegal := true.B }
      when((readAddr === 0x607.U(12)) | (readAddr === 0xe12.U(12))) { readData := 0.U(64); implementedLegal := true.B }

    // CSR writes.
    when(csrWriteEn & (writeAddr === 0x304.U(12))) {
      mie := (io.writeData.asBits.bits(13, 0) & supportedMask.B(14)).asUInt
    }
    if parameter.enableSupervisor then
      when(csrWriteEn & (writeAddr === 0x104.U(12))) {
        mie := ((mie.asBits & (sCsrMask ^ 0x3fff.B(14))) |
          (io.writeData.asBits.bits(13, 0) & sCsrMask & supportedMask.B(14))).asUInt
      }
      val sw = swMip.get
      when(csrWriteEn & (writeAddr === 0x344.U(12))) {
        val nextStip = counters.stce.?(sw.asBits.bits(1, 1), io.writeData.asBits.bits(5, 5))
        sw := (io.writeData.asBits.bits(9, 9) ## nextStip ## io.writeData.asBits.bits(1, 1)).asUInt
      }
      when(csrWriteEn & (writeAddr === 0x144.U(12)) & delegM.bit(1)) {
        sw := (sw.asBits.bits(2, 1) ## io.writeData.asBits.bits(1, 1)).asUInt
      }
    if parameter.enableHypervisor then
      when(csrWriteEn & (writeAddr === 0x604.U(12))) {
        mie := ((mie.asBits & 0x3bbb.B(14)) | (io.writeData.asBits.bits(13, 0) & 0x444.B(14))).asUInt
      }
      when(csrWriteEn & (writeAddr === 0x204.U(12))) {
        mie := ((mie.asBits & (delegH ^ 0x3fff.B(14))) | ((io.writeData.asBits.bits(12, 0) ## 0.B(1)) & delegH)).asUInt
      }
      val hv = hvip.get
      when(csrWriteEn & (writeAddr === 0x645.U(12))) {
        hv := (io.writeData.asBits.bits(13, 0) & 0x444.B(14)).asUInt
      }
      when(csrWriteEn & ((writeAddr === 0x344.U(12)) | (writeAddr === 0x644.U(12)))) {
        hv := ((hv.asBits & 0x440.B(14)) | (io.writeData.asBits.bits(13, 0) & 0x004.B(14))).asUInt
      }
      when(csrWriteEn & (writeAddr === 0x244.U(12)) & delegH.bit(2)) {
        hv := ((hv.asBits & 0x440.B(14)) | (0.B(11) ## io.writeData.asBits.bits(1, 1) ## 0.B(2))).asUInt
      }
    ovfPend.foreach { op =>
      val nextOp = Wire(Bool())
      nextOp := op
      when(csrWriteEn & ((writeAddr === 0x344.U(12)) | (parameter.enableSupervisor.B & (writeAddr === 0x144.U(12)) & delegM.bit(13)))) {
        nextOp := io.writeData.asBits.bit(13)
      }
      op := nextOp | counters.overflowReq
    }
    IrqFormalSignals(mip, swSeipBit, hvip)

  private def wireFormal(
    parameter: DitDahA3Parameter,
    io: Interface[DitDahA3CsrIO],
    privilege: Referable[UInt],
    virtualMode: Referable[Bool],
    status: Referable[UInt],
    fp: FpBundle,
    vec: VecBundle,
    counters: CounterBundle,
    irqSig: IrqFormalSignals,
    hgatp: Option[Referable[UInt]],
    pmpOpt: Option[PmpRegs],
    supervisorTrap: Referable[Bool],
    readAddr: Referable[UInt]
  )(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope, Seq[LayerTree]): Unit =
    val n = parameter.pmpEntries

    // Mutually exclusive control pulses and valid 4-wide retire count.
    DitDahA3Formal.assume(parameter):
      DitDahA3Formal.assumeActive(!(io.trap & io.mret), "csr_assume_no_trap_mret")
      DitDahA3Formal.assumeActive(!(io.trap & io.sret), "csr_assume_no_trap_sret")
      DitDahA3Formal.assumeActive(!(io.mret & io.sret), "csr_assume_no_mret_sret")
      val extraCtrl = io.rnmiTrap.getOrElse(false.B) | io.mnret.getOrElse(false.B) |
        io.debugEnter.getOrElse(false.B) | io.dret.getOrElse(false.B)
      DitDahA3Formal.assumeActive(!(io.write & (io.trap | io.mret | io.sret | extraCtrl)), "csr_assume_no_write_ctrl")
      if parameter.enableSmrnmi then
        val rnmiT = io.rnmiTrap.get
        val mnr   = io.mnret.get
        DitDahA3Formal.assumeActive(!(rnmiT & (io.trap | io.mret | io.sret | mnr)), "csr_assume_no_rnmi_overlap")
        DitDahA3Formal.assumeActive(!(mnr & (io.trap | io.mret | io.sret)), "csr_assume_no_mnret_overlap")
      if parameter.enableDebug then
        val dEnt = io.debugEnter.get
        val drt  = io.dret.get
        DitDahA3Formal.assumeActive(!(dEnt & (io.trap | io.mret | io.sret | drt)), "csr_assume_no_debug_enter_overlap")
        DitDahA3Formal.assumeActive(!(drt & (io.trap | io.mret | io.sret)), "csr_assume_no_dret_overlap")
      DitDahA3Formal.assumeActive(io.retireCount <= 4.U(3), "csr_assume_retire_le4")

    DitDahA3Formal.safety(parameter):
      val hasPrev  = RegInit(false.B)
      val prevTrap = RegInit(false.B)
      val prevFs   = RegInit(0.U(2))
      val prevFcsr = RegInit(0.U(8))
      hasPrev  := true.B
      prevTrap := io.trap
      prevFs   := fp.fs
      prevFcsr := fp.fcsr

      // Privilege mode always in {U(0), S(1), M(3)}, never reserved 2.
      DitDahA3Formal.assertActive(privilege =/= 2.U(2), "csr_priv_valid")
      // Virtualization bit V is never active in M-mode.
      DitDahA3Formal.assertActive(!(virtualMode & (privilege === 3.U(2))), "csr_virt_never_in_m")
      // mstatus.MPP is always a legal privilege encoding {0, 1, 3}.
      DitDahA3Formal.assertActive(status.asBits.bits(12, 11) =/= 2.B(2), "csr_mpp_valid")
      // Trap entry transitions to M-mode or S-mode, never U-mode.
      DitDahA3Formal.assertActive(
        !(hasPrev & prevTrap) | ((privilege === 3.U(2)) | (privilege === 1.U(2))),
        "csr_trap_never_to_u"
      )
      // When mstatus.FS == 0, FP CSR writes and retire FP accumulation cannot modify fcsr.
      if parameter.enableF then
        DitDahA3Formal.assertActive(
          !(hasPrev & (prevFs === 0.U(2))) | (fp.fcsr === prevFcsr),
          "csr_fs_off_blocks_fp_write"
        )
        val isFpAddr = (io.readAddress === 1.U(12)) | (io.readAddress === 2.U(12)) | (io.readAddress === 3.U(12))
        DitDahA3Formal.assertActive(!((fp.fs === 0.U(2)) & isFpAddr) | !io.legal, "csr_fs_off_illegal_read")

      // When mstatus.VS == 0, vector CSR accesses trap and vector CSR state cannot change.
      if parameter.enableVector then
        val prevVs     = RegInit(0.U(2))
        val prevVstart = RegInit(0.U(parameter.vectorVstartBits))
        val prevVxsat  = RegInit(false.B)
        val prevVxrm   = RegInit(0.U(2))
        val prevVl     = RegInit(0.U(parameter.vectorVlBits))
        val prevVtype  = RegInit((BigInt(1) << 63).U(64))
        prevVs     := vec.vs
        prevVstart := vec.vstart
        prevVxsat  := vec.vxsat
        prevVxrm   := vec.vxrm
        prevVl     := vec.vl
        prevVtype  := vec.vtype
        val vecUnchanged = (vec.vstart === prevVstart) & (vec.vxsat === prevVxsat) & (vec.vxrm === prevVxrm) &
          (vec.vl === prevVl) & (vec.vtype === prevVtype)
        DitDahA3Formal.assertActive(!(hasPrev & (prevVs === 0.U(2))) | vecUnchanged, "csr_vs_off_blocks_vec_write")
        val isVecRoAddr = (io.readAddress === 0xc20.U(12)) | (io.readAddress === 0xc21.U(12)) | (io.readAddress === 0xc22.U(12))
        val isVecAddr = (io.readAddress === 0x008.U(12)) | (io.readAddress === 0x009.U(12)) |
          (io.readAddress === 0x00a.U(12)) | (io.readAddress === 0x00f.U(12)) | isVecRoAddr
        DitDahA3Formal.assertActive(!((vec.vs === 0.U(2)) & isVecAddr) | !io.legal, "csr_vs_off_illegal_read")
        DitDahA3Formal.assertActive(!isVecRoAddr | !io.writeLegal, "csr_vec_ro_no_write")

      // Interrupt / Sstc / Hypervisor CSR WARL and RMW invariants.
      if parameter.enableSupervisor then
        DitDahA3Formal.assertActive(!io.irqExternalS | irqSig.mip.bit(9), "csr_seip_hw_sets_pending")
        DitDahA3Formal.assertActive(
          !(readAddr === 0x344.U(12)) | (io.rmwReadData.asBits.bit(9) === irqSig.swSeip),
          "csr_seip_rmw_hides_hw"
        )
      if parameter.enableHypervisor then
        irqSig.hvip.foreach { hv =>
          DitDahA3Formal.assertActive((hv.asBits & 0x3bbb.B(14)) === 0.B(14), "csr_hvip_warl_mask")
        }
        counters.hstce.foreach { hst =>
          DitDahA3Formal.assertActive(!(!counters.stce & counters.vstimeExpired), "csr_menvcfg_stce_zero_masks_vstip")
          DitDahA3Formal.assertActive(!(!hst & counters.vstimeExpired), "csr_sstc_vstip_masked_by_henvcfg_stce")
        }
        hgatp.foreach { hg =>
          val m4 = hg.asBits.bits(63, 60)
          val legalM = (m4 === 0.B(4)) | (m4 === 8.B(4)) | ((parameter.virtualAddressBits == 48).B & (m4 === 9.B(4)))
          DitDahA3Formal.assertActive(legalM, "csr_hgatp_legal_mode")
        }

      // Locked PMP entries (and TOR predecessor of a locked TOR entry) remain immutable.
      pmpOpt.foreach { p =>
        val w           = parameter.physicalAddressBits - 2
        val prevPmpCfg  = Seq.tabulate(n)(_ => RegInit(0.U(6)))
        val prevPmpAddr = Seq.tabulate(n)(_ => RegInit(0.U(w)))
        for i <- 0 until n do
          prevPmpCfg(i)  := p.config(i)
          prevPmpAddr(i) := p.address(i)
        for i <- 0 until n do
          val wasLocked = prevPmpCfg(i).asBits.bit(5)
          DitDahA3Formal.assertActive(
            !(hasPrev & wasLocked) | ((p.config(i) === prevPmpCfg(i)) & (p.address(i) === prevPmpAddr(i))),
            s"csr_pmp_lock_immutable_$i"
          )
          if i + 1 < n then
            val nextLockedTor = prevPmpCfg(i + 1).asBits.bit(5) & (prevPmpCfg(i + 1).asBits.bits(4, 3) === 1.B(2))
            DitDahA3Formal.assertActive(
              !(hasPrev & nextLockedTor) | (p.address(i) === prevPmpAddr(i)),
              s"csr_pmp_tor_pred_immutable_$i"
            )
          val expMask = DitDahA3Pmp.napotCmpMask(0.B(1) ## p.address(i).asBits, p.config(i).asBits.bit(3))
          DitDahA3Formal.assertActive(p.napotMask(i).asBits === expMask, s"csr_pmp_mask_consistent_$i")
          val expTorNe = if i == 0 then p.address(0) =/= 0.U(w) else p.address(i - 1) < p.address(i)
          DitDahA3Formal.assertActive(p.torNonempty.asBits.bit(i) === expTorNe, s"csr_pmp_tor_consistent_$i")
      }

    DitDahA3Formal.cover(parameter):
      val covHasPrev  = RegInit(false.B)
      val covTrap     = RegInit(false.B)
      val covSupTrap  = RegInit(false.B)
      val covMret     = RegInit(false.B)
      val covSret     = RegInit(false.B)
      val covPriv     = RegInit(3.U(2))
      val covWr       = RegInit(false.B)
      val covWrAddr   = RegInit(0.U(12))
      covHasPrev := true.B
      covTrap    := io.trap
      covSupTrap := supervisorTrap
      covMret    := io.mret & io.mretLegal
      covSret    := io.sret & io.sretLegal
      covPriv    := privilege
      covWr      := io.write
      covWrAddr  := io.writeAddress

      // M-mode trap entry from non-M mode.
      DitDahA3Formal.coverActive(covHasPrev & covTrap & !covSupTrap & (covPriv =/= 3.U(2)) & (privilege === 3.U(2)), "cov_csr_m_trap")
      // S-delegated trap entry from U-mode.
      if parameter.enableSupervisor then
        DitDahA3Formal.coverActive(covHasPrev & covTrap & covSupTrap & (covPriv === 0.U(2)) & (privilege === 1.U(2)), "cov_csr_s_deleg_trap")
        DitDahA3Formal.coverActive(covHasPrev & covMret & (privilege =/= 3.U(2)), "cov_csr_mret")
        DitDahA3Formal.coverActive(covHasPrev & covSret & (privilege === 0.U(2)), "cov_csr_sret")
      pmpOpt.foreach { p =>
        val w          = parameter.physicalAddressBits - 2
        val covPmpCfg0 = RegInit(0.U(6))
        val covPmpAdr0 = RegInit(0.U(w))
        covPmpCfg0 := p.config(0)
        covPmpAdr0 := p.address(0)
        DitDahA3Formal.coverActive(
          covHasPrev & covPmpCfg0.asBits.bit(5) & covWr & (covWrAddr === 0x3b0.U(12)) & (p.address(0) === covPmpAdr0),
          "cov_csr_pmp_lock"
        )
      }
      if parameter.enableF then
        DitDahA3Formal.coverActive((fp.fs === 3.U(2)) & (fp.fcsr.asBits.bits(4, 0) =/= 0.B(5)), "cov_csr_fp_dirty")
      if parameter.enableVector then
        DitDahA3Formal.coverActive((vec.vs === 3.U(2)) & vec.vxsat, "cov_csr_vec_dirty")
        DitDahA3Formal.coverActive(
          (vec.vs =/= 0.U(2)) & !vec.vtype.asBits.bit(63) & (vec.vl =/= 0.U(parameter.vectorVlBits)),
          "cov_csr_vec_vtype_vl"
        )

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3CsrIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val alignment = if parameter.enableC then 1 else 2

    // Core privilege and status registers.
    val privReg   = Option.when(parameter.enableSupervisor)(RegInit(3.U(2)))
    val privilege = privReg.getOrElse(3.U(2))
    val virtReg   = Option.when(parameter.enableHypervisor)(RegInit(false.B))
    val virtualMode = virtReg.getOrElse(false.B)
    val status    = RegInit(0.U(64))
    val hstatus   = Option.when(parameter.enableHypervisor)(RegInit(0.U(64)))
    val vsstatus  = Option.when(parameter.enableHypervisor)(RegInit(0.U(64)))
    val debugModeReg = Option.when(parameter.enableDebug)(RegInit(false.B))
    val debugMode    = debugModeReg.getOrElse(false.B)
    val nmieReg      = Option.when(parameter.enableSmrnmi)(RegInit(false.B))
    val nmie         = nmieReg.getOrElse(true.B)
    val rnmiTrapIn   = io.rnmiTrap.getOrElse(false.B)
    val mnretIn      = io.mnret.getOrElse(false.B)
    val debugEnterIn = io.debugEnter.getOrElse(false.B)
    val dretIn       = io.dret.getOrElse(false.B)

    val debugStopCountWire = Wire(Bool()); debugStopCountWire := false.B
    val debugStopTimeWire  = Wire(Bool()); debugStopTimeWire  := false.B
    val rnmiPendingWire    = Wire(Bool()); rnmiPendingWire    := false.B
    io.privilege     := privilege
    io.virtualMode   := virtualMode
    io.tvm           := status.asBits.bit(20)
    io.tw            := status.asBits.bit(21)
    io.vtvm          := hstatus.map(_.asBits.bit(20)).getOrElse(false.B)
    io.vtw           := hstatus.map(_.asBits.bit(21)).getOrElse(false.B)
    val hostWfiLegal = if parameter.enableSupervisor then
      (privilege === 3.U(2)) | ((privilege === 1.U(2)) & !status.asBits.bit(21))
    else true.B
    val guestWfiTrap = virtualMode & !status.asBits.bit(21) &
      ((privilege === 0.U(2)) | hstatus.map(_.asBits.bit(21)).getOrElse(false.B))
    io.wfiLegal   := hostWfiLegal & !guestWfiTrap
    io.wfiVirtual := guestWfiTrap
    val wrsGuestTo = virtualMode & !status.asBits.bit(21) & hstatus.map(_.asBits.bit(21)).getOrElse(false.B)
    io.wrsTimeout := ((privilege =/= 3.U(2)) & status.asBits.bit(21)) | wrsGuestTo
    io.wrsVirtual := wrsGuestTo
    val effMprv      = status.asBits.bit(17) & nmie
    val mprvDataPriv = status.asBits.bits(12, 11).asUInt
    io.dataPrivilege := (if parameter.enableSupervisor then ((privilege === 3.U(2)) & effMprv).?(mprvDataPriv, privilege) else 3.U(2))
    val dataVirt =
      if parameter.enableHypervisor then
        ((privilege === 3.U(2)) & effMprv & (mprvDataPriv =/= 3.U(2))).?(status.asBits.bit(39), virtualMode)
      else false.B
    io.dataVirtualMode := dataVirt

    // Virtualization S->VS address aliasing when V == 1.
    val readAddr  = Wire(UInt(12))
    val writeAddr = Wire(UInt(12))
    readAddr  := io.readAddress
    writeAddr := io.writeAddress
    if parameter.enableHypervisor then
      for addr <- Seq(0x100, 0x104, 0x105, 0x140, 0x141, 0x142, 0x143, 0x144, 0x14d, 0x180) do
        when(virtualMode & (io.readAddress === addr.U(12))) { readAddr := (addr + 0x100).U(12) }
        when(virtualMode & (io.writeAddress === addr.U(12))) { writeAddr := (addr + 0x100).U(12) }

    // Access legality checks (read and write paths).
    val reqPrivR = io.readAddress.asBits.bits(9, 8).asUInt
    val privAllowedR = debugMode | (
      if parameter.enableHypervisor then
        ((reqPrivR === 2.U(2)) & !virtualMode & (privilege =/= 0.U(2))) | (reqPrivR <= privilege)
      else reqPrivR <= privilege
    )
    val hostTvmR = !debugMode & parameter.enableSupervisor.B & !virtualMode &
      ((io.readAddress === 0x180.U(12)) | (parameter.enableHypervisor.B & (io.readAddress === 0x680.U(12)))) &
      (privilege === 1.U(2)) & status.asBits.bit(20)
    val guestTvmR = !debugMode & virtualMode & (io.readAddress === 0x180.U(12)) & hstatus.map(_.asBits.bit(20)).getOrElse(false.B)

    val reqPrivW = io.writeAddress.asBits.bits(9, 8).asUInt
    val privAllowedW = debugMode | (
      if parameter.enableHypervisor then
        ((reqPrivW === 2.U(2)) & !virtualMode & (privilege =/= 0.U(2))) | (reqPrivW <= privilege)
      else reqPrivW <= privilege
    )
    val hostTvmW = !debugMode & parameter.enableSupervisor.B & !virtualMode &
      ((io.writeAddress === 0x180.U(12)) | (parameter.enableHypervisor.B & (io.writeAddress === 0x680.U(12)))) &
      (privilege === 1.U(2)) & status.asBits.bit(20)
    val guestTvmW  = !debugMode & virtualMode & (io.writeAddress === 0x180.U(12)) & hstatus.map(_.asBits.bit(20)).getOrElse(false.B)
    val writeNotRo = io.writeAddress.asBits.bits(11, 10) =/= 3.B(2)
    val csrWriteEn = io.write & privAllowedW & writeNotRo & !hostTvmW & !guestTvmW &
      !io.trap & !io.mret & !io.sret & !rnmiTrapIn & !mnretIn & !debugEnterIn & !dretIn

    val readData         = Wire(UInt(64))
    val rmwReadData      = Wire(UInt(64))
    val implementedLegal = Wire(Bool())
    readData         := 0.U(64)
    rmwReadData      := readData
    implementedLegal := false.B

    // Subsystems: FP, Vector, Counters/Envcfg, PMP.
    val fp       = wireFpCsrs(parameter, io, readAddr, writeAddr, csrWriteEn, virtualMode, readData, implementedLegal)
    val vec      = wireVecCsrs(parameter, io, readAddr, writeAddr, csrWriteEn, virtualMode, fp, readData, implementedLegal)
    val counters = wireCountersAndEnv(
      parameter, io, readAddr, writeAddr, csrWriteEn, privilege, virtualMode,
      debugStopCountWire, debugStopTimeWire, readData, implementedLegal
    )
    val pmpOpt   = wirePmpCsrs(parameter, io, readAddr, writeAddr, csrWriteEn, readData, implementedLegal)

    // Machine ID CSRs (0x301 misa, 0xf11..0xf15).
    val misaBits = Seq(
      0  -> parameter.enableA,
      1  -> parameter.enableBitManip,
      2  -> parameter.enableC,
      3  -> parameter.enableD,
      5  -> parameter.enableF,
      7  -> parameter.enableHypervisor,
      8  -> true,
      12 -> parameter.enableM,
      18 -> parameter.enableSupervisor,
      20 -> parameter.enableSupervisor,
      21 -> parameter.enableVector
    ).foldLeft(BigInt(2) << 62) { case (acc, (bit, en)) => if en then acc.setBit(bit) else acc }
    when(readAddr === 0x301.U(12)) { readData := misaBits.U(64); implementedLegal := true.B }
    for idAddr <- Seq(0xf11, 0xf12, 0xf13, 0xf15) do
      when(readAddr === idAddr.U(12)) { readData := 0.U(64); implementedLegal := true.B }
    when(readAddr === 0xf14.U(12)) { readData := io.hartId; implementedLegal := true.B }

    // Delegation and trap-handling registers.
    val medeleg   = Option.when(parameter.enableSupervisor)(RegInit(0.U(64)))
    val mideleg   = Option.when(parameter.enableSupervisor)(RegInit((if parameter.enableHypervisor then 0x1444 else 0).U(64)))
    val hedeleg   = Option.when(parameter.enableHypervisor)(RegInit(0.U(64)))
    val hideleg   = Option.when(parameter.enableHypervisor)(RegInit(0.U(64)))
    val mtvec     = RegInit(0.U(64))
    val mscratch  = RegInit(0.U(64))
    val mepc      = RegInit(0.U(64))
    val mcause    = RegInit(0.U(64))
    val mtval     = RegInit(0.U(64))
    val stvec     = Option.when(parameter.enableSupervisor)(RegInit(0.U(64)))
    val sscratch  = Option.when(parameter.enableSupervisor)(RegInit(0.U(64)))
    val sepc      = Option.when(parameter.enableSupervisor)(RegInit(0.U(64)))
    val scause    = Option.when(parameter.enableSupervisor)(RegInit(0.U(64)))
    val stval     = Option.when(parameter.enableSupervisor)(RegInit(0.U(64)))
    val satp      = Option.when(parameter.enableSupervisor)(RegInit(0.U(64)))
    val vstvec    = Option.when(parameter.enableHypervisor)(RegInit(0.U(64)))
    val vsscratch = Option.when(parameter.enableHypervisor)(RegInit(0.U(64)))
    val vsepc     = Option.when(parameter.enableHypervisor)(RegInit(0.U(64)))
    val vscause   = Option.when(parameter.enableHypervisor)(RegInit(0.U(64)))
    val vstval    = Option.when(parameter.enableHypervisor)(RegInit(0.U(64)))
    val vsatp     = Option.when(parameter.enableHypervisor)(RegInit(0.U(64)))
    val hgatp     = Option.when(parameter.enableHypervisor)(RegInit(0.U(64)))
    val htval     = Option.when(parameter.enableHypervisor)(RegInit(0.U(64)))
    val htinst    = Option.when(parameter.enableHypervisor)(RegInit(0.U(64)))
    val mtval2    = Option.when(parameter.enableHypervisor)(RegInit(0.U(64)))
    val mtinst    = Option.when(parameter.enableHypervisor)(RegInit(0.U(64)))

    io.satp   := satp.getOrElse(0.U(64))
    io.vsatp  := vsatp.getOrElse(0.U(64))
    io.hgatp  := hgatp.getOrElse(0.U(64))
    io.sum    := dataVirt.?(vsstatus.map(_.asBits.bit(18)).getOrElse(false.B), status.asBits.bit(18))
    io.mxr    := dataVirt.?(vsstatus.map(_.asBits.bit(19)).getOrElse(false.B), status.asBits.bit(19))
    io.hsMxr  := status.asBits.bit(19)
    io.pbmte  := counters.pbmte
    io.hpbmte := counters.hpbmte
    val effDataPmm = Wire(UInt(2))
    effDataPmm := 0.U(2)
    when(io.dataPrivilege === 1.U(2)) { effDataPmm := dataVirt.?(counters.hPmm, counters.mPmm) }
    when(io.dataPrivilege === 0.U(2)) { effDataPmm := counters.sPmm }
    val dataMxr = status.asBits.bit(19) | (dataVirt & vsstatus.map(_.asBits.bit(19)).getOrElse(false.B))
    val hypMxr  = status.asBits.bit(19) | vsstatus.map(_.asBits.bit(19)).getOrElse(false.B)
    io.pmm := dataMxr.?(0.U(2), effDataPmm)
    val hSpvp = hstatus.map(_.asBits.bit(8)).getOrElse(false.B)
    val hupmm = hstatus.map(_.asBits.bits(49, 48).asUInt).getOrElse(0.U(2))
    val rawHypPmm = hSpvp.?(counters.hPmm, (privilege === 0.U(2)).?(hupmm, counters.sPmm))
    io.hstatusSpvp := hSpvp
    io.hstatusHu   := hstatus.map(_.asBits.bit(9)).getOrElse(false.B)
    io.vsSum       := vsstatus.map(_.asBits.bit(18)).getOrElse(false.B)
    io.vsMxr       := vsstatus.map(_.asBits.bit(19)).getOrElse(false.B)
    io.hypPmm      := hypMxr.?(0.U(2), rawHypPmm)

    // Interrupt subsystem.
    val irqSig = wireInterrupts(
      parameter, io, readAddr, writeAddr, csrWriteEn, privilege, virtualMode,
      status, vsstatus, mideleg, hideleg, counters, nmie & !debugMode, readData, rmwReadData, implementedLegal
    )

    // Standard trap/scratch CSR read & write.
    val trapCsrs: Seq[(Int, Reg[UInt], Int)] =
      Seq((0x305, mtvec, 1), (0x340, mscratch, 0), (0x341, mepc, 2), (0x342, mcause, 0), (0x343, mtval, 0)) ++
        (if parameter.enableSupervisor then
           Seq((0x105, stvec.get, 1), (0x140, sscratch.get, 0), (0x141, sepc.get, 2), (0x142, scause.get, 0), (0x143, stval.get, 0))
         else Seq.empty) ++
        (if parameter.enableHypervisor then
           Seq(
             (0x205, vstvec.get, 1), (0x240, vsscratch.get, 0), (0x241, vsepc.get, 2), (0x242, vscause.get, 0), (0x243, vstval.get, 0),
             (0x643, htval.get, 0), (0x64a, htinst.get, 0), (0x34b, mtval2.get, 0), (0x34a, mtinst.get, 0)
           )
         else Seq.empty)
    for (addr, reg, kind) <- trapCsrs do
      when(readAddr === addr.U(12)) { readData := reg; implementedLegal := true.B }
      when(csrWriteEn & (writeAddr === addr.U(12))) {
        if kind == 1 then
          // *tvec: 4-byte aligned base, WARL mode bit 1 masked to 0 (Direct=0 or Vectored=1).
          reg := (io.writeData.asBits.bits(63, 2) ## 0.B(1) ## io.writeData.asBits.bits(0, 0)).asUInt
        else if kind == 2 then
          reg := (io.writeData.asBits.bits(63, alignment) ## 0.B(alignment)).asUInt
        else reg := io.writeData
      }

    // Address translation CSRs (satp, vsatp, hgatp) preserving ASID / VMID.
    val ppnMask  = (BigInt(1) << (parameter.physicalAddressBits - 12)) - 1
    val asidMask = (BigInt(1) << parameter.asidBits) - 1
    val vmidMask = (BigInt(1) << parameter.vmidBits) - 1
    def legalAtpWrite(curr: Referable[UInt], isHgatp: Boolean)(using Block): Referable[UInt] =
      if parameter.virtualAddressBits == 0 then 0.U(64)
      else
        val reqMode  = io.writeData.asBits.bits(63, 60)
        val okSv39   = reqMode === 8.B(4)
        val okSv48   = (parameter.virtualAddressBits == 48).B & (reqMode === 9.B(4))
        val modeOk   = (reqMode === 0.B(4)) | okSv39 | okSv48
        val pMask    = if isHgatp then ppnMask & ~BigInt(3) else ppnMask
        val ppn      = io.writeData.asBits.bits(43, 0) & pMask.B(44)
        val tagField =
          if isHgatp then 0.B(2) ## (io.writeData.asBits.bits(57, 44) & vmidMask.B(14))
          else io.writeData.asBits.bits(59, 44) & asidMask.B(16)
        modeOk.?((reqMode ## tagField ## ppn).asUInt, curr)

    satp.foreach { r =>
      when(readAddr === 0x180.U(12)) { readData := r; implementedLegal := true.B }
      when(csrWriteEn & (writeAddr === 0x180.U(12))) { r := legalAtpWrite(r, isHgatp = false) }
    }
    vsatp.foreach { r =>
      when(readAddr === 0x280.U(12)) { readData := r; implementedLegal := true.B }
      when(csrWriteEn & (writeAddr === 0x280.U(12))) { r := legalAtpWrite(r, isHgatp = false) }
    }
    hgatp.foreach { r =>
      when(readAddr === 0x680.U(12)) { readData := r; implementedLegal := true.B }
      when(csrWriteEn & (writeAddr === 0x680.U(12))) { r := legalAtpWrite(r, isHgatp = true) }
    }

    // mstatus (0x300), sstatus (0x100), medeleg (0x302), mideleg (0x303).
    val fixedMstatus = if parameter.enableSupervisor then BigInt("a00000000", 16) else BigInt(0x1800)
    when(readAddr === 0x300.U(12)) {
      readData         := (status.asBits | fixedMstatus.B(64) | fp.fpStatus.asBits | vec.vecStatus.asBits).asUInt
      implementedLegal := true.B
    }
    when(csrWriteEn & (writeAddr === 0x300.U(12))) {
      if parameter.enableSupervisor then
        val mpp = io.writeData.asBits.bits(12, 11)
        val legalMpp = (mpp === 3.B(2)).?(0x1800.B(64), (mpp === 1.B(2)).?(0x0800.B(64), 0.B(64)))
        val wMask = BigInt(0x7e01aa) | (if parameter.enableHypervisor then BigInt(3) << 38 else BigInt(0))
        status := ((io.writeData.asBits & wMask.B(64)) | legalMpp).asUInt
      else status := (io.writeData.asBits & 0x88.B(64)).asUInt
    }

    if parameter.enableSupervisor then
      val sStatusMask = BigInt(0xc0122)
      when(readAddr === 0x100.U(12)) {
        readData         := ((status.asBits & sStatusMask.B(64)) | BigInt("200000000", 16).B(64) | fp.fpStatus.asBits | vec.vecStatus.asBits).asUInt
        implementedLegal := true.B
      }
      when(csrWriteEn & (writeAddr === 0x100.U(12))) {
        status := ((status.asBits & (BigInt("ffffffffffffffff", 16) ^ sStatusMask).B(64)) |
          (io.writeData.asBits & sStatusMask.B(64))).asUInt
      }
      val medelegMask = BigInt(0xb3ff) | (if parameter.enableHypervisor then BigInt(0xf00400) else BigInt(0))
      val midelegMask = BigInt(0x222) | (if parameter.enableSscofpmf then BigInt(0x2000) else BigInt(0))
      val midelegFix  = if parameter.enableHypervisor then BigInt(0x1444) else BigInt(0)
      when(readAddr === 0x302.U(12)) { readData := medeleg.get; implementedLegal := true.B }
      when(csrWriteEn & (writeAddr === 0x302.U(12))) { medeleg.get := (io.writeData.asBits & medelegMask.B(64)).asUInt }
      when(readAddr === 0x303.U(12)) { readData := (mideleg.get.asBits | midelegFix.B(64)).asUInt; implementedLegal := true.B }
      when(csrWriteEn & (writeAddr === 0x303.U(12))) {
        mideleg.get := ((io.writeData.asBits & midelegMask.B(64)) | midelegFix.B(64)).asUInt
      }

    // H-mode status/delegation CSRs: hstatus(0x600), hedeleg(0x602), hideleg(0x603), vsstatus(0x200).
    if parameter.enableHypervisor then
      val hCsrs = Seq(
        (0x602, hedeleg.get, BigInt(0xcb1ff), BigInt(0), false),
        (0x603, hideleg.get, BigInt(0x444), BigInt(0), false),
        (0x200, vsstatus.get, BigInt(0xc0122), BigInt(2) << 32, true)
      )
      when(readAddr === 0x600.U(12)) {
        readData         := (hstatus.get.asBits | (BigInt(2) << 32).B(64)).asUInt
        implementedLegal := true.B
      }
      when(csrWriteEn & (writeAddr === 0x600.U(12))) {
        val rawHupmm = io.writeData.asBits.bits(49, 48)
        val legalHupmm = if parameter.enableSsnpm then (rawHupmm === 1.B(2)).?(0.B(2), rawHupmm) else 0.B(2)
        hstatus.get := ((io.writeData.asBits & BigInt(0x7003c0).B(64)) | (0.B(14) ## legalHupmm ## 0.B(48))).asUInt
      }
      for (addr, reg, wMask, fixed, addFp) <- hCsrs do
        when(readAddr === addr.U(12)) {
          val fpBits = if addFp then (fp.vsFpStatus.asBits | vec.vsVecStatus.asBits) else 0.B(64)
          readData         := (reg.asBits | fixed.B(64) | fpBits).asUInt
          implementedLegal := true.B
        }
        when(csrWriteEn & (writeAddr === addr.U(12))) {
          reg := (io.writeData.asBits & wMask.B(64)).asUInt
        }

    // Smstateen / Sstateen: mstateen0..3 (0x30c..0x30f), hstateen0..3 (0x60c..0x60f), sstateen0..3 (0x10c..0x10f).
    val machineStateAllowed    = Wire(Bool()); machineStateAllowed    := true.B
    val hypervisorStateAllowed = Wire(Bool()); hypervisorStateAllowed := true.B
    if parameter.enableSmstateen && parameter.enableSupervisor then
      val ctxCtrl = parameter.debugTriggers > 0
      def stW(idx: Int): Int = if idx != 0 then 1 else if ctxCtrl then 7 else 2
      val mStateen = Seq.tabulate(4)(k => RegInit(0.U(stW(k))))
      val hStateen = Option.when(parameter.enableHypervisor)(Seq.tabulate(4)(k => RegInit(0.U(stW(k)))))
      for idx <- 0 until 4 do
        val bits = stW(idx)
        val mReg = mStateen(idx)
        val hReg = hStateen.map(_(idx))
        val hEff = hReg.map(_.asBits & mReg.asBits).getOrElse(0.B(bits))
        val flds = io.writeData.asBits.bits(63, 64 - bits)
        val wrVal = if bits == 7 then flds & 0x61.B(7) else flds
        when(readAddr === (0x30c + idx).U(12)) { readData := (mReg.asBits ## 0.B(64 - bits)).asUInt; implementedLegal := true.B }
        when(csrWriteEn & (writeAddr === (0x30c + idx).U(12))) { mReg := wrVal.asUInt }
        when(readAddr === (0x10c + idx).U(12)) { readData := 0.U(64); implementedLegal := true.B }
        if parameter.enableHypervisor then
          when(readAddr === (0x60c + idx).U(12)) { readData := (hEff ## 0.B(64 - bits)).asUInt; implementedLegal := true.B }
          when(csrWriteEn & (writeAddr === (0x60c + idx).U(12))) { hReg.get := (wrVal & mReg.asBits).asUInt }
        when((io.readAddress === (0x10c + idx).U(12)) | (parameter.enableHypervisor.B & (io.readAddress === (0x60c + idx).U(12)))) {
          machineStateAllowed := debugMode | (privilege === 3.U(2)) | mReg.asBits.bit(bits - 1)
          hypervisorStateAllowed := debugMode | !virtualMode | (io.readAddress =/= (0x10c + idx).U(12)) | hEff.bit(bits - 1)
        }
      when((io.readAddress === 0x10a.U(12)) | (parameter.enableHypervisor.B & (io.readAddress === 0x60a.U(12)))) {
        val envBit = stW(0) - 2
        val hEnvOk = hStateen.map(_(0).asBits.bit(envBit)).getOrElse(true.B)
        machineStateAllowed := debugMode | (privilege === 3.U(2)) | mStateen(0).asBits.bit(envBit)
        hypervisorStateAllowed := debugMode | !virtualMode | (io.readAddress =/= 0x10a.U(12)) | (mStateen(0).asBits.bit(envBit) & hEnvOk)
      }
      if ctxCtrl then
        when((io.readAddress === 0x5a8.U(12)) | (parameter.enableHypervisor.B & (io.readAddress === 0x6a8.U(12)))) {
          val hCtxOk = hStateen.map(_(0).asBits.bit(0)).getOrElse(true.B)
          machineStateAllowed := debugMode | (privilege === 3.U(2)) | mStateen(0).asBits.bit(0)
          hypervisorStateAllowed := debugMode | !virtualMode | (io.readAddress =/= 0x5a8.U(12)) | (mStateen(0).asBits.bit(0) & hCtxOk)
        }

    // Trap delegation, vector calculation, and MRET/SRET return.
    val isIrqTrap = io.trapCause.asBits.bit(63)
    val causeLow6 = io.trapCause.asBits.bits(5, 0).asUInt
    val supervisorTrap =
      if parameter.enableSupervisor then
        val delegReg = isIrqTrap.?(mideleg.get, medeleg.get)
        (privilege =/= 3.U(2)) & (io.trapCause.asBits.bits(62, 6) === 0.B(57)) & (delegReg >> causeLow6).asBits.bit(0)
      else false.B
    val guestTrap =
      if parameter.enableHypervisor then
        val hDeleg = isIrqTrap.?(hideleg.get, hedeleg.get)
        virtualMode & supervisorTrap & (hDeleg >> causeLow6).asBits.bit(0)
      else false.B

    val rawTvec =
      if parameter.enableSupervisor then
        supervisorTrap.?(guestTrap.?(vstvec.getOrElse(0.U(64)), stvec.get), mtvec)
      else mtvec
    val effCauseForVec = (guestTrap & isIrqTrap).?((io.trapCause - 1.U(64)).asBits.bits(5, 0), io.trapCause.asBits.bits(5, 0))
    val tvecBase       = (rawTvec.asBits.bits(63, 2) ## 0.B(2)).asUInt
    val tvecOffset     = (0.B(56) ## effCauseForVec ## 0.B(2)).asUInt
    val tvecVectored   = isIrqTrap & (rawTvec.asBits.bits(1, 0) === 1.B(2))
    io.trapTargetPc := tvecVectored.?((tvecBase + tvecOffset).asBits.bits(63, 0).asUInt, tvecBase)

    io.retTargetPc := (if parameter.enableSupervisor then io.sret.?(virtualMode.?(vsepc.getOrElse(0.U(64)), sepc.get), mepc) else mepc)

    val mretLegal = privilege === 3.U(2)
    val hostSretLegal =
      if parameter.enableSupervisor then (privilege === 3.U(2)) | ((privilege === 1.U(2)) & !status.asBits.bit(22))
      else false.B
    val guestSretIllegal = virtualMode & ((privilege === 0.U(2)) | hstatus.map(_.asBits.bit(22)).getOrElse(false.B))
    val sretLegal        = virtualMode.?(!guestSretIllegal, hostSretLegal)
    io.mretLegal     := mretLegal
    io.sretLegal     := sretLegal
    io.guestTvmTrap  := guestTvmR
    io.guestSretTrap := guestSretIllegal

    // SRET update.
    if parameter.enableSupervisor then
      when(io.sret & sretLegal & !io.trap) {
        val retStat = virtualMode.?(vsstatus.getOrElse(0.U(64)), status).asBits
        privReg.get := retStat.bit(8).?(1.U(2), 0.U(2))
        val popped = ((retStat & BigInt("fffffffffffdfedd", 16).B(64)) |
          retStat.bit(5).?(0x22.B(64), 0x20.B(64))).asUInt
        when(!virtualMode) { status := popped }
        if parameter.enableHypervisor then
          when(virtualMode) {
            vsstatus.get := popped
            status       := (status.asBits & BigInt("fffffffffffdffff", 16).B(64)).asUInt
          }.otherwise {
            virtReg.get := hstatus.get.asBits.bit(7)
            hstatus.get := (hstatus.get.asBits & BigInt("ffffffffffffff7f", 16).B(64)).asUInt
          }
      }

    // MRET update.
    when(io.mret & mretLegal & !io.trap) {
      val targetPriv = status.asBits.bits(12, 11).asUInt
      val toMachine  = targetPriv === 3.U(2)
      privReg.foreach(_ := targetPriv)
      virtReg.foreach(_ := !toMachine & status.asBits.bit(39))
      val clearMask =
        if parameter.enableHypervisor then BigInt("ffffff7fffffe777", 16)
        else if parameter.enableSupervisor then BigInt("ffffffffffffe777", 16)
        else BigInt(0)
      val mprvMask = toMachine.?(BigInt("ffffffffffffffff", 16).B(64), BigInt("fffffffffffdffff", 16).B(64))
      status := ((status.asBits & clearMask.B(64) & mprvMask) | status.asBits.bit(7).?(0x88.B(64), 0x80.B(64))).asUInt
    }

    // Trap entry update (highest priority).
    val isVaCause = Seq(0, 1, 3, 4, 5, 6, 7, 12, 13, 15, 20, 21, 23)
      .map[Referable[Bool]](c => io.trapCause === c.U(64))
      .reduce(_ | _)
    val isDataVaCause = Seq(4, 5, 6, 7, 13, 15, 21, 23)
      .map[Referable[Bool]](c => io.trapCause === c.U(64))
      .reduce(_ | _)
    val setGva = !isIrqTrap & isVaCause & (virtualMode | (isDataVaCause & (dataVirt | io.trapHypMem)))
    when(io.trap & !rnmiTrapIn & !debugEnterIn) {
      val alignedPc = (io.trapPc.asBits.bits(63, alignment) ## 0.B(alignment)).asUInt
      when(guestTrap) {
        if parameter.enableHypervisor then
          vsepc.get   := alignedPc
          vscause.get := isIrqTrap.?((io.trapCause - 1.U(64)).asBits.bits(63, 0).asUInt, io.trapCause)
          vstval.get  := io.trapValue
          privReg.get := 1.U(2)
          vsstatus.get := ((vsstatus.get.asBits & BigInt("fffffffffffffedd", 16).B(64)) |
            (privilege === 1.U(2)).?(0x100.B(64), 0.B(64)) |
            vsstatus.get.asBits.bit(1).?(0x20.B(64), 0.B(64))).asUInt
      }
      when(supervisorTrap & !guestTrap) {
        if parameter.enableSupervisor then
          sepc.get    := alignedPc
          scause.get  := io.trapCause
          stval.get   := io.trapValue
          privReg.get := 1.U(2)
          status := ((status.asBits & BigInt("fffffffffffffedd", 16).B(64)) |
            (privilege === 1.U(2)).?(0x100.B(64), 0.B(64)) |
            status.asBits.bit(1).?(0x20.B(64), 0.B(64))).asUInt
          if parameter.enableHypervisor then
            val isGpf = !isIrqTrap & ((io.trapCause === 20.U(64)) | (io.trapCause === 21.U(64)) | (io.trapCause === 23.U(64)))
            htval.get  := isGpf.?(io.trapGuestAddr, 0.U(64))
            htinst.get := (isGpf & io.trapImplicitRead).?(0x3000.U(64), 0.U(64))
            virtReg.get := false.B
            val spvpMask = virtualMode.?(BigInt("fffffffffffffeff", 16).B(64), BigInt("ffffffffffffffff", 16).B(64))
            val virtBits = virtualMode.?(0x80.B(64) | (privilege === 1.U(2)).?(0x100.B(64), 0.B(64)), 0.B(64))
            val gvaBit   = setGva.?(0x40.B(64), 0.B(64))
            hstatus.get := ((hstatus.get.asBits & BigInt("ffffffffffffff3f", 16).B(64) & spvpMask) | virtBits | gvaBit).asUInt
      }
      when(!supervisorTrap) {
        mepc   := alignedPc
        mcause := io.trapCause
        mtval  := io.trapValue
        if parameter.enableHypervisor then
          val isGpf = !isIrqTrap & ((io.trapCause === 20.U(64)) | (io.trapCause === 21.U(64)) | (io.trapCause === 23.U(64)))
          mtval2.get := isGpf.?(io.trapGuestAddr, 0.U(64))
          mtinst.get := (isGpf & io.trapImplicitRead).?(0x3000.U(64), 0.U(64))
        privReg.foreach(_ := 3.U(2))
        virtReg.foreach(_ := false.B)
        val savedPriv = if parameter.enableSupervisor then (privilege.asBits ## 0.B(11)).asUInt else 0.U(64)
        val mpvBits   = if parameter.enableHypervisor then virtualMode.?((BigInt(1) << 39).B(64), 0.B(64)) else 0.B(64)
        val gvaBits   = if parameter.enableHypervisor then setGva.?((BigInt(1) << 38).B(64), 0.B(64)) else 0.B(64)
        val clrMask   = if parameter.enableHypervisor then BigInt("ffffff3fffffe777", 16) else BigInt("ffffffffffffe777", 16)
        status := ((status.asBits & clrMask.B(64)) | savedPriv.asBits | mpvBits | gvaBits |
          status.asBits.bit(3).?(0x80.B(64), 0.B(64))).asUInt
      }
    }

    // Sdtrig trigger CSR bridge (0x7a0..0x7a8, 0x5a8, 0x6a8).
    io.triggerCsr.foreach { tc =>
      val isTrigAddr = (readAddr === 0x7a0.U(12)) | (readAddr === 0x7a1.U(12)) |
        (readAddr === 0x7a2.U(12)) | (readAddr === 0x7a3.U(12)) | (readAddr === 0x7a4.U(12)) |
        (readAddr === 0x7a5.U(12)) | (readAddr === 0x7a8.U(12)) |
        (parameter.enableSupervisor.B & (readAddr === 0x5a8.U(12))) |
        (parameter.enableHypervisor.B & (readAddr === 0x6a8.U(12)))
      tc.readAddress  := readAddr
      tc.writeAddress := writeAddr
      tc.writeData    := io.writeData
      tc.write        := csrWriteEn
      tc.debugMode    := debugMode
      tc.mTrap        := io.trap & !supervisorTrap & !rnmiTrapIn & !debugEnterIn
      tc.mret         := io.mret & mretLegal & !io.trap & !rnmiTrapIn & !debugEnterIn
      tc.trapDestPriv := supervisorTrap.?(1.U(2), 3.U(2))
      tc.trapDestVirt := guestTrap
      when(tc.csrHit & isTrigAddr) {
        readData         := tc.csrReadData
        implementedLegal := true.B
      }
    }

    // Smrnmi non-maskable interrupt CSRs (0x740 mnscratch, 0x741 mnepc, 0x742 mncause, 0x744 mnstatus) and mnret.
    var smrnmiFormalOpt: Option[(Referable[Bool], Referable[UInt], Referable[Bool], Referable[Bool], Referable[Bool])] = None
    if parameter.enableSmrnmi then
      val mnscratch = RegInit(0.U(64))
      val mnepc     = RegInit(0.U(64))
      val mncause   = RegInit(0.U(64))
      val mnpp      = RegInit(3.U(2))
      val mnpv      = RegInit(false.B)
      val nmieR     = nmieReg.get
      val mnretOk   = privilege === 3.U(2)

      io.mnretLegal.get    := mnretOk
      io.rnmiPending.get   := nmieR & io.rnmi.get & !debugMode
      rnmiPendingWire      := nmieR & io.rnmi.get
      io.rnmiTargetPc.get  := parameter.rnmiVector.U(64)
      io.mnretTargetPc.get := mnepc

      val mnstatusVal = (0.B(51) ## mnpp.asBits ## 0.B(3) ##
        (if parameter.enableHypervisor then mnpv.asBits else 0.B(1)) ##
        0.B(3) ## nmieR.asBits ## 0.B(3)).asUInt
      when(readAddr === 0x740.U(12)) { readData := mnscratch; implementedLegal := true.B }
      when(readAddr === 0x741.U(12)) { readData := mnepc; implementedLegal := true.B }
      when(readAddr === 0x742.U(12)) { readData := mncause; implementedLegal := true.B }
      when(readAddr === 0x744.U(12)) { readData := mnstatusVal; implementedLegal := true.B }

      when(csrWriteEn & (writeAddr === 0x740.U(12))) { mnscratch := io.writeData }
      when(csrWriteEn & (writeAddr === 0x741.U(12))) {
        mnepc := (io.writeData.asBits.bits(63, alignment) ## 0.B(alignment)).asUInt
      }
      when(csrWriteEn & (writeAddr === 0x742.U(12))) { mncause := io.writeData }
      when(csrWriteEn & (writeAddr === 0x744.U(12))) {
        when(io.writeData.asBits.bit(3)) { nmieR := true.B }
        if parameter.enableSupervisor then
          val rawMnpp = io.writeData.asBits.bits(12, 11)
          mnpp := (rawMnpp === 3.B(2)).?(3.U(2), (rawMnpp === 1.B(2)).?(1.U(2), 0.U(2)))
        if parameter.enableHypervisor then mnpv := io.writeData.asBits.bit(7)
      }

      val doMnret = mnretIn & mnretOk & !rnmiTrapIn & !io.trap & !debugEnterIn
      when(doMnret) {
        nmieR := true.B
        privReg.foreach(_ := mnpp)
        virtReg.foreach(_ := (mnpp =/= 3.U(2)) & mnpv)
        mnpp := (if parameter.enableSupervisor then 0.U(2) else 3.U(2))
        mnpv := false.B
        when(mnpp =/= 3.U(2)) {
          status := (status.asBits & BigInt("fffffffffffdffff", 16).B(64)).asUInt
        }
      }

      when(rnmiTrapIn & !debugEnterIn) {
        val alignedPc = (io.trapPc.asBits.bits(63, alignment) ## 0.B(alignment)).asUInt
        mnepc   := alignedPc
        mncause := (BigInt(1) << 63).U(64)
        mnpp    := privilege
        mnpv    := virtualMode
        nmieR   := false.B
        privReg.foreach(_ := 3.U(2))
        virtReg.foreach(_ := false.B)
      }
      smrnmiFormalOpt = Some((nmieR, mnpp, mnpv, rnmiTrapIn & !debugEnterIn, doMnret))

    // External Debug Mode CSRs (0x7b0 dcsr, 0x7b1 dpc, 0x7b2 dscratch0, 0x7b3 dscratch1) and dret.
    if parameter.enableDebug then
      val dMode      = debugModeReg.get
      val dEbreakM   = RegInit(false.B)
      val dEbreakS   = RegInit(false.B)
      val dEbreakU   = RegInit(false.B)
      val dEbreakVS  = RegInit(false.B)
      val dEbreakVU  = RegInit(false.B)
      val dStepie    = RegInit(false.B)
      val dStopcount = RegInit(false.B)
      val dStoptime  = RegInit(false.B)
      val dCause     = RegInit(0.U(3))
      val dV         = RegInit(false.B)
      val dStep      = RegInit(false.B)
      val dPrv       = RegInit(3.U(2))
      val dpcReg     = RegInit(parameter.resetVector.U(64))
      val dscratch0  = RegInit(0.U(64))
      val dscratch1  = RegInit(0.U(64))
      debugStopCountWire := dMode & dStopcount
      debugStopTimeWire  := dMode & dStoptime

      io.debugMode.get    := dMode
      io.dretLegal.get    := dMode
      io.dpc.get          := dpcReg
      io.dcsrStep.get     := dStep
      io.dcsrEbreakM.get  := dEbreakM
      io.dcsrEbreakS.get  := dEbreakS
      io.dcsrEbreakU.get  := dEbreakU
      io.dcsrEbreakVS.get := dEbreakVS
      io.dcsrEbreakVU.get := dEbreakVU
      io.dcsrStepIe.get   := dStepie

      val dcsrVal = (0.B(32) ## 4.B(4) ## 0.B(10) ## dEbreakVS.asBits ## dEbreakVU.asBits ##
        dEbreakM.asBits ## 0.B(1) ## dEbreakS.asBits ## dEbreakU.asBits ##
        dStepie.asBits ## dStopcount.asBits ## dStoptime.asBits ## dCause.asBits ##
        dV.asBits ## 1.B(1) ## rnmiPendingWire.asBits ## dStep.asBits ## dPrv.asBits).asUInt

      when(readAddr === 0x7b0.U(12)) { readData := dcsrVal; implementedLegal := dMode }
      when(readAddr === 0x7b1.U(12)) { readData := dpcReg; implementedLegal := dMode }
      when(readAddr === 0x7b2.U(12)) { readData := dscratch0; implementedLegal := dMode }
      when(readAddr === 0x7b3.U(12)) { readData := dscratch1; implementedLegal := dMode }

      val dbgCsrWr = csrWriteEn & dMode
      when(dbgCsrWr & (writeAddr === 0x7b0.U(12))) {
        val wb = io.writeData.asBits
        dEbreakM   := wb.bit(15)
        if parameter.enableSupervisor then
          dEbreakS := wb.bit(13)
          dEbreakU := wb.bit(12)
          val rawPrv = wb.bits(1, 0)
          dPrv := (rawPrv === 3.B(2)).?(3.U(2), (rawPrv === 1.B(2)).?(1.U(2), 0.U(2)))
        dStepie    := wb.bit(11)
        dStopcount := wb.bit(10)
        dStoptime  := wb.bit(9)
        if parameter.enableHypervisor then
          dEbreakVS := wb.bit(17)
          dEbreakVU := wb.bit(16)
          dV        := wb.bit(5)
        dStep      := wb.bit(2)
      }
      when(dbgCsrWr & (writeAddr === 0x7b1.U(12))) {
        dpcReg := (io.writeData.asBits.bits(63, alignment) ## 0.B(alignment)).asUInt
      }
      when(dbgCsrWr & (writeAddr === 0x7b2.U(12))) { dscratch0 := io.writeData }
      when(dbgCsrWr & (writeAddr === 0x7b3.U(12))) { dscratch1 := io.writeData }

      when(dretIn & dMode & !debugEnterIn) {
        dMode := false.B
        privReg.foreach(_ := dPrv)
        virtReg.foreach(_ := (dPrv =/= 3.U(2)) & dV)
        when(dPrv =/= 3.U(2)) {
          status := (status.asBits & BigInt("fffffffffffdffff", 16).B(64)).asUInt
        }
      }
      when(debugEnterIn) {
        val alignedDpc = (io.debugEnterPc.get.asBits.bits(63, alignment) ## 0.B(alignment)).asUInt
        dMode  := true.B
        dpcReg := alignedDpc
        dCause := io.debugEnterCause.get
        dPrv   := privilege
        dV     := virtualMode
        privReg.foreach(_ := 3.U(2))
        virtReg.foreach(_ := false.B)
      }
      DitDahA3Formal.safety(parameter):
        DitDahA3Formal.assertActive(dPrv =/= 2.U(2), "csr_dcsr_prv_valid")

    io.readData    := readData
    io.rmwReadData := rmwReadData
    io.legal       := implementedLegal & privAllowedR & !hostTvmR & !guestTvmR & machineStateAllowed & hypervisorStateAllowed
    io.writeLegal  := io.legal & (io.readAddress.asBits.bits(11, 10) =/= 3.B(2))
    io.csrVirtual  := counters.virtualAccess | (virtualMode & implementedLegal & machineStateAllowed &
      (reqPrivR =/= 3.U(2)) & (!privAllowedR | guestTvmR | !hypervisorStateAllowed))

    if parameter.enableFormalLayers then
      wireFormal(parameter, io, privilege, virtualMode, status, fp, vec, counters, irqSig, hgatp, pmpOpt, supervisorTrap, readAddr)
      smrnmiFormalOpt.foreach { case (nm, mp, mv, rt, mr) =>
        DitDahA3DebugFormal.smrnmiCsr(parameter, io, csrWriteEn, nm, mp, mv, rt, mr)
      }
