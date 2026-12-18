// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

// ============================================================================
// Vector Parameter & PMA Helpers
// ============================================================================

object VectorParam:
  def validateVectorUnit(parameter: DitDahA3Parameter): Unit =
    require(parameter.enableVector, "Vector unit requires enableVector")
    require(parameter.vectorMemBits <= parameter.vectorDlen, "vectorMemBits must not exceed vectorDlen")

  def hasNativeVectorMemory(parameter: DitDahA3Parameter): Boolean =
    parameter.enableVector && parameter.vectorMemBits > 64 && parameter.vectorMemBits <= parameter.axiDataBits

object VectorMemoryPma:
  def maskedAddress(
    parameter: DitDahA3Parameter,
    address: Referable[UInt],
    pmm: Referable[UInt],
    virtual: Referable[Bool]
  )(using Arena, Context, Block, InstanceContext): Referable[UInt] =
    if !parameter.enableSsnpm then address
    else
      val m7  = ((virtual & address.asBits.bit(56)).?(0x7f.B(7), 0.B(7)) ## address.asBits.bits(56, 0)).asUInt
      val m16 = ((virtual & address.asBits.bit(47)).?(0xffff.B(16), 0.B(16)) ## address.asBits.bits(47, 0)).asUInt
      (pmm === 2.U(2)).?(m7, (pmm === 3.U(2)).?(m16, address))

  def physicalDevice(parameter: DitDahA3Parameter, address: Referable[UInt])(using
    Arena, Context, Block, InstanceContext
  ): Referable[Bool] =
    parameter.memoryRegions.filter(_.device).foldLeft[Referable[Bool]](false.B) { (selected, region) =>
      val sz = region.size
      if sz > 0 && (sz & (sz - 1)) == 0 && (region.base & (sz - 1)) == 0 then
        val lo = sz.bitLength - 1
        selected | (address.asBits.bits(63, lo) === (region.base >> lo).B(64 - lo))
      else
        selected | ((address >= region.base.U(64)) & (address < (region.base + region.size).U(64)))
    }

  def device(parameter: DitDahA3Parameter, address: Referable[UInt], pbmt: Referable[UInt])(using
    Arena, Context, Block, InstanceContext
  ): Referable[Bool] =
    val physical = physicalDevice(parameter, address)
    (pbmt === 2.U(2)) | ((pbmt === 0.U(2)) & physical)

  def dataCacheable(parameter: DitDahA3Parameter, address: Referable[UInt], bytes: Int)(using
    Arena, Context, Block, InstanceContext
  ): Referable[Bool] =
    parameter.memoryRegions.filter(r => r.readable && r.dataCacheable && !r.device && r.size >= bytes)
      .foldLeft[Referable[Bool]](false.B) { (selected, region) =>
        val sz = region.size
        if sz > 0 && (sz & (sz - 1)) == 0 && (region.base & (sz - 1)) == 0 && bytes <= sz then
          val lo = sz.bitLength - 1
          val inPrefix = address.asBits.bits(63, lo) === (region.base >> lo).B(64 - lo)
          val inTail = if bytes == 1 then true.B else address.asBits.bits(lo - 1, 0).asUInt <= (sz - bytes).U(lo)
          selected | (inPrefix & inTail)
        else
          selected | ((address >= region.base.U(64)) & (address <= (region.base + region.size - bytes).U(64)))
      }

  def permitted(parameter: DitDahA3Parameter, request: Referable[VectorSlowMemRequest])(using
    Arena, Context, Block, InstanceContext
  ): Referable[Bool] =
    val scalarShape = (0 to 3).map { size =>
      val bytes = 1 << size
      val aligned = if size == 0 then true.B else request.address.asBits.bits(size - 1, 0).asUInt === 0.U(size)
      val validMask = (request.mask =/= 0.U(8)) & ((request.mask.asBits & (255 ^ ((1 << bytes) - 1)).B(8)).asUInt === 0.U(8))
      (request.size === size.U(3)) & aligned & (!request.write | validMask)
    }.reduce(_ | _)
    val scalarRegion = parameter.memoryRegions.foldLeft[Referable[Bool]](false.B) { (ok, region) =>
      val inRegion = (request.address >= region.base.U(64)) & (request.address < (region.base + region.size).U(64))
      val data = request.write.?(region.writable.B, region.readable.B)
      val fetch = (region.executable && !region.device).B & !request.write & !request.atomic
      ok | (inRegion & request.fetch.?(fetch, data))
    }
    val allowed = Wire(Bool())
    allowed := scalarShape & !request.atomic & scalarRegion
    request.pbmt.foreach(value => when((value === 3.U(2)) | ((value =/= 0.U(2)) & (request.size > 3.U(3)))) { allowed := false.B })
    allowed

// ============================================================================
// Self-Contained Vector Slow-Memory & Translation Ports
// ============================================================================

class VectorSlowMemRequest(parameter: DitDahA3Parameter) extends Bundle:
  val pbmt = Option.when(parameter.enableSvpbmt)(Aligned(UInt(2)))
  val debug = Option.when(parameter.enableDebugMemory)(Aligned(Bool()))
  val cacheOperation = Aligned(UInt(2))
  val address = Aligned(UInt(64))
  val wide = Option.when(VectorParam.hasNativeVectorMemory(parameter))(Aligned(Bool()))
  val data = Aligned(UInt(64))
  val size = Aligned(UInt(3))
  val mask = Aligned(UInt(8))
  val tag = Aligned(UInt(8))
  val write = Aligned(Bool())
  val fetch = Aligned(Bool())
  val privileged = Aligned(Bool())
  val atomic = Aligned(Bool())
  val atomicOperation = Aligned(UInt(5))
  val scEligible = Aligned(Bool())
  val refillSize = Aligned(UInt(3))

class VectorSlowMemResponse extends Bundle:
  val data = Aligned(UInt(64))
  val fault = Aligned(Bool())
  val tag = Aligned(UInt(8))
  val last = Aligned(Bool())

class VectorSlowMemPort(parameter: DitDahA3Parameter) extends Bundle:
  val request = Aligned(new Decoupled(new VectorSlowMemRequest(parameter)))
  val response = Flipped(new Decoupled(new VectorSlowMemResponse))

class VectorTranslationRequest(parameter: DitDahA3Parameter) extends Bundle:
  val virtualMode = Option.when(parameter.enableHypervisorMode)(Aligned(Bool()))
  val executeRead = Option.when(parameter.enableHypervisorMode)(Aligned(Bool()))
  val address = Aligned(UInt(64))
  val privilege = Aligned(UInt(2))
  val fetch = Aligned(Bool())
  val write = Aligned(Bool())
  val atomic = Aligned(Bool())

class VectorTranslationResponse(parameter: DitDahA3Parameter) extends Bundle:
  val guestValue = Option.when(parameter.enableHypervisorMode)(Aligned(UInt(62)))
  val implicitRead = Option.when(parameter.enableHypervisorMode)(Aligned(Bool()))
  val pbmt = Option.when(parameter.enableSvpbmt)(Aligned(UInt(2)))
  val address = Aligned(UInt(64))
  val fault = Aligned(Bool())
  val cause = Aligned(UInt(64))

class VectorTranslationPort(parameter: DitDahA3Parameter) extends Bundle:
  val request = Aligned(new Decoupled(new VectorTranslationRequest(parameter)))
  val response = Flipped(new Decoupled(new VectorTranslationResponse(parameter)))

// ============================================================================
// CSR View & Architectural Update Bundles (Csr <-> Backend <-> VectorTop)
// ============================================================================

class VectorCsrView(parameter: DitDahA3Parameter) extends Bundle:
  val vstart = Aligned(UInt(parameter.vectorVstartBits))
  val vxsat = Aligned(Bool())
  val vxrm = Aligned(UInt(2))
  val vl = Aligned(UInt(parameter.vectorVlBits))
  val vtype = Aligned(UInt(64))
  val vlenb = Aligned(UInt(16))
  val vsState = Aligned(UInt(2))
  val fsState = Aligned(UInt(2))
  val fflags = Aligned(UInt(5))
  val vectorEnabled = Aligned(Bool())
  val fpEnabled = Aligned(Bool())
  val frm = Aligned(UInt(3))

class VectorCsrUpdate(parameter: DitDahA3Parameter) extends Bundle:
  val valid = Aligned(Bool())
  val writeVtypeVl = Aligned(Bool())
  val nextVl = Aligned(UInt(parameter.vectorVlBits))
  val nextVtype = Aligned(UInt(64))
  val writeVstart = Aligned(Bool())
  val nextVstart = Aligned(UInt(parameter.vectorVstartBits))
  val setVxsat = Aligned(Bool())
  val setVsDirty = Aligned(Bool())

class VectorCsrPort(parameter: DitDahA3Parameter) extends Bundle:
  val view = Aligned(new VectorCsrView(parameter))
  val update = Flipped(new VectorCsrUpdate(parameter))

// ============================================================================
// Backend <-> VectorTop Dispatch & Commit Contracts
// ============================================================================

class VectorDispatch(parameter: DitDahA3Parameter) extends Bundle:
  val tag = Aligned(UInt(parameter.vectorQueueIdBits))
  val retryStore = Option.when(parameter.enableMisaligned)(Aligned(Bool()))
  val instruction = Aligned(UInt(32))
  val pc = Aligned(UInt(64))
  val scalar1 = Aligned(UInt(64))
  val scalar2 = Aligned(UInt(64))
  val fpScalar = Option.when(parameter.floatingPointBits != 0)(Aligned(UInt(parameter.floatingPointBits)))
  val csr = Aligned(new VectorCsrView(parameter))
  val privilege = Aligned(UInt(2))
  val virtualMode = Option.when(parameter.enableHypervisorMode)(Aligned(Bool()))
  val pointerMask = Option.when(parameter.enableSsnpm)(Aligned(UInt(2)))
  val virtualPointers = Option.when(parameter.enableSsnpm && parameter.enableTranslation)(Aligned(Bool()))
  val debugMode = Option.when(parameter.enableDebugMemory)(Aligned(Bool()))

class VectorCommit(parameter: DitDahA3Parameter) extends Bundle:
  val tag = Aligned(UInt(parameter.vectorQueueIdBits))
  val rdWrite = Aligned(Bool())
  val fpWrite = Option.when(parameter.floatingPointBits != 0)(Aligned(Bool()))
  val rd = Aligned(UInt(5))
  val scalarResult = Aligned(UInt(64))
  val writeVtypeVl = Aligned(Bool())
  val nextVl = Aligned(UInt(parameter.vectorVlBits))
  val nextVtype = Aligned(UInt(64))
  val writeVstart = Aligned(Bool())
  val nextVstart = Aligned(UInt(parameter.vectorVstartBits))
  val setVxsat = Aligned(Bool())
  val setVsDirty = Aligned(Bool())
  val fpFlags = Option.when(parameter.floatingPointBits != 0)(Aligned(UInt(5)))
  val setFpDirty = Option.when(parameter.floatingPointBits != 0)(Aligned(Bool()))
  val fault = Aligned(Bool())
  val cause = Aligned(UInt(64))
  val tval = Aligned(UInt(64))
  val guestValue = Option.when(parameter.enableHypervisorMode)(Aligned(UInt(62)))
  val implicitRead = Option.when(parameter.enableHypervisorMode)(Aligned(Bool()))
  val gva = Option.when(parameter.enableHypervisorMode)(Aligned(Bool()))

// ============================================================================
// Per-Lane VRF Contract (Fixed Word Striping + 8-Bit Byte Mask + v0)
// ============================================================================

class VectorVrfReadReq(parameter: DitDahA3Parameter) extends Bundle:
  val addr = Aligned(UInt(parameter.vectorLaneAddrBits))

class VectorVrfReadResp extends Bundle:
  val data = Aligned(UInt(64))

class VectorVrfReadPort(parameter: DitDahA3Parameter) extends Bundle:
  val req = Aligned(new Decoupled(new VectorVrfReadReq(parameter)))
  val resp = Flipped(new Decoupled(new VectorVrfReadResp))

class VectorVrfWriteReq(parameter: DitDahA3Parameter) extends Bundle:
  val addr = Aligned(UInt(parameter.vectorLaneAddrBits))
  val data = Aligned(UInt(64))
  val byteMask = Aligned(UInt(8))

class VectorVrfWritePort(parameter: DitDahA3Parameter) extends Bundle:
  val req = Aligned(new Decoupled(new VectorVrfWriteReq(parameter)))

class VectorVrfPort(parameter: DitDahA3Parameter) extends Bundle:
  val read = Aligned(Vec(3, new VectorVrfReadPort(parameter)))
  val read2 = Option.when(parameter.vectorFmaPipes == 2)(Aligned(Vec(3, new VectorVrfReadPort(parameter))))
  val auxRead = Aligned(new VectorVrfReadPort(parameter))
  val write = Aligned(new VectorVrfWritePort(parameter))
  val auxWrite = Aligned(new VectorVrfWritePort(parameter))
  val v0Mask = Flipped(UInt(8))
  val auxReadAvail = Flipped(Bool())
  val read1Avail = Flipped(Bool())

// ============================================================================
// Engine 1: Per-Lane 64-Bit Integer / Fixed-Point / Zvbb / Mask-Logic Unit
// ============================================================================

class VectorIntReq extends Bundle:
  val tag = Aligned(UInt(4))
  val op = Aligned(UInt(7))
  val sew = Aligned(UInt(2))
  val vxrm = Aligned(UInt(2))
  val signed = Aligned(Bool())
  val widening = Aligned(Bool())
  val narrowing = Aligned(Bool())
  val masked = Aligned(Bool())
  val carryMask = Aligned(Bool())
  val vs1 = Aligned(UInt(64))
  val vs2 = Aligned(UInt(64))
  val vs2Hi = Aligned(UInt(64))
  val vd = Aligned(UInt(64))
  val mask = Aligned(UInt(8))
  val activeMask = Aligned(UInt(8))

class VectorIntResp extends Bundle:
  val tag = Aligned(UInt(4))
  val result = Aligned(UInt(64))
  val resultHi = Aligned(UInt(64))
  val maskResult = Aligned(UInt(8))
  val byteMask = Aligned(UInt(8))
  val byteMaskHi = Aligned(UInt(8))
  val vxsat = Aligned(Bool())

class DitDahA3VectorIntIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock = Flipped(Clock())
  val reset = Flipped(Reset())
  val flush = Flipped(Bool())
  val req = Flipped(new Decoupled(new VectorIntReq))
  val resp = Aligned(new Decoupled(new VectorIntResp))

// ============================================================================
// Engine 2: Per-Lane 64-Bit Floating-Point / Zvfhmin Unit
// ============================================================================

class VectorFpReq extends Bundle:
  val tag = Aligned(UInt(4))
  val op = Aligned(UInt(6))
  val sew = Aligned(UInt(2))
  val frm = Aligned(UInt(3))
  val widening = Aligned(Bool())
  val narrowing = Aligned(Bool())
  val masked = Aligned(Bool())
  val vs1 = Aligned(UInt(64))
  val vs2 = Aligned(UInt(64))
  val vs2Hi = Aligned(UInt(64))
  val vd = Aligned(UInt(64))
  val mask = Aligned(UInt(4))
  val elemActive = Aligned(UInt(4))
  val byteMask = Aligned(UInt(8))
  val byteMaskHi = Aligned(UInt(8))

class VectorFpResp extends Bundle:
  val tag = Aligned(UInt(4))
  val result = Aligned(UInt(64))
  val resultHi = Aligned(UInt(64))
  val maskResult = Aligned(UInt(4))
  val byteMask = Aligned(UInt(8))
  val byteMaskHi = Aligned(UInt(8))
  val fflags = Aligned(UInt(5))

class DitDahA3VectorFpIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock = Flipped(Clock())
  val reset = Flipped(Reset())
  val flush = Flipped(Bool())
  val req = Flipped(new Decoupled(new VectorFpReq))
  val resp = Aligned(new Decoupled(new VectorFpResp))

// ============================================================================
// Engine 3: Clustered Cross-Lane Permutation, Reduction & Mask Engine
// ============================================================================

class VectorPermReq(parameter: DitDahA3Parameter) extends Bundle:
  val tag = Aligned(UInt(parameter.vectorQueueIdBits))
  val op = Aligned(UInt(6))
  val sew = Aligned(UInt(2))
  val lmul = Aligned(UInt(3))
  val frm = Aligned(UInt(3))
  val widening = Aligned(Bool())
  val ordered = Aligned(Bool())
  val masked = Aligned(Bool())
  val ta = Aligned(Bool())
  val ma = Aligned(Bool())
  val vl = Aligned(UInt(parameter.vectorVlBits))
  val vstart = Aligned(UInt(parameter.vectorVstartBits))
  val vs1 = Aligned(UInt(5))
  val vs2 = Aligned(UInt(5))
  val vd = Aligned(UInt(5))
  val scalar = Aligned(UInt(64))
  val v0Mask = Aligned(UInt(parameter.vectorVlen))

class VectorPermResp(parameter: DitDahA3Parameter) extends Bundle:
  val tag = Aligned(UInt(parameter.vectorQueueIdBits))
  val hasScalar = Aligned(Bool())
  val scalarResult = Aligned(UInt(64))
  val fflags = Aligned(UInt(5))
  val setVsDirty = Aligned(Bool())
  val fault = Aligned(Bool())
  val cause = Aligned(UInt(64))
  val tval = Aligned(UInt(64))

class DitDahA3VectorPermIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock = Flipped(Clock())
  val reset = Flipped(Reset())
  val flush = Flipped(Bool())
  val req = Flipped(new Decoupled(new VectorPermReq(parameter)))
  val resp = Aligned(new Decoupled(new VectorPermResp(parameter)))
  val vrfRead = Aligned(Vec(parameter.vectorLanes.max(1), new VectorVrfReadPort(parameter)))
  val vrfRead2 = Option.when(parameter.vectorLanes >= 8)(Aligned(Vec(parameter.vectorLanes, new VectorVrfReadPort(parameter))))
  val vrfWrite = Aligned(Vec(parameter.vectorLanes.max(1), new VectorVrfWritePort(parameter)))
  val fpRedReq = Aligned(new Decoupled(new VectorFpReq))
  val fpRedResp = Flipped(new Decoupled(new VectorFpResp))
  val readIdle = Aligned(Bool())

// ============================================================================
// Engine 4: Two-Tier Vector LSU (Wide Fast Path + Element-Exact Slow Path)
// ============================================================================

class VectorWideMemRequest(parameter: DitDahA3Parameter) extends Bundle:
  val readLen = Option.when(parameter.vectorReadBursts)(Aligned(UInt(3)))
  val writeLen = Option.when(parameter.vectorReadBursts)(Aligned(UInt(3)))
  val address = Aligned(UInt(64))
  val data = Aligned(UInt(parameter.vectorMemBits))
  val mask = Aligned(UInt(parameter.vectorMemBytes.max(1)))
  val write = Aligned(Bool())
  val tag = Aligned(UInt(8))
  val privileged = Aligned(Bool())
  val pbmt = Option.when(parameter.enableSvpbmt)(Aligned(UInt(2)))
  val debug = Option.when(parameter.enableDebugMemory)(Aligned(Bool()))

class VectorWideMemResponse(parameter: DitDahA3Parameter) extends Bundle:
  val last = Option.when(parameter.vectorReadBursts)(Aligned(Bool()))
  val data = Aligned(UInt(parameter.vectorMemBits))
  val fault = Aligned(Bool())
  val tag = Aligned(UInt(8))

class VectorWideMemPort(parameter: DitDahA3Parameter) extends Bundle:
  val request = Aligned(new Decoupled(new VectorWideMemRequest(parameter)))
  val writeBeat = Option.when(parameter.vectorReadBursts)(Aligned(new Decoupled(UInt(parameter.vectorMemBits))))
  val response = Flipped(new Decoupled(new VectorWideMemResponse(parameter)))

class VectorLsuReq(parameter: DitDahA3Parameter) extends Bundle:
  val tag = Aligned(UInt(parameter.vectorQueueIdBits))
  val retryStore = Option.when(parameter.enableMisaligned)(Aligned(Bool()))
  val isStore = Aligned(Bool())
  val mode = Aligned(UInt(2))
  val fof = Aligned(Bool())
  val wholeReg = Aligned(Bool())
  val maskMem = Aligned(Bool())
  val nf = Aligned(UInt(3))
  val dataEew = Aligned(UInt(2))
  val indexEew = Aligned(UInt(2))
  val masked = Aligned(Bool())
  val ta = Aligned(Bool())
  val ma = Aligned(Bool())
  val vl = Aligned(UInt(parameter.vectorVlBits))
  val vstart = Aligned(UInt(parameter.vectorVstartBits))
  val vd = Aligned(UInt(5))
  val vs2 = Aligned(UInt(5))
  val baseAddr = Aligned(UInt(64))
  val stride = Aligned(UInt(64))
  val v0Mask = Aligned(UInt(parameter.vectorVlen))
  val privilege = Aligned(UInt(2))
  val virtualMode = Option.when(parameter.enableHypervisorMode)(Aligned(Bool()))
  val pointerMask = Option.when(parameter.enableSsnpm)(Aligned(UInt(2)))
  val virtualPointers = Option.when(parameter.enableSsnpm && parameter.enableTranslation)(Aligned(Bool()))
  val debugMode = Option.when(parameter.enableDebugMemory)(Aligned(Bool()))

class VectorLsuResp(parameter: DitDahA3Parameter) extends Bundle:
  val tag = Aligned(UInt(parameter.vectorQueueIdBits))
  val fofTruncated = Aligned(Bool())
  val newVl = Aligned(UInt(parameter.vectorVlBits))
  val nextVstart = Aligned(UInt(parameter.vectorVstartBits))
  val setVsDirty = Aligned(Bool())
  val fault = Aligned(Bool())
  val cause = Aligned(UInt(64))
  val tval = Aligned(UInt(64))
  val guestValue = Option.when(parameter.enableHypervisorMode)(Aligned(UInt(62)))
  val implicitRead = Option.when(parameter.enableHypervisorMode)(Aligned(Bool()))
  val gva = Option.when(parameter.enableHypervisorMode)(Aligned(Bool()))

class DitDahA3VectorLsuIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock = Flipped(Clock())
  val reset = Flipped(Reset())
  val flush = Flipped(Bool())
  val storeAllowed = Flipped(Bool())
  val faultFree = Aligned(Bool())
  val req = Flipped(new Decoupled(new VectorLsuReq(parameter)))
  val resp = Aligned(new Decoupled(new VectorLsuResp(parameter)))
  val vrfRead = Aligned(Vec(parameter.vectorLanes.max(1), new VectorVrfReadPort(parameter)))
  val vrfWrite = Aligned(Vec(parameter.vectorLanes.max(1), new VectorVrfWritePort(parameter)))
  val pmp = Option.when(parameter.pmpEntries != 0)(Flipped(new PmpState(parameter)))
  val translation = Option.when(parameter.enableTranslation)(Aligned(new VectorTranslationPort(parameter)))
  val tlbInvalidate = Option.when(parameter.enableTranslation)(Flipped(Bool()))
  val wideMem = Aligned(new VectorWideMemPort(parameter))
  val slowMem = Aligned(new VectorSlowMemPort(parameter))
  val fastWrAddr = Aligned(UInt(parameter.vectorLaneAddrBits))
  val fastWrBurst = Aligned(Bool())
  val preReadValid = Option.when(parameter.vectorReadBursts)(Flipped(Bool()))
  val preReadData = Option.when(parameter.vectorReadBursts)(Flipped(UInt(parameter.vectorMemBits)))
  val storeBeatReq = Option.when(parameter.vectorReadBursts)(Aligned(new Decoupled(UInt(parameter.vectorLaneAddrBits))))
  val storeBeatResp = Option.when(parameter.vectorReadBursts)(Flipped(new Decoupled(UInt(parameter.vectorMemBits))))
  val enterWriteStream = Option.when(parameter.vectorReadBursts)(Aligned(Bool()))
  val laMode = Option.when(parameter.vectorReadBursts)(Flipped(Bool()))
  val laDisjointRef = Option.when(parameter.vectorReadBursts)(Flipped(UInt(64)))
  val laDisjointLen = Option.when(parameter.vectorReadBursts)(Flipped(UInt(3)))
  val laBeatValid = Option.when(parameter.vectorReadBursts)(Aligned(Bool()))
  val laBeatIdx = Option.when(parameter.vectorReadBursts)(Aligned(UInt(2)))
  val laBeatData = Option.when(parameter.vectorReadBursts)(Aligned(UInt(parameter.vectorMemBits)))
  val laDone = Option.when(parameter.vectorReadBursts)(Aligned(Bool()))
  val laOk = Option.when(parameter.vectorReadBursts)(Aligned(Bool()))

// ============================================================================
// Subsystem Structural IOs: VectorVrf, VectorLane, VectorTop
// ============================================================================

class VectorLaneCmd(parameter: DitDahA3Parameter) extends Bundle:
  val tag = Aligned(UInt(parameter.vectorQueueIdBits))
  val isFp = Aligned(Bool())
  val op = Aligned(UInt(7))
  val sew = Aligned(UInt(2))
  val vxrm = Aligned(UInt(2))
  val frm = Aligned(UInt(3))
  val signed = Aligned(Bool())
  val widening = Aligned(Bool())
  val narrowing = Aligned(Bool())
  val masked = Aligned(Bool())
  val carryMask = Aligned(Bool())
  val useScalar1 = Aligned(Bool())
  val scalar1 = Aligned(UInt(64))
  val vs1Addr = Aligned(UInt(parameter.vectorLaneAddrBits))
  val vs2Addr = Aligned(UInt(parameter.vectorLaneAddrBits))
  val vs2HiAddr = Aligned(UInt(parameter.vectorLaneAddrBits))
  val vdAddr = Aligned(UInt(parameter.vectorLaneAddrBits))
  val vdHiAddr = Aligned(UInt(parameter.vectorLaneAddrBits))
  val readVs1 = Aligned(Bool())
  val readVs2 = Aligned(Bool())
  val readVs2Hi = Aligned(Bool())
  val readVd = Aligned(Bool())
  val writeMask = Aligned(Bool())
  val beatMask = Aligned(UInt(8))
  val elemActive = Aligned(UInt(8))
  val byteMask = Aligned(UInt(8))
  val byteMaskHi = Aligned(UInt(8))

class VectorLaneDone(parameter: DitDahA3Parameter) extends Bundle:
  val tag = Aligned(UInt(parameter.vectorQueueIdBits))
  val maskResult = Aligned(UInt(8))
  val vxsat = Aligned(Bool())
  val fflags = Aligned(UInt(5))

class DitDahA3VectorVrfIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock = Flipped(Clock())
  val reset = Flipped(Reset())
  val lanes = Flipped(Vec(parameter.vectorLanes.max(1), new VectorVrfPort(parameter)))
  val v0Full = Aligned(UInt(parameter.vectorVlen))

class DitDahA3VectorLaneIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock = Flipped(Clock())
  val reset = Flipped(Reset())
  val flush = Flipped(Bool())
  val cmd = Flipped(new Decoupled(new VectorLaneCmd(parameter)))
  val done = Aligned(new Decoupled(new VectorLaneDone(parameter)))
  val vrf = Aligned(new VectorVrfPort(parameter))

class VectorVrfWriteTrace(parameter: DitDahA3Parameter) extends Bundle:
  val writeTag = Aligned(UInt(parameter.vectorQueueIdBits))
  val writeValid = Aligned(UInt(parameter.vectorLanes.max(1)))
  val writeAddr = Aligned(UInt(parameter.vectorLanes.max(1) * parameter.vectorLaneAddrBits))
  val writeMask = Aligned(UInt(parameter.vectorLanes.max(1) * 8))
  val writeData = Aligned(UInt(parameter.vectorLanes.max(1) * 64))
  val auxWriteTag = Aligned(UInt(parameter.vectorQueueIdBits))
  val auxWriteValid = Aligned(UInt(parameter.vectorLanes.max(1)))
  val auxWriteAddr = Aligned(UInt(parameter.vectorLanes.max(1) * parameter.vectorLaneAddrBits))
  val auxWriteMask = Aligned(UInt(parameter.vectorLanes.max(1) * 8))
  val auxWriteData = Aligned(UInt(parameter.vectorLanes.max(1) * 64))

class DitDahA3VectorTopIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock = Flipped(Clock())
  val reset = Flipped(Reset())
  val flush = Flipped(Bool())
  val storeAllowed = Flipped(Bool())
  val idle = Aligned(Bool())
  val dispatch = Flipped(new Decoupled(new VectorDispatch(parameter)))
  val commit = Aligned(new Decoupled(new VectorCommit(parameter)))
  val pmp = Option.when(parameter.pmpEntries != 0)(Flipped(new PmpState(parameter)))
  val translation = Option.when(parameter.enableTranslation)(Aligned(new VectorTranslationPort(parameter)))
  val tlbInvalidate = Option.when(parameter.enableTranslation)(Flipped(Bool()))
  val wideMem = Aligned(new VectorWideMemPort(parameter))
  val slowMem = Aligned(new VectorSlowMemPort(parameter))
  val vrfWriteTrace = Option.when(parameter.enableTrace)(Aligned(new VectorVrfWriteTrace(parameter)))
