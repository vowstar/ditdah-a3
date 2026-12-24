// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import me.jiuyang.zaozi.Parameter

case class MemoryRegion(
  base: BigInt = BigInt(0),
  size: BigInt = BigInt(65536),
  readable: Boolean = true,
  writable: Boolean = true,
  executable: Boolean = true,
  device: Boolean = false,
  atomic: Boolean = false,
  dataCacheable: Boolean = false
):
  require(base >= 0 && (base & 7) == 0, "Memory region base must be non-negative and 8-byte aligned")
  require(size > 0 && (size & 7) == 0, "Memory region size must be positive and 8-byte aligned")
  require(!device || (!executable && !atomic && !dataCacheable), "Device memory must not be executable, atomic, or data-cacheable")
  require(!atomic || (readable && writable), "Atomic memory must be readable and writable")

given upickle.default.ReadWriter[MemoryRegion] =
  import DitDahA3Config.readBigInt
  import upickle.default.{read, writeJs}
  upickle.default.readwriter[ujson.Value].bimap[MemoryRegion](
    r => ujson.Obj(
      "base" -> ujson.Str(r.base.toString),
      "size" -> ujson.Str(r.size.toString),
      "readable" -> writeJs(r.readable),
      "writable" -> writeJs(r.writable),
      "executable" -> writeJs(r.executable),
      "device" -> writeJs(r.device),
      "atomic" -> writeJs(r.atomic),
      "dataCacheable" -> writeJs(r.dataCacheable)
    ),
    v =>
      val o = v.obj
      val d = MemoryRegion()
      def get[T: upickle.default.Reader](k: String, default: T): T = o.get(k).map(read[T](_)).getOrElse(default)
      MemoryRegion(
        base = o.get("base").map(readBigInt).getOrElse(d.base),
        size = o.get("size").map(readBigInt).getOrElse(d.size),
        readable = get("readable", d.readable),
        writable = get("writable", d.writable),
        executable = get("executable", d.executable),
        device = get("device", d.device),
        atomic = get("atomic", d.atomic),
        dataCacheable = get("dataCacheable", d.dataCacheable)
      )
  )

case class DitDahA3Parameter(
  resetVector: BigInt = BigInt(0),
  hartCount: Int = 1,
  fetchWidth: Int = 4,
  decodeWidth: Int = 4,
  renameWidth: Int = 4,
  retireWidth: Int = 4,
  archRegs: Int = 32,
  intPrfEntries: Int = 160,
  fpPrfEntries: Int = 128,
  robEntries: Int = 128,
  intIqEntries: Int = 24,
  fpIqEntries: Int = 12,
  branchCheckpoints: Int = 32,
  enableM: Boolean = true,
  enableA: Boolean = true,
  enableF: Boolean = true,
  enableD: Boolean = true,
  enableC: Boolean = true,
  enableBitManip: Boolean = true,
  enableZbc: Boolean = true,
  enableZicond: Boolean = true,
  enableZcb: Boolean = true,
  enableZfa: Boolean = true,
  enableZfhmin: Boolean = true,
  enableZfh: Boolean = true,
  enableZfbfmin: Boolean = true,
  enableZicbom: Boolean = true,
  enableZicboz: Boolean = true,
  enableVector: Boolean = true,
  vectorVlen: Int = 128,
  vectorDlen: Int = 128,
  vectorQueueEntries: Int = 8,
  vectorMemBits: Int = 128,
  vectorFmaPipes: Int = 2,
  vectorPrfEntries: Int = 64,
  enableZvfhmin: Boolean = true,
  enableZvfh: Boolean = true,
  enableZvfbfmin: Boolean = true,
  enableZvfbfwma: Boolean = false,
  enableZvbb: Boolean = true,
  enableZvkt: Boolean = true,
  enableSupervisor: Boolean = true,
  enableHypervisor: Boolean = true,
  pmpEntries: Int = 16,
  btbEntries: Int = 1024,
  tageEntries: Int = 1024,
  rasEntries: Int = 16,
  ftqEntries: Int = 64,
  lqEntries: Int = 64,
  sqEntries: Int = 32,
  l1DMshrEntries: Int = 8,
  physicalAddressBits: Int = 48,
  virtualAddressBits: Int = 48,
  l1ITlbEntries: Int = 48,
  l1DTlbEntries: Int = 48,
  l2TlbEntries: Int = 512,
  asidBits: Int = 16,
  vmidBits: Int = 14,
  enableSvinval: Boolean = true,
  enableSvpbmt: Boolean = true,
  enableSvnapot: Boolean = true,
  enableSsnpm: Boolean = true,
  enableSmstateen: Boolean = true,
  enableSscofpmf: Boolean = true,
  axiDataBits: Int = 128,
  l1IBytes: Int = 32768,
  l1DBytes: Int = 32768,
  enableL1DPrefetch: Boolean = true,
  l2CacheBytes: Int = 0,
  l3CacheBytes: Int = 0,
  chiInterconnect: Boolean = false,
  chiTopology: String = "Crossbar",
  chiNodeIdBits: Int = 7,
  chiDataBits: Int = 256,
  chiLCreditDepth: Int = 4,
  chiPipelineStages: Int = 1,
  chiEnableDct: Boolean = true,
  chiEnableDmt: Boolean = true,
  enableChiSysco: Boolean = false,
  externalChiMode: String = "None",
  externalAxi5: Boolean = false,
  enableCoherentDma: Boolean = false,
  enableDebug: Boolean = false,
  jtagIdcode: BigInt = BigInt("10a30001", 16),
  debugTriggers: Int = 0,
  enablePowerCtrl: Boolean = false,
  enableDftPins: Boolean = false,
  enableExternalResetVector: Boolean = false,
  enablePerHartReset: Boolean = false,
  enableSmrnmi: Boolean = false,
  rnmiVector: BigInt = BigInt(0),
  enablePlic: Boolean = false,
  plicSources: Int = 31,
  plicPriorityBits: Int = 3,
  enableEcc: Boolean = false,
  reriRecords: Int = 4,
  enableTrace: Boolean = false,
  enableFormalLayers: Boolean = false,
  memoryRegions: Seq[MemoryRegion] = Seq(
    MemoryRegion(base = BigInt(0), size = BigInt(1048576), atomic = true, dataCacheable = true)
  )
) extends Parameter:
  private def isPow2(v: Int): Boolean = v > 0 && (v & (v - 1)) == 0

  require(hartCount >= 1 && hartCount <= 16, "hartCount must be between 1 and 16")
  require(fetchWidth == 4 && decodeWidth == 4 && renameWidth == 4 && retireWidth == 4,
    "DitDah-A3 requires 4-wide fetch, decode, rename, and retire")
  require(Set(8, 32).contains(archRegs), "archRegs must be 8 (formal) or 32 (RV64)")
  require(Set(16, 64, 96, 128, 160).contains(intPrfEntries),
    "intPrfEntries must be 16 (formal), 64, 96, 128, or 160")
  require(intPrfEntries >= archRegs + 8, "intPrfEntries must exceed archRegs by at least 8")
  require(Set(16, 64, 96, 128).contains(fpPrfEntries),
    "fpPrfEntries must be 16 (formal), 64, 96, or 128")
  require(fpPrfEntries >= archRegs + 8, "fpPrfEntries must exceed archRegs by at least 8")
  require(Set(8, 16, 32, 64, 128).contains(robEntries), "robEntries must be 8 (formal), 16, 32, 64, or 128")
  require(Set(4, 8, 12, 16, 24).contains(intIqEntries), "intIqEntries must be 4, 8, 12, 16, or 24")
  require(Set(4, 8, 12, 16, 24).contains(fpIqEntries), "fpIqEntries must be 4, 8, 12, 16, or 24")
  require(!enableD || enableF, "enableD requires enableF")
  require(!enableZcb || enableC, "enableZcb requires enableC")
  require(!enableZfa || enableF, "enableZfa requires enableF")
  require(!enableZfhmin || enableF, "enableZfhmin requires enableF")
  require(!enableZfh || (enableF && enableZfhmin), "enableZfh requires enableF and enableZfhmin")
  require(!enableZfbfmin || enableF, "enableZfbfmin requires enableF")
  require(!enableVector || (enableF && enableD), "enableVector requires enableF and enableD")
  require(Set(128, 256, 512).contains(vectorVlen), "vectorVlen must be 128, 256, or 512")
  require(Set(64, 128, 256, 512).contains(vectorDlen), "vectorDlen must be 64, 128, 256, or 512")
  require(vectorDlen <= vectorVlen, "vectorDlen must not exceed vectorVlen")
  require(Set(1, 4, 8).contains(vectorQueueEntries), "vectorQueueEntries must be 1, 4, or 8")
  require(Set(64, 128, 256, 512).contains(vectorMemBits), "vectorMemBits must be 64, 128, 256, or 512")
  require(vectorMemBits <= vectorDlen, "vectorMemBits must not exceed vectorDlen")
  require(Set(1, 2).contains(vectorFmaPipes), "vectorFmaPipes must be 1 or 2")
  require(Set(16, 40, 64, 96, 128).contains(vectorPrfEntries),
    "vectorPrfEntries must be 16 (formal), 40, 64, 96, or 128")
  require(vectorPrfEntries >= vectorArchRegs + 8, "vectorPrfEntries must exceed vectorArchRegs by at least 8")
  require(!enableZvfhmin || enableVector, "enableZvfhmin requires enableVector")
  require(!enableZvfh || enableVector, "enableZvfh requires enableVector")
  require(!enableZvfbfmin || enableVector, "enableZvfbfmin requires enableVector")
  require(!enableZvfbfwma || enableVector, "enableZvfbfwma requires enableVector")
  require(!enableZvbb || enableVector, "enableZvbb requires enableVector")
  require(!enableZvkt || enableVector, "enableZvkt requires enableVector")
  require(!enableHypervisor || enableSupervisor, "enableHypervisor requires enableSupervisor")
  require(Set(0, 4, 16, 32).contains(pmpEntries), "pmpEntries must be 0, 4 (formal), 16, or 32")
  require(Set(1, 2, 4, 8, 16, 32).contains(branchCheckpoints), "branchCheckpoints must be 1, 2, 4, 8, 16, or 32")
  require(Set(8, 16, 32, 64, 128, 256, 512, 1024).contains(btbEntries),
    "btbEntries must be a power of two between 8 and 1024")
  require(Set(8, 16, 32, 64, 128, 256, 512, 1024).contains(tageEntries),
    "tageEntries must be a power of two between 8 and 1024")
  require(Set(4, 8, 16).contains(rasEntries), "rasEntries must be 4, 8, or 16")
  require(Set(4, 8, 16, 32, 64).contains(ftqEntries), "ftqEntries must be 4, 8, 16, 32, or 64")
  require(Set(4, 8, 16, 32, 64).contains(lqEntries), "lqEntries must be 4, 8, 16, 32, or 64")
  require(Set(4, 8, 16, 32).contains(sqEntries), "sqEntries must be 4, 8, 16, or 32")
  require(Set(2, 4, 8).contains(l1DMshrEntries), "l1DMshrEntries must be 2, 4, or 8")
  require(physicalAddressBits >= 32 && physicalAddressBits <= 56, "physicalAddressBits must be between 32 and 56")
  require(Set(0, 39, 48).contains(virtualAddressBits), "virtualAddressBits must be 0, 39, or 48")
  require(virtualAddressBits == 0 || enableSupervisor, "Paged translation requires enableSupervisor")
  require(Set(0, 4, 16, 32, 48).contains(l1ITlbEntries), "l1ITlbEntries must be 0, 4, 16, 32, or 48")
  require(Set(0, 4, 16, 32, 48).contains(l1DTlbEntries), "l1DTlbEntries must be 0, 4, 16, 32, or 48")
  require(Set(0, 8, 16, 64, 128, 256, 512, 1024).contains(l2TlbEntries),
    "l2TlbEntries must be 0, 8, 16, 64, 128, 256, 512, or 1024")
  require(Set(0, 4, 9, 16).contains(asidBits), "asidBits must be 0, 4, 9, or 16")
  require(Set(0, 4, 7, 14).contains(vmidBits), "vmidBits must be 0, 4, 7, or 14")
  require(Set(64, 128, 256).contains(axiDataBits), "axiDataBits must be 64, 128, or 256")
  require(Set(0, 4096, 16384, 32768, 65536).contains(l1IBytes),
    "l1IBytes must be 0, 4096, 16384, 32768, or 65536")
  require(l1DBytes == 0 || Set(4096, 32768, 65536).contains(l1DBytes), "l1DBytes must be 0, 4096, 32768, or 65536")
  require(l2CacheBytes == 0 || Set(8192, 65536, 131072, 262144, 524288).contains(l2CacheBytes),
    "l2CacheBytes must be 0, 8192, 65536, 131072, 262144, or 524288")
  require(l3CacheBytes == 0 || Set(8192, 65536, 524288, 1048576, 2097152, 4194304, 8388608).contains(l3CacheBytes),
    "l3CacheBytes must be 0, 8192, 65536, or a power of two between 524288 and 8388608")
  require(chiTopology == "Crossbar" || chiTopology == "Ring", "chiTopology must be Crossbar or Ring")
  require(chiNodeIdBits >= 7 && chiNodeIdBits <= 11, "chiNodeIdBits must be between 7 and 11")
  require(Set(128, 256, 512).contains(chiDataBits), "chiDataBits must be 128, 256, or 512")
  require(chiPipelineStages >= 0 && chiPipelineStages <= 4, "chiPipelineStages must be between 0 and 4")
  require(chiLCreditDepth >= 2 && chiLCreditDepth <= 15, "chiLCreditDepth must be between 2 and 15")
  require(chiLCreditDepth >= 2 * chiPipelineStages + 2, "chiLCreditDepth must be at least 2 * chiPipelineStages + 2")
  require(Set("None", "Rnf", "Peer", "Snf", "ExposeRnf", "ExposeCoherentPeer", "ExposeSnf").contains(externalChiMode),
    "externalChiMode must be None, Rnf, Peer, Snf, ExposeRnf, ExposeCoherentPeer, or ExposeSnf")
  require(externalChiMode == "None" || chiInterconnect, "externalChiMode requires chiInterconnect")
  require(!enableChiSysco || chiInterconnect, "enableChiSysco requires chiInterconnect")
  require(!externalAxi5 || chiInterconnect, "externalAxi5 requires chiInterconnect")
  require(!enableCoherentDma || chiInterconnect, "enableCoherentDma requires chiInterconnect")
  require(Set(0, 2, 4, 8).contains(debugTriggers), "debugTriggers must be 0, 2, 4, or 8")
  require(jtagIdcode >= 0 && jtagIdcode < (BigInt(1) << 32) && (jtagIdcode & 1) == 1,
    "jtagIdcode must be a 32-bit value with bit 0 set")
  require(rnmiVector >= 0 && rnmiVector < (BigInt(1) << physicalAddressBits),
    "rnmiVector must fit physicalAddressBits")
  require((rnmiVector & (if enableC then 1 else 3)) == 0,
    "rnmiVector must match instruction alignment")
  require(plicSources >= 1 && plicSources <= 63, "plicSources must be between 1 and 63")
  require(plicPriorityBits >= 1 && plicPriorityBits <= 8, "plicPriorityBits must be between 1 and 8")
  require(reriRecords >= 1 && reriRecords <= 16, "reriRecords must be between 1 and 16")
  require(resetVector >= 0 && resetVector < (BigInt(1) << physicalAddressBits),
    "resetVector must fit physicalAddressBits")
  require((resetVector & (if enableC then 1 else 3)) == 0,
    "resetVector must match instruction alignment")
  require(memoryRegions.nonEmpty, "memoryRegions must not be empty")
  memoryRegions.foreach(r =>
    require(r.base + r.size <= (BigInt(1) << physicalAddressBits), "Memory region exceeds physicalAddressBits")
  )
  memoryRegions.sortBy(_.base).sliding(2).filter(_.size == 2).foreach { pair =>
    require(pair.head.base + pair.head.size <= pair.last.base, "Memory regions must not overlap")
  }

  val xlen: Int = 64
  val productName: String = "DitDah-A3"
  def floatingPointBits: Int = if enableD then 64 else if enableF then 32 else 0
  def enableTranslation: Boolean = enableSupervisor
  def enableHypervisorMode: Boolean = enableHypervisor
  def enableDebugMemory: Boolean = false
  def triggerCount: Int = debugTriggers
  def enableMisaligned: Boolean = true
  def archRegBits: Int = 32 - Integer.numberOfLeadingZeros(archRegs - 1)
  def physRegBits: Int = 32 - Integer.numberOfLeadingZeros(intPrfEntries - 1)
  def fpPhysRegBits: Int = 32 - Integer.numberOfLeadingZeros(fpPrfEntries - 1)
  def vectorArchRegs: Int = if archRegs == 8 then 8 else 32
  def vectorPhysRegBits: Int =
    if vectorPrfEntries <= 1 then 1 else 32 - Integer.numberOfLeadingZeros(vectorPrfEntries - 1)
  def vectorLanes: Int = if enableVector then vectorDlen / 64 else 0
  def vectorVlenBytes: Int = if enableVector then vectorVlen / 8 else 0
  def vectorDlenBytes: Int = if enableVector then vectorDlen / 8 else 0
  def vectorWordsPerRegPerLane: Int = if enableVector then vectorVlen / vectorDlen else 0
  def vectorLaneDepth: Int = if enableVector then 32 * vectorWordsPerRegPerLane else 0
  def vectorLaneAddrBits: Int = if enableVector then Integer.numberOfTrailingZeros(vectorLaneDepth) else 1
  def vectorVlBits: Int = if enableVector then Integer.numberOfTrailingZeros(vectorVlen) + 1 else 1
  def vectorVstartBits: Int = if enableVector then Integer.numberOfTrailingZeros(vectorVlen) else 1
  def vectorClusters: Int = if enableVector then math.max(1, vectorLanes / 4) else 0
  def vectorLanesPerCluster: Int = if enableVector then math.min(4, vectorLanes) else 0
  def vectorBeatBits: Int =
    if enableVector then math.max(1, Integer.numberOfTrailingZeros(math.max(2, vectorWordsPerRegPerLane))) else 1
  def vectorGroupBeatBits: Int =
    if enableVector then 3 + Integer.numberOfTrailingZeros(vectorWordsPerRegPerLane) else 1
  def vectorQueueIdBits: Int =
    if enableVector then math.max(1, Integer.numberOfTrailingZeros(math.max(2, vectorQueueEntries))) else 1
  def vectorReadBursts: Boolean = false
  def vectorMemBytes: Int = if enableVector then vectorMemBits / 8 else 0
  def vectorVrfBytesPerHart: Int = if enableVector then 32 * vectorVlenBytes else 0
  def vectorVrfBanksPerLane: Int = if enableVector then 4 else 0
  def robIdxBits: Int = 32 - Integer.numberOfLeadingZeros(robEntries - 1)
  def robPtrBits: Int = robIdxBits + 1
  def ckptIdxBits: Int = math.max(1, 32 - Integer.numberOfLeadingZeros(branchCheckpoints - 1))
  def btbIdxBits: Int  = 32 - Integer.numberOfLeadingZeros(btbEntries - 1)
  def tageIdxBits: Int = 32 - Integer.numberOfLeadingZeros(tageEntries - 1)
  def rasIdxBits: Int  = 32 - Integer.numberOfLeadingZeros(rasEntries - 1)
  def ftqIdxBits: Int  = 32 - Integer.numberOfLeadingZeros(ftqEntries - 1)
  def ftqPtrBits: Int  = ftqIdxBits + 1
  def lqIdxBits: Int   = 32 - Integer.numberOfLeadingZeros(lqEntries - 1)
  def lqPtrBits: Int   = lqIdxBits + 1
  def sqIdxBits: Int   = 32 - Integer.numberOfLeadingZeros(sqEntries - 1)
  def sqPtrBits: Int   = sqIdxBits + 1
  def mshrIdxBits: Int = 32 - Integer.numberOfLeadingZeros(l1DMshrEntries - 1)
  val l1IWays: Int     = 4
  val l1DWays: Int     = 4
  val cacheLineBytes: Int = 64
  def l1ISets: Int     = if l1IBytes == 0 then 0 else l1IBytes / (l1IWays * cacheLineBytes)
  def l1DSets: Int     = if l1DBytes == 0 then 0 else l1DBytes / (l1DWays * cacheLineBytes)
  def ghrBits: Int     = if tageEntries <= 16 then 12 else 128
  def lsuIqEntries: Int = if intIqEntries >= 16 then 24 else intIqEntries
  def brIqEntries: Int  = if intIqEntries >= 16 then 48 else intIqEntries
  def axiIdBits: Int   = 2
  def isExternalChiRnf: Boolean  = chiInterconnect && (externalChiMode == "ExposeRnf" || externalChiMode == "Rnf")
  def isExternalChiPeer: Boolean = chiInterconnect && (externalChiMode == "ExposeCoherentPeer" || externalChiMode == "Peer")
  def isExternalChiSnf: Boolean  = chiInterconnect && (externalChiMode == "ExposeSnf" || externalChiMode == "Snf")
  def chiParameter: ChiEParameter = ChiEParameter(
    nodeIdBits = chiNodeIdBits,
    txnIdBits = 12,
    addrBits = math.max(44, math.min(52, physicalAddressBits)),
    dataBits = chiDataBits,
    lCreditDepth = chiLCreditDepth,
    pipelineStages = chiPipelineStages,
    enableDct = chiEnableDct,
    enableDmt = chiEnableDmt,
    enableSysco = enableChiSysco,
    enableFormalLayers = enableFormalLayers
  )
  def axi5Parameter: protocol.Axi5Parameter = protocol.Axi5Parameter(
    addressBits = physicalAddressBits,
    dataBits = axiDataBits,
    idBits = math.max(4, axiIdBits),
    atomicTransactions = externalAxi5,
    wakeup = externalAxi5,
    poison = false
  )

  def validateRtl(): Unit =
    require(hartCount >= 1 && hartCount <= 16, "hartCount must be between 1 and 16")
    require(robEntries <= 128, "robEntries must not exceed 128")
    require(intPrfEntries <= 160, "intPrfEntries must not exceed 160")
    require(fpPrfEntries <= 128, "fpPrfEntries must not exceed 128")
    require(branchCheckpoints <= 32, "branchCheckpoints must not exceed 32")
    require(btbEntries <= 1024 && tageEntries <= 1024, "btbEntries and tageEntries must not exceed 1024")
    require(sqEntries <= 32, "sqEntries must not exceed 32")
    require(l1DMshrEntries <= 8, "l1DMshrEntries must not exceed 8")
    require(Set(0, 39, 48).contains(virtualAddressBits), "virtualAddressBits must be 0, 39, or 48")
    require(Set(0, 4096, 16384, 32768, 65536).contains(l1IBytes),
      "l1IBytes must be 0, 4096, 16384, 32768, or 65536")
    require(l3CacheBytes == 0 || chiInterconnect,
      "l3CacheBytes > 0 requires chiInterconnect = true")
    require(l1DBytes == 0 || Set(4096, 32768, 65536).contains(l1DBytes),
      "l1DBytes must be 0, 4096, 32768, or 65536")
    require(!chiInterconnect || l1DBytes > 0, "chiInterconnect requires l1DBytes > 0")
    require(l2CacheBytes == 0 || Set(8192, 65536, 131072, 262144, 524288).contains(l2CacheBytes),
      "l2CacheBytes must be 0, 8192, 65536, 131072, 262144, or 524288")
    require(axiDataBits == 128, "Current RTL baseline requires axiDataBits == 128 for 4-wide fetch")
    memoryRegions.filter(_.executable).foreach { r =>
      require((r.base & 15) == 0 && (r.size & 15) == 0,
        "Executable memory regions must be 16-byte aligned for 4-wide fetch")
    }
    val inExec = memoryRegions.exists(r =>
      r.executable && !r.device && resetVector >= r.base && resetVector + 4 <= r.base + r.size
    )
    require(inExec, "resetVector must lie in executable non-device memory")

object DitDahA3Parameter:
  def formalUnit: DitDahA3Parameter = DitDahA3Parameter(
    archRegs = 8,
    intPrfEntries = 16,
    fpPrfEntries = 16,
    vectorPrfEntries = 16,
    robEntries = 8,
    intIqEntries = 4,
    fpIqEntries = 4,
    branchCheckpoints = 2,
    pmpEntries = 4,
    enableC = true,
    btbEntries = 8,
    tageEntries = 8,
    rasEntries = 4,
    ftqEntries = 4,
    lqEntries = 4,
    sqEntries = 4,
    l1DMshrEntries = 2,
    l1IBytes = 4096,
    l1DBytes = 4096,
    enableL1DPrefetch = false,
    virtualAddressBits = 48,
    l1ITlbEntries = 4,
    l1DTlbEntries = 4,
    l2TlbEntries = 16,
    asidBits = 4,
    vmidBits = 4,
    enableFormalLayers = true
  )

given upickle.default.ReadWriter[DitDahA3Parameter] =
  import DitDahA3Config.readBigInt
  import upickle.default.{read, writeJs}
  upickle.default.readwriter[ujson.Value].bimap[DitDahA3Parameter](
    p => ujson.Obj(
      "resetVector" -> ujson.Str(p.resetVector.toString),
      "hartCount" -> writeJs(p.hartCount),
      "fetchWidth" -> writeJs(p.fetchWidth),
      "decodeWidth" -> writeJs(p.decodeWidth),
      "renameWidth" -> writeJs(p.renameWidth),
      "retireWidth" -> writeJs(p.retireWidth),
      "archRegs" -> writeJs(p.archRegs),
      "intPrfEntries" -> writeJs(p.intPrfEntries),
      "fpPrfEntries" -> writeJs(p.fpPrfEntries),
      "robEntries" -> writeJs(p.robEntries),
      "intIqEntries" -> writeJs(p.intIqEntries),
      "fpIqEntries" -> writeJs(p.fpIqEntries),
      "branchCheckpoints" -> writeJs(p.branchCheckpoints),
      "enableM" -> writeJs(p.enableM),
      "enableA" -> writeJs(p.enableA),
      "enableF" -> writeJs(p.enableF),
      "enableD" -> writeJs(p.enableD),
      "enableC" -> writeJs(p.enableC),
      "enableBitManip" -> writeJs(p.enableBitManip),
      "enableZbc" -> writeJs(p.enableZbc),
      "enableZicond" -> writeJs(p.enableZicond),
      "enableZcb" -> writeJs(p.enableZcb),
      "enableZfa" -> writeJs(p.enableZfa),
      "enableZfhmin" -> writeJs(p.enableZfhmin),
      "enableZfh" -> writeJs(p.enableZfh),
      "enableZfbfmin" -> writeJs(p.enableZfbfmin),
      "enableZicbom" -> writeJs(p.enableZicbom),
      "enableZicboz" -> writeJs(p.enableZicboz),
      "enableVector" -> writeJs(p.enableVector),
      "vectorVlen" -> writeJs(p.vectorVlen),
      "vectorDlen" -> writeJs(p.vectorDlen),
      "vectorQueueEntries" -> writeJs(p.vectorQueueEntries),
      "vectorMemBits" -> writeJs(p.vectorMemBits),
      "vectorFmaPipes" -> writeJs(p.vectorFmaPipes),
      "vectorPrfEntries" -> writeJs(p.vectorPrfEntries),
      "enableZvfhmin" -> writeJs(p.enableZvfhmin),
      "enableZvfh" -> writeJs(p.enableZvfh),
      "enableZvfbfmin" -> writeJs(p.enableZvfbfmin),
      "enableZvfbfwma" -> writeJs(p.enableZvfbfwma),
      "enableZvbb" -> writeJs(p.enableZvbb),
      "enableZvkt" -> writeJs(p.enableZvkt),
      "enableSupervisor" -> writeJs(p.enableSupervisor),
      "enableHypervisor" -> writeJs(p.enableHypervisor),
      "pmpEntries" -> writeJs(p.pmpEntries),
      "btbEntries" -> writeJs(p.btbEntries),
      "tageEntries" -> writeJs(p.tageEntries),
      "rasEntries" -> writeJs(p.rasEntries),
      "ftqEntries" -> writeJs(p.ftqEntries),
      "lqEntries" -> writeJs(p.lqEntries),
      "sqEntries" -> writeJs(p.sqEntries),
      "l1DMshrEntries" -> writeJs(p.l1DMshrEntries),
      "physicalAddressBits" -> writeJs(p.physicalAddressBits),
      "virtualAddressBits" -> writeJs(p.virtualAddressBits),
      "l1ITlbEntries" -> writeJs(p.l1ITlbEntries),
      "l1DTlbEntries" -> writeJs(p.l1DTlbEntries),
      "l2TlbEntries" -> writeJs(p.l2TlbEntries),
      "asidBits" -> writeJs(p.asidBits),
      "vmidBits" -> writeJs(p.vmidBits),
      "enableSvinval" -> writeJs(p.enableSvinval),
      "enableSvpbmt" -> writeJs(p.enableSvpbmt),
      "enableSvnapot" -> writeJs(p.enableSvnapot),
      "enableSsnpm" -> writeJs(p.enableSsnpm),
      "enableSmstateen" -> writeJs(p.enableSmstateen),
      "enableSscofpmf" -> writeJs(p.enableSscofpmf),
      "axiDataBits" -> writeJs(p.axiDataBits),
      "l1IBytes" -> writeJs(p.l1IBytes),
      "l1DBytes" -> writeJs(p.l1DBytes),
      "enableL1DPrefetch" -> writeJs(p.enableL1DPrefetch),
      "l2CacheBytes" -> writeJs(p.l2CacheBytes),
      "l3CacheBytes" -> writeJs(p.l3CacheBytes),
      "chiInterconnect" -> writeJs(p.chiInterconnect),
      "chiTopology" -> writeJs(p.chiTopology),
      "chiNodeIdBits" -> writeJs(p.chiNodeIdBits),
      "chiDataBits" -> writeJs(p.chiDataBits),
      "chiLCreditDepth" -> writeJs(p.chiLCreditDepth),
      "chiPipelineStages" -> writeJs(p.chiPipelineStages),
      "chiEnableDct" -> writeJs(p.chiEnableDct),
      "chiEnableDmt" -> writeJs(p.chiEnableDmt),
      "enableChiSysco" -> writeJs(p.enableChiSysco),
      "externalChiMode" -> writeJs(p.externalChiMode),
      "externalAxi5" -> writeJs(p.externalAxi5),
      "enableCoherentDma" -> writeJs(p.enableCoherentDma),
      "enableDebug" -> writeJs(p.enableDebug),
      "jtagIdcode" -> ujson.Str(p.jtagIdcode.toString),
      "debugTriggers" -> writeJs(p.debugTriggers),
      "enablePowerCtrl" -> writeJs(p.enablePowerCtrl),
      "enableDftPins" -> writeJs(p.enableDftPins),
      "enableExternalResetVector" -> writeJs(p.enableExternalResetVector),
      "enablePerHartReset" -> writeJs(p.enablePerHartReset),
      "enableSmrnmi" -> writeJs(p.enableSmrnmi),
      "rnmiVector" -> ujson.Str(p.rnmiVector.toString),
      "enablePlic" -> writeJs(p.enablePlic),
      "plicSources" -> writeJs(p.plicSources),
      "plicPriorityBits" -> writeJs(p.plicPriorityBits),
      "enableEcc" -> writeJs(p.enableEcc),
      "reriRecords" -> writeJs(p.reriRecords),
      "enableTrace" -> writeJs(p.enableTrace),
      "enableFormalLayers" -> writeJs(p.enableFormalLayers),
      "memoryRegions" -> writeJs(p.memoryRegions)
    ),
    v =>
      val o = v.obj
      val d = DitDahA3Parameter()
      def get[T: upickle.default.Reader](k: String, default: T): T = o.get(k).map(read[T](_)).getOrElse(default)
      val vEnableF      = get("enableF", d.enableF)
      val vEnableBm     = get("enableBitManip", d.enableBitManip)
      val vEnableZfhmin = get("enableZfhmin", d.enableZfhmin)
      DitDahA3Parameter(
        resetVector = o.get("resetVector").map(readBigInt).getOrElse(d.resetVector),
        hartCount = get("hartCount", d.hartCount),
        fetchWidth = get("fetchWidth", d.fetchWidth),
        decodeWidth = get("decodeWidth", d.decodeWidth),
        renameWidth = get("renameWidth", d.renameWidth),
        retireWidth = get("retireWidth", d.retireWidth),
        archRegs = get("archRegs", d.archRegs),
        intPrfEntries = get("intPrfEntries", d.intPrfEntries),
        fpPrfEntries = get("fpPrfEntries", d.fpPrfEntries),
        robEntries = get("robEntries", d.robEntries),
        intIqEntries = get("intIqEntries", d.intIqEntries),
        fpIqEntries = get("fpIqEntries", d.fpIqEntries),
        branchCheckpoints = get("branchCheckpoints", d.branchCheckpoints),
        enableM = get("enableM", d.enableM),
        enableA = get("enableA", d.enableA),
        enableF = vEnableF,
        enableD = get("enableD", d.enableD),
        enableC = get("enableC", d.enableC),
        enableBitManip = vEnableBm,
        enableZbc = get("enableZbc", d.enableZbc && vEnableBm),
        enableZicond = get("enableZicond", d.enableZicond),
        enableZcb = get("enableZcb", d.enableZcb),
        enableZfa = get("enableZfa", d.enableZfa),
        enableZfhmin = vEnableZfhmin,
        enableZfh = get("enableZfh", d.enableZfh && vEnableF && vEnableZfhmin),
        enableZfbfmin = get("enableZfbfmin", d.enableZfbfmin && vEnableF),
        enableZicbom = get("enableZicbom", d.enableZicbom),
        enableZicboz = get("enableZicboz", d.enableZicboz),
        enableVector = get("enableVector", d.enableVector),
        vectorVlen = get("vectorVlen", d.vectorVlen),
        vectorDlen = get("vectorDlen", d.vectorDlen),
        vectorQueueEntries = get("vectorQueueEntries", d.vectorQueueEntries),
        vectorMemBits = get("vectorMemBits", d.vectorMemBits),
        vectorFmaPipes = get("vectorFmaPipes", d.vectorFmaPipes),
        vectorPrfEntries = get("vectorPrfEntries", d.vectorPrfEntries),
        enableZvfhmin = get("enableZvfhmin", d.enableZvfhmin),
        enableZvfh = get("enableZvfh", d.enableZvfh),
        enableZvfbfmin = get("enableZvfbfmin", d.enableZvfbfmin),
        enableZvfbfwma = get("enableZvfbfwma", d.enableZvfbfwma),
        enableZvbb = get("enableZvbb", d.enableZvbb),
        enableZvkt = get("enableZvkt", d.enableZvkt),
        enableSupervisor = get("enableSupervisor", d.enableSupervisor),
        enableHypervisor = get("enableHypervisor", d.enableHypervisor),
        pmpEntries = get("pmpEntries", d.pmpEntries),
        btbEntries = get("btbEntries", d.btbEntries),
        tageEntries = get("tageEntries", d.tageEntries),
        rasEntries = get("rasEntries", d.rasEntries),
        ftqEntries = get("ftqEntries", d.ftqEntries),
        lqEntries = get("lqEntries", d.lqEntries),
        sqEntries = get("sqEntries", d.sqEntries),
        l1DMshrEntries = get("l1DMshrEntries", d.l1DMshrEntries),
        physicalAddressBits = get("physicalAddressBits", d.physicalAddressBits),
        virtualAddressBits = get("virtualAddressBits", d.virtualAddressBits),
        l1ITlbEntries = get("l1ITlbEntries", d.l1ITlbEntries),
        l1DTlbEntries = get("l1DTlbEntries", d.l1DTlbEntries),
        l2TlbEntries = get("l2TlbEntries", d.l2TlbEntries),
        asidBits = get("asidBits", d.asidBits),
        vmidBits = get("vmidBits", d.vmidBits),
        enableSvinval = get("enableSvinval", d.enableSvinval),
        enableSvpbmt = get("enableSvpbmt", d.enableSvpbmt),
        enableSvnapot = get("enableSvnapot", d.enableSvnapot),
        enableSsnpm = get("enableSsnpm", d.enableSsnpm),
        enableSmstateen = get("enableSmstateen", d.enableSmstateen),
        enableSscofpmf = get("enableSscofpmf", d.enableSscofpmf),
        axiDataBits = get("axiDataBits", d.axiDataBits),
        l1IBytes = get("l1IBytes", d.l1IBytes),
        l1DBytes = get("l1DBytes", d.l1DBytes),
        enableL1DPrefetch = get("enableL1DPrefetch", d.enableL1DPrefetch),
        l2CacheBytes = get("l2CacheBytes", d.l2CacheBytes),
        l3CacheBytes = get("l3CacheBytes", d.l3CacheBytes),
        chiInterconnect = get("chiInterconnect", d.chiInterconnect),
        chiTopology = get("chiTopology", d.chiTopology),
        chiNodeIdBits = get("chiNodeIdBits", d.chiNodeIdBits),
        chiDataBits = get("chiDataBits", d.chiDataBits),
        chiLCreditDepth = get("chiLCreditDepth", d.chiLCreditDepth),
        chiPipelineStages = get("chiPipelineStages", d.chiPipelineStages),
        chiEnableDct = get("chiEnableDct", d.chiEnableDct),
        chiEnableDmt = get("chiEnableDmt", d.chiEnableDmt),
        enableChiSysco = get("enableChiSysco", d.enableChiSysco),
        externalChiMode = get("externalChiMode", d.externalChiMode),
        externalAxi5 = get("externalAxi5", d.externalAxi5),
        enableCoherentDma = get("enableCoherentDma", d.enableCoherentDma),
        enableDebug = get("enableDebug", d.enableDebug),
        jtagIdcode = o.get("jtagIdcode").map(readBigInt).getOrElse(d.jtagIdcode),
        debugTriggers = get("debugTriggers", d.debugTriggers),
        enablePowerCtrl = get("enablePowerCtrl", d.enablePowerCtrl),
        enableDftPins = get("enableDftPins", d.enableDftPins),
        enableExternalResetVector = get("enableExternalResetVector", d.enableExternalResetVector),
        enablePerHartReset = get("enablePerHartReset", d.enablePerHartReset),
        enableSmrnmi = get("enableSmrnmi", d.enableSmrnmi),
        rnmiVector = o.get("rnmiVector").map(readBigInt).getOrElse(d.rnmiVector),
        enablePlic = get("enablePlic", d.enablePlic),
        plicSources = get("plicSources", d.plicSources),
        plicPriorityBits = get("plicPriorityBits", d.plicPriorityBits),
        enableEcc = get("enableEcc", d.enableEcc),
        reriRecords = get("reriRecords", d.reriRecords),
        enableTrace = get("enableTrace", d.enableTrace),
        enableFormalLayers = get("enableFormalLayers", d.enableFormalLayers),
        memoryRegions = get("memoryRegions", d.memoryRegions)
      )
  )
