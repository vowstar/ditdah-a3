// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import java.nio.file.{Files, Path}

object DitDahA3Config:
  private[a3] def readBigInt(v: ujson.Value): BigInt = v match
    case ujson.Str(s) => BigInt(s)
    case ujson.Num(n) =>
      require(n.isWhole && math.abs(n) <= (1L << 53).toDouble,
        "Use a decimal string for integers outside exact JSON range")
      BigInt(n.toLong)
    case other => upickle.default.read[BigInt](other)

  def parameter(input: ujson.Value): DitDahA3Parameter =
    val original = if input.obj.contains("parameters") then input("parameters") else input
    val payload = ujson.read(ujson.write(original))
    val unknown = payload.obj.keySet.toSet -- DitDahA3Parameter().productElementNames.toSet
    require(unknown.isEmpty, "Unknown configuration fields: " + unknown.toSeq.sorted.mkString(", "))
    payload.obj.get("memoryRegions").foreach { regions =>
      val fields = MemoryRegion().productElementNames.toSet
      regions.arr.foreach { region =>
        val unknownRegion = region.obj.keySet.toSet -- fields
        require(unknownRegion.isEmpty, "Unknown memory region fields: " + unknownRegion.toSeq.sorted.mkString(", "))
      }
    }
    upickle.default.read[DitDahA3Parameter](payload)

  def document(p: DitDahA3Parameter): ujson.Value =
    val exts = Seq("I") ++
      (if p.enableM then Seq("M") else Seq.empty) ++
      (if p.enableA then Seq("A") else Seq.empty) ++
      (if p.enableF then Seq("F") else Seq.empty) ++
      (if p.enableD then Seq("D") else Seq.empty) ++
      (if p.enableC then Seq("C") else Seq.empty) ++
      (if p.enableBitManip then Seq("Zba", "Zbb", "Zbs") else Seq.empty) ++
      (if p.enableZicond then Seq("Zicond") else Seq.empty) ++
      (if p.enableZcb then Seq("Zcb") else Seq.empty) ++
      (if p.enableZfa then Seq("Zfa") else Seq.empty) ++
      (if p.enableZfhmin then Seq("Zfhmin") else Seq.empty) ++
      (if p.enableHypervisor then Seq("H") else Seq.empty) ++
      (if p.virtualAddressBits != 0 then
         Seq("Svade") ++
           (if p.enableSvinval then Seq("Svinval") else Seq.empty) ++
           (if p.enableSvpbmt then Seq("Svpbmt") else Seq.empty) ++
           (if p.enableSvnapot then Seq("Svnapot") else Seq.empty) ++
           (if p.enableSsnpm then Seq("Ssnpm") else Seq.empty)
       else Seq.empty)
    val privStr =
      if p.enableHypervisor then "M/S/U/H"
      else if p.enableSupervisor then "M/S/U"
      else "M"
    val transStr =
      if p.virtualAddressBits == 48 then (if p.enableHypervisor then "Sv48/Sv48x4" else "Sv48")
      else if p.virtualAddressBits == 39 then (if p.enableHypervisor then "Sv39/Sv39x4" else "Sv39")
      else "Bare"
    ujson.Obj(
      "product" -> p.productName,
      "schemaVersion" -> 1,
      "status" -> "development",
      "implementation" -> ujson.Obj(
        "extensions" -> ujson.Arr.from(exts.map(ujson.Str(_))),
        "privilege" -> privStr,
        "translation" -> transStr,
        "executionModel" -> "out-of-order",
        "fetchWidth" -> p.fetchWidth,
        "decodeWidth" -> p.decodeWidth,
        "renameWidth" -> p.renameWidth,
        "retireWidth" -> p.retireWidth,
        "robEntries" -> p.robEntries,
        "intPrfEntries" -> p.intPrfEntries,
        "fpPrfEntries" -> p.fpPrfEntries,
        "intIqEntries" -> p.intIqEntries,
        "fpIqEntries" -> p.fpIqEntries,
        "pmpEntries" -> p.pmpEntries,
        "branchCheckpoints" -> p.branchCheckpoints,
        "enableC" -> p.enableC,
        "btbEntries" -> p.btbEntries,
        "tageEntries" -> p.tageEntries,
        "rasEntries" -> p.rasEntries,
        "ftqEntries" -> p.ftqEntries,
        "lqEntries" -> p.lqEntries,
        "sqEntries" -> p.sqEntries,
        "l1DBytes" -> p.l1DBytes,
        "l1DMshrEntries" -> p.l1DMshrEntries,
        "enableTrace" -> p.enableTrace,
        "enableFormalLayers" -> p.enableFormalLayers,
        "isaComplete" -> false
      ),
      "target" -> ujson.Obj(
        "isa" -> "RVA23S64",
        "xlen" -> p.xlen,
        "maxHartCount" -> 16,
        "issueWidth" -> 4,
        "interconnect" -> "CHI-E"
      ),
      "parameters" -> upickle.default.writeJs(p)
    )

  private def rejects(body: => Unit): Unit =
    var failed = false
    try body
    catch case _: IllegalArgumentException => failed = true
    assert(failed, "Invalid DitDah-A3 configuration was accepted")

  def check(): Unit =
    val defaultCfg = DitDahA3Parameter()
    defaultCfg.validateRtl()
    assert(parameter(document(defaultCfg)) == defaultCfg)
    val formalCfg = DitDahA3Parameter.formalUnit
    formalCfg.validateRtl()
    assert(parameter(document(formalCfg)) == formalCfg)
    val target16 = DitDahA3Parameter(
      hartCount = 16,
      robEntries = 128,
      intPrfEntries = 160,
      intIqEntries = 16,
      branchCheckpoints = 8,
      virtualAddressBits = 48,
      l1IBytes = 65536,
      l1DBytes = 65536,
      l2CacheBytes = 524288,
      l3CacheBytes = 4194304,
      chiInterconnect = true,
      chiTopology = "Ring"
    )
    assert(parameter(document(target16)) == target16)
    rejects { target16.validateRtl() }
    rejects { DitDahA3Parameter(hartCount = 0); () }
    rejects { DitDahA3Parameter(hartCount = 17); () }
    rejects { DitDahA3Parameter(fetchWidth = 3); () }
    rejects { DitDahA3Parameter(robEntries = 24); () }
    rejects { DitDahA3Parameter(intPrfEntries = 32); () }
    rejects { DitDahA3Parameter(branchCheckpoints = 3); () }
    rejects { DitDahA3Parameter(externalChiMode = "ExposeRnf", chiInterconnect = false); () }
    rejects { DitDahA3Parameter(externalChiMode = "Rnf", chiInterconnect = false); () }
    rejects { DitDahA3Parameter(chiNodeIdBits = 6); () }
    rejects { DitDahA3Parameter(chiDataBits = 64); () }
    rejects { DitDahA3Parameter(chiPipelineStages = 2, chiLCreditDepth = 4); () }
    rejects { DitDahA3Parameter(externalAxi5 = true, chiInterconnect = false); () }
    rejects { DitDahA3Parameter(enableCoherentDma = true, chiInterconnect = false); () }
    val chiClusterCfg = DitDahA3Parameter(
      hartCount = 4,
      l2CacheBytes = 65536,
      chiInterconnect = true,
      chiTopology = "Crossbar",
      chiNodeIdBits = 7,
      chiDataBits = 256,
      chiLCreditDepth = 6,
      chiPipelineStages = 2,
      chiEnableDct = true,
      chiEnableDmt = true,
      externalChiMode = "Peer",
      externalAxi5 = true,
      enableCoherentDma = true
    )
    assert(parameter(document(chiClusterCfg)) == chiClusterCfg)
    val chiSmallL2 = DitDahA3Parameter(l2CacheBytes = 8192, chiInterconnect = true, externalChiMode = "Rnf")
    assert(parameter(document(chiSmallL2)) == chiSmallL2)
    rejects { DitDahA3Parameter(resetVector = BigInt(1)); () }
    rejects { DitDahA3Parameter(enableC = false, resetVector = BigInt(2)); () }
    rejects { DitDahA3Parameter(btbEntries = 12); () }
    rejects { DitDahA3Parameter(ftqEntries = 3); () }
    rejects { DitDahA3Parameter(lqEntries = 3); () }
    rejects { DitDahA3Parameter(sqEntries = 5); () }
    rejects { DitDahA3Parameter(l1DMshrEntries = 3); () }
    rejects { DitDahA3Parameter(l1DBytes = 8192); () }
    rejects { DitDahA3Parameter(fpPrfEntries = 32); () }
    rejects { DitDahA3Parameter(enableF = false, enableD = true); () }
    rejects { DitDahA3Parameter(enableC = false, enableZcb = true); () }
    rejects { DitDahA3Parameter(pmpEntries = 8); () }
    rejects { parameter(ujson.Obj("unknownField" -> 1)); () }
    println("DitDah-A3 configuration contracts passed")

  def main(args: Array[String]): Unit =
    if args.sameElements(Array("--check")) then
      check()
      return
    var param = DitDahA3Parameter()
    var rtl = false
    var output = Path.of("result", "ditdah_a3_config.json")
    var idx = 0
    while idx < args.length do
      args(idx) match
        case "--rtl" =>
          rtl = true
          idx += 1
        case "--config" if idx + 1 < args.length =>
          param = parameter(ujson.read(Files.readString(Path.of(args(idx + 1)))))
          idx += 2
        case "--output" if idx + 1 < args.length =>
          output = Path.of(args(idx + 1))
          idx += 2
        case _ =>
          throw IllegalArgumentException(
            "Usage: configure-ditdah-a3 [--rtl] [--config input.json] [--output config.json] | --check"
          )
    if rtl then param.validateRtl()
    Option(output.toAbsolutePath.getParent).foreach(Files.createDirectories(_))
    Files.writeString(output, ujson.write(document(param), indent = 2) + "\n")
    println(output)
