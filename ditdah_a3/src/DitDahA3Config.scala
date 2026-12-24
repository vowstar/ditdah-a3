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
      (if p.enableC then Seq("C", "Zcmop") else Seq.empty) ++
      Seq("Zimop", "Zawrs") ++
      (if p.enableBitManip then Seq("Zba", "Zbb", "Zbs") else Seq.empty) ++
      (if p.enableZbc then Seq("Zbc") else Seq.empty) ++
      (if p.enableZicond then Seq("Zicond") else Seq.empty) ++
      (if p.enableZcb then Seq("Zcb") else Seq.empty) ++
      (if p.enableZfa then Seq("Zfa") else Seq.empty) ++
      (if p.enableZfhmin then Seq("Zfhmin") else Seq.empty) ++
      (if p.enableZfh then Seq("Zfh") else Seq.empty) ++
      (if p.enableZfbfmin then Seq("Zfbfmin") else Seq.empty) ++
      (if p.enableZicbom then Seq("Zicbom") else Seq.empty) ++
      (if p.enableZicboz then Seq("Zicboz") else Seq.empty) ++
      (if p.enableZicbom || p.enableZicboz then Seq("Zic64b") else Seq.empty) ++
      (if p.enableVector then Seq("V") else Seq.empty) ++
      (if p.enableZvfhmin then Seq("Zvfhmin") else Seq.empty) ++
      (if p.enableZvfh then Seq("Zvfh") else Seq.empty) ++
      (if p.enableZvfbfmin then Seq("Zvfbfmin") else Seq.empty) ++
      (if p.enableZvfbfwma then Seq("Zvfbfwma") else Seq.empty) ++
      (if p.enableZvbb then Seq("Zvbb") else Seq.empty) ++
      (if p.enableZvkt then Seq("Zvkt") else Seq.empty) ++
      (if p.enableHypervisor then Seq("H") else Seq.empty) ++
      (if p.enableSmstateen then Seq("Smstateen") ++ (if p.enableSupervisor then Seq("Sstateen") else Seq.empty) else Seq.empty) ++
      (if p.enableSscofpmf then Seq("Zihpm") ++ (if p.enableSupervisor then Seq("Sscofpmf") else Seq.empty) else Seq.empty) ++
      (if p.virtualAddressBits != 0 then
         Seq("Svade") ++
           (if p.enableSvinval then Seq("Svinval") else Seq.empty) ++
           (if p.enableSvpbmt then Seq("Svpbmt") else Seq.empty) ++
           (if p.enableSvnapot then Seq("Svnapot") else Seq.empty) ++
           (if p.enableSsnpm then Seq("Ssnpm") else Seq.empty)
       else Seq.empty) ++
      (if p.debugTriggers > 0 then Seq("Sdtrig") else Seq.empty) ++
      (if p.enableSmrnmi then Seq("Smrnmi") else Seq.empty)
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
        "vectorPrfEntries" -> p.vectorPrfEntries,
        "intIqEntries" -> p.intIqEntries,
        "fpIqEntries" -> p.fpIqEntries,
        "enableVector" -> p.enableVector,
        "vectorVlen" -> p.vectorVlen,
        "vectorDlen" -> p.vectorDlen,
        "vectorQueueEntries" -> p.vectorQueueEntries,
        "vectorMemBits" -> p.vectorMemBits,
        "vectorFmaPipes" -> p.vectorFmaPipes,
        "pmpEntries" -> p.pmpEntries,
        "branchCheckpoints" -> p.branchCheckpoints,
        "enableC" -> p.enableC,
        "btbEntries" -> p.btbEntries,
        "tageEntries" -> p.tageEntries,
        "rasEntries" -> p.rasEntries,
        "ftqEntries" -> p.ftqEntries,
        "lqEntries" -> p.lqEntries,
        "sqEntries" -> p.sqEntries,
        "l1IBytes" -> p.l1IBytes,
        "l1DBytes" -> p.l1DBytes,
        "l1DMshrEntries" -> p.l1DMshrEntries,
        "l2TlbEntries" -> p.l2TlbEntries,
        "enableDebug" -> p.enableDebug,
        "debugTriggers" -> p.debugTriggers,
        "enablePowerCtrl" -> p.enablePowerCtrl,
        "enableDftPins" -> p.enableDftPins,
        "enableExternalResetVector" -> p.enableExternalResetVector,
        "enablePerHartReset" -> p.enablePerHartReset,
        "enableSmrnmi" -> p.enableSmrnmi,
        "enablePlic" -> p.enablePlic,
        "plicSources" -> p.plicSources,
        "plicPriorityBits" -> p.plicPriorityBits,
        "enableEcc" -> p.enableEcc,
        "reriRecords" -> p.reriRecords,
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
    assert(defaultCfg.l1IBytes == 32768 && defaultCfg.l1ISets == 128)
    assert(defaultCfg.robEntries == 128 && defaultCfg.intPrfEntries == 160 && defaultCfg.fpPrfEntries == 128)
    assert(defaultCfg.intIqEntries == 24 && defaultCfg.fpIqEntries == 12)
    assert(defaultCfg.branchCheckpoints == 32 && defaultCfg.btbEntries == 1024 && defaultCfg.tageEntries == 1024)
    assert(defaultCfg.ftqEntries == 64 && defaultCfg.lqEntries == 64 && defaultCfg.sqEntries == 32 && defaultCfg.l1DMshrEntries == 8)
    assert(defaultCfg.l2TlbEntries == 512)
    val formalCfg = DitDahA3Parameter.formalUnit
    formalCfg.validateRtl()
    assert(parameter(document(formalCfg)) == formalCfg)
    assert(formalCfg.l1IBytes == 4096 && formalCfg.l1ISets == 16 && formalCfg.l2TlbEntries == 16)
    for icBytes <- Seq(0, 4096, 16384, 32768, 65536) do
      val icCfg = DitDahA3Parameter(l1IBytes = icBytes)
      icCfg.validateRtl()
      assert(parameter(document(icCfg)) == icCfg)
    val wideOooCfg = DitDahA3Parameter(
      l1IBytes = 65536,
      l1DBytes = 65536,
      robEntries = 128,
      intPrfEntries = 160,
      fpPrfEntries = 128,
      intIqEntries = 24,
      fpIqEntries = 12,
      branchCheckpoints = 32,
      btbEntries = 512,
      tageEntries = 512,
      rasEntries = 16,
      ftqEntries = 64,
      lqEntries = 64,
      sqEntries = 32,
      l1DMshrEntries = 8,
      l2TlbEntries = 1024
    )
    wideOooCfg.validateRtl()
    assert(parameter(document(wideOooCfg)) == wideOooCfg)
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
    target16.validateRtl()
    rejects { DitDahA3Parameter(l3CacheBytes = 524288, chiInterconnect = false).validateRtl() }
    rejects { DitDahA3Parameter(l3CacheBytes = 262144); () }
    rejects { DitDahA3Parameter(l3CacheBytes = 16777216); () }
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
    rejects { DitDahA3Parameter(btbEntries = 2048); () }
    rejects { DitDahA3Parameter(tageEntries = 2048); () }
    rejects { DitDahA3Parameter(ftqEntries = 3); () }
    rejects { DitDahA3Parameter(ftqEntries = 128); () }
    rejects { DitDahA3Parameter(lqEntries = 3); () }
    rejects { DitDahA3Parameter(sqEntries = 5); () }
    rejects { DitDahA3Parameter(sqEntries = 64); () }
    rejects { DitDahA3Parameter(l1DMshrEntries = 3); () }
    rejects { DitDahA3Parameter(l1DMshrEntries = 16); () }
    rejects { DitDahA3Parameter(l1IBytes = 8192); () }
    rejects { DitDahA3Parameter(l1IBytes = 131072); () }
    rejects { DitDahA3Parameter(l1DBytes = 8192); () }
    rejects { DitDahA3Parameter(l2TlbEntries = 32); () }
    rejects { DitDahA3Parameter(l2TlbEntries = 2048); () }
    rejects { DitDahA3Parameter(robEntries = 256); () }
    rejects { DitDahA3Parameter(intIqEntries = 20); () }
    rejects { DitDahA3Parameter(branchCheckpoints = 64); () }
    rejects { DitDahA3Parameter(fpPrfEntries = 32); () }
    rejects { DitDahA3Parameter(enableF = false, enableD = true); () }
    rejects { DitDahA3Parameter(enableC = false, enableZcb = true); () }
    rejects { DitDahA3Parameter(pmpEntries = 8); () }
    val defaultExts = document(defaultCfg)("implementation")("extensions").arr.map(_.str).toSet
    for ext <- Seq(
      "Zbc", "Zfh", "Zfbfmin", "Zicbom", "Zicboz", "Zic64b",
      "Zihpm", "Sscofpmf", "Smstateen", "Sstateen",
      "V", "Zvfhmin", "Zvfh", "Zvfbfmin", "Zvbb", "Zvkt"
    ) do
      assert(defaultExts.contains(ext), s"Default configuration missing extension $ext")
    rejects { DitDahA3Parameter(enableZfhmin = false, enableZfh = true); () }
    rejects {
      DitDahA3Parameter(
        enableF = false, enableD = false, enableZfa = false,
        enableZfhmin = false, enableZfh = false, enableZfbfmin = true,
        enableVector = false, enableZvfhmin = false, enableZvfh = false,
        enableZvfbfmin = false, enableZvfbfwma = false, enableZvbb = false, enableZvkt = false
      ); ()
    }
    val legacyJson = ujson.Obj(
      "enableBitManip" -> false,
      "enableZfhmin" -> false
    )
    val legacyCfg = parameter(legacyJson)
    assert(!legacyCfg.enableZbc && !legacyCfg.enableZfh && legacyCfg.enableZfbfmin)
    val scalarToggleOff = DitDahA3Parameter(
      enableZbc = false,
      enableZfh = false,
      enableZfbfmin = false,
      enableZicbom = false,
      enableZicboz = false,
      enableSmstateen = false,
      enableSscofpmf = false
    )
    scalarToggleOff.validateRtl()
    assert(parameter(document(scalarToggleOff)) == scalarToggleOff)
    val toggleOffExts = document(scalarToggleOff)("implementation")("extensions").arr.map(_.str).toSet
    for ext <- Seq("Zbc", "Zfh", "Zfbfmin", "Zicbom", "Zicboz", "Zic64b", "Zihpm", "Sscofpmf", "Smstateen", "Sstateen") do
      assert(!toggleOffExts.contains(ext), s"Disabled extension $ext still advertised")
    for (vlen, dlen, memBits, pipes, vprf) <- Seq(
      (128, 128, 128, 2, 64),
      (256, 128, 128, 2, 96),
      (512, 256, 256, 2, 128),
      (512, 512, 512, 1, 40)
    ) do
      val vecCfg = DitDahA3Parameter(
        vectorVlen = vlen,
        vectorDlen = dlen,
        vectorMemBits = memBits,
        vectorFmaPipes = pipes,
        vectorPrfEntries = vprf
      )
      vecCfg.validateRtl()
      assert(parameter(document(vecCfg)) == vecCfg)
    val noVecCfg = DitDahA3Parameter(
      enableVector = false,
      enableZvfhmin = false,
      enableZvfh = false,
      enableZvfbfmin = false,
      enableZvfbfwma = false,
      enableZvbb = false,
      enableZvkt = false
    )
    noVecCfg.validateRtl()
    assert(parameter(document(noVecCfg)) == noVecCfg)
    rejects { DitDahA3Parameter(vectorVlen = 64); () }
    rejects { DitDahA3Parameter(vectorVlen = 128, vectorDlen = 256); () }
    rejects { DitDahA3Parameter(vectorDlen = 128, vectorMemBits = 256); () }
    rejects { DitDahA3Parameter(vectorQueueEntries = 2); () }
    rejects { DitDahA3Parameter(vectorFmaPipes = 3); () }
    rejects { DitDahA3Parameter(vectorPrfEntries = 32); () }
    rejects { DitDahA3Parameter(vectorPrfEntries = 16); () }
    rejects { DitDahA3Parameter(enableD = false, enableVector = true); () }
    rejects { DitDahA3Parameter(enableVector = false, enableZvfhmin = true); () }
    rejects { DitDahA3Parameter(enableVector = false, enableZvfh = true, enableZvfhmin = false); () }
    rejects { DitDahA3Parameter(enableVector = false, enableZvfbfmin = true, enableZvfhmin = false, enableZvfh = false); () }
    rejects { DitDahA3Parameter(enableVector = false, enableZvbb = true, enableZvfhmin = false, enableZvfh = false, enableZvfbfmin = false); () }
    rejects { DitDahA3Parameter(enableVector = false, enableZvkt = true, enableZvfhmin = false, enableZvfh = false, enableZvfbfmin = false, enableZvbb = false); () }
    rejects { parameter(ujson.Obj("unknownField" -> 1)); () }
    val tapeoutCfg = DitDahA3Parameter(
      enableDebug = true,
      debugTriggers = 4,
      enablePowerCtrl = true,
      enableDftPins = true,
      enableExternalResetVector = true,
      enablePerHartReset = true,
      enableSmrnmi = true,
      rnmiVector = BigInt("00000100", 16)
    )
    tapeoutCfg.validateRtl()
    assert(parameter(document(tapeoutCfg)) == tapeoutCfg)
    val tapeoutExts = document(tapeoutCfg)("implementation")("extensions").arr.map(_.str).toSet
    assert(tapeoutExts.contains("Sdtrig") && tapeoutExts.contains("Smrnmi"))
    rejects { DitDahA3Parameter(debugTriggers = 3); () }
    rejects { DitDahA3Parameter(jtagIdcode = BigInt(0)); () }
    rejects { DitDahA3Parameter(rnmiVector = BigInt(1)); () }
    val plicRasCfg = DitDahA3Parameter(
      hartCount = 2,
      l2CacheBytes = 65536,
      chiInterconnect = true,
      enablePlic = true,
      plicSources = 63,
      plicPriorityBits = 4,
      enableEcc = true,
      reriRecords = 4,
      enableSmrnmi = true,
      rnmiVector = BigInt("00000100", 16)
    )
    plicRasCfg.validateRtl()
    assert(parameter(document(plicRasCfg)) == plicRasCfg)
    assert(!defaultCfg.enablePlic && !defaultCfg.enableEcc)
    rejects { DitDahA3Parameter(plicSources = 0); () }
    rejects { DitDahA3Parameter(plicSources = 64); () }
    rejects { DitDahA3Parameter(plicPriorityBits = 0); () }
    rejects { DitDahA3Parameter(plicPriorityBits = 9); () }
    rejects { DitDahA3Parameter(reriRecords = 0); () }
    rejects { DitDahA3Parameter(reriRecords = 17); () }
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
