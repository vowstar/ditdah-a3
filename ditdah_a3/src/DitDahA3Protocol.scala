// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3.protocol

import com.vowstar.ditdah.a3.Decoupled
import java.lang.foreign.Arena
import mainargs.TokensReader
import me.jiuyang.syntheke.*
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}
import scala.util.Try
import upickle.default.{ReadWriter, Writer}

class ClockBundle extends Bundle:
  val clock = Aligned(Clock())

class ResetBundle extends Bundle:
  val reset = Aligned(Reset())

class PulseBundle extends Bundle:
  val tick = Aligned(Bool())

final case class AddressRange(name: String, base: BigInt, size: BigInt):
  def end: BigInt = base + size
  def overlaps(other: AddressRange): Boolean =
    size > 0 && other.size > 0 && base < other.end && other.base < end

object AddressRange:
  given ReadWriter[AddressRange] = upickle.default.readwriter[ujson.Value].bimap[AddressRange](
    r => ujson.Obj(
      "name" -> ujson.Str(r.name),
      "base" -> ujson.Str(f"0x${r.base}%x"),
      "size" -> ujson.Str(f"0x${r.size}%x")
    ),
    v =>
      val o = v.obj
      def parseHexOrDec(x: ujson.Value): BigInt = x match
        case ujson.Str(s) if s.startsWith("0x") || s.startsWith("0X") => BigInt(s.drop(2), 16)
        case ujson.Str(s) => BigInt(s)
        case ujson.Num(n) => BigInt(n.toLong)
        case other => upickle.default.read[BigInt](other)
      AddressRange(o("name").str, parseHexOrDec(o("base")), parseHexOrDec(o("size")))
  )

given TokensReader.Simple[AddressRange] with
  def shortName: String = "address-range"
  def read(values: Seq[String]): Either[String, AddressRange] =
    Try(upickle.default.read[AddressRange](values.head)).toEither.left.map(_.getMessage)

given TokensReader.Simple[Vector[AddressRange]] with
  def shortName: String = "address-ranges"
  def read(values: Seq[String]): Either[String, Vector[AddressRange]] =
    Try(upickle.default.read[Vector[AddressRange]](values.head)).toEither.left.map(_.getMessage)

object ClockDomain extends DomainKind("clock"):
  final case class Properties(frequencyHz: Long) extends DomainProperties derives Writer

object ResetDomain extends DomainKind("reset"):
  final case class Properties(
    activeHigh: Boolean,
    synchronous: Boolean,
    clock: DomainRef[ClockDomain.type]
  ) extends DomainProperties derives Writer

  override def mapDomains(properties: Properties)(f: DomainMap): Properties =
    properties.copy(clock = f(properties.clock))

object ClockProtocol extends Protocol:
  type ClockRef = DomainRef[ClockDomain.type]

  final case class EdgeValue(frequencyHz: Option[Long]) derives Writer

  type Down = Endpoint[Unit, ClockRef]
  type Up   = Endpoint[Unit, ClockRef]
  type Edge = EdgeValue

  def negotiate(down: Down, up: Up, check: Protocol.Check): Edge =
    for d <- down.facts do
      check(d.properties.map(_.frequencyHz > 0L), s"clock frequency must be positive on $d")
    for u <- up.facts do
      check(u.properties.map(_.frequencyHz > 0L), s"clock frequency must be positive on $u")
    for d <- down.facts; u <- up.facts do
      check(
        for _ <- d.properties; _ <- u.properties yield d == u,
        s"clock domain mismatch: source $d vs sink $u"
      )
    val freq = down.facts.flatMap(_.properties).orElse(up.facts.flatMap(_.properties)).map(_.frequencyHz)
    EdgeValue(freq)

  override def mapDomains(down: Down, up: Up, edge: Edge)(f: DomainMap): (Down, Up, Edge) =
    (down.map(identity, f(_)), up.map(identity, f(_)), edge)

  def portType(edge: Edge): ProtocolInterface.Bundle =
    ProtocolInterface.Bundle(Vector(ProtocolInterface.Field("clock", ProtocolInterface.Clock)))

object ResetProtocol extends Protocol:
  type ResetRef = DomainRef[ResetDomain.type]

  final case class Shape(activeHigh: Boolean = true, synchronous: Boolean = true) derives Writer
  final case class EdgeValue(
    activeHigh: Boolean,
    synchronous: Boolean,
    releaseClockHz: Option[Long]
  ) derives Writer

  type Down = Endpoint[Shape, ResetRef]
  type Up   = Endpoint[Shape, ResetRef]
  type Edge = EdgeValue

  def negotiate(down: Down, up: Up, check: Protocol.Check): Edge =
    check(down.params == up.params, s"reset shape mismatch: ${down.params} vs ${up.params}")
    for r <- down.facts ++ up.facts do
      check(
        r.properties.map(p => p.activeHigh == down.params.activeHigh && p.synchronous == down.params.synchronous),
        s"reset polarity/sync mismatch on $r"
      )
      check(
        r.properties.flatMap(_.clock.properties).map(_.frequencyHz > 0L),
        s"reset release clock frequency must be positive on $r"
      )
    for d <- down.facts; u <- up.facts do
      check(
        for _ <- d.properties; _ <- u.properties yield d == u,
        s"reset domain mismatch: source $d vs sink $u"
      )
    val relFreq = down.facts.orElse(up.facts).flatMap(_.properties).flatMap(_.clock.properties).map(_.frequencyHz)
    EdgeValue(down.params.activeHigh, down.params.synchronous, relFreq)

  override def mapDomains(down: Down, up: Up, edge: Edge)(f: DomainMap): (Down, Up, Edge) =
    (down.map(identity, f(_)), up.map(identity, f(_)), edge)

  def portType(edge: Edge): ProtocolInterface.Bundle =
    ProtocolInterface.Bundle(Vector(ProtocolInterface.Field("reset", ProtocolInterface.Reset)))

object PulseProtocol extends Protocol:
  type ClockRef = DomainRef[ClockDomain.type]
  type ResetRef = DomainRef[ResetDomain.type]

  final case class Facts(clock: ClockRef, reset: ResetRef, targetHz: Long) derives Writer
  final case class EdgeValue(clockHz: Option[Long], targetHz: Long) derives Writer

  type Down = Endpoint[Unit, Facts]
  type Up   = Endpoint[Unit, Facts]
  type Edge = EdgeValue

  def negotiate(down: Down, up: Up, check: Protocol.Check): Edge =
    for f <- down.facts ++ up.facts do
      check(f.targetHz > 0L, s"pulse target frequency must be positive, got ${f.targetHz}")
      check(
        f.clock.properties.map(_.frequencyHz >= f.targetHz),
        s"clock ${f.clock} is slower than pulse target ${f.targetHz} Hz"
      )
      check(
        for rp <- f.reset.properties; _ <- f.clock.properties yield rp.clock == f.clock,
        s"pulse reset ${f.reset} is not synchronized to clock ${f.clock}"
      )
    for d <- down.facts; u <- up.facts do
      check(
        for _ <- d.clock.properties; _ <- u.clock.properties yield d.clock == u.clock,
        s"pulse clock domain mismatch: source ${d.clock} vs sink ${u.clock}"
      )
      check(
        for _ <- d.reset.properties; _ <- u.reset.properties yield d.reset == u.reset,
        s"pulse reset domain mismatch: source ${d.reset} vs sink ${u.reset}"
      )
      check(d.targetHz == u.targetHz, s"pulse rate mismatch: source ${d.targetHz} Hz vs sink ${u.targetHz} Hz")
    val target = down.facts.orElse(up.facts).map(_.targetHz).getOrElse(1000000L)
    val clkHz = down.facts.orElse(up.facts).flatMap(_.clock.properties).map(_.frequencyHz)
    EdgeValue(clkHz, target)

  override def mapDomains(down: Down, up: Up, edge: Edge)(f: DomainMap): (Down, Up, Edge) =
    (
      down.map(identity, x => x.copy(clock = f(x.clock), reset = f(x.reset))),
      up.map(identity, x => x.copy(clock = f(x.clock), reset = f(x.reset))),
      edge
    )

  def portType(edge: Edge): ProtocolInterface.Bundle =
    ProtocolInterface.Bundle(Vector(ProtocolInterface.Field("tick", ProtocolInterface.Bool)))

object StatusProtocol extends Protocol:
  type ClockRef = DomainRef[ClockDomain.type]
  final case class Facts(clock: ClockRef) derives Writer

  type Down = Endpoint[Unit, Facts]
  type Up   = Endpoint[Unit, Facts]
  type Edge = Unit

  def negotiate(down: Down, up: Up, check: Protocol.Check): Edge =
    for d <- down.facts; u <- up.facts do
      check(
        for _ <- d.clock.properties; _ <- u.clock.properties yield d.clock == u.clock,
        s"status clock domain mismatch: ${d.clock} vs ${u.clock}"
      )
    ()

  override def mapDomains(down: Down, up: Up, edge: Edge)(f: DomainMap): (Down, Up, Edge) =
    (down.map(identity, x => Facts(f(x.clock))), up.map(identity, x => Facts(f(x.clock))), edge)

  def portType(edge: Edge): ProtocolInterface.Bundle =
    ProtocolInterface.Bundle(
      Vector(
        ProtocolInterface.Field("trapped", ProtocolInterface.Bool),
        ProtocolInterface.Field("busy", ProtocolInterface.Bool)
      )
    )

object Axi4Protocol extends Protocol:
  type ClockRef = DomainRef[ClockDomain.type]
  type ResetRef = DomainRef[ResetDomain.type]

  val validDataBits: Set[Int] = Set(32, 64, 128, 256, 512, 1024)

  final case class Shape(
    addressBits: Int,
    dataBits: Int,
    idBits: Int,
    regionBits: Int = 4,
    userBits: Int = 0
  ) derives Writer

  final case class MasterFacts(
    clock: ClockRef,
    reset: ResetRef,
    maxBurstLen: Int = 256,
    supportsExclusive: Boolean = false
  ) derives Writer

  final case class SlaveFacts(
    clock: ClockRef,
    reset: ResetRef,
    regions: Vector[AddressRange],
    maxBurstLen: Int = 256,
    supportsExclusive: Boolean = false
  ) derives Writer

  final case class EdgeValue(
    addressBits: Int,
    dataBits: Int,
    idBits: Int,
    regionBits: Int,
    userBits: Int,
    maxBurstLen: Int,
    supportsExclusive: Boolean,
    regions: Vector[AddressRange]
  ) derives Writer

  type Down = Endpoint[Shape, MasterFacts]
  type Up   = Endpoint[Shape, SlaveFacts]
  type Edge = EdgeValue

  def forwardMaster(master: Down): Either[String, Down] = Right(master)

  def negotiate(down: Down, up: Up, check: Protocol.Check): Edge =
    val m = down.params
    val s = up.params
    check(m.addressBits >= 12 && m.addressBits <= 64, s"AXI4 address width ${m.addressBits} out of [12, 64]")
    check(m.addressBits == s.addressBits, s"AXI4 address width mismatch: master ${m.addressBits} vs slave ${s.addressBits}")
    check(validDataBits.contains(m.dataBits), s"unsupported AXI4 data width ${m.dataBits}")
    check(m.dataBits == s.dataBits, s"AXI4 data width mismatch: master ${m.dataBits} vs slave ${s.dataBits}")
    check(m.idBits >= 1 && m.idBits == s.idBits, s"AXI4 ID width mismatch: master ${m.idBits} vs slave ${s.idBits}")
    check(m.regionBits == 0 || m.regionBits == 4, s"AXI4 region width must be 0 or 4, got ${m.regionBits}")
    check(m.regionBits == s.regionBits, s"AXI4 region width mismatch: master ${m.regionBits} vs slave ${s.regionBits}")
    check(m.userBits >= 0 && m.userBits == s.userBits, s"AXI4 user width mismatch: master ${m.userBits} vs slave ${s.userBits}")

    for mf <- down.facts do
      check(mf.maxBurstLen >= 1 && mf.maxBurstLen <= 256, s"AXI4 master maxBurstLen ${mf.maxBurstLen} out of [1, 256]")
      check(
        for rp <- mf.reset.properties; _ <- mf.clock.properties yield rp.clock == mf.clock,
        s"AXI4 master reset ${mf.reset} is not synchronized to clock ${mf.clock}"
      )
    for sf <- up.facts do
      check(sf.maxBurstLen >= 1 && sf.maxBurstLen <= 256, s"AXI4 slave maxBurstLen ${sf.maxBurstLen} out of [1, 256]")
      check(
        for rp <- sf.reset.properties; _ <- sf.clock.properties yield rp.clock == sf.clock,
        s"AXI4 slave reset ${sf.reset} is not synchronized to clock ${sf.clock}"
      )

    for mf <- down.facts; sf <- up.facts do
      check(
        for _ <- mf.clock.properties; _ <- sf.clock.properties yield mf.clock == sf.clock,
        s"AXI4 clock domain mismatch: master ${mf.clock} vs slave ${sf.clock}"
      )
      check(
        for _ <- mf.reset.properties; _ <- sf.reset.properties yield mf.reset == sf.reset,
        s"AXI4 reset domain mismatch: master ${mf.reset} vs slave ${sf.reset}"
      )
      check(
        mf.maxBurstLen <= sf.maxBurstLen,
        s"AXI4 burst length mismatch: master maxBurstLen ${mf.maxBurstLen} exceeds slave ${sf.maxBurstLen}"
      )
      if mf.supportsExclusive then
        check(sf.supportsExclusive, "AXI4 exclusive access required by master but unsupported by slave")

    val addrLimitOpt = Option.when(m.addressBits >= 12 && m.addressBits <= 64)(BigInt(1) << m.addressBits)
    val regions = up.facts.map(_.regions).getOrElse(Vector.empty)
    for r <- regions do
      check(r.size > 0, s"AXI4 region '${r.name}' must have positive size")
      for addrLimit <- addrLimitOpt do
        check(r.base >= 0 && r.end <= addrLimit, f"AXI4 region '${r.name}' [0x${r.base}%x, 0x${r.end}%x) exceeds ${m.addressBits}-bit address space")
    for i <- regions.indices; j <- (i + 1) until regions.size do
      val a = regions(i)
      val b = regions(j)
      check(!a.overlaps(b), f"overlapping AXI4 address regions '${a.name}' [0x${a.base}%x, 0x${a.end}%x) and '${b.name}' [0x${b.base}%x, 0x${b.end}%x)")

    val negotiatedBurst = (down.facts.map(_.maxBurstLen), up.facts.map(_.maxBurstLen)) match
      case (Some(mb), Some(sb)) => math.min(mb, sb)
      case (Some(mb), None)     => mb
      case (None, Some(sb))     => sb
      case (None, None)         => 256
    val negotiatedExcl = down.facts.exists(_.supportsExclusive) && up.facts.forall(_.supportsExclusive)

    EdgeValue(
      addressBits = m.addressBits,
      dataBits = m.dataBits,
      idBits = m.idBits,
      regionBits = m.regionBits,
      userBits = m.userBits,
      maxBurstLen = negotiatedBurst,
      supportsExclusive = negotiatedExcl,
      regions = regions
    )

  override def mapDomains(down: Down, up: Up, edge: Edge)(f: DomainMap): (Down, Up, Edge) =
    (
      down.map(identity, m => m.copy(clock = f(m.clock), reset = f(m.reset))),
      up.map(identity, s => s.copy(clock = f(s.clock), reset = f(s.reset))),
      edge
    )

  private def decoupled(bits: ProtocolInterface.BaseType): ProtocolInterface.Bundle =
    ProtocolInterface.Bundle(
      Vector(
        ProtocolInterface.Field("ready", ProtocolInterface.Bool, flipped = true),
        ProtocolInterface.Field("valid", ProtocolInterface.Bool),
        ProtocolInterface.Field("bits", bits)
      )
    )

  def portType(edge: Edge): ProtocolInterface.Bundle =
    import ProtocolInterface.*
    val regionOpt = Option.when(edge.regionBits > 0)(Field("region", UInt(edge.regionBits))).toVector
    val userOpt = Option.when(edge.userBits > 0)(Field("user", UInt(edge.userBits))).toVector
    val axiAddr = Bundle(
      Vector(
        Field("id", UInt(edge.idBits)),
        Field("addr", UInt(edge.addressBits)),
        Field("len", UInt(8)),
        Field("size", UInt(3)),
        Field("burst", UInt(2)),
        Field("lock", Bool),
        Field("cache", UInt(4)),
        Field("prot", UInt(3)),
        Field("qos", UInt(4))
      ) ++ regionOpt ++ userOpt
    )
    val axiWrite = Bundle(
      Vector(
        Field("data", UInt(edge.dataBits)),
        Field("strb", UInt(edge.dataBits / 8)),
        Field("last", Bool)
      ) ++ userOpt
    )
    val axiResp = Bundle(
      Vector(
        Field("id", UInt(edge.idBits)),
        Field("resp", UInt(2))
      ) ++ userOpt
    )
    val axiRead = Bundle(
      Vector(
        Field("id", UInt(edge.idBits)),
        Field("data", UInt(edge.dataBits)),
        Field("resp", UInt(2)),
        Field("last", Bool)
      ) ++ userOpt
    )
    Bundle(
      Vector(
        Field("aw", decoupled(axiAddr)),
        Field("w", decoupled(axiWrite)),
        Field("b", decoupled(axiResp), flipped = true),
        Field("ar", decoupled(axiAddr)),
        Field("r", decoupled(axiRead), flipped = true)
      )
    )

/** AMBA AXI5 L1 practical-subset Syntheke protocol (backward-compatible with AXI4). */
object Axi5Protocol extends Protocol:
  type ClockRef = DomainRef[ClockDomain.type]
  type ResetRef = DomainRef[ResetDomain.type]

  val validDataBits: Set[Int] = Set(32, 64, 128, 256, 512, 1024)

  def poisonBits(dataBits: Int): Int = (dataBits + 63) / 64

  final case class Shape(
    addressBits: Int,
    dataBits: Int,
    idBits: Int,
    regionBits: Int = 4,
    userBits: Int = 0,
    atomicTransactions: Boolean = false,
    wakeup: Boolean = false,
    poison: Boolean = false
  ) derives Writer:
    def poisonWidth: Int = if poison then Axi5Protocol.poisonBits(dataBits) else 0
    def isAxi4Compatible: Boolean = !atomicTransactions && !wakeup && !poison

  final case class MasterFacts(
    clock: ClockRef,
    reset: ResetRef,
    maxBurstLen: Int = 256,
    supportsExclusive: Boolean = false,
    supportsAtomicTransactions: Boolean = false,
    drivesWakeup: Boolean = false,
    supportsPoison: Boolean = false,
    multiCopyAtomicity: Boolean = true
  ) derives Writer

  final case class SlaveFacts(
    clock: ClockRef,
    reset: ResetRef,
    regions: Vector[AddressRange],
    maxBurstLen: Int = 256,
    supportsExclusive: Boolean = false,
    supportsAtomicTransactions: Boolean = false,
    acceptsWakeup: Boolean = false,
    supportsPoison: Boolean = false,
    multiCopyAtomicity: Boolean = true
  ) derives Writer

  final case class EdgeValue(
    addressBits: Int,
    dataBits: Int,
    idBits: Int,
    regionBits: Int,
    userBits: Int,
    atomicTransactions: Boolean,
    wakeup: Boolean,
    poison: Boolean,
    maxBurstLen: Int,
    supportsExclusive: Boolean,
    regions: Vector[AddressRange]
  ) derives Writer:
    def poisonWidth: Int = if poison then Axi5Protocol.poisonBits(dataBits) else 0
    def isAxi4Compatible: Boolean = !atomicTransactions && !wakeup && !poison

  type Down = Endpoint[Shape, MasterFacts]
  type Up   = Endpoint[Shape, SlaveFacts]
  type Edge = EdgeValue

  def forwardMaster(master: Down): Either[String, Down] = Right(master)

  def negotiate(down: Down, up: Up, check: Protocol.Check): Edge =
    val m = down.params
    val s = up.params
    val usesAxi5 = m.atomicTransactions || m.wakeup || m.poison

    check(m.addressBits >= 12 && m.addressBits <= 64, s"AXI5 address width ${m.addressBits} out of [12, 64]")
    check(m.addressBits == s.addressBits, s"AXI5 address width mismatch: master ${m.addressBits} vs slave ${s.addressBits}")
    check(validDataBits.contains(m.dataBits), s"unsupported AXI5 data width ${m.dataBits}")
    check(m.dataBits == s.dataBits, s"AXI5 data width mismatch: master ${m.dataBits} vs slave ${s.dataBits}")
    check(m.idBits >= 1 && m.idBits == s.idBits, s"AXI5 ID width mismatch: master ${m.idBits} vs slave ${s.idBits}")
    check(m.regionBits == 0 || m.regionBits == 4, s"AXI5 region width must be 0 or 4, got ${m.regionBits}")
    check(m.regionBits == s.regionBits, s"AXI5 region width mismatch: master ${m.regionBits} vs slave ${s.regionBits}")
    check(m.userBits >= 0 && m.userBits == s.userBits, s"AXI5 user width mismatch: master ${m.userBits} vs slave ${s.userBits}")
    check(
      m.atomicTransactions == s.atomicTransactions,
      s"AXI5 AWATOP shape mismatch: master ${m.atomicTransactions} vs slave ${s.atomicTransactions}"
    )
    check(
      m.wakeup == s.wakeup,
      s"AXI5 AWAKEUP shape mismatch: master ${m.wakeup} vs slave ${s.wakeup}"
    )
    check(
      m.poison == s.poison,
      s"AXI5 POISON shape mismatch: master ${m.poison} vs slave ${s.poison}"
    )

    for mf <- down.facts do
      check(mf.maxBurstLen >= 1 && mf.maxBurstLen <= 256, s"AXI5 master maxBurstLen ${mf.maxBurstLen} out of [1, 256]")
      check(!mf.supportsAtomicTransactions || m.atomicTransactions, "AXI5 master advertises atomic transactions without AWATOP enabled in Shape")
      check(!mf.drivesWakeup || m.wakeup, "AXI5 master drives AWAKEUP without wakeup enabled in Shape")
      check(!mf.supportsPoison || m.poison, "AXI5 master advertises poison without WPOISON/RPOISON enabled in Shape")
      if usesAxi5 then check(mf.multiCopyAtomicity, "AXI5 requires multi-copy atomicity on master")
      check(
        for rp <- mf.reset.properties; _ <- mf.clock.properties yield rp.clock == mf.clock,
        s"AXI5 master reset ${mf.reset} is not synchronized to clock ${mf.clock}"
      )

    for sf <- up.facts do
      check(sf.maxBurstLen >= 1 && sf.maxBurstLen <= 256, s"AXI5 slave maxBurstLen ${sf.maxBurstLen} out of [1, 256]")
      check(!sf.supportsAtomicTransactions || s.atomicTransactions, "AXI5 slave advertises atomic transactions without AWATOP enabled in Shape")
      check(!sf.acceptsWakeup || s.wakeup, "AXI5 slave accepts AWAKEUP without wakeup enabled in Shape")
      check(!sf.supportsPoison || s.poison, "AXI5 slave advertises poison without WPOISON/RPOISON enabled in Shape")
      if usesAxi5 then check(sf.multiCopyAtomicity, "AXI5 requires multi-copy atomicity on slave")
      check(
        for rp <- sf.reset.properties; _ <- sf.clock.properties yield rp.clock == sf.clock,
        s"AXI5 slave reset ${sf.reset} is not synchronized to clock ${sf.clock}"
      )

    for mf <- down.facts; sf <- up.facts do
      check(
        for _ <- mf.clock.properties; _ <- sf.clock.properties yield mf.clock == sf.clock,
        s"AXI5 clock domain mismatch: master ${mf.clock} vs slave ${sf.clock}"
      )
      check(
        for _ <- mf.reset.properties; _ <- sf.reset.properties yield mf.reset == sf.reset,
        s"AXI5 reset domain mismatch: master ${mf.reset} vs slave ${sf.reset}"
      )
      check(
        mf.maxBurstLen <= sf.maxBurstLen,
        s"AXI5 burst length mismatch: master maxBurstLen ${mf.maxBurstLen} exceeds slave ${sf.maxBurstLen}"
      )
      if mf.supportsExclusive then
        check(sf.supportsExclusive, "AXI5 exclusive access required by master but unsupported by slave")
      if mf.supportsAtomicTransactions then
        check(sf.supportsAtomicTransactions, "AXI5 atomic transactions required by master but unsupported by slave")
      if mf.drivesWakeup then
        check(sf.acceptsWakeup, "AXI5 AWAKEUP signaling driven by master but unaccepted by slave")
      if m.wakeup && sf.acceptsWakeup then
        check(mf.drivesWakeup, "AXI5 AWAKEUP expected by slave with wakeup enabled in Shape, but master does not drive AWAKEUP")
      check(
        mf.supportsPoison == sf.supportsPoison,
        s"AXI5 data poison capability mismatch: master ${mf.supportsPoison} vs slave ${sf.supportsPoison}"
      )

    val addrLimitOpt = Option.when(m.addressBits >= 12 && m.addressBits <= 64)(BigInt(1) << m.addressBits)
    val regions = up.facts.map(_.regions).getOrElse(Vector.empty)
    for r <- regions do
      check(r.size > 0, s"AXI5 region '${r.name}' must have positive size")
      for addrLimit <- addrLimitOpt do
        check(
          r.base >= 0 && r.end <= addrLimit,
          f"AXI5 region '${r.name}' [0x${r.base}%x, 0x${r.end}%x) exceeds ${m.addressBits}-bit address space"
        )
    for i <- regions.indices; j <- (i + 1) until regions.size do
      val a = regions(i)
      val b = regions(j)
      check(
        !a.overlaps(b),
        f"overlapping AXI5 address regions '${a.name}' [0x${a.base}%x, 0x${a.end}%x) and '${b.name}' [0x${b.base}%x, 0x${b.end}%x)"
      )

    val negotiatedBurst = (down.facts.map(_.maxBurstLen), up.facts.map(_.maxBurstLen)) match
      case (Some(mb), Some(sb)) => math.min(mb, sb)
      case (Some(mb), None)     => mb
      case (None, Some(sb))     => sb
      case (None, None)         => 256
    val negotiatedExcl = down.facts.exists(_.supportsExclusive) && up.facts.forall(_.supportsExclusive)

    EdgeValue(
      addressBits = m.addressBits,
      dataBits = m.dataBits,
      idBits = m.idBits,
      regionBits = m.regionBits,
      userBits = m.userBits,
      atomicTransactions = m.atomicTransactions,
      wakeup = m.wakeup,
      poison = m.poison,
      maxBurstLen = negotiatedBurst,
      supportsExclusive = negotiatedExcl,
      regions = regions
    )

  override def mapDomains(down: Down, up: Up, edge: Edge)(f: DomainMap): (Down, Up, Edge) =
    (
      down.map(identity, m => m.copy(clock = f(m.clock), reset = f(m.reset))),
      up.map(identity, s => s.copy(clock = f(s.clock), reset = f(s.reset))),
      edge
    )

  private def decoupled(bits: ProtocolInterface.BaseType): ProtocolInterface.Bundle =
    ProtocolInterface.Bundle(
      Vector(
        ProtocolInterface.Field("ready", ProtocolInterface.Bool, flipped = true),
        ProtocolInterface.Field("valid", ProtocolInterface.Bool),
        ProtocolInterface.Field("bits", bits)
      )
    )

  def portType(edge: Edge): ProtocolInterface.Bundle =
    import ProtocolInterface.*
    val regionOpt = Option.when(edge.regionBits > 0)(Field("region", UInt(edge.regionBits))).toVector
    val userOpt   = Option.when(edge.userBits > 0)(Field("user", UInt(edge.userBits))).toVector
    val atopOpt   = Option.when(edge.atomicTransactions)(Field("atop", UInt(6))).toVector
    val poisonOpt = Option.when(edge.poison)(Field("poison", UInt(edge.poisonWidth))).toVector
    val wakeupOpt = Option.when(edge.wakeup)(Field("awakeup", Bool)).toVector

    val axiAddrBase = Vector(
      Field("id", UInt(edge.idBits)),
      Field("addr", UInt(edge.addressBits)),
      Field("len", UInt(8)),
      Field("size", UInt(3)),
      Field("burst", UInt(2)),
      Field("lock", Bool),
      Field("cache", UInt(4)),
      Field("prot", UInt(3)),
      Field("qos", UInt(4))
    ) ++ regionOpt ++ userOpt

    val axiAw = Bundle(axiAddrBase ++ atopOpt)
    val axiAr = Bundle(axiAddrBase)
    val axiWrite = Bundle(
      Vector(
        Field("data", UInt(edge.dataBits)),
        Field("strb", UInt(edge.dataBits / 8)),
        Field("last", Bool)
      ) ++ userOpt ++ poisonOpt
    )
    val axiResp = Bundle(
      Vector(
        Field("id", UInt(edge.idBits)),
        Field("resp", UInt(2))
      ) ++ userOpt
    )
    val axiRead = Bundle(
      Vector(
        Field("id", UInt(edge.idBits)),
        Field("data", UInt(edge.dataBits)),
        Field("resp", UInt(2)),
        Field("last", Bool)
      ) ++ userOpt ++ poisonOpt
    )
    Bundle(
      Vector(
        Field("aw", decoupled(axiAw)),
        Field("w", decoupled(axiWrite)),
        Field("b", decoupled(axiResp), flipped = true),
        Field("ar", decoupled(axiAr)),
        Field("r", decoupled(axiRead), flipped = true)
      ) ++ wakeupOpt
    )

enum ChiLinkRole derives CanEqual:
  case RnfIcn, RniIcn, IcnHnf, IcnSnf

object ChiLinkRole:
  given Writer[ChiLinkRole] = upickle.default.writer[String].comap(_.toString)

enum ChiDevType derives CanEqual:
  case Rnf, Rni, Hnf, Snf, Icn

object ChiDevType:
  given Writer[ChiDevType] = upickle.default.writer[String].comap(_.toString)

/** AMBA 5 CHI Issue E Syntheke protocol. */
object ChiLinkProtocol extends Protocol:
  type ClockRef = DomainRef[ClockDomain.type]
  type ResetRef = DomainRef[ResetDomain.type]

  val specVersionE: String = "CHI_E"
  val validDataBits: Set[Int] = Set(128, 256, 512)
  val maxLCredits: Int = 15

  def reqFlitBits(nodeIdBits: Int, txnIdBits: Int, addrBits: Int, reqRsvdcBits: Int = 0): Int =
    42 + 3 * nodeIdBits + 2 * txnIdBits + addrBits + reqRsvdcBits

  def snpFlitBits(nodeIdBits: Int, txnIdBits: Int, addrBits: Int): Int =
    10 + 2 * nodeIdBits + 2 * txnIdBits + addrBits

  def rspFlitBits(nodeIdBits: Int, txnIdBits: Int): Int =
    27 + 2 * nodeIdBits + 2 * txnIdBits

  def datFlitBits(nodeIdBits: Int, txnIdBits: Int, dataBits: Int): Int =
    27 + 3 * nodeIdBits + 2 * txnIdBits + (dataBits / 32) + (dataBits / 128) + (dataBits / 8) + dataBits

  final case class Shape(
    specVersion: String = specVersionE,
    role: ChiLinkRole = ChiLinkRole.RnfIcn,
    nodeIdBits: Int = 7,
    txnIdBits: Int = 12,
    addrBits: Int = 48,
    dataBits: Int = 256,
    lCreditDepth: Int = 4,
    reqRsvdcBits: Int = 0,
    enableSysco: Boolean = false
  ) derives Writer:
    def hasSnpChannel: Boolean = role == ChiLinkRole.RnfIcn

  final case class Facts(
    clock: ClockRef,
    reset: ResetRef,
    nodeId: Int,
    devType: ChiDevType,
    samRanges: Vector[AddressRange] = Vector.empty,
    lCreditDepth: Int = 4,
    dctEnabled: Boolean = true,
    dmtEnabled: Boolean = true,
    knownNodes: Vector[(String, Int)] = Vector.empty
  ) derives Writer

  final case class EdgeValue(
    specVersion: String,
    role: ChiLinkRole,
    nodeIdBits: Int,
    txnIdBits: Int,
    addrBits: Int,
    dataBits: Int,
    lCreditDepth: Int,
    reqRsvdcBits: Int,
    enableSysco: Boolean,
    downNodeId: Option[Int],
    upNodeId: Option[Int],
    dctEnabled: Boolean,
    dmtEnabled: Boolean,
    samRanges: Vector[AddressRange]
  ) derives Writer:
    def hasSnpChannel: Boolean = role == ChiLinkRole.RnfIcn

  type Down = Endpoint[Shape, Facts]
  type Up   = Endpoint[Shape, Facts]
  type Edge = EdgeValue

  private def roleMatchesDevTypes(role: ChiLinkRole, downDev: ChiDevType, upDev: ChiDevType): Boolean = role match
    case ChiLinkRole.RnfIcn =>
      (downDev == ChiDevType.Rnf || downDev == ChiDevType.Icn) &&
      (upDev == ChiDevType.Icn || upDev == ChiDevType.Hnf)
    case ChiLinkRole.RniIcn =>
      (downDev == ChiDevType.Rni || downDev == ChiDevType.Icn) &&
      (upDev == ChiDevType.Icn || upDev == ChiDevType.Hnf)
    case ChiLinkRole.IcnHnf =>
      (downDev == ChiDevType.Icn || downDev == ChiDevType.Rnf) &&
      upDev == ChiDevType.Hnf
    case ChiLinkRole.IcnSnf =>
      (downDev == ChiDevType.Icn || downDev == ChiDevType.Hnf) &&
      upDev == ChiDevType.Snf

  def forwardDown(down: Down): Either[String, Down] = Right(down)
  def forwardUp(up: Up): Either[String, Up] = Right(up)

  def negotiate(down: Down, up: Up, check: Protocol.Check): Edge =
    val d = down.params
    val u = up.params

    check(d.specVersion == specVersionE, s"CHI spec version must be $specVersionE, got ${d.specVersion}")
    check(u.specVersion == specVersionE, s"CHI peer spec version must be $specVersionE, got ${u.specVersion}")
    check(d.role == u.role, s"CHI link role mismatch: ${d.role} vs ${u.role}")
    check(d.nodeIdBits >= 7 && d.nodeIdBits <= 11, s"CHI nodeIdBits ${d.nodeIdBits} out of [7, 11]")
    check(d.nodeIdBits == u.nodeIdBits, s"CHI nodeIdBits mismatch: ${d.nodeIdBits} vs ${u.nodeIdBits}")
    check(d.txnIdBits == 12, s"CHI-E requires 12-bit txnIdBits, got ${d.txnIdBits}")
    check(d.txnIdBits == u.txnIdBits, s"CHI txnIdBits mismatch: ${d.txnIdBits} vs ${u.txnIdBits}")
    check(d.addrBits >= 44 && d.addrBits <= 52, s"CHI addrBits ${d.addrBits} out of [44, 52]")
    check(d.addrBits == u.addrBits, s"CHI addrBits mismatch: ${d.addrBits} vs ${u.addrBits}")
    check(validDataBits.contains(d.dataBits), s"unsupported CHI dataBits ${d.dataBits}")
    check(d.dataBits == u.dataBits, s"CHI dataBits mismatch: ${d.dataBits} vs ${u.dataBits}")
    check(d.lCreditDepth >= 1 && d.lCreditDepth <= maxLCredits, s"CHI lCreditDepth ${d.lCreditDepth} out of [1, $maxLCredits]")
    check(u.lCreditDepth >= 1 && u.lCreditDepth <= maxLCredits, s"CHI peer lCreditDepth ${u.lCreditDepth} out of [1, $maxLCredits]")
    check(d.lCreditDepth == u.lCreditDepth, s"CHI lCreditDepth mismatch: ${d.lCreditDepth} vs ${u.lCreditDepth}")
    check(Set(0, 4, 8, 12, 16, 24, 32).contains(d.reqRsvdcBits), s"unsupported CHI reqRsvdcBits ${d.reqRsvdcBits}")
    check(d.reqRsvdcBits == u.reqRsvdcBits, s"CHI reqRsvdcBits mismatch: ${d.reqRsvdcBits} vs ${u.reqRsvdcBits}")
    check(d.enableSysco == u.enableSysco, s"CHI enableSysco mismatch: ${d.enableSysco} vs ${u.enableSysco}")

    val maxNodeId = if d.nodeIdBits >= 7 && d.nodeIdBits <= 11 then (1 << d.nodeIdBits) - 1 else 0
    val addrLimitOpt = Option.when(d.addrBits >= 44 && d.addrBits <= 52)(BigInt(1) << d.addrBits)

    for df <- down.facts do
      check(df.nodeId >= 0 && df.nodeId <= maxNodeId, s"CHI down nodeId ${df.nodeId} out of [0, $maxNodeId]")
      check(df.lCreditDepth >= 1 && df.lCreditDepth <= maxLCredits, s"CHI down facts lCreditDepth ${df.lCreditDepth} out of [1, $maxLCredits]")
      check(df.lCreditDepth == d.lCreditDepth, s"CHI down facts lCreditDepth ${df.lCreditDepth} != shape ${d.lCreditDepth}")
      check(
        for rp <- df.reset.properties; _ <- df.clock.properties yield rp.clock == df.clock,
        s"CHI down reset ${df.reset} is not synchronized to clock ${df.clock}"
      )

    for uf <- up.facts do
      check(uf.nodeId >= 0 && uf.nodeId <= maxNodeId, s"CHI up nodeId ${uf.nodeId} out of [0, $maxNodeId]")
      check(uf.lCreditDepth >= 1 && uf.lCreditDepth <= maxLCredits, s"CHI up facts lCreditDepth ${uf.lCreditDepth} out of [1, $maxLCredits]")
      check(uf.lCreditDepth == u.lCreditDepth, s"CHI up facts lCreditDepth ${uf.lCreditDepth} != shape ${u.lCreditDepth}")
      check(
        for rp <- uf.reset.properties; _ <- uf.clock.properties yield rp.clock == uf.clock,
        s"CHI up reset ${uf.reset} is not synchronized to clock ${uf.clock}"
      )

    for df <- down.facts; uf <- up.facts do
      check(
        for _ <- df.clock.properties; _ <- uf.clock.properties yield df.clock == uf.clock,
        s"CHI clock domain mismatch: down ${df.clock} vs up ${uf.clock}"
      )
      check(
        for _ <- df.reset.properties; _ <- uf.reset.properties yield df.reset == uf.reset,
        s"CHI reset domain mismatch: down ${df.reset} vs up ${uf.reset}"
      )
      check(df.lCreditDepth == uf.lCreditDepth, s"CHI facts lCreditDepth mismatch: down ${df.lCreditDepth} vs up ${uf.lCreditDepth}")
      check(df.nodeId != uf.nodeId, s"duplicate CHI nodeId ${df.nodeId} across ${df.devType} and ${uf.devType}")
      check(roleMatchesDevTypes(d.role, df.devType, uf.devType), s"CHI role ${d.role} incompatible with endpoints (${df.devType} -> ${uf.devType})")

    val allNodes = down.facts.map(_.knownNodes).getOrElse(Vector.empty) ++ up.facts.map(_.knownNodes).getOrElse(Vector.empty)
    val distinctByName = allNodes.distinct
    for i <- distinctByName.indices; j <- (i + 1) until distinctByName.size do
      val (na, ida) = distinctByName(i)
      val (nb, idb) = distinctByName(j)
      check(ida != idb, s"duplicate CHI nodeId $ida between '$na' and '$nb'")

    val samRanges = down.facts.map(_.samRanges).getOrElse(Vector.empty) ++ up.facts.map(_.samRanges).getOrElse(Vector.empty)
    for r <- samRanges do
      check(r.size > 0, s"CHI SAM range '${r.name}' must have positive size")
      for addrLimit <- addrLimitOpt do
        check(
          r.base >= 0 && r.end <= addrLimit,
          f"CHI SAM range '${r.name}' [0x${r.base}%x, 0x${r.end}%x) exceeds ${d.addrBits}-bit address space"
        )
    for i <- samRanges.indices; j <- (i + 1) until samRanges.size do
      val a = samRanges(i)
      val b = samRanges(j)
      check(
        !a.overlaps(b),
        f"overlapping CHI SAM ranges '${a.name}' [0x${a.base}%x, 0x${a.end}%x) and '${b.name}' [0x${b.base}%x, 0x${b.end}%x)"
      )

    EdgeValue(
      specVersion = d.specVersion,
      role = d.role,
      nodeIdBits = d.nodeIdBits,
      txnIdBits = d.txnIdBits,
      addrBits = d.addrBits,
      dataBits = d.dataBits,
      lCreditDepth = d.lCreditDepth,
      reqRsvdcBits = d.reqRsvdcBits,
      enableSysco = d.enableSysco,
      downNodeId = down.facts.map(_.nodeId),
      upNodeId = up.facts.map(_.nodeId),
      dctEnabled = down.facts.forall(_.dctEnabled) && up.facts.forall(_.dctEnabled),
      dmtEnabled = down.facts.forall(_.dmtEnabled) && up.facts.forall(_.dmtEnabled),
      samRanges = samRanges
    )

  override def mapDomains(down: Down, up: Up, edge: Edge)(f: DomainMap): (Down, Up, Edge) =
    (
      down.map(identity, x => x.copy(clock = f(x.clock), reset = f(x.reset))),
      up.map(identity, x => x.copy(clock = f(x.clock), reset = f(x.reset))),
      edge
    )

  private def chiChannel(flitBits: Int): ProtocolInterface.Bundle =
    ProtocolInterface.Bundle(
      Vector(
        ProtocolInterface.Field("flitPend", ProtocolInterface.Bool),
        ProtocolInterface.Field("flitV", ProtocolInterface.Bool),
        ProtocolInterface.Field("flit", ProtocolInterface.UInt(flitBits)),
        ProtocolInterface.Field("lcrdv", ProtocolInterface.Bool, flipped = true)
      )
    )

  def portType(edge: Edge): ProtocolInterface.Bundle =
    import ProtocolInterface.*
    val reqW = reqFlitBits(edge.nodeIdBits, edge.txnIdBits, edge.addrBits, edge.reqRsvdcBits)
    val snpW = snpFlitBits(edge.nodeIdBits, edge.txnIdBits, edge.addrBits)
    val rspW = rspFlitBits(edge.nodeIdBits, edge.txnIdBits)
    val datW = datFlitBits(edge.nodeIdBits, edge.txnIdBits, edge.dataBits)
    val base = Vector(
      Field("txSActive", Bool),
      Field("rxSActive", Bool, flipped = true),
      Field("txLinkActiveReq", Bool),
      Field("txLinkActiveAck", Bool, flipped = true),
      Field("rxLinkActiveReq", Bool, flipped = true),
      Field("rxLinkActiveAck", Bool),
      Field("txReq", chiChannel(reqW)),
      Field("txRsp", chiChannel(rspW)),
      Field("txDat", chiChannel(datW)),
      Field("rxRsp", chiChannel(rspW), flipped = true),
      Field("rxDat", chiChannel(datW), flipped = true)
    )
    val snp = Option.when(edge.hasSnpChannel)(Field("rxSnp", chiChannel(snpW), flipped = true)).toVector
    val sysco = if edge.enableSysco && edge.hasSnpChannel then Vector(
      Field("txSyscoReq", Bool),
      Field("txSyscoAck", Bool, flipped = true),
      Field("rxSyscoReq", Bool, flipped = true),
      Field("rxSyscoAck", Bool)
    ) else Vector.empty
    Bundle(base ++ snp ++ sysco)

// -----------------------------------------------------------------------------
// Zaozi AXI4 / AXI5-L1 Hardware Bundles
// -----------------------------------------------------------------------------

case class AxiParameter(
  addressBits: Int,
  dataBits: Int,
  idBits: Int,
  regionBits: Int = 4,
  userBits: Int = 0
):
  require(addressBits >= 12 && addressBits <= 64, "AXI addressBits must be between 12 and 64")
  require(Set(32, 64, 128, 256, 512, 1024).contains(dataBits), "AXI dataBits must be a standard AMBA AXI4 width")
  require(idBits >= 1, "AXI idBits must be positive")
  require(regionBits == 0 || regionBits == 4, "AXI regionBits must be 0 or 4")
  require(userBits >= 0, "AXI userBits must be non-negative")

class AxiAddress(parameter: AxiParameter) extends Bundle:
  val id = Aligned(UInt(parameter.idBits))
  val addr = Aligned(UInt(parameter.addressBits))
  val len = Aligned(UInt(8))
  val size = Aligned(UInt(3))
  val burst = Aligned(UInt(2))
  val lock = Aligned(Bool())
  val cache = Aligned(UInt(4))
  val prot = Aligned(UInt(3))
  val qos = Aligned(UInt(4))
  val region = Option.when(parameter.regionBits > 0)(Aligned(UInt(parameter.regionBits)))
  val user = Option.when(parameter.userBits > 0)(Aligned(UInt(parameter.userBits)))

class AxiWrite(parameter: AxiParameter) extends Bundle:
  val data = Aligned(UInt(parameter.dataBits))
  val strb = Aligned(UInt(parameter.dataBits / 8))
  val last = Aligned(Bool())
  val user = Option.when(parameter.userBits > 0)(Aligned(UInt(parameter.userBits)))

class AxiResponse(parameter: AxiParameter) extends Bundle:
  val id = Aligned(UInt(parameter.idBits))
  val resp = Aligned(UInt(2))
  val user = Option.when(parameter.userBits > 0)(Aligned(UInt(parameter.userBits)))

class AxiRead(parameter: AxiParameter) extends Bundle:
  val id = Aligned(UInt(parameter.idBits))
  val data = Aligned(UInt(parameter.dataBits))
  val resp = Aligned(UInt(2))
  val last = Aligned(Bool())
  val user = Option.when(parameter.userBits > 0)(Aligned(UInt(parameter.userBits)))

class AxiBundle(parameter: AxiParameter) extends Bundle:
  val aw = Aligned(new Decoupled(new AxiAddress(parameter)))
  val w = Aligned(new Decoupled(new AxiWrite(parameter)))
  val b = Flipped(new Decoupled(new AxiResponse(parameter)))
  val ar = Aligned(new Decoupled(new AxiAddress(parameter)))
  val r = Flipped(new Decoupled(new AxiRead(parameter)))

object Axi5Atop:
  val NonAtomic: Int   = 0x00
  val StoreLeBase: Int = 0x10
  val StoreBeBase: Int = 0x18
  val LoadLeBase: Int  = 0x20
  val LoadBeBase: Int  = 0x28
  val Swap: Int        = 0x30
  val Compare: Int     = 0x31

case class Axi5Parameter(
  addressBits: Int,
  dataBits: Int,
  idBits: Int,
  regionBits: Int = 4,
  userBits: Int = 0,
  atomicTransactions: Boolean = false,
  wakeup: Boolean = false,
  poison: Boolean = false
):
  require(addressBits >= 12 && addressBits <= 64, "AXI5 addressBits must be between 12 and 64")
  require(Set(32, 64, 128, 256, 512, 1024).contains(dataBits), "AXI5 dataBits must be a standard AMBA AXI5 width")
  require(idBits >= 1, "AXI5 idBits must be positive")
  require(regionBits == 0 || regionBits == 4, "AXI5 regionBits must be 0 or 4")
  require(userBits >= 0, "AXI5 userBits must be non-negative")

  def poisonBits: Int = (dataBits + 63) / 64
  def isAxi4Compatible: Boolean = !atomicTransactions && !wakeup && !poison
  def toAxi4Parameter: AxiParameter = AxiParameter(addressBits, dataBits, idBits, regionBits, userBits)

class Axi5WriteAddress(parameter: Axi5Parameter) extends Bundle:
  val id = Aligned(UInt(parameter.idBits))
  val addr = Aligned(UInt(parameter.addressBits))
  val len = Aligned(UInt(8))
  val size = Aligned(UInt(3))
  val burst = Aligned(UInt(2))
  val lock = Aligned(Bool())
  val cache = Aligned(UInt(4))
  val prot = Aligned(UInt(3))
  val qos = Aligned(UInt(4))
  val region = Option.when(parameter.regionBits > 0)(Aligned(UInt(parameter.regionBits)))
  val user = Option.when(parameter.userBits > 0)(Aligned(UInt(parameter.userBits)))
  val atop = Option.when(parameter.atomicTransactions)(Aligned(UInt(6)))

class Axi5Write(parameter: Axi5Parameter) extends Bundle:
  val data = Aligned(UInt(parameter.dataBits))
  val strb = Aligned(UInt(parameter.dataBits / 8))
  val last = Aligned(Bool())
  val user = Option.when(parameter.userBits > 0)(Aligned(UInt(parameter.userBits)))
  val poison = Option.when(parameter.poison)(Aligned(UInt(parameter.poisonBits)))

class Axi5Read(parameter: Axi5Parameter) extends Bundle:
  val id = Aligned(UInt(parameter.idBits))
  val data = Aligned(UInt(parameter.dataBits))
  val resp = Aligned(UInt(2))
  val last = Aligned(Bool())
  val user = Option.when(parameter.userBits > 0)(Aligned(UInt(parameter.userBits)))
  val poison = Option.when(parameter.poison)(Aligned(UInt(parameter.poisonBits)))

class Axi5Bundle(parameter: Axi5Parameter) extends Bundle:
  val aw = Aligned(new Decoupled(new Axi5WriteAddress(parameter)))
  val w = Aligned(new Decoupled(new Axi5Write(parameter)))
  val b = Flipped(new Decoupled(new AxiResponse(parameter.toAxi4Parameter)))
  val ar = Aligned(new Decoupled(new AxiAddress(parameter.toAxi4Parameter)))
  val r = Flipped(new Decoupled(new Axi5Read(parameter)))
  val awakeup = Option.when(parameter.wakeup)(Aligned(Bool()))

// -----------------------------------------------------------------------------
// 4-Channel On-Chip CoherentLink Bundles (Cluster <-> CHI-E RN-F Bridge)
// -----------------------------------------------------------------------------

case class CoherentLinkParameter(
  physicalAddressBits: Int = 56,
  dataBits: Int = 256,
  txnIdBits: Int = 6,
  nodeIdBits: Int = 4
):
  require(Set(64, 128, 256, 512).contains(dataBits), "CoherentLink dataBits must be 64, 128, 256 or 512")
  require(txnIdBits >= 1 && txnIdBits <= 8, "CoherentLink txnIdBits must be between 1 and 8")
  require(nodeIdBits >= 1 && nodeIdBits <= 6, "CoherentLink nodeIdBits must be between 1 and 6")
  val dataBytes: Int = dataBits / 8
  val lineBeats: Int = 64 / dataBytes
  val rowBeatBits: Int = Integer.numberOfTrailingZeros(lineBeats)
  val beatBits: Int = math.max(1, rowBeatBits)

object CoherentReqOp:
  val ReadShared    = 0
  val ReadUnique    = 1
  val CleanUnique   = 2
  val WriteBackFull = 3
  val WriteNoSnp    = 4
  val ReadNoSnp     = 5
  val Atomic        = 6
  val CmoCleanInv   = 7
  val WriteUnique   = 8

object CoherentSnpOp:
  val SnpShared       = 0
  val SnpUnique       = 1
  val SnpCleanInvalid = 2
  val SnpOnce         = 3

object CoherentRspOp:
  val Comp            = 0
  val CompAck         = 1
  val DbidResp        = 2
  val SnpRespI        = 3
  val SnpRespS        = 4
  val SnpRespDirtyFwd = 5
  val WriteResp       = 6

object CoherentDatOp:
  val CompData          = 0
  val SnpRespData       = 1
  val CopyBackWrData    = 2
  val NonCopyBackWrData = 3
  val CompDataFwd       = 4

class CoherentReq(val link: CoherentLinkParameter) extends Bundle:
  val opcode = Aligned(UInt(4))
  val addr = Aligned(UInt(64))
  val txnId = Aligned(UInt(link.txnIdBits))
  val srcId = Aligned(UInt(link.nodeIdBits))
  val dstId = Aligned(UInt(link.nodeIdBits))
  val size = Aligned(UInt(3))
  val mask = Aligned(UInt(8))
  val data = Aligned(UInt(64))
  val atomicOp = Aligned(UInt(5))
  val pbmt = Aligned(UInt(2))
  val fetch = Aligned(Bool())
  val privileged = Aligned(Bool())
  val scEligible = Aligned(Bool())
  val write = Aligned(Bool())
  val cacheOp = Aligned(UInt(2))

class CoherentSnp(val link: CoherentLinkParameter) extends Bundle:
  val opcode = Aligned(UInt(3))
  val addr = Aligned(UInt(64))
  val txnId = Aligned(UInt(link.txnIdBits))
  val srcId = Aligned(UInt(link.nodeIdBits))
  val dstId = Aligned(UInt(link.nodeIdBits))
  val fwdId = Aligned(UInt(link.nodeIdBits))
  val retToSrc = Aligned(Bool())
  val invalidate = Aligned(Bool())

class CoherentRsp(val link: CoherentLinkParameter) extends Bundle:
  val opcode = Aligned(UInt(3))
  val txnId = Aligned(UInt(link.txnIdBits))
  val srcId = Aligned(UInt(link.nodeIdBits))
  val dstId = Aligned(UInt(link.nodeIdBits))
  val fault = Aligned(Bool())
  val exclusiveOk = Aligned(Bool())
  val dirty = Aligned(Bool())

class CoherentDat(val link: CoherentLinkParameter) extends Bundle:
  val opcode = Aligned(UInt(3))
  val txnId = Aligned(UInt(link.txnIdBits))
  val srcId = Aligned(UInt(link.nodeIdBits))
  val dstId = Aligned(UInt(link.nodeIdBits))
  val beat = Aligned(UInt(link.beatBits))
  val last = Aligned(Bool())
  val data = Aligned(UInt(link.dataBits))
  val mask = Aligned(UInt(link.dataBytes))
  val dirty = Aligned(Bool())
  val fault = Aligned(Bool())
  val exclusiveOk = Aligned(Bool())

class CoherentLinkPort(val link: CoherentLinkParameter) extends Bundle:
  val req = Aligned(new Decoupled(new CoherentReq(link)))
  val snp = Flipped(new Decoupled(new CoherentSnp(link)))
  val rspOut = Aligned(new Decoupled(new CoherentRsp(link)))
  val rspIn = Flipped(new Decoupled(new CoherentRsp(link)))
  val datOut = Aligned(new Decoupled(new CoherentDat(link)))
  val datIn = Flipped(new Decoupled(new CoherentDat(link)))

/** Shared combinational arbitration and AXI burst address helpers for CHI-E bridges. */
object DitDahA3BusHelpers:
  def roundRobinSelect(valid: Seq[Referable[Bool]], next: Referable[UInt])(using
    Arena, Context, Block, InstanceContext
  ): Referable[UInt] =
    val bits = math.max(1, 32 - Integer.numberOfLeadingZeros(valid.size - 1))
    def first(candidates: Seq[Referable[Bool]], lo: Int, hi: Int): (Referable[Bool], Referable[UInt]) =
      if hi - lo == 1 then (candidates(lo), lo.U(bits))
      else
        val mid = (lo + hi) / 2
        val (left, i) = first(candidates, lo, mid)
        val (right, j) = first(candidates, mid, hi)
        (left | right, left.?(i, j))
    val following = valid.indices.map(i => valid(i) & (next <= i.U(bits)))
    val (any, wrapped) = first(valid, 0, valid.size)
    val (found, selected) = first(following, 0, valid.size)
    found.?(selected, any.?(wrapped, 0.U(bits)))

  def dmaWrapMask10(sz: Referable[UInt], len: Referable[UInt], axiSizeLog: Int)(using
    Arena, Context, Block, InstanceContext
  ): Referable[UInt] =
    val lenLog = (len === 1.U(8)).?(1.U(4), (len === 3.U(8)).?(2.U(4), (len === 7.U(8)).?(3.U(4), 4.U(4))))
    val wrapBits = ((0.B(1) ## sz.asBits).asUInt + lenLog).asBits.bits(3, 0).asUInt
    val m = Wire(UInt(10))
    m := 1.U(10)
    for k <- 2 to (axiSizeLog + 4) do
      when(wrapBits === k.U(4)) { m := ((1 << k) - 1).U(10) }
    m

  def dmaBeatStep7(sz: Referable[UInt], axiSizeLog: Int)(using
    Arena, Context, Block, InstanceContext
  ): Referable[UInt] =
    val step = Wire(UInt(7))
    step := 1.U(7)
    for s <- 1 to axiSizeLog do
      when(sz === s.U(3)) { step := (1 << s).U(7) }
    step

  def dmaAlignMask6(sz: Referable[UInt], axiSizeLog: Int)(using
    Arena, Context, Block, InstanceContext
  ): Referable[UInt] =
    val m = Wire(UInt(6))
    m := 63.U(6)
    for s <- 1 to axiSizeLog do
      when(sz === s.U(3)) { m := (63 & ~((1 << s) - 1)).U(6) }
    m
