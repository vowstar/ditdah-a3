// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

class PmpState(parameter: DitDahA3Parameter) extends Bundle:
  private val entries = math.max(1, parameter.pmpEntries)
  val config      = Aligned(UInt(entries * 8))
  val address     = Aligned(UInt(entries * (parameter.physicalAddressBits - 2)))
  val napotMask   = Aligned(UInt(entries * (parameter.physicalAddressBits - 1)))
  val torNonempty = Aligned(UInt(entries))
  val anyActive   = Aligned(Bool())

class PmpCheckReq extends Bundle:
  val address     = Aligned(UInt(64))
  val size        = Aligned(UInt(3))
  val write       = Aligned(Bool())
  val fetch       = Aligned(Bool())
  val atomic      = Aligned(Bool())
  val executeRead = Aligned(Bool())
  val management  = Aligned(Bool())
  val privilege   = Aligned(UInt(2))

class DitDahA3PmpIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock       = Flipped(Clock())
  val reset       = Flipped(Reset())
  val state       = Option.when(parameter.pmpEntries > 0)(Flipped(new PmpState(parameter)))
  val inst        = Flipped(new PmpCheckReq)
  val mem0        = Flipped(new PmpCheckReq)
  val mem1        = Flipped(new PmpCheckReq)
  val instAllowed = Aligned(Bool())
  val mem0Allowed = Aligned(Bool())
  val mem1Allowed = Aligned(Bool())

@generator
object DitDahA3Pmp
    extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3PmpIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3Pmp"

  // On a NAPOT match, bit j is masked iff napot and all lower bits of point are ones.
  // Computed once on CSR write via a 4-bit-grouped parallel prefix-AND tree.
  def napotCmpMask(point: Referable[Bits], napot: Referable[Bool])(using
    Arena, Context, Block, InstanceContext
  ): Referable[Bits] =
    val w      = point.width
    val groups = (w + 3) / 4
    val groupAll: Seq[Referable[Bool]] = (0 until groups).map { g =>
      val lo = g * 4
      val hi = math.min(lo + 3, w - 1)
      val gw = hi - lo + 1
      point.bits(hi, lo) === ((1 << gw) - 1).B(gw)
    }
    val prefixAll = groupAll.toArray
    var stride    = 1
    while stride < groups do
      for g <- (groups - 1).to(stride).by(-1) do
        if ((g / stride) & 1) == 1 then
          val anchor = (g / stride) * stride - 1
          prefixAll(g) = prefixAll(g) & prefixAll(anchor)
      stride <<= 1
    val groupPrefix = Array.ofDim[Referable[Bool]](groups)
    groupPrefix(0) = napot
    for g <- 1 until groups do groupPrefix(g) = napot & prefixAll(g - 1)
    val maskBits = (0 until w).map { j =>
      val g = j / 4
      val k = j % 4
      val carry = k match
        case 0 => groupPrefix(g)
        case 1 => groupPrefix(g) & point.bit(g * 4)
        case 2 => groupPrefix(g) & point.bit(g * 4) & point.bit(g * 4 + 1)
        case _ => groupPrefix(g) & (point.bits(g * 4 + 2, g * 4) === 7.B(3))
      (!carry).asBits
    }
    maskBits.reverse.reduce(_ ## _)

  private case class PortEval(
    allowed: Referable[Bool],
    rangeOk: Referable[Bool],
    hits: Seq[Referable[Bool]],
    fulls: Seq[Referable[Bool]]
  )

  private def evalPort(
    parameter: DitDahA3Parameter,
    stateOpt: Option[Referable[PmpState]],
    req: Referable[PmpCheckReq],
    allowFetch16: Boolean,
    allowLine64: Boolean
  )(using Arena, Context, Block, InstanceContext): PortEval =
    val physicalBits = parameter.physicalAddressBits
    val wordBits     = physicalBits - 2
    val maskWidth    = wordBits + 1
    val hiWidth      = 64 - physicalBits

    val spanBytes = Wire(UInt(6))
    spanBytes := 0.U(6)
    when(req.size === 1.U(3)) { spanBytes := 1.U(6) }
    when(req.size === 2.U(3)) { spanBytes := 3.U(6) }
    when(req.size === 3.U(3)) { spanBytes := 7.U(6) }
    when(req.size === 4.U(3)) { spanBytes := 15.U(6) }
    when(req.size === 6.U(3)) { spanBytes := 63.U(6) }

    val start65 = (0.B(1) ## req.address.asBits).asUInt
    val last65  = (start65 + (0.B(59) ## spanBytes.asBits).asUInt).asBits.bits(64, 0)
    val fitsPhysical = !last65.bit(64) &
      (req.address.asBits.bits(63, physicalBits) === 0.B(hiWidth)) &
      (last65.bits(63, physicalBits) === 0.B(hiWidth))

    val validSize = (req.size <= 3.U(3)) |
      (if allowFetch16 then req.fetch & !req.write & !req.atomic & (req.size === 4.U(3)) else false.B) |
      (if allowLine64 then !req.atomic & (req.size === 6.U(3)) else false.B)
    val rangeOk = fitsPhysical & validSize

    stateOpt match
      case None =>
        PortEval(rangeOk, rangeOk, Seq.empty, Seq.empty)
      case Some(state) =>
        val machine   = req.privilege === 3.U(2)
        val startWord = req.address.asBits.bits(physicalBits - 1, 2)
        val lastWord  = last65.bits(physicalBits - 1, 2)

        val points = (0 until parameter.pmpEntries).map { i =>
          state.address.asBits.bits((i + 1) * wordBits - 1, i * wordBits)
        }
        val masks = (0 until parameter.pmpEntries).map { i =>
          state.napotMask.asBits.bits(i * maskWidth + wordBits - 1, i * maskWidth)
        }
        val cfgs = (0 until parameter.pmpEntries).map { i =>
          state.config.asBits.bits(i * 8 + 7, i * 8)
        }

        val comps = (0 until parameter.pmpEntries).map { i =>
          val point       = points(i)
          val cmpMask     = masks(i)
          val startBelow  = startWord.asUInt < point.asUInt
          val lastBelow   = lastWord.asUInt < point.asUInt
          val startInside = ((startWord ^ point) & cmpMask) === 0.B(wordBits)
          val lastInside  = ((lastWord ^ point) & cmpMask) === 0.B(wordBits)
          (startBelow, lastBelow, startInside, lastInside)
        }

        val entryData = (0 until parameter.pmpEntries).map { i =>
          val cfg         = cfgs(i)
          val tor         = cfg.bits(4, 3) === 1.B(2)
          val aligned     = cfg.bit(4)
          val (startBelow, lastBelow, startInside, lastInside) = comps(i)
          val alignedHit  = startInside | lastInside | (startBelow & !lastBelow)
          val alignedFull = startInside & lastInside
          val torNonempty = state.torNonempty.asBits.bit(i)
          val torHit      = torNonempty & startBelow & (if i == 0 then true.B else !comps(i - 1)._2)
          val torFull     = lastBelow & (if i == 0 then true.B else !comps(i - 1)._1)
          val hit         = (tor & torHit) | (aligned & alignedHit)
          val full        = aligned.?(alignedFull, torFull)
          val perm = req.executeRead.?(
            cfg.bit(0) & cfg.bit(2),
            req.management.?(
              cfg.bit(0) | cfg.bit(1),
              req.atomic.?(
                cfg.bit(0) & cfg.bit(1),
                req.fetch.?(cfg.bit(2), req.write.?(cfg.bit(1), cfg.bit(0)))
              )
            )
          )
          val grant = full & ((machine & !cfg.bit(7)) | perm)
          (hit, full, grant)
        }

        val initLevel = entryData.zipWithIndex.map { case ((hit, _, grant), i) =>
          val selGrant = if i == parameter.pmpEntries - 1 then hit.?(grant, machine) else grant
          (hit, selGrant)
        }
        val (_, finalGrant) = Iterator
          .iterate(initLevel) { level =>
            level.grouped(2).map { pair =>
              val (lHit, lGrant) = pair(0)
              val (rHit, rGrant) = pair(1)
              (lHit | rHit, lHit.?(lGrant, rGrant))
            }.toIndexedSeq
          }
          .drop(Integer.numberOfTrailingZeros(parameter.pmpEntries))
          .next()
          .head

        PortEval(finalGrant & rangeOk, rangeOk, entryData.map(_._1), entryData.map(_._2))

  def checkAllowed(
    parameter: DitDahA3Parameter,
    stateOpt: Option[Referable[PmpState]],
    addr: Referable[UInt],
    size: Referable[UInt],
    write: Referable[Bool],
    fetch: Referable[Bool],
    atomic: Referable[Bool],
    privilege: Referable[UInt],
    allowFetch16: Boolean = false,
    allowLine64: Boolean = false,
    executeRead: Option[Referable[Bool]] = None,
    management: Option[Referable[Bool]] = None
  )(using Arena, Context, Block, InstanceContext): Referable[Bool] =
    val req = Wire(new PmpCheckReq)
    req.address     := addr
    req.size        := size
    req.write       := write
    req.fetch       := fetch
    req.atomic      := atomic
    req.executeRead := executeRead.getOrElse(false.B)
    req.management  := management.getOrElse(false.B)
    req.privilege   := privilege
    evalPort(parameter, stateOpt, req, allowFetch16, allowLine64).allowed

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3PmpIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)

    val instEval = evalPort(parameter, io.state, io.inst, allowFetch16 = true, allowLine64 = true)
    val mem0Eval = evalPort(parameter, io.state, io.mem0, allowFetch16 = false, allowLine64 = true)
    val mem1Eval = evalPort(parameter, io.state, io.mem1, allowFetch16 = false, allowLine64 = true)

    io.instAllowed := instEval.allowed
    io.mem0Allowed := mem0Eval.allowed
    io.mem1Allowed := mem1Eval.allowed

    if parameter.enableFormalLayers && parameter.pmpEntries > 0 then
      val state        = io.state.get
      val physicalBits = parameter.physicalAddressBits
      val wordBits     = physicalBits - 2
      val maskWidth    = wordBits + 1

      DitDahA3Formal.assume(parameter):
        val cfgs = (0 until parameter.pmpEntries).map(i => state.config.asBits.bits(i * 8 + 7, i * 8))
        val addrs = (0 until parameter.pmpEntries).map { i =>
          state.address.asBits.bits((i + 1) * wordBits - 1, i * wordBits)
        }
        val masks = (0 until parameter.pmpEntries).map { i =>
          state.napotMask.asBits.bits((i + 1) * maskWidth - 1, i * maskWidth)
        }
        val expectedMasksOk = (0 until parameter.pmpEntries)
          .map[Referable[Bool]] { i =>
            masks(i) === napotCmpMask(0.B(1) ## addrs(i), cfgs(i).bit(3))
          }
          .reduce(_ & _)
        val expectedTorOk = (0 until parameter.pmpEntries)
          .map[Referable[Bool]] { i =>
            val ne = if i == 0 then addrs(0).asUInt =/= 0.U(wordBits) else addrs(i - 1).asUInt < addrs(i).asUInt
            state.torNonempty.asBits.bit(i) === ne
          }
          .reduce(_ & _)
        val cfgReservedOk = cfgs
          .map[Referable[Bool]](c => (c.bits(6, 5) === 0.B(2)) & (c.bit(0) | !c.bit(1)))
          .reduce(_ & _)
        DitDahA3Formal.assumeActive(expectedMasksOk, "pmp_assume_napot_masks_valid")
        DitDahA3Formal.assumeActive(expectedTorOk, "pmp_assume_tor_nonempty_valid")
        DitDahA3Formal.assumeActive(cfgReservedOk, "pmp_assume_cfg_legal")
        DitDahA3Formal.assumeActive(io.inst.privilege =/= 2.U(2), "pmp_assume_inst_priv_valid")
        DitDahA3Formal.assumeActive(io.mem0.privilege =/= 2.U(2), "pmp_assume_mem0_priv_valid")
        DitDahA3Formal.assumeActive(io.mem1.privilege =/= 2.U(2), "pmp_assume_mem1_priv_valid")

      DitDahA3Formal.safety(parameter):
        val cfgs   = (0 until parameter.pmpEntries).map(i => state.config.asBits.bits(i * 8 + 7, i * 8))
        val cfg0   = cfgs(0)
        val addr0  = state.address.asBits.bits(wordBits - 1, 0)
        val allOff = cfgs.map[Referable[Bool]](c => c.bits(4, 3) === 0.B(2)).reduce(_ & _)
        val hiZero = 0.B(64 - physicalBits)
        val na4CrossMem0 = (cfg0.bits(4, 3) === 2.B(2)) &
          (io.mem0.address === (hiZero ## addr0 ## 0.B(2)).asUInt) &
          (io.mem0.size === 3.U(3))
        val torCrossMem1 = (cfg0.bits(4, 3) === 1.B(2)) &
          (addr0.asUInt > 0.U(wordBits)) &
          (io.mem1.address === (hiZero ## (addr0.asUInt - 1.U(wordBits)).asBits.bits(wordBits - 1, 0) ## 0.B(2)).asUInt) &
          (io.mem1.size === 3.U(3))
        val sameMemReq = (io.mem0.address === io.mem1.address) &
          (io.mem0.size === io.mem1.size) &
          (io.mem0.write === io.mem1.write) &
          (io.mem0.fetch === io.mem1.fetch) &
          (io.mem0.atomic === io.mem1.atomic) &
          (io.mem0.executeRead === io.mem1.executeRead) &
          (io.mem0.management === io.mem1.management) &
          (io.mem0.privilege === io.mem1.privilege)
        val napotCrossMem0 = (cfg0.bits(4, 3) === 3.B(2)) & mem0Eval.hits(0) & !mem0Eval.fulls(0)
        // Entry 0 denying access overrides any higher-index matching entry (lowest-index priority).
        val entry0DenyS = mem0Eval.hits(0) & (io.mem0.privilege =/= 3.U(2)) & (cfg0.bits(2, 0) === 0.B(3))
        // M-mode unlocked matching entry 0 with full containment allows access.
        DitDahA3Formal.assertActive(
          !(mem0Eval.hits(0) & mem0Eval.fulls(0) & !cfg0.bit(7) & (io.mem0.privilege === 3.U(2)) & mem0Eval.rangeOk) |
            io.mem0Allowed,
          "pmp_m_unlocked_allows"
        )
        // M-mode default allows when all entries are OFF and range is valid.
        DitDahA3Formal.assertActive(
          !(allOff & (io.inst.privilege === 3.U(2)) & instEval.rangeOk) | io.instAllowed,
          "pmp_m_all_off_allows"
        )
        // Locked entry 0 with rwx==0 denies even M-mode.
        DitDahA3Formal.assertActive(
          !(mem0Eval.hits(0) & cfg0.bit(7) & (cfg0.bits(2, 0) === 0.B(3))) | !io.mem0Allowed,
          "pmp_locked_rwx0_denies_m"
        )
        // S/U-mode with all entries OFF denies across all three check ports.
        DitDahA3Formal.assertActive(
          !(allOff & (io.inst.privilege =/= 3.U(2))) | !io.instAllowed,
          "pmp_su_all_off_denies_inst"
        )
        DitDahA3Formal.assertActive(
          !(allOff & (io.mem0.privilege =/= 3.U(2))) | !io.mem0Allowed,
          "pmp_su_all_off_denies_mem0"
        )
        DitDahA3Formal.assertActive(
          !(allOff & (io.mem1.privilege =/= 3.U(2))) | !io.mem1Allowed,
          "pmp_su_all_off_denies_mem1"
        )
        // Cross-boundary accesses spanning out of an NA4, TOR, or NAPOT region must be denied.
        DitDahA3Formal.assertActive(!na4CrossMem0 | !io.mem0Allowed, "pmp_na4_cross_boundary_denies")
        DitDahA3Formal.assertActive(!torCrossMem1 | !io.mem1Allowed, "pmp_tor_cross_boundary_denies")
        DitDahA3Formal.assertActive(!napotCrossMem0 | !io.mem0Allowed, "pmp_napot_cross_boundary_denies")
        // Lowest-index PMP entry takes strict priority over higher-index entries.
        DitDahA3Formal.assertActive(!entry0DenyS | !io.mem0Allowed, "pmp_lowest_index_priority")
        // Execute-read (HLVX) requires both R and X; management (Zicbom) allows R or W.
        val hlvxNoR = mem0Eval.hits(0) & mem0Eval.fulls(0) & (io.mem0.privilege =/= 3.U(2)) &
          io.mem0.executeRead & !cfg0.bit(0) & cfg0.bit(2)
        DitDahA3Formal.assertActive(!hlvxNoR | !io.mem0Allowed, "pmp_hlvx_requires_r_and_x")
        // Identical requests on mem0 and mem1 produce identical results.
        DitDahA3Formal.assertActive(!sameMemReq | (io.mem0Allowed === io.mem1Allowed), "pmp_mem_ports_consistent")
        if parameter.pmpEntries >= 3 then
          val cfg1  = cfgs(1)
          val cfg2  = cfgs(2)
          val addr0U = addr0.asUInt
          val addr1U = state.address.asBits.bits(2 * wordBits - 1, wordBits).asUInt
          val addr2U = state.address.asBits.bits(3 * wordBits - 1, 2 * wordBits).asUInt
          val m0W0   = io.mem0.address.asBits.bits(physicalBits - 1, 2).asUInt
          val m0W1   = (m0W0 + 1.U(wordBits)).asBits.bits(wordBits - 1, 0).asUInt
          val m0Span = (io.mem0.size === 1.U(3)).?(1.U(4), (io.mem0.size === 2.U(3)).?(3.U(4), 7.U(4)))
          val m0MisSize = (io.mem0.size >= 1.U(3)) & (io.mem0.size <= 3.U(3))
          val m0SpansW  = m0MisSize & (((0.B(2) ## io.mem0.address.asBits.bits(1, 0)).asUInt + m0Span) >= 4.U(4)) &
            (m0W0 =/= ((BigInt(1) << wordBits) - 1).U(wordBits))
          val m0Su      = io.mem0.privilege =/= 3.U(2)
          val m0M       = io.mem0.privilege === 3.U(2)
          val e0Off     = cfg0.bits(4, 3) === 0.B(2)
          val e1Na4Rw   = (cfg1.bits(4, 3) === 2.B(2)) & (cfg1.bits(1, 0) === 3.B(2))
          val e2Na4Rw   = (cfg2.bits(4, 3) === 2.B(2)) & (cfg2.bits(1, 0) === 3.B(2))
          val adjNa4Mis = m0SpansW & m0Su & e0Off & e1Na4Rw & e2Na4Rw & (addr1U === m0W0) & (addr2U === m0W1)
          val adjTorMis = m0SpansW & m0Su & e0Off &
            (cfg1.bits(4, 3) === 1.B(2)) & (cfg1.bits(1, 0) === 3.B(2)) &
            (cfg2.bits(4, 3) === 1.B(2)) & (cfg2.bits(1, 0) === 3.B(2)) &
            (addr0U <= m0W0) & (addr1U === m0W1) & (m0W1 < addr2U)
          val adjNapotMis = m0SpansW & m0Su & e0Off &
            (cfg1.bits(4, 3) === 3.B(2)) & (cfg1.bits(1, 0) === 3.B(2)) &
            (cfg2.bits(4, 3) === 3.B(2)) & (cfg2.bits(1, 0) === 3.B(2)) &
            !addr1U.asBits.bit(0) & (m0W0 === (addr1U + 1.U(wordBits)).asBits.bits(wordBits - 1, 0).asUInt) &
            (addr2U === (addr1U + 2.U(wordBits)).asBits.bits(wordBits - 1, 0).asUInt)
          val lockedNa4Mis = m0SpansW & m0M & e0Off & e1Na4Rw & e2Na4Rw & cfg1.bit(7) & cfg2.bit(7) &
            (addr1U === m0W0) & (addr2U === m0W1)
          val midWordNa4 = (io.mem0.size === 3.U(3)) & (io.mem0.address.asBits.bits(1, 0) =/= 0.B(2)) &
            (m0W0 < ((BigInt(1) << wordBits) - 2).U(wordBits)) &
            (cfg0.bits(4, 3) === 2.B(2)) & (cfg0.bits(1, 0) === 3.B(2)) & (addr0U === m0W1)
          DitDahA3Formal.assertActive(!adjNa4Mis | !io.mem0Allowed, "pmp_misaligned_adj_na4_denies")
          DitDahA3Formal.assertActive(!adjTorMis | !io.mem0Allowed, "pmp_misaligned_adj_tor_denies")
          DitDahA3Formal.assertActive(!adjNapotMis | !io.mem0Allowed, "pmp_misaligned_adj_napot_denies")
          DitDahA3Formal.assertActive(!lockedNa4Mis | !io.mem0Allowed, "pmp_misaligned_locked_m_denies")
          DitDahA3Formal.assertActive(!midWordNa4 | !io.mem0Allowed, "pmp_misaligned_3word_mid_na4_denies")

      DitDahA3Formal.cover(parameter):
        val cfg0   = state.config.asBits.bits(7, 0)
        val addr0  = state.address.asBits.bits(wordBits - 1, 0)
        val hiZero = 0.B(64 - physicalBits)
        val na4CrossCov = (cfg0.bits(4, 3) === 2.B(2)) &
          (io.mem0.address === (hiZero ## addr0 ## 0.B(2)).asUInt) &
          (io.mem0.size === 3.U(3))
        DitDahA3Formal.coverActive(
          (cfg0.bits(4, 3) === 1.B(2)) & mem0Eval.hits(0) & (io.mem0.privilege === 0.U(2)) & io.mem0Allowed,
          "cov_pmp_tor_hit"
        )
        DitDahA3Formal.coverActive(
          (cfg0.bits(4, 3) === 2.B(2)) & mem0Eval.hits(0) & (io.mem0.privilege === 0.U(2)) & io.mem0Allowed,
          "cov_pmp_na4_hit"
        )
        DitDahA3Formal.coverActive(
          (cfg0.bits(4, 3) === 3.B(2)) & mem0Eval.hits(0) & (io.mem0.privilege === 1.U(2)) & io.mem0Allowed,
          "cov_pmp_napot_hit"
        )
        DitDahA3Formal.coverActive(
          cfg0.bit(7) & (cfg0.bits(2, 0) === 0.B(3)) & mem0Eval.hits(0) & (io.mem0.privilege === 3.U(2)) & !io.mem0Allowed,
          "cov_pmp_lock_denies_m"
        )
        DitDahA3Formal.coverActive(
          na4CrossCov & (cfg0.bits(2, 0) === 7.B(3)) & (io.mem0.privilege === 3.U(2)) & !io.mem0Allowed,
          "cov_pmp_cross_boundary_denies"
        )
        DitDahA3Formal.coverActive(
          io.instAllowed & !io.mem0Allowed & io.mem1Allowed,
          "cov_pmp_3port_independent"
        )
        if parameter.pmpEntries >= 3 then
          val cfg1   = state.config.asBits.bits(15, 8)
          val cfg2   = state.config.asBits.bits(23, 16)
          val addr0U = addr0.asUInt
          val addr1U = state.address.asBits.bits(2 * wordBits - 1, wordBits).asUInt
          val addr2U = state.address.asBits.bits(3 * wordBits - 1, 2 * wordBits).asUInt
          val m0W0   = io.mem0.address.asBits.bits(physicalBits - 1, 2).asUInt
          val m0W1   = (m0W0 + 1.U(wordBits)).asBits.bits(wordBits - 1, 0).asUInt
          val e0Off  = cfg0.bits(4, 3) === 0.B(2)
          val e1Na4  = (cfg1.bits(4, 3) === 2.B(2)) & (cfg1.bits(1, 0) === 3.B(2))
          val e2Na4  = (cfg2.bits(4, 3) === 2.B(2)) & (cfg2.bits(1, 0) === 3.B(2))
          val adjNa4 = e0Off & e1Na4 & e2Na4 & (addr1U === m0W0) & (addr2U === m0W1) & (io.mem0.privilege =/= 3.U(2))
          DitDahA3Formal.coverActive(
            adjNa4 & (io.mem0.size === 1.U(3)) & (io.mem0.address.asBits.bits(1, 0) === 3.B(2)) & !io.mem0Allowed,
            "cov_pmp_misaligned_e16_na4_denies"
          )
          DitDahA3Formal.coverActive(
            adjNa4 & (io.mem0.size === 2.U(3)) & (io.mem0.address.asBits.bits(1, 0) =/= 0.B(2)) & !io.mem0Allowed,
            "cov_pmp_misaligned_e32_na4_denies"
          )
          DitDahA3Formal.coverActive(
            adjNa4 & (io.mem0.size === 3.U(3)) & (io.mem0.address.asBits.bits(2, 0) =/= 0.B(3)) & !io.mem0Allowed,
            "cov_pmp_misaligned_e64_na4_denies"
          )
          DitDahA3Formal.coverActive(
            (io.mem0.size === 3.U(3)) & (io.mem0.address.asBits.bits(1, 0) =/= 0.B(2)) &
              (cfg0.bits(4, 3) === 2.B(2)) & (cfg0.bits(1, 0) === 3.B(2)) & (addr0U === m0W1) & !io.mem0Allowed,
            "cov_pmp_misaligned_3word_mid_na4_denies"
          )
