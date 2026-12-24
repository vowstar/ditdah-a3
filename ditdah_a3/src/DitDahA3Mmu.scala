// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
package com.vowstar.ditdah.a3

import java.lang.foreign.Arena
import me.jiuyang.zaozi.*
import me.jiuyang.zaozi.default.{*, given}
import me.jiuyang.zaozi.reftpe.*
import me.jiuyang.zaozi.valuetpe.*
import org.llvm.mlir.scalalib.capi.ir.{Block, Context}

class MmuCsrState extends Bundle:
  val satp          = Aligned(UInt(64))
  val vsatp         = Aligned(UInt(64))
  val hgatp         = Aligned(UInt(64))
  val privilege       = Aligned(UInt(2))
  val dataPrivilege   = Aligned(UInt(2))
  val virtualMode     = Aligned(Bool())
  val dataVirtualMode = Aligned(Bool())
  val sum           = Aligned(Bool())
  val mxr           = Aligned(Bool())
  val hsMxr         = Aligned(Bool())
  val pbmte         = Aligned(Bool())
  val hpbmte        = Aligned(Bool())
  val pmm           = Aligned(UInt(2))
  val spvp          = Aligned(Bool())
  val vsSum         = Aligned(Bool())
  val vsMxr         = Aligned(Bool())
  val hypPmm        = Aligned(UInt(2))

class MmuReq extends Bundle:
  val valid    = Aligned(Bool())
  val vaddr    = Aligned(UInt(64))
  val size     = Aligned(UInt(3))
  val isWrite  = Aligned(Bool())
  val isFetch  = Aligned(Bool())
  val isAtomic = Aligned(Bool())
  val isHypMem  = Aligned(Bool())
  val isHlvx    = Aligned(Bool())
  val isCboMgmt = Aligned(Bool())
  val cancel    = Aligned(Bool())

class MmuResp(paBits: Int) extends Bundle:
  val hit          = Aligned(Bool())
  val done         = Aligned(Bool())
  val paddr        = Aligned(UInt(paBits))
  val pbmt         = Aligned(UInt(2))
  val fault        = Aligned(Bool())
  val cause        = Aligned(UInt(6))
  val gaddr        = Aligned(UInt(64))
  val implicitRead = Aligned(Bool())

class MmuMaintReq extends Bundle:
  val valid    = Aligned(Bool())
  val isGuest  = Aligned(Bool())
  val isVs     = Aligned(Bool())
  val hasVaddr = Aligned(Bool())
  val hasAsid  = Aligned(Bool())
  val vaddr    = Aligned(UInt(64))
  val asid     = Aligned(UInt(16))
  val vmid     = Aligned(UInt(14))

class PtwMemReq(paBits: Int) extends Bundle:
  val paddr    = Aligned(UInt(paBits))
  val walkerId = Aligned(UInt(1))

class PtwMemResp extends Bundle:
  val rdata    = Aligned(UInt(64))
  val busError = Aligned(Bool())
  val walkerId = Aligned(UInt(1))

class DitDahA3MmuIO(parameter: DitDahA3Parameter) extends HWBundle(parameter):
  val clock    = Flipped(Clock())
  val reset    = Flipped(Reset())
  val csr      = Flipped(new MmuCsrState)
  val pmp      = Option.when(parameter.pmpEntries > 0)(Flipped(new PmpState(parameter)))
  val maint    = Flipped(new MmuMaintReq)
  val instReq  = Flipped(new MmuReq)
  val instResp = Aligned(new MmuResp(parameter.physicalAddressBits))
  val mem0Req  = Flipped(new MmuReq)
  val mem0Resp = Aligned(new MmuResp(parameter.physicalAddressBits))
  val mem1Req  = Flipped(new MmuReq)
  val mem1Resp = Aligned(new MmuResp(parameter.physicalAddressBits))
  val ptwReq   = Aligned(new Decoupled(new PtwMemReq(parameter.physicalAddressBits)))
  val ptwResp  = Flipped(new Decoupled(new PtwMemResp))
  val busy     = Aligned(Bool())

// Capture all translation controls at acceptance. PMP is checked at physical access time.
private class MmuAccess extends Bundle:
  val va        = Aligned(Bits(64))
  val size      = Aligned(UInt(3))
  val store     = Aligned(Bool())
  val fetch     = Aligned(Bool())
  val hlvx      = Aligned(Bool())
  val cboMgmt   = Aligned(Bool())
  val atomic    = Aligned(Bool())
  val priv      = Aligned(UInt(2))
  val sum       = Aligned(Bool())
  val mxr       = Aligned(Bool())
  val hsMxr     = Aligned(Bool())
  val root      = Aligned(Bits(44))
  val gRoot     = Aligned(Bits(44))
  val mode      = Aligned(Bits(4))
  val gMode     = Aligned(Bits(4))
  val guest     = Aligned(Bool())
  val asid      = Aligned(Bits(16))
  val vmid      = Aligned(Bits(14))
  val pbmte     = Aligned(Bool())
  val gPbmte    = Aligned(Bool())

// Compact combined TLB entry. Page sizes use 3-bit codes (0=4K, 1=64K, 2=2M, 3=1G, 4=512G).
// Cached leaves always have A=1 (and U=1 for G-stage), so only variable permission bits are stored.
private class MmuEntry(vpnW: Int, ppnW: Int, asidW: Int, vmidW: Int) extends Bundle:
  val vpn        = Aligned(Bits(vpnW))
  val ppn        = Aligned(Bits(ppnW))
  val asid       = Aligned(Bits(asidW))
  val vmid       = Aligned(Bits(vmidW))
  val effSize    = Aligned(UInt(3))
  val vaSize     = Aligned(UInt(3))
  val mode       = Aligned(Bits(2))
  val gMode      = Aligned(Bits(2))
  val guest      = Aligned(Bool())
  val globalPage = Aligned(Bool())
  val flags      = Aligned(Bits(5))
  val gFlags     = Aligned(Bits(4))
  val pbmt       = Aligned(Bits(2))
  val pbmte      = Aligned(Bool())
  val gPbmte     = Aligned(Bool())

@generator
object DitDahA3Mmu
    extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3MmuIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3Mmu"

  private type Flag   = Referable[Bool]
  private type Word   = Referable[Bits]
  private type Num    = Referable[UInt]
  private type Access = Referable[MmuAccess]
  private type Entry  = Referable[MmuEntry]
  private type IO     = Interface[DitDahA3MmuIO]

  private def lowMask(n: Int): BigInt = (BigInt(1) << n) - 1

  private def hasL2(p: DitDahA3Parameter): Boolean =
    (p.virtualAddressBits != 0) && (p.l2TlbEntries > 0)

  private def vpnBits(p: DitDahA3Parameter): Int =
    if p.virtualAddressBits == 0 then 1
    else if p.enableHypervisor then p.virtualAddressBits - 10
    else p.virtualAddressBits - 12

  private def ppnBits(p: DitDahA3Parameter): Int = p.physicalAddressBits - 12
  private def asidW(p: DitDahA3Parameter): Int = math.max(1, p.asidBits)
  private def vmidW(p: DitDahA3Parameter): Int = if p.enableHypervisor then math.max(1, p.vmidBits) else 1

  private def newEntry(p: DitDahA3Parameter): MmuEntry =
    new MmuEntry(vpnBits(p), ppnBits(p), asidW(p), vmidW(p))

  private def slice(w: Word, hi: Int, lo: Int)(using Arena, Context, Block, InstanceContext): Word =
    if hi == lo then w.bit(lo).asBits else w.bits(hi, lo)

  private def zeroEntry(p: DitDahA3Parameter)(using Arena, Context, Block, InstanceContext): Entry =
    val e = Wire(newEntry(p))
    e.vpn        := 0.B(vpnBits(p))
    e.ppn        := 0.B(ppnBits(p))
    e.asid       := 0.B(asidW(p))
    e.vmid       := 0.B(vmidW(p))
    e.effSize    := 0.U(3)
    e.vaSize     := 0.U(3)
    e.mode       := 0.B(2)
    e.gMode      := 0.B(2)
    e.guest      := false.B
    e.globalPage := false.B
    e.flags      := 0.B(5)
    e.gFlags     := 0.B(4)
    e.pbmt       := 0.B(2)
    e.pbmte      := false.B
    e.gPbmte     := false.B
    e

  private def encodeMode(m: Word)(using Arena, Context, Block, InstanceContext): Word =
    m.bit(3).asBits ## m.bit(0).asBits

  private def decodeMode(m: Word)(using Arena, Context, Block, InstanceContext): Word =
    m.bit(1).asBits ## 0.B(2) ## m.bit(0).asBits

  private def sizeToMask(sz: Num)(using Arena, Context, Block, InstanceContext): Word =
    (sz === 4.U(3)).?(lowMask(27).B(27),
      (sz === 3.U(3)).?(lowMask(18).B(27),
        (sz === 2.U(3)).?(lowMask(9).B(27),
          (sz === 1.U(3)).?(15.B(27), 0.B(27)))))

  private def minSize(a: Num, b: Num)(using Arena, Context, Block, InstanceContext): Num =
    (a < b).?(a, b)

  private def packS1Flags(f8: Word)(using Arena, Context, Block, InstanceContext): Word =
    f8.bit(7).asBits ## f8.bits(4, 1)

  private def unpackS1Flags(f5: Word)(using Arena, Context, Block, InstanceContext): Word =
    f5.bit(4).asBits ## 1.B(1) ## 0.B(1) ## f5.bits(3, 0) ## 1.B(1)

  private def packGFlags(f8: Word)(using Arena, Context, Block, InstanceContext): Word =
    f8.bit(7).asBits ## f8.bits(3, 1)

  private def unpackGFlags(f4: Word)(using Arena, Context, Block, InstanceContext): Word =
    f4.bit(3).asBits ## 1.B(1) ## 0.B(1) ## 1.B(1) ## f4.bits(2, 0) ## 1.B(1)

  private def plruNext(tree: Word, way: Num)(using Arena, Context, Block, InstanceContext): Num =
    val right = way.asBits.bit(1)
    val other = !way.asBits.bit(0)
    ((!right).asBits ## (right.?(other, tree.bit(1))).asBits ##
      (right.?(tree.bit(0), other)).asBits).asUInt

  private def l2EntryWidth(p: DitDahA3Parameter, l2SetBits: Int): Int =
    (vpnBits(p) - l2SetBits) + ppnBits(p) + asidW(p) + vmidW(p) + 19

  private def packL2(p: DitDahA3Parameter, l2SetBits: Int, e: Entry)(using
    Arena, Context, Block, InstanceContext
  ): Num =
    val tag = slice(e.vpn, vpnBits(p) - 1, l2SetBits)
    (tag ## e.ppn ## e.asid ## e.vmid ## e.mode ## e.gMode ##
      e.guest.asBits ## e.globalPage.asBits ## e.flags ## e.gFlags ##
      e.pbmt ## e.pbmte.asBits ## e.gPbmte.asBits).asUInt

  private def unpackL2(p: DitDahA3Parameter, l2SetBits: Int, raw: Word, setIdx: Num)(using
    Arena, Context, Block, InstanceContext
  ): Entry =
    val vmW  = vmidW(p)
    val asW  = asidW(p)
    val ppnW = ppnBits(p)
    val tagW = vpnBits(p) - l2SetBits
    val vmLo = 19
    val asLo = vmLo + vmW
    val ppLo = asLo + asW
    val tgLo = ppLo + ppnW
    val mode = raw.bits(18, 17)
    val e    = Wire(newEntry(p))
    e.gPbmte     := raw.bit(0)
    e.pbmte      := raw.bit(1)
    e.pbmt       := raw.bits(3, 2)
    e.gFlags     := raw.bits(7, 4)
    e.flags      := raw.bits(12, 8)
    e.globalPage := raw.bit(13)
    e.guest      := raw.bit(14)
    e.gMode      := raw.bits(16, 15)
    e.mode       := mode
    e.vmid       := slice(raw, asLo - 1, vmLo)
    e.asid       := slice(raw, ppLo - 1, asLo)
    e.ppn        := slice(raw, tgLo - 1, ppLo)
    e.vpn        := slice(raw, tgLo + tagW - 1, tgLo) ## setIdx.asBits
    e.effSize    := 0.U(3)
    e.vaSize     := (mode === 0.B(2)).?(4.U(3), 0.U(3))
    e

  private def maskedAddress(va: Word, pmm: Num, paged: Flag)(using
    Arena, Context, Block, InstanceContext
  ): Word =
    def extend(n: Int): Word =
      (paged & va.bit(63 - n)).?(lowMask(n).B(n), 0.B(n)) ## va.bits(63 - n, 0)
    (pmm === 2.U(2)).?(extend(7), (pmm === 3.U(2)).?(extend(16), va))

  private def access(p: DitDahA3Parameter, csr: Referable[MmuCsrState], req: Referable[MmuReq], inst: Boolean)(using
    Arena, Context, Block, InstanceContext
  ): Access =
    val a = Wire(new MmuAccess)
    val fetch = inst.B | req.isFetch
    val isHyp = !inst.B & !req.isFetch & p.enableHypervisor.B & req.isHypMem
    val priv = isHyp.?(csr.spvp.?(1.U(2), 0.U(2)), fetch.?(csr.privilege, csr.dataPrivilege))
    val enabled = (p.virtualAddressBits != 0).B & (priv =/= 3.U(2))
    val virt = isHyp.?(true.B, fetch.?(csr.virtualMode, csr.dataVirtualMode))
    val guest = enabled & p.enableHypervisor.B & virt
    val satp = guest.?(csr.vsatp, csr.satp).asBits
    val hg = csr.hgatp.asBits
    val mode = enabled.?(satp.bits(63, 60), 0.B(4))
    val paged = mode =/= 0.B(4)
    val va = req.vaddr.asBits
    val effPmm = isHyp.?(csr.hypPmm, csr.pmm)
    val isHlvx = isHyp & req.isHlvx
    a.va := (if p.enableSsnpm && !inst then (fetch | isHlvx).?(va, maskedAddress(va, effPmm, paged)) else va)
    a.size := req.size
    a.store := req.isWrite | req.isAtomic
    a.fetch := fetch
    a.hlvx := isHlvx
    a.cboMgmt := !inst.B & !req.isFetch & req.isCboMgmt
    a.atomic := req.isAtomic
    a.priv := priv
    a.sum := isHyp.?(csr.vsSum, csr.sum)
    a.mxr := isHyp.?(csr.vsMxr | csr.hsMxr, csr.mxr | (guest & csr.hsMxr))
    a.hsMxr := csr.hsMxr
    a.root := satp.bits(43, 0)
    a.gRoot := hg.bits(43, 0)
    a.mode := mode
    a.gMode := guest.?(hg.bits(63, 60), 0.B(4))
    a.guest := guest
    a.asid := paged.?(satp.bits(59, 44) & lowMask(p.asidBits).B(16), 0.B(16))
    a.vmid := guest.?(hg.bits(57, 44) & lowMask(p.vmidBits).B(14), 0.B(14))
    a.pbmte := p.enableSvpbmt.B & csr.pbmte & (!guest | csr.hpbmte)
    a.gPbmte := p.enableSvpbmt.B & csr.pbmte
    a

  private def canonical(p: DitDahA3Parameter, a: Access)(using Arena, Context, Block, InstanceContext): Flag =
    def extended(n: Int): Flag =
      a.va.bits(63, n) === a.va.bit(n - 1).?(lowMask(64 - n).B(64 - n), 0.B(64 - n))
    (a.mode === 0.B(4)) | ((a.mode === 8.B(4)) & extended(39)) |
      ((p.virtualAddressBits == 48).B & (a.mode === 9.B(4)) & extended(48))

  private def validGpa(p: DitDahA3Parameter, mode: Word, gpa: Word)(using
    Arena, Context, Block, InstanceContext
  ): Flag =
    ((mode === 8.B(4)) & (gpa.bits(63, 41) === 0.B(23))) |
      ((p.virtualAddressBits == 48).B & (mode === 9.B(4)) & (gpa.bits(63, 50) === 0.B(14)))

  private def permitted(a: Access, f: Word, g: Flag, implicitRead: Flag)(using
    Arena, Context, Block, InstanceContext
  ): Flag =
    val user = f.bit(4)
    val privilegeOk = g.?(user, (a.priv === 0.U(2)).?(user, !user | (a.sum & !(a.fetch | a.hlvx))))
    val load = f.bit(1) | (f.bit(3) & g.?(a.hsMxr, a.mxr))
    val store = f.bit(2) & f.bit(7)
    val cboOk = f.bit(1) | f.bit(2) | (f.bit(3) & g.?(a.hsMxr, a.mxr))
    val explicit = (a.fetch | a.hlvx).?(f.bit(3) & !a.store, a.cboMgmt.?(cboOk, a.store.?(store, load)))
    // Implicit VS-stage PTE reads through G-stage ignore MXR (require R=1, A=1).
    privilegeOk & f.bit(6) & implicitRead.?(f.bit(1), explicit)

  private def cause(a: Access, accessFault: Flag, guestFault: Flag)(using
    Arena, Context, Block, InstanceContext
  ): Num =
    val physical = a.fetch.?(1.U(6), a.store.?(7.U(6), 5.U(6)))
    val page = a.fetch.?(12.U(6), a.store.?(15.U(6), 13.U(6)))
    val guest = a.fetch.?(20.U(6), a.store.?(23.U(6), 21.U(6)))
    accessFault.?(physical, guestFault.?(guest, page))

  private def matchVpn(p: DitDahA3Parameter, x: Word, y: Word, mask: Word)(using
    Arena, Context, Block, InstanceContext
  ): Flag =
    val w = vpnBits(p)
    val fullMask =
      if w > 27 then 0.B(w - 27) ## mask
      else if w == 27 then mask
      else slice(mask, w - 1, 0)
    ((x ^ y) & ~fullMask) === 0.B(w)

  private def entryMatches(p: DitDahA3Parameter, e: Entry, a: Access)(using
    Arena, Context, Block, InstanceContext
  ): Flag =
    val aAsid = slice(a.asid, asidW(p) - 1, 0)
    val aVmid = slice(a.vmid, vmidW(p) - 1, 0)
    val tag = (a.guest === e.guest) & (a.mode === decodeMode(e.mode)) & (a.gMode === decodeMode(e.gMode)) &
      (aVmid === e.vmid) & (e.globalPage | (aAsid === e.asid)) &
      (a.pbmte === e.pbmte) & (a.gPbmte === e.gPbmte)
    val vpn = matchVpn(p, slice(a.va, 12 + vpnBits(p) - 1, 12), e.vpn, sizeToMask(e.effSize))
    // Nested entries whose G-stage denies permission miss to the walker so htval reports the exact GPA.
    val gPermOk = (a.mode === 0.B(4)) | (a.gMode === 0.B(4)) |
      permitted(a, unpackGFlags(e.gFlags), true.B, false.B)
    tag & vpn & gPermOk

  private def invalidate(p: DitDahA3Parameter, io: IO, e: Entry)(using
    Arena, Context, Block, InstanceContext
  ): Flag =
    val m = io.maint
    val vpnW = vpnBits(p)
    // A guest's own SFENCE.VMA operates on the current VM's VS translations.
    val guestFence = p.enableHypervisor.B & io.csr.virtualMode & !m.isVs & !m.isGuest
    val vmid = (m.isVs | guestFence).?(io.csr.hgatp.asBits.bits(57, 44), m.vmid.asBits)
    val sameVm = e.vmid === slice(vmid & lowMask(p.vmidBits).B(14), vmidW(p) - 1, 0)
    val sameAs = e.asid === slice(m.asid.asBits & lowMask(p.asidBits).B(16), asidW(p) - 1, 0)
    val domain = (m.isVs | guestFence).?(e.guest & sameVm, !e.guest)
    val byVa = !m.hasVaddr | matchVpn(p, slice(m.vaddr.asBits, 12 + vpnW - 1, 12), e.vpn, sizeToMask(e.vaSize))
    val byAs = !m.hasAsid | (!e.globalPage & sameAs)
    // For GVMA, vaddr is the architectural rs1 (GPA >> 2), hasAsid qualifies the VMID.
    // Nested entries do not cache GPA, so GVMA conservatively clears all matching VMID entries.
    val byGpa = !m.hasVaddr | (e.mode =/= 0.B(2)) |
      matchVpn(p, slice(m.vaddr.asBits, 10 + vpnW - 1, 10), e.vpn, sizeToMask(e.effSize))
    val byVm = e.guest & (!m.hasAsid | sameVm)
    m.valid & m.isGuest.?(byVm & byGpa, domain & byVa & byAs)

  private case class Slot(valid: Reg[Bool], entry: Reg[MmuEntry])
  private case class Lookup(hit: Flag, entry: Entry)

  private def bank(p: DitDahA3Parameter, size: Int)(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope
  ): Seq[Slot] =
    val count = if p.virtualAddressBits == 0 then 0 else size
    Seq.fill(count) {
      val valid = RegInit(false.B)
      val entry = Reg(newEntry(p))
      Slot(valid, entry)
    }

  private def lookup(p: DitDahA3Parameter, bank: Seq[Slot], a: Access)(using
    Arena, Context, Block, InstanceContext
  ): Lookup =
    if bank.isEmpty then Lookup(false.B, zeroEntry(p))
    else
      val candidates = bank.map(slot => Lookup(slot.valid & entryMatches(p, slot.entry, a), slot.entry))
      // Balanced priority selection also handles overlapping translations coherently.
      def select(xs: Seq[Lookup]): Lookup =
        if xs.size == 1 then xs.head
        else
          val (left, right) = xs.splitAt(xs.size / 2)
          val l = select(left)
          val r = select(right)
          Lookup(l.hit | r.hit, l.hit.?(l.entry, r.entry))
      select(candidates)

  private case class Fill(valid: Flag, entry: Entry, pmpOnlyFault: Flag)

  private def update(p: DitDahA3Parameter, io: IO, bank: Seq[Slot], fills: Seq[Fill])(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope
  ): Unit =
    if bank.nonEmpty then
      val width = 32 - Integer.numberOfLeadingZeros(bank.size - 1)
      val victim = RegInit(0.U(width))
      for slot <- bank do
        when(invalidate(p, io, slot.entry)) { slot.valid := false.B }
      // Allocate adjacent victims for simultaneous data refills, including at wraparound.
      val next = fills.foldLeft[Num](victim) { (index, fill) =>
        for (slot, i) <- bank.zipWithIndex do
          when(fill.valid & (index === i.U(width))) {
            slot.valid := true.B
            slot.entry :<= fill.entry
          }
        val inc = (index + 1.U(width)).asBits.bits(width - 1, 0).asUInt
        val successor = (index === (bank.size - 1).U(width)).?(0.U(width), inc)
        fill.valid.?(successor, index)
      }
      victim := next

  // A walker saves the VS level while translating a VS PTE address through hgatp.
  // waiting remains set on a squash until the outstanding response is consumed.
  private case class Walker(
    active: Reg[Bool], waiting: Reg[Bool], owner: Reg[UInt], access: Reg[MmuAccess],
    address: Reg[Bits], level: Reg[UInt], guest: Reg[Bool], implicitRead: Reg[Bool],
    gpa: Reg[Bits], vsLevel: Reg[UInt], globalPage: Reg[Bool], vsFlags: Reg[Bits],
    vsSize: Reg[UInt], vsPbmt: Reg[Bits]
  )

  private def walker()(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope): Walker =
    val active = RegInit(false.B)
    val waiting = RegInit(false.B)
    val owner = Reg(UInt(2))
    val saved = Reg(new MmuAccess)
    val address = Reg(Bits(64))
    val level = Reg(UInt(2))
    val guest = Reg(Bool())
    val implicitRead = Reg(Bool())
    val gpa = Reg(Bits(64))
    val vsLevel = Reg(UInt(2))
    val globalPage = Reg(Bool())
    val vsFlags = Reg(Bits(5))
    val vsSize = Reg(UInt(3))
    val vsPbmt = Reg(Bits(2))
    Walker(active, waiting, owner, saved, address, level, guest, implicitRead, gpa, vsLevel,
      globalPage, vsFlags, vsSize, vsPbmt)

  private def topLevel(mode: Word)(using Arena, Context, Block, InstanceContext): Num =
    (mode === 9.B(4)).?(3.U(2), 2.U(2))

  private def pteAddress(ppn: Word, va: Word, level: Num)(using Arena, Context, Block, InstanceContext): Word =
    val idx = (level === 3.U(2)).?(va.bits(47, 39),
      (level === 2.U(2)).?(va.bits(38, 30), (level === 1.U(2)).?(va.bits(29, 21), va.bits(20, 12))))
    0.B(8) ## ppn ## idx ## 0.B(3)

  private def beginGuest(w: Walker, a: Access, gpa: Word, implicitRead: Flag)(using
    Arena, Context, Block, InstanceContext
  ): Unit =
    // The four-page root has an eleven-bit index. Lower levels use nine bits.
    val idx = (a.gMode === 9.B(4)).?(gpa.bits(49, 39), gpa.bits(40, 30))
    w.address := 0.B(8) ## a.gRoot.bits(43, 2) ## idx ## 0.B(3)
    w.level := topLevel(a.gMode)
    w.guest := true.B
    w.implicitRead := implicitRead
    w.gpa := gpa

  private def beginPage(w: Walker, a: Access, ppn: Word, level: Num)(using
    Arena, Context, Block, InstanceContext
  ): Unit =
    val address = pteAddress(ppn, a.va, level)
    w.address := address
    w.level := level
    w.guest := false.B
    w.implicitRead := false.B
    when(a.gMode =/= 0.B(4)) {
      w.vsLevel := level
      beginGuest(w, a, address, true.B)
    }

  private def launch(w: Walker, owner: Num, a: Access)(using Arena, Context, Block, InstanceContext): Unit =
    w.active := true.B
    w.owner := owner
    w.access :<= a
    w.globalPage := false.B
    w.vsFlags := 0.B(5)
    w.vsSize := 4.U(3)
    w.vsPbmt := 0.B(2)
    beginPage(w, a, a.root, topLevel(a.mode))
    when(a.mode === 0.B(4)) { beginGuest(w, a, a.va, false.B) }

  private case class Pte(leaf: Flag, bad: Flag, ppn: Word, mask: Word, sizeCode: Num, flags: Word, pbmt: Word)

  private def decode(p: DitDahA3Parameter, w: Walker, raw: Word)(using
    Arena, Context, Block, InstanceContext
  ): Pte =
    val a = w.access
    val flags = raw.bits(7, 0)
    val ppn = raw.bits(53, 10)
    val pbmt = raw.bits(62, 61)
    val n = raw.bit(63)
    val leaf = raw.bit(1) | raw.bit(3)
    val last = w.level === 0.U(2)
    val superMask = (w.level === 3.U(2)).?(lowMask(27).B(27),
      (w.level === 2.U(2)).?(lowMask(18).B(27), last.?(0.B(27), lowMask(9).B(27))))
    val sizeCode = (w.level === 3.U(2)).?(4.U(3),
      (w.level === 2.U(2)).?(3.U(3),
        (w.level === 1.U(2)).?(2.U(3), n.?(1.U(3), 0.U(3)))))
    val misaligned = (ppn.bits(26, 0) & superMask) =/= 0.B(27)
    val napotOk = p.enableSvnapot.B & last & (ppn.bits(3, 0) === 8.B(4))
    val pbmtOk = (pbmt === 0.B(2)) | ((pbmt =/= 3.B(2)) & w.guest.?(a.gPbmte, a.pbmte))
    val reserved = !raw.bit(0) | (!raw.bit(1) & raw.bit(2)) | (raw.bits(60, 54) =/= 0.B(7))
    val badPointer = last | raw.bit(7) | raw.bit(6) | raw.bit(4) | n | (pbmt =/= 0.B(2))
    val badLeaf = misaligned | (n & !napotOk) | !pbmtOk | !permitted(a, flags, w.guest, w.implicitRead)
    Pte(leaf, reserved | leaf.?(badLeaf, badPointer), ppn, n.?(15.B(27), superMask), sizeCode, flags, pbmt)

  private def composeFull(ppn: Word, va: Word, mask: Word)(using Arena, Context, Block, InstanceContext): Word =
    val page = (ppn.bits(26, 0) & ~mask) | (va.bits(38, 12) & mask)
    0.B(8) ## ppn.bits(43, 27) ## page ## va.bits(11, 0)

  private def composeEntry(p: DitDahA3Parameter, ppn: Word, va: Word, mask: Word)(using
    Arena, Context, Block, InstanceContext
  ): Word =
    val w = ppnBits(p)
    val ppn44 = if w < 44 then 0.B(44 - w) ## ppn else ppn
    composeFull(ppn44, va, mask)

  private def refill(p: DitDahA3Parameter, w: Walker, pte: Pte, pa: Word)(using
    Arena, Context, Block, InstanceContext
  ): Entry =
    val a = w.access
    val e = Wire(newEntry(p))
    e.vpn        := slice(a.va, 12 + vpnBits(p) - 1, 12)
    e.ppn        := slice(pa, p.physicalAddressBits - 1, 12)
    e.asid       := slice(a.asid, asidW(p) - 1, 0)
    e.vmid       := slice(a.vmid, vmidW(p) - 1, 0)
    e.effSize    := w.guest.?(minSize(w.vsSize, pte.sizeCode), pte.sizeCode)
    e.vaSize     := w.guest.?(w.vsSize, pte.sizeCode)
    e.mode       := encodeMode(a.mode)
    e.gMode      := encodeMode(a.gMode)
    e.guest      := a.guest
    e.globalPage := w.globalPage | (!w.guest & pte.flags.bit(5))
    e.flags      := w.guest.?(w.vsFlags, packS1Flags(pte.flags))
    e.gFlags     := packGFlags(pte.flags)
    e.pbmt       := (w.guest & (w.vsPbmt =/= 0.B(2))).?(w.vsPbmt, pte.pbmt)
    e.pbmte      := a.pbmte
    e.gPbmte     := a.gPbmte
    e

  private case class WalkResult(
    issue: Flag, done: Flag, success: Flag, physicalFault: Flag, guestFault: Flag, entry: Entry
  )

  private def advance(w: Walker, pte: Pte, pa: Word)(using Arena, Context, Block, InstanceContext): Unit =
    val a = w.access
    val next = (w.level - 1.U(2)).asBits.bits(1, 0).asUInt
    when(!w.guest) { w.globalPage := w.globalPage | pte.flags.bit(5) }
    when(!pte.leaf & !w.guest) { beginPage(w, a, pte.ppn, next) }
    when(!pte.leaf & w.guest) {
      w.address := pteAddress(pte.ppn, w.gpa, next)
      w.level := next
    }
    when(pte.leaf & w.implicitRead) {
      // Resume the suspended VS lookup using the translated physical PTE address.
      w.address := pa
      w.level := w.vsLevel
      w.guest := false.B
      w.implicitRead := false.B
    }
    when(pte.leaf & !w.guest & (a.gMode =/= 0.B(4))) {
      w.vsFlags := packS1Flags(pte.flags)
      w.vsSize := pte.sizeCode
      w.vsPbmt := pte.pbmt
      beginGuest(w, a, pa, false.B)
    }

  private def step(p: DitDahA3Parameter, io: IO, w: Walker, id: Int, kill: Flag, inBuf: Flag)(using
    Arena, Context, Block, InstanceContext
  ): WalkResult =
    val live = w.active & !kill
    val read = live & !w.waiting
    val badGpa = w.guest & !validGpa(p, w.access.gMode, w.gpa)
    val allowed = DitDahA3Pmp.checkAllowed(p, io.pmp, w.address.asUInt, 3.U(3),
      false.B, false.B, false.B, 1.U(2))
    val issue = read & !badGpa & allowed
    val response = io.ptwResp.bits
    val returned = w.waiting & !inBuf & io.ptwResp.valid & (response.walkerId === id.U(1))
    when(returned) { w.waiting := false.B }
    val pte = decode(p, w, response.rdata.asBits)
    val pa = composeFull(pte.ppn, w.guest.?(w.gpa, w.access.va), pte.mask)
    val received = live & returned
    val validPte = received & !response.busError & !pte.bad
    val finalLeaf = pte.leaf & !w.implicitRead & (w.guest | (w.access.gMode === 0.B(4)))
    val paOutOfRange =
      if p.physicalAddressBits < 56 then
        pa.bits(55, p.physicalAddressBits) =/= 0.B(56 - p.physicalAddressBits)
      else false.B
    val physicalFault = (read & !badGpa & !allowed) | (received & response.busError) |
      (validPte & finalLeaf & paOutOfRange)
    val pageFault = (read & badGpa) | (received & !response.busError & pte.bad)
    val success = validPte & finalLeaf & !paOutOfRange
    val done = success | physicalFault | pageFault
    when(validPte & !finalLeaf) { advance(w, pte, pa) }
    when(kill | done) { w.active := false.B }
    WalkResult(issue, done, success, physicalFault, pageFault & w.guest, refill(p, w, pte, pa))

  private case class PtwArb(launch: Flag, launchOne: Flag)

  private def arbitrate(
    p: DitDahA3Parameter,
    io: IO,
    ws: Seq[Walker],
    results: Seq[WalkResult],
    ptwBufValid: Reg[Bool],
    ptwBufPaddr: Reg[UInt],
    ptwBufId: Reg[UInt]
  )(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope
  ): PtwArb =
    val preferOne = RegInit(false.B)
    val one = results(1).issue & (!results(0).issue | preferOne)
    val valid = results(0).issue | results(1).issue
    val address = one.?(ws(1).address, ws(0).address)
    val canLoad = !ptwBufValid | io.ptwReq.ready
    val launch = canLoad & valid
    when(launch) {
      ptwBufValid := true.B
      ptwBufPaddr := address.bits(p.physicalAddressBits - 1, 0).asUInt
      ptwBufId    := one.asBits.asUInt
      preferOne   := !one
    }.otherwise {
      when(ptwBufValid & io.ptwReq.ready) { ptwBufValid := false.B }
    }
    when(launch & !one) { ws(0).waiting := true.B }
    when(launch & one) { ws(1).waiting := true.B }
    io.ptwReq.valid := ptwBufValid
    io.ptwReq.bits.paddr := ptwBufPaddr
    io.ptwReq.bits.walkerId := ptwBufId
    val respReady0 = ws(0).waiting & !(ptwBufValid & (ptwBufId === 0.U(1)))
    val respReady1 = ws(1).waiting & !(ptwBufValid & (ptwBufId === 1.U(1)))
    io.ptwResp.ready := (io.ptwResp.bits.walkerId === 1.U(1)).?(respReady1, respReady0)
    PtwArb(launch, one)

  private case class Port(
    req: Referable[MmuReq], resp: Referable[MmuResp], now: Access, first: Lookup,
    pending: Reg[Bool], needL2: Reg[Bool], needWalk: Reg[Bool], saved: Reg[MmuAccess],
    kill: Flag, accept: Flag, bare: Flag, invalid: Flag
  )

  // Each port accepts one miss, even if both walker tags are occupied. The requester
  // may remove valid after acceptance or hold its request until hit or done.
  private def port(p: DitDahA3Parameter, io: IO, req: Referable[MmuReq], resp: Referable[MmuResp],
                   inst: Boolean, l1: Seq[Slot])(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope
  ): Port =
    val pending = RegInit(false.B)
    val needL2 = RegInit(false.B)
    val needWalk = RegInit(false.B)
    val saved = Reg(new MmuAccess)
    val a = access(p, io.csr, req, inst)
    val first = lookup(p, l1, a)
    val kill = req.cancel | io.maint.valid | io.reset.asBool
    val accept = req.valid & !pending & !kill
    val bare = (a.mode === 0.B(4)) & (a.gMode === 0.B(4))
    val invalid = !canonical(p, a) |
      ((a.mode === 0.B(4)) & !bare & !validGpa(p, a.gMode, a.va))
    when(accept & !bare & !invalid & !first.hit) {
      saved :<= a
      pending := true.B
      if hasL2(p) then needL2 := true.B else needWalk := true.B
    }
    when(kill) {
      pending := false.B
      needL2 := false.B
      needWalk := false.B
    }
    Port(req, resp, a, first, pending, needL2, needWalk, saved, kill, accept, bare, invalid)

  private case class L2Result(
    second: Seq[Lookup], fills: Seq[Fill], refillL2: Flag, l2WrPending: Flag,
    l2ReadEn: Flag, l2WriteEn: Flag, l2PipeValid: Flag, l2PipePort: Num,
    l2CmpValid: Flag, l2CmpPort: Num, l2SramHit: Flag,
    l2RespValid: Flag, l2RespPort: Num
  )

  private case class Dispatch(
    second: Seq[Lookup], start: Flag, ptwLaunch: Flag, ptwLaunchOne: Flag,
    l2ReadEn: Flag, l2WriteEn: Flag, l2PipeValid: Flag, l2PipePort: Num,
    l2CmpValid: Flag, l2CmpPort: Num, l2SramHit: Flag,
    l2RespValid: Flag, l2RespPort: Num
  )

  private def pick3(ready: Seq[Flag], i: Int)(using Arena, Context, Block, InstanceContext): Num =
    val j = (i + 1) % 3
    ready(i).?(i.U(2), ready(j).?(j.U(2), ((i + 2) % 3).U(2)))

  // Per-walker completion latch: decouples the PTW response/step() cone from serve()/PMP/Fill.
  private case class RegWalk(
    done: Reg[Bool], success: Reg[Bool], physicalFault: Reg[Bool], guestFault: Reg[Bool],
    implicitRead: Reg[Bool],
    owner: Reg[UInt], gpa: Reg[Bits], entry: Reg[MmuEntry], wasNested: Reg[Bool]
  )

  private def serve(p: DitDahA3Parameter, io: IO, x: Port, id: Int, regWs: Seq[RegWalk],
                    second: Lookup)(using
    Arena, Context, Block, InstanceContext
  ): Fill =
    val out = x.resp
    val from = regWs.indices.map(i => regWs(i).done & (regWs(i).owner === id.U(2)))
    val walkedForPort = from(0).?(regWs(0).entry, regWs(1).entry)
    val fill = second.hit.?(second.entry, walkedForPort)
    val complete = x.pending & !x.kill & (from(0) | from(1) | second.hit)
    when(complete) { x.pending := false.B }
    val walkAccess = (from(0) & regWs(0).physicalFault) | (from(1) & regWs(1).physicalFault)
    val walkGuest = (from(0) & regWs(0).guestFault) | (from(1) & regWs(1).guestFault)
    val walkImplicit = (from(0) & regWs(0).implicitRead) | (from(1) & regWs(1).implicitRead)
    val walkFailed = (from(0) & !regWs(0).success) | (from(1) & !regWs(1).success)
    val hit = x.accept & !x.invalid & (x.bare | x.first.hit)
    val done = complete | (x.accept & x.invalid)
    // Cached guest permission faults only hit when VS-stage is bare (GPA == VA); nested ones re-walk.
    val failedGpa = from(0).?(regWs(0).gpa, regWs(1).gpa)
    // Pending L2/PTW completion path: depends only on saved state and the fill entry.
    val compPa = composeEntry(p, fill.ppn, x.saved.va, sizeToMask(fill.effSize))
    val compAllowed = DitDahA3Pmp.checkAllowed(p, io.pmp, compPa.asUInt, x.saved.size, x.saved.store,
      x.saved.fetch, x.saved.atomic, x.saved.priv, allowFetch16 = true, allowLine64 = true,
      executeRead = Some(x.saved.hlvx), management = Some(x.saved.cboMgmt))
    val compVsOk = (x.saved.mode === 0.B(4)) | permitted(x.saved, unpackS1Flags(fill.flags),
      false.B, false.B)
    val compGOk = (x.saved.gMode === 0.B(4)) | permitted(x.saved, unpackGFlags(fill.gFlags),
      true.B, false.B)
    val compCached = !walkFailed
    val compPageFault = walkFailed | (compCached & (!compVsOk | !compGOk))
    val compGuestFault = walkGuest | (compCached & compVsOk & !compGOk)
    val compPhysicalFault = walkAccess | (!compPageFault & !compAllowed)
    val compFault = complete & (compPageFault | compPhysicalFault)
    val compCause = cause(x.saved, compPhysicalFault, compGuestFault)
    val compGuestAddr = walkGuest.?(failedGpa, x.saved.va)
    // L1 hit / bypass / invalid path: depends only on the current request and the L1 entry.
    val hitPa = x.bare.?(x.now.va,
      composeEntry(p, x.first.entry.ppn, x.now.va, sizeToMask(x.first.entry.effSize)))
    val hitAllowed = DitDahA3Pmp.checkAllowed(p, io.pmp, hitPa.asUInt, x.now.size, x.now.store,
      x.now.fetch, x.now.atomic, x.now.priv, allowFetch16 = true, allowLine64 = true,
      executeRead = Some(x.now.hlvx), management = Some(x.now.cboMgmt))
    val hitVsOk = (x.now.mode === 0.B(4)) | permitted(x.now, unpackS1Flags(x.first.entry.flags),
      false.B, false.B)
    val hitGOk = (x.now.gMode === 0.B(4)) | permitted(x.now, unpackGFlags(x.first.entry.gFlags),
      true.B, false.B)
    val hitCached = !x.bare & !x.invalid
    val hitPageFault = x.invalid | (hitCached & (!hitVsOk | !hitGOk))
    val hitGuestFault = (x.invalid & (x.now.mode === 0.B(4))) | (hitCached & hitVsOk & !hitGOk)
    val hitPhysicalFault = !hitPageFault & !hitAllowed
    val hitOrInv = hit | (x.accept & x.invalid)
    val hitFault = hitOrInv & (hitPageFault | hitPhysicalFault)
    val hitCause = cause(x.now, hitPhysicalFault, hitGuestFault)
    out.hit := hit
    out.done := done
    out.paddr := x.pending.?(compPa, hitPa).bits(p.physicalAddressBits - 1, 0).asUInt
    out.pbmt := x.pending.?(fill.pbmt, x.bare.?(0.B(2), x.first.entry.pbmt)).asUInt
    out.fault := x.pending.?(compFault, hitFault)
    out.cause := x.pending.?(compFault.?(compCause, 0.U(6)), hitFault.?(hitCause, 0.U(6)))
    out.gaddr := x.pending.?((compFault & compGuestFault).?(0.B(2) ## compGuestAddr.bits(63, 2),
      0.B(64)), (hitFault & hitGuestFault).?(0.B(2) ## x.now.va.bits(63, 2), 0.B(64))).asUInt
    out.implicitRead := x.pending & compFault & compGuestFault & walkImplicit
    // L1 refill is decoupled from the final physical PMP check: every later hit re-runs
    // checkAllowed on the exact access address/size/type/priv, and the current access still
    // raises the PMP fault through compFault/out.fault. Never fill on page/guest/PTW fault.
    Fill(complete & !compPageFault & !walkAccess, fill, !compPageFault & !walkAccess & !compAllowed)

  private def controller(p: DitDahA3Parameter, io: IO, ports: Seq[Port], itlb: Seq[Slot],
                         dtlb: Seq[Slot])(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope, DitDahA3UnitLayers
  ): Unit =
    val ws = Seq.fill(2)(walker())
    val ptwBufValid = RegInit(false.B)
    val ptwBufPaddr = RegInit(0.U(p.physicalAddressBits))
    val ptwBufId    = RegInit(0.U(1))
    val rs = ws.zipWithIndex.map { (w, i) =>
      val kill = (w.owner === 0.U(2)).?(ports(0).kill, (w.owner === 1.U(2)).?(ports(1).kill, ports(2).kill))
      val inBuf = ptwBufValid & (ptwBufId === i.U(1))
      step(p, io, w, i, kill, inBuf)
    }
    val ptwArb = arbitrate(p, io, ws, rs, ptwBufValid, ptwBufPaddr, ptwBufId)
    // Each walker gets its own completion latch, so both can finish on the same cycle without
    // conflict. serve() and the L2 refill read only these flops, never the step() cone.
    val regWs = Seq.fill(2)(RegWalk(
      RegInit(false.B), RegInit(false.B), RegInit(false.B), RegInit(false.B),
      RegInit(false.B),
      RegInit(0.U(2)), RegInit(0.B(64)), Reg(newEntry(p)), RegInit(false.B)
    ))
    for i <- 0 until 2 do
      val latch = rs(i).done & !io.maint.valid & !io.reset.asBool
      regWs(i).done := latch
      when(latch) {
        regWs(i).success       := rs(i).success
        regWs(i).physicalFault := rs(i).physicalFault
        regWs(i).guestFault    := rs(i).guestFault
        regWs(i).implicitRead  := ws(i).implicitRead
        regWs(i).owner         := ws(i).owner
        regWs(i).gpa           := ws(i).gpa
        regWs(i).entry         :<= rs(i).entry
        regWs(i).wasNested     := ws(i).guest & (ws(i).access.mode =/= 0.B(4))
      }
    val walked = (regWs(0).done & regWs(0).success).?(regWs(0).entry, regWs(1).entry)

    val useL2 = hasL2(p)
    val l2Res: L2Result =
      if !useL2 then
        val noHit = Seq.fill(3)(Lookup(false.B, zeroEntry(p)))
        val fs = ports.zipWithIndex.map { (x, i) => serve(p, io, x, i, regWs, noHit(i)) }
        val rL2 = fs.map[Flag](_.valid).reduce(_ | _)
        L2Result(noHit, fs, rL2, false.B, false.B, false.B, false.B, 0.U(2),
          false.B, 0.U(2), false.B, false.B, 0.U(2))
      else
        require(p.l2TlbEntries >= 8 && (p.l2TlbEntries & (p.l2TlbEntries - 1)) == 0,
          "l2TlbEntries must be 0 or a power of two >= 8")
        val l2Sets = p.l2TlbEntries / 4
        val l2SetBits = Integer.numberOfTrailingZeros(l2Sets)
        val l2EntryBits = l2EntryWidth(p, l2SetBits)
        val l2SuperEntries = if p.l2TlbEntries >= 64 then 8 else 2

        val l2Valid = (0 until 4).map(_ => Reg(Vec(l2Sets, Bool())))
        val l2Plru  = Reg(Vec(l2Sets, UInt(3)))
        val l2Super = bank(p, l2SuperEntries)

        // L2A captures raw SRAM read outputs before tag/ASID/VMID comparison.
        val l2PipeValid  = RegInit(false.B)
        val l2PipePort   = RegInit(0.U(2))
        val l2PipeSet    = RegInit(0.U(l2SetBits))
        val l2PipeAccess = Reg(new MmuAccess)
        // L2B compares registered SRAM outputs against the access context and selects the matching way.
        val l2CmpValid    = RegInit(false.B)
        val l2CmpPort     = RegInit(0.U(2))
        val l2CmpSet      = RegInit(0.U(l2SetBits))
        val l2CmpAccess   = Reg(new MmuAccess)
        val l2CmpWayValid = Seq.fill(4)(RegInit(false.B))
        val l2CmpRaw      = Seq.fill(4)(Reg(UInt(l2EntryBits)))
        // The hit result is registered, so ports are served one cycle after the compare.
        val l2RespValid  = RegInit(false.B)
        val l2RespPort   = RegInit(0.U(2))
        val l2RespEntry  = Reg(newEntry(p))
        val l2WrBufValid = RegInit(false.B)
        val l2WrBufSet   = Reg(UInt(l2SetBits))
        val l2WrBufData  = Reg(UInt(l2EntryBits))

        val l2ReadEn    = Wire(Bool())
        val l2ReadSet   = Wire(UInt(l2SetBits))
        val l2WriteEn   = Wire(Bool())
        val l2WriteSet  = Wire(UInt(l2SetBits))
        val l2WriteWay  = Wire(UInt(2))
        val l2WriteData = Wire(UInt(l2EntryBits))

        val l2Raw = (0 until 4).map { w =>
          StorageArray(
            s"l2Tlb_w$w", l2Sets, l2EntryBits,
            l2ReadSet, l2WriteSet, l2WriteData,
            l2WriteEn & (l2WriteWay === w.U(2)), l2ReadEn, io.clock
          )
        }

        // L2A -> L2B capture: register the 4 SRAM way outputs directly into local flops.
        val pipeKill = (l2PipePort === 0.U(2)).?(ports(0).kill,
          (l2PipePort === 1.U(2)).?(ports(1).kill, ports(2).kill))
        val l2PipeLive = l2PipeValid & !pipeKill & !io.maint.valid & !io.reset.asBool
        l2CmpValid := l2PipeLive
        when(l2PipeLive) {
          l2CmpPort   := l2PipePort
          l2CmpSet    := l2PipeSet
          l2CmpAccess :<= l2PipeAccess
          for w <- 0 until 4 do
            l2CmpWayValid(w) := l2Valid(w)(l2PipeSet)
            l2CmpRaw(w)      := l2Raw(w)
        }

        // L2B compare cycle: pure-FF 4-way compare in parallel with the superpage buffer.
        val cmpKill = (l2CmpPort === 0.U(2)).?(ports(0).kill,
          (l2CmpPort === 1.U(2)).?(ports(1).kill, ports(2).kill))
        val wayMatches = (0 until 4).map { w =>
          val e = unpackL2(p, l2SetBits, l2CmpRaw(w).asBits, l2CmpSet)
          (l2CmpWayValid(w) & entryMatches(p, e, l2CmpAccess), e)
        }
        val sramMatch = wayMatches.map[Flag](_._1).reduce(_ | _)
        val l2HitWay = wayMatches(0)._1.?(0.U(2),
          wayMatches(1)._1.?(1.U(2),
            wayMatches(2)._1.?(2.U(2), 3.U(2))))
        val sramEntry = wayMatches(0)._1.?(wayMatches(0)._2,
          wayMatches(1)._1.?(wayMatches(1)._2,
            wayMatches(2)._1.?(wayMatches(2)._2, wayMatches(3)._2)))
        val superRes = lookup(p, l2Super, l2CmpAccess)
        val l2SramHit = l2CmpValid & !cmpKill & sramMatch
        val l2AnyHit = l2CmpValid & !cmpKill & (sramMatch | superRes.hit)
        val l2HitEntry = sramMatch.?(sramEntry, superRes.entry)
        // Register the compare result; refills read only local flops on the following cycle.
        l2RespValid := l2AnyHit & !io.maint.valid & !io.reset.asBool
        when(l2AnyHit) {
          l2RespPort := l2CmpPort
          l2RespEntry :<= l2HitEntry
        }
        val respKill = (l2RespPort === 0.U(2)).?(ports(0).kill,
          (l2RespPort === 1.U(2)).?(ports(1).kill, ports(2).kill))
        val sec = (0 until 3).map(i => Lookup(l2RespValid & !respKill & (l2RespPort === i.U(2)), l2RespEntry))

        val fs = ports.zipWithIndex.map { (x, i) => serve(p, io, x, i, regWs, sec(i)) }
        // Only one walker can receive a leaf in a cycle. L2 hits fill only the local banks.
        val rL2 = fs.zip(sec).map[Flag] { (f, r) => f.valid & !r.hit }.reduce(_ | _)

        // Register 4 KiB L2 SRAM writes so SRAM address/enables come only from local FFs.
        val refillIs4k = (walked.effSize === 0.U(3)) &
          ((walked.mode === 0.B(2)) | (walked.vaSize === 0.U(3)))
        val l2SuperEn = rL2 & !refillIs4k
        l2WrBufValid := rL2 & refillIs4k
        // The walk completion is registered, so the refill payload is captured with the latch pulse.
        when((regWs(0).done & regWs(0).success) | (regWs(1).done & regWs(1).success)) {
          l2WrBufSet  := slice(walked.vpn, l2SetBits - 1, 0).asUInt
          l2WrBufData := packL2(p, l2SetBits, walked)
        }
        l2WriteEn   := l2WrBufValid & !io.maint.valid & !io.reset.asBool
        l2WriteSet  := l2WrBufSet
        l2WriteData := l2WrBufData
        val wTree = l2Plru(l2WriteSet).asBits
        l2WriteWay := (wTree.bit(2).asBits ## (wTree.bit(2).?(wTree.bit(1), wTree.bit(0))).asBits).asUInt
        for w <- (0 until 4).reverse do
          when(!l2Valid(w)(l2WriteSet)) { l2WriteWay := w.U(2) }

        // Arbitrate the single L2 SRAM read port across requesters; buffered writes take strict priority.
        val l2Turn = RegInit(0.U(2))
        val l2Ready = ports.map[Flag](_.needL2)
        val l2ReadPort = (l2Turn === 0.U(2)).?(pick3(l2Ready, 0),
          (l2Turn === 1.U(2)).?(pick3(l2Ready, 1), pick3(l2Ready, 2)))
        val anyNeedL2 = l2Ready.reduce(_ | _)
        l2ReadEn := anyNeedL2 & !l2WrBufValid & !io.maint.valid & !io.reset.asBool
        val l2ReadAccess = (l2ReadPort === 0.U(2)).?(ports(0).saved,
          (l2ReadPort === 1.U(2)).?(ports(1).saved, ports(2).saved))
        val l2ReadVa = l2ReadAccess.va
        l2ReadSet := slice(l2ReadVa, 12 + l2SetBits - 1, 12).asUInt
        val l2ReadKilled = (l2ReadPort === 0.U(2)).?(ports(0).kill,
          (l2ReadPort === 1.U(2)).?(ports(1).kill, ports(2).kill))

        l2PipeValid := l2ReadEn & !l2ReadKilled
        when(l2ReadEn) {
          l2PipePort   := l2ReadPort
          l2PipeSet    := l2ReadSet
          l2PipeAccess :<= l2ReadAccess
        }
        for (x, i) <- ports.zipWithIndex do
          when(l2ReadEn & (l2ReadPort === i.U(2))) {
            x.needL2 := false.B
            l2Turn   := ((i + 1) % 3).U(2)
          }
          when(l2CmpValid & (l2CmpPort === i.U(2)) & !x.kill & !l2AnyHit) {
            x.needWalk := true.B
          }

        val l2BulkInv = io.maint.valid & (io.maint.isGuest | !io.maint.hasVaddr)
        val l2SetInv  = io.maint.valid & !io.maint.isGuest & io.maint.hasVaddr
        val l2InvSet  = slice(io.maint.vaddr.asBits, 12 + l2SetBits - 1, 12).asUInt
        when(io.reset.asBool | l2BulkInv) {
          for s <- 0 until l2Sets do
            l2Plru(s) := 0.U(3)
            for w <- 0 until 4 do l2Valid(w)(s) := false.B
        }.otherwise {
          when(l2SetInv) {
            for w <- 0 until 4 do l2Valid(w)(l2InvSet) := false.B
          }
          when(l2SramHit) {
            l2Plru(l2CmpSet) := plruNext(l2Plru(l2CmpSet).asBits, l2HitWay)
          }
          when(l2WriteEn) {
            for w <- 0 until 4 do
              when(l2WriteWay === w.U(2)) { l2Valid(w)(l2WriteSet) := true.B }
            l2Plru(l2WriteSet) := plruNext(l2Plru(l2WriteSet).asBits, l2WriteWay)
          }
        }
        update(p, io, l2Super, Seq(Fill(l2SuperEn, walked, false.B)))
        L2Result(sec, fs, rL2, l2WrBufValid, l2ReadEn, l2WriteEn, l2PipeValid, l2PipePort,
          l2CmpValid, l2CmpPort, l2SramHit, l2RespValid, l2RespPort)

    // Arbitrate misses that cleared L2 (or bypassed it) onto the two page-table walkers.
    val turn = RegInit(0.U(2))
    val walkReady = ports.map[Flag](x => x.needWalk & !x.kill)
    val owner = (turn === 0.U(2)).?(pick3(walkReady, 0),
      (turn === 1.U(2)).?(pick3(walkReady, 1), pick3(walkReady, 2)))
    val selected = (owner === 0.U(2)).?(ports(0).saved,
      (owner === 1.U(2)).?(ports(1).saved, ports(2).saved))
    val available = ws.map(w => !w.active & !w.waiting)
    val walkValid = walkReady.reduce(_ | _)
    val start = walkValid & (available(0) | available(1))
    when(start & available(0)) { launch(ws(0), owner, selected) }
    when(start & !available(0)) { launch(ws(1), owner, selected) }
    for (x, i) <- ports.zipWithIndex do
      when(start & (owner === i.U(2))) {
        x.needWalk := false.B
        turn := ((i + 1) % 3).U(2)
      }

    val d = Dispatch(
      l2Res.second, start, ptwArb.launch, ptwArb.launchOne,
      l2Res.l2ReadEn, l2Res.l2WriteEn, l2Res.l2PipeValid, l2Res.l2PipePort,
      l2Res.l2CmpValid, l2Res.l2CmpPort, l2Res.l2SramHit,
      l2Res.l2RespValid, l2Res.l2RespPort
    )
    update(p, io, itlb, l2Res.fills.take(1))
    update(p, io, dtlb, l2Res.fills.drop(1))
    io.busy := ports.map[Flag](_.pending).reduce(_ | _) | ws(0).waiting | ws(1).waiting |
      l2Res.l2WrPending | l2Res.l2CmpValid | l2Res.l2RespValid | regWs(0).done | regWs(1).done

    if p.enableFormalLayers then
      formal(p, io, ports, ws, rs, regWs, d, l2Res.fills, l2Res.refillL2)

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3MmuIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)
    val itlb = bank(parameter, parameter.l1ITlbEntries)
    val dtlb = bank(parameter, parameter.l1DTlbEntries)
    val ports = Seq(
      port(parameter, io, io.instReq, io.instResp, true, itlb),
      port(parameter, io, io.mem0Req, io.mem0Resp, false, dtlb),
      port(parameter, io, io.mem1Req, io.mem1Resp, false, dtlb)
    )
    controller(parameter, io, ports, itlb, dtlb)

  private def formal(p: DitDahA3Parameter, io: IO, ports: Seq[Port], ws: Seq[Walker],
                     rs: Seq[WalkResult], regWs: Seq[RegWalk], d: Dispatch, fills: Seq[Fill],
                     refillL2: Flag)(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope, DitDahA3UnitLayers
  ): Unit =
    import DitDahA3Formal.{assertActive, assumeActive, coverActive}
    val useL2 = hasL2(p)

    DitDahA3Formal.assume(p):
      assumeActive(io.csr.privilege =/= 2.U(2), "mmu_fetch_privilege")
      assumeActive(io.csr.dataPrivilege =/= 2.U(2), "mmu_data_privilege")
      assumeActive(!io.instReq.valid | (!io.instReq.isAtomic & !io.instReq.isWrite & !io.instReq.isHypMem & !io.instReq.isHlvx & !io.instReq.isCboMgmt), "mmu_fetch_read_only")
      assumeActive(!io.mem0Req.valid | !io.mem0Req.isHlvx | (io.mem0Req.isHypMem & !io.mem0Req.isWrite & !io.mem0Req.isAtomic & !io.mem0Req.isCboMgmt), "mmu_mem0_hlvx_read_only")
      assumeActive(!io.mem1Req.valid | !io.mem1Req.isHlvx | (io.mem1Req.isHypMem & !io.mem1Req.isWrite & !io.mem1Req.isAtomic & !io.mem1Req.isCboMgmt), "mmu_mem1_hlvx_read_only")

    DitDahA3Formal.safety(p):
      for (x, i) <- ports.zipWithIndex do
        val r = x.resp
        val fast = x.accept & x.bare
        val owners = ws.map(w => w.active & (w.owner === i.U(2)))
        val inWalkResp = (regWs(0).done & (regWs(0).owner === i.U(2))) |
          (regWs(1).done & (regWs(1).owner === i.U(2)))
        val inFlight = owners(0) | owners(1) | inWalkResp
        val inPipe = if useL2 then d.l2PipeValid & (d.l2PipePort === i.U(2)) else false.B
        val inCmp  = if useL2 then d.l2CmpValid & (d.l2CmpPort === i.U(2)) else false.B
        val inResp = if useL2 then d.l2RespValid & (d.l2RespPort === i.U(2)) else false.B
        val queued = if useL2 then x.needL2 | inPipe | inCmp | inResp | x.needWalk else x.needWalk
        assertActive(!d.second(i).hit | r.done, s"mmu_l2_completion_$i")
        // Refill may proceed when the translation itself is valid but only the final physical
        // PMP check fails; that access still faults with an access-fault cause.
        assertActive(!fills(i).valid | (r.done & (!r.fault | fills(i).pmpOnlyFault) & !x.kill),
          s"mmu_valid_refill_$i")
        assertActive(!(r.hit & r.done), s"mmu_unique_result_$i")
        assertActive(!x.kill | !(r.hit | r.done | r.fault), s"mmu_kill_$i")
        assertActive(!r.fault | r.hit | r.done, s"mmu_precise_fault_$i")
        val original = x.pending.?(x.saved.va, x.req.vaddr.asBits)
        assertActive(!(r.hit | r.done) | r.fault | (r.paddr.asBits.bits(11, 0) === original.bits(11, 0)),
          s"mmu_page_offset_$i")
        assertActive(!fast | (r.hit & (r.pbmt === 0.U(2)) &
          (r.paddr.asBits === x.now.va.bits(p.physicalAddressBits - 1, 0))), s"mmu_bare_$i")
        assertActive(x.pending === (queued | inFlight), s"mmu_pending_$i")
        assertActive(!queued | !inFlight, s"mmu_queued_$i")
        assertActive(!inWalkResp | !(owners(0) | owners(1)), s"mmu_walk_resp_$i")
        if useL2 then
          assertActive(!(x.needL2 & inPipe), s"mmu_l2_state_read_$i")
          assertActive(!(x.needL2 & inCmp), s"mmu_l2_state_cmp_read_$i")
          assertActive(!(inPipe & inCmp), s"mmu_l2_state_cmp_pipe_$i")
          assertActive(!(x.needL2 & x.needWalk), s"mmu_l2_state_wait_$i")
          assertActive(!(inPipe & x.needWalk), s"mmu_l2_state_pipe_$i")
          assertActive(!(inCmp & x.needWalk), s"mmu_l2_state_cmp_wait_$i")
          assertActive(!(x.needL2 & inResp), s"mmu_l2_state_resp_read_$i")
          assertActive(!(inPipe & inResp), s"mmu_l2_state_resp_pipe_$i")
          assertActive(!(inCmp & inResp), s"mmu_l2_state_resp_cmp_$i")
          assertActive(!(inResp & x.needWalk), s"mmu_l2_state_resp_wait_$i")
      for (w, i) <- ws.zipWithIndex do
        val tag = i.U(1)
        val issued = io.ptwReq.valid & (io.ptwReq.bits.walkerId === tag)
        val launched = d.ptwLaunch & (if i == 1 then d.ptwLaunchOne else !d.ptwLaunchOne)
        val returned = io.ptwResp.valid & io.ptwResp.ready & (io.ptwResp.bits.walkerId === tag)
        val pteB = io.ptwResp.bits.rdata.asBits
        val wKill = io.maint.valid | (0 until 3).map(j => (w.owner === j.U(2)) & ports(j).kill).reduce(_ | _)
        val impExecOnlyMxr = w.active & !wKill & w.waiting & !issued & returned & !io.ptwResp.bits.busError &
          w.guest & w.implicitRead & w.access.hsMxr & pteB.bit(0) & !pteB.bit(1) & !pteB.bit(2) & pteB.bit(3)
        assertActive(!impExecOnlyMxr | (rs(i).done & rs(i).guestFault & !rs(i).success), s"mmu_implicit_guest_ignores_mxr_$i")
        assertActive(!w.active | (w.owner <= 2.U(2)), s"mmu_owner_$i")
        assertActive(!w.active | (w.address.bits(2, 0) === 0.B(3)), s"mmu_aligned_$i")
        assertActive(!(w.active & w.implicitRead) | (w.guest & (w.gpa.bits(2, 0) === 0.B(3))),
          s"mmu_saved_pte_aligned_$i")
        assertActive(!launched | (w.active & !w.waiting & rs(i).issue), s"mmu_issue_$i")
        assertActive(!issued | w.waiting, s"mmu_ptw_buf_waiting_$i")
        assertActive(!returned | (w.waiting & !issued), s"mmu_response_$i")
        assertActive(!rs(i).success | (returned & !io.ptwResp.bits.busError &
          io.ptwResp.bits.rdata.asBits.bit(6)), s"mmu_leaf_accessed_$i")
        assertActive(!(rs(i).success & w.access.store & !w.access.cboMgmt) | io.ptwResp.bits.rdata.asBits.bit(7),
          s"mmu_leaf_dirty_$i")
      val prevPtwValid = RegInit(false.B)
      val prevPtwReady = RegInit(false.B)
      val prevPtwPaddr = RegInit(0.U(p.physicalAddressBits))
      val prevPtwId    = RegInit(0.U(1))
      prevPtwValid := io.ptwReq.valid
      prevPtwReady := io.ptwReq.ready
      prevPtwPaddr := io.ptwReq.bits.paddr
      prevPtwId    := io.ptwReq.bits.walkerId
      val ptwStalled = prevPtwValid & !prevPtwReady
      assertActive(
        !ptwStalled | (io.ptwReq.valid & (io.ptwReq.bits.paddr === prevPtwPaddr) & (io.ptwReq.bits.walkerId === prevPtwId)),
        "mmu_ptw_req_stable"
      )
      assertActive(!ws(0).active | !ws(1).active | (ws(0).owner =/= ws(1).owner), "mmu_distinct_owners")
      assertActive(!refillL2 | (regWs(0).done & regWs(0).success) |
        (regWs(1).done & regWs(1).success), "mmu_only_walks_fill_l2")
      assertActive(!io.maint.valid | !(d.ptwLaunch | refillL2 | d.start), "mmu_fence_blocks_refill")
      assertActive(!io.ptwReq.valid | (io.ptwReq.bits.paddr.asBits.bits(2, 0) === 0.B(3)), "mmu_pte_aligned")
      if useL2 then
        assertActive(!d.l2ReadEn | !d.l2WriteEn, "mmu_l2_sram_rw_mutex")
        assertActive(!io.maint.valid | !(d.l2ReadEn | d.l2WriteEn), "mmu_fence_blocks_l2_sram")
        assertActive(!d.l2PipeValid | (d.l2PipePort <= 2.U(2)), "mmu_l2_pipe_port")
        assertActive(!d.l2CmpValid | (d.l2CmpPort <= 2.U(2)), "mmu_l2_cmp_port")
        assertActive(!d.l2RespValid | (d.l2RespPort <= 2.U(2)), "mmu_l2_resp_port")
      io.pmp.foreach { s =>
        val off = (0 until p.pmpEntries).map(i => s.config.asBits.bits(8 * i + 4, 8 * i + 3) === 0.B(2))
        assertActive(!off.reduce(_ & _) | !d.ptwLaunch, "mmu_pte_requires_supervisor_pmp")
      }

    DitDahA3Formal.cover(p):
      coverActive(ports(1).bare & ports(2).bare & io.mem0Resp.hit & io.mem1Resp.hit &
        !io.mem0Resp.fault & !io.mem1Resp.fault, "mmu_dual_bypass")
      coverActive(ws(0).waiting & ws(1).waiting & ws(0).active & ws(1).active, "mmu_parallel_reads")
      coverActive(ws(0).waiting & !ws(0).active, "mmu_draining")
      coverActive(regWs(1).done & regWs(1).success & refillL2, "mmu_second_walk_refill")
      coverActive(rs(0).guestFault & ws(0).implicitRead, "mmu_implicit_guest_fault")
      if p.enableHypervisor then
        coverActive(regWs(0).done & regWs(0).success & regWs(0).wasNested & refillL2, "mmu_nested_refill")
      if useL2 then
        coverActive(d.second(1).hit & fills(1).valid, "mmu_second_level_refill")
        coverActive(fills(1).valid & fills(2).valid & refillL2, "mmu_concurrent_refills")
        coverActive(d.l2SramHit, "mmu_l2_sram_hit")
      if p.virtualAddressBits != 0 && p.l1DTlbEntries > 0 then
        coverActive(io.mem0Resp.hit & !ports(1).bare & io.mem1Resp.hit & !ports(2).bare, "mmu_dual_tlb")
