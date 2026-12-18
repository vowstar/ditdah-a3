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

class MmuReq extends Bundle:
  val valid    = Aligned(Bool())
  val vaddr    = Aligned(UInt(64))
  val size     = Aligned(UInt(3))
  val isWrite  = Aligned(Bool())
  val isFetch  = Aligned(Bool())
  val isAtomic = Aligned(Bool())
  val cancel   = Aligned(Bool())

class MmuResp(paBits: Int) extends Bundle:
  val hit   = Aligned(Bool())
  val done  = Aligned(Bool())
  val paddr = Aligned(UInt(paBits))
  val pbmt  = Aligned(UInt(2))
  val fault = Aligned(Bool())
  val cause = Aligned(UInt(6))
  val gaddr = Aligned(UInt(64))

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

// A combined translation spans the intersection of the two leaf ranges.
// Each mask holds the variable page-number bits of one leaf.
private class MmuEntry extends Bundle:
  val vpn       = Aligned(Bits(38))
  val gpn       = Aligned(Bits(38))
  val ppn       = Aligned(Bits(44))
  val vaMask    = Aligned(Bits(27))
  val gMask     = Aligned(Bits(27))
  val mode      = Aligned(Bits(4))
  val gMode     = Aligned(Bits(4))
  val guest     = Aligned(Bool())
  val asid      = Aligned(Bits(16))
  val vmid      = Aligned(Bits(14))
  val globalPage = Aligned(Bool())
  val flags     = Aligned(Bits(8))
  val gFlags    = Aligned(Bits(8))
  val pbmt      = Aligned(Bits(2))
  val pbmte     = Aligned(Bool())
  val gPbmte    = Aligned(Bool())

@generator
object DitDahA3Mmu
    extends Generator[DitDahA3Parameter, DitDahA3UnitLayers, DitDahA3MmuIO, DitDahA3UnitProbe]:
  override def moduleName(parameter: DitDahA3Parameter): String = "DitDahA3Mmu"

  private type Flag = Referable[Bool]
  private type Word = Referable[Bits]
  private type Num = Referable[UInt]
  private type Access = Referable[MmuAccess]
  private type Entry = Referable[MmuEntry]
  private type IO = Interface[DitDahA3MmuIO]

  private def lowMask(n: Int): BigInt = (BigInt(1) << n) - 1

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
    val priv = fetch.?(csr.privilege, csr.dataPrivilege)
    val enabled = (p.virtualAddressBits != 0).B & (priv =/= 3.U(2))
    val virt = fetch.?(csr.virtualMode, csr.dataVirtualMode)
    val guest = enabled & p.enableHypervisor.B & virt
    val satp = guest.?(csr.vsatp, csr.satp).asBits
    val hg = csr.hgatp.asBits
    val mode = enabled.?(satp.bits(63, 60), 0.B(4))
    val paged = mode =/= 0.B(4)
    val va = req.vaddr.asBits
    a.va := (if p.enableSsnpm && !inst then fetch.?(va, maskedAddress(va, csr.pmm, paged)) else va)
    a.size := req.size
    a.store := req.isWrite | req.isAtomic
    a.fetch := fetch
    a.atomic := req.isAtomic
    a.priv := priv
    a.sum := csr.sum
    a.mxr := csr.mxr | (guest & csr.hsMxr)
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
    val privilegeOk = g.?(user, (a.priv === 0.U(2)).?(user, !user | (a.sum & !a.fetch)))
    val load = f.bit(1) | (f.bit(3) & g.?(a.hsMxr, a.mxr))
    val store = f.bit(2) & f.bit(7)
    val explicit = a.fetch.?(f.bit(3) & !a.store, a.store.?(store, load))
    privilegeOk & f.bit(6) & implicitRead.?(load, explicit)

  private def cause(a: Access, accessFault: Flag, guestFault: Flag)(using
    Arena, Context, Block, InstanceContext
  ): Num =
    val physical = a.fetch.?(1.U(6), a.store.?(7.U(6), 5.U(6)))
    val page = a.fetch.?(12.U(6), a.store.?(15.U(6), 13.U(6)))
    val guest = a.fetch.?(20.U(6), a.store.?(23.U(6), 21.U(6)))
    accessFault.?(physical, guestFault.?(guest, page))

  private def matches(x: Word, y: Word, mask: Word)(using Arena, Context, Block, InstanceContext): Flag =
    ((x ^ y) & ~(0.B(11) ## mask)) === 0.B(38)

  private def invalidate(p: DitDahA3Parameter, io: IO, e: Entry)(using
    Arena, Context, Block, InstanceContext
  ): Flag =
    val m = io.maint
    // A guest's own SFENCE.VMA operates on the current VM's VS translations.
    val guestFence = p.enableHypervisor.B & io.csr.virtualMode & !m.isVs & !m.isGuest
    val vmid = (m.isVs | guestFence).?(io.csr.hgatp.asBits.bits(57, 44), m.vmid.asBits)
    val sameVm = e.vmid === (vmid & lowMask(p.vmidBits).B(14))
    val sameAs = e.asid === (m.asid.asBits & lowMask(p.asidBits).B(16))
    val domain = (m.isVs | guestFence).?(e.guest & sameVm, !e.guest)
    val byVa = !m.hasVaddr | matches(m.vaddr.asBits.bits(49, 12), e.vpn, e.vaMask)
    val byAs = !m.hasAsid | (!e.globalPage & sameAs)
    // For GVMA, vaddr is the architectural rs1 (GPA >> 2), hasAsid qualifies the VMID.
    val byGpa = !m.hasVaddr | matches(m.vaddr.asBits.bits(47, 10), e.gpn, e.gMask)
    val byVm = e.guest & (!m.hasAsid | sameVm)
    m.valid & m.isGuest.?(byVm & byGpa, domain & byVa & byAs)

  private case class Slot(valid: Reg[Bool], entry: Reg[MmuEntry])
  private case class Lookup(hit: Flag, entry: Entry)

  private def bank(size: Int)(using Arena, Context, Block, InstanceContext, ClockScope, ResetScope): Seq[Slot] =
    Seq.fill(size) {
      val valid = RegInit(false.B)
      val entry = Reg(new MmuEntry)
      Slot(valid, entry)
    }

  private def lookup(bank: Seq[Slot], a: Access)(using Arena, Context, Block, InstanceContext, ClockScope): Lookup =
    if bank.isEmpty then
      val empty = Reg(new MmuEntry)
      Lookup(false.B, empty)
    else
      val candidates = bank.map { slot =>
        val e = slot.entry
        val tag = (a.guest === e.guest) & (a.mode === e.mode) & (a.gMode === e.gMode) &
          (a.vmid === e.vmid) & (e.globalPage | (a.asid === e.asid)) &
          (a.pbmte === e.pbmte) & (a.gPbmte === e.gPbmte)
        val vpn = matches(a.va.bits(49, 12), e.vpn, e.vaMask & e.gMask)
        Lookup(slot.valid & tag & vpn, e)
      }
      // Balanced priority selection also handles overlapping translations coherently.
      def select(xs: Seq[Lookup]): Lookup =
        if xs.size == 1 then xs.head
        else
          val (left, right) = xs.splitAt(xs.size / 2)
          val l = select(left)
          val r = select(right)
          Lookup(l.hit | r.hit, l.hit.?(l.entry, r.entry))
      select(candidates)

  private case class Fill(valid: Flag, entry: Entry)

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
    vsMask: Reg[Bits], vsPbmt: Reg[Bits]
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
    val vsFlags = Reg(Bits(8))
    val vsMask = Reg(Bits(27))
    val vsPbmt = Reg(Bits(2))
    Walker(active, waiting, owner, saved, address, level, guest, implicitRead, gpa, vsLevel,
      globalPage, vsFlags, vsMask, vsPbmt)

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
    w.vsFlags := 0.B(8)
    w.vsMask := lowMask(27).B(27)
    w.vsPbmt := 0.B(2)
    beginPage(w, a, a.root, topLevel(a.mode))
    when(a.mode === 0.B(4)) { beginGuest(w, a, a.va, false.B) }

  private case class Pte(leaf: Flag, bad: Flag, ppn: Word, mask: Word, flags: Word, pbmt: Word)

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
    val misaligned = (ppn.bits(26, 0) & superMask) =/= 0.B(27)
    val napotOk = p.enableSvnapot.B & last & (ppn.bits(3, 0) === 8.B(4))
    val pbmtOk = (pbmt === 0.B(2)) | ((pbmt =/= 3.B(2)) & w.guest.?(a.gPbmte, a.pbmte))
    val reserved = !raw.bit(0) | (!raw.bit(1) & raw.bit(2)) | (raw.bits(60, 54) =/= 0.B(7))
    val badPointer = last | raw.bit(7) | raw.bit(6) | raw.bit(4) | n | (pbmt =/= 0.B(2))
    val badLeaf = misaligned | (n & !napotOk) | !pbmtOk | !permitted(a, flags, w.guest, w.implicitRead)
    Pte(leaf, reserved | leaf.?(badLeaf, badPointer), ppn, n.?(15.B(27), superMask), flags, pbmt)

  private def compose(ppn: Word, va: Word, mask: Word)(using Arena, Context, Block, InstanceContext): Word =
    val page = (ppn.bits(26, 0) & ~mask) | (va.bits(38, 12) & mask)
    0.B(8) ## ppn.bits(43, 27) ## page ## va.bits(11, 0)

  private def refill(w: Walker, pte: Pte, pa: Word)(using Arena, Context, Block, InstanceContext): Entry =
    val a = w.access
    val e = Wire(new MmuEntry)
    e.vpn := a.va.bits(49, 12)
    e.gpn := w.guest.?(w.gpa, pa).bits(49, 12)
    e.ppn := pa.bits(55, 12)
    e.vaMask := w.guest.?(w.vsMask, pte.mask)
    e.gMask := w.guest.?(pte.mask, lowMask(27).B(27))
    e.mode := a.mode
    e.gMode := a.gMode
    e.guest := a.guest
    e.asid := a.asid
    e.vmid := a.vmid
    e.globalPage := w.globalPage | (!w.guest & pte.flags.bit(5))
    e.flags := w.guest.?(w.vsFlags, pte.flags)
    e.gFlags := pte.flags
    e.pbmt := (w.guest & (w.vsPbmt =/= 0.B(2))).?(w.vsPbmt, pte.pbmt)
    e.pbmte := a.pbmte
    e.gPbmte := a.gPbmte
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
      w.vsFlags := pte.flags
      w.vsMask := pte.mask
      w.vsPbmt := pte.pbmt
      beginGuest(w, a, pa, false.B)
    }

  private def step(p: DitDahA3Parameter, io: IO, w: Walker, id: Int, kill: Flag)(using
    Arena, Context, Block, InstanceContext
  ): WalkResult =
    val live = w.active & !kill
    val read = live & !w.waiting
    val badGpa = w.guest & !validGpa(p, w.access.gMode, w.gpa)
    val allowed = DitDahA3Pmp.checkAllowed(p, io.pmp, w.address.asUInt, 3.U(3),
      false.B, false.B, false.B, 1.U(2))
    val issue = read & !badGpa & allowed
    val response = io.ptwResp.bits
    val returned = w.waiting & io.ptwResp.valid & (response.walkerId === id.U(1))
    when(returned) { w.waiting := false.B }
    val pte = decode(p, w, response.rdata.asBits)
    val pa = compose(pte.ppn, w.guest.?(w.gpa, w.access.va), pte.mask)
    val received = live & returned
    val validPte = received & !response.busError & !pte.bad
    val physicalFault = (read & !badGpa & !allowed) | (received & response.busError)
    val pageFault = (read & badGpa) | (received & !response.busError & pte.bad)
    val finalLeaf = pte.leaf & !w.implicitRead & (w.guest | (w.access.gMode === 0.B(4)))
    val success = validPte & finalLeaf
    val done = success | physicalFault | pageFault
    when(validPte & !finalLeaf) { advance(w, pte, pa) }
    when(kill | done) { w.active := false.B }
    WalkResult(issue, done, success, physicalFault, pageFault & w.guest, refill(w, pte, pa))

  private def arbitrate(p: DitDahA3Parameter, io: IO, ws: Seq[Walker], results: Seq[WalkResult])(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope
  ): Unit =
    val preferOne = RegInit(false.B)
    val one = results(1).issue & (!results(0).issue | preferOne)
    val valid = results(0).issue | results(1).issue
    val address = one.?(ws(1).address, ws(0).address)
    io.ptwReq.valid := valid
    io.ptwReq.bits.paddr := address.bits(p.physicalAddressBits - 1, 0).asUInt
    io.ptwReq.bits.walkerId := one.asBits.asUInt
    // Keep the selected request on a stall, rotate on transfer.
    when(valid) { preferOne := one ^ io.ptwReq.ready }
    when(valid & io.ptwReq.ready & !one) { ws(0).waiting := true.B }
    when(valid & io.ptwReq.ready & one) { ws(1).waiting := true.B }
    io.ptwResp.ready := (io.ptwResp.bits.walkerId === 1.U(1)).?(ws(1).waiting, ws(0).waiting)

  private case class Port(
    req: Referable[MmuReq], resp: Referable[MmuResp], now: Access, first: Lookup,
    pending: Reg[Bool], queued: Reg[Bool], saved: Reg[MmuAccess], kill: Flag,
    accept: Flag, bare: Flag, invalid: Flag
  )

  // Each port accepts one miss, even if both walker tags are occupied. The requester
  // may remove valid after acceptance or hold its request until hit or done.
  private def port(p: DitDahA3Parameter, io: IO, req: Referable[MmuReq], resp: Referable[MmuResp],
                   inst: Boolean, l1: Seq[Slot])(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope
  ): Port =
    val pending = RegInit(false.B)
    val queued = RegInit(false.B)
    val saved = Reg(new MmuAccess)
    val a = access(p, io.csr, req, inst)
    val first = lookup(l1, a)
    val kill = req.cancel | io.maint.valid | io.reset.asBool
    val accept = req.valid & !pending & !kill
    val bare = (a.mode === 0.B(4)) & (a.gMode === 0.B(4))
    val invalid = !canonical(p, a) |
      ((a.mode === 0.B(4)) & !bare & !validGpa(p, a.gMode, a.va))
    when(accept & !bare & !invalid & !first.hit) {
      saved :<= a
      pending := true.B
      queued := true.B
    }
    when(kill) {
      pending := false.B
      queued := false.B
    }
    Port(req, resp, a, first, pending, queued, saved, kill, accept, bare, invalid)

  private case class Dispatch(second: Seq[Lookup], start: Flag)

  private def dispatch(ports: Seq[Port], l2: Seq[Slot], ws: Seq[Walker])(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope
  ): Dispatch =
    // Each registered miss has a read port on the shared bank. Only misses at
    // both levels arbitrate for a walker, independently of returning leaf reads.
    val second = ports.map { x =>
      val result = lookup(l2, x.saved)
      Lookup(x.queued & !x.kill & result.hit, result.entry)
    }
    val turn = RegInit(0.U(2))
    val ready = ports.zip(second).map { (x, r) => x.queued & !x.kill & !r.hit }
    def pick(i: Int): Num =
      val j = (i + 1) % 3
      ready(i).?(i.U(2), ready(j).?(j.U(2), ((i + 2) % 3).U(2)))
    val owner = (turn === 0.U(2)).?(pick(0), (turn === 1.U(2)).?(pick(1), pick(2)))
    val selected = (owner === 0.U(2)).?(ports(0).saved, (owner === 1.U(2)).?(ports(1).saved, ports(2).saved))
    val available = ws.map(w => !w.active & !w.waiting)
    val valid = ready.reduce(_ | _)
    val start = valid & (available(0) | available(1))
    when(start & available(0)) { launch(ws(0), owner, selected) }
    when(start & !available(0)) { launch(ws(1), owner, selected) }
    for (x, i) <- ports.zipWithIndex do
      when(second(i).hit) { x.queued := false.B }
      when(start & (owner === i.U(2))) {
        x.queued := false.B
        turn := ((i + 1) % 3).U(2)
      }
    Dispatch(second, start)

  private def serve(p: DitDahA3Parameter, io: IO, x: Port, id: Int, ws: Seq[Walker],
                    rs: Seq[WalkResult], second: Lookup, walked: Entry)(using
    Arena, Context, Block, InstanceContext
  ): Fill =
    val out = x.resp
    val from = ws.indices.map(i => rs(i).done & (ws(i).owner === id.U(2)))
    val fill = second.hit.?(second.entry, walked)
    val complete = x.pending & !x.kill & (from(0) | from(1) | second.hit)
    when(complete) { x.pending := false.B }
    val walkAccess = (from(0) & rs(0).physicalFault) | (from(1) & rs(1).physicalFault)
    val walkGuest = (from(0) & rs(0).guestFault) | (from(1) & rs(1).guestFault)
    val walkFailed = (from(0) & !rs(0).success) | (from(1) & !rs(1).success)
    val hit = x.accept & !x.invalid & (x.bare | x.first.hit)
    val done = complete | (x.accept & x.invalid)
    val a = complete.?(x.saved, x.now)
    val e = complete.?(fill, x.first.entry)
    val bypass = !complete & x.bare
    val pa = bypass.?(a.va, compose(e.ppn, a.va, e.vaMask & e.gMask))
    val allowed = DitDahA3Pmp.checkAllowed(p, io.pmp, pa.asUInt, a.size, a.store, a.fetch, a.atomic,
      a.priv, allowFetch16 = true)
    val vsOk = (a.mode === 0.B(4)) | permitted(a, e.flags, false.B, false.B)
    val gOk = (a.gMode === 0.B(4)) | permitted(a, e.gFlags, true.B, false.B)
    val badAddress = !complete & x.invalid
    val cached = !bypass & !badAddress & !walkFailed
    val pageFault = badAddress | walkFailed | (cached & (!vsOk | !gOk))
    val guestFault = walkGuest | (badAddress & (a.mode === 0.B(4))) | (cached & vsOk & !gOk)
    val physicalFault = walkAccess | (!pageFault & !allowed)
    val fault = (hit | done) & (pageFault | physicalFault)
    val gpa = compose(0.B(6) ## e.gpn, a.va, e.vaMask)
    val failedGpa = from(0).?(ws(0).gpa, ws(1).gpa)
    val guestAddress = walkGuest.?(failedGpa, badAddress.?(a.va, gpa))
    out.hit := hit
    out.done := done
    out.paddr := pa.bits(p.physicalAddressBits - 1, 0).asUInt
    out.pbmt := bypass.?(0.B(2), e.pbmt).asUInt
    out.fault := fault
    out.cause := fault.?(cause(a, physicalFault, guestFault), 0.U(6))
    out.gaddr := (fault & guestFault).?(0.B(2) ## guestAddress.bits(63, 2), 0.B(64)).asUInt
    Fill(complete & !fault, fill)

  private def controller(p: DitDahA3Parameter, io: IO, ports: Seq[Port], itlb: Seq[Slot],
                         dtlb: Seq[Slot], l2: Seq[Slot])(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope, DitDahA3UnitLayers
  ): Unit =
    val ws = Seq.fill(2)(walker())
    val rs = ws.zipWithIndex.map { (w, i) =>
      val kill = (w.owner === 0.U(2)).?(ports(0).kill, (w.owner === 1.U(2)).?(ports(1).kill, ports(2).kill))
      step(p, io, w, i, kill)
    }
    arbitrate(p, io, ws, rs)
    val d = dispatch(ports, l2, ws)
    val walked = rs(0).success.?(rs(0).entry, rs(1).entry)
    val fills = ports.zipWithIndex.map { (x, i) => serve(p, io, x, i, ws, rs, d.second(i), walked) }
    // Only one walker can receive a leaf in a cycle. L2 hits fill only the local banks.
    val refillL2 = fills.zip(d.second).map { (f, r) => f.valid & !r.hit }.reduce(_ | _)
    update(p, io, itlb, fills.take(1))
    update(p, io, dtlb, fills.drop(1))
    update(p, io, l2, Seq(Fill(refillL2, walked)))
    io.busy := ports.map[Flag](_.pending).reduce(_ | _) | ws(0).waiting | ws(1).waiting

    if p.enableFormalLayers then formal(p, io, ports, ws, rs, d, fills, refillL2)

  def architecture(parameter: DitDahA3Parameter) =
    val io = summon[Interface[DitDahA3MmuIO]]
    given ClockScope = ClockScope.posedge(io.clock)
    given ResetScope = ResetScope.syncActiveHigh(io.reset)
    val itlb = bank(parameter.l1ITlbEntries)
    val dtlb = bank(parameter.l1DTlbEntries)
    val l2 = bank(parameter.l2TlbEntries)
    val ports = Seq(
      port(parameter, io, io.instReq, io.instResp, true, itlb),
      port(parameter, io, io.mem0Req, io.mem0Resp, false, dtlb),
      port(parameter, io, io.mem1Req, io.mem1Resp, false, dtlb)
    )
    controller(parameter, io, ports, itlb, dtlb, l2)

  private def formal(p: DitDahA3Parameter, io: IO, ports: Seq[Port], ws: Seq[Walker],
                     rs: Seq[WalkResult], d: Dispatch, fills: Seq[Fill], refillL2: Flag)(using
    Arena, Context, Block, InstanceContext, ClockScope, ResetScope, DitDahA3UnitLayers
  ): Unit =
    import DitDahA3Formal.{assertActive, assumeActive, coverActive}

    DitDahA3Formal.assume(p):
      assumeActive(io.csr.privilege =/= 2.U(2), "mmu_fetch_privilege")
      assumeActive(io.csr.dataPrivilege =/= 2.U(2), "mmu_data_privilege")
      assumeActive(!io.instReq.valid | (!io.instReq.isAtomic & !io.instReq.isWrite), "mmu_fetch_read_only")

    DitDahA3Formal.safety(p):
      for (x, i) <- ports.zipWithIndex do
        val r = x.resp
        val fast = x.accept & x.bare
        val owners = ws.map(w => w.active & (w.owner === i.U(2)))
        assertActive(!d.second(i).hit | r.done, s"mmu_l2_completion_$i")
        assertActive(!fills(i).valid | (r.done & !r.fault & !x.kill), s"mmu_valid_refill_$i")
        assertActive(!(r.hit & r.done), s"mmu_unique_result_$i")
        assertActive(!x.kill | !(r.hit | r.done | r.fault), s"mmu_kill_$i")
        assertActive(!r.fault | r.hit | r.done, s"mmu_precise_fault_$i")
        val original = x.pending.?(x.saved.va, x.req.vaddr.asBits)
        assertActive(!(r.hit | r.done) | r.fault | (r.paddr.asBits.bits(11, 0) === original.bits(11, 0)),
          s"mmu_page_offset_$i")
        assertActive(!fast | (r.hit & (r.pbmt === 0.U(2)) &
          (r.paddr.asBits === x.now.va.bits(p.physicalAddressBits - 1, 0))), s"mmu_bare_$i")
        assertActive(x.pending === (x.queued | owners(0) | owners(1)), s"mmu_pending_$i")
        assertActive(!x.queued | !(owners(0) | owners(1)), s"mmu_queued_$i")
      for (w, i) <- ws.zipWithIndex do
        val tag = i.U(1)
        val issued = io.ptwReq.valid & (io.ptwReq.bits.walkerId === tag)
        val returned = io.ptwResp.valid & io.ptwResp.ready & (io.ptwResp.bits.walkerId === tag)
        assertActive(!w.active | (w.owner <= 2.U(2)), s"mmu_owner_$i")
        assertActive(!w.active | (w.address.bits(2, 0) === 0.B(3)), s"mmu_aligned_$i")
        assertActive(!(w.active & w.implicitRead) | (w.guest & (w.gpa.bits(2, 0) === 0.B(3))),
          s"mmu_saved_pte_aligned_$i")
        assertActive(!issued | (w.active & !w.waiting & rs(i).issue), s"mmu_issue_$i")
        assertActive(!returned | w.waiting, s"mmu_response_$i")
        assertActive(!rs(i).success | (returned & !io.ptwResp.bits.busError &
          io.ptwResp.bits.rdata.asBits.bit(6)), s"mmu_leaf_accessed_$i")
        assertActive(!(rs(i).success & w.access.store) | io.ptwResp.bits.rdata.asBits.bit(7),
          s"mmu_leaf_dirty_$i")
      assertActive(!ws(0).active | !ws(1).active | (ws(0).owner =/= ws(1).owner), "mmu_distinct_owners")
      assertActive(!refillL2 | rs(0).success | rs(1).success, "mmu_only_walks_fill_l2")
      assertActive(!io.maint.valid | !(io.ptwReq.valid | refillL2 | d.start), "mmu_fence_blocks_refill")
      assertActive(!io.ptwReq.valid | (io.ptwReq.bits.paddr.asBits.bits(2, 0) === 0.B(3)), "mmu_pte_aligned")
      io.pmp.foreach { s =>
        val off = (0 until p.pmpEntries).map(i => s.config.asBits.bits(8 * i + 4, 8 * i + 3) === 0.B(2))
        assertActive(!off.reduce(_ & _) | !io.ptwReq.valid, "mmu_pte_requires_supervisor_pmp")
      }

    DitDahA3Formal.cover(p):
      coverActive(ports(1).bare & ports(2).bare & io.mem0Resp.hit & io.mem1Resp.hit &
        !io.mem0Resp.fault & !io.mem1Resp.fault, "mmu_dual_bypass")
      coverActive(ws(0).waiting & ws(1).waiting & ws(0).active & ws(1).active, "mmu_parallel_reads")
      coverActive(ws(0).waiting & !ws(0).active, "mmu_draining")
      coverActive(rs(1).success & refillL2, "mmu_second_walk_refill")
      coverActive(rs(0).guestFault & ws(0).implicitRead, "mmu_implicit_guest_fault")
      if p.enableHypervisor then
        coverActive(rs(0).success & ws(0).guest & (ws(0).access.mode =/= 0.B(4)) & refillL2, "mmu_nested_refill")
      if p.l2TlbEntries > 0 then
        coverActive(d.second(1).hit & fills(1).valid, "mmu_second_level_refill")
        coverActive(fills(1).valid & fills(2).valid & refillL2, "mmu_concurrent_refills")
      if p.l1DTlbEntries > 0 then
        coverActive(io.mem0Resp.hit & !ports(1).bare & io.mem1Resp.hit & !ports(2).bare, "mmu_dual_tlb")

