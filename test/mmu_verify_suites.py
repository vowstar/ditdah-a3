#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""Comprehensive Sv39/Sv48/Sv48x4/Svnapot/Svpbmt/Ssnpm/Svinval & OoO MMU test builders."""

from __future__ import annotations

import struct
import sys
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(REPO_ROOT / "test"))

import mmu_sv48_helpers as mmu
import priv_pmp_helpers as pp
import rv64i_model as rv

BASE_ADDR = 0x80000000
HALT_ADDR = BASE_ADDR + 4
MEM_SIZE = 1048576

CSR_SSTATUS = 0x100
CSR_STVEC = 0x105
CSR_SENVCFG = 0x10A
CSR_SEPC = 0x141
CSR_SCAUSE = 0x142
CSR_STVAL = 0x143
CSR_SATP = 0x180
CSR_VSSTATUS = 0x200
CSR_VSTVEC = 0x205
CSR_VSEPC = 0x241
CSR_VSCAUSE = 0x242
CSR_VSTVAL = 0x243
CSR_VSATP = 0x280
CSR_MSTATUS = 0x300
CSR_MEDELEG = 0x302
CSR_MTVEC = 0x305
CSR_MENVCFG = 0x30A
CSR_MEPC = 0x341
CSR_MCAUSE = 0x342
CSR_MTVAL = 0x343
CSR_MTVAL2 = 0x34B
CSR_HSTATUS = 0x600
CSR_HEDELEG = 0x602
CSR_HENVCFG = 0x60A
CSR_HTVAL = 0x643
CSR_HGATP = 0x680


def sfence_vma(rs1: int = 0, rs2: int = 0) -> int:
    return (0x09 << 25) | (rs2 << 20) | (rs1 << 15) | (0 << 12) | 0x73


def sinval_vma(rs1: int = 0, rs2: int = 0) -> int:
    return (0x0B << 25) | (rs2 << 20) | (rs1 << 15) | (0 << 12) | 0x73


def sfence_w_inval() -> int:
    return 0x18000073


def sfence_inval_ir() -> int:
    return 0x18100073


def hfence_vvma(rs1: int = 0, rs2: int = 0) -> int:
    return (0x11 << 25) | (rs2 << 20) | (rs1 << 15) | (0 << 12) | 0x73


def hinval_vvma(rs1: int = 0, rs2: int = 0) -> int:
    return (0x13 << 25) | (rs2 << 20) | (rs1 << 15) | (0 << 12) | 0x73


def hfence_gvma(rs1: int = 0, rs2: int = 0) -> int:
    return (0x31 << 25) | (rs2 << 20) | (rs1 << 15) | (0 << 12) | 0x73


def hinval_gvma(rs1: int = 0, rs2: int = 0) -> int:
    return (0x33 << 25) | (rs2 << 20) | (rs1 << 15) | (0 << 12) | 0x73


def lr_d(rd: int, rs1: int) -> int:
    return (0x02 << 27) | (0 << 20) | (rs1 << 15) | (3 << 12) | (rd << 7) | 0x2F


def sc_d(rd: int, rs2: int, rs1: int) -> int:
    return (0x03 << 27) | (rs2 << 20) | (rs1 << 15) | (3 << 12) | (rd << 7) | 0x2F


def amoadd_d(rd: int, rs2: int, rs1: int) -> int:
    return (0x00 << 27) | (rs2 << 20) | (rs1 << 15) | (3 << 12) | (rd << 7) | 0x2F


def mul_r(rd: int, rs1: int, rs2: int) -> int:
    return (0x01 << 25) | (rs2 << 20) | (rs1 << 15) | (0 << 12) | (rd << 7) | 0x33


def div_r(rd: int, rs1: int, rs2: int) -> int:
    return (0x01 << 25) | (rs2 << 20) | (rs1 << 15) | (4 << 12) | (rd << 7) | 0x33


def load_const64(rd: int, val: int) -> list[int]:
    """Emit a deterministic 64-bit constant load using LUI/ADDI/SLLI/ORI."""
    val &= (1 << 64) - 1
    out: list[int] = []
    hi = (val >> 32) & 0xFFFFFFFF
    lo = val & 0xFFFFFFFF
    if val < 0x800:
        return [rv.ADDI(rd, 0, val)]
    if hi == 0 and (lo & 0x80000000) == 0:
        upper = (lo + 0x800) >> 12
        lower = lo - (upper << 12)
        if upper:
            out.append(rv.LUI(rd, (upper & 0xFFFFF) << 12))
            if lower:
                out.append(rv.ADDI(rd, rd, lower))
        else:
            out.append(rv.ADDI(rd, 0, lower))
        return out
    # Build 64-bit value 11 bits at a time from MSB to LSB (zero-extended, exact).
    out.append(rv.ADDI(rd, 0, (val >> 55) & 0x1FF))
    for shift in (44, 33, 22, 11, 0):
        out.append(rv.SLLI(rd, rd, 11))
        chunk = (val >> shift) & 0x7FF
        if chunk:
            out.append(rv.ORI(rd, rd, chunk))
    return out


class ImageBuilder:
    """Flat physical memory image at BASE_ADDR with code & page-table placement."""

    def __init__(self, size: int = MEM_SIZE) -> None:
        self.buf = bytearray(size)

    def write_bytes(self, pa: int, data: bytes) -> None:
        off = pa - BASE_ADDR
        assert 0 <= off and off + len(data) <= len(self.buf), f"PA {pa:#x} out of range"
        self.buf[off : off + len(data)] = data

    def write_words(self, pa: int, words: list[int]) -> int:
        data = b"".join(struct.pack("<I", w & 0xFFFFFFFF) for w in words)
        self.write_bytes(pa, data)
        return pa + len(data)

    def write_u64(self, pa: int, val: int) -> None:
        self.write_bytes(pa, struct.pack("<Q", val & mmu.MASK64))

    def load_physmem(self, pm: mmu.PhysMem) -> None:
        for pa, val in pm.nonzero_words():
            self.write_u64(pa, val)


def _m_prologue_and_pmp() -> list[int]:
    """Clear Spike bootrom regs and configure full-RAM PMP0 NAPOT RWX + menvcfg.PBMTE."""
    insns = [
        rv.ADDI(5, 0, 0),
        rv.ADDI(10, 0, 0),
        rv.ADDI(11, 0, 0),
    ]
    # PMP0 NAPOT covering all 48-bit physical space (pmpaddr0 = all 1s >> 1, pmpcfg0 = 0x1f).
    insns += load_const64(5, (1 << 46) - 1)
    insns.append(pp.csrrw(0, pp.CSR_PMPADDR0, 5))
    insns.append(rv.ADDI(5, 0, 0x1F))
    insns.append(pp.csrrw(0, pp.CSR_PMPCFG0, 5))
    # Enable menvcfg.PBMTE (bit 62) so Svpbmt NC/IO leaves are legal in S/VS modes.
    insns += load_const64(5, 1 << 62)
    insns.append(pp.csrrw(0, CSR_MENVCFG, 5))
    return insns


def build_sv48_sv39_asid_suite() -> bytes:
    """Sv48 + Sv39 + 64K Svnapot + Svpbmt + ASID + Svinval + SUM/MXR + LR/SC + demand-paging L1D."""
    img = ImageBuilder()
    pm = mmu.PhysMem()
    alloc = mmu.FrameAllocator(BASE_ADDR + 0x40000, BASE_ADDR + 0xB0000)

    # Physical data frames.
    pa_asid1 = BASE_ADDR + 0x20000
    pa_asid2 = BASE_ADDR + 0x21000
    pa_user = BASE_ADDR + 0x22000
    pa_xonly = BASE_ADDR + 0x23000
    pa_ro = BASE_ADDR + 0x24000
    pa_nc = BASE_ADDR + 0x25000
    pa_demand = BASE_ADDR + 0x26000
    pa_straddle_lo = BASE_ADDR + 0x27000
    pa_straddle_hi = BASE_ADDR + 0x29000  # Deliberately non-contiguous physical frame!
    pa_napot = BASE_ADDR + 0x10000        # 64 KiB aligned!

    img.write_u64(pa_asid1, 0x1111_2222_3333_4444)
    img.write_u64(pa_asid2, 0xAAAA_BBBB_CCCC_DDDD)
    img.write_u64(pa_user, 0x5555_6666_7777_8888)
    img.write_u64(pa_xonly, 0x0000_0000_1357_2468)
    img.write_u64(pa_ro, 0xCAFE_BABE_1234_5678)
    img.write_u64(pa_nc, 0x0F0E_0D0C_0B0A_0908)
    img.write_u64(pa_demand, 0xDEAD_BEEF_9988_7766)
    img.write_u64(pa_napot + 0x9120, 0xFACE_FEED_0000_BEEF)

    # Discontiguous cross-4KiB-page 32-bit instruction straddle:
    # At VA_STRADDLE + 0xFFE: 32-bit `addi s5, s5, 0x55` (low half at pa_straddle_lo+0xFFE,
    # high half at pa_straddle_hi+0x000), followed at +0x002 by `jalr zero, ra, 0` (ret)!
    straddle_insn = rv.ADDI(21, 21, 0x55)  # s5 += 0x55
    ret_insn = rv.JALR(0, 1, 0)
    img.write_bytes(pa_straddle_lo + 0xFFE, struct.pack("<H", straddle_insn & 0xFFFF))
    img.write_bytes(pa_straddle_hi + 0x000, struct.pack("<H", (straddle_insn >> 16) & 0xFFFF))
    img.write_bytes(pa_straddle_hi + 0x002, struct.pack("<I", ret_insn))

    # High canonical Sv48 VAs!
    va_asid = 0xFFFF_C000_0001_0000
    va_user = 0xFFFF_C000_0001_1000
    va_xonly = 0xFFFF_C000_0001_2000
    va_ro = 0xFFFF_C000_0001_3000
    va_nc = 0xFFFF_C000_0001_4000
    va_demand = 0xFFFF_C000_0001_5000
    va_napot = 0xFFFF_C000_0002_0000
    va_straddle_lo = 0xFFFF_C000_0003_0000
    va_straddle_hi = 0xFFFF_C000_0003_1000

    # Build Sv48 ASID=1 table.
    pt1 = mmu.PageTableBuilder(pm, mmu.SV48, alloc)
    # Identity map first 64 KiB of code/tables with Global flag so S-mode code stays live.
    pt1.map_range(BASE_ADDR, BASE_ADDR, 0x10000, mmu.PAGE_4K, "RWXGAD")
    # Identity map page-table RAM so S-mode can write a demand-paging PTE into writeback L1D!
    pt1.map_range(BASE_ADDR + 0x40000, BASE_ADDR + 0x40000, 0x30000, mmu.PAGE_4K, "RWGAD")
    pt1.map(va_asid, pa_asid1, mmu.PAGE_4K, "RWAD")
    pt1.map(va_user, pa_user, mmu.PAGE_4K, "RWUAD")
    pt1.map(va_xonly, pa_xonly, mmu.PAGE_4K, "XAD")
    pt1.map(va_ro, pa_ro, mmu.PAGE_4K, "RAD")
    pt1.map(va_nc, pa_nc, mmu.PAGE_4K, "RWAD", pbmt=mmu.PBMT_NC)
    pt1.map(va_napot, pa_napot, mmu.PAGE_64K, "RWAD")
    pt1.map(va_straddle_lo, pa_straddle_lo, mmu.PAGE_4K, "RXAD")
    pt1.map(va_straddle_hi, pa_straddle_hi, mmu.PAGE_4K, "RXAD")
    # Reserve an INVALID leaf slot for va_demand so S-mode can populate it dynamically!
    pt1.map(va_demand, pa_demand, mmu.PAGE_4K, "RWAD")
    demand_pte_pa = pt1.pte_addr(va_demand, 0)
    demand_pte_val = pm.read64(demand_pte_pa)
    pm.write64(demand_pte_pa, 0)  # Invalid at boot!

    # Build Sv48 ASID=2 table (same VA va_asid maps to pa_asid2!).
    pt2 = mmu.PageTableBuilder(pm, mmu.SV48, alloc)
    pt2.map_range(BASE_ADDR, BASE_ADDR, 0x10000, mmu.PAGE_4K, "RWXGAD")
    pt2.map(va_asid, pa_asid2, mmu.PAGE_4K, "RWAD")

    # Build Sv39 table (mode=8) with high canonical Sv39 VA.
    va_sv39 = 0xFFFF_FFC0_0001_0000
    pt39 = mmu.PageTableBuilder(pm, mmu.SV39, alloc)
    pt39.map_range(BASE_ADDR, BASE_ADDR, 0x10000, mmu.PAGE_4K, "RWXGAD")
    pt39.map(va_sv39, pa_asid1, mmu.PAGE_4K, "RWAD")

    img.load_physmem(pm)

    # Trap layout:
    # 0x8000_0000: j main (0x200)
    # 0x8000_0004: ebreak (halt!)
    # 0x8000_0040: M-mode trap handler (ecall from S -> halt; else record cause & skip 4B)
    # 0x8000_0100: S-mode trap handler (record scause into s10, stval into s11, advance sepc+4, sret)
    main_pa = BASE_ADDR + 0x200
    m_trap_pa = BASE_ADDR + 0x40
    s_trap_pa = BASE_ADDR + 0x100
    s_code_pa = BASE_ADDR + 0x1000

    img.write_words(BASE_ADDR, [rv.JAL(0, main_pa - BASE_ADDR), rv.EBREAK()])

    # M-mode trap handler: if mcause == 9 (S-mode ecall), jump to HALT_ADDR.
    m_trap = [
        pp.csrrs(28, CSR_MCAUSE, 0),
        rv.ADDI(29, 0, 9),
        rv.BNE(28, 29, 8),
        rv.JAL(0, HALT_ADDR - (m_trap_pa + 12)),
        # Unexpected M-trap: record and skip.
        pp.csrrs(29, CSR_MEPC, 0),
        rv.ADDI(29, 29, 4),
        pp.csrrw(0, CSR_MEPC, 29),
        pp.mret(),
    ]
    img.write_words(m_trap_pa, m_trap)

    # S-mode trap handler: accumulate trap count in s9 (x25), last scause in s10 (x26),
    # last stval in s11 (x27), advance sepc by 4, sret.
    s_trap = [
        rv.ADDI(25, 25, 1),
        pp.csrrs(26, CSR_SCAUSE, 0),
        pp.csrrs(27, CSR_STVAL, 0),
        pp.csrrs(28, CSR_SEPC, 0),
        rv.ADDI(28, 28, 4),
        pp.csrrw(0, CSR_SEPC, 28),
        pp.sret(),
    ]
    img.write_words(s_trap_pa, s_trap)

    # M-mode main: setup delegation, mtvec, stvec, satp(Sv48, ASID=1), drop to S-mode at s_code_pa.
    m_main = _m_prologue_and_pmp()
    m_main += load_const64(5, m_trap_pa)
    m_main.append(pp.csrrw(0, CSR_MTVEC, 5))
    m_main += load_const64(5, s_trap_pa)
    m_main.append(pp.csrrw(0, CSR_STVEC, 5))
    # Delegate page faults (12, 13, 15) + access faults (1, 5, 7) to S-mode.
    m_main += load_const64(5, (1 << 12) | (1 << 13) | (1 << 15))
    m_main.append(pp.csrrw(0, CSR_MEDELEG, 5))
    # Init accumulators s0..s11 = 0.
    for r in (8, 9, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27):
        m_main.append(rv.ADDI(r, 0, 0))
    # Write satp = pt1 (Sv48, ASID=1), sfence.vma.
    m_main += load_const64(5, pt1.satp(asid=1))
    m_main.append(pp.csrrw(0, CSR_SATP, 5))
    m_main.append(sfence_vma(0, 0))
    # Set mstatus.MPP = S (01), mepc = s_code_pa, mret.
    m_main += load_const64(5, 1 << 11)
    m_main.append(pp.csrrw(0, CSR_MSTATUS, 5))
    m_main += load_const64(5, s_code_pa)
    m_main.append(pp.csrrw(0, CSR_MEPC, 5))
    m_main.append(pp.mret())
    img.write_words(main_pa, m_main)

    # S-mode test body at s_code_pa:
    s: list[int] = []
    # 1. Load through Sv48 4K (ASID=1), 64K Svnapot, Svpbmt NC (load + store + readback).
    s += load_const64(10, va_asid)
    s.append(rv.LD(8, 10, 0))                  # s0 = 0x1111_2222_3333_4444
    s += load_const64(11, va_napot + 0x9120)
    s.append(rv.LD(9, 11, 0))                  # s1 = 0xFACE_FEED_0000_BEEF
    s += load_const64(12, va_nc)
    s.append(rv.LD(18, 12, 0))                 # s2 = 0x0F0E_0D0C_0B0A_0908
    s.append(rv.ADDI(6, 18, 1))
    s.append(rv.SD(12, 6, 0))
    s.append(rv.LD(18, 12, 0))                 # s2 = 0x0F0E_0D0C_0B0A_0909

    # 2. ASID isolation: switch to ASID=2 WITHOUT sfence.vma -> MUST see pa_asid2, not stale ASID=1!
    s += load_const64(5, pt2.satp(asid=2))
    s.append(pp.csrrw(0, CSR_SATP, 5))
    s.append(rv.LD(19, 10, 0))                 # s3 = 0xAAAA_BBBB_CCCC_DDDD (from ASID=2!)
    # Switch back to ASID=1 -> MUST still hit ASID=1!
    s += load_const64(5, pt1.satp(asid=1))
    s.append(pp.csrrw(0, CSR_SATP, 5))
    s.append(rv.LD(20, 10, 0))                 # s4 = 0x1111_2222_3333_4444

    # 3. Cross-4KiB-page discontiguous 32-bit instruction straddle!
    s += load_const64(5, va_straddle_lo + 0xFFE)
    s.append(rv.JALR(1, 5, 0))                 # calls straddle insn -> s5 += 0x55!

    # 4. Svinval selective invalidation sequence (sinval.vma + sfence.w.inval + sfence.inval.ir).
    s.append(rv.ADDI(6, 0, 1))
    s.append(sfence_w_inval())
    s.append(sinval_vma(10, 6))
    s.append(sfence_inval_ir())
    s.append(rv.LD(20, 10, 0))                 # re-walks cleanly -> 0x1111_2222_3333_4444

    # 5. SUM=0 faults on U-page (cause 13), SUM=1 succeeds!
    s += load_const64(13, va_user)
    s.append(rv.LD(22, 13, 0))                 # TRAPS cause 13 (s9=1, s10=13, s11=va_user)
    s += load_const64(5, 1 << 18)              # sstatus.SUM = 1
    s.append(pp.csrrs(0, CSR_SSTATUS, 5))
    s.append(rv.LD(22, 13, 0))                 # SUCCEEDS! s6 = 0x5555_6666_7777_8888
    s.append(pp.csrrc(0, CSR_SSTATUS, 5))

    # 6. MXR=0 faults on X-only page (cause 13), MXR=1 succeeds!
    s += load_const64(14, va_xonly)
    s.append(rv.LD(23, 14, 0))                 # TRAPS cause 13 (s9=2)
    s += load_const64(5, 1 << 19)              # sstatus.MXR = 1
    s.append(pp.csrrs(0, CSR_SSTATUS, 5))
    s.append(rv.LD(23, 14, 0))                 # SUCCEEDS! s7 = 0x1357_2468
    s.append(pp.csrrc(0, CSR_SSTATUS, 5))

    # 7. LR.D on Read-Only page SUCCEEDS, while SC.D / AMOADD.D on RO page FAULTS with Store PF (15)!
    s += load_const64(15, va_ro)
    s.append(lr_d(24, 15))                     # s8 = 0xCAFE_BABE_1234_5678 (SUCCEEEDS!)
    s.append(amoadd_d(6, 5, 15))               # TRAPS cause 15 (s9=3, s10=15, s11=va_ro)

    # 8. Demand-paging PTE write into writeback L1D -> immediate load WITHOUT sfence.vma!
    s += load_const64(16, demand_pte_pa)
    s += load_const64(17, demand_pte_val)
    s.append(rv.SD(16, 17, 0))                 # dirty PTE in writeback L1D!
    s += load_const64(6, va_demand)
    s.append(rv.LD(7, 6, 0))                   # PTW MUST read dirty PTE from L1D -> 0xDEAD_BEEF_9988_7766!

    # 9. Switch to Sv39 (mode=8) + load through Sv39 high canonical VA!
    s += load_const64(5, pt39.satp(asid=3))
    s.append(pp.csrrw(0, CSR_SATP, 5))
    s.append(sfence_vma(0, 0))
    s += load_const64(10, va_sv39)
    s.append(rv.LD(6, 10, 0))                  # 0x1111_2222_3333_4444

    # Done: S-mode ecall -> M-mode trap handler -> HALT_ADDR!
    s.append(rv.ECALL())
    img.write_words(s_code_pa, s)
    return bytes(img.buf)


def build_speculative_pf_and_ssnpm_suite() -> bytes:
    """OoO speculative load/store/fetch page-fault suppression + cross-page fetch PF + Ssnpm."""
    img = ImageBuilder()
    pm = mmu.PhysMem()
    alloc = mmu.FrameAllocator(BASE_ADDR + 0x40000, BASE_ADDR + 0x90000)

    pa_data = BASE_ADDR + 0x20000
    pa_straddle_lo = BASE_ADDR + 0x22000
    pa_ro_d0 = BASE_ADDR + 0x23000
    img.write_u64(pa_data, 0x0123_4567_89AB_CDEF)
    img.write_u64(pa_ro_d0, 0x9999_8888_7777_6666)

    # Cross-page 32-bit straddle where page 1 is valid RX and page 2 is UNMAPPED!
    # At va_str_bad + 0xFFE: 32-bit `addi a0, a0, 1` -> MUST fault with sepc=va_str_bad+0xFFE, stval=va_str_bad+0x1000!
    img.write_bytes(pa_straddle_lo + 0xFFE, struct.pack("<H", rv.ADDI(10, 10, 1) & 0xFFFF))

    va_data = 0xFFFF_C000_0001_0000
    va_unmapped = 0xFFFF_C000_0009_0000
    va_noncanon = 0x0080_0000_0000_0000
    va_d0 = 0xFFFF_C000_0001_2000
    va_str_bad = 0xFFFF_C000_0004_0000

    pt = mmu.PageTableBuilder(pm, mmu.SV48, alloc)
    pt.map_range(BASE_ADDR, BASE_ADDR, 0x10000, mmu.PAGE_4K, "RWXGAD")
    pt.map(va_data, pa_data, mmu.PAGE_4K, "RWAD")
    pt.map(va_d0, pa_ro_d0, mmu.PAGE_4K, "RWA")   # D=0 (Svade store PF!)
    pt.map(va_str_bad, pa_straddle_lo, mmu.PAGE_4K, "RXAD")
    img.load_physmem(pm)

    main_pa = BASE_ADDR + 0x200
    m_trap_pa = BASE_ADDR + 0x40
    s_trap_pa = BASE_ADDR + 0x100
    s_code_pa = BASE_ADDR + 0x1000

    img.write_words(BASE_ADDR, [rv.JAL(0, main_pa - BASE_ADDR), rv.EBREAK()])

    m_trap = [
        pp.csrrs(28, CSR_MCAUSE, 0),
        rv.ADDI(29, 0, 9),
        rv.BNE(28, 29, 8),
        rv.JAL(0, HALT_ADDR - (m_trap_pa + 12)),
        pp.csrrs(29, CSR_MEPC, 0),
        rv.ADDI(29, 29, 4),
        pp.csrrw(0, CSR_MEPC, 29),
        pp.mret(),
    ]
    img.write_words(m_trap_pa, m_trap)

    # S-mode trap handler:
    # Records trap count in s9 (x25), last scause in s10 (x26), last stval in s11 (x27),
    # last sepc in s8 (x24). If scause == 12 (fetch PF), return to ra (x1); else sepc += 4.
    s_trap = [
        rv.ADDI(25, 25, 1),
        pp.csrrs(26, CSR_SCAUSE, 0),
        pp.csrrs(27, CSR_STVAL, 0),
        pp.csrrs(24, CSR_SEPC, 0),
        rv.ADDI(28, 0, 12),
        rv.BNE(26, 28, 12),
        pp.csrrw(0, CSR_SEPC, 1),              # fetch PF: return to ra!
        pp.sret(),
        rv.ADDI(28, 24, 4),
        pp.csrrw(0, CSR_SEPC, 28),
        pp.sret(),
    ]
    img.write_words(s_trap_pa, s_trap)

    m_main = _m_prologue_and_pmp()
    # Also enable menvcfg.PMM = 2 (PMLEN=7) for S-mode Ssnpm testing!
    m_main += load_const64(5, (1 << 62) | (2 << 32))
    m_main.append(pp.csrrw(0, CSR_MENVCFG, 5))
    m_main += load_const64(5, m_trap_pa)
    m_main.append(pp.csrrw(0, CSR_MTVEC, 5))
    m_main += load_const64(5, s_trap_pa)
    m_main.append(pp.csrrw(0, CSR_STVEC, 5))
    m_main += load_const64(5, (1 << 12) | (1 << 13) | (1 << 15))
    m_main.append(pp.csrrw(0, CSR_MEDELEG, 5))
    for r in (8, 9, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27):
        m_main.append(rv.ADDI(r, 0, 0))
    m_main += load_const64(5, pt.satp(asid=1))
    m_main.append(pp.csrrw(0, CSR_SATP, 5))
    m_main.append(sfence_vma(0, 0))
    m_main += load_const64(5, 1 << 11)
    m_main.append(pp.csrrw(0, CSR_MSTATUS, 5))
    m_main += load_const64(5, s_code_pa)
    m_main.append(pp.csrrw(0, CSR_MEPC, 5))
    m_main.append(pp.mret())
    img.write_words(main_pa, m_main)

    s: list[int] = []
    # 1. Ssnpm PMLEN=7: high tag bits [63:57] in va_data are masked out to sign-extended bit 56!
    tagged_va = (va_data & ((1 << 57) - 1)) | (0x5A << 57)
    s += load_const64(10, tagged_va)
    s.append(rv.LD(8, 10, 0))                  # s0 = 0x0123_4567_89AB_CDEF (NO fault!)
    # Check bit 56 != bit 47 (unmasked non-canonical under PMLEN=7) -> faults with masked stval!
    s += load_const64(11, va_unmapped)
    s += load_const64(12, va_noncanon)
    s += load_const64(13, va_d0)

    # 2. Speculative OoO page-fault suppression loop (8 iterations):
    # Long div chain stalls branch resolution while speculative loads/stores execute down
    # the fall-through wrong path (hitting unmapped + non-canonical + D=0 addresses!).
    # All speculative page faults MUST be silently squashed (trap count s9 MUST stay 0!).
    s.append(rv.ADDI(14, 0, 8))                # loop counter
    s.append(rv.ADDI(15, 0, 17))               # dividend
    s.append(rv.ADDI(16, 0, 3))                # divisor
    loop_idx = len(s)
    s.append(div_r(17, 15, 16))                # slow divider -> branch resolves late
    s.append(mul_r(17, 17, 16))
    s.append(rv.ADDI(17, 17, -15))             # 17 == 0 (always taken!)
    # Branch over 4 speculative faulting memory ops!
    s.append(rv.BEQ(17, 0, 20))                # skips next 4 insns (5*4=20 bytes)
    s.append(rv.LD(5, 11, 0))                  # SPECULATIVE unmapped load (PF 13) -> MUST BE SQUASHED
    s.append(rv.LD(6, 12, 0))                  # SPECULATIVE non-canonical load -> MUST BE SQUASHED
    s.append(rv.SD(13, 8, 0))                  # SPECULATIVE D=0 store (PF 15) -> MUST BE SQUASHED
    s.append(rv.SD(11, 8, 0))                  # SPECULATIVE unmapped store -> MUST BE SQUASHED
    s.append(rv.ADDI(18, 18, 1))               # s2 += 1 (expected 8)
    s.append(rv.ADDI(14, 14, -1))
    back_off = (loop_idx - len(s)) * 4
    s.append(rv.BNE(14, 0, back_off))

    # Verify s9 (trap count) is STILL 0 after 8 rounds of speculative faults!
    s.append(rv.ADDI(19, 25, 0))               # s3 = 0

    # 3. Now execute REAL architectural faults and check exact scause/stval/sepc!
    s.append(rv.SD(13, 8, 0))                  # D=0 Svade store PF: scause=15, stval=va_d0
    s.append(rv.ADDI(20, 26, 0))               # s4 = 15
    s.append(rv.LD(5, 11, 0))                  # Unmapped load PF: scause=13, stval=va_unmapped
    s.append(rv.ADDI(21, 26, 0))               # s5 = 13

    # 4. Cross-4KiB-page 32-bit fetch page fault: sepc = va_str_bad+0xFFE, stval = va_str_bad+0x1000!
    s += load_const64(5, va_str_bad + 0xFFE)
    s.append(rv.JALR(1, 5, 0))                 # traps cause 12, s_trap returns to ra!
    s.append(rv.ADDI(22, 26, 0))               # s6 = 12

    s.append(rv.ECALL())
    img.write_words(s_code_pa, s)
    return bytes(img.buf)


def build_sv48x4_hypervisor_suite() -> bytes:
    """Two-stage Sv48 (vsatp) + Sv48x4 (hgatp) guest execution, GPF 20/21/23, htval, HFENCE/HINVAL."""
    img = ImageBuilder()
    pm = mmu.PhysMem()
    # Host allocator (16 KiB aligned for Sv48x4 root).
    h_alloc = mmu.FrameAllocator(BASE_ADDR + 0x40000, BASE_ADDR + 0x80000)

    # Guest physical layout:
    # GPA 0x0000_0000..0x0000_FFFF -> SPA 0x8001_0000..0x8001_FFFF (guest code + data + VS tables!)
    # GPA 0x0002_0000 (4K)         -> SPA 0x8002_0000 (guest RO page: U=1 R=1 W=0 X=0 -> Store GPF 23!)
    # GPA 0x0003_0000 (4K)         -> UNMAPPED in G-stage (Load GPF 21 + Fetch GPF 20!)
    spa_guest_base = BASE_ADDR + 0x10000
    spa_guest_ro = BASE_ADDR + 0x20000
    gpa_base = 0x0000_0000
    gpa_code = 0x0000_1000
    gpa_data = 0x0000_2000
    gpa_ro = 0x0002_0000
    gpa_unmapped = 0x0003_0000

    # Host physical frames for post-HFENCE.VVMA non-zero-VMID invalidation regression!
    gpa_remap_a = 0x0000_2000
    gpa_remap_b = 0x0000_3000
    img.write_u64(spa_guest_base + 0x2000, 0x2026_A3A3_55AA_1234)
    img.write_u64(spa_guest_base + 0x3000, 0x7654_3210_FEDC_BA98)
    img.write_u64(spa_guest_ro, 0x7777_6666_5555_4444)

    g_pt = mmu.PageTableBuilder(pm, mmu.SV48X4, h_alloc)
    g_pt.map_range(gpa_base, spa_guest_base, 0x10000, mmu.PAGE_4K, "RWXUAD")
    g_pt.map(gpa_ro, spa_guest_ro, mmu.PAGE_4K, "RUAD")  # Read-only in G-stage!

    # Build VS-stage Sv48 tables INSIDE guest physical RAM (GPA 0x4000..0xF000)!
    g_view = mmu.GuestPhysView(pm, g_pt)
    g_alloc = mmu.FrameAllocator(gpa_base + 0x4000, gpa_base + 0xF000)
    vs_pt = mmu.PageTableBuilder(g_view, mmu.SV48, g_alloc)

    gva_code = 0xFFFF_C000_0000_1000
    gva_data = 0xFFFF_C000_0000_2000
    gva_ro = 0xFFFF_C000_0000_3000
    gva_unmap_g = 0xFFFF_C000_0000_4000
    gva_fetch_g = 0xFFFF_C000_0000_5000

    vs_pt.map(gva_code, gpa_code, mmu.PAGE_4K, "RXAD")
    vs_pt.map(gva_data, gpa_data, mmu.PAGE_4K, "RWAD")
    vs_pt.map(gva_ro, gpa_ro, mmu.PAGE_4K, "RWAD")           # VS allows W, G denies W -> Store GPF 23!
    vs_pt.map(gva_unmap_g, gpa_unmapped, mmu.PAGE_4K, "RWAD")  # VS valid, G unmapped -> Load GPF 21!
    vs_pt.map(gva_fetch_g, gpa_unmapped, mmu.PAGE_4K, "RXAD")  # VS valid, G unmapped -> Fetch GPF 20!

    # Compute SPA of the VS leaf PTE for gva_data + the remapped PTE value pointing to gpa_remap_b!
    vs_data_pte_gpa = vs_pt.pte_addr(gva_data, 0)
    vs_data_pte_spa = g_pt.lookup(vs_data_pte_gpa)
    remapped_vs_pte = mmu.make_pte(gpa_remap_b >> mmu.PAGE_SHIFT, "RWAD")
    _ = gpa_remap_a

    img.load_physmem(pm)

    main_pa = BASE_ADDR + 0x200
    m_trap_pa = BASE_ADDR + 0x40
    hs_trap_pa = BASE_ADDR + 0x100
    hs_code_pa = BASE_ADDR + 0x1000

    img.write_words(BASE_ADDR, [rv.JAL(0, main_pa - BASE_ADDR), rv.EBREAK()])

    m_trap = [
        pp.csrrs(28, CSR_MCAUSE, 0),
        rv.ADDI(29, 0, 9),
        rv.BNE(28, 29, 8),
        rv.JAL(0, HALT_ADDR - (m_trap_pa + 12)),
        pp.csrrs(29, CSR_MEPC, 0),
        rv.ADDI(29, 29, 4),
        pp.csrrw(0, CSR_MEPC, 29),
        pp.mret(),
    ]
    img.write_words(m_trap_pa, m_trap)

    # HS-mode trap handler (catches GPF 20/21/23 + VS ecall 10):
    # Records count in s9 (x25), scause in s10 (x26), htval in s11 (x27), stval in s8 (x24),
    # and hstatus in t6 (x31) to verify GVA=1 on guest-VA traps!
    # First VS ecall (a7==1): remap gva_data's VS PTE -> gpa_remap_b, execute HFENCE.VVMA under VMID=5, sret!
    # Second VS ecall (a7==0): exit guest -> jump to hs_done_pa!
    hs_done_pa = BASE_ADDR + 0x1400
    hs_remap_pa = BASE_ADDR + 0x180
    hs_trap = [
        rv.ADDI(25, 25, 1),
        pp.csrrs(26, CSR_SCAUSE, 0),
        pp.csrrs(27, CSR_HTVAL, 0),
        pp.csrrs(24, CSR_STVAL, 0),
        pp.csrrs(31, CSR_HSTATUS, 0),
        rv.ADDI(28, 0, 10),
        rv.BNE(26, 28, 12),
        rv.BNE(17, 0, hs_remap_pa - (hs_trap_pa + 28)),
        rv.JAL(0, hs_done_pa - (hs_trap_pa + 32)),
        rv.ADDI(28, 0, 20),
        rv.BNE(26, 28, 12),
        pp.csrrw(0, CSR_SEPC, 1),
        pp.sret(),
        pp.csrrs(28, CSR_SEPC, 0),
        rv.ADDI(28, 28, 4),
        pp.csrrw(0, CSR_SEPC, 28),
        pp.sret(),
    ]
    img.write_words(hs_trap_pa, hs_trap)

    # HS-mode post-population HFENCE.VVMA handler under non-zero VMID=5:
    # Overwrites VS leaf PTE for gva_data -> gpa_remap_b, runs hfence.vvma x0, x0 (must use hgatp.VMID=5!),
    # advances sepc+4 and returns to VS-mode so guest verifies the new mapping!
    hs_remap: list[int] = []
    hs_remap += load_const64(28, vs_data_pte_spa)
    hs_remap += load_const64(29, remapped_vs_pte)
    hs_remap.append(rv.SD(28, 29, 0))
    hs_remap.append(hfence_vvma(0, 0))
    hs_remap.append(pp.csrrs(28, CSR_SEPC, 0))
    hs_remap.append(rv.ADDI(28, 28, 4))
    hs_remap.append(pp.csrrw(0, CSR_SEPC, 28))
    hs_remap.append(pp.sret())
    img.write_words(hs_remap_pa, hs_remap)

    # M-mode setup -> drop to HS-mode at hs_code_pa.
    m_main = _m_prologue_and_pmp()
    m_main += load_const64(5, m_trap_pa)
    m_main.append(pp.csrrw(0, CSR_MTVEC, 5))
    m_main += load_const64(5, hs_trap_pa)
    m_main.append(pp.csrrw(0, CSR_STVEC, 5))
    # Delegate VS ecall (10) + GPF (20, 21, 23) + PF (12, 13, 15) to HS-mode!
    m_main += load_const64(5, (1 << 10) | (1 << 12) | (1 << 13) | (1 << 15) | (1 << 20) | (1 << 21) | (1 << 23))
    m_main.append(pp.csrrw(0, CSR_MEDELEG, 5))
    for r in (8, 9, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27):
        m_main.append(rv.ADDI(r, 0, 0))
    m_main += load_const64(5, 1 << 11)
    m_main.append(pp.csrrw(0, CSR_MSTATUS, 5))
    m_main += load_const64(5, hs_code_pa)
    m_main.append(pp.csrrw(0, CSR_MEPC, 5))
    m_main.append(pp.mret())
    img.write_words(main_pa, m_main)

    # HS-mode launches VS-mode with hgatp = Sv48x4 (VMID=5) and vsatp = Sv48 (ASID=2).
    hs: list[int] = []
    hs += load_const64(5, g_pt.hgatp(vmid=5))
    hs.append(pp.csrrw(0, CSR_HGATP, 5))
    hs += load_const64(5, vs_pt.satp(asid=2))
    hs.append(pp.csrrw(0, CSR_VSATP, 5))
    hs.append(hfence_gvma(0, 0))
    hs.append(hfence_vvma(0, 0))
    # Also exercise hinval.gvma / hinval.vvma!
    hs.append(sfence_w_inval())
    hs.append(hinval_gvma(0, 0))
    hs.append(hinval_vvma(0, 0))
    hs.append(sfence_inval_ir())
    # hstatus.SPV = 1 (bit 7), sstatus.SPP = 1 (VS-mode), sepc = gva_code, sret!
    hs += load_const64(5, 1 << 7)
    hs.append(pp.csrrw(0, CSR_HSTATUS, 5))
    hs += load_const64(5, 1 << 8)
    hs.append(pp.csrrw(0, CSR_SSTATUS, 5))
    hs += load_const64(5, gva_code)
    hs.append(pp.csrrw(0, CSR_SEPC, 5))
    hs.append(pp.sret())
    img.write_words(hs_code_pa, hs)

    # HS-mode done handler -> ecall to M-mode halt.
    img.write_words(hs_done_pa, [rv.ECALL()])

    # Guest VS-mode code at spa_guest_base + 0x1000 (executed at GVA gva_code!):
    vs: list[int] = []
    # 1. Two-stage load + store + readback!
    vs += load_const64(10, gva_data)
    vs.append(rv.LD(8, 10, 0))                 # s0 = 0x2026_A3A3_55AA_1234
    vs.append(rv.ADDI(6, 8, 7))
    vs.append(rv.SD(10, 6, 0))
    vs.append(rv.LD(9, 10, 0))                 # s1 = 0x2026_A3A3_55AA_123B

    # 2. Guest-side SFENCE.VMA operates on VS translations cleanly!
    vs.append(sfence_vma(0, 0))
    vs.append(rv.LD(18, 10, 0))                # s2 = 0x2026_A3A3_55AA_123B

    # 3. Store GPF (cause 23) on G-stage RO page: htval MUST equal (gpa_ro + 8) >> 2!
    vs += load_const64(11, gva_ro + 8)
    vs.append(rv.SD(11, 8, 0))                 # TRAPS cause 23 -> HS handler records htval in s11!
    vs.append(rv.ADDI(19, 26, 0))              # s3 = 23
    vs.append(rv.ADDI(20, 27, 0))              # s4 = (gpa_ro + 8) >> 2

    # 4. Load GPF (cause 21) on G-stage unmapped page: htval MUST equal (gpa_unmapped + 16) >> 2!
    vs += load_const64(12, gva_unmap_g + 16)
    vs.append(rv.LD(5, 12, 0))                 # TRAPS cause 21 -> HS handler records htval in s11!
    vs.append(rv.ADDI(21, 26, 0))              # s5 = 21
    vs.append(rv.ADDI(22, 27, 0))              # s6 = (gpa_unmapped + 16) >> 2

    # 5. Fetch GPF (cause 20) on G-stage unmapped code page: htval MUST equal gpa_unmapped >> 2!
    vs += load_const64(5, gva_fetch_g)
    vs.append(rv.JALR(1, 5, 0))                # TRAPS cause 20 -> HS returns to ra!
    vs.append(rv.ADDI(23, 26, 0))              # s7 = 20

    # 6. Ask HS-mode (a7=1) to remap gva_data -> gpa_remap_b and run HFENCE.VVMA x0, x0 under VMID=5!
    #    Guest MUST observe 0x7654_3210_FEDC_BA98 (proving HFENCE.VVMA uses hgatp.VMID, not rs2=0!).
    vs.append(rv.ADDI(17, 0, 1))
    vs.append(rv.ECALL())
    vs.append(rv.LD(6, 10, 0))                 # MUST read 0x7654_3210_FEDC_BA98!

    # Exit guest via VS ecall (a7=0, cause 10)!
    vs.append(rv.ADDI(17, 0, 0))
    vs.append(rv.ECALL())
    img.write_words(spa_guest_base + 0x1000, vs)
    return bytes(img.buf)


MMU_SPIKE_SUITES = [
    ("spike_sv48_sv39_asid_napot_pbmt_svinval", build_sv48_sv39_asid_suite),
    ("spike_sv48_spec_pf_suppress_ssnpm", build_speculative_pf_and_ssnpm_suite),
    ("spike_sv48x4_hypervisor_two_stage", build_sv48x4_hypervisor_suite),
]


if __name__ == "__main__":
    for name, fn in MMU_SPIKE_SUITES:
        blob = fn()
        print(f"BUILT {name}: {len(blob)} bytes")
