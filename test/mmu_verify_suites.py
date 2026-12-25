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

import fp_ext_helpers as fpx
import mmu_sv48_helpers as mmu
import priv_pmp_helpers as pp
import rv64i_model as rv

BASE_ADDR = 0x80000000
HALT_ADDR = BASE_ADDR + 4
MEM_SIZE = 1048576

CSR_SSTATUS = 0x100
CSR_SIE = 0x104
CSR_STVEC = 0x105
CSR_SCOUNTEREN = 0x106
CSR_SENVCFG = 0x10A
CSR_SSTATEEN0 = 0x10C
CSR_SSTATEEN1 = 0x10D
CSR_SSTATEEN2 = 0x10E
CSR_SSTATEEN3 = 0x10F
CSR_SEPC = 0x141
CSR_SCAUSE = 0x142
CSR_STVAL = 0x143
CSR_SIP = 0x144
CSR_STIMECMP = 0x14D
CSR_SATP = 0x180
CSR_VSSTATUS = 0x200
CSR_VSIE = 0x204
CSR_VSTVEC = 0x205
CSR_VSEPC = 0x241
CSR_VSCAUSE = 0x242
CSR_VSTVAL = 0x243
CSR_VSIP = 0x244
CSR_VSTIMECMP = 0x24D
CSR_VSATP = 0x280
CSR_MSTATUS = 0x300
CSR_MEDELEG = 0x302
CSR_MIDELEG = 0x303
CSR_MIE = 0x304
CSR_MTVEC = 0x305
CSR_MCOUNTEREN = 0x306
CSR_MENVCFG = 0x30A
CSR_MSTATEEN0 = 0x30C
CSR_MSTATEEN1 = 0x30D
CSR_MSTATEEN2 = 0x30E
CSR_MSTATEEN3 = 0x30F
CSR_MCOUNTINHIBIT = 0x320
CSR_MHPMEVENT3 = 0x323
CSR_MHPMEVENT10 = 0x32A
CSR_MEPC = 0x341
CSR_MCAUSE = 0x342
CSR_MTVAL = 0x343
CSR_MIP = 0x344
CSR_MTINST = 0x34A
CSR_MTVAL2 = 0x34B
CSR_HSTATUS = 0x600
CSR_HEDELEG = 0x602
CSR_HIDELEG = 0x603
CSR_HIE = 0x604
CSR_HTIMEDELTA = 0x605
CSR_HCOUNTEREN = 0x606
CSR_HGEIE = 0x607
CSR_HENVCFG = 0x60A
CSR_HSTATEEN0 = 0x60C
CSR_HSTATEEN1 = 0x60D
CSR_HSTATEEN2 = 0x60E
CSR_HSTATEEN3 = 0x60F
CSR_HTVAL = 0x643
CSR_HIP = 0x644
CSR_HVIP = 0x645
CSR_HTINST = 0x64A
CSR_HGATP = 0x680
CSR_MHPMCOUNTER3 = 0xB03
CSR_MHPMCOUNTER10 = 0xB0A
CSR_CYCLE = 0xC00
CSR_TIME = 0xC01
CSR_INSTRET = 0xC02
CSR_HPMCOUNTER3 = 0xC03
CSR_SCOUNTOVF = 0xDA0
CSR_HGEIP = 0xE12


def hlv_b(rd: int, rs1: int) -> int:
    return (0x30 << 25) | (0 << 20) | (rs1 << 15) | (4 << 12) | (rd << 7) | 0x73


def hlv_bu(rd: int, rs1: int) -> int:
    return (0x30 << 25) | (1 << 20) | (rs1 << 15) | (4 << 12) | (rd << 7) | 0x73


def hlv_h(rd: int, rs1: int) -> int:
    return (0x32 << 25) | (0 << 20) | (rs1 << 15) | (4 << 12) | (rd << 7) | 0x73


def hlv_hu(rd: int, rs1: int) -> int:
    return (0x32 << 25) | (1 << 20) | (rs1 << 15) | (4 << 12) | (rd << 7) | 0x73


def hlvx_hu(rd: int, rs1: int) -> int:
    return (0x32 << 25) | (3 << 20) | (rs1 << 15) | (4 << 12) | (rd << 7) | 0x73


def hlv_w(rd: int, rs1: int) -> int:
    return (0x34 << 25) | (0 << 20) | (rs1 << 15) | (4 << 12) | (rd << 7) | 0x73


def hlv_wu(rd: int, rs1: int) -> int:
    return (0x34 << 25) | (1 << 20) | (rs1 << 15) | (4 << 12) | (rd << 7) | 0x73


def hlvx_wu(rd: int, rs1: int) -> int:
    return (0x34 << 25) | (3 << 20) | (rs1 << 15) | (4 << 12) | (rd << 7) | 0x73


def hlv_d(rd: int, rs1: int) -> int:
    return (0x36 << 25) | (0 << 20) | (rs1 << 15) | (4 << 12) | (rd << 7) | 0x73


def hsv_b(rs2: int, rs1: int) -> int:
    return (0x31 << 25) | (rs2 << 20) | (rs1 << 15) | (4 << 12) | (0 << 7) | 0x73


def hsv_h(rs2: int, rs1: int) -> int:
    return (0x33 << 25) | (rs2 << 20) | (rs1 << 15) | (4 << 12) | (0 << 7) | 0x73


def hsv_w(rs2: int, rs1: int) -> int:
    return (0x35 << 25) | (rs2 << 20) | (rs1 << 15) | (4 << 12) | (0 << 7) | 0x73


def hsv_d(rs2: int, rs1: int) -> int:
    return (0x37 << 25) | (rs2 << 20) | (rs1 << 15) | (4 << 12) | (0 << 7) | 0x73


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


def clmul(rd: int, rs1: int, rs2: int) -> int:
    return (0x05 << 25) | (rs2 << 20) | (rs1 << 15) | (1 << 12) | (rd << 7) | 0x33


def clmulr(rd: int, rs1: int, rs2: int) -> int:
    return (0x05 << 25) | (rs2 << 20) | (rs1 << 15) | (2 << 12) | (rd << 7) | 0x33


def clmulh(rd: int, rs1: int, rs2: int) -> int:
    return (0x05 << 25) | (rs2 << 20) | (rs1 << 15) | (3 << 12) | (rd << 7) | 0x33


def _fp_h_r(f5: int, rd: int, f3: int, rs1: int, rs2: int) -> int:
    return (((f5 << 2) | 2) << 25) | (rs2 << 20) | (rs1 << 15) | (f3 << 12) | (rd << 7) | 0x53


def _fp_h_r4(op: int, rd: int, rm: int, rs1: int, rs2: int, rs3: int) -> int:
    return (rs3 << 27) | (2 << 25) | (rs2 << 20) | (rs1 << 15) | (rm << 12) | (rd << 7) | op


def fmadd_h(rd: int, rs1: int, rs2: int, rs3: int, rm: int = 7) -> int:
    return _fp_h_r4(0x43, rd, rm, rs1, rs2, rs3)


def fmsub_h(rd: int, rs1: int, rs2: int, rs3: int, rm: int = 7) -> int:
    return _fp_h_r4(0x47, rd, rm, rs1, rs2, rs3)


def fnmsub_h(rd: int, rs1: int, rs2: int, rs3: int, rm: int = 7) -> int:
    return _fp_h_r4(0x4B, rd, rm, rs1, rs2, rs3)


def fnmadd_h(rd: int, rs1: int, rs2: int, rs3: int, rm: int = 7) -> int:
    return _fp_h_r4(0x4F, rd, rm, rs1, rs2, rs3)


def fadd_h(rd: int, rs1: int, rs2: int, rm: int = 7) -> int:
    return _fp_h_r(0x00, rd, rm, rs1, rs2)


def fsub_h(rd: int, rs1: int, rs2: int, rm: int = 7) -> int:
    return _fp_h_r(0x01, rd, rm, rs1, rs2)


def fmul_h(rd: int, rs1: int, rs2: int, rm: int = 7) -> int:
    return _fp_h_r(0x02, rd, rm, rs1, rs2)


def fdiv_h(rd: int, rs1: int, rs2: int, rm: int = 7) -> int:
    return _fp_h_r(0x03, rd, rm, rs1, rs2)


def fsqrt_h(rd: int, rs1: int, rm: int = 7) -> int:
    return _fp_h_r(0x0B, rd, rm, rs1, 0)


def fsgnj_h(rd: int, rs1: int, rs2: int) -> int:
    return _fp_h_r(0x04, rd, 0, rs1, rs2)


def fsgnjn_h(rd: int, rs1: int, rs2: int) -> int:
    return _fp_h_r(0x04, rd, 1, rs1, rs2)


def fsgnjx_h(rd: int, rs1: int, rs2: int) -> int:
    return _fp_h_r(0x04, rd, 2, rs1, rs2)


def fmin_h(rd: int, rs1: int, rs2: int) -> int:
    return _fp_h_r(0x05, rd, 0, rs1, rs2)


def fmax_h(rd: int, rs1: int, rs2: int) -> int:
    return _fp_h_r(0x05, rd, 1, rs1, rs2)


def fminm_h(rd: int, rs1: int, rs2: int) -> int:
    return _fp_h_r(0x05, rd, 2, rs1, rs2)


def fmaxm_h(rd: int, rs1: int, rs2: int) -> int:
    return _fp_h_r(0x05, rd, 3, rs1, rs2)


def fle_h(rd: int, rs1: int, rs2: int) -> int:
    return _fp_h_r(0x14, rd, 0, rs1, rs2)


def flt_h(rd: int, rs1: int, rs2: int) -> int:
    return _fp_h_r(0x14, rd, 1, rs1, rs2)


def feq_h(rd: int, rs1: int, rs2: int) -> int:
    return _fp_h_r(0x14, rd, 2, rs1, rs2)


def fleq_h(rd: int, rs1: int, rs2: int) -> int:
    return _fp_h_r(0x14, rd, 4, rs1, rs2)


def fltq_h(rd: int, rs1: int, rs2: int) -> int:
    return _fp_h_r(0x14, rd, 5, rs1, rs2)


def fclass_h(rd: int, rs1: int) -> int:
    return _fp_h_r(0x1C, rd, 1, rs1, 0)


def fcvt_w_h(rd: int, rs1: int, rm: int = 7) -> int:
    return _fp_h_r(0x18, rd, rm, rs1, 0)


def fcvt_wu_h(rd: int, rs1: int, rm: int = 7) -> int:
    return _fp_h_r(0x18, rd, rm, rs1, 1)


def fcvt_l_h(rd: int, rs1: int, rm: int = 7) -> int:
    return _fp_h_r(0x18, rd, rm, rs1, 2)


def fcvt_lu_h(rd: int, rs1: int, rm: int = 7) -> int:
    return _fp_h_r(0x18, rd, rm, rs1, 3)


def fcvt_h_w(rd: int, rs1: int, rm: int = 7) -> int:
    return _fp_h_r(0x1A, rd, rm, rs1, 0)


def fcvt_h_wu(rd: int, rs1: int, rm: int = 7) -> int:
    return _fp_h_r(0x1A, rd, rm, rs1, 1)


def fcvt_h_l(rd: int, rs1: int, rm: int = 7) -> int:
    return _fp_h_r(0x1A, rd, rm, rs1, 2)


def fcvt_h_lu(rd: int, rs1: int, rm: int = 7) -> int:
    return _fp_h_r(0x1A, rd, rm, rs1, 3)


def fli_h(rd: int, idx: int) -> int:
    return _fp_h_r(0x1E, rd, 0, idx, 1)


def fround_h(rd: int, rs1: int, rm: int = 7) -> int:
    return _fp_h_r(0x08, rd, rm, rs1, 4)


def froundnx_h(rd: int, rs1: int, rm: int = 7) -> int:
    return _fp_h_r(0x08, rd, rm, rs1, 5)


def fcvt_bf16_s(rd: int, rs1: int, rm: int = 7) -> int:
    return _fp_h_r(0x08, rd, rm, rs1, 8)


def fcvt_s_bf16(rd: int, rs1: int, rm: int = 0) -> int:
    return (((0x08 << 2) | 0) << 25) | (6 << 20) | (rs1 << 15) | (rm << 12) | (rd << 7) | 0x53


def cbo_inval(rs1: int) -> int:
    return (0x000 << 20) | (rs1 << 15) | (2 << 12) | 0x0F


def cbo_clean(rs1: int) -> int:
    return (0x001 << 20) | (rs1 << 15) | (2 << 12) | 0x0F


def cbo_flush(rs1: int) -> int:
    return (0x002 << 20) | (rs1 << 15) | (2 << 12) | 0x0F


def cbo_zero(rs1: int) -> int:
    return (0x004 << 20) | (rs1 << 15) | (2 << 12) | 0x0F


def wrs_nto() -> int:
    return 0x00D00073


def wrs_sto() -> int:
    return 0x01D00073


def wfi() -> int:
    return 0x10500073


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
    """Clear Spike bootrom regs and configure full-RAM PMP0 NAPOT RWX + mstateen0 + menvcfg.PBMTE."""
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
    # Enable Smstateen0 state access (SE0/ENVCFG/CONTEXT/P1P13/C) for lower privilege modes.
    insns += load_const64(5, 0xFE00_0000_0000_0000)
    insns.append(pp.csrrw(0, CSR_MSTATEEN0, 5))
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


def build_h_ext_hlv_hsv_suite() -> bytes:
    """Comprehensive HLV.*/HLVX.*/HSV.*, SPVP/HU/V=1 legality, GVA, and htinst=0x3000 suite."""
    img = ImageBuilder()
    pm = mmu.PhysMem()
    h_alloc = mmu.FrameAllocator(BASE_ADDR + 0x40000, BASE_ADDR + 0x80000)

    spa_guest_base = BASE_ADDR + 0x10000
    spa_guest_ro = BASE_ADDR + 0x20000
    spa_guest_xonly = BASE_ADDR + 0x21000
    spa_guest_user = BASE_ADDR + 0x22000
    gpa_base = 0x0000_0000
    gpa_code = 0x0000_1000
    gpa_data = 0x0000_2000
    gpa_ro = 0x0002_0000
    gpa_xonly = 0x0002_1000
    gpa_user = 0x0002_2000
    gpa_unmapped = 0x0003_0000
    gpa_bad_vs_pt = 0x0003_8000  # Unmapped in G-stage -> implicit VS PTW GPF (htinst=0x3000)

    img.write_u64(spa_guest_base + 0x2000, 0x0123_4567_89AB_CDEF)
    img.write_u64(spa_guest_ro, 0xAAAA_BBBB_CCCC_DDDD)
    img.write_u64(spa_guest_xonly, 0x8000_1234_9ABC_8765)
    img.write_u64(spa_guest_user, 0x5566_7788_99AA_BBCC)

    g_pt = mmu.PageTableBuilder(pm, mmu.SV48X4, h_alloc)
    g_pt.map_range(gpa_base, spa_guest_base, 0x10000, mmu.PAGE_4K, "RWXUAD")
    g_pt.map(gpa_ro, spa_guest_ro, mmu.PAGE_4K, "RUAD")
    g_pt.map(gpa_xonly, spa_guest_xonly, mmu.PAGE_4K, "XUAD")
    g_pt.map(gpa_user, spa_guest_user, mmu.PAGE_4K, "RWUAD")

    g_view = mmu.GuestPhysView(pm, g_pt)
    g_alloc = mmu.FrameAllocator(gpa_base + 0x4000, gpa_base + 0xF000)
    vs_pt = mmu.PageTableBuilder(g_view, mmu.SV48, g_alloc)

    gva_code = 0xFFFF_C000_0000_1000
    gva_data = 0xFFFF_C000_0000_2000
    gva_ro = 0xFFFF_C000_0000_3000
    gva_xonly = 0xFFFF_C000_0000_4000
    gva_user = 0xFFFF_C000_0000_5000
    gva_unmap_g = 0xFFFF_C000_0000_6000
    # Use a distinct VPN[3] slot for the implicit VS PTW fault (root PTE points to unmapped GPA).
    gva_imp_gpf = 0xFFFF_C080_0000_0000

    vs_pt.map(gva_code, gpa_code, mmu.PAGE_4K, "RXAD")
    vs_pt.map(gva_data, gpa_data, mmu.PAGE_4K, "RWAD")
    vs_pt.map(gva_ro, gpa_ro, mmu.PAGE_4K, "RWAD")
    vs_pt.map(gva_xonly, gpa_xonly, mmu.PAGE_4K, "XAD")
    vs_pt.map(gva_user, gpa_user, mmu.PAGE_4K, "RWUAD")
    vs_pt.map(gva_unmap_g, gpa_unmapped, mmu.PAGE_4K, "RWAD")

    # Install a non-leaf VS root PTE pointing to gpa_bad_vs_pt (unmapped in G-stage).
    vpn3_imp = (gva_imp_gpf >> 39) & 0x1FF
    vs_root_gpa = vs_pt.root_ppn << mmu.PAGE_SHIFT
    g_view.write64(vs_root_gpa + vpn3_imp * 8, mmu.make_pte(gpa_bad_vs_pt >> mmu.PAGE_SHIFT, ""))

    img.load_physmem(pm)

    main_pa = BASE_ADDR + 0x200
    m_trap_pa = BASE_ADDR + 0x40
    hs_trap_pa = BASE_ADDR + 0x100
    hs_code_pa = BASE_ADDR + 0x1000
    u_code_pa = BASE_ADDR + 0x1800
    hs_after_u_pa = BASE_ADDR + 0x1900
    hs_after_vs_pa = BASE_ADDR + 0x1A00

    img.write_words(BASE_ADDR, [rv.JAL(0, main_pa - BASE_ADDR), rv.EBREAK()])

    # M-mode trap handler:
    # - ecall from S (cause=9) -> run final M-mode HLV.D check then HALT!
    # - otherwise skip trapping insn and return.
    m_after_pa = BASE_ADDR + 0xC0
    m_trap = [
        pp.csrrs(28, CSR_MCAUSE, 0),
        rv.ADDI(29, 0, 9),
        rv.BNE(28, 29, 8),
        rv.JAL(0, m_after_pa - (m_trap_pa + 12)),
        pp.csrrs(29, CSR_MEPC, 0),
        rv.ADDI(29, 29, 4),
        pp.csrrw(0, CSR_MEPC, 29),
        pp.mret(),
    ]
    img.write_words(m_trap_pa, m_trap)

    # M-mode HLV.D test (V=0, priv=M, hstatus.SPVP=1 -> MUST still translate two-stage!)
    m_after: list[int] = []
    m_after += load_const64(10, gva_data)
    m_after.append(hlv_d(23, 10))
    m_after.append(rv.JAL(0, HALT_ADDR - (m_after_pa + len(m_after) * 4)))
    img.write_words(m_after_pa, m_after)

    # HS-mode trap handler: records trap count (x25), scause (x26), htval (x27), stval (x24),
    # htinst (x30), hstatus (x31).
    # - cause == 8 (U ecall) -> jump to hs_after_u_pa
    # - cause == 10 (VS ecall) -> jump to hs_after_vs_pa
    # - otherwise advance sepc += 4 and sret!
    hs_trap = [
        rv.ADDI(25, 25, 1),
        pp.csrrs(26, CSR_SCAUSE, 0),
        pp.csrrs(27, CSR_HTVAL, 0),
        pp.csrrs(24, CSR_STVAL, 0),
        pp.csrrs(30, CSR_HTINST, 0),
        pp.csrrs(31, CSR_HSTATUS, 0),
        rv.ADDI(28, 0, 8),
        rv.BNE(26, 28, 8),
        rv.JAL(0, hs_after_u_pa - (hs_trap_pa + 32)),
        rv.ADDI(28, 0, 10),
        rv.BNE(26, 28, 8),
        rv.JAL(0, hs_after_vs_pa - (hs_trap_pa + 44)),
        pp.csrrs(28, CSR_SEPC, 0),
        rv.ADDI(28, 28, 4),
        pp.csrrw(0, CSR_SEPC, 28),
        pp.sret(),
    ]
    img.write_words(hs_trap_pa, hs_trap)

    # M-mode setup -> drop to HS-mode at hs_code_pa.
    m_main = _m_prologue_and_pmp()
    m_main += load_const64(5, m_trap_pa)
    m_main.append(pp.csrrw(0, CSR_MTVEC, 5))
    m_main += load_const64(5, hs_trap_pa)
    m_main.append(pp.csrrw(0, CSR_STVEC, 5))
    # Delegate illegal(2), load/store mis(4,6), U/VS ecall(8,10), PF(12,13,15), GPF(20,21,23), virt(22) to HS!
    deleg = (1 << 2) | (1 << 4) | (1 << 6) | (1 << 8) | (1 << 10) | (1 << 12) | (1 << 13) | (1 << 15) | (1 << 20) | (1 << 21) | (1 << 22) | (1 << 23)
    m_main += load_const64(5, deleg)
    m_main.append(pp.csrrw(0, CSR_MEDELEG, 5))
    for r in (8, 9, 17, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27, 30, 31):
        m_main.append(rv.ADDI(r, 0, 0))
    m_main += load_const64(5, 1 << 11)
    m_main.append(pp.csrrw(0, CSR_MSTATUS, 5))
    m_main += load_const64(5, hs_code_pa)
    m_main.append(pp.csrrw(0, CSR_MEPC, 5))
    m_main.append(pp.mret())
    img.write_words(main_pa, m_main)

    # HS-mode tests:
    hs: list[int] = []
    hs += load_const64(5, g_pt.hgatp(vmid=3))
    hs.append(pp.csrrw(0, CSR_HGATP, 5))
    hs += load_const64(5, vs_pt.satp(asid=1))
    hs.append(pp.csrrw(0, CSR_VSATP, 5))
    hs.append(hfence_gvma(0, 0))
    hs.append(hfence_vvma(0, 0))

    # Set hstatus.SPVP = 1 (bit 8) -> VS effective privilege.
    hs += load_const64(5, 1 << 8)
    hs.append(pp.csrrw(0, CSR_HSTATUS, 5))

    # 1. HSV.B / H / W / D and HLV.B / BU / H / HU / W / WU / D on gva_data.
    hs += load_const64(10, gva_data)
    hs += load_const64(11, 0xFEDC_BA98_7654_3210)
    hs.append(hsv_d(11, 10))
    hs.append(hlv_d(8, 10))             # x8 = 0xFEDC_BA98_7654_3210
    hs += load_const64(12, 0x85)
    hs.append(hsv_b(12, 10))            # byte 0 = 0x85
    hs.append(hlv_b(9, 10))             # x9 = 0xFFFF_FFFF_FFFF_FF85 (signed)
    hs.append(hlv_bu(18, 10))           # x18 = 0x85 (unsigned)
    hs += load_const64(12, 0x8123)
    hs.append(rv.ADDI(13, 10, 2))
    hs.append(hsv_h(12, 13))            # half at +2 = 0x8123
    hs.append(hlv_h(19, 13))            # x19 = 0xFFFF_FFFF_FFFF_8123
    hs.append(hlv_hu(20, 13))           # x20 = 0x8123
    hs += load_const64(12, 0x8000_5678)
    hs.append(rv.ADDI(14, 10, 4))
    hs.append(hsv_w(12, 14))            # word at +4 = 0x8000_5678
    hs.append(hlv_w(21, 14))            # x21 = 0xFFFF_FFFF_8000_5678
    hs.append(hlv_wu(22, 14))           # x22 = 0x0000_0000_8000_5678

    # 2. HLVX.HU / HLVX.WU on execute-only page gva_xonly (R=0, X=1, MXR=0).
    hs += load_const64(15, gva_xonly)
    hs.append(hlvx_hu(6, 15))           # x6 = 0x8765 (zero-extended)
    hs.append(hlvx_wu(7, 15))           # x7 = 0x9ABC_8765 (zero-extended)

    # 3. HLV.HU on execute-only page -> Load PF (13), GVA=1; HLVX.HU on RW-only page -> Load PF (13), GVA=1.
    hs.append(hlv_hu(6, 15))            # TRAPS scause=13, stval=gva_xonly, GVA=1
    hs.append(hlvx_hu(6, 10))           # TRAPS scause=13, stval=gva_data, GVA=1

    # 4. Misaligned HLV.H (+1) -> Load Misaligned (4), GVA=1; HSV.W (+2) -> Store Misaligned (6), GVA=1.
    hs.append(rv.ADDI(16, 10, 1))
    hs.append(hlv_h(6, 16))             # TRAPS scause=4, GVA=1
    hs.append(hsv_w(12, 13))            # TRAPS scause=6, GVA=1

    # 5. G-stage faults: HSV.W on gva_ro -> Store GPF (23), htinst=0, GVA=1;
    #    HLV.D on gva_unmap_g -> Load GPF (21), htinst=0, GVA=1;
    #    HLV.D on gva_imp_gpf -> Load GPF (21), htinst=0x3000, GVA=1!
    hs += load_const64(16, gva_ro)
    hs.append(hsv_w(12, 16))            # TRAPS scause=23, htval=gpa_ro>>2, htinst=0, GVA=1
    hs += load_const64(16, gva_unmap_g)
    hs.append(hlv_d(6, 16))             # TRAPS scause=21, htval=gpa_unmapped>>2, htinst=0, GVA=1
    hs += load_const64(16, gva_imp_gpf)
    hs.append(hlv_d(6, 16))             # TRAPS scause=21, htinst=0x3000, GVA=1!

    # 6. SPVP=0 (VU-mode): gva_data (U=0) traps Load PF (13), gva_user (U=1) succeeds!
    hs.append(pp.csrrw(0, CSR_HSTATUS, 0))  # SPVP=0, HU=0
    hs.append(hlv_d(6, 10))                 # TRAPS scause=13, GVA=1
    hs += load_const64(16, gva_user)
    hs.append(hlv_d(6, 16))                 # x6 = 0x5566_7788_99AA_BBCC

    # 7. Drop to U-mode (V=0, SPP=0) with HU=0 -> HLV.W traps Illegal (2), GVA=0!
    #    Then HS sets HU=1 (bit 9) and SPVP=1 (bit 8) -> U-mode HLV.W succeeds!
    hs.append(pp.csrrw(0, CSR_SSTATUS, 0))  # SPP=0 (U-mode)
    hs += load_const64(5, u_code_pa)
    hs.append(pp.csrrw(0, CSR_SEPC, 5))
    hs.append(pp.sret())
    img.write_words(hs_code_pa, hs)

    # U-mode test block: runs twice (1st with HU=0 -> traps cause=2; 2nd with HU=1 -> succeeds), then ecall (8).
    u_code = [
        hlv_w(7, 10),                   # 1st pass: Illegal (2), GVA=0; 2nd pass: succeeds!
        rv.ECALL(),
    ]
    img.write_words(u_code_pa, u_code)

    # HS after U-mode: if a7(x17)==0, set HU=1|SPVP=1 and re-enter U-mode; else launch VS-mode to test V=1 Virtual Insn (22).
    hs_after_u: list[int] = []
    hs_after_u.append(rv.BNE(17, 0, 28))
    hs_after_u.append(rv.ADDI(17, 0, 1))
    hs_after_u += load_const64(5, (1 << 9) | (1 << 8))  # HU=1, SPVP=1 (2 insns: ADDI 0x300)
    hs_after_u.append(pp.csrrw(0, CSR_HSTATUS, 5))
    hs_after_u.append(pp.csrrw(0, CSR_SSTATUS, 0))      # SPP=0 (U-mode)
    hs_after_u += load_const64(5, u_code_pa)
    hs_after_u.append(pp.csrrw(0, CSR_SEPC, 5))
    hs_after_u.append(pp.sret())
    # Patch exact branch offset to VS launch!
    vs_launch_off = len(hs_after_u) * 4
    hs_after_u[0] = rv.BNE(17, 0, vs_launch_off)
    # Launch VS-mode (hstatus.SPV=1|SPVP=1, sstatus.SPP=1, sepc=gva_code)
    hs_after_u += load_const64(5, (1 << 7) | (1 << 8))
    hs_after_u.append(pp.csrrw(0, CSR_HSTATUS, 5))
    hs_after_u += load_const64(5, 1 << 8)
    hs_after_u.append(pp.csrrw(0, CSR_SSTATUS, 5))
    hs_after_u += load_const64(5, gva_code)
    hs_after_u.append(pp.csrrw(0, CSR_SEPC, 5))
    hs_after_u.append(pp.sret())
    img.write_words(hs_after_u_pa, hs_after_u)

    # Guest VS-mode code: execute HLV.W (MUST trap cause=22 Virtual Insn, stval=insn, GVA=0), then VS ecall (10).
    vs_code = [
        hlv_w(6, 10),
        rv.ECALL(),
    ]
    img.write_words(spa_guest_base + 0x1000, vs_code)

    # HS after VS-mode: restore SPVP=1 and ecall (9) to M-mode for M-mode HLV.D test + halt!
    hs_after_vs: list[int] = []
    hs_after_vs += load_const64(5, 1 << 8)
    hs_after_vs.append(pp.csrrw(0, CSR_HSTATUS, 5))
    hs_after_vs.append(rv.ECALL())
    img.write_words(hs_after_vs_pa, hs_after_vs)
    return bytes(img.buf)


def build_zbc_zfh_zfbfmin_suite() -> bytes:
    """Zbc (clmul/clmulr/clmulh), full Zfh FP16 + Zfa FP16, and Zfbfmin BF16 Spike tandem suite."""
    img = ImageBuilder()
    main_pa = BASE_ADDR + 0x100
    data_pa = BASE_ADDR + 0x10000
    img.write_words(BASE_ADDR, [rv.JAL(0, main_pa - BASE_ADDR), rv.EBREAK()])

    w: list[int] = [
        rv.ADDI(5, 0, 0),
        rv.ADDI(10, 0, 0),
        rv.ADDI(11, 0, 0),
    ]
    w += load_const64(28, HALT_ADDR)
    w.append(pp.csrrw(0, CSR_MTVEC, 28))
    # Enable mstatus.FS = Initial (0x2000).
    w.append(rv.LUI(5, 0x2000))
    w.append(pp.csrrs(0, CSR_MSTATUS, 5))
    w += load_const64(8, data_pa)

    # 1. Zbc carry-less multiply across mixed, MSB-set, zero, and identity operands.
    for a_val, b_val in (
        (0x1234_5678_9ABC_DEF1, 0xFEDC_BA98_7654_3211),
        (0x8000_0000_0000_0001, 0x8000_0000_0000_0001),
        (0x5555_AAAA_3333_CCCC, 0),
        (0x5555_AAAA_3333_CCCC, 1),
    ):
        w += load_const64(10, a_val)
        w += load_const64(11, b_val)
        w.append(clmul(12, 10, 11))
        w.append(clmulr(13, 10, 11))
        w.append(clmulh(14, 10, 11))

    # 2. Zfa FP16 FLI.H + Zfh FP16 arithmetic, FMA, div, sqrt, sign-inject, min/max, cmp, classify.
    w += [
        fli_h(0, 0),     # -1.0h
        fli_h(1, 1),     # min normal
        fli_h(2, 12),    # 0.5h
        fli_h(3, 16),    # 1.0h
        fli_h(4, 18),    # 1.5h
        fli_h(5, 20),    # 2.0h
        fli_h(6, 22),    # 3.0h
        fli_h(7, 30),    # +inf
        fli_h(8, 31),    # qNaN
        fadd_h(9, 3, 4),
        fsub_h(10, 6, 4),
        fmul_h(11, 4, 6),
        fdiv_h(12, 6, 5),
        fdiv_h(13, 3, 6, rm=1),        # RTZ: 1/3
        fdiv_h(14, 3, 6, rm=2),        # RDN: 1/3
        fdiv_h(15, 3, 6, rm=3),        # RUP: 1/3
        fsqrt_h(16, 5),                # sqrt(2)
        fsqrt_h(17, 0),                # sqrt(-1) -> qNaN + NV
        fmadd_h(18, 4, 5, 6),
        fmsub_h(19, 6, 4, 2),
        fnmsub_h(20, 5, 4, 3),
        fnmadd_h(21, 3, 2, 0),
        fsgnj_h(22, 4, 0),             # -1.5h
        fsgnjn_h(23, 4, 0),            # +1.5h
        fsgnjx_h(24, 22, 0),           # +1.5h
        fmin_h(25, 3, 8),
        fmax_h(26, 3, 8),
        fminm_h(27, 3, 8),             # Zfa: qNaN propagates
        fmaxm_h(28, 3, 6),             # Zfa: 3.0h
        fround_h(29, 4, rm=0),         # Zfa: round(1.5, RNE) = 2.0
        froundnx_h(30, 4, rm=1),       # Zfa: roundnx(1.5, RTZ) = 1.0 + NX
        feq_h(15, 4, 4),
        flt_h(16, 3, 4),
        fle_h(17, 6, 4),
        fleq_h(18, 3, 8),              # Zfa quiet compare vs qNaN -> 0, no NV
        fltq_h(19, 3, 4),              # Zfa quiet compare -> 1
        fclass_h(20, 1),               # pos normal
        fclass_h(21, 7),               # +inf
        fclass_h(22, 8),               # qNaN
    ]
    # Subnormal, -0.0, and sNaN FP16 via fmv.h.x + fclass.h + int/fp conversions + flh/fsh.
    w += load_const64(5, 0x0200)       # pos subnormal FP16
    w.append(fpx.encode("fmv.h.x", 25, 5))
    w.append(fclass_h(23, 25))
    w += load_const64(5, 0x8000)       # -0.0h
    w.append(fpx.encode("fmv.h.x", 26, 5))
    w.append(fclass_h(24, 26))
    w += load_const64(5, 0x7C01)       # sNaN FP16
    w.append(fpx.encode("fmv.h.x", 27, 5))
    w.append(fclass_h(25, 27))
    w += [
        fcvt_w_h(15, 18),
        fcvt_wu_h(16, 18),
        fcvt_l_h(17, 22),
        fcvt_lu_h(18, 12),
        rv.ADDI(5, 0, -27),
        rv.ADDI(6, 0, 513),
        fcvt_h_w(28, 5),
        fcvt_h_wu(29, 6),
        fcvt_h_l(30, 5),
        fcvt_h_lu(31, 6),
        fpx.encode("fcvt.s.h", 1, 28),
        fpx.encode("fcvt.h.s", 2, 1),
        fpx.encode("fcvt.d.h", 3, 29),
        fpx.encode("fcvt.h.d", 4, 3),
        fpx.encode("fmv.x.h", 19, 2),
        fpx.encode("fsh", 28, 8, 0),
        fpx.encode("flh", 5, 8, 0),
    ]

    # 3. Zfbfmin: fcvt.bf16.s and fcvt.s.bf16 (normal, tie-to-even, subnormal, overflow, -0.0, sNaN).
    bf_cases = (
        0x3FC0_0000,  # 1.5f exact -> 0x3fc0
        0x3F80_8000,  # tie to even -> 0x3f80
        0x3F81_8000,  # tie to even -> 0x3f82
        0x3F80_8001,  # above half -> 0x3f81
        0x0040_0000,  # subnormal bf16 -> 0x0040
        0x7F7F_C000,  # overflow to +inf -> 0x7f80 (OF|NX)
        0x8000_0000,  # -0.0f -> 0x8000
        0x7F80_0001,  # sNaN -> 0x7fc0 (NV)
    )
    for bits in bf_cases:
        w += load_const64(5, bits)
        w.append(fpx.encode("fmv.w.x", 10, 5))
        w.append(fcvt_bf16_s(11, 10))
        w.append(fcvt_s_bf16(12, 11))
        w.append(fpx.encode("fmv.x.h", 13, 11))
        w.append(fpx.encode("fmv.x.w", 14, 12))

    # Non-canonical NaN-box input to fcvt.s.bf16 (FP32 boxed, upper 48 bits != all 1s -> qNaN).
    w += load_const64(5, 0x3F80_0000)
    w.append(fpx.encode("fmv.w.x", 10, 5))
    w.append(fcvt_s_bf16(12, 10))
    w.append(fpx.encode("fmv.x.w", 14, 12))

    # Read accrued fflags, frm, fcsr, and mstatus (verify FS=Dirty).
    w += [
        pp.csrrs(20, 0x001, 0),
        pp.csrrs(21, 0x002, 0),
        pp.csrrs(22, 0x003, 0),
        pp.csrrs(23, CSR_MSTATUS, 0),
    ]
    w.append(rv.JAL(0, HALT_ADDR - (main_pa + len(w) * 4)))
    img.write_words(main_pa, w)
    return bytes(img.buf)


def build_zicbo_zawrs_suite() -> bytes:
    """Zicbom (cbo.inval/clean/flush), Zicboz (cbo.zero 64B + perm), and Zawrs (wrs.nto/sto + TW/VTW)."""
    img = ImageBuilder()
    pm = mmu.PhysMem()
    h_alloc = mmu.FrameAllocator(BASE_ADDR + 0x40000, BASE_ADDR + 0x80000)

    # Host physical data pages.
    pa_m_cbo = BASE_ADDR + 0x20000
    pa_rw = BASE_ADDR + 0x21000
    pa_ro = BASE_ADDR + 0x22000
    pa_xonly = BASE_ADDR + 0x23000
    pa_res = BASE_ADDR + 0x24000
    for pa in (pa_m_cbo, pa_rw):
        for off in range(0, 128, 8):
            img.write_u64(pa + off, 0xA5A5_5A5A_0000_0000 | off)
    img.write_u64(pa_ro, 0x1122_3344_5566_7788)
    img.write_u64(pa_xonly, 0x0000_0013_0000_0013)
    img.write_u64(pa_res, 0xDEAD_BEEF_CAFE_BABE)

    # Guest physical layout (GPA 0..0xFFFF -> SPA 0x8001_0000..0x8001_FFFF).
    spa_guest = BASE_ADDR + 0x10000
    gpa_base = 0x0000_0000
    gpa_code = 0x0000_1000
    gpa_rw = 0x0000_2000
    gpa_ro = 0x0000_3000
    for off in range(0, 128, 8):
        img.write_u64(spa_guest + gpa_rw + off, 0x55AA_1234_0000_0000 | off)
    img.write_u64(spa_guest + gpa_ro, 0xCAFE_BABE_1111_2222)

    # Host Sv48 table.
    va_rw = 0xFFFF_C000_0001_0000
    va_ro = 0xFFFF_C000_0001_1000
    va_xonly = 0xFFFF_C000_0001_2000
    va_res = 0xFFFF_C000_0001_3000
    pt_hs = mmu.PageTableBuilder(pm, mmu.SV48, h_alloc)
    pt_hs.map_range(BASE_ADDR, BASE_ADDR, 0x10000, mmu.PAGE_4K, "RWXGAD")
    pt_hs.map(va_rw, pa_rw, mmu.PAGE_4K, "RWAD")
    pt_hs.map(va_ro, pa_ro, mmu.PAGE_4K, "RAD")
    pt_hs.map(va_xonly, pa_xonly, mmu.PAGE_4K, "XAD")
    pt_hs.map(va_res, pa_res, mmu.PAGE_4K, "RWAD")

    # Guest Sv48x4 (G-stage) + Sv48 (VS-stage).
    g_pt = mmu.PageTableBuilder(pm, mmu.SV48X4, h_alloc)
    g_pt.map_range(gpa_base, spa_guest, 0x10000, mmu.PAGE_4K, "RWXUAD")
    g_view = mmu.GuestPhysView(pm, g_pt)
    g_alloc = mmu.FrameAllocator(gpa_base + 0x4000, gpa_base + 0xF000)
    vs_pt = mmu.PageTableBuilder(g_view, mmu.SV48, g_alloc)

    gva_code = 0xFFFF_C000_0000_1000
    gva_rw = 0xFFFF_C000_0000_2000
    gva_ro = 0xFFFF_C000_0000_3000
    vs_pt.map(gva_code, gpa_code, mmu.PAGE_4K, "RXAD")
    vs_pt.map(gva_rw, gpa_rw, mmu.PAGE_4K, "RWAD")
    vs_pt.map(gva_ro, gpa_ro, mmu.PAGE_4K, "RAD")
    img.load_physmem(pm)

    main_pa = BASE_ADDR + 0x200
    m_trap_pa = BASE_ADDR + 0x40
    hs_trap_pa = BASE_ADDR + 0x100
    m_svc_pa = BASE_ADDR + 0x600
    hs_code_pa = BASE_ADDR + 0x1000
    hs_after_vs_pa = BASE_ADDR + 0x1600

    img.write_words(BASE_ADDR, [rv.JAL(0, main_pa - BASE_ADDR), rv.EBREAK()])

    # M-mode trap handler: S-ECALL (9) -> m_svc_pa; else count in s9(x25), mcause in s10(x26), skip 4B.
    m_trap = [
        pp.csrrs(28, CSR_MCAUSE, 0),
        rv.ADDI(29, 0, 9),
        rv.BNE(28, 29, 8),
        rv.JAL(0, m_svc_pa - (m_trap_pa + 12)),
        rv.ADDI(25, 25, 1),
        rv.ADDI(26, 28, 0),
        pp.csrrs(27, CSR_MTVAL, 0),
        pp.csrrs(29, CSR_MEPC, 0),
        rv.ADDI(29, 29, 4),
        pp.csrrw(0, CSR_MEPC, 29),
        pp.mret(),
    ]
    img.write_words(m_trap_pa, m_trap)

    # M-mode service routine: a7==0 -> HALT; a7==1 -> menvcfg=a0, mstatus.TW=a1 (bit 21), mepc+=4, mret.
    m_svc: list[int] = [
        rv.BNE(17, 0, 8),
        rv.JAL(0, HALT_ADDR - (m_svc_pa + 4)),
        pp.csrrw(0, CSR_MENVCFG, 10),
    ]
    m_svc += load_const64(28, 1 << 21)
    m_svc += [
        pp.csrrc(0, CSR_MSTATUS, 28),
        pp.csrrs(0, CSR_MSTATUS, 11),
        pp.csrrs(29, CSR_MEPC, 0),
        rv.ADDI(29, 29, 4),
        pp.csrrw(0, CSR_MEPC, 29),
        pp.mret(),
    ]
    img.write_words(m_svc_pa, m_svc)

    # HS-mode trap handler: records count (x25), scause (x26), stval (x27); VS-ECALL (10) -> hs_after_vs_pa.
    hs_trap = [
        rv.ADDI(25, 25, 1),
        pp.csrrs(26, CSR_SCAUSE, 0),
        pp.csrrs(27, CSR_STVAL, 0),
        rv.ADDI(28, 0, 10),
        rv.BNE(26, 28, 8),
        rv.JAL(0, hs_after_vs_pa - (hs_trap_pa + 20)),
        pp.csrrs(28, CSR_SEPC, 0),
        rv.ADDI(28, 28, 4),
        pp.csrrw(0, CSR_SEPC, 28),
        pp.sret(),
    ]
    img.write_words(hs_trap_pa, hs_trap)

    # M-mode main: M-mode CBO + Zawrs checks, then enter HS-mode with Sv48 enabled.
    m_main = _m_prologue_and_pmp()
    m_main += load_const64(5, m_trap_pa)
    m_main.append(pp.csrrw(0, CSR_MTVEC, 5))
    m_main += load_const64(5, hs_trap_pa)
    m_main.append(pp.csrrw(0, CSR_STVEC, 5))
    # Delegate VS-ECALL (10), Store PF (15), Virtual Insn (22) to HS-mode; keep Illegal (2) in M-mode!
    m_main += load_const64(5, (1 << 10) | (1 << 15) | (1 << 22))
    m_main.append(pp.csrrw(0, CSR_MEDELEG, 5))
    for r in (8, 9, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27):
        m_main.append(rv.ADDI(r, 0, 0))

    # M-mode cbo.zero at pa_m_cbo + 24 -> zeros [0..63], preserves [64..71]!
    m_main += load_const64(6, pa_m_cbo)
    m_main.append(rv.ADDI(7, 6, 24))
    m_main.append(cbo_zero(7))
    m_main.append(rv.LD(18, 6, 0))
    m_main.append(rv.LD(19, 6, 24))
    m_main.append(rv.LD(20, 6, 56))
    m_main.append(rv.LD(21, 6, 64))
    m_main.append(cbo_clean(7))
    m_main.append(cbo_flush(7))
    m_main.append(cbo_inval(7))
    # M-mode Zawrs without reservation, with LR reservation, and after SC.
    m_main.append(wrs_nto())
    m_main.append(wrs_sto())
    m_main.append(lr_d(22, 6))
    m_main.append(wrs_sto())
    m_main.append(sc_d(23, 21, 6))
    m_main.append(wrs_nto())

    # Start HS-mode with menvcfg = PBMTE only (CBZE=CBCFE=CBIE=0) to test Illegal (2) gating!
    m_main += load_const64(5, pt_hs.satp(asid=1))
    m_main.append(pp.csrrw(0, CSR_SATP, 5))
    m_main.append(sfence_vma(0, 0))
    m_main += load_const64(5, 1 << 11)
    m_main.append(pp.csrrw(0, CSR_MSTATUS, 5))
    m_main += load_const64(5, hs_code_pa)
    m_main.append(pp.csrrw(0, CSR_MEPC, 5))
    m_main.append(pp.mret())
    img.write_words(main_pa, m_main)

    # HS-mode tests at hs_code_pa:
    hs: list[int] = []
    # 1. With menvcfg CBZE=CBCFE=CBIE=0, all four CBO ops trap Illegal (2) to M-mode!
    hs += load_const64(12, va_rw)
    hs += load_const64(13, va_ro)
    hs += load_const64(14, va_xonly)
    hs += load_const64(15, va_res)
    hs.append(cbo_zero(12))            # Illegal (2)
    hs.append(cbo_clean(12))           # Illegal (2)
    hs.append(cbo_flush(12))           # Illegal (2)
    hs.append(cbo_inval(12))           # Illegal (2)

    # 2. Ask M-mode to enable CBZE|CBCFE|CBIE=3 (0xF0) + PBMTE (1<<62), TW=0.
    hs.append(rv.ADDI(17, 0, 1))
    hs += load_const64(10, (1 << 62) | 0xF0)
    hs.append(rv.ADDI(11, 0, 0))
    hs.append(rv.ECALL())

    # 3. HS-mode cbo.zero at va_rw + 24 -> zeros [0..63], preserves [64..71].
    hs.append(rv.ADDI(6, 12, 24))
    hs.append(cbo_zero(6))
    hs.append(rv.LD(18, 12, 0))
    hs.append(rv.LD(19, 12, 56))
    hs.append(rv.LD(20, 12, 64))

    # 4. CBO permission checks: RO page -> cbo.zero Store PF (15), cbo.clean/flush/inval OK!
    #    X-only page (MXR=0) -> cbo.clean/flush/inval Store PF (15)!
    hs.append(cbo_zero(13))            # Store PF (15), stval=va_ro
    hs.append(cbo_clean(13))           # OK
    hs.append(cbo_flush(13))           # OK
    hs.append(cbo_inval(13))           # OK
    hs.append(cbo_clean(14))           # Store PF (15), stval=va_xonly
    hs.append(cbo_flush(14))           # Store PF (15), stval=va_xonly
    hs.append(cbo_inval(14))           # Store PF (15), stval=va_xonly

    # 5. HS-mode Zawrs with TW=0 (passes), then TW=1 (LR + wrs.nto -> Illegal 2; LR + wrs.sto -> OK!).
    hs.append(wrs_nto())
    hs.append(wrs_sto())
    hs.append(lr_d(6, 15))
    hs.append(wrs_nto())
    hs.append(sc_d(7, 6, 15))
    hs.append(rv.ADDI(17, 0, 1))
    hs += load_const64(10, (1 << 62) | 0xF0)
    hs += load_const64(11, 1 << 21)    # mstatus.TW = 1
    hs.append(rv.ECALL())
    hs.append(lr_d(6, 15))
    hs.append(wrs_nto())               # Illegal (2) to M-mode!
    hs.append(lr_d(6, 15))
    hs.append(wrs_sto())               # Retires cleanly!

    # 6. Clear TW=0, setup Sv48x4 + Sv48, enter VS-mode round 0 (s0=0): henvcfg=0, VTW=1!
    hs.append(rv.ADDI(17, 0, 1))
    hs += load_const64(10, (1 << 62) | 0xF0)
    hs.append(rv.ADDI(11, 0, 0))
    hs.append(rv.ECALL())
    hs += load_const64(5, g_pt.hgatp(vmid=4))
    hs.append(pp.csrrw(0, CSR_HGATP, 5))
    hs += load_const64(5, vs_pt.satp(asid=2))
    hs.append(pp.csrrw(0, CSR_VSATP, 5))
    hs.append(hfence_gvma(0, 0))
    hs.append(hfence_vvma(0, 0))
    hs.append(pp.csrrw(0, CSR_HENVCFG, 0))
    hs.append(rv.ADDI(8, 0, 0))        # s0 = round 0
    # hstatus: SPV=1 (bit 7) | VTW=1 (bit 21)
    hs += load_const64(5, (1 << 7) | (1 << 21))
    hs.append(pp.csrrw(0, CSR_HSTATUS, 5))
    hs += load_const64(5, 1 << 8)      # sstatus.SPP = 1 (VS-mode)
    hs.append(pp.csrrw(0, CSR_SSTATUS, 5))
    hs += load_const64(5, gva_code)
    hs.append(pp.csrrw(0, CSR_SEPC, 5))
    hs.append(pp.sret())
    img.write_words(hs_code_pa, hs)

    # HS after VS-mode return (s0 tracks round 0 -> 1 -> 2 -> exit):
    # Round 0 done: enable henvcfg = 0xF0, keep VTW=0, enter VS round 1 (CBO + wrs succeed).
    # Round 1 done: ask M-mode for menvcfg = PBMTE only (CBO=0) & TW=1, keep henvcfg=0xF0 & VTW=1, enter VS round 2 (M-mode Illegal 2 beats Virtual 22!).
    # Round 2 done: restore TW=0, exit to M-mode HALT!
    ha: list[int] = []
    ha.append(rv.BNE(8, 0, 0))         # patched -> round1_check
    # Transition 0 -> 1:
    ha.append(rv.ADDI(8, 0, 1))
    ha += load_const64(5, 0xF0)        # henvcfg: CBZE|CBCFE|CBIE=3
    ha.append(pp.csrrw(0, CSR_HENVCFG, 5))
    ha += load_const64(5, 1 << 7)      # hstatus: SPV=1, VTW=0
    ha.append(pp.csrrw(0, CSR_HSTATUS, 5))
    ha += load_const64(5, 1 << 8)
    ha.append(pp.csrrw(0, CSR_SSTATUS, 5))
    ha += load_const64(5, gva_code)
    ha.append(pp.csrrw(0, CSR_SEPC, 5))
    ha.append(pp.sret())

    p1_off = len(ha) * 4
    ha[0] = rv.BNE(8, 0, p1_off)
    p1_br_idx = len(ha)
    ha.append(rv.ADDI(5, 0, 1))
    ha.append(rv.BNE(8, 5, 0))         # patched -> round2_done
    # Transition 1 -> 2: menvcfg CBO=0 + TW=1 while henvcfg CBO=0xF0 + VTW=1!
    ha.append(rv.ADDI(8, 0, 2))
    ha.append(rv.ADDI(17, 0, 1))
    ha += load_const64(10, 1 << 62)    # menvcfg: CBZE=CBCFE=CBIE=0
    ha += load_const64(11, 1 << 21)    # mstatus.TW = 1
    ha.append(rv.ECALL())
    ha += load_const64(5, (1 << 7) | (1 << 21))  # SPV=1, VTW=1
    ha.append(pp.csrrw(0, CSR_HSTATUS, 5))
    ha += load_const64(5, 1 << 8)
    ha.append(pp.csrrw(0, CSR_SSTATUS, 5))
    ha += load_const64(5, gva_code)
    ha.append(pp.csrrw(0, CSR_SEPC, 5))
    ha.append(pp.sret())

    p2_off = (len(ha) - (p1_br_idx + 1)) * 4
    ha[p1_br_idx + 1] = rv.BNE(8, 5, p2_off)
    # Round 2 done -> exit to M-mode HALT!
    ha.append(rv.ADDI(17, 0, 0))
    ha.append(rv.ECALL())
    img.write_words(hs_after_vs_pa, ha)

    # Guest VS-mode code at gva_code:
    # - Round 0 (s0=0): henvcfg=0, VTW=1, menvcfg=0xF0, TW=0 -> CBOs & LR+wrs.nto trap Virtual (22); LR+wrs.sto OK!
    # - Round 1 (s0=1): henvcfg=0xF0, VTW=0 -> cbo.zero zeros 64B block, clean/flush/inval & wrs.nto OK, cbo.zero RO -> Store PF (15)!
    # - Round 2 (s0=2): menvcfg CBO=0, TW=1, henvcfg=0xF0, VTW=1 -> cbo.zero & LR+wrs.nto trap Illegal (2) to M-mode!
    vs: list[int] = []
    vs += load_const64(12, gva_rw)
    vs += load_const64(13, gva_ro)
    vs.append(rv.ADDI(6, 12, 24))
    vs.append(cbo_zero(6))             # Ph0: Virt(22); Ph1: zeroes 64B; Ph2: Illegal(2)
    vs.append(cbo_clean(12))           # Ph0: Virt(22); Ph1: OK;         Ph2: Illegal(2)
    vs.append(cbo_flush(12))           # Ph0: Virt(22); Ph1: OK;         Ph2: Illegal(2)
    vs.append(cbo_inval(12))           # Ph0: Virt(22); Ph1: OK;         Ph2: Illegal(2)
    vs.append(rv.LD(18, 12, 0))
    vs.append(rv.LD(19, 12, 56))
    vs.append(rv.LD(20, 12, 64))
    vs.append(cbo_zero(13))            # Ph0: Virt(22); Ph1: StorePF(15); Ph2: Illegal(2)
    vs.append(lr_d(7, 12))
    vs.append(wrs_nto())               # Ph0: Virt(22); Ph1: OK;         Ph2: Illegal(2)
    vs.append(lr_d(7, 12))
    vs.append(wrs_sto())               # Always OK!
    vs.append(rv.ECALL())              # VS-ECALL (10) -> hs_after_vs_pa
    img.write_words(spa_guest + gpa_code, vs)
    return bytes(img.buf)


def build_smstateen_hpm_h_ext_suite() -> bytes:
    """Smstateen/Sstateen, Zihpm/Sscofpmf/LCOFI, mip.SEIP RMW, hgeie/hgeip, HUPMM, Sv39x4 & VS IRQs."""
    img = ImageBuilder()
    pm = mmu.PhysMem()
    h_alloc = mmu.FrameAllocator(BASE_ADDR + 0x40000, BASE_ADDR + 0x80000)

    # Guest physical layout (Sv39x4 G-stage + Sv39 VS-stage).
    spa_guest = BASE_ADDR + 0x10000
    gpa_base = 0x0000_0000
    gpa_vs_code = 0x0000_1000
    gpa_vs_trap = 0x0000_2000
    gpa_user = 0x0000_3000
    gpa_xonly_u = 0x0000_4000
    img.write_u64(spa_guest + gpa_user, 0x1357_9BDF_2468_ACE0)
    img.write_u64(spa_guest + gpa_xonly_u, 0x0000_0000_89AB_CDEF)

    g_pt = mmu.PageTableBuilder(pm, mmu.SV39X4, h_alloc)
    g_pt.map_range(gpa_base, spa_guest, 0x10000, mmu.PAGE_4K, "RWXUAD")
    g_view = mmu.GuestPhysView(pm, g_pt)
    g_alloc = mmu.FrameAllocator(gpa_base + 0x5000, gpa_base + 0xF000)
    vs_pt = mmu.PageTableBuilder(g_view, mmu.SV39, g_alloc)

    # Canonical Sv39 guest VAs.
    gva_vs_code = 0xFFFF_FFC0_0000_1000
    gva_vs_trap = 0xFFFF_FFC0_0000_2000
    gva_user = 0xFFFF_FFC0_0000_3000
    gva_xonly_u = 0xFFFF_FFC0_0000_4000
    gva_unmapped = 0xFFFF_FFC0_0000_9000

    vs_pt.map(gva_vs_code, gpa_vs_code, mmu.PAGE_4K, "RXAD")
    vs_pt.map(gva_vs_trap, gpa_vs_trap, mmu.PAGE_4K, "RXAD")
    vs_pt.map(gva_user, gpa_user, mmu.PAGE_4K, "RWUAD")
    vs_pt.map(gva_xonly_u, gpa_xonly_u, mmu.PAGE_4K, "XUAD")
    img.load_physmem(pm)

    main_pa = BASE_ADDR + 0x200
    m_trap_pa = BASE_ADDR + 0x40
    hs_trap_pa = BASE_ADDR + 0x100
    m_svc_pa = BASE_ADDR + 0x700
    hs_code_pa = BASE_ADDR + 0x1000
    u_code_pa = BASE_ADDR + 0x1700
    hs_after_u_pa = BASE_ADDR + 0x1800
    hs_after_vs_pa = BASE_ADDR + 0x1A00

    img.write_words(BASE_ADDR, [rv.JAL(0, main_pa - BASE_ADDR), rv.EBREAK()])

    # M-mode trap handler: S-ECALL (9) -> m_svc_pa; else count in s9(x25), mcause in s10(x26), skip 4B.
    m_trap = [
        pp.csrrs(28, CSR_MCAUSE, 0),
        rv.ADDI(29, 0, 9),
        rv.BNE(28, 29, 8),
        rv.JAL(0, m_svc_pa - (m_trap_pa + 12)),
        rv.ADDI(25, 25, 1),
        rv.ADDI(26, 28, 0),
        pp.csrrs(27, CSR_MTVAL, 0),
        pp.csrrs(29, CSR_MEPC, 0),
        rv.ADDI(29, 29, 4),
        pp.csrrw(0, CSR_MEPC, 29),
        pp.mret(),
    ]
    img.write_words(m_trap_pa, m_trap)

    # M-mode service routine:
    # a7==0 -> HALT
    # a7==1 -> mstateen0=a0, mcounteren=a1, mepc+=4, mret
    # a7==2 -> trigger delegated S-mode LCOFI (bit 13) right on MRET to S-mode (set mstatus.SIE=1), mepc+=4, mret
    m_svc: list[int] = [
        rv.BNE(17, 0, 8),
        rv.JAL(0, HALT_ADDR - (m_svc_pa + 4)),
        rv.ADDI(28, 0, 1),
        rv.BNE(17, 28, 28),
        pp.csrrw(0, CSR_MSTATEEN0, 10),
        pp.csrrw(0, CSR_MCOUNTEREN, 11),
        pp.csrrs(29, CSR_MEPC, 0),
        rv.ADDI(29, 29, 4),
        pp.csrrw(0, CSR_MEPC, 29),
        pp.mret(),
    ]
    # a7==2: LCOFI delivery to HS-mode on MRET
    m_svc += load_const64(28, 0x2000)
    m_svc += [
        pp.csrrs(0, CSR_MIDELEG, 28),
        pp.csrrs(0, CSR_MIE, 28),
        pp.csrrs(0, CSR_MIP, 28),
        rv.ADDI(28, 0, 2),             # mstatus.SIE = 1
        pp.csrrs(0, CSR_MSTATUS, 28),
        pp.csrrs(29, CSR_MEPC, 0),
        rv.ADDI(29, 29, 4),
        pp.csrrw(0, CSR_MEPC, 29),
        pp.mret(),
    ]
    img.write_words(m_svc_pa, m_svc)

    # HS-mode trap handler:
    # - scause == (1<<63)|13 (LCOFI): record scause in s6(x22), clear sip.LCOFIP, sret (same sepc!)
    # - scause == 8 (U-ECALL): jump to hs_after_u_pa
    # - scause == 10 (VS-ECALL): jump to hs_after_vs_pa
    # - else (Virtual 22, Load PF 13): count in s9(x25), scause in s10(x26), stval in s11(x27), sepc+=4, sret.
    hs_trap: list[int] = [
        pp.csrrs(28, CSR_SCAUSE, 0),
    ]
    hs_trap += load_const64(29, (1 << 63) | 13)
    br_not_lcofi = len(hs_trap)
    hs_trap.append(rv.BNE(28, 29, 0))  # patched below
    hs_trap.append(rv.ADDI(22, 28, 0))
    hs_trap += load_const64(29, 0x2000)
    hs_trap.append(pp.csrrc(0, CSR_SIP, 29))
    hs_trap.append(pp.sret())
    hs_trap[br_not_lcofi] = rv.BNE(28, 29, (len(hs_trap) - br_not_lcofi) * 4)

    hs_trap.append(rv.ADDI(25, 25, 1))
    hs_trap.append(rv.ADDI(26, 28, 0))
    hs_trap.append(pp.csrrs(27, CSR_STVAL, 0))
    hs_trap.append(rv.ADDI(29, 0, 8))
    hs_trap.append(rv.BNE(28, 29, 8))
    hs_trap.append(rv.JAL(0, hs_after_u_pa - (hs_trap_pa + len(hs_trap) * 4)))
    hs_trap.append(rv.ADDI(29, 0, 10))
    hs_trap.append(rv.BNE(28, 29, 8))
    hs_trap.append(rv.JAL(0, hs_after_vs_pa - (hs_trap_pa + len(hs_trap) * 4)))
    hs_trap += [
        pp.csrrs(29, CSR_SEPC, 0),
        rv.ADDI(29, 29, 4),
        pp.csrrw(0, CSR_SEPC, 29),
        pp.sret(),
    ]
    img.write_words(hs_trap_pa, hs_trap)

    # M-mode main: exercise Smstateen, HPM/Sscofpmf, mip.SEIP RMW, hgeie/hgeip, then drop to HS-mode.
    m_main = _m_prologue_and_pmp()
    m_main += load_const64(5, m_trap_pa)
    m_main.append(pp.csrrw(0, CSR_MTVEC, 5))
    m_main += load_const64(5, hs_trap_pa)
    m_main.append(pp.csrrw(0, CSR_STVEC, 5))
    # Delegate U-ECALL (8), VS-ECALL (10), Load PF (13), Virtual Insn (22) to HS-mode; keep Illegal (2) in M-mode!
    m_main += load_const64(5, (1 << 8) | (1 << 10) | (1 << 13) | (1 << 22))
    m_main.append(pp.csrrw(0, CSR_MEDELEG, 5))
    for r in (8, 9, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27):
        m_main.append(rv.ADDI(r, 0, 0))

    # 1. Smstateen0..3 & hstateen0..3 & sstateen0..3 read/write (exact Spike+RTL shared bits).
    m_main += load_const64(5, 0xC000_0000_0000_0000)
    m_main.append(pp.csrrw(0, CSR_MSTATEEN0, 5))
    m_main.append(pp.csrrs(18, CSR_MSTATEEN0, 0))
    m_main += load_const64(5, 0x8000_0000_0000_0000)
    for addr in (CSR_MSTATEEN1, CSR_MSTATEEN2, CSR_MSTATEEN3, CSR_HSTATEEN1, CSR_HSTATEEN2, CSR_HSTATEEN3):
        m_main.append(pp.csrrw(0, addr, 5))
        m_main.append(pp.csrrs(18, addr, 0))
    m_main += load_const64(5, 0xC000_0000_0000_0000)
    m_main.append(pp.csrrw(0, CSR_HSTATEEN0, 5))
    m_main.append(pp.csrrs(18, CSR_HSTATEEN0, 0))
    for addr in (CSR_SSTATEEN0, CSR_SSTATEEN1, CSR_SSTATEEN2, CSR_SSTATEEN3):
        m_main.append(pp.csrrw(0, addr, 0))
        m_main.append(pp.csrrs(18, addr, 0))

    # 2. Zihpm + Sscofpmf: mcountinhibit, mcounteren, hcounteren, scounteren, mhpmevent3..10, mhpmcounter3..10, scountovf.
    m_main += load_const64(5, 0x7FD)
    m_main.append(pp.csrrw(0, CSR_MCOUNTINHIBIT, 5))
    m_main.append(pp.csrrs(18, CSR_MCOUNTINHIBIT, 0))
    m_main.append(pp.csrrw(0, CSR_MCOUNTINHIBIT, 0))
    m_main += load_const64(5, 0x7FF)
    for addr in (CSR_MCOUNTEREN, CSR_HCOUNTEREN, CSR_SCOUNTEREN):
        m_main.append(pp.csrrw(0, addr, 5))
        m_main.append(pp.csrrs(18, addr, 0))
    # Set mhpmevent3 = OF|MINH|SINH|UINH|VSINH|VUINH (0xfc00..), mhpmevent10 = OF (0x8000..), clear 4..9.
    m_main += load_const64(5, 0xFC00_0000_0000_0000)
    m_main.append(pp.csrrw(0, CSR_MHPMEVENT3, 5))
    m_main.append(pp.csrrs(18, CSR_MHPMEVENT3, 0))
    m_main += load_const64(5, 0x8000_0000_0000_0000)
    m_main.append(pp.csrrw(0, CSR_MHPMEVENT10, 5))
    m_main.append(pp.csrrs(19, CSR_MHPMEVENT10, 0))
    for idx in range(8):
        m_main.append(pp.csrrw(0, CSR_MHPMCOUNTER3 + idx, 0))
        m_main.append(pp.csrrs(20, CSR_MHPMCOUNTER3 + idx, 0))
    m_main.append(pp.csrrs(21, CSR_SCOUNTOVF, 0))   # Expect 0x408 (bits 3 and 10)!

    # 3. mip.SEIP RMW isolation (csrrs/csrrc on mip with rd=x0, observed via sip so MTIP is masked)
    #    + LCOFI bit 13 in mie/mideleg.
    m_main += load_const64(5, 0x222)
    m_main.append(pp.csrrw(0, CSR_MIDELEG, 5))
    m_main += load_const64(5, 1 << 9)              # SEIP
    m_main.append(pp.csrrs(0, CSR_MIP, 5))
    m_main.append(pp.csrrs(18, CSR_SIP, 0))        # Expect 0x200
    m_main.append(rv.ADDI(6, 0, 1 << 1))           # SSIP
    m_main.append(pp.csrrs(0, CSR_MIP, 6))
    m_main.append(pp.csrrs(19, CSR_SIP, 0))        # Expect 0x202
    m_main.append(pp.csrrc(0, CSR_MIP, 6))         # Clear SSIP only -> SEIP stays set!
    m_main.append(pp.csrrs(20, CSR_SIP, 0))        # Expect 0x200
    m_main.append(pp.csrrc(0, CSR_MIP, 5))         # Clear SEIP
    m_main.append(pp.csrrs(21, CSR_SIP, 0))        # Expect 0x0
    m_main += load_const64(5, 0x2666)
    m_main.append(pp.csrrw(0, CSR_MIDELEG, 5))
    m_main.append(pp.csrrs(18, CSR_MIDELEG, 0))
    m_main += load_const64(5, 0x2EEE)
    m_main.append(pp.csrrw(0, CSR_MIE, 5))
    m_main.append(pp.csrrs(19, CSR_MIE, 0))
    m_main.append(pp.csrrw(0, CSR_MIE, 0))
    m_main.append(pp.csrrw(0, CSR_MIDELEG, 0))

    # 4. hgeie / hgeip read/write (0).
    m_main.append(pp.csrrw(0, CSR_HGEIE, 0))
    m_main.append(pp.csrrs(18, CSR_HGEIE, 0))
    m_main.append(pp.csrrs(19, CSR_HGEIP, 0))

    # 5. Enable menvcfg.STCE | PBMTE (bits 63:62), reset mstateen0=0 and mcounteren=0, enter HS-mode!
    m_main += load_const64(5, (1 << 63) | (1 << 62))
    m_main.append(pp.csrrw(0, CSR_MENVCFG, 5))
    m_main.append(pp.csrrw(0, CSR_MSTATEEN0, 0))
    m_main.append(pp.csrrw(0, CSR_MCOUNTEREN, 0))
    m_main += load_const64(5, 1 << 11)
    m_main.append(pp.csrrw(0, CSR_MSTATUS, 5))
    m_main += load_const64(5, hs_code_pa)
    m_main.append(pp.csrrw(0, CSR_MEPC, 5))
    m_main.append(pp.mret())
    img.write_words(main_pa, m_main)

    # HS-mode tests at hs_code_pa:
    hs: list[int] = []
    # 1. mstateen0=0 & mcounteren=0: S/HS accesses trap Illegal (2) to M-mode; scountovf reads 0!
    hs.append(pp.csrrs(5, CSR_SENVCFG, 0))         # Illegal (2)
    hs.append(pp.csrrs(5, CSR_HENVCFG, 0))         # Illegal (2)
    hs.append(pp.csrrs(5, CSR_SSTATEEN0, 0))       # Illegal (2)
    hs.append(pp.csrrs(5, CSR_HSTATEEN0, 0))       # Illegal (2)
    hs.append(pp.csrrs(0, CSR_CYCLE, 0))           # Illegal (2)
    hs.append(pp.csrrs(0, CSR_INSTRET, 0))         # Illegal (2)
    hs.append(pp.csrrs(5, CSR_HPMCOUNTER3, 0))     # Illegal (2)
    hs.append(pp.csrrs(18, CSR_SCOUNTOVF, 0))      # Masked to 0!

    # 2. Ask M-mode (a7=1) to enable mstateen0=0xc000.. and mcounteren=0x40f (CY, TM, IR, HPM3, HPM10).
    hs.append(rv.ADDI(17, 0, 1))
    hs += load_const64(10, 0xC000_0000_0000_0000)
    hs += load_const64(11, 0x40F)
    hs.append(rv.ECALL())
    hs += load_const64(5, (1 << 63) | (1 << 62))   # henvcfg: STCE | PBMTE
    hs.append(pp.csrrw(0, CSR_HENVCFG, 5))
    hs.append(pp.csrrs(18, CSR_HENVCFG, 0))
    hs.append(pp.csrrw(0, CSR_SENVCFG, 0))
    hs.append(pp.csrrs(18, CSR_SENVCFG, 0))
    hs.append(pp.csrrs(18, CSR_SSTATEEN0, 0))
    hs.append(pp.csrrs(18, CSR_HGEIE, 0))
    hs.append(pp.csrrs(18, CSR_HGEIP, 0))
    hs.append(pp.csrrs(0, CSR_CYCLE, 0))           # Allowed (rd=x0)
    hs.append(pp.csrrs(0, CSR_INSTRET, 0))         # Allowed (rd=x0)
    hs.append(pp.csrrs(19, CSR_HPMCOUNTER3, 0))    # Allowed -> 0
    hs.append(pp.csrrs(20, CSR_SCOUNTOVF, 0))      # Expect 0x408!

    # 3. Trigger delegated S-mode LCOFI interrupt (bit 13) via M-service a7=2 -> fires before NOP!
    hs.append(rv.ADDI(17, 0, 2))
    hs.append(rv.ECALL())
    hs.append(rv.ADDI(0, 0, 0))                    # Interrupted here by S-mode LCOFI, then resumed!
    hs.append(rv.ADDI(5, 0, 2))
    hs.append(pp.csrrc(0, CSR_SSTATUS, 5))         # Clear SIE after LCOFI test
    hs.append(pp.csrrs(21, CSR_SIE, 0))            # Expect 0x2000

    # 4. Configure Sv39x4 (hgatp VMID=2) + Sv39 (vsatp ASID=1), then drop to U-mode for hstatus.HUPMM!
    hs += load_const64(5, g_pt.hgatp(vmid=2))
    hs.append(pp.csrrw(0, CSR_HGATP, 5))
    hs += load_const64(5, vs_pt.satp(asid=1))
    hs.append(pp.csrrw(0, CSR_VSATP, 5))
    hs.append(hfence_gvma(0, 0))
    hs.append(hfence_vvma(0, 0))
    # hstatus: HU=1 (bit 9), SPVP=0 (VU), HUPMM=2 (bits 49:48 -> PMLEN=7).
    hs += load_const64(5, (1 << 9) | (2 << 48))
    hs.append(pp.csrrw(0, CSR_HSTATUS, 5))
    hs.append(pp.csrrs(18, CSR_HSTATUS, 0))
    hs.append(pp.csrrw(0, CSR_SSTATUS, 0))         # SPP=0 (U-mode)
    hs += load_const64(5, u_code_pa)
    hs.append(pp.csrrw(0, CSR_SEPC, 5))
    hs.append(pp.sret())
    img.write_words(hs_code_pa, hs)

    # U-mode HUPMM test block:
    # - HLV.D on tagged gva_user (bits [63:57]=0x5A) -> masked by HUPMM=2 -> succeeds!
    # - HLVX.WU on tagged gva_xonly_u -> NOT masked -> traps Load PF (13) to HS-mode!
    # - HLVX.WU on untagged gva_xonly_u -> succeeds!
    tagged_user = (gva_user & ((1 << 57) - 1)) | (0x5A << 57)
    tagged_xonly = (gva_xonly_u & ((1 << 57) - 1)) | (0x5A << 57)
    u_code: list[int] = []
    u_code += load_const64(10, tagged_user)
    u_code.append(hlv_d(18, 10))                   # Expect 0x1357_9BDF_2468_ACE0!
    u_code += load_const64(11, tagged_xonly)
    u_code.append(hlvx_wu(19, 11))                 # Traps Load PF (13) to HS-mode!
    u_code += load_const64(12, gva_xonly_u)
    u_code.append(hlvx_wu(19, 12))                 # Expect 0x0000_0000_89AB_CDEF!
    u_code.append(rv.ECALL())                      # U-ECALL (8) -> hs_after_u_pa
    img.write_words(u_code_pa, u_code)

    # HS after U-mode -> launch VS-mode round 0 (s0=0):
    # hstateen0=0, hcounteren=0, hstatus=SPV|VTVM|VTW, hedeleg=(1<<13), hideleg=0x444,
    # vstvec=gva_vs_trap, htimedelta=0x1000_0000 -> 0, vstimecmp=0x2000_0000.
    hu: list[int] = [
        rv.ADDI(8, 0, 0),                          # s0 = VS round 0
        pp.csrrw(0, CSR_HSTATEEN0, 0),
        pp.csrrw(0, CSR_HCOUNTEREN, 0),
    ]
    hu += load_const64(5, 1 << 13)                 # hedeleg: Load PF (13) to VS!
    hu.append(pp.csrrw(0, CSR_HEDELEG, 5))
    hu += load_const64(5, 0x444)                   # hideleg: VSSI|VSTI|VSEI to VS!
    hu.append(pp.csrrw(0, CSR_HIDELEG, 5))
    hu += load_const64(5, gva_vs_trap)
    hu.append(pp.csrrw(0, CSR_VSTVEC, 5))
    hu += load_const64(5, 0x1000_0000)
    hu.append(pp.csrrw(0, CSR_HTIMEDELTA, 5))
    hu.append(pp.csrrs(18, CSR_HTIMEDELTA, 0))
    hu.append(pp.csrrw(0, CSR_HTIMEDELTA, 0))
    hu += load_const64(5, 0x2000_0000)
    hu.append(pp.csrrw(0, CSR_VSTIMECMP, 5))
    hu += load_const64(5, (1 << 7) | (1 << 20) | (1 << 21))  # SPV=1, VTVM=1, VTW=1
    hu.append(pp.csrrw(0, CSR_HSTATUS, 5))
    hu += load_const64(5, 1 << 8)                  # SPP=1 (VS-mode)
    hu.append(pp.csrrw(0, CSR_SSTATUS, 5))
    hu += load_const64(5, gva_vs_code)
    hu.append(pp.csrrw(0, CSR_SEPC, 5))
    hu.append(pp.sret())
    img.write_words(hs_after_u_pa, hu)

    # Guest VS-mode trap handler at gva_vs_trap:
    # Records vscause in s7(x23), vstval in s8(x24).
    # - vscause == (1<<63)|1 (VS Software IRQ): clear sip.SSIP (bit 1), sret
    # - vscause == (1<<63)|5 (VS Timer IRQ): raise stimecmp (vstimecmp) to 0x2000_0000 + 2 NOPs, sret
    # - else (delegated Load PF 13): sepc += 4, sret
    vs_trap: list[int] = [
        pp.csrrs(23, CSR_SCAUSE, 0),
        pp.csrrs(24, CSR_STVAL, 0),
    ]
    vs_trap += load_const64(28, (1 << 63) | 1)
    br_not_vssi = len(vs_trap)
    vs_trap.append(rv.BNE(23, 28, 0))
    vs_trap.append(rv.ADDI(29, 0, 2))
    vs_trap.append(pp.csrrc(0, CSR_SIP, 29))       # Clear vsip.SSIP
    vs_trap.append(pp.sret())
    vs_trap[br_not_vssi] = rv.BNE(23, 28, (len(vs_trap) - br_not_vssi) * 4)

    vs_trap += load_const64(28, (1 << 63) | 5)
    br_not_vsti = len(vs_trap)
    vs_trap.append(rv.BNE(23, 28, 0))
    vs_trap += load_const64(29, 0x2000_0000)
    vs_trap.append(pp.csrrw(0, CSR_STIMECMP, 29))  # Aliased to vstimecmp; clears VSTIP!
    vs_trap.append(rv.ADDI(0, 0, 0))
    vs_trap.append(rv.ADDI(0, 0, 0))
    vs_trap.append(pp.sret())
    vs_trap[br_not_vsti] = rv.BNE(23, 28, (len(vs_trap) - br_not_vsti) * 4)

    vs_trap += [
        pp.csrrs(28, CSR_SEPC, 0),
        rv.ADDI(28, 28, 4),
        pp.csrrw(0, CSR_SEPC, 28),
        pp.sret(),
    ]
    img.write_words(spa_guest + gpa_vs_trap, vs_trap)

    # Guest VS-mode code at gva_vs_code (dispatches by s0: 0, 1, 2):
    # Round 0 (s0=0): Virtual Insn (22) checks + hedeleg Load PF (13) to VS!
    # Round 1 (s0=1): starts with NOP (interrupted by VS Software IRQ!), then checks allowed stateen/counter/scountovf!
    # Round 2 (s0=2): starts with NOP (interrupted by VS Timer IRQ!), then exits!
    vs: list[int] = []
    vs.append(rv.BNE(8, 0, 0))                     # patched -> vs_p1
    # Round 0:
    vs.append(pp.csrrs(5, CSR_SENVCFG, 0))         # Virtual (22) (hstateen0=0)
    vs.append(pp.csrrs(5, CSR_SSTATEEN0, 0))       # Virtual (22) (hstateen0=0)
    vs.append(pp.csrrs(0, CSR_CYCLE, 0))           # Virtual (22) (hcounteren=0)
    vs.append(pp.csrrs(0, CSR_INSTRET, 0))         # Virtual (22) (hcounteren=0)
    vs.append(pp.csrrs(5, CSR_HPMCOUNTER3, 0))     # Virtual (22) (hcounteren=0)
    vs.append(pp.csrrs(5, CSR_HSTATUS, 0))         # Virtual (22) (HS CSR)
    vs.append(pp.csrrs(5, CSR_HGATP, 0))           # Virtual (22) (HS CSR)
    vs.append(pp.csrrs(5, CSR_HGEIE, 0))           # Virtual (22) (HS CSR)
    vs.append(pp.csrrs(5, CSR_HGEIP, 0))           # Virtual (22) (HS CSR)
    vs.append(pp.csrrs(5, CSR_SATP, 0))            # Virtual (22) (VTVM=1)
    vs.append(sfence_vma(0, 0))                    # Virtual (22) (VTVM=1)
    vs.append(wfi())                               # Virtual (22) (VTW=1, TW=0)
    vs += load_const64(10, gva_unmapped)
    vs.append(rv.LD(5, 10, 0))                     # Delegated via hedeleg -> VS Load PF (13)!
    vs.append(rv.ECALL())                          # VS-ECALL (10) -> hs_after_vs_pa

    vs_p1_idx = len(vs)
    vs[0] = rv.BNE(8, 0, vs_p1_idx * 4)
    gva_vs_p1 = gva_vs_code + vs_p1_idx * 4
    # Round 1 entry (HS enters here via sret with hvip.VSSIP=1, vsie.SSIE=1, vsstatus.SIE=1):
    vs.append(rv.ADDI(0, 0, 0))                    # Interrupted by VS Software IRQ (vscause = (1<<63)|1)!
    vs.append(pp.csrrs(18, CSR_SENVCFG, 0))        # Allowed (hstateen0 enabled)
    vs.append(pp.csrrs(18, CSR_SSTATEEN0, 0))      # Allowed -> 0
    vs.append(pp.csrrs(0, CSR_CYCLE, 0))           # Allowed (rd=x0)
    vs.append(pp.csrrs(19, CSR_HPMCOUNTER3, 0))    # Allowed -> 0
    vs.append(pp.csrrs(20, CSR_SCOUNTOVF, 0))      # Expect 0x8 (bit 3 only; bit 10 masked by hcounteren!)
    vs.append(rv.ECALL())                          # VS-ECALL (10) -> hs_after_vs_pa

    vs_p2_idx = len(vs)
    gva_vs_p2 = gva_vs_code + vs_p2_idx * 4
    # Round 2 entry (HS enters here via sret with vstimecmp=0 <= guestTime, vsie.STIE=1, vsstatus.SIE=1):
    vs.append(rv.ADDI(0, 0, 0))                    # Interrupted by VS Timer IRQ (vscause = (1<<63)|5)!
    vs.append(pp.csrrs(21, CSR_STIMECMP, 0))       # Expect 0x2000_0000 (updated by VS timer handler!)
    vs.append(rv.ECALL())                          # VS-ECALL (10) -> hs_after_vs_pa
    img.write_words(spa_guest + gpa_vs_code, vs)

    # HS after VS-mode return (transitions round 0 -> 1 -> 2 -> HALT):
    hv: list[int] = []
    hv.append(rv.BNE(8, 0, 0))                     # patched -> check round 1
    # Round 0 -> Round 1: enable hstateen0, hcounteren=0x00b (CY, TM, HPM3), clear VTVM/VTW, inject VSSIP!
    hv.append(rv.ADDI(8, 0, 1))
    hv += load_const64(5, 0xC000_0000_0000_0000)
    hv.append(pp.csrrw(0, CSR_HSTATEEN0, 5))
    hv += load_const64(5, 0x00B)                   # CY, TM, HPM3 (mask out HPM10!)
    hv.append(pp.csrrw(0, CSR_HCOUNTEREN, 5))
    hv.append(rv.ADDI(5, 0, 0x004))                # hvip.VSSIP = 1
    hv.append(pp.csrrw(0, CSR_HVIP, 5))
    hv.append(rv.ADDI(5, 0, 0x002))                # vsie.SSIE = 1
    hv.append(pp.csrrw(0, CSR_VSIE, 5))
    hv.append(rv.ADDI(5, 0, 0x002))                # vsstatus.SIE = 1
    hv.append(pp.csrrw(0, CSR_VSSTATUS, 5))
    hv += load_const64(5, 1 << 7)                  # SPV=1, VTVM=0, VTW=0
    hv.append(pp.csrrw(0, CSR_HSTATUS, 5))
    hv += load_const64(5, 1 << 8)                  # SPP=1
    hv.append(pp.csrrw(0, CSR_SSTATUS, 5))
    hv += load_const64(5, gva_vs_p1)
    hv.append(pp.csrrw(0, CSR_SEPC, 5))
    hv.append(pp.sret())

    hv_p1_idx = len(hv)
    hv[0] = rv.BNE(8, 0, hv_p1_idx * 4)
    hv.append(rv.ADDI(5, 0, 1))
    hv_p1_br = len(hv)
    hv.append(rv.BNE(8, 5, 0))                     # patched -> round 2 done
    # Round 1 -> Round 2: arm vstimecmp = 0 (htimedelta=0 -> immediately expired), vsie.STIE=1!
    hv.append(rv.ADDI(8, 0, 2))
    hv.append(pp.csrrw(0, CSR_HVIP, 0))
    hv.append(pp.csrrw(0, CSR_VSTIMECMP, 0))
    hv.append(rv.ADDI(0, 0, 0))
    hv.append(rv.ADDI(0, 0, 0))
    hv.append(rv.ADDI(5, 0, 0x020))                # vsie.STIE = 1
    hv.append(pp.csrrw(0, CSR_VSIE, 5))
    hv.append(rv.ADDI(5, 0, 0x002))                # vsstatus.SIE = 1
    hv.append(pp.csrrw(0, CSR_VSSTATUS, 5))
    hv += load_const64(5, 1 << 7)                  # SPV=1
    hv.append(pp.csrrw(0, CSR_HSTATUS, 5))
    hv += load_const64(5, 1 << 8)                  # SPP=1
    hv.append(pp.csrrw(0, CSR_SSTATUS, 5))
    hv += load_const64(5, gva_vs_p2)
    hv.append(pp.csrrw(0, CSR_SEPC, 5))
    hv.append(pp.sret())

    hv[hv_p1_br] = rv.BNE(8, 5, (len(hv) - hv_p1_br) * 4)
    # Round 2 done -> exit to M-mode HALT!
    hv.append(rv.ADDI(17, 0, 0))
    hv.append(rv.ECALL())
    img.write_words(hs_after_vs_pa, hv)
    return bytes(img.buf)


def build_vu_ro_csr_illegal_suite() -> bytes:
    """VU/VS read-only CSR write illegal-instruction (cause=2) vs read virtual-instruction (cause=22) priority."""
    img = ImageBuilder()
    m_main_pa = BASE_ADDR + 0x40
    m_trap_pa = BASE_ADDR + 0x200
    vu_body_pa = BASE_ADDR + 0x400
    vs_body_pa = BASE_ADDR + 0x500

    # Boot stub at BASE_ADDR: jump to m_main; HALT at BASE_ADDR + 4.
    img.write_words(BASE_ADDR, [
        rv.JAL(0, m_main_pa - BASE_ADDR),
        rv.JAL(0, 0),
    ])

    # M-mode trap handler at m_trap_pa:
    # - mcause == 8 (VU ECALL): clear hcounteren=0 and enter VS-mode at vs_body_pa.
    # - mcause == 10 (VS ECALL): set mtvec=HALT and ebreak (terminal cause=3).
    # - otherwise: record mcause in s2 (x18), accumulate s3 = (s3 << 5) | mcause, s1++, mepc += 4, mret.
    mt: list[int] = []
    mt.append(pp.csrrs(28, pp.CSR_MCAUSE, 0))      # t3 = mcause
    mt.append(rv.ADDI(29, 0, 8))
    br_vu = len(mt); mt.append(rv.BEQ(28, 29, 0))
    mt.append(rv.ADDI(29, 0, 10))
    br_vs = len(mt); mt.append(rv.BEQ(28, 29, 0))
    mt.append(rv.ADDI(18, 28, 0))                  # s2 = last mcause
    mt.append(rv.SLLI(19, 19, 5))                  # s3 = (s3 << 5) | mcause
    mt.append(rv.OR(19, 19, 28))
    mt.append(rv.ADDI(9, 9, 1))                    # s1 += 1
    mt.append(pp.csrrs(29, pp.CSR_MEPC, 0))
    mt.append(rv.ADDI(29, 29, 4))
    mt.append(pp.csrrw(0, pp.CSR_MEPC, 29))
    mt.append(pp.mret())

    # VU ECALL -> enter VS-mode with hcounteren=0
    vu_idx = len(mt)
    mt[br_vu] = rv.BEQ(28, 29, (vu_idx - br_vu) * 4)
    mt.append(pp.csrrw(0, CSR_HCOUNTEREN, 0))
    mt += load_const64(29, (1 << 11) | (1 << 39))  # MPP=S(1), MPV=1
    mt.append(pp.csrrw(0, pp.CSR_MSTATUS, 29))
    mt += load_const64(29, vs_body_pa)
    mt.append(pp.csrrw(0, pp.CSR_MEPC, 29))
    mt.append(pp.mret())

    # VS ECALL -> HALT via EBREAK (cause=3)
    vs_idx = len(mt)
    mt[br_vs] = rv.BEQ(28, 29, (vs_idx - br_vs) * 4)
    mt += load_const64(29, BASE_ADDR + 4)
    mt.append(pp.csrrw(0, pp.CSR_MTVEC, 29))
    mt.append(rv.EBREAK())
    img.write_words(m_trap_pa, mt)

    # M-mode setup: PMP0 full NAPOT RWX, mcounteren=7, hcounteren=7, scounteren=0, menvcfg=0xf0, henvcfg=0xf0, senvcfg=0.
    mm: list[int] = []
    mm.append(rv.ADDI(5, 0, 0))
    mm.append(rv.ADDI(9, 0, 0))
    mm.append(rv.ADDI(10, 0, 0))
    mm.append(rv.ADDI(11, 0, 0))
    mm.append(rv.ADDI(18, 0, 0))
    mm.append(rv.ADDI(19, 0, 0))
    mm += load_const64(5, m_trap_pa)
    mm.append(pp.csrrw(0, pp.CSR_MTVEC, 5))
    mm.append(rv.ADDI(5, 0, -1))
    mm.append(pp.csrrw(0, pp.CSR_PMPADDR0, 5))
    mm.append(rv.ADDI(5, 0, 0x1F))
    mm.append(pp.csrrw(0, pp.CSR_PMPCFG0, 5))
    mm.append(rv.ADDI(5, 0, 7))
    mm.append(pp.csrrw(0, pp.CSR_MCOUNTEREN, 5))
    mm.append(pp.csrrw(0, CSR_HCOUNTEREN, 5))
    mm.append(pp.csrrw(0, pp.CSR_SCOUNTEREN, 0))
    mm.append(rv.ADDI(5, 0, 0xF0))
    mm.append(pp.csrrw(0, CSR_MENVCFG, 5))
    mm.append(pp.csrrw(0, CSR_HENVCFG, 5))
    mm.append(pp.csrrw(0, pp.CSR_SENVCFG, 0))
    mm += load_const64(8, BASE_ADDR + 0x10000)
    mm += load_const64(5, 1 << 39)                 # MPP=U(0), MPV=1 (VU-mode)
    mm.append(pp.csrrw(0, pp.CSR_MSTATUS, 5))
    mm += load_const64(5, vu_body_pa)
    mm.append(pp.csrrw(0, pp.CSR_MEPC, 5))
    mm.append(pp.mret())
    img.write_words(m_main_pa, mm)

    # VU-mode checks (mcounteren=7, hcounteren=7, scounteren=0, menvcfg=f0, henvcfg=f0, senvcfg=0):
    vu: list[int] = [
        pp.csrrw(6, CSR_CYCLE, 10),                # RO write -> Illegal (2)
        pp.csrrs(6, CSR_CYCLE, 0),                 # read with scounteren=0 -> Virtual (22)
        pp.csrrw(6, CSR_SCOUNTOVF, 10),            # RO write -> Illegal (2)
        pp.csrrs(6, CSR_SCOUNTOVF, 0),             # read S CSR in VU -> Virtual (22)
        pp.csrrw(6, CSR_HGEIP, 10),                # RO write -> Illegal (2)
        pp.csrrs(6, CSR_HGEIP, 0),                 # read HS CSR in VU -> Virtual (22)
        cbo_zero(8),                               # senvcfg=0 in VU -> Virtual (22)
        0x62000073,                                # hfence.gvma in VU -> Virtual (22)
        0x22000073,                                # hfence.vvma in VU -> Virtual (22)
        0x66000073,                                # hinval.gvma in VU -> Virtual (22)
        0x26000073,                                # hinval.vvma in VU -> Virtual (22)
        rv.ECALL(),                                # VU ECALL (8) -> switch to VS
    ]
    img.write_words(vu_body_pa, vu)

    # VS-mode checks (mcounteren=7, hcounteren=0):
    vs_code: list[int] = [
        pp.csrrw(6, CSR_CYCLE, 10),                # RO write -> Illegal (2)
        pp.csrrs(6, CSR_CYCLE, 0),                 # read with hcounteren=0 -> Virtual (22)
        pp.csrrw(6, CSR_HGEIP, 10),                # RO write -> Illegal (2)
        0x62000073,                                # hfence.gvma in VS -> Virtual (22)
        0x26000073,                                # hinval.vvma in VS -> Virtual (22)
        rv.ECALL(),                                # VS ECALL (10) -> HALT
    ]
    img.write_words(vs_body_pa, vs_code)
    return bytes(img.buf)


MMU_SPIKE_SUITES = [
    ("spike_sv48_sv39_asid_napot_pbmt_svinval", build_sv48_sv39_asid_suite),
    ("spike_sv48_spec_pf_suppress_ssnpm", build_speculative_pf_and_ssnpm_suite),
    ("spike_sv48x4_hypervisor_two_stage", build_sv48x4_hypervisor_suite),
    ("spike_h_ext_hlv_hsv", build_h_ext_hlv_hsv_suite),
    ("spike_zbc_zfh_zfbfmin", build_zbc_zfh_zfbfmin_suite),
    ("spike_zicbo_zawrs", build_zicbo_zawrs_suite),
    ("spike_smstateen_hpm_h_ext", build_smstateen_hpm_h_ext_suite),
    ("spike_vu_ro_csr_illegal", build_vu_ro_csr_illegal_suite),
]


if __name__ == "__main__":
    for name, fn in MMU_SPIKE_SUITES:
        blob = fn()
        print(f"BUILT {name}: {len(blob)} bytes")
