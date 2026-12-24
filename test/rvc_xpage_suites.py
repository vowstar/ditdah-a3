#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""Comprehensive RVC cross-page (VA[11:0] == 0xFFE) Spike tandem verification suites."""

from __future__ import annotations

import struct
import sys
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(REPO_ROOT / "test"))

import mmu_sv48_helpers as mmu
import mmu_verify_suites as mvs
import priv_pmp_helpers as pp
import rv64i_model as rv
import rvc_helpers as rvc

BASE_ADDR = mvs.BASE_ADDR
HALT_ADDR = mvs.HALT_ADDR


def _emit_s_handler(img: mvs.ImageBuilder, pa: int, resume_reg: int = 27) -> int:
    """S-mode trap handler: record scause/sepc/stval/htval/htinst/hstatus into s6..s11 and sret to resume_reg."""
    # Uses s6=x22, s7=x23, s8=x24, s9=x25, s10=x26, t5=x30, t6=x31; returns via sret to x27 (s11).
    code = [
        pp.csrrs(22, mvs.CSR_SCAUSE, 0),
        pp.csrrs(23, mvs.CSR_SEPC, 0),
        pp.csrrs(24, mvs.CSR_STVAL, 0),
        pp.csrrs(25, mvs.CSR_HTVAL, 0),
        pp.csrrs(26, mvs.CSR_HTINST, 0),
        pp.csrrs(30, mvs.CSR_HSTATUS, 0),
        pp.csrrw(0, mvs.CSR_SEPC, resume_reg),
        # Clear hstatus.SPV (bit 7) so sret always returns to HS-mode resume point.
        rv.ADDI(31, 0, 1 << 7),
        pp.csrrc(0, mvs.CSR_HSTATUS, 31),
        # Set sstatus.SPP = 1 (bit 8) so sret returns to S/HS-mode.
        rv.ADDI(31, 0, 1 << 8),
        pp.csrrs(0, mvs.CSR_SSTATUS, 31),
        pp.sret(),
    ]
    return img.write_words(pa, code)


def _emit_vs_handler(img: mvs.ImageBuilder, pa: int, resume_reg: int = 21) -> int:
    """VS-mode trap handler: record scause/sepc/stval into a2..a4 and sret to resume_reg."""
    code = [
        pp.csrrs(12, mvs.CSR_SCAUSE, 0),
        pp.csrrs(13, mvs.CSR_SEPC, 0),
        pp.csrrs(14, mvs.CSR_STVAL, 0),
        pp.csrrw(0, mvs.CSR_SEPC, resume_reg),
        rv.ADDI(15, 0, 1 << 8),
        pp.csrrs(0, mvs.CSR_SSTATUS, 15),
        pp.sret(),
    ]
    return img.write_words(pa, code)


def _emit_m_handler(img: mvs.ImageBuilder, pa: int, resume_reg: int = 27) -> int:
    """M-mode trap handler: record mcause/mepc/mtval into a5..a7, set MPP=M, mret to resume_reg."""
    code = [
        pp.csrrs(15, mvs.CSR_MCAUSE, 0),
        pp.csrrs(16, mvs.CSR_MEPC, 0),
        pp.csrrs(17, mvs.CSR_MTVAL, 0),
        pp.csrrw(0, mvs.CSR_MEPC, resume_reg),
        rv.LUI(31, 0x2),  # 0x1800 = MPP=3 (M-mode)
        rv.ADDI(31, 31, -0x800),
        pp.csrrs(0, mvs.CSR_MSTATUS, 31),
        pp.mret(),
    ]
    return img.write_words(pa, code)


def _place_halfwords(img: mvs.ImageBuilder, pa: int, halfs: list[int]) -> None:
    data = b"".join(struct.pack("<H", h & 0xFFFF) for h in halfs)
    img.write_bytes(pa, data)


def _place_straddle32(img: mvs.ImageBuilder, pa_lo_ffe: int, pa_hi_000: int, insn32: int) -> None:
    img.write_bytes(pa_lo_ffe, struct.pack("<H", insn32 & 0xFFFF))
    img.write_bytes(pa_hi_000, struct.pack("<H", (insn32 >> 16) & 0xFFFF))


def _emit_call_and_mix(target_va: int, resume_va: int, acc_reg: int = 18) -> list[int]:
    """Set s11 = resume_va, jalr ra -> target_va, then mix s6..s10/t5 into acc_reg."""
    out: list[int] = []
    out += mvs.load_const64(27, resume_va)
    out += mvs.load_const64(5, target_va)
    out.append(rv.JALR(1, 5, 0))
    return out


def build_rvc_xpage_bpu_svpbmt_suite() -> bytes:
    """Sv48 + Sv39 + BPU proactive/fallback straddle + 16b RVC @ 0xFFE + non-canonical + Svpbmt NC/IO + 4B PMP."""
    img = mvs.ImageBuilder()
    pm = mmu.PhysMem()
    alloc = mmu.FrameAllocator(BASE_ADDR + 0x50000, BASE_ADDR + 0xD0000)

    pa_s_main = BASE_ADDR + 0x02000
    pa_s_hdlr = BASE_ADDR + 0x05000
    pa_m_hdlr = BASE_ADDR + 0x05800
    pa_m_pmp_test = BASE_ADDR + 0x06000
    # Code frames (deliberately non-contiguous PAs for P0/P1 pairs!).
    pa_bpu_p0 = BASE_ADDR + 0x20000
    pa_bpu_p1 = BASE_ADDR + 0x23000  # non-contiguous +0x3000
    pa_rvc16_p0 = BASE_ADDR + 0x21000
    pa_svpbmt_p0 = BASE_ADDR + 0x24000
    pa_svpbmt_nc = BASE_ADDR + 0x26000
    pa_svpbmt_io = BASE_ADDR + 0x28000
    pa_svpbmt_back = BASE_ADDR + 0x2A000
    pa_noncan_sv48 = BASE_ADDR + 0x2B000
    pa_noncan_sv39 = BASE_ADDR + 0x2C000
    pa_pmp_page = BASE_ADDR + 0x2E000

    # 1) BPU proactive straddle (32-bit branch at 0xFFE->0x1000) + fallback straddle (false BTB hit < 14).
    # At pa_bpu_p0 + 0xFF0:
    #   +0xFF0 (2B): c.addi s3, -1  (loop counter in s3=x19)
    #   +0xFF2 (2B): c.addi s2, 7   (accumulator in s2=x18)
    #   +0xFF4 (4B): beq s4, zero, +6  (when s4==0 jumps to +0xFFA; when s4!=0 falls through -> triggers fallback!)
    #   +0xFF8 (2B): c.addi s2, 3
    #   +0xFFA (4B): addi s2, s2, 11
    #   +0xFFE (4B straddle -> pa_bpu_p1+0x000): bne s3, zero, -14 (loops back to +0xFF0!)
    #   pa_bpu_p1 + 0x002 (4B): addi s2, s2, 19
    #   pa_bpu_p1 + 0x006 (2B): c.jr ra
    # Wait: check branch offsets carefully!
    #   +0xFF4 -> +0xFFA is +6 bytes.
    #   +0xFFE -> +0xFF0 is -14 bytes!
    c_addi_s3_m1 = rvc.c_addi(19, -1)
    c_addi_s2_7 = rvc.c_addi(18, 7)
    beq_s4_p6 = rv.BEQ(20, 0, 6)
    c_addi_s2_3 = rvc.c_addi(18, 3)
    addi_s2_11 = rv.ADDI(18, 18, 11)
    bne_s3_m14 = rv.BNE(19, 0, -14)
    addi_s2_19 = rv.ADDI(18, 18, 19)
    c_jr_ra = rvc.c_jr(1)
    _place_halfwords(
        img,
        pa_bpu_p0 + 0xFF0,
        [
            c_addi_s3_m1,
            c_addi_s2_7,
            beq_s4_p6 & 0xFFFF,
            (beq_s4_p6 >> 16) & 0xFFFF,
            c_addi_s2_3,
            addi_s2_11 & 0xFFFF,
            (addi_s2_11 >> 16) & 0xFFFF,
            bne_s3_m14 & 0xFFFF,
        ],
    )
    _place_halfwords(
        img,
        pa_bpu_p1 + 0x000,
        [
            (bne_s3_m14 >> 16) & 0xFFFF,
            addi_s2_19 & 0xFFFF,
            (addi_s2_19 >> 16) & 0xFFFF,
            c_jr_ra,
        ],
    )

    # 2) 16-bit RVC instructions at 0xFFE with P1 UNMAPPED (PF 12):
    #   Case 2a (entry +0xFF6): c.j +8 -> +0xFFE; at +0xFFE: c.jr ra (must NOT fault on P1!)
    #   Case 2b (entry +0xFF8): c.beqz a0, +6 -> +0xFFE; at +0xFFE: c.j -10 (+0xFF4 -> c.jr ra)
    #   Actually simpler: map 3 separate VAs to 3 pages whose P1 is UNMAPPED!
    pa_rvc16_cj = BASE_ADDR + 0x21000
    pa_rvc16_ebrk = BASE_ADDR + 0x22000
    pa_rvc16_fall = BASE_ADDR + 0x25000
    pa_straddle_pf = BASE_ADDR + 0x27000
    # pa_rvc16_cj: +0xFF4: c.addi s2, 5; +0xFF6: c.jr ra; +0xFFC: c.addi s2, 1; +0xFFE: c.j -10 (jumps to +0xFF4!)
    _place_halfwords(
        img,
        pa_rvc16_cj + 0xFF4,
        [
            rvc.c_addi(18, 5),   # +0xFF4
            rvc.c_jr(1),         # +0xFF6
            rvc.c_nop(),         # +0xFF8
            rvc.c_nop(),         # +0xFFA
            rvc.c_addi(18, 1),   # +0xFFC
            rvc.c_j(-10),        # +0xFFE -> +0xFF4 (16b taken branch right before unmapped P1!)
        ],
    )
    # pa_rvc16_ebrk: +0xFFC: c.addi s2, 2; +0xFFE: c.ebreak (must trap cause=3, sepc=0xFFE, NOT cause=12!)
    _place_halfwords(img, pa_rvc16_ebrk + 0xFFC, [rvc.c_addi(18, 2), rvc.c_ebreak()])
    # pa_rvc16_fall: +0xFFE: c.addi s2, 9 -> sequential fall-through to unmapped 0x1000 (cause=12, sepc=stval=0x1000!)
    _place_halfwords(img, pa_rvc16_fall + 0xFFE, [rvc.c_addi(18, 9)])
    # pa_straddle_pf: +0xFFC: c.addi s2, 4; +0xFFE: 32-bit addi s2, s2, 77 straddling into unmapped P1 (sepc=0xFFE, stval=0x1000!)
    str_pf_insn = rv.ADDI(18, 18, 77)
    _place_halfwords(img, pa_straddle_pf + 0xFFC, [rvc.c_addi(18, 4), str_pf_insn & 0xFFFF])

    # 3) Mixed Svpbmt straddles:
    #   (a) P0 (PBMT=0) -> P1 (PBMT=1 NC): 32-bit addi s2, s2, 31 straddling 0xFFE->0x1000, then c.jr ra
    #   (b) P0 (PBMT=0) -> P1 (PBMT=2 IO):
    #       - entry +0xFF0: c.addi s2, 1; c.jr ra (at +0xFF2)
    #       - entry +0xFF8: c.j +6 -> +0xFFE; wait: test 16b c.j at 0xFFE adjacent to IO on separate page,
    #         and 32-bit straddle P0(PBMT=0) -> P1(PBMT=2 IO) -> P2(PBMT=0) reverse!
    pa_io_16b = BASE_ADDR + 0x29000
    _place_straddle32(img, pa_svpbmt_p0 + 0xFFE, pa_svpbmt_nc + 0x000, rv.ADDI(18, 18, 31))
    _place_halfwords(img, pa_svpbmt_nc + 0x002, [rvc.c_jr(1)])

    # P0(PBMT=0) +0xFFE -> P1(PBMT=2 IO) +0x000: 32b addi s2, s2, 41; then jump to P1+0xFFE -> P2(PBMT=0)+0x000: 32b addi s2, s2, 43; c.jr ra
    pa_io_lo = BASE_ADDR + 0x2D000
    _place_straddle32(img, pa_io_lo + 0xFFE, pa_svpbmt_io + 0x000, rv.ADDI(18, 18, 41))
    # From pa_svpbmt_io + 0x002, jump to pa_svpbmt_io + 0xFFE (+0xFFC bytes = 4092).
    _place_halfwords(
        img,
        pa_svpbmt_io + 0x002,
        [
            rv.JAL(0, 0xFFC) & 0xFFFF,
            (rv.JAL(0, 0xFFC) >> 16) & 0xFFFF,
        ],
    )
    _place_straddle32(img, pa_svpbmt_io + 0xFFE, pa_svpbmt_back + 0x000, rv.ADDI(18, 18, 43))
    _place_halfwords(img, pa_svpbmt_back + 0x002, [rvc.c_jr(1)])

    # 16b c.j at 0xFFE (PBMT=0) right before PBMT=2 (IO) page!
    _place_halfwords(
        img,
        pa_io_16b + 0xFF8,
        [rvc.c_addi(18, 13), rvc.c_jr(1), rvc.c_nop(), rvc.c_j(-6)],  # +0xFFE -> +0xFF8
    )

    # 4) Non-canonical VA transitions:
    #   Sv48: VA 0x0000_7FFF_FFFF_F000 mapped RXAD -> +0xFFE has 32b addi straddling into 0x0000_8000_0000_0000 (non-canonical!)
    #   Sv39: VA 0x0000_003F_FFFF_F000 mapped RXAD -> +0xFFE has 32b addi straddling into 0x0000_0040_0000_0000 (non-canonical!)
    _place_halfwords(img, pa_noncan_sv48 + 0xFFE, [rv.ADDI(18, 18, 99) & 0xFFFF])
    _place_halfwords(img, pa_noncan_sv39 + 0xFFE, [rv.ADDI(18, 18, 88) & 0xFFFF])

    # 5) 4-byte PMP boundary inside a 64B cache line (pa_pmp_page + 0xFF0..0xFFB X=1, 0xFFC..0xFFF X=0):
    #   +0xFF4: c.addi s2, 6; +0xFF6: c.jr ra
    #   +0xFFA (entry A): 32b addi s2, s2, 55 straddling 0xFFA->0xFFC (must trap mcause=1, mepc=pa+0xFFA, mtval=pa+0xFFC!)
    #   +0xFF8 (entry B): c.j -4 -> +0xFF4 (executes inside PMP-allowed portion, NO fault!)
    _place_halfwords(
        img,
        pa_pmp_page + 0xFF4,
        [
            rvc.c_addi(18, 6),                # +0xFF4
            rvc.c_jr(1),                      # +0xFF6
            rvc.c_j(-4),                      # +0xFF8 -> +0xFF4
            rv.ADDI(18, 18, 55) & 0xFFFF,     # +0xFFA (lo16 in X=1)
            (rv.ADDI(18, 18, 55) >> 16) & 0xFFFF,  # +0xFFC (hi16 in X=0!)
        ],
    )

    # Virtual addresses in Sv48.
    va_bpu_p0 = 0xFFFF_C000_0010_0000
    va_bpu_p1 = 0xFFFF_C000_0010_1000
    va_cj_p0 = 0xFFFF_C000_0011_0000       # +0x1000 unmapped
    va_ebrk_p0 = 0xFFFF_C000_0012_0000     # +0x1000 unmapped
    va_fall_p0 = 0xFFFF_C000_0013_0000     # +0x1000 unmapped
    va_pf_p0 = 0xFFFF_C000_0014_0000       # +0x1000 unmapped
    va_nc_p0 = 0xFFFF_C000_0015_0000
    va_nc_p1 = 0xFFFF_C000_0015_1000
    va_io_p0 = 0xFFFF_C000_0016_0000
    va_io_p1 = 0xFFFF_C000_0016_1000
    va_io_p2 = 0xFFFF_C000_0016_2000
    va_io16_p0 = 0xFFFF_C000_0017_0000
    va_io16_p1 = 0xFFFF_C000_0017_1000
    va_noncan_sv48 = 0x0000_7FFF_FFFF_F000
    va_noncan_sv39 = 0x0000_003F_FFFF_F000

    # Build Sv48 page table.
    pt48 = mmu.PageTableBuilder(pm, mmu.SV48, alloc)
    pt48.map_range(BASE_ADDR, BASE_ADDR, 0x10000, mmu.PAGE_4K, "RWXGAD")
    pt48.map(va_bpu_p0, pa_bpu_p0, mmu.PAGE_4K, "RXAD")
    pt48.map(va_bpu_p1, pa_bpu_p1, mmu.PAGE_4K, "RXAD")
    pt48.map(va_cj_p0, pa_rvc16_cj, mmu.PAGE_4K, "RXAD")
    pt48.map(va_ebrk_p0, pa_rvc16_ebrk, mmu.PAGE_4K, "RXAD")
    pt48.map(va_fall_p0, pa_rvc16_fall, mmu.PAGE_4K, "RXAD")
    pt48.map(va_pf_p0, pa_straddle_pf, mmu.PAGE_4K, "RXAD")
    pt48.map(va_nc_p0, pa_svpbmt_p0, mmu.PAGE_4K, "RXAD")
    pt48.map(va_nc_p1, pa_svpbmt_nc, mmu.PAGE_4K, "RXAD", pbmt=mmu.PBMT_NC)
    pt48.map(va_io_p0, pa_io_lo, mmu.PAGE_4K, "RXAD")
    pt48.map(va_io_p1, pa_svpbmt_io, mmu.PAGE_4K, "RXAD", pbmt=mmu.PBMT_IO)
    pt48.map(va_io_p2, pa_svpbmt_back, mmu.PAGE_4K, "RXAD")
    pt48.map(va_io16_p0, pa_io_16b, mmu.PAGE_4K, "RXAD")
    pt48.map(va_io16_p1, pa_svpbmt_io, mmu.PAGE_4K, "RXAD", pbmt=mmu.PBMT_IO)
    pt48.map(va_noncan_sv48, pa_noncan_sv48, mmu.PAGE_4K, "RXAD")

    # Build Sv39 page table for Sv39 non-canonical straddle test.
    pt39 = mmu.PageTableBuilder(pm, mmu.SV39, alloc)
    pt39.map_range(BASE_ADDR, BASE_ADDR, 0x10000, mmu.PAGE_4K, "RWXGAD")
    pt39.map(va_noncan_sv39, pa_noncan_sv39, mmu.PAGE_4K, "RXAD")

    _emit_s_handler(img, pa_s_hdlr)
    _emit_m_handler(img, pa_m_hdlr)

    # S-mode test body at pa_s_main.
    s_insns: list[int] = []
    # Checksum accumulator in s0 (x8), working acc in s2 (x18).
    s_insns.append(rv.ADDI(8, 0, 0))
    s_insns.append(rv.ADDI(18, 0, 0))
    s_insns += mvs.load_const64(5, pa_s_hdlr)
    s_insns.append(pp.csrrw(0, mvs.CSR_STVEC, 5))

    # T1a: BPU proactive straddle loop (s3=6, s4=0 -> beq taken every iter, bne straddling 0xFFE->0x1000 taken 5x then not-taken).
    s_insns.append(rv.ADDI(19, 0, 6))
    s_insns.append(rv.ADDI(20, 0, 0))
    s_insns += mvs.load_const64(5, va_bpu_p0 + 0xFF0)
    s_insns.append(rv.JALR(1, 5, 0))
    # T1b: Fallback straddle (s3=4, s4=1 -> beq at +0xFF4 trained taken, now NOT taken -> false BTB hit < 14 falling through to 32b at 0xFFE!).
    s_insns.append(rv.ADDI(19, 0, 4))
    s_insns.append(rv.ADDI(20, 0, 1))
    s_insns += mvs.load_const64(5, va_bpu_p0 + 0xFF0)
    s_insns.append(rv.JALR(1, 5, 0))
    s_insns.append(rv.ADD(8, 8, 18))

    # T2a: 16-bit c.j at 0xFFE adjacent to unmapped P1 -> must NOT trap!
    s_insns += mvs.load_const64(5, va_cj_p0 + 0xFFC)
    s_insns.append(rv.JALR(1, 5, 0))
    s_insns.append(rv.ADD(8, 8, 18))

    # Helper to emit a trapping jump and fold (scause, sepc, stval) into s0 (x8).
    def emit_trap_jump(target_va: int) -> None:
        # Place placeholder for resume PC, then patch.
        patch_idx = len(s_insns)
        s_insns.extend([0] * 10)
        s_insns.extend(mvs.load_const64(5, target_va))
        s_insns.append(rv.JALR(1, 5, 0))
        resume_pc = pa_s_main + len(s_insns) * 4
        lc = mvs.load_const64(27, resume_pc)
        assert len(lc) <= 10
        lc += [rv.ADDI(0, 0, 0)] * (10 - len(lc))
        s_insns[patch_idx : patch_idx + 10] = lc
        # Fold scause(s6), sepc(s7), stval(s8) into x8.
        s_insns.append(rv.XOR(8, 8, 22))
        s_insns.append(rv.XOR(8, 8, 23))
        s_insns.append(rv.XOR(8, 8, 24))

    # T2b: 16-bit c.ebreak at 0xFFE adjacent to unmapped P1 (scause=3, sepc=va_ebrk_p0+0xFFE).
    emit_trap_jump(va_ebrk_p0 + 0xFFC)
    # T2c: 16-bit c.addi at 0xFFE falling through into unmapped P1 (scause=12, sepc=stval=va_fall_p0+0x1000).
    emit_trap_jump(va_fall_p0 + 0xFFE)
    # T2d: 32-bit addi straddling 0xFFE -> unmapped P1 (scause=12, sepc=va_pf_p0+0xFFE, stval=va_pf_p0+0x1000).
    emit_trap_jump(va_pf_p0 + 0xFFC)

    # T3a: Svpbmt P0(PBMT=0) -> P1(PBMT=1 NC) 32b straddle.
    s_insns += mvs.load_const64(5, va_nc_p0 + 0xFFE)
    s_insns.append(rv.JALR(1, 5, 0))
    # T3b: Svpbmt P0(PBMT=0) -> P1(PBMT=2 IO) -> P2(PBMT=0) 32b straddles.
    s_insns += mvs.load_const64(5, va_io_p0 + 0xFFE)
    s_insns.append(rv.JALR(1, 5, 0))
    # T3c: 16-bit c.j at 0xFFE (PBMT=0) adjacent to PBMT=2 (IO) page (non-speculative IO gate!).
    s_insns += mvs.load_const64(5, va_io16_p0 + 0xFFE)
    s_insns.append(rv.JALR(1, 5, 0))
    s_insns.append(rv.ADD(8, 8, 18))

    # T4a: Non-canonical Sv48 straddle 0x0000_7FFF_FFFF_FFFE -> 0x0000_8000_0000_0000 (scause=12, sepc=PC, stval=PC+2).
    emit_trap_jump(va_noncan_sv48 + 0xFFE)

    # T4b: Switch satp to Sv39 and test non-canonical Sv39 straddle 0x0000_003F_FFFF_FFFE -> 0x0000_0040_0000_0000.
    s_insns += mvs.load_const64(5, pt39.satp(asid=2))
    s_insns.append(pp.csrrw(0, mvs.CSR_SATP, 5))
    s_insns.append(mvs.sfence_vma())
    emit_trap_jump(va_noncan_sv39 + 0xFFE)

    # Return to M-mode via ecall (M-mode trap handler at pa_m_hdlr checks cause 9 -> jumps to pa_m_pmp_test).
    s_insns += mvs.load_const64(27, pa_m_pmp_test)
    s_insns.append(pp.ecall())
    img.write_words(pa_s_main, s_insns)

    # T5: M-mode + U-mode mid-line 4-byte PMP boundary (pa_pmp_page+0xFFC..0xFFF NA4 X=0 inside 64B line!).
    m_pmp: list[int] = []
    # Disable translation (satp = 0) and install PMP0 = NA4 locked/unlocked deny at pa_pmp_page + 0xFFC, PMP1 = full RAM RWX.
    m_pmp.append(pp.csrrw(0, mvs.CSR_SATP, 0))
    m_pmp.append(mvs.sfence_vma())
    m_pmp += mvs.load_const64(5, (pa_pmp_page + 0xFFC) >> 2)
    m_pmp.append(pp.csrrw(0, pp.CSR_PMPADDR0, 5))
    m_pmp += mvs.load_const64(5, (1 << 46) - 1)
    m_pmp.append(pp.csrrw(0, pp.CSR_PMPADDR1, 5))
    # pmpcfg0: entry0 = 0x90 (L=1, A=NA4=2, R=0, W=0, X=0 -> denies M-mode too!), entry1 = 0x1f (NAPOT RWX).
    m_pmp += mvs.load_const64(5, (0x1F << 8) | 0x90)
    m_pmp.append(pp.csrrw(0, pp.CSR_PMPCFG0, 5))
    m_pmp.append(0x0000100F)  # fence.i
    # T5a: 16-bit c.j at pa_pmp_page+0xFF8 inside the same 64B line (must NOT fault!).
    m_pmp += mvs.load_const64(5, pa_pmp_page + 0xFF8)
    m_pmp.append(rv.JALR(1, 5, 0))
    m_pmp.append(rv.ADD(8, 8, 18))
    # T5b: 32-bit straddle at pa_pmp_page+0xFFA -> 0xFFC (hits locked NA4 PMP0! mcause=1, mepc=pa+0xFFA, mtval=pa+0xFFC).
    pmp_patch = len(m_pmp)
    m_pmp.extend([0] * 10)
    m_pmp += mvs.load_const64(5, pa_pmp_page + 0xFFA)
    m_pmp.append(rv.JALR(1, 5, 0))
    pmp_resume = pa_m_pmp_test + len(m_pmp) * 4
    lc = mvs.load_const64(27, pmp_resume)
    lc += [rv.ADDI(0, 0, 0)] * (10 - len(lc))
    m_pmp[pmp_patch : pmp_patch + 10] = lc
    m_pmp.append(rv.XOR(8, 8, 15))
    m_pmp.append(rv.XOR(8, 8, 16))
    m_pmp.append(rv.XOR(8, 8, 17))
    # Done -> jump to HALT_ADDR.
    m_pmp += mvs.load_const64(5, HALT_ADDR)
    m_pmp.append(rv.JALR(0, 5, 0))
    img.write_words(pa_m_pmp_test, m_pmp)

    # M-mode entry at BASE_ADDR -> jumps over HALT_ADDR to BASE_ADDR + 0x100.
    img.write_words(BASE_ADDR, [rv.JAL(0, 0x100), pp.ebreak()])
    m_boot: list[int] = mvs._m_prologue_and_pmp()
    m_boot += mvs.load_const64(5, pa_m_hdlr)
    m_boot.append(pp.csrrw(0, mvs.CSR_MTVEC, 5))
    # Delegate breakpoint (3) and instruction page fault (12) to S-mode; keep ecall-S (9) in M-mode.
    m_boot += mvs.load_const64(5, (1 << 3) | (1 << 12))
    m_boot.append(pp.csrrw(0, mvs.CSR_MEDELEG, 5))
    # Enable Sv48 and drop to S-mode at pa_s_main.
    m_boot += mvs.load_const64(5, pt48.satp(asid=1))
    m_boot.append(pp.csrrw(0, mvs.CSR_SATP, 5))
    m_boot.append(mvs.sfence_vma())
    m_boot += mvs.load_const64(5, pa_s_main)
    m_boot.append(pp.csrrw(0, mvs.CSR_MEPC, 5))
    m_boot += mvs.load_const64(5, 1 << 11)  # MPP = S
    m_boot.append(pp.csrrw(0, mvs.CSR_MSTATUS, 5))
    m_boot.append(pp.mret())
    img.write_words(BASE_ADDR + 0x100, m_boot)

    img.load_physmem(pm)
    return bytes(img.buf)


def build_rvc_xpage_hext_suite() -> bytes:
    """Two-stage H-extension (Sv48+Sv48x4 & Sv39x4) RVC cross-page 0xFFE->0x1000 matrix."""
    img = mvs.ImageBuilder()
    pm = mmu.PhysMem()
    alloc = mmu.FrameAllocator(BASE_ADDR + 0x50000, BASE_ADDR + 0xD0000)

    pa_hs_main = BASE_ADDR + 0x02000
    pa_hs_hdlr = BASE_ADDR + 0x05000
    pa_m_hdlr = BASE_ADDR + 0x05800
    pa_vs_hdlr = BASE_ADDR + 0x20000
    pa_vs_entry = BASE_ADDR + 0x21000
    # Non-contiguous guest code HPAs:
    pa_ok_p0 = BASE_ADDR + 0x22000
    pa_ok_p1 = BASE_ADDR + 0x25000     # non-contiguous HPA!
    pa_gpf_p0 = BASE_ADDR + 0x23000
    pa_imp_p0 = BASE_ADDR + 0x24000
    pa_vspf_p0 = BASE_ADDR + 0x26000
    pa_cj_p0 = BASE_ADDR + 0x27000
    pa_fall_p0 = BASE_ADDR + 0x28000
    pa_sv39x4_p0 = BASE_ADDR + 0x29000

    # Guest virtual addresses (GVA) and Guest physical addresses (GPA).
    gva_vs_hdlr = 0x0000_0000_1000_0000
    gva_vs_entry = 0x0000_0000_1000_1000
    gva_ok_p0 = 0x0000_0000_1001_0000       # +0x1000 -> discontiguous GPA & HPA!
    gva_gpf_p0 = 0x0000_0000_1002_0000      # +0x1000 -> GPA unmapped in G-stage (GPF 20, htinst=0)
    gva_imp_p0 = 0x0000_0000_1003_0000      # +0x1000 -> VS L0 PT GPA unmapped in G-stage (GPF 20, htinst=0x3000!)
    gva_vspf_p0 = 0x0000_0000_1004_0000     # +0x1000 -> unmapped in VS-stage (delegated VS PF 12!)
    gva_dbl_p0 = 0x0000_0000_1005_0000      # P0 & P1 BOTH unmapped in G-stage (must report P0!)
    gva_cj_p0 = 0x0000_0000_1006_0000       # 16b c.j at 0xFFE, P1 unmapped in G-stage (NO leak!)
    gva_fall_p0 = 0x0000_0000_1007_0000     # 16b c.addi at 0xFFE falling through into G-stage unmapped P1!

    # Guest physical addresses (intentionally distinct from HPAs!).
    gpa_vs_hdlr = 0x0000_0000_4000_0000
    gpa_vs_entry = 0x0000_0000_4000_1000
    gpa_ok_p0 = 0x0000_0000_4001_0000
    gpa_ok_p1 = 0x0000_0000_4009_0000       # discontiguous GPA!
    gpa_gpf_p0 = 0x0000_0000_4002_0000
    gpa_gpf_p1_unmapped = 0x0000_0000_400A_0000
    gpa_imp_p0 = 0x0000_0000_4003_0000
    gpa_vspf_p0 = 0x0000_0000_4004_0000
    gpa_dbl_p0_unmapped = 0x0000_0000_400B_0000
    gpa_dbl_p1_unmapped = 0x0000_0000_400C_0000
    gpa_cj_p0 = 0x0000_0000_4005_0000
    gpa_cj_p1_unmapped = 0x0000_0000_400D_0000
    gpa_fall_p0 = 0x0000_0000_4006_0000
    gpa_fall_p1_unmapped = 0x0000_0000_400E_0000

    # Place guest code on HPAs.
    # (a) gva_ok_p0+0xFFE -> gva_ok_p0+0x1000: 32b addi s2, s2, 61, then c.jr ra
    _place_straddle32(img, pa_ok_p0 + 0xFFE, pa_ok_p1 + 0x000, rv.ADDI(18, 18, 61))
    _place_halfwords(img, pa_ok_p1 + 0x002, [rvc.c_jr(1)])
    # (b) gva_gpf_p0+0xFFE: 32b addi straddling into G-stage unmapped gpa_gpf_p1_unmapped
    _place_halfwords(img, pa_gpf_p0 + 0xFFE, [rv.ADDI(18, 18, 62) & 0xFFFF])
    # (c) gva_imp_p0+0xFFE: 32b addi straddling into P1 whose VS L0 PT sits at unmapped G-stage GPA!
    _place_halfwords(img, pa_imp_p0 + 0xFFE, [rv.ADDI(18, 18, 63) & 0xFFFF])
    # (d) gva_vspf_p0+0xFFE: 32b addi straddling into VS-unmapped P1!
    _place_halfwords(img, pa_vspf_p0 + 0xFFE, [rv.ADDI(18, 18, 64) & 0xFFFF])
    # (f) gva_cj_p0: +0xFF8: c.addi s2, 17; +0xFFA: c.jr ra; +0xFFE: c.j -6 -> +0xFF8
    _place_halfwords(img, pa_cj_p0 + 0xFF8, [rvc.c_addi(18, 17), rvc.c_jr(1), rvc.c_nop(), rvc.c_j(-6)])
    # (g) gva_fall_p0+0xFFE: 16b c.addi s2, 23 falling through into G-stage unmapped P1!
    _place_halfwords(img, pa_fall_p0 + 0xFFE, [rvc.c_addi(18, 23)])
    # (h) Sv39x4 41-bit GPA boundary: GPA 0x0000_01FF_FFFF_F000 (bare VS-stage!) -> +0xFFE straddles 0x0000_0200_0000_0000!
    _place_halfwords(img, pa_sv39x4_p0 + 0xFFE, [rv.ADDI(18, 18, 65) & 0xFFFF])

    # VS-mode trap handler (handles delegated VS PF 12 -> records into a2..a4 and srets to x21).
    _emit_vs_handler(img, pa_vs_hdlr, resume_reg=21)

    # VS-mode trampoline at gva_vs_entry: dispatches to a0 (x10), returns via ecall (cause 10 -> HS).
    vs_code = [
        pp.csrrw(0, mvs.CSR_STVEC, 11),  # vstvec = a1 (gva_vs_hdlr)
        rv.JALR(1, 10, 0),
        pp.ecall(),
    ]
    img.write_words(pa_vs_entry, vs_code)

    # Build VS-stage (Sv48) page tables in guest-physical space (mapped 1:1 to a dedicated PT GPA range).
    # We put VS PT frames at GPA = HPA (BASE_ADDR + 0x50000..0x7FFFF) and map that range in G-stage!
    vs_alloc = mmu.FrameAllocator(BASE_ADDR + 0x50000, BASE_ADDR + 0x80000)
    g_alloc = mmu.FrameAllocator(BASE_ADDR + 0x80000, BASE_ADDR + 0xD0000)

    vs_pt = mmu.PageTableBuilder(pm, mmu.SV48, vs_alloc)
    vs_pt.map(gva_vs_hdlr, gpa_vs_hdlr, mmu.PAGE_4K, "RXAD")
    vs_pt.map(gva_vs_entry, gpa_vs_entry, mmu.PAGE_4K, "RXAD")
    vs_pt.map(gva_ok_p0, gpa_ok_p0, mmu.PAGE_4K, "RXAD")
    vs_pt.map(gva_ok_p0 + 0x1000, gpa_ok_p1, mmu.PAGE_4K, "RXAD")
    vs_pt.map(gva_gpf_p0, gpa_gpf_p0, mmu.PAGE_4K, "RXAD")
    vs_pt.map(gva_gpf_p0 + 0x1000, gpa_gpf_p1_unmapped, mmu.PAGE_4K, "RXAD")
    # For implicit VS-PTW G-stage fault: map gva_imp_p0 normally (in 2 MiB region 0x1003_0000),
    # and map gva_imp_p0 + 0x1000 (wait: P0=0x101F_F000 -> P1=0x1020_0000 crosses a 2 MiB L1 boundary so P1 uses a DIFFERENT L0 table!).
    # Let's place gva_imp_p0 at 0x0000_0000_101F_F000 so P1=0x0000_0000_1020_0000 has its own L0 page table frame!
    gva_imp_p0 = 0x0000_0000_101F_F000
    vs_pt.map(gva_imp_p0, gpa_imp_p0, mmu.PAGE_4K, "RXAD")
    # Allocate a dedicated unmapped-in-G-stage GPA for P1's L0 page table!
    # Look: walk L3->L2->L1 for gva_imp_p0 + 0x1000 (0x1020_0000) and install a non-leaf L1 PTE pointing to gpa_bad_l0_pt!
    gpa_bad_l0_pt = 0x0000_0000_400F_0000  # NOT mapped in G-stage!
    # First map a dummy page at 0x1020_0000 to create L3/L2/L1 tables, then overwrite the L1 PTE to point to gpa_bad_l0_pt!
    vs_pt.map(gva_imp_p0 + 0x1000, gpa_ok_p1, mmu.PAGE_4K, "RXAD")
    # Locate the L1 entry for 0x1020_0000 in vs_pt:
    va_imp_p1 = gva_imp_p0 + 0x1000
    l3_pte = pm.read64(vs_pt.root + ((va_imp_p1 >> 39) & 0x1FF) * 8)
    l2_base = ((l3_pte >> 10) & ((1 << 44) - 1)) << 12
    l2_pte = pm.read64(l2_base + ((va_imp_p1 >> 30) & 0x1FF) * 8)
    l1_base = ((l2_pte >> 10) & ((1 << 44) - 1)) << 12
    l1_idx = (va_imp_p1 >> 21) & 0x1FF
    pm.write64(l1_base + l1_idx * 8, ((gpa_bad_l0_pt >> 12) << 10) | 1)  # V=1 non-leaf -> gpa_bad_l0_pt!

    vs_pt.map(gva_vspf_p0, gpa_vspf_p0, mmu.PAGE_4K, "RXAD")
    # gva_vspf_p0 + 0x1000 intentionally unmapped in VS-stage!
    vs_pt.map(gva_dbl_p0, gpa_dbl_p0_unmapped, mmu.PAGE_4K, "RXAD")
    vs_pt.map(gva_dbl_p0 + 0x1000, gpa_dbl_p1_unmapped, mmu.PAGE_4K, "RXAD")
    vs_pt.map(gva_cj_p0, gpa_cj_p0, mmu.PAGE_4K, "RXAD")
    vs_pt.map(gva_cj_p0 + 0x1000, gpa_cj_p1_unmapped, mmu.PAGE_4K, "RXAD")
    vs_pt.map(gva_fall_p0, gpa_fall_p0, mmu.PAGE_4K, "RXAD")
    vs_pt.map(gva_fall_p0 + 0x1000, gpa_fall_p1_unmapped, mmu.PAGE_4K, "RXAD")

    # Build G-stage (Sv48x4) page table!
    g_pt = mmu.PageTableBuilder(pm, mmu.SV48X4, g_alloc)
    # Map VS page table RAM (BASE_ADDR + 0x50000..0x7FFFF) readable in G-stage (RWUAD).
    g_pt.map_range(BASE_ADDR + 0x50000, BASE_ADDR + 0x50000, 0x30000, mmu.PAGE_4K, "RWUAD")
    g_pt.map(gpa_vs_hdlr, pa_vs_hdlr, mmu.PAGE_4K, "RXUAD")
    g_pt.map(gpa_vs_entry, pa_vs_entry, mmu.PAGE_4K, "RXUAD")
    g_pt.map(gpa_ok_p0, pa_ok_p0, mmu.PAGE_4K, "RXUAD")
    g_pt.map(gpa_ok_p1, pa_ok_p1, mmu.PAGE_4K, "RXUAD")
    g_pt.map(gpa_gpf_p0, pa_gpf_p0, mmu.PAGE_4K, "RXUAD")
    g_pt.map(gpa_imp_p0, pa_imp_p0, mmu.PAGE_4K, "RXUAD")
    g_pt.map(gpa_vspf_p0, pa_vspf_p0, mmu.PAGE_4K, "RXUAD")
    g_pt.map(gpa_cj_p0, pa_cj_p0, mmu.PAGE_4K, "RXUAD")
    g_pt.map(gpa_fall_p0, pa_fall_p0, mmu.PAGE_4K, "RXUAD")
    # Note: gpa_*_unmapped and gpa_bad_l0_pt are intentionally NOT mapped in g_pt!

    # Build Sv39x4 G-stage page table mapping 41-bit top GPA 0x0000_01FF_FFFF_F000 (just below 41-bit overflow!).
    gpa_sv39x4_top = 0x0000_01FF_FFFF_F000
    g_pt39 = mmu.PageTableBuilder(pm, mmu.SV39X4, g_alloc)
    g_pt39.map(gpa_sv39x4_top, pa_sv39x4_p0, mmu.PAGE_4K, "RXUAD")

    _emit_s_handler(img, pa_hs_hdlr, resume_reg=27)
    _emit_m_handler(img, pa_m_hdlr, resume_reg=27)

    # HS-mode test body at pa_hs_main (satp = Bare in HS-mode, running at PA == VA).
    hs: list[int] = []
    hs.append(rv.ADDI(8, 0, 0))   # checksum s0
    hs.append(rv.ADDI(18, 0, 0))  # guest acc s2
    hs += mvs.load_const64(5, pa_hs_hdlr)
    hs.append(pp.csrrw(0, mvs.CSR_STVEC, 5))
    # Delegate VS Instruction PF (12) to VS-mode; keep GPF (20) and VS-ecall (10) in HS-mode!
    hs += mvs.load_const64(5, 1 << 12)
    hs.append(pp.csrrw(0, mvs.CSR_HEDELEG, 5))
    hs += mvs.load_const64(5, vs_pt.satp(asid=1))
    hs.append(pp.csrrw(0, mvs.CSR_VSATP, 5))
    hs += mvs.load_const64(5, g_pt.hgatp(vmid=1))
    hs.append(pp.csrrw(0, mvs.CSR_HGATP, 5))
    hs.append(mvs.hfence_gvma())
    hs.append(mvs.hfence_vvma())

    def enter_vs_and_fold(target_gva: int, direct_epc: bool = False) -> None:
        # Sets hstatus.SPV=1, sstatus.SPP=1 (VS-mode), enters guest, traps back to HS at resume_pc.
        patch_idx = len(hs)
        hs.extend([0] * 10)
        if direct_epc:
            hs.extend(mvs.load_const64(5, target_gva))
        else:
            hs.extend(mvs.load_const64(10, target_gva))
            hs.extend(mvs.load_const64(11, gva_vs_hdlr))
            hs.extend(mvs.load_const64(21, gva_vs_entry + 8))  # ecall return inside VS
            hs.extend(mvs.load_const64(5, gva_vs_entry))
        hs.append(pp.csrrw(0, mvs.CSR_SEPC, 5))
        hs.append(rv.ADDI(5, 0, 1 << 7))  # SPV=1
        hs.append(pp.csrrs(0, mvs.CSR_HSTATUS, 5))
        hs.append(rv.ADDI(5, 0, 1 << 8))  # SPP=1 (VS-mode)
        hs.append(pp.csrrs(0, mvs.CSR_SSTATUS, 5))
        hs.append(pp.sret())
        resume_pc = pa_hs_main + len(hs) * 4
        lc = mvs.load_const64(27, resume_pc)
        lc += [rv.ADDI(0, 0, 0)] * (10 - len(lc))
        hs[patch_idx : patch_idx + 10] = lc
        # Fold scause(22), sepc(23), stval(24), htval(25), htinst(26), hstatus.GVA(bit 6 of t5=30), s2(18), a2..a4(12..14).
        hs.append(rv.XOR(8, 8, 22))
        hs.append(rv.XOR(8, 8, 23))
        hs.append(rv.XOR(8, 8, 24))
        hs.append(rv.XOR(8, 8, 25))
        hs.append(rv.XOR(8, 8, 26))
        hs.append(rv.ANDI(30, 30, 1 << 6))
        hs.append(rv.XOR(8, 8, 30))
        hs.append(rv.ADD(8, 8, 18))

    # H1: Discontiguous GPA & HPA 32-bit straddle succeeds -> returns via VS ecall (scause=10).
    enter_vs_and_fold(gva_ok_p0 + 0xFFE)
    # H2: P0 valid, P1 G-stage unmapped -> GPF 20, sepc=gva_gpf_p0+0xFFE, stval=gva_gpf_p0+0x1000, htval=gpa_gpf_p1>>2, htinst=0, GVA=1!
    enter_vs_and_fold(gva_gpf_p0 + 0xFFE)
    # H3: P0 valid, P1 implicit VS-PTW G-stage fault -> GPF 20, sepc=gva_imp_p0+0xFFE, stval=gva_imp_p0+0x1000, htval=gpa_bad_l0_pt>>2, htinst=0x3000, GVA=1!
    enter_vs_and_fold(gva_imp_p0 + 0xFFE)
    # H4: P0 valid, P1 VS-stage PF -> delegated to VS handler (a2=12, a3=gva_vspf_p0+0xFFE, a4=gva_vspf_p0+0x1000), then VS ecall -> HS!
    enter_vs_and_fold(gva_vspf_p0 + 0xFFE)
    hs.append(rv.XOR(8, 8, 12))
    hs.append(rv.XOR(8, 8, 13))
    hs.append(rv.XOR(8, 8, 14))
    # H5: P0 & P1 BOTH G-stage unmapped -> must report P0 (sepc=stval=gva_dbl_p0+0xFFE, htval=gpa_dbl_p0_unmapped>>2, htinst=0)!
    enter_vs_and_fold(gva_dbl_p0 + 0xFFE)
    # H6: 16-bit c.j at 0xFFE with P1 G-stage unmapped -> ZERO fault leak, returns via VS ecall (scause=10)!
    enter_vs_and_fold(gva_cj_p0 + 0xFFE)
    # H7: 16-bit c.addi at 0xFFE falling through into G-stage unmapped P1 -> GPF 20, sepc=stval=gva_fall_p0+0x1000, htval=gpa_fall_p1_unmapped>>2!
    enter_vs_and_fold(gva_fall_p0 + 0xFFE)

    # H8: Sv39x4 41-bit GPA overflow straddle (vsatp=Bare, hgatp=Sv39x4, PC=0x0000_01FF_FFFF_FFFE -> 0x0000_0200_0000_0000)!
    hs.append(pp.csrrw(0, mvs.CSR_VSATP, 0))
    hs += mvs.load_const64(5, g_pt39.hgatp(vmid=2))
    hs.append(pp.csrrw(0, mvs.CSR_HGATP, 5))
    hs.append(mvs.hfence_gvma())
    hs.append(mvs.hfence_vvma())
    enter_vs_and_fold(gpa_sv39x4_top + 0xFFE, direct_epc=True)

    # Return to M-mode via ecall -> HALT_ADDR.
    hs += mvs.load_const64(27, HALT_ADDR)
    hs.append(pp.ecall())
    img.write_words(pa_hs_main, hs)

    # M-mode boot.
    img.write_words(BASE_ADDR, [rv.JAL(0, 0x100), pp.ebreak()])
    m_boot: list[int] = mvs._m_prologue_and_pmp()
    m_boot += mvs.load_const64(5, pa_m_hdlr)
    m_boot.append(pp.csrrw(0, mvs.CSR_MTVEC, 5))
    # Delegate VS-ecall (10), Inst PF (12), Inst GPF (20) to HS-mode; keep HS-ecall (9) in M-mode.
    m_boot += mvs.load_const64(5, (1 << 10) | (1 << 12) | (1 << 20))
    m_boot.append(pp.csrrw(0, mvs.CSR_MEDELEG, 5))
    m_boot += mvs.load_const64(5, pa_hs_main)
    m_boot.append(pp.csrrw(0, mvs.CSR_MEPC, 5))
    m_boot += mvs.load_const64(5, 1 << 11)  # MPP = HS
    m_boot.append(pp.csrrw(0, mvs.CSR_MSTATUS, 5))
    m_boot.append(pp.mret())
    img.write_words(BASE_ADDR + 0x100, m_boot)

    img.load_physmem(pm)
    return bytes(img.buf)


RVC_XPAGE_SPIKE_SUITES: dict[str, tuple] = {
    "spike_rvc_xpage_bpu_svpbmt": (build_rvc_xpage_bpu_svpbmt_suite, 3),
    "spike_rvc_xpage_hext": (build_rvc_xpage_hext_suite, 3),
}
