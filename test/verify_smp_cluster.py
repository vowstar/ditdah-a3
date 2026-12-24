#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""Multi-core DitDahA3Cluster SMP verification gate (Crossbar/Ring, 2c/4c/5c/8c VLEN=256, RVV 1.0, L1D prefetch)."""

from __future__ import annotations

import argparse
import json
import os
import shutil
import struct
import subprocess
import sys
import tempfile
import time
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(REPO_ROOT / "test"))

import priv_pmp_helpers as pp
import rv64i_model as rv

DRAM_BASE = 0x8000_0000
DRAM_SIZE = 0x0020_0000  # 2 MiB
CLINT_BASE = 0x0200_0000
CLINT_SIZE = 0x0001_0000
MMIO_GUARD_BASE = 0x1000_0000
MMIO_GUARD_SIZE = 0x0000_1000

# Shared mailbox / test data addresses inside DRAM
TEST_DONE_ADDR = 0x8000_F000

# Test 1: Cross-core cache coherence + back-invalidation + DCT
T1_LINES_BASE = 0x8001_0000
T1_FLAG_H0 = 0x8001_1000
T1_DONE_BASE = 0x8001_1100
T1_RES_BASE = 0x8001_2000

# Test 2: Cross-core AMOADD.D + LR.D/SC.D spinlock + external snoop SC failure
T2_AMO_CNT = 0x8002_0000
T2_LOCK = 0x8002_0040
T2_LOCK_CNT = 0x8002_0080
T2_SC_LINE = 0x8002_00C0
T2_SC_SYNC_A = 0x8002_0100
T2_SC_SYNC_B = 0x8002_0140
T2_SC_RES = 0x8002_0180
T2_BARRIER = 0x8002_01C0
T2_DONE_BASE = 0x8002_0200
T2_ITERS = 12

# Test 3: CLINT MSIP IPI + Multi-Hart Sv48 Paging
T3_PT_L3 = 0x8003_0000
T3_PT_L2_LOW = 0x8003_1000
T3_PT_L2_HI = 0x8003_2000
T3_PT_L1_HI = 0x8003_3000
T3_PT_L0_HI = 0x8003_4000
T3_READY_BASE = 0x8003_5000
T3_IPI_CNT_BASE = 0x8003_5400
T3_DONE_BASE = 0x8003_5800
T3_SHARED_PA = 0x8003_8000
T3_SHARED_VA = 0x0000_1234_5000_0000  # VPN[3]=0x24, VPN[2]=0xD1, VPN[1]=0x80, VPN[0]=0x00

# Test 4: Coherent DMA RN-I (ReadOnce dirty L1D/L2 + WriteUniqueFull zero-flush)
T4_DMA_SRC = 0x8004_0000
T4_DMA_DST = 0x8004_0040
T4_DMA_GO = 0x8004_0080
T4_DMA_DONE = 0x8004_00C0
T4_H1_CACHED = 0x8004_0100
T4_H1_VERIFY = 0x8004_0140

# Test 5: L2 capacity eviction -> Shared L3 dirty absorption, L3 hits & dirty victim writeback
T5_DATA_BASE = 0x8005_0000
T5_H0_READY = 0x8005_8000
T5_H1_OK = 0x8005_8040
T5_LINES = 12
T5_STRIDE = 0x400  # 1024B maps all 12 lines to L2 set 0 (8-way 8 KiB L2) -> forces 4+ dirty L2 evictions into L3

# Test 6: Multi-hart coherent RVV 1.0 (vse32.v -> atomic flag -> vle32.v + vadd.vv + vredsum.vs + vse32.v -> verify)
T6_VEC_A = 0x8006_0000
T6_VEC_B = 0x8006_0080
T6_VEC_C = 0x8006_0100
T6_FLAG_H0 = 0x8006_0200
T6_FLAG_H1 = 0x8006_0240
T6_H1_REDSUM = 0x8006_0280
T6_H0_VERIFY = 0x8006_02C0
T6_N_ELEMS = 32
T6_EXP_REDSUM = sum(0x3000 + 2 * i for i in range(T6_N_ELEMS))

# Test 7: L1D hardware stride prefetcher + MMIO/device non-speculative guard
T7_STREAM_BASE = 0x8007_0000
T7_STREAM_BASE2 = 0x8007_1000
T7_FLAG_READY = 0x8007_2000
T7_H1_SUM1 = 0x8007_2040
T7_H1_SUM2 = 0x8007_2080
T7_MMIO_SUM = 0x8007_20C0
T7_H1_DONE = 0x8007_2100
T7_LINES_P0 = 64
T7_LINES_P1 = 32

CSR_MSTATUS = 0x300
CSR_MEDELEG = 0x302
CSR_MIDELEG = 0x303
CSR_MIE = 0x304
CSR_MTVEC = 0x305
CSR_MEPC = 0x341
CSR_MCAUSE = 0x342
CSR_SATP = 0x180
CSR_PMPCFG0 = 0x3A0
CSR_PMPADDR0 = 0x3B0
CSR_MHARTID = 0xF14


def FENCE_RW() -> int:
    return 0x0FF0_000F


def MRET() -> int:
    return 0x3020_0073


def SFENCE_VMA() -> int:
    return 0x1200_0073


def AMO_D(funct5: int, rd: int, rs1: int, rs2: int, aq: int = 0, rl: int = 0) -> int:
    f7 = ((funct5 & 0x1F) << 2) | ((aq & 1) << 1) | (rl & 1)
    return rv.enc_r(0x2F, rd, 3, rs1, rs2, f7)


def LR_D(rd: int, rs1: int, aq: int = 0, rl: int = 0) -> int:
    return AMO_D(0x02, rd, rs1, 0, aq, rl)


def SC_D(rd: int, rs1: int, rs2: int, aq: int = 0, rl: int = 0) -> int:
    return AMO_D(0x03, rd, rs1, rs2, aq, rl)


def AMOADD_D(rd: int, rs1: int, rs2: int, aq: int = 0, rl: int = 0) -> int:
    return AMO_D(0x00, rd, rs1, rs2, aq, rl)


def AMOSWAP_D(rd: int, rs1: int, rs2: int, aq: int = 0, rl: int = 0) -> int:
    return AMO_D(0x01, rd, rs1, rs2, aq, rl)


def VSETVLI(rd: int, rs1: int, vtypei: int) -> int:
    return ((vtypei & 0x7FF) << 20) | ((rs1 & 0x1F) << 15) | (7 << 12) | ((rd & 0x1F) << 7) | 0x57


def VLE32_V(vd: int, rs1: int, vm: int = 1) -> int:
    return ((vm & 1) << 25) | ((rs1 & 0x1F) << 15) | (6 << 12) | ((vd & 0x1F) << 7) | 0x07


def VSE32_V(vs3: int, rs1: int, vm: int = 1) -> int:
    return ((vm & 1) << 25) | ((rs1 & 0x1F) << 15) | (6 << 12) | ((vs3 & 0x1F) << 7) | 0x27


def VADD_VV(vd: int, vs2: int, vs1: int, vm: int = 1) -> int:
    return ((vm & 1) << 25) | ((vs2 & 0x1F) << 20) | ((vs1 & 0x1F) << 15) | (0 << 12) | ((vd & 0x1F) << 7) | 0x57


def VADD_VX(vd: int, vs2: int, rs1: int, vm: int = 1) -> int:
    return ((vm & 1) << 25) | ((vs2 & 0x1F) << 20) | ((rs1 & 0x1F) << 15) | (4 << 12) | ((vd & 0x1F) << 7) | 0x57


def VID_V(vd: int, vm: int = 1) -> int:
    return (0x14 << 26) | ((vm & 1) << 25) | (17 << 15) | (2 << 12) | ((vd & 0x1F) << 7) | 0x57


def VMV_V_X(vd: int, rs1: int) -> int:
    return (0x17 << 26) | (1 << 25) | ((rs1 & 0x1F) << 15) | (4 << 12) | ((vd & 0x1F) << 7) | 0x57


def VREDSUM_VS(vd: int, vs2: int, vs1: int, vm: int = 1) -> int:
    return ((vm & 1) << 25) | ((vs2 & 0x1F) << 20) | ((vs1 & 0x1F) << 15) | (2 << 12) | ((vd & 0x1F) << 7) | 0x57


def VMV_X_S(rd: int, vs2: int) -> int:
    return (0x10 << 26) | (1 << 25) | ((vs2 & 0x1F) << 20) | (2 << 12) | ((rd & 0x1F) << 7) | 0x57


class Asm:
    """Minimal RV64IMA + Zicsr assembler with symbolic labels and 64-bit li."""

    def __init__(self, base: int = DRAM_BASE) -> None:
        self.base = base
        self.words: list[int] = []
        self.labels: dict[str, int] = {}
        self.fixups: list[tuple[int, str, str, tuple[int, ...]]] = []

    def pc(self) -> int:
        return self.base + len(self.words) * 4

    def label(self, name: str) -> None:
        assert name not in self.labels, f"Duplicate label {name}"
        self.labels[name] = self.pc()

    def emit(self, word: int) -> None:
        self.words.append(word & 0xFFFF_FFFF)

    def li32(self, rd: int, val: int) -> None:
        val &= 0xFFFF_FFFF
        lo = val & 0xFFF
        if lo >= 0x800:
            lo -= 0x1000
        hi = (val - lo) & 0xFFFF_FFFF
        if hi != 0:
            self.emit(rv.LUI(rd, hi))
            if lo != 0:
                self.emit(rv.ADDIW(rd, rd, lo))
        else:
            self.emit(rv.ADDI(rd, 0, lo))

    def li64(self, rd: int, val: int, tmp: int = 31) -> None:
        val &= 0xFFFF_FFFF_FFFF_FFFF
        if -(1 << 31) <= (val if val < (1 << 63) else val - (1 << 64)) < (1 << 31):
            lo = val & 0xFFF
            if lo >= 0x800:
                lo -= 0x1000
            hi = (val - lo) & 0xFFFF_FFFF
            if hi != 0:
                self.emit(rv.LUI(rd, hi))
                if lo != 0:
                    self.emit(rv.ADDI(rd, rd, lo))
            else:
                self.emit(rv.ADDI(rd, 0, lo))
            return
        # Load upper 32 bits, shift left 32, add lower 32 bits (handling sign ext)
        lo32 = val & 0xFFFF_FFFF
        lo_signed = lo32 - (1 << 32) if lo32 >= (1 << 31) else lo32
        hi32 = ((val - lo_signed) >> 32) & 0xFFFF_FFFF
        self.li32(rd, hi32)
        self.emit(rv.SLLI(rd, rd, 32))
        if lo_signed != 0:
            lo12 = lo_signed & 0xFFF
            if lo12 >= 0x800:
                lo12 -= 0x1000
            mid = (lo_signed - lo12) & 0xFFFF_FFFF
            if mid != 0:
                self.emit(rv.LUI(tmp, mid))
                self.emit(rv.ADD(rd, rd, tmp))
            if lo12 != 0:
                self.emit(rv.ADDI(rd, rd, lo12))

    def la(self, rd: int, target: str) -> None:
        idx = len(self.words)
        self.emit(0)
        self.emit(0)
        self.fixups.append((idx, "la", target, (rd,)))

    def j(self, target: str) -> None:
        idx = len(self.words)
        self.emit(0)
        self.fixups.append((idx, "jal", target, (0,)))

    def beq(self, rs1: int, rs2: int, target: str) -> None:
        idx = len(self.words)
        self.emit(0)
        self.fixups.append((idx, "beq", target, (rs1, rs2)))

    def bne(self, rs1: int, rs2: int, target: str) -> None:
        idx = len(self.words)
        self.emit(0)
        self.fixups.append((idx, "bne", target, (rs1, rs2)))

    def blt(self, rs1: int, rs2: int, target: str) -> None:
        idx = len(self.words)
        self.emit(0)
        self.fixups.append((idx, "blt", target, (rs1, rs2)))

    def bge(self, rs1: int, rs2: int, target: str) -> None:
        idx = len(self.words)
        self.emit(0)
        self.fixups.append((idx, "bge", target, (rs1, rs2)))

    def build(self) -> bytes:
        for idx, kind, target, args in self.fixups:
            assert target in self.labels, f"Unknown label {target}"
            pc = self.base + idx * 4
            off = self.labels[target] - pc
            if kind == "jal":
                self.words[idx] = rv.JAL(args[0], off) & 0xFFFF_FFFF
            elif kind == "beq":
                self.words[idx] = rv.BEQ(args[0], args[1], off) & 0xFFFF_FFFF
            elif kind == "bne":
                self.words[idx] = rv.BNE(args[0], args[1], off) & 0xFFFF_FFFF
            elif kind == "blt":
                self.words[idx] = rv.BLT(args[0], args[1], off) & 0xFFFF_FFFF
            elif kind == "bge":
                self.words[idx] = rv.BGE(args[0], args[1], off) & 0xFFFF_FFFF
            elif kind == "la":
                lo = off & 0xFFF
                if lo >= 0x800:
                    lo -= 0x1000
                hi = (off - lo) & 0xFFFF_FFFF
                self.words[idx] = rv.AUIPC(args[0], hi) & 0xFFFF_FFFF
                self.words[idx + 1] = rv.ADDI(args[0], args[0], lo) & 0xFFFF_FFFF
            else:
                raise ValueError(kind)
        return b"".join(struct.pack("<I", w) for w in self.words)


# Register aliases
ZERO, RA, SP = 0, 1, 2
T0, T1, T2, T3, T4, T5, T6 = 5, 6, 7, 28, 29, 30, 31
S0, S1, S2, S3, S4, S5, S6 = 8, 9, 18, 19, 20, 21, 22
A0, A1, A2, A3, A4, A5 = 10, 11, 12, 13, 14, 15


def expected_t1_line_word(line_idx: int, word_idx: int) -> int:
    return (0xA300_0000_0000_0000 | (line_idx << 16) | (word_idx << 4) | 0x5) & 0xFFFF_FFFF_FFFF_FFFF


def expected_t1_h0_checksum() -> int:
    acc = 0
    for k in range(4):
        for w in range(8):
            acc = (acc ^ expected_t1_line_word(k, w)) & 0xFFFF_FFFF_FFFF_FFFF
            acc = (acc + (k * 8 + w + 1)) & 0xFFFF_FFFF_FFFF_FFFF
    return acc


def expected_t1_sec_word(hart: int, word_idx: int) -> int:
    return (0xB400_0000_0000_0000 | (hart << 24) | (word_idx << 8) | 0x99) & 0xFFFF_FFFF_FFFF_FFFF


def build_test1_coherence(harts: int) -> bytes:
    """Test 1: Cross-core cache coherence + L1D back-invalidation + DCT."""
    a = Asm()
    a.emit(pp.csrr(S0, CSR_MHARTID))
    a.bne(S0, ZERO, "sec_hart")

    # Hart 0: write 4 dirty 64B lines (32 dwords) in L1D/L2
    a.li64(A0, T1_LINES_BASE)
    a.li64(S1, 0xA300_0000_0000_0000)
    a.emit(rv.ADDI(T0, ZERO, 0))  # k = 0..3
    a.emit(rv.ADDI(T4, ZERO, 4))
    a.label("h0_k_loop")
    a.emit(rv.ADDI(T1, ZERO, 0))  # w = 0..7
    a.emit(rv.ADDI(T5, ZERO, 8))
    a.label("h0_w_loop")
    a.emit(rv.SLLI(T2, T0, 16))
    a.emit(rv.SLLI(T3, T1, 4))
    a.emit(rv.OR(T2, T2, T3))
    a.emit(rv.ORI(T2, T2, 0x5))
    a.emit(rv.OR(T2, T2, S1))
    a.emit(rv.SD(A0, T2, 0))
    a.emit(rv.ADDI(A0, A0, 8))
    a.emit(rv.ADDI(T1, T1, 1))
    a.blt(T1, T5, "h0_w_loop")
    a.emit(rv.ADDI(T0, T0, 1))
    a.blt(T0, T4, "h0_k_loop")

    a.emit(FENCE_RW())
    a.li64(A1, T1_FLAG_H0)
    a.emit(rv.ADDI(T0, ZERO, 1))
    a.emit(rv.SD(A1, T0, 0))

    # Wait for all secondary harts h=1..harts-1 to finish
    a.emit(rv.ADDI(S2, ZERO, 1))
    a.emit(rv.ADDI(S3, ZERO, harts))
    a.li64(S4, T1_DONE_BASE)
    a.label("h0_wait_loop")
    a.emit(rv.SLLI(T0, S2, 6))
    a.emit(rv.ADD(T1, S4, T0))
    a.label("h0_poll_one")
    a.emit(rv.LD(T2, T1, 0))
    a.beq(T2, ZERO, "h0_poll_one")
    a.emit(rv.ADDI(S2, S2, 1))
    a.blt(S2, S3, "h0_wait_loop")

    a.emit(FENCE_RW())
    # Read secondary harts' dirty lines (T1_LINES_BASE + (4 + h) * 64) and accumulate
    a.emit(rv.ADDI(S5, ZERO, 0))  # acc
    a.emit(rv.ADDI(S2, ZERO, 1))
    a.label("h0_chk_h")
    a.emit(rv.ADDI(T0, S2, 4))
    a.emit(rv.SLLI(T0, T0, 6))
    a.li64(A0, T1_LINES_BASE)
    a.emit(rv.ADD(A0, A0, T0))
    a.emit(rv.ADDI(T1, ZERO, 0))
    a.emit(rv.ADDI(T5, ZERO, 8))
    a.label("h0_chk_w")
    a.emit(rv.LD(T2, A0, 0))
    a.emit(rv.XOR(S5, S5, T2))
    a.emit(rv.ADDI(A0, A0, 8))
    a.emit(rv.ADDI(T1, T1, 1))
    a.blt(T1, T5, "h0_chk_w")
    a.emit(rv.ADDI(S2, S2, 1))
    a.blt(S2, S3, "h0_chk_h")

    a.li64(A2, T1_RES_BASE)
    a.emit(rv.SD(A2, S5, 0))
    a.emit(FENCE_RW())
    a.li64(A3, TEST_DONE_ADDR)
    a.li64(T0, 0x600D_0001)
    a.emit(rv.SD(A3, T0, 0))
    a.label("park_h0")
    a.j("park_h0")

    # Secondary harts: wait for H0, read lines 0..3 -> checksum, write own dirty line 4+h
    a.label("sec_hart")
    a.li64(A1, T1_FLAG_H0)
    a.label("sec_wait")
    a.emit(rv.LD(T0, A1, 0))
    a.beq(T0, ZERO, "sec_wait")
    a.emit(FENCE_RW())

    a.li64(A0, T1_LINES_BASE)
    a.emit(rv.ADDI(S5, ZERO, 0))  # checksum
    a.emit(rv.ADDI(T0, ZERO, 0))  # idx = 0..31
    a.emit(rv.ADDI(T4, ZERO, 32))
    a.label("sec_rd_loop")
    a.emit(rv.LD(T2, A0, 0))
    a.emit(rv.XOR(S5, S5, T2))
    a.emit(rv.ADDI(T3, T0, 1))
    a.emit(rv.ADD(S5, S5, T3))
    a.emit(rv.ADDI(A0, A0, 8))
    a.emit(rv.ADDI(T0, T0, 1))
    a.blt(T0, T4, "sec_rd_loop")

    # Store checksum at T1_RES_BASE + h * 64
    a.li64(A2, T1_RES_BASE)
    a.emit(rv.SLLI(T0, S0, 6))
    a.emit(rv.ADD(A2, A2, T0))
    a.emit(rv.SD(A2, S5, 0))

    # Write dirty line 4 + h
    a.emit(rv.ADDI(T0, S0, 4))
    a.emit(rv.SLLI(T0, T0, 6))
    a.li64(A0, T1_LINES_BASE)
    a.emit(rv.ADD(A0, A0, T0))
    a.li64(S1, 0xB400_0000_0000_0000)
    a.emit(rv.SLLI(S2, S0, 24))
    a.emit(rv.OR(S1, S1, S2))
    a.emit(rv.ADDI(T1, ZERO, 0))
    a.emit(rv.ADDI(T5, ZERO, 8))
    a.label("sec_wr_loop")
    a.emit(rv.SLLI(T2, T1, 8))
    a.emit(rv.ORI(T2, T2, 0x99))
    a.emit(rv.OR(T2, T2, S1))
    a.emit(rv.SD(A0, T2, 0))
    a.emit(rv.ADDI(A0, A0, 8))
    a.emit(rv.ADDI(T1, T1, 1))
    a.blt(T1, T5, "sec_wr_loop")

    a.emit(FENCE_RW())
    a.li64(A3, T1_DONE_BASE)
    a.emit(rv.SLLI(T0, S0, 6))
    a.emit(rv.ADD(A3, A3, T0))
    a.emit(rv.ADDI(T1, ZERO, 1))
    a.emit(rv.SD(A3, T1, 0))
    a.label("park_sec")
    a.j("park_sec")
    return a.build()


def build_test2_atomics(harts: int) -> bytes:
    """Test 2: External snoop LR/SC invalidation + cross-core AMOADD.D + LR/SC spinlock."""
    a = Asm()
    a.emit(pp.csrr(S0, CSR_MHARTID))
    a.emit(rv.ADDI(S1, ZERO, 1))

    # Part A: Hart 0 does LR.D on T2_SC_LINE, Hart 1 writes T2_SC_LINE, Hart 0 SC.D must fail!
    a.bne(S0, ZERO, "part_a_not_h0")
    a.li64(A0, T2_SC_LINE)
    a.li64(A1, T2_SC_SYNC_A)
    a.li64(A2, T2_SC_SYNC_B)
    a.li64(A3, T2_SC_RES)
    a.emit(LR_D(T0, A0))
    a.emit(rv.SD(A1, S1, 0))
    a.label("h0_wait_sync_b")
    a.emit(rv.LD(T1, A2, 0))
    a.beq(T1, ZERO, "h0_wait_sync_b")
    a.li64(T2, 0x1234_5678)
    a.emit(SC_D(T3, A0, T2))  # MUST fail (T3 == 1)!
    a.emit(rv.SD(A3, T3, 0))
    a.j("part_b_barrier")

    a.label("part_a_not_h0")
    a.bne(S0, S1, "part_b_barrier")
    # Hart 1 invalidates Hart 0's reservation via coherent store
    a.li64(A0, T2_SC_LINE)
    a.li64(A1, T2_SC_SYNC_A)
    a.li64(A2, T2_SC_SYNC_B)
    a.label("h1_wait_sync_a")
    a.emit(rv.LD(T0, A1, 0))
    a.beq(T0, ZERO, "h1_wait_sync_a")
    a.li64(T1, 0xDEAD_BEEF)
    a.emit(rv.SD(A0, T1, 0))
    a.emit(FENCE_RW())
    a.emit(rv.SD(A2, S1, 0))

    # Part B: All-hart barrier then race on AMOADD.D + LR/SC spinlock
    a.label("part_b_barrier")
    a.li64(A4, T2_BARRIER)
    a.emit(AMOADD_D(ZERO, A4, S1, aq=1, rl=1))
    a.emit(rv.ADDI(T4, ZERO, harts))
    a.label("barrier_spin")
    a.emit(rv.LD(T0, A4, 0))
    a.blt(T0, T4, "barrier_spin")
    a.emit(FENCE_RW())

    a.li64(S2, T2_AMO_CNT)
    a.li64(S3, T2_LOCK)
    a.li64(S4, T2_LOCK_CNT)
    a.emit(rv.ADDI(S5, ZERO, 0))
    a.emit(rv.ADDI(S6, ZERO, T2_ITERS))

    a.label("race_loop")
    # 1) Atomic fetch-add across all harts
    a.emit(AMOADD_D(ZERO, S2, S1, aq=1, rl=1))

    # 2) LR.D / SC.D spinlock acquire
    a.label("lock_retry")
    a.emit(LR_D(T0, S3, aq=1))
    a.bne(T0, ZERO, "lock_retry")
    a.emit(SC_D(T1, S3, S1, rl=1))
    a.bne(T1, ZERO, "lock_retry")

    # Critical section: non-atomic read-modify-write protected by spinlock
    a.emit(rv.LD(T2, S4, 0))
    a.emit(rv.ADDI(T2, T2, 1))
    a.emit(rv.SD(S4, T2, 0))
    a.emit(FENCE_RW())

    # Release spinlock
    a.emit(AMOSWAP_D(ZERO, S3, ZERO, rl=1))

    a.emit(rv.ADDI(S5, S5, 1))
    a.blt(S5, S6, "race_loop")

    # Mark hart done
    a.emit(FENCE_RW())
    a.li64(A5, T2_DONE_BASE)
    a.emit(rv.SLLI(T0, S0, 6))
    a.emit(rv.ADD(A5, A5, T0))
    a.emit(rv.SD(A5, S1, 0))

    a.bne(S0, ZERO, "t2_park")
    # Hart 0 waits for all harts done, then writes TEST_DONE_ADDR
    a.emit(rv.ADDI(T3, ZERO, 0))
    a.li64(A5, T2_DONE_BASE)
    a.label("t2_wait_all")
    a.emit(rv.SLLI(T0, T3, 6))
    a.emit(rv.ADD(T1, A5, T0))
    a.label("t2_poll_h")
    a.emit(rv.LD(T2, T1, 0))
    a.beq(T2, ZERO, "t2_poll_h")
    a.emit(rv.ADDI(T3, T3, 1))
    a.blt(T3, T4, "t2_wait_all")
    a.emit(FENCE_RW())
    a.li64(A0, TEST_DONE_ADDR)
    a.li64(T0, 0x600D_0002)
    a.emit(rv.SD(A0, T0, 0))
    a.label("t2_park")
    a.j("t2_park")
    return a.build()


def build_test3_ipi_sv48(harts: int) -> bytes:
    """Test 3: Hart 0 builds Sv48 page tables, wakes secondary harts via CLINT MSIP IPI, all run Sv48."""
    a = Asm()
    a.emit(pp.csrr(S0, CSR_MHARTID))
    a.emit(rv.ADDI(S1, ZERO, 1))

    # Open PMP0 NAPOT RWX across all physical memory for S-mode execution
    a.li64(T0, 0x3FFF_FFFF_FFFF_FFFF)
    a.emit(pp.csrw(CSR_PMPADDR0, T0))
    a.emit(rv.ADDI(T0, ZERO, 0x1F))
    a.emit(pp.csrw(CSR_PMPCFG0, T0))
    a.emit(pp.csrw(CSR_MEDELEG, ZERO))
    a.emit(pp.csrw(CSR_MIDELEG, ZERO))

    a.bne(S0, ZERO, "sec_ipi_setup")

    # Hart 0: build 4-level Sv48 page tables in coherent memory
    # L3[0] -> T3_PT_L2_LOW (non-leaf V=1)
    a.li64(A0, T3_PT_L3)
    a.li64(T0, ((T3_PT_L2_LOW >> 12) << 10) | 0x01)
    a.emit(rv.SD(A0, T0, 0))
    # L3[0x24] -> T3_PT_L2_HI (offset 0x24 * 8 = 0x120)
    a.li64(T0, ((T3_PT_L2_HI >> 12) << 10) | 0x01)
    a.emit(rv.SD(A0, T0, 0x120))
    # L2_LOW[2] -> 1 GiB identity leaf for 0x8000_0000 (V|R|W|X|A|D = 0xCF)
    a.li64(A1, T3_PT_L2_LOW)
    a.li64(T0, ((DRAM_BASE >> 12) << 10) | 0xCF)
    a.emit(rv.SD(A1, T0, 16))
    # L2_HI[0xD1] -> T3_PT_L1_HI (offset 0xD1 * 8 = 0x688)
    a.li64(A2, T3_PT_L2_HI)
    a.li64(T0, ((T3_PT_L1_HI >> 12) << 10) | 0x01)
    a.emit(rv.SD(A2, T0, 0x688))
    # L1_HI[0x80] -> T3_PT_L0_HI (offset 0x80 * 8 = 0x400)
    a.li64(A3, T3_PT_L1_HI)
    a.li64(T0, ((T3_PT_L0_HI >> 12) << 10) | 0x01)
    a.emit(rv.SD(A3, T0, 0x400))
    # L0_HI[0] -> 4 KiB leaf mapping T3_SHARED_VA -> T3_SHARED_PA (V|R|W|A|D = 0xC7)
    a.li64(A4, T3_PT_L0_HI)
    a.li64(T0, ((T3_SHARED_PA >> 12) << 10) | 0xC7)
    a.emit(rv.SD(A4, T0, 0))
    a.emit(FENCE_RW())

    # Wait for all secondary harts READY
    a.emit(rv.ADDI(S2, ZERO, 1))
    a.emit(rv.ADDI(S3, ZERO, harts))
    a.li64(S4, T3_READY_BASE)
    a.label("h0_wait_rdy")
    a.emit(rv.SLLI(T0, S2, 6))
    a.emit(rv.ADD(T1, S4, T0))
    a.label("h0_poll_rdy")
    a.emit(rv.LD(T2, T1, 0))
    a.beq(T2, ZERO, "h0_poll_rdy")
    a.emit(rv.ADDI(S2, S2, 1))
    a.blt(S2, S3, "h0_wait_rdy")

    # Send CLINT MSIP IPI to every secondary hart h=1..harts-1 (0x0200_0000 + 4*h)
    a.emit(rv.ADDI(S2, ZERO, 1))
    a.li64(S4, CLINT_BASE)
    a.label("h0_send_ipi")
    a.emit(rv.SLLI(T0, S2, 2))
    a.emit(rv.ADD(T1, S4, T0))
    a.emit(rv.SW(T1, S1, 0))
    a.emit(rv.ADDI(S2, S2, 1))
    a.blt(S2, S3, "h0_send_ipi")
    a.emit(FENCE_RW())
    a.j("enter_sv48")

    # Secondary harts: set M-mode trap handler, enable MSIE+MIE, signal READY, wait for IPI
    a.label("sec_ipi_setup")
    a.la(T0, "ipi_handler")
    a.emit(pp.csrw(CSR_MTVEC, T0))
    a.emit(rv.ADDI(T0, ZERO, 8))  # MIE.MSIE = bit 3
    a.emit(pp.csrw(CSR_MIE, T0))
    a.emit(rv.ADDI(T0, ZERO, 8))  # MSTATUS.MIE = bit 3
    a.emit(pp.csrs(CSR_MSTATUS, T0))
    a.li64(A0, T3_READY_BASE)
    a.emit(rv.SLLI(T0, S0, 6))
    a.emit(rv.ADD(A0, A0, T0))
    a.emit(rv.SD(A0, S1, 0))
    a.emit(FENCE_RW())
    a.label("sec_wait_ipi")
    a.emit(rv.NOP())
    a.j("sec_wait_ipi")

    # M-mode CLINT MSIP IPI trap handler
    a.label("ipi_handler")
    a.emit(pp.csrr(T0, CSR_MCAUSE))
    a.li64(T1, 0x8000_0000_0000_0003)
    a.bne(T0, T1, "ipi_bad_cause")
    # Clear own CLINT msip[hart]
    a.li64(T2, CLINT_BASE)
    a.emit(rv.SLLI(T3, S0, 2))
    a.emit(rv.ADD(T2, T2, T3))
    a.emit(rv.SW(T2, ZERO, 0))
    # Record IPI receipt
    a.li64(T2, T3_IPI_CNT_BASE)
    a.emit(rv.SLLI(T3, S0, 6))
    a.emit(rv.ADD(T2, T2, T3))
    a.emit(rv.LD(T4, T2, 0))
    a.emit(rv.ADDI(T4, T4, 1))
    a.emit(rv.SD(T2, T4, 0))
    a.emit(FENCE_RW())
    # Disable MIE and return directly to enter_sv48 in M-mode (MPP=3)
    a.emit(pp.csrw(CSR_MIE, ZERO))
    a.la(T0, "enter_sv48")
    a.emit(pp.csrw(CSR_MEPC, T0))
    a.emit(MRET())

    a.label("ipi_bad_cause")
    a.j("ipi_bad_cause")

    # Common Sv48 S-mode entry for all harts (0..harts-1)
    a.label("enter_sv48")
    a.li64(T0, (9 << 60) | (T3_PT_L3 >> 12))
    a.emit(pp.csrw(CSR_SATP, T0))
    a.emit(SFENCE_VMA())
    # Set mstatus.MPP = 1 (S-mode, bits [12:11] = 01), MIE = 0, MPIE = 0
    a.li64(T0, 1 << 11)
    a.emit(pp.csrw(CSR_MSTATUS, T0))
    a.la(T1, "smode_sv48_work")
    a.emit(pp.csrw(CSR_MEPC, T1))
    a.emit(MRET())

    # S-mode under Sv48: atomically update high 48-bit VA T3_SHARED_VA!
    a.label("smode_sv48_work")
    a.li64(A0, T3_SHARED_VA)
    a.emit(rv.ADDI(T0, S0, 1))
    a.emit(rv.SLLI(T0, T0, 8))  # (hart + 1) * 0x100
    a.emit(AMOADD_D(ZERO, A0, T0, aq=1, rl=1))
    # Write per-hart Sv48 marker at VA + 8 + hart*8
    a.emit(rv.ADDI(T1, S0, 1))
    a.emit(rv.SLLI(T1, T1, 3))
    a.emit(rv.ADD(A1, A0, T1))
    a.li64(T2, 0x5480_0000_0000_0000)
    a.emit(rv.OR(T2, T2, S0))
    a.emit(rv.SD(A1, T2, 0))
    a.emit(FENCE_RW())

    # Signal done (through identity-mapped DRAM address)
    a.li64(A2, T3_DONE_BASE)
    a.emit(rv.SLLI(T0, S0, 6))
    a.emit(rv.ADD(A2, A2, T0))
    a.emit(rv.SD(A2, S1, 0))

    a.bne(S0, ZERO, "t3_park")
    # Hart 0 waits for all harts done, then writes TEST_DONE_ADDR
    a.emit(rv.ADDI(T3, ZERO, 0))
    a.emit(rv.ADDI(T4, ZERO, harts))
    a.li64(A2, T3_DONE_BASE)
    a.label("t3_wait_all")
    a.emit(rv.SLLI(T0, T3, 6))
    a.emit(rv.ADD(T1, A2, T0))
    a.label("t3_poll_h")
    a.emit(rv.LD(T2, T1, 0))
    a.beq(T2, ZERO, "t3_poll_h")
    a.emit(rv.ADDI(T3, T3, 1))
    a.blt(T3, T4, "t3_wait_all")
    a.emit(FENCE_RW())
    a.li64(A0, TEST_DONE_ADDR)
    a.li64(T0, 0x600D_0003)
    a.emit(rv.SD(A0, T0, 0))
    a.label("t3_park")
    a.j("t3_park")
    return a.build()


def build_test4_coherent_dma(harts: int) -> bytes:
    """Test 4: Coherent DMA RN-I ReadOnce of dirty L1D/L2 + WriteUniqueFull read with zero flush."""
    a = Asm()
    a.emit(pp.csrr(S0, CSR_MHARTID))
    a.emit(rv.ADDI(S1, ZERO, 1))
    a.beq(S0, ZERO, "dma_h0")
    a.beq(S0, S1, "dma_h1")
    a.label("dma_park_other")
    a.j("dma_park_other")

    # Hart 0: write dirty 64B line at T4_DMA_SRC (NO flush!), wait H1 pre-cached, trigger DMA
    a.label("dma_h0")
    a.li64(A0, T4_DMA_SRC)
    a.li64(S2, 0xD000_0000_0000_0000)
    a.emit(rv.ADDI(T0, ZERO, 0))
    a.emit(rv.ADDI(T4, ZERO, 8))
    a.label("h0_dma_wr")
    a.emit(rv.SLLI(T1, T0, 8))
    a.emit(rv.ORI(T1, T1, 0xA3))
    a.emit(rv.OR(T1, T1, S2))
    a.emit(rv.SD(A0, T1, 0))
    a.emit(rv.ADDI(A0, A0, 8))
    a.emit(rv.ADDI(T0, T0, 1))
    a.blt(T0, T4, "h0_dma_wr")
    a.emit(FENCE_RW())

    # Wait until Hart 1 has pre-cached stale T4_DMA_DST into its private L1D/L2
    a.li64(A1, T4_H1_CACHED)
    a.label("h0_wait_h1")
    a.emit(rv.LD(T0, A1, 0))
    a.beq(T0, ZERO, "h0_wait_h1")

    # Signal C++ DMA RN-I master to run ReadOnce(T4_DMA_SRC) + WriteUniqueFull(T4_DMA_DST)
    a.li64(A2, T4_DMA_GO)
    a.emit(rv.SD(A2, S1, 0))
    a.emit(FENCE_RW())
    a.label("h0_dma_park")
    a.j("h0_dma_park")

    # Hart 1: pre-load stale T4_DMA_DST into L1D/L2, signal Hart 0, wait DMA_DONE, verify zero-flush!
    a.label("dma_h1")
    a.li64(A0, T4_DMA_DST)
    a.emit(rv.LD(S3, A0, 0))  # Brings old 0x2222... line into Hart 1's L1D & L2!
    a.emit(FENCE_RW())
    a.li64(A1, T4_H1_CACHED)
    a.emit(rv.SD(A1, S1, 0))
    a.emit(FENCE_RW())

    a.li64(A2, T4_DMA_DONE)
    a.label("h1_wait_dma")
    a.emit(rv.LD(T0, A2, 0))
    a.beq(T0, ZERO, "h1_wait_dma")
    a.emit(FENCE_RW())

    # Immediately read all 8 dwords of T4_DMA_DST with ZERO software cache flush!
    a.li64(A0, T4_DMA_DST)
    a.li64(S2, 0xE000_0000_0000_0000)
    a.emit(rv.ADDI(T0, ZERO, 0))
    a.emit(rv.ADDI(T4, ZERO, 8))
    a.emit(rv.ADDI(S4, ZERO, 1))  # ok = 1
    a.label("h1_chk_dma")
    a.emit(rv.LD(T1, A0, 0))
    a.emit(rv.SLLI(T2, T0, 8))
    a.emit(rv.ORI(T2, T2, 0x5A))
    a.emit(rv.OR(T2, T2, S2))
    a.beq(T1, T2, "h1_chk_ok")
    a.emit(rv.ADDI(S4, ZERO, 0))
    a.label("h1_chk_ok")
    a.emit(rv.ADDI(A0, A0, 8))
    a.emit(rv.ADDI(T0, T0, 1))
    a.blt(T0, T4, "h1_chk_dma")

    a.li64(A3, T4_H1_VERIFY)
    a.emit(rv.SD(A3, S4, 0))
    a.emit(FENCE_RW())
    a.li64(A4, TEST_DONE_ADDR)
    a.li64(T0, 0x600D_0004)
    a.emit(rv.SD(A4, T0, 0))
    a.label("h1_dma_park")
    a.j("h1_dma_park")
    return a.build()


def build_test5_l3_eviction_hit(harts: int) -> bytes:
    """Test 5: Hart 0 overflows 8-way L2 set 0 (12 dirty lines) into L3; Hart 1 reads & verifies all 12."""
    a = Asm()
    a.emit(pp.csrr(S0, CSR_MHARTID))
    a.emit(rv.ADDI(S1, ZERO, 1))
    a.beq(S0, ZERO, "t5_h0")
    a.beq(S0, S1, "t5_h1")
    a.label("t5_park_other")
    a.j("t5_park_other")

    # Hart 0: write 12 lines strided by 1024B (overflowing 8-way 8 KiB L2 set 0 -> dirty WB into L3)
    a.label("t5_h0")
    a.li64(A0, T5_DATA_BASE)
    a.li64(S2, 0x55AA_0000_0000_0000)
    a.emit(rv.ADDI(T0, ZERO, 0))
    a.emit(rv.ADDI(T4, ZERO, T5_LINES))
    a.label("t5_h0_wr")
    a.emit(rv.SLLI(T1, T0, 16))
    a.emit(rv.ORI(T1, T1, 0x33))
    a.emit(rv.OR(T1, T1, S2))
    a.emit(rv.SD(A0, T1, 0))
    a.emit(rv.ADDI(A0, A0, T5_STRIDE))
    a.emit(rv.ADDI(T0, T0, 1))
    a.blt(T0, T4, "t5_h0_wr")
    a.emit(FENCE_RW())
    a.li64(A1, T5_H0_READY)
    a.emit(rv.SD(A1, S1, 0))
    a.emit(FENCE_RW())
    a.label("t5_h0_park")
    a.j("t5_h0_park")

    # Hart 1: wait for Hart 0, read all 12 lines (hitting dirty L3 + L3 victim DRAM + L2 snoops)
    a.label("t5_h1")
    a.li64(A1, T5_H0_READY)
    a.label("t5_h1_wait")
    a.emit(rv.LD(T0, A1, 0))
    a.beq(T0, ZERO, "t5_h1_wait")
    a.emit(FENCE_RW())

    a.li64(A0, T5_DATA_BASE)
    a.li64(S2, 0x55AA_0000_0000_0000)
    a.emit(rv.ADDI(T0, ZERO, 0))
    a.emit(rv.ADDI(T4, ZERO, T5_LINES))
    a.emit(rv.ADDI(S4, ZERO, 1))  # ok = 1
    a.label("t5_h1_rd")
    a.emit(rv.LD(T1, A0, 0))
    a.emit(rv.SLLI(T2, T0, 16))
    a.emit(rv.ORI(T2, T2, 0x33))
    a.emit(rv.OR(T2, T2, S2))
    a.beq(T1, T2, "t5_h1_match")
    a.emit(rv.ADDI(S4, ZERO, 0))
    a.label("t5_h1_match")
    a.emit(rv.ADDI(A0, A0, T5_STRIDE))
    a.emit(rv.ADDI(T0, T0, 1))
    a.blt(T0, T4, "t5_h1_rd")

    a.li64(A2, T5_H1_OK)
    a.emit(rv.SD(A2, S4, 0))
    a.emit(FENCE_RW())
    a.li64(A3, TEST_DONE_ADDR)
    a.li64(T0, 0x600D_0005)
    a.emit(rv.SD(A3, T0, 0))
    a.label("t5_h1_park")
    a.j("t5_h1_park")
    return a.build()


def build_test6_vector_smp(harts: int) -> bytes:
    """Test 6: Multi-hart coherent RVV 1.0 (vse32.v -> atomic flag -> vle32.v+vadd.vv+vredsum.vs+vse32.v -> verify)."""
    a = Asm()
    a.emit(pp.csrr(S0, CSR_MHARTID))
    a.emit(rv.ADDI(S5, ZERO, 1))
    # Enable mstatus.FS (0x2000) and mstatus.VS (0x0200) for RVV 1.0 execution
    a.li32(T0, 0x2200)
    a.emit(pp.csrs(CSR_MSTATUS, T0))
    a.beq(S0, ZERO, "t6_h0")
    a.beq(S0, S5, "t6_h1")
    a.label("t6_park_other")
    a.j("t6_park_other")

    # Hart 0: produce A[i]=0x1000+i and B[i]=0x2000+i (i=0..31) via wide vse32.v into dirty WB L1D/L2
    a.label("t6_h0")
    a.li64(A0, T6_VEC_A)
    a.li64(A1, T6_VEC_B)
    a.emit(rv.ADDI(S1, ZERO, T6_N_ELEMS))
    a.emit(rv.ADDI(S2, ZERO, 0))
    a.li32(S3, 0x1000)
    a.li32(S4, 0x2000)
    a.label("t6_h0_wr")
    a.emit(VSETVLI(T0, S1, 0xD0))  # e32, m1, ta, ma (works for VLEN=128/256/512)
    a.emit(VID_V(1))
    a.emit(VADD_VX(2, 1, S2))
    a.emit(VADD_VX(3, 2, S3))
    a.emit(VSE32_V(3, A0))
    a.emit(VADD_VX(4, 2, S4))
    a.emit(VSE32_V(4, A1))
    a.emit(rv.SLLI(T1, T0, 2))
    a.emit(rv.ADD(A0, A0, T1))
    a.emit(rv.ADD(A1, A1, T1))
    a.emit(rv.ADD(S2, S2, T0))
    a.emit(rv.SUB(S1, S1, T0))
    a.bne(S1, ZERO, "t6_h0_wr")

    a.emit(FENCE_RW())
    a.li64(A2, T6_FLAG_H0)
    a.emit(AMOSWAP_D(ZERO, A2, S5, rl=1))

    # Wait for Hart 1 vector reduction + vse32.v completion
    a.li64(A3, T6_FLAG_H1)
    a.label("t6_h0_wait_h1")
    a.emit(rv.LD(T0, A3, 0))
    a.beq(T0, ZERO, "t6_h0_wait_h1")
    a.emit(FENCE_RW())

    # Hart 0 reads back C via coherent vle32.v + vredsum.vs and checks every element
    a.li64(A0, T6_VEC_C)
    a.emit(rv.ADDI(S1, ZERO, T6_N_ELEMS))
    a.emit(rv.ADDI(S6, ZERO, 0))
    a.label("t6_h0_vred")
    a.emit(VSETVLI(T0, S1, 0xD0))
    a.emit(VLE32_V(1, A0))
    a.emit(VMV_V_X(5, ZERO))
    a.emit(VREDSUM_VS(4, 1, 5))
    a.emit(VMV_X_S(T1, 4))
    a.emit(rv.ADD(S6, S6, T1))
    a.emit(rv.SLLI(T2, T0, 2))
    a.emit(rv.ADD(A0, A0, T2))
    a.emit(rv.SUB(S1, S1, T0))
    a.bne(S1, ZERO, "t6_h0_vred")

    a.emit(rv.ADDI(S4, ZERO, 1))  # ok = 1
    a.li64(T0, T6_EXP_REDSUM)
    a.beq(S6, T0, "t6_h0_red_ok")
    a.emit(rv.ADDI(S4, ZERO, 0))
    a.label("t6_h0_red_ok")
    a.li64(A2, T6_H1_REDSUM)
    a.emit(rv.LD(T1, A2, 0))
    a.beq(T1, T0, "t6_h0_h1sum_ok")
    a.emit(rv.ADDI(S4, ZERO, 0))
    a.label("t6_h0_h1sum_ok")

    # Element-wise check of all 32 uint32 elements: C[i] == 0x3000 + 2*i
    a.li64(A0, T6_VEC_C)
    a.emit(rv.ADDI(T0, ZERO, 0))
    a.emit(rv.ADDI(T4, ZERO, T6_N_ELEMS))
    a.li32(S3, 0x3000)
    a.label("t6_h0_elem_chk")
    a.emit(rv.LWU(T1, A0, 0))
    a.emit(rv.SLLI(T2, T0, 1))
    a.emit(rv.ADD(T2, T2, S3))
    a.beq(T1, T2, "t6_h0_elem_ok")
    a.emit(rv.ADDI(S4, ZERO, 0))
    a.label("t6_h0_elem_ok")
    a.emit(rv.ADDI(A0, A0, 4))
    a.emit(rv.ADDI(T0, T0, 1))
    a.blt(T0, T4, "t6_h0_elem_chk")

    a.li64(A2, T6_H0_VERIFY)
    a.emit(rv.SD(A2, S4, 0))
    a.emit(FENCE_RW())
    a.li64(A3, TEST_DONE_ADDR)
    a.li64(T0, 0x600D_0006)
    a.emit(rv.SD(A3, T0, 0))
    a.label("t6_h0_park")
    a.j("t6_h0_park")

    # Hart 1: wait atomic flag, load A & B via vle32.v, compute C=A+B via vadd.vv, store C via vse32.v & reduce
    a.label("t6_h1")
    a.li64(A2, T6_FLAG_H0)
    a.label("t6_h1_wait")
    a.emit(rv.LD(T0, A2, 0))
    a.beq(T0, ZERO, "t6_h1_wait")
    a.emit(FENCE_RW())

    a.li64(A0, T6_VEC_A)
    a.li64(A1, T6_VEC_B)
    a.li64(A2, T6_VEC_C)
    a.emit(rv.ADDI(S1, ZERO, T6_N_ELEMS))
    a.emit(rv.ADDI(S6, ZERO, 0))
    a.label("t6_h1_loop")
    a.emit(VSETVLI(T0, S1, 0xD0))
    a.emit(VLE32_V(1, A0))
    a.emit(VLE32_V(2, A1))
    a.emit(VADD_VV(3, 1, 2))
    a.emit(VSE32_V(3, A2))
    a.emit(VMV_V_X(5, ZERO))
    a.emit(VREDSUM_VS(4, 3, 5))
    a.emit(VMV_X_S(T1, 4))
    a.emit(rv.ADD(S6, S6, T1))
    a.emit(rv.SLLI(T2, T0, 2))
    a.emit(rv.ADD(A0, A0, T2))
    a.emit(rv.ADD(A1, A1, T2))
    a.emit(rv.ADD(A2, A2, T2))
    a.emit(rv.SUB(S1, S1, T0))
    a.bne(S1, ZERO, "t6_h1_loop")

    a.li64(A3, T6_H1_REDSUM)
    a.emit(rv.SD(A3, S6, 0))
    a.emit(FENCE_RW())
    a.li64(A4, T6_FLAG_H1)
    a.emit(AMOSWAP_D(ZERO, A4, S5, rl=1))
    a.label("t6_h1_park")
    a.j("t6_h1_park")
    return a.build()


def build_test7_l1d_prefetch(harts: int) -> bytes:
    """Test 7: L1D hardware stride prefetcher across 4 KiB pages + non-speculative MMIO/device guard."""
    a = Asm()
    a.emit(pp.csrr(S0, CSR_MHARTID))
    a.emit(rv.ADDI(S1, ZERO, 1))
    a.beq(S0, ZERO, "t7_h0")
    a.beq(S0, S1, "t7_h1")
    a.label("t7_park_other")
    a.j("t7_park_other")

    # Hart 0: populate page 0 (64 lines, stride 64B) and page 1 (32 lines, stride 128B)
    a.label("t7_h0")
    a.li64(A0, T7_STREAM_BASE)
    a.li64(S2, 0x7700_0000_0000_0000)
    a.emit(rv.ADDI(T0, ZERO, 0))
    a.emit(rv.ADDI(T4, ZERO, T7_LINES_P0))
    a.label("t7_h0_p0")
    a.emit(rv.SLLI(T1, T0, 16))
    a.emit(rv.ORI(T1, T1, 0x71))
    a.emit(rv.OR(T1, T1, S2))
    a.emit(rv.SD(A0, T1, 0))
    a.emit(rv.ADDI(A0, A0, 64))
    a.emit(rv.ADDI(T0, T0, 1))
    a.blt(T0, T4, "t7_h0_p0")

    a.li64(A0, T7_STREAM_BASE2)
    a.li64(S2, 0x7800_0000_0000_0000)
    a.emit(rv.ADDI(T0, ZERO, 0))
    a.emit(rv.ADDI(T4, ZERO, T7_LINES_P1))
    a.label("t7_h0_p1")
    a.emit(rv.SLLI(T1, T0, 16))
    a.emit(rv.ORI(T1, T1, 0x72))
    a.emit(rv.OR(T1, T1, S2))
    a.emit(rv.SD(A0, T1, 0))
    a.emit(rv.ADDI(A0, A0, 128))
    a.emit(rv.ADDI(T0, T0, 1))
    a.blt(T0, T4, "t7_h0_p1")

    a.emit(FENCE_RW())
    a.li64(A1, T7_FLAG_READY)
    a.emit(rv.SD(A1, S1, 0))
    a.emit(FENCE_RW())

    # Hart 0 issues exactly 4 stride-+64B device reads to MMIO_GUARD_BASE (must NEVER trigger speculative prefetch!)
    a.li64(A2, MMIO_GUARD_BASE)
    a.emit(rv.ADDI(S6, ZERO, 0))
    a.emit(rv.ADDI(T0, ZERO, 0))
    a.emit(rv.ADDI(T4, ZERO, 4))
    a.label("t7_mmio_rd")
    a.emit(rv.LD(T1, A2, 0))
    a.emit(rv.ADD(S6, S6, T1))
    a.emit(rv.ADDI(A2, A2, 64))
    a.emit(rv.ADDI(T0, T0, 1))
    a.blt(T0, T4, "t7_mmio_rd")

    a.li64(A3, T7_MMIO_SUM)
    a.emit(rv.SD(A3, S6, 0))
    a.emit(FENCE_RW())

    # Wait for Hart 1 to finish streaming both pages
    a.li64(A4, T7_H1_DONE)
    a.label("t7_h0_wait_h1")
    a.emit(rv.LD(T0, A4, 0))
    a.beq(T0, ZERO, "t7_h0_wait_h1")
    a.emit(FENCE_RW())
    a.li64(A5, TEST_DONE_ADDR)
    a.li64(T0, 0x600D_0007)
    a.emit(rv.SD(A5, T0, 0))
    a.label("t7_h0_park")
    a.j("t7_h0_park")

    # Hart 1: stream stride +64B (delta=+1) across page 0 and stride +128B (delta=+2) across page 1
    a.label("t7_h1")
    a.li64(A1, T7_FLAG_READY)
    a.label("t7_h1_wait")
    a.emit(rv.LD(T0, A1, 0))
    a.beq(T0, ZERO, "t7_h1_wait")
    a.emit(FENCE_RW())

    a.li64(A0, T7_STREAM_BASE)
    a.emit(rv.ADDI(S5, ZERO, 0))
    a.emit(rv.ADDI(T0, ZERO, 0))
    a.emit(rv.ADDI(T4, ZERO, T7_LINES_P0))
    a.label("t7_h1_p0")
    a.emit(rv.LD(T1, A0, 0))
    a.emit(rv.XOR(S5, S5, T1))
    a.emit(rv.ADDI(T2, T0, 1))
    a.emit(rv.ADD(S5, S5, T2))
    a.emit(rv.ADDI(A0, A0, 64))
    a.emit(rv.ADDI(T0, T0, 1))
    a.blt(T0, T4, "t7_h1_p0")
    a.li64(A2, T7_H1_SUM1)
    a.emit(rv.SD(A2, S5, 0))

    a.li64(A0, T7_STREAM_BASE2)
    a.emit(rv.ADDI(S6, ZERO, 0))
    a.emit(rv.ADDI(T0, ZERO, 0))
    a.emit(rv.ADDI(T4, ZERO, T7_LINES_P1))
    a.label("t7_h1_p1")
    a.emit(rv.LD(T1, A0, 0))
    a.emit(rv.XOR(S6, S6, T1))
    a.emit(rv.ADDI(T2, T0, 1))
    a.emit(rv.ADD(S6, S6, T2))
    a.emit(rv.ADDI(A0, A0, 128))
    a.emit(rv.ADDI(T0, T0, 1))
    a.blt(T0, T4, "t7_h1_p1")
    a.li64(A3, T7_H1_SUM2)
    a.emit(rv.SD(A3, S6, 0))

    a.emit(FENCE_RW())
    a.li64(A4, T7_H1_DONE)
    a.emit(rv.SD(A4, S1, 0))
    a.emit(FENCE_RW())
    a.label("t7_h1_park")
    a.j("t7_h1_park")
    return a.build()


CPP_HARNESS = r"""\
// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <deque>
#include <fstream>
#include <string>
#include <vector>
#include "VDitDahA3Cluster.h"
#include "verilated.h"

static constexpr uint64_t DRAM_BASE = 0x80000000ULL;
static constexpr uint64_t DRAM_SIZE = 0x00200000ULL;
static constexpr uint64_t MMIO_GUARD_BASE = 0x10000000ULL;
static constexpr uint64_t MMIO_GUARD_SIZE = 0x00001000ULL;

#ifdef DITDAH_USE_AXI5
#define EXT_AXI(field) dut.axi5_##field
#else
#define EXT_AXI(field) dut.axi_##field
#endif

static uint64_t read_u64_le(const std::vector<uint8_t>& mem, uint64_t paddr) {
  uint64_t off = paddr - DRAM_BASE;
  uint64_t v = 0;
  for (int i = 0; i < 8; i++) v |= uint64_t(mem[off + i]) << (8 * i);
  return v;
}

static void write_u64_le(std::vector<uint8_t>& mem, uint64_t paddr, uint64_t v) {
  uint64_t off = paddr - DRAM_BASE;
  for (int i = 0; i < 8; i++) mem[off + i] = uint8_t((v >> (8 * i)) & 0xFF);
}

struct AxiRdReq {
  uint8_t id;
  uint64_t addr;
  uint8_t len;
  uint8_t size;
  uint8_t beat;
};

struct AxiWrReq {
  uint8_t id;
  uint64_t addr;
  uint8_t len;
  uint8_t size;
  uint8_t beat;
};

struct ClusterSim {
  VDitDahA3Cluster dut;
  std::vector<uint8_t> dram;
  std::deque<AxiRdReq> rd_q;
  std::deque<AxiWrReq> wr_q;
  std::deque<uint8_t> b_q;
  uint64_t cycles = 0;
  uint64_t axi_reads = 0;
  uint64_t axi_writes = 0;
  uint64_t mmio_ar_count = 0;
  bool mmio_speculative_ar = false;
  uint64_t awakeup_rises = 0;
  bool prev_awkp = false;
  bool prev_ar_stall = false;
  bool prev_aw_stall = false;
  bool prev_w_stall = false;
  bool axi5_proto_err = false;

  ClusterSim() : dram(DRAM_SIZE, 0) {}

  void clear_dma_inputs() {
    dut.dmaAxi_ar_valid = 0;
    dut.dmaAxi_ar_bits_id = 0;
    dut.dmaAxi_ar_bits_addr = 0;
    dut.dmaAxi_ar_bits_len = 0;
    dut.dmaAxi_ar_bits_size = 4;
    dut.dmaAxi_ar_bits_burst = 1;
    dut.dmaAxi_ar_bits_lock = 0;
    dut.dmaAxi_ar_bits_cache = 0xF;
    dut.dmaAxi_ar_bits_prot = 0;
    dut.dmaAxi_ar_bits_qos = 0;
    dut.dmaAxi_ar_bits_region = 0;
    dut.dmaAxi_r_ready = 1;
    dut.dmaAxi_aw_valid = 0;
    dut.dmaAxi_aw_bits_id = 0;
    dut.dmaAxi_aw_bits_addr = 0;
    dut.dmaAxi_aw_bits_len = 0;
    dut.dmaAxi_aw_bits_size = 4;
    dut.dmaAxi_aw_bits_burst = 1;
    dut.dmaAxi_aw_bits_lock = 0;
    dut.dmaAxi_aw_bits_cache = 0xF;
    dut.dmaAxi_aw_bits_prot = 0;
    dut.dmaAxi_aw_bits_qos = 0;
    dut.dmaAxi_aw_bits_region = 0;
    dut.dmaAxi_w_valid = 0;
    for (int i = 0; i < 4; i++) dut.dmaAxi_w_bits_data[i] = 0;
    dut.dmaAxi_w_bits_strb = 0;
    dut.dmaAxi_w_bits_last = 0;
    dut.dmaAxi_b_ready = 1;
  }

  void reset_dut() {
    dut.reset = 1;
    dut.clock = 0;
    dut.irqExternalM = 0;
    dut.irqExternalS = 0;
    EXT_AXI(ar_ready) = 0;
    EXT_AXI(r_valid) = 0;
    EXT_AXI(aw_ready) = 0;
    EXT_AXI(w_ready) = 0;
    EXT_AXI(b_valid) = 0;
    clear_dma_inputs();
    for (int i = 0; i < 8; i++) {
      dut.clock = 0;
      dut.eval();
      dut.clock = 1;
      dut.eval();
    }
    dut.reset = 0;
    prev_awkp = false;
    prev_ar_stall = false;
    prev_aw_stall = false;
    prev_w_stall = false;
    dut.clock = 0;
    dut.eval();
  }

  void step_cycle() {
    // Drive AXI4/AXI5 DRAM + MMIO slave outputs before posedge
    EXT_AXI(ar_ready) = (rd_q.size() < 8) ? 1 : 0;
    EXT_AXI(aw_ready) = (wr_q.size() < 8) ? 1 : 0;
    EXT_AXI(w_ready)  = (!wr_q.empty() && b_q.size() < 8) ? 1 : 0;

    if (!rd_q.empty()) {
      auto& r = rd_q.front();
      uint64_t beat_addr = (r.addr & ~15ULL) + uint64_t(r.beat) * 16ULL;
      uint32_t w[4] = {0, 0, 0, 0};
      uint8_t resp = 0;
      if (beat_addr >= DRAM_BASE && beat_addr + 16 <= DRAM_BASE + DRAM_SIZE) {
        uint64_t off = beat_addr - DRAM_BASE;
        std::memcpy(w, &dram[off], 16);
      } else if (beat_addr >= MMIO_GUARD_BASE && beat_addr + 16 <= MMIO_GUARD_BASE + MMIO_GUARD_SIZE) {
        w[0] = 0xDE010000U | uint32_t(beat_addr - MMIO_GUARD_BASE);
      } else {
        resp = 2;
      }
      EXT_AXI(r_valid) = 1;
      EXT_AXI(r_bits_id) = r.id;
      for (int i = 0; i < 4; i++) EXT_AXI(r_bits_data)[i] = w[i];
      EXT_AXI(r_bits_resp) = resp;
      EXT_AXI(r_bits_last) = (r.beat == r.len) ? 1 : 0;
    } else {
      EXT_AXI(r_valid) = 0;
      EXT_AXI(r_bits_id) = 0;
      for (int i = 0; i < 4; i++) EXT_AXI(r_bits_data)[i] = 0;
      EXT_AXI(r_bits_resp) = 0;
      EXT_AXI(r_bits_last) = 0;
    }

    if (!b_q.empty()) {
      EXT_AXI(b_valid) = 1;
      EXT_AXI(b_bits_id) = b_q.front();
      EXT_AXI(b_bits_resp) = 0;
    } else {
      EXT_AXI(b_valid) = 0;
      EXT_AXI(b_bits_id) = 0;
      EXT_AXI(b_bits_resp) = 0;
    }

    dut.clock = 0;
    dut.eval();

    bool ar_fire = EXT_AXI(ar_valid) && EXT_AXI(ar_ready);
    bool r_fire  = EXT_AXI(r_valid) && EXT_AXI(r_ready);
    bool aw_fire = EXT_AXI(aw_valid) && EXT_AXI(aw_ready);
    bool w_fire  = EXT_AXI(w_valid) && EXT_AXI(w_ready);
    bool b_fire  = EXT_AXI(b_valid) && EXT_AXI(b_ready);

#ifdef DITDAH_USE_AXI5
    bool awkp = dut.axi5_awakeup != 0;
    if (!prev_awkp && awkp) awakeup_rises++;
    if ((EXT_AXI(ar_valid) || EXT_AXI(aw_valid) || EXT_AXI(w_valid)) && !(awkp && prev_awkp)) {
      axi5_proto_err = true;
    }
    if ((prev_ar_stall || prev_aw_stall || prev_w_stall) && !awkp) {
      axi5_proto_err = true;
    }
    if (aw_fire && dut.axi5_aw_bits_atop != 0) {
      axi5_proto_err = true;
    }
    prev_ar_stall = EXT_AXI(ar_valid) && !EXT_AXI(ar_ready);
    prev_aw_stall = EXT_AXI(aw_valid) && !EXT_AXI(aw_ready);
    prev_w_stall  = EXT_AXI(w_valid)  && !EXT_AXI(w_ready);
    prev_awkp = awkp;
#endif

    uint8_t ar_id = EXT_AXI(ar_bits_id);
    uint64_t ar_addr = EXT_AXI(ar_bits_addr);
    uint8_t ar_len = EXT_AXI(ar_bits_len);
    uint8_t ar_size = EXT_AXI(ar_bits_size);

    uint8_t aw_id = EXT_AXI(aw_bits_id);
    uint64_t aw_addr = EXT_AXI(aw_bits_addr);
    uint8_t aw_len = EXT_AXI(aw_bits_len);
    uint8_t aw_size = EXT_AXI(aw_bits_size);

    uint32_t wdata[4];
    for (int i = 0; i < 4; i++) wdata[i] = EXT_AXI(w_bits_data)[i];
    uint16_t wstrb = EXT_AXI(w_bits_strb);
    bool wlast = EXT_AXI(w_bits_last);

    dut.clock = 1;
    dut.eval();
    cycles++;

    if (r_fire) {
      if (rd_q.front().beat == rd_q.front().len) {
        rd_q.pop_front();
        axi_reads++;
      } else {
        rd_q.front().beat++;
      }
    }
    if (ar_fire) {
      if (ar_addr >= MMIO_GUARD_BASE && ar_addr < MMIO_GUARD_BASE + MMIO_GUARD_SIZE) {
        mmio_ar_count++;
        if (ar_len != 0 || (ar_addr - MMIO_GUARD_BASE) >= 0x100ULL) {
          mmio_speculative_ar = true;
        }
      }
      rd_q.push_back(AxiRdReq{ar_id, ar_addr, ar_len, ar_size, 0});
    }
    if (b_fire) {
      b_q.pop_front();
    }
    if (w_fire) {
      auto& wq = wr_q.front();
      uint64_t beat_addr = (wq.addr & ~15ULL) + uint64_t(wq.beat) * 16ULL;
      if (beat_addr >= DRAM_BASE && beat_addr + 16 <= DRAM_BASE + DRAM_SIZE) {
        uint64_t off = beat_addr - DRAM_BASE;
        uint8_t bytes[16];
        std::memcpy(bytes, wdata, 16);
        for (int b = 0; b < 16; b++) {
          if ((wstrb >> b) & 1) dram[off + b] = bytes[b];
        }
      }
      if (wlast || wq.beat == wq.len) {
        b_q.push_back(wq.id);
        wr_q.pop_front();
        axi_writes++;
      } else {
        wq.beat++;
      }
    }
    if (aw_fire) {
      wr_q.push_back(AxiWrReq{aw_id, aw_addr, aw_len, aw_size, 0});
    }
  }

  bool dma_read_64b(uint64_t addr, uint64_t out[8], uint64_t max_cyc) {
    addr &= ~63ULL;
    dut.dmaAxi_ar_valid = 1;
    dut.dmaAxi_ar_bits_id = 1;
    dut.dmaAxi_ar_bits_addr = addr;
    dut.dmaAxi_ar_bits_len = 3;
    dut.dmaAxi_ar_bits_size = 4;
    dut.dmaAxi_ar_bits_burst = 1;
    dut.dmaAxi_ar_bits_cache = 0xF;  // Coherent ReadOnce
    dut.dmaAxi_r_ready = 1;

    bool ar_sent = false;
    int beat = 0;
    while (cycles < max_cyc) {
      dut.dmaAxi_ar_valid = ar_sent ? 0 : 1;
      dut.clock = 0;
      dut.eval();
      bool ar_ok = dut.dmaAxi_ar_valid && dut.dmaAxi_ar_ready;
      bool r_ok = dut.dmaAxi_r_valid && dut.dmaAxi_r_ready;
      uint32_t rdata[4];
      for (int i = 0; i < 4; i++) rdata[i] = dut.dmaAxi_r_bits_data[i];
      bool rlast = dut.dmaAxi_r_bits_last;
      step_cycle();
      if (ar_ok) ar_sent = true;
      if (r_ok) {
        if (beat < 4) {
          out[beat * 2 + 0] = uint64_t(rdata[0]) | (uint64_t(rdata[1]) << 32);
          out[beat * 2 + 1] = uint64_t(rdata[2]) | (uint64_t(rdata[3]) << 32);
        }
        beat++;
        if (rlast) {
          dut.dmaAxi_ar_valid = 0;
          return true;
        }
      }
    }
    dut.dmaAxi_ar_valid = 0;
    return false;
  }

  bool dma_read_u64(uint64_t addr, uint64_t& val, uint64_t max_cyc) {
    uint64_t line[8] = {0};
    if (!dma_read_64b(addr & ~63ULL, line, max_cyc)) return false;
    val = line[(addr >> 3) & 7];
    return true;
  }

  bool dma_write_64b(uint64_t addr, const uint64_t in[8], uint64_t max_cyc) {
    addr &= ~63ULL;
    bool aw_sent = false;
    int beat = 0;
    bool w_done = false;
    while (cycles < max_cyc) {
      dut.dmaAxi_aw_valid = aw_sent ? 0 : 1;
      dut.dmaAxi_aw_bits_id = 2;
      dut.dmaAxi_aw_bits_addr = addr;
      dut.dmaAxi_aw_bits_len = 3;
      dut.dmaAxi_aw_bits_size = 4;
      dut.dmaAxi_aw_bits_burst = 1;
      dut.dmaAxi_aw_bits_cache = 0xF;  // Coherent WriteUniqueFull
      dut.dmaAxi_w_valid = w_done ? 0 : 1;
      if (!w_done) {
        uint64_t d0 = in[beat * 2 + 0];
        uint64_t d1 = in[beat * 2 + 1];
        dut.dmaAxi_w_bits_data[0] = uint32_t(d0 & 0xFFFFFFFFULL);
        dut.dmaAxi_w_bits_data[1] = uint32_t(d0 >> 32);
        dut.dmaAxi_w_bits_data[2] = uint32_t(d1 & 0xFFFFFFFFULL);
        dut.dmaAxi_w_bits_data[3] = uint32_t(d1 >> 32);
        dut.dmaAxi_w_bits_strb = 0xFFFF;
        dut.dmaAxi_w_bits_last = (beat == 3) ? 1 : 0;
      }
      dut.dmaAxi_b_ready = 1;
      dut.clock = 0;
      dut.eval();
      bool aw_ok = dut.dmaAxi_aw_valid && dut.dmaAxi_aw_ready;
      bool w_ok = dut.dmaAxi_w_valid && dut.dmaAxi_w_ready;
      bool b_ok = dut.dmaAxi_b_valid && dut.dmaAxi_b_ready;
      step_cycle();
      if (aw_ok) aw_sent = true;
      if (w_ok) {
        if (beat == 3) w_done = true;
        else beat++;
      }
      if (b_ok) {
        dut.dmaAxi_aw_valid = 0;
        dut.dmaAxi_w_valid = 0;
        return true;
      }
    }
    dut.dmaAxi_aw_valid = 0;
    dut.dmaAxi_w_valid = 0;
    return false;
  }

  bool dma_write_u64(uint64_t addr, uint64_t val, uint64_t max_cyc) {
    bool aw_sent = false;
    bool w_done = false;
    bool hi = ((addr >> 3) & 1) != 0;
    while (cycles < max_cyc) {
      dut.dmaAxi_aw_valid = aw_sent ? 0 : 1;
      dut.dmaAxi_aw_bits_id = 3;
      dut.dmaAxi_aw_bits_addr = addr;
      dut.dmaAxi_aw_bits_len = 0;
      dut.dmaAxi_aw_bits_size = 3;
      dut.dmaAxi_aw_bits_burst = 1;
      dut.dmaAxi_aw_bits_cache = 0xF;  // Coherent WriteUniquePtl
      dut.dmaAxi_w_valid = w_done ? 0 : 1;
      for (int i = 0; i < 4; i++) dut.dmaAxi_w_bits_data[i] = 0;
      if (hi) {
        dut.dmaAxi_w_bits_data[2] = uint32_t(val & 0xFFFFFFFFULL);
        dut.dmaAxi_w_bits_data[3] = uint32_t(val >> 32);
        dut.dmaAxi_w_bits_strb = 0xFF00;
      } else {
        dut.dmaAxi_w_bits_data[0] = uint32_t(val & 0xFFFFFFFFULL);
        dut.dmaAxi_w_bits_data[1] = uint32_t(val >> 32);
        dut.dmaAxi_w_bits_strb = 0x00FF;
      }
      dut.dmaAxi_w_bits_last = 1;
      dut.dmaAxi_b_ready = 1;
      dut.clock = 0;
      dut.eval();
      bool aw_ok = dut.dmaAxi_aw_valid && dut.dmaAxi_aw_ready;
      bool w_ok = dut.dmaAxi_w_valid && dut.dmaAxi_w_ready;
      bool b_ok = dut.dmaAxi_b_valid && dut.dmaAxi_b_ready;
      step_cycle();
      if (aw_ok) aw_sent = true;
      if (w_ok) w_done = true;
      if (b_ok) {
        dut.dmaAxi_aw_valid = 0;
        dut.dmaAxi_w_valid = 0;
        return true;
      }
    }
    dut.dmaAxi_aw_valid = 0;
    dut.dmaAxi_w_valid = 0;
    return false;
  }
};

int main(int argc, char** argv) {
  Verilated::commandArgs(argc, argv);
  if (argc < 5) {
    std::fprintf(stderr, "Usage: %s <test_name> <bin_path> <harts> <max_cycles> [corrupt_flag]\n", argv[0]);
    return 2;
  }
  std::string test_name = argv[1];
  std::string bin_path = argv[2];
  int harts = std::atoi(argv[3]);
  uint64_t max_cycles = std::strtoull(argv[4], nullptr, 10);
  int corrupt_neg = (argc >= 6) ? std::atoi(argv[5]) : 0;

  ClusterSim sim;
  std::ifstream ifs(bin_path, std::ios::binary);
  if (!ifs) {
    std::fprintf(stderr, "Cannot open %s\n", bin_path.c_str());
    return 2;
  }
  ifs.read(reinterpret_cast<char*>(sim.dram.data()), sim.dram.size());

  // Initialize Test 4 DRAM sentinel lines before boot
  if (test_name == "t4_coherent_dma") {
    for (int w = 0; w < 8; w++) {
      write_u64_le(sim.dram, 0x80040000ULL + w * 8, 0x1111111111111111ULL);
      write_u64_le(sim.dram, 0x80040040ULL + w * 8, 0x2222222222222222ULL);
    }
  }

  sim.reset_dut();

  bool dma_triggered = false;
  bool dma_src_raw_stale = false;
  bool dma_src_coh_match = false;
  uint64_t done_val = 0;
  uint64_t done_expected = 0;
  if (test_name == "t1_coherence") done_expected = 0x600D0001ULL;
  else if (test_name == "t2_atomics") done_expected = 0x600D0002ULL;
  else if (test_name == "t3_ipi_sv48") done_expected = 0x600D0003ULL;
  else if (test_name == "t4_coherent_dma") done_expected = 0x600D0004ULL;
  else if (test_name == "t5_l3_eviction_hit") done_expected = 0x600D0005ULL;
  else if (test_name == "t6_vector_smp") done_expected = 0x600D0006ULL;
  else if (test_name == "t7_l1d_prefetch") done_expected = 0x600D0007ULL;
  else {
    std::fprintf(stderr, "Unknown test_name: %s\n", test_name.c_str());
    return 2;
  }

  while (sim.cycles < max_cycles) {
    for (int i = 0; i < 256 && sim.cycles < max_cycles; i++) {
      sim.step_cycle();
    }
    if (test_name == "t4_coherent_dma" && !dma_triggered) {
      uint64_t go = 0;
      if (!sim.dma_read_u64(0x80040080ULL, go, max_cycles)) break;
      if (go == 1ULL) {
        dma_triggered = true;
        // Verify raw backing DRAM STILL has stale 0x1111... (never flushed by software!)
        dma_src_raw_stale = (read_u64_le(sim.dram, 0x80040000ULL) == 0x1111111111111111ULL);
        // Coherent DMA RN-I ReadOnce MUST snoop Hart 0's dirty L1D/L2!
        uint64_t line[8] = {0};
        if (!sim.dma_read_64b(0x80040000ULL, line, max_cycles)) break;
        dma_src_coh_match = true;
        for (int w = 0; w < 8; w++) {
          uint64_t exp = 0xD000000000000000ULL | (uint64_t(w) << 8) | 0xA3ULL;
          if (line[w] != exp) dma_src_coh_match = false;
        }
        // Coherent DMA RN-I WriteUniqueFull to 0x80040040 (invalidates Hart 1's cached copy!)
        uint64_t dst_line[8];
        for (int w = 0; w < 8; w++) {
          dst_line[w] = 0xE000000000000000ULL | (uint64_t(w) << 8) | 0x5AULL;
        }
        if (corrupt_neg) dst_line[3] ^= 0xFFULL;
        if (!sim.dma_write_64b(0x80040040ULL, dst_line, max_cycles)) break;
        if (!sim.dma_write_u64(0x800400C0ULL, 1ULL, max_cycles)) break;
      }
    }
    if (!sim.dma_read_u64(0x8000F000ULL, done_val, max_cycles)) break;
    if (done_val == done_expected) break;
  }

  if (done_val != done_expected) {
    uint64_t d0 = 0, d1 = 0, d2 = 0, d3 = 0, d4 = 0;
    if (test_name == "t3_ipi_sv48") {
      sim.dma_read_u64(0x80035040ULL, d0, max_cycles + 4096); // H1 READY
      sim.dma_read_u64(0x80035440ULL, d1, max_cycles + 4096); // H1 IPI_CNT
      sim.dma_read_u64(0x80035800ULL, d2, max_cycles + 4096); // H0 DONE
      sim.dma_read_u64(0x80035840ULL, d3, max_cycles + 4096); // H1 DONE
      sim.dma_read_u64(0x80038000ULL, d4, max_cycles + 4096); // SV48 SUM
    }
    std::fprintf(stderr, "TIMEOUT test=%s harts=%d cycles=%llu done=0x%llx snoops=%u trapped=0x%x busy=0x%x diag=[%llx,%llx,%llx,%llx,%llx]\n",
                 test_name.c_str(), harts, (unsigned long long)sim.cycles,
                 (unsigned long long)done_val, (unsigned)sim.dut.snoopCount,
                 (unsigned)sim.dut.hartTrapped, (unsigned)sim.dut.hartBusy,
                 (unsigned long long)d0, (unsigned long long)d1, (unsigned long long)d2,
                 (unsigned long long)d3, (unsigned long long)d4);
    return 1;
  }

  bool ok = (sim.dut.snoopCount > 0);
  if (test_name == "t1_coherence") {
    uint64_t exp_sec = 0;
    for (int k = 0; k < 4; k++) {
      for (int w = 0; w < 8; w++) {
        uint64_t v = 0xA300000000000000ULL | (uint64_t(k) << 16) | (uint64_t(w) << 4) | 0x5ULL;
        exp_sec ^= v;
        exp_sec += uint64_t(k * 8 + w + 1);
      }
    }
    uint64_t exp_h0 = 0;
    for (int h = 1; h < harts; h++) {
      for (int w = 0; w < 8; w++) {
        exp_h0 ^= (0xB400000000000000ULL | (uint64_t(h) << 24) | (uint64_t(w) << 8) | 0x99ULL);
      }
    }
    if (corrupt_neg) exp_h0 ^= 1ULL;
    uint64_t got_h0 = 0;
    sim.dma_read_u64(0x80012000ULL, got_h0, max_cycles + 4096);
    if (got_h0 != exp_h0) {
      std::fprintf(stderr, "FAIL t1 h0_xor got=0x%llx exp=0x%llx\n",
                   (unsigned long long)got_h0, (unsigned long long)exp_h0);
      ok = false;
    }
    for (int h = 1; h < harts; h++) {
      uint64_t got = 0;
      sim.dma_read_u64(0x80012000ULL + uint64_t(h) * 64ULL, got, max_cycles + 4096);
      if (got != exp_sec) {
        std::fprintf(stderr, "FAIL t1 hart%d got=0x%llx exp=0x%llx\n", h,
                     (unsigned long long)got, (unsigned long long)exp_sec);
        ok = false;
      }
    }
  } else if (test_name == "t2_atomics") {
    uint64_t amo_cnt = 0, lock_cnt = 0, sc_res = 0, sc_line = 0;
    sim.dma_read_u64(0x80020000ULL, amo_cnt, max_cycles + 4096);
    sim.dma_read_u64(0x80020080ULL, lock_cnt, max_cycles + 4096);
    sim.dma_read_u64(0x80020180ULL, sc_res, max_cycles + 4096);
    sim.dma_read_u64(0x800200C0ULL, sc_line, max_cycles + 4096);
    uint64_t exp_cnt = uint64_t(harts) * 12ULL;
    if (corrupt_neg) exp_cnt += 1ULL;
    if (amo_cnt != exp_cnt || lock_cnt != exp_cnt || sc_res != 1ULL || sc_line != 0xDEADBEEFULL) {
      std::fprintf(stderr, "FAIL t2 amo=%llu lock=%llu exp=%llu sc_res=%llu sc_line=0x%llx\n",
                   (unsigned long long)amo_cnt, (unsigned long long)lock_cnt,
                   (unsigned long long)exp_cnt, (unsigned long long)sc_res,
                   (unsigned long long)sc_line);
      ok = false;
    }
  } else if (test_name == "t3_ipi_sv48") {
    uint64_t sv_sum = 0;
    sim.dma_read_u64(0x80038000ULL, sv_sum, max_cycles + 4096);
    uint64_t exp_sum = 0;
    for (int h = 0; h < harts; h++) exp_sum += uint64_t(h + 1) * 0x100ULL;
    if (corrupt_neg) exp_sum += 0x100ULL;
    if (sv_sum != exp_sum) {
      std::fprintf(stderr, "FAIL t3 sv48_sum got=0x%llx exp=0x%llx\n",
                   (unsigned long long)sv_sum, (unsigned long long)exp_sum);
      ok = false;
    }
    for (int h = 1; h < harts; h++) {
      uint64_t ipi_c = 0;
      sim.dma_read_u64(0x80035400ULL + uint64_t(h) * 64ULL, ipi_c, max_cycles + 4096);
      if (ipi_c != 1ULL) {
        std::fprintf(stderr, "FAIL t3 hart%d ipi_cnt=%llu\n", h, (unsigned long long)ipi_c);
        ok = false;
      }
    }
    for (int h = 0; h < harts; h++) {
      uint64_t mark = 0;
      sim.dma_read_u64(0x80038000ULL + uint64_t(h + 1) * 8ULL, mark, max_cycles + 4096);
      uint64_t exp_m = 0x5480000000000000ULL | uint64_t(h);
      if (mark != exp_m) {
        std::fprintf(stderr, "FAIL t3 hart%d marker=0x%llx exp=0x%llx\n", h,
                     (unsigned long long)mark, (unsigned long long)exp_m);
        ok = false;
      }
    }
  } else if (test_name == "t4_coherent_dma") {
    uint64_t h1_ok = 0;
    sim.dma_read_u64(0x80040140ULL, h1_ok, max_cycles + 4096);
    if (!dma_triggered || !dma_src_raw_stale || !dma_src_coh_match || h1_ok != 1ULL) {
      std::fprintf(stderr, "FAIL t4 trig=%d raw_stale=%d src_coh=%d h1_ok=%llu\n",
                   int(dma_triggered), int(dma_src_raw_stale), int(dma_src_coh_match),
                   (unsigned long long)h1_ok);
      ok = false;
    }
  } else if (test_name == "t5_l3_eviction_hit") {
    uint64_t h1_ok = 0;
    sim.dma_read_u64(0x80058040ULL, h1_ok, max_cycles + 4096);
    if (corrupt_neg) h1_ok ^= 1ULL;
    if (h1_ok != 1ULL) {
      std::fprintf(stderr, "FAIL t5 l3_eviction_hit h1_ok=%llu\n", (unsigned long long)h1_ok);
      ok = false;
    }
  } else if (test_name == "t6_vector_smp") {
    uint64_t h0_ok = 0, h1_sum = 0;
    sim.dma_read_u64(0x800602C0ULL, h0_ok, max_cycles + 4096);
    sim.dma_read_u64(0x80060280ULL, h1_sum, max_cycles + 4096);
    uint64_t exp_sum = 0;
    for (int i = 0; i < 32; i++) exp_sum += uint64_t(0x3000 + 2 * i);
    if (corrupt_neg) exp_sum ^= 1ULL;
    if (h0_ok != 1ULL || h1_sum != exp_sum) {
      std::fprintf(stderr, "FAIL t6 vector_smp h0_ok=%llu h1_sum=0x%llx exp=0x%llx\n",
                   (unsigned long long)h0_ok, (unsigned long long)h1_sum, (unsigned long long)exp_sum);
      ok = false;
    }
    for (int line = 0; line < 2; line++) {
      uint64_t c_line[8] = {0};
      sim.dma_read_64b(0x80060100ULL + uint64_t(line) * 64ULL, c_line, max_cycles + 4096);
      for (int w = 0; w < 8; w++) {
        uint32_t lo = uint32_t(c_line[w] & 0xFFFFFFFFULL);
        uint32_t hi = uint32_t(c_line[w] >> 32);
        uint32_t idx0 = uint32_t(line * 16 + w * 2);
        uint32_t exp0 = 0x3000u + 2u * idx0;
        uint32_t exp1 = 0x3000u + 2u * (idx0 + 1u);
        if (lo != exp0 || hi != exp1) {
          std::fprintf(stderr, "FAIL t6 vec_c[%u]=0x%x/0x%x exp=0x%x/0x%x\n", idx0, lo, hi, exp0, exp1);
          ok = false;
        }
      }
    }
  } else if (test_name == "t7_l1d_prefetch") {
    uint64_t sum1 = 0, sum2 = 0, mmio_sum = 0;
    sim.dma_read_u64(0x80072040ULL, sum1, max_cycles + 4096);
    sim.dma_read_u64(0x80072080ULL, sum2, max_cycles + 4096);
    sim.dma_read_u64(0x800720C0ULL, mmio_sum, max_cycles + 4096);
    uint64_t exp_sum1 = 0, exp_sum2 = 0;
    for (int k = 0; k < 64; k++) {
      uint64_t v = 0x7700000000000000ULL | (uint64_t(k) << 16) | 0x71ULL;
      exp_sum1 ^= v;
      exp_sum1 += uint64_t(k + 1);
    }
    for (int k = 0; k < 32; k++) {
      uint64_t v = 0x7800000000000000ULL | (uint64_t(k) << 16) | 0x72ULL;
      exp_sum2 ^= v;
      exp_sum2 += uint64_t(k + 1);
    }
    uint64_t exp_mmio = 0x378040180ULL;
    if (corrupt_neg) exp_sum1 ^= 1ULL;
    if (sum1 != exp_sum1 || sum2 != exp_sum2 || mmio_sum != exp_mmio ||
        sim.mmio_ar_count != 4ULL || sim.mmio_speculative_ar) {
      std::fprintf(stderr,
                   "FAIL t7 prefetch sum1=0x%llx(exp 0x%llx) sum2=0x%llx(exp 0x%llx) "
                   "mmio=0x%llx(exp 0x%llx) mmio_ar=%llu spec=%d\n",
                   (unsigned long long)sum1, (unsigned long long)exp_sum1,
                   (unsigned long long)sum2, (unsigned long long)exp_sum2,
                   (unsigned long long)mmio_sum, (unsigned long long)exp_mmio,
                   (unsigned long long)sim.mmio_ar_count, int(sim.mmio_speculative_ar));
      ok = false;
    }
  }

#ifdef DITDAH_USE_AXI5
  if (sim.axi5_proto_err || sim.awakeup_rises == 0) {
    std::fprintf(stderr, "FAIL axi5 protocol err=%d awakeup_rises=%llu\n",
                 int(sim.axi5_proto_err), (unsigned long long)sim.awakeup_rises);
    ok = false;
  }
#endif

  uint32_t l3_hits = 0;
#ifdef DITDAH_HAS_L3
  l3_hits = static_cast<uint32_t>(sim.dut.l3HitCount);
#endif
  std::printf("{\"test\":\"%s\",\"harts\":%d,\"cycles\":%llu,\"snoops\":%u,\"l3_hits\":%u,\"axi_reads\":%llu,\"axi_writes\":%llu,\"mmio_ar\":%llu,\"awakeup_rises\":%llu,\"pass\":%s}\n",
              test_name.c_str(), harts, (unsigned long long)sim.cycles,
              (unsigned)sim.dut.snoopCount, (unsigned)l3_hits, (unsigned long long)sim.axi_reads,
              (unsigned long long)sim.axi_writes, (unsigned long long)sim.mmio_ar_count,
              (unsigned long long)sim.awakeup_rises, ok ? "true" : "false");
  return ok ? 0 : 1;
}
"""


def cluster_config(
    harts: int,
    topology: str = "Crossbar",
    l3_cache_bytes: int = 0,
    *,
    vector_vlen: int = 128,
    vector_dlen: int = 128,
    vector_mem_bits: int = 128,
    vector_prf_entries: int = 64,
    external_axi5: bool = False,
    external_chi_mode: str = "None",
    pmp_entries: int = 16,
    enable_l1d_prefetch: bool = True,
) -> dict:
    return {
        "resetVector": str(DRAM_BASE),
        "hartCount": harts,
        "l1DBytes": 4096,
        "enableL1DPrefetch": enable_l1d_prefetch,
        "l2CacheBytes": 8192,
        "l3CacheBytes": l3_cache_bytes,
        "pmpEntries": pmp_entries,
        "enableVector": True,
        "vectorVlen": vector_vlen,
        "vectorDlen": vector_dlen,
        "vectorMemBits": vector_mem_bits,
        "vectorFmaPipes": 2,
        "vectorPrfEntries": vector_prf_entries,
        "chiInterconnect": True,
        "chiTopology": topology,
        "chiNodeIdBits": 7,
        "chiDataBits": 256,
        "chiLCreditDepth": 4,
        "chiPipelineStages": 1,
        "chiEnableDct": True,
        "chiEnableDmt": True,
        "externalChiMode": external_chi_mode,
        "externalAxi5": external_axi5,
        "enableCoherentDma": True,
        "virtualAddressBits": 48,
        "enableSupervisor": True,
        "enableHypervisor": True,
        "memoryRegions": [
            {
                "base": str(CLINT_BASE),
                "size": str(CLINT_SIZE),
                "readable": True,
                "writable": True,
                "executable": False,
                "device": True,
                "atomic": False,
                "dataCacheable": False,
            },
            {
                "base": str(MMIO_GUARD_BASE),
                "size": str(MMIO_GUARD_SIZE),
                "readable": True,
                "writable": True,
                "executable": False,
                "device": True,
                "atomic": False,
                "dataCacheable": False,
            },
            {
                "base": str(DRAM_BASE),
                "size": str(DRAM_SIZE),
                "readable": True,
                "writable": True,
                "executable": True,
                "device": False,
                "atomic": True,
                "dataCacheable": True,
            },
        ],
    }


def _build_tag(
    harts: int,
    topology: str,
    l3_cache_bytes: int,
    vector_vlen: int,
    external_axi5: bool,
    pmp_entries: int,
    enable_l1d_prefetch: bool,
) -> str:
    parts = [f"{harts}c", topology.lower()]
    if l3_cache_bytes > 0:
        parts.append(f"l3_{l3_cache_bytes}")
    if vector_vlen != 128:
        parts.append(f"v{vector_vlen}")
    if external_axi5:
        parts.append("axi5")
    if pmp_entries == 0:
        parts.append("pmp0")
    if not enable_l1d_prefetch:
        parts.append("nopf")
    return "_".join(parts)


def build_cluster_sim(
    work_dir: Path,
    harts: int,
    topology: str,
    jobs: int,
    l3_cache_bytes: int = 0,
    *,
    vector_vlen: int = 128,
    vector_dlen: int = 128,
    vector_mem_bits: int = 128,
    vector_prf_entries: int = 64,
    external_axi5: bool = False,
    pmp_entries: int = 16,
    enable_l1d_prefetch: bool = True,
) -> tuple[Path, float, float]:
    tag = _build_tag(
        harts, topology, l3_cache_bytes, vector_vlen, external_axi5, pmp_entries, enable_l1d_prefetch
    )
    cfg_path = work_dir / f"cluster_{tag}.json"
    rtl_dir = work_dir / f"rtl_{tag}"
    obj_dir = work_dir / f"obj_{tag}"
    cpp_path = work_dir / "smp_tb.cpp"
    exe_path = obj_dir / "VDitDahA3Cluster"

    cfg_text = (
        json.dumps(
            cluster_config(
                harts,
                topology,
                l3_cache_bytes,
                vector_vlen=vector_vlen,
                vector_dlen=vector_dlen,
                vector_mem_bits=vector_mem_bits,
                vector_prf_entries=vector_prf_entries,
                external_axi5=external_axi5,
                pmp_entries=pmp_entries,
                enable_l1d_prefetch=enable_l1d_prefetch,
            ),
            indent=2,
        )
        + "\n"
    )
    src_mtime = max(
        (p.stat().st_mtime for p in (REPO_ROOT / "ditdah_a3" / "src").glob("*.scala")),
        default=0.0,
    )
    if (
        exe_path.is_file()
        and cfg_path.is_file()
        and cpp_path.is_file()
        and cfg_path.read_text(encoding="utf-8") == cfg_text
        and cpp_path.read_text(encoding="utf-8") == CPP_HARNESS
        and exe_path.stat().st_mtime >= src_mtime
    ):
        return exe_path, 0.0, 0.0

    work_dir.mkdir(parents=True, exist_ok=True)
    cfg_path.write_text(cfg_text, encoding="utf-8")
    cpp_path.write_text(CPP_HARNESS, encoding="utf-8")

    t0 = time.monotonic()
    subprocess.run(
        [
            "build-ditdah-a3",
            "--top", "DitDahA3Cluster",
            "--config", str(cfg_path),
            "--no-trace",
            "--no-formal-layers",
            "--output", str(rtl_dir),
        ],
        cwd=REPO_ROOT,
        check=True,
    )
    t_gen = time.monotonic() - t0

    waiver = [str(REPO_ROOT / "rtl" / "hardfloat_lint.vlt")] if (rtl_dir / "DitDahA3FloatLibrary.sv").is_file() else []
    j = str(min(max(1, jobs), 4))
    cflags = "-O1 -std=c++17"
    if l3_cache_bytes > 0:
        cflags += " -DDITDAH_HAS_L3"
    if external_axi5:
        cflags += " -DDITDAH_USE_AXI5"
    t1 = time.monotonic()
    subprocess.run(
        [
            "verilator",
            "--cc",
            "--exe",
            "--build",
            "-j", j,
            "--build-jobs", j,
            "--output-groups", "32",
            "--top-module", "DitDahA3Cluster",
            "--x-assign", "fast",
            "--x-initial", "fast",
            "-Wno-DECLFILENAME",
            "-Wno-UNUSED",
            "-Wno-PINCONNECTEMPTY",
            "-Wno-fatal",
            "-O1",
            "-CFLAGS", cflags,
            "-MAKEFLAGS", "OPT_FAST=-O1 OPT_SLOW=-O0",
            "--Mdir", str(obj_dir),
            *waiver,
            "-f", str(rtl_dir / "filelist.f"),
            str(cpp_path),
        ],
        cwd=rtl_dir,
        check=True,
    )
    t_bld = time.monotonic() - t1
    return obj_dir / "VDitDahA3Cluster", t_gen, t_bld


def run_suite_for_harts(
    work_dir: Path,
    harts: int,
    topology: str,
    jobs: int,
    max_cycles: int,
    tests_filter: list[str] | None = None,
    run_neg: bool = True,
    l3_cache_bytes: int = 0,
    *,
    vector_vlen: int = 128,
    vector_dlen: int = 128,
    vector_mem_bits: int = 128,
    vector_prf_entries: int = 64,
    external_axi5: bool = False,
    pmp_entries: int = 16,
    enable_l1d_prefetch: bool = True,
) -> dict:
    tag = _build_tag(
        harts, topology, l3_cache_bytes, vector_vlen, external_axi5, pmp_entries, enable_l1d_prefetch
    )
    exe, t_gen, t_bld = build_cluster_sim(
        work_dir,
        harts,
        topology,
        jobs,
        l3_cache_bytes=l3_cache_bytes,
        vector_vlen=vector_vlen,
        vector_dlen=vector_dlen,
        vector_mem_bits=vector_mem_bits,
        vector_prf_entries=vector_prf_entries,
        external_axi5=external_axi5,
        pmp_entries=pmp_entries,
        enable_l1d_prefetch=enable_l1d_prefetch,
    )
    all_tests = [
        ("t1_coherence", build_test1_coherence(harts)),
        ("t2_atomics", build_test2_atomics(harts)),
        ("t3_ipi_sv48", build_test3_ipi_sv48(harts)),
        ("t4_coherent_dma", build_test4_coherent_dma(harts)),
        ("t5_l3_eviction_hit", build_test5_l3_eviction_hit(harts)),
        ("t6_vector_smp", build_test6_vector_smp(harts)),
        ("t7_l1d_prefetch", build_test7_l1d_prefetch(harts)),
    ]
    tests = [t for t in all_tests if tests_filter is None or t[0] in tests_filter]
    records: list[dict] = []
    total_l3_hits = 0
    for name, img in tests:
        bin_path = work_dir / f"{name}_{tag}.bin"
        bin_path.write_bytes(img)
        t0 = time.monotonic()
        proc = subprocess.run(
            [str(exe), name, str(bin_path), str(harts), str(max_cycles), "0"],
            capture_output=True,
            text=True,
        )
        dt = time.monotonic() - t0
        if proc.returncode != 0:
            print(proc.stdout)
            print(proc.stderr)
            raise RuntimeError(f"SMP test {name} ({tag}) FAILED")
        rec = json.loads(proc.stdout.strip().splitlines()[-1])
        rec["sim_s"] = round(dt, 3)
        total_l3_hits += int(rec.get("l3_hits", 0))
        records.append(rec)
        print(
            f"PASS smp {tag:22s} {name:18s} cycles={rec['cycles']:6d} "
            f"snoops={rec['snoops']:5d} l3_hits={rec.get('l3_hits', 0):5d} sim={dt:.2f}s"
        )
    if l3_cache_bytes > 0 and total_l3_hits == 0:
        raise RuntimeError(f"SMP L3 suite ({tag}) recorded 0 L3 hits!")

    neg_status = "SKIPPED"
    if run_neg and tests:
        neg_name = "t4_coherent_dma" if any(n == "t4_coherent_dma" for n, _ in tests) else tests[-1][0]
        neg_bin = work_dir / f"{neg_name}_{tag}.bin"
        neg_proc = subprocess.run(
            [str(exe), neg_name, str(neg_bin), str(harts), str(max_cycles), "1"],
            capture_output=True,
            text=True,
        )
        if neg_proc.returncode == 0:
            raise RuntimeError(f"Negative control ({neg_name}) for {tag} unexpectedly PASSED!")
        neg_status = f"CAUGHT:{neg_name}"
        print(f"PASS smp {tag:22s} negative_control ({neg_name}) CAUGHT")

    return {
        "tag": tag,
        "harts": harts,
        "topology": topology,
        "l3_cache_bytes": l3_cache_bytes,
        "vector_vlen": vector_vlen,
        "external_axi5": external_axi5,
        "pmp_entries": pmp_entries,
        "enable_l1d_prefetch": enable_l1d_prefetch,
        "rtl_gen_s": round(t_gen, 3),
        "compile_s": round(t_bld, 3),
        "tests": records,
        "negative_control": neg_status,
    }


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, default=REPO_ROOT / "result" / "verify-smp")
    parser.add_argument("--harts", "--cores", dest="harts", type=int, action="append", default=[],
                        help="Hart counts to verify (default: Crossbar 2c/2c-pmp0/4c/2c+L3/5c + Ring 4c/8c-v256-axi5)")
    parser.add_argument("--topology", default="Crossbar", choices=["Crossbar", "Ring"])
    parser.add_argument("--l3-bytes", type=int, default=0, help="L3 cache size in bytes when --harts is specified")
    parser.add_argument("--vlen", type=int, default=128, choices=[128, 256, 512], help="Vector VLEN when --harts is specified")
    parser.add_argument("--axi5", action="store_true", help="Enable external AXI5 when --harts is specified")
    parser.add_argument("--pmp-entries", type=int, default=16, choices=[0, 4, 16, 32], help="PMP entries when --harts is specified")
    parser.add_argument("--no-prefetch", action="store_true", help="Disable L1D hardware prefetcher when --harts is specified")
    parser.add_argument("--tests", nargs="+", default=None, help="Optional subset of test names to run")
    parser.add_argument("--jobs", type=int, default=4, help="Verilator parallel build jobs (capped at 4)")
    parser.add_argument("--max-cycles", type=int, default=250000)
    args = parser.parse_args()

    out_dir = args.output.resolve()
    out_dir.mkdir(parents=True, exist_ok=True)

    suites: list[dict] = []
    build_root = out_dir / "_build"
    build_root.mkdir(parents=True, exist_ok=True)
    if args.harts:
        dlen = min(args.vlen, 256)
        vprf = 96 if args.vlen >= 256 else 64
        for h in args.harts:
            suites.append(
                run_suite_for_harts(
                    build_root,
                    h,
                    args.topology,
                    args.jobs,
                    args.max_cycles,
                    tests_filter=args.tests,
                    l3_cache_bytes=args.l3_bytes,
                    vector_vlen=args.vlen,
                    vector_dlen=dlen,
                    vector_mem_bits=dlen,
                    vector_prf_entries=vprf,
                    external_axi5=args.axi5,
                    pmp_entries=args.pmp_entries,
                    enable_l1d_prefetch=not args.no_prefetch,
                )
            )
    else:
        for h in [2, 4]:
            suites.append(
                run_suite_for_harts(
                    build_root, h, "Crossbar", args.jobs, args.max_cycles, tests_filter=args.tests
                )
            )
        # Autonomous L1D hardware prefetcher (pmpEntries=0 -> autonomousFill=True) + MMIO guard
        suites.append(
            run_suite_for_harts(
                build_root,
                2,
                "Crossbar",
                args.jobs,
                args.max_cycles,
                tests_filter=["t7_l1d_prefetch"],
                pmp_entries=0,
                enable_l1d_prefetch=True,
            )
        )
        # 4-core CHI-E Ring topology coherence, atomics, IPI+Sv48, DMA, RVV 1.0 SMP & prefetch
        suites.append(
            run_suite_for_harts(
                build_root,
                4,
                "Ring",
                args.jobs,
                args.max_cycles,
                tests_filter=args.tests or [
                    "t1_coherence",
                    "t2_atomics",
                    "t3_ipi_sv48",
                    "t4_coherent_dma",
                    "t6_vector_smp",
                    "t7_l1d_prefetch",
                ],
            )
        )
        # 2-core Crossbar with shared 64 KiB L3 cache
        suites.append(
            run_suite_for_harts(
                build_root,
                2,
                "Crossbar",
                args.jobs,
                args.max_cycles,
                tests_filter=args.tests,
                l3_cache_bytes=65536,
            )
        )
        # 5-core Crossbar GroupMux smoke
        suites.append(
            run_suite_for_harts(
                build_root,
                5,
                "Crossbar",
                args.jobs,
                args.max_cycles,
                tests_filter=["t1_coherence", "t2_atomics"],
                run_neg=False,
            )
        )
        # 8-core CHI-E Ring VLEN=256 AXI5 smoke matching rva23-8c-chi-v256
        suites.append(
            run_suite_for_harts(
                build_root,
                8,
                "Ring",
                args.jobs,
                max(args.max_cycles, 350000),
                tests_filter=["t1_coherence", "t6_vector_smp"],
                run_neg=False,
                vector_vlen=256,
                vector_dlen=256,
                vector_mem_bits=256,
                vector_prf_entries=96,
                external_axi5=True,
            )
        )

    summary_path = out_dir / "smp_cluster.json"
    summary_path.write_text(json.dumps({"suites": suites}, indent=2) + "\n", encoding="utf-8")
    print(f"All SMP cluster verification gates passed -> {summary_path}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
