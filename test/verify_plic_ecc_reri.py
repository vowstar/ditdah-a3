#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""End-to-end Verilator RTL verification for PLIC 1.0, SECDED ECC, RERI 1.0, and Cluster integration."""

from __future__ import annotations

import argparse
import json
import re
import struct
import subprocess
import tempfile
import time
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[1]

DRAM_BASE = 0x8000_0000
DRAM_SIZE = 0x0004_0000  # 256 KiB
PLIC_BASE = 0x0C00_0000
RERI_BASE = 0x0201_0000


def _u32(v: int) -> int:
    return v & 0xFFFF_FFFF


def addi(rd: int, rs1: int, imm: int) -> int:
    return _u32(((imm & 0xFFF) << 20) | (rs1 << 15) | (0 << 12) | (rd << 7) | 0x13)


def lui(rd: int, imm20: int) -> int:
    return _u32(((imm20 & 0xF_FFFF) << 12) | (rd << 7) | 0x37)


def ori(rd: int, rs1: int, imm: int) -> int:
    return _u32(((imm & 0xFFF) << 20) | (rs1 << 15) | (6 << 12) | (rd << 7) | 0x13)


def slli(rd: int, rs1: int, sh: int) -> int:
    return _u32(((sh & 0x3F) << 20) | (rs1 << 15) | (1 << 12) | (rd << 7) | 0x13)


def srli(rd: int, rs1: int, sh: int) -> int:
    return _u32(((sh & 0x3F) << 20) | (rs1 << 15) | (5 << 12) | (rd << 7) | 0x13)


def add(rd: int, rs1: int, rs2: int) -> int:
    return _u32((rs2 << 20) | (rs1 << 15) | (0 << 12) | (rd << 7) | 0x33)


def lw(rd: int, rs1: int, imm: int) -> int:
    return _u32(((imm & 0xFFF) << 20) | (rs1 << 15) | (2 << 12) | (rd << 7) | 0x03)


def ld(rd: int, rs1: int, imm: int) -> int:
    return _u32(((imm & 0xFFF) << 20) | (rs1 << 15) | (3 << 12) | (rd << 7) | 0x03)


def sw(rs2: int, rs1: int, imm: int) -> int:
    return _u32((((imm >> 5) & 0x7F) << 25) | (rs2 << 20) | (rs1 << 15) | (2 << 12) | ((imm & 0x1F) << 7) | 0x23)


def sd(rs2: int, rs1: int, imm: int) -> int:
    return _u32((((imm >> 5) & 0x7F) << 25) | (rs2 << 20) | (rs1 << 15) | (3 << 12) | ((imm & 0x1F) << 7) | 0x23)


def beq(rs1: int, rs2: int, off: int) -> int:
    return _u32(
        (((off >> 12) & 1) << 31)
        | (((off >> 5) & 0x3F) << 25)
        | (rs2 << 20)
        | (rs1 << 15)
        | (0 << 12)
        | (((off >> 1) & 0xF) << 8)
        | (((off >> 11) & 1) << 7)
        | 0x63
    )


def bne(rs1: int, rs2: int, off: int) -> int:
    return _u32(
        (((off >> 12) & 1) << 31)
        | (((off >> 5) & 0x3F) << 25)
        | (rs2 << 20)
        | (rs1 << 15)
        | (1 << 12)
        | (((off >> 1) & 0xF) << 8)
        | (((off >> 11) & 1) << 7)
        | 0x63
    )


def jal(rd: int, off: int) -> int:
    return _u32(
        (((off >> 20) & 1) << 31)
        | (((off >> 1) & 0x3FF) << 21)
        | (((off >> 11) & 1) << 20)
        | (((off >> 12) & 0xFF) << 12)
        | (rd << 7)
        | 0x6F
    )


def csrrw(rd: int, csr: int, rs1: int) -> int:
    return _u32(((csr & 0xFFF) << 20) | (rs1 << 15) | (1 << 12) | (rd << 7) | 0x73)


def csrrs(rd: int, csr: int, rs1: int) -> int:
    return _u32(((csr & 0xFFF) << 20) | (rs1 << 15) | (2 << 12) | (rd << 7) | 0x73)


def csrrsi(rd: int, csr: int, zimm: int) -> int:
    return _u32(((csr & 0xFFF) << 20) | ((zimm & 0x1F) << 15) | (6 << 12) | (rd << 7) | 0x73)


def csrrci(rd: int, csr: int, zimm: int) -> int:
    return _u32(((csr & 0xFFF) << 20) | ((zimm & 0x1F) << 15) | (7 << 12) | (rd << 7) | 0x73)


MRET = 0x3020_0073
FENCE_RW = 0x0FF0_000F


def li32(rd: int, val: int) -> list[int]:
    val &= 0xFFFF_FFFF
    lo = val & 0xFFF
    hi = (val >> 12) & 0xF_FFFF
    if lo >= 0x800:
        hi = (hi + 1) & 0xF_FFFF
        lo -= 0x1000
    insns: list[int] = []
    if hi != 0:
        insns.append(lui(rd, hi))
        if lo != 0:
            insns.append(addi(rd, rd, lo))
    else:
        insns.append(addi(rd, 0, lo))
    if val & 0x8000_0000:
        insns.append(slli(rd, rd, 32))
        insns.append(srli(rd, rd, 32))
    return insns


# ---------------------------------------------------------------------------
# Suite 1: Standalone PLIC 1.0 Verilator Testbench
# ---------------------------------------------------------------------------
PLIC_CPP = r"""
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include "VDitDahA3Plic.h"
#include "verilated.h"

struct PlicTb {
  VDitDahA3Plic dut;
  uint64_t cyc = 0;

  void tick() {
    dut.clock = 0;
    dut.eval();
    dut.clock = 1;
    dut.eval();
    cyc++;
  }

  void reset() {
    dut.reset = 1;
    dut.sourceIrq = 0;
    dut.edgeTriggered = 0;
    dut.axi_aw_valid = 0;
    dut.axi_w_valid = 0;
    dut.axi_b_ready = 1;
    dut.axi_ar_valid = 0;
    dut.axi_r_ready = 1;
    for (int i = 0; i < 4; i++) tick();
    dut.reset = 0;
    tick();
  }

  uint8_t axi_write32(uint64_t addr, uint32_t data, uint8_t len = 0, uint8_t size = 2, uint8_t strb4 = 0xF) {
    uint32_t lane = (addr >> 2) & 3;
    dut.axi_aw_valid = 1;
    dut.axi_aw_bits_id = 1;
    dut.axi_aw_bits_addr = addr;
    dut.axi_aw_bits_len = len;
    dut.axi_aw_bits_size = size;
    dut.axi_aw_bits_burst = 1;
    dut.axi_aw_bits_lock = 0;
    dut.axi_aw_bits_cache = 0;
    dut.axi_aw_bits_prot = 0;
    dut.axi_aw_bits_qos = 0;
    dut.axi_aw_bits_region = 0;
    for (int t = 0; t < 64; t++) {
      dut.eval();
      if (dut.axi_aw_ready) { tick(); break; }
      tick();
    }
    dut.axi_aw_valid = 0;

    for (int beat = 0; beat <= len; beat++) {
      dut.axi_w_valid = 1;
      for (int i = 0; i < 4; i++) dut.axi_w_bits_data[i] = 0;
      dut.axi_w_bits_data[lane] = data;
      dut.axi_w_bits_strb = uint16_t(strb4) << (lane * 4);
      dut.axi_w_bits_last = (beat == len) ? 1 : 0;
      for (int t = 0; t < 64; t++) {
        dut.eval();
        if (dut.axi_w_ready) { tick(); break; }
        tick();
      }
    }
    dut.axi_w_valid = 0;

    uint8_t resp = 0xFF;
    for (int t = 0; t < 64; t++) {
      dut.eval();
      if (dut.axi_b_valid) {
        resp = dut.axi_b_bits_resp;
        tick();
        break;
      }
      tick();
    }
    return resp;
  }

  uint8_t axi_read32(uint64_t addr, uint32_t &out, uint8_t len = 0, uint8_t size = 2) {
    uint32_t lane = (addr >> 2) & 3;
    dut.axi_ar_valid = 1;
    dut.axi_ar_bits_id = 2;
    dut.axi_ar_bits_addr = addr;
    dut.axi_ar_bits_len = len;
    dut.axi_ar_bits_size = size;
    dut.axi_ar_bits_burst = 1;
    dut.axi_ar_bits_lock = 0;
    dut.axi_ar_bits_cache = 0;
    dut.axi_ar_bits_prot = 0;
    dut.axi_ar_bits_qos = 0;
    dut.axi_ar_bits_region = 0;
    for (int t = 0; t < 64; t++) {
      dut.eval();
      if (dut.axi_ar_ready) { tick(); break; }
      tick();
    }
    dut.axi_ar_valid = 0;

    uint8_t resp = 0xFF;
    out = 0;
    int beats = 0;
    for (int t = 0; t < 64; t++) {
      dut.eval();
      if (dut.axi_r_valid) {
        if (beats == 0) {
          out = dut.axi_r_bits_data[lane];
          resp = dut.axi_r_bits_resp;
        }
        bool last = dut.axi_r_bits_last != 0;
        beats++;
        tick();
        if (last) break;
      } else {
        tick();
      }
    }
    return resp;
  }
};

#define CHECK(cond, msg) do { if (!(cond)) { std::fprintf(stderr, "FAIL PLIC: %s\n", msg); return 1; } } while (0)

int main(int argc, char **argv) {
  Verilated::commandArgs(argc, argv);
  PlicTb tb;
  tb.reset();
  uint32_t v = 0;

  // 1. Source 0 priority is hardwired 0
  CHECK(tb.axi_write32(0x000000, 7) == 0, "src0 write ok");
  CHECK(tb.axi_read32(0x000000, v) == 0 && v == 0, "src0 reads 0");

  // 2. Source priorities (3-bit masking)
  CHECK(tb.axi_write32(0x000004, 4) == 0, "src1 prio=4");
  CHECK(tb.axi_write32(0x000008, 6) == 0, "src2 prio=6");
  CHECK(tb.axi_write32(0x00000C, 4) == 0, "src3 prio=4");
  CHECK(tb.axi_write32(0x000010, 5) == 0, "src4 prio=5");
  CHECK(tb.axi_write32(0x000014, 0xFF) == 0, "src5 prio masked");
  CHECK(tb.axi_read32(0x000014, v) == 0 && v == 7, "src5 prio masked to 3 bits");

  // 3. Context enables (bit 0 hardwired 0): ctx0(H0 M)=src1,2,3; ctx1(H0 S)=src4; ctx3(H1 S)=src5
  CHECK(tb.axi_write32(0x002000, 0x0F) == 0, "ctx0 enable write");
  CHECK(tb.axi_read32(0x002000, v) == 0 && v == 0x0E, "ctx0 bit0 hardwired 0");
  CHECK(tb.axi_write32(0x002080, 1u << 4) == 0, "ctx1 enable src4");
  CHECK(tb.axi_write32(0x002180, 1u << 5) == 0, "ctx3 enable src5");

  // 4. Threshold gating on ctx0
  CHECK(tb.axi_write32(0x200000, 4) == 0, "ctx0 threshold=4");
  tb.dut.sourceIrq = (1u << 0) | (1u << 2); // src 1 (prio 4) and src 3 (prio 4)
  tb.tick();
  CHECK((tb.dut.meip & 1) == 0, "prio 4 <= threshold 4 must NOT assert meip[0]");

  // PLIC 1.0 §7: polling claim still claims src 1 (lowest ID tie-break!) even below threshold
  CHECK(tb.axi_read32(0x200004, v) == 0 && v == 1, "poll claim returns lowest ID 1 below threshold");
  // Check pending bit 1 cleared while bit 3 still pending
  CHECK(tb.axi_read32(0x001000, v) == 0 && ((v & (1u << 1)) == 0) && ((v & (1u << 3)) != 0),
        "claim cleared pending[1] while pending[3] stays set");

  // Negative control: completing wrong/unclaimed ID 2 does NOT clear src 1 active!
  CHECK(tb.axi_write32(0x200004, 2) == 0, "complete unclaimed id 2 ignored");
  tb.tick();
  CHECK(tb.axi_read32(0x001000, v) == 0 && ((v & (1u << 1)) == 0),
        "src1 stays active (not re-pended) after wrong complete ID");

  // Complete claimed ID 1 -> clears active and level-triggered sourceIrq[0] rearms pending[1]!
  CHECK(tb.axi_write32(0x200004, 1) == 0, "complete claimed id 1");
  tb.tick();
  CHECK(tb.axi_read32(0x001000, v) == 0 && ((v & (1u << 1)) != 0),
        "level-triggered src1 rearmed after completing claimed id 1");

  // 5. Lower threshold to 3 and assert src 2 (prio 6) too -> order must be 2, then 1, then 3, then 0
  CHECK(tb.axi_write32(0x200000, 3) == 0, "ctx0 threshold=3");
  tb.dut.sourceIrq = (1u << 0) | (1u << 1) | (1u << 2); // src 1, 2, 3
  tb.tick();
  CHECK((tb.dut.meip & 1) == 1, "meip[0] asserted");
  tb.dut.sourceIrq = 0; // deassert external lines after gateway latched pending
  tb.tick();
  CHECK(tb.axi_read32(0x200004, v) == 0 && v == 2, "claim 1st = highest prio src 2");
  CHECK(tb.axi_read32(0x200004, v) == 0 && v == 1, "claim 2nd = tie-break lowest ID src 1");
  CHECK(tb.axi_read32(0x200004, v) == 0 && v == 3, "claim 3rd = src 3");
  CHECK(tb.axi_read32(0x200004, v) == 0 && v == 0, "claim 4th = 0 (none pending)");
  CHECK((tb.dut.meip & 1) == 0, "meip[0] deasserted after all claimed");
  CHECK(tb.axi_write32(0x200004, 2) == 0 && tb.axi_write32(0x200004, 1) == 0 && tb.axi_write32(0x200004, 3) == 0,
        "complete all 3");

  // 6. Multi-context routing: seip[0] (src4) and seip[1] (src5)
  tb.dut.sourceIrq = (1u << 3) | (1u << 4); // src 4, src 5
  tb.tick();
  CHECK((tb.dut.seip & 1) == 1 && ((tb.dut.seip >> 1) & 1) == 1, "seip[0] and seip[1] asserted");
  CHECK(tb.axi_read32(0x201004, v) == 0 && v == 4, "ctx1 claims src 4");
  CHECK(tb.axi_read32(0x203004, v) == 0 && v == 5, "ctx3 claims src 5");
  tb.dut.sourceIrq = 0;
  CHECK(tb.axi_write32(0x201004, 4) == 0 && tb.axi_write32(0x203004, 5) == 0, "complete ctx1 & ctx3");
  tb.tick();
  CHECK(tb.dut.seip == 0, "seip cleared");

  // 7. Edge-triggered source 1: pulse 1 cycle -> pending -> claim & complete -> no rearm
  tb.dut.edgeTriggered = 1u << 0;
  tb.dut.sourceIrq = 1u << 0;
  tb.tick();
  tb.dut.sourceIrq = 0;
  tb.tick();
  CHECK(tb.axi_read32(0x200004, v) == 0 && v == 1, "edge src1 claimed");
  CHECK(tb.axi_write32(0x200004, 1) == 0, "edge src1 completed");
  tb.tick();
  CHECK(tb.axi_read32(0x200004, v) == 0 && v == 0, "edge src1 did not rearm");

  // 8. Negative controls: AXI burst and misaligned access return SLVERR (resp=2) without mutating state
  CHECK(tb.axi_write32(0x000004, 1, /*len=*/1) == 2, "burst write rejected with SLVERR");
  CHECK(tb.axi_read32(0x000004, v, /*len=*/1) == 2, "burst read rejected with SLVERR");
  CHECK(tb.axi_read32(0x000004, v) == 0 && v == 4, "burst write did not mutate src1 prio");
  CHECK(tb.axi_write32(0x000002, 1) == 2, "misaligned write rejected with SLVERR");

  std::printf("PASS_PLIC_UNIT cycles=%llu\n", (unsigned long long)tb.cyc);
  return 0;
}
"""

# ---------------------------------------------------------------------------
# Suite 2: Standalone SECDED ECC + RERI 1.0 Verilator Testbench
# ---------------------------------------------------------------------------
ECC_RERI_CPP = r"""
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include "VDitDahA3Ecc.h"
#include "VDitDahA3Reri.h"
#include "verilated.h"

#define CHECK(cond, msg) do { if (!(cond)) { std::fprintf(stderr, "FAIL ECC/RERI: %s\n", msg); return 1; } } while (0)

static int test_ecc() {
  VDitDahA3Ecc ecc;
  ecc.clock = 0;
  ecc.reset = 0;
  const uint64_t patterns[] = {
      0x0000000000000000ULL,
      0xFFFFFFFFFFFFFFFFULL,
      0x0123456789ABCDEFULL,
      0xFEDCBA9876543210ULL,
      0xA5A5A5A55A5A5A5AULL,
      0x8000000000000001ULL,
  };
  for (uint64_t pat : patterns) {
    ecc.encData = pat;
    ecc.eval();
    uint64_t cw_lo = (uint64_t(ecc.encCodeword[1]) << 32) | uint64_t(ecc.encCodeword[0]);
    uint32_t cw_hi = ecc.encCodeword[2] & 0xFFu;
    uint8_t chk = ecc.encCheck;
    CHECK(cw_lo == pat && cw_hi == chk, "encode64 packs {check, data}");

    // 0-bit flip
    ecc.decCodeword[0] = ecc.encCodeword[0];
    ecc.decCodeword[1] = ecc.encCodeword[1];
    ecc.decCodeword[2] = ecc.encCodeword[2];
    ecc.eval();
    CHECK(ecc.sbe == 0 && ecc.dbe == 0 && ecc.syndrome == 0 && ecc.decData == pat && ecc.decCheck == chk,
          "0-bit flip clean");

    // Exhaustive ALL 72 single-bit flips
    for (int bit = 0; bit < 72; bit++) {
      ecc.decCodeword[0] = ecc.encCodeword[0];
      ecc.decCodeword[1] = ecc.encCodeword[1];
      ecc.decCodeword[2] = ecc.encCodeword[2];
      ecc.decCodeword[bit / 32] ^= (1u << (bit % 32));
      ecc.eval();
      CHECK(ecc.sbe == 1 && ecc.dbe == 0 && ecc.syndrome != 0 && ecc.decData == pat && ecc.decCheck == chk,
            "1-bit flip corrected");
    }
  }

  // Exhaustive ALL C(72, 2) = 2556 double-bit flips on a non-trivial pattern
  ecc.encData = 0xCAFEBABE12345678ULL;
  ecc.eval();
  int dbe_checked = 0;
  for (int i = 0; i < 72; i++) {
    for (int j = i + 1; j < 72; j++) {
      ecc.decCodeword[0] = ecc.encCodeword[0];
      ecc.decCodeword[1] = ecc.encCodeword[1];
      ecc.decCodeword[2] = ecc.encCodeword[2];
      ecc.decCodeword[i / 32] ^= (1u << (i % 32));
      ecc.decCodeword[j / 32] ^= (1u << (j % 32));
      ecc.eval();
      CHECK(ecc.sbe == 0 && ecc.dbe == 1 && ecc.syndrome != 0, "2-bit flip detected as DBE");
      dbe_checked++;
    }
  }
  CHECK(dbe_checked == 2556, "all 2556 double-bit pairs verified");
  std::printf("PASS_ECC_UNIT patterns=6 sbe_checks=432 dbe_checks=%d\n", dbe_checked);
  return 0;
}

struct ReriTb {
  VDitDahA3Reri dut;
  uint64_t cyc = 0;

  void clear_err() {
    dut.errorIn_0_valid = 0; dut.errorIn_0_uncorrected = 0; dut.errorIn_0_addrValid = 0;
    dut.errorIn_0_addr = 0; dut.errorIn_0_syndrome = 0; dut.errorIn_0_errorCode = 0; dut.errorIn_0_sourceId = 0;
    dut.errorIn_1_valid = 0; dut.errorIn_1_uncorrected = 0; dut.errorIn_1_addrValid = 0;
    dut.errorIn_1_addr = 0; dut.errorIn_1_syndrome = 0; dut.errorIn_1_errorCode = 0; dut.errorIn_1_sourceId = 0;
    dut.errorIn_2_valid = 0; dut.errorIn_2_uncorrected = 0; dut.errorIn_2_addrValid = 0;
    dut.errorIn_2_addr = 0; dut.errorIn_2_syndrome = 0; dut.errorIn_2_errorCode = 0; dut.errorIn_2_sourceId = 0;
    dut.errorIn_3_valid = 0; dut.errorIn_3_uncorrected = 0; dut.errorIn_3_addrValid = 0;
    dut.errorIn_3_addr = 0; dut.errorIn_3_syndrome = 0; dut.errorIn_3_errorCode = 0; dut.errorIn_3_sourceId = 0;
  }

  void tick() {
    dut.clock = 0; dut.eval();
    dut.clock = 1; dut.eval();
    cyc++;
  }

  void reset() {
    dut.reset = 1;
    clear_err();
    dut.axi_aw_valid = 0; dut.axi_w_valid = 0; dut.axi_b_ready = 1;
    dut.axi_ar_valid = 0; dut.axi_r_ready = 1;
    for (int i = 0; i < 4; i++) tick();
    dut.reset = 0;
    tick();
  }

  uint8_t write64(uint64_t addr, uint64_t val, uint8_t len = 0) {
    uint32_t dlane = (addr >> 3) & 1;
    dut.axi_aw_valid = 1;
    dut.axi_aw_bits_id = 1;
    dut.axi_aw_bits_addr = addr;
    dut.axi_aw_bits_len = len;
    dut.axi_aw_bits_size = 3;
    dut.axi_aw_bits_burst = 1;
    dut.axi_aw_bits_lock = 0; dut.axi_aw_bits_cache = 0;
    dut.axi_aw_bits_prot = 0; dut.axi_aw_bits_qos = 0; dut.axi_aw_bits_region = 0;
    for (int t = 0; t < 64; t++) { dut.eval(); if (dut.axi_aw_ready) { tick(); break; } tick(); }
    dut.axi_aw_valid = 0;
    for (int b = 0; b <= len; b++) {
      dut.axi_w_valid = 1;
      for (int i = 0; i < 4; i++) dut.axi_w_bits_data[i] = 0;
      dut.axi_w_bits_data[dlane * 2] = uint32_t(val & 0xFFFFFFFFULL);
      dut.axi_w_bits_data[dlane * 2 + 1] = uint32_t(val >> 32);
      dut.axi_w_bits_strb = uint16_t(0xFFu) << (dlane * 8);
      dut.axi_w_bits_last = (b == len) ? 1 : 0;
      for (int t = 0; t < 64; t++) { dut.eval(); if (dut.axi_w_ready) { tick(); break; } tick(); }
    }
    dut.axi_w_valid = 0;
    uint8_t resp = 0xFF;
    for (int t = 0; t < 64; t++) {
      dut.eval();
      if (dut.axi_b_valid) { resp = dut.axi_b_bits_resp; tick(); break; }
      tick();
    }
    return resp;
  }

  uint8_t read64(uint64_t addr, uint64_t &out, uint8_t len = 0) {
    uint32_t dlane = (addr >> 3) & 1;
    dut.axi_ar_valid = 1;
    dut.axi_ar_bits_id = 2;
    dut.axi_ar_bits_addr = addr;
    dut.axi_ar_bits_len = len;
    dut.axi_ar_bits_size = 3;
    dut.axi_ar_bits_burst = 1;
    dut.axi_ar_bits_lock = 0; dut.axi_ar_bits_cache = 0;
    dut.axi_ar_bits_prot = 0; dut.axi_ar_bits_qos = 0; dut.axi_ar_bits_region = 0;
    for (int t = 0; t < 64; t++) { dut.eval(); if (dut.axi_ar_ready) { tick(); break; } tick(); }
    dut.axi_ar_valid = 0;
    uint8_t resp = 0xFF;
    out = 0;
    int beats = 0;
    for (int t = 0; t < 64; t++) {
      dut.eval();
      if (dut.axi_r_valid) {
        if (beats == 0) {
          out = (uint64_t(dut.axi_r_bits_data[dlane * 2 + 1]) << 32) | uint64_t(dut.axi_r_bits_data[dlane * 2]);
          resp = dut.axi_r_bits_resp;
        }
        bool last = dut.axi_r_bits_last != 0;
        beats++;
        tick();
        if (last) break;
      } else tick();
    }
    return resp;
  }
};

static int test_reri() {
  ReriTb tb;
  tb.reset();
  uint64_t v = 0;

  CHECK(tb.read64(0x000, v) == 0 && v == 0x0000010000030001ULL, "vendor_imp_id");
  CHECK(tb.read64(0x008, v) == 0 && ((v >> 56) == 1) && (((v >> 16) & 0xFFFF) == 4), "bank_info");
  CHECK(tb.read64(0x010, v) == 0 && v == 1ULL, "valid_summary empty");

  // Inject 1st CE on record 0
  tb.dut.errorIn_0_valid = 1;
  tb.dut.errorIn_0_uncorrected = 0;
  tb.dut.errorIn_0_addrValid = 1;
  tb.dut.errorIn_0_addr = 0x80001230ULL;
  tb.dut.errorIn_0_syndrome = 0x1Cu;
  tb.dut.errorIn_0_errorCode = 1u;
  tb.dut.errorIn_0_sourceId = 1u;
  tb.tick();
  tb.clear_err();
  tb.tick();

  CHECK(tb.dut.validSummary == 1 && tb.dut.ceIrq == 0 && tb.dut.ueFatal == 0, "CE logged without overflow");
  CHECK(tb.read64(0x048, v) == 0 && (v & 1) && ((v >> 1) & 1) && !((v >> 3) & 1) && !((v >> 6) & 1) &&
        ((v >> 23) & 1) && ((v >> 48) == 1), "status_0 CE fields");
  CHECK(tb.read64(0x050, v) == 0 && v == 0x80001230ULL, "addr_0 captured");
  CHECK(tb.read64(0x058, v) == 0 && (v & 0xFF) == 0x1C && ((v >> 8) & 0xFF) == 1 && ((v >> 16) & 0xFF) == 1,
        "info_0 captured");

  // Inject 2nd CE on record 0 -> sets MO=1 and clears RDIP=0!
  tb.dut.errorIn_0_valid = 1;
  tb.dut.errorIn_0_uncorrected = 0;
  tb.dut.errorIn_0_addrValid = 1;
  tb.dut.errorIn_0_addr = 0x80009990ULL;
  tb.dut.errorIn_0_syndrome = 0x2Au;
  tb.dut.errorIn_0_errorCode = 1u;
  tb.dut.errorIn_0_sourceId = 1u;
  tb.tick();
  tb.clear_err();
  tb.tick();
  CHECK(tb.read64(0x048, v) == 0 && ((v >> 6) & 1) && !((v >> 23) & 1) && ((v >> 48) == 2),
        "2nd CE sets MO, clears RDIP, increments CEC");

  // Negative control: SINV=1 without SRDP=1 while RDIP=0 MUST NOT clear V!
  CHECK(tb.write64(0x040, (1ULL << 48) | 0x87ULL) == 0, "sinv without rdip");
  CHECK(tb.read64(0x048, v) == 0 && (v & 1), "record stayed valid when rdip=0");

  // Now SRDP=1 + SINV=1 clears V, CE, MO while preserving CEC=2
  CHECK(tb.write64(0x040, (3ULL << 48) | 0x87ULL) == 0, "srdp+sinv clears record");
  CHECK(tb.read64(0x048, v) == 0 && !(v & 1) && ((v >> 48) == 2), "record cleared, cec preserved");

  // Preload CEC=0xFFFF while invalid, then inject CE -> wraps to 0, sets CECO=1, asserts ceIrq=1!
  CHECK(tb.write64(0x048, 0xFFFFULL << 48) == 0, "preload cec=0xffff");
  tb.dut.errorIn_0_valid = 1;
  tb.dut.errorIn_0_uncorrected = 0;
  tb.dut.errorIn_0_addrValid = 1;
  tb.dut.errorIn_0_addr = 0x80002220ULL;
  tb.dut.errorIn_0_syndrome = 0x07u;
  tb.dut.errorIn_0_errorCode = 1u;
  tb.dut.errorIn_0_sourceId = 1u;
  tb.tick();
  tb.clear_err();
  tb.tick();
  CHECK(tb.dut.ceIrq == 1 && tb.dut.ueFatal == 0, "CECO overflow triggers ceIrq");
  CHECK(tb.read64(0x048, v) == 0 && ((v >> 21) & 1) && ((v >> 48) == 0), "CECO=1 and CEC wrapped to 0");

  // UE escalates over valid CE: replaces payload, keeps both CE & UE bits, asserts ueFatal=1!
  tb.dut.errorIn_0_valid = 1;
  tb.dut.errorIn_0_uncorrected = 1;
  tb.dut.errorIn_0_addrValid = 1;
  tb.dut.errorIn_0_addr = 0x80004560ULL;
  tb.dut.errorIn_0_syndrome = 0x3Au;
  tb.dut.errorIn_0_errorCode = 2u;
  tb.dut.errorIn_0_sourceId = 2u;
  tb.tick();
  tb.clear_err();
  tb.tick();
  CHECK(tb.dut.ueFatal == 1, "UE asserts ueFatal");
  CHECK(tb.read64(0x048, v) == 0 && (v & 1) && ((v >> 1) & 1) && ((v >> 3) & 1), "CE+UE both set");
  CHECK(tb.read64(0x050, v) == 0 && v == 0x80004560ULL, "UE payload replaced CE addr");
  CHECK(tb.read64(0x058, v) == 0 && (v & 0xFF) == 0x3A && ((v >> 48) == 1), "UE syndrome & ueCount=1");

  // Clear record -> ueFatal deasserts
  CHECK(tb.write64(0x040, (3ULL << 48) | 0x87ULL) == 0, "clear UE");
  tb.tick();
  CHECK(tb.dut.ueFatal == 0, "ueFatal deasserted");

  // Negative control: AXI burst returns SLVERR without modifying control
  CHECK(tb.write64(0x040, 0, /*len=*/1) == 2, "burst write SLVERR");
  CHECK(tb.read64(0x040, v, /*len=*/1) == 2, "burst read SLVERR");
  CHECK(tb.read64(0x040, v) == 0 && (v & 0xFF) == 0x87, "control untouched after burst SLVERR");

  std::printf("PASS_RERI_UNIT cycles=%llu\n", (unsigned long long)tb.cyc);
  return 0;
}

int main(int argc, char **argv) {
  Verilated::commandArgs(argc, argv);
  if (test_ecc() != 0) return 1;
  if (test_reri() != 0) return 1;
  return 0;
}
"""

# ---------------------------------------------------------------------------
# Suite 3: End-to-End DitDahA3Cluster (PLIC 1.0 + SECDED ECC + RERI 1.0)
# ---------------------------------------------------------------------------
def build_cluster_firmware() -> bytes:
    """RV64I/Zicsr firmware verifying PLIC priority/tie-break/claim/complete + RERI SBE/DBE."""
    # Mailbox addresses in DRAM (uncached/coherent via DRAM):
    # 0x8000_2000 : FW->TB command handshake (1=PLIC ready, 2=SBE ready, 3=DBE ready, 0x600DCAFE=DONE)
    # 0x8000_2008 : TB->FW ack/count (TB sets 1 after SBE injected, 2 after DBE injected)
    # 0x8000_2010 : claim count
    # 0x8000_2018 : claimed ID 0 (expect 2)
    # 0x8000_2020 : claimed ID 1 (expect 1)
    # 0x8000_2028 : claimed ID 2 (expect 3)
    # 0x8000_2030 : RERI SBE status_0
    # 0x8000_2038 : RERI SBE addr_0
    # 0x8000_2040 : RERI SBE info_0
    # 0x8000_2048 : RERI DBE status_0
    # 0x8000_2050 : RERI DBE addr_0
    # 0x8000_2058 : RERI DBE info_0
    # 0x8000_2060 : RERI valid_summary after final clear (expect 1)
    MBOX = 0x8000_2000

    code: list[int] = []
    labels: dict[str, int] = {}
    fixups: list[tuple[int, str, str, int, int]] = []

    def emit(insn: int) -> None:
        code.append(insn)

    def label(name: str) -> None:
        labels[name] = len(code) * 4

    def b_cond(kind: str, rs1: int, rs2: int, target: str) -> None:
        fixups.append((len(code), kind, target, rs1, rs2))
        emit(0)

    def j_to(target: str) -> None:
        fixups.append((len(code), "jal", target, 0, 0))
        emit(0)

    # Register plan:
    # x10 (a0) = MBOX base (0x8000_2000)
    # x11 (a1) = PLIC base (0x0C00_0000)
    # x12 (a2) = RERI base (0x0201_0000)
    # x13 (a3) = PLIC ctx0 base (0x0C20_0000)
    # x14..x20 = scratch
    for insn in li32(10, MBOX):
        emit(insn)
    for insn in li32(11, PLIC_BASE):
        emit(insn)
    for insn in li32(12, RERI_BASE):
        emit(insn)
    for insn in li32(13, PLIC_BASE + 0x20_0000):
        emit(insn)

    # Set mtvec = DRAM_BASE + trap_handler offset (we place trap_handler at fixed 0x8000_0400)
    for insn in li32(14, DRAM_BASE + 0x400):
        emit(insn)
    emit(csrrw(0, 0x305, 14))  # mtvec

    # Configure PLIC: prio[1]=4, prio[2]=6, prio[3]=4; ctx0 enable=0xE; ctx0 threshold=2
    emit(addi(14, 0, 4))
    emit(sw(14, 11, 4))        # prio[1] = 4
    emit(addi(14, 0, 6))
    emit(sw(14, 11, 8))        # prio[2] = 6
    emit(addi(14, 0, 4))
    emit(sw(14, 11, 12))       # prio[3] = 4
    emit(addi(14, 0, 0x0E))
    for insn in li32(15, PLIC_BASE + 0x2000):
        emit(insn)
    emit(sw(14, 15, 0))        # ctx0 enable = 0b1110 (src 1,2,3)
    emit(addi(14, 0, 2))
    emit(sw(14, 13, 0))        # ctx0 threshold = 2

    # Zero claim count
    emit(sd(0, 10, 0x10))
    emit(FENCE_RW)

    # Enable mie.MEIE (bit 11 = 0x800) and mstatus.MIE (bit 3 = 8)
    emit(addi(14, 0, 0x400))
    emit(add(14, 14, 14))      # 0x800
    emit(csrrs(0, 0x304, 14))  # mie
    emit(csrrsi(0, 0x300, 8))  # mstatus.MIE = 1

    # Signal TB to assert PLIC IRQs 1, 2, 3!
    emit(addi(14, 0, 1))
    emit(sd(14, 10, 0x00))
    emit(FENCE_RW)

    # Wait until 3 claims have been handled by M-mode trap handler
    label("wait_plic")
    emit(ld(14, 10, 0x10))
    emit(addi(15, 0, 3))
    b_cond("bne", 14, 15, "wait_plic")

    # Disable MIE while testing RERI MMIO and cached L1D/L2 ECC datapath
    emit(csrrci(0, 0x300, 8))

    # Exercise cached L1D + L2 SECDED ECC encode/decode on 0x8000_4000 (verify zero spurious errors)
    for insn in li32(15, DRAM_BASE + 0x4000):
        emit(insn)
    for insn in li32(16, 0x1357_9BDF):
        emit(insn)
    emit(sd(16, 15, 0))
    emit(FENCE_RW)
    emit(ld(17, 15, 0))
    b_cond("bne", 16, 17, "bad_trap")

    # Signal TB to inject SBE via eccInject!
    emit(addi(14, 0, 2))
    emit(sd(14, 10, 0x00))
    emit(FENCE_RW)

    # Poll RERI valid_summary (0x010) until bit 1 is set (record 0 valid)
    label("wait_sbe")
    emit(ld(14, 12, 0x10))
    emit(addi(15, 0, 3))
    b_cond("bne", 14, 15, "wait_sbe")

    # Capture SBE status_0 (0x48), addr_0 (0x50), info_0 (0x58)
    emit(ld(14, 12, 0x48))
    emit(sd(14, 10, 0x30))
    emit(ld(14, 12, 0x50))
    emit(sd(14, 10, 0x38))
    emit(ld(14, 12, 0x58))
    emit(sd(14, 10, 0x40))

    # Invalidate RERI record 0: control_0 = (3 << 48) | 0x87 (srdp|sinv + default enables)
    emit(addi(14, 0, 3))
    emit(slli(14, 14, 48))
    emit(ori(14, 14, 0x87))
    emit(sd(14, 12, 0x40))
    emit(FENCE_RW)

    # Signal TB to inject DBE via eccInject!
    emit(addi(14, 0, 3))
    emit(sd(14, 10, 0x00))
    emit(FENCE_RW)

    # Poll RERI valid_summary until record 0 valid again
    label("wait_dbe")
    emit(ld(14, 12, 0x10))
    emit(addi(15, 0, 3))
    b_cond("bne", 14, 15, "wait_dbe")

    # Capture DBE status_0, addr_0, info_0
    emit(ld(14, 12, 0x48))
    emit(sd(14, 10, 0x48))
    emit(ld(14, 12, 0x50))
    emit(sd(14, 10, 0x50))
    emit(ld(14, 12, 0x58))
    emit(sd(14, 10, 0x58))

    # Invalidate record 0 and read back valid_summary (expect 1)
    emit(addi(14, 0, 3))
    emit(slli(14, 14, 48))
    emit(ori(14, 14, 0x87))
    emit(sd(14, 12, 0x40))
    emit(FENCE_RW)
    emit(ld(14, 12, 0x10))
    emit(sd(14, 10, 0x60))

    # Write DONE magic 0x600DCAFE to mailbox 0x8000_2000
    for insn in li32(14, 0x600D_CAFE):
        emit(insn)
    emit(sd(14, 10, 0x00))
    emit(FENCE_RW)

    label("done_loop")
    j_to("done_loop")

    # Pad to 0x400 for trap handler
    assert len(code) * 4 <= 0x400, f"Main code exceeded 0x400 bytes ({len(code) * 4})"
    while len(code) * 4 < 0x400:
        emit(addi(0, 0, 0))

    # Trap handler at 0x8000_0400: claim PLIC ctx0, record ID, complete ID, MRET
    emit(csrrs(28, 0x342, 0))  # mcause
    # Check mcause == 0x8000_0000_0000_000b
    emit(addi(29, 0, 1))
    emit(slli(29, 29, 63))
    emit(ori(29, 29, 11))
    b_cond("bne", 28, 29, "bad_trap")

    emit(lw(28, 13, 4))        # claim from 0x0C20_0004
    emit(ld(29, 10, 0x10))     # count
    emit(slli(30, 29, 3))      # count * 8
    emit(add(30, 10, 30))      # MBOX + count*8
    emit(sd(28, 30, 0x18))     # store claimed ID at MBOX + 0x18 + count*8
    emit(addi(29, 29, 1))
    emit(sd(29, 10, 0x10))     # count++
    emit(sw(28, 13, 4))        # complete claimed ID
    emit(FENCE_RW)
    emit(MRET)

    label("bad_trap")
    for insn in li32(28, 0xDEAD_BAD0):
        emit(insn)
    emit(sd(28, 10, 0x00))
    label("bad_loop")
    j_to("bad_loop")

    # Resolve branch/jump fixups
    for idx, kind, target, rs1, rs2 in fixups:
        off = labels[target] - idx * 4
        if kind == "bne":
            code[idx] = bne(rs1, rs2, off)
        elif kind == "beq":
            code[idx] = beq(rs1, rs2, off)
        elif kind == "jal":
            code[idx] = jal(0, off)
        else:
            raise ValueError(kind)

    return b"".join(struct.pack("<I", w) for w in code)


CLUSTER_CPP = r"""
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <fstream>
#include <vector>
#include "VDitDahA3Cluster.h"
#include "verilated.h"

static constexpr uint64_t DRAM_BASE = 0x80000000ULL;
static constexpr size_t   DRAM_SIZE = 0x00040000ULL;

static uint64_t read_u64(const std::vector<uint8_t> &m, uint64_t addr) {
  uint64_t off = addr - DRAM_BASE;
  uint64_t v = 0;
  std::memcpy(&v, &m[off], 8);
  return v;
}

int main(int argc, char **argv) {
  Verilated::commandArgs(argc, argv);
  if (argc < 2) { std::fprintf(stderr, "Usage: %s <fw.bin>\n", argv[0]); return 2; }
  std::vector<uint8_t> dram(DRAM_SIZE, 0);
  std::ifstream ifs(argv[1], std::ios::binary);
  if (!ifs) { std::fprintf(stderr, "Cannot open %s\n", argv[1]); return 2; }
  ifs.read(reinterpret_cast<char *>(dram.data()), dram.size());

  VDitDahA3Cluster dut;
  dut.reset = 1;
  dut.irqExternalM = 0;
  dut.irqExternalS = 0;
  dut.plicSourceIrq = 0;
  dut.plicEdgeTriggered = 0;
  dut.eccInject_valid = 0;
  dut.eccInject_data = 0;
  dut.eccInject_flipMask[0] = 0; dut.eccInject_flipMask[1] = 0; dut.eccInject_flipMask[2] = 0;
  dut.eccInject_addr = 0;
  dut.eccInject_sourceId = 0;
  dut.axi_aw_ready = 0;
  dut.axi_w_ready = 0;
  dut.axi_b_valid = 0;
  dut.axi_ar_ready = 0;
  dut.axi_r_valid = 0;

  // Simple single-outstanding AXI4 DRAM responder
  bool rd_act = false;
  uint64_t rd_addr = 0;
  uint8_t rd_id = 0, rd_rem = 0;
  bool wr_act = false, b_pend = false;
  uint64_t wr_addr = 0;
  uint8_t wr_id = 0;

  auto step = [&]() {
    dut.axi_ar_ready = !rd_act;
    dut.axi_aw_ready = !wr_act && !b_pend;
    dut.axi_w_ready  = wr_act && !b_pend;
    dut.axi_b_valid  = b_pend;
    dut.axi_b_bits_id = wr_id;
    dut.axi_b_bits_resp = 0;

    dut.axi_r_valid = rd_act;
    if (rd_act) {
      dut.axi_r_bits_id = rd_id;
      dut.axi_r_bits_resp = 0;
      dut.axi_r_bits_last = (rd_rem == 0) ? 1 : 0;
      uint64_t off = (rd_addr - DRAM_BASE) & ~0xFULL;
      for (int i = 0; i < 4; i++) {
        uint32_t w = 0;
        if (rd_addr >= DRAM_BASE && off + i * 4 + 4 <= DRAM_SIZE) {
          std::memcpy(&w, &dram[off + i * 4], 4);
        }
        dut.axi_r_bits_data[i] = w;
      }
    }

    dut.clock = 0;
    dut.eval();
    bool ar_fire = dut.axi_ar_valid && dut.axi_ar_ready;
    bool r_fire  = dut.axi_r_valid  && dut.axi_r_ready;
    bool aw_fire = dut.axi_aw_valid && dut.axi_aw_ready;
    bool w_fire  = dut.axi_w_valid  && dut.axi_w_ready;
    bool b_fire  = dut.axi_b_valid  && dut.axi_b_ready;

    uint64_t ar_a = dut.axi_ar_bits_addr;
    uint8_t ar_i = dut.axi_ar_bits_id, ar_l = dut.axi_ar_bits_len;
    uint64_t aw_a = dut.axi_aw_bits_addr;
    uint8_t aw_i = dut.axi_aw_bits_id;
    uint32_t wd[4] = {dut.axi_w_bits_data[0], dut.axi_w_bits_data[1], dut.axi_w_bits_data[2], dut.axi_w_bits_data[3]};
    uint16_t ws = dut.axi_w_bits_strb;
    bool wl = dut.axi_w_bits_last != 0;

    dut.clock = 1;
    dut.eval();

    if (ar_fire) { rd_act = true; rd_addr = ar_a; rd_id = ar_i; rd_rem = ar_l; }
    else if (r_fire) {
      if (rd_rem == 0) rd_act = false;
      else { rd_rem--; rd_addr += 16; }
    }
    if (b_fire) b_pend = false;
    if (aw_fire) { wr_act = true; wr_addr = aw_a; wr_id = aw_i; }
    if (w_fire) {
      uint64_t base = (wr_addr - DRAM_BASE) & ~0xFULL;
      if (wr_addr >= DRAM_BASE && base + 16 <= DRAM_SIZE) {
        for (int byte = 0; byte < 16; byte++) {
          if ((ws >> byte) & 1) {
            dram[base + byte] = uint8_t((wd[byte / 4] >> ((byte % 4) * 8)) & 0xFF);
          }
        }
      }
      if (wl) { wr_act = false; b_pend = true; }
      else wr_addr += 16;
    }
  };

  for (int i = 0; i < 8; i++) step();
  dut.reset = 0;

  bool plic_pulsed = false;
  bool sbe_injected = false;
  bool sbe_corr_ok = false;
  bool dbe_injected = false;
  bool dbe_fatal_seen = false;
  uint64_t cyc = 0;
  const uint64_t MAX_CYC = 60000;

  for (; cyc < MAX_CYC; cyc++) {
    uint64_t phase = read_u64(dram, 0x80002000ULL);
    if (phase == 1ULL && !plic_pulsed) {
      // Assert edge-triggered PLIC sources 1, 2, 3 simultaneously!
      dut.plicEdgeTriggered = 0x7;
      dut.plicSourceIrq = 0x7;
      plic_pulsed = true;
    } else if (plic_pulsed) {
      dut.plicSourceIrq = 0;
    }
    if (phase == 2ULL && !sbe_injected) {
      dut.eccInject_valid = 1;
      dut.eccInject_data = 0xCAFEBABE12345678ULL;
      dut.eccInject_flipMask[0] = (1u << 17);
      dut.eccInject_flipMask[1] = 0;
      dut.eccInject_flipMask[2] = 0;
      dut.eccInject_addr = 0x80009900ULL;
      dut.eccInject_sourceId = 1;
      step();
      sbe_corr_ok = (dut.eccCorrected == 0xCAFEBABE12345678ULL);
      dut.eccInject_valid = 0;
      sbe_injected = true;
      continue;
    }
    if (phase == 3ULL && !dbe_injected) {
      dut.eccInject_valid = 1;
      dut.eccInject_data = 0xDEADBEEF01234567ULL;
      dut.eccInject_flipMask[0] = (1u << 5);
      dut.eccInject_flipMask[1] = (1u << 9); // bit 41
      dut.eccInject_flipMask[2] = 0;
      dut.eccInject_addr = 0x8000AA00ULL;
      dut.eccInject_sourceId = 2;
      step();
      dut.eccInject_valid = 0;
      step();
      dbe_fatal_seen = (dut.reriUeFatal != 0);
      dbe_injected = true;
      continue;
    }
    step();
    if (phase == 0x600DCAFEULL) break;
    if (phase == 0xDEADBAD0ULL) {
      std::fprintf(stderr, "FAIL Cluster: unexpected trap at cyc=%llu\n", (unsigned long long)cyc);
      return 1;
    }
  }

  uint64_t final_phase = read_u64(dram, 0x80002000ULL);
  if (final_phase != 0x600DCAFEULL) {
    std::fprintf(stderr, "TIMEOUT Cluster: phase=0x%llx claims=%llu cyc=%llu\n",
                 (unsigned long long)final_phase,
                 (unsigned long long)read_u64(dram, 0x80002010ULL),
                 (unsigned long long)cyc);
    return 1;
  }

  uint64_t c0 = read_u64(dram, 0x80002018ULL);
  uint64_t c1 = read_u64(dram, 0x80002020ULL);
  uint64_t c2 = read_u64(dram, 0x80002028ULL);
  uint64_t sbe_st = read_u64(dram, 0x80002030ULL);
  uint64_t sbe_ad = read_u64(dram, 0x80002038ULL);
  uint64_t sbe_in = read_u64(dram, 0x80002040ULL);
  uint64_t dbe_st = read_u64(dram, 0x80002048ULL);
  uint64_t dbe_ad = read_u64(dram, 0x80002050ULL);
  uint64_t dbe_in = read_u64(dram, 0x80002058ULL);
  uint64_t fin_sum = read_u64(dram, 0x80002060ULL);

  bool ok = (c0 == 2 && c1 == 1 && c2 == 3) &&
            sbe_corr_ok &&
            ((sbe_st & 0xF) == 0x3) && (sbe_ad == 0x80009900ULL) && ((sbe_in & 0xFF) != 0) &&
            dbe_fatal_seen &&
            ((dbe_st & 0xF) == 0x9) && (dbe_ad == 0x8000AA00ULL) && ((dbe_in & 0xFF) != 0) &&
            (fin_sum == 1ULL) && (dut.reriUeFatal == 0);
  if (!ok) {
    std::fprintf(stderr,
      "FAIL Cluster: claims=[%llu,%llu,%llu] sbe_corr=%d sbe=(0x%llx,0x%llx,0x%llx) "
      "dbe_fatal=%d dbe=(0x%llx,0x%llx,0x%llx) fin_sum=%llu ue_now=%u\n",
      (unsigned long long)c0, (unsigned long long)c1, (unsigned long long)c2, int(sbe_corr_ok),
      (unsigned long long)sbe_st, (unsigned long long)sbe_ad, (unsigned long long)sbe_in,
      int(dbe_fatal_seen), (unsigned long long)dbe_st, (unsigned long long)dbe_ad,
      (unsigned long long)dbe_in, (unsigned long long)fin_sum, unsigned(dut.reriUeFatal));
    return 1;
  }
  std::printf("PASS_CLUSTER_E2E cycles=%llu claims=[%llu,%llu,%llu] sbe_syn=0x%02llx dbe_syn=0x%02llx\n",
              (unsigned long long)cyc, (unsigned long long)c0, (unsigned long long)c1, (unsigned long long)c2,
              (unsigned long long)(sbe_in & 0xFF), (unsigned long long)(dbe_in & 0xFF));
  return 0;
}
"""


def run_verilator(
    work: Path,
    top: str,
    filelist: Path,
    cpp_src: Path,
    extra_sv: list[Path] | None = None,
    opt_flag: str = "-O2",
) -> Path:
    exe = work / f"V{top}"
    cmd = [
        "verilator",
        "--cc",
        "--exe",
        "--build",
        "-j", "4",
        opt_flag,
        "-Wno-DECLFILENAME",
        "-Wno-UNUSED",
        "-Wno-PINCONNECTEMPTY",
        "-Wno-WIDTHEXPAND",
        "-Wno-WIDTHTRUNC",
        "--top-module", top,
        "--Mdir", str(work / f"obj_{top}"),
        "-o", str(exe),
        "-f", str(filelist),
    ]
    if opt_flag == "-O0":
        cmd.extend(["-CFLAGS", "-O0"])
    if extra_sv:
        cmd.extend(str(p) for p in extra_sv)
    cmd.append(str(cpp_src))
    subprocess.run(cmd, cwd=filelist.parent, check=True)
    return exe


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, default=REPO_ROOT / "result" / "verify-plic-ecc-reri")
    args = parser.parse_args()

    t_all = time.monotonic()
    receipts: dict[str, dict] = {}
    with tempfile.TemporaryDirectory(prefix="ditdah-a3-plic-ecc-") as tmp:
        work = Path(tmp)

        # Suite 1: PLIC 1.0 unit (2 harts, 16 sources, 3-bit priority)
        t0 = time.monotonic()
        plic_cfg = work / "plic_cfg.json"
        plic_cfg.write_text(json.dumps({
            "hartCount": 2,
            "enablePlic": True,
            "plicSources": 16,
            "plicPriorityBits": 3,
        }, indent=2) + "\n", encoding="utf-8")
        plic_rtl = work / "rtl_plic"
        subprocess.run(
            ["build-ditdah-a3", "--top", "DitDahA3Plic", "--config", str(plic_cfg), "--no-trace", "--no-formal-layers", "--output", str(plic_rtl)],
            cwd=REPO_ROOT, check=True,
        )
        plic_cpp = work / "tb_plic.cpp"
        plic_cpp.write_text(PLIC_CPP, encoding="utf-8")
        plic_exe = run_verilator(work, "DitDahA3Plic", plic_rtl / "filelist.f", plic_cpp)
        out1 = subprocess.check_output([str(plic_exe)], text=True).strip()
        print(out1)
        receipts["plic_unit"] = {"status": "PASS", "output": out1, "elapsed_s": round(time.monotonic() - t0, 2)}

        # Suite 2: SECDED ECC + RERI 1.0 unit
        t0 = time.monotonic()
        ras_cfg = work / "ras_cfg.json"
        ras_cfg.write_text(json.dumps({
            "hartCount": 1,
            "enableEcc": True,
            "reriRecords": 4,
        }, indent=2) + "\n", encoding="utf-8")
        ecc_rtl = work / "rtl_ecc"
        reri_rtl = work / "rtl_reri"
        subprocess.run(
            ["build-ditdah-a3", "--top", "DitDahA3Ecc", "--config", str(ras_cfg), "--no-trace", "--no-formal-layers", "--output", str(ecc_rtl)],
            cwd=REPO_ROOT, check=True,
        )
        subprocess.run(
            ["build-ditdah-a3", "--top", "DitDahA3Reri", "--config", str(ras_cfg), "--no-trace", "--no-formal-layers", "--output", str(reri_rtl)],
            cwd=REPO_ROOT, check=True,
        )
        # Build combined Verilator binary linking both VDitDahA3Ecc and VDitDahA3Reri
        subprocess.run(
            ["verilator", "--cc", "-j", "4", "-O2", "-Wno-UNUSED", "--top-module", "DitDahA3Ecc",
             "--Mdir", str(work / "obj_ecc"), "-f", str(ecc_rtl / "filelist.f")],
            cwd=ecc_rtl, check=True,
        )
        subprocess.run(["make", "-C", str(work / "obj_ecc"), "-f", "VDitDahA3Ecc.mk", "-j", "4"], check=True)
        er_cpp = work / "tb_ecc_reri.cpp"
        er_cpp.write_text(ECC_RERI_CPP, encoding="utf-8")
        er_exe = work / "tb_ecc_reri"
        subprocess.run(
            ["verilator", "--cc", "--exe", "--build", "-j", "4", "-O2", "-Wno-UNUSED",
             "--top-module", "DitDahA3Reri", "--Mdir", str(work / "obj_reri"),
             "-CFLAGS", f"-I{work / 'obj_ecc'}",
             "-LDFLAGS", f"{work / 'obj_ecc' / 'VDitDahA3Ecc__ALL.a'}",
             "-o", str(er_exe), "-f", str(reri_rtl / "filelist.f"), str(er_cpp)],
            cwd=reri_rtl, check=True,
        )
        out2 = subprocess.check_output([str(er_exe)], text=True).strip()
        print(out2)
        receipts["ecc_reri_unit"] = {"status": "PASS", "output": out2, "elapsed_s": round(time.monotonic() - t0, 2)}

        # Suite 3: End-to-End DitDahA3Cluster (1 hart, PLIC + L1/L2 ECC + RERI)
        t0 = time.monotonic()
        cl_cfg = work / "cluster_cfg.json"
        cl_cfg.write_text(json.dumps({
            "resetVector": str(DRAM_BASE),
            "hartCount": 1,
            "robEntries": 16,
            "intPrfEntries": 64,
            "fpPrfEntries": 64,
            "intIqEntries": 8,
            "fpIqEntries": 4,
            "branchCheckpoints": 4,
            "btbEntries": 8,
            "tageEntries": 8,
            "rasEntries": 4,
            "ftqEntries": 8,
            "lqEntries": 8,
            "sqEntries": 8,
            "l1DMshrEntries": 2,
            "l1ITlbEntries": 4,
            "l1DTlbEntries": 4,
            "l2TlbEntries": 16,
            "pmpEntries": 4,
            "enableF": False,
            "enableD": False,
            "enableZfa": False,
            "enableZfhmin": False,
            "enableVector": False,
            "enableZvfhmin": False,
            "enableZvfh": False,
            "enableZvfbfmin": False,
            "enableZvfbfwma": False,
            "enableZvbb": False,
            "enableZvkt": False,
            "l1IBytes": 4096,
            "l1DBytes": 4096,
            "enableL1DPrefetch": False,
            "l2CacheBytes": 8192,
            "chiInterconnect": True,
            "enablePlic": True,
            "plicSources": 8,
            "plicPriorityBits": 3,
            "enableEcc": True,
            "reriRecords": 2,
            "memoryRegions": [
                {"base": str(0x0200_0000), "size": str(0x0002_0000), "readable": True, "writable": True, "executable": False, "device": True, "atomic": False, "dataCacheable": False},
                {"base": str(0x0C00_0000), "size": str(0x0400_0000), "readable": True, "writable": True, "executable": False, "device": True, "atomic": False, "dataCacheable": False},
                {"base": str(DRAM_BASE), "size": str(0x0000_2000), "readable": True, "writable": True, "executable": True, "device": False, "atomic": True, "dataCacheable": True},
                {"base": str(DRAM_BASE + 0x2000), "size": str(0x0000_2000), "readable": True, "writable": True, "executable": False, "device": True, "atomic": False, "dataCacheable": False},
                {"base": str(DRAM_BASE + 0x4000), "size": str(DRAM_SIZE - 0x4000), "readable": True, "writable": True, "executable": False, "device": False, "atomic": True, "dataCacheable": True},
            ],
        }, indent=2) + "\n", encoding="utf-8")
        cl_rtl = work / "rtl_cluster"
        subprocess.run(
            ["build-ditdah-a3", "--top", "DitDahA3Cluster", "--config", str(cl_cfg), "--no-trace", "--no-formal-layers", "--output", str(cl_rtl)],
            cwd=REPO_ROOT, check=True,
        )
        fw_path = work / "fw.bin"
        fw_path.write_bytes(build_cluster_firmware())
        cl_cpp = work / "tb_cluster.cpp"
        cl_cpp.write_text(CLUSTER_CPP, encoding="utf-8")
        cl_exe = run_verilator(work, "DitDahA3Cluster", cl_rtl / "filelist.f", cl_cpp, opt_flag="-O0")
        out3 = subprocess.check_output([str(cl_exe), str(fw_path)], text=True).strip()
        print(out3)
        receipts["cluster_e2e"] = {"status": "PASS", "output": out3, "elapsed_s": round(time.monotonic() - t0, 2)}

        # Suite 4: L1D & L2 partial store-hit DBE suppression + SBE read/snoop correction
        t0 = time.monotonic()
        cache_cfg = work / "cache_ecc_cfg.json"
        cache_cfg.write_text(json.dumps({
            "hartCount": 1,
            "l1DBytes": 4096,
            "enableL1DPrefetch": False,
            "l2CacheBytes": 8192,
            "chiInterconnect": False,
            "enableEcc": True,
            "memoryRegions": [
                {"base": "0", "size": str(0x10000), "readable": True, "writable": True, "executable": True, "device": False, "atomic": True, "dataCacheable": True},
            ],
        }, indent=2) + "\n", encoding="utf-8")
        l1d_rtl = work / "rtl_l1d_ecc"
        l2_rtl = work / "rtl_l2_ecc"
        subprocess.run(
            ["build-ditdah-a3", "--top", "DitDahA3DCache", "--config", str(cache_cfg), "--no-trace", "--no-formal-layers", "--output", str(l1d_rtl)],
            cwd=REPO_ROOT, check=True,
        )
        subprocess.run(
            ["build-ditdah-a3", "--top", "DitDahA3L2Cache", "--config", str(cache_cfg), "--no-trace", "--no-formal-layers", "--output", str(l2_rtl)],
            cwd=REPO_ROOT, check=True,
        )
        def find_mem_path(rtl_dir: Path, top_sv: str, hint: str) -> str:
            text = (rtl_dir / top_sv).read_text(encoding="utf-8")
            m = re.search(rf"\b(\w+)\s+({hint}\w*)\s*\(", text) or re.search(rf"\b({hint}\w*)\s+(\w+)\s*\(", text)
            assert m, f"Failed to locate {hint} in {top_sv}"
            mod_name, inst_name = m.group(1), m.group(2)
            mod_file = rtl_dir / f"{mod_name}.sv"
            if mod_file.is_file():
                mod_txt = mod_file.read_text(encoding="utf-8")
                if re.search(r"\bMemory\s*\[", mod_txt):
                    return f"{inst_name}.Memory"
                sub = re.search(r"\b(\w+_ext|\w+_\d+x\d+)\s+(\w+)\s*\(", mod_txt)
                if sub:
                    return f"{inst_name}.{sub.group(2)}.Memory"
            return f"{inst_name}.Memory"

        l1d_mem_path = find_mem_path(l1d_rtl, "DitDahA3DCache.sv", "l1dData_w0_b0")
        l2_mem_path = find_mem_path(l2_rtl, "DitDahA3L2Cache.sv", "l2Data_w0")

        l1d_wrap = work / "L1dEccTb.sv"
        l1d_wrap.write_text(
            f"""// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
module L1dEccTb(
  input  logic         clock,
  input  logic         reset,
  input  logic         req_valid,
  output logic         req_ready,
  input  logic         req_isWrite,
  input  logic [47:0]  req_addr,
  input  logic [7:0]   req_wmask,
  input  logic [63:0]  req_wdata,
  output logic         resp_valid,
  output logic [63:0]  resp_rdata,
  output logic         resp_busError,
  input  logic         backInv_valid,
  output logic         backInv_ready,
  input  logic [47:0]  backInv_addr,
  input  logic         backInv_inv,
  output logic         backInvResp_valid,
  output logic         backInvResp_dirty,
  output logic [127:0] backInvResp_data0,
  output logic         ecc_valid,
  output logic         ecc_uncorrected,
  input  logic         flip_en,
  input  logic [127:0] flip_mask
);
  wire        ar_valid, r_ready, aw_valid, w_valid, b_ready;
  wire [47:0] ar_addr, aw_addr;
  wire [1:0]  ar_id, aw_id;
  wire [7:0]  ar_len, aw_len;
  wire [2:0]  ar_size, aw_size;
  wire [1:0]  ar_burst, aw_burst;
  wire [127:0] w_data;
  wire [15:0]  w_strb;
  wire         w_last;

  reg        r_act = 1'b0;
  reg [1:0]  r_id_q = 2'd0;
  reg [7:0]  r_rem = 8'd0;
  reg [1:0]  r_beat = 2'd0;
  reg        b_v = 1'b0;
  reg [1:0]  b_id_q = 2'd0;

  wire [127:0] r_data_val = (r_beat == 2'd0) ? 128'h99AABBCC_DDEEFF00_11223344_55667788 :
                            (r_beat == 2'd1) ? 128'h12345678_9ABCDEF0_0FEDCBA9_87654321 :
                                               128'hA5A5A5A5_5A5A5A5A_F0F0F0F0_0F0F0F0F;

  always @(posedge clock) begin
    if (reset) begin
      r_act <= 1'b0; b_v <= 1'b0;
    end else begin
      if (ar_valid && !r_act) begin
        r_act <= 1'b1; r_id_q <= ar_id; r_rem <= ar_len; r_beat <= 2'd0;
      end else if (r_act && r_ready) begin
        if (r_rem == 8'd0) r_act <= 1'b0;
        else begin r_rem <= r_rem - 8'd1; r_beat <= r_beat + 2'd1; end
      end
      if (b_v && b_ready) b_v <= 1'b0;
      if (aw_valid) b_id_q <= aw_id;
      if (w_valid && w_last) b_v <= 1'b1;
      if (flip_en) u_dut.{l1d_mem_path}[0] <= u_dut.{l1d_mem_path}[0] ^ flip_mask;
    end
  end

  DitDahA3DCache u_dut (
    .clock(clock), .reset(reset),
    .req_ready(req_ready), .req_valid(req_valid),
    .req_bits_isWrite(req_isWrite), .req_bits_isSc(1'b0), .req_bits_uncached(1'b0),
    .req_bits_addr(req_addr), .req_bits_size(2'd3), .req_bits_wmask(req_wmask),
    .req_bits_wdata(req_wdata), .req_bits_reqId(7'd1),
    .resp_ready(1'b1), .resp_valid(resp_valid), .resp_bits_isWrite(), .resp_bits_reqId(),
    .resp_bits_rdata(resp_rdata), .resp_bits_busError(resp_busError), .resp_bits_scFailed(),
    .req1_ready(), .req1_valid(1'b0), .req1_bits_addr(48'd0), .req1_bits_reqId(7'd0),
    .resp1_ready(1'b1), .resp1_valid(), .resp1_bits_reqId(), .resp1_bits_rdata(), .resp1_bits_miss(),
    .specLd0_valid(1'b0), .specLd0_vaddrLow(14'd0),
    .specLd1_valid(1'b0), .specLd1_vaddrLow(14'd0),
    .specChk0_valid(1'b0), .specChk0_paddr(48'd0),
    .specChk1_valid(1'b0), .specChk1_paddr(48'd0),
    .specResp0_hit(), .specResp0_rdata(), .specResp1_hit(), .specResp1_rdata(),
    .flushReq(1'b0), .flushDone(), .busy(),
    .axi_ar_ready(!r_act), .axi_ar_valid(ar_valid),
    .axi_ar_bits_addr(ar_addr), .axi_ar_bits_id(ar_id), .axi_ar_bits_len(ar_len),
    .axi_ar_bits_size(ar_size), .axi_ar_bits_burst(ar_burst),
    .axi_r_ready(r_ready), .axi_r_valid(r_act),
    .axi_r_bits_data(r_data_val), .axi_r_bits_id(r_id_q), .axi_r_bits_resp(2'd0), .axi_r_bits_last(r_rem == 8'd0),
    .axi_aw_ready(1'b1), .axi_aw_valid(aw_valid),
    .axi_aw_bits_addr(aw_addr), .axi_aw_bits_id(aw_id), .axi_aw_bits_len(aw_len),
    .axi_aw_bits_size(aw_size), .axi_aw_bits_burst(aw_burst),
    .axi_w_ready(1'b1), .axi_w_valid(w_valid),
    .axi_w_bits_data(w_data), .axi_w_bits_strb(w_strb), .axi_w_bits_last(w_last),
    .axi_b_ready(b_ready), .axi_b_valid(b_v), .axi_b_bits_id(b_id_q), .axi_b_bits_resp(2'd0),
    .backInvReq_ready(backInv_ready), .backInvReq_valid(backInv_valid),
    .backInvReq_bits_addr(backInv_addr), .backInvReq_bits_invalidate(backInv_inv),
    .backInvResp_ready(1'b1), .backInvResp_valid(backInvResp_valid),
    .backInvResp_bits_dirty(backInvResp_dirty),
    .backInvResp_bits_data_0(backInvResp_data0), .backInvResp_bits_data_1(),
    .backInvResp_bits_data_2(), .backInvResp_bits_data_3(),
    .amoLock(1'b0), .snoopInvValid(), .snoopInvAddr(),
    .eccEvent_valid(ecc_valid), .eccEvent_uncorrected(ecc_uncorrected),
    .eccEvent_addrValid(), .eccEvent_addr(), .eccEvent_syndrome(),
    .eccEvent_errorCode(), .eccEvent_sourceId()
  );
endmodule
""",
            encoding="utf-8",
        )
        l1d_cpp = work / "tb_l1d_ecc.cpp"
        l1d_cpp.write_text(
            r"""
#include <cstdint>
#include <cstdio>
#include "VL1dEccTb.h"
#include "verilated.h"
#define CHECK(c, m) do { if (!(c)) { std::fprintf(stderr, "FAIL L1D_ECC: %s\n", m); return 1; } } while (0)
int main(int argc, char **argv) {
  Verilated::commandArgs(argc, argv);
  VL1dEccTb d;
  auto tick = [&]() { d.clock = 0; d.eval(); d.clock = 1; d.eval(); };
  d.reset = 1; d.req_valid = 0; d.backInv_valid = 0; d.flip_en = 0;
  for (int i = 0; i < 4; i++) d.flip_mask[i] = 0;
  for (int i = 0; i < 4; i++) tick();
  d.reset = 0; tick();

  auto issue_req = [&](bool wr, uint64_t addr, uint8_t mask, uint64_t wdata,
                       uint64_t &rdata, bool &berr, bool &ev_v, bool &ev_ue) {
    ev_v = false; ev_ue = false;
    d.req_valid = 1; d.req_isWrite = wr; d.req_addr = addr; d.req_wmask = mask; d.req_wdata = wdata;
    for (int t = 0; t < 64; t++) {
      d.eval();
      if (d.ecc_valid) { ev_v = true; if (d.ecc_uncorrected) ev_ue = true; }
      if (d.req_ready) { tick(); break; }
      tick();
    }
    d.req_valid = 0;
    for (int t = 0; t < 128; t++) {
      d.eval();
      if (d.ecc_valid) { ev_v = true; if (d.ecc_uncorrected) ev_ue = true; }
      if (d.resp_valid) { rdata = d.resp_rdata; berr = d.resp_busError != 0; tick(); return; }
      tick();
    }
    rdata = 0; berr = true;
  };

  uint64_t rd = 0; bool berr = false, ev_v = false, ev_ue = false;
  // 1. Cold read miss fills set 0 way 0
  issue_req(false, 0x0000, 0, 0, rd, berr, ev_v, ev_ue);
  CHECK(!berr && rd == 0x1122334455667788ULL && !ev_v, "cold fill clean");

  // 2. Flip 1 bit in beat 0 lo64 (bit 5) -> SBE read hit corrects transparently & reports CE
  d.flip_en = 1; d.flip_mask[0] = (1u << 5); tick(); d.flip_en = 0; d.flip_mask[0] = 0; tick();
  issue_req(false, 0x0000, 0, 0, rd, berr, ev_v, ev_ue);
  CHECK(!berr && rd == 0x1122334455667788ULL && ev_v && !ev_ue, "L1D SBE read corrected");

  // 3. Mark line dirty by writing beat 1 (0x0010), then backInv snoop -> beat 0 SBE corrected on snoop!
  issue_req(true, 0x0010, 0xFF, 0xCAFE0000BEEF0001ULL, rd, berr, ev_v, ev_ue);
  CHECK(!berr && !ev_v, "clean store to beat 1");
  d.backInv_valid = 1; d.backInv_addr = 0x0000; d.backInv_inv = 0;
  bool snp_ev = false, snp_ue = false, snp_dirty = false;
  uint64_t snp_lo = 0, snp_hi = 0;
  for (int t = 0; t < 64; t++) { d.eval(); if (d.backInv_ready) { tick(); break; } tick(); }
  d.backInv_valid = 0;
  for (int t = 0; t < 64; t++) {
    d.eval();
    if (d.ecc_valid) { snp_ev = true; if (d.ecc_uncorrected) snp_ue = true; }
    if (d.backInvResp_valid) {
      snp_dirty = d.backInvResp_dirty != 0;
      snp_lo = (uint64_t(d.backInvResp_data0[1]) << 32) | uint64_t(d.backInvResp_data0[0]);
      snp_hi = (uint64_t(d.backInvResp_data0[3]) << 32) | uint64_t(d.backInvResp_data0[2]);
      tick(); break;
    }
    tick();
  }
  CHECK(snp_dirty && snp_lo == 0x1122334455667788ULL && snp_hi == 0x99AABBCCDDEEFF00ULL && snp_ev && !snp_ue,
        "L1D dirty snoop corrects SBE and reports CE");

  // 4. Flip 2 bits in beat 0 hi64 (bits 67 and 73), then partial store-hit to lo64 (0x0000)!
  d.flip_en = 1; d.flip_mask[2] = (1u << 3) | (1u << 9); tick(); d.flip_en = 0; d.flip_mask[2] = 0; tick();
  issue_req(true, 0x0000, 0x0F, 0xAAAABBBBULL, rd, berr, ev_v, ev_ue);
  CHECK(berr && ev_v && ev_ue, "L1D partial store-hit with hi64 DBE aborts with busError + UE");
  // Confirm SRAM was NOT overwritten with fresh valid ECC: subsequent read of hi64 STILL sees DBE!
  issue_req(false, 0x0008, 0, 0, rd, berr, ev_v, ev_ue);
  CHECK(berr && ev_v && ev_ue, "L1D hi64 DBE preserved (no silent re-encode)");

  std::printf("PASS_L1D_ECC_DBE_STORE\n");
  return 0;
}
""",
            encoding="utf-8",
        )
        l1d_exe = run_verilator(work, "L1dEccTb", l1d_rtl / "filelist.f", l1d_cpp, extra_sv=[l1d_wrap])
        out4a = subprocess.check_output([str(l1d_exe)], text=True).strip()
        print(out4a)

        l2_wrap = work / "L2EccTb.sv"
        l2_wrap.write_text(
            f"""// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
module L2EccTb(
  input  logic         clock,
  input  logic         reset,
  input  logic         up_ar_valid,
  output logic         up_ar_ready,
  input  logic [47:0]  up_ar_addr,
  input  logic [7:0]   up_ar_len,
  output logic         up_r_valid,
  output logic [127:0] up_r_data,
  output logic [1:0]   up_r_resp,
  output logic         up_r_last,
  input  logic         up_aw_valid,
  output logic         up_aw_ready,
  input  logic [47:0]  up_aw_addr,
  input  logic [7:0]   up_aw_len,
  input  logic         up_w_valid,
  output logic         up_w_ready,
  input  logic [127:0] up_w_data,
  input  logic [15:0]  up_w_strb,
  input  logic         up_w_last,
  output logic         up_b_valid,
  output logic [1:0]   up_b_resp,
  output logic         ecc_valid,
  output logic         ecc_uncorrected,
  input  logic         flip_en,
  input  logic [127:0] flip_mask_b0
);
  wire        dn_ar_valid, dn_r_ready, dn_aw_valid, dn_w_valid, dn_b_ready;
  wire [1:0]  dn_ar_id, dn_aw_id;
  wire [7:0]  dn_ar_len;
  wire        dn_w_last;
  wire        bi_valid;
  reg         bi_resp_v = 1'b0;
  reg         dn_r_act = 1'b0;
  reg [1:0]   dn_r_id = 2'd0;
  reg [7:0]   dn_r_rem = 8'd0;
  reg [1:0]   dn_r_beat = 2'd0;
  reg         dn_b_v = 1'b0;
  reg [1:0]   dn_b_id = 2'd0;

  wire [127:0] dn_r_data = (dn_r_beat == 2'd0) ? 128'h99AABBCC_DDEEFF00_11223344_55667788 :
                                                 128'hA5A5A5A5_5A5A5A5A_F0F0F0F0_0F0F0F0F;

  always @(posedge clock) begin
    if (reset) begin
      dn_r_act <= 1'b0; dn_b_v <= 1'b0; bi_resp_v <= 1'b0;
    end else begin
      if (dn_ar_valid && !dn_r_act) begin
        dn_r_act <= 1'b1; dn_r_id <= dn_ar_id; dn_r_rem <= dn_ar_len; dn_r_beat <= 2'd0;
      end else if (dn_r_act && dn_r_ready) begin
        if (dn_r_rem == 8'd0) dn_r_act <= 1'b0;
        else begin dn_r_rem <= dn_r_rem - 8'd1; dn_r_beat <= dn_r_beat + 2'd1; end
      end
      if (dn_b_v && dn_b_ready) dn_b_v <= 1'b0;
      if (dn_aw_valid) dn_b_id <= dn_aw_id;
      if (dn_w_valid && dn_w_last) dn_b_v <= 1'b1;
      bi_resp_v <= bi_valid;
      if (flip_en) u_dut.{l2_mem_path}[0][127:0] <= u_dut.{l2_mem_path}[0][127:0] ^ flip_mask_b0;
    end
  end

  DitDahA3L2Cache u_dut (
    .clock(clock), .reset(reset),
    .upAxi_ar_ready(up_ar_ready), .upAxi_ar_valid(up_ar_valid),
    .upAxi_ar_bits_addr(up_ar_addr), .upAxi_ar_bits_id(2'd1), .upAxi_ar_bits_len(up_ar_len),
    .upAxi_ar_bits_size(3'd4), .upAxi_ar_bits_burst(2'd1),
    .upAxi_r_ready(1'b1), .upAxi_r_valid(up_r_valid),
    .upAxi_r_bits_data(up_r_data), .upAxi_r_bits_id(), .upAxi_r_bits_resp(up_r_resp), .upAxi_r_bits_last(up_r_last),
    .upAxi_aw_ready(up_aw_ready), .upAxi_aw_valid(up_aw_valid),
    .upAxi_aw_bits_addr(up_aw_addr), .upAxi_aw_bits_id(2'd2), .upAxi_aw_bits_len(up_aw_len),
    .upAxi_aw_bits_size(3'd4), .upAxi_aw_bits_burst(2'd1),
    .upAxi_w_ready(up_w_ready), .upAxi_w_valid(up_w_valid),
    .upAxi_w_bits_data(up_w_data), .upAxi_w_bits_strb(up_w_strb), .upAxi_w_bits_last(up_w_last),
    .upAxi_b_ready(1'b1), .upAxi_b_valid(up_b_valid), .upAxi_b_bits_id(), .upAxi_b_bits_resp(up_b_resp),
    .downAxi_ar_ready(!dn_r_act), .downAxi_ar_valid(dn_ar_valid),
    .downAxi_ar_bits_addr(), .downAxi_ar_bits_id(dn_ar_id), .downAxi_ar_bits_len(dn_ar_len),
    .downAxi_ar_bits_size(), .downAxi_ar_bits_burst(),
    .downAxi_r_ready(dn_r_ready), .downAxi_r_valid(dn_r_act),
    .downAxi_r_bits_data(dn_r_data), .downAxi_r_bits_id(dn_r_id), .downAxi_r_bits_resp(2'd0), .downAxi_r_bits_last(dn_r_rem == 8'd0),
    .downAxi_aw_ready(1'b1), .downAxi_aw_valid(dn_aw_valid),
    .downAxi_aw_bits_addr(), .downAxi_aw_bits_id(dn_aw_id), .downAxi_aw_bits_len(),
    .downAxi_aw_bits_size(), .downAxi_aw_bits_burst(),
    .downAxi_w_ready(1'b1), .downAxi_w_valid(dn_w_valid),
    .downAxi_w_bits_data(), .downAxi_w_bits_strb(), .downAxi_w_bits_last(dn_w_last),
    .downAxi_b_ready(dn_b_ready), .downAxi_b_valid(dn_b_v), .downAxi_b_bits_id(dn_b_id), .downAxi_b_bits_resp(2'd0),
    .snoopReq_ready(), .snoopReq_valid(1'b0), .snoopReq_bits_addr(48'd0), .snoopReq_bits_invalidate(1'b0),
    .snoopResp_ready(1'b1), .snoopResp_valid(), .snoopResp_bits_hit(), .snoopResp_bits_dirty(),
    .snoopResp_bits_data_0(), .snoopResp_bits_data_1(), .snoopResp_bits_data_2(), .snoopResp_bits_data_3(),
    .backInvReq_ready(1'b1), .backInvReq_valid(bi_valid), .backInvReq_bits_addr(), .backInvReq_bits_invalidate(),
    .backInvResp_ready(), .backInvResp_valid(bi_resp_v), .backInvResp_bits_dirty(1'b0),
    .backInvResp_bits_data_0(128'd0), .backInvResp_bits_data_1(128'd0),
    .backInvResp_bits_data_2(128'd0), .backInvResp_bits_data_3(128'd0),
    .flushReq(1'b0), .flushDone(), .busy(), .activeMshrs(),
    .eccEvent_valid(ecc_valid), .eccEvent_uncorrected(ecc_uncorrected),
    .eccEvent_addrValid(), .eccEvent_addr(), .eccEvent_syndrome(),
    .eccEvent_errorCode(), .eccEvent_sourceId()
  );
endmodule
""",
            encoding="utf-8",
        )
        l2_cpp = work / "tb_l2_ecc.cpp"
        l2_cpp.write_text(
            r"""
#include <cstdint>
#include <cstdio>
#include "VL2EccTb.h"
#include "verilated.h"
#define CHECK(c, m) do { if (!(c)) { std::fprintf(stderr, "FAIL L2_ECC: %s\n", m); return 1; } } while (0)
int main(int argc, char **argv) {
  Verilated::commandArgs(argc, argv);
  VL2EccTb d;
  auto tick = [&]() { d.clock = 0; d.eval(); d.clock = 1; d.eval(); };
  d.reset = 1; d.up_ar_valid = 0; d.up_aw_valid = 0; d.up_w_valid = 0; d.flip_en = 0;
  for (int i = 0; i < 4; i++) { d.flip_mask_b0[i] = 0; d.up_w_data[i] = 0; }
  for (int i = 0; i < 4; i++) tick();
  d.reset = 0; tick();

  auto do_read = [&](uint64_t addr, uint8_t len, uint64_t &lo, uint64_t &hi, uint8_t &resp, bool &ev_v, bool &ev_ue) {
    ev_v = false; ev_ue = false; resp = 0xFF; lo = 0; hi = 0;
    d.up_ar_valid = 1; d.up_ar_addr = addr; d.up_ar_len = len;
    for (int t = 0; t < 64; t++) { d.eval(); if (d.up_ar_ready) { tick(); break; } tick(); }
    d.up_ar_valid = 0;
    int beat = 0;
    for (int t = 0; t < 128; t++) {
      d.eval();
      if (d.ecc_valid) { ev_v = true; if (d.ecc_uncorrected) ev_ue = true; }
      if (d.up_r_valid) {
        if (beat == 0) {
          lo = (uint64_t(d.up_r_data[1]) << 32) | uint64_t(d.up_r_data[0]);
          hi = (uint64_t(d.up_r_data[3]) << 32) | uint64_t(d.up_r_data[2]);
          resp = d.up_r_resp;
        }
        bool last = d.up_r_last != 0;
        beat++; tick();
        if (last) break;
      } else tick();
    }
  };

  auto do_partial_write = [&](uint64_t addr, uint8_t &resp, bool &ev_v, bool &ev_ue) {
    ev_v = false; ev_ue = false; resp = 0xFF;
    d.up_aw_valid = 1; d.up_aw_addr = addr; d.up_aw_len = 3; // 4-beat cacheWrite with partial strobes (!whole)
    for (int t = 0; t < 64; t++) { d.eval(); if (d.up_aw_ready) { tick(); break; } tick(); }
    d.up_aw_valid = 0;
    for (int b = 0; b < 4; b++) {
      d.up_w_valid = 1;
      d.up_w_data[0] = (b == 0) ? 0xDEADBEEF : 0;
      d.up_w_strb = (b == 0) ? 0x000F : 0x0000;
      d.up_w_last = (b == 3) ? 1 : 0;
      for (int t = 0; t < 64; t++) { d.eval(); if (d.up_w_ready) { tick(); break; } tick(); }
    }
    d.up_w_valid = 0;
    for (int t = 0; t < 128; t++) {
      d.eval();
      if (d.ecc_valid) { ev_v = true; if (d.ecc_uncorrected) ev_ue = true; }
      if (d.up_b_valid) { resp = d.up_b_resp; tick(); break; }
      tick();
    }
  };

  uint64_t lo = 0, hi = 0; uint8_t resp = 0; bool ev_v = false, ev_ue = false;
  // 1. Fill line 0x0000 (4-beat line read)
  do_read(0x0000, 3, lo, hi, resp, ev_v, ev_ue);
  CHECK(resp == 0 && lo == 0x1122334455667788ULL && hi == 0x99AABBCCDDEEFF00ULL && !ev_v, "L2 cold fill clean");

  // 2. Flip 1 bit in beat 0 (bit 4) -> L2 SBE read hit corrects transparently & reports CE
  d.flip_en = 1; d.flip_mask_b0[0] = (1u << 4); tick(); d.flip_en = 0; d.flip_mask_b0[0] = 0; tick();
  do_read(0x0000, 0, lo, hi, resp, ev_v, ev_ue);
  CHECK(resp == 0 && lo == 0x1122334455667788ULL && ev_v && !ev_ue, "L2 SBE read hit corrected");

  // 3. Flip a 2nd bit in beat 0 lo64 (bit 19 -> total 2 bits flipped in lo64!) -> partial store-hit MUST SLVERR & NOT overwrite!
  d.flip_en = 1; d.flip_mask_b0[0] = (1u << 19); tick(); d.flip_en = 0; d.flip_mask_b0[0] = 0; tick();
  do_partial_write(0x0000, resp, ev_v, ev_ue);
  CHECK(resp == 2 && ev_v && ev_ue, "L2 partial store-hit DBE returns SLVERR + UE");
  // Confirm SRAM was NOT silently overwritten with fresh valid ECC: subsequent read STILL returns SLVERR!
  do_read(0x0000, 0, lo, hi, resp, ev_v, ev_ue);
  CHECK(resp == 2 && ev_v && ev_ue, "L2 DBE preserved (no silent re-encode)");

  std::printf("PASS_L2_ECC_DBE_STORE\n");
  return 0;
}
""",
            encoding="utf-8",
        )
        l2_exe = run_verilator(work, "L2EccTb", l2_rtl / "filelist.f", l2_cpp, extra_sv=[l2_wrap])
        out4b = subprocess.check_output([str(l2_exe)], text=True).strip()
        print(out4b)
        receipts["l1d_l2_ecc_dbe_store"] = {
            "status": "PASS",
            "output": f"{out4a}\n{out4b}",
            "elapsed_s": round(time.monotonic() - t0, 2),
        }

        # Suite 5: Multi-hart (2-hart, 4-record) RERI non-double-counting check
        t0 = time.monotonic()
        mh_cfg = work / "mh_reri_cfg.json"
        mh_cfg.write_text(json.dumps({
            "resetVector": str(DRAM_BASE),
            "hartCount": 2,
            "robEntries": 16,
            "intPrfEntries": 64,
            "fpPrfEntries": 64,
            "intIqEntries": 8,
            "fpIqEntries": 4,
            "branchCheckpoints": 4,
            "btbEntries": 8,
            "tageEntries": 8,
            "rasEntries": 4,
            "ftqEntries": 8,
            "lqEntries": 8,
            "sqEntries": 8,
            "l1DMshrEntries": 2,
            "l1ITlbEntries": 4,
            "l1DTlbEntries": 4,
            "l2TlbEntries": 16,
            "pmpEntries": 4,
            "enableF": False,
            "enableD": False,
            "enableZfa": False,
            "enableZfhmin": False,
            "enableVector": False,
            "enableZvfhmin": False,
            "enableZvfh": False,
            "enableZvfbfmin": False,
            "enableZvfbfwma": False,
            "enableZvbb": False,
            "enableZvkt": False,
            "l1IBytes": 4096,
            "l1DBytes": 4096,
            "enableL1DPrefetch": False,
            "l2CacheBytes": 8192,
            "chiInterconnect": True,
            "enablePlic": True,
            "plicSources": 8,
            "plicPriorityBits": 3,
            "enableEcc": True,
            "reriRecords": 4,
            "memoryRegions": [
                {"base": str(0x0200_0000), "size": str(0x0002_0000), "readable": True, "writable": True, "executable": False, "device": True, "atomic": False, "dataCacheable": False},
                {"base": str(0x0C00_0000), "size": str(0x0400_0000), "readable": True, "writable": True, "executable": False, "device": True, "atomic": False, "dataCacheable": False},
                {"base": str(DRAM_BASE), "size": str(DRAM_SIZE), "readable": True, "writable": True, "executable": True, "device": False, "atomic": True, "dataCacheable": True},
            ],
        }, indent=2) + "\n", encoding="utf-8")
        mh_rtl = work / "rtl_mh_reri"
        subprocess.run(
            ["build-ditdah-a3", "--top", "DitDahA3Cluster", "--config", str(mh_cfg), "--no-trace", "--no-formal-layers", "--output", str(mh_rtl)],
            cwd=REPO_ROOT, check=True,
        )
        cl_sv = (mh_rtl / "DitDahA3Cluster.sv").read_text(encoding="utf-8")
        reri_m = re.search(r"DitDahA3Reri\s+\w+\s*\((.*?)\);", cl_sv, re.DOTALL)
        assert reri_m, "DitDahA3Reri instance not found in 2-hart DitDahA3Cluster.sv"
        reri_conns = dict(re.findall(r"\.(errorIn_\d+_valid)\s*\(\s*([^)]+?)\s*\)", reri_m.group(1)))
        assert len(reri_conns) == 4, f"Expected 4 RERI errorIn valid ports, got {reri_conns}"
        # Verify hart 1's L1D/L2 signals (records 2 and 3) do NOT feed records 0 or 1!
        h1_l1_sig = reri_conns["errorIn_2_valid"].strip()
        h1_l2_sig = reri_conns["errorIn_3_valid"].strip()
        assert h1_l1_sig not in ("1'h0", "1'b0") and h1_l2_sig not in ("1'h0", "1'b0"), f"Hart 1 RERI ports tied off: {reri_conns}"
        assert h1_l1_sig != reri_conns["errorIn_0_valid"].strip(), f"Hart 1 L1D double-counted into record 0: {reri_conns}"
        assert h1_l2_sig != reri_conns["errorIn_1_valid"].strip(), f"Hart 1 L2 double-counted into record 1: {reri_conns}"
        # Also verify the driving expression of errorIn_0_valid does not reference hart 1 L1D wire
        r0_wire = reri_conns["errorIn_0_valid"].strip()
        r0_defs = "\n".join(ln for ln in cl_sv.splitlines() if r0_wire in ln and "assign" in ln or f"wire {r0_wire}" in ln)
        assert h1_l1_sig not in r0_defs, f"Hart 1 L1D wire {h1_l1_sig} leaked into record 0 expression: {r0_defs}"
        # Lint the 2-hart PLIC+ECC+RERI cluster with Verilator -Wall
        waiver = [str(REPO_ROOT / "rtl" / "hardfloat_lint.vlt")] if (mh_rtl / "DitDahA3FloatLibrary.sv").is_file() else []
        subprocess.run(
            ["verilator", "--lint-only", "-Wall", "-Wno-DECLFILENAME", "-Wno-UNUSED", "-Wno-PINCONNECTEMPTY",
             *waiver, "--top-module", "DitDahA3Cluster", "-f", str(mh_rtl / "filelist.f")],
            cwd=mh_rtl, check=True,
        )
        out5 = f"PASS_MULTIHART_RERI_NO_DOUBLE_COUNT r0={reri_conns['errorIn_0_valid']} r1={reri_conns['errorIn_1_valid']} r2={h1_l1_sig} r3={h1_l2_sig}"
        print(out5)
        receipts["multihart_reri_no_double_count"] = {"status": "PASS", "output": out5, "elapsed_s": round(time.monotonic() - t0, 2)}

    args.output.mkdir(parents=True, exist_ok=True)
    summary = {"status": "PASS", "total_elapsed_s": round(time.monotonic() - t_all, 2), "suites": receipts}
    (args.output / "plic_ecc_reri_sim.json").write_text(json.dumps(summary, indent=2) + "\n", encoding="utf-8")
    print(f"All PLIC + SECDED ECC + RERI simulation suites passed -> {args.output / 'plic_ecc_reri_sim.json'}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
