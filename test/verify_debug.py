#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""End-to-end verification for JTAG DTM, DMI Bridge, Debug Module, SBA, Sdtrig,
Smrnmi, external reset vector strap, Q-Channel PowerCtrl, DFT pins, and Cluster lint.
"""

from __future__ import annotations

import argparse
import json
import os
import shutil
import subprocess
import tempfile
import time
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[1]


# ---------------------------------------------------------------------------
# Minimal RV64I / Zicsr / Smrnmi / Sdtrig assembler helpers
# ---------------------------------------------------------------------------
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


def ld(rd: int, rs1: int, imm: int) -> int:
    return _u32(((imm & 0xFFF) << 20) | (rs1 << 15) | (3 << 12) | (rd << 7) | 0x03)


def sd(rs2: int, rs1: int, imm: int) -> int:
    return _u32((((imm >> 5) & 0x7F) << 25) | (rs2 << 20) | (rs1 << 15) | (3 << 12) | ((imm & 0x1F) << 7) | 0x23)


def sw(rs2: int, rs1: int, imm: int) -> int:
    return _u32((((imm >> 5) & 0x7F) << 25) | (rs2 << 20) | (rs1 << 15) | (2 << 12) | ((imm & 0x1F) << 7) | 0x23)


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


def csrrwi(rd: int, csr: int, zimm: int) -> int:
    return _u32(((csr & 0xFFF) << 20) | ((zimm & 0x1F) << 15) | (5 << 12) | (rd << 7) | 0x73)


def csrrsi(rd: int, csr: int, zimm: int) -> int:
    return _u32(((csr & 0xFFF) << 20) | ((zimm & 0x1F) << 15) | (6 << 12) | (rd << 7) | 0x73)


MRET = 0x3020_0073
MNRET = 0x7020_0073
WFI = 0x1050_0073
NOP = addi(0, 0, 0)


# ---------------------------------------------------------------------------
# Suite 1: JTAG DTM + DMI Bridge + Debug Module + SBA
# ---------------------------------------------------------------------------
SUITE1_TOP_SV = """\
// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
module DebugSubsystemTb(
  input  logic        clock,
  input  logic        tck,
  input  logic        reset,
  input  logic        trstN,
  input  logic        tms,
  input  logic        tdi,
  output logic        tdo,
  output logic        tdoEnable,
  output logic        ndmreset,
  output logic        hart_halt_req,
  output logic        hart_resume_req,
  input  logic        hart_halted,
  input  logic        hart_running,
  input  logic        hart_resume_ack,
  input  logic        hart_have_reset,
  output logic        reg_valid,
  output logic        reg_write,
  output logic [15:0] reg_regno,
  output logic [2:0]  reg_size,
  output logic [63:0] reg_wdata,
  input  logic        reg_done,
  input  logic        reg_error,
  input  logic [63:0] reg_rdata,
  output logic        sba_aw_valid,
  input  logic        sba_aw_ready,
  output logic [47:0] sba_aw_addr,
  output logic [2:0]  sba_aw_size,
  output logic        sba_w_valid,
  input  logic        sba_w_ready,
  output logic [63:0] sba_w_data,
  output logic [7:0]  sba_w_strb,
  output logic        sba_w_last,
  input  logic        sba_b_valid,
  output logic        sba_b_ready,
  input  logic [1:0]  sba_b_resp,
  output logic        sba_ar_valid,
  input  logic        sba_ar_ready,
  output logic [47:0] sba_ar_addr,
  output logic [2:0]  sba_ar_size,
  input  logic        sba_r_valid,
  output logic        sba_r_ready,
  input  logic [63:0] sba_r_data,
  input  logic [1:0]  sba_r_resp,
  input  logic        sba_r_last
);
  wire        dtm_req_valid, dtm_req_ready;
  wire [6:0]  dtm_req_addr;
  wire [31:0] dtm_req_data;
  wire [1:0]  dtm_req_op;
  wire        dtm_resp_valid, dtm_resp_ready;
  wire [31:0] dtm_resp_data;
  wire [1:0]  dtm_resp_status;

  wire        dm_req_valid, dm_req_ready;
  wire [6:0]  dm_req_addr;
  wire [31:0] dm_req_data;
  wire [1:0]  dm_req_op;
  wire        dm_resp_valid, dm_resp_ready;
  wire [31:0] dm_resp_data;
  wire [1:0]  dm_resp_status;

  DitDahA3JtagDtm u_dtm (
    .tck                    (tck),
    .reset                  (reset),
    .trstN                  (trstN),
    .tms                    (tms),
    .tdi                    (tdi),
    .tdo                    (tdo),
    .tdoEnable              (tdoEnable),
    .dmi_request_ready      (dtm_req_ready),
    .dmi_request_valid      (dtm_req_valid),
    .dmi_request_bits_address(dtm_req_addr),
    .dmi_request_bits_data  (dtm_req_data),
    .dmi_request_bits_op    (dtm_req_op),
    .dmi_response_ready     (dtm_resp_ready),
    .dmi_response_valid     (dtm_resp_valid),
    .dmi_response_bits_data (dtm_resp_data),
    .dmi_response_bits_status(dtm_resp_status)
  );

  DitDahA3DmiBridge u_bridge (
    .clock                      (clock),
    .tck                        (tck),
    .reset                      (reset),
    .trstN                      (trstN),
    .upstream_request_ready     (dtm_req_ready),
    .upstream_request_valid     (dtm_req_valid),
    .upstream_request_bits_address(dtm_req_addr),
    .upstream_request_bits_data (dtm_req_data),
    .upstream_request_bits_op   (dtm_req_op),
    .upstream_response_ready    (dtm_resp_ready),
    .upstream_response_valid    (dtm_resp_valid),
    .upstream_response_bits_data(dtm_resp_data),
    .upstream_response_bits_status(dtm_resp_status),
    .downstream_request_ready   (dm_req_ready),
    .downstream_request_valid   (dm_req_valid),
    .downstream_request_bits_address(dm_req_addr),
    .downstream_request_bits_data(dm_req_data),
    .downstream_request_bits_op (dm_req_op),
    .downstream_response_ready  (dm_resp_ready),
    .downstream_response_valid  (dm_resp_valid),
    .downstream_response_bits_data(dm_resp_data),
    .downstream_response_bits_status(dm_resp_status)
  );

  wire _unused_ack_hr, _unused_rhr, _unused_aw_id, _unused_aw_lock, _unused_ar_id, _unused_ar_lock;
  wire [7:0] _unused_aw_len, _unused_ar_len;
  wire [1:0] _unused_aw_burst, _unused_ar_burst;
  wire [3:0] _unused_aw_cache, _unused_aw_qos, _unused_aw_region;
  wire [3:0] _unused_ar_cache, _unused_ar_qos, _unused_ar_region;
  wire [2:0] _unused_aw_prot, _unused_ar_prot;

  DitDahA3DebugModule u_dm (
    .clock                       (clock),
    .reset                       (reset),
    .hartsReset                  (reset),
    .hartsResetVec_0             (1'b0),
    .ndmreset                    (ndmreset),
    .harts_0_ctrl_haltReq        (hart_halt_req),
    .harts_0_ctrl_resumeReq      (hart_resume_req),
    .harts_0_ctrl_ackHaveReset   (_unused_ack_hr),
    .harts_0_ctrl_resetHaltReq   (_unused_rhr),
    .harts_0_status_halted       (hart_halted),
    .harts_0_status_running      (hart_running),
    .harts_0_status_resumeAck    (hart_resume_ack),
    .harts_0_status_haveReset    (hart_have_reset),
    .harts_0_reg_valid           (reg_valid),
    .harts_0_reg_write           (reg_write),
    .harts_0_reg_regno           (reg_regno),
    .harts_0_reg_size            (reg_size),
    .harts_0_reg_wdata           (reg_wdata),
    .harts_0_reg_done            (reg_done),
    .harts_0_reg_error           (reg_error),
    .harts_0_reg_rdata           (reg_rdata),
    .dmi_request_ready           (dm_req_ready),
    .dmi_request_valid           (dm_req_valid),
    .dmi_request_bits_address    (dm_req_addr),
    .dmi_request_bits_data       (dm_req_data),
    .dmi_request_bits_op         (dm_req_op),
    .dmi_response_ready          (dm_resp_ready),
    .dmi_response_valid          (dm_resp_valid),
    .dmi_response_bits_data      (dm_resp_data),
    .dmi_response_bits_status    (dm_resp_status),
    .sba_aw_ready                (sba_aw_ready),
    .sba_aw_valid                (sba_aw_valid),
    .sba_aw_bits_id              (_unused_aw_id),
    .sba_aw_bits_addr            (sba_aw_addr),
    .sba_aw_bits_len             (_unused_aw_len),
    .sba_aw_bits_size            (sba_aw_size),
    .sba_aw_bits_burst           (_unused_aw_burst),
    .sba_aw_bits_lock            (_unused_aw_lock),
    .sba_aw_bits_cache           (_unused_aw_cache),
    .sba_aw_bits_prot            (_unused_aw_prot),
    .sba_aw_bits_qos             (_unused_aw_qos),
    .sba_aw_bits_region          (_unused_aw_region),
    .sba_w_ready                 (sba_w_ready),
    .sba_w_valid                 (sba_w_valid),
    .sba_w_bits_data             (sba_w_data),
    .sba_w_bits_strb             (sba_w_strb),
    .sba_w_bits_last             (sba_w_last),
    .sba_b_ready                 (sba_b_ready),
    .sba_b_valid                 (sba_b_valid),
    .sba_b_bits_id               (1'b0),
    .sba_b_bits_resp             (sba_b_resp),
    .sba_ar_ready                (sba_ar_ready),
    .sba_ar_valid                (sba_ar_valid),
    .sba_ar_bits_id              (_unused_ar_id),
    .sba_ar_bits_addr            (sba_ar_addr),
    .sba_ar_bits_len             (_unused_ar_len),
    .sba_ar_bits_size            (sba_ar_size),
    .sba_ar_bits_burst           (_unused_ar_burst),
    .sba_ar_bits_lock            (_unused_ar_lock),
    .sba_ar_bits_cache           (_unused_ar_cache),
    .sba_ar_bits_prot            (_unused_ar_prot),
    .sba_ar_bits_qos             (_unused_ar_qos),
    .sba_ar_bits_region          (_unused_ar_region),
    .sba_r_ready                 (sba_r_ready),
    .sba_r_valid                 (sba_r_valid),
    .sba_r_bits_id               (1'b0),
    .sba_r_bits_data             (sba_r_data),
    .sba_r_bits_resp             (sba_r_resp),
    .sba_r_bits_last             (sba_r_last)
  );
endmodule
"""

SUITE1_CPP = r"""// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <unordered_map>
#include "VDebugSubsystemTb.h"
#include "verilated.h"

struct MockEnv {
  VDebugSubsystemTb* dut;
  bool halted = false;
  bool resume_ack = false;
  uint64_t gpr[32] = {0};
  std::unordered_map<uint16_t, uint64_t> csr;
  std::unordered_map<uint64_t, uint64_t> mem;
  bool r_pend = false;
  uint64_t r_data = 0;
  bool aw_got = false;
  uint64_t aw_addr = 0;
  bool b_pend = false;

  void sys_tick() {
    dut->hart_halted = halted ? 1 : 0;
    dut->hart_running = halted ? 0 : 1;
    dut->hart_resume_ack = resume_ack ? 1 : 0;
    dut->hart_have_reset = 0;
    dut->sba_ar_ready = (!r_pend) ? 1 : 0;
    dut->sba_r_valid = r_pend ? 1 : 0;
    dut->sba_r_data = r_data;
    dut->sba_r_resp = 0;
    dut->sba_r_last = 1;
    dut->sba_aw_ready = (!aw_got && !b_pend) ? 1 : 0;
    dut->sba_w_ready = (!b_pend) ? 1 : 0;
    dut->sba_b_valid = b_pend ? 1 : 0;
    dut->sba_b_resp = 0;
    dut->reg_done = 0;
    dut->reg_error = 0;
    dut->reg_rdata = 0;
    dut->eval();

    if (dut->reg_valid && halted) {
      dut->reg_done = 1;
      uint16_t rno = dut->reg_regno;
      if ((rno & 0xFFE0) == 0x1000) {
        int idx = rno & 31;
        if (dut->reg_write) { if (idx != 0) gpr[idx] = dut->reg_wdata; }
        else dut->reg_rdata = gpr[idx];
      } else if ((rno & 0xF000) == 0) {
        if (dut->reg_write) csr[rno] = dut->reg_wdata;
        else dut->reg_rdata = csr.count(rno) ? csr[rno] : 0;
      } else {
        dut->reg_error = 1;
      }
      dut->eval();
    }

    bool do_ar = dut->sba_ar_valid && dut->sba_ar_ready;
    uint64_t ar_a = dut->sba_ar_addr;
    bool do_r = dut->sba_r_valid && dut->sba_r_ready;
    bool do_aw = dut->sba_aw_valid && dut->sba_aw_ready;
    uint64_t new_aw = dut->sba_aw_addr;
    bool do_w = dut->sba_w_valid && dut->sba_w_ready;
    uint64_t w_d = dut->sba_w_data;
    uint8_t w_s = dut->sba_w_strb;
    bool do_b = dut->sba_b_valid && dut->sba_b_ready;
    bool req_halt = dut->hart_halt_req;
    bool req_res = dut->hart_resume_req;

    dut->clock = 1; dut->eval();
    dut->clock = 0; dut->eval();

    if (req_halt) { halted = true; resume_ack = false; }
    else if (req_res && halted) { halted = false; resume_ack = true; }

    if (do_r) r_pend = false;
    if (do_ar) {
      r_pend = true;
      uint64_t aligned = ar_a & ~7ULL;
      r_data = mem.count(aligned) ? mem[aligned] : 0;
    }
    if (do_b) b_pend = false;
    if (do_aw) { aw_got = true; aw_addr = new_aw; }
    if (do_w) {
      uint64_t eff_a = (do_aw ? new_aw : aw_addr) & ~7ULL;
      uint64_t cur = mem.count(eff_a) ? mem[eff_a] : 0;
      for (int b = 0; b < 8; b++) {
        if (w_s & (1u << b)) {
          cur &= ~(0xFFULL << (b * 8));
          cur |= (w_d & (0xFFULL << (b * 8)));
        }
      }
      mem[eff_a] = cur;
      aw_got = false;
      b_pend = true;
    }
  }

  uint8_t jtag_bit(uint8_t tms_v, uint8_t tdi_v) {
    dut->tms = tms_v;
    dut->tdi = tdi_v;
    dut->tck = 0;
    for (int i = 0; i < 4; i++) sys_tick();
    dut->tck = 1;
    for (int i = 0; i < 4; i++) sys_tick();
    uint8_t out = dut->tdo;
    dut->tck = 0;
    for (int i = 0; i < 4; i++) sys_tick();
    return out;
  }

  void tap_reset() {
    for (int i = 0; i < 6; i++) jtag_bit(1, 0);
    jtag_bit(0, 0); // Run-Test/Idle
  }

  void write_ir(uint8_t ir) {
    jtag_bit(1, 0); // Select-DR
    jtag_bit(1, 0); // Select-IR
    jtag_bit(0, 0); // Capture-IR
    jtag_bit(0, 0); // Shift-IR
    for (int i = 0; i < 5; i++) {
      jtag_bit(i == 4 ? 1 : 0, (ir >> i) & 1);
    }
    jtag_bit(1, 0); // Update-IR
    jtag_bit(0, 0); // Run-Test/Idle
  }

  uint64_t rw_dr(uint64_t val, int bits) {
    jtag_bit(1, 0); // Select-DR
    jtag_bit(0, 0); // Capture-DR
    jtag_bit(0, 0); // Shift-DR
    uint64_t out = 0;
    for (int i = 0; i < bits; i++) {
      uint8_t bit = jtag_bit(i == bits - 1 ? 1 : 0, (val >> i) & 1);
      out |= (uint64_t(bit) << i);
    }
    jtag_bit(1, 0); // Update-DR
    jtag_bit(0, 0); // Run-Test/Idle
    for (int i = 0; i < 4; i++) jtag_bit(0, 0); // CDC settle in RTI
    return out;
  }

  uint32_t dmi_op(uint8_t addr, uint32_t data, uint8_t op) {
    write_ir(0x11);
    uint64_t req = (uint64_t(addr & 0x7F) << 34) | (uint64_t(data) << 2) | (op & 3);
    rw_dr(req, 41);
    uint64_t resp = rw_dr(0, 41); // NOP to capture response
    uint8_t st = resp & 3;
    if (st != 0) {
      std::fprintf(stderr, "DMI error status=%u on addr=0x%02x op=%u\n", st, addr, op);
      std::exit(2);
    }
    return uint32_t((resp >> 2) & 0xFFFFFFFFULL);
  }
};

int main(int argc, char** argv) {
  bool corrupt_sba = false;
  for (int i = 1; i < argc; i++) {
    if (std::strcmp(argv[i], "--corrupt-sba") == 0) corrupt_sba = true;
  }
  VDebugSubsystemTb dut;
  MockEnv env{&dut};
  dut.reset = 1; dut.trstN = 0; dut.clock = 0; dut.tck = 0; dut.tms = 1; dut.tdi = 0;
  for (int i = 0; i < 8; i++) { dut.tck = i & 1; env.sys_tick(); }
  dut.reset = 0; dut.trstN = 1;
  for (int i = 0; i < 8; i++) { dut.tck = i & 1; env.sys_tick(); }

  env.tap_reset();
  env.write_ir(0x01);
  uint32_t idcode = uint32_t(env.rw_dr(0, 32));
  if (idcode != 0x10a30001u) {
    std::fprintf(stderr, "IDCODE mismatch: got 0x%08x\n", idcode);
    return 1;
  }

  env.write_ir(0x10);
  uint32_t dtmcs = uint32_t(env.rw_dr(0, 32));
  if ((dtmcs & 0x3FFu) != ((7u << 4) | 1u)) {
    std::fprintf(stderr, "DTMCS mismatch: got 0x%08x\n", dtmcs);
    return 1;
  }

  // Activate DM and halt hart 0
  env.dmi_op(0x10, 0x00000001u, 2);
  env.dmi_op(0x10, 0x80000001u, 2);
  uint32_t dmstatus = env.dmi_op(0x11, 0, 1);
  if (((dmstatus >> 8) & 3u) != 3u) {
    std::fprintf(stderr, "Expected allhalted/anyhalted, got dmstatus=0x%08x\n", dmstatus);
    return 1;
  }
  uint32_t haltsum0 = env.dmi_op(0x40, 0, 1);
  if (haltsum0 != 1u) {
    std::fprintf(stderr, "Expected haltsum0=1, got 0x%08x\n", haltsum0);
    return 1;
  }

  // Abstract 64-bit GPR write & readback (x5 = 0x1005)
  env.dmi_op(0x04, 0xDEADBEEFu, 2);
  env.dmi_op(0x05, 0xCAFEBABEu, 2);
  env.dmi_op(0x17, 0x00331005u, 2); // aarsize=3, transfer=1, write=1, regno=0x1005
  uint32_t acs = env.dmi_op(0x16, 0, 1);
  if (((acs >> 8) & 7u) != 0 || ((acs >> 12) & 1u) != 0) {
    std::fprintf(stderr, "Abstract GPR write failed: abstractcs=0x%08x\n", acs);
    return 1;
  }
  env.dmi_op(0x04, 0, 2);
  env.dmi_op(0x05, 0, 2);
  env.dmi_op(0x17, 0x00321005u, 2); // read x5
  uint32_t lo = env.dmi_op(0x04, 0, 1);
  uint32_t hi = env.dmi_op(0x05, 0, 1);
  if (lo != 0xDEADBEEFu || hi != 0xCAFEBABEu) {
    std::fprintf(stderr, "Abstract GPR read mismatch: got 0x%08x_%08x\n", hi, lo);
    return 1;
  }

  // Abstract 64-bit CSR write & readback (dscratch0 = 0x07b2)
  env.dmi_op(0x04, 0x12345678u, 2);
  env.dmi_op(0x05, 0x9ABCDEF0u, 2);
  env.dmi_op(0x17, 0x003307b2u, 2);
  env.dmi_op(0x04, 0, 2);
  env.dmi_op(0x05, 0, 2);
  env.dmi_op(0x17, 0x003207b2u, 2);
  uint32_t clo = env.dmi_op(0x04, 0, 1);
  uint32_t chi = env.dmi_op(0x05, 0, 1);
  if (clo != 0x12345678u || chi != 0x9ABCDEF0u) {
    std::fprintf(stderr, "Abstract CSR read mismatch: got 0x%08x_%08x\n", chi, clo);
    return 1;
  }

  // SBA 64-bit memory write & readback at 0x1000
  env.dmi_op(0x38, (3u << 17), 2); // sbaccess=3 (64-bit)
  env.dmi_op(0x3a, 0x00000000u, 2);
  env.dmi_op(0x39, 0x00001000u, 2);
  env.dmi_op(0x3d, 0x11223344u, 2);
  env.dmi_op(0x3c, 0x55667788u, 2); // triggers AXI write
  uint32_t sbcs = env.dmi_op(0x38, 0, 1);
  if (((sbcs >> 12) & 7u) != 0 || ((sbcs >> 21) & 1u) != 0) {
    std::fprintf(stderr, "SBA write error: sbcs=0x%08x\n", sbcs);
    return 1;
  }
  if (corrupt_sba) env.mem[0x1000] ^= 1ULL;
  env.dmi_op(0x38, (3u << 17) | (1u << 20), 2); // sbreadonaddr=1
  env.dmi_op(0x39, 0x00001000u, 2); // triggers AXI read
  uint32_t slo = env.dmi_op(0x3c, 0, 1);
  uint32_t shi = env.dmi_op(0x3d, 0, 1);
  if (slo != 0x55667788u || shi != 0x11223344u) {
    std::fprintf(stderr, "SBA readback mismatch: got 0x%08x_%08x\n", shi, slo);
    return 1;
  }

  // Resume hart 0 and verify allrunning & allresumeack
  env.dmi_op(0x10, 0x40000001u, 2);
  dmstatus = env.dmi_op(0x11, 0, 1);
  if (((dmstatus >> 10) & 3u) != 3u || ((dmstatus >> 16) & 3u) != 3u) {
    std::fprintf(stderr, "Expected allrunning & allresumeack, got dmstatus=0x%08x\n", dmstatus);
    return 1;
  }

  std::printf("PASS Suite 1: IDCODE=0x%08x GPR/CSR abstract OK SBA=0x%08x_%08x halt/resume OK\n",
              idcode, shi, slo);
  return 0;
}
"""


# ---------------------------------------------------------------------------
# Suite 2: Full DitDahA3 Core Tapeout Features
# ---------------------------------------------------------------------------
def build_suite2_program() -> tuple[dict[int, int], int, int]:
    """Assemble Suite 2 firmware image at resetVectorStrap=0x200, rnmi=0x400, mtvec=0x600."""
    words: dict[int, int] = {}

    def emit(base: int, insns: list[int]) -> int:
        pc = base
        for insn in insns:
            words[pc] = insn
            pc += 4
        return pc

    # Poison at 0x0: illegal instruction if resetVectorStrap was ignored!
    words[0x000] = 0x0000_0000

    # --- Main program at 0x200 ---
    # x31 = 0x2000 (shared status RAM base)
    # 1. Boot signature 0xA3000001 -> [0x2000]
    # 2. Set mtvec = 0x600
    # 3. Enable mnstatus.NMIE (0x744 bit 3), write 0x2 -> [0x2008] to ask TB for RNMI pulse, spin until x20 != 0
    # 4. Verify mnstatus.NMIE == 1 after mnret, store to [0x2018]
    # 5. Sdtrig: read tinfo -> [0x201c], enable tcontrol.mte = 1 (0x8)
    #    - Trigger 0: PC execute breakpoint at target_pc -> traps mcause=3, mepc=target_pc, mtval=target_pc
    #    - Trigger 1: Store watchpoint at 0x2040 -> traps mcause=3, mtval=0x2040 before commit
    # 6. Debug halt + single-step: write 0x4 -> [0x2008], run deterministic addi x10 sequence
    # 7. WFI sleep + Q-Channel: set mie.MEIE (1<<11), write 0x5 -> [0x2008], WFI, then write PASS 0x600DA308 -> [0x20F0]
    prog: list[int] = [
        lui(31, 0x2),                       # x31 = 0x2000
        addi(28, 0, 0),                     # x28 = 0 (trap counter)
        addi(11, 0, 0),                     # x11 = 0 (debugger release flag)
        lui(1, 0xA3000),
        ori(1, 1, 1),
        sw(1, 31, 0x00),                    # [0x2000] = 0xA3000001 (booted from strap 0x200)
        addi(2, 0, 0x600),
        csrrw(0, 0x305, 2),                 # mtvec = 0x600
        # Enable Smrnmi NMIE (bit 3)
        csrrsi(0, 0x744, 0x8),              # mnstatus.NMIE = 1
        addi(20, 0, 0),                     # x20 = 0 (RNMI flag)
        addi(2, 0, 2),
        sw(2, 31, 0x08),                    # [0x2008] = 2 -> TB pulses rnmi
        # Spin until x20 != 0 (PC = 0x228)
        beq(20, 0, 0),                      # loop in place until RNMI handler sets x20 != 0
        csrrs(3, 0x744, 0),                 # read mnstatus after mnret (bit 3 must be 1)
        sd(3, 31, 0x18),                    # [0x2018] = mnstatus after mnret
        # Sdtrig tinfo check
        csrrs(4, 0x7A4, 0),                 # tinfo
        sd(4, 31, 0x20),                    # [0x2020] = tinfo (0x0100807c)
        # Enable tcontrol.mte = 1 (0x7a5 bit 3)
        csrrsi(0, 0x7A5, 0x8),
    ]

    # Compute exact target_pc for PC execute breakpoint:
    # We'll add 8 setup instructions for Trigger 0 before target_pc.
    # Setup: tselect=0, tdata2=target_pc, tdata1=(6<<60)|(1<<6)|(1<<2)
    pc_after_prefix = 0x200 + len(prog) * 4
    trig0_setup_len = 8
    target_pc = pc_after_prefix + trig0_setup_len * 4

    prog += [
        csrrwi(0, 0x7A0, 0),                # tselect = 0
        addi(5, 0, target_pc),
        csrrw(0, 0x7A2, 5),                 # tdata2 = target_pc
        addi(6, 0, 6),                      # type = 6 (mcontrol6)
        slli(6, 6, 60),
        ori(6, 6, 0x44),                    # m=1 (bit 6) | execute=1 (bit 2), action=0
        csrrw(0, 0x7A1, 6),                 # tdata1 = mcontrol6
        addi(15, 0, 0),                     # x15 = 0 before target_pc
    ]
    assert 0x200 + len(prog) * 4 == target_pc

    prog += [
        addi(15, 15, 7),                    # target_pc! Breakpoints first, then executes after trap clears trigger 0
        sd(15, 31, 0x38),                   # [0x2038] = 7 (proves target_pc ran after mret)
        # Setup Trigger 1: Store address watchpoint at 0x2040
        csrrwi(0, 0x7A0, 1),                # tselect = 1
        addi(5, 31, 0x40),                  # 0x2040
        csrrw(0, 0x7A2, 5),                 # tdata2 = 0x2040
        addi(6, 0, 6),
        slli(6, 6, 60),
        ori(6, 6, 0x42),                    # m=1 (bit 6) | store=1 (bit 1), action=0
        csrrw(0, 0x7A1, 6),                 # tdata1 = mcontrol6 store watchpoint
        addi(7, 0, 0x5A),
        sd(7, 31, 0x40),                    # Store watchpoint triggers BEFORE committing 0x5A!
        # Signal TB for Debug Mode halt + single-step + abstract reg test
        addi(10, 0, 0),
        addi(2, 0, 4),
        sw(2, 31, 0x08),                    # [0x2008] = 4 -> TB asserts haltReq
        # Deterministic loop so TB halts cleanly, steps 1 insn, checks dpc+4, then clears x12 to exit
        addi(10, 10, 1),
        addi(10, 10, 2),
        addi(10, 10, 4),
        beq(11, 0, -12),                    # TB writes x11 != 0 via abstract GPR write while halted!
        sd(11, 31, 0x70),                   # [0x2070] = x11 written by debugger!
        # WFI sleep + Q-Channel test: enable mie.MEIE (bit 11) with mstatus.MIE=0
        addi(8, 0, 1),
        slli(8, 8, 11),
        csrrw(0, 0x304, 8),                 # mie = MEIE
        addi(2, 0, 5),
        sw(2, 31, 0x08),                    # [0x2008] = 5 -> TB tests Q-Channel & wakes via irqExternalM
        WFI,                                # coreSleeping == 1 here!
        # Final PASS signature 0x600DA308 -> [0x20F0]
        lui(9, 0x600DA),
        ori(9, 9, 0x308),
        sw(9, 31, 0xF0),
        jal(0, 0),                          # halt loop
    ]
    emit(0x200, prog)

    # --- Smrnmi Handler at 0x400 ---
    rnmi_handler = [
        csrrs(21, 0x744, 0),                # mnstatus (NMIE must be 0!)
        csrrs(22, 0x742, 0),                # mncause (bit 63 must be 1!)
        csrrs(23, 0x741, 0),                # mnepc
        sd(21, 31, 0x10),                   # [0x2010] = mnstatus in RNMI
        sd(22, 31, 0x80),                   # [0x2080] = mncause in RNMI
        sd(23, 31, 0x88),                   # [0x2088] = mnepc in RNMI
        addi(20, 0, 0x42),                  # release main spin loop!
        MNRET,
    ]
    emit(0x400, rnmi_handler)

    # --- M-mode Trap Handler at 0x600 (handles Trigger 0 exec & Trigger 1 store watchpoint) ---
    # Uses x28 as trap counter (0 = first breakpoint [exec], 1 = second breakpoint [store watchpoint])
    trap_handler = [
        csrrs(24, 0x342, 0),                # mcause
        csrrs(25, 0x341, 0),                # mepc
        csrrs(26, 0x343, 0),                # mtval
        bne(28, 0, 32),                     # if trap count != 0 -> branch to watchpoint path
        # First trap (Trigger 0 PC execute breakpoint)
        sd(24, 31, 0x28),                   # [0x2028] = mcause (3)
        sd(25, 31, 0x30),                   # [0x2030] = mepc (target_pc)
        sd(26, 31, 0x48),                   # [0x2048] = mtval (target_pc)
        csrrwi(0, 0x7A0, 0),                # disable trigger 0
        csrrw(0, 0x7A1, 0),
        addi(28, 0, 1),
        MRET,
        # Second trap (Trigger 1 Store address watchpoint)
        ld(27, 31, 0x40),                   # verify [0x2040] was NOT written yet!
        sd(27, 31, 0x50),                   # [0x2050] = pre-commit [0x2040] (must be 0!)
        sd(24, 31, 0x58),                   # [0x2058] = mcause (3)
        sd(26, 31, 0x60),                   # [0x2060] = mtval (0x2040)
        csrrwi(0, 0x7A0, 1),                # disable trigger 1
        csrrw(0, 0x7A1, 0),
        addi(28, 0, 2),
        MRET,
    ]
    emit(0x600, trap_handler)

    return words, target_pc, 0x2040


SUITE2_CPP = r"""// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <vector>
#include "VDitDahA3.h"
#include "verilated.h"

struct CoreHarness {
  VDitDahA3* dut;
  std::vector<uint8_t> ram;
  bool r_active = false;
  uint64_t r_addr = 0;
  uint8_t r_id = 0;
  int r_rem = 0;
  bool aw_active = false;
  uint64_t aw_addr = 0;
  uint8_t aw_id = 0;
  bool b_active = false;
  uint8_t b_id = 0;
  uint64_t cycles = 0;
  uint32_t last_cmd = 0;

  CoreHarness(VDitDahA3* d) : dut(d), ram(65536, 0) {}

  uint64_t read64(uint64_t a) const {
    uint64_t v = 0;
    for (int i = 0; i < 8; i++) v |= uint64_t(ram[a + i]) << (i * 8);
    return v;
  }
  uint32_t read32(uint64_t a) const {
    uint32_t v = 0;
    for (int i = 0; i < 4; i++) v |= uint32_t(ram[a + i]) << (i * 8);
    return v;
  }
  void write32(uint64_t a, uint32_t v) {
    for (int i = 0; i < 4; i++) ram[a + i] = uint8_t((v >> (i * 8)) & 0xFF);
  }

  void tick() {
    dut->axi_ar_ready = (!r_active) ? 1 : 0;
    dut->axi_r_valid = r_active ? 1 : 0;
    dut->axi_r_bits_id = r_id;
    dut->axi_r_bits_resp = 0;
    dut->axi_r_bits_last = (r_rem == 0) ? 1 : 0;
    if (r_active) {
      uint64_t base = r_addr & ~15ULL;
      for (int w = 0; w < 4; w++) {
        uint32_t word = (base + w * 4 + 4 <= ram.size()) ? read32(base + w * 4) : 0;
        dut->axi_r_bits_data[w] = word;
      }
    }
    dut->axi_aw_ready = (!aw_active && !b_active) ? 1 : 0;
    dut->axi_w_ready = (aw_active && !b_active) ? 1 : 0;
    dut->axi_b_valid = b_active ? 1 : 0;
    dut->axi_b_bits_id = b_id;
    dut->axi_b_bits_resp = 0;
    dut->eval();

    bool do_ar = dut->axi_ar_valid && dut->axi_ar_ready;
    uint64_t ar_a = dut->axi_ar_bits_addr;
    uint8_t ar_i = dut->axi_ar_bits_id;
    int ar_l = dut->axi_ar_bits_len;
    bool do_r = dut->axi_r_valid && dut->axi_r_ready;
    bool do_aw = dut->axi_aw_valid && dut->axi_aw_ready;
    uint64_t new_aw = dut->axi_aw_bits_addr;
    uint8_t new_aw_id = dut->axi_aw_bits_id;
    bool do_w = dut->axi_w_valid && dut->axi_w_ready;
    uint32_t wdata[4];
    for (int w = 0; w < 4; w++) wdata[w] = dut->axi_w_bits_data[w];
    uint16_t wstrb = dut->axi_w_bits_strb;
    bool wlast = dut->axi_w_bits_last;
    bool do_b = dut->axi_b_valid && dut->axi_b_ready;

    dut->clock = 1; dut->alwaysOnClock = 1; dut->eval();
    dut->clock = 0; dut->alwaysOnClock = 0; dut->eval();
    cycles++;

    if (do_r) {
      if (r_rem == 0) r_active = false;
      else { r_addr += 16; r_rem--; }
    }
    if (do_ar) {
      r_active = true; r_addr = ar_a; r_id = ar_i; r_rem = ar_l;
    }
    if (do_b) b_active = false;
    if (do_aw) { aw_active = true; aw_addr = new_aw; aw_id = new_aw_id; }
    if (do_w) {
      uint64_t base = aw_addr & ~15ULL;
      for (int b = 0; b < 16; b++) {
        if ((wstrb & (1u << b)) && (base + b < ram.size())) {
          ram[base + b] = uint8_t((wdata[b / 4] >> ((b % 4) * 8)) & 0xFF);
        }
      }
      aw_addr += 16;
      if (wlast) { aw_active = false; b_active = true; b_id = aw_id; }
    }
  }

  uint64_t dbg_read_reg(uint16_t regno) {
    dut->debugReg_valid = 1;
    dut->debugReg_write = 0;
    dut->debugReg_regno = regno;
    dut->debugReg_size = 3;
    dut->debugReg_wdata = 0;
    dut->eval();
    if (!dut->debugReg_done || dut->debugReg_error) {
      std::fprintf(stderr, "Abstract reg read failed regno=0x%04x done=%d err=%d\n",
                   regno, dut->debugReg_done, dut->debugReg_error);
      std::exit(2);
    }
    uint64_t val = dut->debugReg_rdata;
    tick();
    dut->debugReg_valid = 0;
    dut->eval();
    return val;
  }

  void dbg_write_reg(uint16_t regno, uint64_t val) {
    dut->debugReg_valid = 1;
    dut->debugReg_write = 1;
    dut->debugReg_regno = regno;
    dut->debugReg_size = 3;
    dut->debugReg_wdata = val;
    dut->eval();
    if (!dut->debugReg_done || dut->debugReg_error) {
      std::fprintf(stderr, "Abstract reg write failed regno=0x%04x done=%d err=%d\n",
                   regno, dut->debugReg_done, dut->debugReg_error);
      std::exit(2);
    }
    tick();
    dut->debugReg_valid = 0;
    dut->debugReg_write = 0;
    dut->eval();
  }
};

static void load_program(CoreHarness& h) {
  /* PROGRAM_INIT_PLACEHOLDER */
}

int main(int argc, char** argv) {
  bool corrupt_expect = false;
  for (int i = 1; i < argc; i++) {
    if (std::strcmp(argv[i], "--corrupt-expect") == 0) corrupt_expect = true;
  }
  VDitDahA3 dut;
  CoreHarness h(&dut);
  load_program(h);

  dut.clock = 0; dut.alwaysOnClock = 0; dut.reset = 1;
  dut.hartId = 0; dut.timeValue = 0;
  dut.irqTimer = 0; dut.irqSoftware = 0; dut.irqExternalM = 0; dut.irqExternalS = 0;
  dut.resetVectorStrap = 0x200ULL;
  dut.rnmi = 0;
  dut.qChannel_qreqn = 1;
  dut.qChannel_l2FlushDone = 0;
  dut.dft_dftScanEnable = 0;
  dut.dft_dftClockBypass = 0;
  dut.dft_dftResetBypass = 0;
  dut.dft_dftMbistMode = 0;
  dut.debugCtrl_haltReq = 0;
  dut.debugCtrl_resumeReq = 0;
  dut.debugCtrl_ackHaveReset = 0;
  dut.debugCtrl_resetHaltReq = 0;
  dut.debugReg_valid = 0;
  dut.debugReg_write = 0;
  dut.debugReg_regno = 0;
  dut.debugReg_size = 3;
  dut.debugReg_wdata = 0;

  for (int i = 0; i < 6; i++) h.tick();
  dut.reset = 0;

  bool did_rnmi = false;
  bool did_qdeny = false;
  bool did_debug = false;
  bool did_wfi_qch = false;

  for (int step = 0; step < 20000; step++) {
    h.tick();
    uint32_t cmd = h.read32(0x2008);

    // 1. Test Q-Channel DENY while core is actively running
    if (!did_qdeny && h.read32(0x2000) == 0xA3000001u) {
      dut.qChannel_qreqn = 0;
      for (int k = 0; k < 6 && !dut.qChannel_qdeny; k++) h.tick();
      if (!dut.qChannel_qdeny || !dut.qChannel_qacceptn) {
        std::fprintf(stderr, "Q-Channel did not DENY while active! qdeny=%d qacceptn=%d\n",
                     dut.qChannel_qdeny, dut.qChannel_qacceptn);
        return 1;
      }
      dut.qChannel_qreqn = 1;
      for (int k = 0; k < 4 && dut.qChannel_qdeny; k++) h.tick();
      if (dut.qChannel_qdeny) {
        std::fprintf(stderr, "Q-Channel did not clear qdeny after qreqn=1\n");
        return 1;
      }
      did_qdeny = true;
    }

    // 2. Pulse RNMI for 1 cycle when requested by firmware
    if (!did_rnmi && cmd == 2u) {
      dut.rnmi = 1;
      h.tick();
      dut.rnmi = 0;
      did_rnmi = true;
    }

    // 3. Debug Mode halt, abstract GPR/CSR access, single-step, and resume
    if (!did_debug && cmd == 4u) {
      dut.debugCtrl_haltReq = 1;
      for (int k = 0; k < 200 && !dut.debugStatus_halted; k++) h.tick();
      if (!dut.debugStatus_halted) {
        std::fprintf(stderr, "Core failed to halt on haltReq!\n");
        return 1;
      }
      dut.debugCtrl_haltReq = 0;
      h.tick();

      // Abstract GPR write & readback (x11 = 0x100b)
      h.dbg_write_reg(0x100b, 0x1122334455667788ULL);
      uint64_t x11_rb = h.dbg_read_reg(0x100b);
      if (x11_rb != 0x1122334455667788ULL) {
        std::fprintf(stderr, "Abstract GPR x11 mismatch: got 0x%016llx\n", (unsigned long long)x11_rb);
        return 1;
      }

      // Abstract CSR dscratch0 (0x7b2) write & readback
      h.dbg_write_reg(0x07b2, 0xABCD1234567890EFULL);
      uint64_t ds0 = h.dbg_read_reg(0x07b2);
      if (ds0 != 0xABCD1234567890EFULL) {
        std::fprintf(stderr, "Abstract CSR dscratch0 mismatch: got 0x%016llx\n", (unsigned long long)ds0);
        return 1;
      }

      // Single-step test: record dpc0, set dcsr.step=1, resume, verify re-halt with cause=4 and dpc != dpc0
      uint64_t dpc0 = h.dbg_read_reg(0x07b1);
      uint64_t dcsr0 = h.dbg_read_reg(0x07b0);
      h.dbg_write_reg(0x07b0, dcsr0 | 0x4ULL); // step=1
      dut.debugCtrl_resumeReq = 1;
      for (int k = 0; k < 20 && dut.debugStatus_halted; k++) h.tick();
      dut.debugCtrl_resumeReq = 0;
      for (int k = 0; k < 200 && !dut.debugStatus_halted; k++) h.tick();
      if (!dut.debugStatus_halted) {
        std::fprintf(stderr, "Single-step did not re-enter Debug Mode!\n");
        return 1;
      }
      uint64_t dpc1 = h.dbg_read_reg(0x07b1);
      uint64_t dcsr1 = h.dbg_read_reg(0x07b0);
      uint64_t cause = (dcsr1 >> 6) & 7ULL;
      if (cause != 4ULL || dpc1 == dpc0) {
        std::fprintf(stderr, "Single-step mismatch: cause=%llu dpc0=0x%llx dpc1=0x%llx\n",
                     (unsigned long long)cause, (unsigned long long)dpc0, (unsigned long long)dpc1);
        return 1;
      }

      // Clear step=0 and resume normal execution
      h.dbg_write_reg(0x07b0, dcsr1 & ~0x4ULL);
      dut.debugCtrl_resumeReq = 1;
      for (int k = 0; k < 20 && dut.debugStatus_halted; k++) h.tick();
      dut.debugCtrl_resumeReq = 0;
      if (dut.debugStatus_halted || !dut.debugStatus_running) {
        std::fprintf(stderr, "Core failed to resume after dret/resumeReq!\n");
        return 1;
      }
      did_debug = true;
    }

    // 4. WFI sleep + Q-Channel quiesce + DFT clock bypass + wake via irqExternalM
    if (!did_wfi_qch && cmd == 5u && dut.coreSleeping) {
      // Wait for bus/fabric idle so Q-Channel accepts sleep
      for (int k = 0; k < 32 && dut.qChannel_qactive; k++) h.tick();
      dut.qChannel_qreqn = 0;
      for (int k = 0; k < 16 && dut.qChannel_qacceptn; k++) h.tick();
      if (dut.qChannel_qacceptn || dut.qChannel_qdeny || !dut.qChannel_clockGateEn) {
        std::fprintf(stderr, "Q-Channel failed to enter Q_STOPPED: qacceptn=%d qdeny=%d clkGate=%d\n",
                     dut.qChannel_qacceptn, dut.qChannel_qdeny, dut.qChannel_clockGateEn);
        return 1;
      }
      // Verify DFT clock bypass forces clockGateEn = 0 while stopped!
      dut.dft_dftClockBypass = 1;
      dut.eval();
      if (dut.qChannel_clockGateEn) {
        std::fprintf(stderr, "DFT clock bypass failed to force clockGateEn=0!\n");
        return 1;
      }
      dut.dft_dftClockBypass = 0;
      dut.eval();
      if (!dut.qChannel_clockGateEn) {
        std::fprintf(stderr, "clockGateEn did not restore after clearing dftClockBypass!\n");
        return 1;
      }
      // Wake Q-Channel
      dut.qChannel_qreqn = 1;
      for (int k = 0; k < 8 && !dut.qChannel_qacceptn; k++) h.tick();
      if (!dut.qChannel_qacceptn || dut.qChannel_clockGateEn) {
        std::fprintf(stderr, "Q-Channel failed to wake: qacceptn=%d clkGate=%d\n",
                     dut.qChannel_qacceptn, dut.qChannel_clockGateEn);
        return 1;
      }
      // Wake core from WFI using irqExternalM (mstatus.MIE=0, mie.MEIE=1)
      dut.irqExternalM = 1;
      for (int k = 0; k < 32 && dut.coreSleeping; k++) h.tick();
      dut.irqExternalM = 0;
      if (dut.coreSleeping) {
        std::fprintf(stderr, "Core failed to wake from WFI on irqExternalM!\n");
        return 1;
      }
      did_wfi_qch = true;
    }

    if (h.read32(0x20F0) == 0x600DA308u) {
      break;
    }
  }

  uint32_t pass_sig = h.read32(0x20F0);
  if (corrupt_expect) pass_sig ^= 1u;
  if (pass_sig != 0x600DA308u) {
    std::fprintf(stderr, "Missing PASS signature: got 0x%08x (boot=0x%08x cmd=%u rnmi=%d dbg=%d wfi=%d)\n",
                 pass_sig, h.read32(0x2000), h.read32(0x2008), did_rnmi, did_debug, did_wfi_qch);
    return 1;
  }

  // Verify every recorded hardware checkpoint in RAM!
  uint64_t rnmi_mnstatus = h.read64(0x2010);
  uint64_t rnmi_mncause  = h.read64(0x2080);
  uint64_t post_mnstatus = h.read64(0x2018);
  uint64_t tinfo         = h.read64(0x2020);
  uint64_t exec_mcause   = h.read64(0x2028);
  uint64_t exec_mepc     = h.read64(0x2030);
  uint64_t exec_mtval    = h.read64(0x2048);
  uint64_t exec_ran      = h.read64(0x2038);
  uint64_t wp_pre_val    = h.read64(0x2050);
  uint64_t wp_mcause     = h.read64(0x2058);
  uint64_t wp_mtval      = h.read64(0x2060);
  uint64_t wp_post_val   = h.read64(0x2040);
  uint64_t dbg_x11       = h.read64(0x2070);

  if (!did_rnmi || !did_qdeny || !did_debug || !did_wfi_qch) {
    std::fprintf(stderr, "Not all test checks ran: rnmi=%d qdeny=%d dbg=%d wfi=%d\n",
                 did_rnmi, did_qdeny, did_debug, did_wfi_qch);
    return 1;
  }
  if ((rnmi_mnstatus & 8ULL) != 0 || (rnmi_mncause >> 63) != 1ULL || (post_mnstatus & 8ULL) != 8ULL) {
    std::fprintf(stderr, "Smrnmi check failed: in_mnstatus=0x%llx mncause=0x%llx post_mnstatus=0x%llx\n",
                 (unsigned long long)rnmi_mnstatus, (unsigned long long)rnmi_mncause, (unsigned long long)post_mnstatus);
    return 1;
  }
  if (tinfo != 0x0100807cULL) {
    std::fprintf(stderr, "tinfo mismatch: got 0x%llx\n", (unsigned long long)tinfo);
    return 1;
  }
  const uint64_t exp_target_pc = /* TARGET_PC_PLACEHOLDER */ 0ULL;
  if (exec_mcause != 3ULL || exec_mepc != exp_target_pc || exec_mtval != exp_target_pc || exec_ran != 7ULL) {
    std::fprintf(stderr, "Sdtrig PC execute failed: mcause=%llu mepc=0x%llx mtval=0x%llx ran=%llu\n",
                 (unsigned long long)exec_mcause, (unsigned long long)exec_mepc,
                 (unsigned long long)exec_mtval, (unsigned long long)exec_ran);
    return 1;
  }
  if (wp_pre_val != 0ULL || wp_mcause != 3ULL || wp_mtval != 0x2040ULL || wp_post_val != 0x5AULL) {
    std::fprintf(stderr, "Sdtrig store watchpoint failed: pre=%llu mcause=%llu mtval=0x%llx post=0x%llx\n",
                 (unsigned long long)wp_pre_val, (unsigned long long)wp_mcause,
                 (unsigned long long)wp_mtval, (unsigned long long)wp_post_val);
    return 1;
  }
  if (dbg_x11 != 0x1122334455667788ULL) {
    std::fprintf(stderr, "Debug x11 visibility failed: got 0x%016llx\n", (unsigned long long)dbg_x11);
    return 1;
  }

  std::printf("PASS Suite 2 (%llu cycles): strap=0x200 Smrnmi=OK Sdtrig(exec=0x%llx,wp=0x2040)=OK Debug(halt+step+reg)=OK WFI+QCh+DFT=OK\n",
              (unsigned long long)h.cycles, (unsigned long long)exp_target_pc);
  return 0;
}
"""


def run_suite1(work: Path) -> dict:
    t0 = time.monotonic()
    cfg = {
        "resetVector": 0,
        "hartCount": 1,
        "enableDebug": True,
        "jtagIdcode": str(0x10A3_0001),
        "enablePowerCtrl": False,
        "enableDftPins": False,
        "enableTrace": False,
        "enableFormalLayers": False,
    }
    cfg_path = work / "s1_cfg.json"
    cfg_path.write_text(json.dumps(cfg, indent=2) + "\n", encoding="utf-8")

    sv_files: list[Path] = []
    for unit in ("DitDahA3JtagDtm", "DitDahA3DmiBridge", "DitDahA3DebugModule"):
        udir = work / f"s1_{unit}"
        subprocess.run(
            ["build-ditdah-a3", "--top", unit, "--config", str(cfg_path),
             "--no-trace", "--no-formal-layers", "--output", str(udir)],
            cwd=REPO_ROOT, check=True, stdout=subprocess.DEVNULL,
        )
        for line in (udir / "filelist.f").read_text().splitlines():
            if line.strip():
                sv_files.append(udir / line.strip())

    tb_sv = work / "DebugSubsystemTb.sv"
    tb_sv.write_text(SUITE1_TOP_SV, encoding="utf-8")
    tb_cpp = work / "suite1_main.cpp"
    tb_cpp.write_text(SUITE1_CPP, encoding="utf-8")
    obj_dir = work / "s1_obj"

    subprocess.run(
        [
            "verilator", "--cc", "--exe", "--build", "-j", os.environ.get("VERILATOR_JOBS", "4"),
            "-O1", "-CFLAGS", "-O1",
            "-Wno-DECLFILENAME", "-Wno-UNUSED", "-Wno-PINCONNECTEMPTY", "-Wno-WIDTH",
            "--top-module", "DebugSubsystemTb",
            "--Mdir", str(obj_dir),
            "-o", "VDebugSubsystemTb",
            str(tb_sv), *map(str, sv_files), str(tb_cpp),
        ],
        cwd=work, check=True,
    )
    bin_path = obj_dir / "VDebugSubsystemTb"
    res_pos = subprocess.run([str(bin_path)], capture_output=True, text=True)
    if res_pos.returncode != 0:
        raise RuntimeError(f"Suite 1 failed (rc={res_pos.returncode}):\n{res_pos.stdout}\n{res_pos.stderr}")
    print(res_pos.stdout.strip())

    res_neg = subprocess.run([str(bin_path), "--corrupt-sba"], capture_output=True, text=True)
    if res_neg.returncode == 0:
        raise RuntimeError("Suite 1 negative control (--corrupt-sba) unexpectedly PASSED!")
    print("PASS Suite 1 negative control (corrupt SBA readback -> CAUGHT)")

    return {
        "status": "PASS",
        "negative_control": "CAUGHT",
        "elapsed_s": round(time.monotonic() - t0, 3),
        "log": res_pos.stdout.strip(),
    }


def run_suite2(work: Path) -> dict:
    t0 = time.monotonic()
    cfg = {
        "resetVector": 0,
        "hartCount": 1,
        "l1DBytes": 0,
        "enableVector": False,
        "enableZvfhmin": False,
        "enableZvfh": False,
        "enableZvfbfmin": False,
        "enableZvfbfwma": False,
        "enableZvbb": False,
        "enableZvkt": False,
        "enableDebug": True,
        "jtagIdcode": str(0x10A3_0001),
        "debugTriggers": 4,
        "enablePowerCtrl": True,
        "enableDftPins": True,
        "enableExternalResetVector": True,
        "enableSmrnmi": True,
        "rnmiVector": str(0x400),
        "enableTrace": False,
        "enableFormalLayers": False,
    }
    cfg_path = work / "s2_cfg.json"
    cfg_path.write_text(json.dumps(cfg, indent=2) + "\n", encoding="utf-8")

    rtl_dir = work / "s2_rtl"
    subprocess.run(
        ["build-ditdah-a3", "--top", "DitDahA3", "--config", str(cfg_path),
         "--no-trace", "--no-formal-layers", "--output", str(rtl_dir)],
        cwd=REPO_ROOT, check=True, stdout=subprocess.DEVNULL,
    )

    prog_words, target_pc, _ = build_suite2_program()
    init_lines = "\n  ".join(f"h.write32(0x{addr:04x}ULL, 0x{val:08x}u);" for addr, val in sorted(prog_words.items()))
    cpp_src = SUITE2_CPP.replace("/* PROGRAM_INIT_PLACEHOLDER */", init_lines)
    cpp_src = cpp_src.replace("/* TARGET_PC_PLACEHOLDER */ 0ULL", f"0x{target_pc:x}ULL")
    tb_cpp = work / "suite2_main.cpp"
    tb_cpp.write_text(cpp_src, encoding="utf-8")
    obj_dir = work / "s2_obj"
    waiver = [str(REPO_ROOT / "rtl" / "hardfloat_lint.vlt")] if (rtl_dir / "DitDahA3FloatLibrary.sv").is_file() else []

    subprocess.run(
        [
            "verilator", "--cc", "--exe", "--build", "-j", os.environ.get("VERILATOR_JOBS", "4"),
            "-O1", "-CFLAGS", "-O1",
            "-Wno-DECLFILENAME", "-Wno-UNUSED", "-Wno-PINCONNECTEMPTY", "-Wno-WIDTH",
            *waiver,
            "--top-module", "DitDahA3",
            "--Mdir", str(obj_dir),
            "-o", "VDitDahA3",
            "-f", str(rtl_dir / "filelist.f"),
            str(tb_cpp),
        ],
        cwd=rtl_dir, check=True,
    )
    bin_path = obj_dir / "VDitDahA3"
    res_pos = subprocess.run([str(bin_path)], capture_output=True, text=True)
    if res_pos.returncode != 0:
        raise RuntimeError(f"Suite 2 failed (rc={res_pos.returncode}):\n{res_pos.stdout}\n{res_pos.stderr}")
    print(res_pos.stdout.strip())

    res_neg = subprocess.run([str(bin_path), "--corrupt-expect"], capture_output=True, text=True)
    if res_neg.returncode == 0:
        raise RuntimeError("Suite 2 negative control (--corrupt-expect) unexpectedly PASSED!")
    print("PASS Suite 2 negative control (corrupt signature -> CAUGHT)")

    return {
        "status": "PASS",
        "negative_control": "CAUGHT",
        "elapsed_s": round(time.monotonic() - t0, 3),
        "log": res_pos.stdout.strip(),
    }


def run_suite3(work: Path) -> dict:
    t0 = time.monotonic()
    cfg = {
        "resetVector": 0,
        "hartCount": 2,
        "l1DBytes": 32768,
        "l2CacheBytes": 65536,
        "chiInterconnect": True,
        "enableCoherentDma": True,
        "enableChiSysco": True,
        "enableVector": True,
        "enableDebug": True,
        "jtagIdcode": str(0x10A3_0001),
        "debugTriggers": 4,
        "enablePerHartReset": True,
        "enablePowerCtrl": True,
        "enableDftPins": True,
        "enableExternalResetVector": True,
        "enableSmrnmi": True,
        "rnmiVector": str(0x400),
        "enableTrace": False,
        "enableFormalLayers": False,
    }
    cfg_path = work / "s3_cfg.json"
    cfg_path.write_text(json.dumps(cfg, indent=2) + "\n", encoding="utf-8")

    rtl_dir = work / "s3_cluster_rtl"
    subprocess.run(
        ["build-ditdah-a3", "--top", "DitDahA3Cluster", "--config", str(cfg_path),
         "--no-trace", "--no-formal-layers", "--output", str(rtl_dir)],
        cwd=REPO_ROOT, check=True, stdout=subprocess.DEVNULL,
    )
    assert (rtl_dir / "DitDahA3ClockMux.sv").is_file(), "DitDahA3ClockMux.sv missing from cluster build"

    waiver = [str(REPO_ROOT / "rtl" / "hardfloat_lint.vlt")] if (rtl_dir / "DitDahA3FloatLibrary.sv").is_file() else []
    subprocess.run(
        [
            "verilator", "--lint-only", "-Wall",
            "-Wno-DECLFILENAME", "-Wno-UNUSED", "-Wno-PINCONNECTEMPTY",
            *waiver,
            "--top-module", "DitDahA3Cluster",
            "-f", str(rtl_dir / "filelist.f"),
        ],
        cwd=rtl_dir, check=True,
    )

    fpga_dir = work / "s3_cluster_fpga"
    subprocess.run(
        [
            "python3", "-B", str(REPO_ROOT / "scripts" / "replace_memories_fpga.py"),
            "--input", str(rtl_dir),
            "--output", str(fpga_dir),
        ],
        cwd=REPO_ROOT, check=True, stdout=subprocess.DEVNULL,
    )
    manifest = json.loads((fpga_dir / "fpga_memory_manifest.json").read_text(encoding="utf-8"))
    replaced = int(manifest["replacedCount"])
    replaced_names = {entry["file"] for entry in manifest["replaced"]}
    assert replaced >= 4, f"Expected >=4 replaced StorageArray modules in 2-core cluster, got {manifest}"
    assert any("vrf" in n for n in replaced_names), f"Missing VRF StorageArray replacement: {manifest}"
    assert any("chiHnfDir" in n for n in replaced_names), f"Missing CHI HN-F dir replacement: {manifest}"
    assert any("512" in n for n in replaced_names), f"Missing L1D/L2 data StorageArray replacement: {manifest}"

    waiver_fpga = [str(REPO_ROOT / "rtl" / "hardfloat_lint.vlt")] if (fpga_dir / "DitDahA3FloatLibrary.sv").is_file() else []
    subprocess.run(
        [
            "verilator", "--lint-only", "-Wall",
            "-Wno-DECLFILENAME", "-Wno-UNUSED", "-Wno-PINCONNECTEMPTY",
            *waiver_fpga,
            "--top-module", "DitDahA3Cluster",
            "-f", str(fpga_dir / "filelist.f"),
        ],
        cwd=fpga_dir, check=True,
    )
    msg = f"PASS Suite 3: 2-core Cluster tapeout Verilator -Wall (0 warnings) & FPGA StorageArray replacement ({replaced} arrays)"
    print(msg)
    return {
        "status": "PASS",
        "fpgaReplacedCount": replaced,
        "elapsed_s": round(time.monotonic() - t0, 3),
        "log": msg,
    }


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, default=REPO_ROOT / "result" / "verify-debug")
    parser.add_argument("--suite", action="append", default=[], choices=["1", "2", "3"])
    args = parser.parse_args()

    suites = set(args.suite) if args.suite else {"1", "2", "3"}
    report: dict[str, dict] = {}
    with tempfile.TemporaryDirectory(prefix="ditdah-a3-debug-") as tmp:
        work = Path(tmp)
        if "1" in suites:
            report["suite1_jtag_dm_sba"] = run_suite1(work)
        if "2" in suites:
            report["suite2_core_tapeout"] = run_suite2(work)
        if "3" in suites:
            report["suite3_cluster_lint_fpga"] = run_suite3(work)

    args.output.mkdir(parents=True, exist_ok=True)
    out_path = args.output / "verify_debug.json"
    out_path.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
    print(f"All debug/tapeout verification suites passed -> {out_path}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
