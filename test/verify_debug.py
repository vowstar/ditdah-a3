#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""End-to-end verification for JTAG DTM, DMI Bridge, Debug Module, SBA, Sdtrig,
Smrnmi, external reset vector strap, Q-Channel PowerCtrl, DFT pins, CHI-E
SYSCOREQ/SYSCOACK, per-hart reset, and Cluster lint.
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


def or_(rd: int, rs1: int, rs2: int) -> int:
    return _u32((0 << 25) | (rs2 << 20) | (rs1 << 15) | (6 << 12) | (rd << 7) | 0x33)


def slli(rd: int, rs1: int, sh: int) -> int:
    return _u32(((sh & 0x3F) << 20) | (rs1 << 15) | (1 << 12) | (rd << 7) | 0x13)


def lw(rd: int, rs1: int, imm: int) -> int:
    return _u32(((imm & 0xFFF) << 20) | (rs1 << 15) | (2 << 12) | (rd << 7) | 0x03)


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


ECALL = 0x0000_0073
MRET = 0x3020_0073
MNRET = 0x7020_0073
WFI = 0x1050_0073
FENCE_RW = 0x0FF0_000F
NOP = addi(0, 0, 0)


class MiniAsm:
    """Section-oriented RV64I/Zicsr assembler with symbolic branch fixups."""

    def __init__(self) -> None:
        self.words: dict[int, int] = {}
        self.labels: dict[str, int] = {}
        self.fixups: list[tuple[int, str, str, tuple[int, ...]]] = []
        self.pc: int = 0

    def org(self, addr: int) -> None:
        self.pc = addr

    def label(self, name: str) -> int:
        assert name not in self.labels, f"Duplicate label {name}"
        self.labels[name] = self.pc
        return self.pc

    def emit(self, *insns: int) -> None:
        for insn in insns:
            assert self.pc not in self.words, f"Overlapping instruction at 0x{self.pc:x}"
            self.words[self.pc] = _u32(insn)
            self.pc += 4

    def beq_to(self, rs1: int, rs2: int, target: str) -> None:
        self.fixups.append((self.pc, "beq", target, (rs1, rs2)))
        self.emit(0)

    def bne_to(self, rs1: int, rs2: int, target: str) -> None:
        self.fixups.append((self.pc, "bne", target, (rs1, rs2)))
        self.emit(0)

    def j_to(self, target: str) -> None:
        self.fixups.append((self.pc, "jal", target, (0,)))
        self.emit(0)

    def finish(self) -> tuple[dict[int, int], dict[str, int]]:
        for addr, kind, target, args in self.fixups:
            assert target in self.labels, f"Unknown label {target}"
            off = self.labels[target] - addr
            if kind == "beq":
                self.words[addr] = beq(args[0], args[1], off)
            elif kind == "bne":
                self.words[addr] = bne(args[0], args[1], off)
            elif kind == "jal":
                self.words[addr] = jal(args[0], off)
            else:
                raise ValueError(kind)
        return self.words, self.labels


# ---------------------------------------------------------------------------
# Suite 1: JTAG DTM + DMI Bridge + Debug Module + abstractauto + SBA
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
  bool sba_stall_ar = false;
  bool r_pend = false;
  uint64_t r_data = 0;
  uint8_t r_resp = 0;
  bool aw_got = false;
  uint64_t aw_addr = 0;
  bool b_pend = false;
  uint8_t b_resp = 0;

  void sys_tick() {
    dut->hart_halted = halted ? 1 : 0;
    dut->hart_running = halted ? 0 : 1;
    dut->hart_resume_ack = resume_ack ? 1 : 0;
    dut->hart_have_reset = 0;
    dut->sba_ar_ready = (!r_pend && !sba_stall_ar) ? 1 : 0;
    dut->sba_r_valid = r_pend ? 1 : 0;
    dut->sba_r_data = r_data;
    dut->sba_r_resp = r_resp;
    dut->sba_r_last = 1;
    dut->sba_aw_ready = (!aw_got && !b_pend) ? 1 : 0;
    dut->sba_w_ready = (!b_pend) ? 1 : 0;
    dut->sba_b_valid = b_pend ? 1 : 0;
    dut->sba_b_resp = b_resp;
    dut->reg_done = 0;
    dut->reg_error = 0;
    dut->reg_rdata = 0;
    dut->eval();

    if (dut->reg_valid && halted) {
      dut->reg_done = 1;
      uint16_t rno = dut->reg_regno;
      if ((rno & 0xFFE0) == 0x1000) {
        int idx = rno & 31;
        if (dut->reg_write) {
          if (idx != 0) {
            gpr[idx] = (dut->reg_size == 2) ? (dut->reg_wdata & 0xFFFFFFFFULL) : dut->reg_wdata;
          }
        } else {
          dut->reg_rdata = gpr[idx];
        }
      } else if ((rno & 0xF000) == 0) {
        if (rno == 0x07FF) {
          dut->reg_error = 1;
        } else if (dut->reg_write) {
          csr[rno] = dut->reg_wdata;
        } else {
          dut->reg_rdata = csr.count(rno) ? csr[rno] : 0;
        }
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
      if (ar_a >= 0xFFFF0000ULL) {
        r_resp = 2; // SLVERR
        r_data = 0;
      } else {
        r_resp = 0;
        uint64_t aligned = ar_a & ~7ULL;
        r_data = mem.count(aligned) ? mem[aligned] : 0;
      }
    }
    if (do_b) b_pend = false;
    if (do_aw) { aw_got = true; aw_addr = new_aw; }
    if (do_w) {
      uint64_t raw_a = do_aw ? new_aw : aw_addr;
      if (raw_a >= 0xFFFF0000ULL) {
        b_resp = 2; // SLVERR
      } else {
        b_resp = 0;
        uint64_t eff_a = raw_a & ~7ULL;
        uint64_t cur = mem.count(eff_a) ? mem[eff_a] : 0;
        for (int b = 0; b < 8; b++) {
          if (w_s & (1u << b)) {
            cur &= ~(0xFFULL << (b * 8));
            cur |= (w_d & (0xFFULL << (b * 8)));
          }
        }
        mem[eff_a] = cur;
      }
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

static void require(bool cond, const char* msg) {
  if (!cond) {
    std::fprintf(stderr, "Suite 1 FAIL: %s\n", msg);
    std::exit(1);
  }
}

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
  require(idcode == 0x10a30001u, "IDCODE mismatch");

  env.write_ir(0x10);
  uint32_t dtmcs = uint32_t(env.rw_dr(0, 32));
  require((dtmcs & 0x3FFu) == ((7u << 4) | 1u), "DTMCS mismatch");

  // Activate DM, check hartinfo & abstractcs capability fields, and halt hart 0
  env.dmi_op(0x10, 0x00000001u, 2);
  require(env.dmi_op(0x12, 0, 1) == 0x00200000u, "hartinfo mismatch");
  uint32_t acs0 = env.dmi_op(0x16, 0, 1);
  require(((acs0 >> 24) & 0x1Fu) == 0u && (acs0 & 0xFu) == 2u, "abstractcs progbufsize/datacount mismatch");

  env.dmi_op(0x10, 0x80000001u, 2);
  uint32_t dmstatus = env.dmi_op(0x11, 0, 1);
  require(((dmstatus >> 8) & 3u) == 3u, "Expected allhalted/anyhalted");
  require(env.dmi_op(0x40, 0, 1) == 1u, "Expected haltsum0=1");

  // Abstract 64-bit GPR write & readback (x5 = 0x1005)
  env.dmi_op(0x04, 0xDEADBEEFu, 2);
  env.dmi_op(0x05, 0xCAFEBABEu, 2);
  env.dmi_op(0x17, 0x00331005u, 2); // aarsize=3, transfer=1, write=1, regno=0x1005
  uint32_t acs = env.dmi_op(0x16, 0, 1);
  require(((acs >> 8) & 7u) == 0 && ((acs >> 12) & 1u) == 0, "Abstract GPR write failed");
  env.dmi_op(0x04, 0, 2);
  env.dmi_op(0x05, 0, 2);
  env.dmi_op(0x17, 0x00321005u, 2); // read x5
  require(env.dmi_op(0x04, 0, 1) == 0xDEADBEEFu && env.dmi_op(0x05, 0, 1) == 0xCAFEBABEu,
          "Abstract GPR readback mismatch");

  // Abstract 32-bit GPR write/read preserves upper 32 bits of data1
  env.dmi_op(0x04, 0x12345678u, 2);
  env.dmi_op(0x05, 0xAAAAAAAAu, 2);
  env.dmi_op(0x17, 0x00231008u, 2); // aarsize=2, write x8
  env.dmi_op(0x04, 0, 2);
  env.dmi_op(0x05, 0x55556666u, 2);
  env.dmi_op(0x17, 0x00221008u, 2); // aarsize=2, read x8
  require(env.dmi_op(0x04, 0, 1) == 0x12345678u && env.dmi_op(0x05, 0, 1) == 0x55556666u,
          "Abstract 32-bit GPR read did not preserve data1");

  // Abstract 64-bit CSR write & readback (dscratch0 = 0x07b2)
  env.dmi_op(0x04, 0x12345678u, 2);
  env.dmi_op(0x05, 0x9ABCDEF0u, 2);
  env.dmi_op(0x17, 0x003307b2u, 2);
  env.dmi_op(0x04, 0, 2);
  env.dmi_op(0x05, 0, 2);
  env.dmi_op(0x17, 0x003207b2u, 2);
  require(env.dmi_op(0x04, 0, 1) == 0x12345678u && env.dmi_op(0x05, 0, 1) == 0x9ABCDEF0u,
          "Abstract CSR readback mismatch");

  // Unsupported postexec=1 (progbuf not implemented), cmdtype=1/2 -> cmderr=2; illegal CSR -> cmderr=3
  env.dmi_op(0x17, 0x00040000u, 2); // postexec=1
  require(((env.dmi_op(0x16, 0, 1) >> 8) & 7u) == 2u, "postexec=1 must report cmderr=2");
  env.dmi_op(0x16, 0x00000700u, 2); // W1C cmderr
  require(((env.dmi_op(0x16, 0, 1) >> 8) & 7u) == 0u, "cmderr W1C clear failed");
  env.dmi_op(0x17, 0x01000000u, 2); // Quick Access (cmdtype=1)
  require(((env.dmi_op(0x16, 0, 1) >> 8) & 7u) == 2u, "cmdtype=1 must report cmderr=2");
  env.dmi_op(0x16, 0x00000700u, 2);
  env.dmi_op(0x17, 0x02380000u, 2); // Access Memory (cmdtype=2)
  require(((env.dmi_op(0x16, 0, 1) >> 8) & 7u) == 2u, "cmdtype=2 must report cmderr=2");
  env.dmi_op(0x16, 0x00000700u, 2);
  env.dmi_op(0x17, 0x003207ffu, 2); // illegal CSR -> hart reg_error=1 -> cmderr=3
  require(((env.dmi_op(0x16, 0, 1) >> 8) & 7u) == 3u, "Illegal CSR must report cmderr=3");
  env.dmi_op(0x16, 0x00000700u, 2);

  // abstractauto WARL mask (autoexecdata[1:0] implemented; autoexecprogbuf reads 0)
  env.dmi_op(0x18, 0xFFFFFFFFu, 2);
  require(env.dmi_op(0x18, 0, 1) == 0x00000003u, "abstractauto WARL mask mismatch");
  env.dmi_op(0x18, 0x00000000u, 2);

  // aarpostincrement (bit 19) + abstractauto.autoexecdata[0] bulk write & read of x5, x6, x7
  env.dmi_op(0x05, 0xCAFE0005u, 2);
  env.dmi_op(0x04, 0x00000005u, 2);
  env.dmi_op(0x17, 0x003B1005u, 2); // aarsize=3, postinc=1, transfer=1, write=1, x5 -> inc to x6
  env.dmi_op(0x18, 0x00000001u, 2); // autoexecdata[0] = 1
  env.dmi_op(0x05, 0xCAFE0006u, 2);
  env.dmi_op(0x04, 0x00000006u, 2); // auto-executes write to x6 -> inc to x7
  env.dmi_op(0x05, 0xCAFE0007u, 2);
  env.dmi_op(0x04, 0x00000007u, 2); // auto-executes write to x7 -> inc to x8
  env.dmi_op(0x18, 0x00000000u, 2);
  require(((env.dmi_op(0x16, 0, 1) >> 8) & 7u) == 0u, "abstractauto bulk write cmderr != 0");
  require(env.gpr[5] == 0xCAFE000500000005ULL && env.gpr[6] == 0xCAFE000600000006ULL &&
          env.gpr[7] == 0xCAFE000700000007ULL, "aarpostincrement + abstractauto writes mismatch");

  // Bulk read back x5, x6, x7 via aarpostincrement + autoexecdata[0]
  env.dmi_op(0x17, 0x003A1005u, 2); // read x5, postinc -> x6
  env.dmi_op(0x18, 0x00000001u, 2);
  uint32_t r5h = env.dmi_op(0x05, 0, 1);
  uint32_t r5l = env.dmi_op(0x04, 0, 1); // returns x5 lo & auto-reads x6 -> postinc x7
  uint32_t r6h = env.dmi_op(0x05, 0, 1);
  uint32_t r6l = env.dmi_op(0x04, 0, 1); // returns x6 lo & auto-reads x7
  env.dmi_op(0x18, 0x00000000u, 2);
  uint32_t r7h = env.dmi_op(0x05, 0, 1);
  uint32_t r7l = env.dmi_op(0x04, 0, 1);
  require(r5h == 0xCAFE0005u && r5l == 0x00000005u &&
          r6h == 0xCAFE0006u && r6l == 0x00000006u &&
          r7h == 0xCAFE0007u && r7l == 0x00000007u,
          "aarpostincrement + abstractauto readback mismatch");

  // SBA capability check (sbversion=1, sbasize=48, sbaccess64/32/16/8=0xF)
  uint32_t sbcs_init = env.dmi_op(0x38, 0, 1);
  require(((sbcs_init >> 29) & 7u) == 1u && ((sbcs_init >> 5) & 0x7Fu) == 48u &&
          (sbcs_init & 0xFu) == 0xFu, "sbcs capability fields mismatch");

  // SBA 64-bit auto-increment writes at 0x1000 & 0x1008
  env.dmi_op(0x38, (3u << 17) | (1u << 16), 2); // sbaccess=3 (64-bit), sbautoincrement=1
  env.dmi_op(0x3a, 0x00000000u, 2);
  env.dmi_op(0x39, 0x00001000u, 2);
  env.dmi_op(0x3d, 0x11223344u, 2);
  env.dmi_op(0x3c, 0x55667788u, 2); // AXI write @ 0x1000 -> autoinc to 0x1008
  uint32_t sbcs = env.dmi_op(0x38, 0, 1);
  require(((sbcs >> 12) & 7u) == 0 && ((sbcs >> 21) & 1u) == 0, "SBA write 0 failed");
  require(env.dmi_op(0x39, 0, 1) == 0x00001008u, "SBA autoinc after write 0 mismatch");
  env.dmi_op(0x3d, 0xAABBCCDDu, 2);
  env.dmi_op(0x3c, 0xEEFF0011u, 2); // AXI write @ 0x1008 -> autoinc to 0x1010
  require(env.dmi_op(0x39, 0, 1) == 0x00001010u, "SBA autoinc after write 1 mismatch");

  if (corrupt_sba) env.mem[0x1000] ^= 1ULL;

  // SBA 64-bit readback with sbreadonaddr=1, sbautoincrement=1, sbreadondata=1
  env.dmi_op(0x38, (1u << 20) | (3u << 17) | (1u << 16) | (1u << 15), 2);
  env.dmi_op(0x39, 0x00001000u, 2); // reads 0x1000 -> autoinc 0x1008
  uint32_t shi = env.dmi_op(0x3d, 0, 1);
  uint32_t slo = env.dmi_op(0x3c, 0, 1); // returns 0x1000 lo & auto-reads 0x1008 -> autoinc 0x1010
  require(slo == 0x55667788u && shi == 0x11223344u, "SBA readback word 0 mismatch");
  env.dmi_op(0x38, (3u << 17), 2); // disable sbreadondata before final read
  uint32_t shi2 = env.dmi_op(0x3d, 0, 1);
  uint32_t slo2 = env.dmi_op(0x3c, 0, 1);
  require(slo2 == 0xEEFF0011u && shi2 == 0xAABBCCDDu, "SBA readback word 1 (sbreadondata) mismatch");
  require(env.dmi_op(0x39, 0, 1) == 0x00001010u, "SBA autoinc after read 1 mismatch");

  // SBA 32-bit & 8-bit auto-increment
  env.dmi_op(0x38, (2u << 17) | (1u << 16), 2); // 32-bit + autoinc
  env.dmi_op(0x39, 0x00001020u, 2);
  env.dmi_op(0x3c, 0x13572468u, 2);
  require(env.dmi_op(0x39, 0, 1) == 0x00001024u, "SBA 32-bit autoinc mismatch");
  env.dmi_op(0x38, (0u << 17) | (1u << 16), 2); // 8-bit + autoinc
  env.dmi_op(0x3c, 0x000000A5u, 2);
  require(env.dmi_op(0x39, 0, 1) == 0x00001025u, "SBA 8-bit autoinc mismatch");
  env.dmi_op(0x38, (1u << 20) | (2u << 17), 2);
  env.dmi_op(0x39, 0x00001020u, 2);
  require(env.dmi_op(0x3c, 0, 1) == 0x13572468u, "SBA 32-bit readback mismatch");
  env.dmi_op(0x38, (1u << 20) | (0u << 17), 2);
  env.dmi_op(0x39, 0x00001024u, 2);
  require(env.dmi_op(0x3c, 0, 1) == 0x000000A5u, "SBA 8-bit readback mismatch");

  // SBA error handling: alignment (sberror=3), unsupported size (sberror=4), AXI bus error (sberror=2)
  env.dmi_op(0x38, (1u << 20) | (3u << 17), 2); // 64-bit sbreadonaddr
  env.dmi_op(0x39, 0x00001004u, 2); // misaligned
  require(((env.dmi_op(0x38, 0, 1) >> 12) & 7u) == 3u, "SBA misaligned must set sberror=3");
  env.dmi_op(0x38, (7u << 12) | (4u << 17) | (1u << 20), 2); // W1C + unsupported sbaccess=4
  env.dmi_op(0x39, 0x00001000u, 2);
  require(((env.dmi_op(0x38, 0, 1) >> 12) & 7u) == 4u, "SBA unsupported size must set sberror=4");
  env.dmi_op(0x38, (7u << 12) | (1u << 20) | (2u << 17) | (1u << 16), 2); // W1C + read + autoinc
  env.dmi_op(0x39, 0xFFFF0000u, 2); // triggers SLVERR on R
  require(((env.dmi_op(0x38, 0, 1) >> 12) & 7u) == 2u, "SBA AXI R SLVERR must set sberror=2");
  require(env.dmi_op(0x39, 0, 1) == 0xFFFF0000u, "SBA must NOT autoinc on bus error");
  env.dmi_op(0x38, (7u << 12) | (2u << 17), 2); // W1C
  env.dmi_op(0x39, 0xFFFF0004u, 2);
  env.dmi_op(0x3c, 0x11223344u, 2); // triggers SLVERR on B
  require(((env.dmi_op(0x38, 0, 1) >> 12) & 7u) == 2u, "SBA AXI B SLVERR must set sberror=2");
  env.dmi_op(0x38, (7u << 12) | (2u << 17), 2); // W1C

  // SBA sbbusyerror while AR stalled + W1C clear, then dmactive=0 abort with AXI VALID stability
  env.sba_stall_ar = true;
  env.dmi_op(0x38, (1u << 20) | (2u << 17), 2);
  env.dmi_op(0x39, 0x00001000u, 2);
  sbcs = env.dmi_op(0x38, 0, 1);
  require(((sbcs >> 21) & 1u) == 1u && ((sbcs >> 22) & 1u) == 0u, "SBA busy expected without busyerror");
  (void)env.dmi_op(0x3c, 0, 1); // touch sbdata0 while busy -> sets sbbusyerror
  sbcs = env.dmi_op(0x38, 0, 1);
  require(((sbcs >> 22) & 1u) == 1u, "SBA access while busy must set sbbusyerror");
  env.sba_stall_ar = false;
  for (int i = 0; i < 16; i++) env.sys_tick();
  sbcs = env.dmi_op(0x38, 0, 1);
  require(((sbcs >> 21) & 1u) == 0u && ((sbcs >> 22) & 1u) == 1u, "sbbusyerror must remain sticky until W1C");
  env.dmi_op(0x38, (1u << 22) | (2u << 17), 2); // W1C sbbusyerror
  require(((env.dmi_op(0x38, 0, 1) >> 22) & 1u) == 0u, "sbbusyerror W1C failed");

  env.sba_stall_ar = true;
  env.dmi_op(0x38, (1u << 20) | (2u << 17), 2);
  env.dmi_op(0x39, 0x00001000u, 2);
  env.dmi_op(0x10, 0x00000000u, 2); // dmactive=0 mid-transaction -> must hold AR VALID until handshake
  require(dut.sba_ar_valid == 1, "SBA AXI AR VALID dropped on dmactive=0 abort");
  env.sba_stall_ar = false;
  for (int i = 0; i < 20; i++) env.sys_tick();
  env.dmi_op(0x10, 0x00000001u, 2); // reactivate DM
  sbcs = env.dmi_op(0x38, 0, 1);
  require(((sbcs >> 21) & 1u) == 0u && ((sbcs >> 12) & 7u) == 0u && ((sbcs >> 22) & 1u) == 0u,
          "SBA did not drain cleanly after dmactive=0 abort");

  // Re-halt hart 0, resume, verify allrunning & allresumeack, and verify running-hart cmderr=4
  env.dmi_op(0x10, 0x80000001u, 2);
  env.dmi_op(0x10, 0x40000001u, 2);
  dmstatus = env.dmi_op(0x11, 0, 1);
  require(((dmstatus >> 10) & 3u) == 3u && ((dmstatus >> 16) & 3u) == 3u,
          "Expected allrunning & allresumeack");
  env.dmi_op(0x17, 0x00321005u, 2); // abstract cmd while running -> cmderr=4
  require(((env.dmi_op(0x16, 0, 1) >> 8) & 7u) == 4u, "Running hart cmd must report cmderr=4");

  std::printf("PASS Suite 1: IDCODE=0x%08x abstract/auto/postinc/err OK SBA(autoinc/err/abort) OK halt/resume OK\n",
              idcode);
  return 0;
}
"""


# ---------------------------------------------------------------------------
# Suite 2: Full DitDahA3 Core Tapeout & Complete Sdtrig/Debug Verification
# ---------------------------------------------------------------------------
def build_suite2_program() -> tuple[dict[int, int], dict[str, int]]:
    """Assemble Suite 2 firmware at resetVectorStrap=0x200, rnmi=0x400, mtvec=0x600."""
    a = MiniAsm()

    # Poison at 0x0: illegal instruction if resetVectorStrap was ignored!
    a.org(0x000)
    a.emit(0x0000_0000)

    # --- Main program at 0x200 ---
    # x31 = 0x2000 (shared status RAM base)
    a.org(0x200)
    a.emit(
        lui(31, 0x2),                       # x31 = 0x2000
        addi(28, 0, 0),                     # x28 = 0 (trap counter)
        addi(11, 0, 0),                     # x11 = 0 (debugger release flag)
        lui(1, 0xA3000),
        ori(1, 1, 1),
        sw(1, 31, 0x00),                    # [0x2000] = 0xA3000001
        addi(2, 0, 0x600),
        csrrw(0, 0x305, 2),                 # mtvec = 0x600
        # Enable Smrnmi NMIE (bit 3)
        csrrsi(0, 0x744, 0x8),
        addi(20, 0, 0),
        addi(2, 0, 2),
        sw(2, 31, 0x08),                    # [0x2008] = 2 -> TB pulses rnmi
        beq(20, 0, 0),                      # spin until RNMI handler sets x20 != 0
        csrrs(3, 0x744, 0),
        sd(3, 31, 0x18),                    # [0x2018] = mnstatus after mnret
        # Sdtrig tinfo & tselect bounds check
        csrrs(4, 0x7A4, 0),
        sd(4, 31, 0x20),                    # [0x2020] = tinfo (0x0100807c)
        csrrwi(0, 0x7A0, 3),
        csrrwi(0, 0x7A0, 4),                # OOB tselect write must be ignored!
        csrrs(4, 0x7A0, 0),
        sd(4, 31, 0x130),                   # [0x2130] = 3
        # Enable tcontrol.mte = 1 (0x7a5 bit 3)
        csrrsi(0, 0x7A5, 0x8),
    )

    # Trigger 0: mcontrol6 PC execute breakpoint (action=0) at TARGET_PC
    target_pc = a.pc + 8 * 4
    a.emit(
        csrrwi(0, 0x7A0, 0),
        addi(5, 0, target_pc),
        csrrw(0, 0x7A2, 5),
        addi(6, 0, 6),
        slli(6, 6, 60),
        ori(6, 6, 0x44),                    # m=1 | execute=1, action=0
        csrrw(0, 0x7A1, 6),
        addi(15, 0, 0),
    )
    assert a.pc == target_pc
    a.label("TARGET_PC")
    a.emit(
        addi(15, 15, 7),                    # breakpoints first, then executes after mret
        sd(15, 31, 0x38),                   # [0x2038] = 7
        csrrs(4, 0x7A5, 0),
        sd(4, 31, 0x108),                   # [0x2108] = tcontrol after mret (0x88)
        # Trigger 1: mcontrol6 store address watchpoint (action=0) at 0x2040
        csrrwi(0, 0x7A0, 1),
        addi(5, 31, 0x40),
        csrrw(0, 0x7A2, 5),
        addi(6, 0, 6),
        slli(6, 6, 60),
        ori(6, 6, 0x42),                    # m=1 | store=1, action=0
        csrrw(0, 0x7A1, 6),
        addi(7, 0, 0x5A),
        sd(7, 31, 0x40),                    # triggers before committing 0x5A
        # Trigger 2 (slot 0): mcontrol (type=2) NAPOT load watchpoint for 0x2090..0x209F
        csrrwi(0, 0x7A0, 0),
        addi(5, 31, 0x97),                  # 0x2097 -> NAPOT 16B range [0x2090..0x209F]
        csrrw(0, 0x7A2, 5),
        addi(6, 0, 2),                      # type=2 (mcontrol)
        slli(6, 6, 60),
        ori(6, 6, 0xC1),                    # match=1 (NAPOT, bit 7) | m=1 (bit 6) | load=1 (bit 0)
        csrrw(0, 0x7A1, 6),
        ld(14, 31, 0xA0),                   # 0x20A0 outside NAPOT -> must NOT trigger
    )
    a.label("LOAD_HIT_PC")
    a.emit(
        ld(15, 31, 0x98),                   # 0x2098 inside NAPOT -> triggers trap 2!
        sd(15, 31, 0x128),                  # [0x2128] = loaded value after mret
        # Signal TB for Debug Mode halt + single-step + Debug-mode Sdtrig suite
        addi(10, 0, 0),
        addi(2, 0, 4),
        sw(2, 31, 0x08),                    # [0x2008] = 4 -> TB halts core
        addi(10, 10, 1),
        addi(10, 10, 2),
        addi(10, 10, 4),
        beq(11, 0, -12),                    # TB writes x11 != 0 while halted
        sd(11, 31, 0x70),                   # [0x2070] = x11 written by debugger
        # WFI sleep + Q-Channel + DFT test
        addi(8, 0, 1),
        slli(8, 8, 11),
        csrrw(0, 0x304, 8),                 # mie = MEIE
        addi(2, 0, 5),
        sw(2, 31, 0x08),                    # [0x2008] = 5 -> TB tests Q-Channel & wakes via irqExternalM
        WFI,
        # Final PASS signature 0x600DA308 -> [0x20F0]
        lui(9, 0x600DA),
        ori(9, 9, 0x308),
        sw(9, 31, 0xF0),
        jal(0, 0),
    )
    assert a.pc <= 0x400, f"Main program overflowed into 0x400 (pc=0x{a.pc:x})"

    # --- Smrnmi Handler at 0x400 ---
    a.org(0x400)
    a.emit(
        csrrs(21, 0x744, 0),
        csrrs(22, 0x742, 0),
        csrrs(23, 0x741, 0),
        sd(21, 31, 0x10),
        sd(22, 31, 0x80),
        sd(23, 31, 0x88),
        addi(20, 0, 0x42),
        MNRET,
    )

    # --- M-mode Trap Handler at 0x600 (handles Trap 0 exec, Trap 1 store, Trap 2 NAPOT load) ---
    a.org(0x600)
    a.label("MTVEC")
    a.emit(
        csrrs(24, 0x342, 0),                # mcause
        csrrs(25, 0x341, 0),                # mepc
        csrrs(26, 0x343, 0),                # mtval
        addi(29, 0, 1),
    )
    a.beq_to(28, 0, "TRAP_0_EXEC")
    a.beq_to(28, 29, "TRAP_1_STORE")
    a.j_to("TRAP_2_LOAD")

    a.label("TRAP_0_EXEC")
    a.emit(
        sd(24, 31, 0x28),                   # [0x2028] = mcause (3)
        sd(25, 31, 0x30),                   # [0x2030] = mepc (TARGET_PC)
        sd(26, 31, 0x48),                   # [0x2048] = mtval (TARGET_PC)
        csrrs(27, 0x7A5, 0),
        sd(27, 31, 0x100),                  # [0x2100] = tcontrol inside trap (0x80: mpte=1, mte=0)
        csrrwi(0, 0x7A0, 0),
        csrrw(0, 0x7A1, 0),
        addi(28, 0, 1),
        MRET,
    )

    a.label("TRAP_1_STORE")
    a.emit(
        ld(27, 31, 0x40),
        sd(27, 31, 0x50),                   # [0x2050] = pre-commit [0x2040] (must be 0)
        sd(24, 31, 0x58),                   # [0x2058] = mcause (3)
        sd(26, 31, 0x60),                   # [0x2060] = mtval (0x2040)
        csrrwi(0, 0x7A0, 1),
        csrrw(0, 0x7A1, 0),
        addi(28, 0, 2),
        MRET,
    )

    a.label("TRAP_2_LOAD")
    a.emit(
        sd(24, 31, 0x110),                  # [0x2110] = mcause (3)
        sd(25, 31, 0x118),                  # [0x2118] = mepc (LOAD_HIT_PC)
        sd(26, 31, 0x120),                  # [0x2120] = mtval (0x2098)
        csrrwi(0, 0x7A0, 0),
        csrrw(0, 0x7A1, 0),
        addi(28, 0, 3),
        MRET,
    )
    assert a.pc <= 0x800, f"Trap handler overflowed into 0x800 (pc=0x{a.pc:x})"

    # --- Debug-launched Sdtrig routines at 0x800..0xBFF ---
    # 1. dmode=1 write protection from M-mode + action=1 Debug Mode entry
    a.org(0x800)
    a.label("T_DMODE_ENTRY")
    a.emit(
        csrrwi(0, 0x7A0, 0),
        csrrw(0, 0x7A1, 0),                 # attempt overwrite of dmode=1 tdata1 -> ignored
        csrrw(0, 0x7A2, 0),                 # attempt overwrite of dmode=1 tdata2 -> ignored
        csrrw(0, 0x7A3, 0),                 # attempt overwrite of dmode=1 tdata3 -> ignored
        csrrwi(0, 0x7A0, 2),
        addi(5, 0, 0xD),                    # (6 << 1) | 1 -> type=6, dmode=1
        slli(5, 5, 59),
        ori(5, 5, 0x44),
        csrrw(0, 0x7A1, 5),                 # M-mode cannot set dmode=1 on slot 2
        csrrs(13, 0x7A1, 0),                # x13 bit 59 must be 0
        addi(14, 0, 0),
    )
    a.label("T_DMODE_TARGET")
    a.emit(
        addi(14, 0, 0x55),                  # halts BEFORE executing!
        jal(0, 0),
    )

    # 2. mcontrol6 size=5 (64-bit) store watchpoint with action=1
    a.org(0x840)
    a.label("T_SIZE_ENTRY")
    a.emit(
        lui(7, 0xAA55A),
        ori(7, 7, 0x555),
        addi(8, 0, 0x77),
        sw(7, 31, 0xB0),                    # 32-bit store to 0x20B0 -> must NOT trigger size=5
    )
    a.label("T_SIZE_SD_PC")
    a.emit(
        sd(8, 31, 0xB0),                    # 64-bit store to 0x20B0 -> halts BEFORE committing!
        jal(0, 0),
    )

    # 3. Chained mcontrol6 range watchpoint (GE 0x20C0 && LT 0x20D0, action=1)
    a.org(0x880)
    a.label("T_CHAIN_ENTRY")
    a.emit(
        addi(7, 0, 0x11),
        sd(7, 31, 0xB8),                    # 0x20B8 < 0x20C0 -> no trigger
        addi(7, 0, 0x22),
        sd(7, 31, 0xD0),                    # 0x20D0 >= 0x20D0 -> no trigger
        addi(7, 0, 0x33),
    )
    a.label("T_CHAIN_HIT_PC")
    a.emit(
        sd(7, 31, 0xC8),                    # 0x20C0 <= 0x20C8 < 0x20D0 -> halts BEFORE committing!
        jal(0, 0),
    )

    # 4. Non-debug chain=1 into dmode=1 slot 1 must be blocked
    a.org(0x8C0)
    a.label("T_NOCHAIN_ENTRY")
    a.emit(
        csrrwi(0, 0x7A0, 0),
        csrrw(0, 0x7A2, 0),                 # tdata2 = 0 (won't match T_NOCHAIN_TARGET)
        addi(5, 0, 6),
        slli(5, 5, 60),
        addi(6, 0, 1),
        slli(6, 6, 11),                     # chain = 1 (bit 11)
        or_(5, 5, 6),
        ori(5, 5, 0x44),                    # dmode=0, m=1, exec=1
        csrrw(0, 0x7A1, 5),                 # must force chain=0 when slot 1 has dmode=1
        csrrs(13, 0x7A1, 0),                # x13 bit 11 must be 0
    )
    a.label("T_NOCHAIN_TARGET")
    a.emit(
        addi(19, 0, 0x88),
        jal(0, 0),
    )

    # 5. icount (count=3, action=1)
    a.org(0x900)
    a.label("T_ICOUNT_ENTRY")
    a.emit(
        addi(16, 0, 1),
        addi(16, 16, 2),
        addi(16, 16, 4),
        addi(16, 16, 8),
        addi(16, 16, 16),
        jal(0, 0),
    )

    # 6. icount action=0 with mte=0 gating (must NOT decrement)
    a.org(0x940)
    a.label("T_ICOUNT_GATE_ENTRY")
    a.emit(
        addi(14, 0, 1),
        addi(14, 14, 1),
        addi(14, 14, 1),
        addi(14, 14, 1),
        sd(14, 31, 0xD8),                   # [0x20D8] = 4
        jal(0, 0),
    )

    # 7. etrigger (cause=11 ecall, action=1)
    a.org(0x980)
    a.label("T_ECALL_ENTRY")
    a.emit(
        ECALL,
        jal(0, 0),
    )

    # 8. itrigger (cause=3 MSI) and dcsr.stepie loop
    a.org(0x9A0)
    a.label("T_IRQ_LOOP")
    a.emit(
        addi(17, 17, 1),
        addi(17, 17, 1),
        addi(17, 17, 1),
        jal(0, -12),
    )

    # 9. mcontext + tdata3 context matching
    a.org(0x9C0)
    a.label("T_MCTX_ENTRY")
    a.emit(
        addi(18, 0, 0),
    )
    a.label("T_MCTX_TARGET")
    a.emit(
        addi(18, 18, 0x42),
        sd(18, 31, 0xE0),                   # [0x20E0] = 0x42
        jal(0, 0),
    )

    return a.finish()


SUITE2_CPP = r"""// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <vector>
#include "VDitDahA3.h"
#include "verilated.h"

/* SYMBOLS_PLACEHOLDER */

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
  void write64(uint64_t a, uint64_t v) {
    for (int i = 0; i < 8; i++) ram[a + i] = uint8_t((v >> (i * 8)) & 0xFF);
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

  void halt_core(const char* ctx) {
    dut->debugCtrl_haltReq = 1;
    for (int k = 0; k < 400 && !dut->debugStatus_halted; k++) tick();
    if (!dut->debugStatus_halted) {
      std::fprintf(stderr, "Core failed to halt (%s)\n", ctx);
      std::exit(1);
    }
    dut->debugCtrl_haltReq = 0;
    tick();
  }

  void resume_core(const char* ctx) {
    dut->debugCtrl_resumeReq = 1;
    for (int k = 0; k < 20 && dut->debugStatus_halted; k++) tick();
    dut->debugCtrl_resumeReq = 0;
    if (dut->debugStatus_halted) {
      std::fprintf(stderr, "Core failed to resume (%s)\n", ctx);
      std::exit(1);
    }
  }

  void wait_debug_halt(const char* ctx, int max_ticks = 600) {
    for (int k = 0; k < max_ticks && !dut->debugStatus_halted; k++) tick();
    if (!dut->debugStatus_halted) {
      std::fprintf(stderr, "Timeout waiting for Debug Mode entry (%s)\n", ctx);
      std::exit(1);
    }
    for (int k = 0; k < 32; k++) tick();
  }

  void clear_all_triggers() {
    for (uint64_t s = 0; s < 4; s++) {
      dbg_write_reg(0x07a0, s);
      dbg_write_reg(0x07a1, 0xFULL << 60);
      dbg_write_reg(0x07a3, 0);
    }
    dbg_write_reg(0x07a8, 0); // mcontext = 0
  }

  void run_until_mem64(uint64_t entry_pc, uint64_t addr, uint64_t expected, const char* ctx) {
    dbg_write_reg(0x07b1, entry_pc);
    resume_core(ctx);
    for (int k = 0; k < 1200; k++) {
      tick();
      if (dut->debugStatus_halted) {
        std::fprintf(stderr, "Unexpected Debug Mode halt during %s (dpc=0x%llx)\n",
                     ctx, (unsigned long long)dbg_read_reg(0x07b1));
        std::exit(1);
      }
      if (read64(addr) == expected) break;
    }
    if (read64(addr) != expected) {
      std::fprintf(stderr, "Routine %s did not write 0x%llx to 0x%llx (got 0x%llx)\n",
                   ctx, (unsigned long long)expected, (unsigned long long)addr,
                   (unsigned long long)read64(addr));
      std::exit(1);
    }
    halt_core(ctx);
  }
};

static void check2(bool cond, const char* msg) {
  if (!cond) {
    std::fprintf(stderr, "Suite 2 FAIL: %s\n", msg);
    std::exit(1);
  }
}

static void load_program(CoreHarness& h) {
  /* PROGRAM_INIT_PLACEHOLDER */
  // Pre-seed NAPOT load watchpoint & size=5 store watchpoint data
  h.write64(0x2090ULL, 0x1111222233334444ULL);
  h.write64(0x2098ULL, 0x2222333344445555ULL);
  h.write64(0x20A0ULL, 0x3333444455556666ULL);
  h.write64(0x20B0ULL, 0x1122334455667788ULL);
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

  for (int step = 0; step < 30000; step++) {
    h.tick();
    uint32_t cmd = h.read32(0x2008);

    // 1. Test Q-Channel DENY while core is actively running
    if (!did_qdeny && h.read32(0x2000) == 0xA3000001u) {
      dut.qChannel_qreqn = 0;
      for (int k = 0; k < 6 && !dut.qChannel_qdeny; k++) h.tick();
      check2(dut.qChannel_qdeny && dut.qChannel_qacceptn, "Q-Channel did not DENY while active");
      dut.qChannel_qreqn = 1;
      for (int k = 0; k < 4 && dut.qChannel_qdeny; k++) h.tick();
      check2(!dut.qChannel_qdeny, "Q-Channel did not clear qdeny after qreqn=1");
      did_qdeny = true;
    }

    // 2. Pulse RNMI for 1 cycle when requested by firmware
    if (!did_rnmi && cmd == 2u) {
      dut.rnmi = 1;
      h.tick();
      dut.rnmi = 0;
      did_rnmi = true;
    }

    // 3. Debug Mode halt, abstract GPR/CSR, single-step, stepie, and full Sdtrig action=1 suite
    if (!did_debug && cmd == 4u) {
      h.halt_core("cmd4");

      // Abstract GPR write & readback (x11 = 0x100b)
      h.dbg_write_reg(0x100b, 0x1122334455667788ULL);
      check2(h.dbg_read_reg(0x100b) == 0x1122334455667788ULL, "Abstract GPR x11 mismatch");

      // Abstract CSR dscratch0 (0x7b2) write & readback
      h.dbg_write_reg(0x07b2, 0xABCD1234567890EFULL);
      check2(h.dbg_read_reg(0x07b2) == 0xABCD1234567890EFULL, "Abstract CSR dscratch0 mismatch");

      // Single-step test: record dpc0, set dcsr.step=1, resume, verify re-halt with cause=4 and dpc != dpc0
      uint64_t dpc0 = h.dbg_read_reg(0x07b1);
      uint64_t dcsr0 = h.dbg_read_reg(0x07b0);
      h.dbg_write_reg(0x07b0, dcsr0 | 0x4ULL); // step=1
      h.resume_core("single-step");
      h.wait_debug_halt("single-step");
      uint64_t dpc1 = h.dbg_read_reg(0x07b1);
      uint64_t dcsr1 = h.dbg_read_reg(0x07b0);
      check2(((dcsr1 >> 6) & 7ULL) == 4ULL && dpc1 != dpc0, "Single-step cause/dpc mismatch");
      h.dbg_write_reg(0x07b0, dcsr1 & ~0x4ULL);
      uint64_t saved_dpc = dpc1;

      // 3a. dmode=1 write protection from M-mode + action=1 Debug Mode entry (even with mte=0)
      h.clear_all_triggers();
      h.dbg_write_reg(0x07a0, 0);
      h.dbg_write_reg(0x07a2, SYM_T_DMODE_TARGET);
      h.dbg_write_reg(0x07a1, (6ULL << 60) | (1ULL << 59) | (1ULL << 12) | 0x44ULL);
      h.dbg_write_reg(0x07a5, 0); // tcontrol.mte = 0
      h.dbg_write_reg(0x07b1, SYM_T_DMODE_ENTRY);
      h.resume_core("T_DMODE");
      h.wait_debug_halt("T_DMODE");
      check2(((h.dbg_read_reg(0x07b0) >> 6) & 7ULL) == 2ULL, "T_DMODE expected dcsr.cause=2");
      check2(h.dbg_read_reg(0x07b1) == SYM_T_DMODE_TARGET, "T_DMODE expected precise dpc");
      h.dbg_write_reg(0x07a0, 0);
      uint64_t td1_dm = h.dbg_read_reg(0x07a1);
      check2(((td1_dm >> 59) & 1ULL) == 1ULL && ((td1_dm >> 22) & 1ULL) == 1ULL,
             "T_DMODE slot 0 must retain dmode=1 and set hit0=1");
      check2(h.dbg_read_reg(0x07a2) == SYM_T_DMODE_TARGET, "T_DMODE slot 0 tdata2 overwritten by M-mode");
      check2(((h.dbg_read_reg(0x100d) >> 59) & 1ULL) == 0ULL, "T_DMODE M-mode set dmode=1 on slot 2");
      check2(h.dbg_read_reg(0x100e) == 0ULL, "T_DMODE executed target insn before halting");

      // 3b. mcontrol6 size=5 (64-bit) store watchpoint action=1 (sw ignored, sd halts before commit)
      h.clear_all_triggers();
      h.dbg_write_reg(0x07a0, 0);
      h.dbg_write_reg(0x07a2, 0x20B0ULL);
      h.dbg_write_reg(0x07a1, (6ULL << 60) | (1ULL << 59) | (5ULL << 16) | (1ULL << 12) | 0x42ULL);
      check2(((h.dbg_read_reg(0x07a1) >> 16) & 0xFULL) == 5ULL, "T_SIZE mcontrol6 size=5 readback mismatch");
      h.dbg_write_reg(0x07b1, SYM_T_SIZE_ENTRY);
      h.resume_core("T_SIZE");
      h.wait_debug_halt("T_SIZE");
      check2(((h.dbg_read_reg(0x07b0) >> 6) & 7ULL) == 2ULL, "T_SIZE expected dcsr.cause=2");
      check2(h.dbg_read_reg(0x07b1) == SYM_T_SIZE_SD_PC, "T_SIZE must fire on sd, not sw");
      check2(h.read64(0x20B0ULL) == 0x11223344AA55A555ULL,
             "T_SIZE sw must commit while sd must halt before committing");

      // 3c. Chained mcontrol6 range watchpoint (slot 0 GE 0x20C0 chain=1 -> slot 1 LT 0x20D0 action=1)
      h.clear_all_triggers();
      h.dbg_write_reg(0x07a0, 1);
      h.dbg_write_reg(0x07a2, 0x20D0ULL);
      h.dbg_write_reg(0x07a1, (6ULL << 60) | (1ULL << 59) | (1ULL << 12) | (3ULL << 7) | 0x42ULL);
      h.dbg_write_reg(0x07a0, 0);
      h.dbg_write_reg(0x07a2, 0x20C0ULL);
      h.dbg_write_reg(0x07a1, (6ULL << 60) | (1ULL << 59) | (1ULL << 11) | (2ULL << 7) | 0x42ULL);
      h.dbg_write_reg(0x07b1, SYM_T_CHAIN_ENTRY);
      h.resume_core("T_CHAIN");
      h.wait_debug_halt("T_CHAIN");
      check2(((h.dbg_read_reg(0x07b0) >> 6) & 7ULL) == 2ULL, "T_CHAIN expected dcsr.cause=2");
      check2(h.dbg_read_reg(0x07b1) == SYM_T_CHAIN_HIT_PC, "T_CHAIN expected precise dpc");
      if (!(h.read64(0x20B8ULL) == 0x11ULL && h.read64(0x20D0ULL) == 0x22ULL &&
            h.read64(0x20C8ULL) == 0ULL)) {
        std::fprintf(stderr, "T_CHAIN mem: [20B8]=0x%llx [20D0]=0x%llx [20C8]=0x%llx\n",
                     (unsigned long long)h.read64(0x20B8ULL),
                     (unsigned long long)h.read64(0x20D0ULL),
                     (unsigned long long)h.read64(0x20C8ULL));
      }
      check2(h.read64(0x20B8ULL) == 0x11ULL && h.read64(0x20D0ULL) == 0x22ULL &&
             h.read64(0x20C8ULL) == 0ULL, "T_CHAIN range filter or pre-commit check failed");
      h.dbg_write_reg(0x07a0, 0);
      check2(((h.dbg_read_reg(0x07a1) >> 22) & 1ULL) == 1ULL, "T_CHAIN slot 0 hit0 not set");
      h.dbg_write_reg(0x07a0, 1);
      check2(((h.dbg_read_reg(0x07a1) >> 22) & 1ULL) == 1ULL, "T_CHAIN slot 1 hit0 not set");

      // 3d. Non-debug chain=1 into dmode=1 slot 1 must be blocked
      h.clear_all_triggers();
      h.dbg_write_reg(0x07a0, 1);
      h.dbg_write_reg(0x07a2, SYM_T_NOCHAIN_TARGET);
      h.dbg_write_reg(0x07a1, (6ULL << 60) | (1ULL << 59) | (1ULL << 12) | 0x44ULL);
      h.dbg_write_reg(0x07b1, SYM_T_NOCHAIN_ENTRY);
      h.resume_core("T_NOCHAIN");
      h.wait_debug_halt("T_NOCHAIN");
      check2(((h.dbg_read_reg(0x07b0) >> 6) & 7ULL) == 2ULL, "T_NOCHAIN slot 1 failed to fire");
      check2(h.dbg_read_reg(0x07b1) == SYM_T_NOCHAIN_TARGET, "T_NOCHAIN dpc mismatch");
      check2(((h.dbg_read_reg(0x100d) >> 11) & 1ULL) == 0ULL, "T_NOCHAIN slot 0 chain bit not forced 0");

      // 3e. icount (type=3, count=3, dmode=1, m=1, action=1)
      h.clear_all_triggers();
      h.dbg_write_reg(0x07a0, 0);
      h.dbg_write_reg(0x07a1, (3ULL << 60) | (1ULL << 59) | (3ULL << 10) | (1ULL << 9) | 1ULL);
      h.dbg_write_reg(0x07b1, SYM_T_ICOUNT_ENTRY);
      h.resume_core("T_ICOUNT");
      h.wait_debug_halt("T_ICOUNT");
      check2(((h.dbg_read_reg(0x07b0) >> 6) & 7ULL) == 2ULL, "T_ICOUNT expected dcsr.cause=2");
      check2(h.dbg_read_reg(0x07b1) == SYM_T_ICOUNT_ENTRY + 12ULL, "T_ICOUNT expected dpc=+12");
      check2(h.dbg_read_reg(0x1010) == 7ULL, "T_ICOUNT must retire exactly 3 addis (x16=7)");
      uint64_t ic_td1 = h.dbg_read_reg(0x07a1);
      check2(((ic_td1 >> 10) & 0x3FFFULL) == 0ULL && ((ic_td1 >> 24) & 1ULL) == 1ULL,
             "T_ICOUNT expected count=0 and hit=1");

      // 3f. icount action=0 with mte=0 in M-mode must NOT decrement
      h.clear_all_triggers();
      h.dbg_write_reg(0x07a0, 0);
      h.dbg_write_reg(0x07a1, (3ULL << 60) | (2ULL << 10) | (1ULL << 9)); // dmode=0, count=2, m=1, action=0
      h.dbg_write_reg(0x07a5, 0); // mte=0
      h.run_until_mem64(SYM_T_ICOUNT_GATE_ENTRY, 0x20D8ULL, 4ULL, "T_ICOUNT_GATE");
      h.dbg_write_reg(0x07a0, 0);
      check2(((h.dbg_read_reg(0x07a1) >> 10) & 0x3FFFULL) == 2ULL,
             "T_ICOUNT_GATE decremented despite mte=0 in M-mode");

      // 3g. etrigger (type=5, cause=11 ecall, dmode=1, m=1, action=1)
      h.clear_all_triggers();
      h.dbg_write_reg(0x07a0, 0);
      h.dbg_write_reg(0x07a2, 1ULL << 11);
      h.dbg_write_reg(0x07a1, (5ULL << 60) | (1ULL << 59) | (1ULL << 9) | 1ULL);
      h.dbg_write_reg(0x07b1, SYM_T_ECALL_ENTRY);
      h.resume_core("T_ETRIGGER");
      h.wait_debug_halt("T_ETRIGGER");
      check2(((h.dbg_read_reg(0x07b0) >> 6) & 7ULL) == 2ULL, "T_ETRIGGER expected dcsr.cause=2");
      check2(h.dbg_read_reg(0x07b1) == SYM_MTVEC, "T_ETRIGGER expected dpc == mtvec");
      check2(h.dbg_read_reg(0x0342) == 11ULL && h.dbg_read_reg(0x0341) == SYM_T_ECALL_ENTRY,
             "T_ETRIGGER mcause/mepc mismatch");
      h.dbg_write_reg(0x07a0, 0);
      check2(((h.dbg_read_reg(0x07a1) >> 58) & 1ULL) == 1ULL, "T_ETRIGGER hit bit not set");

      // 3h. itrigger (type=4, cause=3 MSI, dmode=1, m=1, action=1)
      h.clear_all_triggers();
      h.dbg_write_reg(0x07a0, 0);
      h.dbg_write_reg(0x07a2, 1ULL << 3);
      h.dbg_write_reg(0x07a1, (4ULL << 60) | (1ULL << 59) | (1ULL << 9) | 1ULL);
      h.dbg_write_reg(0x0304, 0x8ULL); // mie.MSIE = 1
      h.dbg_write_reg(0x0300, 0x8ULL); // mstatus.MIE = 1
      h.dbg_write_reg(0x07b1, SYM_T_IRQ_LOOP);
      dut.irqSoftware = 1;
      h.resume_core("T_ITRIGGER");
      h.wait_debug_halt("T_ITRIGGER");
      dut.irqSoftware = 0;
      check2(((h.dbg_read_reg(0x07b0) >> 6) & 7ULL) == 2ULL, "T_ITRIGGER expected dcsr.cause=2");
      check2(h.dbg_read_reg(0x07b1) == SYM_MTVEC, "T_ITRIGGER expected dpc == mtvec");
      check2(h.dbg_read_reg(0x0342) == ((1ULL << 63) | 3ULL), "T_ITRIGGER mcause mismatch");
      h.dbg_write_reg(0x07a0, 0);
      check2(((h.dbg_read_reg(0x07a1) >> 58) & 1ULL) == 1ULL, "T_ITRIGGER hit bit not set");

      // 3i. mcontext + tdata3 context matching (mismatch skips, match halts)
      h.clear_all_triggers();
      h.dbg_write_reg(0x0304, 0);
      h.dbg_write_reg(0x0300, 0);
      h.dbg_write_reg(0x07a0, 0);
      h.dbg_write_reg(0x07a2, SYM_T_MCTX_TARGET);
      h.dbg_write_reg(0x07a3, (0x55ULL << 51) | (1ULL << 50)); // mselect=1, mvalue=0x55
      h.dbg_write_reg(0x07a1, (6ULL << 60) | (1ULL << 59) | (1ULL << 12) | 0x44ULL);
      h.dbg_write_reg(0x07a8, 0x11ULL); // mismatch
      h.run_until_mem64(SYM_T_MCTX_ENTRY, 0x20E0ULL, 0x42ULL, "T_MCTX_NOMATCH");
      h.dbg_write_reg(0x07a8, 0x55ULL); // match
      h.dbg_write_reg(0x07b1, SYM_T_MCTX_ENTRY);
      h.resume_core("T_MCTX_MATCH");
      h.wait_debug_halt("T_MCTX_MATCH");
      check2(((h.dbg_read_reg(0x07b0) >> 6) & 7ULL) == 2ULL &&
             h.dbg_read_reg(0x07b1) == SYM_T_MCTX_TARGET, "T_MCTX match halt mismatch");

      // 3j. dcsr.stepie=0 (masks IRQ during step) vs stepie=1 (takes IRQ during step)
      h.clear_all_triggers();
      h.dbg_write_reg(0x0304, 0x8ULL); // mie.MSIE = 1
      h.dbg_write_reg(0x0300, 0x8ULL); // mstatus.MIE = 1
      h.dbg_write_reg(0x07b1, SYM_T_IRQ_LOOP);
      dut.irqSoftware = 1;
      uint64_t dc_s = h.dbg_read_reg(0x07b0);
      h.dbg_write_reg(0x07b0, (dc_s & ~0x800ULL) | 0x4ULL); // step=1, stepie=0
      h.resume_core("STEPIE0");
      h.wait_debug_halt("STEPIE0");
      check2(h.dbg_read_reg(0x07b1) == SYM_T_IRQ_LOOP + 4ULL, "stepie=0 must mask IRQ during step");
      h.dbg_write_reg(0x07b0, dc_s | 0x804ULL); // step=1, stepie=1
      h.resume_core("STEPIE1");
      h.wait_debug_halt("STEPIE1");
      check2(h.dbg_read_reg(0x07b1) == SYM_MTVEC && ((h.dbg_read_reg(0x07b0) >> 6) & 7ULL) == 4ULL,
             "stepie=1 must take IRQ and halt at mtvec with cause=4");
      dut.irqSoftware = 0;

      // Restore clean state and resume main program at saved_dpc
      h.clear_all_triggers();
      h.dbg_write_reg(0x0304, 0);
      h.dbg_write_reg(0x0300, 0);
      h.dbg_write_reg(0x07a5, 0);
      h.dbg_write_reg(0x07b0, (h.dbg_read_reg(0x07b0) & ~0x804ULL) | 0x3ULL);
      h.dbg_write_reg(0x07b1, saved_dpc);
      h.resume_core("resume-main");
      check2(!dut.debugStatus_halted && dut.debugStatus_running, "Core failed to resume main");
      did_debug = true;
    }

    // 4. WFI sleep + Q-Channel quiesce + DFT clock bypass + wake via irqExternalM
    if (!did_wfi_qch && cmd == 5u && dut.coreSleeping) {
      for (int k = 0; k < 32 && dut.qChannel_qactive; k++) h.tick();
      dut.qChannel_qreqn = 0;
      for (int k = 0; k < 16 && dut.qChannel_qacceptn; k++) h.tick();
      check2(!dut.qChannel_qacceptn && !dut.qChannel_qdeny && dut.qChannel_clockGateEn,
             "Q-Channel failed to enter Q_STOPPED");
      dut.dft_dftClockBypass = 1;
      dut.eval();
      check2(!dut.qChannel_clockGateEn, "DFT clock bypass failed to force clockGateEn=0");
      dut.dft_dftClockBypass = 0;
      dut.eval();
      check2(dut.qChannel_clockGateEn, "clockGateEn did not restore after clearing dftClockBypass");
      dut.qChannel_qreqn = 1;
      for (int k = 0; k < 8 && !dut.qChannel_qacceptn; k++) h.tick();
      check2(dut.qChannel_qacceptn && !dut.qChannel_clockGateEn, "Q-Channel failed to wake");
      dut.irqExternalM = 1;
      for (int k = 0; k < 32 && dut.coreSleeping; k++) h.tick();
      dut.irqExternalM = 0;
      check2(!dut.coreSleeping, "Core failed to wake from WFI on irqExternalM");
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

  check2(did_rnmi && did_qdeny && did_debug && did_wfi_qch, "Not all Suite 2 checks ran");
  check2((h.read64(0x2010) & 8ULL) == 0 && (h.read64(0x2080) >> 63) == 1ULL &&
         (h.read64(0x2018) & 8ULL) == 8ULL, "Smrnmi check failed");
  check2(h.read64(0x2020) == 0x0100807cULL, "tinfo mismatch");
  check2(h.read64(0x2130) == 3ULL, "tselect OOB write was not ignored");
  check2(h.read64(0x2028) == 3ULL && h.read64(0x2030) == SYM_TARGET_PC &&
         h.read64(0x2048) == SYM_TARGET_PC && h.read64(0x2038) == 7ULL, "Sdtrig PC execute failed");
  check2(h.read64(0x2100) == 0x80ULL && h.read64(0x2108) == 0x88ULL,
         "tcontrol mpte/mte save/restore failed");
  check2(h.read64(0x2050) == 0ULL && h.read64(0x2058) == 3ULL &&
         h.read64(0x2060) == 0x2040ULL && h.read64(0x2040) == 0x5AULL, "Sdtrig store watchpoint failed");
  check2(h.read64(0x2110) == 3ULL && h.read64(0x2118) == SYM_LOAD_HIT_PC &&
         h.read64(0x2120) == 0x2098ULL && h.read64(0x2128) == 0x2222333344445555ULL,
         "Sdtrig NAPOT load watchpoint failed");
  check2(h.read64(0x2070) == 0x1122334455667788ULL, "Debug x11 visibility failed");

  std::printf("PASS Suite 2 (%llu cycles): strap=0x200 Smrnmi=OK Sdtrig(exec/store/load-NAPOT/size/chain/dmode/icount/etrigger/itrigger/mcontext)=OK Debug(step+stepie+reg)=OK WFI+QCh+DFT=OK\n",
              (unsigned long long)h.cycles);
  return 0;
}
"""


# ---------------------------------------------------------------------------
# Suite 4: 2-Core DitDahA3Cluster (CHI-E SYSCOREQ/SYSCOACK + perHartReset)
# ---------------------------------------------------------------------------
SUITE4_DRAM_BASE = 0x8000_0000
SUITE4_MMIO_BASE = 0x1000_0000
SUITE4_STRAP_PC = 0x8000_0200


def build_suite4_program() -> dict[int, int]:
    """Assemble 2-hart firmware exercising perHartReset isolation + CHI-E SYSCOREQ/SYSCOACK."""
    a = MiniAsm()

    # Poison at 0x8000_0000 to verify resetVectorStrap=0x8000_0200
    a.org(SUITE4_DRAM_BASE)
    a.emit(0x0000_0000)

    # Entry at resetVectorStrap = 0x8000_0200
    # x30 = 0x1000_0000 (uncached MMIO mailbox)
    # x31 = 0x8000_4000 (shared cacheable DRAM lines, 64B-spaced)
    a.org(SUITE4_STRAP_PC)
    a.emit(
        lui(30, 0x10000),                   # x30 = 0x1000_0000
        addi(31, 0, 1),
        slli(31, 31, 31),                   # x31 = 0x0000_0000_8000_0000
        lui(1, 0x4),
        or_(31, 31, 1),                     # x31 = 0x0000_0000_8000_4000
        csrrs(2, 0xF14, 0),                 # x2 = mhartid
    )
    a.bne_to(2, 0, "HART1_ENTRY")

    # --- Hart 0 ---
    a.emit(
        lui(3, 0xA3000),
        ori(3, 3, 0x010),
        sw(3, 30, 0x00),                    # MMIO[0x00] = 0xA3000010 (Hart 0 boot marker)
    )
    a.label("H0_WAIT_H1_B1")
    a.emit(
        ld(4, 31, 0x00),                    # poll shared DRAM h1_stage == 1
        addi(5, 0, 1),
    )
    a.bne_to(4, 5, "H0_WAIT_H1_B1")
    a.emit(
        FENCE_RW,
        ld(4, 31, 0x40),                    # read Hart 1's payload (0x11110001) -> pulls into Shared
        lui(5, 0x11110),
        ori(5, 5, 0x001),
    )
    a.bne_to(4, 5, "H0_FAIL")
    a.emit(
        addi(10, 0, 0),                     # x10 = live counter while Hart 1 is held in perHartReset
        addi(4, 0, 1),
        sw(4, 30, 0x08),                    # MMIO[0x08] = 1 -> TB asserts perHartReset[1]=1
    )
    a.label("H0_ALIVE_LOOP")
    a.emit(
        addi(10, 10, 1),
        sd(10, 31, 0x40),                   # invalidates Hart 1's L2 copy (exercises autoInvPend!)
        FENCE_RW,
        sd(10, 30, 0x18),                   # publish live progress to MMIO[0x18]
        ld(4, 30, 0x10),                    # poll MMIO[0x10] tb_release_h0
    )
    a.beq_to(4, 0, "H0_ALIVE_LOOP")

    a.emit(
        FENCE_RW,
        addi(4, 0, 1),
        sd(4, 30, 0x28),                    # MMIO[0x28] = 1 -> loop done; TB releases perHartReset[1]=0
    )
    a.label("H0_WAIT_H1_B2")
    a.emit(
        ld(4, 31, 0x00),                    # poll h1_stage == 2 (Hart 1 rebooted cleanly!)
        addi(5, 0, 2),
    )
    a.bne_to(4, 5, "H0_WAIT_H1_B2")
    a.emit(
        FENCE_RW,
        ld(4, 31, 0x80),                    # read h1_echo == x10
    )
    a.bne_to(4, 10, "H0_FAIL")

    # Arm mie.MEIE (mstatus.MIE=0), signal cmd=2, sleep in WFI for CHI SYSCOREQ/SYSCOACK cycle
    a.emit(
        addi(6, 0, 1),
        slli(6, 6, 11),
        csrrw(0, 0x304, 6),                 # mie = MEIE
        addi(4, 0, 2),
        sw(4, 30, 0x08),                    # MMIO[0x08] = 2 -> TB runs CHI SYSCOREQ/SYSCOACK disconnect/reconnect
        WFI,
        # Post-reconnect coherent exchange with Hart 1 (verifies snoops resume cleanly)
        lui(6, 0x12340),
        ori(6, 6, 0x002),
        sd(6, 31, 0xC0),                    # [0x8000_40C0] = 0x12340002
        FENCE_RW,
    )
    a.label("H0_WAIT_POST")
    a.emit(
        ld(4, 31, 0x100),                   # poll [0x8000_4100] == 0x12340003
        lui(5, 0x12340),
        ori(5, 5, 0x003),
    )
    a.bne_to(4, 5, "H0_WAIT_POST")
    a.emit(
        lui(9, 0x600DA),
        ori(9, 9, 0x3C4),
        sw(9, 30, 0xF0),                    # MMIO[0xF0] = 0x600DA3C4 (PASS)
        jal(0, 0),
    )

    a.label("H0_FAIL")
    a.emit(
        lui(9, 0xBAD00),
        ori(9, 9, 0x001),
        sw(9, 30, 0xF0),
        jal(0, 0),
    )

    # --- Hart 1 ---
    a.label("HART1_ENTRY")
    a.emit(
        ld(4, 30, 0x20),                    # persistent MMIO[0x20] boot counter
        addi(4, 4, 1),
        sd(4, 30, 0x20),
        addi(5, 0, 1),
    )
    a.bne_to(4, 5, "HART1_BOOT2")
    # First boot: write shared payload & h1_stage=1, then park cleanly in WFI for perHartReset[1]
    a.emit(
        lui(6, 0x11110),
        ori(6, 6, 0x001),
        sd(6, 31, 0x40),
        FENCE_RW,
        addi(6, 0, 1),
        sd(6, 31, 0x00),
        FENCE_RW,
        csrrw(0, 0x304, 0),                 # mie = 0
        WFI,
        jal(0, -4),
    )

    # Second boot (after independent perHartReset[1] release):
    a.label("HART1_BOOT2")
    a.emit(
        ld(6, 31, 0x40),                    # coherently read Hart 0's counter updated during Hart 1 reset
        sd(6, 31, 0x80),                    # echo to [0x8000_4080]
        FENCE_RW,
        addi(6, 0, 2),
        sd(6, 31, 0x00),                    # h1_stage = 2
        FENCE_RW,
        addi(6, 0, 1),
        slli(6, 6, 11),
        csrrw(0, 0x304, 6),                 # mie = MEIE
        WFI,                                # sleep for CHI SYSCOREQ/SYSCOACK disconnect/reconnect
    )
    a.label("H1_WAIT_POST")
    a.emit(
        ld(4, 31, 0xC0),
        lui(5, 0x12340),
        ori(5, 5, 0x002),
    )
    a.bne_to(4, 5, "H1_WAIT_POST")
    a.emit(
        lui(6, 0x12340),
        ori(6, 6, 0x003),
        sd(6, 31, 0x100),
        FENCE_RW,
        csrrw(0, 0x304, 0),
        WFI,
        jal(0, -4),
    )

    words, _ = a.finish()
    return words


SUITE4_CPP = r"""// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <deque>
#include <vector>
#include "VDitDahA3Cluster.h"
#include "verilated.h"

namespace {

constexpr uint64_t DRAM_BASE = 0x80000000ULL;
constexpr uint64_t DRAM_SIZE = 0x00040000ULL;
constexpr uint64_t MMIO_BASE = 0x10000000ULL;
constexpr uint64_t MMIO_SIZE = 0x00010000ULL;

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

struct ClusterHarness {
  VDitDahA3Cluster dut;
  std::vector<uint8_t> dram;
  std::vector<uint8_t> mmio;
  std::deque<AxiRdReq> rd_q;
  std::deque<AxiWrReq> wr_q;
  std::deque<uint8_t> b_q;
  uint64_t cycles = 0;
  uint64_t gated_cycles = 0;

  ClusterHarness() : dram(DRAM_SIZE, 0), mmio(MMIO_SIZE, 0) {}

  void write32_dram(uint64_t addr, uint32_t v) {
    uint64_t off = addr - DRAM_BASE;
    for (int i = 0; i < 4; i++) dram[off + i] = uint8_t((v >> (i * 8)) & 0xFF);
  }
  uint32_t read32_mmio(uint64_t off) const {
    uint32_t v = 0;
    for (int i = 0; i < 4; i++) v |= uint32_t(mmio[off + i]) << (i * 8);
    return v;
  }
  uint64_t read64_mmio(uint64_t off) const {
    uint64_t v = 0;
    for (int i = 0; i < 8; i++) v |= uint64_t(mmio[off + i]) << (i * 8);
    return v;
  }
  void write64_mmio(uint64_t off, uint64_t v) {
    for (int i = 0; i < 8; i++) mmio[off + i] = uint8_t((v >> (i * 8)) & 0xFF);
  }

  void init_pins() {
    dut.clock = 0;
    dut.alwaysOnClock = 0;
    dut.reset = 1;
    dut.irqExternalM = 0;
    dut.irqExternalS = 0;
    dut.resetVectorStrap = 0x80000200ULL;
    dut.perHartReset = 0;
    dut.qChannel_qreqn = 1;
    dut.qChannel_l2FlushDone = 0;
    dut.dft_dftScanEnable = 0;
    dut.dft_dftClockBypass = 0;
    dut.dft_dftResetBypass = 0;
    dut.dft_dftMbistMode = 0;
    dut.axi_ar_ready = 0;
    dut.axi_r_valid = 0;
    dut.axi_r_bits_id = 0;
    for (int i = 0; i < 4; i++) dut.axi_r_bits_data[i] = 0;
    dut.axi_r_bits_resp = 0;
    dut.axi_r_bits_last = 0;
    dut.axi_aw_ready = 0;
    dut.axi_w_ready = 0;
    dut.axi_b_valid = 0;
    dut.axi_b_bits_id = 0;
    dut.axi_b_bits_resp = 0;
    dut.eval();
  }

  void tick() {
    dut.axi_ar_ready = (rd_q.size() < 8) ? 1 : 0;
    dut.axi_aw_ready = (wr_q.size() < 8) ? 1 : 0;
    dut.axi_w_ready  = (!wr_q.empty() && b_q.size() < 8) ? 1 : 0;

    if (!rd_q.empty()) {
      const auto& r = rd_q.front();
      uint64_t beat_addr = (r.addr & ~15ULL) + uint64_t(r.beat) * 16ULL;
      uint32_t w[4] = {0, 0, 0, 0};
      uint8_t resp = 0;
      if (beat_addr >= DRAM_BASE && beat_addr + 16 <= DRAM_BASE + DRAM_SIZE) {
        std::memcpy(w, &dram[beat_addr - DRAM_BASE], 16);
      } else if (beat_addr >= MMIO_BASE && beat_addr + 16 <= MMIO_BASE + MMIO_SIZE) {
        std::memcpy(w, &mmio[beat_addr - MMIO_BASE], 16);
      } else {
        resp = 2;
      }
      dut.axi_r_valid = 1;
      dut.axi_r_bits_id = r.id;
      for (int i = 0; i < 4; i++) dut.axi_r_bits_data[i] = w[i];
      dut.axi_r_bits_resp = resp;
      dut.axi_r_bits_last = (r.beat == r.len) ? 1 : 0;
    } else {
      dut.axi_r_valid = 0;
      dut.axi_r_bits_id = 0;
      for (int i = 0; i < 4; i++) dut.axi_r_bits_data[i] = 0;
      dut.axi_r_bits_resp = 0;
      dut.axi_r_bits_last = 0;
    }

    if (!b_q.empty()) {
      dut.axi_b_valid = 1;
      dut.axi_b_bits_id = b_q.front();
      dut.axi_b_bits_resp = 0;
    } else {
      dut.axi_b_valid = 0;
      dut.axi_b_bits_id = 0;
      dut.axi_b_bits_resp = 0;
    }

    dut.clock = 0;
    dut.alwaysOnClock = 0;
    dut.eval();

    bool clk_en = !dut.qChannel_clockGateEn;
    bool ar_fire = clk_en && dut.axi_ar_valid && dut.axi_ar_ready;
    bool r_fire  = clk_en && dut.axi_r_valid && dut.axi_r_ready;
    bool aw_fire = clk_en && dut.axi_aw_valid && dut.axi_aw_ready;
    bool w_fire  = clk_en && dut.axi_w_valid && dut.axi_w_ready;
    bool b_fire  = clk_en && dut.axi_b_valid && dut.axi_b_ready;

    uint8_t ar_id = dut.axi_ar_bits_id;
    uint64_t ar_addr = dut.axi_ar_bits_addr;
    uint8_t ar_len = dut.axi_ar_bits_len;
    uint8_t ar_size = dut.axi_ar_bits_size;
    uint8_t aw_id = dut.axi_aw_bits_id;
    uint64_t aw_addr = dut.axi_aw_bits_addr;
    uint8_t aw_len = dut.axi_aw_bits_len;
    uint8_t aw_size = dut.axi_aw_bits_size;
    uint32_t wdata[4];
    for (int i = 0; i < 4; i++) wdata[i] = dut.axi_w_bits_data[i];
    uint16_t wstrb = dut.axi_w_bits_strb;
    bool wlast = dut.axi_w_bits_last;

    dut.alwaysOnClock = 1;
    dut.clock = clk_en ? 1 : 0;
    dut.eval();
    cycles++;
    if (!clk_en) gated_cycles++;

    if (clk_en) {
      if (r_fire) {
        if (rd_q.front().beat == rd_q.front().len) rd_q.pop_front();
        else rd_q.front().beat++;
      }
      if (ar_fire) rd_q.push_back(AxiRdReq{ar_id, ar_addr, ar_len, ar_size, 0});
      if (b_fire) b_q.pop_front();
      if (w_fire) {
        auto& wq = wr_q.front();
        uint64_t beat_addr = (wq.addr & ~15ULL) + uint64_t(wq.beat) * 16ULL;
        uint8_t bytes[16];
        std::memcpy(bytes, wdata, 16);
        if (beat_addr >= DRAM_BASE && beat_addr + 16 <= DRAM_BASE + DRAM_SIZE) {
          uint64_t off = beat_addr - DRAM_BASE;
          for (int b = 0; b < 16; b++) if ((wstrb >> b) & 1) dram[off + b] = bytes[b];
        } else if (beat_addr >= MMIO_BASE && beat_addr + 16 <= MMIO_BASE + MMIO_SIZE) {
          uint64_t off = beat_addr - MMIO_BASE;
          for (int b = 0; b < 16; b++) if ((wstrb >> b) & 1) mmio[off + b] = bytes[b];
        }
        if (wlast || wq.beat == wq.len) {
          b_q.push_back(wq.id);
          wr_q.pop_front();
        } else {
          wq.beat++;
        }
      }
      if (aw_fire) wr_q.push_back(AxiWrReq{aw_id, aw_addr, aw_len, aw_size, 0});
    }
  }
};

void check4(bool cond, const char* msg) {
  if (!cond) {
    std::fprintf(stderr, "Suite 4 FAIL: %s\n", msg);
    std::exit(1);
  }
}

void load_cluster_program(ClusterHarness& h) {
  /* PROGRAM4_INIT_PLACEHOLDER */
}

}  // namespace

int main(int argc, char** argv) {
  Verilated::commandArgs(argc, argv);
  bool corrupt_expect = false;
  for (int i = 1; i < argc; i++) {
    if (std::strcmp(argv[i], "--corrupt-expect") == 0) corrupt_expect = true;
  }

  ClusterHarness h;
  load_cluster_program(h);
  h.init_pins();
  for (int i = 0; i < 8; i++) h.tick();
  h.dut.reset = 0;

  bool did_per_hart_reset = false;
  bool did_qdeny = false;
  bool did_sysco_cycle = false;
  uint64_t h0_cnt_before = 0, h0_cnt_after = 0;
  uint32_t snoops_before_sysco = 0;
  int disconn_cycles = 0, reconn_cycles = 0;

  for (int step = 0; step < 80000; step++) {
    h.tick();
    uint32_t cmd = h.read32_mmio(0x08);

    // 1. Q-Channel DENY while cluster is active
    if (!did_qdeny && h.read32_mmio(0x00) == 0xA3000010u && !h.dut.qChannel_quiesceReq) {
      h.dut.qChannel_qreqn = 0;
      for (int k = 0; k < 8 && !h.dut.qChannel_qdeny; k++) h.tick();
      check4(h.dut.qChannel_qdeny && h.dut.qChannel_qacceptn,
             "Cluster Q-Channel did not DENY while active");
      h.dut.qChannel_qreqn = 1;
      for (int k = 0; k < 6 && h.dut.qChannel_qdeny; k++) h.tick();
      check4(!h.dut.qChannel_qdeny, "Cluster Q-Channel did not clear qdeny");
      did_qdeny = true;
    }

    // 2. Independent per-hart reset of Hart 1 while Hart 0 keeps running & snooping Hart 1's L2
    if (!did_per_hart_reset && cmd == 1u && (h.dut.coreSleeping & 2u) != 0u) {
      check4(h.read64_mmio(0x20) == 1ULL, "Expected Hart 1 boot count == 1 before perHartReset");
      h.dut.perHartReset = 2; // reset ONLY Hart 1!
      for (int k = 0; k < 8; k++) h.tick();
      h0_cnt_before = h.read64_mmio(0x18);
      for (int k = 0; k < 600; k++) {
        h.tick();
        check4((h.dut.coreSleeping & 2u) == 0u, "Hart 1 reported sleeping while held in perHartReset");
      }
      h0_cnt_after = h.read64_mmio(0x18);
      check4(h0_cnt_after >= h0_cnt_before + 5ULL,
             "Hart 0 stalled/deadlocked while Hart 1 was held in perHartReset");

      // Tell Hart 0 to finish its alive loop cleanly before releasing Hart 1 from reset
      h.write64_mmio(0x10, 1ULL);
      for (int k = 0; k < 2000 && h.read64_mmio(0x28) == 0ULL; k++) h.tick();
      check4(h.read64_mmio(0x28) == 1ULL, "Hart 0 did not acknowledge loop exit before Hart 1 release");

      // Release perHartReset[1] -> Hart 1 boots a second time independently
      h.dut.perHartReset = 0;
      did_per_hart_reset = true;
    }

    // 3. CHI-E SYSCOREQ/SYSCOACK disconnect -> Q_STOPPED (ICG gated) -> DFT bypass -> reconnect
    if (!did_sysco_cycle && did_per_hart_reset && cmd == 2u &&
        h.dut.coreSleeping == 3u && h.dut.fabricIdle && !h.dut.qChannel_qactive) {
      snoops_before_sysco = h.dut.snoopCount;
      h.dut.qChannel_qreqn = 0;
      bool saw_quiesce = false;
      for (int k = 0; k < 200; k++) {
        h.tick();
        disconn_cycles++;
        if (h.dut.qChannel_quiesceReq && h.dut.qChannel_qacceptn) saw_quiesce = true;
        if (!h.dut.qChannel_qacceptn && h.dut.qChannel_clockGateEn) break;
      }
      check4(saw_quiesce && disconn_cycles >= 3,
             "PowerCtrl did not traverse CHI SYSCOREQ/SYSCOACK disconnect handshake");
      check4(!h.dut.qChannel_qacceptn && !h.dut.qChannel_qdeny && h.dut.qChannel_clockGateEn,
             "Cluster did not reach Q_STOPPED after CHI SYSCOREQ/SYSCOACK disconnect");

      // Run 12 always-on cycles with main cluster clock genuinely ICG-gated
      uint64_t g0 = h.gated_cycles;
      for (int k = 0; k < 12; k++) h.tick();
      check4((h.gated_cycles - g0) == 12ULL, "Cluster clock was not ICG-gated in Q_STOPPED");

      // Verify DFT clock bypass overrides clockGateEn while stopped
      h.dut.dft_dftClockBypass = 1;
      h.dut.eval();
      check4(!h.dut.qChannel_clockGateEn, "DFT clock bypass did not override cluster clockGateEn");
      h.dut.dft_dftClockBypass = 0;
      h.dut.eval();
      check4(h.dut.qChannel_clockGateEn, "Cluster clockGateEn did not restore after DFT bypass");

      // Reconnect CHI-E SYSCOREQ/SYSCOACK -> Q_RUN
      h.dut.qChannel_qreqn = 1;
      for (int k = 0; k < 200; k++) {
        h.tick();
        reconn_cycles++;
        if (h.dut.qChannel_qacceptn && !h.dut.qChannel_clockGateEn) break;
      }
      check4(reconn_cycles >= 2 && h.dut.qChannel_qacceptn && !h.dut.qChannel_clockGateEn && !h.dut.qChannel_qdeny,
             "Cluster failed CHI SYSCOREQ/SYSCOACK reconnect to Q_RUN");

      // Wake both harts from WFI via irqExternalM
      h.dut.irqExternalM = 3;
      bool woke0 = false, woke1 = false;
      for (int k = 0; k < 128; k++) {
        h.tick();
        if ((h.dut.coreSleeping & 1u) == 0u) { woke0 = true; h.dut.irqExternalM &= ~1u; }
        if ((h.dut.coreSleeping & 2u) == 0u) { woke1 = true; h.dut.irqExternalM &= ~2u; }
        if (woke0 && woke1) break;
      }
      h.dut.irqExternalM = 0;
      check4(woke0 && woke1, "Both harts did not wake from WFI after CHI SYSCOREQ reconnect");
      did_sysco_cycle = true;
    }

    uint32_t sig = h.read32_mmio(0xF0);
    if (sig == 0x600DA3C4u || sig == 0xBAD00001u) break;
  }

  uint32_t pass_sig = h.read32_mmio(0xF0);
  if (corrupt_expect) pass_sig ^= 1u;
  if (pass_sig != 0x600DA3C4u) {
    std::fprintf(stderr, "Suite 4 PASS signature mismatch: got 0x%08x (cmd=%u ph=%d qdeny=%d sysco=%d sleep=0x%x trap=0x%x snoops=%u)\n",
                 pass_sig, h.read32_mmio(0x08), did_per_hart_reset, did_qdeny, did_sysco_cycle,
                 unsigned(h.dut.coreSleeping), unsigned(h.dut.hartTrapped), unsigned(h.dut.snoopCount));
    return 1;
  }

  check4(did_qdeny && did_per_hart_reset && did_sysco_cycle, "Not all Suite 4 phases ran");
  check4(h.read32_mmio(0x00) == 0xA3000010u, "Hart 0 resetVectorStrap boot marker mismatch");
  check4(h.read64_mmio(0x20) == 2ULL, "Hart 1 must have booted twice across perHartReset");
  check4(h.dut.snoopCount > snoops_before_sysco,
         "Expected CHI-E coherence snoops to resume after SYSCOREQ/SYSCOACK reconnect");

  std::printf("PASS Suite 4 (%llu cycles): perHartReset(h0_delta=%llu,h1_boots=2)=OK CHI-SYSCO(disconn=%dc,reconn=%dc,gated=%llu,post_snoops=%u)=OK\n",
              (unsigned long long)h.cycles, (unsigned long long)(h0_cnt_after - h0_cnt_before),
              disconn_cycles, reconn_cycles, (unsigned long long)h.gated_cycles,
              unsigned(h.dut.snoopCount - snoops_before_sysco));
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
            "--output-groups", "16",
            "-O1", "-CFLAGS", "-O1", "-MAKEFLAGS", "OPT_FAST=-O1 OPT_SLOW=-O0",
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

    prog_words, labels = build_suite2_program()
    sym_keys = (
        "TARGET_PC",
        "LOAD_HIT_PC",
        "MTVEC",
        "T_DMODE_ENTRY",
        "T_DMODE_TARGET",
        "T_SIZE_ENTRY",
        "T_SIZE_SD_PC",
        "T_CHAIN_ENTRY",
        "T_CHAIN_HIT_PC",
        "T_NOCHAIN_ENTRY",
        "T_NOCHAIN_TARGET",
        "T_ICOUNT_ENTRY",
        "T_ICOUNT_GATE_ENTRY",
        "T_ECALL_ENTRY",
        "T_IRQ_LOOP",
        "T_MCTX_ENTRY",
        "T_MCTX_TARGET",
    )
    sym_lines = "\n".join(f"static constexpr uint64_t SYM_{k} = 0x{labels[k]:x}ULL;" for k in sym_keys)
    init_lines = "\n  ".join(f"h.write32(0x{addr:04x}ULL, 0x{val:08x}u);" for addr, val in sorted(prog_words.items()))
    cpp_src = SUITE2_CPP.replace("/* SYMBOLS_PLACEHOLDER */", sym_lines)
    cpp_src = cpp_src.replace("/* PROGRAM_INIT_PLACEHOLDER */", init_lines)
    tb_cpp = work / "suite2_main.cpp"
    tb_cpp.write_text(cpp_src, encoding="utf-8")
    obj_dir = work / "s2_obj"
    waiver = [str(REPO_ROOT / "rtl" / "hardfloat_lint.vlt")] if (rtl_dir / "DitDahA3FloatLibrary.sv").is_file() else []

    subprocess.run(
        [
            "verilator", "--cc", "--exe", "--build", "-j", os.environ.get("VERILATOR_JOBS", "4"),
            "--output-groups", "16",
            "-O1", "-CFLAGS", "-O1", "-MAKEFLAGS", "OPT_FAST=-O1 OPT_SLOW=-O0",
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


def run_suite4(work: Path) -> dict:
    t0 = time.monotonic()
    cfg = {
        "resetVector": str(SUITE4_DRAM_BASE),
        "hartCount": 2,
        "l1DBytes": 4096,
        "l2CacheBytes": 8192,
        "l3CacheBytes": 0,
        "enableVector": False,
        "enableZvfhmin": False,
        "enableZvfh": False,
        "enableZvfbfmin": False,
        "enableZvfbfwma": False,
        "enableZvbb": False,
        "enableZvkt": False,
        "chiInterconnect": True,
        "chiTopology": "Crossbar",
        "chiNodeIdBits": 7,
        "chiDataBits": 256,
        "chiLCreditDepth": 4,
        "chiPipelineStages": 1,
        "chiEnableDct": True,
        "chiEnableDmt": True,
        "enableChiSysco": True,
        "enablePerHartReset": True,
        "enablePowerCtrl": True,
        "enableDftPins": True,
        "enableExternalResetVector": True,
        "enableCoherentDma": False,
        "enableDebug": False,
        "enableSmrnmi": False,
        "enablePlic": False,
        "enableEcc": False,
        "externalAxi5": False,
        "enableTrace": False,
        "enableFormalLayers": False,
        "memoryRegions": [
            {
                "base": str(0x0200_0000),
                "size": str(0x0001_0000),
                "readable": True,
                "writable": True,
                "executable": False,
                "device": True,
                "atomic": False,
                "dataCacheable": False,
            },
            {
                "base": str(SUITE4_MMIO_BASE),
                "size": str(0x0001_0000),
                "readable": True,
                "writable": True,
                "executable": False,
                "device": True,
                "atomic": False,
                "dataCacheable": False,
            },
            {
                "base": str(SUITE4_DRAM_BASE),
                "size": str(0x0004_0000),
                "readable": True,
                "writable": True,
                "executable": True,
                "device": False,
                "atomic": True,
                "dataCacheable": True,
            },
        ],
    }
    cfg_path = work / "s4_cfg.json"
    cfg_path.write_text(json.dumps(cfg, indent=2) + "\n", encoding="utf-8")

    rtl_dir = work / "s4_cluster_rtl"
    subprocess.run(
        ["build-ditdah-a3", "--top", "DitDahA3Cluster", "--config", str(cfg_path),
         "--no-trace", "--no-formal-layers", "--output", str(rtl_dir)],
        cwd=REPO_ROOT, check=True, stdout=subprocess.DEVNULL,
    )

    prog_words = build_suite4_program()
    init_lines = "\n  ".join(
        f"h.write32_dram(0x{addr:08x}ULL, 0x{val:08x}u);" for addr, val in sorted(prog_words.items())
    )
    cpp_src = SUITE4_CPP.replace("/* PROGRAM4_INIT_PLACEHOLDER */", init_lines)
    tb_cpp = work / "suite4_main.cpp"
    tb_cpp.write_text(cpp_src, encoding="utf-8")
    obj_dir = work / "s4_obj"
    waiver = [str(REPO_ROOT / "rtl" / "hardfloat_lint.vlt")] if (rtl_dir / "DitDahA3FloatLibrary.sv").is_file() else []

    subprocess.run(
        [
            "verilator", "--cc", "--exe", "--build", "-j", os.environ.get("VERILATOR_JOBS", "4"),
            "--output-groups", "16",
            "-O1", "-CFLAGS", "-O1", "-MAKEFLAGS", "OPT_FAST=-O1 OPT_SLOW=-O0",
            "-Wno-DECLFILENAME", "-Wno-UNUSED", "-Wno-PINCONNECTEMPTY", "-Wno-WIDTH",
            *waiver,
            "--top-module", "DitDahA3Cluster",
            "--Mdir", str(obj_dir),
            "-o", "VDitDahA3Cluster",
            "-f", str(rtl_dir / "filelist.f"),
            str(tb_cpp),
        ],
        cwd=rtl_dir, check=True,
    )
    bin_path = obj_dir / "VDitDahA3Cluster"
    res_pos = subprocess.run([str(bin_path)], capture_output=True, text=True)
    if res_pos.returncode != 0:
        raise RuntimeError(f"Suite 4 failed (rc={res_pos.returncode}):\n{res_pos.stdout}\n{res_pos.stderr}")
    print(res_pos.stdout.strip())

    res_neg = subprocess.run([str(bin_path), "--corrupt-expect"], capture_output=True, text=True)
    if res_neg.returncode == 0:
        raise RuntimeError("Suite 4 negative control (--corrupt-expect) unexpectedly PASSED!")
    print("PASS Suite 4 negative control (corrupt signature -> CAUGHT)")

    return {
        "status": "PASS",
        "negative_control": "CAUGHT",
        "elapsed_s": round(time.monotonic() - t0, 3),
        "log": res_pos.stdout.strip(),
    }


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, default=REPO_ROOT / "result" / "verify-debug")
    parser.add_argument("--suite", action="append", default=[], choices=["1", "2", "3", "4"])
    args = parser.parse_args()

    suites = set(args.suite) if args.suite else {"1", "2", "3", "4"}
    report: dict[str, dict] = {}
    with tempfile.TemporaryDirectory(prefix="ditdah-a3-debug-") as tmp:
        work = Path(tmp)
        if "1" in suites:
            report["suite1_jtag_dm_sba"] = run_suite1(work)
        if "2" in suites:
            report["suite2_core_tapeout"] = run_suite2(work)
        if "3" in suites:
            report["suite3_cluster_lint_fpga"] = run_suite3(work)
        if "4" in suites:
            report["suite4_cluster_sysco_perhart_reset"] = run_suite4(work)

    args.output.mkdir(parents=True, exist_ok=True)
    out_path = args.output / "verify_debug.json"
    out_path.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
    print(f"All debug/tapeout verification suites passed -> {out_path}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
