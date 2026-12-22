#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""Real external OpenOCD + RISC-V GDB JTAG verification gate for DitDah-A3."""

from __future__ import annotations

import argparse
import json
import os
import shutil
import socket
import subprocess
import tempfile
import time
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[1]

RAM_BASE = 0x00000000
RAM_SIZE = 1048576
JTAG_IDCODE = 0x10A30001

JTAG_SYSTEM_TB_SV = """\
// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
module JtagSystemTb(
  input  logic         clock,
  input  logic         tck,
  input  logic         reset,
  input  logic         trstN,
  input  logic         tms,
  input  logic         tdi,
  output logic         tdo,
  output logic         tdoEnable,
  output logic         ndmreset,
  output logic         hart_halted,
  output logic         dm_active,
  // Core 128-bit AXI4 master
  input  logic         core_ar_ready,
  output logic         core_ar_valid,
  output logic [47:0]  core_ar_addr,
  output logic [3:0]   core_ar_id,
  output logic [7:0]   core_ar_len,
  output logic [2:0]   core_ar_size,
  output logic [1:0]   core_ar_burst,
  output logic         core_r_ready,
  input  logic         core_r_valid,
  input  logic [127:0] core_r_data,
  input  logic [3:0]   core_r_id,
  input  logic [1:0]   core_r_resp,
  input  logic         core_r_last,
  input  logic         core_aw_ready,
  output logic         core_aw_valid,
  output logic [47:0]  core_aw_addr,
  output logic [3:0]   core_aw_id,
  output logic [7:0]   core_aw_len,
  output logic [2:0]   core_aw_size,
  output logic [1:0]   core_aw_burst,
  input  logic         core_w_ready,
  output logic         core_w_valid,
  output logic [127:0] core_w_data,
  output logic [15:0]  core_w_strb,
  output logic         core_w_last,
  output logic         core_b_ready,
  input  logic         core_b_valid,
  input  logic [3:0]   core_b_id,
  input  logic [1:0]   core_b_resp,
  // Debug Module 64-bit SBA AXI4 master
  input  logic         sba_ar_ready,
  output logic         sba_ar_valid,
  output logic [47:0]  sba_ar_addr,
  output logic [2:0]   sba_ar_size,
  output logic         sba_r_ready,
  input  logic         sba_r_valid,
  input  logic [63:0]  sba_r_data,
  input  logic [1:0]   sba_r_resp,
  input  logic         sba_r_last,
  input  logic         sba_aw_ready,
  output logic         sba_aw_valid,
  output logic [47:0]  sba_aw_addr,
  output logic [2:0]   sba_aw_size,
  input  logic         sba_w_ready,
  output logic         sba_w_valid,
  output logic [63:0]  sba_w_data,
  output logic [7:0]   sba_w_strb,
  output logic         sba_w_last,
  output logic         sba_b_ready,
  input  logic         sba_b_valid,
  input  logic [1:0]   sba_b_resp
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

  wire        h_halt_req, h_resume_req, h_ack_hr, h_reset_halt_req;
  wire        h_halted, h_running, h_resume_ack, h_have_reset;
  wire        h_reg_valid, h_reg_write, h_reg_done, h_reg_error;
  wire [15:0] h_reg_regno;
  wire [2:0]  h_reg_size;
  wire [63:0] h_reg_wdata, h_reg_rdata;
  wire        core_reset = reset | ndmreset;
  assign hart_halted = h_halted;
  assign dm_active = dtm_req_valid | dtm_resp_valid | dm_req_valid | dm_resp_valid |
                     h_reg_valid | sba_ar_valid | sba_aw_valid | sba_w_valid;

  wire _u_aw_id, _u_aw_lock, _u_ar_id, _u_ar_lock, _u_trapped, _u_busy;
  wire [7:0] _u_aw_len, _u_ar_len;
  wire [1:0] _u_aw_burst, _u_ar_burst;
  wire [3:0] _u_aw_cache, _u_aw_qos, _u_aw_region, _u_ar_cache, _u_ar_qos, _u_ar_region;
  wire [2:0] _u_aw_prot, _u_ar_prot;

  DitDahA3JtagDtm u_dtm (
    .tck                     (tck),
    .reset                   (reset),
    .trstN                   (trstN),
    .tms                     (tms),
    .tdi                     (tdi),
    .tdo                     (tdo),
    .tdoEnable               (tdoEnable),
    .dmi_request_ready       (dtm_req_ready),
    .dmi_request_valid       (dtm_req_valid),
    .dmi_request_bits_address(dtm_req_addr),
    .dmi_request_bits_data   (dtm_req_data),
    .dmi_request_bits_op     (dtm_req_op),
    .dmi_response_ready      (dtm_resp_ready),
    .dmi_response_valid      (dtm_resp_valid),
    .dmi_response_bits_data  (dtm_resp_data),
    .dmi_response_bits_status(dtm_resp_status)
  );

  DitDahA3DmiBridge u_bridge (
    .clock                         (clock),
    .tck                           (tck),
    .reset                         (reset),
    .trstN                         (trstN),
    .upstream_request_ready        (dtm_req_ready),
    .upstream_request_valid        (dtm_req_valid),
    .upstream_request_bits_address (dtm_req_addr),
    .upstream_request_bits_data    (dtm_req_data),
    .upstream_request_bits_op      (dtm_req_op),
    .upstream_response_ready       (dtm_resp_ready),
    .upstream_response_valid       (dtm_resp_valid),
    .upstream_response_bits_data   (dtm_resp_data),
    .upstream_response_bits_status (dtm_resp_status),
    .downstream_request_ready      (dm_req_ready),
    .downstream_request_valid      (dm_req_valid),
    .downstream_request_bits_address(dm_req_addr),
    .downstream_request_bits_data  (dm_req_data),
    .downstream_request_bits_op    (dm_req_op),
    .downstream_response_ready     (dm_resp_ready),
    .downstream_response_valid     (dm_resp_valid),
    .downstream_response_bits_data (dm_resp_data),
    .downstream_response_bits_status(dm_resp_status)
  );

  DitDahA3DebugModule u_dm (
    .clock                      (clock),
    .reset                      (reset),
    .hartsReset                 (core_reset),
    .hartsResetVec_0            (1'b0),
    .ndmreset                   (ndmreset),
    .harts_0_ctrl_haltReq       (h_halt_req),
    .harts_0_ctrl_resumeReq     (h_resume_req),
    .harts_0_ctrl_ackHaveReset  (h_ack_hr),
    .harts_0_ctrl_resetHaltReq  (h_reset_halt_req),
    .harts_0_status_halted      (h_halted),
    .harts_0_status_running     (h_running),
    .harts_0_status_resumeAck   (h_resume_ack),
    .harts_0_status_haveReset   (h_have_reset),
    .harts_0_reg_valid          (h_reg_valid),
    .harts_0_reg_write          (h_reg_write),
    .harts_0_reg_regno          (h_reg_regno),
    .harts_0_reg_size           (h_reg_size),
    .harts_0_reg_wdata          (h_reg_wdata),
    .harts_0_reg_done           (h_reg_done),
    .harts_0_reg_error          (h_reg_error),
    .harts_0_reg_rdata          (h_reg_rdata),
    .dmi_request_ready          (dm_req_ready),
    .dmi_request_valid          (dm_req_valid),
    .dmi_request_bits_address   (dm_req_addr),
    .dmi_request_bits_data      (dm_req_data),
    .dmi_request_bits_op        (dm_req_op),
    .dmi_response_ready         (dm_resp_ready),
    .dmi_response_valid         (dm_resp_valid),
    .dmi_response_bits_data     (dm_resp_data),
    .dmi_response_bits_status   (dm_resp_status),
    .sba_aw_ready               (sba_aw_ready),
    .sba_aw_valid               (sba_aw_valid),
    .sba_aw_bits_id             (_u_aw_id),
    .sba_aw_bits_addr           (sba_aw_addr),
    .sba_aw_bits_len            (_u_aw_len),
    .sba_aw_bits_size           (sba_aw_size),
    .sba_aw_bits_burst          (_u_aw_burst),
    .sba_aw_bits_lock           (_u_aw_lock),
    .sba_aw_bits_cache          (_u_aw_cache),
    .sba_aw_bits_prot           (_u_aw_prot),
    .sba_aw_bits_qos            (_u_aw_qos),
    .sba_aw_bits_region         (_u_aw_region),
    .sba_w_ready                (sba_w_ready),
    .sba_w_valid                (sba_w_valid),
    .sba_w_bits_data            (sba_w_data),
    .sba_w_bits_strb            (sba_w_strb),
    .sba_w_bits_last            (sba_w_last),
    .sba_b_ready                (sba_b_ready),
    .sba_b_valid                (sba_b_valid),
    .sba_b_bits_id              (1'b0),
    .sba_b_bits_resp            (sba_b_resp),
    .sba_ar_ready               (sba_ar_ready),
    .sba_ar_valid               (sba_ar_valid),
    .sba_ar_bits_id             (_u_ar_id),
    .sba_ar_bits_addr           (sba_ar_addr),
    .sba_ar_bits_len            (_u_ar_len),
    .sba_ar_bits_size           (sba_ar_size),
    .sba_ar_bits_burst          (_u_ar_burst),
    .sba_ar_bits_lock           (_u_ar_lock),
    .sba_ar_bits_cache          (_u_ar_cache),
    .sba_ar_bits_prot           (_u_ar_prot),
    .sba_ar_bits_qos            (_u_ar_qos),
    .sba_ar_bits_region         (_u_ar_region),
    .sba_r_ready                (sba_r_ready),
    .sba_r_valid                (sba_r_valid),
    .sba_r_bits_id              (1'b0),
    .sba_r_bits_data            (sba_r_data),
    .sba_r_bits_resp            (sba_r_resp),
    .sba_r_bits_last            (sba_r_last)
  );

  DitDahA3 u_core (
    .clock                    (clock),
    .reset                    (core_reset),
    .hartId                   (64'd0),
    .timeValue                (64'd0),
    .irqTimer                 (1'b0),
    .irqSoftware              (1'b0),
    .irqExternalM             (1'b0),
    .irqExternalS             (1'b0),
    .axi_ar_ready             (core_ar_ready),
    .axi_ar_valid             (core_ar_valid),
    .axi_ar_bits_addr         (core_ar_addr),
    .axi_ar_bits_id           (core_ar_id),
    .axi_ar_bits_len          (core_ar_len),
    .axi_ar_bits_size         (core_ar_size),
    .axi_ar_bits_burst        (core_ar_burst),
    .axi_r_ready              (core_r_ready),
    .axi_r_valid              (core_r_valid),
    .axi_r_bits_data          (core_r_data),
    .axi_r_bits_id            (core_r_id),
    .axi_r_bits_resp          (core_r_resp),
    .axi_r_bits_last          (core_r_last),
    .axi_aw_ready             (core_aw_ready),
    .axi_aw_valid             (core_aw_valid),
    .axi_aw_bits_addr         (core_aw_addr),
    .axi_aw_bits_id           (core_aw_id),
    .axi_aw_bits_len          (core_aw_len),
    .axi_aw_bits_size         (core_aw_size),
    .axi_aw_bits_burst        (core_aw_burst),
    .axi_w_ready              (core_w_ready),
    .axi_w_valid              (core_w_valid),
    .axi_w_bits_data          (core_w_data),
    .axi_w_bits_strb          (core_w_strb),
    .axi_w_bits_last          (core_w_last),
    .axi_b_ready              (core_b_ready),
    .axi_b_valid              (core_b_valid),
    .axi_b_bits_id            (core_b_id),
    .axi_b_bits_resp          (core_b_resp),
    .status_trapped           (_u_trapped),
    .status_busy              (_u_busy),
    .debugCtrl_haltReq        (h_halt_req),
    .debugCtrl_resumeReq      (h_resume_req),
    .debugCtrl_ackHaveReset   (h_ack_hr),
    .debugCtrl_resetHaltReq   (h_reset_halt_req),
    .debugStatus_halted       (h_halted),
    .debugStatus_running      (h_running),
    .debugStatus_resumeAck    (h_resume_ack),
    .debugStatus_haveReset    (h_have_reset),
    .debugReg_valid           (h_reg_valid),
    .debugReg_write           (h_reg_write),
    .debugReg_regno           (h_reg_regno),
    .debugReg_size            (h_reg_size),
    .debugReg_wdata           (h_reg_wdata),
    .debugReg_done            (h_reg_done),
    .debugReg_error           (h_reg_error),
    .debugReg_rdata           (h_reg_rdata)
  );
endmodule
"""

JTAG_RBB_CPP = r"""\
// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
#include <arpa/inet.h>
#include <cerrno>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <deque>
#include <netinet/in.h>
#include <netinet/tcp.h>
#include <poll.h>
#include <sys/socket.h>
#include <unistd.h>
#include <vector>
#include "VJtagSystemTb.h"
#include "verilated.h"

static constexpr uint64_t RAM_BASE = 0x00000000ULL;
static constexpr uint64_t RAM_SIZE = 1048576ULL;

struct CoreReadTxn {
  uint64_t addr;
  uint8_t id;
  uint8_t len;
  uint8_t beat;
};
struct CoreWriteAddr {
  uint64_t addr;
  uint8_t id;
  uint8_t len;
};
struct CoreWriteBeat {
  uint32_t data[4];
  uint16_t strb;
  uint8_t last;
};

struct SystemEnv {
  VJtagSystemTb* dut;
  std::vector<uint8_t> ram;

  std::deque<CoreReadTxn> core_rd;
  std::deque<CoreWriteAddr> core_aw;
  std::deque<CoreWriteBeat> core_w;
  std::deque<uint8_t> core_b;
  uint8_t core_w_beat = 0;

  bool sba_r_pend = false;
  uint64_t sba_r_data = 0;
  uint8_t sba_r_resp = 0;
  bool sba_aw_got = false;
  uint64_t sba_aw_addr = 0;
  bool sba_b_pend = false;
  uint8_t sba_b_resp = 0;

  uint64_t cycles = 0;

  explicit SystemEnv(VJtagSystemTb* d) : dut(d), ram(RAM_SIZE, 0) {}

  void write32(uint64_t addr, uint32_t v) {
    if (addr >= RAM_BASE && addr + 4 <= RAM_BASE + RAM_SIZE) {
      std::memcpy(&ram[addr - RAM_BASE], &v, 4);
    }
  }

  uint64_t read64(uint64_t addr, bool& ok) const {
    if (addr >= RAM_BASE && addr + 8 <= RAM_BASE + RAM_SIZE) {
      uint64_t v = 0;
      std::memcpy(&v, &ram[addr - RAM_BASE], 8);
      ok = true;
      return v;
    }
    ok = false;
    return 0;
  }

  bool write_byte(uint64_t addr, uint8_t b) {
    if (addr >= RAM_BASE && addr < RAM_BASE + RAM_SIZE) {
      ram[addr - RAM_BASE] = b;
      return true;
    }
    return false;
  }

  void tick() {
    // Core AXI4
    dut->core_ar_ready = (core_rd.size() < 16) ? 1 : 0;
    dut->core_aw_ready = (core_aw.size() < 4) ? 1 : 0;
    dut->core_w_ready  = (core_w.size() < 16) ? 1 : 0;
    if (!core_rd.empty()) {
      dut->core_r_valid = 1;
      dut->core_r_id = core_rd.front().id;
      dut->core_r_last = (core_rd.front().beat == core_rd.front().len) ? 1 : 0;
      uint64_t a = (core_rd.front().addr & ~0xFULL) + uint64_t(core_rd.front().beat) * 16ULL;
      bool ok0 = false, ok1 = false;
      uint64_t lo = read64(a, ok0);
      uint64_t hi = read64(a + 8, ok1);
      if (ok0 && ok1) {
        dut->core_r_resp = 0;
        dut->core_r_data[0] = uint32_t(lo & 0xFFFFFFFFULL);
        dut->core_r_data[1] = uint32_t(lo >> 32);
        dut->core_r_data[2] = uint32_t(hi & 0xFFFFFFFFULL);
        dut->core_r_data[3] = uint32_t(hi >> 32);
      } else {
        dut->core_r_resp = 2;
        for (int i = 0; i < 4; ++i) dut->core_r_data[i] = 0;
      }
    } else {
      dut->core_r_valid = 0;
    }
    if (!core_b.empty()) {
      dut->core_b_valid = 1;
      dut->core_b_id = core_b.front();
      dut->core_b_resp = 0;
    } else {
      dut->core_b_valid = 0;
    }

    // SBA AXI4
    dut->sba_ar_ready = (!sba_r_pend) ? 1 : 0;
    dut->sba_r_valid  = sba_r_pend ? 1 : 0;
    dut->sba_r_data   = sba_r_data;
    dut->sba_r_resp   = sba_r_resp;
    dut->sba_r_last   = 1;
    dut->sba_aw_ready = (!sba_aw_got && !sba_b_pend) ? 1 : 0;
    dut->sba_w_ready  = (!sba_b_pend) ? 1 : 0;
    dut->sba_b_valid  = sba_b_pend ? 1 : 0;
    dut->sba_b_resp   = sba_b_resp;

    dut->clock = 0;
    dut->eval();

    bool c_ar = dut->core_ar_valid && dut->core_ar_ready;
    uint64_t c_ar_a = dut->core_ar_addr;
    uint8_t c_ar_i = dut->core_ar_id;
    uint8_t c_ar_l = dut->core_ar_len;
    bool c_r = dut->core_r_valid && dut->core_r_ready;
    bool c_aw = dut->core_aw_valid && dut->core_aw_ready;
    uint64_t c_aw_a = dut->core_aw_addr;
    uint8_t c_aw_i = dut->core_aw_id;
    uint8_t c_aw_l = dut->core_aw_len;
    bool c_w = dut->core_w_valid && dut->core_w_ready;
    CoreWriteBeat c_wb{};
    for (int i = 0; i < 4; ++i) c_wb.data[i] = dut->core_w_data[i];
    c_wb.strb = dut->core_w_strb;
    c_wb.last = dut->core_w_last;
    bool c_b = dut->core_b_valid && dut->core_b_ready;

    bool s_ar = dut->sba_ar_valid && dut->sba_ar_ready;
    uint64_t s_ar_a = dut->sba_ar_addr;
    bool s_r = dut->sba_r_valid && dut->sba_r_ready;
    bool s_aw = dut->sba_aw_valid && dut->sba_aw_ready;
    uint64_t s_aw_a = dut->sba_aw_addr;
    bool s_w = dut->sba_w_valid && dut->sba_w_ready;
    uint64_t s_w_d = dut->sba_w_data;
    uint8_t s_w_s = dut->sba_w_strb;
    bool s_b = dut->sba_b_valid && dut->sba_b_ready;

    dut->clock = 1;
    dut->eval();
    cycles++;

    if (c_r && !core_rd.empty()) {
      if (core_rd.front().beat == core_rd.front().len) core_rd.pop_front();
      else core_rd.front().beat++;
    }
    if (c_ar) core_rd.push_back(CoreReadTxn{c_ar_a, c_ar_i, c_ar_l, 0});
    if (c_b && !core_b.empty()) core_b.pop_front();
    if (c_aw) core_aw.push_back(CoreWriteAddr{c_aw_a, c_aw_i, c_aw_l});
    if (c_w) core_w.push_back(c_wb);
    while (!core_aw.empty() && !core_w.empty()) {
      auto& aw = core_aw.front();
      auto wb = core_w.front();
      core_w.pop_front();
      uint64_t a = (aw.addr & ~0xFULL) + uint64_t(core_w_beat) * 16ULL;
      uint8_t bytes[16];
      std::memcpy(bytes, wb.data, 16);
      for (int i = 0; i < 16; ++i) {
        if ((wb.strb >> i) & 1U) write_byte(a + i, bytes[i]);
      }
      if (core_w_beat == aw.len || wb.last) {
        core_b.push_back(aw.id);
        core_aw.pop_front();
        core_w_beat = 0;
      } else {
        core_w_beat++;
      }
    }

    if (s_r) sba_r_pend = false;
    if (s_ar) {
      sba_r_pend = true;
      bool ok = false;
      sba_r_data = read64(s_ar_a & ~7ULL, ok);
      sba_r_resp = ok ? 0 : 2;
    }
    if (s_b) sba_b_pend = false;
    if (s_aw) { sba_aw_got = true; sba_aw_addr = s_aw_a; }
    if (s_w) {
      uint64_t eff = (s_aw ? s_aw_a : sba_aw_addr) & ~7ULL;
      bool all_ok = true;
      for (int i = 0; i < 8; ++i) {
        if (s_w_s & (1U << i)) {
          if (!write_byte(eff + i, uint8_t((s_w_d >> (i * 8)) & 0xFFU))) all_ok = false;
        }
      }
      sba_aw_got = false;
      sba_b_pend = true;
      sba_b_resp = all_ok ? 0 : 2;
    }
  }
};

int main(int argc, char** argv) {
  Verilated::commandArgs(argc, argv);
  bool corrupt_tdo = false;
  for (int i = 1; i < argc; ++i) {
    if (std::strcmp(argv[i], "--corrupt-tdo") == 0) corrupt_tdo = true;
  }

  VJtagSystemTb dut;
  SystemEnv env(&dut);

  // Idle spin loop at 0x00000000 (initializes sp=0x10000)
  env.write32(0x00000000ULL, 0x00010137U); // lui  sp, 0x10
  env.write32(0x00000004ULL, 0x00150513U); // addi a0, a0, 1
  env.write32(0x00000008ULL, 0x00358593U); // addi a1, a1, 3
  env.write32(0x0000000cULL, 0xff9ff06fU); // jal  zero, -8

  // Step + resume target routine at 0x00000100
  env.write32(0x00000100ULL, 0x01000493U); // addi s1, zero, 0x10
  env.write32(0x00000104ULL, 0x02548493U); // addi s1, s1, 0x25 -> 0x35
  env.write32(0x00000108ULL, 0x01148913U); // addi s2, s1, 0x11 -> 0x46
  env.write32(0x0000010cULL, 0x0129b023U); // sd   s2, 0(s3)
  env.write32(0x00000110ULL, 0x1f400313U); // addi t1, zero, 500
  env.write32(0x00000114ULL, 0xfff30313U); // addi t1, t1, -1
  env.write32(0x00000118ULL, 0xfe031ee3U); // bne  t1, zero, -4
  env.write32(0x0000011cULL, 0x00100073U); // ebreak
  env.write32(0x00000120ULL, 0x0000006fU); // jal  zero, 0

  dut.clock = 0; dut.tck = 0; dut.reset = 1; dut.trstN = 0; dut.tms = 1; dut.tdi = 0;
  for (int i = 0; i < 8; ++i) { dut.tck = i & 1; env.tick(); }
  dut.reset = 0; dut.trstN = 1;
  for (int i = 0; i < 64; ++i) { dut.tck = 0; env.tick(); }

  int srv = ::socket(AF_INET, SOCK_STREAM, 0);
  if (srv < 0) { std::perror("socket"); return 2; }
  int opt = 1;
  ::setsockopt(srv, SOL_SOCKET, SO_REUSEADDR, &opt, sizeof(opt));
  sockaddr_in addr{};
  addr.sin_family = AF_INET;
  addr.sin_addr.s_addr = htonl(INADDR_LOOPBACK);
  addr.sin_port = 0;
  if (::bind(srv, reinterpret_cast<sockaddr*>(&addr), sizeof(addr)) < 0) {
    std::perror("bind");
    ::close(srv);
    return 2;
  }
  socklen_t alen = sizeof(addr);
  ::getsockname(srv, reinterpret_cast<sockaddr*>(&addr), &alen);
  int port = ntohs(addr.sin_port);
  if (::listen(srv, 1) < 0) {
    std::perror("listen");
    ::close(srv);
    return 2;
  }
  std::printf("RBB_PORT=%d\n", port);
  std::fflush(stdout);

  int cli = ::accept(srv, nullptr, nullptr);
  if (cli < 0) {
    std::perror("accept");
    ::close(srv);
    return 2;
  }
  int one = 1;
  ::setsockopt(cli, IPPROTO_TCP, TCP_NODELAY, &one, sizeof(one));

  char buf[4096];
  std::vector<char> replies;
  bool done = false;
  while (!done) {
    pollfd pfd{cli, POLLIN, 0};
    int pr = ::poll(&pfd, 1, 1);
    if (pr == 0) {
      for (int i = 0; i < 64; ++i) env.tick();
      continue;
    }
    if (pr < 0) {
      if (errno == EINTR) continue;
      break;
    }
    ssize_t n = ::recv(cli, buf, sizeof(buf), 0);
    if (n <= 0) break;
    replies.clear();
    for (ssize_t i = 0; i < n; ++i) {
      unsigned char c = static_cast<unsigned char>(buf[i]);
      if (c >= '0' && c <= '7') {
        int bits = c - '0';
        uint8_t prev_tck = dut.tck;
        dut.tck = (bits >> 2) & 1;
        dut.tms = (bits >> 1) & 1;
        dut.tdi = bits & 1;
        dut.eval();
        if (!prev_tck && dut.tck) {
          env.tick();
          if (dut.dm_active) {
            for (int k = 0; k < 4; ++k) env.tick();
          }
        }
      } else if (c == 'R') {
        uint8_t tdo = dut.tdo ? 1 : 0;
        if (corrupt_tdo) tdo ^= 1;
        replies.push_back(tdo ? '1' : '0');
      } else if (c >= 'r' && c <= 'u') {
        int bits = c - 'r';
        dut.trstN = ((bits >> 1) & 1) ? 0 : 1;
        dut.reset = (bits & 1) ? 1 : 0;
        for (int k = 0; k < 8; ++k) env.tick();
      } else if (c == 'Q') {
        done = true;
        break;
      }
    }
    if (!replies.empty()) {
      const char* p = replies.data();
      size_t rem = replies.size();
      while (rem > 0) {
        ssize_t w = ::send(cli, p, rem, 0);
        if (w <= 0) { done = true; break; }
        p += w;
        rem -= size_t(w);
      }
    }
  }

  ::close(cli);
  ::close(srv);
  std::printf("RBB_DONE cycles=%llu\n", (unsigned long long)env.cycles);
  std::fflush(stdout);
  return 0;
}
"""


def resolve_tool(cli_val: str | None, env_keys: tuple[str, ...], fallbacks: tuple[str, ...]) -> Path:
    candidates: list[str] = []
    if cli_val:
        candidates.append(cli_val)
    for key in env_keys:
        v = os.environ.get(key)
        if v:
            candidates.append(v)
    for cmd in fallbacks:
        w = shutil.which(cmd)
        if w:
            candidates.append(w)
    for c in candidates:
        p = Path(c)
        if p.is_file() and os.access(p, os.X_OK):
            return p.resolve()
        w = shutil.which(c)
        if w:
            return Path(w).resolve()
    raise RuntimeError(f"Required tool not found; set {' / '.join(env_keys)} or install {fallbacks}")


def reserve_tcp_port() -> int:
    with socket.socket(socket.AF_INET, socket.SOCK_STREAM) as s:
        s.bind(("127.0.0.1", 0))
        return int(s.getsockname()[1])


def run_openocd_gdb_session(
    sim_bin: Path,
    openocd_bin: Path,
    gdb_bin: Path,
    work: Path,
    *,
    corrupt_tdo: bool = False,
) -> tuple[bool, str, str]:
    sim_cmd = [str(sim_bin)]
    if corrupt_tdo:
        sim_cmd.append("--corrupt-tdo")
    sim_proc = subprocess.Popen(
        sim_cmd,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        bufsize=1,
    )
    ocd_proc: subprocess.Popen[str] | None = None
    gdb_proc: subprocess.Popen[str] | None = None
    ocd_log = work / ("openocd_neg.log" if corrupt_tdo else "openocd.log")
    gdb_log = work / ("gdb_neg.log" if corrupt_tdo else "gdb.log")

    try:
        assert sim_proc.stdout is not None
        rbb_port: int | None = None
        deadline = time.monotonic() + 30.0
        while time.monotonic() < deadline:
            line = sim_proc.stdout.readline()
            if not line:
                if sim_proc.poll() is not None:
                    break
                time.sleep(0.05)
                continue
            if line.startswith("RBB_PORT="):
                rbb_port = int(line.strip().split("=", 1)[1])
                break
        if rbb_port is None:
            raise RuntimeError(f"Simulator did not emit RBB_PORT: {sim_proc.stderr.read() if sim_proc.stderr else ''}")

        gdb_port = reserve_tcp_port()
        ocd_cfg = work / ("openocd_neg.cfg" if corrupt_tdo else "openocd.cfg")
        ocd_cfg.write_text(
            "\n".join(
                [
                    "adapter driver remote_bitbang",
                    "transport select jtag",
                    "remote_bitbang host 127.0.0.1",
                    f"remote_bitbang port {rbb_port}",
                    f"gdb port {gdb_port}",
                    "tcl port disabled",
                    "telnet port disabled",
                    "reset_config none",
                    f"jtag newtap ditdah cpu -irlen 5 -expected-id 0x{JTAG_IDCODE:08x}",
                    "target create ditdah.cpu riscv -chain-position ditdah.cpu",
                    "riscv set_mem_access sysbus",
                    "riscv set_ebreakm on",
                    "ditdah.cpu configure -event resume-end {poll on}",
                    "ditdah.cpu configure -event halted {poll off}",
                    "init",
                    "halt",
                    "poll off",
                    "echo OPENOCD_JTAG_READY",
                ]
            )
            + "\n",
            encoding="utf-8",
        )

        gdb_cmds = work / "gdb.commands"
        gdb_cmds.write_text(
            "\n".join(
                [
                    "set confirm off",
                    "set pagination off",
                    "set remotetimeout 30",
                    f"target extended-remote 127.0.0.1:{gdb_port}",
                    # 1. GPR write & readback
                    "set $t0 = 0x12345678cafebabe",
                    "set $s0 = 0xfedcba9876543210",
                    "p/x $t0",
                    "p/x $s0",
                    "if $t0 != 0x12345678cafebabe || $s0 != 0xfedcba9876543210",
                    "  quit 1",
                    "end",
                    # 2. CSR read & write
                    "p/x $misa",
                    "if $misa == 0",
                    "  quit 1",
                    "end",
                    "set $mscratch = 0x0badc0de55aa1234",
                    "p/x $mscratch",
                    "if $mscratch != 0x0badc0de55aa1234",
                    "  quit 1",
                    "end",
                    "set $dscratch0 = 0xdeadbeef11223344",
                    "p/x $dscratch0",
                    "if $dscratch0 != 0xdeadbeef11223344",
                    "  quit 1",
                    "end",
                    # 3. Memory 64-bit write & readback via SBA
                    "set {unsigned long long}0x2000 = 0x1122334455667788",
                    "p/x *(unsigned long long*)0x2000",
                    "if *(unsigned long long*)0x2000 != 0x1122334455667788",
                    "  quit 1",
                    "end",
                    # 4. Single-step checks
                    "set $pc = 0x100",
                    "set $s1 = 0",
                    "set $s2 = 0",
                    "set $s3 = 0x2010",
                    "set {unsigned long long}0x2010 = 0",
                    "stepi",
                    "p/x $pc",
                    "p/x $s1",
                    "if $pc != 0x104 || $s1 != 0x10",
                    "  quit 1",
                    "end",
                    "stepi",
                    "p/x $pc",
                    "p/x $s1",
                    "if $pc != 0x108 || $s1 != 0x35",
                    "  quit 1",
                    "end",
                    # 5. Resume to ebreak and verify memory side-effect from core execution
                    "continue",
                    "p/x $pc",
                    "p/x $s2",
                    "p/x *(unsigned long long*)0x2010",
                    "if $pc != 0x11c || $s2 != 0x46 || *(unsigned long long*)0x2010 != 0x46",
                    "  quit 1",
                    "end",
                    "echo GDB_JTAG_GATE_PASS\\n",
                    "disconnect",
                    "quit 0",
                ]
            )
            + "\n",
            encoding="utf-8",
        )

        with ocd_log.open("w", encoding="utf-8") as ol, gdb_log.open("w", encoding="utf-8") as gl:
            ocd_proc = subprocess.Popen(
                [str(openocd_bin), "-f", str(ocd_cfg)],
                stdout=ol,
                stderr=subprocess.STDOUT,
                text=True,
            )
            ready = False
            ocd_deadline = time.monotonic() + (20.0 if corrupt_tdo else 60.0)
            while time.monotonic() < ocd_deadline:
                txt = ocd_log.read_text(encoding="utf-8", errors="replace")
                if "OPENOCD_JTAG_READY" in txt:
                    ready = True
                    break
                if ocd_proc.poll() is not None:
                    break
                time.sleep(0.05)

            if not ready:
                return False, ocd_log.read_text(encoding="utf-8", errors="replace"), ""

            gdb_proc = subprocess.Popen(
                [str(gdb_bin), "-q", "-nx", "-batch", "-x", str(gdb_cmds)],
                stdout=gl,
                stderr=subprocess.STDOUT,
                text=True,
            )
            try:
                gdb_rc = gdb_proc.wait(timeout=180.0)
            except subprocess.TimeoutExpired:
                gdb_proc.kill()
                gdb_proc.wait()
                ocd_txt = ocd_log.read_text(encoding="utf-8", errors="replace")
                gdb_txt = gdb_log.read_text(encoding="utf-8", errors="replace")
                return False, ocd_txt, f"[TIMEOUT after 180s]\n{gdb_txt}"
            ocd_txt = ocd_log.read_text(encoding="utf-8", errors="replace")
            gdb_txt = gdb_log.read_text(encoding="utf-8", errors="replace")
            ok = gdb_rc == 0 and "GDB_JTAG_GATE_PASS" in gdb_txt
            return ok, ocd_txt, gdb_txt
    finally:
        for proc in (gdb_proc, ocd_proc, sim_proc):
            if proc is not None and proc.poll() is None:
                proc.terminate()
                try:
                    proc.wait(timeout=3.0)
                except subprocess.TimeoutExpired:
                    proc.kill()
                    proc.wait()


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, default=REPO_ROOT / "result" / "verify-jtag")
    parser.add_argument("--openocd", default=None, help="Path to openocd (or set OPENOCD)")
    parser.add_argument("--gdb", default=None, help="Path to RISC-V GDB (or set RISCV_GDB)")
    parser.add_argument("--jobs", type=int, default=int(os.environ.get("VERILATOR_JOBS", "2")))
    args = parser.parse_args()

    openocd_bin = resolve_tool(args.openocd, ("OPENOCD",), ("openocd",))
    gdb_bin = resolve_tool(args.gdb, ("RISCV_GDB",), ("riscv64-none-elf-gdb", "riscv64-unknown-elf-gdb"))

    openocd_ver = subprocess.check_output([str(openocd_bin), "--version"], stderr=subprocess.STDOUT, text=True).splitlines()[0]
    gdb_ver = subprocess.check_output([str(gdb_bin), "--version"], stderr=subprocess.STDOUT, text=True).splitlines()[0]

    report: dict[str, object] = {
        "idcode": f"0x{JTAG_IDCODE:08x}",
        "openocd_version": openocd_ver,
        "gdb_version": gdb_ver,
        "negative_controls": [],
    }

    with tempfile.TemporaryDirectory(prefix="ditdah-a3-jtag-") as tmp:
        work = Path(tmp)
        cfg = {
            "resetVector": RAM_BASE,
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
            "jtagIdcode": str(JTAG_IDCODE),
            "debugTriggers": 4,
            "enablePowerCtrl": False,
            "enableDftPins": False,
            "enableTrace": False,
            "enableFormalLayers": False,
            "memoryRegions": [
                {
                    "base": str(RAM_BASE),
                    "size": str(RAM_SIZE),
                    "readable": True,
                    "writable": True,
                    "executable": True,
                    "device": False,
                    "atomic": True,
                    "dataCacheable": False,
                }
            ],
        }
        cfg_path = work / "jtag_cfg.json"
        cfg_path.write_text(json.dumps(cfg, indent=2) + "\n", encoding="utf-8")

        t0 = time.monotonic()
        sv_files: list[Path] = []
        seen_names: set[str] = set()
        for unit in ("DitDahA3JtagDtm", "DitDahA3DmiBridge", "DitDahA3DebugModule", "DitDahA3"):
            udir = work / f"rtl_{unit}"
            subprocess.run(
                [
                    "build-ditdah-a3",
                    "--top",
                    unit,
                    "--config",
                    str(cfg_path),
                    "--no-trace",
                    "--no-formal-layers",
                    "--output",
                    str(udir),
                ],
                cwd=REPO_ROOT,
                check=True,
                stdout=subprocess.DEVNULL,
            )
            for line in (udir / "filelist.f").read_text(encoding="utf-8").splitlines():
                name = line.strip()
                if name and name not in seen_names:
                    seen_names.add(name)
                    sv_files.append(udir / name)
        t_rtl = time.monotonic() - t0

        tb_sv = work / "JtagSystemTb.sv"
        tb_sv.write_text(JTAG_SYSTEM_TB_SV, encoding="utf-8")
        tb_cpp = work / "sim_jtag_rbb.cpp"
        tb_cpp.write_text(JTAG_RBB_CPP, encoding="utf-8")
        waiver = [str(REPO_ROOT / "rtl" / "hardfloat_lint.vlt")] if "DitDahA3FloatLibrary.sv" in seen_names else []
        obj_dir = work / "obj"

        t1 = time.monotonic()
        subprocess.run(
            [
                "verilator",
                "--cc",
                "--exe",
                "--build",
                "-j",
                str(max(1, args.jobs)),
                "-O1",
                "-CFLAGS",
                "-O1",
                "-Wno-DECLFILENAME",
                "-Wno-UNUSED",
                "-Wno-PINCONNECTEMPTY",
                "-Wno-WIDTH",
                "-Wno-UNOPTFLAT",
                *waiver,
                "--top-module",
                "JtagSystemTb",
                "--Mdir",
                str(obj_dir),
                "-o",
                "VJtagSystemTb",
                str(tb_sv),
                *map(str, sv_files),
                str(tb_cpp),
            ],
            cwd=work,
            check=True,
        )
        t_compile = time.monotonic() - t1
        sim_bin = obj_dir / "VJtagSystemTb"

        t2 = time.monotonic()
        ok, ocd_txt, gdb_txt = run_openocd_gdb_session(sim_bin, openocd_bin, gdb_bin, work, corrupt_tdo=False)
        t_pos = time.monotonic() - t2
        if not ok:
            raise RuntimeError(
                f"OpenOCD+GDB JTAG session FAILED:\n--- OpenOCD ---\n{ocd_txt}\n--- GDB ---\n{gdb_txt}"
            )
        print(
            f"PASS OpenOCD+GDB JTAG gate (IDCODE=0x{JTAG_IDCODE:08x}, halt/GPR/CSR/SBA/stepi/resume OK in {t_pos:.2f}s)",
            flush=True,
        )

        t3 = time.monotonic()
        neg_ok, neg_ocd, _ = run_openocd_gdb_session(sim_bin, openocd_bin, gdb_bin, work, corrupt_tdo=True)
        t_neg = time.monotonic() - t3
        if neg_ok:
            raise RuntimeError("Negative control (--corrupt-tdo) unexpectedly PASSED!")
        print(f"PASS negative_control:corrupt_jtag_tdo (CAUGHT in {t_neg:.2f}s)", flush=True)

        report.update(
            {
                "status": "PASS",
                "rtl_gen_s": round(t_rtl, 3),
                "compile_s": round(t_compile, 3),
                "session_s": round(t_pos, 3),
                "checks": ["idcode", "halt", "gpr_rw", "csr_rw", "sba_mem_rw", "stepi", "resume_ebreak"],
                "negative_controls": [{"name": "corrupt_jtag_tdo", "status": "CAUGHT", "elapsed_s": round(t_neg, 3)}],
                "gdb_output": gdb_txt,
                "openocd_neg_excerpt": "\n".join(neg_ocd.splitlines()[-10:]),
            }
        )

    args.output.mkdir(parents=True, exist_ok=True)
    out_path = args.output / "verify_jtag_openocd.json"
    out_path.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
    print(f"OpenOCD+GDB JTAG gate passed -> {out_path}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
