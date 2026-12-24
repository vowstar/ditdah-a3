#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""Verilator 4-wide OoO simulation with online commit-order tandem checking."""

from __future__ import annotations

import argparse
import json
import os
import random
import shutil
import subprocess
import sys
import tempfile
import time
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(REPO_ROOT / "test"))

import amo_stress_gen as amo_gen
import lsu_stress_gen as lsu_gen
import priv_pmp_helpers as pp
import rv64i_model as rv
import rvc_helpers as rvc
import scalar_fp_priv_torture as torture

TB_SV = """\
// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
`include "ref_DitDahA3.sv"
module DitDahA3Tb(
  input          clock,
  input          reset,
  input  [63:0]  hart_id,
  input  [63:0]  time_value,
  input          irq_timer,
  input          irq_software,
  input          irq_external_m,
  input          irq_external_s,
  input          axi_ar_ready,
  output         axi_ar_valid,
  output [47:0]  axi_ar_bits_addr,
  output [1:0]   axi_ar_bits_id,
  output [7:0]   axi_ar_bits_len,
  output [2:0]   axi_ar_bits_size,
  output [1:0]   axi_ar_bits_burst,
  output         axi_r_ready,
  input          axi_r_valid,
  input  [127:0] axi_r_bits_data,
  input  [1:0]   axi_r_bits_id,
  input  [1:0]   axi_r_bits_resp,
  input          axi_r_bits_last,
  input          axi_aw_ready,
  output         axi_aw_valid,
  output [47:0]  axi_aw_bits_addr,
  output [1:0]   axi_aw_bits_id,
  output [7:0]   axi_aw_bits_len,
  output [2:0]   axi_aw_bits_size,
  output [1:0]   axi_aw_bits_burst,
  input          axi_w_ready,
  output         axi_w_valid,
  output [127:0] axi_w_bits_data,
  output [15:0]  axi_w_bits_strb,
  output         axi_w_bits_last,
  output         axi_b_ready,
  input          axi_b_valid,
  input  [1:0]   axi_b_bits_id,
  input  [1:0]   axi_b_bits_resp,
  output         status_trapped,
  output         status_busy,
  output         dv_valid,
  output [2:0]   dv_retire_count,
  output [63:0]  dv_order,
  output [255:0] dv_pc,
  output [127:0] dv_insn,
  output [255:0] dv_next_pc,
  output [19:0]  dv_rd,
  output [3:0]   dv_rd_write,
  output [3:0]   dv_frd_write,
  output [19:0]  dv_fflags,
  output [1:0]   dv_priv,
  output [255:0] dv_value,
  output [3:0]   dv_trap,
  output [255:0] dv_cause,
  output [255:0] dv_tval,
  output         dv_mem_valid,
  output         dv_mem_write,
  output [63:0]  dv_mem_addr,
  output [7:0]   dv_mem_mask,
  output [63:0]  dv_mem_data
);
  DitDahA3 dut (
    .clock             (clock),
    .reset             (reset),
    .hartId            (hart_id),
    .timeValue         (time_value),
    .irqTimer          (irq_timer),
    .irqSoftware       (irq_software),
    .irqExternalM      (irq_external_m),
    .irqExternalS      (irq_external_s),
    .axi_ar_ready      (axi_ar_ready),
    .axi_ar_valid      (axi_ar_valid),
    .axi_ar_bits_addr  (axi_ar_bits_addr),
    .axi_ar_bits_id    (axi_ar_bits_id),
    .axi_ar_bits_len   (axi_ar_bits_len),
    .axi_ar_bits_size  (axi_ar_bits_size),
    .axi_ar_bits_burst (axi_ar_bits_burst),
    .axi_r_ready       (axi_r_ready),
    .axi_r_valid       (axi_r_valid),
    .axi_r_bits_data   (axi_r_bits_data),
    .axi_r_bits_id     (axi_r_bits_id),
    .axi_r_bits_resp   (axi_r_bits_resp),
    .axi_r_bits_last   (axi_r_bits_last),
    .axi_aw_ready      (axi_aw_ready),
    .axi_aw_valid      (axi_aw_valid),
    .axi_aw_bits_addr  (axi_aw_bits_addr),
    .axi_aw_bits_id    (axi_aw_bits_id),
    .axi_aw_bits_len   (axi_aw_bits_len),
    .axi_aw_bits_size  (axi_aw_bits_size),
    .axi_aw_bits_burst (axi_aw_bits_burst),
    .axi_w_ready       (axi_w_ready),
    .axi_w_valid       (axi_w_valid),
    .axi_w_bits_data   (axi_w_bits_data),
    .axi_w_bits_strb   (axi_w_bits_strb),
    .axi_w_bits_last   (axi_w_bits_last),
    .axi_b_ready       (axi_b_ready),
    .axi_b_valid       (axi_b_valid),
    .axi_b_bits_id     (axi_b_bits_id),
    .axi_b_bits_resp   (axi_b_bits_resp),
    .status_trapped    (status_trapped),
    .status_busy       (status_busy)
  );

  assign dv_valid        = dut.`ref_DitDahA3_valid;
  assign dv_retire_count = dut.`ref_DitDahA3_retireCount;
  assign dv_order        = dut.`ref_DitDahA3_order;
  assign dv_pc           = dut.`ref_DitDahA3_pc;
  assign dv_insn         = dut.`ref_DitDahA3_instruction;
  assign dv_next_pc      = dut.`ref_DitDahA3_nextPc;
  assign dv_rd           = dut.`ref_DitDahA3_rd;
  assign dv_rd_write     = dut.`ref_DitDahA3_rdWrite;
  assign dv_frd_write    = dut.`ref_DitDahA3_frdWrite;
  assign dv_fflags       = dut.`ref_DitDahA3_fflags;
  assign dv_priv         = dut.`ref_DitDahA3_priv;
  assign dv_value        = dut.`ref_DitDahA3_value;
  assign dv_trap         = dut.`ref_DitDahA3_trap;
  assign dv_cause        = dut.`ref_DitDahA3_cause;
  assign dv_tval         = dut.`ref_DitDahA3_tval;
  assign dv_mem_valid    = dut.`ref_DitDahA3_memValid;
  assign dv_mem_write    = dut.`ref_DitDahA3_memWrite;
  assign dv_mem_addr     = dut.`ref_DitDahA3_memAddr;
  assign dv_mem_mask     = dut.`ref_DitDahA3_memMask;
  assign dv_mem_data     = dut.`ref_DitDahA3_memData;
endmodule
"""

SIM_CPP = r"""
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
#include "VDitDahA3Tb.h"
#include "verilated.h"

struct ReadTxn {
  uint64_t addr;
  uint8_t id;
  uint8_t len;
  uint8_t beat;
  uint64_t ready_cycle;
};

struct WriteAddrTxn {
  uint64_t addr;
  uint8_t id;
  uint8_t len;
};

struct WriteBeat {
  uint32_t data[4];
  uint16_t strb;
  bool last;
};

struct WriteResp {
  uint8_t id;
  uint8_t resp;
  uint64_t ready_cycle;
};

static inline uint64_t get_u64_lane(const uint32_t *w, int lane) {
  return (uint64_t(w[lane * 2 + 1]) << 32) | uint64_t(w[lane * 2]);
}

static inline uint32_t get_u32_lane(const uint32_t *w, int lane) {
  return w[lane];
}

static inline uint32_t get_u5_lane(uint32_t packed, int lane) {
  return (packed >> (lane * 5)) & 0x1Fu;
}

int main(int argc, char **argv) {
  Verilated::commandArgs(argc, argv);
  if (argc < 4) {
    std::fprintf(stderr, "Usage: %s <prog.bin> <trace.jsonl> <max_cycles> [latency_mode]\n", argv[0]);
    return 2;
  }
  const char *bin_path = argv[1];
  const char *trace_path = argv[2];
  uint64_t max_cycles = std::strtoull(argv[3], nullptr, 10);
  int latency_mode = (argc >= 5) ? std::atoi(argv[4]) : 0;
  int stop_mode = (argc >= 6) ? std::atoi(argv[5]) : 0; // 0=first trap, 1=cause 3/11, 2=irq+ebreak, 3=periodic irq+ebreak

  constexpr size_t MEM_SIZE = 1048576;
  std::vector<uint8_t> mem(MEM_SIZE, 0);
  {
    std::ifstream ifs(bin_path, std::ios::binary);
    if (!ifs) {
      std::fprintf(stderr, "Failed to open %s\n", bin_path);
      return 2;
    }
    ifs.read(reinterpret_cast<char *>(mem.data()), MEM_SIZE);
  }

  FILE *tf = std::fopen(trace_path, "w");
  if (!tf) {
    std::fprintf(stderr, "Failed to open %s\n", trace_path);
    return 2;
  }

  auto *dut = new VDitDahA3Tb;
  dut->clock = 0;
  dut->reset = 1;
  dut->hart_id = 0;
  dut->time_value = 0;
  dut->irq_timer = 0;
  dut->irq_software = 0;
  dut->irq_external_m = 0;
  dut->irq_external_s = 0;
  dut->axi_ar_ready = 0;
  dut->axi_r_valid = 0;
  dut->axi_r_bits_id = 0;
  dut->axi_r_bits_resp = 0;
  dut->axi_r_bits_last = 1;
  dut->axi_aw_ready = 0;
  dut->axi_w_ready = 0;
  dut->axi_b_valid = 0;
  dut->axi_b_bits_id = 0;
  dut->axi_b_bits_resp = 0;
  for (int i = 0; i < 4; ++i) dut->axi_r_bits_data[i] = 0;

  auto tick = [&]() {
    dut->clock = 0;
    dut->eval();
    dut->clock = 1;
    dut->eval();
  };

  for (int i = 0; i < 4; ++i) tick();
  dut->reset = 0;

  std::deque<ReadTxn> rd_q;
  std::deque<WriteAddrTxn> aw_q;
  std::deque<WriteBeat> w_q;
  std::deque<WriteResp> b_q;
  uint8_t cur_w_beat = 0;
  uint8_t cur_w_resp = 0;

  uint64_t total_retired = 0;
  uint64_t max_retire_width = 0;
  uint64_t active_cycles = 0;
  bool saw_stop = false;
  bool irq_t_done = false, irq_s_done = false, irq_e_done = false;
  bool irq_t_pend = false;

  for (uint64_t cyc = 0; cyc < max_cycles; ++cyc) {
    dut->time_value = cyc;
    if (stop_mode == 2) {
      dut->irq_timer      = (!irq_t_done && cyc >= 120) ? 1 : 0;
      dut->irq_software   = (!irq_s_done && cyc >= 240) ? 1 : 0;
      dut->irq_external_m = (!irq_e_done && cyc >= 360) ? 1 : 0;
    } else if (stop_mode == 3) {
      if (cyc >= 40 && ((cyc - 40) % 96) == 0) irq_t_pend = true;
      dut->irq_timer = irq_t_pend ? 1 : 0;
    }
    // Drive combinational AXI slave ready/valid before posedge.
    bool ar_rdy = (rd_q.size() < 16) && ((latency_mode == 0) || ((cyc % 3) != 1));
    bool aw_rdy = (aw_q.size() < 4)  && ((latency_mode == 0) || ((cyc % 4) != 2));
    bool w_rdy  = (w_q.size() < 16)  && ((latency_mode == 0) || ((cyc % 5) != 3));
    dut->axi_ar_ready = ar_rdy ? 1 : 0;
    dut->axi_aw_ready = aw_rdy ? 1 : 0;
    dut->axi_w_ready  = w_rdy  ? 1 : 0;

    if (!rd_q.empty() && rd_q.front().ready_cycle <= cyc) {
      dut->axi_r_valid = 1;
      dut->axi_r_bits_id = rd_q.front().id;
      dut->axi_r_bits_last = (rd_q.front().beat == rd_q.front().len) ? 1 : 0;
      uint64_t a = (rd_q.front().addr & ~0xFULL) + uint64_t(rd_q.front().beat) * 16ULL;
      if (a + 16 <= MEM_SIZE) {
        dut->axi_r_bits_resp = 0;
        for (int k = 0; k < 4; ++k) {
          uint32_t word = 0;
          std::memcpy(&word, &mem[a + k * 4], 4);
          dut->axi_r_bits_data[k] = word;
        }
      } else {
        dut->axi_r_bits_resp = 2;
        for (int k = 0; k < 4; ++k) dut->axi_r_bits_data[k] = 0;
      }
    } else {
      dut->axi_r_valid = 0;
    }

    if (!b_q.empty() && b_q.front().ready_cycle <= cyc) {
      dut->axi_b_valid = 1;
      dut->axi_b_bits_id = b_q.front().id;
      dut->axi_b_bits_resp = b_q.front().resp;
    } else {
      dut->axi_b_valid = 0;
    }

    dut->clock = 0;
    dut->eval();

    // Sample DV retirement probes and AXI handshakes right before posedge.
    if (dut->dv_valid && dut->dv_retire_count > 0) {
      uint32_t rc = dut->dv_retire_count;
      if (rc > max_retire_width) max_retire_width = rc;
      uint64_t base_order = dut->dv_order;
      for (uint32_t l = 0; l < rc; ++l) {
        uint64_t pc     = get_u64_lane(dut->dv_pc.data(), l);
        uint32_t insn   = get_u32_lane(dut->dv_insn.data(), l);
        uint64_t npc    = get_u64_lane(dut->dv_next_pc.data(), l);
        uint32_t rd     = get_u5_lane(dut->dv_rd, l);
        uint32_t rd_wr  = (dut->dv_rd_write >> l) & 1u;
        uint32_t frd_wr = (dut->dv_frd_write >> l) & 1u;
        uint32_t fflg   = get_u5_lane(dut->dv_fflags, l);
        uint32_t priv   = dut->dv_priv & 3u;
        uint64_t val    = get_u64_lane(dut->dv_value.data(), l);
        uint32_t trp    = (dut->dv_trap >> l) & 1u;
        uint64_t cause  = get_u64_lane(dut->dv_cause.data(), l);
        uint64_t tval   = get_u64_lane(dut->dv_tval.data(), l);
        uint32_t mv     = (l == 0) ? (dut->dv_mem_valid & 1u) : 0u;
        uint32_t mw     = (l == 0 && mv) ? (dut->dv_mem_write & 1u) : 0u;
        uint64_t ma     = (l == 0 && mv) ? dut->dv_mem_addr : 0ULL;
        uint32_t mm     = (l == 0 && mv) ? (dut->dv_mem_mask & 0xFFu) : 0u;
        uint64_t md     = (l == 0 && mv) ? dut->dv_mem_data : 0ULL;
        std::fprintf(
          tf,
          "{\"order\":%llu,\"pc\":%llu,\"insn\":%u,\"next_pc\":%llu,\"rd\":%u,\"rd_write\":%u,\"frd_write\":%u,\"fflags\":%u,\"priv\":%u,\"value\":%llu,\"trap\":%u,\"cause\":%llu,\"tval\":%llu,\"mem_valid\":%u,\"mem_write\":%u,\"mem_addr\":%llu,\"mem_mask\":%u,\"mem_data\":%llu}\n",
          (unsigned long long)(base_order + l),
          (unsigned long long)pc,
          insn,
          (unsigned long long)npc,
          rd,
          rd_wr,
          frd_wr,
          fflg,
          priv,
          (unsigned long long)val,
          trp,
          (unsigned long long)cause,
          (unsigned long long)tval,
          mv,
          mw,
          (unsigned long long)ma,
          mm,
          (unsigned long long)md
        );
        if (!trp) total_retired++;
        if (trp) {
          if (stop_mode == 2) {
            if (cause == 0x8000000000000007ULL) irq_t_done = true;
            if (cause == 0x8000000000000003ULL) irq_s_done = true;
            if (cause == 0x800000000000000bULL) irq_e_done = true;
            if (cause == 3ULL) saw_stop = true;
          } else if (stop_mode == 3) {
            if (cause == 0x8000000000000007ULL) irq_t_pend = false;
            if (cause == 3ULL) saw_stop = true;
          } else if (stop_mode == 1) {
            if (cause == 3ULL || cause == 11ULL) saw_stop = true;
          } else {
            saw_stop = true;
          }
        }
      }
    }

    uint64_t lat = (latency_mode == 0) ? 1 : (1 + (cyc % 3));
    bool ar_fire = dut->axi_ar_valid && dut->axi_ar_ready;
    bool r_fire  = dut->axi_r_valid && dut->axi_r_ready;
    bool aw_fire = dut->axi_aw_valid && dut->axi_aw_ready;
    bool w_fire  = dut->axi_w_valid && dut->axi_w_ready;
    bool b_fire  = dut->axi_b_valid && dut->axi_b_ready;

    uint64_t sampled_ar_addr = dut->axi_ar_bits_addr;
    uint8_t sampled_ar_id = dut->axi_ar_bits_id;
    uint8_t sampled_ar_len = dut->axi_ar_bits_len;
    uint64_t sampled_aw_addr = dut->axi_aw_bits_addr;
    uint8_t sampled_aw_id = dut->axi_aw_bits_id;
    uint8_t sampled_aw_len = dut->axi_aw_bits_len;
    WriteBeat sampled_w{};
    for (int k = 0; k < 4; ++k) sampled_w.data[k] = dut->axi_w_bits_data[k];
    sampled_w.strb = dut->axi_w_bits_strb;
    sampled_w.last = dut->axi_w_bits_last != 0;

    // Posedge
    dut->clock = 1;
    dut->eval();

    if (r_fire) {
      if (rd_q.front().beat == rd_q.front().len) {
        rd_q.pop_front();
      } else {
        rd_q.front().beat++;
      }
    }
    if (ar_fire) rd_q.push_back({sampled_ar_addr, sampled_ar_id, sampled_ar_len, 0, cyc + lat});
    if (b_fire) b_q.pop_front();
    if (aw_fire) aw_q.push_back({sampled_aw_addr, sampled_aw_id, sampled_aw_len});
    if (w_fire) w_q.push_back(sampled_w);
    while (!aw_q.empty() && !w_q.empty()) {
      WriteBeat wb = w_q.front();
      w_q.pop_front();
      uint64_t a = (aw_q.front().addr & ~0xFULL) + uint64_t(cur_w_beat) * 16ULL;
      if (a + 16 <= MEM_SIZE) {
        for (int b = 0; b < 16; ++b) {
          if ((wb.strb >> b) & 1u) {
            uint8_t byte_val = (wb.data[b / 4] >> ((b % 4) * 8)) & 0xFFu;
            mem[a + b] = byte_val;
          }
        }
      } else {
        cur_w_resp = 2;
      }
      cur_w_beat++;
      if (wb.last || cur_w_beat > aw_q.front().len) {
        b_q.push_back({aw_q.front().id, cur_w_resp, cyc + lat});
        aw_q.pop_front();
        cur_w_beat = 0;
        cur_w_resp = 0;
      }
    }

    active_cycles = cyc + 1;
    if (saw_stop) break;
  }

  std::fclose(tf);
  std::printf(
    "{\"retired\":%llu,\"cycles\":%llu,\"max_retire_width\":%llu,\"trapped\":%d,\"ipc\":%.4f}\n",
    (unsigned long long)total_retired,
    (unsigned long long)(active_cycles > 0 ? active_cycles : 1),
    (unsigned long long)max_retire_width,
    saw_stop ? 1 : 0,
    double(total_retired) / double(active_cycles > 0 ? active_cycles : 1)
  );
  delete dut;
  return saw_stop ? 0 : 1;
}
"""


def words_to_bytes(words: list[int]) -> bytes:
    buf = bytearray(len(words) * 4)
    for i, w in enumerate(words):
        buf[i * 4:(i + 1) * 4] = int(w & rv.MASK32).to_bytes(4, "little")
    return bytes(buf)


def build_programs() -> dict[str, tuple[bytes, int]]:
    progs: dict[str, tuple[bytes, int]] = {}

    # 1. ILP wide-retire benchmark: independent ALU ops + OoO completion behind head Load -> 4-wide retire & IPC > 1.0.
    p1: list[int] = []
    p1.append(rv.LUI(28, 0x10000))
    for r in range(1, 25):
        p1.append(rv.ADDI(r, 0, r * 3))
    # Load at ROB head while 3+ younger independent ALU ops complete OoO -> triggers 4-wide simultaneous retire.
    p1.append(rv.LD(27, 28, 0))
    p1.append(rv.ADDI(1, 1, 7))
    p1.append(rv.ADDI(2, 2, 11))
    p1.append(rv.ADDI(3, 3, 13))
    p1.append(rv.ADDI(4, 4, 17))
    for _ in range(16):
        for r in range(1, 25):
            p1.append(rv.ADDI(r, r, 1))
    for r in range(1, 24, 2):
        p1.append(rv.ADD(r, r, r + 1))
    p1.append(rv.ECALL())
    progs["ilp_wide_retire"] = (words_to_bytes(p1), 0)

    # 2. Intra-group 6-pair RAW / WAW hazards + x0 suppression.
    p2 = [
        rv.ADDI(1, 0, 10),
        rv.ADDI(1, 1, 5),      # RAW + WAW on x1 inside same 4-wide bundle
        rv.ADD(2, 1, 1),       # RAW from lane 1
        rv.ADD(1, 2, 1),       # RAW from lanes 1 & 2 + WAW on x1
        rv.ADDI(0, 1, 99),     # x0 write must be suppressed
        rv.ADD(3, 0, 1),       # must read 0 for x0
        rv.SUB(4, 3, 2),
        rv.XOR(4, 4, 1),
        rv.OR(4, 4, 3),        # WAW + RAW chain
        rv.AND(4, 4, 2),
        rv.ADD(5, 4, 1),
        rv.ADD(6, 5, 4),
        rv.ECALL(),
    ]
    progs["raw_waw_intra_group"] = (words_to_bytes(p2), 0)

    # 3. Exhaustive RV64I 64-bit and 32-bit *W ALU ops (sign extensions & shift boundaries).
    p3 = [
        rv.LUI(1, 0x80000000),        # sign-extended to 0xffffffff80000000
        rv.AUIPC(2, 0x12345000),
        rv.ADDI(3, 0, -1),
        rv.ADDI(4, 0, 17),
        rv.SLTI(5, 3, 0),             # -1 < 0 -> 1
        rv.SLTIU(6, 3, 1),            # 0xffff... < 1 -> 0
        rv.XORI(7, 4, -1),
        rv.ORI(8, 4, 0x100),
        rv.ANDI(9, 7, 0x55),
        rv.SLLI(10, 4, 35),
        rv.SRLI(11, 10, 33),
        rv.SRAI(12, 1, 4),            # arithmetic right shift preserves sign
        rv.ADDIW(13, 1, -1),          # 0x80000000 - 1 = 0x7fffffff
        rv.SLLIW(14, 4, 28),          # sign-extends bit 31
        rv.SRLIW(15, 14, 4),
        rv.SRAIW(16, 14, 4),
        rv.ADD(17, 10, 12),
        rv.SUB(18, 12, 10),
        rv.SLL(19, 4, 4),
        rv.SLT(20, 3, 4),
        rv.SLTU(21, 3, 4),
        rv.XOR(22, 17, 18),
        rv.SRL(23, 1, 4),
        rv.SRA(24, 1, 4),
        rv.OR(25, 22, 23),
        rv.AND(26, 25, 24),
        rv.ADDW(27, 13, 4),           # overflows bit 31 -> negative sign ext
        rv.SUBW(28, 13, 14),
        rv.ADDI(11, 0, 35),           # shamt >= 32 tests 5-bit masking on *W shifts
        rv.SLLW(29, 13, 11),
        rv.SRLW(30, 14, 11),
        rv.SRAW(31, 14, 11),
        rv.ECALL(),
    ]
    progs["alu_64_and_32w"] = (words_to_bytes(p3), 0)

    # 4. Branch mispredict rollback, non-16B targets, JAL/JALR LSB clear, back-to-back branches in same 16B line.
    p4 = [
        # 0x00
        rv.ADDI(1, 0, 5),
        rv.ADDI(2, 0, 5),
        rv.BEQ(1, 2, 12),             # 0x08: taken -> 0x14 (non-16B aligned, lane 1!)
        rv.ADDI(1, 0, 999),           # 0x0c: wrong-path MUST be squashed!
        # 0x10
        rv.ADDI(2, 0, 888),           # 0x10: wrong-path MUST be squashed!
        rv.BNE(1, 2, 12),             # 0x14: not-taken (same 16B line as next branch!)
        rv.BLT(1, 2, 12),             # 0x18: not-taken (tests max-1-branch truncation!)
        rv.BGE(1, 2, 12),             # 0x1c: taken -> 0x28 (lane 2!)
        # 0x20
        rv.ADDI(1, 0, 777),           # 0x20: wrong-path
        rv.ADDI(2, 0, 666),           # 0x24: wrong-path
        rv.ADDI(3, 0, -3),            # 0x28
        rv.BLTU(1, 3, 12),            # 0x2c: 5 < 0xffff...fd -> taken -> 0x38
        # 0x30
        rv.ADDI(3, 0, 555),           # 0x30: wrong-path
        rv.ADDI(4, 0, 444),           # 0x34: wrong-path
        rv.BGEU(3, 1, 8),             # 0x38: taken -> 0x40
        rv.ADDI(3, 0, 333),           # 0x3c: wrong-path
        # 0x40: loop 6 iterations accumulating x5 += x6
        rv.ADDI(5, 0, 0),             # 0x40
        rv.ADDI(6, 0, 6),             # 0x44
        rv.ADD(5, 5, 6),              # 0x48 (loop)
        rv.ADDI(6, 6, -1),            # 0x4c
        rv.BNE(6, 0, -8),             # 0x50 -> 0x48
        rv.JAL(7, 12),                # 0x54: x7=0x58, jump -> 0x60
        rv.ADDI(5, 0, 222),           # 0x58: wrong-path
        rv.ADDI(5, 0, 111),           # 0x5c: wrong-path
        # 0x60: JALR with LSB=1 cleared to 0x70
        rv.ADDI(8, 0, 0x71),          # 0x60 (odd address -> JALR clears bit 0!)
        rv.JALR(9, 8, 0),             # 0x64: x9=0x68, jump -> 0x70
        rv.ADDI(5, 0, 123),           # 0x68: wrong-path
        rv.ADDI(5, 0, 456),           # 0x6c: wrong-path
        # 0x70
        rv.ADD(10, 5, 7),             # 0x70
        rv.ADD(10, 10, 9),            # 0x74
        rv.ECALL(),                   # 0x78
    ]
    progs["branch_mispredict_rollback"] = (words_to_bytes(p4), 0)

    # 5. Load/Store across all byte/half/word/dword widths and offsets + AXI jitter.
    p5 = [
        rv.LUI(1, 0x10000),           # base = 0x10000
        rv.ADDI(2, 0, -19),           # 0xffffffffffffffed
        rv.LUI(3, 0xdeadb000),
        rv.ADDI(3, 3, 0x4ef),         # 0xffffffffdeadb4ef
        rv.SLLI(4, 3, 20),
        rv.XOR(4, 4, 2),
        # Store at diverse offsets inside 16B line (0, 8, 1, 2, 4, 12, 15)
        rv.SD(1, 4, 0),
        rv.SD(1, 3, 8),
        rv.SB(1, 2, 16),
        rv.SB(1, 3, 31),
        rv.SH(1, 3, 18),
        rv.SW(1, 3, 20),
        rv.FENCE(),
        # Load back signed & unsigned
        rv.LD(10, 1, 0),
        rv.LD(11, 1, 8),
        rv.LB(12, 1, 16),
        rv.LBU(13, 1, 16),
        rv.LB(14, 1, 31),
        rv.LBU(15, 1, 31),
        rv.LH(16, 1, 18),
        rv.LHU(17, 1, 18),
        rv.LW(18, 1, 20),
        rv.LWU(19, 1, 20),
        rv.LD(0, 1, 0),               # load targeting x0 must execute without mutating x0
        rv.ADD(25, 0, 10),
        # Loop storing and summing 8 uint64 words
        rv.ADDI(20, 1, 64),
        rv.ADDI(21, 0, 8),
        rv.ADDI(22, 0, 1),
        # 0x68: store loop
        rv.SD(20, 22, 0),
        rv.ADDI(20, 20, 8),
        rv.ADDI(22, 22, 3),
        rv.ADDI(21, 21, -1),
        rv.BNE(21, 0, -16),
        # load & sum loop
        rv.ADDI(20, 1, 64),
        rv.ADDI(21, 0, 8),
        rv.ADDI(23, 0, 0),
        rv.LD(24, 20, 0),
        rv.ADD(23, 23, 24),
        rv.ADDI(20, 20, 8),
        rv.ADDI(21, 21, -1),
        rv.BNE(21, 0, -16),
        rv.ECALL(),
    ]
    progs["load_store_memory_loop"] = (words_to_bytes(p5), 1)  # latency_mode=1 exercises AXI jitter!

    # 6. Precise ROB-head traps (EBREAK and Illegal instruction with speculative younger ops).
    p6_ebreak = [
        rv.ADDI(1, 0, 42),
        rv.ADDI(2, 1, 8),
        rv.EBREAK(),
        rv.ADDI(1, 0, 999),           # younger op MUST NOT retire!
        rv.ADDI(3, 0, 777),
    ]
    progs["trap_ebreak_precise"] = (words_to_bytes(p6_ebreak), 0)

    p6_illegal = [
        rv.ADDI(1, 0, 7),
        rv.ADDI(2, 1, 9),
        0xFFFFFFFF,                   # illegal instruction
        rv.ADDI(1, 0, 123),           # younger op MUST NOT retire!
        rv.ECALL(),
    ]
    progs["trap_illegal_precise"] = (words_to_bytes(p6_illegal), 0)

    # 7. LSU misaligned load/store and out-of-range access fault traps.
    p7_misld = [
        rv.LUI(1, 0x10000),
        rv.LD(2, 1, 4),               # misaligned LD (cause 4, tval=0x10004)
        rv.ADDI(3, 0, 99),
    ]
    progs["trap_load_misaligned"] = (words_to_bytes(p7_misld), 0)

    p7_misst = [
        rv.LUI(1, 0x10000),
        rv.SW(1, 1, 2),               # misaligned SW (cause 6, tval=0x10002)
        rv.ADDI(3, 0, 99),
    ]
    progs["trap_store_misaligned"] = (words_to_bytes(p7_misst), 0)

    p7_acc = [
        rv.LUI(1, 0x200000),          # 2 MiB (beyond 1 MiB region)
        rv.LW(2, 1, 0),               # load access fault (cause 5, tval=0x200000)
        rv.ADDI(3, 0, 99),
    ]
    progs["trap_load_access_fault"] = (words_to_bytes(p7_acc), 0)

    p7_st_acc = [
        rv.LUI(1, 0x200000),          # 2 MiB (beyond 1 MiB region)
        rv.SW(1, 1, 0),               # store access fault (cause 7, tval=0x200000)
        rv.ADDI(3, 0, 99),
    ]
    progs["trap_store_access_fault"] = (words_to_bytes(p7_st_acc), 0)

    # Under RV64C, 2-byte aligned JALR target (0x12) is legal and executes a compressed op cleanly.
    p7_c_jalr = rvc.pack_mixed_stream([
        (32, rv.ADDI(1, 0, 0x12)),      # 0x00
        (32, rv.JALR(2, 1, 0)),         # 0x04 -> jumps to 0x12 (2-byte aligned)
        (32, rv.ADDI(3, 0, 99)),        # 0x08 wrong-path
        (32, rv.ADDI(3, 0, 88)),        # 0x0c wrong-path
        (16, rvc.c_li(4, 15)),          # 0x10 skipped
        (16, rvc.c_li(8, 21)),          # 0x12 target!
        (16, rvc.c_add(8, 2)),          # 0x14 x8 = 21 + 8 = 29
        (16, rvc.c_ebreak()),           # 0x16 trap
    ])
    progs["rvc_2byte_jalr_target"] = (p7_c_jalr, 0)

    p7_ifault = [
        rv.LUI(1, 0x200000),          # 2 MiB (outside executable memory region)
        rv.JALR(0, 1, 0),             # jump into non-executable address -> fetch access fault (cause 1)
        rv.ADDI(3, 0, 99),
    ]
    progs["trap_insn_access_fault"] = (words_to_bytes(p7_ifault), 0)

    # 8. Mixed RV64C (16-bit) + RV64I (32-bit) + explicit 16B-line straddling 32-bit instructions (at offset 0x0e, 0x1e).
    p8_items: list[tuple[int, int]] = [
        # Bytes 0x00..0x0d (4 + 5*2 = 14 bytes) -> places next 32-bit op at 0x0e (STRADDLES 0x10!)
        (32, rv.LUI(2, 0x10000)),       # 0x00: x2 (sp) = 0x10000
        (16, rvc.c_addi16sp(16)),       # 0x04: sp = 0x10010
        (16, rvc.c_addi4spn(8, 16)),    # 0x06: x8 = sp + 16 = 0x10020
        (16, rvc.c_li(9, 13)),          # 0x08: x9 = 13
        (16, rvc.c_li(10, -5)),         # 0x0a: x10 = -5
        (16, rvc.c_add(9, 10)),         # 0x0c: x9 = 8
        (32, rv.ADDI(11, 9, 100)),      # 0x0e..0x11: STRADDLES 16B boundary! x11 = 108
        # Bytes 0x12..0x1d (12 bytes = 6 x 16-bit ops) -> places next 32-bit BNE at 0x1e (STRADDLES 0x20!)
        (16, rvc.c_slli(11, 2)),        # 0x12: x11 = 432
        (16, rvc.c_srli(11, 1)),        # 0x14: x11 = 216
        (16, rvc.c_srai(10, 1)),        # 0x16: x10 = -3
        (16, rvc.c_andi(11, 0x1f)),     # 0x18: x11 = 24
        (16, rvc.c_sd(11, 8, 8)),       # 0x1a: mem[x8+8] = 24 (c_sd(rs2, rs1, uimm))
        (16, rvc.c_ld(12, 8, 8)),       # 0x1c: x12 = 24
        (32, rv.BNE(12, 0, 8)),         # 0x1e..0x21: STRADDLES 16B boundary! taken -> 0x26
        (16, rvc.c_li(12, 31)),         # 0x22: wrong-path
        (16, rvc.c_li(11, 31)),         # 0x24: wrong-path
        (16, rvc.c_sdsp(12, 8)),        # 0x26: mem[sp+8] = 2
        (16, rvc.c_ldsp(13, 8)),        # 0x28: x13 = 2
        (16, rvc.c_addiw(13, -5)),      # 0x2a: x13 = -3
        (16, rvc.c_addw(13, 9)),        # 0x2c: x13 = 10
        (16, rvc.c_subw(13, 12)),       # 0x2e: x13 = 8
        (16, rvc.c_xor(13, 9)),         # 0x30
        (16, rvc.c_or(13, 11)),         # 0x32
        (16, rvc.c_and(13, 9)),         # 0x34
        (16, rvc.c_mv(14, 13)),         # 0x36
        (16, rvc.c_bnez(14, 4)),        # 0x38: taken -> 0x3c (or not-taken -> 0x3a)
        (16, rvc.c_nop()),              # 0x3a
        (16, rvc.c_beqz(14, 4)),        # 0x3c
        (16, rvc.c_j(4)),               # 0x3e -> 0x42
        (16, rvc.c_li(14, -1)),         # 0x40 wrong-path
        (16, rvc.c_ebreak()),           # 0x42 trap
    ]
    progs["rvc_mixed_and_16b_straddle"] = (rvc.pack_mixed_stream(p8_items), 1)

    # 9. Illegal 16-bit compressed encoding (0x0000) -> precise trap cause=2, tval=0.
    p9 = rvc.pack_mixed_stream([
        (16, rvc.c_li(8, 7)),
        (16, rvc.c_addi(8, 3)),
        (16, 0x0000),                   # illegal compressed encoding
        (16, rvc.c_li(8, 31)),          # younger op MUST NOT retire
    ])
    progs["rvc_illegal_precise"] = (p9, 0)

    # 10. BPU TAGE loop + nested RAS call/return chain.
    p10 = [
        # 0x00: main loop calling helper 16 times
        rv.ADDI(5, 0, 16),              # 0x00: loop counter
        rv.ADDI(6, 0, 0),               # 0x04: accumulator
        # 0x08: loop body
        rv.JAL(1, 20),                  # 0x08: call fn_a at 0x1c (RAS push 0x0c)
        rv.ADDI(5, 5, -1),              # 0x0c
        rv.BNE(5, 0, -8),               # 0x10: back to 0x08 (trained taken!)
        rv.ECALL(),                     # 0x14: done
        rv.NOP(),                       # 0x18
        # 0x1c: fn_a (calls fn_b)
        rv.ADDI(10, 1, 0),              # 0x1c: save ra
        rv.JAL(1, 16),                  # 0x20: call fn_b at 0x30 (RAS push 0x24)
        rv.ADDI(6, 6, 3),               # 0x24
        rv.JALR(0, 10, 0),              # 0x28: ret to caller (not x1)
        rv.NOP(),                       # 0x2c
        # 0x30: fn_b (returns via x1 -> RAS pop!)
        rv.ADDI(6, 6, 5),               # 0x30
        rv.JALR(0, 1, 0),               # 0x34: ret via x1 (RAS pop -> 0x24!)
    ]
    progs["bpu_loop_and_ras_calls"] = (words_to_bytes(p10), 0)

    # 11. Out-of-order multi-branch recovery: older branch depends on slow AXI Load while younger branches mispredict first!
    p11 = [
        # 0x00
        rv.LUI(1, 0x10000),             # 0x00
        rv.ADDI(2, 0, 1),               # 0x04
        rv.SD(1, 2, 0),                 # 0x08: store 1 to mem[0x10000]
        rv.ADDI(3, 0, 5),               # 0x0c
        # 0x10: slow load feeding OLDER branch A, immediately followed by ready YOUNGER branches B & C!
        rv.LD(4, 1, 0),                 # 0x10: slow AXI load -> x4 = 1
        rv.BEQ(4, 2, 24),               # 0x14: OLDER branch A (waits on Load x4; will resolve TAKEN -> 0x2c!)
        rv.ADDI(7, 0, 10),              # 0x18: speculative behind A
        rv.BNE(3, 0, 12),               # 0x1c: YOUNGER branch B (operands READY immediately -> resolves & mispredicts BEFORE A!)
        # 0x20
        rv.ADDI(7, 0, 999),             # 0x20: wrong-path behind B
        rv.ADDI(3, 0, 888),             # 0x24: wrong-path behind B
        rv.ADDI(7, 7, 1),               # 0x28: B's target (ALSO wrong-path behind A! Must be squashed when A resolves!)
        # 0x2c: A's true target!
        rv.ADD(8, 4, 3),                # 0x2c: x8 = 1 + 5 = 6 (x7 MUST remain 0!)
        rv.ADD(9, 8, 7),                # 0x30: x9 = 6 + 0 = 6
        rv.ECALL(),                     # 0x34
    ]
    progs["ooo_nested_branch_recovery"] = (words_to_bytes(p11), 1)

    # 12. Deterministic constrained-random RV64IC torture stream (ALU, RVC, forward branches, loads/stores, AXI jitter).
    rng = random.Random(20261217)
    p12_items: list[tuple[int, int]] = [
        (32, rv.LUI(2, 0x10000)),       # sp = 0x10000 (safe data RAM base)
        (32, rv.ADDI(8, 2, 64)),        # x8 = 0x10040 (compressed base reg)
    ]
    for r in range(9, 16):
        p12_items.append((16, rvc.c_li(r, rng.randint(-16, 15))))
    for r in range(16, 24):
        p12_items.append((32, rv.ADDI(r, 0, rng.randint(-200, 200))))
    for _ in range(160):
        kind = rng.randrange(10)
        d = rng.randint(9, 15)
        s = rng.randint(9, 15)
        r1 = rng.randint(9, 23)
        r2 = rng.randint(9, 23)
        rd = rng.randint(9, 23)
        if kind == 0:
            p12_items.append((16, rvc.c_add(d, s)))
        elif kind == 1:
            p12_items.append((16, rvc.c_sub(d, s)))
        elif kind == 2:
            p12_items.append((16, rvc.c_xor(d, s)))
        elif kind == 3:
            p12_items.append((16, rvc.c_addiw(d, rng.randint(-16, 15))))
        elif kind == 4:
            p12_items.append((16, rvc.c_slli(d, rng.randint(1, 7))))
        elif kind == 5:
            off = rng.choice([0, 8, 16, 24])
            p12_items.append((16, rvc.c_sd(s, 8, off)))
        elif kind == 6:
            off = rng.choice([0, 8, 16, 24])
            p12_items.append((16, rvc.c_ld(d, 8, off)))
        elif kind == 7:
            # Forward branch skipping 1 compressed op (offset = 4 bytes)
            br = rvc.c_beqz(d, 4) if rng.randrange(2) == 0 else rvc.c_bnez(d, 4)
            p12_items.append((16, br))
            p12_items.append((16, rvc.c_addi(s, rng.randint(-8, 7))))
        elif kind == 8:
            op = rng.choice([rv.ADD, rv.SUB, rv.XOR, rv.OR, rv.AND, rv.ADDW, rv.SUBW])
            p12_items.append((32, op(rd, r1, r2)))
        else:
            p12_items.append((32, rv.ADDI(rd, r1, rng.randint(-100, 100))))
    p12_items.append((32, rv.ECALL()))
    progs["random_ooo_rv64ic_stress"] = (rvc.pack_mixed_stream(p12_items), 1)

    return progs


def compare_traces(
    name: str,
    dut_events: list[dict],
    ref_events: list[rv.CommitEvent],
) -> None:
    if len(dut_events) != len(ref_events):
        raise AssertionError(
            f"[{name}] commit count mismatch: dut={len(dut_events)} ref={len(ref_events)}"
        )
    for idx, (d, r) in enumerate(zip(dut_events, ref_events)):
        fields = (
            ("order", d["order"], r.order),
            ("pc", d["pc"], r.pc),
            ("insn", d["insn"], r.insn),
            ("next_pc", d["next_pc"], 0 if r.trap else r.next_pc),
            ("rd", d["rd"], r.rd),
            ("rd_write", d["rd_write"], r.rd_write),
            ("value", d["value"], r.value),
            ("trap", d["trap"], r.trap),
            ("cause", d["cause"], r.cause),
            ("tval", d["tval"], r.tval),
            ("mem_valid", d["mem_valid"], r.mem_valid),
            ("mem_write", d["mem_write"], r.mem_write),
            ("mem_addr", d["mem_addr"], r.mem_addr),
            ("mem_mask", d["mem_mask"], r.mem_mask),
            ("mem_data", d["mem_data"], r.mem_data),
        )
        for fname, dv, rv_val in fields:
            if dv != rv_val:
                raise AssertionError(
                    f"[{name}] commit #{idx} (pc=0x{r.pc:x}, insn=0x{r.insn:08x}) "
                    f"{fname} mismatch: dut=0x{dv:x} ref=0x{rv_val:x}"
                )


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, default=REPO_ROOT / "result" / "verify-sim")
    args = parser.parse_args()

    report: dict[str, object] = {"cases": [], "negative_controls": []}
    with tempfile.TemporaryDirectory(prefix="ditdah-a3-sim-") as tmp:
        work = Path(tmp)
        rtl_dir = work / "rtl"

        t0 = time.monotonic()
        subprocess.run(
            ["build-ditdah-a3", "--top", "DitDahA3", "--trace", "--no-formal-layers", "--output", str(rtl_dir)],
            cwd=REPO_ROOT,
            check=True,
        )
        t_rtl = time.monotonic() - t0

        tb_sv = work / "DitDahA3Tb.sv"
        sim_cpp = work / "sim_main.cpp"
        tb_sv.write_text(TB_SV, encoding="utf-8")
        sim_cpp.write_text(SIM_CPP, encoding="utf-8")

        sv_files = [str(rtl_dir / name) for name in (rtl_dir / "filelist.f").read_text().splitlines() if name.strip()]
        dv_files = [str(rtl_dir / "dv" / name) for name in (rtl_dir / "dv" / "filelist.f").read_text().splitlines() if name.strip()]

        t1 = time.monotonic()
        waiver = [str(REPO_ROOT / "rtl" / "hardfloat_lint.vlt")] if (rtl_dir / "DitDahA3FloatLibrary.sv").is_file() else []
        subprocess.run(
            [
                "verilator", "--cc", "--exe", "--build", "-j", os.environ.get("VERILATOR_JOBS", "4"),
                "--output-groups", "16",
                "--top-module", "DitDahA3Tb",
                "-O1", "-CFLAGS", "-O1", "-MAKEFLAGS", "OPT_FAST=-O1 OPT_SLOW=-O0",
                "-Wno-WIDTH", "-Wno-UNUSED", "-Wno-UNOPTFLAT", "-Wno-DECLFILENAME",
                *waiver,
                "-I" + str(rtl_dir / "dv"),
                *sv_files, *dv_files, str(tb_sv), str(sim_cpp),
                "--Mdir", str(work / "obj"),
            ],
            cwd=work,
            check=True,
        )
        t_compile = time.monotonic() - t1
        sim_bin = work / "obj" / "VDitDahA3Tb"

        report["rtl_gen_s"] = round(t_rtl, 3)
        report["compile_s"] = round(t_compile, 3)

        progs = build_programs()
        extra_meta: dict[str, tuple[dict[int, int], int, int]] = {}
        for name, code_bytes, init_mem, exp_cause, min_ret in lsu_gen.generate_all():
            lat = 1 if name in ("speculative_load_violation_rollback", "random_ooo_lsu_stress") else 0
            progs[name] = (code_bytes, lat)
            extra_meta[name] = (init_mem, exp_cause, min_ret)
        for name, code_bytes, init_mem, exp_cause, min_ret in amo_gen.generate_programs(include_fault_variants=True):
            lat = 1 if name == "rv64a_amo_with_speculative_lsu" else 0
            progs[name] = (code_bytes, lat)
            extra_meta[name] = (init_mem, exp_cause, min_ret)

        sample_dut_trace: list[dict] | None = None
        sample_ref_trace: list[rv.CommitEvent] | None = None

        for name, (prog_bytes, lat_mode) in progs.items():
            bin_path = work / f"{name}.bin"
            trace_path = work / f"{name}.jsonl"
            init_mem, exp_cause, min_ret = extra_meta.get(name, ({}, -1, 0))
            if init_mem:
                end_addr = len(prog_bytes)
                for addr, val in init_mem.items():
                    end_addr = max(end_addr, addr + (len(val) if isinstance(val, (bytes, bytearray)) else 1))
                img = bytearray(end_addr)
                img[:len(prog_bytes)] = prog_bytes
                for addr, val in init_mem.items():
                    if isinstance(val, (bytes, bytearray)):
                        img[addr:addr + len(val)] = val
                    else:
                        img[addr] = val & 0xFF
                bin_path.write_bytes(bytes(img))
            else:
                bin_path.write_bytes(prog_bytes)

            ts = time.monotonic()
            proc = subprocess.run(
                [str(sim_bin), str(bin_path), str(trace_path), "200000", str(lat_mode)],
                check=True,
                capture_output=True,
                text=True,
            )
            t_sim = time.monotonic() - ts
            stats = json.loads(proc.stdout.strip().splitlines()[-1])

            tc = time.monotonic()
            model = rv.Rv64iModel(enable_c=True, enable_a=True)
            model.load_bytes(0, prog_bytes)
            for addr, val in init_mem.items():
                if isinstance(val, (bytes, bytearray)):
                    model.mem[addr:addr + len(val)] = val
                else:
                    model.mem[addr] = val & 0xFF
            ref_events = model.run_until_trap(max_steps=100000)
            dut_events = [json.loads(line) for line in trace_path.read_text().splitlines() if line.strip()]
            compare_traces(name, dut_events, ref_events)
            t_chk = time.monotonic() - tc

            if exp_cause >= 0:
                assert ref_events[-1].cause == exp_cause, f"[{name}] expected cause {exp_cause}, got {ref_events[-1].cause}"
                assert len(ref_events) >= min_ret, f"[{name}] expected >= {min_ret} retired, got {len(ref_events)}"
            if name == "ilp_wide_retire":
                assert stats["max_retire_width"] == 4, f"Expected 4-wide retire, got {stats['max_retire_width']}"
                assert stats["ipc"] > 1.0, f"Expected IPC > 1.0 on ILP benchmark, got {stats['ipc']}"
                sample_dut_trace = dut_events
                sample_ref_trace = ref_events
            elif name == "rvc_mixed_and_16b_straddle":
                assert ref_events[-1].cause == 3 and len(ref_events) >= 25, "rvc_mixed_and_16b_straddle trapped early"
            elif name == "random_ooo_rv64ic_stress":
                assert ref_events[-1].cause == 11 and len(ref_events) >= 150, "random_ooo_rv64ic_stress trapped early"

            case_rec = {
                "name": name,
                "retired": stats["retired"],
                "cycles": stats["cycles"],
                "ipc": stats["ipc"],
                "max_retire_width": stats["max_retire_width"],
                "sim_s": round(t_sim, 3),
                "check_s": round(t_chk, 3),
                "status": "PASS",
            }
            report["cases"].append(case_rec)
            print(
                f"PASS {name:28s} retired={stats['retired']:4d} cycles={stats['cycles']:4d} "
                f"ipc={stats['ipc']:.3f} max_ret={stats['max_retire_width']} "
                f"(sim={t_sim:.3f}s chk={t_chk:.3f}s)"
            )

        # Full scalar/FP/BitManip/Zicond/Zcb/Zfa/Zfhmin/CSR/PMP16/OoO-precise-exception torture suites.
        for name, code_bytes, init_mem, exp_cause, min_ret in torture.generate_torture_programs():
            bin_path = work / f"{name}.bin"
            trace_path = work / f"{name}.jsonl"
            end_addr = len(code_bytes)
            for addr, val in init_mem.items():
                end_addr = max(end_addr, addr + len(val))
            img = bytearray(end_addr)
            img[:len(code_bytes)] = code_bytes
            for addr, val in init_mem.items():
                img[addr:addr + len(val)] = val
            bin_path.write_bytes(bytes(img))

            lat_mode = 1 if name in ("ooo_precise_exception_with_fp_mdu", "dual_fp_fma_div_zfa_zfhmin") else 0
            ts = time.monotonic()
            proc = subprocess.run(
                [str(sim_bin), str(bin_path), str(trace_path), "400000", str(lat_mode), "1"],
                check=True,
                capture_output=True,
                text=True,
            )
            t_sim = time.monotonic() - ts
            stats = json.loads(proc.stdout.strip().splitlines()[-1])

            tc = time.monotonic()
            dut_events = [json.loads(line) for line in trace_path.read_text().splitlines() if line.strip()]
            assert dut_events, f"[{name}] empty trace"
            for ev in dut_events:
                assert ev["pc"] != torture.FAIL_ADDR, f"[{name}] hit FAIL_ADDR at order {ev['order']}"
            last_ev = dut_events[-1]
            assert last_ev["trap"] == 1 and last_ev["cause"] == exp_cause, (
                f"[{name}] expected terminal trap cause={exp_cause}, got trap={last_ev['trap']} cause={last_ev['cause']}"
            )
            ref_hart = torture.run_image(code_bytes, init_mem)
            assert stats["retired"] == ref_hart.retired and stats["retired"] >= min_ret, (
                f"[{name}] retired mismatch: dut={stats['retired']} ref={ref_hart.retired} min={min_ret}"
            )
            dut_traps = [(e["cause"], e["pc"]) for e in dut_events if e["trap"]]
            ref_traps = [(t[0], t[1]) for t in ref_hart.traps]
            assert dut_traps == ref_traps, (
                f"[{name}] trap sequence mismatch: dut={dut_traps} ref={ref_traps}"
            )
            t_chk = time.monotonic() - tc
            report["cases"].append({
                "name": name,
                "retired": stats["retired"],
                "cycles": stats["cycles"],
                "ipc": stats["ipc"],
                "max_retire_width": stats["max_retire_width"],
                "sim_s": round(t_sim, 3),
                "check_s": round(t_chk, 3),
                "status": "PASS",
            })
            print(
                f"PASS {name:34s} retired={stats['retired']:4d} cycles={stats['cycles']:4d} "
                f"ipc={stats['ipc']:.3f} max_ret={stats['max_retire_width']} "
                f"(sim={t_sim:.3f}s chk={t_chk:.3f}s)"
            )

        # Asynchronous timer + software + external M-mode interrupt recovery during OoO execution.
        # Layout: 0x00: j 0x40; 0x04: handler (record mcause bit mask in s2, count in s3, mret);
        # 0x40: enable mie (MTIE|MSIE|MEIE = 0x888) + mstatus.MIE (0x8), set mtvec=0x04,
        # run 80-iter loop summing 1..80 into s0 and waiting until all 3 IRQs (s2==7, s3==3) arrive, then ebreak!
        irq_words: list[int] = [0x00000013] * 64
        irq_words[0] = rv.JAL(0, 0x40)
        # Handler at 0x04:
        # csrr t0, mcause; andi t0, t0, 0xf; li t1, 1; addi t2, zero, 7; beq t0, t2, +12 ...
        h_pc = 1
        irq_words[h_pc + 0] = pp.csrrs(5, pp.CSR_MCAUSE, 0)       # t0 = mcause
        irq_words[h_pc + 1] = rv.ANDI(5, 5, 0xF)                   # t0 = code (3, 7, 11)
        irq_words[h_pc + 2] = rv.ADDI(6, 0, 1)                     # t1 = 1
        irq_words[h_pc + 3] = rv.ADDI(7, 0, 7)                     # t2 = 7 (MTI)
        irq_words[h_pc + 4] = rv.BNE(5, 7, 8)
        irq_words[h_pc + 5] = rv.ORI(18, 18, 1)                    # s2 |= 1
        irq_words[h_pc + 6] = rv.ADDI(7, 0, 3)                     # t2 = 3 (MSI)
        irq_words[h_pc + 7] = rv.BNE(5, 7, 8)
        irq_words[h_pc + 8] = rv.ORI(18, 18, 2)                    # s2 |= 2
        irq_words[h_pc + 9] = rv.ADDI(7, 0, 11)                    # t2 = 11 (MEI)
        irq_words[h_pc + 10] = rv.BNE(5, 7, 8)
        irq_words[h_pc + 11] = rv.ORI(18, 18, 4)                   # s2 |= 4
        irq_words[h_pc + 12] = rv.ADDI(19, 19, 1)                  # s3 += 1
        irq_words[h_pc + 13] = pp.mret()
        # Main at 0x40 (word 16):
        m_pc = 16
        irq_words[m_pc + 0] = rv.ADDI(8, 0, 0)                     # s0 = sum = 0
        irq_words[m_pc + 1] = rv.ADDI(9, 0, 1)                     # s1 = i = 1
        irq_words[m_pc + 2] = rv.ADDI(18, 0, 0)                    # s2 = irq mask
        irq_words[m_pc + 3] = rv.ADDI(19, 0, 0)                    # s3 = irq count
        irq_words[m_pc + 4] = rv.ADDI(20, 0, 80)                   # s4 = limit 80
        irq_words[m_pc + 5] = rv.ADDI(21, 0, 4)                    # s5 = mtvec = 0x04
        irq_words[m_pc + 6] = pp.csrrw(0, pp.CSR_MTVEC, 21)
        irq_words[m_pc + 7] = rv.ADDI(21, 0, 0x88)                 # 0x88
        irq_words[m_pc + 8] = rv.SLLI(21, 21, 4)                   # 0x880
        irq_words[m_pc + 9] = rv.ORI(21, 21, 0x8)                  # 0x888 (MEIE|MTIE|MSIE)
        irq_words[m_pc + 10] = pp.csrrw(0, pp.CSR_MIE, 21)
        irq_words[m_pc + 11] = pp.csrrsi(0, pp.CSR_MSTATUS, 8)     # mstatus.MIE = 1
        # Loop at m_pc + 12:
        irq_words[m_pc + 12] = rv.ADD(8, 8, 9)                     # s0 += i
        irq_words[m_pc + 13] = rv.ADDI(9, 9, 1)                    # i++
        irq_words[m_pc + 14] = rv.BGE(20, 9, -8)                   # while 80 >= i
        # Wait until all 3 IRQs handled (s2 == 7)
        irq_words[m_pc + 15] = rv.ADDI(22, 0, 7)
        irq_words[m_pc + 16] = rv.BNE(18, 22, -4)                  # spin until s2 == 7
        # Finalize checksum: s6 = (s0 << 8) | (s3 << 4) | s2 = (3240 << 8) | (3 << 4) | 7 = 0xca837
        irq_words[m_pc + 17] = rv.SLLI(22, 8, 8)
        irq_words[m_pc + 18] = rv.SLLI(23, 19, 4)
        irq_words[m_pc + 19] = rv.OR(22, 22, 23)
        irq_words[m_pc + 20] = rv.OR(22, 22, 18)                   # x22 = 0xca837
        irq_words[m_pc + 21] = rv.EBREAK()
        irq_bin = work / "async_irq_precise_recovery.bin"
        irq_trace = work / "async_irq_precise_recovery.jsonl"
        irq_bin.write_bytes(words_to_bytes(irq_words))
        ts = time.monotonic()
        proc = subprocess.run(
            [str(sim_bin), str(irq_bin), str(irq_trace), "20000", "1", "2"],
            check=True,
            capture_output=True,
            text=True,
        )
        t_sim = time.monotonic() - ts
        stats = json.loads(proc.stdout.strip().splitlines()[-1])
        irq_evs = [json.loads(line) for line in irq_trace.read_text().splitlines() if line.strip()]
        irq_causes = [e["cause"] for e in irq_evs if e["trap"]]
        assert (0x8000000000000007 in irq_causes and 0x8000000000000003 in irq_causes
                and 0x800000000000000b in irq_causes and irq_causes[-1] == 3), (
            f"[async_irq_precise_recovery] unexpected irq/trap causes: {[hex(c) for c in irq_causes]}"
        )
        x22_writes = [e["value"] for e in irq_evs if e["rd_write"] and e["rd"] == 22]
        assert x22_writes and x22_writes[-1] == 0xCA837, (
            f"[async_irq_precise_recovery] checksum mismatch: got {hex(x22_writes[-1]) if x22_writes else None}, exp 0xca837"
        )
        report["cases"].append({
            "name": "async_irq_precise_recovery",
            "retired": stats["retired"],
            "cycles": stats["cycles"],
            "ipc": stats["ipc"],
            "max_retire_width": stats["max_retire_width"],
            "sim_s": round(t_sim, 3),
            "check_s": 0.001,
            "status": "PASS",
        })
        print(
            f"PASS {'async_irq_precise_recovery':34s} retired={stats['retired']:4d} cycles={stats['cycles']:4d} "
            f"ipc={stats['ipc']:.3f} max_ret={stats['max_retire_width']} "
            f"(sim={t_sim:.3f}s irqs=MTI+MSI+MEI checksum=0xca837)"
        )

        # FENCE.I (dirty L1D writeback + I$ invalidate) and FENCE forward progress under rapid periodic MTI (<128 cycles).
        fi_words: list[int] = [rv.NOP()] * 96
        fi_words[0] = rv.JAL(0, 0x80)
        h = 1
        fi_words[h + 0] = pp.csrrw(2, pp.CSR_MSCRATCH, 2)
        fi_words[h + 1] = rv.SD(2, 5, 0)
        fi_words[h + 2] = rv.SD(2, 6, 8)
        fi_words[h + 3] = pp.csrrs(5, pp.CSR_MCAUSE, 0)
        fi_words[h + 4] = rv.BGE(5, 0, 24)
        fi_words[h + 5] = rv.LUI(6, 0x18000)
        fi_words[h + 6] = rv.LD(5, 6, 0)
        fi_words[h + 7] = rv.ADDI(5, 5, 1)
        fi_words[h + 8] = rv.SD(6, 5, 0)
        fi_words[h + 9] = rv.ADDI(19, 19, 1)
        fi_words[h + 10] = rv.LD(6, 2, 8)
        fi_words[h + 11] = rv.LD(5, 2, 0)
        fi_words[h + 12] = pp.csrrw(2, pp.CSR_MSCRATCH, 2)
        fi_words[h + 13] = pp.mret()
        m = 32
        fi_words[m + 0] = rv.ADDI(19, 0, 0)
        fi_words[m + 1] = rv.ADDI(29, 0, 0)
        fi_words[m + 2] = rv.ADDI(5, 0, 4)
        fi_words[m + 3] = pp.csrrw(0, pp.CSR_MTVEC, 5)
        fi_words[m + 4] = rv.LUI(5, 0x20000)
        fi_words[m + 5] = pp.csrrw(0, pp.CSR_MSCRATCH, 5)
        fi_words[m + 6] = rv.LUI(8, 0x10000)
        fi_words[m + 7] = rv.LUI(6, 0x12345000)
        for k in range(8):
            fi_words[m + 8 + k] = rv.SD(8, 6, 64 * k)
        fi_words[m + 16] = rv.LUI(5, 0x5A501000)
        fi_words[m + 17] = rv.ADDI(5, 5, -0x16D)  # 0x5a500e93 = addi x29, x0, 0x5a5
        fi_words[m + 18] = rv.AUIPC(7, 0)
        fi_words[m + 19] = rv.SW(7, 5, 32)  # overwrite slot at m+26 (dirty in L1D)
        fi_words[m + 20] = rv.ADDI(5, 0, 0x88)
        fi_words[m + 21] = rv.SLLI(5, 5, 4)
        fi_words[m + 22] = rv.ORI(5, 5, 0x8)
        fi_words[m + 23] = pp.csrrw(0, pp.CSR_MIE, 5)
        fi_words[m + 24] = pp.csrrsi(0, pp.CSR_MSTATUS, 8)
        fi_words[m + 25] = 0x0000100F  # FENCE.I under 96-cycle (<128-set flush) periodic MTI
        fi_words[m + 26] = rv.ADDI(29, 0, 0)  # patched to addi x29, x0, 0x5a5
        fi_words[m + 27] = rv.SD(8, 29, 512)
        fi_words[m + 28] = rv.FENCE()
        fi_words[m + 29] = pp.csrrci(0, pp.CSR_MSTATUS, 8)
        fi_words[m + 30] = rv.LUI(6, 0x18000)
        fi_words[m + 31] = rv.LD(28, 6, 0)
        fi_words[m + 32] = rv.EBREAK()
        fi_bin = work / "fence_i_rapid_irq_no_livelock.bin"
        fi_trace = work / "fence_i_rapid_irq_no_livelock.jsonl"
        fi_bin.write_bytes(words_to_bytes(fi_words))
        ts = time.monotonic()
        proc = subprocess.run(
            [str(sim_bin), str(fi_bin), str(fi_trace), "10000", "1", "3"],
            check=True,
            capture_output=True,
            text=True,
        )
        t_sim = time.monotonic() - ts
        stats = json.loads(proc.stdout.strip().splitlines()[-1])
        fi_evs = [json.loads(line) for line in fi_trace.read_text().splitlines() if line.strip()]
        fi_traps = [e["cause"] for e in fi_evs if e["trap"]]
        fi_mti_cnt = sum(1 for c in fi_traps if c == 0x8000000000000007)
        assert fi_traps and fi_traps[-1] == 3, (
            f"[fence_i_rapid_irq_no_livelock] did not reach terminal EBREAK (cycles={stats['cycles']}, mti={fi_mti_cnt})"
        )
        assert fi_mti_cnt >= 1, f"[fence_i_rapid_irq_no_livelock] expected >=1 MTI, got {fi_mti_cnt}"
        assert any((not e["trap"]) and e["insn"] == 0x0000100F for e in fi_evs), (
            "[fence_i_rapid_irq_no_livelock] FENCE.I did not retire"
        )
        x29_writes = [e["value"] for e in fi_evs if e["rd_write"] and e["rd"] == 29]
        x28_writes = [e["value"] for e in fi_evs if e["rd_write"] and e["rd"] == 28]
        assert x29_writes and x29_writes[-1] == 0x5A5, (
            f"[fence_i_rapid_irq_no_livelock] self-modified slot mismatch: got {hex(x29_writes[-1]) if x29_writes else None}, exp 0x5a5"
        )
        assert x28_writes and x28_writes[-1] == fi_mti_cnt, (
            f"[fence_i_rapid_irq_no_livelock] ISR count mismatch: mem={x28_writes[-1] if x28_writes else None} trace={fi_mti_cnt}"
        )
        report["cases"].append({
            "name": "fence_i_rapid_irq_no_livelock",
            "retired": stats["retired"],
            "cycles": stats["cycles"],
            "ipc": stats["ipc"],
            "max_retire_width": stats["max_retire_width"],
            "sim_s": round(t_sim, 3),
            "check_s": 0.001,
            "status": "PASS",
        })
        print(
            f"PASS {'fence_i_rapid_irq_no_livelock':34s} retired={stats['retired']:4d} cycles={stats['cycles']:4d} "
            f"ipc={stats['ipc']:.3f} max_ret={stats['max_retire_width']} "
            f"(sim={t_sim:.3f}s mti={fi_mti_cnt} patched=0x5a5)"
        )

        # Negative self-controls: confirm checker catches corrupted values and skipped commits.
        assert sample_dut_trace is not None and sample_ref_trace is not None
        for neg_name, mut_fn in (
            ("corrupt_rd_value", lambda evs: [dict(e, value=e["value"] ^ 1) if i == 5 else e for i, e in enumerate(evs)]),
            ("drop_commit", lambda evs: evs[:-1]),
        ):
            caught = False
            try:
                compare_traces(neg_name, mut_fn(sample_dut_trace), sample_ref_trace)
            except AssertionError:
                caught = True
            if not caught:
                raise RuntimeError(f"Negative control {neg_name} failed to trigger mismatch")
            report["negative_controls"].append({"name": neg_name, "status": "CAUGHT"})
            print(f"PASS negative_control:{neg_name} (mismatch caught)")

    out_dir = args.output
    out_dir.mkdir(parents=True, exist_ok=True)
    out_path = out_dir / "verify_ooo.json"
    out_path.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
    print(f"All OoO simulation and tandem checks passed -> {out_path}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
