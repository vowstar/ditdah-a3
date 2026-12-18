#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""Verilator 4-wide OoO simulation with online commit-order tandem checking."""

from __future__ import annotations

import argparse
import json
import shutil
import subprocess
import sys
import tempfile
import time
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(REPO_ROOT / "test"))

import rv64i_model as rv

TB_SV = """\
// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
`include "ref_DitDahA3.sv"
module DitDahA3Tb(
  input          clock,
  input          reset,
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
  uint64_t ready_cycle;
};

struct WriteResp {
  uint8_t id;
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
  std::deque<WriteResp> b_q;
  bool have_aw = false;
  bool have_w = false;
  uint64_t aw_addr = 0;
  uint8_t aw_id = 0;
  uint32_t w_data[4] = {0, 0, 0, 0};
  uint16_t w_strb = 0;

  uint64_t total_retired = 0;
  uint64_t max_retire_width = 0;
  uint64_t active_cycles = 0;
  uint64_t trap_cycle = 0;
  bool saw_trap = false;

  for (uint64_t cyc = 0; cyc < max_cycles; ++cyc) {
    // Drive combinational AXI slave ready/valid before posedge.
    bool ar_rdy = (rd_q.size() < 2) && ((latency_mode == 0) || ((cyc % 3) != 1));
    bool aw_rdy = (!have_aw) && ((latency_mode == 0) || ((cyc % 4) != 2));
    bool w_rdy  = (!have_w)  && ((latency_mode == 0) || ((cyc % 5) != 3));
    dut->axi_ar_ready = ar_rdy ? 1 : 0;
    dut->axi_aw_ready = aw_rdy ? 1 : 0;
    dut->axi_w_ready  = w_rdy  ? 1 : 0;

    if (!rd_q.empty() && rd_q.front().ready_cycle <= cyc) {
      dut->axi_r_valid = 1;
      dut->axi_r_bits_id = rd_q.front().id;
      dut->axi_r_bits_last = 1;
      uint64_t a = rd_q.front().addr & ~0xFULL;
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
      dut->axi_b_bits_resp = 0;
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
          "{\"order\":%llu,\"pc\":%llu,\"insn\":%u,\"next_pc\":%llu,\"rd\":%u,\"rd_write\":%u,\"value\":%llu,\"trap\":%u,\"cause\":%llu,\"tval\":%llu,\"mem_valid\":%u,\"mem_write\":%u,\"mem_addr\":%llu,\"mem_mask\":%u,\"mem_data\":%llu}\n",
          (unsigned long long)(base_order + l),
          (unsigned long long)pc,
          insn,
          (unsigned long long)npc,
          rd,
          rd_wr,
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
        total_retired++;
        if (trp) {
          saw_trap = true;
          trap_cycle = cyc;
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
    uint64_t sampled_aw_addr = dut->axi_aw_bits_addr;
    uint8_t sampled_aw_id = dut->axi_aw_bits_id;
    uint32_t sampled_w_data[4];
    for (int k = 0; k < 4; ++k) sampled_w_data[k] = dut->axi_w_bits_data[k];
    uint16_t sampled_w_strb = dut->axi_w_bits_strb;

    // Posedge
    dut->clock = 1;
    dut->eval();

    if (r_fire) rd_q.pop_front();
    if (ar_fire) rd_q.push_back({sampled_ar_addr, sampled_ar_id, cyc + lat});
    if (b_fire) b_q.pop_front();
    if (aw_fire) { have_aw = true; aw_addr = sampled_aw_addr; aw_id = sampled_aw_id; }
    if (w_fire) {
      have_w = true;
      for (int k = 0; k < 4; ++k) w_data[k] = sampled_w_data[k];
      w_strb = sampled_w_strb;
    }
    if (have_aw && have_w) {
      uint64_t a = aw_addr & ~0xFULL;
      if (a + 16 <= MEM_SIZE) {
        for (int b = 0; b < 16; ++b) {
          if ((w_strb >> b) & 1u) {
            uint8_t byte_val = (w_data[b / 4] >> ((b % 4) * 8)) & 0xFFu;
            mem[a + b] = byte_val;
          }
        }
      }
      b_q.push_back({aw_id, cyc + lat});
      have_aw = false;
      have_w = false;
    }

    if (!saw_trap) active_cycles = cyc + 1;
    if (saw_trap && dut->status_trapped && cyc >= trap_cycle + 8) break;
  }

  std::fclose(tf);
  std::printf(
    "{\"retired\":%llu,\"cycles\":%llu,\"max_retire_width\":%llu,\"trapped\":%d,\"ipc\":%.4f}\n",
    (unsigned long long)total_retired,
    (unsigned long long)(active_cycles > 0 ? active_cycles : 1),
    (unsigned long long)max_retire_width,
    dut->status_trapped ? 1 : 0,
    double(total_retired) / double(active_cycles > 0 ? active_cycles : 1)
  );
  delete dut;
  return saw_trap ? 0 : 1;
}
"""


def build_programs() -> dict[str, tuple[list[int], int]]:
    progs: dict[str, tuple[list[int], int]] = {}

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
    progs["ilp_wide_retire"] = (p1, 0)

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
    progs["raw_waw_intra_group"] = (p2, 0)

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
    progs["alu_64_and_32w"] = (p3, 0)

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
    progs["branch_mispredict_rollback"] = (p4, 0)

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
    progs["load_store_memory_loop"] = (p5, 1)  # latency_mode=1 exercises AXI jitter!

    # 6. Precise ROB-head traps (EBREAK and Illegal instruction with speculative younger ops).
    p6_ebreak = [
        rv.ADDI(1, 0, 42),
        rv.ADDI(2, 1, 8),
        rv.EBREAK(),
        rv.ADDI(1, 0, 999),           # younger op MUST NOT retire!
        rv.ADDI(3, 0, 777),
    ]
    progs["trap_ebreak_precise"] = (p6_ebreak, 0)

    p6_illegal = [
        rv.ADDI(1, 0, 7),
        rv.ADDI(2, 1, 9),
        0xFFFFFFFF,                   # illegal instruction
        rv.ADDI(1, 0, 123),           # younger op MUST NOT retire!
        rv.ECALL(),
    ]
    progs["trap_illegal_precise"] = (p6_illegal, 0)

    # 7. LSU misaligned load/store and out-of-range access fault traps.
    p7_misld = [
        rv.LUI(1, 0x10000),
        rv.LD(2, 1, 4),               # misaligned LD (cause 4, tval=0x10004)
        rv.ADDI(3, 0, 99),
    ]
    progs["trap_load_misaligned"] = (p7_misld, 0)

    p7_misst = [
        rv.LUI(1, 0x10000),
        rv.SW(1, 1, 2),               # misaligned SW (cause 6, tval=0x10002)
        rv.ADDI(3, 0, 99),
    ]
    progs["trap_store_misaligned"] = (p7_misst, 0)

    p7_acc = [
        rv.LUI(1, 0x200000),          # 2 MiB (beyond 1 MiB region)
        rv.LW(2, 1, 0),               # load access fault (cause 5, tval=0x200000)
        rv.ADDI(3, 0, 99),
    ]
    progs["trap_load_access_fault"] = (p7_acc, 0)

    p7_st_acc = [
        rv.LUI(1, 0x200000),          # 2 MiB (beyond 1 MiB region)
        rv.SW(1, 1, 0),               # store access fault (cause 7, tval=0x200000)
        rv.ADDI(3, 0, 99),
    ]
    progs["trap_store_access_fault"] = (p7_st_acc, 0)

    p7_misbr = [
        rv.ADDI(1, 0, 0x12),          # misaligned 2-byte target (cause 0, tval=0x12)
        rv.JALR(2, 1, 0),
        rv.ADDI(3, 0, 99),
    ]
    progs["trap_jalr_misaligned"] = (p7_misbr, 0)

    p7_ifault = [
        rv.LUI(1, 0x200000),          # 2 MiB (outside executable memory region)
        rv.JALR(0, 1, 0),             # jump into non-executable address -> fetch access fault (cause 1)
        rv.ADDI(3, 0, 99),
    ]
    progs["trap_insn_access_fault"] = (p7_ifault, 0)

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
            ("next_pc", d["next_pc"], r.next_pc),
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
        subprocess.run(
            [
                "verilator", "--cc", "--exe", "--build", "-j", "4",
                "--top-module", "DitDahA3Tb",
                "-Wno-WIDTH", "-Wno-UNUSED", "-Wno-UNOPTFLAT", "-Wno-DECLFILENAME",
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
        sample_dut_trace: list[dict] | None = None
        sample_ref_trace: list[rv.CommitEvent] | None = None

        for name, (words, lat_mode) in progs.items():
            bin_path = work / f"{name}.bin"
            trace_path = work / f"{name}.jsonl"
            buf = bytearray(len(words) * 4)
            for i, w in enumerate(words):
                buf[i * 4:(i + 1) * 4] = int(w & rv.MASK32).to_bytes(4, "little")
            bin_path.write_bytes(buf)

            ts = time.monotonic()
            proc = subprocess.run(
                [str(sim_bin), str(bin_path), str(trace_path), "20000", str(lat_mode)],
                check=True,
                capture_output=True,
                text=True,
            )
            t_sim = time.monotonic() - ts
            stats = json.loads(proc.stdout.strip().splitlines()[-1])

            tc = time.monotonic()
            model = rv.Rv64iModel()
            model.load_words(0, words)
            ref_events = model.run_until_trap()
            dut_events = [json.loads(line) for line in trace_path.read_text().splitlines() if line.strip()]
            compare_traces(name, dut_events, ref_events)
            t_chk = time.monotonic() - tc

            if name == "ilp_wide_retire":
                assert stats["max_retire_width"] == 4, f"Expected 4-wide retire, got {stats['max_retire_width']}"
                assert stats["ipc"] > 1.0, f"Expected IPC > 1.0 on ILP benchmark, got {stats['ipc']}"
                sample_dut_trace = dut_events
                sample_ref_trace = ref_events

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
