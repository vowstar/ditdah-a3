#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""Single-core platform bring-up: compiled C Sv48 kernel + IPC baseline + optional OpenSBI/Linux boot."""

from __future__ import annotations

import argparse
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import time
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(REPO_ROOT / "test"))

import verify_ooo

BOOTROM_BASE = 0x00001000
CLINT_BASE = 0x02000000
PLIC_BASE = 0x0C000000
UART_BASE = 0x10000000
RAM_BASE = 0x80000000
RAM_SIZE = 64 * 1024 * 1024  # 64 MiB

PLATFORM_SIM_CPP = r"""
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
  uint8_t last;
};
struct WriteResp {
  uint8_t id;
  uint8_t resp;
  uint64_t ready_cycle;
};

static constexpr uint64_t BOOTROM_BASE = 0x00001000ULL;
static constexpr uint64_t BOOTROM_SIZE = 0x00001000ULL;
static constexpr uint64_t CLINT_BASE   = 0x02000000ULL;
static constexpr uint64_t CLINT_SIZE   = 0x00010000ULL;
static constexpr uint64_t PLIC_BASE    = 0x0C000000ULL;
static constexpr uint64_t PLIC_SIZE    = 0x04000000ULL;
static constexpr uint64_t UART_BASE    = 0x10000000ULL;
static constexpr uint64_t UART_SIZE    = 0x00001000ULL;
static constexpr uint64_t RAM_BASE     = 0x80000000ULL;
static constexpr uint64_t RAM_SIZE     = 64ULL * 1024ULL * 1024ULL;

static bool load_bin(const char* path, std::vector<uint8_t>& mem, uint64_t off) {
  std::ifstream ifs(path, std::ios::binary);
  if (!ifs) return false;
  ifs.seekg(0, std::ios::end);
  auto sz = ifs.tellg();
  ifs.seekg(0, std::ios::beg);
  if (sz < 0 || off + uint64_t(sz) > mem.size()) return false;
  ifs.read(reinterpret_cast<char*>(mem.data() + off), sz);
  return true;
}

int main(int argc, char** argv) {
  Verilated::commandArgs(argc, argv);
  if (argc < 5) {
    std::fprintf(stderr, "Usage: %s <ram_bin> <uart_log> <max_cycles> <stop_token> [image_bin dtb_bin]\n", argv[0]);
    return 2;
  }
  const char* ram_bin = argv[1];
  const char* uart_log_path = argv[2];
  uint64_t max_cycles = std::strtoull(argv[3], nullptr, 10);
  std::string stop_token = argv[4];
  const char* img_bin = (argc >= 6 && argv[5][0]) ? argv[5] : nullptr;
  const char* dtb_bin = (argc >= 7 && argv[6][0]) ? argv[6] : nullptr;

  std::vector<uint8_t> ram(RAM_SIZE, 0);
  if (!load_bin(ram_bin, ram, 0)) {
    std::fprintf(stderr, "Failed to load RAM binary %s\n", ram_bin);
    return 2;
  }
  if (img_bin && !load_bin(img_bin, ram, 0x00200000ULL)) {
    std::fprintf(stderr, "Failed to load Linux Image %s\n", img_bin);
    return 2;
  }
  if (dtb_bin && !load_bin(dtb_bin, ram, 0x02200000ULL)) {
    std::fprintf(stderr, "Failed to load DTB %s\n", dtb_bin);
    return 2;
  }

  // Minimal 16-byte-aligned BootROM at 0x1000: a0 = hartid (0), a1 = 0x82200000 (DTB), jr 0x80000000.
  std::vector<uint8_t> bootrom(BOOTROM_SIZE, 0);
  const uint32_t rom_code[] = {
    0x00000513U, // addi a0, zero, 0
    0x00000597U, // auipc a1, 0 (0x1004)
    0x0145b583U, // ld a1, 20(a1) -> 0x1018 (dtb addr)
    0x00000297U, // auipc t0, 0 (0x100c)
    0x0142b283U, // ld t0, 20(t0) -> 0x1020 (entry addr)
    0x00028067U, // jalr zero, t0, 0
  };
  std::memcpy(bootrom.data(), rom_code, sizeof(rom_code));
  uint64_t dtb_addr = RAM_BASE + 0x02200000ULL;
  uint64_t entry_addr = RAM_BASE;
  std::memcpy(bootrom.data() + 0x18, &dtb_addr, 8);
  std::memcpy(bootrom.data() + 0x20, &entry_addr, 8);

  std::ofstream ulog(uart_log_path, std::ios::binary);
  std::string uart_acc;
  bool found_stop = false;
  uint64_t active_cycles = 0;
  uint64_t first_uart_cyc = 0;
  uint64_t last_uart_cyc = 0;

  uint32_t clint_msip = 0;
  uint64_t clint_mtimecmp = ~0ULL;
  uint64_t clint_mtime = 0;
  uint8_t uart_ier = 0, uart_lcr = 0, uart_mcr = 0, uart_scr = 0;

  auto mmio_read64 = [&](uint64_t addr, uint64_t& val) -> bool {
    if (addr >= BOOTROM_BASE && addr + 8 <= BOOTROM_BASE + BOOTROM_SIZE) {
      std::memcpy(&val, &bootrom[addr - BOOTROM_BASE], 8);
      return true;
    }
    if (addr >= RAM_BASE && addr + 8 <= RAM_BASE + RAM_SIZE) {
      std::memcpy(&val, &ram[addr - RAM_BASE], 8);
      return true;
    }
    if (addr >= CLINT_BASE && addr + 8 <= CLINT_BASE + CLINT_SIZE) {
      uint64_t off = addr - CLINT_BASE;
      if (off == 0x0000) val = clint_msip;
      else if (off == 0x4000) val = clint_mtimecmp;
      else if (off == 0xBFF8) val = clint_mtime;
      else val = 0;
      return true;
    }
    if (addr >= PLIC_BASE && addr + 8 <= PLIC_BASE + PLIC_SIZE) {
      val = 0;
      return true;
    }
    if (addr >= UART_BASE && addr + 8 <= UART_BASE + UART_SIZE) {
      uint64_t off = addr - UART_BASE;
      val = 0;
      for (int i = 0; i < 8; ++i) {
        uint64_t bo = off + i;
        uint8_t b = 0;
        if (bo == 5) b = 0x60;      // LSR: THRE | TEMT
        else if (bo == 2) b = 0x01; // IIR: no interrupt pending
        else if (bo == 1) b = uart_ier;
        else if (bo == 3) b = uart_lcr;
        else if (bo == 4) b = uart_mcr;
        else if (bo == 7) b = uart_scr;
        val |= uint64_t(b) << (i * 8);
      }
      return true;
    }
    return false;
  };

  auto mmio_write_byte = [&](uint64_t addr, uint8_t byte) -> bool {
    if (addr >= RAM_BASE && addr < RAM_BASE + RAM_SIZE) {
      ram[addr - RAM_BASE] = byte;
      return true;
    }
    if (addr >= CLINT_BASE && addr < CLINT_BASE + CLINT_SIZE) {
      uint64_t off = addr - CLINT_BASE;
      if (off < 4) {
        uint32_t mask = 0xFFU << (off * 8);
        clint_msip = (clint_msip & ~mask) | (uint32_t(byte) << (off * 8));
      } else if (off >= 0x4000 && off < 0x4008) {
        uint64_t sh = (off - 0x4000) * 8;
        clint_mtimecmp = (clint_mtimecmp & ~(0xFFULL << sh)) | (uint64_t(byte) << sh);
      }
      return true;
    }
    if (addr >= PLIC_BASE && addr < PLIC_BASE + PLIC_SIZE) {
      return true;
    }
    if (addr >= UART_BASE && addr < UART_BASE + UART_SIZE) {
      uint64_t off = addr - UART_BASE;
      if (off == 0 && (uart_lcr & 0x80) == 0) {
        char c = static_cast<char>(byte);
        ulog.put(c);
        ulog.flush();
        uart_acc.push_back(c);
        if (first_uart_cyc == 0) first_uart_cyc = active_cycles;
        last_uart_cyc = active_cycles;
        if (!stop_token.empty() && uart_acc.find(stop_token) != std::string::npos) {
          found_stop = true;
        }
      } else if (off == 1) {
        uart_ier = byte;
      } else if (off == 3) {
        uart_lcr = byte;
      } else if (off == 4) {
        uart_mcr = byte;
      } else if (off == 7) {
        uart_scr = byte;
      }
      return true;
    }
    return false;
  };

  auto* dut = new VDitDahA3Tb;
  dut->clock = 0; dut->reset = 1; dut->hart_id = 0; dut->time_value = 0;
  dut->irq_timer = 0; dut->irq_software = 0; dut->irq_external_m = 0; dut->irq_external_s = 0;
  dut->axi_ar_ready = 0; dut->axi_r_valid = 0; dut->axi_r_bits_id = 0;
  dut->axi_r_bits_resp = 0; dut->axi_r_bits_last = 1;
  dut->axi_aw_ready = 0; dut->axi_w_ready = 0; dut->axi_b_valid = 0;
  dut->axi_b_bits_id = 0; dut->axi_b_bits_resp = 0;
  for (int i = 0; i < 4; ++i) dut->axi_r_bits_data[i] = 0;

  auto tick = [&]() {
    dut->clock = 0; dut->eval();
    dut->clock = 1; dut->eval();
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
  uint64_t last_pc = 0;
  uint64_t trap_cnt = 0;
  uint64_t last_trap_cause = 0;
  uint64_t last_trap_pc = 0;
  bool saw_ebreak = false;

  for (uint64_t cyc = 0; cyc < max_cycles; ++cyc) {
    clint_mtime = cyc / 4;  // Deterministic 1/4-clock timebase for Sstc/CLINT timer
    dut->time_value = clint_mtime;
    dut->irq_timer = (clint_mtime >= clint_mtimecmp) ? 1 : 0;
    dut->irq_software = (clint_msip & 1) ? 1 : 0;

    dut->axi_ar_ready = (rd_q.size() < 16) ? 1 : 0;
    dut->axi_aw_ready = (aw_q.size() < 4) ? 1 : 0;
    dut->axi_w_ready  = (w_q.size() < 16) ? 1 : 0;

    if (!rd_q.empty() && rd_q.front().ready_cycle <= cyc) {
      dut->axi_r_valid = 1;
      dut->axi_r_bits_id = rd_q.front().id;
      dut->axi_r_bits_last = (rd_q.front().beat == rd_q.front().len) ? 1 : 0;
      uint64_t a = (rd_q.front().addr & ~0xFULL) + uint64_t(rd_q.front().beat) * 16ULL;
      uint64_t lo = 0, hi = 0;
      bool ok0 = mmio_read64(a, lo);
      bool ok1 = mmio_read64(a + 8, hi);
      if (ok0 && ok1) {
        dut->axi_r_bits_resp = 0;
        dut->axi_r_bits_data[0] = uint32_t(lo & 0xFFFFFFFFULL);
        dut->axi_r_bits_data[1] = uint32_t(lo >> 32);
        dut->axi_r_bits_data[2] = uint32_t(hi & 0xFFFFFFFFULL);
        dut->axi_r_bits_data[3] = uint32_t(hi >> 32);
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

    bool ar_fire = dut->axi_ar_valid && dut->axi_ar_ready;
    uint64_t ar_addr = dut->axi_ar_bits_addr;
    uint8_t ar_id = dut->axi_ar_bits_id;
    uint8_t ar_len = dut->axi_ar_bits_len;
    bool r_fire = dut->axi_r_valid && dut->axi_r_ready;
    bool aw_fire = dut->axi_aw_valid && dut->axi_aw_ready;
    uint64_t aw_addr = dut->axi_aw_bits_addr;
    uint8_t aw_id = dut->axi_aw_bits_id;
    uint8_t aw_len = dut->axi_aw_bits_len;
    bool w_fire = dut->axi_w_valid && dut->axi_w_ready;
    WriteBeat wb{};
    for (int k = 0; k < 4; ++k) wb.data[k] = dut->axi_w_bits_data[k];
    wb.strb = dut->axi_w_bits_strb;
    wb.last = dut->axi_w_bits_last;
    bool b_fire = dut->axi_b_valid && dut->axi_b_ready;

    if (dut->dv_valid) {
      uint32_t cnt = dut->dv_retire_count;
      if (cnt > max_retire_width) max_retire_width = cnt;
      for (uint32_t lane = 0; lane < cnt && lane < 4; ++lane) {
        bool trap = ((dut->dv_trap >> lane) & 1U) != 0;
        uint64_t pc = uint64_t(dut->dv_pc[lane * 2]) | (uint64_t(dut->dv_pc[lane * 2 + 1]) << 32);
        last_pc = pc;
        if (!trap) total_retired++;
        else {
          trap_cnt++;
          if (lane == 0) {
            last_trap_pc = pc;
            last_trap_cause = uint64_t(dut->dv_cause[0]) | (uint64_t(dut->dv_cause[1]) << 32);
            if (dut->dv_cause[0] == 3U) saw_ebreak = true;
          }
        }
      }
    }

    dut->clock = 1;
    dut->eval();
    active_cycles = cyc + 1;

    if (r_fire && !rd_q.empty()) {
      if (rd_q.front().beat == rd_q.front().len) rd_q.pop_front();
      else rd_q.front().beat++;
    }
    if (ar_fire) rd_q.push_back(ReadTxn{ar_addr, ar_id, ar_len, 0, cyc + 1});
    if (b_fire && !b_q.empty()) b_q.pop_front();
    if (aw_fire) aw_q.push_back(WriteAddrTxn{aw_addr, aw_id, aw_len});
    if (w_fire) w_q.push_back(wb);
    while (!aw_q.empty() && !w_q.empty()) {
      auto& aw = aw_q.front();
      auto w = w_q.front();
      w_q.pop_front();
      uint64_t a = (aw.addr & ~0xFULL) + uint64_t(cur_w_beat) * 16ULL;
      uint8_t bytes[16];
      std::memcpy(bytes, w.data, 16);
      for (int b = 0; b < 16; ++b) {
        if ((w.strb >> b) & 1U) {
          if (!mmio_write_byte(a + b, bytes[b])) cur_w_resp = 2;
        }
      }
      if (cur_w_beat == aw.len || w.last) {
        b_q.push_back(WriteResp{aw.id, cur_w_resp, cyc + 1});
        aw_q.pop_front();
        cur_w_beat = 0;
        cur_w_resp = 0;
      } else {
        cur_w_beat++;
      }
    }

    if (found_stop || (stop_token.empty() && saw_ebreak)) break;
  }

  double ipc = active_cycles ? (double(total_retired) / double(active_cycles)) : 0.0;
  std::printf(
      "{\"retired\":%llu,\"cycles\":%llu,\"ipc\":%.4f,\"max_retire_width\":%llu,\"found_stop\":%s,"
      "\"uart_bytes\":%zu,\"first_uart_cyc\":%llu,\"last_uart_cyc\":%llu,"
      "\"last_pc\":\"0x%llx\",\"traps\":%llu,\"last_trap_pc\":\"0x%llx\",\"last_trap_cause\":\"0x%llx\"}\n",
      (unsigned long long)total_retired, (unsigned long long)active_cycles, ipc,
      (unsigned long long)max_retire_width, found_stop ? "true" : "false", uart_acc.size(),
      (unsigned long long)first_uart_cyc, (unsigned long long)last_uart_cyc,
      (unsigned long long)last_pc, (unsigned long long)trap_cnt,
      (unsigned long long)last_trap_pc, (unsigned long long)last_trap_cause);
  delete dut;
  return (found_stop || (stop_token.empty() && saw_ebreak)) ? 0 : 1;
}
"""

SV48_BENCH_START_S = r"""
/* SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com> */
/* SPDX-License-Identifier: MIT */
.section .text.boot, "ax"
.global _start
_start:
    /* Set stack pointer at 0x80040000 and open PMP0 full RWX */
    li sp, 0x80040000
    li t0, 0x3fffffffffff
    csrw pmpaddr0, t0
    li t0, 0x1f
    csrw pmpcfg0, t0

    /* Delegate S-mode timer interrupt (bit 5) and enable Sstc (menvcfg.STCE = bit 63) */
    li t0, (1 << 5)
    csrw mideleg, t0
    li t0, (1 << 63) | (1 << 62)
    csrw menvcfg, t0
    li t0, 7
    csrw mcounteren, t0

    /* Set up M-mode trap handler (catches S-mode ECALL -> halt) */
    la t0, m_trap_vec
    csrw mtvec, t0

    /* Build 4-level Sv48 page tables in C (identity + high-half 0xffffc00080000000) */
    call setup_sv48_tables
    csrw satp, a0
    sfence.vma zero, zero

    /* Drop to S-mode running s_kernel_main in high-half Sv48 virtual memory! */
    li t0, (1 << 11)
    csrw mstatus, t0
    la t0, s_kernel_main
    li t1, 0xffffc00000000000
    or t0, t0, t1
    csrw mepc, t0
    mret

.align 4
m_trap_vec:
    ebreak

.align 4
.global s_trap_vec
s_trap_vec:
    /* Increment s_timer_irqs and disarm stimecmp = ~0ULL */
    addi sp, sp, -32
    sd t0, 0(sp)
    sd t1, 8(sp)
    la t0, s_timer_irqs
    ld t1, 0(t0)
    addi t1, t1, 1
    sd t1, 0(t0)
    li t0, -1
    csrw 0x14d, t0   /* stimecmp = max */
    ld t0, 0(sp)
    ld t1, 8(sp)
    addi sp, sp, 32
    sret
"""

SV48_BENCH_C = r"""
/* SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com> */
/* SPDX-License-Identifier: MIT */
#include <stdint.h>

#define UART_VA 0xffffc00010000000ULL
#define HIGH_OFF 0xffffc00000000000ULL

/* 4 KiB-aligned page tables for 4-level Sv48 */
static uint64_t pt_l3[512] __attribute__((aligned(4096)));
static uint64_t pt_l2_lo[512] __attribute__((aligned(4096)));
static uint64_t pt_l2_hi[512] __attribute__((aligned(4096)));

volatile uint64_t s_timer_irqs = 0;

static inline uint64_t rdcycle(void) {
    uint64_t v;
    __asm__ volatile ("rdcycle %0" : "=r"(v));
    return v;
}

static inline uint64_t rdinstret(void) {
    uint64_t v;
    __asm__ volatile ("rdinstret %0" : "=r"(v));
    return v;
}

static inline uint64_t rdtime(void) {
    uint64_t v;
    __asm__ volatile ("rdtime %0" : "=r"(v));
    return v;
}

static void uart_putc(char c) {
    volatile uint8_t *tx = (volatile uint8_t *)UART_VA;
    *tx = (uint8_t)c;
}

static void uart_puts(const char *s) {
    while (*s) uart_putc(*s++);
}

static void uart_putdec(uint64_t v) {
    char buf[24];
    int n = 0;
    if (v == 0) { uart_putc('0'); return; }
    while (v > 0) { buf[n++] = (char)('0' + (v % 10)); v /= 10; }
    while (n > 0) uart_putc(buf[--n]);
}

static void uart_puthex(uint64_t v) {
    const char *hex = "0123456789abcdef";
    for (int i = 60; i >= 0; i -= 4) uart_putc(hex[(v >> i) & 0xf]);
}

uint64_t setup_sv48_tables(void) {
    /* Leaf 1 GiB superpages:
     *   0x0000_0000 -> 0x0000_0000 (MMIO: UART at 0x1000_0000, RWAD, PBMT=IO=2)
     *   0x8000_0000 -> 0x8000_0000 (RAM:  code+data, RWXAD)
     * Mapped at BOTH low identity VA and high canonical Sv48 VA 0xffffc000_0000_0000 (VPN[3]=0x180).
     */
    const uint64_t flags_ram = (1ULL<<0)|(1ULL<<1)|(1ULL<<2)|(1ULL<<3)|(1ULL<<6)|(1ULL<<7);
    const uint64_t flags_io  = (1ULL<<0)|(1ULL<<1)|(1ULL<<2)|(1ULL<<6)|(1ULL<<7)|(2ULL<<61);
    pt_l2_lo[0] = (0x00000ULL << 10) | flags_io;
    pt_l2_lo[2] = (0x80000ULL << 10) | flags_ram;
    pt_l2_hi[0] = (0x00000ULL << 10) | flags_io;
    pt_l2_hi[2] = (0x80000ULL << 10) | flags_ram;
    pt_l3[0]     = (((uint64_t)pt_l2_lo) >> 12 << 10) | 1ULL;
    pt_l3[0x180] = (((uint64_t)pt_l2_hi) >> 12 << 10) | 1ULL;
    return (9ULL << 60) | (1ULL << 44) | (((uint64_t)pt_l3) >> 12);
}

/* Compute kernels: CRC16 + 8x8 integer matrix multiply + pointer-chasing list + FSM. */
static uint16_t crc16_step(uint16_t crc, uint16_t data) {
    for (int i = 0; i < 16; i++) {
        uint16_t bit = (crc ^ data) & 1U;
        crc >>= 1;
        if (bit) crc ^= 0xA001U;
        data >>= 1;
    }
    return crc;
}

struct Node { int32_t key; int32_t val; struct Node *next; };
static struct Node pool[32];
static int32_t matA[64], matB[64], matC[64];

static uint64_t run_workload(int iters) {
    uint16_t crc = 0x1234U;
    for (int i = 0; i < 64; i++) {
        matA[i] = (i * 13 + 7) & 0xFF;
        matB[i] = (i * 29 + 3) & 0xFF;
    }
    for (int i = 0; i < 32; i++) {
        pool[i].key = (i * 17) ^ 0x15;
        pool[i].val = i * 3 + 1;
        pool[i].next = (i + 1 < 32) ? &pool[i + 1] : 0;
    }
    for (int it = 0; it < iters; it++) {
        /* 1. 8x8 Matrix multiply (high ILP ALU+MDU+LSU) */
        for (int r = 0; r < 8; r++) {
            for (int c = 0; c < 8; c++) {
                int32_t s = 0;
                for (int k = 0; k < 8; k++) s += matA[r*8 + k] * matB[k*8 + c];
                matC[r*8 + c] = s;
            }
        }
        /* 2. Pointer-chasing list traversal + update */
        int32_t acc = 0;
        for (struct Node *p = &pool[0]; p != 0; p = p->next) {
            acc += (p->key ^ p->val) + matC[p->val & 63];
            p->val = (p->val + 1) & 0x3FF;
        }
        /* 3. Finite-state machine + CRC accumulation */
        int state = 0;
        for (int i = 0; i < 64; i++) {
            int x = (matC[i] + acc) & 7;
            if (state == 0) state = (x < 4) ? 1 : 2;
            else if (state == 1) state = (x & 1) ? 3 : 0;
            else if (state == 2) state = (x > 2) ? 3 : 1;
            else state = (x == 0) ? 0 : 2;
            crc = crc16_step(crc, (uint16_t)((matC[i] & 0xFFFF) ^ (state << 8)));
        }
    }
    return ((uint64_t)crc << 16) | (uint64_t)(matC[63] & 0xFFFF);
}

extern void s_trap_vec(void);

void s_kernel_main(void) {
    /* Relocate sp into high-half Sv48 space too */
    __asm__ volatile ("li t0, 0xffffc00000000000; or sp, sp, t0" ::: "t0");

    /* Arm Sstc S-mode timer interrupt (stvec in high-half Sv48, SIE.STIE=1, sstatus.SIE=1) */
    uint64_t stvec_va = ((uint64_t)&s_trap_vec) | HIGH_OFF;
    __asm__ volatile ("csrw stvec, %0" :: "r"(stvec_va));
    uint64_t t_now = rdtime();
    __asm__ volatile ("csrw 0x14d, %0" :: "r"(t_now + 200)); /* stimecmp */
    __asm__ volatile ("csrs sie, %0" :: "r"(1ULL << 5));
    __asm__ volatile ("csrs sstatus, %0" :: "r"(1ULL << 1));

    /* Wait for Sstc timer interrupt in Sv48 mode */
    while (s_timer_irqs == 0) { }

    /* Measure steady-state IPC across compiled C benchmark workload in Sv48 mode */
    uint64_t c0 = rdcycle();
    uint64_t i0 = rdinstret();
    uint64_t sig = run_workload(6);
    uint64_t c1 = rdcycle();
    uint64_t i1 = rdinstret();

    uint64_t dc = c1 - c0;
    uint64_t di = i1 - i0;
    uint64_t ipc_x1000 = dc ? (di * 1000ULL / dc) : 0;

    uart_puts("[DITDAH-A3-SV48-BOOT] high_va=0x");
    uart_puthex((uint64_t)&s_kernel_main | HIGH_OFF);
    uart_puts(" timer_irqs=");
    uart_putdec(s_timer_irqs);
    uart_puts(" insns=");
    uart_putdec(di);
    uart_puts(" cycles=");
    uart_putdec(dc);
    uart_puts(" ipc_x1000=");
    uart_putdec(ipc_x1000);
    uart_puts(" sig=0x");
    uart_puthex(sig);
    uart_puts(" PASS\n");

    __asm__ volatile ("fence iorw, iorw" ::: "memory");
    __asm__ volatile ("ecall");
    while (1) { }
}
"""

SV48_BENCH_LD = r"""
/* SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com> */
/* SPDX-License-Identifier: MIT */
OUTPUT_ARCH(riscv)
ENTRY(_start)
SECTIONS {
  . = 0x80000000;
  .text : { *(.text.boot) *(.text*) }
  .rodata : { *(.rodata*) }
  .data : { *(.data*) }
  .bss : { *(.bss*) *(COMMON) }
}
"""

LINUX_1H_SV48_DTS = r"""
/dts-v1/;
/ {
    compatible = "ditdah,ditdah-a3-sim";
    model = "DitDah-A3 Single-Core Sv48";
    #address-cells = <2>;
    #size-cells = <2>;
    aliases { serial0 = &uart0; };
    chosen {
        bootargs = "console=ttyS0,115200 earlycon=sbi";
        stdout-path = "serial0:115200n8";
    };
    cpus {
        #address-cells = <1>;
        #size-cells = <0>;
        timebase-frequency = <10000000>;
        cpu@0 {
            device_type = "cpu";
            compatible = "riscv";
            reg = <0>;
            status = "okay";
            mmu-type = "riscv,sv48";
            riscv,isa = "rv64imafdcbh_sstc_svade_svinval_svnapot_svpbmt_zba_zbb_zbs_zicntr_zicond_zicsr_zifencei_zihpm_zcb_zfa_zfhmin";
            riscv,isa-base = "rv64i";
            riscv,isa-extensions = "i", "m", "a", "f", "d", "c", "b", "h",
                "zicsr", "zicntr", "zihpm", "zifencei", "zba", "zbb", "zbs",
                "zicond", "zcb", "zfa", "zfhmin", "sstc", "svbare", "sv39",
                "sv48", "svade", "svinval", "svnapot", "svpbmt";
            cpu0_intc: interrupt-controller {
                compatible = "riscv,cpu-intc";
                interrupt-controller;
                #address-cells = <0>;
                #interrupt-cells = <1>;
            };
        };
    };
    memory@80000000 {
        device_type = "memory";
        reg = <0x0 0x80000000 0x0 0x04000000>;
    };
    soc {
        compatible = "simple-bus";
        #address-cells = <2>;
        #size-cells = <2>;
        ranges;
        timer@2000000 {
            compatible = "riscv,clint0";
            reg = <0x0 0x02000000 0x0 0x00010000>;
            interrupts-extended = <&cpu0_intc 3 &cpu0_intc 7>;
        };
        plic: interrupt-controller@c000000 {
            compatible = "sifive,plic-1.0.0";
            reg = <0x0 0x0c000000 0x0 0x04000000>;
            interrupt-controller;
            #address-cells = <0>;
            #interrupt-cells = <1>;
            riscv,ndev = <16>;
            interrupts-extended = <&cpu0_intc 11 &cpu0_intc 9>;
        };
        uart0: serial@10000000 {
            compatible = "ns16550a";
            reg = <0x0 0x10000000 0x0 0x1000>;
            reg-shift = <0>;
            reg-io-width = <1>;
            clock-frequency = <50000000>;
            current-speed = <115200>;
            interrupt-parent = <&plic>;
            interrupts = <1>;
        };
    };
};
"""


def build_sv48_bench(work: Path) -> Path:
    gcc = shutil.which("riscv64-unknown-elf-gcc")
    objcopy = shutil.which("riscv64-unknown-elf-objcopy")
    if not gcc or not objcopy:
        raise RuntimeError("riscv64-unknown-elf-gcc/objcopy required on PATH")
    s_path = work / "start.S"
    c_path = work / "bench.c"
    ld_path = work / "link.ld"
    elf_path = work / "sv48_bench.elf"
    bin_path = work / "sv48_bench.bin"
    s_path.write_text(SV48_BENCH_START_S, encoding="utf-8")
    c_path.write_text(SV48_BENCH_C, encoding="utf-8")
    ld_path.write_text(SV48_BENCH_LD, encoding="utf-8")
    subprocess.run(
        [
            gcc, "-O3", "-march=rv64gc_zba_zbb_zbs_zicond", "-mabi=lp64d",
            "-mcmodel=medany", "-nostdlib", "-ffreestanding", "-fno-builtin",
            "-T", str(ld_path), str(s_path), str(c_path), "-o", str(elf_path),
        ],
        check=True,
    )
    subprocess.run([objcopy, "-O", "binary", str(elf_path), str(bin_path)], check=True)
    return bin_path


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, default=REPO_ROOT / "result" / "verify-platform-boot")
    parser.add_argument("--linux-fw", type=Path, default=None, help="Optional OpenSBI fw_jump.bin path")
    parser.add_argument("--linux-image", type=Path, default=None, help="Optional Linux Image path")
    parser.add_argument("--linux-cycles", type=int, default=4000000, help="Cycle budget for optional Linux boot")
    parser.add_argument("--linux-stop", default="Linux version", help="UART token ending optional Linux run")
    parser.add_argument("--sim-dir", type=Path, default=None, help="Optional persistent build dir for simulator reuse")
    args = parser.parse_args()

    report: dict[str, object] = {}
    tmp_ctx = tempfile.TemporaryDirectory(prefix="ditdah-a3-plat-")
    try:
        work = args.sim_dir.resolve() if args.sim_dir else Path(tmp_ctx.name)
        work.mkdir(parents=True, exist_ok=True)
        sim_bin = work / "obj" / "VDitDahA3Tb"
        t_rtl = 0.0
        t_compile = 0.0
        if not sim_bin.is_file():
            rtl_dir = work / "rtl"
            cfg_path = work / "platform_cfg.json"
            cfg_path.write_text(
                json.dumps({
                    "resetVector": BOOTROM_BASE,
                    "memoryRegions": [
                        {"base": str(BOOTROM_BASE), "size": str(0x1000), "readable": True, "writable": False, "executable": True, "device": False, "atomic": False, "dataCacheable": False},
                        {"base": str(CLINT_BASE), "size": str(0x10000), "readable": True, "writable": True, "executable": False, "device": True, "atomic": False, "dataCacheable": False},
                        {"base": str(PLIC_BASE), "size": str(0x4000000), "readable": True, "writable": True, "executable": False, "device": True, "atomic": False, "dataCacheable": False},
                        {"base": str(UART_BASE), "size": str(0x1000), "readable": True, "writable": True, "executable": False, "device": True, "atomic": False, "dataCacheable": False},
                        {"base": str(RAM_BASE), "size": str(RAM_SIZE), "readable": True, "writable": True, "executable": True, "device": False, "atomic": True, "dataCacheable": True},
                    ],
                }, indent=2) + "\n",
                encoding="utf-8",
            )

            t0 = time.monotonic()
            subprocess.run(
                ["build-ditdah-a3", "--top", "DitDahA3", "--config", str(cfg_path),
                 "--trace", "--no-formal-layers", "--output", str(rtl_dir)],
                cwd=REPO_ROOT,
                check=True,
            )
            t_rtl = time.monotonic() - t0

            tb_sv = work / "DitDahA3Tb.sv"
            sim_cpp = work / "sim_main.cpp"
            tb_sv.write_text(verify_ooo.TB_SV, encoding="utf-8")
            sim_cpp.write_text(PLATFORM_SIM_CPP, encoding="utf-8")

            sv_files = [str(rtl_dir / n) for n in (rtl_dir / "filelist.f").read_text().splitlines() if n.strip()]
            dv_files = [str(rtl_dir / "dv" / n) for n in (rtl_dir / "dv" / "filelist.f").read_text().splitlines() if n.strip()]
            waiver = [str(REPO_ROOT / "rtl" / "hardfloat_lint.vlt")] if (rtl_dir / "DitDahA3FloatLibrary.sv").is_file() else []

            t1 = time.monotonic()
            subprocess.run(
                [
                    "verilator", "--cc", "--exe", "--build", "-j", os.environ.get("VERILATOR_JOBS", "4"),
                    "--top-module", "DitDahA3Tb",
                    "-O1", "-CFLAGS", "-O1",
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

        # 1. Compiled C Sv48 kernel + Sstc timer IRQ + IPC benchmark baseline!
        bench_bin = build_sv48_bench(work)
        bench_uart = work / "sv48_bench_uart.log"
        ts = time.monotonic()
        proc = subprocess.run(
            [str(sim_bin), str(bench_bin), str(bench_uart), "2000000", "PASS\n"],
            check=True, capture_output=True, text=True,
        )
        t_bench = time.monotonic() - ts
        bench_stats = json.loads(proc.stdout.strip().splitlines()[-1])
        uart_txt = bench_uart.read_text(encoding="utf-8", errors="replace")
        m = re.search(
            r"\[DITDAH-A3-SV48-BOOT\]\s+high_va=(0x[0-9a-f]+)\s+timer_irqs=(\d+)\s+"
            r"insns=(\d+)\s+cycles=(\d+)\s+ipc_x1000=(\d+)\s+sig=(0x[0-9a-f]+)\s+PASS",
            uart_txt,
        )
        if not m:
            raise AssertionError(f"Sv48 compiled kernel boot failed; UART output:\n{uart_txt}")
        timer_irqs = int(m.group(2))
        bench_insns = int(m.group(3))
        bench_cycles = int(m.group(4))
        bench_ipc = bench_insns / max(1, bench_cycles)
        assert timer_irqs >= 1, f"Expected Sstc timer interrupt in Sv48 mode, got {timer_irqs}"
        report["rtl_gen_s"] = round(t_rtl, 3)
        report["compile_s"] = round(t_compile, 3)
        report["sv48_compiled_kernel"] = {
            "high_va": m.group(1),
            "timer_irqs": timer_irqs,
            "bench_insns": bench_insns,
            "bench_cycles": bench_cycles,
            "bench_ipc": round(bench_ipc, 4),
            "signature": m.group(6),
            "sim_s": round(t_bench, 3),
            "max_retire_width": bench_stats["max_retire_width"],
            "status": "PASS",
        }
        print(
            f"PASS sv48_compiled_kernel_bench  insns={bench_insns:6d} cycles={bench_cycles:6d} "
            f"bench_ipc={bench_ipc:.3f} max_ret={bench_stats['max_retire_width']} "
            f"timer_irqs={timer_irqs} sig={m.group(6)} (sim={t_bench:.3f}s)"
        )
        print(f"UART: {uart_txt.strip()}")

        # 2. Optional live OpenSBI + Linux 6.18 Sv48 kernel boot!
        if args.linux_fw and args.linux_image:
            dtc = shutil.which("dtc")
            if not dtc:
                raise RuntimeError("dtc required for --linux-fw/--linux-image")
            dts_path = work / "ditdah_a3_1h_sv48.dts"
            dtb_path = work / "ditdah_a3_1h_sv48.dtb"
            dts_path.write_text(LINUX_1H_SV48_DTS, encoding="utf-8")
            subprocess.run([dtc, "-I", "dts", "-O", "dtb", "-o", str(dtb_path), str(dts_path)], check=True)
            linux_uart = work / "linux_uart.log"
            tl = time.monotonic()
            lproc = subprocess.run(
                [
                    str(sim_bin), str(args.linux_fw), str(linux_uart),
                    str(args.linux_cycles), args.linux_stop,
                    str(args.linux_image), str(dtb_path),
                ],
                capture_output=True, text=True,
            )
            t_linux = time.monotonic() - tl
            l_uart_txt = linux_uart.read_text(encoding="utf-8", errors="replace")
            l_stats = json.loads(lproc.stdout.strip().splitlines()[-1]) if lproc.stdout.strip() else {}
            report["linux_boot"] = {
                "rc": lproc.returncode,
                "stats": l_stats,
                "sim_s": round(t_linux, 3),
                "uart_lines": l_uart_txt.splitlines()[:80],
            }
            print(f"LINUX BOOT rc={lproc.returncode} sim={t_linux:.2f}s stats={l_stats}")
            print("--- Linux UART output ---")
            print(l_uart_txt[:4000])
            if lproc.returncode != 0:
                raise AssertionError(f"Linux boot did not reach stop token '{args.linux_stop}'")
    finally:
        tmp_ctx.cleanup()

    args.output.mkdir(parents=True, exist_ok=True)
    out_path = args.output / "verify_platform_boot.json"
    out_path.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
    print(f"Platform boot verification complete -> {out_path}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
