#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""Upstream riscv-arch-test differential gate against Sail and Spike on DitDah-A3."""

from __future__ import annotations

import argparse
import json
import os
import shutil
import subprocess
import sys
import tempfile
import time
from pathlib import Path

from elftools.elf.elffile import ELFFile

REPO_ROOT = Path(__file__).resolve().parents[1]

RAM_BASE = 0x80000000
RAM_SIZE = 32 * 1024 * 1024
CLINT_BASE = 0x02000000
CLINT_SIZE = 0x00010000
SIGGEN_BASE = 0x0C000000
SIGGEN_SIZE = 0x00010000

SPIKE_ISA = (
    "rv64imafdc_zicsr_zifencei_zba_zbb_zbs_zicond_zcb_zfa_zfhmin"
    "_sstc_svinval_svpbmt_svnapot"
)

GCC_MARCH = "rv64imafdcb_zicsr_zifencei_zicond_zcb_zfa_zfhmin_svinval"

DEFAULT_CASES: tuple[tuple[str, str, int], ...] = (
    ("I", "rv64i/I/I-add-00.S", 64),
    ("I", "rv64i/I/I-ld-00.S", 64),
    ("I", "rv64i/I/I-beq-00.S", 64),
    ("M", "rv64i/M/M-mul-00.S", 64),
    ("M", "rv64i/M/M-div-00.S", 64),
    ("Zaamo", "rv64i/Zaamo/Zaamo-amoadd.d-00.S", 64),
    ("Zalrsc", "rv64i/Zalrsc/Zalrsc-lr.d-00.S", 64),
    ("F", "rv64i/F/F-fadd.s-00.S", 32),
    ("D", "rv64i/D/D-fadd.d-00.S", 64),
    ("Zca", "rv64i/Zca/Zca-c.add-00.S", 64),
    ("Zcd", "rv64i/Zcd/Zcd-c.fld-00.S", 64),
    ("Zba", "rv64i/Zba/Zba-sh2add-00.S", 64),
    ("Zbb", "rv64i/Zbb/Zbb-clz-00.S", 64),
    ("Zbb", "rv64i/Zbb/Zbb-rev8-00.S", 64),
    ("Zbs", "rv64i/Zbs/Zbs-bset-00.S", 64),
    ("Zicond", "rv64i/Zicond/Zicond-czero.eqz-00.S", 64),
    ("Zicond", "rv64i/Zicond/Zicond-czero.nez-00.S", 64),
    ("PMPSm", "priv/PMPSm/PMPSm_all_entries_check-00.S", 64),
    ("Svbare", "priv/Svbare/Svbare_Smode.S", 64),
    ("Sv39", "priv/Svade/sv39_Svade_Smode.S", 64),
    ("Sv48", "priv/Svade/sv48_Svade_Smode.S", 64),
)

RVTEST_CONFIG_H = """\
// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
#ifndef _RVTEST_CONFIG_H
#define _RVTEST_CONFIG_H
#define UDB_MXLEN 64
#define UDB_PHYS_ADDR_WIDTH 48
#define UDB_NUM_PMP_ENTRIES 16
#define UDB_NUM_USABLE_PMP_ENTRIES 16
#define UDB_PMP_GRANULARITY 2
#define UDB_PMP_NAPOT_SUPPORTED
#define UDB_PMP_TOR_SUPPORTED
#define UDB_PMP_NA4_SUPPORTED
#define UDB_MTVEC_BASE_ALIGNMENT_DIRECT 4
#define UDB_MTVEC_BASE_ALIGNMENT_VECTORED 4
#define UDB_MSTATUS_FS_LEGAL_VALUES 0, 1, 2, 3
#define UDB_PRECISE_SYNCHRONOUS_EXCEPTIONS 1
#define UDB_MISALIGNED_LDST 0
#define UDB_MISALIGNED_AMO 0
#define UDB_TRAP_ON_UNIMPLEMENTED_INSTRUCTION 1
#define UDB_TRAP_ON_RESERVED_INSTRUCTION 1
#define UDB_TRAP_ON_UNIMPLEMENTED_CSR 1
#define UDB_REPORT_VA_IN_MTVAL_ON_BREAKPOINT 1
#define UDB_REPORT_VA_IN_MTVAL_ON_LOAD_MISALIGNED 1
#define UDB_REPORT_VA_IN_MTVAL_ON_STORE_AMO_MISALIGNED 1
#define UDB_REPORT_VA_IN_MTVAL_ON_INSTRUCTION_MISALIGNED 1
#define UDB_REPORT_VA_IN_MTVAL_ON_LOAD_ACCESS_FAULT 1
#define UDB_REPORT_VA_IN_MTVAL_ON_STORE_AMO_ACCESS_FAULT 1
#define UDB_REPORT_VA_IN_MTVAL_ON_INSTRUCTION_ACCESS_FAULT 1
#define UDB_REPORT_ENCODING_IN_MTVAL_ON_ILLEGAL_INSTRUCTION 1
#define UDB_MTVAL_WIDTH 64
#define UDB_MISA_CSR_IMPLEMENTED 1
#define UDB_HPM_COUNTER_EN 0
#define UDB_MCOUNTENABLE_EN 0
#define I_SUPPORTED
#define M_SUPPORTED
#define ZMMUL_SUPPORTED
#define A_SUPPORTED
#define ZAAMO_SUPPORTED
#define ZALRSC_SUPPORTED
#define F_SUPPORTED
#define D_SUPPORTED
#define C_SUPPORTED
#define ZCA_SUPPORTED
#define ZCD_SUPPORTED
#define ZCB_SUPPORTED
#define ZBA_SUPPORTED
#define ZBB_SUPPORTED
#define ZBS_SUPPORTED
#define ZICOND_SUPPORTED
#define ZICSR_SUPPORTED
#define ZIFENCEI_SUPPORTED
#define ZICNTR_SUPPORTED
#define ZIHPM_SUPPORTED
#define ZFA_SUPPORTED
#define ZFHMIN_SUPPORTED
#define SM_SUPPORTED
#define SM1P12P0_SUPPORTED
#define S_SUPPORTED
#define S1P12P0_SUPPORTED
#define U_SUPPORTED
#define SVBARE_SUPPORTED
#define SV39_SUPPORTED
#define SV48_SUPPORTED
#define SVADE_SUPPORTED
#define SVINVAL_SUPPORTED
#define SVPBMT_SUPPORTED
#define SVNAPOT_SUPPORTED
#define SSTC_SUPPORTED
#endif
"""

RVMODEL_MACROS_H = """\
// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
#ifndef _RVMODEL_MACROS_H
#define _RVMODEL_MACROS_H
#define STANDARD_SM_SUPPORTED
#define RVMODEL_ACCESS_FAULT_ADDRESS 0x00000000
#define RVMODEL_MTIMECMP_ADDRESS 0x02004000
#define RVMODEL_MTIME_ADDRESS 0x0200BFF8
#define RVMODEL_MSIP_ADDRESS 0x02000000
#define RVMODEL_MAX_CYCLES_PER_TIMER_TICK 1
#define RVMODEL_INTERRUPT_LATENCY 1
#define RVMODEL_TIMER_INT_SOON_DELAY 100
#endif
"""

LINK_LD = f"""\
/* SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com> */
/* SPDX-License-Identifier: MIT */
RAM_ORIGIN = 0x{RAM_BASE:x};
RAM_LENGTH = 0x{RAM_SIZE:x};
TEST_BASE = RAM_ORIGIN;
NUM_HARTS = 1;
STACK_SIZE = 0x20000;

OUTPUT_ARCH("riscv")
ENTRY(rvtest_entry_point)

MEMORY {{
  ram (rwx) : ORIGIN = RAM_ORIGIN, LENGTH = RAM_LENGTH
}}

PROVIDE(__stack_size = STACK_SIZE);
PROVIDE(__num_harts = NUM_HARTS);

SECTIONS {{
  .text.init TEST_BASE : {{ *(.text.init) }} > ram
  .text.rvtest . : {{ *(.text.rvtest) *(.text.rvtest.*) }} > ram
  . = ALIGN(0x4000);
  .rodata . : {{ *(.rodata) *(.rodata.*) *(.srodata) *(.srodata.*) }} > ram
  .data . : {{ *(.data) *(.data.*) *(.sdata) *(.sdata.*) *(.tohost) }} > ram
  . = ALIGN(16);
  .bss . : {{
    __bss_start = .;
    *(.sbss) *(.sbss.*) *(.bss) *(.bss.*) *(COMMON)
    . = ALIGN(16);
    __bss_end = .;
  }} > ram
  . = ALIGN(16);
  __stack_bottom = .;
  . += __stack_size * __num_harts;
  __stack_top = .;
  . = ALIGN(0x1000);
  .text.rvmodel . : {{ *(.text.rvmodel) *(.text.rvmodel.*) *(.text) *(.text.*) }} > ram
  . = ALIGN(0x1000);
  _end = .;
  ASSERT(_end <= ORIGIN(ram) + LENGTH(ram), "ACT ELF exceeds RAM")
}}
"""

ARCH_SIM_CPP = r"""\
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
#include "VDitDahA3.h"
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

static constexpr uint64_t CLINT_BASE  = 0x02000000ULL;
static constexpr uint64_t CLINT_SIZE  = 0x00010000ULL;
static constexpr uint64_t SIGGEN_BASE = 0x0C000000ULL;
static constexpr uint64_t SIGGEN_SIZE = 0x00010000ULL;
static constexpr uint64_t RAM_BASE    = 0x80000000ULL;
static constexpr uint64_t RAM_SIZE    = 32ULL * 1024ULL * 1024ULL;

int main(int argc, char** argv) {
  Verilated::commandArgs(argc, argv);
  if (argc < 7) {
    std::fprintf(stderr, "Usage: %s <bin> <tohost_hex> <begin_sig_hex> <end_sig_hex> <out_sig> <max_cycles>\n", argv[0]);
    return 2;
  }
  const char* bin_path = argv[1];
  uint64_t tohost_addr = std::strtoull(argv[2], nullptr, 16);
  uint64_t begin_sig   = std::strtoull(argv[3], nullptr, 16);
  uint64_t end_sig     = std::strtoull(argv[4], nullptr, 16);
  const char* out_sig  = argv[5];
  uint64_t max_cycles  = std::strtoull(argv[6], nullptr, 10);

  std::vector<uint8_t> ram(RAM_SIZE, 0);
  {
    std::ifstream ifs(bin_path, std::ios::binary);
    if (!ifs) {
      std::fprintf(stderr, "Failed to open %s\n", bin_path);
      return 2;
    }
    ifs.seekg(0, std::ios::end);
    auto sz = ifs.tellg();
    ifs.seekg(0, std::ios::beg);
    if (sz <= 0 || uint64_t(sz) > RAM_SIZE) {
      std::fprintf(stderr, "Invalid binary size for %s\n", bin_path);
      return 2;
    }
    ifs.read(reinterpret_cast<char*>(ram.data()), sz);
  }

  uint32_t clint_msip = 0;
  uint64_t clint_mtimecmp = ~0ULL;
  uint64_t clint_mtime = 0;
  uint32_t sig_irq = 0;

  bool halted = false;
  uint32_t tohost_exit = 0;
  std::string console;

  auto read32_ram = [&](uint64_t addr) -> uint32_t {
    uint32_t v = 0;
    if (addr >= RAM_BASE && addr + 4 <= RAM_BASE + RAM_SIZE) {
      std::memcpy(&v, &ram[addr - RAM_BASE], 4);
    }
    return v;
  };

  auto mmio_read64 = [&](uint64_t addr, uint64_t& val) -> bool {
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
    if (addr >= SIGGEN_BASE && addr + 8 <= SIGGEN_BASE + SIGGEN_SIZE) {
      val = 0;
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
    if (addr >= SIGGEN_BASE && addr < SIGGEN_BASE + SIGGEN_SIZE) {
      uint64_t off = addr - SIGGEN_BASE;
      if (off >= 4 && off < 8) {
        uint32_t sh = uint32_t((off - 4) * 8);
        uint32_t cur = (sig_irq & ~(0xFFU << sh)) | (uint32_t(byte) << sh);
        sig_irq = cur;
      }
      return true;
    }
    return false;
  };

  auto* dut = new VDitDahA3;
  dut->clock = 0;
  dut->reset = 1;
  dut->hartId = 0;
  dut->timeValue = 0;
  dut->irqTimer = 0;
  dut->irqSoftware = 0;
  dut->irqExternalM = 0;
  dut->irqExternalS = 0;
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

  for (int i = 0; i < 6; ++i) {
    dut->clock = 0; dut->eval();
    dut->clock = 1; dut->eval();
  }
  dut->reset = 0;

  std::deque<ReadTxn> rd_q;
  std::deque<WriteAddrTxn> aw_q;
  std::deque<WriteBeat> w_q;
  std::deque<WriteResp> b_q;
  uint8_t cur_w_beat = 0;
  uint8_t cur_w_resp = 0;
  uint64_t active_cycles = 0;

  for (uint64_t cyc = 0; cyc < max_cycles; ++cyc) {
    clint_mtime = cyc / 4;
    dut->timeValue = clint_mtime;
    dut->irqTimer = (clint_mtime >= clint_mtimecmp) ? 1 : 0;
    dut->irqSoftware = (clint_msip & 1) ? 1 : 0;
    dut->irqExternalM = ((sig_irq >> 31) & 1) && ((sig_irq >> 11) & 1) ? 1 : 0;
    dut->irqExternalS = ((sig_irq >> 31) & 1) && ((sig_irq >> 9) & 1) ? 1 : 0;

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
      bool touched_tohost_hi = false;
      for (int b = 0; b < 16; ++b) {
        if ((w.strb >> b) & 1U) {
          uint64_t ba = a + b;
          if (!mmio_write_byte(ba, bytes[b])) cur_w_resp = 2;
          if (ba >= tohost_addr + 4 && ba < tohost_addr + 8) touched_tohost_hi = true;
        }
      }
      if (touched_tohost_hi) {
        uint32_t lo = read32_ram(tohost_addr);
        uint32_t hi = read32_ram(tohost_addr + 4);
        if (hi == 0x01010000U) {
          console.push_back(static_cast<char>(lo & 0xFFU));
          std::memset(&ram[tohost_addr - RAM_BASE], 0, 8);
        } else if (hi == 0U && (lo & 1U)) {
          halted = true;
          tohost_exit = lo;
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
    if (halted) break;
  }

  delete dut;

  if (!halted) {
    std::fprintf(stderr, "Timeout after %llu cycles without tohost halt\n",
                 (unsigned long long)active_cycles);
    return 1;
  }

  std::ofstream sf(out_sig);
  if (!sf) {
    std::fprintf(stderr, "Failed to open signature file %s\n", out_sig);
    return 2;
  }
  uint64_t words = 0;
  for (uint64_t a = begin_sig; a + 8 <= end_sig; a += 8) {
    uint64_t val = 0;
    if (a >= RAM_BASE && a + 8 <= RAM_BASE + RAM_SIZE) {
      std::memcpy(&val, &ram[a - RAM_BASE], 8);
    }
    char line[24];
    std::snprintf(line, sizeof(line), "%016llx\n", (unsigned long long)val);
    sf << line;
    words++;
  }
  sf.close();

  std::printf("{\"cycles\":%llu,\"tohost\":%u,\"sig_words\":%llu,\"console_bytes\":%zu}\n",
              (unsigned long long)active_cycles, tohost_exit,
              (unsigned long long)words, console.size());
  return (tohost_exit == 1U) ? 0 : 1;
}
"""


def resolve_tool(cli_val: str | None, env_keys: tuple[str, ...], fallback_cmd: str | None = None) -> Path:
    candidates: list[str] = []
    if cli_val:
        candidates.append(cli_val)
    for key in env_keys:
        v = os.environ.get(key)
        if v:
            candidates.append(v)
    if fallback_cmd:
        found = shutil.which(fallback_cmd)
        if found:
            candidates.append(found)
    for c in candidates:
        p = Path(c)
        if p.is_file() and os.access(p, os.X_OK):
            return p.resolve()
        w = shutil.which(c)
        if w:
            return Path(w).resolve()
    env_hint = " / ".join(env_keys)
    raise RuntimeError(f"Required tool not found; set {env_hint} or pass CLI flag (fallback: {fallback_cmd})")


def resolve_arch_dir(cli_val: Path | None) -> Path:
    val = cli_val or (Path(os.environ["ARCH_TEST_DIR"]) if os.environ.get("ARCH_TEST_DIR") else None)
    if val is None:
        raise RuntimeError("ARCH_TEST_DIR is unset; set ARCH_TEST_DIR or pass --arch-test-dir")
    p = val.resolve()
    if not (p / "tests" / "env" / "riscv_arch_test.h").is_file():
        raise RuntimeError(f"ARCH_TEST_DIR does not look like riscv-arch-test: {p}")
    return p


def extract_symbols(elf_path: Path) -> dict[str, int]:
    with elf_path.open("rb") as fh:
        elf = ELFFile(fh)
        symtab = elf.get_section_by_name(".symtab")
        if symtab is None:
            raise RuntimeError(f"Missing .symtab in {elf_path}")
        wanted = {"tohost", "begin_signature", "end_signature", "rvtest_entry_point"}
        out = {s.name: int(s["st_value"]) for s in symtab.iter_symbols() if s.name in wanted}
    missing = wanted - out.keys()
    if missing:
        raise RuntimeError(f"Missing symbols {sorted(missing)} in {elf_path}")
    return out


def compare_signatures(name: str, dut_lines: list[str], sail_lines: list[str], spike_lines: list[str]) -> None:
    if not sail_lines:
        raise AssertionError(f"[{name}] empty reference signature")
    if sail_lines != spike_lines:
        raise AssertionError(
            f"[{name}] reference mismatch between Sail ({len(sail_lines)}) and Spike ({len(spike_lines)})"
        )
    if len(dut_lines) != len(sail_lines):
        raise AssertionError(
            f"[{name}] signature length mismatch: dut={len(dut_lines)} ref={len(sail_lines)}"
        )
    for idx, (d, r) in enumerate(zip(dut_lines, sail_lines)):
        if d != r:
            raise AssertionError(
                f"[{name}] signature word #{idx} mismatch: dut={d} sail/spike={r}"
            )


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, default=REPO_ROOT / "result" / "verify-arch")
    parser.add_argument("--arch-test-dir", type=Path, default=None)
    parser.add_argument("--sail", default=None, help="Path to sail_riscv_sim (or set SAIL_BIN)")
    parser.add_argument("--spike", default=None, help="Path to spike (or set SPIKE_BIN)")
    parser.add_argument("--tool-prefix", default=os.environ.get("RISCV_PREFIX", "riscv64-unknown-elf-"))
    parser.add_argument("--max-cycles", type=int, default=4_000_000)
    parser.add_argument("--jobs", type=int, default=int(os.environ.get("VERILATOR_JOBS", "2")))
    args = parser.parse_args()

    arch_dir = resolve_arch_dir(args.arch_test_dir)
    sail_bin = resolve_tool(args.sail, ("SAIL_BIN", "SAIL_RISCV_SIM"), "sail_riscv_sim")
    spike_bin = resolve_tool(args.spike, ("SPIKE_BIN",), "spike")
    gcc_bin = resolve_tool(args.tool_prefix + "gcc", (), args.tool_prefix + "gcc")
    objcopy_bin = resolve_tool(args.tool_prefix + "objcopy", (), args.tool_prefix + "objcopy")

    sail_ver = subprocess.check_output([str(sail_bin), "--version"], text=True).strip()
    report: dict[str, object] = {
        "sail_version": sail_ver,
        "spike_isa": SPIKE_ISA,
        "cases": [],
        "negative_controls": [],
    }

    with tempfile.TemporaryDirectory(prefix="ditdah-a3-arch-") as tmp:
        work = Path(tmp)
        rtl_dir = work / "rtl"
        inc_dir = work / "inc"
        inc_dir.mkdir()
        (inc_dir / "rvtest_config.h").write_text(RVTEST_CONFIG_H, encoding="utf-8")
        (inc_dir / "rvmodel_macros.h").write_text(RVMODEL_MACROS_H, encoding="utf-8")
        link_ld = work / "link.ld"
        link_ld.write_text(LINK_LD, encoding="utf-8")

        cfg_path = work / "arch_cfg.json"
        cfg_path.write_text(
            json.dumps(
                {
                    "resetVector": RAM_BASE,
                    "l1DBytes": 0,
                    "enableVector": False,
                    "enableZvfhmin": False,
                    "enableZvfh": False,
                    "enableZvfbfmin": False,
                    "enableZvfbfwma": False,
                    "enableZvbb": False,
                    "enableZvkt": False,
                    "enableSmstateen": False,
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
                            "base": str(SIGGEN_BASE),
                            "size": str(SIGGEN_SIZE),
                            "readable": True,
                            "writable": True,
                            "executable": False,
                            "device": True,
                            "atomic": False,
                            "dataCacheable": False,
                        },
                        {
                            "base": str(RAM_BASE),
                            "size": str(RAM_SIZE),
                            "readable": True,
                            "writable": True,
                            "executable": True,
                            "device": False,
                            "atomic": True,
                            "dataCacheable": False,
                        },
                    ],
                },
                indent=2,
            )
            + "\n",
            encoding="utf-8",
        )

        t0 = time.monotonic()
        subprocess.run(
            [
                "build-ditdah-a3",
                "--top",
                "DitDahA3",
                "--config",
                str(cfg_path),
                "--no-trace",
                "--no-formal-layers",
                "--output",
                str(rtl_dir),
            ],
            cwd=REPO_ROOT,
            check=True,
        )
        t_rtl = time.monotonic() - t0

        sim_cpp = work / "sim_arch.cpp"
        sim_cpp.write_text(ARCH_SIM_CPP, encoding="utf-8")
        waiver = [str(REPO_ROOT / "rtl" / "hardfloat_lint.vlt")] if (rtl_dir / "DitDahA3FloatLibrary.sv").is_file() else []
        obj_dir = work / "obj"

        t1 = time.monotonic()
        subprocess.run(
            [
                "verilator",
                "--cc",
                "--exe",
                "--build",
                "--output-groups",
                "16",
                "-j",
                str(max(1, args.jobs)),
                "--top-module",
                "DitDahA3",
                "-O1",
                "-CFLAGS",
                "-O1",
                "-MAKEFLAGS",
                "OPT_FAST=-O1 OPT_SLOW=-O0",
                "-Wno-WIDTH",
                "-Wno-UNUSED",
                "-Wno-UNOPTFLAT",
                "-Wno-DECLFILENAME",
                "-Wno-PINCONNECTEMPTY",
                *waiver,
                "--Mdir",
                str(obj_dir),
                "-o",
                "VDitDahA3Arch",
                "-f",
                str(rtl_dir / "filelist.f"),
                str(sim_cpp),
            ],
            cwd=rtl_dir,
            check=True,
        )
        t_compile = time.monotonic() - t1
        sim_bin = obj_dir / "VDitDahA3Arch"

        report["rtl_gen_s"] = round(t_rtl, 3)
        report["compile_s"] = round(t_compile, 3)

        sample_sigs: tuple[list[str], list[str], list[str]] | None = None

        for ext, rel_src, flen in DEFAULT_CASES:
            src_path = arch_dir / "tests" / rel_src
            if not src_path.is_file():
                raise FileNotFoundError(f"Missing upstream arch-test source: {src_path}")
            name = src_path.stem
            elf_path = work / f"{name}.elf"
            bin_path = work / f"{name}.bin"
            sail_sig = work / f"{name}.sail.sig"
            spike_sig = work / f"{name}.spike.sig"
            dut_sig = work / f"{name}.dut.sig"

            subprocess.run(
                [
                    str(gcc_bin),
                    f"-march={GCC_MARCH}",
                    "-mabi=lp64d",
                    "-mcmodel=medany",
                    "-nostdlib",
                    "-nostartfiles",
                    "-static",
                    f"-DSAIL_CLINT_BASE_ADDRESS=0x{CLINT_BASE:x}",
                    f"-DSAIL_SIMPLE_INTERRUPT_GENERATOR_BASE_ADDRESS=0x{SIGGEN_BASE:x}",
                    f"-DTEST_FLEN={flen}",
                    f'-DTEST_FILE="{src_path.name}"',
                    f"-I{inc_dir}",
                    f"-I{arch_dir / 'tests' / 'env'}",
                    "-T",
                    str(link_ld),
                    str(src_path),
                    "-o",
                    str(elf_path),
                ],
                check=True,
            )
            subprocess.run(
                [str(objcopy_bin), "-O", "binary", str(elf_path), str(bin_path)],
                check=True,
            )
            syms = extract_symbols(elf_path)
            if syms["rvtest_entry_point"] != RAM_BASE:
                raise RuntimeError(f"[{name}] unexpected entry 0x{syms['rvtest_entry_point']:x}")

            ts0 = time.monotonic()
            subprocess.run(
                [
                    str(sail_bin),
                    "--test-signature",
                    str(sail_sig),
                    "--signature-granularity",
                    "8",
                    str(elf_path),
                ],
                check=True,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
            )
            t_sail = time.monotonic() - ts0

            tk0 = time.monotonic()
            subprocess.run(
                [
                    str(spike_bin),
                    f"--isa={SPIKE_ISA}",
                    "--pmpregions=16",
                    "--pmpgranularity=4",
                    "--priv=msu",
                    f"+signature={spike_sig}",
                    "+signature-granularity=8",
                    str(elf_path),
                ],
                check=True,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
            )
            t_spike = time.monotonic() - tk0

            td0 = time.monotonic()
            proc = subprocess.run(
                [
                    str(sim_bin),
                    str(bin_path),
                    f"{syms['tohost']:x}",
                    f"{syms['begin_signature']:x}",
                    f"{syms['end_signature']:x}",
                    str(dut_sig),
                    str(args.max_cycles),
                ],
                capture_output=True,
                text=True,
            )
            t_sim = time.monotonic() - td0
            if proc.returncode != 0:
                raise RuntimeError(
                    f"[{name}] RTL simulation failed (rc={proc.returncode}):\n{proc.stdout}\n{proc.stderr}"
                )
            stats = json.loads(proc.stdout.strip().splitlines()[-1])

            dut_lines = [l.strip().lower() for l in dut_sig.read_text(encoding="utf-8").splitlines() if l.strip()]
            sail_lines = [l.strip().lower() for l in sail_sig.read_text(encoding="utf-8").splitlines() if l.strip()]
            spike_lines = [l.strip().lower() for l in spike_sig.read_text(encoding="utf-8").splitlines() if l.strip()]
            compare_signatures(name, dut_lines, sail_lines, spike_lines)

            if sample_sigs is None:
                sample_sigs = (dut_lines, sail_lines, spike_lines)

            report["cases"].append(
                {
                    "extension": ext,
                    "name": name,
                    "sig_words": len(dut_lines),
                    "cycles": stats["cycles"],
                    "sim_s": round(t_sim, 3),
                    "sail_s": round(t_sail, 3),
                    "spike_s": round(t_spike, 3),
                    "status": "PASS",
                }
            )
            print(
                f"PASS {ext:7s} {name:30s} words={len(dut_lines):5d} "
                f"cycles={stats['cycles']:7d} (rtl={t_sim:.2f}s sail={t_sail:.2f}s spike={t_spike:.2f}s)",
                flush=True,
            )

        assert sample_sigs is not None
        dut_s, sail_s, spike_s = sample_sigs
        mutated = list(dut_s)
        mutated[0] = f"{(int(mutated[0], 16) ^ 1):016x}"
        caught = False
        try:
            compare_signatures("neg_corrupt_sig_bit", mutated, sail_s, spike_s)
        except AssertionError:
            caught = True
        if not caught:
            raise RuntimeError("Negative control failed to catch 1-bit signature corruption")
        report["negative_controls"].append({"name": "corrupt_signature_bit", "status": "CAUGHT"})
        print("PASS negative_control:corrupt_signature_bit (CAUGHT)", flush=True)

    args.output.mkdir(parents=True, exist_ok=True)
    out_path = args.output / "verify_arch_sail.json"
    out_path.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
    print(f"All {len(DEFAULT_CASES)} riscv-arch-test Sail+Spike differential checks passed -> {out_path}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
