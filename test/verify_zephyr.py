#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""Zephyr RTOS real build and Verilator RTL boot verification gate for DitDah-A3."""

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

REPO_ROOT = Path(__file__).resolve().parents[1]

CLINT_BASE = 0x02000000
PLIC_BASE = 0x0C000000
UART_BASE = 0x10000000
RAM_BASE = 0x80000000
RAM_SIZE = 64 * 1024 * 1024

PASS_WITNESS = "DITDAH-A3-ZEPHYR-BOOT-PASS"
BANNER_WITNESS = "*** Booting Zephyr OS build"

APP_CMAKE = """\
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
cmake_minimum_required(VERSION 3.20.0)
find_package(Zephyr REQUIRED HINTS $ENV{ZEPHYR_BASE})
project(ditdah_a3_zephyr_boot)
target_sources(app PRIVATE src/main.c)
"""

APP_PRJ_CONF = """\
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
CONFIG_BOOT_BANNER=y
CONFIG_PRINTK=y
CONFIG_CONSOLE=y
CONFIG_UART_CONSOLE=y
CONFIG_SERIAL=y
CONFIG_SYS_CLOCK_TICKS_PER_SEC=100
CONFIG_SYS_CLOCK_HW_CYCLES_PER_SEC=100000
CONFIG_RISCV_PMP=y
CONFIG_STACK_SENTINEL=y
CONFIG_MAIN_STACK_SIZE=2048
CONFIG_ISR_STACK_SIZE=2048
CONFIG_IDLE_STACK_SIZE=1024
CONFIG_XIP=n
CONFIG_LOG=n
"""

APP_OVERLAY = """\
/* SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com> */
/* SPDX-License-Identifier: MIT */
/ {
	cpus {
		timebase-frequency = <100000>;
	};
};

&ram0 {
	reg = <0x80000000 0x04000000>;
};

&fwcfg0 {
	status = "disabled";
};

&ramfb0 {
	status = "disabled";
};
"""

APP_MAIN_C = f"""\
/* SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com> */
/* SPDX-License-Identifier: MIT */
#include <zephyr/kernel.h>
#include <zephyr/sys/printk.h>

int main(void)
{{
	int64_t t0 = k_uptime_ticks();
	k_sleep(K_TICKS(2));
	int64_t t1 = k_uptime_ticks();
	if (t1 - t0 < 2) {{
		printk("DITDAH-A3-ZEPHYR-BOOT-FAIL ticks=%lld\\n", (long long)(t1 - t0));
		return 1;
	}}
	printk("DitDah-A3 Zephyr RTOS online (ticks=%lld)\\n", (long long)(t1 - t0));
	printk("{PASS_WITNESS}\\n");
	return 0;
}}
"""

ZEPHYR_SIM_CPP = r"""\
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

static constexpr uint64_t CLINT_BASE = 0x02000000ULL;
static constexpr uint64_t CLINT_SIZE = 0x00010000ULL;
static constexpr uint64_t PLIC_BASE  = 0x0C000000ULL;
static constexpr uint64_t PLIC_SIZE  = 0x04000000ULL;
static constexpr uint64_t UART_BASE  = 0x10000000ULL;
static constexpr uint64_t UART_SIZE  = 0x00001000ULL;
static constexpr uint64_t RAM_BASE   = 0x80000000ULL;
static constexpr uint64_t RAM_SIZE   = 64ULL * 1024ULL * 1024ULL;

int main(int argc, char** argv) {
  Verilated::commandArgs(argc, argv);
  if (argc < 5) {
    std::fprintf(stderr, "Usage: %s <zephyr_bin> <uart_log> <max_cycles> <stop_token>\n", argv[0]);
    return 2;
  }
  const char* bin_path = argv[1];
  const char* uart_log_path = argv[2];
  uint64_t max_cycles = std::strtoull(argv[3], nullptr, 10);
  std::string stop_token = argv[4];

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

  std::ofstream ulog(uart_log_path, std::ios::binary);
  std::string uart_acc;
  bool found_stop = false;
  uint64_t active_cycles = 0;

  uint32_t clint_msip = 0;
  uint64_t clint_mtimecmp = ~0ULL;
  uint64_t clint_mtime = 0;
  uint8_t uart_ier = 0, uart_lcr = 0, uart_mcr = 0, uart_scr = 0;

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

  auto* dut = new VDitDahA3;
  dut->clock = 0; dut->reset = 1; dut->hartId = 0; dut->timeValue = 0;
  dut->irqTimer = 0; dut->irqSoftware = 0; dut->irqExternalM = 0; dut->irqExternalS = 0;
  dut->axi_ar_ready = 0; dut->axi_r_valid = 0; dut->axi_r_bits_id = 0;
  dut->axi_r_bits_resp = 0; dut->axi_r_bits_last = 1;
  dut->axi_aw_ready = 0; dut->axi_w_ready = 0; dut->axi_b_valid = 0;
  dut->axi_b_bits_id = 0; dut->axi_b_bits_resp = 0;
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

  for (uint64_t cyc = 0; cyc < max_cycles; ++cyc) {
    clint_mtime = cyc / 4;
    dut->timeValue = clint_mtime;
    dut->irqTimer = (clint_mtime >= clint_mtimecmp) ? 1 : 0;
    dut->irqSoftware = (clint_msip & 1) ? 1 : 0;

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
    if (found_stop) break;
  }

  delete dut;
  std::printf("{\"cycles\":%llu,\"found_stop\":%s,\"uart_bytes\":%zu}\n",
              (unsigned long long)active_cycles, found_stop ? "true" : "false", uart_acc.size());
  return found_stop ? 0 : 1;
}
"""


def resolve_zephyr_base(cli_val: Path | None) -> Path:
    val = cli_val or (Path(os.environ["ZEPHYR_BASE"]) if os.environ.get("ZEPHYR_BASE") else None)
    if val is None:
        raise RuntimeError("ZEPHYR_BASE is unset; set ZEPHYR_BASE or pass --zephyr-base")
    p = val.resolve()
    if not (p / "VERSION").is_file() or not (p / "cmake").is_dir():
        raise RuntimeError(f"ZEPHYR_BASE does not look like a Zephyr source tree: {p}")
    return p


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, default=REPO_ROOT / "result" / "verify-zephyr")
    parser.add_argument("--zephyr-base", type=Path, default=None)
    parser.add_argument("--python", default=os.environ.get("ZEPHYR_PYTHON", sys.executable))
    parser.add_argument("--tool-prefix", default=os.environ.get("RISCV_PREFIX", "riscv64-unknown-elf-"))
    parser.add_argument("--max-cycles", type=int, default=2_000_000)
    parser.add_argument("--jobs", type=int, default=int(os.environ.get("VERILATOR_JOBS", "2")))
    args = parser.parse_args()

    zephyr_base = resolve_zephyr_base(args.zephyr_base)
    for tool in ("cmake", "ninja", "dtc", args.tool_prefix + "gcc", args.tool_prefix + "objcopy"):
        if shutil.which(tool) is None:
            raise RuntimeError(f"Required tool not found on PATH: {tool}")
    gcc_found = shutil.which(args.tool_prefix + "gcc") or ""
    cross_compile_prefix = gcc_found[:-3] if gcc_found.endswith("gcc") else args.tool_prefix

    report: dict[str, object] = {
        "board": "qemu_riscv64",
        "pass_witness": PASS_WITNESS,
        "banner_witness": BANNER_WITNESS,
        "negative_controls": [],
    }

    with tempfile.TemporaryDirectory(prefix="ditdah-a3-zephyr-") as tmp:
        work = Path(tmp)
        app_dir = work / "app"
        (app_dir / "src").mkdir(parents=True)
        (app_dir / "CMakeLists.txt").write_text(APP_CMAKE, encoding="utf-8")
        (app_dir / "prj.conf").write_text(APP_PRJ_CONF, encoding="utf-8")
        (app_dir / "app.overlay").write_text(APP_OVERLAY, encoding="utf-8")
        (app_dir / "src" / "main.c").write_text(APP_MAIN_C, encoding="utf-8")

        build_dir = work / "build"
        cache_dir = work / "cache"
        env = dict(
            os.environ,
            ZEPHYR_BASE=str(zephyr_base),
            ZEPHYR_TOOLCHAIN_VARIANT="cross-compile",
            CROSS_COMPILE=cross_compile_prefix,
        )

        tz0 = time.monotonic()
        subprocess.run(
            [
                "cmake",
                "-G",
                "Ninja",
                "-S",
                str(app_dir),
                "-B",
                str(build_dir),
                "-DBOARD=qemu_riscv64",
                f"-DZEPHYR_MODULES={zephyr_base}",
                f"-DPython3_EXECUTABLE={args.python}",
                f"-DUSER_CACHE_DIR={cache_dir}",
                f"-DDTC_OVERLAY_FILE={app_dir / 'app.overlay'}",
            ],
            env=env,
            check=True,
        )
        subprocess.run(
            ["cmake", "--build", str(build_dir), "--parallel", str(max(1, args.jobs))],
            env=env,
            check=True,
        )
        t_zephyr = time.monotonic() - tz0

        zephyr_bin = build_dir / "zephyr" / "zephyr.bin"
        if not zephyr_bin.is_file():
            zephyr_elf = build_dir / "zephyr" / "zephyr.elf"
            subprocess.run(
                [args.tool_prefix + "objcopy", "-O", "binary", str(zephyr_elf), str(zephyr_bin)],
                check=True,
            )

        rtl_dir = work / "rtl"
        cfg_path = work / "zephyr_cfg.json"
        cfg_path.write_text(
            json.dumps(
                {
                    "resetVector": RAM_BASE,
                    "enableVector": False,
                    "enableZvfhmin": False,
                    "enableZvfh": False,
                    "enableZvfbfmin": False,
                    "enableZvfbfwma": False,
                    "enableZvbb": False,
                    "enableZvkt": False,
                    "memoryRegions": [
                        {
                            "base": str(CLINT_BASE),
                            "size": str(0x10000),
                            "readable": True,
                            "writable": True,
                            "executable": False,
                            "device": True,
                            "atomic": False,
                            "dataCacheable": False,
                        },
                        {
                            "base": str(PLIC_BASE),
                            "size": str(0x4000000),
                            "readable": True,
                            "writable": True,
                            "executable": False,
                            "device": True,
                            "atomic": False,
                            "dataCacheable": False,
                        },
                        {
                            "base": str(UART_BASE),
                            "size": str(0x1000),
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
                            "dataCacheable": True,
                        },
                    ],
                },
                indent=2,
            )
            + "\n",
            encoding="utf-8",
        )

        tr0 = time.monotonic()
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
        t_rtl = time.monotonic() - tr0

        sim_cpp = work / "sim_zephyr.cpp"
        sim_cpp.write_text(ZEPHYR_SIM_CPP, encoding="utf-8")
        waiver = [str(REPO_ROOT / "rtl" / "hardfloat_lint.vlt")] if (rtl_dir / "DitDahA3FloatLibrary.sv").is_file() else []
        obj_dir = work / "obj"

        tc0 = time.monotonic()
        subprocess.run(
            [
                "verilator",
                "--cc",
                "--exe",
                "--build",
                "-j",
                str(max(1, args.jobs)),
                "--top-module",
                "DitDahA3",
                "-O1",
                "-CFLAGS",
                "-O1",
                "-Wno-WIDTH",
                "-Wno-UNUSED",
                "-Wno-UNOPTFLAT",
                "-Wno-DECLFILENAME",
                "-Wno-PINCONNECTEMPTY",
                *waiver,
                "--Mdir",
                str(obj_dir),
                "-o",
                "VDitDahA3Zephyr",
                "-f",
                str(rtl_dir / "filelist.f"),
                str(sim_cpp),
            ],
            cwd=rtl_dir,
            check=True,
        )
        t_compile = time.monotonic() - tc0
        sim_bin = obj_dir / "VDitDahA3Zephyr"

        uart_log = work / "uart.log"
        ts0 = time.monotonic()
        proc = subprocess.run(
            [str(sim_bin), str(zephyr_bin), str(uart_log), str(args.max_cycles), PASS_WITNESS],
            capture_output=True,
            text=True,
        )
        t_sim = time.monotonic() - ts0
        console = uart_log.read_text(encoding="utf-8", errors="replace") if uart_log.is_file() else ""
        if proc.returncode != 0 or BANNER_WITNESS not in console or PASS_WITNESS not in console:
            raise RuntimeError(
                f"Zephyr RTOS boot failed (rc={proc.returncode}):\n"
                f"stdout={proc.stdout}\nstderr={proc.stderr}\nconsole:\n{console}"
            )
        stats = json.loads(proc.stdout.strip().splitlines()[-1])
        print(f"PASS Zephyr RTOS boot on DitDahA3 (cycles={stats['cycles']}, sim={t_sim:.2f}s)", flush=True)
        for line in console.strip().splitlines():
            print(f"  [UART] {line}", flush=True)

        # Negative control: patch entry word with infinite self-branch (jal x0, 0) -> must fail witness
        neg_bin = work / "zephyr_neg.bin"
        raw = bytearray(zephyr_bin.read_bytes())
        raw[0:4] = (0x0000006F).to_bytes(4, "little")
        neg_bin.write_bytes(raw)
        neg_log = work / "uart_neg.log"
        tn0 = time.monotonic()
        neg_proc = subprocess.run(
            [str(sim_bin), str(neg_bin), str(neg_log), "50000", PASS_WITNESS],
            capture_output=True,
            text=True,
        )
        t_neg = time.monotonic() - tn0
        if neg_proc.returncode == 0:
            raise RuntimeError("Negative control (corrupted Zephyr entry) unexpectedly PASSED!")
        print(f"PASS negative_control:corrupt_zephyr_entry (CAUGHT in {t_neg:.2f}s)", flush=True)

        report.update(
            {
                "status": "PASS",
                "zephyr_build_s": round(t_zephyr, 3),
                "rtl_gen_s": round(t_rtl, 3),
                "compile_s": round(t_compile, 3),
                "sim_s": round(t_sim, 3),
                "cycles": stats["cycles"],
                "uart_bytes": stats["uart_bytes"],
                "console": console,
                "negative_controls": [
                    {"name": "corrupt_zephyr_entry", "status": "CAUGHT", "elapsed_s": round(t_neg, 3)}
                ],
            }
        )

    args.output.mkdir(parents=True, exist_ok=True)
    out_path = args.output / "verify_zephyr.json"
    out_path.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
    print(f"Zephyr RTOS boot gate passed -> {out_path}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
