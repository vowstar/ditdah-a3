#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""End-to-end verification for DitDah-A3 external CHI-E 3-mode boundaries and AXI5 L1."""

from __future__ import annotations

import argparse
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import time
from typing import Any

REPO_ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(REPO_ROOT / "test"))
sys.path.insert(0, str(REPO_ROOT / "test" / "coherence_bus"))

from detached_fabric import elaborate_zaozi_module, parse_sv_module_ports  # noqa: E402
import verify_smp_cluster as smp  # noqa: E402


# -----------------------------------------------------------------------------
# Shared Subprocess, Elaboration, Lint, and Verilator Helpers
# -----------------------------------------------------------------------------


def _run_scala_main(
    main_class: str, args: list[str], *, check: bool = True
) -> subprocess.CompletedProcess[str]:
    env = dict(
        os.environ,
        DITDAH_A3_SOURCE=str((REPO_ROOT / "ditdah_a3" / "src").resolve()),
        DITDAH_A3_GENERATOR=main_class,
    )
    return subprocess.run(
        ["elaborate-ditdah-a3", *args],
        cwd=REPO_ROOT,
        env=env,
        capture_output=True,
        text=True,
        check=check,
    )


def _build_rtl_unit(top: str, cfg: dict[str, Any], out_dir: Path) -> tuple[Path, float]:
    out_dir = out_dir.resolve()
    cfg_path = out_dir.parent / f"{out_dir.name}.input.json"
    cfg_path.parent.mkdir(parents=True, exist_ok=True)
    cfg_path.write_text(json.dumps(cfg, indent=2) + "\n", encoding="utf-8")
    t0 = time.monotonic()
    subprocess.run(
        [
            "build-ditdah-a3",
            "--top", top,
            "--config", str(cfg_path),
            "--no-trace",
            "--no-formal-layers",
            "--output", str(out_dir),
        ],
        cwd=REPO_ROOT,
        check=True,
        capture_output=True,
        text=True,
    )
    return out_dir, round(time.monotonic() - t0, 3)


def _verilator_lint(sv_files: list[Path], top: str, *, cwd: Path | None = None) -> float:
    waiver = (
        [str(REPO_ROOT / "rtl" / "hardfloat_lint.vlt")]
        if any(p.name == "DitDahA3FloatLibrary.sv" for p in sv_files)
        else []
    )
    t0 = time.monotonic()
    subprocess.run(
        [
            "verilator",
            "--lint-only",
            "-Wall",
            "-Wno-DECLFILENAME",
            "-Wno-UNUSED",
            "-Wno-PINCONNECTEMPTY",
            *waiver,
            "--top-module", top,
            *[str(p) for p in sv_files],
        ],
        cwd=cwd or REPO_ROOT,
        check=True,
        capture_output=True,
        text=True,
    )
    return round(time.monotonic() - t0, 3)


def _compile_verilator(
    sv_files: list[Path],
    top: str,
    cpp_source: str,
    build_dir: Path,
    *,
    jobs: int = 4,
    extra_cflags: str = "",
) -> tuple[Path, float]:
    build_dir = build_dir.resolve()
    if build_dir.exists():
        shutil.rmtree(build_dir)
    build_dir.mkdir(parents=True, exist_ok=True)
    cpp_path = build_dir / "sim_main.cpp"
    cpp_path.write_text(cpp_source, encoding="utf-8")
    obj_dir = build_dir / "obj_dir"
    waiver = (
        [str(REPO_ROOT / "rtl" / "hardfloat_lint.vlt")]
        if any(p.name == "DitDahA3FloatLibrary.sv" for p in sv_files)
        else []
    )
    j = str(min(max(1, jobs), 4))
    cflags = f"-O1 -std=c++17 {extra_cflags}".strip()
    t0 = time.monotonic()
    subprocess.run(
        [
            "verilator",
            "--cc",
            "--exe",
            "--build",
            "-j", j,
            "--build-jobs", j,
            "--output-groups", "32",
            "--top-module", top,
            "--x-assign", "fast",
            "--x-initial", "fast",
            "-Wno-DECLFILENAME",
            "-Wno-UNUSED",
            "-Wno-PINCONNECTEMPTY",
            "-Wno-fatal",
            "--noassert",
            "-O1",
            "-CFLAGS", cflags,
            "--Mdir", str(obj_dir),
            *waiver,
            *[str(p) for p in sv_files],
            str(cpp_path),
        ],
        cwd=build_dir,
        check=True,
        capture_output=True,
        text=True,
    )
    return obj_dir / f"V{top}", round(time.monotonic() - t0, 3)


# -----------------------------------------------------------------------------
# Bit-Exact CHI-E Flit Codec (nodeIdBits=7, txnIdBits=12, addrBits=48, dataBits=256)
# -----------------------------------------------------------------------------


CHI_CODEC_CPP = r"""
#include <array>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <deque>
#include <vector>
#include "verilated.h"

static inline uint64_t get_bits(const uint32_t* w, int lsb, int width) {
  uint64_t val = 0;
  for (int i = 0; i < width; ++i) {
    int bit = lsb + i;
    uint32_t b = (w[bit / 32] >> (bit % 32)) & 1u;
    val |= (uint64_t(b) << i);
  }
  return val;
}

static inline void set_bits(uint32_t* w, int lsb, int width, uint64_t val) {
  for (int i = 0; i < width; ++i) {
    int bit = lsb + i;
    if ((val >> i) & 1ULL) w[bit / 32] |= (1u << (bit % 32));
    else                   w[bit / 32] &= ~(1u << (bit % 32));
  }
}

struct ReqFields {
  uint8_t qos, tgtId, srcId, returnNid, opcode, size, order, pCrdType, memAttr, lpid, groupIdExt, tagOp;
  uint16_t txnId, returnTxnId;
  uint64_t addr;
  bool stashNidValid, ns, likelyShared, allowRetry, snpAttr, excl, expCompAck, traceTag;
};

static void pack_req(uint32_t* w, const ReqFields& r) {
  std::memset(w, 0, 5 * sizeof(uint32_t));
  set_bits(w, 0, 4, r.qos);
  set_bits(w, 4, 7, r.tgtId);
  set_bits(w, 11, 7, r.srcId);
  set_bits(w, 18, 12, r.txnId);
  set_bits(w, 30, 7, r.returnNid);
  set_bits(w, 37, 1, r.stashNidValid);
  set_bits(w, 38, 12, r.returnTxnId);
  set_bits(w, 50, 7, r.opcode);
  set_bits(w, 57, 3, r.size);
  set_bits(w, 60, 48, r.addr);
  set_bits(w, 108, 1, r.ns);
  set_bits(w, 109, 1, r.likelyShared);
  set_bits(w, 110, 1, r.allowRetry);
  set_bits(w, 111, 2, r.order);
  set_bits(w, 113, 4, r.pCrdType);
  set_bits(w, 117, 4, r.memAttr);
  set_bits(w, 121, 1, r.snpAttr);
  set_bits(w, 122, 5, r.lpid);
  set_bits(w, 127, 3, r.groupIdExt);
  set_bits(w, 130, 1, r.excl);
  set_bits(w, 131, 1, r.expCompAck);
  set_bits(w, 132, 2, r.tagOp);
  set_bits(w, 134, 1, r.traceTag);
}

struct RspFields {
  uint8_t qos, tgtId, srcId, opcode, respErr, resp, fwdState, cBusy, pCrdType, tagOp;
  uint16_t txnId, dbid;
  bool traceTag;
};

static RspFields unpack_rsp(const uint32_t* w) {
  RspFields r{};
  r.qos      = get_bits(w, 0, 4);
  r.tgtId    = get_bits(w, 4, 7);
  r.srcId    = get_bits(w, 11, 7);
  r.txnId    = get_bits(w, 18, 12);
  r.opcode   = get_bits(w, 30, 5);
  r.respErr  = get_bits(w, 35, 2);
  r.resp     = get_bits(w, 37, 3);
  r.fwdState = get_bits(w, 40, 3);
  r.cBusy    = get_bits(w, 43, 3);
  r.dbid     = get_bits(w, 46, 12);
  r.pCrdType = get_bits(w, 58, 4);
  r.tagOp    = get_bits(w, 62, 2);
  r.traceTag = get_bits(w, 64, 1);
  return r;
}

struct DatFields {
  uint8_t qos, tgtId, srcId, homeNid, opcode, respErr, resp, dataSource, cBusy, ccid, dataId, tagOp, tag, tu;
  uint16_t txnId, dbid;
  bool traceTag;
  uint32_t be;
  std::array<uint64_t, 4> data;
};

static DatFields unpack_dat(const uint32_t* w) {
  DatFields d{};
  d.qos        = get_bits(w, 0, 4);
  d.tgtId      = get_bits(w, 4, 7);
  d.srcId      = get_bits(w, 11, 7);
  d.txnId      = get_bits(w, 18, 12);
  d.homeNid    = get_bits(w, 30, 7);
  d.opcode     = get_bits(w, 37, 4);
  d.respErr    = get_bits(w, 41, 2);
  d.resp       = get_bits(w, 43, 3);
  d.dataSource = get_bits(w, 46, 4);
  d.cBusy      = get_bits(w, 50, 3);
  d.dbid       = get_bits(w, 53, 12);
  d.ccid       = get_bits(w, 65, 2);
  d.dataId     = get_bits(w, 67, 2);
  d.tagOp      = get_bits(w, 69, 2);
  d.tag        = get_bits(w, 71, 8);
  d.tu         = get_bits(w, 79, 2);
  d.traceTag   = get_bits(w, 81, 1);
  d.be         = uint32_t(get_bits(w, 82, 32));
  for (int i = 0; i < 4; ++i) d.data[i] = get_bits(w, 114 + i * 64, 64);
  return d;
}

static void pack_dat(uint32_t* w, const DatFields& d) {
  std::memset(w, 0, 12 * sizeof(uint32_t));
  set_bits(w, 0, 4, d.qos);
  set_bits(w, 4, 7, d.tgtId);
  set_bits(w, 11, 7, d.srcId);
  set_bits(w, 18, 12, d.txnId);
  set_bits(w, 30, 7, d.homeNid);
  set_bits(w, 37, 4, d.opcode);
  set_bits(w, 41, 2, d.respErr);
  set_bits(w, 43, 3, d.resp);
  set_bits(w, 46, 4, d.dataSource);
  set_bits(w, 50, 3, d.cBusy);
  set_bits(w, 53, 12, d.dbid);
  set_bits(w, 65, 2, d.ccid);
  set_bits(w, 67, 2, d.dataId);
  set_bits(w, 69, 2, d.tagOp);
  set_bits(w, 71, 8, d.tag);
  set_bits(w, 79, 2, d.tu);
  set_bits(w, 81, 1, d.traceTag);
  set_bits(w, 82, 32, d.be);
  for (int i = 0; i < 4; ++i) set_bits(w, 114 + i * 64, 64, d.data[i]);
}

#define CHECK_OR_FAIL(cond, msg) \
  do { \
    if (!(cond)) { \
      std::fprintf(stderr, "CHECK_FAIL (%s:%d): %s\n", __FILE__, __LINE__, msg); \
      std::exit(1); \
    } \
  } while (0)
"""


# -----------------------------------------------------------------------------
# 1. Syntheke Axi5Protocol & ChiLinkProtocol Negotiation + Negative Controls
# -----------------------------------------------------------------------------


def run_syntheke_protocol_checks(work_dir: Path) -> dict[str, Any]:
    t0 = time.monotonic()

    # AXI4-compatible wire degradation when all 3 AXI5 flags are false
    res_deg = _run_scala_main("DitDahA3ChiExtAxi5Main", ["--mode", "axi4-degrade"])
    if "PASS axi4-degrade" not in res_deg.stdout:
        raise RuntimeError(f"axi4-degrade failed:\n{res_deg.stdout}\n{res_deg.stderr}")

    # Positive full AXI5 L1 negotiation
    axi5_out = work_dir / "syntheke_axi5_pos"
    res_pos = _run_scala_main("DitDahA3ChiExtAxi5Main", ["--mode", "axi5-protocol", "--output", str(axi5_out)])
    if "Negotiated axi5-protocol" not in res_pos.stdout:
        raise RuntimeError(f"axi5-protocol negotiation failed:\n{res_pos.stdout}\n{res_pos.stderr}")
    spec = json.loads((axi5_out / "syntheke_spec.json").read_text(encoding="utf-8"))
    if spec.get("mode") != "axi5-protocol":
        raise RuntimeError(f"Unexpected syntheke_spec mode: {spec.get('mode')}")

    axi5_negs: dict[str, str] = {}
    for neg, expected_substr in [
        ("atomic-mismatch", "atomic transactions"),
        ("wakeup-mismatch", "AWAKEUP"),
        ("poison-mismatch", "poison"),
        ("clock-mismatch", "clock domain mismatch"),
    ]:
        proc = _run_scala_main(
            "DitDahA3ChiExtAxi5Main",
            ["--mode", "axi5-protocol", "--negative-test", neg, "--output", str(work_dir / f"axi5_neg_{neg}")],
            check=False,
        )
        combined = proc.stdout + proc.stderr
        if proc.returncode == 0 or expected_substr not in combined:
            raise RuntimeError(
                f"AXI5 negative control {neg} did not fail with '{expected_substr}': rc={proc.returncode}\n{combined}"
            )
        axi5_negs[neg] = "CAUGHT"

    # CHI-E ICN Syntheke negotiation for Crossbar & Ring + negative controls
    for topo in ("Crossbar", "Ring"):
        out_t = work_dir / f"syntheke_icn_{topo.lower()}"
        res_t = _run_scala_main(
            "DitDahA3ChiIcnMain",
            ["--mode", "negotiate", "--topology", topo, "--output", str(out_t)],
        )
        if f"Negotiated DitDahA3ChiSystem_{topo}" not in res_t.stdout:
            raise RuntimeError(f"CHI ICN {topo} negotiation failed:\n{res_t.stdout}\n{res_t.stderr}")

    chi_negs: dict[str, str] = {}
    for neg, expected_substr in [
        ("duplicate-node-id", "duplicate CHI nodeId"),
        ("sam-overlap", "overlapping CHI SAM ranges"),
        ("data-bits-mismatch", "dataBits mismatch"),
        ("lcredit-mismatch", "lCreditDepth mismatch"),
        ("clock-domain-mismatch", "clock domain mismatch"),
    ]:
        proc = _run_scala_main(
            "DitDahA3ChiIcnMain",
            ["--mode", "negotiate", "--topology", "Crossbar", "--negative-test", neg, "--output", str(work_dir / f"chi_neg_{neg}")],
            check=False,
        )
        combined = proc.stdout + proc.stderr
        if proc.returncode == 0 or expected_substr not in combined:
            raise RuntimeError(
                f"CHI negative control {neg} did not fail with '{expected_substr}': rc={proc.returncode}\n{combined}"
            )
        chi_negs[neg] = "CAUGHT"

    # Parameter contract validation for all 6 externalChiMode x topology combinations
    cfg_dir = work_dir / "cfg_matrix"
    cfg_dir.mkdir(parents=True, exist_ok=True)
    for topo in ("Crossbar", "Ring"):
        for mode in ("ExposeRnf", "ExposeCoherentPeer", "ExposeSnf"):
            cfg = smp.cluster_config(harts=2, topology=topo)
            cfg["externalChiMode"] = mode
            cfg["externalAxi5"] = True
            in_p = cfg_dir / f"pos_{topo.lower()}_{mode}.json"
            out_p = cfg_dir / f"pos_{topo.lower()}_{mode}.out.json"
            in_p.write_text(json.dumps(cfg, indent=2) + "\n", encoding="utf-8")
            subprocess.run(
                ["configure-ditdah-a3", "--rtl", "--config", str(in_p), "--output", str(out_p)],
                cwd=REPO_ROOT,
                check=True,
                capture_output=True,
                text=True,
            )

    cfg_negs: dict[str, str] = {}
    for neg_name, overrides, expected_substr in [
        ("ext_chi_without_chi", {"chiInterconnect": False, "externalChiMode": "ExposeRnf", "enableCoherentDma": False}, "externalChiMode requires chiInterconnect"),
        ("ext_axi5_without_chi", {"chiInterconnect": False, "externalAxi5": True, "enableCoherentDma": False}, "externalAxi5 requires chiInterconnect"),
        ("invalid_ext_chi_mode", {"chiInterconnect": True, "externalChiMode": "InvalidMode"}, "externalChiMode must be"),
    ]:
        cfg = smp.cluster_config(harts=2, topology="Crossbar")
        cfg.update(overrides)
        in_p = cfg_dir / f"neg_{neg_name}.json"
        out_p = cfg_dir / f"neg_{neg_name}.out.json"
        in_p.write_text(json.dumps(cfg, indent=2) + "\n", encoding="utf-8")
        proc = subprocess.run(
            ["configure-ditdah-a3", "--rtl", "--config", str(in_p), "--output", str(out_p)],
            cwd=REPO_ROOT,
            capture_output=True,
            text=True,
        )
        combined = proc.stdout + proc.stderr
        if proc.returncode == 0 or expected_substr not in combined:
            raise RuntimeError(f"Config negative control {neg_name} did not reject cleanly:\n{combined}")
        cfg_negs[neg_name] = "CAUGHT"

    dt = round(time.monotonic() - t0, 3)
    print(f"PASS syntheke_and_config_contracts axi5_neg={len(axi5_negs)} chi_neg={len(chi_negs)} cfg_neg={len(cfg_negs)} ({dt:.2f}s)")
    return {
        "case": "syntheke_and_config_contracts",
        "status": "PASS",
        "axi5_negatives": axi5_negs,
        "chi_negatives": chi_negs,
        "config_negatives": cfg_negs,
        "total_s": dt,
    }


# -----------------------------------------------------------------------------
# 2. Cycle-Accurate Verilator DitDahA3ChiSnfAxiBridge AXI5 (64b & 128b)
# -----------------------------------------------------------------------------


def _snf_axi5_sim_cpp(axi_data_bits: int) -> str:
    axi_bytes = axi_data_bits // 8
    axi_size_log = axi_bytes.bit_length() - 1
    poison_bits = (axi_data_bits + 63) // 64
    if axi_data_bits == 64:
        wdata_read = """
        uint8_t beat_bytes[8];
        uint64_t wd = dut.axi5_w_bits_data;
        std::memcpy(beat_bytes, &wd, 8);
"""
        rdata_write = """
        uint64_t rd = 0;
        std::memcpy(&rd, rbeat_bytes, 8);
        dut.axi5_r_bits_data = rd;
"""
    else:
        wdata_read = """
        uint8_t beat_bytes[16];
        for (int wi = 0; wi < 4; ++wi) std::memcpy(&beat_bytes[wi * 4], &dut.axi5_w_bits_data[wi], 4);
"""
        rdata_write = """
        for (int wi = 0; wi < 4; ++wi) std::memcpy(&dut.axi5_r_bits_data[wi], &rbeat_bytes[wi * 4], 4);
"""

    return (
        '#include "VDitDahA3ChiSnfAxiBridge.h"\n'
        + CHI_CODEC_CPP
        + f"""
static constexpr int AXI_BYTES = {axi_bytes};
static constexpr int AXI_SIZE_LOG = {axi_size_log};
static constexpr int POISON_BITS = {poison_bits};

struct Axi5Subordinate {{
  std::vector<uint8_t> mem;
  uint64_t ram_base = 0x10000ULL;
  bool force_rpoison = false;
  bool drop_rpoison_neg = false;
  bool force_rresp_slverr = false;
  int atomic_resp_mode = 0; // 0: B then R, 1: R then B, 2: same cycle B+R, 3: R before WLAST

  struct ActiveWr {{
    uint8_t id, len, size, burst, atop, beat;
    uint64_t addr;
    std::vector<std::array<uint8_t, 16>> beats;
    std::vector<uint32_t> strbs;
    std::vector<uint8_t> poisons;
    bool early_r_queued = false;
  }};
  struct PendingB {{ uint8_t id; uint8_t resp; int delay; }};
  struct PendingR {{ uint8_t id; uint8_t resp; uint8_t poison; bool last; int delay; std::array<uint8_t, 16> data; }};

  std::deque<ActiveWr> wr_q;
  std::deque<PendingB> b_q;
  std::deque<PendingR> r_q;
  uint32_t active_ar_mask = 0;
  uint32_t active_aw_mask = 0;
  uint32_t active_atomic_mask = 0;
  std::array<bool, 16> atomic_b_done{{}};
  std::array<bool, 16> atomic_r_done{{}};
  std::array<bool, 16> atomic_has_r{{}};
  uint64_t total_atomics = 0;
  uint64_t total_wpoison_nonzero = 0;

  Axi5Subordinate() : mem(65536, 0) {{}}

  uint64_t read_le(uint64_t addr, int nbytes) {{
    uint64_t off = addr - ram_base;
    uint64_t v = 0;
    for (int i = 0; i < nbytes; ++i) v |= (uint64_t(mem[off + i]) << (8 * i));
    return v;
  }}
  void write_le(uint64_t addr, int nbytes, uint64_t v) {{
    uint64_t off = addr - ram_base;
    for (int i = 0; i < nbytes; ++i) mem[off + i] = uint8_t((v >> (8 * i)) & 0xffu);
  }}
  static int64_t sext(uint64_t v, int nbytes) {{
    int bits = nbytes * 8;
    if (bits == 64) return static_cast<int64_t>(v);
    uint64_t sign = 1ULL << (bits - 1);
    return static_cast<int64_t>((v ^ sign) - sign);
  }}
  static uint64_t mask_n(uint64_t v, int nbytes) {{
    return (nbytes == 8) ? v : (v & ((1ULL << (nbytes * 8)) - 1ULL));
  }}

  uint8_t eff_rpoison() const {{
    return (force_rpoison && !drop_rpoison_neg) ? uint8_t((1u << POISON_BITS) - 1u) : 0;
  }}

  void queue_atomic_r(uint8_t id, uint64_t addr, int r_bytes, int delay) {{
    int beats = (r_bytes + AXI_BYTES - 1) / AXI_BYTES;
    if (beats < 1) beats = 1;
    uint64_t start_beat_addr = addr & ~uint64_t(AXI_BYTES - 1);
    for (int b = 0; b < beats; ++b) {{
      PendingR pr{{}};
      pr.id = id;
      pr.resp = force_rresp_slverr ? 2 : 0;
      pr.poison = eff_rpoison();
      pr.last = (b == beats - 1);
      pr.delay = delay + b;
      uint64_t ba = start_beat_addr + uint64_t(b) * AXI_BYTES;
      for (int i = 0; i < AXI_BYTES; ++i) pr.data[i] = mem[ba - ram_base + i];
      r_q.push_back(pr);
    }}
  }}

  void execute_write_or_atomic(const ActiveWr& w) {{
    int beat_bytes = 1 << w.size;
    int total_bytes = (int(w.len) + 1) * beat_bytes;
    if (w.atop == 0) {{
      for (size_t k = 0; k < w.beats.size(); ++k) {{
        uint64_t ba = (w.addr & ~uint64_t(AXI_BYTES - 1)) + k * AXI_BYTES;
        for (int i = 0; i < AXI_BYTES; ++i) {{
          if ((w.strbs[k] >> i) & 1u) mem[ba - ram_base + i] = w.beats[k][i];
        }}
      }}
      b_q.push_back({{w.id, 0, 1}});
      return;
    }}
    total_atomics++;
    bool is_store = (w.atop >= 0x10 && w.atop <= 0x17);
    bool is_load  = (w.atop >= 0x20 && w.atop <= 0x27);
    bool is_swap  = (w.atop == 0x30);
    bool is_cmp   = (w.atop == 0x31);
    CHECK_OR_FAIL(is_store || is_load || is_swap || is_cmp, "Illegal AWATOP");

    if (is_store || is_load || is_swap) {{
      CHECK_OR_FAIL(w.len == 0 && w.burst == 1 && total_bytes <= 8, "Bad atomic store/load/swap shape");
      CHECK_OR_FAIL((w.addr & uint64_t(total_bytes - 1)) == 0, "Unaligned atomic addr");
      uint32_t lane = uint32_t(w.addr & uint64_t(AXI_BYTES - 1));
      uint32_t exp_strb = ((1u << total_bytes) - 1u) << lane;
      CHECK_OR_FAIL(w.strbs[0] == exp_strb, "Bad atomic WSTRB");
      uint64_t operand = 0;
      for (int i = 0; i < total_bytes; ++i) operand |= uint64_t(w.beats[0][lane + i]) << (8 * i);
      uint64_t oldv = read_le(w.addr, total_bytes);
      uint64_t newv = oldv;
      if (is_swap) {{
        newv = operand;
      }} else {{
        uint8_t subop = w.atop & 0x7u;
        switch (subop) {{
          case 0: newv = oldv + operand; break;
          case 1: newv = oldv & ~operand; break;
          case 2: newv = oldv ^ operand; break;
          case 3: newv = oldv | operand; break;
          case 4: newv = (sext(oldv, total_bytes) > sext(operand, total_bytes)) ? oldv : operand; break;
          case 5: newv = (sext(oldv, total_bytes) < sext(operand, total_bytes)) ? oldv : operand; break;
          case 6: newv = (oldv > operand) ? oldv : operand; break;
          case 7: newv = (oldv < operand) ? oldv : operand; break;
        }}
      }}
      if (is_load || is_swap) {{
        int b_delay = (atomic_resp_mode == 1) ? 3 : 1;
        int r_delay = (atomic_resp_mode == 0) ? 3 : 1;
        if (!w.early_r_queued) queue_atomic_r(w.id, w.addr, total_bytes, r_delay);
        b_q.push_back({{w.id, 0, b_delay}});
      }} else {{
        b_q.push_back({{w.id, 0, 1}});
      }}
      write_le(w.addr, total_bytes, mask_n(newv, total_bytes));
      return;
    }}

    // AtomicCompare (0x31)
    CHECK_OR_FAIL(total_bytes == 2 || total_bytes == 4 || total_bytes == 8 || total_bytes == 16 || total_bytes == 32,
                  "Bad AtomicCompare total_bytes");
    int half = total_bytes / 2;
    CHECK_OR_FAIL((w.addr & uint64_t(half - 1)) == 0, "Unaligned AtomicCompare addr");
    bool is_upper = ((w.addr & uint64_t(total_bytes - 1)) != 0);
    CHECK_OR_FAIL(w.burst == (is_upper ? 2 : 1), "Bad AtomicCompare AWBURST");
    if (total_bytes <= AXI_BYTES) {{
      CHECK_OR_FAIL(w.len == 0 && beat_bytes == total_bytes, "Bad single-beat AtomicCompare len/size");
    }} else {{
      CHECK_OR_FAIL(w.size == AXI_SIZE_LOG && int(w.len) == (total_bytes / AXI_BYTES) - 1,
                    "Bad multi-beat AtomicCompare len/size");
    }}
    uint8_t cmp_buf[16]{{}}, swp_buf[16]{{}};
    uint64_t block_base = w.addr & ~uint64_t(total_bytes - 1);
    if (w.len == 0) {{
      uint32_t lane = uint32_t(block_base & uint64_t(AXI_BYTES - 1));
      uint32_t exp_strb = ((total_bytes == AXI_BYTES) ? ((1u << AXI_BYTES) - 1u) : (((1u << total_bytes) - 1u) << lane));
      CHECK_OR_FAIL(w.strbs[0] == exp_strb, "Bad single-beat AtomicCompare WSTRB");
      for (int i = 0; i < total_bytes; ++i) {{
        uint64_t byte_addr = block_base + i;
        bool in_cmp = (byte_addr >= w.addr) && (byte_addr < w.addr + uint64_t(half));
        if (in_cmp) {{
          cmp_buf[byte_addr - w.addr] = w.beats[0][lane + i];
        }} else {{
          uint64_t swp_base = is_upper ? (w.addr - uint64_t(half)) : (w.addr + uint64_t(half));
          swp_buf[byte_addr - swp_base] = w.beats[0][lane + i];
        }}
      }}
    }} else {{
      for (size_t k = 0; k < w.beats.size(); ++k) {{
        uint64_t raw_a = w.addr + k * uint64_t(beat_bytes);
        uint64_t ba = is_upper ? (block_base | (raw_a & uint64_t(total_bytes - 1))) : raw_a;
        uint32_t lane = uint32_t(ba & uint64_t(AXI_BYTES - 1));
        uint32_t exp_strb = (1u << AXI_BYTES) - 1u;
        CHECK_OR_FAIL(w.strbs[k] == exp_strb, "Bad multi-beat AtomicCompare WSTRB");
        for (int i = 0; i < beat_bytes; ++i) {{
          uint64_t byte_addr = ba + i;
          bool in_cmp = (byte_addr >= w.addr) && (byte_addr < w.addr + uint64_t(half));
          if (in_cmp) {{
            cmp_buf[byte_addr - w.addr] = w.beats[k][lane + i];
          }} else {{
            uint64_t swp_base = is_upper ? (w.addr - uint64_t(half)) : (w.addr + uint64_t(half));
            swp_buf[byte_addr - swp_base] = w.beats[k][lane + i];
          }}
        }}
      }}
    }}
    int b_delay = (atomic_resp_mode == 1) ? 3 : 1;
    int r_delay = (atomic_resp_mode == 0) ? 3 : 1;
    if (!w.early_r_queued) queue_atomic_r(w.id, w.addr, half, r_delay);
    b_q.push_back({{w.id, 0, b_delay}});
    bool eq = true;
    for (int i = 0; i < half; ++i) {{
      if (mem[w.addr - ram_base + i] != cmp_buf[i]) eq = false;
    }}
    if (eq) {{
      for (int i = 0; i < half; ++i) mem[w.addr - ram_base + i] = swp_buf[i];
    }}
  }}
}};

struct SnfAxi5Harness {{
  VDitDahA3ChiSnfAxiBridge dut;
  Axi5Subordinate sub;
  uint64_t cyc = 0;
  int peerReqCred = 0, peerDatCred = 0;
  int myRspCred = 0, myDatCred = 0;
  bool prevAwakeup = false;
  bool prevArStall = false, prevAwStall = false, prevWStall = false;
  bool sawAwakeupRise = false, sawAwakeupFall = false;
  std::deque<RspFields> rxRsps;
  std::deque<DatFields> rxDats;
  std::deque<ReqFields> txReqQ;
  std::deque<DatFields> txDatQ;

  void reset() {{
    std::memset(&dut.chi_txReq_flit, 0, sizeof(dut.chi_txReq_flit));
    std::memset(&dut.chi_txDat_flit, 0, sizeof(dut.chi_txDat_flit));
    dut.reset_reset = 1;
    dut.txEnable = 1;
    dut.chi_txSActive = 0;
    dut.chi_txLinkActiveReq = 0;
    dut.chi_rxLinkActiveAck = 0;
    dut.chi_txReq_flitPend = 0;
    dut.chi_txReq_flitV = 0;
    dut.chi_txDat_flitPend = 0;
    dut.chi_txDat_flitV = 0;
    dut.chi_rxRsp_lcrdv = 0;
    dut.chi_rxDat_lcrdv = 0;
    dut.axi5_ar_ready = 1;
    dut.axi5_aw_ready = 1;
    dut.axi5_w_ready = 1;
    dut.axi5_r_valid = 0;
    dut.axi5_b_valid = 0;
    dut.axi5_r_bits_poison = 0;
    for (int i = 0; i < 6; ++i) {{ dut.clock_clock = 0; dut.eval(); dut.clock_clock = 1; dut.eval(); }}
    dut.reset_reset = 0;
    prevAwakeup = false;
  }}

  void step(bool inject_stall = false) {{
    dut.chi_txLinkActiveReq = 1;
    dut.chi_txSActive = 1;
    dut.chi_rxLinkActiveAck = dut.chi_rxLinkActiveReq ? 1 : 0;

    dut.chi_rxRsp_lcrdv = (dut.chi_rxLinkActiveAck && myRspCred < 4) ? 1 : 0;
    dut.chi_rxDat_lcrdv = (dut.chi_rxLinkActiveAck && myDatCred < 4) ? 1 : 0;

    bool sendReq = !txReqQ.empty() && peerReqCred > 0 && dut.chi_txLinkActiveAck;
    dut.chi_txReq_flitPend = sendReq ? 1 : 0;
    dut.chi_txReq_flitV = sendReq ? 1 : 0;
    if (sendReq) {{ pack_req(dut.chi_txReq_flit.data(), txReqQ.front()); txReqQ.pop_front(); peerReqCred--; }}

    bool sendDat = !txDatQ.empty() && peerDatCred > 0 && dut.chi_txLinkActiveAck;
    dut.chi_txDat_flitPend = sendDat ? 1 : 0;
    dut.chi_txDat_flitV = sendDat ? 1 : 0;
    if (sendDat) {{ pack_dat(dut.chi_txDat_flit.data(), txDatQ.front()); txDatQ.pop_front(); peerDatCred--; }}

    dut.axi5_ar_ready = inject_stall ? 0 : 1;
    dut.axi5_aw_ready = inject_stall ? 0 : 1;
    dut.axi5_w_ready  = inject_stall ? 0 : 1;

    dut.axi5_b_valid = 0;
    if (!sub.b_q.empty() && sub.b_q.front().delay <= 0) {{
      dut.axi5_b_valid = 1;
      dut.axi5_b_bits_id = sub.b_q.front().id;
      dut.axi5_b_bits_resp = sub.b_q.front().resp;
    }}
    dut.axi5_r_valid = 0;
    if (!sub.r_q.empty() && sub.r_q.front().delay <= 0) {{
      dut.axi5_r_valid = 1;
      dut.axi5_r_bits_id = sub.r_q.front().id;
      dut.axi5_r_bits_resp = sub.r_q.front().resp;
      dut.axi5_r_bits_last = sub.r_q.front().last ? 1 : 0;
      dut.axi5_r_bits_poison = sub.r_q.front().poison;
      uint8_t rbeat_bytes[16];
      std::memcpy(rbeat_bytes, sub.r_q.front().data.data(), 16);
      {rdata_write}
    }}

    dut.clock_clock = 0;
    dut.eval();

    bool awkp = dut.axi5_awakeup != 0;
    if (!prevAwakeup && awkp) sawAwakeupRise = true;
    if (sawAwakeupRise && prevAwakeup && !awkp) sawAwakeupFall = true;
    if (dut.axi5_ar_valid || dut.axi5_aw_valid || dut.axi5_w_valid) {{
      CHECK_OR_FAIL(awkp && prevAwakeup, "AXI5 AWAKEUP must lead ARVALID/AWVALID/WVALID by >=1 cycle");
    }}
    if (prevArStall || prevAwStall || prevWStall) {{
      CHECK_OR_FAIL(awkp, "AXI5 AWAKEUP must not fall during VALID&&!READY stall");
    }}
    prevArStall = dut.axi5_ar_valid && !dut.axi5_ar_ready;
    prevAwStall = dut.axi5_aw_valid && !dut.axi5_aw_ready;
    prevWStall  = dut.axi5_w_valid  && !dut.axi5_w_ready;
    prevAwakeup = awkp;

    if (dut.chi_txReq_lcrdv) peerReqCred++;
    if (dut.chi_txDat_lcrdv) peerDatCred++;
    if (dut.chi_rxRsp_lcrdv) myRspCred++;
    if (dut.chi_rxDat_lcrdv) myDatCred++;
    if (dut.chi_rxRsp_flitV) {{
      myRspCred--;
      auto r = unpack_rsp(dut.chi_rxRsp_flit.data());
      if (r.opcode != 0) rxRsps.push_back(r);
    }}
    if (dut.chi_rxDat_flitV) {{
      myDatCred--;
      auto d = unpack_dat(dut.chi_rxDat_flit.data());
      if (d.opcode != 0) rxDats.push_back(d);
    }}

    bool ar_fire = dut.axi5_ar_valid && dut.axi5_ar_ready;
    bool aw_fire = dut.axi5_aw_valid && dut.axi5_aw_ready;
    bool w_fire  = dut.axi5_w_valid  && dut.axi5_w_ready;
    bool b_fire  = dut.axi5_b_valid  && dut.axi5_b_ready;
    bool r_fire  = dut.axi5_r_valid  && dut.axi5_r_ready;

    if (ar_fire) {{
      uint8_t id = dut.axi5_ar_bits_id;
      CHECK_OR_FAIL(((sub.active_atomic_mask >> id) & 1u) == 0, "ARID collided with active atomic AWID");
      sub.active_ar_mask |= (1u << id);
      uint64_t addr = dut.axi5_ar_bits_addr;
      int len = dut.axi5_ar_bits_len;
      uint64_t base_a = addr & ~uint64_t(AXI_BYTES - 1);
      for (int b = 0; b <= len; ++b) {{
        Axi5Subordinate::PendingR pr{{}};
        pr.id = id;
        pr.resp = 0;
        pr.poison = sub.eff_rpoison();
        pr.last = (b == len);
        pr.delay = 2 + b;
        uint64_t ba = base_a + uint64_t(b) * AXI_BYTES;
        for (int i = 0; i < AXI_BYTES; ++i) pr.data[i] = sub.mem[ba - sub.ram_base + i];
        sub.r_q.push_back(pr);
      }}
    }}
    if (aw_fire) {{
      uint8_t id = dut.axi5_aw_bits_id;
      uint8_t atop = dut.axi5_aw_bits_atop;
      if (atop != 0) {{
        CHECK_OR_FAIL(dut.axi5_aw_bits_lock == 0, "AWLOCK must be 0 for atomic");
        CHECK_OR_FAIL(dut.axi5_aw_bits_cache != 1, "AWCACHE Device Bufferable (1) is illegal for atomic");
        CHECK_OR_FAIL(sub.wr_q.empty(), "Atomic AW must drain prior W bursts first");
        CHECK_OR_FAIL(((sub.active_ar_mask >> id) & 1u) == 0, "Atomic AWID collided with active ARID");
        CHECK_OR_FAIL(((sub.active_aw_mask >> id) & 1u) == 0, "Atomic AWID collided with active AWID");
        CHECK_OR_FAIL(((sub.active_atomic_mask >> id) & 1u) == 0, "Atomic AWID collided with active Atomic AWID");
        CHECK_OR_FAIL(!(ar_fire && dut.axi5_ar_bits_id == id), "Same-cycle ARID/Atomic AWID collision");
        sub.active_atomic_mask |= (1u << id);
        sub.atomic_b_done[id] = false;
        sub.atomic_r_done[id] = false;
        sub.atomic_has_r[id] = ((atop & 0x20u) != 0);
      }} else {{
        CHECK_OR_FAIL(((sub.active_atomic_mask >> id) & 1u) == 0, "Non-atomic AWID collided with active atomic");
        sub.active_aw_mask |= (1u << id);
      }}
      Axi5Subordinate::ActiveWr aw{{}};
      aw.id = id;
      aw.addr = dut.axi5_aw_bits_addr;
      aw.len = dut.axi5_aw_bits_len;
      aw.size = dut.axi5_aw_bits_size;
      aw.burst = dut.axi5_aw_bits_burst;
      aw.atop = atop;
      aw.beat = 0;
      if (sub.atomic_resp_mode == 3 && atop == 0x31 && aw.len > 0) {{
        int half = ((int(aw.len) + 1) * (1 << aw.size)) / 2;
        sub.queue_atomic_r(id, aw.addr, half, 0);
        aw.early_r_queued = true;
      }}
      sub.wr_q.push_back(aw);
    }}
    if (w_fire) {{
      CHECK_OR_FAIL(!sub.wr_q.empty(), "W beat without active AW");
      auto& w = sub.wr_q.front();
      {wdata_read}
      std::array<uint8_t, 16> bcopy{{}};
      std::memcpy(bcopy.data(), beat_bytes, AXI_BYTES);
      w.beats.push_back(bcopy);
      w.strbs.push_back(dut.axi5_w_bits_strb);
      uint8_t wp = dut.axi5_w_bits_poison;
      w.poisons.push_back(wp);
      if (wp != 0) sub.total_wpoison_nonzero++;
      if (dut.axi5_w_bits_last) {{
        CHECK_OR_FAIL(w.beats.size() == size_t(w.len) + 1, "WLAST beat count mismatch");
        auto done_w = w;
        sub.wr_q.pop_front();
        sub.execute_write_or_atomic(done_w);
      }}
    }}
    if (b_fire) {{
      uint8_t id = sub.b_q.front().id;
      sub.b_q.pop_front();
      if ((sub.active_atomic_mask >> id) & 1u) {{
        sub.atomic_b_done[id] = true;
        if (!sub.atomic_has_r[id] || sub.atomic_r_done[id]) sub.active_atomic_mask &= ~(1u << id);
      }} else {{
        sub.active_aw_mask &= ~(1u << id);
      }}
    }}
    if (r_fire) {{
      auto pr = sub.r_q.front();
      sub.r_q.pop_front();
      if (pr.last) {{
        if ((sub.active_atomic_mask >> pr.id) & 1u) {{
          sub.atomic_r_done[pr.id] = true;
          if (sub.atomic_b_done[pr.id]) sub.active_atomic_mask &= ~(1u << pr.id);
        }} else {{
          sub.active_ar_mask &= ~(1u << pr.id);
        }}
      }}
    }}
    for (auto& b : sub.b_q) if (b.delay > 0) b.delay--;
    for (auto& r : sub.r_q) if (r.delay > 0) r.delay--;

    dut.clock_clock = 1;
    dut.eval();
    cyc++;
  }}

  void bringup() {{
    for (int i = 0; i < 40; ++i) step();
    CHECK_OR_FAIL(peerReqCred >= 2 && peerDatCred >= 2, "CHI link did not grant REQ/DAT credits");
  }}

  void send_wr_data(uint16_t dbid, uint64_t addr, const uint8_t* bytes, int nbytes, uint8_t respErr = 0) {{
    DatFields d{{}};
    d.tgtId = 32; d.srcId = 16; d.txnId = dbid; d.homeNid = 16;
    d.opcode = 3; // NonCopyBackWrData
    d.respErr = respErr;
    d.dataId = ((addr >> 5) & 1u) ? 2 : 0;
    uint32_t beat_base = uint32_t(addr & ~31ULL);
    uint8_t buf[32]{{}};
    uint32_t be = 0;
    for (int i = 0; i < nbytes; ++i) {{
      uint32_t off = uint32_t((addr + i) - beat_base);
      CHECK_OR_FAIL(off < 32, "Write data crossed 32B beat");
      buf[off] = bytes[i];
      be |= (1u << off);
    }}
    d.be = be;
    for (int w = 0; w < 4; ++w) std::memcpy(&d.data[w], &buf[w * 8], 8);
    txDatQ.push_back(d);
  }}

  RspFields wait_rsp(int max_c = 120) {{
    for (int i = 0; i < max_c; ++i) {{
      step((i % 7) == 3);
      if (!rxRsps.empty()) {{ auto r = rxRsps.front(); rxRsps.pop_front(); return r; }}
    }}
    CHECK_OR_FAIL(false, "Timed out waiting for CHI RSP");
    return {{}};
  }}

  DatFields wait_dat(int max_c = 120) {{
    for (int i = 0; i < max_c; ++i) {{
      step((i % 7) == 5);
      if (!rxDats.empty()) {{ auto d = rxDats.front(); rxDats.pop_front(); return d; }}
    }}
    CHECK_OR_FAIL(false, "Timed out waiting for CHI DAT");
    return {{}};
  }}

  void wait_idle() {{
    for (int i = 0; i < 60; ++i) {{
      step();
      if (dut.idle && !dut.axi5_awakeup) return;
    }}
    CHECK_OR_FAIL(dut.idle && !dut.axi5_awakeup, "Bridge did not return to idle / deassert AWAKEUP");
  }}
}};

int main(int argc, char** argv) {{
  Verilated::commandArgs(argc, argv);
  bool neg_drop_rpoison = (argc >= 2 && std::atoi(argv[1]) != 0);
  SnfAxi5Harness h;
  h.sub.drop_rpoison_neg = neg_drop_rpoison;
  h.reset();
  h.bringup();

  // 1. All 8 AtomicStore opcodes (0x28..0x2F)
  for (int op = 0; op < 8; ++op) {{
    uint64_t addr = h.sub.ram_base + 0x100ULL + uint64_t(op) * 8ULL;
    uint64_t init = (op == 4 || op == 5) ? 0xfffffffffffffff0ULL : (0x1000ULL + op * 0x11ULL);
    uint64_t arg  = (op == 4 || op == 5) ? 0x0000000000000005ULL : 0x00000000000000ffULL;
    h.sub.write_le(addr, 8, init);
    ReqFields r{{}};
    r.tgtId = 32; r.srcId = 16; r.txnId = uint16_t(0x10 + op); r.returnNid = 16; r.returnTxnId = r.txnId;
    r.opcode = uint8_t(0x28 + op); r.size = 3; r.addr = addr; r.memAttr = 0x1;
    h.txReqQ.push_back(r);
    auto dbid = h.wait_rsp();
    CHECK_OR_FAIL(dbid.opcode == 0x06 && dbid.txnId == r.txnId, "AtomicStore DBIDResp mismatch");
    uint8_t argb[8]; std::memcpy(argb, &arg, 8);
    h.send_wr_data(dbid.dbid, addr, argb, 8);
    auto comp = h.wait_rsp();
    CHECK_OR_FAIL(comp.opcode == 0x04 && comp.txnId == r.txnId && comp.respErr == 0, "AtomicStore Comp mismatch");
    uint64_t got = h.sub.read_le(addr, 8);
    uint64_t exp = 0;
    switch (op) {{
      case 0: exp = init + arg; break;
      case 1: exp = init & ~arg; break;
      case 2: exp = init ^ arg; break;
      case 3: exp = init | arg; break;
      case 4: exp = (int64_t(init) > int64_t(arg)) ? init : arg; break;
      case 5: exp = (int64_t(init) < int64_t(arg)) ? init : arg; break;
      case 6: exp = (init > arg) ? init : arg; break;
      case 7: exp = (init < arg) ? init : arg; break;
    }}
    CHECK_OR_FAIL(got == exp, "AtomicStore result mismatch");
  }}
  h.wait_idle();

  // 2. All 8 AtomicLoad opcodes (0x30..0x37) across B-before-R, R-before-B, and same-cycle B+R
  for (int op = 0; op < 8; ++op) {{
    h.sub.atomic_resp_mode = op % 3;
    uint64_t addr = h.sub.ram_base + 0x200ULL + uint64_t(op) * 8ULL;
    uint64_t init = 0x0102030405060700ULL + op;
    uint64_t arg  = 0x0000000000000015ULL;
    h.sub.write_le(addr, 8, init);
    ReqFields r{{}};
    r.tgtId = 32; r.srcId = 16; r.txnId = uint16_t(0x20 + op); r.returnNid = 16; r.returnTxnId = r.txnId;
    r.opcode = uint8_t(0x30 + op); r.size = 3; r.addr = addr; r.memAttr = 0x1;
    h.txReqQ.push_back(r);
    auto dbid = h.wait_rsp();
    CHECK_OR_FAIL(dbid.opcode == 0x06, "AtomicLoad DBIDResp mismatch");
    uint8_t argb[8]; std::memcpy(argb, &arg, 8);
    h.send_wr_data(dbid.dbid, addr, argb, 8);
    auto dat = h.wait_dat();
    CHECK_OR_FAIL(dat.opcode == 4 && dat.txnId == r.txnId && dat.respErr == 0 && dat.resp == 0, "AtomicLoad CompData mismatch");
    int widx = int((addr >> 3) & 3u);
    CHECK_OR_FAIL(dat.data[widx] == init, "AtomicLoad old value mismatch");
  }}
  h.wait_idle();

  // 3. AtomicSwap (0x38) on 4-byte and 8-byte operands
  for (int sz = 2; sz <= 3; ++sz) {{
    int nb = 1 << sz;
    uint64_t addr = h.sub.ram_base + 0x300ULL + uint64_t(sz) * 8ULL;
    uint64_t init = (sz == 2) ? 0xdeadbeefULL : 0x1122334455667788ULL;
    uint64_t swpv = (sz == 2) ? 0xcafebabeULL : 0xaabbccddeeff0011ULL;
    h.sub.write_le(addr, nb, init);
    ReqFields r{{}};
    r.tgtId = 32; r.srcId = 16; r.txnId = uint16_t(0x30 + sz); r.returnNid = 16; r.returnTxnId = r.txnId;
    r.opcode = 0x38; r.size = uint8_t(sz); r.addr = addr; r.memAttr = 0x1;
    h.txReqQ.push_back(r);
    auto dbid = h.wait_rsp();
    uint8_t argb[8]; std::memcpy(argb, &swpv, 8);
    h.send_wr_data(dbid.dbid, addr, argb, nb);
    auto dat = h.wait_dat();
    CHECK_OR_FAIL(dat.opcode == 4 && dat.respErr == 0, "AtomicSwap CompData mismatch");
    uint64_t word = dat.data[(addr >> 3) & 3u];
    uint64_t old_extracted = (word >> ((addr & 7u) * 8u)) & ((nb == 8) ? ~0ULL : ((1ULL << (nb * 8)) - 1ULL));
    CHECK_OR_FAIL(old_extracted == init && h.sub.read_le(addr, nb) == swpv, "AtomicSwap value mismatch");
  }}
  h.wait_idle();

  // 4. AtomicCompare (0x39): INCR & WRAP across 2B..32B, match & mismatch, early-R before WLAST
  for (int sz = 1; sz <= 5; ++sz) {{
    int total = 1 << sz;
    int half = total / 2;
    for (int upper = 0; upper <= 1; ++upper) {{
      for (int do_match = 0; do_match <= 1; ++do_match) {{
        h.sub.atomic_resp_mode = (upper == 1 && sz >= 4) ? 3 : ((sz + upper) % 3);
        uint64_t base = h.sub.ram_base + 0x400ULL + uint64_t((sz * 4 + upper * 2 + do_match) * 64);
        uint64_t addr = base + (upper ? uint64_t(half) : 0ULL);
        uint8_t init_b[16]{{}}, cmp_b[16]{{}}, swp_b[16]{{}};
        for (int i = 0; i < half; ++i) {{
          init_b[i] = uint8_t(0x20 + sz * 7 + i);
          cmp_b[i]  = do_match ? init_b[i] : uint8_t(init_b[i] ^ 0x55);
          swp_b[i]  = uint8_t(0x90 + sz * 5 + i);
          h.sub.mem[addr - h.sub.ram_base + i] = init_b[i];
        }}
        uint8_t block_b[32]{{}};
        if (!upper) {{
          std::memcpy(&block_b[0], cmp_b, half);
          std::memcpy(&block_b[half], swp_b, half);
        }} else {{
          std::memcpy(&block_b[0], swp_b, half);
          std::memcpy(&block_b[half], cmp_b, half);
        }}
        ReqFields r{{}};
        r.tgtId = 32; r.srcId = 16; r.txnId = uint16_t(0x100 + sz * 8 + upper * 4 + do_match);
        r.returnNid = 16; r.returnTxnId = r.txnId;
        r.opcode = 0x39; r.size = uint8_t(sz); r.addr = addr; r.memAttr = 0x1;
        h.txReqQ.push_back(r);
        auto dbid = h.wait_rsp();
        CHECK_OR_FAIL(dbid.opcode == 0x06, "AtomicCompare DBIDResp mismatch");
        h.send_wr_data(dbid.dbid, base, block_b, total);
        auto dat = h.wait_dat();
        CHECK_OR_FAIL(dat.opcode == 4 && dat.txnId == r.txnId && dat.respErr == 0, "AtomicCompare CompData mismatch");
        uint8_t dat_bytes[32];
        for (int w = 0; w < 4; ++w) std::memcpy(&dat_bytes[w * 8], &dat.data[w], 8);
        uint32_t off = uint32_t(addr & 31u);
        for (int i = 0; i < half; ++i) CHECK_OR_FAIL(dat_bytes[off + i] == init_b[i], "AtomicCompare old data mismatch");
        for (int i = 0; i < half; ++i) {{
          uint8_t exp_m = do_match ? swp_b[i] : init_b[i];
          CHECK_OR_FAIL(h.sub.mem[addr - h.sub.ram_base + i] == exp_m, "AtomicCompare mem update mismatch");
        }}
      }}
    }}
  }}
  h.wait_idle();

  // 5. Concurrent non-atomic ReadNoSnp + WriteNoSnpPtl + AtomicLoad (ID uniqueness stress)
  {{
    uint64_t a0 = h.sub.ram_base + 0x2000ULL;
    uint64_t a1 = h.sub.ram_base + 0x2040ULL;
    uint64_t a2 = h.sub.ram_base + 0x2080ULL;
    h.sub.write_le(a0, 8, 0xaaaa111122223333ULL);
    h.sub.write_le(a2, 8, 0x0000000000001000ULL);
    ReqFields r0{{}}; r0.tgtId=32; r0.srcId=16; r0.txnId=0x200; r0.returnNid=16; r0.returnTxnId=0x200; r0.opcode=0x04; r0.size=3; r0.addr=a0; r0.memAttr=0x1;
    ReqFields r1{{}}; r1.tgtId=32; r1.srcId=16; r1.txnId=0x201; r1.returnNid=16; r1.returnTxnId=0x201; r1.opcode=0x1c; r1.size=3; r1.addr=a1; r1.memAttr=0x1;
    ReqFields r2{{}}; r2.tgtId=32; r2.srcId=16; r2.txnId=0x202; r2.returnNid=16; r2.returnTxnId=0x202; r2.opcode=0x30; r2.size=3; r2.addr=a2; r2.memAttr=0x1;
    h.txReqQ.push_back(r0); h.txReqQ.push_back(r1); h.txReqQ.push_back(r2);
    int got_comp = 0, got_dat = 0;
    uint64_t wv = 0x5555666677778888ULL, av = 0x42ULL;
    for (int i = 0; i < 200 && (got_comp < 1 || got_dat < 2); ++i) {{
      h.step();
      while (!h.rxRsps.empty()) {{
        auto rsp = h.rxRsps.front(); h.rxRsps.pop_front();
        if (rsp.opcode == 0x06) {{
          if (rsp.txnId == 0x201) {{ uint8_t b[8]; std::memcpy(b, &wv, 8); h.send_wr_data(rsp.dbid, a1, b, 8); }}
          if (rsp.txnId == 0x202) {{ uint8_t b[8]; std::memcpy(b, &av, 8); h.send_wr_data(rsp.dbid, a2, b, 8); }}
        }} else if (rsp.opcode == 0x04) {{
          got_comp++;
        }}
      }}
      while (!h.rxDats.empty()) {{ h.rxDats.pop_front(); got_dat++; }}
    }}
    CHECK_OR_FAIL(got_comp == 1 && got_dat == 2, "Concurrent ID uniqueness txn count mismatch");
    CHECK_OR_FAIL(h.sub.read_le(a1, 8) == wv && h.sub.read_le(a2, 8) == 0x1042ULL, "Concurrent memory result mismatch");
  }}
  h.wait_idle();

  // 6. WPOISON (from CHI ErrDERR) & RPOISON -> CHI CompData.RespErr = ErrDERR (2)
  {{
    uint64_t addr = h.sub.ram_base + 0x3000ULL;
    uint64_t val = 0xdead0000beef0000ULL;
    ReqFields rw{{}}; rw.tgtId=32; rw.srcId=16; rw.txnId=0x300; rw.returnNid=16; rw.returnTxnId=0x300;
    rw.opcode=0x1c; rw.size=3; rw.addr=addr; rw.memAttr=0x1;
    h.txReqQ.push_back(rw);
    auto dbid = h.wait_rsp();
    uint8_t vb[8]; std::memcpy(vb, &val, 8);
    h.send_wr_data(dbid.dbid, addr, vb, 8, /*respErr=ErrDERR*/ 2);
    auto comp = h.wait_rsp();
    CHECK_OR_FAIL(comp.opcode == 0x04, "WPOISON Comp mismatch");
    CHECK_OR_FAIL(h.sub.total_wpoison_nonzero >= 1, "Expected nonzero WPOISON on AXI5 W channel");

    h.sub.force_rpoison = true;
    ReqFields rr{{}}; rr.tgtId=32; rr.srcId=16; rr.txnId=0x301; rr.returnNid=16; rr.returnTxnId=0x301;
    rr.opcode=0x04; rr.size=3; rr.addr=addr; rr.memAttr=0x1;
    h.txReqQ.push_back(rr);
    auto rdat = h.wait_dat();
    CHECK_OR_FAIL(rdat.opcode == 4 && rdat.respErr == 2, "RPOISON must map to CHI ErrDERR");

    ReqFields ra{{}}; ra.tgtId=32; ra.srcId=16; ra.txnId=0x302; ra.returnNid=16; ra.returnTxnId=0x302;
    ra.opcode=0x30; ra.size=3; ra.addr=addr; ra.memAttr=0x1;
    h.txReqQ.push_back(ra);
    auto adbid = h.wait_rsp();
    h.send_wr_data(adbid.dbid, addr, vb, 8);
    auto adat = h.wait_dat();
    CHECK_OR_FAIL(adat.opcode == 4 && adat.respErr == 2, "Atomic RPOISON must map to CHI ErrDERR");
    h.sub.force_rpoison = false;

    // 7. Same-cycle R(SLVERR) + B(OKAY) -> ErrNDERR (3), and NDERR takes priority over DERR
    h.sub.atomic_resp_mode = 2;
    h.sub.force_rresp_slverr = true;
    h.sub.force_rpoison = false;
    ReqFields re{{}}; re.tgtId=32; re.srcId=16; re.txnId=0x303; re.returnNid=16; re.returnTxnId=0x303;
    re.opcode=0x30; re.size=3; re.addr=addr; re.memAttr=0x3; // Device+EWA -> AWCACHE clamps to 0
    h.txReqQ.push_back(re);
    auto edbid = h.wait_rsp();
    h.send_wr_data(edbid.dbid, addr, vb, 8);
    auto edat = h.wait_dat();
    CHECK_OR_FAIL(edat.opcode == 4 && edat.respErr == 3, "Same-cycle R(SLVERR)+B(OKAY) must report ErrNDERR");

    h.sub.force_rpoison = true;
    ReqFields rep{{}}; rep.tgtId=32; rep.srcId=16; rep.txnId=0x304; rep.returnNid=16; rep.returnTxnId=0x304;
    rep.opcode=0x30; rep.size=3; rep.addr=addr; rep.memAttr=0x1;
    h.txReqQ.push_back(rep);
    auto epdbid = h.wait_rsp();
    h.send_wr_data(epdbid.dbid, addr, vb, 8);
    auto epdat = h.wait_dat();
    CHECK_OR_FAIL(epdat.opcode == 4 && epdat.respErr == 3, "ErrNDERR must take priority over ErrDERR");
    h.sub.force_rresp_slverr = false;
    h.sub.force_rpoison = false;
  }}
  h.wait_idle();

  CHECK_OR_FAIL(h.sawAwakeupRise && h.sawAwakeupFall, "Expected AWAKEUP rise and fall");
  std::printf("{{\\"case\\":\\"snf_axi5_{axi_data_bits}b\\",\\"axi_data_bits\\":{axi_data_bits},\\"atomics\\":%llu,\\"wpoison_nonzero\\":%llu,\\"cycles\\":%llu,\\"awakeup_rise_fall\\":true,\\"pass\\":true}}\\n",
              (unsigned long long)h.sub.total_atomics,
              (unsigned long long)h.sub.total_wpoison_nonzero,
              (unsigned long long)h.cyc);
  return 0;
}}
"""
    )


def run_snf_axi5_bridge_case(work_dir: Path, axi_data_bits: int, jobs: int) -> dict[str, Any]:
    t_all = time.monotonic()
    tag = f"snf_axi5_{axi_data_bits}b"
    cfg = {
        "chi": {
            "nodeIdBits": 7,
            "txnIdBits": 12,
            "addrBits": 48,
            "dataBits": 256,
            "lCreditDepth": 4,
            "pipelineStages": 1,
            "enableDct": True,
            "enableDmt": True,
            "reqRsvdcBits": 0,
            "enableSysco": False,
            "enableFormalLayers": False,
        },
        "axiAddressBits": 48,
        "axiDataBits": axi_data_bits,
        "axiIdBits": 4,
        "axiRegionBits": 4,
        "slots": 4,
        "nodeId": 32,
        "enableEarlyWriteAck": False,
        "enableAxi5": True,
        "enableAxi5Atomic": True,
        "enableAxi5Wakeup": True,
        "enableAxi5Poison": True,
        "directResponder": False,
        "enableFormalLayers": False,
    }
    rtl_dir, t_gen = _build_rtl_unit("DitDahA3ChiSnfAxiBridge", cfg, work_dir / f"rtl_{tag}")
    sv_files = [rtl_dir / n.strip() for n in (rtl_dir / "filelist.f").read_text(encoding="utf-8").splitlines() if n.strip()]
    t_lint = _verilator_lint(sv_files, "DitDahA3ChiSnfAxiBridge", cwd=rtl_dir)
    exe, t_compile = _compile_verilator(
        sv_files, "DitDahA3ChiSnfAxiBridge", _snf_axi5_sim_cpp(axi_data_bits), work_dir / f"sim_{tag}", jobs=jobs
    )
    t_sim0 = time.monotonic()
    proc = subprocess.run([str(exe), "0"], capture_output=True, text=True)
    t_sim = round(time.monotonic() - t_sim0, 3)
    if proc.returncode != 0:
        raise RuntimeError(f"{tag} FAILED:\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}")
    rec = json.loads(proc.stdout.strip().splitlines()[-1])

    # Negative control: dropping RPOISON must fail the RPOISON->ErrDERR check
    neg = subprocess.run([str(exe), "1"], capture_output=True, text=True)
    if neg.returncode == 0:
        raise RuntimeError(f"{tag} negative control (dropped RPOISON) unexpectedly PASSED")

    print(
        f"PASS {tag:16s} atomics={rec['atomics']:3d} wpoison={rec['wpoison_nonzero']:2d} "
        f"cycles={rec['cycles']:5d} neg=CAUGHT (gen={t_gen:.2f}s lint={t_lint:.2f}s bld={t_compile:.2f}s sim={t_sim:.2f}s)"
    )
    rec.update(
        {
            "rtl_gen_s": t_gen,
            "lint_s": t_lint,
            "compile_s": t_compile,
            "sim_s": t_sim,
            "total_s": round(time.monotonic() - t_all, 3),
            "negative_control": "CAUGHT",
        }
    )
    return rec


# -----------------------------------------------------------------------------
# 3. External CHI-E 3-Mode Fabrics (ExposeRnf, ExposeCoherentPeer, ExposeSnf)
#    across Crossbar & Ring Topologies
# -----------------------------------------------------------------------------


def _decl(direction: str, width: int, name: str) -> str:
    return f"  {direction} [{width - 1}:0] {name}" if width > 1 else f"  {direction} {name}"


def _wire_decl(width: int, name: str) -> str:
    return f"  wire [{width - 1}:0] {name};" if width > 1 else f"  wire {name};"


def _elaborate_ext_boundary_fabric(
    cache_dir: Path,
    *,
    mode: str,
    topology: str,
) -> tuple[str, list[Path], float]:
    """Assemble unmodified DitDah-A3 external CHI-E boundary units into a verifiable fabric.

    mode == 'ExposeRnf':
      DitDahA3ChiExtSyntheke(Rnf, nodeId=0) <-> DitDahA3ChiIcn(topo) <-> DitDahA3ChiHnf <-> DitDahA3ChiSnfAxi5Port
      + DitDahA3ChiRnf_n1(nodeId=1) <-> DitDahA3ChiIcn(topo)
    mode == 'ExposeCoherentPeer':
      DitDahA3ChiRnf_n0(nodeId=0) <-> DitDahA3ChiExtSyntheke(Peer) <-> DitDahA3ChiIcn(topo) <-> DitDahA3ChiHnf <-> DitDahA3ChiSnfAxi5Port
      + DitDahA3ChiRnf_n1(nodeId=1) <-> DitDahA3ChiIcn(topo)
    """
    t0 = time.monotonic()
    top_name = f"ExtChiFabric_{mode}_{topology}"
    unit_root = cache_dir / "units"
    unit_root.mkdir(parents=True, exist_ok=True)

    chi_cfg = {
        "nodeIdBits": 7,
        "txnIdBits": 12,
        "addrBits": 48,
        "dataBits": 256,
        "lCreditDepth": 6,
        "pipelineStages": 1,
        "enableDct": True,
        "enableDmt": True,
        "reqRsvdcBits": 0,
        "enableSysco": False,
        "enableFormalLayers": False,
    }

    def ensure_unit(key: str, generator: str, base_circuit: str, param: dict[str, Any]) -> tuple[str, Path]:
        u_dir = unit_root / key
        sv_dir = u_dir / "sv"
        if not (sv_dir / f"{base_circuit}.sv").is_file():
            sv_dir = elaborate_zaozi_module(
                generator=generator,
                base_circuit=base_circuit,
                param_dict=param,
                out_dir=u_dir,
                formal_layers=False,
            )
        return base_circuit, sv_dir

    unit_dirs: dict[str, tuple[str, Path]] = {}
    if mode == "ExposeRnf":
        unit_dirs["rnf0"] = ensure_unit(
            "ext_rnf0",
            "DitDahA3ChiExtSyntheke",
            "DitDahA3ChiExtSyntheke",
            {
                "chi": chi_cfg,
                "mode": "Rnf",
                "nodeId": 0,
                "homeNodeId": 16,
                "mshrCount": 4,
                "linkPhysicalAddressBits": 56,
                "linkTxnIdBits": 6,
                "linkNodeIdBits": 4,
                "enableFormalLayers": False,
            },
        )
    elif mode == "ExposeCoherentPeer":
        unit_dirs["rnf0"] = ensure_unit(
            "rnf0",
            "DitDahA3ChiRnf",
            "DitDahA3ChiRnf_n0",
            {
                "chi": chi_cfg,
                "mshrCount": 4,
                "nodeId": 0,
                "defaultHomeNodeId": 16,
                "linkPhysicalAddressBits": 56,
                "linkTxnIdBits": 6,
                "linkNodeIdBits": 4,
                "enableFormalLayers": False,
                "moduleNameOverride": "DitDahA3ChiRnf_n0",
            },
        )
        unit_dirs["peer0"] = ensure_unit(
            "ext_peer0",
            "DitDahA3ChiExtSyntheke",
            "DitDahA3ChiExtSyntheke",
            {
                "chi": chi_cfg,
                "mode": "Peer",
                "nodeId": 1,
                "homeNodeId": 16,
                "mshrCount": 4,
                "linkPhysicalAddressBits": 56,
                "linkTxnIdBits": 6,
                "linkNodeIdBits": 4,
                "enableFormalLayers": False,
            },
        )
    else:
        raise ValueError(f"Unsupported external CHI fabric mode: {mode}")

    unit_dirs["rnf1"] = ensure_unit(
        "rnf1",
        "DitDahA3ChiRnf",
        "DitDahA3ChiRnf_n1",
        {
            "chi": chi_cfg,
            "mshrCount": 4,
            "nodeId": 1,
            "defaultHomeNodeId": 16,
            "linkPhysicalAddressBits": 56,
            "linkTxnIdBits": 6,
            "linkNodeIdBits": 4,
            "enableFormalLayers": False,
            "moduleNameOverride": "DitDahA3ChiRnf_n1",
        },
    )
    unit_dirs["icn"] = ensure_unit(
        f"icn_{topology.lower()}",
        "DitDahA3ChiIcn",
        "DitDahA3ChiIcn",
        {
            "chi": chi_cfg,
            "topology": topology,
            "rnfNodeIds": [0, 1],
            "rniNodeIds": [],
            "hnfNodeIds": [16],
            "snfNodeIds": [32],
            "samRanges": [{"name": "dram0", "base": "0x0", "size": "0x10000000"}],
            "samHnfIndex": [0],
            "enableFormalLayers": False,
            "exportIdle": True,
        },
    )
    unit_dirs["hnf0"] = ensure_unit(
        "hnf0",
        "DitDahA3ChiHnf",
        "DitDahA3ChiHnf",
        {
            "chi": chi_cfg,
            "hnfNodeId": 16,
            "snfNodeId": 32,
            "rnfNodeIds": [0, 1],
            "rniNodeIds": [],
            "pocEntries": 4,
            "dirEntries": 16,
            "dirWays": 2,
            "l3CacheBytes": 0,
            "enableEcc": False,
            "enableFormalLayers": False,
            "exportIdle": True,
        },
    )
    unit_dirs["snf0"] = ensure_unit(
        "snf_axi5_port",
        "DitDahA3ChiSnfAxi5Port",
        "DitDahA3ChiSnfAxi5Port",
        {
            "chi": chi_cfg,
            "axiAddressBits": 48,
            "axiDataBits": 128,
            "axiIdBits": 4,
            "axiRegionBits": 4,
            "slots": 4,
            "nodeId": 32,
            "enableEarlyWriteAck": False,
            "enableAxi5": True,
            "enableAxi5Atomic": True,
            "enableAxi5Wakeup": True,
            "enableAxi5Poison": True,
            "directResponder": False,
            "enableFormalLayers": False,
        },
    )

    unit_ports = {
        key: parse_sv_module_ports(sv_dir / f"{mod_name}.sv", mod_name)
        for key, (mod_name, sv_dir) in unit_dirs.items()
    }

    top_ports: list[str] = ["  input clock", "  input reset"]
    wires: list[str] = []
    wire_set: set[str] = set()

    def ensure_wire(name: str, width: int) -> None:
        if name not in wire_set:
            wire_set.add(name)
            wires.append(_wire_decl(width, name))

    def map_port(inst: str, pname: str, direction: str, width: int) -> str:
        if pname == "clock_clock":
            return "clock"
        if pname == "reset_reset":
            return "reset"
        if mode == "ExposeRnf":
            if inst == "rnf0" and pname.startswith("extChiRnf_"):
                w = f"w_rnf0_icn_{pname[10:]}"
                ensure_wire(w, width)
                return w
            if inst == "icn" and pname.startswith("rnf0_"):
                w = f"w_rnf0_icn_{pname[5:]}"
                ensure_wire(w, width)
                return w
        else:
            if inst == "rnf0" and pname.startswith("chi_"):
                w = f"w_rnf0_peer_{pname[4:]}"
                ensure_wire(w, width)
                return w
            if inst == "peer0" and pname.startswith("peerChiIn_"):
                w = f"w_rnf0_peer_{pname[10:]}"
                ensure_wire(w, width)
                return w
            if inst == "peer0" and pname.startswith("peerChiOut_"):
                w = f"w_peer_icn_{pname[11:]}"
                ensure_wire(w, width)
                return w
            if inst == "icn" and pname.startswith("rnf0_"):
                w = f"w_peer_icn_{pname[5:]}"
                ensure_wire(w, width)
                return w
        if inst == "rnf1" and pname.startswith("chi_"):
            w = f"w_rnf1_icn_{pname[4:]}"
            ensure_wire(w, width)
            return w
        if inst == "icn" and pname.startswith("rnf1_"):
            w = f"w_rnf1_icn_{pname[5:]}"
            ensure_wire(w, width)
            return w
        if inst == "hnf0" and pname.startswith("icn_"):
            w = f"w_hnf0_icn_{pname[4:]}"
            ensure_wire(w, width)
            return w
        if inst == "icn" and pname.startswith("hnf0_"):
            w = f"w_hnf0_icn_{pname[5:]}"
            ensure_wire(w, width)
            return w
        if inst == "hnf0" and pname == "snpTgt_nodeId":
            ensure_wire("w_hnf0_snpTgt", width)
            return "w_hnf0_snpTgt"
        if inst == "icn" and pname == "hnfSnpTgt0_nodeId":
            ensure_wire("w_hnf0_snpTgt", width)
            return "w_hnf0_snpTgt"
        if inst == "hnf0" and pname.startswith("mem_"):
            w = f"w_hnf0_mem_{pname[4:]}"
            ensure_wire(w, width)
            return w
        if inst == "icn" and pname.startswith("hnfMem0_"):
            w = f"w_hnf0_mem_{pname[8:]}"
            ensure_wire(w, width)
            return w
        if inst == "snf0" and pname.startswith("chi_"):
            w = f"w_snf0_chi_{pname[4:]}"
            ensure_wire(w, width)
            return w
        if inst == "icn" and pname.startswith("snf0_"):
            w = f"w_snf0_chi_{pname[5:]}"
            ensure_wire(w, width)
            return w

        if inst in ("rnf0", "rnf1") and (pname.startswith("cluster_") or pname in ("linkEnable", "idle")):
            ext = f"{inst}_{pname}"
            top_ports.append(_decl(direction, width, ext))
            return ext
        if inst == "peer0" and pname == "linkEnable":
            return "rnf0_linkEnable"
        if inst == "snf0" and (pname.startswith("axi5_") or pname == "status_tick"):
            ext = f"snf0_{pname}"
            top_ports.append(_decl(direction, width, ext))
            return ext
        if inst in ("icn", "hnf0") and pname == "idle":
            ext = f"{inst}_{pname}"
            top_ports.append(_decl(direction, width, ext))
            return ext
        if direction == "output":
            return ""
        return f"{width}'d0"

    inst_blocks: list[str] = []
    for key, (mod_name, _sv_dir) in unit_dirs.items():
        conns = [f"    .{pname}({map_port(key, pname, direction, width)})" for direction, width, pname in unit_ports[key]]
        inst_blocks.append(f"  {mod_name} u_{key} (\n" + ",\n".join(conns) + "\n  );")

    snp_wire0 = "w_rnf0_icn_rxSnp_flitV" if mode == "ExposeRnf" else "w_peer_icn_rxSnp_flitV"
    top_ports.append("  output rnf0_mon_rxSnp_flitV")
    top_ports.append("  output rnf1_mon_rxSnp_flitV")
    mon_assigns = [
        f"  assign rnf0_mon_rxSnp_flitV = {snp_wire0};",
        "  assign rnf1_mon_rxSnp_flitV = w_rnf1_icn_rxSnp_flitV;",
    ]

    fab_dir = cache_dir / f"fabric_{mode.lower()}_{topology.lower()}"
    fab_dir.mkdir(parents=True, exist_ok=True)
    top_sv = fab_dir / f"{top_name}.sv"
    top_sv.write_text(
        "\n".join(
            [
                "// SPDX-" + "FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>",
                "// SPDX-" + "License-Identifier: MIT",
                f"module {top_name} (",
                ",\n".join(top_ports),
                ");",
                "",
                *wires,
                "",
                *mon_assigns,
                "",
                *inst_blocks,
                "endmodule",
                "",
            ]
        ),
        encoding="utf-8",
    )

    seen: set[str] = set()
    sv_files: list[Path] = []
    for _key, (_mod_name, sv_dir) in unit_dirs.items():
        for name in (sv_dir / "filelist.f").read_text(encoding="utf-8").splitlines():
            name = name.strip()
            if not name or name in seen:
                continue
            seen.add(name)
            sv_files.append(sv_dir / name)
    sv_files.append(top_sv)
    return top_name, sv_files, round(time.monotonic() - t0, 3)


def _ext_fabric_sim_cpp(top_name: str, mode: str, topology: str) -> str:
    return f"""// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
#include <array>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <deque>
#include <vector>
#include "V{top_name}.h"
#include "verilated.h"

#define CHECK_OR_FAIL(cond, msg) \\
  do {{ \\
    if (!(cond)) {{ \\
      std::fprintf(stderr, "CHECK_FAIL (%s:%d): %s\\n", __FILE__, __LINE__, msg); \\
      std::exit(1); \\
    }} \\
  }} while (0)

static void fill_256(VlWide<8>& dst, uint64_t v) {{
  for (int i = 0; i < 8; ++i) dst[i] = (i & 1) ? uint32_t(v >> 32) : uint32_t(v & 0xffffffffULL);
}}
static uint64_t read_256(const VlWide<8>& src) {{
  return uint64_t(src[0]) | (uint64_t(src[1]) << 32);
}}

struct AxiRd {{ uint64_t addr; uint8_t id; uint8_t len; uint8_t beat; int delay; }};
struct AxiWr {{ uint64_t addr; uint8_t id; uint8_t len; uint8_t beat; }};

struct ExtFabricSim {{
  V{top_name} dut;
  std::vector<uint8_t> ram;
  std::deque<AxiRd> rd_q;
  std::deque<AxiWr> wr_q;
  std::deque<uint8_t> b_q;
  bool prev_awkp = false, saw_awkp_rise = false, saw_awkp_fall = false;
  bool prev_ar_stall = false, prev_aw_stall = false, prev_w_stall = false;
  uint64_t cycles = 0, snoops = 0;
  uint64_t poison_addr = 0x2000ULL;
  bool corrupt_snoop_neg = false;

  // RNF0 local dirty line + snoop FSM
  bool rnf0_has_line = false;
  uint64_t rnf0_line_addr = 0;
  uint64_t rnf0_line_val = 0;
  bool snp0_active = false;
  bool snp0_hit = false;
  bool snp0_inv = false;
  bool snp0_rts = false;
  int snp0_beat = 0;
  bool snp0_dat_done = false;
  bool snp0_rsp_done = false;

  ExtFabricSim() : ram(65536, 0) {{}}

  uint64_t rd64(uint64_t addr) const {{
    uint64_t v = 0;
    std::memcpy(&v, &ram[addr], 8);
    return v;
  }}
  void wr64(uint64_t addr, uint64_t v) {{
    std::memcpy(&ram[addr], &v, 8);
  }}

  void clear_rnf_inputs() {{
    dut.rnf0_cluster_req_valid = 0;
    dut.rnf0_cluster_rspOut_valid = 0;
    dut.rnf0_cluster_datOut_valid = 0;
    dut.rnf0_cluster_snp_ready = 1;
    dut.rnf0_cluster_rspIn_ready = 1;
    dut.rnf0_cluster_datIn_ready = 1;
    dut.rnf1_cluster_req_valid = 0;
    dut.rnf1_cluster_rspOut_valid = 0;
    dut.rnf1_cluster_datOut_valid = 0;
    dut.rnf1_cluster_snp_ready = 1;
    dut.rnf1_cluster_rspIn_ready = 1;
    dut.rnf1_cluster_datIn_ready = 1;
  }}

  void reset() {{
    dut.reset = 1;
    dut.rnf0_linkEnable = 1;
    dut.rnf1_linkEnable = 1;
    clear_rnf_inputs();
    dut.snf0_axi5_ar_ready = 1;
    dut.snf0_axi5_aw_ready = 1;
    dut.snf0_axi5_w_ready = 1;
    dut.snf0_axi5_r_valid = 0;
    dut.snf0_axi5_b_valid = 0;
    dut.snf0_axi5_r_bits_poison = 0;
    for (int i = 0; i < 8; ++i) {{ dut.clock = 0; dut.eval(); dut.clock = 1; dut.eval(); }}
    dut.reset = 0;
    prev_awkp = false;
  }}

  void drive_rnf0_snoop() {{
    dut.rnf0_cluster_snp_ready = snp0_active ? 0 : 1;
    bool send_dat = snp0_active && snp0_hit && !snp0_dat_done;
    bool send_rsp = snp0_active && (!snp0_hit || snp0_dat_done) && !snp0_rsp_done;
    dut.rnf0_cluster_datOut_valid = send_dat ? 1 : 0;
    if (send_dat) {{
      dut.rnf0_cluster_datOut_bits_opcode = snp0_rts ? 4 : 1; // CompDataFwd or SnpRespData
      dut.rnf0_cluster_datOut_bits_txnId = 0;
      dut.rnf0_cluster_datOut_bits_srcId = 0;
      dut.rnf0_cluster_datOut_bits_dstId = 4;
      dut.rnf0_cluster_datOut_bits_beat = snp0_beat;
      dut.rnf0_cluster_datOut_bits_last = (snp0_beat == 1) ? 1 : 0;
      dut.rnf0_cluster_datOut_bits_dirty = 1;
      dut.rnf0_cluster_datOut_bits_mask = 0xffffffffu;
      uint64_t payload = corrupt_snoop_neg ? (rnf0_line_val ^ 0xffULL) : rnf0_line_val;
      fill_256(dut.rnf0_cluster_datOut_bits_data, payload);
    }}
    dut.rnf0_cluster_rspOut_valid = send_rsp ? 1 : 0;
    if (send_rsp) {{
      dut.rnf0_cluster_rspOut_bits_opcode = snp0_hit ? 5 : 3; // SnpRespDirtyFwd or SnpRespI
      dut.rnf0_cluster_rspOut_bits_txnId = 0;
      dut.rnf0_cluster_rspOut_bits_srcId = 0;
      dut.rnf0_cluster_rspOut_bits_dstId = 4;
      dut.rnf0_cluster_rspOut_bits_dirty = snp0_hit ? 1 : 0;
      dut.rnf0_cluster_rspOut_bits_exclusiveOk = 0;
    }}
  }}

  void step() {{
    drive_rnf0_snoop();

    dut.snf0_axi5_ar_ready = (rd_q.size() < 4) ? 1 : 0;
    dut.snf0_axi5_aw_ready = (wr_q.size() < 4) ? 1 : 0;
    dut.snf0_axi5_w_ready  = (!wr_q.empty()) ? 1 : 0;

    dut.snf0_axi5_r_valid = 0;
    if (!rd_q.empty() && rd_q.front().delay <= 0) {{
      auto& t = rd_q.front();
      dut.snf0_axi5_r_valid = 1;
      dut.snf0_axi5_r_bits_id = t.id;
      dut.snf0_axi5_r_bits_resp = 0;
      dut.snf0_axi5_r_bits_last = (t.beat == t.len) ? 1 : 0;
      dut.snf0_axi5_r_bits_poison = ((t.addr & ~63ULL) == poison_addr) ? 3 : 0;
      uint64_t ba = (t.addr & ~15ULL) + uint64_t(t.beat) * 16ULL;
      for (int w = 0; w < 4; ++w) {{
        uint32_t v = 0;
        if (ba + w * 4 + 4 <= ram.size()) std::memcpy(&v, &ram[ba + w * 4], 4);
        dut.snf0_axi5_r_bits_data[w] = v;
      }}
    }}
    dut.snf0_axi5_b_valid = 0;
    if (!b_q.empty()) {{
      dut.snf0_axi5_b_valid = 1;
      dut.snf0_axi5_b_bits_id = b_q.front();
      dut.snf0_axi5_b_bits_resp = 0;
    }}

    dut.clock = 0;
    dut.eval();

    bool awkp = dut.snf0_axi5_awakeup != 0;
    if (!prev_awkp && awkp) saw_awkp_rise = true;
    if (saw_awkp_rise && prev_awkp && !awkp) saw_awkp_fall = true;
    if (dut.snf0_axi5_ar_valid || dut.snf0_axi5_aw_valid || dut.snf0_axi5_w_valid) {{
      CHECK_OR_FAIL(awkp && prev_awkp, "ExposeSnf AXI5 AWAKEUP must lead VALID by >=1 cycle");
    }}
    if (prev_ar_stall || prev_aw_stall || prev_w_stall) {{
      CHECK_OR_FAIL(awkp, "ExposeSnf AXI5 AWAKEUP dropped during stall");
    }}
    prev_ar_stall = dut.snf0_axi5_ar_valid && !dut.snf0_axi5_ar_ready;
    prev_aw_stall = dut.snf0_axi5_aw_valid && !dut.snf0_axi5_aw_ready;
    prev_w_stall  = dut.snf0_axi5_w_valid  && !dut.snf0_axi5_w_ready;
    prev_awkp = awkp;

    if (dut.rnf0_mon_rxSnp_flitV || dut.rnf1_mon_rxSnp_flitV) snoops++;

    // Sample RNF0 snoop handshakes
    bool snp0_fire = dut.rnf0_cluster_snp_valid && dut.rnf0_cluster_snp_ready;
    uint64_t snp0_addr = dut.rnf0_cluster_snp_bits_addr;
    bool snp0_in_inv = dut.rnf0_cluster_snp_bits_invalidate != 0;
    bool snp0_in_rts = dut.rnf0_cluster_snp_bits_retToSrc != 0;
    bool dat0_fire = dut.rnf0_cluster_datOut_valid && dut.rnf0_cluster_datOut_ready;
    bool dat0_last = dut.rnf0_cluster_datOut_bits_last != 0;
    bool rsp0_fire = dut.rnf0_cluster_rspOut_valid && dut.rnf0_cluster_rspOut_ready;

    // Sample AXI5 handshakes
    bool ar_fire = dut.snf0_axi5_ar_valid && dut.snf0_axi5_ar_ready;
    bool r_fire  = dut.snf0_axi5_r_valid  && dut.snf0_axi5_r_ready;
    bool aw_fire = dut.snf0_axi5_aw_valid && dut.snf0_axi5_aw_ready;
    bool w_fire  = dut.snf0_axi5_w_valid  && dut.snf0_axi5_w_ready;
    bool b_fire  = dut.snf0_axi5_b_valid  && dut.snf0_axi5_b_ready;
    uint64_t ar_addr = dut.snf0_axi5_ar_bits_addr;
    uint8_t ar_id = dut.snf0_axi5_ar_bits_id, ar_len = dut.snf0_axi5_ar_bits_len;
    uint64_t aw_addr = dut.snf0_axi5_aw_bits_addr;
    uint8_t aw_id = dut.snf0_axi5_aw_bits_id, aw_len = dut.snf0_axi5_aw_bits_len;
    uint32_t wdata[4];
    for (int i = 0; i < 4; ++i) wdata[i] = dut.snf0_axi5_w_bits_data[i];
    uint16_t wstrb = dut.snf0_axi5_w_bits_strb;
    bool wlast = dut.snf0_axi5_w_bits_last != 0;

    dut.clock = 1;
    dut.eval();
    cycles++;

    if (snp0_fire) {{
      snp0_active = true;
      snp0_hit = rnf0_has_line && ((snp0_addr & ~63ULL) == rnf0_line_addr);
      snp0_inv = snp0_in_inv;
      snp0_rts = snp0_in_rts;
      snp0_beat = 0;
      snp0_dat_done = false;
      snp0_rsp_done = false;
    }}
    if (dat0_fire && snp0_active) {{
      if (dat0_last) snp0_dat_done = true;
      else snp0_beat++;
    }}
    if (rsp0_fire && snp0_active) {{
      snp0_rsp_done = true;
      if (snp0_hit && snp0_inv) rnf0_has_line = false;
      snp0_active = false;
    }}

    if (r_fire) {{
      if (rd_q.front().beat == rd_q.front().len) rd_q.pop_front();
      else rd_q.front().beat++;
    }}
    if (ar_fire) rd_q.push_back({{ar_addr, ar_id, ar_len, 0, 1}});
    if (b_fire) b_q.pop_front();
    if (w_fire) {{
      auto& t = wr_q.front();
      uint64_t ba = (t.addr & ~15ULL) + uint64_t(t.beat) * 16ULL;
      uint8_t bytes[16];
      std::memcpy(bytes, wdata, 16);
      for (int b = 0; b < 16; ++b) {{
        if (((wstrb >> b) & 1u) && (ba + b < ram.size())) ram[ba + b] = bytes[b];
      }}
      if (wlast || t.beat == t.len) {{
        b_q.push_back(t.id);
        wr_q.pop_front();
      }} else {{
        t.beat++;
      }}
    }}
    if (aw_fire) wr_q.push_back({{aw_addr, aw_id, aw_len, 0}});
    for (auto& t : rd_q) if (t.delay > 0) t.delay--;
  }}

  void rnf0_read_unique(uint64_t addr, uint64_t& out_val, bool& out_fault) {{
    bool sent = false;
    int beats = 0;
    out_val = 0;
    out_fault = false;
    for (int i = 0; i < 600; ++i) {{
      dut.rnf0_cluster_req_valid = sent ? 0 : 1;
      dut.rnf0_cluster_req_bits_opcode = 1; // ReadUnique
      dut.rnf0_cluster_req_bits_addr = addr;
      dut.rnf0_cluster_req_bits_txnId = 1;
      dut.rnf0_cluster_req_bits_srcId = 0;
      dut.rnf0_cluster_req_bits_dstId = 0;
      dut.rnf0_cluster_req_bits_size = 6;
      dut.rnf0_cluster_req_bits_mask = 0xff;
      dut.rnf0_cluster_req_bits_write = 0;
      dut.clock = 0; dut.eval();
      bool req_ok = dut.rnf0_cluster_req_valid && dut.rnf0_cluster_req_ready;
      bool dat_ok = dut.rnf0_cluster_datIn_valid && dut.rnf0_cluster_datIn_ready;
      uint64_t dv = read_256(dut.rnf0_cluster_datIn_bits_data);
      bool dl = dut.rnf0_cluster_datIn_bits_last != 0;
      bool df = dut.rnf0_cluster_datIn_bits_fault != 0;
      step();
      if (req_ok) sent = true;
      if (dat_ok) {{
        if (beats == 0) out_val = dv;
        out_fault = out_fault || df;
        beats++;
        if (dl || beats >= 2) {{
          dut.rnf0_cluster_req_valid = 0;
          return;
        }}
      }}
    }}
    CHECK_OR_FAIL(false, "Timeout on rnf0 ReadUnique");
  }}

  void rnf1_read_unique(uint64_t addr, uint64_t& out_val) {{
    bool sent = false;
    int beats = 0;
    out_val = 0;
    for (int i = 0; i < 600; ++i) {{
      dut.rnf1_cluster_req_valid = sent ? 0 : 1;
      dut.rnf1_cluster_req_bits_opcode = 1; // ReadUnique
      dut.rnf1_cluster_req_bits_addr = addr;
      dut.rnf1_cluster_req_bits_txnId = 2;
      dut.rnf1_cluster_req_bits_srcId = 1;
      dut.rnf1_cluster_req_bits_dstId = 0;
      dut.rnf1_cluster_req_bits_size = 6;
      dut.rnf1_cluster_req_bits_mask = 0xff;
      dut.rnf1_cluster_req_bits_write = 0;
      dut.clock = 0; dut.eval();
      bool req_ok = dut.rnf1_cluster_req_valid && dut.rnf1_cluster_req_ready;
      bool dat_ok = dut.rnf1_cluster_datIn_valid && dut.rnf1_cluster_datIn_ready;
      uint64_t dv = read_256(dut.rnf1_cluster_datIn_bits_data);
      bool dl = dut.rnf1_cluster_datIn_bits_last != 0;
      step();
      if (req_ok) sent = true;
      if (dat_ok) {{
        if (beats == 0) out_val = dv;
        beats++;
        if (dl || beats >= 2) {{
          dut.rnf1_cluster_req_valid = 0;
          return;
        }}
      }}
    }}
    CHECK_OR_FAIL(false, "Timeout on rnf1 ReadUnique");
  }}

  void rnf1_writeback_full(uint64_t addr, uint64_t val) {{
    bool req_sent = false;
    int beat = 0;
    bool dat_done = false;
    bool got_rsp = false;
    for (int i = 0; i < 600; ++i) {{
      dut.rnf1_cluster_req_valid = req_sent ? 0 : 1;
      dut.rnf1_cluster_req_bits_opcode = 3; // WriteBackFull
      dut.rnf1_cluster_req_bits_addr = addr;
      dut.rnf1_cluster_req_bits_txnId = 3;
      dut.rnf1_cluster_req_bits_srcId = 1;
      dut.rnf1_cluster_req_bits_dstId = 0;
      dut.rnf1_cluster_req_bits_size = 6;
      dut.rnf1_cluster_req_bits_mask = 0xff;
      dut.rnf1_cluster_req_bits_write = 1;
      dut.rnf1_cluster_req_bits_privileged = 1;
      dut.rnf1_cluster_datOut_valid = (req_sent && !dat_done) ? 1 : 0;
      if (req_sent && !dat_done) {{
        dut.rnf1_cluster_datOut_bits_opcode = 2; // CopyBackWrData
        dut.rnf1_cluster_datOut_bits_txnId = 3;
        dut.rnf1_cluster_datOut_bits_srcId = 1;
        dut.rnf1_cluster_datOut_bits_dstId = 0;
        dut.rnf1_cluster_datOut_bits_beat = beat;
        dut.rnf1_cluster_datOut_bits_last = (beat == 1) ? 1 : 0;
        dut.rnf1_cluster_datOut_bits_dirty = 1;
        dut.rnf1_cluster_datOut_bits_mask = 0xffffffffu;
        fill_256(dut.rnf1_cluster_datOut_bits_data, val);
      }}
      dut.clock = 0; dut.eval();
      bool req_ok = dut.rnf1_cluster_req_valid && dut.rnf1_cluster_req_ready;
      bool dat_ok = dut.rnf1_cluster_datOut_valid && dut.rnf1_cluster_datOut_ready;
      bool rsp_ok = dut.rnf1_cluster_rspIn_valid && dut.rnf1_cluster_rspIn_ready;
      step();
      if (req_ok) req_sent = true;
      if (dat_ok) {{
        if (beat == 1) dat_done = true;
        else beat++;
      }}
      if (rsp_ok) got_rsp = true;
      if (got_rsp && dat_done) {{
        dut.rnf1_cluster_req_valid = 0;
        dut.rnf1_cluster_datOut_valid = 0;
        return;
      }}
    }}
    CHECK_OR_FAIL(false, "Timeout on rnf1 WriteBackFull");
  }}
}};

int main(int argc, char** argv) {{
  Verilated::commandArgs(argc, argv);
  ExtFabricSim sim;
  sim.corrupt_snoop_neg = (argc >= 2 && std::atoi(argv[1]) != 0);
  sim.wr64(0x1000ULL, 0x1111222233334444ULL);
  sim.wr64(0x2000ULL, 0x9999888877776666ULL);
  sim.reset();
  for (int i = 0; i < 60; ++i) sim.step();

  // 1. RN-F 0 reads line 0x1000 from ExposeSnf AXI5 RAM, then modifies it dirty locally
  uint64_t v0 = 0; bool f0 = false;
  sim.rnf0_read_unique(0x1000ULL, v0, f0);
  CHECK_OR_FAIL(v0 == 0x1111222233334444ULL && !f0, "Initial ExposeSnf read mismatch");
  sim.rnf0_has_line = true;
  sim.rnf0_line_addr = 0x1000ULL;
  sim.rnf0_line_val = 0xCAFEBABE12345678ULL;

  // 2. RN-F 1 ReadUnique on 0x1000 must snoop RN-F 0 across external CHI-E boundary and get dirty line!
  uint64_t v1 = 0;
  sim.rnf1_read_unique(0x1000ULL, v1);
  CHECK_OR_FAIL(v1 == 0xCAFEBABE12345678ULL, "Cross-boundary dirty coherence mismatch");
  CHECK_OR_FAIL(sim.snoops > 0, "Expected snoop activity across external CHI-E boundary");

  // 3. RN-F 1 evicts updated dirty line to ExposeSnf AXI5 RAM
  sim.rnf1_writeback_full(0x1000ULL, 0xDEADBEEFA3A30001ULL);
  for (int i = 0; i < 120; ++i) sim.step();
  CHECK_OR_FAIL(sim.rd64(0x1000ULL) == 0xDEADBEEFA3A30001ULL, "ExposeSnf AXI5 writeback mismatch");

  // 4. End-to-end RPOISON propagation from ExposeSnf AXI5 -> CHI-E ErrDERR -> RN-F fault
  uint64_t vp = 0; bool fp = false;
  sim.rnf0_read_unique(0x2000ULL, vp, fp);
  CHECK_OR_FAIL(fp, "Expected RPOISON->ErrDERR fault on external RN-F boundary");

  for (int i = 0; i < 80; ++i) sim.step();
  CHECK_OR_FAIL(sim.saw_awkp_rise && sim.saw_awkp_fall, "Expected ExposeSnf AWAKEUP rise and fall");

  std::printf("{{\\"case\\":\\"ext_chi_{mode.lower()}_{topology.lower()}\\",\\"mode\\":\\"{mode}\\",\\"topology\\":\\"{topology}\\",\\"cycles\\":%llu,\\"snoops\\":%llu,\\"rpoison_fault\\":true,\\"awakeup_rise_fall\\":true,\\"pass\\":true}}\\n",
              (unsigned long long)sim.cycles, (unsigned long long)sim.snoops);
  return 0;
}}
"""


def run_ext_chi_fabric_case(work_dir: Path, mode: str, topology: str, jobs: int) -> dict[str, Any]:
    t_all = time.monotonic()
    tag = f"ext_chi_{mode.lower()}_{topology.lower()}"
    top_name, sv_files, t_gen = _elaborate_ext_boundary_fabric(work_dir / "ext_cache", mode=mode, topology=topology)
    t_lint = _verilator_lint(sv_files, top_name)
    exe, t_compile = _compile_verilator(
        sv_files, top_name, _ext_fabric_sim_cpp(top_name, mode, topology), work_dir / f"sim_{tag}", jobs=jobs
    )
    t_sim0 = time.monotonic()
    proc = subprocess.run([str(exe), "0"], capture_output=True, text=True)
    t_sim = round(time.monotonic() - t_sim0, 3)
    if proc.returncode != 0:
        raise RuntimeError(f"{tag} FAILED:\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}")
    rec = json.loads(proc.stdout.strip().splitlines()[-1])

    neg = subprocess.run([str(exe), "1"], capture_output=True, text=True)
    if neg.returncode == 0:
        raise RuntimeError(f"{tag} negative control (corrupted snoop data) unexpectedly PASSED")

    print(
        f"PASS {tag:34s} cycles={rec['cycles']:5d} snoops={rec['snoops']:3d} neg=CAUGHT "
        f"(gen={t_gen:.2f}s lint={t_lint:.2f}s bld={t_compile:.2f}s sim={t_sim:.2f}s)"
    )
    rec.update(
        {
            "rtl_gen_s": t_gen,
            "lint_s": t_lint,
            "compile_s": t_compile,
            "sim_s": t_sim,
            "total_s": round(time.monotonic() - t_all, 3),
            "negative_control": "CAUGHT",
        }
    )
    return rec


# -----------------------------------------------------------------------------
# 4. Full DitDahA3Cluster (2c) with externalAxi5=True on Crossbar & Ring
# -----------------------------------------------------------------------------


def run_cluster_axi5_case(
    work_dir: Path, *, topology: str, external_chi_mode: str, jobs: int, max_cycles: int
) -> dict[str, Any]:
    t_all = time.monotonic()
    tag = f"cluster_2c_axi5_{topology.lower()}_{external_chi_mode.lower()}"
    cfg = smp.cluster_config(harts=2, topology=topology, external_axi5=True)
    cfg["externalChiMode"] = external_chi_mode

    rtl_dir, t_gen = _build_rtl_unit("DitDahA3Cluster", cfg, work_dir / f"rtl_{tag}")
    sv_files = [rtl_dir / n.strip() for n in (rtl_dir / "filelist.f").read_text(encoding="utf-8").splitlines() if n.strip()]
    t_lint = _verilator_lint(sv_files, "DitDahA3Cluster", cwd=rtl_dir)
    exe, t_compile = _compile_verilator(
        sv_files,
        "DitDahA3Cluster",
        smp.CPP_HARNESS,
        work_dir / f"sim_{tag}",
        jobs=jobs,
        extra_cflags="-DDITDAH_USE_AXI5",
    )

    bin_path = work_dir / f"{tag}_t1.bin"
    bin_path.write_bytes(smp.build_test1_coherence(2))
    t_sim0 = time.monotonic()
    proc = subprocess.run(
        [str(exe), "t1_coherence", str(bin_path), "2", str(max_cycles), "0"],
        capture_output=True,
        text=True,
    )
    t_sim = round(time.monotonic() - t_sim0, 3)
    if proc.returncode != 0:
        raise RuntimeError(f"{tag} FAILED:\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}")
    rec = json.loads(proc.stdout.strip().splitlines()[-1])

    neg = subprocess.run(
        [str(exe), "t1_coherence", str(bin_path), "2", str(max_cycles), "1"],
        capture_output=True,
        text=True,
    )
    if neg.returncode == 0:
        raise RuntimeError(f"{tag} negative control unexpectedly PASSED")

    print(
        f"PASS {tag:42s} cycles={rec['cycles']:6d} snoops={rec['snoops']:4d} "
        f"awkp={rec.get('awakeup_rises', 0):4d} neg=CAUGHT "
        f"(gen={t_gen:.2f}s lint={t_lint:.2f}s bld={t_compile:.2f}s sim={t_sim:.2f}s)"
    )
    return {
        "case": tag,
        "topology": topology,
        "external_chi_mode": external_chi_mode,
        "external_axi5": True,
        "cycles": rec["cycles"],
        "snoops": rec["snoops"],
        "awakeup_rises": rec.get("awakeup_rises", 0),
        "rtl_gen_s": t_gen,
        "lint_s": t_lint,
        "compile_s": t_compile,
        "sim_s": t_sim,
        "total_s": round(time.monotonic() - t_all, 3),
        "negative_control": "CAUGHT",
        "pass": True,
    }


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, default=REPO_ROOT / "result" / "verify-chi-ext-axi5")
    parser.add_argument("--jobs", type=int, default=4, help="Verilator parallel build jobs (capped at 4)")
    parser.add_argument("--max-cycles", type=int, default=250000)
    parser.add_argument("--skip-cluster", action="store_true", help="Skip full 2-core DitDahA3Cluster AXI5 runs")
    args = parser.parse_args()

    out_dir = args.output.resolve()
    out_dir.mkdir(parents=True, exist_ok=True)
    work_dir = out_dir / "_work"
    work_dir.mkdir(parents=True, exist_ok=True)

    t_start = time.monotonic()
    results: list[dict[str, Any]] = []

    results.append(run_syntheke_protocol_checks(work_dir))
    for axi_bits in (64, 128):
        results.append(run_snf_axi5_bridge_case(work_dir, axi_bits, args.jobs))
    for topo in ("Crossbar", "Ring"):
        for mode in ("ExposeRnf", "ExposeCoherentPeer"):
            results.append(run_ext_chi_fabric_case(work_dir, mode, topo, args.jobs))
    if not args.skip_cluster:
        results.append(
            run_cluster_axi5_case(
                work_dir,
                topology="Crossbar",
                external_chi_mode="ExposeCoherentPeer",
                jobs=args.jobs,
                max_cycles=args.max_cycles,
            )
        )
        results.append(
            run_cluster_axi5_case(
                work_dir,
                topology="Ring",
                external_chi_mode="ExposeRnf",
                jobs=args.jobs,
                max_cycles=args.max_cycles,
            )
        )

    summary = {
        "total_s": round(time.monotonic() - t_start, 3),
        "cases": results,
    }
    summary_path = out_dir / "chi_ext_axi5.json"
    summary_path.write_text(json.dumps(summary, indent=2) + "\n", encoding="utf-8")
    print(f"All CHI-E external boundary & AXI5 verification gates passed -> {summary_path}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
