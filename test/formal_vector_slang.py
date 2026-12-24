#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""yosys-slang + SBY proofs, covers, and negative controls for RVV 1.0 Formal layers.

Covers the vector units with embedded Formal layers not run by formal_slang.py:
  - DitDahA3VectorLsu: unbounded prove + cover + negative controls (vlsu_*, vec_gather_*)
  - DitDahA3VectorFp:  unbounded prove + cover + negative controls (vfp_nonstream_*, vfp_zvkt_nonstream_*)
  - DitDahA3VectorTop: BMC + cover + negative controls (vtop_*, vec_* decode/arbiter/commit)

Embedded formal layers in DitDahA3VectorRename and DitDahA3VectorVrf are already
verified by test/formal_slang.py. DitDahA3VectorInt and DitDahA3VectorPerm have no
embedded formal layers and are verified via Zvkt DIEL miters in test/formal_zkt_zvkt.py.
"""

from __future__ import annotations

import argparse
import json
import os
import re
import shutil
import subprocess
import tempfile
import time
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[1]

# Valid DitDah-A3 formal vector configuration:
# - axiDataBits == 128 (required by validateRtl)
# - vectorMemBits == 128 -> hasNativeVectorMemory == True (activates wide-wr cover/asserts)
# - enableSupervisor == True -> enableTranslation == True (activates vTLB safety/covers)
# - enableZvfh / enableZvfbfmin / enableZvfbfwma == True (activates FP16 + BF16 timing/decode checks)
VECTOR_FORMAL_CONFIG = {
    "resetVector": 0,
    "hartCount": 1,
    "archRegs": 8,
    "intPrfEntries": 16,
    "fpPrfEntries": 16,
    "vectorPrfEntries": 16,
    "robEntries": 8,
    "intIqEntries": 4,
    "fpIqEntries": 4,
    "branchCheckpoints": 2,
    "enableM": True,
    "enableA": True,
    "enableF": True,
    "enableD": True,
    "enableC": True,
    "enableBitManip": True,
    "enableZicond": True,
    "enableZcb": True,
    "enableZfa": True,
    "enableZfhmin": True,
    "enableVector": True,
    "vectorVlen": 128,
    "vectorDlen": 128,
    "vectorQueueEntries": 4,
    "vectorMemBits": 128,
    "vectorFmaPipes": 1,
    "enableZvfhmin": True,
    "enableZvfh": True,
    "enableZvfbfmin": True,
    "enableZvfbfwma": True,
    "enableZvbb": True,
    "enableZvkt": True,
    "enableSupervisor": True,
    "enableHypervisor": False,
    "pmpEntries": 0,
    "btbEntries": 8,
    "tageEntries": 8,
    "rasEntries": 4,
    "ftqEntries": 4,
    "lqEntries": 4,
    "sqEntries": 4,
    "l1DMshrEntries": 2,
    "physicalAddressBits": 48,
    "virtualAddressBits": 48,
    "l1ITlbEntries": 4,
    "l1DTlbEntries": 4,
    "l2TlbEntries": 16,
    "asidBits": 4,
    "vmidBits": 4,
    "enableSvinval": True,
    "enableSvpbmt": True,
    "enableSvnapot": True,
    "enableSsnpm": False,
    "axiDataBits": 128,
    "l1IBytes": 4096,
    "l1DBytes": 4096,
    "enableL1DPrefetch": False,
    "l2CacheBytes": 0,
    "l3CacheBytes": 0,
    "chiInterconnect": False,
    "enableDebug": False,
    "debugTriggers": 0,
    "enablePowerCtrl": False,
    "enableSmrnmi": False,
    "enableTrace": False,
    "enableFormalLayers": True,
    "memoryRegions": [
        {
            "base": "0",
            "size": "1048576",
            "readable": True,
            "writable": True,
            "executable": True,
            "device": False,
            "atomic": True,
            "dataCacheable": True,
        }
    ],
}

ALL_UNITS = (
    "DitDahA3VectorLsu",
    "DitDahA3VectorFp",
    "DitDahA3VectorTop",
)

SYNC_RESET_SV = """\
module ditdah_formal_sync_reset(
  input logic clock,
  input logic reset
);
  reg f_init = 1'b1;
  always @(posedge clock) begin
    f_init <= 1'b0;
    if (f_init) assume (reset);
    else assume (!reset);
  end
endmodule
"""

VTOP_DISPATCH_TAG_ENV_SV = """\
module ditdah_vtop_dispatch_tag_env #(
  parameter int TAG_W = 2,
  parameter int QDEPTH = 4
)(
  input logic clock,
  input logic reset,
  input logic flush,
  input logic dispatch_valid,
  input logic dispatch_ready,
  input logic [TAG_W-1:0] dispatch_bits_tag,
  input logic commit_valid,
  input logic commit_ready
);
  localparam logic [TAG_W-1:0] ONE_TAG = TAG_W'(1);
  localparam logic [TAG_W:0] ONE_CNT = (TAG_W + 1)'(1);
  localparam logic [TAG_W:0] QDEPTH_W = (TAG_W + 1)'(QDEPTH);
  reg [TAG_W-1:0] next_tag;
  reg [TAG_W:0] inflight;
  wire disp_fire = dispatch_valid && dispatch_ready && !flush;
  wire comm_fire = commit_valid && commit_ready && !flush;
  always @(posedge clock) begin
    if (reset || flush) begin
      next_tag <= '0;
      inflight <= '0;
    end else begin
      assume (!dispatch_valid || (dispatch_bits_tag == next_tag));
      assume (!dispatch_valid || (inflight < QDEPTH_W));
      if (disp_fire) next_tag <= next_tag + ONE_TAG;
      inflight <= inflight + (disp_fire ? ONE_CNT : {(TAG_W+1){1'b0}})
                           - (comm_fire ? ONE_CNT : {(TAG_W+1){1'b0}});
    end
  end
endmodule
"""

# Sound pure-datapath leaf over-approximation stubs for DitDahA3VectorFpu.
# These three leaf modules have zero control/valid/ready outputs; keeping
# DitDahA3VectorFpu, DitDahA3VectorFmaPipe, and DitDahA3FpDivSqrt intact
# preserves exact timing/FSM/hold behavior while allowing Yosys opt_clean to
# prune the FP multiplier/divider arithmetic cones during unbounded PDR.
VFP_DATAPATH_LEAF_STUBS: dict[str, str] = {
    "DitDahA3FpRound": """\
module DitDahA3FpRound #(parameter E = 11, parameter S = 53, parameter X = E+3, parameter STAGES = 2)(
  input clock, enable, input invalid, nan, inf, zero, sign,
  input signed [X-1:0] exponent,
  input [S-1:0] discard, input [S+1:0] sig, input [2:0] rm,
  output reg [E+S:0] result, output reg [4:0] flags
);
  (* anyseq *) reg [E+S:0] any_result;
  (* anyseq *) reg [4:0] any_flags;
  always @* begin
    result = any_result;
    flags = any_flags;
  end
endmodule""",
    "DitDahA3VectorElemMisc": """\
module DitDahA3VectorElemMisc #(parameter W = 32)(
  input          clock,
  input  [5:0]   op,
  input  [W-1:0] vs2,
  input  [W-1:0] vs1,
  input  [2:0]   frm,
  output [W-1:0] result,
  output         cmpResult,
  output [4:0]   flags
);
  (* anyseq *) reg [W-1:0] any_result;
  (* anyseq *) reg         any_cmp;
  (* anyseq *) reg [4:0]   any_flags;
  assign result    = any_result;
  assign cmpResult = any_cmp;
  assign flags     = any_flags;
endmodule""",
    "DitDahA3VectorCvt": """\
module DitDahA3VectorCvt #(parameter ZVFHMIN = 1, parameter ZVFH = 0, parameter ZVFBFMIN = 0)(
  input clock, input [5:0] op, input [1:0] sew, input [2:0] frm,
  input widening, narrowing, input [63:0] vs2, vs2Hi, input [3:0] elemActive,
  input [7:0] byteMask,
  output [63:0] result, resultHi, output [4:0] fflags
);
  (* anyseq *) reg [63:0] any_result;
  (* anyseq *) reg [63:0] any_resultHi;
  (* anyseq *) reg [4:0]  any_fflags;
  assign result   = any_result;
  assign resultHi = any_resultHi;
  assign fflags   = any_fflags;
endmodule""",
}


def parse_sby_timing(log_text: str) -> dict[str, int]:
    """Extract coarse SBY base/prep/model/solve wall seconds from SBY log lines."""
    events = [
        (int(h) * 3600 + int(m) * 60 + int(s), msg)
        for h, m, s, msg in re.findall(r"^SBY\s+(\d+):(\d+):(\d+)\s+\[[^\]]+\]\s+(.*)$", log_text, re.M)
    ]
    if not events:
        return {"base": 0, "model": 0, "solve": 0}
    origin = events[0][0]

    def offset(sec: int) -> int:
        return (sec - origin) % 86400

    starts: dict[str, int] = {}
    ends: dict[str, int] = {}
    solve_start: int | None = None
    solve_end: int | None = None
    for stamp, msg in events:
        mark = offset(stamp)
        m_s = re.match(r"^(base|prep|smt2|smt2_syn|aig|btor): starting process", msg)
        if m_s:
            starts[m_s.group(1)] = mark
        m_e = re.match(r"^(base|prep|smt2|smt2_syn|aig|btor): finished", msg)
        if m_e:
            ends[m_e.group(1)] = mark
        if re.match(r"^engine_0(?:\.\w+)?: starting process", msg) and solve_start is None:
            solve_start = mark
        if re.match(r"^engine_0(?:\.\w+)?: (?:finished|terminating)", msg):
            solve_end = mark

    def span(key: str) -> int:
        return max(0, ends[key] - starts[key]) if key in starts and key in ends else 0

    return {
        "base": span("base") + span("prep"),
        "model": sum(span(k) for k in ("smt2", "smt2_syn", "aig", "btor")),
        "solve": max(0, solve_end - solve_start) if solve_start is not None and solve_end is not None else 0,
    }


def _parse_module_headers(sv_text: str) -> list[tuple[str, str, list[tuple[str, str, str, str]]]]:
    """Return list of (module_name, full_header, [(dir, kind, width, port_name), ...])."""
    results: list[tuple[str, str, list[tuple[str, str, str, str]]]] = []
    pattern = re.compile(
        r"(module\s+(\w+)\b(?:\s*#\s*\(.*?\))?\s*\((.*?)\);\s*)",
        re.DOTALL,
    )
    for m in pattern.finditer(sv_text):
        header, name, port_list = m.group(1), m.group(2), m.group(3)
        direction = ""
        kind = ""
        width = ""
        ports: list[tuple[str, str, str, str]] = []
        for raw_item in port_list.split(","):
            item = re.sub(r"//.*", "", raw_item).strip()
            if not item:
                continue
            dm = re.match(
                r"^(input|output|inout)\b\s*(wire|reg|logic)?\s*(?:signed\b\s*)?(\[[^\]]+\])?\s*(\w+)$",
                item,
            )
            if dm:
                direction = dm.group(1)
                kind = dm.group(2) or ""
                width = dm.group(3) or ""
                port_name = dm.group(4)
            else:
                nm = re.match(r"^(?:(\[[^\]]+\])\s*)?(\w+)$", item)
                if not nm:
                    raise RuntimeError(f"Unparsed port item {item!r} in module {name}")
                if nm.group(1):
                    width = nm.group(1)
                port_name = nm.group(2)
            ports.append((direction, kind, width, port_name))
        results.append((name, header, ports))
    return results


def extract_anyseq_stub(
    path: Path,
    module_names: list[str] | None = None,
    *,
    tag_preserving: bool = False,
) -> str:
    """Build port-compatible sound over-approximation stubs driving outputs with (* anyseq *)."""
    parsed = _parse_module_headers(path.read_text(encoding="utf-8"))
    by_name = {name: (header, ports) for name, header, ports in parsed}
    targets = module_names if module_names is not None else [name for name, _, _ in parsed]
    if not targets:
        raise RuntimeError(f"No modules found in {path}")
    stubs: list[str] = []
    for name in targets:
        if name not in by_name:
            raise RuntimeError(f"Could not locate module {name!r} in {path.name}")
        header, ports = by_name[name]
        port_map = {p[3]: p for p in ports}
        body: list[str] = []
        handled: set[str] = set()
        if tag_preserving:
            tag_w = port_map["req_bits_tag"][2]
            w_decl = f"{tag_w} " if tag_w else ""
            body.extend(
                [
                    "  reg busy_q;",
                    f"  reg {w_decl}tag_q;",
                    "  (* anyseq *) reg any_req_ready;",
                    "  (* anyseq *) reg any_resp_valid;",
                    "  assign req_ready = !busy_q && any_req_ready;",
                    "  assign resp_valid = busy_q && any_resp_valid;",
                    "  assign resp_bits_tag = tag_q;",
                    "  always @(posedge clock) begin",
                    "    if (reset || flush) begin",
                    "      busy_q <= 1'b0;",
                    "      tag_q <= '0;",
                    "    end else begin",
                    "      if (resp_valid && resp_ready) busy_q <= 1'b0;",
                    "      if (req_valid && req_ready) begin",
                    "        busy_q <= 1'b1;",
                    "        tag_q <= req_bits_tag;",
                    "      end",
                    "    end",
                    "  end",
                ]
            )
            handled.update({"req_ready", "resp_valid", "resp_bits_tag"})
        for direction, kind, width, port_name in ports:
            if direction != "output" or port_name in handled:
                continue
            w_decl = f"{width} " if width else ""
            body.append(f"  (* anyseq *) reg {w_decl}any_{port_name};")
            if kind == "reg":
                body.append(f"  always @* {port_name} = any_{port_name};")
            else:
                body.append(f"  assign {port_name} = any_{port_name};")
        stubs.append(header + "\n".join(body) + "\nendmodule\n")
    return "\n".join(stubs)


def replace_sv_modules(sv_text: str, replacements: dict[str, str]) -> str:
    """Replace named module definitions in a Verilog/SystemVerilog source file."""
    out = sv_text
    for mod_name, new_def in replacements.items():
        pat = re.compile(
            rf"module\s+{re.escape(mod_name)}\b.*?^endmodule\b",
            re.DOTALL | re.MULTILINE,
        )
        out, count = pat.subn(new_def, out, count=1)
        if count != 1:
            raise RuntimeError(f"Could not replace module {mod_name!r} (matched {count})")
    return out


def mutate_assert(safety_sv: Path, label: str, dst: Path) -> None:
    """Force a labeled SVA safety assertion to fail after reset as a negative control."""
    text = safety_sv.read_text(encoding="utf-8")
    pattern = re.compile(
        rf"({re.escape(label)}:\s*assert\s+property\s*\(@\(posedge\s+[^)]+\)\s*[^|]+\|\s*)(.*?)(\);)",
        re.DOTALL,
    )
    if not pattern.search(text):
        raise RuntimeError(f"Could not locate labeled assert {label!r} in {safety_sv}")
    dst.write_text(pattern.sub(r"\g<1>1'b0\g<3>", text, count=1), encoding="utf-8")


def collect_unit_formal(
    rtl_dir: Path,
    unit: str,
    *,
    include_cover: bool,
    top_only: bool = False,
    stage_dir: Path | None = None,
) -> tuple[list[Path], list[Path]]:
    """Collect Formal-layer SV files for one unit, returning (read_files, extra_headers)."""
    formal_dir = rtl_dir / "formal"
    if not formal_dir.is_dir():
        raise RuntimeError(f"Missing formal/ directory in {rtl_dir}")
    prefixes = (f"{unit}_", f"layers-{unit}-")
    lists = ["base.f", "assume.f", "cover.f"] if include_cover else ["base.f", "assume.f", "safety.f"]
    selected: list[Path] = []
    seen: set[str] = set()
    for lf in lists:
        lp = formal_dir / lf
        if not lp.is_file():
            continue
        for raw in lp.read_text(encoding="utf-8").splitlines():
            name = raw.strip()
            if not name or name in seen:
                continue
            if not name.startswith(prefixes):
                continue
            seen.add(name)
            src = formal_dir / name
            if top_only and name.startswith(f"layers-{unit}-"):
                assert stage_dir is not None
                filtered = "\n".join(
                    line for line in src.read_text(encoding="utf-8").splitlines()
                    if not line.lstrip().startswith("`include ")
                ) + "\n"
                dst = stage_dir / name
                dst.write_text(filtered, encoding="utf-8")
                selected.append(dst)
            else:
                selected.append(src)

    included: set[str] = set()
    for src in selected:
        if src.name.startswith("layers-"):
            for m in re.finditer(r'`include\s+"([^"]+)"', src.read_text(encoding="utf-8")):
                included.add(m.group(1))
    read_files = [src for src in selected if src.name not in included]
    extra_headers = [src for src in selected if src.name in included]
    for hdr_name in sorted(included):
        cand = formal_dir / hdr_name
        if cand.is_file() and cand not in extra_headers:
            extra_headers.append(cand)
    return read_files, extra_headers


def run_sby(
    work: Path,
    tag: str,
    top: str,
    mode: str,
    depth: int,
    read_sv: list[Path],
    slang_plugin: str,
    *,
    extra_files: list[Path] | None = None,
    extra_binds: list[str] | None = None,
    engine: str = "smtbmc bitwuzla",
    flatten_opt: bool = False,
    expect_pass: bool = True,
) -> tuple[bool, str, float, dict[str, int]]:
    """Run one yosys-slang + SBY job and return (ok, log, elapsed_s, phases)."""
    task_dir = work / tag
    if task_dir.exists():
        shutil.rmtree(task_dir)
    task_dir.mkdir(parents=True, exist_ok=True)

    reset_sv = task_dir / f"{tag}_reset.sv"
    reset_lines = [
        SYNC_RESET_SV,
        f"bind {top} ditdah_formal_sync_reset u_ditdah_formal_sync_reset (.clock(clock), .reset(reset));\n",
    ]
    if extra_binds:
        reset_lines.extend(extra_binds)
    reset_sv.write_text("\n".join(reset_lines), encoding="utf-8")

    all_read = [*read_sv, reset_sv]
    all_files = list(dict.fromkeys([*all_read, *(extra_files or [])]))
    read_names = " ".join(p.name for p in all_read)
    files_block = "\n".join(str(p.resolve()) for p in all_files)

    options = [f"mode {mode}", f"depth {depth}", "vcd off"]
    if mode == "prove" and expect_pass:
        options.append("expect pass")

    script_lines = [
        f"plugin -i {slang_plugin}",
        f"read_slang --single-unit -I . --top {top} {read_names}",
        f"prep {'-flatten ' if flatten_opt else ''}-top {top}",
    ]
    if mode in ("prove", "bmc"):
        script_lines.append("chformal -cover -remove")
    if flatten_opt:
        script_lines.extend(["opt -fast", "opt_clean -purge"])

    sby_file = task_dir / f"{tag}.sby"
    sby_file.write_text(
        "[options]\n"
        + "\n".join(options)
        + "\n\n[engines]\n"
        + f"{engine}\n\n[script]\n"
        + "\n".join(script_lines)
        + "\n\n[files]\n"
        + files_block
        + "\n",
        encoding="utf-8",
    )
    t0 = time.monotonic()
    proc = subprocess.run(["sby", "-f", str(sby_file)], cwd=task_dir, capture_output=True, text=True)
    dt = time.monotonic() - t0
    log = proc.stdout + "\n" + proc.stderr
    status_path = task_dir / tag / "status"
    solver_status = status_path.read_text(encoding="utf-8").split()[0] if status_path.is_file() else "ERROR"
    ok = (proc.returncode == 0 and solver_status == "PASS")
    return ok, log, dt, parse_sby_timing(log)


def build_rtl(top: str, cfg_path: Path, out_dir: Path) -> float:
    t0 = time.monotonic()
    subprocess.run(
        [
            "build-ditdah-a3",
            "--top", top,
            "--config", str(cfg_path),
            "--no-trace",
            "--formal-layers",
            "--output", str(out_dir),
        ],
        cwd=REPO_ROOT,
        check=True,
    )
    return time.monotonic() - t0


def run_vlsu(work: Path, vtop_rtl: Path, rtl_gen_s: float, slang_plugin: str) -> dict:
    """Unbounded prove + cover + 3 negative controls for DitDahA3VectorLsu."""
    unit = "DitDahA3VectorLsu"
    unit_dir = work / unit
    unit_dir.mkdir(parents=True, exist_ok=True)

    rtl_files = [vtop_rtl / "DitDahA3VectorLsu.sv"]
    prove_formal, prove_hdrs = collect_unit_formal(vtop_rtl, unit, include_cover=False)
    cover_formal, cover_hdrs = collect_unit_formal(vtop_rtl, unit, include_cover=True)

    ok_p, log_p, t_p, ph_p = run_sby(
        unit_dir, "vlsu_prove", unit, "prove", 8, [*rtl_files, *prove_formal], slang_plugin,
        extra_files=prove_hdrs, engine="smtbmc bitwuzla",
    )
    if not ok_p:
        print(log_p[-4000:])
        raise RuntimeError("SBY prove FAILED for DitDahA3VectorLsu")

    ok_c, log_c, t_c, ph_c = run_sby(
        unit_dir, "vlsu_cover", unit, "cover", 20, [*rtl_files, *cover_formal], slang_plugin,
        extra_files=cover_hdrs, engine="smtbmc bitwuzla",
    )
    if not ok_c:
        print(log_c[-4000:])
        raise RuntimeError("SBY cover FAILED for DitDahA3VectorLsu")

    safety_sv = vtop_rtl / "formal" / f"{unit}_Formal_Safety.sv"
    neg_labels = (
        "vlsu_req_ready_requires_vrf_drained",
        "vlsu_vtlb_flush_clears_all",
        "vec_gather_last_beat_sets_vs_dirty",
    )
    neg_results: list[dict] = []
    for label in neg_labels:
        neg_dir = unit_dir / f"neg_{label}"
        neg_dir.mkdir(parents=True, exist_ok=True)
        mut_sv = neg_dir / safety_sv.name
        mutate_assert(safety_sv, label, mut_sv)
        mut_formal = [mut_sv if p.name == safety_sv.name else p for p in prove_formal]
        ok_n, _, t_n, ph_n = run_sby(
            neg_dir, f"vlsu_neg_{label}", unit, "bmc", 4, [*rtl_files, *mut_formal], slang_plugin,
            extra_files=prove_hdrs, engine="smtbmc bitwuzla", expect_pass=False,
        )
        if ok_n:
            raise RuntimeError(f"Negative control {label} for {unit} unexpectedly PASSED")
        neg_results.append({"mutation": label, "depth": 4, "bmc_s": round(t_n, 3), "phases": ph_n, "status": "CAUGHT"})

    rec = {
        "unit": unit,
        "rtl_gen_s": round(rtl_gen_s, 3),
        "prove": {"mode": "prove", "depth": 8, "engine": "smtbmc bitwuzla", "seconds": round(t_p, 3), "phases": ph_p, "status": "PASS (unbounded)"},
        "cover": {"mode": "cover", "depth": 20, "engine": "smtbmc bitwuzla", "seconds": round(t_c, 3), "phases": ph_c, "status": "PASS"},
        "negative_controls": neg_results,
    }
    print(
        f"PASS formal {unit:20s} prove={t_p:.2f}s (unbounded) cover={t_c:.2f}s "
        f"neg_ctrl={len(neg_results)}/{len(neg_results)} CAUGHT"
    )
    return rec


def run_vfp(work: Path, cfg_path: Path, slang_plugin: str) -> dict:
    """Unbounded prove + cover + 2 negative controls for DitDahA3VectorFp."""
    unit = "DitDahA3VectorFp"
    unit_dir = work / unit
    rtl_dir = unit_dir / "rtl"
    t_gen = build_rtl(unit, cfg_path, rtl_dir)

    # Replace pure data-computing leaf modules inside DitDahA3VectorFpu.sv while
    # keeping DitDahA3VectorFpu, DitDahA3VectorFmaPipe, and DitDahA3FpDivSqrt intact.
    fpu_src = rtl_dir / "DitDahA3VectorFpu.sv"
    fpu_abs = unit_dir / "DitDahA3VectorFpu.sv"
    fpu_abs.write_text(
        replace_sv_modules(fpu_src.read_text(encoding="utf-8"), VFP_DATAPATH_LEAF_STUBS),
        encoding="utf-8",
    )
    rtl_files = [rtl_dir / f"{unit}.sv", fpu_abs, rtl_dir / "DitDahA3FloatLibrary.sv"]
    prove_formal, prove_hdrs = collect_unit_formal(rtl_dir, unit, include_cover=False)
    cover_formal, cover_hdrs = collect_unit_formal(rtl_dir, unit, include_cover=True)

    ok_p, log_p, t_p, ph_p = run_sby(
        unit_dir, "vfp_prove", unit, "prove", 12, [*rtl_files, *prove_formal], slang_plugin,
        extra_files=prove_hdrs, engine="abc pdr", flatten_opt=True,
    )
    if not ok_p:
        print(log_p[-4000:])
        raise RuntimeError("SBY prove FAILED for DitDahA3VectorFp")

    ok_c, log_c, t_c, ph_c = run_sby(
        unit_dir, "vfp_cover", unit, "cover", 6, [*rtl_files, *cover_formal], slang_plugin,
        extra_files=cover_hdrs, engine="smtbmc bitwuzla", flatten_opt=True,
    )
    if not ok_c:
        print(log_c[-4000:])
        raise RuntimeError("SBY cover FAILED for DitDahA3VectorFp")

    neg_results: list[dict] = []

    # 1. Real RTL timing fault injection: bypass ST_EST on ST_ENCODE (breaks isEstOrCmp 4-cycle latency).
    neg_rtl_dir = unit_dir / "neg_est_skip"
    neg_rtl_dir.mkdir(parents=True, exist_ok=True)
    mut_fpu = neg_rtl_dir / "DitDahA3VectorFpu.sv"
    fpu_txt = fpu_abs.read_text(encoding="utf-8")
    mut_fpu_txt, n_sub = re.subn(
        r"ST_ENCODE:\s*st\s*<=\s*[^;]+;",
        "ST_ENCODE: st <= ST_ISSUE;",
        fpu_txt,
        count=1,
    )
    if n_sub != 1:
        raise RuntimeError("Could not locate ST_ENCODE transition in DitDahA3VectorFpu.sv")
    mut_fpu.write_text(mut_fpu_txt, encoding="utf-8")
    ok_n1, _, t_n1, ph_n1 = run_sby(
        neg_rtl_dir, "vfp_neg_est_skip", unit, "bmc", 6,
        [rtl_dir / f"{unit}.sv", mut_fpu, rtl_dir / "DitDahA3FloatLibrary.sv", *prove_formal],
        slang_plugin, extra_files=prove_hdrs, engine="smtbmc bitwuzla", flatten_opt=True, expect_pass=False,
    )
    if ok_n1:
        raise RuntimeError("Negative control vfp_neg_est_skip unexpectedly PASSED")
    neg_results.append({"mutation": "rtl_skip_ST_EST", "depth": 6, "bmc_s": round(t_n1, 3), "phases": ph_n1, "status": "CAUGHT"})

    # 2. Labeled SVA assertion fault injection on vfp_zvkt_nonstream_no_late_completion.
    safety_sv = rtl_dir / "formal" / f"{unit}_Formal_Safety.sv"
    neg_sv_dir = unit_dir / "neg_no_late"
    neg_sv_dir.mkdir(parents=True, exist_ok=True)
    mut_sv = neg_sv_dir / safety_sv.name
    mutate_assert(safety_sv, "vfp_zvkt_nonstream_no_late_completion", mut_sv)
    mut_formal = [mut_sv if p.name == safety_sv.name else p for p in prove_formal]
    ok_n2, _, t_n2, ph_n2 = run_sby(
        neg_sv_dir, "vfp_neg_no_late", unit, "bmc", 4, [*rtl_files, *mut_formal], slang_plugin,
        extra_files=prove_hdrs, engine="smtbmc bitwuzla", flatten_opt=True, expect_pass=False,
    )
    if ok_n2:
        raise RuntimeError("Negative control vfp_zvkt_nonstream_no_late_completion unexpectedly PASSED")
    neg_results.append({"mutation": "vfp_zvkt_nonstream_no_late_completion", "depth": 4, "bmc_s": round(t_n2, 3), "phases": ph_n2, "status": "CAUGHT"})

    rec = {
        "unit": unit,
        "rtl_gen_s": round(t_gen, 3),
        "prove": {"mode": "prove", "depth": 12, "engine": "abc pdr", "seconds": round(t_p, 3), "phases": ph_p, "status": "PASS (unbounded)"},
        "cover": {"mode": "cover", "depth": 6, "engine": "smtbmc bitwuzla", "seconds": round(t_c, 3), "phases": ph_c, "status": "PASS"},
        "negative_controls": neg_results,
    }
    print(
        f"PASS formal {unit:20s} prove={t_p:.2f}s (unbounded) cover={t_c:.2f}s "
        f"neg_ctrl={len(neg_results)}/{len(neg_results)} CAUGHT"
    )
    return rec


def run_vtop(work: Path, vtop_rtl: Path, rtl_gen_s: float, slang_plugin: str) -> dict:
    """BMC + cover + 6 negative controls for DitDahA3VectorTop."""
    unit = "DitDahA3VectorTop"
    unit_dir = work / unit
    stub_dir = unit_dir / "stubs"
    stub_dir.mkdir(parents=True, exist_ok=True)

    # Keep DitDahA3VectorTop and DitDahA3VectorVrf as full real RTL; replace leaf
    # execution engines and leaf VRF SRAMs with sound (* anyseq *) stubs.
    # VectorLsu and VectorPerm stubs preserve accepted request tags so commit-ROB
    # uniqueness (vtop_unique_commit_*) is verified against real dispatch tags.
    stub_map: dict[str, Path] = {}
    for mod, tag_pres in (
        ("DitDahA3VectorInt", False),
        ("DitDahA3VectorFp", False),
        ("DitDahA3VectorPerm", True),
        ("DitDahA3VectorLsu", True),
    ):
        src = vtop_rtl / f"{mod}.sv"
        if src.is_file():
            dst = stub_dir / src.name
            dst.write_text(extract_anyseq_stub(src, [mod], tag_preserving=tag_pres), encoding="utf-8")
            stub_map[src.name] = dst

    fpu_src = vtop_rtl / "DitDahA3VectorFpu.sv"
    if fpu_src.is_file():
        dst = stub_dir / fpu_src.name
        dst.write_text(
            extract_anyseq_stub(fpu_src, ["DitDahA3VectorFpu", "DitDahA3VectorFmaOnly"]),
            encoding="utf-8",
        )
        stub_map[fpu_src.name] = dst

    flib_src = vtop_rtl / "DitDahA3FloatLibrary.sv"
    if flib_src.is_file():
        dst = stub_dir / flib_src.name
        dst.write_text("// Unused when leaf FPU modules are abstracted.\n", encoding="utf-8")
        stub_map[flib_src.name] = dst

    for vrf_mem in sorted(vtop_rtl.glob("vrf_*.sv")):
        dst = stub_dir / vrf_mem.name
        dst.write_text(extract_anyseq_stub(vrf_mem), encoding="utf-8")
        stub_map[vrf_mem.name] = dst

    rtl_files: list[Path] = []
    for raw in (vtop_rtl / "filelist.f").read_text(encoding="utf-8").splitlines():
        name = raw.strip()
        if not name:
            continue
        rtl_files.append(stub_map.get(name, vtop_rtl / name))

    q_depth = VECTOR_FORMAL_CONFIG["vectorQueueEntries"]
    tag_w = max(1, (q_depth - 1).bit_length())
    tag_env_bind = (
        VTOP_DISPATCH_TAG_ENV_SV
        + f"bind {unit} ditdah_vtop_dispatch_tag_env #(.TAG_W({tag_w}), .QDEPTH({q_depth})) "
        + "u_ditdah_vtop_dispatch_tag_env (\n"
        + "  .clock(clock), .reset(reset), .flush(flush),\n"
        + "  .dispatch_valid(dispatch_valid), .dispatch_ready(dispatch_ready),\n"
        + "  .dispatch_bits_tag(dispatch_bits_tag),\n"
        + "  .commit_valid(commit_valid), .commit_ready(commit_ready)\n"
        + ");\n"
    )

    stage_safety = unit_dir / "formal_safety"
    stage_cover = unit_dir / "formal_cover"
    stage_safety.mkdir(parents=True, exist_ok=True)
    stage_cover.mkdir(parents=True, exist_ok=True)

    bmc_formal, bmc_hdrs = collect_unit_formal(
        vtop_rtl, unit, include_cover=False, top_only=True, stage_dir=stage_safety
    )
    cover_formal, cover_hdrs = collect_unit_formal(
        vtop_rtl, unit, include_cover=True, top_only=True, stage_dir=stage_cover
    )

    ok_b, log_b, t_b, ph_b = run_sby(
        unit_dir, "vtop_bmc", unit, "bmc", 8, [*rtl_files, *bmc_formal], slang_plugin,
        extra_files=bmc_hdrs, extra_binds=[tag_env_bind], engine="smtbmc bitwuzla",
    )
    if not ok_b:
        print(log_b[-4000:])
        raise RuntimeError("SBY bmc FAILED for DitDahA3VectorTop")

    ok_c, log_c, t_c, ph_c = run_sby(
        unit_dir, "vtop_cover", unit, "cover", 12, [*rtl_files, *cover_formal], slang_plugin,
        extra_files=cover_hdrs, extra_binds=[tag_env_bind], engine="smtbmc bitwuzla",
    )
    if not ok_c:
        print(log_c[-4000:])
        raise RuntimeError("SBY cover FAILED for DitDahA3VectorTop")

    safety_sv = vtop_rtl / "formal" / f"{unit}_Formal_Safety.sv"
    neg_labels = (
        "vtop_fault_blocks_lsu_launch",
        "vec_idx_overlap_lsu_illegal",
        "vec_vmvr_traps_on_vill",
        "vec_fp_traps_on_reserved_frm",
        "vec_perm_direct_ready_respects_vrf_grant",
        "vec_zvfbfmin_requires_ext_sew16_lmul_lt8",
    )
    neg_results: list[dict] = []
    for label in neg_labels:
        neg_dir = unit_dir / f"neg_{label}"
        neg_dir.mkdir(parents=True, exist_ok=True)
        mut_sv = neg_dir / safety_sv.name
        mutate_assert(safety_sv, label, mut_sv)
        mut_formal = [mut_sv if p.name == safety_sv.name else p for p in bmc_formal]
        ok_n, _, t_n, ph_n = run_sby(
            neg_dir, f"vtop_neg_{label}", unit, "bmc", 4, [*rtl_files, *mut_formal], slang_plugin,
            extra_files=bmc_hdrs, extra_binds=[tag_env_bind], engine="smtbmc bitwuzla", expect_pass=False,
        )
        if ok_n:
            raise RuntimeError(f"Negative control {label} for {unit} unexpectedly PASSED")
        neg_results.append({"mutation": label, "depth": 4, "bmc_s": round(t_n, 3), "phases": ph_n, "status": "CAUGHT"})

    rec = {
        "unit": unit,
        "rtl_gen_s": round(rtl_gen_s, 3),
        "bmc": {"mode": "bmc", "depth": 8, "engine": "smtbmc bitwuzla", "seconds": round(t_b, 3), "phases": ph_b, "status": "PASS (bounded)"},
        "cover": {"mode": "cover", "depth": 12, "engine": "smtbmc bitwuzla", "seconds": round(t_c, 3), "phases": ph_c, "status": "PASS"},
        "negative_controls": neg_results,
    }
    print(
        f"PASS formal {unit:20s} bmc={t_b:.2f}s (d=8) cover={t_c:.2f}s "
        f"neg_ctrl={len(neg_results)}/{len(neg_results)} CAUGHT"
    )
    return rec


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--output",
        type=Path,
        default=REPO_ROOT / "result" / "verify-formal-vector",
        help="Output directory for formal_vector_slang.json",
    )
    parser.add_argument(
        "--unit",
        action="append",
        default=[],
        help=f"Restrict run to named unit(s): {', '.join(ALL_UNITS)}",
    )
    args = parser.parse_args()

    selected = list(ALL_UNITS)
    if args.unit:
        wanted = set(args.unit)
        unknown = wanted - set(ALL_UNITS)
        if unknown:
            raise ValueError(f"Unknown vector formal unit(s): {sorted(unknown)}")
        selected = [u for u in ALL_UNITS if u in wanted]

    slang_plugin = os.environ.get("YOSYS_SLANG_PLUGIN", "")
    if not slang_plugin or not Path(slang_plugin).is_file():
        raise RuntimeError("YOSYS_SLANG_PLUGIN not set; source scripts/a3_env.sh first")

    t_total = time.monotonic()
    results: list[dict] = []
    with tempfile.TemporaryDirectory(prefix="ditdah-a3-vec-formal-") as tmp:
        work = Path(tmp)
        cfg_path = work / "vector_formal.json"
        cfg_path.write_text(json.dumps(VECTOR_FORMAL_CONFIG, indent=2) + "\n", encoding="utf-8")

        vtop_rtl: Path | None = None
        vtop_gen_s = 0.0
        if "DitDahA3VectorLsu" in selected or "DitDahA3VectorTop" in selected:
            vtop_rtl = work / "vtop_rtl"
            vtop_gen_s = build_rtl("DitDahA3VectorTop", cfg_path, vtop_rtl)

        for unit in selected:
            if unit == "DitDahA3VectorLsu":
                assert vtop_rtl is not None
                results.append(run_vlsu(work, vtop_rtl, vtop_gen_s, slang_plugin))
            elif unit == "DitDahA3VectorFp":
                results.append(run_vfp(work, cfg_path, slang_plugin))
            elif unit == "DitDahA3VectorTop":
                assert vtop_rtl is not None
                results.append(run_vtop(work, vtop_rtl, vtop_gen_s, slang_plugin))

    out_dir = args.output
    out_dir.mkdir(parents=True, exist_ok=True)
    out_path = out_dir / "formal_vector_slang.json"
    report = {
        "total_s": round(time.monotonic() - t_total, 3),
        "units": results,
    }
    out_path.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
    print(f"All vector formal checks passed ({report['total_s']:.2f}s) -> {out_path}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
