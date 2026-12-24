#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""Dual-instance constant-time (Zkt / Zvkt DIEL) formal verification via yosys-slang + SBY.

Proves data-independent execution latency (identical req_ready/resp_valid/commit_valid
timing across arbitrary secret data inputs when public opcode/control inputs match):
  - DitDahA3MulDiv:     Zkt MUL / MULH / MULHSU / MULHU / MULW (5 ops, unbounded)
  - DitDahA3VectorInt:  Zvkt integer / fixed-point / Zvbb DIEL ops (139 arch ops / 41 op IDs, unbounded)
  - DitDahA3VectorPerm: Zvkt mask / move / slide / gather DIEL ops (24 arch ops / 24 op IDs)
  - DitDahA3VectorFp:   Zvkt VectorFp standalone (all ops, unbounded) + vfslide1{up,down}.vf in VectorTop (2 arch ops)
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

# Complete Zvkt DIEL inventory (165 architectural opcodes, zero overlap with exempt opcodes):
#   - DitDahA3VectorInt (139 opcodes -> 41 internal op IDs):
#       ALU/shifts(25): 0..8
#       Carry/borrow(15): 11..14
#       Compare(20): 15..19
#       Merge/mv(6): 20..21
#       Ext(6): 22..24
#       Widening add/sub(16): 25..28
#       Narrowing shift(6): 29..30
#       Mul/MAC(29): 39..50
#       Zvbb(16): 53..62
#   - DitDahA3VectorPerm (24 opcodes -> 24 internal op IDs):
#       Mask logical(8): 0..7
#       Scalar/whole-reg moves(6): 15..20
#       Slides(6): 21..26 (rs1 exempt on 21, 23)
#       Gathers(4): 27..30 (rs1/vs1 index exempt on 27, 28, 30)
#   - DitDahA3VectorFp slide1 in VectorTop (2 opcodes):
#       vfslide1up.vf (funct6=0x0e, funct3=5), vfslide1down.vf (funct6=0x0f, funct3=5)
INT_DIEL_OP_IDS = (
    list(range(0, 9))
    + list(range(11, 31))
    + list(range(39, 51))
    + list(range(53, 63))
)
INT_DIEL_ARCH_COUNT = 139

PERM_FIXED_OP_IDS = list(range(0, 8)) + list(range(15, 21))
PERM_SLIDE_OP_IDS = list(range(21, 27))
PERM_GATHER_OP_IDS = [27, 28, 29, 30]
PERM_DIEL_OP_IDS = PERM_FIXED_OP_IDS + PERM_SLIDE_OP_IDS + PERM_GATHER_OP_IDS
PERM_DIEL_ARCH_COUNT = 24

FP_SLIDE_DIEL_ARCH_COUNT = 2
TOTAL_ZVKT_DIEL_ARCH_COUNT = INT_DIEL_ARCH_COUNT + PERM_DIEL_ARCH_COUNT + FP_SLIDE_DIEL_ARCH_COUNT

ALL_UNITS = (
    "DitDahA3MulDiv",
    "DitDahA3VectorInt",
    "DitDahA3VectorPerm",
    "DitDahA3VectorFp",
)

# Compact 1-lane VLEN=128 / DLEN=64 / memBits=64 config for Zkt/Zvkt unit elaboration.
# Keeps DitDahA3VectorPerm single-lane (addrBits=6, 2 words/reg) and DitDahA3VectorTop
# compact (4 queue entries, 1 FMA pipe) while passing DitDahA3Parameter.validateRtl().
ZKT_ZVKT_CONFIG = {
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
    "vectorDlen": 64,
    "vectorQueueEntries": 4,
    "vectorMemBits": 64,
    "vectorFmaPipes": 1,
    "enableZvfhmin": True,
    "enableZvfh": True,
    "enableZvfbfmin": True,
    "enableZvfbfwma": True,
    "enableZvbb": True,
    "enableZvkt": True,
    "enableSupervisor": False,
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
    "virtualAddressBits": 0,
    "l1ITlbEntries": 0,
    "l1DTlbEntries": 0,
    "l2TlbEntries": 0,
    "asidBits": 0,
    "vmidBits": 0,
    "enableSvinval": False,
    "enableSvpbmt": False,
    "enableSvnapot": False,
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
    "enableFormalLayers": False,
}


def parse_sby_timing(log_text: str) -> dict[str, int]:
    """Extract coarse SBY base/model/solve wall seconds from SBY log lines."""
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


def parse_module_ports(sv_path: Path, module_name: str | None = None) -> tuple[str, str, list[tuple[str, str, str]]]:
    """Parse (module_name, header, [(dir, width, port_name), ...]) from an elaborated SV file."""
    text = sv_path.read_text(encoding="utf-8")
    target = re.escape(module_name) if module_name else r"(\w+)"
    m = re.search(
        rf"(module\s+{target}\b(?:\s*#\s*\(.*?\))?\s*\((.*?)\);\s*)",
        text,
        re.DOTALL,
    )
    if not m:
        raise RuntimeError(f"Could not parse module {module_name or '<first>'} in {sv_path}")
    header = m.group(1)
    if module_name:
        mod_name = module_name
        port_list = m.group(2)
    else:
        mod_name = m.group(2)
        port_list = m.group(3)
    direction = ""
    width = ""
    ports: list[tuple[str, str, str]] = []
    for raw_item in port_list.split(","):
        item = re.sub(r"//.*", "", raw_item).strip()
        if not item:
            continue
        dm = re.match(
            r"^(input|output|inout)\b\s*(?:(?:wire|reg|logic)\b\s*)?(?:signed\b\s*)?(\[[^\]]+\])?\s*(\w+)$",
            item,
        )
        if dm:
            direction = dm.group(1)
            width = dm.group(2) or ""
            port_name = dm.group(3)
        else:
            nm = re.match(r"^(?:(\[[^\]]+\])\s*)?(\w+)$", item)
            if not nm:
                raise RuntimeError(f"Unparsed port item {item!r} in {mod_name} ({sv_path.name})")
            if nm.group(1):
                width = nm.group(1)
            port_name = nm.group(2)
        ports.append((direction, width, port_name))
    return mod_name, header, ports


def width_decl(width: str) -> str:
    return f"{width} " if width else ""


def format_instantiation(
    mod_name: str,
    inst_name: str,
    ports: list[tuple[str, str, str]],
    bindings: dict[str, str],
) -> str:
    """Emit named port connections, defaulting unbound inputs to '0 and leaving unbound outputs open."""
    conns: list[str] = []
    for direction, _width, port_name in ports:
        if port_name in bindings:
            conns.append(f"    .{port_name}({bindings[port_name]})")
        elif direction == "input":
            conns.append(f"    .{port_name}('0)")
    return f"  {mod_name} {inst_name} (\n" + ",\n".join(conns) + "\n  );\n"


def build_idle_stub(
    sv_path: Path,
    module_name: str,
    *,
    const_outputs: dict[str, str] | None = None,
    assert_no_req: bool = True,
) -> str:
    """Build a sound idle stub for an unused leaf execution unit, asserting !req_valid."""
    _, header, ports = parse_module_ports(sv_path, module_name)
    overrides = const_outputs or {}
    lines: list[str] = []
    for direction, _width, port_name in ports:
        if direction != "output":
            continue
        val = overrides.get(port_name, "'0")
        lines.append(f"  assign {port_name} = {val};")
    if assert_no_req:
        lines.append("  always @(posedge clock) if (!reset) assert(!req_valid);")
    return header + "\n".join(lines) + "\nendmodule\n"


def build_anyseq_sram_stub(sv_path: Path) -> str:
    """Build a sound (* anyseq *) wire read-data stub for a leaf VRF StorageArray SV module."""
    _, header, ports = parse_module_ports(sv_path)
    lines: list[str] = []
    for direction, width, port_name in ports:
        if direction != "output":
            continue
        lines.append(f"  (* anyseq *) wire {width_decl(width)}any_{port_name};")
        lines.append(f"  assign {port_name} = any_{port_name};")
    return header + "\n".join(lines) + "\nendmodule\n"


def mutate_assign(sv_path: Path, dst_path: Path, signal: str, leak_expr: str) -> None:
    """Inject a 1-bit secret-data-dependent timing leak into a module's assign statement."""
    text = sv_path.read_text(encoding="utf-8")
    pat = re.compile(rf"(assign\s+{re.escape(signal)}\s*=\s*)([^;]+)(;)", re.DOTALL)
    m = pat.search(text)
    if not m:
        raise RuntimeError(f"Could not locate `assign {signal} = ...;` in {sv_path}")
    mutated = pat.sub(rf"\g<1>(\g<2>) & ~({leak_expr})\g<3>", text, count=1)
    dst_path.write_text(mutated, encoding="utf-8")


def build_rtl(top: str, cfg_path: Path, out_dir: Path) -> float:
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
    )
    return time.monotonic() - t0


def run_sby(
    work: Path,
    tag: str,
    top: str,
    mode: str,
    depth: int,
    sv_paths: list[Path],
    wrapper_sv: str,
    slang_plugin: str,
    *,
    engine: str,
    expect_pass: bool = True,
) -> tuple[bool, str, float, dict[str, int]]:
    """Run one yosys-slang + SBY miter task and return (ok, log, elapsed_s, phases)."""
    task_dir = work / tag
    if task_dir.exists():
        shutil.rmtree(task_dir)
    task_dir.mkdir(parents=True, exist_ok=True)

    wrapper_path = task_dir / f"{top}.sv"
    wrapper_path.write_text(wrapper_sv, encoding="utf-8")

    all_sv = [*sv_paths, wrapper_path]
    read_names = " ".join(p.name for p in all_sv)
    files_block = "\n".join(str(p.resolve()) for p in all_sv)

    options = [f"mode {mode}", f"depth {depth}", "vcd off"]
    if mode == "prove" and expect_pass:
        options.append("expect pass")

    script_lines = [
        f"plugin -i {slang_plugin}",
        f"read_slang --single-unit --top {top} {read_names}",
        f"prep -flatten -top {top}",
    ]
    if mode in ("prove", "bmc"):
        script_lines.append("chformal -cover -remove")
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


# ---------------------------------------------------------------------------
# 1. Zkt MulDiv Dual-Instance Miter (MUL / MULH / MULHSU / MULHU / MULW)
# ---------------------------------------------------------------------------

def make_zkt_muldiv_wrapper(mdu_sv: Path) -> str:
    mod_name, _, ports = parse_module_ports(mdu_sv, "DitDahA3MulDiv")
    widths = {name: w for _, w, name in ports}
    rob_w = width_decl(widths["req_bits_robPtr"])
    pdst_w = width_decl(widths["req_bits_pdst"])

    shared = {
        "clock": "clock",
        "reset": "reset",
        "req_valid": "req_valid",
        "req_bits_funct3": "req_bits_funct3",
        "req_bits_isWord": "req_bits_isWord",
        "req_bits_robPtr": "req_bits_robPtr",
        "req_bits_pdst": "req_bits_pdst",
        "req_bits_writesRd": "req_bits_writesRd",
        "resp_ready": "resp_ready",
        "flush": "flush",
        "branchSquash": "branchSquash",
        "robHead": "robHead",
        "squashRobPtr": "squashRobPtr",
    }
    inst_a = format_instantiation(
        mod_name,
        "dut_a",
        ports,
        {
            **shared,
            "req_bits_op1": "a_op1",
            "req_bits_op2": "a_op2",
            "req_ready": "a_req_ready",
            "resp_valid": "a_resp_valid",
            "resp_bits_value": "a_value",
            "resp_bits_robPtr": "a_robPtr",
            "resp_bits_pdst": "a_pdst",
            "resp_bits_writesRd": "a_writesRd",
            "busy": "a_busy",
        },
    )
    inst_b = format_instantiation(
        mod_name,
        "dut_b",
        ports,
        {
            **shared,
            "req_bits_op1": "b_op1",
            "req_bits_op2": "b_op2",
            "req_ready": "b_req_ready",
            "resp_valid": "b_resp_valid",
            "resp_bits_value": "b_value",
            "resp_bits_robPtr": "b_robPtr",
            "resp_bits_pdst": "b_pdst",
            "resp_bits_writesRd": "b_writesRd",
            "busy": "b_busy",
        },
    )
    return f"""\
// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
module formal_zkt_muldiv(
  input logic clock,
  input logic reset,
  input logic req_valid,
  input logic [2:0] req_bits_funct3,
  input logic req_bits_isWord,
  input logic {rob_w}req_bits_robPtr,
  input logic {pdst_w}req_bits_pdst,
  input logic req_bits_writesRd,
  input logic resp_ready,
  input logic flush,
  input logic branchSquash,
  input logic {rob_w}robHead,
  input logic {rob_w}squashRobPtr,
  input logic [63:0] a_op1,
  input logic [63:0] a_op2,
  input logic [63:0] b_op1,
  input logic [63:0] b_op2
);

  // Zkt multiply subset: MUL(0,0), MULH(1,0), MULHSU(2,0), MULHU(3,0), MULW(0,1).
  wire is_zkt_mul = !req_bits_funct3[2] && (!req_bits_isWord || (req_bits_funct3 == 3'd0));

  wire a_req_ready, a_resp_valid, a_busy, a_writesRd;
  wire {rob_w}a_robPtr;
  wire {pdst_w}a_pdst;
  wire [63:0] a_value;

  wire b_req_ready, b_resp_valid, b_busy, b_writesRd;
  wire {rob_w}b_robPtr;
  wire {pdst_w}b_pdst;
  wire [63:0] b_value;

{inst_a}
{inst_b}
  reg f_init = 1'b1;
  reg [2:0] latched_f3;
  reg latched_word;
  reg data_differed;
  always @(posedge clock) begin
    f_init <= 1'b0;
    if (f_init) assume (reset);
    else assume (!reset);
    if (req_valid) assume (is_zkt_mul);

    if (reset) begin
      latched_f3 <= 3'd0;
      latched_word <= 1'b0;
      data_differed <= 1'b0;
    end else begin
      assert (a_req_ready == b_req_ready);
      assert (a_resp_valid == b_resp_valid);
      assert (a_busy == b_busy);
      if (a_resp_valid) begin
        assert (a_robPtr == b_robPtr);
        assert (a_pdst == b_pdst);
        assert (a_writesRd == b_writesRd);
      end
      if (req_valid && a_req_ready && !flush && !branchSquash) begin
        latched_f3 <= req_bits_funct3;
        latched_word <= req_bits_isWord;
        data_differed <= (a_op1 != b_op1) && (a_op2 != b_op2);
      end
      // Cover all 5 Zkt multiply ops plus backpressure stall with distinct secret operands.
      cover (a_resp_valid && !latched_word && (latched_f3 == 3'd0) && data_differed);
      cover (a_resp_valid && !latched_word && (latched_f3 == 3'd1) && data_differed);
      cover (a_resp_valid && !latched_word && (latched_f3 == 3'd2) && data_differed);
      cover (a_resp_valid && !latched_word && (latched_f3 == 3'd3) && data_differed);
      cover (a_resp_valid &&  latched_word && (latched_f3 == 3'd0) && data_differed);
      cover (a_resp_valid && !resp_ready && data_differed);
    end
  end
endmodule
"""


# ---------------------------------------------------------------------------
# 2. Zvkt VectorInt Dual-Instance Miter (139/139 DIEL architectural opcodes)
# ---------------------------------------------------------------------------

def make_zvkt_int_wrapper(int_sv: Path) -> str:
    mod_name, _, ports = parse_module_ports(int_sv, "DitDahA3VectorInt")
    op_cases = " || ".join(f"(req_bits_op == 7'd{op})" for op in INT_DIEL_OP_IDS)
    shared = {
        "clock": "clock",
        "reset": "reset",
        "flush": "flush",
        "req_valid": "req_valid",
        "req_bits_tag": "req_bits_tag",
        "req_bits_op": "req_bits_op",
        "req_bits_sew": "req_bits_sew",
        "req_bits_vxrm": "req_bits_vxrm",
        "req_bits_signed": "req_bits_signed",
        "req_bits_widening": "req_bits_widening",
        "req_bits_narrowing": "req_bits_narrowing",
        "req_bits_masked": "req_bits_masked",
        "req_bits_carryMask": "req_bits_carryMask",
        "req_bits_mask": "req_bits_mask",
        "req_bits_activeMask": "req_bits_activeMask",
        "resp_ready": "resp_ready",
    }
    inst_a = format_instantiation(
        mod_name,
        "dut_a",
        ports,
        {
            **shared,
            "req_bits_vs1": "a_vs1",
            "req_bits_vs2": "a_vs2",
            "req_bits_vs2Hi": "a_vs2Hi",
            "req_bits_vd": "a_vd",
            "req_ready": "a_req_ready",
            "resp_valid": "a_resp_valid",
            "resp_bits_tag": "a_tag",
        },
    )
    inst_b = format_instantiation(
        mod_name,
        "dut_b",
        ports,
        {
            **shared,
            "req_bits_vs1": "b_vs1",
            "req_bits_vs2": "b_vs2",
            "req_bits_vs2Hi": "b_vs2Hi",
            "req_bits_vd": "b_vd",
            "req_ready": "b_req_ready",
            "resp_valid": "b_resp_valid",
            "resp_bits_tag": "b_tag",
        },
    )
    return f"""\
// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
module formal_zvkt_vector_int(
  input logic clock,
  input logic reset,
  input logic flush,
  input logic req_valid,
  input logic [3:0] req_bits_tag,
  input logic [6:0] req_bits_op,
  input logic [1:0] req_bits_sew,
  input logic [1:0] req_bits_vxrm,
  input logic req_bits_signed,
  input logic req_bits_widening,
  input logic req_bits_narrowing,
  input logic req_bits_masked,
  input logic req_bits_carryMask,
  input logic [7:0] req_bits_mask,
  input logic [7:0] req_bits_activeMask,
  input logic resp_ready,
  input logic [63:0] a_vs1,
  input logic [63:0] a_vs2,
  input logic [63:0] a_vs2Hi,
  input logic [63:0] a_vd,
  input logic [63:0] b_vs1,
  input logic [63:0] b_vs2,
  input logic [63:0] b_vs2Hi,
  input logic [63:0] b_vd
);

  wire is_diel_op = {op_cases};

  wire a_req_ready, a_resp_valid;
  wire [3:0] a_tag;
  wire b_req_ready, b_resp_valid;
  wire [3:0] b_tag;

{inst_a}
{inst_b}
  reg f_init = 1'b1;
  reg [6:0] latched_op;
  reg data_differed;
  always @(posedge clock) begin
    f_init <= 1'b0;
    if (f_init) assume (reset);
    else assume (!reset);
    if (req_valid) assume (is_diel_op);

    if (reset) begin
      latched_op <= 7'd0;
      data_differed <= 1'b0;
    end else begin
      assert (a_req_ready == b_req_ready);
      assert (a_resp_valid == b_resp_valid);
      if (a_resp_valid) assert (a_tag == b_tag);
      if (req_valid && a_req_ready && !flush) begin
        latched_op <= req_bits_op;
        data_differed <= (a_vs1 != b_vs1) || (a_vs2 != b_vs2);
      end
      // Cover ALU, widening add, Mul/MAC, and Zvbb with distinct secret operands.
      cover (a_resp_valid && (latched_op == 7'd0) && data_differed);
      cover (a_resp_valid && (latched_op == 7'd25) && data_differed);
      cover (a_resp_valid && (latched_op == 7'd39) && data_differed);
      cover (a_resp_valid && (latched_op == 7'd57) && data_differed);
    end
  end
endmodule
"""


# ---------------------------------------------------------------------------
# 3. Zvkt VectorPerm Dual-Instance Miter (24/24 DIEL architectural opcodes)
# ---------------------------------------------------------------------------

def make_zvkt_perm_wrapper(perm_sv: Path, op_ids: list[int], max_vl: int | None = None) -> str:
    mod_name, _, ports = parse_module_ports(perm_sv, "DitDahA3VectorPerm")
    widths = {name: w for _, w, name in ports}
    tag_w = width_decl(widths["req_bits_tag"])
    op_cases = " || ".join(f"(req_bits_op == 6'd{op})" for op in op_ids)
    vl_assume = f"      assume (req_bits_vl <= 8'd{max_vl});\n" if max_vl is not None else ""

    shared = {
        "clock": "clock",
        "reset": "reset",
        "flush": "flush",
        "req_valid": "req_valid",
        "req_bits_tag": "req_bits_tag",
        "req_bits_op": "req_bits_op",
        "req_bits_sew": "req_bits_sew",
        "req_bits_lmul": "req_bits_lmul",
        "req_bits_frm": "req_bits_frm",
        "req_bits_widening": "req_bits_widening",
        "req_bits_ordered": "req_bits_ordered",
        "req_bits_masked": "req_bits_masked",
        "req_bits_ta": "req_bits_ta",
        "req_bits_ma": "req_bits_ma",
        "req_bits_vl": "req_bits_vl",
        "req_bits_vstart": "req_bits_vstart",
        "req_bits_vs1": "req_bits_vs1",
        "req_bits_vs2": "req_bits_vs2",
        "req_bits_vd": "req_bits_vd",
        "req_bits_v0Mask": "req_bits_v0Mask",
        "resp_ready": "resp_ready",
        "vrfRead_0_req_ready": "vrfRead_req_ready",
        "vrfRead_0_resp_valid": "vrfRead_resp_valid",
        "vrfWrite_0_req_ready": "vrfWrite_req_ready",
    }
    inst_a = format_instantiation(
        mod_name,
        "dut_a",
        ports,
        {
            **shared,
            "req_bits_scalar": "a_scalar",
            "req_ready": "a_req_ready",
            "resp_valid": "a_resp_valid",
            "resp_bits_tag": "a_tag",
            "vrfRead_0_req_valid": "a_rd_req_valid",
            "vrfRead_0_req_bits_addr": "a_rd_addr",
            "vrfRead_0_resp_ready": "a_rd_resp_ready",
            "vrfRead_0_resp_bits_data": "a_vrf_rdata",
            "vrfWrite_0_req_valid": "a_wr_req_valid",
            "vrfWrite_0_req_bits_addr": "a_wr_addr",
            "vrfWrite_0_req_bits_byteMask": "a_wr_bm",
        },
    )
    inst_b = format_instantiation(
        mod_name,
        "dut_b",
        ports,
        {
            **shared,
            "req_bits_scalar": "b_scalar",
            "req_ready": "b_req_ready",
            "resp_valid": "b_resp_valid",
            "resp_bits_tag": "b_tag",
            "vrfRead_0_req_valid": "b_rd_req_valid",
            "vrfRead_0_req_bits_addr": "b_rd_addr",
            "vrfRead_0_resp_ready": "b_rd_resp_ready",
            "vrfRead_0_resp_bits_data": "b_vrf_rdata_eff",
            "vrfWrite_0_req_valid": "b_wr_req_valid",
            "vrfWrite_0_req_bits_addr": "b_wr_addr",
            "vrfWrite_0_req_bits_byteMask": "b_wr_bm",
        },
    )
    return f"""\
// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
module formal_zvkt_vector_perm(
  input logic clock,
  input logic reset,
  input logic flush,
  input logic req_valid,
  input logic {tag_w}req_bits_tag,
  input logic [5:0] req_bits_op,
  input logic [1:0] req_bits_sew,
  input logic [2:0] req_bits_lmul,
  input logic [2:0] req_bits_frm,
  input logic req_bits_widening,
  input logic req_bits_ordered,
  input logic req_bits_masked,
  input logic req_bits_ta,
  input logic req_bits_ma,
  input logic [7:0] req_bits_vl,
  input logic [6:0] req_bits_vstart,
  input logic [4:0] req_bits_vs1,
  input logic [4:0] req_bits_vs2,
  input logic [4:0] req_bits_vd,
  input logic [127:0] req_bits_v0Mask,
  input logic resp_ready,
  input logic vrfRead_req_ready,
  input logic vrfRead_resp_valid,
  input logic vrfWrite_req_ready,
  input logic [63:0] a_scalar,
  input logic [63:0] b_scalar,
  input logic [63:0] a_vrf_rdata,
  input logic [63:0] b_vrf_rdata
);

  wire is_diel_op = {op_cases};
  // RVV Zvkt control-operand exemptions (scalar offset/index on slide/gather .vx):
  wire scalar_is_ctrl = (req_bits_op == 6'd21) || (req_bits_op == 6'd23) || (req_bits_op == 6'd28);

  wire a_req_ready, a_resp_valid;
  wire {tag_w}a_tag;
  wire a_rd_req_valid, a_rd_resp_ready, a_wr_req_valid;
  wire [5:0] a_rd_addr, a_wr_addr;
  wire [7:0] a_wr_bm;

  wire b_req_ready, b_resp_valid;
  wire {tag_w}b_tag;
  wire b_rd_req_valid, b_rd_resp_ready, b_wr_req_valid;
  wire [5:0] b_rd_addr, b_wr_addr;
  wire [7:0] b_wr_bm;

  // Module-boundary tracker for VRF read responses & gather vs1 index reads.
  reg [5:0] latched_op;
  reg [4:0] latched_vs1;
  reg [2:0] latched_lmul;
  reg [5:0] last_rd_addr;
  reg rd_pending;

  wire [6:0] vs1_base_addr = {{1'b0, latched_vs1, 1'b0}};
  wire [6:0] lmul_words = (latched_lmul == 3'd1) ? 7'd4 :
                          (latched_lmul == 3'd2) ? 7'd8 :
                          (latched_lmul == 3'd3) ? 7'd16 : 7'd2;
  wire is_gather_vv = (latched_op == 6'd27) || (latched_op == 6'd30);
  wire [6:0] idx_words = (latched_op == 6'd30) ? ((lmul_words < 7'd8) ? (lmul_words << 1) : 7'd16) : lmul_words;
  wire gather_idx_read = is_gather_vv && ({{1'b0, last_rd_addr}} >= vs1_base_addr)
                                      && ({{1'b0, last_rd_addr}} < (vs1_base_addr + idx_words));
  wire [63:0] b_vrf_rdata_eff = gather_idx_read ? a_vrf_rdata : b_vrf_rdata;

{inst_a}
{inst_b}
  reg f_init = 1'b1;
  always @(posedge clock) begin
    f_init <= 1'b0;
    if (f_init) assume (reset);
    else assume (!reset);

    if (req_valid) begin
      assume (is_diel_op);
      assume (req_bits_vstart == 7'd0);
{vl_assume}      if (scalar_is_ctrl) assume (a_scalar == b_scalar);
      if ((req_bits_op == 6'd27) || (req_bits_op == 6'd30)) begin
        assume (req_bits_lmul <= 3'd3 || req_bits_lmul >= 3'd5);
        if (req_bits_lmul == 3'd1) assume (req_bits_vs1[0] == 1'b0);
        if (req_bits_lmul == 3'd2) assume (req_bits_vs1[1:0] == 2'b0);
        if (req_bits_lmul == 3'd3) assume (req_bits_vs1[2:0] == 3'b0);
        if (req_bits_op == 6'd30) assume (req_bits_vs1 <= 5'd24);
      end
    end

    if (reset) begin
      latched_op <= 6'd0;
      latched_vs1 <= 5'd0;
      latched_lmul <= 3'd0;
      last_rd_addr <= 6'd0;
      rd_pending <= 1'b0;
    end else begin
      assume (!vrfRead_resp_valid || rd_pending);
      if (req_valid && a_req_ready && !flush) begin
        latched_op <= req_bits_op;
        latched_vs1 <= req_bits_vs1;
        latched_lmul <= req_bits_lmul;
      end
      if (flush) begin
        rd_pending <= 1'b0;
      end else if (a_rd_req_valid && vrfRead_req_ready) begin
        rd_pending <= 1'b1;
        last_rd_addr <= a_rd_addr;
      end else if (vrfRead_resp_valid && a_rd_resp_ready) begin
        rd_pending <= 1'b0;
      end

      assert (a_req_ready == b_req_ready);
      assert (a_resp_valid == b_resp_valid);
      assert (a_rd_req_valid == b_rd_req_valid);
      assert (a_rd_resp_ready == b_rd_resp_ready);
      assert (a_wr_req_valid == b_wr_req_valid);
      if (a_resp_valid) assert (a_tag == b_tag);
      if (a_rd_req_valid) assert (a_rd_addr == b_rd_addr);
      if (a_wr_req_valid) begin
        assert (a_wr_addr == b_wr_addr);
        assert (a_wr_bm == b_wr_bm);
      end
      cover (a_wr_req_valid && (latched_op == 6'd0));
      cover (a_resp_valid && (latched_op == 6'd15));
      cover (a_resp_valid && (latched_op == 6'd17));
      cover (a_resp_valid && (latched_op == 6'd25) && (a_scalar != b_scalar));
      cover (a_resp_valid && (latched_op == 6'd27));
    end
  end
endmodule
"""


# ---------------------------------------------------------------------------
# 4. Zvkt VectorFp Standalone + VectorTop vfslide1{up,down}.vf Dual Miters
# ---------------------------------------------------------------------------

def make_zvkt_vfp_wrapper(vfp_sv: Path) -> str:
    mod_name, _, ports = parse_module_ports(vfp_sv, "DitDahA3VectorFp")
    shared = {
        "clock": "clock",
        "reset": "reset",
        "flush": "flush",
        "req_valid": "req_valid",
        "req_bits_tag": "req_bits_tag",
        "req_bits_op": "req_bits_op",
        "req_bits_sew": "req_bits_sew",
        "req_bits_frm": "req_bits_frm",
        "req_bits_widening": "req_bits_widening",
        "req_bits_narrowing": "req_bits_narrowing",
        "req_bits_masked": "req_bits_masked",
        "req_bits_mask": "req_bits_mask",
        "req_bits_elemActive": "req_bits_elemActive",
        "req_bits_byteMask": "req_bits_byteMask",
        "req_bits_byteMaskHi": "req_bits_byteMaskHi",
        "resp_ready": "resp_ready",
    }
    inst_a = format_instantiation(
        mod_name,
        "dut_a",
        ports,
        {
            **shared,
            "req_bits_vs1": "a_vs1",
            "req_bits_vs2": "a_vs2",
            "req_bits_vs2Hi": "a_vs2Hi",
            "req_bits_vd": "a_vd",
            "req_ready": "a_req_ready",
            "resp_valid": "a_resp_valid",
            "resp_bits_tag": "a_tag",
        },
    )
    inst_b = format_instantiation(
        mod_name,
        "dut_b",
        ports,
        {
            **shared,
            "req_bits_vs1": "b_vs1",
            "req_bits_vs2": "b_vs2",
            "req_bits_vs2Hi": "b_vs2Hi",
            "req_bits_vd": "b_vd",
            "req_ready": "b_req_ready",
            "resp_valid": "b_resp_valid",
            "resp_bits_tag": "b_tag",
        },
    )
    return f"""\
// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
module formal_zvkt_vector_fp(
  input logic clock,
  input logic reset,
  input logic flush,
  input logic req_valid,
  input logic [3:0] req_bits_tag,
  input logic [5:0] req_bits_op,
  input logic [1:0] req_bits_sew,
  input logic [2:0] req_bits_frm,
  input logic req_bits_widening,
  input logic req_bits_narrowing,
  input logic req_bits_masked,
  input logic [3:0] req_bits_mask,
  input logic [3:0] req_bits_elemActive,
  input logic [7:0] req_bits_byteMask,
  input logic [7:0] req_bits_byteMaskHi,
  input logic resp_ready,
  input logic [63:0] a_vs1,
  input logic [63:0] a_vs2,
  input logic [63:0] a_vs2Hi,
  input logic [63:0] a_vd,
  input logic [63:0] b_vs1,
  input logic [63:0] b_vs2,
  input logic [63:0] b_vs2Hi,
  input logic [63:0] b_vd
);

  wire a_req_ready, a_resp_valid;
  wire [3:0] a_tag;
  wire b_req_ready, b_resp_valid;
  wire [3:0] b_tag;

{inst_a}
{inst_b}
  reg f_init = 1'b1;
  reg [5:0] latched_op;
  reg data_differed;
  always @(posedge clock) begin
    f_init <= 1'b0;
    if (f_init) assume (reset);
    else assume (!reset);
    if (req_valid) assume (req_bits_op <= 6'd43);

    if (reset) begin
      latched_op <= 6'd0;
      data_differed <= 1'b0;
    end else begin
      assert (a_req_ready == b_req_ready);
      assert (a_resp_valid == b_resp_valid);
      if (a_resp_valid) assert (a_tag == b_tag);
      if (req_valid && a_req_ready && !flush) begin
        latched_op <= req_bits_op;
        data_differed <= (a_vs1 != b_vs1) || (a_vs2 != b_vs2);
      end
      // Cover MoveBits (used by vfslide1), Merge, streaming FMA Add, and CvtXuF.
      cover (a_resp_valid && (latched_op == 6'd40) && data_differed);
      cover (a_resp_valid && (latched_op == 6'd39) && data_differed);
      cover (a_resp_valid && (latched_op == 6'd0) && data_differed);
      cover (a_resp_valid && (latched_op == 6'd31) && data_differed);
    end
  end
endmodule
"""


def make_zvkt_fpslide_wrapper(vtop_sv: Path) -> str:
    mod_name, _, ports = parse_module_ports(vtop_sv, "DitDahA3VectorTop")
    widths = {name: w for _, w, name in ports}
    tag_w = width_decl(widths["dispatch_bits_tag"])

    shared = {
        "clock": "clock",
        "reset": "reset",
        "flush": "flush",
        "storeAllowed": "1'b1",
        "dispatch_valid": "dispatch_valid",
        "dispatch_bits_tag": "tag",
        "dispatch_bits_instruction": "insn",
        "dispatch_bits_pc": "64'h80000000",
        "dispatch_bits_csr_vstart": "7'd0",
        "dispatch_bits_csr_vxsat": "1'b0",
        "dispatch_bits_csr_vxrm": "2'd0",
        "dispatch_bits_csr_vl": "vl",
        "dispatch_bits_csr_vtype": "vtype",
        "dispatch_bits_csr_vlenb": "16'd16",
        "dispatch_bits_csr_vsState": "2'd3",
        "dispatch_bits_csr_fsState": "2'd3",
        "dispatch_bits_csr_fflags": "5'd0",
        "dispatch_bits_csr_vectorEnabled": "1'b1",
        "dispatch_bits_csr_fpEnabled": "1'b1",
        "dispatch_bits_csr_frm": "frm",
        "dispatch_bits_privilege": "2'd3",
        "commit_ready": "commit_ready",
    }
    inst_a = format_instantiation(
        mod_name,
        "dut_a",
        ports,
        {
            **shared,
            "dispatch_bits_scalar1": "a_s1",
            "dispatch_bits_scalar2": "a_s2",
            "dispatch_bits_fpScalar": "a_fpScalar",
            "idle": "a_idle",
            "dispatch_ready": "a_disp_ready",
            "commit_valid": "a_comm_valid",
            "commit_bits_tag": "a_comm_tag",
            "commit_bits_fault": "a_fault",
        },
    )
    inst_b = format_instantiation(
        mod_name,
        "dut_b",
        ports,
        {
            **shared,
            "dispatch_bits_scalar1": "b_s1",
            "dispatch_bits_scalar2": "b_s2",
            "dispatch_bits_fpScalar": "b_fpScalar",
            "idle": "b_idle",
            "dispatch_ready": "b_disp_ready",
            "commit_valid": "b_comm_valid",
            "commit_bits_tag": "b_comm_tag",
            "commit_bits_fault": "b_fault",
        },
    )
    return f"""\
// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
module formal_zvkt_fpslide(
  input logic clock,
  input logic reset,
  input logic flush,
  input logic dispatch_valid,
  input logic {tag_w}tag,
  input logic is_down,
  input logic [4:0] vd,
  input logic [4:0] vs2,
  input logic [4:0] rs1,
  input logic vm,
  input logic [7:0] vl,
  input logic [2:0] sew,
  input logic [2:0] lmul,
  input logic ta,
  input logic ma,
  input logic [2:0] frm,
  input logic commit_ready,
  input logic [63:0] a_fpScalar,
  input logic [63:0] b_fpScalar,
  input logic [63:0] a_s1,
  input logic [63:0] b_s1,
  input logic [63:0] a_s2,
  input logic [63:0] b_s2
);

  // Encoding for vfslide1up.vf (funct6=0x0e, funct3=5) and vfslide1down.vf (funct6=0x0f, funct3=5).
  wire [5:0] f6 = is_down ? 6'h0f : 6'h0e;
  wire [31:0] insn = {{f6, vm, vs2, rs1, 3'd5, vd, 7'h57}};
  wire [63:0] vtype = {{56'd0, ma, ta, sew, lmul}};

  wire a_idle, a_disp_ready, a_comm_valid, a_fault;
  wire {tag_w}a_comm_tag;
  wire b_idle, b_disp_ready, b_comm_valid, b_fault;
  wire {tag_w}b_comm_tag;

{inst_a}
{inst_b}
  reg f_init = 1'b1;
  reg latched_down;
  reg [7:0] latched_vl;
  reg scalar_differed;
  always @(posedge clock) begin
    f_init <= 1'b0;
    if (f_init) assume (reset);
    else assume (!reset);

    assume ((sew == 3'd1) || (sew == 3'd2) || (sew == 3'd3));
    assume (lmul == 3'd0);
    assume (frm <= 3'd4);
    assume (vl <= 8'd2);

    if (reset) begin
      latched_down <= 1'b0;
      latched_vl <= 8'd0;
      scalar_differed <= 1'b0;
    end else begin
      assert (a_idle == b_idle);
      assert (a_disp_ready == b_disp_ready);
      assert (a_comm_valid == b_comm_valid);
      if (a_comm_valid) begin
        assert (a_fault == b_fault);
        assert (a_comm_tag == b_comm_tag);
      end
      if (dispatch_valid && a_disp_ready && !flush) begin
        latched_down <= is_down;
        latched_vl <= vl;
        scalar_differed <= (a_fpScalar != b_fpScalar);
      end
      // Cover both vfslide1up.vf and vfslide1down.vf committing with vl >= 1 and distinct FP scalars.
      cover (a_comm_valid && !a_fault && !latched_down && (latched_vl >= 8'd1) && scalar_differed);
      cover (a_comm_valid && !a_fault &&  latched_down && (latched_vl >= 8'd1) && scalar_differed);
    end
  end
endmodule
"""


def run_zkt_muldiv(work: Path, cfg_path: Path, slang_plugin: str) -> dict:
    unit = "DitDahA3MulDiv"
    unit_dir = work / unit
    rtl_dir = unit_dir / "rtl"
    t_gen = build_rtl(unit, cfg_path, rtl_dir)
    mdu_sv = rtl_dir / f"{unit}.sv"
    wrap = make_zkt_muldiv_wrapper(mdu_sv)

    ok_p, log_p, t_p, ph_p = run_sby(
        unit_dir, "zkt_muldiv_prove", "formal_zkt_muldiv", "prove", 10, [mdu_sv], wrap, slang_plugin,
        engine="abc pdr",
    )
    if not ok_p:
        print(log_p[-4000:])
        raise RuntimeError("Zkt MulDiv prove FAILED")

    ok_c, log_c, t_c, ph_c = run_sby(
        unit_dir, "zkt_muldiv_cover", "formal_zkt_muldiv", "cover", 8, [mdu_sv], wrap, slang_plugin,
        engine="smtbmc bitwuzla",
    )
    if not ok_c:
        print(log_c[-4000:])
        raise RuntimeError("Zkt MulDiv cover FAILED")

    mut_sv = unit_dir / f"mut_{unit}.sv"
    mutate_assign(mdu_sv, mut_sv, "resp_valid", "req_bits_op1[0]")
    ok_n, _, t_n, ph_n = run_sby(
        unit_dir, "zkt_muldiv_neg", "formal_zkt_muldiv", "bmc", 4, [mut_sv], wrap, slang_plugin,
        engine="smtbmc bitwuzla", expect_pass=False,
    )
    if ok_n:
        raise RuntimeError("Zkt MulDiv negative control unexpectedly PASSED")

    print(f"PASS zkt  {unit:20s} prove={t_p:.2f}s (unbounded, 5 ops) cover={t_c:.2f}s neg=CAUGHT ({t_n:.2f}s)")
    return {
        "unit": unit,
        "extension": "Zkt",
        "opcodes_proved": 5,
        "rtl_gen_s": round(t_gen, 3),
        "tasks": [
            {"tag": "zkt_muldiv_prove", "mode": "prove", "depth": 10, "engine": "abc pdr", "seconds": round(t_p, 3), "phases": ph_p, "status": "PASS (unbounded)"},
            {"tag": "zkt_muldiv_cover", "mode": "cover", "depth": 8, "engine": "smtbmc bitwuzla", "seconds": round(t_c, 3), "phases": ph_c, "status": "PASS"},
            {"tag": "zkt_muldiv_neg", "mode": "bmc", "depth": 4, "engine": "smtbmc bitwuzla", "seconds": round(t_n, 3), "phases": ph_n, "status": "CAUGHT"},
        ],
    }


def run_zvkt_int(work: Path, cfg_path: Path, slang_plugin: str) -> dict:
    unit = "DitDahA3VectorInt"
    unit_dir = work / unit
    rtl_dir = unit_dir / "rtl"
    t_gen = build_rtl(unit, cfg_path, rtl_dir)
    int_sv = rtl_dir / f"{unit}.sv"
    wrap = make_zvkt_int_wrapper(int_sv)

    ok_p, log_p, t_p, ph_p = run_sby(
        unit_dir, "zvkt_int_prove", "formal_zvkt_vector_int", "prove", 8, [int_sv], wrap, slang_plugin,
        engine="abc pdr",
    )
    if not ok_p:
        print(log_p[-4000:])
        raise RuntimeError("Zvkt VectorInt prove FAILED")

    ok_c, log_c, t_c, ph_c = run_sby(
        unit_dir, "zvkt_int_cover", "formal_zvkt_vector_int", "cover", 8, [int_sv], wrap, slang_plugin,
        engine="smtbmc bitwuzla",
    )
    if not ok_c:
        print(log_c[-4000:])
        raise RuntimeError("Zvkt VectorInt cover FAILED")

    mut_sv = unit_dir / f"mut_{unit}.sv"
    mutate_assign(int_sv, mut_sv, "resp_valid", "req_bits_vs1[0]")
    ok_n, _, t_n, ph_n = run_sby(
        unit_dir, "zvkt_int_neg", "formal_zvkt_vector_int", "bmc", 6, [mut_sv], wrap, slang_plugin,
        engine="smtbmc bitwuzla", expect_pass=False,
    )
    if ok_n:
        raise RuntimeError("Zvkt VectorInt negative control unexpectedly PASSED")

    print(
        f"PASS zvkt {unit:20s} prove={t_p:.2f}s (unbounded, {INT_DIEL_ARCH_COUNT} ops) "
        f"cover={t_c:.2f}s neg=CAUGHT ({t_n:.2f}s)"
    )
    return {
        "unit": unit,
        "extension": "Zvkt",
        "opcodes_proved": INT_DIEL_ARCH_COUNT,
        "internal_op_ids": len(INT_DIEL_OP_IDS),
        "rtl_gen_s": round(t_gen, 3),
        "tasks": [
            {"tag": "zvkt_int_prove", "mode": "prove", "depth": 8, "engine": "abc pdr", "seconds": round(t_p, 3), "phases": ph_p, "status": "PASS (unbounded)"},
            {"tag": "zvkt_int_cover", "mode": "cover", "depth": 8, "engine": "smtbmc bitwuzla", "seconds": round(t_c, 3), "phases": ph_c, "status": "PASS"},
            {"tag": "zvkt_int_neg", "mode": "bmc", "depth": 6, "engine": "smtbmc bitwuzla", "seconds": round(t_n, 3), "phases": ph_n, "status": "CAUGHT"},
        ],
    }


def run_zvkt_perm(work: Path, vtop_rtl: Path, rtl_gen_s: float, slang_plugin: str) -> dict:
    unit = "DitDahA3VectorPerm"
    unit_dir = work / unit
    unit_dir.mkdir(parents=True, exist_ok=True)
    perm_sv = vtop_rtl / f"{unit}.sv"

    fixed_wrap = make_zvkt_perm_wrapper(perm_sv, PERM_FIXED_OP_IDS)
    slide_u_wrap = make_zvkt_perm_wrapper(perm_sv, PERM_SLIDE_OP_IDS, max_vl=8)
    slide_b_wrap = make_zvkt_perm_wrapper(perm_sv, PERM_SLIDE_OP_IDS)
    gather_wrap = make_zvkt_perm_wrapper(perm_sv, PERM_GATHER_OP_IDS)
    all_wrap = make_zvkt_perm_wrapper(perm_sv, PERM_DIEL_OP_IDS)

    tasks_out: list[dict] = []
    specs = [
        ("zvkt_perm_fixed_prove", "prove", 10, fixed_wrap, "abc pdr", "PASS (unbounded)"),
        ("zvkt_perm_slide_prove", "prove", 10, slide_u_wrap, "abc pdr", "PASS (unbounded, vl<=8)"),
        ("zvkt_perm_slide_bmc", "bmc", 20, slide_b_wrap, "smtbmc bitwuzla", "PASS (bounded)"),
        ("zvkt_perm_gather_bmc", "bmc", 20, gather_wrap, "smtbmc bitwuzla", "PASS (bounded)"),
        ("zvkt_perm_cover", "cover", 14, all_wrap, "smtbmc bitwuzla", "PASS"),
    ]
    for tag, mode, depth, wrap, engine, status_label in specs:
        ok, log, dt, ph = run_sby(
            unit_dir, tag, "formal_zvkt_vector_perm", mode, depth, [perm_sv], wrap, slang_plugin,
            engine=engine,
        )
        if not ok:
            print(log[-4000:])
            raise RuntimeError(f"Zvkt VectorPerm task {tag} FAILED")
        tasks_out.append({
            "tag": tag, "mode": mode, "depth": depth, "engine": engine,
            "seconds": round(dt, 3), "phases": ph, "status": status_label,
        })

    mut_sv = unit_dir / f"mut_{unit}.sv"
    mutate_assign(perm_sv, mut_sv, "resp_valid", "req_bits_scalar[0]")
    ok_n, _, t_n, ph_n = run_sby(
        unit_dir, "zvkt_perm_neg", "formal_zvkt_vector_perm", "bmc", 10, [mut_sv], all_wrap, slang_plugin,
        engine="smtbmc bitwuzla", expect_pass=False,
    )
    if ok_n:
        raise RuntimeError("Zvkt VectorPerm negative control unexpectedly PASSED")
    tasks_out.append({
        "tag": "zvkt_perm_neg", "mode": "bmc", "depth": 10, "engine": "smtbmc bitwuzla",
        "seconds": round(t_n, 3), "phases": ph_n, "status": "CAUGHT",
    })

    total_t = sum(item["seconds"] for item in tasks_out)
    print(
        f"PASS zvkt {unit:20s} total={total_t:.2f}s ({PERM_DIEL_ARCH_COUNT} ops, 2 prove + 2 bmc + cover) "
        f"neg=CAUGHT ({t_n:.2f}s)"
    )
    return {
        "unit": unit,
        "extension": "Zvkt",
        "opcodes_proved": PERM_DIEL_ARCH_COUNT,
        "rtl_gen_s": round(rtl_gen_s, 3),
        "tasks": tasks_out,
    }


def run_zvkt_fp(work: Path, vtop_rtl: Path, rtl_gen_s: float, slang_plugin: str) -> dict:
    """Verify standalone DitDahA3VectorFp DIEL + end-to-end vfslide1{up,down}.vf in VectorTop."""
    unit = "DitDahA3VectorFp"
    unit_dir = work / unit
    unit_dir.mkdir(parents=True, exist_ok=True)
    tasks_out: list[dict] = []

    # Part A: Standalone DitDahA3VectorFp dual-instance miter (unmodified FPU RTL;
    # opt_clean strips unobserved datapaths while keeping full FPU control FSM intact).
    vfp_sv = vtop_rtl / "DitDahA3VectorFp.sv"
    fpu_sv = vtop_rtl / "DitDahA3VectorFpu.sv"
    flib_sv = vtop_rtl / "DitDahA3FloatLibrary.sv"
    vfp_svs = [vfp_sv, fpu_sv, flib_sv]
    vfp_wrap = make_zvkt_vfp_wrapper(vfp_sv)

    ok_p, log_p, t_p, ph_p = run_sby(
        unit_dir, "zvkt_vfp_prove", "formal_zvkt_vector_fp", "prove", 12, vfp_svs, vfp_wrap, slang_plugin,
        engine="abc pdr",
    )
    if not ok_p:
        print(log_p[-4000:])
        raise RuntimeError("Zvkt VectorFp standalone prove FAILED")
    tasks_out.append({
        "tag": "zvkt_vfp_prove", "mode": "prove", "depth": 12, "engine": "abc pdr",
        "seconds": round(t_p, 3), "phases": ph_p, "status": "PASS (unbounded)",
    })

    ok_c, log_c, t_c, ph_c = run_sby(
        unit_dir, "zvkt_vfp_cover", "formal_zvkt_vector_fp", "cover", 10, vfp_svs, vfp_wrap, slang_plugin,
        engine="smtbmc bitwuzla",
    )
    if not ok_c:
        print(log_c[-4000:])
        raise RuntimeError("Zvkt VectorFp standalone cover FAILED")
    tasks_out.append({
        "tag": "zvkt_vfp_cover", "mode": "cover", "depth": 10, "engine": "smtbmc bitwuzla",
        "seconds": round(t_c, 3), "phases": ph_c, "status": "PASS",
    })

    mut_fpu = unit_dir / "mut_DitDahA3VectorFpu.sv"
    mutate_assign(fpu_sv, mut_fpu, "resp_valid", "req_bits_vs1[0]")
    ok_n1, _, t_n1, ph_n1 = run_sby(
        unit_dir, "zvkt_vfp_neg", "formal_zvkt_vector_fp", "bmc", 6, [vfp_sv, mut_fpu, flib_sv],
        vfp_wrap, slang_plugin, engine="smtbmc bitwuzla", expect_pass=False,
    )
    if ok_n1:
        raise RuntimeError("Zvkt VectorFp standalone negative control unexpectedly PASSED")
    tasks_out.append({
        "tag": "zvkt_vfp_neg", "mode": "bmc", "depth": 6, "engine": "smtbmc bitwuzla",
        "seconds": round(t_n1, 3), "phases": ph_n1, "status": "CAUGHT",
    })

    # Part B: End-to-end vfslide1up.vf / vfslide1down.vf dual-instance miter in DitDahA3VectorTop
    # using real VectorTop + VectorVrf + VectorFp + VectorFpu and sound idle stubs for unused units.
    stub_dir = unit_dir / "fpslide_stubs"
    stub_dir.mkdir(parents=True, exist_ok=True)
    int_stub = stub_dir / "DitDahA3VectorInt.sv"
    int_stub.write_text(
        build_idle_stub(vtop_rtl / "DitDahA3VectorInt.sv", "DitDahA3VectorInt", const_outputs={"req_ready": "1'b1"}),
        encoding="utf-8",
    )
    perm_stub = stub_dir / "DitDahA3VectorPerm.sv"
    perm_stub.write_text(
        build_idle_stub(
            vtop_rtl / "DitDahA3VectorPerm.sv",
            "DitDahA3VectorPerm",
            const_outputs={"req_ready": "1'b1", "readIdle": "1'b1", "vrfRead_0_resp_ready": "1'b1", "fpRedResp_ready": "1'b1"},
        ),
        encoding="utf-8",
    )
    lsu_stub = stub_dir / "DitDahA3VectorLsu.sv"
    lsu_stub.write_text(
        build_idle_stub(
            vtop_rtl / "DitDahA3VectorLsu.sv",
            "DitDahA3VectorLsu",
            const_outputs={
                "req_ready": "1'b1",
                "vrfRead_0_resp_ready": "1'b1",
                "wideMem_response_ready": "1'b1",
                "slowMem_response_ready": "1'b1",
            },
        ),
        encoding="utf-8",
    )
    stub_map: dict[str, Path] = {
        int_stub.name: int_stub,
        perm_stub.name: perm_stub,
        lsu_stub.name: lsu_stub,
    }
    for vrf_mem in sorted(vtop_rtl.glob("vrf_*.sv")):
        dst = stub_dir / vrf_mem.name
        dst.write_text(build_anyseq_sram_stub(vrf_mem), encoding="utf-8")
        stub_map[vrf_mem.name] = dst

    vtop_sv = vtop_rtl / "DitDahA3VectorTop.sv"
    fpslide_svs: list[Path] = []
    for raw in (vtop_rtl / "filelist.f").read_text(encoding="utf-8").splitlines():
        name = raw.strip()
        if not name:
            continue
        fpslide_svs.append(stub_map.get(name, vtop_rtl / name))
    fpslide_wrap = make_zvkt_fpslide_wrapper(vtop_sv)

    ok_sb, log_sb, t_sb, ph_sb = run_sby(
        unit_dir, "zvkt_fpslide_bmc", "formal_zvkt_fpslide", "bmc", 20, fpslide_svs, fpslide_wrap, slang_plugin,
        engine="smtbmc bitwuzla",
    )
    if not ok_sb:
        print(log_sb[-4000:])
        raise RuntimeError("Zvkt vfslide1 BMC FAILED")
    tasks_out.append({
        "tag": "zvkt_fpslide_bmc", "mode": "bmc", "depth": 20, "engine": "smtbmc bitwuzla",
        "seconds": round(t_sb, 3), "phases": ph_sb, "status": "PASS (bounded)",
    })

    ok_sc, log_sc, t_sc, ph_sc = run_sby(
        unit_dir, "zvkt_fpslide_cover", "formal_zvkt_fpslide", "cover", 18, fpslide_svs, fpslide_wrap, slang_plugin,
        engine="smtbmc bitwuzla",
    )
    if not ok_sc:
        print(log_sc[-4000:])
        raise RuntimeError("Zvkt vfslide1 cover FAILED")
    tasks_out.append({
        "tag": "zvkt_fpslide_cover", "mode": "cover", "depth": 18, "engine": "smtbmc bitwuzla",
        "seconds": round(t_sc, 3), "phases": ph_sc, "status": "PASS",
    })

    mut_vtop = unit_dir / "mut_DitDahA3VectorTop.sv"
    mutate_assign(vtop_sv, mut_vtop, "commit_valid", "dispatch_bits_fpScalar[0]")
    mut_fpslide_svs = [mut_vtop if p.name == vtop_sv.name else p for p in fpslide_svs]
    ok_n2, _, t_n2, ph_n2 = run_sby(
        unit_dir, "zvkt_fpslide_neg", "formal_zvkt_fpslide", "bmc", 18, mut_fpslide_svs,
        fpslide_wrap, slang_plugin, engine="smtbmc bitwuzla", expect_pass=False,
    )
    if ok_n2:
        raise RuntimeError("Zvkt vfslide1 negative control unexpectedly PASSED")
    tasks_out.append({
        "tag": "zvkt_fpslide_neg", "mode": "bmc", "depth": 18, "engine": "smtbmc bitwuzla",
        "seconds": round(t_n2, 3), "phases": ph_n2, "status": "CAUGHT",
    })

    print(
        f"PASS zvkt {unit:20s} fp_prove={t_p:.2f}s (unbounded) fpslide_bmc={t_sb:.2f}s (d=20, 2 ops) "
        f"neg=2/2 CAUGHT"
    )
    return {
        "unit": unit,
        "extension": "Zvkt",
        "opcodes_proved": FP_SLIDE_DIEL_ARCH_COUNT,
        "rtl_gen_s": round(rtl_gen_s, 3),
        "tasks": tasks_out,
    }


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--output",
        type=Path,
        default=REPO_ROOT / "result" / "verify-formal-zkt",
        help="Output directory for formal_zkt_zvkt.json",
    )
    parser.add_argument(
        "--unit",
        action="append",
        default=[],
        help=f"Restrict run to named unit(s): {', '.join(ALL_UNITS)}",
    )
    args = parser.parse_args()

    assert TOTAL_ZVKT_DIEL_ARCH_COUNT == 165

    selected = list(ALL_UNITS)
    if args.unit:
        wanted = set(args.unit)
        unknown = wanted - set(ALL_UNITS)
        if unknown:
            raise ValueError(f"Unknown Zkt/Zvkt unit(s): {sorted(unknown)}")
        selected = [u for u in ALL_UNITS if u in wanted]

    slang_plugin = os.environ.get("YOSYS_SLANG_PLUGIN", "")
    if not slang_plugin or not Path(slang_plugin).is_file():
        raise RuntimeError("YOSYS_SLANG_PLUGIN not set; source scripts/a3_env.sh first")

    t_total = time.monotonic()
    results: list[dict] = []
    with tempfile.TemporaryDirectory(prefix="ditdah-a3-zkt-zvkt-") as tmp:
        work = Path(tmp)
        cfg_path = work / "zkt_zvkt.json"
        cfg_path.write_text(json.dumps(ZKT_ZVKT_CONFIG, indent=2) + "\n", encoding="utf-8")

        vtop_rtl: Path | None = None
        vtop_gen_s = 0.0
        if "DitDahA3VectorPerm" in selected or "DitDahA3VectorFp" in selected:
            vtop_rtl = work / "vtop_rtl"
            vtop_gen_s = build_rtl("DitDahA3VectorTop", cfg_path, vtop_rtl)

        for unit in selected:
            if unit == "DitDahA3MulDiv":
                results.append(run_zkt_muldiv(work, cfg_path, slang_plugin))
            elif unit == "DitDahA3VectorInt":
                results.append(run_zvkt_int(work, cfg_path, slang_plugin))
            elif unit == "DitDahA3VectorPerm":
                assert vtop_rtl is not None
                results.append(run_zvkt_perm(work, vtop_rtl, vtop_gen_s, slang_plugin))
            elif unit == "DitDahA3VectorFp":
                assert vtop_rtl is not None
                results.append(run_zvkt_fp(work, vtop_rtl, vtop_gen_s, slang_plugin))

    zvkt_total = sum(r["opcodes_proved"] for r in results if r["extension"] == "Zvkt")
    out_dir = args.output
    out_dir.mkdir(parents=True, exist_ok=True)
    out_path = out_dir / "formal_zkt_zvkt.json"
    report = {
        "total_s": round(time.monotonic() - t_total, 3),
        "zvkt_diel_opcodes_proved": zvkt_total,
        "zvkt_diel_opcodes_target": TOTAL_ZVKT_DIEL_ARCH_COUNT,
        "units": results,
    }
    out_path.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
    print(f"All Zkt/Zvkt constant-time formal checks passed ({report['total_s']:.2f}s) -> {out_path}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
