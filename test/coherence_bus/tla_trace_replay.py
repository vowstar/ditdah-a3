#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""TLA+ exhaustive protocol verification, buggy-model negative controls, and
trace-driven detached-bus RTL replay (DitDah-A3 CHI-E Crossbar and Ring)
with embedded Formal/Safety SVA assertions compiled under Verilator --assert.
"""

from __future__ import annotations

import argparse
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile
from time import monotonic

REPO_ROOT = Path(__file__).resolve().parent.parent.parent
TLA_DIR = REPO_ROOT / "formal" / "tla"
sys.path.insert(0, str(Path(__file__).resolve().parent))
from detached_fabric import (  # noqa: E402
    compile_verilator_with_sva,
    elaborate_detached_chi_fabric,
)


def resolve_java() -> str:
    for env_key in ("JAVA_BIN", "DITDAH_JAVA"):
        v = os.environ.get(env_key)
        if v and Path(v).is_file():
            return v
    java_home = os.environ.get("JAVA_HOME") or os.environ.get("DITDAH_JDK_HOME")
    if java_home:
        cand = Path(java_home) / "bin" / "java"
        if cand.is_file():
            return str(cand)
    found = shutil.which("java")
    if found:
        return found
    raise RuntimeError("Java runtime not found; set JAVA_BIN or JAVA_HOME or add java to PATH")


def resolve_tlc_jar() -> Path:
    for env_key in ("TLC_JAR", "TLA2TOOLS_JAR"):
        v = os.environ.get(env_key)
        if v and Path(v).is_file():
            return Path(v).resolve()
    candidates = [
        Path(tempfile.gettempdir()) / "tla2tools" / "tla2tools.jar",
        Path("/usr/share/java/tla2tools.jar"),
        Path("/usr/local/share/tla2tools/tla2tools.jar"),
        REPO_ROOT / "result" / "tla2tools" / "tla2tools.jar",
    ]
    for c in candidates:
        if c.is_file():
            return c.resolve()
    raise RuntimeError("tla2tools.jar not found; set TLC_JAR to its path")


def run_tlc(
    tla_path: Path,
    cfg_path: Path,
    meta_dir: Path,
    *,
    workers: str = "4",
    extra_args: list[str] | None = None,
    timeout_s: int = 360,
) -> dict:
    java = resolve_java()
    jar = resolve_tlc_jar()
    meta_dir.mkdir(parents=True, exist_ok=True)
    cmd = [
        java, "-XX:+UseParallelGC", "-Xmx4g",
        "-cp", str(jar), "tlc2.TLC",
        "-noGenerateSpecTE",
        "-cleanup",
        "-workers", workers,
        "-metadir", str(meta_dir),
        "-config", str(cfg_path),
    ]
    if extra_args:
        cmd.extend(extra_args)
    cmd.append(str(tla_path))
    t0 = monotonic()
    proc = subprocess.run(cmd, capture_output=True, text=True, timeout=timeout_s, cwd=tla_path.parent)
    wall = round(monotonic() - t0, 3)
    out = proc.stdout + "\n" + proc.stderr

    m_states = re.findall(r"(\d+)\s+states generated,\s+(\d+)\s+distinct states found", out)
    gen_states = int(m_states[-1][0]) if m_states else 0
    dist_states = int(m_states[-1][1]) if m_states else 0
    m_depth = re.findall(r"The depth of the complete state graph search is (\d+)\.", out)
    diameter = int(m_depth[-1]) if m_depth else 0
    passed = proc.returncode == 0 and "Model checking completed. No error has been found." in out
    err_lines = [ln.strip() for ln in out.splitlines() if ln.strip().startswith("Error:")]
    return {
        "returncode": proc.returncode,
        "passed": passed,
        "states_generated": gen_states,
        "distinct_states": dist_states,
        "diameter": diameter,
        "wall_s": wall,
        "errors": err_lines[:5],
        "output": out,
    }


def run_negative_controls(work_dir: Path, workers: str = "4") -> list[dict]:
    """Inject deliberate protocol bugs into temporary copies of ChiCoherence.tla
    and assert TLC catches every single one.
    """
    neg_dir = work_dir / "negative_controls"
    if neg_dir.exists():
        shutil.rmtree(neg_dir)
    neg_dir.mkdir(parents=True)

    chi_src = (TLA_DIR / "ChiCoherence.tla").read_text(encoding="utf-8")
    chi_cfg = (TLA_DIR / "ChiCoherence.cfg").read_text(encoding="utf-8")
    chi_safety_cfg = re.sub(r"PROPERTIES\s+NoStuckTxn", "", chi_cfg)

    cases = [
        (
            "chi_skip_readunique_snoop",
            chi_src,
            chi_safety_cfg,
            "ChiCoherence",
            r'     ELSE IF op \\in \{"ReadShared", "ReadUnique"\} THEN\n       IF otherSharers # \{\} THEN',
            '     ELSE IF op \\in {"ReadShared", "ReadUnique"} THEN\n       IF (op = "ReadShared" /\\ otherSharers # {}) THEN',
            (
                "Error: Invariant SWMR is violated.",
                "Error: Invariant DataConsistency is violated.",
                "Error: Invariant DirConsistency is violated.",
            ),
        ),
        (
            "chi_sysco_block_rni_req",
            chi_src,
            chi_cfg,
            "ChiCoherence",
            r"  /\\ snpQ = <<>> /\\ rspQ = <<>> /\\ datQ = <<>>\n  /\\ hnSyscoAck' = FALSE",
            "  /\\ reqQ = <<>> /\\ snpQ = <<>> /\\ rspQ = <<>> /\\ datQ = <<>>\n  /\\ hnSyscoAck' = FALSE",
            (
                "Error: Deadlock reached.",
                "Error: Temporal properties were violated.",
                "Error: Temporal property NoStuckTxn was violated.",
            ),
        ),
    ]

    results: list[dict] = []
    for name, src, cfg, mod, pat, repl, expected_tokens in cases:
        mut_src, count = re.subn(pat, lambda _m: repl, src, count=1)
        if count != 1:
            raise RuntimeError(f"Negative control mutation failed to match for {name}")
        if name == "chi_sysco_block_rni_req":
            mut_src, c2 = re.subn(
                r"allow == IF isRnf THEN AnyRnfSyscoReq ELSE \(AnyRnfSyscoReq \\/ ~hnSyscoAck\)",
                "allow == AnyRnfSyscoReq",
                mut_src,
                count=1,
            )
            if c2 != 1:
                raise RuntimeError(f"Secondary mutation failed for {name}")

        cdir = neg_dir / name
        cdir.mkdir(parents=True)
        tla_f = cdir / f"{mod}.tla"
        cfg_f = cdir / f"{mod}.cfg"
        tla_f.write_text(mut_src, encoding="utf-8")
        cfg_f.write_text(cfg, encoding="utf-8")
        res = run_tlc(tla_f, cfg_f, cdir / "meta", workers=workers, extra_args=["-lncheck", "final"])
        caught = (not res["passed"]) and any(tok in res["output"] for tok in expected_tokens)
        if not caught:
            raise AssertionError(
                f"Negative control {name} was NOT caught by TLC! rc={res['returncode']} errors={res['errors']}"
            )
        results.append({
            "name": name,
            "caught": True,
            "wall_s": res["wall_s"],
            "distinct_states": res["distinct_states"],
            "errors": res["errors"],
        })
    return results


def _parse_tlc_state_trace(text: str) -> list[dict]:
    """Parse TLC BFS counterexample (State N: <Action>) OR -simulate traces."""
    steps: list[dict] = []
    state_blocks = re.split(r"(?=^State \d+: <)", text, flags=re.M)
    for blk in state_blocks:
        hm = re.match(r"^State (\d+): <([^>]+)>", blk.strip())
        if not hm:
            continue
        state_num = int(hm.group(1))
        header = hm.group(2)
        act_str = header.split(" line ")[0].strip()
        arch = {}
        am = re.search(r"archMem\s*=\s*\[([^\]]+)\]", blk)
        if am:
            for km in re.finditer(r"(a\d+)\s*\|->\s*(\d+)", am.group(1)):
                arch[km.group(1)] = int(km.group(2))
        steps.append({"state": state_num, "action": act_str, "archMem": arch})
    if steps:
        return steps
    sim_blocks = re.split(r"(?=^\\\* <)", text, flags=re.M)
    for blk in sim_blocks:
        hm = re.match(r"^\\\* <([^>]+)>\s*\nSTATE_(\d+)\s*==", blk.strip())
        if not hm:
            continue
        act_str = hm.group(1).split(" line ")[0].strip()
        state_num = int(hm.group(2))
        arch = {}
        am = re.search(r"archMem\s*=\s*\[([^\]]+)\]", blk)
        if am:
            for km in re.finditer(r"(a\d+)\s*\|->\s*(\d+)", am.group(1)):
                arch[km.group(1)] = int(km.group(2))
        steps.append({"state": state_num, "action": act_str, "archMem": arch})
    return steps


def _parse_chi_actions(steps: list[dict]) -> list[dict]:
    """Translate raw ChiCoherence TLC actions into replayable detached-bus commands."""
    cmds: list[dict] = []
    for st in steps:
        act = st["action"]
        arch = st["archMem"]
        m = re.match(r"^(\w+)\((.*)\)$", act)
        if not m:
            continue
        op = m.group(1)
        raw_args = [a.strip().strip('"') for a in m.group(2).split(",")]
        if op == "RnfLocalStore" and len(raw_args) == 3:
            cmds.append({"op": "RNF_LOCAL_STORE", "node": raw_args[0], "addr": raw_args[1], "val": int(raw_args[2]), "arch": arch})
        elif op == "RnfIssueReadShared" and len(raw_args) == 2:
            cmds.append({"op": "RNF_READ_SHARED", "node": raw_args[0], "addr": raw_args[1], "val": 0, "arch": arch})
        elif op == "RnfIssueReadUnique" and len(raw_args) == 2:
            cmds.append({"op": "RNF_READ_UNIQUE", "node": raw_args[0], "addr": raw_args[1], "val": 0, "arch": arch})
        elif op == "RnfIssueMakeUnique" and len(raw_args) == 3:
            cmds.append({"op": "RNF_MAKE_UNIQUE", "node": raw_args[0], "addr": raw_args[1], "val": int(raw_args[2]), "arch": arch})
        elif op == "RnfIssueWriteBackFull" and len(raw_args) == 2:
            cmds.append({"op": "RNF_WB_FULL", "node": raw_args[0], "addr": raw_args[1], "val": 0, "arch": arch})
        elif op == "RnfIssueEvict" and len(raw_args) == 2:
            cmds.append({"op": "RNF_EVICT", "node": raw_args[0], "addr": raw_args[1], "val": 0, "arch": arch})
        elif op == "RniIssueReadNoSnp" and len(raw_args) == 1:
            cmds.append({"op": "RNI_READ_NOSNP", "node": "dma", "addr": raw_args[0], "val": 0, "arch": arch})
        elif op == "RniIssueWriteNoSnpFull" and len(raw_args) == 2:
            cmds.append({"op": "RNI_WRITE_NOSNP", "node": "dma", "addr": raw_args[0], "val": int(raw_args[1]), "arch": arch})
        elif op == "RnfSyscoDisconnectReq" and len(raw_args) == 1:
            cmds.append({"op": "RNF_SYSCO_DISCONN", "node": raw_args[0], "addr": "a0", "val": 0, "arch": arch})
        elif op == "RnfSyscoReconnectReq" and len(raw_args) == 1:
            cmds.append({"op": "RNF_SYSCO_RECONN", "node": raw_args[0], "addr": "a0", "val": 0, "arch": arch})
    return cmds


def extract_cover_trace(
    mod_name: str,
    tla_src_path: Path,
    cfg_src_path: Path,
    cover_name: str,
    cover_expr: str,
    work_dir: Path,
    workers: str = "4",
) -> list[dict]:
    """Use TLC BFS with negated cover invariant to find a shortest concrete witness trace."""
    cdir = work_dir / f"cover_{cover_name}"
    if cdir.exists():
        shutil.rmtree(cdir)
    cdir.mkdir(parents=True)
    src = tla_src_path.read_text(encoding="utf-8")
    inv_name = f"CoverNeg_{cover_name}"
    marker = "============================================================================="
    if marker not in src:
        raise RuntimeError(f"Missing TLA+ module footer marker in {tla_src_path}")
    src_aug = src.replace(marker, f"\n{inv_name} == ~({cover_expr})\n\n{marker}", 1)
    cfg = cfg_src_path.read_text(encoding="utf-8")
    cfg = re.sub(r"PROPERTIES\s+\S+", "", cfg)
    cfg += f"\nINVARIANT {inv_name}\n"
    tla_f = cdir / f"{mod_name}.tla"
    cfg_f = cdir / f"{mod_name}.cfg"
    tla_f.write_text(src_aug, encoding="utf-8")
    cfg_f.write_text(cfg, encoding="utf-8")
    res = run_tlc(tla_f, cfg_f, cdir / "meta", workers=workers)
    if res["passed"]:
        raise AssertionError(f"Cover target {cover_name} was NOT reachable in {mod_name}!")
    steps = _parse_tlc_state_trace(res["output"])
    if not steps:
        raise AssertionError(f"Failed to parse TLC witness trace for {cover_name}")
    return steps


def extract_simulate_traces(
    mod_name: str,
    tla_src_path: Path,
    cfg_src_path: Path,
    work_dir: Path,
    *,
    num_traces: int = 8,
    depth: int = 40,
    seed: int = 20261216,
) -> list[tuple[str, list[dict]]]:
    """Use TLC -simulate to dump diverse random protocol execution traces."""
    sdir = work_dir / f"sim_{mod_name}"
    if sdir.exists():
        shutil.rmtree(sdir)
    sdir.mkdir(parents=True)
    tla_f = sdir / f"{mod_name}.tla"
    cfg_f = sdir / f"{mod_name}.cfg"
    shutil.copy2(tla_src_path, tla_f)
    cfg = re.sub(r"PROPERTIES\s+\S+", "", cfg_src_path.read_text(encoding="utf-8"))
    cfg_f.write_text(cfg, encoding="utf-8")
    dump_prefix = sdir / "trace"
    res = run_tlc(
        tla_f,
        cfg_f,
        sdir / "meta",
        workers="1",
        extra_args=["-seed", str(seed), "-depth", str(depth), "-simulate", f"file={dump_prefix},num={num_traces}"],
    )
    if res["returncode"] != 0:
        raise AssertionError(f"TLC -simulate failed on {mod_name}: rc={res['returncode']} errors={res['errors']}")
    traces: list[tuple[str, list[dict]]] = []
    for p in sorted(sdir.glob("trace_*")):
        steps = _parse_tlc_state_trace(p.read_text(encoding="utf-8"))
        if len(steps) >= 4:
            traces.append((f"sim_{p.name}", steps))
    return traces


def extract_all_traces(work_dir: Path, workers: str = "4") -> list[dict]:
    """Extract targeted cover-state traces + -simulate traces for ChiCoherence."""
    chi_tla = TLA_DIR / "ChiCoherence.tla"
    chi_cfg = TLA_DIR / "ChiCoherence.cfg"

    chi_covers = [
        ("dct_shared_dirty", 'poc.dctHit /\\ poc.fwdState = "CompSD_PD"'),
        ("dct_unique_dirty", 'poc.dctHit /\\ poc.fwdState = "CompUD_PD"'),
        ("dir_backinv_dirty", 'poc.backInv /\\ poc.snpDataDirty'),
        ("wb_snoop_cancel", '\\E r \\in RNF : rnfTxn[r].op = "WriteBackFull" /\\ rnfTxn[r].wbCancelled'),
        ("evict_snoop_race", '\\E r \\in RNF : rnfTxn[r].op = "Evict" /\\ poc.state = "SNP_WAIT"'),
        ("sysco_all_disconn_rni_dma", '~hnSyscoAck /\\ rniTxn.op = "WriteNoSnpFull"'),
        ("sysco_partial_disconn", '~syscoAck["r0"] /\\ syscoAck["r1"] /\\ rnfState["r1"]["a0"] # "I"'),
    ]
    chi_traces: list[dict] = []
    for cname, expr in chi_covers:
        steps = extract_cover_trace("ChiCoherence", chi_tla, chi_cfg, cname, expr, work_dir / "chi_traces", workers=workers)
        cmds = _parse_chi_actions(steps)
        if cname == "sysco_all_disconn_rni_dma":
            cmds.append({"op": "RNI_READ_NOSNP", "node": "dma", "addr": cmds[-1]["addr"], "val": 0, "arch": steps[-1]["archMem"]})
            cmds.append({"op": "RNF_SYSCO_RECONN", "node": "r0", "addr": "a0", "val": 0, "arch": steps[-1]["archMem"]})
            cmds.append({"op": "RNF_READ_SHARED", "node": "r0", "addr": cmds[-2]["addr"], "val": 0, "arch": steps[-1]["archMem"]})
        elif cname == "wb_snoop_cancel":
            wb_cmd = next((c for c in reversed(cmds) if c["op"] == "RNF_WB_FULL"), None)
            if wb_cmd is not None:
                peer = "r1" if wb_cmd["node"] == "r0" else "r0"
                cmds.append({"op": "RNF_READ_UNIQUE", "node": peer, "addr": wb_cmd["addr"], "val": 0, "arch": steps[-1]["archMem"]})
        elif cname == "evict_snoop_race":
            ev_cmd = next((c for c in reversed(cmds) if c["op"] == "RNF_EVICT"), None)
            if ev_cmd is not None:
                peer = "r1" if ev_cmd["node"] == "r0" else "r0"
                cmds.append({"op": "RNF_READ_UNIQUE", "node": peer, "addr": ev_cmd["addr"], "val": 0, "arch": steps[-1]["archMem"]})
        chi_traces.append({"name": f"cover_{cname}", "commands": cmds, "tlc_steps": len(steps)})

    for sname, steps in extract_simulate_traces("ChiCoherence", chi_tla, chi_cfg, work_dir / "chi_traces", num_traces=8, depth=45):
        cmds = _parse_chi_actions(steps)
        if cmds:
            chi_traces.append({"name": sname, "commands": cmds, "tlc_steps": len(steps)})

    return chi_traces


def _chi_replay_cpp(top_name: str) -> str:
    return f"""// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
// Detached-bus single-cycle Verilator replay driver for {top_name} (Formal/Safety --assert).
#include <array>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <deque>
#include <fstream>
#include <map>
#include <sstream>
#include <string>
#include <vector>
#include "V{top_name}.h"
#include "verilated.h"

static constexpr uint64_t ADDR_A0 = 0x00000000ULL;
static constexpr uint64_t ADDR_A1 = 0x00000100ULL; // Same HN-F dir set 0 (dirEntries=4 -> stride 0x100) to force back-invalidation!

enum class CState {{ I, SC, UC, UD, SD }};

struct CacheLine {{
    CState st = CState::I;
    uint64_t val = 0;
}};

struct RnfPendingSnp {{
    bool active = false;
    uint8_t op = 0;
    uint64_t addr = 0;
    bool inv = false;
    bool retToSrc = false;
    int delay = 0;
    bool hit = false;
    bool dirty = false;
    uint64_t data = 0;
    int datBeat = 0;
    bool datSent = false;
    bool rspSent = false;
}};

struct RnfModel {{
    int id = 0;
    std::map<uint64_t, CacheLine> cache;
    bool syscoReq = true;
    uint8_t nextTxn = 1;
    // Active demand request
    bool reqBusy = false;
    bool reqSent = false;
    uint8_t reqOp = 0;
    uint8_t reqTxn = 0;
    uint64_t reqAddr = 0;
    uint64_t reqWbVal = 0;
    bool reqWbNeedDat = false;
    bool reqWbCancelled = false;
    int reqWbBeat = 0;
    bool reqGotRsp = false;
    int reqRdBeats = 0;
    uint64_t reqRdVal = 0;
    bool reqRdDirty = false;
    bool reqRdExcl = false;
    bool reqWaitingComplete = false;
    RnfPendingSnp snp;
}};

struct AxiRdJob {{
    uint64_t addr;
    uint8_t id;
    uint8_t len;
    uint8_t beat;
    int delay;
}};

struct ReplayCmd {{
    std::string op;
    int node; // 0=r0, 1=r1, 2=dma
    uint64_t addr;
    uint64_t val;
}};

static uint32_t g_rng = 0xA1C0FFEEu;
static uint32_t rng_next() {{
    g_rng ^= g_rng << 13;
    g_rng ^= g_rng >> 17;
    g_rng ^= g_rng << 5;
    return g_rng;
}}

static void fill_256(VlWide<8>& dst, uint64_t v) {{
    for (int i = 0; i < 8; ++i) dst[i] = (i & 1) ? static_cast<uint32_t>(v >> 32) : static_cast<uint32_t>(v & 0xffffffffULL);
}}

static uint64_t read_256(const VlWide<8>& src) {{
    return static_cast<uint64_t>(src[0]) | (static_cast<uint64_t>(src[1]) << 32);
}}

int main(int argc, char** argv) {{
    Verilated::commandArgs(argc, argv);
    if (argc < 2) {{
        std::fprintf(stderr, "Usage: %s <traces.txt> [seed]\\n", argv[0]);
        return 2;
    }}
    if (argc >= 3) g_rng = static_cast<uint32_t>(std::strtoul(argv[2], nullptr, 0)) | 1u;

    std::ifstream tf(argv[1]);
    if (!tf) {{ std::fprintf(stderr, "Cannot open %s\\n", argv[1]); return 2; }}

    struct Trace {{ std::string name; std::vector<ReplayCmd> cmds; }};
    std::vector<Trace> traces;
    std::string line;
    while (std::getline(tf, line)) {{
        if (line.empty()) continue;
        std::istringstream iss(line);
        std::string tok;
        iss >> tok;
        if (tok == "TRACE") {{
            std::string name; iss >> name;
            traces.push_back({{name, {{}}}});
        }} else if (tok == "CMD" && !traces.empty()) {{
            std::string op, node_s, addr_s;
            uint64_t val = 0;
            iss >> op >> node_s >> addr_s >> val;
            int n = (node_s == "r0") ? 0 : (node_s == "r1") ? 1 : 2;
            uint64_t a = (addr_s == "a1") ? ADDR_A1 : ADDR_A0;
            traces.back().cmds.push_back({{op, n, a, val}});
        }}
    }}

    auto* dut = new V{top_name};
    uint64_t total_cmds = 0;
    uint64_t total_cycles = 0;
    uint64_t total_snoops = 0;
    uint64_t total_overlaps = 0;

    for (const auto& tr : traces) {{
        // Reset DUT cleanly before every trace
        dut->reset = 1;
        dut->rnf0_linkEnable = 1;
        dut->rnf1_linkEnable = 1;
        dut->rnf0_syscoReqIn = 1;
        dut->rnf1_syscoReqIn = 1;
        dut->rni0_txEnable = 1;
        dut->snf0_txEnable = 1;
        dut->rnf0_cluster_req_valid = 0;
        dut->rnf1_cluster_req_valid = 0;
        dut->rnf0_cluster_snp_ready = 0;
        dut->rnf1_cluster_snp_ready = 0;
        dut->rnf0_cluster_rspOut_valid = 0;
        dut->rnf1_cluster_rspOut_valid = 0;
        dut->rnf0_cluster_datOut_valid = 0;
        dut->rnf1_cluster_datOut_valid = 0;
        dut->rnf0_cluster_rspIn_ready = 1;
        dut->rnf1_cluster_rspIn_ready = 1;
        dut->rnf0_cluster_datIn_ready = 1;
        dut->rnf1_cluster_datIn_ready = 1;
        dut->rni0_dmaAxi_aw_valid = 0;
        dut->rni0_dmaAxi_w_valid = 0;
        dut->rni0_dmaAxi_b_ready = 1;
        dut->rni0_dmaAxi_ar_valid = 0;
        dut->rni0_dmaAxi_r_ready = 1;
        dut->snf0_axi_ar_ready = 0;
        dut->snf0_axi_aw_ready = 0;
        dut->snf0_axi_w_ready = 0;
        dut->snf0_axi_r_valid = 0;
        dut->snf0_axi_b_valid = 0;

        for (int i = 0; i < 12; ++i) {{
            dut->clock = 0; dut->eval();
            dut->clock = 1; dut->eval();
        }}
        dut->reset = 0;

        std::array<RnfModel, 2> rnfs;
        rnfs[0].id = 0; rnfs[1].id = 1;
        std::map<uint64_t, uint64_t> dram;
        std::map<uint64_t, uint64_t> arch;
        dram[ADDR_A0] = 0; dram[ADDR_A1] = 0;
        arch[ADDR_A0] = 0; arch[ADDR_A1] = 0;

        // SN-F AXI4 adversarial slave state
        std::vector<AxiRdJob> snf_rds;
        bool snf_wr_act = false, snf_b_pend = false;
        uint64_t snf_wr_addr = 0;
        uint8_t snf_wr_id = 0, snf_wr_len = 0, snf_wr_beat = 0, snf_b_id = 0;

        // RN-I AXI4 master state
        bool rni_busy = false, rni_is_wr = false, rni_aw_sent = false, rni_ar_sent = false;
        int rni_w_beat = 0, rni_r_beat = 0;
        uint64_t rni_addr = 0, rni_val = 0, rni_rd_val = 0;
        uint8_t rni_id = 1;
        bool rni_coherent = false;

        auto step_cycle = [&]() {{
            total_cycles++;
            // Check wire-level SYSCOREQ disconnect contract: never snoop a disconnected RN-F!
            if (!dut->rnf0_mon_txSyscoReq && !dut->rnf0_mon_txSyscoAck && dut->rnf0_mon_rxSnp_flitV) {{
                std::fprintf(stderr, "FAIL [%s] cyc=%llu: SNOOP sent to SYSCOREQ-disconnected rnf0!\\n",
                             tr.name.c_str(), (unsigned long long)total_cycles);
                std::exit(1);
            }}
            if (!dut->rnf1_mon_txSyscoReq && !dut->rnf1_mon_txSyscoAck && dut->rnf1_mon_rxSnp_flitV) {{
                std::fprintf(stderr, "FAIL [%s] cyc=%llu: SNOOP sent to SYSCOREQ-disconnected rnf1!\\n",
                             tr.name.c_str(), (unsigned long long)total_cycles);
                std::exit(1);
            }}

            // Drive RN-F inputs
            auto drive_rnf = [&](int idx, RnfModel& r) {{
                uint8_t* p_sysco = idx == 0 ? &dut->rnf0_syscoReqIn : &dut->rnf1_syscoReqIn;
                *p_sysco = r.syscoReq ? 1 : 0;

                // Cluster REQ
                bool req_v = r.reqBusy && !r.reqSent;
                if (idx == 0) {{
                    dut->rnf0_cluster_req_valid = req_v ? 1 : 0;
                    dut->rnf0_cluster_req_bits_opcode = r.reqOp;
                    dut->rnf0_cluster_req_bits_addr = r.reqAddr;
                    dut->rnf0_cluster_req_bits_txnId = r.reqTxn;
                    dut->rnf0_cluster_req_bits_srcId = 0;
                    dut->rnf0_cluster_req_bits_dstId = 4;
                    dut->rnf0_cluster_req_bits_size = 6;
                    dut->rnf0_cluster_req_bits_mask = 0xff;
                    dut->rnf0_cluster_req_bits_privileged = 1;
                    dut->rnf0_cluster_req_bits_write = (r.reqOp == 3) ? 1 : 0;
                    dut->rnf0_cluster_snp_ready = (!r.snp.active) ? 1 : 0;
                }} else {{
                    dut->rnf1_cluster_req_valid = req_v ? 1 : 0;
                    dut->rnf1_cluster_req_bits_opcode = r.reqOp;
                    dut->rnf1_cluster_req_bits_addr = r.reqAddr;
                    dut->rnf1_cluster_req_bits_txnId = r.reqTxn;
                    dut->rnf1_cluster_req_bits_srcId = 1;
                    dut->rnf1_cluster_req_bits_dstId = 4;
                    dut->rnf1_cluster_req_bits_size = 6;
                    dut->rnf1_cluster_req_bits_mask = 0xff;
                    dut->rnf1_cluster_req_bits_privileged = 1;
                    dut->rnf1_cluster_req_bits_write = (r.reqOp == 3) ? 1 : 0;
                    dut->rnf1_cluster_snp_ready = (!r.snp.active) ? 1 : 0;
                }}

                // Cluster datOut: priority Snoop data > WriteBack data
                bool snp_send_dat = r.snp.active && r.snp.delay == 0 && r.snp.hit && !r.snp.datSent && (r.snp.retToSrc || r.snp.dirty);
                bool wb_send_dat = !snp_send_dat && r.reqBusy && r.reqSent && r.reqWbNeedDat && r.reqWbBeat < 2;
                if (idx == 0) {{
                    dut->rnf0_cluster_datOut_valid = (snp_send_dat || wb_send_dat) ? 1 : 0;
                    if (snp_send_dat) {{
                        dut->rnf0_cluster_datOut_bits_opcode = r.snp.retToSrc ? 4 : 1; // CompDataFwd : SnpRespData
                        dut->rnf0_cluster_datOut_bits_txnId = 0;
                        dut->rnf0_cluster_datOut_bits_beat = r.snp.datBeat;
                        dut->rnf0_cluster_datOut_bits_last = (r.snp.datBeat == 1) ? 1 : 0;
                        dut->rnf0_cluster_datOut_bits_dirty = r.snp.dirty ? 1 : 0;
                        dut->rnf0_cluster_datOut_bits_mask = 0xffffffffu;
                        fill_256(dut->rnf0_cluster_datOut_bits_data, r.snp.data);
                    }} else if (wb_send_dat) {{
                        dut->rnf0_cluster_datOut_bits_opcode = 2; // CopyBackWrData
                        dut->rnf0_cluster_datOut_bits_txnId = r.reqTxn;
                        dut->rnf0_cluster_datOut_bits_beat = r.reqWbBeat;
                        dut->rnf0_cluster_datOut_bits_last = (r.reqWbBeat == 1) ? 1 : 0;
                        dut->rnf0_cluster_datOut_bits_dirty = r.reqWbCancelled ? 0 : 1;
                        dut->rnf0_cluster_datOut_bits_mask = 0xffffffffu;
                        fill_256(dut->rnf0_cluster_datOut_bits_data, r.reqWbCancelled ? 0 : r.reqWbVal);
                    }}
                    bool snp_send_rsp = r.snp.active && r.snp.delay == 0 && (!r.snp.hit || !(r.snp.retToSrc || r.snp.dirty) || r.snp.datSent) && !r.snp.rspSent;
                    dut->rnf0_cluster_rspOut_valid = snp_send_rsp ? 1 : 0;
                    dut->rnf0_cluster_rspOut_bits_opcode = !r.snp.hit ? 3 : (r.snp.dirty ? 5 : (r.snp.inv ? 3 : 4));
                    dut->rnf0_cluster_rspOut_bits_dirty = (r.snp.hit && r.snp.dirty) ? 1 : 0;
                }} else {{
                    dut->rnf1_cluster_datOut_valid = (snp_send_dat || wb_send_dat) ? 1 : 0;
                    if (snp_send_dat) {{
                        dut->rnf1_cluster_datOut_bits_opcode = r.snp.retToSrc ? 4 : 1;
                        dut->rnf1_cluster_datOut_bits_txnId = 0;
                        dut->rnf1_cluster_datOut_bits_beat = r.snp.datBeat;
                        dut->rnf1_cluster_datOut_bits_last = (r.snp.datBeat == 1) ? 1 : 0;
                        dut->rnf1_cluster_datOut_bits_dirty = r.snp.dirty ? 1 : 0;
                        dut->rnf1_cluster_datOut_bits_mask = 0xffffffffu;
                        fill_256(dut->rnf1_cluster_datOut_bits_data, r.snp.data);
                    }} else if (wb_send_dat) {{
                        dut->rnf1_cluster_datOut_bits_opcode = 2;
                        dut->rnf1_cluster_datOut_bits_txnId = r.reqTxn;
                        dut->rnf1_cluster_datOut_bits_beat = r.reqWbBeat;
                        dut->rnf1_cluster_datOut_bits_last = (r.reqWbBeat == 1) ? 1 : 0;
                        dut->rnf1_cluster_datOut_bits_dirty = r.reqWbCancelled ? 0 : 1;
                        dut->rnf1_cluster_datOut_bits_mask = 0xffffffffu;
                        fill_256(dut->rnf1_cluster_datOut_bits_data, r.reqWbCancelled ? 0 : r.reqWbVal);
                    }}
                    bool snp_send_rsp = r.snp.active && r.snp.delay == 0 && (!r.snp.hit || !(r.snp.retToSrc || r.snp.dirty) || r.snp.datSent) && !r.snp.rspSent;
                    dut->rnf1_cluster_rspOut_valid = snp_send_rsp ? 1 : 0;
                    dut->rnf1_cluster_rspOut_bits_opcode = !r.snp.hit ? 3 : (r.snp.dirty ? 5 : (r.snp.inv ? 3 : 4));
                    dut->rnf1_cluster_rspOut_bits_dirty = (r.snp.hit && r.snp.dirty) ? 1 : 0;
                }}
            }};
            drive_rnf(0, rnfs[0]);
            drive_rnf(1, rnfs[1]);

            // Drive RN-I DMA AXI4 master
            dut->rni0_dmaAxi_ar_valid = (rni_busy && !rni_is_wr && !rni_ar_sent) ? 1 : 0;
            dut->rni0_dmaAxi_ar_bits_id = rni_id;
            dut->rni0_dmaAxi_ar_bits_addr = rni_addr;
            dut->rni0_dmaAxi_ar_bits_len = 1; // 2x 256b = 64B line
            dut->rni0_dmaAxi_ar_bits_size = 5;
            dut->rni0_dmaAxi_ar_bits_burst = 1;
            dut->rni0_dmaAxi_ar_bits_cache = rni_coherent ? 0xf : 0x3;
            dut->rni0_dmaAxi_ar_bits_prot = 0;

            dut->rni0_dmaAxi_aw_valid = (rni_busy && rni_is_wr && !rni_aw_sent) ? 1 : 0;
            dut->rni0_dmaAxi_aw_bits_id = rni_id;
            dut->rni0_dmaAxi_aw_bits_addr = rni_addr;
            dut->rni0_dmaAxi_aw_bits_len = 1;
            dut->rni0_dmaAxi_aw_bits_size = 5;
            dut->rni0_dmaAxi_aw_bits_burst = 1;
            dut->rni0_dmaAxi_aw_bits_cache = rni_coherent ? 0xf : 0x3;
            dut->rni0_dmaAxi_aw_bits_prot = 0;

            dut->rni0_dmaAxi_w_valid = (rni_busy && rni_is_wr && rni_w_beat < 2) ? 1 : 0;
            dut->rni0_dmaAxi_w_bits_strb = 0xffffffffu;
            dut->rni0_dmaAxi_w_bits_last = (rni_w_beat == 1) ? 1 : 0;
            fill_256(dut->rni0_dmaAxi_w_bits_data, rni_val);
            dut->rni0_dmaAxi_r_ready = 1;
            dut->rni0_dmaAxi_b_ready = 1;

            // Drive SN-F adversarial AXI4 DRAM slave (randomized stalls + OOO read latency)
            bool stall_ar = (rng_next() & 3u) == 0;
            bool stall_aw = (rng_next() & 3u) == 0;
            bool stall_w  = (rng_next() & 3u) == 0;
            dut->snf0_axi_ar_ready = (!stall_ar && snf_rds.size() < 4) ? 1 : 0;
            dut->snf0_axi_aw_ready = (!stall_aw && !snf_wr_act && !snf_b_pend) ? 1 : 0;
            dut->snf0_axi_w_ready  = (!stall_w && snf_wr_act) ? 1 : 0;

            int r_pick = -1;
            for (int k = 0; k < (int)snf_rds.size(); ++k) {{
                if (snf_rds[k].delay <= 0) {{ r_pick = k; break; }}
            }}
            dut->snf0_axi_r_valid = (r_pick >= 0) ? 1 : 0;
            if (r_pick >= 0) {{
                auto& j = snf_rds[r_pick];
                dut->snf0_axi_r_bits_id = j.id;
                dut->snf0_axi_r_bits_resp = 0;
                dut->snf0_axi_r_bits_last = (j.beat == j.len) ? 1 : 0;
                fill_256(dut->snf0_axi_r_bits_data, dram[j.addr & ~63ULL]);
            }}
            dut->snf0_axi_b_valid = snf_b_pend ? 1 : 0;
            dut->snf0_axi_b_bits_id = snf_b_id;
            dut->snf0_axi_b_bits_resp = 0;

            // Combinational settle & sample handshakes before posedge
            dut->clock = 0; dut->eval();

            bool rnf_req_fire[2] = {{
                dut->rnf0_cluster_req_valid && dut->rnf0_cluster_req_ready,
                dut->rnf1_cluster_req_valid && dut->rnf1_cluster_req_ready
            }};
            bool rnf_snp_fire[2] = {{
                dut->rnf0_cluster_snp_valid && dut->rnf0_cluster_snp_ready,
                dut->rnf1_cluster_snp_valid && dut->rnf1_cluster_snp_ready
            }};
            uint64_t rnf_snp_addr[2] = {{ dut->rnf0_cluster_snp_bits_addr, dut->rnf1_cluster_snp_bits_addr }};
            uint8_t rnf_snp_op[2] = {{ dut->rnf0_cluster_snp_bits_opcode, dut->rnf1_cluster_snp_bits_opcode }};
            bool rnf_snp_inv[2] = {{ dut->rnf0_cluster_snp_bits_invalidate != 0, dut->rnf1_cluster_snp_bits_invalidate != 0 }};
            bool rnf_snp_ret[2] = {{ dut->rnf0_cluster_snp_bits_retToSrc != 0, dut->rnf1_cluster_snp_bits_retToSrc != 0 }};

            bool rnf_datout_fire[2] = {{
                dut->rnf0_cluster_datOut_valid && dut->rnf0_cluster_datOut_ready,
                dut->rnf1_cluster_datOut_valid && dut->rnf1_cluster_datOut_ready
            }};
            uint8_t rnf_datout_op[2] = {{ dut->rnf0_cluster_datOut_bits_opcode, dut->rnf1_cluster_datOut_bits_opcode }};
            bool rnf_rspout_fire[2] = {{
                dut->rnf0_cluster_rspOut_valid && dut->rnf0_cluster_rspOut_ready,
                dut->rnf1_cluster_rspOut_valid && dut->rnf1_cluster_rspOut_ready
            }};
            bool rnf_rspin_fire[2] = {{
                dut->rnf0_cluster_rspIn_valid && dut->rnf0_cluster_rspIn_ready,
                dut->rnf1_cluster_rspIn_valid && dut->rnf1_cluster_rspIn_ready
            }};
            bool rnf_datin_fire[2] = {{
                dut->rnf0_cluster_datIn_valid && dut->rnf0_cluster_datIn_ready,
                dut->rnf1_cluster_datIn_valid && dut->rnf1_cluster_datIn_ready
            }};
            uint64_t rnf_datin_val[2] = {{ read_256(dut->rnf0_cluster_datIn_bits_data), read_256(dut->rnf1_cluster_datIn_bits_data) }};
            bool rnf_datin_last[2] = {{ dut->rnf0_cluster_datIn_bits_last != 0, dut->rnf1_cluster_datIn_bits_last != 0 }};
            bool rnf_datin_dirty[2] = {{ dut->rnf0_cluster_datIn_bits_dirty != 0, dut->rnf1_cluster_datIn_bits_dirty != 0 }};
            bool rnf_datin_excl[2] = {{ dut->rnf0_cluster_datIn_bits_exclusiveOk != 0, dut->rnf1_cluster_datIn_bits_exclusiveOk != 0 }};

            bool rni_ar_fire = dut->rni0_dmaAxi_ar_valid && dut->rni0_dmaAxi_ar_ready;
            bool rni_aw_fire = dut->rni0_dmaAxi_aw_valid && dut->rni0_dmaAxi_aw_ready;
            bool rni_w_fire  = dut->rni0_dmaAxi_w_valid  && dut->rni0_dmaAxi_w_ready;
            bool rni_r_fire  = dut->rni0_dmaAxi_r_valid  && dut->rni0_dmaAxi_r_ready;
            bool rni_r_last  = dut->rni0_dmaAxi_r_bits_last != 0;
            uint64_t rni_r_val = read_256(dut->rni0_dmaAxi_r_bits_data);
            bool rni_b_fire  = dut->rni0_dmaAxi_b_valid  && dut->rni0_dmaAxi_b_ready;

            bool snf_ar_fire = dut->snf0_axi_ar_valid && dut->snf0_axi_ar_ready;
            uint64_t snf_ar_addr = dut->snf0_axi_ar_bits_addr;
            uint8_t snf_ar_id = dut->snf0_axi_ar_bits_id, snf_ar_len = dut->snf0_axi_ar_bits_len;
            bool snf_r_fire = dut->snf0_axi_r_valid && dut->snf0_axi_r_ready;
            bool snf_aw_fire = dut->snf0_axi_aw_valid && dut->snf0_axi_aw_ready;
            uint64_t snf_aw_addr = dut->snf0_axi_aw_bits_addr;
            uint8_t snf_aw_id = dut->snf0_axi_aw_bits_id, snf_aw_len = dut->snf0_axi_aw_bits_len;
            bool snf_w_fire = dut->snf0_axi_w_valid && dut->snf0_axi_w_ready;
            bool snf_w_last = dut->snf0_axi_w_bits_last != 0;
            uint64_t snf_w_val = read_256(dut->snf0_axi_w_bits_data);
            uint32_t snf_w_strb = dut->snf0_axi_w_bits_strb;
            bool snf_b_fire = dut->snf0_axi_b_valid && dut->snf0_axi_b_ready;

            // Rising edge (fires all embedded Formal/Safety SVA assertions!)
            dut->clock = 1; dut->eval();

            // Update RN-F models
            for (int i = 0; i < 2; ++i) {{
                auto& r = rnfs[i];
                if (r.snp.active && r.snp.delay > 0) r.snp.delay--;
                if (rnf_req_fire[i]) r.reqSent = true;
                if (rnf_datout_fire[i]) {{
                    if (rnf_datout_op[i] == 2) {{
                        r.reqWbBeat++;
                        if (r.reqWbBeat >= 2) r.reqWbNeedDat = false;
                    }} else {{
                        r.snp.datBeat++;
                        if (r.snp.datBeat >= 2) r.snp.datSent = true;
                    }}
                }}
                if (rnf_rspout_fire[i]) {{
                    r.snp.rspSent = true;
                    r.snp.active = false;
                }}
                if (rnf_snp_fire[i]) {{
                    total_snoops++;
                    uint64_t line = rnf_snp_addr[i] & ~63ULL;
                    r.snp = RnfPendingSnp{{}};
                    r.snp.active = true;
                    r.snp.op = rnf_snp_op[i];
                    r.snp.addr = line;
                    r.snp.inv = rnf_snp_inv[i];
                    r.snp.retToSrc = rnf_snp_ret[i];
                    r.snp.delay = (rng_next() % 3);
                    auto& cl = r.cache[line];
                    bool hit_wb = (r.reqBusy && r.reqOp == 3 && !r.reqWbCancelled && (r.reqAddr & ~63ULL) == line);
                    r.snp.hit = hit_wb || (cl.st != CState::I);
                    r.snp.dirty = hit_wb || (cl.st == CState::UD || cl.st == CState::SD);
                    r.snp.data = hit_wb ? r.reqWbVal : cl.val;
                    if (hit_wb) {{
                        r.reqWbCancelled = true;
                        if (!r.reqSent) {{
                            // WriteBackFull was not yet accepted by ChiRnf; abort locally so a stale WB is never issued after snoop handoff.
                            r.reqBusy = false;
                            r.reqWbNeedDat = false;
                        }}
                    }}
                    if (cl.st != CState::I) {{
                        if (r.snp.inv) {{ cl.st = CState::I; cl.val = 0; }}
                        else {{ cl.st = CState::SC; }}
                    }}
                }}
                if (rnf_rspin_fire[i]) {{
                    r.reqGotRsp = true;
                    if (r.reqOp == 2 || r.reqOp == 3 || r.reqOp == 7) {{
                        r.reqBusy = false;
                    }}
                }}
                if (rnf_datin_fire[i]) {{
                    r.reqRdVal = rnf_datin_val[i];
                    r.reqRdDirty = rnf_datin_dirty[i];
                    r.reqRdExcl = rnf_datin_excl[i];
                    r.reqRdBeats++;
                    if (rnf_datin_last[i]) {{
                        r.reqBusy = false;
                    }}
                }}
            }}

            // Update RN-I master
            if (rni_ar_fire) rni_ar_sent = true;
            if (rni_aw_fire) rni_aw_sent = true;
            if (rni_w_fire) rni_w_beat++;
            if (rni_r_fire) {{
                rni_rd_val = rni_r_val;
                rni_r_beat++;
                if (rni_r_last) rni_busy = false;
            }}
            if (rni_b_fire) rni_busy = false;

            // Update SN-F slave
            for (auto& j : snf_rds) if (j.delay > 0) j.delay--;
            if (snf_ar_fire) {{
                int lat = 1 + (rng_next() % 8);
                snf_rds.push_back({{snf_ar_addr, snf_ar_id, snf_ar_len, 0, lat}});
            }}
            if (snf_r_fire && r_pick >= 0) {{
                if (snf_rds[r_pick].beat == snf_rds[r_pick].len) snf_rds.erase(snf_rds.begin() + r_pick);
                else snf_rds[r_pick].beat++;
            }}
            if (snf_aw_fire) {{
                snf_wr_act = true; snf_wr_addr = snf_aw_addr; snf_wr_id = snf_aw_id; snf_wr_len = snf_aw_len; snf_wr_beat = 0;
            }}
            if (snf_w_fire) {{
                if (snf_w_strb != 0) dram[snf_wr_addr & ~63ULL] = snf_w_val;
                if (snf_w_last) {{ snf_wr_act = false; snf_b_pend = true; snf_b_id = snf_wr_id; }}
                else snf_wr_beat++;
            }}
            if (snf_b_fire) snf_b_pend = false;
        }};

        // Wait for CHI links + SYSCOREQ/SYSCOACK to come up cleanly
        int boot_lim = 2000;
        while ((dut->rnf0_syscoAckOut == 0 || dut->rnf1_syscoAckOut == 0) && boot_lim-- > 0) step_cycle();
        if (boot_lim <= 0) {{
            std::fprintf(stderr, "FAIL [%s]: CHI links / SYSCOACK failed to activate!\\n", tr.name.c_str());
            return 1;
        }}

        auto wait_rnf_done = [&](int idx, const char* what) {{
            int lim = 4000;
            while ((rnfs[idx].reqBusy || rnfs[idx].snp.active) && lim-- > 0) step_cycle();
            if (lim <= 0) {{
                std::fprintf(stderr, "FAIL [%s]: Timeout waiting for rnf%d %s (idle=%d,%d hnf=%d icn=%d snf=%d syscoAck=%d,%d)\\n",
                             tr.name.c_str(), idx, what, dut->rnf0_idle, dut->rnf1_idle, dut->hnf0_idle, dut->icn_idle, dut->snf0_idle,
                             dut->rnf0_syscoAckOut, dut->rnf1_syscoAckOut);
                std::exit(1);
            }}
            // Drain CompAck / trailing responses so next trace action observes coherent state
            for (int d = 0; d < 12; ++d) step_cycle();
        }};

        auto wait_rni_done = [&](const char* what) {{
            int lim = 4000;
            while (rni_busy && lim-- > 0) step_cycle();
            if (lim <= 0) {{
                std::fprintf(stderr, "FAIL [%s]: Timeout/DEADLOCK waiting for RN-I %s (syscoReq=%d,%d syscoAck=%d,%d rni_idle=%d hnf_idle=%d icn_idle=%d snf_idle=%d)\\n",
                             tr.name.c_str(), what, rnfs[0].syscoReq, rnfs[1].syscoReq,
                             dut->rnf0_syscoAckOut, dut->rnf1_syscoAckOut, dut->rni0_idle, dut->hnf0_idle, dut->icn_idle, dut->snf0_idle);
                std::exit(1);
            }}
            for (int d = 0; d < 8; ++d) step_cycle();
        }};

        // Replay every TLA+ action in order, overlapping adjacent cross-node WB/Evict vs peer Read/Unique races!
        for (size_t ci = 0; ci < tr.cmds.size(); ++ci) {{
            const auto& c = tr.cmds[ci];
            total_cmds++;
            // Check for adjacent cross-node WB/Evict vs peer Read/MakeUnique race on the same cacheline
            if (ci + 1 < tr.cmds.size()) {{
                const auto& nx = tr.cmds[ci + 1];
                bool is_wb_race = (c.op == "RNF_WB_FULL" && nx.node != c.node && nx.node < 2 && nx.addr == c.addr &&
                                   (nx.op == "RNF_READ_SHARED" || nx.op == "RNF_READ_UNIQUE") &&
                                   (rnfs[c.node].cache[c.addr].st == CState::UD || rnfs[c.node].cache[c.addr].st == CState::SD));
                bool is_ev_race = (c.op == "RNF_EVICT" && nx.node != c.node && nx.node < 2 && nx.addr == c.addr &&
                                   (nx.op == "RNF_READ_SHARED" || nx.op == "RNF_READ_UNIQUE" || nx.op == "RNF_MAKE_UNIQUE") &&
                                   (rnfs[c.node].cache[c.addr].st == CState::SC || rnfs[c.node].cache[c.addr].st == CState::UC));
                if (is_wb_race || is_ev_race) {{
                    total_cmds++;
                    total_overlaps++;
                    auto& r0 = rnfs[c.node];
                    auto& r1 = rnfs[nx.node];
                    if (is_wb_race) {{
                        uint64_t wbv = r0.cache[c.addr].val;
                        r0.cache[c.addr].st = CState::I; r0.cache[c.addr].val = 0;
                        r0.reqBusy = true; r0.reqSent = false; r0.reqOp = 3; r0.reqAddr = c.addr;
                        r0.reqTxn = r0.nextTxn++ & 0x3f; r0.reqWbVal = wbv; r0.reqWbNeedDat = true; r0.reqWbCancelled = false; r0.reqWbBeat = 0; r0.reqGotRsp = false;
                    }} else {{
                        r0.cache[c.addr].st = CState::I; r0.cache[c.addr].val = 0;
                        r0.reqBusy = true; r0.reqSent = false; r0.reqOp = 7; r0.reqAddr = c.addr;
                        r0.reqTxn = r0.nextTxn++ & 0x3f; r0.reqWbNeedDat = false; r0.reqWbCancelled = false; r0.reqGotRsp = false;
                    }}
                    // Launch peer request concurrently on the exact same cycle (genuinely racing WB/Evict vs Snoop!)
                    uint8_t pOp = (nx.op == "RNF_READ_SHARED") ? 0 : ((nx.op == "RNF_READ_UNIQUE") ? 1 : 2);
                    r1.reqBusy = true; r1.reqSent = false; r1.reqOp = pOp; r1.reqAddr = nx.addr;
                    r1.reqTxn = r1.nextTxn++ & 0x3f; r1.reqWbNeedDat = false; r1.reqWbCancelled = false; r1.reqGotRsp = false; r1.reqRdBeats = 0;
                    int lim = 5000;
                    while ((r0.reqBusy || r0.snp.active || r1.reqBusy || r1.snp.active) && lim-- > 0) step_cycle();
                    if (lim <= 0) {{
                        std::fprintf(stderr, "FAIL [%s]: Timeout in overlapped %s + %s race!\\n", tr.name.c_str(), c.op.c_str(), nx.op.c_str());
                        return 1;
                    }}
                    for (int d = 0; d < 12; ++d) step_cycle();
                    if (pOp == 0 || pOp == 1) {{
                        if (r1.reqRdVal != arch[nx.addr]) {{
                            std::fprintf(stderr, "FAIL [%s]: Overlapped rnf%d %s(0x%llx) got %llu expected %llu\\n",
                                         tr.name.c_str(), nx.node, nx.op.c_str(), (unsigned long long)nx.addr,
                                         (unsigned long long)r1.reqRdVal, (unsigned long long)arch[nx.addr]);
                            return 1;
                        }}
                        r1.cache[nx.addr].val = r1.reqRdVal;
                        r1.cache[nx.addr].st = (pOp == 1) ? (r1.reqRdDirty ? CState::UD : CState::UC)
                                                          : (r1.reqRdDirty ? CState::SD : (r1.reqRdExcl ? CState::UC : CState::SC));
                    }} else {{
                        r1.cache[nx.addr].st = CState::UD; r1.cache[nx.addr].val = nx.val;
                        arch[nx.addr] = nx.val;
                    }}
                    ci++;
                    continue;
                }}
            }}
            if (c.op == "RNF_LOCAL_STORE") {{
                auto& r = rnfs[c.node];
                auto& cl = r.cache[c.addr];
                if (r.syscoReq) {{
                    if (cl.st == CState::SC || cl.st == CState::SD) {{
                        // Upgrade to exclusive if synchronous replay of an earlier peer ReadShared downgraded this line
                        r.reqBusy = true; r.reqSent = false; r.reqOp = 2; r.reqAddr = c.addr;
                        r.reqTxn = r.nextTxn++ & 0x3f; r.reqWbNeedDat = false; r.reqWbCancelled = false; r.reqGotRsp = false;
                        wait_rnf_done(c.node, "LocalStoreUpgradeMU");
                        cl.st = CState::UD; cl.val = c.val;
                        arch[c.addr] = c.val;
                    }} else if (cl.st == CState::I) {{
                        r.reqBusy = true; r.reqSent = false; r.reqOp = 1; r.reqAddr = c.addr;
                        r.reqTxn = r.nextTxn++ & 0x3f; r.reqWbNeedDat = false; r.reqWbCancelled = false; r.reqGotRsp = false; r.reqRdBeats = 0;
                        wait_rnf_done(c.node, "LocalStoreUpgradeRU");
                        cl.st = CState::UD; cl.val = c.val;
                        arch[c.addr] = c.val;
                    }} else {{
                        cl.st = CState::UD;
                        cl.val = c.val;
                        arch[c.addr] = c.val;
                    }}
                }}
            }} else if (c.op == "RNF_READ_SHARED") {{
                auto& r = rnfs[c.node];
                auto& cl = r.cache[c.addr];
                if (cl.st != CState::I) {{
                    if (cl.val != arch[c.addr]) {{
                        std::fprintf(stderr, "FAIL [%s]: rnf%d ReadShared hit(0x%llx) got %llu expected %llu\\n",
                                     tr.name.c_str(), c.node, (unsigned long long)c.addr,
                                     (unsigned long long)cl.val, (unsigned long long)arch[c.addr]);
                        return 1;
                    }}
                }} else {{
                    r.reqBusy = true; r.reqSent = false; r.reqOp = 0; r.reqAddr = c.addr;
                    r.reqTxn = r.nextTxn++ & 0x3f; r.reqWbNeedDat = false; r.reqWbCancelled = false; r.reqGotRsp = false; r.reqRdBeats = 0;
                    wait_rnf_done(c.node, "ReadShared");
                    if (r.reqRdVal != arch[c.addr]) {{
                        std::fprintf(stderr, "FAIL [%s]: rnf%d ReadShared(0x%llx) got %llu expected %llu\\n",
                                     tr.name.c_str(), c.node, (unsigned long long)c.addr,
                                     (unsigned long long)r.reqRdVal, (unsigned long long)arch[c.addr]);
                        return 1;
                    }}
                    cl.val = r.reqRdVal;
                    cl.st = r.reqRdDirty ? CState::SD : (r.reqRdExcl ? CState::UC : CState::SC);
                }}
            }} else if (c.op == "RNF_READ_UNIQUE") {{
                auto& r = rnfs[c.node];
                auto& cl = r.cache[c.addr];
                if (cl.st == CState::UC || cl.st == CState::UD) {{
                    if (cl.val != arch[c.addr]) {{
                        std::fprintf(stderr, "FAIL [%s]: rnf%d ReadUnique hit(0x%llx) got %llu expected %llu\\n",
                                     tr.name.c_str(), c.node, (unsigned long long)c.addr,
                                     (unsigned long long)cl.val, (unsigned long long)arch[c.addr]);
                        return 1;
                    }}
                }} else if (cl.st == CState::SC || cl.st == CState::SD) {{
                    r.reqBusy = true; r.reqSent = false; r.reqOp = 2; r.reqAddr = c.addr;
                    r.reqTxn = r.nextTxn++ & 0x3f; r.reqWbNeedDat = false; r.reqWbCancelled = false; r.reqGotRsp = false; r.reqRdBeats = 0;
                    wait_rnf_done(c.node, "ReadUniqueUpgradeMU");
                    if (cl.val != arch[c.addr]) {{
                        std::fprintf(stderr, "FAIL [%s]: rnf%d ReadUnique upgrade(0x%llx) got %llu expected %llu\\n",
                                     tr.name.c_str(), c.node, (unsigned long long)c.addr,
                                     (unsigned long long)cl.val, (unsigned long long)arch[c.addr]);
                        return 1;
                    }}
                    cl.st = (cl.st == CState::SD) ? CState::UD : CState::UC;
                }} else {{
                    r.reqBusy = true; r.reqSent = false; r.reqOp = 1; r.reqAddr = c.addr;
                    r.reqTxn = r.nextTxn++ & 0x3f; r.reqWbNeedDat = false; r.reqWbCancelled = false; r.reqGotRsp = false; r.reqRdBeats = 0;
                    wait_rnf_done(c.node, "ReadUnique");
                    if (r.reqRdVal != arch[c.addr]) {{
                        std::fprintf(stderr, "FAIL [%s]: rnf%d ReadUnique(0x%llx) got %llu expected %llu\\n",
                                     tr.name.c_str(), c.node, (unsigned long long)c.addr,
                                     (unsigned long long)r.reqRdVal, (unsigned long long)arch[c.addr]);
                        return 1;
                    }}
                    cl.val = r.reqRdVal;
                    cl.st = r.reqRdDirty ? CState::UD : CState::UC;
                }}
            }} else if (c.op == "RNF_MAKE_UNIQUE") {{
                auto& r = rnfs[c.node];
                // DitDahA3ChiRnf issues CleanUnique(2) which invalidates peers & returns Comp(CompUC)
                r.reqBusy = true; r.reqSent = false; r.reqOp = 2; r.reqAddr = c.addr;
                r.reqTxn = r.nextTxn++ & 0x3f; r.reqWbNeedDat = false; r.reqGotRsp = false; r.reqRdBeats = 0;
                wait_rnf_done(c.node, "CleanUnique/MakeUnique");
                r.cache[c.addr].st = CState::UD;
                r.cache[c.addr].val = c.val;
                arch[c.addr] = c.val;
            }} else if (c.op == "RNF_WB_FULL") {{
                auto& r = rnfs[c.node];
                auto& cl = r.cache[c.addr];
                if (cl.st == CState::UD || cl.st == CState::SD) {{
                    uint64_t wbv = cl.val;
                    cl.st = CState::I; cl.val = 0;
                    r.reqBusy = true; r.reqSent = false; r.reqOp = 3; r.reqAddr = c.addr;
                    r.reqTxn = r.nextTxn++ & 0x3f; r.reqWbVal = wbv; r.reqWbNeedDat = true; r.reqWbCancelled = false; r.reqWbBeat = 0; r.reqGotRsp = false;
                    wait_rnf_done(c.node, "WriteBackFull");
                }}
            }} else if (c.op == "RNF_EVICT") {{
                auto& r = rnfs[c.node];
                auto& cl = r.cache[c.addr];
                if (cl.st == CState::SC || cl.st == CState::UC) {{
                    cl.st = CState::I; cl.val = 0;
                    // Silently drop clean copy (just like ClusterL2Bank clean eviction / flush!)
                    // Tests HN-F snoop-miss fallback & partial SYSCOREQ disconnect safety!
                }}
            }} else if (c.op == "RNI_READ_NOSNP") {{
                rni_busy = true; rni_is_wr = false; rni_ar_sent = false; rni_r_beat = 0;
                rni_addr = c.addr; rni_id = (rni_id + 1) & 0xf; rni_coherent = false;
                wait_rni_done("ReadNoSnp");
                if (rni_rd_val != arch[c.addr]) {{
                    std::fprintf(stderr, "FAIL [%s]: RN-I ReadNoSnp(0x%llx) got %llu expected %llu\\n",
                                 tr.name.c_str(), (unsigned long long)c.addr,
                                 (unsigned long long)rni_rd_val, (unsigned long long)arch[c.addr]);
                    return 1;
                }}
            }} else if (c.op == "RNI_WRITE_NOSNP") {{
                rni_busy = true; rni_is_wr = true; rni_aw_sent = false; rni_w_beat = 0;
                rni_addr = c.addr; rni_val = c.val; rni_id = (rni_id + 1) & 0xf; rni_coherent = false;
                wait_rni_done("WriteNoSnpFull");
                arch[c.addr] = c.val;
            }} else if (c.op == "RNF_SYSCO_DISCONN") {{
                auto& r = rnfs[c.node];
                // Flush any dirty line first per CHI-E disconnect rule
                for (uint64_t a : {{ADDR_A0, ADDR_A1}}) {{
                    if (r.cache[a].st == CState::UD || r.cache[a].st == CState::SD) {{
                        uint64_t wbv = r.cache[a].val;
                        r.cache[a].st = CState::I; r.cache[a].val = 0;
                        r.reqBusy = true; r.reqSent = false; r.reqOp = 3; r.reqAddr = a;
                        r.reqTxn = r.nextTxn++ & 0x3f; r.reqWbVal = wbv; r.reqWbNeedDat = true; r.reqWbCancelled = false; r.reqWbBeat = 0; r.reqGotRsp = false;
                        wait_rnf_done(c.node, "PreDisconnWB");
                    }} else {{
                        r.cache[a].st = CState::I; r.cache[a].val = 0;
                    }}
                }}
                r.syscoReq = false;
                int lim = 2000;
                while (((c.node == 0 ? dut->rnf0_syscoAckOut : dut->rnf1_syscoAckOut) != 0) && lim-- > 0) step_cycle();
                if (lim <= 0) {{
                    std::fprintf(stderr, "FAIL [%s]: Timeout waiting for rnf%d syscoAckOut=0!\\n", tr.name.c_str(), c.node);
                    return 1;
                }}
            }} else if (c.op == "RNF_SYSCO_RECONN") {{
                auto& r = rnfs[c.node];
                r.syscoReq = true;
                int lim = 2000;
                while (((c.node == 0 ? dut->rnf0_syscoAckOut : dut->rnf1_syscoAckOut) == 0) && lim-- > 0) step_cycle();
                if (lim <= 0) {{
                    std::fprintf(stderr, "FAIL [%s]: Timeout waiting for rnf%d syscoAckOut=1!\\n", tr.name.c_str(), c.node);
                    return 1;
                }}
            }}
        }}

        // Final architectural check: reconnect & flush any dirty RN-F lines and verify DRAM == arch
        for (int i = 0; i < 2; ++i) {{
            if (!rnfs[i].syscoReq) {{
                rnfs[i].syscoReq = true;
                int lim = 2000;
                while (((i == 0 ? dut->rnf0_syscoAckOut : dut->rnf1_syscoAckOut) == 0) && lim-- > 0) step_cycle();
            }}
            for (uint64_t a : {{ADDR_A0, ADDR_A1}}) {{
                if (rnfs[i].cache[a].st == CState::UD || rnfs[i].cache[a].st == CState::SD) {{
                    uint64_t wbv = rnfs[i].cache[a].val;
                    rnfs[i].cache[a].st = CState::I; rnfs[i].cache[a].val = 0;
                    rnfs[i].reqBusy = true; rnfs[i].reqSent = false; rnfs[i].reqOp = 3; rnfs[i].reqAddr = a;
                    rnfs[i].reqTxn = rnfs[i].nextTxn++ & 0x3f; rnfs[i].reqWbVal = wbv; rnfs[i].reqWbNeedDat = true; rnfs[i].reqWbCancelled = false; rnfs[i].reqWbBeat = 0; rnfs[i].reqGotRsp = false;
                    wait_rnf_done(i, "FinalFlushWB");
                }}
            }}
        }}
        int qlim = 4000;
        while ((snf_wr_act || snf_b_pend || !snf_rds.empty() || !dut->rnf0_idle || !dut->rnf1_idle ||
                !dut->rni0_idle || !dut->icn_idle || !dut->hnf0_idle || !dut->snf0_idle) && qlim-- > 0) {{
            step_cycle();
        }}
        if (qlim <= 0) {{
            std::fprintf(stderr, "FAIL [%s]: Timeout waiting for fabric quiesce before final DRAM check!\\n", tr.name.c_str());
            return 1;
        }}
        for (int d = 0; d < 12; ++d) step_cycle();
        for (uint64_t a : {{ADDR_A0, ADDR_A1}}) {{
            if (dram[a] != arch[a]) {{
                std::fprintf(stderr, "FAIL [%s]: Final DRAM(0x%llx)=%llu != arch=%llu\\n",
                             tr.name.c_str(), (unsigned long long)a, (unsigned long long)dram[a], (unsigned long long)arch[a]);
                return 1;
            }}
        }}
    }}

    if (total_overlaps < 2) {{
        std::fprintf(stderr, "FAIL: Expected >= 2 overlapped WB/Evict-vs-Snoop races, got %llu\\n", (unsigned long long)total_overlaps);
        delete dut;
        return 1;
    }}
    std::printf("CHI_REPLAY_PASS top=%s traces=%zu cmds=%llu snoops=%llu overlaps=%llu cycles=%llu\\n",
                "{top_name}", traces.size(), (unsigned long long)total_cmds,
                (unsigned long long)total_snoops, (unsigned long long)total_overlaps, (unsigned long long)total_cycles);
    delete dut;
    return 0;
}}
"""


def _write_chi_trace_file(path: Path, traces: list[dict]) -> None:
    lines: list[str] = []
    for tr in traces:
        lines.append(f"TRACE {tr['name']}")
        for c in tr["commands"]:
            lines.append(f"CMD {c['op']} {c['node']} {c['addr']} {c['val']}")
    path.write_text("\n".join(lines) + "\n", encoding="utf-8")


def main() -> int:
    parser = argparse.ArgumentParser(description="TLA+ protocol model checking & detached-bus CHI-E RTL trace replay.")
    parser.add_argument("--output", type=Path, default=Path("result/coherence-bus/tla-replay"))
    parser.add_argument("--skip-tlc", action="store_true", help="Skip exhaustive TLC proofs (run trace extraction & RTL replay only)")
    parser.add_argument("--only", choices=("all", "tlc", "chi"), default="all")
    parser.add_argument("--workers", default="4")
    args = parser.parse_args()

    out_dir = args.output.resolve()
    out_dir.mkdir(parents=True, exist_ok=True)
    summary: dict = {"tlc": {}, "negative_controls": [], "replay": {}}

    if not args.skip_tlc and args.only in ("all", "tlc"):
        print("[TLA+] Running exhaustive TLC on ChiCoherence.tla...")
        res = run_tlc(
            TLA_DIR / "ChiCoherence.tla",
            TLA_DIR / "ChiCoherence.cfg",
            out_dir / "meta_ChiCoherence",
            workers=args.workers,
            extra_args=["-lncheck", "final"],
        )
        if not res["passed"]:
            print(res["output"][-4000:], file=sys.stderr)
            raise AssertionError(f"TLC FAILED on ChiCoherence: {res['errors']}")
        summary["tlc"]["ChiCoherence"] = {
            "states_generated": res["states_generated"],
            "distinct_states": res["distinct_states"],
            "diameter": res["diameter"],
            "wall_s": res["wall_s"],
        }
        print(
            f"  PASS ChiCoherence: distinct={res['distinct_states']:,} "
            f"generated={res['states_generated']:,} diameter={res['diameter']} wall={res['wall_s']}s"
        )

        print("[TLA+] Running deliberate buggy-model negative controls...")
        summary["negative_controls"] = run_negative_controls(out_dir, workers=args.workers)
        for nc in summary["negative_controls"]:
            print(f"  CAUGHT {nc['name']} ({nc['wall_s']}s): {nc['errors'][0] if nc['errors'] else 'caught'}")

    if args.only == "tlc":
        (out_dir / "summary.json").write_text(json.dumps(summary, indent=2) + "\n", encoding="utf-8")
        return 0

    print("[TLA+] Extracting targeted cover-state & -simulate traces...")
    chi_traces = extract_all_traces(out_dir / "traces", workers=args.workers)
    chi_trace_file = out_dir / "traces" / "chi_traces.txt"
    _write_chi_trace_file(chi_trace_file, chi_traces)
    print(f"  Extracted {len(chi_traces)} CHI-E traces.")

    if args.only in ("all", "chi"):
        for topo in ("Crossbar", "Ring"):
            print(f"[RTL Replay] Elaborating & compiling detached CHI-E {topo} (Formal/Safety --assert)...")
            fab_dir = out_dir / f"chi_{topo.lower()}"
            manifest = elaborate_detached_chi_fabric(
                fab_dir / "rtl",
                topology=topo,
                num_rnf=2,
                dir_entries=4,
                poc_entries=4,
                lcredit_depth=4,
                pipeline_stages=1,
                enable_sysco=True,
                formal_layers=True,
            )
            cpp_path = fab_dir / "chi_replay_main.cpp"
            cpp_path.write_text(_chi_replay_cpp(manifest["top"]), encoding="utf-8")
            exe = compile_verilator_with_sva(manifest, cpp_path, fab_dir / "build", enable_assert=True)
            t0 = monotonic()
            proc = subprocess.run([str(exe), str(chi_trace_file), "0x20261216"], capture_output=True, text=True)
            wall = round(monotonic() - t0, 3)
            if proc.returncode != 0 or "CHI_REPLAY_PASS" not in proc.stdout:
                print(proc.stdout, file=sys.stderr)
                print(proc.stderr, file=sys.stderr)
                raise AssertionError(f"Detached CHI-E {topo} TLA+ trace replay FAILED (rc={proc.returncode})")
            line = proc.stdout.strip().splitlines()[-1]
            print(f"  PASS {topo} ({wall}s): {line}")
            summary["replay"][f"chi_{topo.lower()}"] = {"result": line, "wall_s": wall, "traces": len(chi_traces)}

    (out_dir / "summary.json").write_text(json.dumps(summary, indent=2) + "\n", encoding="utf-8")
    print(f"[DONE] All TLA+ proofs, negative controls, and detached-bus CHI-E RTL trace replays PASSED -> {out_dir / 'summary.json'}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
