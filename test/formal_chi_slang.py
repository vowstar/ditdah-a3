#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""yosys-slang + SBY formal prove, cover, and negative controls for CHI-E and AXI5 units."""

from __future__ import annotations

import argparse
from dataclasses import dataclass
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import tempfile
import time

REPO_ROOT = Path(__file__).resolve().parents[1]


def _chi_param(
    *,
    data_bits: int = 256,
    lcredit_depth: int = 4,
    pipeline_stages: int = 1,
    enable_sysco: bool = False,
    enable_formal: bool = False,
) -> dict:
    return {
        "nodeIdBits": 7,
        "txnIdBits": 12,
        "addrBits": 48,
        "dataBits": data_bits,
        "lCreditDepth": lcredit_depth,
        "pipelineStages": pipeline_stages,
        "enableDct": True,
        "enableDmt": True,
        "reqRsvdcBits": 0,
        "enableSysco": enable_sysco,
        "enableFormalLayers": enable_formal,
    }


RNI_MEMORY_REGIONS = [
    {
        "base": "2147483648",
        "size": "1073741824",
        "readable": True,
        "writable": True,
        "executable": True,
        "device": False,
        "atomic": False,
        "dataCacheable": True,
    },
    {
        "base": "1073741824",
        "size": "268435456",
        "readable": True,
        "writable": True,
        "executable": False,
        "device": True,
        "atomic": False,
        "dataCacheable": False,
    },
]


@dataclass(frozen=True)
class ChiFormalCase:
    name: str
    family: str
    top: str
    params: dict
    formal_mode: str
    formal_depth: int
    cover_depth: int
    neg_assert: str
    clock_signal: str = "clock_clock"
    reset_signal: str = "reset_reset"
    engine: str = "smtbmc bitwuzla"
    neg_depth: int = 4


CASES: tuple[ChiFormalCase, ...] = (
    # 1. CHI-E link activation FSM, L-Credit pipeline slices, and top link wrapper
    ChiFormalCase(
        name="DitDahA3ChiLinkFsm",
        family="DitDahA3ChiE",
        top="DitDahA3ChiLinkFsm",
        params=_chi_param(enable_formal=True),
        formal_mode="prove",
        formal_depth=12,
        cover_depth=28,
        neg_assert="chi_fsm_rx_no_lcrdv_outside_run",
    ),
    ChiFormalCase(
        name="DitDahA3ChiLinkSlice_s1",
        family="DitDahA3ChiE",
        top="DitDahA3ChiLinkSlice",
        params={
            "flitBits": 65,
            "lCreditDepth": 4,
            "pipelineStages": 1,
            "enableFormalLayers": True,
            "moduleNameOverride": "",
        },
        formal_mode="prove",
        formal_depth=12,
        cover_depth=28,
        neg_assert="lcredit_no_underflow",
    ),
    ChiFormalCase(
        name="DitDahA3ChiLinkSlice_s2",
        family="DitDahA3ChiE",
        top="DitDahA3ChiLinkSlice",
        params={
            "flitBits": 135,
            "lCreditDepth": 6,
            "pipelineStages": 2,
            "enableFormalLayers": True,
            "moduleNameOverride": "",
        },
        formal_mode="prove",
        formal_depth=12,
        cover_depth=36,
        neg_assert="lcredit_conservation",
    ),
    ChiFormalCase(
        name="DitDahA3ChiLinkSlice_s0",
        family="DitDahA3ChiE",
        top="DitDahA3ChiLinkSlice",
        params={
            "flitBits": 96,
            "lCreditDepth": 4,
            "pipelineStages": 0,
            "enableFormalLayers": True,
            "moduleNameOverride": "",
        },
        formal_mode="prove",
        formal_depth=12,
        cover_depth=28,
        neg_assert="lcredit_no_underflow",
    ),
    ChiFormalCase(
        name="DitDahA3ChiLink",
        family="DitDahA3ChiE",
        top="DitDahA3ChiLink",
        params=_chi_param(enable_formal=True),
        formal_mode="prove",
        formal_depth=12,
        cover_depth=28,
        neg_assert="chi_link_rx_lcrdv_only_in_run",
    ),
    # 2. CHI-E RN-F (standard and SYSCOREQ/SYSCOACK enabled)
    ChiFormalCase(
        name="DitDahA3ChiRnf_normal",
        family="DitDahA3ChiRnf",
        top="DitDahA3ChiRnf",
        params={
            "chi": _chi_param(enable_sysco=False, enable_formal=False),
            "mshrCount": 4,
            "nodeId": 1,
            "defaultHomeNodeId": 2,
            "linkPhysicalAddressBits": 56,
            "linkTxnIdBits": 6,
            "linkNodeIdBits": 4,
            "axiNonSecure": True,
            "enableFormalLayers": True,
            "moduleNameOverride": "",
        },
        formal_mode="prove",
        formal_depth=10,
        cover_depth=24,
        neg_assert="chi_rnf_txreq_credit_no_underflow",
    ),
    ChiFormalCase(
        name="DitDahA3ChiRnf_sysco",
        family="DitDahA3ChiRnf",
        top="DitDahA3ChiRnf",
        params={
            "chi": _chi_param(enable_sysco=True, enable_formal=False),
            "mshrCount": 4,
            "nodeId": 1,
            "defaultHomeNodeId": 2,
            "linkPhysicalAddressBits": 56,
            "linkTxnIdBits": 6,
            "linkNodeIdBits": 4,
            "axiNonSecure": True,
            "enableFormalLayers": True,
            "moduleNameOverride": "",
        },
        formal_mode="prove",
        formal_depth=10,
        cover_depth=28,
        neg_assert="chi_rnf_sysco_disconnect_requires_quiesced",
    ),
    # 3. CHI-E Interconnect (Crossbar and Ring topologies)
    ChiFormalCase(
        name="DitDahA3ChiIcn_xbar",
        family="DitDahA3ChiIcn",
        top="DitDahA3ChiIcn",
        params={
            "chi": _chi_param(data_bits=128, lcredit_depth=2, enable_formal=False),
            "topology": "Crossbar",
            "rnfNodeIds": [0, 1],
            "rniNodeIds": [8],
            "hnfNodeIds": [16],
            "snfNodeIds": [32],
            "samRanges": [{"name": "dram0", "base": "0x80000000", "size": "0x80000000"}],
            "samHnfIndex": [0],
            "enableFormalLayers": True,
            "exportIdle": True,
        },
        formal_mode="prove",
        formal_depth=10,
        cover_depth=24,
        neg_assert="icn_route_rnf_dat_tgt_0",
    ),
    ChiFormalCase(
        name="DitDahA3ChiIcn_ring",
        family="DitDahA3ChiIcn",
        top="DitDahA3ChiIcn",
        params={
            "chi": _chi_param(data_bits=128, lcredit_depth=2, enable_formal=False),
            "topology": "Ring",
            "rnfNodeIds": [0, 1],
            "rniNodeIds": [],
            "hnfNodeIds": [16],
            "snfNodeIds": [32],
            "samRanges": [{"name": "dram0", "base": "0x80000000", "size": "0x80000000"}],
            "samHnfIndex": [0],
            "enableFormalLayers": True,
            "exportIdle": True,
        },
        formal_mode="prove",
        formal_depth=10,
        cover_depth=30,
        neg_assert="chi_icn_ring_bubble_reserved_req",
    ),
    # 4. CHI-E RN-I DMA bridge
    ChiFormalCase(
        name="DitDahA3ChiRniDmaBridge",
        family="DitDahA3ChiRniDmaBridge",
        top="DitDahA3ChiRniDmaBridge",
        params={
            "chi": _chi_param(enable_formal=False),
            "axiAddressBits": 48,
            "axiDataBits": 128,
            "axiIdBits": 4,
            "axiRegionBits": 4,
            "maxOutstanding": 4,
            "srcNodeId": 8,
            "homeNodeId": 2,
            "homeNodeCount": 1,
            "homeNodeInterleaveBit": 8,
            "baseTxnId": 0,
            "memoryRegions": RNI_MEMORY_REGIONS,
            "enableFormalLayers": True,
        },
        formal_mode="prove",
        formal_depth=12,
        cover_depth=28,
        neg_assert="rni_no_flit_outside_run",
    ),
    # 5. CHI-E SN-F AXI4 / AXI5 bridge (AXI4 split, AXI4 EWA, AXI5 128b, AXI5 64b)
    ChiFormalCase(
        name="DitDahA3ChiSnfAxiBridge_axi4",
        family="DitDahA3ChiSnfAxiBridge",
        top="DitDahA3ChiSnfAxiBridge",
        params={
            "chi": _chi_param(enable_formal=False),
            "axiAddressBits": 48,
            "axiDataBits": 128,
            "axiIdBits": 4,
            "axiRegionBits": 4,
            "slots": 4,
            "nodeId": 16,
            "enableEarlyWriteAck": False,
            "enableAxi5": False,
            "enableAxi5Atomic": False,
            "enableAxi5Wakeup": False,
            "enableAxi5Poison": False,
            "directResponder": False,
            "enableFormalLayers": True,
        },
        formal_mode="prove",
        formal_depth=12,
        cover_depth=28,
        neg_assert="snf_no_flit_outside_run",
    ),
    ChiFormalCase(
        name="DitDahA3ChiSnfAxiBridge_axi4_ewa",
        family="DitDahA3ChiSnfAxiBridge",
        top="DitDahA3ChiSnfAxiBridge",
        params={
            "chi": _chi_param(enable_formal=False),
            "axiAddressBits": 48,
            "axiDataBits": 128,
            "axiIdBits": 4,
            "axiRegionBits": 4,
            "slots": 4,
            "nodeId": 16,
            "enableEarlyWriteAck": True,
            "enableAxi5": False,
            "enableAxi5Atomic": False,
            "enableAxi5Wakeup": False,
            "enableAxi5Poison": False,
            "directResponder": False,
            "enableFormalLayers": True,
        },
        formal_mode="prove",
        formal_depth=12,
        cover_depth=28,
        neg_assert="snf_tx_rsp_credit_conserved",
    ),
    ChiFormalCase(
        name="DitDahA3ChiSnfAxiBridge_axi5_128",
        family="DitDahA3ChiSnfAxiBridge",
        top="DitDahA3ChiSnfAxiBridge",
        params={
            "chi": _chi_param(enable_formal=False),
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
            "enableFormalLayers": True,
        },
        formal_mode="prove",
        formal_depth=12,
        cover_depth=32,
        neg_assert="snf_axi5_atomic_awatop_legal",
    ),
    ChiFormalCase(
        name="DitDahA3ChiSnfAxiBridge_axi5_64",
        family="DitDahA3ChiSnfAxiBridge",
        top="DitDahA3ChiSnfAxiBridge",
        params={
            "chi": _chi_param(enable_formal=False),
            "axiAddressBits": 48,
            "axiDataBits": 64,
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
            "enableFormalLayers": True,
        },
        formal_mode="prove",
        formal_depth=12,
        cover_depth=36,
        neg_assert="snf_axi5_rpoison_propagates_derr",
    ),
    # 6. External CHI-E / AXI5 Syntheke adapters and protocol stubs
    ChiFormalCase(
        name="DitDahA3Axi5MasterStub",
        family="DitDahA3ChiExtSyntheke",
        top="DitDahA3Axi5MasterStub",
        params={
            "addressBits": 48,
            "dataBits": 128,
            "idBits": 4,
            "regionBits": 4,
            "userBits": 0,
            "atomicTransactions": True,
            "wakeup": True,
            "poison": True,
            "enableFormalLayers": True,
        },
        formal_mode="prove",
        formal_depth=4,
        cover_depth=4,
        neg_assert="axi5_mstub_status_exact",
    ),
    ChiFormalCase(
        name="DitDahA3Axi5SlaveStub",
        family="DitDahA3ChiExtSyntheke",
        top="DitDahA3Axi5SlaveStub",
        params={
            "addressBits": 48,
            "dataBits": 128,
            "idBits": 4,
            "regionBits": 4,
            "userBits": 0,
            "atomicTransactions": True,
            "wakeup": True,
            "poison": True,
            "enableFormalLayers": True,
        },
        formal_mode="prove",
        formal_depth=4,
        cover_depth=4,
        neg_assert="axi5_sstub_status_exact",
    ),
    ChiFormalCase(
        name="DitDahA3ChiSnfAxi5Port",
        family="DitDahA3ChiExtSyntheke",
        top="DitDahA3ChiSnfAxi5Port",
        params={
            "chi": _chi_param(enable_formal=False),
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
            "enableFormalLayers": True,
        },
        formal_mode="bmc",
        formal_depth=8,
        cover_depth=16,
        neg_assert="chi_snf_port_awakeup_guards_req",
    ),
    ChiFormalCase(
        name="DitDahA3ChiExtSyntheke_peer",
        family="DitDahA3ChiExtSyntheke",
        top="DitDahA3ChiExtSyntheke",
        params={
            "chi": _chi_param(enable_formal=False),
            "mode": "Peer",
            "nodeId": 1,
            "homeNodeId": 16,
            "mshrCount": 4,
            "linkPhysicalAddressBits": 56,
            "linkTxnIdBits": 6,
            "linkNodeIdBits": 4,
            "enableFormalLayers": True,
        },
        formal_mode="prove",
        formal_depth=8,
        cover_depth=12,
        neg_assert="chi_ext_peer_idle_complement",
    ),
    ChiFormalCase(
        name="DitDahA3ChiExtSyntheke_rnf",
        family="DitDahA3ChiExtSyntheke",
        top="DitDahA3ChiExtSyntheke",
        params={
            "chi": _chi_param(enable_formal=False),
            "mode": "Rnf",
            "nodeId": 1,
            "homeNodeId": 16,
            "mshrCount": 4,
            "linkPhysicalAddressBits": 56,
            "linkTxnIdBits": 6,
            "linkNodeIdBits": 4,
            "enableFormalLayers": True,
        },
        formal_mode="prove",
        formal_depth=8,
        cover_depth=12,
        neg_assert="chi_ext_rnf_idle_defined",
    ),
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


def _is_formal_file(name: str) -> bool:
    return "_Formal" in name or "-Formal" in name


def _is_dv_file(name: str) -> bool:
    return (
        not _is_formal_file(name)
        and (name.endswith("_DV.sv") or name.endswith("-DV.sv") or name.startswith("ref_"))
    )


def elaborate_chi_unit(top: str, params: dict, rtl_dir: Path) -> float:
    """Elaborate a standalone CHI-E / AXI5 generator with separated Formal SVA layers."""
    t0 = time.monotonic()
    if rtl_dir.exists():
        shutil.rmtree(rtl_dir)
    rtl_dir.mkdir(parents=True, exist_ok=True)

    with tempfile.TemporaryDirectory(prefix=f"ditdah-a3-chi-elab-{top}-") as elab_tmp:
        work = Path(elab_tmp)
        param_path = work / "parameter.json"
        param_path.write_text(json.dumps(params, indent=2) + "\n", encoding="utf-8")

        env = dict(
            os.environ,
            DITDAH_A3_SOURCE=str((REPO_ROOT / "ditdah_a3" / "src").resolve()),
            DITDAH_A3_GENERATOR=top,
        )
        subprocess.run(
            ["elaborate-ditdah-a3", "design", str(param_path)],
            cwd=work,
            env=env,
            check=True,
        )
        mlirbc = sorted(work.glob("*.mlirbc"))
        if not mlirbc:
            raise RuntimeError(f"No .mlirbc files emitted by elaborate-ditdah-a3 for {top}")

        linked = work / "linked.mlirbc"
        subprocess.run(
            [
                "firld",
                *map(str, mlirbc),
                "--base-circuit", top,
                "--no-mangle",
                "--emit-bytecode",
                "-o", str(linked),
            ],
            check=True,
        )

        lowering_opts = "verifLabels,noAlwaysComb,disallowLocalVariables,locationInfoStyle=none"
        subprocess.run(
            [
                "firtool",
                str(linked),
                "--split-verilog",
                "-disable-all-randomization",
                "--verification-flavor=sva",
                f"--lowering-options={lowering_opts}",
                "-o", str(rtl_dir),
            ],
            check=True,
        )

    formal_files: list[Path] = []
    for path in sorted(rtl_dir.iterdir()):
        if not path.is_file():
            continue
        if _is_formal_file(path.name):
            formal_files.append(path)
        elif _is_dv_file(path.name):
            path.unlink()

    if formal_files:
        formal_dir = rtl_dir / "formal"
        formal_dir.mkdir(exist_ok=True)
        for path in formal_files:
            dst = formal_dir / path.name
            path.rename(dst)
            if dst.name.startswith("layers-") and dst.suffix == ".sv":
                text = dst.read_text(encoding="utf-8")
                if "`ifndef " not in text:
                    guard = "DITDAH_GUARD_" + re.sub(r"[^A-Za-z0-9_]", "_", dst.stem).upper()
                    dst.write_text(f"`ifndef {guard}\n`define {guard}\n{text}`endif\n", encoding="utf-8")
        all_formal = sorted(p.name for p in formal_dir.glob("*.sv"))
        base_list = [
            n for n in all_formal
            if (
                "Formal_Safety" not in n and "Formal-Safety" not in n
                and "Formal_Assume" not in n and "Formal-Assume" not in n
                and "Formal_Cover" not in n and "Formal-Cover" not in n
                and "Formal_Liveness" not in n and "Formal-Liveness" not in n
            )
        ]
        safety_list = [n for n in all_formal if "Formal_Safety" in n or "Formal-Safety" in n]
        assume_list = [n for n in all_formal if "Formal_Assume" in n or "Formal-Assume" in n]
        cover_list = [n for n in all_formal if "Formal_Cover" in n or "Formal-Cover" in n]
        liveness_list = [n for n in all_formal if "Formal_Liveness" in n or "Formal-Liveness" in n]
        for list_name, entries in (
            ("base.f", base_list),
            ("safety.f", safety_list),
            ("assume.f", assume_list),
            ("cover.f", cover_list),
            ("liveness.f", liveness_list),
            ("filelist.f", all_formal),
        ):
            if entries:
                (formal_dir / list_name).write_text("\n".join(entries) + "\n", encoding="utf-8")

    rtl_files = sorted(p.name for p in rtl_dir.glob("*.sv"))
    if f"{top}.sv" not in rtl_files:
        raise RuntimeError(f"Expected top module {top}.sv missing from {rtl_dir}")
    (rtl_dir / "filelist.f").write_text("\n".join(rtl_files) + "\n", encoding="utf-8")
    return time.monotonic() - t0


def collect_unit_sv(rtl_dir: Path, include_cover: bool) -> list[Path]:
    files: list[Path] = []
    seen: set[Path] = set()

    def _add(p: Path) -> None:
        if p not in seen:
            seen.add(p)
            files.append(p)

    for name in (rtl_dir / "filelist.f").read_text(encoding="utf-8").splitlines():
        if name.strip():
            _add(rtl_dir / name.strip())
    formal_dir = rtl_dir / "formal"
    lists = ["base.f", "assume.f", "cover.f"] if include_cover else ["base.f", "assume.f", "safety.f"]
    for lf in lists:
        lp = formal_dir / lf
        if lp.exists():
            for name in lp.read_text(encoding="utf-8").splitlines():
                if name.strip():
                    _add(formal_dir / name.strip())
    return files


def mutate_assert(safety_sv: Path, label: str, top: str, reset_signal: str, dst: Path) -> None:
    """Inject a 1-bit predicate fault into a labeled SVA assertion while preserving active-high reset gating."""
    text = safety_sv.read_text(encoding="utf-8")
    pattern = re.compile(
        rf"({re.escape(label)}:\s*assert\s+property\s*\(@\(posedge\s+[^)]+\)\s*)(.*?)(\);)",
        re.DOTALL,
    )
    if not pattern.search(text):
        raise RuntimeError(f"Could not locate labeled assert {label!r} in {safety_sv}")
    mutated = pattern.sub(rf"\g<1>{top}.{reset_signal} | 1'b0\g<3>", text, count=1)
    dst.write_text(mutated, encoding="utf-8")


def run_sby(
    work: Path,
    tag: str,
    top: str,
    mode: str,
    depth: int,
    sv_paths: list[Path],
    slang_plugin: str,
    *,
    clock_signal: str = "clock_clock",
    reset_signal: str = "reset_reset",
    engine: str = "smtbmc bitwuzla",
    include_cover: bool = False,
) -> tuple[int, str, str, float]:
    """Run SBY via yosys-slang and return (returncode, status_word, combined_log, elapsed_s)."""
    work.mkdir(parents=True, exist_ok=True)
    reset_sv = work / f"{tag}_reset.sv"
    reset_sv.write_text(
        SYNC_RESET_SV
        + f"bind {top} ditdah_formal_sync_reset u_ditdah_formal_sync_reset "
        + f"(.clock({clock_signal}), .reset({reset_signal}));\n",
        encoding="utf-8",
    )
    all_sv = [*sv_paths, reset_sv]
    sby_file = work / f"{tag}.sby"
    files_block = "\n".join(str(p) for p in all_sv)
    read_names = " ".join(p.name for p in all_sv)

    options = f"mode {mode}\ndepth {depth}\nvcd off\n"
    if mode == "prove":
        options += "expect pass\n"
    eff_engine = engine if mode == "prove" else "smtbmc bitwuzla"

    script_lines = [
        f"plugin -i {slang_plugin}",
        f"read_slang --single-unit -I . --top {top} {read_names}",
        f"prep -top {top}",
    ]
    if mode in ("prove", "bmc") and not include_cover:
        script_lines.append("chformal -cover -remove")

    sby_content = (
        "[options]\n"
        f"{options}\n"
        "[engines]\n"
        f"{eff_engine}\n\n"
        "[script]\n"
        + "\n".join(script_lines)
        + "\n\n[files]\n"
        f"{files_block}\n"
    )
    sby_file.write_text(sby_content, encoding="utf-8")

    t0 = time.monotonic()
    proc = subprocess.run(
        ["sby", "-f", str(sby_file)],
        cwd=work,
        capture_output=True,
        text=True,
    )
    dt = time.monotonic() - t0
    status_path = work / tag / "status"
    status_word = status_path.read_text(encoding="utf-8").split()[0] if status_path.is_file() else "ERROR"
    return proc.returncode, status_word, proc.stdout + "\n" + proc.stderr, dt


def select_cases(unit_filters: list[str]) -> list[ChiFormalCase]:
    if not unit_filters:
        return list(CASES)
    known = {c.name for c in CASES} | {c.top for c in CASES} | {c.family for c in CASES}
    unknown = set(unit_filters) - known
    if unknown:
        raise ValueError(
            f"Unknown CHI formal unit(s): {sorted(unknown)}. "
            f"Known names: {sorted(c.name for c in CASES)}"
        )
    wanted = set(unit_filters)
    return [c for c in CASES if c.name in wanted or c.top in wanted or c.family in wanted]


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, default=REPO_ROOT / "result" / "verify-formal-chi")
    parser.add_argument(
        "--unit",
        action="append",
        default=[],
        help="Restrict run to named case, top module, or Scala unit family",
    )
    parser.add_argument("--list", action="store_true", help="List configured CHI formal cases and exit")
    args = parser.parse_args()

    selected = select_cases(args.unit)
    if args.list:
        for c in selected:
            print(
                f"{c.name:34s} top={c.top:24s} mode={c.formal_mode:5s} "
                f"d={c.formal_depth:2d} cov={c.cover_depth:2d} neg={c.neg_assert}"
            )
        return 0

    slang_plugin = os.environ.get("YOSYS_SLANG_PLUGIN", "")
    if not slang_plugin or not Path(slang_plugin).is_file():
        raise RuntimeError("YOSYS_SLANG_PLUGIN not set; source scripts/a3_env.sh first")

    t_suite_start = time.monotonic()
    results: list[dict] = []
    with tempfile.TemporaryDirectory(prefix="ditdah-a3-formal-chi-") as tmp:
        work = Path(tmp)
        for case in selected:
            unit_dir = work / case.name
            rtl_dir = unit_dir / "rtl"
            t_gen = elaborate_chi_unit(case.top, case.params, rtl_dir)

            prove_sv = collect_unit_sv(rtl_dir, include_cover=False)
            rc_formal, st_formal, log_formal, t_formal = run_sby(
                unit_dir,
                f"{case.name}_{case.formal_mode}",
                case.top,
                case.formal_mode,
                case.formal_depth,
                prove_sv,
                slang_plugin,
                clock_signal=case.clock_signal,
                reset_signal=case.reset_signal,
                engine=case.engine,
                include_cover=False,
            )
            if rc_formal != 0 or st_formal != "PASS":
                print(log_formal[-4000:])
                raise RuntimeError(
                    f"SBY {case.formal_mode} FAILED for {case.name} (rc={rc_formal}, status={st_formal})"
                )

            cover_sv = collect_unit_sv(rtl_dir, include_cover=True)
            rc_cover, st_cover, log_cover, t_cover = run_sby(
                unit_dir,
                f"{case.name}_cover",
                case.top,
                "cover",
                case.cover_depth,
                cover_sv,
                slang_plugin,
                clock_signal=case.clock_signal,
                reset_signal=case.reset_signal,
                engine="smtbmc bitwuzla",
                include_cover=True,
            )
            if rc_cover != 0 or st_cover != "PASS":
                print(log_cover[-4000:])
                raise RuntimeError(
                    f"SBY cover FAILED for {case.name} (rc={rc_cover}, status={st_cover})"
                )

            # 1-bit predicate fault injection: mutated assertion must fail BMC with counterexample.
            neg_dir = unit_dir / "neg"
            neg_dir.mkdir(exist_ok=True)
            neg_sv: list[Path] = []
            mutated_any = False
            primary_safety = f"{case.top}_Formal_Safety.sv"
            for p in prove_sv:
                if p.name == primary_safety or (not mutated_any and p.name.endswith("_Formal_Safety.sv")):
                    mp = neg_dir / p.name
                    mutate_assert(p, case.neg_assert, case.top, case.reset_signal, mp)
                    neg_sv.append(mp)
                    mutated_any = True
                else:
                    neg_sv.append(p)
            if not mutated_any:
                raise RuntimeError(f"No *_Formal_Safety.sv found for {case.name}")

            rc_neg, st_neg, log_neg, t_neg = run_sby(
                neg_dir,
                f"{case.name}_neg",
                case.top,
                "bmc",
                case.neg_depth,
                neg_sv,
                slang_plugin,
                clock_signal=case.clock_signal,
                reset_signal=case.reset_signal,
                engine="smtbmc bitwuzla",
                include_cover=False,
            )
            if rc_neg != 2 or st_neg != "FAIL":
                print(log_neg[-4000:])
                raise RuntimeError(
                    f"Negative control for {case.name} ({case.neg_assert}) did not fail with "
                    f"counterexample (rc={rc_neg}, status={st_neg})"
                )

            t_total = t_gen + t_formal + t_cover + t_neg
            formal_label = "PASS (unbounded)" if case.formal_mode == "prove" else f"PASS (bmc d={case.formal_depth})"
            rec = {
                "unit": case.name,
                "family": case.family,
                "top": case.top,
                "clock": case.clock_signal,
                "reset": case.reset_signal,
                "formal_mode": case.formal_mode,
                "formal_depth": case.formal_depth,
                "cover_depth": case.cover_depth,
                "neg_assert": case.neg_assert,
                "timing_s": {
                    "rtl_gen": round(t_gen, 3),
                    "formal": round(t_formal, 3),
                    "cover": round(t_cover, 3),
                    "neg_ctrl": round(t_neg, 3),
                    "total": round(t_total, 3),
                },
                "formal": formal_label,
                "cover": "PASS",
                "negative_control": "CAUGHT",
            }
            results.append(rec)
            print(
                f"PASS formal {case.name:34s} rtl_gen={t_gen:.2f}s "
                f"{case.formal_mode}={t_formal:.2f}s ({formal_label}) "
                f"cover={t_cover:.2f}s neg_ctrl=CAUGHT ({t_neg:.2f}s)"
            )

    suite_total = round(time.monotonic() - t_suite_start, 3)
    out_dir = args.output
    out_dir.mkdir(parents=True, exist_ok=True)
    out_path = out_dir / "formal_chi_slang.json"
    summary = {
        "total_s": suite_total,
        "case_count": len(results),
        "units": results,
    }
    out_path.write_text(json.dumps(summary, indent=2) + "\n", encoding="utf-8")

    print("\n=== CHI-E / AXI5 Formal Summary (ranked by total wall-clock time) ===")
    for r in sorted(results, key=lambda x: x["timing_s"]["total"], reverse=True):
        t = r["timing_s"]
        print(
            f"  {r['unit']:34s} total={t['total']:6.2f}s "
            f"(rtl_gen={t['rtl_gen']:5.2f}s formal={t['formal']:5.2f}s "
            f"cover={t['cover']:5.2f}s neg_ctrl={t['neg_ctrl']:4.2f}s) "
            f"[{r['formal']} | neg={r['neg_assert']}]"
        )
    print(f"All {len(results)} CHI-E/AXI5 formal checks passed in {suite_total:.2f}s -> {out_path}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
