# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""Elaboration, SV top-wrapper generation, and Verilator --assert compilation
for detached real DitDah-A3 CHI-E (Crossbar and Ring) coherence fabrics.
"""

from __future__ import annotations

import json
import os
from pathlib import Path
import re
import shutil
import subprocess

REPO_ROOT = Path(__file__).resolve().parent.parent.parent


def elaborate_zaozi_module(
    *,
    generator: str,
    base_circuit: str,
    param_dict: dict,
    out_dir: Path,
    formal_layers: bool = True,
) -> Path:
    """Elaborate a standalone Zaozi @generator with custom base_circuit name + Formal/Safety layers."""
    out_dir = out_dir.resolve()
    work_dir = out_dir / "work"
    sv_dir = out_dir / "sv"
    for d in (work_dir, sv_dir):
        if d.exists():
            shutil.rmtree(d)
        d.mkdir(parents=True, exist_ok=True)
    param_path = work_dir / "parameter.json"
    param_path.write_text(json.dumps(param_dict, indent=2) + "\n", encoding="utf-8")
    env = dict(
        os.environ,
        DITDAH_A3_SOURCE=str((REPO_ROOT / "ditdah_a3" / "src").resolve()),
        DITDAH_A3_GENERATOR=generator,
    )
    subprocess.run(["elaborate-ditdah-a3", "design", str(param_path)], cwd=work_dir, env=env, check=True)
    mlir_files = sorted(str(p.resolve()) for p in work_dir.glob("*.mlirbc"))
    linked = work_dir / f"{base_circuit}.linked.mlirbc"
    subprocess.run(
        ["firld", *mlir_files, "--base-circuit", base_circuit, "--no-mangle", "--emit-bytecode", "-o", str(linked)],
        check=True,
    )
    lowering_opts = "noAlwaysComb,disallowLocalVariables,locationInfoStyle=none"
    cmd = ["firtool", str(linked), "--split-verilog", "-disable-all-randomization"]
    if formal_layers:
        lowering_opts = "verifLabels," + lowering_opts
        cmd.append("--verification-flavor=sva")
    cmd += [f"--lowering-options={lowering_opts}", "-o", str(sv_dir)]
    subprocess.run(cmd, check=True)

    formal_dir = sv_dir / "formal"
    if formal_layers:
        formal_dir.mkdir(parents=True, exist_ok=True)
    formal_files: list[str] = []
    for path in list(sv_dir.iterdir()):
        if not path.is_file():
            continue
        is_formal = ("Formal" in path.name) and (path.name.startswith("layers-") or path.name.endswith(".sv"))
        if is_formal and formal_layers:
            shutil.move(str(path), str(formal_dir / path.name))
            formal_files.append(path.name)
        elif path.name.startswith(("layers-", "ref_")) or path.name.endswith("_DV.sv") or "_Formal" in path.name:
            path.unlink()
    if formal_layers:
        formal_files.sort()
        (formal_dir / "filelist.f").write_text("\n".join(formal_files) + ("\n" if formal_files else ""), encoding="utf-8")
    sv_files = sorted(p.name for p in sv_dir.glob("*.sv"))
    (sv_dir / "filelist.f").write_text("\n".join(sv_files) + "\n", encoding="utf-8")
    return sv_dir


def parse_sv_module_ports(sv_path: Path, module_name: str) -> list[tuple[str, int, str]]:
    """Parse (direction, width, name) tuples from a CIRCT-generated module header."""
    text = sv_path.read_text(encoding="utf-8")
    m = re.search(rf"module\s+{re.escape(module_name)}\s*\((.*?)\);", text, re.S)
    if not m:
        raise RuntimeError(f"Could not find module {module_name} header in {sv_path}")
    body = m.group(1)
    ports: list[tuple[str, int, str]] = []
    cur_dir = ""
    cur_width = 1
    for raw_line in body.splitlines():
        line = re.sub(r"//.*", "", raw_line).strip().rstrip(",")
        if not line:
            continue
        dm = re.match(r"^(input|output|inout)\b(.*)$", line)
        if dm:
            cur_dir = dm.group(1)
            rest = dm.group(2).strip()
            wm = re.match(r"^(?:wire|logic)?\s*\[(\d+):(\d+)\]\s*(.+)$", rest)
            if wm:
                cur_width = int(wm.group(1)) - int(wm.group(2)) + 1
                names = wm.group(3)
            else:
                cur_width = 1
                names = re.sub(r"^(?:wire|logic)\s+", "", rest)
        else:
            wm = re.match(r"^\[(\d+):(\d+)\]\s*(.+)$", line)
            if wm:
                cur_width = int(wm.group(1)) - int(wm.group(2)) + 1
                names = wm.group(3)
            else:
                names = line
        for name in names.split(","):
            n = name.strip()
            if n:
                ports.append((cur_dir, cur_width, n))
    return ports


def _decl(direction: str, width: int, name: str) -> str:
    if width > 1:
        return f"  {direction} [{width - 1}:0] {name}"
    return f"  {direction} {name}"


def _wire_decl(width: int, name: str) -> str:
    if width > 1:
        return f"  wire [{width - 1}:0] {name};"
    return f"  wire {name};"


def _collect_formal_safety(sv_dir: Path, unit_top: str) -> tuple[list[Path], list[Path]]:
    """Return (formal_sv_files, include_dirs) for a unit's Formal/Safety SVA bind layer."""
    fdir = sv_dir / "formal"
    if not fdir.is_dir():
        return [], []
    svs: list[Path] = []
    parent_mod = fdir / f"{unit_top}_Formal.sv"
    safety_mod = fdir / f"{unit_top}_Formal_Safety.sv"
    safety_bind = fdir / f"layers-{unit_top}-Formal-Safety.sv"
    for p in (parent_mod, safety_mod, safety_bind):
        if p.is_file():
            svs.append(p)
    return svs, [fdir]


def _manifest_is_fresh(manifest_path: Path) -> bool:
    """Return True only if manifest.json exists, all SV files exist, and no RTL source is newer."""
    if not manifest_path.is_file():
        return False
    m_mtime = manifest_path.stat().st_mtime
    newest_src = Path(__file__).stat().st_mtime
    scala_dir = REPO_ROOT / "ditdah_a3" / "src"
    if scala_dir.is_dir():
        for sp in scala_dir.glob("*.scala"):
            st = sp.stat().st_mtime
            if st > newest_src:
                newest_src = st
    if m_mtime < newest_src:
        return False
    manifest = json.loads(manifest_path.read_text(encoding="utf-8"))
    return all(Path(p).is_file() for p in manifest.get("sv_files", []))


def elaborate_detached_chi_fabric(
    out_dir: Path,
    *,
    topology: str = "Crossbar",
    num_rnf: int = 2,
    dir_entries: int = 4,
    dir_ways: int = 1,
    l3_cache_bytes: int = 0,
    enable_ecc: bool = False,
    poc_entries: int = 4,
    lcredit_depth: int = 4,
    pipeline_stages: int = 1,
    enable_sysco: bool = True,
    formal_layers: bool = True,
) -> dict:
    """Elaborate real standalone CHI-E units (RN-F x N, RN-I, ICN, HN-F, SN-F)
    with optional Formal/Safety SVA layers and emit DetachedChiFabricTop.sv.
    """
    out_dir = out_dir.resolve()
    manifest_path = out_dir / "manifest.json"
    l3_suffix = f"_l3_{l3_cache_bytes}" if l3_cache_bytes > 0 else ""
    top_name = f"DetachedChiFabricTop_{topology}_{num_rnf}rnf{l3_suffix}"
    if _manifest_is_fresh(manifest_path):
        return json.loads(manifest_path.read_text(encoding="utf-8"))

    out_dir.mkdir(parents=True, exist_ok=True)
    rnf_ids = list(range(num_rnf))
    rni_id = 8
    hnf_id = 16
    snf_id = 32

    chi_cfg = {
        "nodeIdBits": 7,
        "txnIdBits": 12,
        "addrBits": 48,
        "dataBits": 256,
        "lCreditDepth": lcredit_depth,
        "pipelineStages": pipeline_stages,
        "enableDct": True,
        "enableDmt": True,
        "enableSysco": enable_sysco,
        "enableFormalLayers": False,
    }
    chi_no_sysco = dict(chi_cfg, enableSysco=False)

    unit_dirs: dict[str, tuple[str, Path]] = {}

    for i in range(num_rnf):
        mod_name = f"DitDahA3ChiRnf_n{i}"
        sv_dir = elaborate_zaozi_module(
            generator="DitDahA3ChiRnf",
            base_circuit=mod_name,
            param_dict={
                "chi": chi_cfg,
                "mshrCount": 4,
                "nodeId": i,
                "defaultHomeNodeId": hnf_id,
                "linkPhysicalAddressBits": 56,
                "linkTxnIdBits": 6,
                "linkNodeIdBits": 4,
                "enableFormalLayers": formal_layers,
                "moduleNameOverride": mod_name,
            },
            out_dir=out_dir / f"rnf{i}",
            formal_layers=formal_layers,
        )
        unit_dirs[f"rnf{i}"] = (mod_name, sv_dir)

    rni_sv = elaborate_zaozi_module(
        generator="DitDahA3ChiRniDmaBridge",
        base_circuit="DitDahA3ChiRniDmaBridge",
        param_dict={
            "chi": chi_no_sysco,
            "axiAddressBits": 48,
            "axiDataBits": 256,
            "axiIdBits": 4,
            "axiRegionBits": 4,
            "maxOutstanding": 4,
            "srcNodeId": rni_id,
            "homeNodeId": hnf_id,
            "homeNodeCount": 1,
            "memoryRegions": [
                {
                    "base": "0",
                    "size": "268435456",
                    "readable": True,
                    "writable": True,
                    "executable": False,
                    "device": False,
                    "atomic": False,
                    "dataCacheable": True,
                }
            ],
            "enableFormalLayers": formal_layers,
        },
        out_dir=out_dir / "rni0",
        formal_layers=formal_layers,
    )
    unit_dirs["rni0"] = ("DitDahA3ChiRniDmaBridge", rni_sv)

    icn_sv = elaborate_zaozi_module(
        generator="DitDahA3ChiIcn",
        base_circuit="DitDahA3ChiIcn",
        param_dict={
            "chi": chi_cfg,
            "topology": topology,
            "rnfNodeIds": rnf_ids,
            "rniNodeIds": [rni_id],
            "hnfNodeIds": [hnf_id],
            "snfNodeIds": [snf_id],
            "samRanges": [{"name": "dram0", "base": "0x0", "size": "0x10000000"}],
            "samHnfIndex": [0],
            "enableFormalLayers": formal_layers,
            "exportIdle": True,
        },
        out_dir=out_dir / "icn",
        formal_layers=formal_layers,
    )
    unit_dirs["icn"] = ("DitDahA3ChiIcn", icn_sv)

    hnf_sv = elaborate_zaozi_module(
        generator="DitDahA3ChiHnf",
        base_circuit="DitDahA3ChiHnf",
        param_dict={
            "chi": chi_cfg,
            "hnfNodeId": hnf_id,
            "snfNodeId": snf_id,
            "rnfNodeIds": rnf_ids,
            "rniNodeIds": [rni_id],
            "pocEntries": poc_entries,
            "dirEntries": dir_entries,
            "dirWays": dir_ways,
            "l3CacheBytes": l3_cache_bytes,
            "enableEcc": enable_ecc,
            "enableFormalLayers": formal_layers,
            "exportIdle": True,
        },
        out_dir=out_dir / "hnf0",
        formal_layers=formal_layers,
    )
    unit_dirs["hnf0"] = ("DitDahA3ChiHnf", hnf_sv)

    snf_sv = elaborate_zaozi_module(
        generator="DitDahA3ChiSnfAxiBridge",
        base_circuit="DitDahA3ChiSnfAxiBridge",
        param_dict={
            "chi": chi_no_sysco,
            "axiAddressBits": 48,
            "axiDataBits": 256,
            "axiIdBits": 4,
            "axiRegionBits": 4,
            "slots": 4,
            "nodeId": snf_id,
            "enableEarlyWriteAck": False,
            "enableFormalLayers": formal_layers,
        },
        out_dir=out_dir / "snf0",
        formal_layers=formal_layers,
    )
    unit_dirs["snf0"] = ("DitDahA3ChiSnfAxiBridge", snf_sv)

    unit_ports: dict[str, list[tuple[str, int, str]]] = {}
    for key, (mod_name, sv_dir) in unit_dirs.items():
        unit_ports[key] = parse_sv_module_ports(sv_dir / f"{mod_name}.sv", mod_name)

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
        if inst.startswith("rnf") and pname.startswith("chi_"):
            wname = f"w_{inst}_chi_{pname[4:]}"
            ensure_wire(wname, width)
            return wname
        if inst == "icn" and re.match(r"^rnf\d+_", pname):
            idx, rest = pname.split("_", 1)
            wname = f"w_{idx}_chi_{rest}"
            ensure_wire(wname, width)
            return wname
        if inst == "rni0" and pname.startswith("chi_"):
            wname = f"w_rni0_chi_{pname[4:]}"
            ensure_wire(wname, width)
            return wname
        if inst == "icn" and pname.startswith("rni0_"):
            wname = f"w_rni0_chi_{pname[5:]}"
            ensure_wire(wname, width)
            return wname
        if inst == "hnf0" and pname.startswith("icn_"):
            wname = f"w_hnf0_icn_{pname[4:]}"
            ensure_wire(wname, width)
            return wname
        if inst == "icn" and pname.startswith("hnf0_"):
            wname = f"w_hnf0_icn_{pname[5:]}"
            ensure_wire(wname, width)
            return wname
        if inst == "hnf0" and pname == "snpTgt_nodeId":
            ensure_wire("w_hnf0_snpTgt", width)
            return "w_hnf0_snpTgt"
        if inst == "icn" and pname == "hnfSnpTgt0_nodeId":
            ensure_wire("w_hnf0_snpTgt", width)
            return "w_hnf0_snpTgt"
        if inst == "hnf0" and pname.startswith("mem_"):
            wname = f"w_hnf0_mem_{pname[4:]}"
            ensure_wire(wname, width)
            return wname
        if inst == "icn" and pname.startswith("hnfMem0_"):
            wname = f"w_hnf0_mem_{pname[8:]}"
            ensure_wire(wname, width)
            return wname
        if inst == "snf0" and pname.startswith("chi_"):
            wname = f"w_snf0_chi_{pname[4:]}"
            ensure_wire(wname, width)
            return wname
        if inst == "icn" and pname.startswith("snf0_"):
            wname = f"w_snf0_chi_{pname[5:]}"
            ensure_wire(wname, width)
            return wname

        if inst.startswith("rnf") and (
            pname.startswith("cluster_")
            or pname in ("linkEnable", "syscoReqIn", "syscoAckOut", "idle", "activeMshrs")
        ):
            ext = f"{inst}_{pname}"
            top_ports.append(_decl(direction, width, ext))
            return ext
        if inst == "rni0" and (pname.startswith("dmaAxi_") or pname in ("txEnable", "idle")):
            ext = f"rni0_{pname}"
            top_ports.append(_decl(direction, width, ext))
            return ext
        if inst == "snf0" and (pname.startswith("axi_") or pname in ("txEnable", "idle")):
            ext = f"snf0_{pname}"
            top_ports.append(_decl(direction, width, ext))
            return ext
        if inst in ("icn", "hnf0") and pname in ("idle", "l3HitPulse"):
            ext = f"{inst}_{pname}"
            top_ports.append(_decl(direction, width, ext))
            return ext
        if direction == "output":
            return ""
        return f"{width}'d0"

    inst_blocks: list[str] = []
    for key, (mod_name, _sv_dir) in unit_dirs.items():
        conns = []
        for direction, width, pname in unit_ports[key]:
            sig = map_port(key, pname, direction, width)
            conns.append(f"    .{pname}({sig})")
        inst_blocks.append(f"  {mod_name} u_{key} (\n" + ",\n".join(conns) + "\n  );")

    mon_assigns: list[str] = []
    for i in range(num_rnf):
        top_ports.append(f"  output rnf{i}_mon_rxSnp_flitV")
        mon_assigns.append(f"  assign rnf{i}_mon_rxSnp_flitV = w_rnf{i}_chi_rxSnp_flitV;")
        if enable_sysco:
            top_ports.append(f"  output rnf{i}_mon_txSyscoReq")
            top_ports.append(f"  output rnf{i}_mon_txSyscoAck")
            mon_assigns.append(f"  assign rnf{i}_mon_txSyscoReq = w_rnf{i}_chi_txSyscoReq;")
            mon_assigns.append(f"  assign rnf{i}_mon_txSyscoAck = w_rnf{i}_chi_txSyscoAck;")

    sv_lines = [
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
    top_sv = out_dir / f"{top_name}.sv"
    top_sv.write_text("\n".join(sv_lines), encoding="utf-8")

    seen_basenames: set[str] = set()
    rtl_svs: list[Path] = []
    formal_svs: list[Path] = []
    inc_dirs: list[Path] = []
    for key, (mod_name, sv_dir) in unit_dirs.items():
        for name in (sv_dir / "filelist.f").read_text(encoding="utf-8").splitlines():
            name = name.strip()
            if not name or name in seen_basenames:
                continue
            seen_basenames.add(name)
            rtl_svs.append(sv_dir / name)
        if formal_layers:
            fsvs, fdirs = _collect_formal_safety(sv_dir, mod_name)
            formal_svs.extend(fsvs)
            inc_dirs.extend(fdirs)
    rtl_svs.append(top_sv)

    manifest = {
        "top": top_name,
        "topology": topology,
        "num_rnf": num_rnf,
        "enable_sysco": enable_sysco,
        "formal_layers": formal_layers,
        "sv_files": [str(p) for p in rtl_svs + formal_svs],
        "include_dirs": [str(d) for d in dict.fromkeys(inc_dirs)],
    }
    manifest_path.write_text(json.dumps(manifest, indent=2) + "\n", encoding="utf-8")
    return manifest


def compile_verilator_with_sva(
    manifest: dict,
    cpp_path: Path,
    build_dir: Path,
    *,
    enable_assert: bool = True,
    jobs: int | None = None,
) -> Path:
    """Compile a detached fabric manifest + C++ driver with Verilator (--assert active)."""
    build_dir = build_dir.resolve()
    obj_dir = build_dir / "obj_dir"
    top = manifest["top"]
    exe = obj_dir / f"V{top}"
    build_dir.mkdir(parents=True, exist_ok=True)
    j = str(jobs if jobs is not None else int(os.environ.get("DITDAH_VERILATOR_JOBS", "2")))
    cmd = [
        "verilator",
        "--cc",
        "--exe",
        "--build",
        "-j", j,
        "--build-jobs", j,
        "--top-module", top,
        "--x-assign", "fast",
        "--x-initial", "fast",
        "-Wno-fatal",
        "-O1",
        "-CFLAGS", "-O1 -std=c++17",
        "--Mdir", str(obj_dir),
    ]
    if enable_assert:
        cmd.append("--assert")
    else:
        cmd.append("--noassert")
    for inc in manifest.get("include_dirs", []):
        cmd.append(f"-I{inc}")
    cmd.extend(manifest["sv_files"])
    cmd.append(str(cpp_path))
    subprocess.run(cmd, check=True)
    return exe
