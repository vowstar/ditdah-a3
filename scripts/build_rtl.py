#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""Elaborate and lower DitDah-A3 SystemVerilog with separate DV and Formal layers."""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import re
from pathlib import Path
import shutil
import subprocess
import tempfile

REPO_ROOT = Path(__file__).resolve().parents[1]

TOP_GENERATORS = {
    "DitDahA3": "DitDahA3Module",
    "DitDahA3ICache": "DitDahA3ICache",
    "DitDahA3Bpu": "DitDahA3Bpu",
    "DitDahA3Ftq": "DitDahA3Ftq",
    "DitDahA3Frontend": "DitDahA3Frontend",
    "DitDahA3DecodeUnit": "DitDahA3DecodeUnit",
    "DitDahA3Rename": "DitDahA3Rename",
    "DitDahA3FpRename": "DitDahA3FpRename",
    "DitDahA3Rob": "DitDahA3Rob",
    "DitDahA3IssueQueue": "DitDahA3IssueQueue",
    "DitDahA3FpIssueQueue": "DitDahA3FpIssueQueue",
    "DitDahA3Prf": "DitDahA3Prf",
    "DitDahA3FpPrf": "DitDahA3FpPrf",
    "DitDahA3Lsq": "DitDahA3Lsq",
    "DitDahA3DCache": "DitDahA3DCache",
    "DitDahA3L2Cache": "DitDahA3L2Cache",
    "DitDahA3Cluster": "DitDahA3Cluster",
    "DitDahA3Atomic": "DitDahA3Atomic",
    "DitDahA3BitManip": "DitDahA3BitManip",
    "DitDahA3MulDiv": "DitDahA3MulDiv",
    "DitDahA3Pmp": "DitDahA3Pmp",
    "DitDahA3Mmu": "DitDahA3Mmu",
    "DitDahA3Csr": "DitDahA3Csr",
    "DitDahA3FpuPipe": "DitDahA3Fpu",
    "DitDahA3VectorRename": "DitDahA3VectorRename",
    "DitDahA3VectorVrf": "DitDahA3VectorVrf",
    "DitDahA3VectorInt": "DitDahA3VectorInt",
    "DitDahA3VectorFp": "DitDahA3VectorFp",
    "DitDahA3VectorTop": "DitDahA3VectorTop",
    "DitDahA3ChiLink": "DitDahA3ChiLink",
    "DitDahA3ChiRnf": "DitDahA3ChiRnf",
    "DitDahA3ChiHnf": "DitDahA3ChiHnf",
    "DitDahA3ChiIcn": "DitDahA3ChiIcn",
    "DitDahA3ChiSnfAxiBridge": "DitDahA3ChiSnfAxiBridge",
    "DitDahA3ChiRniDmaBridge": "DitDahA3ChiRniDmaBridge",
    "DitDahA3ChiExtSyntheke": "DitDahA3ChiExtSyntheke",
    "DitDahA3JtagDtm": "DitDahA3JtagDtm",
    "DitDahA3DmiBridge": "DitDahA3DmiBridge",
    "DitDahA3DebugModule": "DitDahA3DebugModule",
    "DitDahA3Triggers": "DitDahA3Triggers",
    "DitDahA3PowerCtrl": "DitDahA3PowerCtrl",
    "DitDahA3Plic": "DitDahA3Plic",
    "DitDahA3Ecc": "DitDahA3Ecc",
    "DitDahA3Reri": "DitDahA3Reri",
}

CHI_UNIT_TOPS = {
    "DitDahA3ChiLink",
    "DitDahA3ChiRnf",
    "DitDahA3ChiHnf",
    "DitDahA3ChiIcn",
    "DitDahA3ChiSnfAxiBridge",
    "DitDahA3ChiRniDmaBridge",
    "DitDahA3ChiExtSyntheke",
}


def build_chi_unit_params(top: str, formal_layers: bool, config_path: Path | None) -> dict:
    """Build parameter JSON for standalone CHI-E unit elaboration."""
    chi_base = {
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
    }
    if config_path is not None:
        raw = json.loads(config_path.read_text(encoding="utf-8"))
        if "parameters" in raw and isinstance(raw["parameters"], dict):
            raw = raw["parameters"]
        if "chi" in raw or "nodeIdBits" in raw:
            params = dict(raw)
            params["enableFormalLayers"] = formal_layers
            return params
        chi_base["nodeIdBits"] = raw.get("chiNodeIdBits", chi_base["nodeIdBits"])
        chi_base["dataBits"] = raw.get("chiDataBits", chi_base["dataBits"])
        chi_base["lCreditDepth"] = raw.get("chiLCreditDepth", chi_base["lCreditDepth"])
        chi_base["pipelineStages"] = raw.get("chiPipelineStages", chi_base["pipelineStages"])
        chi_base["enableDct"] = raw.get("chiEnableDct", chi_base["enableDct"])
        chi_base["enableDmt"] = raw.get("chiEnableDmt", chi_base["enableDmt"])
        chi_base["enableSysco"] = raw.get("enableChiSysco", chi_base["enableSysco"])
        topology = raw.get("chiTopology", "Crossbar")
        enable_axi5 = raw.get("externalAxi5", False)
        ext_mode = raw.get("externalChiMode", "Rnf")
    else:
        topology = "Crossbar"
        enable_axi5 = False
        ext_mode = "Rnf"

    if top == "DitDahA3ChiLink":
        return dict(chi_base, enableFormalLayers=formal_layers)
    if top == "DitDahA3ChiRnf":
        return {
            "chi": chi_base,
            "mshrCount": 4,
            "nodeId": 1,
            "defaultHomeNodeId": 16,
            "enableFormalLayers": formal_layers,
        }
    if top == "DitDahA3ChiHnf":
        l3_bytes = raw.get("l3CacheBytes", 0) if config_path is not None else 0
        enable_ecc = raw.get("enableEcc", False) if config_path is not None else False
        dir_ways = 2 if l3_bytes > 0 else 1
        dir_entries = (l3_bytes // 64) if l3_bytes > 0 else 8
        return {
            "chi": chi_base,
            "hnfNodeId": 16,
            "snfNodeId": 32,
            "rnfNodeIds": [0, 1],
            "rniNodeIds": [8],
            "pocEntries": 2 if (formal_layers and l3_bytes > 0) else 4,
            "dirEntries": dir_entries,
            "dirWays": dir_ways,
            "l3CacheBytes": l3_bytes,
            "enableEcc": enable_ecc,
            "enableFormalLayers": formal_layers,
            "exportIdle": True,
        }
    if top == "DitDahA3ChiIcn":
        return {
            "chi": chi_base,
            "topology": topology,
            "rnfNodeIds": [0, 1],
            "rniNodeIds": [8],
            "hnfNodeIds": [16],
            "snfNodeIds": [32],
            "samRanges": [{"name": "hnf0", "base": "0x80000000", "size": "0x40000000"}],
            "samHnfIndex": [0],
            "enableFormalLayers": formal_layers,
            "exportIdle": True,
        }
    if top == "DitDahA3ChiSnfAxiBridge":
        return {
            "chi": chi_base,
            "axiAddressBits": 48,
            "axiDataBits": 128,
            "axiIdBits": 4,
            "axiRegionBits": 4,
            "slots": 4,
            "nodeId": 32,
            "enableAxi5": enable_axi5,
            "enableAxi5Atomic": enable_axi5,
            "enableAxi5Wakeup": enable_axi5,
            "enableFormalLayers": formal_layers,
        }
    if top == "DitDahA3ChiRniDmaBridge":
        return {
            "chi": chi_base,
            "axiAddressBits": 48,
            "axiDataBits": 128,
            "axiIdBits": 4,
            "axiRegionBits": 4,
            "maxOutstanding": 4,
            "srcNodeId": 8,
            "homeNodeId": 16,
            "homeNodeCount": 1,
            "enableFormalLayers": formal_layers,
        }
    if top == "DitDahA3ChiExtSyntheke":
        mode = "Peer" if ext_mode in ("Peer", "ExposeCoherentPeer") else "Rnf"
        return {
            "chi": chi_base,
            "mode": mode,
            "nodeId": 1,
            "homeNodeId": 16,
            "enableFormalLayers": formal_layers,
        }
    raise ValueError(f"Unsupported CHI unit top: {top}")


def emit_fpu_library(out_dir: Path, include_scalar: bool = True, include_vector: bool = False) -> None:
    library = REPO_ROOT / "rtl" / "ieee754"

    def inline_headers(path: Path) -> str:
        def replace_inc(match: re.Match[str]) -> str:
            inc = next(
                (folder / match[1] for folder in (library / "RISCV", library) if (folder / match[1]).is_file()),
                None,
            )
            if inc is None:
                raise FileNotFoundError(f"Missing IEEE-754 include header: {match[1]}")
            return inline_headers(inc)

        return re.sub(r'`include\s+"([^"]+)"', replace_inc, path.read_text(encoding="utf-8"))

    if include_scalar:
        (out_dir / "DitDahA3Fpu.sv").write_bytes((REPO_ROOT / "rtl" / "DitDahA3Fpu.sv").read_bytes())
    if include_vector:
        (out_dir / "DitDahA3VectorFpu.sv").write_bytes((REPO_ROOT / "rtl" / "DitDahA3VectorFpu.sv").read_bytes())
    float_lib = "\n".join(inline_headers(p) for p in sorted(library.rglob("*.v")))
    (out_dir / "DitDahA3FloatLibrary.sv").write_text(float_lib + "\n", encoding="utf-8")


def sha256_file(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def is_formal_file(name: str) -> bool:
    return "_Formal" in name or "-Formal" in name


def is_dv_file(name: str) -> bool:
    return (
        not is_formal_file(name)
        and (name.endswith("_DV.sv") or name.endswith("-DV.sv") or name.startswith("ref_"))
    )


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--top", default="DitDahA3", choices=sorted(TOP_GENERATORS))
    parser.add_argument("--config", type=Path)
    parser.add_argument("--trace", action="store_true", help="Emit DV trace layer")
    parser.add_argument("--no-trace", action="store_true", help="Strip DV trace layer")
    parser.add_argument("--formal-layers", action="store_true", help="Emit Formal SVA layers")
    parser.add_argument("--no-formal-layers", action="store_true", help="Strip Formal SVA layers")
    parser.add_argument("--output", type=Path, default=Path("result/rtl"))
    args = parser.parse_args()

    if args.trace and args.no_trace:
        raise ValueError("Specify at most one of --trace and --no-trace")
    if args.formal_layers and args.no_formal_layers:
        raise ValueError("Specify at most one of --formal-layers and --no-formal-layers")

    trace = args.trace and not args.no_trace
    formal_layers = args.formal_layers and not args.no_formal_layers

    out_dir = args.output.resolve()
    if out_dir.exists():
        shutil.rmtree(out_dir)
    out_dir.mkdir(parents=True, exist_ok=True)

    with tempfile.TemporaryDirectory(prefix="ditdah-a3-rtl-") as tmp:
        work = Path(tmp)
        if args.top in CHI_UNIT_TOPS:
            chi_params = build_chi_unit_params(args.top, formal_layers, args.config)
            manifest = {
                "product": "DitDah-A3",
                "schemaVersion": 1,
                "status": "development",
                "implementation": {
                    "enableTrace": trace,
                    "enableFormalLayers": formal_layers,
                    "interconnect": "CHI-E",
                },
                "parameters": chi_params,
            }
            param_path = work / "parameter.json"
            param_path.write_text(json.dumps(chi_params, indent=2) + "\n", encoding="utf-8")
        else:
            cfg_out = work / "ditdah_a3_config.json"
            cfg_cmd = ["configure-ditdah-a3", "--rtl", "--output", str(cfg_out)]
            if args.config is not None:
                cfg_cmd += ["--config", str(args.config.resolve())]
            subprocess.run(cfg_cmd, cwd=REPO_ROOT, check=True)
            manifest = json.loads(cfg_out.read_text(encoding="utf-8"))
            manifest["parameters"]["enableTrace"] = trace
            manifest["parameters"]["enableFormalLayers"] = formal_layers
            manifest["implementation"]["enableTrace"] = trace
            manifest["implementation"]["enableFormalLayers"] = formal_layers
            param_path = work / "parameter.json"
            param_path.write_text(json.dumps(manifest["parameters"], indent=2) + "\n", encoding="utf-8")

        env = dict(
            os.environ,
            DITDAH_A3_SOURCE=str((REPO_ROOT / "ditdah_a3" / "src").resolve()),
            DITDAH_A3_GENERATOR=TOP_GENERATORS[args.top],
        )
        subprocess.run(["elaborate-ditdah-a3", "design", str(param_path)], cwd=work, env=env, check=True)
        mlirbc = sorted(work.glob("*.mlirbc"))
        if not mlirbc:
            raise RuntimeError("No .mlirbc files emitted by elaborate-ditdah-a3")
        linked = work / "linked.mlirbc"
        subprocess.run(
            ["firld", *map(str, mlirbc), "--base-circuit", args.top, "--no-mangle", "--emit-bytecode", "-o", str(linked)],
            check=True,
        )
        lowering_opts = "noAlwaysComb,disallowLocalVariables,locationInfoStyle=none"
        lower = ["--split-verilog", "-disable-all-randomization"]
        if formal_layers:
            lower.append("--verification-flavor=sva")
            lowering_opts = "verifLabels," + lowering_opts
        lower.append(f"--lowering-options={lowering_opts}")
        subprocess.run(["firtool", str(linked), *lower, "-o", str(out_dir)], check=True)

        dv_files: list[Path] = []
        formal_files: list[Path] = []
        for path in sorted(out_dir.iterdir()):
            if not path.is_file():
                continue
            if is_formal_file(path.name):
                if formal_layers:
                    formal_files.append(path)
                else:
                    path.unlink()
            elif is_dv_file(path.name):
                if trace:
                    dv_files.append(path)
                else:
                    path.unlink()

        if dv_files:
            dv_dir = out_dir / "dv"
            dv_dir.mkdir(exist_ok=True)
            for path in dv_files:
                path.rename(dv_dir / path.name)
            dv_list = sorted(p.name for p in dv_dir.glob("*.sv") if not p.name.startswith("ref_"))
            if dv_list:
                (dv_dir / "filelist.f").write_text("\n".join(dv_list) + "\n", encoding="utf-8")

        if formal_files:
            formal_dir = out_dir / "formal"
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
                if ("Formal_Safety" not in n and "Formal-Safety" not in n
                    and "Formal_Assume" not in n and "Formal-Assume" not in n
                    and "Formal_Cover" not in n and "Formal-Cover" not in n
                    and "Formal_Liveness" not in n and "Formal-Liveness" not in n)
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

        has_scalar_fpu = (out_dir / "DitDahA3FpuPipe.sv").is_file()
        has_vec_fpu = (out_dir / "DitDahA3VectorFp.sv").is_file() or (out_dir / "DitDahA3VectorTop.sv").is_file()
        if has_scalar_fpu or has_vec_fpu:
            emit_fpu_library(out_dir, include_scalar=has_scalar_fpu, include_vector=has_vec_fpu)

        needs_clock_mux = (
            args.top == "DitDahA3PowerCtrl"
            or bool(manifest["parameters"].get("enablePowerCtrl", False))
            or any("DitDahA3ClockMux" in p.read_text(encoding="utf-8") for p in out_dir.glob("*.sv"))
        )
        if needs_clock_mux:
            (out_dir / "DitDahA3ClockMux.sv").write_bytes((REPO_ROOT / "rtl" / "DitDahA3ClockMux.sv").read_bytes())

        rtl_files = sorted(p.name for p in out_dir.glob("*.sv"))
        if f"{args.top}.sv" not in rtl_files:
            raise RuntimeError(f"Expected top module {args.top}.sv missing from {out_dir}")
        (out_dir / "filelist.f").write_text("\n".join(rtl_files) + "\n", encoding="utf-8")

        manifest["top"] = args.top
        manifest["rtlHashes"] = {name: sha256_file(out_dir / name) for name in rtl_files}
        manifest["firtoolVersion"] = subprocess.check_output(["firtool", "--version"], text=True).strip()
        (out_dir / "ditdah_a3_config.json").write_text(
            json.dumps(manifest, indent=2, sort_keys=True) + "\n", encoding="utf-8"
        )
    print(out_dir)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
