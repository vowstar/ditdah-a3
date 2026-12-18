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
    "DitDahA3Bpu": "DitDahA3Bpu",
    "DitDahA3Ftq": "DitDahA3Ftq",
    "DitDahA3Rename": "DitDahA3Rename",
    "DitDahA3FpRename": "DitDahA3FpRename",
    "DitDahA3Rob": "DitDahA3Rob",
    "DitDahA3IssueQueue": "DitDahA3IssueQueue",
    "DitDahA3FpIssueQueue": "DitDahA3FpIssueQueue",
    "DitDahA3Prf": "DitDahA3Prf",
    "DitDahA3FpPrf": "DitDahA3FpPrf",
    "DitDahA3Lsq": "DitDahA3Lsq",
    "DitDahA3DCache": "DitDahA3DCache",
    "DitDahA3Atomic": "DitDahA3Atomic",
    "DitDahA3BitManip": "DitDahA3BitManip",
    "DitDahA3MulDiv": "DitDahA3MulDiv",
    "DitDahA3Pmp": "DitDahA3Pmp",
    "DitDahA3Mmu": "DitDahA3Mmu",
    "DitDahA3Csr": "DitDahA3Csr",
    "DitDahA3FpuPipe": "DitDahA3Fpu",
}


def emit_fpu_library(out_dir: Path) -> None:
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

    (out_dir / "DitDahA3Fpu.sv").write_bytes((REPO_ROOT / "rtl" / "DitDahA3Fpu.sv").read_bytes())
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
                path.rename(formal_dir / path.name)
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

        if (out_dir / "DitDahA3FpuPipe.sv").is_file():
            emit_fpu_library(out_dir)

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
