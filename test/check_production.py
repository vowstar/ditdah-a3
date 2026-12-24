#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""Verify production RTL for default DitDahA3 and all release presets emits zero
DV/Formal/trace/debug/path leaks, passes Verilator -Wall, and validates FPGA
StorageArray memory replacement manifest integrity.
"""

from __future__ import annotations

import argparse
import json
import re
import subprocess
import sys
import tempfile
from pathlib import Path
from typing import Any

REPO_ROOT = Path(__file__).resolve().parents[1]
PRESET_DIR = REPO_ROOT / "configs" / "release"

EXPECTED_RELEASE_PRESETS = (
    "accel-host",
    "edge-ai",
    "embedded-linux",
    "full",
    "minimal",
    "noc-cluster",
    "quad-linux",
)

FORBIDDEN_PATH_TOKENS = (
    "/" + "home/",
    "/" + "Users/",
    "/" + "data/",
    "/" + "tmp/",
    "/" + "var/tmp/",
    "/" + "nix/store/",
    "/" + "github/workspace/",
    "@[",
)

FORBIDDEN_SVA_RE = re.compile(
    r"\b(?:assert|assume|cover)\s+property\b|^\s*bind\s+[A-Za-z_]",
    re.MULTILINE,
)
FORBIDDEN_TOKEN_RE = re.compile(r"(?:_DV\b|_Formal\b)")
FORBIDDEN_FILENAME_RE = re.compile(
    r"(?:^|/)(?:dv|formal)/|(?:^|/)(?:layers-|ref_)|(?:_DV|-DV|_Formal|-Formal)\.sv$"
)
FORBIDDEN_TRACE_PORT_RE = re.compile(r"\b(?:trace_|rvfi_|hwTrace_)\w+")
FORBIDDEN_DEBUG_PORT_RE = re.compile(r"\b(?:jtag_|debugCtrl_|debugReg_|debugStatus_|ndmreset\b)")
UNPATCHED_X_RE = re.compile(
    r"Memory\s*\[_(?:R0_addr|RW0_raddr)_d0\]\s*:\s*(?:[0-9]*'bx|'x)\s*;"
)
RAW_MEMORY_ARRAY_RE = re.compile(
    r"(?m)^\s*reg\s+(?:\[[0-9]+:0\]\s+)?Memory\s*\[0:[0-9]+\]\s*;"
)


def extract_top_module_header(text: str, top: str) -> str:
    """Return the module header (port list) for `top`, failing closed if malformed."""
    m = re.search(rf"(?m)^\s*module\s+{re.escape(top)}\b", text)
    if not m:
        raise AssertionError(f"Top module declaration missing: module {top}")
    pos = m.end()
    depth = 0
    saw_paren = False
    while pos < len(text):
        ch = text[pos]
        if ch == "(":
            depth += 1
            saw_paren = True
        elif ch == ")":
            depth -= 1
            if depth < 0:
                raise AssertionError(f"Unbalanced parentheses in module {top} header")
        elif ch == ";" and depth == 0:
            if not saw_paren:
                raise AssertionError(f"Module {top} header missing port list")
            return text[m.start() : pos + 1]
        pos += 1
    raise AssertionError(f"Module {top} header missing terminating ';'")


def audit_rtl_dir(
    rtl_dir: Path,
    top: str,
    *,
    expect_debug_disabled: bool,
    require_fpga_replaced: bool,
) -> list[str]:
    if (rtl_dir / "dv").exists():
        raise AssertionError(f"Production build emitted dv/ directory in {rtl_dir}")
    if (rtl_dir / "formal").exists():
        raise AssertionError(f"Production build emitted formal/ directory in {rtl_dir}")

    fl_path = rtl_dir / "filelist.f"
    if not fl_path.is_file():
        raise AssertionError(f"Missing filelist.f in {rtl_dir}")
    entries = [line.strip() for line in fl_path.read_text(encoding="utf-8").splitlines() if line.strip()]
    if not entries or f"{top}.sv" not in entries:
        raise AssertionError(f"filelist.f in {rtl_dir} missing top module {top}.sv")

    sv_files = sorted(rtl_dir.glob("*.sv"))
    if not sv_files:
        raise AssertionError(f"No production .sv files emitted in {rtl_dir}")
    if sorted(sv.name for sv in sv_files) != sorted(entries):
        raise AssertionError(f"filelist.f entries do not match emitted .sv files in {rtl_dir}")

    for path in sorted(rtl_dir.rglob("*")):
        if not path.is_file():
            continue
        rel = path.relative_to(rtl_dir).as_posix()
        if FORBIDDEN_FILENAME_RE.search(rel):
            raise AssertionError(f"Forbidden DV/Formal file leaked: {rel}")
        text = path.read_text(encoding="utf-8")
        for token in FORBIDDEN_PATH_TOKENS:
            if token in text:
                raise AssertionError(f"Private path token {token!r} found in {rel}")
        if path.suffix == ".sv":
            m_sva = FORBIDDEN_SVA_RE.search(text)
            if m_sva:
                raise AssertionError(f"Forbidden SVA/bind token {m_sva.group(0)!r} in {rel}")
            m_tok = FORBIDDEN_TOKEN_RE.search(text)
            if m_tok:
                raise AssertionError(f"Forbidden DV/Formal token {m_tok.group(0)!r} in {rel}")
            if require_fpga_replaced:
                if UNPATCHED_X_RE.search(text):
                    raise AssertionError(f"Unpatched behavioral StorageArray X-read in {rel}")
                if RAW_MEMORY_ARRAY_RE.search(text):
                    raise AssertionError(f"Unannotated StorageArray reg Memory[...] in {rel}")

    top_header = extract_top_module_header((rtl_dir / f"{top}.sv").read_text(encoding="utf-8"), top)
    m_tr = FORBIDDEN_TRACE_PORT_RE.search(top_header)
    if m_tr:
        raise AssertionError(f"Forbidden trace port {m_tr.group(0)!r} leaked on {top}")
    if expect_debug_disabled:
        m_dbg = FORBIDDEN_DEBUG_PORT_RE.search(top_header)
        if m_dbg:
            raise AssertionError(f"Unexpected debug port {m_dbg.group(0)!r} leaked on {top}")

    return entries


def validate_fpga_manifest(fpga_dir: Path, fpga_entries: list[str]) -> dict[str, Any]:
    manifest_path = fpga_dir / "fpga_memory_manifest.json"
    if not manifest_path.is_file():
        raise AssertionError(f"Missing fpga_memory_manifest.json in {fpga_dir}")
    raw_text = manifest_path.read_text(encoding="utf-8")
    for token in FORBIDDEN_PATH_TOKENS:
        if token in raw_text:
            raise AssertionError(f"Private path token {token!r} leaked in fpga_memory_manifest.json")

    manifest = json.loads(raw_text)
    if "inputDir" in manifest:
        raise AssertionError("fpga_memory_manifest.json must not contain inputDir")

    total_files = manifest.get("totalFiles")
    replaced_count = manifest.get("replacedCount")
    replaced = manifest.get("replaced")
    if total_files != len(fpga_entries):
        raise AssertionError(
            f"fpga_memory_manifest totalFiles={total_files} != filelist count {len(fpga_entries)}"
        )
    if not isinstance(replaced, list) or replaced_count != len(replaced):
        raise AssertionError(
            f"fpga_memory_manifest replacedCount={replaced_count} != len(replaced)"
        )
    if replaced_count < 2:
        raise AssertionError(f"Expected >=2 replaced StorageArray modules, got {manifest}")

    entry_set = set(fpga_entries)
    seen_files: set[str] = set()
    for item in replaced:
        fname = item.get("file")
        kind = item.get("kind")
        depth = item.get("depth")
        style = item.get("style")
        if not isinstance(fname, str) or fname not in entry_set or not (fpga_dir / fname).is_file():
            raise AssertionError(f"Invalid replaced file entry in manifest: {item}")
        if fname in seen_files:
            raise AssertionError(f"Duplicate replaced file entry in manifest: {fname}")
        seen_files.add(fname)
        if kind not in ("sdp", "sp"):
            raise AssertionError(f"Invalid memory kind in manifest: {item}")
        if not isinstance(depth, int) or depth <= 0:
            raise AssertionError(f"Invalid memory depth in manifest: {item}")
        if style not in ("distributed", "block", "ultra"):
            raise AssertionError(f"Invalid memory style in manifest: {item}")
        sv_text = (fpga_dir / fname).read_text(encoding="utf-8")
        if f'ram_style = "{style}"' not in sv_text:
            raise AssertionError(f"Expected ram_style={style!r} annotation missing in {fname}")

    return manifest


def run_verilator_lint(rtl_dir: Path, top: str) -> None:
    waiver = (
        [str(REPO_ROOT / "rtl" / "hardfloat_lint.vlt")]
        if (rtl_dir / "DitDahA3FloatLibrary.sv").is_file()
        else []
    )
    subprocess.run(
        [
            "verilator",
            "--lint-only",
            "-Wall",
            "-Wno-DECLFILENAME",
            "-Wno-UNUSED",
            "-Wno-PINCONNECTEMPTY",
            *waiver,
            "--top-module",
            top,
            "-f",
            str(rtl_dir / "filelist.f"),
        ],
        cwd=rtl_dir,
        check=True,
    )


def check_target(
    tmp: Path,
    name: str,
    top: str,
    config_path: Path | None,
    *,
    expect_debug_disabled: bool,
) -> dict[str, Any]:
    out = tmp / name / "rtl_prod"
    out_fpga = tmp / name / "rtl_fpga"
    cmd = ["build-ditdah-a3", "--top", top]
    if config_path is not None:
        cmd += ["--config", str(config_path)]
    cmd += ["--no-trace", "--no-formal-layers", "--output", str(out)]
    subprocess.run(cmd, cwd=REPO_ROOT, check=True)

    rtl_entries = audit_rtl_dir(
        out, top, expect_debug_disabled=expect_debug_disabled, require_fpga_replaced=False
    )
    run_verilator_lint(out, top)

    subprocess.run(
        [
            sys.executable,
            "-B",
            str(REPO_ROOT / "scripts" / "replace_memories_fpga.py"),
            "--input",
            str(out),
            "--output",
            str(out_fpga),
        ],
        cwd=REPO_ROOT,
        check=True,
    )
    fpga_entries = audit_rtl_dir(
        out_fpga, top, expect_debug_disabled=expect_debug_disabled, require_fpga_replaced=True
    )
    manifest = validate_fpga_manifest(out_fpga, fpga_entries)
    run_verilator_lint(out_fpga, top)

    print(
        f"PASS {name} ({top}): {len(rtl_entries)} modules, "
        f"{manifest['replacedCount']} FPGA StorageArrays replaced, "
        f"0 DV/Formal/trace/debug/path leaks, Verilator -Wall clean"
    )
    return {
        "top": top,
        "config": config_path.name if config_path is not None else "default",
        "moduleCount": len(rtl_entries),
        "modules": rtl_entries,
        "fpgaReplacedCount": manifest["replacedCount"],
        "fpgaManifest": {
            "totalFiles": manifest["totalFiles"],
            "replacedCount": manifest["replacedCount"],
            "shallowLimit": manifest["shallowLimit"],
            "l2L3Style": manifest["l2L3Style"],
        },
        "status": "PASS",
    }


def discover_release_presets() -> list[tuple[str, str, Path, bool]]:
    found = {p.stem: p for p in sorted(PRESET_DIR.glob("*.json"))}
    missing = [name for name in EXPECTED_RELEASE_PRESETS if name not in found]
    if missing:
        raise FileNotFoundError(f"Missing expected release presets in {PRESET_DIR}: {missing}")
    targets: list[tuple[str, str, Path, bool]] = []
    for name in sorted(found):
        path = found[name]
        raw = json.loads(path.read_text(encoding="utf-8"))
        top = raw.get("top", "DitDahA3")
        params = raw.get("parameters", raw)
        if params.get("enableTrace", False) is not False:
            raise AssertionError(f"Release preset {name} must disable enableTrace")
        if params.get("enableFormalLayers", False) is not False:
            raise AssertionError(f"Release preset {name} must disable enableFormalLayers")
        expect_debug_disabled = not bool(params.get("enableDebug", False))
        targets.append((name, top, path, expect_debug_disabled))
    return targets


def main() -> int:
    preset_targets = discover_release_presets()
    all_names = ["default", *(name for name, _, _, _ in preset_targets)]

    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, default=REPO_ROOT / "result" / "verify-production")
    parser.add_argument(
        "--target",
        action="append",
        default=[],
        choices=all_names,
        help="Specific target(s) to check (default: default + all release presets)",
    )
    args = parser.parse_args()

    selected = set(args.target) if args.target else set(all_names)
    results: dict[str, Any] = {}

    with tempfile.TemporaryDirectory(prefix="ditdah-a3-prod-") as tmp_str:
        tmp = Path(tmp_str)
        if "default" in selected:
            results["default"] = check_target(
                tmp, "default", "DitDahA3", None, expect_debug_disabled=True
            )
        for name, top, cfg_path, expect_dbg_off in preset_targets:
            if name in selected:
                results[name] = check_target(
                    tmp, name, top, cfg_path, expect_debug_disabled=expect_dbg_off
                )

    args.output.mkdir(parents=True, exist_ok=True)
    default_res = results.get("default")
    summary: dict[str, Any] = {
        "targets": results,
        "targetCount": len(results),
        "status": "PASS",
    }
    if default_res is not None:
        summary["modules"] = default_res["modules"]
        summary["fpgaReplacedCount"] = default_res["fpgaReplacedCount"]
    (args.output / "production_lint.json").write_text(
        json.dumps(summary, indent=2) + "\n",
        encoding="utf-8",
    )
    print(f"PASS all {len(results)} production RTL & FPGA replacement checks -> {args.output / 'production_lint.json'}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
