#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""Verify production RTL emits zero DV/Formal/trace/path leaks and passes Verilator -Wall."""

from __future__ import annotations

import argparse
import json
import re
import subprocess
import tempfile
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[1]

FORBIDDEN_RE = re.compile(
    r"(assert\s+property|assume\s+property|cover\s+property|_DV\b|_Formal\b|/home/|/Users/)",
    re.IGNORECASE,
)


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, default=REPO_ROOT / "result" / "verify-production")
    args = parser.parse_args()

    with tempfile.TemporaryDirectory(prefix="ditdah-a3-prod-") as tmp:
        out = Path(tmp) / "rtl_prod"
        subprocess.run(
            ["build-ditdah-a3", "--top", "DitDahA3", "--no-trace", "--no-formal-layers", "--output", str(out)],
            cwd=REPO_ROOT,
            check=True,
        )
        assert not (out / "dv").exists(), "Production build must not emit dv/ directory"
        assert not (out / "formal").exists(), "Production build must not emit formal/ directory"

        sv_files = sorted(out.glob("*.sv"))
        assert sv_files, "No production .sv files emitted"
        for sv in sv_files:
            text = sv.read_text(encoding="utf-8")
            m = FORBIDDEN_RE.search(text)
            if m:
                raise AssertionError(f"Forbidden token {m.group(0)!r} found in production {sv.name}")

        waiver = [str(REPO_ROOT / "rtl" / "hardfloat_lint.vlt")] if (out / "DitDahA3FloatLibrary.sv").is_file() else []
        subprocess.run(
            [
                "verilator",
                "--lint-only",
                "-Wall",
                "-Wno-DECLFILENAME",
                "-Wno-UNUSED",
                "-Wno-PINCONNECTEMPTY",
                *waiver,
                "--top-module", "DitDahA3",
                "-f", str(out / "filelist.f"),
            ],
            cwd=out,
            check=True,
        )
        out_fpga = Path(tmp) / "rtl_fpga"
        subprocess.run(
            [
                "python3", "-B", str(REPO_ROOT / "scripts" / "replace_memories_fpga.py"),
                "--input", str(out),
                "--output", str(out_fpga),
            ],
            cwd=REPO_ROOT,
            check=True,
        )
        manifest = json.loads((out_fpga / "fpga_memory_manifest.json").read_text(encoding="utf-8"))
        assert manifest["replacedCount"] >= 2, f"Expected >=2 replaced StorageArray modules, got {manifest}"
        waiver_fpga = [str(REPO_ROOT / "rtl" / "hardfloat_lint.vlt")] if (out_fpga / "DitDahA3FloatLibrary.sv").is_file() else []
        subprocess.run(
            [
                "verilator",
                "--lint-only",
                "-Wall",
                "-Wno-DECLFILENAME",
                "-Wno-UNUSED",
                "-Wno-PINCONNECTEMPTY",
                *waiver_fpga,
                "--top-module", "DitDahA3",
                "-f", str(out_fpga / "filelist.f"),
            ],
            cwd=out_fpga,
            check=True,
        )
        args.output.mkdir(parents=True, exist_ok=True)
        (args.output / "production_lint.json").write_text(
            json.dumps(
                {
                    "modules": [sv.name for sv in sv_files],
                    "fpgaReplacedCount": manifest["replacedCount"],
                    "status": "PASS",
                },
                indent=2,
            ) + "\n",
            encoding="utf-8",
        )
        print(
            f"PASS production build, FPGA StorageArray replacement ({manifest['replacedCount']} arrays) "
            f"& Verilator -Wall lint ({len(sv_files)} modules, 0 DV/Formal/path leaks)"
        )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
