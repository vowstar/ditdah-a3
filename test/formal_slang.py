#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""yosys-slang + SBY unbounded prove, cover, and fault-injection negative controls."""

from __future__ import annotations

import argparse
import json
import os
import re
import subprocess
import tempfile
import time
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[1]

FORMAL_UNIT_CONFIG = {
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
    "enableSupervisor": True,
    "enableHypervisor": True,
    "pmpEntries": 4,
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
    "axiDataBits": 128,
    "l1IBytes": 4096,
    "l1DBytes": 4096,
    "l2CacheBytes": 8192,
    "l3CacheBytes": 0,
    "chiInterconnect": True,
    "enableDebug": True,
    "debugTriggers": 4,
    "enablePowerCtrl": True,
    "enableChiSysco": True,
    "enableSmrnmi": True,
    "plicSources": 4,
    "plicPriorityBits": 3,
    "reriRecords": 2,
    "enableTrace": False,
    "enableFormalLayers": True,
}

UNITS = [
    ("DitDahA3ICache", 10, 32, "exclusive_array_access", "clock", False, "smtbmc bitwuzla"),
    ("DitDahA3Bpu", 16, 16, "ras_count_in_range", "clock", False, "smtbmc bitwuzla"),
    ("DitDahA3Ftq", 16, 16, "used_count_in_range", "clock", False, "smtbmc bitwuzla"),
    ("DitDahA3DecodeUnit", 4, 4, "dec_trap_clears_side_effects", "clock", False, "smtbmc bitwuzla"),
    ("DitDahA3Frontend", 6, 16, "fe_rvc_straddle_hi_fault_metadata_0", "clock", False, "smtbmc bitwuzla"),
    ("DitDahA3FpuPipe", 8, 12, "fpu_no_accept_when_busy", "clock", False, "smtbmc bitwuzla"),
    ("DitDahA3Prf", 4, 6, "prf_p0_zero", "clock", False, "smtbmc bitwuzla"),
    ("DitDahA3FpPrf", 4, 6, "fp_prf_write_p0_0", "clock", False, "smtbmc bitwuzla"),
    ("DitDahA3Rob", 20, 20, "rob_count_bounded", "clock", False, "smtbmc bitwuzla"),
    ("DitDahA3IssueQueue", 20, 20, "iq_count_bounded", "clock", False, "smtbmc bitwuzla"),
    ("DitDahA3FpIssueQueue", 20, 20, "fpiq_count_bounded", "clock", False, "smtbmc bitwuzla"),
    ("DitDahA3Rename", 6, 6, "p0_never_free", "clock", False, "smtbmc bitwuzla"),
    ("DitDahA3FpRename", 6, 6, "fp_free_conservation", "clock", False, "smtbmc bitwuzla"),
    ("DitDahA3VectorRename", 6, 6, "vec_free_conservation", "clock", False, "smtbmc bitwuzla"),
    ("DitDahA3VectorVrf", 4, 6, "vrf_v0_shadow_exact", "clock", False, "smtbmc bitwuzla"),
    ("DitDahA3Lsq", 16, 16, "no_spec_store_mem_req", "clock", False, "smtbmc bitwuzla"),
    ("DitDahA3DCache", 8, 40, "distinct_miss_0_1", "clock", False, "smtbmc bitwuzla"),
    ("DitDahA3L2Cache", 8, 76, "down_ar_stable", "clock", False, "smtbmc bitwuzla"),
    ("DitDahA3Atomic", 16, 20, "amo_trap_clears_res", "clock", False, "smtbmc bitwuzla"),
    ("DitDahA3BitManip", 4, 4, "bm_czero_eqz_exact", "clock", False, "smtbmc bitwuzla"),
    ("DitDahA3MulDiv", 12, 16, "mdu_div0_quot_all_ones", "clock", False, "smtbmc bitwuzla"),
    ("DitDahA3Pmp", 6, 6, "pmp_locked_rwx0_denies_m", "clock", False, "smtbmc bitwuzla"),
    ("DitDahA3Mmu", 8, 24, "mmu_bare_0", "clock", False, "smtbmc bitwuzla"),
    ("DitDahA3Csr", 8, 12, "csr_pmp_lock_immutable_0", "clock", False, "smtbmc bitwuzla"),
    ("DitDahA3JtagDtm", 10, 130, "jtag_dtm_sticky_never_reserved", "tck", True, "abc pdr"),
    ("DitDahA3DmiBridge", 10, 36, "dmi_bridge_down_resp_ready_exact", "clock", True, "abc pdr"),
    ("DitDahA3DebugModule", 12, 16, "dm_inactive_clears_busy_and_error", "clock", False, "smtbmc bitwuzla"),
    ("DitDahA3Triggers", 8, 12, "triggers_mte_gates_m_action0", "clock", False, "smtbmc bitwuzla"),
    ("DitDahA3PowerCtrl", 10, 12, "qch_no_accept_and_deny", "alwaysOnClock", False, "smtbmc bitwuzla"),
    ("DitDahA3Plic", 10, 16, "plic_threshold_gating_ctx_0", "clock", False, "smtbmc bitwuzla"),
    ("DitDahA3Ecc", 4, 4, "ecc_any_single_bit_flip_corrected", "clock", False, "smtbmc bitwuzla"),
    ("DitDahA3Reri", 10, 16, "reri_capture_severity_0", "clock", False, "smtbmc bitwuzla"),
    ("DitDahA3ChiHnf", 14, 36, "hnf_l3_data_no_ruw_collision", "clock_clock", False, "smtbmc bitwuzla"),
]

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

MULTICLOCK_RESET_SV = """\
module ditdah_formal_multiclock_reset(
  input logic clock,
  input logic reset
);
  (* gclk *) reg f_gclk;
  reg f_clk = 1'b0;
  reg [1:0] f_rst = 2'd2;
  always @* begin
    assume (clock == f_clk);
    if (f_rst != 2'd0) assume (reset);
    else assume (!reset);
  end
  always @(posedge f_gclk) begin
    f_clk <= ~f_clk;
    if (f_rst != 2'd0 && f_clk) f_rst <= f_rst - 2'd1;
  end
endmodule
"""


def run_sby(
    work: Path,
    top: str,
    mode: str,
    depth: int,
    sv_paths: list[Path],
    slang_plugin: str,
    *,
    clock_signal: str = "clock",
    reset_signal: str = "reset",
    multiclock: bool = False,
    engine: str = "smtbmc bitwuzla",
) -> tuple[bool, str, float]:
    reset_sv = work / f"{top}_{mode}_reset.sv"
    if multiclock:
        reset_sv.write_text(
            MULTICLOCK_RESET_SV
            + f"bind {top} ditdah_formal_multiclock_reset u_ditdah_formal_multiclock_reset "
            + f"(.clock({clock_signal}), .reset({reset_signal}));\n",
            encoding="utf-8",
        )
    else:
        reset_sv.write_text(
            SYNC_RESET_SV
            + f"bind {top} ditdah_formal_sync_reset u_ditdah_formal_sync_reset (.clock({clock_signal}), .reset({reset_signal}));\n",
            encoding="utf-8",
        )
    all_sv = [*sv_paths, reset_sv]
    sby_file = work / f"{top}_{mode}.sby"
    files_block = "\n".join(str(p) for p in all_sv)
    read_names = " ".join(p.name for p in all_sv)
    options = f"mode {mode}\ndepth {depth}\nvcd off\n"
    if multiclock:
        options += "multiclock on\n"
    if mode == "prove":
        options += "expect pass\n"
    eff_engine = engine if mode == "prove" else "smtbmc bitwuzla"
    sby_content = f"""\
[options]
{options}
[engines]
{eff_engine}

[script]
plugin -i {slang_plugin}
read_slang --single-unit --top {top} {read_names}
prep -top {top}

[files]
{files_block}
"""
    sby_file.write_text(sby_content, encoding="utf-8")
    t0 = time.monotonic()
    proc = subprocess.run(
        ["sby", "-f", str(sby_file)],
        cwd=work,
        capture_output=True,
        text=True,
    )
    dt = time.monotonic() - t0
    return proc.returncode == 0, proc.stdout + "\n" + proc.stderr, dt


def collect_unit_sv(rtl_dir: Path, include_cover: bool) -> list[Path]:
    files: list[Path] = []
    for name in (rtl_dir / "filelist.f").read_text().splitlines():
        if name.strip():
            files.append(rtl_dir / name.strip())
    formal_dir = rtl_dir / "formal"
    lists = ["base.f", "assume.f", "cover.f"] if include_cover else ["base.f", "assume.f", "safety.f"]
    for lf in lists:
        lp = formal_dir / lf
        if lp.exists():
            for name in lp.read_text().splitlines():
                if name.strip():
                    files.append(formal_dir / name.strip())
    return files


def mutate_assert(safety_sv: Path, label: str, dst: Path) -> None:
    text = safety_sv.read_text(encoding="utf-8")
    pattern = re.compile(
        rf"({re.escape(label)}:\s*assert\s+property\s*\(@\(posedge\s+[^)]+\)\s*[^|]+\|\s*)(.*?)(\);)",
        re.DOTALL,
    )
    if not pattern.search(text):
        raise RuntimeError(f"Could not locate labeled assert {label!r} in {safety_sv}")
    mutated = pattern.sub(r"\g<1>1'b0\g<3>", text, count=1)
    dst.write_text(mutated, encoding="utf-8")


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, default=REPO_ROOT / "result" / "verify-formal")
    parser.add_argument("--unit", action="append", default=[], help="Restrict run to named unit(s)")
    args = parser.parse_args()

    selected = UNITS
    if args.unit:
        wanted = set(args.unit)
        known = {u[0] for u in UNITS}
        unknown = wanted - known
        if unknown:
            raise ValueError(f"Unknown formal unit(s): {sorted(unknown)}")
        selected = [u for u in UNITS if u[0] in wanted]

    slang_plugin = os.environ.get("YOSYS_SLANG_PLUGIN", "")
    if not slang_plugin or not Path(slang_plugin).is_file():
        raise RuntimeError("YOSYS_SLANG_PLUGIN not set; source scripts/a3_env.sh first")

    results: list[dict] = []
    with tempfile.TemporaryDirectory(prefix="ditdah-a3-formal-") as tmp:
        work = Path(tmp)
        cfg_path = work / "formal_unit.json"
        cfg_path.write_text(json.dumps(FORMAL_UNIT_CONFIG, indent=2) + "\n", encoding="utf-8")
        hnf_l3_cfg = work / "formal_hnf_l3.json"
        hnf_l3_cfg.write_text(
            json.dumps(
                {
                    "chiNodeIdBits": 7,
                    "chiDataBits": 256,
                    "chiLCreditDepth": 4,
                    "chiPipelineStages": 1,
                    "chiEnableDct": True,
                    "chiEnableDmt": True,
                    "enableChiSysco": True,
                    "l3CacheBytes": 512,
                    "enableEcc": True,
                },
                indent=2,
            )
            + "\n",
            encoding="utf-8",
        )

        for top, prove_depth, cover_depth, mut_label, clk_sig, is_mc, prove_eng in selected:
            unit_dir = work / top
            rtl_dir = unit_dir / "rtl"
            t0 = time.monotonic()
            unit_cfg = hnf_l3_cfg if top == "DitDahA3ChiHnf" else cfg_path
            subprocess.run(
                [
                    "build-ditdah-a3",
                    "--top", top,
                    "--config", str(unit_cfg),
                    "--no-trace",
                    "--formal-layers",
                    "--output", str(rtl_dir),
                ],
                cwd=REPO_ROOT,
                check=True,
            )
            t_gen = time.monotonic() - t0

            rst_sig = "reset_reset" if clk_sig == "clock_clock" else "reset"
            prove_sv = collect_unit_sv(rtl_dir, include_cover=False)
            ok_prove, log_prove, t_prove = run_sby(
                unit_dir, top, "prove", prove_depth, prove_sv, slang_plugin,
                clock_signal=clk_sig, reset_signal=rst_sig, multiclock=is_mc, engine=prove_eng,
            )
            if not ok_prove:
                print(log_prove[-4000:])
                raise RuntimeError(f"SBY prove FAILED for {top}")

            cover_sv = collect_unit_sv(rtl_dir, include_cover=True)
            ok_cover, log_cover, t_cover = run_sby(
                unit_dir, top, "cover", cover_depth, cover_sv, slang_plugin,
                clock_signal=clk_sig, reset_signal=rst_sig, multiclock=is_mc, engine="smtbmc bitwuzla",
            )
            if not ok_cover:
                print(log_cover[-4000:])
                raise RuntimeError(f"SBY cover FAILED for {top}")

            # 1-bit fault-injection negative control: mutated assertion MUST fail BMC!
            neg_dir = unit_dir / "neg"
            neg_dir.mkdir(exist_ok=True)
            neg_sv: list[Path] = []
            mutated_any = False
            for p in prove_sv:
                if p.name == f"{top}_Formal_Safety.sv":
                    mp = neg_dir / p.name
                    mutate_assert(p, mut_label, mp)
                    neg_sv.append(mp)
                    mutated_any = True
                else:
                    neg_sv.append(p)
            assert mutated_any, f"No *_Formal_Safety.sv found for {top}"
            neg_depth = 16 if is_mc else 4
            ok_neg, _, t_neg = run_sby(
                neg_dir, top, "bmc", neg_depth, neg_sv, slang_plugin,
                clock_signal=clk_sig, reset_signal=rst_sig, multiclock=is_mc, engine="smtbmc bitwuzla",
            )
            if ok_neg:
                raise RuntimeError(f"Negative fault injection for {top} unexpectedly PASSED!")

            rec = {
                "unit": top,
                "prove_depth": prove_depth,
                "cover_depth": cover_depth,
                "rtl_gen_s": round(t_gen, 3),
                "prove_s": round(t_prove, 3),
                "cover_s": round(t_cover, 3),
                "neg_bmc_s": round(t_neg, 3),
                "prove": "PASS (unbounded)",
                "cover": "PASS",
                "negative_control": "CAUGHT",
            }
            results.append(rec)
            print(
                f"PASS formal {top:20s} prove={t_prove:.2f}s (unbounded) "
                f"cover={t_cover:.2f}s neg_ctrl=CAUGHT ({t_neg:.2f}s)"
            )

    out_dir = args.output
    out_dir.mkdir(parents=True, exist_ok=True)
    out_path = out_dir / "formal_slang.json"
    out_path.write_text(json.dumps({"units": results}, indent=2) + "\n", encoding="utf-8")
    print(f"All formal prove/cover/negative-control checks passed -> {out_path}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
