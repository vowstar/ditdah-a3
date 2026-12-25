#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""Real Spike --log-commits tandem verification for DitDah-A3 (RVA23+H+Zbc+Zfh+Zfbfmin+Zawrs+Zicbo+Smstateen+Sscofpmf)."""

from __future__ import annotations

import argparse
import json
import os
import re
import shutil
import struct
import subprocess
import sys
import tempfile
import time
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(REPO_ROOT / "test"))

import fp_ext_helpers as fpx
import mmu_verify_suites as mvs
import priv_pmp_helpers as pp
import rv64_scalar_ext_helpers as sx
import rv64i_model as rv
import rvc_helpers as rvc
import rvc_xpage_suites as rvx
import rvv_spike_suites as rvs
import verify_ooo

BASE_ADDR = 0x80000000
HALT_ADDR = BASE_ADDR + 4
MEM_SIZE = 1048576

SPIKE_ISA = (
    "rv64imafdcvh_zicsr_zifencei_zicntr_zihpm_zba_zbb_zbs_zbc_zicond_zcb_zcmop_zimop"
    "_zfa_zfhmin_zfh_zfbfmin_zawrs_zicbom_zicboz_smstateen_sscofpmf"
    "_zvfh_zvfbfmin_zvfbfwma_zvbb_zvkt_zvl128b_sstc_svinval_svpbmt_svnapot_ssnpm_smnpm"
)

SPIKE_TB_SIM_CPP = verify_ooo.SIM_CPP.replace(
    "constexpr size_t MEM_SIZE = 1048576;",
    f"constexpr size_t MEM_SIZE = {MEM_SIZE};\n  constexpr uint64_t MEM_BASE = 0x{BASE_ADDR:x}ULL;",
).replace(
    "uint64_t a = (rd_q.front().addr & ~0xFULL) + uint64_t(rd_q.front().beat) * 16ULL;\n      if (a + 16 <= MEM_SIZE) {",
    "uint64_t raw_a = (rd_q.front().addr & ~0xFULL) + uint64_t(rd_q.front().beat) * 16ULL;\n      uint64_t a = raw_a - MEM_BASE;\n      if (raw_a >= MEM_BASE && a + 16 <= MEM_SIZE) {",
).replace(
    "uint64_t a = (aw_q.front().addr & ~0xFULL) + uint64_t(cur_w_beat) * 16ULL;\n      if (a + 16 <= MEM_SIZE) {",
    "uint64_t raw_a = (aw_q.front().addr & ~0xFULL) + uint64_t(cur_w_beat) * 16ULL;\n      uint64_t a = raw_a - MEM_BASE;\n      if (raw_a >= MEM_BASE && a + 16 <= MEM_SIZE) {",
).replace(
    "if (cause == 3ULL || cause == 11ULL) saw_stop = true;",
    "if (cause == 11ULL || (cause == 3ULL && (priv == 3 || npc == 0x80000004ULL))) saw_stop = true;",
)

SPIKE_COMMIT_RE = re.compile(
    r"^core\s+0:\s+([0-3])\s+0x([0-9a-fA-F]+)\s+\(0x([0-9a-fA-F]+)\)(.*)$"
)
SPIKE_REG_RE = re.compile(r"\b([xf])(\d+)\s+0x([0-9a-fA-F]+)")
SPIKE_VEC_PARTIAL_TRAP_RE = re.compile(r"\be(?:8|16|32|64)\s+m\S+\s+l\d+\b.*\bc8_vstart\s+0x([0-9a-fA-F]+)")


def make_elf64(img: bytes, base: int = BASE_ADDR, entry: int = BASE_ADDR) -> bytes:
    """Wrap a flat RAM image in a minimal valid ELF64 accepted by Spike fesvr."""
    pad = (8 - (len(img) % 8)) % 8
    strtab_off = 128 + len(img) + pad
    shoff = strtab_off + 8
    ehdr = struct.pack(
        "<16sHHIQQQIHHHHHH",
        b"\x7fELF\x02\x01\x01\x00" + b"\x00" * 8,
        2, 0xF3, 1, entry, 64, shoff, 0, 64, 56, 1, 64, 2, 1,
    )
    phdr = struct.pack("<IIQQQQQQ", 1, 7, 128, base, base, len(img), len(img), 4096)
    shdr0 = b"\x00" * 64
    shdr1 = struct.pack("<IIQQQQIIQQ", 0, 3, 0, 0, strtab_off, 1, 0, 0, 1, 0)
    return ehdr + phdr + b"\x00" * (128 - 120) + img + b"\x00" * (pad + 8) + shdr0 + shdr1


def run_spike(elf_path: Path, stop_pc: int = HALT_ADDR, *, misaligned: bool = False) -> list[dict]:
    with tempfile.NamedTemporaryFile("w", suffix=".cmd", delete=False) as dc:
        dc.write(f"until pc 0 {stop_pc:#x}\nq\n")
        cmd_path = Path(dc.name)
    try:
        cmd = [
            "spike", "-d", f"--debug-cmd={cmd_path}",
            f"--isa={SPIKE_ISA}",
            "--pmpregions=16", "--pmpgranularity=4", "--priv=msu",
            f"-m{BASE_ADDR:#x}:{MEM_SIZE:#x}",
            f"--pc={BASE_ADDR:#x}",
            "--log-commits",
        ]
        if misaligned:
            cmd.append("--misaligned")
        cmd.append(str(elf_path))
        proc = subprocess.run(
            cmd,
            capture_output=True,
            text=True,
            check=True,
        )
    finally:
        cmd_path.unlink(missing_ok=True)

    commits: list[dict] = []
    started = False
    for line in proc.stderr.splitlines():
        m = SPIKE_COMMIT_RE.match(line.strip())
        if not m:
            continue
        priv = int(m.group(1))
        pc = int(m.group(2), 16)
        insn = int(m.group(3), 16)
        tail = m.group(4)
        if not started:
            if pc == BASE_ADDR:
                started = True
            else:
                continue
        rd_wr = 0
        frd_wr = 0
        rd = 0
        val = 0
        rm = SPIKE_REG_RE.search(tail)
        if rm:
            kind, idx, hval = rm.group(1), int(rm.group(2)), int(rm.group(3), 16)
            if kind == "x" and idx != 0:
                rd_wr = 1
                rd = idx
                val = hval
            elif kind == "f":
                frd_wr = 1
                rd = idx
                val = hval
        vm = SPIKE_VEC_PARTIAL_TRAP_RE.search(tail)
        partial_trap = bool(vm and int(vm.group(1), 16) != 0)
        is_vec_lsu = ((insn & 0x7F) in (0x07, 0x27)) and (((insn >> 12) & 0x7) in (0, 5, 6, 7))
        commits.append({
            "priv": priv,
            "pc": pc,
            "insn": insn,
            "rd_write": rd_wr,
            "frd_write": frd_wr,
            "rd": rd,
            "value": val,
            "partial_trap": partial_trap,
            "_vec_lsu_vstart0": bool(vm and is_vec_lsu and " mem " not in tail),
        })
    # Spike logs trapping vector load/store at vstart=0 with c8_vstart=0 and no mem access;
    # mark it as a vector trap when the next retired instruction is not pc+4 (trap entry).
    for i in range(len(commits) - 1):
        if commits[i]["_vec_lsu_vstart0"] and commits[i + 1]["pc"] != commits[i]["pc"] + 4:
            commits[i]["partial_trap"] = True
    for c in commits:
        c.pop("_vec_lsu_vstart0", None)
    return commits


def prologue_words() -> list[int]:
    """Entry at BASE_ADDR: j +8; HALT: j HALT; clear BootROM regs t0/a0/a1; set mtvec=HALT."""
    return [
        rv.JAL(0, 8),               # 0x80000000: j start
        rv.JAL(0, 0),               # 0x80000004: HALT: j HALT
        rv.ADDI(5, 0, 0),           # clear t0 (x5) touched by Spike BootROM
        rv.ADDI(10, 0, 0),          # clear a0 (x10)
        rv.ADDI(11, 0, 0),          # clear a1 (x11)
        rv.AUIPC(28, 0),            # t3 = 0x80000014
        rv.ADDI(28, 28, -16),       # t3 = 0x80000004 (HALT)
        pp.csrrw(0, pp.CSR_MTVEC, 28),
    ]


def build_spike_programs() -> dict[str, tuple[bytes, int]]:
    progs: dict[str, tuple[bytes, int]] = {}

    # 1. RV64M + Zba/Zbb/Zbs + Zicond + Zcb mixed compressed/32-bit torture.
    items: list[tuple[int, int]] = [(32, w) for w in prologue_words()]
    # Data base in x8 = 0x80010000
    items += [
        (32, rv.AUIPC(8, 0x10)),
        (32, rv.ANDI(8, 8, -256)),  # align down to 0x80010000
        (32, rv.ADDI(9, 0, -37)),
        (32, rv.ADDI(10, 0, 19)),
        (32, rv.ADDI(11, 0, 0)),
        (32, rv.LUI(12, 0x12345000)),
        (32, rv.ADDI(12, 12, 0x678)),
        (32, rv.LUI(13, 0x76543000)),
        (32, rv.ADDI(13, 13, 0x210)),
        # RV64M all ops including div0 & signed overflow
        (32, sx.MUL(14, 9, 10)),
        (32, sx.MULH(15, 9, 10)),
        (32, sx.MULHSU(16, 9, 10)),
        (32, sx.MULHU(17, 12, 13)),
        (32, sx.DIV(18, 9, 10)),
        (32, sx.DIVU(19, 12, 10)),
        (32, sx.REM(20, 9, 10)),
        (32, sx.REMU(21, 12, 10)),
        (32, sx.DIV(22, 9, 11)),    # div by 0 -> -1
        (32, sx.REM(23, 9, 11)),    # rem by 0 -> dividend
        (32, sx.MULW(24, 12, 13)),
        (32, sx.DIVW(25, 12, 9)),
        (32, sx.DIVUW(26, 12, 10)),
        (32, sx.REMW(27, 12, 9)),
        (32, sx.REMUW(28, 12, 10)),
        # Zba
        (32, sx.ADD_UW(14, 12, 13)),
        (32, sx.SH1ADD(15, 14, 10)),
        (32, sx.SH2ADD(16, 15, 9)),
        (32, sx.SH3ADD(17, 16, 12)),
        (32, sx.SH1ADD_UW(18, 12, 13)),
        (32, sx.SH2ADD_UW(19, 12, 13)),
        (32, sx.SH3ADD_UW(20, 12, 13)),
        (32, sx.SLLI_UW(21, 12, 5)),
        # Zbb
        (32, sx.ANDN(14, 12, 13)),
        (32, sx.ORN(15, 12, 13)),
        (32, sx.XNOR(16, 12, 13)),
        (32, sx.CLZ(17, 12)),
        (32, sx.CTZ(18, 12)),
        (32, sx.CPOP(19, 12)),
        (32, sx.CLZW(20, 12)),
        (32, sx.CTZW(21, 12)),
        (32, sx.CPOPW(22, 12)),
        (32, sx.MIN(23, 9, 10)),
        (32, sx.MAX(24, 9, 10)),
        (32, sx.MINU(25, 9, 10)),
        (32, sx.MAXU(26, 9, 10)),
        (32, sx.SEXT_B(27, 12)),
        (32, sx.SEXT_H(28, 12)),
        (32, sx.ZEXT_H(29, 12)),
        (32, sx.ROL(14, 12, 10)),
        (32, sx.ROR(15, 12, 10)),
        (32, sx.RORI(16, 12, 13)),
        (32, sx.ROLW(17, 12, 10)),
        (32, sx.RORW(18, 12, 10)),
        (32, sx.RORIW(19, 12, 7)),
        (32, sx.ORC_B(20, 12)),
        (32, sx.REV8(21, 12)),
        # Zbs
        (32, sx.BSET(22, 12, 10)),
        (32, sx.BCLR(23, 22, 10)),
        (32, sx.BINV(24, 12, 10)),
        (32, sx.BEXT(25, 22, 10)),
        (32, sx.BSETI(26, 12, 33)),
        (32, sx.BCLRI(27, 26, 33)),
        (32, sx.BINVI(28, 12, 33)),
        (32, sx.BEXTI(29, 26, 33)),
        # Zicond
        (32, sx.CZERO_EQZ(14, 12, 11)),
        (32, sx.CZERO_EQZ(15, 12, 10)),
        (32, sx.CZERO_NEZ(16, 12, 11)),
        (32, sx.CZERO_NEZ(17, 12, 10)),
        # Zcb compressed ops (uses x8..x15)
        (16, sx.C_SB(9, 8, 0)),
        (16, sx.C_LBU(14, 8, 0)),
        (16, sx.C_SH(12, 8, 2)),
        (16, sx.C_LH(15, 8, 2)),
        (16, sx.C_LHU(13, 8, 2)),
        (16, sx.C_ZEXT_B(14)),
        (16, sx.C_SEXT_B(14)),
        (16, sx.C_ZEXT_H(15)),
        (16, sx.C_SEXT_H(15)),
        (16, sx.C_ZEXT_W(13)),
        (16, sx.C_NOT(13)),
        (16, sx.C_MUL(14, 10)),
        # Loop with 3+ consecutive MULs to stress MDU dispatch split + OoO execution
        (32, rv.ADDI(5, 0, 6)),
        (32, sx.MUL(14, 14, 10)),
        (32, sx.MUL(15, 15, 9)),
        (32, sx.MUL(16, 16, 10)),
        (32, sx.MUL(17, 17, 9)),
        (32, rv.ADDI(5, 5, -1)),
        (32, rv.BNE(5, 0, -20)),
        # CSRW minstret exact non-self-increment check vs Spike
        (32, rv.ADDI(5, 0, 0x123)),
        (32, pp.csrrw(0, 0xb02, 5)),     # csrw minstret, 0x123
        (32, pp.csrrs(6, 0xb02, 0)),     # csrr t1, minstret -> MUST equal 0x123!
        # Self-modifying code across dirty writeback L1D via FENCE.I (Zifencei)
        (32, rv.AUIPC(7, 0)),            # t2 = pc of this auipc
        (32, rv.LUI(5, 0x5a501000)),     # build 0x5a500e93 (addi x29, x0, 0x5a5)
        (32, rv.ADDI(5, 5, -0x16d)),     # 0x5a501000 - 0x16d = 0x5a500e93
        (32, rv.SW(7, 5, 20)),           # overwrite the NOP 20 bytes after auipc (dirty in L1D!)
        (32, 0x0000100F),                # FENCE.I -> flushes dirty L1D + frontend
        (32, rv.ADDI(29, 0, 0)),         # slot at +20 bytes: overwritten to addi x29, x0, 0x5a5!
        (32, rv.ECALL()),
    ]
    progs["spike_rv64gc_m_bitmanip_zicond_zcb"] = (rvc.pack_mixed_stream(items), 11)

    # 2. Dual-FP + FMA + FDIV/FSQRT + Zfa + Zfhmin + FP Load/Store + fflags/FS.
    fp_words: list[int] = prologue_words()
    fp_words += [
        # Enable mstatus.FS = Initial (0x2000)
        rv.LUI(5, 0x2000),
        pp.csrrs(0, pp.CSR_MSTATUS, 5),
        rv.AUIPC(8, 0x10),
        rv.ANDI(8, 8, -256),  # x8 = data RAM base
        # Zfa FLI.S / FLI.D / FLI.H
        fpx.encode("fli.s", 0, 16),     # f0 = 1.0f (tests mutable f0!)
        fpx.encode("fli.s", 1, 20),     # f1 = 2.0f
        fpx.encode("fli.s", 2, 22),     # f2 = 3.0f
        fpx.encode("fli.d", 3, 16),     # f3 = 1.0
        fpx.encode("fli.d", 4, 20),     # f4 = 2.0
        fpx.encode("fli.d", 5, 22),     # f5 = 3.0
        fpx.encode("fcvt.h.s", 6, 0),   # f6 = 1.0h (Zfhmin)
        # Parallel independent FMA/add/mul/div/sqrt across both FP pipes
        fpx.encode("fmadd.s", 7, 0, 1, 2),
        fpx.encode("fmadd.d", 8, 3, 4, 5),
        fpx.encode("fmsub.s", 9, 1, 2, 0),
        fpx.encode("fnmsub.d", 10, 4, 5, 3),
        fpx.encode("fnmadd.s", 11, 0, 2, 1),
        fpx.encode("fadd.s", 12, 7, 9),
        fpx.encode("fsub.d", 13, 8, 10),
        fpx.encode("fmul.s", 14, 12, 11),
        fpx.encode("fdiv.d", 15, 5, 4),
        fpx.encode("fdiv.s", 16, 2, 1),
        fpx.encode("fsqrt.d", 17, 4),
        fpx.encode("fsqrt.s", 18, 1),
        # Int <-> FP conversions & moves (including rs1 = x0!)
        rv.ADDI(12, 0, -42),
        rv.ADDI(13, 0, 1234),
        fpx.encode("fcvt.s.l", 19, 12),
        fpx.encode("fcvt.d.lu", 20, 13),
        fpx.encode("fmv.d.x", 21, 0),   # rs1 = x0 corner case!
        fpx.encode("fcvt.l.s", 14, 19),
        fpx.encode("fcvt.w.d", 15, 20),
        fpx.encode("fmv.x.w", 16, 19),
        fpx.encode("fmv.x.d", 17, 20),
        fpx.encode("fmv.w.x", 21, 16),
        fpx.encode("fmv.d.x", 22, 17),
        fpx.encode("fclass.s", 18, 19),
        fpx.encode("fclass.d", 19, 20),
        # Cross-format conversions including Zfhmin
        fpx.encode("fcvt.d.s", 23, 7),
        fpx.encode("fcvt.s.d", 24, 8),
        fpx.encode("fcvt.h.s", 25, 7),
        fpx.encode("fcvt.s.h", 26, 25),
        fpx.encode("fcvt.h.d", 27, 8),
        fpx.encode("fcvt.d.h", 28, 27),
        fpx.encode("fmv.x.h", 20, 25),
        fpx.encode("fmv.h.x", 29, 20),
        # Zfa FMINM/FMAXM/FLEQ/FLTQ/FROUND/FROUNDNX/FCVTMOD.W.D
        fpx.encode("fminm.s", 30, 0, 1),
        fpx.encode("fmaxm.d", 31, 3, 5),
        fpx.encode("fleq.s", 21, 0, 1),
        fpx.encode("fltq.d", 22, 4, 3),
        fpx.encode("fround.d", 30, 15),
        fpx.encode("froundnx.s", 31, 16),
        fpx.encode("fcvtmod.w.d", 23, 15),
        # FP Stores + STLF FP Loads (FLW/FLD/FLH NaN-boxing)
        fpx.encode("fsw", 7, 8, 0),
        fpx.encode("fsd", 8, 8, 8),
        fpx.encode("fsh", 25, 8, 16),
        fpx.encode("flw", 0, 8, 0),     # overwrite f0 via STLF!
        fpx.encode("fld", 1, 8, 8),
        fpx.encode("flh", 2, 8, 16),
        # Read fflags, frm, fcsr, mstatus (verify FS=Dirty and exact accrued fflags!)
        pp.csrrs(24, 0x001, 0),         # fflags
        pp.csrrs(25, 0x002, 0),         # frm
        pp.csrrs(26, 0x003, 0),         # fcsr
        pp.csrrs(27, pp.CSR_MSTATUS, 0),
        rv.ECALL(),
    ]
    progs["spike_dual_fp_fma_div_zfa_zfhmin"] = (verify_ooo.words_to_bytes(fp_words), 11)

    # 3. M/S/U privilege transitions, medeleg, PMP 16 TOR/NAPOT, trap/MRET/SRET.
    # Layout:
    #   0x80000000: j start
    #   0x80000004: HALT: j HALT
    #   0x80000008..0x80000024: prologue
    #   0x80000040: M_HANDLER (records mcause->s2, mepc->s3, mtval->s4, advances mepc+4, mret)
    #   0x80000080: S_HANDLER (records scause->s5, sepc->s6, advances sepc+4, sret)
    #   0x80000100: S_ENTRY (executes ECALL (delegated to S), then drops to U via SRET)
    #   0x80000140: U_ENTRY (reads allowed PMP region, writes denied PMP region -> StoreAccessFault to M, then ECALL -> M)
    priv_words: list[int] = [rv.ADDI(0, 0, 0)] * 128
    for i, w in enumerate(prologue_words()):
        priv_words[i] = w
    # Main setup at word 8 (0x80000020):
    p = 8
    priv_words[p + 0] = rv.AUIPC(9, 0)                      # s1 = 0x80000020
    priv_words[p + 1] = rv.ADDI(9, 9, -0x20)                # s1 = BASE_ADDR (0x80000000)
    priv_words[p + 2] = rv.ADDI(5, 9, 0x40)                 # t0 = M_HANDLER
    priv_words[p + 3] = pp.csrrw(0, pp.CSR_MTVEC, 5)
    priv_words[p + 4] = rv.ADDI(5, 9, 0x80)                 # t0 = S_HANDLER
    priv_words[p + 5] = pp.csrrw(0, pp.CSR_STVEC, 5)
    priv_words[p + 6] = rv.ADDI(5, 0, 0x200)                # delegate S-ECALL (cause 9) to S-mode
    priv_words[p + 7] = pp.csrrw(0, pp.CSR_MEDELEG, 5)
    # PMP0: TOR [0, BASE+0x10000) RWX (code allowed in S/U)
    # PMP1: TOR [BASE+0x10000, BASE+0x11000) R-only (write in U traps StoreAccessFault!)
    priv_words[p + 8] = rv.LUI(6, 0x10000)
    priv_words[p + 9] = rv.ADD(6, 9, 6)                     # BASE + 0x10000
    priv_words[p + 10] = rv.SRLI(5, 6, 2)
    priv_words[p + 11] = pp.csrrw(0, pp.CSR_PMPADDR0, 5)
    priv_words[p + 12] = rv.LUI(7, 0x1000)
    priv_words[p + 13] = rv.ADD(6, 6, 7)                    # BASE + 0x11000
    priv_words[p + 14] = rv.SRLI(5, 6, 2)
    priv_words[p + 15] = pp.csrrw(0, pp.CSR_PMPADDR1, 5)
    # pmpcfg0: entry0=TOR|R|W|X (0x0f), entry1=TOR|R (0x09) -> 0x090f
    priv_words[p + 16] = rv.ADDI(5, 0, 0x09)
    priv_words[p + 17] = rv.SLLI(5, 5, 8)
    priv_words[p + 18] = rv.ORI(5, 5, 0x0f)
    priv_words[p + 19] = pp.csrrw(0, pp.CSR_PMPCFG0, 5)
    # Enter S-mode at S_ENTRY (BASE + 0x100) via MRET: set mstatus.MPP = 1 (0x0800)
    priv_words[p + 20] = rv.ADDI(5, 9, 0x100)
    priv_words[p + 21] = pp.csrrw(0, pp.CSR_MEPC, 5)
    priv_words[p + 22] = rv.LUI(5, 0x1000)                  # 0x1000
    priv_words[p + 23] = rv.SRLI(5, 5, 1)                   # 0x0800 (MPP=S)
    priv_words[p + 24] = pp.csrrw(0, pp.CSR_MSTATUS, 5)
    priv_words[p + 25] = pp.mret()

    # M_HANDLER at word 16? Wait: p+25 is word 33 (0x84)! Put M_HANDLER at 0x100, S_HANDLER at 0x140, S_ENTRY at 0x180, U_ENTRY at 0x1c0!
    # Re-patch offsets cleanly!
    priv_words[p + 2] = rv.ADDI(5, 9, 0x100)                # M_HANDLER = BASE + 0x100
    priv_words[p + 4] = rv.ADDI(5, 9, 0x140)                # S_HANDLER = BASE + 0x140
    priv_words[p + 20] = rv.ADDI(5, 9, 0x180)               # S_ENTRY = BASE + 0x180

    # M_HANDLER at word 64 (0x80000100):
    mh = 64
    priv_words[mh + 0] = pp.csrrs(18, pp.CSR_MCAUSE, 0)     # s2 = mcause
    priv_words[mh + 1] = pp.csrrs(19, pp.CSR_MEPC, 0)       # s3 = mepc
    priv_words[mh + 2] = pp.csrrs(20, pp.CSR_MTVAL, 0)      # s4 = mtval
    # If mcause == 8 (U-mode ECALL), we're done -> restore mtvec=HALT and execute EBREAK!
    priv_words[mh + 3] = rv.ADDI(5, 0, 8)
    priv_words[mh + 4] = rv.BNE(18, 5, 16)                  # if != 8, resume at mepc+4
    priv_words[mh + 5] = rv.ADDI(5, 9, 4)                   # HALT
    priv_words[mh + 6] = pp.csrrw(0, pp.CSR_MTVEC, 5)
    priv_words[mh + 7] = rv.EBREAK()                        # terminal trap -> jumps to HALT!
    # Resume non-terminal M trap (e.g. PMP StoreAccessFault cause=7): mepc += 4; mret
    priv_words[mh + 8] = rv.ADDI(19, 19, 4)
    priv_words[mh + 9] = pp.csrrw(0, pp.CSR_MEPC, 19)
    priv_words[mh + 10] = pp.mret()

    # S_HANDLER at word 80 (0x80000140):
    sh = 80
    priv_words[sh + 0] = pp.csrrs(21, pp.CSR_SCAUSE, 0)     # s5 = scause (expect 9)
    priv_words[sh + 1] = pp.csrrs(22, pp.CSR_SEPC, 0)       # s6 = sepc
    priv_words[sh + 2] = rv.ADDI(22, 22, 4)
    priv_words[sh + 3] = pp.csrrw(0, pp.CSR_SEPC, 22)
    priv_words[sh + 4] = pp.sret()

    # S_ENTRY at word 96 (0x80000180):
    se = 96
    priv_words[se + 0] = rv.ECALL()                         # S-mode ECALL -> delegated to S_HANDLER!
    # Drop to U-mode at U_ENTRY (BASE + 0x1c0): clear sstatus.SPP (0x100), set sepc, sret
    priv_words[se + 1] = rv.ADDI(5, 9, 0x1c0)
    priv_words[se + 2] = pp.csrrw(0, pp.CSR_SEPC, 5)
    priv_words[se + 3] = rv.ADDI(5, 0, 0x100)
    priv_words[se + 4] = pp.csrrc(0, pp.CSR_SSTATUS, 5)
    priv_words[se + 5] = pp.sret()

    # U_ENTRY at word 112 (0x800001c0):
    ue = 112
    priv_words[ue + 0] = rv.LUI(6, 0x10000)
    priv_words[ue + 1] = rv.ADD(6, 9, 6)                    # BASE + 0x10000 (PMP1: R-only!)
    priv_words[ue + 2] = rv.LD(23, 6, 0)                    # Legal read in PMP1!
    priv_words[ue + 3] = rv.SD(6, 23, 0)                    # Denied write in PMP1 -> StoreAccessFault (7) to M_HANDLER!
    priv_words[ue + 4] = rv.ECALL()                         # U-mode ECALL (8) -> M_HANDLER -> EBREAK -> HALT!

    progs["spike_priv_csr_pmp_trap_mret_sret"] = (verify_ooo.words_to_bytes(priv_words), 3)
    for mmu_name, builder in mvs.MMU_SPIKE_SUITES:
        progs[mmu_name] = (builder(), 3)
    for rvv_name, builder, cause in rvs.RVV_SPIKE_SUITES:
        progs[rvv_name] = (builder(), cause)
    for xpage_name, (builder, cause) in rvx.RVC_XPAGE_SPIKE_SUITES.items():
        progs[xpage_name] = (builder(), cause)
    return progs


def compare_with_spike(name: str, dut_commits: list[dict], spike_commits: list[dict]) -> None:
    # Filter DUT events to architectural retired instructions (trapping insns do not retire in Spike commit log,
    # except mid-vector partial faults where Spike logs non-zero c8_vstart; verify those against DUT trap events).
    dut_ret = [e for e in dut_commits if not e["trap"]]
    spike_ret = [e for e in spike_commits if not e.get("partial_trap", False)]
    spike_pt = [(e["priv"], e["pc"], e["insn"]) for e in spike_commits if e.get("partial_trap", False)]
    if spike_pt:
        dut_traps = [(e["priv"], e["pc"], e["insn"]) for e in dut_commits if e["trap"]]
        for pt in spike_pt:
            if pt not in dut_traps:
                raise AssertionError(
                    f"[{name}] Spike mid-vector vstart trap (priv={pt[0]}, pc=0x{pt[1]:x}, insn=0x{pt[2]:08x}) "
                    f"missing from DUT traps"
                )
    for idx, (d, s) in enumerate(zip(dut_ret, spike_ret)):
        for field in ("priv", "pc", "insn", "rd_write", "frd_write", "rd", "value"):
            dv = d[field]
            sv = s[field]
            if dv != sv:
                raise AssertionError(
                    f"[{name}] commit #{idx} (pc=0x{s['pc']:x}, insn=0x{s['insn']:08x}) "
                    f"{field} mismatch: dut=0x{dv:x} spike=0x{sv:x} "
                    f"(counts dut={len(dut_ret)} spike={len(spike_ret)})"
                )
    if len(dut_ret) != len(spike_ret):
        raise AssertionError(
            f"[{name}] Spike commit count mismatch: dut={len(dut_ret)} spike={len(spike_ret)}"
        )


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, default=REPO_ROOT / "result" / "verify-spike")
    args = parser.parse_args()

    if shutil.which("spike") is None:
        raise RuntimeError("spike not found on PATH; source scripts/a3_env.sh first")

    report: dict[str, object] = {"spike_isa": SPIKE_ISA, "cases": [], "negative_controls": []}
    with tempfile.TemporaryDirectory(prefix="ditdah-a3-spike-") as tmp:
        work = Path(tmp)
        rtl_dir = work / "rtl"
        cfg_path = work / "spike_cfg.json"
        cfg_path.write_text(
            json.dumps({
                "resetVector": BASE_ADDR,
                "enableZvfbfwma": True,
                "memoryRegions": [{
                    "base": str(BASE_ADDR),
                    "size": str(MEM_SIZE),
                    "readable": True,
                    "writable": True,
                    "executable": True,
                    "device": False,
                    "atomic": True,
                    "dataCacheable": True,
                }],
            }, indent=2) + "\n",
            encoding="utf-8",
        )

        t0 = time.monotonic()
        subprocess.run(
            [
                "build-ditdah-a3", "--top", "DitDahA3",
                "--config", str(cfg_path),
                "--trace", "--no-formal-layers",
                "--output", str(rtl_dir),
            ],
            cwd=REPO_ROOT,
            check=True,
        )
        t_rtl = time.monotonic() - t0

        tb_sv = work / "DitDahA3Tb.sv"
        sim_cpp = work / "sim_main.cpp"
        tb_sv.write_text(verify_ooo.TB_SV, encoding="utf-8")
        sim_cpp.write_text(SPIKE_TB_SIM_CPP, encoding="utf-8")

        sv_files = [str(rtl_dir / name) for name in (rtl_dir / "filelist.f").read_text().splitlines() if name.strip()]
        dv_files = [str(rtl_dir / "dv" / name) for name in (rtl_dir / "dv" / "filelist.f").read_text().splitlines() if name.strip()]
        waiver = [str(REPO_ROOT / "rtl" / "hardfloat_lint.vlt")] if (rtl_dir / "DitDahA3FloatLibrary.sv").is_file() else []

        t1 = time.monotonic()
        subprocess.run(
            [
                "verilator", "--cc", "--exe", "--build", "-j", os.environ.get("VERILATOR_JOBS", "4"),
                "--top-module", "DitDahA3Tb",
                "-O1", "-CFLAGS", "-O1",
                "-Wno-WIDTH", "-Wno-UNUSED", "-Wno-UNOPTFLAT", "-Wno-DECLFILENAME",
                *waiver,
                "-I" + str(rtl_dir / "dv"),
                *sv_files, *dv_files, str(tb_sv), str(sim_cpp),
                "--Mdir", str(work / "obj"),
            ],
            cwd=work,
            check=True,
        )
        t_compile = time.monotonic() - t1
        sim_bin = work / "obj" / "VDitDahA3Tb"

        report["rtl_gen_s"] = round(t_rtl, 3)
        report["compile_s"] = round(t_compile, 3)

        sample_dut: list[dict] | None = None
        sample_spike: list[dict] | None = None

        for name, (prog_bytes, exp_cause) in build_spike_programs().items():
            bin_path = work / f"{name}.bin"
            elf_path = work / f"{name}.elf"
            trace_path = work / f"{name}.jsonl"
            bin_path.write_bytes(prog_bytes)
            elf_path.write_bytes(make_elf64(prog_bytes))

            ts = time.monotonic()
            proc = subprocess.run(
                [str(sim_bin), str(bin_path), str(trace_path), "200000", "1", "1"],
                check=True,
                capture_output=True,
                text=True,
            )
            t_sim = time.monotonic() - ts
            stats = json.loads(proc.stdout.strip().splitlines()[-1])

            tc = time.monotonic()
            dut_events = [json.loads(line) for line in trace_path.read_text().splitlines() if line.strip()]
            assert dut_events and dut_events[-1]["trap"] == 1 and dut_events[-1]["cause"] == exp_cause, (
                f"[{name}] expected terminal cause={exp_cause}, got {dut_events[-1] if dut_events else None}"
            )
            spike_commits = run_spike(
                elf_path, HALT_ADDR, misaligned=(name == "spike_rvv_pmp_misaligned_containment")
            )
            compare_with_spike(name, dut_events, spike_commits)
            t_chk = time.monotonic() - tc

            if sample_dut is None:
                sample_dut = dut_events
                sample_spike = spike_commits

            report["cases"].append({
                "name": name,
                "retired": len(spike_commits),
                "cycles": stats["cycles"],
                "ipc": stats["ipc"],
                "sim_s": round(t_sim, 3),
                "spike_chk_s": round(t_chk, 3),
                "status": "PASS",
            })
            print(
                f"PASS {name:34s} spike_commits={len(spike_commits):4d} cycles={stats['cycles']:4d} "
                f"ipc={stats['ipc']:.3f} (sim={t_sim:.3f}s spike={t_chk:.3f}s)"
            )

        # Sub-word (e16/e32) misaligned PMP containment check directly against RISC-V Priv §3.7.1
        # (Spike 1.1.0 pmp_ok steps by 4 bytes and misses len<=4 boundary straddles).
        sub_name = "rtl_rvv_pmp_misaligned_subword_spec"
        sub_bin = work / f"{sub_name}.bin"
        sub_trace = work / f"{sub_name}.jsonl"
        sub_bin.write_bytes(rvs.build_rvv_pmp_misaligned_subword_rtl())
        ts = time.monotonic()
        proc = subprocess.run(
            [str(sim_bin), str(sub_bin), str(sub_trace), "200000", "1", "1"],
            check=True,
            capture_output=True,
            text=True,
        )
        t_sim = time.monotonic() - ts
        stats = json.loads(proc.stdout.strip().splitlines()[-1])
        sub_events = [json.loads(line) for line in sub_trace.read_text().splitlines() if line.strip()]
        assert sub_events and sub_events[-1]["trap"] == 1 and sub_events[-1]["cause"] == 11, (
            f"[{sub_name}] expected terminal cause=11, got {sub_events[-1] if sub_events else None}"
        )
        a2_writes = [e["value"] for e in sub_events if e["rd_write"] and e["rd"] == 12]
        assert a2_writes and a2_writes[-1] == 12, (
            f"[{sub_name}] expected a2=12 (12 subword PMP faults, 0 errors), got {a2_writes[-1] if a2_writes else None}"
        )
        report["cases"].append({
            "name": sub_name,
            "retired": stats["retired"],
            "cycles": stats["cycles"],
            "ipc": stats["ipc"],
            "sim_s": round(t_sim, 3),
            "spike_chk_s": 0.0,
            "status": "PASS",
        })
        print(
            f"PASS {sub_name:34s} retired={stats['retired']:4d} cycles={stats['cycles']:4d} "
            f"ipc={stats['ipc']:.3f} (sim={t_sim:.3f}s faults=12/12)"
        )

        # Negative self-control against Spike: 1-bit value corruption must fail.
        assert sample_dut is not None and sample_spike is not None
        mutated = [dict(e, value=e["value"] ^ 1) if i == 10 else e for i, e in enumerate(sample_dut)]
        caught = False
        try:
            compare_with_spike("neg_spike_corrupt_value", mutated, sample_spike)
        except AssertionError:
            caught = True
        if not caught:
            raise RuntimeError("Spike negative control failed to trigger mismatch")
        report["negative_controls"].append({"name": "corrupt_commit_vs_spike", "status": "CAUGHT"})
        print("PASS negative_control:corrupt_commit_vs_spike (mismatch caught)")

    args.output.mkdir(parents=True, exist_ok=True)
    out_path = args.output / "verify_spike.json"
    out_path.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
    print(f"All real Spike tandem checks passed -> {out_path}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
