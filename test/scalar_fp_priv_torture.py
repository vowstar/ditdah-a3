#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""Deterministic end-to-end torture programs for an RV64GC core with
BitManip (Zba/Zbb/Zbs), Zicond, Zcb, F/D/Zfa/Zfhmin, M/S/U privilege,
Zicsr and PMP.

``generate_torture_programs()`` returns five self-checking bare-metal programs as
``(name, code_bytes, init_mem, expected_cause, min_retired)`` tuples:

* ``rv64m_bitmanip_zicond_zcb``   - every RV64M / Zba / Zbb / Zbs /
  Zicond / Zcb operation, wrong-path poison blocks behind data-dependent
  branches, a backward multiply/divide loop; ends with ``ECALL`` (cause 11).
* ``dual_fp_fma_div_zfa_zfhmin``  - mstatus.FS = Initial, interleaved
  single/double FMA, divide, square root, conversions (int, f16, f32, f64),
  Zfa, NaN-boxing, fflags / frm / fcsr and FP loads / stores; ends with
  ``ECALL`` (cause 11).
* ``priv_csr_trap_mret_sret``     - Zicsr on M/S CSRs, M -> S via MRET,
  delegated S-mode ECALL, S -> U via SRET, U-mode ECALL to M; ends with
  ``EBREAK`` (cause 3).
* ``pmp16_tor_na4_napot_lock``    - 16 PMP entries (TOR, NA4, NAPOT,
  priority, partial match, execute-only, locked entry), S/U accesses with
  precise load / store / fetch access faults; ends with ``EBREAK`` (cause 3).
* ``ooo_precise_exception_with_fp_mdu`` - long-latency DIV, FDIV.D,
  FMADD.D and stores on both sides of illegal-instruction and misaligned-load
  traps; a snapshot trap handler proves that the architectural integer
  registers, FP registers, fflags and memory are exact; ends with ``EBREAK``
  (cause 3).

Program contract
----------------
* Flat little-endian RAM of ``MEM_SIZE`` bytes.  Code starts at the reset
  vector ``CODE_BASE`` and stays below ``DATA_BASE``; ``init_mem`` maps a
  byte address to a ``bytes`` chunk that must be loaded before reset.
* Fixed layout at the reset vector::

      0x0  j     start
      0x4  HALT: j HALT            # parking loop used as the final mtvec
      0x8  FAIL: ...               # failure stub
           MHANDLER / SHANDLER     # trap handlers (privileged programs)

* Every check is emitted as::

      li    t6, <expected>
      beq   <reg>, t6, 1f
      jal   gp, FAIL               # gp = address of the failing check + 4
  1:  add   s10, s10, <reg>        # checksum 0: running sum
      slli  t6, s11, 5             # checksum 1: rotl(s11, 5) ^ value
      srli  s11, s11, 59
      or    s11, s11, t6
      xor   s11, s11, <reg>

  Both checksums are compared with their predicted non-zero values right
  before the final trapping instruction.
* Pass / fail signalling: the final trap is taken with ``mtvec = HALT``.
  User-level programs pass with ``ECALL`` (11) and fail with ``EBREAK`` (3);
  privileged programs pass with ``EBREAK`` (3) and fail with an M-mode
  ``ECALL`` (11).  No intermediate trap of a passing run uses cause 3 or 11,
  so a harness may stop at the first trap with cause 3 or 11.
* ``min_retired`` is the exact number of instructions retired before the
  final trapping instruction (trapping instructions never retire).
* Generic trap handlers copy ``xcause/xepc/xtval`` into ``t3/t4/t5`` and
  jump to the continuation address held in ``s9``.  Every intentional trap
  is preceded by ``auipc s9, 0 ; addi s9, s9, <distance>``.

Architectural assumptions: RV64GC + Zba/Zbb/Zbs/Zicond/Zcb/Zfa/Zfhmin, M/S/U
modes, ``satp`` Bare, at least 16 PMP entries with granularity G = 0,
misaligned loads raise address-misaligned exceptions, ``xtval`` is either
zero or the architecturally defined value.

Generation co-simulates every emitted instruction on a built-in
instruction-set model, so expected values are cross-checked against the
reference evaluators of the helper modules while the program is being
assembled.  Run ``python3 -B scalar_fp_priv_torture.py`` for the self-test.
"""

from __future__ import annotations

import math
import struct
import sys
from dataclasses import dataclass, field
from fractions import Fraction
from typing import Dict, List, Optional, Sequence, Tuple

import fp_ext_helpers as fpx
import priv_pmp_helpers as pp
import rv64_scalar_ext_helpers as sx

__all__ = [
    "MEM_SIZE", "CODE_BASE", "DATA_BASE", "HALT_ADDR", "FAIL_ADDR",
    "TortureProgram", "Hart", "li_sequence", "fp_arith",
    "build_torture_programs", "generate_torture_programs", "run_image",
]

MASK16 = 0xFFFF
MASK32 = 0xFFFF_FFFF
MASK64 = 0xFFFF_FFFF_FFFF_FFFF

MEM_SIZE = 1 << 20
CODE_BASE = 0x0000_0000
DATA_BASE = 0x0001_0000
CODE_LIMIT = DATA_BASE
HALT_ADDR = CODE_BASE + 4
FAIL_ADDR = CODE_BASE + 8

CAUSE_FETCH_ACCESS = 1
CAUSE_ILLEGAL = 2
CAUSE_BREAKPOINT = 3
CAUSE_MISALIGNED_LOAD = 4
CAUSE_LOAD_ACCESS = 5
CAUSE_MISALIGNED_STORE = 6
CAUSE_STORE_ACCESS = 7
CAUSE_ECALL_U = 8
CAUSE_ECALL_S = 9
CAUSE_ECALL_M = 11

PRIV_U, PRIV_S, PRIV_M = pp.PRIV_U, pp.PRIV_S, pp.PRIV_M

# Integer registers
ZERO, RA, SP, GP, TP, T0, T1, T2 = range(8)
S0, S1, A0, A1, A2, A3, A4, A5, A6, A7 = range(8, 18)
S2, S3, S4, S5, S6, S7, S8, S9, S10, S11 = range(18, 28)
T3, T4, T5, T6 = range(28, 32)

CK0, CK1 = S10, S11          # checksum registers
TCHK = T6                    # expected-value temporary of every check
FAIL_LINK = GP               # link register of the failure jump
CONT = S9                    # trap continuation address
TMP = TP                     # builder scratch register
RESERVED = {GP, TP, CK0, CK1, TCHK}

CK0_SEED = 0x6D34_7A1C_0B5E_93F1
CK1_SEED = 0x2C9E_41D7_A58B_06E3

# mstatus fields
MS_SIE = 1 << 1
MS_MIE = 1 << 3
MS_SPIE = 1 << 5
MS_MPIE = 1 << 7
MS_SPP = 1 << 8
MS_MPP = 3 << 11
MS_FS = 3 << 13
MS_MPRV = 1 << 17
MS_SUM = 1 << 18
MS_MXR = 1 << 19
MS_TVM = 1 << 20
MS_TW = 1 << 21
MS_TSR = 1 << 22
MS_UXL = 3 << 32
MS_SXL = 3 << 34
MS_SD = 1 << 63
FS_INITIAL = 1 << 13
FS_DIRTY = 3 << 13
MS_WMASK = (MS_SIE | MS_MIE | MS_SPIE | MS_MPIE | MS_SPP | MS_MPP | MS_FS | MS_MPRV
            | MS_SUM | MS_MXR | MS_TVM | MS_TW | MS_TSR)
SS_RMASK = MS_SIE | MS_SPIE | MS_SPP | MS_FS | MS_SUM | MS_MXR | MS_UXL | MS_SD
SS_WMASK = MS_SIE | MS_SPIE | MS_SPP | MS_FS | MS_SUM | MS_MXR
MS_KNOWN = MS_SIE | MS_MIE | MS_SPIE | MS_MPIE | MS_SPP | MS_MPP | MS_FS | MS_MPRV | MS_SUM | MS_MXR
MEDELEG_WMASK = 0xB3FF  # standard synchronous exceptions except ECALL from M

CSR_MSTATUS = pp.CSR_MSTATUS
CSR_MEDELEG = pp.CSR_MEDELEG
CSR_MIDELEG = pp.CSR_MIDELEG
CSR_MIE = pp.CSR_MIE
CSR_MTVEC = pp.CSR_MTVEC
CSR_MSCRATCH = pp.CSR_MSCRATCH
CSR_MEPC = pp.CSR_MEPC
CSR_MCAUSE = pp.CSR_MCAUSE
CSR_MTVAL = pp.CSR_MTVAL
CSR_SSTATUS = pp.CSR_SSTATUS
CSR_STVEC = pp.CSR_STVEC
CSR_SSCRATCH = pp.CSR_SSCRATCH
CSR_SEPC = pp.CSR_SEPC
CSR_SCAUSE = pp.CSR_SCAUSE
CSR_STVAL = pp.CSR_STVAL
CSR_SATP = pp.CSR_SATP
CSR_MVENDORID = pp.CSR_MVENDORID
CSR_FFLAGS = fpx.CSR_FFLAGS
CSR_FRM = fpx.CSR_FRM
CSR_FCSR = fpx.CSR_FCSR

RM_RNE, RM_RTZ, RM_RDN, RM_RUP, RM_RMM, RM_DYN = (fpx.RM_RNE, fpx.RM_RTZ, fpx.RM_RDN,
                                                  fpx.RM_RUP, fpx.RM_RMM, fpx.RM_DYN)
NX, UF, OF, DZ, NV = fpx.FFLAG_NX, fpx.FFLAG_UF, fpx.FFLAG_OF, fpx.FFLAG_DZ, fpx.FFLAG_NV


class GenError(Exception):
    """Raised when a program cannot be generated consistently."""


# ---------------------------------------------------------------------------
# Integer helpers and deterministic PRNG
# ---------------------------------------------------------------------------
def u64(value: int) -> int:
    return value & MASK64


def sext(value: int, bits: int) -> int:
    sign = 1 << (bits - 1)
    value &= (1 << bits) - 1
    return (value ^ sign) - sign


def rotl64(value: int, amount: int) -> int:
    value &= MASK64
    return ((value << amount) | (value >> (64 - amount))) & MASK64


def f64_bits(value: float) -> int:
    return struct.unpack("<Q", struct.pack("<d", value))[0]


def f32_bits(value: float) -> int:
    return struct.unpack("<I", struct.pack("<f", value))[0]


class SplitMix64:
    """Portable PRNG; the generated programs never depend on host randomness."""

    def __init__(self, seed: int) -> None:
        self.state = seed & MASK64

    def next64(self) -> int:
        self.state = (self.state + 0x9E3779B97F4A7C15) & MASK64
        z = self.state
        z = ((z ^ (z >> 30)) * 0xBF58476D1CE4E5B9) & MASK64
        z = ((z ^ (z >> 27)) * 0x94D049BB133111EB) & MASK64
        return z ^ (z >> 31)

    def below(self, n: int) -> int:
        return self.next64() % n


# ---------------------------------------------------------------------------
# Base RV64I encoders (store operand order follows rv64i_model: base, data)
# ---------------------------------------------------------------------------
def _chk_reg(*regs: int) -> None:
    for r in regs:
        if not isinstance(r, int) or not 0 <= r <= 31:
            raise ValueError("bad register %r" % (r,))


def _enc_r(op: int, rd: int, f3: int, rs1: int, rs2: int, f7: int) -> int:
    _chk_reg(rd, rs1, rs2)
    return (f7 << 25) | (rs2 << 20) | (rs1 << 15) | (f3 << 12) | (rd << 7) | op


def _enc_i(op: int, rd: int, f3: int, rs1: int, imm: int) -> int:
    _chk_reg(rd, rs1)
    if not -2048 <= imm <= 2047:
        raise ValueError("I-immediate out of range: %d" % imm)
    return ((imm & 0xFFF) << 20) | (rs1 << 15) | (f3 << 12) | (rd << 7) | op


def _enc_s(op: int, f3: int, rs1: int, rs2: int, imm: int) -> int:
    _chk_reg(rs1, rs2)
    if not -2048 <= imm <= 2047:
        raise ValueError("S-immediate out of range: %d" % imm)
    imm &= 0xFFF
    return ((imm >> 5) << 25) | (rs2 << 20) | (rs1 << 15) | (f3 << 12) | ((imm & 0x1F) << 7) | op


def _enc_b(f3: int, rs1: int, rs2: int, off: int) -> int:
    _chk_reg(rs1, rs2)
    if off % 2 or not -4096 <= off <= 4094:
        raise ValueError("branch offset out of range: %d" % off)
    imm = off & 0x1FFF
    return ((((imm >> 12) & 1) << 31) | (((imm >> 5) & 0x3F) << 25) | (rs2 << 20) | (rs1 << 15)
            | (f3 << 12) | (((imm >> 1) & 0xF) << 8) | (((imm >> 11) & 1) << 7) | 0x63)


def _enc_u(op: int, rd: int, imm20: int) -> int:
    _chk_reg(rd)
    if not -(1 << 19) <= imm20 <= 0xFFFFF:
        raise ValueError("U-immediate out of range: %d" % imm20)
    return ((imm20 & 0xFFFFF) << 12) | (rd << 7) | op


def _enc_j(rd: int, off: int) -> int:
    _chk_reg(rd)
    if off % 2 or not -(1 << 20) <= off < (1 << 20):
        raise ValueError("jump offset out of range: %d" % off)
    imm = off & 0x1FFFFF
    return ((((imm >> 20) & 1) << 31) | (((imm >> 1) & 0x3FF) << 21) | (((imm >> 11) & 1) << 20)
            | (((imm >> 12) & 0xFF) << 12) | (rd << 7) | 0x6F)


def LUI(rd: int, imm20: int) -> int: return _enc_u(0x37, rd, imm20)
def AUIPC(rd: int, imm20: int) -> int: return _enc_u(0x17, rd, imm20)
def JAL(rd: int, off: int) -> int: return _enc_j(rd, off)
def JALR(rd: int, rs1: int, imm: int = 0) -> int: return _enc_i(0x67, rd, 0, rs1, imm)
def BEQ(rs1: int, rs2: int, off: int) -> int: return _enc_b(0, rs1, rs2, off)
def BNE(rs1: int, rs2: int, off: int) -> int: return _enc_b(1, rs1, rs2, off)
def BLT(rs1: int, rs2: int, off: int) -> int: return _enc_b(4, rs1, rs2, off)
def BGE(rs1: int, rs2: int, off: int) -> int: return _enc_b(5, rs1, rs2, off)
def BLTU(rs1: int, rs2: int, off: int) -> int: return _enc_b(6, rs1, rs2, off)
def BGEU(rs1: int, rs2: int, off: int) -> int: return _enc_b(7, rs1, rs2, off)
def LB(rd: int, rs1: int, imm: int) -> int: return _enc_i(0x03, rd, 0, rs1, imm)
def LH(rd: int, rs1: int, imm: int) -> int: return _enc_i(0x03, rd, 1, rs1, imm)
def LW(rd: int, rs1: int, imm: int) -> int: return _enc_i(0x03, rd, 2, rs1, imm)
def LD(rd: int, rs1: int, imm: int) -> int: return _enc_i(0x03, rd, 3, rs1, imm)
def LBU(rd: int, rs1: int, imm: int) -> int: return _enc_i(0x03, rd, 4, rs1, imm)
def LHU(rd: int, rs1: int, imm: int) -> int: return _enc_i(0x03, rd, 5, rs1, imm)
def LWU(rd: int, rs1: int, imm: int) -> int: return _enc_i(0x03, rd, 6, rs1, imm)
def SB(rs1: int, rs2: int, imm: int) -> int: return _enc_s(0x23, 0, rs1, rs2, imm)
def SH(rs1: int, rs2: int, imm: int) -> int: return _enc_s(0x23, 1, rs1, rs2, imm)
def SW(rs1: int, rs2: int, imm: int) -> int: return _enc_s(0x23, 2, rs1, rs2, imm)
def SD(rs1: int, rs2: int, imm: int) -> int: return _enc_s(0x23, 3, rs1, rs2, imm)
def ADDI(rd: int, rs1: int, imm: int) -> int: return _enc_i(0x13, rd, 0, rs1, imm)
def SLTI(rd: int, rs1: int, imm: int) -> int: return _enc_i(0x13, rd, 2, rs1, imm)
def SLTIU(rd: int, rs1: int, imm: int) -> int: return _enc_i(0x13, rd, 3, rs1, imm)
def XORI(rd: int, rs1: int, imm: int) -> int: return _enc_i(0x13, rd, 4, rs1, imm)
def ORI(rd: int, rs1: int, imm: int) -> int: return _enc_i(0x13, rd, 6, rs1, imm)
def ANDI(rd: int, rs1: int, imm: int) -> int: return _enc_i(0x13, rd, 7, rs1, imm)


def _shamt(sh: int, bits: int) -> int:
    if not 0 <= sh < (1 << bits):
        raise ValueError("shift amount out of range: %d" % sh)
    return sh


def SLLI(rd: int, rs1: int, sh: int) -> int: return _enc_i(0x13, rd, 1, rs1, _shamt(sh, 6))
def SRLI(rd: int, rs1: int, sh: int) -> int: return _enc_i(0x13, rd, 5, rs1, _shamt(sh, 6))
def SRAI(rd: int, rs1: int, sh: int) -> int: return _enc_i(0x13, rd, 5, rs1, sext(0x400 | _shamt(sh, 6), 12))
def ADDIW(rd: int, rs1: int, imm: int) -> int: return _enc_i(0x1B, rd, 0, rs1, imm)
def SLLIW(rd: int, rs1: int, sh: int) -> int: return _enc_i(0x1B, rd, 1, rs1, _shamt(sh, 5))
def SRLIW(rd: int, rs1: int, sh: int) -> int: return _enc_i(0x1B, rd, 5, rs1, _shamt(sh, 5))
def SRAIW(rd: int, rs1: int, sh: int) -> int: return _enc_i(0x1B, rd, 5, rs1, sext(0x400 | _shamt(sh, 5), 12))
def ADD(rd: int, rs1: int, rs2: int) -> int: return _enc_r(0x33, rd, 0, rs1, rs2, 0x00)
def SUB(rd: int, rs1: int, rs2: int) -> int: return _enc_r(0x33, rd, 0, rs1, rs2, 0x20)
def SLL(rd: int, rs1: int, rs2: int) -> int: return _enc_r(0x33, rd, 1, rs1, rs2, 0x00)
def SLT(rd: int, rs1: int, rs2: int) -> int: return _enc_r(0x33, rd, 2, rs1, rs2, 0x00)
def SLTU(rd: int, rs1: int, rs2: int) -> int: return _enc_r(0x33, rd, 3, rs1, rs2, 0x00)
def XOR(rd: int, rs1: int, rs2: int) -> int: return _enc_r(0x33, rd, 4, rs1, rs2, 0x00)
def SRL(rd: int, rs1: int, rs2: int) -> int: return _enc_r(0x33, rd, 5, rs1, rs2, 0x00)
def SRA(rd: int, rs1: int, rs2: int) -> int: return _enc_r(0x33, rd, 5, rs1, rs2, 0x20)
def OR(rd: int, rs1: int, rs2: int) -> int: return _enc_r(0x33, rd, 6, rs1, rs2, 0x00)
def AND(rd: int, rs1: int, rs2: int) -> int: return _enc_r(0x33, rd, 7, rs1, rs2, 0x00)
def ADDW(rd: int, rs1: int, rs2: int) -> int: return _enc_r(0x3B, rd, 0, rs1, rs2, 0x00)
def SUBW(rd: int, rs1: int, rs2: int) -> int: return _enc_r(0x3B, rd, 0, rs1, rs2, 0x20)
def FENCE() -> int: return 0x0FF0000F
def ECALL() -> int: return pp.ecall()
def EBREAK() -> int: return pp.ebreak()
def MRET() -> int: return pp.mret()
def SRET() -> int: return pp.sret()


C_NOP = 0x0001
C_EBREAK = 0x9002


def li_sequence(rd: int, value: int) -> List[int]:
    """Shortest-form LUI/ADDI(W)/SLLI sequence loading a 64-bit constant."""
    return _li(rd, sext(value, 64))


def _li(rd: int, v: int) -> List[int]:
    if -2048 <= v <= 2047:
        return [ADDI(rd, ZERO, v)]
    lo = sext(v, 12)
    if -(1 << 31) <= v < (1 << 31):
        seq = [LUI(rd, ((v - lo) >> 12) & 0xFFFFF)]
        if lo:
            seq.append(ADDIW(rd, rd, lo))
        return seq
    hi = (v - lo) >> 12
    sh = 12
    while hi % 2 == 0:
        hi >>= 1
        sh += 1
    seq = _li(rd, hi) + [SLLI(rd, rd, sh)]
    if lo:
        seq.append(ADDI(rd, rd, lo))
    return seq


# ---------------------------------------------------------------------------
# IEEE-754 arithmetic reference (bit exact, all rounding modes)
# ---------------------------------------------------------------------------
_FMA_OPS = ("fmadd", "fmsub", "fnmsub", "fnmadd")
_INT_KINDS = ("W", "WU", "L", "LU")


def _fp_sum(fmt: str, rm: int, s1: int, inf1: bool, m1, s2: int, inf2: bool, m2) -> Tuple[int, int]:
    width, ebits, mbits = fpx.FMT_INFO[fmt]
    if inf1 or inf2:
        if inf1 and inf2 and s1 != s2:
            return fpx.CANON_QNAN[fmt], NV
        s = s1 if inf1 else s2
        return (s << (width - 1)) | (((1 << ebits) - 1) << mbits), 0
    v = (-m1 if s1 else m1) + (-m2 if s2 else m2)
    if v == 0:
        if m1 == 0 and m2 == 0 and s1 == s2:
            return s1 << (width - 1), 0
        return (1 if rm == RM_RDN else 0) << (width - 1), 0
    return fpx.round_to_format(1 if v < 0 else 0, abs(v), fmt, rm)


def _fp_sqrt_mag(mag: Fraction, mbits: int) -> Fraction:
    """Value whose rounding equals the correctly rounded square root."""
    p = mbits + 1
    e = mag.numerator.bit_length() - mag.denominator.bit_length()
    k = max(0, (2 * (p + 4) - e) // 2 + 1)
    scaled_num = mag.numerator * (4 ** k)
    n = scaled_num // mag.denominator
    r = math.isqrt(n)
    exact = (n * mag.denominator == scaled_num) and r * r == n
    if exact:
        return Fraction(r, 2 ** k)
    return Fraction(2 * r + 1, 2 ** (k + 1))


def fp_arith(op: str, fmt: str, ops: Sequence[int], rm: int) -> Tuple[int, int]:
    """Golden FADD/FSUB/FMUL/FDIV/FSQRT/F[N]MADD/F[N]MSUB; returns (bits, fflags)."""
    if rm not in fpx.STATIC_RMS:
        raise ValueError("static rounding mode required")
    width, ebits, mbits = fpx.FMT_INFO[fmt]
    canon = fpx.CANON_QNAN[fmt]
    dec = [fpx.decode_fp(b, fmt) for b in ops]
    cats = [c for _, c, _ in dec]
    snan = "snan" in cats
    anynan = snan or "qnan" in cats

    def inf(s: int) -> int:
        return (s << (width - 1)) | (((1 << ebits) - 1) << mbits)

    if op in _FMA_OPS:
        (sa, ca, ma), (sb, cb, mb), (sc, cc, mc) = dec
        if {ca, cb} == {"inf", "zero"}:
            return canon, NV
        if anynan:
            return canon, NV if snan else 0
        sp = sa ^ sb ^ (1 if op in ("fnmsub", "fnmadd") else 0)
        sc ^= 1 if op in ("fmsub", "fnmadd") else 0
        pinf = "inf" in (ca, cb)
        return _fp_sum(fmt, rm, sp, pinf, None if pinf else ma * mb, sc, cc == "inf", mc)
    if anynan:
        return canon, NV if snan else 0
    if op in ("fadd", "fsub"):
        (sa, ca, ma), (sb, cb, mb) = dec
        if op == "fsub":
            sb ^= 1
        return _fp_sum(fmt, rm, sa, ca == "inf", ma, sb, cb == "inf", mb)
    if op == "fmul":
        (sa, ca, ma), (sb, cb, mb) = dec
        s = sa ^ sb
        if {ca, cb} == {"inf", "zero"}:
            return canon, NV
        if "inf" in (ca, cb):
            return inf(s), 0
        if "zero" in (ca, cb):
            return s << (width - 1), 0
        return fpx.round_to_format(s, ma * mb, fmt, rm)
    if op == "fdiv":
        (sa, ca, ma), (sb, cb, mb) = dec
        s = sa ^ sb
        if (ca == "inf" and cb == "inf") or (ca == "zero" and cb == "zero"):
            return canon, NV
        if ca == "inf":
            return inf(s), 0
        if cb == "inf":
            return s << (width - 1), 0
        if cb == "zero":
            return inf(s), DZ
        if ca == "zero":
            return s << (width - 1), 0
        return fpx.round_to_format(s, ma / mb, fmt, rm)
    if op == "fsqrt":
        (sa, ca, ma), = dec
        if ca == "zero":
            return sa << (width - 1), 0
        if sa:
            return canon, NV
        if ca == "inf":
            return inf(0), 0
        return fpx.round_to_format(0, _fp_sqrt_mag(ma, mbits), fmt, rm)
    raise ValueError("unknown FP arithmetic op %r" % op)


def fp_src_formats(mn: str) -> List[str]:
    """Source operand formats ('H'/'S'/'D' unboxed FP, 'X' integer)."""
    parts = mn.split(".")
    base = parts[0]
    if base == "fcvt":
        src = parts[2].upper()
        return ["X"] if src in _INT_KINDS else [src]
    if base == "fcvtmod":
        return ["D"]
    fmt = parts[-1].upper()
    n = 3 if base in _FMA_OPS else 1 if base in ("fsqrt", "fclass", "fround", "froundnx") else 2
    return [fmt] * n


def fp_eval(mn: str, srcs: Sequence[int], rm: Optional[int]) -> Tuple[str, int, int]:
    """Evaluate an FP computational instruction on unboxed sources.

    Returns ``(dest, value, fflags)``; ``dest`` is 'f' (value already
    NaN-boxed for the 64-bit FP register file) or 'x' (64-bit integer).
    """
    parts = mn.split(".")
    base = parts[0]
    if base == "fcvt":
        dst, src = parts[1].upper(), parts[2].upper()
        if dst in _INT_KINDS:
            v, fl = fpx.golden_fcvt_to_int(srcs[0], src, dst, rm)
            return "x", u64(v), fl
        if src in _INT_KINDS:
            bits, fl = fpx.golden_fcvt_from_int(srcs[0], src, dst, rm)
        else:
            bits, fl = fpx.golden_fcvt_fp(srcs[0], src, dst, rm)
        return "f", fpx.box(bits, dst), fl
    if base == "fcvtmod":
        v, fl = fpx.golden_fcvtmod_w_d(srcs[0])
        return "x", u64(v), fl
    fmt = parts[-1].upper()
    if base in ("fadd", "fsub", "fmul", "fdiv", "fsqrt") + _FMA_OPS:
        bits, fl = fp_arith(base, fmt, srcs, rm)
        return "f", fpx.box(bits, fmt), fl
    if base in ("fsgnj", "fsgnjn", "fsgnjx"):
        return "f", fpx.box(fpx.golden_fsgnj(base, srcs[0], srcs[1], fmt), fmt), 0
    if base in ("fmin", "fmax", "fminm", "fmaxm"):
        bits, fl = fpx.golden_fminmax(base, srcs[0], srcs[1], fmt)
        return "f", fpx.box(bits, fmt), fl
    if base in ("feq", "flt", "fle", "fltq", "fleq"):
        v, fl = fpx.golden_fcompare(base, srcs[0], srcs[1], fmt)
        return "x", v, fl
    if base == "fclass":
        return "x", fpx.golden_fclass(srcs[0], fmt), 0
    if base in ("fround", "froundnx"):
        bits, fl = fpx.golden_fround(srcs[0], fmt, rm, base == "froundnx")
        return "f", fpx.box(bits, fmt), fl
    raise ValueError("fp_eval cannot evaluate %r" % mn)


# ---------------------------------------------------------------------------
# Decoder (tables derived from the helper encoders)
# ---------------------------------------------------------------------------
class Insn:
    __slots__ = ("mn", "width", "rd", "rs1", "rs2", "rs3", "imm", "rm", "spec", "src")

    def __init__(self, mn: str, width: int, rd: int = 0, rs1: int = 0, rs2: int = 0,
                 rs3: int = 0, imm: int = 0, rm: int = 0, spec=None, src: str = "base") -> None:
        self.mn, self.width, self.rd, self.rs1, self.rs2 = mn, width, rd, rs1, rs2
        self.rs3, self.imm, self.rm, self.spec, self.src = rs3, imm, rm, spec, src


_FP_MASK = {"fff_rm": 0xFE00007F, "fff": 0xFE00707F, "ff_rm": 0xFFF0007F, "xff": 0xFE00707F,
            "xf": 0xFFF0707F, "xf_rm": 0xFFF0007F, "fx": 0xFFF0707F, "fx_rm": 0xFFF0007F,
            "ffff_rm": 0x0600007F, "load": 0x0000707F, "store": 0x0000707F, "fli": 0xFFF0707F}


def _build_tables():
    t32, t16 = [], []
    for name, spec in sx.INSTRUCTIONS.items():
        k = spec.kind
        if k == "rr":
            t32.append((0xFE00707F, spec.encode(0, 0, 0), name, spec, "sx"))
        elif k == "r1":
            t32.append((0xFFF0707F, spec.encode(0, 0), name, spec, "sx"))
        elif k == "sh6":
            t32.append((0xFC00707F, spec.encode(0, 0, 0), name, spec, "sx"))
        elif k == "sh5":
            t32.append((0xFE00707F, spec.encode(0, 0, 0), name, spec, "sx"))
        elif k in ("c_ld", "c_st"):
            mask = 0xFC43 if name in ("c.lhu", "c.lh", "c.sh") else 0xFC03
            t16.append((mask, spec.encode(8, 8, 0), name, spec, "sx"))
        elif k == "c_r1":
            t16.append((0xFC7F, spec.encode(8), name, spec, "sx"))
        elif k == "c_rr":
            t16.append((0xFC63, spec.encode(8, 8), name, spec, "sx"))
        else:
            raise GenError("unknown scalar kind %s" % k)
    for name, spec in fpx.INSTRUCTIONS.items():
        if spec.kind in ("csr", "csri"):
            continue
        nops = len([o for o in spec.operands if o != "rm"])
        word = spec.encode(*([0] * nops))
        if spec.has_rm:
            word &= ~0x7000
        t32.append((_FP_MASK[spec.kind], word, name, spec, "fp"))
    for tab in (t32, t16):
        tab.sort(key=lambda e: -bin(e[0]).count("1"))
    return t32, t16


_T32, _T16 = _build_tables()

_BRANCH = {0: "beq", 1: "bne", 4: "blt", 5: "bge", 6: "bltu", 7: "bgeu"}
_LOADS = {0: "lb", 1: "lh", 2: "lw", 3: "ld", 4: "lbu", 5: "lhu", 6: "lwu"}
_STORES = {0: "sb", 1: "sh", 2: "sw", 3: "sd"}
_OPIMM = {0: "addi", 2: "slti", 3: "sltiu", 4: "xori", 6: "ori", 7: "andi"}
_OP = {0: "add", 1: "sll", 2: "slt", 3: "sltu", 4: "xor", 5: "srl", 6: "or", 7: "and"}
_CSR_F3 = {1: "csrrw", 2: "csrrs", 3: "csrrc", 5: "csrrwi", 6: "csrrsi", 7: "csrrci"}
_SYS_WORDS = {0x00000073: "ecall", 0x00100073: "ebreak", 0x30200073: "mret",
              0x10200073: "sret", 0x10500073: "wfi"}


def _decode32(w: int) -> Optional[Insn]:
    op = w & 0x7F
    rd, f3, rs1, rs2, f7 = (w >> 7) & 31, (w >> 12) & 7, (w >> 15) & 31, (w >> 20) & 31, w >> 25
    for mask, match, name, spec, src in _T32:
        if w & mask == match:
            if src == "fp" and spec.has_rm and f3 not in spec.allowed_rm:
                return None
            imm = sext(w >> 20, 12)
            if spec.kind == "store":
                imm = sext(((w >> 25) << 5) | ((w >> 7) & 31), 12)
            return Insn(name, 32, rd, rs1, rs2, w >> 27, imm, f3, spec, src)
    imm_i = sext(w >> 20, 12)
    if op == 0x37:
        return Insn("lui", 32, rd, imm=sext(w & 0xFFFFF000, 32))
    if op == 0x17:
        return Insn("auipc", 32, rd, imm=sext(w & 0xFFFFF000, 32))
    if op == 0x6F:
        imm = ((w >> 31) << 20) | (((w >> 12) & 0xFF) << 12) | (((w >> 20) & 1) << 11) | (((w >> 21) & 0x3FF) << 1)
        return Insn("jal", 32, rd, imm=sext(imm, 21))
    if op == 0x67 and f3 == 0:
        return Insn("jalr", 32, rd, rs1, imm=imm_i)
    if op == 0x63 and f3 in _BRANCH:
        imm = ((w >> 31) << 12) | (((w >> 7) & 1) << 11) | (((w >> 25) & 0x3F) << 5) | (((w >> 8) & 0xF) << 1)
        return Insn(_BRANCH[f3], 32, 0, rs1, rs2, imm=sext(imm, 13))
    if op == 0x03 and f3 in _LOADS:
        return Insn(_LOADS[f3], 32, rd, rs1, imm=imm_i)
    if op == 0x23 and f3 in _STORES:
        return Insn(_STORES[f3], 32, 0, rs1, rs2, imm=sext(((w >> 25) << 5) | ((w >> 7) & 31), 12))
    if op == 0x13:
        if f3 in _OPIMM:
            return Insn(_OPIMM[f3], 32, rd, rs1, imm=imm_i)
        f6 = w >> 26
        if f3 == 1 and f6 == 0:
            return Insn("slli", 32, rd, rs1, imm=(w >> 20) & 63)
        if f3 == 5 and f6 in (0, 0x10):
            return Insn("srai" if f6 else "srli", 32, rd, rs1, imm=(w >> 20) & 63)
        return None
    if op == 0x1B:
        if f3 == 0:
            return Insn("addiw", 32, rd, rs1, imm=imm_i)
        if f3 == 1 and f7 == 0:
            return Insn("slliw", 32, rd, rs1, imm=rs2)
        if f3 == 5 and f7 in (0, 0x20):
            return Insn("sraiw" if f7 else "srliw", 32, rd, rs1, imm=rs2)
        return None
    if op == 0x33:
        if f7 == 0:
            return Insn(_OP[f3], 32, rd, rs1, rs2)
        if f7 == 0x20 and f3 in (0, 5):
            return Insn("sub" if f3 == 0 else "sra", 32, rd, rs1, rs2)
        return None
    if op == 0x3B:
        names = {(0, 0): "addw", (0x20, 0): "subw", (0, 1): "sllw", (0, 5): "srlw", (0x20, 5): "sraw"}
        name = names.get((f7, f3))
        return Insn(name, 32, rd, rs1, rs2) if name else None
    if op == 0x0F and f3 == 0:
        return Insn("fence", 32)
    if op == 0x73:
        if f3 == 0:
            if w in _SYS_WORDS:
                return Insn(_SYS_WORDS[w], 32)
            if f7 == 0x09 and rd == 0:
                return Insn("sfence.vma", 32, 0, rs1, rs2)
            return None
        if f3 in _CSR_F3:
            return Insn(_CSR_F3[f3], 32, rd, rs1, imm=w >> 20)
    return None


def _decode16(h: int) -> Optional[Insn]:
    if h == C_NOP:
        return Insn("c.nop", 16)
    if h == C_EBREAK:
        return Insn("c.ebreak", 16)
    for mask, match, name, spec, src in _T16:
        if h & mask == match:
            rs1p, r2p = 8 + ((h >> 7) & 7), 8 + ((h >> 2) & 7)
            if name in ("c.lbu", "c.sb"):
                uimm = ((h >> 6) & 1) | (((h >> 5) & 1) << 1)
            else:
                uimm = ((h >> 5) & 1) << 1
            if spec.kind == "c_ld":
                return Insn(name, 16, r2p, rs1p, imm=uimm, spec=spec, src=src)
            if spec.kind == "c_st":
                return Insn(name, 16, 0, rs1p, r2p, imm=uimm, spec=spec, src=src)
            if spec.kind == "c_r1":
                return Insn(name, 16, rs1p, rs1p, spec=spec, src=src)
            return Insn(name, 16, rs1p, rs1p, r2p, spec=spec, src=src)
    return None


_DECODE_CACHE: Dict[Tuple[int, int], Optional[Insn]] = {}


def decode(word: int, width: int) -> Optional[Insn]:
    """Decode a 16- or 32-bit instruction word; None for illegal encodings."""
    key = (word, width)
    if key not in _DECODE_CACHE:
        if width == 16:
            _DECODE_CACHE[key] = None if word & 3 == 3 else _decode16(word)
        else:
            _DECODE_CACHE[key] = None if word & 3 != 3 or word & 0x1C == 0x1C else _decode32(word)
    return _DECODE_CACHE[key]


# ---------------------------------------------------------------------------
# Instruction-set model used for co-simulation and replay
# ---------------------------------------------------------------------------
class _Trap(Exception):
    def __init__(self, cause: int, tval: int = 0) -> None:
        super().__init__(cause)
        self.cause = cause
        self.tval = u64(tval)


_KNOWN_CSRS = ({0x001, 0x002, 0x003, 0x100, 0x104, 0x105, 0x106, 0x140, 0x141, 0x142, 0x143,
                0x144, 0x180, 0x300, 0x301, 0x302, 0x303, 0x304, 0x305, 0x306, 0x340, 0x341,
                0x342, 0x343, 0x344, 0x3A0, 0x3A2, 0xF11, 0xF12, 0xF13, 0xF14}
               | set(range(0x3B0, 0x3C0)))
_MISA = (2 << 62) | sum(1 << (ord(c) - 65) for c in "ABCDFIMSU")
_PMPADDR_MASK = (1 << pp.PMPADDR_BITS_RV64) - 1


class Hart:
    """Single-hart RV64 model covering the instructions used by the programs."""

    def __init__(self, mem_size: int = MEM_SIZE) -> None:
        self.x = [0] * 32
        self.f = [0] * 32
        self.pc = CODE_BASE
        self.priv = PRIV_M
        self.mem = bytearray(mem_size)
        self.ms = (2 << 32) | (2 << 34)
        self.csr: Dict[int, int] = {a: 0 for a in _KNOWN_CSRS}
        self.fflags = 0
        self.frm = 0
        self.pmpcfg = [0] * 16
        self.pmpaddr = [0] * 16
        self.retired = 0
        self.traps: List[Tuple[int, int, int, int, int]] = []
        self.visited: set = set()
        self.halted = False
        self.final_cause: Optional[int] = None
        self.final_epc: Optional[int] = None
        self.final_retired: Optional[int] = None

    # -- memory -------------------------------------------------------------
    def _pmp_ok(self, addr: int, size: int, acc: int) -> bool:
        if addr + size > len(self.mem):
            return False
        if self.priv == PRIV_M and not any(c & pp.PMP_L for c in self.pmpcfg):
            return True
        return pp.pmp_check(self.pmpcfg, self.pmpaddr, addr, size, self.priv, acc)

    def load(self, addr: int, size: int) -> int:
        addr = u64(addr)
        if addr % size:
            raise _Trap(CAUSE_MISALIGNED_LOAD, addr)
        if not self._pmp_ok(addr, size, pp.PMP_R):
            raise _Trap(CAUSE_LOAD_ACCESS, addr)
        return int.from_bytes(self.mem[addr:addr + size], "little")

    def store(self, addr: int, size: int, value: int) -> None:
        addr = u64(addr)
        if addr % size:
            raise _Trap(CAUSE_MISALIGNED_STORE, addr)
        if not self._pmp_ok(addr, size, pp.PMP_W):
            raise _Trap(CAUSE_STORE_ACCESS, addr)
        self.mem[addr:addr + size] = (value & ((1 << (8 * size)) - 1)).to_bytes(size, "little")

    def _fetch(self, pc: int) -> Tuple[int, int]:
        if not self._pmp_ok(pc, 2, pp.PMP_X):
            raise _Trap(CAUSE_FETCH_ACCESS, pc)
        lo = int.from_bytes(self.mem[pc:pc + 2], "little")
        if lo & 3 != 3:
            return lo, 16
        if not self._pmp_ok(pc, 4, pp.PMP_X):
            raise _Trap(CAUSE_FETCH_ACCESS, pc)
        return int.from_bytes(self.mem[pc:pc + 4], "little"), 32

    # -- CSRs ---------------------------------------------------------------
    @property
    def mstatus(self) -> int:
        return self.ms | (MS_SD if (self.ms & MS_FS) == MS_FS else 0)

    def _dirty(self) -> None:
        self.ms |= MS_FS

    def _pmp_locked(self, i: int) -> bool:
        return bool(self.pmpcfg[i] & pp.PMP_L)

    def csr_read(self, a: int) -> int:
        if a == CSR_MSTATUS:
            return self.mstatus
        if a == CSR_SSTATUS:
            return self.mstatus & SS_RMASK
        if a == CSR_FFLAGS:
            return self.fflags
        if a == CSR_FRM:
            return self.frm
        if a == CSR_FCSR:
            return (self.frm << 5) | self.fflags
        if a == 0x301:
            return _MISA
        if a in (0x3A0, 0x3A2):
            base = (a - 0x3A0) * 4
            return sum(self.pmpcfg[base + i] << (8 * i) for i in range(8))
        if 0x3B0 <= a < 0x3C0:
            return self.pmpaddr[a - 0x3B0]
        if a in (0x104, 0x144):
            return self.csr[0x304 if a == 0x104 else 0x344] & 0x222
        return self.csr[a]

    def csr_write(self, a: int, v: int) -> None:
        v = u64(v)
        if a == CSR_MSTATUS or a == CSR_SSTATUS:
            mask = MS_WMASK if a == CSR_MSTATUS else SS_WMASK
            new = (self.ms & ~mask) | (v & mask)
            if (new & MS_MPP) == (2 << 11):
                new = (new & ~MS_MPP) | (self.ms & MS_MPP)
            self.ms = new
        elif a == CSR_FFLAGS:
            self.fflags = v & 0x1F
            self._dirty()
        elif a == CSR_FRM:
            self.frm = v & 7
            self._dirty()
        elif a == CSR_FCSR:
            self.fflags, self.frm = v & 0x1F, (v >> 5) & 7
            self._dirty()
        elif a in (CSR_MEPC, CSR_SEPC):
            self.csr[a] = v & ~1
        elif a in (CSR_MTVEC, CSR_STVEC):
            self.csr[a] = v & ~3 if (v & 3) >= 2 else v
        elif a == CSR_MEDELEG:
            self.csr[a] = v & MEDELEG_WMASK
        elif a == CSR_MIDELEG:
            self.csr[a] = v & 0x222
        elif a == CSR_MIE:
            self.csr[a] = v & 0xAAA
        elif a == 0x104:
            self.csr[0x304] = (self.csr[0x304] & ~0x222) | (v & 0x222)
        elif a == CSR_SATP:
            if (v >> 60) == 0:
                self.csr[a] = v
        elif a in (0x3A0, 0x3A2):
            base = (a - 0x3A0) * 4
            for i in range(8):
                if not self._pmp_locked(base + i):
                    self.pmpcfg[base + i] = pp.pmpcfg_legalize((v >> (8 * i)) & 0xFF)
        elif 0x3B0 <= a < 0x3C0:
            i = a - 0x3B0
            nxt_tor_locked = (i + 1 < 16 and self._pmp_locked(i + 1)
                              and pp.pmpcfg_mode(self.pmpcfg[i + 1]) == pp.PMP_A_TOR)
            if not self._pmp_locked(i) and not nxt_tor_locked:
                self.pmpaddr[i] = v & _PMPADDR_MASK
        elif a in (0x301, 0x344, 0x144):
            pass
        elif a in (0x306, 0x106):
            self.csr[a] = v & MASK32
        else:
            self.csr[a] = v

    def _csr_access(self, a: int, write: bool, word: int) -> None:
        if a not in _KNOWN_CSRS or ((a >> 8) & 3) > self.priv:
            raise _Trap(CAUSE_ILLEGAL, word)
        if write and (a >> 10) == 3:
            raise _Trap(CAUSE_ILLEGAL, word)
        if a in (CSR_FFLAGS, CSR_FRM, CSR_FCSR) and not self.ms & MS_FS:
            raise _Trap(CAUSE_ILLEGAL, word)

    # -- traps --------------------------------------------------------------
    def _take(self, cause: int, tval: int, epc: int) -> None:
        frm_priv = self.priv
        deleg = frm_priv <= PRIV_S and (self.csr[CSR_MEDELEG] >> cause) & 1
        ms = self.ms
        if deleg:
            self.csr[CSR_SCAUSE], self.csr[CSR_SEPC], self.csr[CSR_STVAL] = cause, epc, tval
            ms = (ms & ~(MS_SPP | MS_SPIE | MS_SIE)) | (MS_SPP if frm_priv == PRIV_S else 0)
            ms |= MS_SPIE if self.ms & MS_SIE else 0
            self.priv, self.pc = PRIV_S, self.csr[CSR_STVEC] & ~3
        else:
            self.csr[CSR_MCAUSE], self.csr[CSR_MEPC], self.csr[CSR_MTVAL] = cause, epc, tval
            ms = (ms & ~(MS_MPP | MS_MPIE | MS_MIE)) | (frm_priv << 11)
            ms |= MS_MPIE if self.ms & MS_MIE else 0
            self.priv, self.pc = PRIV_M, self.csr[CSR_MTVEC] & ~3
        self.ms = ms
        self.traps.append((cause, epc, tval, frm_priv, self.priv))
        if not deleg and self.pc == HALT_ADDR:
            self.halted = True
            self.final_cause, self.final_epc, self.final_retired = cause, epc, self.retired

    # -- execution ----------------------------------------------------------
    def step(self) -> None:
        if self.halted:
            return
        pc = self.pc
        try:
            word, width = self._fetch(pc)
            ins = decode(word, width)
            if ins is None:
                raise _Trap(CAUSE_ILLEGAL, word)
            self.pc = u64(pc + width // 8)
            self._exec(ins, word, pc)
            self.x[0] = 0
            self.retired += 1
            self.visited.add(pc)
        except _Trap as t:
            self.pc = pc
            self._take(t.cause, t.tval, pc)

    def run(self, max_steps: int) -> None:
        for _ in range(max_steps):
            if self.halted:
                return
            self.step()

    def _wx(self, rd: int, v: int) -> None:
        if rd:
            self.x[rd] = u64(v)

    def _exec(self, ins: Insn, word: int, pc: int) -> None:
        x = self.x
        mn = ins.mn
        if ins.src == "fp":
            self._exec_fp(ins, word)
            return
        if ins.src == "sx":
            self._exec_sx(ins)
            return
        rs1v, rs2v = x[ins.rs1], x[ins.rs2]
        imm = ins.imm
        if mn == "lui":
            self._wx(ins.rd, imm)
        elif mn == "auipc":
            self._wx(ins.rd, pc + imm)
        elif mn == "jal":
            self._wx(ins.rd, pc + 4)
            self.pc = u64(pc + imm)
        elif mn == "jalr":
            target = u64(rs1v + imm) & ~1
            self._wx(ins.rd, pc + 4)
            self.pc = target
        elif mn in ("beq", "bne", "blt", "bge", "bltu", "bgeu"):
            a, b = rs1v, rs2v
            sa, sb = sext(a, 64), sext(b, 64)
            taken = {"beq": a == b, "bne": a != b, "blt": sa < sb, "bge": sa >= sb,
                     "bltu": a < b, "bgeu": a >= b}[mn]
            if taken:
                self.pc = u64(pc + imm)
        elif mn in ("lb", "lh", "lw", "ld", "lbu", "lhu", "lwu"):
            size = {"b": 1, "h": 2, "w": 4, "d": 8}[mn[1]]
            v = self.load(rs1v + imm, size)
            self._wx(ins.rd, v if mn.endswith("u") or size == 8 else sext(v, 8 * size))
        elif mn in ("sb", "sh", "sw", "sd"):
            self.store(rs1v + imm, {"b": 1, "h": 2, "w": 4, "d": 8}[mn[1]], rs2v)
        elif mn in ("addi", "slti", "sltiu", "xori", "ori", "andi", "slli", "srli", "srai"):
            v = {"addi": lambda: rs1v + imm,
                 "slti": lambda: int(sext(rs1v, 64) < imm),
                 "sltiu": lambda: int(rs1v < u64(imm)),
                 "xori": lambda: rs1v ^ u64(imm),
                 "ori": lambda: rs1v | u64(imm),
                 "andi": lambda: rs1v & u64(imm),
                 "slli": lambda: rs1v << imm,
                 "srli": lambda: rs1v >> imm,
                 "srai": lambda: sext(rs1v, 64) >> imm}[mn]()
            self._wx(ins.rd, v)
        elif mn in ("addiw", "slliw", "srliw", "sraiw"):
            w = rs1v & MASK32
            v = {"addiw": lambda: w + imm, "slliw": lambda: w << imm, "srliw": lambda: w >> imm,
                 "sraiw": lambda: sext(w, 32) >> imm}[mn]()
            self._wx(ins.rd, sext(v, 32))
        elif mn in ("add", "sub", "sll", "slt", "sltu", "xor", "srl", "sra", "or", "and"):
            sh = rs2v & 63
            v = {"add": lambda: rs1v + rs2v, "sub": lambda: rs1v - rs2v,
                 "sll": lambda: rs1v << sh, "slt": lambda: int(sext(rs1v, 64) < sext(rs2v, 64)),
                 "sltu": lambda: int(rs1v < rs2v), "xor": lambda: rs1v ^ rs2v,
                 "srl": lambda: rs1v >> sh, "sra": lambda: sext(rs1v, 64) >> sh,
                 "or": lambda: rs1v | rs2v, "and": lambda: rs1v & rs2v}[mn]()
            self._wx(ins.rd, v)
        elif mn in ("addw", "subw", "sllw", "srlw", "sraw"):
            a, b, sh = rs1v & MASK32, rs2v & MASK32, rs2v & 31
            v = {"addw": lambda: a + b, "subw": lambda: a - b, "sllw": lambda: a << sh,
                 "srlw": lambda: a >> sh, "sraw": lambda: sext(a, 32) >> sh}[mn]()
            self._wx(ins.rd, sext(v, 32))
        elif mn in ("fence", "c.nop"):
            pass
        elif mn == "ecall":
            raise _Trap({PRIV_U: CAUSE_ECALL_U, PRIV_S: CAUSE_ECALL_S, PRIV_M: CAUSE_ECALL_M}[self.priv], 0)
        elif mn in ("ebreak", "c.ebreak"):
            raise _Trap(CAUSE_BREAKPOINT, 0)
        elif mn == "mret":
            if self.priv != PRIV_M:
                raise _Trap(CAUSE_ILLEGAL, word)
            mpp = (self.ms >> 11) & 3
            ms = self.ms & ~(MS_MIE | MS_MPP)
            ms |= MS_MIE if self.ms & MS_MPIE else 0
            ms |= MS_MPIE
            if mpp != PRIV_M:
                ms &= ~MS_MPRV
            self.ms, self.priv, self.pc = ms, mpp, self.csr[CSR_MEPC]
        elif mn == "sret":
            if self.priv < PRIV_S or (self.priv == PRIV_S and self.ms & MS_TSR):
                raise _Trap(CAUSE_ILLEGAL, word)
            spp = PRIV_S if self.ms & MS_SPP else PRIV_U
            ms = self.ms & ~(MS_SIE | MS_SPP)
            ms |= MS_SIE if self.ms & MS_SPIE else 0
            ms |= MS_SPIE
            ms &= ~MS_MPRV
            self.ms, self.priv, self.pc = ms, spp, self.csr[CSR_SEPC]
        elif mn in ("wfi", "sfence.vma"):
            if self.priv == PRIV_U:
                raise _Trap(CAUSE_ILLEGAL, word)
        elif mn.startswith("csrr"):
            a = ins.imm & 0xFFF
            is_imm = mn.endswith("i")
            src = ins.rs1 if is_imm else rs1v
            kind = mn[4] if not is_imm else mn[4]
            write = kind == "w" or ins.rs1 != 0
            self._csr_access(a, write, word)
            old = self.csr_read(a) if (kind != "w" or ins.rd) else 0
            if write:
                new = src if kind == "w" else (old | src) if kind == "s" else (old & ~src)
                self.csr_write(a, new)
            self._wx(ins.rd, old)
        else:
            raise _Trap(CAUSE_ILLEGAL, word)

    def _exec_sx(self, ins: Insn) -> None:
        x = self.x
        spec = ins.spec
        k = spec.kind
        if k == "rr":
            self._wx(ins.rd, spec.ref(x[ins.rs1], x[ins.rs2]))
        elif k == "r1":
            self._wx(ins.rd, spec.ref(x[ins.rs1]))
        elif k in ("sh6", "sh5"):
            self._wx(ins.rd, spec.ref(x[ins.rs1], ins.imm & (0x3F if k == "sh6" else 0x1F)))
        elif k == "c_ld":
            size = 1 if spec.name == "c.lbu" else 2
            v = self.load(x[ins.rs1] + ins.imm, size)
            self._wx(ins.rd, sext(v, 16) if spec.name == "c.lh" else v)
        elif k == "c_st":
            self.store(x[ins.rs1] + ins.imm, 1 if spec.name == "c.sb" else 2, x[ins.rs2])
        elif k == "c_r1":
            self._wx(ins.rd, spec.ref(x[ins.rd]))
        else:
            self._wx(ins.rd, spec.ref(x[ins.rd], x[ins.rs2]))

    def _exec_fp(self, ins: Insn, word: int) -> None:
        if not self.ms & MS_FS:
            raise _Trap(CAUSE_ILLEGAL, word)
        spec = ins.spec
        mn = spec.mnemonic
        rm = None
        if spec.has_rm:
            rm = self.frm if ins.rm == RM_DYN else ins.rm
            if rm > 4:
                raise _Trap(CAUSE_ILLEGAL, word)
        x, f = self.x, self.f
        if spec.kind in ("load", "store"):
            size = {"h": 2, "w": 4, "d": 8}[mn[-1]]
            fmt = {"h": "H", "w": "S", "d": "D"}[mn[-1]]
            addr = x[ins.rs1] + ins.imm
            if spec.kind == "load":
                f[ins.rd] = fpx.box(self.load(addr, size), fmt)
                self._dirty()
            else:
                self.store(addr, size, f[ins.rs2])
            return
        if mn.startswith("fmv."):
            _, a, b = mn.split(".")
            if a == "x":
                width = {"h": 16, "w": 32, "d": 64}[b]
                self._wx(ins.rd, sext(f[ins.rs1], width) if width < 64 else f[ins.rs1])
            else:
                f[ins.rd] = fpx.box(x[ins.rs1] & ((1 << {"h": 16, "w": 32, "d": 64}[a]) - 1), a.upper())
                self._dirty()
            return
        if mn.startswith("fli."):
            fmt = mn[-1].upper()
            f[ins.rd] = fpx.box(fpx.fli_value_bits(ins.rs1, fmt), fmt)
            self._dirty()
            return
        regs = (ins.rs1, ins.rs2, ins.rs3)
        srcs = []
        for i, sf in enumerate(fp_src_formats(mn)):
            srcs.append(x[regs[i]] if sf == "X" else fpx.unbox(f[regs[i]], sf))
        dest, value, flags = fp_eval(mn, srcs, rm)
        if dest == "f":
            f[ins.rd] = value
            self._dirty()
        else:
            self._wx(ins.rd, value)
        if flags:
            self.fflags |= flags
            self._dirty()


def run_image(code: bytes, init_mem: Dict[int, bytes], max_steps: int = 400_000) -> Hart:
    """Load a program image into a fresh model and run it until it halts."""
    h = Hart()
    h.mem[CODE_BASE:CODE_BASE + len(code)] = code
    for addr, chunk in init_mem.items():
        h.mem[addr:addr + len(chunk)] = chunk
    h.run(max_steps)
    return h


# ---------------------------------------------------------------------------
# Program container
# ---------------------------------------------------------------------------
@dataclass(frozen=True)
class CheckSite:
    pc: int           # first instruction of the check
    beq_pc: int       # last compare branch
    jal_pc: int       # failure jump
    reg: int
    values: Tuple[int, ...]
    fold: bool
    priv: int


@dataclass(frozen=True)
class TortureProgram:
    name: str
    code: bytes
    init_mem: Dict[int, bytes]
    expected_cause: int
    min_retired: int
    fail_cause: int
    sites: Tuple[CheckSite, ...]
    final_sites: Tuple[CheckSite, ...]
    insns: Tuple[Tuple[int, int, int], ...]
    illegal_pcs: frozenset
    trap_causes: Tuple[int, ...]
    trap_froms: Tuple[int, ...]
    checksums: Tuple[int, int]
    fold_values: Tuple[int, ...]
    labels: Dict[str, int] = field(default_factory=dict)

    def as_tuple(self) -> Tuple[str, bytes, Dict[int, bytes], int, int]:
        return (self.name, self.code, dict(self.init_mem), self.expected_cause, self.min_retired)


def checksum_fold(values: Sequence[int]) -> Tuple[int, int]:
    ck0, ck1 = CK0_SEED, CK1_SEED
    for v in values:
        ck0 = u64(ck0 + v)
        ck1 = rotl64(ck1, 5) ^ u64(v)
    return ck0, ck1


# ---------------------------------------------------------------------------
# Program builder with lock-step co-simulation
# ---------------------------------------------------------------------------
class Builder:
    """Emits code and executes it on a :class:`Hart` while it is emitted.

    The model runs ahead through already emitted code (loops, handlers,
    snippets in data memory) and waits whenever it reaches a forward address
    that has not been emitted yet; code emitted below that address is a
    wrong-path block that never retires architecturally.
    """

    def __init__(self, name: str, style: str) -> None:
        if style not in ("plain", "generic", "snapshot"):
            raise ValueError(style)
        self.name = name
        self.style = style
        self.code = bytearray()
        self.hart = Hart()
        self.insns: List[Tuple[int, int, int]] = []
        self.chunks: Dict[int, bytes] = {}
        self.sites: List[CheckSite] = []
        self.final_sites: List[CheckSite] = []
        self.fold_values: List[int] = []
        self.illegal_pcs: set = set()
        self.labels: Dict[str, int] = {}
        self.F: Dict[int, int] = {}
        self.flags = 0
        self.frm = 0
        self.save_area: Optional[int] = None
        self.pass_cause = CAUSE_ECALL_M if style == "plain" else CAUSE_BREAKPOINT
        self.fail_cause = CAUSE_BREAKPOINT if style == "plain" else CAUSE_ECALL_M
        self._prologue()

    # -- raw emission ---------------------------------------------------------
    @property
    def pc(self) -> int:
        return CODE_BASE + len(self.code)

    @property
    def live(self) -> bool:
        return not self.hart.halted and self.hart.pc == self.pc

    def err(self, msg: str) -> GenError:
        return GenError("%s @0x%x: %s" % (self.name, self.pc, msg))

    def emit(self, word: int, width: Optional[int] = None, illegal: bool = False) -> int:
        if width is None:
            width = 16 if (word & 3) != 3 and word <= MASK16 else 32
        pc = self.pc
        n = width // 8
        if pc + n > CODE_LIMIT:
            raise self.err("code overflows into the data region")
        if decode(word, width) is None and not illegal:
            raise self.err("invalid encoding 0x%x" % word)
        data = word.to_bytes(n, "little")
        was_live = self.live
        self.code += data
        self.hart.mem[pc:pc + n] = data
        self.insns.append((pc, width, word))
        if illegal and decode(word, width) is None:
            self.illegal_pcs.add(pc)
        if was_live:
            self.hart.step()
        self._sync()
        return pc

    def _sync(self) -> None:
        h = self.hart
        steps = 0
        while not h.halted and h.pc != self.pc and (h.pc < self.pc or h.pc >= CODE_LIMIT):
            h.step()
            steps += 1
            if steps > 100_000:
                raise self.err("run-ahead did not converge")

    def emit_all(self, words: Sequence[int]) -> None:
        for w in words:
            self.emit(w)

    def data(self, addr: int, payload: bytes) -> None:
        if addr < DATA_BASE or addr + len(payload) > MEM_SIZE:
            raise self.err("data chunk 0x%x outside data RAM" % addr)
        for a, c in self.chunks.items():
            if addr < a + len(c) and a < addr + len(payload):
                raise self.err("overlapping data chunk at 0x%x" % addr)
        self.chunks[addr] = bytes(payload)
        self.hart.mem[addr:addr + len(payload)] = payload

    def data_u64(self, addr: int, values: Sequence[int]) -> None:
        self.data(addr, b"".join(u64(v).to_bytes(8, "little") for v in values))

    # -- pseudo instructions --------------------------------------------------
    def li(self, rd: int, value: int) -> None:
        self.emit_all(li_sequence(rd, value))
        if self.live and self.hart.x[rd] != u64(value):
            raise self.err("li x%d produced 0x%x" % (rd, self.hart.x[rd]))

    def la(self, rd: int, target: int) -> None:
        off = target - self.pc
        lo = sext(off, 12)
        self.emit(AUIPC(rd, ((off - lo) >> 12) & 0xFFFFF))
        self.emit(ADDI(rd, rd, lo))

    def csrw(self, csr: int, rs: int) -> None:
        self.emit(pp.csrrw(0, csr, rs))

    def csrr(self, rd: int, csr: int) -> None:
        self.emit(pp.csrrs(rd, csr, 0))

    def x(self, r: int) -> int:
        if not self.live:
            raise self.err("register value queried in dead code")
        return self.hart.x[r]

    # -- self checks -----------------------------------------------------------
    def _fold(self, r: int) -> None:
        self.emit(ADD(CK0, CK0, r))
        self.emit(SLLI(TCHK, CK1, 5))
        self.emit(SRLI(CK1, CK1, 59))
        self.emit(OR(CK1, CK1, TCHK))
        self.emit(XOR(CK1, CK1, r))

    def check(self, r: int, expected: int, fold: bool = True, final: bool = False) -> None:
        if r in RESERVED and not final:
            raise self.err("cannot check reserved register x%d" % r)
        if not self.live:
            raise self.err("check emitted in dead code")
        expected = u64(expected)
        actual = self.hart.x[r]
        if actual != expected:
            raise self.err("check x%d: model 0x%x != expected 0x%x" % (r, actual, expected))
        start, priv = self.pc, self.hart.priv
        self.li(TCHK, expected)
        beq_pc = self.emit(BEQ(r, TCHK, 8))
        jal_pc = self.emit(JAL(FAIL_LINK, FAIL_ADDR - self.pc))
        site = CheckSite(start, beq_pc, jal_pc, r, (expected,), fold, priv)
        if final:
            self.final_sites.append(site)
        else:
            self.sites.append(site)
        if fold:
            self.fold_values.append(expected)
            self._fold(r)

    def check_any(self, r: int, values: Sequence[int]) -> None:
        """Accept any of ``values`` (implementation-defined CSR contents); not folded."""
        vals = tuple(dict.fromkeys(u64(v) for v in values))
        if not self.live or self.hart.x[r] not in vals:
            raise self.err("check_any x%d: model value not acceptable" % r)
        start, priv = self.pc, self.hart.priv
        seqs = [li_sequence(TCHK, v) for v in vals]
        for i, seq in enumerate(seqs):
            self.emit_all(seq)
            rest = sum(4 * len(s) + 4 for s in seqs[i + 1:])
            beq_pc = self.emit(BEQ(r, TCHK, 8 + rest))
        jal_pc = self.emit(JAL(FAIL_LINK, FAIL_ADDR - self.pc))
        self.sites.append(CheckSite(start, beq_pc, jal_pc, r, vals, False, priv))

    def check_csr(self, csr: int, expected: int, mask: Optional[int] = None) -> None:
        self.csrr(TMP2, csr)
        if mask is not None:
            self.li(TCHK, mask)
            self.emit(AND(TMP2, TMP2, TCHK))
        self.check(TMP2, expected)

    def check_mem(self, addr_reg: int, off: int, size: int, expected: int) -> None:
        op = {1: LBU, 2: LHU, 4: LWU, 8: LD}[size]
        self.emit(op(TMP2, addr_reg, off))
        self.check(TMP2, expected)

    def finish(self) -> TortureProgram:
        if not self.live or self.hart.priv != PRIV_M:
            raise self.err("program must finish live in M-mode")
        ck0, ck1 = checksum_fold(self.fold_values)
        if ck0 == 0 or ck1 == 0:
            raise self.err("zero checksum")
        self.check(CK0, ck0, fold=False, final=True)
        self.check(CK1, ck1, fold=False, final=True)
        if self.style == "plain":
            self.emit(ECALL())
        else:
            self.la(T0, HALT_ADDR)
            self.csrw(CSR_MTVEC, T0)
            self.emit(EBREAK())
        h = self.hart
        if not h.halted or h.final_cause != self.pass_cause:
            raise self.err("program did not halt with cause %d" % self.pass_cause)
        init_mem = {a: self.chunks[a] for a in sorted(self.chunks)}
        return TortureProgram(
            name=self.name, code=bytes(self.code), init_mem=init_mem,
            expected_cause=self.pass_cause, min_retired=h.final_retired,
            fail_cause=self.fail_cause, sites=tuple(self.sites),
            final_sites=tuple(self.final_sites), insns=tuple(self.insns),
            illegal_pcs=frozenset(self.illegal_pcs),
            trap_causes=tuple(t[0] for t in h.traps), trap_froms=tuple(t[3] for t in h.traps),
            checksums=(ck0, ck1),
            fold_values=tuple(self.fold_values), labels=dict(self.labels))

    # -- layout ----------------------------------------------------------------
    def _prologue(self) -> None:
        fail = [EBREAK()] if self.style == "plain" else [
            AUIPC(CONT, 0), ADDI(CONT, CONT, 12), ECALL(),
            AUIPC(TCHK, 0), ADDI(TCHK, TCHK, HALT_ADDR - (FAIL_ADDR + 12)),
            pp.csrrw(0, CSR_MTVEC, TCHK), ECALL()]
        handlers: List[int] = []
        if self.style == "generic":
            handlers = [pp.csrrs(T3, CSR_MCAUSE, 0), pp.csrrs(T4, CSR_MEPC, 0),
                        pp.csrrs(T5, CSR_MTVAL, 0), JALR(ZERO, CONT, 0),
                        pp.csrrs(T3, CSR_SCAUSE, 0), pp.csrrs(T4, CSR_SEPC, 0),
                        pp.csrrs(T5, CSR_STVAL, 0), JALR(ZERO, CONT, 0)]
        elif self.style == "snapshot":
            handlers = [pp.csrrw(T6, CSR_MSCRATCH, T6)]
            handlers += [SD(T6, r, 8 * r) for r in range(1, 31)]
            handlers += [pp.csrrs(T5, CSR_MSCRATCH, 0), SD(T6, T5, 8 * 31)]
            handlers += [fpx.encode("fsd", r, T6, 256 + 8 * r) for r in range(32)]
            handlers += [pp.csrrs(T5, CSR_FFLAGS, 0), SD(T6, T5, 512),
                         pp.csrrs(T3, CSR_MCAUSE, 0), pp.csrrs(T4, CSR_MEPC, 0),
                         pp.csrrs(T5, CSR_MTVAL, 0), pp.csrrw(0, CSR_MSCRATCH, T6),
                         JALR(ZERO, CONT, 0)]
        start = 8 + 4 * (len(fail) + len(handlers))
        self.emit(JAL(ZERO, start))
        self.labels["HALT"] = self.pc
        self.emit(JAL(ZERO, 0))
        self.labels["FAIL"] = self.pc
        self.emit_all(fail)
        if handlers:
            self.labels["MHANDLER"] = self.pc
            if self.style == "generic":
                self.emit_all(handlers[:4])
                self.labels["SHANDLER"] = self.pc
                self.emit_all(handlers[4:])
            else:
                self.emit_all(handlers)
        self.labels["START"] = self.pc
        if self.pc != start or not self.live:
            raise self.err("prologue layout mismatch")
        self.li(CK0, CK0_SEED)
        self.li(CK1, CK1_SEED)
        if self.style == "snapshot":
            # the snapshot handler stores FP registers: FS must be on first
            self.li(T0, SNAPSHOT_AREA)
            self.csrw(CSR_MSCRATCH, T0)
            self.li(T0, MS_FS)
            self.emit(pp.csrrc(0, CSR_MSTATUS, T0))
            self.li(T0, FS_INITIAL)
            self.emit(pp.csrrs(0, CSR_MSTATUS, T0))
        self.la(T0, HALT_ADDR if self.style == "plain" else self.labels["MHANDLER"])
        self.emit(pp.csrrw(T1, CSR_MTVEC, T0))
        self.check_csr(CSR_MTVEC, self.x(T0))

    # -- privilege helpers -------------------------------------------------------
    def trap_point(self, trap: Sequence[int], pre: Sequence[int] = (), shadow: Sequence[int] = (),
                   illegal: bool = False) -> int:
        """Set ``s9`` to the continuation, emit ``pre`` + ``trap`` + ``shadow``.

        ``shadow`` instructions are younger than the trapping instruction and
        never retire.  Returns the PC of the first trapping-sequence word.
        """
        size = 4 * (len(pre) + len(trap) + len(shadow))
        self.emit(AUIPC(CONT, 0))
        self.emit(ADDI(CONT, CONT, 8 + size))
        self.emit_all(pre)
        trap_pc = self.pc
        self.pre_trap = (list(self.hart.x), list(self.hart.f), self.hart.fflags)
        for w in trap:
            self.emit(w, illegal=illegal)
        self.emit_all(shadow)
        if not self.live:
            raise self.err("trap handler did not return to the continuation")
        return trap_pc

    def enter(self, priv: int) -> None:
        """M-mode -> ``priv`` via MRET; execution continues after the MRET."""
        self.li(TMP, MS_MPP)
        self.emit(pp.csrrc(0, CSR_MSTATUS, TMP))
        if priv:
            self.li(TMP, priv << 11)
            self.emit(pp.csrrs(0, CSR_MSTATUS, TMP))
        self.emit(AUIPC(TMP, 0))
        self.emit(ADDI(TMP, TMP, 16))
        self.csrw(CSR_MEPC, TMP)
        self.emit(MRET())
        if not self.live or self.hart.priv != priv:
            raise self.err("MRET did not enter privilege %d" % priv)

    def back_to_m(self) -> None:
        """S/U-mode ECALL to the M-mode handler, checking cause, epc and MPP."""
        priv = self.hart.priv
        epc = self.trap_point([ECALL()])
        self.check_trap(CAUSE_ECALL_U if priv == PRIV_U else CAUSE_ECALL_S, epc, (0,), priv)

    def check_trap(self, cause: int, epc: int, tvals: Sequence[int], from_priv: int) -> None:
        if self.hart.priv != PRIV_M:
            raise self.err("expected to continue in M-mode")
        self.check(T3, cause)
        self.check(T4, epc)
        self.check_any(T5, tvals)
        self.check_csr(CSR_MSTATUS, from_priv << 11, MS_MPP)

    # -- FP helpers ------------------------------------------------------------
    def fp(self, mn: str, *ops, rm=None) -> Optional[int]:
        """Emit an FP instruction, predicting its result independently."""
        spec = fpx.INSTRUCTIONS[mn]
        word = fpx.encode(mn, *ops, rm=rm) if rm is not None else fpx.encode(mn, *ops)
        if not self.live:
            self.emit(word)
            return None
        h = self.hart
        kind = spec.kind
        result: Optional[int] = None
        dest = None
        if kind == "load":
            size = {"h": 2, "w": 4, "d": 8}[mn[-1]]
            addr = u64(h.x[ops[1]] + ops[2])
            raw = int.from_bytes(h.mem[addr:addr + size], "little")
            dest, result = "f", fpx.box(raw, {"h": "H", "w": "S", "d": "D"}[mn[-1]])
        elif kind == "store":
            pass
        elif mn.startswith("fmv."):
            _, a, b = mn.split(".")
            if a == "x":
                width = {"h": 16, "w": 32, "d": 64}[b]
                dest, result = "x", u64(sext(self.F[ops[1]], width))
            else:
                width = {"h": 16, "w": 32, "d": 64}[a]
                dest, result = "f", fpx.box(h.x[ops[1]] & ((1 << width) - 1), a.upper())
        elif mn.startswith("fli."):
            fmt = mn[-1].upper()
            dest, result = "f", fpx.box(fpx.fli_value_bits(ops[1], fmt), fmt)
        else:
            eff = None
            if spec.has_rm:
                eff = spec.default_rm if rm is None else fpx.parse_rm(rm)
                if eff == RM_DYN:
                    eff = self.frm
            srcs = []
            for i, sf in enumerate(fp_src_formats(mn)):
                reg = ops[1 + i]
                srcs.append(h.x[reg] if sf == "X" else fpx.unbox(self.F[reg], sf))
            dest, result, fl = fp_eval(mn, srcs, eff)
            self.flags |= fl
        self.emit(word)
        if dest == "f":
            self.F[ops[0]] = result
            if h.f[ops[0]] != result:
                raise self.err("%s: model f%d=0x%x expected 0x%x" % (mn, ops[0], h.f[ops[0]], result))
        elif dest == "x" and ops[0]:
            if h.x[ops[0]] != result:
                raise self.err("%s: model x%d=0x%x expected 0x%x" % (mn, ops[0], h.x[ops[0]], result))
        if h.fflags != self.flags:
            raise self.err("%s: model fflags 0x%x expected 0x%x" % (mn, h.fflags, self.flags))
        return result

    def check_freg(self, fr: int, expected: Optional[int] = None) -> None:
        exp = self.F[fr] if expected is None else expected
        self.fp("fmv.x.d", TMP2, fr)
        self.check(TMP2, exp)

    def check_flags(self, expected: int, clear: bool = True) -> None:
        if expected != self.flags:
            raise self.err("flag prediction 0x%x != 0x%x" % (self.flags, expected))
        if clear:
            self.emit(pp.csrrw(TMP2, CSR_FFLAGS, ZERO))
            self.flags = 0
        else:
            self.csrr(TMP2, CSR_FFLAGS)
        self.check(TMP2, expected)

    def set_frm(self, rm: int) -> None:
        self.emit(pp.csrrwi(0, CSR_FRM, rm))
        self.frm = rm
        self.csrr(TMP2, CSR_FRM)
        self.check(TMP2, rm)


SNAPSHOT_AREA = DATA_BASE + 0x1000  # register snapshot area of the snapshot trap handler
TMP2 = RA  # check-target scratch used by builder helpers (not a reserved register)


# ---------------------------------------------------------------------------
# a) RV64M + Zba/Zbb/Zbs + Zicond + Zcb
# ---------------------------------------------------------------------------
NAME_A = "rv64m_bitmanip_zicond_zcb"
NAME_B = "dual_fp_fma_div_zfa_zfhmin"
NAME_C = "priv_csr_trap_mret_sret"
NAME_D = "pmp16_tor_na4_napot_lock"
NAME_E = "ooo_precise_exception_with_fp_mdu"

INT64_MIN_U = 1 << 63
_CORNERS = (0xDEADBEEF_CAFEBABE, 0x0123_4567_89AB_CDEF, MASK64, INT64_MIN_U, 0x7FFF_FFFF_FFFF_FFFF,
            0xFFFF_FFFF_8000_0000, 0x0000_0000_FFFF_8080, 0x8000_0000_0000_0001, 0x7FFF_FFFF,
            0xFEDC_BA98_7654_3210, 0x0000_0000_8000_0000, 1, 0)
_SHAMTS = (0, 1, 13, 31, 32, 47, 63)

_DIV_OPS = ("div", "divu", "rem", "remu", "divw", "divuw", "remw", "remuw")


def _scalar_cases(name: str, rng: SplitMix64) -> List[Tuple[int, ...]]:
    spec = sx.INSTRUCTIONS[name]
    k = spec.kind
    cases: List[Tuple[int, ...]] = []
    if k == "rr":
        cases.append((0xDEADBEEF_CAFEBABE, 0x0123_4567_89AB_CDEF))
        cases.append((_CORNERS[rng.below(len(_CORNERS))], _CORNERS[rng.below(len(_CORNERS))]))
        cases.append((MASK64, 7))
        if name in _DIV_OPS:
            cases.append((0x0123_4567_89AB_CDEF, 0))
            cases.append((MASK64 - 4, 0))
        if name in ("div", "rem"):
            cases.append((INT64_MIN_U, MASK64))
        if name in ("divw", "remw"):
            cases.append((0xFFFF_FFFF_8000_0000, MASK64))
            cases.append((0x1234_5678_8000_0000, 0xABCD_EF00_FFFF_FFFF))
            cases.append((5, 0xFFFF_FFFF_0000_0000))
        if name in ("divuw", "remuw"):
            cases.append((0xFFFF_FFFF_FFFF_FFF9, 0x0000_0001_0000_0000))
        if name in ("rol", "ror", "rolw", "rorw", "bclr", "bext", "binv", "bset"):
            cases.append((0x8000_0000_0000_0001, 65))
            cases.append((0xF0F0_0000_1234_5678, 0xFFFF_FFFF_FFFF_FFE1))
        if name in ("czero.eqz", "czero.nez"):
            cases.append((0x1111_2222_3333_4444, 0))
            cases.append((0x5555_6666_7777_8888, INT64_MIN_U))
        if name in ("min", "max", "minu", "maxu"):
            cases.append((INT64_MIN_U, 1))
    elif k == "r1":
        cases.extend((v,) for v in (0xDEADBEEF_CAFEBABE, 0, MASK64, 0x0000_0000_0000_FF80,
                                    0x0000_0100_0000_8000, _CORNERS[rng.below(len(_CORNERS))]))
    else:
        limit = 64 if k == "sh6" else 32
        for sh in _SHAMTS:
            if sh < limit:
                cases.append((_CORNERS[rng.below(len(_CORNERS))], sh))
    return cases


def _poison_block() -> List[int]:
    return [XORI(CK0, CK0, 0x5A5), ADDI(CK1, CK1, -1), SD(ZERO, CK0, 0),
            DIV_WORD(CK0, CK1, CK0)]


def DIV_WORD(rd: int, rs1: int, rs2: int) -> int:
    return sx.DIV(rd, rs1, rs2)


def _ooo_branch(b: Builder, r1: int, r2: int) -> None:
    """Data-dependent taken branch over a poison block (wrong path)."""
    v1, v2 = b.x(r1), b.x(r2)
    poison = _poison_block()
    off = 4 + 4 * len(poison)
    if v1 == v2:
        br = BEQ(r1, r2, off)
    elif sext(v1, 64) < sext(v2, 64):
        br = BLT(r1, r2, off)
    else:
        br = BGE(r1, r2, off) if (v1 ^ v2) & 1 else BNE(r1, r2, off)
    b.emit(br)
    b.emit_all(poison)
    if not b.live:
        raise b.err("wrong-path block was not skipped")
    # not-taken branch on the same dependency (falls through)
    b.emit(BNE(r1, r1, 4))


def _gen_a() -> TortureProgram:
    b = Builder(NAME_A, "plain")
    rng = SplitMix64(0x4D34_0A01)
    ops_order = [n for grp in ("M", "Zba", "Zbb", "Zbs", "Zicond") for n in sx.REQUIRED[grp]]
    work: List[Tuple[str, Tuple[int, ...]]] = []
    for name in ops_order:
        for case in _scalar_cases(name, rng):
            work.append((name, case))
    src_pairs = [(S2, S3), (S4, S5), (S6, S7), (T0, T1)]
    dests = [A4, A5, A6, A7]
    for start in range(0, len(work), 4):
        batch = work[start:start + 4]
        for (name, case), (ra_, rb_) in zip(batch, src_pairs):
            b.li(ra_, case[0])
            if sx.INSTRUCTIONS[name].kind == "rr":
                b.li(rb_, case[1])
        expected = []
        for (name, case), (ra_, rb_), rd in zip(batch, src_pairs, dests):
            spec = sx.INSTRUCTIONS[name]
            k = spec.kind
            if k == "rr":
                b.emit(spec.encode(rd, ra_, rb_))
            elif k == "r1":
                b.emit(spec.encode(rd, ra_))
            else:
                b.emit(spec.encode(rd, ra_, case[1]))
            expected.append(u64(spec.ref(*case)))
        _ooo_branch(b, dests[0], src_pairs[0][0])
        for rd, exp in zip(dests, expected):
            b.check(rd, exp)

    # Backward loop: dependent MUL/DIVU/REMW chain with a loop-carried counter.
    b.li(S2, 0x0000_0123_4567_89AB)
    b.li(S3, 0x9E37_79B9)
    b.li(S4, 7)
    b.li(T2, 6)
    loop = b.pc
    b.emit(sx.MUL(S2, S2, S3))
    b.emit(sx.DIVU(S5, S2, S4))
    b.emit(sx.REMW(S6, S5, S3))
    b.emit(ADD(S2, S2, S6))
    b.emit(ADDI(T2, T2, -1))
    b.emit(BNE(T2, ZERO, loop - b.pc))
    v2 = 0x0000_0123_4567_89AB
    for _ in range(6):
        v2 = sx.ref_mul(v2, 0x9E37_79B9)
        v5 = sx.ref_divu(v2, 7)
        v6 = sx.ref_remw(v5, 0x9E37_79B9)
        v2 = u64(v2 + v6)
    b.check(S2, v2)
    b.check(S5, v5)
    b.check(S6, v6)

    # Zcb: compressed byte/half loads & stores and unary ops on x8..x15.
    buf = DATA_BASE + 0x100
    pattern = bytes([0x81, 0x7F, 0xF0, 0x0F, 0xC3, 0x3C, 0xA5, 0x5A,
                     0x11, 0x92, 0x33, 0xB4, 0x55, 0xD6, 0x77, 0xF8])
    b.data(buf, pattern)
    mem = sx.ByteMemory()
    mem.store(buf, len(pattern), int.from_bytes(pattern, "little"))
    b.li(S0, buf)
    b.li(S1, buf + 8)
    for base_reg, base in ((S0, buf), (S1, buf + 8)):
        for u in range(4):
            b.emit(sx.C_LBU(A0, base_reg, u))
            b.check(A0, sx.ref_c_lbu(mem, base, u))
        for u in (0, 2):
            b.emit(sx.C_LHU(A1, base_reg, u))
            b.emit(sx.C_LH(A2, base_reg, u))
            b.check(A1, sx.ref_c_lhu(mem, base, u))
            b.check(A2, sx.ref_c_lh(mem, base, u))
    b.li(A3, 0x1234_5678_9ABC_DEF0)
    b.li(A4, 0x0FED_CBA9_8765_43A1)
    for u in range(4):
        b.emit(sx.C_SB(A3 if u % 2 == 0 else A4, S0, u))
        sx.ref_c_sb(mem, buf, b.x(A3 if u % 2 == 0 else A4), u)
    b.emit(sx.C_SH(A4, S1, 2))
    sx.ref_c_sh(mem, buf + 8, b.x(A4), 2)
    b.emit(sx.C_SH(A3, S1, 0))
    sx.ref_c_sh(mem, buf + 8, b.x(A3), 0)
    b.emit(LD(A5, S0, 0))
    b.check(A5, mem.load(buf, 8))
    b.emit(LD(A5, S1, 0))
    b.check(A5, mem.load(buf + 8, 8))
    b.emit(sx.C_LBU(A0, S0, 3))
    b.check(A0, sx.ref_c_lbu(mem, buf, 3))
    unary = [(sx.C_ZEXT_B, sx.ref_c_zext_b), (sx.C_SEXT_B, sx.ref_c_sext_b),
             (sx.C_ZEXT_H, sx.ref_c_zext_h), (sx.C_SEXT_H, sx.ref_c_sext_h),
             (sx.C_ZEXT_W, sx.ref_c_zext_w), (sx.C_NOT, sx.ref_c_not)]
    for val in (0xFEDC_BA98_8765_C3B4, 0x0123_4567_7FFF_7F7F):
        regs = [A0, A1, A2, A3, A4, A5]
        for r in regs:
            b.li(r, val)
        for (enc, _), r in zip(unary, regs):
            b.emit(enc(r))
        _ooo_branch(b, A0, A1)
        for (_, ref), r in zip(unary, regs):
            b.check(r, ref(val))
    for va, vb in ((0xDEAD_BEEF_0000_0007, 0x1234_5678_9ABC_DEF1), (MASK64, INT64_MIN_U)):
        b.li(S0, va)
        b.li(S1, vb)
        b.emit(sx.C_MUL(S0, S1))
        b.emit(sx.C_NOT(S1))
        b.emit(sx.C_MUL(S1, S0))
        r0 = sx.ref_c_mul(va, vb)
        r1 = sx.ref_c_mul(sx.ref_c_not(vb), r0)
        b.check(S0, r0)
        b.check(S1, r1)
    return b.finish()


# ---------------------------------------------------------------------------
# b) F / D / Zfa / Zfhmin
# ---------------------------------------------------------------------------
_D_POOL = [1.5, -2.25, 1.0 / 3.0, 3.0, 2.0, 1e300, 1e-300, -0.0,
           2.5, -3.7, 4294967301.75, 1e19, -1.0, 0.0, 0.1, 7.0]
_D_EXTRA = [0x7FF8_0000_0000_0001, 0x7FF0_0000_0000_0000, 0x7FF4_0000_0000_0000]
_S_POOL = [1.5, -2.75, 0.1, 3.0, 2.0, 1e30, 1e-30, 7.5, -0.5, 1.0 + 2.0 ** -23, 65504.75, -1e10]
_H_POOL = [0x3C00, 0xC500, 0x3555, 0x7BFF, 0x0001, 0x8000, 0x7E00, 0x4248]


def _gen_b() -> TortureProgram:
    b = Builder(NAME_B, "plain")
    pool = DATA_BASE
    dbits = [f64_bits(v) for v in _D_POOL] + _D_EXTRA
    sbits = [f32_bits(v) for v in _S_POOL] + [0x7FA0_0000]
    b.data_u64(pool, dbits)
    s_base = pool + 8 * len(dbits)
    b.data(s_base, b"".join(v.to_bytes(4, "little") for v in sbits))
    h_base = s_base + 4 * len(sbits)
    b.data(h_base, b"".join(v.to_bytes(2, "little") for v in _H_POOL))
    scratch = DATA_BASE + 0x400
    b.data_u64(scratch, [0xA5A5_A5A5_A5A5_A5A5] * 8)

    # mstatus.FS = Initial, then fcsr.
    b.li(T0, MS_FS)
    b.emit(pp.csrrc(0, CSR_MSTATUS, T0))
    b.li(T0, FS_INITIAL)
    b.emit(pp.csrrs(0, CSR_MSTATUS, T0))
    b.check_csr(CSR_MSTATUS, FS_INITIAL, MS_FS)
    b.emit(pp.csrrwi(0, CSR_FCSR, 0))
    b.check_csr(CSR_FCSR, 0)
    b.set_frm(RM_RNE)

    b.li(S0, pool)
    b.li(S1, s_base)
    b.li(S2, h_base)
    b.li(S3, scratch)

    def load_d(regs_vals):
        for fr, idx in regs_vals:
            b.fp("fld", fr, S0, 8 * idx)

    def load_s(regs_vals):
        for fr, idx in regs_vals:
            b.fp("flw", fr, S1, 4 * idx)

    # Group 1: loads with NaN-boxing checks.
    load_d([(i, i) for i in range(8)])
    load_s([(8 + i, i) for i in range(8)])
    for i in range(4):
        b.fp("flh", 16 + i, S2, 2 * i)
    for fr in (0, 3, 8, 11, 16, 19):
        b.check_freg(fr)
    b.check_csr(CSR_MSTATUS, FS_DIRTY | MS_SD, MS_FS | MS_SD)

    # Group 2: dense interleaved double / single FMA, divide, square root.
    b.fp("fmadd.d", 20, 0, 1, 2)
    b.fp("fmadd.s", 21, 8, 9, 10)
    b.fp("fmsub.d", 22, 1, 2, 3, rm="rtz")
    b.fp("fmsub.s", 23, 9, 10, 11, rm="rdn")
    b.fp("fdiv.d", 28, 0, 2)
    b.fp("fdiv.s", 29, 8, 10)
    b.fp("fnmsub.d", 24, 2, 3, 0, rm="rup")
    b.fp("fnmsub.s", 25, 10, 11, 8, rm="rmm")
    b.fp("fsqrt.d", 30, 4)
    b.fp("fsqrt.s", 31, 12)
    b.fp("fnmadd.d", 26, 3, 0, 1)
    b.fp("fnmadd.s", 27, 11, 8, 9)
    b.fp("fadd.d", 16, 2, 3)
    b.fp("fsub.s", 17, 10, 9)
    b.fp("fmul.d", 18, 2, 2)
    b.fp("fmul.s", 19, 10, 14)
    for fr in range(16, 32):
        b.check_freg(fr)
    b.check_flags(b.flags)

    # Group 3: exceptional cases, one flag set at a time.
    cases = [
        ("fmul.d", (20, 5, 5), OF | NX),        # 1e300^2 overflow
        ("fmul.d", (21, 6, 6), UF | NX),        # 1e-300^2 underflow
        ("fdiv.d", (22, 0, 7), DZ),             # 1.5 / -0 -> -inf
        ("fsub.d", (23, 0, 0), 0),              # +0
        ("fmul.s", (24, 13, 13), OF | NX),      # 1e30f^2
        ("fdiv.s", (25, 9, 15), NX),            # inexact
    ]
    for mn, ops, flags in cases:
        b.fp(mn, *ops)
        b.check_freg(ops[0])
        b.check_flags(flags)
    b.fp("fsub.d", 26, 0, 0, rm="rdn")          # -0 under RDN
    b.check_freg(26, 0x8000_0000_0000_0000)
    load_d([(1, 12), (2, 13), (3, 16), (4, 17), (5, 18)])  # -1, 0, qNaN(payload), inf, sNaN
    b.fp("fsqrt.d", 20, 1)                        # sqrt(-1) -> NaN, NV
    b.check_freg(20, fpx.CANON_QNAN_F64)
    b.check_flags(NV)
    b.fp("fmadd.d", 21, 4, 2, 0)                  # inf * 0 + x -> NV
    b.check_freg(21, fpx.CANON_QNAN_F64)
    b.check_flags(NV)
    b.fp("fadd.d", 22, 3, 0)                      # qNaN propagates canonically, no flag
    b.check_freg(22, fpx.CANON_QNAN_F64)
    b.check_flags(0)
    b.fp("fmul.d", 23, 5, 0)                      # sNaN -> NV
    b.check_freg(23, fpx.CANON_QNAN_F64)
    b.check_flags(NV)
    b.fp("fsub.d", 24, 4, 4)                      # inf - inf -> NV
    b.check_flags(NV)
    b.fp("fdiv.d", 25, 4, 4)                      # inf / inf -> NV
    b.check_freg(25, fpx.CANON_QNAN_F64)
    b.check_flags(NV)

    # Group 4: dynamic rounding through frm.
    load_d([(0, 0), (1, 1), (2, 2), (3, 3), (7, 9)])
    for rm in (RM_RTZ, RM_RDN, RM_RUP, RM_RMM, RM_RNE):
        b.set_frm(rm)
        b.fp("fdiv.d", 20, 0, 2)
        b.fp("fdiv.s", 21, 8, 10)
        b.fp("fmadd.d", 22, 2, 3, 1)
        b.fp("fcvt.w.d", A0, 7)
        b.fp("fcvt.l.s", A1, 9)
        b.fp("fsqrt.s", 23, 10)
        for fr in (20, 21, 22, 23):
            b.check_freg(fr)
        b.check(A0, b.x(A0))
        b.check(A1, b.x(A1))
        b.csrr(A2, CSR_FCSR)
        b.check(A2, (rm << 5) | b.flags)
        b.check_flags(b.flags)

    # Group 5: integer <-> FP conversions.
    load_d([(0, 9), (1, 10), (2, 11), (3, 8), (4, 1)])
    b.fp("fcvt.w.d", A0, 0, rm="rtz")             # -3.7 -> -3, NX
    b.fp("fcvt.wu.d", A1, 0, rm="rtz")            # negative -> 0, NV
    b.fp("fcvt.l.d", A2, 2, rm="rne")             # 1e19 -> INT64_MAX, NV
    b.fp("fcvt.lu.d", A3, 2, rm="rne")            # 1e19 fits u64
    b.fp("fcvt.w.d", A4, 1, rm="rmm")             # 2^32+5.75 -> INT32_MAX, NV
    b.fp("fcvt.wu.s", A5, 11, rm="rup")           # 3.0f
    b.fp("fcvt.lu.s", A6, 13, rm="rdn")           # 1e30f -> overflow, NV
    b.fp("fcvt.w.s", A7, 8, rm="rne")             # 1.5f -> 2 (ties-even), NX
    for r in (A0, A1, A2, A3, A4, A5, A6, A7):
        b.check(r, b.x(r))
    b.check_flags(b.flags)
    b.li(T0, INT64_MIN_U)
    b.li(T1, (1 << 60) + 1)
    b.li(T2, 0xFFFF_FFFF_8000_0001)
    b.fp("fcvt.d.l", 20, T0)
    b.fp("fcvt.s.l", 21, T1, rm="rup")
    b.fp("fcvt.d.w", 22, T2)
    b.fp("fcvt.s.wu", 23, T2, rm="rtz")
    b.fp("fcvt.d.lu", 24, T1, rm="rdn")
    b.fp("fcvt.s.w", 25, T2)
    b.fp("fcvt.d.wu", 26, T2)
    b.fp("fcvt.s.lu", 27, T0, rm="rmm")
    for fr in range(20, 28):
        b.check_freg(fr)
    b.check_flags(b.flags)

    # Group 6: f64 <-> f32 <-> f16 (Zfhmin) conversions and moves.
    load_d([(0, 2), (1, 5), (2, 14)])
    load_s([(18, 10), (14, 6), (10, 2)])
    b.fp("flh", 16, S2, 0)
    b.fp("flh", 17, S2, 2)
    b.fp("fcvt.s.d", 20, 0)                       # 1/3 -> inexact
    b.fp("fcvt.s.d", 21, 1, rm="rtz")             # 1e300 -> max finite, OF|NX
    b.fp("fcvt.d.s", 22, 10)                      # 0.1f exact widening
    b.fp("fcvt.h.s", 23, 18, rm="rne")            # 65504.75 -> 65504
    b.fp("fcvt.h.d", 24, 2, rm="rup")             # 0.1 -> f16
    b.fp("fcvt.s.h", 25, 16)                      # f16 1.0 -> 1.0f
    b.fp("fcvt.d.h", 26, 17)                      # -5.0
    b.fp("fcvt.h.s", 27, 14, rm="rdn")            # 1e-30f -> 0 (UF|NX)
    b.fp("fmv.x.h", A0, 23)
    b.fp("fmv.x.w", A1, 20)
    b.li(T0, 0x5A5A_C248)                         # upper bits must be discarded
    b.fp("fmv.h.x", 28, T0)
    b.fp("fcvt.d.h", 29, 28)
    for fr in range(20, 30):
        b.check_freg(fr)
    b.check(A0, b.x(A0))
    b.check(A1, b.x(A1))
    b.check_flags(b.flags)

    # Group 7: Zfa.
    for fr, idx in ((20, 0), (21, 1), (22, 16), (23, 30), (24, 31)):
        b.fp("fli.d", fr, idx)
    for fr, idx in ((25, 2), (26, 17), (27, 29)):
        b.fp("fli.s", fr, idx)
    for fr in range(20, 28):
        b.check_freg(fr)
    load_d([(0, 8), (1, 7), (2, 13), (3, 16), (4, 9), (5, 10)])  # 2.5 -0 +0 qNaN -3.7 2^32+5.75
    load_s([(8, 0), (9, 1), (15, 12)])                           # 1.5f -2.75f sNaN
    b.fp("fminm.d", 20, 1, 2)                     # -0
    b.fp("fmaxm.d", 21, 1, 2)                     # +0
    b.fp("fminm.d", 22, 0, 3)                     # NaN -> canonical NaN
    b.fp("fmaxm.s", 23, 8, 15)                    # with sNaN, NV
    b.fp("fminm.s", 24, 9, 8)
    b.fp("fround.d", 25, 0, rm="rne")             # 2.5 -> 2.0
    b.fp("froundnx.d", 26, 0, rm="rup")           # 2.5 -> 3.0, NX
    b.fp("fround.s", 27, 10, rm="rmm")            # 0.1f -> 0
    b.fp("froundnx.s", 28, 18, rm="rtz")          # 65504.75 -> 65504, NX
    b.fp("fround.d", 29, 4, rm="rdn")             # -3.7 -> -4
    b.fp("fcvtmod.w.d", A0, 5)                    # 2^32+5.75 -> 5, NV
    b.fp("fcvtmod.w.d", A1, 4)                    # -3.7 -> -3, NX
    b.fp("fleq.d", A2, 1, 2)                      # -0 <= +0
    b.fp("fltq.d", A3, 3, 0)                      # quiet compare with NaN: no NV
    for fr in range(20, 30):
        b.check_freg(fr)
    for r in (A0, A1, A2, A3):
        b.check(r, b.x(r))
    b.check_flags(b.flags)

    # Group 8: NaN-boxing behaviour of improperly boxed single operands.
    b.li(T0, 0x0000_0000_3F80_0000)
    b.fp("fmv.d.x", 5, T0)                        # raw 1.0f without NaN box
    b.fp("fadd.s", 20, 5, 8)                      # -> canonical NaN (boxed)
    b.fp("fsgnj.s", 21, 5, 8)                     # canonical NaN magnitude, sign of 1.5f
    b.fp("fsgnjn.s", 22, 8, 5)
    b.fp("fcvt.d.s", 23, 5)
    b.fp("fclass.s", A0, 5)
    b.fp("fmv.x.w", A1, 5)                        # raw low 32 bits, no unboxing
    b.fp("fsgnjx.d", 24, 0, 1)
    b.fp("fmin.s", 25, 5, 8)                      # NaN operand ignored
    b.fp("feq.s", A2, 5, 5)
    b.fp("flt.s", A3, 5, 8)                       # signaling compare with NaN: NV
    b.fp("fclass.d", A4, 1)
    b.fp("fle.d", A5, 1, 2)
    b.fp("fmax.d", 26, 1, 2)
    b.fp("flt.d", A6, 4, 0)
    b.fp("feq.d", A7, 0, 0)
    for fr in (20, 21, 22, 23, 24, 25, 26):
        b.check_freg(fr)
    for r in (A0, A1, A2, A3, A4, A5, A6, A7):
        b.check(r, b.x(r))
    b.check_flags(b.flags)

    # Group 9: FP stores and reloads.
    b.fp("fsd", 0, S3, 0)
    b.fp("fsw", 8, S3, 8)
    b.fp("fsw", 5, S3, 12)                        # raw low half of an unboxed register
    b.fp("fsh", 16, S3, 16)
    b.fp("fsh", 23, S3, 18)
    b.fp("fsd", 26, S3, 24)
    b.fp("flw", 27, S3, 12)
    b.fp("flh", 28, S3, 18)
    b.fp("fld", 29, S3, 8)
    hmem = b.hart.mem
    for off in (0, 8, 16, 24):
        b.check_mem(S3, off, 8, int.from_bytes(hmem[scratch + off:scratch + off + 8], "little"))
    for fr in (27, 28, 29):
        b.check_freg(fr)
    b.check_flags(0, clear=False)
    b.check_csr(CSR_MSTATUS, FS_DIRTY | MS_SD, MS_FS | MS_SD)
    return b.finish()


# ---------------------------------------------------------------------------
# c) Zicsr, MRET / SRET, delegation
# ---------------------------------------------------------------------------
def _csr_sequence(b: Builder, csr: int, ops: Sequence[Tuple[str, int]], legal) -> None:
    """Run CSRRx ops on ``csr``; ``legal`` maps a written value to its read-back."""
    cur = None
    for kind, val in ops:
        is_imm = kind.endswith("i")
        if not is_imm:
            b.li(T1, val)
        enc = {"csrrw": pp.csrrw, "csrrs": pp.csrrs, "csrrc": pp.csrrc,
               "csrrwi": pp.csrrwi, "csrrsi": pp.csrrsi, "csrrci": pp.csrrci}[kind]
        b.emit(enc(T2, csr, val if is_imm else T1))
        old = b.x(T2)
        if cur is not None:
            b.check(T2, cur)
        base = old if cur is None else cur
        new = val if kind.startswith("csrrw") else (base | val) if kind.startswith("csrrs") else (base & ~val)
        cur = legal(u64(new))
        b.check_csr(csr, cur)


def _gen_c() -> TortureProgram:
    b = Builder(NAME_C, "generic")
    b.emit(pp.csrrw(0, CSR_MIE, ZERO))
    b.emit(pp.csrrw(0, CSR_MIDELEG, ZERO))
    b.emit(pp.csrrw(0, CSR_SATP, ZERO))
    # PMP entry 0: NAPOT over the whole address space, RWX for S/U.
    b.li(T0, MASK64)
    b.csrw(pp.CSR_PMPADDR0, T0)
    b.li(T0, pp.pmpcfg_byte("NAPOT", r=True, w=True, x=True))
    b.csrw(pp.CSR_PMPCFG0, T0)
    b.check_csr(pp.CSR_PMPCFG0, 0x1F)
    b.emit(pp.sfence_vma())

    _csr_sequence(b, CSR_MSCRATCH, [
        ("csrrw", 0xDEAD_BEEF_0BAD_F00D), ("csrrs", 0x0000_FFFF_0000_0001),
        ("csrrc", 0xF000_0000_0000_000F), ("csrrwi", 0x15), ("csrrsi", 0x0A),
        ("csrrci", 0x05), ("csrrw", 0x0123_4567_89AB_CDEF)], lambda v: v)
    _csr_sequence(b, CSR_MEPC, [
        ("csrrw", 0x0001_2345), ("csrrs", 0x3), ("csrrc", 0x40), ("csrrwi", 0x1F),
        ("csrrsi", 0x01), ("csrrci", 0x06)], lambda v: v & ~1)
    _csr_sequence(b, CSR_SSCRATCH, [
        ("csrrw", 0x5555_AAAA_3333_CCCC), ("csrrc", 0x0000_FFFF_0000_FFFF),
        ("csrrs", 0x1), ("csrrwi", 0x1F), ("csrrci", 0x11), ("csrrsi", 0x04)], lambda v: v)
    _csr_sequence(b, CSR_STVEC, [
        ("csrrw", 0x0001_2340), ("csrrs", 0x1000), ("csrrc", 0x0040),
        ("csrrwi", 0x10), ("csrrsi", 0x08), ("csrrci", 0x10)], lambda v: v)
    _csr_sequence(b, CSR_MEDELEG, [
        ("csrrw", (1 << 9) | (1 << 8) | (1 << 3)), ("csrrc", 1 << 8), ("csrrs", (1 << 12) | (1 << 13)),
        ("csrrwi", 0x09), ("csrrsi", 0x01), ("csrrci", 0x08), ("csrrw", 1 << 9)], lambda v: v)

    # mstatus: only fields under program control are compared.
    b.li(T1, MS_KNOWN)
    b.emit(pp.csrrc(T2, CSR_MSTATUS, T1))
    b.check_csr(CSR_MSTATUS, 0, MS_KNOWN)
    b.li(T1, (PRIV_S << 11) | MS_SUM)
    b.emit(pp.csrrs(T2, CSR_MSTATUS, T1))
    b.li(TCHK, MS_KNOWN)
    b.emit(AND(T2, T2, TCHK))
    b.check(T2, 0)
    b.check_csr(CSR_MSTATUS, (PRIV_S << 11) | MS_SUM, MS_KNOWN)
    b.emit(pp.csrrsi(T2, CSR_MSTATUS, 2))
    b.check_csr(CSR_MSTATUS, (PRIV_S << 11) | MS_SUM | MS_SIE, MS_KNOWN)
    b.check_csr(CSR_SSTATUS, MS_SUM | MS_SIE, MS_SUM | MS_SIE | MS_SPP)
    b.emit(pp.csrrci(T2, CSR_MSTATUS, 2))
    b.li(TCHK, MS_KNOWN)
    b.emit(AND(T2, T2, TCHK))
    b.check(T2, (PRIV_S << 11) | MS_SUM | MS_SIE)
    b.csrr(T0, CSR_MSTATUS)
    b.li(T1, ~MS_KNOWN)
    b.emit(AND(T0, T0, T1))
    b.li(T1, MS_MXR | MS_SPP | (PRIV_U << 11))
    b.emit(OR(T0, T0, T1))
    b.emit(pp.csrrw(T2, CSR_MSTATUS, T0))
    b.li(TCHK, MS_KNOWN)
    b.emit(AND(T2, T2, TCHK))
    b.check(T2, (PRIV_S << 11) | MS_SUM)
    b.check_csr(CSR_MSTATUS, MS_MXR | MS_SPP, MS_KNOWN)
    b.li(T1, MS_MXR | MS_SPP | MS_SUM)
    b.emit(pp.csrrc(T2, CSR_MSTATUS, T1))
    b.check_csr(CSR_MSTATUS, 0, MS_KNOWN)

    # Final trap configuration.
    b.la(T0, b.labels["SHANDLER"])
    b.csrw(CSR_STVEC, T0)
    b.check_csr(CSR_STVEC, b.labels["SHANDLER"])
    b.check_csr(CSR_MEDELEG, 1 << 9)

    # M -> S via MRET.
    b.li(S2, 0x1357_9BDF_2468_ACE0)
    b.enter(PRIV_S)
    b.li(S3, 0x0F0F_0F0F_0F0F_0F0F)
    b.emit(sx.ANDN(S4, S2, S3))
    b.emit(pp.csrrw(S5, CSR_SSCRATCH, S4))
    # Delegated S-mode ECALL -> S handler -> continuation in S-mode.
    epc = b.trap_point([ECALL()])
    if b.hart.priv != PRIV_S:
        raise b.err("ECALL from S was not delegated")
    b.check(T3, CAUSE_ECALL_S)
    b.check(T4, epc)
    b.check(T5, 0)
    b.check_csr(CSR_SSTATUS, MS_SPP, MS_SPP | MS_SIE)
    b.check_csr(CSR_SCAUSE, CAUSE_ECALL_S)
    b.check(S5, 0x0E)
    b.check(S4, sx.ref_andn(0x1357_9BDF_2468_ACE0, 0x0F0F_0F0F_0F0F_0F0F))
    _csr_sequence(b, CSR_SSCRATCH, [("csrrw", 0xCAFE_0000_0000_BABE), ("csrrsi", 0x3),
                                    ("csrrci", 0x2), ("csrrs", 0x10), ("csrrc", 0xBABE)], lambda v: v)
    # S -> U via SRET.
    b.li(T0, MS_SPP)
    b.emit(pp.csrrc(0, CSR_SSTATUS, T0))
    b.emit(AUIPC(T0, 0))
    b.emit(ADDI(T0, T0, 16))
    b.csrw(CSR_SEPC, T0)
    b.emit(SRET())
    if not b.live or b.hart.priv != PRIV_U:
        raise b.err("SRET did not enter U-mode")
    u_entry = b.pc
    b.li(S6, 0x0000_7777_0000_1234)
    b.emit(sx.CPOP(S7, S6))
    b.emit(sx.MUL(S8, S6, S6))
    u_epc = b.trap_point([ECALL()])
    b.check_trap(CAUSE_ECALL_U, u_epc, (0,), PRIV_U)
    b.check_csr(CSR_MCAUSE, CAUSE_ECALL_U)
    b.check_csr(CSR_MEPC, u_epc)
    b.check_csr(CSR_MSTATUS, 0, MS_SPP | MS_MPP)
    b.check_csr(CSR_SEPC, u_entry)
    b.check_csr(CSR_SCAUSE, CAUSE_ECALL_S)
    b.check(S7, sx.ref_cpop(0x0000_7777_0000_1234))
    b.check(S8, sx.ref_mul(0x0000_7777_0000_1234, 0x0000_7777_0000_1234))
    return b.finish()


# ---------------------------------------------------------------------------
# d) PMP: 16 entries, TOR / NA4 / NAPOT, priority, lock
# ---------------------------------------------------------------------------
PMP_A0 = 0x1_8000
PMP_A1 = 0x1_8010
PMP_NOX = 0x1_8800
PMP_XONLY = 0x1_A000
PMP_TOR_LO = 0x1_9000
PMP_TOR_MID = 0x1_9100
PMP_TOR_HI = 0x1_9200
PMP_T9_LO = 0x1_B000
PMP_NA4_10 = 0x1_B040
PMP_NAPOT8 = 0x1_B080
PMP_RWX12 = 0x1_B100
PMP_LOCKED = 0x1_C000
PMP_NOMATCH = 0x1_D000


def _pmp_layout() -> Tuple[List[int], List[int]]:
    c = pp.pmpcfg_byte
    cfg = [
        c("NA4", r=True),                          # 0: read-only word overriding entry 5
        c("NA4"),                                  # 1: no permission word overriding entry 5
        c("OFF"),                                  # 2: TOR base
        c("TOR", r=True, w=True),                  # 3: [0x19000, 0x19100) RW
        c("TOR", r=True),                          # 4: [0x19100, 0x19200) R
        c("NAPOT", r=True, w=True),                # 5: 4 KiB RW (no X)
        c("NAPOT", r=True, x=True),                # 6: code RX
        c("NAPOT", x=True),                        # 7: execute-only page
        c("OFF"),                                  # 8: TOR base
        c("TOR", r=True, w=True),                  # 9: [0x1B000, 0x1B040) RW
        c("NA4", r=True, w=True),                  # 10: RW word (partial-match trap)
        c("NAPOT", r=True),                        # 11: smallest NAPOT, read-only
        c("NAPOT", r=True, w=True, x=True),        # 12: RWX
        c("OFF"),                                  # 13: spare address register
        c("NAPOT", r=True, lock=True),             # 14: locked read-only (applies to M)
        c("NAPOT", r=True, w=True),                # 15: general data RW
    ]
    addr = [
        pp.pmp_na4_encode(PMP_A0), pp.pmp_na4_encode(PMP_A1), pp.pmp_tor_encode(PMP_TOR_LO),
        pp.pmp_tor_encode(PMP_TOR_MID), pp.pmp_tor_encode(PMP_TOR_HI),
        pp.pmp_napot_encode(0x1_8000, 0x1000), pp.pmp_napot_encode(CODE_BASE, 0x1_0000),
        pp.pmp_napot_encode(PMP_XONLY, 0x100), pp.pmp_tor_encode(PMP_T9_LO),
        pp.pmp_tor_encode(PMP_NA4_10), pp.pmp_na4_encode(PMP_NA4_10),
        pp.pmp_napot_encode(PMP_NAPOT8, 8), pp.pmp_napot_encode(PMP_RWX12, 0x40),
        pp.pmp_tor_encode(0x1_E000), pp.pmp_napot_encode(PMP_LOCKED, 0x100),
        pp.pmp_napot_encode(DATA_BASE, 0x8000),
    ]
    return cfg, addr


def _gen_d() -> TortureProgram:
    b = Builder(NAME_D, "generic")
    cfg, addr = _pmp_layout()
    init = {}

    def pattern(base: int, n: int, seed: int) -> None:
        rng = SplitMix64(seed)
        vals = [rng.next64() for _ in range(n)]
        b.data_u64(base, vals)
        for i, v in enumerate(vals):
            init[base + 8 * i] = v

    pattern(PMP_A0, 64, 1)
    pattern(PMP_TOR_LO, 64, 2)
    pattern(PMP_T9_LO, 64, 3)
    pattern(PMP_LOCKED, 16, 4)
    b.data(PMP_XONLY, b"".join(w.to_bytes(4, "little") for w in (ADDI(T0, ZERO, 0x5A), JALR(ZERO, RA, 0))))
    b.data(PMP_NOX, bytes(8))
    b.data(PMP_NOMATCH, bytes(8))

    shadow = bytearray(MEM_SIZE)
    for base, chunk in b.chunks.items():
        shadow[base:base + len(chunk)] = chunk

    def mem32(a: int) -> int:
        return int.from_bytes(b.hart.mem[a:a + 4], "little")

    def mem64(a: int) -> int:
        return int.from_bytes(b.hart.mem[a:a + 8], "little")

    for r in (CSR_MIE, CSR_MIDELEG, CSR_MEDELEG, CSR_SATP):
        b.emit(pp.csrrw(0, r, ZERO))
    for i, v in enumerate(addr):
        b.li(T0, v)
        b.emit(pp.csrrw(T1, pp.pmpaddr_csr(i), T0))
        b.check_csr(pp.pmpaddr_csr(i), v)
    packed = pp.pmpcfg_pack(cfg)
    for csr in sorted(packed):
        b.li(T0, packed[csr])
        b.csrw(csr, T0)
        b.check_csr(csr, packed[csr])
    b.emit(pp.sfence_vma())

    def model_ok(a: int, size: int, priv: int, acc: str) -> bool:
        return pp.pmp_check(cfg, addr, a, size, priv, acc)

    # Permitted S-mode and U-mode accesses.
    for priv in (PRIV_S, PRIV_U):
        loads = [(A2, LW, PMP_A0, 4), (A3, LW, PMP_A1 + 4, 4), (A4, LD, PMP_TOR_LO + 0x10, 8),
                 (A5, LW, PMP_TOR_MID + 0x40, 4), (A6, LD, PMP_T9_LO + 0x38, 8),
                 (A7, LW, PMP_NA4_10, 4), (S2, LD, PMP_NAPOT8, 8), (S3, LD, PMP_LOCKED + 8, 8)]
        stores = [(PMP_A0 + 4, 4), (PMP_TOR_LO + 0x20 + 8 * priv, 8), (PMP_T9_LO + 8 * priv, 8),
                  (PMP_NA4_10, 4), (PMP_RWX12 + 0x10 + 8 * priv, 8), (0x1_8100 + 8 * priv, 8)]
        b.enter(priv)
        for rd, op, a, size in loads:
            if not model_ok(a, size, priv, "R"):
                raise b.err("PMP model denies a permitted load")
            b.li(T1, a)
            b.emit(op(rd, T1, 0))
        b.li(T2, 0x0BAD_C0DE_0000_0000 | (priv << 8))
        for i, (a, size) in enumerate(stores):
            if not model_ok(a, size, priv, "W"):
                raise b.err("PMP model denies a permitted store")
            b.li(T1, a)
            b.emit(ADDI(T2, T2, 1))
            b.emit((SW if size == 4 else SD)(T1, T2, 0))
        b.li(T1, PMP_XONLY)
        b.emit(JALR(RA, T1, 0))                   # execute-only snippet sets t0 = 0x5A
        b.back_to_m()
        for rd, _, a, size in loads:
            raw = int.from_bytes(shadow[a:a + size], "little")
            b.check(rd, u64(sext(raw, 32)) if size == 4 else raw)
        b.check(T0, 0x5A)
        for i, (a, size) in enumerate(stores):
            val = ((0x0BAD_C0DE_0000_0000 | (priv << 8)) + i + 1) & ((1 << (8 * size)) - 1)
            shadow[a:a + size] = val.to_bytes(size, "little")
            b.li(T1, a)
            b.check_mem(T1, 0, size, val)

    # Forbidden accesses: precise access faults with the destination unchanged.
    faults = [
        (PRIV_U, "store", PMP_A0, 4),          # entry 0 (R) overrides entry 5 (RW)
        (PRIV_S, "load", PMP_A1, 4),           # entry 1 (none) overrides entry 5
        (PRIV_U, "store", PMP_TOR_MID + 0x40, 8),
        (PRIV_S, "load", PMP_NA4_10, 8),       # partial match of NA4 entry 10
        (PRIV_U, "store", PMP_NAPOT8, 4),
        (PRIV_S, "load", PMP_XONLY, 4),        # execute-only page
        (PRIV_U, "fetch", PMP_NOX, 4),         # RW page without X
        (PRIV_S, "load", PMP_NOMATCH, 8),      # no matching entry
        (PRIV_U, "store", PMP_LOCKED, 8),
        (PRIV_S, "fetch", PMP_NOMATCH, 4),
        (PRIV_S, "store", PMP_TOR_HI, 4),      # just above the TOR range
        (PRIV_U, "load", PMP_RWX12 + 0x40, 4),  # just above NAPOT entry 12
    ]
    sentinel = 0x5E7_1E7_0000_0000
    for k, (priv, kind, a, size) in enumerate(faults):
        acc = {"load": "R", "store": "W", "fetch": "X"}[kind]
        if model_ok(a, size, priv, acc):
            raise b.err("PMP model permits an intended fault")
        before = [mem32(a + off) for off in range(0, size, 4)]
        b.enter(priv)
        b.li(T0, sentinel + k)
        b.li(T1, a)
        b.li(T2, 0xFFFF_0000_FFFF_0000 ^ k)
        if kind == "load":
            insn = (LW if size == 4 else LD)(T0, T1, 0)
            cause = CAUSE_LOAD_ACCESS
        elif kind == "store":
            insn = (SW if size == 4 else SD)(T1, T2, 0)
            cause = CAUSE_STORE_ACCESS
        else:
            insn = JALR(ZERO, T1, 0)
            cause = CAUSE_FETCH_ACCESS
        tpc = b.trap_point([insn])
        b.check_trap(cause, a if kind == "fetch" else tpc, (0, a), priv)
        b.check(T0, sentinel + k)
        if kind != "fetch":
            for i, word in enumerate(before):
                b.check_mem(T1, 4 * i, 4, word)   # 4-byte reads: whole-entry matches only

    # M-mode: unlocked entries do not apply, the locked entry does.
    b.li(T1, PMP_A1)
    b.emit(LW(A2, T1, 0))
    b.check(A2, u64(sext(mem32(PMP_A1), 32)))
    b.li(T2, 0x0000_0000_7654_3210)
    b.emit(SW(T1, T2, 0))
    b.check_mem(T1, 0, 4, 0x7654_3210)
    b.li(T1, PMP_LOCKED)
    b.emit(LD(A3, T1, 0x10))
    b.check(A3, init[PMP_LOCKED + 0x10])
    tpc = b.trap_point([SD(T1, T2, 0)])
    b.check_trap(CAUSE_STORE_ACCESS, tpc, (0, PMP_LOCKED), PRIV_M)
    b.check_mem(T1, 0, 8, init[PMP_LOCKED])
    b.li(T1, PMP_LOCKED + 0x80)
    b.trap_point([JALR(ZERO, T1, 0)])
    b.check_trap(CAUSE_FETCH_ACCESS, PMP_LOCKED + 0x80, (0, PMP_LOCKED + 0x80), PRIV_M)
    # Locked registers ignore writes; neighbours stay writable.
    b.li(T0, pp.pmp_napot_encode(0x2_0000, 0x1000))
    b.emit(pp.csrrw(T1, pp.pmpaddr_csr(14), T0))
    b.check(T1, addr[14])
    b.check_csr(pp.pmpaddr_csr(14), addr[14])
    b.li(T0, pp.pmp_na4_encode(0x1_E100))
    b.emit(pp.csrrw(T1, pp.pmpaddr_csr(13), T0))
    b.check(T1, addr[13])
    b.check_csr(pp.pmpaddr_csr(13), pp.pmp_na4_encode(0x1_E100))
    new2 = packed[pp.CSR_PMPCFG2] & ~(0xFF << 48)
    b.li(T0, new2)
    b.emit(pp.csrrw(T1, pp.CSR_PMPCFG2, T0))
    b.check(T1, packed[pp.CSR_PMPCFG2])
    b.check_csr(pp.CSR_PMPCFG2, packed[pp.CSR_PMPCFG2])
    return b.finish()


# ---------------------------------------------------------------------------
# e) precise exceptions behind long-latency DIV / FDIV.D / FMADD.D and stores
# ---------------------------------------------------------------------------
def _gen_e() -> TortureProgram:
    b = Builder(NAME_E, "snapshot")
    save = SNAPSHOT_AREA
    buf = DATA_BASE + 0x2000
    pool = DATA_BASE
    b.data(save, bytes(0x220))
    canary = 0xC0DE_CAFE_F00D_0000
    b.data_u64(buf, [canary + i for i in range(16)])
    dvals = [1.0 / 3.0, 7.0, 1e-3, -2.5, 0.0, 1e300, 3.141592653589793, -1e-310, 2.0, 1.25]
    b.data_u64(pool, [f64_bits(v) for v in dvals])
    b.li(T0, save)
    b.csrw(CSR_MSCRATCH, T0)
    b.li(T0, MS_FS)
    b.emit(pp.csrrc(0, CSR_MSTATUS, T0))
    b.li(T0, FS_INITIAL)
    b.emit(pp.csrrs(0, CSR_MSTATUS, T0))
    b.emit(pp.csrrw(0, CSR_MIE, ZERO))
    b.emit(pp.csrrwi(0, CSR_FCSR, 0))
    b.li(S0, buf)
    b.li(S1, pool)
    for i in range(10):
        b.fp("fld", i, S1, 8 * i)
    rng = SplitMix64(0x4D34_0E05)
    for r in range(10, 32):
        b.fp("fmv.d.x", r, ZERO) if r % 7 == 0 else b.fp("fld", r, S1, 8 * (r % 10))

    illegal_rm = fpx.encode("fadd.d", 12, 1, 2, rm="rne") | (5 << 12)
    scenarios = [
        ("illegal-fp-rm", [illegal_rm], CAUSE_ILLEGAL, lambda pc, w, a: (0, w)),
        ("misaligned-ld", [LD(T0, S0, 3)], CAUSE_MISALIGNED_LOAD, lambda pc, w, a: (0, a)),
        ("illegal-csr-ro", [pp.csrrw(0, CSR_MVENDORID, T1)], CAUSE_ILLEGAL, lambda pc, w, a: (0, w)),
        ("misaligned-lw", [LW(A5, S0, 0x22)], CAUSE_MISALIGNED_LOAD, lambda pc, w, a: (0, a)),
    ]
    for idx, (_, trap, cause, tvals) in enumerate(scenarios):
        # fresh integer operands
        for r in (A0, A1, A2, T0, T1, A5, S2, S3, S4, S5, S6, S7, T2):
            b.li(r, rng.next64() | 1)
        b.li(A1, 0x0000_0000_0000_0007 + idx)
        b.emit(pp.csrrwi(0, CSR_FFLAGS, 0))
        b.flags = 0
        pre = [
            sx.DIV(A3, A0, A1),
            fpx.encode("fdiv.d", 10, 0, 1),
            fpx.encode("fmadd.d", 11, 2, 3, 6),
            sx.MUL(A4, A0, A2),
            SD(S0, A3, 0),
            fpx.encode("fsd", 10, S0, 8),
            SW(S0, A4, 16),
            sx.REMU(A6, A0, A1),
            fpx.encode("fsqrt.d", 13, 6),
        ]
        shadow = [
            sx.DIV(A0, A0, ZERO), sx.REM(A1, A1, ZERO), fpx.encode("fdiv.d", 1, 1, 4),
            fpx.encode("fmadd.d", 2, 5, 5, 5), fpx.encode("fsqrt.d", 3, 3), SD(S0, A0, 24),
            fpx.encode("fsd", 1, S0, 32), SW(S0, A2, 40), ADDI(CK0, CK0, 1),
            pp.csrrwi(0, CSR_FFLAGS, 0x1F), pp.csrrwi(0, CSR_FRM, 3), XORI(S2, S2, -1),
            sx.MULH(S3, S3, S3), SD(S0, S3, 48),
        ]
        tpc = b.trap_point(trap, pre=pre, shadow=shadow, illegal=(cause == CAUSE_ILLEGAL))
        xs, fs, flags = b.pre_trap
        addr = None
        if cause == CAUSE_MISALIGNED_LOAD:
            ins = decode(trap[0], 32)
            addr = u64(xs[ins.rs1] + ins.imm)
        # Independent prediction of the older long-latency results.
        if xs[A3] != sx.ref_div(xs[A0], xs[A1]) or xs[A6] != sx.ref_remu(xs[A0], xs[A1]):
            raise b.err("older DIV/REMU result mismatch")
        fd, fl1 = fp_arith("fdiv", "D", [b.F[0], b.F[1]], RM_RNE)
        fm, fl2 = fp_arith("fmadd", "D", [b.F[2], b.F[3], b.F[6]], RM_RNE)
        fq, fl3 = fp_arith("fsqrt", "D", [b.F[6]], RM_RNE)
        if (fs[10], fs[11], fs[13], flags) != (fd, fm, fq, fl1 | fl2 | fl3):
            raise b.err("older FP results mismatch")
        b.F[10], b.F[11], b.F[13] = fd, fm, fq
        # Trap identity.
        b.check(T3, cause)
        b.check(T4, tpc)
        b.check_any(T5, tvals(tpc, trap[0], addr))
        b.check_csr(CSR_MSTATUS, PRIV_M << 11, MS_MPP)
        b.check_csr(CSR_MCAUSE, cause)
        # Architectural snapshot taken by the handler.
        b.csrr(S8, CSR_MSCRATCH)
        b.check(S8, save)
        for r in range(1, 32):
            b.emit(LD(T0, S8, 8 * r))
            b.check(T0, xs[r])
        for r in range(32):
            b.emit(LD(T0, S8, 256 + 8 * r))
            b.check(T0, fs[r])
        b.emit(LD(T0, S8, 512))
        b.check(T0, flags)
        b.check_csr(CSR_FFLAGS, flags)
        b.check_csr(CSR_FRM, 0)
        # Older stores visible, younger stores absent.
        b.check_mem(S0, 0, 8, xs[A3])
        b.check_mem(S0, 8, 8, fs[10])
        b.check_mem(S0, 16, 4, xs[A4] & MASK32)
        for off in (24, 32, 40, 48):
            b.check_mem(S0, off, 8, canary + off // 8)
        b.check_mem(S0, 20, 4, (canary + 2) >> 32)
        b.flags = flags
    b.check_csr(CSR_MSTATUS, FS_DIRTY | MS_SD, MS_FS | MS_SD)
    return b.finish()


# ---------------------------------------------------------------------------
# Public API
# ---------------------------------------------------------------------------
_GENERATORS = (_gen_a, _gen_b, _gen_c, _gen_d, _gen_e)


def build_torture_programs() -> List[TortureProgram]:
    """Build all programs with full metadata (used by the self-test)."""
    return [gen() for gen in _GENERATORS]


def generate_torture_programs() -> List[Tuple[str, bytes, Dict[int, bytes], int, int]]:
    """Return ``(name, code_bytes, init_mem, expected_cause, min_retired)`` tuples."""
    return [p.as_tuple() for p in build_torture_programs()]


# ---------------------------------------------------------------------------
# Self-test
# ---------------------------------------------------------------------------
class _Report:
    def __init__(self) -> None:
        self.total = 0
        self.failed: List[str] = []

    def ok(self, cond: bool, what: str) -> bool:
        self.total += 1
        if not cond:
            self.failed.append(what)
            print("  FAIL  %s" % what)
        return cond


_BASE_GOLDEN = [
    (ADDI(A0, A0, 1), 0x00150513), (LUI(A0, 0x12345), 0x12345537), (JAL(RA, 0), 0x000000EF),
    (JAL(ZERO, 0), 0x0000006F), (JAL(ZERO, -4), 0xFFDFF06F), (LD(A0, SP, 8), 0x00813503),
    (SD(SP, A0, 8), 0x00A13423), (BEQ(A0, A1, 8), 0x00B50463), (AUIPC(T0, 0), 0x00000297),
    (JALR(ZERO, RA, 0), 0x00008067), (SLLI(A0, A0, 63), 0x03F51513), (ADDIW(A0, A0, -1), 0xFFF5051B),
    (SRAI(A0, A0, 3), 0x40355513), (ECALL(), 0x00000073), (EBREAK(), 0x00100073),
    (MRET(), 0x30200073), (SRET(), 0x10200073), (BNE(T0, ZERO, -8), 0xFE029CE3),
    (SW(SP, RA, -4), 0xFE112E23), (LW(A5, A0, -2048), 0x80052783),
]


def _selftest_encoders(rep: _Report) -> None:
    for got, want in _BASE_GOLDEN:
        rep.ok(got == want, "base encoding 0x%08x == 0x%08x" % (got, want))
    try:
        import rv64i_model as ref  # optional cross-check
    except Exception:  # pragma: no cover - helper may need modules not present
        ref = None
    if ref is not None:
        for fn, args in (("ADDI", (5, 6, -7)), ("LD", (7, 8, 16)), ("SD", (8, 9, -16)),
                         ("BEQ", (1, 2, -64)), ("JAL", (1, 2048)), ("LUI", (3, 0x12345000))):
            mine = globals()[fn](*(args if fn != "LUI" else (args[0], args[1] >> 12)))
            rep.ok(mine == getattr(ref, fn)(*args), "rv64i_model cross-check %s" % fn)
    # li sequences
    rng = SplitMix64(0x11)
    values = [0, 1, -1, 2047, -2048, 2048, 0x7FFF_FFFF, -0x8000_0000, 0x8000_0000, 0xFFFF_FFFF,
              0x7FFF_F800, 0x7FFF_FFFF_FFFF_FFFF, 1 << 63, 0x0123_4567_89AB_CDEF, 0x1000, 0x800]
    values += [rng.next64() for _ in range(200)]
    bad = 0
    for v in values:
        h = Hart()
        seq = li_sequence(A0, v)
        for i, w in enumerate(seq):
            h.mem[4 * i:4 * i + 4] = w.to_bytes(4, "little")
        h.run(len(seq))
        if h.x[A0] != u64(v) or len(seq) > 8:
            bad += 1
    rep.ok(bad == 0, "li_sequence loads %d constants exactly" % len(values))
    # decoder round-trip of every helper instruction
    miss = []
    for name, spec in sx.INSTRUCTIONS.items():
        k = spec.kind
        args = {"rr": (5, 6, 7), "r1": (5, 6), "sh6": (5, 6, 33), "sh5": (5, 6, 17),
                "c_ld": (9, 10, 2), "c_st": (9, 10, 2), "c_r1": (11,), "c_rr": (12, 13)}[k]
        w = spec.encode(*args)
        ins = decode(w, 16 if spec.length == 2 else 32)
        if ins is None or ins.mn != name:
            miss.append(name)
    for name, spec in fpx.INSTRUCTIONS.items():
        if spec.kind in ("csr", "csri"):
            continue
        nops = len([o for o in spec.operands if o != "rm"])
        w = spec.encode(*[(3 + i) for i in range(nops)])
        ins = decode(w, 32)
        if ins is None or ins.mn != name:
            miss.append(name)
    rep.ok(not miss, "decoder round-trips all helper instructions %s" % (miss or ""))
    rep.ok(decode(fpx.encode("fadd.d", 1, 2, 3, rm="rne") | (5 << 12), 32) is None,
           "reserved rounding mode decodes as illegal")


def _selftest_fp(rep: _Report) -> None:
    rng = SplitMix64(0xF00D)
    bad = []

    def rnd_double() -> float:
        while True:
            bits = rng.next64()
            e = (bits >> 52) & 0x7FF
            if 0x300 < e < 0x4F0:
                return struct.unpack("<d", struct.pack("<Q", bits))[0]

    for _ in range(300):
        a, b_, c = rnd_double(), rnd_double(), rnd_double()
        ab, bb, cb = f64_bits(a), f64_bits(b_), f64_bits(c)
        checks = [("fadd", [ab, bb], a + b_), ("fsub", [ab, bb], a - b_), ("fmul", [ab, bb], a * b_),
                  ("fdiv", [ab, bb], a / b_), ("fsqrt", [f64_bits(abs(a))], math.sqrt(abs(a)))]
        if hasattr(math, "fma"):
            checks.append(("fmadd", [ab, bb, cb], math.fma(a, b_, c)))
        for op, ops, host in checks:
            got, _ = fp_arith(op, "D", ops, RM_RNE)
            if got != f64_bits(host):
                bad.append((op, "D", ops))
        sa = struct.unpack("<f", struct.pack("<f", a % 1000.0 + 0.5))[0]
        sb = struct.unpack("<f", struct.pack("<f", b_ % 1000.0 + 1.5))[0]
        for op, host in (("fadd", sa + sb), ("fmul", sa * sb), ("fdiv", sa / sb), ("fsub", sa - sb)):
            got, _ = fp_arith(op, "S", [f32_bits(sa), f32_bits(sb)], RM_RNE)
            if got != f32_bits(host):
                bad.append((op, "S", sa, sb))
        got, _ = fp_arith("fsqrt", "S", [f32_bits(sa)], RM_RNE)
        if got != f32_bits(math.sqrt(sa)):
            bad.append(("fsqrt", "S", sa))
    rep.ok(not bad, "fp_arith matches host IEEE arithmetic (%d mismatches)" % len(bad))
    one, two, three = f64_bits(1.0), f64_bits(2.0), f64_bits(3.0)
    r_up, _ = fp_arith("fdiv", "D", [one, three], RM_RUP)
    r_dn, _ = fp_arith("fdiv", "D", [one, three], RM_RDN)
    rep.ok(r_up == r_dn + 1, "directed rounding brackets 1/3")
    rep.ok(fp_arith("fsqrt", "D", [two], RM_RNE)[1] == NX, "sqrt(2) raises NX only")


def _instruction_map(p: TortureProgram) -> Dict[int, Tuple[int, int]]:
    return {pc: (w, word) for pc, w, word in p.insns}


def _selftest_program(rep: _Report, p: TortureProgram) -> None:
    tag = p.name
    rep.ok(isinstance(p.name, str) and len(p.name) > 0, "%s: name" % tag)
    rep.ok(isinstance(p.code, bytes) and len(p.code) > 64, "%s: non-empty code" % tag)
    rep.ok(CODE_BASE + len(p.code) <= CODE_LIMIT, "%s: code below DATA_BASE" % tag)
    ok_mem = all(isinstance(a, int) and isinstance(c, bytes) and DATA_BASE <= a and a + len(c) <= MEM_SIZE
                 for a, c in p.init_mem.items())
    spans = sorted((a, a + len(c)) for a, c in p.init_mem.items())
    ok_mem &= all(spans[i][1] <= spans[i + 1][0] for i in range(len(spans) - 1))
    rep.ok(ok_mem, "%s: init_mem chunks in data RAM, non-overlapping" % tag)
    rep.ok(p.expected_cause in (CAUSE_BREAKPOINT, CAUSE_ECALL_M) and p.expected_cause != p.fail_cause,
           "%s: distinct pass/fail causes" % tag)

    # Instructions tile the code exactly and decode.
    imap = _instruction_map(p)
    pc, tiled = CODE_BASE, True
    for ipc, width, word in p.insns:
        if ipc != pc or int.from_bytes(p.code[ipc:ipc + width // 8], "little") != word:
            tiled = False
            break
        pc += width // 8
    rep.ok(tiled and pc == CODE_BASE + len(p.code), "%s: instruction records tile the image" % tag)
    bad = [ipc for ipc, w, word in p.insns if decode(word, w) is None and ipc not in p.illegal_pcs]
    rep.ok(not bad, "%s: %d instructions have valid encodings" % (tag, len(p.insns)))
    rep.ok(all(decode(imap[a][1], imap[a][0]) is None for a in p.illegal_pcs),
           "%s: intentional illegal words are illegal" % tag)

    # Branch / jump targets.
    bad_br = []
    for ipc, w, word in p.insns:
        ins = decode(word, w)
        if ins is None or ins.mn not in ("jal", "beq", "bne", "blt", "bge", "bltu", "bgeu"):
            continue
        tgt = ipc + ins.imm
        reenc = (JAL(ins.rd, ins.imm) if ins.mn == "jal"
                 else globals()[ins.mn.upper()](ins.rs1, ins.rs2, ins.imm))
        if tgt not in imap or tgt % 2 or reenc != word:
            bad_br.append(ipc)
    rep.ok(not bad_br, "%s: branch/jump targets land on instruction boundaries" % tag)

    # Checksum structure.
    bad_site = []
    for s in p.sites + p.final_sites:
        jw = imap.get(s.jal_pc)
        bw = imap.get(s.beq_pc)
        if not jw or not bw or decode(jw[1], 32).mn != "jal" or decode(jw[1], 32).rd != FAIL_LINK:
            bad_site.append(s.pc)
            continue
        if s.jal_pc + decode(jw[1], 32).imm != FAIL_ADDR:
            bad_site.append(s.pc)
            continue
        bi = decode(bw[1], 32)
        if bi.mn != "beq" or bi.rs1 != s.reg or bi.rs2 != TCHK or s.beq_pc + bi.imm != s.jal_pc + 4:
            bad_site.append(s.pc)
            continue
        if s.fold:
            fold = [imap.get(s.jal_pc + 4 + 4 * i, (0, 0))[1] for i in range(5)]
            want = [ADD(CK0, CK0, s.reg), SLLI(TCHK, CK1, 5), SRLI(CK1, CK1, 59),
                    OR(CK1, CK1, TCHK), XOR(CK1, CK1, s.reg)]
            if fold != want:
                bad_site.append(s.pc)
    rep.ok(not bad_site, "%s: %d check sites follow the check/fold pattern" % (tag, len(p.sites)))
    folded = tuple(v for s in p.sites if s.fold for v in s.values)
    ck = checksum_fold(folded)
    rep.ok(folded == p.fold_values and ck == p.checksums and all(ck), "%s: checksum prediction" % tag)
    fin = [(s.reg, s.values[0]) for s in p.final_sites]
    rep.ok(fin == [(CK0, ck[0]), (CK1, ck[1])], "%s: final checksum compares CK0/CK1" % tag)
    rep.ok(len(p.sites) >= 40, "%s: at least 40 self-checks (%d)" % (tag, len(p.sites)))

    # Replay from reset.
    h = run_image(p.code, p.init_mem)
    rep.ok(h.halted and h.final_cause == p.expected_cause,
           "%s: replay halts with cause %s (expected %d)" % (tag, h.final_cause, p.expected_cause))
    rep.ok(h.final_retired == p.min_retired, "%s: retired %s == min_retired %d"
           % (tag, h.final_retired, p.min_retired))
    fail_hit = any(FAIL_ADDR <= a < p.labels.get("MHANDLER", p.labels["START"]) for a in h.visited)
    rep.ok(not fail_hit, "%s: failure stub never executed" % tag)
    cov = all(s.beq_pc in h.visited and s.jal_pc not in h.visited for s in p.sites + p.final_sites)
    rep.ok(cov, "%s: every check executed and passed" % tag)
    rep.ok(tuple(t[0] for t in h.traps) == p.trap_causes, "%s: trap sequence reproducible" % tag)
    rep.ok(all(t[0] not in (CAUSE_BREAKPOINT, CAUSE_ECALL_M) for t in h.traps[:-1]),
           "%s: no intermediate trap uses a terminal cause" % tag)

    # Mutation: inverting one compare must reach the failure path.
    picks = [p.sites[0], p.sites[len(p.sites) // 2], p.sites[-1]]
    picks += [s for s in p.sites if s.priv != PRIV_M][:1]
    picks += [s for s in p.sites if s.priv == PRIV_U][:1]
    for s in picks:
        code = bytearray(p.code)
        w = int.from_bytes(code[s.beq_pc:s.beq_pc + 4], "little") ^ (1 << 12)
        code[s.beq_pc:s.beq_pc + 4] = w.to_bytes(4, "little")
        hm = run_image(bytes(code), p.init_mem)
        rep.ok(hm.halted and hm.final_cause == p.fail_cause,
               "%s: mutated check @0x%x (priv %d) fails with cause %d"
               % (tag, s.pc, s.priv, p.fail_cause))
    code = bytearray(p.code)
    a = p.final_sites[0].pc
    code[a:a + 4] = ADDI(TCHK, ZERO, 1).to_bytes(4, "little")
    hm = run_image(bytes(code), p.init_mem)
    rep.ok(hm.halted and hm.final_cause == p.fail_cause, "%s: corrupted checksum compare fails" % tag)


def _mnemonics(p: TortureProgram) -> set:
    out = set()
    for _, w, word in p.insns:
        ins = decode(word, w)
        if ins is not None:
            out.add(ins.mn)
    return out


def _selftest_coverage(rep: _Report, progs: Dict[str, TortureProgram]) -> None:
    pa = progs[NAME_A]
    mn_a = _mnemonics(pa)
    req = [n for grp in sx.REQUIRED.values() for n in grp]
    missing = [n for n in req if n not in mn_a]
    rep.ok(not missing, "%s: covers all %d M/Zba/Zbb/Zbs/Zicond/Zcb ops %s" % (NAME_A, len(req), missing or ""))
    rng = SplitMix64(0)
    ovf = all((INT64_MIN_U, MASK64) in _scalar_cases(n, rng) for n in ("div", "rem"))
    ovf32 = all((0xFFFF_FFFF_8000_0000, MASK64) in _scalar_cases(n, rng) for n in ("divw", "remw"))
    dz = all(any(c[1] & (MASK32 if n.endswith("w") else MASK64) == 0 for c in _scalar_cases(n, rng))
             for n in _DIV_OPS)
    rep.ok(ovf and ovf32 and dz, "%s: INT64_MIN/-1, INT32_MIN/-1 and divide-by-zero cases" % NAME_A)
    rep.ok(sum(1 for _, w, _ in pa.insns if w == 16) >= 30, "%s: dense Zcb 16-bit code" % NAME_A)
    rep.ok(any(s.priv == PRIV_M for s in pa.sites), "%s: M-mode checks" % NAME_A)

    pb = progs[NAME_B]
    mn_b = _mnemonics(pb)
    need_b = ["fmadd.d", "fmadd.s", "fmsub.d", "fmsub.s", "fnmsub.d", "fnmsub.s", "fnmadd.d",
              "fnmadd.s", "fadd.d", "fsub.s", "fmul.d", "fdiv.d", "fdiv.s", "fsqrt.d", "fsqrt.s",
              "fcvt.w.d", "fcvt.l.d", "fcvt.d.l", "fcvt.s.w", "fcvt.s.d", "fcvt.d.s", "fcvt.h.s",
              "fcvt.s.h", "fcvt.h.d", "fcvt.d.h", "fli.s", "fli.d", "fminm.d", "fmaxm.s",
              "fround.d", "froundnx.d", "fcvtmod.w.d", "flw", "fsw", "fld", "fsd", "flh", "fsh",
              "fmv.x.h", "fmv.h.x", "csrrwi", "csrrw", "csrrs", "csrrc"]
    missing = [n for n in need_b if n not in mn_b]
    rep.ok(not missing, "%s: covers FP/Zfa/Zfhmin/fcsr ops %s" % (NAME_B, missing or ""))

    pc_ = progs[NAME_C]
    csr_ops = set()
    for _, w, word in pc_.insns:
        ins = decode(word, w)
        if ins is not None and ins.mn.startswith("csrr"):
            csr_ops.add((ins.mn, ins.imm & 0xFFF))
    for csr in (CSR_MSCRATCH, CSR_MEPC, CSR_SSCRATCH, CSR_STVEC, CSR_MEDELEG):
        kinds = {k for k, c in csr_ops if c == csr}
        rep.ok(kinds >= {"csrrw", "csrrs", "csrrc", "csrrwi", "csrrsi", "csrrci"},
               "%s: all six Zicsr forms on CSR 0x%03x" % (NAME_C, csr))
    kinds = {k for k, c in csr_ops if c == CSR_MSTATUS}
    rep.ok(kinds >= {"csrrw", "csrrs", "csrrc", "csrrsi", "csrrci"}, "%s: Zicsr forms on mstatus" % NAME_C)
    rep.ok({"mret", "sret", "ecall", "ebreak"} <= _mnemonics(pc_), "%s: MRET/SRET/ECALL/EBREAK" % NAME_C)
    rep.ok(pc_.trap_causes == (CAUSE_ECALL_S, CAUSE_ECALL_U, CAUSE_BREAKPOINT),
           "%s: trap flow S-ECALL(9) -> U-ECALL(8) -> EBREAK(3)" % NAME_C)
    rep.ok(any(s.priv == PRIV_S for s in pc_.sites), "%s: S-mode handler checks" % NAME_C)

    pd = progs[NAME_D]
    rep.ok({CAUSE_LOAD_ACCESS, CAUSE_STORE_ACCESS, CAUSE_FETCH_ACCESS} <= set(pd.trap_causes),
           "%s: load/store/fetch access faults (5/7/1)" % NAME_D)
    pmp_csrs = set()
    for _, w, word in pd.insns:
        ins = decode(word, w)
        if ins is not None and ins.mn == "csrrw":
            pmp_csrs.add(ins.imm & 0xFFF)
    rep.ok({0x3A0, 0x3A2} | set(range(0x3B0, 0x3C0)) <= pmp_csrs,
           "%s: writes pmpcfg0/pmpcfg2 and pmpaddr0..15" % NAME_D)
    cfg, _ = _pmp_layout()
    modes = {pp.pmpcfg_mode(c) for c in cfg}
    rep.ok(modes == {0, 1, 2, 3} and any(c & pp.PMP_L for c in cfg), "%s: OFF/TOR/NA4/NAPOT + lock" % NAME_D)
    pairs = set(zip(pd.trap_causes, pd.trap_froms))
    rep.ok({(CAUSE_LOAD_ACCESS, PRIV_S), (CAUSE_LOAD_ACCESS, PRIV_U), (CAUSE_STORE_ACCESS, PRIV_U),
            (CAUSE_STORE_ACCESS, PRIV_S), (CAUSE_STORE_ACCESS, PRIV_M), (CAUSE_FETCH_ACCESS, PRIV_U),
            (CAUSE_FETCH_ACCESS, PRIV_S), (CAUSE_FETCH_ACCESS, PRIV_M)} <= pairs,
           "%s: faults from S, U and locked M-mode" % NAME_D)

    pe = progs[NAME_E]
    rep.ok(pe.trap_causes.count(CAUSE_ILLEGAL) >= 2 and pe.trap_causes.count(CAUSE_MISALIGNED_LOAD) >= 2,
           "%s: illegal-instruction and misaligned-load traps" % NAME_E)
    mn_e = _mnemonics(pe)
    rep.ok({"div", "fdiv.d", "fmadd.d", "sd", "fsd"} <= mn_e, "%s: long-latency ops present" % NAME_E)


def _selftest_hygiene(rep: _Report) -> None:
    with open(__file__, "r", encoding="utf-8") as fh:
        text = fh.read()
    lines = text.splitlines()
    rep.ok(lines[:3] == ["#!/usr/bin/env python3",
                         "# SPDX-File" + "CopyrightText: 2026 Huang Rui <vowstar@gmail.com>",
                         "# SPDX-License-" + "Identifier: MIT"], "SPDX header")
    home_marker = "/" + "home" + "/"
    tmp_marker = "/" + "data" + "/" + "tmp"
    rep.ok(home_marker not in text and tmp_marker not in text, "no local machine paths")


def self_test() -> int:
    rep = _Report()
    print("== encoders, decoder, li")
    _selftest_encoders(rep)
    print("== IEEE-754 reference")
    _selftest_fp(rep)
    print("== program generation")
    progs1 = build_torture_programs()
    progs2 = build_torture_programs()
    rep.ok([p.as_tuple() for p in progs1] == [p.as_tuple() for p in progs2], "deterministic generation")
    tuples = generate_torture_programs()
    rep.ok(len(tuples) == 5 and [t[0] for t in tuples] == [NAME_A, NAME_B, NAME_C, NAME_D, NAME_E],
           "generate_torture_programs returns the five programs in order")
    rep.ok(all(isinstance(t[2], dict) and all(isinstance(v, bytes) for v in t[2].values()) for t in tuples),
           "init_mem is dict[int, bytes]")
    for p in progs1:
        print("== %s" % p.name)
        _selftest_program(rep, p)
    print("== coverage")
    _selftest_coverage(rep, {p.name: p for p in progs1})
    _selftest_hygiene(rep)
    print()
    for p in progs1:
        print("  %-40s cause=%-2d retired=%-6d code=%-6dB checks=%-4d traps=%s"
              % (p.name, p.expected_cause, p.min_retired, len(p.code), len(p.sites), list(p.trap_causes)))
    passed = rep.total - len(rep.failed)
    print()
    if rep.failed:
        print("RESULT: FAIL %d/%d checks passed" % (passed, rep.total))
        return 1
    print("RESULT: PASS %d/%d checks passed (100%%)" % (passed, rep.total))
    return 0


if __name__ == "__main__":
    sys.exit(self_test())
