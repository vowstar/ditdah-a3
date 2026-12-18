#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""Deterministic RV64A encoder and self-checking test program generator.

The module provides:

* exact 32-bit encoders for the 22 RV64A instructions (LR.W/D, SC.W/D and
  AMOSWAP/ADD/XOR/AND/OR/MIN/MAX/MINU/MAXU.{W,D}) with aq/rl ordering bits,
  plus the RV64I helpers needed to build test programs;
* four deterministic, self-checking bare-metal test programs;
* an inline RV64IA reference evaluator used by the ``__main__`` self-test.

Program contract (bare memory, no trap handler):

* code is loaded at ``CODE_BASE`` (also the reset PC), data images from
  ``init_mem`` are loaded at their keys; all other memory reads as zero;
* the first trap ends the run;
* every check is ``BEQ actual, expected, +8`` followed by ``EBREAK``, so a
  failing check ends with cause 3 at the exact PC of the failing check;
* a passing program ends with ``ECALL`` (cause 11), except the
  misaligned/fault programs which end with the expected precise exception;
* ``min_retired`` counts instructions that complete without trapping before
  the final trap (the trapping instruction itself is not counted).

LR/SC reservation contract assumed by the expected results:

* LR sets a reservation covering exactly the bytes it accessed;
* every SC (success or failure) clears the reservation;
* an SC succeeds (rd=0) only if a reservation is valid with the same address
  and size, otherwise it fails with rd=1 and does not write memory;
* any architecturally executed store or AMO overlapping the reserved bytes
  clears the reservation; loads, FENCE, ALU ops and branches do not;
* squashed (wrong-path) instructions have no architectural effect.

Each generator returns ``(name, code_bytes, init_mem, expected_cause,
min_retired)``; ``program_specs()`` exposes the richer ``ProgramSpec`` with
expected trap PC/tval, final memory image and register values.
"""

from __future__ import annotations

import contextlib
import hashlib
import sys
from dataclasses import dataclass, field
from typing import Callable, Iterator

MASK64 = (1 << 64) - 1
MASK32 = (1 << 32) - 1

CODE_BASE = 0x0
DATA_BASE = 0x40000
MEM_SIZE = 1 << 20

CAUSE_INSN_MISALIGNED = 0
CAUSE_ILLEGAL = 2
CAUSE_BREAKPOINT = 3
CAUSE_LOAD_MISALIGNED = 4
CAUSE_LOAD_ACCESS = 5
CAUSE_STORE_MISALIGNED = 6
CAUSE_STORE_ACCESS = 7
CAUSE_ECALL_M = 11

INT32_MIN = -(1 << 31)
INT64_MIN = -(1 << 63)


def sext(val: int, bits: int) -> int:
    sign = 1 << (bits - 1)
    return ((val & ((1 << bits) - 1)) ^ sign) - sign


def u64(val: int) -> int:
    return val & MASK64


def s64(val: int) -> int:
    return sext(val, 64)


def sext32(val: int) -> int:
    """Sign-extend the low 32 bits of ``val`` to an unsigned 64-bit value."""
    return u64(sext(val & MASK32, 32))


# ---------------------------------------------------------------------------
# RV64I encoders
# ---------------------------------------------------------------------------
def enc_r(opcode: int, rd: int, f3: int, rs1: int, rs2: int, f7: int) -> int:
    return (((f7 & 0x7F) << 25) | ((rs2 & 0x1F) << 20) | ((rs1 & 0x1F) << 15)
            | ((f3 & 0x7) << 12) | ((rd & 0x1F) << 7) | (opcode & 0x7F))


def enc_i(opcode: int, rd: int, f3: int, rs1: int, imm: int) -> int:
    assert -2048 <= imm < 4096, f"I-immediate out of range: {imm}"
    return (((imm & 0xFFF) << 20) | ((rs1 & 0x1F) << 15) | ((f3 & 0x7) << 12)
            | ((rd & 0x1F) << 7) | (opcode & 0x7F))


def enc_s(opcode: int, f3: int, rs1: int, rs2: int, imm: int) -> int:
    assert -2048 <= imm < 2048, f"S-immediate out of range: {imm}"
    imm12 = imm & 0xFFF
    return ((((imm12 >> 5) & 0x7F) << 25) | ((rs2 & 0x1F) << 20) | ((rs1 & 0x1F) << 15)
            | ((f3 & 0x7) << 12) | ((imm12 & 0x1F) << 7) | (opcode & 0x7F))


def enc_b(f3: int, rs1: int, rs2: int, imm: int) -> int:
    assert -4096 <= imm < 4096 and imm % 2 == 0, f"B-offset out of range: {imm}"
    imm13 = imm & 0x1FFF
    return ((((imm13 >> 12) & 1) << 31) | (((imm13 >> 5) & 0x3F) << 25) | ((rs2 & 0x1F) << 20)
            | ((rs1 & 0x1F) << 15) | ((f3 & 0x7) << 12) | (((imm13 >> 1) & 0xF) << 8)
            | (((imm13 >> 11) & 1) << 7) | 0x63)


def enc_u(opcode: int, rd: int, imm: int) -> int:
    return (imm & 0xFFFFF000) | ((rd & 0x1F) << 7) | (opcode & 0x7F)


def enc_j(rd: int, imm: int) -> int:
    assert -(1 << 20) <= imm < (1 << 20) and imm % 2 == 0, f"J-offset out of range: {imm}"
    imm21 = imm & 0x1FFFFF
    return ((((imm21 >> 20) & 1) << 31) | (((imm21 >> 1) & 0x3FF) << 21) | (((imm21 >> 11) & 1) << 20)
            | (((imm21 >> 12) & 0xFF) << 12) | ((rd & 0x1F) << 7) | 0x6F)


def LUI(rd: int, imm: int) -> int: return enc_u(0x37, rd, imm)
def AUIPC(rd: int, imm: int) -> int: return enc_u(0x17, rd, imm)
def JAL(rd: int, imm: int) -> int: return enc_j(rd, imm)
def JALR(rd: int, rs1: int, imm: int = 0) -> int: return enc_i(0x67, rd, 0, rs1, imm)

def BEQ(rs1: int, rs2: int, imm: int) -> int: return enc_b(0, rs1, rs2, imm)
def BNE(rs1: int, rs2: int, imm: int) -> int: return enc_b(1, rs1, rs2, imm)
def BLT(rs1: int, rs2: int, imm: int) -> int: return enc_b(4, rs1, rs2, imm)
def BGE(rs1: int, rs2: int, imm: int) -> int: return enc_b(5, rs1, rs2, imm)
def BLTU(rs1: int, rs2: int, imm: int) -> int: return enc_b(6, rs1, rs2, imm)
def BGEU(rs1: int, rs2: int, imm: int) -> int: return enc_b(7, rs1, rs2, imm)

def LB(rd: int, rs1: int, imm: int) -> int: return enc_i(0x03, rd, 0, rs1, imm)
def LH(rd: int, rs1: int, imm: int) -> int: return enc_i(0x03, rd, 1, rs1, imm)
def LW(rd: int, rs1: int, imm: int) -> int: return enc_i(0x03, rd, 2, rs1, imm)
def LD(rd: int, rs1: int, imm: int) -> int: return enc_i(0x03, rd, 3, rs1, imm)
def LBU(rd: int, rs1: int, imm: int) -> int: return enc_i(0x03, rd, 4, rs1, imm)
def LHU(rd: int, rs1: int, imm: int) -> int: return enc_i(0x03, rd, 5, rs1, imm)
def LWU(rd: int, rs1: int, imm: int) -> int: return enc_i(0x03, rd, 6, rs1, imm)

def SB(rs1: int, rs2: int, imm: int) -> int: return enc_s(0x23, 0, rs1, rs2, imm)
def SH(rs1: int, rs2: int, imm: int) -> int: return enc_s(0x23, 1, rs1, rs2, imm)
def SW(rs1: int, rs2: int, imm: int) -> int: return enc_s(0x23, 2, rs1, rs2, imm)
def SD(rs1: int, rs2: int, imm: int) -> int: return enc_s(0x23, 3, rs1, rs2, imm)

def ADDI(rd: int, rs1: int, imm: int) -> int: return enc_i(0x13, rd, 0, rs1, imm)
def SLTI(rd: int, rs1: int, imm: int) -> int: return enc_i(0x13, rd, 2, rs1, imm)
def SLTIU(rd: int, rs1: int, imm: int) -> int: return enc_i(0x13, rd, 3, rs1, imm)
def XORI(rd: int, rs1: int, imm: int) -> int: return enc_i(0x13, rd, 4, rs1, imm)
def ORI(rd: int, rs1: int, imm: int) -> int: return enc_i(0x13, rd, 6, rs1, imm)
def ANDI(rd: int, rs1: int, imm: int) -> int: return enc_i(0x13, rd, 7, rs1, imm)
def SLLI(rd: int, rs1: int, sh: int) -> int: return enc_i(0x13, rd, 1, rs1, sh & 0x3F)
def SRLI(rd: int, rs1: int, sh: int) -> int: return enc_i(0x13, rd, 5, rs1, sh & 0x3F)
def SRAI(rd: int, rs1: int, sh: int) -> int: return enc_i(0x13, rd, 5, rs1, 0x400 | (sh & 0x3F))

def ADDIW(rd: int, rs1: int, imm: int) -> int: return enc_i(0x1B, rd, 0, rs1, imm)
def SLLIW(rd: int, rs1: int, sh: int) -> int: return enc_i(0x1B, rd, 1, rs1, sh & 0x1F)
def SRLIW(rd: int, rs1: int, sh: int) -> int: return enc_i(0x1B, rd, 5, rs1, sh & 0x1F)
def SRAIW(rd: int, rs1: int, sh: int) -> int: return enc_i(0x1B, rd, 5, rs1, 0x400 | (sh & 0x1F))

def ADD(rd: int, rs1: int, rs2: int) -> int: return enc_r(0x33, rd, 0, rs1, rs2, 0x00)
def SUB(rd: int, rs1: int, rs2: int) -> int: return enc_r(0x33, rd, 0, rs1, rs2, 0x20)
def SLL(rd: int, rs1: int, rs2: int) -> int: return enc_r(0x33, rd, 1, rs1, rs2, 0x00)
def SLT(rd: int, rs1: int, rs2: int) -> int: return enc_r(0x33, rd, 2, rs1, rs2, 0x00)
def SLTU(rd: int, rs1: int, rs2: int) -> int: return enc_r(0x33, rd, 3, rs1, rs2, 0x00)
def XOR(rd: int, rs1: int, rs2: int) -> int: return enc_r(0x33, rd, 4, rs1, rs2, 0x00)
def SRL(rd: int, rs1: int, rs2: int) -> int: return enc_r(0x33, rd, 5, rs1, rs2, 0x00)
def SRA(rd: int, rs1: int, rs2: int) -> int: return enc_r(0x33, rd, 5, rs1, rs2, 0x20)
def OR(rd: int, rs1: int, rs2: int) -> int: return enc_r(0x33, rd, 6, rs1, rs2, 0x00)
def AND(rd: int, rs1: int, rs2: int) -> int: return enc_r(0x33, rd, 7, rs1, rs2, 0x00)

def ADDW(rd: int, rs1: int, rs2: int) -> int: return enc_r(0x3B, rd, 0, rs1, rs2, 0x00)
def SUBW(rd: int, rs1: int, rs2: int) -> int: return enc_r(0x3B, rd, 0, rs1, rs2, 0x20)
def SLLW(rd: int, rs1: int, rs2: int) -> int: return enc_r(0x3B, rd, 1, rs1, rs2, 0x00)
def SRLW(rd: int, rs1: int, rs2: int) -> int: return enc_r(0x3B, rd, 5, rs1, rs2, 0x00)
def SRAW(rd: int, rs1: int, rs2: int) -> int: return enc_r(0x3B, rd, 5, rs1, rs2, 0x20)

# FENCE predecessor/successor set bits.
FENCE_I, FENCE_O, FENCE_R, FENCE_W = 0x8, 0x4, 0x2, 0x1
FENCE_RW = FENCE_R | FENCE_W
FENCE_IORW = FENCE_I | FENCE_O | FENCE_R | FENCE_W


def FENCE(pred: int = FENCE_IORW, succ: int = FENCE_IORW, fm: int = 0) -> int:
    return ((fm & 0xF) << 28) | ((pred & 0xF) << 24) | ((succ & 0xF) << 20) | 0x0F


def FENCE_TSO() -> int: return FENCE(FENCE_RW, FENCE_RW, fm=0b1000)
def ECALL() -> int: return 0x00000073
def EBREAK() -> int: return 0x00100073
def NOP() -> int: return ADDI(0, 0, 0)


# ---------------------------------------------------------------------------
# RV64A encoders
#
#   31..27  26  25  24..20  19..15  14..12  11..7  6..0
#   funct5  aq  rl   rs2     rs1    funct3   rd    0101111
#
# Operand order of the helpers is (rd, rs1, rs2, aq, rl), where rs1 holds the
# address, i.e. AMOADD_W(rd, rs1, rs2) == "amoadd.w rd, rs2, (rs1)".
# ---------------------------------------------------------------------------
OPC_AMO = 0x2F
F3_W = 0b010
F3_D = 0b011

F5_LR = 0b00010
F5_SC = 0b00011
AMO_FUNCT5 = {
    "SWAP": 0b00001,
    "ADD": 0b00000,
    "XOR": 0b00100,
    "AND": 0b01100,
    "OR": 0b01000,
    "MIN": 0b10000,
    "MAX": 0b10100,
    "MINU": 0b11000,
    "MAXU": 0b11100,
}
AMO_OPS = tuple(AMO_FUNCT5)


def enc_amo(funct5: int, f3: int, rd: int, rs1: int, rs2: int, aq: int = 0, rl: int = 0) -> int:
    return (((funct5 & 0x1F) << 27) | ((aq & 1) << 26) | ((rl & 1) << 25) | ((rs2 & 0x1F) << 20)
            | ((rs1 & 0x1F) << 15) | ((f3 & 0x7) << 12) | ((rd & 0x1F) << 7) | OPC_AMO)


def LR_W(rd: int, rs1: int, aq: int = 0, rl: int = 0) -> int: return enc_amo(F5_LR, F3_W, rd, rs1, 0, aq, rl)
def LR_D(rd: int, rs1: int, aq: int = 0, rl: int = 0) -> int: return enc_amo(F5_LR, F3_D, rd, rs1, 0, aq, rl)
def SC_W(rd: int, rs1: int, rs2: int, aq: int = 0, rl: int = 0) -> int: return enc_amo(F5_SC, F3_W, rd, rs1, rs2, aq, rl)
def SC_D(rd: int, rs1: int, rs2: int, aq: int = 0, rl: int = 0) -> int: return enc_amo(F5_SC, F3_D, rd, rs1, rs2, aq, rl)

def AMOSWAP_W(rd: int, rs1: int, rs2: int, aq: int = 0, rl: int = 0) -> int: return enc_amo(0b00001, F3_W, rd, rs1, rs2, aq, rl)
def AMOSWAP_D(rd: int, rs1: int, rs2: int, aq: int = 0, rl: int = 0) -> int: return enc_amo(0b00001, F3_D, rd, rs1, rs2, aq, rl)
def AMOADD_W(rd: int, rs1: int, rs2: int, aq: int = 0, rl: int = 0) -> int: return enc_amo(0b00000, F3_W, rd, rs1, rs2, aq, rl)
def AMOADD_D(rd: int, rs1: int, rs2: int, aq: int = 0, rl: int = 0) -> int: return enc_amo(0b00000, F3_D, rd, rs1, rs2, aq, rl)
def AMOXOR_W(rd: int, rs1: int, rs2: int, aq: int = 0, rl: int = 0) -> int: return enc_amo(0b00100, F3_W, rd, rs1, rs2, aq, rl)
def AMOXOR_D(rd: int, rs1: int, rs2: int, aq: int = 0, rl: int = 0) -> int: return enc_amo(0b00100, F3_D, rd, rs1, rs2, aq, rl)
def AMOAND_W(rd: int, rs1: int, rs2: int, aq: int = 0, rl: int = 0) -> int: return enc_amo(0b01100, F3_W, rd, rs1, rs2, aq, rl)
def AMOAND_D(rd: int, rs1: int, rs2: int, aq: int = 0, rl: int = 0) -> int: return enc_amo(0b01100, F3_D, rd, rs1, rs2, aq, rl)
def AMOOR_W(rd: int, rs1: int, rs2: int, aq: int = 0, rl: int = 0) -> int: return enc_amo(0b01000, F3_W, rd, rs1, rs2, aq, rl)
def AMOOR_D(rd: int, rs1: int, rs2: int, aq: int = 0, rl: int = 0) -> int: return enc_amo(0b01000, F3_D, rd, rs1, rs2, aq, rl)
def AMOMIN_W(rd: int, rs1: int, rs2: int, aq: int = 0, rl: int = 0) -> int: return enc_amo(0b10000, F3_W, rd, rs1, rs2, aq, rl)
def AMOMIN_D(rd: int, rs1: int, rs2: int, aq: int = 0, rl: int = 0) -> int: return enc_amo(0b10000, F3_D, rd, rs1, rs2, aq, rl)
def AMOMAX_W(rd: int, rs1: int, rs2: int, aq: int = 0, rl: int = 0) -> int: return enc_amo(0b10100, F3_W, rd, rs1, rs2, aq, rl)
def AMOMAX_D(rd: int, rs1: int, rs2: int, aq: int = 0, rl: int = 0) -> int: return enc_amo(0b10100, F3_D, rd, rs1, rs2, aq, rl)
def AMOMINU_W(rd: int, rs1: int, rs2: int, aq: int = 0, rl: int = 0) -> int: return enc_amo(0b11000, F3_W, rd, rs1, rs2, aq, rl)
def AMOMINU_D(rd: int, rs1: int, rs2: int, aq: int = 0, rl: int = 0) -> int: return enc_amo(0b11000, F3_D, rd, rs1, rs2, aq, rl)
def AMOMAXU_W(rd: int, rs1: int, rs2: int, aq: int = 0, rl: int = 0) -> int: return enc_amo(0b11100, F3_W, rd, rs1, rs2, aq, rl)
def AMOMAXU_D(rd: int, rs1: int, rs2: int, aq: int = 0, rl: int = 0) -> int: return enc_amo(0b11100, F3_D, rd, rs1, rs2, aq, rl)


# Uniform (rd, rs1, rs2, aq, rl) view of all 22 RV64A encoders.  LR ignores
# rs2 (the field is fixed to zero by the ISA).
RV64A_ENCODERS: dict[str, Callable[..., int]] = {
    "LR.W": lambda rd, rs1, rs2=0, aq=0, rl=0: LR_W(rd, rs1, aq, rl),
    "LR.D": lambda rd, rs1, rs2=0, aq=0, rl=0: LR_D(rd, rs1, aq, rl),
    "SC.W": SC_W,
    "SC.D": SC_D,
    "AMOSWAP.W": AMOSWAP_W, "AMOSWAP.D": AMOSWAP_D,
    "AMOADD.W": AMOADD_W, "AMOADD.D": AMOADD_D,
    "AMOXOR.W": AMOXOR_W, "AMOXOR.D": AMOXOR_D,
    "AMOAND.W": AMOAND_W, "AMOAND.D": AMOAND_D,
    "AMOOR.W": AMOOR_W, "AMOOR.D": AMOOR_D,
    "AMOMIN.W": AMOMIN_W, "AMOMIN.D": AMOMIN_D,
    "AMOMAX.W": AMOMAX_W, "AMOMAX.D": AMOMAX_D,
    "AMOMINU.W": AMOMINU_W, "AMOMINU.D": AMOMINU_D,
    "AMOMAXU.W": AMOMAXU_W, "AMOMAXU.D": AMOMAXU_D,
}


def amo_encoder(op: str, width: str) -> Callable[..., int]:
    return RV64A_ENCODERS[f"AMO{op}.{width}"]


def amo_alu(op: str, nbytes: int, old: int, src: int) -> int:
    """Value an AMO writes back to memory (``nbytes`` wide, zero-extended)."""
    bits = nbytes * 8
    mask = (1 << bits) - 1
    a, b = old & mask, src & mask
    sa, sb = sext(a, bits), sext(b, bits)
    result = {
        "SWAP": b,
        "ADD": a + b,
        "XOR": a ^ b,
        "AND": a & b,
        "OR": a | b,
        "MIN": min(sa, sb),
        "MAX": max(sa, sb),
        "MINU": min(a, b),
        "MAXU": max(a, b),
    }[op]
    return result & mask


# ---------------------------------------------------------------------------
# Tiny assembler with labels, self-check helpers and retire-path accounting
# ---------------------------------------------------------------------------
T_EXP = 5   # holds the expected value of a check
T_LD = 6    # scratch for loaded values
T_LD2 = 7   # second scratch


class Asm:
    def __init__(self, name: str, base: int = CODE_BASE) -> None:
        self.name = name
        self.base = base
        self.words: list[int] = []
        self.labels: dict[str, int] = {}
        self.fixups: list[tuple[int, Callable[[int, int, int], int], int, int, str]] = []
        self.path = 0                       # instructions retired on the passing path
        self.checks: dict[int, str] = {}    # EBREAK pc -> check description
        self.trap_pc: int | None = None
        self._on_path = True

    @property
    def pc(self) -> int:
        return self.base + 4 * len(self.words)

    def emit(self, insn: int) -> None:
        self.words.append(insn & MASK32)
        if self._on_path:
            self.path += 1

    @contextlib.contextmanager
    def off_path(self) -> Iterator[None]:
        saved, self._on_path = self._on_path, False
        try:
            yield
        finally:
            self._on_path = saved

    def label(self, name: str) -> None:
        assert name not in self.labels, f"duplicate label {name}"
        self.labels[name] = self.pc

    def branch(self, fn: Callable[[int, int, int], int], rs1: int, rs2: int, label: str) -> None:
        self.fixups.append((len(self.words), fn, rs1, rs2, label))
        self.emit(NOP())

    def li(self, rd: int, value: int) -> None:
        """Deterministic load-immediate of any 64-bit value."""
        v = s64(u64(value))
        if -2048 <= v < 2048:
            self.emit(ADDI(rd, 0, v))
            return
        if -(1 << 31) <= v < (1 << 31):
            hi = (v + 0x800) >> 12
            lo = v - (hi << 12)
            self.emit(LUI(rd, (hi << 12) & 0xFFFFF000))
            if lo:
                self.emit(ADDIW(rd, rd, lo))
            return
        lo = sext(v & 0xFFF, 12)
        hi = (v - lo) >> 12
        shift = 12
        while (hi & 1) == 0:
            hi >>= 1
            shift += 1
        self.li(rd, hi)
        self.emit(SLLI(rd, rd, shift))
        if lo:
            self.emit(ADDI(rd, rd, lo))

    def check(self, reg: int, expected: int, desc: str) -> None:
        """Fall into EBREAK unless x[reg] == expected (64-bit compare)."""
        assert reg != T_EXP
        self.li(T_EXP, expected)
        self.emit(BEQ(reg, T_EXP, 8))
        self.fail_here(desc)

    def fail_here(self, desc: str) -> None:
        self.checks[self.pc] = f"{self.name}: {desc}"
        with self.off_path():
            self.emit(EBREAK())

    def check_mem(self, base_reg: int, off: int, expected64: int, desc: str) -> None:
        self.emit(LD(T_LD, base_reg, off))
        self.check(T_LD, u64(expected64), desc)

    def final_trap(self, insn: int) -> None:
        """Emit the instruction that is expected to end the program by trapping."""
        self.trap_pc = self.pc
        with self.off_path():
            self.emit(insn)

    def finish(self) -> bytes:
        for idx, fn, rs1, rs2, label in self.fixups:
            off = self.labels[label] - (self.base + 4 * idx)
            self.words[idx] = fn(rs1, rs2, off)
        return b"".join(w.to_bytes(4, "little") for w in self.words)


class Shadow:
    """Expected-memory tracker for one contiguous data region."""

    def __init__(self, base: int, size: int) -> None:
        self.base = base
        self.initial = bytearray(size)
        self.cur = bytearray(size)

    def _off(self, addr: int, n: int) -> int:
        off = addr - self.base
        assert 0 <= off and off + n <= len(self.cur), f"shadow access out of range: {addr:#x}"
        return off

    def init(self, addr: int, n: int, val: int) -> None:
        off = self._off(addr, n)
        data = (val & ((1 << (8 * n)) - 1)).to_bytes(n, "little")
        self.initial[off:off + n] = data
        self.cur[off:off + n] = data

    def fill_pattern(self, seed: int) -> None:
        for off in range(0, len(self.cur) - 7, 8):
            val = ((off + seed) * 0x9E3779B97F4A7C15 ^ 0xD1B54A32D192ED03) & MASK64
            self.init(self.base + off, 8, val)

    def store(self, addr: int, n: int, val: int) -> None:
        off = self._off(addr, n)
        self.cur[off:off + n] = (val & ((1 << (8 * n)) - 1)).to_bytes(n, "little")

    def load(self, addr: int, n: int, signed: bool = False) -> int:
        off = self._off(addr, n)
        val = int.from_bytes(self.cur[off:off + n], "little")
        return u64(sext(val, 8 * n)) if signed else val

    def amo(self, op: str, addr: int, n: int, src: int) -> int:
        """Apply an AMO; return the architectural rd value (sign-extended old)."""
        old = self.load(addr, n)
        self.store(addr, n, amo_alu(op, n, old, src))
        return u64(sext(old, 8 * n))


@dataclass
class ProgramSpec:
    name: str
    code: bytes
    init_mem: dict[int, bytes]
    expected_cause: int
    min_retired: int
    expected_epc: int
    expected_tval: int
    expected_mem: dict[int, bytes]
    expected_regs: dict[int, int] = field(default_factory=dict)
    checks: dict[int, str] = field(default_factory=dict)

    def as_tuple(self) -> tuple[str, bytes, dict[int, bytes], int, int]:
        return (self.name, self.code, dict(self.init_mem), self.expected_cause, self.min_retired)


def _make_spec(asm: Asm, sh: Shadow, cause: int, tval: int,
               regs: dict[int, int] | None = None) -> ProgramSpec:
    code = asm.finish()
    assert asm.trap_pc is not None
    assert CODE_BASE + len(code) <= DATA_BASE, f"{asm.name}: code overlaps data"
    return ProgramSpec(
        name=asm.name,
        code=code,
        init_mem={sh.base: bytes(sh.initial)},
        expected_cause=cause,
        min_retired=asm.path,
        expected_epc=asm.trap_pc,
        expected_tval=tval,
        expected_mem={sh.base: bytes(sh.cur)},
        expected_regs=dict(regs or {}),
        checks=dict(asm.checks),
    )


# ---------------------------------------------------------------------------
# a) every AMO op x {W, D} x corner-value pairs, old value and new memory
# ---------------------------------------------------------------------------
CORNER_VALUES = (
    ("INT32_MIN", INT32_MIN),
    ("INT64_MIN", INT64_MIN),
    ("-1", -1),
    ("0", 0),
    ("0x7fffffff", 0x7FFFFFFF),
)


def gen_rv64a_amo_all_ops_spec() -> ProgramSpec:
    a = Asm("rv64a_amo_all_ops")
    cases = [(w, op, mn, mv, sn, sv)
             for w in ("W", "D") for op in AMO_OPS
             for mn, mv in CORNER_VALUES for sn, sv in CORNER_VALUES]
    n_extra = 5
    sh = Shadow(DATA_BASE, 8 * (len(cases) + n_extra))

    for idx, (width, op, mname, mval, sname, sval) in enumerate(cases):
        slot = DATA_BASE + 8 * idx
        aq, rl = (idx >> 1) & 1, idx & 1
        if width == "W":
            # The AMO word alternates between the low and high half of an
            # 8-byte slot; the other half holds a guard that must survive.
            woff = 4 * ((idx >> 2) & 1)
            sh.init(slot + (4 - woff), 4, 0xA5C30000 | idx)
            sh.init(slot + woff, 4, mval)
            if (idx >> 3) & 1:
                rs2 = (sval & MASK32) | ((0x3C5A0000 | idx) << 32)   # junk upper half
            else:
                rs2 = sext32(sval)
            nbytes = 4
        else:
            woff = 0
            sh.init(slot, 8, mval)
            rs2 = u64(sval)
            nbytes = 8
        rd_exp = sh.amo(op, slot + woff, nbytes, rs2)
        desc = f"AMO{op}.{width} aq={aq} rl={rl} mem={mname} rs2={sname}"
        a.li(13, slot + woff)
        a.li(12, rs2)
        a.emit(amo_encoder(op, width)(14, 13, 12, aq, rl))
        a.check(14, rd_exp, desc + ": old value in rd")
        a.check_mem(13, -woff, sh.load(slot, 8), desc + ": new value in memory")
        if idx % 5 == 0:
            a.check(12, rs2, desc + ": rs2 preserved")

    idx = len(cases)

    # rd = x0: memory still updated.
    slot = DATA_BASE + 8 * idx
    sh.init(slot, 8, 0x1122334455667788)
    a.li(13, slot)
    a.li(12, 0x0101010101010101)
    a.emit(AMOADD_D(0, 13, 12, aq=1, rl=1))
    sh.amo("ADD", slot, 8, 0x0101010101010101)
    a.check_mem(13, 0, sh.load(slot, 8), "AMOADD.D rd=x0: memory updated")
    a.check(0, 0, "AMOADD.D rd=x0: x0 stays zero")
    idx += 1

    # rd == rs2 (D).
    slot = DATA_BASE + 8 * idx
    sh.init(slot, 8, 0x8000000000000001)
    a.li(13, slot)
    a.li(12, 0x7FFFFFFFFFFFFFFE)
    a.emit(AMOSWAP_D(12, 13, 12))
    rd_exp = sh.amo("SWAP", slot, 8, 0x7FFFFFFFFFFFFFFE)
    a.check(12, rd_exp, "AMOSWAP.D rd==rs2: rd gets old value")
    a.check_mem(13, 0, 0x7FFFFFFFFFFFFFFE, "AMOSWAP.D rd==rs2: memory gets original rs2")
    idx += 1

    # rd == rs1 (W): address register overwritten by the old value.
    slot = DATA_BASE + 8 * idx
    sh.init(slot, 4, 0x80000001)
    sh.init(slot + 4, 4, 0x13572468)
    a.li(13, slot)
    a.li(12, 0xFFFFFFFF)
    a.emit(AMOADD_W(13, 13, 12, aq=1))
    rd_exp = sh.amo("ADD", slot, 4, 0xFFFFFFFF)
    a.check(13, rd_exp, "AMOADD.W rd==rs1: rd gets sign-extended old value")
    a.li(11, slot)
    a.check_mem(11, 0, sh.load(slot, 8), "AMOADD.W rd==rs1: memory new value")
    idx += 1

    # rd == rs2 (W) with junk in the upper half of rs2.
    slot = DATA_BASE + 8 * idx
    sh.init(slot, 4, 0x24681357)
    sh.init(slot + 4, 4, 0x7FFFFFFF)
    a.li(13, slot + 4)
    src = 0x5555555580000000
    a.li(12, src)
    a.emit(AMOMAXU_W(12, 13, 12, aq=1, rl=1))
    rd_exp = sh.amo("MAXU", slot + 4, 4, src)
    a.check(12, rd_exp, "AMOMAXU.W rd==rs2: rd gets old value")
    a.check_mem(13, -4, sh.load(slot, 8), "AMOMAXU.W rd==rs2: memory new value")
    idx += 1

    # rd == rs1 == rs2 (D): operand is the address itself.
    slot = DATA_BASE + 8 * idx
    sh.init(slot, 8, u64(-5))
    a.li(13, slot)
    a.emit(AMOMIN_D(13, 13, 13, rl=1))
    rd_exp = sh.amo("MIN", slot, 8, slot)
    a.check(13, rd_exp, "AMOMIN.D rd==rs1==rs2: rd gets old value")
    a.li(11, slot)
    a.check_mem(11, 0, sh.load(slot, 8), "AMOMIN.D rd==rs1==rs2: memory keeps the minimum")
    idx += 1
    assert idx == len(cases) + n_extra

    a.final_trap(ECALL())
    return _make_spec(a, sh, CAUSE_ECALL_M, 0)


# ---------------------------------------------------------------------------
# b) LR/SC pairing rules
# ---------------------------------------------------------------------------
def gen_rv64a_lr_sc_pairs_spec() -> ProgramSpec:
    a = Asm("rv64a_lr_sc_pairs")
    base = DATA_BASE
    sh = Shadow(base, 0x1000)
    sh.fill_pattern(0x51)

    def slot(k: int) -> int:
        return base + 16 * k

    # SC with no LR ever executed: fails, memory unchanged.
    a.li(13, slot(0))
    a.li(12, 0x1111222233334444)
    a.emit(SC_D(15, 13, 12))
    a.check(15, 1, "SC.D without prior LR: rd=1")
    a.check_mem(13, 0, sh.load(slot(0), 8), "SC.D without prior LR: memory unchanged")
    a.li(13, slot(1))
    a.emit(SC_W(15, 13, 12, rl=1))
    a.check(15, 1, "SC.W.rl without prior LR: rd=1")
    a.check_mem(13, 0, sh.load(slot(1), 8), "SC.W.rl without prior LR: memory unchanged")

    # LR.W -> SC.W succeeds (upper word of the slot, sign-extending LR).
    sh.init(slot(2) + 4, 4, 0x80000123)
    a.li(13, slot(2) + 4)
    a.li(12, 0x0F0F12347654ABCD)
    a.emit(LR_W(14, 13))
    a.emit(SC_W(15, 13, 12))
    lr_val = sh.load(slot(2) + 4, 4, signed=True)
    sh.store(slot(2) + 4, 4, 0x7654ABCD)
    a.check(14, lr_val, "LR.W: sign-extended loaded value")
    a.check(15, 0, "LR.W->SC.W: SC succeeds rd=0")
    a.check_mem(13, -4, sh.load(slot(2), 8), "LR.W->SC.W: word stored, neighbour intact")

    # LR.D -> SC.D succeeds.
    v_d = 0xFEDCBA9876543210
    a.li(13, slot(3))
    a.li(12, v_d)
    a.emit(LR_D(14, 13))
    a.emit(SC_D(15, 13, 12))
    lr_val = sh.load(slot(3), 8)
    sh.store(slot(3), 8, v_d)
    a.check(14, lr_val, "LR.D: loaded value")
    a.check(15, 0, "LR.D->SC.D: SC succeeds rd=0")
    a.check_mem(13, 0, v_d, "LR.D->SC.D: doubleword stored")

    # SC again: reservation was consumed by the previous SC.
    a.li(16, 0x0BADC0DE0BADC0DE)
    a.emit(SC_D(15, 13, 16))
    a.check(15, 1, "SC.D after consumed reservation: rd=1")
    a.check_mem(13, 0, v_d, "SC.D after consumed reservation: memory unchanged")

    # LR -> intervening store to the reserved bytes -> SC fails.
    s_val = 0x3141592653589793
    c_val = 0x2718281828459045
    a.li(16, s_val)
    a.li(12, c_val)
    a.li(13, slot(4))
    lr_val = sh.load(slot(4), 8)
    a.emit(LR_D(14, 13))
    a.emit(SD(13, 16, 0))
    a.emit(SC_D(15, 13, 12))
    sh.store(slot(4), 8, s_val)
    a.check(14, lr_val, "LR.D->SD->SC.D: LR value")
    a.check(15, 1, "LR.D->SD->SC.D: SC fails rd=1")
    a.check_mem(13, 0, s_val, "LR.D->SD->SC.D: memory holds the intervening store")

    a.li(13, slot(5))
    lr_val = sh.load(slot(5), 4, signed=True)
    a.emit(LR_W(14, 13, aq=1))
    a.emit(SW(13, 16, 0))
    a.emit(SC_W(15, 13, 12, rl=1))
    sh.store(slot(5), 4, s_val)
    a.check(14, lr_val, "LR.W.aq->SW->SC.W.rl: LR value")
    a.check(15, 1, "LR.W.aq->SW->SC.W.rl: SC fails rd=1")
    a.check_mem(13, 0, sh.load(slot(5), 8), "LR.W.aq->SW->SC.W.rl: memory holds the store")

    a.li(13, slot(6))
    a.emit(LR_W(14, 13))
    a.emit(SB(13, 16, 1))
    a.emit(SC_W(15, 13, 12))
    sh.store(slot(6) + 1, 1, s_val)
    a.check(15, 1, "LR.W->SB(inside word)->SC.W: SC fails rd=1")
    a.check_mem(13, 0, sh.load(slot(6), 8), "LR.W->SB->SC.W: memory holds the byte store")

    a.li(13, slot(7))
    a.emit(LR_D(14, 13))
    a.emit(AMOADD_D(0, 13, 16))
    a.emit(SC_D(15, 13, 12))
    sh.amo("ADD", slot(7), 8, s_val)
    a.check(15, 1, "LR.D->AMOADD.D->SC.D: SC fails rd=1")
    a.check_mem(13, 0, sh.load(slot(7), 8), "LR.D->AMOADD.D->SC.D: memory holds AMO result")

    # LR -> SC -> second SC: second fails.
    a.li(13, slot(8))
    a.emit(LR_D(14, 13))
    a.emit(SC_D(15, 13, 12))
    a.emit(SC_D(21, 13, 16))
    sh.store(slot(8), 8, c_val)
    a.check(15, 0, "LR.D->SC.D->SC.D: first SC succeeds")
    a.check(21, 1, "LR.D->SC.D->SC.D: second SC fails rd=1")
    a.check_mem(13, 0, c_val, "LR.D->SC.D->SC.D: memory holds first SC value")

    a.li(13, slot(9))
    a.emit(LR_W(14, 13, aq=1, rl=1))
    a.emit(SC_W(15, 13, 12, aq=1, rl=1))
    a.emit(SC_W(21, 13, 16, aq=1, rl=1))
    sh.store(slot(9), 4, c_val)
    a.check(15, 0, "LR.W.aqrl->SC.W.aqrl->SC.W: first SC succeeds")
    a.check(21, 1, "LR.W.aqrl->SC.W.aqrl->SC.W: second SC fails rd=1")
    a.check_mem(13, 0, sh.load(slot(9), 8), "LR.W->SC.W->SC.W: memory holds first SC value")

    # LR -> FENCE -> SC succeeds.
    a.li(13, slot(10))
    a.emit(LR_W(14, 13))
    a.emit(FENCE(FENCE_RW, FENCE_RW))
    a.emit(SC_W(15, 13, 12))
    sh.store(slot(10), 4, c_val)
    a.check(15, 0, "LR.W->FENCE rw,rw->SC.W: SC succeeds")
    a.check_mem(13, 0, sh.load(slot(10), 8), "LR.W->FENCE->SC.W: memory updated")

    a.li(13, slot(11))
    a.emit(LR_D(14, 13, aq=1))
    a.emit(FENCE_TSO())
    a.emit(SC_D(15, 13, 12, rl=1))
    sh.store(slot(11), 8, c_val)
    a.check(15, 0, "LR.D.aq->FENCE.TSO->SC.D.rl: SC succeeds")
    a.check_mem(13, 0, c_val, "LR.D.aq->FENCE.TSO->SC.D.rl: memory updated")

    a.li(13, slot(12))
    a.emit(LR_D(14, 13, aq=1, rl=1))
    a.emit(FENCE())
    a.emit(FENCE(FENCE_W, FENCE_R))
    a.emit(SC_D(15, 13, 16, aq=1, rl=1))
    sh.store(slot(12), 8, s_val)
    a.check(15, 0, "LR.D.aqrl->FENCE iorw->FENCE w,r->SC.D.aqrl: SC succeeds")
    a.check_mem(13, 0, s_val, "LR.D.aqrl->FENCE->SC.D.aqrl: memory updated")

    # SC to an address outside the reservation fails and consumes it.
    far = slot(13) + 0x800
    a.li(13, slot(13))
    a.li(22, far)
    a.emit(LR_D(14, 13))
    a.emit(SC_D(15, 22, 12))
    a.emit(SC_D(21, 13, 12))
    a.check(15, 1, "LR.D(A)->SC.D(A+0x800): SC fails rd=1")
    a.check(21, 1, "LR.D(A)->SC.D(far)->SC.D(A): SC fails rd=1")
    a.check_mem(22, 0, sh.load(far, 8), "SC.D to far address: memory unchanged")
    a.check_mem(13, 0, sh.load(slot(13), 8), "SC.D after far SC: memory unchanged")

    # SC with rd == rs2.
    v_alias = 0x0123456789ABCDEF
    a.li(13, slot(14))
    a.li(12, v_alias)
    a.emit(LR_D(14, 13))
    a.emit(SC_D(12, 13, 12))
    sh.store(slot(14), 8, v_alias)
    a.check(12, 0, "SC.D rd==rs2: rd=0 after success")
    a.check_mem(13, 0, v_alias, "SC.D rd==rs2: memory gets original rs2")

    # LR with rd == rs1, SC through a copy of the address.
    a.li(13, slot(15))
    a.li(12, c_val)
    a.emit(ADDI(11, 13, 0))
    lr_val = sh.load(slot(15), 8)
    a.emit(LR_D(13, 13))
    a.emit(SC_D(15, 11, 12))
    sh.store(slot(15), 8, c_val)
    a.check(13, lr_val, "LR.D rd==rs1: loaded value")
    a.check(15, 0, "LR.D rd==rs1 -> SC.D: SC succeeds")
    a.check_mem(11, 0, c_val, "LR.D rd==rs1 -> SC.D: memory updated")

    a.final_trap(ECALL())
    return _make_spec(a, sh, CAUSE_ECALL_M, 0)


# ---------------------------------------------------------------------------
# c) AMO / LR / SC interleaved with speculative-friendly loads and stores
# ---------------------------------------------------------------------------
def gen_rv64a_amo_with_speculative_lsu_spec() -> ProgramSpec:
    a = Asm("rv64a_amo_with_speculative_lsu")
    base = DATA_BASE
    A, B, C = base, base + 0x100, base + 0x200
    sh = Shadow(base, 0x300)
    sh.fill_pattern(0xC3)
    sh.init(A + 56, 8, B + 8)          # pointer slot
    sh.init(C + 8, 8, 100)             # loop counter
    sh.init(C + 16, 8, 1)              # branch flag
    a.li(10, base)
    a.li(11, A)
    a.li(17, B)
    a.li(18, C)

    # 1. store -> AMO same address -> younger load.
    v1, inc = 0x0123456789ABCDEF, 0x1111111111111111
    a.li(12, v1)
    a.li(16, inc)
    a.emit(SD(11, 12, 0))
    a.emit(AMOADD_D(14, 11, 16))
    a.emit(LD(T_LD, 11, 0))
    sh.store(A, 8, v1)
    rd_exp = sh.amo("ADD", A, 8, inc)
    a.check(14, rd_exp, "SD->AMOADD.D: AMO observes the older store")
    a.check(T_LD, sh.load(A, 8), "AMOADD.D->LD: younger load observes the AMO")

    # 2. partially overlapping SD/SB/SH, then AMOXOR.W.aq on the upper word.
    w = 0xF0E0D0C0B0A09080
    a.li(12, w)
    a.emit(SD(11, 12, 8))
    sh.store(A + 8, 8, w)
    a.li(16, 0x5A)
    a.emit(SB(11, 16, 13))
    sh.store(A + 13, 1, 0x5A)
    a.li(16, 0x7733)
    a.emit(SH(11, 16, 14))
    sh.store(A + 14, 2, 0x7733)
    a.li(19, 0xFFFF)
    a.emit(ADDI(20, 11, 12))
    a.emit(AMOXOR_W(14, 20, 19, aq=1))
    a.emit(LD(T_LD, 11, 8))
    a.emit(LWU(T_LD2, 11, 12))
    rd_exp = sh.amo("XOR", A + 12, 4, 0xFFFF)
    a.check(14, rd_exp, "SD/SB/SH->AMOXOR.W.aq: AMO merges partial older stores")
    a.check(T_LD, sh.load(A + 8, 8), "AMOXOR.W.aq->LD: doubleword after AMO")
    a.check(T_LD2, sh.load(A + 12, 4), "AMOXOR.W.aq->LWU: word after AMO")

    # 3. AMOSWAP.W.aqrl then younger sub-word loads of the new value.
    a.li(12, 0x13579BDF)
    a.emit(SW(11, 12, 16))
    sh.store(A + 16, 4, 0x13579BDF)
    a.emit(ADDI(20, 11, 16))
    a.li(16, 0x8642FDB9)
    a.emit(AMOSWAP_W(14, 20, 16, aq=1, rl=1))
    a.emit(LB(21, 11, 19))
    a.emit(LHU(22, 11, 18))
    a.emit(LW(23, 11, 16))
    a.emit(LWU(24, 11, 16))
    a.emit(LBU(25, 11, 17))
    a.emit(LH(26, 11, 16))
    rd_exp = sh.amo("SWAP", A + 16, 4, 0x8642FDB9)
    a.check(14, rd_exp, "SW->AMOSWAP.W.aqrl: old value")
    a.check(21, sh.load(A + 19, 1, signed=True), "AMOSWAP.W->LB byte 3")
    a.check(22, sh.load(A + 18, 2), "AMOSWAP.W->LHU half 1")
    a.check(23, sh.load(A + 16, 4, signed=True), "AMOSWAP.W->LW")
    a.check(24, sh.load(A + 16, 4), "AMOSWAP.W->LWU")
    a.check(25, sh.load(A + 17, 1), "AMOSWAP.W->LBU byte 1")
    a.check(26, sh.load(A + 16, 2, signed=True), "AMOSWAP.W->LH half 0")

    # 4. older load / AMO.rl / younger store, all to the same doubleword.
    a.emit(ADDI(20, 11, 24))
    init24 = sh.load(A + 24, 8)
    a.emit(LD(21, 11, 24))
    a.li(16, 7)
    a.emit(AMOADD_D(14, 20, 16, rl=1))
    sh.amo("ADD", A + 24, 8, 7)
    v4 = 0x0F1E2D3C4B5A6978
    a.li(12, v4)
    a.emit(SD(11, 12, 24))
    sh.store(A + 24, 8, v4)
    a.emit(LD(T_LD, 11, 24))
    a.check(21, init24, "LD older than AMO sees the pre-AMO value")
    a.check(14, init24, "AMOADD.D.rl not affected by the younger store")
    a.check(T_LD, v4, "younger SD after AMO wins")

    # 5. independent neighbours around AMOOR.D.aq in the same line.
    v5 = 0x7FFFFFFF80000000
    a.li(16, v5)
    a.emit(SD(11, 16, 32))
    sh.store(A + 32, 8, v5)
    a.emit(ADDI(20, 11, 40))
    a.li(19, 0x8000000000000001)
    a.emit(AMOOR_D(14, 20, 19, aq=1))
    a.emit(LD(21, 11, 32))
    a.emit(LD(22, 11, 40))
    a.emit(LD(23, 11, 48))
    rd_exp = sh.amo("OR", A + 40, 8, 0x8000000000000001)
    a.check(14, rd_exp, "AMOOR.D.aq: old value")
    a.check(21, v5, "neighbour doubleword below the AMO")
    a.check(22, sh.load(A + 40, 8), "AMOOR.D.aq result")
    a.check(23, sh.load(A + 48, 8), "neighbour doubleword above the AMO")

    # 6. address dependency through the AMO result (pointer chase).
    a.emit(ADDI(20, 11, 56))
    a.li(16, C)
    a.emit(AMOSWAP_D(14, 20, 16, aq=1))
    a.emit(LD(21, 14, 0))
    a.emit(LD(22, 20, 0))
    a.emit(LD(23, 22, 0))
    rd_exp = sh.amo("SWAP", A + 56, 8, C)
    a.check(14, rd_exp, "AMOSWAP.D.aq returns old pointer")
    a.check(21, sh.load(B + 8, 8), "load through AMO-returned pointer")
    a.check(22, C, "reload of swapped pointer")
    a.check(23, sh.load(C, 8), "load through new pointer")

    # 7. back-to-back dependent AMOs to one address.
    a.emit(ADDI(20, 17, 16))
    a.li(16, 0x0000000100000003)
    a.emit(AMOADD_D(14, 20, 16))
    a.emit(AMOADD_D(15, 20, 14, aq=1, rl=1))
    a.emit(AMOXOR_D(21, 20, 15))
    a.emit(AMOMINU_W(22, 20, 21, rl=1))
    a.emit(AMOMAX_W(23, 20, 16, aq=1))
    a.emit(LD(T_LD, 20, 0))
    r14 = sh.amo("ADD", B + 16, 8, 0x0000000100000003)
    r15 = sh.amo("ADD", B + 16, 8, r14)
    r21 = sh.amo("XOR", B + 16, 8, r15)
    r22 = sh.amo("MINU", B + 16, 4, r21)
    r23 = sh.amo("MAX", B + 16, 4, 0x0000000100000003)
    a.check(14, r14, "AMO chain #1 AMOADD.D")
    a.check(15, r15, "AMO chain #2 AMOADD.D.aqrl (rs2 = previous rd)")
    a.check(21, r21, "AMO chain #3 AMOXOR.D")
    a.check(22, r22, "AMO chain #4 AMOMINU.W.rl")
    a.check(23, r23, "AMO chain #5 AMOMAX.W.aq")
    a.check(T_LD, sh.load(B + 16, 8), "AMO chain final memory")

    # 8. store forwarded into LR, unrelated loads inside the LR/SC window.
    v8, w8 = 0x6A09E667F3BCC908, 0xBB67AE8584CAA73B
    a.li(12, v8)
    a.li(16, w8)
    a.emit(ADDI(20, 17, 24))
    a.emit(SD(17, 12, 24))
    sh.store(B + 24, 8, v8)
    a.emit(LR_D(14, 20, aq=1))
    a.emit(LD(21, 18, 0))
    a.emit(LD(22, 17, 32))
    a.emit(SC_D(15, 20, 16, rl=1))
    a.emit(LD(T_LD, 17, 24))
    sh.store(B + 24, 8, w8)
    a.check(14, v8, "SD->LR.D.aq: LR observes the older store")
    a.check(21, sh.load(C, 8), "load inside LR/SC window (other line)")
    a.check(22, sh.load(B + 32, 8), "load inside LR/SC window (same line)")
    a.check(15, 0, "LR.D.aq->loads->SC.D.rl: SC succeeds")
    a.check(T_LD, w8, "SC.D.rl->LD: younger load observes SC data")

    # 9. FENCE flavours around word AMOs.
    a.li(16, 0x80000000)
    a.emit(SW(17, 16, 40))
    sh.store(B + 40, 4, 0x80000000)
    a.emit(FENCE(FENCE_W, FENCE_W))
    a.emit(ADDI(20, 17, 40))
    a.li(19, 0xFFFFFFFF0000FFFF)
    a.emit(AMOAND_W(14, 20, 19))
    a.emit(FENCE(FENCE_R, FENCE_RW))
    a.emit(LW(21, 17, 40))
    a.emit(FENCE_TSO())
    a.emit(AMOMIN_W(22, 20, 16, aq=1, rl=1))
    a.emit(FENCE())
    a.emit(LW(23, 17, 40))
    a.emit(LD(24, 17, 40))
    r14 = sh.amo("AND", B + 40, 4, 0xFFFFFFFF0000FFFF)
    r21 = sh.load(B + 40, 4, signed=True)
    r22 = sh.amo("MIN", B + 40, 4, 0x80000000)
    a.check(14, r14, "SW->FENCE w,w->AMOAND.W: old value")
    a.check(21, r21, "AMOAND.W->FENCE r,rw->LW")
    a.check(22, r22, "FENCE.TSO->AMOMIN.W.aqrl: old value")
    a.check(23, sh.load(B + 40, 4, signed=True), "AMOMIN.W->FENCE->LW: INT32_MIN")
    a.check(24, sh.load(B + 40, 8), "AMOMIN.W->LD: neighbour word intact")

    # 10. AMO loop: the loop exit branch mispredicts; no extra AMO may land.
    iters = 8
    cnt0 = sh.load(C + 8, 8)
    a.emit(ADDI(20, 18, 8))
    a.li(23, iters)
    a.li(16, 1)
    a.li(24, 0)
    a.label("amo_loop")
    body_start = a.path
    a.emit(AMOADD_D(14, 20, 16, aq=1, rl=1))
    a.emit(ADD(24, 24, 14))
    a.emit(LD(T_LD, 20, 0))
    a.emit(ADDI(23, 23, -1))
    a.branch(BNE, 23, 0, "amo_loop")
    a.path += (iters - 1) * (a.path - body_start)
    for _ in range(iters):
        sh.amo("ADD", C + 8, 8, 1)
    a.check(14, cnt0 + iters - 1, "AMO loop: last old value")
    a.check(24, sum(range(cnt0, cnt0 + iters)), "AMO loop: sum of old values")
    a.check(T_LD, cnt0 + iters, "AMO loop: load after last AMO")
    a.check_mem(20, 0, cnt0 + iters, "AMO loop: final counter")

    # 11. wrong-path AMO/store/SC under a load-dependent branch must not
    #     update memory, registers or the live reservation.
    sentinel = 0x5EED5EED12345678
    v11 = 0x243F6A8885A308D3
    canary = sh.load(C + 24, 8)
    a.emit(ADDI(20, 18, 24))
    a.li(25, sentinel)
    a.li(27, v11)
    a.emit(LR_D(26, 20))
    a.emit(LD(T_LD, 18, 16))
    a.branch(BNE, T_LD, 0, "wp_skip")
    with a.off_path():
        a.emit(AMOSWAP_D(25, 20, 0))
        a.emit(SD(20, 0, 0))
        a.emit(SC_D(25, 20, 0))
        a.emit(AMOADD_W(25, 20, 16, aq=1))
    a.fail_here("wrong-path block executed architecturally")
    a.label("wp_skip")
    a.emit(SC_D(15, 20, 27))
    a.emit(LD(21, 18, 24))
    sh.store(C + 24, 8, v11)
    a.check(26, canary, "LR.D before mispredicted branch")
    a.check(15, 0, "reservation survives squashed wrong-path store/SC")
    a.check(21, v11, "SC.D after squashed path stored its data")
    a.check(25, sentinel, "wrong-path AMO/SC rd never written")

    # 12. AMO then LR/SC on the same word.
    a.emit(ADDI(20, 18, 32))
    a.li(16, 0x7FFFFFFF)
    a.li(19, -1)
    a.emit(AMOMAX_W(14, 20, 16, aq=1))
    a.emit(LR_W(21, 20, aq=1, rl=1))
    a.emit(SC_W(15, 20, 19, aq=1, rl=1))
    a.emit(LD(T_LD, 18, 32))
    r14 = sh.amo("MAX", C + 32, 4, 0x7FFFFFFF)
    r21 = sh.load(C + 32, 4, signed=True)
    sh.store(C + 32, 4, MASK32)
    a.check(14, r14, "AMOMAX.W.aq old value")
    a.check(21, r21, "LR.W.aqrl observes AMOMAX.W result")
    a.check(15, 0, "AMO->LR.W->SC.W succeeds")
    a.check(T_LD, sh.load(C + 32, 8), "SC.W data and neighbour word")

    a.final_trap(ECALL())
    return _make_spec(a, sh, CAUSE_ECALL_M, 0)


# ---------------------------------------------------------------------------
# d) misaligned LR/SC/AMO: exact precise trap cause, tval and EPC
# ---------------------------------------------------------------------------
FAULT_SENTINEL = 0x5A5A0000C3C3FFFF
FAULT_KINDS = ("lr_w", "sc_d", "amoadd_w")


def gen_rv64a_misaligned_and_fault_spec(kind: str = "lr_w") -> ProgramSpec:
    assert kind in FAULT_KINDS
    name = "rv64a_misaligned_and_fault" + ("" if kind == "lr_w" else f"_{kind}")
    a = Asm(name)
    base = DATA_BASE
    sh = Shadow(base, 0x100)
    sh.fill_pattern(0xD4)
    slot, older, younger = base + 0x00, base + 0x10, base + 0x20
    a.li(10, base)

    # Aligned sanity on the same doubleword: only the offset causes the trap.
    a.li(12, 0x0000000176543210)
    a.li(16, 0x0000000000000005)
    a.emit(LR_W(14, 10))
    a.emit(SC_W(15, 10, 12))
    lr_val = sh.load(slot, 4, signed=True)
    sh.store(slot, 4, 0x76543210)
    a.check(14, lr_val, "aligned LR.W value")
    a.check(15, 0, "aligned SC.W succeeds")
    a.emit(ADDI(13, 10, 4))
    a.emit(AMOADD_W(14, 13, 16))
    rd_exp = sh.amo("ADD", slot + 4, 4, 5)
    a.check(14, rd_exp, "aligned AMOADD.W old value")
    a.check_mem(10, 0, sh.load(slot, 8), "aligned AMOs memory image")

    # Older store: must be performed before the trap.
    v_old = 0x0D0E0A0D0B0E0E0F
    a.li(16, v_old)
    a.emit(SD(10, 16, older - base))
    sh.store(older, 8, v_old)
    a.li(20, FAULT_SENTINEL)
    a.li(12, 0x1111111111111111)

    if kind == "lr_w":
        addr = slot + 2
        cause = CAUSE_LOAD_MISALIGNED
        a.emit(ADDI(11, 10, 2))
        a.final_trap(LR_W(20, 11, aq=1))
    elif kind == "sc_d":
        addr = slot + 4
        cause = CAUSE_STORE_MISALIGNED
        a.emit(ADDI(11, 10, 4))
        a.emit(LR_D(21, 10))
        a.final_trap(SC_D(20, 11, 12, rl=1))
    else:
        addr = slot + 2
        cause = CAUSE_STORE_MISALIGNED
        a.emit(ADDI(11, 10, 2))
        a.final_trap(AMOADD_W(20, 11, 12, aq=1, rl=1))

    # Younger instructions: none may take architectural effect.
    with a.off_path():
        a.emit(SD(10, 12, younger - base))
        a.emit(ADDI(20, 0, 0))
        a.emit(AMOSWAP_D(0, 10, 12))
        a.emit(ECALL())
    return _make_spec(a, sh, cause, addr, regs={20: FAULT_SENTINEL, 11: addr})


# ---------------------------------------------------------------------------
# Public generators (5-tuples)
# ---------------------------------------------------------------------------
def gen_rv64a_amo_all_ops() -> tuple[str, bytes, dict[int, bytes], int, int]:
    return gen_rv64a_amo_all_ops_spec().as_tuple()


def gen_rv64a_lr_sc_pairs() -> tuple[str, bytes, dict[int, bytes], int, int]:
    return gen_rv64a_lr_sc_pairs_spec().as_tuple()


def gen_rv64a_amo_with_speculative_lsu() -> tuple[str, bytes, dict[int, bytes], int, int]:
    return gen_rv64a_amo_with_speculative_lsu_spec().as_tuple()


def gen_rv64a_misaligned_and_fault(kind: str = "lr_w") -> tuple[str, bytes, dict[int, bytes], int, int]:
    """Without a trap handler a run ends at its first trap, so each misaligned
    case is a separate program: ``lr_w`` (cause 4, canonical), ``sc_d`` and
    ``amoadd_w`` (cause 6)."""
    return gen_rv64a_misaligned_and_fault_spec(kind).as_tuple()


def program_specs(include_fault_variants: bool = True) -> list[ProgramSpec]:
    specs = [
        gen_rv64a_amo_all_ops_spec(),
        gen_rv64a_lr_sc_pairs_spec(),
        gen_rv64a_amo_with_speculative_lsu_spec(),
        gen_rv64a_misaligned_and_fault_spec("lr_w"),
    ]
    if include_fault_variants:
        specs += [gen_rv64a_misaligned_and_fault_spec(k) for k in FAULT_KINDS[1:]]
    return specs


def generate_programs(include_fault_variants: bool = False) -> list[tuple[str, bytes, dict[int, bytes], int, int]]:
    return [s.as_tuple() for s in program_specs(include_fault_variants)]


# ---------------------------------------------------------------------------
# Inline RV64IA reference evaluator (self-test only)
# ---------------------------------------------------------------------------
_F5_NAMES = {F5_LR: "LR", F5_SC: "SC", **{v: f"AMO{k}" for k, v in AMO_FUNCT5.items()}}


def decode_rv64a(insn: int) -> tuple[str, int, int, int, int, int] | None:
    """Return (mnemonic, rd, rs1, rs2, aq, rl) or None if not a valid RV64A word."""
    if insn & 0x7F != OPC_AMO:
        return None
    f3 = (insn >> 12) & 7
    f5 = (insn >> 27) & 0x1F
    rs2 = (insn >> 20) & 0x1F
    if f3 not in (F3_W, F3_D) or f5 not in _F5_NAMES or (f5 == F5_LR and rs2 != 0):
        return None
    mnem = f"{_F5_NAMES[f5]}.{'W' if f3 == F3_W else 'D'}"
    return mnem, (insn >> 7) & 0x1F, (insn >> 15) & 0x1F, rs2, (insn >> 26) & 1, (insn >> 25) & 1


@dataclass
class RunResult:
    cause: int
    tval: int
    epc: int
    retired: int
    regs: list[int]
    mem: bytearray


class RefHart:
    """Sequential single-hart RV64IA evaluator.

    ``mutations`` injects known-bad behaviours to prove that the generated
    programs detect them.
    """

    def __init__(self, mem_size: int = MEM_SIZE, mutations: frozenset[str] = frozenset()) -> None:
        self.mem = bytearray(mem_size)
        self.x = [0] * 32
        self.pc = CODE_BASE
        self.reservation: tuple[int, int] | None = None
        self.retired = 0
        self.mut = mutations

    def load(self, code: bytes, init_mem: dict[int, bytes]) -> None:
        self.mem[CODE_BASE:CODE_BASE + len(code)] = code
        for addr, data in init_mem.items():
            self.mem[addr:addr + len(data)] = data

    def _ok(self, addr: int, n: int) -> bool:
        return 0 <= addr and addr + n <= len(self.mem)

    def _rd(self, addr: int, n: int) -> int:
        return int.from_bytes(self.mem[addr:addr + n], "little")

    def _wr(self, addr: int, n: int, val: int) -> None:
        self.mem[addr:addr + n] = (val & ((1 << (8 * n)) - 1)).to_bytes(n, "little")
        if self.reservation is not None:
            ra, rn = self.reservation
            if addr < ra + rn and ra < addr + n:
                self.reservation = None

    def _store(self, addr: int, n: int, val: int) -> None:
        keep = self.reservation if "store_keeps_reservation" in self.mut else None
        self._wr(addr, n, val)
        if keep is not None:
            self.reservation = keep

    def run(self, max_steps: int = 1_000_000) -> RunResult:
        for _ in range(max_steps):
            trap = self.step()
            if trap is not None:
                cause, tval = trap
                return RunResult(cause, tval, self.pc, self.retired, list(self.x), self.mem)
        raise RuntimeError("evaluator step limit exceeded")

    def step(self) -> tuple[int, int] | None:
        pc = self.pc
        if pc & 3 or not self._ok(pc, 4):
            return (1, pc)
        insn = self._rd(pc, 4)
        op = insn & 0x7F
        rd = (insn >> 7) & 0x1F
        f3 = (insn >> 12) & 7
        rs1 = (insn >> 15) & 0x1F
        rs2 = (insn >> 20) & 0x1F
        f7 = insn >> 25
        a, b = self.x[rs1], self.x[rs2]
        imm_i = sext(insn >> 20, 12)
        nxt = u64(pc + 4)
        res: int | None = None

        if op == 0x37:
            res = u64(sext(insn & 0xFFFFF000, 32))
        elif op == 0x17:
            res = u64(pc + sext(insn & 0xFFFFF000, 32))
        elif op == 0x6F:
            off = sext(((insn >> 31) << 20) | (((insn >> 12) & 0xFF) << 12)
                       | (((insn >> 20) & 1) << 11) | (((insn >> 21) & 0x3FF) << 1), 21)
            nxt, res = u64(pc + off), nxt
            if nxt & 3:
                return (CAUSE_INSN_MISALIGNED, nxt)
        elif op == 0x67 and f3 == 0:
            nxt, res = u64(a + imm_i) & ~1 & MASK64, nxt
            if nxt & 3:
                return (CAUSE_INSN_MISALIGNED, nxt)
        elif op == 0x63 and f3 not in (2, 3):
            off = sext(((insn >> 31) << 12) | (((insn >> 7) & 1) << 11)
                       | (((insn >> 25) & 0x3F) << 5) | (((insn >> 8) & 0xF) << 1), 13)
            taken = {0: a == b, 1: a != b, 4: s64(a) < s64(b), 5: s64(a) >= s64(b),
                     6: a < b, 7: a >= b}[f3]
            if taken:
                nxt = u64(pc + off)
                if nxt & 3:
                    return (CAUSE_INSN_MISALIGNED, nxt)
        elif op == 0x03 and f3 != 7:
            n = 1 << (f3 & 3)
            addr = u64(a + imm_i)
            if addr % n:
                return (CAUSE_LOAD_MISALIGNED, addr)
            if not self._ok(addr, n):
                return (CAUSE_LOAD_ACCESS, addr)
            raw = self._rd(addr, n)
            res = raw if f3 & 4 else u64(sext(raw, 8 * n))
        elif op == 0x23 and f3 < 4:
            n = 1 << f3
            addr = u64(a + sext(((insn >> 25) << 5) | ((insn >> 7) & 0x1F), 12))
            if addr % n:
                return (CAUSE_STORE_MISALIGNED, addr)
            if not self._ok(addr, n):
                return (CAUSE_STORE_ACCESS, addr)
            self._store(addr, n, b)
        elif op == 0x13:
            sh = (insn >> 20) & 0x3F
            hi6 = insn >> 26
            if f3 == 0: res = u64(a + imm_i)
            elif f3 == 2: res = int(s64(a) < imm_i)
            elif f3 == 3: res = int(a < u64(imm_i))
            elif f3 == 4: res = u64(a ^ imm_i)
            elif f3 == 6: res = u64(a | imm_i)
            elif f3 == 7: res = u64(a & imm_i)
            elif f3 == 1 and hi6 == 0: res = u64(a << sh)
            elif f3 == 5 and hi6 == 0: res = a >> sh
            elif f3 == 5 and hi6 == 0x10: res = u64(s64(a) >> sh)
            else:
                return (CAUSE_ILLEGAL, insn)
        elif op == 0x1B:
            sh = rs2
            if f3 == 0: res = sext32(a + imm_i)
            elif f3 == 1 and f7 == 0: res = sext32(a << sh)
            elif f3 == 5 and f7 == 0: res = sext32((a & MASK32) >> sh)
            elif f3 == 5 and f7 == 0x20: res = sext32(sext(a, 32) >> sh)
            else:
                return (CAUSE_ILLEGAL, insn)
        elif op == 0x33 and f7 in (0, 0x20):
            sh = b & 0x3F
            key = (f3, f7)
            if key == (0, 0): res = u64(a + b)
            elif key == (0, 0x20): res = u64(a - b)
            elif key == (1, 0): res = u64(a << sh)
            elif key == (2, 0): res = int(s64(a) < s64(b))
            elif key == (3, 0): res = int(a < b)
            elif key == (4, 0): res = a ^ b
            elif key == (5, 0): res = a >> sh
            elif key == (5, 0x20): res = u64(s64(a) >> sh)
            elif key == (6, 0): res = a | b
            elif key == (7, 0): res = a & b
            else:
                return (CAUSE_ILLEGAL, insn)
        elif op == 0x3B and f7 in (0, 0x20):
            sh = b & 0x1F
            key = (f3, f7)
            if key == (0, 0): res = sext32(a + b)
            elif key == (0, 0x20): res = sext32(a - b)
            elif key == (1, 0): res = sext32(a << sh)
            elif key == (5, 0): res = sext32((a & MASK32) >> sh)
            elif key == (5, 0x20): res = sext32(sext(a, 32) >> sh)
            else:
                return (CAUSE_ILLEGAL, insn)
        elif op == 0x0F and f3 == 0:
            if "fence_clears_reservation" in self.mut:
                self.reservation = None
        elif insn == ECALL():
            return (CAUSE_ECALL_M, 0)
        elif insn == EBREAK():
            return (CAUSE_BREAKPOINT, pc)
        elif op == OPC_AMO:
            dec = decode_rv64a(insn)
            if dec is None:
                return (CAUSE_ILLEGAL, insn)
            trap_or_res = self._exec_amo(dec[0], a, b)
            if isinstance(trap_or_res, tuple):
                return trap_or_res
            res = trap_or_res
        else:
            return (CAUSE_ILLEGAL, insn)

        if res is not None and rd != 0:
            self.x[rd] = u64(res)
        self.pc = nxt
        self.retired += 1
        return None

    def _exec_amo(self, mnem: str, addr: int, src: int) -> int | tuple[int, int]:
        kind, width = mnem.split(".")
        n = 4 if width == "W" else 8
        mut = self.mut
        misaligned = addr % n != 0
        if kind == "LR":
            if misaligned and "lr_misaligned_no_trap" not in mut:
                return (CAUSE_LOAD_MISALIGNED, addr)
            addr -= addr % n
            if not self._ok(addr, n):
                return (CAUSE_LOAD_ACCESS, addr)
            self.reservation = (addr, n)
            old = self._rd(addr, n)
            return old if (n == 8 or "lr_w_zero_extend" in mut) else sext32(old)
        if misaligned:
            return (CAUSE_LOAD_MISALIGNED if "amo_misaligned_load_cause" in mut else CAUSE_STORE_MISALIGNED, addr)
        if not self._ok(addr, n):
            return (CAUSE_STORE_ACCESS, addr)
        if kind == "SC":
            held = self.reservation
            if "sc_ignores_reservation" in mut:
                ok = True
            elif "sc_any_address" in mut:
                ok = held is not None
            else:
                ok = held == (addr, n)
            if "sc_keeps_reservation" not in mut:
                self.reservation = None
            if ok:
                self._wr(addr, n, src)
                if "sc_keeps_reservation" in mut:
                    self.reservation = held
            return 0 if ok else 1
        old = self._rd(addr, n)
        bits = 8 * n
        mask = (1 << bits) - 1
        av = old
        bv = src if "amo_w_full_rs2" in mut else src & mask
        sa, sb = sext(av, bits), sext(bv & mask, bits)
        if kind == "AMOSWAP": new = bv
        elif kind == "AMOADD": new = av + bv
        elif kind == "AMOXOR": new = av ^ bv
        elif kind == "AMOAND": new = av & bv
        elif kind == "AMOOR": new = av | bv
        elif kind in ("AMOMIN", "AMOMAX") and "amo_min_max_unsigned" in mut:
            pick_old = (av <= bv) if kind == "AMOMIN" else (av >= bv)
            new = av if pick_old else bv
        elif kind == "AMOMIN": new = av if sa <= sb else bv
        elif kind == "AMOMAX": new = av if sa >= sb else bv
        elif kind == "AMOMINU": new = av if av <= bv else bv
        elif kind == "AMOMAXU": new = av if av >= bv else bv
        else:
            raise AssertionError(kind)
        if n == 4 and "amo_w_writes_8_bytes" in mut:
            self._store(addr, 8, sext32(new))
        else:
            self._store(addr, n, new)
        if "amo_rd_returns_new" in mut:
            old = new & mask
        if n == 4 and "amo_w_zero_extend_rd" not in mut:
            return sext32(old)
        return old


# ---------------------------------------------------------------------------
# Self-test
# ---------------------------------------------------------------------------
def _golden_amo_bits(f5: int, aq: int, rl: int, rs2: int, rs1: int, f3: int, rd: int) -> int:
    bits = f"{f5:05b}{aq:01b}{rl:01b}{rs2:05b}{rs1:05b}{f3:03b}{rd:05b}{OPC_AMO:07b}"
    assert len(bits) == 32
    return int(bits, 2)


# Reference words in standard assembler syntax, cross-checked against the
# ISA encoding tables (a0=x10, a1=x11, a2=x12, t0=x5, sp=x2).
_KNOWN_WORDS = (
    ("lr.w a0, (a1)", LR_W(10, 11), 0x1005A52F),
    ("amoswap.w a0, a2, (a1)", AMOSWAP_W(10, 11, 12), 0x08C5A52F),
    ("sc.d a0, a2, (a1)", SC_D(10, 11, 12), 0x18C5B52F),
    ("amoadd.d.aqrl a0, a2, (a1)", AMOADD_D(10, 11, 12, 1, 1), 0x06C5B52F),
    ("amomaxu.d a0, a2, (a1)", AMOMAXU_D(10, 11, 12), 0xE0C5B52F),
    ("amominu.w a0, a2, (a1)", AMOMINU_W(10, 11, 12), 0xC0C5A52F),
    ("lr.d.aq t0, (sp)", LR_D(5, 2, aq=1), 0x140132AF),
    ("fence rw, rw", FENCE(FENCE_RW, FENCE_RW), 0x0330000F),
    ("fence.tso", FENCE_TSO(), 0x8330000F),
    ("fence", FENCE(), 0x0FF0000F),
)

_MUTATIONS = (
    "amo_min_max_unsigned",
    "amo_w_zero_extend_rd",
    "amo_rd_returns_new",
    "amo_w_full_rs2",
    "amo_w_writes_8_bytes",
    "lr_w_zero_extend",
    "sc_ignores_reservation",
    "sc_any_address",
    "sc_keeps_reservation",
    "store_keeps_reservation",
    "fence_clears_reservation",
    "lr_misaligned_no_trap",
    "amo_misaligned_load_cause",
)


def run_spec(spec: ProgramSpec, mutations: frozenset[str] = frozenset()) -> list[str]:
    """Run ``spec`` on the evaluator; return a list of mismatches (empty = pass)."""
    hart = RefHart(mutations=mutations)
    hart.load(spec.code, spec.init_mem)
    r = hart.run()
    errs: list[str] = []
    if r.cause != spec.expected_cause:
        hint = spec.checks.get(r.epc, "") if r.cause == CAUSE_BREAKPOINT else ""
        errs.append(f"cause {r.cause} != {spec.expected_cause} at pc={r.epc:#x} {hint}".rstrip())
        return errs
    if r.epc != spec.expected_epc:
        errs.append(f"epc {r.epc:#x} != {spec.expected_epc:#x}")
    if r.tval != spec.expected_tval:
        errs.append(f"tval {r.tval:#x} != {spec.expected_tval:#x}")
    if r.retired != spec.min_retired:
        errs.append(f"retired {r.retired} != {spec.min_retired}")
    for addr, data in spec.expected_mem.items():
        got = bytes(r.mem[addr:addr + len(data)])
        if got != data:
            first = next(i for i in range(len(data)) if got[i] != data[i])
            errs.append(f"memory mismatch at {addr + first:#x}")
    for reg, val in spec.expected_regs.items():
        if r.regs[reg] != val:
            errs.append(f"x{reg} {r.regs[reg]:#x} != {val:#x}")
    return errs


def _self_test() -> int:
    total = passed = 0
    failures: list[str] = []

    def record(ok: bool, what: str) -> None:
        nonlocal total, passed
        total += 1
        if ok:
            passed += 1
        else:
            failures.append(what)

    # 1. Encodings: all 22 mnemonics x aq/rl x register sets.
    assert len(RV64A_ENCODERS) == 22
    reg_sets = ((1, 2, 3), (10, 11, 12), (31, 30, 29), (0, 31, 0), (17, 0, 31))
    enc_checks = 0
    for mnem, fn in RV64A_ENCODERS.items():
        kind, width = mnem.split(".")
        f5 = {"LR": F5_LR, "SC": F5_SC}.get(kind, AMO_FUNCT5.get(kind[3:], -1))
        f3 = F3_W if width == "W" else F3_D
        for aq in (0, 1):
            for rl in (0, 1):
                for rd, rs1, rs2 in reg_sets:
                    rs2_eff = 0 if kind == "LR" else rs2
                    word = fn(rd, rs1, rs2, aq, rl)
                    gold = _golden_amo_bits(f5, aq, rl, rs2_eff, rs1, f3, rd)
                    dec = decode_rv64a(word)
                    ok = word == gold and dec == (mnem, rd, rs1, rs2_eff, aq, rl)
                    record(ok, f"encoding {mnem} aq={aq} rl={rl} rd={rd} rs1={rs1} rs2={rs2}")
                    enc_checks += 1
    for text, word, gold in _KNOWN_WORDS:
        record(word == gold, f"known word {text}: {word:#010x} != {gold:#010x}")
        enc_checks += 1
    distinct = {fn(1, 2, 3) for fn in RV64A_ENCODERS.values()}
    record(len(distinct) == 22, "22 encoders produce 22 distinct words")
    print(f"[PASS] RV64A encodings: 22 instructions, {enc_checks} encoding checks"
          if not failures else f"[FAIL] RV64A encodings: {failures[:3]}")

    # 2. Load-immediate round trip.
    li_vals = [0, 1, -1, 2047, -2048, 2048, -2049, 0x7FFFFFFF, INT32_MIN, 0x80000000, 0xFFFFFFFF,
               INT64_MIN, (1 << 63) - 1, 0x0123456789ABCDEF, 0xFEDCBA9876543210, 0x8000000000000001,
               0x7FFFFFFF80000000, 0xFFFFFFFF0000FFFF, 0x5555555580000000, DATA_BASE + 0xFF8]
    li_vals += [((i * 0x9E3779B97F4A7C15) >> (i % 61)) ^ (i << 40) for i in range(64)]
    li_fail_before = len(failures)
    for v in li_vals:
        asm = Asm("li")
        asm.li(9, v)
        asm.final_trap(ECALL())
        hart = RefHart()
        hart.load(asm.finish(), {})
        r = hart.run()
        record(r.cause == CAUSE_ECALL_M and r.regs[9] == u64(v), f"li {v:#x}")
    print(f"[{'PASS' if len(failures) == li_fail_before else 'FAIL'}] load-immediate: {len(li_vals)} values")

    # 3. Programs on the reference evaluator.
    specs = program_specs(include_fault_variants=True)
    seen: set[str] = set()
    seen_ordering: set[tuple[int, int]] = set()
    for spec in specs:
        for i in range(0, len(spec.code), 4):
            dec = decode_rv64a(int.from_bytes(spec.code[i:i + 4], "little"))
            if dec is not None:
                seen.add(dec[0])
                seen_ordering.add((dec[4], dec[5]))
        errs = run_spec(spec)
        record(not errs, f"{spec.name}: {errs}")
        status = "PASS" if not errs else "FAIL"
        print(f"[{status}] {spec.name}: cause={spec.expected_cause} epc={spec.expected_epc:#x} "
              f"tval={spec.expected_tval:#x} retired={spec.min_retired} checks={len(spec.checks)} "
              f"code={len(spec.code)}B" + ("" if not errs else f" -> {errs}"))
    record(seen == set(RV64A_ENCODERS), f"programs cover all 22 RV64A instructions (missing {set(RV64A_ENCODERS) - seen})")
    record(seen_ordering == {(0, 0), (0, 1), (1, 0), (1, 1)}, "programs cover all aq/rl combinations")
    print(f"[{'PASS' if seen == set(RV64A_ENCODERS) else 'FAIL'}] instruction coverage: {len(seen)}/22, "
          f"aq/rl combinations: {len(seen_ordering)}/4")

    # 4. Public 5-tuple API shape and determinism.
    progs = generate_programs()
    names = [p[0] for p in progs]
    record(names == ["rv64a_amo_all_ops", "rv64a_lr_sc_pairs",
                     "rv64a_amo_with_speculative_lsu", "rv64a_misaligned_and_fault"], f"program names {names}")
    record(all(len(p) == 5 and isinstance(p[1], bytes) and isinstance(p[2], dict) for p in progs), "tuple shape")
    record([p[3] for p in progs] == [11, 11, 11, CAUSE_LOAD_MISALIGNED], "expected causes")
    fault = {s.name: (s.expected_cause, s.expected_tval - DATA_BASE) for s in specs[3:]}
    record(fault == {"rv64a_misaligned_and_fault": (4, 2),
                     "rv64a_misaligned_and_fault_sc_d": (6, 4),
                     "rv64a_misaligned_and_fault_amoadd_w": (6, 2)}, f"fault causes/tval {fault}")
    digest_a = hashlib.sha256(b"".join(s.code + b"".join(s.init_mem.values()) for s in specs)).hexdigest()
    digest_b = hashlib.sha256(b"".join(s.code + b"".join(s.init_mem.values())
                                       for s in program_specs(True))).hexdigest()
    record(digest_a == digest_b, "deterministic regeneration")
    print(f"[{'PASS' if digest_a == digest_b else 'FAIL'}] deterministic regeneration sha256={digest_a[:16]}")

    # 5. Mutation analysis: every injected defect must be caught.
    for mut in _MUTATIONS:
        caught = [s.name for s in specs if run_spec(s, frozenset({mut}))]
        record(bool(caught), f"mutation {mut} not detected")
        print(f"[{'PASS' if caught else 'FAIL'}] mutation {mut:<26} detected by {len(caught)} program(s)")

    pct = 100.0 * passed / total
    if failures:
        for f in failures[:20]:
            print(f"  FAIL: {f}")
    print(f"RESULT: {passed}/{total} checks passed ({pct:.1f}%) -> {'PASS' if not failures else 'FAIL'}")
    return 0 if not failures else 1


if __name__ == "__main__":
    sys.exit(_self_test())
