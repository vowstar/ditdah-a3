#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""Deterministic RV64IC load/store unit torture test generator.

The generator produces self-checking bare-metal programs that stress memory
ordering, store-to-load forwarding (STLF) and set-associative L1 data cache
replacement of an out-of-order RV64IC core.

Program contract
----------------
* Code is placed at address 0 (the reset vector), data lives in
  ``DATA_BASE .. MEM_SIZE`` (flat 1 MiB RAM, little-endian).
* Every architectural result is predicted at generation time by a shadow
  register file and a shadow memory. Each check is emitted inline as::

      li    x31, <expected>
      beq   <reg>, x31, 1f
      c.ebreak              # unique PC per check, cause 3 on mismatch
  1:

* A passing program finishes with ``ECALL`` (cause 11), or, for the precise
  fault test, with the requested load/store access fault.
* The checksum registers ``x10..x17`` accumulate every verified value with
  ``c.slli xN, 1 ; c.add xN, <value>`` and are compared against their
  predicted (non-zero) values right before the final instruction.

Every public generator returns
``(name, code_bytes, init_mem, expected_cause, min_retired)`` where
``init_mem`` maps a byte address to its initial byte value (0..255) and
``min_retired`` is the number of instructions that must retire before the
final trapping instruction (the trapping instruction itself is not counted).

Run ``python3 -B lsu_stress_gen.py`` to execute the self-test against the
reference model in ``rv64i_model.py``.
"""

from __future__ import annotations

from dataclasses import dataclass, field
from typing import Callable

import rvc_helpers as rvc

__all__ = [
    "LB", "LH", "LW", "LD", "LBU", "LHU", "LWU",
    "SB", "SH", "SW", "SD",
    "ADDI", "ADDIW", "ADD", "SUB", "SLLI", "SRLI", "XOR", "OR", "AND", "LUI",
    "BEQ", "BNE", "JAL", "JALR", "FENCE", "ECALL", "EBREAK",
    "li_sequence",
    "LsuTest",
    "stlf_exact_width_matrix",
    "stlf_subword_and_partial_overlap",
    "speculative_load_violation_rollback",
    "dcache_4way_set_conflict_eviction",
    "lsu_fence_and_precise_fault",
    "random_ooo_lsu_stress",
    "build_all_tests",
    "generate_all",
]

MASK64 = (1 << 64) - 1

MEM_SIZE = 1 << 20          # flat RAM size assumed by the programs
CODE_BASE = 0x0000_0000     # reset vector
DATA_BASE = 0x0001_0000     # first data byte; code must stay below this
UNMAPPED_ADDR = 0x0000_4000_0000_0040  # far outside the flat RAM

CAUSE_MISALIGNED_LOAD = 4
CAUSE_LOAD_ACCESS = 5
CAUSE_MISALIGNED_STORE = 6
CAUSE_STORE_ACCESS = 7
CAUSE_BREAKPOINT = 3
CAUSE_ECALL_M = 11

CHECKSUM_REGS = tuple(range(10, 18))   # x10..x17
T_CHECK = 31                           # x31: expected-value temporary

# FENCE predecessor/successor bits
FENCE_I, FENCE_O, FENCE_R, FENCE_W = 8, 4, 2, 1
FENCE_RW = FENCE_R | FENCE_W
FENCE_IORW = FENCE_I | FENCE_O | FENCE_R | FENCE_W


# ---------------------------------------------------------------------------
# Small integer helpers
# ---------------------------------------------------------------------------


def _u64(value: int) -> int:
    return value & MASK64


def _sext(value: int, bits: int) -> int:
    sign = 1 << (bits - 1)
    value &= (1 << bits) - 1
    return (value ^ sign) - sign


class SplitMix64:
    """Tiny portable PRNG so that generated programs never depend on the
    host Python random module implementation."""

    def __init__(self, seed: int) -> None:
        self.state = seed & MASK64

    def next64(self) -> int:
        self.state = (self.state + 0x9E3779B97F4A7C15) & MASK64
        z = self.state
        z = ((z ^ (z >> 30)) * 0xBF58476D1CE4E5B9) & MASK64
        z = ((z ^ (z >> 27)) * 0x94D049BB133111EB) & MASK64
        return z ^ (z >> 31)

    def bits(self, n: int) -> int:
        return self.next64() >> (64 - n) if n else 0

    def below(self, n: int) -> int:
        return self.next64() % n

    def choice(self, seq):
        return seq[self.below(len(seq))]

    def chance(self, num: int, den: int) -> bool:
        return self.below(den) < num

    def weighted(self, table: list[tuple[str, int]]) -> str:
        total = sum(w for _, w in table)
        pick = self.below(total)
        for item, weight in table:
            if pick < weight:
                return item
            pick -= weight
        return table[-1][0]


# ---------------------------------------------------------------------------
# RV64I encoders
# ---------------------------------------------------------------------------


def _check_reg(*regs: int) -> None:
    for r in regs:
        if not 0 <= r <= 31:
            raise ValueError(f"register x{r} out of range")


def _check_simm(value: int, bits: int, align: int = 1) -> None:
    lo, hi = -(1 << (bits - 1)), (1 << (bits - 1)) - 1
    if not lo <= value <= hi:
        raise ValueError(f"immediate {value} does not fit signed {bits} bits")
    if value % align:
        raise ValueError(f"immediate {value} is not a multiple of {align}")


def _r_type(opcode: int, rd: int, f3: int, rs1: int, rs2: int, f7: int) -> int:
    _check_reg(rd, rs1, rs2)
    return (f7 << 25) | (rs2 << 20) | (rs1 << 15) | (f3 << 12) | (rd << 7) | opcode


def _i_type(opcode: int, rd: int, f3: int, rs1: int, imm: int) -> int:
    _check_reg(rd, rs1)
    _check_simm(imm, 12)
    return ((imm & 0xFFF) << 20) | (rs1 << 15) | (f3 << 12) | (rd << 7) | opcode


def _shift_type(f3: int, rd: int, rs1: int, shamt: int, f6: int) -> int:
    _check_reg(rd, rs1)
    if not 0 <= shamt <= 63:
        raise ValueError(f"shift amount {shamt} out of range 0..63")
    return (f6 << 26) | (shamt << 20) | (rs1 << 15) | (f3 << 12) | (rd << 7) | 0x13


def _s_type(f3: int, rs1: int, rs2: int, imm: int) -> int:
    _check_reg(rs1, rs2)
    _check_simm(imm, 12)
    imm &= 0xFFF
    return ((imm >> 5) << 25) | (rs2 << 20) | (rs1 << 15) | (f3 << 12) | ((imm & 0x1F) << 7) | 0x23


def _b_type(f3: int, rs1: int, rs2: int, offset: int) -> int:
    _check_reg(rs1, rs2)
    _check_simm(offset, 13, align=2)
    imm = offset & 0x1FFF
    return (
        (((imm >> 12) & 1) << 31)
        | (((imm >> 5) & 0x3F) << 25)
        | (rs2 << 20)
        | (rs1 << 15)
        | (f3 << 12)
        | (((imm >> 1) & 0xF) << 8)
        | (((imm >> 11) & 1) << 7)
        | 0x63
    )


def _j_type(rd: int, offset: int) -> int:
    _check_reg(rd)
    _check_simm(offset, 21, align=2)
    imm = offset & 0x1FFFFF
    return (
        (((imm >> 20) & 1) << 31)
        | (((imm >> 1) & 0x3FF) << 21)
        | (((imm >> 11) & 1) << 20)
        | (((imm >> 12) & 0xFF) << 12)
        | (rd << 7)
        | 0x6F
    )


# Loads: ``lX rd, imm(rs1)``
def LB(rd: int, rs1: int, imm: int) -> int: return _i_type(0x03, rd, 0, rs1, imm)
def LH(rd: int, rs1: int, imm: int) -> int: return _i_type(0x03, rd, 1, rs1, imm)
def LW(rd: int, rs1: int, imm: int) -> int: return _i_type(0x03, rd, 2, rs1, imm)
def LD(rd: int, rs1: int, imm: int) -> int: return _i_type(0x03, rd, 3, rs1, imm)
def LBU(rd: int, rs1: int, imm: int) -> int: return _i_type(0x03, rd, 4, rs1, imm)
def LHU(rd: int, rs1: int, imm: int) -> int: return _i_type(0x03, rd, 5, rs1, imm)
def LWU(rd: int, rs1: int, imm: int) -> int: return _i_type(0x03, rd, 6, rs1, imm)


# Stores: ``sX rs2, imm(rs1)``
def SB(rs2: int, rs1: int, imm: int) -> int: return _s_type(0, rs1, rs2, imm)
def SH(rs2: int, rs1: int, imm: int) -> int: return _s_type(1, rs1, rs2, imm)
def SW(rs2: int, rs1: int, imm: int) -> int: return _s_type(2, rs1, rs2, imm)
def SD(rs2: int, rs1: int, imm: int) -> int: return _s_type(3, rs1, rs2, imm)


# Integer computational
def ADDI(rd: int, rs1: int, imm: int) -> int: return _i_type(0x13, rd, 0, rs1, imm)
def ADDIW(rd: int, rs1: int, imm: int) -> int: return _i_type(0x1B, rd, 0, rs1, imm)
def SLLI(rd: int, rs1: int, shamt: int) -> int: return _shift_type(1, rd, rs1, shamt, 0x00)
def SRLI(rd: int, rs1: int, shamt: int) -> int: return _shift_type(5, rd, rs1, shamt, 0x00)
def ADD(rd: int, rs1: int, rs2: int) -> int: return _r_type(0x33, rd, 0, rs1, rs2, 0x00)
def SUB(rd: int, rs1: int, rs2: int) -> int: return _r_type(0x33, rd, 0, rs1, rs2, 0x20)
def XOR(rd: int, rs1: int, rs2: int) -> int: return _r_type(0x33, rd, 4, rs1, rs2, 0x00)
def OR(rd: int, rs1: int, rs2: int) -> int: return _r_type(0x33, rd, 6, rs1, rs2, 0x00)
def AND(rd: int, rs1: int, rs2: int) -> int: return _r_type(0x33, rd, 7, rs1, rs2, 0x00)


def LUI(rd: int, imm20: int) -> int:
    """``lui rd, imm20`` (imm20 is the raw 20-bit upper immediate field)."""
    _check_reg(rd)
    if not 0 <= imm20 <= 0xFFFFF:
        raise ValueError(f"LUI immediate 0x{imm20:x} out of range")
    return (imm20 << 12) | (rd << 7) | 0x37


# Control transfer: offsets are byte offsets relative to the instruction PC
def BEQ(rs1: int, rs2: int, offset: int) -> int: return _b_type(0, rs1, rs2, offset)
def BNE(rs1: int, rs2: int, offset: int) -> int: return _b_type(1, rs1, rs2, offset)
def JAL(rd: int, offset: int) -> int: return _j_type(rd, offset)
def JALR(rd: int, rs1: int, imm: int = 0) -> int: return _i_type(0x67, rd, 0, rs1, imm)


def FENCE(pred: int = FENCE_IORW, succ: int = FENCE_IORW) -> int:
    """``fence pred, succ`` (bit 3..0 = I, O, R, W)."""
    if not (0 <= pred <= 0xF and 0 <= succ <= 0xF):
        raise ValueError("FENCE pred/succ must be 4-bit masks")
    return (pred << 24) | (succ << 20) | 0x0F


def ECALL() -> int: return 0x00000073
def EBREAK() -> int: return 0x00100073


def li_sequence(rd: int, value: int) -> list[tuple[int, int]]:
    """Return ``(width, insn)`` items loading the 64-bit ``value`` into ``rd``."""
    if rd == 0:
        raise ValueError("li into x0")
    val = _sext(value, 64)
    if -32 <= val <= 31:
        return [(16, rvc.c_li(rd, val))]
    if -2048 <= val <= 2047:
        return [(32, ADDI(rd, 0, val))]
    lo = _sext(val, 12)
    if -(1 << 31) <= val < (1 << 31):
        hi20 = ((val - lo) >> 12) & 0xFFFFF
        seq = [(32, LUI(rd, hi20))]
        if lo:
            seq.append((32, ADDIW(rd, rd, lo)))
        return seq
    hi = (val - lo) >> 12
    shift = 12
    while hi and not hi & 1:
        hi >>= 1
        shift += 1
    seq = li_sequence(rd, hi)
    seq.append((32, SLLI(rd, rd, shift)))
    if lo:
        seq.append((32, ADDI(rd, rd, lo)))
    return seq


# ---------------------------------------------------------------------------
# Test container
# ---------------------------------------------------------------------------


@dataclass(frozen=True)
class LsuTest:
    name: str
    code: bytes
    init_mem: dict[int, int]
    expected_cause: int
    min_retired: int
    expected_tval: int
    expected_regs: dict[int, int]
    expected_mem: dict[int, int]
    check_sites: dict[int, str] = field(default_factory=dict)

    def as_tuple(self) -> tuple[str, bytes, dict[int, int], int, int]:
        return (self.name, self.code, dict(self.init_mem), self.expected_cause, self.min_retired)


# ---------------------------------------------------------------------------
# Program builder with shadow architectural state
# ---------------------------------------------------------------------------

_LOAD_OPS: dict[str, tuple[int, bool, Callable[[int, int, int], int]]] = {
    "lb": (1, True, LB), "lh": (2, True, LH), "lw": (4, True, LW), "ld": (8, True, LD),
    "lbu": (1, False, LBU), "lhu": (2, False, LHU), "lwu": (4, False, LWU),
}
_STORE_OPS: dict[str, tuple[int, Callable[[int, int, int], int]]] = {
    "sb": (1, SB), "sh": (2, SH), "sw": (4, SW), "sd": (8, SD),
}


class _Builder:
    """Emits code while tracking the architectural effect of live code.

    ``live`` is False inside regions that are never executed architecturally
    (wrong-path blocks behind taken branches/jumps, code after the final
    trap). Such code is emitted but has no effect on the shadow state.
    """

    def __init__(self, name: str, seed: int) -> None:
        self.name = name
        self.rng = SplitMix64(seed)
        self.code = bytearray()
        self.labels: dict[str, int] = {}
        self.fixups: list[tuple[int, int, str, tuple, str]] = []
        self.regs = [0] * 32
        self.mem: dict[int, int] = {}
        self.init_mem: dict[int, int] = {}
        self.live = True
        self.retired = 0
        self.static_count = 0
        self.check_sites: dict[int, str] = {}
        self.trap: tuple[int, int] | None = None
        self._label_seq = 0

    # -- raw emission ------------------------------------------------------
    @property
    def pc(self) -> int:
        return CODE_BASE + len(self.code)

    def emit(self, width: int, insn: int) -> None:
        if width == 16:
            if insn & 3 == 3:
                raise ValueError(f"0x{insn:04x} is not a 16-bit encoding")
            self.code += insn.to_bytes(2, "little")
        else:
            if insn & 3 != 3:
                raise ValueError(f"0x{insn:08x} is not a 32-bit encoding")
            self.code += insn.to_bytes(4, "little")
        self.static_count += 1
        if self.live:
            self.retired += 1

    def _wr(self, rd: int, value: int) -> None:
        if self.live and rd:
            self.regs[rd] = _u64(value)

    def new_label(self) -> str:
        self._label_seq += 1
        return f".L{self._label_seq}"

    def place(self, label: str) -> None:
        self.labels[label] = self.pc

    # -- shadow memory -----------------------------------------------------
    def mem_read(self, addr: int, nbytes: int) -> int:
        return int.from_bytes(bytes(self.mem.get(addr + i, 0) for i in range(nbytes)), "little")

    def _mem_write(self, addr: int, nbytes: int, value: int) -> None:
        for i in range(nbytes):
            self.mem[addr + i] = (value >> (8 * i)) & 0xFF

    def init_bytes(self, addr: int, data: bytes) -> None:
        for i, byte in enumerate(data):
            if not DATA_BASE <= addr + i < MEM_SIZE:
                raise ValueError(f"init address 0x{addr + i:x} outside data RAM")
            self.init_mem[addr + i] = byte
            self.mem[addr + i] = byte

    def init_dword(self, addr: int, value: int) -> None:
        self.init_bytes(addr, _u64(value).to_bytes(8, "little"))

    @staticmethod
    def _access_ok(addr: int, nbytes: int) -> bool:
        return addr % nbytes == 0 and DATA_BASE <= addr and addr + nbytes <= MEM_SIZE

    # -- integer ops -------------------------------------------------------
    def li(self, rd: int, value: int) -> None:
        for width, insn in li_sequence(rd, value):
            self.emit(width, insn)
        self._wr(rd, value)

    def addi(self, rd: int, rs1: int, imm: int) -> None:
        self.emit(32, ADDI(rd, rs1, imm))
        self._wr(rd, self.regs[rs1] + imm)

    def add(self, rd: int, rs1: int, rs2: int) -> None:
        self.emit(32, ADD(rd, rs1, rs2))
        self._wr(rd, self.regs[rs1] + self.regs[rs2])

    def sub(self, rd: int, rs1: int, rs2: int) -> None:
        self.emit(32, SUB(rd, rs1, rs2))
        self._wr(rd, self.regs[rs1] - self.regs[rs2])

    def xor(self, rd: int, rs1: int, rs2: int) -> None:
        self.emit(32, XOR(rd, rs1, rs2))
        self._wr(rd, self.regs[rs1] ^ self.regs[rs2])

    def or_(self, rd: int, rs1: int, rs2: int) -> None:
        self.emit(32, OR(rd, rs1, rs2))
        self._wr(rd, self.regs[rs1] | self.regs[rs2])

    def and_(self, rd: int, rs1: int, rs2: int) -> None:
        self.emit(32, AND(rd, rs1, rs2))
        self._wr(rd, self.regs[rs1] & self.regs[rs2])

    def slli(self, rd: int, rs1: int, sh: int) -> None:
        self.emit(32, SLLI(rd, rs1, sh))
        self._wr(rd, self.regs[rs1] << sh)

    def srli(self, rd: int, rs1: int, sh: int) -> None:
        self.emit(32, SRLI(rd, rs1, sh))
        self._wr(rd, self.regs[rs1] >> sh)

    # compressed integer ops
    def c_add(self, rd: int, rs2: int) -> None:
        self.emit(16, rvc.c_add(rd, rs2))
        self._wr(rd, self.regs[rd] + self.regs[rs2])

    def c_mv(self, rd: int, rs2: int) -> None:
        self.emit(16, rvc.c_mv(rd, rs2))
        self._wr(rd, self.regs[rs2])

    def c_addi(self, rd: int, imm: int) -> None:
        self.emit(16, rvc.c_addi(rd, imm))
        self._wr(rd, self.regs[rd] + imm)

    def c_li(self, rd: int, imm: int) -> None:
        self.emit(16, rvc.c_li(rd, imm))
        self._wr(rd, imm)

    def c_slli(self, rd: int, sh: int) -> None:
        self.emit(16, rvc.c_slli(rd, sh))
        self._wr(rd, self.regs[rd] << sh)

    def c_srli(self, rd: int, sh: int) -> None:
        self.emit(16, rvc.c_srli(rd, sh))
        self._wr(rd, self.regs[rd] >> sh)

    def c_andi(self, rd: int, imm: int) -> None:
        self.emit(16, rvc.c_andi(rd, imm))
        self._wr(rd, self.regs[rd] & _u64(imm))

    def c_sub(self, rd: int, rs2: int) -> None:
        self.emit(16, rvc.c_sub(rd, rs2))
        self._wr(rd, self.regs[rd] - self.regs[rs2])

    def c_xor(self, rd: int, rs2: int) -> None:
        self.emit(16, rvc.c_xor(rd, rs2))
        self._wr(rd, self.regs[rd] ^ self.regs[rs2])

    def c_or(self, rd: int, rs2: int) -> None:
        self.emit(16, rvc.c_or(rd, rs2))
        self._wr(rd, self.regs[rd] | self.regs[rs2])

    def c_and(self, rd: int, rs2: int) -> None:
        self.emit(16, rvc.c_and(rd, rs2))
        self._wr(rd, self.regs[rd] & self.regs[rs2])

    # -- memory ops --------------------------------------------------------
    def load(self, op: str, rd: int, rs1: int, imm: int, compressed: bool = False) -> None:
        nbytes, signed, enc = _LOAD_OPS[op]
        if compressed:
            if op == "ld":
                self.emit(16, rvc.c_ld(rd, rs1, imm))
            elif op == "lw":
                self.emit(16, rvc.c_lw(rd, rs1, imm))
            else:
                raise ValueError(f"no compressed form for {op}")
        else:
            self.emit(32, enc(rd, rs1, imm))
        if not self.live:
            return
        addr = _u64(self.regs[rs1] + imm)
        if not self._access_ok(addr, nbytes):
            raise AssertionError(f"{self.name}: unexpected faulting {op} at 0x{addr:x}")
        raw = self.mem_read(addr, nbytes)
        self._wr(rd, _sext(raw, nbytes * 8) if signed else raw)

    def store(self, op: str, rs2: int, rs1: int, imm: int, compressed: bool = False) -> None:
        nbytes, enc = _STORE_OPS[op]
        if compressed:
            if op == "sd":
                self.emit(16, rvc.c_sd(rs2, rs1, imm))
            elif op == "sw":
                self.emit(16, rvc.c_sw(rs2, rs1, imm))
            else:
                raise ValueError(f"no compressed form for {op}")
        else:
            self.emit(32, enc(rs2, rs1, imm))
        if not self.live:
            return
        addr = _u64(self.regs[rs1] + imm)
        if not self._access_ok(addr, nbytes):
            raise AssertionError(f"{self.name}: unexpected faulting {op} at 0x{addr:x}")
        self._mem_write(addr, nbytes, self.regs[rs2])

    def faulting_access(self, op: str, reg: int, rs1: int, imm: int) -> None:
        """Emit a load/store that must trap; code after it becomes dead."""
        if not self.live:
            raise AssertionError("faulting access in dead code")
        addr = _u64(self.regs[rs1] + imm)
        if op in _LOAD_OPS:
            nbytes, _, enc = _LOAD_OPS[op]
            self.emit(32, enc(reg, rs1, imm))
            misaligned, access = CAUSE_MISALIGNED_LOAD, CAUSE_LOAD_ACCESS
        else:
            nbytes, enc = _STORE_OPS[op]
            self.emit(32, enc(reg, rs1, imm))
            misaligned, access = CAUSE_MISALIGNED_STORE, CAUSE_STORE_ACCESS
        self.retired -= 1  # the trapping instruction does not retire
        if addr % nbytes:
            cause = misaligned
        elif not (0 <= addr and addr + nbytes <= MEM_SIZE):
            cause = access
        else:
            raise AssertionError(f"{op} at 0x{addr:x} would not fault")
        self.trap = (cause, addr)
        self.live = False

    def fence(self, pred: int = FENCE_IORW, succ: int = FENCE_IORW) -> None:
        self.emit(32, FENCE(pred, succ))

    def ecall(self) -> None:
        self.emit(32, ECALL())
        if self.live:
            self.retired -= 1
            self.trap = (CAUSE_ECALL_M, 0)
            self.live = False

    def dead_ebreak(self, compressed: bool = True) -> None:
        saved, self.live = self.live, False
        self.emit(16, rvc.c_ebreak()) if compressed else self.emit(32, EBREAK())
        self.live = saved

    # -- control flow ------------------------------------------------------
    def _cond(self, op: str, rs1: int, rs2: int) -> bool:
        a, b = self.regs[rs1], self.regs[rs2]
        if op in ("beq", "c.beqz"):
            return a == (0 if op == "c.beqz" else b)
        if op in ("bne", "c.bnez"):
            return a != (0 if op == "c.bnez" else b)
        raise ValueError(op)

    def branch_skip(self, op: str, rs1: int, rs2: int, body: Callable[[], None]) -> bool:
        """Conditional forward branch over ``body``; body is dead if taken."""
        taken = self.live and self._cond(op, rs1, rs2)
        label = self.new_label()
        pc = self.pc
        if op.startswith("c."):
            self.fixups.append((len(self.code), pc, "cb", (op, rs1), label))
            self.emit(16, rvc.c_nop())
        else:
            self.fixups.append((len(self.code), pc, "b", (op, rs1, rs2), label))
            self.emit(32, ADDI(0, 0, 0))
        saved = self.live
        self.live = saved and not taken
        body()
        self.live = saved
        self.place(label)
        return taken

    def jump_skip(self, body: Callable[[], None], rd: int = 0) -> None:
        """``jal rd, 1f`` over a dead ``body``."""
        label = self.new_label()
        pc = self.pc
        self.fixups.append((len(self.code), pc, "j", (rd,), label))
        self.emit(32, ADDI(0, 0, 0))
        self._wr(rd, pc + 4)
        saved, self.live = self.live, False
        body()
        self.live = saved
        self.place(label)

    def jalr_hop(self, link_rd: int, tmp: int) -> None:
        """``jal tmp, +8 ; c.ebreak ; c.ebreak ; jalr link_rd, 8(tmp) ; ebreak``

        Exercises JAL linking plus an indirect JALR whose base comes from the
        link register; both gaps are dead breakpoints.
        """
        pc0 = self.pc
        self.emit(32, JAL(tmp, 8))
        self._wr(tmp, pc0 + 4)
        self.dead_ebreak()
        self.dead_ebreak()
        pc1 = self.pc                      # pc0 + 8
        self.emit(32, JALR(link_rd, tmp, 12))  # target pc0 + 16
        self._wr(link_rd, pc1 + 4)
        self.dead_ebreak(compressed=False)
        assert self.pc == pc0 + 16

    # -- checking ----------------------------------------------------------
    def check(self, reg: int, expected: int | None = None, note: str = "") -> None:
        if not self.live:
            raise AssertionError("check in dead code")
        if reg in (0, T_CHECK):
            raise ValueError("cannot check x0/x31")
        if expected is not None and self.regs[reg] != _u64(expected):
            raise AssertionError(
                f"{self.name}: generator mismatch for x{reg} ({note}): shadow "
                f"0x{self.regs[reg]:016x} != expected 0x{_u64(expected):016x}")
        self.li(T_CHECK, self.regs[reg])
        self.emit(32, BEQ(reg, T_CHECK, 6))
        self.check_sites[self.pc] = note or f"x{reg}"
        self.dead_ebreak()

    def acc(self, k: int, reg: int) -> None:
        """Fold ``reg`` into checksum register x(10 + k % 8)."""
        rd = CHECKSUM_REGS[k % len(CHECKSUM_REGS)]
        self.c_slli(rd, 1)
        self.c_add(rd, reg)

    def prologue(self) -> None:
        for k, rd in enumerate(CHECKSUM_REGS):
            self.li(rd, (self.rng.next64() | 1) ^ (k << 56))

    def epilogue(self) -> None:
        for rd in CHECKSUM_REGS:
            if self.regs[rd] == 0:
                raise AssertionError(f"{self.name}: checksum x{rd} predicted as zero")
            self.check(rd, note=f"final checksum x{rd}")
        self.ecall()

    # -- finalisation ------------------------------------------------------
    def finish(self) -> LsuTest:
        if self.trap is None:
            raise AssertionError(f"{self.name}: program does not end in a trap")
        code = bytearray(self.code)
        for offset, pc, kind, args, label in self.fixups:
            delta = self.labels[label] - pc
            if kind == "b":
                op, rs1, rs2 = args
                insn = (BEQ if op == "beq" else BNE)(rs1, rs2, delta)
                code[offset:offset + 4] = insn.to_bytes(4, "little")
            elif kind == "cb":
                op, rs1 = args
                insn = (rvc.c_beqz if op == "c.beqz" else rvc.c_bnez)(rs1, delta)
                code[offset:offset + 2] = insn.to_bytes(2, "little")
            else:
                code[offset:offset + 4] = JAL(args[0], delta).to_bytes(4, "little")
        if CODE_BASE + len(code) > DATA_BASE:
            raise AssertionError(f"{self.name}: code overlaps data region")
        cause, tval = self.trap
        regs = {r: self.regs[r] for r in range(1, 32)}
        return LsuTest(self.name, bytes(code), dict(self.init_mem), cause, self.retired,
                       tval, regs, dict(self.mem), dict(self.check_sites))


def _c_fits(op: str, imm: int) -> bool:
    """True if ``op imm(x8..x15)`` has a compressed CL/CS encoding."""
    limit, align = {"lw": (124, 4), "sw": (124, 4), "ld": (248, 8), "sd": (248, 8)}.get(op, (-1, 1))
    return 0 <= imm <= limit and imm % align == 0


def _pattern(rng: SplitMix64, nbytes: int, negative: bool | None = None) -> int:
    """Random ``nbytes`` value with forced sign bit, never all-zero."""
    bits = nbytes * 8
    value = rng.bits(bits) or 0x5A
    if negative is True:
        value |= 1 << (bits - 1)
    elif negative is False:
        value &= ~(1 << (bits - 1))
        value |= 1
    return value


def _dirty_reg(rng: SplitMix64, value: int, nbytes: int) -> int:
    """Put garbage above the stored width so narrow stores must truncate."""
    if nbytes == 8:
        return value
    return (rng.bits(64 - nbytes * 8) << (nbytes * 8)) | value | (1 << 63)


def _background(b: _Builder, base: int, nbytes: int, mul: int, add: int) -> None:
    b.init_bytes(base, bytes(((i * mul + add) & 0xFF) or 0xC3 for i in range(nbytes)))


# ---------------------------------------------------------------------------
# a) exact-width forwarding matrix
# ---------------------------------------------------------------------------


def _build_stlf_exact_width_matrix() -> LsuTest:
    b = _Builder("stlf_exact_width_matrix", seed=0x5F1F_0001)
    base = DATA_BASE
    _background(b, base, 0x100, 0x3B, 0x5A)
    b.prologue()
    b.li(20, base)
    b.li(8, base)
    slots = {1: 0x00, 2: 0x40, 4: 0x80, 8: 0xC0}   # one cache line per width
    ops = {1: ("sb", "lb", "lbu"), 2: ("sh", "lh", "lhu"),
           4: ("sw", "lw", "lwu"), 8: ("sd", "ld", None)}
    k = 0
    for width in (1, 2, 4, 8):
        st, lds, ldu = ops[width]
        slot = slots[width]
        b.li(7, base + slot + 16)               # alias base: same bytes, other reg/imm
        for off in range(0, 8, width):
            for negative in (True, False):
                value = _pattern(b.rng, width, negative)
                b.li(9, _dirty_reg(b.rng, value, width))
                disp = slot + off
                c_store = negative and _c_fits(st, disp)
                b.store(st, 9, 8 if c_store else 20, disp, compressed=c_store)
                note = f"{st}->{{}} off {off} {'neg' if negative else 'pos'}"
                sext = _sext(value, width * 8)
                # younger signed load, issued back-to-back with the store
                if not negative and _c_fits(lds, disp):
                    b.load(lds, 12, 8, disp, compressed=True)
                    rd_s = 12
                elif negative:
                    b.load(lds, 5, 20, disp)
                    rd_s = 5
                else:
                    b.load(lds, 5, 7, off - 16)
                    rd_s = 5
                b.check(rd_s, sext, note.format(lds))
                b.acc(k, rd_s)
                k += 1
                if ldu:
                    b.load(ldu, 6, 7 if negative else 20, off - 16 if negative else disp)
                    b.check(6, value, note.format(ldu))
                    b.acc(k, 6)
                    k += 1
        # whole-doubleword integrity after the sweep (no collateral damage)
        b.load("ld", 5, 20, slot)
        b.check(5, note=f"slot w{width} final doubleword")
        b.acc(k, 5)
        k += 1
        b.load("ld", 6, 20, slot + 8)
        b.check(6, note=f"slot w{width} neighbour doubleword untouched")
        b.acc(k, 6)
        k += 1
    b.epilogue()
    return b.finish()


# ---------------------------------------------------------------------------
# b) sub-word and partial-overlap forwarding
# ---------------------------------------------------------------------------


def _build_stlf_subword_and_partial_overlap() -> LsuTest:
    b = _Builder("stlf_subword_and_partial_overlap", seed=0x5F1F_0002)
    base = DATA_BASE + 0x1000
    _background(b, base, 0x400, 0x2F, 0x91)
    b.prologue()
    b.li(20, base)
    b.li(8, base)
    k = 0

    # Wider store -> narrower load at every legal offset (data forwarded
    # from the middle of an in-flight doubleword store).
    for op, width in (("lb", 1), ("lbu", 1), ("lh", 2), ("lhu", 2), ("lw", 4), ("lwu", 4)):
        for off in range(0, 8, width):
            value = b.rng.next64() | (0x80 << (8 * off))   # sign bit inside the slice
            b.li(9, value)
            b.store("sd", 9, 8, 0, compressed=bool(off & width))
            b.load(op, 5, 20, off)
            raw = (value >> (8 * off)) & ((1 << (8 * width)) - 1)
            exp = _sext(raw, 8 * width) if not op.endswith("u") else raw
            b.check(5, exp, f"sd->{op} off {off}")
            b.acc(k, 5)
            k += 1

    # Narrower store -> wider load (partial overlap). Two flavours:
    #   "sq":  background still in flight as an older SD (store-queue merge)
    #   "mem": background comes from memory/cache (init_mem), fresh doubleword
    cases: list[tuple[str, int, str, int]] = []
    for off in range(8):
        cases.append(("sb", off, "ld", 0))
    for word in (0, 4):
        for sub in (0, 2):
            cases.append(("sh", word + sub, "lw", word))
    for word in (0, 4):
        cases.append(("sw", word, "ld", 0))
    for off in (1, 6):
        cases.append(("sb", off, "lhu", off & ~1))
    for off in (2, 6):
        cases.append(("sh", off, "ld", 0))
    for off in (3, 4):
        cases.append(("sb", off, "lwu", off & ~3))
    fresh = 0x100
    for flavour in ("sq", "mem"):
        for st, soff, ld, loff in cases:
            if flavour == "sq":
                dw = 0x40
                b.li(9, b.rng.next64() | (1 << 63))
                b.store("sd", 9, 20, dw)
            else:
                dw = fresh
                fresh += 8
            swidth = _STORE_OPS[st][0]
            sval = _pattern(b.rng, swidth, negative=bool(soff & 1))
            b.li(6, _dirty_reg(b.rng, sval, swidth))
            before = b.mem_read(base + dw, 8)
            b.store(st, 6, 20, dw + soff)
            b.load(ld, 5, 20, dw + loff)
            merged = before & ~(((1 << (8 * swidth)) - 1) << (8 * soff)) | (sval << (8 * soff))
            lwidth, lsigned, _ = _LOAD_OPS[ld]
            raw = (merged >> (8 * loff)) & ((1 << (8 * lwidth)) - 1)
            exp = _sext(raw, 8 * lwidth) if lsigned else raw
            b.check(5, exp, f"{flavour}: {st}@{soff} -> {ld}@{loff} merge")
            b.acc(k, 5)
            k += 1

    # Multi-store youngest-wins chains.
    dw = 0x80
    p0, byte3, half4 = b.rng.next64(), 0xE7, 0x9C1D
    b.li(9, p0)
    b.li(6, _dirty_reg(b.rng, byte3, 1))
    b.li(7, _dirty_reg(b.rng, half4, 2))
    b.store("sd", 9, 20, dw)
    b.store("sb", 6, 20, dw + 3)
    b.store("sh", 7, 20, dw + 4)
    b.load("ld", 5, 20, dw)
    exp = (p0 & ~(0xFF << 24) & ~(0xFFFF << 32)) | (byte3 << 24) | (half4 << 32)
    b.check(5, exp, "youngest wins: sd, sb@3, sh@4 -> ld")
    b.acc(k, 5)
    k += 1
    b.load("lwu", 5, 20, dw + 4)
    b.check(5, exp >> 32, "youngest wins: lwu@4")
    b.acc(k, 5)
    k += 1

    dw = 0x88
    p1, p2 = b.rng.next64(), b.rng.next64()
    b.li(9, p1)
    b.li(14, p2)
    b.store("sd", 9, 8, dw, compressed=True)
    b.store("sd", 14, 8, dw, compressed=True)
    b.load("ld", 12, 8, dw, compressed=True)
    b.check(12, p2, "sd, sd same address -> ld sees younger")
    b.acc(k, 12)
    k += 1

    dw = 0x90
    w0, w1, b7 = 0x8123_4567, 0x0FED_CBA9, 0x5A
    b.li(9, _dirty_reg(b.rng, w0, 4))
    b.li(6, _dirty_reg(b.rng, w1, 4))
    b.li(7, _dirty_reg(b.rng, b7, 1))
    b.store("sw", 9, 20, dw)
    b.store("sw", 6, 20, dw + 4)
    b.store("sb", 7, 20, dw + 7)
    b.load("ld", 5, 20, dw)
    b.check(5, (b7 << 56) | ((w1 & 0x00FF_FFFF) << 32) | w0, "sw, sw@4, sb@7 -> ld")
    b.acc(k, 5)
    k += 1

    dw = 0x98
    b.li(9, _dirty_reg(b.rng, 0x1234, 2))
    b.li(6, _dirty_reg(b.rng, 0xF0, 1))
    b.store("sh", 9, 20, dw + 6)
    b.store("sb", 6, 20, dw + 6)
    b.load("lh", 5, 20, dw + 6)
    b.check(5, 0x12F0, "sh@6, sb@6 -> lh@6")
    b.acc(k, 5)
    k += 1
    b.epilogue()
    return b.finish()


# ---------------------------------------------------------------------------
# c) memory-order violation: younger load executes before older store
# ---------------------------------------------------------------------------


def _slow_base(b: _Builder, dst: int, src: int, key: int, minus: int) -> None:
    """Six dependent ALU ops computing ``dst = regs[src] - minus``."""
    b.addi(dst, src, 0x123)
    b.xor(dst, dst, key)
    b.slli(dst, dst, 4)
    b.srli(dst, dst, 4)
    b.xor(dst, dst, key)
    b.addi(dst, dst, -0x123 - minus)


def _build_speculative_load_violation_rollback() -> LsuTest:
    b = _Builder("speculative_load_violation_rollback", seed=0x5F1F_0003)
    base = DATA_BASE + 0x2000
    _background(b, base, 0x400, 0x17, 0x3C)
    ptr_old, ptr_new = base + 0x300, base + 0x340
    b.init_dword(ptr_old, 0x0BAD_0BAD_0BAD_0BAD)
    b.init_dword(ptr_new, 0x600D_CAFE_F00D_BEEF)
    b.prologue()
    b.li(24, 0x0123_4567_89AB_CDE0)        # chain key (top nibble clear)
    k = 0
    plans = [
        ("sd", "ld", 0, "none"),
        ("sw", "lw", 0, "none"),
        ("sh", "lhu", 0, "check_branch"),
        ("sb", "lb", 0, "taken_wrong_path"),
        ("sd", "lw", 4, "none"),
        ("sw", "ld", -4, "c_branch"),
        ("sd", "ld", 0, "jumps"),
        ("sd", "ld", 0, "pointer"),
    ]
    for i, (st, ld, load_off, flavour) in enumerate(plans):
        swidth = _STORE_OPS[st][0]
        addr = base + 0x40 * i + 8 * (i % 4) + (4 if load_off < 0 else 0)
        minus = 8 * (i + 1)                # store uses minus(x5); load uses 0(x22)
        if flavour == "pointer":
            b.init_dword(addr, ptr_old)     # stale value is also a valid pointer
        old = b.mem_read(addr, swidth)
        if flavour == "pointer":
            new = ptr_new
        else:
            new = _pattern(b.rng, swidth, negative=bool(i & 1))
            while new == old:
                new = _pattern(b.rng, swidth, negative=bool(i & 1))
        b.li(22, addr)                      # younger load base: ready early
        b.li(23, addr - minus)              # reference for the in-flight branch
        b.li(9, _dirty_reg(b.rng, new, swidth))   # store data: ready early
        _slow_base(b, 5, 22, 24, minus)     # older store base: 6-op chain
        b.store(st, 9, 5, minus)
        if flavour == "check_branch":
            # not-taken branch resolved only after the slow chain
            b.branch_skip("beq", 5, 23, b.dead_ebreak)  # taken -> skips ebreak
        elif flavour == "taken_wrong_path":
            def wrong_path() -> None:
                b.li(6, 0x77)
                b.store(st, 6, 22, 0)       # wrong-path store to the same address
                b.load(ld, 6, 22, 0)
            b.branch_skip("beq", 5, 23, wrong_path)
        elif flavour == "c_branch":
            b.c_mv(13, 5)
            def wrong_path_c() -> None:
                b.store("sd", 0, 22, load_off)
            b.branch_skip("c.bnez", 13, 0, wrong_path_c)
        elif flavour == "jumps":
            b.jalr_hop(link_rd=1, tmp=6)
            def wrong_path_j() -> None:
                b.store("sd", 0, 22, 0)
            b.jump_skip(wrong_path_j)
        b.load(ld, 6, 22, load_off)         # younger load, base ready long ago
        lwidth, lsigned, _ = _LOAD_OPS[ld]
        b_addr = addr + load_off
        raw = b.mem_read(b_addr, lwidth)
        exp = _sext(raw, 8 * lwidth) if lsigned else raw
        if raw == int.from_bytes(bytes(b.init_mem.get(b_addr + j, 0) for j in range(lwidth)), "little"):
            raise AssertionError("load would not observe the store")
        b.check(6, exp, f"iter {i}: {st}(slow base) -> {ld}(fast base)")
        b.acc(k, 6)
        k += 1
        if flavour == "pointer":
            b.load("ld", 7, 6, 0)            # dependent load through the pointer
            b.check(7, 0x600D_CAFE_F00D_BEEF, f"iter {i}: pointer chase")
            b.acc(k, 7)
            k += 1
        if flavour == "jumps":
            b.check(1, note=f"iter {i}: jalr link")
        b.fence(FENCE_RW, FENCE_RW)
        b.load("ld", 7, 22, -(addr % 8))
        b.check(7, note=f"iter {i}: post-fence doubleword")
        b.acc(k, 7)
        k += 1
    b.epilogue()
    return b.finish()


# ---------------------------------------------------------------------------
# d) 4-way set-conflict eviction with dirty write-back
# ---------------------------------------------------------------------------


def _build_dcache_4way_set_conflict_eviction() -> LsuTest:
    b = _Builder("dcache_4way_set_conflict_eviction", seed=0x5F1F_0004)
    # Group A: stride 4 KiB  -> one set of a 4 KiB 4-way cache (8 lines),
    #                          two sets x 4 lines of a 32 KiB 4-way cache.
    # Group B: stride 8 KiB  -> one set of both caches (8 lines).
    # Group C: stride 8 KiB  -> extra conflicting lines used to evict again.
    group_a = [DATA_BASE + 0x1_0000 + i * 0x1000 for i in range(8)]
    group_b = [DATA_BASE + 0x3_0000 + i * 0x2000 for i in range(8)]
    group_c = [DATA_BASE + 0x5_0000 + i * 0x2000 for i in range(8)]
    lines = group_a + group_b
    for addr in lines + group_c:
        b.init_dword(addr, b.rng.next64())
        b.init_dword(addr + 0x38, b.rng.next64())
    b.prologue()
    k = 0

    def base_of(addr: int) -> None:
        b.li(8, addr)

    # Write distinct patterns (each line becomes dirty).
    patterns = []
    for i, addr in enumerate(lines):
        pat = b.rng.next64() ^ (i << 60)
        patterns.append(pat)
        base_of(addr)
        b.li(9, pat)
        b.store("sd", 9, 8, 0, compressed=bool(i & 1))
        b.store("sd", 9, 8, 0x38) if i % 3 == 0 else None
    assert len(set(patterns)) == len(patterns)

    # Read all back (most lines must come back from write-back memory).
    for i, addr in enumerate(lines):
        base_of(addr)
        b.load("ld", 12, 8, 0, compressed=True)
        b.check(12, patterns[i], f"first readback line {i}")
        b.acc(k, 12)
        k += 1

    # Modify half of the lines with mixed widths.
    for i, addr in enumerate(lines):
        if i % 2:
            continue
        base_of(addr)
        sel = (i // 2) % 4
        if sel == 0:
            b.li(9, b.rng.next64())
            b.store("sd", 9, 8, 0)
        elif sel == 1:
            b.li(9, _dirty_reg(b.rng, _pattern(b.rng, 4, True), 4))
            b.store("sw", 9, 8, 4, compressed=True)
        elif sel == 2:
            b.li(9, _dirty_reg(b.rng, _pattern(b.rng, 2, False), 2))
            b.store("sh", 9, 8, 2)
        else:
            b.li(9, _dirty_reg(b.rng, _pattern(b.rng, 1, True), 1))
            b.store("sb", 9, 8, 7)
        b.load("ld", 5, 8, 0)
        b.check(5, note=f"modified line {i} (forwarded merge)")
        b.acc(k, 5)
        k += 1

    # Evict again through group C (loads + dirtying stores).
    for i, addr in enumerate(group_c):
        base_of(addr)
        b.load("ld", 6, 8, 0)
        b.check(6, note=f"evictor line {i} initial")
        b.xor(6, 6, 9)
        b.store("sd", 6, 8, 0)
        b.acc(k, 6)
        k += 1
    b.fence()

    # Final readback of everything, including the second doubleword.
    for i, addr in enumerate(lines + group_c):
        base_of(addr)
        b.load("ld", 12, 8, 0, compressed=True)
        b.check(12, note=f"final readback line {i}")
        b.acc(k, 12)
        k += 1
        b.load("ld", 13, 8, 0x38, compressed=True)
        b.check(13, note=f"final readback line {i} +0x38")
        b.acc(k, 13)
        k += 1
    b.epilogue()
    return b.finish()


# ---------------------------------------------------------------------------
# e) FENCE ordering and precise memory fault
# ---------------------------------------------------------------------------

_FAULT_KINDS = {
    "misaligned_load": ("ld", 3),
    "misaligned_store": ("sd", 5),
    "unmapped_load": ("lw", None),
    "unmapped_store": ("sw", None),
}


def _build_lsu_fence_and_precise_fault(fault_kind: str = "misaligned_load") -> LsuTest:
    if fault_kind not in _FAULT_KINDS:
        raise ValueError(f"unknown fault kind {fault_kind!r}")
    b = _Builder("lsu_fence_and_precise_fault", seed=0x5F1F_0005)
    base = DATA_BASE + 0x3000
    _background(b, base, 0x200, 0x4D, 0x21)
    b.prologue()
    b.li(20, base)
    b.li(8, base)
    b.li(24, 0x0055_AA55_AA55_AA50)
    k = 0

    # store; fence rw,rw; load
    b.li(9, b.rng.next64())
    b.store("sd", 9, 20, 0)
    b.fence(FENCE_RW, FENCE_RW)
    b.load("ld", 5, 20, 0)
    b.check(5, note="sd ; fence rw,rw ; ld")
    b.acc(k, 5)
    k += 1

    # load old value; fence r,w; store; fence w,r; load new value
    b.load("ld", 6, 20, 8)
    b.check(6, note="load before fence r,w sees old value")
    b.acc(k, 6)
    k += 1
    b.fence(FENCE_R, FENCE_W)
    b.li(9, b.rng.next64())
    b.store("sd", 9, 8, 8, compressed=True)
    b.fence(FENCE_W, FENCE_R)
    b.load("ld", 12, 8, 8, compressed=True)
    b.check(12, note="fence w,r ; c.ld sees new value")
    b.acc(k, 12)
    k += 1

    # wrong-path stores/loads around a FENCE behind a slow taken branch
    b.li(22, base + 0x10)
    _slow_base(b, 5, 22, 24, 0)
    def wrong_path() -> None:
        b.li(6, -1)
        b.store("sd", 6, 22, 0)
        b.fence()
        b.load("ld", 7, 22, 0)
        b.store("sw", 7, 22, 4)
    b.branch_skip("beq", 5, 22, wrong_path)
    b.fence()
    b.load("ld", 7, 22, 0)
    b.check(7, note="wrong-path store around fence never visible")
    b.acc(k, 7)
    k += 1

    # store burst; fence iorw,iorw; reload in reverse order
    vals = []
    for j in range(4):
        b.li(9, b.rng.next64())
        b.store("sd", 9, 20, 0x20 + 8 * j)
        vals.append(b.regs[9])
    b.fence()
    for j in reversed(range(4)):
        b.load("ld", 5, 20, 0x20 + 8 * j)
        b.check(5, vals[j], f"post-fence burst {j}")
        b.acc(k, 5)
        k += 1

    # valid stores that must be architecturally visible after the trap
    sentinel = 0x40
    b.li(9, b.rng.next64())
    b.store("sd", 9, 20, sentinel)
    b.li(6, _dirty_reg(b.rng, 0x8BADF00D, 4))
    b.store("sw", 6, 20, sentinel + 8)
    b.li(7, _dirty_reg(b.rng, 0xC0DE, 2))
    b.store("sh", 7, 20, sentinel + 12)
    b.li(5, _dirty_reg(b.rng, 0xA5, 1))
    b.store("sb", 5, 20, sentinel + 14)
    for reg in (9, 6, 7, 5):
        b.acc(k, reg)
        k += 1
    b.fence(FENCE_W, FENCE_RW)
    b.load("ld", 5, 20, sentinel + 8)
    b.check(5, note="sentinel stores merged before fault")
    b.acc(k, 5)
    k += 1

    # final checksum self-check while still live
    for rd in CHECKSUM_REGS:
        if b.regs[rd] == 0:
            raise AssertionError("checksum predicted as zero")
        b.check(rd, note=f"pre-fault checksum x{rd}")

    # faulting access whose address comes from a slow dependent chain
    op, mis = _FAULT_KINDS[fault_kind]
    if mis is None:
        b.li(22, UNMAPPED_ADDR)
    else:
        b.li(22, base + sentinel + mis)
    _slow_base(b, 26, 22, 24, 0)
    b.faulting_access(op, 7 if op in _LOAD_OPS else 9, 26, 0)
    # younger instructions: must never become architecturally visible
    b.store("sd", 0, 20, sentinel)
    b.c_addi(10, 1)
    b.load("ld", 11, 20, 0)
    b.store("sw", 9, 20, sentinel + 8)
    b.ecall()
    return b.finish()


# ---------------------------------------------------------------------------
# f) seeded random out-of-order LSU stress
# ---------------------------------------------------------------------------

_RANDOM_SEED = 202603
_HOT_BASE = DATA_BASE + 0x2_0000
_CONFLICT_BASES = [DATA_BASE + 0x4_0000 + j * 0x2000 for j in range(5)]
_CONFLICT_REGS = [21, 22, 23, 24, 25]
_POOL = [9, 11, 12, 13, 14, 15, 5, 6, 7, 28, 29, 30]
_CPOOL = [r for r in _POOL if 8 <= r <= 15]


def _build_random_ooo_lsu_stress(seed: int = _RANDOM_SEED, body_len: int = 200) -> LsuTest:
    b = _Builder("random_ooo_lsu_stress", seed=seed)
    rng = b.rng
    b.init_bytes(_HOT_BASE, bytes(rng.bits(8) for _ in range(128)))
    for cb in _CONFLICT_BASES:
        b.init_bytes(cb, bytes(rng.bits(8) for _ in range(64)))
    b.prologue()
    b.li(8, _HOT_BASE)
    for reg, cb in zip(_CONFLICT_REGS, _CONFLICT_BASES):
        b.li(reg, cb)
    b.li(27, rng.next64() & 0x0FFF_FFFF_FFFF_FFF0)
    for reg in _POOL:
        b.li(reg, rng.next64())
    recent: list[int] = []

    def pick_dst(cpool: bool = False) -> int:
        reg = rng.choice(_CPOOL if cpool else _POOL)
        recent.append(reg)
        del recent[:-3]
        return reg

    def pick_src() -> int:
        if recent and rng.chance(1, 2):
            return rng.choice(recent)     # short dependent chains
        return rng.choice(_POOL)

    def address(width: int) -> tuple[int, int]:
        if rng.chance(3, 4):
            return 8, rng.below(128 // width) * width
        return rng.choice(_CONFLICT_REGS), rng.below(64 // width) * width

    def do_load() -> None:
        op = rng.choice(list(_LOAD_OPS))
        width = _LOAD_OPS[op][0]
        base, off = address(width)
        if base == 8 and op in ("lw", "ld") and rng.chance(1, 2):
            b.load(op, pick_dst(cpool=True), 8, off, compressed=True)
        else:
            b.load(op, pick_dst(), base, off)

    def do_store() -> None:
        op = rng.choice(list(_STORE_OPS))
        width = _STORE_OPS[op][0]
        base, off = address(width)
        if base == 8 and op in ("sw", "sd") and rng.chance(1, 2):
            b.store(op, rng.choice(_CPOOL), 8, off, compressed=True)
        else:
            b.store(op, pick_src(), base, off)

    def do_alu() -> None:
        kind = rng.choice(["add", "sub", "xor", "or", "and", "addi", "slli", "srli",
                           "c.add", "c.mv", "c.addi", "c.slli", "c.srli", "c.andi",
                           "c.sub", "c.xor", "c.or", "c.and", "c.li"])
        if kind in ("add", "sub", "xor", "or", "and"):
            fn = {"add": b.add, "sub": b.sub, "xor": b.xor, "or": b.or_, "and": b.and_}[kind]
            fn(pick_dst(), pick_src(), pick_src())
        elif kind == "addi":
            b.addi(pick_dst(), pick_src(), rng.below(4096) - 2048)
        elif kind in ("slli", "srli"):
            (b.slli if kind == "slli" else b.srli)(pick_dst(), pick_src(), rng.below(64))
        elif kind == "c.add":
            b.c_add(pick_dst(), pick_src())
        elif kind == "c.mv":
            b.c_mv(pick_dst(), pick_src())
        elif kind == "c.addi":
            b.c_addi(pick_dst(), rng.below(63) - 32 or 1)
        elif kind == "c.slli":
            b.c_slli(pick_dst(), 1 + rng.below(63))
        elif kind == "c.srli":
            b.c_srli(pick_dst(cpool=True), 1 + rng.below(63))
        elif kind == "c.andi":
            b.c_andi(pick_dst(cpool=True), rng.below(64) - 32)
        elif kind == "c.li":
            b.c_li(pick_dst(), rng.below(64) - 32)
        else:
            fn = {"c.sub": b.c_sub, "c.xor": b.c_xor, "c.or": b.c_or, "c.and": b.c_and}[kind]
            fn(pick_dst(cpool=True), rng.choice(_CPOOL))

    def do_simple() -> None:
        {"l": do_load, "s": do_store, "a": do_alu}[rng.weighted([("l", 4), ("s", 3), ("a", 3)])]()

    def poison() -> None:
        kind = rng.below(4)
        if kind == 0:
            b.store(rng.choice(["sd", "sw", "sb"]), pick_src(), 8, rng.below(16) * 8)
        elif kind == 1:
            b.load("ld", rng.choice(_POOL), 0, -8)      # wrong-path unmapped load
        elif kind == 2:
            b.store("sd", rng.choice(_POOL), 8, 0)
        else:
            b.dead_ebreak()

    def do_delayed_store() -> None:
        k = rng.below(1024)
        b.addi(26, 8, k)
        b.xor(26, 26, 27)
        b.xor(26, 26, 27)
        b.addi(26, 26, -k)
        op = rng.choice(["sd", "sw", "sh", "sb"])
        width = _STORE_OPS[op][0]
        off = rng.below(128 // width) * width
        b.store(op, pick_src(), 26, off)
        lop = rng.choice([o for o, (w, _, _) in _LOAD_OPS.items() if w <= 8])
        lw = _LOAD_OPS[lop][0]
        b.load(lop, pick_dst(), 8, (off // lw) * lw)

    def do_branch(remaining: int) -> None:
        block = 1 + rng.below(min(3, remaining - 1))
        op = rng.choice(["beq", "bne", "c.beqz", "c.bnez"])
        if op.startswith("c."):
            rs1, rs2 = rng.choice(_CPOOL), 0
        else:
            rs1 = rng.choice(_POOL)
            rs2 = rs1 if rng.chance(1, 3) else rng.choice(_POOL)
        taken = b.live and b._cond(op, rs1, rs2)

        def body() -> None:
            for _ in range(block):
                poison() if taken else do_simple()
        b.branch_skip(op, rs1, rs2, body)

    def do_jump(remaining: int) -> None:
        block = 1 + rng.below(min(2, remaining - 1))
        b.jump_skip(lambda: [poison() for _ in range(block)], rd=1 if rng.chance(1, 2) else 0)

    def do_fence() -> None:
        pred, succ = rng.choice([(FENCE_RW, FENCE_RW), (FENCE_IORW, FENCE_IORW),
                                 (FENCE_W, FENCE_R), (FENCE_R, FENCE_RW)])
        b.fence(pred, succ)

    start = b.static_count
    while (done := b.static_count - start) < body_len:
        remaining = body_len - done
        choice = rng.weighted([("load", 30), ("store", 26), ("alu", 22), ("delayed", 5),
                               ("branch", 9), ("jump", 3), ("fence", 5)])
        if choice == "delayed" and remaining >= 6:
            do_delayed_store()
        elif choice == "branch" and remaining >= 2:
            do_branch(remaining)
        elif choice == "jump" and remaining >= 2:
            do_jump(remaining)
        elif choice == "fence":
            do_fence()
        elif choice == "store":
            do_store()
        elif choice == "alu":
            do_alu()
        else:
            do_load()
    if b.static_count - start != body_len:
        raise AssertionError("random body length mismatch")

    # Fold architectural state into the checksum registers.
    k = 0
    for off in range(0, 128, 8):
        b.load("ld", 26, 8, off)
        b.acc(k, 26)
        k += 1
    for reg in _CONFLICT_REGS:
        for off in range(0, 64, 8):
            b.load("ld", 26, reg, off)
            b.acc(k, 26)
            k += 1
    for reg in _POOL:
        if reg not in CHECKSUM_REGS:
            b.acc(k, reg)
            k += 1
    b.epilogue()
    return b.finish()


# ---------------------------------------------------------------------------
# Public generators
# ---------------------------------------------------------------------------

Program = tuple[str, bytes, dict[int, int], int, int]


def stlf_exact_width_matrix() -> Program:
    return _build_stlf_exact_width_matrix().as_tuple()


def stlf_subword_and_partial_overlap() -> Program:
    return _build_stlf_subword_and_partial_overlap().as_tuple()


def speculative_load_violation_rollback() -> Program:
    return _build_speculative_load_violation_rollback().as_tuple()


def dcache_4way_set_conflict_eviction() -> Program:
    return _build_dcache_4way_set_conflict_eviction().as_tuple()


def lsu_fence_and_precise_fault(fault_kind: str = "misaligned_load") -> Program:
    return _build_lsu_fence_and_precise_fault(fault_kind).as_tuple()


def random_ooo_lsu_stress(seed: int = _RANDOM_SEED) -> Program:
    return _build_random_ooo_lsu_stress(seed).as_tuple()


def build_all_tests() -> list[LsuTest]:
    return [
        _build_stlf_exact_width_matrix(),
        _build_stlf_subword_and_partial_overlap(),
        _build_speculative_load_violation_rollback(),
        _build_dcache_4way_set_conflict_eviction(),
        _build_lsu_fence_and_precise_fault(),
        _build_random_ooo_lsu_stress(),
    ]


def generate_all() -> list[Program]:
    return [t.as_tuple() for t in build_all_tests()]


# ---------------------------------------------------------------------------
# Self-test against the reference model
# ---------------------------------------------------------------------------


def _run_on_model(test: LsuTest, max_steps: int = 500_000):
    from rv64i_model import Rv64iModel

    model = Rv64iModel(mem_size=MEM_SIZE, reset_vector=CODE_BASE, enable_c=True)
    model.load_bytes(CODE_BASE, test.code)
    for addr, byte in test.init_mem.items():
        model.load_bytes(addr, bytes([byte]))
    events = model.run_until_trap(max_steps=max_steps)
    return model, events


def _verify(test: LsuTest) -> list[str]:
    model, events = _run_on_model(test)
    last = events[-1]
    retired = len(events) - 1
    errors: list[str] = []
    if last.cause != test.expected_cause:
        site = test.check_sites.get(last.pc, "?")
        errors.append(f"cause {last.cause} != {test.expected_cause} at pc 0x{last.pc:x} ({site})")
        return errors
    if last.tval != test.expected_tval:
        errors.append(f"tval 0x{last.tval:x} != 0x{test.expected_tval:x}")
    if retired < test.min_retired:
        errors.append(f"retired {retired} < min_retired {test.min_retired}")
    if retired != test.min_retired:
        errors.append(f"retired {retired} != predicted {test.min_retired}")
    for reg in CHECKSUM_REGS:
        if model.regs[reg] == 0:
            errors.append(f"checksum x{reg} is zero")
    for reg, value in test.expected_regs.items():
        if model.regs[reg] != value:
            errors.append(f"x{reg} = 0x{model.regs[reg]:016x}, predicted 0x{value:016x}")
    bad = [a for a, v in test.expected_mem.items() if model.mem[a] != v]
    if bad:
        errors.append(f"{len(bad)} memory bytes differ, first at 0x{min(bad):x}")
    return errors


def _self_test_li() -> None:
    from rv64i_model import Rv64iModel

    rng = SplitMix64(0x11)
    values = [0, 1, -1, 31, -32, 32, 2047, -2048, 2048, 0x7FFFF7FF, 0x7FFFF800,
              0x7FFFFFFF, -(1 << 31), 1 << 31, 0xFFFF_FFFF, 1 << 63, MASK64,
              0x8000_0000_0000_0001, 0x0123_4567_89AB_CDEF]
    values += [rng.next64() >> rng.below(64) for _ in range(300)]
    for value in values:
        code = b"".join(insn.to_bytes(w // 8, "little") for w, insn in li_sequence(5, value))
        model = Rv64iModel(mem_size=4096)
        model.load_bytes(0, code + ECALL().to_bytes(4, "little"))
        model.run_until_trap()
        assert model.regs[5] == _u64(value), f"li 0x{_u64(value):x} -> 0x{model.regs[5]:x}"


def _self_test() -> int:
    failures = 0
    _self_test_li()
    print("PASS  li_sequence round-trip")

    tests = build_all_tests()
    again = build_all_tests()
    for t1, t2 in zip(tests, again):
        assert t1.as_tuple() == t2.as_tuple(), f"{t1.name} is not deterministic"
    print("PASS  deterministic regeneration")

    public = [stlf_exact_width_matrix(), stlf_subword_and_partial_overlap(),
              speculative_load_violation_rollback(), dcache_4way_set_conflict_eviction(),
              lsu_fence_and_precise_fault(), random_ooo_lsu_stress()]
    for tup, test in zip(public, tests):
        name, code, init_mem, cause, min_retired = tup
        assert isinstance(name, str) and isinstance(code, bytes) and isinstance(init_mem, dict)
        assert (name, code, init_mem, cause, min_retired) == test.as_tuple()

    variants = [_build_lsu_fence_and_precise_fault(kind) for kind in _FAULT_KINDS
                if kind != "misaligned_load"]
    for test in tests + variants:
        errors = _verify(test)
        tag = test.name
        if test in variants:
            tag += f" [{[k for k in _FAULT_KINDS][1 + variants.index(test)]}]"
        status = "PASS" if not errors else "FAIL"
        print(f"{status}  {tag:<48} cause={test.expected_cause:<2} tval=0x{test.expected_tval:x} "
              f"retired={test.min_retired:<5} code={len(test.code)}B checks={len(test.check_sites)}")
        for err in errors:
            print(f"      {err}")
        failures += bool(errors)
    total = len(tests) + len(variants)
    print(f"{'ALL PASS' if not failures else 'FAILED'}: {total - failures}/{total} programs")
    return failures


if __name__ == "__main__":
    raise SystemExit(1 if _self_test() else 0)
