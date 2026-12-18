#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""RISC-V privileged CSR / PMP instruction encoders and pure-Python PMP model.

This module is deterministic and depends only on the Python standard library.

Contents
--------
* Register name parsing (``x0``..``x31`` and ABI names).
* 32-bit encoders for the Zicsr instructions (CSRRW, CSRRS, CSRRC, CSRRWI,
  CSRRSI, CSRRCI) and their pseudo-instructions (CSRR, CSRW, CSRS, CSRC,
  CSRWI, CSRSI, CSRCI).
* 32-bit encoders for the privileged instructions ECALL, EBREAK, MRET, SRET,
  WFI, SFENCE.VMA, HFENCE.VVMA, HFENCE.GVMA and SINVAL.VMA.
* Standard CSR address constants for M-, S-, H-/VS-mode and PMP registers.
* PMP helpers: configuration byte builders, WARL legalization, NAPOT / NA4 /
  TOR address encoders, pmpcfg register packing for RV32 / RV64.
* ``pmp_check`` -- an exact PMP evaluator (OFF / TOR / NA4 / NAPOT, lock bit,
  R/W/X, lowest-index priority, partial-match failure, default M-mode allow
  and S/U-mode deny), plus ``pmp_check_bytewise``, an independent per-byte
  reference implementation used for cross-checking.

PMP model assumptions
---------------------
* PMP granularity G = 0 (4-byte grain).  NA4 is therefore selectable.
* ``pmpaddr_bits`` is the implemented width of each pmpaddr register:
  32 for RV32 (physical address bits 33:2) and 54 for RV64 (bits 55:2).
  Register values are masked to this width before use.
* VS / VU accesses are checked as S / U accesses (PMP applies to the final
  supervisor-physical access).  MPRV / Smepmp (mseccfg) are not modelled.
* The reserved encoding R=0, W=1 is WARL: by default ``pmpcfg_legalize``
  clears W whenever R is clear, so such an entry never grants read or write
  access (X is unaffected).  Pass ``legalize=False`` to evaluate raw bits.

Run ``python3 -B priv_pmp_helpers.py`` to execute the built-in self-test.
"""

from __future__ import annotations

import random
import sys
from typing import Dict, List, NamedTuple, Optional, Sequence, Tuple, Union

RegLike = Union[int, str]
CsrLike = Union[int, str]

# ---------------------------------------------------------------------------
# Integer register names
# ---------------------------------------------------------------------------

ABI_NAMES: Tuple[str, ...] = (
    "zero", "ra", "sp", "gp", "tp", "t0", "t1", "t2",
    "s0", "s1", "a0", "a1", "a2", "a3", "a4", "a5",
    "a6", "a7", "s2", "s3", "s4", "s5", "s6", "s7",
    "s8", "s9", "s10", "s11", "t3", "t4", "t5", "t6",
)

REG_INDEX: Dict[str, int] = {name: idx for idx, name in enumerate(ABI_NAMES)}
REG_INDEX.update({"x%d" % idx: idx for idx in range(32)})
REG_INDEX["fp"] = 8


def reg(value: RegLike) -> int:
    """Return the integer register number for an int or a register name."""
    if isinstance(value, bool):
        raise TypeError("register must be int or str, not bool")
    if isinstance(value, int):
        if 0 <= value <= 31:
            return value
        raise ValueError("register index out of range: %r" % (value,))
    if isinstance(value, str):
        key = value.strip().lower()
        if key in REG_INDEX:
            return REG_INDEX[key]
        raise ValueError("unknown register name: %r" % (value,))
    raise TypeError("register must be int or str, got %s" % type(value).__name__)


# ---------------------------------------------------------------------------
# CSR address constants
# ---------------------------------------------------------------------------

# Machine-mode information registers (read-only)
CSR_MVENDORID = 0xF11
CSR_MARCHID = 0xF12
CSR_MIMPID = 0xF13
CSR_MHARTID = 0xF14

# Machine-mode trap setup / handling / configuration
CSR_MSTATUS = 0x300
CSR_MISA = 0x301
CSR_MEDELEG = 0x302
CSR_MIDELEG = 0x303
CSR_MIE = 0x304
CSR_MTVEC = 0x305
CSR_MCOUNTEREN = 0x306
CSR_MENVCFG = 0x30A
CSR_MSCRATCH = 0x340
CSR_MEPC = 0x341
CSR_MCAUSE = 0x342
CSR_MTVAL = 0x343
CSR_MIP = 0x344

# Machine-mode counters
CSR_MCYCLE = 0xB00
CSR_MINSTRET = 0xB02

# Supervisor-mode registers
CSR_SSTATUS = 0x100
CSR_SIE = 0x104
CSR_STVEC = 0x105
CSR_SCOUNTEREN = 0x106
CSR_SENVCFG = 0x10A
CSR_SSCRATCH = 0x140
CSR_SEPC = 0x141
CSR_SCAUSE = 0x142
CSR_STVAL = 0x143
CSR_SIP = 0x144
CSR_STIMECMP = 0x14D
CSR_SATP = 0x180

# Hypervisor-mode registers
CSR_HSTATUS = 0x600
CSR_HEDELEG = 0x602
CSR_HIDELEG = 0x603
CSR_HIE = 0x604
CSR_HCOUNTEREN = 0x606
CSR_HTVAL = 0x643
CSR_HIP = 0x644
CSR_HVIP = 0x645
CSR_HTINST = 0x64A
CSR_HGATP = 0x680

# Virtual-supervisor registers
CSR_VSSTATUS = 0x200
CSR_VSIE = 0x204
CSR_VSTVEC = 0x205
CSR_VSSCRATCH = 0x240
CSR_VSEPC = 0x241
CSR_VSCAUSE = 0x242
CSR_VSTVAL = 0x243
CSR_VSIP = 0x244
CSR_VSATP = 0x280

# PMP configuration registers (odd numbers exist on RV32 only)
CSR_PMPCFG_BASE = 0x3A0
CSR_PMPCFG0 = 0x3A0
CSR_PMPCFG1 = 0x3A1
CSR_PMPCFG2 = 0x3A2
CSR_PMPCFG3 = 0x3A3
CSR_PMPCFG4 = 0x3A4
CSR_PMPCFG5 = 0x3A5
CSR_PMPCFG6 = 0x3A6
CSR_PMPCFG7 = 0x3A7

# PMP address registers
CSR_PMPADDR_BASE = 0x3B0
CSR_PMPADDR0 = 0x3B0
CSR_PMPADDR1 = 0x3B1
CSR_PMPADDR2 = 0x3B2
CSR_PMPADDR3 = 0x3B3
CSR_PMPADDR4 = 0x3B4
CSR_PMPADDR5 = 0x3B5
CSR_PMPADDR6 = 0x3B6
CSR_PMPADDR7 = 0x3B7
CSR_PMPADDR8 = 0x3B8
CSR_PMPADDR9 = 0x3B9
CSR_PMPADDR10 = 0x3BA
CSR_PMPADDR11 = 0x3BB
CSR_PMPADDR12 = 0x3BC
CSR_PMPADDR13 = 0x3BD
CSR_PMPADDR14 = 0x3BE
CSR_PMPADDR15 = 0x3BF
CSR_PMPADDR16 = 0x3C0
CSR_PMPADDR17 = 0x3C1
CSR_PMPADDR18 = 0x3C2
CSR_PMPADDR19 = 0x3C3
CSR_PMPADDR20 = 0x3C4
CSR_PMPADDR21 = 0x3C5
CSR_PMPADDR22 = 0x3C6
CSR_PMPADDR23 = 0x3C7
CSR_PMPADDR24 = 0x3C8
CSR_PMPADDR25 = 0x3C9
CSR_PMPADDR26 = 0x3CA
CSR_PMPADDR27 = 0x3CB
CSR_PMPADDR28 = 0x3CC
CSR_PMPADDR29 = 0x3CD
CSR_PMPADDR30 = 0x3CE
CSR_PMPADDR31 = 0x3CF

CSR_ADDR: Dict[str, int] = {
    "mvendorid": CSR_MVENDORID,
    "marchid": CSR_MARCHID,
    "mimpid": CSR_MIMPID,
    "mhartid": CSR_MHARTID,
    "mstatus": CSR_MSTATUS,
    "misa": CSR_MISA,
    "medeleg": CSR_MEDELEG,
    "mideleg": CSR_MIDELEG,
    "mie": CSR_MIE,
    "mtvec": CSR_MTVEC,
    "mcounteren": CSR_MCOUNTEREN,
    "menvcfg": CSR_MENVCFG,
    "mscratch": CSR_MSCRATCH,
    "mepc": CSR_MEPC,
    "mcause": CSR_MCAUSE,
    "mtval": CSR_MTVAL,
    "mip": CSR_MIP,
    "mcycle": CSR_MCYCLE,
    "minstret": CSR_MINSTRET,
    "sstatus": CSR_SSTATUS,
    "sie": CSR_SIE,
    "stvec": CSR_STVEC,
    "scounteren": CSR_SCOUNTEREN,
    "senvcfg": CSR_SENVCFG,
    "sscratch": CSR_SSCRATCH,
    "sepc": CSR_SEPC,
    "scause": CSR_SCAUSE,
    "stval": CSR_STVAL,
    "sip": CSR_SIP,
    "stimecmp": CSR_STIMECMP,
    "satp": CSR_SATP,
    "hstatus": CSR_HSTATUS,
    "hedeleg": CSR_HEDELEG,
    "hideleg": CSR_HIDELEG,
    "hie": CSR_HIE,
    "hcounteren": CSR_HCOUNTEREN,
    "htval": CSR_HTVAL,
    "hip": CSR_HIP,
    "hvip": CSR_HVIP,
    "htinst": CSR_HTINST,
    "hgatp": CSR_HGATP,
    "vsstatus": CSR_VSSTATUS,
    "vsie": CSR_VSIE,
    "vstvec": CSR_VSTVEC,
    "vsscratch": CSR_VSSCRATCH,
    "vsepc": CSR_VSEPC,
    "vscause": CSR_VSCAUSE,
    "vstval": CSR_VSTVAL,
    "vsip": CSR_VSIP,
    "vsatp": CSR_VSATP,
}
CSR_ADDR.update({"pmpcfg%d" % k: CSR_PMPCFG_BASE + k for k in range(8)})
CSR_ADDR.update({"pmpaddr%d" % k: CSR_PMPADDR_BASE + k for k in range(32)})

CSR_NAME: Dict[int, str] = {addr: name for name, addr in CSR_ADDR.items()}


def pmpcfg_csr(k: int) -> int:
    """Return the CSR address of pmpcfg<k> (k = 0..15)."""
    if not 0 <= k <= 15:
        raise ValueError("pmpcfg index out of range: %r" % (k,))
    return CSR_PMPCFG_BASE + k


def pmpaddr_csr(i: int) -> int:
    """Return the CSR address of pmpaddr<i> (i = 0..63)."""
    if not 0 <= i <= 63:
        raise ValueError("pmpaddr index out of range: %r" % (i,))
    return CSR_PMPADDR_BASE + i


def csr(value: CsrLike) -> int:
    """Return a 12-bit CSR address for an int or a CSR name."""
    if isinstance(value, bool):
        raise TypeError("CSR must be int or str, not bool")
    if isinstance(value, int):
        if 0 <= value <= 0xFFF:
            return value
        raise ValueError("CSR address out of range: %r" % (value,))
    if isinstance(value, str):
        key = value.strip().lower()
        if key in CSR_ADDR:
            return CSR_ADDR[key]
        raise ValueError("unknown CSR name: %r" % (value,))
    raise TypeError("CSR must be int or str, got %s" % type(value).__name__)


# ---------------------------------------------------------------------------
# Instruction encoders (SYSTEM opcode)
# ---------------------------------------------------------------------------

OPCODE_SYSTEM = 0x73

FUNCT3_PRIV = 0b000
FUNCT3_CSRRW = 0b001
FUNCT3_CSRRS = 0b010
FUNCT3_CSRRC = 0b011
FUNCT3_CSRRWI = 0b101
FUNCT3_CSRRSI = 0b110
FUNCT3_CSRRCI = 0b111

FUNCT12_ECALL = 0x000
FUNCT12_EBREAK = 0x001
FUNCT12_SRET = 0x102
FUNCT12_WFI = 0x105
FUNCT12_MRET = 0x302

FUNCT7_SFENCE_VMA = 0b0001001
FUNCT7_SINVAL_VMA = 0b0001011
FUNCT7_HFENCE_VVMA = 0b0010001
FUNCT7_HFENCE_GVMA = 0b0110001


def _uimm5(value: int) -> int:
    if isinstance(value, bool) or not isinstance(value, int):
        raise TypeError("uimm must be int")
    if not 0 <= value <= 31:
        raise ValueError("uimm out of range 0..31: %r" % (value,))
    return value


def _system_i(funct3: int, rd: int, rs1: int, imm12: int) -> int:
    return ((imm12 & 0xFFF) << 20) | ((rs1 & 0x1F) << 15) | \
        ((funct3 & 0x7) << 12) | ((rd & 0x1F) << 7) | OPCODE_SYSTEM


def _system_r(funct7: int, rs2: int, rs1: int) -> int:
    return ((funct7 & 0x7F) << 25) | ((rs2 & 0x1F) << 20) | \
        ((rs1 & 0x1F) << 15) | (FUNCT3_PRIV << 12) | OPCODE_SYSTEM


def csrrw(rd: RegLike, csr_addr: CsrLike, rs1: RegLike) -> int:
    """CSRRW rd, csr, rs1"""
    return _system_i(FUNCT3_CSRRW, reg(rd), reg(rs1), csr(csr_addr))


def csrrs(rd: RegLike, csr_addr: CsrLike, rs1: RegLike) -> int:
    """CSRRS rd, csr, rs1"""
    return _system_i(FUNCT3_CSRRS, reg(rd), reg(rs1), csr(csr_addr))


def csrrc(rd: RegLike, csr_addr: CsrLike, rs1: RegLike) -> int:
    """CSRRC rd, csr, rs1"""
    return _system_i(FUNCT3_CSRRC, reg(rd), reg(rs1), csr(csr_addr))


def csrrwi(rd: RegLike, csr_addr: CsrLike, uimm: int) -> int:
    """CSRRWI rd, csr, uimm"""
    return _system_i(FUNCT3_CSRRWI, reg(rd), _uimm5(uimm), csr(csr_addr))


def csrrsi(rd: RegLike, csr_addr: CsrLike, uimm: int) -> int:
    """CSRRSI rd, csr, uimm"""
    return _system_i(FUNCT3_CSRRSI, reg(rd), _uimm5(uimm), csr(csr_addr))


def csrrci(rd: RegLike, csr_addr: CsrLike, uimm: int) -> int:
    """CSRRCI rd, csr, uimm"""
    return _system_i(FUNCT3_CSRRCI, reg(rd), _uimm5(uimm), csr(csr_addr))


def csrr(rd: RegLike, csr_addr: CsrLike) -> int:
    """CSRR rd, csr  ==  CSRRS rd, csr, x0"""
    return csrrs(rd, csr_addr, 0)


def csrw(csr_addr: CsrLike, rs1: RegLike) -> int:
    """CSRW csr, rs1  ==  CSRRW x0, csr, rs1"""
    return csrrw(0, csr_addr, rs1)


def csrs(csr_addr: CsrLike, rs1: RegLike) -> int:
    """CSRS csr, rs1  ==  CSRRS x0, csr, rs1"""
    return csrrs(0, csr_addr, rs1)


def csrc(csr_addr: CsrLike, rs1: RegLike) -> int:
    """CSRC csr, rs1  ==  CSRRC x0, csr, rs1"""
    return csrrc(0, csr_addr, rs1)


def csrwi(csr_addr: CsrLike, uimm: int) -> int:
    """CSRWI csr, uimm  ==  CSRRWI x0, csr, uimm"""
    return csrrwi(0, csr_addr, uimm)


def csrsi(csr_addr: CsrLike, uimm: int) -> int:
    """CSRSI csr, uimm  ==  CSRRSI x0, csr, uimm"""
    return csrrsi(0, csr_addr, uimm)


def csrci(csr_addr: CsrLike, uimm: int) -> int:
    """CSRCI csr, uimm  ==  CSRRCI x0, csr, uimm"""
    return csrrci(0, csr_addr, uimm)


def ecall() -> int:
    """ECALL"""
    return _system_i(FUNCT3_PRIV, 0, 0, FUNCT12_ECALL)


def ebreak() -> int:
    """EBREAK"""
    return _system_i(FUNCT3_PRIV, 0, 0, FUNCT12_EBREAK)


def mret() -> int:
    """MRET"""
    return _system_i(FUNCT3_PRIV, 0, 0, FUNCT12_MRET)


def sret() -> int:
    """SRET"""
    return _system_i(FUNCT3_PRIV, 0, 0, FUNCT12_SRET)


def wfi() -> int:
    """WFI"""
    return _system_i(FUNCT3_PRIV, 0, 0, FUNCT12_WFI)


def sfence_vma(rs1: RegLike = 0, rs2: RegLike = 0) -> int:
    """SFENCE.VMA rs1(vaddr), rs2(asid)"""
    return _system_r(FUNCT7_SFENCE_VMA, reg(rs2), reg(rs1))


def sinval_vma(rs1: RegLike = 0, rs2: RegLike = 0) -> int:
    """SINVAL.VMA rs1(vaddr), rs2(asid)"""
    return _system_r(FUNCT7_SINVAL_VMA, reg(rs2), reg(rs1))


def hfence_vvma(rs1: RegLike = 0, rs2: RegLike = 0) -> int:
    """HFENCE.VVMA rs1(guest vaddr), rs2(asid)"""
    return _system_r(FUNCT7_HFENCE_VVMA, reg(rs2), reg(rs1))


def hfence_gvma(rs1: RegLike = 0, rs2: RegLike = 0) -> int:
    """HFENCE.GVMA rs1(guest paddr >> 2), rs2(vmid)"""
    return _system_r(FUNCT7_HFENCE_GVMA, reg(rs2), reg(rs1))


def to_le_bytes(word: int) -> bytes:
    """Return a 32-bit instruction word as little-endian bytes."""
    return (word & 0xFFFFFFFF).to_bytes(4, "little")


# ---------------------------------------------------------------------------
# PMP configuration helpers
# ---------------------------------------------------------------------------

PMP_R = 0x01
PMP_W = 0x02
PMP_X = 0x04
PMP_A_SHIFT = 3
PMP_A_MASK = 0x18
PMP_RESERVED_MASK = 0x60
PMP_L = 0x80

PMP_A_OFF = 0
PMP_A_TOR = 1
PMP_A_NA4 = 2
PMP_A_NAPOT = 3

PMP_A_NAMES = {"OFF": PMP_A_OFF, "TOR": PMP_A_TOR,
               "NA4": PMP_A_NA4, "NAPOT": PMP_A_NAPOT}

PMPADDR_BITS_RV32 = 32
PMPADDR_BITS_RV64 = 54
PMP_MAX_ENTRIES = 64

PRIV_U = 0
PRIV_S = 1
PRIV_M = 3

_PRIV_ALIASES = {"U": PRIV_U, "VU": PRIV_U, "S": PRIV_S, "HS": PRIV_S,
                 "VS": PRIV_S, "M": PRIV_M}

_ACCESS_ALIASES = {
    "R": PMP_R, "READ": PMP_R, "LOAD": PMP_R,
    "W": PMP_W, "WRITE": PMP_W, "STORE": PMP_W,
    "X": PMP_X, "EXEC": PMP_X, "EXECUTE": PMP_X, "FETCH": PMP_X,
}


def pmpcfg_byte(a: Union[int, str] = PMP_A_OFF, r: bool = False,
                w: bool = False, x: bool = False, lock: bool = False) -> int:
    """Build one 8-bit pmpNcfg field."""
    if isinstance(a, str):
        key = a.strip().upper()
        if key not in PMP_A_NAMES:
            raise ValueError("unknown PMP A mode: %r" % (a,))
        a = PMP_A_NAMES[key]
    if not 0 <= a <= 3:
        raise ValueError("PMP A field out of range: %r" % (a,))
    return ((PMP_L if lock else 0) | (a << PMP_A_SHIFT) |
            (PMP_X if x else 0) | (PMP_W if w else 0) | (PMP_R if r else 0))


def pmpcfg_mode(cfg: int) -> int:
    """Return the A (address-matching) field of a pmpNcfg byte."""
    return (cfg & PMP_A_MASK) >> PMP_A_SHIFT


def pmpcfg_legalize(cfg: int) -> int:
    """WARL-legalize a pmpNcfg byte.

    Reserved bits 6:5 read as zero, and the reserved R=0/W=1 combination is
    mapped to R=0/W=0 (X, A and L are preserved).
    """
    if not 0 <= cfg <= 0xFF:
        raise ValueError("pmpcfg byte out of range: %r" % (cfg,))
    cfg &= ~PMP_RESERVED_MASK & 0xFF
    if not cfg & PMP_R:
        cfg &= ~PMP_W & 0xFF
    return cfg


def pmp_na4_encode(base: int) -> int:
    """pmpaddr value for a 4-byte NA4 region at ``base`` (4-byte aligned)."""
    if base < 0 or base & 0x3:
        raise ValueError("NA4 base must be non-negative and 4-byte aligned")
    return base >> 2


def pmp_tor_encode(addr: int) -> int:
    """pmpaddr value for a TOR boundary at byte address ``addr``."""
    if addr < 0 or addr & 0x3:
        raise ValueError("TOR boundary must be non-negative and 4-byte aligned")
    return addr >> 2


def pmp_napot_encode(base: int, size: int) -> int:
    """pmpaddr value for a NAPOT region [base, base + size), size >= 8."""
    if size < 8 or size & (size - 1):
        raise ValueError("NAPOT size must be a power of two >= 8")
    if base < 0 or base & (size - 1):
        raise ValueError("NAPOT base must be naturally aligned to size")
    return (base >> 2) | ((size >> 3) - 1)


def _trailing_ones(value: int, limit: int) -> int:
    count = 0
    while count < limit and (value >> count) & 1:
        count += 1
    return count


def pmp_napot_decode(pmpaddr: int,
                     pmpaddr_bits: int = PMPADDR_BITS_RV64) -> Tuple[int, int]:
    """Return (base, size) in bytes of a NAPOT-encoded pmpaddr value."""
    value = pmpaddr & ((1 << pmpaddr_bits) - 1)
    ones = _trailing_ones(value, pmpaddr_bits)
    size = 1 << (ones + 3)
    base = ((value >> (ones + 1)) << (ones + 1)) << 2
    return base, size


def _check_pmp_state(pmpcfg_bytes: Sequence[int], pmpaddr_list: Sequence[int],
                     pmpaddr_bits: int) -> None:
    if len(pmpcfg_bytes) != len(pmpaddr_list):
        raise ValueError("pmpcfg_bytes and pmpaddr_list length mismatch: "
                         "%d != %d" % (len(pmpcfg_bytes), len(pmpaddr_list)))
    if len(pmpcfg_bytes) > PMP_MAX_ENTRIES:
        raise ValueError("at most %d PMP entries are supported" % PMP_MAX_ENTRIES)
    if not 1 <= pmpaddr_bits <= 64:
        raise ValueError("pmpaddr_bits out of range: %r" % (pmpaddr_bits,))
    for value in pmpcfg_bytes:
        if isinstance(value, bool) or not isinstance(value, int) \
                or not 0 <= value <= 0xFF:
            raise ValueError("pmpcfg byte out of range: %r" % (value,))
    for value in pmpaddr_list:
        if isinstance(value, bool) or not isinstance(value, int) or value < 0:
            raise ValueError("pmpaddr value must be a non-negative int: %r"
                             % (value,))


def pmp_entry_range(pmpcfg_bytes: Sequence[int], pmpaddr_list: Sequence[int],
                    index: int,
                    pmpaddr_bits: int = PMPADDR_BITS_RV64
                    ) -> Optional[Tuple[int, int]]:
    """Return the half-open byte range [lo, hi) matched by entry ``index``.

    Returns None for OFF entries and for empty TOR ranges.
    """
    mask = (1 << pmpaddr_bits) - 1
    mode = pmpcfg_mode(pmpcfg_bytes[index])
    value = pmpaddr_list[index] & mask
    if mode == PMP_A_OFF:
        return None
    if mode == PMP_A_TOR:
        lo = (pmpaddr_list[index - 1] & mask) << 2 if index > 0 else 0
        hi = value << 2
        return (lo, hi) if lo < hi else None
    if mode == PMP_A_NA4:
        lo = value << 2
        return lo, lo + 4
    base, size = pmp_napot_decode(value, pmpaddr_bits)
    return base, base + size


def _norm_priv(priv: Union[int, str]) -> int:
    if isinstance(priv, str):
        key = priv.strip().upper()
        if key in _PRIV_ALIASES:
            return _PRIV_ALIASES[key]
        raise ValueError("unknown privilege mode: %r" % (priv,))
    if isinstance(priv, bool) or priv not in (PRIV_U, PRIV_S, PRIV_M):
        raise ValueError("privilege must be 0 (U), 1 (S) or 3 (M): %r" % (priv,))
    return priv


def _norm_access(access_type: Union[int, str]) -> int:
    if isinstance(access_type, str):
        key = access_type.strip().upper()
        if key in _ACCESS_ALIASES:
            return _ACCESS_ALIASES[key]
        raise ValueError("unknown access type: %r" % (access_type,))
    if isinstance(access_type, bool) or access_type not in (PMP_R, PMP_W, PMP_X):
        raise ValueError("access type must be PMP_R, PMP_W or PMP_X: %r"
                         % (access_type,))
    return access_type


class PmpResult(NamedTuple):
    """Detailed PMP evaluation result."""
    allowed: bool
    index: Optional[int]
    reason: str


REASON_NO_PMP = "no-pmp-entries"
REASON_DEFAULT_M = "no-match-m-allow"
REASON_DEFAULT_SU = "no-match-su-deny"
REASON_PARTIAL = "partial-match-deny"
REASON_M_UNLOCKED = "match-m-unlocked-allow"
REASON_PERM_ALLOW = "match-perm-allow"
REASON_PERM_DENY = "match-perm-deny"


def _decide(cfg: int, priv: int, need: int, legalize: bool,
            index: int) -> PmpResult:
    if legalize:
        cfg = pmpcfg_legalize(cfg)
    if priv == PRIV_M and not cfg & PMP_L:
        return PmpResult(True, index, REASON_M_UNLOCKED)
    if cfg & need:
        return PmpResult(True, index, REASON_PERM_ALLOW)
    return PmpResult(False, index, REASON_PERM_DENY)


def _default(n_entries: int, priv: int) -> PmpResult:
    if n_entries == 0:
        return PmpResult(True, None, REASON_NO_PMP)
    if priv == PRIV_M:
        return PmpResult(True, None, REASON_DEFAULT_M)
    return PmpResult(False, None, REASON_DEFAULT_SU)


def _check_access(addr: int, size: int) -> None:
    if isinstance(addr, bool) or not isinstance(addr, int) or addr < 0:
        raise ValueError("address must be a non-negative int: %r" % (addr,))
    if isinstance(size, bool) or not isinstance(size, int) or size <= 0:
        raise ValueError("access size must be a positive int: %r" % (size,))


def pmp_explain(pmpcfg_bytes: Sequence[int], pmpaddr_list: Sequence[int],
                addr: int, size: int, priv: Union[int, str],
                access_type: Union[int, str], *,
                pmpaddr_bits: int = PMPADDR_BITS_RV64,
                legalize: bool = True) -> PmpResult:
    """Evaluate a PMP check and return a :class:`PmpResult`.

    The lowest-numbered entry that matches *any* byte of [addr, addr + size)
    decides the access.  If it does not match *all* bytes the access fails,
    irrespective of L/R/W/X.  If it matches all bytes, M-mode succeeds when
    L=0, otherwise R/W/X decide.  If no entry matches, M-mode succeeds and
    S/U-mode fails (unless no PMP entry is implemented at all).
    """
    _check_pmp_state(pmpcfg_bytes, pmpaddr_list, pmpaddr_bits)
    _check_access(addr, size)
    mode = _norm_priv(priv)
    need = _norm_access(access_type)
    end = addr + size
    for index in range(len(pmpcfg_bytes)):
        rng = pmp_entry_range(pmpcfg_bytes, pmpaddr_list, index, pmpaddr_bits)
        if rng is None:
            continue
        lo, hi = rng
        if addr < hi and lo < end:
            if lo <= addr and end <= hi:
                return _decide(pmpcfg_bytes[index], mode, need, legalize, index)
            return PmpResult(False, index, REASON_PARTIAL)
    return _default(len(pmpcfg_bytes), mode)


def pmp_check(pmpcfg_bytes: Sequence[int], pmpaddr_list: Sequence[int],
              addr: int, size: int, priv: Union[int, str],
              access_type: Union[int, str], *,
              pmpaddr_bits: int = PMPADDR_BITS_RV64,
              legalize: bool = True) -> bool:
    """Return True if the access is permitted by PMP.

    pmpcfg_bytes : one 8-bit pmpNcfg value per entry (e.g. 16 or 32 entries)
    pmpaddr_list : one pmpaddrN register value per entry (address >> 2 form)
    addr, size   : byte address and access width in bytes
    priv         : 'M'/'S'/'U' (also 'HS'/'VS'/'VU') or 3/1/0
    access_type  : 'R'/'W'/'X' (also 'read'/'write'/'exec') or PMP_R/W/X
    """
    return pmp_explain(pmpcfg_bytes, pmpaddr_list, addr, size, priv,
                       access_type, pmpaddr_bits=pmpaddr_bits,
                       legalize=legalize).allowed


def _byte_matches(pmpcfg_bytes: Sequence[int], pmpaddr_list: Sequence[int],
                  index: int, byte_addr: int, pmpaddr_bits: int) -> bool:
    """Comparator-style per-byte match, independent of pmp_entry_range."""
    mask = (1 << pmpaddr_bits) - 1
    mode = pmpcfg_mode(pmpcfg_bytes[index])
    word = byte_addr >> 2
    value = pmpaddr_list[index] & mask
    if mode == PMP_A_OFF:
        return False
    if mode == PMP_A_TOR:
        lower = pmpaddr_list[index - 1] & mask if index > 0 else 0
        return lower <= word < value
    if mode == PMP_A_NA4:
        return word == value
    ones = _trailing_ones(value, pmpaddr_bits)
    cmp_mask = ~((1 << (ones + 1)) - 1)
    return (word & cmp_mask) == (value & cmp_mask)


def pmp_check_bytewise(pmpcfg_bytes: Sequence[int],
                       pmpaddr_list: Sequence[int], addr: int, size: int,
                       priv: Union[int, str], access_type: Union[int, str], *,
                       pmpaddr_bits: int = PMPADDR_BITS_RV64,
                       legalize: bool = True) -> PmpResult:
    """Reference model that checks every byte of the access individually."""
    _check_pmp_state(pmpcfg_bytes, pmpaddr_list, pmpaddr_bits)
    _check_access(addr, size)
    mode = _norm_priv(priv)
    need = _norm_access(access_type)
    n_entries = len(pmpcfg_bytes)
    first: Optional[int] = None
    for byte_addr in range(addr, addr + size):
        for index in range(n_entries):
            if first is not None and index >= first:
                break
            if _byte_matches(pmpcfg_bytes, pmpaddr_list, index, byte_addr,
                             pmpaddr_bits):
                first = index
                break
    if first is None:
        return _default(n_entries, mode)
    for byte_addr in range(addr, addr + size):
        if not _byte_matches(pmpcfg_bytes, pmpaddr_list, first, byte_addr,
                             pmpaddr_bits):
            return PmpResult(False, first, REASON_PARTIAL)
    return _decide(pmpcfg_bytes[first], mode, need, legalize, first)


# ---------------------------------------------------------------------------
# pmpcfg register packing
# ---------------------------------------------------------------------------

def pmpcfg_csr_for_entry(index: int, xlen: int = 64) -> Tuple[int, int]:
    """Return (pmpcfg CSR address, byte lane) holding entry ``index``."""
    if not 0 <= index < PMP_MAX_ENTRIES:
        raise ValueError("PMP entry index out of range: %r" % (index,))
    if xlen == 32:
        return CSR_PMPCFG_BASE + index // 4, index % 4
    if xlen == 64:
        return CSR_PMPCFG_BASE + 2 * (index // 8), index % 8
    raise ValueError("xlen must be 32 or 64: %r" % (xlen,))


def pmpcfg_pack(pmpcfg_bytes: Sequence[int], xlen: int = 64) -> Dict[int, int]:
    """Pack per-entry cfg bytes into {pmpcfg CSR address: register value}."""
    regs: Dict[int, int] = {}
    for index, value in enumerate(pmpcfg_bytes):
        if not 0 <= value <= 0xFF:
            raise ValueError("pmpcfg byte out of range: %r" % (value,))
        addr, lane = pmpcfg_csr_for_entry(index, xlen)
        regs[addr] = regs.get(addr, 0) | (value << (8 * lane))
    return regs


def pmpcfg_unpack(regs: Dict[int, int], n_entries: int,
                  xlen: int = 64) -> List[int]:
    """Inverse of :func:`pmpcfg_pack`."""
    out: List[int] = []
    for index in range(n_entries):
        addr, lane = pmpcfg_csr_for_entry(index, xlen)
        out.append((regs.get(addr, 0) >> (8 * lane)) & 0xFF)
    return out


# ---------------------------------------------------------------------------
# Self-test
# ---------------------------------------------------------------------------

class _Harness:
    def __init__(self) -> None:
        self.total = 0
        self.failed: List[str] = []
        self.section_name = ""
        self.section_count = 0

    def section(self, name: str) -> None:
        self._flush()
        self.section_name = name
        self.section_count = 0

    def _flush(self) -> None:
        if self.section_name:
            print("  [%-44s] %5d checks" % (self.section_name, self.section_count))

    def check(self, name: str, cond: bool, detail: str = "") -> None:
        self.total += 1
        self.section_count += 1
        if not cond:
            msg = "%s: %s" % (self.section_name, name)
            if detail:
                msg += " (" + detail + ")"
            self.failed.append(msg)
            print("FAIL " + msg)

    def eq(self, name: str, got: object, exp: object) -> None:
        def fmt(v: object) -> str:
            return "0x%08X" % v if isinstance(v, int) and not isinstance(v, bool) \
                else repr(v)
        self.check(name, got == exp, "got %s, expected %s" % (fmt(got), fmt(exp)))

    def raises(self, name: str, exc: type, func, *args, **kwargs) -> None:
        try:
            func(*args, **kwargs)
        except exc:
            self.check(name, True)
            return
        except Exception as err:  # pragma: no cover - reported as failure
            self.check(name, False, "raised %r" % (err,))
            return
        self.check(name, False, "no exception raised")


def _blank(n: int) -> Tuple[List[int], List[int]]:
    return [0] * n, [0] * n


# Golden instruction words (standard assembler output).
_GOLDEN_ENCODINGS: Tuple[Tuple[str, int, int], ...] = (
    ("ecall", ecall(), 0x00000073),
    ("ebreak", ebreak(), 0x00100073),
    ("mret", mret(), 0x30200073),
    ("sret", sret(), 0x10200073),
    ("wfi", wfi(), 0x10500073),
    ("sfence.vma", sfence_vma(), 0x12000073),
    ("sfence.vma a0", sfence_vma("a0"), 0x12050073),
    ("sfence.vma a0,a1", sfence_vma("a0", "a1"), 0x12B50073),
    ("sinval.vma", sinval_vma(), 0x16000073),
    ("sinval.vma a0,a1", sinval_vma("a0", "a1"), 0x16B50073),
    ("hfence.vvma", hfence_vvma(), 0x22000073),
    ("hfence.vvma a0,a1", hfence_vvma("a0", "a1"), 0x22B50073),
    ("hfence.gvma", hfence_gvma(), 0x62000073),
    ("hfence.gvma a0,a1", hfence_gvma("a0", "a1"), 0x62B50073),
    ("csrr a0,mhartid", csrr("a0", CSR_MHARTID), 0xF1402573),
    ("csrr a0,mvendorid", csrr("a0", "mvendorid"), 0xF1102573),
    ("csrrw a0,mscratch,a0", csrrw("a0", CSR_MSCRATCH, "a0"), 0x34051573),
    ("csrw mtvec,t0", csrw(CSR_MTVEC, "t0"), 0x30529073),
    ("csrs mstatus,t0", csrs(CSR_MSTATUS, "t0"), 0x3002A073),
    ("csrc mstatus,t0", csrc(CSR_MSTATUS, "t0"), 0x3002B073),
    ("csrsi mstatus,8", csrsi(CSR_MSTATUS, 8), 0x30046073),
    ("csrci mstatus,8", csrci(CSR_MSTATUS, 8), 0x30047073),
    ("csrwi mie,0", csrwi(CSR_MIE, 0), 0x30405073),
    ("csrrwi a0,mscratch,31", csrrwi("a0", CSR_MSCRATCH, 31), 0x340FD573),
    ("csrrsi a1,sstatus,2", csrrsi("a1", CSR_SSTATUS, 2), 0x100165F3),
    ("csrrci a2,sie,1", csrrci("a2", CSR_SIE, 1), 0x1040F673),
    ("csrr a0,misa", csrrs("a0", CSR_MISA, "zero"), 0x30102573),
    ("csrrc t1,mip,t2", csrrc("t1", CSR_MIP, "t2"), 0x3443B373),
    ("csrw satp,a0", csrw(CSR_SATP, "a0"), 0x18051073),
    ("csrw mepc,a0", csrw("mepc", "a0"), 0x34151073),
    ("csrr a0,mcause", csrr("a0", CSR_MCAUSE), 0x34202573),
    ("csrw medeleg,a0", csrw(CSR_MEDELEG, "a0"), 0x30251073),
    ("csrw mideleg,a0", csrw(CSR_MIDELEG, "a0"), 0x30351073),
    ("csrw mcounteren,a0", csrw(CSR_MCOUNTEREN, "a0"), 0x30651073),
    ("csrw menvcfg,a0", csrw(CSR_MENVCFG, "a0"), 0x30A51073),
    ("csrr a0,mtval", csrr("a0", CSR_MTVAL), 0x34302573),
    ("csrr a0,mcycle", csrr("a0", CSR_MCYCLE), 0xB0002573),
    ("csrr a0,minstret", csrr("a0", CSR_MINSTRET), 0xB0202573),
    ("csrw stvec,a0", csrw(CSR_STVEC, "a0"), 0x10551073),
    ("csrw sscratch,a0", csrw(CSR_SSCRATCH, "a0"), 0x14051073),
    ("csrr a0,scause", csrr("a0", CSR_SCAUSE), 0x14202573),
    ("csrr a0,stimecmp", csrr("a0", CSR_STIMECMP), 0x14D02573),
    ("csrw senvcfg,a0", csrw(CSR_SENVCFG, "a0"), 0x10A51073),
    ("csrr a0,hstatus", csrr("a0", CSR_HSTATUS), 0x60002573),
    ("csrw hedeleg,a0", csrw(CSR_HEDELEG, "a0"), 0x60251073),
    ("csrw hgatp,a0", csrw(CSR_HGATP, "a0"), 0x68051073),
    ("csrr a0,htinst", csrr("a0", CSR_HTINST), 0x64A02573),
    ("csrw hvip,a0", csrw(CSR_HVIP, "a0"), 0x64551073),
    ("csrw vsatp,a0", csrw(CSR_VSATP, "a0"), 0x28051073),
    ("csrw vstvec,a0", csrw(CSR_VSTVEC, "a0"), 0x20551073),
    ("csrw pmpcfg0,a0", csrw(CSR_PMPCFG0, "a0"), 0x3A051073),
    ("csrw pmpcfg2,a0", csrw(CSR_PMPCFG2, "a0"), 0x3A251073),
    ("csrw pmpcfg4,a0", csrw(CSR_PMPCFG4, "a0"), 0x3A451073),
    ("csrw pmpcfg6,a0", csrw(CSR_PMPCFG6, "a0"), 0x3A651073),
    ("csrw pmpaddr0,a0", csrw(CSR_PMPADDR0, "a0"), 0x3B051073),
    ("csrw pmpaddr15,a0", csrw(CSR_PMPADDR15, "a0"), 0x3BF51073),
    ("csrw pmpaddr16,a0", csrw(CSR_PMPADDR16, "a0"), 0x3C051073),
    ("csrw pmpaddr31,a0", csrw(CSR_PMPADDR31, "a0"), 0x3CF51073),
)

# Independent golden CSR address table (from the privileged specification).
_GOLDEN_CSR: Dict[str, int] = {
    "mvendorid": 0xF11, "marchid": 0xF12, "mimpid": 0xF13, "mhartid": 0xF14,
    "mstatus": 0x300, "misa": 0x301, "medeleg": 0x302, "mideleg": 0x303,
    "mie": 0x304, "mtvec": 0x305, "mcounteren": 0x306, "menvcfg": 0x30A,
    "mscratch": 0x340, "mepc": 0x341, "mcause": 0x342, "mtval": 0x343,
    "mip": 0x344, "mcycle": 0xB00, "minstret": 0xB02,
    "sstatus": 0x100, "sie": 0x104, "stvec": 0x105, "scounteren": 0x106,
    "senvcfg": 0x10A, "sscratch": 0x140, "sepc": 0x141, "scause": 0x142,
    "stval": 0x143, "sip": 0x144, "stimecmp": 0x14D, "satp": 0x180,
    "hstatus": 0x600, "hedeleg": 0x602, "hideleg": 0x603, "hie": 0x604,
    "hcounteren": 0x606, "htval": 0x643, "hip": 0x644, "hvip": 0x645,
    "htinst": 0x64A, "hgatp": 0x680,
    "vsstatus": 0x200, "vsie": 0x204, "vstvec": 0x205, "vsscratch": 0x240,
    "vsepc": 0x241, "vscause": 0x242, "vstval": 0x243, "vsip": 0x244,
    "vsatp": 0x280,
    "pmpcfg0": 0x3A0, "pmpcfg2": 0x3A2, "pmpcfg4": 0x3A4, "pmpcfg6": 0x3A6,
}


def _test_encodings(h: _Harness) -> None:
    h.section("encoding: golden words")
    for name, got, exp in _GOLDEN_ENCODINGS:
        h.eq(name, got, exp)
    h.eq("le bytes ecall", to_le_bytes(ecall()), b"\x73\x00\x00\x00")
    h.eq("le bytes mret", to_le_bytes(mret()), b"\x73\x00\x20\x30")

    h.section("encoding: pseudo equivalence")
    for name, addr in sorted(CSR_ADDR.items()):
        for r in (1, 10, 31):
            h.eq("csrr %s x%d" % (name, r), csrr(r, name), csrrs(r, addr, 0))
            h.eq("csrw %s x%d" % (name, r), csrw(name, r), csrrw(0, addr, r))
            h.eq("csrs %s x%d" % (name, r), csrs(name, r), csrrs(0, addr, r))
            h.eq("csrc %s x%d" % (name, r), csrc(name, r), csrrc(0, addr, r))
            h.eq("csrwi %s %d" % (name, r), csrwi(name, r), csrrwi(0, addr, r))
            h.eq("csrsi %s %d" % (name, r), csrsi(name, r), csrrsi(0, addr, r))
            h.eq("csrci %s %d" % (name, r), csrci(name, r), csrrci(0, addr, r))

    h.section("encoding: field placement")
    encoders = ((csrrw, 1, False), (csrrs, 2, False), (csrrc, 3, False),
                (csrrwi, 5, True), (csrrsi, 6, True), (csrrci, 7, True))
    for func, funct3, is_imm in encoders:
        name = func.__name__
        for rd_v, csr_v, src in ((0, 0, 0), (5, CSR_MSTATUS, 17),
                                 (31, 0xFFF, 31), (10, CSR_SATP, 1)):
            word = func(rd_v, csr_v, src)
            h.eq("%s opcode" % name, word & 0x7F, OPCODE_SYSTEM)
            h.eq("%s rd" % name, (word >> 7) & 0x1F, rd_v)
            h.eq("%s funct3" % name, (word >> 12) & 0x7, funct3)
            h.eq("%s rs1/uimm" % name, (word >> 15) & 0x1F, src)
            h.eq("%s csr" % name, (word >> 20) & 0xFFF, csr_v)
        for bit in range(5):
            h.eq("%s rd bit%d" % (name, bit),
                 func(0, 0, 0) ^ func(1 << bit, 0, 0), 1 << (7 + bit))
            h.eq("%s src bit%d" % (name, bit),
                 func(0, 0, 0) ^ func(0, 0, 1 << bit), 1 << (15 + bit))
        for bit in range(12):
            h.eq("%s csr bit%d" % (name, bit),
                 func(0, 0, 0) ^ func(0, 1 << bit, 0), 1 << (20 + bit))
        h.check("%s imm flag" % name, ((func(0, 0, 0) >> 14) & 1) == is_imm)
    for func, funct7 in ((sfence_vma, 0x09), (sinval_vma, 0x0B),
                         (hfence_vvma, 0x11), (hfence_gvma, 0x31)):
        name = func.__name__
        for rs1_v in range(32):
            for rs2_v in (0, 1, 17, 31):
                word = func(rs1_v, rs2_v)
                h.check("%s x%d,x%d" % (name, rs1_v, rs2_v),
                        word == ((funct7 << 25) | (rs2_v << 20) |
                                 (rs1_v << 15) | 0x73))
        h.eq("%s rd/funct3 zero" % name, func(31, 31) & 0x7F80, 0)

    h.section("encoding: register names")
    for idx, abi in enumerate(ABI_NAMES):
        h.eq("abi %s" % abi, reg(abi), idx)
        h.eq("x%d" % idx, reg("x%d" % idx), idx)
        h.eq("upper %s" % abi, reg(abi.upper()), idx)
    h.eq("fp alias", reg("fp"), 8)

    h.section("encoding: negative mutations")
    golden = {name: exp for name, _, exp in _GOLDEN_ENCODINGS}
    h.check("mret != sret", mret() != golden["sret"])
    h.check("wfi != sret", wfi() != golden["sret"])
    h.check("ecall != ebreak", ecall() != golden["ebreak"])
    h.check("hfence.vvma != hfence.gvma", hfence_vvma() != golden["hfence.gvma"])
    h.check("sfence != sinval", sfence_vma() != golden["sinval.vma"])
    h.check("sfence rs swap", sfence_vma("a1", "a0") != golden["sfence.vma a0,a1"])
    h.check("csrrs != csrrc", csrrs(0, CSR_MSTATUS, "t0") != golden["csrc mstatus,t0"])
    h.check("csrsi != csrci", csrsi(CSR_MSTATUS, 8) != golden["csrci mstatus,8"])
    h.check("csrw reg/imm differ", csrw(CSR_MIE, 0) != golden["csrwi mie,0"])
    h.check("mepc != sepc", csrw(CSR_SEPC, "a0") != golden["csrw mepc,a0"])
    h.check("satp != vsatp", csrw(CSR_SATP, "a0") != golden["csrw vsatp,a0"])
    h.check("pmpcfg0 != pmpcfg2", csrw(CSR_PMPCFG2, "a0") != golden["csrw pmpcfg0,a0"])
    words = [exp for _, _, exp in _GOLDEN_ENCODINGS]
    h.eq("golden words distinct", len(set(words)), len(words))
    for name, got, exp in _GOLDEN_ENCODINGS:
        for bit in (7, 12, 15, 20, 25, 31):
            mutant = exp ^ (1 << bit)
            h.check("%s bit%d mutant rejected" % (name, bit), got != mutant)

    h.section("encoding: invalid operands")
    h.raises("rd 32", ValueError, csrrw, 32, CSR_MSTATUS, 0)
    h.raises("rs1 -1", ValueError, csrrs, 0, CSR_MSTATUS, -1)
    h.raises("bad reg name", ValueError, csrw, CSR_MSTATUS, "x32")
    h.raises("bool reg", TypeError, csrw, CSR_MSTATUS, True)
    h.raises("float reg", TypeError, csrw, CSR_MSTATUS, 1.0)
    h.raises("csr 0x1000", ValueError, csrr, "a0", 0x1000)
    h.raises("csr -1", ValueError, csrr, "a0", -1)
    h.raises("bad csr name", ValueError, csrr, "a0", "mfoo")
    h.raises("uimm 32", ValueError, csrrwi, 0, CSR_MSTATUS, 32)
    h.raises("uimm -1", ValueError, csrsi, CSR_MSTATUS, -1)
    h.raises("uimm reg name", TypeError, csrci, CSR_MSTATUS, "a0")
    h.raises("sfence rs2 32", ValueError, sfence_vma, 0, 32)
    h.raises("pmpcfg_csr 16", ValueError, pmpcfg_csr, 16)
    h.raises("pmpaddr_csr 64", ValueError, pmpaddr_csr, 64)


def _test_csr_constants(h: _Harness) -> None:
    h.section("csr: address constants")
    for name, exp in sorted(_GOLDEN_CSR.items()):
        h.eq("CSR_ADDR[%s]" % name, CSR_ADDR.get(name), exp)
        h.eq("CSR_%s" % name.upper(), globals().get("CSR_" + name.upper()), exp)
        h.eq("csr(%r)" % name, csr(name), exp)
    for k in range(32):
        h.eq("pmpaddr%d" % k, globals()["CSR_PMPADDR%d" % k], 0x3B0 + k)
        h.eq("pmpaddr_csr(%d)" % k, pmpaddr_csr(k), 0x3B0 + k)
        h.eq("csr(pmpaddr%d)" % k, csr("pmpaddr%d" % k), 0x3B0 + k)
    for k in range(8):
        h.eq("pmpcfg%d" % k, globals()["CSR_PMPCFG%d" % k], 0x3A0 + k)
        h.eq("pmpcfg_csr(%d)" % k, pmpcfg_csr(k), 0x3A0 + k)

    h.section("csr: privilege/access structure")
    h.eq("unique addresses", len(set(CSR_ADDR.values())), len(CSR_ADDR))
    read_only = {"mvendorid", "marchid", "mimpid", "mhartid"}
    for name, addr in sorted(CSR_ADDR.items()):
        if name.startswith(("m", "pmp")):
            level = 3
        elif name.startswith(("h", "vs")):
            level = 2
        else:
            level = 1
        h.eq("%s level bits" % name, (addr >> 8) & 3, level)
        h.check("%s read-only bits" % name,
                ((addr >> 10) == 3) == (name in read_only))
        h.eq("%s name roundtrip" % name, CSR_NAME[addr], name)
    for s_name, vs_name in (("sstatus", "vsstatus"), ("sie", "vsie"),
                            ("stvec", "vstvec"), ("sscratch", "vsscratch"),
                            ("sepc", "vsepc"), ("scause", "vscause"),
                            ("stval", "vstval"), ("sip", "vsip"),
                            ("satp", "vsatp")):
        h.eq("%s -> %s offset" % (s_name, vs_name),
             CSR_ADDR[vs_name] - CSR_ADDR[s_name], 0x100)


def _test_pmp_helpers(h: _Harness) -> None:
    h.section("pmp: cfg / address helpers")
    h.eq("cfg OFF", pmpcfg_byte(), 0x00)
    h.eq("cfg TOR R", pmpcfg_byte("TOR", r=True), 0x09)
    h.eq("cfg NA4 RW", pmpcfg_byte(PMP_A_NA4, r=True, w=True), 0x13)
    h.eq("cfg NAPOT RWX", pmpcfg_byte("napot", True, True, True), 0x1F)
    h.eq("cfg NAPOT RWX L", pmpcfg_byte("NAPOT", True, True, True, True), 0x9F)
    h.raises("cfg bad A", ValueError, pmpcfg_byte, 4)
    h.raises("cfg bad A name", ValueError, pmpcfg_byte, "NA8")
    for cfg in range(256):
        legal = pmpcfg_legalize(cfg)
        h.check("legalize 0x%02X reserved" % cfg, legal & PMP_RESERVED_MASK == 0)
        h.check("legalize 0x%02X no W-only" % cfg,
                not (legal & PMP_W and not legal & PMP_R))
        h.eq("legalize 0x%02X keeps L/A/X/R" % cfg, legal & 0x9D, cfg & 0x9D)
        h.eq("legalize 0x%02X idempotent" % cfg, pmpcfg_legalize(legal), legal)
    h.eq("legalize W-only", pmpcfg_legalize(0x1A), 0x18)
    h.eq("legalize WX-only", pmpcfg_legalize(0x1E), 0x1C)
    h.eq("legalize RW kept", pmpcfg_legalize(0x1B), 0x1B)
    h.raises("legalize 256", ValueError, pmpcfg_legalize, 256)

    h.eq("napot 0x80000000/4K", pmp_napot_encode(0x80000000, 0x1000), 0x200001FF)
    h.eq("napot 0/8", pmp_napot_encode(0, 8), 0x0)
    h.eq("napot 0x100/8", pmp_napot_encode(0x100, 8), 0x40)
    h.eq("napot 0x100/16", pmp_napot_encode(0x100, 16), 0x41)
    h.eq("na4 0x3000", pmp_na4_encode(0x3000), 0xC00)
    h.eq("tor 0x2000", pmp_tor_encode(0x2000), 0x800)
    h.raises("napot size 4", ValueError, pmp_napot_encode, 0, 4)
    h.raises("napot size 24", ValueError, pmp_napot_encode, 0, 24)
    h.raises("napot misaligned", ValueError, pmp_napot_encode, 0x1008, 16)
    h.raises("na4 misaligned", ValueError, pmp_na4_encode, 0x1002)
    h.raises("tor misaligned", ValueError, pmp_tor_encode, 0x1001)
    for shift in range(3, 40):
        size = 1 << shift
        for base in (0, size, 7 * size, 0x123 * size):
            h.eq("napot roundtrip %#x/%#x" % (base, size),
                 pmp_napot_decode(pmp_napot_encode(base, size)), (base, size))
    h.eq("napot all ones RV64",
         pmp_napot_decode((1 << 54) - 1, PMPADDR_BITS_RV64), (0, 1 << 57))
    h.eq("napot all ones RV32",
         pmp_napot_decode(0xFFFFFFFF, PMPADDR_BITS_RV32), (0, 1 << 35))
    h.eq("napot 0x7FFFFFFF RV32",
         pmp_napot_decode(0x7FFFFFFF, PMPADDR_BITS_RV32), (0, 1 << 34))
    h.eq("napot masked RV32",
         pmp_napot_decode((1 << 40) | 0x41, PMPADDR_BITS_RV32), (0x100, 16))

    h.section("pmp: cfg register packing")
    cfgs16 = list(range(1, 17))
    regs32 = pmpcfg_pack(cfgs16, 32)
    h.eq("rv32 16e keys", sorted(regs32), [0x3A0, 0x3A1, 0x3A2, 0x3A3])
    h.eq("rv32 pmpcfg0", regs32[0x3A0], 0x04030201)
    h.eq("rv32 pmpcfg3", regs32[0x3A3], 0x100F0E0D)
    regs64 = pmpcfg_pack(cfgs16, 64)
    h.eq("rv64 16e keys", sorted(regs64), [CSR_PMPCFG0, CSR_PMPCFG2])
    h.eq("rv64 pmpcfg0", regs64[CSR_PMPCFG0], 0x0807060504030201)
    h.eq("rv64 pmpcfg2", regs64[CSR_PMPCFG2], 0x100F0E0D0C0B0A09)
    cfgs32 = [(i * 37 + 5) & 0xFF for i in range(32)]
    h.eq("rv64 32e keys", sorted(pmpcfg_pack(cfgs32, 64)),
         [CSR_PMPCFG0, CSR_PMPCFG2, CSR_PMPCFG4, CSR_PMPCFG6])
    h.eq("rv32 32e keys", sorted(pmpcfg_pack(cfgs32, 32)),
         list(range(CSR_PMPCFG0, CSR_PMPCFG7 + 1)))
    for xlen in (32, 64):
        for cfgs in (cfgs16, cfgs32):
            h.eq("unpack rv%d %de" % (xlen, len(cfgs)),
                 pmpcfg_unpack(pmpcfg_pack(cfgs, xlen), len(cfgs), xlen), cfgs)
    h.eq("entry31 rv64", pmpcfg_csr_for_entry(31, 64), (CSR_PMPCFG6, 7))
    h.eq("entry31 rv32", pmpcfg_csr_for_entry(31, 32), (CSR_PMPCFG7, 3))
    h.raises("bad xlen", ValueError, pmpcfg_csr_for_entry, 0, 128)


def _both(h: _Harness, name: str, cfgs: Sequence[int], addrs: Sequence[int],
          addr: int, size: int, priv: Union[int, str], acc: Union[int, str],
          exp: bool, exp_index: object = "any", **kwargs) -> None:
    """Check the interval model and the bytewise model agree with ``exp``."""
    res = pmp_explain(cfgs, addrs, addr, size, priv, acc, **kwargs)
    ref = pmp_check_bytewise(cfgs, addrs, addr, size, priv, acc, **kwargs)
    h.eq(name, res.allowed, exp)
    h.eq(name + " [bytewise]", ref.allowed, exp)
    h.eq(name + " [pmp_check]",
         pmp_check(cfgs, addrs, addr, size, priv, acc, **kwargs), exp)
    h.eq(name + " [index agree]", res.index, ref.index)
    if exp_index != "any":
        h.eq(name + " [index]", res.index, exp_index)


def _test_pmp_scenarios(h: _Harness) -> None:
    h.section("pmp: OFF / no entries")
    for n in (16, 32):
        cfgs, addrs = _blank(n)
        for acc in "RWX":
            _both(h, "%de all-OFF M %s" % (n, acc), cfgs, addrs, 0x1000, 4, "M", acc, True)
            _both(h, "%de all-OFF S %s" % (n, acc), cfgs, addrs, 0x1000, 4, "S", acc, False)
            _both(h, "%de all-OFF U %s" % (n, acc), cfgs, addrs, 0x1000, 4, "U", acc, False)
        addrs = [0xFFFFFFFF] * n
        _both(h, "%de OFF ignores addr" % n, cfgs, addrs, 0x0, 8, "S", "R", False, None)
    _both(h, "0 entries S allowed", [], [], 0x1000, 4, "S", "W", True, None)
    _both(h, "0 entries U allowed", [], [], 0x1000, 4, "U", "X", True, None)
    h.eq("0 entries reason", pmp_explain([], [], 0, 4, "U", "R").reason, REASON_NO_PMP)

    h.section("pmp: TOR")
    cfgs, addrs = _blank(16)
    cfgs[0] = pmpcfg_byte("TOR", r=True)
    addrs[0] = pmp_tor_encode(0x1000)
    cfgs[1] = pmpcfg_byte("TOR", r=True, w=True)
    addrs[1] = pmp_tor_encode(0x2000)
    _both(h, "tor0 S R 0x0", cfgs, addrs, 0x0, 4, "S", "R", True, 0)
    _both(h, "tor0 S W 0x0", cfgs, addrs, 0x0, 4, "S", "W", False, 0)
    _both(h, "tor0 S X 0x0", cfgs, addrs, 0x0, 4, "S", "X", False, 0)
    _both(h, "tor0 last word R", cfgs, addrs, 0xFFC, 4, "S", "R", True, 0)
    _both(h, "tor0 last byte R", cfgs, addrs, 0xFFF, 1, "U", "R", True, 0)
    _both(h, "tor0->1 cross R deny", cfgs, addrs, 0xFFE, 4, "S", "R", False, 0)
    _both(h, "tor0->1 cross M deny", cfgs, addrs, 0xFFE, 4, "M", "R", False, 0)
    _both(h, "tor0->1 cross 8B M deny", cfgs, addrs, 0xFFC, 8, "M", "W", False, 0)
    _both(h, "tor1 first word W", cfgs, addrs, 0x1000, 4, "S", "W", True, 1)
    _both(h, "tor1 last dword W", cfgs, addrs, 0x1FF8, 8, "U", "W", True, 1)
    _both(h, "tor1 cross end deny", cfgs, addrs, 0x1FFE, 4, "S", "W", False, 1)
    _both(h, "tor1 cross end M deny", cfgs, addrs, 0x1FFC, 8, "M", "R", False, 1)
    _both(h, "above tor S deny", cfgs, addrs, 0x2000, 4, "S", "R", False, None)
    _both(h, "above tor M allow", cfgs, addrs, 0x2000, 4, "M", "R", True, None)
    h.eq("tor cross reason",
         pmp_explain(cfgs, addrs, 0xFFE, 4, "S", "R").reason, REASON_PARTIAL)
    h.eq("tor0 range", pmp_entry_range(cfgs, addrs, 0), (0, 0x1000))
    h.eq("tor1 range", pmp_entry_range(cfgs, addrs, 1), (0x1000, 0x2000))
    cfgs[2] = pmpcfg_byte("TOR", r=True, w=True, x=True)
    addrs[2] = pmp_tor_encode(0x1800)
    h.eq("tor empty (hi<lo) range", pmp_entry_range(cfgs, addrs, 2), None)
    _both(h, "tor empty never matches", cfgs, addrs, 0x2000, 4, "S", "X", False, None)
    addrs[2] = addrs[1]
    h.eq("tor empty (hi==lo) range", pmp_entry_range(cfgs, addrs, 2), None)
    cfgs0, addrs0 = _blank(16)
    cfgs0[0] = pmpcfg_byte("TOR", r=True, w=True, x=True)
    _both(h, "tor0 top=0 empty", cfgs0, addrs0, 0x0, 4, "S", "R", False, None)
    cfgs0[4] = pmpcfg_byte("TOR", x=True)
    addrs0[3] = pmp_tor_encode(0x4000)   # entry 3 is OFF, still a lower bound
    addrs0[4] = pmp_tor_encode(0x5000)
    _both(h, "tor lower from OFF entry", cfgs0, addrs0, 0x4000, 4, "U", "X", True, 4)
    _both(h, "tor below OFF lower", cfgs0, addrs0, 0x3FFC, 4, "U", "X", False, None)
    _both(h, "tor straddle OFF lower", cfgs0, addrs0, 0x3FFE, 4, "U", "X", False, 4)

    h.section("pmp: NA4")
    cfgs, addrs = _blank(16)
    cfgs[3] = pmpcfg_byte("NA4", x=True)
    addrs[3] = pmp_na4_encode(0x3000)
    _both(h, "na4 X word", cfgs, addrs, 0x3000, 4, "U", "X", True, 3)
    _both(h, "na4 X halfword hi", cfgs, addrs, 0x3002, 2, "U", "X", True, 3)
    for off in range(4):
        _both(h, "na4 X byte %d" % off, cfgs, addrs, 0x3000 + off, 1, "U", "X", True, 3)
    _both(h, "na4 next word", cfgs, addrs, 0x3004, 4, "U", "X", False, None)
    _both(h, "na4 prev byte", cfgs, addrs, 0x2FFF, 1, "U", "X", False, None)
    _both(h, "na4 cross hi", cfgs, addrs, 0x3002, 4, "U", "X", False, 3)
    _both(h, "na4 cross lo", cfgs, addrs, 0x2FFE, 4, "U", "X", False, 3)
    _both(h, "na4 8B superset", cfgs, addrs, 0x3000, 8, "U", "X", False, 3)
    _both(h, "na4 16B superset M", cfgs, addrs, 0x2FF8, 16, "M", "X", False, 3)
    _both(h, "na4 R deny", cfgs, addrs, 0x3000, 4, "U", "R", False, 3)
    _both(h, "na4 W deny", cfgs, addrs, 0x3000, 4, "S", "W", False, 3)
    _both(h, "na4 M unlocked", cfgs, addrs, 0x3000, 4, "M", "W", True, 3)

    h.section("pmp: NAPOT")
    cfgs, addrs = _blank(16)
    cfgs[0] = pmpcfg_byte("NAPOT", True, True, True)
    addrs[0] = pmp_napot_encode(0x80000000, 0x1000)
    _both(h, "napot first", cfgs, addrs, 0x80000000, 8, "S", "W", True, 0)
    _both(h, "napot last byte", cfgs, addrs, 0x80000FFF, 1, "U", "X", True, 0)
    _both(h, "napot last dword", cfgs, addrs, 0x80000FF8, 8, "U", "R", True, 0)
    _both(h, "napot whole region", cfgs, addrs, 0x80000000, 0x1000, "U", "R", True, 0)
    _both(h, "napot cross end", cfgs, addrs, 0x80000FFC, 8, "S", "R", False, 0)
    _both(h, "napot cross start", cfgs, addrs, 0x7FFFFFFC, 8, "S", "R", False, 0)
    _both(h, "napot cross start M", cfgs, addrs, 0x7FFFFFFF, 2, "M", "R", False, 0)
    _both(h, "napot below", cfgs, addrs, 0x7FFFFFFF, 1, "S", "R", False, None)
    _both(h, "napot above", cfgs, addrs, 0x80001000, 4, "S", "R", False, None)
    _both(h, "napot superset", cfgs, addrs, 0x80000000, 0x1001, "S", "R", False, 0)
    cfgs[1] = pmpcfg_byte("NAPOT", r=True)
    addrs[1] = pmp_napot_encode(0x100, 8)
    for off in range(8):
        _both(h, "napot8 byte %d" % off, cfgs, addrs, 0x100 + off, 1, "U", "R", True, 1)
    _both(h, "napot8 byte 8", cfgs, addrs, 0x108, 1, "U", "R", False, None)
    _both(h, "napot8 byte -1", cfgs, addrs, 0xFF, 1, "U", "R", False, None)
    _both(h, "napot8 cross", cfgs, addrs, 0x104, 8, "U", "R", False, 1)
    full, faddr = _blank(16)
    full[7] = pmpcfg_byte("NAPOT", r=True, x=True)
    faddr[7] = (1 << 54) - 1
    _both(h, "napot full RV64 low", full, faddr, 0x0, 8, "U", "R", True, 7)
    _both(h, "napot full RV64 high", full, faddr, (1 << 56) - 8, 8, "U", "X", True, 7)
    _both(h, "napot full RV64 W deny", full, faddr, 0x1234, 4, "U", "W", False, 7)
    faddr[7] = 0xFFFFFFFF
    _both(h, "napot full RV32 high", full, faddr, (1 << 34) - 4, 4, "S", "R", True, 7,
          pmpaddr_bits=PMPADDR_BITS_RV32)
    _both(h, "napot 0xFFFFFFFF RV64 32GiB top", full, faddr, (1 << 35) - 4, 4,
          "S", "R", True, 7)
    _both(h, "napot 0xFFFFFFFF RV64 32GiB end", full, faddr, 1 << 35, 4, "S", "R",
          False, None)
    _both(h, "napot 0xFFFFFFFF RV64 32GiB cross", full, faddr, (1 << 35) - 4, 8,
          "S", "R", False, 7)
    m32, a32 = _blank(16)
    m32[0] = pmpcfg_byte("NA4", r=True)
    a32[0] = (1 << 32) | pmp_na4_encode(0x1000)
    _both(h, "rv32 masks upper pmpaddr", m32, a32, 0x1000, 4, "U", "R", True, 0,
          pmpaddr_bits=PMPADDR_BITS_RV32)
    _both(h, "rv64 keeps upper pmpaddr", m32, a32, 0x1000, 4, "U", "R", False, None)

    h.section("pmp: lock bit")
    cfgs, addrs = _blank(16)
    addrs[0] = pmp_napot_encode(0x0, 0x100)
    for perm in range(8):
        r, w, x = bool(perm & 1), bool(perm & 2), bool(perm & 4)
        for lock in (False, True):
            cfgs[0] = pmpcfg_byte("NAPOT", r, w, x, lock)
            legal = pmpcfg_legalize(cfgs[0])
            for acc, bit in (("R", PMP_R), ("W", PMP_W), ("X", PMP_X)):
                granted = bool(legal & bit)
                tag = "perm=%d L=%d %s" % (perm, lock, acc)
                _both(h, "M " + tag, cfgs, addrs, 0x10, 4, "M", acc,
                      granted if lock else True, 0)
                _both(h, "S " + tag, cfgs, addrs, 0x10, 4, "S", acc, granted, 0)
                _both(h, "U " + tag, cfgs, addrs, 0x10, 4, "U", acc, granted, 0)
    cfgs[0] = pmpcfg_byte("NAPOT", lock=True)
    h.eq("locked M reason", pmp_explain(cfgs, addrs, 0, 4, "M", "R").reason,
         REASON_PERM_DENY)
    cfgs[0] = pmpcfg_byte("NAPOT")
    h.eq("unlocked M reason", pmp_explain(cfgs, addrs, 0, 4, "M", "R").reason,
         REASON_M_UNLOCKED)
    cfgs[0] = pmpcfg_byte("OFF", lock=True)
    _both(h, "locked OFF no effect M", cfgs, addrs, 0x10, 4, "M", "W", True, None)
    _both(h, "locked OFF no effect S", cfgs, addrs, 0x10, 4, "S", "W", False, None)
    cfgs[0] = pmpcfg_byte("NAPOT", r=True, w=True, lock=True)
    _both(h, "locked partial M deny", cfgs, addrs, 0xFC, 8, "M", "R", False, 0)

    h.section("pmp: reserved R=0 W=1")
    cfgs, addrs = _blank(16)
    addrs[2] = pmp_na4_encode(0x500)
    cfgs[2] = pmpcfg_byte("NA4", w=True)
    _both(h, "W-only S write deny", cfgs, addrs, 0x500, 4, "S", "W", False, 2)
    _both(h, "W-only S read deny", cfgs, addrs, 0x500, 4, "S", "R", False, 2)
    _both(h, "W-only raw S write", cfgs, addrs, 0x500, 4, "S", "W", True, 2,
          legalize=False)
    cfgs[2] = pmpcfg_byte("NA4", w=True, x=True)
    _both(h, "WX-only exec allow", cfgs, addrs, 0x500, 4, "U", "X", True, 2)
    _both(h, "WX-only write deny", cfgs, addrs, 0x500, 4, "U", "W", False, 2)
    cfgs[2] = pmpcfg_byte("NA4", w=True, lock=True)
    _both(h, "W-only locked M write deny", cfgs, addrs, 0x500, 4, "M", "W", False, 2)
    cfgs[2] = pmpcfg_byte("NA4", w=True)
    _both(h, "W-only unlocked M write", cfgs, addrs, 0x500, 4, "M", "W", True, 2)
    cfgs[2] = pmpcfg_byte("NA4", r=True) | PMP_RESERVED_MASK
    _both(h, "reserved bits ignored", cfgs, addrs, 0x500, 4, "S", "R", True, 2)
    _both(h, "reserved bits no W", cfgs, addrs, 0x500, 4, "S", "W", False, 2)

    h.section("pmp: lowest-index priority")
    cfgs, addrs = _blank(16)
    cfgs[0] = pmpcfg_byte("NAPOT", r=True)
    addrs[0] = pmp_napot_encode(0x10000, 0x1000)
    cfgs[1] = pmpcfg_byte("NAPOT", True, True, True)
    addrs[1] = pmp_napot_encode(0x10000, 0x10000)
    _both(h, "low deny wins", cfgs, addrs, 0x10000, 4, "S", "W", False, 0)
    _both(h, "low allow wins", cfgs, addrs, 0x10000, 4, "S", "R", True, 0)
    _both(h, "outside low -> high", cfgs, addrs, 0x11000, 4, "S", "W", True, 1)
    _both(h, "cross low boundary", cfgs, addrs, 0x10FFC, 8, "S", "R", False, 0)
    swapped_c, swapped_a = cfgs[:], addrs[:]
    swapped_c[0], swapped_c[1] = cfgs[1], cfgs[0]
    swapped_a[0], swapped_a[1] = addrs[1], addrs[0]
    _both(h, "swapped high allow", swapped_c, swapped_a, 0x10000, 4, "S", "W", True, 0)
    _both(h, "swapped cross ok", swapped_c, swapped_a, 0x10FFC, 8, "S", "W", True, 0)
    cfgs, addrs = _blank(16)
    cfgs[0] = pmpcfg_byte("NA4", lock=True)
    addrs[0] = pmp_na4_encode(0x2000)
    cfgs[1] = pmpcfg_byte("NAPOT", True, True, True)
    addrs[1] = pmp_napot_encode(0x2000, 0x100)
    _both(h, "M locked low deny", cfgs, addrs, 0x2000, 4, "M", "R", False, 0)
    _both(h, "M next word high", cfgs, addrs, 0x2004, 4, "M", "R", True, 1)
    cfgs[0] = pmpcfg_byte("NA4")
    cfgs[1] = pmpcfg_byte("NAPOT", lock=True)
    _both(h, "M unlocked low allow", cfgs, addrs, 0x2000, 4, "M", "R", True, 0)
    _both(h, "M locked high deny", cfgs, addrs, 0x2004, 4, "M", "R", False, 1)
    # Lowest entry matching ANY byte decides, not the entry matching byte 0.
    cfgs, addrs = _blank(16)
    cfgs[5] = pmpcfg_byte("NA4", True, True, True)
    addrs[5] = pmp_na4_encode(0x1004)
    cfgs[9] = pmpcfg_byte("NAPOT", True, True, True)
    addrs[9] = pmp_napot_encode(0x1000, 0x10)
    _both(h, "any-byte low index partial", cfgs, addrs, 0x1000, 8, "S", "R", False, 5)
    _both(h, "any-byte low index partial M", cfgs, addrs, 0x1000, 8, "M", "R", False, 5)
    _both(h, "high only bytes", cfgs, addrs, 0x1000, 4, "S", "R", True, 9)
    _both(h, "low full bytes", cfgs, addrs, 0x1004, 4, "S", "R", True, 5)
    _both(h, "high tail bytes", cfgs, addrs, 0x1008, 8, "S", "R", True, 9)

    h.section("pmp: 16-entry configuration")
    cfgs, addrs = _blank(16)
    for i in range(16):
        cfgs[i] = pmpcfg_byte("NA4", r=bool(i & 1), w=bool(i & 1), x=bool(i & 2))
        addrs[i] = pmp_na4_encode(0x10000 + 0x10 * i)
    for i in range(16):
        base = 0x10000 + 0x10 * i
        _both(h, "16e entry%d R" % i, cfgs, addrs, base, 4, "U", "R", bool(i & 1), i)
        _both(h, "16e entry%d X" % i, cfgs, addrs, base, 4, "U", "X", bool(i & 2), i)
        _both(h, "16e gap%d" % i, cfgs, addrs, base + 4, 4, "U", "R", False, None)
        _both(h, "16e gap%d M" % i, cfgs, addrs, base + 4, 4, "M", "W", True, None)
        _both(h, "16e cross%d" % i, cfgs, addrs, base + 2, 4, "U", "R", False, i)
    cfgs, addrs = _blank(16)
    cfgs[15] = pmpcfg_byte("NAPOT", r=True, w=True)
    addrs[15] = pmp_napot_encode(0x4000, 0x100)
    _both(h, "16e only entry15 R", cfgs, addrs, 0x40F0, 16, "S", "R", True, 15)
    _both(h, "16e only entry15 X", cfgs, addrs, 0x40F0, 16, "S", "X", False, 15)
    _both(h, "16e entry15 cross", cfgs, addrs, 0x40F8, 16, "S", "R", False, 15)
    h.raises("length mismatch", ValueError, pmp_check, cfgs, addrs[:15], 0, 4, "S", "R")
    h.raises("cfg byte 256", ValueError, pmp_check, [256] + cfgs[1:], addrs, 0, 4, "S", "R")
    h.raises("negative pmpaddr", ValueError, pmp_check, cfgs, [-1] + addrs[1:], 0, 4, "S", "R")
    h.raises("65 entries", ValueError, pmp_check, [0] * 65, [0] * 65, 0, 4, "S", "R")
    h.raises("size 0", ValueError, pmp_check, cfgs, addrs, 0, 0, "S", "R")
    h.raises("negative addr", ValueError, pmp_check, cfgs, addrs, -4, 4, "S", "R")
    h.raises("priv 2", ValueError, pmp_check, cfgs, addrs, 0, 4, 2, "R")
    h.raises("priv name", ValueError, pmp_check, cfgs, addrs, 0, 4, "D", "R")
    h.raises("access name", ValueError, pmp_check, cfgs, addrs, 0, 4, "S", "Q")
    h.raises("access int", ValueError, pmp_check, cfgs, addrs, 0, 4, "S", 3)
    for alias, priv in (("HS", "S"), ("VS", "S"), ("VU", "U"), (3, "M"), (1, "S"), (0, "U")):
        for acc_alias, acc in (("read", "R"), ("store", "W"), ("fetch", "X"),
                               (PMP_R, "R"), (PMP_W, "W"), (PMP_X, "X")):
            h.eq("alias %s/%s" % (alias, acc_alias),
                 pmp_check(cfgs, addrs, 0x4000, 4, alias, acc_alias),
                 pmp_check(cfgs, addrs, 0x4000, 4, priv, acc))

    h.section("pmp: 32-entry configuration")
    cfgs, addrs = _blank(32)
    cfgs[31] = pmpcfg_byte("TOR", r=True, x=True)
    addrs[30] = pmp_tor_encode(0x9000)
    addrs[31] = pmp_tor_encode(0xA000)
    _both(h, "32e entry31 TOR R", cfgs, addrs, 0x9000, 8, "U", "R", True, 31)
    _both(h, "32e entry31 TOR W", cfgs, addrs, 0x9000, 8, "U", "W", False, 31)
    _both(h, "32e entry31 below", cfgs, addrs, 0x8FFC, 4, "U", "R", False, None)
    _both(h, "32e entry31 straddle", cfgs, addrs, 0x8FFC, 8, "U", "R", False, 31)
    _both(h, "32e entry31 top", cfgs, addrs, 0x9FFC, 4, "U", "X", True, 31)
    h.eq("16e truncation drops entry31",
         pmp_check(cfgs[:16], addrs[:16], 0x9000, 8, "U", "R"), False)
    cfgs, addrs = _blank(32)
    cfgs[16] = pmpcfg_byte("TOR", r=True, w=True)
    addrs[15] = pmp_tor_encode(0x7000)
    addrs[16] = pmp_tor_encode(0x7100)
    _both(h, "32e entry16 lower=pmpaddr15", cfgs, addrs, 0x7000, 4, "S", "W", True, 16)
    _both(h, "32e entry16 below", cfgs, addrs, 0x6FFC, 4, "S", "W", False, None)
    cfgs, addrs = _blank(32)
    for i in range(32):
        cfgs[i] = pmpcfg_byte("NAPOT", r=(i % 3 == 0), w=(i % 3 == 0),
                              x=(i % 5 == 0), lock=(i % 4 == 0))
        addrs[i] = pmp_napot_encode(0x100000 + 0x1000 * i, 0x1000)
    for i in range(32):
        base = 0x100000 + 0x1000 * i
        _both(h, "32e entry%d S W" % i, cfgs, addrs, base + 8, 8, "S", "W", i % 3 == 0, i)
        _both(h, "32e entry%d U X" % i, cfgs, addrs, base, 4, "U", "X", i % 5 == 0, i)
        _both(h, "32e entry%d M X" % i, cfgs, addrs, base, 4, "M", "X",
              (i % 5 == 0) or (i % 4 != 0), i)
        if i < 31:
            _both(h, "32e boundary %d|%d" % (i, i + 1), cfgs, addrs, base + 0xFFC, 8,
                  "M", "R", False, i)
    # Overlapping high-index allow shadowed by many lower-index entries.
    cfgs, addrs = _blank(32)
    cfgs[31] = pmpcfg_byte("NAPOT", True, True, True)
    addrs[31] = pmp_napot_encode(0x0, 0x100000)
    for i in range(0, 31, 2):
        cfgs[i] = pmpcfg_byte("NA4")
        addrs[i] = pmp_na4_encode(0x800 + 0x40 * i)
    for i in range(0, 31, 2):
        a = 0x800 + 0x40 * i
        _both(h, "32e shadow%d deny" % i, cfgs, addrs, a, 4, "S", "R", False, i)
        _both(h, "32e shadow%d next" % i, cfgs, addrs, a + 4, 4, "S", "R", True, 31)
        _both(h, "32e shadow%d cross" % i, cfgs, addrs, a - 2, 4, "S", "R", False, i)


def _test_negative_mutations(h: _Harness) -> None:
    h.section("pmp: negative mutations")
    base_c, base_a = _blank(32)
    base_c[20] = pmpcfg_byte("NAPOT", r=True, w=True)
    base_a[20] = pmp_napot_encode(0x90000000, 0x10000)
    acc = (0x90000100, 8, "S", "R")
    h.check("baseline allowed", pmp_check(base_c, base_a, *acc))
    h.check("baseline bytewise allowed",
            pmp_check_bytewise(base_c, base_a, *acc).allowed)

    def mutated(name: str, fn, access=acc, expect: bool = False) -> None:
        c, a = base_c[:], base_a[:]
        c, a, access = fn(c, a, access)
        _both(h, "mutation: " + name, c, a, *access, expect)

    def clear_r(c, a, x):
        c[20] &= ~PMP_R
        return c, a, x

    def a_off(c, a, x):
        c[20] &= ~PMP_A_MASK
        return c, a, x

    def a_na4(c, a, x):
        c[20] = (c[20] & ~PMP_A_MASK) | (PMP_A_NA4 << PMP_A_SHIFT)
        return c, a, x

    def a_tor(c, a, x):
        c[20] = (c[20] & ~PMP_A_MASK) | (PMP_A_TOR << PMP_A_SHIFT)
        a[19] = a[20]
        return c, a, x

    def shift_addr(c, a, x):
        a[20] += 0x10000 >> 2
        return c, a, x

    def shrink_napot(c, a, x):
        a[20] = pmp_napot_encode(0x90000000, 0x100)
        return c, a, x

    def low_deny(c, a, x):
        c[3] = pmpcfg_byte("NA4")
        a[3] = pmp_na4_encode(0x90000104)
        return c, a, x

    def low_deny_full(c, a, x):
        c[3] = pmpcfg_byte("NAPOT", x=True)
        a[3] = pmp_napot_encode(0x90000100, 8)
        return c, a, x

    def exec_access(c, a, x):
        return c, a, (x[0], x[1], x[2], "X")

    def cross_end(c, a, x):
        return c, a, (0x9000FFFC, 8, x[2], x[3])

    def cross_start(c, a, x):
        return c, a, (0x8FFFFFFE, 4, x[2], x[3])

    def truncate16(c, a, x):
        return c[:16], a[:16], x

    def w_only(c, a, x):
        c[20] = pmpcfg_byte("NAPOT", w=True)
        return c, a, x

    def rv32_mask(c, a, x):
        a[20] |= 1 << 40      # high bit survives on RV64, moves region away
        return c, a, x

    mutated("clear R", clear_r)
    mutated("A=OFF", a_off)
    mutated("A=NAPOT->NA4", a_na4)
    mutated("A=NAPOT->TOR empty", a_tor)
    mutated("pmpaddr shifted", shift_addr)
    mutated("NAPOT shrunk", shrink_napot)
    mutated("lower-index partial deny", low_deny)
    mutated("lower-index full deny", low_deny_full)
    mutated("access R->X", exec_access)
    mutated("cross region end", cross_end)
    mutated("cross region start", cross_start)
    mutated("truncate to 16 entries", truncate16)
    mutated("reserved W-only", w_only)
    mutated("pmpaddr high bit", rv32_mask)
    c2, a2 = base_c[:], base_a[:]
    a2[20] |= 1 << 40
    _both(h, "mutation undone by RV32 mask", c2, a2, *acc, True,
          pmpaddr_bits=PMPADDR_BITS_RV32)
    # Mutations that must flip a deny into an allow.
    c3, a3 = base_c[:], base_a[:]
    c3[3] = pmpcfg_byte("NA4")
    a3[3] = pmp_na4_encode(0x90000100)
    _both(h, "low deny baseline", c3, a3, 0x90000100, 4, "S", "R", False, 3)
    _both(h, "low deny -> M unlocked", c3, a3, 0x90000100, 4, "M", "R", True, 3)
    c3[3] |= PMP_L
    _both(h, "low deny -> M locked", c3, a3, 0x90000100, 4, "M", "R", False, 3)
    c3[3] = pmpcfg_byte("OFF")
    _both(h, "low deny disabled", c3, a3, 0x90000100, 4, "S", "R", True, 20)
    # Every single-bit flip of the matching cfg byte is classified consistently.
    for bit in range(8):
        c4, a4 = base_c[:], base_a[:]
        c4[20] ^= 1 << bit
        for priv in "MSU":
            for acc_t in "RWX":
                res = pmp_explain(c4, a4, 0x90000100, 8, priv, acc_t)
                ref = pmp_check_bytewise(c4, a4, 0x90000100, 8, priv, acc_t)
                h.eq("cfg bit%d flip %s %s" % (bit, priv, acc_t),
                     (res.allowed, res.index), (ref.allowed, ref.index))
    flips_changed = 0
    for bit in range(8):
        c4 = base_c[:]
        c4[20] ^= 1 << bit
        if pmp_check(c4, base_a, *acc) != pmp_check(base_c, base_a, *acc):
            flips_changed += 1
    # Only R (bit0) and A bit3 (NAPOT->NA4 moves the region) change an S-mode
    # read; A bit4 (NAPOT->TOR with lower bound 0) still covers the access.
    h.eq("S read sensitive cfg bits", flips_changed, 2)


def _random_state(rng: random.Random, n: int) -> Tuple[List[int], List[int]]:
    cfgs: List[int] = []
    addrs: List[int] = []
    for _ in range(n):
        mode = rng.choice((0, 0, 1, 2, 3, 3))
        perm = rng.randrange(8)
        lock = rng.random() < 0.25
        resv = PMP_RESERVED_MASK if rng.random() < 0.05 else 0
        cfgs.append(pmpcfg_byte(mode, bool(perm & 1), bool(perm & 2),
                                bool(perm & 4), lock) | resv)
        if mode == PMP_A_NAPOT and rng.random() < 0.8:
            ones = rng.randrange(0, 6)
            value = (rng.randrange(0, 0x80) & ~((1 << (ones + 1)) - 1)) \
                | ((1 << ones) - 1)
        else:
            value = rng.randrange(0, 0x90)
        addrs.append(value)
    return cfgs, addrs


def _random_suite(seed: int, trials: int) -> List[Tuple[bool, Optional[int], str]]:
    rng = random.Random(seed)
    out: List[Tuple[bool, Optional[int], str]] = []
    for trial in range(trials):
        n = 16 if trial % 2 == 0 else 32
        cfgs, addrs = _random_state(rng, n)
        bits = rng.choice((PMPADDR_BITS_RV64, PMPADDR_BITS_RV32, 6))
        legalize = rng.random() < 0.85
        addr = rng.randrange(0, 0x240)
        size = rng.choice((1, 2, 3, 4, 8, 16, 32))
        priv = rng.choice("MSU")
        acc = rng.choice("RWX")
        res = pmp_explain(cfgs, addrs, addr, size, priv, acc,
                          pmpaddr_bits=bits, legalize=legalize)
        out.append((res.allowed, res.index, res.reason))
    return out


def _test_random_crosscheck(h: _Harness) -> None:
    h.section("pmp: randomized interval vs bytewise")
    rng = random.Random(0x5EED1234)
    stats = {}
    for trial in range(6000):
        n = 16 if trial % 2 == 0 else 32
        cfgs, addrs = _random_state(rng, n)
        bits = rng.choice((PMPADDR_BITS_RV64, PMPADDR_BITS_RV32, 6))
        legalize = rng.random() < 0.85
        addr = rng.randrange(0, 0x240)
        size = rng.choice((1, 2, 3, 4, 8, 16, 32))
        priv = rng.choice("MSU")
        acc = rng.choice("RWX")
        res = pmp_explain(cfgs, addrs, addr, size, priv, acc,
                          pmpaddr_bits=bits, legalize=legalize)
        ref = pmp_check_bytewise(cfgs, addrs, addr, size, priv, acc,
                                 pmpaddr_bits=bits, legalize=legalize)
        stats[res.reason] = stats.get(res.reason, 0) + 1
        h.check("trial %d n=%d addr=%#x size=%d %s %s" % (trial, n, addr, size,
                                                          priv, acc),
                (res.allowed, res.index, res.reason) ==
                (ref.allowed, ref.index, ref.reason),
                "interval=%r bytewise=%r" % (res, ref))
    for reason in (REASON_DEFAULT_M, REASON_DEFAULT_SU, REASON_PARTIAL,
                   REASON_M_UNLOCKED, REASON_PERM_ALLOW, REASON_PERM_DENY):
        h.check("coverage %s (%d)" % (reason, stats.get(reason, 0)),
                stats.get(reason, 0) >= 50)

    h.section("pmp: determinism")
    first = _random_suite(0xC0FFEE, 1500)
    second = _random_suite(0xC0FFEE, 1500)
    other = _random_suite(0xC0FFEF, 1500)
    h.check("same seed identical", first == second)
    h.check("different seed differs", first != other)


def self_test() -> int:
    """Run all self-tests; return 0 on success, 1 on failure."""
    h = _Harness()
    print("priv_pmp_helpers self-test")
    _test_encodings(h)
    _test_csr_constants(h)
    _test_pmp_helpers(h)
    _test_pmp_scenarios(h)
    _test_negative_mutations(h)
    _test_random_crosscheck(h)
    h._flush()
    passed = h.total - len(h.failed)
    pct = 100.0 * passed / h.total if h.total else 0.0
    print("SUMMARY: %d/%d checks passed (%.1f%%) -> %s"
          % (passed, h.total, pct, "PASS" if not h.failed else "FAIL"))
    return 0 if not h.failed else 1


if __name__ == "__main__":
    sys.exit(self_test())
