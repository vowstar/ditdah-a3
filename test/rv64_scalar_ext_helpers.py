#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""RV64 scalar extension encoders and architectural reference functions.

Covered extensions:
  * RV64M  - integer multiply / divide
  * Zba    - address generation
  * Zbb    - basic bit manipulation
  * Zbs    - single-bit operations
  * Zicond - integer conditional operations
  * Zcb    - additional 16-bit compressed instructions

Conventions:
  * Encoders are UPPER_CASE (``MUL``, ``SH1ADD_UW``, ``C_LBU`` ...) and return
    the raw instruction word as a non-negative int (32-bit or 16-bit).
  * Operand order follows assembly syntax: ``OP(rd, rs1, rs2)``,
    ``OPI(rd, rs1, shamt)``, ``C_LBU(rd, rs1, uimm)``, ``C_SB(rs2, rs1, uimm)``.
  * Reference functions are ``ref_<mnemonic>`` with dots replaced by
    underscores.  They accept any Python int (interpreted modulo 2**64) and
    return the architectural rd value as an unsigned 64-bit int.
  * Everything is pure, deterministic Python; no external dependencies.
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Callable, Dict, Optional, Tuple

MASK8 = 0xFF
MASK16 = 0xFFFF
MASK32 = 0xFFFF_FFFF
MASK64 = 0xFFFF_FFFF_FFFF_FFFF
INT64_MIN = -(1 << 63)
INT32_MIN = -(1 << 31)

OPC_OP_IMM = 0x13
OPC_OP_IMM_32 = 0x1B
OPC_OP = 0x33
OPC_OP_32 = 0x3B


# ---------------------------------------------------------------------------
# Integer helpers
# ---------------------------------------------------------------------------
def sext(val: int, bits: int) -> int:
    """Sign-extend the low ``bits`` bits of ``val`` to a Python int."""
    sign = 1 << (bits - 1)
    return ((val & ((1 << bits) - 1)) ^ sign) - sign


def u64(val: int) -> int:
    """Reduce any int to its unsigned 64-bit representation."""
    return val & MASK64


def s64(val: int) -> int:
    """Interpret any int as a signed 64-bit value."""
    return sext(val, 64)


def u32(val: int) -> int:
    return val & MASK32


def s32(val: int) -> int:
    return sext(val, 32)


def sext32_u64(val: int) -> int:
    """Sign-extend bit 31 to 64 bits (W-variant result writeback)."""
    return u64(sext(val, 32))


# ---------------------------------------------------------------------------
# Operand validation
# ---------------------------------------------------------------------------
def _check_reg(reg: int, name: str = "reg") -> int:
    if not isinstance(reg, int) or isinstance(reg, bool) or not 0 <= reg <= 31:
        raise ValueError(f"{name} must be an integer register index 0..31, got {reg!r}")
    return reg


def _check_uimm(val: int, bits: int, name: str = "imm") -> int:
    if not isinstance(val, int) or isinstance(val, bool) or not 0 <= val < (1 << bits):
        raise ValueError(f"{name} must be in 0..{(1 << bits) - 1}, got {val!r}")
    return val


def _creg(reg: int, name: str = "reg") -> int:
    """Map x8..x15 to the 3-bit compressed register field."""
    if not isinstance(reg, int) or isinstance(reg, bool) or not 8 <= reg <= 15:
        raise ValueError(f"{name} must be a compressed register x8..x15, got {reg!r}")
    return reg - 8


# ---------------------------------------------------------------------------
# Generic 32-bit formats
# ---------------------------------------------------------------------------
def enc_r(opcode: int, rd: int, f3: int, rs1: int, rs2: int, f7: int) -> int:
    _check_reg(rd, "rd")
    _check_reg(rs1, "rs1")
    _check_reg(rs2, "rs2")
    return ((f7 & 0x7F) << 25) | (rs2 << 20) | (rs1 << 15) | ((f3 & 0x7) << 12) | (rd << 7) | (opcode & 0x7F)


def enc_i12(opcode: int, rd: int, f3: int, rs1: int, imm12: int) -> int:
    """I-type with a fixed 12-bit immediate pattern (unary bit-manip ops)."""
    _check_reg(rd, "rd")
    _check_reg(rs1, "rs1")
    return ((imm12 & 0xFFF) << 20) | (rs1 << 15) | ((f3 & 0x7) << 12) | (rd << 7) | (opcode & 0x7F)


def enc_sh6(opcode: int, rd: int, f3: int, rs1: int, f6: int, shamt: int) -> int:
    """I-type shift format with funct6 + 6-bit shamt (RV64)."""
    _check_reg(rd, "rd")
    _check_reg(rs1, "rs1")
    _check_uimm(shamt, 6, "shamt")
    return ((f6 & 0x3F) << 26) | (shamt << 20) | (rs1 << 15) | ((f3 & 0x7) << 12) | (rd << 7) | (opcode & 0x7F)


def enc_sh5(opcode: int, rd: int, f3: int, rs1: int, f7: int, shamt: int) -> int:
    """I-type shift format with funct7 + 5-bit shamt (W variants)."""
    _check_reg(rd, "rd")
    _check_reg(rs1, "rs1")
    _check_uimm(shamt, 5, "shamt")
    return ((f7 & 0x7F) << 25) | (shamt << 20) | (rs1 << 15) | ((f3 & 0x7) << 12) | (rd << 7) | (opcode & 0x7F)


# ---------------------------------------------------------------------------
# RV64M encoders
# ---------------------------------------------------------------------------
_F7_MULDIV = 0b0000001


def MUL(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP, rd, 0b000, rs1, rs2, _F7_MULDIV)
def MULH(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP, rd, 0b001, rs1, rs2, _F7_MULDIV)
def MULHSU(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP, rd, 0b010, rs1, rs2, _F7_MULDIV)
def MULHU(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP, rd, 0b011, rs1, rs2, _F7_MULDIV)
def DIV(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP, rd, 0b100, rs1, rs2, _F7_MULDIV)
def DIVU(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP, rd, 0b101, rs1, rs2, _F7_MULDIV)
def REM(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP, rd, 0b110, rs1, rs2, _F7_MULDIV)
def REMU(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP, rd, 0b111, rs1, rs2, _F7_MULDIV)
def MULW(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP_32, rd, 0b000, rs1, rs2, _F7_MULDIV)
def DIVW(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP_32, rd, 0b100, rs1, rs2, _F7_MULDIV)
def DIVUW(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP_32, rd, 0b101, rs1, rs2, _F7_MULDIV)
def REMW(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP_32, rd, 0b110, rs1, rs2, _F7_MULDIV)
def REMUW(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP_32, rd, 0b111, rs1, rs2, _F7_MULDIV)


# ---------------------------------------------------------------------------
# Zba encoders
# ---------------------------------------------------------------------------
def ADD_UW(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP_32, rd, 0b000, rs1, rs2, 0b0000100)
def SH1ADD(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP, rd, 0b010, rs1, rs2, 0b0010000)
def SH2ADD(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP, rd, 0b100, rs1, rs2, 0b0010000)
def SH3ADD(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP, rd, 0b110, rs1, rs2, 0b0010000)
def SH1ADD_UW(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP_32, rd, 0b010, rs1, rs2, 0b0010000)
def SH2ADD_UW(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP_32, rd, 0b100, rs1, rs2, 0b0010000)
def SH3ADD_UW(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP_32, rd, 0b110, rs1, rs2, 0b0010000)
def SLLI_UW(rd: int, rs1: int, shamt: int) -> int: return enc_sh6(OPC_OP_IMM_32, rd, 0b001, rs1, 0b000010, shamt)


# ---------------------------------------------------------------------------
# Zbb encoders
# ---------------------------------------------------------------------------
def ANDN(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP, rd, 0b111, rs1, rs2, 0b0100000)
def ORN(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP, rd, 0b110, rs1, rs2, 0b0100000)
def XNOR(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP, rd, 0b100, rs1, rs2, 0b0100000)

def CLZ(rd: int, rs1: int) -> int: return enc_i12(OPC_OP_IMM, rd, 0b001, rs1, 0x600)
def CTZ(rd: int, rs1: int) -> int: return enc_i12(OPC_OP_IMM, rd, 0b001, rs1, 0x601)
def CPOP(rd: int, rs1: int) -> int: return enc_i12(OPC_OP_IMM, rd, 0b001, rs1, 0x602)
def CLZW(rd: int, rs1: int) -> int: return enc_i12(OPC_OP_IMM_32, rd, 0b001, rs1, 0x600)
def CTZW(rd: int, rs1: int) -> int: return enc_i12(OPC_OP_IMM_32, rd, 0b001, rs1, 0x601)
def CPOPW(rd: int, rs1: int) -> int: return enc_i12(OPC_OP_IMM_32, rd, 0b001, rs1, 0x602)

def MAX(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP, rd, 0b110, rs1, rs2, 0b0000101)
def MAXU(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP, rd, 0b111, rs1, rs2, 0b0000101)
def MIN(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP, rd, 0b100, rs1, rs2, 0b0000101)
def MINU(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP, rd, 0b101, rs1, rs2, 0b0000101)

def SEXT_B(rd: int, rs1: int) -> int: return enc_i12(OPC_OP_IMM, rd, 0b001, rs1, 0x604)
def SEXT_H(rd: int, rs1: int) -> int: return enc_i12(OPC_OP_IMM, rd, 0b001, rs1, 0x605)
def ZEXT_H(rd: int, rs1: int) -> int: return enc_r(OPC_OP_32, rd, 0b100, rs1, 0, 0b0000100)

def ROL(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP, rd, 0b001, rs1, rs2, 0b0110000)
def ROR(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP, rd, 0b101, rs1, rs2, 0b0110000)
def ROLW(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP_32, rd, 0b001, rs1, rs2, 0b0110000)
def RORW(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP_32, rd, 0b101, rs1, rs2, 0b0110000)
def RORI(rd: int, rs1: int, shamt: int) -> int: return enc_sh6(OPC_OP_IMM, rd, 0b101, rs1, 0b011000, shamt)
def RORIW(rd: int, rs1: int, shamt: int) -> int: return enc_sh5(OPC_OP_IMM_32, rd, 0b101, rs1, 0b0110000, shamt)

def ORC_B(rd: int, rs1: int) -> int: return enc_i12(OPC_OP_IMM, rd, 0b101, rs1, 0x287)
def REV8(rd: int, rs1: int) -> int: return enc_i12(OPC_OP_IMM, rd, 0b101, rs1, 0x6B8)


# ---------------------------------------------------------------------------
# Zbs encoders
# ---------------------------------------------------------------------------
def BCLR(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP, rd, 0b001, rs1, rs2, 0b0100100)
def BEXT(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP, rd, 0b101, rs1, rs2, 0b0100100)
def BINV(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP, rd, 0b001, rs1, rs2, 0b0110100)
def BSET(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP, rd, 0b001, rs1, rs2, 0b0010100)
def BCLRI(rd: int, rs1: int, shamt: int) -> int: return enc_sh6(OPC_OP_IMM, rd, 0b001, rs1, 0b010010, shamt)
def BEXTI(rd: int, rs1: int, shamt: int) -> int: return enc_sh6(OPC_OP_IMM, rd, 0b101, rs1, 0b010010, shamt)
def BINVI(rd: int, rs1: int, shamt: int) -> int: return enc_sh6(OPC_OP_IMM, rd, 0b001, rs1, 0b011010, shamt)
def BSETI(rd: int, rs1: int, shamt: int) -> int: return enc_sh6(OPC_OP_IMM, rd, 0b001, rs1, 0b001010, shamt)


# ---------------------------------------------------------------------------
# Zicond encoders
# ---------------------------------------------------------------------------
def CZERO_EQZ(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP, rd, 0b101, rs1, rs2, 0b0000111)
def CZERO_NEZ(rd: int, rs1: int, rs2: int) -> int: return enc_r(OPC_OP, rd, 0b111, rs1, rs2, 0b0000111)


# ---------------------------------------------------------------------------
# Zcb encoders (16-bit, quadrant 0 loads/stores, quadrant 1 arithmetic)
# ---------------------------------------------------------------------------
def _enc_c_mem(f6: int, rs1: int, b6: int, b5: int, r2: int) -> int:
    return (f6 << 10) | (rs1 << 7) | (b6 << 6) | (b5 << 5) | (r2 << 2) | 0b00


def C_LBU(rd: int, rs1: int, uimm: int) -> int:
    """c.lbu rd', uimm(rs1'); uimm in 0..3."""
    _check_uimm(uimm, 2, "uimm")
    return _enc_c_mem(0b100000, _creg(rs1, "rs1"), uimm & 1, (uimm >> 1) & 1, _creg(rd, "rd"))


def _check_half_uimm(uimm: int) -> int:
    if uimm not in (0, 2):
        raise ValueError(f"uimm must be 0 or 2 for halfword Zcb access, got {uimm!r}")
    return uimm


def C_LHU(rd: int, rs1: int, uimm: int) -> int:
    """c.lhu rd', uimm(rs1'); uimm in {0, 2}."""
    _check_half_uimm(uimm)
    return _enc_c_mem(0b100001, _creg(rs1, "rs1"), 0, (uimm >> 1) & 1, _creg(rd, "rd"))


def C_LH(rd: int, rs1: int, uimm: int) -> int:
    """c.lh rd', uimm(rs1'); uimm in {0, 2}."""
    _check_half_uimm(uimm)
    return _enc_c_mem(0b100001, _creg(rs1, "rs1"), 1, (uimm >> 1) & 1, _creg(rd, "rd"))


def C_SB(rs2: int, rs1: int, uimm: int) -> int:
    """c.sb rs2', uimm(rs1'); uimm in 0..3."""
    _check_uimm(uimm, 2, "uimm")
    return _enc_c_mem(0b100010, _creg(rs1, "rs1"), uimm & 1, (uimm >> 1) & 1, _creg(rs2, "rs2"))


def C_SH(rs2: int, rs1: int, uimm: int) -> int:
    """c.sh rs2', uimm(rs1'); uimm in {0, 2}."""
    _check_half_uimm(uimm)
    return _enc_c_mem(0b100011, _creg(rs1, "rs1"), 0, (uimm >> 1) & 1, _creg(rs2, "rs2"))


def _enc_c_unary(rd: int, sub: int) -> int:
    # funct6=100111 | rd'/rs1' | funct2=11 | sub-op | op=01
    return (0b100111 << 10) | (_creg(rd, "rd") << 7) | (0b11 << 5) | (sub << 2) | 0b01


def C_ZEXT_B(rd: int) -> int: return _enc_c_unary(rd, 0b000)
def C_SEXT_B(rd: int) -> int: return _enc_c_unary(rd, 0b001)
def C_ZEXT_H(rd: int) -> int: return _enc_c_unary(rd, 0b010)
def C_SEXT_H(rd: int) -> int: return _enc_c_unary(rd, 0b011)
def C_ZEXT_W(rd: int) -> int: return _enc_c_unary(rd, 0b100)
def C_NOT(rd: int) -> int: return _enc_c_unary(rd, 0b101)


def C_MUL(rd: int, rs2: int) -> int:
    """c.mul rd', rs2' (rd' = rd' * rs2')."""
    return (0b100111 << 10) | (_creg(rd, "rd") << 7) | (0b10 << 5) | (_creg(rs2, "rs2") << 2) | 0b01


# ---------------------------------------------------------------------------
# RV64M reference
# ---------------------------------------------------------------------------
def _trunc_div(a: int, b: int) -> int:
    """Signed division rounding toward zero (b != 0)."""
    q = abs(a) // abs(b)
    return -q if (a < 0) != (b < 0) else q


def _trunc_rem(a: int, b: int) -> int:
    """Remainder with the sign of the dividend (b != 0)."""
    r = abs(a) % abs(b)
    return -r if a < 0 else r


def ref_mul(rs1: int, rs2: int) -> int:
    return u64(rs1 * rs2)


def ref_mulh(rs1: int, rs2: int) -> int:
    return u64((s64(rs1) * s64(rs2)) >> 64)


def ref_mulhsu(rs1: int, rs2: int) -> int:
    return u64((s64(rs1) * u64(rs2)) >> 64)


def ref_mulhu(rs1: int, rs2: int) -> int:
    return u64((u64(rs1) * u64(rs2)) >> 64)


def ref_div(rs1: int, rs2: int) -> int:
    a, b = s64(rs1), s64(rs2)
    if b == 0:
        return MASK64
    if a == INT64_MIN and b == -1:
        return u64(INT64_MIN)
    return u64(_trunc_div(a, b))


def ref_divu(rs1: int, rs2: int) -> int:
    a, b = u64(rs1), u64(rs2)
    if b == 0:
        return MASK64
    return a // b


def ref_rem(rs1: int, rs2: int) -> int:
    a, b = s64(rs1), s64(rs2)
    if b == 0:
        return u64(a)
    if a == INT64_MIN and b == -1:
        return 0
    return u64(_trunc_rem(a, b))


def ref_remu(rs1: int, rs2: int) -> int:
    a, b = u64(rs1), u64(rs2)
    if b == 0:
        return a
    return a % b


def ref_mulw(rs1: int, rs2: int) -> int:
    return sext32_u64(u32(rs1) * u32(rs2))


def ref_divw(rs1: int, rs2: int) -> int:
    a, b = s32(rs1), s32(rs2)
    if b == 0:
        return MASK64
    if a == INT32_MIN and b == -1:
        return sext32_u64(INT32_MIN)
    return sext32_u64(_trunc_div(a, b))


def ref_divuw(rs1: int, rs2: int) -> int:
    a, b = u32(rs1), u32(rs2)
    if b == 0:
        return MASK64
    return sext32_u64(a // b)


def ref_remw(rs1: int, rs2: int) -> int:
    a, b = s32(rs1), s32(rs2)
    if b == 0:
        return sext32_u64(a)
    if a == INT32_MIN and b == -1:
        return 0
    return sext32_u64(_trunc_rem(a, b))


def ref_remuw(rs1: int, rs2: int) -> int:
    a, b = u32(rs1), u32(rs2)
    if b == 0:
        return sext32_u64(a)
    return sext32_u64(a % b)


# ---------------------------------------------------------------------------
# Zba reference
# ---------------------------------------------------------------------------
def ref_add_uw(rs1: int, rs2: int) -> int:
    return u64(u32(rs1) + rs2)


def ref_sh1add(rs1: int, rs2: int) -> int:
    return u64((rs1 << 1) + rs2)


def ref_sh2add(rs1: int, rs2: int) -> int:
    return u64((rs1 << 2) + rs2)


def ref_sh3add(rs1: int, rs2: int) -> int:
    return u64((rs1 << 3) + rs2)


def ref_sh1add_uw(rs1: int, rs2: int) -> int:
    return u64((u32(rs1) << 1) + rs2)


def ref_sh2add_uw(rs1: int, rs2: int) -> int:
    return u64((u32(rs1) << 2) + rs2)


def ref_sh3add_uw(rs1: int, rs2: int) -> int:
    return u64((u32(rs1) << 3) + rs2)


def ref_slli_uw(rs1: int, shamt: int) -> int:
    return u64(u32(rs1) << (shamt & 0x3F))


# ---------------------------------------------------------------------------
# Zbb reference
# ---------------------------------------------------------------------------
def _clz(val: int, width: int) -> int:
    return width - (val & ((1 << width) - 1)).bit_length()


def _ctz(val: int, width: int) -> int:
    val &= (1 << width) - 1
    if val == 0:
        return width
    return (val & -val).bit_length() - 1


def _rotl(val: int, amt: int, width: int) -> int:
    mask = (1 << width) - 1
    val &= mask
    amt %= width
    return ((val << amt) | (val >> (width - amt))) & mask


def _rotr(val: int, amt: int, width: int) -> int:
    return _rotl(val, (width - (amt % width)) % width, width)


def ref_andn(rs1: int, rs2: int) -> int:
    return u64(rs1 & ~rs2)


def ref_orn(rs1: int, rs2: int) -> int:
    return u64(rs1 | ~rs2)


def ref_xnor(rs1: int, rs2: int) -> int:
    return u64(~(rs1 ^ rs2))


def ref_clz(rs1: int) -> int:
    return _clz(rs1, 64)


def ref_clzw(rs1: int) -> int:
    return _clz(rs1, 32)


def ref_ctz(rs1: int) -> int:
    return _ctz(rs1, 64)


def ref_ctzw(rs1: int) -> int:
    return _ctz(rs1, 32)


def ref_cpop(rs1: int) -> int:
    return bin(u64(rs1)).count("1")


def ref_cpopw(rs1: int) -> int:
    return bin(u32(rs1)).count("1")


def ref_max(rs1: int, rs2: int) -> int:
    return u64(max(s64(rs1), s64(rs2)))


def ref_maxu(rs1: int, rs2: int) -> int:
    return max(u64(rs1), u64(rs2))


def ref_min(rs1: int, rs2: int) -> int:
    return u64(min(s64(rs1), s64(rs2)))


def ref_minu(rs1: int, rs2: int) -> int:
    return min(u64(rs1), u64(rs2))


def ref_sext_b(rs1: int) -> int:
    return u64(sext(rs1, 8))


def ref_sext_h(rs1: int) -> int:
    return u64(sext(rs1, 16))


def ref_zext_h(rs1: int) -> int:
    return rs1 & MASK16


def ref_rol(rs1: int, rs2: int) -> int:
    return _rotl(rs1, rs2 & 0x3F, 64)


def ref_ror(rs1: int, rs2: int) -> int:
    return _rotr(rs1, rs2 & 0x3F, 64)


def ref_rolw(rs1: int, rs2: int) -> int:
    return sext32_u64(_rotl(rs1, rs2 & 0x1F, 32))


def ref_rorw(rs1: int, rs2: int) -> int:
    return sext32_u64(_rotr(rs1, rs2 & 0x1F, 32))


def ref_rori(rs1: int, shamt: int) -> int:
    return _rotr(rs1, shamt & 0x3F, 64)


def ref_roriw(rs1: int, shamt: int) -> int:
    return sext32_u64(_rotr(rs1, shamt & 0x1F, 32))


def ref_orc_b(rs1: int) -> int:
    val = u64(rs1)
    out = 0
    for i in range(8):
        if (val >> (8 * i)) & MASK8:
            out |= MASK8 << (8 * i)
    return out


def ref_rev8(rs1: int) -> int:
    val = u64(rs1)
    out = 0
    for i in range(8):
        out |= ((val >> (8 * i)) & MASK8) << (8 * (7 - i))
    return out


# ---------------------------------------------------------------------------
# Zbs reference (index = rs2 / shamt modulo XLEN)
# ---------------------------------------------------------------------------
def ref_bclr(rs1: int, rs2: int) -> int:
    return u64(rs1) & ~(1 << (rs2 & 0x3F)) & MASK64


def ref_bext(rs1: int, rs2: int) -> int:
    return (u64(rs1) >> (rs2 & 0x3F)) & 1


def ref_binv(rs1: int, rs2: int) -> int:
    return u64(rs1) ^ (1 << (rs2 & 0x3F))


def ref_bset(rs1: int, rs2: int) -> int:
    return u64(rs1) | (1 << (rs2 & 0x3F))


def ref_bclri(rs1: int, shamt: int) -> int:
    return ref_bclr(rs1, shamt)


def ref_bexti(rs1: int, shamt: int) -> int:
    return ref_bext(rs1, shamt)


def ref_binvi(rs1: int, shamt: int) -> int:
    return ref_binv(rs1, shamt)


def ref_bseti(rs1: int, shamt: int) -> int:
    return ref_bset(rs1, shamt)


# ---------------------------------------------------------------------------
# Zicond reference
# ---------------------------------------------------------------------------
def ref_czero_eqz(rs1: int, rs2: int) -> int:
    return 0 if u64(rs2) == 0 else u64(rs1)


def ref_czero_nez(rs1: int, rs2: int) -> int:
    return 0 if u64(rs2) != 0 else u64(rs1)


# ---------------------------------------------------------------------------
# Zcb reference
# ---------------------------------------------------------------------------
class ByteMemory:
    """Sparse little-endian byte memory with 64-bit wrapping addresses.

    Unwritten bytes read as ``fill`` (default 0).
    """

    def __init__(self, fill: int = 0) -> None:
        self._bytes: Dict[int, int] = {}
        self._fill = fill & MASK8

    def load(self, addr: int, size: int) -> int:
        val = 0
        for i in range(size):
            val |= self._bytes.get(u64(addr + i), self._fill) << (8 * i)
        return val

    def store(self, addr: int, size: int, val: int) -> None:
        for i in range(size):
            self._bytes[u64(addr + i)] = (val >> (8 * i)) & MASK8

    def snapshot(self) -> Dict[int, int]:
        return dict(self._bytes)


def ref_c_lbu(mem: ByteMemory, rs1: int, uimm: int) -> int:
    return mem.load(u64(rs1 + uimm), 1)


def ref_c_lhu(mem: ByteMemory, rs1: int, uimm: int) -> int:
    return mem.load(u64(rs1 + uimm), 2)


def ref_c_lh(mem: ByteMemory, rs1: int, uimm: int) -> int:
    return u64(sext(mem.load(u64(rs1 + uimm), 2), 16))


def ref_c_sb(mem: ByteMemory, rs1: int, rs2: int, uimm: int) -> None:
    mem.store(u64(rs1 + uimm), 1, rs2)


def ref_c_sh(mem: ByteMemory, rs1: int, rs2: int, uimm: int) -> None:
    mem.store(u64(rs1 + uimm), 2, rs2)


def ref_c_zext_b(rd: int) -> int:
    return rd & MASK8


def ref_c_sext_b(rd: int) -> int:
    return ref_sext_b(rd)


def ref_c_zext_h(rd: int) -> int:
    return ref_zext_h(rd)


def ref_c_sext_h(rd: int) -> int:
    return ref_sext_h(rd)


def ref_c_zext_w(rd: int) -> int:
    return ref_add_uw(rd, 0)


def ref_c_not(rd: int) -> int:
    return u64(~rd)


def ref_c_mul(rd: int, rs2: int) -> int:
    return ref_mul(rd, rs2)


# ---------------------------------------------------------------------------
# Instruction catalogue
# ---------------------------------------------------------------------------
# kind:
#   "rr"    encode(rd, rs1, rs2)       ref(rs1, rs2)
#   "r1"    encode(rd, rs1)            ref(rs1)
#   "sh6"   encode(rd, rs1, shamt6)    ref(rs1, shamt)
#   "sh5"   encode(rd, rs1, shamt5)    ref(rs1, shamt)
#   "c_ld"  encode(rd, rs1, uimm)      ref(mem, rs1, uimm)
#   "c_st"  encode(rs2, rs1, uimm)     ref(mem, rs1, rs2, uimm)
#   "c_r1"  encode(rd)                 ref(rd)
#   "c_rr"  encode(rd, rs2)            ref(rd, rs2)
@dataclass(frozen=True)
class InsnSpec:
    name: str
    ext: str
    kind: str
    encode: Callable[..., int]
    ref: Callable[..., Optional[int]]

    @property
    def length(self) -> int:
        return 2 if self.kind.startswith("c_") else 4


def _spec(name: str, ext: str, kind: str) -> Tuple[str, InsnSpec]:
    key = name.upper().replace(".", "_")
    enc = globals()[key]
    ref = globals()["ref_" + name.lower().replace(".", "_")]
    return name, InsnSpec(name, ext, kind, enc, ref)


INSTRUCTIONS: Dict[str, InsnSpec] = dict(
    [_spec(n, "M", "rr") for n in (
        "mul", "mulh", "mulhsu", "mulhu", "div", "divu", "rem", "remu",
        "mulw", "divw", "divuw", "remw", "remuw")]
    + [_spec(n, "Zba", "rr") for n in (
        "add.uw", "sh1add", "sh1add.uw", "sh2add", "sh2add.uw", "sh3add", "sh3add.uw")]
    + [_spec("slli.uw", "Zba", "sh6")]
    + [_spec(n, "Zbb", "rr") for n in (
        "andn", "orn", "xnor", "max", "maxu", "min", "minu", "rol", "rolw", "ror", "rorw")]
    + [_spec(n, "Zbb", "r1") for n in (
        "clz", "clzw", "ctz", "ctzw", "cpop", "cpopw", "sext.b", "sext.h", "zext.h", "orc.b", "rev8")]
    + [_spec("rori", "Zbb", "sh6"), _spec("roriw", "Zbb", "sh5")]
    + [_spec(n, "Zbs", "rr") for n in ("bclr", "bext", "binv", "bset")]
    + [_spec(n, "Zbs", "sh6") for n in ("bclri", "bexti", "binvi", "bseti")]
    + [_spec(n, "Zicond", "rr") for n in ("czero.eqz", "czero.nez")]
    + [_spec(n, "Zcb", "c_ld") for n in ("c.lbu", "c.lhu", "c.lh")]
    + [_spec(n, "Zcb", "c_st") for n in ("c.sb", "c.sh")]
    + [_spec(n, "Zcb", "c_r1") for n in (
        "c.zext.b", "c.sext.b", "c.zext.h", "c.sext.h", "c.zext.w", "c.not")]
    + [_spec("c.mul", "Zcb", "c_rr")]
)


# ===========================================================================
# Self-test
# ===========================================================================
CORNER_VALUES = (0, MASK64, 1 << 63, 1 << 31, 0xDEADBEEF_CAFEBABE)
EXTRA_VALUES = (1, 2, 3, 7, 31, 32, 63, 64, 0x7FFF_FFFF, 0xFFFF_FFFF, 0x8000_0001,
                0x7FFF_FFFF_FFFF_FFFF, 0x8000_0000_0000_0001, 0xFFFF_FFFF_8000_0000,
                0x0000_0000_0000_FF80, 0x0000_0000_0000_0080, 0x0123_4567_89AB_CDEF)

REQUIRED = {
    "M": ["mul", "mulh", "mulhsu", "mulhu", "div", "divu", "rem", "remu",
          "mulw", "divw", "divuw", "remw", "remuw"],
    "Zba": ["add.uw", "sh1add", "sh1add.uw", "sh2add", "sh2add.uw", "sh3add", "sh3add.uw", "slli.uw"],
    "Zbb": ["andn", "orn", "xnor", "clz", "clzw", "ctz", "ctzw", "cpop", "cpopw", "max", "maxu",
            "min", "minu", "sext.b", "sext.h", "zext.h", "rol", "rolw", "ror", "rori", "roriw",
            "rorw", "orc.b", "rev8"],
    "Zbs": ["bclr", "bclri", "bext", "bexti", "binv", "binvi", "bset", "bseti"],
    "Zicond": ["czero.eqz", "czero.nez"],
    "Zcb": ["c.lbu", "c.lhu", "c.lh", "c.sb", "c.sh", "c.zext.b", "c.sext.b", "c.zext.h",
            "c.sext.h", "c.zext.w", "c.not", "c.mul"],
}

# Reference words produced by a standard RISC-V assembler.
GOLDEN_WORDS = [
    ("mul", (10, 11, 12), 0x02C58533),
    ("mulh", (10, 11, 12), 0x02C59533),
    ("mulhsu", (10, 11, 12), 0x02C5A533),
    ("mulhu", (10, 11, 12), 0x02C5B533),
    ("div", (10, 11, 12), 0x02C5C533),
    ("divu", (10, 11, 12), 0x02C5D533),
    ("rem", (10, 11, 12), 0x02C5E533),
    ("remu", (10, 11, 12), 0x02C5F533),
    ("mulw", (10, 11, 12), 0x02C5853B),
    ("divw", (10, 11, 12), 0x02C5C53B),
    ("divuw", (10, 11, 12), 0x02C5D53B),
    ("remw", (10, 11, 12), 0x02C5E53B),
    ("remuw", (10, 11, 12), 0x02C5F53B),
    ("add.uw", (31, 1, 17), 0x09108FBB),
    ("sh1add", (31, 1, 17), 0x2110AFB3),
    ("sh1add.uw", (31, 1, 17), 0x2110AFBB),
    ("sh2add", (31, 1, 17), 0x2110CFB3),
    ("sh2add.uw", (31, 1, 17), 0x2110CFBB),
    ("sh3add", (31, 1, 17), 0x2110EFB3),
    ("sh3add.uw", (31, 1, 17), 0x2110EFBB),
    ("slli.uw", (31, 1, 63), 0x0BF09F9B),
    ("andn", (10, 11, 12), 0x40C5F533),
    ("orn", (10, 11, 12), 0x40C5E533),
    ("xnor", (10, 11, 12), 0x40C5C533),
    ("clz", (31, 27), 0x600D9F93),
    ("clzw", (31, 27), 0x600D9F9B),
    ("ctz", (31, 27), 0x601D9F93),
    ("ctzw", (31, 27), 0x601D9F9B),
    ("cpop", (31, 27), 0x602D9F93),
    ("cpopw", (31, 27), 0x602D9F9B),
    ("max", (10, 11, 12), 0x0AC5E533),
    ("maxu", (10, 11, 12), 0x0AC5F533),
    ("min", (10, 11, 12), 0x0AC5C533),
    ("minu", (10, 11, 12), 0x0AC5D533),
    ("sext.b", (10, 11), 0x60459513),
    ("sext.h", (10, 11), 0x60559513),
    ("zext.h", (10, 11), 0x0805C53B),
    ("rol", (10, 11, 12), 0x60C59533),
    ("rolw", (10, 11, 12), 0x60C5953B),
    ("ror", (10, 11, 12), 0x60C5D533),
    ("rori", (10, 11, 63), 0x63F5D513),
    ("roriw", (10, 11, 31), 0x61F5D51B),
    ("rorw", (10, 11, 12), 0x60C5D53B),
    ("orc.b", (10, 11), 0x2875D513),
    ("rev8", (10, 11), 0x6B85D513),
    ("bclr", (31, 1, 17), 0x49109FB3),
    ("bclri", (31, 1, 63), 0x4BF09F93),
    ("bext", (31, 1, 17), 0x4910DFB3),
    ("bexti", (31, 1, 63), 0x4BF0DF93),
    ("binv", (31, 1, 17), 0x69109FB3),
    ("binvi", (31, 1, 63), 0x6BF09F93),
    ("bset", (31, 1, 17), 0x29109FB3),
    ("bseti", (31, 1, 63), 0x2BF09F93),
    ("czero.eqz", (10, 11, 12), 0x0EC5D533),
    ("czero.nez", (10, 11, 12), 0x0EC5F533),
    ("c.lbu", (10, 11, 3), 0x81E8),
    ("c.lhu", (13, 8, 2), 0x8434),
    ("c.lh", (15, 9, 2), 0x84FC),
    ("c.sb", (14, 15, 1), 0x8BD8),
    ("c.sh", (9, 10, 2), 0x8D24),
    ("c.zext.b", (8,), 0x9C61),
    ("c.sext.b", (9,), 0x9CE5),
    ("c.zext.h", (10,), 0x9D69),
    ("c.sext.h", (11,), 0x9DED),
    ("c.zext.w", (12,), 0x9E71),
    ("c.not", (13,), 0x9EF5),
    ("c.mul", (14, 15), 0x9F5D),
]

# Fixed fields straight from the ISA opcode tables, independent of the encoders.
#   rr  : (opcode, funct3, funct7)
#   r1  : (opcode, funct3, imm[11:0])
#   sh6 : (opcode, funct3, funct6)
#   sh5 : (opcode, funct3, funct7)
SPEC_FIELDS = {
    "mul": (0x33, 0, 0x01), "mulh": (0x33, 1, 0x01), "mulhsu": (0x33, 2, 0x01),
    "mulhu": (0x33, 3, 0x01), "div": (0x33, 4, 0x01), "divu": (0x33, 5, 0x01),
    "rem": (0x33, 6, 0x01), "remu": (0x33, 7, 0x01), "mulw": (0x3B, 0, 0x01),
    "divw": (0x3B, 4, 0x01), "divuw": (0x3B, 5, 0x01), "remw": (0x3B, 6, 0x01),
    "remuw": (0x3B, 7, 0x01),
    "add.uw": (0x3B, 0, 0x04), "sh1add": (0x33, 2, 0x10), "sh2add": (0x33, 4, 0x10),
    "sh3add": (0x33, 6, 0x10), "sh1add.uw": (0x3B, 2, 0x10), "sh2add.uw": (0x3B, 4, 0x10),
    "sh3add.uw": (0x3B, 6, 0x10), "slli.uw": (0x1B, 1, 0x02),
    "andn": (0x33, 7, 0x20), "orn": (0x33, 6, 0x20), "xnor": (0x33, 4, 0x20),
    "clz": (0x13, 1, 0x600), "ctz": (0x13, 1, 0x601), "cpop": (0x13, 1, 0x602),
    "clzw": (0x1B, 1, 0x600), "ctzw": (0x1B, 1, 0x601), "cpopw": (0x1B, 1, 0x602),
    "max": (0x33, 6, 0x05), "maxu": (0x33, 7, 0x05), "min": (0x33, 4, 0x05),
    "minu": (0x33, 5, 0x05), "sext.b": (0x13, 1, 0x604), "sext.h": (0x13, 1, 0x605),
    "zext.h": (0x3B, 4, 0x080), "rol": (0x33, 1, 0x30), "ror": (0x33, 5, 0x30),
    "rolw": (0x3B, 1, 0x30), "rorw": (0x3B, 5, 0x30), "rori": (0x13, 5, 0x18),
    "roriw": (0x1B, 5, 0x30), "orc.b": (0x13, 5, 0x287), "rev8": (0x13, 5, 0x6B8),
    "bclr": (0x33, 1, 0x24), "bext": (0x33, 5, 0x24), "binv": (0x33, 1, 0x34),
    "bset": (0x33, 1, 0x14), "bclri": (0x13, 1, 0x12), "bexti": (0x13, 5, 0x12),
    "binvi": (0x13, 1, 0x1A), "bseti": (0x13, 1, 0x0A),
    "czero.eqz": (0x33, 5, 0x07), "czero.nez": (0x33, 7, 0x07),
}

# Zcb fixed fields: (bits[15:10], op[1:0], extra) where extra is
#   loads/stores: bit6 forced value (None = carries uimm[0])
#   unary: (bits[6:5], bits[4:2]); c.mul: (bits[6:5], None)
SPEC_CFIELDS = {
    "c.lbu": (0b100000, 0b00, None), "c.lhu": (0b100001, 0b00, 0),
    "c.lh": (0b100001, 0b00, 1), "c.sb": (0b100010, 0b00, None),
    "c.sh": (0b100011, 0b00, 0),
    "c.zext.b": (0b100111, 0b01, (0b11, 0b000)), "c.sext.b": (0b100111, 0b01, (0b11, 0b001)),
    "c.zext.h": (0b100111, 0b01, (0b11, 0b010)), "c.sext.h": (0b100111, 0b01, (0b11, 0b011)),
    "c.zext.w": (0b100111, 0b01, (0b11, 0b100)), "c.not": (0b100111, 0b01, (0b11, 0b101)),
    "c.mul": (0b100111, 0b01, (0b10, None)),
}

# Hand-derived architectural results for the corner cases.
_DB = 0xDEADBEEF_CAFEBABE
_M = MASK64
GOLDEN_SEMANTICS = [
    # RV64M
    ("mul", (_M, _M), 1), ("mul", (1 << 63, _M), 1 << 63), ("mul", (1 << 31, 1 << 31), 1 << 62),
    ("mul", (_DB, 0), 0), ("mul", (_DB, 1), _DB),
    ("mulh", (_M, _M), 0), ("mulh", (1 << 63, 1 << 63), 1 << 62), ("mulh", (1 << 63, _M), 0),
    ("mulh", (_M, 1), _M), ("mulh", (_DB, 0), 0),
    ("mulhsu", (_M, _M), _M), ("mulhsu", (1 << 63, _M), 1 << 63), ("mulhsu", (1, _M), 0),
    ("mulhsu", (_M, 1 << 63), 0xFFFF_FFFF_FFFF_FFFF),
    ("mulhu", (_M, _M), 0xFFFF_FFFF_FFFF_FFFE), ("mulhu", (1 << 63, 1 << 63), 1 << 62),
    ("mulhu", (1 << 31, 1 << 31), 0), ("mulhu", (_DB, 0), 0),
    ("div", (_DB, 0), _M), ("div", (0, 0), _M), ("div", (1 << 63, _M), 1 << 63),
    ("div", (_M, 1 << 63), 0), ("div", (_DB, _M), 0x21524110_35014542), ("div", (1 << 63, 1 << 31), 0xFFFF_FFFF_0000_0000),
    ("divu", (_DB, 0), _M), ("divu", (_M, 1 << 63), 1), ("divu", (1 << 63, 1 << 31), 1 << 32),
    ("divu", (1 << 63, _M), 0),
    ("rem", (_DB, 0), _DB), ("rem", (1 << 63, _M), 0), ("rem", (_M, 1 << 63), _M),
    ("rem", (_DB, 1 << 31), 0xFFFF_FFFF_CAFE_BABE), ("rem", (0, 0), 0),
    ("remu", (_DB, 0), _DB), ("remu", (_DB, 1 << 31), 0x4AFE_BABE), ("remu", (_M, 1 << 63), (1 << 63) - 1),
    ("mulw", (1 << 31, _M), 0xFFFF_FFFF_8000_0000), ("mulw", (_DB, 1), 0xFFFF_FFFF_CAFE_BABE),
    ("mulw", (1 << 63, _M), 0), ("mulw", (_M, _M), 1),
    ("divw", (1 << 31, _M), 0xFFFF_FFFF_8000_0000), ("divw", (_DB, 0), _M), ("divw", (1 << 63, _M), 0),
    ("divw", (_DB, _M), 0x35014542), ("divw", (1 << 63, 0), _M),
    ("divuw", (_DB, 0), _M), ("divuw", (_M, 1 << 31), 1), ("divuw", (1 << 31, 1), 0xFFFF_FFFF_8000_0000),
    ("divuw", (1 << 63, 1 << 63), _M),
    ("remw", (1 << 31, _M), 0), ("remw", (_DB, 0), 0xFFFF_FFFF_CAFE_BABE), ("remw", (1 << 63, 0), 0),
    ("remw", (_M, 1 << 31), _M),
    ("remuw", (1 << 31, 0), 0xFFFF_FFFF_8000_0000), ("remuw", (_DB, 1 << 31), 0x4AFE_BABE),
    ("remuw", (_M, 1 << 31), 0x7FFF_FFFF),
    # Zba
    ("add.uw", (_M, 1), 0x1_0000_0000), ("add.uw", (_DB, 0), 0xCAFE_BABE), ("add.uw", (1 << 63, _M), _M),
    ("sh1add", (1 << 63, 1), 1), ("sh1add", (_M, 0), 0xFFFF_FFFF_FFFF_FFFE),
    ("sh2add", (1 << 31, 0), 1 << 33), ("sh2add", (_M, _M), 0xFFFF_FFFF_FFFF_FFFB),
    ("sh3add", (_DB, 0), 0xF56DF77E_57F5D5F0), ("sh3add", (1 << 63, 1 << 63), 1 << 63),
    ("sh1add.uw", (_M, 0), 0x1_FFFF_FFFE), ("sh2add.uw", (_M, 0), 0x3_FFFF_FFFC),
    ("sh3add.uw", (_M, 0), 0x7_FFFF_FFF8), ("sh3add.uw", (1 << 63, 5), 5),
    ("sh2add.uw", (1 << 31, _M), (1 << 33) - 1),
    ("slli.uw", (_M, 63), 1 << 63), ("slli.uw", (_DB, 32), 0xCAFEBABE_0000_0000), ("slli.uw", (_M, 0), MASK32),
    ("slli.uw", (1 << 63, 5), 0), ("slli.uw", (1 << 31, 33), 0),
    # Zbb
    ("andn", (_M, _DB), 0x21524110_35014541), ("andn", (_DB, _DB), 0), ("andn", (_DB, 0), _DB),
    ("orn", (0, 0), _M), ("orn", (1 << 63, _M), 1 << 63),
    ("xnor", (_M, _M), _M), ("xnor", (0, _M), 0), ("xnor", (_DB, _DB), _M),
    ("clz", (0,), 64), ("clz", (_M,), 0), ("clz", (1 << 63,), 0), ("clz", (1 << 31,), 32), ("clz", (1,), 63),
    ("clzw", (0,), 32), ("clzw", (1 << 63,), 32), ("clzw", (1 << 31,), 0), ("clzw", (_DB,), 0), ("clzw", (1,), 31),
    ("ctz", (0,), 64), ("ctz", (1 << 63,), 63), ("ctz", (1 << 31,), 31), ("ctz", (_DB,), 1), ("ctz", (_M,), 0),
    ("ctzw", (0,), 32), ("ctzw", (1 << 63,), 32), ("ctzw", (1 << 31,), 31), ("ctzw", (_DB,), 1),
    ("cpop", (0,), 0), ("cpop", (_M,), 64), ("cpop", (1 << 63,), 1), ("cpop", (_DB,), 46),
    ("cpopw", (_M,), 32), ("cpopw", (1 << 63,), 0), ("cpopw", (_DB,), 22), ("cpopw", (1 << 31,), 1),
    ("max", (_M, 0), 0), ("max", (1 << 63, _DB), _DB), ("max", (1 << 63, 1 << 31), 1 << 31),
    ("maxu", (_M, 0), _M), ("maxu", (1 << 63, _DB), _DB),
    ("min", (1 << 63, 0), 1 << 63), ("min", (_M, 1 << 31), _M), ("min", (_DB, 1 << 63), 1 << 63),
    ("minu", (1 << 63, 0), 0), ("minu", (_M, 1 << 31), 1 << 31),
    ("sext.b", (_DB,), 0xFFFF_FFFF_FFFF_FFBE), ("sext.b", (1 << 31,), 0), ("sext.b", (0x7F,), 0x7F),
    ("sext.b", (0x80,), 0xFFFF_FFFF_FFFF_FF80), ("sext.b", (_M,), _M),
    ("sext.h", (_DB,), 0xFFFF_FFFF_FFFF_BABE), ("sext.h", (1 << 63,), 0), ("sext.h", (0x7FFF,), 0x7FFF),
    ("zext.h", (_DB,), 0xBABE), ("zext.h", (_M,), 0xFFFF), ("zext.h", (1 << 31,), 0),
    ("rol", (1 << 63, 1), 1), ("rol", (_DB, 64), _DB), ("rol", (_DB, 32), 0xCAFEBABE_DEADBEEF),
    ("rol", (_DB, _M), _DB >> 1 | (_DB & 1) << 63), ("rol", (1, 1 << 63), 1),
    ("ror", (1, 1), 1 << 63), ("ror", (_DB, 4), 0xEDEADBEE_FCAFEBAB), ("ror", (_DB, _M), 0xBD5B7DDF_95FD757D),
    ("ror", (_DB, 1 << 31), _DB),
    ("rolw", (1 << 31, 1), 1), ("rolw", (_DB, 16), 0xFFFF_FFFF_BABE_CAFE), ("rolw", (_DB, 32), 0xFFFF_FFFF_CAFE_BABE),
    ("rolw", (1 << 63, 7), 0), ("rolw", (0x4000_0000, 1), 0xFFFF_FFFF_8000_0000),
    ("rorw", (1, 1), 0xFFFF_FFFF_8000_0000), ("rorw", (_DB, 32), 0xFFFF_FFFF_CAFE_BABE), ("rorw", (2, 1), 1),
    ("rorw", (_DB, _M), 0xFFFF_FFFF_95FD_757D),
    ("rori", (_DB, 63), 0xBD5B7DDF_95FD757D), ("rori", (_DB, 0), _DB), ("rori", (1, 1), 1 << 63),
    ("roriw", (1 << 31, 31), 1), ("roriw", (_M, 5), _M), ("roriw", (1, 1), 0xFFFF_FFFF_8000_0000),
    ("roriw", (_DB, 0), 0xFFFF_FFFF_CAFE_BABE), ("roriw", (1 << 63, 3), 0),
    ("orc.b", (_DB,), _M), ("orc.b", (1 << 31,), 0xFF00_0000), ("orc.b", (1 << 63,), 0xFF00_0000_0000_0000),
    ("orc.b", (0,), 0), ("orc.b", (0x0100_0000_0000_0010,), 0xFF00_0000_0000_00FF),
    ("rev8", (_DB,), 0xBEBAFECA_EFBEADDE), ("rev8", (1 << 63,), 0x80), ("rev8", (1 << 31,), 0x80_0000_0000),
    ("rev8", (_M,), _M), ("rev8", (0,), 0),
    # Zbs
    ("bclr", (_M, 63), (1 << 63) - 1), ("bclr", (_M, 64), _M - 1), ("bclr", (1 << 31, 31), 0), ("bclr", (_DB, _M), _DB & ~(1 << 63)),
    ("bext", (_DB, 0), 0), ("bext", (_DB, 1), 1), ("bext", (1 << 63, 63), 1), ("bext", (1 << 31, 31), 1),
    ("bext", (1 << 63, _M), 1), ("bext", (1 << 31, 1 << 31), 0),
    ("binv", (1 << 63, 63), 0), ("binv", (0, 127), 1 << 63), ("binv", (_DB, 0), _DB | 1),
    ("bset", (0, 63), 1 << 63), ("bset", (0, _M), 1 << 63), ("bset", (_M, 5), _M), ("bset", (0, 1 << 31), 1),
    ("bclri", (_M, 63), (1 << 63) - 1), ("bclri", (1 << 31, 31), 0), ("bclri", (_DB, 1), _DB - 2),
    ("bexti", (_DB, 63), 1), ("bexti", (_DB, 0), 0), ("bexti", (1 << 31, 31), 1), ("bexti", (0, 0), 0),
    ("binvi", (1 << 63, 63), 0), ("binvi", (0, 31), 1 << 31), ("binvi", (_M, 0), _M - 1),
    ("bseti", (0, 63), 1 << 63), ("bseti", (0, 0), 1), ("bseti", (_DB, 0), _DB | 1),
    # Zicond
    ("czero.eqz", (_DB, 0), 0), ("czero.eqz", (_DB, 1 << 63), _DB), ("czero.eqz", (_M, _M), _M),
    ("czero.eqz", (0, 1), 0),
    ("czero.nez", (_DB, 0), _DB), ("czero.nez", (_DB, 1 << 31), 0), ("czero.nez", (_M, 0), _M),
    ("czero.nez", (_M, _M), 0),
    # Zcb register forms
    ("c.zext.b", (_DB,), 0xBE), ("c.zext.b", (_M,), 0xFF), ("c.zext.b", (1 << 63,), 0),
    ("c.sext.b", (_DB,), 0xFFFF_FFFF_FFFF_FFBE), ("c.sext.b", (1 << 31,), 0), ("c.sext.b", (0x7F,), 0x7F),
    ("c.zext.h", (_DB,), 0xBABE), ("c.zext.h", (_M,), 0xFFFF),
    ("c.sext.h", (_DB,), 0xFFFF_FFFF_FFFF_BABE), ("c.sext.h", (1 << 31,), 0), ("c.sext.h", (0x8000,), 0xFFFF_FFFF_FFFF_8000),
    ("c.zext.w", (_DB,), 0xCAFE_BABE), ("c.zext.w", (_M,), MASK32), ("c.zext.w", (1 << 63,), 0),
    ("c.zext.w", (1 << 31,), 1 << 31),
    ("c.not", (_DB,), 0x21524110_35014541), ("c.not", (0,), _M), ("c.not", (_M,), 0), ("c.not", (1 << 63,), (1 << 63) - 1),
    ("c.mul", (_M, _M), 1), ("c.mul", (1 << 63, 2), 0), ("c.mul", (1 << 31, 1 << 31), 1 << 62),
    ("c.mul", (_DB, 0), 0), ("c.mul", (1 << 63, _M), 1 << 63),
]


class _Checker:
    def __init__(self) -> None:
        self.passed = 0
        self.failed = 0
        self.per_insn: Dict[str, Dict[str, int]] = {}

    def eq(self, label: str, got: object, exp: object, insn: Optional[str] = None, cat: str = "") -> None:
        if insn is not None:
            slot = self.per_insn.setdefault(insn, {})
            slot[cat] = slot.get(cat, 0) + 1
        if got == exp:
            self.passed += 1
            return
        self.failed += 1
        if self.failed <= 40:
            fmt = (lambda v: f"0x{v:X}") if isinstance(got, int) and isinstance(exp, int) else repr
            print(f"  FAIL {label}: got {fmt(got)} expected {fmt(exp)}")

    def raises(self, label: str, fn: Callable[[], object]) -> None:
        try:
            fn()
        except ValueError:
            self.passed += 1
            return
        self.failed += 1
        print(f"  FAIL {label}: expected ValueError")


def _splitmix64(seed: int, count: int) -> list:
    out = []
    state = seed & MASK64
    for _ in range(count):
        state = (state + 0x9E3779B97F4A7C15) & MASK64
        z = state
        z = ((z ^ (z >> 30)) * 0xBF58476D1CE4E5B9) & MASK64
        z = ((z ^ (z >> 27)) * 0x94D049BB133111EB) & MASK64
        out.append(z ^ (z >> 31))
    return out


# --- Independent bit-serial models (deliberately different algorithms) -----
def _bits(v: int, n: int = 64) -> list:
    return [(v >> i) & 1 for i in range(n)]


def _from_bits(bits: list) -> int:
    return sum(b << i for i, b in enumerate(bits))


def _alt_sx(v: int, from_bits: int) -> int:
    """Sign-extend by replicating the sign bit into the upper lanes."""
    v &= (1 << from_bits) - 1
    if (v >> (from_bits - 1)) & 1:
        v |= MASK64 ^ ((1 << from_bits) - 1)
    return v


def _alt_mulu128(a: int, b: int, width: int = 64) -> int:
    acc = 0
    for i in range(width):
        if (b >> i) & 1:
            acc += a << i
    return acc


def _alt_restoring_div(n: int, d: int, width: int) -> Tuple[int, int]:
    q, r = 0, 0
    for i in range(width - 1, -1, -1):
        r = (r << 1) | ((n >> i) & 1)
        if r >= d:
            r -= d
            q |= 1 << i
    return q, r


def _alt_divrem(a: int, b: int, width: int, signed: bool) -> Tuple[int, int]:
    """RISC-V divide/remainder returning width-bit (q, r) patterns."""
    mask = (1 << width) - 1
    a &= mask
    b &= mask
    if b == 0:
        return mask, a
    if not signed:
        return _alt_restoring_div(a, b, width)
    neg_a = (a >> (width - 1)) & 1
    neg_b = (b >> (width - 1)) & 1
    mag_a = ((~a) + 1) & mask if neg_a else a
    mag_b = ((~b) + 1) & mask if neg_b else b
    q, r = _alt_restoring_div(mag_a, mag_b, width)
    if neg_a ^ neg_b:
        q = ((~q) + 1) & mask
    if neg_a:
        r = ((~r) + 1) & mask
    return q & mask, r & mask      # overflow case falls out naturally


def _alt_eval(name: str, a: int, b: int = 0) -> int:
    a &= MASK64
    b &= MASK64
    sign_a, sign_b = a >> 63, b >> 63
    if name in ("mul", "c.mul"):
        return _alt_mulu128(a, b) & MASK64
    if name == "mulhu":
        return _alt_mulu128(a, b) >> 64
    if name == "mulh":
        return ((_alt_mulu128(a, b) >> 64) - (b if sign_a else 0) - (a if sign_b else 0)) & MASK64
    if name == "mulhsu":
        return ((_alt_mulu128(a, b) >> 64) - (b if sign_a else 0)) & MASK64
    if name in ("div", "rem", "divu", "remu"):
        q, r = _alt_divrem(a, b, 64, name in ("div", "rem"))
        return q if name.startswith("div") else r
    if name == "mulw":
        return _alt_sx(_alt_mulu128(a & MASK32, b & MASK32, 32), 32)
    if name in ("divw", "remw", "divuw", "remuw"):
        q, r = _alt_divrem(a, b, 32, name in ("divw", "remw"))
        return _alt_sx(q if name.startswith("div") else r, 32)
    if name == "add.uw":
        return ((a & MASK32) + b) & MASK64
    if name in ("sh1add", "sh2add", "sh3add"):
        return (a * (2 ** int(name[2])) + b) & MASK64
    if name in ("sh1add.uw", "sh2add.uw", "sh3add.uw"):
        return ((a & MASK32) * (2 ** int(name[2])) + b) & MASK64
    if name == "slli.uw":
        return ((a & MASK32) * (2 ** b)) & MASK64
    ba, bb = _bits(a), _bits(b)
    if name == "andn":
        return _from_bits([x & (1 - y) for x, y in zip(ba, bb)])
    if name in ("orn",):
        return _from_bits([x | (1 - y) for x, y in zip(ba, bb)])
    if name == "xnor":
        return _from_bits([1 - (x ^ y) for x, y in zip(ba, bb)])
    if name in ("clz", "clzw"):
        w = 64 if name == "clz" else 32
        n = 0
        for i in range(w - 1, -1, -1):
            if ba[i]:
                break
            n += 1
        return n
    if name in ("ctz", "ctzw"):
        w = 64 if name == "ctz" else 32
        n = 0
        for i in range(w):
            if ba[i]:
                break
            n += 1
        return n
    if name == "cpop":
        return sum(ba)
    if name == "cpopw":
        return sum(ba[:32])
    if name in ("max", "min"):
        # Flip the sign bit to map signed order onto unsigned order.
        ka, kb = a ^ (1 << 63), b ^ (1 << 63)
        pick_a = ka >= kb if name == "max" else ka <= kb
        return a if pick_a else b
    if name == "maxu":
        return a if a >= b else b
    if name == "minu":
        return a if a <= b else b
    if name in ("sext.b", "c.sext.b"):
        return _alt_sx(a, 8)
    if name in ("sext.h", "c.sext.h"):
        return _alt_sx(a, 16)
    if name in ("zext.h", "c.zext.h"):
        return _from_bits(ba[:16])
    if name == "c.zext.b":
        return _from_bits(ba[:8])
    if name == "c.zext.w":
        return _from_bits(ba[:32])
    if name == "c.not":
        return _from_bits([1 - x for x in ba])
    if name in ("rol", "ror", "rori"):
        k = b % 64
        if name == "rol":
            out = [ba[(i - k) % 64] for i in range(64)]
        else:
            out = [ba[(i + k) % 64] for i in range(64)]
        return _from_bits(out)
    if name in ("rolw", "rorw", "roriw"):
        k = b % 32
        lo = ba[:32]
        if name == "rolw":
            out = [lo[(i - k) % 32] for i in range(32)]
        else:
            out = [lo[(i + k) % 32] for i in range(32)]
        return _alt_sx(_from_bits(out), 32)
    if name == "orc.b":
        raw = a.to_bytes(8, "little")
        return int.from_bytes(bytes(0xFF if x else 0 for x in raw), "little")
    if name == "rev8":
        return int.from_bytes(a.to_bytes(8, "little"), "big")
    if name in ("bclr", "bclri", "bext", "bexti", "binv", "binvi", "bset", "bseti"):
        idx = b % 64
        bits = list(ba)
        if name.startswith("bext"):
            return bits[idx]
        if name.startswith("bclr"):
            bits[idx] = 0
        elif name.startswith("binv"):
            bits[idx] ^= 1
        else:
            bits[idx] = 1
        return _from_bits(bits)
    if name == "czero.eqz":
        return a if any(bb) else 0
    if name == "czero.nez":
        return 0 if any(bb) else a
    raise KeyError(name)


# --- Test sections ---------------------------------------------------------
def _call_encode(spec: InsnSpec, ops: tuple) -> int:
    return spec.encode(*ops)


def _test_catalogue(ck: _Checker) -> None:
    required = {n for names in REQUIRED.values() for n in names}
    ck.eq("catalogue covers required set", set(INSTRUCTIONS), required)
    for ext, names in REQUIRED.items():
        for n in names:
            ck.eq(f"{n} extension tag", INSTRUCTIONS[n].ext, ext)
    ck.eq("golden-word coverage", {g[0] for g in GOLDEN_WORDS}, required)
    ck.eq("golden-semantics coverage", {g[0] for g in GOLDEN_SEMANTICS}
          | {"c.lbu", "c.lhu", "c.lh", "c.sb", "c.sh"}, required)


def _test_golden_words(ck: _Checker) -> None:
    for name, ops, word in GOLDEN_WORDS:
        spec = INSTRUCTIONS[name]
        got = _call_encode(spec, ops)
        ck.eq(f"golden {name} {ops}", got, word, name, "enc")
        if spec.length == 4:
            ck.eq(f"{name} 32-bit length marker", got & 0b11, 0b11, name, "enc")
            ck.eq(f"{name} fits 32 bits", got >> 32, 0, name, "enc")
        else:
            ck.eq(f"{name} 16-bit quadrant", (got & 0b11) != 0b11, True, name, "enc")
            ck.eq(f"{name} fits 16 bits", got >> 16, 0, name, "enc")


def _test_field_layout_32(ck: _Checker) -> None:
    for name, spec in INSTRUCTIONS.items():
        if spec.length != 4:
            continue
        opc, f3, top = SPEC_FIELDS[name]
        for rd in range(32):
            for rs1 in (0, 1, 5, 15, 16, 30, 31, rd, 31 - rd):
                if spec.kind == "rr":
                    for rs2 in (0, 1, 17, 31, (rd + 13) % 32):
                        w = spec.encode(rd, rs1, rs2)
                        ck.eq(f"{name} rs2", (w >> 20) & 0x1F, rs2, name, "fields")
                        ck.eq(f"{name} funct7", w >> 25, top, name, "fields")
                        ck.eq(f"{name} rd/rs1/f3/opc",
                              ((w >> 7) & 0x1F, (w >> 15) & 0x1F, (w >> 12) & 7, w & 0x7F),
                              (rd, rs1, f3, opc), name, "fields")
                elif spec.kind == "r1":
                    w = spec.encode(rd, rs1)
                    ck.eq(f"{name} imm12", w >> 20, top, name, "fields")
                    ck.eq(f"{name} rd/rs1/f3/opc",
                          ((w >> 7) & 0x1F, (w >> 15) & 0x1F, (w >> 12) & 7, w & 0x7F),
                          (rd, rs1, f3, opc), name, "fields")
                else:
                    nbits = 6 if spec.kind == "sh6" else 5
                    for sh in range(1 << nbits):
                        w = spec.encode(rd, rs1, sh)
                        ck.eq(f"{name} shamt", (w >> 20) & ((1 << nbits) - 1), sh, name, "fields")
                        ck.eq(f"{name} funct", w >> (20 + nbits), top, name, "fields")
                        ck.eq(f"{name} rd/rs1/f3/opc",
                              ((w >> 7) & 0x1F, (w >> 15) & 0x1F, (w >> 12) & 7, w & 0x7F),
                              (rd, rs1, f3, opc), name, "fields")


def _test_field_layout_16(ck: _Checker) -> None:
    for name, spec in INSTRUCTIONS.items():
        if spec.length != 2:
            continue
        f6, op, extra = SPEC_CFIELDS[name]
        for r_a in range(8, 16):
            for r_b in range(8, 16):
                if spec.kind in ("c_ld", "c_st"):
                    uimms = (0, 1, 2, 3) if name in ("c.lbu", "c.sb") else (0, 2)
                    for uimm in uimms:
                        # c_ld: (rd, rs1, uimm); c_st: (rs2, rs1, uimm)
                        w = spec.encode(r_a, r_b, uimm)
                        ck.eq(f"{name} funct6/op", (w >> 10, w & 3), (f6, op), name, "fields")
                        ck.eq(f"{name} rs1'", (w >> 7) & 7, r_b - 8, name, "fields")
                        ck.eq(f"{name} rd'/rs2'", (w >> 2) & 7, r_a - 8, name, "fields")
                        ck.eq(f"{name} uimm[1]", (w >> 5) & 1, (uimm >> 1) & 1, name, "fields")
                        b6 = (w >> 6) & 1
                        ck.eq(f"{name} bit6", b6, uimm & 1 if extra is None else extra, name, "fields")
                elif spec.kind == "c_r1":
                    if r_b != 8:
                        continue
                    w = spec.encode(r_a)
                    ck.eq(f"{name} funct6/op", (w >> 10, w & 3), (f6, op), name, "fields")
                    ck.eq(f"{name} rd'", (w >> 7) & 7, r_a - 8, name, "fields")
                    ck.eq(f"{name} funct2/sub", ((w >> 5) & 3, (w >> 2) & 7), extra, name, "fields")
                else:
                    w = spec.encode(r_a, r_b)
                    ck.eq(f"{name} funct6/op", (w >> 10, w & 3), (f6, op), name, "fields")
                    ck.eq(f"{name} rd'", (w >> 7) & 7, r_a - 8, name, "fields")
                    ck.eq(f"{name} funct2", (w >> 5) & 3, extra[0], name, "fields")
                    ck.eq(f"{name} rs2'", (w >> 2) & 7, r_b - 8, name, "fields")


def _sample_ops(spec: InsnSpec) -> tuple:
    return {"rr": (10, 11, 12), "r1": (10, 11), "sh6": (10, 11, 5), "sh5": (10, 11, 5),
            "c_ld": (10, 11, 0), "c_st": (10, 11, 0), "c_r1": (10,), "c_rr": (10, 11)}[spec.kind]


def _test_uniqueness(ck: _Checker) -> None:
    words: Dict[int, str] = {}
    for name, spec in INSTRUCTIONS.items():
        w = _call_encode(spec, _sample_ops(spec))
        other = words.get(w)
        ck.eq(f"{name} unique encoding (vs {other})", other, None, name, "enc")
        words[w] = name


def _test_validation(ck: _Checker) -> None:
    for name, spec in INSTRUCTIONS.items():
        ops = list(_sample_ops(spec))
        if spec.length == 4:
            for idx in range(2 if spec.kind in ("r1", "sh6", "sh5") else 3):
                for bad in (-1, 32):
                    trial = list(ops)
                    trial[idx] = bad
                    ck.raises(f"{name} bad reg[{idx}]={bad}", lambda t=trial: spec.encode(*t))
            if spec.kind in ("sh6", "sh5"):
                limit = 64 if spec.kind == "sh6" else 32
                ck.raises(f"{name} shamt={limit}", lambda: spec.encode(10, 11, limit))
                ck.raises(f"{name} shamt=-1", lambda: spec.encode(10, 11, -1))
        else:
            nregs = {"c_ld": 2, "c_st": 2, "c_r1": 1, "c_rr": 2}[spec.kind]
            for idx in range(nregs):
                for bad in (7, 16, 0, 31):
                    trial = list(ops)
                    trial[idx] = bad
                    ck.raises(f"{name} bad creg[{idx}]={bad}", lambda t=trial: spec.encode(*t))
            if spec.kind in ("c_ld", "c_st"):
                bad_uimms = (4, -1) if name in ("c.lbu", "c.sb") else (1, 3, 4)
                for bu in bad_uimms:
                    ck.raises(f"{name} uimm={bu}", lambda u=bu: spec.encode(10, 11, u))


def _test_golden_semantics(ck: _Checker) -> None:
    for name, args, exp in GOLDEN_SEMANTICS:
        got = INSTRUCTIONS[name].ref(*args)
        ck.eq(f"sem {name}{tuple(hex(a) for a in args)}", got, exp, name, "sem")


def _test_sweep(ck: _Checker) -> None:
    base = list(CORNER_VALUES) + list(EXTRA_VALUES)
    # Include negated / off-by-one neighbours of the corners.
    neigh = sorted({(v + d) & MASK64 for v in CORNER_VALUES for d in (-1, 1)})
    vectors = list(dict.fromkeys(base + neigh))
    rand = _splitmix64(0x5EED_1234_ABCD_0001, 48)
    shifty = [0, 1, 31, 32, 33, 63, 64, 65, 95, 127, MASK64, 1 << 63, 1 << 31]
    for name, spec in INSTRUCTIONS.items():
        if spec.kind == "rr":
            pairs = [(a, b) for a in vectors for b in vectors]
            pairs += [(a, b) for a in rand for b in rand[:12]]
            pairs += [(a, b) for a in CORNER_VALUES + tuple(rand[:8]) for b in shifty]
            # Python's negative ints must behave like their 64-bit patterns.
            pairs += [(-1, -1), (INT64_MIN, -1), (-(1 << 31), -1), (-5, 3), (7, -2)]
            for a, b in pairs:
                ck.eq(f"sweep {name}(0x{a & MASK64:X},0x{b & MASK64:X})",
                      spec.ref(a, b), _alt_eval(name, a, b), name, "sweep")
        elif spec.kind in ("r1", "c_r1"):
            for a in vectors + rand + [-1, INT64_MIN, -128]:
                ck.eq(f"sweep {name}(0x{a & MASK64:X})", spec.ref(a), _alt_eval(name, a), name, "sweep")
        elif spec.kind in ("sh6", "sh5"):
            nbits = 6 if spec.kind == "sh6" else 5
            for a in vectors + rand[:16]:
                for sh in range(1 << nbits):
                    ck.eq(f"sweep {name}(0x{a:X},{sh})", spec.ref(a, sh), _alt_eval(name, a, sh), name, "sweep")
        elif spec.kind == "c_rr":
            for a in vectors:
                for b in vectors:
                    ck.eq(f"sweep {name}(0x{a:X},0x{b:X})", spec.ref(a, b), _alt_eval(name, a, b), name, "sweep")


def _test_zcb_memory(ck: _Checker) -> None:
    rand = _splitmix64(0xC0FFEE, 8)
    addrs = list(CORNER_VALUES) + [MASK64 - 1, MASK64 - 2, (1 << 63) - 1, 0x1000]
    datas = list(CORNER_VALUES) + rand
    for base in addrs:
        for data in datas:
            mem = ByteMemory()
            mem.store(base, 8, data)
            raw = [(data >> (8 * i)) & 0xFF for i in range(8)]
            for uimm in range(4):
                b0 = raw[uimm]
                ck.eq("c.lbu", ref_c_lbu(mem, base, uimm), b0, "c.lbu", "sweep")
            for uimm in (0, 2):
                half = raw[uimm] | (raw[uimm + 1] << 8)
                ck.eq("c.lhu", ref_c_lhu(mem, base, uimm), half, "c.lhu", "sweep")
                ck.eq("c.lh", ref_c_lh(mem, base, uimm), _alt_sx(half, 16), "c.lh", "sweep")
            for uimm in range(4):
                m2 = ByteMemory(fill=0xA5)
                ref_c_sb(m2, base, data, uimm)
                ck.eq("c.sb", m2.snapshot(), {(base + uimm) & MASK64: raw[0]}, "c.sb", "sweep")
            for uimm in (0, 2):
                m2 = ByteMemory(fill=0xA5)
                ref_c_sh(m2, base, data, uimm)
                ck.eq("c.sh", m2.snapshot(),
                      {(base + uimm) & MASK64: raw[0], (base + uimm + 1) & MASK64: raw[1]}, "c.sh", "sweep")

    # Hand-checked little-endian corner results.
    mem = ByteMemory()
    mem.store(0x1000, 8, 0xDEADBEEF_CAFEBABE)
    for uimm, exp in ((0, 0xBE), (1, 0xBA), (2, 0xFE), (3, 0xCA)):
        ck.eq(f"c.lbu +{uimm}", ref_c_lbu(mem, 0x1000, uimm), exp, "c.lbu", "sem")
    ck.eq("c.lhu +0", ref_c_lhu(mem, 0x1000, 0), 0xBABE, "c.lhu", "sem")
    ck.eq("c.lhu +2", ref_c_lhu(mem, 0x1000, 2), 0xCAFE, "c.lhu", "sem")
    ck.eq("c.lh +0", ref_c_lh(mem, 0x1000, 0), 0xFFFF_FFFF_FFFF_BABE, "c.lh", "sem")
    ck.eq("c.lh +2", ref_c_lh(mem, 0x1000, 2), 0xFFFF_FFFF_FFFF_CAFE, "c.lh", "sem")
    ck.eq("c.lh +4 (rs1+2)", ref_c_lh(mem, 0x1002, 2), 0xFFFF_FFFF_FFFF_BEEF, "c.lh", "sem")
    mem.store(0x2000, 2, 0x7FFF)
    ck.eq("c.lh positive", ref_c_lh(mem, 0x2000, 0), 0x7FFF, "c.lh", "sem")
    # Address wrap-around: rs1 = -1, uimm = 1 accesses address 0.
    mem = ByteMemory()
    ref_c_sb(mem, MASK64, 0xDEADBEEF_CAFEBABE, 1)
    ck.eq("c.sb wrap", mem.snapshot(), {0: 0xBE}, "c.sb", "sem")
    ck.eq("c.lbu wrap", ref_c_lbu(mem, -1, 1), 0xBE, "c.lbu", "sem")
    mem = ByteMemory()
    ref_c_sh(mem, MASK64 - 1, 1 << 63, 2)
    ck.eq("c.sh wrap (upper bits ignored)", mem.snapshot(), {0: 0, 1: 0}, "c.sh", "sem")
    ref_c_sh(mem, MASK64, 0xDEADBEEF_CAFEBABE, 0)
    ck.eq("c.sh straddle", mem.snapshot(), {MASK64: 0xBE, 0: 0xBA, 1: 0}, "c.sh", "sem")
    ck.eq("c.lhu straddle", ref_c_lhu(mem, MASK64, 0), 0xBABE, "c.lhu", "sem")
    ck.eq("c.lh straddle", ref_c_lh(mem, MASK64, 0), 0xFFFF_FFFF_FFFF_BABE, "c.lh", "sem")
    ck.eq("c.lbu unwritten", ref_c_lbu(ByteMemory(), 1 << 63, 3), 0, "c.lbu", "sem")
    ck.eq("c.lhu fill", ref_c_lhu(ByteMemory(fill=0x80), 1 << 31, 2), 0x8080, "c.lhu", "sem")
    ck.eq("c.lh fill", ref_c_lh(ByteMemory(fill=0x80), 1 << 31, 2), 0xFFFF_FFFF_FFFF_8080, "c.lh", "sem")
    ck.eq("c.lh zero", ref_c_lh(ByteMemory(), 0, 0), 0, "c.lh", "sem")


def _test_corner_coverage(ck: _Checker) -> None:
    """Every instruction must have been exercised with every corner value."""
    for name, spec in INSTRUCTIONS.items():
        if spec.kind in ("c_ld", "c_st"):
            continue  # covered by _test_zcb_memory over all corner addresses/data
        for v in CORNER_VALUES:
            if spec.kind in ("rr", "c_rr"):
                for w in CORNER_VALUES:
                    ck.eq(f"corner {name}(0x{v:X},0x{w:X})", spec.ref(v, w), _alt_eval(name, v, w), name, "corner")
            elif spec.kind in ("r1", "c_r1"):
                ck.eq(f"corner {name}(0x{v:X})", spec.ref(v), _alt_eval(name, v), name, "corner")
            else:
                for sh in (0, 1, 31) + ((32, 63) if spec.kind == "sh6" else ()):
                    ck.eq(f"corner {name}(0x{v:X},{sh})", spec.ref(v, sh), _alt_eval(name, v, sh), name, "corner")
        # Results are always canonical unsigned 64-bit values.
        if spec.kind in ("rr", "c_rr"):
            for v in CORNER_VALUES:
                r = spec.ref(v, -1)
                ck.eq(f"{name} result range", 0 <= r <= MASK64, True, name, "corner")


def _self_test() -> int:
    ck = _Checker()
    sections = [
        ("catalogue", _test_catalogue),
        ("golden encodings", _test_golden_words),
        ("32-bit field layout", _test_field_layout_32),
        ("16-bit field layout", _test_field_layout_16),
        ("encoding uniqueness", _test_uniqueness),
        ("operand validation", _test_validation),
        ("golden semantics", _test_golden_semantics),
        ("corner semantics", _test_corner_coverage),
        ("cross-model sweep", _test_sweep),
        ("Zcb memory semantics", _test_zcb_memory),
    ]
    for title, fn in sections:
        before_p, before_f = ck.passed, ck.failed
        fn(ck)
        status = "PASS" if ck.failed == before_f else "FAIL"
        print(f"[{status}] {title:<22} {ck.passed - before_p:>8} checks, {ck.failed - before_f} failed")

    missing = []
    for name, spec in INSTRUCTIONS.items():
        cats = ck.per_insn.get(name, {})
        need = {"enc", "fields", "sem", "sweep"}
        if spec.kind not in ("c_ld", "c_st"):
            need.add("corner")
        if not need <= set(cats):
            missing.append(f"{name}:{sorted(need - set(cats))}")
    if missing:
        ck.failed += 1
        print("  FAIL coverage gaps: " + ", ".join(missing))

    by_ext: Dict[str, int] = {}
    for name, spec in INSTRUCTIONS.items():
        by_ext[spec.ext] = by_ext.get(spec.ext, 0) + 1
    print("instructions: " + ", ".join(f"{e}={n}" for e, n in by_ext.items())
          + f", total={len(INSTRUCTIONS)}")
    total = ck.passed + ck.failed
    if ck.failed:
        print(f"RESULT: FAIL ({ck.failed}/{total} checks failed)")
        return 1
    print(f"RESULT: PASS ({ck.passed}/{total} checks, 100%)")
    return 0


if __name__ == "__main__":
    raise SystemExit(_self_test())
