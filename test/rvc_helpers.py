#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""RV64C helpers: 16-bit encoders, 16->32-bit expander and stream packer.

Standalone (standard library only). Contents:

* ``c_*`` encoders for every RV64C integer instruction (C.ADDI4SPN ... C.SDSP).
  They validate operands and raise ``ValueError`` for out-of-range or reserved
  forms. HINT forms that the spec defines as legal (e.g. C.LI with rd=x0,
  C.SLLI with shamt=0) are accepted. ``ENCODERS`` maps mnemonic -> encoder.
* ``expand_rvc(insn16)`` -> ``(valid, insn32)``: expands a 16-bit RV64C
  instruction into its 32-bit RV64I equivalent per the RISC-V Unprivileged
  ISA, chapter "C" Standard Extension (RV64 view). Invalid encodings return
  ``(False, 0)``. Rejected:
    - quadrant 3 (bits[1:0] == 0b11, not a compressed instruction)
    - C.ADDI4SPN with nzuimm == 0 (includes the all-zero illegal instruction)
    - C.ADDIW / C.LWSP / C.LDSP with rd == x0
    - C.ADDI16SP with nzimm == 0
    - C.LUI with nzimm == 0 or rd == x0 (rd == x0 is a HINT in the spec; it
      is treated as illegal here by design)
    - C.JR with rs1 == x0
    - reserved funct6/funct2 slots (C.SUBW/C.ADDW neighbours) and quadrant 0
      funct3 == 0b100
    - C.FLD / C.FSD / C.FLDSP / C.FSDSP (the target is RV64I, no D extension)
* ``pack_mixed_stream(items)``: packs ``(16|32, value)`` items into
  little-endian bytes.

Run ``python3 rvc_helpers.py`` to execute the self-test.
"""

from __future__ import annotations

__all__ = [
    "INVALID",
    "ENCODERS",
    "expand_rvc",
    "pack_mixed_stream",
    "c_addi4spn", "c_lw", "c_ld", "c_sw", "c_sd",
    "c_nop", "c_addi", "c_addiw", "c_li", "c_addi16sp", "c_lui",
    "c_srli", "c_srai", "c_andi",
    "c_sub", "c_xor", "c_or", "c_and", "c_subw", "c_addw",
    "c_j", "c_beqz", "c_bnez",
    "c_slli", "c_lwsp", "c_ldsp", "c_jr", "c_mv", "c_ebreak", "c_jalr",
    "c_add", "c_swsp", "c_sdsp",
]

INVALID: tuple[bool, int] = (False, 0)

# --------------------------------------------------------------------------
# Bit helpers
# --------------------------------------------------------------------------


def _bits(x: int, hi: int, lo: int) -> int:
    """Return x[hi:lo]."""
    return (x >> lo) & ((1 << (hi - lo + 1)) - 1)


def _bit(x: int, pos: int) -> int:
    return (x >> pos) & 1


def _sext(value: int, width: int) -> int:
    """Sign-extend a ``width``-bit value to a Python int."""
    sign = 1 << (width - 1)
    value &= (1 << width) - 1
    return (value ^ sign) - sign


# --------------------------------------------------------------------------
# 32-bit RV64I encoders (internal)
# --------------------------------------------------------------------------

_OP_LOAD = 0x03
_OP_IMM = 0x13
_OP_IMM_32 = 0x1B
_OP_STORE = 0x23
_OP = 0x33
_OP_LUI = 0x37
_OP_32 = 0x3B
_OP_BRANCH = 0x63
_OP_JALR = 0x67
_OP_JAL = 0x6F
_INSN32_EBREAK = 0x00100073


def _r_type(opcode: int, rd: int, funct3: int, rs1: int, rs2: int, funct7: int) -> int:
    return (funct7 << 25) | (rs2 << 20) | (rs1 << 15) | (funct3 << 12) | (rd << 7) | opcode


def _i_type(opcode: int, rd: int, funct3: int, rs1: int, imm: int) -> int:
    return ((imm & 0xFFF) << 20) | (rs1 << 15) | (funct3 << 12) | (rd << 7) | opcode


def _s_type(opcode: int, funct3: int, rs1: int, rs2: int, imm: int) -> int:
    imm &= 0xFFF
    return (
        (_bits(imm, 11, 5) << 25)
        | (rs2 << 20)
        | (rs1 << 15)
        | (funct3 << 12)
        | (_bits(imm, 4, 0) << 7)
        | opcode
    )


def _b_type(funct3: int, rs1: int, rs2: int, imm: int) -> int:
    imm &= 0x1FFF
    return (
        (_bit(imm, 12) << 31)
        | (_bits(imm, 10, 5) << 25)
        | (rs2 << 20)
        | (rs1 << 15)
        | (funct3 << 12)
        | (_bits(imm, 4, 1) << 8)
        | (_bit(imm, 11) << 7)
        | _OP_BRANCH
    )


def _u_type(opcode: int, rd: int, imm20: int) -> int:
    return ((imm20 & 0xFFFFF) << 12) | (rd << 7) | opcode


def _j_type(rd: int, imm: int) -> int:
    imm &= 0x1FFFFF
    return (
        (_bit(imm, 20) << 31)
        | (_bits(imm, 10, 1) << 21)
        | (_bit(imm, 11) << 20)
        | (_bits(imm, 19, 12) << 12)
        | (rd << 7)
        | _OP_JAL
    )


# --------------------------------------------------------------------------
# RV64C -> RV64I expander
# --------------------------------------------------------------------------


def expand_rvc(insn16: int) -> tuple[bool, int]:
    """Expand a 16-bit RV64C instruction into its 32-bit RV64I equivalent.

    Returns ``(True, insn32)`` for a valid encoding, ``(False, 0)`` otherwise.
    """
    if not isinstance(insn16, int) or isinstance(insn16, bool):
        return INVALID
    if insn16 < 0 or insn16 > 0xFFFF:
        return INVALID

    x = insn16
    quadrant = x & 0x3
    funct3 = _bits(x, 15, 13)
    rd = _bits(x, 11, 7)            # full rd / rs1 field
    rs2 = _bits(x, 6, 2)            # full rs2 field
    rdp = 8 + _bits(x, 4, 2)        # rd' / rs2'
    rs1p = 8 + _bits(x, 9, 7)       # rs1' / rd'

    if quadrant == 0:
        if funct3 == 0b000:  # C.ADDI4SPN -> addi rd', x2, nzuimm
            nzuimm = (
                (_bits(x, 12, 11) << 4)
                | (_bits(x, 10, 7) << 6)
                | (_bit(x, 6) << 2)
                | (_bit(x, 5) << 3)
            )
            if nzuimm == 0:
                return INVALID
            return True, _i_type(_OP_IMM, rdp, 0b000, 2, nzuimm)
        if funct3 in (0b010, 0b110):  # C.LW / C.SW
            uimm = (_bits(x, 12, 10) << 3) | (_bit(x, 6) << 2) | (_bit(x, 5) << 6)
            if funct3 == 0b010:
                return True, _i_type(_OP_LOAD, rdp, 0b010, rs1p, uimm)
            return True, _s_type(_OP_STORE, 0b010, rs1p, rdp, uimm)
        if funct3 in (0b011, 0b111):  # C.LD / C.SD
            uimm = (_bits(x, 12, 10) << 3) | (_bits(x, 6, 5) << 6)
            if funct3 == 0b011:
                return True, _i_type(_OP_LOAD, rdp, 0b011, rs1p, uimm)
            return True, _s_type(_OP_STORE, 0b011, rs1p, rdp, uimm)
        # 001 C.FLD, 100 reserved, 101 C.FSD
        return INVALID

    if quadrant == 1:
        imm6 = _sext((_bit(x, 12) << 5) | _bits(x, 6, 2), 6)
        if funct3 == 0b000:  # C.NOP / C.ADDI (HINTs included)
            return True, _i_type(_OP_IMM, rd, 0b000, rd, imm6)
        if funct3 == 0b001:  # C.ADDIW (RV64)
            if rd == 0:
                return INVALID
            return True, _i_type(_OP_IMM_32, rd, 0b000, rd, imm6)
        if funct3 == 0b010:  # C.LI -> addi rd, x0, imm
            return True, _i_type(_OP_IMM, rd, 0b000, 0, imm6)
        if funct3 == 0b011:
            if rd == 2:  # C.ADDI16SP
                nzimm = _sext(
                    (_bit(x, 12) << 9)
                    | (_bit(x, 6) << 4)
                    | (_bit(x, 5) << 6)
                    | (_bits(x, 4, 3) << 7)
                    | (_bit(x, 2) << 5),
                    10,
                )
                if nzimm == 0:
                    return INVALID
                return True, _i_type(_OP_IMM, 2, 0b000, 2, nzimm)
            # C.LUI
            if imm6 == 0 or rd == 0:
                return INVALID
            return True, _u_type(_OP_LUI, rd, imm6)
        if funct3 == 0b100:
            funct2 = _bits(x, 11, 10)
            shamt = (_bit(x, 12) << 5) | _bits(x, 6, 2)
            if funct2 == 0b00:  # C.SRLI
                return True, _i_type(_OP_IMM, rs1p, 0b101, rs1p, shamt)
            if funct2 == 0b01:  # C.SRAI
                return True, _i_type(_OP_IMM, rs1p, 0b101, rs1p, 0x400 | shamt)
            if funct2 == 0b10:  # C.ANDI
                return True, _i_type(_OP_IMM, rs1p, 0b111, rs1p, imm6)
            sel = _bits(x, 6, 5)
            if _bit(x, 12) == 0:
                # C.SUB, C.XOR, C.OR, C.AND
                f3, f7 = ((0b000, 0x20), (0b100, 0x00), (0b110, 0x00), (0b111, 0x00))[sel]
                return True, _r_type(_OP, rs1p, f3, rs1p, rdp, f7)
            if sel == 0b00:  # C.SUBW
                return True, _r_type(_OP_32, rs1p, 0b000, rs1p, rdp, 0x20)
            if sel == 0b01:  # C.ADDW
                return True, _r_type(_OP_32, rs1p, 0b000, rs1p, rdp, 0x00)
            return INVALID  # reserved
        if funct3 == 0b101:  # C.J -> jal x0, offset
            offset = _sext(
                (_bit(x, 12) << 11)
                | (_bit(x, 11) << 4)
                | (_bits(x, 10, 9) << 8)
                | (_bit(x, 8) << 10)
                | (_bit(x, 7) << 6)
                | (_bit(x, 6) << 7)
                | (_bits(x, 5, 3) << 1)
                | (_bit(x, 2) << 5),
                12,
            )
            return True, _j_type(0, offset)
        # 110 C.BEQZ / 111 C.BNEZ
        offset = _sext(
            (_bit(x, 12) << 8)
            | (_bits(x, 11, 10) << 3)
            | (_bits(x, 6, 5) << 6)
            | (_bits(x, 4, 3) << 1)
            | (_bit(x, 2) << 5),
            9,
        )
        return True, _b_type(0b000 if funct3 == 0b110 else 0b001, rs1p, 0, offset)

    if quadrant == 2:
        if funct3 == 0b000:  # C.SLLI (HINTs included)
            shamt = (_bit(x, 12) << 5) | _bits(x, 6, 2)
            return True, _i_type(_OP_IMM, rd, 0b001, rd, shamt)
        if funct3 == 0b010:  # C.LWSP
            if rd == 0:
                return INVALID
            uimm = (_bit(x, 12) << 5) | (_bits(x, 6, 4) << 2) | (_bits(x, 3, 2) << 6)
            return True, _i_type(_OP_LOAD, rd, 0b010, 2, uimm)
        if funct3 == 0b011:  # C.LDSP
            if rd == 0:
                return INVALID
            uimm = (_bit(x, 12) << 5) | (_bits(x, 6, 5) << 3) | (_bits(x, 4, 2) << 6)
            return True, _i_type(_OP_LOAD, rd, 0b011, 2, uimm)
        if funct3 == 0b100:
            if _bit(x, 12) == 0:
                if rs2 == 0:  # C.JR
                    if rd == 0:
                        return INVALID
                    return True, _i_type(_OP_JALR, 0, 0b000, rd, 0)
                return True, _r_type(_OP, rd, 0b000, 0, rs2, 0x00)  # C.MV
            if rs2 == 0:
                if rd == 0:  # C.EBREAK
                    return True, _INSN32_EBREAK
                return True, _i_type(_OP_JALR, 1, 0b000, rd, 0)  # C.JALR
            return True, _r_type(_OP, rd, 0b000, rd, rs2, 0x00)  # C.ADD
        if funct3 == 0b110:  # C.SWSP
            uimm = (_bits(x, 12, 9) << 2) | (_bits(x, 8, 7) << 6)
            return True, _s_type(_OP_STORE, 0b010, 2, rs2, uimm)
        if funct3 == 0b111:  # C.SDSP
            uimm = (_bits(x, 12, 10) << 3) | (_bits(x, 9, 7) << 6)
            return True, _s_type(_OP_STORE, 0b011, 2, rs2, uimm)
        # 001 C.FLDSP, 101 C.FSDSP
        return INVALID

    return INVALID  # quadrant 3: not a compressed instruction


# --------------------------------------------------------------------------
# Operand validation for encoders
# --------------------------------------------------------------------------


def _check_int(name: str, value: int) -> None:
    if not isinstance(value, int) or isinstance(value, bool):
        raise ValueError(f"{name} must be an int, got {value!r}")


def _reg(name: str, value: int, *, nonzero: bool = False, exclude: tuple[int, ...] = ()) -> int:
    _check_int(name, value)
    if not 0 <= value <= 31:
        raise ValueError(f"{name}=x{value} out of range x0..x31")
    if nonzero and value == 0:
        raise ValueError(f"{name}=x0 is reserved for this instruction")
    if value in exclude:
        raise ValueError(f"{name}=x{value} is not allowed for this instruction")
    return value


def _creg(name: str, value: int) -> int:
    """Validate a compressed register (x8..x15) and return its 3-bit code."""
    _check_int(name, value)
    if not 8 <= value <= 15:
        raise ValueError(f"{name}=x{value} must be in x8..x15")
    return value - 8


def _imm(name: str, value: int, lo: int, hi: int, *, align: int = 1, nonzero: bool = False) -> int:
    _check_int(name, value)
    if not lo <= value <= hi:
        raise ValueError(f"{name}={value} out of range [{lo}, {hi}]")
    if value % align:
        raise ValueError(f"{name}={value} must be a multiple of {align}")
    if nonzero and value == 0:
        raise ValueError(f"{name}=0 is reserved for this instruction")
    return value


# --------------------------------------------------------------------------
# RV64C 16-bit encoders
# --------------------------------------------------------------------------

# Quadrant 0 -----------------------------------------------------------------


def c_addi4spn(rd: int, nzuimm: int) -> int:
    """C.ADDI4SPN rd', nzuimm  ->  addi rd', x2, nzuimm (nzuimm in 4..1020, x4)."""
    r = _creg("rd", rd)
    u = _imm("nzuimm", nzuimm, 0, 1020, align=4, nonzero=True)
    return (
        (0b000 << 13)
        | (_bits(u, 5, 4) << 11)
        | (_bits(u, 9, 6) << 7)
        | (_bit(u, 2) << 6)
        | (_bit(u, 3) << 5)
        | (r << 2)
        | 0b00
    )


def _c_lsw(funct3: int, rd_rs2: int, rs1: int, uimm: int) -> int:
    return (
        (funct3 << 13)
        | (_bits(uimm, 5, 3) << 10)
        | (rs1 << 7)
        | (_bit(uimm, 2) << 6)
        | (_bit(uimm, 6) << 5)
        | (rd_rs2 << 2)
        | 0b00
    )


def _c_lsd(funct3: int, rd_rs2: int, rs1: int, uimm: int) -> int:
    return (
        (funct3 << 13)
        | (_bits(uimm, 5, 3) << 10)
        | (rs1 << 7)
        | (_bits(uimm, 7, 6) << 5)
        | (rd_rs2 << 2)
        | 0b00
    )


def c_lw(rd: int, rs1: int, uimm: int) -> int:
    """C.LW rd', uimm(rs1')  (uimm in 0..124, x4)."""
    return _c_lsw(0b010, _creg("rd", rd), _creg("rs1", rs1), _imm("uimm", uimm, 0, 124, align=4))


def c_ld(rd: int, rs1: int, uimm: int) -> int:
    """C.LD rd', uimm(rs1')  (uimm in 0..248, x8)."""
    return _c_lsd(0b011, _creg("rd", rd), _creg("rs1", rs1), _imm("uimm", uimm, 0, 248, align=8))


def c_sw(rs2: int, rs1: int, uimm: int) -> int:
    """C.SW rs2', uimm(rs1')  (uimm in 0..124, x4)."""
    return _c_lsw(0b110, _creg("rs2", rs2), _creg("rs1", rs1), _imm("uimm", uimm, 0, 124, align=4))


def c_sd(rs2: int, rs1: int, uimm: int) -> int:
    """C.SD rs2', uimm(rs1')  (uimm in 0..248, x8)."""
    return _c_lsd(0b111, _creg("rs2", rs2), _creg("rs1", rs1), _imm("uimm", uimm, 0, 248, align=8))


# Quadrant 1 -----------------------------------------------------------------


def _ci(funct3: int, rd: int, imm6: int, quadrant: int) -> int:
    return (funct3 << 13) | (_bit(imm6, 5) << 12) | (rd << 7) | (_bits(imm6, 4, 0) << 2) | quadrant


def c_nop() -> int:
    """C.NOP  ->  addi x0, x0, 0."""
    return _ci(0b000, 0, 0, 0b01)


def c_addi(rd: int, imm: int) -> int:
    """C.ADDI rd, imm  (imm in -32..31; rd=x0 or imm=0 are HINT forms)."""
    return _ci(0b000, _reg("rd", rd), _imm("imm", imm, -32, 31), 0b01)


def c_addiw(rd: int, imm: int) -> int:
    """C.ADDIW rd, imm  (rd != x0, imm in -32..31)."""
    return _ci(0b001, _reg("rd", rd, nonzero=True), _imm("imm", imm, -32, 31), 0b01)


def c_li(rd: int, imm: int) -> int:
    """C.LI rd, imm  ->  addi rd, x0, imm  (rd=x0 is a HINT form)."""
    return _ci(0b010, _reg("rd", rd), _imm("imm", imm, -32, 31), 0b01)


def c_addi16sp(nzimm: int) -> int:
    """C.ADDI16SP nzimm  ->  addi x2, x2, nzimm  (nzimm in -512..496, x16, != 0)."""
    v = _imm("nzimm", nzimm, -512, 496, align=16, nonzero=True)
    return (
        (0b011 << 13)
        | (_bit(v, 9) << 12)
        | (2 << 7)
        | (_bit(v, 4) << 6)
        | (_bit(v, 6) << 5)
        | (_bits(v, 8, 7) << 3)
        | (_bit(v, 5) << 2)
        | 0b01
    )


def c_lui(rd: int, nzimm: int) -> int:
    """C.LUI rd, nzimm  ->  lui rd, nzimm.

    ``nzimm`` is the 6-bit signed upper immediate (-32..31, != 0), i.e. the
    value of bits [17:12] of the loaded constant; rd must not be x0 or x2.
    """
    r = _reg("rd", rd, nonzero=True, exclude=(2,))
    v = _imm("nzimm", nzimm, -32, 31, nonzero=True)
    return _ci(0b011, r, v, 0b01)


def _c_shift_imm(funct2: int, rd: int, shamt: int) -> int:
    r = _creg("rd", rd)
    s = _imm("shamt", shamt, 0, 63)
    return (0b100 << 13) | (_bit(s, 5) << 12) | (funct2 << 10) | (r << 7) | (_bits(s, 4, 0) << 2) | 0b01


def c_srli(rd: int, shamt: int) -> int:
    """C.SRLI rd', shamt  (shamt in 0..63; shamt=0 is a HINT form)."""
    return _c_shift_imm(0b00, rd, shamt)


def c_srai(rd: int, shamt: int) -> int:
    """C.SRAI rd', shamt  (shamt in 0..63; shamt=0 is a HINT form)."""
    return _c_shift_imm(0b01, rd, shamt)


def c_andi(rd: int, imm: int) -> int:
    """C.ANDI rd', imm  (imm in -32..31)."""
    r = _creg("rd", rd)
    v = _imm("imm", imm, -32, 31)
    return (0b100 << 13) | (_bit(v, 5) << 12) | (0b10 << 10) | (r << 7) | (_bits(v, 4, 0) << 2) | 0b01


def _c_arith(bit12: int, sel: int, rd: int, rs2: int) -> int:
    r1 = _creg("rd", rd)
    r2 = _creg("rs2", rs2)
    return (0b100 << 13) | (bit12 << 12) | (0b11 << 10) | (r1 << 7) | (sel << 5) | (r2 << 2) | 0b01


def c_sub(rd: int, rs2: int) -> int:
    """C.SUB rd', rs2'."""
    return _c_arith(0, 0b00, rd, rs2)


def c_xor(rd: int, rs2: int) -> int:
    """C.XOR rd', rs2'."""
    return _c_arith(0, 0b01, rd, rs2)


def c_or(rd: int, rs2: int) -> int:
    """C.OR rd', rs2'."""
    return _c_arith(0, 0b10, rd, rs2)


def c_and(rd: int, rs2: int) -> int:
    """C.AND rd', rs2'."""
    return _c_arith(0, 0b11, rd, rs2)


def c_subw(rd: int, rs2: int) -> int:
    """C.SUBW rd', rs2'."""
    return _c_arith(1, 0b00, rd, rs2)


def c_addw(rd: int, rs2: int) -> int:
    """C.ADDW rd', rs2'."""
    return _c_arith(1, 0b01, rd, rs2)


def c_j(offset: int) -> int:
    """C.J offset  ->  jal x0, offset  (offset in -2048..2046, even)."""
    v = _imm("offset", offset, -2048, 2046, align=2)
    return (
        (0b101 << 13)
        | (_bit(v, 11) << 12)
        | (_bit(v, 4) << 11)
        | (_bits(v, 9, 8) << 9)
        | (_bit(v, 10) << 8)
        | (_bit(v, 6) << 7)
        | (_bit(v, 7) << 6)
        | (_bits(v, 3, 1) << 3)
        | (_bit(v, 5) << 2)
        | 0b01
    )


def _c_branch(funct3: int, rs1: int, offset: int) -> int:
    r = _creg("rs1", rs1)
    v = _imm("offset", offset, -256, 254, align=2)
    return (
        (funct3 << 13)
        | (_bit(v, 8) << 12)
        | (_bits(v, 4, 3) << 10)
        | (r << 7)
        | (_bits(v, 7, 6) << 5)
        | (_bits(v, 2, 1) << 3)
        | (_bit(v, 5) << 2)
        | 0b01
    )


def c_beqz(rs1: int, offset: int) -> int:
    """C.BEQZ rs1', offset  (offset in -256..254, even)."""
    return _c_branch(0b110, rs1, offset)


def c_bnez(rs1: int, offset: int) -> int:
    """C.BNEZ rs1', offset  (offset in -256..254, even)."""
    return _c_branch(0b111, rs1, offset)


# Quadrant 2 -----------------------------------------------------------------


def c_slli(rd: int, shamt: int) -> int:
    """C.SLLI rd, shamt  (shamt in 0..63; rd=x0 or shamt=0 are HINT forms)."""
    return _ci(0b000, _reg("rd", rd), _imm("shamt", shamt, 0, 63), 0b10)


def c_lwsp(rd: int, uimm: int) -> int:
    """C.LWSP rd, uimm(x2)  (rd != x0, uimm in 0..252, x4)."""
    r = _reg("rd", rd, nonzero=True)
    u = _imm("uimm", uimm, 0, 252, align=4)
    return (0b010 << 13) | (_bit(u, 5) << 12) | (r << 7) | (_bits(u, 4, 2) << 4) | (_bits(u, 7, 6) << 2) | 0b10


def c_ldsp(rd: int, uimm: int) -> int:
    """C.LDSP rd, uimm(x2)  (rd != x0, uimm in 0..504, x8)."""
    r = _reg("rd", rd, nonzero=True)
    u = _imm("uimm", uimm, 0, 504, align=8)
    return (0b011 << 13) | (_bit(u, 5) << 12) | (r << 7) | (_bits(u, 4, 3) << 5) | (_bits(u, 8, 6) << 2) | 0b10


def _cr(bit12: int, rd_rs1: int, rs2: int) -> int:
    return (0b100 << 13) | (bit12 << 12) | (rd_rs1 << 7) | (rs2 << 2) | 0b10


def c_jr(rs1: int) -> int:
    """C.JR rs1  ->  jalr x0, 0(rs1)  (rs1 != x0)."""
    return _cr(0, _reg("rs1", rs1, nonzero=True), 0)


def c_mv(rd: int, rs2: int) -> int:
    """C.MV rd, rs2  ->  add rd, x0, rs2  (rs2 != x0; rd=x0 is a HINT form)."""
    return _cr(0, _reg("rd", rd), _reg("rs2", rs2, nonzero=True))


def c_ebreak() -> int:
    """C.EBREAK  ->  ebreak."""
    return _cr(1, 0, 0)


def c_jalr(rs1: int) -> int:
    """C.JALR rs1  ->  jalr x1, 0(rs1)  (rs1 != x0)."""
    return _cr(1, _reg("rs1", rs1, nonzero=True), 0)


def c_add(rd: int, rs2: int) -> int:
    """C.ADD rd, rs2  ->  add rd, rd, rs2  (rs2 != x0; rd=x0 is a HINT form)."""
    return _cr(1, _reg("rd", rd), _reg("rs2", rs2, nonzero=True))


def c_swsp(rs2: int, uimm: int) -> int:
    """C.SWSP rs2, uimm(x2)  (uimm in 0..252, x4)."""
    r = _reg("rs2", rs2)
    u = _imm("uimm", uimm, 0, 252, align=4)
    return (0b110 << 13) | (_bits(u, 5, 2) << 9) | (_bits(u, 7, 6) << 7) | (r << 2) | 0b10


def c_sdsp(rs2: int, uimm: int) -> int:
    """C.SDSP rs2, uimm(x2)  (uimm in 0..504, x8)."""
    r = _reg("rs2", rs2)
    u = _imm("uimm", uimm, 0, 504, align=8)
    return (0b111 << 13) | (_bits(u, 5, 3) << 10) | (_bits(u, 8, 6) << 7) | (r << 2) | 0b10


ENCODERS = {
    "C.ADDI4SPN": c_addi4spn, "C.LW": c_lw, "C.LD": c_ld, "C.SW": c_sw, "C.SD": c_sd,
    "C.NOP": c_nop, "C.ADDI": c_addi, "C.ADDIW": c_addiw, "C.LI": c_li,
    "C.ADDI16SP": c_addi16sp, "C.LUI": c_lui,
    "C.SRLI": c_srli, "C.SRAI": c_srai, "C.ANDI": c_andi,
    "C.SUB": c_sub, "C.XOR": c_xor, "C.OR": c_or, "C.AND": c_and,
    "C.SUBW": c_subw, "C.ADDW": c_addw,
    "C.J": c_j, "C.BEQZ": c_beqz, "C.BNEZ": c_bnez,
    "C.SLLI": c_slli, "C.LWSP": c_lwsp, "C.LDSP": c_ldsp,
    "C.JR": c_jr, "C.MV": c_mv, "C.EBREAK": c_ebreak, "C.JALR": c_jalr,
    "C.ADD": c_add, "C.SWSP": c_swsp, "C.SDSP": c_sdsp,
}


# --------------------------------------------------------------------------
# Mixed 16/32-bit instruction stream packer
# --------------------------------------------------------------------------


def pack_mixed_stream(items: list[tuple[int, int]]) -> bytes:
    """Pack ``(bits_width, insn_val)`` items into little-endian bytes.

    ``bits_width`` must be 16 or 32. The value must fit the width and carry
    the matching RISC-V length encoding (16-bit: bits[1:0] != 0b11; 32-bit:
    bits[1:0] == 0b11 and bits[4:2] != 0b111), otherwise a fetch unit would
    split the stream at the wrong boundaries. Raises ``ValueError``.
    """
    out = bytearray()
    for idx, item in enumerate(items):
        try:
            width, value = item
        except (TypeError, ValueError):
            raise ValueError(f"item {idx}: expected (bits_width, insn_val), got {item!r}") from None
        _check_int(f"item {idx} insn_val", value)
        if width == 16:
            if not 0 <= value <= 0xFFFF:
                raise ValueError(f"item {idx}: 16-bit value 0x{value:x} out of range")
            if value & 0x3 == 0x3:
                raise ValueError(f"item {idx}: 0x{value:04x} has bits[1:0]=0b11 (not a 16-bit instruction)")
            out += value.to_bytes(2, "little")
        elif width == 32:
            if not 0 <= value <= 0xFFFFFFFF:
                raise ValueError(f"item {idx}: 32-bit value 0x{value:x} out of range")
            if value & 0x3 != 0x3 or _bits(value, 4, 2) == 0b111:
                raise ValueError(f"item {idx}: 0x{value:08x} is not a 32-bit length encoding")
            out += value.to_bytes(4, "little")
        else:
            raise ValueError(f"item {idx}: bits_width must be 16 or 32, got {width!r}")
    return bytes(out)


# --------------------------------------------------------------------------
# Self-test
# --------------------------------------------------------------------------


def _self_test() -> int:  # noqa: C901 - linear list of checks
    failures: list[str] = []
    checks = 0

    def check(cond: bool, msg: str) -> None:
        nonlocal checks
        checks += 1
        if not cond:
            failures.append(msg)

    creg = range(8, 16)
    xreg = range(32)
    nzreg = range(1, 32)
    imm6 = range(-32, 32)
    shamt6 = range(64)

    # Expected 32-bit forms, written independently from the operand semantics.
    def addi(rd, rs1, imm):
        return _i_type(_OP_IMM, rd, 0, rs1, imm)

    # mnemonic -> (operand tuples, expected-insn32 builder)
    cases = {
        "C.ADDI4SPN": ([(r, u) for r in creg for u in range(4, 1021, 4)],
                       lambda r, u: addi(r, 2, u)),
        "C.LW": ([(d, s, u) for d in creg for s in creg for u in range(0, 125, 4)],
                 lambda d, s, u: _i_type(_OP_LOAD, d, 2, s, u)),
        "C.LD": ([(d, s, u) for d in creg for s in creg for u in range(0, 249, 8)],
                 lambda d, s, u: _i_type(_OP_LOAD, d, 3, s, u)),
        "C.SW": ([(t, s, u) for t in creg for s in creg for u in range(0, 125, 4)],
                 lambda t, s, u: _s_type(_OP_STORE, 2, s, t, u)),
        "C.SD": ([(t, s, u) for t in creg for s in creg for u in range(0, 249, 8)],
                 lambda t, s, u: _s_type(_OP_STORE, 3, s, t, u)),
        "C.NOP": ([()], lambda: 0x00000013),
        "C.ADDI": ([(r, i) for r in xreg for i in imm6], lambda r, i: addi(r, r, i)),
        "C.ADDIW": ([(r, i) for r in nzreg for i in imm6],
                    lambda r, i: _i_type(_OP_IMM_32, r, 0, r, i)),
        "C.LI": ([(r, i) for r in xreg for i in imm6], lambda r, i: addi(r, 0, i)),
        "C.ADDI16SP": ([(i,) for i in range(-512, 497, 16) if i],
                       lambda i: addi(2, 2, i)),
        "C.LUI": ([(r, i) for r in nzreg if r != 2 for i in imm6 if i],
                  lambda r, i: _u_type(_OP_LUI, r, i)),
        "C.SRLI": ([(r, s) for r in creg for s in shamt6],
                   lambda r, s: _i_type(_OP_IMM, r, 5, r, s)),
        "C.SRAI": ([(r, s) for r in creg for s in shamt6],
                   lambda r, s: _i_type(_OP_IMM, r, 5, r, 0x400 | s)),
        "C.ANDI": ([(r, i) for r in creg for i in imm6],
                   lambda r, i: _i_type(_OP_IMM, r, 7, r, i)),
        "C.SUB": ([(a, b) for a in creg for b in creg], lambda a, b: _r_type(_OP, a, 0, a, b, 0x20)),
        "C.XOR": ([(a, b) for a in creg for b in creg], lambda a, b: _r_type(_OP, a, 4, a, b, 0)),
        "C.OR": ([(a, b) for a in creg for b in creg], lambda a, b: _r_type(_OP, a, 6, a, b, 0)),
        "C.AND": ([(a, b) for a in creg for b in creg], lambda a, b: _r_type(_OP, a, 7, a, b, 0)),
        "C.SUBW": ([(a, b) for a in creg for b in creg], lambda a, b: _r_type(_OP_32, a, 0, a, b, 0x20)),
        "C.ADDW": ([(a, b) for a in creg for b in creg], lambda a, b: _r_type(_OP_32, a, 0, a, b, 0)),
        "C.J": ([(o,) for o in range(-2048, 2047, 2)], lambda o: _j_type(0, o)),
        "C.BEQZ": ([(r, o) for r in creg for o in range(-256, 255, 2)],
                   lambda r, o: _b_type(0, r, 0, o)),
        "C.BNEZ": ([(r, o) for r in creg for o in range(-256, 255, 2)],
                   lambda r, o: _b_type(1, r, 0, o)),
        "C.SLLI": ([(r, s) for r in xreg for s in shamt6],
                   lambda r, s: _i_type(_OP_IMM, r, 1, r, s)),
        "C.LWSP": ([(r, u) for r in nzreg for u in range(0, 253, 4)],
                   lambda r, u: _i_type(_OP_LOAD, r, 2, 2, u)),
        "C.LDSP": ([(r, u) for r in nzreg for u in range(0, 505, 8)],
                   lambda r, u: _i_type(_OP_LOAD, r, 3, 2, u)),
        "C.JR": ([(r,) for r in nzreg], lambda r: _i_type(_OP_JALR, 0, 0, r, 0)),
        "C.MV": ([(d, s) for d in xreg for s in nzreg], lambda d, s: _r_type(_OP, d, 0, 0, s, 0)),
        "C.EBREAK": ([()], lambda: 0x00100073),
        "C.JALR": ([(r,) for r in nzreg], lambda r: _i_type(_OP_JALR, 1, 0, r, 0)),
        "C.ADD": ([(d, s) for d in xreg for s in nzreg], lambda d, s: _r_type(_OP, d, 0, d, s, 0)),
        "C.SWSP": ([(r, u) for r in xreg for u in range(0, 253, 4)],
                   lambda r, u: _s_type(_OP_STORE, 2, 2, r, u)),
        "C.SDSP": ([(r, u) for r in xreg for u in range(0, 505, 8)],
                   lambda r, u: _s_type(_OP_STORE, 3, 2, r, u)),
    }
    check(set(cases) == set(ENCODERS), f"case table / ENCODERS mismatch: {set(cases) ^ set(ENCODERS)}")

    # 1. Round-trip every encoder over its full legal operand domain.
    legal: dict[int, int] = {}
    for name, (operand_list, expect) in cases.items():
        enc = ENCODERS[name]
        bad = 0
        for ops in operand_list:
            insn16 = enc(*ops)
            want = expect(*ops) & 0xFFFFFFFF
            got = expand_rvc(insn16)
            if got != (True, want):
                bad += 1
                if bad <= 3:
                    failures.append(
                        f"{name}{ops}: 0x{insn16:04x} -> {got[0]}, 0x{got[1]:08x}; want 0x{want:08x}")
            prev = legal.setdefault(insn16, want)
            if prev != want:
                failures.append(f"{name}{ops}: 0x{insn16:04x} conflicting expansions")
        checks += len(operand_list)
        print(f"  {name:<11} {len(operand_list):5d} encodings  {'ok' if bad == 0 else f'{bad} FAILED'}")

    # 2. Golden vectors (cross-checked against llvm-mc -triple=riscv64 -mattr=+c).
    golden = [
        (c_addi4spn(8, 16), 0x0800, 0x01010413),      # c.addi4spn s0, sp, 16
        (c_addi4spn(15, 1020), 0x1FFC, 0x3FC10793),   # c.addi4spn a5, sp, 1020
        (c_lw(10, 11, 4), 0x41C8, 0x0045A503),        # c.lw a0, 4(a1)
        (c_lw(15, 8, 124), 0x5C7C, 0x07C42783),       # c.lw a5, 124(s0)
        (c_ld(10, 11, 248), 0x7DE8, 0x0F85B503),      # c.ld a0, 248(a1)
        (c_sw(10, 11, 64), 0xC1A8, 0x04A5A023),       # c.sw a0, 64(a1)
        (c_sd(9, 14, 8), 0xE704, 0x00973423),         # c.sd s1, 8(a4)
        (c_nop(), 0x0001, 0x00000013),                # c.nop
        (c_addi(10, -1), 0x157D, 0xFFF50513),         # c.addi a0, -1
        (c_addiw(10, 1), 0x2505, 0x0015051B),         # c.addiw a0, 1
        (c_li(10, 31), 0x457D, 0x01F00513),           # c.li a0, 31
        (c_addi16sp(-512), 0x7101, 0xE0010113),       # c.addi16sp sp, -512
        (c_addi16sp(496), 0x617D, 0x1F010113),        # c.addi16sp sp, 496
        (c_lui(10, 1), 0x6505, 0x00001537),           # c.lui a0, 1
        (c_lui(31, -32), 0x7F81, 0xFFFE0FB7),         # c.lui t6, 0xfffe0
        (c_srli(8, 63), 0x907D, 0x03F45413),          # c.srli s0, 63
        (c_srai(9, 32), 0x9481, 0x4204D493),          # c.srai s1, 32
        (c_andi(10, -32), 0x9901, 0xFE057513),        # c.andi a0, -32
        (c_sub(8, 9), 0x8C05, 0x40940433),            # c.sub s0, s1
        (c_xor(10, 11), 0x8D2D, 0x00B54533),          # c.xor a0, a1
        (c_or(12, 13), 0x8E55, 0x00D66633),           # c.or a2, a3
        (c_and(14, 15), 0x8F7D, 0x00F77733),          # c.and a4, a5
        (c_subw(8, 15), 0x9C1D, 0x40F4043B),          # c.subw s0, a5
        (c_addw(10, 11), 0x9D2D, 0x00B5053B),         # c.addw a0, a1
        (c_j(-2048), 0xB001, 0x801FF06F),             # c.j -2048
        (c_j(2046), 0xAFFD, 0x7FE0006F),              # c.j 2046
        (c_beqz(10, -256), 0xD101, 0xF00500E3),       # c.beqz a0, -256
        (c_bnez(15, 254), 0xEFFD, 0x0E079F63),        # c.bnez a5, 254
        (c_slli(10, 63), 0x157E, 0x03F51513),         # c.slli a0, 63
        (c_lwsp(10, 252), 0x557E, 0x0FC12503),        # c.lwsp a0, 252(sp)
        (c_ldsp(1, 504), 0x70FE, 0x1F813083),         # c.ldsp ra, 504(sp)
        (c_jr(1), 0x8082, 0x00008067),                # c.jr ra
        (c_mv(10, 11), 0x852E, 0x00B00533),           # c.mv a0, a1
        (c_ebreak(), 0x9002, 0x00100073),             # c.ebreak
        (c_jalr(5), 0x9282, 0x000280E7),              # c.jalr t0
        (c_add(10, 11), 0x952E, 0x00B50533),          # c.add a0, a1
        (c_swsp(10, 252), 0xDFAA, 0x0EA12E23),        # c.swsp a0, 252(sp)
        (c_sdsp(1, 504), 0xFF86, 0x1E113C23),         # c.sdsp ra, 504(sp)
    ]
    for got16, want16, want32 in golden:
        check(got16 == want16, f"golden encode: got 0x{got16:04x}, want 0x{want16:04x}")
        check(expand_rvc(want16) == (True, want32),
              f"golden expand 0x{want16:04x}: got {expand_rvc(want16)}, want 0x{want32:08x}")

    # 3. Explicitly listed illegal / reserved encodings must give (False, 0).
    illegal = {
        "all-zero (C.ADDI4SPN nzuimm=0)": 0x0000,
        "C.ADDI4SPN nzuimm=0, rd'=a5": 0x001C,
        "C.FLD": 0x2000,
        "Q0 funct3=100 reserved": 0x8000,
        "C.FSD": 0xA000,
        "C.ADDIW rd=x0": 0x2001 | (1 << 2),
        "C.ADDIW rd=x0 imm=0": 0x2001,
        "C.ADDI16SP nzimm=0": 0x6101,
        "C.LUI nzimm=0 rd=a0": 0x6501,
        "C.LUI rd=x0 nzimm=1": 0x6005,
        "C.LUI rd=x0 nzimm=0": 0x6001,
        "C.SUBW/ADDW reserved sel=10": 0x9C41,
        "C.SUBW/ADDW reserved sel=11": 0x9C61,
        "C.FLDSP": 0x2002,
        "C.LWSP rd=x0": 0x4002,
        "C.LWSP rd=x0 uimm=252": 0x507E,
        "C.LDSP rd=x0": 0x6002,
        "C.LDSP rd=x0 uimm=504": 0x707E,
        "C.JR rs1=x0": 0x8002,
        "C.FSDSP": 0xA002,
        "quadrant 3 (32-bit)": 0x0013,
        "quadrant 3 all-ones": 0xFFFF,
    }
    for desc, insn16 in illegal.items():
        check(expand_rvc(insn16) == INVALID, f"illegal {desc} 0x{insn16:04x} -> {expand_rvc(insn16)}")
    for bogus in (-1, 0x10000, 1 << 40, True, None, "0x0001", 1.0):
        check(expand_rvc(bogus) == INVALID, f"non-16-bit input {bogus!r} accepted")

    # 4. Exhaustive sweep: valid <=> produced by an encoder; invalid -> (False, 0).
    n_valid = 0
    for insn16 in range(1 << 16):
        got = expand_rvc(insn16)
        if insn16 in legal:
            n_valid += 1
            check(got == (True, legal[insn16]), f"sweep 0x{insn16:04x}: {got}, want 0x{legal[insn16]:08x}")
        else:
            check(got == INVALID, f"sweep 0x{insn16:04x}: not encodable but expanded to {got}")
    print(f"  exhaustive sweep: {n_valid} valid / {(1 << 16) - n_valid} invalid of 65536")

    # 5. Encoders reject reserved / out-of-range operands.
    def raises(fn, *args) -> bool:
        try:
            fn(*args)
        except ValueError:
            return True
        return False

    bad_calls = [
        (c_addi4spn, 8, 0), (c_addi4spn, 7, 4), (c_addi4spn, 8, 6), (c_addi4spn, 8, 1024),
        (c_lw, 8, 8, 2), (c_lw, 8, 8, 128), (c_lw, 16, 8, 0), (c_ld, 8, 8, 4), (c_ld, 8, 8, 256),
        (c_sw, 8, 7, 0), (c_sd, 8, 8, -8),
        (c_addi, 1, 32), (c_addi, 32, 0), (c_addiw, 0, 1), (c_li, 1, -33),
        (c_addi16sp, 0), (c_addi16sp, 8), (c_addi16sp, 512), (c_addi16sp, -528),
        (c_lui, 0, 1), (c_lui, 2, 1), (c_lui, 1, 0), (c_lui, 1, 32),
        (c_srli, 8, 64), (c_srai, 1, 1), (c_andi, 8, 32), (c_sub, 8, 16), (c_addw, 0, 8),
        (c_j, 1), (c_j, 2048), (c_j, -2050), (c_beqz, 8, 256), (c_bnez, 8, 3), (c_bnez, 1, 0),
        (c_slli, 1, 64), (c_lwsp, 0, 0), (c_lwsp, 1, 256), (c_ldsp, 0, 8), (c_ldsp, 1, 4),
        (c_jr, 0), (c_jalr, 0), (c_mv, 1, 0), (c_add, 1, 0), (c_swsp, 1, 2), (c_sdsp, 1, 512),
        (c_addi, True, 0), (c_li, 1, 1.0),
    ]
    for fn, *args in bad_calls:
        check(raises(fn, *args), f"{fn.__name__}{tuple(args)} did not raise ValueError")

    # 6. pack_mixed_stream.
    stream = pack_mixed_stream([(16, c_nop()), (32, 0x00100073), (16, c_ebreak()), (32, 0xFFF50513)])
    check(stream == bytes.fromhex("0100" "73001000" "0290" "1305f5ff"), f"pack: {stream.hex()}")
    check(pack_mixed_stream([]) == b"", "pack: empty list")
    check(pack_mixed_stream([(16, 0x0000)]) == b"\x00\x00", "pack: illegal 16-bit zero")
    # Walk the packed stream back using the RISC-V length encoding.
    items = [(16, c_li(10, 5)), (32, _i_type(_OP_IMM, 11, 0, 10, 7)), (16, c_add(10, 11)),
             (16, c_j(-6)), (32, _INSN32_EBREAK)]
    blob = pack_mixed_stream(items)
    walked, pc = [], 0
    while pc < len(blob):
        half = int.from_bytes(blob[pc:pc + 2], "little")
        if half & 3 == 3:
            walked.append((32, int.from_bytes(blob[pc:pc + 4], "little")))
            pc += 4
        else:
            walked.append((16, half))
            pc += 2
    check(walked == items and len(blob) == 14, f"pack: walk-back mismatch {walked}")
    for bad in ([(8, 0)], [(16, 0x10000)], [(16, 0x0003)], [(32, 0x0001)], [(32, 0x1F)],
                [(32, 1 << 32)], [(16, -1)], [(16,)], [(16, 1.0)]):
        check(raises(pack_mixed_stream, bad), f"pack_mixed_stream({bad}) did not raise")

    if failures:
        print(f"FAIL: {len(failures)} of {checks} checks failed")
        for msg in failures[:50]:
            print("  " + msg)
        return 1
    print(f"PASS: all {checks} checks passed")
    return 0


if __name__ == "__main__":
    import sys

    print("rvc_helpers self-test")
    sys.exit(_self_test())
