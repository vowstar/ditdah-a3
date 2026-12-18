#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""RV64F / RV64D / Zfhmin / Zfa instruction encoders and IEEE-754 golden helpers.

The module is fully deterministic and depends only on the Python standard
library.  It provides:

* Exact 32-bit encoders for every RV64F, RV64D, Zfhmin and Zfa instruction
  listed in ``INSTRUCTIONS`` plus the CSR accessors used for FCSR / FRM /
  FFLAGS (CSRRW, CSRRS, CSRRWI and the usual pseudo-instructions).
* NaN-boxing helpers for a 64-bit FLEN register file.
* The FLI.S / FLI.D constant tables defined by the Zfa extension.
* Bit-exact IEEE-754 reference models (classification, comparisons,
  min/max, sign injection, rounding, conversions) returning
  ``(result, fflags)`` pairs suitable for golden comparisons.

Run ``python3 -B fp_ext_helpers.py`` to execute the built-in self-test.  When
an external RISC-V assembler (``llvm-mc``) is found on ``PATH`` every encoder
is additionally cross-checked against it.  Set ``FP_EXT_ASM`` to an
alternative assembler executable, or to ``none`` to skip the cross-check.
"""

import math
import os
import random
import shutil
import struct
import subprocess
import sys
from fractions import Fraction

# ---------------------------------------------------------------------------
# Basic constants
# ---------------------------------------------------------------------------

XLEN = 64
FLEN = 64
MASK16 = 0xFFFF
MASK32 = 0xFFFFFFFF
MASK64 = 0xFFFFFFFFFFFFFFFF

# Major opcodes
OPC_LOAD_FP = 0b0000111
OPC_STORE_FP = 0b0100111
OPC_MADD = 0b1000011
OPC_MSUB = 0b1000111
OPC_NMSUB = 0b1001011
OPC_NMADD = 0b1001111
OPC_OP_FP = 0b1010011
OPC_SYSTEM = 0b1110011

# Floating-point format field (fmt / funct2)
FMT_S = 0b00
FMT_D = 0b01
FMT_H = 0b10
FMT_Q = 0b11

# Memory access widths (funct3 of LOAD-FP / STORE-FP)
WIDTH_H = 0b001
WIDTH_W = 0b010
WIDTH_D = 0b011

# Rounding modes
RM_RNE = 0b000
RM_RTZ = 0b001
RM_RDN = 0b010
RM_RUP = 0b011
RM_RMM = 0b100
RM_DYN = 0b111
RM_NAMES = {RM_RNE: "rne", RM_RTZ: "rtz", RM_RDN: "rdn",
            RM_RUP: "rup", RM_RMM: "rmm", RM_DYN: "dyn"}
RM_BY_NAME = {v: k for k, v in RM_NAMES.items()}
STATIC_RMS = (RM_RNE, RM_RTZ, RM_RDN, RM_RUP, RM_RMM)
VALID_RMS = STATIC_RMS + (RM_DYN,)

# Accrued exception flags (FFLAGS bit positions)
FFLAG_NX = 0x01  # inexact
FFLAG_UF = 0x02  # underflow
FFLAG_OF = 0x04  # overflow
FFLAG_DZ = 0x08  # divide by zero
FFLAG_NV = 0x10  # invalid operation

# Floating-point CSRs
CSR_FFLAGS = 0x001
CSR_FRM = 0x002
CSR_FCSR = 0x003
CSR_NAMES = {CSR_FFLAGS: "fflags", CSR_FRM: "frm", CSR_FCSR: "fcsr"}

# FCLASS result bits
FCLASS_NEG_INF = 1 << 0
FCLASS_NEG_NORMAL = 1 << 1
FCLASS_NEG_SUBNORMAL = 1 << 2
FCLASS_NEG_ZERO = 1 << 3
FCLASS_POS_ZERO = 1 << 4
FCLASS_POS_SUBNORMAL = 1 << 5
FCLASS_POS_NORMAL = 1 << 6
FCLASS_POS_INF = 1 << 7
FCLASS_SNAN = 1 << 8
FCLASS_QNAN = 1 << 9

# Canonical quiet NaNs
CANON_QNAN_F16 = 0x7E00
CANON_QNAN_F32 = 0x7FC00000
CANON_QNAN_F64 = 0x7FF8000000000000

# IEEE-754 binary formats: name -> (total bits, exponent bits, fraction bits)
FMT_INFO = {"H": (16, 5, 10), "S": (32, 8, 23), "D": (64, 11, 52)}
CANON_QNAN = {"H": CANON_QNAN_F16, "S": CANON_QNAN_F32, "D": CANON_QNAN_F64}

# ---------------------------------------------------------------------------
# Register / operand parsing
# ---------------------------------------------------------------------------

_X_ABI = ["zero", "ra", "sp", "gp", "tp", "t0", "t1", "t2",
          "s0", "s1", "a0", "a1", "a2", "a3", "a4", "a5",
          "a6", "a7", "s2", "s3", "s4", "s5", "s6", "s7",
          "s8", "s9", "s10", "s11", "t3", "t4", "t5", "t6"]
_F_ABI = ["ft0", "ft1", "ft2", "ft3", "ft4", "ft5", "ft6", "ft7",
          "fs0", "fs1", "fa0", "fa1", "fa2", "fa3", "fa4", "fa5",
          "fa6", "fa7", "fs2", "fs3", "fs4", "fs5", "fs6", "fs7",
          "fs8", "fs9", "fs10", "fs11", "ft8", "ft9", "ft10", "ft11"]
_X_NAMES = {n: i for i, n in enumerate(_X_ABI)}
_X_NAMES.update({"x%d" % i: i for i in range(32)})
_X_NAMES["fp"] = 8
_F_NAMES = {n: i for i, n in enumerate(_F_ABI)}
_F_NAMES.update({"f%d" % i: i for i in range(32)})


def _reg(value, names, cls):
    if isinstance(value, bool):
        raise TypeError("%s register must be int or name, got bool" % cls)
    if isinstance(value, int):
        if not 0 <= value <= 31:
            raise ValueError("%s register index out of range: %r" % (cls, value))
        return value
    if isinstance(value, str):
        key = value.strip().lower()
        if key in names:
            return names[key]
        raise ValueError("unknown %s register name: %r" % (cls, value))
    raise TypeError("bad %s register operand: %r" % (cls, value))


def xreg(value):
    """Return the integer register index for an int or name (x5, t0, ...)."""
    return _reg(value, _X_NAMES, "integer")


def freg(value):
    """Return the FP register index for an int or name (f10, fa0, ...)."""
    return _reg(value, _F_NAMES, "fp")


def parse_rm(value):
    """Return a validated rounding-mode encoding from an int or name."""
    if isinstance(value, str):
        key = value.strip().lower()
        if key not in RM_BY_NAME:
            raise ValueError("unknown rounding mode: %r" % value)
        return RM_BY_NAME[key]
    if isinstance(value, bool) or not isinstance(value, int):
        raise TypeError("bad rounding mode: %r" % (value,))
    if value not in VALID_RMS:
        raise ValueError("reserved or invalid rounding mode: %r" % value)
    return value


def _imm12(value):
    if isinstance(value, bool) or not isinstance(value, int):
        raise TypeError("immediate must be int: %r" % (value,))
    if not -2048 <= value <= 2047:
        raise ValueError("12-bit signed immediate out of range: %d" % value)
    return value & 0xFFF


def _csr(value):
    if isinstance(value, str):
        key = value.strip().lower()
        for num, name in CSR_NAMES.items():
            if name == key:
                return num
        raise ValueError("unknown CSR name: %r" % value)
    if isinstance(value, bool) or not isinstance(value, int):
        raise TypeError("bad CSR operand: %r" % (value,))
    if not 0 <= value <= 0xFFF:
        raise ValueError("CSR address out of range: %r" % value)
    return value


def _uimm5(value):
    if isinstance(value, bool) or not isinstance(value, int):
        raise TypeError("uimm5 must be int: %r" % (value,))
    if not 0 <= value <= 31:
        raise ValueError("5-bit unsigned immediate out of range: %d" % value)
    return value


def _fli_index(value):
    if isinstance(value, bool) or not isinstance(value, int):
        raise TypeError("FLI index must be int: %r" % (value,))
    if not 0 <= value <= 31:
        raise ValueError("FLI index out of range: %d" % value)
    return value


# ---------------------------------------------------------------------------
# Raw instruction formats
# ---------------------------------------------------------------------------

def enc_r(opcode, rd, funct3, rs1, rs2, funct7):
    """R-type: funct7 | rs2 | rs1 | funct3 | rd | opcode."""
    return (((funct7 & 0x7F) << 25) | ((rs2 & 0x1F) << 20) | ((rs1 & 0x1F) << 15)
            | ((funct3 & 0x7) << 12) | ((rd & 0x1F) << 7) | (opcode & 0x7F))


def enc_r4(opcode, rd, funct3, rs1, rs2, funct2, rs3):
    """R4-type: rs3 | funct2 | rs2 | rs1 | funct3 | rd | opcode."""
    return (((rs3 & 0x1F) << 27) | ((funct2 & 0x3) << 25) | ((rs2 & 0x1F) << 20)
            | ((rs1 & 0x1F) << 15) | ((funct3 & 0x7) << 12) | ((rd & 0x1F) << 7)
            | (opcode & 0x7F))


def enc_i(opcode, rd, funct3, rs1, imm12):
    """I-type: imm[11:0] | rs1 | funct3 | rd | opcode (imm12 already masked)."""
    return (((imm12 & 0xFFF) << 20) | ((rs1 & 0x1F) << 15) | ((funct3 & 0x7) << 12)
            | ((rd & 0x1F) << 7) | (opcode & 0x7F))


def enc_s(opcode, funct3, rs1, rs2, imm12):
    """S-type: imm[11:5] | rs2 | rs1 | funct3 | imm[4:0] | opcode."""
    imm12 &= 0xFFF
    return ((((imm12 >> 5) & 0x7F) << 25) | ((rs2 & 0x1F) << 20) | ((rs1 & 0x1F) << 15)
            | ((funct3 & 0x7) << 12) | ((imm12 & 0x1F) << 7) | (opcode & 0x7F))


# ---------------------------------------------------------------------------
# Instruction table
# ---------------------------------------------------------------------------

# Operand signature of each instruction kind.  'f' = FP register,
# 'x' = integer register, 'rm' = rounding mode (optional, defaulted),
# 'imm' = 12-bit signed offset, 'fli' = FLI table index, 'csr' = CSR
# address, 'uimm' = 5-bit unsigned immediate.
KIND_OPERANDS = {
    "fff_rm": ("f", "f", "f", "rm"),
    "fff": ("f", "f", "f"),
    "ff_rm": ("f", "f", "rm"),
    "xff": ("x", "f", "f"),
    "xf": ("x", "f"),
    "xf_rm": ("x", "f", "rm"),
    "fx": ("f", "x"),
    "fx_rm": ("f", "x", "rm"),
    "ffff_rm": ("f", "f", "f", "f", "rm"),
    "load": ("f", "x", "imm"),
    "store": ("f", "x", "imm"),
    "fli": ("f", "fli"),
    "csr": ("x", "csr", "x"),
    "csri": ("x", "csr", "uimm"),
}

INSTRUCTIONS = {}


class InsnSpec:
    """Static description of one instruction and its encoder."""

    __slots__ = ("mnemonic", "kind", "ext", "opcode", "funct7", "rs2",
                 "funct3", "default_rm", "allowed_rm")

    def __init__(self, mnemonic, kind, ext, opcode, funct7=0, rs2=0,
                 funct3=0, default_rm=None, allowed_rm=VALID_RMS):
        self.mnemonic = mnemonic
        self.kind = kind
        self.ext = ext
        self.opcode = opcode
        self.funct7 = funct7   # funct7 (R), funct2 (R4)
        self.rs2 = rs2         # fixed rs2 field for unary R-type
        self.funct3 = funct3   # fixed funct3 / width when no rm operand
        self.default_rm = default_rm
        self.allowed_rm = allowed_rm

    @property
    def operands(self):
        return KIND_OPERANDS[self.kind]

    @property
    def has_rm(self):
        return "rm" in self.operands

    def _split(self, args, kwargs):
        sig = self.operands
        base = [s for s in sig if s != "rm"]
        rm = kwargs.pop("rm", None)
        if kwargs:
            raise TypeError("%s: unexpected keyword(s) %s" % (self.mnemonic, sorted(kwargs)))
        args = list(args)
        if self.has_rm and len(args) == len(base) + 1:
            if rm is not None:
                raise TypeError("%s: rm given twice" % self.mnemonic)
            rm = args.pop()
        if len(args) != len(base):
            raise TypeError("%s expects %d operands (%s), got %d"
                            % (self.mnemonic, len(base), ", ".join(base), len(args)))
        if not self.has_rm and rm is not None:
            raise TypeError("%s takes no rounding mode" % self.mnemonic)
        if self.has_rm:
            rm = self.default_rm if rm is None else parse_rm(rm)
            if rm not in self.allowed_rm:
                raise ValueError("%s: rounding mode %s not allowed"
                                 % (self.mnemonic, RM_NAMES.get(rm, rm)))
        return args, rm

    def encode(self, *args, **kwargs):
        """Return the 32-bit instruction word for the given operands."""
        ops, rm = self._split(args, kwargs)
        k = self.kind
        if k == "fff_rm":
            return enc_r(self.opcode, freg(ops[0]), rm, freg(ops[1]), freg(ops[2]), self.funct7)
        if k == "fff":
            return enc_r(self.opcode, freg(ops[0]), self.funct3, freg(ops[1]), freg(ops[2]),
                         self.funct7)
        if k == "ff_rm":
            return enc_r(self.opcode, freg(ops[0]), rm, freg(ops[1]), self.rs2, self.funct7)
        if k == "xff":
            return enc_r(self.opcode, xreg(ops[0]), self.funct3, freg(ops[1]), freg(ops[2]),
                         self.funct7)
        if k == "xf":
            return enc_r(self.opcode, xreg(ops[0]), self.funct3, freg(ops[1]), self.rs2,
                         self.funct7)
        if k == "xf_rm":
            return enc_r(self.opcode, xreg(ops[0]), rm, freg(ops[1]), self.rs2, self.funct7)
        if k == "fx":
            return enc_r(self.opcode, freg(ops[0]), self.funct3, xreg(ops[1]), self.rs2,
                         self.funct7)
        if k == "fx_rm":
            return enc_r(self.opcode, freg(ops[0]), rm, xreg(ops[1]), self.rs2, self.funct7)
        if k == "ffff_rm":
            return enc_r4(self.opcode, freg(ops[0]), rm, freg(ops[1]), freg(ops[2]),
                          self.funct7, freg(ops[3]))
        if k == "load":
            return enc_i(self.opcode, freg(ops[0]), self.funct3, xreg(ops[1]), _imm12(ops[2]))
        if k == "store":
            return enc_s(self.opcode, self.funct3, xreg(ops[1]), freg(ops[0]), _imm12(ops[2]))
        if k == "fli":
            return enc_r(self.opcode, freg(ops[0]), self.funct3, _fli_index(ops[1]), self.rs2,
                         self.funct7)
        if k == "csr":
            return enc_i(self.opcode, xreg(ops[0]), self.funct3, xreg(ops[2]), _csr(ops[1]))
        if k == "csri":
            return enc_i(self.opcode, xreg(ops[0]), self.funct3, _uimm5(ops[2]), _csr(ops[1]))
        raise AssertionError("unhandled kind %s" % k)

    def asm(self, *args, **kwargs):
        """Return canonical assembly text (numeric register names)."""
        explicit_rm = "rm" in kwargs or (self.has_rm and len(args) == len(self.operands))
        ops, rm = self._split(args, dict(kwargs))
        k = self.kind
        if k in ("load", "store"):
            text = "%s f%d, %d(x%d)" % (self.mnemonic, freg(ops[0]), ops[2], xreg(ops[1]))
            _imm12(ops[2])
            return text
        if k == "fli":
            return "%s f%d, %s" % (self.mnemonic, freg(ops[0]), FLI_ASM_TOKENS[_fli_index(ops[1])])
        if k in ("csr", "csri"):
            csr = _csr(ops[1])
            cname = CSR_NAMES.get(csr, "0x%03x" % csr)
            last = ("x%d" % xreg(ops[2])) if k == "csr" else str(_uimm5(ops[2]))
            return "%s x%d, %s, %s" % (self.mnemonic, xreg(ops[0]), cname, last)
        parts = []
        for cls, op in zip([s for s in self.operands if s != "rm"], ops):
            parts.append(("f%d" % freg(op)) if cls == "f" else ("x%d" % xreg(op)))
        if self.has_rm and explicit_rm:
            parts.append(RM_NAMES[rm])
        return "%s %s" % (self.mnemonic, ", ".join(parts))


def _def(mnemonic, kind, ext, opcode, **kw):
    spec = InsnSpec(mnemonic, kind, ext, opcode, **kw)
    if mnemonic in INSTRUCTIONS:
        raise AssertionError("duplicate mnemonic %s" % mnemonic)
    INSTRUCTIONS[mnemonic] = spec

    def encoder(*args, **kwargs):
        return spec.encode(*args, **kwargs)

    encoder.__name__ = mnemonic.replace(".", "_")
    encoder.__qualname__ = encoder.__name__
    sig = [s for s in spec.operands if s != "rm"]
    if spec.has_rm:
        sig.append("rm=%s" % RM_NAMES[spec.default_rm])
    encoder.__doc__ = "Encode %s %s -> 32-bit word." % (mnemonic.upper(), ", ".join(sig))
    encoder.spec = spec
    return encoder


def _fp_r(f5, fmt):
    return (f5 << 2) | fmt


# funct5 values of OP-FP
F5_ADD = 0b00000
F5_SUB = 0b00001
F5_MUL = 0b00010
F5_DIV = 0b00011
F5_SGNJ = 0b00100
F5_MINMAX = 0b00101
F5_CVT_FF = 0b01000
F5_SQRT = 0b01011
F5_CMP = 0b10100
F5_CVT_IF = 0b11000   # FCVT.int.fmt
F5_CVT_FI = 0b11010   # FCVT.fmt.int
F5_MV_XF = 0b11100    # FMV.X.fmt / FCLASS
F5_MV_FX = 0b11110    # FMV.fmt.X / FLI

# rs2 selector values
CVT_W = 0b00000
CVT_WU = 0b00001
CVT_L = 0b00010
CVT_LU = 0b00011
RS2_FROUND = 0b00100
RS2_FROUNDNX = 0b00101
RS2_FCVTMOD = 0b01000
RS2_FLI = 0b00001

_EXACT = dict(default_rm=RM_RNE)
_DYN = dict(default_rm=RM_DYN)

# ---- Loads / stores --------------------------------------------------------
flh = _def("flh", "load", "Zfhmin", OPC_LOAD_FP, funct3=WIDTH_H)
flw = _def("flw", "load", "F", OPC_LOAD_FP, funct3=WIDTH_W)
fld = _def("fld", "load", "D", OPC_LOAD_FP, funct3=WIDTH_D)
fsh = _def("fsh", "store", "Zfhmin", OPC_STORE_FP, funct3=WIDTH_H)
fsw = _def("fsw", "store", "F", OPC_STORE_FP, funct3=WIDTH_W)
fsd = _def("fsd", "store", "D", OPC_STORE_FP, funct3=WIDTH_D)

# ---- Fused multiply-add ----------------------------------------------------
fmadd_s = _def("fmadd.s", "ffff_rm", "F", OPC_MADD, funct7=FMT_S, **_DYN)
fmsub_s = _def("fmsub.s", "ffff_rm", "F", OPC_MSUB, funct7=FMT_S, **_DYN)
fnmsub_s = _def("fnmsub.s", "ffff_rm", "F", OPC_NMSUB, funct7=FMT_S, **_DYN)
fnmadd_s = _def("fnmadd.s", "ffff_rm", "F", OPC_NMADD, funct7=FMT_S, **_DYN)
fmadd_d = _def("fmadd.d", "ffff_rm", "D", OPC_MADD, funct7=FMT_D, **_DYN)
fmsub_d = _def("fmsub.d", "ffff_rm", "D", OPC_MSUB, funct7=FMT_D, **_DYN)
fnmsub_d = _def("fnmsub.d", "ffff_rm", "D", OPC_NMSUB, funct7=FMT_D, **_DYN)
fnmadd_d = _def("fnmadd.d", "ffff_rm", "D", OPC_NMADD, funct7=FMT_D, **_DYN)

# ---- Arithmetic --------------------------------------------------------------
fadd_s = _def("fadd.s", "fff_rm", "F", OPC_OP_FP, funct7=_fp_r(F5_ADD, FMT_S), **_DYN)
fsub_s = _def("fsub.s", "fff_rm", "F", OPC_OP_FP, funct7=_fp_r(F5_SUB, FMT_S), **_DYN)
fmul_s = _def("fmul.s", "fff_rm", "F", OPC_OP_FP, funct7=_fp_r(F5_MUL, FMT_S), **_DYN)
fdiv_s = _def("fdiv.s", "fff_rm", "F", OPC_OP_FP, funct7=_fp_r(F5_DIV, FMT_S), **_DYN)
fsqrt_s = _def("fsqrt.s", "ff_rm", "F", OPC_OP_FP, funct7=_fp_r(F5_SQRT, FMT_S), rs2=0, **_DYN)
fadd_d = _def("fadd.d", "fff_rm", "D", OPC_OP_FP, funct7=_fp_r(F5_ADD, FMT_D), **_DYN)
fsub_d = _def("fsub.d", "fff_rm", "D", OPC_OP_FP, funct7=_fp_r(F5_SUB, FMT_D), **_DYN)
fmul_d = _def("fmul.d", "fff_rm", "D", OPC_OP_FP, funct7=_fp_r(F5_MUL, FMT_D), **_DYN)
fdiv_d = _def("fdiv.d", "fff_rm", "D", OPC_OP_FP, funct7=_fp_r(F5_DIV, FMT_D), **_DYN)
fsqrt_d = _def("fsqrt.d", "ff_rm", "D", OPC_OP_FP, funct7=_fp_r(F5_SQRT, FMT_D), rs2=0, **_DYN)

# ---- Sign injection / min / max ---------------------------------------------
fsgnj_s = _def("fsgnj.s", "fff", "F", OPC_OP_FP, funct7=_fp_r(F5_SGNJ, FMT_S), funct3=0b000)
fsgnjn_s = _def("fsgnjn.s", "fff", "F", OPC_OP_FP, funct7=_fp_r(F5_SGNJ, FMT_S), funct3=0b001)
fsgnjx_s = _def("fsgnjx.s", "fff", "F", OPC_OP_FP, funct7=_fp_r(F5_SGNJ, FMT_S), funct3=0b010)
fsgnj_d = _def("fsgnj.d", "fff", "D", OPC_OP_FP, funct7=_fp_r(F5_SGNJ, FMT_D), funct3=0b000)
fsgnjn_d = _def("fsgnjn.d", "fff", "D", OPC_OP_FP, funct7=_fp_r(F5_SGNJ, FMT_D), funct3=0b001)
fsgnjx_d = _def("fsgnjx.d", "fff", "D", OPC_OP_FP, funct7=_fp_r(F5_SGNJ, FMT_D), funct3=0b010)
fmin_s = _def("fmin.s", "fff", "F", OPC_OP_FP, funct7=_fp_r(F5_MINMAX, FMT_S), funct3=0b000)
fmax_s = _def("fmax.s", "fff", "F", OPC_OP_FP, funct7=_fp_r(F5_MINMAX, FMT_S), funct3=0b001)
fmin_d = _def("fmin.d", "fff", "D", OPC_OP_FP, funct7=_fp_r(F5_MINMAX, FMT_D), funct3=0b000)
fmax_d = _def("fmax.d", "fff", "D", OPC_OP_FP, funct7=_fp_r(F5_MINMAX, FMT_D), funct3=0b001)

# ---- Compare / classify ------------------------------------------------------
feq_s = _def("feq.s", "xff", "F", OPC_OP_FP, funct7=_fp_r(F5_CMP, FMT_S), funct3=0b010)
flt_s = _def("flt.s", "xff", "F", OPC_OP_FP, funct7=_fp_r(F5_CMP, FMT_S), funct3=0b001)
fle_s = _def("fle.s", "xff", "F", OPC_OP_FP, funct7=_fp_r(F5_CMP, FMT_S), funct3=0b000)
feq_d = _def("feq.d", "xff", "D", OPC_OP_FP, funct7=_fp_r(F5_CMP, FMT_D), funct3=0b010)
flt_d = _def("flt.d", "xff", "D", OPC_OP_FP, funct7=_fp_r(F5_CMP, FMT_D), funct3=0b001)
fle_d = _def("fle.d", "xff", "D", OPC_OP_FP, funct7=_fp_r(F5_CMP, FMT_D), funct3=0b000)
fclass_s = _def("fclass.s", "xf", "F", OPC_OP_FP, funct7=_fp_r(F5_MV_XF, FMT_S), funct3=0b001)
fclass_d = _def("fclass.d", "xf", "D", OPC_OP_FP, funct7=_fp_r(F5_MV_XF, FMT_D), funct3=0b001)

# ---- Integer <-> FP conversions ---------------------------------------------
fcvt_w_s = _def("fcvt.w.s", "xf_rm", "F", OPC_OP_FP, funct7=_fp_r(F5_CVT_IF, FMT_S), rs2=CVT_W, **_DYN)
fcvt_wu_s = _def("fcvt.wu.s", "xf_rm", "F", OPC_OP_FP, funct7=_fp_r(F5_CVT_IF, FMT_S), rs2=CVT_WU, **_DYN)
fcvt_l_s = _def("fcvt.l.s", "xf_rm", "F", OPC_OP_FP, funct7=_fp_r(F5_CVT_IF, FMT_S), rs2=CVT_L, **_DYN)
fcvt_lu_s = _def("fcvt.lu.s", "xf_rm", "F", OPC_OP_FP, funct7=_fp_r(F5_CVT_IF, FMT_S), rs2=CVT_LU, **_DYN)
fcvt_w_d = _def("fcvt.w.d", "xf_rm", "D", OPC_OP_FP, funct7=_fp_r(F5_CVT_IF, FMT_D), rs2=CVT_W, **_DYN)
fcvt_wu_d = _def("fcvt.wu.d", "xf_rm", "D", OPC_OP_FP, funct7=_fp_r(F5_CVT_IF, FMT_D), rs2=CVT_WU, **_DYN)
fcvt_l_d = _def("fcvt.l.d", "xf_rm", "D", OPC_OP_FP, funct7=_fp_r(F5_CVT_IF, FMT_D), rs2=CVT_L, **_DYN)
fcvt_lu_d = _def("fcvt.lu.d", "xf_rm", "D", OPC_OP_FP, funct7=_fp_r(F5_CVT_IF, FMT_D), rs2=CVT_LU, **_DYN)
fcvt_s_w = _def("fcvt.s.w", "fx_rm", "F", OPC_OP_FP, funct7=_fp_r(F5_CVT_FI, FMT_S), rs2=CVT_W, **_DYN)
fcvt_s_wu = _def("fcvt.s.wu", "fx_rm", "F", OPC_OP_FP, funct7=_fp_r(F5_CVT_FI, FMT_S), rs2=CVT_WU, **_DYN)
fcvt_s_l = _def("fcvt.s.l", "fx_rm", "F", OPC_OP_FP, funct7=_fp_r(F5_CVT_FI, FMT_S), rs2=CVT_L, **_DYN)
fcvt_s_lu = _def("fcvt.s.lu", "fx_rm", "F", OPC_OP_FP, funct7=_fp_r(F5_CVT_FI, FMT_S), rs2=CVT_LU, **_DYN)
# int32 -> binary64 is always exact; the conventional assembler default is RNE.
fcvt_d_w = _def("fcvt.d.w", "fx_rm", "D", OPC_OP_FP, funct7=_fp_r(F5_CVT_FI, FMT_D), rs2=CVT_W, **_EXACT)
fcvt_d_wu = _def("fcvt.d.wu", "fx_rm", "D", OPC_OP_FP, funct7=_fp_r(F5_CVT_FI, FMT_D), rs2=CVT_WU, **_EXACT)
fcvt_d_l = _def("fcvt.d.l", "fx_rm", "D", OPC_OP_FP, funct7=_fp_r(F5_CVT_FI, FMT_D), rs2=CVT_L, **_DYN)
fcvt_d_lu = _def("fcvt.d.lu", "fx_rm", "D", OPC_OP_FP, funct7=_fp_r(F5_CVT_FI, FMT_D), rs2=CVT_LU, **_DYN)

# ---- FP <-> FP conversions -------------------------------------------------
fcvt_s_d = _def("fcvt.s.d", "ff_rm", "D", OPC_OP_FP, funct7=_fp_r(F5_CVT_FF, FMT_S), rs2=FMT_D, **_DYN)
fcvt_d_s = _def("fcvt.d.s", "ff_rm", "D", OPC_OP_FP, funct7=_fp_r(F5_CVT_FF, FMT_D), rs2=FMT_S, **_EXACT)
fcvt_s_h = _def("fcvt.s.h", "ff_rm", "Zfhmin", OPC_OP_FP, funct7=_fp_r(F5_CVT_FF, FMT_S), rs2=FMT_H, **_EXACT)
fcvt_h_s = _def("fcvt.h.s", "ff_rm", "Zfhmin", OPC_OP_FP, funct7=_fp_r(F5_CVT_FF, FMT_H), rs2=FMT_S, **_DYN)
fcvt_d_h = _def("fcvt.d.h", "ff_rm", "Zfhmin", OPC_OP_FP, funct7=_fp_r(F5_CVT_FF, FMT_D), rs2=FMT_H, **_EXACT)
fcvt_h_d = _def("fcvt.h.d", "ff_rm", "Zfhmin", OPC_OP_FP, funct7=_fp_r(F5_CVT_FF, FMT_H), rs2=FMT_D, **_DYN)

# ---- Bit moves -------------------------------------------------------------
fmv_x_w = _def("fmv.x.w", "xf", "F", OPC_OP_FP, funct7=_fp_r(F5_MV_XF, FMT_S), funct3=0b000)
fmv_w_x = _def("fmv.w.x", "fx", "F", OPC_OP_FP, funct7=_fp_r(F5_MV_FX, FMT_S), funct3=0b000)
fmv_x_d = _def("fmv.x.d", "xf", "D", OPC_OP_FP, funct7=_fp_r(F5_MV_XF, FMT_D), funct3=0b000)
fmv_d_x = _def("fmv.d.x", "fx", "D", OPC_OP_FP, funct7=_fp_r(F5_MV_FX, FMT_D), funct3=0b000)
fmv_x_h = _def("fmv.x.h", "xf", "Zfhmin", OPC_OP_FP, funct7=_fp_r(F5_MV_XF, FMT_H), funct3=0b000)
fmv_h_x = _def("fmv.h.x", "fx", "Zfhmin", OPC_OP_FP, funct7=_fp_r(F5_MV_FX, FMT_H), funct3=0b000)

# ---- Zfa -----------------------------------------------------------------
fli_s = _def("fli.s", "fli", "Zfa", OPC_OP_FP, funct7=_fp_r(F5_MV_FX, FMT_S), rs2=RS2_FLI, funct3=0b000)
fli_d = _def("fli.d", "fli", "Zfa", OPC_OP_FP, funct7=_fp_r(F5_MV_FX, FMT_D), rs2=RS2_FLI, funct3=0b000)
fminm_s = _def("fminm.s", "fff", "Zfa", OPC_OP_FP, funct7=_fp_r(F5_MINMAX, FMT_S), funct3=0b010)
fmaxm_s = _def("fmaxm.s", "fff", "Zfa", OPC_OP_FP, funct7=_fp_r(F5_MINMAX, FMT_S), funct3=0b011)
fminm_d = _def("fminm.d", "fff", "Zfa", OPC_OP_FP, funct7=_fp_r(F5_MINMAX, FMT_D), funct3=0b010)
fmaxm_d = _def("fmaxm.d", "fff", "Zfa", OPC_OP_FP, funct7=_fp_r(F5_MINMAX, FMT_D), funct3=0b011)
fround_s = _def("fround.s", "ff_rm", "Zfa", OPC_OP_FP, funct7=_fp_r(F5_CVT_FF, FMT_S), rs2=RS2_FROUND, **_DYN)
froundnx_s = _def("froundnx.s", "ff_rm", "Zfa", OPC_OP_FP, funct7=_fp_r(F5_CVT_FF, FMT_S), rs2=RS2_FROUNDNX, **_DYN)
fround_d = _def("fround.d", "ff_rm", "Zfa", OPC_OP_FP, funct7=_fp_r(F5_CVT_FF, FMT_D), rs2=RS2_FROUND, **_DYN)
froundnx_d = _def("froundnx.d", "ff_rm", "Zfa", OPC_OP_FP, funct7=_fp_r(F5_CVT_FF, FMT_D), rs2=RS2_FROUNDNX, **_DYN)
fcvtmod_w_d = _def("fcvtmod.w.d", "xf_rm", "Zfa", OPC_OP_FP, funct7=_fp_r(F5_CVT_IF, FMT_D),
                   rs2=RS2_FCVTMOD, default_rm=RM_RTZ, allowed_rm=(RM_RTZ,))
fleq_s = _def("fleq.s", "xff", "Zfa", OPC_OP_FP, funct7=_fp_r(F5_CMP, FMT_S), funct3=0b100)
fltq_s = _def("fltq.s", "xff", "Zfa", OPC_OP_FP, funct7=_fp_r(F5_CMP, FMT_S), funct3=0b101)
fleq_d = _def("fleq.d", "xff", "Zfa", OPC_OP_FP, funct7=_fp_r(F5_CMP, FMT_D), funct3=0b100)
fltq_d = _def("fltq.d", "xff", "Zfa", OPC_OP_FP, funct7=_fp_r(F5_CMP, FMT_D), funct3=0b101)

# ---- CSR access (Zicsr) ------------------------------------------------------
csrrw = _def("csrrw", "csr", "Zicsr", OPC_SYSTEM, funct3=0b001)
csrrs = _def("csrrs", "csr", "Zicsr", OPC_SYSTEM, funct3=0b010)
csrrwi = _def("csrrwi", "csri", "Zicsr", OPC_SYSTEM, funct3=0b101)


def frcsr(rd):
    """FRCSR rd  == CSRRS rd, fcsr, x0."""
    return csrrs(rd, CSR_FCSR, 0)


def fscsr(rd, rs1=None):
    """FSCSR [rd,] rs1  == CSRRW rd, fcsr, rs1 (single operand form: rd = x0)."""
    if rs1 is None:
        rd, rs1 = 0, rd
    return csrrw(rd, CSR_FCSR, rs1)


def frrm(rd):
    """FRRM rd  == CSRRS rd, frm, x0."""
    return csrrs(rd, CSR_FRM, 0)


def fsrm(rd, rs1=None):
    """FSRM [rd,] rs1  == CSRRW rd, frm, rs1."""
    if rs1 is None:
        rd, rs1 = 0, rd
    return csrrw(rd, CSR_FRM, rs1)


def frflags(rd):
    """FRFLAGS rd  == CSRRS rd, fflags, x0."""
    return csrrs(rd, CSR_FFLAGS, 0)


def fsflags(rd, rs1=None):
    """FSFLAGS [rd,] rs1  == CSRRW rd, fflags, rs1."""
    if rs1 is None:
        rd, rs1 = 0, rd
    return csrrw(rd, CSR_FFLAGS, rs1)


def fsrmi(rd, uimm=None):
    """FSRMI [rd,] uimm  == CSRRWI rd, frm, uimm."""
    if uimm is None:
        rd, uimm = 0, rd
    return csrrwi(rd, CSR_FRM, uimm)


def fsflagsi(rd, uimm=None):
    """FSFLAGSI [rd,] uimm  == CSRRWI rd, fflags, uimm."""
    if uimm is None:
        rd, uimm = 0, rd
    return csrrwi(rd, CSR_FFLAGS, uimm)


def fscsri(rd, uimm=None):
    """CSRRWI [rd,] fcsr, uimm  (only fcsr[4:0] = fflags is reachable by a 5-bit uimm)."""
    if uimm is None:
        rd, uimm = 0, rd
    return csrrwi(rd, CSR_FCSR, uimm)


def encode(mnemonic, *args, **kwargs):
    """Encode by textual mnemonic, e.g. encode('fadd.d', 'fa0', 'fa1', 'fa2', rm='rtz')."""
    return INSTRUCTIONS[mnemonic.lower()].encode(*args, **kwargs)


def asm_text(mnemonic, *args, **kwargs):
    """Return canonical assembly text for an instruction."""
    return INSTRUCTIONS[mnemonic.lower()].asm(*args, **kwargs)


# ---------------------------------------------------------------------------
# Program image helpers
# ---------------------------------------------------------------------------

def words_to_bytes(words):
    """Pack 32-bit instruction words into a little-endian byte string."""
    return b"".join(struct.pack("<I", w & MASK32) for w in words)


def words_to_hex_lines(words):
    """One 8-digit lowercase hex word per line (readmemh friendly)."""
    return "".join("%08x\n" % (w & MASK32) for w in words)


# ---------------------------------------------------------------------------
# NaN boxing (FLEN = 64)
# ---------------------------------------------------------------------------

def box_f32(bits):
    """NaN-box a binary32 pattern into a 64-bit FP register value."""
    return 0xFFFFFFFF00000000 | (bits & MASK32)


def unbox_f32(reg):
    """Return the binary32 view of a 64-bit FP register (canonical NaN if not boxed)."""
    reg &= MASK64
    return reg & MASK32 if (reg >> 32) == MASK32 else CANON_QNAN_F32


def box_f16(bits):
    """NaN-box a binary16 pattern into a 64-bit FP register value."""
    return 0xFFFFFFFFFFFF0000 | (bits & MASK16)


def unbox_f16(reg):
    """Return the binary16 view of a 64-bit FP register (canonical NaN if not boxed)."""
    reg &= MASK64
    return reg & MASK16 if (reg >> 16) == 0xFFFFFFFFFFFF else CANON_QNAN_F16


def is_boxed_f32(reg):
    return ((reg & MASK64) >> 32) == MASK32


def is_boxed_f16(reg):
    return ((reg & MASK64) >> 16) == 0xFFFFFFFFFFFF


def box(bits, fmt):
    """Box a value of format 'H', 'S' or 'D' into a 64-bit register."""
    if fmt == "H":
        return box_f16(bits)
    if fmt == "S":
        return box_f32(bits)
    if fmt == "D":
        return bits & MASK64
    raise ValueError("bad format %r" % fmt)


def unbox(reg, fmt):
    """Unbox a 64-bit register to format 'H', 'S' or 'D'."""
    if fmt == "H":
        return unbox_f16(reg)
    if fmt == "S":
        return unbox_f32(reg)
    if fmt == "D":
        return reg & MASK64
    raise ValueError("bad format %r" % fmt)


def sext(value, bits):
    """Sign-extend a ``bits``-wide value to a 64-bit unsigned integer."""
    value &= (1 << bits) - 1
    if value >> (bits - 1):
        value -= 1 << bits
    return value & MASK64


def to_signed64(value):
    value &= MASK64
    return value - (1 << 64) if value >> 63 else value


# ---------------------------------------------------------------------------
# Zfa FLI constant tables
# ---------------------------------------------------------------------------

# Assembly operand tokens for indices 0..31 ("min" = smallest positive normal).
FLI_ASM_TOKENS = (
    "-1.0", "min", "1.52587890625e-05", "3.0517578125e-05",
    "0.00390625", "0.0078125", "0.0625", "0.125",
    "0.25", "0.3125", "0.375", "0.4375",
    "0.5", "0.625", "0.75", "0.875",
    "1.0", "1.25", "1.5", "1.75",
    "2.0", "2.5", "3.0", "4.0",
    "8.0", "16.0", "128.0", "256.0",
    "32768.0", "65536.0", "inf", "nan",
)

FLI_S_TABLE = (
    0xBF800000, 0x00800000, 0x37800000, 0x38000000,
    0x3B800000, 0x3C000000, 0x3D800000, 0x3E000000,
    0x3E800000, 0x3EA00000, 0x3EC00000, 0x3EE00000,
    0x3F000000, 0x3F200000, 0x3F400000, 0x3F600000,
    0x3F800000, 0x3FA00000, 0x3FC00000, 0x3FE00000,
    0x40000000, 0x40200000, 0x40400000, 0x40800000,
    0x41000000, 0x41800000, 0x43000000, 0x43800000,
    0x47000000, 0x47800000, 0x7F800000, 0x7FC00000,
)

FLI_D_TABLE = (
    0xBFF0000000000000, 0x0010000000000000, 0x3EF0000000000000, 0x3F00000000000000,
    0x3F70000000000000, 0x3F80000000000000, 0x3FB0000000000000, 0x3FC0000000000000,
    0x3FD0000000000000, 0x3FD4000000000000, 0x3FD8000000000000, 0x3FDC000000000000,
    0x3FE0000000000000, 0x3FE4000000000000, 0x3FE8000000000000, 0x3FEC000000000000,
    0x3FF0000000000000, 0x3FF4000000000000, 0x3FF8000000000000, 0x3FFC000000000000,
    0x4000000000000000, 0x4004000000000000, 0x4008000000000000, 0x4010000000000000,
    0x4020000000000000, 0x4030000000000000, 0x4060000000000000, 0x4070000000000000,
    0x40E0000000000000, 0x40F0000000000000, 0x7FF0000000000000, 0x7FF8000000000000,
)


def fli_value_bits(index, fmt):
    """Bit pattern loaded by FLI.<fmt> for ``index`` ('S' or 'D')."""
    index = _fli_index(index)
    if fmt == "S":
        return FLI_S_TABLE[index]
    if fmt == "D":
        return FLI_D_TABLE[index]
    raise ValueError("FLI table available for 'S' and 'D' only")


def fli_lookup(bits, fmt):
    """Return the FLI index producing ``bits`` in format ``fmt``, or None."""
    table = FLI_S_TABLE if fmt == "S" else FLI_D_TABLE if fmt == "D" else None
    if table is None:
        raise ValueError("FLI table available for 'S' and 'D' only")
    try:
        return table.index(bits)
    except ValueError:
        return None


def fli_s_reg(index):
    """64-bit register value after FLI.S (NaN-boxed)."""
    return box_f32(fli_value_bits(index, "S"))


def fli_d_reg(index):
    """64-bit register value after FLI.D."""
    return fli_value_bits(index, "D")


# ---------------------------------------------------------------------------
# IEEE-754 bit-exact reference models
# ---------------------------------------------------------------------------

def _fmt(fmt):
    if fmt not in FMT_INFO:
        raise ValueError("format must be 'H', 'S' or 'D': %r" % (fmt,))
    return FMT_INFO[fmt]


def float_to_bits(value, fmt):
    """Convert a Python float to the bit pattern of ``fmt`` (round to nearest even)."""
    code = {"H": "<e", "S": "<f", "D": "<d"}[fmt]
    ucode = {"H": "<H", "S": "<I", "D": "<Q"}[fmt]
    return struct.unpack(ucode, struct.pack(code, value))[0]


def bits_to_float(bits, fmt):
    """Convert a bit pattern of ``fmt`` to a Python float (NaN payloads not preserved)."""
    code = {"H": "<e", "S": "<f", "D": "<d"}[fmt]
    ucode = {"H": "<H", "S": "<I", "D": "<Q"}[fmt]
    width = _fmt(fmt)[0]
    return struct.unpack(code, struct.pack(ucode, bits & ((1 << width) - 1)))[0]


def decode_fp(bits, fmt):
    """Return (sign, category, magnitude) with an exact Fraction magnitude.

    category is one of 'zero', 'subnormal', 'normal', 'inf', 'snan', 'qnan'.
    """
    width, ebits, mbits = _fmt(fmt)
    bits &= (1 << width) - 1
    sign = bits >> (width - 1)
    exp = (bits >> mbits) & ((1 << ebits) - 1)
    man = bits & ((1 << mbits) - 1)
    bias = (1 << (ebits - 1)) - 1
    if exp == (1 << ebits) - 1:
        if man == 0:
            return sign, "inf", None
        return sign, ("qnan" if man >> (mbits - 1) else "snan"), None
    if exp == 0:
        if man == 0:
            return sign, "zero", Fraction(0)
        return sign, "subnormal", Fraction(man) * Fraction(2) ** (1 - bias - mbits)
    return sign, "normal", Fraction((1 << mbits) | man) * Fraction(2) ** (exp - bias - mbits)


def is_nan(bits, fmt):
    return decode_fp(bits, fmt)[1] in ("qnan", "snan")


def is_snan(bits, fmt):
    return decode_fp(bits, fmt)[1] == "snan"


def golden_fclass(bits, fmt):
    """Golden FCLASS result mask."""
    sign, cat, _ = decode_fp(bits, fmt)
    if cat == "snan":
        return FCLASS_SNAN
    if cat == "qnan":
        return FCLASS_QNAN
    table = {"inf": (FCLASS_POS_INF, FCLASS_NEG_INF),
             "normal": (FCLASS_POS_NORMAL, FCLASS_NEG_NORMAL),
             "subnormal": (FCLASS_POS_SUBNORMAL, FCLASS_NEG_SUBNORMAL),
             "zero": (FCLASS_POS_ZERO, FCLASS_NEG_ZERO)}
    return table[cat][sign]


def _floor_log2(mag):
    e = mag.numerator.bit_length() - mag.denominator.bit_length()
    if mag < Fraction(2) ** e:
        e -= 1
    return e


def _round_increment(n, rem, sign, rm):
    """Return 1 if the truncated magnitude ``n`` must be incremented."""
    if rem == 0:
        return 0
    half = Fraction(1, 2)
    if rm == RM_RNE:
        return 1 if rem > half or (rem == half and (n & 1)) else 0
    if rm == RM_RTZ:
        return 0
    if rm == RM_RDN:
        return 1 if sign else 0
    if rm == RM_RUP:
        return 0 if sign else 1
    if rm == RM_RMM:
        return 1 if rem >= half else 0
    raise ValueError("golden models need a static rounding mode, got %r" % rm)


def round_to_format(sign, mag, fmt, rm):
    """Round the exact value (-1)**sign * mag to ``fmt``; return (bits, fflags).

    Tininess is detected after rounding, as required by the RISC-V ISA.
    """
    width, ebits, mbits = _fmt(fmt)
    bias = (1 << (ebits - 1)) - 1
    emin, emax = 1 - bias, bias
    sbit = (sign & 1) << (width - 1)
    mag = Fraction(mag)
    if mag < 0:
        raise ValueError("magnitude must be non-negative")
    if mag == 0:
        return sbit, 0

    def rnd(exp):
        scaled = mag / Fraction(2) ** (exp - mbits)
        n = scaled.numerator // scaled.denominator
        rem = scaled - n
        n += _round_increment(n, rem, sign, rm)
        if n == 1 << (mbits + 1):
            n >>= 1
            exp += 1
        return n, exp, rem != 0

    e_true = _floor_log2(mag)
    _, e_unb, inexact = rnd(e_true)
    tiny = e_unb < emin
    n, e, inexact = rnd(max(e_true, emin))
    flags = FFLAG_NX if inexact else 0
    if tiny and inexact:
        flags |= FFLAG_UF
    if e > emax:
        flags |= FFLAG_OF | FFLAG_NX
        to_inf = (rm in (RM_RNE, RM_RMM) or (rm == RM_RUP and not sign)
                  or (rm == RM_RDN and sign))
        if to_inf:
            return sbit | (((1 << ebits) - 1) << mbits), flags
        return sbit | ((((1 << ebits) - 2) << mbits) | ((1 << mbits) - 1)), flags
    if n < (1 << mbits):
        return sbit | n, flags
    return sbit | ((e + bias) << mbits) | (n - (1 << mbits)), flags


def _round_to_int(value, rm):
    fl = math.floor(value)
    rem = value - fl
    if rem == 0:
        return fl
    half = Fraction(1, 2)
    if rm == RM_RNE:
        return fl + (1 if rem > half or (rem == half and (fl & 1)) else 0)
    if rm == RM_RTZ:
        return fl + (1 if value < 0 else 0)
    if rm == RM_RDN:
        return fl
    if rm == RM_RUP:
        return fl + 1
    if rm == RM_RMM:
        if rem > half or (rem == half and value > 0):
            return fl + 1
        return fl
    raise ValueError("golden models need a static rounding mode, got %r" % rm)


def _compare_key(bits, fmt):
    """Total-order key for non-NaN values where -0 == +0."""
    sign, cat, mag = decode_fp(bits, fmt)
    if cat == "inf":
        return (-1 if sign else 1, Fraction(0))
    return (0, -mag if sign else mag)


def golden_fcompare(op, a, b, fmt):
    """Golden FEQ/FLT/FLE/FLTQ/FLEQ; returns (0|1, fflags)."""
    nan_a, nan_b = is_nan(a, fmt), is_nan(b, fmt)
    if nan_a or nan_b:
        if op in ("flt", "fle"):
            return 0, FFLAG_NV
        snan = is_snan(a, fmt) or is_snan(b, fmt)
        return 0, (FFLAG_NV if snan else 0)
    ka, kb = _compare_key(a, fmt), _compare_key(b, fmt)
    if op == "feq":
        return int(ka == kb), 0
    if op in ("flt", "fltq"):
        return int(ka < kb), 0
    if op in ("fle", "fleq"):
        return int(ka <= kb), 0
    raise ValueError("unknown compare op %r" % op)


def _order_key(bits, fmt):
    sign, cat, mag = decode_fp(bits, fmt)
    if cat == "inf":
        return (-1 if sign else 1, Fraction(0), 0)
    # zeros ordered so that -0 < +0
    return (0, -mag if sign else mag, 0 if sign else 1)


def golden_fminmax(op, a, b, fmt):
    """Golden FMIN/FMAX (IEEE minimumNumber/maximumNumber) and Zfa FMINM/FMAXM."""
    nan_a, nan_b = is_nan(a, fmt), is_nan(b, fmt)
    flags = FFLAG_NV if (is_snan(a, fmt) or is_snan(b, fmt)) else 0
    if op in ("fminm", "fmaxm"):
        if nan_a or nan_b:
            return CANON_QNAN[fmt], flags
    elif op in ("fmin", "fmax"):
        if nan_a and nan_b:
            return CANON_QNAN[fmt], flags
        if nan_a:
            return b, flags
        if nan_b:
            return a, flags
    else:
        raise ValueError("unknown min/max op %r" % op)
    ka, kb = _order_key(a, fmt), _order_key(b, fmt)
    if op in ("fmin", "fminm"):
        return (a if ka <= kb else b), flags
    return (a if ka >= kb else b), flags


def golden_fsgnj(op, a, b, fmt):
    """Golden FSGNJ/FSGNJN/FSGNJX (no flags, NaNs passed through)."""
    width = _fmt(fmt)[0]
    sbit = 1 << (width - 1)
    sa, sb = a & sbit, b & sbit
    if op == "fsgnj":
        s = sb
    elif op == "fsgnjn":
        s = sb ^ sbit
    elif op == "fsgnjx":
        s = sa ^ sb
    else:
        raise ValueError("unknown sign-injection op %r" % op)
    return (a & (sbit - 1)) | s


def golden_fcvt_fp(bits, src, dst, rm):
    """Golden FCVT.<dst>.<src> between H/S/D; returns (bits, fflags)."""
    sign, cat, mag = decode_fp(bits, src)
    if cat in ("qnan", "snan"):
        return CANON_QNAN[dst], (FFLAG_NV if cat == "snan" else 0)
    width, ebits, mbits = _fmt(dst)
    if cat == "inf":
        return (sign << (width - 1)) | (((1 << ebits) - 1) << mbits), 0
    return round_to_format(sign, mag, dst, rm)


INT_RANGES = {"W": (-(1 << 31), (1 << 31) - 1), "WU": (0, (1 << 32) - 1),
              "L": (-(1 << 63), (1 << 63) - 1), "LU": (0, (1 << 64) - 1)}


def _int_result(value, kind):
    if kind in ("W", "WU"):
        return sext(value & MASK32, 32)
    return value & MASK64


def golden_fcvt_to_int(bits, fmt, kind, rm):
    """Golden FCVT.{W,WU,L,LU}.<fmt>; returns (xreg 64-bit value, fflags)."""
    lo, hi = INT_RANGES[kind]
    sign, cat, mag = decode_fp(bits, fmt)
    if cat in ("qnan", "snan"):
        return _int_result(hi, kind), FFLAG_NV
    if cat == "inf":
        return _int_result(lo if sign else hi, kind), FFLAG_NV
    value = -mag if sign else mag
    r = _round_to_int(value, rm)
    if r < lo:
        return _int_result(lo, kind), FFLAG_NV
    if r > hi:
        return _int_result(hi, kind), FFLAG_NV
    return _int_result(r, kind), (FFLAG_NX if r != value else 0)


def golden_fcvt_from_int(xval, kind, fmt, rm):
    """Golden FCVT.<fmt>.{W,WU,L,LU} from a 64-bit integer register value."""
    xval &= MASK64
    if kind == "W":
        v = to_signed64(sext(xval, 32))
    elif kind == "WU":
        v = xval & MASK32
    elif kind == "L":
        v = to_signed64(xval)
    elif kind == "LU":
        v = xval
    else:
        raise ValueError("bad integer kind %r" % kind)
    return round_to_format(1 if v < 0 else 0, Fraction(abs(v)), fmt, rm)


def golden_fround(bits, fmt, rm, exact_flag=False):
    """Golden Zfa FROUND (exact_flag=False) / FROUNDNX (exact_flag=True)."""
    sign, cat, mag = decode_fp(bits, fmt)
    if cat in ("qnan", "snan"):
        return CANON_QNAN[fmt], (FFLAG_NV if cat == "snan" else 0)
    if cat in ("inf", "zero"):
        return bits, 0
    value = -mag if sign else mag
    r = _round_to_int(value, rm)
    width = _fmt(fmt)[0]
    if r == 0:
        out = sign << (width - 1)
    else:
        out, _ = round_to_format(sign, Fraction(abs(r)), fmt, RM_RNE)
    flags = FFLAG_NX if (exact_flag and r != value) else 0
    return out, flags


def golden_fcvtmod_w_d(bits):
    """Golden Zfa FCVTMOD.W.D (always RTZ); returns (xreg 64-bit value, fflags)."""
    sign, cat, mag = decode_fp(bits, "D")
    if cat in ("qnan", "snan", "inf"):
        return 0, FFLAG_NV
    value = -mag if sign else mag
    r = _round_to_int(value, RM_RTZ)
    res = sext(r & MASK32, 32)
    lo, hi = INT_RANGES["W"]
    if r < lo or r > hi:
        return res, FFLAG_NV
    return res, (FFLAG_NX if r != value else 0)


def golden_fmv_x_w(reg):
    """Golden FMV.X.W: sign-extend the low 32 bits of an FP register."""
    return sext(reg & MASK32, 32)


def golden_fmv_x_h(reg):
    """Golden FMV.X.H: sign-extend the low 16 bits of an FP register."""
    return sext(reg & MASK16, 16)


def golden_fmv_w_x(xval):
    """Golden FMV.W.X: NaN-box the low 32 bits of an integer register."""
    return box_f32(xval & MASK32)


def golden_fmv_h_x(xval):
    """Golden FMV.H.X: NaN-box the low 16 bits of an integer register."""
    return box_f16(xval & MASK16)


# ---------------------------------------------------------------------------
# Self-test
# ---------------------------------------------------------------------------

# Independent bit patterns written from the ISA opcode map:
# "funct7 rs2 rs1 funct3 rd opcode" ('-' marks operand bits).
SPEC_PATTERNS = {
    "flh":         "------- ----- ----- 001 ----- 0000111",
    "flw":         "------- ----- ----- 010 ----- 0000111",
    "fld":         "------- ----- ----- 011 ----- 0000111",
    "fsh":         "------- ----- ----- 001 ----- 0100111",
    "fsw":         "------- ----- ----- 010 ----- 0100111",
    "fsd":         "------- ----- ----- 011 ----- 0100111",
    "fmadd.s":     "-----00 ----- ----- --- ----- 1000011",
    "fmsub.s":     "-----00 ----- ----- --- ----- 1000111",
    "fnmsub.s":    "-----00 ----- ----- --- ----- 1001011",
    "fnmadd.s":    "-----00 ----- ----- --- ----- 1001111",
    "fmadd.d":     "-----01 ----- ----- --- ----- 1000011",
    "fmsub.d":     "-----01 ----- ----- --- ----- 1000111",
    "fnmsub.d":    "-----01 ----- ----- --- ----- 1001011",
    "fnmadd.d":    "-----01 ----- ----- --- ----- 1001111",
    "fadd.s":      "0000000 ----- ----- --- ----- 1010011",
    "fsub.s":      "0000100 ----- ----- --- ----- 1010011",
    "fmul.s":      "0001000 ----- ----- --- ----- 1010011",
    "fdiv.s":      "0001100 ----- ----- --- ----- 1010011",
    "fsqrt.s":     "0101100 00000 ----- --- ----- 1010011",
    "fadd.d":      "0000001 ----- ----- --- ----- 1010011",
    "fsub.d":      "0000101 ----- ----- --- ----- 1010011",
    "fmul.d":      "0001001 ----- ----- --- ----- 1010011",
    "fdiv.d":      "0001101 ----- ----- --- ----- 1010011",
    "fsqrt.d":     "0101101 00000 ----- --- ----- 1010011",
    "fsgnj.s":     "0010000 ----- ----- 000 ----- 1010011",
    "fsgnjn.s":    "0010000 ----- ----- 001 ----- 1010011",
    "fsgnjx.s":    "0010000 ----- ----- 010 ----- 1010011",
    "fsgnj.d":     "0010001 ----- ----- 000 ----- 1010011",
    "fsgnjn.d":    "0010001 ----- ----- 001 ----- 1010011",
    "fsgnjx.d":    "0010001 ----- ----- 010 ----- 1010011",
    "fmin.s":      "0010100 ----- ----- 000 ----- 1010011",
    "fmax.s":      "0010100 ----- ----- 001 ----- 1010011",
    "fmin.d":      "0010101 ----- ----- 000 ----- 1010011",
    "fmax.d":      "0010101 ----- ----- 001 ----- 1010011",
    "feq.s":       "1010000 ----- ----- 010 ----- 1010011",
    "flt.s":       "1010000 ----- ----- 001 ----- 1010011",
    "fle.s":       "1010000 ----- ----- 000 ----- 1010011",
    "feq.d":       "1010001 ----- ----- 010 ----- 1010011",
    "flt.d":       "1010001 ----- ----- 001 ----- 1010011",
    "fle.d":       "1010001 ----- ----- 000 ----- 1010011",
    "fclass.s":    "1110000 00000 ----- 001 ----- 1010011",
    "fclass.d":    "1110001 00000 ----- 001 ----- 1010011",
    "fcvt.w.s":    "1100000 00000 ----- --- ----- 1010011",
    "fcvt.wu.s":   "1100000 00001 ----- --- ----- 1010011",
    "fcvt.l.s":    "1100000 00010 ----- --- ----- 1010011",
    "fcvt.lu.s":   "1100000 00011 ----- --- ----- 1010011",
    "fcvt.w.d":    "1100001 00000 ----- --- ----- 1010011",
    "fcvt.wu.d":   "1100001 00001 ----- --- ----- 1010011",
    "fcvt.l.d":    "1100001 00010 ----- --- ----- 1010011",
    "fcvt.lu.d":   "1100001 00011 ----- --- ----- 1010011",
    "fcvt.s.w":    "1101000 00000 ----- --- ----- 1010011",
    "fcvt.s.wu":   "1101000 00001 ----- --- ----- 1010011",
    "fcvt.s.l":    "1101000 00010 ----- --- ----- 1010011",
    "fcvt.s.lu":   "1101000 00011 ----- --- ----- 1010011",
    "fcvt.d.w":    "1101001 00000 ----- --- ----- 1010011",
    "fcvt.d.wu":   "1101001 00001 ----- --- ----- 1010011",
    "fcvt.d.l":    "1101001 00010 ----- --- ----- 1010011",
    "fcvt.d.lu":   "1101001 00011 ----- --- ----- 1010011",
    "fcvt.s.d":    "0100000 00001 ----- --- ----- 1010011",
    "fcvt.d.s":    "0100001 00000 ----- --- ----- 1010011",
    "fcvt.s.h":    "0100000 00010 ----- --- ----- 1010011",
    "fcvt.h.s":    "0100010 00000 ----- --- ----- 1010011",
    "fcvt.d.h":    "0100001 00010 ----- --- ----- 1010011",
    "fcvt.h.d":    "0100010 00001 ----- --- ----- 1010011",
    "fmv.x.w":     "1110000 00000 ----- 000 ----- 1010011",
    "fmv.w.x":     "1111000 00000 ----- 000 ----- 1010011",
    "fmv.x.d":     "1110001 00000 ----- 000 ----- 1010011",
    "fmv.d.x":     "1111001 00000 ----- 000 ----- 1010011",
    "fmv.x.h":     "1110010 00000 ----- 000 ----- 1010011",
    "fmv.h.x":     "1111010 00000 ----- 000 ----- 1010011",
    "fli.s":       "1111000 00001 ----- 000 ----- 1010011",
    "fli.d":       "1111001 00001 ----- 000 ----- 1010011",
    "fminm.s":     "0010100 ----- ----- 010 ----- 1010011",
    "fmaxm.s":     "0010100 ----- ----- 011 ----- 1010011",
    "fminm.d":     "0010101 ----- ----- 010 ----- 1010011",
    "fmaxm.d":     "0010101 ----- ----- 011 ----- 1010011",
    "fround.s":    "0100000 00100 ----- --- ----- 1010011",
    "froundnx.s":  "0100000 00101 ----- --- ----- 1010011",
    "fround.d":    "0100001 00100 ----- --- ----- 1010011",
    "froundnx.d":  "0100001 00101 ----- --- ----- 1010011",
    "fcvtmod.w.d": "1100001 01000 ----- 001 ----- 1010011",
    "fleq.s":      "1010000 ----- ----- 100 ----- 1010011",
    "fltq.s":      "1010000 ----- ----- 101 ----- 1010011",
    "fleq.d":      "1010001 ----- ----- 100 ----- 1010011",
    "fltq.d":      "1010001 ----- ----- 101 ----- 1010011",
    "csrrw":       "------- ----- ----- 001 ----- 1110011",
    "csrrs":       "------- ----- ----- 010 ----- 1110011",
    "csrrwi":      "------- ----- ----- 101 ----- 1110011",
}

# Fixed golden words (operands use ABI names; rm given where applicable).
GOLDEN_WORDS = [
    (("fadd.s", "fa0", "fa1", "fa2"), 0x00C5F553),
    (("fadd.s", "ft1", "ft2", "ft3"), 0x003170D3),
    (("fli.s", "ft0", 1), 0xF0108053),
    (("fli.s", "ft0", 2), 0xF0110053),
    (("fli.s", "ft0", 16), 0xF0180053),
    (("fli.s", "ft0", 31), 0xF01F8053),
    (("fli.s", "ft3", 9), 0xF01481D3),
    (("fli.s", "ft1", 29), 0xF01E80D3),
    (("fli.d", "ft1", 30), 0xF21F00D3),
    (("fli.d", "ft1", 0), 0xF21000D3),
    (("fround.s", "fa0", "fa1", "rtz"), 0x40459553),
    (("fcvtmod.w.d", "a0", "fa0", "rtz"), 0xC2851553),
    (("fleq.s", "a0", "fa0", "fa1"), 0xA0B54553),
    (("fcvt.s.h", "fa0", "fa1"), 0x40258553),
    (("fcvt.s.h", "fa0", "fa1", "rup"), 0x4025B553),
    (("fcvt.h.s", "fa0", "fa1", "rne"), 0x44058553),
    (("fcvt.d.s", "fa0", "fa1"), 0x42058553),
    (("fcvt.d.s", "fa0", "fa1", "dyn"), 0x4205F553),
    (("fcvt.d.h", "fa0", "fa1"), 0x42258553),
    (("fcvt.d.w", "fa0", "a0"), 0xD2050553),
    (("fcvt.d.wu", "fa0", "a0", "rtz"), 0xD2151553),
    (("fcvt.d.l", "fa0", "a0"), 0xD2257553),
    (("fcvt.s.w", "fa0", "a0"), 0xD0057553),
    (("fsgnj.s", "ft1", "ft2", "ft2"), 0x202100D3),
    (("flw", "ft1", "sp", -2048), 0x80012087),
    (("fsd", "ft11", "zero", 2047), 0x7FF03FA7),
    (("flh", "ft1", "ra", 0), 0x00009087),
    (("csrrwi", "ra", "frm", 31), 0x002FD0F3),
    (("csrrs", "zero", "fflags", "t0"), 0x0012A073),
    (("csrrw", "ra", "fcsr", "sp"), 0x003110F3),
]


class _Checker:
    def __init__(self):
        self.passed = 0
        self.failed = 0
        self.section_fail = 0

    def check(self, cond, msg):
        if cond:
            self.passed += 1
        else:
            self.failed += 1
            self.section_fail += 1
            if self.section_fail <= 20:
                print("  FAIL: %s" % msg)

    def section(self, name, fn):
        self.section_fail = 0
        before = self.passed
        fn(self)
        status = "PASS" if self.section_fail == 0 else "FAIL"
        print("[%s] %-44s %6d checks" % (status, name, self.passed - before + self.section_fail))


def _pattern(mnemonic):
    text = SPEC_PATTERNS[mnemonic].replace(" ", "")
    assert len(text) == 32, mnemonic
    match = mask = 0
    for ch in text:
        mask <<= 1
        match <<= 1
        if ch in "01":
            mask |= 1
            match |= int(ch)
    return match, mask


def _fields(word):
    return {"rd": (word >> 7) & 0x1F, "funct3": (word >> 12) & 0x7,
            "rs1": (word >> 15) & 0x1F, "rs2": (word >> 20) & 0x1F,
            "rs3": (word >> 27) & 0x1F, "imm_i": sext(word >> 20, 12),
            "imm_s": sext(((word >> 25) << 5) | ((word >> 7) & 0x1F), 12),
            "csr": word >> 20}


def _operand_sets(spec, rng):
    """Deterministic operand tuples (without rm) for an instruction spec."""
    sig = [s for s in spec.operands if s != "rm"]
    pools = {"f": [0, 31, 1, 10, 17], "x": [0, 31, 2, 10, 15],
             "imm": [-2048, -1, 0, 1, 2047, -1366, 1365],
             "fli": list(range(32)), "csr": [CSR_FFLAGS, CSR_FRM, CSR_FCSR],
             "uimm": [0, 1, 7, 16, 31]}
    sets = []
    if spec.kind == "fli":
        for i in range(32):
            sets.append((i % 32 if i % 3 else 31 - i % 32, i))
        return sets
    for corner in range(3):
        tup = []
        for cls in sig:
            pool = pools[cls]
            tup.append(pool[0] if corner == 0 else pool[1] if corner == 1 else pool[2])
        sets.append(tuple(tup))
    for _ in range(8):
        tup = []
        for cls in sig:
            if cls in ("f", "x"):
                tup.append(rng.randrange(32))
            elif cls == "imm":
                tup.append(rng.choice(pools["imm"] + [rng.randrange(-2048, 2048)]))
            else:
                tup.append(rng.choice(pools[cls]))
        sets.append(tuple(tup))
    return sets


def _rm_list(spec):
    return list(spec.allowed_rm) if spec.has_rm else [None]


def _iter_cases(rng):
    """Yield (spec, operands, rm) for every instruction / operand / rm combination."""
    for mnemonic in sorted(INSTRUCTIONS):
        spec = INSTRUCTIONS[mnemonic]
        for ops in _operand_sets(spec, rng):
            for rm in _rm_list(spec):
                yield spec, ops, rm


def _test_coverage(c):
    required = """flw fsw fld fsd fmadd.s fmsub.s fnmsub.s fnmadd.s fmadd.d fmsub.d
    fnmsub.d fnmadd.d fadd.s fsub.s fmul.s fdiv.s fsqrt.s fadd.d fsub.d fmul.d fdiv.d
    fsqrt.d fsgnj.s fsgnjn.s fsgnjx.s fsgnj.d fsgnjn.d fsgnjx.d fmin.s fmax.s fmin.d
    fmax.d feq.s flt.s fle.s feq.d flt.d fle.d fclass.s fclass.d fcvt.w.s fcvt.wu.s
    fcvt.l.s fcvt.lu.s fcvt.w.d fcvt.wu.d fcvt.l.d fcvt.lu.d fcvt.s.w fcvt.s.wu fcvt.s.l
    fcvt.s.lu fcvt.d.w fcvt.d.wu fcvt.d.l fcvt.d.lu fcvt.s.d fcvt.d.s fmv.x.w fmv.w.x
    fmv.x.d fmv.d.x flh fsh fcvt.s.h fcvt.h.s fcvt.d.h fcvt.h.d fmv.x.h fmv.h.x fli.s
    fli.d fminm.s fminm.d fmaxm.s fmaxm.d fround.s fround.d froundnx.s froundnx.d
    fcvtmod.w.d fleq.s fleq.d fltq.s fltq.d csrrw csrrs csrrwi""".split()
    for m in required:
        c.check(m in INSTRUCTIONS, "missing encoder %s" % m)
        c.check(m in SPEC_PATTERNS, "missing spec pattern %s" % m)
        fn = globals().get(m.replace(".", "_"))
        c.check(callable(fn) and getattr(fn, "spec", None) is INSTRUCTIONS.get(m),
                "missing public function for %s" % m)
    c.check(set(INSTRUCTIONS) == set(required), "instruction set mismatch")


def _test_patterns(c):
    rng = random.Random(0x0F1A)
    for spec, ops, rm in _iter_cases(rng):
        word = spec.encode(*ops, rm=rm) if rm is not None else spec.encode(*ops)
        tag = "%s %r rm=%r -> %08x" % (spec.mnemonic, ops, rm, word)
        match, mask = _pattern(spec.mnemonic)
        c.check(0 <= word <= MASK32, "word out of range " + tag)
        c.check(word & 0x3 == 0x3, "not a 32-bit encoding " + tag)
        c.check((word & mask) == match, "fixed bits mismatch " + tag)
        f = _fields(word)
        k = spec.kind
        if k == "load":
            c.check((f["rd"], f["rs1"], to_signed64(f["imm_i"])) == (ops[0], ops[1], ops[2]),
                    "load fields " + tag)
        elif k == "store":
            c.check((f["rs2"], f["rs1"], to_signed64(f["imm_s"])) == (ops[0], ops[1], ops[2]),
                    "store fields " + tag)
        elif k == "csr":
            c.check((f["rd"], f["csr"], f["rs1"]) == (ops[0], ops[1], ops[2]), "csr fields " + tag)
        elif k == "csri":
            c.check((f["rd"], f["csr"], f["rs1"]) == (ops[0], ops[1], ops[2]), "csri fields " + tag)
        elif k == "fli":
            c.check((f["rd"], f["rs1"]) == (ops[0], ops[1]), "fli fields " + tag)
        elif k == "ffff_rm":
            c.check((f["rd"], f["rs1"], f["rs2"], f["rs3"]) == tuple(ops), "r4 fields " + tag)
        elif k in ("fff_rm", "fff", "xff"):
            c.check((f["rd"], f["rs1"], f["rs2"]) == tuple(ops), "r fields " + tag)
        else:
            c.check((f["rd"], f["rs1"]) == tuple(ops), "unary fields " + tag)
        if spec.has_rm:
            c.check(f["funct3"] == rm, "rm field " + tag)
    # Default rounding modes.
    for spec in INSTRUCTIONS.values():
        if not spec.has_rm:
            continue
        base = len([s for s in spec.operands if s != "rm"])
        w = spec.encode(*([1] * base))
        expect = RM_RTZ if spec.mnemonic == "fcvtmod.w.d" else (
            RM_RNE if spec.mnemonic in ("fcvt.d.s", "fcvt.d.w", "fcvt.d.wu", "fcvt.s.h", "fcvt.d.h")
            else RM_DYN)
        c.check(_fields(w)["funct3"] == expect, "default rm of %s" % spec.mnemonic)


def _test_golden_words(c):
    for (args, expect) in GOLDEN_WORDS:
        got = encode(*args)
        c.check(got == expect, "%r -> %08x, expected %08x" % (args, got, expect))
    # Named-register, positional-rm and keyword-rm spellings must agree.
    c.check(fadd_d("fa0", "fa1", "fa2", "rtz") == fadd_d(10, 11, 12, rm=RM_RTZ), "rm spelling")
    c.check(fmadd_s(1, 2, 3, 4) == enc_r4(OPC_MADD, 1, RM_DYN, 2, 3, FMT_S, 4), "fmadd default")
    c.check(xreg("fp") == 8 and xreg("s0") == 8 and freg("fs11") == 27, "abi names")
    c.check(fsw("ft0", "sp", -4) == enc_s(OPC_STORE_FP, WIDTH_W, 2, 0, -4 & 0xFFF), "fsw")
    # Pseudo-instructions.
    c.check(frcsr("a0") == csrrs("a0", "fcsr", "zero"), "frcsr")
    c.check(fscsr("a1") == csrrw(0, CSR_FCSR, 11), "fscsr 1-op")
    c.check(fscsr("a0", "a1") == csrrw(10, CSR_FCSR, 11), "fscsr 2-op")
    c.check(frrm(5) == csrrs(5, CSR_FRM, 0), "frrm")
    c.check(fsrm(6) == csrrw(0, CSR_FRM, 6), "fsrm")
    c.check(frflags(7) == csrrs(7, CSR_FFLAGS, 0), "frflags")
    c.check(fsflags(1, 2) == csrrw(1, CSR_FFLAGS, 2), "fsflags")
    c.check(fsrmi(RM_RUP) == 0x0021D073, "fsrmi rup = %08x" % fsrmi(RM_RUP))
    c.check(fsflagsi(0) == 0x00105073, "fsflagsi 0 = %08x" % fsflagsi(0))
    c.check(fscsri(3, 0x1F) == csrrwi(3, CSR_FCSR, 31), "fscsri")
    c.check(words_to_bytes([0x00C5F553, 0x12345678]) == bytes.fromhex("53f5c50078563412"), "bytes")
    c.check(words_to_hex_lines([0x00C5F553, 7]) == "00c5f553\n00000007\n", "hex lines")
    c.check(asm_text("fadd.s", "fa0", "fa1", "fa2") == "fadd.s f10, f11, f12", "asm text")
    c.check(asm_text("fadd.s", 1, 2, 3, rm="rmm") == "fadd.s f1, f2, f3, rmm", "asm text rm")
    c.check(asm_text("fsd", 1, 2, -8) == "fsd f1, -8(x2)", "asm text store")
    c.check(asm_text("fli.d", 4, 1) == "fli.d f4, min", "asm text fli")


def _test_errors(c):
    bad = [
        lambda: fadd_s(32, 0, 0),
        lambda: fadd_s(-1, 0, 0),
        lambda: fadd_s("x1", 0, 0),
        lambda: fadd_s(0, 0, 0, 5),
        lambda: fadd_s(0, 0, 0, 6),
        lambda: fadd_s(0, 0, 0, "foo"),
        lambda: fadd_s(0, 0),
        lambda: fsgnj_s(0, 0, 0, RM_RNE),
        lambda: fcvtmod_w_d(1, 2, RM_RNE),
        lambda: fcvtmod_w_d(1, 2, RM_DYN),
        lambda: flw(0, 0, 2048),
        lambda: fsd(0, 0, -2049),
        lambda: fli_s(0, 32),
        lambda: fli_d(0, -1),
        lambda: csrrwi(0, CSR_FRM, 32),
        lambda: csrrw(0, 0x1000, 0),
        lambda: csrrw(0, "mstatus", 0),
        lambda: fmv_x_w("fa0", "fa1"),
        lambda: fadd_s(True, 0, 0),
    ]
    for i, fn in enumerate(bad):
        try:
            fn()
        except (ValueError, TypeError):
            c.check(True, "")
        else:
            c.check(False, "invalid operand case %d was accepted" % i)


def _test_nan_boxing(c):
    c.check(CANON_QNAN_F32 == 0x7FC00000, "canon f32")
    c.check(CANON_QNAN_F64 == 0x7FF8000000000000, "canon f64")
    c.check(CANON_QNAN_F16 == 0x7E00, "canon f16")
    c.check(box_f32(0x3F800000) == 0xFFFFFFFF3F800000, "box f32")
    c.check(box_f32(0x1_3F800000) == 0xFFFFFFFF3F800000, "box f32 masks input")
    c.check(unbox_f32(0xFFFFFFFF3F800000) == 0x3F800000, "unbox f32")
    c.check(unbox_f32(0xFFFFFFFE3F800000) == CANON_QNAN_F32, "unbox f32 bad box")
    c.check(unbox_f32(0x000000003F800000) == CANON_QNAN_F32, "unbox f32 zero upper")
    c.check(unbox_f32(0x3FF0000000000000) == CANON_QNAN_F32, "unbox f32 of double")
    c.check(box_f16(0x3C00) == 0xFFFFFFFFFFFF3C00, "box f16")
    c.check(unbox_f16(0xFFFFFFFFFFFF3C00) == 0x3C00, "unbox f16")
    c.check(unbox_f16(0xFFFFFFFF00003C00) == CANON_QNAN_F16, "unbox f16 half boxed")
    c.check(unbox_f16(0x7FFFFFFFFFFF3C00) == CANON_QNAN_F16, "unbox f16 top bit")
    c.check(unbox_f16(box_f32(0x3C00)) == CANON_QNAN_F16, "unbox f16 of f32 box")
    c.check(unbox_f32(box_f16(0x3C00)) == 0xFFFF3C00, "f32 view of f16 box is a NaN")
    c.check(is_nan(unbox_f32(box_f16(0x3C00)), "S"), "f32 view of f16 box NaN")
    c.check(is_boxed_f32(box_f32(0)) and not is_boxed_f32(0), "is_boxed_f32")
    c.check(is_boxed_f16(box_f16(0)) and not is_boxed_f16(box_f32(0)), "is_boxed_f16")
    rng = random.Random(0xB0C5)
    for _ in range(256):
        v32 = rng.getrandbits(32)
        v16 = rng.getrandbits(16)
        c.check(unbox_f32(box_f32(v32)) == v32, "f32 roundtrip %08x" % v32)
        c.check(unbox_f16(box_f16(v16)) == v16, "f16 roundtrip %04x" % v16)
        c.check(unbox(box(v16, "H"), "H") == v16 and unbox(box(v32, "S"), "S") == v32, "generic")
        c.check(golden_fmv_x_w(golden_fmv_w_x(v32)) == sext(v32, 32), "fmv w roundtrip")
        c.check(golden_fmv_x_h(golden_fmv_h_x(v16)) == sext(v16, 16), "fmv h roundtrip")
    c.check(golden_fmv_x_w(0xFFFFFFFF80000000) == 0xFFFFFFFF80000000, "fmv.x.w sext")
    c.check(golden_fmv_x_w(0x123456787FFFFFFF) == 0x7FFFFFFF, "fmv.x.w low bits")
    c.check(golden_fmv_x_h(0xFFFFFFFFFFFF8000) == 0xFFFFFFFFFFFF8000, "fmv.x.h sext")
    c.check(golden_fmv_w_x(0xDEADBEEF12345678) == 0xFFFFFFFF12345678, "fmv.w.x box")
    c.check(golden_fmv_h_x(0xDEADBEEF12345678) == 0xFFFFFFFFFFFF5678, "fmv.h.x box")
    for fmt in ("H", "S", "D"):
        c.check(is_nan(CANON_QNAN[fmt], fmt) and not is_snan(CANON_QNAN[fmt], fmt), "canon q %s" % fmt)
        c.check(golden_fclass(CANON_QNAN[fmt], fmt) == FCLASS_QNAN, "canon class %s" % fmt)


def _test_fli(c):
    expected_values = [-1.0, None, 2.0 ** -16, 2.0 ** -15, 2.0 ** -8, 2.0 ** -7,
                       0.0625, 0.125, 0.25, 0.3125, 0.375, 0.4375, 0.5, 0.625, 0.75,
                       0.875, 1.0, 1.25, 1.5, 1.75, 2.0, 2.5, 3.0, 4.0, 8.0, 16.0,
                       128.0, 256.0, 32768.0, 65536.0, math.inf, math.nan]
    c.check(len(FLI_S_TABLE) == 32 and len(FLI_D_TABLE) == 32 and len(FLI_ASM_TOKENS) == 32, "sizes")
    c.check(len(set(FLI_S_TABLE)) == 32 and len(set(FLI_D_TABLE)) == 32, "unique")
    for i, v in enumerate(expected_values):
        s, d = FLI_S_TABLE[i], FLI_D_TABLE[i]
        if i == 1:
            c.check(s == 0x00800000 and golden_fclass(s, "S") == FCLASS_POS_NORMAL, "min S")
            c.check(d == 0x0010000000000000 and golden_fclass(d, "D") == FCLASS_POS_NORMAL, "min D")
            c.check(golden_fclass(s - 1, "S") == FCLASS_POS_SUBNORMAL, "min S is smallest normal")
            c.check(golden_fclass(d - 1, "D") == FCLASS_POS_SUBNORMAL, "min D is smallest normal")
        elif i == 31:
            c.check(s == CANON_QNAN_F32 and d == CANON_QNAN_F64, "nan entries canonical")
        else:
            c.check(float_to_bits(v, "S") == s, "FLI.S[%d] %08x vs %r" % (i, s, v))
            c.check(float_to_bits(v, "D") == d, "FLI.D[%d] %016x vs %r" % (i, d, v))
            if not math.isinf(v):
                c.check(round_to_format(int(v < 0), abs(Fraction(v)), "S", RM_RNE) == (s, 0),
                        "FLI.S[%d] exact" % i)
                c.check(float(FLI_ASM_TOKENS[i]) == v, "FLI token %d" % i)
            # The D table is the exact widening of the S table.
            c.check(golden_fcvt_fp(s, "S", "D", RM_RNE) == (d, 0), "FLI widen %d" % i)
        c.check(fli_lookup(s, "S") == i and fli_lookup(d, "D") == i, "lookup %d" % i)
        c.check(fli_s_reg(i) == box_f32(s) and fli_d_reg(i) == d, "reg value %d" % i)
    c.check(fli_lookup(0x40A00000, "S") is None, "5.0 not in FLI table")
    c.check(fli_lookup(0x8000000000000000, "D") is None, "-0.0 not in FLI table")
    # Values strictly increasing over indices 1..30 (index 0 is -1.0).
    vals = [bits_to_float(b, "D") for b in FLI_D_TABLE[1:31]]
    c.check(all(a < b for a, b in zip(vals, vals[1:])), "monotonic table")


def _test_golden_models(c):
    one_s, one_d, one_h = 0x3F800000, 0x3FF0000000000000, 0x3C00
    snan_s, qnan_s = 0x7F800001, 0x7FC00001
    pz, nz = 0x00000000, 0x80000000
    # fclass
    vectors = [(0xFF800000, FCLASS_NEG_INF), (0xBF800000, FCLASS_NEG_NORMAL),
               (0x807FFFFF, FCLASS_NEG_SUBNORMAL), (nz, FCLASS_NEG_ZERO), (pz, FCLASS_POS_ZERO),
               (0x00000001, FCLASS_POS_SUBNORMAL), (one_s, FCLASS_POS_NORMAL),
               (0x7F800000, FCLASS_POS_INF), (snan_s, FCLASS_SNAN), (qnan_s, FCLASS_QNAN),
               (0xFFBFFFFF, FCLASS_SNAN)]
    for bits, cls in vectors:
        c.check(golden_fclass(bits, "S") == cls, "fclass.s %08x" % bits)
    c.check(golden_fclass(0x7C01, "H") == FCLASS_SNAN and golden_fclass(0xFC00, "H") == FCLASS_NEG_INF, "fclass.h")
    c.check(golden_fclass(0x000FFFFFFFFFFFFF, "D") == FCLASS_POS_SUBNORMAL, "fclass.d sub")
    # compares
    c.check(golden_fcompare("feq", pz, nz, "S") == (1, 0), "feq +0 -0")
    c.check(golden_fcompare("flt", nz, pz, "S") == (0, 0), "flt -0 +0")
    c.check(golden_fcompare("fle", nz, pz, "S") == (1, 0), "fle -0 +0")
    c.check(golden_fcompare("feq", qnan_s, one_s, "S") == (0, 0), "feq qnan quiet")
    c.check(golden_fcompare("feq", snan_s, one_s, "S") == (0, FFLAG_NV), "feq snan")
    c.check(golden_fcompare("flt", qnan_s, one_s, "S") == (0, FFLAG_NV), "flt qnan signals")
    c.check(golden_fcompare("fle", one_s, qnan_s, "S") == (0, FFLAG_NV), "fle qnan signals")
    c.check(golden_fcompare("fltq", qnan_s, one_s, "S") == (0, 0), "fltq qnan quiet")
    c.check(golden_fcompare("fleq", one_s, qnan_s, "S") == (0, 0), "fleq qnan quiet")
    c.check(golden_fcompare("fltq", snan_s, one_s, "S") == (0, FFLAG_NV), "fltq snan")
    c.check(golden_fcompare("fleq", one_s, one_s, "S") == (1, 0), "fleq equal")
    c.check(golden_fcompare("fltq", 0xFF800000, 0xFF7FFFFF, "S") == (1, 0), "fltq -inf < -max")
    c.check(golden_fcompare("flt", 0x7F7FFFFF, 0x7F800000, "S") == (1, 0), "flt max < inf")
    c.check(golden_fcompare("feq", 0x7F800000, 0x7F800000, "S") == (1, 0), "feq inf inf")
    c.check(golden_fcompare("fle", 0x7F800000, 0xFF800000, "S") == (0, 0), "fle +inf -inf")
    c.check(golden_fcompare("flt", 0xBFF0000000000000, one_d, "D") == (1, 0), "flt.d -1 < 1")
    # min / max
    c.check(golden_fminmax("fmin", pz, nz, "S") == (nz, 0), "fmin +0 -0")
    c.check(golden_fminmax("fmax", nz, pz, "S") == (pz, 0), "fmax -0 +0")
    c.check(golden_fminmax("fmin", qnan_s, one_s, "S") == (one_s, 0), "fmin qnan num")
    c.check(golden_fminmax("fmax", one_s, snan_s, "S") == (one_s, FFLAG_NV), "fmax num snan")
    c.check(golden_fminmax("fmin", qnan_s, snan_s, "S") == (CANON_QNAN_F32, FFLAG_NV), "fmin nan nan")
    c.check(golden_fminmax("fminm", qnan_s, one_s, "S") == (CANON_QNAN_F32, 0), "fminm qnan")
    c.check(golden_fminmax("fmaxm", one_s, snan_s, "S") == (CANON_QNAN_F32, FFLAG_NV), "fmaxm snan")
    c.check(golden_fminmax("fminm", pz, nz, "S") == (nz, 0), "fminm zeros")
    c.check(golden_fminmax("fmaxm", 0xBF800000, one_s, "S") == (one_s, 0), "fmaxm -1 1")
    c.check(golden_fminmax("fmax", 0xFFF0000000000000, one_d, "D") == (one_d, 0), "fmax.d -inf")
    c.check(golden_fminmax("fmaxm", 0x7FF8000000000000, one_d, "D") == (CANON_QNAN_F64, 0), "fmaxm.d")
    # sign injection
    c.check(golden_fsgnj("fsgnj", one_s, nz, "S") == 0xBF800000, "fsgnj")
    c.check(golden_fsgnj("fsgnjn", one_s, one_s, "S") == 0xBF800000, "fneg")
    c.check(golden_fsgnj("fsgnjx", 0xBF800000, 0xBF800000, "S") == one_s, "fabs")
    c.check(golden_fsgnj("fsgnj", 0x7FF8000000000001, 0x8000000000000000, "D") == 0xFFF8000000000001, "fsgnj nan")
    # fp <-> fp conversions
    c.check(golden_fcvt_fp(one_h, "H", "S", RM_RNE) == (one_s, 0), "h->s 1.0")
    c.check(golden_fcvt_fp(0x0001, "H", "S", RM_RNE) == (0x33800000, 0), "h->s min sub")
    c.check(golden_fcvt_fp(0x7C01, "H", "D", RM_RNE) == (CANON_QNAN_F64, FFLAG_NV), "h->d snan")
    c.check(golden_fcvt_fp(0xFE00, "H", "S", RM_RNE) == (CANON_QNAN_F32, 0), "h->s qnan canon")
    c.check(golden_fcvt_fp(0x477FE800, "S", "H", RM_RNE) == (0x7BFF, FFLAG_NX), "s->h 65512")
    c.check(golden_fcvt_fp(0x477FF000, "S", "H", RM_RNE) == (0x7C00, FFLAG_OF | FFLAG_NX),
            "s->h 65520 tie rounds to overflow")
    c.check(golden_fcvt_fp(0x477FF000, "S", "H", RM_RTZ) == (0x7BFF, FFLAG_NX), "s->h rtz")
    c.check(golden_fcvt_fp(0x477FF000 + 0x1000, "S", "H", RM_RNE) == (0x7C00, FFLAG_OF | FFLAG_NX),
            "s->h overflow")
    c.check(golden_fcvt_fp(0x47800000, "S", "H", RM_RTZ) == (0x7BFF, FFLAG_OF | FFLAG_NX), "s->h of rtz")
    c.check(golden_fcvt_fp(0xC7800000, "S", "H", RM_RUP) == (0xFBFF, FFLAG_OF | FFLAG_NX), "s->h of rup neg")
    c.check(golden_fcvt_fp(0xC7800000, "S", "H", RM_RDN) == (0xFC00, FFLAG_OF | FFLAG_NX), "s->h of rdn neg")
    c.check(golden_fcvt_fp(0x33000000, "S", "H", RM_RNE) == (0x0000, FFLAG_UF | FFLAG_NX), "s->h tie to 0")
    c.check(golden_fcvt_fp(0x33000000, "S", "H", RM_RUP) == (0x0001, FFLAG_UF | FFLAG_NX), "s->h rup sub")
    c.check(golden_fcvt_fp(0x33000000, "S", "H", RM_RMM) == (0x0001, FFLAG_UF | FFLAG_NX), "s->h rmm sub")
    c.check(golden_fcvt_fp(0xB3000001, "S", "H", RM_RNE) == (0x8001, FFLAG_UF | FFLAG_NX), "s->h neg sub")
    c.check(golden_fcvt_fp(0x387FF000, "S", "H", RM_RNE) == (0x0400, FFLAG_NX), "s->h tiny-after-round")
    c.check(golden_fcvt_fp(0x387FF000, "S", "H", RM_RTZ) == (0x03FF, FFLAG_UF | FFLAG_NX), "s->h rtz tiny")
    c.check(golden_fcvt_fp(0x38800000, "S", "H", RM_RNE) == (0x0400, 0), "s->h min normal exact")
    c.check(golden_fcvt_fp(0x3FF0000000000001, "D", "S", RM_RNE) == (one_s, FFLAG_NX), "d->s")
    c.check(golden_fcvt_fp(0x3FF0000000000001, "D", "S", RM_RUP) == (0x3F800001, FFLAG_NX), "d->s rup")
    c.check(golden_fcvt_fp(0xFFF0000000000000, "D", "S", RM_RNE) == (0xFF800000, 0), "d->s -inf")
    c.check(golden_fcvt_fp(0x8000000000000000, "D", "H", RM_RNE) == (0x8000, 0), "d->h -0")
    c.check(golden_fcvt_fp(0x3FD5555555555555, "D", "H", RM_RNE) == (0x3555, FFLAG_NX), "d->h 1/3")
    rng = random.Random(0xC0DE)
    for _ in range(2000):
        b = rng.getrandbits(32)
        if is_nan(b, "S"):
            continue
        got, _ = golden_fcvt_fp(b, "S", "D", RM_RNE)
        c.check(got == float_to_bits(bits_to_float(b, "S"), "D"), "s->d %08x" % b)
        d = rng.getrandbits(64)
        if is_nan(d, "D"):
            continue
        val = bits_to_float(d, "D")
        try:
            ref = float_to_bits(val, "S")
        except OverflowError:
            ref = None
        if ref is not None and not math.isinf(val):
            c.check(golden_fcvt_fp(d, "D", "S", RM_RNE)[0] == ref, "d->s %016x" % d)
        try:
            ref_h = float_to_bits(val, "H")
        except OverflowError:
            ref_h = None
        if ref_h is not None and not math.isinf(val):
            c.check(golden_fcvt_fp(d, "D", "H", RM_RNE)[0] == ref_h, "d->h %016x" % d)
    # fp -> int
    c.check(golden_fcvt_to_int(0x3FC00000, "S", "W", RM_RNE) == (2, FFLAG_NX), "1.5 rne")
    c.check(golden_fcvt_to_int(0x40200000, "S", "W", RM_RNE) == (2, FFLAG_NX), "2.5 rne")
    c.check(golden_fcvt_to_int(0x40200000, "S", "W", RM_RMM) == (3, FFLAG_NX), "2.5 rmm")
    c.check(golden_fcvt_to_int(0xC0200000, "S", "W", RM_RMM) == (sext(-3 & MASK32, 32), FFLAG_NX), "-2.5 rmm")
    c.check(golden_fcvt_to_int(0xC0200000, "S", "L", RM_RTZ) == ((-2) & MASK64, FFLAG_NX), "-2.5 rtz")
    c.check(golden_fcvt_to_int(0xC0200000, "S", "L", RM_RDN) == ((-3) & MASK64, FFLAG_NX), "-2.5 rdn")
    c.check(golden_fcvt_to_int(0xC0200000, "S", "L", RM_RUP) == ((-2) & MASK64, FFLAG_NX), "-2.5 rup")
    c.check(golden_fcvt_to_int(0xBE99999A, "S", "WU", RM_RTZ) == (0, FFLAG_NX), "-0.3 wu rtz")
    c.check(golden_fcvt_to_int(0xBF800000, "S", "WU", RM_RTZ) == (0, FFLAG_NV), "-1 wu")
    c.check(golden_fcvt_to_int(qnan_s, "S", "W", RM_RTZ) == (0x7FFFFFFF, FFLAG_NV), "nan w")
    c.check(golden_fcvt_to_int(qnan_s, "S", "WU", RM_RTZ) == (MASK64, FFLAG_NV), "nan wu")
    c.check(golden_fcvt_to_int(qnan_s, "S", "L", RM_RTZ) == ((1 << 63) - 1, FFLAG_NV), "nan l")
    c.check(golden_fcvt_to_int(qnan_s, "S", "LU", RM_RTZ) == (MASK64, FFLAG_NV), "nan lu")
    c.check(golden_fcvt_to_int(0xFF800000, "S", "W", RM_RTZ) == (0xFFFFFFFF80000000, FFLAG_NV), "-inf w")
    c.check(golden_fcvt_to_int(0xFF800000, "S", "LU", RM_RTZ) == (0, FFLAG_NV), "-inf lu")
    c.check(golden_fcvt_to_int(0x4F000000, "S", "W", RM_RTZ) == (0x7FFFFFFF, FFLAG_NV), "2^31 w")
    c.check(golden_fcvt_to_int(0x4F000000, "S", "WU", RM_RTZ) == (0xFFFFFFFF80000000, 0), "2^31 wu sext")
    c.check(golden_fcvt_to_int(0xCF000000, "S", "W", RM_RTZ) == (0xFFFFFFFF80000000, 0), "-2^31 w")
    c.check(golden_fcvt_to_int(0x41DFFFFFFFC00000, "D", "W", RM_RNE) == (0x7FFFFFFF, 0), "d max w")
    c.check(golden_fcvt_to_int(0x41DFFFFFFFE00000, "D", "W", RM_RNE) == (0x7FFFFFFF, FFLAG_NV),
            "d (2^31-0.5) rne rounds out of range")
    c.check(golden_fcvt_to_int(0x43E0000000000000, "D", "LU", RM_RTZ) == (1 << 63, 0), "2^63 lu")
    c.check(golden_fcvt_to_int(0x0000000000000001, "D", "L", RM_RUP) == (1, FFLAG_NX), "tiny rup")
    # int -> fp
    c.check(golden_fcvt_from_int(0xFFFFFFFF, "W", "S", RM_RNE) == (0xBF800000, 0), "w -1")
    c.check(golden_fcvt_from_int(0xFFFFFFFF, "WU", "S", RM_RNE) == (0x4F800000, FFLAG_NX), "wu max")
    c.check(golden_fcvt_from_int(0xFFFFFFFF, "WU", "S", RM_RTZ) == (0x4F7FFFFF, FFLAG_NX), "wu max rtz")
    c.check(golden_fcvt_from_int(0xFFFFFFFF, "WU", "D", RM_RNE) == (0x41EFFFFFFFE00000, 0), "wu d exact")
    c.check(golden_fcvt_from_int(MASK64, "L", "D", RM_RNE) == (0xBFF0000000000000, 0), "l -1")
    c.check(golden_fcvt_from_int(MASK64, "LU", "D", RM_RNE) == (0x43F0000000000000, FFLAG_NX), "lu max")
    c.check(golden_fcvt_from_int(0x123456789ABCDEF0, "W", "S", RM_RNE)
            == golden_fcvt_from_int(0x9ABCDEF0, "W", "S", RM_RNE), "w uses low 32 bits")
    c.check(golden_fcvt_from_int(16777217, "L", "S", RM_RNE) == (0x4B800000, FFLAG_NX), "2^24+1 rne")
    c.check(golden_fcvt_from_int(16777217, "L", "S", RM_RUP) == (0x4B800001, FFLAG_NX), "2^24+1 rup")
    c.check(golden_fcvt_from_int(0, "L", "D", RM_RDN) == (0, 0), "zero is +0")
    # Zfa fround / froundnx
    c.check(golden_fround(0x3FC00000, "S", RM_RNE) == (0x40000000, 0), "fround 1.5")
    c.check(golden_fround(0x3FC00000, "S", RM_RNE, True) == (0x40000000, FFLAG_NX), "froundnx 1.5")
    c.check(golden_fround(0x40200000, "S", RM_RNE) == (0x40000000, 0), "fround 2.5 rne")
    c.check(golden_fround(0x40200000, "S", RM_RMM) == (0x40400000, 0), "fround 2.5 rmm")
    c.check(golden_fround(0xBE99999A, "S", RM_RTZ, True) == (0x80000000, FFLAG_NX), "fround -0.3 -> -0")
    c.check(golden_fround(0xBE99999A, "S", RM_RDN) == (0xBF800000, 0), "fround -0.3 rdn")
    c.check(golden_fround(0x3E99999A, "S", RM_RUP) == (one_s, 0), "fround 0.3 rup")
    c.check(golden_fround(0x4B000001, "S", RM_RNE, True) == (0x4B000001, 0), "fround large exact")
    c.check(golden_fround(0x7F800000, "S", RM_RNE, True) == (0x7F800000, 0), "fround inf")
    c.check(golden_fround(nz, "S", RM_RNE, True) == (nz, 0), "fround -0")
    c.check(golden_fround(snan_s, "S", RM_RNE) == (CANON_QNAN_F32, FFLAG_NV), "fround snan")
    c.check(golden_fround(0x7FF8000000000005, "D", RM_RNE) == (CANON_QNAN_F64, 0), "fround.d qnan")
    c.check(golden_fround(0x400C000000000000, "D", RM_RTZ, True) == (0x4008000000000000, FFLAG_NX), "3.5 rtz")
    # Zfa fcvtmod.w.d
    c.check(golden_fcvtmod_w_d(0x41F0000000000000) == (0, FFLAG_NV), "2^32 -> 0, NV")
    c.check(golden_fcvtmod_w_d(0x41F0000001000000) == (16, FFLAG_NV), "2^32+16 -> 16, NV")
    c.check(golden_fcvtmod_w_d(0x41E0000000000000) == (0xFFFFFFFF80000000, FFLAG_NV), "2^31 wraps")
    c.check(golden_fcvtmod_w_d(0xC1E0000000000000) == (0xFFFFFFFF80000000, 0), "-2^31 exact")
    c.check(golden_fcvtmod_w_d(0xBFF8000000000000) == (MASK64, FFLAG_NX), "-1.5 -> -1")
    c.check(golden_fcvtmod_w_d(0x3FE0000000000000) == (0, FFLAG_NX), "0.5 -> 0")
    c.check(golden_fcvtmod_w_d(0x7FF0000000000000) == (0, FFLAG_NV), "inf -> 0")
    c.check(golden_fcvtmod_w_d(CANON_QNAN_F64) == (0, FFLAG_NV), "nan -> 0")
    c.check(golden_fcvtmod_w_d(0x4540000000000000) == (0, FFLAG_NV), "2^85 -> 0")
    c.check(golden_fcvtmod_w_d(0x41F0000000000000 | (1 << 20)) == (1, FFLAG_NV), "low bits")
    # round_to_format against the host binary64 / binary32 arithmetic
    rng = random.Random(0xFACE)
    for _ in range(1000):
        num = rng.getrandbits(rng.randrange(1, 90)) | 1
        den = 1 << rng.randrange(0, 1100)
        val = Fraction(num, den)
        got, _ = round_to_format(0, val, "D", RM_RNE)
        # float(Fraction) is correctly rounded (nearest-even) by the host.
        c.check(got == float_to_bits(float(val), "D"), "rtf D %r" % val)


def _find_assembler():
    env = os.environ.get("FP_EXT_ASM")
    if env is not None:
        if env.strip().lower() in ("", "none", "0", "off"):
            return None
        return env
    return shutil.which("llvm-mc")


_ASM_ARGS = ["-triple=riscv64", "-mattr=+f,+d,+zfhmin,+zfa"]


def _run_asm(tool, text, extra):
    proc = subprocess.run([tool] + _ASM_ARGS + extra, input=text, capture_output=True,
                          text=True, timeout=600)
    return proc.returncode, proc.stdout, proc.stderr


def _parse_encodings(stdout):
    words = []
    for line in stdout.splitlines():
        pos = line.find("encoding: [")
        if pos < 0:
            continue
        body = line[pos + len("encoding: ["):line.index("]", pos)]
        bs = [int(t, 16) for t in body.split(",")]
        words.append(int.from_bytes(bytes(bs), "little") if len(bs) == 4 else -1)
    return words


def _test_assembler(c, tool):
    rng = random.Random(0xA55E)
    cases = []
    for spec, ops, rm in _iter_cases(rng):
        if rm is None:
            word = spec.encode(*ops)
            text = spec.asm(*ops)
        else:
            word = spec.encode(*ops, rm=rm)
            text = spec.asm(*ops, rm=rm)
        cases.append((text, word))
    # Default rounding mode spellings (rm omitted from the assembly text).
    for spec in INSTRUCTIONS.values():
        if spec.has_rm:
            base = [5] * len([s for s in spec.operands if s != "rm"])
            if spec.mnemonic == "fcvtmod.w.d":
                continue  # the assembler requires the explicit rtz operand
            cases.append((spec.asm(*base), spec.encode(*base)))
    # Golden words via their ABI spellings.
    for args, expect in GOLDEN_WORDS:
        cases.append((asm_text(*args), expect))
    text = "".join(t + "\n" for t, _ in cases)
    rc, out, err = _run_asm(tool, text, ["-show-encoding"])
    c.check(rc == 0, "assembler exit code %d: %s" % (rc, err.strip()[:400]))
    words = _parse_encodings(out)
    c.check(len(words) == len(cases), "assembler produced %d encodings for %d lines"
            % (len(words), len(cases)))
    for (t, w), got in zip(cases, words):
        c.check(got == w, "%-36s encoder %08x assembler %08x" % (t, w, got))
    # Every generated word must also disassemble as a valid instruction.
    uniq = sorted(set(w for _, w in cases))
    dis_in = "".join(" ".join("0x%02x" % b for b in struct.pack("<I", w)) + "\n" for w in uniq)
    rc, out, err = _run_asm(tool, dis_in, ["--disassemble"])
    c.check(rc == 0 and "invalid" not in err, "disassembler rejected words: %s" % err.strip()[:400])
    lines = [ln for ln in out.splitlines() if ln.strip() and not ln.lstrip().startswith(".")]
    c.check(len(lines) == len(uniq), "disassembled %d of %d words" % (len(lines), len(uniq)))
    print("       (%d assembled lines, %d unique words disassembled)" % (len(cases), len(uniq)))


def self_test():
    c = _Checker()
    print("RV64F/RV64D/Zfhmin/Zfa encoder and golden-model self-test")
    c.section("instruction coverage", _test_coverage)
    c.section("opcode-map bit patterns and fields", _test_patterns)
    c.section("golden words / pseudo-instructions", _test_golden_words)
    c.section("operand validation", _test_errors)
    c.section("NaN boxing and FMV semantics", _test_nan_boxing)
    c.section("Zfa FLI.S / FLI.D tables", _test_fli)
    c.section("IEEE-754 reference models", _test_golden_models)
    tool = _find_assembler()
    if tool:
        c.section("external assembler cross-check", lambda cc: _test_assembler(cc, tool))
    else:
        print("[SKIP] external assembler cross-check (assembler not found)")
    total = c.passed + c.failed
    if c.failed:
        print("RESULT: FAIL (%d of %d checks failed)" % (c.failed, total))
        return 1
    print("RESULT: PASS (%d/%d checks, 100%%)" % (c.passed, total))
    return 0


if __name__ == "__main__":
    sys.exit(self_test())
