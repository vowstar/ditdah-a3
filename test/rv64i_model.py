#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""Independent RV64I assembler and architectural reference model for DitDah-A3."""

from __future__ import annotations

from dataclasses import dataclass

import rvc_helpers as rvc

MASK64 = (1 << 64) - 1
MASK32 = (1 << 32) - 1


def sext(val: int, bits: int) -> int:
    sign = 1 << (bits - 1)
    return ((val & ((1 << bits) - 1)) ^ sign) - sign


def u64(val: int) -> int:
    return val & MASK64


def s64(val: int) -> int:
    return sext(val, 64)


def sext32_u64(val: int) -> int:
    return u64(sext(val & MASK32, 32))


# ---------------------------------------------------------------------------
# RV64I Instruction Encoders
# ---------------------------------------------------------------------------
def enc_r(opcode: int, rd: int, f3: int, rs1: int, rs2: int, f7: int) -> int:
    return ((f7 & 0x7F) << 25) | ((rs2 & 0x1F) << 20) | ((rs1 & 0x1F) << 15) | ((f3 & 0x7) << 12) | ((rd & 0x1F) << 7) | (opcode & 0x7F)


def enc_i(opcode: int, rd: int, f3: int, rs1: int, imm: int) -> int:
    return ((imm & 0xFFF) << 20) | ((rs1 & 0x1F) << 15) | ((f3 & 0x7) << 12) | ((rd & 0x1F) << 7) | (opcode & 0x7F)


def enc_s(opcode: int, f3: int, rs1: int, rs2: int, imm: int) -> int:
    imm12 = imm & 0xFFF
    return (((imm12 >> 5) & 0x7F) << 25) | ((rs2 & 0x1F) << 20) | ((rs1 & 0x1F) << 15) | ((f3 & 0x7) << 12) | ((imm12 & 0x1F) << 7) | (opcode & 0x7F)


def enc_b(f3: int, rs1: int, rs2: int, imm: int) -> int:
    imm13 = imm & 0x1FFF
    b12 = (imm13 >> 12) & 1
    b11 = (imm13 >> 11) & 1
    b10_5 = (imm13 >> 5) & 0x3F
    b4_1 = (imm13 >> 1) & 0xF
    return (b12 << 31) | (b10_5 << 25) | ((rs2 & 0x1F) << 20) | ((rs1 & 0x1F) << 15) | ((f3 & 0x7) << 12) | (b4_1 << 8) | (b11 << 7) | 0x63


def enc_u(opcode: int, rd: int, imm: int) -> int:
    return (imm & 0xFFFFF000) | ((rd & 0x1F) << 7) | (opcode & 0x7F)


def enc_j(rd: int, imm: int) -> int:
    imm21 = imm & 0x1FFFFF
    b20 = (imm21 >> 20) & 1
    b19_12 = (imm21 >> 12) & 0xFF
    b11 = (imm21 >> 11) & 1
    b10_1 = (imm21 >> 1) & 0x3FF
    return (b20 << 31) | (b10_1 << 21) | (b11 << 20) | (b19_12 << 12) | ((rd & 0x1F) << 7) | 0x6F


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

def FENCE() -> int: return 0x0000000F
def ECALL() -> int: return 0x00000073
def EBREAK() -> int: return 0x00100073
def NOP() -> int: return ADDI(0, 0, 0)


@dataclass(frozen=True)
class CommitEvent:
    order: int
    pc: int
    insn: int
    next_pc: int
    rd: int
    rd_write: int
    value: int
    trap: int
    cause: int
    tval: int
    mem_valid: int
    mem_write: int
    mem_addr: int
    mem_mask: int
    mem_data: int


class Rv64iModel:
    """Cycle-independent RV64IC reference model matching DitDah-A3 bare-memory contract."""

    def __init__(
        self,
        mem_size: int = 1048576,
        reset_vector: int = 0,
        enable_c: bool = True,
        enable_a: bool = False,
    ) -> None:
        self.mem_size = mem_size
        self.mem = bytearray(mem_size)
        self.regs = [0] * 32
        self.pc = reset_vector
        self.enable_c = enable_c
        self.enable_a = enable_a
        self.res_valid = False
        self.res_addr = 0
        self.res_size = 0
        self.order = 0
        self.trapped = False

    def load_words(self, base: int, words: list[int]) -> None:
        for i, w in enumerate(words):
            addr = base + i * 4
            self.mem[addr:addr + 4] = int(w & MASK32).to_bytes(4, "little")

    def load_bytes(self, base: int, data: bytes) -> None:
        self.mem[base:base + len(data)] = data

    def _in_range(self, addr: int, nbytes: int) -> bool:
        return addr >= 0 and addr + nbytes <= self.mem_size

    def _read_bytes(self, addr: int, nbytes: int) -> int:
        return int.from_bytes(self.mem[addr:addr + nbytes], "little")

    def _write_bytes(self, addr: int, nbytes: int, val: int) -> None:
        self.mem[addr:addr + nbytes] = int(val & ((1 << (nbytes * 8)) - 1)).to_bytes(nbytes, "little")

    def step(self) -> CommitEvent:
        assert not self.trapped, "Model stepped after trap"
        pc = self.pc
        if not self._in_range(pc, 2):
            self.trapped = True
            ev = CommitEvent(self.order, pc, 0, u64(pc + 4), 0, 0, 0, 1, 1, pc, 0, 0, 0, 0, 0)
            self.order += 1
            return ev

        lo16 = self._read_bytes(pc, 2)
        is_c = self.enable_c and ((lo16 & 0x3) != 0x3)
        if is_c:
            raw_insn = lo16
            step_bytes = 2
            c_ok, insn = rvc.expand_rvc(lo16)
            # RISC-V C.LUI with rd=0 and nzimm!=0 is a legal HINT (LUI x0, imm).
            if not c_ok and (lo16 & 0x3) == 1 and ((lo16 >> 13) & 0x7) == 3 and ((lo16 >> 7) & 0x1F) == 0:
                nzimm = (((lo16 >> 12) & 1) << 5) | ((lo16 >> 2) & 0x1F)
                if nzimm != 0:
                    c_ok = True
                    insn = LUI(0, sext(nzimm, 6) << 12)
            if not c_ok:
                insn = 0
        else:
            step_bytes = 4
            if not self._in_range(pc, 4):
                self.trapped = True
                ev = CommitEvent(self.order, pc, 0, u64(pc + 4), 0, 0, 0, 1, 1, pc, 0, 0, 0, 0, 0)
                self.order += 1
                return ev
            raw_insn = self._read_bytes(pc, 4)
            insn = raw_insn

        opcode = insn & 0x7F
        rd = (insn >> 7) & 0x1F
        f3 = (insn >> 12) & 0x7
        rs1 = (insn >> 15) & 0x1F
        rs2 = (insn >> 20) & 0x1F
        f7 = (insn >> 25) & 0x7F
        f6 = (insn >> 26) & 0x3F

        imm_i = sext(insn >> 20, 12)
        imm_s = sext(((insn >> 25) << 5) | ((insn >> 7) & 0x1F), 12)
        imm_b = sext((((insn >> 31) & 1) << 12) | (((insn >> 7) & 1) << 11) | (((insn >> 25) & 0x3F) << 5) | (((insn >> 8) & 0xF) << 1), 13)
        imm_u = sext(insn & 0xFFFFF000, 32)
        imm_j = sext((((insn >> 31) & 1) << 20) | (((insn >> 12) & 0xFF) << 12) | (((insn >> 20) & 1) << 11) | (((insn >> 21) & 0x3FF) << 1), 21)

        v1 = self.regs[rs1]
        v2 = self.regs[rs2]
        next_pc = u64(pc + step_bytes)
        align_mask = 1 if self.enable_c else 3
        rd_write = 0
        val = 0
        trap = 0
        cause = 0
        tval = 0
        mem_valid = 0
        mem_write = 0
        mem_addr = 0
        mem_mask = 0
        mem_data = 0

        if opcode == 0x37:  # LUI
            rd_write, val = (1 if rd else 0), u64(imm_u)
        elif opcode == 0x17:  # AUIPC
            rd_write, val = (1 if rd else 0), u64(pc + imm_u)
        elif opcode == 0x6F:  # JAL
            tgt = u64(pc + imm_j)
            if tgt & align_mask:
                trap, cause, tval, next_pc = 1, 0, tgt, tgt
            else:
                rd_write, val, next_pc = (1 if rd else 0), u64(pc + step_bytes), tgt
        elif opcode == 0x67 and f3 == 0:  # JALR
            tgt = u64((v1 + imm_i) & ~1)
            if tgt & align_mask:
                trap, cause, tval, next_pc = 1, 0, tgt, tgt
            else:
                rd_write, val, next_pc = (1 if rd else 0), u64(pc + step_bytes), tgt
        elif opcode == 0x63 and f3 in (0, 1, 4, 5, 6, 7):  # BRANCH
            taken = {
                0: v1 == v2,
                1: v1 != v2,
                4: s64(v1) < s64(v2),
                5: s64(v1) >= s64(v2),
                6: v1 < v2,
                7: v1 >= v2,
            }[f3]
            if taken:
                tgt = u64(pc + imm_b)
                if tgt & align_mask:
                    trap, cause, tval, next_pc = 1, 0, tgt, tgt
                else:
                    next_pc = tgt
        elif opcode == 0x03 and f3 in (0, 1, 2, 3, 4, 5, 6):  # LOAD
            addr = u64(v1 + imm_i)
            sz = f3 & 3
            nbytes = 1 << sz
            uns = (f3 >> 2) & 1
            if addr & (nbytes - 1):
                trap, cause, tval = 1, 4, addr
            elif not self._in_range(addr, nbytes):
                trap, cause, tval = 1, 5, addr
            else:
                raw = self._read_bytes(addr, nbytes)
                val = raw if (uns or nbytes == 8) else u64(sext(raw, nbytes * 8))
                rd_write = 1 if rd else 0
                mem_valid, mem_write, mem_addr, mem_mask, mem_data = 1, 0, addr, (1 << nbytes) - 1, val
        elif opcode == 0x23 and f3 in (0, 1, 2, 3):  # STORE
            addr = u64(v1 + imm_s)
            nbytes = 1 << f3
            if addr & (nbytes - 1):
                trap, cause, tval = 1, 6, addr
            elif not self._in_range(addr, nbytes):
                trap, cause, tval = 1, 7, addr
            else:
                self._write_bytes(addr, nbytes, v2)
                if self.res_valid and (addr >> 3) == (self.res_addr >> 3):
                    self.res_valid = False
                mem_valid, mem_write, mem_addr, mem_mask, mem_data = 1, 1, addr, (1 << nbytes) - 1, v2
        elif self.enable_a and opcode == 0x2F and f3 in (2, 3):  # RV64A LR/SC/AMO
            f5 = (insn >> 27) & 0x1F
            nbytes = 4 if f3 == 2 else 8
            is_lr = f5 == 0x02
            is_sc = f5 == 0x03
            valid_amo = f5 in (0x00, 0x01, 0x03, 0x04, 0x08, 0x0C, 0x10, 0x14, 0x18, 0x1C) or (is_lr and rs2 == 0)
            if not valid_amo:
                trap, cause, tval = 1, 2, raw_insn
            else:
                addr = u64(v1)
                if addr & (nbytes - 1):
                    trap, cause, tval = 1, (4 if is_lr else 6), addr
                elif not self._in_range(addr, nbytes):
                    trap, cause, tval = 1, (5 if is_lr else 7), addr
                elif is_lr:
                    raw = self._read_bytes(addr, nbytes)
                    val = sext32_u64(raw) if nbytes == 4 else u64(raw)
                    rd_write = 1 if rd else 0
                    self.res_valid = True
                    self.res_addr = addr
                    self.res_size = nbytes
                    mem_valid, mem_write, mem_addr, mem_mask, mem_data = 1, 0, addr, (1 << nbytes) - 1, val
                elif is_sc:
                    ok = self.res_valid and addr == self.res_addr and nbytes == self.res_size
                    self.res_valid = False
                    if ok:
                        self._write_bytes(addr, nbytes, v2)
                        val = 0
                        mem_valid, mem_write, mem_addr, mem_mask, mem_data = 1, 1, addr, (1 << nbytes) - 1, v2
                    else:
                        val = 1
                    rd_write = 1 if rd else 0
                else:
                    raw = self._read_bytes(addr, nbytes)
                    old_u = (raw & MASK32) if nbytes == 4 else u64(raw)
                    old_s = sext(old_u, 32) if nbytes == 4 else s64(old_u)
                    src_u = (v2 & MASK32) if nbytes == 4 else u64(v2)
                    src_s = sext(src_u, 32) if nbytes == 4 else s64(src_u)
                    if f5 == 0x01: new_u = src_u
                    elif f5 == 0x00: new_u = old_u + src_u
                    elif f5 == 0x04: new_u = old_u ^ src_u
                    elif f5 == 0x0C: new_u = old_u & src_u
                    elif f5 == 0x08: new_u = old_u | src_u
                    elif f5 == 0x10: new_u = old_u if old_s < src_s else src_u
                    elif f5 == 0x14: new_u = old_u if old_s > src_s else src_u
                    elif f5 == 0x18: new_u = old_u if old_u < src_u else src_u
                    else: new_u = old_u if old_u > src_u else src_u
                    new_u = (new_u & MASK32) if nbytes == 4 else u64(new_u)
                    self._write_bytes(addr, nbytes, new_u)
                    if self.res_valid and (addr >> 3) == (self.res_addr >> 3):
                        self.res_valid = False
                    val = sext32_u64(old_u) if nbytes == 4 else old_u
                    rd_write = 1 if rd else 0
                    mem_valid, mem_write, mem_addr, mem_mask, mem_data = 1, 1, addr, (1 << nbytes) - 1, new_u
        elif opcode == 0x13 and (f3 not in (1, 5) or (f3 == 1 and f6 == 0) or (f3 == 5 and f6 in (0, 0x10))):
            sh = rs2 | ((f7 & 1) << 5)
            if f3 == 0: val = u64(v1 + imm_i)
            elif f3 == 2: val = 1 if s64(v1) < imm_i else 0
            elif f3 == 3: val = 1 if v1 < u64(imm_i) else 0
            elif f3 == 4: val = u64(v1 ^ u64(imm_i))
            elif f3 == 6: val = u64(v1 | u64(imm_i))
            elif f3 == 7: val = u64(v1 & u64(imm_i))
            elif f3 == 1: val = u64(v1 << sh)
            elif f3 == 5: val = u64(s64(v1) >> sh) if f6 == 0x10 else u64(v1 >> sh)
            rd_write = 1 if rd else 0
        elif opcode == 0x1B and (f3 == 0 or (f3 == 1 and f7 == 0) or (f3 == 5 and f7 in (0, 0x20))):
            sh = rs2
            w1 = v1 & MASK32
            if f3 == 0: val = sext32_u64(w1 + imm_i)
            elif f3 == 1: val = sext32_u64(w1 << sh)
            elif f3 == 5: val = sext32_u64(sext(w1, 32) >> sh) if f7 == 0x20 else sext32_u64(w1 >> sh)
            rd_write = 1 if rd else 0
        elif opcode == 0x33 and (f7 == 0 or (f7 == 0x20 and f3 in (0, 5))):
            sh = v2 & 0x3F
            if f3 == 0: val = u64(v1 - v2) if f7 == 0x20 else u64(v1 + v2)
            elif f3 == 1: val = u64(v1 << sh)
            elif f3 == 2: val = 1 if s64(v1) < s64(v2) else 0
            elif f3 == 3: val = 1 if v1 < v2 else 0
            elif f3 == 4: val = u64(v1 ^ v2)
            elif f3 == 5: val = u64(s64(v1) >> sh) if f7 == 0x20 else u64(v1 >> sh)
            elif f3 == 6: val = u64(v1 | v2)
            elif f3 == 7: val = u64(v1 & v2)
            rd_write = 1 if rd else 0
        elif opcode == 0x3B and ((f3 == 0 and f7 in (0, 0x20)) or (f3 == 1 and f7 == 0) or (f3 == 5 and f7 in (0, 0x20))):
            sh = v2 & 0x1F
            w1 = v1 & MASK32
            w2 = v2 & MASK32
            if f3 == 0: val = sext32_u64(w1 - w2) if f7 == 0x20 else sext32_u64(w1 + w2)
            elif f3 == 1: val = sext32_u64(w1 << sh)
            elif f3 == 5: val = sext32_u64(sext(w1, 32) >> sh) if f7 == 0x20 else sext32_u64(w1 >> sh)
            rd_write = 1 if rd else 0
        elif opcode == 0x0F and f3 == 0:  # FENCE
            pass
        elif insn == 0x00000073:  # ECALL
            trap, cause, tval = 1, 11, 0
        elif insn == 0x00100073:  # EBREAK
            trap, cause, tval = 1, 3, pc
        else:
            trap, cause, tval = 1, 2, raw_insn

        if rd_write:
            self.regs[rd] = val
        else:
            val = 0
        if trap:
            self.trapped = True
            self.res_valid = False
            rd_write = 0
            val = 0
        else:
            self.pc = next_pc

        ev = CommitEvent(
            order=self.order,
            pc=pc,
            insn=raw_insn,
            next_pc=next_pc,
            rd=rd if (rd_write and not trap) else 0,
            rd_write=rd_write,
            value=val,
            trap=trap,
            cause=cause,
            tval=tval,
            mem_valid=mem_valid,
            mem_write=mem_write,
            mem_addr=mem_addr,
            mem_mask=mem_mask,
            mem_data=mem_data,
        )
        self.order += 1
        return ev

    def run_until_trap(self, max_steps: int = 10000) -> list[CommitEvent]:
        events: list[CommitEvent] = []
        for _ in range(max_steps):
            ev = self.step()
            events.append(ev)
            if ev.trap:
                return events
        raise RuntimeError(f"Reference model exceeded {max_steps} steps without trapping")
