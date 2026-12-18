#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""Deterministic RISC-V page-table builder and MMU walk reference model.

Supported translation schemes (RV64):

* Sv39   - 3 levels, 1 GiB / 2 MiB / 4 KiB leaves (satp.MODE = 8)
* Sv48   - 4 levels, 512 GiB / 1 GiB / 2 MiB / 4 KiB leaves (satp.MODE = 9)
* Sv39x4 - G-stage, 3 levels, 16 KiB root, 41-bit GPA (hgatp.MODE = 8)
* Sv48x4 - G-stage, 4 levels, 16 KiB root, 50-bit GPA (hgatp.MODE = 9)

PTE features: V/R/W/X/U/G/A/D, RSW, PPN, Svpbmt (PBMT[62:61]) and
Svnapot (N[63], 64 KiB NAPOT leaves).

The walker follows the privileged-architecture translation algorithm:

1. Address validity (canonical sign extension for VS/S-stage, zero upper
   bits for G-stage), with optional Ssnpm pointer masking (PMLEN 7 or 16)
   applied to explicit loads/stores only.
2. PTE validity and reserved encodings: V=0, R=0 & W=1, bits 60:54,
   PBMT=3, PBMT without PBMTE, N without Svnapot, reserved NAPOT encodings,
   D/A/U/N/PBMT set in a non-leaf PTE, and a pointer at level 0.
3. Misaligned superpage check.
4. U-bit check (SUM/MXR; G-stage always as U-mode).
5. R/W/X check (MXR, HLVX).
6. A/D handling: Svade raises a page fault, Svadu (ADUE=1) performs the
   hardware update (through G-stage as an implicit store for VS-stage PTEs).

Faults report exact cause codes (12/13/15 page faults, 20/21/23 guest-page
faults), stval/mtval, htval (faulting GPA >> 2), htinst pseudo-instructions
for implicit VS-stage PTE accesses, and the GVA flag.

Everything is pure Python and fully deterministic: physical memory is a
sparse dictionary and page-table frames come from a bump allocator.
"""

from __future__ import annotations

import hashlib
import random
import sys
from dataclasses import dataclass, field
from typing import Callable, Dict, List, NamedTuple, Optional, Tuple

__all__ = [
    "MASK64", "PAGE_SHIFT", "PTE_SIZE",
    "PAGE_4K", "PAGE_64K", "PAGE_2M", "PAGE_1G", "PAGE_512G",
    "PTE_V", "PTE_R", "PTE_W", "PTE_X", "PTE_U", "PTE_G", "PTE_A", "PTE_D",
    "PTE_RSW_MASK", "PTE_PPN_MASK", "PTE_RESERVED_MASK", "PTE_PBMT_MASK",
    "PTE_N", "PBMT_PMA", "PBMT_NC", "PBMT_IO", "PBMT_RSVD",
    "SATP_MODE_BARE", "SATP_MODE_SV39", "SATP_MODE_SV48",
    "HGATP_MODE_BARE", "HGATP_MODE_SV39X4", "HGATP_MODE_SV48X4",
    "ACCESS_FETCH", "ACCESS_LOAD", "ACCESS_STORE", "PRIV_U", "PRIV_S",
    "CAUSE_FETCH_PAGE_FAULT", "CAUSE_LOAD_PAGE_FAULT",
    "CAUSE_STORE_PAGE_FAULT", "CAUSE_FETCH_GUEST_PAGE_FAULT",
    "CAUSE_LOAD_GUEST_PAGE_FAULT", "CAUSE_STORE_GUEST_PAGE_FAULT",
    "PAGE_FAULT_CAUSE", "GUEST_PAGE_FAULT_CAUSE",
    "HTINST_VS_PTE_READ", "HTINST_VS_PTE_WRITE",
    "PagingScheme", "SV39", "SV48", "SV39X4", "SV48X4",
    "Pte", "make_pte", "decode_pte", "parse_flags",
    "Satp", "Hgatp", "encode_satp", "decode_satp", "encode_hgatp",
    "decode_hgatp", "scheme_for_satp", "scheme_for_hgatp",
    "PhysMem", "FrameAllocator", "GuestPhysView", "PageTableBuilder",
    "apply_pointer_mask", "WalkStep", "Fault", "Translation",
    "translate_stage1", "translate_gstage", "translate_two_stage",
]

# ---------------------------------------------------------------------------
# Architectural constants
# ---------------------------------------------------------------------------

MASK64 = (1 << 64) - 1
PAGE_SHIFT = 12
PTE_SIZE = 8
VPN_BITS = 9

PAGE_4K = 1 << 12
PAGE_64K = 1 << 16
PAGE_2M = 1 << 21
PAGE_1G = 1 << 30
PAGE_512G = 1 << 39

PTE_V = 1 << 0
PTE_R = 1 << 1
PTE_W = 1 << 2
PTE_X = 1 << 3
PTE_U = 1 << 4
PTE_G = 1 << 5
PTE_A = 1 << 6
PTE_D = 1 << 7
PTE_RSW_SHIFT = 8
PTE_RSW_MASK = 0x3 << PTE_RSW_SHIFT
PTE_PPN_SHIFT = 10
PPN_BITS = 44
PPN_MASK = (1 << PPN_BITS) - 1
PTE_PPN_MASK = PPN_MASK << PTE_PPN_SHIFT
PTE_RESERVED_SHIFT = 54
PTE_RESERVED_BITS = 7
PTE_RESERVED_MASK = ((1 << PTE_RESERVED_BITS) - 1) << PTE_RESERVED_SHIFT
PTE_PBMT_SHIFT = 61
PTE_PBMT_MASK = 0x3 << PTE_PBMT_SHIFT
PTE_N = 1 << 63

PBMT_PMA = 0
PBMT_NC = 1
PBMT_IO = 2
PBMT_RSVD = 3
PBMT_NAMES = {PBMT_PMA: "PMA", PBMT_NC: "NC", PBMT_IO: "IO", PBMT_RSVD: "RSVD"}

NAPOT_64K_BITS = 4
NAPOT_64K_PPN_LOW = 0x8

SATP_MODE_BARE = 0
SATP_MODE_SV39 = 8
SATP_MODE_SV48 = 9
HGATP_MODE_BARE = 0
HGATP_MODE_SV39X4 = 8
HGATP_MODE_SV48X4 = 9

ATP_MODE_SHIFT = 60
ATP_ID_SHIFT = 44
SATP_ASID_BITS = 16
HGATP_VMID_BITS = 14

ACCESS_FETCH = "fetch"
ACCESS_LOAD = "load"
ACCESS_STORE = "store"  # stores and AMOs
ACCESS_TYPES = (ACCESS_FETCH, ACCESS_LOAD, ACCESS_STORE)

PRIV_U = "U"  # U-mode (or VU-mode for two-stage translation)
PRIV_S = "S"  # S-mode (or VS-mode for two-stage translation)

CAUSE_FETCH_PAGE_FAULT = 12
CAUSE_LOAD_PAGE_FAULT = 13
CAUSE_STORE_PAGE_FAULT = 15
CAUSE_FETCH_GUEST_PAGE_FAULT = 20
CAUSE_LOAD_GUEST_PAGE_FAULT = 21
CAUSE_STORE_GUEST_PAGE_FAULT = 23

PAGE_FAULT_CAUSE = {
    ACCESS_FETCH: CAUSE_FETCH_PAGE_FAULT,
    ACCESS_LOAD: CAUSE_LOAD_PAGE_FAULT,
    ACCESS_STORE: CAUSE_STORE_PAGE_FAULT,
}
GUEST_PAGE_FAULT_CAUSE = {
    ACCESS_FETCH: CAUSE_FETCH_GUEST_PAGE_FAULT,
    ACCESS_LOAD: CAUSE_LOAD_GUEST_PAGE_FAULT,
    ACCESS_STORE: CAUSE_STORE_GUEST_PAGE_FAULT,
}
CAUSE_NAMES = {
    CAUSE_FETCH_PAGE_FAULT: "instruction page fault",
    CAUSE_LOAD_PAGE_FAULT: "load page fault",
    CAUSE_STORE_PAGE_FAULT: "store/AMO page fault",
    CAUSE_FETCH_GUEST_PAGE_FAULT: "instruction guest-page fault",
    CAUSE_LOAD_GUEST_PAGE_FAULT: "load guest-page fault",
    CAUSE_STORE_GUEST_PAGE_FAULT: "store/AMO guest-page fault",
}

# htinst pseudo-instructions for guest-page faults on implicit VS-stage
# page-table accesses (RV64: 64-bit PTE read / write).
HTINST_VS_PTE_READ = 0x00003000
HTINST_VS_PTE_WRITE = 0x00003020

# Fault reasons (diagnostic detail; the architectural result is the cause).
REASON_NON_CANONICAL = "non_canonical"
REASON_GPA_WIDTH = "gpa_width"
REASON_INVALID = "invalid"
REASON_RESERVED_WR = "reserved_wr"
REASON_RESERVED_BITS = "reserved_bits"
REASON_PBMT_DISABLED = "pbmt_disabled"
REASON_PBMT_RESERVED = "pbmt_reserved"
REASON_NAPOT_DISABLED = "napot_disabled"
REASON_NAPOT_RESERVED = "napot_reserved"
REASON_NONLEAF_RESERVED = "nonleaf_reserved"
REASON_NO_LEAF = "no_leaf"
REASON_MISALIGNED = "misaligned_superpage"
REASON_USER = "user_no_u"
REASON_SUPERVISOR_U = "supervisor_u"
REASON_GSTAGE_U = "gstage_no_u"
REASON_PERMISSION = "permission"
REASON_AD = "ad_svade"


# ---------------------------------------------------------------------------
# Paging schemes
# ---------------------------------------------------------------------------

@dataclass(frozen=True)
class PagingScheme:
    """Geometry of one translation scheme."""

    name: str
    levels: int
    addr_bits: int        # VA bits (VS/S-stage) or GPA bits (G-stage)
    root_index_bits: int  # 9, or 11 for the x4 G-stage root
    gstage: bool
    mode: int

    @property
    def root_entries(self) -> int:
        return 1 << self.root_index_bits

    @property
    def root_table_bytes(self) -> int:
        return self.root_entries * PTE_SIZE

    def index_bits(self, level: int) -> int:
        return self.root_index_bits if level == self.levels - 1 else VPN_BITS

    def vpn(self, addr: int, level: int) -> int:
        shift = PAGE_SHIFT + VPN_BITS * level
        return (addr >> shift) & ((1 << self.index_bits(level)) - 1)

    @staticmethod
    def level_size(level: int) -> int:
        return 1 << (PAGE_SHIFT + VPN_BITS * level)

    def leaf_sizes(self) -> Tuple[int, ...]:
        return tuple(self.level_size(lvl) for lvl in range(self.levels))

    def addr_valid(self, addr: int) -> bool:
        """Canonical check (sign-extended VA) or zero-extended GPA check."""
        addr &= MASK64
        if self.gstage:
            return (addr >> self.addr_bits) == 0
        upper = addr >> (self.addr_bits - 1)
        return upper == 0 or upper == (1 << (65 - self.addr_bits)) - 1


SV39 = PagingScheme("Sv39", 3, 39, VPN_BITS, False, SATP_MODE_SV39)
SV48 = PagingScheme("Sv48", 4, 48, VPN_BITS, False, SATP_MODE_SV48)
SV39X4 = PagingScheme("Sv39x4", 3, 41, VPN_BITS + 2, True, HGATP_MODE_SV39X4)
SV48X4 = PagingScheme("Sv48x4", 4, 50, VPN_BITS + 2, True, HGATP_MODE_SV48X4)

_SATP_SCHEMES = {SATP_MODE_SV39: SV39, SATP_MODE_SV48: SV48}
_HGATP_SCHEMES = {HGATP_MODE_SV39X4: SV39X4, HGATP_MODE_SV48X4: SV48X4}


def scheme_for_satp(mode: int) -> Optional[PagingScheme]:
    """Scheme for a satp/vsatp MODE value (None for Bare)."""
    if mode == SATP_MODE_BARE:
        return None
    if mode not in _SATP_SCHEMES:
        raise ValueError(f"unsupported satp MODE {mode}")
    return _SATP_SCHEMES[mode]


def scheme_for_hgatp(mode: int) -> Optional[PagingScheme]:
    """Scheme for an hgatp MODE value (None for Bare)."""
    if mode == HGATP_MODE_BARE:
        return None
    if mode not in _HGATP_SCHEMES:
        raise ValueError(f"unsupported hgatp MODE {mode}")
    return _HGATP_SCHEMES[mode]


def leaf_level_for_size(scheme: PagingScheme, size: int) -> Tuple[int, bool]:
    """Return (leaf level, is_napot) for a mapping size."""
    if size == PAGE_64K:
        return 0, True
    for level in range(scheme.levels):
        if scheme.level_size(level) == size:
            return level, False
    raise ValueError(f"{scheme.name} does not support a {size:#x}-byte leaf")


# ---------------------------------------------------------------------------
# PTE encode / decode
# ---------------------------------------------------------------------------

_FLAG_BITS = {
    "V": PTE_V, "R": PTE_R, "W": PTE_W, "X": PTE_X,
    "U": PTE_U, "G": PTE_G, "A": PTE_A, "D": PTE_D,
}


def parse_flags(flags: str) -> int:
    """Convert a flag string such as "RWXUAD" into PTE bits [7:0]."""
    bits = 0
    for ch in flags.upper():
        if ch not in _FLAG_BITS:
            raise ValueError(f"unknown PTE flag {ch!r}")
        bits |= _FLAG_BITS[ch]
    return bits


def make_pte(ppn: int, flags: str = "", *, valid: bool = True, rsw: int = 0,
             pbmt: int = PBMT_PMA, napot: bool = False,
             reserved: int = 0) -> int:
    """Encode a 64-bit PTE."""
    if not 0 <= ppn <= PPN_MASK:
        raise ValueError(f"PPN {ppn:#x} exceeds {PPN_BITS} bits")
    if not 0 <= rsw <= 3:
        raise ValueError("RSW is 2 bits")
    if not 0 <= pbmt <= 3:
        raise ValueError("PBMT is 2 bits")
    if not 0 <= reserved < (1 << PTE_RESERVED_BITS):
        raise ValueError("reserved field is 7 bits")
    raw = parse_flags(flags)
    if valid:
        raw |= PTE_V
    raw |= rsw << PTE_RSW_SHIFT
    raw |= ppn << PTE_PPN_SHIFT
    raw |= reserved << PTE_RESERVED_SHIFT
    raw |= pbmt << PTE_PBMT_SHIFT
    if napot:
        raw |= PTE_N
    return raw


@dataclass(frozen=True)
class Pte:
    """Decoded view of a raw 64-bit PTE."""

    raw: int

    v = property(lambda self: bool(self.raw & PTE_V))
    r = property(lambda self: bool(self.raw & PTE_R))
    w = property(lambda self: bool(self.raw & PTE_W))
    x = property(lambda self: bool(self.raw & PTE_X))
    u = property(lambda self: bool(self.raw & PTE_U))
    g = property(lambda self: bool(self.raw & PTE_G))
    a = property(lambda self: bool(self.raw & PTE_A))
    d = property(lambda self: bool(self.raw & PTE_D))
    n = property(lambda self: bool(self.raw & PTE_N))
    rsw = property(lambda self: (self.raw & PTE_RSW_MASK) >> PTE_RSW_SHIFT)
    ppn = property(lambda self: (self.raw >> PTE_PPN_SHIFT) & PPN_MASK)
    reserved = property(
        lambda self: (self.raw & PTE_RESERVED_MASK) >> PTE_RESERVED_SHIFT)
    pbmt = property(lambda self: (self.raw & PTE_PBMT_MASK) >> PTE_PBMT_SHIFT)

    @property
    def is_leaf(self) -> bool:
        return self.r or self.x

    @property
    def flags(self) -> str:
        return "".join(ch for ch, bit in _FLAG_BITS.items() if self.raw & bit)

    def __str__(self) -> str:
        extra = []
        if self.pbmt:
            extra.append(f"PBMT={PBMT_NAMES[self.pbmt]}")
        if self.n:
            extra.append("N")
        if self.rsw:
            extra.append(f"RSW={self.rsw}")
        if self.reserved:
            extra.append(f"RES={self.reserved:#x}")
        tail = (" " + " ".join(extra)) if extra else ""
        return f"PTE({self.raw:#018x} ppn={self.ppn:#x} {self.flags}{tail})"


def decode_pte(raw: int) -> Pte:
    return Pte(raw & MASK64)


# ---------------------------------------------------------------------------
# satp / hgatp
# ---------------------------------------------------------------------------

class Satp(NamedTuple):
    mode: int
    asid: int
    ppn: int


class Hgatp(NamedTuple):
    mode: int
    vmid: int
    ppn: int


def encode_satp(mode: int, asid: int, ppn: int) -> int:
    """Encode RV64 satp/vsatp: MODE[63:60] ASID[59:44] PPN[43:0]."""
    if mode not in (SATP_MODE_BARE, SATP_MODE_SV39, SATP_MODE_SV48):
        raise ValueError(f"unsupported satp MODE {mode}")
    if not 0 <= asid < (1 << SATP_ASID_BITS):
        raise ValueError("ASID is 16 bits")
    if not 0 <= ppn <= PPN_MASK:
        raise ValueError("PPN is 44 bits")
    return (mode << ATP_MODE_SHIFT) | (asid << ATP_ID_SHIFT) | ppn


def decode_satp(value: int) -> Satp:
    value &= MASK64
    return Satp(value >> ATP_MODE_SHIFT,
                (value >> ATP_ID_SHIFT) & ((1 << SATP_ASID_BITS) - 1),
                value & PPN_MASK)


def encode_hgatp(mode: int, vmid: int, ppn: int) -> int:
    """Encode RV64 hgatp: MODE[63:60] VMID[57:44] PPN[43:0].

    For x4 modes the root table is 16 KiB aligned, so PPN[1:0] must be 0.
    """
    if mode not in (HGATP_MODE_BARE, HGATP_MODE_SV39X4, HGATP_MODE_SV48X4):
        raise ValueError(f"unsupported hgatp MODE {mode}")
    if not 0 <= vmid < (1 << HGATP_VMID_BITS):
        raise ValueError("VMID is 14 bits")
    if not 0 <= ppn <= PPN_MASK:
        raise ValueError("PPN is 44 bits")
    if mode != HGATP_MODE_BARE and ppn & 0x3:
        raise ValueError("x4 root table must be 16 KiB aligned (PPN[1:0]=0)")
    return (mode << ATP_MODE_SHIFT) | (vmid << ATP_ID_SHIFT) | ppn


def decode_hgatp(value: int) -> Hgatp:
    value &= MASK64
    return Hgatp(value >> ATP_MODE_SHIFT,
                 (value >> ATP_ID_SHIFT) & ((1 << HGATP_VMID_BITS) - 1),
                 value & PPN_MASK)


# ---------------------------------------------------------------------------
# Memory model and allocation
# ---------------------------------------------------------------------------

class PhysMem:
    """Sparse 64-bit-word physical memory (unwritten words read as zero)."""

    def __init__(self) -> None:
        self._words: Dict[int, int] = {}

    @staticmethod
    def _check(addr: int) -> None:
        if addr < 0 or addr & 0x7:
            raise ValueError(f"unaligned 64-bit access at {addr:#x}")

    def read64(self, addr: int) -> int:
        self._check(addr)
        return self._words.get(addr, 0)

    def write64(self, addr: int, value: int) -> None:
        self._check(addr)
        if not 0 <= value <= MASK64:
            raise ValueError("value exceeds 64 bits")
        self._words[addr] = value

    def nonzero_words(self) -> List[Tuple[int, int]]:
        return sorted((a, v) for a, v in self._words.items() if v)

    def digest(self) -> str:
        h = hashlib.sha256()
        for addr, value in self.nonzero_words():
            h.update(addr.to_bytes(8, "little"))
            h.update(value.to_bytes(8, "little"))
        return h.hexdigest()


class FrameAllocator:
    """Deterministic bump allocator for page-table frames."""

    def __init__(self, base: int, limit: Optional[int] = None) -> None:
        if base % PAGE_4K:
            raise ValueError("allocator base must be 4 KiB aligned")
        self.base = base
        self.limit = limit
        self.next = base
        self.allocations: List[Tuple[int, int]] = []

    def alloc(self, size: int = PAGE_4K, align: Optional[int] = None) -> int:
        align = align or size
        if align & (align - 1):
            raise ValueError("alignment must be a power of two")
        addr = (self.next + align - 1) & ~(align - 1)
        if self.limit is not None and addr + size > self.limit:
            raise MemoryError("frame allocator exhausted")
        self.next = addr + size
        self.allocations.append((addr, size))
        return addr


class GuestPhysView:
    """Guest-physical memory view backed by a G-stage page table.

    Used to build VS-stage page tables whose frames live in guest
    physical memory.  The lookup is a software walk (no permission checks).
    """

    def __init__(self, mem: PhysMem, gstage: "PageTableBuilder") -> None:
        self.mem = mem
        self.gstage = gstage

    def read64(self, gpa: int) -> int:
        return self.mem.read64(self.gstage.lookup(gpa))

    def write64(self, gpa: int, value: int) -> None:
        self.mem.write64(self.gstage.lookup(gpa), value)


class PageTableBuilder:
    """Build page tables for one scheme in a (physical or guest) memory."""

    def __init__(self, mem, scheme: PagingScheme, alloc: FrameAllocator,
                 root: Optional[int] = None) -> None:
        self.mem = mem
        self.scheme = scheme
        self.alloc = alloc
        if root is None:
            root = alloc.alloc(scheme.root_table_bytes,
                               align=scheme.root_table_bytes)
        if root % scheme.root_table_bytes:
            raise ValueError(f"{scheme.name} root must be "
                             f"{scheme.root_table_bytes}-byte aligned")
        self.root = root
        self.tables: List[int] = [root]

    # -- root pointers ----------------------------------------------------
    @property
    def root_ppn(self) -> int:
        return self.root >> PAGE_SHIFT

    def satp(self, asid: int = 0) -> int:
        if self.scheme.gstage:
            raise ValueError("G-stage tables are referenced by hgatp")
        return encode_satp(self.scheme.mode, asid, self.root_ppn)

    def hgatp(self, vmid: int = 0) -> int:
        if not self.scheme.gstage:
            raise ValueError("VS/S-stage tables are referenced by satp/vsatp")
        return encode_hgatp(self.scheme.mode, vmid, self.root_ppn)

    # -- helpers ------------------------------------------------------------
    def _check_addr(self, va: int) -> None:
        if not self.scheme.addr_valid(va):
            raise ValueError(f"{va:#x} is not a valid {self.scheme.name} address")

    def pte_addr(self, va: int, level: int) -> int:
        """Address (in this builder's memory) of the PTE for va at level."""
        sch = self.scheme
        table = self.root
        for lvl in range(sch.levels - 1, level - 1, -1):
            addr = table + sch.vpn(va, lvl) * PTE_SIZE
            if lvl == level:
                return addr
            pte = decode_pte(self.mem.read64(addr))
            if not pte.v or pte.is_leaf:
                raise KeyError(f"no level-{lvl - 1} table for {va:#x}")
            table = pte.ppn << PAGE_SHIFT
        raise KeyError(f"level {level} out of range")

    def read_pte(self, va: int, level: int) -> int:
        return self.mem.read64(self.pte_addr(va, level))

    def write_pte(self, va: int, level: int, raw: int) -> int:
        """Overwrite a PTE (for negative tests); returns the old value."""
        addr = self.pte_addr(va, level)
        old = self.mem.read64(addr)
        self.mem.write64(addr, raw & MASK64)
        return old

    def modify_pte(self, va: int, level: int, set_bits: int = 0,
                   clear_bits: int = 0) -> int:
        addr = self.pte_addr(va, level)
        old = self.mem.read64(addr)
        self.mem.write64(addr, ((old & ~clear_bits) | set_bits) & MASK64)
        return old

    # -- mapping ------------------------------------------------------------
    def map(self, va: int, pa: int, size: int = PAGE_4K, flags: str = "RWAD",
            *, pbmt: int = PBMT_PMA, rsw: int = 0) -> int:
        """Map [va, va+size) -> [pa, pa+size); returns the leaf PTE address.

        size selects the leaf: 4 KiB, 64 KiB (Svnapot), 2 MiB, 1 GiB, 512 GiB.
        """
        sch = self.scheme
        level, napot = leaf_level_for_size(sch, size)
        self._check_addr(va)
        if va % size or pa % size:
            raise ValueError(f"va {va:#x} / pa {pa:#x} not {size:#x} aligned")
        if (pa >> PAGE_SHIFT) > PPN_MASK:
            raise ValueError(f"pa {pa:#x} exceeds 56 bits")
        bits = parse_flags(flags)
        if not bits & (PTE_R | PTE_X):
            raise ValueError("leaf PTE needs R or X")
        if bits & PTE_W and not bits & PTE_R:
            raise ValueError("W without R is a reserved encoding")
        table = self.root
        for lvl in range(sch.levels - 1, level, -1):
            addr = table + sch.vpn(va, lvl) * PTE_SIZE
            pte = decode_pte(self.mem.read64(addr))
            if pte.v:
                if pte.is_leaf:
                    raise ValueError(f"{va:#x} overlaps a level-{lvl} leaf")
                table = pte.ppn << PAGE_SHIFT
            else:
                new = self.alloc.alloc(PAGE_4K)
                self.tables.append(new)
                self.mem.write64(addr, make_pte(new >> PAGE_SHIFT))
                table = new
        ppn = pa >> PAGE_SHIFT
        if napot:
            ppn = (ppn & ~((1 << NAPOT_64K_BITS) - 1)) | NAPOT_64K_PPN_LOW
            first = sch.vpn(va, 0) & ~((1 << NAPOT_64K_BITS) - 1)
            count = 1 << NAPOT_64K_BITS
        else:
            first = sch.vpn(va, level)
            count = 1
        raw = make_pte(ppn, flags, rsw=rsw, pbmt=pbmt, napot=napot)
        for idx in range(first, first + count):
            addr = table + idx * PTE_SIZE
            if self.mem.read64(addr) & PTE_V:
                raise ValueError(f"{va:#x} is already mapped")
        for idx in range(first, first + count):
            self.mem.write64(table + idx * PTE_SIZE, raw)
        return table + sch.vpn(va, level) * PTE_SIZE

    def map_range(self, va: int, pa: int, length: int, size: int = PAGE_4K,
                  flags: str = "RWAD", **kwargs) -> None:
        if length % size:
            raise ValueError("length must be a multiple of size")
        for off in range(0, length, size):
            self.map(va + off, pa + off, size, flags, **kwargs)

    def lookup(self, va: int) -> int:
        """Software walk without permission checks; KeyError if unmapped."""
        sch = self.scheme
        table = self.root
        for lvl in range(sch.levels - 1, -1, -1):
            pte = decode_pte(self.mem.read64(table + sch.vpn(va, lvl) * PTE_SIZE))
            if not pte.v:
                break
            if pte.is_leaf:
                if pte.n:
                    base = (pte.ppn & ~0xF) << PAGE_SHIFT
                    return base | (va & (PAGE_64K - 1))
                size = sch.level_size(lvl)
                return ((pte.ppn << PAGE_SHIFT) & ~(size - 1)) | (va & (size - 1))
            table = pte.ppn << PAGE_SHIFT
        raise KeyError(f"{va:#x} is not mapped in {sch.name}")


# ---------------------------------------------------------------------------
# Walk results
# ---------------------------------------------------------------------------

@dataclass(frozen=True)
class WalkStep:
    """One implicit page-table access."""

    stage: str        # "S", "VS" or "G"
    level: int
    pte_addr: int     # address in the stage's table space (GPA for VS)
    pte_pa: int       # supervisor-physical address actually accessed
    pte: int          # value read (or written for A/D updates)
    write: bool = False


@dataclass(frozen=True)
class Fault:
    cause: int
    tval: int                  # stval/mtval (the (masked) faulting VA)
    htval: int = 0             # faulting GPA >> 2 for guest-page faults
    htinst: int = 0
    gva: bool = False          # hstatus.GVA / mstatus.GVA
    guest: bool = False        # guest-page fault
    stage: str = "S"
    reason: str = ""
    implicit: bool = False     # G-stage fault on a VS-stage PTE access
    level: Optional[int] = None

    @property
    def name(self) -> str:
        return CAUSE_NAMES[self.cause]

    def __str__(self) -> str:
        s = (f"{self.name} (cause {self.cause}) tval={self.tval:#x} "
             f"stage={self.stage} reason={self.reason}")
        if self.guest:
            s += f" htval={self.htval:#x} htinst={self.htinst:#x}"
        return s


@dataclass
class Translation:
    access: str
    va: int                           # input address
    eff_va: int                       # address after pointer masking
    pa: Optional[int] = None
    gpa: Optional[int] = None         # two-stage / G-stage only
    level: Optional[int] = None       # first-stage leaf level
    page_size: Optional[int] = None
    pte: Optional[int] = None
    pte_addr: Optional[int] = None
    napot: bool = False
    g_level: Optional[int] = None
    g_page_size: Optional[int] = None
    g_pte: Optional[int] = None
    g_pte_addr: Optional[int] = None
    g_napot: bool = False
    pbmt: int = PBMT_PMA              # effective memory type
    fault: Optional[Fault] = None
    steps: List[WalkStep] = field(default_factory=list)

    @property
    def ok(self) -> bool:
        return self.fault is None

    @property
    def reads(self) -> int:
        return sum(1 for s in self.steps if not s.write)

    @property
    def writes(self) -> List[WalkStep]:
        return [s for s in self.steps if s.write]

    @property
    def effective_page_size(self) -> Optional[int]:
        sizes = [s for s in (self.page_size, self.g_page_size) if s]
        return min(sizes) if sizes else None

    def __str__(self) -> str:
        if self.fault:
            return f"{self.access} {self.va:#x}: {self.fault}"
        gpa = f" gpa={self.gpa:#x}" if self.gpa is not None else ""
        return (f"{self.access} {self.va:#x} ->{gpa} pa={self.pa:#x} "
                f"pbmt={PBMT_NAMES[self.pbmt]}")


# ---------------------------------------------------------------------------
# Walker core
# ---------------------------------------------------------------------------

class _WalkFault(Exception):
    def __init__(self, reason: str, level: Optional[int]) -> None:
        super().__init__(reason)
        self.reason = reason
        self.level = level


class _ImplicitGuestFault(Exception):
    def __init__(self, reason: str, gpa: int, write: bool,
                 level: Optional[int]) -> None:
        super().__init__(reason)
        self.reason = reason
        self.gpa = gpa
        self.write = write
        self.level = level


@dataclass(frozen=True)
class _Leaf:
    pa: int
    level: Optional[int]
    page_size: Optional[int]
    pte: Optional[int]
    pte_addr: Optional[int]
    pbmt: int
    napot: bool


def _check_access(access: str) -> None:
    if access not in ACCESS_TYPES:
        raise ValueError(f"access must be one of {ACCESS_TYPES}")


def _check_priv(priv: str) -> None:
    if priv not in (PRIV_U, PRIV_S):
        raise ValueError("priv must be 'U' or 'S'")


def apply_pointer_mask(addr: int, pm_len: int, *, sign_extend: bool) -> int:
    """Ssnpm/Smnpm ignore transformation of the upper pm_len bits.

    Virtual addresses are sign-extended from bit XLEN-PMLEN-1; physical
    (Bare) addresses are zero-extended.
    """
    addr &= MASK64
    if pm_len == 0:
        return addr
    if pm_len not in (7, 16):
        raise ValueError("PMLEN must be 0, 7 or 16")
    width = 64 - pm_len
    low = addr & ((1 << width) - 1)
    if sign_extend and (low >> (width - 1)) & 1:
        low |= MASK64 ^ ((1 << width) - 1)
    return low


def _identity(addr: int, write: bool) -> int:
    return addr


def _walk(scheme: PagingScheme, root: int, addr: int, access: str, *,
          read64: Callable[[int], int], write64: Callable[[int, int], None],
          xlate_pte: Callable[[int, bool], int], user: bool, sum_: bool,
          mxr: bool, hlvx: bool, adue: bool, pbmte: bool, svnapot: bool,
          stage: str, steps: List[WalkStep]) -> _Leaf:
    """Generic table walk; raises _WalkFault (or _ImplicitGuestFault)."""
    table = root
    for level in range(scheme.levels - 1, -1, -1):
        pte_addr = table + scheme.vpn(addr, level) * PTE_SIZE
        pte_pa = xlate_pte(pte_addr, False)
        raw = read64(pte_pa)
        steps.append(WalkStep(stage, level, pte_addr, pte_pa, raw))
        pte = decode_pte(raw)

        # Validity and reserved encodings.
        if not pte.v:
            raise _WalkFault(REASON_INVALID, level)
        if pte.w and not pte.r:
            raise _WalkFault(REASON_RESERVED_WR, level)
        if pte.reserved:
            raise _WalkFault(REASON_RESERVED_BITS, level)
        if pte.pbmt and not pbmte:
            raise _WalkFault(REASON_PBMT_DISABLED, level)
        if pte.pbmt == PBMT_RSVD:
            raise _WalkFault(REASON_PBMT_RESERVED, level)
        if pte.n and not svnapot:
            raise _WalkFault(REASON_NAPOT_DISABLED, level)

        if not pte.is_leaf:
            # Pointer: D, A, U, N and PBMT are reserved in non-leaf PTEs.
            if pte.raw & (PTE_D | PTE_A | PTE_U | PTE_N | PTE_PBMT_MASK):
                raise _WalkFault(REASON_NONLEAF_RESERVED, level)
            table = pte.ppn << PAGE_SHIFT
            continue

        # Leaf PTE.
        if pte.n and (level != 0 or
                      (pte.ppn & ((1 << NAPOT_64K_BITS) - 1)) != NAPOT_64K_PPN_LOW):
            raise _WalkFault(REASON_NAPOT_RESERVED, level)
        if level > 0 and pte.ppn & ((1 << (VPN_BITS * level)) - 1):
            raise _WalkFault(REASON_MISALIGNED, level)

        # U bit.
        if scheme.gstage:
            if not pte.u:
                raise _WalkFault(REASON_GSTAGE_U, level)
        elif user:
            if not pte.u:
                raise _WalkFault(REASON_USER, level)
        elif pte.u and (access == ACCESS_FETCH or not sum_):
            raise _WalkFault(REASON_SUPERVISOR_U, level)

        # R/W/X.
        if access == ACCESS_FETCH:
            allowed = pte.x
        elif access == ACCESS_LOAD:
            allowed = pte.x if hlvx else (pte.r or (mxr and pte.x))
        else:
            allowed = pte.w
        if not allowed:
            raise _WalkFault(REASON_PERMISSION, level)

        # A/D.
        is_store = access == ACCESS_STORE
        if not pte.a or (is_store and not pte.d):
            if not adue:
                raise _WalkFault(REASON_AD, level)
            new = raw | PTE_A | (PTE_D if is_store else 0)
            wpa = xlate_pte(pte_addr, True)
            write64(wpa, new)
            steps.append(WalkStep(stage, level, pte_addr, wpa, new, True))
            raw = new

        if pte.n:
            size = PAGE_64K
            base = (pte.ppn & ~((1 << NAPOT_64K_BITS) - 1)) << PAGE_SHIFT
        else:
            size = scheme.level_size(level)
            base = pte.ppn << PAGE_SHIFT
        return _Leaf(base | (addr & (size - 1)), level, size, raw, pte_addr,
                     pte.pbmt, pte.n)
    raise _WalkFault(REASON_NO_LEAF, 0)


def _gstage(mem, hgatp: int, gpa: int, access: str, *, mxr: bool, hlvx: bool,
            adue: bool, pbmte: bool, svnapot: bool,
            steps: List[WalkStep]) -> _Leaf:
    fields = decode_hgatp(hgatp)
    scheme = scheme_for_hgatp(fields.mode)
    if scheme is None:
        return _Leaf(gpa, None, None, None, None, PBMT_PMA, False)
    if not scheme.addr_valid(gpa):
        raise _WalkFault(REASON_GPA_WIDTH, None)
    root = (fields.ppn & ~0x3) << PAGE_SHIFT  # PPN[1:0] read as zero
    return _walk(scheme, root, gpa, access, read64=mem.read64,
                 write64=mem.write64, xlate_pte=_identity, user=True,
                 sum_=False, mxr=mxr, hlvx=hlvx, adue=adue, pbmte=pbmte,
                 svnapot=svnapot, stage="G", steps=steps)


# ---------------------------------------------------------------------------
# Public translation entry points
# ---------------------------------------------------------------------------

def translate_stage1(mem, satp: int, va: int, access: str, *,
                     priv: str = PRIV_S, sum_: bool = False,
                     mxr: bool = False, adue: bool = False,
                     pbmte: bool = True, svnapot: bool = True,
                     pm_len: int = 0) -> Translation:
    """Single-stage (S/U-mode, V=0) translation through satp.

    adue  : menvcfg.ADUE (True = Svadu hardware A/D update, False = Svade)
    pbmte : menvcfg.PBMTE
    pm_len: Ssnpm PMLEN for explicit loads/stores (0 = disabled)
    """
    _check_access(access)
    _check_priv(priv)
    va &= MASK64
    fields = decode_satp(satp)
    scheme = scheme_for_satp(fields.mode)
    plen = 0 if access == ACCESS_FETCH else pm_len
    eff = apply_pointer_mask(va, plen, sign_extend=scheme is not None)
    tr = Translation(access, va, eff)
    if scheme is None:
        tr.pa = eff
        return tr
    cause = PAGE_FAULT_CAUSE[access]
    if not scheme.addr_valid(eff):
        tr.fault = Fault(cause, eff, stage="S", reason=REASON_NON_CANONICAL)
        return tr
    try:
        leaf = _walk(scheme, fields.ppn << PAGE_SHIFT, eff, access,
                     read64=mem.read64, write64=mem.write64,
                     xlate_pte=_identity, user=priv == PRIV_U, sum_=sum_,
                     mxr=mxr, hlvx=False, adue=adue, pbmte=pbmte,
                     svnapot=svnapot, stage="S", steps=tr.steps)
    except _WalkFault as exc:
        tr.fault = Fault(cause, eff, stage="S", reason=exc.reason,
                         level=exc.level)
        return tr
    tr.pa, tr.level, tr.page_size = leaf.pa, leaf.level, leaf.page_size
    tr.pte, tr.pte_addr, tr.napot, tr.pbmt = (leaf.pte, leaf.pte_addr,
                                              leaf.napot, leaf.pbmt)
    return tr


def translate_gstage(mem, hgatp: int, gpa: int, access: str, *,
                     mxr: bool = False, hlvx: bool = False,
                     adue: bool = False, pbmte: bool = True,
                     svnapot: bool = True,
                     gva: Optional[int] = None) -> Translation:
    """G-stage only translation of a guest physical address.

    tval is the guest virtual address when gva is given, otherwise the GPA
    (equal to the GVA when vsatp is Bare).  htval = GPA >> 2.
    """
    _check_access(access)
    gpa &= MASK64
    tr = Translation(access, gpa, gpa, gpa=gpa)
    try:
        leaf = _gstage(mem, hgatp, gpa, access, mxr=mxr, hlvx=hlvx, adue=adue,
                       pbmte=pbmte, svnapot=svnapot, steps=tr.steps)
    except _WalkFault as exc:
        tr.fault = Fault(GUEST_PAGE_FAULT_CAUSE[access],
                         gpa if gva is None else gva & MASK64,
                         htval=gpa >> 2, gva=gva is not None, guest=True,
                         stage="G", reason=exc.reason, level=exc.level)
        return tr
    tr.pa, tr.g_level, tr.g_page_size = leaf.pa, leaf.level, leaf.page_size
    tr.g_pte, tr.g_pte_addr, tr.g_napot = leaf.pte, leaf.pte_addr, leaf.napot
    tr.pbmt = leaf.pbmt
    return tr


def translate_two_stage(mem, vsatp: int, hgatp: int, gva: int, access: str, *,
                        priv: str = PRIV_S, vs_sum: bool = False,
                        vs_mxr: bool = False, mxr: bool = False,
                        hlvx: bool = False, vs_adue: bool = False,
                        g_adue: bool = False, vs_pbmte: bool = True,
                        g_pbmte: bool = True, svnapot: bool = True,
                        pm_len: int = 0) -> Translation:
    """Two-stage (V=1) translation: VS-stage via vsatp, G-stage via hgatp.

    priv    : 'S' = VS-mode, 'U' = VU-mode
    vs_sum  : vsstatus.SUM          vs_mxr : vsstatus.MXR
    mxr     : sstatus/mstatus.MXR (applies to both stages for explicit loads)
    hlvx    : HLVX.HU/WU (loads require execute permission at both stages)
    vs_adue : henvcfg.ADUE          g_adue : menvcfg.ADUE
    vs_pbmte: henvcfg.PBMTE         g_pbmte: menvcfg.PBMTE
    pm_len  : PMLEN applied to the guest virtual address
    """
    _check_access(access)
    _check_priv(priv)
    gva &= MASK64
    vs_fields = decode_satp(vsatp)
    vs_scheme = scheme_for_satp(vs_fields.mode)
    scheme_for_hgatp(decode_hgatp(hgatp).mode)  # validates MODE
    plen = 0 if access == ACCESS_FETCH else pm_len
    eff = apply_pointer_mask(gva, plen, sign_extend=vs_scheme is not None)
    tr = Translation(access, gva, eff)
    steps = tr.steps
    g_cfg = dict(adue=g_adue, pbmte=g_pbmte, svnapot=svnapot)

    def implicit(gpa: int, write: bool) -> int:
        try:
            leaf = _gstage(mem, hgatp, gpa,
                           ACCESS_STORE if write else ACCESS_LOAD,
                           mxr=False, hlvx=False, steps=steps, **g_cfg)
        except _WalkFault as exc:
            raise _ImplicitGuestFault(exc.reason, gpa, write, exc.level)
        return leaf.pa

    vs_leaf: Optional[_Leaf] = None
    if vs_scheme is None:
        gpa = eff
    else:
        if not vs_scheme.addr_valid(eff):
            tr.fault = Fault(PAGE_FAULT_CAUSE[access], eff, gva=True,
                             stage="VS", reason=REASON_NON_CANONICAL)
            return tr
        try:
            vs_leaf = _walk(vs_scheme, vs_fields.ppn << PAGE_SHIFT, eff,
                            access, read64=mem.read64, write64=mem.write64,
                            xlate_pte=implicit, user=priv == PRIV_U,
                            sum_=vs_sum, mxr=vs_mxr or mxr, hlvx=hlvx,
                            adue=vs_adue, pbmte=vs_pbmte, svnapot=svnapot,
                            stage="VS", steps=steps)
        except _WalkFault as exc:
            tr.fault = Fault(PAGE_FAULT_CAUSE[access], eff, gva=True,
                             stage="VS", reason=exc.reason, level=exc.level)
            return tr
        except _ImplicitGuestFault as exc:
            tr.fault = Fault(GUEST_PAGE_FAULT_CAUSE[access], eff,
                             htval=exc.gpa >> 2,
                             htinst=(HTINST_VS_PTE_WRITE if exc.write
                                     else HTINST_VS_PTE_READ),
                             gva=True, guest=True, stage="G",
                             reason=exc.reason, implicit=True,
                             level=exc.level)
            return tr
        gpa = vs_leaf.pa
        tr.level, tr.page_size, tr.pte = (vs_leaf.level, vs_leaf.page_size,
                                          vs_leaf.pte)
        tr.pte_addr, tr.napot = vs_leaf.pte_addr, vs_leaf.napot
    tr.gpa = gpa
    try:
        g_leaf = _gstage(mem, hgatp, gpa, access, mxr=mxr, hlvx=hlvx,
                         steps=steps, **g_cfg)
    except _WalkFault as exc:
        tr.fault = Fault(GUEST_PAGE_FAULT_CAUSE[access], eff, htval=gpa >> 2,
                         gva=True, guest=True, stage="G", reason=exc.reason,
                         level=exc.level)
        return tr
    tr.pa = g_leaf.pa
    tr.g_level, tr.g_page_size, tr.g_pte = (g_leaf.level, g_leaf.page_size,
                                            g_leaf.pte)
    tr.g_pte_addr, tr.g_napot = g_leaf.pte_addr, g_leaf.napot
    # Svpbmt: non-zero G-stage PBMT overrides PMA, then non-zero VS-stage
    # PBMT overrides the intermediate attribute.
    vs_pbmt = vs_leaf.pbmt if vs_leaf is not None else PBMT_PMA
    tr.pbmt = vs_pbmt if vs_pbmt else g_leaf.pbmt
    return tr


# ===========================================================================
# Self-test
# ===========================================================================

class _Suite:
    def __init__(self, verbose: bool = False) -> None:
        self.verbose = verbose
        self.total = 0
        self.failures: List[str] = []
        self.group = ""
        self.group_count = 0
        self.group_fail = 0

    def begin(self, name: str) -> None:
        self.group, self.group_count, self.group_fail = name, 0, 0

    def end(self) -> None:
        status = "PASS" if self.group_fail == 0 else "FAIL"
        print(f"{status} {self.group:<44} {self.group_count - self.group_fail:4d}"
              f"/{self.group_count} checks")

    def check(self, name: str, cond: bool, detail: str = "") -> bool:
        self.total += 1
        self.group_count += 1
        if not cond:
            self.group_fail += 1
            msg = f"{self.group}: {name}" + (f" -- {detail}" if detail else "")
            self.failures.append(msg)
            print(f"  FAIL {msg}")
        elif self.verbose:
            print(f"  ok   {self.group}: {name}")
        return bool(cond)

    def raises(self, name: str, exc_type, fn, *args, **kwargs) -> None:
        try:
            fn(*args, **kwargs)
        except exc_type:
            self.check(name, True)
            return
        except Exception as exc:  # pragma: no cover - diagnostic path
            self.check(name, False, f"raised {type(exc).__name__}: {exc}")
            return
        self.check(name, False, f"did not raise {exc_type.__name__}")

    def ok(self, name: str, tr: Translation, pa: Optional[int] = None,
           **attrs) -> None:
        if not self.check(f"{name} ok", tr.ok, str(tr)):
            return
        if pa is not None:
            self.check(f"{name} pa", tr.pa == pa, f"got {tr.pa:#x} want {pa:#x}")
        for key, want in attrs.items():
            got = getattr(tr, key)
            self.check(f"{name} {key}", got == want, f"got {got!r} want {want!r}")

    def fault(self, name: str, tr: Translation, cause: int,
              reason: Optional[str] = None, **attrs) -> None:
        if not self.check(f"{name} faults", not tr.ok, str(tr)):
            return
        f = tr.fault
        self.check(f"{name} cause", f.cause == cause,
                   f"got {f.cause} want {cause} ({f})")
        if reason is not None:
            self.check(f"{name} reason", f.reason == reason,
                       f"got {f.reason} want {reason}")
        for key, want in attrs.items():
            got = getattr(f, key)
            self.check(f"{name} {key}", got == want, f"got {got!r} want {want!r}")


L, S, F = ACCESS_LOAD, ACCESS_STORE, ACCESS_FETCH


def _new_space(scheme: PagingScheme, base: int = 0x8000_0000):
    mem = PhysMem()
    alloc = FrameAllocator(base)
    return mem, PageTableBuilder(mem, scheme, alloc)


def _test_encoders(t: _Suite) -> None:
    t.begin("PTE / satp / hgatp encoders")
    raw = make_pte(0xABCDE, "RWXUGAD", rsw=2, pbmt=PBMT_IO)
    p = decode_pte(raw)
    t.check("flags", p.flags == "VRWXUGAD", p.flags)
    t.check("ppn", p.ppn == 0xABCDE)
    t.check("rsw", p.rsw == 2)
    t.check("pbmt", p.pbmt == PBMT_IO)
    t.check("no N", not p.n)
    t.check("leaf", p.is_leaf)
    t.check("bit layout", raw == (0xFF | (2 << 8) | (0xABCDE << 10) | (2 << 61)),
            hex(raw))
    n = decode_pte(make_pte(0x12348, "RAD", napot=True, pbmt=PBMT_NC))
    t.check("N bit 63", n.raw >> 63 == 1 and n.n)
    t.check("PBMT NC bits 62:61", (n.raw >> 61) & 3 == 1)
    t.check("max PPN", decode_pte(make_pte(PPN_MASK)).ppn == PPN_MASK)
    t.check("reserved field", decode_pte(make_pte(1, "R", reserved=0x7F)).reserved
            == 0x7F)
    t.check("pointer not leaf", not decode_pte(make_pte(5)).is_leaf)
    t.raises("PPN overflow", ValueError, make_pte, 1 << 44)
    t.raises("bad flag", ValueError, make_pte, 1, "RZ")
    t.raises("PBMT range", ValueError, make_pte, 1, "R", pbmt=4)

    satp = encode_satp(SATP_MODE_SV48, 0xBEEF, 0x8_0000)
    t.check("satp value", satp == (9 << 60) | (0xBEEF << 44) | 0x8_0000, hex(satp))
    t.check("satp decode", decode_satp(satp) == Satp(9, 0xBEEF, 0x8_0000))
    t.check("satp sv39 mode", decode_satp(encode_satp(8, 1, 2)).mode == 8)
    t.raises("satp ASID range", ValueError, encode_satp, 9, 1 << 16, 0)
    t.raises("satp bad mode", ValueError, encode_satp, 5, 0, 0)
    hg = encode_hgatp(HGATP_MODE_SV48X4, 0x3FFF, 0x8_0004)
    t.check("hgatp value", hg == (9 << 60) | (0x3FFF << 44) | 0x8_0004, hex(hg))
    t.check("hgatp decode", decode_hgatp(hg) == Hgatp(9, 0x3FFF, 0x8_0004))
    t.raises("hgatp VMID range", ValueError, encode_hgatp, 9, 1 << 14, 0)
    t.raises("hgatp x4 alignment", ValueError, encode_hgatp, 9, 0, 0x8_0001)
    t.check("hgatp Bare any PPN", decode_hgatp(encode_hgatp(0, 0, 3)).ppn == 3)
    t.check("scheme lookup", scheme_for_satp(8) is SV39 and
            scheme_for_satp(9) is SV48 and scheme_for_hgatp(8) is SV39X4 and
            scheme_for_hgatp(9) is SV48X4 and scheme_for_satp(0) is None)
    t.check("x4 root 16 KiB", SV48X4.root_table_bytes == 16384 and
            SV39X4.root_table_bytes == 16384 and SV48.root_table_bytes == 4096)
    t.check("Sv48 leaf sizes", SV48.leaf_sizes() ==
            (PAGE_4K, PAGE_2M, PAGE_1G, PAGE_512G))
    t.check("Sv39 leaf sizes", SV39.leaf_sizes() == (PAGE_4K, PAGE_2M, PAGE_1G))
    t.check("cause codes", PAGE_FAULT_CAUSE == {F: 12, L: 13, S: 15} and
            GUEST_PAGE_FAULT_CAUSE == {F: 20, L: 21, S: 23})
    t.end()


def _test_sv39(t: _Suite) -> None:
    t.begin("Sv39 4K / 2M / 1G mappings")
    mem, pt = _new_space(SV39)
    satp = pt.satp(asid=5)
    va4k, pa4k = 0x0000_0012_3456_7000, 0x0000_00AB_CDEF_0000
    va2m, pa2m = 0x0000_0020_0020_0000, 0x0000_0001_4000_0000
    va1g, pa1g = 0x0000_0030_4000_0000, 0x0000_0002_0000_0000
    vahi, pahi = 0xFFFF_FFC0_0000_0000, 0x0000_0000_C000_0000
    pt.map(va4k, pa4k, PAGE_4K, "RWXAD")
    pt.map(va2m, pa2m, PAGE_2M, "RWAD")
    pt.map(va1g, pa1g, PAGE_1G, "RXAD")
    pt.map(vahi, pahi, PAGE_1G, "RWAD")
    t.check("satp fields", decode_satp(satp) == Satp(8, 5, pt.root_ppn))
    for acc in (L, S, F):
        t.ok(f"4K {acc}", translate_stage1(mem, satp, va4k + 0x123, acc),
             pa4k + 0x123, level=0, page_size=PAGE_4K, reads=3)
    t.ok("2M load", translate_stage1(mem, satp, va2m + 0x1_2345, L),
         pa2m + 0x1_2345, level=1, page_size=PAGE_2M, reads=2)
    t.ok("2M last byte", translate_stage1(mem, satp, va2m + PAGE_2M - 1, S),
         pa2m + PAGE_2M - 1)
    t.ok("1G fetch", translate_stage1(mem, satp, va1g + 0x3ABC_DEF0, F),
         pa1g + 0x3ABC_DEF0, level=2, page_size=PAGE_1G, reads=1)
    t.fault("1G store not writable", translate_stage1(mem, satp, va1g, S),
            15, REASON_PERMISSION)
    t.ok("high-half 1G", translate_stage1(mem, satp, vahi + 0x10, L), pahi + 0x10)
    t.fault("unmapped", translate_stage1(mem, satp, va4k + PAGE_4K, L), 13,
            REASON_INVALID, tval=va4k + PAGE_4K, guest=False, htval=0)
    t.fault("non-canonical bit38", translate_stage1(
        mem, satp, 0x0000_0040_0000_0000, L), 13, REASON_NON_CANONICAL,
        tval=0x0000_0040_0000_0000)
    t.fault("non-canonical store", translate_stage1(
        mem, satp, 0x8000_0000_0000_0000, S), 15, REASON_NON_CANONICAL)
    t.fault("non-canonical fetch", translate_stage1(
        mem, satp, 0x0000_0080_0000_0000, F), 12, REASON_NON_CANONICAL)
    t.raises("Sv39 has no 512G leaf", ValueError, pt.map, 0, 0, PAGE_512G)
    t.raises("misaligned map", ValueError, pt.map, va2m + PAGE_4K, pa2m, PAGE_2M)
    t.raises("overlap map", ValueError, pt.map, va2m, pa2m, PAGE_4K)
    t.raises("double map", ValueError, pt.map, va4k, pa4k, PAGE_4K)
    t.raises("non-canonical map", ValueError, pt.map, 1 << 38, 0, PAGE_4K)
    t.check("lookup", pt.lookup(va2m + 0x777) == pa2m + 0x777)
    bare = translate_stage1(mem, encode_satp(0, 0, 0), 0x1234_5678, L)
    t.ok("Bare identity", bare, 0x1234_5678, reads=0)
    t.end()


def _test_sv48(t: _Suite) -> None:
    t.begin("Sv48 4K / 2M / 1G / 512G mappings")
    mem, pt = _new_space(SV48)
    satp = pt.satp(asid=0x1234)
    maps = [
        (0x0000_7FFF_FFFF_F000, 0x0000_0003_DEAD_B000, PAGE_4K, 0, 0xABC),
        (0x0000_1234_5660_0000, 0x0000_0004_0020_0000, PAGE_2M, 1, 0x1_FEDC),
        (0x0000_0040_8000_0000, 0x0000_0010_4000_0000, PAGE_1G, 2, 0x2345_6789),
        (0x0000_0080_0000_0000, 0x0000_0100_0000_0000, PAGE_512G, 3,
         0x7F_1234_5678),
        (0xFFFF_8000_0000_5000, 0x0000_0000_9000_0000, PAGE_4K, 0, 0x8),
    ]
    for va, pa, size, _lvl, _off in maps:
        pt.map(va, pa, size, "RWXAD")
    for va, pa, size, lvl, off in maps:
        tag = f"{size >> 10}K@{va:#x}"
        for acc in (L, S, F):
            t.ok(f"{tag} {acc}", translate_stage1(mem, satp, va + off, acc),
                 pa + off, level=lvl, page_size=size, reads=4 - lvl)
    t.fault("non-canonical bit47", translate_stage1(
        mem, satp, 0x0000_8000_0000_0000, L), 13, REASON_NON_CANONICAL)
    t.fault("non-canonical high", translate_stage1(
        mem, satp, 0xFFFF_0000_0000_0000, F), 12, REASON_NON_CANONICAL)
    t.fault("unmapped", translate_stage1(mem, satp, 0x0000_0001_0000_0000, S),
            15, REASON_INVALID, level=2)
    t.fault("512G A clear (Svade)", (pt.modify_pte(
        maps[3][0], 3, clear_bits=PTE_A), translate_stage1(
        mem, satp, maps[3][0], L))[1], 13, REASON_AD, level=3)
    t.end()


def _test_napot(t: _Suite) -> None:
    t.begin("Svnapot 64 KiB")
    for scheme in (SV39, SV48):
        mem, pt = _new_space(scheme)
        satp = pt.satp()
        va, pa = 0x0000_0000_4001_0000, 0x0000_0005_0004_0000
        leaf = pt.map(va, pa, PAGE_64K, "RWAD")
        n = scheme.name
        t.check(f"{n} leaf addr", leaf == pt.pte_addr(va, 0))
        for i in range(16):
            raw = pt.read_pte(va + i * PAGE_4K, 0)
            p = decode_pte(raw)
            t.check(f"{n} pte{i} encoding",
                    p.n and p.ppn & 0xF == 0x8 and p.ppn >> 4 == pa >> 16, str(p))
            off = i * PAGE_4K + 0x10 + i
            t.ok(f"{n} slot{i}", translate_stage1(mem, satp, va + off, L),
                 pa + off, napot=True, page_size=PAGE_64K, level=0)
        t.fault(f"{n} beyond region", translate_stage1(
            mem, satp, va + PAGE_64K, L), 13, REASON_INVALID)
        t.fault(f"{n} svnapot disabled", translate_stage1(
            mem, satp, va, L, svnapot=False), 13, REASON_NAPOT_DISABLED)
        old = pt.read_pte(va, 0)
        for low in (0x0, 0x1, 0x4, 0xC, 0xF):
            pt.write_pte(va, 0, (old & ~(0xF << PTE_PPN_SHIFT)) |
                         (low << PTE_PPN_SHIFT))
            t.fault(f"{n} ppn[3:0]={low:#x}", translate_stage1(
                mem, satp, va, S), 15, REASON_NAPOT_RESERVED)
        pt.write_pte(va, 0, old)
        t.ok(f"{n} restored", translate_stage1(mem, satp, va + 5, S), pa + 5)
        # N=1 on a 2 MiB leaf is reserved.
        va2m, pa2m = 0x0000_0000_8000_0000, 0x0000_0000_4000_0000
        pt.map(va2m, pa2m, PAGE_2M, "RWAD")
        pt.modify_pte(va2m, 1, set_bits=PTE_N | (0x8 << PTE_PPN_SHIFT))
        t.fault(f"{n} N on 2M leaf", translate_stage1(mem, satp, va2m, L), 13)
        pt.write_pte(va2m, 1, make_pte(pa2m >> 12, "RWAD", napot=True))
        t.fault(f"{n} N on aligned 2M leaf", translate_stage1(
            mem, satp, va2m, L), 13, REASON_NAPOT_RESERVED, level=1)
        t.raises(f"{n} misaligned NAPOT map", ValueError, pt.map,
                 0x0000_0000_4003_1000, pa, PAGE_64K)
    t.end()


def _test_pbmt(t: _Suite) -> None:
    t.begin("Svpbmt PMA / NC / IO")
    mem, pt = _new_space(SV48)
    satp = pt.satp()
    base = 0x0000_0010_0000_0000
    pt.map(base + 0x0000, 0x1000_0000, PAGE_4K, "RWAD", pbmt=PBMT_PMA)
    pt.map(base + 0x1000, 0x1000_1000, PAGE_4K, "RWAD", pbmt=PBMT_NC)
    pt.map(base + 0x2000, 0x1000_2000, PAGE_4K, "RWAD", pbmt=PBMT_IO)
    pt.map(base + 0x20_0000, 0x2000_0000, PAGE_2M, "RWAD", pbmt=PBMT_IO)
    pt.map(base + 0x1_0000, 0x3000_0000, PAGE_64K, "RWAD", pbmt=PBMT_NC)
    for off, want in ((0, PBMT_PMA), (0x1000, PBMT_NC), (0x2000, PBMT_IO),
                      (0x20_0000, PBMT_IO), (0x1_8000, PBMT_NC)):
        t.ok(f"pbmt {PBMT_NAMES[want]} @+{off:#x}",
             translate_stage1(mem, satp, base + off, S), pbmt=want)
    t.fault("NC with PBMTE=0", translate_stage1(
        mem, satp, base + 0x1000, L, pbmte=False), 13, REASON_PBMT_DISABLED)
    t.ok("PMA with PBMTE=0", translate_stage1(mem, satp, base, L, pbmte=False))
    pt.modify_pte(base + 0x2000, 0, set_bits=PTE_PBMT_MASK)
    t.fault("PBMT=3 reserved", translate_stage1(mem, satp, base + 0x2000, F),
            12, REASON_PBMT_RESERVED)
    pt.modify_pte(base, 1, set_bits=PBMT_NC << PTE_PBMT_SHIFT)
    t.fault("PBMT on non-leaf", translate_stage1(mem, satp, base, L), 13,
            REASON_NONLEAF_RESERVED, level=1)
    t.end()


def _test_permissions(t: _Suite) -> None:
    t.begin("R/W/X, U, SUM, MXR")
    mem, pt = _new_space(SV48)
    satp = pt.satp()
    b = 0x0000_0000_1000_0000
    pages = {"r": "RAD", "rw": "RWAD", "x": "XAD", "rx": "RXAD",
             "urw": "RWUAD", "urx": "RXUAD", "ux": "XUAD"}
    va = {}
    for i, (name, flags) in enumerate(pages.items()):
        va[name] = b + i * PAGE_4K
        pt.map(va[name], 0x4000_0000 + i * PAGE_4K, PAGE_4K, flags)
    tr1 = lambda name, acc, **kw: translate_stage1(mem, satp, va[name], acc, **kw)
    t.ok("S load R", tr1("r", L))
    t.fault("S store R-only", tr1("r", S), 15, REASON_PERMISSION)
    t.fault("S fetch R-only", tr1("r", F), 12, REASON_PERMISSION)
    t.ok("S store RW", tr1("rw", S))
    t.fault("S fetch RW", tr1("rw", F), 12, REASON_PERMISSION)
    t.ok("S fetch X-only", tr1("x", F))
    t.fault("S load X-only", tr1("x", L), 13, REASON_PERMISSION)
    t.ok("S load X-only MXR", tr1("x", L, mxr=True))
    t.fault("S store X-only MXR", tr1("x", S, mxr=True), 15, REASON_PERMISSION)
    t.ok("S load RX", tr1("rx", L))
    # U bit.
    t.fault("S load U page", tr1("urw", L), 13, REASON_SUPERVISOR_U)
    t.fault("S store U page", tr1("urw", S), 15, REASON_SUPERVISOR_U)
    t.ok("S load U page SUM", tr1("urw", L, sum_=True))
    t.ok("S store U page SUM", tr1("urw", S, sum_=True))
    t.fault("S fetch U page SUM", tr1("urx", F, sum_=True), 12,
            REASON_SUPERVISOR_U)
    t.fault("S load U X-only SUM", tr1("ux", L, sum_=True), 13,
            REASON_PERMISSION)
    t.ok("S load U X-only SUM+MXR", tr1("ux", L, sum_=True, mxr=True))
    t.ok("U load U page", tr1("urw", L, priv=PRIV_U))
    t.ok("U fetch U page", tr1("urx", F, priv=PRIV_U))
    t.fault("U load S page", tr1("rw", L, priv=PRIV_U), 13, REASON_USER)
    t.fault("U fetch S page", tr1("rx", F, priv=PRIV_U), 12, REASON_USER)
    t.fault("U store S page SUM", tr1("rw", S, priv=PRIV_U, sum_=True), 15,
            REASON_USER)
    t.fault("U store U RX page", tr1("urx", S, priv=PRIV_U), 15,
            REASON_PERMISSION)
    t.fault("U load U X-only", tr1("ux", L, priv=PRIV_U), 13, REASON_PERMISSION)
    t.ok("U load U X-only MXR", tr1("ux", L, priv=PRIV_U, mxr=True))
    # Reserved R=0/W=1 encodings.
    for enc, name in ((PTE_W, "W"), (PTE_W | PTE_X, "WX")):
        pt.write_pte(va["rw"], 0, make_pte(0x4000_1, "AD") | enc)
        for acc in (L, S, F):
            t.fault(f"reserved {name} {acc}", tr1("rw", acc),
                    PAGE_FAULT_CAUSE[acc], REASON_RESERVED_WR)
    t.end()


def _test_ad(t: _Suite) -> None:
    t.begin("Svade faults / Svadu hardware A/D update")
    mem, pt = _new_space(SV48)
    satp = pt.satp()
    va_none, va_a, va_2m = 0x2000_0000, 0x2000_1000, 0x4000_0000
    pt.map(va_none, 0x5000_0000, PAGE_4K, "RW")
    pt.map(va_a, 0x5000_1000, PAGE_4K, "RWXA")
    pt.map(va_2m, 0x6000_0000, PAGE_2M, "RW")
    t.fault("Svade load A=0", translate_stage1(mem, satp, va_none, L), 13, REASON_AD)
    t.fault("Svade store A=0", translate_stage1(mem, satp, va_none, S), 15, REASON_AD)
    t.ok("Svade load A=1 D=0", translate_stage1(mem, satp, va_a, L))
    t.ok("Svade fetch A=1 D=0", translate_stage1(mem, satp, va_a, F))
    t.fault("Svade store D=0", translate_stage1(mem, satp, va_a, S), 15, REASON_AD)
    t.check("Svade no memory write", pt.read_pte(va_none, 0) & (PTE_A | PTE_D) == 0)
    tr = translate_stage1(mem, satp, va_none, L, adue=True)
    t.ok("Svadu load", tr, 0x5000_0000)
    p = decode_pte(pt.read_pte(va_none, 0))
    t.check("Svadu load sets A only", p.a and not p.d, str(p))
    t.check("Svadu load one write", len(tr.writes) == 1 and
            tr.writes[0].pte == p.raw and tr.writes[0].pte_addr == pt.pte_addr(
                va_none, 0))
    tr = translate_stage1(mem, satp, va_none, S, adue=True)
    t.ok("Svadu store", tr)
    p = decode_pte(pt.read_pte(va_none, 0))
    t.check("Svadu store sets D", p.a and p.d, str(p))
    tr = translate_stage1(mem, satp, va_none, S, adue=True)
    t.check("Svadu no rewrite", tr.ok and not tr.writes)
    tr = translate_stage1(mem, satp, va_2m + 0x1234, S, adue=True)
    t.ok("Svadu 2M store", tr, 0x6000_1234)
    p = decode_pte(pt.read_pte(va_2m, 1))
    t.check("Svadu 2M A+D", p.a and p.d and tr.writes[0].level == 1)
    pt.modify_pte(va_a, 0, clear_bits=PTE_W)
    tr = translate_stage1(mem, satp, va_a, S, adue=True)
    t.fault("Svadu store to RO: permission first", tr, 15, REASON_PERMISSION)
    t.check("no A/D update on fault",
            decode_pte(pt.read_pte(va_a, 0)).d is False and not tr.writes)
    t.end()


def _test_misaligned(t: _Suite) -> None:
    t.begin("misaligned superpage / reserved bits")
    mem, pt = _new_space(SV48)
    satp = pt.satp()
    va2m, va1g, va512 = 0x0000_0000_0020_0000, 0x0000_0000_4000_0000, \
        0x0000_0080_0000_0000
    va4k = 0x0000_0000_0000_3000
    pt.map(va2m, 0x8020_0000, PAGE_2M, "RWXAD")
    pt.map(va1g, 0x1_0000_0000, PAGE_1G, "RWXAD")
    pt.map(va512, 0x80_0000_0000, PAGE_512G, "RWXAD")
    pt.map(va4k, 0x7000_3000, PAGE_4K, "RWXAD")
    for va, lvl in ((va2m, 1), (va1g, 2), (va512, 3)):
        old = pt.read_pte(va, lvl)
        for bit in (0, VPN_BITS * lvl - 1, VPN_BITS * (lvl - 1)):
            pt.write_pte(va, lvl, old | (1 << (PTE_PPN_SHIFT + bit)))
            for acc in (L, S, F):
                t.fault(f"L{lvl} ppn bit{bit} {acc}", translate_stage1(
                    mem, satp, va, acc), PAGE_FAULT_CAUSE[acc],
                    REASON_MISALIGNED, level=lvl)
        # Setting the lowest bit of the next PPN field keeps alignment.
        pt.write_pte(va, lvl, old + (1 << (PTE_PPN_SHIFT + VPN_BITS * lvl)))
        t.ok(f"L{lvl} aligned PPN change", translate_stage1(mem, satp, va, L),
             (decode_pte(old).ppn << 12) + PagingScheme.level_size(lvl))
        pt.write_pte(va, lvl, old)
    # Reserved bits 60:54 at every level of the 4K path.
    for lvl in range(4):
        old = pt.read_pte(va4k, lvl)
        for bit in range(54, 61):
            pt.write_pte(va4k, lvl, old | (1 << bit))
            t.fault(f"L{lvl} bit{bit}", translate_stage1(mem, satp, va4k, L),
                    13, REASON_RESERVED_BITS, level=lvl)
        pt.write_pte(va4k, lvl, old)
    for lvl in (3, 2, 1):
        old = pt.read_pte(va4k, lvl)
        for bit, name in ((PTE_A, "A"), (PTE_D, "D"), (PTE_U, "U"),
                          (PTE_N, "N"), (PBMT_IO << PTE_PBMT_SHIFT, "PBMT")):
            pt.write_pte(va4k, lvl, old | bit)
            t.fault(f"non-leaf L{lvl} {name}", translate_stage1(
                mem, satp, va4k, S), 15, REASON_NONLEAF_RESERVED, level=lvl)
        pt.write_pte(va4k, lvl, old | PTE_G)
        t.ok(f"non-leaf L{lvl} G allowed", translate_stage1(mem, satp, va4k, S))
        pt.write_pte(va4k, lvl, old)
    old = pt.read_pte(va4k, 0)
    pt.write_pte(va4k, 0, make_pte(0x7000_3))
    t.fault("pointer at level 0", translate_stage1(mem, satp, va4k, F), 12,
            REASON_NO_LEAF, level=0)
    pt.write_pte(va4k, 0, old & ~PTE_V)
    t.fault("V=0 leaf", translate_stage1(mem, satp, va4k, L), 13, REASON_INVALID)
    pt.write_pte(va4k, 0, old | (3 << PTE_RSW_SHIFT) | PTE_G)
    t.ok("RSW and G ignored", translate_stage1(mem, satp, va4k + 9, L),
         0x7000_3009)
    t.end()


def _test_pointer_masking(t: _Suite) -> None:
    t.begin("Ssnpm pointer masking")
    mem, pt = _new_space(SV48)
    satp = pt.satp()
    va, pa = 0x0000_0000_1000_0000, 0x0000_0000_3000_0000
    vahi, pahi = 0xFFFF_8000_0000_5000, 0x0000_0000_3000_5000
    pt.map(va, pa, PAGE_4K, "RWXAD")
    pt.map(vahi, pahi, PAGE_4K, "RWXAD")
    tagged16 = va | (0xAB_CD << 48)
    tagged7 = va | (0x5A << 57)
    t.fault("tag without PM", translate_stage1(mem, satp, tagged16, L), 13,
            REASON_NON_CANONICAL, tval=tagged16)
    t.ok("PMLEN=16 load", translate_stage1(mem, satp, tagged16 + 4, L,
                                           pm_len=16), pa + 4, eff_va=va + 4)
    t.ok("PMLEN=16 store", translate_stage1(mem, satp, tagged16, S, pm_len=16), pa)
    t.ok("PMLEN=7 load", translate_stage1(mem, satp, tagged7, L, pm_len=7), pa)
    t.fault("PMLEN=7 with tag in 56:48", translate_stage1(
        mem, satp, tagged16, L, pm_len=7), 13, REASON_NON_CANONICAL,
        tval=apply_pointer_mask(tagged16, 7, sign_extend=True))
    t.fault("fetch not masked", translate_stage1(mem, satp, tagged16, F,
                                                 pm_len=16), 12,
            REASON_NON_CANONICAL, tval=tagged16)
    tagged_hi = (vahi & ((1 << 48) - 1)) | (0x12 << 56)
    t.ok("PMLEN=16 high half sign-extend", translate_stage1(
        mem, satp, tagged_hi, L, pm_len=16), pahi, eff_va=vahi)
    t.ok("Bare zero-extends", translate_stage1(
        mem, encode_satp(0, 0, 0), 0xAB00_0000_8000_0000, L, pm_len=16),
        0x8000_0000)
    t.raises("bad PMLEN", ValueError, apply_pointer_mask, 0, 8, sign_extend=True)
    t.end()


def _test_gstage(t: _Suite) -> None:
    t.begin("Sv48x4 / Sv39x4 G-stage")
    mem = PhysMem()
    alloc = FrameAllocator(0x8000_1000)  # forces 16 KiB root realignment
    g = PageTableBuilder(mem, SV48X4, alloc)
    t.check("root 16 KiB aligned", g.root % 16384 == 0 and g.root == 0x8000_4000,
            hex(g.root))
    hgatp = g.hgatp(vmid=7)
    t.check("hgatp fields", decode_hgatp(hgatp) == Hgatp(9, 7, g.root_ppn))
    gpa_hi, spa_hi = 0x0003_0000_0000_1000, 0x0000_0000_C000_1000
    gpa_ro, spa_ro = 0x0000_0000_4000_0000, 0x0000_0002_0000_0000
    gpa_k, spa_k = 0x0000_0000_0010_0000, 0x0000_0000_D000_0000
    gpa_s, spa_s = 0x0000_0000_0010_1000, 0x0000_0000_D000_1000
    gpa_x, spa_x = 0x0000_0000_0010_2000, 0x0000_0000_D000_2000
    gpa_512, spa_512 = 0x0002_0000_0000_0000, 0x0000_0080_0000_0000
    g.map(gpa_hi, spa_hi, PAGE_4K, "RWXUAD")
    g.map(gpa_ro, spa_ro, PAGE_1G, "RUAD")
    g.map(gpa_k, spa_k, PAGE_4K, "RWXUAD")
    g.map(gpa_s, spa_s, PAGE_4K, "RWXAD")      # U=0
    g.map(gpa_x, spa_x, PAGE_4K, "XUAD")
    g.map(gpa_512, spa_512, PAGE_512G, "RWUAD")
    tr = translate_gstage(mem, hgatp, gpa_hi + 0x44, L)
    t.ok("GPA bits 49:48", tr, spa_hi + 0x44, g_level=0, reads=4)
    t.check("root index 1536", tr.steps[0].pte_addr == g.root + 1536 * 8,
            hex(tr.steps[0].pte_addr))
    t.ok("1G G leaf", translate_gstage(mem, hgatp, gpa_ro + 0x123_4567, L),
         spa_ro + 0x123_4567, g_page_size=PAGE_1G)
    t.ok("512G G leaf", translate_gstage(mem, hgatp, gpa_512 + 0x12_3456_7890,
                                         S), spa_512 + 0x12_3456_7890)
    t.fault("store to RO", translate_gstage(mem, hgatp, gpa_ro + 0x18, S), 23,
            REASON_PERMISSION, htval=(gpa_ro + 0x18) >> 2, guest=True)
    t.fault("fetch no X", translate_gstage(mem, hgatp, gpa_ro, F), 20,
            REASON_PERMISSION)
    t.fault("U=0 G leaf", translate_gstage(mem, hgatp, gpa_s, L), 21,
            REASON_GSTAGE_U)
    t.fault("X-only load", translate_gstage(mem, hgatp, gpa_x, L), 21,
            REASON_PERMISSION)
    t.ok("X-only load MXR", translate_gstage(mem, hgatp, gpa_x, L, mxr=True))
    t.ok("X-only HLVX", translate_gstage(mem, hgatp, gpa_x, L, hlvx=True))
    t.fault("R-only HLVX", translate_gstage(mem, hgatp, gpa_ro, L, hlvx=True),
            21, REASON_PERMISSION)
    big = 1 << 50
    t.fault("GPA >= 2^50", translate_gstage(mem, hgatp, big | 0x1234, L), 21,
            REASON_GPA_WIDTH, htval=(big | 0x1234) >> 2, tval=big | 0x1234)
    t.fault("GPA bit 63", translate_gstage(mem, hgatp, 1 << 63, S, gva=0x55),
            23, REASON_GPA_WIDTH, tval=0x55, gva=True)
    t.ok("hgatp PPN[1:0] ignored", translate_gstage(
        mem, hgatp | 0x3, gpa_hi, L), spa_hi)
    t.fault("unmapped GPA", translate_gstage(mem, hgatp, 0x0001_0000_0000_0000,
                                             L), 21, REASON_INVALID, level=3)
    t.ok("hgatp Bare", translate_gstage(mem, 0, 1 << 55, S), 1 << 55)
    g.modify_pte(gpa_k, 0, clear_bits=PTE_D)
    t.fault("G Svade D=0", translate_gstage(mem, hgatp, gpa_k, S), 23, REASON_AD)
    t.ok("G Svadu D update", translate_gstage(mem, hgatp, gpa_k, S, adue=True))
    t.check("G D set", decode_pte(g.read_pte(gpa_k, 0)).d)
    t.raises("satp() on G-stage", ValueError, g.satp)
    # Sv39x4.
    mem2 = PhysMem()
    g2 = PageTableBuilder(mem2, SV39X4, FrameAllocator(0x8000_0000))
    gpa41 = 0x0000_01C0_0000_2000  # bits 40:39 set -> root index > 511
    g2.map(gpa41, 0x9000_2000, PAGE_4K, "RWUAD")
    tr = translate_gstage(mem2, g2.hgatp(), gpa41 + 1, L)
    t.ok("Sv39x4 GPA bit 40", tr, 0x9000_2001, reads=3)
    t.check("Sv39x4 root index", tr.steps[0].pte_addr ==
            g2.root + (gpa41 >> 30) * 8)
    t.fault("Sv39x4 GPA >= 2^41", translate_gstage(mem2, g2.hgatp(), 1 << 41, L),
            21, REASON_GPA_WIDTH)
    t.end()


class _TwoStage:
    """Two-stage fixture: guest RAM holding VS tables, plus test mappings."""

    GUEST_RAM_GPA = 0x8000_0000
    GUEST_RAM_SPA = 0x2_0000_0000
    GUEST_RAM_PAGES = 64
    GVA = 0x0000_0012_0000_2000
    GPA = 0x0000_0001_2345_6000
    SPA = 0x0000_0007_6543_2000

    def __init__(self, vs_scheme: PagingScheme, g_scheme: PagingScheme) -> None:
        self.mem = PhysMem()
        self.host_alloc = FrameAllocator(0x8000_0000)
        self.g = PageTableBuilder(self.mem, g_scheme, self.host_alloc)
        self.g.map_range(self.GUEST_RAM_GPA, self.GUEST_RAM_SPA,
                         self.GUEST_RAM_PAGES * PAGE_4K, PAGE_4K, "RWUAD")
        self.guest_alloc = FrameAllocator(
            self.GUEST_RAM_GPA,
            self.GUEST_RAM_GPA + self.GUEST_RAM_PAGES * PAGE_4K)
        self.vs = PageTableBuilder(GuestPhysView(self.mem, self.g), vs_scheme,
                                   self.guest_alloc)
        self.vs.map(self.GVA, self.GPA, PAGE_4K, "RWXAD")
        self.g.map(self.GPA, self.SPA, PAGE_4K, "RWXUAD")
        self.vsatp = self.vs.satp(asid=3)
        self.hgatp = self.g.hgatp(vmid=9)

    def gpa_to_spa(self, gpa: int) -> int:
        return self.g.lookup(gpa)

    def xlate(self, gva: int, access: str, **kw) -> Translation:
        return translate_two_stage(self.mem, self.vsatp, self.hgatp, gva,
                                   access, **kw)


def _test_two_stage(t: _Suite) -> None:
    t.begin("two-stage Sv48 + Sv48x4 translation")
    for vs_s, g_s in ((SV48, SV48X4), (SV39, SV39X4), (SV39, SV48X4),
                      (SV48, SV39X4)):
        fx = _TwoStage(vs_s, g_s)
        n = f"{vs_s.name}+{g_s.name}"
        want_reads = vs_s.levels * (g_s.levels + 1) + g_s.levels
        for acc in (L, S, F):
            tr = fx.xlate(fx.GVA + 0x2A8, acc)
            t.ok(f"{n} {acc}", tr, fx.SPA + 0x2A8, gpa=fx.GPA + 0x2A8,
                 reads=want_reads, level=0, g_level=0)
        tr = fx.xlate(fx.GVA, L)
        stages = "".join(s.stage[0] for s in tr.steps)
        want = ("G" * g_s.levels + "V") * vs_s.levels + "G" * g_s.levels
        t.check(f"{n} access order", stages == want, stages)
        idx = vs_s.vpn(fx.GVA, vs_s.levels - 1)
        root_step = tr.steps[g_s.levels]
        t.check(f"{n} VS root PTE GPA", root_step.pte_addr ==
                fx.vs.root + idx * 8)
        t.check(f"{n} VS root PTE SPA", root_step.pte_pa ==
                fx.GUEST_RAM_SPA + (fx.vs.root - fx.GUEST_RAM_GPA) + idx * 8)
    fx = _TwoStage(SV48, SV48X4)
    m, vs, g = fx.mem, fx.vs, fx.g
    # VS 1 GiB leaf over G-stage 2 MiB leaf.
    gva1g, gpa1g, spa2m = 0x0000_0001_0000_0000, 0x4000_0000, 0x9_0000_0000
    vs.map(gva1g, gpa1g, PAGE_1G, "RWAD")
    g.map(gpa1g, spa2m, PAGE_2M, "RWUAD")
    tr = fx.xlate(gva1g + 0x12_3456, L)
    t.ok("VS 1G over G 2M", tr, spa2m + 0x12_3456, page_size=PAGE_1G,
         g_page_size=PAGE_2M, effective_page_size=PAGE_2M)
    t.fault("VS 1G, G hole", fx.xlate(gva1g + 0x30_0008, L), 21, REASON_INVALID,
            htval=(gpa1g + 0x30_0008) >> 2, tval=gva1g + 0x30_0008,
            implicit=False, gva=True, htinst=0)
    # VS leaf into the Sv48x4-only GPA range (bits 49:48).
    gva_hi, gpa_hi, spa_hi = 0x0000_0013_0000_0000, 0x0003_0000_0000_5000, \
        0xA_0000_5000
    vs.map(gva_hi, gpa_hi, PAGE_4K, "RWAD")
    g.map(gpa_hi, spa_hi, PAGE_4K, "RWUAD")
    t.ok("GPA above 2^48", fx.xlate(gva_hi + 0x10, S), spa_hi + 0x10,
         gpa=gpa_hi + 0x10)
    # VS 64K NAPOT over G 64K NAPOT.
    gva_n, gpa_n, spa_n = 0x0000_0014_0000_0000, 0x5_0000_0000, 0xB_0000_0000
    vs.map(gva_n, gpa_n, PAGE_64K, "RWAD")
    g.map(gpa_n, spa_n, PAGE_64K, "RWUAD")
    t.ok("NAPOT both stages", fx.xlate(gva_n + 0xF123, L), spa_n + 0xF123,
         napot=True, g_napot=True)
    # VS 512G leaf.
    gva512 = 0x0000_0100_0000_0000
    vs.map(gva512, 0x0000_0000_0000_0000, PAGE_512G, "RWAD")
    g.map(0x0000_0000_0060_0000, 0x0000_0003_0060_0000, PAGE_2M, "RWUAD")
    t.ok("VS 512G leaf", fx.xlate(gva512 + 0x60_0040, L), 0x3_0060_0040,
         level=3, gpa=0x60_0040)
    # PBMT composition.
    combos = ((PBMT_PMA, PBMT_PMA, PBMT_PMA), (PBMT_NC, PBMT_IO, PBMT_NC),
              (PBMT_PMA, PBMT_IO, PBMT_IO), (PBMT_IO, PBMT_NC, PBMT_IO),
              (PBMT_NC, PBMT_PMA, PBMT_NC))
    for i, (vp, gp, want) in enumerate(combos):
        gv, gp_a = 0x0000_0015_0000_0000 + i * PAGE_4K, 0x6_0000_0000 + i * PAGE_4K
        vs.map(gv, gp_a, PAGE_4K, "RWAD", pbmt=vp)
        g.map(gp_a, 0xC_0000_0000 + i * PAGE_4K, PAGE_4K, "RWUAD", pbmt=gp)
        t.ok(f"PBMT VS={PBMT_NAMES[vp]} G={PBMT_NAMES[gp]}", fx.xlate(gv, L),
             pbmt=want)
    gv_nc = 0x0000_0015_0000_1000
    t.fault("VS PBMT with henvcfg.PBMTE=0", fx.xlate(gv_nc, L, vs_pbmte=False),
            13, REASON_PBMT_DISABLED, guest=False)
    t.fault("G PBMT with menvcfg.PBMTE=0", fx.xlate(gv_nc, L, g_pbmte=False),
            21, REASON_PBMT_DISABLED, guest=True)
    # Bare combinations.
    t.ok("vsatp Bare", translate_two_stage(m, 0, fx.hgatp, fx.GPA + 8, L),
         fx.SPA + 8, gpa=fx.GPA + 8, reads=4)
    t.fault("vsatp Bare GPA >= 2^50", translate_two_stage(
        m, 0, fx.hgatp, 1 << 50, S), 23, REASON_GPA_WIDTH,
        htval=(1 << 50) >> 2, tval=1 << 50)
    # hgatp Bare: VS tables are read at GPA == SPA, so use an identity space.
    mem_b, vs_b = _new_space(SV48)
    vs_b.map(fx.GVA, fx.GPA, PAGE_4K, "RWAD")
    tr = translate_two_stage(mem_b, vs_b.satp(), 0, fx.GVA + 8, L)
    t.ok("hgatp Bare", tr, fx.GPA + 8, gpa=fx.GPA + 8, reads=4, g_level=None)
    t.ok("both Bare", translate_two_stage(m, 0, 0, 0x1234, F), 0x1234)
    t.end()


def _test_two_stage_faults(t: _Suite) -> None:
    t.begin("two-stage faults, htval, htinst")
    fx = _TwoStage(SV48, SV48X4)
    m, vs, g = fx.mem, fx.vs, fx.g
    gva = fx.GVA + 0x10
    # VS-stage page faults are not guest-page faults.
    for acc in (L, S, F):
        t.fault(f"VS invalid {acc}", fx.xlate(gva + PAGE_4K, acc),
                PAGE_FAULT_CAUSE[acc], REASON_INVALID, guest=False, htval=0,
                gva=True, stage="VS", tval=gva + PAGE_4K)
    t.fault("VS non-canonical", fx.xlate(0x0000_8000_0000_0000, L), 13,
            REASON_NON_CANONICAL, guest=False)
    # Final G-stage faults.
    g.modify_pte(fx.GPA, 0, clear_bits=PTE_W | PTE_X)
    t.fault("G store RO", fx.xlate(gva, S), 23, REASON_PERMISSION,
            htval=(fx.GPA + 0x10) >> 2, tval=gva, implicit=False, guest=True)
    t.fault("G fetch no X", fx.xlate(gva, F), 20, REASON_PERMISSION)
    t.ok("G load RO", fx.xlate(gva, L), fx.SPA + 0x10)
    g.modify_pte(fx.GPA, 0, set_bits=PTE_W | PTE_X, clear_bits=PTE_U)
    t.fault("G U=0", fx.xlate(gva, L), 21, REASON_GSTAGE_U)
    g.modify_pte(fx.GPA, 0, set_bits=PTE_U)
    t.ok("G restored", fx.xlate(gva, S))
    # Implicit G-stage fault on the VS root table page.
    root_gpa = vs.root
    root_pte_gpa = root_gpa + SV48.vpn(gva, 3) * 8
    old = g.write_pte(root_gpa, 0, 0)
    for acc in (L, S, F):
        t.fault(f"implicit root {acc}", fx.xlate(gva, acc),
                GUEST_PAGE_FAULT_CAUSE[acc], REASON_INVALID, implicit=True,
                htval=root_pte_gpa >> 2, htinst=HTINST_VS_PTE_READ, tval=gva,
                gva=True)
    g.write_pte(root_gpa, 0, old)
    # Implicit read needs G-stage R (MXR does not apply to implicit reads).
    g.modify_pte(root_gpa, 0, clear_bits=PTE_R | PTE_W)
    g.modify_pte(root_gpa, 0, set_bits=PTE_X)
    t.fault("implicit read X-only, MXR", fx.xlate(gva, L, mxr=True), 21,
            REASON_PERMISSION, implicit=True, htinst=HTINST_VS_PTE_READ)
    g.write_pte(root_gpa, 0, old)
    # Implicit G-stage A bit (Svade vs Svadu at G-stage).
    g.modify_pte(root_gpa, 0, clear_bits=PTE_A)
    t.fault("implicit G A=0 Svade", fx.xlate(gva, F), 20, REASON_AD,
            implicit=True, htval=root_pte_gpa >> 2)
    tr = fx.xlate(gva, F, g_adue=True)
    t.ok("implicit G A=0 Svadu", tr, fx.SPA + 0x10)
    t.check("G A set by implicit read", decode_pte(g.read_pte(root_gpa, 0)).a)
    t.check("implicit read leaves G D", not decode_pte(g.read_pte(root_gpa, 0)).d
            or decode_pte(old).d)
    g.write_pte(root_gpa, 0, old)
    # VS A/D update through G-stage (implicit store).
    leaf_pte_gpa = vs.pte_addr(fx.GVA, 0)
    leaf_page = leaf_pte_gpa & ~(PAGE_4K - 1)
    vs.modify_pte(fx.GVA, 0, clear_bits=PTE_A | PTE_D)
    t.fault("VS Svade A=0", fx.xlate(gva, L), 13, REASON_AD, guest=False)
    t.fault("VS Svade store", fx.xlate(gva, S), 15, REASON_AD)
    gold = g.modify_pte(leaf_page, 0, clear_bits=PTE_W)
    for acc in (L, S, F):
        t.fault(f"VS A/D update to G RO {acc}", fx.xlate(gva, acc, vs_adue=True),
                GUEST_PAGE_FAULT_CAUSE[acc], REASON_PERMISSION, implicit=True,
                htinst=HTINST_VS_PTE_WRITE, htval=leaf_pte_gpa >> 2, tval=gva)
    t.check("VS PTE unchanged after fault",
            decode_pte(vs.read_pte(fx.GVA, 0)).a is False)
    g.write_pte(leaf_page, 0, gold & ~PTE_D)
    t.fault("VS A update, G D=0 Svade", fx.xlate(gva, L, vs_adue=True), 21,
            REASON_AD, implicit=True, htinst=HTINST_VS_PTE_WRITE)
    tr = fx.xlate(gva, S, vs_adue=True, g_adue=True)
    t.ok("VS+G Svadu store", tr, fx.SPA + 0x10)
    t.check("VS A/D set", decode_pte(vs.read_pte(fx.GVA, 0)).raw & (PTE_A | PTE_D)
            == PTE_A | PTE_D)
    t.check("G D set by implicit store", decode_pte(g.read_pte(leaf_page, 0)).d)
    t.check("one VS PTE write", sum(1 for s in tr.writes if s.stage == "VS") == 1
            and sum(1 for s in tr.writes if s.stage == "G") == 1)
    g.write_pte(leaf_page, 0, gold)
    # VS PTE pointing beyond the Sv48x4 GPA range -> implicit gpa_width.
    l2_old = vs.read_pte(fx.GVA, 2)
    bad_table = 1 << 50
    vs.write_pte(fx.GVA, 2, make_pte(bad_table >> 12))
    t.fault("VS table GPA >= 2^50", fx.xlate(gva, L), 21, REASON_GPA_WIDTH,
            implicit=True, htval=(bad_table + SV48.vpn(gva, 1) * 8) >> 2)
    vs.write_pte(fx.GVA, 2, l2_old)
    t.ok("restored", fx.xlate(gva, L), fx.SPA + 0x10)
    # Privilege, SUM, MXR, HLVX at both stages.
    base = 0x0000_0016_0000_0000
    cases = {"vu": ("RWXUAD", "RWXUAD"), "vs_x": ("XAD", "RWXUAD"),
             "g_x": ("RAD", "XUAD"), "both_x": ("XAD", "XUAD"),
             "vs_r": ("RAD", "RXUAD")}
    gv = {}
    for i, (name, (vf, gf)) in enumerate(cases.items()):
        gv[name] = base + i * PAGE_4K
        gpa = 0x7_0000_0000 + i * PAGE_4K
        vs.map(gv[name], gpa, PAGE_4K, vf)
        g.map(gpa, 0xD_0000_0000 + i * PAGE_4K, PAGE_4K, gf)
    t.ok("VU on U page", fx.xlate(gv["vu"], L, priv=PRIV_U))
    t.fault("VU on S page", fx.xlate(fx.GVA, L, priv=PRIV_U), 13, REASON_USER)
    t.fault("VS on U page", fx.xlate(gv["vu"], S), 15, REASON_SUPERVISOR_U)
    t.ok("VS on U page vsstatus.SUM", fx.xlate(gv["vu"], S, vs_sum=True))
    t.fault("VS fetch U page SUM", fx.xlate(gv["vu"], F, vs_sum=True), 12,
            REASON_SUPERVISOR_U)
    t.fault("VS X-only load", fx.xlate(gv["vs_x"], L), 13, REASON_PERMISSION)
    t.ok("VS X-only vsstatus.MXR", fx.xlate(gv["vs_x"], L, vs_mxr=True))
    t.fault("G X-only, vsstatus.MXR", fx.xlate(gv["g_x"], L, vs_mxr=True), 21,
            REASON_PERMISSION)
    t.ok("G X-only, sstatus.MXR", fx.xlate(gv["g_x"], L, mxr=True))
    t.ok("both X-only, sstatus.MXR", fx.xlate(gv["both_x"], L, mxr=True))
    t.ok("HLVX both X-only", fx.xlate(gv["both_x"], L, hlvx=True))
    t.fault("HLVX VS R-only", fx.xlate(gv["vs_r"], L, hlvx=True), 13,
            REASON_PERMISSION)
    t.ok("HLVX VS X-only, G RWX", fx.xlate(gv["vs_x"], L, hlvx=True))
    # HLVX: VS-stage X, G-stage R-only -> guest-page fault.
    gv_h, gp_h = base + 0x10_0000, 0x7_0010_0000
    vs.map(gv_h, gp_h, PAGE_4K, "XAD")
    g.map(gp_h, 0xD_0010_0000, PAGE_4K, "RUAD")
    t.fault("HLVX G R-only (guest)", fx.xlate(gv_h, L, hlvx=True), 21,
            REASON_PERMISSION, guest=True, htval=gp_h >> 2)
    # Pointer masking on the guest virtual address.
    tagged = fx.GVA | (0x7F << 57)
    t.fault("GVA tag no PM", fx.xlate(tagged, L), 13, REASON_NON_CANONICAL,
            tval=tagged)
    t.ok("GVA tag PMLEN=7", fx.xlate(tagged, L, pm_len=7), fx.SPA,
         gpa=fx.GPA)
    t.fault("GVA tag PMLEN=7 fetch", fx.xlate(tagged, F, pm_len=7), 12,
            REASON_NON_CANONICAL)
    t.end()


def _mutations_for(raw: int, leaf: bool) -> List[Tuple[str, int, str]]:
    """Deterministic negative mutations (name, new_raw, expected reason)."""
    muts = [("clear V", raw & ~PTE_V, REASON_INVALID),
            ("PBMT=3", raw | PTE_PBMT_MASK, REASON_PBMT_RESERVED)]
    for bit in range(PTE_RESERVED_SHIFT, PTE_RESERVED_SHIFT + PTE_RESERVED_BITS):
        muts.append((f"bit{bit}", raw | (1 << bit), REASON_RESERVED_BITS))
    if leaf:
        muts.append(("R=0 W=1", (raw & ~PTE_R) | PTE_W, REASON_RESERVED_WR))
        muts.append(("N with ppn[3:0]=0", (raw | PTE_N) &
                     ~(0xF << PTE_PPN_SHIFT), REASON_NAPOT_RESERVED))
    else:
        muts.append(("W on pointer", raw | PTE_W, REASON_RESERVED_WR))
        for bit, name in ((PTE_A, "A"), (PTE_D, "D"), (PTE_U, "U"),
                          (PTE_N, "N"), (1 << PTE_PBMT_SHIFT, "PBMT=NC")):
            muts.append((f"{name} on pointer", raw | bit,
                         REASON_NONLEAF_RESERVED))
    return muts


def _test_mutations(t: _Suite) -> None:
    t.begin("negative mutations (single and two-stage)")
    # Single-stage Sv48 4K path.
    mem, pt = _new_space(SV48)
    satp = pt.satp()
    va, pa = 0x0000_1234_5678_9000, 0x0000_00AB_CDEF_1000
    pt.map(va, pa, PAGE_4K, "RWXAD")
    for lvl in range(4):
        old = pt.read_pte(va, lvl)
        for name, new, reason in _mutations_for(old, lvl == 0):
            pt.write_pte(va, lvl, new)
            for acc in (L, S, F):
                t.fault(f"S L{lvl} {name} {acc}", translate_stage1(
                    mem, satp, va, acc), PAGE_FAULT_CAUSE[acc], reason,
                    level=lvl)
            pt.write_pte(va, lvl, old)
        t.ok(f"S L{lvl} restored", translate_stage1(mem, satp, va, S), pa)
    # Seeded random single-bit flips in the reserved field of any level.
    rng = random.Random(0x5EED_5A48)
    for i in range(64):
        lvl = rng.randrange(4)
        bit = rng.randrange(PTE_RESERVED_SHIFT,
                            PTE_RESERVED_SHIFT + PTE_RESERVED_BITS)
        old = pt.modify_pte(va, lvl, set_bits=1 << bit)
        acc = rng.choice(ACCESS_TYPES)
        t.fault(f"rand{i} L{lvl} bit{bit} {acc}", translate_stage1(
            mem, satp, va, acc), PAGE_FAULT_CAUSE[acc], REASON_RESERVED_BITS)
        pt.write_pte(va, lvl, old)
    t.ok("random restored", translate_stage1(mem, satp, va + 0xFFF, L), pa + 0xFFF)
    # Two-stage: VS PTEs -> page faults; G PTEs on VS table pages -> implicit
    # guest-page faults; G PTEs of the final GPA -> explicit guest-page faults.
    fx = _TwoStage(SV48, SV48X4)
    gva = fx.GVA + 0x40
    for lvl in range(4):
        old = fx.vs.read_pte(fx.GVA, lvl)
        for name, new, reason in _mutations_for(old, lvl == 0):
            fx.vs.write_pte(fx.GVA, lvl, new)
            for acc in (L, S, F):
                t.fault(f"VS L{lvl} {name} {acc}", fx.xlate(gva, acc),
                        PAGE_FAULT_CAUSE[acc], reason, guest=False, htval=0,
                        gva=True)
            fx.vs.write_pte(fx.GVA, lvl, old)
    vs_level_tables = []
    table = fx.vs.root
    for lvl in range(3, -1, -1):
        vs_level_tables.append((lvl, table + SV48.vpn(gva, lvl) * 8))
        table = decode_pte(fx.vs.read_pte(fx.GVA, lvl)).ppn << 12
    # G-stage PTEs above the leaf are shared by all guest-RAM pages, so a
    # mutation there faults on the first VS PTE (walk order) whose G-stage
    # path contains the mutated entry.
    vs_g_paths = [(pte_gpa, {fx.g.pte_addr(pte_gpa, l) for l in range(4)})
                  for _, pte_gpa in vs_level_tables]

    def first_implicit(g_pte_addr: int) -> Optional[int]:
        for pte_gpa, path in vs_g_paths:
            if g_pte_addr in path:
                return pte_gpa
        return None

    for vs_lvl, pte_gpa in vs_level_tables:
        page = pte_gpa & ~(PAGE_4K - 1)
        for glvl in range(4):
            want_gpa = first_implicit(fx.g.pte_addr(page, glvl))
            old = fx.g.read_pte(page, glvl)
            for name, new, reason in _mutations_for(old, glvl == 0):
                fx.g.write_pte(page, glvl, new)
                for acc in (L, S, F):
                    t.fault(f"G(VS L{vs_lvl} table) L{glvl} {name} {acc}",
                            fx.xlate(gva, acc), GUEST_PAGE_FAULT_CAUSE[acc],
                            reason, implicit=True, htval=want_gpa >> 2,
                            htinst=HTINST_VS_PTE_READ)
                fx.g.write_pte(page, glvl, old)
    for glvl in range(4):
        shared = first_implicit(fx.g.pte_addr(fx.GPA, glvl))
        if shared is None:
            want = dict(implicit=False, htval=(fx.GPA + 0x40) >> 2, htinst=0)
        else:
            want = dict(implicit=True, htval=shared >> 2,
                        htinst=HTINST_VS_PTE_READ)
        old = fx.g.read_pte(fx.GPA, glvl)
        for name, new, reason in _mutations_for(old, glvl == 0):
            fx.g.write_pte(fx.GPA, glvl, new)
            for acc in (L, S, F):
                t.fault(f"G(final) L{glvl} {name} {acc}", fx.xlate(gva, acc),
                        GUEST_PAGE_FAULT_CAUSE[acc], reason, **want)
            fx.g.write_pte(fx.GPA, glvl, old)
    t.check("G(final) covers unshared levels",
            first_implicit(fx.g.pte_addr(fx.GPA, 0)) is None)
    t.ok("two-stage restored", fx.xlate(gva, S), fx.SPA + 0x40)
    t.end()


def _test_determinism(t: _Suite) -> None:
    t.begin("determinism")
    a = _TwoStage(SV48, SV48X4)
    b = _TwoStage(SV48, SV48X4)
    t.check("identical memory image", a.mem.digest() == b.mem.digest())
    t.check("identical allocations", a.host_alloc.allocations ==
            b.host_alloc.allocations and a.guest_alloc.allocations ==
            b.guest_alloc.allocations)
    ta = a.xlate(a.GVA + 0x10, S, vs_adue=True, g_adue=True)
    tb = b.xlate(b.GVA + 0x10, S, vs_adue=True, g_adue=True)
    t.check("identical walk trace", ta.steps == tb.steps and ta.pa == tb.pa)
    t.check("identical post-walk image", a.mem.digest() == b.mem.digest())
    t.end()


def main(argv: List[str]) -> int:
    t = _Suite(verbose="-v" in argv or "--verbose" in argv)
    for test in (_test_encoders, _test_sv39, _test_sv48, _test_napot,
                 _test_pbmt, _test_permissions, _test_ad, _test_misaligned,
                 _test_pointer_masking, _test_gstage, _test_two_stage,
                 _test_two_stage_faults, _test_mutations, _test_determinism):
        test(t)
    passed = t.total - len(t.failures)
    pct = 100.0 * passed / t.total if t.total else 0.0
    print(f"\nTOTAL: {passed}/{t.total} checks passed ({pct:.1f}%)")
    if t.failures:
        print("RESULT: FAIL")
        return 1
    print("RESULT: 100% PASS")
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
