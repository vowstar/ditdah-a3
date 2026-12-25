# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""RVV 1.0 + Zvfh + Zvfbfmin + Zvfbfwma + Zvbb + Zvkt + Zcmop Spike tandem test builders."""

from __future__ import annotations

import subprocess
import tempfile
from pathlib import Path

BASE_ADDR = 0x80000000
GCC_MARCH = "rv64gcvh_zba_zbb_zbs_zicond_zcb_zcmop_zfa_zfhmin_zvfh_zvfbfmin_zvfbfwma_zvbb_zvkt"


def _opv(funct6: int, vm: int, vs2: int, vs1: int, funct3: int, vd: int) -> str:
    word = (
        ((funct6 & 0x3F) << 26)
        | ((vm & 1) << 25)
        | ((vs2 & 0x1F) << 20)
        | ((vs1 & 0x1F) << 15)
        | ((funct3 & 0x7) << 12)
        | ((vd & 0x1F) << 7)
        | 0x57
    )
    return f".word 0x{word:08x}"


def _vlsu(
    is_store: bool,
    nf_fields: int,
    mew: int,
    mop: int,
    vm: int,
    rs2_or_vs2: int,
    rs1: int,
    width_f3: int,
    vd_or_vs3: int,
) -> str:
    opcode = 0x27 if is_store else 0x07
    word = (
        (((nf_fields - 1) & 0x7) << 29)
        | ((mew & 1) << 28)
        | ((mop & 0x3) << 26)
        | ((vm & 1) << 25)
        | ((rs2_or_vs2 & 0x1F) << 20)
        | ((rs1 & 0x1F) << 15)
        | ((width_f3 & 0x7) << 12)
        | ((vd_or_vs3 & 0x1F) << 7)
        | opcode
    )
    return f".word 0x{word:08x}"


def assemble_rvv(asm_src: str) -> bytes:
    """Assemble RVV 1.0 assembly into a flat binary rooted at BASE_ADDR."""
    with tempfile.TemporaryDirectory(prefix="ditdah-a3-rvv-asm-") as tmp:
        work = Path(tmp)
        src_s = work / "prog.s"
        elf = work / "prog.elf"
        raw = work / "prog.bin"
        src_s.write_text(asm_src, encoding="utf-8")
        subprocess.run(
            [
                "riscv64-unknown-elf-gcc",
                f"-march={GCC_MARCH}",
                "-mabi=lp64d",
                "-nostdlib",
                "-nostartfiles",
                f"-Wl,-Ttext={BASE_ADDR:#x}",
                str(src_s),
                "-o",
                str(elf),
            ],
            check=True,
        )
        subprocess.run(
            ["riscv64-unknown-elf-objcopy", "-O", "binary", str(elf), str(raw)],
            check=True,
        )
        return raw.read_bytes()


PROLOGUE = """\
.section .text
.option norvc
.globl _start
_start:
  j start
halt:
  j halt
start:
  addi x5, x0, 0
  addi x10, x0, 0
  addi x11, x0, 0
  li t3, 0x80000004
  csrw mtvec, t3
  li t0, 0x2200
  csrs mstatus, t0
  li t0, 0xfe
  slli t0, t0, 56
  csrw 0x30c, t0
"""


def build_rvv_int_zvbb_perm() -> bytes:
    """Suite 1: vset*, SEW/LMUL matrix, int ALU/mul/mac/div/widen/narrow/sat, Zvbb, mask, red/perm, Zcmop."""
    asm = PROLOGUE + """\
  li s0, 0x80010000

  # Zcmop compressed MOPs mixed into code stream.
  .option push
  .option arch, +c, +zcmop
  c.mop.1
  c.mop.3
  c.mop.5
  c.mop.7
  c.mop.9
  c.mop.11
  c.mop.13
  c.mop.15
  .option pop

  # Check vlenb and initial vtype/vl/vstart.
  csrr a0, vlenb
  csrr a1, vl
  csrr a2, vtype

  # vsetvli / vsetivli / vsetvl across LMUL=mf2,m1,m2,m4 and SEW=8,16,32,64.
  vsetivli t0, 16, e8, m1, ta, ma
  csrr a3, vl
  csrr a4, vtype
  vsetivli t1, 8, e16, mf2, ta, ma
  vsetvli  t2, x0, e32, m2, tu, mu
  li t4, 12
  vsetvli  t5, t4, e32, m4, ta, ma
  li t6, 0xd8                 # e64, m1, ta, ma
  vsetvl   a5, t4, t6
  csrr a6, vl
  csrr a7, vtype

  # SEW=32, LMUL=1 integer ALU, mul, mac, div, rem.
  vsetivli x0, 4, e32, m1, ta, ma
  vid.v v1
  vadd.vi v2, v1, 10          # [10, 11, 12, 13]
  vadd.vv v3, v2, v1          # [10, 12, 14, 16]
  vsub.vv v4, v3, v2          # [0, 1, 2, 3]
  li t0, 100
  vrsub.vx v5, v2, t0         # [90, 89, 88, 87]
  vand.vv v6, v5, v3
  vor.vv  v7, v6, v2
  vxor.vv v8, v7, v5
  vsll.vi v9, v2, 3
  vsrl.vi v10, v9, 1
  vsub.vv v11, v1, v2         # negative values [-10, -10, -10, -10]
  vsra.vi v12, v11, 2
  vmin.vv  v13, v11, v2
  vmax.vv  v14, v11, v2
  vminu.vv v15, v11, v2
  vmaxu.vv v16, v11, v2
  vmul.vv  v17, v2, v3
  vmulh.vv v18, v11, v2
  vmulhu.vv v19, v11, v2
  vmulhsu.vv v20, v11, v2
  vmacc.vv v17, v2, v5
  vnmsac.vv v17, v1, v3
  vmadd.vv v18, v2, v3
  vnmsub.vv v18, v1, v5
  vdiv.vv  v21, v5, v2
  vdivu.vv v22, v5, v2
  vrem.vv  v23, v5, v2
  vremu.vv v24, v5, v2
  vse32.v v17, (s0)
  ld s1, 0(s0)
  ld s2, 8(s0)
  vse32.v v21, (s0)
  ld s3, 0(s0)
  ld s4, 8(s0)

  # Widening & narrowing + fixed-point saturation (vxrm/vxsat).
  vsetivli x0, 4, e16, m1, ta, ma
  vid.v v2
  li t0, 1000
  vadd.vx v2, v2, t0
  li t0, 500
  vadd.vx v3, v2, t0
  vwadd.vv v4, v2, v3         # e32 m2 in v4..v5
  vwmul.vv v6, v2, v3         # e32 m2 in v6..v7
  vwmacc.vv v6, v2, v3
  li t0, 2                    # vxrm = rdn
  csrw vxrm, t0
  csrw vxsat, x0
  vnsrl.wi v8, v6, 4
  vnsra.wi v9, v6, 4
  vnclipu.wi v10, v6, 2       # saturates -> sets vxsat!
  vnclip.wi  v11, v6, 2
  csrr s5, vxsat
  csrr s6, vcsr
  # Saturating add/sub/average/smul.
  li t0, 0x7fff
  vmv.v.x v12, t0
  vsadd.vi v13, v12, 10
  vsaddu.vi v14, v12, 10
  li t0, 15
  vssub.vx v15, v2, t0
  vaadd.vv v16, v2, v3
  vasub.vv v17, v3, v2
  vsmul.vv v18, v2, v3
  vse16.v v10, (s0)
  ld s7, 0(s0)
  vse16.v v13, (s0)
  ld s8, 0(s0)

  # Zvbb: vandn, vror, vrol, vwsll, vbrev, vbrev8, vrev8, vclz, vctz, vcpop.
  vsetivli x0, 4, e32, m1, ta, ma
  li t0, 0x12345678
  vmv.v.x v1, t0
  vid.v v2
  vadd.vv v1, v1, v2
  li t1, 0x0f0f0f0f
  vandn.vx v3, v1, t1
  vandn.vv v4, v1, v3
  vror.vi v5, v1, 7
  vror.vx v6, v1, t1
  vror.vv v7, v1, v2
  vrol.vv v8, v7, v2
  vrol.vx v9, v6, t1
  vbrev.v  v10, v1
  vbrev8.v v11, v1
  vrev8.v  v12, v1
  vclz.v   v13, v1
  vctz.v   v14, v1
  vcpop.v  v15, v1
  vse32.v v5, (s0)
  ld a0, 0(s0)
  ld a1, 8(s0)
  vse32.v v10, (s0)
  ld a2, 0(s0)
  vse32.v v12, (s0)
  ld a3, 0(s0)
  vse32.v v13, (s0)
  ld a4, 0(s0)
  vse32.v v14, (s0)
  ld a5, 0(s0)
  vse32.v v15, (s0)
  ld a6, 0(s0)
  vsetivli x0, 4, e16, m1, ta, ma
  vid.v v2
  vadd.vi v2, v2, 1
  vwsll.vi v4, v2, 9
  vwsll.vv v6, v2, v2
  vse32.v v4, (s0)
  ld a7, 0(s0)

  # Mask logic, vcpop.m, vfirst.m, vmsbf/vmsif/vmsof, viota, masked ALU.
  vsetivli x0, 8, e16, m1, ta, ma
  vid.v v1
  vmslt.vi v0, v1, 5          # mask: 0b00011111
  vmsgt.vi v2, v1, 2          # mask: 0b11111000
  vmand.mm  v3, v0, v2        # 0b00011000
  vmor.mm   v4, v0, v2
  vmxor.mm  v5, v0, v2
  vmnand.mm v6, v0, v2
  vmandn.mm v7, v0, v2
  vcpop.m  s1, v3
  vfirst.m s2, v3
  vmsbf.m  v8, v3
  vmsif.m  v9, v3
  vmsof.m  v10, v3
  viota.m  v11, v3
  vmv.v.i  v12, 15
  vadd.vi  v12, v1, 7, v0.t   # masked add with v0.t
  vmv.x.s  s3, v12
  vse16.v  v11, (s0)
  ld s4, 0(s0)
  ld s5, 8(s0)
  vse16.v  v12, (s0)
  ld s6, 0(s0)
  ld s7, 8(s0)

  # Reductions, slides, gather, compress.
  vsetivli x0, 4, e32, m1, ta, ma
  vid.v v1
  vadd.vi v1, v1, 3           # [3, 4, 5, 6]
  vmv.s.x v2, x0
  vredsum.vs v3, v1, v2
  vmv.x.s a0, v3
  vredxor.vs v4, v1, v2
  vmv.x.s a1, v4
  vredmax.vs v5, v1, v2
  vmv.x.s a2, v5
  vredmin.vs v6, v1, v1
  vmv.x.s a3, v6
  vslideup.vi   v7, v1, 1
  vslidedown.vi v8, v1, 1
  li t0, 99
  vslide1up.vx   v9, v1, t0
  vslide1down.vx v10, v1, t0
  # Reverse gather indices [3, 2, 1, 0]
  li t1, 3
  vrsub.vx v11, v1, t1
  vadd.vi v11, v11, 3         # 3 - [3,4,5,6] + 3 = [3,2,1,0]
  vrgather.vv v12, v1, v11
  vrgather.vi v13, v1, 2
  # Compress using v0 = 0b1010 (elements 1 and 3 -> [4, 6])
  li t2, 0xa
  vmv.s.x v0, t2
  vmv.v.i v14, 0
  vcompress.vm v14, v1, v0
  vse32.v v9, (s0)
  ld a4, 0(s0)
  ld a5, 8(s0)
  vse32.v v12, (s0)
  ld a6, 0(s0)
  ld a7, 8(s0)
  vse32.v v14, (s0)
  ld s8, 0(s0)
  csrr s9, mstatus
  ecall
"""
    return assemble_rvv(asm)


def build_rvv_fp_zvfh_zvfbfmin() -> bytes:
    """Suite 2: FP16 (Zvfh), BF16 (Zvfbfmin), FP32, FP64 dual-pipe FMA, reductions, vfmv, fflags."""
    asm = PROLOGUE + """\
  li s0, 0x80010000
  csrw fcsr, x0

  # FP32 (SEW=32, LMUL=1): load test vectors and stream dual-pipe FMA + arith + div/sqrt + reductions.
  vsetivli x0, 4, e32, m1, ta, ma
  li t0, 0x3fc00000           # 1.5f
  sw t0, 0(s0)
  li t0, 0x40200000           # 2.5f
  sw t0, 4(s0)
  li t0, 0xc0600000           # -3.5f
  sw t0, 8(s0)
  li t0, 0x40900000           # 4.5f
  sw t0, 12(s0)
  vle32.v v1, (s0)

  li t0, 0x40000000           # 2.0f
  sw t0, 16(s0)
  li t0, 0x3f000000           # 0.5f
  sw t0, 20(s0)
  li t0, 0x3e800000           # 0.25f
  sw t0, 24(s0)
  li t0, 0x40400000           # 3.0f
  sw t0, 28(s0)
  addi s1, s0, 16
  vle32.v v2, (s1)

  # Back-to-back independent FMA ops exercising dual FMA pipes + streaming!
  vmv.v.v v3, v1
  vmv.v.v v4, v2
  vmv.v.v v5, v1
  vmv.v.v v6, v2
  vfmacc.vv  v3, v1, v2
  vfnmacc.vv v4, v1, v2
  vfmsac.vv  v5, v1, v2
  vfnmsac.vv v6, v1, v2
  vfadd.vv   v7, v3, v4
  vfsub.vv   v8, v5, v6
  vfmul.vv   v9, v7, v8
  vfdiv.vv   v10, v3, v2
  vfsqrt.v   v11, v2
  vfrsqrt7.v v12, v2
  vfrec7.v   v13, v2
  vfmin.vv   v14, v1, v2
  vfmax.vv   v15, v1, v2
  vfsgnjn.vv v16, v1, v2
  vfclass.v  v17, v1
  # Scalar-FP <-> vector moves & vfadd.vf
  vfmv.f.s f1, v3
  vfmv.f.s f2, v10
  vfadd.vf v18, v1, f1
  vfmv.s.f v19, f2
  # FP reductions (unordered & ordered)
  vfredusum.vs v20, v3, v19
  vfredosum.vs v21, v3, v19
  vfredmin.vs  v22, v1, v19
  vfredmax.vs  v23, v1, v19
  vfmv.f.s f3, v20
  vfmv.f.s f4, v21
  vfmv.f.s f5, v22
  vfmv.f.s f6, v23
  vse32.v v3, (s0)
  ld a0, 0(s0)
  ld a1, 8(s0)
  vse32.v v9, (s0)
  ld a2, 0(s0)
  ld a3, 8(s0)
  vse32.v v11, (s0)
  ld a4, 0(s0)
  ld a5, 8(s0)
  vse32.v v17, (s0)
  ld a6, 0(s0)
  ld a7, 8(s0)

  # FP16 (Zvfh, SEW=16, LMUL=1) + BF16 (Zvfbfmin, widen/narrow convert).
  # Narrowing from SEW=16 m1 reads 2*SEW=32 (EMUL=2), so source must be even-aligned (v4, v2).
  vmv.v.v v4, v1
  vsetivli x0, 4, e16, m1, ta, ma
  vfncvt.f.f.w v24, v4        # FP32 -> FP16
  vfncvt.f.f.w v25, v2        # FP32 -> FP16
  vfadd.vv  v26, v24, v25
  vfmul.vv  v27, v24, v25
  vmv.v.v   v28, v26
  vfmacc.vv v28, v24, v25
  vfsqrt.v  v29, v25
  vfwcvt.f.f.v v30, v28       # FP16 -> FP32 (m2 in v30..v31)
  vfmv.f.s f7, v28            # NaN-boxed FP16 in f7!
  vse16.v v28, (s0)
  ld s2, 0(s0)
  vse16.v v29, (s0)
  ld s3, 0(s0)

  # Zvfbfmin: FP32 -> BF16 -> FP32 roundtrip (source v6 even-aligned for EMUL=2).
  vsetivli x0, 4, e32, m1, ta, ma
  vmv.v.v v6, v3
  vsetivli x0, 4, e16, m1, ta, ma
  vfncvtbf16.f.f.w v20, v6
  vfwcvtbf16.f.f.v v22, v20   # BF16 -> FP32 in v22..v23
  vse16.v v20, (s0)
  ld s4, 0(s0)
  vsetivli x0, 4, e32, m2, ta, ma
  vse32.v v22, (s0)
  ld s5, 0(s0)
  ld s6, 8(s0)

  # FP64 (SEW=64, LMUL=2): dual-pipe FMA + div/sqrt + ordered reduction.
  vsetivli x0, 4, e32, m1, ta, ma
  vfwcvt.f.f.v v4, v1         # e32 m1 -> e64 m2 in v4..v5
  vfwcvt.f.f.v v6, v2         # e32 m1 -> e64 m2 in v6..v7
  vsetivli x0, 4, e64, m2, ta, ma
  vmv2r.v v8, v4
  vmv2r.v v10, v6
  vfmacc.vv  v8, v4, v6
  vfnmsac.vv v10, v4, v6
  vfdiv.vv   v12, v8, v6
  vfsqrt.v   v14, v6
  vfredosum.vs v16, v8, v6
  vfmv.f.s f8, v16
  vse64.v v8, (s0)
  ld s7, 0(s0)
  ld s8, 8(s0)
  ld s9, 16(s0)
  ld s10, 24(s0)

  # Verify accrued fflags, fcsr, and mstatus (FS=Dirty, VS=Dirty, SD=1).
  csrr t0, fflags
  csrr t1, fcsr
  csrr t2, mstatus
  ecall
"""
    return assemble_rvv(asm)


def build_rvv_lsu_vstart_spec() -> bytes:
    """Suite 3: Unit/strided/indexed/whole/mask/segment/fof, L1D coherence, branch-squash, Sv48 vstart fault & restart."""
    asm = PROLOGUE + """\
  # -------------------------------------------------------------------------
  # Part A (M-mode): Scalar-store -> Vector-load L1D coherence, all LSU modes,
  # and branch-mispredict speculative vector squash.
  # -------------------------------------------------------------------------
  li s0, 0x80010000           # data page 0 (mapped in Sv48 later)
  li t0, 0x11223344
  li t1, 0x55667788
  li t2, 0x99aabbcc
  li t3, 0xddeeff00
  sw t0, 0(s0)
  sw t1, 4(s0)
  sw t2, 8(s0)
  sw t3, 12(s0)
  # Immediate vector load after scalar stores (must see dirty L1D!).
  vsetivli x0, 4, e32, m1, ta, ma
  vle32.v v1, (s0)
  vadd.vi v2, v1, 1
  addi s1, s0, 64
  vse32.v v2, (s1)
  # Immediate scalar load after vector store (must see vector write!).
  ld a0, 0(s1)
  ld a1, 8(s1)

  # Strided load/store (positive stride=8 and negative stride=-8).
  li t0, 8
  vsse32.v v2, (s1), t0       # writes at +0, +8, +16, +24
  vlse32.v v3, (s1), t0
  addi s2, s1, 24
  li t1, -8
  vlse32.v v4, (s2), t1       # reverse order!
  vse32.v v4, (s0)
  ld a2, 0(s0)
  ld a3, 8(s0)

  # Indexed unordered/ordered load/store (indices [12, 4, 8, 0]).
  li t0, 12
  sw t0, 128(s0)
  li t0, 4
  sw t0, 132(s0)
  li t0, 8
  sw t0, 136(s0)
  sw x0, 140(s0)
  addi s3, s0, 128
  vle32.v v5, (s3)
  vluxei32.v v6, (s0), v5
  addi s4, s0, 192
  vsoxei32.v v6, (s4), v5
  vloxei32.v v7, (s4), v5
  vse32.v v7, (s0)
  ld a4, 0(s0)
  ld a5, 8(s0)

  # Whole-register load/store + mask load/store + segment load/store (nf=2).
  addi s5, s0, 256
  vs1r.v v6, (s5)
  vl1re32.v v8, (s5)
  vse32.v v8, (s0)
  ld a6, 0(s0)

  li t0, 0x05                 # mask byte
  sb t0, 320(s0)
  addi s6, s0, 320
  vlm.v v0, (s6)
  vsm.v v0, (s6)
  lbu a7, 0(s6)

  # Segment store/load (vlseg2e32 / vsseg2e32) at s0+384.
  addi s7, s0, 384
  vsseg2e32.v v1, (s7)        # interleaves v1 and v2
  vlseg2e32.v v10, (s7)       # de-interleaves into v10 and v11
  vse32.v v10, (s0)
  ld t4, 0(s0)
  ld t5, 8(s0)
  vse32.v v11, (s0)
  ld t6, 0(s0)

  # Branch-mispredict speculative vector squash!
  # Loop iterates 6 times; branch flips direction on final iteration so BPU mispredicts
  # into speculative vsetivli/vadd/vse32 shadow that MUST be squashed without touching VRF/vtype/RAM.
  vsetivli x0, 4, e32, m1, ta, ma
  vmv.v.i v12, 11
  li t0, 6
  addi s8, s0, 512
  sd x0, 0(s8)
  sd x0, 8(s8)
spec_loop:
  addi t0, t0, -1
  bne t0, x0, spec_loop
  # Mispredicted fall-through/taken target check:
  beq t0, x0, spec_skip
  vsetivli x0, 2, e8, m1, ta, ma
  vmv.v.i v12, 0
  vse8.v v12, (s8)
spec_skip:
  vse32.v v12, (s8)
  ld s9, 0(s8)
  ld s10, 8(s8)
  csrr s11, vl

  # -------------------------------------------------------------------------
  # Part A2: Whole-register ops on vill=1 (vl1re8/vs1r legal, vmv1r traps=2)
  # and Hypervisor V=1 trap causes (VTVM -> 22, mstatus.VS=0 -> 2).
  # -------------------------------------------------------------------------
  # Configure PMP0 NAPOT covering all 48-bit physical space (R|W|X) for S/VS-mode.
  li t0, (1 << 46) - 1
  csrw pmpaddr0, t0
  li t0, 0x1f
  csrw pmpcfg0, t0

  la t0, m_probe_trap
  csrw mtvec, t0
  li a6, 0
  li a7, 0

  # Set vtype.vill = 1 via invalid vsetvl.
  li t0, 1
  slli t0, t0, 63
  li t1, 4
  vsetvl t2, t1, t0
  vl1re8.v v2, (s0)           # legal on vill=1
  vs1r.v v2, (s1)             # legal on vill=1
  mv a4, a6                   # expect 0 (no trap)
  vmv1r.v v3, v2              # RVV 1.0 sec. 16.6: depends on SEW -> traps mcause=2!
  mv a5, a6                   # expect 2

  # Enter VS-mode (V=1) with hstatus.VTVM=1, mstatus.VS=0, vsstatus.VS=1.
  csrw medeleg, zero
  csrw hedeleg, zero
  li t0, (1 << 20)            # hstatus.VTVM = 1
  csrw hstatus, t0
  li t0, (1 << 9) | (1 << 13) # vsstatus.VS=1, FS=1
  csrw vsstatus, t0
  li t0, (1 << 13) | (1 << 11) | (1 << 39) # mstatus.VS=0, FS=1, MPP=S, MPV=1
  csrw mstatus, t0
  la t0, vs_probe_entry
  csrw mepc, t0
  mret

vs_probe_entry:
  csrr t0, satp               # V=1 + VTVM=1 -> mcause = 22 (CauseVirtualInsn)
  csrr t1, vl                 # V=1 + mstatus.VS=0 -> mcause = 2 (CauseIllegalInsn)
  vsetivli t2, 4, e32, m1, ta, ma # V=1 + mstatus.VS=0 -> mcause = 2
  ecall                       # mcause = 10 -> exit to vs_probe_done

m_probe_trap:
  csrr a6, mcause
  csrr a7, mtval
  li t6, 10
  beq a6, t6, vs_probe_done
  csrr t6, mepc
  addi t6, t6, 4
  csrw mepc, t6
  mret

vs_probe_done:
  csrw hstatus, zero
  li t0, (1 << 9) | (1 << 13)
  csrw mstatus, t0
  la t0, halt
  csrw mtvec, t0

  # -------------------------------------------------------------------------
  # Part B: Sv48 page-fault mid-vector verifying fault-only-first (vle32ff.v)
  # AND exact vstart trap & restart on vle32.v and vse32.v, plus PMM=3 (16-bit)!
  # -------------------------------------------------------------------------
  # Pre-populate cross-page data across 0x80010ff8 (page 0x10) and 0x80011000 (page 0x11).
  li s0, 0x80010ff8
  li t0, 0x11110001
  sw t0, 0(s0)
  li t0, 0x22220002
  sw t0, 4(s0)
  li t0, 0x33330003
  sw t0, 8(s0)
  li t0, 0x44440004
  sw t0, 12(s0)

  # Build Sv48 4-level page tables at 0x80040000..0x80043fff (zero them first via vector stores!).
  vsetivli x0, 4, e32, m1, ta, ma
  vmv.v.i v0, 0
  li t0, 0x80040000
  li t1, 0x80044000
zero_pt:
  vse32.v v0, (t0)
  addi t0, t0, 16
  bltu t0, t1, zero_pt

  # L3[0] -> L2 (0x80041000): (ppn << 10) | 1
  li t0, 0x80040000
  li t1, ((0x80041000 >> 12) << 10) | 1
  sd t1, 0(t0)
  # L2[2] (for 0x80000000, bits[38:30]=2) -> L1 (0x80042000)
  li t0, 0x80041000
  li t1, ((0x80042000 >> 12) << 10) | 1
  sd t1, 16(t0)
  # L1[0] -> L0 (0x80043000)
  li t0, 0x80042000
  li t1, ((0x80043000 >> 12) << 10) | 1
  sd t1, 0(t0)

  # L0 entries (identity mapped):
  # Pages 0..3 (code): D|A|X|W|R|V = 0xcf
  li t0, 0x80043000
  li t1, 0x80000
  li t2, 4
map_code:
  slli t3, t1, 10
  ori  t3, t3, 0xcf
  sd   t3, 0(t0)
  addi t0, t0, 8
  addi t1, t1, 1
  addi t2, t2, -1
  bne  t2, x0, map_code

  # Page 0x10 (0x80010000): D|A|W|R|V = 0xc7
  li t0, 0x80043000 + (0x10 * 8)
  li t1, ((0x80010000 >> 12) << 10) | 0xc7
  sd t1, 0(t0)
  # Page 0x11 (0x80011000): UNMAPPED (0) initially!
  # Pages 0x40..0x43 (page tables): D|A|W|R|V = 0xc7
  li t0, 0x80043000 + (0x40 * 8)
  li t1, 0x80040
  li t2, 4
map_pt:
  slli t3, t1, 10
  ori  t3, t3, 0xc7
  sd   t3, 0(t0)
  addi t0, t0, 8
  addi t1, t1, 1
  addi t2, t2, -1
  bne  t2, x0, map_pt

  # Configure PMP0 NAPOT covering all 48-bit physical space (R|W|X) for S-mode.
  li t0, (1 << 46) - 1
  csrw pmpaddr0, t0
  li t0, 0x1f
  csrw pmpcfg0, t0

  # Enable menvcfg.PMM = 3 (16-bit pointer masking in S-mode) alongside Sv48.
  li t0, 3
  slli t0, t0, 32
  csrs menvcfg, t0

  # Delegate LoadPageFault (13) and StorePageFault (15) to S-mode.
  li t0, (1 << 13) | (1 << 15)
  csrw medeleg, t0
  la t0, s_handler
  csrw stvec, t0
  # Enable Sv48 satp = (9 << 60) | (0x80040000 >> 12)
  li t0, (9 << 60) | (0x80040000 >> 12)
  csrw satp, t0
  sfence.vma

  # Drop to S-mode at s_entry via MRET (keep VS=Dirty, FS=Dirty, MPP=S).
  li t0, 0x1800
  csrc mstatus, t0
  li t0, 0x0800
  csrs mstatus, t0
  la t0, s_entry
  csrw mepc, t0
  mret

s_handler:
  csrr a0, scause
  csrr a1, stval
  csrr a2, sepc
  csrr a3, vstart             # MUST be 2 (elements 0..1 completed, elem 2 faulted)!
  # Map page 0x11 (0x80011000) as valid RW leaf and restart the faulting vector op!
  li t0, 0x80043000 + (0x11 * 8)
  li t1, ((0x80011000 >> 12) << 10) | 0xc7
  sd t1, 0(t0)
  sfence.vma
  sret

s_entry:
  li s0, 0x80010ff8
  li s1, 0x80010000

  # 1. Fault-only-first vle32ff.v across mapped page 0x10 -> unmapped page 0x11:
  # Must NOT trap; must truncate vl from 4 to 2!
  vsetivli x0, 4, e32, m1, ta, ma
  vle32ff.v v1, (s0)
  csrr s2, vl                 # expect 2
  csrr s3, vstart             # expect 0
  vse32.v v1, (s1)
  ld s4, 0(s1)                # expect 0x22220002_11110001

  # 2. Exact vstart LoadPageFault & restart on vle32.v (vl=4 across page boundary):
  vsetivli x0, 4, e32, m1, ta, ma
  vmv.v.i v4, 0
  vle32.v v4, (s0)            # faults at elem 2 -> s_handler maps page 0x11 -> restarts at vstart=2!
  csrr s5, vstart             # expect 0 after completion!
  vse32.v v4, (s1)
  ld s6, 0(s1)                # expect 0x22220002_11110001
  ld s7, 8(s1)                # expect 0x44440004_33330003

  # 3. Exact vstart StorePageFault & restart on vse32.v:
  # Unmap page 0x11, flush TLB, store v5 = v4 + 1 across page boundary!
  li t0, 0x80043000 + (0x11 * 8)
  sd x0, 0(t0)
  sfence.vma
  vadd.vi v5, v4, 1
  vse32.v v5, (s0)            # faults at elem 2 -> s_handler remaps page 0x11 -> restarts at vstart=2!
  csrr s8, vstart             # expect 0!
  ld s9, 0(s0)                # expect 0x22220003_11110002
  ld s10, 8(s0)               # expect 0x44440005_33330004

  # 4. Ssnpm PMM=3 (16-bit pointer masking) vector load & store under Sv48:
  li t0, 0xabcd
  slli t0, t0, 48
  or t1, s1, t0               # 16-bit tagged pointer -> masks back to 0x80010000
  vsetivli x0, 2, e64, m1, ta, ma
  vle64.v v6, (t1)
  vadd.vi v7, v6, 3
  vse64.v v7, (t1)
  ld s11, 0(s1)               # verify masked store landed at 0x80010000

  ebreak                      # traps to M-mode halt (cause = 3)!
"""
    return assemble_rvv(asm)


def build_rvv_sew_lmul_fixed_point() -> bytes:
    """Full SEW x LMUL matrix, ta/tu/ma/mu policies, carry/borrow, saturating, averaging, fixed-point."""
    lines = [PROLOGUE, "  li s0, 0x80010000\n"]

    # 1. All 22 legal (SEW, LMUL) pairs at VLEN=128, ELEN=64 with VLMAX & partial vl checks.
    legal_pairs = [
        (8, "mf8", 2, 1, "e8"),
        (8, "mf4", 4, 3, "e8"),
        (8, "mf2", 8, 5, "e8"),
        (8, "m1", 16, 11, "e8"),
        (8, "m2", 32, 23, "e8"),
        (8, "m4", 64, 45, "e8"),
        (8, "m8", 128, 97, "e8"),
        (16, "mf4", 2, 1, "e16"),
        (16, "mf2", 4, 3, "e16"),
        (16, "m1", 8, 5, "e16"),
        (16, "m2", 16, 11, "e16"),
        (16, "m4", 32, 21, "e16"),
        (16, "m8", 64, 43, "e16"),
        (32, "mf2", 2, 1, "e32"),
        (32, "m1", 4, 3, "e32"),
        (32, "m2", 8, 5, "e32"),
        (32, "m4", 16, 11, "e32"),
        (32, "m8", 32, 21, "e32"),
        (64, "m1", 2, 1, "e64"),
        (64, "m2", 4, 3, "e64"),
        (64, "m4", 8, 5, "e64"),
        (64, "m8", 16, 11, "e64"),
    ]
    for sew, lmul, vlmax, partial, e_tok in legal_pairs:
        nbytes = (vlmax * sew) // 8
        last_off = max(0, nbytes - 8)
        lines.append(
            f"""\
  vsetvli a0, x0, {e_tok}, {lmul}, ta, ma
  csrr a1, vtype
  vid.v v8
  vadd.vi v16, v8, 5
  vsub.vv v24, v16, v8
  vse{sew}.v v16, (s0)
  ld a2, 0(s0)
  ld a3, {last_off}(s0)
  li t0, {partial}
  vsetvli a4, t0, {e_tok}, {lmul}, tu, mu
  csrr a5, vtype
  vadd.vi v8, v16, 3
  vse{sew}.v v8, (s0)
  ld a6, 0(s0)
"""
        )

    # 2. Explicit ta/tu x ma/mu policy verification across e8/e16/e32/e64 with partial vl & mask v0.
    lines.append(
        """\
  li t0, 0x5555
  vsetivli x0, 1, e16, m1, ta, ma
  vmv.s.x v0, t0
"""
    )
    for sew, lmul, vlmax, partial, e_tok in [
        (8, "m1", 16, 9, "e8"),
        (16, "m1", 8, 5, "e16"),
        (32, "m1", 4, 3, "e32"),
        (32, "m2", 8, 5, "e32"),
        (64, "m2", 4, 3, "e64"),
    ]:
        nbytes = (vlmax * sew) // 8
        for pol in ("tu, mu", "tu, ma", "ta, mu", "ta, ma"):
            mid_loads = "  ld a3, 8(s0)\n  ld a4, 16(s0)\n" if nbytes >= 32 else ""
            lines.append(
                f"""\
  vsetvli t0, x0, {e_tok}, {lmul}, ta, ma
  vid.v v12
  li t1, 0x5a
  vmv.v.x v8, t1
  vadd.vv v8, v8, v12
  vsetivli t2, {partial}, {e_tok}, {lmul}, {pol}
  csrr a0, vtype
  vadd.vi v8, v12, 7, v0.t
  vsetvli t0, x0, {e_tok}, {lmul}, ta, ma
  vse{sew}.v v8, (s0)
  ld a1, 0(s0)
{mid_loads}  ld a2, {max(0, nbytes - 8)}(s0)
"""
            )

    # 3. Carry / borrow matrix: vadc, vmadc (with/without carry-in), vsbc, vmsbc across SEW=8/16/32/64.
    lines.append(
        """\
  # SEW=32 carry/borrow with wrap and borrow boundary values
  vsetivli x0, 4, e32, m1, ta, ma
  li t0, 0xffffffff
  sw t0, 0(s0)
  li t0, 0x7fffffff
  sw t0, 4(s0)
  li t0, 0x00000000
  sw t0, 8(s0)
  li t0, 0x80000000
  sw t0, 12(s0)
  vle32.v v2, (s0)
  li t0, 0x00000001
  sw t0, 16(s0)
  li t0, 0x00000001
  sw t0, 20(s0)
  li t0, 0x00000001
  sw t0, 24(s0)
  li t0, 0x80000000
  sw t0, 28(s0)
  addi s1, s0, 16
  vle32.v v3, (s1)
  li t0, 0x0a                 # carry/borrow mask v0 = 0b1010
  vmv.s.x v0, t0

  vadc.vvm  v4, v2, v3, v0
  vadc.vxm  v5, v2, t0, v0
  vadc.vim  v6, v2, 1, v0
  vmadc.vvm v7, v2, v3, v0
  vmadc.vxm v8, v2, t0, v0
  vmadc.vim v9, v2, 1, v0
  vmadc.vv  v10, v2, v3
  vmadc.vx  v11, v2, t0
  vmadc.vi  v12, v2, 1
  vsbc.vvm  v13, v2, v3, v0
  vsbc.vxm  v14, v2, t0, v0
  vmsbc.vvm v15, v2, v3, v0
  vmsbc.vxm v16, v2, t0, v0
  vmsbc.vv  v17, v2, v3
  vmsbc.vx  v18, v2, t0
  vse32.v v4, (s0)
  ld a0, 0(s0)
  ld a1, 8(s0)
  vse32.v v5, (s0)
  ld a2, 0(s0)
  vse32.v v6, (s0)
  ld a3, 0(s0)
  vse32.v v13, (s0)
  ld a4, 0(s0)
  ld a5, 8(s0)
  vse32.v v14, (s0)
  ld a6, 0(s0)
  vsm.v v7, (s0)
  lbu s2, 0(s0)
  vsm.v v8, (s0)
  lbu s3, 0(s0)
  vsm.v v9, (s0)
  lbu s4, 0(s0)
  vsm.v v10, (s0)
  lbu s5, 0(s0)
  vsm.v v15, (s0)
  lbu s6, 0(s0)
  vsm.v v17, (s0)
  lbu s7, 0(s0)
  vsm.v v18, (s0)
  lbu s8, 0(s0)

  # SEW=8 and SEW=64 carry/borrow checks
  vsetivli x0, 16, e8, m1, ta, ma
  li t0, 0xff
  vmv.v.x v2, t0
  vid.v v3
  li t1, 0x55aa
  vmv.s.x v0, t1
  vadc.vvm v4, v2, v3, v0
  vmadc.vvm v5, v2, v3, v0
  vsbc.vvm v6, v3, v2, v0
  vmsbc.vvm v7, v3, v2, v0
  vse8.v v4, (s0)
  ld a0, 0(s0)
  ld a1, 8(s0)
  vsm.v v5, (s0)
  lhu a2, 0(s0)
  vsm.v v7, (s0)
  lhu a3, 0(s0)

  vsetivli x0, 2, e64, m1, ta, ma
  li t0, -1
  vmv.v.x v2, t0
  li t1, 1
  vmv.v.x v3, t1
  vmv.s.x v0, t1
  vadc.vvm v4, v2, v3, v0
  vmadc.vvm v5, v2, v3, v0
  vsbc.vvm v6, v3, v2, v0
  vmsbc.vvm v7, v3, v2, v0
  vse64.v v4, (s0)
  ld a4, 0(s0)
  ld a5, 8(s0)
  vsm.v v5, (s0)
  lbu a6, 0(s0)
  vsm.v v7, (s0)
  lbu a7, 0(s0)

  # 4. Saturating add/sub: vsaddu, vsadd, vssubu, vssub (vv/vx/vi) + vxsat verification.
  vsetivli x0, 8, e16, m1, ta, ma
  li t0, 0x7fff
  sh t0, 0(s0)
  li t0, 0x8000
  sh t0, 2(s0)
  li t0, 0xffff
  sh t0, 4(s0)
  li t0, 0x0000
  sh t0, 6(s0)
  li t0, 0x0005
  sh t0, 8(s0)
  li t0, 0xfffb
  sh t0, 10(s0)
  li t0, 0x4000
  sh t0, 12(s0)
  li t0, 0xc000
  sh t0, 14(s0)
  vle16.v v2, (s0)
  li t0, 0x0010
  sh t0, 16(s0)
  li t0, 0xfff0
  sh t0, 18(s0)
  li t0, 0x0003
  sh t0, 20(s0)
  li t0, 0x0007
  sh t0, 22(s0)
  li t0, 0x000a
  sh t0, 24(s0)
  li t0, 0x7ff0
  sh t0, 26(s0)
  li t0, 0x4001
  sh t0, 28(s0)
  li t0, 0x8000
  sh t0, 30(s0)
  addi s1, s0, 16
  vle16.v v3, (s1)

  csrw vxsat, x0
  vsaddu.vv v4, v2, v3
  csrr s2, vxsat
  csrw vxsat, x0
  li t0, 12
  vsaddu.vx v5, v2, t0
  vsaddu.vi v6, v2, 7
  csrr s3, vxsat
  csrw vxsat, x0
  vsadd.vv  v7, v2, v3
  vsadd.vx  v8, v2, t0
  vsadd.vi  v9, v2, -8
  csrr s4, vxsat
  csrw vxsat, x0
  vssubu.vv v10, v2, v3
  vssubu.vx v11, v2, t0
  csrr s5, vxsat
  csrw vxsat, x0
  vssub.vv  v12, v2, v3
  vssub.vx  v13, v2, t0
  csrr s6, vxsat
  vse16.v v4, (s0)
  ld a0, 0(s0)
  ld a1, 8(s0)
  vse16.v v7, (s0)
  ld a2, 0(s0)
  ld a3, 8(s0)
  vse16.v v10, (s0)
  ld a4, 0(s0)
  ld a5, 8(s0)
  vse16.v v12, (s0)
  ld a6, 0(s0)
  ld a7, 8(s0)
"""
    )

    # 5. Averaging add/sub, vsmul, vssrl, vssra, vnclipu, vnclip across all 4 vxrm modes (0..3).
    for vxrm in range(4):
        lines.append(
            f"""\
  li t0, {vxrm}
  csrw vxrm, t0
  csrw vxsat, x0
  vsetivli x0, 8, e16, m1, ta, ma
  li t1, 5
  vaaddu.vv v14, v2, v3
  vaaddu.vx v15, v2, t1
  vaadd.vv  v16, v2, v3
  vaadd.vx  v17, v2, t1
  vasubu.vv v18, v2, v3
  vasubu.vx v19, v2, t1
  vasub.vv  v20, v2, v3
  vasub.vx  v21, v2, t1
  vsmul.vv  v22, v2, v3
  vsmul.vx  v23, v2, t1
  csrr s7, vxsat
  vssrl.vv  v24, v2, v3
  vssrl.vx  v25, v2, t1
  vssrl.vi  v26, v2, 3
  vssra.vv  v27, v2, v3
  vssra.vx  v28, v2, t1
  vssra.vi  v29, v2, 3
  # Build wide e32 m2 source in v4..v5 for vnclipu/vnclip (wv/wx/wi)
  vwmul.vv  v4, v2, v3
  csrw vxsat, x0
  vnclipu.wv v30, v4, v3
  vnclipu.wx v31, v4, t1
  vnclipu.wi v24, v4, 2
  csrr s8, vxsat
  csrw vxsat, x0
  vnclip.wv  v25, v4, v3
  vnclip.wx  v26, v4, t1
  vnclip.wi  v27, v4, 2
  csrr s9, vcsr
  vse16.v v14, (s0)
  ld a0, 0(s0)
  vse16.v v16, (s0)
  ld a1, 0(s0)
  vse16.v v18, (s0)
  ld a2, 0(s0)
  vse16.v v20, (s0)
  ld a3, 0(s0)
  vse16.v v22, (s0)
  ld a4, 0(s0)
  vse16.v v26, (s0)
  ld a5, 0(s0)
  vse16.v v27, (s0)
  ld a6, 0(s0)
  vse16.v v30, (s0)
  ld a7, 0(s0)
"""
        )

    lines.append("  ecall\n")
    return assemble_rvv("".join(lines))


def build_rvv_fp_cmp_cvt_wred_bf16() -> bytes:
    """Vector FP compares, full convert matrix, widening FP reductions, frm modes, Zvfbfmin, Zvfbfwma."""
    lines = [
        PROLOGUE,
        """\
  li s0, 0x80010000
  csrw fcsr, x0

  # 1. FP32 vectors including -0.0, +0.0, qNaN, +Inf, -Inf, normal values for compares & converts.
  vsetivli x0, 4, e32, m1, ta, ma
  li t0, 0x80000000           # -0.0f
  sw t0, 0(s0)
  li t0, 0x3fc00000           # 1.5f
  sw t0, 4(s0)
  li t0, 0x7fc00000           # qNaN
  sw t0, 8(s0)
  li t0, 0xc0a00000           # -5.0f
  sw t0, 12(s0)
  vle32.v v2, (s0)

  li t0, 0x00000000           # +0.0f
  sw t0, 16(s0)
  li t0, 0x40200000           # 2.5f
  sw t0, 20(s0)
  li t0, 0x3f800000           # 1.0f
  sw t0, 24(s0)
  li t0, 0xff800000           # -Inf
  sw t0, 28(s0)
  addi s1, s0, 16
  vle32.v v3, (s1)
  flw f1, 4(s0)               # f1 = 1.5f

  # All FP compare opcodes (vv + vf) + fflags check (qNaN triggers NV on lt/le/gt/ge, not eq/ne).
  csrw fflags, x0
  vmfeq.vv v4, v2, v3
  vmfeq.vf v5, v2, f1
  vmfne.vv v6, v2, v3
  vmfne.vf v7, v2, f1
  csrr s2, fflags             # expect 0 for qNaN eq/ne
  vmflt.vv v8, v2, v3
  vmflt.vf v9, v2, f1
  vmfle.vv v10, v2, v3
  vmfle.vf v11, v2, f1
  vmfgt.vf v12, v2, f1
  vmfge.vf v13, v2, f1
  csrr s3, fflags             # expect NV bit set
  vsm.v v4, (s0);  lbu a0, 0(s0)
  vsm.v v5, (s0);  lbu a1, 0(s0)
  vsm.v v6, (s0);  lbu a2, 0(s0)
  vsm.v v8, (s0);  lbu a3, 0(s0)
  vsm.v v10, (s0); lbu a4, 0(s0)
  vsm.v v12, (s0); lbu a5, 0(s0)
  vsm.v v13, (s0); lbu a6, 0(s0)

  # 2. Full FP convert matrix: single-width, widening (e16->e32, e32->e64), narrowing (e32->e16, e64->e32).
  li t0, 0x3fc00000           # 1.5f
  sw t0, 0(s0)
  li t0, 0xc0200000           # -2.5f
  sw t0, 4(s0)
  li t0, 0x41280000           # 10.5f
  sw t0, 8(s0)
  li t0, 0x42c88000           # 100.25f
  sw t0, 12(s0)
  vle32.v v2, (s0)
  csrw fcsr, x0
  vfcvt.xu.f.v     v4, v2
  vfcvt.x.f.v      v5, v2
  vfcvt.rtz.xu.f.v v6, v2
  vfcvt.rtz.x.f.v  v7, v2
  vfcvt.f.xu.v     v8, v4
  vfcvt.f.x.v      v9, v5
  vse32.v v5, (s0); ld a0, 0(s0); ld a1, 8(s0)
  vse32.v v7, (s0); ld a2, 0(s0); ld a3, 8(s0)
  vse32.v v9, (s0); ld a4, 0(s0); ld a5, 8(s0)

  # Widening e32 -> e64 converts (dest even-aligned m2 in v10..v11, v12..v13, etc.)
  vfwcvt.xu.f.v     v10, v2
  vfwcvt.x.f.v      v12, v2
  vfwcvt.rtz.xu.f.v v14, v2
  vfwcvt.rtz.x.f.v  v16, v2
  vfwcvt.f.xu.v     v18, v4
  vfwcvt.f.x.v      v20, v5
  vfwcvt.f.f.v      v22, v2
  # Narrowing e64 -> e32 converts (source even-aligned m2)
  vfncvt.xu.f.w     v24, v22
  vfncvt.x.f.w      v25, v22
  vfncvt.rtz.xu.f.w v26, v22
  vfncvt.rtz.x.f.w  v27, v22
  vfncvt.f.xu.w     v28, v10
  vfncvt.f.x.w      v29, v12
  vfncvt.f.f.w      v30, v22
  vfncvt.rod.f.f.w  v31, v22
  vse32.v v25, (s0); ld a6, 0(s0)
  vse32.v v30, (s0); ld a7, 0(s0)
  vse32.v v31, (s0); ld s4, 0(s0)

  # Widening/narrowing between FP16 and FP32 (e16 m1)
  vsetivli x0, 4, e16, m1, ta, ma
  vfncvt.f.f.w      v6, v2    # e32 m2 (v2..v3) -> e16 m1
  vfncvt.rod.f.f.w  v7, v2
  vfwcvt.f.f.v      v10, v6   # e16 m1 -> e32 m2
  vfwcvt.x.f.v      v12, v6
  vfwcvt.xu.f.v     v14, v6
  vse16.v v6, (s0); ld s5, 0(s0)
  vse16.v v7, (s0); ld s6, 0(s0)

  # 3. Widening FP reductions: vfwredusum.vs & vfwredosum.vs at SEW=16 (FP16->FP32) and SEW=32 (FP32->FP64).
  # Disjoint registers for vs2 (v6), vs1 seed (v16), vd (v18), mask (v0).
  li t0, 0x0b                 # mask = 0b1011
  vmv.s.x v0, t0
  vsetivli x0, 4, e32, m1, ta, ma
  li t0, 0x3f800000           # 1.0f seed
  vmv.s.x v16, t0
  vsetivli x0, 4, e16, m1, ta, ma
  vfwredusum.vs v18, v6, v16
  vfwredosum.vs v19, v6, v16
  vfwredusum.vs v20, v6, v16, v0.t
  vfwredosum.vs v21, v6, v16, v0.t
  vsetivli x0, 1, e32, m1, ta, ma
  vfmv.f.s f2, v18
  vfmv.f.s f3, v19
  vfmv.f.s f4, v20
  vfmv.f.s f5, v21

  # SEW=32 -> FP64 widening reductions
  vsetivli x0, 4, e32, m1, ta, ma
  li t0, 0x3ff00000           # 1.0d high word
  slli t0, t0, 32
  vsetivli x0, 1, e64, m1, ta, ma
  vmv.s.x v16, t0
  vsetivli x0, 4, e32, m1, ta, ma
  vfwredusum.vs v18, v2, v16
  vfwredosum.vs v19, v2, v16
  vfwredusum.vs v20, v2, v16, v0.t
  vfwredosum.vs v21, v2, v16, v0.t
  vsetivli x0, 1, e64, m1, ta, ma
  vfmv.f.s f6, v18
  vfmv.f.s f7, v19
  vfmv.f.s f8, v20
  vfmv.f.s f9, v21
""",
    ]

    # 4. All 5 valid frm rounding modes (0=rne, 1=rtz, 2=rdn, 3=rup, 4=rmm).
    lines.append(
        """\
  vsetivli x0, 4, e32, m1, ta, ma
  li t0, 0x3f800000           # 1.0f
  sw t0, 0(s0)
  li t0, 0xbf800000           # -1.0f
  sw t0, 4(s0)
  li t0, 0x3fc00000           # 1.5f
  sw t0, 8(s0)
  li t0, 0xbfc00000           # -1.5f
  sw t0, 12(s0)
  vle32.v v2, (s0)
  li t0, 0x33800000           # 2^-24 (inexact when added to 1.0f)
  sw t0, 16(s0)
  li t0, 0xb3800000           # -2^-24
  sw t0, 20(s0)
  li t0, 0x3eaaaaab           # ~1/3
  sw t0, 24(s0)
  li t0, 0xbeaaaaab           # ~-1/3
  sw t0, 28(s0)
  addi s1, s0, 16
  vle32.v v3, (s1)
"""
    )
    for frm in range(5):
        lines.append(
            f"""\
  li t0, {frm}
  csrw frm, t0
  csrw fflags, x0
  vfadd.vv  v4, v2, v3
  vfmul.vv  v5, v2, v3
  vmv.v.v   v6, v2
  vfmacc.vv v6, v2, v3
  vfcvt.x.f.v v7, v2
  csrr s7, fflags
  vse32.v v4, (s0); ld a0, 0(s0); ld a1, 8(s0)
  vse32.v v5, (s0); ld a2, 0(s0); ld a3, 8(s0)
  vse32.v v6, (s0); ld a4, 0(s0); ld a5, 8(s0)
  vse32.v v7, (s0); ld a6, 0(s0); ld a7, 8(s0)
"""
        )

    # 5. Zvfbfmin (special values + ties across frm) and Zvfbfwma (vfwmaccbf16.vv / .vf).
    lines.append(
        """\
  csrw fcsr, x0
  vsetivli x0, 4, e32, m1, ta, ma
  li t0, 0x3fc08000           # BF16 tie-to-even boundary
  sw t0, 0(s0)
  li t0, 0xc0208000           # negative BF16 tie
  sw t0, 4(s0)
  li t0, 0x00400000           # FP32 subnormal-near BF16 normal
  sw t0, 8(s0)
  li t0, 0x7f800000           # +Inf
  sw t0, 12(s0)
  vle32.v v4, (s0)
  li t0, 0x3f800000           # 1.0f
  sw t0, 16(s0)
  li t0, 0x40000000           # 2.0f
  sw t0, 20(s0)
  li t0, 0xbf000000           # -0.5f
  sw t0, 24(s0)
  li t0, 0x40400000           # 3.0f
  sw t0, 28(s0)
  addi s1, s0, 16
  vle32.v v6, (s1)

  vsetivli x0, 4, e16, m1, ta, ma
  vfncvtbf16.f.f.w v20, v4    # FP32 -> BF16 (even source v4..v5)
  vfncvtbf16.f.f.w v21, v6    # FP32 -> BF16 (even source v6..v7)
  vfwcvtbf16.f.f.v v22, v20   # BF16 -> FP32 (even dest v22..v23)
  vse16.v v20, (s0); ld s8, 0(s0)
  vsetivli x0, 4, e32, m2, ta, ma
  vse32.v v22, (s0); ld s9, 0(s0); ld s10, 8(s0)

  # Zvfbfwma: vfwmaccbf16.vv and vfwmaccbf16.vf with local trap guard so both
  # Zvfbfwma-enabled and Zvfbfwma-disabled configs stay exact against Spike.
  li t0, 0x4000               # BF16 2.0
  sh t0, 32(s0)
  flh f1, 32(s0)              # NaN-boxed 16-bit scalar in f1
  la t0, bf16_wma_trap
  csrw mtvec, t0
  li t5, 0
  vsetivli x0, 4, e16, m1, ta, ma
  vfwmaccbf16.vv v22, v21, v20
  vfwmaccbf16.vf v22, f1, v20
  la t0, halt
  csrw mtvec, t0
  mv s11, t5
  vsetivli x0, 4, e32, m2, ta, ma
  vse32.v v22, (s0)
  ld a0, 0(s0)
  ld a1, 8(s0)
  csrr a2, fflags
  ecall

bf16_wma_trap:
  csrr t5, mcause
  csrr t6, mepc
  addi t6, t6, 4
  csrw mepc, t6
  mret
"""
    )
    return assemble_rvv("".join(lines))


def build_rvv_gather16_seg_lsu() -> bytes:
    """vrgatherei16.vv across SEW/LMUL and Segment LSU nf=3..8 (unit, strided, indexed)."""
    lines = [
        PROLOGUE,
        """\
  li s0, 0x80010000
  li s1, 0x80012000

  # -------------------------------------------------------------------------
  # Part A: vrgatherei16.vv across SEW=8/16/32/64 and LMUL=mf2..m8.
  # Pre-fill 16-bit index table at s1: reverse & out-of-range (>= VLMAX -> 0).
  # -------------------------------------------------------------------------
  li t0, 32
  vsetvli x0, t0, e16, m4, ta, ma
  vid.v v4
  li t0, 31
  vrsub.vx v4, v4, t0         # [31, 30, ..., 0] (mix of in-range and OOB depending on VLMAX)
  vse16.v v4, (s1)
  li t0, 0x0001
  sh t0, 0(s1)
  li t0, 0x0000
  sh t0, 2(s1)
  li t0, 0x0003
  sh t0, 4(s1)
  li t0, 0x00ff               # out-of-range index -> must produce 0!
  sh t0, 6(s1)
  li t0, 0x0002
  sh t0, 8(s1)
  li t0, 0x0007
  sh t0, 10(s1)
  li t0, 0x0005
  sh t0, 12(s1)
  li t0, 0x0004
  sh t0, 14(s1)

  # Mask v0 = 0x5a5a for masked vrgatherei16 checks
  li t0, 0x5a5a
  vsetivli x0, 1, e16, m1, ta, ma
  vmv.s.x v0, t0
""",
    ]

    # (sew, lmul, vl, idx_lmul, src_reg, idx_reg, dst_reg)
    gather_cases = [
        (8, "mf2", 8, "m1", 4, 6, 8),
        (8, "m1", 16, "m2", 4, 8, 12),
        (8, "m2", 32, "m4", 4, 8, 16),
        (16, "m1", 8, "m1", 4, 6, 8),
        (16, "m2", 16, "m2", 4, 8, 12),
        (32, "m1", 4, "mf2", 4, 6, 8),
        (32, "m2", 8, "m1", 4, 6, 8),
        (32, "m4", 16, "m2", 4, 8, 12),
        (64, "m1", 2, "mf4", 4, 6, 8),
        (64, "m2", 4, "mf2", 4, 6, 8),
        (64, "m4", 8, "m1", 4, 8, 12),
        (64, "m8", 16, "m2", 8, 2, 16),
    ]
    for sew, lmul, vl, idx_lmul, src_r, idx_r, dst_r in gather_cases:
        nbytes = (vl * sew) // 8
        last_off = max(0, nbytes - 8)
        lines.append(
            f"""\
  li t0, {vl}
  vsetvli x0, t0, e16, {idx_lmul}, ta, ma
  vle16.v v{idx_r}, (s1)
  vsetvli x0, t0, e{sew}, {lmul}, tu, mu
  vid.v v{src_r}
  vadd.vi v{src_r}, v{src_r}, 11
  vmv.v.i v{dst_r}, 15
  vrgatherei16.vv v{dst_r}, v{src_r}, v{idx_r}
  vse{sew}.v v{dst_r}, (s0)
  ld a0, 0(s0)
  ld a1, {last_off}(s0)
  # Masked vrgatherei16 with tu, mu
  vmv.v.i v{dst_r}, 7
  vrgatherei16.vv v{dst_r}, v{src_r}, v{idx_r}, v0.t
  vse{sew}.v v{dst_r}, (s0)
  ld a2, 0(s0)
  ld a3, {last_off}(s0)
"""
        )

    # -------------------------------------------------------------------------
    # Part B: Segment LSU nf=3..8 across unit-stride, strided, indexed (unord/ord) + FOF.
    # -------------------------------------------------------------------------
    # Populate distinct data in v8..v15 (e32 m1) and byte-offset indices in v2.
    lines.append(
        """\
  vsetivli x0, 4, e32, m1, ta, ma
  vid.v v8
  vadd.vi v9,  v8, 10
  vadd.vi v10, v9, 10
  vadd.vi v11, v10, 10
  vadd.vi v12, v11, 10
  vadd.vi v13, v12, 10
  vadd.vi v14, v13, 10
  vadd.vi v15, v14, 10
"""
    )

    # Unit-stride segment round-trips nf=3..8 (plus m2 for nf=3,4 and masked nf=3,8 + FOF nf=4)
    unit_segs = [
        (3, 32, "m1", 4),
        (4, 32, "m1", 4),
        (5, 16, "m1", 8),
        (6, 16, "m1", 8),
        (7, 8, "m1", 16),
        (8, 32, "m1", 4),
        (8, 64, "m1", 2),
        (3, 16, "m2", 16),
        (4, 8, "m2", 32),
    ]
    for nf, sew, lmul, vl in unit_segs:
        emul_regs = 2 if lmul == "m2" else 1
        src_base = 8
        dst_base = 16 if (16 + nf * emul_regs <= 32) else 20
        lines.append(
            f"""\
  li t0, {vl}
  vsetvli x0, t0, e{sew}, {lmul}, ta, ma
  vsseg{nf}e{sew}.v v{src_base}, (s0)
  vlseg{nf}e{sew}.v v{dst_base}, (s0)
  vse{sew}.v v{dst_base}, (s1)
  ld a0, 0(s1)
  vse{sew}.v v{dst_base + (nf - 1) * emul_regs}, (s1)
  ld a1, 0(s1)
"""
        )

    # Masked unit-stride segment nf=3 & nf=8 + fault-only-first vlseg4e32ff.v
    lines.append(
        """\
  vsetivli x0, 4, e32, m1, tu, mu
  li t0, 0x05
  vmv.s.x v0, t0
  vsseg3e32.v v8, (s0), v0.t
  vmv.v.i v16, 0
  vmv.v.i v17, 0
  vmv.v.i v18, 0
  vlseg3e32.v v16, (s0), v0.t
  vse32.v v16, (s1); ld a2, 0(s1); ld a3, 8(s1)
  vse32.v v18, (s1); ld a4, 0(s1); ld a5, 8(s1)
  vsseg8e32.v v8, (s0), v0.t
  vlseg8e32.v v16, (s0), v0.t
  vse32.v v23, (s1); ld a6, 0(s1); ld a7, 8(s1)
  vsseg4e32.v v8, (s0)
  vlseg4e32ff.v v16, (s0)
  csrr s2, vl
  vse32.v v19, (s1); ld s3, 0(s1); ld s4, 8(s1)
"""
    )

    # Strided segment round-trips nf=3..8 (positive & negative stride)
    strided_segs = [
        (3, 32, 4, 16),
        (4, 16, 8, 16),
        (5, 16, 8, 16),
        (6, 8, 16, 8),
        (7, 8, 16, 16),
        (8, 32, 4, 64),
    ]
    for nf, sew, vl, stride in strided_segs:
        lines.append(
            f"""\
  vsetivli x0, {vl}, e{sew}, m1, ta, ma
  li t0, {stride}
  vssseg{nf}e{sew}.v v8, (s0), t0
  vlsseg{nf}e{sew}.v v16, (s0), t0
  vse{sew}.v v16, (s1); ld a0, 0(s1)
  vse{sew}.v v{16 + nf - 1}, (s1); ld a1, 0(s1)
"""
        )
    # Negative-stride segment load (nf=3, stride=-16)
    lines.append(
        """\
  vsetivli x0, 4, e32, m1, ta, ma
  li t0, 16
  vssseg3e32.v v8, (s0), t0
  addi t1, s0, 48
  li t2, -16
  vlsseg3e32.v v16, (t1), t2
  vse32.v v16, (s1); ld s5, 0(s1); ld s6, 8(s1)
  vse32.v v18, (s1); ld s7, 0(s1); ld s8, 8(s1)
"""
    )

    # Indexed segment round-trips nf=3..8 (unordered for odd nf, ordered for even nf)
    # Use disjoint non-overlapping per-element byte offsets in v2 without index width overflow.
    indexed_segs = [
        (3, 32, 4, "ux", 5),
        (4, 32, 4, "ox", 5),
        (5, 16, 8, "ux", 4),
        (6, 16, 8, "ox", 4),
        (7, 8, 16, "ux", 3),
        (8, 32, 4, "ox", 5),
    ]
    for nf, sew, vl, kind, sh in indexed_segs:
        lines.append(
            f"""\
  vsetivli x0, {vl}, e{sew}, m1, ta, ma
  vid.v v2
  li t0, {vl - 1}
  vrsub.vx v2, v2, t0
  vsll.vi v2, v2, {sh}        # byte offsets (vl-1-i) << {sh}
  vs{kind}seg{nf}ei{sew}.v v8, (s0), v2
  vl{kind}seg{nf}ei{sew}.v v16, (s0), v2
  vse{sew}.v v16, (s1); ld a0, 0(s1)
  vse{sew}.v v{16 + nf - 1}, (s1); ld a1, 0(s1)
"""
        )

    lines.append("  ecall\n")
    return assemble_rvv("".join(lines))


def build_rvv_illegal_decode_matrix() -> bytes:
    """Illegal vector decode matrix: reserved vtype, vill=1, masked vd==v0, EMUL OOR, nf*EMUL>8."""
    # Pre-encode illegal instructions as raw .word literals so GAS does not reject them.
    w_vadd_mask_v0 = _opv(0x00, 0, 2, 3, 0, 0)         # vadd.vv v0, v2, v3, v0.t
    w_vadc_v0 = _opv(0x10, 0, 2, 3, 0, 0)              # vadc.vvm v0, v2, v3, v0
    w_vsbc_v0 = _opv(0x12, 0, 2, 3, 0, 0)              # vsbc.vvm v0, v2, v3, v0
    w_vfadd_mask_v0 = _opv(0x00, 0, 2, 3, 1, 0)        # vfadd.vv v0, v2, v3, v0.t
    w_vslideup_mask_v0 = _opv(0x0E, 0, 2, 1, 3, 0)     # vslideup.vi v0, v2, 1, v0.t
    w_vrgather_mask_v0 = _opv(0x0C, 0, 2, 3, 0, 0)     # vrgather.vv v0, v2, v3, v0.t
    w_vle32_mask_v0 = _vlsu(False, 1, 0, 0, 0, 0, 8, 6, 0)  # vle32.v v0, (s0), v0.t

    # EMUL out-of-range & widening/narrowing at m8 & misaligned reg groups
    w_vle16_v8 = _vlsu(False, 1, 0, 0, 1, 0, 8, 5, 8)  # vle16.v v8, (s0)
    w_vle32_v8 = _vlsu(False, 1, 0, 0, 1, 0, 8, 6, 8)  # vle32.v v8, (s0)
    w_vwadd_m8 = _opv(0x31, 1, 16, 24, 2, 8)           # vwadd.vv v8, v16, v24 (at m8)
    w_vfwadd_m8 = _opv(0x30, 1, 16, 24, 1, 8)          # vfwadd.vv v8, v16, v24 (at m8)
    w_vnsrl_m8 = _opv(0x2C, 1, 16, 1, 3, 8)            # vnsrl.wi v8, v16, 1 (at m8)
    w_vfncvt_m8 = _opv(0x12, 1, 16, 0x14, 1, 8)        # vfncvt.f.f.w v8, v16 (at m8)
    w_vrg16_m8 = _opv(0x0E, 1, 16, 24, 0, 8)           # vrgatherei16.vv v8, v16, v24 (at e8, m8)
    w_vzext_vf8 = _opv(0x12, 1, 2, 2, 2, 4)            # vzext.vf8 v4, v2 (illegal at e8/e16)
    w_vadd_mis_m2 = _opv(0x00, 1, 2, 4, 0, 3)          # vadd.vv v3, v2, v4 (odd vd at m2)
    w_vadd_mis_m4 = _opv(0x00, 1, 4, 8, 0, 6)          # vadd.vv v6, v4, v8 (unaligned at m4)
    w_vadd_mis_m8 = _opv(0x00, 1, 8, 16, 0, 4)         # vadd.vv v4, v8, v16 (unaligned at m8)

    # nf * EMUL > 8, vd wrap > 32, and mew = 1 reserved bit
    w_vlseg5_e32_v8 = _vlsu(False, 5, 0, 0, 1, 0, 8, 6, 8)     # vlseg5e32.v v8, (s0)
    w_vsseg6_e32_v8 = _vlsu(True, 6, 0, 0, 1, 0, 8, 6, 8)      # vsseg6e32.v v8, (s0)
    w_vlseg3_e32_v8 = _vlsu(False, 3, 0, 0, 1, 0, 8, 6, 8)     # vlseg3e32.v v8, (s0)
    w_vlseg2_e32_v8 = _vlsu(False, 2, 0, 0, 1, 0, 8, 6, 8)     # vlseg2e32.v v8, (s0)
    w_vlsseg5_e32 = _vlsu(False, 5, 0, 2, 1, 5, 8, 6, 8)       # vlsseg5e32.v v8, (s0), t0
    w_vluxseg3_ei32 = _vlsu(False, 3, 0, 1, 1, 4, 8, 6, 8)     # vluxseg3ei32.v v8, (s0), v4
    w_vlseg4_wrap_v30 = _vlsu(False, 4, 0, 0, 1, 0, 8, 6, 30)  # vlseg4e32.v v30, (s0)
    w_vle32_mew1 = _vlsu(False, 1, 1, 0, 1, 0, 8, 6, 2)        # vle32.v with mew=1

    asm = PROLOGUE + f"""\
  li s0, 0x80010000
  li s1, 0                    # total illegal trap counter
  li s2, 0                    # last mcause
  li s3, 0                    # rolling trap-count checksum
  la t0, ill_handler
  csrw mtvec, t0

  # 1. Reserved vtype encodings via vsetvl -> MUST set vill=1, vl=0 without trapping!
  li t1, 4
  li t0, 0x04                 # reserved vlmul = 4
  vsetvl a0, t1, t0; csrr a1, vtype
  li t0, 0x20                 # reserved vsew = 4
  vsetvl a2, t1, t0; csrr a3, vtype
  li t0, 0x38                 # reserved vsew = 7
  vsetvl a4, t1, t0; csrr a5, vtype
  li t0, 0x100                # reserved bit 8 set
  vsetvl a6, t1, t0; csrr a7, vtype
  # Illegal fractional LMUL where SEW/LMUL > ELEN=64: (e16,mf8), (e32,mf8/mf4), (e64,mf8/mf4/mf2)
  li t0, 0x0d; vsetvl a0, t1, t0; csrr a1, vtype
  li t0, 0x15; vsetvl a2, t1, t0; csrr a3, vtype
  li t0, 0x16; vsetvl a4, t1, t0; csrr a5, vtype
  li t0, 0x1d; vsetvl a6, t1, t0; csrr a7, vtype
  li t0, 0x1e; vsetvl a0, t1, t0; csrr a1, vtype
  li t0, 0x1f; vsetvl a2, t1, t0; csrr a3, vtype
  # keep-VL mode preserving VLMAX (e32,m1 -> e16,mf2: VLMAX stays 4) -> legal, keeps vl=4
  vsetivli x0, 4, e32, m1, ta, ma
  vsetvli  x0, x0, e16, mf2, ta, ma
  csrr a4, vl
  csrr a5, vtype
  # Re-enter mandatory vill=1 (reserved vlmul=4) before Section 2 traps
  li t0, 0x04
  vsetvl x0, t1, t0
  mv s4, s1                   # expect 0 traps so far

  # 2. vill=1 traps across Int, FP, Perm, LSU vs legal whole-register load/store.
  # vtype currently has vill=1!
  vadd.vv v2, v2, v3          # trap #1
  vfadd.vv v2, v2, v3         # trap #2
  vslideup.vi v4, v2, 1       # trap #3
  vmand.mm v3, v1, v2         # trap #4
  vle32.v v2, (s0)            # trap #5
  vse32.v v2, (s0)            # trap #6
  vlm.v v0, (s0)              # trap #7
  mv s5, s1                   # expect 7
  # Whole-register load/store MUST remain legal on vill=1 (no trap!)
  vl1re8.v v2, (s0)
  vs1r.v v2, (s0)
  mv s6, s1                   # expect still 7

  # 3. Masked vd == v0 overlap traps vs legal mask-dest vmseq.vv v0, v2, v3, v0.t.
  vsetivli x0, 4, e32, m1, ta, ma
  {w_vadd_mask_v0}            # trap #8
  {w_vadc_v0}                 # trap #9
  {w_vsbc_v0}                 # trap #10
  {w_vfadd_mask_v0}           # trap #11
  {w_vslideup_mask_v0}        # trap #12
  {w_vrgather_mask_v0}        # trap #13
  {w_vle32_mask_v0}           # trap #14
  vsetivli x0, 8, e32, m2, ta, ma
  {w_vadd_mask_v0}            # trap #15 (LMUL=2 vd=v0 overlaps v0)
  mv s7, s1                   # expect 15
  # Positive control: mask-dest writing v0 under v0.t IS legal at m1!
  vsetivli x0, 4, e32, m1, ta, ma
  vmseq.vv v0, v2, v3, v0.t
  mv s8, s1                   # expect still 15

  # 4. EMUL out-of-range, widening/narrowing at m8, vzext OOR, misaligned reg groups, frm=5.
  vsetivli x0, 8, e8, m8, ta, ma
  {w_vle16_v8}                # trap #16 (EMUL=16)
  {w_vrg16_m8}                # trap #17 (index EMUL=16)
  vsetivli x0, 8, e8, m4, ta, ma
  {w_vle32_v8}                # trap #18 (EMUL=16)
  vsetivli x0, 8, e16, m8, ta, ma
  {w_vle32_v8}                # trap #19 (EMUL=16)
  {w_vwadd_m8}                # trap #20 (2*LMUL=16)
  {w_vfwadd_m8}               # trap #21 (2*LMUL=16)
  {w_vnsrl_m8}                # trap #22 (2*LMUL=16)
  {w_vfncvt_m8}               # trap #23 (2*LMUL=16)
  vsetivli x0, 4, e8, m1, ta, ma
  {w_vzext_vf8}               # trap #24 (EEW=1 < 8)
  vsetivli x0, 4, e16, m1, ta, ma
  {w_vzext_vf8}               # trap #25 (EEW=2 < 8)
  vsetivli x0, 8, e32, m2, ta, ma
  {w_vadd_mis_m2}             # trap #26 (odd vd at m2)
  vsetivli x0, 16, e32, m4, ta, ma
  {w_vadd_mis_m4}             # trap #27 (unaligned vd at m4)
  vsetivli x0, 16, e32, m8, ta, ma
  {w_vadd_mis_m8}             # trap #28 (unaligned vd at m8)
  vsetivli x0, 4, e32, m1, ta, ma
  li t0, 5
  csrw frm, t0
  vfadd.vv v4, v2, v3         # trap #29 (reserved frm=5)
  csrw frm, x0
  mv s9, s1                   # expect 29

  # 5. nf * EMUL > 8 traps, vd + nf * EMUL > 32 wrap trap, and mew = 1 trap.
  li t0, 16
  vsetivli x0, 8, e32, m2, ta, ma
  {w_vlseg5_e32_v8}           # trap #30 (5 * 2 = 10 > 8)
  {w_vsseg6_e32_v8}           # trap #31 (6 * 2 = 12 > 8)
  {w_vlsseg5_e32}             # trap #32 (strided 5 * 2 = 10 > 8)
  vsetivli x0, 16, e32, m4, ta, ma
  {w_vlseg3_e32_v8}           # trap #33 (3 * 4 = 12 > 8)
  {w_vluxseg3_ei32}           # trap #34 (indexed 3 * 4 = 12 > 8)
  vsetivli x0, 16, e32, m8, ta, ma
  {w_vlseg2_e32_v8}           # trap #35 (2 * 8 = 16 > 8)
  vsetivli x0, 4, e16, m1, ta, ma
  {w_vlseg5_e32_v8}           # trap #36 (EEW=32 -> EMUL=2, 5 * 2 = 10 > 8)
  vsetivli x0, 4, e32, m1, ta, ma
  {w_vlseg4_wrap_v30}         # trap #37 (vd=30 + 4 = 34 > 32)
  {w_vle32_mew1}              # trap #38 (reserved mew=1)
  mv s10, s1                  # expect 38
  mv s11, s3

  la t0, halt
  csrw mtvec, t0
  ecall

ill_handler:
  csrr s2, mcause
  addi s1, s1, 1
  slli t5, s3, 3
  xor  s3, t5, s2
  csrr t6, mepc
  addi t6, t6, 4
  csrw mepc, t6
  mret
"""
    return assemble_rvv(asm)


def build_rvv_h_gstage_vstart() -> bytes:
    """Two-stage H-ext (Sv48 vsatp + Sv48x4 hgatp) G-stage mid-vector faults: vstart>0, scause/mcause 21/23, htval/mtval2, restart."""
    # Address map (distinct GVA != GPA != SPA):
    #   Code: GVA 0x80000000..0x80003fff -> GPA 0x80000000..0x80003fff -> SPA 0x80000000..0x80003fff
    #   Data: GVA 0x0005_X000 -> GPA 0x0001_X000 -> SPA 0x8001_X000 (X in 0..9):
    #     X=0 mapped, X=1 unmapped -> HS Load GPF (scause=21, htval=0x4400, vstart=2) -> fix & restart
    #     X=2 mapped, X=3 unmapped -> HS Store GPF (scause=23, htval=0x4c00, vstart=2) -> fix & restart
    #     X=4 mapped, X=5 unmapped -> vle32ff.v truncates vl=2, no trap
    #     X=6 mapped, X=7 unmapped -> M Load GPF (mcause=21, mtval2=0x5c00, vstart=2) -> fix & restart
    #     X=8 mapped, X=9 unmapped -> M Store GPF (mcause=23, mtval2=0x6400, vstart=2) -> fix & restart
    #   G-stage tables (Sv48x4, VMID=3):
    #     0x80040000..0x80043fff: G_L3 root (16 KiB aligned)
    #     0x80044000: G_L2
    #     0x80045000: G_L1_lo  (GPA 0x0000_0000..0x001f_ffff)
    #     0x80046000: G_L0_lo  (GPA 0x0001_0000..0x0002_ffff)
    #     0x80047000: G_L1_hi  (GPA 0x8000_0000..0x801f_ffff)
    #     0x80048000: G_L0_hi  (GPA 0x8000_0000..0x8000_3fff)
    #   VS-stage tables (Sv48, ASID=1) at GPA 0x0002_0000..0x0002_5fff -> SPA 0x8002_0000..0x8002_5fff:
    #     0x80020000: VS_L3
    #     0x80021000: VS_L2
    #     0x80022000: VS_L1_code
    #     0x80023000: VS_L0_code
    #     0x80024000: VS_L1_data
    #     0x80025000: VS_L0_data
    asm = PROLOGUE + """\
  # PROLOGUE already initialized mstateen0 (0x30c) = 0xfe000000_00000000 in t0.
  csrw 0x60c, t0              # hstateen0 = 0xfe000000_00000000

  # Configure PMP0 NAPOT covering all 48-bit physical space (R|W|X) for HS/VS-mode.
  li t0, (1 << 46) - 1
  csrw pmpaddr0, t0
  li t0, 0x1f
  csrw pmpcfg0, t0

  # Pre-populate physical source data across cross-page boundaries (X=0->1, X=4->5, X=6->7).
  li s0, 0x80010ff8
  li t0, 0x10100001; sw t0, 0(s0)
  li t0, 0x10100002; sw t0, 4(s0)
  li t0, 0x10100003; sw t0, 8(s0)
  li t0, 0x10100004; sw t0, 12(s0)

  li s0, 0x80014ff8
  li t0, 0x40400001; sw t0, 0(s0)
  li t0, 0x40400002; sw t0, 4(s0)
  li t0, 0x40400003; sw t0, 8(s0)
  li t0, 0x40400004; sw t0, 12(s0)

  li s0, 0x80016ff8
  li t0, 0x60600001; sw t0, 0(s0)
  li t0, 0x60600002; sw t0, 4(s0)
  li t0, 0x60600003; sw t0, 8(s0)
  li t0, 0x60600004; sw t0, 12(s0)

  # Zero page-table memory: 0x80020000..0x80025fff (VS) and 0x80040000..0x80048fff (G).
  vsetivli x0, 4, e32, m1, ta, ma
  vmv.v.i v0, 0
  li t0, 0x80020000
  li t1, 0x80026000
zero_vs_pt:
  vse32.v v0, (t0)
  addi t0, t0, 16
  bltu t0, t1, zero_vs_pt
  li t0, 0x80040000
  li t1, 0x80049000
zero_g_pt:
  vse32.v v0, (t0)
  addi t0, t0, 16
  bltu t0, t1, zero_g_pt

  # Build G-stage Sv48x4 page tables (root at 0x80040000).
  li t0, 0x80040000
  li t1, ((0x80044000 >> 12) << 10) | 1
  sd t1, 0(t0)                # G_L3[0] -> G_L2
  li t0, 0x80044000
  li t1, ((0x80045000 >> 12) << 10) | 1
  sd t1, 0(t0)                # G_L2[0] -> G_L1_lo
  li t1, ((0x80047000 >> 12) << 10) | 1
  sd t1, 16(t0)               # G_L2[2] -> G_L1_hi (0x80000000)
  li t0, 0x80045000
  li t1, ((0x80046000 >> 12) << 10) | 1
  sd t1, 0(t0)                # G_L1_lo[0] -> G_L0_lo
  li t0, 0x80047000
  li t1, ((0x80048000 >> 12) << 10) | 1
  sd t1, 0(t0)                # G_L1_hi[0] -> G_L0_hi

  # G_L0_hi[0..3]: GPA 0x80000000..0x80003fff -> SPA 0x80000000..0x80003fff (RWXUAD = 0xdf)
  li t0, 0x80048000
  li t1, 0x80000
  li t2, 4
map_g_code:
  slli t3, t1, 10
  ori  t3, t3, 0xdf
  sd   t3, 0(t0)
  addi t0, t0, 8
  addi t1, t1, 1
  addi t2, t2, -1
  bne  t2, x0, map_g_code

  # G_L0_lo: map even data pages 0x10, 0x12, 0x14, 0x16, 0x18 (RWUAD = 0xd7);
  # leave odd pages 0x11, 0x13, 0x15, 0x17, 0x19 UNMAPPED (0) initially!
  li t0, 0x80046000 + (0x10 * 8)
  li t1, ((0x80010000 >> 12) << 10) | 0xd7; sd t1, 0(t0)
  li t1, ((0x80012000 >> 12) << 10) | 0xd7; sd t1, 16(t0)
  li t1, ((0x80014000 >> 12) << 10) | 0xd7; sd t1, 32(t0)
  li t1, ((0x80016000 >> 12) << 10) | 0xd7; sd t1, 48(t0)
  li t1, ((0x80018000 >> 12) << 10) | 0xd7; sd t1, 64(t0)

  # G_L0_lo[0x20..0x25]: VS page-table pages GPA 0x20000..0x25000 -> SPA 0x80020000..0x80025000 (RWUAD = 0xd7)
  li t0, 0x80046000 + (0x20 * 8)
  li t1, 0x80020
  li t2, 6
map_g_vspt:
  slli t3, t1, 10
  ori  t3, t3, 0xd7
  sd   t3, 0(t0)
  addi t0, t0, 8
  addi t1, t1, 1
  addi t2, t2, -1
  bne  t2, x0, map_g_vspt

  # Build VS-stage Sv48 page tables (root at GPA 0x20000 / SPA 0x80020000).
  li t0, 0x80020000
  li t1, ((0x21000 >> 12) << 10) | 1
  sd t1, 0(t0)                # VS_L3[0] -> VS_L2 (GPA 0x21000)
  li t0, 0x80021000
  li t1, ((0x24000 >> 12) << 10) | 1
  sd t1, 0(t0)                # VS_L2[0] -> VS_L1_data (GPA 0x24000)
  li t1, ((0x22000 >> 12) << 10) | 1
  sd t1, 16(t0)               # VS_L2[2] -> VS_L1_code (GPA 0x22000)
  li t0, 0x80022000
  li t1, ((0x23000 >> 12) << 10) | 1
  sd t1, 0(t0)                # VS_L1_code[0] -> VS_L0_code (GPA 0x23000)
  li t0, 0x80024000
  li t1, ((0x25000 >> 12) << 10) | 1
  sd t1, 0(t0)                # VS_L1_data[0] -> VS_L0_data (GPA 0x25000)

  # VS_L0_code[0..3]: GVA 0x80000000..0x80003fff -> GPA 0x80000000..0x80003fff (RWXAD = 0xcf)
  li t0, 0x80023000
  li t1, 0x80000
  li t2, 4
map_vs_code:
  slli t3, t1, 10
  ori  t3, t3, 0xcf
  sd   t3, 0(t0)
  addi t0, t0, 8
  addi t1, t1, 1
  addi t2, t2, -1
  bne  t2, x0, map_vs_code

  # VS_L0_data[0x50..0x59]: ALL 10 pages valid RW in VS-stage (GVA 0x50000+X -> GPA 0x10000+X, RWAD = 0xc7)
  li t0, 0x80025000 + (0x50 * 8)
  li t1, 0x10
  li t2, 10
map_vs_data:
  slli t3, t1, 10
  ori  t3, t3, 0xc7
  sd   t3, 0(t0)
  addi t0, t0, 8
  addi t1, t1, 1
  addi t2, t2, -1
  bne  t2, x0, map_vs_data

  # Configure trap handlers: delegate Load/Store GPF (21, 23) to HS-mode first;
  # keep VS-ecall (10) in M-mode for phase transition & clean exit.
  la t0, m_gpf_handler
  csrw mtvec, t0
  la t0, hs_gpf_handler
  csrw stvec, t0
  li t0, (1 << 21) | (1 << 23)
  csrw medeleg, t0
  csrw hedeleg, zero

  # Program hgatp (Sv48x4, VMID=3, ppn=0x80040) and vsatp (Sv48, ASID=1, ppn=0x20).
  li t0, (9 << 60) | (3 << 44) | (0x80040000 >> 12)
  csrw hgatp, t0
  li t0, (9 << 60) | (1 << 44) | (0x20000 >> 12)
  csrw vsatp, t0
  hfence.gvma
  hfence.vvma

  # Enable VS=Initial & FS=Initial in vsstatus and mstatus; enter VS-mode (MPP=S, MPV=1).
  li t0, (1 << 9) | (1 << 13)
  csrw vsstatus, t0
  li t0, (1 << 9) | (1 << 13) | (1 << 11) | (1 << 39)
  csrw mstatus, t0
  la t0, vs_gstage_entry
  csrw mepc, t0
  mret

# HS-mode G-stage fault handler (handles scause=21 Load GPF and scause=23 Store GPF).
hs_gpf_handler:
  csrr a0, scause
  csrr a1, stval
  csrr a2, htval
  csrr a3, vstart             # MUST be 2!
  csrr a4, hstatus            # GVA bit (bit 6) MUST be 1!
  # Map faulting GPA page (vpn0 = htval >> 10) to SPA (0x80000 + vpn0) in G_L0_lo (0x80046000).
  srli t0, a2, 10
  andi t0, t0, 0x1ff
  slli t1, t0, 3
  li   t2, 0x80046000
  add  t2, t2, t1
  li   t3, 0x80000
  add  t3, t3, t0
  slli t3, t3, 10
  ori  t3, t3, 0xd7           # RWUAD
  sd   t3, 0(t2)
  hfence.gvma
  sret

# M-mode handler: handles VS-ecall (cause 10) and undelegated M-mode GPF (mcause=21, 23).
m_gpf_handler:
  csrr a0, mcause
  li   t0, 10
  beq  a0, t0, m_vs_ecall
  csrr a1, mtval
  csrr a2, mtval2
  csrr a3, vstart             # MUST be 2!
  csrr a4, mstatus            # GVA bit (bit 38) MUST be 1!
  srli t0, a2, 10
  andi t0, t0, 0x1ff
  slli t1, t0, 3
  li   t2, 0x80046000
  add  t2, t2, t1
  li   t3, 0x80000
  add  t3, t3, t0
  slli t3, t3, 10
  ori  t3, t3, 0xd7           # RWUAD
  sd   t3, 0(t2)
  hfence.gvma
  mret

m_vs_ecall:
  beqz a7, m_gstage_exit
  # a7 == 1: clear medeleg so subsequent G-stage faults trap directly to M-mode (mcause=21/23)!
  csrw medeleg, zero
  csrr t0, mepc
  addi t0, t0, 4
  csrw mepc, t0
  mret

m_gstage_exit:
  la t0, halt
  csrw mtvec, t0
  ebreak                      # terminal cause = 3

vs_gstage_entry:
  li s1, 0x00050000           # mapped scratch in GVA (GPA 0x10000 -> SPA 0x80010000)

  # 1. Fault-only-first vle32ff.v across mapped GPA 0x14ff8 -> unmapped GPA 0x15000:
  # MUST NOT trap; truncates vl from 4 to 2 and leaves vstart == 0!
  li s0, 0x00054ff8
  vsetivli x0, 4, e32, m1, ta, ma
  vle32ff.v v1, (s0)
  csrr s2, vl                 # expect 2
  csrr s3, vstart             # expect 0
  vse32.v v1, (s1)
  ld s4, 0(s1)                # expect 0x40400002_40400001

  # 2. HS-delegated Load GPF (scause=21, htval=0x4400, vstart=2) + clean restart on vle32.v!
  li s0, 0x00050ff8
  vsetivli x0, 4, e32, m1, ta, ma
  vmv.v.i v2, 0
  vle32.v v2, (s0)            # traps scause=21 at elem 2 -> HS maps GPA 0x11000 -> restarts at vstart=2
  csrr s5, vstart             # expect 0 after completion
  vse32.v v2, (s1)
  ld s6, 0(s1)                # expect 0x10100002_10100001
  ld s7, 8(s1)                # expect 0x10100004_10100003

  # 3. HS-delegated Store GPF (scause=23, htval=0x4c00, vstart=2) + clean restart on vse32.v!
  li s0, 0x00052ff8
  vadd.vi v3, v2, 5
  vse32.v v3, (s0)            # traps scause=23 at elem 2 -> HS maps GPA 0x13000 -> restarts at vstart=2
  csrr s8, vstart             # expect 0
  ld s9, 0(s0)                # expect 0x10100007_10100006
  ld s10, 8(s0)               # expect 0x10100009_10100008

  # Switch G-stage fault handling to M-mode (undelegated mcause=21/23, mtval2)!
  li a7, 1
  ecall

  # 4. M-mode Load GPF (mcause=21, mtval2=0x5c00, vstart=2) + clean restart on vle32.v!
  li s0, 0x00056ff8
  vmv.v.i v4, 0
  vle32.v v4, (s0)            # traps mcause=21 at elem 2 -> M maps GPA 0x17000 -> restarts at vstart=2
  csrr s5, vstart             # expect 0
  vse32.v v4, (s1)
  ld s6, 0(s1)                # expect 0x60600002_60600001
  ld s7, 8(s1)                # expect 0x60600004_60600003

  # 5. M-mode Store GPF (mcause=23, mtval2=0x6400, vstart=2) + clean restart on vse32.v!
  li s0, 0x00058ff8
  vadd.vi v5, v4, 7
  vse32.v v5, (s0)            # traps mcause=23 at elem 2 -> M maps GPA 0x19000 -> restarts at vstart=2
  csrr s8, vstart             # expect 0
  ld s9, 0(s0)                # expect 0x60600009_60600008
  ld s10, 8(s0)               # expect 0x6060000b_6060000a

  # Done: exit guest via VS ecall (a7=0) -> M-mode ebreak (cause 3).
  li a7, 0
  ecall
"""
    return assemble_rvv(asm)


def build_rvv_src_overlap() -> bytes:
    """Legal RVV 1.0 source-source overlap (.wv int/FP, wred, vrgatherei16, vcompress, v0-as-src) vs Spike."""
    w_vnsrl_lo = _opv(0x2C, 1, 16, 16, 0, 2)      # vnsrl.wv v2, v16, v16
    w_vnclip_hi = _opv(0x2F, 1, 16, 18, 0, 2)     # vnclip.wv v2, v16, v18
    w_vnclipu_lo = _opv(0x2E, 1, 16, 16, 0, 4)    # vnclipu.wv v4, v16, v16
    w_vnsra_hi = _opv(0x2D, 1, 16, 18, 0, 6)      # vnsra.wv v6, v16, v18
    w_vnsrl_self = _opv(0x2C, 1, 16, 16, 0, 16)   # vnsrl.wv v16, v16, v16 (legal vd==vs2==vs1)
    w_vnsrl_bad = _opv(0x2C, 1, 16, 16, 0, 18)    # vnsrl.wv v18, v16, v16 (illegal vd in hi vs2)
    w_vwadd_lo = _opv(0x35, 1, 16, 16, 2, 4)      # vwadd.wv v4, v16, v16
    w_vwsub_hi = _opv(0x37, 1, 16, 18, 2, 4)      # vwsub.wv v4, v16, v18
    w_vfwadd_lo = _opv(0x34, 1, 16, 16, 1, 4)     # vfwadd.wv v4, v16, v16
    w_vfwsub_hi = _opv(0x36, 1, 16, 18, 1, 4)     # vfwsub.wv v4, v16, v18
    w_vfwredo_lo = _opv(0x33, 1, 16, 16, 1, 2)    # vfwredosum.vs v2, v16, v16
    w_vfwredu_hi = _opv(0x31, 1, 16, 17, 1, 2)    # vfwredusum.vs v2, v16, v17
    w_vrg16_e64_0 = _opv(0x0E, 1, 24, 24, 0, 8)   # vrgatherei16.vv v8, v24, v24 (e64/m8)
    w_vrg16_e64_2 = _opv(0x0E, 1, 24, 26, 0, 8)   # vrgatherei16.vv v8, v24, v26 (e64/m8)
    w_vrg16_e32 = _opv(0x0E, 1, 16, 16, 0, 8)     # vrgatherei16.vv v8, v16, v16 (e32/m4)
    w_vrg16_e8 = _opv(0x0E, 1, 16, 16, 0, 4)      # vrgatherei16.vv v4, v16, v16 (e8/m2)
    w_vcomp_lo = _opv(0x17, 1, 16, 16, 2, 4)      # vcompress.vm v4, v16, v16
    w_vcomp_hi = _opv(0x17, 1, 16, 17, 2, 4)      # vcompress.vm v4, v16, v17
    w_vwred_lo = _opv(0x31, 1, 16, 16, 0, 2)      # vwredsum.vs v2, v16, v16
    w_vwredu_hi = _opv(0x30, 1, 16, 17, 0, 2)     # vwredsumu.vs v2, v16, v17
    w_vadd_v0_s2 = _opv(0x00, 0, 0, 2, 0, 4)      # vadd.vv v4, v0, v2, v0.t
    w_vadd_v0_s1 = _opv(0x00, 0, 2, 0, 0, 6)      # vadd.vv v6, v2, v0, v0.t
    w_vfadd_v0 = _opv(0x00, 0, 0, 2, 1, 8)        # vfadd.vv v8, v0, v2, v0.t
    w_vrg_v0 = _opv(0x0C, 0, 0, 2, 0, 10)         # vrgather.vv v10, v0, v2, v0.t
    w_vred_v0 = _opv(0x00, 0, 0, 2, 2, 12)        # vredsum.vs v12, v0, v2, v0.t
    w_vlux_v0 = _vlsu(False, 1, 0, 1, 0, 0, 8, 6, 14)  # vluxei32.v v14, (s0), v0, v0.t

    asm = PROLOGUE + f"""\
  li s0, 0x80010000
  li s1, 0
  li s2, 0
  la t0, ill_handler
  csrw mtvec, t0

  # 1. Int narrowing/widening .wv with vs1 overlapping low/high half of vs2 (e16/m2 -> wide e32/m4).
  vsetivli x0, 16, e32, m4, ta, ma
  vid.v v16
  li t0, 0x10003
  vmul.vx v16, v16, t0
  li t0, 0x70005
  vadd.vx v16, v16, t0
  vsetivli x0, 16, e16, m2, ta, ma
  {w_vnsrl_lo}
  vse16.v v2, (s0); ld a0, 0(s0); ld a1, 8(s0); ld a2, 16(s0); ld a3, 24(s0)
  {w_vnclip_hi}
  csrr t1, vxsat
  vse16.v v2, (s0); ld a4, 0(s0); ld a5, 8(s0); ld a6, 16(s0); ld a7, 24(s0)
  {w_vnclipu_lo}
  vse16.v v4, (s0); ld t2, 0(s0); ld t3, 16(s0)
  {w_vnsra_hi}
  vse16.v v6, (s0); ld t4, 0(s0); ld t5, 16(s0)
  {w_vwadd_lo}
  vsetivli x0, 16, e32, m4, ta, ma
  vse32.v v4, (s0); ld a0, 0(s0); ld a1, 16(s0); ld a2, 32(s0); ld a3, 48(s0)
  vsetivli x0, 16, e16, m2, ta, ma
  {w_vwsub_hi}
  vsetivli x0, 16, e32, m4, ta, ma
  vse32.v v4, (s0); ld a4, 0(s0); ld a5, 16(s0); ld a6, 32(s0); ld a7, 48(s0)
  # Legal narrowing vd==vs2==vs1 and negative control illegal vd in hi vs2:
  vsetivli x0, 16, e16, m2, ta, ma
  {w_vnsrl_self}
  vse16.v v16, (s0); ld t2, 0(s0); ld t3, 16(s0)
  {w_vnsrl_bad}         # MUST trap illegal (cause=2), s1 becomes 1
  mv s3, s1

  # 2. FP widening .wv & FP widening reduction with vs1 overlapping vs2 (e32/m2 -> wide e64/m4).
  vsetivli x0, 8, e32, m2, ta, ma
  li t0, 0x3fc00000              # 1.5f
  vsetivli x0, 8, e64, m4, ta, ma
  li t1, 0x3ff4000000000000      # 1.25d
  vmv.v.x v16, t1
  # Overwrite lower 32 bits of v16..v17 with finite floats while keeping v16..v19 valid doubles
  li t1, 0x400800003f800000      # double ~3.0000005, low/hi f32 = 1.0f, 2.125f
  vmv.v.x v16, t1
  li t1, 0x4014000040000000      # double ~5.0, low/hi f32 = 2.0f, 2.3125f
  vsetivli x0, 4, e64, m2, ta, ma
  vmv.v.x v18, t1
  vsetivli x0, 8, e32, m2, ta, ma
  {w_vfwadd_lo}
  vsetivli x0, 8, e64, m4, ta, ma
  vse64.v v4, (s0); ld a0, 0(s0); ld a1, 16(s0); ld a2, 32(s0); ld a3, 48(s0)
  vsetivli x0, 8, e32, m2, ta, ma
  {w_vfwsub_hi}
  vsetivli x0, 8, e64, m4, ta, ma
  vse64.v v4, (s0); ld a4, 0(s0); ld a5, 16(s0); ld a6, 32(s0); ld a7, 48(s0)
  vsetivli x0, 8, e32, m2, ta, ma
  {w_vfwredo_lo}
  vsetivli x0, 2, e64, m1, ta, ma
  vse64.v v2, (s0); ld t2, 0(s0)
  vsetivli x0, 8, e32, m2, ta, ma
  {w_vfwredu_hi}
  vsetivli x0, 2, e64, m1, ta, ma
  vse64.v v2, (s0); ld t3, 0(s0)

  # 3. vrgatherei16.vv with index vs1 overlapping data vs2 at e64/m8, e32/m4, e8/m2.
  vsetivli x0, 16, e64, m8, ta, ma
  vid.v v24
  li t0, 3
  vadd.vx v24, v24, t0           # small non-zero indices in low 16b of v24..v31
  {w_vrg16_e64_0}
  vse64.v v8, (s0); ld a0, 0(s0); ld a1, 32(s0); ld a2, 64(s0); ld a3, 96(s0)
  {w_vrg16_e64_2}
  vse64.v v8, (s0); ld a4, 0(s0); ld a5, 32(s0); ld a6, 64(s0); ld a7, 96(s0)
  vsetivli x0, 16, e32, m4, ta, ma
  vid.v v16
  {w_vrg16_e32}
  vse32.v v8, (s0); ld t2, 0(s0); ld t3, 32(s0)
  li t0, 32
  vsetvli x0, t0, e8, m2, ta, ma
  vid.v v16
  {w_vrg16_e8}
  vse8.v v4, (s0); ld t4, 0(s0); ld t5, 16(s0)

  # 4. vcompress.vm and vwredsum[u].vs with vs1 inside vs2 (e32/m2).
  vsetivli x0, 8, e32, m2, ta, ma
  vid.v v16
  vadd.vi v16, v16, 5
  vmv.v.i v4, 0
  {w_vcomp_lo}
  vse32.v v4, (s0); ld a0, 0(s0); ld a1, 16(s0)
  vmv.v.i v4, 0
  {w_vcomp_hi}
  vse32.v v4, (s0); ld a2, 0(s0); ld a3, 16(s0)
  {w_vwred_lo}
  vsetivli x0, 2, e64, m1, ta, ma
  vse64.v v2, (s0); ld a4, 0(s0)
  vsetivli x0, 8, e32, m2, ta, ma
  {w_vwredu_hi}
  vsetivli x0, 2, e64, m1, ta, ma
  vse64.v v2, (s0); ld a5, 0(s0)

  # 5. Masked ops (v0.t) reading v0 as vs1/vs2/index (e32/m1).
  vsetivli x0, 4, e32, m1, ta, ma
  li t0, 0x00000004              # byte offset 4 & low mask bits 0b0100
  vmv.v.x v0, t0
  li t0, 0x3f800000              # 1.0f
  vmv.v.x v2, t0
  vmv.v.i v4, 1
  vmv.v.i v6, 2
  vmv.v.i v8, 3
  vmv.v.i v10, 4
  vmv.v.i v12, 5
  vmv.v.i v14, 6
  {w_vadd_v0_s2}
  {w_vadd_v0_s1}
  {w_vfadd_v0}
  {w_vrg_v0}
  {w_vred_v0}
  {w_vlux_v0}
  vse32.v v4, (s0); ld a0, 0(s0); ld a1, 8(s0)
  vse32.v v6, (s0); ld a2, 0(s0); ld a3, 8(s0)
  vse32.v v8, (s0); ld a4, 0(s0); ld a5, 8(s0)
  vse32.v v10, (s0); ld a6, 0(s0); ld a7, 8(s0)
  vse32.v v12, (s0); ld t2, 0(s0)
  vse32.v v14, (s0); ld t3, 0(s0); ld t4, 8(s0)
  mv s4, s1                      # expect still 1 (only w_vnsrl_bad trapped)

  la t0, halt
  csrw mtvec, t0
  ecall

.balign 4
ill_handler:
  csrr t0, mcause
  mv s2, t0
  addi s1, s1, 1
  csrr t0, mepc
  addi t0, t0, 4
  csrw mepc, t0
  mret
"""
    return assemble_rvv(asm)


def build_rvv_wmac_upper_half_overlap() -> bytes:
    """Legal RVV 1.0 widening MAC upper-half overlap (vs1/vs2 == vd+LMUL) across m1/m2/m4 and e8/e16/e32 vs Spike."""
    # Integer widening MAC (OPMVV=2, OPMVX=6):
    # vwmaccu.vv=0x3c, vwmacc.vv=0x3d, vwmaccsu.vv=0x3f, vwmacc.vx=0x3d, vwmaccus.vx=0x3e
    w_vwmacc_m1_s1 = _opv(0x3D, 1, 10, 9, 2, 8)     # e8/e16/e32 m1: vwmacc.vv v8, v9, v10 (vs1=v9=vd+1)
    w_vwmacc_m1_s2 = _opv(0x3D, 1, 9, 10, 2, 8)     # e8/e16/e32 m1: vwmacc.vv v8, v10, v9 (vs2=v9=vd+1)
    w_vwmacc_m1_both = _opv(0x3D, 1, 9, 9, 2, 8)    # e8/e16/e32 m1: vwmacc.vv v8, v9, v9 (vs1=vs2=v9=vd+1)
    w_vwmaccu_m1_s1 = _opv(0x3C, 1, 10, 9, 2, 8)    # vwmaccu.vv v8, v9, v10
    w_vwmaccsu_m1_s2 = _opv(0x3F, 1, 9, 10, 2, 8)   # vwmaccsu.vv v8, v10, v9
    w_vwmaccus_m1_vx = _opv(0x3E, 1, 9, 6, 6, 8)    # vwmaccus.vx v8, t1(x6), v9 (vs2=v9=vd+1)
    w_vwmacc_m2_s1 = _opv(0x3D, 1, 12, 10, 2, 8)    # m2: dst v8..v11, vs1=v10=vd+2
    w_vwmacc_m2_s2 = _opv(0x3D, 1, 10, 12, 2, 8)    # m2: dst v8..v11, vs2=v10=vd+2
    w_vwmacc_m2_both = _opv(0x3D, 1, 10, 10, 2, 8)  # m2: dst v8..v11, vs1=vs2=v10=vd+2
    w_vwmacc_m4_s1 = _opv(0x3D, 1, 16, 12, 2, 8)    # m4: dst v8..v15, vs1=v12=vd+4
    w_vwmacc_m4_s2 = _opv(0x3D, 1, 12, 16, 2, 8)    # m4: dst v8..v15, vs2=v12=vd+4
    w_vwmacc_m4_both = _opv(0x3D, 1, 12, 12, 2, 8)  # m4: dst v8..v15, vs1=vs2=v12=vd+4
    # Lower-half overlap negative controls (MUST trap mcause=2):
    w_vwmacc_bad_s1 = _opv(0x3D, 1, 10, 8, 2, 8)    # vwmacc.vv v8, v8, v10 (vs1==vd -> illegal)
    w_vwmacc_bad_s2 = _opv(0x3D, 1, 8, 10, 2, 8)    # vwmacc.vv v8, v10, v8 (vs2==vd -> illegal)

    # FP widening MAC (OPFVV=1, OPFVF=5):
    # vfwmacc=0x3c, vfwnmacc=0x3d, vfwmsac=0x3e, vfwnmsac=0x3f, vfwmaccbf16=0x3b
    w_vfwmacc_m1_s1 = _opv(0x3C, 1, 10, 9, 1, 8)    # vfwmacc.vv v8, v9, v10
    w_vfwmacc_m1_s2 = _opv(0x3C, 1, 9, 10, 1, 8)    # vfwmacc.vv v8, v10, v9
    w_vfwmacc_m1_both = _opv(0x3C, 1, 9, 9, 1, 8)   # vfwmacc.vv v8, v9, v9
    w_vfwnmacc_m1_s1 = _opv(0x3D, 1, 10, 9, 1, 8)   # vfwnmacc.vv v8, v9, v10
    w_vfwmsac_m1_s2 = _opv(0x3E, 1, 9, 10, 1, 8)    # vfwmsac.vv v8, v10, v9
    w_vfwnmsac_m1_both = _opv(0x3F, 1, 9, 9, 1, 8)  # vfwnmsac.vv v8, v9, v9
    w_vfwmacc_m1_vf = _opv(0x3C, 1, 9, 1, 5, 8)     # vfwmacc.vf v8, f1, v9
    w_vfwmacc_m2_both = _opv(0x3C, 1, 10, 10, 1, 8) # m2: dst v8..v11, vs1=vs2=v10=vd+2
    w_vfwmacc_m4_s2 = _opv(0x3C, 1, 12, 16, 1, 8)   # m4: dst v8..v15, vs2=v12=vd+4
    w_vfwmaccbf16_s1 = _opv(0x3B, 1, 10, 9, 1, 8)   # e16 m1: vfwmaccbf16.vv v8, v9, v10
    w_vfwmaccbf16_s2 = _opv(0x3B, 1, 9, 10, 1, 8)   # e16 m1: vfwmaccbf16.vv v8, v10, v9
    w_vfwmaccbf16_both = _opv(0x3B, 1, 9, 9, 1, 8)  # e16 m1: vfwmaccbf16.vv v8, v9, v9
    w_vfwmaccbf16_vf = _opv(0x3B, 1, 9, 1, 5, 8)    # e16 m1: vfwmaccbf16.vf v8, f1, v9
    w_vfwmacc_bad_s1 = _opv(0x3C, 1, 10, 8, 1, 8)   # vfwmacc.vv v8, v8, v10 (illegal)
    w_vfwmacc_bad_s2 = _opv(0x3C, 1, 8, 10, 1, 8)   # vfwmacc.vv v8, v10, v8 (illegal)
    w_vfwmaccbf16_bad = _opv(0x3B, 1, 10, 8, 1, 8)  # vfwmaccbf16.vv v8, v8, v10 (illegal)
    # Masked vector stores with vs3 == v0 (RVV 1.0 §5.3 legal; store has no dest) vs masked load vd == v0 (illegal):
    w_vse8_v0_m = _vlsu(True, 1, 0, 0, 0, 0, 8, 0, 0)       # vse8.v v0, (s0), v0.t
    w_vsseg2e8_v0_m = _vlsu(True, 2, 0, 0, 0, 0, 8, 0, 0)   # vsseg2e8.v v0, (s0), v0.t
    w_vsse8_v0_m = _vlsu(True, 1, 0, 2, 0, 6, 8, 0, 0)      # vsse8.v v0, (s0), t1(x6), v0.t
    w_vsuxei8_v0_m = _vlsu(True, 1, 0, 1, 0, 20, 8, 0, 0)   # vsuxei8.v v0, (s0), v20, v0.t
    w_vle8_v0_m_bad = _vlsu(False, 1, 0, 0, 0, 0, 8, 0, 0)  # vle8.v v0, (s0), v0.t (illegal)

    asm = PROLOGUE + f"""\
  li s0, 0x80010000
  li s1, 0
  li s2, 0
  la t0, ill_handler
  csrw mtvec, t0

  # 1. Integer widening MAC upper-half overlap at e8/m1, e16/m1, e32/m1.
  vsetivli x0, 16, e8, m1, ta, ma
  vid.v v8
  vadd.vi v8, v8, 1
  vid.v v9
  vadd.vi v9, v9, 3
  vid.v v10
  vadd.vi v10, v10, 5
  li t1, 7
  {w_vwmacc_m1_s1}
  {w_vwmacc_m1_s2}
  {w_vwmacc_m1_both}
  {w_vwmaccu_m1_s1}
  {w_vwmaccsu_m1_s2}
  {w_vwmaccus_m1_vx}
  vsetivli x0, 16, e16, m2, ta, ma
  vse16.v v8, (s0); ld a0, 0(s0); ld a1, 8(s0); ld a2, 16(s0); ld a3, 24(s0)

  vsetivli x0, 8, e16, m1, ta, ma
  vid.v v8; vadd.vi v8, v8, 2
  vid.v v9; vadd.vi v9, v9, 4
  vid.v v10; vadd.vi v10, v10, 6
  {w_vwmacc_m1_s1}
  {w_vwmacc_m1_s2}
  {w_vwmacc_m1_both}
  vsetivli x0, 8, e32, m2, ta, ma
  vse32.v v8, (s0); ld a4, 0(s0); ld a5, 8(s0); ld a6, 16(s0); ld a7, 24(s0)

  vsetivli x0, 4, e32, m1, ta, ma
  vid.v v8; vadd.vi v8, v8, 11
  vid.v v9; vadd.vi v9, v9, 13
  vid.v v10; vadd.vi v10, v10, 15
  {w_vwmacc_m1_s1}
  {w_vwmacc_m1_both}
  vsetivli x0, 4, e64, m2, ta, ma
  vse64.v v8, (s0); ld t2, 0(s0); ld t3, 8(s0); ld t4, 16(s0); ld t5, 24(s0)

  # 2. Integer widening MAC upper-half overlap at e16/m2 and e8/m4 (multi-register LMUL).
  vsetivli x0, 16, e16, m2, ta, ma
  vid.v v8; vadd.vi v8, v8, 1
  vid.v v10; vadd.vi v10, v10, 3
  vid.v v12; vadd.vi v12, v12, 5
  {w_vwmacc_m2_s1}
  {w_vwmacc_m2_s2}
  {w_vwmacc_m2_both}
  vsetivli x0, 16, e32, m4, ta, ma
  vse32.v v8, (s0); ld a0, 0(s0); ld a1, 16(s0); ld a2, 32(s0); ld a3, 48(s0)

  li t0, 64
  vsetvli x0, t0, e8, m4, ta, ma
  vid.v v8; vadd.vi v8, v8, 2
  vid.v v12; vadd.vi v12, v12, 4
  vid.v v16; vadd.vi v16, v16, 6
  {w_vwmacc_m4_s1}
  {w_vwmacc_m4_s2}
  {w_vwmacc_m4_both}
  vsetvli x0, t0, e16, m8, ta, ma
  vse16.v v8, (s0); ld a4, 0(s0); ld a5, 32(s0); ld a6, 64(s0); ld a7, 96(s0)

  # 3. FP widening MAC upper-half overlap at e16/m1, e32/m1, e32/m2, e16/m4.
  li t0, 0x3fc00000               # 1.5f
  fmv.w.x f1, t0
  vsetivli x0, 4, e64, m2, ta, ma
  li t1, 0x3ff4000000000000       # 1.25d
  vmv.v.x v8, t1
  vsetivli x0, 4, e32, m1, ta, ma
  li t0, 0x40000000               # 2.0f
  vmv.v.x v9, t0
  li t0, 0x40400000               # 3.0f
  vmv.v.x v10, t0
  {w_vfwmacc_m1_s1}
  {w_vfwmacc_m1_s2}
  {w_vfwmacc_m1_both}
  {w_vfwnmacc_m1_s1}
  {w_vfwmsac_m1_s2}
  {w_vfwnmsac_m1_both}
  {w_vfwmacc_m1_vf}
  vsetivli x0, 4, e64, m2, ta, ma
  vse64.v v8, (s0); ld a0, 0(s0); ld a1, 8(s0); ld a2, 16(s0); ld a3, 24(s0)

  vsetivli x0, 8, e64, m4, ta, ma
  li t1, 0x3ff0000000000000       # 1.0d
  vmv.v.x v8, t1
  vsetivli x0, 8, e32, m2, ta, ma
  li t0, 0x3fc00000               # 1.5f
  vmv.v.x v10, t0
  {w_vfwmacc_m2_both}
  vsetivli x0, 8, e64, m4, ta, ma
  vse64.v v8, (s0); ld a4, 0(s0); ld a5, 16(s0); ld a6, 32(s0); ld a7, 48(s0)

  li t0, 32
  vsetvli x0, t0, e32, m8, ta, ma
  li t0, 0x3f800000               # 1.0f
  vmv.v.x v8, t0
  li t0, 32
  vsetvli x0, t0, e16, m4, ta, ma
  li t1, 0x3c00                   # 1.0h
  vmv.v.x v12, t1
  li t1, 0x4000                   # 2.0h
  vmv.v.x v16, t1
  {w_vfwmacc_m4_s2}
  vsetvli x0, t0, e32, m8, ta, ma
  vse32.v v8, (s0); ld t2, 0(s0); ld t3, 32(s0); ld t4, 64(s0); ld t5, 96(s0)

  # 4. BF16 widening MAC (vfwmaccbf16.vv / .vf) upper-half overlap at e16/m1.
  vsetivli x0, 8, e32, m2, ta, ma
  li t0, 0x3f800000               # 1.0f
  vmv.v.x v8, t0
  vsetivli x0, 8, e16, m1, ta, ma
  li t1, 0x3fc0                   # 1.5bf16
  vmv.v.x v9, t1
  li t1, 0x4000                   # 2.0bf16
  vmv.v.x v10, t1
  li t1, 0xffff3fc0               # NaN-boxed 1.5bf16 in f1
  fmv.w.x f1, t1
  {w_vfwmaccbf16_s1}
  {w_vfwmaccbf16_s2}
  {w_vfwmaccbf16_both}
  {w_vfwmaccbf16_vf}
  vsetivli x0, 8, e32, m2, ta, ma
  vse32.v v8, (s0); ld a0, 0(s0); ld a1, 8(s0); ld a2, 16(s0); ld a3, 24(s0)

  # 5. Masked vector stores with vs3 == v0 (vse8, vsseg2e8, vsse8, vsuxei8 under v0.t) MUST execute.
  vsetivli x0, 16, e8, m1, ta, ma
  vmv.v.i v0, 15                  # mask bits for elems 0..3, 8..11; data bytes = 0x0f
  vmv.v.i v1, 3                   # segment-1 data bytes = 0x03
  vid.v v20                       # indexed byte offsets 0..15
  li t1, 1
  sd x0, 0(s0); sd x0, 8(s0); sd x0, 16(s0); sd x0, 24(s0)
  {w_vse8_v0_m}
  ld a4, 0(s0); ld a5, 8(s0)
  sd x0, 0(s0); sd x0, 8(s0); sd x0, 16(s0); sd x0, 24(s0)
  {w_vsseg2e8_v0_m}
  ld a6, 0(s0); ld a7, 8(s0)
  sd x0, 0(s0); sd x0, 8(s0)
  {w_vsse8_v0_m}
  ld t2, 0(s0)
  sd x0, 0(s0); sd x0, 8(s0)
  {w_vsuxei8_v0_m}
  ld t3, 0(s0)
  mv s3, s1                       # expect 0 traps for all legal overlaps and masked v0 stores

  # 6. Lower-half WMAC overlap & masked load into v0 negative controls MUST trap mcause=2 (s1 == 6).
  vsetivli x0, 4, e32, m1, ta, ma
  {w_vwmacc_bad_s1}
  {w_vwmacc_bad_s2}
  {w_vfwmacc_bad_s1}
  {w_vfwmacc_bad_s2}
  vsetivli x0, 8, e16, m1, ta, ma
  {w_vfwmaccbf16_bad}
  vsetivli x0, 16, e8, m1, ta, ma
  {w_vle8_v0_m_bad}
  mv s4, s1                       # expect 6

  la t0, halt
  csrw mtvec, t0
  ecall

.balign 4
ill_handler:
  csrr t0, mcause
  mv s2, t0
  addi s1, s1, 1
  csrr t0, mepc
  addi t0, t0, 4
  csrw mepc, t0
  mret
"""
    return assemble_rvv(asm)


def build_rvv_pmp_misaligned_containment() -> bytes:
    """Suite 11: Misaligned RVV PMP containment (NA4/TOR/NAPOT/locked-M, allow+deny mtval, Sv39 cross-page)."""
    asm = PROLOGUE + """\
  # Clear Spike default PMP entry 0 so Spike and DUT start from identical PMP state.
  csrw pmpcfg0, x0
  csrw pmpcfg2, x0
  csrw pmpaddr0, x0

  # Initialize RAM scratch pages before activating restrictive PMP.
  li t0, 0x80042000
  li t1, 0x1122334455667788
  sd t1, 0(t0)
  li t1, 0x99aabbccddeeff00
  sd t1, 8(t0)
  li t1, 0xdeadbeefcafebabe
  sd t1, 0x10(t0)
  sd t1, 0x18(t0)
  li t0, 0x80044000
  li t1, 0x0102030405060708
  sd t1, 0(t0)
  li t1, 0x090a0b0c0d0e0f10
  sd t1, 8(t0)
  li t0, 0x80045000
  sd t1, 0(t0)
  sd t1, 8(t0)
  li t0, 0x80046ff8
  li t1, 0x0011223344556677
  sd t1, 0(t0)
  li t0, 0x80050000
  li t1, 0x8899aabbccddeeff
  sd t1, 0(t0)
  li t0, 0x80048ff8
  li t1, 0xa1a2a3a4a5a6a7a8
  sd t1, 0(t0)
  li t0, 0x80049000
  li t1, 0xb1b2b3b4b5b6b7b8
  sd t1, 0(t0)

  # Build Sv39 page tables at 0x80010000 (L2), 0x80011000 (L1), 0x80012000 (L0).
  li t0, 0x80010000
  li t1, 0x80013000
1:
  sd x0, 0(t0)
  addi t0, t0, 8
  blt t0, t1, 1b

  li t0, 0x80010000
  li t1, (0x80011000 >> 2) | 0x1
  sd t1, 16(t0)
  li t0, 0x80011000
  li t1, (0x80012000 >> 2) | 0x1
  sd t1, 0(t0)
  li t0, 0x80012000
  # L0[0..3]: code pages 0x80000000..0x80003fff (RWXAD = 0xef)
  li t1, (0x80000000 >> 2) | 0xef; sd t1, 0(t0)
  li t1, (0x80001000 >> 2) | 0xef; sd t1, 8(t0)
  li t1, (0x80002000 >> 2) | 0xef; sd t1, 16(t0)
  li t1, (0x80003000 >> 2) | 0xef; sd t1, 24(t0)
  # L0[0x46] -> PA 0x80046000 (PMP 4KiB RW), L0[0x47] -> PA 0x80050000 (non-contiguous PMP 4KiB RW!)
  li t1, (0x80046000 >> 2) | 0xe7; sd t1, (0x46 * 8)(t0)
  li t1, (0x80050000 >> 2) | 0xe7; sd t1, (0x47 * 8)(t0)
  # L0[0x48] -> PA 0x80048000 (NA4 0x80048ff8 + NA4 0x80048ffc), L0[0x49] -> PA 0x80049000 (NA4 0x80049000 + NA4 0x80049004)
  li t1, (0x80048000 >> 2) | 0xe7; sd t1, (0x48 * 8)(t0)
  li t1, (0x80049000 >> 2) | 0xe7; sd t1, (0x49 * 8)(t0)
  # L0[0x4a] -> PA 0x8004a000 (PMP 4KiB RW), L0[0x4b] -> PA 0x8004b000 (PMP DENY!)
  li t1, (0x8004a000 >> 2) | 0xe7; sd t1, (0x4a * 8)(t0)
  li t1, (0x8004b000 >> 2) | 0xe7; sd t1, (0x4b * 8)(t0)
  # L0[0x4c] -> PA 0x8004a000 (PMP 4KiB RW), L0[0x4d] -> unmapped (page fault!)
  li t1, (0x8004a000 >> 2) | 0xe7; sd t1, (0x4c * 8)(t0)

  # Configure Bare-mode PMP table (S-mode tests first):
  #  e1: NA4 0x80042004 RW
  #  e2: NA4 0x80042008 RW (adjacent to e1)
  #  e3: NA4 0x80042014 RW (followed by catch-all deny at 0x80042018)
  #  e4: NAPOT 8B [0x80044000, 0x80044008) RW
  #  e5: NAPOT 8B [0x80044008, 0x80044010) RW (adjacent to e4)
  #  e6: OFF (TOR base 0x80045000)
  #  e7: TOR [0x80045000, 0x80045008) RW
  #  e8: TOR [0x80045008, 0x80045010) RW (adjacent to e7)
  #  e9: NAPOT 4KiB [0x80046000, 0x80047000) RW (single covering region)
  #  e14: NAPOT 128KiB [0x80000000, 0x80020000) RWX (code + PT)
  #  e15: NAPOT 2MiB [0x80000000, 0x80200000) deny all
  li t0, 0x20010801; csrw pmpaddr1, t0
  li t0, 0x20010802; csrw pmpaddr2, t0
  li t0, 0x20010805; csrw pmpaddr3, t0
  li t0, 0x20011000; csrw pmpaddr4, t0
  li t0, 0x20011002; csrw pmpaddr5, t0
  li t0, 0x20011400; csrw pmpaddr6, t0
  li t0, 0x20011402; csrw pmpaddr7, t0
  li t0, 0x20011404; csrw pmpaddr8, t0
  li t0, 0x200119ff; csrw pmpaddr9, t0
  li t0, 0x20003fff; csrw pmpaddr14, t0
  li t0, 0x2003ffff; csrw pmpaddr15, t0
  li t0, 0x0b001b1b13131300; csrw pmpcfg0, t0
  li t0, 0x181f000000001b0b; csrw pmpcfg2, t0

  la t0, m_trap_handler
  csrw mtvec, t0
  li s1, 0                    # trap count
  li s2, 0                    # rolling cause/tval checksum

  # Drop to S-mode (Bare translation) with VS=Initial, FS=Initial.
  li t0, 0x2a00
  csrw mstatus, t0
  la t0, s_bare_tests
  csrw mepc, t0
  mret

s_bare_tests:
  vsetivli x0, 1, e64, m1, ta, ma
  li t0, 0x55aa55aa55aa55aa
  vmv.v.x v2, t0
  # 1. Adjacent NA4 allow-allow: vle64 & vse64 at 0x80042004 -> mcause=5/7, mtval=0x80042004
  li s0, 0x80042004
  vle64.v v1, (s0)            # trap #1: cause=5, tval=0x80042004
  vse64.v v2, (s0)            # trap #2: cause=7, tval=0x80042004
  # Strided, indexed, segmented misaligned across adjacent NA4:
  li t1, 8
  vlse64.v v1, (s0), t1       # trap #3: cause=5, tval=0x80042004
  vsse64.v v2, (s0), t1       # trap #4: cause=7, tval=0x80042004
  vsetivli x0, 1, e32, m1, ta, ma
  vmv.v.i v4, 0
  vsetivli x0, 1, e64, m1, ta, ma
  vluxei32.v v1, (s0), v4     # trap #5: cause=5, tval=0x80042004
  vsuxei32.v v2, (s0), v4     # trap #6: cause=7, tval=0x80042004
  vlseg2e64.v v8, (s0)        # trap #7: cause=5, tval=0x80042004
  # 2. Adjacent 8B NAPOT allow-allow: vle64 & vse64 at 0x80044004 -> mcause=5/7, mtval=0x80044004
  li s0, 0x80044004
  vle64.v v1, (s0)            # trap #8: cause=5, tval=0x80044004
  vse64.v v2, (s0)            # trap #9: cause=7, tval=0x80044004
  # 3. Adjacent 8B TOR allow-allow: vle64 & vse64 at 0x80045004 -> mcause=5/7, mtval=0x80045004
  li s0, 0x80045004
  vle64.v v1, (s0)            # trap #10: cause=5, tval=0x80045004
  vse64.v v2, (s0)            # trap #11: cause=7, tval=0x80045004
  # 4. Allow + Deny boundary mtval (NA4 0x80042014 RW + deny at 0x80042018):
  li s0, 0x80042014
  vle64.v v1, (s0)            # trap #12: cause=5, tval=0x80042014 (NOT 0x80042018!)
  vse64.v v2, (s0)            # trap #13: cause=7, tval=0x80042014
  li s0, 0x80042016
  vle64.v v1, (s0)            # trap #14: cause=5, tval=0x80042016
  # 5. Single covering NAPOT 4KiB [0x80046000, 0x80047000) RW: misaligned e16/e32/e64 MUST PASS!
  li s0, 0x80046001
  vsetivli x0, 2, e16, m1, ta, ma
  li t0, 0x3412
  vmv.v.x v3, t0
  vse16.v v3, (s0)
  vle16.v v5, (s0)
  vmv.x.s a0, v5
  li s0, 0x80046006
  vsetivli x0, 2, e32, m1, ta, ma
  li t0, 0x78563412
  vmv.v.x v3, t0
  vse32.v v3, (s0)
  vle32.v v5, (s0)
  vmv.x.s a1, v5
  li s0, 0x80046014
  vsetivli x0, 1, e64, m1, ta, ma
  li t0, 0x1122334455667788
  vmv.v.x v3, t0
  vse64.v v3, (s0)
  vle64.v v5, (s0)
  vmv.x.s a2, v5
  # 6. Cross-4KiB-page allow + deny (0x80046000 allowed, 0x80047000 denied): mtval == 0x80047000!
  vsetivli x0, 1, e16, m1, ta, ma
  li s0, 0x80046fff
  vle16.v v1, (s0)            # trap #15: cause=5, tval=0x80047000
  vse16.v v3, (s0)            # trap #16: cause=7, tval=0x80047000
  vsetivli x0, 1, e32, m1, ta, ma
  li s0, 0x80046ffe
  vle32.v v1, (s0)            # trap #17: cause=5, tval=0x80047000
  vse32.v v3, (s0)            # trap #18: cause=7, tval=0x80047000
  vsetivli x0, 1, e64, m1, ta, ma
  li s0, 0x80046ffc
  vle64.v v1, (s0)            # trap #19: cause=5, tval=0x80047000
  vse64.v v3, (s0)            # trap #20: cause=7, tval=0x80047000
  ecall                       # return to M-mode for Sv39 + locked-M tests

m_sv39_setup:
  # Clear unlocked PMP entries before M-mode RAM check so partial NA4 overlap does not fault in M-mode.
  csrw pmpcfg0, x0
  csrw pmpcfg2, x0
  # Verify zero partial writes from faulting vse64 at 0x80042004 (original value intact!).
  li t0, 0x80042000
  ld a3, 0(t0)
  ld a4, 8(t0)
  # Re-initialize 0x80046ff8 before Sv39 cross-page read (cross-page faulting vse* at 0x80046ffc
  # in bare test #6 is permitted to leave low-page bytes either untouched or partially written).
  li t0, 0x80046ff8
  li t1, 0x0011223344556677
  sd t1, 0(t0)
  mv s3, s1                   # bare trap count (expect 20)

  # Reconfigure PMP for Sv39 cross-page tests:
  #  e1: 4KiB NAPOT [0x80046000, 0x80047000) RW
  #  e2: 4KiB NAPOT [0x80050000, 0x80051000) RW
  #  e3: NA4 0x80048ff8 RW
  #  e4: NA4 0x80048ffc RW
  #  e5: NA4 0x80049000 RW
  #  e6: NA4 0x80049004 RW
  #  e7: 4KiB NAPOT [0x8004a000, 0x8004b000) RW
  #  e14: 128KiB NAPOT [0x80000000, 0x80020000) RWX
  #  e15: 2MiB NAPOT deny
  li t0, 0x200119ff; csrw pmpaddr1, t0
  li t0, 0x200141ff; csrw pmpaddr2, t0
  li t0, 0x200123fe; csrw pmpaddr3, t0
  li t0, 0x200123ff; csrw pmpaddr4, t0
  li t0, 0x20012400; csrw pmpaddr5, t0
  li t0, 0x20012401; csrw pmpaddr6, t0
  li t0, 0x200129ff; csrw pmpaddr7, t0
  li t0, 0x1b131313131b1b00; csrw pmpcfg0, t0
  li t0, 0x181f000000000000; csrw pmpcfg2, t0

  # Enable Sv39 translation: satp = (8 << 60) | (0x80010000 >> 12)
  li t0, 8
  slli t0, t0, 60
  li t1, 0x80010
  or t0, t0, t1
  csrw satp, t0
  sfence.vma

  li t0, 0x2a00
  csrw mstatus, t0
  la t0, s_sv39_tests
  csrw mepc, t0
  mret

s_sv39_tests:
  # 7. Sv39 non-contiguous cross-page (VA 0x80046->PA 0x80046, VA 0x80047->PA 0x80050): MUST PASS!
  vsetivli x0, 1, e64, m1, ta, ma
  li s0, 0x80046ffc
  vle64.v v6, (s0)
  vmv.x.s a5, v6
  vse64.v v6, (s0)
  vsetivli x0, 1, e32, m1, ta, ma
  li s0, 0x80046ffe
  vle32.v v6, (s0)
  vmv.x.s a6, v6
  vsetivli x0, 1, e16, m1, ta, ma
  li s0, 0x80046fff
  vle16.v v6, (s0)
  vmv.x.s a7, v6
  # 8. Sv39 Page 0 OK (4B in NA4 0x80048ffc) + Page 1 OK (4B in NA4 0x80049000) -> MUST PASS!
  vsetivli x0, 1, e64, m1, ta, ma
  li s0, 0x80048ffc
  vle64.v v7, (s0)
  vmv.x.s t4, v7
  # 9. Sv39 Page 0 NA4 split (0x80048ffa: 6B across NA4 0x80048ff8 + NA4 0x80048ffc) -> fault tval=0x80048ffa!
  li s0, 0x80048ffa
  vle64.v v1, (s0)            # trap #21: cause=5, tval=0x80048ffa
  vse64.v v2, (s0)            # trap #22: cause=7, tval=0x80048ffa
  # 10. Sv39 Page 0 OK (2B in NA4 0x80048ffc) + Page 1 NA4 split (6B across 0x80049000 + 0x80049004) -> fault tval=0x80049000!
  li s0, 0x80048ffe
  vle64.v v1, (s0)            # trap #23: cause=5, tval=0x80049000
  vse64.v v2, (s0)            # trap #24: cause=7, tval=0x80049000
  # 11. Sv39 Page 0 PMP allow (0x8004a) + Page 1 PMP deny (0x8004b) -> fault cause=5/7, tval=0x8004b000!
  li s0, 0x8004affc
  vle64.v v1, (s0)            # trap #25: cause=5, tval=0x8004b000
  vse64.v v2, (s0)            # trap #26: cause=7, tval=0x8004b000
  # 12. Sv39 Page 0 mapped + Page 1 unmapped (0x8004d) -> page fault cause=13/15, tval=0x8004d000!
  li s0, 0x8004cffc
  vle64.v v1, (s0)            # trap #27: cause=13, tval=0x8004d000
  vse64.v v2, (s0)            # trap #28: cause=15, tval=0x8004d000
  ecall                       # return to M-mode for locked M-mode test

m_locked_test:
  csrw satp, x0
  sfence.vma
  mv s4, s1                   # cumulative traps after Sv39 (expect 28)

  # 13. Locked M-mode adjacent NA4 RW (L=1): vle64 & vse64 in M-mode MUST fault mcause=5/7, mtval=0x80042004!
  li t0, 0x20010801; csrw pmpaddr1, t0
  li t0, 0x20010802; csrw pmpaddr2, t0
  li t0, 0x00939300; csrw pmpcfg0, t0
  csrw pmpcfg2, x0
  vsetivli x0, 1, e64, m1, ta, ma
  li s0, 0x80042004
  vle64.v v1, (s0)            # trap #29: cause=5, tval=0x80042004
  vse64.v v2, (s0)            # trap #30: cause=7, tval=0x80042004
  mv s5, s1                   # final trap count (expect 30)

  la t0, halt
  csrw mtvec, t0
  ecall

.balign 4
m_trap_handler:
  csrr t0, mcause
  csrr t1, mtval
  li t2, 9                    # S-mode ecall transitions between test phases
  beq t0, t2, m_phase_advance
  addi s1, s1, 1
  slli s2, s2, 5
  xor s2, s2, t0
  xor s2, s2, t1
  csrr t0, mepc
  addi t0, t0, 4
  csrw mepc, t0
  mret

m_phase_advance:
  li t2, 20
  beq s1, t2, m_go_sv39
  # Second S-mode ecall -> switch to M-mode locked test
  li t0, 0x1800
  csrs mstatus, t0
  la t0, m_locked_test
  csrw mepc, t0
  mret

m_go_sv39:
  li t0, 0x1800
  csrs mstatus, t0
  la t0, m_sv39_setup
  csrw mepc, t0
  mret
"""
    return assemble_rvv(asm)


def build_rvv_pmp_misaligned_subword_rtl() -> bytes:
    """RTL-only spec check for e16/e32 same-page misaligned PMP containment (straddling 4B boundaries)."""
    asm = PROLOGUE + """\
  csrw pmpcfg0, x0
  csrw pmpcfg2, x0
  csrw pmpaddr0, x0

  # Pre-fill sentinel at 0x80042000..0x8004201f
  li t0, 0x80042000
  li t1, 0x1122334455667788
  sd t1, 0(t0)
  li t1, 0x99aabbccddeeff00
  sd t1, 8(t0)

  # e1: NA4 0x80042004 RW, e2: NA4 0x80042008 RW, e3: NA4 0x80042014 RW,
  # e14: code 128KiB RWX, e15: 2MiB deny.
  li t0, 0x20010801; csrw pmpaddr1, t0
  li t0, 0x20010802; csrw pmpaddr2, t0
  li t0, 0x20010805; csrw pmpaddr3, t0
  li t0, 0x20003fff; csrw pmpaddr14, t0
  li t0, 0x2003ffff; csrw pmpaddr15, t0
  li t0, 0x13131300; csrw pmpcfg0, t0
  li t0, 0x181f000000000000; csrw pmpcfg2, t0

  la t0, m_trap
  csrw mtvec, t0
  li s1, 0                    # fault count
  li s2, 0                    # failure mask (must stay 0!)

  li t0, 0x2a00
  csrw mstatus, t0
  la t0, s_subword
  csrw mepc, t0
  mret

s_subword:
  # Adjacent NA4 RW (0x80042004 + 0x80042008):
  #  vle16/vse16 at 0x80042007 (spans 0x07 and 0x08) -> mcause=5/7, mtval=0x80042007
  vsetivli x0, 1, e16, m1, ta, ma
  li t0, 0xbeef
  vmv.v.x v2, t0
  li s0, 0x80042007
  li a0, 5; mv a1, s0; vle16.v v1, (s0)
  li a0, 7; mv a1, s0; vse16.v v2, (s0)
  #  vle32/vse32 at 0x80042005, 0x80042006, 0x80042007 -> mcause=5/7, mtval=s0
  vsetivli x0, 1, e32, m1, ta, ma
  li s0, 0x80042005
  li a0, 5; mv a1, s0; vle32.v v1, (s0)
  li a0, 7; mv a1, s0; vse32.v v2, (s0)
  li s0, 0x80042006
  li a0, 5; mv a1, s0; vle32.v v1, (s0)
  li a0, 7; mv a1, s0; vse32.v v2, (s0)
  li s0, 0x80042007
  li a0, 5; mv a1, s0; vle32.v v1, (s0)
  li a0, 7; mv a1, s0; vse32.v v2, (s0)
  #  Allow+deny NA4 (0x80042014 RW + 0x80042018 deny):
  vsetivli x0, 1, e16, m1, ta, ma
  li s0, 0x80042017
  li a0, 5; mv a1, s0; vle16.v v1, (s0)
  li a0, 7; mv a1, s0; vse16.v v2, (s0)
  vsetivli x0, 1, e32, m1, ta, ma
  li s0, 0x80042016
  li a0, 5; mv a1, s0; vle32.v v1, (s0)
  li a0, 7; mv a1, s0; vse32.v v2, (s0)
  # Positive controls inside single NA4 0x80042004..0x80042007: vle16/vse16 at 0x80042005 MUST PASS!
  vsetivli x0, 1, e16, m1, ta, ma
  li s0, 0x80042005
  li a0, 0; mv a1, x0; vle16.v v3, (s0)
  ecall

m_finish:
  csrw pmpcfg0, x0
  csrw pmpcfg2, x0
  # Verify sentinel memory at 0x80042000..0x8004200f was NOT corrupted by faulting stores!
  li t0, 0x80042000
  ld t1, 0(t0)
  li t2, 0x1122334455667788
  beq t1, t2, 1f
  ori s2, s2, 0x100
1:
  ld t1, 8(t0)
  li t2, 0x99aabbccddeeff00
  beq t1, t2, 2f
  ori s2, s2, 0x200
2:
  # Expect s1 == 12 faults and s2 == 0 errors; encode result in a2 = (s2 << 8) | s1 (expect 12).
  slli a2, s2, 8
  or a2, a2, s1
  la t0, halt
  csrw mtvec, t0
  ecall

.balign 4
m_trap:
  csrr t0, mcause
  csrr t1, mtval
  li t2, 9
  beq t0, t2, m_go_finish
  addi s1, s1, 1
  beq t0, a0, 3f
  ori s2, s2, 1
3:
  beq t1, a1, 4f
  ori s2, s2, 2
4:
  csrr t0, mepc
  addi t0, t0, 4
  csrw mepc, t0
  mret

m_go_finish:
  li t0, 0x1800
  csrs mstatus, t0
  la t0, m_finish
  csrw mepc, t0
  mret
"""
    return assemble_rvv(asm)


RVV_SPIKE_SUITES = [
    ("spike_rvv_int_zvbb_perm", build_rvv_int_zvbb_perm, 11),
    ("spike_rvv_fp_zvfh_zvfbfmin", build_rvv_fp_zvfh_zvfbfmin, 11),
    ("spike_rvv_lsu_vstart_spec", build_rvv_lsu_vstart_spec, 3),
    ("spike_rvv_sew_lmul_fixed_point", build_rvv_sew_lmul_fixed_point, 11),
    ("spike_rvv_fp_cmp_cvt_wred_bf16", build_rvv_fp_cmp_cvt_wred_bf16, 11),
    ("spike_rvv_gather16_seg_lsu", build_rvv_gather16_seg_lsu, 11),
    ("spike_rvv_illegal_decode_matrix", build_rvv_illegal_decode_matrix, 11),
    ("spike_rvv_h_gstage_vstart", build_rvv_h_gstage_vstart, 3),
    ("spike_rvv_src_overlap", build_rvv_src_overlap, 11),
    ("spike_rvv_wmac_upper_half_overlap", build_rvv_wmac_upper_half_overlap, 11),
    ("spike_rvv_pmp_misaligned_containment", build_rvv_pmp_misaligned_containment, 11),
]
