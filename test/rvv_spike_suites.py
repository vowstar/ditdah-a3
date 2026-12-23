# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""RVV 1.0 + Zvfh + Zvfbfmin + Zvbb + Zvkt + Zcmop Spike tandem test builders."""

from __future__ import annotations

import subprocess
import tempfile
from pathlib import Path

BASE_ADDR = 0x80000000
GCC_MARCH = "rv64gcvh_zba_zbb_zbs_zicond_zcb_zcmop_zfa_zfhmin_zvfh_zvfbfmin_zvbb_zvkt"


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


RVV_SPIKE_SUITES = [
    ("spike_rvv_int_zvbb_perm", build_rvv_int_zvbb_perm, 11),
    ("spike_rvv_fp_zvfh_zvfbfmin", build_rvv_fp_zvfh_zvfbfmin, 11),
    ("spike_rvv_lsu_vstart_spec", build_rvv_lsu_vstart_spec, 3),
]
