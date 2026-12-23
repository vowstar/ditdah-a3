#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""Compiled C + RVV 1.0 LAPACK-style BLAS/Cholesky verification & VLEN=256/512 lint."""

from __future__ import annotations

import argparse
import json
import math
import os
import struct
import subprocess
import sys
import tempfile
import time
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(REPO_ROOT / "test"))

import verify_ooo

GCC_MARCH = "rv64gcv_zba_zbb_zbs_zicond_zvfh_zvbb"

CRT0_S = """\
.section .text.init
.option norvc
.globl _start
_start:
  li t0, 0x2200
  csrs mstatus, t0
  li sp, 0x000f0000
  call main
  mv a0, a0
  ecall
1:
  j 1b
"""

LAPACK_C = r"""
#include <stdint.h>

static inline uint64_t fnv1a_u32(uint64_t h, const float *p, int n) {
  for (int i = 0; i < n; ++i) {
    uint32_t bits;
    __builtin_memcpy(&bits, &p[i], 4);
    h ^= (uint64_t)bits;
    h *= 0x100000001b3ULL;
  }
  return h;
}

static inline uint64_t fnv1a_u64(uint64_t h, const double *p, int n) {
  for (int i = 0; i < n; ++i) {
    uint64_t bits;
    __builtin_memcpy(&bits, &p[i], 8);
    h ^= bits;
    h *= 0x100000001b3ULL;
  }
  return h;
}

/* SGEMM 16x16: C = A * B + C using RVV FP32 vfmacc.vf */
static void sgemm_16x16(const float *A, const float *B, float *C) {
  for (int i = 0; i < 16; ++i) {
    for (int k = 0; k < 16; ++k) {
      float aik = A[i * 16 + k];
      const float *bk = &B[k * 16];
      float *ci = &C[i * 16];
      int n = 16;
      while (n > 0) {
        uint64_t vl;
        __asm__ volatile(
            "vsetvli %0, %1, e32, m1, ta, ma\n"
            "vle32.v v1, (%2)\n"
            "vle32.v v2, (%3)\n"
            "vfmacc.vf v2, %4, v1\n"
            "vse32.v v2, (%3)\n"
            : "=&r"(vl)
            : "r"((uint64_t)n), "r"(bk), "r"(ci), "f"(aik)
            : "memory");
        bk += vl;
        ci += vl;
        n -= (int)vl;
      }
    }
  }
}

/* DGEMM 8x8: C = A * B + C using RVV FP64 vfmacc.vf */
static void dgemm_8x8(const double *A, const double *B, double *C) {
  for (int i = 0; i < 8; ++i) {
    for (int k = 0; k < 8; ++k) {
      double aik = A[i * 8 + k];
      const double *bk = &B[k * 8];
      double *ci = &C[i * 8];
      int n = 8;
      while (n > 0) {
        uint64_t vl;
        __asm__ volatile(
            "vsetvli %0, %1, e64, m1, ta, ma\n"
            "vle64.v v1, (%2)\n"
            "vle64.v v2, (%3)\n"
            "vfmacc.vf v2, %4, v1\n"
            "vse64.v v2, (%3)\n"
            : "=&r"(vl)
            : "r"((uint64_t)n), "r"(bk), "r"(ci), "f"(aik)
            : "memory");
        bk += vl;
        ci += vl;
        n -= (int)vl;
      }
    }
  }
}

/* DAXPY (y = alpha * x + y) and DDOT (vfredusum.vs) over length 64 */
static double daxpy_ddot(double alpha, const double *x, double *y, int n) {
  int rem = n;
  const double *px = x;
  double *py = y;
  while (rem > 0) {
    uint64_t vl;
    __asm__ volatile(
        "vsetvli %0, %1, e64, m1, ta, ma\n"
        "vle64.v v1, (%2)\n"
        "vle64.v v2, (%3)\n"
        "vfmacc.vf v2, %4, v1\n"
        "vse64.v v2, (%3)\n"
        : "=&r"(vl)
        : "r"((uint64_t)rem), "r"(px), "r"(py), "f"(alpha)
        : "memory");
    px += vl;
    py += vl;
    rem -= (int)vl;
  }

  double acc = 0.0;
  rem = n;
  px = x;
  py = y;
  while (rem > 0) {
    uint64_t vl;
    double partial;
    __asm__ volatile(
        "vsetvli %0, %2, e64, m1, ta, ma\n"
        "vle64.v v1, (%3)\n"
        "vle64.v v2, (%4)\n"
        "vfmul.vv v3, v1, v2\n"
        "vfmv.s.f v4, %5\n"
        "vfredusum.vs v5, v3, v4\n"
        "vfmv.f.s %1, v5\n"
        : "=&r"(vl), "=&f"(partial)
        : "r"((uint64_t)rem), "r"(px), "r"(py), "f"(acc)
        : "memory");
    acc = partial;
    px += vl;
    py += vl;
    rem -= (int)vl;
  }
  return acc;
}

/* In-place 8x8 FP64 Cholesky (A = L * L^T) + forward/backward triangular solve */
static void cholesky_trisolve_8x8(double *A, const double *b, double *x) {
  for (int j = 0; j < 8; ++j) {
    double diag = A[j * 8 + j];
    double r;
    __asm__ volatile("fsqrt.d %0, %1" : "=f"(r) : "f"(diag));
    A[j * 8 + j] = r;
    double inv_r = 1.0 / r;
    for (int i = j + 1; i < 8; ++i) {
      A[i * 8 + j] *= inv_r;
    }
    /* Rank-1 trailing update using RVV vfnmsac.vf */
    for (int i = j + 1; i < 8; ++i) {
      double lij = A[i * 8 + j];
      int len = 8 - i;
      const double *src = &A[i * 8 + j];
      double *dst = &A[i * 8 + i];
      /* Update row i, cols i..7: A[i, k] -= L[i, j] * L[k, j] (strided load of col j!) */
      int k = i;
      while (len > 0) {
        uint64_t vl;
        int64_t stride = 8 * 8;
        __asm__ volatile(
            "vsetvli %0, %1, e64, m1, ta, ma\n"
            "vlse64.v v1, (%2), %5\n"
            "vle64.v  v2, (%3)\n"
            "vfnmsac.vf v2, %4, v1\n"
            "vse64.v  v2, (%3)\n"
            : "=&r"(vl)
            : "r"((uint64_t)len), "r"(&A[k * 8 + j]), "r"(&A[i * 8 + k]), "f"(lij), "r"(stride)
            : "memory");
        k += (int)vl;
        len -= (int)vl;
      }
      /* Mirror symmetric lower-triangular storage A[k, i] = A[i, k] */
      for (int kk = i + 1; kk < 8; ++kk) {
        A[kk * 8 + i] = A[i * 8 + kk];
      }
      (void)src;
      (void)dst;
    }
    for (int k = j + 1; k < 8; ++k) {
      A[j * 8 + k] = 0.0;
    }
  }

  /* Forward solve L * y = b */
  double y[8];
  for (int i = 0; i < 8; ++i) {
    double s = b[i];
    for (int k = 0; k < i; ++k) {
      s -= A[i * 8 + k] * y[k];
    }
    y[i] = s / A[i * 8 + i];
  }
  /* Backward solve L^T * x = y */
  for (int i = 7; i >= 0; --i) {
    double s = y[i];
    for (int k = i + 1; k < 8; ++k) {
      s -= A[k * 8 + i] * x[k];
    }
    x[i] = s / A[i * 8 + i];
  }
}

static float  sA[16 * 16], sB[16 * 16], sC[16 * 16];
static double dA[8 * 8],   dB[8 * 8],   dC[8 * 8];
static double vx[64],      vy[64];
static double cL[8 * 8],   cA[8 * 8],   cb[8], cx[8];
static uint64_t lr_buf[4] __attribute__((aligned(64)));

/* Verify same-hart LR/SC reservation is invalidated by a local vector store. */
static uint64_t test_lr_vse_sc(void) {
  lr_buf[0] = 0x1111222233334444ULL;
  lr_buf[1] = 0x5555666677778888ULL;
  uint64_t vec_val = 0xdeadbeefcafebabeULL;
  uint64_t sc_val  = 0x0badc0de0badc0deULL;
  uint64_t lr_rd = 0, sc_rc = 0;
  __asm__ volatile(
      "vsetivli x0, 2, e64, m1, ta, ma\n"
      "vmv.v.x v1, %3\n"
      "lr.d %0, (%2)\n"
      "vse64.v v1, (%2)\n"
      "sc.d %1, %4, (%2)\n"
      : "=&r"(lr_rd), "=&r"(sc_rc)
      : "r"(lr_buf), "r"(vec_val), "r"(sc_val)
      : "memory");
  return (lr_rd == 0x1111222233334444ULL && sc_rc != 0 && lr_buf[0] == vec_val) ? 1ULL : 0ULL;
}

uint64_t main(void) {
  for (int i = 0; i < 16; ++i) {
    for (int j = 0; j < 16; ++j) {
      sA[i * 16 + j] = (float)(((i * 5 + j * 3) % 11) - 5) * 0.25f;
      sB[i * 16 + j] = (float)(((i * 7 + j * 2) % 9) - 4) * 0.5f;
      sC[i * 16 + j] = (float)((i + j) % 5) * 0.25f;
    }
  }
  sgemm_16x16(sA, sB, sC);
  uint64_t h_sgemm = fnv1a_u32(0xcbf29ce484222325ULL, sC, 256);

  for (int i = 0; i < 8; ++i) {
    for (int j = 0; j < 8; ++j) {
      dA[i * 8 + j] = (double)(((i * 3 + j * 5) % 13) - 6) * 0.25;
      dB[i * 8 + j] = (double)(((i * 2 + j * 7) % 11) - 5) * 0.5;
      dC[i * 8 + j] = (double)(i - j) * 0.125;
    }
  }
  dgemm_8x8(dA, dB, dC);
  uint64_t h_dgemm = fnv1a_u64(0xcbf29ce484222325ULL, dC, 64);

  for (int i = 0; i < 64; ++i) {
    vx[i] = (double)((i % 9) - 4) * 0.25;
    vy[i] = (double)((i % 7) - 3) * 0.5;
  }
  double dot = daxpy_ddot(1.5, vx, vy, 64);
  uint64_t h_daxpy = fnv1a_u64(0xcbf29ce484222325ULL, vy, 64);
  uint64_t h_ddot  = fnv1a_u64(0xcbf29ce484222325ULL, &dot, 1);

  /* Construct exact SPD matrix A = L_true * L_true^T with dyadic L_true */
  for (int i = 0; i < 8; ++i) {
    for (int j = 0; j < 8; ++j) {
      if (i == j) cL[i * 8 + j] = 2.0 + 0.5 * (double)(i % 3);
      else if (i > j) cL[i * 8 + j] = 0.25 * (double)(((i + j) % 3) - 1);
      else cL[i * 8 + j] = 0.0;
    }
  }
  for (int i = 0; i < 8; ++i) {
    for (int j = 0; j < 8; ++j) {
      double s = 0.0;
      for (int k = 0; k < 8; ++k) s += cL[i * 8 + k] * cL[j * 8 + k];
      cA[i * 8 + j] = s;
    }
  }
  /* Choose exact solution x_true[i] = (i - 3) * 0.5 and form b = A * x_true */
  for (int i = 0; i < 8; ++i) {
    double s = 0.0;
    for (int j = 0; j < 8; ++j) s += cA[i * 8 + j] * ((double)(j - 3) * 0.5);
    cb[i] = s;
  }
  cholesky_trisolve_8x8(cA, cb, cx);
  uint64_t h_chol = fnv1a_u64(0xcbf29ce484222325ULL, cA, 64);
  uint64_t h_x    = fnv1a_u64(0xcbf29ce484222325ULL, cx, 8);

  uint64_t lr_vec_ok = test_lr_vse_sc();

  /* Expose per-kernel checksums in s1..s7 and combined hash in a0, then terminate via ecall. */
  uint64_t combined = h_sgemm ^ (h_dgemm << 1) ^ (h_daxpy << 2) ^ (h_ddot << 3) ^ (h_chol << 4) ^ (h_x << 5);
  register uint64_t r_a0 __asm__("a0") = combined;
  register uint64_t r_s1 __asm__("s1") = h_sgemm;
  register uint64_t r_s2 __asm__("s2") = h_dgemm;
  register uint64_t r_s3 __asm__("s3") = h_daxpy;
  register uint64_t r_s4 __asm__("s4") = h_ddot;
  register uint64_t r_s5 __asm__("s5") = h_chol;
  register uint64_t r_s6 __asm__("s6") = h_x;
  register uint64_t r_s7 __asm__("s7") = lr_vec_ok;
  __asm__ volatile("ecall"
                   :
                   : "r"(r_a0), "r"(r_s1), "r"(r_s2), "r"(r_s3), "r"(r_s4), "r"(r_s5), "r"(r_s6), "r"(r_s7)
                   : "memory");
  return combined;
}
"""


def _fnv1a_f32(vals: list[float]) -> int:
    h = 0xCBF29CE484222325
    for v in vals:
        bits = struct.unpack("<I", struct.pack("<f", v))[0]
        h = ((h ^ bits) * 0x100000001B3) & 0xFFFFFFFFFFFFFFFF
    return h


def _fnv1a_f64(vals: list[float]) -> int:
    h = 0xCBF29CE484222325
    for v in vals:
        bits = struct.unpack("<Q", struct.pack("<d", v))[0]
        h = ((h ^ bits) * 0x100000001B3) & 0xFFFFFFFFFFFFFFFF
    return h


def compute_golden_checksums() -> dict[str, int]:
    """Compute exact IEEE-754 Python golden checksums for all 4 LAPACK/BLAS kernels."""
    def f32(x: float) -> float:
        return struct.unpack("<f", struct.pack("<f", x))[0]

    # 1. SGEMM 16x16 (dyadic inputs -> exact FP32 FMA).
    sA = [f32((((i * 5 + j * 3) % 11) - 5) * 0.25) for i in range(16) for j in range(16)]
    sB = [f32((((i * 7 + j * 2) % 9) - 4) * 0.5) for i in range(16) for j in range(16)]
    sC = [f32(((i + j) % 5) * 0.25) for i in range(16) for j in range(16)]
    for i in range(16):
        for k in range(16):
            aik = sA[i * 16 + k]
            for j in range(16):
                sC[i * 16 + j] = f32(math.fma(aik, sB[k * 16 + j], sC[i * 16 + j]))
    h_sgemm = _fnv1a_f32(sC)

    # 2. DGEMM 8x8.
    dA = [(((i * 3 + j * 5) % 13) - 6) * 0.25 for i in range(8) for j in range(8)]
    dB = [(((i * 2 + j * 7) % 11) - 5) * 0.5 for i in range(8) for j in range(8)]
    dC = [(i - j) * 0.125 for i in range(8) for j in range(8)]
    for i in range(8):
        for k in range(8):
            aik = dA[i * 8 + k]
            for j in range(8):
                dC[i * 8 + j] = math.fma(aik, dB[k * 8 + j], dC[i * 8 + j])
    h_dgemm = _fnv1a_f64(dC)

    # 3. DAXPY + DDOT (length 64).
    vx = [((i % 9) - 4) * 0.25 for i in range(64)]
    vy = [((i % 7) - 3) * 0.5 for i in range(64)]
    for i in range(64):
        vy[i] = math.fma(1.5, vx[i], vy[i])
    dot = 0.0
    for i in range(64):
        dot += vx[i] * vy[i]
    h_daxpy = _fnv1a_f64(vy)
    h_ddot = _fnv1a_f64([dot])

    # 4. Cholesky 8x8 + Triangular Solve.
    cL = [
        (2.0 + 0.5 * (i % 3)) if i == j else (0.25 * (((i + j) % 3) - 1) if i > j else 0.0)
        for i in range(8)
        for j in range(8)
    ]
    cA = [0.0] * 64
    for i in range(8):
        for j in range(8):
            s = 0.0
            for k in range(8):
                s += cL[i * 8 + k] * cL[j * 8 + k]
            cA[i * 8 + j] = s
    cb = [sum(cA[i * 8 + j] * ((j - 3) * 0.5) for j in range(8)) for i in range(8)]

    for j in range(8):
        r = math.sqrt(cA[j * 8 + j])
        cA[j * 8 + j] = r
        inv_r = 1.0 / r
        for i in range(j + 1, 8):
            cA[i * 8 + j] *= inv_r
        for i in range(j + 1, 8):
            lij = cA[i * 8 + j]
            for k in range(i, 8):
                cA[i * 8 + k] = math.fma(-lij, cA[k * 8 + j], cA[i * 8 + k])
            for kk in range(i + 1, 8):
                cA[kk * 8 + i] = cA[i * 8 + kk]
        for k in range(j + 1, 8):
            cA[j * 8 + k] = 0.0

    y = [0.0] * 8
    for i in range(8):
        s = cb[i]
        for k in range(i):
            s -= cA[i * 8 + k] * y[k]
        y[i] = s / cA[i * 8 + i]
    x = [0.0] * 8
    for i in range(7, -1, -1):
        s = y[i]
        for k in range(i + 1, 8):
            s -= cA[k * 8 + i] * x[k]
        x[i] = s / cA[i * 8 + i]

    h_chol = _fnv1a_f64(cA)
    h_x = _fnv1a_f64(x)
    combined = (
        h_sgemm
        ^ ((h_dgemm << 1) & 0xFFFFFFFFFFFFFFFF)
        ^ ((h_daxpy << 2) & 0xFFFFFFFFFFFFFFFF)
        ^ ((h_ddot << 3) & 0xFFFFFFFFFFFFFFFF)
        ^ ((h_chol << 4) & 0xFFFFFFFFFFFFFFFF)
        ^ ((h_x << 5) & 0xFFFFFFFFFFFFFFFF)
    )
    return {
        "sgemm": h_sgemm,
        "dgemm": h_dgemm,
        "daxpy": h_daxpy,
        "ddot": h_ddot,
        "cholesky": h_chol,
        "trisolve": h_x,
        "lr_vse_sc_inv": 1,
        "combined": combined,
    }


def compile_lapack_bin(work: Path) -> Path:
    crt0 = work / "crt0.s"
    src_c = work / "lapack.c"
    ld_s = work / "link.ld"
    elf = work / "lapack.elf"
    raw = work / "lapack.bin"
    crt0.write_text(CRT0_S, encoding="utf-8")
    src_c.write_text(LAPACK_C, encoding="utf-8")
    ld_s.write_text(
        """\
ENTRY(_start)
SECTIONS {
  . = 0x0;
  .text : { *(.text.init) *(.text*) }
  .rodata : { *(.rodata*) }
  .data : { *(.data*) }
  .bss : { *(.bss*) *(COMMON) }
}
""",
        encoding="utf-8",
    )
    subprocess.run(
        [
            "riscv64-unknown-elf-gcc",
            "-O2",
            f"-march={GCC_MARCH}",
            "-mabi=lp64d",
            "-ffreestanding",
            "-nostdlib",
            "-nostartfiles",
            "-fno-builtin",
            "-T",
            str(ld_s),
            str(crt0),
            str(src_c),
            "-o",
            str(elf),
        ],
        check=True,
    )
    subprocess.run(["riscv64-unknown-elf-objcopy", "-O", "binary", str(elf), str(raw)], check=True)
    return raw


def check_vlen_lint(work: Path, vlen: int, dlen: int, mem_bits: int) -> dict[str, object]:
    rtl_dir = work / f"rtl_vlen{vlen}"
    cfg = work / f"cfg_vlen{vlen}.json"
    cfg.write_text(
        json.dumps(
            {
                "enableVector": True,
                "vectorVlen": vlen,
                "vectorDlen": dlen,
                "vectorMemBits": mem_bits,
                "vectorFmaPipes": 2,
            },
            indent=2,
        )
        + "\n",
        encoding="utf-8",
    )
    t0 = time.monotonic()
    subprocess.run(
        [
            "build-ditdah-a3",
            "--top",
            "DitDahA3",
            "--config",
            str(cfg),
            "--no-trace",
            "--no-formal-layers",
            "--output",
            str(rtl_dir),
        ],
        cwd=REPO_ROOT,
        check=True,
    )
    t_gen = time.monotonic() - t0
    waiver = [str(REPO_ROOT / "rtl" / "hardfloat_lint.vlt")]
    t1 = time.monotonic()
    subprocess.run(
        [
            "verilator",
            "--lint-only",
            "-Wall",
            "-Wno-DECLFILENAME",
            "-Wno-UNUSED",
            "-Wno-PINCONNECTEMPTY",
            *waiver,
            "--top-module",
            "DitDahA3",
            "-f",
            str(rtl_dir / "filelist.f"),
        ],
        cwd=rtl_dir,
        check=True,
    )
    t_lint = time.monotonic() - t1
    print(
        f"PASS vlen_param VLEN={vlen} DLEN={dlen} memBits={mem_bits} "
        f"Verilator -Wall 0 warnings (gen={t_gen:.2f}s lint={t_lint:.2f}s)"
    )
    return {
        "vlen": vlen,
        "dlen": dlen,
        "memBits": mem_bits,
        "rtl_gen_s": round(t_gen, 3),
        "lint_s": round(t_lint, 3),
        "status": "PASS",
    }


def extract_final_regs(trace_path: Path) -> tuple[dict[int, int], list[dict]]:
    regs = {i: 0 for i in range(32)}
    events = [json.loads(line) for line in trace_path.read_text().splitlines() if line.strip()]
    for e in events:
        if not e["trap"] and e["rd_write"] and e["rd"] != 0:
            regs[e["rd"]] = e["value"]
    return regs, events


def verify_checksums(regs: dict[int, int], golden: dict[str, int]) -> None:
    mapping = [
        ("sgemm", 9),
        ("dgemm", 18),
        ("daxpy", 19),
        ("ddot", 20),
        ("cholesky", 21),
        ("trisolve", 22),
        ("lr_vse_sc_inv", 23),
        ("combined", 10),
    ]
    for name, reg in mapping:
        got = regs[reg]
        exp = golden[name]
        if got != exp:
            raise AssertionError(f"LAPACK {name} (x{reg}) mismatch: dut=0x{got:016x} golden=0x{exp:016x}")


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, default=REPO_ROOT / "result" / "verify-vector")
    args = parser.parse_args()

    golden = compute_golden_checksums()
    report: dict[str, object] = {"golden_checksums": {k: hex(v) for k, v in golden.items()}}

    with tempfile.TemporaryDirectory(prefix="ditdah-a3-vec-") as tmp:
        work = Path(tmp)
        rtl_dir = work / "rtl"

        t0 = time.monotonic()
        subprocess.run(
            ["build-ditdah-a3", "--top", "DitDahA3", "--trace", "--no-formal-layers", "--output", str(rtl_dir)],
            cwd=REPO_ROOT,
            check=True,
        )
        t_rtl = time.monotonic() - t0

        tb_sv = work / "DitDahA3Tb.sv"
        sim_cpp = work / "sim_main.cpp"
        tb_sv.write_text(verify_ooo.TB_SV, encoding="utf-8")
        sim_cpp.write_text(verify_ooo.SIM_CPP, encoding="utf-8")

        sv_files = [str(rtl_dir / n) for n in (rtl_dir / "filelist.f").read_text().splitlines() if n.strip()]
        dv_files = [str(rtl_dir / "dv" / n) for n in (rtl_dir / "dv" / "filelist.f").read_text().splitlines() if n.strip()]
        waiver = [str(REPO_ROOT / "rtl" / "hardfloat_lint.vlt")]

        t1 = time.monotonic()
        subprocess.run(
            [
                "verilator",
                "--cc",
                "--exe",
                "--build",
                "-j",
                os.environ.get("VERILATOR_JOBS", "4"),
                "--top-module",
                "DitDahA3Tb",
                "-O1",
                "-CFLAGS",
                "-O1",
                "-Wno-WIDTH",
                "-Wno-UNUSED",
                "-Wno-UNOPTFLAT",
                "-Wno-DECLFILENAME",
                *waiver,
                "-I" + str(rtl_dir / "dv"),
                *sv_files,
                *dv_files,
                str(tb_sv),
                str(sim_cpp),
                "--Mdir",
                str(work / "obj"),
            ],
            cwd=work,
            check=True,
        )
        t_compile = time.monotonic() - t1
        sim_bin = work / "obj" / "VDitDahA3Tb"

        prog_bin = compile_lapack_bin(work)
        trace_path = work / "lapack.jsonl"
        ts = time.monotonic()
        proc = subprocess.run(
            [str(sim_bin), str(prog_bin), str(trace_path), "2000000", "0", "0"],
            check=True,
            capture_output=True,
            text=True,
        )
        t_sim = time.monotonic() - ts
        stats = json.loads(proc.stdout.strip().splitlines()[-1])

        regs, events = extract_final_regs(trace_path)
        assert events and events[-1]["trap"] == 1 and events[-1]["cause"] == 11, (
            f"Expected clean ECALL termination, got {events[-1] if events else None}"
        )
        verify_checksums(regs, golden)

        print(
            f"PASS lapack_rvv_blas_cholesky retired={stats['retired']:6d} cycles={stats['cycles']:6d} "
            f"ipc={stats['ipc']:.3f} max_ret={stats['max_retire_width']} "
            f"checksum=0x{regs[10]:016x} (sim={t_sim:.3f}s)"
        )

        # Negative self-control: 1-bit checksum corruption MUST be caught.
        corrupted = dict(regs)
        corrupted[10] ^= 1
        caught = False
        try:
            verify_checksums(corrupted, golden)
        except AssertionError:
            caught = True
        if not caught:
            raise RuntimeError("LAPACK negative control failed to catch 1-bit corruption")
        print("PASS negative_control:corrupt_lapack_checksum (mismatch caught)")

        # VLEN=256 and VLEN=512 elaboration + Verilator -Wall parameterizability checks.
        vlen_checks = [
            check_vlen_lint(work, 256, 256, 256),
            check_vlen_lint(work, 512, 256, 256),
        ]

        report.update(
            {
                "rtl_gen_s": round(t_rtl, 3),
                "compile_s": round(t_compile, 3),
                "lapack": {
                    "retired": stats["retired"],
                    "cycles": stats["cycles"],
                    "ipc": stats["ipc"],
                    "max_retire_width": stats["max_retire_width"],
                    "sim_s": round(t_sim, 3),
                    "checksum": hex(regs[10]),
                    "status": "PASS",
                },
                "negative_control": "CAUGHT",
                "vlen_lint": vlen_checks,
            }
        )

    args.output.mkdir(parents=True, exist_ok=True)
    out_path = args.output / "verify_vector.json"
    out_path.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
    print(f"All RVV 1.0 LAPACK & VLEN=256/512 verification checks passed -> {out_path}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
