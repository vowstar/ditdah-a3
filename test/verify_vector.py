#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""Compiled C + RVV 1.0 LAPACK, VLEN=256/DLEN=256 wide datapath, and timer-IRQ preemption verification."""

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


def _build_vec_sim_cpp() -> str:
    """Extend verify_ooo.SIM_CPP with deterministic periodic timer-IRQ scheduling & telemetry."""
    src = verify_ooo.SIM_CPP
    replacements = [
        (
            "  int stop_mode = (argc >= 6) ? std::atoi(argv[5]) : 0; // 0=first trap, 1=cause 3/11, 2=irq+ebreak",
            "  int stop_mode = (argc >= 6) ? std::atoi(argv[5]) : 0; // 0=first trap, 1=cause 3/11, 2=irq+ebreak\n"
            "  uint64_t irq_start = (argc >= 7) ? std::strtoull(argv[6], nullptr, 10) : 0ULL;\n"
            "  uint64_t irq_period = (argc >= 8) ? std::strtoull(argv[7], nullptr, 10) : 0ULL;\n"
            "  uint64_t next_irq_cyc = (irq_start > 0ULL) ? irq_start : ~0ULL;\n"
            "  uint64_t timer_irqs_taken = 0ULL;",
        ),
        (
            "    if (stop_mode == 2) {\n"
            "      dut->irq_timer      = (!irq_t_done && cyc >= 120) ? 1 : 0;\n"
            "      dut->irq_software   = (!irq_s_done && cyc >= 240) ? 1 : 0;\n"
            "      dut->irq_external_m = (!irq_e_done && cyc >= 360) ? 1 : 0;\n"
            "    }",
            "    if (stop_mode == 2) {\n"
            "      dut->irq_timer      = (!irq_t_done && cyc >= 120) ? 1 : 0;\n"
            "      dut->irq_software   = (!irq_s_done && cyc >= 240) ? 1 : 0;\n"
            "      dut->irq_external_m = (!irq_e_done && cyc >= 360) ? 1 : 0;\n"
            "    }\n"
            "    if (irq_start > 0ULL) {\n"
            "      dut->irq_timer = (cyc >= next_irq_cyc) ? 1 : 0;\n"
            "    }",
        ),
        (
            "        if (!trp) total_retired++;\n"
            "        if (trp) {\n"
            "          if (stop_mode == 2) {",
            "        if (!trp) {\n"
            "          total_retired++;\n"
            "          if (irq_start > 0ULL && insn == 0x30200073u) {\n"
            "            next_irq_cyc = (irq_period > 0ULL) ? (cyc + irq_period) : ~0ULL;\n"
            "          }\n"
            "        }\n"
            "        if (trp) {\n"
            "          if (irq_start > 0ULL && cause == 0x8000000000000007ULL) {\n"
            "            timer_irqs_taken++;\n"
            "            next_irq_cyc = ~0ULL;\n"
            "          }\n"
            "          if (stop_mode == 2) {",
        ),
        (
            '    "{\\"retired\\":%llu,\\"cycles\\":%llu,\\"max_retire_width\\":%llu,\\"trapped\\":%d,\\"ipc\\":%.4f}\\n",\n'
            "    (unsigned long long)total_retired,\n"
            "    (unsigned long long)(active_cycles > 0 ? active_cycles : 1),\n"
            "    (unsigned long long)max_retire_width,\n"
            "    saw_stop ? 1 : 0,\n"
            "    double(total_retired) / double(active_cycles > 0 ? active_cycles : 1)\n"
            "  );",
            '    "{\\"retired\\":%llu,\\"cycles\\":%llu,\\"max_retire_width\\":%llu,\\"trapped\\":%d,\\"ipc\\":%.4f,\\"timer_irqs\\":%llu}\\n",\n'
            "    (unsigned long long)total_retired,\n"
            "    (unsigned long long)(active_cycles > 0 ? active_cycles : 1),\n"
            "    (unsigned long long)max_retire_width,\n"
            "    saw_stop ? 1 : 0,\n"
            "    double(total_retired) / double(active_cycles > 0 ? active_cycles : 1),\n"
            "    (unsigned long long)timer_irqs_taken\n"
            "  );",
        ),
    ]
    for old, new in replacements:
        if old not in src:
            raise RuntimeError(f"Expected snippet not found in verify_ooo.SIM_CPP: {old[:60]!r}")
        src = src.replace(old, new, 1)
    return src


VLEN256_WIDE_C = r"""
#include <stdint.h>

static inline uint64_t fnv1a_bytes(uint64_t h, const uint8_t *p, int n) {
  for (int i = 0; i < n; ++i) {
    h ^= (uint64_t)p[i];
    h *= 0x100000001b3ULL;
  }
  return h;
}

static inline uint64_t fnv1a_u32(uint64_t h, const uint32_t *p, int n) {
  for (int i = 0; i < n; ++i) {
    h ^= (uint64_t)p[i];
    h *= 0x100000001b3ULL;
  }
  return h;
}

static inline uint64_t fnv1a_u64(uint64_t h, const uint64_t *p, int n) {
  for (int i = 0; i < n; ++i) {
    h ^= p[i];
    h *= 0x100000001b3ULL;
  }
  return h;
}

static uint8_t  buf8_src[256] __attribute__((aligned(64)));
static uint8_t  buf8_dst[256] __attribute__((aligned(64)));
static uint8_t  align_src[192] __attribute__((aligned(64)));
static uint8_t  align_dst[192] __attribute__((aligned(64)));
static uint32_t stride_buf[64] __attribute__((aligned(64)));
static uint32_t idx_src[16] __attribute__((aligned(64)));
static uint32_t idx_dst[16] __attribute__((aligned(64)));
static uint32_t whole_buf[32] __attribute__((aligned(64)));
static uint32_t seg_buf[64] __attribute__((aligned(64)));
static uint32_t perm_out[16] __attribute__((aligned(64)));
static double   fp64_in[8] __attribute__((aligned(64)));

uint64_t main(void) {
  uint64_t vlenb = 0;
  __asm__ volatile("csrr %0, vlenb" : "=r"(vlenb));

  /* 1. e8, m8 full 256-byte vector op + wide alignment sweep across 32B/64B boundaries. */
  uint64_t h_align = 0xcbf29ce484222325ULL;
  for (int i = 0; i < 256; ++i) buf8_src[i] = (uint8_t)((i * 7 + 13) & 0xff);
  __asm__ volatile(
      "li t0, 256\n"
      "vsetvli x0, t0, e8, m8, ta, ma\n"
      "vle8.v v8, (%0)\n"
      "vadd.vi v8, v8, 5\n"
      "vse8.v v8, (%1)\n"
      :
      : "r"(buf8_src), "r"(buf8_dst)
      : "t0", "memory");
  h_align = fnv1a_bytes(h_align, buf8_dst, 256);

  for (int i = 0; i < 192; ++i) align_src[i] = (uint8_t)((i * 11 + 3) & 0xff);
  static const int e8_offs[] = {0, 1, 2, 3, 4, 7, 8, 15, 16, 24, 31, 32, 33, 48, 60};
  for (int t = 0; t < 15; ++t) {
    int off = e8_offs[t];
    for (int i = 0; i < 192; ++i) align_dst[i] = 0;
    __asm__ volatile(
        "li t0, 32\n"
        "vsetvli x0, t0, e8, m1, ta, ma\n"
        "vle8.v v4, (%0)\n"
        "vxor.vi v4, v4, 15\n"
        "vse8.v v4, (%1)\n"
        :
        : "r"(align_src + off), "r"(align_dst + off)
        : "t0", "memory");
    h_align = fnv1a_bytes(h_align, align_dst + off, 32);
  }
  static const int e32_offs[] = {0, 4, 8, 16, 24, 32, 48, 60};
  for (int t = 0; t < 8; ++t) {
    int off = e32_offs[t];
    for (int i = 0; i < 192; ++i) align_dst[i] = 0;
    __asm__ volatile(
        "vsetivli x0, 8, e32, m1, ta, ma\n"
        "vle32.v v4, (%0)\n"
        "vadd.vi v4, v4, 9\n"
        "vse32.v v4, (%1)\n"
        :
        : "r"(align_src + off), "r"(align_dst + off)
        : "memory");
    h_align = fnv1a_bytes(h_align, align_dst + off, 32);
  }
  static const int e64_offs[] = {0, 8, 16, 24, 32, 48, 56};
  for (int t = 0; t < 7; ++t) {
    int off = e64_offs[t];
    for (int i = 0; i < 192; ++i) align_dst[i] = 0;
    __asm__ volatile(
        "vsetivli x0, 4, e64, m1, ta, ma\n"
        "vle64.v v4, (%0)\n"
        "vadd.vi v4, v4, 3\n"
        "vse64.v v4, (%1)\n"
        :
        : "r"(align_src + off), "r"(align_dst + off)
        : "memory");
    h_align = fnv1a_bytes(h_align, align_dst + off, 32);
  }

  /* 2. Wide 256-bit strided, indexed, whole-register (vs2r/vl2r), and segment (nf=4) LSU. */
  uint64_t h_lsu = 0xcbf29ce484222325ULL;
  for (int i = 0; i < 8; ++i) idx_src[i] = (uint32_t)(0x1000u + i * 19u);
  for (int i = 0; i < 64; ++i) stride_buf[i] = 0;
  __asm__ volatile(
      "vsetivli x0, 8, e32, m1, ta, ma\n"
      "vle32.v v1, (%0)\n"
      "li t0, 12\n"
      "vsse32.v v1, (%1), t0\n"
      "vlse32.v v2, (%1), t0\n"
      "addi t1, %1, 84\n"
      "li t2, -12\n"
      "vlse32.v v3, (t1), t2\n"
      "vse32.v v2, (%2)\n"
      "vse32.v v3, (%3)\n"
      :
      : "r"(idx_src), "r"(stride_buf), "r"(perm_out), "r"(perm_out + 8)
      : "t0", "t1", "t2", "memory");
  h_lsu = fnv1a_u32(h_lsu, perm_out, 16);

  static const uint32_t byte_idx[8] = {28, 4, 24, 8, 20, 12, 16, 0};
  for (int i = 0; i < 8; ++i) idx_dst[i] = 0;
  __asm__ volatile(
      "vsetivli x0, 8, e32, m1, ta, ma\n"
      "vle32.v v5, (%0)\n"
      "vluxei32.v v6, (%1), v5\n"
      "vsoxei32.v v6, (%2), v5\n"
      "vloxei32.v v7, (%2), v5\n"
      "vse32.v v7, (%3)\n"
      :
      : "r"(byte_idx), "r"(idx_src), "r"(idx_dst), "r"(perm_out)
      : "memory");
  h_lsu = fnv1a_u32(h_lsu, perm_out, 8);
  h_lsu = fnv1a_u32(h_lsu, idx_dst, 8);

  /* Whole-register 2-reg (64B) & segment nf=4 (128B) across 256-bit registers. */
  __asm__ volatile(
      "vsetivli x0, 8, e32, m1, ta, ma\n"
      "vid.v v8\n"
      "vadd.vi v9,  v8, 10\n"
      "vadd.vi v10, v8, 11\n"
      "vadd.vi v11, v8, 12\n"
      "vs2r.v v8, (%0)\n"
      "vl2re32.v v16, (%0)\n"
      "vse32.v v16, (%2)\n"
      "vse32.v v17, (%3)\n"
      "vsseg4e32.v v8, (%1)\n"
      "vlseg4e32.v v20, (%1)\n"
      :
      : "r"(whole_buf), "r"(seg_buf), "r"(perm_out), "r"(perm_out + 8)
      : "memory");
  h_lsu = fnv1a_u32(h_lsu, perm_out, 16);
  __asm__ volatile(
      "vsetivli x0, 8, e32, m1, ta, ma\n"
      "vse32.v v20, (%0)\n"
      "vse32.v v23, (%1)\n"
      :
      : "r"(perm_out), "r"(perm_out + 8)
      : "memory");
  h_lsu = fnv1a_u32(h_lsu, perm_out, 16);

  /* 3. Cross-lane 256-bit permutes (slides, vrgather, vrgatherei16, vcompress) & reductions. */
  uint64_t h_perm = 0xcbf29ce484222325ULL;
  static const uint32_t gidx32[8] = {7, 5, 3, 1, 6, 4, 2, 0};
  static const uint16_t gidx16[8] = {6, 7, 4, 5, 2, 3, 0, 1};
  uint64_t red_sum = 0, wred_sum = 0;
  __asm__ volatile(
      "vsetivli x0, 8, e16, mf2, ta, ma\n"
      "vle16.v v14, (%1)\n"
      "vsetivli x0, 8, e32, m1, tu, mu\n"
      "vid.v v1\n"
      "vadd.vi v1, v1, 10\n"       /* [10, 11, 12, 13, 14, 15, 16, 17] */
      "li t0, 100\n"
      "vadd.vx v2, v1, t0\n"       /* sentinel [110..117] */
      "vslideup.vi v2, v1, 3\n"
      "vslidedown.vi v3, v1, 3\n"
      "li t1, 99\n"
      "vslide1up.vx v4, v1, t1\n"
      "li t2, 88\n"
      "vslide1down.vx v5, v1, t2\n"
      "vle32.v v13, (%0)\n"
      "vrgather.vv v6, v1, v13\n"
      "vrgatherei16.vv v7, v1, v14\n"
      "li t3, 0xb5\n"              /* 0b10110101 -> elements 0,2,4,5,7 */
      "vmv.s.x v0, t3\n"
      "vmv.v.i v8, 0\n"
      "vcompress.vm v8, v1, v0\n"
      "vmv.s.x v9, x0\n"
      "vredsum.vs v10, v1, v9\n"
      "vsetivli x0, 1, e64, m1, ta, ma\n"
      "vmv.s.x v11, x0\n"
      "vsetivli x0, 8, e32, m1, ta, ma\n"
      "vwredsum.vs v12, v1, v11\n"
      :
      : "r"(gidx32), "r"(gidx16)
      : "t0", "t1", "t2", "t3", "memory");
  /* Extract red_sum / wred_sum cleanly via output operands. */
  __asm__ volatile(
      "vsetivli x0, 8, e32, m1, ta, ma\n"
      "vmv.x.s %0, v10\n"
      "vse32.v v2, (%2)\n"
      "vse32.v v3, (%3)\n"
      "vsetivli x0, 1, e64, m1, ta, ma\n"
      "vmv.x.s %1, v12\n"
      : "=&r"(red_sum), "=&r"(wred_sum)
      : "r"(perm_out), "r"(perm_out + 8)
      : "memory");
  h_perm = fnv1a_u32(h_perm, perm_out, 16);
  __asm__ volatile(
      "vsetivli x0, 8, e32, m1, ta, ma\n"
      "vse32.v v4, (%0)\n"
      "vse32.v v5, (%1)\n"
      :
      : "r"(perm_out), "r"(perm_out + 8)
      : "memory");
  h_perm = fnv1a_u32(h_perm, perm_out, 16);
  __asm__ volatile(
      "vsetivli x0, 8, e32, m1, ta, ma\n"
      "vse32.v v6, (%0)\n"
      "vse32.v v7, (%1)\n"
      :
      : "r"(perm_out), "r"(perm_out + 8)
      : "memory");
  h_perm = fnv1a_u32(h_perm, perm_out, 16);
  __asm__ volatile(
      "vsetivli x0, 8, e32, m1, ta, ma\n"
      "vse32.v v8, (%0)\n"
      :
      : "r"(perm_out)
      : "memory");
  h_perm = fnv1a_u32(h_perm, perm_out, 8);
  h_perm = fnv1a_u64(h_perm, &red_sum, 1);
  h_perm = fnv1a_u64(h_perm, &wred_sum, 1);

  /* FP64 ordered reduction across all 4 64-bit lanes (VLEN=256, e64, m1, vl=4). */
  fp64_in[0] = 1.5;
  fp64_in[1] = -2.25;
  fp64_in[2] = 3.75;
  fp64_in[3] = 4.5;
  double seed = 0.5, fsum = 0.0;
  __asm__ volatile(
      "vsetivli x0, 4, e64, m1, ta, ma\n"
      "vle64.v v1, (%1)\n"
      "vfmv.s.f v2, %2\n"
      "vfredosum.vs v3, v1, v2\n"
      "vfmv.f.s %0, v3\n"
      : "=&f"(fsum)
      : "r"(fp64_in), "f"(seed)
      : "memory");
  uint64_t fsum_bits = 0;
  __builtin_memcpy(&fsum_bits, &fsum, 8);
  h_perm = fnv1a_u64(h_perm, &fsum_bits, 1);

  uint64_t combined = vlenb ^ (h_align << 1) ^ (h_lsu << 2) ^ (h_perm << 3);
  register uint64_t r_a0 __asm__("a0") = combined;
  register uint64_t r_s1 __asm__("s1") = vlenb;
  register uint64_t r_s2 __asm__("s2") = h_align;
  register uint64_t r_s3 __asm__("s3") = h_lsu;
  register uint64_t r_s4 __asm__("s4") = h_perm;
  __asm__ volatile("ecall"
                   :
                   : "r"(r_a0), "r"(r_s1), "r"(r_s2), "r"(r_s3), "r"(r_s4)
                   : "memory");
  return combined;
}
"""


PREEMPT_CRT0_S = """\
.section .text.init
.option norvc
.globl _start
.globl vec_irq_handler
.globl g_irq_save_frame
_start:
  li t0, 0x2200
  csrs mstatus, t0
  li t0, 0xfe
  slli t0, t0, 56
  csrw 0x30c, t0
  la t0, g_irq_save_frame
  csrw mscratch, t0
  la t0, vec_irq_handler
  csrw mtvec, t0
  li sp, 0x000f0000
  call main
  csrci mstatus, 8
  ecall
1:
  j 1b

.balign 64
vec_irq_handler:
  csrrw t0, mscratch, t0
  sd t1, 8(t0)
  sd t2, 16(t0)
  sd t3, 24(t0)
  sd t4, 32(t0)
  sd t5, 40(t0)
  sd t6, 48(t0)
  csrr t1, mcause
  bgez t1, vec_sync_trap
  csrr t1, vstart
  sd t1, 56(t0)
  csrr t2, vl
  sd t2, 64(t0)
  csrr t3, vtype
  sd t3, 72(t0)
  csrr t4, vcsr
  sd t4, 80(t0)
  ld t5, 88(t0)
  addi t5, t5, 1
  sd t5, 88(t0)
  beqz t1, 1f
  ld t6, 96(t0)
  addi t6, t6, 1
  sd t6, 96(t0)
1:
  csrw vstart, x0
  csrr t1, vlenb
  slli t1, t1, 3
  addi t2, t0, 128
  vs8r.v v0,  (t2)
  add t2, t2, t1
  vs8r.v v8,  (t2)
  add t2, t2, t1
  vs8r.v v16, (t2)
  add t2, t2, t1
  vs8r.v v24, (t2)
  # Clobber all 32 vector registers to verify complete save/restore across preemption.
  vsetvli t3, x0, e8, m8, ta, ma
  vmv.v.i v0, -11
  vmv8r.v v8,  v0
  vmv8r.v v16, v0
  vmv8r.v v24, v0
  addi t2, t0, 128
  vl8re8.v v0,  (t2)
  add t2, t2, t1
  vl8re8.v v8,  (t2)
  add t2, t2, t1
  vl8re8.v v16, (t2)
  add t2, t2, t1
  vl8re8.v v24, (t2)
  ld t1, 64(t0)
  ld t2, 72(t0)
  bltz t2, 2f
  vsetvl x0, t1, t2
  j 3f
2:
  vsetvl x0, x0, t2
3:
  ld t3, 80(t0)
  csrw vcsr, t3
  ld t4, 56(t0)
  csrw vstart, t4
  ld t1, 8(t0)
  ld t2, 16(t0)
  ld t3, 24(t0)
  ld t4, 32(t0)
  ld t5, 40(t0)
  ld t6, 48(t0)
  csrrw t0, mscratch, t0
  mret

vec_sync_trap:
  j vec_sync_trap

.section .bss
.balign 64
g_irq_save_frame:
  .space 2400
"""


PREEMPT_C = r"""
#include <stdint.h>

extern volatile uint64_t g_irq_save_frame[300];

static inline uint64_t fnv1a_u32(uint64_t h, const uint32_t *p, int n) {
  for (int i = 0; i < n; ++i) {
    h ^= (uint64_t)p[i];
    h *= 0x100000001b3ULL;
  }
  return h;
}

static inline uint64_t fnv1a_f32(uint64_t h, const float *p, int n) {
  for (int i = 0; i < n; ++i) {
    uint32_t bits;
    __builtin_memcpy(&bits, &p[i], 4);
    h ^= (uint64_t)bits;
    h *= 0x100000001b3ULL;
  }
  return h;
}

static uint32_t alu_acc[64] __attribute__((aligned(64)));
static uint32_t alu_step[64] __attribute__((aligned(64)));
static uint32_t alu_mul[64] __attribute__((aligned(64)));
static float    fp_acc[32] __attribute__((aligned(64)));
static float    fp_a[32] __attribute__((aligned(64)));
static float    fp_b[32] __attribute__((aligned(64)));
static uint32_t vec_src[16] __attribute__((aligned(64)));
static uint32_t vec_sent[16] __attribute__((aligned(64)));
static uint32_t vec_out[16] __attribute__((aligned(64)));
static uint32_t str_src[32] __attribute__((aligned(64)));
static uint32_t str_dst[32] __attribute__((aligned(64)));
static uint32_t idx_off[16] __attribute__((aligned(64)));
static uint32_t idx_dst[16] __attribute__((aligned(64)));
static uint32_t seg_src[24] __attribute__((aligned(64)));
static uint32_t seg_dst[24] __attribute__((aligned(64)));
static uint32_t seg_f0[8] __attribute__((aligned(64)));
static uint32_t seg_f1[8] __attribute__((aligned(64)));
static uint32_t seg_f2[8] __attribute__((aligned(64)));

#if ARMED_IRQ
#define ARM_MTIP_AND_ENABLE(k_op) \
  "csrci mstatus, 8\n"            \
  "1:\n"                          \
  "csrr t0, mip\n"                \
  "andi t0, t0, 0x80\n"           \
  "beqz t0, 1b\n"                 \
  "csrw vstart, " k_op "\n"       \
  "csrsi mstatus, 8\n"
#else
#define ARM_MTIP_AND_ENABLE(k_op) \
  "csrw vstart, " k_op "\n"
#endif

uint64_t main(void) {
  /* Pre-warm IRQ save frame in L1D and clear counters. */
  for (int i = 0; i < 300; ++i) g_irq_save_frame[i] = 0;

  /* Enable MTIE (mie bit 7) and MIE (mstatus bit 3) for live periodic timer IRQs. */
  __asm__ volatile(
      "li t0, 0x80\n"
      "csrs mie, t0\n"
      "csrsi mstatus, 8\n"
      ::: "t0", "memory");

  /* 1. Vector Integer ALU/MAC stream under live periodic timer IRQs (zero lost/dup elements). */
  for (int i = 0; i < 64; ++i) {
    alu_acc[i]  = (uint32_t)(i * 3 + 1);
    alu_step[i] = (uint32_t)(i * 5 + 7);
    alu_mul[i]  = (uint32_t)((i & 7) + 2);
  }
  for (int iter = 0; iter < 12; ++iter) {
    for (int off = 0; off < 64; off += 16) {
      __asm__ volatile(
          "vsetivli x0, 16, e32, m4, ta, ma\n"
          "vle32.v v8,  (%0)\n"
          "vle32.v v12, (%1)\n"
          "vle32.v v16, (%2)\n"
          "vadd.vv v8, v8, v12\n"
          "vmacc.vv v8, v12, v16\n"
          "vxor.vv v8, v8, v16\n"
          "vse32.v v8, (%0)\n"
          :
          : "r"(alu_acc + off), "r"(alu_step + off), "r"(alu_mul + off)
          : "memory");
    }
  }
  uint64_t h_alu = fnv1a_u32(0xcbf29ce484222325ULL, alu_acc, 64);

  /* 2. Vector FP32 FMA stream under live periodic timer IRQs (exact dyadic inputs). */
  for (int i = 0; i < 32; ++i) {
    fp_acc[i] = (float)((i % 7) - 3) * 0.25f;
    fp_a[i]   = (float)((i % 5) - 2) * 0.5f;
    fp_b[i]   = (float)((i % 3) + 1) * 0.25f;
  }
  for (int iter = 0; iter < 8; ++iter) {
    for (int off = 0; off < 32; off += 8) {
      __asm__ volatile(
          "vsetivli x0, 8, e32, m2, ta, ma\n"
          "vle32.v v8,  (%0)\n"
          "vle32.v v10, (%1)\n"
          "vle32.v v12, (%2)\n"
          "vfmacc.vv v8, v10, v12\n"
          "vse32.v v8, (%0)\n"
          :
          : "r"(fp_acc + off), "r"(fp_a + off), "r"(fp_b + off)
          : "memory");
    }
  }
  uint64_t h_fp = fnv1a_f32(0xcbf29ce484222325ULL, fp_acc, 32);

  /* 3. Deterministic vstart > 0 restart sweep across unit-stride, strided, indexed, masked, segment LSU. */
  for (int i = 0; i < 16; ++i) {
    vec_src[i] = 0x12340000u + (uint32_t)(i * 17 + 3);
    idx_off[i] = (uint32_t)((15 - i) * 4);
  }
  for (int i = 0; i < 16; ++i) {
    str_src[2 * i]     = 0x22000000u + (uint32_t)(i * 13);
    str_src[2 * i + 1] = 0xdead0000u + (uint32_t)i;
  }
  uint64_t vstart_zero_ok = 1ULL;
  uint64_t h_unit_ld = 0xcbf29ce484222325ULL;
  uint64_t h_unit_st = 0xcbf29ce484222325ULL;
  static const int unit_ks[7] = {1, 2, 3, 5, 7, 11, 13};
  for (int t = 0; t < 7; ++t) {
    uint64_t k = (uint64_t)unit_ks[t];
    uint64_t vs_after = 1;
    for (int i = 0; i < 16; ++i) vec_sent[i] = 0x55550000u + (uint32_t)i;
    __asm__ volatile(
        "vsetivli x0, 16, e32, m4, ta, ma\n"
        "vle32.v v8, (%1)\n"
        ARM_MTIP_AND_ENABLE("%3")
        "vle32.v v8, (%2)\n"
        "csrci mstatus, 8\n"
        "csrr %0, vstart\n"
        "vse32.v v8, (%4)\n"
        : "=&r"(vs_after)
        : "r"(vec_sent), "r"(vec_src), "r"(k), "r"(vec_out)
        : "t0", "memory");
    if (vs_after != 0) vstart_zero_ok = 0;
    h_unit_ld = fnv1a_u32(h_unit_ld, vec_out, 16);

    for (int i = 0; i < 16; ++i) vec_out[i] = 0xaaaa0000u + (uint32_t)i;
    __asm__ volatile(
        "vsetivli x0, 16, e32, m4, ta, ma\n"
        "vle32.v v8, (%1)\n"
        ARM_MTIP_AND_ENABLE("%2")
        "vse32.v v8, (%3)\n"
        "csrci mstatus, 8\n"
        "csrr %0, vstart\n"
        : "=&r"(vs_after)
        : "r"(vec_src), "r"(k), "r"(vec_out)
        : "t0", "memory");
    if (vs_after != 0) vstart_zero_ok = 0;
    h_unit_st = fnv1a_u32(h_unit_st, vec_out, 16);
  }

  /* Strided vstart > 0 sweep */
  uint64_t h_strided = 0xcbf29ce484222325ULL;
  static const int str_ks[4] = {1, 3, 7, 13};
  for (int t = 0; t < 4; ++t) {
    uint64_t k = (uint64_t)str_ks[t];
    uint64_t vs_after = 1;
    int64_t stride = 8;
    for (int i = 0; i < 16; ++i) vec_sent[i] = 0x55660000u + (uint32_t)i;
    __asm__ volatile(
        "vsetivli x0, 16, e32, m4, ta, ma\n"
        "vle32.v v8, (%1)\n"
        ARM_MTIP_AND_ENABLE("%3")
        "vlse32.v v8, (%2), %4\n"
        "csrci mstatus, 8\n"
        "csrr %0, vstart\n"
        "vse32.v v8, (%5)\n"
        : "=&r"(vs_after)
        : "r"(vec_sent), "r"(str_src), "r"(k), "r"(stride), "r"(vec_out)
        : "t0", "memory");
    if (vs_after != 0) vstart_zero_ok = 0;
    h_strided = fnv1a_u32(h_strided, vec_out, 16);

    for (int i = 0; i < 32; ++i) str_dst[i] = 0xbb000000u + (uint32_t)i;
    __asm__ volatile(
        "vsetivli x0, 16, e32, m4, ta, ma\n"
        "vle32.v v8, (%1)\n"
        ARM_MTIP_AND_ENABLE("%2")
        "vsse32.v v8, (%3), %4\n"
        "csrci mstatus, 8\n"
        "csrr %0, vstart\n"
        : "=&r"(vs_after)
        : "r"(vec_src), "r"(k), "r"(str_dst), "r"(stride)
        : "t0", "memory");
    if (vs_after != 0) vstart_zero_ok = 0;
    h_strided = fnv1a_u32(h_strided, str_dst, 32);
  }

  /* Indexed vstart > 0 sweep */
  uint64_t h_indexed = 0xcbf29ce484222325ULL;
  static const int idx_ks[3] = {2, 5, 11};
  for (int t = 0; t < 3; ++t) {
    uint64_t k = (uint64_t)idx_ks[t];
    uint64_t vs_after = 1;
    for (int i = 0; i < 16; ++i) vec_sent[i] = 0x77000000u + (uint32_t)i;
    __asm__ volatile(
        "vsetivli x0, 16, e32, m4, ta, ma\n"
        "vle32.v v8,  (%1)\n"
        "vle32.v v12, (%2)\n"
        ARM_MTIP_AND_ENABLE("%4")
        "vluxei32.v v8, (%3), v12\n"
        "csrci mstatus, 8\n"
        "csrr %0, vstart\n"
        "vse32.v v8, (%5)\n"
        : "=&r"(vs_after)
        : "r"(vec_sent), "r"(idx_off), "r"(vec_src), "r"(k), "r"(vec_out)
        : "t0", "memory");
    if (vs_after != 0) vstart_zero_ok = 0;
    h_indexed = fnv1a_u32(h_indexed, vec_out, 16);

    for (int i = 0; i < 16; ++i) idx_dst[i] = 0xcc000000u + (uint32_t)i;
    __asm__ volatile(
        "vsetivli x0, 16, e32, m4, ta, ma\n"
        "vle32.v v8,  (%1)\n"
        "vle32.v v12, (%2)\n"
        ARM_MTIP_AND_ENABLE("%3")
        "vsoxei32.v v8, (%4), v12\n"
        "csrci mstatus, 8\n"
        "csrr %0, vstart\n"
        : "=&r"(vs_after)
        : "r"(vec_src), "r"(idx_off), "r"(k), "r"(idx_dst)
        : "t0", "memory");
    if (vs_after != 0) vstart_zero_ok = 0;
    h_indexed = fnv1a_u32(h_indexed, idx_dst, 16);
  }

  /* Masked vstart > 0 sweep */
  uint64_t h_masked = 0xcbf29ce484222325ULL;
  static const int msk_ks[3] = {2, 7, 12};
  for (int t = 0; t < 3; ++t) {
    uint64_t k = (uint64_t)msk_ks[t];
    uint64_t vs_after = 1;
    uint64_t mval = 0xa55aULL;
    for (int i = 0; i < 16; ++i) vec_sent[i] = 0x88000000u + (uint32_t)i;
    __asm__ volatile(
        "vsetivli x0, 16, e32, m4, tu, mu\n"
        "vmv.s.x v0, %5\n"
        "vle32.v v8, (%1)\n"
        ARM_MTIP_AND_ENABLE("%3")
        "vle32.v v8, (%2), v0.t\n"
        "csrci mstatus, 8\n"
        "csrr %0, vstart\n"
        "vse32.v v8, (%4)\n"
        : "=&r"(vs_after)
        : "r"(vec_sent), "r"(vec_src), "r"(k), "r"(vec_out), "r"(mval)
        : "t0", "memory");
    if (vs_after != 0) vstart_zero_ok = 0;
    h_masked = fnv1a_u32(h_masked, vec_out, 16);

    for (int i = 0; i < 16; ++i) vec_out[i] = 0xdd000000u + (uint32_t)i;
    __asm__ volatile(
        "vsetivli x0, 16, e32, m4, tu, mu\n"
        "vmv.s.x v0, %4\n"
        "vle32.v v8, (%1)\n"
        ARM_MTIP_AND_ENABLE("%2")
        "vse32.v v8, (%3), v0.t\n"
        "csrci mstatus, 8\n"
        "csrr %0, vstart\n"
        : "=&r"(vs_after)
        : "r"(vec_src), "r"(k), "r"(vec_out), "r"(mval)
        : "t0", "memory");
    if (vs_after != 0) vstart_zero_ok = 0;
    h_masked = fnv1a_u32(h_masked, vec_out, 16);
  }

  /* Segment nf=3 (e32, m2, vl=8) vstart > 0 sweep */
  uint64_t h_seg = 0xcbf29ce484222325ULL;
  for (int i = 0; i < 8; ++i) {
    seg_src[3 * i + 0] = 0x31000000u + (uint32_t)i;
    seg_src[3 * i + 1] = 0x32000000u + (uint32_t)i;
    seg_src[3 * i + 2] = 0x33000000u + (uint32_t)i;
  }
  static const int seg_ks[4] = {1, 3, 5, 7};
  for (int t = 0; t < 4; ++t) {
    uint64_t k = (uint64_t)seg_ks[t];
    uint64_t vs_after = 1;
    for (int i = 0; i < 8; ++i) {
      seg_f0[i] = 0x91000000u + (uint32_t)i;
      seg_f1[i] = 0x92000000u + (uint32_t)i;
      seg_f2[i] = 0x93000000u + (uint32_t)i;
    }
    __asm__ volatile(
        "vsetivli x0, 8, e32, m2, ta, ma\n"
        "vle32.v v8,  (%1)\n"
        "vle32.v v10, (%2)\n"
        "vle32.v v12, (%3)\n"
        ARM_MTIP_AND_ENABLE("%5")
        "vlseg3e32.v v8, (%4)\n"
        "csrci mstatus, 8\n"
        "csrr %0, vstart\n"
        "vse32.v v8,  (%1)\n"
        "vse32.v v10, (%2)\n"
        "vse32.v v12, (%3)\n"
        : "=&r"(vs_after)
        : "r"(seg_f0), "r"(seg_f1), "r"(seg_f2), "r"(seg_src), "r"(k)
        : "t0", "memory");
    if (vs_after != 0) vstart_zero_ok = 0;
    h_seg = fnv1a_u32(h_seg, seg_f0, 8);
    h_seg = fnv1a_u32(h_seg, seg_f1, 8);
    h_seg = fnv1a_u32(h_seg, seg_f2, 8);

    for (int i = 0; i < 8; ++i) {
      seg_f0[i] = 0x41000000u + (uint32_t)i;
      seg_f1[i] = 0x42000000u + (uint32_t)i;
      seg_f2[i] = 0x43000000u + (uint32_t)i;
    }
    for (int i = 0; i < 24; ++i) seg_dst[i] = 0xee000000u + (uint32_t)i;
    __asm__ volatile(
        "vsetivli x0, 8, e32, m2, ta, ma\n"
        "vle32.v v8,  (%1)\n"
        "vle32.v v10, (%2)\n"
        "vle32.v v12, (%3)\n"
        ARM_MTIP_AND_ENABLE("%5")
        "vsseg3e32.v v8, (%4)\n"
        "csrci mstatus, 8\n"
        "csrr %0, vstart\n"
        : "=&r"(vs_after)
        : "r"(seg_f0), "r"(seg_f1), "r"(seg_f2), "r"(seg_dst), "r"(k)
        : "t0", "memory");
    if (vs_after != 0) vstart_zero_ok = 0;
    h_seg = fnv1a_u32(h_seg, seg_dst, 24);
  }

  uint64_t irq_count = g_irq_save_frame[11];
  uint64_t vstart_irq_count = g_irq_save_frame[12];
  uint64_t combined =
      h_alu ^ (h_fp << 1) ^ (h_unit_ld << 2) ^ (h_unit_st << 3) ^
      (h_strided << 4) ^ (h_indexed << 5) ^ (h_masked << 6) ^ (h_seg << 7);

  register uint64_t r_a0  __asm__("a0")  = combined;
  register uint64_t r_s1  __asm__("s1")  = h_alu;
  register uint64_t r_s2  __asm__("s2")  = h_fp;
  register uint64_t r_s3  __asm__("s3")  = h_unit_ld;
  register uint64_t r_s4  __asm__("s4")  = h_unit_st;
  register uint64_t r_s5  __asm__("s5")  = h_strided;
  register uint64_t r_s6  __asm__("s6")  = h_indexed;
  register uint64_t r_s7  __asm__("s7")  = h_masked;
  register uint64_t r_s8  __asm__("s8")  = vstart_zero_ok;
  register uint64_t r_s9  __asm__("s9")  = h_seg;
  register uint64_t r_s10 __asm__("s10") = vstart_irq_count;
  register uint64_t r_s11 __asm__("s11") = irq_count;
  __asm__ volatile(
      "csrci mstatus, 8\n"
      "ecall\n"
      :
      : "r"(r_a0), "r"(r_s1), "r"(r_s2), "r"(r_s3), "r"(r_s4), "r"(r_s5),
        "r"(r_s6), "r"(r_s7), "r"(r_s8), "r"(r_s9), "r"(r_s10), "r"(r_s11)
      : "memory");
  return combined;
}
"""


def _fnv1a_bytes(h: int, vals: list[int]) -> int:
    for v in vals:
        h = ((h ^ (v & 0xFF)) * 0x100000001B3) & 0xFFFFFFFFFFFFFFFF
    return h


def _fnv1a_u32(h: int, vals: list[int]) -> int:
    for v in vals:
        h = ((h ^ (v & 0xFFFFFFFF)) * 0x100000001B3) & 0xFFFFFFFFFFFFFFFF
    return h


def _fnv1a_u64(h: int, vals: list[int]) -> int:
    for v in vals:
        h = ((h ^ (v & 0xFFFFFFFFFFFFFFFF)) * 0x100000001B3) & 0xFFFFFFFFFFFFFFFF
    return h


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


def compute_vlen256_golden() -> dict[str, int]:
    """Compute exact golden checksums for the VLEN=256 / DLEN=256 wide datapath & alignment test."""
    vlenb = 32
    h_align = 0xCBF29CE484222325
    buf8 = [(((i * 7 + 13) & 0xFF) + 5) & 0xFF for i in range(256)]
    h_align = _fnv1a_bytes(h_align, buf8)

    align_src = bytes(((i * 11 + 3) & 0xFF) for i in range(192))
    for off in (0, 1, 2, 3, 4, 7, 8, 15, 16, 24, 31, 32, 33, 48, 60):
        chunk = [(b ^ 15) for b in align_src[off : off + 32]]
        h_align = _fnv1a_bytes(h_align, chunk)
    for off in (0, 4, 8, 16, 24, 32, 48, 60):
        words = struct.unpack_from("<8I", align_src, off)
        out = struct.pack("<8I", *(((w + 9) & 0xFFFFFFFF) for w in words))
        h_align = _fnv1a_bytes(h_align, list(out))
    for off in (0, 8, 16, 24, 32, 48, 56):
        dwords = struct.unpack_from("<4Q", align_src, off)
        out = struct.pack("<4Q", *(((d + 3) & 0xFFFFFFFFFFFFFFFF) for d in dwords))
        h_align = _fnv1a_bytes(h_align, list(out))

    h_lsu = 0xCBF29CE484222325
    idx_src = [0x1000 + i * 19 for i in range(8)]
    h_lsu = _fnv1a_u32(h_lsu, idx_src + list(reversed(idx_src)))
    byte_idx = [28, 4, 24, 8, 20, 12, 16, 0]
    gathered = [idx_src[b // 4] for b in byte_idx]
    idx_dst = [0] * 8
    for i, b in enumerate(byte_idx):
        idx_dst[b // 4] = gathered[i]
    h_lsu = _fnv1a_u32(h_lsu, [idx_dst[b // 4] for b in byte_idx])
    h_lsu = _fnv1a_u32(h_lsu, idx_dst)
    h_lsu = _fnv1a_u32(h_lsu, list(range(8)) + [i + 10 for i in range(8)])
    h_lsu = _fnv1a_u32(h_lsu, list(range(8)) + [i + 12 for i in range(8)])

    h_perm = 0xCBF29CE484222325
    v1 = [10 + i for i in range(8)]
    v2 = [110 + i if i < 3 else v1[i - 3] for i in range(8)]
    v3 = [v1[i + 3] if i + 3 < 8 else 0 for i in range(8)]
    v4 = [99] + v1[:7]
    v5 = v1[1:] + [88]
    v6 = [v1[idx] for idx in (7, 5, 3, 1, 6, 4, 2, 0)]
    v7 = [v1[idx] for idx in (6, 7, 4, 5, 2, 3, 0, 1)]
    v8 = [v1[i] for i in range(8) if (0xB5 >> i) & 1] + [0] * 3
    h_perm = _fnv1a_u32(h_perm, v2 + v3)
    h_perm = _fnv1a_u32(h_perm, v4 + v5)
    h_perm = _fnv1a_u32(h_perm, v6 + v7)
    h_perm = _fnv1a_u32(h_perm, v8)
    red_sum = sum(v1)
    h_perm = _fnv1a_u64(h_perm, [red_sum, red_sum])
    fsum_bits = struct.unpack("<Q", struct.pack("<d", 0.5 + 1.5 - 2.25 + 3.75 + 4.5))[0]
    h_perm = _fnv1a_u64(h_perm, [fsum_bits])

    combined = (
        vlenb
        ^ ((h_align << 1) & 0xFFFFFFFFFFFFFFFF)
        ^ ((h_lsu << 2) & 0xFFFFFFFFFFFFFFFF)
        ^ ((h_perm << 3) & 0xFFFFFFFFFFFFFFFF)
    )
    return {
        "vlenb": vlenb,
        "align": h_align,
        "lsu": h_lsu,
        "perm": h_perm,
        "combined": combined,
    }


def compute_preempt_golden() -> dict[str, int]:
    """Compute exact golden checksums for timer-IRQ mid-vector preemption & vstart>0 sweep."""
    def f32(x: float) -> float:
        return struct.unpack("<f", struct.pack("<f", x))[0]

    acc = [(i * 3 + 1) & 0xFFFFFFFF for i in range(64)]
    step = [(i * 5 + 7) & 0xFFFFFFFF for i in range(64)]
    mul = [((i & 7) + 2) & 0xFFFFFFFF for i in range(64)]
    for _ in range(12):
        for i in range(64):
            x = (acc[i] + step[i]) & 0xFFFFFFFF
            x = (x + step[i] * mul[i]) & 0xFFFFFFFF
            x = (x ^ mul[i]) & 0xFFFFFFFF
            acc[i] = x
    h_alu = _fnv1a_u32(0xCBF29CE484222325, acc)

    facc = [f32(((i % 7) - 3) * 0.25) for i in range(32)]
    fa = [f32(((i % 5) - 2) * 0.5) for i in range(32)]
    fb = [f32(((i % 3) + 1) * 0.25) for i in range(32)]
    for _ in range(8):
        for i in range(32):
            facc[i] = f32(math.fma(fa[i], fb[i], facc[i]))
    h_fp = _fnv1a_f32(facc)

    vec_src = [0x12340000 + i * 17 + 3 for i in range(16)]
    str_src = [0] * 32
    for i in range(16):
        str_src[2 * i] = 0x22000000 + i * 13
        str_src[2 * i + 1] = 0xDEAD0000 + i

    h_unit_ld = 0xCBF29CE484222325
    h_unit_st = 0xCBF29CE484222325
    for k in (1, 2, 3, 5, 7, 11, 13):
        out_ld = [0x55550000 + i if i < k else vec_src[i] for i in range(16)]
        out_st = [0xAAAA0000 + i if i < k else vec_src[i] for i in range(16)]
        h_unit_ld = _fnv1a_u32(h_unit_ld, out_ld)
        h_unit_st = _fnv1a_u32(h_unit_st, out_st)

    h_strided = 0xCBF29CE484222325
    for k in (1, 3, 7, 13):
        out_ld = [0x55660000 + i if i < k else str_src[2 * i] for i in range(16)]
        h_strided = _fnv1a_u32(h_strided, out_ld)
        sdst = [0xBB000000 + i for i in range(32)]
        for i in range(k, 16):
            sdst[2 * i] = vec_src[i]
        h_strided = _fnv1a_u32(h_strided, sdst)

    h_indexed = 0xCBF29CE484222325
    for k in (2, 5, 11):
        out_ld = [0x77000000 + i if i < k else vec_src[15 - i] for i in range(16)]
        h_indexed = _fnv1a_u32(h_indexed, out_ld)
        idst = [0xCC000000 + i for i in range(16)]
        for i in range(k, 16):
            idst[15 - i] = vec_src[i]
        h_indexed = _fnv1a_u32(h_indexed, idst)

    h_masked = 0xCBF29CE484222325
    for k in (2, 7, 12):
        out_ld = [
            vec_src[i] if (i >= k and ((0xA55A >> i) & 1)) else (0x88000000 + i)
            for i in range(16)
        ]
        out_st = [
            vec_src[i] if (i >= k and ((0xA55A >> i) & 1)) else (0xDD000000 + i)
            for i in range(16)
        ]
        h_masked = _fnv1a_u32(h_masked, out_ld)
        h_masked = _fnv1a_u32(h_masked, out_st)

    h_seg = 0xCBF29CE484222325
    for k in (1, 3, 5, 7):
        f0 = [0x91000000 + i if i < k else 0x31000000 + i for i in range(8)]
        f1 = [0x92000000 + i if i < k else 0x32000000 + i for i in range(8)]
        f2 = [0x93000000 + i if i < k else 0x33000000 + i for i in range(8)]
        h_seg = _fnv1a_u32(h_seg, f0 + f1 + f2)
        sdst = [0xEE000000 + j for j in range(24)]
        for i in range(k, 8):
            sdst[3 * i + 0] = 0x41000000 + i
            sdst[3 * i + 1] = 0x42000000 + i
            sdst[3 * i + 2] = 0x43000000 + i
        h_seg = _fnv1a_u32(h_seg, sdst)

    combined = (
        h_alu
        ^ ((h_fp << 1) & 0xFFFFFFFFFFFFFFFF)
        ^ ((h_unit_ld << 2) & 0xFFFFFFFFFFFFFFFF)
        ^ ((h_unit_st << 3) & 0xFFFFFFFFFFFFFFFF)
        ^ ((h_strided << 4) & 0xFFFFFFFFFFFFFFFF)
        ^ ((h_indexed << 5) & 0xFFFFFFFFFFFFFFFF)
        ^ ((h_masked << 6) & 0xFFFFFFFFFFFFFFFF)
        ^ ((h_seg << 7) & 0xFFFFFFFFFFFFFFFF)
    )
    return {
        "alu": h_alu,
        "fp": h_fp,
        "unit_ld": h_unit_ld,
        "unit_st": h_unit_st,
        "strided": h_strided,
        "indexed": h_indexed,
        "masked": h_masked,
        "seg": h_seg,
        "vstart_zero_ok": 1,
        "combined": combined,
    }


def _compile_c_bin(
    work: Path,
    name: str,
    crt0_src: str,
    c_src: str,
    extra_cflags: list[str] | None = None,
) -> Path:
    crt0 = work / f"{name}_crt0.s"
    src_c = work / f"{name}.c"
    ld_s = work / f"{name}_link.ld"
    elf = work / f"{name}.elf"
    raw = work / f"{name}.bin"
    crt0.write_text(crt0_src, encoding="utf-8")
    src_c.write_text(c_src, encoding="utf-8")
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
            "-fno-tree-vectorize",
            f"-march={GCC_MARCH}",
            "-mabi=lp64d",
            "-ffreestanding",
            "-nostdlib",
            "-nostartfiles",
            "-fno-builtin",
            *(extra_cflags or []),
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


def compile_lapack_bin(work: Path) -> Path:
    return _compile_c_bin(work, "lapack", CRT0_S, LAPACK_C)


def compile_vlen256_wide_bin(work: Path) -> Path:
    return _compile_c_bin(work, "vlen256_wide", CRT0_S, VLEN256_WIDE_C)


def compile_preempt_bin(work: Path, armed_irq: bool) -> Path:
    tag = "preempt_armed" if armed_irq else "preempt_base"
    return _compile_c_bin(
        work,
        tag,
        PREEMPT_CRT0_S,
        PREEMPT_C,
        extra_cflags=[f"-DARMED_IRQ={1 if armed_irq else 0}"],
    )


def build_verilator_sim(
    work: Path,
    tag: str,
    config_dict: dict[str, object] | None = None,
) -> tuple[Path, float, float]:
    """Elaborate DitDahA3 with trace probes and compile VDitDahA3Tb simulator."""
    rtl_dir = work / f"rtl_{tag}"
    cmd = ["build-ditdah-a3", "--top", "DitDahA3", "--trace", "--no-formal-layers", "--output", str(rtl_dir)]
    if config_dict is not None:
        cfg_path = work / f"cfg_{tag}.json"
        cfg_path.write_text(json.dumps(config_dict, indent=2) + "\n", encoding="utf-8")
        cmd.extend(["--config", str(cfg_path)])
    t0 = time.monotonic()
    subprocess.run(cmd, cwd=REPO_ROOT, check=True)
    t_rtl = time.monotonic() - t0

    tb_sv = work / f"DitDahA3Tb_{tag}.sv"
    sim_cpp = work / f"sim_main_{tag}.cpp"
    tb_sv.write_text(verify_ooo.TB_SV, encoding="utf-8")
    sim_cpp.write_text(_build_vec_sim_cpp(), encoding="utf-8")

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
            "--output-groups",
            "16",
            "-j",
            os.environ.get("VERILATOR_JOBS", "4"),
            "--top-module",
            "DitDahA3Tb",
            "-O1",
            "-CFLAGS",
            "-O1",
            "-MAKEFLAGS",
            "OPT_FAST=-O1 OPT_SLOW=-O0",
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
            str(work / f"obj_{tag}"),
        ],
        cwd=work,
        check=True,
    )
    t_compile = time.monotonic() - t1
    return work / f"obj_{tag}" / "VDitDahA3Tb", t_rtl, t_compile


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


def verify_vlen256_checksums(regs: dict[int, int], golden: dict[str, int]) -> None:
    mapping = [
        ("vlenb", 9),
        ("align", 18),
        ("lsu", 19),
        ("perm", 20),
        ("combined", 10),
    ]
    for name, reg in mapping:
        got = regs[reg]
        exp = golden[name]
        if got != exp:
            raise AssertionError(f"VLEN256 {name} (x{reg}) mismatch: dut=0x{got:016x} golden=0x{exp:016x}")


def verify_preempt_checksums(regs: dict[int, int], golden: dict[str, int]) -> None:
    mapping = [
        ("alu", 9),
        ("fp", 18),
        ("unit_ld", 19),
        ("unit_st", 20),
        ("strided", 21),
        ("indexed", 22),
        ("masked", 23),
        ("vstart_zero_ok", 24),
        ("seg", 25),
        ("combined", 10),
    ]
    for name, reg in mapping:
        got = regs[reg]
        exp = golden[name]
        if got != exp:
            raise AssertionError(f"Preempt {name} (x{reg}) mismatch: dut=0x{got:016x} golden=0x{exp:016x}")


def run_preempt_case(
    sim_bin: Path,
    prog_bin: Path,
    trace_path: Path,
    golden: dict[str, int],
    label: str,
    irq_start: int,
    irq_period: int,
    min_vstart_irqs: int,
) -> dict[str, object]:
    ts = time.monotonic()
    proc = subprocess.run(
        [str(sim_bin), str(prog_bin), str(trace_path), "2000000", "1", "1", str(irq_start), str(irq_period)],
        capture_output=True,
        text=True,
    )
    if proc.returncode != 0:
        tail = trace_path.read_text(encoding="utf-8").splitlines()[-12:] if trace_path.exists() else []
        raise RuntimeError(
            f"[{label}] sim exited rc={proc.returncode}\nstdout={proc.stdout}\nstderr={proc.stderr}\n"
            f"trace_tail=\n" + "\n".join(tail)
        )
    t_sim = time.monotonic() - ts
    stats = json.loads(proc.stdout.strip().splitlines()[-1])
    regs, events = extract_final_regs(trace_path)
    assert events and events[-1]["trap"] == 1 and events[-1]["cause"] == 11, (
        f"[{label}] Expected clean ECALL termination, got {events[-1] if events else None}"
    )
    verify_preempt_checksums(regs, golden)
    vstart_irqs = regs[26]
    handler_irqs = regs[27]
    sim_irqs = int(stats.get("timer_irqs", 0))
    if irq_start > 0:
        if handler_irqs != sim_irqs:
            raise AssertionError(f"[{label}] Timer IRQ count mismatch: handler={handler_irqs} sim={sim_irqs}")
        if vstart_irqs < min_vstart_irqs:
            raise AssertionError(f"[{label}] Expected >= {min_vstart_irqs} vstart>0 IRQs, got {vstart_irqs}")
        if handler_irqs < min_vstart_irqs + 3:
            raise AssertionError(f"[{label}] Expected >= {min_vstart_irqs + 3} total IRQs, got {handler_irqs}")
    print(
        f"PASS {label:34s} retired={stats['retired']:6d} cycles={stats['cycles']:6d} "
        f"irqs={handler_irqs:3d} vstart_irqs={vstart_irqs:2d} checksum=0x{regs[10]:016x} (sim={t_sim:.3f}s)"
    )
    return {
        "name": label,
        "irq_start": irq_start,
        "irq_period": irq_period,
        "retired": stats["retired"],
        "cycles": stats["cycles"],
        "ipc": stats["ipc"],
        "timer_irqs": handler_irqs,
        "vstart_irqs": vstart_irqs,
        "checksum": hex(regs[10]),
        "sim_s": round(t_sim, 3),
        "status": "PASS",
    }


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, default=REPO_ROOT / "result" / "verify-vector")
    args = parser.parse_args()

    golden = compute_golden_checksums()
    golden_256 = compute_vlen256_golden()
    golden_preempt = compute_preempt_golden()
    report: dict[str, object] = {
        "golden_checksums": {k: hex(v) for k, v in golden.items()},
        "golden_vlen256": {k: hex(v) for k, v in golden_256.items()},
        "golden_preempt": {k: hex(v) for k, v in golden_preempt.items()},
    }

    with tempfile.TemporaryDirectory(prefix="ditdah-a3-vec-") as tmp:
        work = Path(tmp)
        sim_bin, t_rtl, t_compile = build_verilator_sim(work, "vlen128")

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

        # Deterministic timer-IRQ mid-vector preemption & vstart>0 restart sweep on VLEN=128.
        preempt_base_bin = compile_preempt_bin(work, armed_irq=False)
        preempt_armed_bin = compile_preempt_bin(work, armed_irq=True)
        preempt_runs = [
            run_preempt_case(
                sim_bin, preempt_base_bin, work / "preempt_v128_base.jsonl",
                golden_preempt, "preempt_v128_no_irq_base", 0, 0, 0,
            ),
            run_preempt_case(
                sim_bin, preempt_armed_bin, work / "preempt_v128_s120_p353.jsonl",
                golden_preempt, "preempt_v128_irq_s120_p353", 120, 353, 42,
            ),
            run_preempt_case(
                sim_bin, preempt_armed_bin, work / "preempt_v128_s181_p409.jsonl",
                golden_preempt, "preempt_v128_irq_s181_p409", 181, 409, 42,
            ),
            run_preempt_case(
                sim_bin, preempt_armed_bin, work / "preempt_v128_s257_p467.jsonl",
                golden_preempt, "preempt_v128_irq_s257_p467", 257, 467, 42,
            ),
        ]

        # Negative self-control on preemption checksum.
        bad_preempt = {i: 0 for i in range(32)}
        bad_preempt[10] = golden_preempt["combined"] ^ 1
        preempt_caught = False
        try:
            verify_preempt_checksums(bad_preempt, golden_preempt)
        except AssertionError:
            preempt_caught = True
        if not preempt_caught:
            raise RuntimeError("Preempt negative control failed to catch checksum corruption")
        print("PASS negative_control:corrupt_preempt_checksum (mismatch caught)")

        # VLEN=256 / DLEN=256 / vectorMemBits=256 full simulation run path (LAPACK + wide datapath + IRQ preemption).
        vlen256_cfg: dict[str, object] = {
            "enableVector": True,
            "vectorVlen": 256,
            "vectorDlen": 256,
            "vectorMemBits": 256,
            "vectorFmaPipes": 2,
        }
        sim_bin_256, t_rtl_256, t_compile_256 = build_verilator_sim(work, "vlen256", vlen256_cfg)

        trace_lapack_256 = work / "lapack_vlen256.jsonl"
        ts = time.monotonic()
        proc = subprocess.run(
            [str(sim_bin_256), str(prog_bin), str(trace_lapack_256), "2000000", "0", "0"],
            check=True,
            capture_output=True,
            text=True,
        )
        t_sim_l256 = time.monotonic() - ts
        stats_l256 = json.loads(proc.stdout.strip().splitlines()[-1])
        regs_l256, events_l256 = extract_final_regs(trace_lapack_256)
        assert events_l256 and events_l256[-1]["trap"] == 1 and events_l256[-1]["cause"] == 11, (
            f"VLEN=256 LAPACK expected clean ECALL, got {events_l256[-1] if events_l256 else None}"
        )
        verify_checksums(regs_l256, golden)
        print(
            f"PASS lapack_vlen256_dlen256   retired={stats_l256['retired']:6d} cycles={stats_l256['cycles']:6d} "
            f"ipc={stats_l256['ipc']:.3f} checksum=0x{regs_l256[10]:016x} (sim={t_sim_l256:.3f}s)"
        )

        wide_bin = compile_vlen256_wide_bin(work)
        trace_wide = work / "vlen256_wide.jsonl"
        ts = time.monotonic()
        proc = subprocess.run(
            [str(sim_bin_256), str(wide_bin), str(trace_wide), "2000000", "1", "0"],
            check=True,
            capture_output=True,
            text=True,
        )
        t_sim_w256 = time.monotonic() - ts
        stats_w256 = json.loads(proc.stdout.strip().splitlines()[-1])
        regs_w256, events_w256 = extract_final_regs(trace_wide)
        assert events_w256 and events_w256[-1]["trap"] == 1 and events_w256[-1]["cause"] == 11, (
            f"VLEN=256 wide expected clean ECALL, got {events_w256[-1] if events_w256 else None}"
        )
        verify_vlen256_checksums(regs_w256, golden_256)
        print(
            f"PASS vlen256_wide_datapath    retired={stats_w256['retired']:6d} cycles={stats_w256['cycles']:6d} "
            f"vlenb={regs_w256[9]} checksum=0x{regs_w256[10]:016x} (sim={t_sim_w256:.3f}s)"
        )

        bad_w256 = dict(regs_w256)
        bad_w256[10] ^= 1
        w256_caught = False
        try:
            verify_vlen256_checksums(bad_w256, golden_256)
        except AssertionError:
            w256_caught = True
        if not w256_caught:
            raise RuntimeError("VLEN=256 negative control failed to catch checksum corruption")
        print("PASS negative_control:corrupt_vlen256_checksum (mismatch caught)")

        preempt_runs.append(
            run_preempt_case(
                sim_bin_256, preempt_armed_bin, work / "preempt_v256_s151_p431.jsonl",
                golden_preempt, "preempt_v256_irq_s151_p431", 151, 431, 42,
            )
        )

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
                "vlen256_dlen256": {
                    "rtl_gen_s": round(t_rtl_256, 3),
                    "compile_s": round(t_compile_256, 3),
                    "lapack": {
                        "retired": stats_l256["retired"],
                        "cycles": stats_l256["cycles"],
                        "ipc": stats_l256["ipc"],
                        "sim_s": round(t_sim_l256, 3),
                        "checksum": hex(regs_l256[10]),
                        "status": "PASS",
                    },
                    "wide_datapath": {
                        "retired": stats_w256["retired"],
                        "cycles": stats_w256["cycles"],
                        "ipc": stats_w256["ipc"],
                        "vlenb": regs_w256[9],
                        "sim_s": round(t_sim_w256, 3),
                        "checksum": hex(regs_w256[10]),
                        "status": "PASS",
                    },
                },
                "preempt_vstart_sweep": preempt_runs,
                "negative_control": "CAUGHT",
                "vlen_lint": vlen_checks,
            }
        )

    args.output.mkdir(parents=True, exist_ok=True)
    out_path = args.output / "verify_vector.json"
    out_path.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
    print(f"All RVV 1.0 LAPACK, VLEN=256/DLEN=256 & timer-IRQ preemption checks passed -> {out_path}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
