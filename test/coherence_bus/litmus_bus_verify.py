#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""Detached-CPU single-cycle RVWMO litmus suite and high-density coherence torture.

Drives detached real DitDah-A3 RTL coherence fabrics compiled with Formal/Safety SVA
assertions (`verilator --assert`) and zero CPU pipeline overhead:
  1. Detached CHI-E Crossbar (4 RN-F + 1 RN-I + ChiIcn[Crossbar] + ChiHnf + ChiSnfAxiBridge)
  2. Detached CHI-E Ring     (4 RN-F + 1 RN-I + ChiIcn[Ring]     + ChiHnf + ChiSnfAxiBridge)

Executes all 18 RVWMO litmus tests (MP+fence, MP, SB+fence, SB, LB+fence, LB, IRIW+fence,
WRC+fence, RWC+fence, 2+2W+fence, ISA2+fence, CoRR, CoRW, CoWR, CoWW, AMOADD, AMOSWAP,
LR_SC) with randomized initial cache states, same-cycle multi-node launch, randomized OOO
memory latency, concurrent RN-I DMA noise, periodic SYSCOREQ disconnect/reconnect,
a deliberate coherence-violation negative control, and 50,000+ single-cycle randomized
cacheline torture transactions per fabric.
"""
from __future__ import annotations

import argparse
import json
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import time

REPO_ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO_ROOT / "test" / "coherence_bus"))

from detached_fabric import (  # noqa: E402
    compile_verilator_with_sva,
    elaborate_detached_chi_fabric,
)


# Official RVWMO Litmus Specification Table (RISC-V Unprivileged ISA, RVWMO)
RVWMO_CATALOG: list[dict] = [
    {"name": "MP+fence",   "category": "ordering",  "threads": 2, "axiom": "PPO (FENCE w,w; FENCE r,r)", "forbidden": "r0=1, r1=0",           "must_be_zero": True},
    {"name": "MP",         "category": "ordering",  "threads": 2, "axiom": "Unfenced (SB allowed)",       "forbidden": "r0=1, r1=0 (allowed)", "must_be_zero": False},
    {"name": "SB+fence",   "category": "ordering",  "threads": 2, "axiom": "PPO (FENCE w,r)",             "forbidden": "r0=0, r1=0",           "must_be_zero": True},
    {"name": "SB",         "category": "ordering",  "threads": 2, "axiom": "Unfenced (SB allowed)",       "forbidden": "r0=0, r1=0 (allowed)", "must_be_zero": False},
    {"name": "LB+fence",   "category": "ordering",  "threads": 2, "axiom": "PPO (FENCE r,w)",             "forbidden": "r0=1, r1=1",           "must_be_zero": True},
    {"name": "LB",         "category": "ordering",  "threads": 2, "axiom": "Load-Value / No-Thin-Air",    "forbidden": "r0=1, r1=1",           "must_be_zero": True},
    {"name": "IRIW+fence", "category": "mca",       "threads": 4, "axiom": "Multi-Copy Atomicity",        "forbidden": "1,0,1,0",              "must_be_zero": True},
    {"name": "WRC+fence",  "category": "mca",       "threads": 3, "axiom": "Multi-Copy Atomicity",        "forbidden": "r0=1, r1=1, r2=0",     "must_be_zero": True},
    {"name": "RWC+fence",  "category": "mca",       "threads": 3, "axiom": "Multi-Copy Atomicity",        "forbidden": "r0=1, r1=0, r2=0",     "must_be_zero": True},
    {"name": "2+2W+fence", "category": "ordering",  "threads": 2, "axiom": "PPO + Coherence",             "forbidden": "X=1, Y=1",             "must_be_zero": True},
    {"name": "ISA2+fence", "category": "mca",       "threads": 3, "axiom": "Multi-Copy Atomicity",        "forbidden": "r0=1, r1=1, r2=0",     "must_be_zero": True},
    {"name": "CoRR",       "category": "coherence", "threads": 2, "axiom": "Coherence (Read-Read)",       "forbidden": "r0=1, r1=0",           "must_be_zero": True},
    {"name": "CoRW",       "category": "coherence", "threads": 2, "axiom": "Coherence (Read-Write)",      "forbidden": "r0=2 or stale final",  "must_be_zero": True},
    {"name": "CoWR",       "category": "coherence", "threads": 2, "axiom": "Coherence (Write-Read)",      "forbidden": "r0=0",                 "must_be_zero": True},
    {"name": "CoWW",       "category": "coherence", "threads": 2, "axiom": "Coherence (Write-Write)",     "forbidden": "final X=1",            "must_be_zero": True},
    {"name": "AMOADD",     "category": "atomic",    "threads": 4, "axiom": "Atomicity Axiom (AMO)",       "forbidden": "lost/dup increment",   "must_be_zero": True},
    {"name": "AMOSWAP",    "category": "atomic",    "threads": 4, "axiom": "Atomicity Axiom (AMO)",       "forbidden": "lost/dup token",       "must_be_zero": True},
    {"name": "LR_SC",      "category": "atomic",    "threads": 4, "axiom": "Atomicity Axiom (LR/SC)",     "forbidden": "dual-SC/lost update",  "must_be_zero": True},
]


# ---------------------------------------------------------------------------
# C++ Driver 1: Detached 4-RN-F + 1-RN-I CHI-E Crossbar & Ring Litmus + Torture
# ---------------------------------------------------------------------------

def _chi_litmus_cpp(top_name: str, has_l3: bool = False) -> str:
    l3_flag = "true" if has_l3 else "false"
    l3_hit_inc = "if (dut->hnf0_l3HitPulse) l3_hits++;" if has_l3 else ""
    return f"""// SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
// SPDX-License-Identifier: MIT
// Detached 4-RN-F + 1-RN-I single-cycle RVWMO litmus & torture driver for {top_name}.
#include <algorithm>
#include <array>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <deque>
#include <map>
#include <set>
#include <string>
#include <vector>
#include "V{top_name}.h"
#include "verilated.h"

// Addresses chosen inside HN-F SAM [0x0..0x4000_0000); X and Y alias set 0 (dirEntries=8 -> stride 0x200)
// to stress back-invalidation alongside distinct-set addresses Z and D (DMA noise).
static constexpr uint64_t ADDR_X = 0x00000000ULL;
static constexpr uint64_t ADDR_Y = 0x00000040ULL;
static constexpr uint64_t ADDR_Z = 0x00000080ULL;
static constexpr uint64_t ADDR_A = 0x00000200ULL; // aliases ADDR_X in 8-entry directory!
static constexpr uint64_t ADDR_D = 0x00000100ULL; // dedicated RN-I DMA target line

static constexpr int N_RNF = 4;

enum class CState {{ I, SC, UC, UD, SD }};

struct CacheLine {{
    CState st = CState::I;
    uint64_t val = 0;
}};

struct PendingSnp {{
    bool active = false;
    uint8_t op = 0;
    uint64_t addr = 0;
    bool inv = false;
    bool retToSrc = false;
    int delay = 0;
    bool hit = false;
    bool dirty = false;
    uint64_t data = 0;
    int datBeat = 0;
    bool datSent = false;
    bool rspSent = false;
}};

struct StoreBufEntry {{
    uint64_t addr;
    uint64_t val;
    int delay;
}};

struct RnfNode {{
    std::map<uint64_t, CacheLine> cache;
    std::deque<StoreBufEntry> sbuf;
    bool syscoReq = true;
    bool resValid = false;
    uint64_t resAddr = 0;
    uint8_t nextTxn = 1;
    // Active CHI demand request
    bool reqBusy = false;
    bool reqSent = false;
    uint8_t reqOp = 0;
    uint8_t reqTxn = 0;
    uint64_t reqAddr = 0;
    uint64_t reqWbVal = 0;
    bool reqWbNeedDat = false;
    bool reqWbCancelled = false;
    bool reqSnpInv = false;
    int reqWbBeat = 0;
    bool reqGotRsp = false;
    int reqRdBeats = 0;
    uint64_t reqRdVal = 0;
    bool reqRdDirty = false;
    bool reqRdExcl = false;
    bool reqDone = false;
    PendingSnp snp;
}};

struct AxiRdJob {{
    uint64_t addr;
    uint8_t id;
    uint8_t len;
    uint8_t beat;
    int delay;
}};

static uint64_t g_rng = 0x20261216C0FFEEULL;
static uint32_t rng32() {{
    g_rng ^= g_rng << 13; g_rng ^= g_rng >> 7; g_rng ^= g_rng << 17;
    return static_cast<uint32_t>(g_rng & 0xffffffffULL);
}}

static void fill_256(VlWide<8>& dst, uint64_t v) {{
    for (int i = 0; i < 8; ++i) dst[i] = (i & 1) ? static_cast<uint32_t>(v >> 32) : static_cast<uint32_t>(v & 0xffffffffULL);
}}
static uint64_t read_256(const VlWide<8>& src) {{
    return static_cast<uint64_t>(src[0]) | (static_cast<uint64_t>(src[1]) << 32);
}}

struct ChiBus {{
    V{top_name}* dut = nullptr;
    std::array<RnfNode, N_RNF> rnfs;
    std::map<uint64_t, uint64_t> dram;
    std::vector<AxiRdJob> axi_rds;
    bool aw_hold = false;
    uint64_t aw_addr = 0;
    uint8_t aw_id = 0, aw_len = 0, aw_beat = 0;
    bool b_pend = false;
    uint8_t b_id = 0;
    int b_delay = 0;

    // Background RN-I DMA state
    bool dma_busy = false, dma_wr = false, dma_ar_sent = false, dma_aw_sent = false;
    uint64_t dma_addr = ADDR_D, dma_val = 0, dma_rd_val = 0;
    int dma_w_beat = 0, dma_r_beats = 0;
    uint8_t dma_cache = 0x3;
    bool dma_noise_en = false;
    bool negctrl_drop_inv = false;
    uint64_t dma_expected_d = 0;
    uint64_t dma_txns = 0;

    uint64_t cycles = 0;
    uint64_t snoops = 0;
    uint64_t sysco_toggles = 0;
    uint64_t l3_hits = 0;
    static constexpr bool HAS_L3 = {l3_flag};

    void reset_all() {{
        dut->reset = 1;
        for (int i = 0; i < N_RNF; ++i) rnfs[i] = RnfNode{{}};
        dram.clear();
        for (uint64_t a : {{ADDR_X, ADDR_Y, ADDR_Z, ADDR_A, ADDR_D}}) dram[a] = 0;
        axi_rds.clear();
        aw_hold = false; b_pend = false;
        dma_busy = false; dma_expected_d = 0;
        set_rnf_defaults();
        dut->rnf0_linkEnable = 1; dut->rnf1_linkEnable = 1; dut->rnf2_linkEnable = 1; dut->rnf3_linkEnable = 1;
        dut->rni0_txEnable = 1;
        dut->rni0_dmaAxi_aw_valid = 0; dut->rni0_dmaAxi_w_valid = 0; dut->rni0_dmaAxi_b_ready = 1;
        dut->rni0_dmaAxi_ar_valid = 0; dut->rni0_dmaAxi_r_ready = 1;
        dut->snf0_axi_aw_ready = 1; dut->snf0_axi_w_ready = 1; dut->snf0_axi_b_valid = 0;
        dut->snf0_axi_ar_ready = 1; dut->snf0_axi_r_valid = 0;
        for (int i = 0; i < 10; ++i) {{ dut->clock = 0; dut->eval(); dut->clock = 1; dut->eval(); }}
        dut->reset = 0;
        int lim = 300;
        while ((dut->rnf0_syscoAckOut == 0 || dut->rnf1_syscoAckOut == 0 ||
                dut->rnf2_syscoAckOut == 0 || dut->rnf3_syscoAckOut == 0) && lim-- > 0) {{
            step();
        }}
        if (lim <= 0) {{ std::fprintf(stderr, "FATAL: Timeout waiting for 4-RN-F syscoAckOut=1\\n"); std::exit(1); }}
    }}

    void set_rnf_defaults() {{
        #define RNF_DEF(I) \\
            dut->rnf##I##_syscoReqIn = 1; \\
            dut->rnf##I##_cluster_req_valid = 0; \\
            dut->rnf##I##_cluster_rspOut_valid = 0; \\
            dut->rnf##I##_cluster_datOut_valid = 0; \\
            dut->rnf##I##_cluster_snp_ready = 1; \\
            dut->rnf##I##_cluster_rspIn_ready = 1; \\
            dut->rnf##I##_cluster_datIn_ready = 1;
        RNF_DEF(0) RNF_DEF(1) RNF_DEF(2) RNF_DEF(3)
        #undef RNF_DEF
    }}

    bool rnf_sysco_ack(int i) const {{
        if (i == 0) return dut->rnf0_syscoAckOut != 0;
        if (i == 1) return dut->rnf1_syscoAckOut != 0;
        if (i == 2) return dut->rnf2_syscoAckOut != 0;
        return dut->rnf3_syscoAckOut != 0;
    }}

    void step() {{
        cycles++;
        {l3_hit_inc}
        // Enforce CHI-E SYSCOREQ disconnect contract on all 4 RN-Fs: never snoop a disconnected RN-F!
        #define CHECK_SYSCO_SNP(I) \\
            if (!dut->rnf##I##_mon_txSyscoReq && !dut->rnf##I##_mon_txSyscoAck && dut->rnf##I##_mon_rxSnp_flitV) {{ \\
                std::fprintf(stderr, "FAIL cyc=%llu: SNOOP sent to SYSCOREQ-disconnected rnf%d!\\n", (unsigned long long)cycles, I); \\
                std::exit(1); \\
            }}
        CHECK_SYSCO_SNP(0) CHECK_SYSCO_SNP(1) CHECK_SYSCO_SNP(2) CHECK_SYSCO_SNP(3)
        #undef CHECK_SYSCO_SNP
        // Optional concurrent RN-I DMA noise on ADDR_D (never touches X/Y/Z/A!)
        if (dma_noise_en && !dma_busy && (rng32() & 7u) == 0) {{
            dma_busy = true;
            dma_wr = (rng32() & 1u) != 0;
            dma_addr = ADDR_D;
            dma_ar_sent = false; dma_aw_sent = false;
            dma_w_beat = 0; dma_r_beats = 0;
            if (dma_wr) dma_val = (dma_expected_d + 1) | 0xD0000000ULL;
        }}

        // Drive all 4 RN-Fs
        auto drive_rnf = [&](int i, auto* syscoConn,
                             auto* reqV, auto* reqOp, auto* reqTxn, auto* reqAddr, auto* reqSrc, auto* reqDst, auto* reqMask, auto* reqSize, auto* reqWr,
                             auto* snpRdy, auto* rspInRdy, auto* datInRdy,
                             auto* rspOutV, auto* rspOutOp, auto* rspOutTxn, auto* rspOutSrc, auto* rspOutDst, auto* rspOutDirty, auto* rspOutExcl,
                             auto* datOutV, auto* datOutOp, auto* datOutTxn, auto* datOutSrc, auto* datOutDst, auto* datOutBeat, auto* datOutLast, auto* datOutDirty, auto* datOutMask, VlWide<8>& datOutData) {{
            auto& r = rnfs[i];
            *syscoConn = r.syscoReq ? 1 : 0;
            *reqV = (r.reqBusy && !r.reqSent && r.syscoReq) ? 1 : 0;
            *reqOp = r.reqOp; *reqTxn = r.reqTxn; *reqAddr = r.reqAddr;
            *reqSrc = i; *reqDst = 16; *reqMask = 0xff; *reqSize = 6; *reqWr = (r.reqOp == 3) ? 1 : 0;
            *snpRdy = (!r.snp.active) ? 1 : 0;
            *rspInRdy = 1; *datInRdy = 1;

            // Snoop response priority (CoherentLink opcodes: datOut 4=CompDataFwd 1=SnpRespData 2=CopyBackWrData; rspOut 3=SnpRespI 4=SnpRespS 5=SnpRespDirtyFwd)
            bool snp_send_dat = r.snp.active && r.snp.delay == 0 && r.snp.hit && !r.snp.datSent && (r.snp.dirty || r.snp.retToSrc);
            bool snp_send_rsp = r.snp.active && r.snp.delay == 0 && !r.snp.rspSent && (!r.snp.hit || !(r.snp.dirty || r.snp.retToSrc) || r.snp.datSent);
            *rspOutV = snp_send_rsp ? 1 : 0;
            if (snp_send_rsp) {{
                *rspOutOp = (!r.snp.hit) ? 3 : (r.snp.dirty ? 5 : (r.snp.inv ? 3 : 4));
                *rspOutTxn = 0; *rspOutSrc = i; *rspOutDst = 4;
                *rspOutDirty = (r.snp.hit && r.snp.dirty) ? 1 : 0;
                *rspOutExcl = 0;
            }}
            bool wb_send_dat = !snp_send_dat && r.reqBusy && r.reqSent && r.reqOp == 3 && r.reqWbNeedDat && r.reqWbBeat < 2;
            if (snp_send_dat) {{
                *datOutV = 1; *datOutOp = r.snp.retToSrc ? 4 : 1; *datOutTxn = 0; *datOutSrc = i; *datOutDst = 4;
                *datOutBeat = r.snp.datBeat; *datOutLast = (r.snp.datBeat == 1) ? 1 : 0;
                *datOutDirty = r.snp.dirty ? 1 : 0; *datOutMask = 0xffffffffu;
                fill_256(datOutData, r.snp.data);
            }} else if (wb_send_dat) {{
                *datOutV = 1; *datOutOp = 2; *datOutTxn = r.reqTxn; *datOutSrc = i; *datOutDst = 4;
                *datOutBeat = r.reqWbBeat; *datOutLast = (r.reqWbBeat == 1) ? 1 : 0;
                *datOutDirty = r.reqWbCancelled ? 0 : 1; *datOutMask = 0xffffffffu;
                fill_256(datOutData, r.reqWbCancelled ? 0 : r.reqWbVal);
            }} else {{
                *datOutV = 0;
            }}
        }};

        #define DRIVE_RNF_N(I) drive_rnf(I, &dut->rnf##I##_syscoReqIn, \\
            &dut->rnf##I##_cluster_req_valid, &dut->rnf##I##_cluster_req_bits_opcode, &dut->rnf##I##_cluster_req_bits_txnId, &dut->rnf##I##_cluster_req_bits_addr, \\
            &dut->rnf##I##_cluster_req_bits_srcId, &dut->rnf##I##_cluster_req_bits_dstId, &dut->rnf##I##_cluster_req_bits_mask, &dut->rnf##I##_cluster_req_bits_size, &dut->rnf##I##_cluster_req_bits_write, \\
            &dut->rnf##I##_cluster_snp_ready, &dut->rnf##I##_cluster_rspIn_ready, &dut->rnf##I##_cluster_datIn_ready, \\
            &dut->rnf##I##_cluster_rspOut_valid, &dut->rnf##I##_cluster_rspOut_bits_opcode, &dut->rnf##I##_cluster_rspOut_bits_txnId, &dut->rnf##I##_cluster_rspOut_bits_srcId, &dut->rnf##I##_cluster_rspOut_bits_dstId, &dut->rnf##I##_cluster_rspOut_bits_dirty, &dut->rnf##I##_cluster_rspOut_bits_exclusiveOk, \\
            &dut->rnf##I##_cluster_datOut_valid, &dut->rnf##I##_cluster_datOut_bits_opcode, &dut->rnf##I##_cluster_datOut_bits_txnId, &dut->rnf##I##_cluster_datOut_bits_srcId, &dut->rnf##I##_cluster_datOut_bits_dstId, &dut->rnf##I##_cluster_datOut_bits_beat, &dut->rnf##I##_cluster_datOut_bits_last, &dut->rnf##I##_cluster_datOut_bits_dirty, &dut->rnf##I##_cluster_datOut_bits_mask, dut->rnf##I##_cluster_datOut_bits_data);
        DRIVE_RNF_N(0) DRIVE_RNF_N(1) DRIVE_RNF_N(2) DRIVE_RNF_N(3)
        #undef DRIVE_RNF_N

        // Drive RN-I DMA AXI5 master
        dut->rni0_dmaAxi_ar_valid = (dma_busy && !dma_wr && !dma_ar_sent) ? 1 : 0;
        dut->rni0_dmaAxi_ar_bits_id = 0; dut->rni0_dmaAxi_ar_bits_addr = dma_addr;
        dut->rni0_dmaAxi_ar_bits_len = 1; dut->rni0_dmaAxi_ar_bits_size = 5;
        dut->rni0_dmaAxi_ar_bits_burst = 1; dut->rni0_dmaAxi_ar_bits_cache = dma_cache;
        dut->rni0_dmaAxi_r_ready = 1;
        dut->rni0_dmaAxi_aw_valid = (dma_busy && dma_wr && !dma_aw_sent) ? 1 : 0;
        dut->rni0_dmaAxi_aw_bits_id = 0; dut->rni0_dmaAxi_aw_bits_addr = dma_addr;
        dut->rni0_dmaAxi_aw_bits_len = 1; dut->rni0_dmaAxi_aw_bits_size = 5;
        dut->rni0_dmaAxi_aw_bits_burst = 1; dut->rni0_dmaAxi_aw_bits_cache = 0x3;
        dut->rni0_dmaAxi_w_valid = (dma_busy && dma_wr && dma_w_beat < 2) ? 1 : 0;
        fill_256(dut->rni0_dmaAxi_w_bits_data, dma_val);
        dut->rni0_dmaAxi_w_bits_strb = 0xffffffffu;
        dut->rni0_dmaAxi_w_bits_last = (dma_w_beat == 1) ? 1 : 0;
        dut->rni0_dmaAxi_b_ready = 1;

        // Drive SN-F AXI5 slave with randomized backpressure & OOO read latency
        dut->snf0_axi_aw_ready = (!aw_hold && !b_pend && ((rng32() & 3u) != 0)) ? 1 : 0;
        dut->snf0_axi_w_ready  = (aw_hold && ((rng32() & 3u) != 0)) ? 1 : 0;
        dut->snf0_axi_b_valid  = (b_pend && b_delay == 0) ? 1 : 0;
        dut->snf0_axi_b_bits_id = b_id; dut->snf0_axi_b_bits_resp = 0;
        dut->snf0_axi_ar_ready = (axi_rds.size() < 8 && ((rng32() & 3u) != 0)) ? 1 : 0;
        int rd_idx = -1;
        // Pick a ready read job (randomly picking from ready jobs gives OOO SN-F read latency!)
        for (int k = 0; k < (int)axi_rds.size(); ++k) {{
            if (axi_rds[k].delay == 0) {{
                if (rd_idx < 0 || (axi_rds[k].beat > 0)) {{ rd_idx = k; if (axi_rds[k].beat > 0) break; }}
            }}
        }}
        dut->snf0_axi_r_valid = (rd_idx >= 0) ? 1 : 0;
        if (rd_idx >= 0) {{
            auto& j = axi_rds[rd_idx];
            dut->snf0_axi_r_bits_id = j.id;
            dut->snf0_axi_r_bits_resp = 0;
            dut->snf0_axi_r_bits_last = (j.beat == j.len) ? 1 : 0;
            fill_256(dut->snf0_axi_r_bits_data, dram[j.addr & ~63ULL]);
        }}

        dut->clock = 0; dut->eval();

        // Sample handshakes before posedge
        bool req_fire[N_RNF], snp_fire[N_RNF], rsp_in_fire[N_RNF], dat_in_fire[N_RNF], rsp_out_fire[N_RNF], dat_out_fire[N_RNF];
        uint8_t snp_op[N_RNF], rsp_in_op[N_RNF], dat_in_beat[N_RNF], dat_out_op[N_RNF];
        uint64_t snp_addr[N_RNF], dat_in_val[N_RNF];
        bool snp_inv[N_RNF], snp_rts[N_RNF], rsp_in_excl[N_RNF], dat_in_last[N_RNF], dat_in_dirty[N_RNF], dat_in_excl[N_RNF], dat_out_last[N_RNF];
        #define SAMPLE_RNF(I) \\
            req_fire[I]     = dut->rnf##I##_cluster_req_valid && dut->rnf##I##_cluster_req_ready; \\
            snp_fire[I]     = dut->rnf##I##_cluster_snp_valid && dut->rnf##I##_cluster_snp_ready; \\
            snp_op[I]       = dut->rnf##I##_cluster_snp_bits_opcode; \\
            snp_addr[I]     = dut->rnf##I##_cluster_snp_bits_addr; \\
            snp_inv[I]      = dut->rnf##I##_cluster_snp_bits_invalidate != 0; \\
            snp_rts[I]      = dut->rnf##I##_cluster_snp_bits_retToSrc != 0; \\
            rsp_in_fire[I]  = dut->rnf##I##_cluster_rspIn_valid && dut->rnf##I##_cluster_rspIn_ready; \\
            rsp_in_op[I]    = dut->rnf##I##_cluster_rspIn_bits_opcode; \\
            rsp_in_excl[I]  = dut->rnf##I##_cluster_rspIn_bits_exclusiveOk != 0; \\
            dat_in_fire[I]  = dut->rnf##I##_cluster_datIn_valid && dut->rnf##I##_cluster_datIn_ready; \\
            dat_in_beat[I]  = dut->rnf##I##_cluster_datIn_bits_beat; \\
            dat_in_last[I]  = dut->rnf##I##_cluster_datIn_bits_last != 0; \\
            dat_in_dirty[I] = dut->rnf##I##_cluster_datIn_bits_dirty != 0; \\
            dat_in_excl[I]  = dut->rnf##I##_cluster_datIn_bits_exclusiveOk != 0; \\
            dat_in_val[I]   = read_256(dut->rnf##I##_cluster_datIn_bits_data); \\
            rsp_out_fire[I] = dut->rnf##I##_cluster_rspOut_valid && dut->rnf##I##_cluster_rspOut_ready; \\
            dat_out_fire[I] = dut->rnf##I##_cluster_datOut_valid && dut->rnf##I##_cluster_datOut_ready; \\
            dat_out_op[I]   = dut->rnf##I##_cluster_datOut_bits_opcode; \\
            dat_out_last[I] = dut->rnf##I##_cluster_datOut_bits_last != 0;
        SAMPLE_RNF(0) SAMPLE_RNF(1) SAMPLE_RNF(2) SAMPLE_RNF(3)
        #undef SAMPLE_RNF

        bool dma_ar_fire = dut->rni0_dmaAxi_ar_valid && dut->rni0_dmaAxi_ar_ready;
        bool dma_r_fire  = dut->rni0_dmaAxi_r_valid  && dut->rni0_dmaAxi_r_ready;
        bool dma_r_last  = dut->rni0_dmaAxi_r_bits_last != 0;
        uint64_t dma_r_val = read_256(dut->rni0_dmaAxi_r_bits_data);
        bool dma_aw_fire = dut->rni0_dmaAxi_aw_valid && dut->rni0_dmaAxi_aw_ready;
        bool dma_w_fire  = dut->rni0_dmaAxi_w_valid  && dut->rni0_dmaAxi_w_ready;
        bool dma_b_fire  = dut->rni0_dmaAxi_b_valid  && dut->rni0_dmaAxi_b_ready;

        bool snf_aw_fire = dut->snf0_axi_aw_valid && dut->snf0_axi_aw_ready;
        uint64_t snf_aw_addr = dut->snf0_axi_aw_bits_addr;
        uint8_t snf_aw_id = dut->snf0_axi_aw_bits_id, snf_aw_len = dut->snf0_axi_aw_bits_len;
        bool snf_w_fire  = dut->snf0_axi_w_valid  && dut->snf0_axi_w_ready;
        uint64_t snf_w_val = read_256(dut->snf0_axi_w_bits_data);
        uint32_t snf_w_strb = dut->snf0_axi_w_bits_strb;
        bool snf_w_last  = dut->snf0_axi_w_bits_last != 0;
        bool snf_b_fire  = dut->snf0_axi_b_valid  && dut->snf0_axi_b_ready;
        bool snf_ar_fire = dut->snf0_axi_ar_valid && dut->snf0_axi_ar_ready;
        uint64_t snf_ar_addr = dut->snf0_axi_ar_bits_addr;
        uint8_t snf_ar_id = dut->snf0_axi_ar_bits_id, snf_ar_len = dut->snf0_axi_ar_bits_len;
        bool snf_r_fire  = dut->snf0_axi_r_valid  && dut->snf0_axi_r_ready;

        dut->clock = 1; dut->eval();

        // Update SN-F AXI5 slave
        if (b_pend && b_delay > 0) b_delay--;
        if (snf_b_fire) b_pend = false;
        if (snf_aw_fire) {{ aw_hold = true; aw_addr = snf_aw_addr & ~63ULL; aw_id = snf_aw_id; aw_len = snf_aw_len; aw_beat = 0; }}
        if (snf_w_fire) {{
            if (snf_w_strb != 0xffffffffu) {{
                std::fprintf(stderr, "FAIL: SN-F AXI W strobe expected 0xffffffff on 64B line write, got 0x%08x!\\n", snf_w_strb);
                std::exit(1);
            }}
            if (aw_beat == 0) dram[aw_addr] = snf_w_val;
            aw_beat++;
            if (snf_w_last) {{ aw_hold = false; b_pend = true; b_id = aw_id; b_delay = rng32() % 3; }}
        }}
        for (auto& j : axi_rds) if (j.delay > 0) j.delay--;
        if (snf_ar_fire) axi_rds.push_back(AxiRdJob{{snf_ar_addr & ~63ULL, snf_ar_id, snf_ar_len, 0, (int)(rng32() % 5)}});
        if (snf_r_fire && rd_idx >= 0) {{
            if (axi_rds[rd_idx].beat == axi_rds[rd_idx].len) axi_rds.erase(axi_rds.begin() + rd_idx);
            else axi_rds[rd_idx].beat++;
        }}

        // Update RN-I DMA
        if (dma_ar_fire) dma_ar_sent = true;
        if (dma_r_fire) {{
            if (dma_r_beats == 0) dma_rd_val = dma_r_val;
            dma_r_beats++;
            if (dma_r_last) {{
                if (dma_noise_en && dma_addr == ADDR_D && dma_rd_val != dma_expected_d) {{
                    std::fprintf(stderr, "FAIL: RN-I DMA ReadNoSnp(D) got 0x%llx expected 0x%llx!\\n",
                                 (unsigned long long)dma_rd_val, (unsigned long long)dma_expected_d);
                    std::exit(1);
                }}
                dma_busy = false; dma_txns++;
            }}
        }}
        if (dma_aw_fire) dma_aw_sent = true;
        if (dma_w_fire) dma_w_beat++;
        if (dma_b_fire) {{
            if (dma_addr == ADDR_D) dma_expected_d = dma_val;
            dma_busy = false; dma_txns++;
        }}

        // Update all 4 RN-Fs
        for (int i = 0; i < N_RNF; ++i) {{
            auto& r = rnfs[i];
            if (r.snp.active && r.snp.delay > 0) r.snp.delay--;
            if (dat_out_fire[i]) {{
                if (dat_out_op[i] == 1 || dat_out_op[i] == 4) {{
                    if (dat_out_last[i]) r.snp.datSent = true;
                    else r.snp.datBeat++;
                }} else if (dat_out_op[i] == 2) {{
                    if (dat_out_last[i]) r.reqWbNeedDat = false;
                    else r.reqWbBeat++;
                }}
            }}
            if (rsp_out_fire[i] && r.snp.active) {{
                r.snp.rspSent = true;
                r.snp.active = false;
            }}
            if (snp_fire[i]) {{
                snoops++;
                uint64_t line = snp_addr[i] & ~63ULL;
                auto& cl = r.cache[line];
                bool hit_wb = (r.reqBusy && r.reqOp == 3 && !r.reqWbCancelled && (r.reqAddr & ~63ULL) == line);
                r.snp = PendingSnp{{}};
                r.snp.active = true; r.snp.op = snp_op[i]; r.snp.addr = line;
                r.snp.inv = snp_inv[i]; r.snp.retToSrc = snp_rts[i];
                r.snp.delay = rng32() % 3;
                r.snp.hit = hit_wb || (cl.st != CState::I);
                r.snp.dirty = hit_wb || (cl.st == CState::UD || cl.st == CState::SD);
                r.snp.data = hit_wb ? r.reqWbVal : cl.val;
                if (hit_wb) {{
                    r.reqWbCancelled = true;
                    if (!r.reqSent) {{
                        // WriteBackFull was not yet accepted by ChiRnf; abort locally so a stale WB is never issued after snoop handoff.
                        r.reqBusy = false;
                        r.reqDone = true;
                        r.reqWbNeedDat = false;
                    }}
                }}
                if (snp_inv[i]) {{
                    if (r.reqBusy && r.reqOp == 2 && (r.reqAddr & ~63ULL) == line) r.reqSnpInv = true;
                    if (!negctrl_drop_inv) {{
                        if (r.resValid && r.resAddr == line) r.resValid = false;
                        cl.st = CState::I; cl.val = 0;
                    }}
                }} else if (cl.st != CState::I) {{
                    cl.st = CState::SC;
                }}
            }}
            if (req_fire[i]) r.reqSent = true;
            if (rsp_in_fire[i]) {{
                if (r.reqBusy && (r.reqOp == 2 || r.reqOp == 3 || r.reqOp == 7)) {{
                    r.reqGotRsp = true;
                    if (r.reqOp == 3) {{ if (!r.reqWbNeedDat) {{ r.reqBusy = false; r.reqDone = true; }} }}
                    else {{ r.reqBusy = false; r.reqDone = true; }}
                }}
            }}
            if (r.reqBusy && r.reqOp == 3 && r.reqGotRsp && !r.reqWbNeedDat) {{
                r.reqBusy = false; r.reqDone = true;
            }}
            if (dat_in_fire[i]) {{
                if (dat_in_beat[i] == 0) {{
                    r.reqRdVal = dat_in_val[i];
                    r.reqRdDirty = dat_in_dirty[i];
                    r.reqRdExcl = dat_in_excl[i];
                }}
                r.reqRdBeats++;
                if (dat_in_last[i]) {{
                    r.reqBusy = false; r.reqDone = true;
                }}
            }}
        }}
    }}

    void start_rnf_req(int i, uint8_t op, uint64_t a, uint64_t wbVal = 0) {{
        auto& r = rnfs[i];
        r.reqBusy = true; r.reqSent = false; r.reqDone = false;
        r.reqOp = op; r.reqAddr = a; r.reqTxn = (r.nextTxn++) & 0x3f;
        r.reqWbVal = wbVal; r.reqWbNeedDat = (op == 3); r.reqWbCancelled = false; r.reqSnpInv = false; r.reqWbBeat = 0;
        r.reqGotRsp = false; r.reqRdBeats = 0; r.reqRdVal = 0;
        r.reqRdDirty = false; r.reqRdExcl = false;
    }}

    void wait_rnf(int i, const char* ctx) {{
        int lim = 5000;
        while (rnfs[i].reqBusy && lim-- > 0) step();
        if (lim <= 0) {{
            std::fprintf(stderr, "FAIL: Timeout waiting for rnf%d %s (addr=0x%llx syscoAck=%d)\\n",
                         i, ctx, (unsigned long long)rnfs[i].reqAddr, rnf_sysco_ack(i) ? 1 : 0);
            std::exit(1);
        }}
    }}

    // Flush all dirty lines across all 4 RN-Fs and invalidate all caches to clean baseline
    void flush_and_reset_lines(uint64_t vx, uint64_t vy, uint64_t vz) {{
        bool prev_noise = dma_noise_en;
        dma_noise_en = false;
        int dlim = 4000;
        while (dma_busy && dlim-- > 0) step();
        for (int i = 0; i < N_RNF; ++i) {{
            if (!rnfs[i].syscoReq) {{
                rnfs[i].syscoReq = true;
                int slim = 3000;
                while (!rnf_sysco_ack(i) && slim-- > 0) step();
            }}
            for (uint64_t a : {{ADDR_X, ADDR_Y, ADDR_Z, ADDR_A}}) {{
                auto& cl = rnfs[i].cache[a];
                if (cl.st == CState::UD || cl.st == CState::SD) {{
                    uint64_t wbv = cl.val;
                    cl.st = CState::I; cl.val = 0;
                    start_rnf_req(i, 3, a, wbv);
                    wait_rnf(i, "FlushWB");
                }} else if (cl.st == CState::SC || cl.st == CState::UC) {{
                    cl.st = CState::I; cl.val = 0;
                    start_rnf_req(i, 7, a, 0);
                    wait_rnf(i, "FlushEvict");
                }}
            }}
            rnfs[i].sbuf.clear();
            rnfs[i].resValid = false;
        }}
        if (HAS_L3) {{
            for (uint64_t a : {{ADDR_X, ADDR_Y, ADDR_Z, ADDR_A}}) {{
                start_rnf_req(0, 7, a, 0);
                wait_rnf(0, "FlushL3Cmo");
            }}
        }}
        int q = 2000;
        while ((aw_hold || b_pend || !axi_rds.empty() || !dut->rnf0_idle || !dut->rnf1_idle ||
                !dut->rnf2_idle || !dut->rnf3_idle || !dut->rni0_idle || !dut->icn_idle ||
                !dut->hnf0_idle || !dut->snf0_idle) && q-- > 0) step();
        for (int k = 0; k < 10; ++k) step();
        dram[ADDR_X] = vx; dram[ADDR_Y] = vy; dram[ADDR_Z] = vz; dram[ADDR_A] = 0;
        dma_noise_en = prev_noise;
    }}

    // Coherent read on RN-F i (blocking helper for setup/verification)
    uint64_t sync_read(int i, uint64_t a) {{
        auto& cl = rnfs[i].cache[a];
        if (cl.st != CState::I) return cl.val;
        start_rnf_req(i, 0, a);
        wait_rnf(i, "SyncRead");
        cl.st = rnfs[i].reqRdExcl ? (rnfs[i].reqRdDirty ? CState::UD : CState::UC)
                                  : (rnfs[i].reqRdDirty ? CState::SD : CState::SC);
        cl.val = rnfs[i].reqRdVal;
        return cl.val;
    }}

    // Coherent write on RN-F i (blocking helper for setup)
    void sync_write(int i, uint64_t a, uint64_t v) {{
        auto& cl = rnfs[i].cache[a];
        if (cl.st == CState::UC || cl.st == CState::UD) {{
            cl.st = CState::UD; cl.val = v; return;
        }}
        if (cl.st == CState::SC || cl.st == CState::SD) {{
            start_rnf_req(i, 2, a);
            wait_rnf(i, "SyncMakeUnique");
        }} else {{
            start_rnf_req(i, 1, a);
            wait_rnf(i, "SyncReadUnique");
        }}
        cl.st = CState::UD; cl.val = v;
    }}

    // Randomize initial cache placement of line a before a litmus trial (hits I/SC/UC/UD!)
    void prep_line(uint64_t a, uint64_t initVal) {{
        uint32_t m = rng32() % 5;
        if (m == 0) {{ /* keep clean in DRAM only -> DMT miss */ }}
        else if (m == 1) {{ int n = rng32() % N_RNF; sync_read(n, a); }}
        else if (m == 2) {{ int n = rng32() % N_RNF; sync_write(n, a, initVal); }}
        else if (m == 3) {{ int n0 = rng32() % N_RNF, n1 = (n0 + 1) % N_RNF; sync_read(n0, a); sync_read(n1, a); }}
        else {{ int n = rng32() % N_RNF; sync_write(n, a, initVal); sync_read((n + 1) % N_RNF, a); }}
    }}
}};

// Micro-thread program for single-cycle concurrent multi-node litmus execution
enum class OpKind {{ LD, ST, FENCE }};
struct MicroOp {{
    OpKind kind;
    uint64_t addr;
    uint64_t wval;
    int dstReg;
}};

struct ThreadRunner {{
    int node = 0;
    std::vector<MicroOp> ops;
    size_t pc = 0;
    int startDelay = 0;
    bool unfencedSB = false;
    bool waitingBus = false;
    uint8_t pendingBusOp = 0; // 0=LD, 1=ST_RU, 2=ST_MU
    uint64_t pendingAddr = 0;
    uint64_t pendingWval = 0;
    int pendingDstReg = -1;
    std::array<uint64_t, 4> regs = {{0, 0, 0, 0}};

    bool done(const ChiBus& bus) const {{
        return pc >= ops.size() && !waitingBus && bus.rnfs[node].sbuf.empty();
    }}
}};

static void run_litmus_threads(ChiBus& bus, std::vector<ThreadRunner>& ths) {{
    int lim = 30000;
    while (lim-- > 0) {{
        bool all_done = true;
        for (auto& th : ths) {{
            auto& r = bus.rnfs[th.node];
            // Complete active bus transaction first
            if (th.waitingBus && !r.reqBusy) {{
                th.waitingBus = false;
                auto& cl = r.cache[th.pendingAddr];
                if (th.pendingBusOp == 0) {{
                    cl.st = r.reqRdExcl ? (r.reqRdDirty ? CState::UD : CState::UC)
                                        : (r.reqRdDirty ? CState::SD : CState::SC);
                    cl.val = r.reqRdVal;
                    if (th.pendingDstReg >= 0) th.regs[th.pendingDstReg] = cl.val;
                }} else {{
                    cl.st = CState::UD;
                    cl.val = th.pendingWval;
                }}
            }}

            // Drain unfenced store buffer if idle on bus
            if (!th.waitingBus && !r.reqBusy && !r.sbuf.empty()) {{
                if (r.sbuf.front().delay > 0) {{
                    r.sbuf.front().delay--;
                }} else {{
                    auto sb = r.sbuf.front();
                    auto& cl = r.cache[sb.addr];
                    if (cl.st == CState::UC || cl.st == CState::UD) {{
                        cl.st = CState::UD; cl.val = sb.val;
                        r.sbuf.pop_front();
                    }} else {{
                        r.sbuf.pop_front();
                        uint8_t op = (cl.st == CState::SC || cl.st == CState::SD) ? 2 : 1;
                        bus.start_rnf_req(th.node, op, sb.addr);
                        th.waitingBus = true; th.pendingBusOp = op;
                        th.pendingAddr = sb.addr; th.pendingWval = sb.val; th.pendingDstReg = -1;
                    }}
                }}
            }}

            // Issue next micro-op on exact same cycle across all threads!
            if (!th.waitingBus && !r.reqBusy && th.pc < th.ops.size()) {{
                if (th.startDelay > 0) {{
                    th.startDelay--;
                }} else {{
                    const auto& op = th.ops[th.pc];
                    if (op.kind == OpKind::FENCE) {{
                        if (r.sbuf.empty()) th.pc++;
                    }} else if (op.kind == OpKind::ST) {{
                        if (th.unfencedSB) {{
                            r.sbuf.push_back(StoreBufEntry{{op.addr, op.wval, (int)(2 + (rng32() % 5))}});
                            th.pc++;
                        }} else {{
                            auto& cl = r.cache[op.addr];
                            if (cl.st == CState::UC || cl.st == CState::UD) {{
                                cl.st = CState::UD; cl.val = op.wval;
                                th.pc++;
                            }} else {{
                                uint8_t bop = (cl.st == CState::SC || cl.st == CState::SD) ? 2 : 1;
                                bus.start_rnf_req(th.node, bop, op.addr);
                                th.waitingBus = true; th.pendingBusOp = bop;
                                th.pendingAddr = op.addr; th.pendingWval = op.wval; th.pendingDstReg = -1;
                                th.pc++;
                            }}
                        }}
                    }} else {{ // LD
                        // Store-buffer forwarding for same address
                        bool fwd = false;
                        for (auto it = r.sbuf.rbegin(); it != r.sbuf.rend(); ++it) {{
                            if (it->addr == op.addr) {{
                                if (op.dstReg >= 0) th.regs[op.dstReg] = it->val;
                                fwd = true; break;
                            }}
                        }}
                        if (fwd) {{
                            th.pc++;
                        }} else {{
                            auto& cl = r.cache[op.addr];
                            if (cl.st != CState::I) {{
                                if (op.dstReg >= 0) th.regs[op.dstReg] = cl.val;
                                th.pc++;
                            }} else {{
                                bus.start_rnf_req(th.node, 0, op.addr);
                                th.waitingBus = true; th.pendingBusOp = 0;
                                th.pendingAddr = op.addr; th.pendingDstReg = op.dstReg;
                                th.pc++;
                            }}
                        }}
                    }}
                }}
            }}
            if (!th.done(bus)) all_done = false;
        }}
        if (all_done) return;
        bus.step();
    }}
    std::fprintf(stderr, "FAIL: Litmus threads timed out (possible deadlock)!\\n");
    std::exit(1);
}}

int main(int argc, char** argv) {{
    Verilated::commandArgs(argc, argv);
    int trials = 150;
    int torture_txns = 52000;
    if (argc >= 2) trials = std::atoi(argv[1]);
    if (argc >= 3) torture_txns = std::atoi(argv[2]);
    if (argc >= 4) g_rng = std::strtoull(argv[3], nullptr, 0) | 1ULL;

    ChiBus bus;
    if (argc >= 5 && std::strcmp(argv[4], "negctrl") == 0) bus.negctrl_drop_inv = true;
    bus.dut = new V{top_name};
    bus.reset_all();
    bus.dma_noise_en = true;

    auto run_named = [&](const char* name, bool must_zero, auto fn) {{
        int forbidden = 0, interesting = 0;
        for (int t = 0; t < trials; ++t) {{
            bus.flush_and_reset_lines(0, 0, 0);
            // Randomize initial cacheline states so every litmus hits DCT, DMT, back-inv!
            bus.prep_line(ADDR_X, 0);
            bus.prep_line(ADDR_Y, 0);
            if ((t & 3) == 0) bus.prep_line(ADDR_Z, 0);
            if ((t & 7) == 0) bus.prep_line(ADDR_A, 0); // directory conflict alias
            auto res = fn(t);
            if (res.first) forbidden++;
            if (res.second) interesting++;
        }}
        std::printf("LITMUS %s trials=%d forbidden=%d interesting=%d must_zero=%d\\n",
                    name, trials, forbidden, interesting, must_zero ? 1 : 0);
        if (must_zero && forbidden > 0) {{
            std::fprintf(stderr, "FAIL: RVWMO litmus %s observed %d FORBIDDEN outcomes!\\n", name, forbidden);
            return false;
        }}
        return true;
    }};

    bool ok = true;
    // 1. MP+fence (unfencedSB=true so FENCE actively drains buffered stores over the fabric)
    ok &= run_named("MP+fence", true, [&](int) {{
        std::vector<ThreadRunner> th(2);
        th[0].node = 0; th[0].unfencedSB = true; th[0].startDelay = rng32() % 2;
        th[0].ops = {{{{OpKind::ST, ADDR_X, 1, -1}}, {{OpKind::FENCE, 0, 0, -1}}, {{OpKind::ST, ADDR_Y, 1, -1}}}};
        th[1].node = 1; th[1].unfencedSB = true; th[1].startDelay = rng32() % 2;
        th[1].ops = {{{{OpKind::LD, ADDR_Y, 0, 0}}, {{OpKind::FENCE, 0, 0, -1}}, {{OpKind::LD, ADDR_X, 0, 1}}}};
        run_litmus_threads(bus, th);
        bool forb = (th[1].regs[0] == 1 && th[1].regs[1] == 0);
        bool intr = (th[1].regs[0] == 1 && th[1].regs[1] == 1);
        return std::make_pair(forb, intr);
    }});
    // 2. MP (unfenced)
    ok &= run_named("MP", false, [&](int) {{
        std::vector<ThreadRunner> th(2);
        th[0].node = 0; th[0].unfencedSB = true; th[0].startDelay = rng32() % 2;
        th[0].ops = {{{{OpKind::ST, ADDR_X, 1, -1}}, {{OpKind::ST, ADDR_Y, 1, -1}}}};
        th[1].node = 1; th[1].unfencedSB = true; th[1].startDelay = rng32() % 2;
        th[1].ops = {{{{OpKind::LD, ADDR_Y, 0, 0}}, {{OpKind::LD, ADDR_X, 0, 1}}}};
        run_litmus_threads(bus, th);
        bool forb = (th[1].regs[0] == 1 && th[1].regs[1] == 0);
        bool intr = (th[1].regs[0] == 1 && th[1].regs[1] == 1);
        return std::make_pair(forb, intr);
    }});
    // 3. SB+fence
    ok &= run_named("SB+fence", true, [&](int) {{
        std::vector<ThreadRunner> th(2);
        th[0].node = 0; th[0].unfencedSB = true; th[0].startDelay = rng32() % 2;
        th[0].ops = {{{{OpKind::ST, ADDR_X, 1, -1}}, {{OpKind::FENCE, 0, 0, -1}}, {{OpKind::LD, ADDR_Y, 0, 0}}}};
        th[1].node = 1; th[1].unfencedSB = true; th[1].startDelay = rng32() % 2;
        th[1].ops = {{{{OpKind::ST, ADDR_Y, 1, -1}}, {{OpKind::FENCE, 0, 0, -1}}, {{OpKind::LD, ADDR_X, 0, 0}}}};
        run_litmus_threads(bus, th);
        bool forb = (th[0].regs[0] == 0 && th[1].regs[0] == 0);
        bool intr = (th[0].regs[0] == 1 || th[1].regs[0] == 1);
        return std::make_pair(forb, intr);
    }});
    // 4. SB (unfenced)
    ok &= run_named("SB", false, [&](int) {{
        std::vector<ThreadRunner> th(2);
        th[0].node = 0; th[0].unfencedSB = true; th[0].startDelay = rng32() % 2;
        th[0].ops = {{{{OpKind::ST, ADDR_X, 1, -1}}, {{OpKind::LD, ADDR_Y, 0, 0}}}};
        th[1].node = 1; th[1].unfencedSB = true; th[1].startDelay = rng32() % 2;
        th[1].ops = {{{{OpKind::ST, ADDR_Y, 1, -1}}, {{OpKind::LD, ADDR_X, 0, 0}}}};
        run_litmus_threads(bus, th);
        bool forb = (th[0].regs[0] == 0 && th[1].regs[0] == 0);
        bool intr = forb;
        return std::make_pair(forb, intr);
    }});
    // 5. LB+fence
    ok &= run_named("LB+fence", true, [&](int) {{
        std::vector<ThreadRunner> th(2);
        th[0].node = 0; th[0].unfencedSB = true; th[0].startDelay = rng32() % 2;
        th[0].ops = {{{{OpKind::LD, ADDR_X, 0, 0}}, {{OpKind::FENCE, 0, 0, -1}}, {{OpKind::ST, ADDR_Y, 1, -1}}}};
        th[1].node = 1; th[1].unfencedSB = true; th[1].startDelay = rng32() % 2;
        th[1].ops = {{{{OpKind::LD, ADDR_Y, 0, 0}}, {{OpKind::FENCE, 0, 0, -1}}, {{OpKind::ST, ADDR_X, 1, -1}}}};
        run_litmus_threads(bus, th);
        bool forb = (th[0].regs[0] == 1 && th[1].regs[0] == 1);
        bool intr = (th[0].regs[0] == 1 || th[1].regs[0] == 1);
        return std::make_pair(forb, intr);
    }});
    // 6. LB (unfenced)
    ok &= run_named("LB", true, [&](int) {{
        std::vector<ThreadRunner> th(2);
        th[0].node = 0; th[0].unfencedSB = true; th[0].startDelay = rng32() % 2;
        th[0].ops = {{{{OpKind::LD, ADDR_X, 0, 0}}, {{OpKind::ST, ADDR_Y, 1, -1}}}};
        th[1].node = 1; th[1].unfencedSB = true; th[1].startDelay = rng32() % 2;
        th[1].ops = {{{{OpKind::LD, ADDR_Y, 0, 0}}, {{OpKind::ST, ADDR_X, 1, -1}}}};
        run_litmus_threads(bus, th);
        bool forb = (th[0].regs[0] == 1 && th[1].regs[0] == 1);
        bool intr = (th[0].regs[0] == 1 || th[1].regs[0] == 1);
        return std::make_pair(forb, intr);
    }});
    // 7. IRIW+fence (4 threads!)
    ok &= run_named("IRIW+fence", true, [&](int) {{
        std::vector<ThreadRunner> th(4);
        th[0].node = 0; th[0].unfencedSB = true; th[0].startDelay = rng32() % 2; th[0].ops = {{{{OpKind::ST, ADDR_X, 1, -1}}}};
        th[1].node = 1; th[1].unfencedSB = true; th[1].startDelay = rng32() % 2; th[1].ops = {{{{OpKind::ST, ADDR_Y, 1, -1}}}};
        th[2].node = 2; th[2].unfencedSB = true; th[2].startDelay = rng32() % 2; th[2].ops = {{{{OpKind::LD, ADDR_X, 0, 0}}, {{OpKind::FENCE, 0, 0, -1}}, {{OpKind::LD, ADDR_Y, 0, 1}}}};
        th[3].node = 3; th[3].unfencedSB = true; th[3].startDelay = rng32() % 2; th[3].ops = {{{{OpKind::LD, ADDR_Y, 0, 0}}, {{OpKind::FENCE, 0, 0, -1}}, {{OpKind::LD, ADDR_X, 0, 1}}}};
        run_litmus_threads(bus, th);
        bool forb = (th[2].regs[0] == 1 && th[2].regs[1] == 0 && th[3].regs[0] == 1 && th[3].regs[1] == 0);
        bool intr = (th[2].regs[0] == 1 && th[3].regs[0] == 1);
        return std::make_pair(forb, intr);
    }});
    // 8. WRC+fence (3 threads)
    ok &= run_named("WRC+fence", true, [&](int) {{
        std::vector<ThreadRunner> th(3);
        th[0].node = 0; th[0].unfencedSB = true; th[0].startDelay = rng32() % 2; th[0].ops = {{{{OpKind::ST, ADDR_X, 1, -1}}}};
        th[1].node = 1; th[1].unfencedSB = true; th[1].startDelay = rng32() % 2; th[1].ops = {{{{OpKind::LD, ADDR_X, 0, 0}}, {{OpKind::FENCE, 0, 0, -1}}, {{OpKind::ST, ADDR_Y, 1, -1}}}};
        th[2].node = 2; th[2].unfencedSB = true; th[2].startDelay = rng32() % 2; th[2].ops = {{{{OpKind::LD, ADDR_Y, 0, 0}}, {{OpKind::FENCE, 0, 0, -1}}, {{OpKind::LD, ADDR_X, 0, 1}}}};
        run_litmus_threads(bus, th);
        bool forb = (th[1].regs[0] == 1 && th[2].regs[0] == 1 && th[2].regs[1] == 0);
        bool intr = (th[1].regs[0] == 1 && th[2].regs[0] == 1 && th[2].regs[1] == 1);
        return std::make_pair(forb, intr);
    }});
    // 9. RWC+fence (3 threads)
    ok &= run_named("RWC+fence", true, [&](int) {{
        std::vector<ThreadRunner> th(3);
        th[0].node = 0; th[0].unfencedSB = true; th[0].startDelay = rng32() % 2; th[0].ops = {{{{OpKind::ST, ADDR_X, 1, -1}}}};
        th[1].node = 1; th[1].unfencedSB = true; th[1].startDelay = rng32() % 2; th[1].ops = {{{{OpKind::LD, ADDR_X, 0, 0}}, {{OpKind::FENCE, 0, 0, -1}}, {{OpKind::LD, ADDR_Y, 0, 1}}}};
        th[2].node = 2; th[2].unfencedSB = true; th[2].startDelay = rng32() % 2; th[2].ops = {{{{OpKind::ST, ADDR_Y, 1, -1}}, {{OpKind::FENCE, 0, 0, -1}}, {{OpKind::LD, ADDR_X, 0, 0}}}};
        run_litmus_threads(bus, th);
        bool forb = (th[1].regs[0] == 1 && th[1].regs[1] == 0 && th[2].regs[0] == 0);
        bool intr = (th[1].regs[0] == 1 && th[2].regs[0] == 1);
        return std::make_pair(forb, intr);
    }});
    // 10. 2+2W+fence
    ok &= run_named("2+2W+fence", true, [&](int) {{
        std::vector<ThreadRunner> th(2);
        th[0].node = 0; th[0].unfencedSB = true; th[0].startDelay = rng32() % 2;
        th[0].ops = {{{{OpKind::ST, ADDR_X, 1, -1}}, {{OpKind::FENCE, 0, 0, -1}}, {{OpKind::ST, ADDR_Y, 2, -1}}}};
        th[1].node = 1; th[1].unfencedSB = true; th[1].startDelay = rng32() % 2;
        th[1].ops = {{{{OpKind::ST, ADDR_Y, 1, -1}}, {{OpKind::FENCE, 0, 0, -1}}, {{OpKind::ST, ADDR_X, 2, -1}}}};
        run_litmus_threads(bus, th);
        uint64_t fx = bus.sync_read(2, ADDR_X);
        uint64_t fy = bus.sync_read(3, ADDR_Y);
        bool forb = (fx == 1 && fy == 1);
        bool intr = (fx == 2 && fy == 2);
        return std::make_pair(forb, intr);
    }});
    // 11. ISA2+fence (3 threads, 3 addresses X/Y/Z)
    ok &= run_named("ISA2+fence", true, [&](int) {{
        std::vector<ThreadRunner> th(3);
        th[0].node = 0; th[0].unfencedSB = true; th[0].startDelay = rng32() % 2;
        th[0].ops = {{{{OpKind::ST, ADDR_X, 1, -1}}, {{OpKind::FENCE, 0, 0, -1}}, {{OpKind::ST, ADDR_Y, 1, -1}}}};
        th[1].node = 1; th[1].unfencedSB = true; th[1].startDelay = rng32() % 2;
        th[1].ops = {{{{OpKind::LD, ADDR_Y, 0, 0}}, {{OpKind::FENCE, 0, 0, -1}}, {{OpKind::ST, ADDR_Z, 1, -1}}}};
        th[2].node = 2; th[2].unfencedSB = true; th[2].startDelay = rng32() % 2;
        th[2].ops = {{{{OpKind::LD, ADDR_Z, 0, 0}}, {{OpKind::FENCE, 0, 0, -1}}, {{OpKind::LD, ADDR_X, 0, 1}}}};
        run_litmus_threads(bus, th);
        bool forb = (th[1].regs[0] == 1 && th[2].regs[0] == 1 && th[2].regs[1] == 0);
        bool intr = (th[1].regs[0] == 1 && th[2].regs[0] == 1 && th[2].regs[1] == 1);
        return std::make_pair(forb, intr);
    }});
    // 12. CoRR (same address, NO fence!)
    ok &= run_named("CoRR", true, [&](int) {{
        std::vector<ThreadRunner> th(2);
        th[0].node = 0; th[0].startDelay = rng32() % 2; th[0].ops = {{{{OpKind::ST, ADDR_X, 1, -1}}}};
        th[1].node = 1; th[1].startDelay = rng32() % 2; th[1].ops = {{{{OpKind::LD, ADDR_X, 0, 0}}, {{OpKind::LD, ADDR_X, 0, 1}}}};
        run_litmus_threads(bus, th);
        bool forb = (th[1].regs[0] == 1 && th[1].regs[1] == 0);
        bool intr = (th[1].regs[0] == 0 && th[1].regs[1] == 1);
        return std::make_pair(forb, intr);
    }});
    // 13. CoRW (same address, NO fence!)
    ok &= run_named("CoRW", true, [&](int) {{
        std::vector<ThreadRunner> th(2);
        th[0].node = 0; th[0].startDelay = rng32() % 2; th[0].ops = {{{{OpKind::ST, ADDR_X, 1, -1}}}};
        th[1].node = 1; th[1].startDelay = rng32() % 2; th[1].ops = {{{{OpKind::LD, ADDR_X, 0, 0}}, {{OpKind::ST, ADDR_X, 2, -1}}}};
        run_litmus_threads(bus, th);
        uint64_t fx = bus.sync_read(2, ADDR_X);
        bool forb = (th[1].regs[0] == 2) || (th[1].regs[0] == 1 && fx == 1);
        bool intr = (th[1].regs[0] == 1 && fx == 2);
        return std::make_pair(forb, intr);
    }});
    // 14. CoWR (same address, NO fence!)
    ok &= run_named("CoWR", true, [&](int) {{
        std::vector<ThreadRunner> th(2);
        th[0].node = 0; th[0].startDelay = rng32() % 2; th[0].ops = {{{{OpKind::ST, ADDR_X, 1, -1}}, {{OpKind::LD, ADDR_X, 0, 0}}}};
        th[1].node = 1; th[1].startDelay = rng32() % 2; th[1].ops = {{{{OpKind::ST, ADDR_X, 2, -1}}}};
        run_litmus_threads(bus, th);
        bool forb = (th[0].regs[0] == 0);
        bool intr = (th[0].regs[0] == 2);
        return std::make_pair(forb, intr);
    }});
    // 15. CoWW (same address, NO fence!)
    ok &= run_named("CoWW", true, [&](int) {{
        std::vector<ThreadRunner> th(3);
        th[0].node = 0; th[0].startDelay = 0; th[0].ops = {{{{OpKind::ST, ADDR_X, 1, -1}}, {{OpKind::ST, ADDR_X, 2, -1}}}};
        th[1].node = 1; th[1].startDelay = rng32() % 2; th[1].ops = {{{{OpKind::LD, ADDR_X, 0, 0}}}};
        th[2].node = 2; th[2].startDelay = rng32() % 2; th[2].ops = {{{{OpKind::LD, ADDR_X, 0, 0}}}};
        run_litmus_threads(bus, th);
        uint64_t fx = bus.sync_read(3, ADDR_X);
        bool forb = (fx == 1);
        bool intr = (th[1].regs[0] == 1 && fx == 2);
        return std::make_pair(forb, intr);
    }});

    // Scope note: CHI-E AMOADD/AMOSWAP/LR_SC verify CHI cache-ownership SWMR and snoop-invalidation
    // atomicity across 4 RN-Fs; hardware AMO ALU and hardware reservation registers are verified in
    // the detached ClusterL2+HomeNode fabric below.
    // 16. AMOADD (4 concurrent RN-Fs, 64 increments each = 256 total, exclusive ownership RMW)
    {{
        bus.flush_and_reset_lines(0, 0, 0);
        const int per_node = 64;
        std::array<int, N_RNF> done_cnt = {{0, 0, 0, 0}};
        std::array<bool, N_RNF> wait_own = {{false, false, false, false}};
        std::set<uint64_t> seen_old;
        int forb = 0;
        int lim = 200000;
        while (lim-- > 0) {{
            bool all = true;
            for (int i = 0; i < N_RNF; ++i) {{
                auto& r = bus.rnfs[i];
                if (wait_own[i] && !r.reqBusy) {{
                    if (r.reqOp == 2 && r.reqSnpInv) {{
                        // CleanUnique/MakeUnique was invalidated by a racing peer before Comp -> re-acquire with ReadUnique!
                        bus.start_rnf_req(i, 1, ADDR_X);
                    }} else {{
                        wait_own[i] = false;
                        auto& cl = r.cache[ADDR_X];
                        if (r.reqOp == 1) cl.val = r.reqRdVal;
                        cl.st = CState::UD;
                        uint64_t oldv = cl.val;
                        if (!seen_old.insert(oldv).second) forb++;
                        cl.val = oldv + 1;
                        done_cnt[i]++;
                    }}
                }}
                if (!wait_own[i] && !r.reqBusy && done_cnt[i] < per_node) {{
                    auto& cl = r.cache[ADDR_X];
                    if (cl.st == CState::UC || cl.st == CState::UD) {{
                        cl.st = CState::UD;
                        uint64_t oldv = cl.val;
                        if (!seen_old.insert(oldv).second) forb++;
                        cl.val = oldv + 1;
                        done_cnt[i]++;
                    }} else {{
                        uint8_t op = (cl.st == CState::SC || cl.st == CState::SD) ? 2 : 1;
                        bus.start_rnf_req(i, op, ADDR_X);
                        wait_own[i] = true;
                    }}
                }}
                if (done_cnt[i] < per_node || wait_own[i]) all = false;
            }}
            if (all) break;
            bus.step();
        }}
        uint64_t final_x = bus.sync_read(0, ADDR_X);
        if (final_x != (uint64_t)(N_RNF * per_node) || (int)seen_old.size() != N_RNF * per_node) forb++;
        std::printf("LITMUS AMOADD trials=%d forbidden=%d interesting=%d must_zero=1\\n",
                    N_RNF * per_node, forb, (int)seen_old.size());
        if (forb > 0) ok = false;
    }}

    // 17. AMOSWAP (4 concurrent RN-Fs swapping unique tokens 1..256 -> exact permutation!)
    {{
        bus.flush_and_reset_lines(0, 0, 0);
        const int per_node = 64;
        std::array<int, N_RNF> done_cnt = {{0, 0, 0, 0}};
        std::array<bool, N_RNF> wait_own = {{false, false, false, false}};
        std::set<uint64_t> tokens;
        int forb = 0;
        int lim = 200000;
        while (lim-- > 0) {{
            bool all = true;
            for (int i = 0; i < N_RNF; ++i) {{
                auto& r = bus.rnfs[i];
                if (wait_own[i] && !r.reqBusy) {{
                    if (r.reqOp == 2 && r.reqSnpInv) {{
                        bus.start_rnf_req(i, 1, ADDR_X);
                    }} else {{
                        wait_own[i] = false;
                        auto& cl = r.cache[ADDR_X];
                        if (r.reqOp == 1) cl.val = r.reqRdVal;
                        cl.st = CState::UD;
                        uint64_t oldv = cl.val;
                        if (!tokens.insert(oldv).second) forb++;
                        cl.val = (uint64_t)(i * per_node + done_cnt[i] + 1);
                        done_cnt[i]++;
                    }}
                }}
                if (!wait_own[i] && !r.reqBusy && done_cnt[i] < per_node) {{
                    auto& cl = r.cache[ADDR_X];
                    if (cl.st == CState::UC || cl.st == CState::UD) {{
                        cl.st = CState::UD;
                        uint64_t oldv = cl.val;
                        if (!tokens.insert(oldv).second) forb++;
                        cl.val = (uint64_t)(i * per_node + done_cnt[i] + 1);
                        done_cnt[i]++;
                    }} else {{
                        uint8_t op = (cl.st == CState::SC || cl.st == CState::SD) ? 2 : 1;
                        bus.start_rnf_req(i, op, ADDR_X);
                        wait_own[i] = true;
                    }}
                }}
                if (done_cnt[i] < per_node || wait_own[i]) all = false;
            }}
            if (all) break;
            bus.step();
        }}
        uint64_t final_x = bus.sync_read(0, ADDR_X);
        if (!tokens.insert(final_x).second) forb++;
        if ((int)tokens.size() != N_RNF * per_node + 1) forb++;
        std::printf("LITMUS AMOSWAP trials=%d forbidden=%d interesting=%d must_zero=1\\n",
                    N_RNF * per_node, forb, (int)tokens.size());
        if (forb > 0) ok = false;
    }}

    // 18. LR_SC (4 concurrent RN-Fs doing LR/SC increment + non-zero reservation delay window!)
    {{
        bus.flush_and_reset_lines(0, 0, 0);
        const int target_succ = 128;
        int succ_total = 0, sc_fail_total = 0, forb = 0;
        std::array<int, N_RNF> phase = {{0, 0, 0, 0}}; // 0=issue LR, 1=wait LR, 2=wait SC own, 3=LR->SC delay window
        std::array<int, N_RNF> lr_delay = {{0, 0, 0, 0}};
        std::array<uint64_t, N_RNF> lr_val = {{0, 0, 0, 0}};
        int lim = 300000;
        while (succ_total < target_succ && lim-- > 0) {{
            for (int i = 0; i < N_RNF; ++i) {{
                auto& r = bus.rnfs[i];
                if (phase[i] == 1 && !r.reqBusy) {{
                    auto& cl = r.cache[ADDR_X];
                    cl.st = r.reqRdExcl ? (r.reqRdDirty ? CState::UD : CState::UC)
                                        : (r.reqRdDirty ? CState::SD : CState::SC);
                    cl.val = r.reqRdVal;
                    lr_val[i] = cl.val;
                    r.resValid = true; r.resAddr = ADDR_X;
                    // Always expose reservation for 1..4 bus cycles so peer RN-Fs can snoop-invalidate it
                    lr_delay[i] = 1 + (int)(rng32() & 3u);
                    phase[i] = 3;
                }} else if (phase[i] == 3) {{
                    if (lr_delay[i] > 0) {{
                        lr_delay[i]--;
                    }} else if (!r.reqBusy) {{
                        auto& cl = r.cache[ADDR_X];
                        if (!r.resValid || r.resAddr != ADDR_X || cl.st == CState::I) {{
                            r.resValid = false;
                            sc_fail_total++;
                            phase[i] = 0;
                        }} else if (cl.st == CState::UC || cl.st == CState::UD) {{
                            cl.st = CState::UD; cl.val = lr_val[i] + 1;
                            r.resValid = false;
                            succ_total++;
                            phase[i] = 0;
                        }} else {{
                            bus.start_rnf_req(i, 2, ADDR_X); // MakeUnique
                            phase[i] = 2;
                        }}
                    }}
                }} else if (phase[i] == 2 && !r.reqBusy) {{
                    auto& cl = r.cache[ADDR_X];
                    if (r.reqSnpInv) {{
                        cl.st = CState::I; cl.val = 0;
                        sc_fail_total++;
                        bus.start_rnf_req(i, 7, ADDR_X, 0); // Evict stale exclusive grant
                    }} else if (r.resValid && r.resAddr == ADDR_X) {{
                        cl.st = CState::UD; cl.val = lr_val[i] + 1;
                        r.resValid = false;
                        succ_total++;
                    }} else {{
                        cl.st = CState::UC;
                        sc_fail_total++;
                    }}
                    phase[i] = 0;
                }} else if (phase[i] == 0 && !r.reqBusy && succ_total < target_succ) {{
                    auto& cl = r.cache[ADDR_X];
                    if (cl.st != CState::I && (rng32() & 3u) != 0) {{
                        lr_val[i] = cl.val;
                        r.resValid = true; r.resAddr = ADDR_X;
                        // Even on UC/UD cache hit, wait 1..4 cycles before SC so peer snoops can race
                        lr_delay[i] = 1 + (int)(rng32() & 3u);
                        phase[i] = 3;
                    }} else {{
                        if (cl.st == CState::UD || cl.st == CState::SD) {{
                            uint64_t wbv = cl.val; cl.st = CState::I; cl.val = 0;
                            bus.start_rnf_req(i, 3, ADDR_X, wbv);
                        }} else {{
                            bus.start_rnf_req(i, 0, ADDR_X);
                            phase[i] = 1;
                        }}
                    }}
                }}
            }}
            bus.step();
        }}
        // Drain any in-flight phase 1/2/3
        int drain = 10000;
        while (drain-- > 0) {{
            bool any = false;
            for (int i = 0; i < N_RNF; ++i) {{
                auto& r = bus.rnfs[i];
                if (r.reqBusy) {{ any = true; continue; }}
                if (phase[i] == 2) {{
                    auto& cl = r.cache[ADDR_X];
                    if (r.reqSnpInv) {{ cl.st = CState::I; cl.val = 0; sc_fail_total++; bus.start_rnf_req(i, 7, ADDR_X, 0); }}
                    else if (r.resValid && r.resAddr == ADDR_X) {{ cl.st = CState::UD; cl.val = lr_val[i] + 1; r.resValid = false; succ_total++; }}
                    else {{ cl.st = CState::UC; sc_fail_total++; }}
                    phase[i] = 0;
                }} else if (phase[i] == 1) {{
                    auto& cl = r.cache[ADDR_X];
                    cl.st = r.reqRdExcl ? (r.reqRdDirty ? CState::UD : CState::UC)
                                        : (r.reqRdDirty ? CState::SD : CState::SC);
                    cl.val = r.reqRdVal;
                    phase[i] = 0;
                }} else if (phase[i] == 3) {{
                    r.resValid = false;
                    phase[i] = 0;
                }}
            }}
            if (!any) break;
            bus.step();
        }}
        uint64_t final_x = bus.sync_read(0, ADDR_X);
        if (final_x != (uint64_t)succ_total) forb++;
        std::printf("LITMUS LR_SC trials=%d forbidden=%d interesting=%d must_zero=1\\n",
                    succ_total + sc_fail_total, forb, sc_fail_total);
        if (forb > 0) ok = false;
    }}

    // 18b. Directed L3 ReadOnce-on-Tracked-Dirty-RNF Regression (PassDirty absorption + L3 capacity eviction -> DRAM)
    if (bus.HAS_L3) {{
        bus.flush_and_reset_lines(0, 0, 0);
        bus.dma_noise_en = false;
        const uint64_t VAL1 = 0x1122334455667788ULL;
        const uint64_t VAL2 = 0xCAFEBABE12345678ULL;
        // RN-F0 gets ADDR_X, modifies to VAL1, and writes back dirty into L3
        bus.start_rnf_req(0, 1, ADDR_X);
        bus.wait_rnf(0, "L3RegRnf0RU");
        bus.rnfs[0].cache[ADDR_X] = {{CState::I, 0}};
        bus.start_rnf_req(0, 3, ADDR_X, VAL1);
        bus.wait_rnf(0, "L3RegRnf0WB");
        // RN-F1 ReadUnique hits dirty L3 -> CompUD_PD (HN-F tracks RN-F1 dirty) -> updates to VAL2
        bus.start_rnf_req(1, 1, ADDR_X);
        bus.wait_rnf(1, "L3RegRnf1RU");
        if (bus.rnfs[1].reqRdVal != VAL1) {{
            std::fprintf(stderr, "FAIL L3Reg: RN-F1 ReadUnique got 0x%llx exp 0x%llx\\n",
                         (unsigned long long)bus.rnfs[1].reqRdVal, (unsigned long long)VAL1);
            return 1;
        }}
        bus.rnfs[1].cache[ADDR_X] = {{CState::UD, VAL2}};
        // RN-I coherent ReadOnce snoops tracked-dirty RN-F1 -> PassDirty to HN-F -> absorbed into dirty L3
        bus.dma_busy = true; bus.dma_wr = false; bus.dma_addr = ADDR_X; bus.dma_cache = 0xF;
        bus.dma_ar_sent = false; bus.dma_r_beats = 0;
        int dlim = 2000;
        while (bus.dma_busy && dlim-- > 0) bus.step();
        bus.dma_cache = 0x3;
        if (dlim <= 0 || bus.dma_rd_val != VAL2) {{
            std::fprintf(stderr, "FAIL L3Reg: RN-I ReadOnce got 0x%llx exp 0x%llx (dlim=%d)\\n",
                         (unsigned long long)bus.dma_rd_val, (unsigned long long)VAL2, dlim);
            return 1;
        }}
        // RN-F1 (clean SC after PassDirty snoop) performs silent clean eviction without WB/CMO
        bus.rnfs[1].cache[ADDR_X] = {{CState::I, 0}};
        // RN-F0 fills 5 other lines in the same 512B 4-way L3 set (4 KiB stride) to force L3 dirty victim writeback
        for (int k = 1; k <= 5; ++k) {{
            uint64_t ev_a = ADDR_X + uint64_t(k) * 0x1000ULL;
            bus.dram[ev_a] = 0x9000ULL + uint64_t(k);
            bus.start_rnf_req(0, 0, ev_a);
            bus.wait_rnf(0, "L3RegFillVictim");
            bus.rnfs[0].cache[ev_a] = {{CState::I, 0}};
        }}
        int qlim = 2000;
        while ((!bus.dut->hnf0_idle || !bus.dut->snf0_idle || bus.aw_hold || bus.b_pend) && qlim-- > 0) bus.step();
        if (bus.dram[ADDR_X] != VAL2) {{
            std::fprintf(stderr, "FAIL L3Reg: DRAM(ADDR_X)=0x%llx != VAL2=0x%llx after ReadOnce+L3 eviction!\\n",
                         (unsigned long long)bus.dram[ADDR_X], (unsigned long long)VAL2);
            return 1;
        }}
        for (int k = 1; k <= 5; ++k) {{
            bus.start_rnf_req(0, 7, ADDR_X + uint64_t(k) * 0x1000ULL, 0);
            bus.wait_rnf(0, "L3RegCleanEv");
        }}
        std::printf("PASS L3_READONCE_DIRTY_ABSORB dram=0x%llx\\n", (unsigned long long)bus.dram[ADDR_X]);
    }}

    // 19. High-Density Same-Cycle Multi-Node Cacheline Torture (50,000+ txns + SYSCOREQ + RN-I DMA!)
    if (torture_txns > 0) {{
        bus.flush_and_reset_lines(0, 0, 0);
        bus.dma_noise_en = true;
        std::array<uint64_t, 4> addrs = {{ADDR_X, ADDR_Y, ADDR_Z, ADDR_A}};
        std::map<uint64_t, uint64_t> arch;
        for (uint64_t a : addrs) arch[a] = 0;
        // Track valid values written during an in-flight read [issue, complete] for strict linearizability
        std::array<std::set<uint64_t>, N_RNF> rd_allowed;
        std::array<uint8_t, N_RNF> t_kind = {{0, 0, 0, 0}}; // 0=idle, 1=RD, 2=RU_WR, 3=MU_WR, 4=WB, 5=EVICT
        std::array<uint64_t, N_RNF> t_addr = {{0, 0, 0, 0}};
        std::array<uint64_t, N_RNF> t_wval = {{0, 0, 0, 0}};
        uint64_t next_val = 1;
        int txns = 0;
        int sysco_partial_cnt = 0, sysco_full_cnt = 0;

        auto commit_arch = [&](uint64_t a, uint64_t v) {{
            arch[a] = v;
            for (int k = 0; k < N_RNF; ++k) {{
                if (t_kind[k] == 1 && t_addr[k] == a) rd_allowed[k].insert(v);
            }}
        }};

        // Periodic partial & all-RN-F SYSCOREQ disconnect torture state
        int sysco_mode = 0; // 0=normal, 1=partial(rnf0), 2=all-rnf-disconn+dma
        int sysco_hold = 0;
        int next_sysco_txn = 10000;
        int sysco_phase_idx = 0;

        while (txns < torture_txns) {{
            // Handle SYSCOREQ partial & full disconnect phases periodically (threshold-based so multi-completion cycles never skip!)
            if (sysco_mode == 0 && txns >= next_sysco_txn) {{
                sysco_phase_idx++;
                next_sysco_txn += 10000;
                sysco_mode = (sysco_phase_idx & 1) ? 1 : 2;
                sysco_hold = 1;
            }}
            if (sysco_mode == 1) {{
                // Partial disconnect: flush dirty on rnf0, leave clean line (tests silent clean drop!), disconnect rnf0 while rnf1..3 hammer the SAME line!
                auto& r0 = bus.rnfs[0];
                if (t_kind[0] == 0 && !r0.reqBusy && r0.syscoReq) {{
                    bool flushed_any = false;
                    for (uint64_t a : addrs) {{
                        if (r0.cache[a].st == CState::UD || r0.cache[a].st == CState::SD) {{
                            uint64_t wbv = r0.cache[a].val;
                            r0.cache[a].st = CState::I; r0.cache[a].val = 0;
                            bus.start_rnf_req(0, 3, a, wbv);
                            t_kind[0] = 4; t_addr[0] = a;
                            flushed_any = true; break;
                        }}
                    }}
                    if (!flushed_any) {{
                        // Ensure rnf0 has a clean directory sharer bit on ADDR_X, silently drop it (models L2 clean flush),
                        // disconnect rnf0, and let rnf1..3 hammer ADDR_X so ICN clean-miss proxy is stressed!
                        if (r0.cache[ADDR_X].st == CState::I) {{
                            bus.start_rnf_req(0, 0, ADDR_X);
                            t_kind[0] = 1; t_addr[0] = ADDR_X;
                            rd_allowed[0].clear(); rd_allowed[0].insert(arch[ADDR_X]);
                        }} else {{
                            for (uint64_t a : addrs) {{ r0.cache[a].st = CState::I; r0.cache[a].val = 0; }}
                            r0.syscoReq = false;
                            sysco_hold = 120;
                            sysco_partial_cnt++;
                            bus.sysco_toggles++;
                        }}
                    }}
                }} else if (!r0.syscoReq) {{
                    if (bus.rnf_sysco_ack(0) == false && sysco_hold > 0) sysco_hold--;
                    if (bus.rnf_sysco_ack(0) == false && sysco_hold == 0) {{
                        r0.syscoReq = true;
                        sysco_mode = 0;
                        bus.sysco_toggles++;
                    }}
                }}
            }} else if (sysco_mode == 2) {{
                // Full disconnect: flush all 4 RN-Fs, drop all 4 syscoReq, verify RN-I DMA still completes!
                bool all_clean = true;
                for (int i = 0; i < N_RNF; ++i) {{
                    auto& r = bus.rnfs[i];
                    if (t_kind[i] != 0 || r.reqBusy) {{ all_clean = false; continue; }}
                    for (uint64_t a : addrs) {{
                        if (r.cache[a].st == CState::UD || r.cache[a].st == CState::SD) {{
                            uint64_t wbv = r.cache[a].val;
                            r.cache[a].st = CState::I; r.cache[a].val = 0;
                            bus.start_rnf_req(i, 3, a, wbv);
                            t_kind[i] = 4; t_addr[i] = a;
                            all_clean = false; break;
                        }}
                    }}
                }}
                if (all_clean && bus.rnfs[0].syscoReq) {{
                    for (int i = 0; i < N_RNF; ++i) {{
                        for (uint64_t a : addrs) {{ bus.rnfs[i].cache[a].st = CState::I; bus.rnfs[i].cache[a].val = 0; }}
                        bus.rnfs[i].syscoReq = false;
                    }}
                    sysco_hold = 60;
                    sysco_full_cnt++;
                    bus.sysco_toggles++;
                }} else if (!bus.rnfs[0].syscoReq) {{
                    bool all_ack0 = !bus.rnf_sysco_ack(0) && !bus.rnf_sysco_ack(1) && !bus.rnf_sysco_ack(2) && !bus.rnf_sysco_ack(3);
                    if (all_ack0) {{
                        uint64_t d0 = bus.dma_txns;
                        int dlim = 3000;
                        while (bus.dma_txns < d0 + 4 && dlim-- > 0) bus.step();
                        if (dlim <= 0) {{
                            std::fprintf(stderr, "FAIL: RN-I DMA deadlocked while all 4 RN-Fs disconnected!\\n");
                            return 1;
                        }}
                        for (int i = 0; i < N_RNF; ++i) bus.rnfs[i].syscoReq = true;
                        int rlim = 3000;
                        while ((!bus.rnf_sysco_ack(0) || !bus.rnf_sysco_ack(1) || !bus.rnf_sysco_ack(2) || !bus.rnf_sysco_ack(3)) && rlim-- > 0) bus.step();
                        if (rlim <= 0) {{ std::fprintf(stderr, "FAIL: Timeout reconnecting 4 RN-Fs!\\n"); return 1; }}
                        sysco_mode = 0; sysco_hold = 0;
                        bus.sysco_toggles++;
                    }}
                }}
            }}

            for (int i = 0; i < N_RNF; ++i) {{
                auto& r = bus.rnfs[i];
                if (t_kind[i] != 0 && !r.reqBusy) {{
                    uint64_t a = t_addr[i];
                    auto& cl = r.cache[a];
                    if (t_kind[i] == 1) {{
                        if (rd_allowed[i].find(r.reqRdVal) == rd_allowed[i].end()) {{
                            std::fprintf(stderr, "FAIL: Torture rnf%d READ(0x%llx) got %llu not in allowed set (arch=%llu, txn=%d)!\\n",
                                         i, (unsigned long long)a, (unsigned long long)r.reqRdVal, (unsigned long long)arch[a], txns);
                            return 1;
                        }}
                        cl.st = r.reqRdExcl ? (r.reqRdDirty ? CState::UD : CState::UC)
                                            : (r.reqRdDirty ? CState::SD : CState::SC);
                        cl.val = r.reqRdVal;
                    }} else if (t_kind[i] == 2 || t_kind[i] == 3) {{
                        cl.st = CState::UD;
                        cl.val = t_wval[i];
                        commit_arch(a, t_wval[i]);
                    }}
                    t_kind[i] = 0;
                    txns++;
                }}
                if (t_kind[i] == 0 && !r.reqBusy && r.syscoReq && bus.rnf_sysco_ack(i)) {{
                    if (sysco_mode == 1 && i == 0) continue;
                    if (sysco_mode == 2) continue;
                    uint64_t a = addrs[rng32() & 3u];
                    auto& cl = r.cache[a];
                    uint32_t act = rng32() % 10;
                    if (act < 4) {{
                        // Read
                        if (cl.st != CState::I) {{
                            if (cl.val != arch[a]) {{
                                std::fprintf(stderr, "FAIL: Torture rnf%d cache hit stale (0x%llx): got %llu != arch %llu!\\n",
                                             i, (unsigned long long)a, (unsigned long long)cl.val, (unsigned long long)arch[a]);
                                return 1;
                            }}
                            txns++;
                        }} else {{
                            rd_allowed[i].clear(); rd_allowed[i].insert(arch[a]);
                            bus.start_rnf_req(i, 0, a);
                            t_kind[i] = 1; t_addr[i] = a;
                        }}
                    }} else if (act < 8) {{
                        // Write
                        uint64_t nv = next_val++;
                        if (cl.st == CState::UC || cl.st == CState::UD) {{
                            cl.st = CState::UD; cl.val = nv;
                            commit_arch(a, nv);
                            txns++;
                        }} else if (cl.st == CState::SC || cl.st == CState::SD) {{
                            bus.start_rnf_req(i, 2, a);
                            t_kind[i] = 3; t_addr[i] = a; t_wval[i] = nv;
                        }} else {{
                            bus.start_rnf_req(i, 1, a);
                            t_kind[i] = 2; t_addr[i] = a; t_wval[i] = nv;
                        }}
                    }} else {{
                        // Evict or WriteBackFull
                        if (cl.st == CState::UD || cl.st == CState::SD) {{
                            uint64_t wbv = cl.val; cl.st = CState::I; cl.val = 0;
                            bus.start_rnf_req(i, 3, a, wbv);
                            t_kind[i] = 4; t_addr[i] = a;
                        }} else if (cl.st == CState::SC || cl.st == CState::UC) {{
                            cl.st = CState::I; cl.val = 0;
                            bus.start_rnf_req(i, 7, a, 0);
                            t_kind[i] = 5; t_addr[i] = a;
                        }}
                    }}
                }}
            }}
            bus.step();
        }}

        // Final drain: first reconnect all 4 RN-Fs and complete all in-flight torture txns in exact hardware order
        for (int i = 0; i < N_RNF; ++i) {{
            if (!bus.rnfs[i].syscoReq) {{
                bus.rnfs[i].syscoReq = true;
                int slim = 3000;
                while (!bus.rnf_sysco_ack(i) && slim-- > 0) bus.step();
            }}
        }}
        int flim = 10000;
        while (flim-- > 0) {{
            bool any_pend = false;
            for (int i = 0; i < N_RNF; ++i) {{
                auto& r = bus.rnfs[i];
                if (t_kind[i] != 0 && !r.reqBusy) {{
                    uint64_t a = t_addr[i];
                    auto& cl = r.cache[a];
                    if (t_kind[i] == 1) {{
                        if (rd_allowed[i].find(r.reqRdVal) == rd_allowed[i].end()) {{
                            std::fprintf(stderr, "FAIL: Torture drain rnf%d READ(0x%llx) got %llu not in allowed set (arch=%llu)!\\n",
                                         i, (unsigned long long)a, (unsigned long long)r.reqRdVal, (unsigned long long)arch[a]);
                            return 1;
                        }}
                        cl.st = r.reqRdExcl ? (r.reqRdDirty ? CState::UD : CState::UC)
                                            : (r.reqRdDirty ? CState::SD : CState::SC);
                        cl.val = r.reqRdVal;
                    }} else if (t_kind[i] == 2 || t_kind[i] == 3) {{
                        cl.st = CState::UD; cl.val = t_wval[i];
                        commit_arch(a, t_wval[i]);
                    }}
                    t_kind[i] = 0;
                }}
                if (t_kind[i] != 0 || r.reqBusy) any_pend = true;
            }}
            if (!any_pend) break;
            bus.step();
        }}
        for (int i = 0; i < N_RNF; ++i) {{
            for (uint64_t a : addrs) {{
                auto& cl = bus.rnfs[i].cache[a];
                if (cl.st == CState::UD || cl.st == CState::SD) {{
                    uint64_t wbv = cl.val; cl.st = CState::I; cl.val = 0;
                    bus.start_rnf_req(i, 3, a, wbv);
                    bus.wait_rnf(i, "TortureFinalWB");
                }}
            }}
        }}
        if (bus.HAS_L3) {{
            for (uint64_t a : addrs) {{
                bus.start_rnf_req(0, 7, a, 0);
                bus.wait_rnf(0, "TortureFinalL3Cmo");
            }}
        }}
        bus.dma_noise_en = false;
        int dlim = 4000;
        while ((bus.dma_busy || bus.aw_hold || bus.b_pend || !bus.axi_rds.empty() ||
                !bus.dut->rnf0_idle || !bus.dut->rnf1_idle || !bus.dut->rnf2_idle || !bus.dut->rnf3_idle ||
                !bus.dut->rni0_idle || !bus.dut->icn_idle || !bus.dut->hnf0_idle || !bus.dut->snf0_idle) && dlim-- > 0) {{
            bus.step();
        }}
        for (int k = 0; k < 20; ++k) bus.step();
        for (uint64_t a : addrs) {{
            if (bus.dram[a] != arch[a]) {{
                std::fprintf(stderr, "FAIL: Torture final DRAM(0x%llx)=%llu != arch=%llu!\\n",
                             (unsigned long long)a, (unsigned long long)bus.dram[a], (unsigned long long)arch[a]);
                return 1;
            }}
        }}
        if (bus.HAS_L3 && bus.l3_hits == 0) {{
            std::fprintf(stderr, "FAIL: Torture with L3 enabled recorded 0 L3 hits!\\n");
            return 1;
        }}
        std::printf("TORTURE txns=%d dma_txns=%llu sysco_partial=%d sysco_full=%d snoops=%llu l3_hits=%llu cycles=%llu\\n",
                    txns, (unsigned long long)bus.dma_txns, sysco_partial_cnt, sysco_full_cnt,
                    (unsigned long long)bus.snoops, (unsigned long long)bus.l3_hits, (unsigned long long)bus.cycles);
    }}

    delete bus.dut;
    return ok ? 0 : 1;
}}
"""


def _parse_litmus_output(out: str) -> dict:
    litmus: dict[str, dict] = {}
    torture: dict[str, int] = {}
    for raw in out.splitlines():
        toks = raw.strip().split()
        if not toks:
            continue
        if toks[0] == "LITMUS" and len(toks) >= 5:
            name = toks[1]
            rec: dict[str, int] = {}
            for kv in toks[2:]:
                if "=" in kv:
                    k, v = kv.split("=", 1)
                    rec[k] = int(v)
            litmus[name] = rec
        elif toks[0] == "TORTURE":
            for kv in toks[1:]:
                if "=" in kv:
                    k, v = kv.split("=", 1)
                    torture[k] = int(v)
    return {"litmus": litmus, "torture": torture}


def run_chi_litmus(
    work_dir: Path,
    topology: str,
    trials: int,
    torture_txns: int,
    seed: int,
    *,
    l3_cache_bytes: int = 0,
    dir_ways: int = 1,
    enable_ecc: bool = False,
    run_negative_control: bool = True,
) -> dict:
    l3_tag = f"_l3_{l3_cache_bytes}" if l3_cache_bytes > 0 else ""
    tag = f"chi_{topology.lower()}_4rnf{l3_tag}"
    fdir = work_dir / tag
    l3_desc = f", L3={l3_cache_bytes}B/{dir_ways}w" + ("+ECC" if enable_ecc else "") if l3_cache_bytes > 0 else ""
    print(f"[Litmus] Elaborating & compiling detached CHI-E {topology} (4 RN-F + 1 RN-I{l3_desc}, Formal/Safety --assert)...", flush=True)
    dir_entries = (l3_cache_bytes // 64) if l3_cache_bytes > 0 else 8
    manifest = elaborate_detached_chi_fabric(
        fdir / "rtl",
        topology=topology,
        num_rnf=4,
        dir_entries=dir_entries,
        dir_ways=dir_ways,
        l3_cache_bytes=l3_cache_bytes,
        enable_ecc=enable_ecc,
        poc_entries=4,
        lcredit_depth=4,
        enable_sysco=True,
        formal_layers=True,
    )
    cpp_path = fdir / f"{tag}_litmus_main.cpp"
    cpp_path.write_text(_chi_litmus_cpp(manifest["top"], has_l3=(l3_cache_bytes > 0)), encoding="utf-8")
    exe = compile_verilator_with_sva(manifest, cpp_path, fdir / "build", enable_assert=True)
    t0 = time.monotonic()
    res = subprocess.run([str(exe), str(trials), str(torture_txns), str(seed)], capture_output=True, text=True)
    elapsed = round(time.monotonic() - t0, 3)
    if res.returncode != 0:
        raise RuntimeError(
            f"CHI-E {topology} litmus/torture FAILED (rc={res.returncode}):\n"
            f"STDOUT:\n{res.stdout}\nSTDERR:\n{res.stderr}"
        )
    parsed = _parse_litmus_output(res.stdout)
    for spec in RVWMO_CATALOG:
        n = spec["name"]
        if n not in parsed["litmus"]:
            raise RuntimeError(f"CHI-E {topology} missing litmus result for {n}")
        if spec["must_be_zero"] and parsed["litmus"][n]["forbidden"] != 0:
            raise RuntimeError(f"CHI-E {topology} RVWMO VIOLATION on {n}: {parsed['litmus'][n]}")

    neg_ctrl: dict | None = None
    if run_negative_control:
        neg_t0 = time.monotonic()
        neg_res = subprocess.run([str(exe), "30", "0", str(seed), "negctrl"], capture_output=True, text=True)
        neg_parsed = _parse_litmus_output(neg_res.stdout)
        violated = [
            spec["name"]
            for spec in RVWMO_CATALOG
            if spec["must_be_zero"] and neg_parsed["litmus"].get(spec["name"], {}).get("forbidden", 0) > 0
        ]
        if neg_res.returncode == 0 or not violated:
            raise RuntimeError(
                f"CHI-E {topology} negative control was NOT caught! rc={neg_res.returncode} violated={violated}"
            )
        neg_ctrl = {
            "caught": True,
            "violated_tests": violated,
            "elapsed_s": round(time.monotonic() - neg_t0, 3),
        }
        print(
            f"  NEGCTRL CAUGHT CHI-E {topology} ({neg_ctrl['elapsed_s']:.2f}s): "
            f"{len(violated)} forbidden RVWMO violations detected ({', '.join(violated[:5])})",
            flush=True,
        )

    print(
        f"  PASS CHI-E {topology} ({elapsed:.2f}s): {len(parsed['litmus'])} RVWMO litmus tests (0 forbidden), "
        f"torture={parsed['torture']}",
        flush=True,
    )
    out = {"fabric": f"CHI-E {topology}", "elapsed_s": elapsed, **parsed}
    if neg_ctrl is not None:
        out["negative_control"] = neg_ctrl
    return out


def main() -> int:
    ap = argparse.ArgumentParser(description="Detached-CPU single-cycle RVWMO litmus suite & coherence torture")
    ap.add_argument("--output", type=Path, default=None, help="Output/work directory (default: temporary dir)")
    ap.add_argument("--only", choices=["all", "chi_xbar", "chi_ring", "chi_xbar_l3"], default="all")
    ap.add_argument("--trials", type=int, default=150, help="Randomized trials per RVWMO litmus test")
    ap.add_argument("--torture", type=int, default=52000, help="Single-cycle torture transactions per fabric")
    ap.add_argument("--seed", type=int, default=20261216)
    ap.add_argument("--skip-negative-control", action="store_true")
    args = ap.parse_args()

    cleanup = False
    if args.output is None:
        work_dir = Path(tempfile.mkdtemp(prefix="ditdah_a3_litmus_"))
        cleanup = True
    else:
        work_dir = args.output.resolve()
        work_dir.mkdir(parents=True, exist_ok=True)

    summary: dict = {"catalog": RVWMO_CATALOG, "results": {}}
    try:
        if args.only in ("all", "chi_xbar"):
            summary["results"]["chi_xbar"] = run_chi_litmus(
                work_dir,
                "Crossbar",
                args.trials,
                args.torture,
                args.seed,
                run_negative_control=not args.skip_negative_control,
            )
        if args.only in ("all", "chi_ring"):
            summary["results"]["chi_ring"] = run_chi_litmus(
                work_dir,
                "Ring",
                args.trials,
                args.torture,
                args.seed + 1,
                run_negative_control=not args.skip_negative_control,
            )
        if args.only in ("all", "chi_xbar_l3"):
            summary["results"]["chi_xbar_l3"] = run_chi_litmus(
                work_dir,
                "Crossbar",
                args.trials,
                args.torture,
                args.seed + 2,
                l3_cache_bytes=512,
                dir_ways=4,
                enable_ecc=True,
                run_negative_control=not args.skip_negative_control,
            )
        summary_path = work_dir / "litmus_summary.json"
        summary_path.write_text(json.dumps(summary, indent=2) + "\n", encoding="utf-8")
        print(f"[DONE] All detached-bus RVWMO litmus & torture suites PASSED -> {summary_path}", flush=True)
        return 0
    finally:
        if cleanup and work_dir.exists():
            shutil.rmtree(work_dir, ignore_errors=True)


if __name__ == "__main__":
    raise SystemExit(main())
