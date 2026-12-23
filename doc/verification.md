# Verification

<!-- SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com> -->
<!-- SPDX-License-Identifier: MIT -->

Run all verification commands from the repository root inside `nix develop`, which provides RTL generation, Verilator, Spike, SymbiYosys (`sby`), `yosys-slang`, Z3/Bitwuzla, and REUSE linting.

## External Dependencies

| Gate | Additional Requirements |
| --- | --- |
| `verify-spike`, `verify-vector`, `verify-platform`, `verify-smp`, `verify-debug`, `verify-ras` | `riscv64-unknown-elf-gcc` / binutils (`RISCV_PREFIX`) |
| `verify-coherence` | `TLC_JAR` pointing to `tla2tools.jar` and a Java runtime |
| `verify-arch` (optional) | `ARCH_TEST_DIR`, `SAIL_BIN` (`sail_riscv_sim`), and `spike` |
| `verify-jtag` (optional) | `OPENOCD` (`openocd`) and `RISCV_GDB` (`riscv64-none-elf-gdb`) |
| `verify-zephyr` (optional) | `ZEPHYR_BASE`, `ZEPHYR_PYTHON`, `cmake`, and `ninja` |

Unavailable external tools are never counted as passing evidence.

## Makefile Targets

| Command | Scope | Output |
| --- | --- | --- |
| `make config` | Generate default configuration JSON | `result/ditdah_a3_config.json` |
| `make check` | Validate parameter, region, and serialization contracts | Exit status |
| `make verify-sim` | Out-of-order core simulation suites and negative controls | `result/verify-sim` |
| `make verify-spike` | Commit-trace differential checks against Spike (`--log-commits`) | `result/verify-spike` |
| `make verify-arch` | Upstream `riscv-arch-test` 3-way signature checks (`RTL == Sail == Spike`) + negative control | `result/verify-arch` |
| `make verify-vector` | RVA23S64 RVV 1.0 Spike tandem checks, LAPACK kernels, VLEN 256/512 lint | `result/verify-vector` |
| `make verify-platform` | Compiled Sv48 kernel boot, `Sstc` timer, and OpenSBI boot gate | `result/verify-platform` |
| `make verify-zephyr` | Zephyr RTOS boot and UART console check + negative control | `result/verify-zephyr` |
| `make verify-coherence` | Exhaustive TLA+ model check (159,177 states + buggy models), CHI-E Crossbar/Ring/L3+ECC trace replay, 18 RVWMO litmus tests, and 52k torture | `result/verify-coherence` |
| `make verify-smp` | 2-, 4-, 2+L3, and 5-core coherent SMP cluster tests (`coherence`, `atomics`, `ipi_sv48`, `coherent_dma`, `l3_eviction_hit`) and negative controls | `result/verify-smp` |
| `make verify-debug` | JTAG DTM, CDC DMI, DM/SBA, `Sdtrig`, `Smrnmi`, Q-Channel, DFT, and negative controls | `result/verify-debug` |
| `make verify-jtag` | External OpenOCD + GDB JTAG `remote_bitbang` halt/step/SBA checks + negative control | `result/verify-jtag` |
| `make verify-ras` | PLIC 1.0, L1D/L2/L3 SECDED Hamming(72,64) ECC, and RERI 1.0 unit + cluster tests | `result/verify-ras` |
| `make verify-formal` | 30-unit unbounded SymbiYosys `prove` + `cover` + fault-injection negative controls via `yosys-slang` | `result/verify-formal` |
| `make verify-production` | Production `--no-trace --no-formal-layers` build, FPGA `StorageArray` replacement, leak audit, and strict Verilator `-Wall` lint | `result/verify-production` |
| `make verify-signoff` | Runs all core targets above (plus `reuse lint`); external-tool gates run separately | `result/` |

## Separated Verification Layers

- Pass `--no-trace --no-formal-layers` to strip the `DV` retirement probe layer and `Formal` (`Assume`, `Safety`, `Liveness`, `Cover`) layers from production RTL.
- Every formal unit proof verifies both unbounded safety (`prove`), reachability (`cover`), and a deliberate assertion-breaking mutation (`neg_ctrl=CAUGHT`).
- Multi-core coherence is checked at three layers: abstract TLA+ protocol exhaustion, detached CHI-E Crossbar/Ring RTL replay and RVWMO litmus/torture, and full multi-hart RTL SMP runs.

## Coverage and Acceptance Boundaries

- Read each gate's JSON summary and raw logs alongside exit codes; a clean RTL build alone does not imply functional signoff.
- Current `make verify-signoff` plus optional `verify-arch`/`verify-jtag`/`verify-zephyr` gates establish RTL simulation, Spike/Sail differential checking, unbounded unit formal proofs, TLA+/RVWMO coherence, OpenOCD/GDB JTAG debug, bare-metal/OpenSBI/Zephyr boot, PLIC/ECC/RERI verification, and production lint cleanliness.
- These RTL gates do **not** establish official RISC-V Profile certification or post-route ASIC DRC/LVS/STA signoff.
