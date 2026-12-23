# DitDah-A3

DitDah-A3 is a configurable 64-bit RISC-V application processor with up to sixteen coherent harts.
It uses a 4-wide out-of-order superscalar pipeline implementing `RVA23S64` with the Hypervisor (`H`) extension and dual-pipe `RVV 1.0`.

## Architecture

![DitDah-A3 4-wide out-of-order RV64 core and AMBA 5 CHI-E cluster architecture](doc/ditdah_a3_microarchitecture.drawio.svg)

## Features

| Component | Current implementation |
| --- | --- |
| ISA | RV64I/Zicsr/Zifencei with optional M/A/C/F/D, Zba/Zbb/Zbs, Zicond, Zcb, Zfa, Zfhmin, and RVV 1.0 (V, Zvfh/Zvfhmin, Zvfbfmin, Zvbb, Zvkt) |
| Execution | 4-wide out-of-order superscalar core (BTB/TAGE/RAS/FTQ, 32 branch checkpoints, 128-entry 4-bank ROB, distributed IQs, 160-Int/128-FP/64-Vec PRFs); optional dual-pipe RVV 1.0 (VLEN 128–512) |
| Privilege | M, S, U, H (HS/VS/VU), Smrnmi, Sstc, Sscofpmf; Bare, Sv39/Sv48, Svade, Sv39x4/Sv48x4 with 48-entry L1 I/D TLBs and 512-entry 2-cycle L2 STLB |
| Protection | 0, 16, or 32 PMP entries per hart; optional L1D/L2/L3 Hamming(72,64) SECDED ECC, RERI 1.0 error bank, and per-hart reset isolation |
| Memory | 32 KiB 4-way L1I, 64-LQ/32-SQ speculative LSQ with STLF, 32 KiB 4-way writeback L1D (4×128b 1RW banks, 8 MSHRs, stride prefetcher), optional 8-way inclusive private L2, optional 4-way shared inclusive writeback L3 (512 KiB–8 MiB), and 1–16 core AMBA 5 CHI Issue E Crossbar/Ring (L-Credit, DCT, DMT) |
| Interfaces | 128-bit AXI4 or AXI5-L1 downstream bridge, optional external CHI-E port, coherent RN-I DMA, integrated CLINT and optional PLIC 1.0, RISC-V Debug 0.13.2 JTAG DTM/DM/SBA, Sdtrig, Q-Channel power, DFT hooks |

See the [core top](ditdah_a3/src/DitDahA3.scala), [cluster](ditdah_a3/src/DitDahA3Cluster.scala), and [parameters](ditdah_a3/src/DitDahA3Parameter.scala).

## Build

Use Nix with flakes enabled from the repository root:

```bash
nix develop
make config
make check
configure-ditdah-a3 --rtl --config result/ditdah_a3_config.json --output result/checked.json
build-ditdah-a3 --config result/checked.json --no-trace --no-formal-layers --output result/rtl
```

`result/rtl` contains SystemVerilog, `filelist.f`, and `ditdah_a3_config.json`.
Pass `--no-trace --no-formal-layers` to strip separated `DV` and `Formal` bind layers from production RTL.
Replace behavioral `StorageArray` modules via [replace_memories_fpga.py](scripts/replace_memories_fpga.py) before FPGA synthesis, or with foundry SRAM wrappers for ASIC flows.
Pre-packaged SystemVerilog release profiles and publication workflow are documented in [Release RTL](doc/release.md).

## Configuration and integration

Edit the generated configuration's `parameters` object and pass it via `--config`.
See [Configuration](doc/configuration.md) for supported parameter values, memory region contracts, and integration hooks.

## Verification

```bash
make verify-sim      # scalar out-of-order RTL suites
make verify-signoff  # full hardware verification campaign
```

The campaign covers simulation, Spike/Sail differential checks, unbounded formal-layer proofs, TLA+/RVWMO coherence, multi-hart SMP, JTAG debug, PLIC/ECC/RERI, and production lint.
See [Verification](doc/verification.md) for external tool prerequisites (`verify-arch`, `verify-jtag`, `verify-zephyr`), individual gates, and acceptance boundaries.
Official RVA23 certification and physical signoff are tracked separately from RTL verification.

## License

Project code uses [MIT](LICENSE); the vendored IEEE-754 floating-point library under `rtl/ieee754/` retains BSD-3-Clause notices. See [REUSE.toml](REUSE.toml).

## Credits

- [Zaozi](https://github.com/xinpian-tech/zaozi): hardware description framework and pinned development tools.
- [CIRCT](https://circt.llvm.org/) and [YosysHQ](https://yosyshq.net/) / [yosys-slang](https://github.com/povik/yosys-slang): compiler and formal verification tools.
- [Berkeley HardFloat](https://github.com/ucb-bar/berkeley-hardfloat): IEEE-754 floating-point arithmetic.
- [Spike](https://github.com/riscv-software-src/riscv-isa-sim), [Sail](https://github.com/riscv/sail-riscv), [RISC-V Architectural Tests](https://github.com/riscv-non-isa/riscv-arch-test), [Verilator](https://www.veripool.org/verilator/), and [TLA+ / TLC](https://lamport.azurewebsites.net/tla/tla.html): differential, simulation, and protocol verification.
- [OpenSBI](https://github.com/riscv-software-src/opensbi) and [Zephyr](https://github.com/zephyrproject-rtos/zephyr): firmware and RTOS bring-up targets.
