# DitDah-A3

DitDah-A3 is a configurable 4-wide out-of-order superscalar RV64 application processor implementing `RVA23S64` with the Hypervisor (`H`) extension, dual-pipe `RVV 1.0`, `Sv48`/`Sv48x4` virtual memory, and 1 to 16 coherent harts over AMBA 5 CHI Issue E.

## Architecture

- **Frontend and decode**: Decoupled BTB/TAGE/RAS branch predictor, FTQ, and 4-wide mixed RV64C/RV64I fetch/decode with 16-byte straddle handling.
- **Out-of-order core**: 4-wide register rename with speculative and architectural map tables, multi-branch checkpoints, age-ordered issue queues, 10R4W physical register file, and 32- to 128-entry ROB.
- **Scalar, FP, and RVV 1.0 execution**: Out-of-order ALU, BRU, MulDiv, BitManip, and dual-AGU pipes, IEEE-754 `F`/`D`/`Zfhmin`/`Zfa` scalar FPU, and dual-pipe `RVV 1.0` (`VLEN` 128–512, `Zvfh`, `Zvfhmin`, `Zvfbfmin`, `Zvbb`, `Zvkt`).
- **Memory and privilege**: Speculative LSQ with store-to-load forwarding, non-blocking 4-way writeback L1D with MSHRs, `Sv48`/`Sv48x4` PTW with L1/L2 TLBs, `Svinval`/`Svpbmt`/`Svnapot`/`Ssnpm`, and 16-entry PMP.
- **Coherent cluster and SoC integration**: 1–16 core AMBA 5 CHI Issue E Crossbar/Ring with 8-way private L2 caches, DCT/DMT, AXI5-L1 downstream bridge, coherent RN-I DMA, integrated CLINT, RISC-V Debug 0.13.2 with `Sdtrig`, Q-Channel power control, DFT hooks, and `Smrnmi`.
- **Verification layers**: Separate `DV` retirement probe layer and `Formal` (`Assume`, `Safety`, `Liveness`, `Cover`) layers stripped from production RTL under `--no-trace --no-formal-layers`.

## Release Packages

Scenario-based deterministic `.tar.gz` archives are generated from `configs/release/*.json` with `SHA256SUMS` and GPG `.asc` signatures.

| Preset | Top | Harts | Configuration |
| --- | --- | ---: | --- |
| `rva23-1c-axi4-v128` | `DitDahA3` | 1 | `RVA23S64` + `Sv48` + `H` + `RVV 1.0` (`VLEN=128`, 2 FMA pipes), 32 KiB L1D, 128-bit AXI4 |
| `rva23-4c-chi-v128` | `DitDahA3Cluster` | 4 | `RVA23S64` + `Sv48` + `H` + `RVV 1.0` (`VLEN=128`), 128 KiB L2, CHI-E Crossbar (DCT/DMT), AXI5, coherent DMA |
| `rva23-8c-chi-v256` | `DitDahA3Cluster` | 8 | `RVA23S64` + `Sv48` + `H` + `RVV 1.0` (`VLEN=256`), 256 KiB L2, CHI-E Ring (DCT/DMT), AXI5, coherent DMA |
| `minimal-1c-rv64gc` | `DitDahA3` | 1 | Compact RV64GC + `Sv48` (no vector or hypervisor), 4 KiB L1D, 128-bit AXI4 |

Each archive contains `rtl/` (for ASIC flows where `StorageArray` modules must be replaced with foundry SRAM compiler wrappers), `rtl_fpga/` (FPGA-safe `READ_FIRST` wrappers tracked in `fpga_memory_manifest.json`), `manifest.json`, and license files.

## Quick Start

```bash
nix develop
make config
make check
make rtl
make verify-signoff
```

Package all scenario release archives locally:

```bash
python3 scripts/package_release.py --preset all --version v0.1.0 --output result/release
```

## License

MIT. See [LICENSE](LICENSE). The vendored IEEE-754 floating-point library under `rtl/ieee754/` is licensed under BSD-3-Clause; see [REUSE.toml](REUSE.toml).

## Credits

DitDah-A3 uses [Zaozi](https://github.com/xinpian-tech/zaozi), [CIRCT](https://circt.llvm.org/), [Berkeley HardFloat](https://github.com/ucb-bar/berkeley-hardfloat), [Spike](https://github.com/riscv-software-src/riscv-isa-sim), [Verilator](https://www.veripool.org/verilator/), [YosysHQ / SBY](https://yosyshq.net/), [yosys-slang](https://github.com/povik/yosys-slang), [TLA+ / TLC](https://lamport.azurewebsites.net/tla/tla.html), and [OpenSBI](https://github.com/riscv-software-src/opensbi).
