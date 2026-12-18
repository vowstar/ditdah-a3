# DitDah-A3

DitDah-A3 is a configurable 4-wide out-of-order superscalar RV64 application processor targeting 1 to 16 coherent harts over AMBA 5 CHI Issue E.

## Architecture

- **Frontend and decode**: Decoupled BTB/TAGE/RAS branch predictor, FTQ, and 4-wide mixed RV64C/RV64I fetch/decode with 16-byte straddle handling.
- **Out-of-order engine**: 4-wide register rename with speculative and architectural map tables, multi-branch checkpoints, free-list conservation, distributed age-ordered issue queues, 10R4W physical register file, and configurable 32- to 128-entry reorder buffer.
- **Execution and memory**: Out-of-order integer (`ALU0`, `ALU1`, `BRU`) and dual-AGU load/store pipelines, speculative load/store queue with store-to-load forwarding and memory-order violation replay, non-blocking 4-way writeback L1D cache with MSHRs, and RV64A atomics over AXI4, scaling to FP/RVV 1.0, `Sv48`/`Sv48x4` virtual memory, and 1–16 core CHI-E coherence.
- **Verification layers**: Separate `DV` retirement probe layer for online commit-order checking and dual-engine `Formal` (`Assume`, `Safety`, `Liveness`, `Cover`) layers stripped from production RTL under `--no-trace --no-formal-layers`.

## Quick Start

```bash
nix develop
make config
make check
make verify-signoff
```

## License

MIT. See [LICENSE](LICENSE).

## Credits

DitDah-A3 uses the [Zaozi](https://github.com/xinpian-tech/zaozi) hardware EDSL, [CIRCT](https://circt.llvm.org/), [Verilator](https://www.veripool.org/verilator/), [YosysHQ](https://yosyshq.net/), and [yosys-slang](https://github.com/povik/yosys-slang).
