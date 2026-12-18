# DitDah-A3

DitDah-A3 is a configurable 4-wide out-of-order superscalar RV64 application processor targeting 1 to 16 coherent harts over AMBA 5 CHI Issue E.

## Architecture

- **Frontend and decode**: 4-wide fetch and decode with alignment masking (expanding to decoupled branch prediction and RVC support).
- **Out-of-order engine**: 4-wide register rename with speculative and architectural map tables, branch checkpoints, free-list conservation, distributed age-ordered issue queues, balanced multi-port physical register file, and configurable 32- to 128-entry reorder buffer.
- **Execution and memory**: 4-wide integer execution (`ALU0`, `ALU1`, `BRU`) plus non-speculative head-of-ROB load/store over AXI4 in the initial executable baseline, scaling to out-of-order LSQ, non-blocking caches, `Sv48`/`Sv48x4` virtual memory, `RVA23S64` vector pipes, and 1–16 core CHI-E coherence.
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
