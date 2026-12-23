# Configuration

<!-- SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com> -->
<!-- SPDX-License-Identifier: MIT -->

DitDah-A3 uses [DitDahA3Parameter](../ditdah_a3/src/DitDahA3Parameter.scala) validated by `configure-ditdah-a3` before RTL generation.

```bash
configure-ditdah-a3 --output result/ditdah_a3_config.json
configure-ditdah-a3 --rtl --config result/ditdah_a3_config.json --output result/checked.json
build-ditdah-a3 --config result/checked.json --no-trace --no-formal-layers --output result/rtl
```

## Core and Pipeline Parameters

| Parameter | Default | Allowed Values | Notes |
| --- | ---: | --- | --- |
| `hartCount` | `1` | `1..16` | Multi-hart requires `DitDahA3Cluster` with `chiInterconnect=true` |
| `fetchWidth` / `decodeWidth` / `renameWidth` / `retireWidth` | `4` | `4` | Fixed 4-wide superscalar core |
| `robEntries` | `128` | `8` (formal), `16`, `32`, `64`, `128` | 4-bank retire queue |
| `intPrfEntries` | `160` | `16` (formal), `64`, `96`, `128`, `160` | Must exceed `archRegs` by at least 8 |
| `fpPrfEntries` | `128` | `16` (formal), `64`, `96`, `128` | Must exceed `archRegs` by at least 8 |
| `intIqEntries` / `fpIqEntries` | `24` / `12` | `4`, `8`, `12`, `16`, `24` | Per issue queue bank |
| `branchCheckpoints` | `32` | `1`, `2`, `4`, `8`, `16`, `32` | Out-of-order branch snapshots |
| `btbEntries` / `tageEntries` | `1024` / `1024` | Powers of 2 in `8..1024` | Decoupled predictor arrays |
| `rasEntries` / `ftqEntries` | `16` / `64` | `4, 8, 16` / `4..64` (pow2) | Return stack and fetch target queue |
| `lqEntries` / `sqEntries` | `64` / `32` | `4..64` / `4..32` (pow2) | Speculative LSQ with STLF |

## ISA and Vector Parameters

- Scalar defaults enable `M`, `A`, `F`, `D`, `C`, `Zba/Zbb/Zbs` (`enableBitManip`), `Zicond`, `Zcb`, `Zfa`, and `Zfhmin`.
- Privilege defaults enable `S` (`enableSupervisor`), `H` (`enableHypervisor`), and `16` PMP entries (`pmpEntries` in `{0, 4, 16, 32}`).
- Vector (`enableVector=true`) requires `enableF` and `enableD`:
  - `vectorVlen`: `128`, `256`, `512` (default `128`).
  - `vectorDlen`: `64`, `128`, `256`, `512`, `<= vectorVlen` (default `128`).
  - `vectorMemBits`: `64`, `128`, `256`, `512`, `<= vectorDlen` (default `128`).
  - `vectorFmaPipes`: `1` or `2` (default `2`); `vectorQueueEntries`: `1`, `4`, `8` (default `8`); `vectorPrfEntries`: `16` (formal), `40`, `64`, `96`, `128` (default `64`).
  - Vector sub-extensions: `enableZvfhmin`, `enableZvfh`, `enableZvfbfmin`, `enableZvfbfwma` (default `false`), `enableZvbb`, `enableZvkt`.

## Memory, MMU, and Coherence Parameters

| Parameter | Default | Allowed Values | Notes |
| --- | ---: | --- | --- |
| `physicalAddressBits` / `virtualAddressBits` | `48` / `48` | `32..56` / `0`, `39`, `48` | `Sv39`/`Sv48` and `Sv39x4`/`Sv48x4` |
| `l1ITlbEntries` / `l1DTlbEntries` | `48` / `48` | `0`, `4`, `16`, `32`, `48` | Per-hart L1 TLBs |
| `l2TlbEntries` | `512` | `0`, `8`, `16`, `64`, `128`, `256`, `512`, `1024` | 2-stage shared L2-STLB |
| `asidBits` / `vmidBits` | `16` / `14` | `0, 4, 9, 16` / `0, 4, 7, 14` | Hardware tag widths |
| `l1IBytes` / `l1DBytes` | `32768` / `32768` | `0, 4096, 16384, 32768, 65536` / `0, 4096, 32768, 65536` | 4-way L1I and 4-way WB L1D (`l1DMshrEntries` in `2, 4, 8`) |
| `l2CacheBytes` | `0` | `0`, `8192`, `65536`, `131072`, `262144`, `524288` | 8-way inclusive private L2 |
| `l3CacheBytes` | `0` | `0`, `8192`, `65536`, `524288`..`8388608` (pow2) | 4-way shared inclusive WB L3 in HN-F (requires `chiInterconnect=true`) |
| `chiInterconnect` / `chiTopology` | `false` / `Crossbar` | `Crossbar`, `Ring` | AMBA 5 CHI-E cluster fabric |
| `chiDataBits` / `chiLCreditDepth` | `256` / `4` | `128, 256, 512` / `2..15` | Requires `chiLCreditDepth >= 2*chiPipelineStages + 2` |
| `externalChiMode` | `None` | `None`, `Rnf`, `Peer`, `Snf`, `ExposeRnf`, `ExposeCoherentPeer`, `ExposeSnf` | Requires `chiInterconnect=true` |
| `externalAxi5` / `enableCoherentDma` | `false` / `false` | Boolean | Requires `chiInterconnect=true` |

## Debug, RAS, Tapeout, and Memory Regions

- Interrupt and RAS hooks: `enablePlic` (`plicSources` in `1..63`, `plicPriorityBits` in `1..8`, PLIC 1.0 mapped at `0x0C00_0000`), `enableEcc` (L1D/L2/L3 Hamming(72,64) SECDED ECC with RERI 1.0 error bank mapped at `0x0201_0000`, `reriRecords` in `1..16`).
- Debug and system hooks: `enableDebug`, `jtagIdcode` (32-bit, bit 0 set, default `0x10a30001`), `debugTriggers` (`0`, `2`, `4`, `8`), `enablePowerCtrl` (Q-Channel), `enableDftPins`, `enableExternalResetVector`, `enablePerHartReset`, `enableSmrnmi`, `rnmiVector`.
- `memoryRegions` defines non-overlapping, 8-byte aligned address windows (`base`, `size`, `readable`, `writable`, `executable`, `device`, `atomic`, `dataCacheable`). Device regions cannot be executable, atomic, or data-cacheable; atomic regions must be readable and writable.
- All `StorageArray` instances emitted in `result/rtl` are behavioral models for simulation and must be replaced with FPGA BRAM wrappers (`scripts/replace_memories_fpga.py`) or foundry SRAM wrappers before synthesis.
