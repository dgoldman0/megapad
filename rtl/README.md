<!-- SPDX-FileCopyrightText: 2026 Daniel Goldman -->
<!-- SPDX-License-Identifier: CC-BY-4.0 -->
# MegaPad-64 RTL

Portable Verilog-2001 RTL, technology target overrides, and Icarus Verilog testbenches for the MegaPad-64 SoC.

## Directory Layout

| Directory | Files | Contents |
|---|---|---|
| `pkg/` | 4 `.vh` | ISA opcodes, CSR indices, MMIO addresses, common CPU helpers (`mp64_defs.vh`, `mp64_pkg.vh`, `mp64_cpu_common.vh`, `mp64_cpu_funcs.vh`) |
| `prim/` | 7 `.v` | Portable simulation/synthesis primitives: single/dual-port SRAM, ROM, multiplier, PLL, clock gate, reset synchronizer |
| `core/` | 14 `.v` | Full core (`mp64_cpu.v`), 4-core micro-cluster (`mp64_cluster.v`, `mp64_cpu_micro.v`), ALU, bitfield, string unit, 4 KiB I-cache, `EXT.DICT` hardware lookup cache, and multi-format FPU/FMA/divsqrt/exact/half/round units |
| `bus/` | 2 `.v` | Round-robin QoS bus arbiter (`mp64_bus.v`) and byte DMA arbiter (`mp64_byte_dma_arbiter.v`) |
| `mem/` | 3 `.v` | Internal SRAM controller (`mp64_memory.v`), external-memory controller (`mp64_extmem.v`), and hard-QoS external-memory arbiter (`mp64_extmem_arb.v`) |
| `crypto/` | 9 `.v` | Hardware accelerators: AES-256-GCM, CRC ISA, Field ALU (`GF(2^255-19)`), Keccak-f[1600], SHA-3/SHAKE, SHA-2 ISA, NTT, WOTS, and KEM stub |
| `gpu/` | 2 `.v` | Per-core 512-bit SIMD tile engine (`mp64_tile.v`) and tile accumulator (`mp64_tacc.v`) |
| `periph/` | 7 `.v` | MMIO peripherals: UART, timer, disk controller, NIC, RTC, TRNG, and inter-core mailbox/spinlock block |
| `soc/` | 6 `.v` | Top-level SoC (`mp64_soc.v`, `mp64_top.v`), core bus mux, tile-port arbiter, `mp64_tacc_transfer.v`, and die-to-die host chiplet port (`mp64_chiplet_port.v`) |
| `platform/` | 1 `.v` | Behavioral platform wrapper for full-SoC simulation (`mp64_platform_sim.v`) |
| `target/` | 12 `.v` | Technology-specific primitive overrides for ASIC (`target/asic/`, 6 modules) and Xilinx 7-series FPGAs (`target/xilinx7/`, 5 overrides + `mp64_synth_top.v`) |
| `sim/` | 63 `tb_*.v` + `sd_spi_model.v` | Icarus Verilog testbenches, vector generators, and `Makefile` |

## Key Architectural Features in RTL

- **In-order non-speculative cores:** Four full cores (`mp64_cpu.v`) with 4 KiB direct-mapped I-caches and 512-bit tile engines, plus three 4-core scalar micro-clusters (`mp64_cluster.v`) with shared multiply/divide, 1 KiB scratchpads, and hardware barriers.
- **Hard-QoS arbitration and 64-byte external-memory bursts:** `mp64_extmem.v` and `mp64_extmem_arb.v` execute both single-beat 64-bit accesses and 8-beat 64-byte (`512-bit`) bursts for the tile port and chiplet host link, charging `bw_cnt` and `weight_remain` on every burst beat so bandwidth ceilings and weighted shares hold across burst traffic.
- **Die-to-die chiplet link (`mp64_chiplet_port.v`):** Implements MegaPad's end of the Leviathan chiplet interconnect with hardware-checked lent-memory ranges (`base + len`), bidirectional descriptor queues, and 64-byte burst decoupling (`rq_buf`). Cross-repository pin-for-pin verification against `lm1_chiplet_top` lives in `lm1/tb/link/lm1_megapad_chiplet_top_tb.sv`.

## Running Simulation Benches

All RTL benches run with Icarus Verilog (`iverilog` / `vvp`) from `rtl/sim/`:

```bash
cd rtl/sim
make phase1           # Primitives and platform wrapper
make phase2           # Bus arbiter, internal memory, external memory & QoS bursts
make phase3           # Full core, micro-cluster, ALU, FPU, I-cache, crypto ISA
make phase4           # Tile engine, TACC transfer, crypto MMIO, peripherals
make phase5           # Chiplet port and SoC integration
make all              # Run all phases
```

Individual benches can be invoked directly by target name (for example `make extmem`, `make extmem_arb`, `make chiplet_port`, or `make tacc_transfer`).
