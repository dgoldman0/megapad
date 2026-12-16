<!-- SPDX-FileCopyrightText: 2025-2026 Daniel Goldman -->
<!-- SPDX-License-Identifier: CC-BY-4.0 -->
# ROADMAP to v1.0

**Goal:** A polished, self-documenting computer system — emulator, BIOS,
OS, filesystem, interactive TUI, crypto stack, full network stack,
multicore OS, and comprehensive documentation — that feels complete and
cohesive as a v1.0 release.

**Snapshot audited: 2026-03-07** (425 commits, 140K total lines, 165 tracked files)

**Current correction (2026-08-15):** The counts below remain a historical
snapshot. The bounded one-segment TCP data/control/close profile is qualified.
Layer 2 now has exact attached-child ClientHello ingress, the complete
ACK-paced server flight, authenticated client-Finished ingress, protected
terminal dispositions, generation-exact TLS socket publication, and atomic
policy-bearing `TLS-LISTEN`. That listener transaction now returns exact opaque
listener authority, and `TLS-SERVER-ACCEPT-CLAIM` transfers one queued child
directly into a pinned TLS context without plaintext socket publication.
Generation-qualified lower entries then perform ClientHello ingress, phase-one
and signed-flight preparation, ACK-paced emission, client-Finished
authentication, terminal disposition, authenticated socket publication, and
exact close or abort.

Akashic now owns the service lifecycle around those entries. Its persistent
listener owner composes one XIO-driven accept request, deadline and
cancellation policy, retained results, cooperative cleanup, and adoption into
the shared established KDOS-TLS NIO port. Independent TLS 1.3 clients qualify
two connections on one listener through NIO and HCONN, authenticated close and
FIN, plus cancellation, timeout, malformed-handshake, cleanup-contention, and
same-listener recovery. A temporary KDOS coordinator previously qualified the
same lower phase order and was retained as a migration oracle; it was removed
after the Akashic success and recovery paths closed. Its measurements remain
historical evidence rather than current API surface. Broader profiles and
maximum-size/concurrency evidence remain maturity work.
Current transport status and the narrow ordering authority are maintained in
`docs/tls-hardening.md` and the secure-server transport handoff at the workspace
root. Application code continues to consume the already-open port abstraction.

**M* infrastructure integration closure (2026-08-23):** The qualified MegaPad
code checkpoint is `integration/secure-registry-burrow` at
`ca02a40c04840791c731dbb7c77ecd7e85eb4909`. It combines that lower transport with
the exact, available-memory-bound KDOS module registry. Registry nodes and
buckets use stable Bank-0 allocations and remain valid across `XMEM-RESET`.
Userland now derives disjoint dictionary and general-XMEM spans from actual
remaining capacity, defaulting to an equal split and allowing a pre-init
`U-XMEM-RESERVE!` to select the general-XMEM reserve. BIOS active dictionary
bounds preflight every HERE-growing path and fail before the first write on
rewind, wrap, or overrun. XMEM floor, free-list, and live high-water validation
keep both allocation directions disjoint. M* also adds public `PROVIDED-SPAN`
so paired image loaders can register a caller-owned exact module ID through the
same dynamic-registry transaction as parsed `PROVIDED`, without restoring a
private fixed table.

The earlier `8f0e4788eb8f1ca4a68d8f3c141ec4c8e4b97fbd` checkpoint corrected a
general `BALANCE` defect: work moves only while
the busiest run queue exceeds the target by more than one, so sparse and skewed
layouts converge without stack leakage or circulating singleton tasks. This is
retained by M* and is not a change to TLS authority or to the historical
LAST-ACK service diagnosis. At exact M* code `ca02a40`, the in-sandbox
sequential sweep passed 3,614 tests, skipped 36, and deselected four
host-loopback UDP-backend cases in 1,502.26 seconds. The focused
dynamic-registry selector passed 11/11, and the module/`PROVIDED` guard selector
passed 69/69. The historical adjoining evidence at `8f0e478` remains
`TestKDOSMulticore` 87/87 in 854.40 seconds plus 11 other networking-test cases
in the sandbox. Final host-environment confirmation at exact `ca02a40` passed
all four AF_INET loopback/UDP-backend cases through the required sequential
harness in 2.25 seconds (4 passed, 3,650 deselected). The first
documentation-only M* head, `c3210bf54f2116190770c0b95caaa0b9b396e937`,
records the original closure ledger. Later documentation advances the exact
pre-landing M* closure head to `a8cb7995363ebd5177e7e94375abd068e322329f`.
Neither head replaces `ca02a40` as the qualified MegaPad executable revision.

**Paired A* completion (2026-08-23):** Exact Akashic executable code
`4b8680568a229b1bd114d3a05fa4e73f745157ab` was qualified against exact
MegaPad executable code `ca02a40c04840791c731dbb7c77ecd7e85eb4909`.
Checkpoint 5 passed at 27.1 billion guest steps in 811.14 seconds with stable
replay, its read-only Rabbit data plane, and complete teardown; the current
canonical Desktop passed at 13.288 billion steps in 332.51 seconds. Akashic
documentation-only A* head `c69fbe57cb6169c80560033e94d3d9a640ad9def`
records the result but is not executable qualification. These are paired
application-integration results, not a MegaPad code change or an extension of
the TCP/TLS claims. Local MegaPad `main` was fast-forwarded to exact pre-landing
M* closure head `a8cb7995363ebd5177e7e94375abd068e322329f`, and local Akashic
`main` was fast-forwarded to exact A* closure head
`c69fbe57cb6169c80560033e94d3d9a640ad9def`. The cached `origin/main` refs,
confirmed fresh during landing preflight, remain MegaPad
`f4b8144786001e423291b9458f24e0efa7ab70ce` and Akashic
`d2e9551ffc37e324bb83acf51108f506599edfd5`; neither repository has been
pushed. The documentation-only landing record containing this update follows
those pre-landing heads and adds no executable qualification. Exact
`ca02a40`/`4b86805` remain the qualified executable pair. The old inventory and
counts below remain historical.

---

## Project at a Glance

| Component | Lines | Key metric |
|-----------|------:|------------|
| `bios.asm` | 15,203 | 396 dictionary entries |
| `kdos.f` | 11,815 | 962 colon defs, 523 vars/constants, §1–§20 |
| `emulator/megapad64.py` | 3,315 | Full CPU + extended tile + FP16/BF16 |
| `emulator/accel/mp64_accel.cpp` | 3,295 | C++ CPU core (pybind11, ~63× speedup) |
| `emulator/accel/*.h` | 2,436 | Crypto, FB, NIC, timer C++ device accel |
| `emulator/accel_wrapper.py` | 897 | Drop-in C++ ↔ Python bridge |
| `emulator/system.py` | 1,018 | Multi-core SoC (up to 16 cores + clusters) |
| `emulator/devices.py` | 2,542 | 18 device classes |
| `cli.py` | 1,557 | Interactive monitor/debugger |
| `display.py` | 1,872 | Pygame GUI: terminal + graphics + debug |
| `asm.py` | 909 | Two-pass assembler (full ISA + EXT) |
| `nic_backends.py` | 405 | Pluggable NIC: Loopback, UDP, TAP |
| `diskutil.py` | 1,628 | MP64FS tooling |
| **RTL modules** | **16,175** | **36 portable Verilog + 4 headers** |
| RTL testbenches | 13,227 | 31 testbenches |
| RTL target overrides | 782 | 12 files (Xilinx 7-series + ASIC stubs) |
| Tests (Python) | 28,823 | 1,742 tests (1,739 pass, 3 skip) |
| Documentation | 13,914 | 20 docs in `docs/` |
| Forth source | 13,460 | `kdos.f` + `autoexec.f` + `tools.f` + `graphics.f` |
| FPGA scripts | 1,736 | Synthesis, constraints, BIOS hex gen |
| **Total** | **~140K** | |

### Test suite

- **88 test classes** across 4 test files (78 in `test_system.py`, 2 in `test_networking.py`, 8 in `test_fs_hardening.py`)
- **1,707 test methods** defined (`test_system.py`: 1,642, `test_megapad64.py`: 25, `test_networking.py`: 13, `test_fs_hardening.py`: 27)
- **1,742 collected** by pytest (parametrized expansion), **1,739 passing**, **3 skipped** (TAP network tests requiring internet)
- RTL: 31 Verilog testbenches with ~450+ hardware assertions

### RTL inventory (48 modules + 4 headers)

| Category | Modules | Key files |
|----------|--------:|-----------|
| Core | 8 | cpu, cpu_micro, alu, fp16_alu, icache, cluster, string, dict |
| Crypto | 7 | sha3, Keccak core, sha256, aes, field_alu, ntt, kem |
| Memory | 2 | memory (4-bank), extmem |
| Bus | 1 | bus (arbiter + QoS + timeout) |
| Peripherals | 7 | uart, timer, disk, nic, trng, rtc, mailbox (crc removed—now ISA) |
| GPU | 1 | tile (64-lane SIMD) |
| SoC | 2 | soc, top |
| Primitives | 7 | sram_sp, sram_dp, mul, pll, clkgate, rst_sync, rom |
| Headers | 4 | defs.vh, pkg.vh, cpu_common.vh, cpu_funcs.vh |
| Xilinx 7 | 6 | sram_sp/dp, mul, pll, clkgate, synth_top |
| ASIC stubs | 6 | sram_sp/dp, mul, pll, clkgate, rst_sync |

---

## Completed Work

### Layer 0: Foundation (Items 1–4) — ✅ DONE

1. ✅ **Memory allocator** — `ALLOCATE`, `FREE`, `RESIZE`, `HEAP-SETUP`, `.HEAP`
2. ✅ **CATCH/THROW** — exception handling, nested catch, re-throw
3. ✅ **CRC integration** — `CRC-BUF`, `CRC32-BUF`, `CRC32C-BUF`, `CRC64-BUF`
4. ✅ **Hardware diagnostics** — `DIAG`, `.CRC-DIAG`, `.BIST-STATUS`,
   `.TILE-DIAG`, `.ICACHE`, `.PERF`

### Layer 1: Crypto Stack (Items 5–8) — ✅ DONE

5. ✅ **AES-256/128, GCM and CBC** — 13 BIOS words, KDOS §1.5; ⚠ the
   executable, native and hosted engines only: the RTL block awaits item 50
6. ✅ **SHA-3 / SHAKE / TRNG** — Keccak-f[1600], 4 modes, XOF squeeze, CSPRNG
7. ✅ **KDOS crypto words** — `HASH`, `HMAC`, `ENCRYPT`, `DECRYPT`, `VERIFY`
8. ✅ **Filesystem encryption** — `FENCRYPT`, `FDECRYPT`, `FS-KEY!`

### Layer 2: Network Stack (Items 9–18) — ✅ BOUNDED PROFILE COMPLETE

Implemented network components, bottom-up:

9. ✅ **Ethernet framing** — MAC address, EtherType, `ETH-BUILD`/`ETH-PARSE`/`ETH-SEND`
10. ✅ **ARP** — table, request/reply, auto-responder
11. ✅ **IPv4** — header build/parse, checksum, `IP-SEND`/`IP-RECV`
12. ✅ **ICMP** — echo request/reply, auto-responder, `PING`/`PING-IP`
13. ✅ **UDP** — header, checksum, `UDP-SEND`/`UDP-RECV`, port demux
14. ✅ **DHCP** — full state machine, auto-configure on boot
15. ✅ **DNS** — A-record client, `DNS-RESOLVE`
16. ✅ **TCP bounded profile** — 11-state machine, receive ring,
    one-outstanding-segment sender, strict ACK/window admission, retained
    data/control replay, passive backlog, exact accepted-child transfer,
    bounded close, and TIME_WAIT quarantine
17. ✅ **TLS 1.3 bounded profile** — authenticated bounded client profile,
    record/application data, X.509 verification, generic ALPN/exporters,
    native server credential,
    deterministic signed server messages, bounded outbound replay, client
    Finished authentication, exact TCP-child attachment, attached handshake
    driving, terminal dispositions, authenticated socket publication, and an
    atomic credential-pinned listener policy. KDOS owns the exact secure-child
    claim, credential and wire state, every bounded handshake phase, terminal
    disposition, publication, and teardown. Akashic owns accept scheduling,
    deadlines, cancellation, retained completion, cooperative cleanup, and
    adoption of the authenticated descriptor into the shared NIO port. Real
    independent TLS 1.3 peers complete that composition through verified
    handshake, ALPN, HCONN application I/O, teardown, and same-listener
    recovery after representative failures.
18. ✅ **Socket API** — ordinary TCP connect/listen/accept, TLS client connect,
    atomic policy-bearing `TLS-LISTEN`, and generation-exact nonblocking secure
    child claim exist. The generic `LISTEN` entry
    remains fail closed for TLS descriptors, and `SOCK-ACCEPT` refuses secure
    listeners before queue consumption. Akashic instead drives the lower
    generation-qualified server entries from `TLS-SERVER-ACCEPT-CLAIM` through
    authenticated publication, then wraps the returned descriptor in the
    shared NIO byte stream. The returned socket is qualified through
    application I/O and graceful close.

### Layer 3: Multi-Core OS (Items 19–24) — source surface present

19. ⚠️ **Per-core run queues** — core-0 FIFO execution is qualified; the
    one-core `SCHED-ALL` path has an equal-bound `DO` defect
20. ⚠️ **Work stealing** — `BALANCE` converges canonical multi-queue
    counts, but it is unlocked explicit table motion and a one-core no-op
21. ⚠️ **Core affinity** — metadata and queue publication exist, with
    duplicate/partial state and the broken `SCHED-ALL` tail
22. ⚠️ **Per-core preemption** — manual flag polling exists; the admitted
    hosted path has no Timer-IRQ-to-flag or suspending-switch connection
23. ⚠️ **IPI messaging** — shared-memory inboxes exist without an IPI
    notification, and successful receive leaks an extra core cell
24. ⚠️ **Shared resource locks** — named depthless wrappers exist but are
    opt-in and not exception-safe

These entries record source availability, not completed hosted multicore
execution. The semantic simulator currently advertises one full core and
synthesizes no worker, concurrency, preemption, IPI delivery, or speedup.

### Layer 5: Field ALU & Post-Quantum Crypto (Items 34–38) — ✅ DONE

34. ✅ **Field ALU** — GF(p) coprocessor, 4 primes (Curve25519, secp256k1,
    P-256, custom), modes 0–12 (15 + 39 tests)
35. ✅ **NTT Engine** — 256-point NTT/INTT, dual modulus (12 tests)
36. ✅ **SHA-3 SHAKE Streaming** — XOF auto-squeeze
37. ✅ **ML-KEM-512 executable model** — deterministic
    keygen/encaps/decaps with caller-supplied `d`, `z`, and coin through
    ML-KEM-specific routines; ⚠ the current RTL block has an incompatible ABI
    and non-cryptographic stub datapath
38. ✅ **Hybrid PQ Key Exchange** — source-defined X25519 + ML-KEM +
    SHA3-HMAC HKDF composition; ⚠ it has shared unwiped scratch and no outer
    transaction/owner, uses deterministic hosted entropy in simulator tests,
    and is not a standardized hybrid-KEM or security-proof claim

### Layer 6: Architecture & Portability (Items 39–42) — ✅ DONE

39. ✅ **Micro-core CPU (MP64µ)** — shift-add mul, no cache/BIST, shared
    cluster tile engine (16 tests)
40. ✅ **Multi-prime Field ALU** — 4-prime programmable modulus, FCMOV,
    FCEQ, FMAC, MUL_ADD_RAW
41. ✅ **4-bank memory** — Bank 0 (1 MiB) + HBW Banks 1–3 (1 MiB each) +
    external memory, `HBW-ALLOT`/`HBW-BUFFER`/`HBW-RESET`
42. ✅ **Technology-agnostic RTL** — `rtl/prim/` abstractions,
    `rtl/target/xilinx7/` + `rtl/target/asic/` overrides

### SoC Hardening (Items 0, 5-bridge, 7, 9, 10)

Checkpoint 3 is complete, including the production WOTS controller, native
and RTL fabric integration, checked BIOS word, capability publication, and
focused sequential qualification. Checkpoint 4 is also complete: KDOS GPT
uses checked reflected hardware CRC, the authoritative diagnostics are live,
fresh final artifacts reproduced exactly, the ordered focused matrix passed,
the full serial RTL sweep passed, and the approved Python regression completed
with 3,425 passed and three conditional live-network skips. Akashic adoption
was carried out separately on the `akashic-crypto-adoption` branch, which is
merged into Akashic `main` (tip `d2e9551`, 2026-08-11).

Per `docs/SoC-hardening.md`:

- §0 ✅ **STXI/STXD.D instructions** + IO OUT bug fix
- §1 ✅ **SHA-256 ISA migration** — spec + emulator + BIOS + C++ accel + tests done; RTL datapath deferred to RTL phase
- §2 ✅ **EXT.STRING engine** — ISA extension (prefix F9), 5 sub-ops (CMOVE, CMOVE>, BFILL, BCOMP, BSRCH)
- §3 ✅ **EXT.DICT engine** — ISA extension (prefix FA), 4 sub-ops (DFIND, DINS, DDEL, DCLR)
- §5 ✅ **Port I/O bridge** — 1802 OUT/INP → MMIO remap, byte-serial DMA
- §7 ✅ **WOTS+ chain accelerator** — old three-pointer prototype retired; production context/DMA/shared-Keccak sequencer and checked BIOS path qualified at checkpoint 3
- §9 ✅ **Bus timeout** — MMIO/MEM ACK watchdog, sticky latch, W1C clear, `IVEC_BUS_FAULT`
- §10 ✅ **Checked SHA3/SHAKE/raw-Keccak guard** — global requester identity, lock 8, full-width owner records, and status-bearing BIOS words; prototype aliases removed

### Additional Completed Items

- 25 ✅ **Outbound data** — `NET-SEND` (BIOS + NIC DMA), `PORT-SEND` / `PORT-SEND-SLICE` (KDOS §10.1 UDP data port transport)
- 26 ✅ **FP16 tile mode** — `FP16-MODE`, `BF16-MODE` BIOS words, KDOS §3.1 (`F.SUM`, `F.DOT`, `F.SUMSQ`, `F.ADD`, `F.MUL`, `BF.SUM`, `BF.DOT`)
- 26b ✅ **Full floating point** (2026-09-29) — one normative spec
  (`docs/floating-point.md`) and one exact oracle (`shared/ieee_fp.py`) for
  FP16, BF16, FP32, and FP64 tile operations, reductions, TACC, TCVT, TCMP,
  VSEL, TDIV, and TSQRT, and a scalar FP32/FP64 engine (`FC`, `FPCSR`) with
  five rounding modes and IEEE flags; bit-exact in the Python emulator,
  native accelerator, hosted simulator, and RTL
  (`docs/megapad-full-float-plan.md`)
- 27 ✅ **QoS** — per-port bus bandwidth weights in `mp64_bus.v`
- 29 ✅ **Scripting / AUTOEXEC** — BIOS auto-boots first Forth file from disk; `autoexec.f` (DHCP + static fallback + userland + `REQUIRE tools.f`)
- 31 ✅ **CLI boot performance** — C++ accelerator engaged, boot ~2–3 s
- 32 ✅ **Network hardening** — 24 unit tests + 12 TAP integration tests
- 33 ✅ **BIOS `.'` delimiter bug** — ANS Forth compliant
- 43 ✅ **Display screen 8 exits to RPL** — stack imbalance fix, dynamic core-type detection
- 44 ✅ **CLI `--clusters` flag** — uncapped `--cores`, `--clusters` arg
- 47 ✅ **Memory management hardening** — coalescing, MARKER/FORGET,
  heap/stack collision guard, HEAP-CHECK, in-place RESIZE, buffer registry
  scaling, `.MEM`, stable Bank-0 dynamic module-registry allocation, and a
  capacity-derived BIOS-bounded user-dictionary/general-XMEM partition
- 48 ✅ **Arena allocator** — 4 phases: heap-backed, multi-source + snapshots, scoped arena stack, arena-scoped buffers (33 tests)
- 49 ✅ **STC compiler hardening** — branch offset overflow checks, LEAVE overflow (12 tests)

### BIOS v1.0 — ✅ DONE

15,203 lines ASM, 396 dictionary entries.  Full Forth kernel with:
compile/interpret loop, dictionary operations, string operations,
math (integer + 64-bit), control flow, defining words (VARIABLE,
CONSTANT, VALUE, CREATE/DOES>, DEFER), memory ops, I/O, UART
driver, timer driver, disk driver (MP64FS read/write + FSLOAD +
FSSAVE), NIC driver (send/recv/DMA), crypto (AES, SHA3/SHAKE/raw
Keccak, SHA256, TRNG, Field ALU, NTT, KEM), CRC, framebuffer, port I/O
bridge, multicore (IPI, spinlocks), trap handlers (including bus
fault with ERR= diagnostic), auto-boot, STC compiler.

### KDOS v1.1 — ✅ DONE

11,815 lines Forth, 962 colon defs, 523 vars/constants.
Sections: §1 Utility (allocator, arenas, exceptions, CRC, diagnostics,
AES, SHA3, SHA256, HKDF, X25519, Field ALU, NTT, KEM, PQ exchange,
HBW/ext-mem allocators, userland isolation), §2 Buffers, §3 Tile ops
(+ FP16/BF16), §4 Kernel registry, §5 Sample kernels, §6 Pipeline
engine, §7 Storage (filesystem, encryption, subdirectories, doc
browser), §8 Scheduler (synchronous task registry plus multicore-oriented
queue, affinity, flag, messaging, and lock source surfaces), §9 TUI
(9 screens + subscreens, widget SDL), §10 Data port transport, §11
Benchmarking, §12 Dashboard, §13 Help system, §14 Startup, §15 Pipeline
bundles, §16 Network stack (Ethernet → ARP → IPv4 → ICMP → UDP → DHCP
→ DNS → TCP → TLS 1.3 → TLS connection API), §17 Socket API, §18 Ring
buffers, §19 Hash tables, §20 Module system.

### Emulator — ✅ DONE

- `emulator/megapad64.py`: 3,315 lines — full ISA including EXT.STRING, EXT.DICT,
  64-lane tile engine with FP16/BF16, BIST, I-cache model
- `emulator/accel_wrapper.py`: 897 lines — transparent C++ ↔ Python bridge
- `emulator/accel/mp64_accel.cpp`: 3,295 lines + 2,436 lines headers — C++ fast
  path (~63× speedup), crypto device integration, pybind11
- `emulator/system.py`: 1,018 lines — multi-core SoC wiring (up to 16 cores +
  micro-clusters), device bus, IRQ routing
- `emulator/devices.py`: 2,542 lines — 18 device classes (UART, Timer, Storage,
  SysInfo, NIC, Mailbox, Spinlock, KEM, CRC, NTT, Framebuffer, CppFBProxy,
  CppTimerProxy, RTC, PortBridgeCSR, checked WotsChainAccel and CppWotsProxy,
  DeviceBus, plus
  AES/SHA3/SHA256/TRNG/FieldALU in C++ accel)
- `cli.py`: 1,557 lines — interactive monitor/debugger, `--run` auto-boot
- `display.py`: 1,872 lines — pygame GUI with terminal + graphics tabs,
  debug panel, VT100 emulation
- `asm.py`: 909 lines — two-pass assembler, full ISA + EXT prefixes
- `nic_backends.py`: 405 lines — Loopback, UDP, TAP backends
- `diskutil.py`: 1,628 lines — MP64FS tooling

### RTL — ✅ DONE

31,608 total lines across 84 Verilog files:
- 36 portable modules (16,175 lines): CPU (full + micro), ALU, FP16 ALU,
  I-cache, cluster, string engine, dictionary engine, SHA3, Keccak core,
  SHA256, AES, field ALU, NTT, KEM, tile engine, 4-bank memory, ext memory,
  bus arbiter (QoS + timeout), UART, timer, disk, NIC, CRC, TRNG, RTC,
  mailbox, SoC, top, primitives (SRAM, MUL, PLL, clkgate, rst_sync, ROM)
- 4 headers (1,298 lines): defs, pkg, cpu_common, cpu_funcs
- 31 testbenches (13,227 lines)
- 12 target overrides (782 lines): Xilinx 7-series (6) + ASIC stubs (6)

### FPGA — 🔄 PARTIAL

- ✅ Synthesis scripts (Yosys + Vivado), pin constraints (Genesys 2, Nexys A7)
- ✅ BIOS hex generator, RTL fully synthesizable
- ❌ No complete synthesis run (Yosys can't handle the full SoC; Vivado needed)
- ❌ No bitstream

### Test Suite — ✅ 1,739 passing

| File | Classes | Methods | Lines |
|------|--------:|--------:|------:|
| `test_system.py` | 78 | 1,642 | 24,970 |
| `test_megapad64.py` | — | 25 | 2,647 |
| `test_networking.py` | 2 | 13 | 187 |
| `test_fs_hardening.py` | 8 | 27 | 283 |
| `conftest.py` | — | — | 242 |
| **Total** | **88** | **1,707** | **28,329** |

1,742 collected (parametrized expansion), 1,739 passing, 3 skipped (TAP/network).

### Documentation — ✅ 20 docs

`docs/`: architecture, arenas, BIOS-DICTIONARY, bios-forth, extended-tpu-spec,
filesystem, framebuffer-plan, fs-hardening-roadmap, getting-started,
IDEAS-scratchpad, isa-reference, kdos-reference, memory-management,
net-hardening, register-hardening, screens-hardening, sep-dispatch-roadmap,
SoC-hardening, tile-engine, tools.  Plus top-level README, KDOS, EMULATOR,
CURRENT-SITUATION.

---

## Remaining for v1.0

### Truly open

| # | Item | Effort | Priority |
|---|------|--------|----------|
| 28 | **On-device editor** — line/screen editor in Forth | ~1–2 days | Medium |
| 30 | **Remote REPL** — UART or TCP-based remote Forth session | ~1 day | Medium |
| 45 | **SCROLL** — network resource fetcher (HTTP/1.1, TFTP, Gopher); `SCROLL-GET`, `SCROLL-SAVE`, `SCROLL-LOAD` for over-LAN package loading | ~2–3 days | High |
| 50 | **RTL AES rebuild** — rebuild `rtl/crypto/mp64_aes.v` to the executable byte ABI of `docs/extended-tpu-spec.md` §4.1: the byte register image `+0x700..+0x76F`, statuses 0–3, AAD/length finalization, tag comparison, fail-closed transactions, and CBC with `AES_MODE`, a 16-byte IV and the inverse cipher; and fix GCM encryption, which now runs inverse-cipher rounds on the counter block. Qualify it against the native model's GCM and CBC vectors | ~1 week | High |

### Nice-to-have (post-v1.0 candidates)

| # | Item | Effort | Notes |
|---|------|--------|-------|
| 39g | `CSR_CORE_TYPE` per-core CSR | ~1 hour | Workaround via SysInfo `NUM_FULL` exists |
| 46 | **USB controller** | ~2–6 weeks | 3-phase (emulator → RTL USB 2.0 → USB 3.0) |
| §4d | **Bitfield ALU ops** (POPCNT, CLZ, CTZ, BITREV, BEXT, BDEP, RORI, BSWAP) | ~1–2 days | ~270 LUTs, pure ALU sub-ops, high bang-for-buck |
| §4a–c,e | **Other SoC accelerators** (deflate, regex, DSP, trace unit) | ~1–4 weeks each | Speculative / wish-list |
| §2/§3 | **C++ accel EXT.STRING/EXT.DICT** native | ~2 days | Performance only; correctness is fine via Python fallback |
| 45b | **Emulator timing model** | ~1 day | Wall-clock `MS` word or IDL+timer hybrid for robust network polling |
| — | **FPGA bitstream** | ~1 week | Requires Vivado; RTL is ready |

### Shortest path to "v1.0 done"

Secure server closure is complete for the bounded profile. The combined
registry/memory/scheduler checkpoint is a merge and downstream-qualification
gate, not reopened TLS implementation work: select the exact MegaPad commit and
qualify Akashic against it before resuming the paused Library/Burrow vertical.
Preserve the exact
attached-child handshake, protected terminal disposition, reciprocal socket
publication, and independent-peer application/close evidence while later
services consume that surface. The remaining uint24-maximum Certificate
capstone, new algorithms, broader TCP, and true concurrent TLS work remain
maturity items rather than prerequisites for the completed vertical; the
protocol-maximum ClientHello capstone is already complete.

SCROLL is an independent client-side track now that the bounded client
TCP/TLS profile is qualified; it does not depend on server accept. It remains a
high-value application feature for fetching Forth source, loading packages over
LAN, and browsing docs, but work on it must be explicitly scheduled rather than
silently reopening the completed secure-server milestone.

The editor and remote REPL are polish items that round out the
interactive experience.  Everything else is post-v1.0 optimization
or hardware extension.

**Proposed order:**
1. SCROLL (§45) — network fetcher + SCROLL-LOAD
2. Editor (§28) — on-device line editor
3. Remote REPL (§30) — TCP session
4. Tag v1.0

---

## Implementation Order — Final Status

```
Layer 0  Items  1– 4  Foundation                              ✅ DONE
Layer 1  Items  5– 8  Crypto Stack                            ✅ DONE
Layer 2  Items  9–18  Network Stack bounded profile            ✅ COMPLETE
Layer 3  Items 19–24  Multi-Core OS                           ⚠️ SOURCE SURFACE; HOSTED ONE-CORE ONLY
Layer 4  Items 25–30  Application-Level                       🔄 3 of 6 open
Layer 5  Items 34–38  Field ALU & Post-Quantum Crypto          ✅ DONE
Layer 6  Items 39–42  Architecture & Portability               ✅ DONE
SoC      §0–§10      SoC Hardening                            ✅ DONE
Bugs     Items 31–33, 43–44  Known Issues                     ✅ ALL FIXED
Memory   Items 47–48  Hardening + Arenas                      ✅ DONE
Compiler Item 49      STC Compiler Checks                     ✅ DONE
```

**Layer 2 bounded transport is closed; three Layer 4 application items remain.**

---

## File Summary

| File | Lines | Status |
|------|------:|--------|
| `bios.asm` | 15,203 | ✅ 396 dictionary entries |
| `kdos.f` | 11,815 | ✅ 962 colon defs, 523 vars/constants, §1–§20 |
| `autoexec.f` | 47 | ✅ Boot script: DHCP + userland + REQUIRE |
| `tools.f` | 1,534 | ✅ Loadable tools module |
| `graphics.f` | 64 | ✅ Graphics module |
| `emulator/megapad64.py` | 3,315 | ✅ Full CPU + extended tile + FP16/BF16 |
| `emulator/accel/mp64_accel.cpp` | 3,295 | ✅ C++ CPU core (pybind11, ~63× speedup) |
| `emulator/accel/*.h` | 2,436 | ✅ Crypto, FB, NIC, timer C++ devices |
| `emulator/accel_wrapper.py` | 897 | ✅ Drop-in C++ ↔ Python wrapper |
| `emulator/system.py` | 1,018 | ✅ Multi-core SoC (16 cores + clusters) |
| `emulator/devices.py` | 2,542 | ✅ 18 device classes |
| `cli.py` | 1,557 | ✅ Interactive monitor/debugger |
| `display.py` | 1,872 | ✅ Pygame GUI: terminal + graphics + debug |
| `asm.py` | 909 | ✅ Two-pass assembler (full ISA + EXT) |
| `nic_backends.py` | 405 | ✅ Pluggable NIC (Loopback, UDP, TAP) |
| `diskutil.py` | 1,628 | ✅ MP64FS tooling |
| `setup_accel.py` | 36 | ✅ pybind11 build config |
| `Makefile` | 160 | ✅ Build, test, accel targets |
| `rtl/` | 31,608 | ✅ 36+4+31+12 Verilog modules |
| `fpga/` | 1,736 | 🔄 Scripts ready, no bitstream |
| `tests/` | 28,329 | ✅ 1,739 passing, 3 skipped |
| `docs/` | 13,914 | ✅ 20 documents |
| `README.md` | 351 | ✅ Current |
