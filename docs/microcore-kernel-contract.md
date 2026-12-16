<!-- SPDX-FileCopyrightText: 2026 Daniel Goldman -->
<!-- SPDX-License-Identifier: CC-BY-4.0 -->
# Microcore Kernel Contract (Part 3g)

Status: Accepted and implemented across RTL, BIOS JIT, emulator, and Akashic
(2026-12-16). Hosted-simulator Stage 7 adopts the identical guest-visible
contract.

## 1. Purpose and Boundaries

Megapad-64 has up to four full cores (`0 .. NUM_FULL - 1`) and up to three
microcore clusters of four microcores each (`NUM_FULL .. NUM_CORES - 1`, IDs
`4 .. 15` on the canonical 16-core machine). Microcores strip CDP1802-heritage
state and instructions (`D`, `Q`, `T`, `MEMALU`, port I/O, `GLO`/`GHI`/`PLO`/`PHI`,
`RET`/`DIS`/`MARK`/`SAV`/`SEQ`/`REQ`) and `EXT.DICT`, so ordinary BIOS Forth
words cannot execute on them.

A **microcore kernel** is a Forth word defined on core 0 with `KERNEL: name ...
;KERNEL`. The BIOS JIT compiles it strictly into the reduced microcore ISA,
using a register-held data stack (`R20..R27`), caller-owned buffers, and
fault-to-result-code completion. Ordinary Forth words remain on full cores;
microcores run only compiled kernels.

## 2. Microcore Boot, Stack Zones, and Shared IVT (Part 3e & Finding 23)

When a cluster is enabled (`SysInfo.CLUSTER_EN` bit set), each microcore boots
from address `0`, reads `COREID` (`CSR 0x20`) and `SysInfo.NUM_FULL` (`+0x48`),
and branches directly to `microcore_entry`:

- **4 KiB private stack/spill zone per microcore:**
  $$Z = T - \text{NUM\_FULL} \times 64\text{ KiB} - (\text{COREID} - \text{NUM\_FULL}) \times 4\text{ KiB}$$
  where $T = \min(\text{BANK0\_SIZE}, 1\text{ MiB})$. On a 1 MiB Bank 0 with
  4 full cores and 3 clusters (12 microcores), microcores 4..15 occupy
  `0xB4000 .. 0xC0000` (48 KiB total), strictly below full-core stack zones
  (`0xC0000 .. 0x100000`) and strictly above the BIOS/user dictionary.
- **Zone layout:**
  - Return stack (`R15`): grows downward from $Z$ over `[Z - 0x800, Z)` (2 KiB).
  - Data-stack spill area (`R14`, base `R31 = Z - 0x800`): grows downward from
    `R31` over `[Z - 0x1000, Z - 0x800)` (2 KiB, 256 spilled cells).
  - `R2` holds $Z$ for the lifetime of the microcore.
- **Cluster-shared IVT base (Finding 23 settled):** `CSR_IVTBASE` (`0x04`) and
  `CSR_CL_IVTBASE` (`0x73`) alias the single cluster-shared `cl_ivt_base`
  register on RTL (`mp64_cluster.v`), Python emulator, and native emulator.
  Microcore boot installs `micro_ivt_table`, whose slot 8 is `micro_ipi_handler`
  (using MMIO mailbox registers `0xFFFF_FF00_0000_0500..050A` so it works
  identically on RTL and emulator) and whose fault slots vector to
  `micro_fault_handler`.
- **Idle parking:** After clearing `worker_xt_table[COREID]` and
  `micro_result_table[COREID]`, each microcore enables interrupts (`EI`) and
  sleeps in `IDL` inside `microcore_idle_loop`.

## 3. Register-Held Data Stack ABI

Inside any compiled microcore kernel:

| Register(s) | Role |
|-------------|------|
| `R2` | This microcore's 4 KiB zone top $Z$ (callee-preserved) |
| `R3` | Program counter (`PSEL = 3`) |
| `R14` | Spill stack pointer (starts at `R31 = Z - 0x800`) |
| `R15` | Return stack pointer (starts at `Z`) |
| `R20..R27` | 8-deep register-held data stack (`R20` = TOS, `R21` = NOS, ..., `R27`) |
| `R28` | Number of valid items held in `R20..R27` (`0..8`) |
| `R29`, `R30` | Innermost `DO..LOOP` index (`I`) and limit (outer pairs saved on `R15`) |
| `R31` | Spill base `Z - 0x800` (callee-preserved) |

Pushing when `R28 == 8` spills `R27` into `[R14 - 8]`; overflowing past
`Z - 0x1000` traps `ILLEGAL_OP` (`-21`). Popping when `R14 < R31` refills `R27`
from `[R14]` and advances `R14`; underflowing when `R28 == 0` and `R14 == R31`
traps `ILLEGAL_OP` (`-21`).

## 4. Kernel Identity and Self-Protection

`KERNEL: name` creates an ordinary dictionary entry on core 0 and emits an
11-byte header before the microcore body:

```
+0..+1:  30 08                  (br +8 — skips signature bytes if called on core 0)
+2..+9:  34 36 50 4D 4C 4E 52 4B (little-endian 0x4B524E4C4D503634 = "KRNLMP64")
+10:     FF                     (ILLEGAL — traps -21 if executed on a full core)
+11..:   microcore-legal body, terminated by ret.l (0x0E)
```

This layout requires no fixed side-table capacity, rolls back automatically with
`FORGET`/`MARKER` or compile-time error recovery, gives O(1) `KERNEL?`, and
ensures direct invocation of a kernel word on a full core traps `-21`.

## 5. Admitted Kernel Vocabulary (Checked at Compile Time)

Inside `KERNEL: ... ;KERNEL`, the BIOS compiler admits only:

- **Literals:** integer literals and previously defined `CONSTANT`, `VARIABLE`,
  and `CREATE` addresses (compiled as register-stack literals).
- **Comments:** `\` and `(`.
- **Stack ops:** `DUP`, `DROP`, `SWAP`, `OVER`, `ROT`, `-ROT`, `NIP`, `TUCK`,
  `?DUP`, `2DUP`, `2DROP`, `2SWAP`, `2OVER`, `PICK`, `DEPTH`, `>R`, `R>`, `R@`.
- **Arithmetic & bitwise:** `+`, `-`, `*`, `/`, `MOD`, `/MOD`, `NEGATE`, `ABS`,
  `MIN`, `MAX`, `1+`, `1-`, `2*`, `2/`, `CELL+`, `CELLS`, `AND`, `OR`, `XOR`,
  `INVERT`, `LSHIFT`, `RSHIFT`.
- **Comparisons & flags:** `=`, `<>`, `<`, `>`, `<=`, `>=`, `U<`, `U>`, `0=`,
  `0<>`, `0<`, `0>`, `TRUE`, `FALSE`.
- **Memory & cluster SPAD:** `@`, `!`, `+!`, `C@`, `C!`, `W@`, `W!`, `L@`,
  `L!`, `SPAD`.
- **Core, cluster, sync, and cluster MPU:** `COREID`, `NCORES`, `N-FULL`,
  `MICRO?`, `BARRIER-ARRIVE`, `BARRIER-STATUS`, `SPIN@`, `SPIN!`, `CL-PRIV!`,
  `CL-PRIV@`, `CL-MPU-BASE!`, `CL-MPU-BASE@`, `CL-MPU-LIMIT!`, `CL-MPU-LIMIT@`.
- **Control flow:** `IF`, `ELSE`, `THEN`, `BEGIN`, `UNTIL`, `WHILE`, `REPEAT`,
  `AGAIN`, `DO`, `?DO`, `LOOP`, `+LOOP`, `I`, `J`, `LEAVE`, `UNLOOP`, `EXIT`,
  `RECURSE`.
- **Kernel-to-kernel calls:** calls to any previously compiled `KERNEL:` word.
- **Cluster crypto primitives:** `KRN-CRC-INIT`, `KRN-CRC-SEED`, `KRN-CRC-B`,
  `KRN-CRC-Q`, `KRN-CRC-FIN`, `KRN-CRC-FINRAW`, `KRN-SHA256-INIT`,
  `KRN-SHA256-BLOCK`, `KRN-SHA256-WORD`, `KRN-SHA256-RELEASE`.

Any other word (I/O, dictionary, `ALLOT`, `THROW`, `CATCH`, `EXECUTE`, ordinary
colon words, `;`, unknown words) is rejected at compile time, printing
`kernel forbids word` (or the undefined-word message), restoring `HERE` and
`STATE = 0`, and never publishing the word.

## 6. Host Launch, Completion, and Fault Codes

Host words on core 0 (or any full core for query/launch/wait):

- `KERNEL? ( xt -- flag )` — returns `-1` if `xt` carries the kernel signature,
  `0` otherwise.
- `KERNEL-RUN ( arg xt core -- status )` — validates `NUM_FULL <= core < NCORES`,
  verifies the core's cluster bit is enabled in `CLUSTER_EN`, verifies `xt` with
  `KERNEL?`, and verifies `worker_xt_table[core] == 0`. On success writes
  `micro_arg_table[core] = arg`, clears `micro_result_table[core]`, writes
  `worker_xt_table[core] = xt`, sends the IPI, and returns `0`.
  - `-1`: invalid core ID or disabled cluster
  - `-2`: `xt` is not a compiled microcore kernel
  - `-3`: microcore is busy
- `KERNEL-WAIT ( core -- result )` — waits until `worker_xt_table[core] == 0`
  and returns `micro_result_table[core]`. Returns `-1` if `core` is invalid or
  its cluster is disabled while waiting.
- `KERNEL-STATUS ( core -- xt|0 )` — reads `worker_xt_table[core]` (`0` when
  idle or out of range).
- `KERNEL-RESULT@ ( core -- result )` — reads `micro_result_table[core]` (`0`
  when out of range).

**Normal completion:** The microcore receives `arg` in `R20` (`R28 = 1`) and
calls `xt + 11`. On `ret.l`, if the data stack is non-empty, `R20` is written to
`micro_result_table[COREID]` (otherwise `0`), `worker_xt_table[COREID]` is
cleared to `0`, and the microcore returns to `microcore_idle_loop`.

**Fault completion:** `micro_fault_handler` maps `IVEC_ID` to a standard
negative Forth result code, restores `CL_PRIV = 0`, writes the result code to
`micro_result_table[COREID]`, clears `worker_xt_table[COREID]`, resets `R15`,
`R14`, `R28`, re-enables interrupts, and returns cleanly to
`microcore_idle_loop`:

| Hardware Vector | Result Code | Cause |
|-----------------|-------------|-------|
| `IVEC_BUS_FAULT` (5) | `-9` | Invalid memory address |
| `IVEC_DIV_ZERO` (4) | `-10` | Division or modulo by zero |
| `IVEC_ILLEGAL_OP` (2) / stack overflow or underflow | `-21` | Illegal instruction or kernel stack fault |
| `IVEC_PRIV_FAULT` (15) | `-22` | Cluster MPU or privilege violation |
| `IVEC_ALIGN_FAULT` (3) | `-23` | Unaligned access |

Accidental `CORE-RUN` or `WAKE-CORE` of an ordinary Forth XT to a microcore is
also rejected by `microcore_idle_loop`'s magic check: it writes `-21`, clears
`worker_xt_table[COREID]`, and returns to idle without faulting the machine.

## 7. Cluster Hardware Parity Settled Alongside 3g

- **Hardware barrier (`BARRIER_ARRIVE` `0x74`, `BARRIER_STATUS` `0x75`):**
  Bit 8 (`0x100`) is the latched `barrier_done` flag across RTL, emulator, and
  simulator. It asserts when all four microcores in the cluster have arrived,
  stays set while every core observes `BARRIER-STATUS 256 AND`, and clears
  automatically when the next round's first `BARRIER_ARRIVE` write occurs or
  when the cluster resets.
- **Cluster scratchpad (`SPAD`, `0xFFFF_FE00_0000_0000 .. +0x3FF`):**
  1 KiB per cluster, supporting byte (`C@`/`C!`), halfword (`W@`/`W!`),
  word (`L@`/`L!`), and doubleword (`@`/`!`) lanes identically on RTL,
  emulator, and simulator, and always exempt from cluster MPU user-mode faults.
- **Cluster MPU (`CL_PRIV` `0x6D`, `CL_MPU_BASE` `0x6E`, `CL_MPU_LIMIT` `0x6F`):**
  Enforced identically across RTL, emulator, and simulator: when `CL_PRIV = 1`,
  MMIO and cluster SPAD remain permitted, HBW faults `-22`, and if
  `CL_MPU_LIMIT > CL_MPU_BASE`, accesses outside `[CL_MPU_BASE, CL_MPU_LIMIT)`
  fault `-22` and return `CL_PRIV` to supervisor mode (`0`).
