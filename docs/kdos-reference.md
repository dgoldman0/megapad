<!-- SPDX-FileCopyrightText: 2025-2026 Daniel Goldman -->
<!-- SPDX-License-Identifier: CC-BY-4.0 -->
# KDOS Word Reference

KDOS — the Kernel Dashboard Operating System — is a Forth-based OS that runs
on top of the Megapad-64 BIOS. Its Bank 0 core provides buffers, compute
kernels, pipelines, a task registry with a synchronous executor, a named
filesystem, multicore dispatch, and an interactive 9-screen TUI dashboard. The
source calls that executor a cooperative scheduler, but §8 records why its
current stack and yield machinery does not implement that claim. The loadable
`networking.f` module adds Ethernet through TLS, sockets, and the UDP-backed
data-port transport from the XMEM userland dictionary.

This reference documents words from the KDOS core and networking module,
organized by their source sections in `kdos.f` and `networking.f`.

> **Notation.**  `( before -- after )` is the Forth stack comment.
> Words from the BIOS are used freely (see `docs/bios-forth.md` for those).
> *desc* means a descriptor address (buffer, kernel, pipe, task, or file).

---

## Table of Contents

1. [§1 Utility Words](#1-utility-words)
   - [§1.1 Memory Allocator](#11-memory-allocator)
   - [§1.2 Exception Handling](#12-exception-handling)
   - [§1.3 CRC Integration](#13-crc-integration)
   - [§1.4 Hardware Diagnostics](#14-hardware-diagnostics)
   - [§1.5 AES-256/128-GCM Encryption](#15-aes-256128-gcm-encryption)
   - [§1.6 SHA-3 Hashing](#16-sha-3-hashing)
   - [§1.6a SHA-256 Hashing](#16a-sha-256-hashing)
   - [§1.6b SHA-512 Hashing](#16b-sha-512-hashing)
   - [§1.6c Checked WOTS Chain](#16c-checked-wots-chain)
   - [§1.7 Unified Crypto Words](#17-unified-crypto-words)
   - [§1.8 X25519 ECDH](#18-x25519-ecdh)
   - [§1.9 HKDF Key Derivation](#19-hkdf-key-derivation)
   - [§1.10 Field ALU](#110-field-alu)
   - [§1.11 NTT Engine](#111-ntt-engine)
   - [§1.12 ML-KEM-512 (Kyber)](#112-ml-kem-512-kyber)
   - [§1.13 Hybrid PQ Key Exchange](#113-hybrid-pq-key-exchange)
   - [HBW Math RAM Allocator](#hbw-math-ram-allocator)
   - [§1.15 Userland Memory Isolation](#115-userland-memory-isolation)
2. [§2 Buffer Subsystem](#2-buffer-subsystem)
3. [§3 Tile-Aware Buffer Operations](#3-tile-aware-buffer-operations)
4. [§4 Kernel Registry](#4-kernel-registry)
5. [§5 Sample Kernels](#5-sample-kernels)
6. [§6 Pipeline Engine](#6-pipeline-engine)
7. [§7 Storage & Persistence](#7-storage--persistence)
8. [§7.5 File Abstraction](#75-file-abstraction)
9. [§7.6 MP64FS Filesystem](#76-mp64fs-filesystem)
   - [§7.6.1 Filesystem Encryption](#761-filesystem-encryption)
10. [§7.7 Documentation Browser](#77-documentation-browser)
11. [§7.8 Dictionary Search](#78-dictionary-search)
12. [§8 Scheduler & Tasks](#8-scheduler--tasks)
13. [§8.1 Multicore Dispatch](#81-multicore-dispatch)
14. [§8.2–§8.7 Queues, Affinity, Messaging, and Locks](#8287-queues-affinity-messaging-and-locks)
15. [§8.8–§8.9 Micro-Clusters and Cluster MPU](#8889-micro-clusters-and-cluster-mpu)
16. [§9 Interactive Screens (TUI)](#9-interactive-screens-tui)
17. [§10 Data Ports](#10-data-ports)
18. [§11–§12 Benchmarking & Dashboard](#1112-benchmarking--dashboard)
19. [§13 Help System](#13-help-system)
20. [§14 Startup](#14-startup)
21. [§15 Pipeline Bundles](#15-pipeline-bundles)
22. [§18 Ring Buffer Primitives](#18-ring-buffer-primitives)
23. [§19 Hash Table Primitives](#19-hash-table-primitives)
24. [§20 Module Registry](#20-module-registry)
25. [`networking.f` §16 Network Stack](#16-network-stack)
26. [`networking.f` §17 Socket API](#17-socket-api)

---

## §1 Utility Words

Small general-purpose helpers used throughout KDOS.

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `.R` | `( n width -- )` | Print number *n* right-justified in a field of *width* characters.  Currently a simplified implementation that drops the width and calls `.`. |
| `SAMESTR?` | `( addr1 addr2 maxlen -- flag )` | Compare two zero-padded byte strings up to *maxlen* bytes.  Returns `-1` if identical, `0` if they differ.  Uses the BIOS `COMPARE` word internally. |
| `PARSE-NAME` | `( "name" -- )` | Parse the next blank-delimited word.  Keep it whole in `PATHBUF`, which holds the 255 bytes a counted string can and the `t` a token form's name adds, copy its first 24 bytes, one past the 23 an MP64FS name holds, into `NAMEBUF` for MP64FS component lookup, so a longer name matches no entry, and set `PN-LEN` to that clamped component length. |
| `NEEDS` | `( n -- )` | Stack safety guard — aborts with an error message if the data stack currently has fewer than *n* items.  Useful at the start of words that need a specific number of arguments. |
| `ASSERT` | `( flag -- )` | Abort with "Assertion failed" if the flag is false (zero).  Useful in tests and sanity checks. |
| `.DEPTH` | `( -- )` | Print the current stack depth in brackets, e.g., `[3 deep]`.  Handy for debugging stack issues. |
| `DEFER` | `( "name" -- )` | Create a deferred word whose action can be changed at run-time.  Defaults to `ABORT`.  Set the action with `IS`. |
| `IS` | `( xt "name" -- )` | Set the action of a deferred word.  E.g. `' my-open IS OPEN`. |

**Variables:** `NAMEBUF` (component scratch: 24 bytes and a NUL), `PATHBUF` (264-byte
path scratch: a path of up to 256 bytes and a NUL), `PN-LEN` (clamped
`NAMEBUF` length).  Path resolution holds each directory component to 24
bytes, one past the 23 an MP64FS name may take, so a longer component
names no directory and is reported as not found.

**Example:**
```forth
3 NEEDS          \ aborts if fewer than 3 items on stack
PARSE-NAME cat   \ copies "cat" into NAMEBUF, PN-LEN = 3
```

---

### §1.1 Memory Allocator

`ALLOCATE` is region-aware: it uses the XMEM free-list/bump allocator when
external memory is present and falls back to the Bank 0 first-fit heap when it
is not.  XMEM allocations carry an 8-byte size prefix.  Bank 0 blocks carry a
24-byte allocator header and are 8-byte aligned with a 16-byte minimum payload.
Use the `DMA-*` variants when storage must reside in Bank 0 regardless of XMEM
availability.  Allocation and mutation are core-0-only.

`HEAP-SETUP` tile-aligns the system dictionary and begins the Bank 0 heap after
the 32 KiB `LATE-DICT-RESERVE`, leaving room for late system-mode modules.

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `ALLOCATE` | `( u -- addr ior )` | Allocate a strictly positive *u* bytes from XMEM when available, otherwise Bank 0. Returns address and 0 on success, or 0 and -1 for zero, negative, unrepresentable, or unavailable sizes. |
| `FREE` | `( addr -- )` | Route by address and free a block returned by `ALLOCATE`.  Bank 0 frees coalesce adjacent blocks; XMEM frees return blocks to its reusable free-list. |
| `RESIZE` | `( addr u -- addr' ior )` | Resize an allocated block.  May move data.  Returns 0 on success. |
| `DMA-ALLOCATE` | `( u -- addr ior )` | Allocate explicitly from the Bank 0 heap, even when XMEM is present. |
| `DMA-FREE` | `( addr -- )` | Free a block returned by `DMA-ALLOCATE`. |
| `DMA-RESIZE` | `( addr u -- addr' ior )` | Resize a Bank 0 heap block. |
| `HEAP-SETUP` | `( -- )` | Initialize the Bank 0 heap (called automatically on its first allocation). |
| `LATE-DICT-RESERVE` | `( -- u )` | Constant: 32 KiB kept between the tile-aligned cold system dictionary and `HEAP-BASE` for late Bank 0 compilation. |
| `HEAP-FREE-BYTES` | `( -- n )` | Return total free bytes in the Bank 0 heap. |
| `.HEAP` | `( -- )` | Print Bank 0 heap statistics: total, free, largest block. |
| `MEM-SIZE` | `( -- n )` | Return total RAM in bytes (from SysInfo MMIO). |

> **Open `RESIZE` failure-address discrepancy.** The private Bank 0 source
> contract says a failed resize returns the original address with a nonzero
> `ior`, and the allocation/OOM failure path does. Its current early rejection
> of a zero, negative, or unroundable size instead returns `0 -1` while leaving
> the original allocation live. `RESIZE` and `DMA-RESIZE` inherit that split
> behavior. This note records the mismatch without deciding which result is the
> intended public contract; callers must treat the address as undefined when
> `ior` is nonzero until the source, reference, and tests are resolved together.

---

### §1.2 Exception Handling

ANS Forth CATCH/THROW mechanism for structured error handling. `HANDLER`
selects an exception-chain head for the complete execution context: core 0
uses the current BIOS `TASK-ID`, while physical worker cores use `COREID`.
Foreground, background-slot, and worker catches can therefore remain live
independently across `PAUSE`/`TASK-YIELD` and concurrent core execution. KDOS
also clears a background slot's exception-chain head whenever that slot is
stopped, replaced, or started again; an abandoned suspended `CATCH` frame can
therefore never be inherited by the next coroutine to use the slot.

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `CATCH` | `( xt -- exception# \| 0 )` | Execute *xt*; if it THROWs, return the exception number.  Returns 0 on normal completion. |
| `THROW` | `( n -- )` | If *n* is nonzero, unwind to the most recent CATCH frame and return *n*.  If *n* is 0, does nothing. |

A nonzero `THROW` in a context that holds no `CATCH` frame has nothing to
unwind to. It prints `uncaught THROW ` and the code, in decimal whatever
`BASE` holds, ends the line, and takes the BIOS `ABORT`, which clears both
stacks and returns to the prompt; `BASE` keeps its value.

`ABORT`, `ABORT"` and `QUIT` reset the return stack, and every `CATCH` frame
on it goes with it. All three end in BIOS `QUIT`, which runs the callback
KDOS installs with `QUIT-XT!`. That callback, `_KDOS-QUIT`, clears the chain
head of the context that was running, and on core 0 the foreground head as
well, because the stack `QUIT` resets there is the foreground's. After an
abort inside a `CATCH`, a `THROW` therefore finds no frame and is reported
as uncaught, and a machine fault reaches the BIOS report.

The callback changes nothing else about an abort outside the foreground.
The BIOS does not end a background task or a worker core's job that
aborts: `ABORT` resets that core's stack pointers and enters the prompt loop
from there. After a background task's abort the prompt answers on the
foreground's stack while `TASK-ID` still reports the task, also after
`TASK-STOP` has taken the task off the schedule.

KDOS installs `_KDOS-FAULT` with the BIOS `FAULT-XT!`, so machine faults are
exceptions too. An illegal instruction throws -21, an alignment fault -23,
a divide by zero -10, a data stack overflow -3, a data stack underflow -4,
and a return stack overflow -5 to the innermost `CATCH` of the faulting
context; `'` or `[']` of a name the dictionary does not hold throws -13 after
printing an undefined word's message. Return stack underflow (-6) returns
without throwing because every `CATCH` frame of that context has already been
popped, so the BIOS prints its one-line fault report and recovers. The BIOS
also records every stack fault per full core in the boot-arena table named by
the KDOS constant `STACK-FAULT-RECORD` (`STACK-FAULT-BASE`) before invoking
`_KDOS-FAULT`, so caught faults remain observable.
A checked load that hits a catchable fault returns `EVAL-S-THROW` with the code
in `EVAL-THROW`. Outside any `CATCH` the hook returns, and the BIOS prints its
one-line fault report and recovers the prompt or the worker core
([bios-forth.md](bios-forth.md#instruction-faults)).

---

### §1.3 CRC Integration

Convenience wrappers over the BIOS CRC ISA words. `CRC-BUF` feeds exact
buffer length: full 8-byte chunks use `CRC-FEED`, and a 0–7 byte tail uses
`CRC-FEED-BYTE` without zero padding. The result-producing wrappers use
`CRC-FINAL@`, so finalization and final-value capture are one shared-engine
operation.

Every status-bearing primitive is checked. KDOS throws the unchanged nonzero
BIOS status, allowing an enclosing `CATCH` to choose retry or error policy.
Normal wrapper signatures remain result-only. These wrappers cannot make an
unrelated exception transaction-safe: after successful `CRC-MODE!`, the owner
must still reach `CRC-FINAL@` because a trap or arbitrary `THROW` does not
release CRC state.

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `CRC-BUF` | `( addr len -- )` | Feed a buffer into the active CRC transaction, using 8-byte acceleration plus exact byte tails. |
| `CRC32-BUF` | `( addr len -- crc )` | Mode 0 CRC-32/BZIP2 tuple over a buffer. |
| `CRC32C-BUF` | `( addr len -- crc )` | Standard reflected CRC-32C using mode 5; throws UNSUPPORTED when `CRC_REFLECT_RAW` is unavailable. |
| `CRC64-BUF` | `( addr len -- crc )` | Mode 2 CRC-64/WE tuple over a buffer. |
| `CRC32-STR` | `( c-addr len -- crc )` | Readability alias for `CRC32-BUF`. |
| `.CRC32` | `( addr len -- )` | Print `CRC32-BUF` in hexadecimal while preserving the caller's numeric base. |

`CRC32-BUF` and `CRC64-BUF` are the MSB-first modes 0 and 2. `CRC32C-BUF` is
the LSB-first reflected mode 5. All use all-ones init and XOR-out. The exact
polynomials and `"123456789"` check values are specified in the
[ISA reference](isa-reference.md).

GPT verification uses reflected IEEE mode 4; `CRC32-BUF` remains the
non-reflected BZIP2 tuple and is not a compatible alias. Header checks own one
checked resident-buffer transaction. Entry-array checks seed each resident
sector with the prior raw state, use `CRC-RAW-FINAL@` to release before the
next disk read, and apply the IEEE XOR-out once after the final partial chunk.
Missing capability is partition `UNSUPPORTED` with raw BIOS cause 1; owner
contention is partition `BUSY` with raw cause 2. Neither case falls back to
software or disturbs a preexisting transaction.

The checkpoint-4 adoption and authoritative diagnostics are implemented and
qualified. Fresh native and BIOS artifacts reproduced exactly, the complete
serial RTL suite passed, and the approved Python regression completed with
3,425 passed and three conditional live-network skips. Akashic refactoring is
now a separate task that still requires a user-selected worktree.

---

### §1.4 Hardware Diagnostics

Live hardware status and self-test words. `CRC-DIAG?` feeds one qword and one
byte of `"123456789"` through the checked BIOS surface and requires modes
0/1/2/4/5/6 plus mode-5 raw finalization to match their canonical values.
Each acquired transaction is released on success or checked failure; a busy
acquisition leaves the caller's existing transaction unchanged.

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `CRC-DIAG?` | `( -- flag )` | Return true only when all six canonical finalized CRC vectors and the reflected raw vector pass. |
| `.CRC-DIAG` | `( -- )` | Run and print the checked CRC standard-vector result. |
| `.PERF` | `( -- )` | Print performance counters. |
| `.BIST-STATUS` | `( -- )` | Print the retained memory-BIST status without rerunning destructive BIST. |
| `.TILE-DIAG` | `( -- )` | Run the tile datapath self-test and print its result. |
| `.ICACHE` | `( -- )` | Print instruction-cache hit and miss counters. |
| `DIAG` | `( -- )` | Run `.PERF`, `.CRC-DIAG`, `.BIST-STATUS`, `.TILE-DIAG`, and `.ICACHE` in order. |

---

### §1.5 AES-256/128-GCM Encryption

High-level AES-GCM words built on the BIOS AES accelerator. Supports both
AES-256 (default) and AES-128 (via `AES-KEY-MODE!`).

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `AES-ENCRYPT` | `( key iv src dst len -- tag-addr )` | Encrypt a positive uint32 multiple of 16 bytes from *src* to *dst*. Returns the shared 16-byte GCM tag-buffer address. |
| `AES-DECRYPT` | `( key iv src dst len tag -- flag )` | Decrypt and verify a positive uint32 multiple of 16 bytes. Returns 0 if auth OK, -1 if auth failed. |
| `AES-ENCRYPT-BLK` | `( src dst -- )` | Process one 16-byte block (key/IV/CMD must already be set). |
| `AES-ENCRYPT-AEAD` | `( key iv aad aadlen src dst dlen -- tag-addr )` | AEAD encrypt in the current safe source domain: `aadlen` 1..16 and nonnegative uint32 `dlen`; partial data blocks are supported. |
| `AES-DECRYPT-AEAD` | `( key iv aad aadlen src dst dlen tag -- flag )` | AEAD decrypt + verify in the same current safe domain. |
| `.AES-STATUS` | `( -- )` | Print human-readable AES status. |

The bounds above describe the unchanged source as it exists, not a desired
fixed-capacity API. Plain zero/nonmultiple/high-cell lengths do not match the
32-bit engine length and can enter a nonterminating or incomplete loop.
The AEAD wrappers always submit exactly one AAD pad: zero AAD is misclassified,
while more than 16 bytes overruns that pad into live dictionary state and still
does not authenticate the full AAD. These are open KDOS source defects, not
simulator-imposed limits. Exact in-place buffers work; arbitrary overlap is not
qualified. Decryption also streams output before the final tag decision, so a
bad multi-block tag leaves earlier unauthenticated plaintext in the destination
and zeroes only the final block/tail. Callers must discard the entire output on
failure. `AES-TAG-BUF` is shared and overwritten by the next tag fetch.

---

### §1.6 SHA-3 Hashing

Checked SHA-3 and SHAKE convenience words built on the guarded BIOS Keccak
service. The qualified checkpoint-3 configuration reports
`CRYPTO_CAPS = 0xF`; bit 1 advertises this streaming interface, bit 2
advertises the inherited raw `KECCAK-F1600` BIOS word, and bit 3 independently
advertises the checked WOTS chain described below. All words below return the
first checked failure when required cleanup succeeds. A failed cleanup takes
precedence and retains the guard fail-closed.

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `SHA3` | `( addr len out -- status )` | Checked one-shot SHA3-256; begin, update, and fixed final publish 32 bytes on success. |
| `SHA3-512` | `( addr len out -- status )` | Checked one-shot SHA3-512; fixed final stages and publishes the complete 64-byte digest. |
| `SHAKE128` | `( addr len out outlen -- status )` | Checked one-shot SHAKE128; preflight the complete output, read it in chunks of at most 32 bytes, and clear on every handled terminal path. |
| `SHAKE256` | `( addr len out outlen -- status )` | Checked one-shot SHAKE256 with the same staged BIOS-read and cleanup rules. |
| `SHAKE-STREAM` | `( addr blocks -- status )` | From an already-finalized checked SHAKE transaction, validate owner/phase, preflight the complete overflow-safe `blocks*32` span, read 32-byte chunks, and then clear; a negative count returns RANGE and clears. |

The common constants `CRYPTO-OK`, `CRYPTO-UNSUPPORTED`, `CRYPTO-STATE`,
`CRYPTO-RANGE`, `CRYPTO-PROTECTED`, `CRYPTO-TIMEOUT`, and
`CRYPTO-HARDWARE` name statuses 0 through 6. The BIOS hardware window is 64
bytes, while each `SHAKE-READ` used by KDOS requests no more than 32 bytes.
Fixed-output hashing uses `SHA3-FINAL`; SHAKE uses `SHAKE-FINAL` and must end
with `SHA3-CLEAR`.

KDOS inherits `KECCAK-F1600 ( state-200 -- status )` directly from BIOS. The
200-byte image is 25 little-endian lanes in `x + 5*y` order:
`memory[8*(x+5*y)+b] = state[x+5*y][8*b +: 8]`. The operation is an in-place
raw 24-round permutation only: it does not absorb, pad, apply a domain
separator, squeeze, or reverse bytes, and a failure leaves the image
unchanged.

The hosted simulator qualification through `kdos.f` line 1225 uses the
derivative `CRYPTO_CAPS = 0x7` profile: reflected/raw CRC, checked SHA3/SHAKE,
and raw Keccak are present, while WOTS bit 3 remains clear. This is distinct
from the production checkpoint-3 `0xF` profile above. All checked input,
output, and raw-state spans use `CALLER-SPAN-STATUS` before transfer. A
nonempty Bank-0 span must lie between the static/dictionary protection floor
and the calling context's future result-cell boundary; other caller-managed
memory must fit wholly in one advertised external, HBW, or VRAM region. The
shared transaction is owned by the BIOS `(COREID,TASK-ID)` identity until its
terminal clear. Passing the span check establishes geometry and protection,
not allocation ownership or safe aliasing.

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `.SHA3-STATUS` | `( -- )` | Print the low two status bits as idle, busy, done, or error. |
| `.SHA3` | `( addr len -- )` | Print each input byte as two uppercase hexadecimal digits, with no separator. |
| `RANDOM32` | `( -- u )` | Mask the low 32 bits of BIOS `RANDOM`. |
| `RANDOM16` | `( -- u )` | Mask the low 16 bits of BIOS `RANDOM`. |
| `RAND-RANGE` | `( max -- n )` | Apply signed `MOD` and `ABS` to one BIOS `RANDOM` value; valid only for a positive signed maximum. |

`.SHA3` uses `0 DO`, not `?DO`. Its qualified domain therefore requires a
positive, nonwrapping readable length. A zero or negative length can enter a
wrapping/nonterminating loop rather than print an empty string. `RAND-RANGE`
faults when `max` is zero, has no useful range contract for a negative
maximum, and is generally modulo-biased because it performs no rejection
sampling. It must not be treated as a uniform bounded sampler.

The hosted TRNG stream used by these random helpers is deterministic from an
explicit injected seed and guest read/seed schedule. It is test replay input,
not hardware or cryptographically secure randomness. Its synchronous SHA
service likewise proves terminal values and state, not an observable BUSY
interval or hardware timing. The hosted nonclaims and the current
native-executable/RTL SHA error-priority discrepancies are recorded in the
[simulator contract](simulator-contract.md#6-platform-services).

---

### §1.6a SHA-256 Hashing

SHA-256 (SHA-2) convenience words built on the BIOS SHA-256 hardware
accelerator.  Used by the TLS 1.3 cipher suite 0x1301
(TLS_AES_128_GCM_SHA256) and HKDF-SHA256 key derivation.

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `SHA256-INIT` | `( -- status )` | Initialize this core's checked streaming SHA-256 context. |
| `SHA256-UPDATE` | `( addr len -- status )` | Preflight and absorb a complete physical-memory span. |
| `SHA256-FINAL` | `( out -- status )` | On success publish 32 digest bytes; erase the complete context on every path. |
| `SHA256-CLEAR` | `( -- status )` | Idempotently abort, release, zeroize buffered/staged/visible state, and return 0. |
| `SHA2-SPAN-STATUS` | `( addr len -- status )` | Pure pre-`INIT` check for one physical window and either SHA-2 context arena; returns only 0, 2, or 3. |
| `SHA256` | `( addr len out -- status )` | Checked one-shot SHA-256; returns the first BIOS failure unchanged. |
| `HMAC-SHA256` | `( key-addr key-len msg-addr msg-len out-addr -- status )` | Checked HMAC-SHA256; hashes long keys and shares only its private no-lock core with HKDF-SHA256. |

Streaming state is core-local. `INIT` and `FINAL`/`CLEAR` must execute on the
same core. `SHA256-OK`, `SHA256-STATE`, `SHA256-RANGE`,
`SHA256-CONTEXT-ALIAS`, and `SHA256-LENGTH-OVERFLOW` name status values
0 through 4. UPDATE/FINAL reject the union of the SHA-256 and SHA-512
all-core context arenas. Every failure aborts and wipes; a failed `FINAL` does not
publish to a non-context destination. HMAC and HKDF return the first such
failure without dropping it.

### §1.6b SHA-512 Hashing

KDOS exposes the scoped BIOS streaming ABI directly and adds a one-shot
`SHA512` wrapper. The BIOS owns a private context per core; SHA-512's use of
R16–R19 and ACC0–ACC3 is confined to short interrupt-masked engine windows,
and the caller's prior register/TSRC0 transaction is restored afterward.

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `SHA512-INIT` | `( -- status )` | Initialize this core's streaming SHA-512 context. |
| `SHA512-UPDATE` | `( addr len -- status )` | Preflight and absorb a physical-memory span; arbitrary splits and 128-byte boundaries are supported. |
| `SHA512-FINAL` | `( out -- status )` | On success publish 64 digest bytes; erase the complete context on every path. |
| `SHA512-CLEAR` | `( -- status )` | Idempotently abort, release, zeroize saved/staged/buffered/visible state, and return 0. |
| `SHA384-INIT` | `( -- status )` | Initialize this core's SHA-512 context for SHA-384, which `SHA512-UPDATE` and `SHA512-CLEAR` then serve. |
| `SHA384-FINAL` | `( out -- status )` | As `SHA512-FINAL` for a `SHA384-INIT` transaction, publishing 48 digest bytes. |
| `SHA512` | `( addr len out -- status )` | One-shot wrapper; stops at the first failure without losing its status. |

Streaming state is core-local. `INIT` and `FINAL`/`CLEAR` must execute on the
same core. Checked statuses are exposed both numerically and as
`SHA512-OK`, `SHA512-STATE`, `SHA512-RANGE`, `SHA512-CONTEXT-ALIAS`, and
`SHA512-LENGTH-OVERFLOW`. UPDATE/FINAL use the same union-of-SHA-2-arenas
decision as `SHA2-SPAN-STATUS`. They also require an exact active marker,
offset below 128, byte-aligned low length, and matching low-length
modulo-128 position before an empty UPDATE or destination preflight. Every
failure aborts and wipes; a failed `FINAL` does not publish a digest to a
non-context destination.

The hosted simulator's exact contiguous qualification through `kdos.f` line
1278 includes both one-shot wrappers and all ten status constants. Its
runtime-local service is per architectural core, uses no SHA-3 owner or
spinlock, has no MMIO aperture, and requires no `CRYPTO_CAPS` bit. `HASH`
continues to mean the SHA3-256 wrapper; `SHA256` and `SHA512` are distinct
SHA-2 transactions.

Hosted `SHA2-SPAN-STATUS` follows physical geometry rather than the stricter
caller-managed policy: address zero and static Bank-0 data are admissible when
the nonempty span fits in that region, while wrap, MMIO, unmapped, and
cross-region spans return RANGE. Native context arenas return CONTEXT-ALIAS.
The hosted contexts live outside guest memory, so an ordinary hosted span
cannot alias them unless a composition explicitly maps private arena ranges.
Every nonzero `UPDATE` or `FINAL` result logically clears the selected
context, and finalization stages the complete big-endian digest before
publication.

Hosted logical cleanup clears its explicit metadata/stage and releases its
incremental host hash object; it does not claim physical erasure inside the
host crypto library. It also supplies no EXT.CRYPTO, cycle, interrupt,
arbitration, constant-time, RTL, or hardware evidence. The current
working-native/current-RTL instruction-path discrepancy is recorded in the
[simulator contract](simulator-contract.md#6-platform-services).

---

### §1.6c Checked WOTS Chain

KDOS inherits the qualified production BIOS entry directly. The checked-in
checkpoint-3 configuration advertises bit 3. A derivative backend that keeps
the bit clear leaves the word discoverable, but it returns `UNSUPPORTED`
before argument or device access:

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `WOTS-CHAIN` | `( context-64 start steps dst-16 -- status )` | Run one checked 0..15-step chain using the read-only Bank 0 DMA requester and shared Keccak service. |

`context-64` is exactly `PK.seed[16] || ADRS[32] || node[16]` and must be a
complete nonwrapping readable Bank 0 span. `dst-16` follows the ordinary
caller-writable-span policy and may overlap the context. The word checks
WOTS capability before all arguments, validates widened start/step geometry,
derives bounded request and clear waits from `NUM_BUS_PORTS`, and holds crypto
guard 8 without yielding. Zero steps still reads all 64 context bytes and
returns the input node without claiming Keccak.

On success BIOS stages all 16 result bytes, proves hardware CLEAR reached
IDLE, then copies those bytes to the caller. This is ordered staged
publication through ordinary stores, not one atomic 16-byte memory write.
Every checked failure leaves all destination bytes unchanged. If CLEAR itself
times out, BIOS returns TIMEOUT but retains the software owner and guard
fail-closed until machine reset. The common checked statuses are 0 OK, 1
UNSUPPORTED, 2 STATE/OWNER, 3 RANGE, 4 PROTECTED, 5 TIMEOUT, and 6
HARDWARE/PROTOCOL.

Checkpoint 3 delivered this BIOS primitive after the full qualification gate
enabled capability bit 3; it did not itself authorize Akashic adoption. The
KDOS GPT hardware CRC replacement, diagnostics, fresh artifacts, ordered
focused qualification, full serial RTL sweep, and approved Python regression
are now complete at checkpoint 4. Akashic CRC, raw-Keccak, and WOTS
refactoring remains a separately authorized, user-selected-worktree task.

---

### §1.7 Unified Crypto Words

High-level crypto API combining AES and SHA3.

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `HASH` | `( addr len out -- status )` | Checked alias for SHA3-256. |
| `HMAC` | `( key klen msg mlen out -- status )` | Checked HMAC-SHA3-256. Uses ipad/opad (XOR 0x36/0x5C), block size 136, hashes long keys, and returns the first SHA3 failure. |
| `ENCRYPT` | `( key iv src dst len -- tag-addr )` | AES-256-GCM encrypt (alias for AES-ENCRYPT). |
| `DECRYPT` | `( key iv src dst len tag -- flag )` | AES-256-GCM decrypt (alias for AES-DECRYPT). |
| `VERIFY` | `( addr1 addr2 len -- flag )` | Constant-time comparison.  Returns 0 if equal, -1 if different. |

The hosted simulator's exact contiguous qualification through `kdos.f` line
1440 executes this complete section unchanged. Its runtime-local 16-lock bank
supplies the nonblocking, physical-core-owned `SPIN@`/`SPIN!` contract needed
by lock 9. HMAC-SHA3-256 uses the 136-byte SHA3-256 rate, hashes keys longer
than 136 bytes, propagates the first checked SHA3 status, stages its final
32-byte publication through `SHA3-FINAL`, and wipes its 392 bytes of pads,
intermediate key/digest storage, and metadata before ordinary release.
`ENCRYPT` and `DECRYPT` remain source aliases to the already admitted AES
words. `VERIFY` visits the complete requested byte count and returns the
documented flag for a positive, nonwrapping length; hosted execution makes no
constant-time or side-channel claim. The unchanged word uses `0 DO`, not
`?DO`, so a zero length enters a wrapping loop rather than representing an
empty comparison and can fault on its first byte access. That source defect is
recorded rather than repaired in simulator-only code.

---

### §1.8 X25519 ECDH

Elliptic Curve Diffie-Hellman key exchange (RFC 7748) using the Field ALU
X25519 operation. All scalar, point, and result values are 32-byte
little-endian byte strings.

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `X25519` | `( scalar point result -- )` | Clamp the scalar inside the operation and compute `result = scalar × point`. |
| `X25519-KEYGEN` | `( -- )` | Fill `X25519-PRIV` with 32 `RANDOM8` bytes and compute `X25519-PUB` against the base point. |
| `X25519-DH` | `( their-pub -- )` | Compute `X25519-SHARED = X25519-PRIV × their-pub`. |

The four 32-byte source buffers are `X25519-PRIV`, `X25519-PUB`,
`X25519-SHARED`, and the fixed `X25519-BASE = 09 00...00`. The stored private
bytes remain unclamped; clamping occurs only while `X25519` executes. These
global buffers are cooperative KDOS scratch, are not task/core-isolated, and
are not wiped by this section. The raw BIOS path has no checked status,
capability gate, lock, or low-order/all-zero-secret rejection; TLS applies its
separate all-zero policy where required.

The hosted simulator's exact unchanged qualification through `kdos.f` line
1490 executes these seven definitions over the six ordinary BIOS primitives,
not a host-side replacement for `X25519`, `X25519-KEYGEN`, or `X25519-DH`.
Inputs are consumed before the result is stored, so the result may alias the
scalar or point. Hosted deterministic `RANDOM8` makes key generation
reproducible for tests and is explicitly not cryptographically secure entropy.

The former table entries `X25519-CLAMP` and `X25519-PUBKEY` do not exist in
the checked-in KDOS source or BIOS dictionary. They were stale documentation,
not compatibility aliases.

---

### §1.9 HKDF Key Derivation

HMAC-based Key Derivation Function (RFC 5869).  Two families: SHA3-HMAC
(for cipher suite 0xFF01) and SHA-256 HMAC (for cipher suite 0x1301).

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `HKDF-EXTRACT` | `( salt slen ikm ilen out -- status )` | Checked SHA3-HMAC extract: PRK = HMAC(salt, IKM), with a 32-byte output; returns the HMAC status unchanged. |
| `HKDF-EXPAND` | `( prk info ilen len out -- status )` | Checked SHA3-HMAC expand: T(0) is empty, T(i) = HMAC(PRK, T(i−1) \|\| info \|\| i), and OKM concatenates T blocks up to 255×32 bytes. |
| `HKDF-SHA256-EXTRACT` | `( salt slen ikm ilen out -- status )` | Checked extract (SHA-256): PRK = HMAC-SHA256(salt, IKM). 32-byte output on success. |
| `HKDF-SHA256-EXPAND` | `( prk info ilen len out -- status )` | Checked SHA-256 expand with the same chained T(i−1) \|\| info \|\| i construction, up to 255×32 bytes; returns the first hash failure. |

`HMAC`, `HMAC-SHA256`, and both HKDF families serialize their shared KDOS
scratch with one nonblocking attempt on reserved hardware spinlock 9. Busy
returns `CRYPTO-STATE` for the SHA3 family or `SHA256-STATE` for the SHA-256
family. SHA3 capability absence is checked first and therefore still returns
`CRYPTO-UNSUPPORTED` even when lock 9 is busy. The lock is held through all
private no-lock HMAC stages and through zeroization of pads, normalized keys,
intermediate digests, HKDF state, and pointer/length metadata. These wrappers
do not yield; lock 9 serializes every full and microcore, and SHA3 calls use the
fixed lock order 9 then the BIOS-managed crypto lock 8. Applications must not
acquire lock 9 around these words or call them while retaining an active
`SHA3-BEGIN`/SHAKE or `SHA256-INIT` transaction. An unexpected Forth `THROW`
from a private HMAC/HKDF stage is caught at the lock-9 boundary. The selected
checked-hash transaction is aborted before the complete family scratch is wiped; after a
successful abort, lock 9 is released and the exact exception is rethrown. If
the lower abort fails, its cleanup status takes precedence and lock 9 remains
held after the family scratch is wiped. That retention excludes other cores,
but the hardware bank's depthless same-core reacquisition means it is not
fully fail-closed against a later task on the retaining core; the open design
choice is recorded in the
[crypto interface contract](crypto-interface-contract.md#portable-crypto-guard).
This boundary contains Forth exceptions, not architectural traps, and does
not by itself release an outer owner such as the networking module's TLS lock
10.

Capability-absent and busy-lock exits occur before the guard, so they consume
their public arguments but do not run checked-hash abort or wipe preexisting
private scratch. The cleanup and release contract applies only after lock 9
was acquired.

The null-salt convention is selected solely by `slen=0`; the salt pointer is
then ignored and 32 zero bytes are used. This is narrower than the source
comment saying "salt is 0 / slen=0." With a nonzero length, address zero is an
ordinary supplied pointer: SHA3 HKDF rejects it under the caller-managed-span
policy with `CRYPTO-RANGE`, while SHA-256 HKDF admits physical Bank 0 address
zero when that span is otherwise valid and hashes those bytes. This is a
documented source-comment/implementation discrepancy, not a decision that
either pointer-zero behavior should become the public convention.

HKDF expansion preflights the complete output and info spans plus its fixed
32-byte PRK, then publishes one successful 32-byte-or-smaller block at a time.
If a later checked hash operation fails, the word returns that first failure
and leaves the already-completed output prefix in place. No unrelated
8,160-byte staging arena is imposed. Multi-window SHAKE wrappers have the same
per-chunk publication rule, with each BIOS `SHAKE-READ` itself all-or-nothing.

An HKDF expansion destination may not overlap its fixed 32-byte PRK or its
nonempty info span, because both inputs are reread for each output block. Such
an alias returns `CRYPTO-RANGE` for SHA3 HKDF or `SHA256-RANGE` for SHA-256
HKDF before publishing output.

The named HMAC/HKDF pads, intermediate buffers, normalized keys, counters, and
metadata are private KDOS implementation storage. Application key, message,
salt, IKM, info, PRK, and destination spans must not alias them.

The hosted simulator executes these definitions from the exact unchanged
`kdos.f` block at lines 1644 through 2052. That source block begins with the
hybrid-exchange scratch, then defines both complete HKDF families and
`HMAC-SHA256`, and finally publishes the three hybrid words. All 59 definitions
are ordinary source definitions; none is replaced by a hosted whole-word
implementation.

---

### §1.10 Field ALU

The unchanged `kdos.f` section at lines 1492–1524 exposes the general
multi-prime Field ABI. It defines `PRIME-25519`, `PRIME-SECP`, `PRIME-P256`,
and `PRIME-CUSTOM`, plus four zero-initialized 32-byte scratch buffers `_FA`,
`_FB`, `_FR`, and `_FRH`. It does not define the formerly documented `F+`,
`F-`, or `F*` aliases.

All raw BIOS arguments below are addresses. Values are 32-byte little-endian
integers, and raw 512-bit results use distinct low/high buffers.

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `GF-A!` | `( a-addr -- )` | Load ACC0–ACC3 from four ascending qwords. |
| `GF-R@` | `( r-addr -- )` | Store ACC0–ACC3 as four ascending qwords. |
| `GF-PRIME` | `( selector -- )` | Select Curve25519, secp256k1, P-256, or custom by the low two bits. |
| `LOAD-PRIME` | `( p-addr pinv-addr -- )` | Latch custom prime and Montgomery inverse without selecting custom mode. |
| `FADD` | `( a-addr b-addr r-addr -- )` | (a + b) mod p for canonical field inputs. |
| `FSUB` | `( a-addr b-addr r-addr -- )` | (a − b) mod p for canonical field inputs. |
| `FMUL` | `( a-addr b-addr r-addr -- )` | (a · b) mod p. |
| `FSQR` | `( a-addr r-addr -- )` | a² mod p. |
| `FINV` | `( a-addr r-addr -- )` | a^(p−2) mod p (Fermat exponentiation). |
| `FPOW` | `( a-addr e-addr r-addr -- )` | a^e mod p (ordinary modular exponentiation). |
| `FMUL-RAW` | `( a-addr b-addr rlo-addr rhi-addr -- )` | Raw 256×256 product in two 32-byte outputs. |
| `FCMOV` | `( a-addr cond-addr -- )` | Replace ACC if `cond-addr C@` is nonzero; read `a` even when false. |
| `FCEQ` | `( a-addr b-addr r-addr -- )` | Store exact 256-bit equality as 1 or 0. |
| `FMAC` | `( a-addr b-addr r-addr -- )` | Add retained previous-low to the selected product. |
| `FMUL-ADD-RAW` | `( a-addr b-addr rlo-addr rhi-addr -- )` | Add the product to retained previous-low/high modulo `2^512`. |

ACC, operand/result addresses, prime configuration, and previous results are
physical-core state, not task-owned state. `FMUL`/`FSQR` use Montgomery REDC
only in custom mode with a nonzero latched inverse; `FINV` and `FPOW` always
use ordinary residues. Portable arithmetic assumes canonical inputs and a
valid prime/custom tuple. The exact qword fault/publication order and known
noncanonical, native raw-carry, reset, and RTL-integration discrepancies are
recorded in the [BIOS reference](bios-forth.md#field-alu--multi-prime-arithmetic-15-raw-words)
and [simulator contract](simulator-contract.md#6-platform-services).

The hosted simulator executes this exact source block after unchanged X25519,
advancing the contiguous KDOS frontier through line 1524. The adjacent NTT
slice now continues that same frontier through line 1593.

---

### §1.11 NTT Engine

Generic 256-point Number Theoretic Transform exposed through the existing
PQ-oriented names. Its cyclic, non-standardized identity is fixed below.

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `NTT-SETQ` | `( q -- )` | Set the NTT modulus (3329 for ML-KEM, 8380417 for ML-DSA). |
| `NTT-IDX!` | `( idx -- )` | Set the retained raw 16-bit coefficient index. |
| `NTT-LOAD` | `( addr buf -- )` | Load 256 uint32-LE coefficients. *buf*: 0 = poly A, every nonzero value = poly B. |
| `NTT-STORE` | `( addr -- )` | Store 256 result coefficients to memory. |
| `NTT-FWD` | `( -- )` | Forward NTT (time → frequency domain). |
| `NTT-INV` | `( -- )` | Inverse NTT (frequency → time domain). |
| `NTT-PMUL` | `( -- )` | Pointwise multiply A × B mod q. |
| `NTT-PADD` | `( -- )` | Pointwise add (A + B) mod q. |
| `NTT-STATUS@` | `( -- n )` | Read NTT status (0 = idle, 1 = busy, 2 = done). |
| `NTT-WAIT` | `( -- )` | Poll until NTT operation completes. |
| `NTT-POLYMUL` | `( a b r -- )` | Full polynomial multiply: r = a · b via forward NTT, pointwise multiply, inverse NTT. |
| `.NTT-STATUS` | `( -- )` | Print human-readable NTT status. |

Exact current lines 1526 through 1593 contain 68 LF records and 2,784 bytes,
with SHA-256
`95769988473110183b3b2adcc90a2eb3bdd812100ab1702f8686d573af1f4194`
and Git blob `d4f2ce38b6818520b0227f5a2f8c69aef3c408b6`. They define `Q-KYBER`,
`Q-DILITHIUM`, the two selectors, two 1024-byte global scratch buffers,
`NTT-POLYMUL`, and `.NTT-STATUS`. The raw engine and scratch buffers are shared cooperative state
with no lock or task owner. Ordinary input/output aliasing is safe after each
input load, but a caller must not alias `_NTT-TMP-A` or `_NTT-TMP-B`, and
concurrent `NTT-POLYMUL` calls are unsafe.

Despite the section's PQ labels, this primitive computes ordinary cyclic
convolution modulo `x^256-1`; it is not the specialized negacyclic
multiplication used by ML-KEM or ML-DSA. Current executable and RTL NTT paths
also disagree on register layout, transfer width, roots, configurable-q
behavior, and latency. See the
[BIOS reference](bios-forth.md#ntt-engine-10-raw-words) for the pinned
discrepancy rather than treating either backend as interchangeable evidence.

The hosted contiguous frontier continues through the complete adjacent
ML-KEM block at line 1642.

---

### §1.12 ML-KEM-512 (Kyber)

Lattice-based key encapsulation using the executable Python KEM device's
ML-KEM-specific value path. It does not use the generic cyclic NTT service.

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `KYBER-KEYGEN` | `( seed pk sk -- )` | Generate ML-KEM-512 keypair.  *seed*: 64 bytes, *pk*: 800 bytes, *sk*: 1632 bytes. |
| `KYBER-ENCAPS` | `( pk coin ct ss -- )` | Encapsulate with 32 caller-provided random bytes: produce ciphertext (768 bytes) and shared secret (32 bytes). |
| `KYBER-DECAPS` | `( ct sk ss -- )` | Decapsulate: recover shared secret from ciphertext using the secret key. |
| `KEM-STATUS@` | `( -- n )` | Read KEM accelerator status. |

Exact current lines 1595 through 1642 contain 48 LF records and 1,510 bytes,
with SHA-256
`58fab7b6c7a7e722ca1d3bddf77046e700ed196084c0fa1a69608222b800f824`
and Git blob `5e74d7b947598492bc8ddc82a646687eb0eeaddb`. They define the five KEM buffer IDs and
sizes, the three wrappers, and `.KEM-STATUS` over the seven raw BIOS words
`KEM-SEL!`, `KEM-LOAD`, `KEM-STORE`, `KEM-KEYGEN`, `KEM-ENCAPS`,
`KEM-DECAPS`, and `KEM-STATUS@`. The wrappers fully load every input before
storing outputs, so ordinary input/output aliases are safe. If PK and SK
outputs exactly overlap, the later SK store wins; if CT and SS overlap, the
result is `SS || CT[32:]`.

The service owns five shared retained buffers plus one selector, byte index,
and status with no owner, lock, rollback, or automatic wipe. Commands complete
synchronously and retain status 2. Short loads retain old suffixes, indices
pin at capacity, excess stores write zero, and byte-transfer faults preserve
the executable read-before-write order. `KEM-SEED-SIZE` is 64, matching the
complete `d || z` input literal-loaded and consumed by `KYBER-KEYGEN`.
Encapsulation continues to consume its first 32 bytes as coins; the former
32-byte key-generation constant was an API defect.

Generated/well-formed-key deterministic vectors were independently matched to
OpenSSL 3.5.2 ML-KEM-512. The implementation is not FIPS-certified,
constant-time, a hostile-key validator, or a protected host-secret boundary.
Its fixed 840-byte SHAKE sampling prefix also leaves a theoretical rare
capacity case. Current RTL has an incompatible register/timing contract and a
non-cryptographic deterministic stub; the hosted slice qualifies neither RTL
nor direct MMIO. The contiguous hosted frontier now continues through the
adjacent hybrid/HKDF block at line 2052.

---

### §1.13 Hybrid PQ Key Exchange

Combined X25519 + ML-KEM-512 key exchange.  Both shared secrets are
concatenated and passed through HKDF-Extract + HKDF-Expand to derive
a single 32-byte hybrid shared secret.

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `PQ-EXCHANGE-INIT` | `( peer-x25519 peer-pk ct ss -- status )` | Initiator side: X25519 ECDH + ML-KEM encapsulation, followed by checked hybrid-key derivation. |
| `PQ-EXCHANGE-RESP` | `( peer-x25519 ct sk ss -- status )` | Responder side: X25519 ECDH + ML-KEM decapsulation, followed by checked hybrid-key derivation. |
| `PQ-DERIVE` | `( out -- status )` | Derive the 32-byte hybrid key from the internal concatenated X25519 and ML-KEM secrets, propagating checked HKDF status. |

INIT and RESP first populate `_PQ-CAT` as `_PQ-SS-X || _PQ-SS-K`.
`PQ-DERIVE` assumes that 64-byte concatenation is already present, performs
SHA3-HMAC HKDF-Extract with the 32-zero-byte empty-salt convention, and expands
32 bytes with the literal 9-byte info string `pq-hybrid`.
`PQ-EXCHANGE-INIT` first performs X25519,
consumes 32 `RANDOM8` bytes into `_PQ-COIN`, publishes the ML-KEM ciphertext,
and only then derives the final key. `PQ-EXCHANGE-RESP` likewise completes
X25519 and ML-KEM decapsulation before derivation. Their returned status is
only the checked HKDF status; the raw X25519 and KEM stages have no checked
result to propagate.

The exchange has no outer owner or transaction. It uses the global
`X25519-PRIV` plus `_PQ-SS-X`, `_PQ-SS-K`, `_PQ-CAT`, `_PQ-PRK`, and
`_PQ-COIN`; those secret-bearing buffers are shared across callers and are not
wiped. Spinlock 9 covers only each HKDF call and its HMAC/HKDF scratch cleanup.
Concurrent exchanges can therefore interleave the X25519, KEM, PQ-scratch,
extract, and expand stages; each individual HKDF call excludes peer cores,
subject to the depthless same-core reacquisition caveat above.

Failure is correspondingly nontransactional. If extract cannot acquire lock
9, an initiator has already consumed entropy and published its ML-KEM
ciphertext, while `_PQ-SS-X`, `_PQ-SS-K`, `_PQ-CAT`, and `_PQ-COIN` have
changed; `_PQ-PRK` and the requested final-key output remain unchanged. If
extract succeeds but expand later contends or fails, `_PQ-PRK` has also been
published while the final-key output remains unchanged. A responder has
likewise completed its raw stages before either derivation failure. Initiator
callers must keep ciphertext and final-key output disjoint when both values
must survive, because the later key publication may overwrite an overlapping
ciphertext prefix. Ordinary external inputs are
consumed before final output, but callers must not alias the private PQ or
HMAC/HKDF scratch.

The hosted `RANDOM8` stream is deterministic development entropy. The source
does not reject an all-zero X25519 result, and the raw ML-KEM service is not a
hostile-key validator. This construction is therefore qualified as the exact
KDOS application composition and its byte values, lifecycle, and failures—not
as a standardized hybrid KEM, a security proof, constant-time execution, or a
protected secret boundary. Exact unchanged lines 1644 through 2052 advance the
contiguous hosted frontier to the blank line immediately before the now-admitted
HBW allocator section.

---

### HBW Math RAM Allocator

The source repeats the `§1.12` section number for this block even though it
follows §1.13; that numbering discrepancy is retained rather than silently
renumbering the executable source. The allocator reads its geometry through
the BIOS words `HBW-BASE` and `HBW-SIZE` and owns only two ordinary dictionary
variables:

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `HBW-BASE` | `( -- addr )` | BIOS word reading the bound SysInfo HBW base qword. |
| `HBW-SIZE` | `( -- u )` | BIOS word reading the bound SysInfo HBW size qword. |
| `HBW-HERE` | `( -- a-addr )` | Variable containing the shared next-allocation pointer. |
| `HBW-LIMIT` | `( -- a-addr )` | Variable containing the shared exclusive limit. |
| `HBW-INIT` | `( -- )` | Reload `HBW-HERE` and `HBW-LIMIT` from current SysInfo geometry. |
| `HBW-ALLOT` | `( u -- addr )` | Return the old pointer and advance exactly `u`; absence emits `HBW unavailable`, and ordinary overflow emits `HBW overflow`; either aborts before changing the pointer. |
| `HBW-ALLOT?` | `( u -- addr ior )` | Checked counterpart returning `(0,-1)` on absence or ordinary overflow with the pointer unchanged. |
| `HBW-TALIGN` | `( -- )` | Round `HBW-HERE` upward to a 64-byte boundary without allocating or checking the limit. |
| `HBW-RESET` | `( -- )` | Reset the shared pointer to the current SysInfo base. |
| `HBW-FREE` | `( -- u )` | Return `HBW-LIMIT - HBW-HERE`. |
| `.HBW` | `( -- )` | Render live base, size, used, and free cells in the current numeric base using signed `.`. |

`HBW-INIT` runs once while the block loads. When HBW is present, zero-byte and
exact-fit allocations succeed; allocation does not align, write, or clear
returned storage. The
pointer is shared by every context in one runtime and has no owner, lock,
ledger, floor, individual free, or rollback. `HBW-RESET` neither wipes bytes
nor revokes stale addresses, so callers must coordinate allocation and bulk
reuse themselves. Separate simulator runtimes retain independent guest memory
and allocator variables.

The allocator treats the complete advertised span as available. The current
`graphics.f` placement at `HBW-BASE + 0x200000` without advancing `HBW-HERE`
is a deferred source-composition discrepancy: it can overlap an allocation in
the third MiB. The locked design does not hide a fixed framebuffer reservation
from this allocator; graphics must receive caller-owned storage or allocate it
through the ordinary visible allocator, with dedicated VRAM remaining
separate.

The ordinary qualified domain uses a mapped HBW span, a pointer within that
span, and a request no larger than the remaining capacity. Although the stack
comment calls the request `u`, both allocation words add before using signed
`>` and perform no wrap check. A high-cell request can therefore wrap the new
pointer and be reported as success; for example, request `-1` as a cell moves
the canonical base backward by one. `HBW-TALIGN` also has no bound check and
can cross a configured limit that is not 64-byte aligned. These source defects
are reproduced and documented, not repaired by a simulator-only allocator.

Canonical hardware and emulator geometry is base `0xFFD0_0000`, size 3 MiB.
The hosted factory can also represent an absent HBW region and then reports
base/size `(0,0)`; every allocation request, including a zero-byte request,
fails. The aborting form reports `HBW unavailable`, while the checked form
returns `(0,-1)`. Configured zero has the same absent-region meaning in the
emulator; it does not retain a guest-visible fixed base or mapped span. Any
different RTL parameter interpretation is deferred.

Exact current lines 2053 through 2117 contain 65 LF records and 2,448 bytes,
with SHA-256
`5fc825c8588b85a499ee34e7fc142b8bba7e74d7efb481bde4183c93476444c9`
and Git blob `2d9704f542181bbf91eaead01d5b6ea7a1f9cff0`. They define all nine source words and run
the load-time initializer over the two dynamic SysInfo-backed BIOS reads. The
next unchanged block, lines 2119 through 2397, admits the complete `§1.12a`
external-memory allocator and `§1.0b` public allocation dispatch through
`XBUF`.

### External Memory Allocator and Dispatch

`EXT-MEM-BASE` and `EXT-MEM-SIZE` dynamically read the actual SysInfo external
region. Load-time `XMEM-INIT` snapshots that geometry into `XMEM-HERE` and
`XMEM-LIMIT`; an absent region sets both to zero.

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `XMEM?` | `( -- flag )` | True when the reported size is positive as a signed cell. |
| `XMEM-ALLOT` | `( u -- addr )` | Allocate a positive request, normalized to 16 bytes; abort on failure. |
| `XMEM-ALLOT?` | `( u -- addr ior )` | Checked counterpart returning `(0,-1)` on failure. |
| `XMEM-ALLOT-ALIGNED` | `( u align -- addr )` | Allocate a positive request, normalized to 16 bytes, starting on an *align* boundary; abort on failure. |
| `XMEM-ALLOT-ALIGNED?` | `( u align -- addr ior )` | Checked counterpart returning `(0,-1)` on failure, which an *align* that is not a power of two of at least 16 also gets. |
| `XMEM-FREE-BLOCK` | `( addr u -- )` | Normalize one caller-owned span, check it, and list it in address order, joined with the free blocks it touches; a joined block that ends at `XMEM-HERE` lowers `XMEM-HERE` instead, never below `XMEM-FLOOR`. |
| `ALLOCATE` / `FREE` / `RESIZE` | standard | Prefer prefixed XMEM blocks when XMEM is present; otherwise retain the Bank-0 heap. |
| `DMA-ALLOCATE` / `DMA-FREE` / `DMA-RESIZE` | standard | Always use the Bank-0 heap. |
| `XMEM-RESET` | `( -- )` | Reset to `XMEM-FLOOR` or the base without wiping bytes, dropping the free blocks listed above that point and keeping those below it; a block that reaches past the floor keeps its part below. A dictionary index table above the floor is first bound again, in a kept free block that holds it or else at the floor, which rises past it. |
| `XMEM-FLOOR-RAISE` | `( -- )` | Raise `XMEM-FLOOR` to `XMEM-HERE`, reading the one and writing the other under `HEAP-LOCK`, which protects every allocation made so far from `XMEM-RESET`. |
| `XMEM-FREE` | `( -- u )` | Return the free tail above `XMEM-HERE`, which freed top blocks rejoin; listed free blocks are not included. |
| `XBUF` | `( u "name" -- )` | Allocate a persistent XMEM constant and advance the floor through `XMEM-FLOOR-RAISE`, or use `CREATE ALLOT` without XMEM. |

The free list runs in address order. A freed span joins the free block that
ends where it starts and the one that starts where it ends, so no two listed
blocks touch; `FREE` walks the list to the span's place. A joined block that
ends at `XMEM-HERE` is not listed: `XMEM-HERE` moves down to its start, or to
`XMEM-FLOOR` when that is higher, and only the part below the floor stays
listed. `XMEM-HERE` is thus the top of the allocated span, not a high-water
mark.

Allocation takes the first listed block that holds the request from a
boundary of the alignment asked for, which is the lowest such block, and
lists the parts of the block below and past the request in its place; every
part left is a 16-byte node or more, since both ends lie on 16-byte
boundaries. When no listed block holds it, the request starts at the first
boundary at or above `XMEM-HERE`, and the bytes below that boundary are
listed, joined with a free block that ends where they start as a freed span
would be, but never given back to the tail, so they serve later requests. A
request that fits nowhere returns `(0,-1)` with the list and `XMEM-HERE`
unchanged. `XMEM-ALLOT`, `XMEM-ALLOT?` and `ALLOCATE` ask for no boundary,
so a request takes the front of the first block big enough, or else starts at
`XMEM-HERE`, and lists nothing below it. Every listed block starts on a
16-byte boundary, and so does `XMEM-HERE` unless `USERLAND-INIT` has sealed
the dictionary below a limit that is not on one; an aligned request then lists
the bytes below its boundary from their first 16-byte boundary on, as whole
nodes, and the bytes before that stay unlisted. `HEAP-LOCK` is held from the
search to the last write. Public XMEM allocations
carry an eight-byte total-size prefix. XMEM `RESIZE` allocates,
copies the lesser of the recorded old usable size and new request, and frees
the old block; allocation failure returns the original address and `-1`.

The free checks are not an ownership proof, since there is no live-block
ledger. A freed span must start on a 16-byte boundary, lie below `XMEM-HERE`
and overlap no listed free block; a repeated free, or the free of a span that
reaches into a free block, aborts with the list unchanged and `HEAP-LOCK`
free. A span inside a live block cannot be told from a valid return. Public
`FREE` also treats every nonzero address at or above `MEM-SIZE` as XMEM and
reads the prefix first, so its contract is restricted to allocator results.
`XMEM-FLOOR` bounds bulk reset and how far a free lowers `XMEM-HERE`; free
insertion does not refuse a span below it.
Raw XMEM allocation, free, alignment, and reset serialize on `HEAP-LOCK`,
hardware spinlock 3, which each word holds across its reads and writes of
`XMEM-HERE`, the free list and the list's search scratch, so any core may
call them; `chiplet.f` allocates through them on whichever core runs its
words. `USERLAND-INIT` holds the same lock from its read of `XMEM-HERE` until
it has pushed `XMEM-HERE` and `XMEM-FLOOR` past the userland dictionary, so
no allocation lands in the zone meanwhile, and `XMEM-FLOOR-RAISE` holds it
from its read of `XMEM-HERE` to its write of the floor, so a free on another
core cannot leave the floor above `XMEM-HERE`; `XBUF`, the dictionary index
and the networking module raise the floor through it. No caller holds `HEAP-LOCK` around one of them, because a same-core
reacquire adds no depth and the inner release would end the outer critical
section. The XMEM branch of `ALLOCATE` keeps its core-0 guard and XMEM
`FREE` reaches the locked raw free, while `RESIZE` writes shared scratch
before its nested allocation guard, a discrepancy that remains open.

`XBUF` allocation precedes constant publication and floor advancement, so a
dictionary fault in between can leak an unprotected block. Reset does not
revoke stale pointers.
The hosted and executable-emulator zero-size profiles mean absence; this is
the locked meaning for optional XMEM and HBW. The RTL parameter value zero
currently selects the maximum window up to VRAM, a deferred RTL implementation
defect rather than an alternate public convention.

Exact lines 2399 through 2487 then define `_DICT-POW2-FLOOR`,
`_DICT-INDEX-DONE`, the growth words `_DICT-INDEX-GROW-XT`,
`_DICT-INDEX-ARM`, `_DICT-INDEX-WATERMARK`, `_DICT-INDEX-TAKE`, and
`_DICT-INDEX-GROW`, and `_DICT-INDEX-INIT`; execute the one-shot initializer;
and install `_DICT-XMEM-RESET` as the `XMEM-RESET` action. Canonical 128 MiB
XMEM selects a first table of 65,536 slots (1 MiB); it is built newest-first
and protected by advancing `XMEM-FLOOR`. Present capacity below 2,048 bytes
selects no table, while exactly 2,048 bytes selects one slot, installed
saturated. `2/` is an arithmetic right shift; this source uses only positive
sizing values and is unchanged by correction of the former logical
implementation.

The initializer arms `DICT-INDEX-NOTIFY!` at three quarters of the slots.
When a definition reaches that count, `_DICT-INDEX-GROW` takes a table twice
the size from the XMEM allocator, at most half of the free bump tail, binds it
with `DICT-INDEX!`, re-arms at three quarters of the new table, and returns the
old table to the free list. A refused table re-arms once, for the moment the
table is full; after a second refusal the saturated, linked-fallback state
remains. The grower allocates only on core 0; a definition published on
another core re-arms one name later. `_DICT-XMEM-RESET` unbinds a table that
lies above `XMEM-FLOOR`, resets, and binds the same number of slots again
from the allocator: in a free block the reset kept below the floor when one
holds the table, or else at the floor, which then rises past it. A table below
the floor is untouched.

Index geometry proves neither allocator ownership nor disjointness, so callers
must reserve the supplied span exclusively. Rebuild clears it. Disable clears
the binding diagnostics but leaves old slot bytes, and the four values from
`DICT-INDEX@` are sequential BIOS loads rather than a coherent multicore
snapshot. KDOS also sets its DONE cell before allocation/install; an otherwise
unreachable status-1 rejection after allocation would consume the block,
leave the floor unchanged, disable retry, and abort.

The contiguous hosted frontier now includes the complete unchanged userland
and Arena sections plus Buffer's general `IDLE`, registry, constructors,
inspection, Arena integration, integer/FP16/BF16 operations, the kernel
registry and sample kernels, the pipeline engine, checked block-device and
bounded-volume objects, raw/MBR/GPT partition discovery, and the singleton
storage-compatibility, legacy file, and initial MP64FS cache/helper layers,
the MP64FS load/sync/ensure/format lifecycle, cached directory listing, exact
name lookup, metadata creation/deletion/rename, primary-extent file
publication, cache-only free-space reporting, primary-extent Buffer save/load,
the fixed FD pool with cached open/metadata-flush/final-close lifecycle, the
checked source compiler, nested two-extent filesystem `LOAD`, application
loader and ANSI helpers, whole-file encryption, parent-byte directory
navigation/mutation, the Documentation Browser, Dictionary Search, the task
registry/synchronous executor, Timer Preemption Setup, Multicore Dispatch,
the one-core queue/affinity/flag/message/lock state machines, and the
cluster-control/MPU source boundary, absent-network forward bridge,
§9.1–§9.4 ANSI screen registry/control layer, the complete §9 widget SDL,
screen definitions, dispatch, registration, handlers, and event loop, and the
§10 Data Port structures and bindings, §11 placeholder, §12 Dashboard,
§13 Help, §15 Pipeline Bundles, §18 Ring Buffer Primitives, and §19 Hash Table
Primitives, followed by the complete §20 Module System and final §14 Startup
source through EOF line 9958.
Their checked bounds, Bank-0/XMEM HERE transitions, cross-zone definitions,
allocator dispatch, descriptor lifecycle, snapshots, scoped stack, IDL
block/wake boundary, Buffer publication order, tile effects, storage identity,
guarded I/O, partition validation, transactional publication, selected-volume
lifecycle, diagnostic wrappers, permanent file descriptors, and composed
head/full/tail sector I/O, MP64FS cache geometry, bitmap mutation/search,
packed directory readers, raw-binding load, synchronization, conditional
autoload, metadata formatting, compact type publication, direct-child listing,
bitmap free-space reporting, exact-name lookup, deterministic timestamps,
ordered metadata mutation, byte-exact `CAT` output, global cached
fragmentation reporting, ordered Buffer/file transfers, descriptor allocation,
cached open snapshots, used-metadata flush, ordered close/release, source
evaluation/loading, encryption, navigation/mutation, paging, listing, and
descriptor-backed documentation display are executable semantic behavior
rather than reporting-only shims. Task descriptor/state bookkeeping and
table-ordered run-to-return execution are also executable, without implying
private task contexts or cooperative switching. The frontier now reaches EOF
at line 9958. There are no §16 or §17 blocks at their earlier
section-numbering boundaries.

---

### §1.15 Userland Memory Isolation

Provides separate dictionary space in external RAM for user-loaded modules
(`networking.f`, `tools.f`, and user scripts), protecting the core dictionary
in system RAM from overflow.  When `ENTER-USERLAND` is called, the Forth dictionary
pointer (`HERE`) is redirected to external memory.  All subsequent
`CREATE`, `ALLOT`, `:` definitions, `VARIABLE`s, etc. compile into the
userland zone.  System words remain accessible.

**Memory layout (ext mem present):**

| Region | Address Range | Contents |
|--------|--------------|----------|
| System RAM | `0x00000 .. HERE` | BIOS + boot arena (CRC owners, stack-fault records) + KDOS core dictionary |
| System heap | cold aligned `HERE+32 KiB .. 0x7F000` | Explicit Bank 0 `DMA-ALLOCATE` / `DMA-FREE` blocks; live top + `/ALLOC-HDR` + `STACK-RESERVE` sets foreground `DS_FLOOR` via `STACK-FLOOR!` |
| Data stack | `0x80000` downward | Grows down toward foreground `DS_FLOOR` (hardware-checked) |
| Return stack | `0x100000` downward | `0x80080..0x100000` on 1 core; `0xF0080..0x100000` with workers (worker zones sit at `0xC0000..0xF0000`) |
| BIOS dictionary index | `EXT-MEM-BASE .. index-end` | First capacity-derived open-addressed table; 1 MiB/65,536 slots in the canonical 128 MiB arrangement. Larger tables come from general XMEM as the dictionary grows. |
| Other pre-init XMEM | `index-end .. U-DICT-BASE` | Persistent kernel objects and reclaimable loader buffers allocated before the partition |
| Userland dict | `U-DICT-BASE .. U-DICT-LIMIT` | User word definitions + data; inclusive base, exclusive limit |
| XMEM general | `U-DICT-LIMIT .. XMEM-LIMIT` | `XMEM-ALLOT` bump capacity plus safe reclaimed blocks below the dictionary base |

| Word | Stack | Description |
|------|-------|-------------|
| `ENTER-USERLAND` | `( -- )` | Save system HERE, redirect to userland dictionary zone. |
| `LEAVE-USERLAND` | `( -- )` | Save userland HERE, restore system dictionary pointer. |
| `ULAND` | `( -- addr )` | Variable: 0 = system mode, 1 = userland mode. |
| `U-HERE` | `( -- addr )` | Current userland dictionary pointer (even when in system mode). |
| `U-USED` | `( -- u )` | Bytes used in the userland dictionary. |
| `U-FREE` | `( -- u )` | Bytes remaining in the userland zone. |
| `.USERLAND` | `( -- )` | Display userland memory status. |
| `U-DICT-BASE` | `( -- addr )` | Variable containing the sealed inclusive dictionary base. |
| `U-DICT-LIMIT` | `( -- addr )` | Variable containing the sealed exclusive dictionary limit. |
| `U-ZONE-SIZE` | `( -- u )` | Derived size `U-DICT-LIMIT - U-DICT-BASE`. |
| `U-XMEM-RESERVE!` | `( u -- )` | Before initialization, request general-XMEM capacity rounded up to 16 bytes; zero selects the default half of remaining capacity. |

`USERLAND-INIT` aligns above `XMEM-HERE`, the top of the live XMEM
allocations, and derives the
partition from `XMEM-LIMIT`. The default splits the remaining capacity in
half; a positive `U-XMEM-RESERVE!` request is rounded to the allocator's
16-byte boundary and leaves the complementary span to the dictionary. Both
sides must remain nonempty, and the policy cannot change after initialization.
`USERLAND-INIT` holds `HEAP-LOCK` from its read of `XMEM-HERE` until it has
pushed `XMEM-HERE` and `XMEM-FLOOR` to the dictionary limit, and a refusal
releases the lock before it aborts and leaves every partition cell unchanged.
BIOS then validates the physical interval before KDOS publishes the userland
cells; `USERLAND-INIT` leaves that low-level bound disarmed until the
actual `ENTER-USERLAND` transition.

Before that partition, KDOS's one-shot index initializer reserves at most
1/128 of the free XMEM tail above `XMEM-HERE`, rounded down to a power-of-two count of
16-byte slots. Reclaimed free-list nodes are not included in that sizing. It
uses checked allocation, advances `XMEM-FLOOR`, arms growth at three quarters
of the slots, and leaves linked lookup active if no table can be allocated. `XMEM-INIT` is itself one-shot; `XMEM-RESET`, not
reinitialization, is the supported allocator reset after boot.

The BIOS words `DICT-BOUNDS!`, `DICT-BOUNDS-OFF`, `DICT-BASE@`,
`DICT-LIMIT@`, and `DICT-FAULT-XT!` enforce the interval. They are the
low-level transition seam used by KDOS, not a second allocator API. Every
atomic HERE-growing emitter span and native `WORD` transient write preflights
its exact size. Exact fit is allowed; a wrap, overrun, or rewind below the base
changes neither that span's bytes nor its dictionary publication state.
Composite compiler words can contain several such spans, so checked source
owners still roll back their transaction checkpoint after a failure. Under a
surrounding `CATCH`, the KDOS fault hook throws standard code `-8` for either
Bank-0 or userland exhaustion; checked evaluation reports that as status 5 in
`EVAL-S-THROW`.

`MARKER`, `FORGET`, and checked compiler owners pass their saved pair to
`DICT-ROLLBACK`; direct stores to the private `var_latest` cell are unsupported.
Low-level owners that intentionally change only the dictionary head use the
coherent `LATEST!` word, which leaves `HERE` unchanged. The two-cell checkpoint
can reclaim only one contiguous active dictionary zone. If definitions made
after the checkpoint cross between Bank 0 and userland, rollback rejects the
pair before changing `HERE`, `LATEST`, the cache, or the index. Use separate
checkpoints on each side of a zone transition.

The KDOS loader rolls back such a history one zone at a time. Each loader
frame keeps both dictionaries' `HERE`, the frame's `LATEST` and the mode the
load began in. A failed `LOAD` or `REQUIRE` unlinks the newest headers that
lie in one dictionary, in that dictionary's mode, then the next such run,
until `LATEST` is the frame's. Each dictionary's `HERE` then returns to the
frame's, the userland one to `U-DICT-BASE` when the load made the partition,
and the mode the load began in is active again. A boot script such as the
repository `autoexec.f`, which enters userland after `_MOD-LOAD-BODY` saved
its frame in Bank 0, therefore reports its own failure, and the dictionaries
are left as they were before it ran; a partition it made stays, empty.

`XMEM-FREE-BLOCK` accepts only spans wholly below the current `XMEM-HERE`,
then applies the dictionary-overlap check after initialization. This
prevents a forged pre-init free node from becoming later dictionary storage.

Several edge results follow directly from the current source and are not
normalized by the hosted backend. A failed partition calculation can retain
the `_U-AVAILABLE` scratch value while leaving all published partition cells
unchanged. Exotic high positive reserve rounding can cross the signed-cell
boundary and is then rejected by the signed minimum check. If the
hardware-reported external end is not 16-byte aligned, the derived dictionary
limit and the new XMEM HERE/floor inherit that misalignment; a 17-byte region
therefore passes with a one-byte dictionary and a 16-byte reserve. Before
initialization on a present-XMEM profile, `.USERLAND` prints zero base/limit
but reports `XMEM-LIMIT - 0` as “XMEM reserve,” which is the absolute external
end rather than available capacity. Treat that display as meaningful only
after successful initialization.

The transition cells are runtime-global and have no lock or `?CORE0` guard.
Their ordered stores are safe for valid, uncorrupted single-owner use but are
not a transaction against manual cell corruption or concurrent enter/leave.
The hosted one-core proof preserves that lifecycle and does not claim
multicore transition atomicity.

> **Important:** Do not call `ENTER-USERLAND` inside interpret-mode
> `IF … THEN`.  The BIOS clears temporary code between `var_interp_if_start`
> and the current `HERE` after execution; since `ENTER-USERLAND` moves `HERE`
> to ext mem, this clear loop would wipe system RAM.  Wrap the call in a
> colon definition instead: `: _GO  XMEM? IF ENTER-USERLAND THEN ; _GO`.

---

### §1.1b Arena Allocator

An Arena owns one preallocated backing span and advances a pointer inside it.
Its four-cell descriptor stores base, requested capacity, current pointer, and
source at offsets 0, 8, 16, and 24. `ARENA-NEW` appends that descriptor at the
active dictionary HERE; `ARENA-NEW-AT` writes the same cells into a
caller-supplied, writable, cell-aligned 32-byte span without advancing HERE.
Both return `ior`; callers that immediately define a constant must consume it.
For example, an application can define a reusable checked helper (this is not
a built-in KDOS word):

```forth
: MUST-ARENA  ( size source -- arena )
    ARENA-NEW ABORT" arena fail" ;
4096 A-XMEM MUST-ARENA CONSTANT work-arena
```

Writing `ARENA-NEW CONSTANT work-arena` is wrong: `CONSTANT` consumes the
topmost zero status and leaves the descriptor address on the data stack.
State-smart `ABORT"` may consume that status directly at top level, so
`4096 A-XMEM ARENA-NEW ABORT" arena fail" CONSTANT work-arena` is the
equivalent one-off checked form.

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `ARENA-NEW` | `( size source -- arena ior )` | Allocate backing and append a permanent 32-byte dictionary descriptor. |
| `ARENA-NEW-AT` | `( desc size source -- ior )` | Allocate backing and publish into caller-owned descriptor storage. |
| `ARENA-ALLOT` | `( arena u -- addr )` | Round the requested length to eight bytes, bump the pointer, or abort on ordinary overflow/destruction. |
| `ARENA-ALLOT?` | `( arena u -- addr ior )` | Checked counterpart returning `(0,-1)` on ordinary overflow/destruction. |
| `ARENA-USED` / `ARENA-FREE` | `( arena -- u )` | Derive live accounting from descriptor cells. |
| `ARENA-RESET` | `( arena -- )` | Restore the pointer to base without wiping bytes. |
| `ARENA-DESTROY` | `( arena -- )` | Release reclaimable backing where supported and zero all descriptor cells. |
| `ARENA-SNAP` | `( arena -- snap )` | Return the current pointer as a bare token. |
| `ARENA-ROLLBACK` | `( arena snap -- )` | Replace the pointer after an inclusive descriptor-range check. |
| `ARENA-PUSH` / `ARENA-POP` | varied | Mutate the single four-entry current-arena stack. |
| `CURRENT-ARENA` | `( -- arena )` | Read the top entry or abort when the stack is empty. |
| `AALLOT` | `( u -- addr )` | Allocate through that selected descriptor. |
| `.ARENA` | `( arena -- )` | Print base, size, used, free, and source label. |

`A-HEAP` is the general reclaimable `ALLOCATE`/`FREE` route, not an invariant
Bank-0 route: it uses prefixed XMEM when external memory is present and Bank 0
otherwise. `A-XMEM` calls raw `XMEM-ALLOT?` and returns destroyed blocks to
the XMEM free list. `A-HBW` calls raw `HBW-ALLOT?`; destruction zeros only the
descriptor and leaves the bump span occupied until `HBW-RESET`. Zero size and
unknown source fail without a descriptor. Successful dictionary descriptors
remain committed after destruction; repeated temporary construction should
use `ARENA-NEW-AT`.

The normal allocation domain is a positive representable request no greater
than capacity. The current bump words do not prove that domain: wrapping
`7 + -8 AND` is followed by a signed `<` comparison. Cell patterns
`0xffff_ffff_ffff_fff9` through `0xffff_ffff_ffff_ffff` round to zero and
succeed without moving the pointer, while other sign-bit-set aligned values
can pass the signed comparison and wrap the pointer below base. HBW-backed
construction separately inherits the raw HBW high-cell wrap documented
above. These outcomes are defects reproduced by the hosted source, not an
unsigned-capacity contract.

Snapshot tokens carry no provenance. The rollback check admits any value in
`[base,base+size]`, including an unaligned or forward address that was never a
past pointer; it also admits token zero for a destroyed all-zero descriptor.
That interval is computed with wrapping addition and tested with signed
comparisons, so it describes the source behavior cleanly only for ordinary
low-half, nonwrapping descriptors. `ARENA-USED` and `ARENA-FREE` similarly
wrap rather than validate descriptor arithmetic.
Backing allocation occurs before four separate descriptor writes. A
dictionary-capacity failure can therefore leak a newly allocated span, and a
bad `ARENA-NEW-AT` destination can leak backing after partial descriptor
publication. Callers must preflight descriptor storage and dictionary
capacity themselves.

`AR-SZ`, `AR-SRC`, and `AR-BLK` are shared scratch, so construction and
destruction retain the source's core-0 guard. The `ARENA-STK` array and
`ARENA-SP` are also one runtime-global unsynchronized selection stack;
`CURRENT-ARENA` and `AALLOT` are not task-local despite the convenience API.
Separate owners can safely use direct `ARENA-ALLOT` only when they have
exclusive descriptors and coordinate backing lifecycle outside the worker.

Exact unchanged lines 2640 through 2844 contain 205 lines, 8,303 bytes, and
all 31 definitions. Hosted acceptance covers all three backing routes,
recycling/abandonment, dictionary and caller descriptors, alignment and exact
fit, ordinary failures, high-cell edges, reset, snapshot bounds, the scoped
stack, and `.ARENA`. Exact unchanged lines 2846 through 2860 add `IDLE`: `[` and
`]` interpret `0 C,` inside an open definition, and the emitted MP64 opcode
becomes a runtime-owned semantic IDL suspension rather than inert data or an
ordinary task yield. An exact one-shot interrupt/DMA receipt is required to
resume.

Exact current lines 2861 through 3049 then add the complete linked Buffer
registry, four field readers, three ordinary constructors, byte sizing/fill,
inspection, and Arena integration. This 189-line, 7,084-byte slice is admitted
with SHA-256
`68826ac284decca406051412e4478710dd9ebd81319109f5dd326a04ca205a93`.
Exact lines 3050 through 3173 publish seven definitions—six Buffer operations
plus `BTMP-NTILES` scratch—in 124
lines and 4,170 bytes, with SHA-256
`91d0fc5a15da85c31f9e4c4fcf17691c2bd32ba306b6b5bc338a7cf8b1ab96c4`.
Hosted qualification covers complete-tile integer effects and retains the
source defects documented in §3. Exact lines 3174 through 3280 then publish
the seven FP16/BF16 Buffer words in 107 lines and 2,869 bytes, with SHA-256
`cea60476207e132760c32cf2fb82773d6325d6d1895f0e7d73c40bf667b75065`.
Exact lines 3281 through 3818 add 109 kernel/pipeline definitions in 538 lines
and 16,586 bytes, with SHA-256
`ec724b8ca6f6887a2c4ce724edf9612726cf04a48416c29c2eb3ed9448949e40`.
They leave 23 kernels, three populated pipelines, and six load-time Buffers in
their ordinary registries. Exact lines 3819 through 4163 then add all 97
storage-object definitions through `VOL-FLUSH` in 345 lines and 11,424 bytes,
with SHA-256
`e4d09d0801838fc9721ba68e39f2c5a5dbc139101c9c4a3489fb66cab9b248b1`.
Exact lines 4164 through 4733 then add all 110 partition-discovery definitions
through `PART-SCAN` in 570 lines and 18,979 bytes, with SHA-256
`bf46ad3acc9deaf380ac4229fe9196219fc0111df8d8f5a6650ffa95fb766112`.
They implement raw fallback, MBR and dual-copy GPT validation, checked mode-4
CRC chaining, staged volume publication, and serialized public scanners. Line
4734 through 4867 then add all 24 singleton binding, compatibility I/O, Buffer
sector-I/O helper, and status-display definitions through `DISK-INFO` in 134 lines
and 4,127 bytes, with SHA-256
`7ba6cb19989623363d2e78ac45ae81b1b7e4bb2ad51864005bfbb35b1f768199`.
Load allocates the singleton bodies without explicitly clearing their extents;
virgin hosted memory supplies the zeros required by their first-construction
contract. It also creates zero-initialized diagnostic variables, points
`FS-VOLUME` at the still-invalid `BOOT-RAW-VOLUME`, and explicitly clears
`FS-OK`, all without touching storage. Exact current lines 4868 through 5067 then add
all 38 file-abstraction definitions through `FILES` in 200 lines and 6,799
bytes, with SHA-256
`d76d714ed903db5bcd5a6ba5271288ea31c08e2f5fdec2eabd86dbb0bd0cbc32`.
Load initializes the registry count and scratch variables and allocates the
registry and sector scratch without executing `FILE`, touching media, or
printing. The next 143 lines, 5,140 bytes with SHA-256
`936494892f8968e08a5009aab45c4c4c0f307a53cf109594ce70891bae3e7f4c`,
then add all 33 initial MP64FS cache, geometry, bitmap, allocation-search, and
packed directory definitions.
Load installs provisional 2,048-sector geometry, root `CWD`, zeroed scratch,
and cold-hosted cache storage without validating or touching media. Exact
lines 5199 through 5281 then add `FS-LOAD`, `FS-SYNC`, `FS-ENSURE`, and
`FORMAT` in 83 lines and 2,999 bytes, with SHA-256
`829268e2d06f11c19bda4a5fa0606e883fdf3ab4a3690a741f0cd2616ada4137`.
Loading those four definitions has no binding, I/O, flush, output, or
filesystem-state effect. Exact unchanged lines 5282 through 5349 then add
`.FTYPE`, `DIR`, and `CATALOG` in 68 lines and 2,167 bytes, with SHA-256
`c3c831bc183ee999c8b5a0d1fb4edd169890be1e5fa44ad726d3025923fdb3b7`.
Loading those three definitions installs only dictionary bodies and inline
strings, without binding, I/O, cache mutation, or output. Exact unchanged lines
5350 through 5472 then add five colon definitions through `RENAME` and six
zero-initialized scratch variables in 123 lines and 4,020 bytes, with SHA-256
`a890bfaabc682f1c6d9b71ccbbcc5767d4184da1184ea363b87754496ae9c028`.
Loading that slice performs no clock read, parse, cache or media mutation,
sync, or output. Exact unchanged lines 5473 through 5500 then add `CAT-SLOT`
and `CAT` in 28 LF lines and 838 bytes, with SHA-256
`e645378a2f4a6a6f5e5e46716a9d12513397bdfa6ec441aba9af51d36ff86f23`
and Git blob `2d20b05dc5ca8deaf1c8ca28f80d2d36a66634e5`. Load zero-initializes
`CAT-SLOT` and installs `CAT` and its inline strings without parsing, ensuring
the filesystem, touching cache or media, updating storage diagnostics, or
publishing output. Exact unchanged lines 5501 through 5535 then add `LF-BEST`,
`LF-RUN`, `FS-LARGEST-FREE`, and `FS-FREE` in 35 LF lines and 984 bytes, with
SHA-256
`6ad3b135d3b2b69f651814349899f507d56dde4c876c8be9e0cd7aefd4a1d75c`
and Git blob `1884c81ba2b8aa48082d472250f13a2265fd1def`. Load zero-initializes the two
scratch variables and installs the two colon bodies and inline strings without
ensuring the filesystem, scanning bitmap or directory cache, touching media or
diagnostics, or publishing output. Exact unchanged lines 5536 through 5578
then add `SB-SLOT`, `SB-DESC`, `SAVE-BUFFER`, `LB-SLOT`, `LB-DESC`, and
`LOAD-BUFFER` in 43 LF lines and 1,317 bytes, with SHA-256
`7b4511333822c8f4aca8e3fd0768fa520d72e398a14529240bf6e66792627104`
and Git blob `8b4645f16c7ac2f21036282a896b7ede6bad16b0`. Load zero-initializes the four
scratch variables and installs the two colon bodies and inline strings without
ensuring or parsing, dereferencing a Buffer, touching cache, media, or
diagnostics, flushing, or publishing output. Blank line 5579 leads into exact
unchanged lines 5579 through 5674. That 96-LF-line,
3,397-byte slice has SHA-256
`16637705bd8d26e0e92b14605ba0e4e772ec2d5d5c9eb02bbd107714c8650c78`
and Git blob `e01ffa80d946b2cddd50e37bcefd9421a1b8dbb9`. Its exact source-order
ledger is `FD-MAX`, `FD-SLOT-SZ`, `FD-POOL`, `FD-SLOT`, `FD-ALLOC`,
`(FCLOSE-NOFS)`, `FCLOSE`, `FD-FILL`, `OP-SLOT`, `(OPEN)`, `OPEN`, `F.SLOT`,
`FFLUSH`, and `(FCLOSE)`: 14 definitions. Load allocates and zero-fills the
1,152-byte pool, zero-initializes `OP-SLOT`, initially binds deferred `FCLOSE`
to `(FCLOSE-NOFS)`, binds deferred `OPEN` to `(OPEN)`, and finally rebinds
`FCLOSE` to `(FCLOSE)`. Those dictionary/allocation/vector mutations are its
only load effects; it does no filesystem or media I/O and emits nothing.
Subsequent exact fixtures qualify the checked compiler and filesystem loader,
application loader and ANSI helpers, filesystem encryption, subdirectory
navigation, the Documentation Browser, Dictionary Search, the task
registry/synchronous executor, Timer Preemption Setup, Multicore Dispatch,
§8.2–§8.7, §8.8–§8.9, complete §9, §10–§13, §15, §18, and §19 through line
9447, followed by §20 through line 9917 and final §14 Startup through EOF
line 9958. Their provenance and edge contracts are recorded in the
corresponding sections below and in `docs/simulator-contract.md`.

---

## §2 Buffer Subsystem

Buffers are the core data container in KDOS. A buffer has a 4-cell (32-byte)
descriptor and a contiguous data span. Alignment depends on the constructor:
`BUFFER` and `HBW-BUFFER` align their data frontier to 64 bytes; `XBUFFER`
asks the external allocator for data on a 64-byte boundary, from a listed
free block or from the tail; and `ARENA-BUFFER` rounds only to the Arena
allocator's eight-byte alignment. The registry is a linked list with no fixed
slot limit, rather than a 16-entry table.

### Buffer Descriptor Layout

```
Offset   Field         Meaning
───────  ────────────  ─────────────────────────────────────
+0       type          0=raw, 1=records, 2=tiles, 3=bitset
+8       elem_width    Bytes per element (1, 2, 4, or 8)
+16      length        Number of elements
+24      data_addr     Pointer to data region
```

### Words

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `BUFFER` | `( type width length "name" -- )` | Append the descriptor and 64-byte-align the data at dictionary `HERE`, register it, then define *name* as a constant containing the descriptor address. |
| `HBW-BUFFER` | `( type width length "name" -- )` | Append the descriptor in the dictionary, 64-byte-align and allocate the data from HBW, register it, then define the descriptor constant. |
| `XBUFFER` | `( type width length "name" -- )` | Append the descriptor in the dictionary, allocate the data in external memory on a 64-byte boundary through `XMEM-ALLOT-ALIGNED`, register it, then define the descriptor constant. |
| `ARENA-BUFFER` | `( type width length arena "name" -- )` | Allocate both descriptor and data from *arena*, register the descriptor, and define its constant. Data is rounded to eight bytes, not necessarily tile-aligned. |
| `BUF-NTH` | `( n -- desc )` | Walk newest-first from `BUF-HEAD` and return the zero-based descriptor; *n* is not bounds-checked. |
| `B.TYPE` | `( desc -- type )` | Read the buffer type field. |
| `B.WIDTH` | `( desc -- width )` | Read the element width in bytes. |
| `B.LEN` | `( desc -- len )` | Read the element count. |
| `B.DATA` | `( desc -- addr )` | Read the data pointer. |
| `B.BYTES` | `( desc -- n )` | Total data size in bytes (length × width). |
| `B.TILES` | `( desc -- n )` | Number of 64-byte tiles needed to cover the data (ceiling division). |
| `B.FILL` | `( byte desc -- )` | Fill the entire buffer with a byte value. |
| `B.ZERO` | `( desc -- )` | Zero the entire buffer. |
| `B.INFO` | `( desc -- )` | Print a one-line summary: type, width, length, tiles, address. |
| `B.PREVIEW` | `( desc -- )` | Read exactly 64 bytes from `B.DATA` and print four rows of 16 values using the caller's current numeric `BASE`; it neither forces hexadecimal nor clips to `B.BYTES`. |
| `BUFFERS` | `( -- )` | Walk the registry newest-first and list each zero-based traversal index with `B.INFO`. |

**Variables:** `BUF-COUNT`, `BUF-HEAD` (head of the linked registry), `BDESC`,
`AB-AR`, and `AB-DESC` (shared constructor scratch). Every registration
allocates a 16-byte link node in the active dictionary. There is no configured
buffer-count ceiling; dictionary capacity is the practical bound.

**Example — creating and using a buffer:**
```forth
0 1 256 BUFFER my-signal       \ raw, 1 byte/elem, 256 elements
42 my-signal B.FILL             \ fill every byte with 42
my-signal B.INFO                \ prints descriptor summary
HEX my-signal B.PREVIEW DECIMAL \ show the fixed 64-byte preview in hex
BUFFERS                         \ list all registered buffers
```

The constructors publish through a sequence of ordinary writes and
allocations; they are not transactions. They do not validate the documented
type/width conventions, and length-times-width uses wrapping cell arithmetic.
A capacity or name-definition failure can leave descriptor cells, consumed
data capacity, or a registered link/count without the requested constant.
`B.BYTES` inherits that multiplication; `B.TILES` then adds 63 with wrapping
cell arithmetic and applies signed `/` by 64. Its ceiling result is meaningful
only in the ordinary nonnegative, nonoverflowing size domain. `B.FILL` and
`B.ZERO` operate on exactly `B.BYTES`; `B.ZERO` is the scalar `FILL` path, not
the tile engine.

`XBUFFER` and `HBW-BUFFER` store the exact address returned by their allocator.
For `XBUFFER` that is a 64-byte boundary inside a listed free block, whose
parts below and past the data stay listed, or the first boundary at or above
`XMEM-HERE`. Both constructors remain nontransactional: allocation
failure can leave partial dictionary state, but the descriptor's reserved
data-address cell remains zero because publication follows successful
allocation.

The redefined `ARENA-DESTROY` walks the registry and unlinks descriptors whose
addresses fall inside the Arena backing interval. It decrements `BUF-COUNT`
but cannot reclaim the dictionary link nodes, and the named constant remains
defined with the old descriptor address after backing destruction. Thus
automatic unregistration prevents normal enumeration of the dead descriptor;
it does not make the name safe to use or provide complete object reclamation.
`ARENA-BUFFER` and registration also use shared scratch/global list state and
are not a concurrent task-local publication path. `ARENA-RESET` does not
unregister anything: it makes descriptor/data storage eligible for reuse while
the old list entries and constants remain live. Dictionary rollback is also
unaware of the registry, so `MARKER`, `FORGET`, or numeric rollback past a
published link/name can leave `BUF-HEAD` and `BUF-COUNT` pointing at reclaimed
dictionary history.

---

## §3 Tile-Aware Buffer Operations

Five words use the **MEX tile engine** (hardware SIMD) one 64-byte tile at a
time, through `TSRC0!`, `TSRC1!`, `TDST!`, `TSUM`, `TMIN`, `TMAX`, `TADD`,
and `TSUB`. `B.SCALE` is instead an ordinary scalar Forth loop. Every
tile-backed word unconditionally selects mode `0` (8-bit unsigned, 64 lanes);
the descriptor width affects `B.BYTES` and `B.TILES`, not tile lane width.

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `B.SUM` | `( desc -- n )` | Sum every physical lane in the rounded-up tile span with `TSUM`; a partial logical tile includes its trailing bytes. |
| `B.MIN` | `( desc -- n )` | Reduce one tile correctly. The current multi-tile source has the address defect described below. |
| `B.MAX` | `( desc -- n )` | Reduce one tile correctly. The current multi-tile source has the address defect described below. |
| `B.ADD` | `( src1 src2 dst -- )` | Wrapping unsigned-byte `TADD` over the tile count taken from `src1`; complete destination tiles are written. |
| `B.SUB` | `( src1 src2 dst -- )` | Wrapping unsigned-byte `TSUB` over the tile count taken from `src1`; complete destination tiles are written. |
| `B.SCALE` | `( n desc -- )` | Scale exactly `B.BYTES` bytes with scalar `C@`/`C!`; `255 AND` wraps each product modulo 256 rather than clamping it. |

These words do not validate descriptor types, widths, equal source/destination
sizes, or logical-tail padding. `B.ADD` and `B.SUB` can read beyond a shorter
source and overwrite bytes after a partial destination. `BTMP-NTILES` is shared
global scratch. `B.MIN` and `B.MAX` retain `(next-address running-extreme)`
after their first iteration, but the next `DUP TSRC0!` consumes the extreme as
the address. Multi-tile calls therefore reduce a low Bank-0 address in later
iterations rather than the next data tile.

`B.MIN` and `B.MAX` explicitly return zero for an empty buffer. The other four
words use `0 DO`; when their byte/tile count is zero, the loop executes and
cannot complete normally until the 64-bit index wraps, although an invalid
memory access can fault first. Empty calls are not
zero-trip safe. These are current source behaviors, not requirements for a
future corrected Buffer API.

**Example — tile-accelerated statistics:**
```forth
my-signal B.SUM .    \ print the sum of all bytes
my-signal B.MIN .    \ one physical tile is currently the safe domain
my-signal B.MAX .    \ one physical tile is currently the safe domain
```

### §3.1 FP16/BF16 Buffer Operations

These seven words interpret each physical 64-byte tile as 32 little-endian
half-format lanes. They do not inspect `B.TYPE` or use `B.WIDTH` to choose a
format: the word itself installs TMODE 4 or 5. Reduction results are raw IEEE
binary32 bits in ACC0, returned as an ordinary Forth cell by `ACC@`; they are
not converted to a decimal or fixed-point Forth number.

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `F.SUM` | `( desc -- fp32-bits )` | Sum complete FP16 tiles and return the binary32 encoding. |
| `F.DOT` | `( src1 src2 -- fp32-bits )` | FP16 dot product over the leftmost `src1` descriptor's tile count. |
| `F.SUMSQ` | `( desc -- fp32-bits )` | Sum FP16 lane squares and return the binary32 encoding. |
| `F.ADD` | `( src1 src2 dst -- )` | Add FP16 lanes into complete destination tiles. |
| `F.MUL` | `( src1 src2 dst -- )` | Multiply FP16 lanes into complete destination tiles. |
| `BF.SUM` | `( desc -- fp32-bits )` | Sum complete BF16 tiles and return the binary32 encoding. |
| `BF.DOT` | `( src1 src2 -- fp32-bits )` | BF16 dot product over the leftmost `src1` descriptor's tile count. |

All seven inherit `B.TILES` rounding. A partial logical tail participates in a
reduction and is overwritten by F.ADD/F.MUL. With ordinary `BUFFER`, those
physical bytes can be the following registry link or dictionary data rather
than reserved padding. Two-input operations derive their loop count only from
the leftmost stack argument named `src1`, which is loaded into hardware TSRC0;
descriptor type, width, whether `B.BYTES` is even, and the other lengths are
unchecked.
The source example `0 1 64 BUFFER myfp16` allocates the right 64 bytes but its
descriptor says 64 one-byte elements. `0 2 32 BUFFER myfp16` describes 32
two-byte elements under the documented descriptor model.

Every zero-count loop uses `0 DO` and therefore enters rather than completing
normally before index wrap; it may fault first. Normal return resets TMODE to
hard-coded zero instead of restoring the caller's mode, and reductions leave
TCTRL at one. A tile-loop memory fault or budget fault before the final
`0 TMODE!` leaves FP16/BF16 mode active.

Results follow `docs/floating-point.md`: lanes or products enter binary32,
one pairwise tree in lane order sums each tile, and with ACC_ACC each tile adds
to the binary32 ACC0 with one more rounding. The Python emulator, native
accelerator, and hosted simulator implement that definition; the RTL datapath
converges in Phase 2 of `docs/megapad-full-float-plan.md`.

---

## §4 Kernel Registry

A "kernel" in KDOS is a **compute function** (an ordinary Forth colon
word) paired with a **metadata descriptor** that records its input/output
requirements and hardware acceleration status.  Up to **32 kernels** can
be registered.

### Kernel Descriptor Layout

```
Offset   Field         Meaning
───────  ────────────  ─────────────────────────────────────
+0       n_inputs      Number of input buffers expected
+8       n_outputs     Number of output buffers produced
+16      footprint     Estimated tile working set
+24      flags         0 = CPU only, 1 = tile-accelerated
```

### Words

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `KERNEL` | `( n_in n_out footprint flags "name" -- )` | Register a new kernel.  Creates a descriptor and a CONSTANT.  The actual kernel body is a separate colon definition — this just records metadata. |
| `K.IN` | `( desc -- n )` | Number of input buffers. |
| `K.OUT` | `( desc -- n )` | Number of output buffers. |
| `K.FOOT` | `( desc -- n )` | Tile footprint. |
| `K.FLAGS` | `( desc -- flags )` | Flags (0=CPU, 1=tile). |
| `K.INFO` | `( desc -- )` | Print kernel descriptor details. |
| `KERNELS` | `( -- )` | List all registered kernels. |

**Variables:** `KERN-COUNT`, `KERN-TABLE` (32-slot registry), `KDESC` (internal temp).

The limit is a literal source table, not a checked allocator contract. Once 32
entries are present, `KERNEL` still allocates its descriptor and defines the
named constant but silently omits it from `KERN-TABLE`. There is no unregister
or reclamation path, and shared `KDESC` makes construction non-reentrant.

---

## §5 Sample Kernels

KDOS ships with **18 ready-to-use compute kernels** covering common
signal-processing and data-analysis tasks.  Each kernel is a callable
Forth word, plus a descriptor constant (named `<kernel>-desc`).

### Zero & Fill

| Kernel | Stack Effect | Description | Tile? |
|--------|-------------|-------------|-------|
| `kzero` | `( desc -- )` | Zero an entire buffer. | No |
| `kfill` | `( byte desc -- )` | Fill buffer with a byte value. | No |

### Arithmetic

| Kernel | Stack Effect | Description | Tile? |
|--------|-------------|-------------|-------|
| `kadd` | `( src1 src2 dst -- )` | Element-wise add two buffers → dst.  `dst[i] = src1[i] + src2[i]`. | **Yes** |
| `kscale` | `( n desc -- )` | Multiply every byte by *n* in-place. | No |
| `kinvert` | `( desc -- )` | Bitwise invert: every byte → `255 − val`. | No |

### Statistics & Measurement

| Kernel | Stack Effect | Description | Tile? |
|--------|-------------|-------------|-------|
| `ksum` | `( desc -- n )` | Sum all bytes, return on stack. | **Yes** |
| `kstats` | `( desc -- sum min max )` | Compute sum, minimum, and maximum in one pass. | **Yes** |
| `kcount` | `( val desc -- count )` | Count bytes matching a specific value. | No |
| `krms-buf` | `( desc -- rms )` | Compute the integer RMS (root mean square) using Newton's method for the square root.  8 iterations. | No |
| `kcorrelate` | `( a b -- dot )` | Dot product of two buffers via tile engine `TDOT`. | **Yes** |

### Signal Processing

| Kernel | Stack Effect | Description | Tile? |
|--------|-------------|-------------|-------|
| `kthresh` | `( n desc -- )` | Threshold: bytes < n → 0, bytes ≥ n → 255.  Binary binarization. | No |
| `kclamp` | `( lo hi desc -- )` | Clamp all bytes to the range [lo, hi]. | No |
| `kavg` | `( window desc -- )` | Moving average with the given window size (simplified single-pass). | No |
| `kdelta` | `( src dst -- )` | Delta encoding: `out[i] = in[i] − in[i−1]` (first element = 0). | No |
| `knorm` | `( desc -- )` | Normalize buffer to full 0–255 range using tile min/max. | **Yes** |
| `kpeak` | `( thresh src dst -- )` | Peak detector: write 255 at local maxima ≥ threshold, 0 elsewhere. | No |
| `kconvolve3` | `( c0 c1 c2 desc -- )` | 3-tap FIR filter `[c0, c1, c2]` applied in-place, with edge replication. | No |

### Histogram

| Kernel | Stack Effect | Description | Tile? |
|--------|-------------|-------------|-------|
| `khistogram` | `( desc -- )` | Build a 256-bin histogram of all byte values into `hist-bins`. | No |
| `HIST@` | `( v -- count )` | Query histogram bin for byte value *v*. | — |
| `.HIST` | `( -- )` | Print all non-zero histogram bins. | — |

**Scratch buffers:** `mavg-scratch` (256 bytes), `hist-bins` (256×8-byte bins), `conv-scratch` (256 bytes).

The current executable source has important differences from several intended
descriptions above. `kavg` records its window but only copies the input through
`mavg-scratch`; it performs no averaging. `kdelta` initializes its previous
value to zero, so the first result is `src[0]`, not zero. `kpeak` produces the
documented result for byte counts of at least three, but for shorter buffers it
zeroes the destination and then executes one excess `DROP`, causing stack
underflow. The registered `krms-buf` divides by zero when mean square is one,
and eight Newton iterations do not produce the exact RMS over the entire byte
domain; the separate unused `krms` loses its descriptor before `B.BYTES`.
`kavg` and `kconvolve3` copy an unchecked byte count through fixed 256-byte
scratch, so larger buffers overwrite following dictionary state. `khistogram`
uses one global result buffer. These behaviors are source discrepancies, not
simulator replacements.

Unguarded `0 DO` also appears in `kthresh`, `kclamp`, `kavg`, `khistogram`,
`kdelta`, both RMS words, `kcorrelate`, `kconvolve3`, `kinvert`, and `kcount`.
Their zero-sized domains enter the loop and do not complete normally before
index wrap or another fault. Tile wrappers additionally inherit the Buffer
tail, descriptor-count, and multi-tile behaviors documented in §3.

**Example — basic signal analysis:**
```forth
0 1 256 BUFFER sensor-data      \ create a 256-byte buffer
\ ... fill with data ...
sensor-data kstats              \ leaves sum min max on stack
." Sum=" . ."  Min=" . ."  Max=" . CR
128 sensor-data kthresh          \ binarize: < 128 → 0, ≥ 128 → 255
sensor-data khistogram           \ build histogram
.HIST                            \ show non-zero bins
```

---

## §6 Pipeline Engine

A pipeline is an **ordered sequence of execution tokens** (XTs) that run
in series.  Think of it as a batch macro: chain several kernel calls
together, then run or benchmark the whole sequence with one word.
Up to **8 pipelines** can be registered.

### Pipeline Descriptor Layout

```
Offset   Field      Meaning
───────  ─────────  ─────────────────────────────────────
+0       capacity   Maximum number of steps
+8       count      Current number of steps
+16      steps[]    Array of execution tokens
```

### Words

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `PIPELINE` | `( capacity "name" -- )` | Create a new pipeline with room for *capacity* steps.  Defines a CONSTANT. |
| `P.CAP` | `( pipe -- n )` | Read capacity. |
| `P.COUNT` | `( pipe -- n )` | Read current step count. |
| `P.DATA` | `( pipe -- addr )` | Address of the step array. |
| `P.GET` | `( pipe n -- xt )` | Get the execution token of step *n*. |
| `P.SET` | `( xt pipe n -- )` | Set step *n* to *xt*. |
| `P.ADD` | `( xt pipe -- )` | Append a step, incrementing the count. |
| `P.CLEAR` | `( pipe -- )` | Reset to zero steps. |
| `P.RUN` | `( pipe -- )` | Execute all steps in order. |
| `BENCH` | `( xt -- cycles )` | Time a single word's execution using the cycle counter.  Returns elapsed cycles. |
| `.BENCH` | `( xt -- )` | Time a word and print `cycles=N`. |
| `P.BENCH` | `( pipe -- )` | Execute and individually time each pipeline step. |
| `P.INFO` | `( pipe -- )` | Print pipeline descriptor details. |
| `PIPES` | `( -- )` | List all registered pipelines. |

Pipeline checks are similarly minimal. Once eight registry slots are full,
`PIPELINE` still allocates and defines its constant but silently omits the
entry. `P.ADD` silently drops an XT at capacity; `P.GET` and `P.SET` do no
bounds checking. `P.CLEAR` resets only the count, so old XT cells remain
readable and can be exposed again by a later count change. Capacity/count
corruption, including negative cells, is not rejected, and construction uses
shared `PDESC`, `P-XT`, and `P-PIPE` scratch.

On the machine, `BENCH` reads the intended wrapping 32-bit Timer COUNT through
`CYCLES`. The hosted profile now preserves that register behavior in a
runtime-local Timer advanced once per admitted semantic guest step. It is
unaffected by `PERF-RESET` and makes execution order measurable, but it has no
MP64 cadence, raw MMIO, or interrupt delivery. Current RTL SoC Timer wiring
exposes only `COUNT_LO` to `CYCLES` and accepts only `COMPARE_LO` from
`TIMER!`, while emulator/native provide the intended 32-bit accesses. This
is a deferred RTL implementation defect; the full 32-bit behavior is the
locked emulator/simulator ABI.

### Demo Pipelines

KDOS ships with three pre-built demo pipelines:

| Pipeline | Steps | What It Does |
|----------|-------|-------------|
| `pipe-fill-sum` | 2 | Fill `demo-a` with 42, then sum and print. |
| `pipe-add-stats` | 3 | Fill `demo-a`=10 and `demo-b`=20, add them into `demo-c`, print stats. |
| `pipe-thresh` | 3 | Fill `demo-a` with a ramp 0..63, threshold at 32, print stats. |

**Example — building a custom pipeline:**
```forth
8 PIPELINE my-pipe

' my-init  my-pipe P.ADD    \ step 0: initialize
' my-proc  my-pipe P.ADD    \ step 1: process
' my-report my-pipe P.ADD   \ step 2: report results

my-pipe P.RUN               \ run all three steps
my-pipe P.BENCH             \ run and time each step
```

---

## §7 Storage & Persistence

Low-level disk access built on the BIOS disk words.  Provides
buffer-to-disk save/load using sector-based I/O.

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `DISK?` | `( -- flag )` | True if a storage device is attached (checks bit 7 of `DISK@`). |
| `B.SECTORS` | `( desc -- n )` | Number of 512-byte sectors needed to store this buffer's data. |
| `B.SAVE` | `( desc sector -- )` | Save buffer data to disk starting at the given sector. |
| `B.LOAD` | `( desc sector -- )` | Load buffer data from disk starting at the given sector. |
| `DISK-INFO` | `( -- )` | Print whether storage is present or not. |

**Constant:** `SECTOR` = 512 (bytes per sector).

The production object layer sits between those compatibility wrappers and the
checked BIOS disk words. A block device captures one attachment generation;
a volume is either the raw identity view or a validated half-open slice. The
currently qualified hosted frontier includes these public words unchanged:

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `BD-OPEN` | `( bd -- ior )` | Bind one caller-owned 128-byte descriptor to the current attachment. |
| `BD-CLOSE` | `( bd -- ior )` | Clear an unreferenced descriptor; report busy while a volume refers to it. |
| `BD-VALID?` / `BD-STALE?` | `( bd -- flag )` | Check permanent structure or current attachment identity. |
| `BD-READ` / `BD-WRITE` | `( dma lba count bd -- completed ior )` | Perform generation-bound checked I/O and retain submitted-operation diagnostics. |
| `BD-FLUSH` | `( bd -- ior )` | Perform a generation-bound checked flush. |
| `VOL-RAW` | `( bd vol -- ior )` | Construct the identity slice over the complete block device. |
| `VOL-SLICE` | `( base length scheme index bd vol -- ior )` | Transactionally replace a caller-owned 144-byte descriptor with a validated bounded slice. |
| `VOL-CLOSE` | `( vol -- ior )` | Clear a volume and release its parent reference. |
| `VOL-VALID?` / `VOL-STALE?` | `( vol -- flag )` | Check volume structure, parent cookie/bounds, or the complete generation chain. |
| `VOL-READ` / `VOL-WRITE` | `( dma lba count vol -- completed ior )` | Validate a relative request and translate it through the parent block device. |
| `VOL-FLUSH` | `( vol -- ior )` | Flush through the validated parent. |

The admitted compatibility layer binds ordinary KDOS storage users to one
selected volume:

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `STORAGE-OPEN` | `( -- ior )` | Destructively replace `BOOT-BD` and `BOOT-RAW-VOLUME` with a raw view of the current attachment. |
| `FS-VOLUME!` | `( vol -- ior )` | Select a valid, current caller-owned volume without acquiring a reference; success clears `FS-OK`. |
| `STORAGE-ENSURE` | `( -- ior )` | Validate the selected volume, opening the singleton only for an invalid selection whose cache marker is already clear. |
| `_RAW-DISK-READ?` / `_RAW-DISK-WRITE?` | `( dma lba count -- flag )` | Checked raw-controller compatibility I/O with global result diagnostics. |
| `_RAW-DISK-FLUSH?` | `( -- flag )` | Checked raw-controller flush with global result diagnostics. |
| `_DISK-READ?` / `_DISK-WRITE?` | `( dma lba count -- flag )` | Checked selected-volume I/O with global result diagnostics. |
| `_DISK-FLUSH?` | `( -- flag )` | Checked selected-volume flush with global status and ior diagnostics. |
| `_DISK-READ` / `_DISK-WRITE` | `( dma lba count -- )` | Abort on a false checked result while retaining diagnostics. |
| `_DISK-FLUSH` | `( -- )` | Abort on a false checked flush while retaining diagnostics. |

`STORAGE-OPEN` attempts `VOL-CLOSE` and then `BD-CLOSE`, discards both results,
and only then attempts `BD-OPEN`; it is destructive and nontransactional. For
example, an extra live volume reference leaves that volume and the block
descriptor valid, clears the singleton raw volume, and makes the subsequent
open return `BD-E-BUSY`. Nothing restores the old raw binding. `STORAGE-OPEN`
also does not clear `FS-OK`: direct callers must invalidate filesystem cache
state before rebinding. The now-admitted `FS-LOAD` and `FORMAT` paths do that
themselves. `FS-VOLUME!` borrows rather than owns its selection, so the caller
must keep that volume alive. A rejected selection leaves the previous pointer
and cache marker unchanged.

`STORAGE-ENSURE` deliberately fails closed when invalid storage is paired with
a nonzero `FS-OK`: it clears the marker, returns `VOL-E-STALE`, and does not
auto-open until a later call. A structurally valid but stale selected volume
returns stale on every call until explicit replacement or reselection. These
singleton management operations, the selected-volume lifetime, and their
global diagnostics are not internally serialized.

The range predicate is unsigned and subtraction-based: count must be nonzero,
`count <= length`, and `lba <= length - count`. Bad descriptor precedes stale,
which precedes range for ordinary checks. A valid descriptor's saved read-only
flag is intentionally checked before stale/range/DMA for writes. Early
software errors leave prior block diagnostics untouched; submitted read/write
results replace ior, completed, LBA, and count, while submitted flush replaces
only ior and completed.

Descriptors are caller-owned lifecycle storage, not copyable values. Their
complete extents must be writable and nonoverlapping, and must begin zeroed or
as that caller's original live object. Copying or forging a live descriptor
can unbalance the block reference count. Cookies and constructor scratch are
global, wrapping, non-atomic KDOS state, and the structural validators do not
preflight the descriptor span itself. See the normative
[block/volume contract](block-volume-contract.md) for layouts, structured ior
fields, and lifetime rules.

`DISK-IO-STATUS`, `DISK-IO-COMPLETED`, and `DISK-IO-IOR` retain the last
compatibility result. Read and write wrappers publish all three values;
nonzero ior takes precedence, while a zero-ior short completion is converted
to raw status 14 plus `BD-E-INTERNAL` without losing the actual completed
count. Flush wrappers replace status and ior but intentionally preserve the
previous completed count. Stale read, write, and selected-volume flush results
clear `FS-OK`; `_RAW-DISK-FLUSH?` does not. Aborting wrappers do not roll back
partial DMA or media effects, and diagnostics remain readable after the abort.
Concurrent calls can expose a mix of fields from different operations rather
than a coherent diagnostic snapshot.

`B.SECTORS` is admitted as the pure sector-rounding helper. `B.SAVE` and
`B.LOAD` are admitted only when the Buffer has complete rounded backing: they
pass `B.DATA` directly as DMA storage, while ordinary Buffer constructors
reserve logical bytes rather than the complete sector tail. A
non-sector-multiple save reads and load writes up to 511 adjacent bytes. A
zero-byte Buffer produces a zero-sector request and aborts through the checked
wrapper. Use an exact sector payload or separately prove that caller-owned
backing includes the rounded tail. `B.SAVE` does not flush and is not a
durability boundary. These discrepancies are retained and documented rather
than hidden by a simulator-only buffer reservation.

`DISK-INFO` samples ambient `DISK?` presence only. It neither opens nor
validates the selected binding and says nothing about capabilities, staleness,
`FS-OK`, or durability.

---

## §7.5 File Abstraction

A legacy contiguous-file layer predating the named filesystem (§7.6). Each
`FILE` permanently compiles a dictionary descriptor and a named constant. Its
start sector is relative to whichever `FS-VOLUME` is selected when an operation
runs; the descriptor captures no volume identity, generation, or ownership.
Changing the selected volume therefore redirects every legacy descriptor.

### File Descriptor Layout

| Offset | Field | Meaning |
|---:|---|---|
| +0 | start sector | Relative LBA in the current selected volume. |
| +8 | declared maximum sectors | Logical bound only; `FILE` allocates and reserves no sectors. |
| +16 | used bytes | Logical end-of-file metadata, which may be grown without writing. |
| +24 | cursor | Unchecked current byte offset. |

There is no open/close state. `FILE-TABLE` is only an eight-pointer display
registry: the ninth and later `FILE` descriptors and constants remain usable
but are silently omitted from `FILES`. These permanent four-cell descriptors
are not the later MP64FS pool objects and must never be passed to `FCLOSE`,
which interprets memory before and beyond its argument using a different
layout.

`FSCRATCH` exposes the one-sector working span used for partial I/O. Its source
form (`VARIABLE` plus 511 `ALLOT` bytes) actually reserves 519 bytes, but only
the first 512 form the operational scratch sector.

### Words

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `FILE` | `( start_sector max_sectors "name" -- )` | Permanently compile a four-cell descriptor and a constant; allocate, reserve, and validate no media. |
| `FSEEK` | `( pos fdesc -- )` | Store an unchecked cursor value. |
| `FREWIND` | `( fdesc -- )` | Reset cursor to 0 (start of file). |
| `FSIZE` | `( fdesc -- n )` | Return the used byte count. |
| `FTRUNCATE` | `( n fdesc -- )` | Change RAM metadata to `min(n, max*512)` and clamp the cursor; may grow or shrink and performs no I/O. |
| `FWRITE` | `( addr len fdesc -- )` | In the admitted ordinary domain, write at the cursor and update cursor/used after all stages succeed. Out of space only prints a message. |
| `FREAD` | `( addr len fdesc -- actual )` | In the admitted ordinary domain, read at most the available logical bytes and advance by the returned count. |
| `F.INFO` | `( fdesc -- )` | Print file descriptor summary. |
| `FILES` | `( -- )` | List indexed summaries for the first eight registered descriptors, not every `FILE`. |

The admitted I/O domain requires ordinary nonnegative values no greater than
`INT64_MAX`; nonwrapping `max_sectors*512`, `cursor+len`, and relative-sector
arithmetic; `used <= capacity`; complete ordinary-RAM caller spans; protected,
disjoint descriptor and global scratch storage; and a declared file extent
contained in the currently selected volume. In that domain, `FWRITE` preserves
partial head/tail surroundings with read-modify-write through `FSCRATCH`,
`FREAD` serves partial head/tail bytes by scratch read/copy, and whole middle
sectors transfer directly. In-bounds zero-length operations are no-ops, and
`FREAD` returns zero at or beyond logical EOF.

The implementation does not establish those preconditions. `FILE` permits
file extents to overlap one another or selected-volume filesystem/partition
metadata, and it accepts out-of-volume geometry. `FWRITE` performs only a
wrapping `cursor+len > max*512` check using signed `>`; an ordinary nonwrapping
out-of-capacity request prints `FWRITE: out of space` and returns normally
without an ior or flag. `FREAD` uses signed `<` for its EOF guard. Both paths
then use signed two's-complement `MIN`/`MAX`. High-bit and wrapping inputs are
therefore unqualified as invalid file geometry; the current `FTRUNCATE -1`
behavior, for example, does not define a valid negative-size contract.

Descriptor fields are per-object, but construction/truncate use shared
`FDESC`/`FT-N` and I/O uses shared `FW-*`/`FR-*` plus `FSCRATCH`; the layer is
unlocked and non-reentrant. Per-sector checked locking does not make a
partial-sector read-modify-write or a multi-sector operation atomic. A later
storage abort may leave earlier media writes or destination bytes committed
while descriptor cursor/used metadata remains unchanged. Seeking past EOF
before a write and growing with `FTRUNCATE` expose unchanged old media in
logical holes. No operation allocates media, automatically zero-fills holes or
bytes exposed by truncate/growth, flushes, prevents overlap, or persists
descriptor metadata. Raw accessors and publishers do not validate their
descriptor pointers, and `F.INFO` reads fields sequentially rather than as a
coherent snapshot.

---

## Checked source compilation

`SOURCE-EVALUATE-CHECKED ( addr len -- status )` is the whole-buffer
compiler entry point for hosted editors and build tools.  It splits the
buffer on LF, strips an optional CR, assigns one-based line numbers, and
calls KDOS's checked evaluator for each non-empty physical line.  It stops at
the first failure, so neither later tokens on that line nor later lines are
executed.  At end-of-buffer it checks for an unfinished definition or
cross-line conditional.

What a physical line is, KDOS states once, in two private words.
`_LINE-LEN ( addr rem -- len )` is the bytes before the line's LF, or all
that remains when no LF follows; it finds the LF with BIOS `SCAN`.
`_LINE-TEXT ( addr len -- len' )` is that length without one terminal CR.
This word, the loader's walk of a file and the module prescan all measure
their lines with the two.

| Constant | Value | Meaning |
|----------|-------|---------|
| `EVAL-S-OK` | 0 | Success |
| `EVAL-S-UNDEFINED` | 1 | Undefined token |
| `EVAL-S-LINE-TOO-LONG` | 2 | Physical line is longer than 255 bytes |
| `EVAL-S-DEPTH` | 3 | Evaluator nesting limit exceeded |
| `EVAL-S-UNFINISHED` | 4 | End of buffer left compiler state unfinished |
| `EVAL-S-THROW` | 5 | A nonzero source-level `THROW` was caught; inspect `EVAL-THROW @` |
| `EVAL-S-TOKENS` | 6 | A token file is malformed: its sizes do not account for its bytes, it holds no records, or a record runs past the end, names a slot nothing filled or is no record at all |
| `EVAL-S-MISMATCH` | 7 | A token file does not match this system: it was built for another system (below), a conditional went another way than when it was recorded, or a word took entries out of the dictionary under the replay |

On failure, read `EVAL-STATUS @`, `EVAL-LINE @`, `EVAL-COLUMN @`, and
`EVAL-TOKEN` for token diagnostics, and `EVAL-THROW @` for the exact exception
behind status 5.  Lines are one-based and columns are zero-based.
The token is a stable copy and remains valid after input-source restoration.

BIOS defines `EVALUATE` and an early `EVALUATE-CHECKED` primitive returning
statuses 0–3.  Neither can own `CATCH`, because KDOS later supplies the
execution-context-local `HANDLER` table, and BIOS `EVALUATE` keeps each
caller's input frame outside the return stack, so a `THROW` that crosses it
leaves the frame and the evaluator's depth in place.  Immediately above this
whole-buffer compiler, KDOS deliberately shadows both BIOS words with words of
the same public names.  They share `_EVALUATE-GUARDED`, which hands the
BIOS `EVALUATE` to `_EVALUATION-GUARDED`.  That word notes `EVAL-DEPTH @`,
runs the evaluator it is given under `CATCH`, and on a source exception
invokes `EVALUATOR-UNWIND` down to the depth it noted; the loader's token
walk runs `TOKEN-REPLAY` under the same word.

KDOS's `EVALUATE` rethrows the exception.  Whoever catches it, at any
distance, finds the evaluator at the depth it had when that `EVALUATE` was
entered, and a later `LOAD`, `REQUIRE` or `APP-LOAD` evaluates its file.
KDOS's `EVALUATE-CHECKED` stores the code in `EVAL-THROW` and returns
status 5 normally.  BIOS evaluator frames retain the caller's active input,
its length, and `>IN`, so normal nesting and caught unwinds both restore the
exact caller source.  Status 5 remains sticky while enclosing evaluators
unwind, preventing either the failed source tail or an enclosing line tail
from executing.

Two things lie outside the shadow.  The BIOS's own callers of its
`EVALUATE`, the boot command and `FSLOAD`, reach the BIOS word.  So does any
word compiled before the shadow; KDOS has none.

The loader completes this for a failed load.  `LOAD`, `REQUIRE` and
`APP-LOAD` turn a nonzero status into a `THROW`, and their failure path
clears the status as it rethrows.  A word that catches a failed load, at the
prompt or while a file that called it is still loading, therefore finds the
evaluator as it was before that load: its own line continues, and a later
load evaluates its file.  The code it caught tells the failure, and
`EVAL-LINE`, `EVAL-COLUMN`, `EVAL-TOKEN` and `EVAL-THROW` stay as the
failure left them.  A caller of `EVALUATE-CHECKED` or
`SOURCE-EVALUATE-CHECKED` receives the status as a value instead.  There the
status stays set, as described above, until the outermost evaluation ends
or the caller clears it.

### Token files

A token file is the record of what the interpreter did with a source file:
the words it found, the numbers it converted, and the text each parsing word
took.  BIOS `TOKEN-REPLAY` runs the record through the interpreter's own
found-word and found-number steps, so loading a token file builds the
dictionary its source builds.  `docs/token-modules-proposal-2026-11-11.md`
gives the design, the records and the measurements; `shared/token_form.py`
writes the file for the tools that build images.

The file is a header, the module name its source `PROVIDES`, and the
records:

| Offset | Bytes | Field | Word |
|--------|-------|-------|------|
| 0 | 8 | `MFTOKEN1` | `TOKEN-FILE? ( addr len -- flag )` |
| 8 | 4 | bytes before the records: 64 and the padded module name | `TKF.HEADER` |
| 12 | 4 | cells in the table `TOKEN-REPLAY` keeps found words in | `TKF.SLOTS` |
| 16 | 8 | bytes of records | `TKF.RECORDS` |
| 24 | 8 | bytes of the source | `TKF.SOURCE` |
| 32 | 4 | CRC-32 of the source | `TKF.TEXT-ID` gives it with the length |
| 36 | 4 | CRC-32 of the records, for tools | |
| 40 | 4 | lines in the source | |
| 44 | 2 | bytes of the module name | `TKF.ID ( addr -- id-addr id-len )` |
| 46 | 2 | flags; 1 is `TKF-F-SOURCE-BESIDE` | `TKF.FLAGS` |
| 48 | 8 | `BOOT-ID` of the system the file was built for | `TKF.BOOT-ID` |
| 56 | 8 | reserved, zero | |

`TOKEN-EVALUATE-CHECKED ( i*x addr len -- j*x status )` runs a token file
held in memory as `SOURCE-EVALUATE-CHECKED` runs a source buffer: the same
statuses and data-stack effects, the same check that nothing is left
unfinished, and statuses 6 and 7 besides.  It allocates the table for the
replay and frees it.

`MODULE-TOKENS` is a variable, zero as KDOS starts.  While it is nonzero
`LOAD` and `REQUIRE` look for a path's token form first, at the path with a
`t` added (`util.f`, `util.ft`), and for the path itself when no such file
is there.  A file found either way is replayed when it begins with
`MFTOKEN1` and walked as source otherwise, so a token file may also stand
under its source's own name.  A file found by the added `t` must be a token
file.

**When a token file is used.**  A token file is used when it was built for
this system and, where its source ships beside it, when that source is the
one it was recorded from.  Nothing else enters: not the files loaded before
it, nor their order.

The header's cell at +48 is BIOS `BOOT-ID` of the system the file was built
for, the identity of that system's BIOS and of the file the BIOS loaded
first, which is KDOS.  `TOKENS-CURRENT? ( addr -- flag )` states the first
half of the rule and is its only statement: the cell equals what `BOOT-ID`
gives here.  The second half belongs to the loader, which alone can read
the source: by length and CRC-32, the source beside the file is the one the
header names.

What happens to a file that fails depends on whether its source ships
beside it:

- *No source beside it.*  The load ends.  `TOKEN-EVALUATE-CHECKED` prints
  ` Token form recorded on another system: this volume was built for another
  system` and returns status 7, and the loader prints ` Token file` and the
  file's name and ` cannot be loaded` and throws 7.  Nothing is loaded in
  the file's place.
- *Flag 1, and the source is there*, under the file's name without its last
  letter and in the file's own folder.  The loader reads the source.  When
  the file was built for another system, or the source is not the one the
  header names, it prints ` Token file`, the name and ` is out of date:
  loading its source`, and loads the source.  No other module is affected:
  each is judged by its own file.

A token file that cannot be replayed ends the load in the same way wherever
it stands, since part of it may have run: statuses 6 and 7 from the replay
name the file with ` cannot be loaded` and throw the status.  A file found
by the added `t` that is not a token file is named with ` is not a token
file` and throws 7.  Only the load that read the file names it; the loads
it was nested in rethrow.

A token file with no records only names its module.  It stands on a volume
for a module that the system loads before it mounts the volume, at that
module's path with the `t` added.  `REQUIRE` of the path then finds the
module loaded and reads no further, as it does for any loaded module's
file.  Where the module is not loaded the file is named with ` only names
its module, which is not loaded` and the load throws 7.

Dictionary changes are not automatically transactional. A caller that
snapshots `HERE` and `LATEST` must pass that pair to `DICT-ROLLBACK` on failure,
then call `EVALUATOR-RESET`. That order is intentional: reset clears compiler
bookkeeping but does not move the dictionary pointers or disturb an enclosing
`EVALUATE` frame. The last status and diagnostics survive reset so the UI can
present them afterward.
Like `EVALUATE`, source-level data-stack effects are preserved.

## §7.6 MP64FS Filesystem

The **MP64FS** is a simple on-disk named filesystem with one draft format
marker and uniformly derived geometry through 65536 sectors (32 MiB).  It
supports 128 entries, 23-character names, and two extents per file.  See
`docs/filesystem.md` for the full on-disk format specification.

### Key Concepts

- **Superblock** (sector 0) — magic number `"MP64"`, marker, geometry
- **Bitmap** (starting at sector 1) — one bit per sector; count is
  `ceil(total_sectors / 4096)`
- **Directory** (the next 12 sectors) — 128 entries × 48 bytes each
- **Data area** — begins immediately after the derived directory

### Hosted Filesystem Frontier

The native hosted `MP64FS-VALID?` returns literal `1` or `0` after up to three
raw checked reads and the executable BIOS's narrow geometry/metadata
predicate. Ordinary admitted `FS-LOAD` now exercises it before publishing
KDOS caches. It still does not select a KDOS volume or make its reads a
coherent same-image content snapshot.

The hosted simulator's contiguous unchanged-source coverage reaches `kdos.f`
EOF at line 9958. The foundation through line 5198 allocates `FS-SUPER`,
`FS-BMAP`, and `FS-DIR`; installs provisional `FS-TOTAL = 2048`,
`FS-BMAP-N = 1`, and root `CWD = 255`; and publishes the geometry, bitmap,
first-fit, and packed-entry helpers. It performs no storage I/O or validation
and leaves `FS-OK = 0`. Those defaults and cold-cache bytes are construction
state, not a claim that a filesystem is mounted. The three
`VARIABLE ... ALLOT` declarations each reserve seven bytes beyond their 512-,
8192-, and 6144-byte operational windows; the source does not explicitly
clear the `ALLOT` tails.

Exact unchanged lines 5199–5281 add the four lifecycle definitions in 83
lines and 2,999 bytes. Loading them has no side effects; focused execution
qualifies raw-binding load, ordered cache synchronization, conditional
autoload, and metadata-only formatting on pathless in-memory media.

Exact unchanged lines 5282–5349 add `.FTYPE`, `DIR`, and `CATALOG` in 68
lines and 2,167 bytes, with SHA-256
`c3c831bc183ee999c8b5a0d1fb4edd169890be1e5fa44ad726d3025923fdb3b7`.
Loading them only installs three definitions and their inline strings.
Focused execution qualifies pathless listing from the cached directory and
bitmap; it is not file-backed persistence evidence.

Exact unchanged lines 5350–5472 add five colon definitions through `RENAME`
and six scratch variables in 123 lines and 4,020 bytes, with SHA-256
`a890bfaabc682f1c6d9b71ccbbcc5767d4184da1184ea363b87754496ae9c028`.
Load initializes those variables to zero without reading the epoch, parsing a
name, touching filesystem state or media, syncing, or publishing output.
Focused execution qualifies lookup and metadata mutation only on pathless
in-memory media in the safe domain described below.

Exact unchanged lines 5473–5500 add `CAT-SLOT` and `CAT` in 28 LF lines and
838 bytes, with SHA-256
`e645378a2f4a6a6f5e5e46716a9d12513397bdfa6ec441aba9af51d36ff86f23`
and Git blob `2d20b05dc5ca8deaf1c8ca28f80d2d36a66634e5`. Loading zeroes `CAT-SLOT`
and installs the colon body and inline strings without parsing, ensuring the
filesystem, accessing cache or media, updating diagnostics, or publishing
output. Focused execution qualifies only the bounded primary-extent domain
described below.

Exact unchanged lines 5501–5535 add `LF-BEST`, `LF-RUN`,
`FS-LARGEST-FREE`, and `FS-FREE` in 35 LF lines and 984 bytes, with SHA-256
`6ad3b135d3b2b69f651814349899f507d56dde4c876c8be9e0cd7aefd4a1d75c`
and Git blob `1884c81ba2b8aa48082d472250f13a2265fd1def`. Loading zeroes the scratch and
installs two colon bodies and their inline strings without ensuring the
filesystem, scanning cache, touching media or diagnostics, or publishing
output. Focused execution qualifies cache-only reporting in the valid-geometry
domain described below.

Exact unchanged lines 5536–5578 add `SB-SLOT`, `SB-DESC`, `SAVE-BUFFER`,
`LB-SLOT`, `LB-DESC`, and `LOAD-BUFFER` in 43 LF lines and 1,317 bytes, with
SHA-256
`7b4511333822c8f4aca8e3fd0768fa520d72e398a14529240bf6e66792627104`
and Git blob `8b4645f16c7ac2f21036282a896b7ede6bad16b0`. Loading zeroes the four
scratch variables and installs the two colon bodies and inline strings. It
does not ensure or parse, dereference a Buffer, touch cache or media, update
diagnostics, flush, or publish output. Focused execution qualifies only the
single-primary-extent Buffer domain described below.

Exact unchanged lines 5579–5674 add the fixed FD pool, cached `OPEN`,
used-metadata `FFLUSH`, and final auto-flushing `FCLOSE` in 96 LF lines and
3,397 bytes, with SHA-256
`16637705bd8d26e0e92b14605ba0e4e772ec2d5d5c9eb02bbd107714c8650c78`
and Git blob `e01ffa80d946b2cddd50e37bcefd9421a1b8dbb9`. Its 14 definitions are
`FD-MAX`, `FD-SLOT-SZ`, `FD-POOL`, `FD-SLOT`, `FD-ALLOC`, `(FCLOSE-NOFS)`,
`FCLOSE`, `FD-FILL`, `OP-SLOT`, `(OPEN)`, `OPEN`, `F.SLOT`, `FFLUSH`, and
`(FCLOSE)` in source order. Loading zero-fills the 1,152-byte pool and zeroes
`OP-SLOT`; it binds `FCLOSE` first to `(FCLOSE-NOFS)` and finally to
`(FCLOSE)`, and binds `OPEN` to `(OPEN)`. It performs no ensure, parse,
filesystem/cache/media I/O, sync, flush, diagnostic update, or output.

| Word | Stack Effect | Admitted behavior |
|------|--------------|-------------------|
| `FS-DIR-START` | `( -- sector )` | Derive `1 + FS-BMAP-N`. |
| `FS-DSTART` | `( -- sector )` | Derive the first data sector, `13 + FS-BMAP-N`. |
| `BIT-MASK` | `( bitpos -- mask )` | Compute a cell-width `1 << bitpos`; bitmap callers pass only `0..7`. |
| `BIT-FREE?` | `( sector -- flag )` | Test the corresponding cached bitmap bit. |
| `BIT-SET` / `BIT-CLR` | `( sector -- )` | Mutate the corresponding cached bitmap bit. |
| `FF-FULL?` | `( sector -- flag )` | True when the sector starts a bitmap byte whose eight sectors are all allocated and all below `FS-TOTAL`. |
| `FIND-FREE` | `( count -- sector \| -1 )` | Return the first complete free run in `[FS-DSTART, FS-TOTAL)` without reserving it; a byte `FF-FULL?` accepts is passed in one step. |
| `DIRENT` | `( slot -- addr )` | Address one of the 128 packed 48-byte cache entries. |
| `DE.SEC` … `DE.EXT1-CNT` | `( de -- value )` | Read the packed little-endian directory fields. |
| `FIND-FREE-SLOT` | `( -- slot \| -1 )` | Return the first entry whose name byte zero is zero. |

The admitted helper domain assumes validator-approved geometry
(`1 <= FS-BMAP-N <= 16`, `13 + FS-BMAP-N < FS-TOTAL <= 65536`), an in-range
sector, a positive `FIND-FREE` count, a `DIRENT` index in `0..127`, and
complete cache spans. The helpers do not check `FS-OK`, bounds, or geometry.
Equal or reversed geometry bounds can drive `FIND-FREE`'s ordinary `DO` across
the modulo 64-bit cell space. Its `+LOOP` ends only when the index equals
`FS-TOTAL`, so it steps eight sectors only over a byte that lies wholly below
`FS-TOTAL`; the result and the `FF-*` scratch are those of a search one
sector at a time. Nonpositive and high-bit run counts are separately
unqualified and can produce nonsensical results under the source's signed
comparison, although valid geometry still bounds that scan. `FIND-FREE` uses
shared `FF-*` scratch and is not reentrant. `FIND-FREE-SLOT` deliberately
checks only `name[0]`. Canonical producers zero all 48 bytes of a free entry,
but the BIOS validator likewise ignores the remaining 47 bytes once the first
byte is zero; full-zero tails are not validator-enforced.

There is also a source-comment discrepancy at line 5090: the directory layout
calls `mtime` “seconds since boot,” while the later unchanged `TICKS@` computes
`EPOCH@ 1000 /`, i.e. Unix epoch seconds. The on-disk specification and
executable producer agree on epoch seconds; the simulator does not reinterpret
the field to preserve the stale comment.

### File Type Codes

| Code | Name | Typical Use |
|------|------|-------------|
| 0 | free | Empty directory slot |
| 1 | raw | Binary data |
| 2 | text | Plain text |
| 3 | forth | Forth source code |
| 4 | doc | Documentation topic |
| 5 | data | Structured data |
| 6 | tutorial | Step-by-step lesson |
| 7 | bundle | Pipeline bundle convention (unrestricted Forth source) |
| 8 | directory | Parent for hierarchical entries |
| 9 | stream | Circular stream data |
| 10 | link | Symbolic link target |

### Words

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `FS-LOAD` | `( -- )` | Clear `FS-OK`, force the singleton raw binding, ask BIOS to validate accepted marker-1 geometry and metadata, then cache its superblock, bitmap, and directory. A successful load sets `FS-OK`; it does not reset `CWD`. |
| `FS-SYNC` | `( -- )` | If loaded, write bitmap then directory and flush. It does not write the superblock and is not transactional. |
| `FS-ENSURE` | `( -- )` | If `FS-OK` is false and a disk is present, invoke `FS-LOAD`; otherwise do nothing. A true marker is not revalidated. |
| `FORMAT` | `( -- )` | **Initialize fresh filesystem metadata** using the attached capacity: write marker-1 geometry, mark metadata sectors, clear the directory, and flush. It does not wipe data sectors and is not transactional. |
| `.FTYPE` | `( type -- )` | Print `free`, `raw`, `text`, `forth`, `doc`, `data`, `tut`, `bdl`, `dir`, `stream`, or `link` for codes 0 through 10; otherwise print `?` and the signed value in the current `BASE`. |
| `DIR` | `( -- )` | List entries whose parent is `CWD`, showing name, size, and type, followed by a free-space summary. |
| `CATALOG` | `( -- )` | List name, byte size, primary sector count, numeric type, and flags, followed by a free-space summary. It does not print the start sector. |
| `FIND-BY-NAME` | `( -- slot \| -1 )` | Return the first occupied entry in `CWD` whose complete 24-byte name equals `NAMEBUF`; caller must populate its zero-padded bytes first. It does not check `FS-OK`. |
| `TICKS@` | `( -- seconds )` | Apply signed `/ 1000` to the explicit deterministic `EPOCH@` millisecond cell. |
| `MKFILE` | `( nsectors type "name" -- )` | Reserve one positive contiguous primary run, construct an empty entry, timestamp it, then sync. A name longer than the 23 bytes an entry holds is refused (`Name too long`) before anything changes. It does not initialize data sectors or validate its type/count domain. |
| `RMFILE` | `( "name" -- )` | Clear both cached extent runs and the complete entry, then sync. It does not wipe payload and is unsafe for a directory's zero primary count. |
| `RENAME` | `( "oldname" "newname" -- )` | Replace only the 24-byte cached name and sync. It retains `mtime`, rejects the same name as taken, refuses a new name longer than 23 bytes (`Name too long`), and does not validate an empty replacement. |
| `CAT` | `( "name" -- )` | Read the complete primary extent into unreserved `HERE`, then emit exactly `DE.USED` bytes with LF converted to CRLF. It does not advance `HERE`, read a secondary extent, type-check, or append a newline. |
| `FS-LARGEST-FREE` | `( -- sectors )` | Without an `FS-OK` gate, reset global scratch and return the largest clear run in the cached data-sector bitmap. |
| `FS-FREE` | `( -- )` | Ensure the filesystem, then report cached total free sectors/bytes, largest run, and global occupied-entry count/max. |
| `SAVE-BUFFER` | `( buf "name" -- )` | Write the complete primary allocation from `B.DATA`, store low-u32 `B.LEN` as cached `used_bytes`, then sync. It does not follow a secondary extent or update `mtime`/CRC. |
| `LOAD-BUFFER` | `( buf "name" -- )` | Read the complete primary allocation, including padding, into `B.DATA`. It does not change `B.LEN`, Buffer metadata, or file metadata. |
| `FD-SLOT` | `( n -- addr )` | Compute an unchecked 72-byte pool-slot address. |
| `FD-ALLOC` | `( -- fdesc \| 0 )` | Mark and return the lowest free slot's `slot + 8`, retaining its payload; return zero when all 16 headers are busy. |
| `F.SLOT` | `( fdesc -- slot )` | Read the cached directory-slot snapshot at fdesc `+32`. |
| `OPEN` | `( "name" -- fdesc \| 0 )` | Ensure and find a cached name, allocate the lowest FD, and snapshot its directory fields with cursor zero; return zero on gate, miss, or exhaustion. |
| `FFLUSH` | `( fdesc -- )` | Store low-u32 `F.USED` into the cached entry selected by `F.SLOT`, then call `FS-SYNC`; it does not write payload. |
| `FCLOSE` | `( fdesc -- )` | Ignore zero; when `FS-OK` is true flush used metadata before release, otherwise silently release without persistence. |
| `LOAD` | `( "path" -- )` | Resolve a Forth source path through the current module source, which is KDOS's MP64FS unless another is selected, read the file, check every physical-line evaluation and final compiler state, and commit only complete source. |
| `MODULE-SOURCE!` | `( source -- )` | Select the module source that later `LOAD` and `REQUIRE` use. Core 0 only. The records and the four operations a source supplies are defined in `module-source-contract.md`. |
| `FS-MODULE-SOURCE` | `( -- source )` | The built-in module source: the MP64FS volume KDOS mounted at boot. `MODULE-SOURCE` holds it at startup. |
| `SOURCE-EVALUATE-CHECKED` | `( addr len -- status )` | Compile a complete in-memory source buffer with deterministic status and diagnostics; stop at first failure. |
| `PWD` | `( -- )` | Print root or at most the eight path components nearest CWD. It does not ensure/check the filesystem. |
| `CD` | `( "component" -- )` | Move to exact `..`, root `/`, or one direct type-8 child; embedded slash syntax is not resolved. |
| `MKDIR` | `( "component" -- )` | Create a metadata-only type-8 child in the lowest logically free slot, then sync. A component longer than 23 bytes is refused (`Name too long`). |
| `RMDIR` | `( "component" -- )` | Clear and sync one direct empty type-8 child; nonempty rejection leaks the target slot cell. |
| `DIRENT` | `( n -- addr )` | Address of directory entry *n* in the RAM cache (for low-level access). |

`FS-LOAD` clears `FS-OK`, destructively binds raw storage, delegates to the
BIOS validator, then reads superblock/geometry, bitmap, and directory in that
order. Only complete success sets `FS-OK`; `CWD` is retained. Validation and
cache reads do not share one lock or generation-bound snapshot, the reread
superblock is not revalidated, and a late abort can leave the binding,
geometry, and earlier caches published.

`FS-SYNC` writes bitmap then directory and flushes without writing the
superblock or rolling back earlier writes. A non-stale late failure may retain
true `FS-OK`; a stale compatibility result clears it. `FS-ENSURE` is silent
for false-plus-absent and never revalidates a true marker.

`FORMAT` clears `FS-OK`, destructively binds raw storage, accepts capacities
15 through 65,536, publishes geometry, then writes superblock, active bitmap,
and directory before flushing. Only flush success publishes true `FS-OK` and
root `CWD`. Failure retains constructed caches and any earlier media writes;
data sectors and the inactive bitmap-cache tail are untouched.

`.ZSTR` consumes its address before reading, publishes nonzero bytes one at a
time, stops without publishing the first NUL, and has no hidden length limit.
It does not sanitize or escape control bytes. If a later byte read faults, its
UART prefix remains visible. The BIOS validator accepts an occupied name
without a NUL in its 24-byte field, so unchanged `DIR` and `CATALOG` can then
publish adjacent entry bytes. Hosted listing admission requires canonical
producer-terminated names; it does not repair that validator gap.

`DIR` and `CATALOG` read occupied direct children of `CWD` from the global
cache and count free bitmap bits over `[FS-DSTART, FS-TOTAL)`. `DIR` publishes
`DE.USED`, compact `.FTYPE` output, and `/` for type 8. `CATALOG` publishes
`DE.USED`, only the primary `DE.COUNT`, numeric type, and flags. All numeric
fields use signed `.` in the current `BASE`. Neither command revalidates an
already-true `FS-OK`, so an absent or replaced attachment can leave stale
cache output eligible.

The hosted RTC surface is one runtime-local explicit epoch register at MMIO
`+0xB08..+0xB0F`. It defaults to zero, advances only through a host request or
direct write, wraps modulo 64 bits on host advance, and never consults host
wall time. A low-byte read latches the current eight-byte little-endian value;
`EPOCH@` performs that byte sequence. `MS@`, automatic time, uptime, calendar,
alarm, control, and realtime behavior remain unqualified. `TICKS@` uses signed
division; for admitted positive values it discards milliseconds, returns a
full cell, and `MKFILE` stores only its low 32 bits in the entry.

`FIND-BY-NAME` compares all 24 bytes and returns the first matching slot in
`CWD`. Because the validator accepts duplicate names and stale nonzero bytes
after a visible NUL, the visible spelling can fail lookup or a lower exact slot
can shadow later entries. The admitted mutation domain requires a nonempty
canonical component, a positive in-range primary run, a non-directory valid
type, a parent that is valid in the current cache, and disjoint exclusively
owned extents. `FS-LOAD` does not reset `CWD`, so a parent retained from a
previous image can make a new entry invalid on the next load.

`MKFILE` mutates bitmap and directory cache before `FS-SYNC`, records
`used_bytes = 0`, leaves the secondary extent zero, and does not wipe the
claimed sectors. An empty name instead allocates sectors while leaving the
entry visibly free; type 8 with a positive allocation is not a valid directory.
`RMFILE` clears both extent runs and the entry without erasing data. Its zero
primary-count `DO` makes directory deletion unsafe, and validator-accepted
overlapping extents let it free bits another entry still references.

`RENAME` changes no metadata other than the name, including no `mtime` update.
An empty new name hides the entry without freeing sectors. All three mutation
words change cache before `FS-SYNC` writes bitmap, directory, then flushes.
Late failure retains cache and possibly earlier media effects while non-stale
failure can retain true `FS-OK`; retry can short-circuit on the changed cache.
The state and scratch are global and unlocked.

If no filesystem is available, these commands return before consuming their
parsed name tokens, leaving them to the outer evaluator. An old-name miss in
`RENAME` likewise leaves the proposed new token. Those parser defects, empty
names, directory deletion, stale parents, and overlapping extents remain
outside the safe hosted domain.

`CAT` separately checks filesystem availability before parsing, a lookup miss
before metadata, and zero `DE.USED` before file I/O. These exits respectively
leave the filename token unconsumed and print `No filesystem`, print `Not
found` with the parsed name, or print `(empty file)`; each terminates with CRLF,
and miss/empty perform no data read. A nonempty match issues a generation-bound
read of all primary `DE.COUNT` sectors at `DE.SEC` into the unreserved current
`HERE` without advancing it. It then emits exactly `DE.USED` bytes, converting
LF to CRLF but passing every other byte, including CR, NUL, and ESC, unchanged.
It adds no trailing newline. A read failure aborts before content output, while
a partial lower-level DMA can retain its scratch prefix and diagnostics.

The admitted domain requires a stable mounted generation, a canonical matched
non-directory file, one small positive primary extent, no secondary extent,
`DE.USED <= DE.COUNT * 512`, and a complete unused mapped DMA span at `HERE`.
The word enforces none of the type, capacity, or scratch bounds. It ignores
the validator-approved secondary
extent, so a two-extent file crossing the primary boundary instead emits stale
unread bytes after the DMA span. `CAT-SLOT`, parser buffers, storage diagnostics,
and the unreserved `HERE` scratch are global and unlocked. The `CAT` fixture
ends at line 5500; blank line 5501 leads into the admitted free-space reporting
fixture.

`FS-LARGEST-FREE` resets `LF-BEST` and `LF-RUN`, then reads every cached bitmap
bit in `[FS-DSTART, FS-TOTAL)`. Updating the best on each clear bit includes a
trailing run. It has no `FS-OK` check or output. `FS-FREE` first ensures and
checks the filesystem; failure prints `No filesystem` and returns before either
scan, preserving prior `LF-*` values. Success separately counts clear bits,
invokes the largest-run helper, and counts all 128 entries whose first name
byte is nonzero. That occupied count ignores `CWD`, includes directories and
all parents, and is labeled `files` in the unchanged output. It prints free
sectors, their byte product, largest contiguous sectors, and occupied/max using
signed `.` in the current `BASE`.

The admitted reporting domain requires validator-approved positive geometry
and complete cached bitmap/directory spans. Direct helper use does not establish
those preconditions; invalid ordinary-`DO` bounds remain excluded.
`FS-ENSURE` trusts already-true `FS-OK`, so detached or replaced media can leave
stale cached results eligible without I/O. The two bitmap scans, directory
scan, and global `LF-*` scratch are unlocked and not one coherent allocation
snapshot. This adds no allocator, ownership validation, repair, compaction, or
persistence claim.

`SAVE-BUFFER` and `LOAD-BUFFER` both run `FS-ENSURE` and test `FS-OK` before
storing their descriptor or parsing a filename. The no-filesystem exit drops
the descriptor, leaves the name token for the outer evaluator, prints `No
filesystem`, and preserves all four `SB-*`/`LB-*` scratch cells. A miss occurs
after the descriptor is stored, parsing fills the global name state, and the
slot scratch becomes `-1`, but before any Buffer dereference or storage I/O.
The save miss includes `(create with MKFILE first)`; the load miss does not.

A match transfers all `DE.COUNT` primary sectors at `DE.SEC`; `DE.USED` does
not limit the transfer and neither word follows `DE.EXT1-SEC` or
`DE.EXT1-CNT`. `SAVE-BUFFER` first makes the generation-bound payload write
from `B.DATA`, then stores the low 32 bits of cell-sized `B.LEN` in cached
`used_bytes`, then calls ordered, nontransactional `FS-SYNC`. Name, extents,
type, flags, parent, `mtime`, and CRC are retained, so the payload can make the
stored CRC stale and there is no automatic timestamp update. Payload failure
happens before the metadata update but can leave a partial media prefix; a
bitmap, directory, or flush failure during sync can leave payload and metadata
partly published with changed cache state. Only complete success prints the
saved `B.LEN`.

`LOAD-BUFFER` reads the full primary allocation into `B.DATA`, including tail
padding beyond `DE.USED`, while leaving `B.LEN`, every other Buffer field, and
all file metadata unchanged. A failed generation-bound read prints no success
line but can leave a partial Buffer prefix. Its success message reports cached
`DE.USED`, not the transfer size. Both success numbers use signed `.` in the
ambient `BASE`.

The source uses `B.LEN` rather than `B.BYTES` for save metadata and output;
with multi-byte elements it stores an element count mislabeled as bytes while
still transferring whole sectors. Safe ordinary-constructor use therefore
requires byte width, `B.LEN = B.BYTES = DE.COUNT * 512`, and a complete mapped
`B.DATA` span readable for save or writable for load. `B.LEN` must represent
the intended unsigned 32-bit field, and save requires a writable selected
volume. The filesystem also must remain mounted to
the same generation, and the canonical matched non-directory entry must have
one positive in-range primary extent and no secondary extent. The source does
not enforce these constraints or per-entry read-only/system flags. Scratch
variables, parser state, cache, and
storage diagnostics are global and unlocked. This is primary-extent Buffer I/O,
not general two-extent persistence, CRC maintenance, or transaction recovery.

The FD pool contains 16 fixed 72-byte slots. The fdesc returned to callers is
eight bytes past the slot base so the pre-existing `F.*` accessors keep their
offsets:

| Slot offset | fdesc offset | Field |
|---:|---:|---|
| `+0` | — | `in_use`: zero free, `-1` allocated |
| `+8` | `+0` | primary start sector |
| `+16` | `+8` | maximum primary sector count |
| `+24` | `+16` | used bytes |
| `+32` | `+24` | cursor |
| `+40` | `+32` | cached directory slot |
| `+48` | `+40` | secondary start sector |
| `+56` | `+48` | secondary sector count |
| `+64` | `+56` | reserved |

`FD-ALLOC` scans from slot zero upward, marks the first zero header `-1`, and
returns its fdesc. Exhaustion returns zero. Allocation never clears the eight
payload cells. `FD-FILL` overwrites the seven cells through secondary count
from the directory cache, setting cursor to zero, but leaves reserved `+56`
alone. Consequently the reserved cell starts zero after the pool's load-time
fill and survives all subsequent fill, close, and reuse operations. The named
`(FCLOSE-NOFS)` body remains callable after final rebinding: zero is a no-op,
and nonzero clears only `fdesc - 8` with no flush or payload clearing.

Final deferred `OPEN` ensures and checks the filesystem before parsing. A
failed gate returns zero and prints `No filesystem`, while leaving the filename
token and `OP-SLOT` unchanged. A name miss sets `OP-SLOT = -1`, prints the name,
and returns zero before allocation. Exhaustion retains the matched slot in
`OP-SLOT`, prints `No free FD slots`, and returns zero. Success chooses the
lowest free fdesc, snapshots primary and secondary coordinates, used count,
and directory slot, resets its cursor, and prints nothing. When `FS-OK` is
already true, these paths use only parser/cache/pool state and perform no
storage or payload I/O; `FS-ENSURE` may run `FS-LOAD` when the marker begins
false.

The descriptor is a mutable snapshot, not an open-file identity. `OPEN` does
not check file type or flags, reject directories, capture the selected storage
binding/generation, revalidate a true `FS-OK`, prevent several descriptors for
one entry, or coordinate their independent cursor/used values. A directory
mutation, reload, or volume replacement can stale it, and close order among
duplicate opens can overwrite a newer used count. Copying secondary extent
coordinates into the structure qualifies only the snapshot layout; no
multi-extent `FREAD`, `FWRITE`, or other content I/O is admitted here.

`FFLUSH` rejects false `FS-OK` before dereferencing its argument, printing
`FS not loaded` and returning without I/O. Otherwise it copies only the low 32
bits of `F.USED` into cached `used_bytes` for `F.SLOT`, then invokes
nontransactional `FS-SYNC`. It leaves the descriptor allocated, writes no file
payload, and retains every other directory field, including `mtime`, CRC, and
flags. It checks neither descriptor/directory-slot validity nor used against
allocated capacity; `L!` truncates the cell to low u32. Cache mutation occurs
before bitmap/directory writes and flush, so an abort can leave changed cache
and partially published media.

Final deferred `FCLOSE` returns immediately for zero. With true `FS-OK`, it
calls `FFLUSH` and clears the in-use header only after a successful return; an
abort leaves the slot allocated despite any cache/media prefix. With false
`FS-OK`, it silently skips persistence and releases the slot. Release never
clears descriptor/reserved cells or file payload. No allocator/close/flush
operation validates pool membership, alignment, allocation state, or directory
identity. Lowest-first address reuse therefore permits stale-handle ABA: an old
fdesc can flush or close a new occupant. The pool, `OP-SLOT`, parser/cache
state, and deferred vectors are global and unlocked. The contiguous frontier
continues through complete §9 screen registry, widget, dispatch, registration,
handler, and event-loop source, then §10 Data Ports, the §11 placeholder, §12
Dashboard, §13 Help, §15 Pipeline Bundles, §18 Ring Buffer Primitives, and §19
Hash Table Primitives through line 9447, followed by §20 Module System through
line 9917 and final §14 Startup through EOF line 9958.

**Example — filesystem operations:**
```forth
DIR                          \ list all files
CAT getting-started          \ print a file's contents
4 4 MKFILE my-notes          \ create a 4-sector file of type "doc"
0 1 512 BUFFER disk-page      \ one full sector of byte-width backing
1 5 MKFILE my-data            \ matching one-sector data file
disk-page SAVE-BUFFER my-data \ save the complete primary allocation
LOAD my-script.f             \ resolve and evaluate an MP64FS Forth source
FS-FREE                      \ check remaining space
```

---

### §7.6.1 Filesystem Encryption

Optional at-rest encryption for MP64FS files, intended to use AES-256-GCM.
It operates on OPEN'd file descriptors and uses a system-level key stored in
`FS-KEY`. The wrappers rely on the shared AES engine's ambient key mode, so the
qualified AES-256 path requires that mode to be clean/default. The IV is
derived deterministically from the file's directory slot number.

On-disk layout of an encrypted file:
- Sectors contain: ciphertext over a 16-byte-rounded physical prefix `||` one 16-byte GCM tag
- `used_bytes` in directory = original plaintext length (unchanged)
- `flags` bit 2 = encrypted

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `FS-KEY!` | `( addr -- )` | Copy 32-byte encryption key into `FS-KEY`. |
| `ENCRYPTED?` | `( fdesc -- flag )` | True (-1) if file has the encrypted flag set. |
| `FENCRYPT` | `( fdesc -- result... )` | Encrypt an open file in-place. Returns 0 on success/no-op, -1 for capacity or first-allocation failure, and malformed `0 -1` on second-allocation failure. Storage/sync failures throw. |
| `FDECRYPT` | `( fdesc -- result... )` | Authenticate and decrypt in-place. Returns 0 on success/no-op, -1 for authentication or first-allocation failure, and malformed `0 -1` on second-allocation failure. Storage/sync failures throw; authentication failure leaves disk/cache state unchanged. |

**Example:**
```forth
CREATE my-key 32 ALLOT   my-key 32 0 FILL   my-key FS-KEY!
OPEN secret              \ -- fdesc
DUP ENCRYPTED? .         \ 0 (not encrypted)
DUP FENCRYPT .           \ 0 (success)
FCLOSE                   \ release FD back to pool
```

The executable implementation is a single whole-file GCM transaction over a
primary contiguous extent, not per-sector encryption. It zeroes its staging
buffer and then reads whole sectors, so bytes from `used_bytes` through the
next 16-byte boundary are existing physical file slack rather than guaranteed
zero padding. The IV contains only the little-endian directory slot and four
zero bytes. Encrypting again after decrypt/flag-clear, or reusing a slot under
the same key, therefore repeats a GCM nonce; a direct call while flagged is a
no-op. File metadata is not authenticated as AAD. The source also trusts the
shared AES engine's ambient key mode, has no key-set check, ignores secondary
extents, omits the decrypt-side capacity check, and never checks AES status
after encryption before trusting the returned output and tag.

Payload and metadata updates are ordered but nontransactional. Disk, AES, or
sync exceptions after allocation leak both unwiped DMA buffers; key, IV, and
freed plaintext/ciphertext scratch persist. A failed second DMA allocation
does free the first allocation but returns two cells, `0 -1`, rather than the
documented single flag. The wrapper also ignores the MP64FS readonly flag;
lower storage layers still enforce volume bounds, media generation, and device
write protection. The detailed source comment says an unencrypted file
returns -1, while the executable early no-op returns 0; an encrypted empty file
returns 0 without clearing its flag. These are current source discrepancies,
not guarantees a caller should build new secure storage around.

---

### §7.6.2 Subdirectory Navigation

Runtime navigation uses the one-byte parent field in the flat MP64FS directory
cache. Root is 255; a non-root value is a directory-entry slot.

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `PWD` | `( -- )` | Print root or the retained current path with leading/trailing `/`. |
| `CD` | `( "component" -- )` | Move to exact `..`, root `/`, or one direct type-8 child component. |
| `MKDIR` | `( "component" -- )` | Create a metadata-only type-8 child in the lowest logically free slot and sync. A component longer than 23 bytes is refused (`Name too long`). |
| `RMDIR` | `( "component" -- )` | Clear and sync one direct empty type-8 child; the nonempty rejection has the stack discrepancy below. |

`PWD` does not call `FS-ENSURE`: root prints ` /` even without mounted media,
while non-root operation trusts CWD and the cached parent graph. It walks until
parent 255 but retains only the first eight slots nearest CWD, so a deeper path
silently omits its highest ancestors. Each displayed component ends in `/`.

`CD`, `MKDIR`, and `RMDIR` call `FS-ENSURE` and check `FS-OK` before parsing;
a failed gate leaves the would-be operand for the outer evaluator. Exact `..`
in `CD` moves to the cached parent except at root, exact `/` moves to root, and
every other token is a single exact current-directory lookup that must have
type 8. Despite older examples that show `CD /tools/crypto`, this word does not
call `_RESOLVE-PATH`; embedded slash syntax and `.` are ordinary component
bytes and normally miss. Successful CD is volatile and performs no sync or
storage command.

`MKDIR` rejects the first existing exact sibling, chooses the lowest entry whose
`name[0]` is zero, clears all 48 bytes, copies the zero-padded 24-byte NAMEBUF,
sets type 8 and the low CWD parent byte, and stores low-u32 epoch seconds as
mtime. `RMDIR` requires a direct type-8 child and scans all occupied entries
for children before clearing it. Both successful mutations use ordinary
`FS-SYNC` (unchanged bitmap write, complete directory write, then flush), do
not allocate/free data sectors, and do not update a parent mtime.

The executable edge behavior is intentionally documented rather than hidden.
A validator-accepted parent cycle makes `PWD` nonterminating, and a 24-byte
non-NUL name lets `.ZSTR` read beyond the packed field. Empty `MKDIR` writes
type/parent/mtime into a slot whose zero first name byte still makes it
logically free. A token longer than 23 bytes matches no entry, and MKFILE,
RENAME and MKDIR refuse it. Names `..` and `/` are accepted for creation but are shadowed
by CD's operators. Validator-accepted duplicate siblings are first-slot-wins.
MP64FS readonly/system policy bits are ignored. Cache is mutated before
nontransactional sync, and a late failure can retain partial
publication. On a nonempty-directory rejection, `RMDIR` drops only one of two
target-slot copies and returns with `( -- slot )` instead of a clean stack.
Shared CWD, NAMEBUF/PATHBUF/PN-LEN parser state, `_PWD-STK`, and cache state are
unlocked.

---

## §7.7 Documentation Browser

A built-in paging reader for content stored in MP64FS. Type 4 and 6 classify
documentation and tutorial entries for the global listing words; the two named
display wrappers themselves do not enforce those types.

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `TOPICS` | `( -- )` | Globally list occupied type-4 names, ignoring CWD and parent. |
| `LESSONS` | `( -- )` | Globally list occupied type-6 names, ignoring CWD and parent. |
| `DOC` | `( "name" -- )` | Use ordinary current-directory `OPEN`, page from the descriptor cursor, then close on normal success. |
| `TUTORIAL` | `( "name" -- )` | Behaviorally identical to `DOC`; no tutorial-type check is made. |
| `DESCRIBE` | `( "word" -- )` | Globally find the lowest-slot, case-sensitive type-4 filename match and display it. |
| `SHOW-FILE` | `( fdesc -- )` | Reset pagination and display from the incoming cursor to logical EOF without closing. |
| `OPEN-BY-SLOT` | `( slot -- fdesc \| 0 )` | Snapshot the supplied occupied slot into the lowest free FD without ensuring or validating the slot. |

The exact unchanged source is lines 6361–6491: 131 LF records and 3,945
bytes, SHA-256
`442e5e39598d71a589bf19d6345c5bb042d678ba9f51607a878ae5030fbdcee6`,
Git blob `242fc879957ba14f3a00b3284e8af921a4fa365c`. Its 13 definitions
reserve raw `DOC-BUF`, zero `DOC-LINES`, and publish constants and colon bodies
without load-time filesystem, FD, UART, input, or synchronization effects.

`.DOC-CHUNK` publishes arbitrary bytes, replacing LF with CRLF and retaining a
global line count across chunks. Every twentieth LF emits the DIM/reset prompt,
consumes one `KEY`, emits CRLF, and resets the counter—even if that LF is the
final byte. `SHOW-FILE` resets the count and uses 512-byte `FREAD` calls from
the current cursor. Its “entire file” comment therefore excludes a skipped
prefix. Legacy `FREAD` ignores secondary extents and can publish adjacent
primary-sector bytes for a valid split file.

The high-level wrappers are not read-only at the media interface: successful
display ends in `FCLOSE`, which calls `FFLUSH`/`FS-SYNC`, rewrites bitmap and
directory sectors, and flushes. Neither DOC nor TUTORIAL checks type,
encryption, CRC, or directory status. Encrypted logical bytes are displayed as
ciphertext without the appended tag, and NUL/ESC/control bytes reach the UART
unchanged. DESCRIBE does not inspect dictionary words or file contents; it
compares the parsed/truncated token against complete zero-padded directory
names.

On open failure, DOC, TUTORIAL, and DESCRIBE's final open path leave a zero on
the data stack despite their documented clean effect. A no-filesystem
DOC/TUTORIAL failure occurs before parsing, so the would-be operand remains for
the outer evaluator. Read, input, or close/sync failure can leave partial
output and leak the allocated FD. The safe domain therefore requires canonical
NUL-terminated metadata, positive mapped chunk spans, one-primary-extent
unencrypted content, a writable stable mount for close, enough queued prompt
input, and synchronous non-reentrant execution.

**Example:**
```forth
TOPICS              \ see what docs are available
DOC buffers         \ read the "buffers" documentation
LESSONS             \ see what tutorials are available
TUTORIAL hello-world  \ walk through the hello-world tutorial
DESCRIBE ksum       \ look up documentation for a word
```

---

## §7.8 Dictionary Search

Tools for exploring the Forth dictionary — finding words by pattern and
inspecting recent definitions.

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `WORDS-LIKE` | `( "pattern" -- )` | Walk every raw header newest-first and print ASCII-case-insensitive substring matches, including shadowed duplicates. |
| `APROPOS` | `( "pattern" -- )` | Alias for `WORDS-LIKE`. |
| `.RECENT` | `( n -- )` | Show at most signed-positive *n* raw headers from `LATEST`. |
| `ICONTAINS?` | `( pa pl sa sl -- flag )` | Low-level nested-loop substring search; folds only ASCII `a`–`z`. |
| `ENTRY>NAME` | `( entry -- addr len )` | Return spelling at `entry+9` and low-seven-bit length from flags/length at `+8`. |
| `ENTRY>LINK` | `( entry -- next )` | Fetch the unchecked raw link cell at `entry+0`. |

The exact unchanged source is lines 6492–6574: 83 LF records and 2,682
bytes, SHA-256
`c1c7be64fd2d1c86465edec8f0fd6922c2742c6b77be9267dc7638f7eeb3ce5a`,
Git blob `8335b7ef5566340e7fa1115de27fec9c75f6ae97`. It publishes six
colon definitions and eight zeroed scratch variables. The hosted semantic
headers grow by 398 bytes; differing native code-body sizes are irrelevant to
the link/flags/name fields this source reads. Loading performs no search,
transient `WORD`, UART, filesystem, platform-service, or task action.

`ICONTAINS?` correctly uses `I` for the inner pattern offset and `J` for the
outer candidate offset. Mismatch `LEAVE` exits only the inner loop, while
success removes the live outer frame with `UNLOOP` before `EXIT`. Its four
arguments and the search walker's count/header/pattern state live in global
scratch, so calls are not reentrant. Its signed length comparison is only safe
for ordinary nonnegative spans; arbitrary full-cell lengths can enter wrapping
ordinary-`DO` behavior.

`WORDS-LIKE` leaves its counted pattern in transient bytes at `HERE` and leaves
`WL-PA` pointing there after return. It follows raw links to zero with no cycle
bound and does not deduplicate shadowed names or hide internal definitions.
Malformed lengths can read/print beyond a header, an invalid link can fault
after partial output, and a cycle does not terminate. `.RECENT` uses the same
unchecked headers but its signed-positive count bounds traversal, even through
a cycle. Raw header changes affect these tools while the hosted semantic
lookup index remains metadata-backed; agreement after corruption is not a
compatibility claim.

**Example:**
```forth
WORDS-LIKE buf      \ find all words containing "buf"
WORDS-LIKE pipe     \ find all pipeline-related words
APROPOS task        \ find all task-related words
10 .RECENT          \ show the 10 most recently defined words
```

---

## §8 Scheduler & Tasks

The hosted frontier qualifies unchanged `kdos.f` lines 6575–6788 as a fixed
eight-entry task registry and synchronous run-to-completion executor. Despite
the source comments and names, this prefix does not provide resumable
cooperative tasks, active private stacks, priority scheduling, or preemption.

The exact slice has 214 LF records and 6,935 bytes, SHA-256
`cc28cfab7033390f4efc885cc043feafecc136e913aa34cc6338f7ad1b6a1f4c`,
and Git blob `ccdee7bbf513495f25eb77ad4c0f13f63b07532c`. Its 39 publications are five
constants, nine variables, 24 colon definitions, and deferred
`CORE-CHECKPOINT`. Load sets the task count, current task, scheduler flag,
preemption flag, and spawn count to zero, initializes `TIME-SLICE` to 50,000,
and binds the checkpoint to `_CORE-CHECKPOINT-BOOT`. It executes no task and
touches no timer or other device.

### Task States

| State | Value | Meaning |
|-------|-------|---------|
| `T.FREE` | 0 | Defined, but this prefix never assigns it. |
| `T.READY` | 1 | Assigned by construction and `RESTART`. |
| `T.RUNNING` | 2 | Assigned immediately before synchronous `EXECUTE`. |
| `T.BLOCKED` | 3 | Defined, but this prefix never assigns it. |
| `T.DONE` | 4 | Assigned after normal return, by `KILL`, or by non-suspending `YIELD`. |

### Task Descriptor Layout

```
Offset   Field       Meaning
───────  ──────────  ─────────────────────────────────────
+0       status      T.FREE .. T.DONE
+8       priority    Stored/displayed metadata; never consulted
+16      xt          Execution token (the task body)
+24      dsp_save    Computed nominal midpoint; never installed or read
+32      rsp_save    Always initialized to 0; no return-stack arena exists
+40      name_addr   Always initialized to 0 and never populated
```

`TASK-TABLE` reserves the intended 64 bytes. The spelling `VARIABLE
TASK-STACKS 2047 ALLOT` reserves 2,055 bytes, not the 2,048 stated in its
source comment. A descriptor's nominal DSP is `TASK-STACKS + index*256 + 128`,
which gives only 128 bytes below that point for a downward-growing stack even
if it were installed. It is not installed: all task XTs share the caller's
data stack, return stack, loop frames, task identity, and exception context.

### Words

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `TASK` | `( xt priority "name" -- )` | Append a 48-byte READY descriptor, register it only while `TASK-COUNT < 8`, then define a constant for it. |
| `TASKS` | `( -- )` | Print each registered slot's numeric status, priority, and XT; no name is printed. |
| `SCHEDULE` | `( -- )` | Repeatedly select the first READY table slot and execute its XT synchronously to return. |
| `SPAWN` | `( xt -- )` | Append an anonymous READY descriptor with stored priority 128. |
| `BG` | `( xt -- )` | Execute `SPAWN SCHEDULE` before returning; it is not background execution. |
| `KILL` | `( tdesc -- )` | Force a task to DONE state (cancel it). |
| `RESTART` | `( tdesc -- )` | Reset a DONE task back to READY so it can run again. |
| `SCHED-YIELD` | `( -- )` | On core 0, mark `CURRENT-TASK` DONE and return to the next instruction in the same task body. |
| `YIELD` | `( -- )` | Call `SCHED-YIELD`; it does not suspend or transfer control. |
| `CORE-CHECKPOINT` | `( -- )` | Deferred boot action: clear a manually set global `PREEMPT-FLAG`, then call the same non-suspending `YIELD`. |
| `YIELD?` | `( -- )` | Invoke deferred `CORE-CHECKPOINT`. |
| `FIND-READY` | `( -- tdesc \| 0 )` | Scan from slot zero and return the first READY descriptor, ignoring priority. |
| `RUN-TASK` | `( tdesc -- )` | Set RUNNING, execute inline on the caller's context, then mark the current descriptor DONE after normal return. |
| `TASK-COUNT-READY` | `( -- n )` | Count tasks currently in READY state. |

**Variables:** `TASK-COUNT`, `TASK-TABLE`, `CURRENT-TASK`, `SCHED-RUNNING`,
`PREEMPT-FLAG`, `TIME-SLICE` (default 50000), `TASK-STACKS`, `TDESC-TEMP`,
and `SPAWN-COUNT`.

**Example — synchronous task execution:**
```forth
: blink  ( -- )  ." Blink! " CR ;
: count  ( -- )  10 0 DO I . LOOP CR ;

' blink 100 TASK my-blink    \ priority 100
' count 50 TASK my-count     \ priority 50 (higher)

SCHEDULE              \ run both tasks
\ Output: "Blink!" prints first because it occupies the first table slot;
\         stored priority never reorders the descriptors.

\ Spawn and execute before BG returns:
' blink BG
```

DONE slots are never reclaimed and `TASK-COUNT` is monotonic. A ninth `TASK`
still appends an orphan descriptor and publishes its constant; a ninth
`SPAWN` appends an orphan and advances `SPAWN-COUNT`. Both compute an
out-of-arena nominal DSP. `TASK` registers before its final constant name is
parsed and published, so a late parse or dictionary fault leaves registry
mutation. Descriptor addresses and public count/table state are unchecked. A
task exception can leave its status RUNNING, `SCHED-RUNNING = 1`, and
`CURRENT-TASK` stale; normal completion also does not clear `CURRENT-TASK`.

### Timer Preemption Setup

Exact unchanged lines 6789–6822 contain 34 LF records and 1,143 bytes,
SHA-256
`e55c6bf6e2df1fd6f543105822ac24217083dbeebe94bae0f631ac34d6dcd653`,
and Git blob `a1955ae8ee10c8bee1de5455a55c725d752462ff`. They publish the
zero-initialized `PREEMPT-ENABLED` variable, `PREEMPT-ON`, `PREEMPT-OFF`, and
`_CORE-CHECKPOINT-TIMER`, then rebind deferred `CORE-CHECKPOINT`. Loading
advances the hosted dictionary by 134 bytes but invokes no Timer word;
ordinary evaluation steps can still advance an enabled hosted counter.

Despite the subsection name, this is Timer configuration and a manual
software gate, not preemption. `PREEMPT-ON` writes low-32 `TIME-SLICE` as the
compare value and control 5: enabled plus auto-reload, with IRQ disabled. It
then sets only `PREEMPT-ENABLED`. `PREEMPT-OFF` writes control 1, leaving the
counter enabled while clearing only that software gate. Neither operation
resets or acknowledges retained Timer status or pending IRQ state.

The installed checkpoint never reads the Timer. With its gate disabled it
does not consume even a set `PREEMPT-FLAG`; with the gate enabled it acts only
on that independently populated flag, clears it, and calls the same
non-suspending `YIELD`. Code after `CORE-CHECKPOINT` or `YIELD?` continues on
the caller's stacks. No word in this slice turns a compare match into
`PREEMPT-FLAG`, calls `TIMER-ACK`, suspends a task, or dispatches another XT.
The hosted runtime preserves those unchanged semantics rather than silently
supplying the missing scheduler connection.

---

## §8.1 Multicore Dispatch

Exact unchanged `kdos.f` lines 6823–6986 contain 164 LF records and 5,713
bytes, with SHA-256
`03dc68d356a186f11b63fedd818863e75da51886d6290b38ba2c769325ffa90f`
and Git blob `c919439c3c81cf5e35a270f47b7b122867df6a89`. Their source-order ledger is
`CORE-RUN`, `CORE-WAIT`, `ALL-CORES-WAIT`, `ALL-FULL-WAIT`, `BARRIER`,
`LOCK`, `UNLOCK`, `CORES`, `PAR-PIPE`, `PAR-STEP`, `PAR-CORE`, `PAR-P`,
`PAR-N`, `P.RUN-PAR`, and `P.BENCH-PAR`: ten colon definitions and five
variables. Load zeroes the five eight-byte variable bodies and advances the
hosted dictionary by 415 bytes. It invokes no core, lock, UART, storage, RTC,
or IDL service and leaves both public stacks empty; an already-enabled hosted
Timer counter can still advance with ordinary semantic evaluation steps.

The hosted topology is deliberately one full core. `CORE-STATUS 0` reports
the idle worker slot associated with the primary, not an idle or stopped
primary. Every other core ID is rejected. Direct hosted `WAKE-CORE` fails
without consuming its XT/core operands, creates no secondary context, and
does not resolve or execute its XT.

### Dispatch Words

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `CORE-RUN` | `( xt core -- )` | Rejects core 0 with `Cannot dispatch to self`; negative and `core >= NCORES` values abort as `Invalid core ID`. The one-core profile therefore has no valid source dispatch target and never reaches `WAKE-CORE`. It does not test worker busy state or XT validity on a topology that does have a target. |
| `CORE-WAIT` | `( core -- )` | Polls `CORE-STATUS` with non-suspending `YIELD?`. Core 0 returns immediately in this profile; other IDs fail at the strict BIOS boundary. There is no timeout. |
| `ALL-CORES-WAIT` | `( -- )` | Waits for each secondary core with `CORE-WAIT`, counting them with `NCORES 1 ?DO`; on one core there is none, and it returns at once. |
| `ALL-FULL-WAIT` | `( -- )` | Does the same for the secondary full cores with `N-FULL-CORES 1 ?DO`. |
| `BARRIER` | `( -- )` | Calls `ALL-CORES-WAIT`. It only polls worker XT slots; the source supplies no explicit memory fence. |

These wait words assume a core-0 caller without enforcing it. Because `YIELD?` does not switch contexts, any wait that
does observe a busy slot is a pure busy-spin in the current scheduler model.

### Synchronization Words

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `LOCK` | `( n -- )` | Poll `SPIN@` with non-suspending `YIELD?` until the underlying lock reports success. Same-core reacquisition succeeds but adds no depth. |
| `UNLOCK` | `( n -- )` | Call `SPIN!`. One release after repeated same-core acquisition frees the lock; a nonowner release is the BIOS owner-only no-op. |

The 16 hardware locks have one machine-wide allocation: 0 dictionary, 1 UART,
2 filesystem, 3 heap, 4 ring buffers, 5 hash tables, 6 application runtime
concurrency (including Akashic `EVT-LOCK`), 7 IPI messaging, 8 the checked BIOS
crypto guard, 9 KDOS HMAC/HKDF scratch, 10 the KDOS TLS workspace owner, 11
the short TLS credential-registry/cancellation lock, and 12 the KDOS network
packet-workspace/NIC-descriptor owner. Locks 13 through 15 are currently
unassigned. Subsystems must not privately reuse a number from this map.

These wrappers add no fairness, queueing, timeout, contention-progress, or
memory-order contract. In particular, one-core contention cannot progress.

### Parallel Pipeline Execution

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `P.RUN-PAR` | `( pipe -- )` | With `N-FULL-CORES = 1`, immediately call ordinary `P.RUN`, preserving ordered synchronous execution and handling an empty pipeline without dispatch. |
| `P.BENCH-PAR` | documented `( pipe -- )`; actual `( pipe -- pipe )` | Print the step/core counts and semantic `CYCLES` delta around the same path. It leaks its original input pipeline. |

The hosted fallback leaves `PAR-PIPE`, `PAR-STEP`, `PAR-CORE`, `PAR-P`, and
`PAR-N` zero and makes no worker, concurrency, or speedup claim. The first
three variables are never read anywhere in this block despite comments about
predefined wrappers.

The larger-topology source branch is also narrower than its name and comments
suggest. It gives at most one initial step to each secondary full core, runs
every remaining step serially on core 0, and waits. It is not round-robin and
does not reuse workers. It neither checks worker availability nor validates
the pipeline, count, or step XTs. `PAR-P` and `PAR-N` are shared global
scratch, making calls non-reentrant, and concurrent execution can violate the
dependency order promised by an ordinary pipeline. `P.BENCH-PAR` prints
`NCORES`, not the number of participating full cores, measures deterministic
semantic Timer work rather than physical speedup, and does not normalize a
wrapping `CYCLES` subtraction.

The source concurrency comment is not an allocation contract. Direct
`ARENA-ALLOT` can be isolated only when each worker exclusively owns its Arena
descriptor. `AALLOT` remains unsafe as a blanket secondary-core operation
because `CURRENT-ARENA`, `ARENA-STK`, and `ARENA-SP` are runtime-global and
unlocked; inter-core scratch is not automatically local.

### Introspection

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `CORES` | `( -- )` | List advertised cores. The hosted profile prints only core 0 as `[self] RUNNING`; it does not call `CORE-STATUS` for self. |

**One-core behavior:**

```forth
CORES                  \ one [self] RUNNING row
my-pipe P.RUN-PAR      \ exactly the ordinary sequential P.RUN path
' work 0 CORE-RUN      \ aborts: Cannot dispatch to self
BARRIER                \ no secondary core to wait for: returns at once
```

This qualifies the source API and its actual one-core branch. It is not
evidence that secondary-core execution, physical parallelism, or speedup is
implemented.

## §8.2–§8.7 Queues, Affinity, Messaging, and Locks

Exact unchanged `kdos.f` lines 6987–7525 contain 539 LF records and 17,203
bytes, with SHA-256
`4e36452b9d65c41843f8b015065303375efae8667824c5bf606c30da6af32625`
and Git blob `022981afa233362debb10678b250ac044d8454d9`. The source publishes
91 definitions: 17 constants, 17 variables, and 57 colon definitions. Their
hosted dictionary footprint is 7,365 bytes.

Load calls all five initializers: the 16 run-queue heads, tails, and 128 slots
are zeroed; eight affinity cells become `-1`; 16 per-core flags are zeroed;
the 16 message heads, tails, and 128 three-cell slots are zeroed; and four
handler cells are zeroed. Eight scalar message scratch variables also start
at zero. The slice rebinds `CORE-CHECKPOINT` to the per-core implementation;
`MSG-HINIT` is its last load-time executable action. Load emits nothing and
invokes no dispatch, lock, explicit Timer, storage, RTC, or IDL word.

The nine declared arrays are each seven bytes larger than their comments say.
`VARIABLE` already allocates an eight-byte body, so following it with
`desired-size - 1 ALLOT` reserves `desired-size + 7`. The raw reservation is
4,959 bytes for 4,896 initialized/meaningful bytes. The discrepancy affects
`RQ-SLOTS`, `RQ-HEADS`, `RQ-TAILS`, `AFF-TABLE`, `PREEMPT-FLAGS`,
`MSG-INBOX`, `MSG-IHEAD`, `MSG-ITAIL`, and `MSG-HTABLE`.

### §8.2 Per-Core Run Queues

| Word | Actual admitted behavior |
|---|---|
| `RQ-PUSH` / `RQ-POP` | Mutate a circular table synchronously. With depth eight and head-equals-tail empty encoding, usable capacity is seven. |
| `RQ-CLEAR` | Reset head/tail only; old slot bytes remain. |
| `SCHED-CORE 0` | Pop FIFO XTs and execute them inline on the caller's stacks and exception context. |
| `SCHED-ALL` | Sends each secondary core its queue's first XT, drains core 0's queue inline, then waits for and drains each secondary queue. Both secondary passes count with `NCORES 1 ?DO`, so on the one-core profile it drains core 0's queue alone. |
| `RQ-INFO` | Report only advertised core 0; this is queue metadata, not worker activity. |

An XT is removed before `SCHED-CORE` executes it, so a throw or execution
fault loses that item and retains later queue entries. The loop keeps core 0
below the XT, requiring each body to have no net stack effect. Zero is accepted
as an XT, but pop returns the same zero used for empty and execution then
fails. Queue operations do not validate core IDs, slot indices, or public
head/tail cells; dormant tables 1–15 exist but are not execution targets.

`SCHED-BALANCED` and `SCHED-AFFINE` end in `SCHED-ALL`, so on one core they
too finish with core 0's queue drained.

### §8.3 Work Stealing

`BALANCE` alone is a finite no-op with one full core. `RQ-BUSIEST` scans only
the advertised full-core set and returns `-1` when core 0 is excluded. Direct
`STEAL-FROM` and `WORK-STEAL` merely move queue entries; no idle worker calls
them automatically and no lock protects concurrent mutation. Unchecked calls
can target dormant tables. Victim equal to thief rotates an item, zero XT is
popped and reported as no steal, and destination-full abort happens after the
victim pop, losing that item.

### §8.4 Core Affinity

`AFFINITY!` and `AFFINITY@` reject `task# >= 8` but not negative task numbers,
and stored core values receive no validation. `SPAWN-ON` validates its target
(only core 0 is valid here), enqueues the XT first, then appends a READY
48-byte descriptor while the eight-entry task registry has room. That
descriptor has priority 128 and zero DSP, RSP, and name; `SPAWN-COUNT` is not
changed. At registry saturation the queue insertion remains, but no descriptor
is allocated or registered.

The XT registered by `SPAWN-ON` is already queued. `SCHED-AFFINE` nevertheless
queues every READY descriptor again, maps affinity `-1` to core 0, and marks
the descriptor RUNNING before entering `SCHED-ALL`, which runs both queued
copies. It never marks the descriptor DONE. Capacity errors and later
dispatch failures retain duplicate queue entries, partial status changes,
and prior descriptor state.

### §8.5 Per-Core Preemption

| Word | Actual admitted behavior |
|---|---|
| `PREEMPT-SET` / `PREEMPT-CLR` | Manually write an unchecked per-core flag table. |
| `PREEMPT-ON-ALL` | Write low-32 `TIME-SLICE`, Timer control 7, and software gate 1. |
| `PREEMPT-OFF-ALL` | Write Timer control 1, clear the gate, and zero all 16 flags. |
| `CORE-CHECKPOINT` after this slice | On core 0, clear a gated table flag and call non-suspending `SCHED-YIELD`; then continue. |

No unchanged KDOS word in this source connects Timer status or pending IRQ to
`PREEMPT-SET`, and the hosted profile installs no such ISR. The rebind makes
the older global `PREEMPT-FLAG` inert for checkpoints. Worker checkpointing
only acknowledges its software flag and continues the one-shot dispatch.
Turning the feature off leaves the Timer counter enabled and does not
acknowledge sticky match or pending IRQ state. `PREEMPT-INFO` reports software
variables, not proof of timer-driven task switching.

### §8.6 IPI Messaging

The name is aspirational on this profile: messages use a shared-memory inbox
without `IPI-SEND`, mailbox notification, wakeup, blocking receive, or delivery
acknowledgement. Self-send/receive is synchronous; `MSG-BROADCAST` excludes
self and therefore returns zero. Each eight-index inbox has usable capacity
seven and retains stale slot bytes. Target/core/index bounds are unchecked.

Lock 7 guards each message's fields. `MSG-SEND` stages its arguments in the
global `MS-*` variables only while it holds the lock, and `MSG-RECV` copies a
message through the global `MR-*` variables onto its stack before it
releases the lock, so senders and receivers on several cores at once each
keep their own message. `MSG-BROADCAST` keeps its arguments on its own
stack. Any fault while a locked path is active can strand the depthless
lock.

A successful `MSG-RECV` returns `( -- type sender payload -1 )` and an empty
inbox `( -- 0 0 0 0 )`. `MSG-DISPATCH` hands a handler
`( sender payload type )` and returns -1 once the handler has run, or drops
the message and returns 0 when no handler is registered for its type.
`MSG-FLUSH` returns the number of messages it dropped.
`MSG-HANDLER!` has no type bound, while `MSG-HANDLER@` checks only signed
`type < 4`; negative types can address before the table.

### §8.7 Shared Resource Locks

The named constants and acquire/release words are opt-in conventions. They do
not cause ordinary dictionary, UART, or other named operations to take a
lock. The external-memory allocator's words are the exception in KDOS: they
take `HEAP-LOCK` themselves (§1.12a), so `HEAP-ACQUIRE` must not wrap them,
and `HEAP-LOCK` is defined with them rather than with the other lock
constants. Hosted tasks all execute as physical core 0 and therefore share one
owner identity. Reacquisition succeeds without adding depth, and one release
ends the critical section. A wait on a foreign owner cannot make progress
because `YIELD?` does not switch tasks.

`WITH-LOCK` uses `>R` and `R>` correctly on its normal path and outside any
`DO` loop, then releases after the XT returns. It has no exception cleanup:
a throw, abort, or host execution error bypasses `R> UNLOCK` and retains lock
ownership. Wrapping an operation that internally takes the same lock is also
unsafe because the inner release ends the outer ownership. `LOCK-INFO` prints
static assignments 0–11, not live state, and omits the later networking lock
12.

These sections qualify a broad unchanged source block and its one-core state
transitions. They do not establish parallel scheduling, work-stealing
workers, timer preemption, IPI delivery, task-level mutexes, or speedup. The
next adjacent source is qualified below.

## §8.8–§8.9 Micro-Clusters and Cluster MPU

Exact unchanged `kdos.f` lines 7526–7632 contain 107 LF records and 3,693
bytes, with SHA-256
`7f349876f58c132cf72f116c0fa764a97ff0963679abb78d961e4f9a08770932`
and Git blob `3c13145b43c2eadc14841326f2fef22d34d01b6a`. They publish one
constant, `NUM-CLUSTERS`, followed by thirteen colon definitions through
`.CL-MPU`. The exact hosted dictionary advance is 398 bytes. Load publishes
definitions only: it invokes no cluster-control, barrier, scratchpad, MPU,
UART, storage, lock, or explicit Timer operation and leaves both stacks empty.

### Cluster request mask

The source hard-codes `NUM-CLUSTERS = 3`; it does not derive inventory from
`NCORES`, `N-FULL`, or a capability register. IDs are validated with signed
comparisons, so only 0 through 2 pass. Negative encodings and values at least
three abort before `CLUSTER-EN@` and cannot mutate the request mask.

| Word | Actual hosted behavior |
|---|---|
| `CLUSTER-DISABLE` | Every valid ID computes a zero result against the absent mask, then completes through the permitted idempotent zero store. |
| `CLUSTER-ENABLE` | Every valid ID reaches `CLUSTER-EN!` with `1 << id`; the primitive fails without consuming that nonzero mask. |
| `CLUSTERS-OFF` | Completes as a zero store. |
| `CLUSTERS-ON` | Fails with literal mask 7 retained. |
| `CLUSTER-STATE` | Reads zero and always prints three disabled rows because the row count is the hard-coded source constant. |

Those rows describe request-bit positions, not configured or running hardware.
The source read-modify-write operations are unlocked and would not be an
atomic configuration interface on a multicore target. Enabling also performs
no code installation, stack setup, readiness check, or scheduler integration;
disabling has no quiescence protocol.

### Barrier and scratchpad

`HW-BARRIER-WAIT` fails immediately at `BARRIER-ARRIVE`. This keeps absent
hardware bounded instead of allowing `BARRIER-STATUS = 0` to create an
infinite poll. `SPAD-C@` and `SPAD-C!` add an unchecked offset to the native
sentinel `0xFFFF_FE00_0000_0000`. No hosted storage is mapped there. A failed
fetch retains the computed address because `C@` reads before replacing TOS;
a failed store has already consumed its byte and address, matching the BIOS
store ordering. Because cell addition wraps, a sufficiently large offset can
leave the sentinel aperture and reach mapped Bank 0 or another address class;
these source words are not fail-closed for arbitrary offsets.

The native barrier contract is itself inconsistent: the BIOS ABI identifies
done as bit 8 and KDOS polls that bit, current four-core-cluster RTL packs done
at bit 4 and pulses it for one cycle, and the Python emulator exposes a sticky
bit 8. No reusable native barrier behavior is inferred from this hosted
explicit-failure path.

### Cluster privilege and MPU

There is no cluster caller or cluster-local register domain in the hosted
one-full-core topology. All six cluster privilege/MPU primitives therefore
fail explicitly: stores retain their operands, and fetches push no fake value.
The unchanged wrappers expose their literal partial order:

- `CL-MPU-SETUP` fails first at `CL-MPU-LIMIT!`, retaining `( base limit )`;
- `CL-ENTER-USER` and `CL-EXIT-USER` retain their newly pushed 1 or 0;
- `CL-MPU-OFF` fails at its first privilege write and never reaches either MPU
  write; and
- `.CL-MPU` emits its heading and privilege label before `CL-PRIV@` fails.

The source validates neither MPU alignment nor `base <= limit`, writes limit
before base, and has no lock, caller check, or barrier around cluster-wide
state. Those remain target-side concerns rather than hosted enforcement.

### Core classifier discrepancy

Executable BIOS `MICRO?` performs an unsigned `id >= N-FULL` comparison and
does not validate `id < NCORES`. Earlier KDOS `MICRO-CORE?` and `FULL-CORE?`
use signed comparisons. With hosted `N-FULL = 1`, both classify 0 and 1 the
same way, but the first sign-bit-set cell, `0x8000_0000_0000_0000`, is true
for BIOS `MICRO?` and false for KDOS `MICRO-CORE?` (and true for KDOS
`FULL-CORE?`). The simulator preserves and tests this discrepancy instead of
choosing one interpretation silently.

The next contiguous source block is qualified below. Its forward `NET-RX?`
definition executes against the admitted absent-NIC status boundary rather
than blocking source load.

---

## §9 Interactive Screens (TUI)

The SCREENS system is a full-screen terminal UI built on **ANSI escape
sequences**.  It provides a tabbed dashboard with 9 screens showing system
status in real time.

### Hosted unchanged-source frontier through §9.4

Exact unchanged `kdos.f` lines 7633–7902 contain 270 LF records and 8,868
bytes, with SHA-256
`c982515e55f9e94af0122ae1cd9e02af902774105bf59f65eae5a491973dfb82`
and Git blob `467892ab2c4d04851a9c8db7dc95eafe860f3ec8`. The block publishes
58 definitions: the three §10 forward variables and `NET-RX?`, then two
screen-capacity constants, eight raw registry tables, screen/UI state, ANSI
controls, directory/document selectors, the registration/compaction API, and
header/tab/footer words. Hosted dictionary growth is exactly 4,519 bytes.
Load only publishes and initializes dictionary state. It does not poll a key,
touch a filesystem or storage device, emit UART output, access NIC MMIO, or
invoke a screen renderer. The eight `CREATE ... ALLOT` table spans are not
cleared by source; unused entries have no defined initial value.

The pseudo-BIOS absent-NIC status is zero, so unchanged `NET-RX?` returns
canonical false without claiming link or device presence. ANSI helpers emit
their literal byte protocol. In particular, `AT-XY ( col row -- )` writes row
before column in `ESC[row;colH`, and `HBAR` writes DIM, 60 raw bytes of value
`0xC4`, RESET, and CR/LF.

`REGISTER-SCREEN` publishes zero-based IDs, initializes key/action/subscreen
count for the new row, and returns `-1` without mutation when 16 rows are
already live. A selectable first row resets `SCR-SEL` to zero. Each parent
accepts eight subscreens; a ninth request is consumed and ignored.
`UNREGISTER-SCREEN` compacts live rows and complete eight-cell subscreen
blocks. It does not clear the vacated tails, so those physical cells remain
stale outside `NSCREENS`/`SUB-COUNTS`. Removing the current row resets
`SCREEN-ID`, `SCR-SEL`, and `SCR-MAX`, but not `SUBSCREEN-ID`; removing the
last row leaves `SCREEN-ID = 1` with `NSCREENS = 0`. Handler setters,
`ADD-SUBSCREEN`, `SCREEN-SUBS`, and `SCREEN-SELECTABLE?` trust their IDs or
the global screen state and do no independent bounds validation.

The following discrepancies are source-literal and are not repaired by the
simulator:

- `FIND-NTH-ACTIVE` drops its running counter on a match and then performs an
  unconditional post-loop `DROP`. With only its declared input this
  underflows after `FNA-FOUND` has been set; with an older caller cell it
  silently consumes that cell before returning the slot. The no-match path
  returns `-1` normally.
- `SCREEN-HEADER` uses `NSCREENS @ 0 DO`, so zero screens do not form a
  zero-trip loop. Calling it in that state wraps the loop domain and is unsafe.
  `SCREEN-FOOTER` also assumes a live row when formatting the maximum ID and
  consulting subscreen state.
- Header and tab labels are dispatched as `label-xt ['] EXECUTE CATCH`. A
  throwing label is visibly replaced with `?`, but the exact exception-stack
  sequence leaves a saved data-stack-pointer cell on the caller's stack.

### Hosted unchanged-source frontier through §9.6

Exact unchanged lines 7903–8403 contain 501 LF records and 18,051 bytes, with
SHA-256
`a47d29e51c6754e24852bea08261b3119389e8a1849b9e39322bf1e9013cce7d`
and Git blob `01a3e0eff93567b66441e071003b3e7a25809d3d`. They publish 86
definitions: 16 constants, one 120-byte `WVEC` table, 65 colon words, and four
variables. Seventeen colon definitions contain 102 compiled `S"` operations
and 1,939 bytes of guest-addressable literal storage. Together with 152 bytes
of vector and variable bodies and 2,206 bytes of headers, names, and semantic
slots, the slice grows the hosted dictionary by exactly 4,297 bytes.

The only load-time execution is `INSTALL-TUI`. It binds vector slots 0–12 and
14 to the ANSI implementations, leaving raw `WV-NONE` slot 13 untouched, and
the four statistics variables begin at zero. Loading reads no
key, emits no UART bytes, and performs no filesystem, storage, or direct NIC
operation. Focused byte oracles cover selected public widgets, scalar rows,
document enumeration, absent-storage `SCR-STORAGE`, one-core `SCR-CORES`, and
`SCR-HOME-NET`; the zero-buffer statistics helper is qualified separately.
The selected renderer's byte-oriented TUI output is not acceptance of a
rich-terminal module, projection, compositor, or physical viewer.

The following discrepancies are source-literal and are not repaired by the
simulator:

- `WV@`/`WV!` accept any index or XT. `INSTALL-TUI` does not initialize slot
  13, so dispatch through it before an explicit binding uses retained raw
  allocation bytes.
- `TUI-LIST` special-cases exact zero but accepts negative or high-cell
  counts; its `SWAP 0 DO` can then traverse essentially the whole cell domain.
  Callers must supply a nonnegative, bounded count.
- `TUI-DETAIL` exits when `count >= selection`, suppressing every valid
  selection and the `selection = count` boundary. A selection larger than the
  count instead prints a separator, executes the numeric selection as an XT,
  and leaves the intended detail XT on the stack.
- `TUI-INPUT` waits indefinitely at `KEY`, including for a truncated CSI. A
  single-final-byte CSI such as `ESC [ A` balances, but a parameterized
  sequence such as `ESC [ 1 ; 5 A` leaves the non-final bytes `49 59 53` above
  `( buf maxlen pos )`, corrupting subsequent input state. This contradicts
  the source comment that other CSI sequences are consumed harmlessly.
- `.STOR-ROW ( slot i -- )` returns `slot`. `.DOC-FILE-LIST` restarts its
  visible index for each file type and leaves `DOC-TUT-COUNT` stale on the
  unmounted path; `.DOCS-BODY` publishes only its final tutorial count as
  `SCR-MAX`, whereas later activation uses a combined document selector.
- Selected `.STOR-BODY` inherits the matched-path extra `DROP` in
  `FIND-NTH-ACTIVE`. `.HOME-MEM-BUFS` uses non-zero-trip
  `BUF-COUNT @ 0 DO`, and `SCR-HOME-MEMORY` assumes a fixed 65,536-byte
  dictionary ceiling. `.BSTATS-BODY` exits on zero buffers before clearing
  its counters, retaining stale values.
- The Home views render absent `NET-RX?` as `idle`; this is a user label, not
  evidence of NIC presence.

### Hosted unchanged-source frontier through complete §9

Exact unchanged lines 8404–8632 contain 229 LF records and 7,772 bytes, with
SHA-256
`6294e7f8f2170e73bf7188481a8ae0575564e11b75e8fb61ae808ed305f155c1`
and Git blob `9de3741357f813221f0f44216340cc55c2f51cd0`. They publish 23
zero-body colon words using 604 bytes of hosted headers, names, and semantic
slots. At load, nine ordinary screens are registered with flags
`(0,1,0,0,1,0,1,1,0)`, `TASK-KEYS` is installed on row 4, and the Home and
Buffer rows receive three and two subscreens respectively. All action slots
remain zero. The resulting registry has `NSCREENS = 9`, count-respecting
unused rows remain outside the live set, and load performs no UART, input,
filesystem, storage, or NIC operation.

Focused acceptance covers the exact 14 label outputs, balanced no-subscreen
and leaking subscreen renders, safe proof of raw invalid-ID dispatch, valid
Task kill/restart, the Documentation fallback, caught renderer failure,
bracket and CSI paths, empty selection navigation, and explicitly
`q`-terminated `SCREEN-LOOP`, `SCREENS`, and `SCREEN` executions.

The following tail discrepancies are source-literal:

- `RENDER-SCREEN` leaves the normalized parent index on its positive-subscreen
  path, then recomputes a raw index. Home frames return `0` and Buffer frames
  return `1`, growing the data stack under refresh. Raw `SCREEN-ID` is reused
  by tab, dispatch, and footer paths after the local clamp.
- `SWITCH-SCREEN`, `CALL-SCREEN-KEY`, `DO-SELECT`, and `SCREEN` trust global
  or supplied IDs, and `SUBSCREEN-ID` is not clamped. Invalid state can reach
  inactive physical cells. Their dynamic renderer/action/handler `CATCH`
  forms also inherit the saved-data-stack-pointer throw leak.
- `TASK-KEYS` excludes only `SCR-SEL = -1`; another signed-negative value can
  index before `TASK-TABLE`. Empty n/p navigation stores selection zero even
  when `SCR-MAX = 0`.
- After `ESC [`, `HANDLE-KEY` performs a blocking `KEY` without another
  availability check. Parameterized CSI consumes only its first parameter
  byte and leaves the remainder queued as future commands.
- `SCREEN-LOOP` is an unbounded `KEY?`/`CYCLES` busy poll with no `PAUSE` or
  `IDLE`. Re-evaluating this source is non-idempotent and appends duplicate
  screen/subscreen registrations until the fixed tables fill.

This §9 block ends at line 8632. The contiguous hosted frontier now continues
through §10–§13, §15, §18, §19, §20, and final §14 Startup to EOF line
9958. The admitted source completes the existing ANSI TUI, Pipeline Bundle
tracking layer, source-defined Ring Buffer and Hash Table primitives, Module
System, and startup, but does not accept a rich-terminal module, projection,
compositor, or viewer.

> **Threading rule:** All screen state (`NSCREENS`, `SCREEN-ID`, `SCR-SEL`,
> the `SCR-*` arrays) lives in shared dictionary memory and is **not
> thread-safe**.  `REGISTER-SCREEN`, `SWITCH-SCREEN`, `RENDER-SCREEN`, and
> `HANDLE-KEY` must only be called from the main core (core 0).  Background
> tasks need a caller-supplied handoff that causes the main core to perform
> registration or mutation. KDOS does not define a screen-request mailbox ABI
> or service one from `SCREEN-LOOP`.

### Starting the TUI

```forth
SCREENS     \ enters the interactive dashboard
```

### Navigation Keys

| Key | Action |
|-----|--------|
| `0`–`9` | Switch to screen 0–9 |
| `a`–`f` | Switch to screen 10–15 (when registered) |
| `n` / `p` | Select next / previous item on selectable screens |
| `[` / `]` | Switch to previous / next subscreen |
| `Enter` / `Space` | Activate the selected item |
| `r` | Refresh the current screen |
| `A` | Toggle auto-refresh (5 M cycles interval) |
| `q` | Quit back to the Forth REPL |

### Key Priority Chain

When a key is pressed, `HANDLE-KEY` dispatches it in this order:

1. **Per-screen handler** via `SCR-KEY-XT` — the screen's custom key
   handler runs first.  If it returns a non-zero "consumed" flag, no
   further dispatch occurs.
2. **Screen switching** — digit keys `0`–`9` and hex keys `a`–`f` switch
   to the corresponding screen (if registered).
3. **Global bindings** — `q`, `r`, `A`, `[`, `]`, `n`, `p`, `Enter`,
   `Space`.

Per-screen handlers can intercept any key, including digits.  To claim a
key, return a non-zero flag from the handler xt.  Unclaimed keys fall
through to the global dispatch.

> **Note:** With 16 screens registered, keys `a`–`f` are consumed by
> screen switching.  If your screen needs those keys, install a
> per-screen handler via `SET-SCREEN-KEYS` and return a consumed flag
> for the keys you claim.

### The 9 Screens

| # | Name | What It Shows |
|---|------|---------------|
| 1 | **Home** | System overview — `HERE` (memory usage), buffer/kernel/pipeline/task/file counts, storage status, network status, scheduler mode, ready task count. |
| 2 | **Buffers** | All registered buffers with type (raw/rec/til/bit), element width, length, tile count, and data address. |
| 3 | **Kernels** | All registered kernels with input/output counts, footprint, and a color-coded `[tile]` or `[cpu]` tag. |
| 4 | **Pipes** | All registered pipelines with capacity and current step count. |
| 5 | **Tasks** | All tasks with **color-coded** state (dim=FREE, green=READY, yellow=RUNNING, red=BLOCKED, dim=DONE), priority, and XT. |
| 6 | **Help** | Quick-reference card listing key commands for all subsystems. |
| 7 | **Docs** | Documentation browser — lists available topics and tutorials from the filesystem, plus doc commands. |
| 8 | **Storage** | File browser — lists disk files with size, type, sector info; inline detail view for selected file; free sector count. |
| 9 | **Cores** | Multicore status — shows each core's state (RUNNING, BUSY, IDLE) with color coding. |

### ANSI Terminal Helpers

These are available for your own use outside of SCREENS:

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `PAGE` / `CLS` | `( -- )` | Clear screen and home cursor. |
| `AT-XY` | `( col row -- )` | Move cursor to column, row (1-based). |
| `BOLD` | `( -- )` | Enable bold text. |
| `DIM` | `( -- )` | Enable dim text. |
| `REVERSE` | `( -- )` | Enable reverse video. |
| `RESET-COLOR` | `( -- )` | Reset all text attributes. |
| `FG` | `( n -- )` | Set foreground color (0=black, 1=red, 2=green, 3=yellow, 4=blue, 5=magenta, 6=cyan, 7=white). |
| `BG-COLOR` | `( n -- )` | Set background color. |
| `HBAR` | `( -- )` | Draw a dim 60-character horizontal rule. |
| `SGR` | `( n -- )` | Emit a raw ANSI SGR (Select Graphic Rendition) code. |

---

## §10 Data Ports

The data port system provides **NIC-based external data ingestion**.  The
KDOS core defines the frame structures, buffer bindings, accessors, and
statistics.  `networking.f` supplies the UDP transport and routes each
received payload into a bound buffer based on the source ID.

### Hosted unchanged-source frontier through §13

Exact unchanged `kdos.f` lines 8633–9007 contain 375 LF records and 15,702
bytes, with SHA-256
`0fff19ac85b6b0ff1261e587a1a0d7462035ac2f453229f58236af37e465a713`
and Git blob `7f5cd3054b3936f5e0561cbd53395da0af50d309`. The checked fixture also
includes the §15 separator at line 9008: 376 LF records and 15,774 bytes,
with SHA-256
`90af3e5c11bd7501b0a69f58163ce8be01f68ee543365cf2d388e97707ac9ce5`
and Git blob `01ff09721f5601602c66c1ab42af76fc7dad0b87`.

The slice publishes 27 definitions in source order: `/FRAME-HDR`,
`FRAME-BUF`, `PORT-TABLE`, `ROUTE-BUF`, `PORT-SLOT`, `PORT!`, `PORT@`,
`UNPORT`, `FRAME-SRC`, `FRAME-TYPE`, `FRAME-SEQ`, `FRAME-LEN`, `FRAME-DATA`,
`.FRAME`, `PORTS`, `PORT-STATS`, `HRULE`, `THIN-RULE`, `.MEM`, `MEM-REPORT`,
`DASHBOARD`, `STATUS`, `HW-FOUND`, `HW-CSTR`, `HELP-WORD`, `.HELP-ALL`, and
`HELP`. These are one constant, five variables, and 21 colon words. The five
variable bodies occupy 3,594 bytes: 1,507 for `FRAME-BUF`, 2,048 for
`PORT-TABLE`, eight each for `ROUTE-BUF` and `HW-FOUND`, and 23 for
`HW-CSTR`. With 211 name bytes and 27 hosted header/semantic slots of 17
bytes each, exact hosted dictionary growth is 4,264 bytes.

The explicit `PORT-TABLE 256 CELLS 0 FILL` is the slice's only top-level
execution. It clears the complete new table. Ordinary `VARIABLE` creation
zeroes the first cell of each other variable, while the additional
`FRAME-BUF` and `HW-CSTR` `ALLOT` bytes retain their prior memory contents.
The earlier `PORT-COUNT`, `PORT-RX`, and `PORT-DROP` cells are not
reinitialized by this slice. Loading performs no key read, UART publication,
filesystem/media operation, NIC operation, RTC mutation, lock operation, or
timer-control mutation.

Focused qualification covers binding, rebinding, and unbinding ordinary
nonzero descriptors at the ends of the declared 0–255 ID domain; the complete
256-slot `PORTS` scan; little-endian frame accessors and exact `.FRAME`,
`PORTS`, and `PORT-STATS` bytes; the 60-dash and 40-dot rules; and the
counter-, disk-, and `HERE`-based `STATUS` line. On the ordinary first load,
the inherited port counters and all table slots are zero; qualification also
proves that seeded nonzero counters survive while the new table is cleared.
Word-specific Help finds an existing ordinary word, misses an absent word,
and exposes the current zero-related-result behavior. Full Help publishes
7,431 bytes with SHA-256
`c1d44c8970fa800f943db3e9b081cdaaf642af429c6cf4f9df27bcc63a2f1d07`.
`HELP-WORD` reaches public `FIND` as an executable semantic BIOS capability:
its counted-name lookup, execution token, and normal/immediate flag are not a
Help-specific host shortcut.

The following limits and discrepancies are unchanged source behavior:

- `FRAME-BUF VARIABLE 1499 ALLOT` owns 1,507 bytes, not the commented 1,500.
  Only its first cell is cleared at load. The accessors neither establish that
  a frame was received nor validate `FRAME-LEN`, payload capacity, or a
  coherent header snapshot.
- `PORT-SLOT`, `PORT!`, `PORT@`, and `UNPORT` perform no ID bounds check.
  ID 256 resolves exactly to the following `ROUTE-BUF` header and all-ones
  resolves one cell before the table; invalid stores can corrupt dictionary
  state. `PORT!` also accepts an arbitrary nonzero cell as a descriptor.
- Binding zero to an empty slot increments `PORT-COUNT` but leaves the slot
  indistinguishable from unbound. Repeating that operation increments again,
  replacing a nonzero binding with zero does not decrement, and `UNPORT`
  cannot reduce the drift. Re-evaluation likewise creates and clears a new
  table while retaining the earlier counters, so source reload is not
  state-idempotent.
- The table, counters, and frame buffer are shared and unlocked. Listings and
  accessors are sequential reads rather than coherent concurrent snapshots.
- `POLL`, `INGEST`, `RECV-FRAME`, `ROUTE-FRAME`, `PORT-SEND`, and
  `PORT-SEND-SLICE` remain absent because `networking.f` is not loaded at this
  frontier; the earlier absent-NIC `NET-RX?` remains false. The frame-routing,
  payload-validation, and send contracts therefore remain networking-module
  claims, not behavior qualified by this core slice.
- Focused Dashboard evidence covers `HRULE`, `THIN-RULE`, and `STATUS`, not a
  claim that `.MEM`, `MEM-REPORT`, or `DASHBOARD` is a pure query. Those words
  call broad subsystem reporters, and `.HEAP` may initialize a cold heap.
  `.MEM` also labels the raw `SP@ HERE -` address gap as `Free`, even though it
  includes reserved/heap space and can wrap into signed-looking output.
- `HW-CSTR VARIABLE 15 ALLOT` owns 23 bytes. A maximum 23-byte parsed name
  needs one count byte plus 23 payload bytes, so `HELP-WORD` writes one byte
  into the following `HELP-WORD` header. Qualification proves the boundary
  structurally rather than executing the corrupting case. Longer input is
  truncated to 23 bytes and therefore cannot query a longer dictionary name
  exactly.
- The related-word loop uses `2 PICK` on `( count entry name-addr name-len )`,
  testing the dictionary entry address against 10 instead of the match count.
  Normal positive entry addresses suppress every match. If an anomalously low
  entry reached the other branch, `TYPE` would leave only two cells for its
  subsequent `ROT`, causing data-stack underflow.
- `.HELP-ALL` advertises the absent `POLL`, `INGEST`, and §15 bundle words such
  as `BDL-BEGIN` and `BUNDLE-LOAD`. The surrounding §10 comments promise the
  other networking words listed above, but none is defined here. §11 itself
  is only a placeholder, and the source numbering proceeds from §13 directly
  to §15 without a §14 block here.

The historical §10–§13 fixture ends at line 9007. The contiguous hosted
frontier now continues through §15, §18, §19, §20, and final §14 Startup to
EOF line 9958. This qualification adds no rich-terminal module, projection,
compositor, physical viewer, or other rich-terminal work.

### Frame Protocol

Every incoming frame has a 6-byte header:

```
Offset   Size   Field          Description
───────  ─────  ─────────────  ─────────────────────────
+0       1      SRC_ID         Source identifier (0–255)
+1       1      DTYPE          Data type (0=raw..5=cmd)
+2       2      SEQ            Sequence number (LE)
+4       2      PAYLOAD_LEN    Payload byte count (LE)
+6       ...    PAYLOAD        Actual data
```

The complete data-port frame is a UDP payload.  Its maximum is 1472 bytes:
the six-byte header plus at most 1466 payload bytes, leaving the IPv4 and UDP
headers inside the 1500-byte IP MTU.  Receivers require `PAYLOAD_LEN` to match
the captured UDP payload exactly; malformed frames are dropped without
changing the last routed buffer.

### Words

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `PORT!` | `( buf id -- )` | Bind a buffer descriptor to source ID *id*.  Incoming frames from that source will be routed to this buffer. |
| `PORT@` | `( id -- buf \| 0 )` | Get the buffer bound to a source ID (0 if unbound). |
| `UNPORT` | `( id -- )` | Unbind a source ID. |
| `POLL` | `( -- id \| -1 )` | `networking.f`: receive and route one frame. Returns the source ID, or −1 if no frame was available. |
| `INGEST` | `( n -- received )` | `networking.f`: receive and route up to *n* frames. Returns the actual count received. |
| `RECV-FRAME` | `( -- flag )` | `networking.f`: receive and route one data-port frame; true only when a bound source was routed. |
| `ROUTE-FRAME` | `( -- id \| -1 )` | `networking.f`: receive a frame and route its payload to the bound buffer. |
| `PORT-SEND` | `( buf id -- )` | `networking.f`: send one buffer as a data-port UDP frame; reject data over 1466 bytes rather than sending a prefix. |
| `PORT-SEND-SLICE` | `( buf off len id -- )` | `networking.f`: send one complete in-bounds slice up to 1466 bytes; reject invalid or oversized slices. |
| `.FRAME` | `( -- )` | Print the last received frame's header (source, type, seq, length). |
| `PORTS` | `( -- )` | List all bound ports with stats. |
| `PORT-STATS` | `( -- )` | One-line summary: port count, received frames, dropped frames. |
| `FRAME-SRC` | `( -- id )` | Source ID of the last received frame. |
| `FRAME-TYPE` | `( -- type )` | Data type of the last received frame. |
| `FRAME-SEQ` | `( -- seq )` | Sequence number of the last received frame. |
| `FRAME-LEN` | `( -- len )` | Payload length of the last received frame. |
| `FRAME-DATA` | `( -- addr )` | Address of the payload in the frame buffer. |

**Example — ingesting sensor data after loading `networking.f`:**
```forth
0 1 256 BUFFER sensor    \ create a 256-byte buffer for sensor data
sensor 1 PORT!           \ bind buffer to source ID 1

\ Later, receive data:
10 INGEST .              \ receive up to 10 frames, print count
PORT-STATS               \ show port/rx/drop counts
sensor B.PREVIEW         \ inspect the received data
```

---

## §11–§12 Benchmarking & Dashboard

### Benchmarking

The `BENCH` and `.BENCH` words are defined in §6 (Pipeline Engine) but
are general-purpose:

```forth
' ksum .BENCH    \ times ksum and prints cycle count
```

### Dashboard

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `DASHBOARD` | `( -- )` | Print a comprehensive text-mode system overview: memory, disk, buffers, kernels, pipelines, tasks, files, ports.  Like Screen 1 but in the REPL. |
| `STATUS` | `( -- )` | Quick one-line status showing all subsystem counts (buffers, kernels, pipes, tasks, files, ports). |
| `.MEM` | `( -- )` | Print dictionary/stack, heap, HBW, XMEM, Buffer-count, and stack-depth reporting. |
| `MEM-REPORT` | `( -- )` | Print heap/HBW/XMEM status, dictionary-to-stack gap, and heap-integrity result. |
| `HRULE` | `( -- )` | Print 60 dashes. |
| `THIN-RULE` | `( -- )` | Print 40 dots. |

---

## §13 Help System

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `HELP` | `( -- )` | Print a comprehensive online reference for all KDOS subsystems — buffers, kernels, pipelines, storage, filesystem, scheduler, data ports, screens, and more.  This is the "man page" built into the running system. |

```forth
HELP    \ print the full reference
```

The HELP text covers: Buffer words, Kernel words, all 18 sample kernels,
Pipeline words, Storage words, MP64FS filesystem, File I/O, Scheduler
words, Data port words, Screens & tools, Documentation, Dictionary search,
Stack & diagnostics.

---

## §14 Startup

Exact current `kdos.f` lines 10145 through 10184, including the section
separator, contain 40 LF records and 1,398 bytes, with SHA-256
`d75984f7fd3d55cb8c573da5b9f494ff1c1e8bba32b3537fa2270669add3ca8a`
and Git blob `1354db80222545647369729b93526831ff0a21ec`. The executable body from
line 10146 through EOF contains 39 LF records and 1,326 bytes, with SHA-256
`07df5026ba571e0d6e232d8c908963a0403756d3859390af3c7de3230f446b85`
and Git blob `c920305479e61c2a5d51719779ec9c9fba0c2b8f`. The complete current
10,184-line, 357,426-byte source has SHA-256
`b3d5211893432fb9b93acee1d330c84260b4a51c56ae0cecb265f54add3c5ff4`
and Git blob `7aa48d675c1a1a6d6dd84731c3332a33b128155e`. At the historical qualification
revision, the complete 9,894-line, 341,355-byte source had SHA-256
`99e71114ed141c14522d687a3bef3110ead94de7b0a055ae693c135a94772fb8`
and Git blob `fd017b16dbd3ef4746d0e3467e980c015cf5a664` at revision
`ed451faccfddb5f3fbb4e2200eb0dd0fdc314f4c`.

The startup section runs automatically after the KDOS core definitions. It:

1. prints the exact banner and one-core usage hints;
2. conditionally publishes multicore hints through ordinary interpret-mode
   `IF`/`THEN` (false in the admitted one-full-core profile);
3. calls `FS-LOAD` only when `DISK?` reports attached media;
4. forces the Bank-0 heap to initialize by allocating and freeing 16 bytes;
5. publishes `_AUTOEXEC-NAME` and `_AUTOEXEC-RUN`, then runs `autoexec.f` when
   found; and
6. executes hosted `JIT-OFF` and emits the final newline on normal return.

The section publishes exactly two permanent definitions. `_AUTOEXEC-NAME` is a
`CREATE` body containing the lowercase, unterminated ten bytes `autoexec.f`;
`_AUTOEXEC-RUN` is one colon definition with no hosted body bytes. The two names
total 27 bytes, their created body is 10 bytes, and two 17-byte hosted
header/code slots produce 71 permanent bytes. For pre-section `HERE = H`, let
`A = align64(H)`: canonical fresh-heap startup fixes `HEAP-BASE = A + 32768`,
coalesces the temporary 16-byte allocation back into the single free block,
and reaches `HERE = A + 71` before any data-dependent autoexec dictionary
effects. All four accepted fixtures end there.

Startup exposed and now qualifies BIOS's ordinary interpret-time control-flow
path. An outer `IF` saves a sealed `HERE` checkpoint and accumulates anonymous
semantic IR across physical inputs. Nested `IF`/`ELSE`/`THEN` uses the same
control stack. The outer `THEN` returns to interpretation, executes the private
body, clears its temporary code/literal bytes, restores `HERE`, and publishes
neither a dictionary word nor a definition-ledger entry. This is not the
separate conditional-compilation `[IF]` facility, which remains unqualified.

Five focused current-source cases qualify no disk, invalid attached media, a
valid 15-sector MP64FS with no autoexec, a tiny valid autoexec through the
ordinary module loader, and failure of the checked DMA heap probe. They pin
exact UART output, filesystem status and completion, media immutability, heap
headers, the two-definition chain, zero-padded `NAMEBUF`, ambient
CWD/loader-frame restoration, module identity, duplicate suppression,
released locks, and exact probe-error propagation without a fake free. The
accepted autoexec is
deliberately small and stays in its initial dictionary zone. It therefore does
not qualify either failure rollback after `ENTER-USERLAND` or the repository's
standard `autoexec.f` loading and configuring `networking.f` and `tools.f`;
those remain later product-journey behavior. The cross-zone failure described
in §1.15 is now confirmed independently; it does not change this fixture's
successful same-zone result.

The literal startup path has important limits:

- Lines 9941–9942 say line-by-line evaluation prevents multiline `IF`/`THEN`
  from gating execution. That contradicts lines 9928–9931 and BIOS's persisted
  temporary-`IF` implementation. The discrepancy is documented without
  changing the source.
- The DMA heap probe checks its allocation status. Failure rethrows the exact
  code without calling `DMA-FREE` on the returned non-address; success frees
  the temporary block. A `HEAP-SETUP` throw also escapes.
- A false `DISK?` skips `FS-LOAD` but does not clear a stale true `FS-OK`.
  Autoexec lookup uses ambient `CWD`, not forced root, stores the ten-byte
  name zero-padded in `PATHBUF` and `NAMEBUF` through `_PATH!`, and performs a
  second lookup when `_MOD-LOAD-BODY` has the current module source resolve
  that path.
- Neither lookup validates file type, flags, CRC, encryption, or directory
  policy. The `Running autoexec.f...` line is emitted before empty, allocation,
  evaluator, or module-identity failure is known.
- Startup as a whole is nontransactional. A same-zone module failure caught by
  the guard rewinds its definitions and provisional IDs, but filesystem
  diagnostics and registry/output/object/media effects outside those
  transactions can remain; a throw can also skip `JIT-OFF` plus the final
  newline. The repository autoexec's cross-zone failure path is narrower and
  defective: its outer Bank-0 dictionary checkpoint cannot be restored while
  userland bounds are active, so the resulting secondary capacity abort masks
  the original error. Normal successful autoexec completion does not enter
  this rollback path. Autoexec data-stack results are not normalized.

`JIT-ON` occurs near the source entry at line 39 and `JIT-OFF` at line 9957.
Both are hosted semantic no-ops: startup qualification proves token
reachability, not a hosted JIT-state transition, native-code generation, or
speedup. The contiguous pre-decision unchanged-source frontier ran from
executable line 39 through EOF line 9958 on one composed simulator runtime.
Its already-run bounded moderate selector fed 6,693 nonblank,
non-pure-comment physical lines through the persistent checked pseudo-BIOS
evaluator with canonical XMEM, HBW, VRAM, and valid MP64FS media. It published
1,452 KDOS words and finished with an authoritative 1,764-binding dictionary
index. The current regular-load test,
`tests/simulator/test_kdos_regular_load.py`, loads the present file over
461 core words and expects 1,562 KDOS publications and 2,015 unique
bindings. The historical
run is semantic evidence, not native/exact-full-core timing evidence, and adds
no `rich-terminal.f`, projection, compositor, viewer, or rich-input work.

---

## §15 Pipeline Bundles

The source describes a Pipeline Bundle as a versioned, declarative type-7
file. Executably, it is unrestricted Forth source which conventionally calls
the `BDL-*` tracking words. The layer can create ordinary Buffer, Kernel, and
Pipeline objects and record scheduling, policy, and dashboard values, but it
does not make the source declarative, atomic, validated, or isolated. Type 7
is an intended filesystem classification; neither bundle wrapper enforces it.

### Hosted unchanged-source qualification

Exact unchanged `kdos.f` lines 9008 through 9185 contain 178 LF records and
5,801 bytes, with SHA-256
`370c6c6d17470ae7ea0c8a94ca5ede4ddcae04a8c9e0badcb007cc5358ef919f`
and Git blob `a7f49a7d29bbfa61d043dae73854924e74f4b2f8`. The checked
fixture includes the following one-line section sentinel at line 9186,
exactly `\ =====================================================================`
with its terminating LF. That 179-LF-record, 5,873-byte fixture has SHA-256
`8791e5eecef059d052ecd8b69976317857c41c29ae475e18cc53d79761d8b922`
and Git blob `3690e82c7a15e69fa69c84186fdda0caa5937d42`. Line 9187
begins §18 Ring Buffer Primitives; there are no §16 or §17 source blocks at
this boundary. The enclosing `kdos.f` Git blob is
`fd017b16dbd3ef4746d0e3467e980c015cf5a664`, from revision
`ed451faccfddb5f3fbb4e2200eb0dd0fdc314f4c`.

The slice publishes 27 definitions in this exact source order:

1. Constant: `FTYPE-BUNDLE`.
2. Variables: `BDL-ACTIVE`, `BDL-DRY`, `BDL-VER`, `BDL-NBUFS`,
   `BDL-NKERNS`, `BDL-NPIPES`, `BDL-SCHED-P`, `BDL-SCHED-I`,
   `BDL-SCHED-F`, `BDL-POL-PERM`, `BDL-POL-RET`, `BDL-POL-EXP`,
   `BDL-SCR-DEF`, and `BDL-SCR-MASK`.
3. Colon words: `BDL-RESET`, `BDL-BEGIN`, `BDL-BUF`, `BDL-KERN`,
   `BDL-PIPE`, `BDL-SCHED`, `BDL-POLICY`, `BDL-SCREEN`, `BDL-END`,
   `BUNDLE-LOAD`, `BUNDLE-INFO`, and `.BUNDLE`.

That is one constant, 14 variables, and 12 colon definitions. Their names
occupy 261 bytes. Each variable has an eight-byte hosted body; the constant
and every colon word have a zero-byte hosted body, for 112 body bytes total.
The 27 fixed 17-byte header/semantic slots occupy 459 bytes, so exact hosted
dictionary growth is `459 + 261 + 112 = 832` bytes. Compiled `."` payloads
are hosted output operations, not guest dictionary body pools.

Load sets `FTYPE-BUNDLE = 7` and leaves these exact scalar values:
`BDL-ACTIVE = 0`, `BDL-DRY = 0`, `BDL-VER = 0`, all three declaration counts
zero, `BDL-SCHED-P = -1`, `BDL-SCHED-I = 0`, `BDL-SCHED-F = 0`,
`BDL-POL-PERM = 0`, `BDL-POL-RET = 0`, `BDL-POL-EXP = 3`,
`BDL-SCR-DEF = 1`, and `BDL-SCR-MASK = 255`. Apart from ordinary definition
publication and those 14 explicit initializers, loading has no bundle,
filesystem, storage, UART, key, lock, RTC, screen-render, or Timer-control
effect. Ordinary evaluator progress may advance the Timer counter. It does
not create any Buffer, Kernel, or Pipeline object.

The existing hosted compiler already supplies every primitive this slice
actually invokes: variables/constants/colon compilation, scalar memory and
output operations, `WORD`, the ordinary `BUFFER`, `KERNEL`, and `PIPELINE`
constructors, `LOAD`, `TIME-SLICE`, and `SCREEN-ID`. No simulator-only
scheduler, policy engine, visibility filter, loader transaction, or screen
renderer is supplied to make the comments appear true when KDOS does not
implement that behavior.

Focused acceptance under the rich-terminal gate is deliberately
seconds-scale. It pins the fixture, definition linkage/body spans, exact
initializers, and load-time purity; directly exercises reset/begin/configure
and both live and dry `BDL-END` output; proves dry declarations leave only the
transient counted `WORD` bytes at unchanged `HERE`; creates one tiny live
Buffer/Kernel/Pipeline through the ordinary constructors; and records the
version-zero `.BUNDLE` discrepancy. A disk-free harness compiles this slice
against a small shadow `LOAD`, pins `BUNDLE-LOAD`'s exact live-mode call IR,
proves that a normally returning `BUNDLE-INFO` enters then clears dry mode,
and proves that a throwing `LOAD` leaves `BDL-DRY = 1` with any preceding
tracking/source effects intact. A successful formatted-media round trip
remains a persistence qualification and is deferred by the gate. This slice
does not load
`rich-terminal.f`, project or composite a frame, render `SCREENS`, reach a
physical viewer, or advance any other rich-terminal work.

### Intended source shape

The conventional form is:

```forth
1 BDL-BEGIN
0 1 256 BDL-BUF temp
0 1 256 BDL-BUF output
1 1 0 1 BDL-KERN my-kern
4 BDL-PIPE my-pipe
0 10000 3 BDL-SCHED       \ stored pipe/interval/auto+repeat fields
1 30 0 BDL-POLICY         \ readonly bit, 30-day field, no export bits
1 255 BDL-SCREEN          \ stored default and low-eight-bit mask
BDL-END
```

This ordering is a caller convention, not a grammar checked by KDOS.
`BUNDLE-LOAD name` and `BUNDLE-INFO name` pass the named file to raw `LOAD`.

### Bundle Lifecycle

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `BDL-BEGIN` | `( version -- )` | Run `BDL-RESET`, store the unvalidated version, and set `BDL-ACTIVE` to one. It preserves `BDL-DRY`. |
| `BDL-END` | `( -- )` | In dry mode, print all tracked fields. In live mode, copy `BDL-SCHED-I` to `TIME-SLICE` only when `BDL-SCHED-P <> -1`, copy `BDL-SCR-DEF` directly to `SCREEN-ID`, and print the counts. Finally clear `BDL-ACTIVE`. |
| `BDL-RESET` | `( -- )` | Restore all initial tracking/config values except `BDL-DRY`, which is deliberately preserved. |

### Bundle Object Creation

These words call the ordinary KDOS constructors in live mode. In dry mode
they drop the numeric arguments and consume the next blank-delimited name with
`BL WORD DROP`. A count increments after a successful branch; it is tracking
state, not an ownership list.

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `BDL-BUF` | `( type width length "name" -- )` | Call `BUFFER`, or consume only the name in dry mode; then increment `BDL-NBUFS`. |
| `BDL-KERN` | `( n_in n_out footprint flags "name" -- )` | Call `KERNEL`, or consume only the name in dry mode; then increment `BDL-NKERNS`. |
| `BDL-PIPE` | `( capacity "name" -- )` | Call `PIPELINE`, or consume only the name in dry mode; then increment `BDL-NPIPES`. |

### Bundle Configuration

These words only store fields. `BDL-END` consumes the schedule interval and
default screen as described above; the other fields are reporting-only.

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `BDL-SCHED` | `( pipe-idx interval flags -- )` | Store all three cells. By convention flag bit 0 means auto-start and bit 1 means repeat, but no scheduler consumes either flag or the pipeline index. |
| `BDL-POLICY` | `( permissions retention export -- )` | Store all three cells. Permission bit 0 is readonly and bit 1 is system; export bit 0 is NIC and bit 1 is disk. Retention is an opaque numeric field here. No policy is enforced. |
| `BDL-SCREEN` | `( default-screen screen-mask -- )` | Store both unchecked cells. The mask is never consumed; only the default is copied to `SCREEN-ID` by a live `BDL-END`. |

### Loading & Inspection

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `BUNDLE-LOAD` | `( "name" -- )` | Store zero in `BDL-DRY`, then invoke raw filesystem `LOAD`. No type, flags, bundle structure, or completion check is added. |
| `BUNDLE-INFO` | `( "name" -- )` | Store one in `BDL-DRY`, invoke raw `LOAD`, then store zero only if `LOAD` returns normally. Only the three object-declaration words respect dry mode. |
| `.BUNDLE` | `( -- )` | Print `"(no bundle loaded)"` exactly when `BDL-VER` is zero; otherwise print tracking/config fields. It does not inspect or print `BDL-ACTIVE` or `BDL-DRY`. |

### State Variables

These are global, writable tracking variables. `BDL-RESET` restores the shown
value except for `BDL-DRY`.

| Variable | Initial value | Executable meaning |
|----------|---------------|--------------------|
| `BDL-ACTIVE` | 0 | Set by `BDL-BEGIN` and cleared by `BDL-END`; otherwise unread. |
| `BDL-DRY` | 0 | Nonzero makes only `BDL-BUF`, `BDL-KERN`, and `BDL-PIPE` skip construction. |
| `BDL-VER` | 0 | Unvalidated reporting value and `.BUNDLE`'s presence test. |
| `BDL-NBUFS` | 0 | Successful `BDL-BUF` declaration count. |
| `BDL-NKERNS` | 0 | Successful `BDL-KERN` declaration count. |
| `BDL-NPIPES` | 0 | Successful `BDL-PIPE` declaration count. |
| `BDL-SCHED-P` | -1 | Sentinel controls whether live end copies the interval; it does not select a pipeline. |
| `BDL-SCHED-I` | 0 | Value copied to `TIME-SLICE` when the pipe field is not -1. |
| `BDL-SCHED-F` | 0 | Reporting-only auto/repeat bits. |
| `BDL-POL-PERM` | 0 | Reporting-only readonly/system bits. |
| `BDL-POL-RET` | 0 | Reporting-only retention field. |
| `BDL-POL-EXP` | 3 | Reporting-only NIC/disk export bits. |
| `BDL-SCR-DEF` | 1 | Value copied directly to `SCREEN-ID` by every live end. |
| `BDL-SCR-MASK` | 255 | Reporting-only mask; this default covers eight bits, not all nine documented screens. |

### File Type Constant

| Constant | Value | Description |
|----------|-------|-------------|
| `FTYPE-BUNDLE` | 7 | Intended file type for bundles. Neither wrapper reads or enforces it. |

### Executable limits and source discrepancies

- `BDL-ACTIVE` is write-only. No declaration or finalizer checks it, so
  declarations and `BDL-END` run without `BDL-BEGIN`, in arbitrary order, or
  after an earlier end. A file with no begin or no end is not rejected.
- Versions are not checked for range or compatibility. `.BUNDLE` uses
  `BDL-VER @ 0=` instead of active state: a completed positive-version bundle
  still displays after `BDL-ACTIVE` becomes zero, while a version-zero bundle
  can apply its live effects and then be reported as absent.
- A live `BDL-END` does not select, start, or repeat a pipeline. The stored
  pipeline index is only compared with -1; the interval is copied to
  `TIME-SLICE`, and the flags are ignored. This does not reprogram an already
  running Timer. Bundle state contains no object-membership association.
- A live end always stores `BDL-SCR-DEF` directly in `SCREEN-ID`, even when no
  explicit `BDL-SCREEN` appeared and `BDL-BEGIN` merely restored the default
  of one. It performs no range check, does not call `SWITCH-SCREEN`, does not
  reset `SUBSCREEN-ID`, `SCR-SEL`, or `SCR-MAX`, and does not render. The mask
  is unused; the default 255 has only eight set bits despite nine screens.
- Policy and export fields are reporting-only. Permission bit 0 means
  readonly and bit 1 system; export bit 0 means NIC and bit 1 disk. Thus the
  earlier shorthand `0=RW, 7=RO` and `0=no, 1=allow` was not the source's bit
  contract, and no combination enforces access, retention, or export.
- Declaration counts are calls, not a list of live bundle members. The Kernel
  registry saturates at 32 and the Pipeline registry at eight while their
  constructors can still publish orphan descriptors/constants; bundle counts
  continue rising. Types, widths, lengths, footprints, capacities, indices,
  flags, names, and count overflow are not validated here. A live constructor
  failure leaves every earlier object/effect intact and skips only that call's
  trailing count increment.
- Dry declaration branches consume a name with `BL WORD DROP`, leaving its
  transient counted bytes at the unchanged dictionary frontier. They do not
  validate the numeric arguments or name and do not model whether the live
  constructor would succeed.
- `BDL-RESET` intentionally preserves `BDL-DRY`; a caller that directly set a
  nonzero dry value stays dry across begin/reset. `.BUNDLE` displays neither
  active nor dry state. `BUNDLE-INFO` also replaces the previously tracked
  "current bundle", so a later `.BUNDLE` describes the inspection.
- `BUNDLE-INFO` is not a side-effect-free validator. Dry mode affects only the
  three object wrappers; begin/config/end tracking, output, definitions, and
  arbitrary Forth in the file still execute and commit. If `LOAD` throws, the
  trailing clear is unreachable and `BDL-DRY` remains one.
- `BUNDLE-LOAD` and `BUNDLE-INFO` do not inspect `FTYPE-BUNDLE`, directory
  flags, or even require a nonempty bundle structure. They inherit raw
  `LOAD`'s ability to evaluate any named nonempty entry as unrestricted Forth.
- Raw `LOAD` owns a dictionary transaction independently of its optional module
  hooks. Every guarded frame checkpoints `HERE`/`LATEST`, so a bundle failure
  caught as guest `THROW` removes definitions and dictionary bodies published
  since that checkpoint.
  The §15 no-op hooks merely mean that no module-ID transaction is installed
  yet. There is still no bundle/object transaction: allocator reservations,
  registry links/counts, tracking/configuration stores, output, media effects,
  and other non-dictionary state can remain after the dictionary rewind.
  Re-loading is likewise not idempotent: `BDL-BEGIN` resets only tracking,
  while successful names shadow and descriptors/registries/resources
  accumulate with no ownership or unload operation.
- The pinned pre-decision line loader evaluated LF-delimited records without
  checking `EVAL-STATUS` or `EVALUATE-FINISH`. That historical behavior is no
  longer conforming: bundle wrappers inherit checked per-line and final-source
  completion from `LOAD`, so malformed or unfinished source cannot produce a
  nominally loaded result. `BUNDLE-INFO` still is not general semantic or
  policy validation because arbitrary valid Forth may execute.
- When the filesystem gate is false, raw `LOAD` can return before consuming
  its name. In an enclosing evaluator, the would-be filename may then be
  interpreted as the next ordinary token. Bundle wrappers add no protection.
- Bundle tracking cells, parser scratch, constructors, registries, global
  `TIME-SLICE`, and screen state are unguarded and non-reentrant. The safe
  focused hosted domain is one core, canonical `BDL-BEGIN`/small valid
  declarations/one `BDL-END`, valid names and screen value, unsaturated
  registries, ample dictionary/allocation space, and no concurrent mutation.

---

## §18 Ring Buffer Primitives

This slice defines fixed-capacity, dictionary-resident circular buffers. Push
and pop take the shared KDOS ring lock; peek is lock-free and returns a direct
pointer into the payload. The implementation is useful in its narrow,
well-formed domain, but it does not validate descriptor geometry, element
spans, or concurrent ownership.

### Hosted unchanged-source qualification

Exact current `kdos.f` lines 9186 through 9278 contain 93 LF records and
3,031 bytes, with SHA-256
`3fa7f307956111f555ac07365f6b8fd1b9ad4b42a0f7240c88581118d01f3ec4`
and Git blob `783d29204b369b0fd05c352b82fac8bdbc46e755`. The checked fixture includes
the following one-line section sentinel at line 9279, exactly
`\ =====================================================================`
with its terminating LF. That 94-LF-record, 3,103-byte fixture has SHA-256
`87599dcacd3fbc9a979028d47b9456e63a4be00931ae0994d1348772b0513e89`
and Git blob `4db5792de3de17318a66eb46696c0382c919ede2`. Line 9280 begins §19 Hash
Table Primitives. The enclosing current `kdos.f` Git blob is
`4580b4075b3114ef6e5b2c8121b6e4fa1cfb2c70`.

The slice publishes 15 definitions in exact source order: `RING`,
`RING.ESIZE`, `RING.CAP`, `RING.HEAD`, `RING.TAIL`, `RING.COUNT`,
`RING.LOCK`, `RING.DATA`, `RING-FULL?`, `RING-EMPTY?`, `RING-COUNT`,
the variable `_RP-RING`, then `RING-PUSH`, `RING-POP`, and `RING-PEEK`.
That is 14 colon definitions and one variable. Their names occupy 133 bytes,
the variable body occupies eight bytes, and the 15 fixed 17-byte
header/semantic slots occupy 255 bytes, so exact hosted dictionary growth is
`133 + 8 + 255 = 396` bytes. `_RP-RING` initializes to zero. Loading performs
no ring construction, allocation beyond those definition bytes, parser input,
UART output, storage or filesystem operation, RTC mutation, lock operation,
scheduling, rendering, or rich-terminal work. Ordinary evaluator progress may
advance the Timer counter.

Focused acceptance remains seconds-scale. It pins source identity, definition
order/linkage/body spans, exact growth, the zero scratch initializer, and
load-time purity. It then constructs small positive-capacity rings, verifies
the descriptor bytes and retained payload poison, exercises exact-width copies,
full/empty rejection, FIFO wraparound, pointer-valued peek, count/head/tail
transitions, and normal lock release. Separate bounded edge evidence covers a
zero-capacity ring and signed-negative peek. No simulator-only ring primitive,
worker, scheduler, lock repair, bounds check, or payload initialization is
substituted for the unchanged source.

### Executable descriptor layout

The executable descriptor has six fixed cells, not seven:

| Offset | Field | Meaning |
|--------|-------|---------|
| `+0` | element size | Bytes copied for each push or pop |
| `+8` | capacity | Maximum tracked element count |
| `+16` | head | Index of the next element popped |
| `+24` | tail | Index of the next slot written |
| `+32` | count | Current tracked occupancy |
| `+40` | lock | Initialized from `RING-LOCK`, currently lock 4 |
| `+48` | data | First payload byte; not another descriptor cell |

The descriptor is six cells/48 bytes. All executable accessors put data at
`ring + 48`; there is no seventh descriptor cell.

`RING` captures the current `HERE`, writes the six little-endian cells, allots
`capacity * element-size` bytes, and then defines a named `CONSTANT` that
returns the captured descriptor address. It performs no alignment and does not
clear the allotted payload. In the admitted small-positive domain, a name of
*n* bytes therefore advances hosted `HERE` by
`48 + capacity * element-size + 17 + n` bytes. The following constant header
can be unaligned when the payload length is not cell-aligned.

### Access and mutation words

| Word | Stack Effect | Executable behavior |
|------|--------------|---------------------|
| `RING` | `( elem-size capacity "name" -- )` | Construct the raw descriptor/payload and publish a constant returning it. |
| `RING.ESIZE` | `( ring -- n )` | Fetch the cell at `+0`. |
| `RING.CAP` | `( ring -- n )` | Fetch the cell at `+8`. |
| `RING.HEAD` | `( ring -- addr )` | Return `ring + 16`; it does not fetch the head. |
| `RING.TAIL` | `( ring -- addr )` | Return `ring + 24`; it does not fetch the tail. |
| `RING.COUNT` | `( ring -- n )` | Fetch the count at `+32`. |
| `RING.LOCK` | `( ring -- n )` | Fetch the lock number at `+40`. |
| `RING.DATA` | `( ring -- addr )` | Return `ring + 48`. |
| `RING-FULL?` | `( ring -- flag )` | Return canonical true when signed `count >= capacity`. |
| `RING-EMPTY?` | `( ring -- flag )` | Return canonical true exactly when count is zero. |
| `RING-COUNT` | `( ring -- n )` | Alias the fetched-count behavior. |
| `RING-PUSH` | `( elem-addr ring -- flag )` | Under the descriptor's lock, return zero if full; otherwise forward-copy exactly element-size bytes to `data + tail * element-size`, advance tail modulo capacity, increment count, and return `-1`. |
| `RING-POP` | `( elem-addr ring -- flag )` | Under the descriptor's lock, return zero if empty; otherwise forward-copy exactly element-size bytes from `data + head * element-size`, advance head modulo capacity, decrement count, and return `-1`. |
| `RING-PEEK` | `( idx ring -- elem-addr \| 0 )` | Without locking, reject signed `idx >= count`; otherwise return `data + ((head + idx) MOD capacity) * element-size`. |

All normal push/pop branches first store the descriptor in global `_RP-RING`,
acquire its stored lock, and release the lock selected through that scratch at
the end. A full push does not read its element source; an empty pop does not
write its destination. Successful copy and state-update paths emit no bytes.
For a positive three-slot ring, filling slots A/B/C, popping A, and pushing D
leaves logical peek order B/C/D while the physical slots contain D/B/C.

### Executable limits and source discrepancies

- Capacity zero is constructible. Its initial count makes both `RING-FULL?`
  and `RING-EMPTY?` true. Push takes the full branch and returns zero; pop
  takes the empty branch and returns zero; nonnegative peek returns zero.
  Because `ALLOT` receives zero, `RING.DATA` aliases the following named
  constant's header rather than reserved payload storage.
- `RING-PEEK` has no negative-index check and uses signed `>=` and signed
  `MOD`. With head and count zero in an eight-byte, positive-capacity ring,
  index `-1` returns `RING.DATA - 8`, which is `ring + 40`, the lock cell.
  After head advances to one, index `-1` names payload slot zero, which may be
  stale. A negative index on a zero-capacity ring reaches `MOD 0` and traps
  instead of returning zero. Other high-bit indices can produce pointers
  before the payload or outside mapped memory; callers must not dereference
  them.
- Element size and capacity are unchecked cells. Their multiplication wraps
  to one cell, after which `ALLOT` interprets the result as signed. Negative,
  high-bit, or overflowing inputs can rewind or overlap the dictionary, fail
  after the six raw fields have already been written, or request an enormous
  span. A zero element size with positive capacity allots no payload; pushes
  and pops still update indices/counts, and every admitted peek aliases the
  following constant header.
- Head, tail, count, capacity, element size, lock number, and payload lifetime
  remain publicly writable and are never validated. A malformed head/tail can
  make push/pop copy outside the payload before modulo normalization. Counts
  and range decisions are signed; a high-bit count no longer represents an
  ordinary unsigned occupancy. Source/destination spans, overlap, and object
  ownership are also unchecked. `CMOVE` provides low-to-high overlap behavior,
  not a transactional copy.
- Every normally constructed ring stores the same hardcoded `RING-LOCK` value
  4, serializing unrelated rings. `_RP-RING` is one shared, unlocked scratch
  cell written before acquisition. There is no per-task/core scratch,
  recursion depth, or descriptor-generation ownership. Same-core preownership
  of lock 4 is depthless; a normal ring operation's final unlock releases the
  caller's preexisting critical section.
- Push/pop release their lock only on normal control flow. Copy occurs before
  tail/head normalization, which occurs before count mutation. A memory fault,
  zero-divisor `MOD`, or other exception after acquisition can therefore leave
  lock 4 owned and retain a partial copy or earlier state prefix. The source
  has no `CATCH`/cleanup path. Contended `LOCK` busy-waits through `YIELD?` and
  is outside focused seconds-scale qualification.
- `RING-PEEK` reads count and head separately without a lock and returns a
  direct mutable address with no lifetime token. A concurrent push/pop or
  descriptor mutation can make the decision and returned pointer inconsistent
  or stale. Ring construction likewise has no dictionary lock or rollback.

The qualified safe domain is one core, one ordinary control flow, small
strictly positive element size and capacity, ample dictionary space, valid
mapped source/destination spans of at least element size, canonical fields
maintained only by these words, no pre-held/contentious lock 4, and no
concurrent descriptor or payload mutation. The §18 source ends at line 9278;
the following qualified §19 and §20 slices advance the contiguous frontier
through line 9917. None of these qualifications loads `rich-terminal.f`,
renders or composites a frame, reaches a physical viewer, or advances
rich-terminal input.

---

## §19 Hash Table Primitives

This slice defines fixed-capacity, dictionary-resident open-addressing tables
with byte flags and linear probing. Writers take the shared KDOS hash-table
lock; lookup and iteration are lock-free. Keys and values are fixed-width
binary spans, not counted or NUL-terminated strings.

### Hosted unchanged-source qualification

Exact unchanged `kdos.f` lines 9279 through 9447 contain 169 LF records and
5,352 bytes, with SHA-256
`ce5fc5c20a4905a0092ec28cd647c0d1679317334968db81084aba7bf6410e24`
and Git blob `3c465404ec02b189269d5c982ee360c9d070e638`. The checked fixture includes
the following one-line section sentinel at line 9448, exactly
`\ =====================================================================`
with its terminating LF. That 170-LF-record, 5,424-byte fixture has SHA-256
`9379a85c46423efe2d14242f61bb974f6d1fa746cd9449b046cfbc3dbebdb467`
and Git blob `b75a16f60f80d7885323443843919b8946af38ea`. Line 9449 begins §20 Module
System. The enclosing `kdos.f` Git blob is
`fd017b16dbd3ef4746d0e3467e980c015cf5a664`, from revision
`ed451faccfddb5f3fbb4e2200eb0dd0fdc314f4c`.

The slice publishes 28 definitions. Eleven are variables: constructor scratch
`_HT-KSIZE`, `_HT-VSIZE`, `_HT-NSLOTS`; put scratch `_HTP-KEY`, `_HTP-VAL`,
`_HTP-HT`; get scratch `_HTG-KEY`, `_HTG-HT`; delete scratch `_HTD-KEY`; and
iteration scratch `_HTE-XT`, `_HTE-HT`. The 17 colon words, in source order,
are `HASHTABLE`, `HT.KSIZE`, `HT.VSIZE`, `HT.SLOTS`, `HT.COUNT`, `HT.LOCK`,
`HT.DATA`, `HT.STRIDE`, `HT-SLOT`, `HT-HASH`, `HT-KEY`, `HT-VAL`,
`HT-COUNT`, `HT-PUT`, `HT-GET`, `HT-DEL`, and `HT-EACH`.

Their names occupy 211 bytes, the eleven variable bodies occupy 88 bytes, and
the 28 fixed 17-byte header/semantic slots occupy 476 bytes, so exact hosted
dictionary growth is `211 + 88 + 476 = 775` bytes. All eleven variables
initialize to zero. Loading performs no table construction, CRC transaction,
lock operation, parser input, UART output, storage or filesystem operation,
RTC mutation, scheduling, rendering, or rich-terminal work. Ordinary evaluator
progress may advance the Timer counter.

Focused acceptance remains seconds-scale. It pins source identity, definition
order/linkage/body spans, exact growth, all zero initializers, and load-time
purity. It verifies packed construction and zero-fill, exact mode-0 hashes,
collision/wrap probing, insertion/update/lookup, a full-table silent miss,
deletion/tombstones, physical-order iteration, zero-width aliases, and the
tombstone duplicate/resurrection defect. A bounded nested `HT-EACH` call on
equal-size tables also proves that inner scratch replaces the outer table and
callback for the rest of the outer scan. A direct zero-slot `HT-HASH` proves
the modulo-zero trap after normal CRC release. The unconditional zero-bound
`HT-EACH` loop is recorded structurally and deliberately not executed. No
hosted map, probe repair, reader snapshot, transaction wrapper, or callback
adapter replaces the unchanged source.

### Executable descriptor and slot layout

`HASHTABLE` emits this five-cell, 40-byte descriptor:

| Offset | Field | Meaning |
|--------|-------|---------|
| `+0` | key size | Exact bytes hashed, copied, and compared |
| `+8` | value size | Exact bytes copied for a value |
| `+16` | slots | Fixed physical slot count and probe bound |
| `+24` | count | Tracked number of flag-1 occupied slots |
| `+32` | lock | Initialized from `HT-LOCK`, currently lock 5 |
| `+40` | data | First packed slot |

Each slot has stride `1 + key-size + value-size`: one flag byte, then the key
bytes, then the value bytes. Flag zero means never-used empty, one occupied,
and two tombstone. The constructor writes the five cells, allots
`slots * stride`, zero-fills the complete packed area, and defines a named
`CONSTANT` returning the descriptor. It performs no alignment. In the admitted
small-positive domain, a name of *n* bytes advances hosted `HERE` by
`40 + slots * stride + 17 + n` bytes. The constant header can therefore begin
at an unaligned address.

### Public words and probe behavior

| Word | Stack Effect | Executable behavior |
|------|--------------|---------------------|
| `HASHTABLE` | `( key-size value-size slots "name" -- )` | Construct and zero-fill one packed fixed-capacity table, then publish its descriptor constant. |
| `HT.KSIZE` | `( ht -- n )` | Fetch key size at `+0`. |
| `HT.VSIZE` | `( ht -- n )` | Fetch value size at `+8`. |
| `HT.SLOTS` | `( ht -- n )` | Fetch physical slot count at `+16`. |
| `HT.COUNT` | `( ht -- n )` | Fetch tracked occupied count at `+24`. |
| `HT.LOCK` | `( ht -- n )` | Fetch lock number at `+32`. |
| `HT.DATA` | `( ht -- addr )` | Return `ht + 40`. |
| `HT.STRIDE` | `( ht -- n )` | Return wrapped cell sum `1 + key-size + value-size`. |
| `HT-SLOT` | `( slot# ht -- addr )` | Return `data + slot# * stride` without a bounds check. |
| `HT-HASH` | `( key-addr ht -- slot# )` | Compute `CRC32-BUF(key,key-size) MOD slots`. |
| `HT-KEY` | `( slot-addr -- key-addr )` | Return `slot + 1`. |
| `HT-VAL` | `( slot-addr ht -- val-addr )` | Return `slot + 1 + key-size`. |
| `HT-COUNT` | `( ht -- n )` | Alias the fetched-count behavior. |
| `HT-PUT` | `( key-addr val-addr ht -- )` | Under the stored lock, update a matching occupied slot or insert immediately at the first empty/tombstone; silently return unchanged if every slot is occupied by other keys. |
| `HT-GET` | `( key-addr ht -- val-addr \| 0 )` | Without an HT lock, stop absent at the first empty, skip tombstones, and return the direct value pointer for the first exact key match. |
| `HT-DEL` | `( key-addr ht -- flag )` | Under the stored lock, mark the first exact match tombstone, decrement count, and return `-1`; return zero at the first empty or after a full miss. |
| `HT-EACH` | `( xt ht -- )` | Without locking, visit physical slots from zero upward and execute `xt ( key-addr val-addr -- )` for each flag-1 slot. |

`HT-HASH` uses the already-qualified `CRC32-BUF`: mode 0, all-ones seed and
XOR-out, non-reflected CRC-32/BZIP2. It is not the reflected IEEE CRC used by
GPT. With a small positive slot count, the finalized CRC is reduced by signed
`MOD`; probing starts there, increments and wraps by one, and examines at most
exactly `slots` positions. Count is not consulted to terminate or admit a
probe. All normal calls emit no UART bytes.

Insertion publishes flag one, then copies key, then value, then increments
count. A matching update copies only the value and leaves count unchanged.
Deletion publishes flag two before decrementing count and does not erase key
or value. `HT-EACH` skips empty/tombstone flags and exposes physical slot
order, not insertion or hash order.

### Executable limits and source discrepancies

- Tombstone handling breaks unique-key update semantics. `HT-PUT` inserts at
  the first tombstone without continuing to search for a matching occupied
  key later in the same probe chain. For colliding A then B, deleting A and
  putting B again creates two physical B entries and increments count. GET
  selects the newer first copy; deleting it reveals the older B and its old
  value, so the key appears to resurrect. A second deletion is required.
- Count is a wrapping physical-occupancy cell, not a unique-key count or a
  trusted capacity invariant. It is incremented only after flag/key/value
  publication and decremented only after tombstone publication. A fault,
  manual flag mutation, duplicate creation, underflow, overflow, or concurrent
  observation can disagree with physical flags. Probing ignores count, and a
  full absent `HT-PUT` returns no status to distinguish its silent drop.
- Writer ordering is incompatible with coherent lock-free readers. A new
  entry becomes flag-1 visible before its key and value are copied; a GET or
  EACH can therefore match old/partial key bytes and expose old/partial value.
  Updating an occupied value also mutates it in place while visible. Delete
  publishes the tombstone before count changes, and an already-returned value
  pointer remains usable across deletion or slot reuse. There is no memory
  fence, snapshot, generation, or lifetime token.
- Every normal table stores shared lock 5, while all constructor, put, get,
  delete, and iteration scratch is global. PUT and DEL write shared `_HTP-HT`
  before acquiring the lock; a contending caller can overwrite the active
  writer's target while it waits. Concurrent GETs overwrite `_HTG-*` without
  a lock. Nested EACH replaces `_HTE-HT`/`_HTE-XT`; the outer `DO` retains its
  original limit while subsequent addresses and callbacks use the replacement
  globals. The words are not reentrant or multicore-safe despite writer lock
  acquisition.
- Hashing uses the one checked global CRC transaction. A preexisting CRC
  owner, including the same `(COREID,TASK-ID)`, makes `CRC-MODE!` fail and
  throw. PUT and DEL have already acquired lock 5 at that point, so the throw
  bypasses their final unlock. A key-span fault after CRC acquisition can
  strand both CRC ownership and, for a writer, lock 5. Normal hashing finalizes
  and releases CRC but does not preserve a caller's prior mode/accumulator
  state. Same-core preownership of lock 5 is depthless and a normal writer's
  final unlock releases that caller critical section.
- GET returns direct mutable storage. EACH passes direct pointers to an
  unchecked XT, holds no lock, catches no throw, and offers no early-stop
  result. The callback must consume exactly `( key-addr val-addr )` and return
  nothing: extra results make the trailing `DROP` discard callback output
  instead of the retained slot and leak/corrupt the outer stack. A recursive
  EACH or callback mutation of the same table is outside the contract.
- Key size, value size, slot count, count, lock, flags, and all packed bytes
  remain publicly writable and unvalidated. `HT-SLOT` accepts any signed or
  high-bit index. Stride addition, data-size multiplication, address
  arithmetic, count changes, and probe increments wrap one cell. Invalid
  geometry can rewind/overlap the dictionary, partially publish construction,
  address another object, or drive CRC, `FILL`, `CMOVE`, or `DO` through an
  enormous span. Flags other than 0, 1, and 2 are silently skipped.
- Key size zero is executable but degenerate: hashing reads no key bytes,
  every key hashes to slot zero, and zero-length `SAMESTR?` makes all callers'
  keys equal. Value size zero copies no value bytes; a successful GET returns
  the address immediately after the key, which aliases the next slot flag or
  the following constant header. Neither case supplies ordinary map semantics.
- Slot count zero allots and fills no packed data, so `HT.DATA` aliases the
  following constant header. `HT-HASH`, GET, PUT, and DEL reach signed
  `MOD 0`; writers already hold lock 5 when they trap. `HT-EACH` uses plain
  `slots 0 DO`, not `?DO`, so equal zero bounds enter a wrapping 2^64-iteration
  walk rather than returning. Focused acceptance does not execute that loop.
- Tombstones retain deleted key/value bytes, tables never resize or compact,
  and no ownership record binds returned pointers to a live table or slot
  incarnation. Overlapping key/value/table spans inherit forward `CMOVE`
  behavior and are not transactional.

The qualified safe domain is one core/task, one nonnested operation at a time,
no active CRC transaction, small strictly positive key/value sizes and slot
count with overflow-free geometry and ample dictionary space, canonical
immutable descriptor fields, valid mapped nonoverlapping key/value spans, no
reader/writer overlap, and no pre-held/contentious lock 5. `HT-EACH` additionally
requires a nonthrowing, result-free callback that neither recurses nor mutates
the table. Unique-map callers must avoid updating an existing key when an
earlier tombstone can occur in its probe chain; the simplest admitted subset
does not update collision clusters after deletion. The following qualified
§20 slice advances the contiguous frontier through line 9917; line 9918 is
the §14 Startup sentinel. Neither qualification adds a rich-terminal module,
rendering, composition, physical viewing, or input work.

---

## §20 Module Registry

### Hosted source qualification

Exact current `kdos.f` lines 9652 through 10144 contain 493 LF records and
16,157 bytes, with SHA-256
`e3b84f6fbb348c2275c2e4339bdb92f398e621c437dcc975949611d0e367d265`
and Git blob `7b616252e40b75bdd9fa82fbc5fc6c0f2c47ae64`. The checked fixture includes
the following one-line §14 Startup sentinel at line 10145. That 494-LF-record,
16,229-byte fixture has SHA-256
`cf818fbb9facbe2a06a825a6ba3cd6738b73d97793f423829b4386bc89b03a9d`
and Git blob `881609bc61944004c8f8442eb22a527f132ebbd8`. Line 10146 begins §14 Startup.

The slice publishes 75 definitions: 46 colon words, 16 zero-initialized
variables, seven ordinary constants, four `CREATE` objects, and two `DEFER`
words. Their 859 name bytes, 353 dictionary-body bytes, and 1,275 fixed hosted
header/semantic-slot bytes advance the canonical hosted dictionary by exactly
2,487 bytes. `_MOD-INLINE` contributes 128 zero bytes; `_MOD-REG` initializes
to the inline address, 16 buckets, zero module names, an inline ownership flag
of zero, lock 5, and zero loaded files; `_PS-TAG` contains `PROVIDED` plus
NUL. `_MOD-ALLOCATE`/`_MOD-FREE` bind to Bank-0 `DMA-ALLOCATE`/`DMA-FREE`, and
the three existing loader transaction hooks bind to the module commit,
rollback, and after-release actions.

The load allocates no extended memory. `REQUIRE` keeps the source and
directory each load started from on the stack that the loader defines for
`LOAD`, which lies in the dictionary with the loader's frames. No registry
node or heap bucket is allocated at load time. Apart from dictionary
publication, deferred rebinding, and ordinary timer progress, loading performs
no filesystem/media access, hash, lock, parser input, UART output, RTC
mutation, scheduling, rendering, or rich-terminal work.

Thirteen focused tests qualify exact/case-sensitive identity, FNV-1a hashing,
duplicate neutrality, ordinary ID bounds, node OOM, stable-node rehash growth,
retry after best-effort bucket-allocation failure, full loader-frame
commit/rollback, prescan token and line boundaries, pre-registration OOM
cleanup before source execution, a real pathless in-memory MP64FS self-cycle
that reads its file once, duplicate `REQUIRE`, exact `MODULES` output, and
nested child success joining the parent's registry and dictionary rollback
closure. Successful nested provisional IDs merge into their parent and roll
back, together with nested definitions, if the parent later fails. Five tests
concern the entries for loaded files. Four drive `REQUIRE` through a module
source that the test serves and that records each call. They show that a file
whose module is loaded is resolved and not read, that a second file of a
loaded module is read once, that a file without an identity is read every
time and evaluated once, that a failed load removes the file entries it made,
that identities stay with the source that gave them, and that bucket growth
counts names and files together. The fifth, on MP64FS, shows that a file
entry which cannot be allocated rolls its module name back and that a loaded
MP64FS file is not read again. The tests use the ordinary source definitions
and existing filesystem/loader words; the simulator adds no module shortcut
or new runtime capability.

### Public identity contract

Parsed KDOS modules identify themselves with exact, case-sensitive evaluator
tokens. `PROVIDED-SPAN` instead accepts the exact bytes of a mapped
caller-owned span; those bytes need not be printable or parseable later. A
logical module ID is independent of the MP64FS filename or path passed to
`REQUIRE`; filesystem component limits therefore do not truncate or otherwise
change module identity. The qualified useful domain is 1 through 246 bytes.
That is the largest `PROVIDED ` declaration accepted by the evaluator's
255-byte physical line (minus the eight-letter word and its separating blank).
Empty and ordinary longer IDs throw rather than aliasing a shorter name. The
signed high-bit length discrepancy is recorded below and is not admitted.

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `PROVIDED` | `( "id" -- )` | Register the exact ID.  A duplicate is an allocation-neutral no-op.  A new entry leaves no result; an entry-allocation failure throws. |
| `PROVIDED-SPAN` | `( id-addr id-len -- )` | Register the exact caller-owned byte span with the same duplicate, allocation, and active-loader transaction semantics as `PROVIDED`. |
| `MODULE?` | `( "id" -- flag )` | Return one flag indicating whether the exact ID is pending or committed. |
| `REQUIRE` | `( "path" -- )` | Resolve a Forth source path through the current module source and load the file. A file whose module is loaded, known by the identity its source gives, is not read again. When a file's first exact-uppercase, first-token `PROVIDED` ID is already present, skip evaluation as a stack-neutral no-op. A newly evaluated source may intentionally leave its own data-stack results. |
| `MODULES` | `( -- )` | Print every exact registered ID and the exact count, leaving no data-stack cells.  Enumeration order is unspecified. |

All five public operations are core-0-only.  Registration bookkeeping never
appears on the public data stack: `PROVIDED`, `PROVIDED-SPAN`, and `REQUIRE`
leave no private status cells, `MODULE?` leaves exactly its flag, and `MODULES`
only prints.  If
`REQUIRE` evaluates a new source, values intentionally left by that source are
preserved. If the exact ID was already registered, the source is not evaluated
and the duplicate load changes neither the stack nor persistent allocation;
it still performs the filesystem lookup, transfer allocation/read, and
prescan described below.

### Storage and growth

The registry is a module-specific chained hash table.  Each stable entry owns
the complete ID bytes in the Bank 0 heap through private wrappers over
`DMA-ALLOCATE` and `DMA-FREE`; it therefore remains valid across
`ENTER-USERLAND`, `LEAVE-USERLAND`, and `XMEM-RESET`.  A small inline bucket
vector is the initial lookup-performance seed, not an entry limit.  Entry
capacity is bounded by available Bank 0 heap memory.

A committed insertion may trigger best-effort allocation of a larger bucket
vector.  If that performance allocation fails, KDOS retains the old chains and
the new entry remains registered and findable.  By contrast, failure to
allocate a node for a previously absent ID throws.  `REQUIRE` performs that
provisional registration before evaluating any source line, so registry OOM
cannot execute a source prefix.  Exact duplicate lookup happens before
allocation, preserving idempotence even under memory pressure.

### Loading, cycles, and rollback

Before walking source, `REQUIRE` prescans for the first evaluator line whose
first token is `PROVIDED` and provisionally registers its exact following ID.
Presence includes provisional entries, so mutual and longer dependency cycles
terminate without recursively evaluating the same module. Every additional
new `PROVIDED` ID declared while that source is active belongs to the same
loader frame. Successful nested evaluation merges that frame's provisional
chain into its parent; only successful outermost completion commits the set.

If source evaluation exits through a catchable guest `THROW`, KDOS first
unwinds the evaluator to that loader frame's depth checkpoint, removes and
frees every provisional registry entry owned by the frame (including
successful nested chains merged into it), and restores the frame's saved
`HERE`/`LATEST`. It then resets evaluator state, clears the evaluator's
status, releases the transfer allocation, restores loader and
relative-directory state, and rethrows. This
makes compilation within the active dictionary zone transactional for admitted
checked failures. Output, allocator/registry effects outside the provisional-ID
chain, object/media effects, and other non-dictionary source effects are not
rewound. After the source is corrected, its rolled-back IDs and definitions can
be registered and loaded normally on retry.

Undefined/overlong-line status and unfinished final compiler/control state use
that same failure lifecycle rather than nominally committing: evaluator depth
is unwound, the active transaction rolls back, allocation and frame are
released, after-release runs, ambient loader/CWD state is restored, and the
established outward error/throw convention is preserved. Checked statuses 1
through 4 are rethrown as the same positive values, while status 5 maps back to
the exact source code retained in `EVAL-THROW`. `EVAL-STATUS` reads zero once
the code is thrown, since the code carries the failure. A failed checked extent read
rethrows the exact nonzero code retained in `DISK-IO-IOR`, also only after the
common rollback and cleanup. `REQUIRE`,
`PROVIDED`, their stack effects, and module identity are unchanged.
Task-resetting `ABORT`/`ABORT"` and host or memory faults that never become
guest `THROW` bypass this `CATCH` boundary; the loader repair does not promise
cleanup or transactionality for those exits.

### Executable limits and source discrepancies

- Prescan is lexical, not evaluator-aware. It considers only the first token
  of each LF-delimited physical line, skips byte 32 only, requires the exact
  uppercase bytes `PROVIDED`, and returns the first match. A leading tab does
  not count as whitespace, one terminal CR is stripped as it is for evaluation, lowercase
  `provided` is not found even though dictionary lookup later executes it
  case-insensitively, and a token inside an unfinished colon definition is not
  distinguished from interpret state. Sources outside this narrow spelling
  and layout lose duplicate skipping and pre-evaluation cycle breaking.
- A first matching line longer than 255 bytes, or a matching line with no ID,
  returns `( 0 0 true )`; insertion then throws `_MOD-E-BAD-ID` and no later
  declaration is considered. Only the first prescanned ID is installed before
  evaluation. Later `PROVIDED` declarations join the active transaction only
  when execution reaches them.
- The public upper-bound checks use signed `>`. Ordinary nonnegative lengths
  above 246 are rejected, but a cell with bit 63 set can bypass that comparison
  and then drive wrapped allocation, hashing, `CMOVE`, or unmapped access.
  Such lengths are unsafe, are not a signed-ID extension, and are outside the
  qualified domain.
- Caller spans are trusted and are hashed before allocation and copying. An
  unmapped span faults, while mutation during a reentrant allocator callback
  can publish copied bytes under the hash computed for their earlier contents.
  Arbitrary accepted bytes can include blanks, NULs, newlines, or terminal
  controls; some such IDs cannot be reconstructed through parsed `MODULE?`
  and `MODULES` emits them without escaping.
- A duplicate `REQUIRE` still has its module source resolve the path; the
  built-in source runs `FS-ENSURE` and looks the name up. When the registry
  holds the identity the source gives the file, the load ends there, with no
  allocation, read, loader frame, or prescan, and the storage completion
  state is unchanged. A file whose source gives no identity is allocated,
  read, and prescanned before its frame is released, so raw-loader side
  effects can change even though dictionary, registry, and persistent
  allocation do not.
- The loader does not require a module file type or flags; that boot/module
  policy remains open. The pinned pre-decision source performed read and
  prescan before `_LD-WALK-GUARDED`, allowing an early storage, descriptor, or
  memory fault to strand allocation/frame state. That lifecycle is no longer
  conforming for admitted catchable errors: checked read I/O, translated
  evaluator status, source `THROW`, and module errors delivered as guest
  `THROW` perform the cleanup described above. Task-resetting aborts and
  backend faults outside guest `THROW` are not newly covered. Rollback includes
  provisional module IDs and the active-zone dictionary checkpoint; output, allocator/registry effects
  outside that ID chain, and storage mutation are not retroactively made atomic
  by this decision.
- Relative path handling on the built-in MP64FS source inherits
  `_RESOLVE-PATH` and fixed parser storage. A missing intermediate component
  reports through that resolver but does not stop the source, which goes on
  to look up the rejected component's name; oversized component sequences can
  overrun the fixed path scratch.
  Qualification covers direct root filenames and a bounded nested dependency,
  not those malformed paths.
- Registry buckets, loader globals, prescan scratch, the loader's stack of
  sources and directories, and list
  scratch are runtime-global and not reentrant. Module operations are public
  only on core 0. Registry lock 5 is also the global hash-table writer lock.
  `MODULES` holds it and then UART lock 1 while it exposes raw ID bytes in
  bucket/chain order. Its `CATCH` releases both locks
  for an ordinary guest `THROW`, but acquisition faults, machine faults, or a
  competing reverse lock order remain outside the contract.
- Nodes are stable Bank-0 allocations and growth occurs only after entry count
  exceeds twice the bucket count. Bucket growth is best-effort and allocation
  failure leaves the old registry usable; node allocation failure is fatal.
  Count, hash-chain links, descriptor cells, allocator results, and arithmetic
  are otherwise trusted. There is no public removal, reset, or reclamation of
  committed module IDs.

```forth
PROVIDED example.codec       \ parsed exact-ID registration
S" generated.codec" PROVIDED-SPAN  \ runtime exact-ID registration
MODULE? example.codec .      \ true
REQUIRE networking.f         \ guarded by networking.f's PROVIDED ID
MODULES                      \ exact IDs plus count
```

---

## Quick Reference Card

### Most-Used Words by Task

**Working with buffers:**
```forth
0 1 256 BUFFER name      \ create
42 name B.FILL           \ fill
name B.INFO              \ inspect
name B.SUM .             \ measure
BUFFERS                  \ list all
```

**Running kernels:**
```forth
name kstats              \ sum min max
name khistogram .HIST    \ histogram
name knorm               \ normalize to 0–255
```

**Building pipelines:**
```forth
8 PIPELINE p
' step1 p P.ADD
' step2 p P.ADD
p P.RUN                  \ run
p P.BENCH                \ benchmark
```

**Managing files:**
```forth
DIR                      \ list files
CAT filename             \ print file
LOAD script.f            \ evaluate Forth source
buf SAVE-BUFFER fname    \ requires full-primary mapped backing; see §7.6
```

**Managing modules:**
```forth
REQUIRE module.f         \ load once when source declares PROVIDED
MODULE? exact-id         \ query exact, case-sensitive identity
MODULES                  \ list exact identities and count
```

**Task registry / synchronous execution:**
```forth
' work BG                \ spawn and run before returning
TASKS                    \ list tasks
SCHEDULE                 \ run READY table entries synchronously
```

**Multicore source surface on the hosted one-core profile:**
```forth
0 CORE-WAIT             \ idle worker-slot check returns
0 LOCK  0 UNLOCK        \ depthless same-core lock wrapper
pipe P.RUN-PAR          \ ordinary ordered P.RUN fallback
CORES                   \ show only core 0 as self/running
\ CORE-RUN has no valid target; BARRIER exposes equal-bound DO defect
```

**Dashboard:**
```forth
SCREENS                  \ full TUI
DASHBOARD                \ text overview
STATUS                   \ one-liner
HELP                     \ reference
```

---

## §16 Network Stack

TCP/IP stack components built on the NIC hardware (§16–§16.11 in
`networking.f`). The standard autoexec loads them after entering userland.
Bottom-up: Ethernet → ARP → IPv4 → ICMP → UDP → DHCP → DNS → bounded TCP →
TLS 1.3. The feature inventory does not supersede the TCP and TLS qualification
limits stated below.

### §16 Ethernet Framing

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `ETH-BUILD` | `( dst src etype payload paylen frame -- total )` | Build an Ethernet frame in caller-provided storage; return 0 without mutation when `paylen` is outside 0..1500. |
| `ETH-SEND` | `( buf len -- )` | Transmit one complete 14..1514-byte Ethernet frame; invalid lengths are not sent. |
| `ETH-RECV` | `( -- len \| 0 )` | Receive into `ETH-RX-BUF`; reject runts and frames over the 1514-byte no-FCS limit. |

### §16.1 ARP

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `ARP-LOOKUP` | `( ip -- mac \| 0 )` | Return the MAC address for a reachable neighbor, or zero. |
| `ARP-INSERT` | `( ip mac -- )` | Publish/update a reachable neighbor; a late reply can rescue the same incomplete or failed entry. |
| `ARP-ENSURE` | `( ip -- entry \| 0 )` | Coalesce a neighbor-owned nonblocking discovery intent without transmitting. |
| `ARP-RESOLVE` | `( ip -- mac )` | Resolve IP to MAC via ARP request.  Blocks until reply. |
| `ARP-HANDLE` | `( -- flag )` | Validate and handle the frame in `ETH-RX-BUF`; sender L2/L3 identities must agree. |

### §16.2 IPv4

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `IP-BUILD` | `( proto dst payload paylen -- buf total )` | Build an IPv4 packet with the RFC ones-complement header checksum; payloads are limited to 1480 bytes and invalid input returns `0 0`. CRC is not an IP checksum. |
| `IP-SEND` | `( proto dst buf len -- ior )` | Send IP packet: route/ARP-resolve → Ethernet → NIC TX. Returns −1 for an invalid length or failed ARP resolution. |
| `IP-RECV` | `( -- hdr ip-len \| 0 0 )` | Accept only captured, checksum-valid IPv4/IHL=5 packets within the 1500-byte IP MTU; reject fragments. |
| `NEXT-HOP` | `( dst-ip -- hop-ip )` | Route: if dst is on subnet, return dst; otherwise return gateway. |

### §16.3 ICMP

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `PING` | `( ip count -- )` | Send `count` ICMP echo requests and print results. Replies must match the target source address, identifier, and sequence. |
| `PING-IP` | `( a b c d count -- )` | Dotted-quad convenience wrapper for `PING`. |

### §16.4 UDP

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `UDP-SEND` | `( dst-ip dst-port src-port buf len -- ior )` | Send a UDP payload up to 1472 bytes; return −1 without sending for invalid lengths or failed ARP resolution. |
| `UDP-RECV` | `( -- src-ip udp-buf udp-len \| 0 0 0 )` | Receive only complete UDP headers whose declared length is bounded by and consistent with IPv4 before checksum verification. |

### §16.5 DHCP

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `DHCP-START` | `( -- flag )` | Run full DHCP DISCOVER/OFFER/REQUEST/ACK.  Configures MY-IP, NETMASK, GW-IP. |

### §16.6 DNS

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `DNS-RESOLVE` | `( c-addr len -- ip \| 0 )` | Resolve an A record; require matching server IP/ports, transaction ID, and echoed question, with every name/RR walk bounded by the UDP response length. |
| `DNS-LOOKUP` | `( "name" -- ip \| 0 )` | Parse domain from input, resolve via DNS. |

### §16.7 TCP

TCP has a bounded one-outstanding-segment send path, a 3-way handshake, receive
ring, passive open, TIME_WAIT reaper (60 s 2×MSL), and 1–256 TCB slots currently
derived from 25% of XMEM. The 256 ceiling is an implementation policy limit,
not a wire or architectural requirement. The standard networking loader
requires XMEM. A guarded one-connection Bank-0 allocation path remains for
manually composed builds, but it is not a qualified deployment profile. The
logical TLS-capable table cost is 238,440 bytes per connection; backing
allocator alignment rounds the four allocations independently. Exact XMEM
totals are 238,448, 476,880, and 715,328 bytes for one through three
connections.

Do not read the current fields as a general sliding window. The qualified data
profile retains one segment, admits against the peer/congestion windows,
advances only strict wrap-safe cumulative ACKs, trims an acknowledged prefix,
and replays the retained suffix from `SND-UNA` through bounded exponential RTO.
Fast retransmit and pure/window ACKs use the same retained intent model. Cache
loss is local backpressure: neighbor-owned ARP probing proceeds cooperatively,
TCP retry budget changes only after a replay reaches the NIC, and terminal
failure remains owner-visible until explicit cleanup.

Active open retains and replays its SYN from the original ISS. `SYN-SENT`
admits only an exact payload-free SYN+ACK acknowledging `ISS+1`; a bare SYN is
ignored because simultaneous open is outside this profile. Establishment
durably schedules the final ACK, and an exact duplicate SYN+ACK caused by a
lost final ACK is re-ACKed without disturbing established state. Passive open
admits only a bare SYN with no payload, reserves backlog before allocating a
child, records the exact listener incarnation, requires the expected sequence
and an ACK covering its SYN, and replays SYN+ACK with bounded exponential RTO.
Wire retry counts advance only after NIC admission; a separate bounded local
control-admission stall covers unresolved neighbors and NIC backpressure.
Retry or stall exhaustion reclaims the half-open child and releases its
reservation.

Each 5,952-byte TCB has an embedded **accept queue** (8 slots) plus exact
incarnation and authority state. `AQ-RESERVED` covers both half-open and queued
children, so the combined passive backlog cannot exceed eight. Queue slots
store `(slot+1, generation)`, not reusable pointers. `TCP-ACCEPT-CLAIM`
validates the exact attached listener, the child's generation and parent token,
and its queued/unowned state before transferring it to the new descriptor
owner. Listener teardown reclaims both half-open and queued children by exact
parent generation. Eight is the current safe implementation backlog, not a
universal capacity claim; making it caller/configuration-derived remains later
capacity work.

Attached transport authority is `(TCB address, generation, owner)`. A
1,112-byte TLS context stores the TCB generation at +968, its own incarnation
at +976, its reciprocal socket owner at +984, slot/close lifecycle at +992,
and a TLS 1.2 handshake's two randoms and master secret from +1000. `TLS-CLOSE-FREE` marks a released slot while preserving its last
generation, so one claim creates exactly one live incarnation. A 344-byte
socket descriptor stores the common generation at +32; its +40...+343 tail is
used only by secure listeners for copied credential/policy state, including the
protocol-defined 255-byte ALPN maximum. A TLS socket is valid only when
descriptor and context name each other and the context and TCB also form an
exact reciprocal pair. Graceful TLS
close retains the exact protected `close_notify` record until ACK and refuses
FIN while it remains in flight. FIN-WAIT-1, CLOSING, and LAST-ACK replay FIN
with bounded exponential RTO; FIN-WAIT-2 terminates after 60 seconds.
TIME-WAIT re-ACKs an exact duplicate FIN and restarts its 2MSL quarantine.

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `TCP-CONNECT` | `( ip remote-port local-port -- tcb \| 0 )` | Start an active open and return its SYN-SENT TCB. If the SYN cannot be emitted, reclaim the TCB and return 0. |
| `TCP-CONNECT-ATTACH` | `( ip remote-port local-port owner -- tcb generation ior )` | Atomically start an active open and attach its exact incarnation to one nonzero owner; reclaim the TCB if attachment fails. |
| `TCP-LISTEN` | `( port -- tcb )` | Passive open: listen for incoming SYN.  Initialises accept queue. |
| `TCB-HANDLE@` | `( tcb -- slot+1 generation )` | Return the exact incarnation token for a TCB. |
| `TCB-HANDLE-RESOLVE` | `( slot+1 generation -- tcb \| 0 )` | Resolve only a live, non-reserved exact incarnation. |
| `TCP-ATTACH` | `( tcb owner -- generation ior )` | Exclusively attach an eligible live TCB to a nonzero owner; one owner cannot attach to two TCBs. |
| `TCP-DETACH` | `( tcb generation owner -- ior )` | Remove only an exact reciprocal attachment. |
| `TCP-ACCEPT-CLAIM` | `( listener listener-generation listener-owner child-owner -- child child-generation ior )` | Validate the listener and queued child tokens, dequeue, and transfer the child to its new owner atomically. |
| `TCP-SEND-READY?` | `( tcb -- flag )` | Nonblocking readiness: established/close-wait, no retained flight, positive peer/congestion capacity, reachable neighbor, and idle NIC. A cache miss coalesces discovery but accepts no bytes. |
| `TCP-SEND` | `( tcb buf len -- actual )` | Accept at most one 1460-byte segment and the usable peer/congestion capacity. The cache-only send returns zero without advancing or overwriting retained state on neighbor/NIC backpressure. |
| `TCP-SEND-EXACT` | `( tcb buf len -- actual )` | All-or-none variant for an MSS-fitting protected record: zero or the exact requested length. |
| `TCP-RECV` | `( tcb buf maxlen -- len )` | Receive data.  Returns bytes read. |
| `TCP-POLL` | `( -- )` | Process at most one incoming IP frame, then perform at most one round-robin neighbor/TCP wire attempt or terminal publication. |
| `TCP-CLOSE-TRY` | `( unowned-tcb -- ior )` | Begin graceful close for an unattached TCB; reject attached authority and preserve state on failed FIN admission. |
| `TCP-CLOSE` | `( unowned-tcb -- )` | Compatibility wrapper that drops `TCP-CLOSE-TRY` status. |
| `TCP-OWNER-CLOSE` | `( tcb generation owner -- ior )` | Validate exact attached authority, begin graceful close, and detach only after success. Unacknowledged retained bytes return busy before FIN. |
| `.TCP` | `( -- )` | Print all active TCB connections. |
| `TCP-ABORT` | `( unowned-tcb -- status )` | Compatibility abort for an unattached connection; make one cache-only RST attempt when synchronized. |
| `TCP-OWNER-ABORT` | `( tcb generation owner -- status ior )` | Validate exact attached authority, optionally attempt one cached-route RST, and reclaim synchronously. |
| `TCB-USAGE` | `( -- used total )` | Count active (non-CLOSED) TCBs and pool size. |
| `TCB-REAP-TW` | `( -- )` | Reclaim TCBs stuck in TIME_WAIT past 2×MSL (60 s of `MS@` uptime, independent of the wall clock). |
| `TCB-FLUSH-TIMEWAIT` | `( -- )` | Force-reclaim all TIME_WAIT TCBs (test/debug). |
| `TCP-2MSL` | `( -- ms )` | TIME_WAIT duration constant (60 000 ms). |
| `/AQ-CAP` | `( -- n )` | Accept-queue capacity per listener (8). |
| `AQ-PUSH` | `( new-tcb listener -- flag )` | Validate passive lineage and enqueue the child's slot+1 and generation; -1 ok, 0 rejected. |
| `AQ-POP` | `( listener -- slot+1 generation \| 0 0 )` | Dequeue the oldest generation-bearing child token and release its backlog reservation. |

### §16.7a–§16.7d Certificate Verification

ASN.1/DER parsing, bounded X.509 path validation, P-256 and P-384 ECDSA,
RSA of any width on the multi-precision Montgomery module, and TLS
Certificate/CertificateVerify handler wiring.

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `DER-TAG@` | `( addr -- tag )` | Read DER tag byte. |
| `DER-LEN@` | `( addr -- len hdr-bytes )` | Decode DER length (short + long form 81/82/83/84). |
| `DER-NEXT` | `( addr -- val-addr val-len next-addr )` | Parse one TLV element, return value and next position. |
| `DER-ENTER` | `( addr -- inner-addr inner-len )` | Enter a constructed element (SEQUENCE, SET, context-tagged). |
| `DER-SKIP` | `( addr -- next-addr )` | Skip one TLV element entirely. |
| `DER-FIND-TAG` | `( addr limit tag -- val-addr val-len \| 0 0 )` | Find first element with matching tag. |
| `X509-PARSE` | `( cert clen -- ior )` | Parse a DER X.509 certificate into compatibility buffers. Returns 0, -1 for malformed or oversized copied fields, or -2 for a well-formed unsupported key profile. |
| `X509-DESC-PARSE` | `( cert clen desc -- ior )` | Parse one positive caller-bounded exact DER span into a 256-byte borrowed-slice descriptor: RSA keys of 2048 to 8192 bits with an exponent below 2^33, P-256 and P-384 keys, any well-formed signature algorithm (`X509-SIG-OTHER` for those the verifier does not check), and NameConstraints. Returns 0, -1 for malformed input, or -2 for a well-formed unsupported key. It has no generic 128..8192-byte policy bound; provisioning and wire consumers impose their own profile limits. |
| `X509-NC-VALID?` | `( a u -- flag )` | A whole DER NameConstraints value: permitted and/or excluded nonempty subtree lists, bases only. |
| `X509-NC-CERT-OK?` | `( nc-a nc-u cert -- flag )` | Every name of the certificate, its nonempty subject and each subjectAltName, lies within the constraints; DNS and IP names against both subtree lists, directory names against permitted subtrees by leading RDNs, other forms fail closed. |
| `TLS-TRUST-LOAD` | `( bundle-a bundle-u -- ior )` | Replace the trust anchors with an MPTA version 2 bundle, copied into storage sized to it: global or scoped anchors, distrust-after dates and imposed name constraints. |
| `X509-CHECK-HOST` | `( hostname hlen -- flag )` | Verify hostname against SAN dNSNames. Supports wildcards. 0=match, -1=no match. |
| `EC-DOUBLE` | `( Px Py Pz Rx Ry Rz -- )` | P-256 Jacobian point doubling. |
| `EC-ADD` | `( P1x P1y P1z P2x P2y P2z Rx Ry Rz -- )` | P-256 Jacobian point addition. |
| `EC-AFFINE` | `( Jx Jy Jz Ax Ay -- )` | Convert Jacobian → affine coordinates. |
| `EC-MUL` | `( k Px Py Rx Ry -- )` | Scalar multiplication k*P (double-and-add, 256-bit). |
| `ECDSA-P256-VERIFY` | `( hash pubkey sig slen -- flag )` | Verify ECDSA-P256-SHA256 signature. 0=valid, -1=invalid. |
| `MPM-CONTEXT-SIZE` | `( digits -- u )` | Bytes of a Montgomery context for a modulus of the given number of 256-bit digits. |
| `MPM-INIT` | `( modulus digits ctx -- ior )` | Set up a context for an odd little-endian modulus whose top digit is nonzero; computes n' and R^2 mod n. 0 or -1. |
| `MPM-MUL` | `( a b out ctx -- )` | Montgomery product a*b*R^-1 mod n on the Field ALU's raw multiply; out may be a or b. |
| `MPM-ADD` / `MPM-SUB` | `( a b out ctx -- )` | Modular sum and difference for operands below n. |
| `MPM-TO` / `MPM-FROM` | `( a out ctx -- )` | Convert into and out of Montgomery form. |
| `MPM-EXP` | `( base exp exp-u out ctx -- )` | Montgomery-form power with a big-endian exponent; out must not be base. |
| `RSA-E-BUSY` | `( -- -2 )` | RSA's shared workspace is in use, or the caller is off core 0. |
| `RSA-E-ALLOC` | `( -- -3 )` | RSA's workspace could not grow to the modulus. |
| `RSA-PUBLIC` | `( sig sig-u key em -- ior )` | em <- sig^e mod n at the modulus' length for an `RSA-KEY` record (big-endian modulus and exponent, any width). |
| `RSA-PKCS1-VERIFY` | `( hash hash-u sig sig-u key -- flag )` | Verify exact PKCS#1 v1.5 for a 32-, 48- or 64-byte SHA-2 digest. 0=valid, -1=invalid, or an RSA error. |
| `RSA-PSS-VERIFY` | `( hash hash-u sig sig-u key -- flag )` | Verify EMSA-PSS with MGF1 over the digest's hash and a salt as long as the hash. |
| `ECDSA-P384-VERIFY` | `( hash hash-u pubkey sig slen -- flag )` | Verify an ECDSA P-384 signature over the digest's leftmost 384 bits; pubkey is 97 bytes, 04 || X || Y. 0=valid, -1=invalid. |
| `X509-VERIFY-SIGNED-BY` | `( child issuer -- ior )` | Check child's signature with issuer's key: ECDSA P-256/SHA-256, P-384/SHA-384, or RSA PKCS#1 v1.5 with SHA-256, -384 or -512. |
| `X509-PATH-BEGIN` | `( certs count hostname hlen now -- ior )` | Start the backtracking search for a path from leaf descriptor zero to an anchor that may vouch for the host. `X509-PATH-PENDING` once started, or the leaf's failure. |
| `X509-PATH-STEP` | `( -- ior )` | Advance the search, checking at most one signature: `X509-PATH-PENDING`, 0 for a complete path, or the most recent specific failure. |
| `X509-VERIFY-CHAIN` | `( certs count hostname hlen now -- ior )` | The whole path search at once. |
| `X509-PATH-ABANDON` | `( -- )` | Give up a pending search, so that nothing resumes it; `TLS-BUILD-CLIENT-HELLO` does this as each handshake starts. |
| `X509-EDGE-CACHE-CLEAR` | `( -- )` | Forget the per-boot cache of verified intermediate edges. |
| `TLS-PARSE-CERTIFICATE` | `( msg mlen -- ior )` | Parse the bounded client-side TLS Certificate message and start its path search: `X509-PATH-PENDING`, or the failure. This receive/path profile retains at most eight 128..8192-byte certificates. |
| `TLS-CERTIFICATE-STEP` | `( -- ior )` | Advance that search one signature; on success keep the leaf's key for CertificateVerify. |
| `TLS-VERIFY-CERT-SIG` | `( ctx msg mlen -- flag )` | Verify RFC 8446 CertificateVerify with the authenticated leaf key: ECDSA P-256/SHA-256, P-384/SHA-384, or RSA-PSS with SHA-256, -384 or -512. |
| `TLS-CREDENTIAL-POOL-INIT` | `( count -- ior )` | Once on core 0, establish a caller-sized pool of exact 184-byte server-credential records. Capacity has no compile-time or connection-derived maximum. |
| `TLS-CREDENTIAL-PROVISION` | `( der-chain-a der-chain-u private-le -- slot+1 generation ior )` | Copy a leaf-first concatenation of self-delimiting DER certificates, structurally validate every Certificate envelope, deeply validate only the leaf, import one 32-byte little-endian P-256 scalar, prove its complete public point matches the leaf, and return a two-cell opaque handle. |
| `TLS-CREDENTIAL-PUBLIC` | `( slot+1 generation public-a scheme-a -- count ior )` | Resolve a live handle, optionally copy the 65-byte public point and `ecdsa_secp256r1_sha256` scheme cell, and return certificate count. Zero output addresses request only count/status. |
| `TLS-CREDENTIAL-CHAIN` | `( slot+1 generation out-a out-cap -- u ior )` | Copy the exact owned concatenated-DER chain. `0 0` is a length query; other failures leave output unchanged. |
| `TLS-CREDENTIAL-SIGN` | `( slot+1 generation hash-be der-a der-cap -- der-u ior )` | Sign one 32-byte SHA-256 digest through the lower-owned P-256 key. DER is staged and published atomically using its actual encoded length, up to 72 bytes. |
| `TLS-CREDENTIAL-SIGN-CANCEL` | `( slot+1 generation -- ior )` | Under lock 11 alone, request cancellation of that credential's exact active operation generation. Returns `BUSY` for same-core lock-10 activity and `NO-ACTIVE` when no sign is in progress. |
| `TLS-CREDENTIAL-DELETE` | `( slot+1 generation -- ior )` | On core 0, synchronously revoke a non-referenced credential, wipe its key/record and complete allocated DER-chain payload, free the payload, and stale the old handle. |
| `TLS-SERVER-CONTEXT-BEGIN` | `( ctx slot+1 credential-generation alpn-a alpn-u -- ctx-generation ior )` | Begin a server-role handshake with one pinned credential and an owned zero-or-one-name ALPN policy. Success returns the newly claimed nonzero context generation; every failure returns generation zero. Setup is atomic and the pin remains held until publish, abort, close, or another terminal path releases it. Callers must carry the returned generation rather than recover authority by rereading a reusable context slot. |
| `TLS-SERVER-ACCEPT-CLAIM` | `( listener-sd listener-h1 listener-generation -- ctx ctx-generation ior )` | Validate the exact secure-listener incarnation, copy its configured credential and ALPN policy into one newly pinned server context, and atomically transfer exactly one queued TCP child directly to that context. The child is never published as a plaintext socket. Empty backlog and lock/context contention return zero authority with `TLS-E-WOULD-BLOCK` or `TLS-E-BUSY`; every nonzero `ior` returns `(0,0,ior)`. An empty or contended claim does not advance a context generation. A stale listener triple cannot consume a replacement listener's queue. |
| `TLS-SERVER-ACCEPT-ATTACH` | `( ctx ctx-generation listener listener-generation listener-owner -- ior )` | Under TLS-to-NET lock order, validate the exact context incarnation, then consume at most one exact queued child into that prepared, pinned raw server context and publish reciprocal context/TCB generation authority atomically. A stale context generation is rejected before accept-queue mutation. An empty queue returns `TLS-E-WOULD-BLOCK` without mutation; other invalid context state is rejected before queue consumption, while a stale or malformed queued transport token follows the transport's bounded discard/reclaim rules. This is a lower attachment primitive, not a secure socket accept or lifecycle driver. |
| `TLS-SERVER-CLIENT-HELLO-STEP` | `( ctx ctx-generation -- progress alert ior )` | Make one bounded initial-handshake ingress step on the exact accepted child. It reassembles one ClientHello across arbitrary TCP segmentation and one or more nonempty TLSPlaintext handshake records; each ClientHello-fragment record may use legacy version `0x0301` or `0x0303`. A call completes at most one record and never consumes bytes from the following record. `NONE` plus `TLS-E-WOULD-BLOCK` means no complete record; `RECORD` plus zero `ior` means a nonfinal record committed and the cooperative upper owner should step again; `COMPLETE` plus zero `ior` means ClientHello admission committed. NET contention returns `NONE`/`TLS-E-BUSY`; peer framing/parser failure returns a fatal wire alert with zero `ior` and latches `CLOSING` while retaining the child and credential pin for alert/abort disposition. Dead exact transport is reclaimed; stale lower authority clears only the old binding and cannot touch a reused TCB incarnation. |
| `TLS-PARSE-CLIENT-HELLO` | `( ctx msg-a msg-u -- alert ior )` | Retain and transactionally admit one complete TLS 1.3 ClientHello on an unbound raw server context. Once TCB or socket authority is present, callers must use the attached ingress step. Peer protocol failures return a wire alert with zero `ior`; local failures use zero alert and a negative status. |
| `TLS-SERVER-PREPARE-HELLO-EXACT` | `( ctx ctx-generation -- alert ior )` | Generation-qualified server-hello preparation for a retained upper-layer operation. From an admitted ClientHello, apply pinned-chain signature policy, obtain checked ephemeral/random entropy, build exact ServerHello and EncryptedExtensions bytes, derive X25519/SHA-256 handshake secrets, install server-write/client-read record epochs at sequence zero, and publish the prepared server-hello phase last. A stale generation is rejected without touching a replacement context. Failures erase all phase output while retaining the admitted ClientHello and credential pin for alert/abort cleanup. |
| `TLS-SERVER-PREPARE-FLIGHT-EXACT` | `( ctx ctx-generation -- ior )` | Generation-qualified signed-flight preparation. From the prepared server-hello phase, stream the exact Certificate transcript, sign and construct CertificateVerify and Finished, commit the final transcript digest, derive master/application/exporter secrets without installing application record epochs, and initialize the post-ClientHello emitter union. Busy/cancelled signing preserves phase-one retry; admitted crypto failure is terminal. This word prepares immutable material but performs no transport callback, and stale authority cannot mutate a reused context. |
| `TLS-SERVER-FLIGHT-STEP-WITH` | `( ctx send-xt -- progress ior )` | Offer at most one retained server-flight record through `send-xt ( ctx record-a record-u -- actual )` without lock 10. The record is borrowed and read-only for the callback. Zero retains byte-identical retry state and returns `TLS-E-WOULD-BLOCK`; retries of that retained record must use the identical `send-xt`. The exact length commits the sequence/cursors and returns `TLS-SERVER-EMIT-RECORD` or `TLS-SERVER-EMIT-COMPLETE`; any short nonzero result, callback exception, or callback lock-10 leak is terminal. This socket-independent entry requires `TLS-CTX.TCB` to be zero. |
| `TLS-SERVER-FLIGHT-STEP` | `( ctx ctx-generation -- progress ior )` | Advance at most one retained server-flight record over the accepted-child pair sealed by flight preparation. The fixed adapter checks reciprocal authority inside its owner-qualified NET transaction and uses all-or-none TCP admission: NET contention returns `TLS-E-BUSY`, live zero-byte backpressure returns `TLS-E-WOULD-BLOCK`, and both retain the record and seal. A dead still-exact child is aborted before TLS binding and secrets are erased; stale lower authority is treated as already disposed, so only the old TLS binding is cleared and a reused TCB incarnation is untouched. Same-task NET ownership, caller-selected callbacks, and stale context incarnations cannot enter this attached path. |
| `TLS-SERVER-CLIENT-FLIGHT-BEGIN` | `( ctx early-wire-budget -- ior )` | From a completely emitted socket-independent server flight with both transport fields and the emitter seal zero, seal a nonnegative complete-wire-byte budget for discarding rejected 0-RTT records. Zero is valid. The budget is usable only when the owned ClientHello offered `early_data`; no hidden default is imposed. |
| `TLS-SERVER-CLIENT-FLIGHT-BEGIN-ATTACHED` | `( ctx ctx-generation early-wire-budget -- ior )` | Begin the same client-flight protocol state only when the caller carries the exact live server-context generation and the completed server flight retains a nonzero seal equal to the reciprocal accepted-child binding. Raw and stale authority are rejected before ingress state changes. |
| `TLS-SERVER-CLIENT-FLIGHT-FEED` | `( ctx bytes-a bytes-u -- consumed progress alert-desc ior )` | On the socket-independent zero-seal surface, copy at most through one complete client-flight record, retaining a partial header/body or Finished fragment per context; the caller retains and resubmits any unconsumed tail. Incomplete input returns the consumed count, `TLS-SERVER-INGRESS-NONE`, zero alert, and `TLS-E-WOULD-BLOCK`. Exact compatibility CCS is ignored. Failed C-HS trial decryption consumes the sealed 0-RTT budget without advancing sequence only until the first authenticated record. Successful exact client-Finished verification commits its transcript, installs C-AP read, and returns `TLS-SERVER-INGRESS-FINISHED`. Terminal progress returns an outbound alert description or the preserved peer alert description but does not claim wire transmission. |
| `TLS-SERVER-CLIENT-FLIGHT-STEP` | `( ctx ctx-generation -- progress alert-desc ior )` | Read and process at most one protected client-flight record over the completed flight's sealed accepted child. Each owner-qualified receive asks only for the missing header or exact declared record bound, so arbitrary TCP segmentation returns `NONE`/`TLS-E-WOULD-BLOCK`, a committed nonfinal record returns `RECORD`, and verified Finished returns `FINISHED` without consuming a following TCP record. NET contention is retryable. Known dead/stale transport is generation-exactly reclaimed; a receive throw wipes the complete retained lanes but preserves unresolved authority for `TLS-ABORT`. Protocol terminal results retain the S-AP write epoch for later protected disposition transmission. |
| `TLS-SERVER-INGRESS-DISPOSITION-STEP` | `( ctx ctx-generation -- progress ior )` | Consume the attached client flight's sticky terminal classification without accepting caller-provided alert bytes or a transport callback. `SEND-FATAL` emits protected level 2 plus the classified description; `SEND-CLOSE` emits protected warning `close_notify`; a non-close `PEER-ALERT` emits nothing. One 24-byte ciphertext remains connection-owned and byte-identical across send-window backpressure or NET contention, with S-AP sequence commit only after exact TCP admission. `TLS-SERVER-DISPOSITION-COMPLETE` means response admission or intentional no-response, not ACK or FIN. Pending disposition blocks `TLS-CLOSE-TRY`; after completion, close waits for any retained alert ACK before FIN. Dead/stale authority is generation-exactly reclaimed and cannot touch a replacement TCB incarnation. |
| `TLS-SERVER-SOCKET-PUBLISH` | `( ctx ctx-generation -- sd ior )` | Publish one fully authenticated attached server context as a reciprocal TLS descriptor. The transaction owns TLS, credential, then NET authority; revalidates the exact pinned context and sealed child; proves descriptor capacity before unpinning; and publishes handshake/context/socket state only after every fallible admission check. Wrong context/protocol state returns `(0,TLS-E-STATE)`, credential/NET contention or capacity returns `(0,TLS-E-BUSY)` without changing the ready context, stale child authority returns `(0,TLS-E-TRANSPORT)` while retaining sealed abort authority, and success returns `(sd,0)`. An exact attached child may already be in an owner-visible close/failure state; publication preserves that status for descriptor I/O and cleanup rather than orphaning it. Defensive post-unpin failure cleanup uses the held exact NET authority; an internal cleanup-invariant breach quarantines the private descriptor rather than making it allocator-visible. |
| `TLS-SERVER-CLOSE-EXACT-TRY` | `( ctx ctx-generation -- retired? ior )` | Attempt generation-qualified graceful close of a raw server context. Success or an already-stale incarnation returns true `retired?` and zero status; retryable lower contention returns false with its status. A stale saved generation never closes a live replacement in the same slot. |
| `TLS-ABORT-EXACT` | `( ctx ctx-generation -- retired? ior )` | Role-neutral, generation-qualified immediate secure teardown for cancellation and terminal cleanup. It reclaims exact transport authority, releases any credential pin, and wipes/releases only the matching context incarnation; an already-stale incarnation is idempotently reported retired. Busy cleanup returns false and remains retryable, without falling back to generationless authority. |

`TLSH-SERVER-FLIGHT-READY` (13) means that immutable plaintext flight material
and future secrets have published; it is not transport readiness or an
established connection. Initial ClientHello progress values are
`TLS-SERVER-CLIENT-HELLO-NONE` (0),
`TLS-SERVER-CLIENT-HELLO-RECORD` (1), and
`TLS-SERVER-CLIENT-HELLO-COMPLETE` (2).
Emitter progress values are none (0), one committed
record (1), and complete (2). Exact Finished admission installs only the S-AP
write epoch and publishes `TLSH-CLIENT-FINISHED-PENDING`, retaining the C-HS
read epoch and its sequence. Ingress progress is
`TLS-SERVER-INGRESS-NONE` (0), `TLS-SERVER-INGRESS-RECORD` (1),
`TLS-SERVER-INGRESS-FINISHED` (2), `TLS-SERVER-INGRESS-SEND-FATAL` (3),
`TLS-SERVER-INGRESS-SEND-CLOSE` (4), or
`TLS-SERVER-INGRESS-PEER-ALERT` (5). `SEND-FATAL` returns the fatal
description the future adapter must transmit; `SEND-CLOSE` returns
`close_notify`; `PEER-ALERT` preserves the peer description and requires no
response. Terminal and completed results are sticky and consume no further
input. Disposition progress is `TLS-SERVER-DISPOSITION-NONE` (0) or
`TLS-SERVER-DISPOSITION-COMPLETE` (1). Successful Finished leaves the context
authenticated in `TLSH-APPLICATION-READY`. A client or socket-independent
server uses `TLS-HANDSHAKE-PUBLISH`; a transport-bound
server must use exact-generation `TLS-SERVER-SOCKET-PUBLISH`, and the generic
entry refuses it without mutation. Budget overrun while the rejection window
remains open returns `TLS-E-EARLY-DATA-LIMIT` (-4220). Authenticated content
that cannot be the exact expected Finished—including a verify-data mismatch,
wrong handshake framing, or premature application data—returns
`TLS-E-PEER-FINISHED` (-4221). Protected peer alert/close returns
`TLS-E-PEER-ALERT` (-4201). Relevant alert descriptions are
`TLS-AD-BAD-RECORD-MAC` (20), `TLS-AD-RECORD-OVERFLOW` (22), and
`TLS-AD-DECRYPT-ERROR` (51). Owner/signer contention
returns `TLS-E-BUSY` (-4206), credential cancellation returns
`TLS-E-HANDSHAKE-CANCELLED` (-4217), and an admitted
signer/hash/key-schedule failure records terminal
`TLS-E-HANDSHAKE-CRYPTO` (-4216).

The public `EC-*` words above are the branch-bearing, public-data verification
path. They are not suitable for private scalars. Server signing uses a distinct
internal homogeneous-projective base-point operation with a fixed 256-round
architectural schedule and a fully scrubbed 960-byte owned workspace. Its
RFC 6979 ECDSA-P256-SHA256 composition uses a separate exact 856-byte lane,
four complete signing trials per ordinary fixed-work batch, unbounded
standards-correct batch continuation, and staged minimal DER publication by
actual caller capacity. These underscore-prefixed operations remain absent
from the public word table. The credential words above expose the lower-owned
key only through `(slot+1,generation)`; a raw private-key span is accepted only
at the core-0 import boundary and is never returned. The fixed schedule is an
architectural timing claim, not a physical DPA-resistance claim.

The provisioned server chain is a nonempty leaf-first concatenation of
self-delimiting DER Certificate values. There is no entry-count or private
8192-byte cap. Every entry must have an exact canonical outer Certificate
SEQUENCE with its three shallow children; only the leaf is parsed under the
native X.509 profile. Intermediates are otherwise opaque. The leaf must be a
non-CA uncompressed P-256 key, permit digital signatures and server
authentication when those extensions are present, and match the imported
scalar exactly. Provisioning proves identity consistency; it does not perform
client trust/path, hostname, validity, or chain-signature validation.

The handshake synthesizes each `CertificateEntry` as uint24 DER length, DER
bytes, and an initially empty uint16 extension vector. The admitted bound is
the exact wire sum `sum(DER length + 5) <= 0xFFFFFB`, derived from the TLS
uint24 handshake-body maximum after the empty request context and list length.
No TLS framing or connection-dependent extension bytes are stored in the
credential.

Credential status values are `0` success, then `-4320..-4334` for state,
range, allocation, capacity, stale handle, malformed DER chain, unsupported
leaf profile, invalid scalar, leaf/key mismatch, busy, alias, lower
crypto failure, cancelled, no active sign, and retired generation. Handle and
operation generations never publish zero; a slot or operation retires instead
of wrapping to a value that could revive stale authority. These are volatile
capability generations, not durable rollback counters.

### §16.8–§16.11 TLS 1.3

Authenticated bounded TLS 1.3 client profile plus a complete bounded
standard-profile listening server path. The server admits ClientHello,
transactionally constructs and emits its signed flight, bounds and discards
rejected 0-RTT TLSCiphertext, reassembles and authenticates client Finished
under C-HS, commits the transcript through that message, installs C-AP read,
and supports explicit establishment publication. It can atomically attach one
incarnation-safe accepted child to a prepared server TLS context, ingest the
initial ClientHello through owner-qualified TCP, and emit the complete
ACK-paced server flight through the same authority. It now reads the protected
client flight through that sealed child, authenticates Finished, preserves a
following TCP record, and publishes an exact reciprocal TLS descriptor. Sticky
terminal ingress can now admit one exact protected fatal/close response or
complete without a response for a non-close peer alert. `TLS-LISTEN` now
publishes copied listener policy and an exact credential pin atomically and
returns the opaque listener handle/generation used by the fused
`TLS-SERVER-ACCEPT-CLAIM` boundary;
the generic `LISTEN` entry remains fail closed for TLS descriptors, and
`SOCK-ACCEPT` remains fail closed for secure listeners. Akashic's persistent
listener owner drives the lower generation-qualified claim, ingress,
preparation, flight, disposition, publication, close, and abort entries through
XIO. Akashic owns scheduling, deadlines, cancellation, retained-result
adoption, and cooperative cleanup; KDOS continues to own credential authority,
wire protocol, authentication, socket publication, and exact teardown.
Successful descriptors enter the shared established KDOS-TLS NIO port and are
consumed unchanged by HCONN. Independent OpenSSL TLS 1.3 clients qualify the
actual TCP accept path, certificate and hostname verification, ALPN, HTTP I/O,
authenticated close, FIN, listener reuse, and recovery after cancellation,
timeout, malformed input, and cleanup contention.

A temporary caller-owned KDOS coordinator previously qualified this phase
sequence as a migration oracle. It and its public entries were removed after
the Akashic success and recovery journeys supplied equivalent composition
evidence; its recorded timings remain historical rather than current API
claims. Cipher-suite support is:

- **0x1301** — TLS_AES_128_GCM_SHA256 (standard RFC 8446 default)
- **0xFF01** — AES-256-GCM + SHA3-256 (explicit private profile)

Includes record-layer framing, bounded handshake reassembly, per-context
application receive retention, multi-message handshake processing, SNI
(Server Name Indication), Change Cipher Spec tolerance, and bounded
**server certificate verification** using
ECDSA-P256-SHA256 and RSA-2048/SHA-256 profiles. Public ClientHello messages
offer `ecdsa_secp256r1_sha256` and `rsa_pss_rsae_sha256` for
CertificateVerify, while `signature_algorithms_cert` separately permits
ECDSA-P256-SHA256 and RSA PKCS#1 v1.5 SHA-256 certificate signatures.
Record plaintext is bounded before scratch-buffer access. Application-data
and alert sends consume a write sequence number only after TCP accepts the
encrypted record.

The suite-dispatch and key-schedule words expose checked status from either
hash family rather than synthesizing success:

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `TLS-HASH` | `( ctx addr len out -- status )` | Dispatch from the context's sealed suite/hash pair and return either SHA3 or SHA-256 status unchanged. |
| `TLS-HMAC` | `( ctx key klen msg mlen out -- status )` | Dispatch to the context's negotiated HMAC and return its status. |
| `TLS-HKDF-EXTRACT` | `( ctx salt slen ikm ilen out -- status )` | Dispatch context-owned HKDF-Extract and return its status. |
| `TLS-HKDF-EXPAND` | `( ctx prk info ilen len out -- status )` | Dispatch context-owned HKDF-Expand and return its status. |
| `TLS-EXPAND-LABEL` | `( ctx secret label llen context clen olen out -- status )` | Build the TLS 1.3 HKDF label using the context's sealed hash profile. |
| `TLS-DERIVE-DERIVED` | `( ctx secret out -- status )` | Derive the TLS 1.3 `"derived"` secret and return status. |
| `TLS-DERIVE-SECRET` | `( ctx secret label llen out -- status )` | Hash the transcript under the context profile and derive a traffic secret. |
| `TLS-KS-HANDSHAKE` | `( ctx -- status )` | Derive both endpoint handshake traffic secrets and install local-write/peer-read record keys from the sealed client/server role. Stop at the first hash/HKDF failure and wipe admitted partial schedule state. |
| `TLS-KS-APPLICATION` | `( ctx -- status )` | Derive role-neutral application/exporter secrets. A client installs both record directions and enters `TLSH-APPLICATION-READY`; a server installs only its write direction and enters `TLSH-CLIENT-FINISHED-PENDING` while retaining its client-handshake read epoch. |
| `TLS-BUILD-FINISHED` | `( ctx rec -- reclen )` | Build one raw-context Finished record under exact TLS ownership. Socket-owned contexts and contexts retained by server flight/ingress return zero without destination, transcript, sequence, or owner-depth mutation; admitted owner-held handshake code uses the internal builder. |
| `TLS-HANDSHAKE-PUBLISH` | `( ctx -- ior )` | Publish `TLSS-ESTABLISHED` only from authenticated `TLSH-APPLICATION-READY` for client or unbound socket-independent composition. A server with live transport fields or retained transport-seal history is rejected without mutation and must use `TLS-SERVER-SOCKET-PUBLISH`, which couples establishment to exact descriptor publication. Superseded schedule secrets are wiped on success. |
| `TLS-EXPORT` | `( ctx label-a label-u context-a context-u out-a out-u -- ior )` | Derive 0..8160 authenticated exporter bytes into a non-aliasing caller span. Labels are printable 1..249-byte values; output is atomic and the exporter master is never exposed. |
| `TLS-ALPN-CONFIGURE` | `( ctx name-a name-u -- ior )` | Before handshake start, copy zero or one exact 1..255-byte ALPN ProtocolName into the connection context. Invalid input leaves the preceding configuration unchanged. |
| `TLS-ALPN-CONFIGURED` | `( ctx -- name-a name-u )` | Return the context-owned configured ProtocolName. |
| `TLS-ALPN-SELECTED` | `( ctx -- name-a name-u )` | Return the exact selection only for an established authenticated context; otherwise return `0 0`. |
| `TLS-ALPN-BUILD-OFFER` | `( ctx out-a out-u -- written ior )` | Atomically serialize the generic single-name ClientHello ALPN extension into bounded caller storage. |
| `TLS-ALPN-ACCEPT-SELECTION` | `( ctx ext-a ext-u -- ior )` | Validate and publish one exact EncryptedExtensions ALPN selection. |

Certificate and Finished verification map any nonzero hash status to their
existing failure result. Record/handshake builders map it to a zero-length or
failed result, so the higher-level `TLS-*` connection API remains fail-closed
without advancing connection state after a partially derived key schedule.
The private-suite empty hash is initialized through checked
`SHA3`; its retained failure is returned by `TLS-DERIVE-DERIVED` only in
SHA3 mode. The standard SHA-256 suite continues to use its independent fixed
empty-hash constant.

The public connection, record, application-data, alert, close/abort, crypto,
exporter, and ordinary credential entry points are serialized by
`TLS-OWNER-LOCK` (hardware lock 10). Recursion is tracked by
`(COREID,TASK-ID)` and a software depth, so a different task on the same
physical core cannot exploit the hardware lock's depthless same-core reacquire
behavior. Credential registry transitions briefly take hardware lock 11
beneath lock 10 and release it before calling lower crypto. Lock 11 is itself
bound to an exact nonrecursive `(COREID,TASK-ID)` software owner so depthless
same-core hardware reacquisition cannot steal or release it. The resulting
order is TLS 10, optionally credential 11 and release, KDOS HMAC/HKDF 9, then
checked BIOS crypto 8. `TLS-CREDENTIAL-SIGN-CANCEL` takes only lock 11, performs
no crypto, and therefore can publish an exact operation-generation request
while a signer retains lock 10. Contention is nonblocking: connection setup
records `TLS-CONNECT-E-BUSY`, exporters return `TLS-E-BUSY`, credential words
return their busy status, and transport operations make no scratch mutation.
Same-core cancellation while lock 10 is active returns credential busy;
different-core cancellation remains the concurrent path. A sequentially run
four-core emulator capstone has exercised a real full-batch signature and
peer-core cancellation with atomic output and complete owner/metadata cleanup.
TLS lock 10 may also nest the nonblocking network TX lock 12 for exact
transport admission. Lock 12 never acquires TLS, credential, or crypto locks;
it serializes shared Ethernet/IP/TCP staging and NIC descriptor ownership, not
independently parallel receive or TLS progress.
The server-flight callback is the inverse boundary: lock 10 is released before
the borrowed record is offered. A per-context nonrecursive driver claim keeps
the pending record and lifecycle exclusive while unlocked. Documented
same-context record, schedule, ALPN-publication, alert, post-handshake, receive,
and lifecycle mutators refuse from prepared emission through ingress completion
or terminal disposition until explicit publish, close, or abort. Callbacks that
return holding lock 10 are contained as terminal contract violations. Ingress
instead retains lock 10 while it copies caller bytes, authenticates at most one
record, and clears transient pointers before returning. The generic emitter and
client-flight feed still require an unbound context. A nonzero raw TCB pointer
never authorizes the generic callback; the separate attached emitter seals the
local pair, revalidates reciprocal generation authority inside the fixed NET
operation, and performs generation-safe terminal cleanup. Initial attached
ClientHello ingress uses the same TLS-to-NET order, retains partial record and
handshake bytes per context, and refuses the raw parser once transport
authority exists. The attached emitter is qualified through every ACK-paced
protected record and server Finished. Attached protected client-flight ingress
uses the same exact pair and record engine through client Finished. Attached
terminal disposition reuses that pair and the completed emitter's pending lane
through exact protected alert admission. Exact authenticated socket publication
now consumes that same generational authority and is no longer a transport
incompatibility. `TLS-LISTEN` now owns atomic listener-policy publication and
returns exact listener authority; `TLS-SERVER-ACCEPT-CLAIM` turns that
authority plus one queued child directly into a pinned server context. The
Akashic listener owner carries exact listener/context authority across
retryable empty waits and composes the complete lower handshake, disposition,
publication, close, and abort sequence through XIO. It adopts authenticated
publication into the shared NIO port; an independent peer qualifies that port
through HCONN application I/O and close. Broader protocol profiles and parallel
TLS execution remain separate maturity work.
The exporter uses 8,224 bytes of global staged-output
and intermediate scratch; its complete HkdfLabel scratch is 514 bytes. The TLS
context is 1,112 bytes: attached TCB generation at +968, context generation at
+976, reciprocal socket owner at +984, slot/close lifecycle at +992, and a TLS
1.2 handshake's client random, server random and master secret at +1000,
+1032 and +1064.
`TLS-CLOSE-FREE` distinguishes a released slot while retaining its generation;
the next successful claim increments that generation and creates one live
incarnation.
Each context also owns a 230,688-byte receive/server
workspace:
a 16,896-byte partial-record lane and an aligned retained-data lane capable of
holding the bounded 73,732-byte post-handshake message, plus a 131,146-byte
ClientHello lane, an 8,192-byte one-way phase union, a 512-byte immutable
server-message ledger, and 200 bytes of exact flight metadata. The union is the
complete duplicate-extension bitmap during ClientHello admission; after flight
preparation it contains the leading TCP-MSS-sized pending-record lane, 152
bytes of emitter metadata, and 64 bytes of ingress metadata without changing
workspace geometry. Client-flight partial records use the existing 16,896-byte
record lane, and up to 36 fragmented Finished bytes use the per-context retained
lane. Incomplete encrypted application records, authenticated plaintext left
after a caller-sized read, and fragmented post-handshake messages therefore
survive across calls without aliasing another context. Cryptographic work and the transient global
plaintext buffer remain serialized by lock 10.  The high-level application
receive and owner-held blocking-handshake paths copy authenticated plaintext
into connection-owned or caller storage and scrub their complete global
staging buffer before releasing ownership.  The raw `TLS-DECRYPT-RECORD` word
writes to its caller-selected output and does not scrub that output.  Together
with the 5,952-byte TCB and two 344-byte socket
descriptors, the logical network-table cost is 238,440 bytes per connection,
before backing-allocator rounding.  Capacity is derived from the exact four
normalized table allocations rather than this logical quotient.

The caller-sized credential pool requires XMEM, is allocated once as
`count * 184` logical bytes plus only allocator alignment, and is protected
below `XMEM-FLOOR`. Requiring XMEM reflects the canonical networking-module
load geometry; it is not a fixed credential-count limit. Each concatenated
DER chain is a separate exact reclaimable allocation.
`TLS-CREDENTIAL-DELETE` wipes and frees that chain. The public `XMEM-RESET` is
credential-aware: with XMEM it refuses while any credential remains active,
then preserves the floor-protected pool after all credentials are deleted; on
a machine without XMEM its underlying bulk-reset action remains a no-op.

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `TLS-CONNECT` | `( rip rport lport -- tls \| 0 )` | TLS handshake over TCP without ALPN: ClientHello → authenticated key schedule → Finished. |
| `TLS-CONNECT-NAMED` | `( rip rport lport name-a name-u -- tls \| 0 )` | As above, requiring one exact caller-provided ALPN ProtocolName. |
| `TLS-CONNECT-HYBRID-NAMED` | `( rip rport lport name-a name-u -- tls \| 0 )` | Explicit private-hybrid ClientHello with the same generic ALPN contract. |
| `TLS-SEND` | `( tls buf len -- actual )` | Encrypt and use exact TCP admission; zero/backpressure does not consume the write sequence. When the peer asked for a TLS 1.3 KeyUpdate, the call sends that KeyUpdate instead of the data and returns zero; the data goes on a later call under the next write keys. |
| `TLS-RECV` | `( tls buf maxlen -- len )` | Receive and decrypt application data. |
| `TLS-CLOSE-TRY` | `( tls -- ior )` | Under the TLS owner, admit one exact protected `close_notify`, retain it through TCP acknowledgement, and only then begin owner-qualified FIN close. Backpressure or unacknowledged retained bytes return retryable status without wiping the context. |
| `TLS-CLOSE` | `( tls -- ior )` | Checked alias of `TLS-CLOSE-TRY`; zero means the TLS context is disposed, while nonzero retains retry authority. Raw calls reject socket-owned contexts. |
| `TLS-CLOSE-FINAL` | `( tls -- ior )` | Terminal raw-context cleanup: spend the bounded graceful-progress budget, then fall back to exact abort. Zero means the context is disposed; nonzero retains the context token for retry, although abort may already have reclaimed its transport before credential unpin reported busy. |
| `TLS-SEND-ALERT-TRY` | `( ctx level desc -- ior )` | Checked exact-send alert attempt. It reports `TLS-E-BUSY` on owner contention, `TLS-E-WOULD-BLOCK` when transport accepts nothing, and `TLS-E-TRANSPORT` after terminal TCP failure. A local fatal alert revokes authorization even when unsent; an accepted `close_notify` closes the TLS epoch. |
| `TLS-SEND-ALERT` | `( ctx level desc -- )` | Compatibility wrapper for alerts such as warning-level `1 0` `close_notify`; it drops the checked attempt status. |
| `TLS-IO-STATUS` | `( ctx -- ior )` | Return sticky TLS I/O status. Already-authenticated retained plaintext is stream-ordered first; while `APP-LEN` is nonzero a later terminal TCP failure is deferred, and the first observation after drain revokes the epoch and reclaims its exact TCB. |
| `TLS-ABORT` | `( ctx -- status )` | Immediately abort an exact raw-context TCB-generation/owner binding, then wipe and release the context without `close_notify`, ARP, polling, or waiting. Status is local, cached-route RST sent, no live transport, or busy. Busy retains the claimed context for retry; when credential unpin contends after transport reclamation, the TCB binding is already clear but the pin metadata remains exact. Socket-owned contexts use `SOCK-ABORT`. |
| `TLS-RECV-DATA` | `( ctx addr maxlen -- actual \| -1 )` | High-level receive: handles decryption plus per-context partial-record, retained-plaintext, and post-handshake-fragment state. It reads on past the post-handshake records it accepts within one call: NewSessionTickets to a client, whole or in fragments, and in TLS 1.3 the peer's KeyUpdate, which moves the read keys to their next generation and, when the peer asks, has the next `TLS-SEND-DATA` send this side's own KeyUpdate first and return 0. Zero means no complete record waits or the peer sent close_notify; CertificateRequest and any other post-handshake message end the connection. An invalid or internal-alias destination returns zero without consuming connection state. |

The raw `TLS-READ-RECORD`, `TLS-PROCESS-HS-MSG[S]`, `TLS-RBUF-FILL`, and
`TLS-RBUF-CONSUME` words are internal building blocks used beneath the
owner-guarded connection and application paths. Direct calls are reserved for
sequential qualification fixtures; they are not independently concurrent
public transport operations.  The raw readers serve only a TCB no one owns,
since TCP refuses raw calls on an attached TCB.  `TLS-OWNER-READ-RECORD` and
`TLS-OWNER-RBUF-FILL` read the handshake's records into the same global buffer
through the exact-owner receive, polling between receives, and
`TLS-OWNER-READ-RECORD-NB` and `TLS-OWNER-RBUF-FILL-NB` make one receive per
call for a caller that opens TLS a phase per poll.  A receive the context's
ownership refuses marks `TLS-RBUF-ERROR`; a busy network, or a stream with
nothing left to read, answers not yet and leaves the connection's state to
the caller.  Application receive uses its
context-owned RX workspace for all state retained across public calls.
`TLS-PROCESS-HS-MSG` answers `X509-PATH-PENDING` (1) for a Certificate message
while its path search runs, one signature per call; the caller calls it again
with the same message, leaving it in place, until it answers 0 or fails.
`TLS-PROCESS-HS-MSGS` makes those calls itself. A new handshake's ClientHello
abandons a search an earlier handshake left pending, so its own Certificate
message always starts a new one.

**Variables:** `TLS-SNI-HOST` (256-byte storage for a DNS name of at most 253 bytes),
`TLS-SNI-LEN` (current SNI length).

---

## §17 Socket API

BSD-style socket interface over TCP and TLS (§17 in `networking.f`). Each
344-byte descriptor stores its handle generation at +32: a TCB generation for
plain sockets or a TLS-context generation for TLS sockets. Plain operations
resolve reciprocal `(TCB, generation, descriptor-owner)` authority. TLS
operations first resolve reciprocal `(context, generation, descriptor-owner)`
authority and then the context's reciprocal TCB binding. Raw TLS-context entry
points reject a socket-owned context. Secure-listener lifecycle is composed by
the Akashic owner above this API: KDOS exposes the atomic listener and fused
claim plus the generation-qualified TLS server phases, while Akashic supplies
operation scheduling and lifecycle policy.

| Word | Stack Effect | Description |
|------|-------------|-------------|
| `SOCKET` | `( type -- sd \| -1 )` | Create a socket descriptor.  *type*: 0 = TCP, 1 = TLS. |
| `BIND` | `( sd port -- ior )` | Set the local port; returns 0. |
| `LISTEN` | `( sd -- ior )` | Open a passive listener only for a TCP-marked descriptor. A TLS-marked descriptor fails closed with `-1`; use `TLS-LISTEN` so no plaintext or unconfigured listener state is published. |
| `TLS-LISTEN` | `( sd cred-h1 cred-gen alpn-a alpn-u early-wire-budget timeout-ms -- listener-h1 listener-generation ior )` | Atomically pin the exact server credential, copy the protocol-bounded ALPN and bounded-ingress/deadline values, create and attach the TCP listener, and publish the secure listener last. The caller retains its input descriptor; success returns the opaque TCB handle and generation needed with that descriptor by `TLS-SERVER-ACCEPT-CLAIM`, while failure returns `(0,0,ior)`. Ordinary failure rolls the TCB and credential reference back; secure-listener close reclaims queued/half-open children and releases the exact policy pin. |
| `TLS-SERVER-ACCEPT-CLAIM` | `( listener-sd listener-h1 listener-generation -- ctx ctx-generation ior )` | Nonblocking lower secure-accept boundary: claim one queued child directly into a prepared, credential-pinned server context using the listener's copied credential/ALPN policy. No plaintext accepted descriptor is exposed. Empty backlog and contention are retryable; every failure returns zero context authority. |
| `SOCK-ACCEPT` | `( sd -- sd' \| -1 )` | Reserve a descriptor, validate the exact listener and queued child tokens, and transfer the child owner before publishing an ordinary TCP socket. Refuse a TLS-marked listener before consuming its accept queue. |
| `CONNECT` | `( sd ip port -- ior )` | Open TCP and, for a TLS socket, complete the TLS handshake. |
| `SEND` | `( sd buf len -- n )` | Send data, return bytes sent. |
| `RECV` | `( sd buf maxlen -- n )` | Receive data, return bytes read. |
| `SOCKET-READY?` | `( sd -- flag )` | Level-ready for retained data or a terminal disposition. For TLS, authenticated `APP-LEN` remains ready and drains before a later transport failure is published. |
| `SOCK-TLS-IO-STATUS` | `( sd -- ior )` | Resolve exact reciprocal TLS descriptor authority and return sticky status. A fresh terminal transport result remains deferred while authenticated plaintext is retained. |
| `SOCK-TLS-CLOSE-EXACT-TRY` | `( sd -- ior )` | Nonblocking graceful close for a caller that already knows `sd` is a TLS descriptor. It acquires TLS and NET only with try operations, validates the reciprocal socket/context generation, and retains the one NET transaction through context teardown and exact descriptor release. TLS/NET/credential contention returns `TLS-E-BUSY` without discarding unresolved authority; zero proves the descriptor was released. It performs no generic descriptor-kind snapshot. |
| `SOCK-TLS-ABORT-EXACT-TRY` | `( sd -- status ior )` | Nonblocking immediate counterpart for a caller-known TLS descriptor. It validates and retires the reciprocal context and descriptor in one TLS-to-NET transaction; `status` is `TLS-ABORT-S-*`. Contention returns `TLS-ABORT-S-BUSY TLS-E-BUSY` and retains retry authority. It performs no generic kind snapshot or blocking NET acquisition. |
| `CLOSE-TRY` | `( sd -- ior )` | Close through the descriptor's exact authority; preserve the descriptor and handle on stale authority, backpressure, or contention. For a secure listener, drain the exact passive TCB lineage, release the credential pin, and wipe/release the descriptor. |
| `CLOSE` | `( sd -- ior )` | Checked alias of `CLOSE-TRY`; zero means the descriptor has been released, while nonzero preserves retry authority. |
| `SOCK-ABORT` | `( sd -- status ior )` | Immediately reclaim the descriptor's exact plain-TCB, reciprocal TLS-context, or secure-listener authority. A secure-listener abort drains its passive lineage, releases the credential pin, and wipes/releases the descriptor. `status` reports the transport disposition; nonzero `ior` leaves stale, busy, or wrong-state authority visible instead of releasing an unrelated descriptor. |
