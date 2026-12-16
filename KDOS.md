<!-- SPDX-FileCopyrightText: 2025-2026 Daniel Goldman -->
<!-- SPDX-License-Identifier: CC-BY-4.0 -->
# Kernel Dashboard OS (KDOS)

### A Megapad-Centric General-Purpose Computer

**Current structure:** the KDOS core resides in Bank 0; networking and tools
load into the XMEM userland dictionary.

The standard disk boot loads `kdos.f` first.  KDOS initializes MP64FS and its
heap, then `autoexec.f` enters userland, loads `networking.f` through KDOS
`REQUIRE`, configures the network, and loads `tools.f`.  The KDOS loader reads
large and fragmented extents in bounded batches without reusing the BIOS's
active KDOS boot buffer.  Transfer allocations are reclaimed after normal or
thrown evaluation.  Its dynamic module registry retains complete,
case-sensitive IDs in the Bank 0 heap, independent of filename limits and
XMEM resets; chained entries are limited by available memory rather than a
fixed module count. `REQUIRE` pre-registers an ID to break dependency cycles.
`LOAD` and `REQUIRE` find and read a file through the current module source:
KDOS's own MP64FS at boot, or the source a filesystem layer selects with
`MODULE-SOURCE!` (`docs/module-source-contract.md`).  The registry also keeps
the identity of each file whose module is loaded, so a later `REQUIRE` of
that file does not read it.
Successful nested ID chains remain provisional by merging into their parent.
If evaluation exits through a catchable guest `THROW`, evaluator and directory
state are restored, every ID owned by that frame (including merged nested IDs)
is removed, and definitions since its saved `LATEST` are rolled back in the
kernel and userland dictionaries alike: each dictionary's `HERE` returns to
the frame's, and the dictionary the load began in is active again, whether
the file entered or left userland. Task-resetting `ABORT`/`ABORT"` and
backend faults outside guest `THROW` bypass that transaction guard. Non-dictionary output,
allocator/registry effects, and media effects remain non-atomic. Entry OOM
throws before any source line executes, and duplicate registration allocates
nothing. This keeps Ethernet through TLS,
sockets, and the UDP-backed data-port transport out of the Bank 0 core.

---

## Quick Start

### Running KDOS in the Emulator

```bash
# Boot from disk (recommended — BIOS auto-loads KDOS)
python diskutil.py sample
python cli.py --bios bios.asm --storage sample.img

# Development mode (UART injection: KDOS core only, no filesystem/networking module)
python cli.py --bios bios.asm --forth kdos.f

# Full test suite (1,687 tests)
make test                    # runs in background
make test-status             # check progress

# Run a specific test class
make test-one K=TestKDOS

# Build BIOS binary only
python asm.py bios.asm
```

### Try It Out
```forth
HELP                          \ Full command reference
DASHBOARD                     \ System overview
0 1 128 BUFFER mybuf          \ Create 128-byte buffer
42 mybuf B.FILL               \ Fill with byte value 42
mybuf B.SUM .                 \ Sum via tile engine → prints 5376
mybuf B.MIN .                 \ Min byte → prints 42
0 1 64 BUFFER a               \ Create three 64-byte buffers
0 1 64 BUFFER b
0 1 64 BUFFER c
10 a B.FILL                   \ Fill a with 10
20 b B.FILL                   \ Fill b with 20
a b c B.ADD                   \ Element-wise add a+b → c
c B.DATA C@ .                 \ First byte of c → prints 30

\ Pipelines
pipe-fill-sum P.RUN           \ Run built-in pipeline: fill+sum
pipe-add-stats P.RUN          \ Run built-in pipeline: add+stats
3 PIPELINE my-pipe            \ Create a 3-step pipeline
: step1 42 mybuf B.FILL ;
' step1 my-pipe P.ADD         \ Append step
my-pipe P.RUN                 \ Execute all steps
my-pipe P.BENCH               \ Time each step

\ Storage & persistence (requires --storage)
DISK-INFO                     \ Show disk status
mybuf 0 B.SAVE                \ Save buffer to sector 0
mybuf B.ZERO                  \ Clear buffer in RAM
mybuf 0 B.LOAD                \ Load buffer back from disk

\ File abstraction
0 16 FILE myfile              \ File at sector 0, up to 16 sectors
mybuf B.DATA 128 myfile FWRITE  \ Write 128 bytes to file
myfile FREWIND                \ Reset cursor to 0
HERE 128 myfile FREAD .       \ Read back, print bytes read
FILES                         \ List registered files

\ Task registry and synchronous execution
: my-work 99 . ;              \ Define task body
' my-work 10 TASK my-task     \ Store task descriptor (priority is metadata)
TASKS                         \ List all tasks
SCHEDULE                      \ Run READY entries serially in table order
my-task T.INFO                \ Show task status (DONE)
' my-work BG                  \ Spawn and execute before returning

\ Interactive TUI
SCREENS                       \ Enter full-screen TUI
                              \ Press 1-6 to switch screens
                              \ Press q to quit, r to refresh

\ Data ports (NIC-based ingestion)
\ Python side: inject frames via data_sources.py
\   from data_sources import CounterSource, inject
\   inject(system, CounterSource(src_id=1, length=64), count=5)
\ Forth side: bind source to buffer, poll for data
0 1 64 BUFFER sensor           \ Create receive buffer
sensor 1 PORT!                 \ Bind source 1 to buffer
POLL .                         \ Receive & route one frame
sensor B.SUM .                 \ Process received data
PORTS                          \ List all port bindings
```

---

## Implementation Status

### ✅ Completed (v0.9c)

**BIOS v1.0** (540 words):
- Complete Forth system with colon compiler, conditionals, loops
- **v0.5 additions**: EXIT, >R/R>/R@, J, UNLOOP, +LOOP, AGAIN, S",
  CREATE, IMMEDIATE, STATE, [, ], LITERAL, 0>, <>, 0<>, ?DUP,
  MIN, MAX, CELLS, CELL+, +!, 2*, CMOVE, -ROT, BL, TRUE, FALSE, WORD
- All 22 tile engine words + ACC@/ACC1@/ACC2@/ACC3@, TPOPCNT/TL1/TEMIN/TEMAX/TABS
- Comment words: `\` (line comment), `(` (paren comment)
- Network device support: NET-STATUS, NET-RECV, NET-SEND, NET-MAC@
- Storage device support: DISK@, DISK-SECTORS, DISK-MEDIA-GEN, DISK-CAPS,
  MP64FS-VALID?, the snapshotting DISK-READ-CHECKED, DISK-WRITE-CHECKED,
  and DISK-FLUSH-CHECKED words, their generation-bound `-GEN-CHECKED`
  variants, plus the diagnostic raw words DISK-SEC!, DISK-DMA!, DISK-N!,
  DISK-READ, DISK-WRITE, and DISK-FLUSH
- Timer & interrupt support: TIMER!, TIMER-CTRL!, TIMER-ACK, EI!, DI!, ISR!
- **Dictionary acceleration**: 1,024-entry replacement-cache ISA, caller-backed
  BIOS index control, demand-fill/update-existing publication, and validated
  atomic rollback through `DICT-ROLLBACK`
- **Non-blocking input**: KEY? (non-blocking key check for interactive TUI)
- **AES-256/128 engine, GCM and CBC**: AES-KEY!, AES-IV!, AES-AAD-LEN!, AES-DATA-LEN!, AES-CMD!, AES-STATUS@, AES-KEY-MODE!, AES-DIN!, AES-DOUT@, AES-TAG@, AES-TAG!, AES-MODE!, AES-CBC-IV!
- **Checked SHA-3 / SHAKE / raw Keccak**: SHA3-BEGIN, SHA3-UPDATE,
  SHA3-FINAL, SHAKE-FINAL, SHAKE-READ, SHA3-CLEAR, KECCAK-F1600, plus the
  diagnostic SHA3-STATUS@ and SHA3-MODE@ reads. The removed transaction and
  prototype WOTS BIOS words have no aliases; the replacement is the qualified
  checked production word
  `WOTS-CHAIN ( context-64 start steps dst-16 -- status )`.
- **TRNG**: RANDOM, RANDOM8, SEED-RNG
- **Field ALU**: FADD, FSUB, FMUL, FSQR, FINV, FPOW, FMUL-RAW, GF-A!, GF-R@, GF-PRIME, LOAD-PRIME, FMUL-ADD-RAW
- **NTT engine**: NTT-LOAD, NTT-STORE, NTT-FWD, NTT-INV, NTT-PMUL, NTT-PADD, NTT-SETQ, NTT-STATUS@, NTT-WAIT
- **KEM engine**: KEM-SEL!, KEM-LOAD, KEM-STORE, KEM-KEYGEN, KEM-ENCAPS, KEM-DECAPS, KEM-STATUS@
- **CRC**: exact-length byte/quad feeds, reflected and non-reflected 32/64-bit tuples, and raw finalization

The seven KEM names above are the exact raw BIOS surface. They select and
stream five retained buffers at executable MMIO base
`0xFFFF_FF00_0000_0900`; the Python device uses STATUS `+00`, CMD `+01`,
BUF_SEL `+08`, DIN `+10`, DOUT `+18`, and uint16-LE BUF_SIZE `+20..+21` in a
40-byte window. Keygen/encaps/decaps complete synchronously and retain DONE=2.
This shared state has no requester ownership or automatic wipe.

KDOS declares `KEM-SEED-SIZE=64`, matching the complete 64-byte `d || z`
input loaded by `KYBER-KEYGEN`; `KYBER-ENCAPS` uses the first 32 bytes as
coins. This is the locked Akashic-facing contract. Deterministic
generated/well-formed-key vectors match local OpenSSL 3.5.2 ML-KEM-512, but
the implementation is not FIPS-certified, constant time, a hostile-key
validator, or a protected host-secret boundary. Current RTL uses an
incompatible 64-bit-slot map, observable BUSY lifecycle, and deterministic XOR
crypto stub, so it is not evidence for executable KEM behavior. See the
[BIOS KEM contract](docs/bios-forth.md#kem-engine--ml-kem-512-7-words).

KDOS's high-level `PQ-EXCHANGE-INIT`/`PQ-EXCHANGE-RESP` path is an ordinary
source composition of X25519, ML-KEM-512, and SHA3-HMAC HKDF with info
`pq-hybrid`. It has global unwiped PQ scratch and no outer owner or rollback;
extract and expand are separate lock-9 transactions. The final status reports
HKDF only, after earlier X25519/KEM effects may already be visible. Hosted
qualification therefore proves the source's values and mutation order, not a
standardized hybrid KEM, concurrency-safe session abstraction, protected
secret boundary, or security proof.

**KDOS core (`kdos.f`):**
- **Utility words**: CELLS, CELL+, MIN, MAX, ABS, +!, CMOVE, and more
- **Buffer subsystem**: Typed buffers with 32-byte descriptors and an
  allocation-backed linked registry (no fixed slot limit)
- **Tile-aware operations**: B.SUM, B.MIN, B.MAX, B.ADD, and B.SUB use MEX;
  B.SCALE is a scalar byte loop
- **Kernel registry**: Metadata for compute kernels (up to 32 registered)
- **7 sample kernels**: kzero, kfill, kadd, ksum, kstats, kscale, kthresh
- **11 advanced kernels**: kclamp, kavg, khistogram, kdelta, knorm, kpeak, krms-buf, kcorrelate, kconvolve3, kinvert, kcount
- **Pipeline engine**: Ordered kernel pipelines with per-step timing (up to 8 registered)
- **3 demo pipelines**: fill-sum, add-stats, threshold (with demo buffers)
- **Storage & persistence**: Buffer save/load to disk, file abstraction layer
- **File abstraction**: Sector-backed files with cursor I/O (up to 8 registered)
- **Scheduler & tasks**: Fixed eight-entry registry with synchronous
  table-ordered execution; no resumable cooperative task contexts
- **Task lifecycle**: TASK, SPAWN, KILL, RESTART, BG, YIELD, SCHEDULE
- **Timer controls**: PREEMPT-ON/PREEMPT-OFF configure a software gate and
  timer registers, but the current source does not connect timer status to a
  suspending task switch
- **Multicore dispatch surface**: Source validation, status, lock wrappers,
  and pipeline fallback are qualified on one full core; no secondary worker,
  concurrency, or parallel speedup is implemented by the hosted profile
- **Per-core state tables**: Run queues, affinity, manual preemption flags,
  software message inboxes, and named locks are executable on one core, with
  the source limitations below rather than a simulated multicore scheduler
- **Interactive screens**: Full-screen ANSI TUI with 9 screens and keyboard navigation
- **ANSI terminal**: ESC, CSI, AT-XY, PAGE, SGR colors, BOLD, DIM, REVERSE
- **Screen system**: SCREENS entry point, RENDER-SCREEN, HANDLE-KEY event loop
- **Data ports**: Transport-neutral frame structures and source-to-buffer binding
- **Port binding**: PORT!, UNPORT, PORT@, 256-slot source→buffer mapping
- **Frame protocol**: 6-byte header (src_id, dtype, seq, len) + payload
- **Python data sources**: data_sources.py — SineSource, CounterSource, RandomSource, ReplaySource, CSVSource
- **Real-world data sources**: TemperatureSource, StockSource, SeismicSource, ImageSource, AudioSource, TextSource, EmbeddingSource, MultiChannelSource
- **Dashboard UI**: HELP, DASHBOARD, STATUS, TASKS, PIPES, FILES, PORTS, DISK-INFO
- **Benchmarking**: BENCH ( xt -- cycles ), P.BENCH for per-step timing
- **String utilities**: .ZSTR, SAMESTR?, NAMEBUF, PARSE-NAME (from input stream via WORD)
- **Comparison operators**: >=, <= (defined atop BIOS < and >)
- **MP64FS file system**: Named on-disk files with bitmap allocation and directory
- **FS operations**: FORMAT, FS-LOAD, FS-SYNC, DIR, CATALOG, MKFILE,
  RMFILE, OPEN, FCLOSE, FFLUSH, PWD, direct-component CD, MKDIR, RMDIR
- **FD pool**: 16-slot fixed pool (1,152 bytes) — OPEN and OPEN-BY-SLOT allocate from pool, FCLOSE reclaims
- **DEFER/IS**: Deferred word mechanism — OPEN is a DEFER word for VFS interception
- **Bitmap allocator**: BIT-FREE?, BIT-SET, BIT-CLR, FIND-FREE (contiguous sector search)
- **Refactored file I/O**: FWRITE/FREAD with cursor advancement and used_bytes tracking
- **Module sources**: `LOAD` and `REQUIRE` resolve and read through a five-cell
  source record (`MODULE-SOURCE!`, built-in `FS-MODULE-SOURCE`), so another
  filesystem can serve modules; contract in `docs/module-source-contract.md`
- **Module registry**: core-0-only `PROVIDED`, `PROVIDED-SPAN`, `MODULE?`, `REQUIRE`, and
  `MODULES` over exact 1–246-byte IDs, with dynamic Bank 0 chains,
  allocation-neutral duplicates, cycle-breaking pre-registration, and
  frame-scoped rollback
- **Python diskutil.py**: MP64FS image formatter, file injector/reader/lister/deleter
- **Documentation browser**: TOPICS, LESSONS, DOC, TUTORIAL, and DESCRIBE
  (global exact documentation-filename lookup, not dictionary/content search)
- **Doc file display**: .DOC-CHUNK with 20-line pagination and "--- more ---" prompt
- **OPEN-BY-SLOT**: Open file by directory slot index for DESCRIBE lookup
- **SCR-DOCS**: Screen 7 — documentation browser listing topics and tutorials
- **Doc builder**: diskutil.py build_docs(), build_tutorials(), build_image()
- **Pre-built content**: 10 documentation topics + 5 interactive tutorials

**Networking module (`networking.f`):**

- **Network stack**: Ethernet, ARP, IPv4, ICMP, UDP, DHCP, DNS, TCP, and TLS
- **Socket API**: Unified TCP/TLS socket descriptors and readiness polling
- **Data-port transport**: `PORT-SEND`, `RECV-FRAME`, `ROUTE-FRAME`, `POLL`, and `INGEST` over UDP
- **Boot placement**: Loaded by standard autoexec after `ENTER-USERLAND`

**Layer 1: Core Infrastructure** (✅ Items 1-8, committed):
- **§1.1 Memory Allocator**: region-aware `ALLOCATE` / `FREE` / `RESIZE`,
  explicit Bank 0 `DMA-*` operations, and a 32 KiB late system-dictionary
  reserve before the Bank 0 first-fit heap
- **§1.2 CATCH/THROW**: ANS-style exception handling with nested catch frames (8 tests)
- **§1.3 CRC Integration**: ISA-backed exact-length CRC buffer helpers
- **§1.4 Hardware Diagnostics**: DIAG, .CRC-DIAG, .BIST-STATUS,
  .TILE-DIAG, .ICACHE, and .PERF
- **§1.5 AES-256-GCM**: AES-ENCRYPT / AES-DECRYPT via MMIO AES engine (9 tests)
- **§1.6 SHA-3 / Keccak-256**: Checked HASH / HMAC / SHAKE via the shared
  MMIO Keccak engine; focused coverage and the complete checkpoint-2 KDOS/TLS
  source-load gate are green
- **§1.7 KDOS Crypto**: ENCRYPT / DECRYPT / VERIFY — unified crypto API (10 tests)
- **§7.6.1 Filesystem Encryption**: FENCRYPT / FDECRYPT / FS-KEY! / ENCRYPTED? — one primary-extent whole-file GCM transaction with a slot-derived IV
- **§7.6.2 Subdirectory Navigation**: PWD / CD / MKDIR / RMDIR — parent-byte cache navigation and metadata-only directory mutation

**Checkpoint-4 full Python regression**: 3,425 passed, with three conditional
live-network skips. The ordered crypto/GPT gates and the complete serial RTL
suite also passed.

**Crypto checkpoint boundary:** Checkpoint 3 is complete. The production
byte-only WOTS controller and checked BIOS word use a 64-bit read-only Bank 0
DMA requester appended after disk and the one shared Keccak service. The
checked-in configuration reports `CRYPTO_CAPS = 0xF`. Checkpoint 4 has now
removed KDOS's private GPT IEEE loop: headers use a checked resident-buffer
mode-4 transaction, while entry arrays carry raw state through short
per-sector transactions that release ownership before the next disk read.
The live `.CRC-DIAG` covers all six canonical `"123456789"` results plus the
mode-5 raw vector. Fresh native and BIOS artifacts reproduced exactly, and
the approved full sequential regression is green. MegaPad checkpoint 4 is
complete; Akashic refactoring is a separate task in a user-selected worktree.

### � Roadmap to v1.0

**Phase 1: Kernel Pipeline Engine** (✅ complete — v0.3)
- PIPELINE descriptor: ordered sequence of execution tokens
- Pipeline registry: up to 8 named pipelines
- P.RUN (execute), P.BENCH (per-step timing), P.INFO, P.CLEAR
- 3 demo pipelines: fill-sum, add-stats, threshold
- Demo buffers: demo-a, demo-b, demo-c

**Phase 2: Storage & Persistence** (✅ complete — v0.4)
- 17 BIOS disk words: DISK@, DISK-SECTORS, DISK-MEDIA-GEN, DISK-CAPS,
  MP64FS-VALID?, the production snapshotting and generation-bound checked
  operations, and six diagnostic raw setup/command words
- Buffer persistence: B.SAVE / B.LOAD (DMA to/from disk sectors)
- B.SECTORS, DISK?, DISK-INFO — disk queries
- FILE abstraction: sector-backed files with cursor, up to 8 registered
- FWRITE / FREAD / FSEEK / FREWIND / FSIZE — cursor-based I/O
- F.INFO, FILES — file introspection

**Phase 3: Task Registry & Timer Controls** (source present; scheduler incomplete)
- 6 BIOS timer/interrupt words: TIMER!, TIMER-CTRL!, TIMER-ACK, EI!, DI!, ISR!
- IVT slot 7 (IVEC_TIMER) wired with IRQ delivery in emulator/system.py
- Task descriptor: 6-cell (48 bytes) — status, priority, xt, dsp, rsp, name
- Task registry: up to 8 table entries; `SCHEDULE` executes READY XTs inline
- TASK, SPAWN, KILL, RESTART, BG — task lifecycle management
- `YIELD` marks DONE but continues the same XT; `FIND-READY` scans lowest slot
- PREEMPT-ON / PREEMPT-OFF do not by themselves implement timer preemption
- Introspection: T.INFO, TASKS, TASK-COUNT-READY

**Phase 4: Interactive Screens** (✅ complete — v0.6)
- 1 BIOS word added: KEY? (non-blocking key check)
- ANSI terminal primitives: ESC, CSI, AT-XY, PAGE, SGR, colors, BOLD, DIM, REVERSE
- .N (number output without trailing space) for formatted screen output
- 6 screens: Home, Buffers, Kernels, Pipelines, Tasks, Help
- Screen framework: SCREEN-HEADER, SCREEN-FOOTER, RENDER-SCREEN, HANDLE-KEY
- SCREENS entry point with event loop (1-6 switch, q quit, r refresh)
- Each screen uses color, bold/dim for visual hierarchy

**Phase 5: Data Ports** (✅ complete — v0.7)
- NIC-based external data ingestion via frame protocol
- 6-byte header: src_id, dtype, seq (LE16), payload_len (LE16)
- Port table: 256 source-to-buffer bindings with PORT!/UNPORT/PORT@
- Frame routing: POLL, INGEST, ROUTE-FRAME — receive NIC frames and copy payload into bound buffers
- NET-RX? convenience, RECV-FRAME, frame header accessors
- Introspection: PORTS, .FRAME, PORT-STATS
- Python data_sources.py: SineSource, CounterSource, RandomSource, ReplaySource, CSVSource
- Injection: inject() for emulator, send_udp() for real hardware bridge
- End-to-end: external data → NIC frame → buffer → tile-engine kernel processing
- +! and CMOVE utility words added to §1

**Phase 6: Advanced Kernels & Real-World Data** (✅ complete — v0.8)
- 11 advanced kernels: kclamp, kavg (moving average), khistogram (256-bin), kdelta (delta encode), knorm (normalize 0-255), kpeak (local maxima), krms-buf (RMS), kcorrelate (tile-engine dot product), kconvolve3 (3-tap FIR), kinvert (bitwise), kcount (match count)
- Histogram analysis: HIST@ (query bin), .HIST (display non-zero bins)
- Real-world Python data sources: TemperatureSource (weather API / synthetic diurnal), StockSource (Brownian motion), SeismicSource (noise + event spikes), ImageSource (gradient/checkerboard/circle/noise patterns), AudioSource (tone/chord/chirp/square), TextSource (lorem/pangram/digits/DNA, file/URL), EmbeddingSource (OpenAI API / synthetic hash embeddings)
- MultiChannelSource: round-robin multiplexing of multiple sources onto single NIC
- End-to-end real-world pipelines tested: temperature→normalize, stock→delta, seismic→peak-detect, image→threshold, audio→smoothing, text→histogram, embedding→correlate, multi-channel→ingest, signal processing chain (normalize→smooth→threshold→count)

**Phase 7: User Experience** — sub-stages:

**v0.9a — BIOS v0.5: Core Forth Completeness** (✅ complete)

The BIOS v0.4 is missing critical standard Forth words (`EXIT`, `>R`/`R>`/
`R@`, `J`, `UNLOOP`, `S"`, `CREATE`, `[`/`]`, `LITERAL`, `IMMEDIATE`,
`STATE`), and KDOS §1 needlessly shadows 8 native BIOS words with slower
high-level Forth versions. This stage upgrades the BIOS foundation before
building higher-level features.

*New BIOS words (~29 additions, 125→~154 words):*

| Category | Words |
|---|---|
| **Return stack** | `>R` `R>` `R@` (IMMEDIATE — compile inline) |
| **Loop** | `J` (outer index), `UNLOOP` (IMMEDIATE), `+LOOP` (IMMEDIATE) |
| **Control** | `EXIT` (IMMEDIATE — compile `ret.l`), `AGAIN` (IMMEDIATE) |
| **Metaprogramming** | `STATE` `[` `]` `LITERAL` `IMMEDIATE` `CREATE` `S"` |
| **Comparison** | `0>` `<>` `0<>` `?DUP` |
| **Arithmetic** | `MIN` `MAX` `CELLS` `CELL+` `+!` `2*` |
| **Memory** | `CMOVE` `-ROT` |
| **Constants** | `BL` `TRUE` `FALSE` |

*KDOS §1 cleanup:*
- Remove 8 shadow words (ABS, NEGATE, /, MOD, SPACES, 2DROP, NIP, TUCK)
- Remove words now in BIOS (CELLS, CELL+, MIN, MAX, +!, CMOVE, ?DUP, <>, 0<>, -ROT, 2*)
- Fix SAMESTR? (now that EXIT, 0> exist natively)
- Fix PARSE-NAME (now that BL exists natively)

**v0.9b — MP64FS: On-Disk File System** (✅ complete)

Replace the manual sector-range FILE abstraction with a proper named file
system on disk, providing the storage foundation for docs, tutorials, and
persistent user data.

*Disk layout (MP64FS, 15–65536 × 512-byte sectors):*
```
Sector 0:             Superblock (magic "MP64", marker 1, geometry)
Sectors 1..B:         Allocation bitmap (one bit per sector)
Next 12 sectors:      Directory (128 entries × 48 bytes each)
Remaining sectors:    Data area
```

`B = ceil(total_sectors / 4096)`.  The directory and data starts are derived
from `B`, so marker 1 has the same geometry rules at every supported capacity.

*Directory entry (48 bytes):*
```
+0   name[24]       null-terminated (max 23 chars)
+24  start_sec[2]   primary extent start (u16 LE)
+26  sec_count[2]   primary extent sectors (u16 LE)
+28  used_bytes[4]  bytes written (u32 LE)
+32  type[1]        file type
+33  flags[1]       readonly/system/encrypted/append flags
+34  parent[1]      parent directory slot (0xFF=root)
+35  reserved[1]
+36  mtime[4]       modification time (u32 LE)
+40  data_crc32[4]  content CRC-32 (u32 LE)
+44  ext1_start[2]  optional second extent start (u16 LE)
+46  ext1_count[2]  optional second extent sectors (u16 LE)
```

New Python tool — diskutil.py:
- `format_image()`: create a formatted image at a supported capacity
- `inject_file()`: allocate sectors, write named file into image
- `read_file()`: read file from image by name
- `list_files()`: list directory
- `delete_file()`: free sectors and remove entry

KDOS rewrite — new Forth words:
- RAM caches: FS-SUPER, FS-BMAP, FS-DIR
- FS-LOAD / FS-SYNC: disk ↔ RAM
- FORMAT, DIR / CATALOG, MKFILE, RMFILE, OPEN
- Parent-byte navigation: PWD, direct-component CD, MKDIR, RMDIR
- FWRITE / FREAD with proper cursor advancement
- FFLUSH: persist descriptor metadata

**v0.9c — Documentation & Tutorial Browser** (✅ complete)

Built-in documentation and interactive tutorials stored as MP64FS files.

New Forth words (§7.7, ~120 lines):
- `FTYPE-DOC` / `FTYPE-TUT` / `FTYPE-BUNDLE`: file type constants (4, 6, 7)
- `DOC` ( "topic" -- ): open and display documentation file with pagination
- `TUTORIAL` ( "name" -- ): open and display tutorial file
- `DESCRIBE` ( "word" -- ): globally select the first case-sensitive matching doc filename, display or suggest TOPICS
- `TOPICS` / `LESSONS`: list all doc/tutorial files from FS directory
- `OPEN-BY-SLOT` ( slot -- fdesc | 0 ): open file by directory slot index (uses FD pool; caller should FCLOSE)
- `SHOW-FILE` ( fdesc -- ): display from the descriptor's current cursor through logical EOF via FREAD (caller should FCLOSE)
- `.DOC-CHUNK` ( addr len -- ): paginated display (20-line pages, KEY to continue)
- SCR-DOCS: screen 7 — documentation browser listing topics and tutorials

Python-side doc builder (diskutil.py extensions):
- `FTYPE_TUT = 6`: new tutorial file type
- `DOCS` dict: 10 documentation topics with structured content
- `TUTORIALS` dict: 5 interactive tutorials with step-by-step content
- `build_docs(fs)`: generate .doc files from DOCS dict
- `build_tutorials(fs)`: generate .tut files from TUTORIALS dict
- `build_image(path, total_sectors)`: format + inject all docs + tutorials

Pre-built content:
- 10 documentation files (getting-started, buffers, kernels, pipelines, storage,
  scheduler, screens, data-ports, tile-engine, reference)
- 5 tutorials (hello-world, first-kernel, build-pipeline,
  data-ingest, custom-kernel)

**v0.9e — Pipeline Bundles** (done)

Versioned, declarative pipeline bundle format (§15):
- `BDL-BEGIN` ( version -- ): start a new bundle definition
- `BDL-BUF` ( type width length "name" -- ): add buffer to bundle
- `BDL-KERN` ( n_in n_out foot flags "name" -- ): add kernel to bundle
- `BDL-PIPE` ( capacity "name" -- ): add pipeline to bundle
- `BDL-SCHED` ( pipe-idx interval flags -- ): set scheduling config
- `BDL-POLICY` ( permissions retention export -- ): set policy config
- `BDL-SCREEN` ( default-screen screen-mask -- ): set dashboard config
- `BDL-END` ( -- ): finalize bundle (apply config, print summary)
- `BDL-RESET` ( -- ): clear bundle state
- `BUNDLE-LOAD` ( "name" -- ): load bundle from disk (live mode)
- `BUNDLE-INFO` ( "name" -- ): dry-run inspect bundle without creating objects
- `.BUNDLE` ( -- ): show current bundle state

diskutil.py:
- `FTYPE_BUNDLE = 7`: new file type for pipeline bundles
- Demo bundle added to sample image (demo-bundle, 531 bytes)

**v0.9d — Dictionary Search, Stack Safety & Diagnostics** (done)

Dictionary search (§7.8):
- `WORDS-LIKE` ( "pattern" -- ): ASCII-case-insensitive raw-header substring search, newest-first and including shadowed duplicates
- `APROPOS` ( "pattern" -- ): alias for WORDS-LIKE
- `.RECENT` ( n -- ): show last n defined words
- `ENTRY>NAME` ( entry -- addr len ): extract name from dictionary entry
- `ENTRY>LINK` ( entry -- next ): follow dictionary link to previous entry
- `ICONTAINS?` ( pa pl sa sl -- flag ): substring match with ASCII `a`–`z` folding only

Stack safety & diagnostics (§1):
- `NEEDS` ( n -- ): warn if stack has fewer than n items
- `ASSERT` ( flag -- ): warn if flag is false
- `.DEPTH` ( -- ): print current stack depth as `[N deep]`

Character & utility words (§1):
- `UCHAR` ( c -- C ): convert lowercase ASCII to uppercase
- `2OVER` ( a b c d -- a b c d a b ): copy second pair over top

BIOS additions:
- `LATEST` ( -- addr ): push address of most recent dictionary entry
- `LATEST!` ( entry -- ): coherently publish a replacement dictionary head without changing HERE
- `DICT-INDEX!` / `DICT-INDEX@` / `DICT-INDEX-NOTIFY!`: bind, inspect, and learn when to grow the caller-backed dictionary index
- `DICT-ROLLBACK`: atomically restore a validated HERE/LATEST checkpoint and repair accelerators

Deferred to future version:
- Command history (`HIST`, `!!`, `!n`): requires EVALUATE (not in BIOS)
- Custom INTERPRET loop with fuzzy match: requires deeper BIOS integration

---

## 1. System Identity

**Kernel Dashboard OS (KDOS)** is a full computer environment where
*applications are kernels*, *data is buffers*, and *the Megapad tile engine
is the primary execution surface*.

The system treats computation as a first-class, inspectable, schedulable
object rather than an opaque process.

The OS boots from ROM, presents a complete interactive environment, and can
be extended dynamically without breaking continuity between firmware and OS.

---

## 2. Architectural Principles

1. **Megapad-first**

   * The tile engine is the primary compute surface.
   * 64-byte tiles with 1/2/4/8-byte element widths; SIMD ALU, multiply,
     reduction, and system ops — all driven through MEX CSRs.
   * Residency (hot / pinned / evictable) is explicit and visible.
   * Performance is explained in terms of tile packing and data movement,
     not hidden caches.

2. **Kernels as Apps**

   * An "app" is a dispatchable kernel or kernel pipeline.
   * Kernels are installable, inspectable, versioned objects.
   * Running an app = dispatching a kernel over buffers.

3. **Buffers as the Universal Medium**

   * Data is described by typed buffers; ordinary and HBW constructors align
     data to tiles, while the current Arena constructor guarantees only
     eight-byte alignment.
   * Files, streams, datasets, views, UI previews are all buffer-backed.
   * The design goal is no hidden mutable global state. The current Buffer
     implementation has explicit exceptions: its registry and the
     `BDESC`/`AB-AR`/`AB-DESC` constructor scratch cells are shared globals.

4. **Single Interactive Core**

   * One Forth system exists from power-on onward.
   * BIOS Forth is extended, not replaced, by the OS.
   * All UI actions ultimately resolve to Forth words.

---

## 3. Hardware Foundation

KDOS runs on the Megapad-64 system emulator.  The relevant hardware
primitives available today:

### 3.1 CPU Core

* 32 × 64-bit general-purpose registers (R0–R31); base encodings address
  R0–R15 and a REX prefix selects the upper bank
* Full 16-family ISA: ALU, MEM, BRANCH, MULDIV, CSR, MEX (tile), etc.
* Flags: Z, C, N, V, P, G, I, S
* Subroutine calls via CALL.L / RET.L; compiled Forth calls through SEP R16 (hybrid STC) and returns with RET.L
* Trap/IVT mechanism for fault handling

### 3.2 Tile Engine (MEX)

The "Megapad" — a 64-byte SIMD tile processor controlled by CSRs:

| CSR | Description |
|---|---|
| TSRC0, TSRC1 | Source tile addresses in RAM |
| TDST | Destination tile address in RAM |
| TMODE | Element width (8/16/32/64-bit), signed/unsigned |
| TCTRL | Tile control (ACC_ZERO, ACC_ACC for accumulation) |
| SB, SR, SC, SW | Cursor position: base, row, column, stride |
| ACC0–ACC3 | 256-bit accumulator for reductions/dot products |

**Tile ALU ops** (TALU): ADD, SUB, AND, OR, XOR, MIN, MAX, ABS — element-wise on src0 × src1 → dst

**Tile multiply** (TMUL): MUL (element-wise), DOT (dot product → ACC)

**Tile reductions** (TRED): SUM, MIN, MAX, POPCNT, L1 — results in ACC

**Tile system** (TSYS): TRANS (8×8 transpose), ZERO, LOADC (cursor load), MOVBANK

Each tile is 64 bytes.  With 8-bit elements: 64 lanes.  With 64-bit
elements: 8 lanes.  All operations are SIMD-parallel across lanes.

**KDOS Integration**: All reduction ops now accessible via ACC@. Multi-tile
accumulation supported via TCTRL (ACC_ACC bit).

### 3.3 Peripherals

| Device | Use |
|---|---|
| **UART** | Serial console — primary I/O for the Forth REPL |
| **Timer** | 32-bit free-running counter with compare-match and IRQ |
| **Storage** | Sector-based block device (512-byte sectors, DMA) |
| **NIC** | Ethernet device with DMA and TX/RX queues; 1514-byte no-FCS frame limit carrying a 1500-byte IP MTU |
| **SysInfo** | Board ID, RAM size, feature flags |
| **Mailbox** | Inter-core IPI messaging (4 cores) |
| **Spinlock** | 16 hardware mutexes; lock 8 is the checked MMIO crypto guard |
| **CRC** | ISA-backed reflected and non-reflected 32/64-bit tuples with exact byte tails and raw finalization |
| **AES** | AES-256-GCM authenticated encryption |
| **SHA-3** | Keccak-f[1600]: SHA3-256/512, SHAKE128/256, XOF squeeze |
| **WOTS Chain** | Checked 0..15-step sequencer using read-only Bank 0 context DMA and the shared Keccak service |
| **TRNG** | Hardware CSPRNG (ring-oscillator + SHA-3 conditioner on FPGA) |
| **Field ALU** | GF(2²⁵⁵−19) arithmetic + raw 256×256→512-bit multiply |
| **NTT** | Generic 256-point cyclic NTT/INTT with configurable modulus; not the standardized ML-KEM/ML-DSA negacyclic operation |
| **KEM** | Synchronous Python ML-KEM-512 value path for generated/well-formed keys; current RTL is an incompatible non-cryptographic stub |

### 3.4 Memory

Flat address space.  Default 1 MiB RAM, configurable up to 64 MiB via
`--ram` flag.  MMIO devices at `0xFFFF_FF00_0000_0000`.

---

## 4. BIOS Forth: The Permanent Nucleus

The BIOS Forth (v1.0, 540 words) is the **permanent,
extensible nucleus** — not replaced, but extended by KDOS.

### 4.1 Current State (v1.0)

The BIOS provides:

* Subroutine-threaded Forth interpreter with outer interpreter loop
* 540 built-in words: stack ops, arithmetic, logic, comparison, memory,
  I/O, hex/decimal modes, FILL, DUMP, WORDS, BYE
* **Colon compiler**: `:` `;` for defining new words
* **Conditionals**: IF/THEN/ELSE
* **Loops**: DO/LOOP/+LOOP, BEGIN/UNTIL/WHILE/REPEAT/AGAIN, LEAVE, UNLOOP
* **Variables & Constants**: VARIABLE, CONSTANT, VALUE/TO, CREATE/DOES>
* **Tile engine**: Full MEX support with accumulator readback (ACC@..ACC3@)
* Dictionary as linked-list with case-insensitive lookup
* Number parser supporting `-`, `0x` prefix, `BASE` variable
* `HERE`, `,`, `C,`, `ALLOT` — basic dictionary extension
* **Comment words**: `\` (line comment), `(` (paren comment)
* **Execution tokens**: `'` (tick), `EXECUTE`, POSTPONE, RECURSE
* **Return stack**: `>R`, `R>`, `R@`, `2>R`, `2R>`, `2R@`
* **String ops**: S", .", COMPARE, TYPE, ACCEPT, WORD, COUNT
* **Network support**: NET-STATUS, NET-RX, NET-TX, NET-MAC@
* **Storage support**: DISK@, DISK-SECTORS, MP64FS-VALID?, production checked
  READ/WRITE/FLUSH words, and six diagnostic raw setup/command words
* **Timer & interrupt**: TIMER!, TIMER-CTRL!, TIMER-ACK, EI!, DI!, ISR!
* **Non-blocking input**: KEY? (poll UART RX without blocking)
* **FSLOAD**: Load and EVALUATE files from MP64FS disk
* **Multicore**: COREID, NCORES, IPI-SEND, IPI-STATUS, IPI-PENDING, IPI-ACK,
  MBOX!, MBOX@, SPIN@, SPIN!, WAKE-CORE, CORE-STATUS
* **AES-256/128, GCM and CBC**: AES-KEY!, AES-IV!, AES-AAD-LEN!,
  AES-DATA-LEN!, AES-CMD!, AES-STATUS@, AES-KEY-MODE!, AES-DIN!, AES-DOUT@,
  AES-TAG@, AES-TAG!, AES-MODE!, AES-CBC-IV!
* **Checked SHA-3 / SHAKE / raw Keccak**: SHA3-BEGIN, SHA3-UPDATE,
  SHA3-FINAL, SHAKE-FINAL, SHAKE-READ, SHA3-CLEAR, KECCAK-F1600, with
  diagnostic SHA3-STATUS@ and SHA3-MODE@ reads.
* **Checked WOTS chain**: WOTS-CHAIN validates capability and complete caller
  spans, drives the byte-only 64-bit Bank 0 DMA interface under crypto guard
  8, stages the 16-byte result, and publishes only after successful CLEAR.
  The qualified checkpoint-3 `CRYPTO_CAPS = 0xF` advertises CRC, SHA3/SHAKE,
  raw Keccak, and WOTS independently. Any backend without the complete WOTS
  path must leave bit 3 clear, making this word return `UNSUPPORTED` before
  argument or device access.
* **CRC**: CRC32-BUF, CRC32C-BUF, CRC64-BUF, CRC32-STR, .CRC32; GPT
  validation uses the checked reflected mode-4/raw-final path
* **Diagnostics**: DIAG, .CRC-DIAG, .PERF, .BIST-STATUS, .TILE-DIAG,
  and .ICACHE

The checkpoint-3 BIOS interface required by KDOS is implemented as of v1.0.
Checkpoint-2 KDOS and TLS/network source-load qualification is green, and
checkpoint 4 has completed GPT CRC adoption, diagnostics, fresh-artifact
reproduction, the ordered focused matrix, the full serial RTL sweep, and the
approved Python regression. Akashic adoption remains separately scoped.

---

## 5. KDOS Core Objects (v0.2 Implementation)

### 5.1 Buffer (IMPLEMENTED)

A buffer is a typed data region with a 32-byte descriptor. `BUFFER` and
`HBW-BUFFER` tile-align their data; the current `ARENA-BUFFER` source does not.

**Implementation (kdos.f §2)**:
```forth
buffer-descriptor:
  +0   type        ( 0=raw  1=records  2=tiles  3=bitset )
  +8   elem_width  ( bytes per element: 1, 2, 4, or 8 )
  +16  length      ( number of elements )
  +24  data_addr   ( pointer to data region )
```

**Usage**:
```forth
0 1 128 BUFFER mybuf   \ type=raw, width=1, length=128
mybuf B.TYPE .         \ → 0
mybuf B.LEN .          \ → 128
mybuf B.TILES .        \ → 2 (128 bytes / 64 = 2 tiles)
42 mybuf B.FILL        \ Fill with byte value 42
mybuf B.SUM .          \ Sum via tile engine → 5376
```

**Implemented operations**:
- `BUFFER`, `HBW-BUFFER`, `XBUFFER`, `ARENA-BUFFER` — named constructors
- `B.TYPE`, `B.WIDTH`, `B.LEN`, `B.DATA` — field accessors
- `B.BYTES`, `B.TILES` — derived queries
- `B.FILL`, `B.ZERO` — basic fill operations
- `B.SUM`, `B.MIN`, `B.MAX` — tile-engine reductions via ACC@
- `B.ADD`, `B.SUB` — element-wise SIMD ops on two buffers
- `B.SCALE` — multiply each element by scalar
- `B.INFO` — print descriptor details
- `B.PREVIEW` — print exactly 64 bytes in the current numeric base
- `BUFFERS` — list the uncapped linked registry newest-first

The registry uses `BUF-HEAD` plus one 16-byte dictionary link per
registration; `BUF-NTH` has no bounds check. Constructors publish their
descriptor, capacity, registry entry, and named constant in ordinary source
order, so a late failure is not transactional. `B.PREVIEW` does not clip short
buffers and does not switch to hexadecimal; use `HEX ... B.PREVIEW DECIMAL`
when hexadecimal output is wanted. `B.TILES` adds 63 to the wrapped byte count
and applies signed `/`, so its ceiling result assumes an ordinary nonnegative,
nonoverflowing size.

`XBUFFER` and `HBW-BUFFER` publish the exact address returned by their
allocator, and both place their data on a 64-byte tile boundary, as `BUFFER`
does; `XBUFFER` takes it from a listed XMEM free block or from the tail
through `XMEM-ALLOT-ALIGNED`. `ARENA-BUFFER` still rounds data
only to eight bytes, and `ARENA-DESTROY` unlinks its descriptor without reclaiming the
dictionary link node or undefining the now-dangling constant. `ARENA-RESET`
makes the storage reusable without unregistering it, and dictionary rollback
past published links/names does not repair `BUF-HEAD` or `BUF-COUNT`.

### 5.2 Kernel (IMPLEMENTED)

A kernel is compute object with metadata for the dashboard.

**Implementation (kdos.f §4)**:
```forth
kernel-descriptor:
  +0   n_inputs    ( number of input buffers )
  +8   n_outputs   ( number of output buffers )
  +16  footprint   ( estimated tile working set )
  +24  flags       ( 0=normal, 1=tile-accelerated )
```

**Usage**:
```forth
: my-kernel ( buf -- )  B.ZERO ;    \ Define kernel word
1 1 0 0 KERNEL my-kernel-desc       \ Register metadata
```

**Implemented sample kernels**:
- `kzero` — zero a buffer
- `kfill` — fill buffer with byte value
- `kadd` — element-wise add two buffers
- `ksum` — sum all bytes, leave result on stack
- `kstats` — compute (sum min max) triple
- `kscale` — multiply buffer by scalar
- `kthresh` — binary threshold: <n→0, >=n→255

**Dashboard**:
- `K.IN`, `K.OUT`, `K.FOOT`, `K.FLAGS` — field accessors
- `K.INFO` — print kernel descriptor
- `KERNELS` — list all registered kernels (up to 32)

The 32-entry table is a literal source capacity. A later `KERNEL` still
allocates its descriptor and defines the constant but is silently omitted from
the registry; there is no unregister path. Several sample implementations are
also intentionally documented as current discrepancies: `kavg` is an identity
copy for a nonzero input of at most 256 bytes: it records its window and byte
count but performs no averaging. `kdelta` emits `src[0]` rather than zero for
its first result, short `kpeak` zeroes the destination and then underflows its
cleanup, and `krms-buf` divides by zero when mean square is one. `kavg` and
`kconvolve3` use fixed 256-byte scratch with no length check. Their oversized
domains can overwrite following dictionary state and should not be used.

### 5.3 Pipeline (IMPLEMENTED)

A pipeline is an ordered sequence of no-argument execution tokens.

**Implementation (kdos.f §6)**:
```forth
pipeline-descriptor:
  +0   capacity    ( max steps )
  +8   count       ( current steps in use )
  +16  steps[]     ( array of XTs, capacity cells )
```

**Usage**:
```forth
3 PIPELINE my-pipe          \ Create 3-step pipeline
: step1 ( -- ) 42 buf B.FILL ;   \ Define step words
: step2 ( -- ) buf B.SUM . ;
' step1 my-pipe P.ADD       \ Append steps
' step2 my-pipe P.ADD
my-pipe P.RUN               \ Execute all steps in order
my-pipe P.BENCH             \ Time each step
```

**Implemented operations**:
- `P.CAP`, `P.COUNT`, `P.DATA` — field accessors
- `P.GET`, `P.SET` — step access by index
- `P.ADD` — append step (auto-increment count)
- `P.CLEAR` — reset pipeline to 0 steps
- `P.RUN` — execute all steps in order
- `P.BENCH` — execute and print cycle count per step
- `P.INFO` — print pipeline descriptor
- `PIPES` — list all registered pipelines (up to 8)

Once the eight-entry pipeline registry is full, `PIPELINE` still allocates and
defines a constant but silently omits it from the registry, and `P.ADD`
silently ignores another XT. `P.GET`
and `P.SET` are unchecked. `P.CLEAR` stores zero only into the count; old XT
cells remain in the descriptor. Capacities, counts, and shared construction
scratch are trusted rather than validated.

**Built-in demo pipelines** (with demo-a, demo-b, demo-c buffers):
- `pipe-fill-sum` — fill demo-a with 42, sum via tile engine (→ 2688)
- `pipe-add-stats` — fill a=10, b=20, add a+b→c, print stats (→ sum=1920)
- `pipe-thresh` — fill ramp 0..63, threshold at 32, print stats (→ sum=8160)

---

## 6. Tile Engine Integration (v0.2)

KDOS v0.2 uses the MEX tile engine for reductions and binary Buffer
operations. `B.SCALE` remains an ordinary byte-at-a-time Forth loop.

### 6.1 Accumulator Readback

**Critical addition**: ACC@ reads ACC0, the low 64 bits of the 256-bit accumulator, back to the Forth stack.

Before v0.4, reductions like TSUM/TMIN/TMAX wrote results to ACC0-ACC3 CSRs but there was no way to read them from Forth. Now:

```forth
mybuf B.DATA TSRC0!   \ Point tile engine at buffer
2 TCTRL!              \ ACC_ZERO: clear accumulator
TSUM                  \ Reduce 64 bytes → ACC
ACC@                  \ Read ACC0 to stack → result
```

### 6.2 Multi-Tile Operations

B.SUM demonstrates multi-tile accumulation:

```forth
: B.SUM  ( desc -- n )
    0 TMODE!              \ 8-bit unsigned
    2 TCTRL!              \ Clear ACC before first tile
    DUP B.DATA SWAP B.TILES
    0 DO
        DUP TSRC0!        \ Point at tile
        TSUM              \ Reduce → ACC
        1 TCTRL!          \ Enable accumulation for next tile
        64 +              \ Advance to next tile
    LOOP
    DROP ACC@ ;           \ Read final result
```

The present implementation rounds byte counts up to whole tiles and does not
mask a final partial tile, so its trailing physical bytes participate. The
same whole-tile rule lets `B.ADD`/`B.SUB` overwrite bytes beyond a partial
logical destination. Their loop count comes only from the leftmost stack
argument named `src1`, loaded into hardware TSRC0; the stated equal-size
precondition is not checked.

`B.MIN` and `B.MAX` are currently correct only for one tile. Their stack order
causes iterations after the first to program the running extreme into TSRC0
instead of the advanced buffer address. This is an open KDOS source defect,
not tile-engine behavior.

### 6.3 Element-Wise Operations

B.ADD uses TADD for SIMD element-wise addition:

```forth
: B.ADD  ( src1 src2 dst -- )
    0 TMODE!
    \ ... setup addresses ...
    ntiles 0 DO
        src1-addr TSRC0!
        src2-addr TSRC1!
        dst-addr  TDST!
        TADD              \ 64-byte SIMD add in one instruction
        \ ... advance pointers ...
    LOOP ;
```

All 64 lanes operate in parallel. For 8-bit data, that's 64 additions per TADD.

### 6.4 FP16 and BF16 Buffers

`F.SUM`, `F.DOT`, `F.SUMSQ`, `F.ADD`, and `F.MUL` interpret complete tiles as
32 FP16 lanes. `BF.SUM` and `BF.DOT` do the same for BF16. Reductions return
the raw binary32 encoding in ACC0 through `ACC@`; the result is an integer cell
containing float bits, not a Forth floating-point value.

These words do not validate descriptor type, width, an even byte count, equal
sizes, or a partial logical tail. Two-input operations take their tile count
only from the leftmost stack argument named `src1`, which is loaded into
hardware TSRC0, and every selected tile reads or writes all 64 bytes.
Normal return resets TMODE to zero rather than restoring the caller's prior
mode; a tile-loop memory fault or budget fault before the final `0 TMODE!`
leaves FP16/BF16 mode active. The source example `0 1 64 BUFFER` has the right
physical byte count for 32 half lanes but describes 64 one-byte elements; `0 2
32 BUFFER` matches the descriptor model.

Floating reductions follow `docs/floating-point.md`: lanes or products enter
binary32, one pairwise tree in lane order sums each tile, and with ACC_ACC each
tile adds to the binary32 ACC0 with one more rounding. The Python executable
model, native accelerator, and hosted simulator implement it; the RTL datapath
converges in Phase 2 of `docs/megapad-full-float-plan.md`.

### 6.5 Performance

Measured with BENCH:
```forth
0 1 1024 BUFFER bigbuf
42 bigbuf B.FILL
' bigbuf DROP BENCH .     \ Baseline overhead
' bigbuf B.SUM DROP BENCH .  \ Actual tile-engine work
```

Tile operations are ~10-100× faster than byte-by-byte loops for large buffers.

---

## 7. Storage & Persistence (v0.4)

KDOS v0.4 adds full storage integration — buffers can be persisted to disk,
and a file abstraction provides cursor-based I/O over contiguous sector ranges.

### 7.1 BIOS Disk Words

Seventeen BIOS words expose the boot disk's storage controller (at MMIO
offset 0x0200), and eight more, `DISK-UNITS` and the `UNIT-DISK-*` words,
address any of the machine's four controllers by unit: 0 the boot disk, 1
the settings disk at 0x0280, 2 the system disk at 0x0D00 and 3 the user disk
at 0x0D80.  The settings disk's and the system disk's media are
write-protected (see the [BIOS reference](docs/bios-forth.md)).  KDOS
production paths use the checked operations; raw setup/command words are
retained for controller diagnostics and do not wait for completion.

| Word | Stack | Description |
|---|---|---|
| `DISK@` | ( -- status ) | Read live/sticky device status (bit 7 = present) |
| `DISK-SECTORS` | ( -- count ) | Read the attached media capacity in 512-byte sectors |
| `DISK-MEDIA-GEN` | ( -- generation ) | Read the current attachment generation (u32 identity) |
| `DISK-CAPS` | ( -- caps ) | Read controller capability bits; bit 6 is atomic generation guard |
| `MP64FS-VALID?` | ( -- flag ) | Checked read and structural validation of the attached MP64FS image |
| `DISK-READ-CHECKED` | ( dma lba count -- completed status ) | Production read with full-request validation, locking, splitting, timeout, and precise result |
| `DISK-WRITE-CHECKED` | ( dma lba count -- completed status ) | Production write; success is complete transfer, not durability |
| `DISK-FLUSH-CHECKED` | ( -- status ) | Production ordering and durability barrier |
| `DISK-READ-GEN-CHECKED` | ( dma lba count generation -- completed status ) | Generation-bound production read; stale identity returns MEDIA_REMOVED |
| `DISK-WRITE-GEN-CHECKED` | ( dma lba count generation -- completed status ) | Generation-bound production write; stale identity is rejected before mutation |
| `DISK-FLUSH-GEN-CHECKED` | ( generation -- status ) | Generation-bound durability barrier; stale identity has no flush effect |
| `DISK-SEC!` | ( n -- ) | Diagnostic: set raw starting sector register |
| `DISK-DMA!` | ( addr -- ) | Diagnostic: set raw 64-bit DMA address |
| `DISK-N!` | ( n -- ) | Diagnostic: set raw controller sector count |
| `DISK-READ` | ( -- ) | Diagnostic: issue READ without waiting |
| `DISK-WRITE` | ( -- ) | Diagnostic: issue WRITE without waiting |
| `DISK-FLUSH` | ( -- ) | Diagnostic: issue FLUSH without waiting |

The storage device uses 512-byte sectors and DMA transfers. `FS-SYNC` and
`FORMAT` report success only after their checked writes and a successful
checked flush durability barrier.

### 7.2 Block Devices, Volumes, and Partitions

KDOS production storage is bound to an explicit attachment rather than to
ambient controller state.  `BD-OPEN` captures the media generation, capacity,
capabilities, and access flags in a caller-owned `/BLOCK-DEVICE` descriptor.
`VOL-RAW` and `VOL-SLICE` then create caller-owned `/VOLUME` objects whose
relative LBAs are checked and translated within a fixed half-open extent.
Every read, write, and flush carries the captured generation through the
controller's atomic guarded-command path, so a replacement between validation
and command acceptance fails stale before DMA or media effects.

A block device addresses one storage unit: `BD-OPEN-UNIT ( bd unit -- ior )`
opens it on unit 0 (`BOOT-UNIT`), the boot disk; unit 1 (`SETTINGS-UNIT`),
the settings disk; unit 2 (`SYSTEM-UNIT`), the system disk; or unit 3
(`USER-UNIT`), the user disk.  The settings disk's and the system disk's
write-protected media open read-only.  `BD-OPEN` is unit 0, and `BD.UNIT`
reads a device's unit.  `SETTINGS-OPEN` binds the settings disk's raw volume
in `SETTINGS-VOLUME` (over `SETTINGS-BD`), leaving `FS-VOLUME` as it was.
KDOS itself binds only the boot disk and the settings disk; a caller opens
the system and user units with `BD-OPEN-UNIT`.

The public object operations are `BD-OPEN`, `BD-CLOSE`, `BD-VALID?`,
`BD-STALE?`, `BD-READ`, `BD-WRITE`, `BD-FLUSH`, `VOL-RAW`, `VOL-SLICE`,
`VOL-CLOSE`, `VOL-VALID?`, `VOL-STALE?`, `VOL-READ`, `VOL-WRITE`, and
`VOL-FLUSH`.  They return structured ior values; transfer operations also
return the confirmed sector count.  `PART-SCAN` discovers a raw identity
volume or validated MBR/GPT slices transactionally, while `MBR-SCAN` and
`GPT-SCAN` expose the strict format-specific paths.  All scanners use the
common stack effect `( bd volumes max workspace bytes -- count ior )` and
require at least `PART-WORKSPACE-MIN` bytes of caller-owned scratch space.

The singleton KDOS boot/recovery path deliberately rebinds `FS-VOLUME` to
`BOOT-RAW-VOLUME` when `FS-LOAD` or `FORMAT` starts; buffer persistence and
the file layer then route through that bounded raw object.  Akashic filesystem
instances instead receive any validated raw, MBR, or GPT volume explicitly.
The complete descriptor layouts, structured error fields, lifetime rules,
and partition-validation policy are specified in
[the block/volume contract](docs/block-volume-contract.md).

### 7.3 Buffer Persistence

```forth
\ Save buffer to disk
mybuf 0 B.SAVE               \ Write mybuf data starting at sector 0

\ Load buffer from disk
mybuf 0 B.LOAD               \ Read mybuf data from sector 0

\ Query
mybuf B.SECTORS .             \ Print sectors needed (ceil(bytes/512))
DISK?                         \ True if storage device present
DISK-INFO                     \ Print "Storage: present" or "not attached"
```

`B.SAVE` and `B.LOAD` compute the number of sectors from the buffer descriptor
and issue one checked public request; the BIOS splits it into controller-sized
chunks when necessary. The current source passes `B.DATA` directly while
rounding `B.BYTES` up to complete sectors. Unless the allocation itself
contains that full rounded tail, `B.SAVE` reads and `B.LOAD` writes up to 511
bytes beyond the logical Buffer payload; a zero-byte Buffer produces a rejected
zero-sector request. This is an open source/descriptor discrepancy, not an
implicit promise that the checked storage layer pads or reserves the tail.

### 7.4 File Abstraction

A file is a contiguous region of sectors with a cursor for sequential I/O.

**File descriptor** (allocated from 16-slot FD pool, freed by `FCLOSE`):
```forth
  +0   start_sector   first sector on disk
  +8   max_sectors    allocated size in sectors
  +16  used_bytes     bytes actually written
  +24  cursor         current read/write position (byte offset)
  +32  dir_slot       directory slot index (OPEN'd files)
  +40  ext1_start     second extent start sector
  +48  ext1_count     second extent sector count
```
Pool slot has an `in_use` flag at `fdesc - 8`.

**Usage**:
```forth
0 16 FILE myfile              \ File at sector 0, up to 16 sectors
mybuf B.DATA 128 myfile FWRITE  \ Write 128 bytes from buffer
myfile FREWIND                \ Reset cursor to 0
HERE 128 myfile FREAD .       \ Read 128 bytes, print actual count
myfile F.INFO                 \ Print descriptor
FILES                         \ List all registered files
```

**Implemented operations**:
- `FILE ( start max "name" -- )` — create and register a file descriptor
- `FCLOSE ( fdesc -- )` — release file descriptor back to FD pool
- `FWRITE ( addr len fdesc -- )` — write bytes at cursor position
- `FREAD ( addr len fdesc -- actual )` — read bytes, return actual count
- `FSEEK ( pos fdesc -- )` — set cursor to absolute position
- `FREWIND ( fdesc -- )` — reset cursor to 0
- `FSIZE ( fdesc -- n )` — return used bytes
- `F.START`, `F.MAX`, `F.USED`, `F.CURSOR` — field accessors
- `F.INFO ( fdesc -- )` — print file descriptor
- `FILES ( -- )` — list all registered files (up to 8)

The scratch buffer `FSCRATCH` (512 bytes) is used for unaligned writes
where the offset within a sector is non-zero.

---

## 8. Dashboard & User Interface (v0.2)

### 8.1 HELP System

```forth
HELP
```

Prints full command reference with categories:
- Buffer words: BUFFER, B.INFO, B.SUM, B.ADD, etc.
- Kernel words: KERNEL, K.INFO, KERNELS
- Sample kernels: kzero, kfill, kadd, ksum, kstats, kscale, kthresh
- Pipeline words: PIPELINE, P.ADD, P.RUN, P.BENCH, P.INFO, PIPES
- Storage words: DISK?, DISK-INFO, B.SAVE, B.LOAD, B.SECTORS
- File words: FILE, FWRITE, FREAD, FSEEK, FREWIND, FSIZE, F.INFO, FILES
- Bench & tools: BENCH, .BENCH, DASHBOARD, STATUS, HELP

### 8.2 DASHBOARD

```forth
DASHBOARD
```

Shows:
- Memory: HERE address
- Buffers: count + list with descriptors
- Kernels: count + list with metadata
- Pipelines: count + list with capacities
- Storage: disk status
- Files: count + list

Output example:
```
------------------------------------------------------------
  KDOS v0.4 — Kernel Dashboard OS
------------------------------------------------------------
  Memory:
    HERE  = 24576
  
 --- Buffers (3 ) ---
0  :  [buf  t=0   w=1   n=64   tiles=1   @21504  ]
1  :  [buf  t=0   w=1   n=64   tiles=1   @21632  ]
2  :  [buf  t=0   w=1   n=64   tiles=1   @21760  ]

 --- Kernels (7 ) ---
0  :  [kern  in=1   out=1   foot=0   fl=0  ]
...

 --- Pipelines (3 ) ---
0  :  [pipe cap=2  steps=2  ]
1  :  [pipe cap=3  steps=3  ]
2  :  [pipe cap=3  steps=3  ]

Storage: not attached
 --- Files (0 ) ---
------------------------------------------------------------
```

### 8.3 STATUS

```forth
STATUS
```

One-line summary:
```
KDOS | bufs=3  kerns=7  pipes=3  files=0  disk=no  HERE=24576
```

### 8.4 Benchmarking

```forth
: my-operation ... ;
' my-operation BENCH .     \ Prints cycle count
' my-operation .BENCH      \ Prints "cycles=NNN"
```

On hardware this uses `CYCLES`, the intended wrapping 32-bit Timer COUNT, and
`EXECUTE` for indirect call. The hosted simulator retains a runtime-local
32-bit Timer driven once per admitted semantic guest step. It is distinct from
the semantic-work/performance diagnostics and unaffected by `PERF-RESET`; it
is deterministic work evidence, not MP64 timing.
The current RTL SoC Timer wiring exposes only `COUNT_LO` to `CYCLES` and accepts
only `COMPARE_LO` from `TIMER!`, unlike emulator/native and the documented
32-bit ABI, so that discrepancy remains open.

---

## 9. Future Work

### Phase 1: Pipeline Engine (v0.3 target)

**Goal**: DAG-based kernel composition with automatic scheduling.

**Additions needed**:

### 5.4 Task Registry and Synchronous Executor

Unchanged `kdos.f` §8 publishes task-shaped descriptors and scheduling names,
but its executable behavior is a fixed registry plus synchronous
run-to-completion dispatch. It does not save or install task contexts, suspend
at `YIELD`, order by priority, or preempt an XT.

**Task descriptor** (6 cells = 48 bytes, kdos.f §8):
```forth
task-descriptor:
  +0   status      ( 0=FREE  1=READY  2=RUNNING  3=BLOCKED  4=DONE )
  +8   priority    ( stored/displayed only; not consulted )
  +16  xt          ( execution token of task body )
  +24  dsp_save    ( computed nominal midpoint; never installed )
  +32  rsp_save    ( initialized to zero; no return-stack arena )
  +40  name_addr   ( initialized to zero; never populated )
```

**Task registry**: `TASK-TABLE` holds up to eight descriptor pointers and
`TASK-COUNT` is monotonic. `TASK-STACKS` occupies 2,055 bytes because an
eight-byte `VARIABLE` body is followed by `2047 ALLOT`; the source comment's
2,048-byte claim is incorrect. No execution word uses that arena. All XTs run
on the caller's live data/return stacks, loop frames, and exception context.

**Task lifecycle words**:
| Word | Stack | Description |
|---|---|---|
| `TASK` | `( xt priority "name" -- )` | Append a descriptor, register it if capacity remains, and define a constant |
| `SPAWN` | `( xt -- )` | Append an anonymous descriptor with stored priority 128 |
| `KILL` | `( tdesc -- )` | Mark task DONE |
| `RESTART` | `( tdesc -- )` | Mark task READY again |
| `BG` | `( xt -- )` | Execute `SPAWN SCHEDULE` before returning |
| `YIELD` | `( -- )` | Mark the current descriptor DONE, then continue the same XT |

**Scheduling words**:
| Word | Stack | Description |
|---|---|---|
| `SCHEDULE` | `( -- )` | Repeatedly execute the first READY table entry to return |
| `FIND-READY` | `( -- tdesc\|0 )` | Scan from slot zero; stored priority is ignored |
| `RUN-TASK` | `( tdesc -- )` | Set RUNNING, execute inline, and mark DONE after normal return |

DONE slots are never reclaimed. After eight registrations, `TASK` and `SPAWN`
still append orphan 48-byte descriptors with an out-of-arena nominal DSP;
`TASK` also publishes its constant and `SPAWN` still advances `SPAWN-COUNT`.
Late constant parsing/publication or an exception from a task retains earlier
registry and scheduler-state mutations. `CURRENT-TASK` remains stale even
after ordinary completion.

**Timer-control discrepancy:** `PREEMPT-ON` writes timer control value 5,
which enables auto-reload but not IRQ generation. This source block never
reads timer status or otherwise sets `PREEMPT-FLAG`. A manually set flag only
reaches the non-suspending `YIELD`; `PREEMPT-OFF` writes control value 1, so it
leaves the counter enabled and clears only the software gate. The words do not
currently implement timer preemption.

**Multicore-dispatch discrepancy:** The qualified hosted topology advertises
one full core. `CORE-RUN` therefore has no valid target, `CORE-WAIT 0` observes
only an idle worker slot, and `P.RUN-PAR` takes ordinary ordered `P.RUN`
without dispatch or speedup. Direct `WAKE-CORE` fails rather than inventing a
worker. Both all-core wait loops count the other cores with `?DO`, so on one
core they and `BARRIER` return at once. The larger-topology pipeline
branch is not round-robin, uses shared scratch, does not check worker
availability, and can violate ordered dependencies. `P.BENCH-PAR` also leaks
its input pipeline. Exact provenance and the complete edge contract are in
`docs/kdos-reference.md` §8.1.

**Run-queue through lock discrepancy:** The §8.2–§8.7 source surface is
executable as one-core state tables, not as a multicore OS. The eight-index
run queues and inboxes have sentinel-ring capacity seven. `SCHED-CORE 0` runs
FIFO XTs inline, and both passes of `SCHED-ALL` over the other cores count
with `?DO`, so on one core it drains core 0's queue alone, as the balanced
and affinity schedulers built on it do. Work stealing is
unlocked explicit queue motion, and `BALANCE` is a one-core no-op.

`SPAWN-ON` queues before registration, can retain a queue-only XT when the
task table is full, and produces a READY descriptor which `SCHED-AFFINE`
queues a second time before marking it RUNNING. Per-core preemption flags are
manual: Timer control 7 has no ISR-to-flag connection, and checkpointing only
clears a flag and continues. Messaging is a software inbox without an IPI.
Named locks are depthless physical-core conventions;
`WITH-LOCK` strands ownership on exceptional exit. Complete stack effects,
load provenance, and index hazards are recorded in `docs/kdos-reference.md`
§8.2–§8.7.

**BIOS timer/interrupt words** (bios.asm):
| Word | Stack | Description |
|---|---|---|
| `TIMER!` | `( n -- )` | Set timer compare register |
| `TIMER-CTRL!` | `( n -- )` | Set timer control byte |
| `TIMER-ACK` | `( -- )` | Acknowledge timer interrupt |
| `EI!` | `( -- )` | Enable interrupts |
| `DI!` | `( -- )` | Disable interrupts |
| `ISR!` | `( xt slot -- )` | Install ISR at IVT slot |

---

## 6. Screen Flow (v1.1 Implementation)

KDOS v1.1 provides a full-screen ANSI TUI accessed via the `SCREENS` word.
Nine screens are navigable via number keys; `q` quits, `r` refreshes.

All screens share a common header (tab bar) and footer (key hints):

```
 KDOS v1.1  [1]Home [2]Bufs [3]Kern [4]Pipe [5]Task [6]Help [7]Docs [8]Stor [9]Core
────────────────────────────────────────────────────────────────
  (screen content)

 [1-9] Switch screen  [r] Refresh  [q] Quit
```

The active tab is shown in reverse video.  Bold and dim SGR attributes
provide visual hierarchy within each screen.

### Screen 1 — Home (System Overview)

```
  System Overview

   Memory  : HERE = 45056
   Buffers : 3
   Kernels : 7
   Pipes   : 3
   Tasks   : 0
   Files   : 0
   Storage : present
   Ports   : 0 bound  rx=0  drop=0
   Network : idle
   Files   : 0
   Storage : present          (green if present, red if not)

   Scheduler: cooperative     (or "preempt ON" in green)
   Tasks rdy: 0
```

The literal `cooperative` / `preempt ON` labels report the source's selected
software mode. They overstate the execution semantics described in §5.4 and
are not evidence of task suspension or timer-driven switching.

### Screen 2 — Buffers

```
  Buffers (6)

   0  raw w=1  n=64   tiles=1   @21504
   1  raw w=1  n=64   tiles=1   @21632
   2  raw w=1  n=64   tiles=1   @21760
   3  raw w=1  n=128  tiles=2   @21888
   4  raw w=1  n=256  tiles=4   @22080
   5  raw w=1  n=64   tiles=1   @22400
```

Shows type abbreviation (raw/rec/til/bit), element width, element count,
tile count, and data address for each registered buffer.

### Screen 3 — Kernels

```
  Kernels (7)

   0  1 in 1 out 0 foot [cpu]
   1  1 in 1 out 0 foot [cpu]
   2  2 in 1 out 3 foot [tile]    ← green
   3  1 in 0 out 1 foot [tile]    ← green
   4  1 in 0 out 3 foot [tile]    ← green
   5  1 in 1 out 1 foot [cpu]
   6  1 in 1 out 1 foot [cpu]
```

Tile-accelerated kernels show `[tile]` in green; CPU-only kernels show
`[cpu]` in dim text.

### Screen 4 — Pipelines

```
  Pipelines (3)

   0  cap=2  steps=2
   1  cap=3  steps=3
   2  cap=3  steps=3
```

Shows pipeline capacity and current step count.

### Screen 5 — Tasks

```
  Tasks (3)

   0  READY pri=10 xt=12345    ← green
   1  RUN   pri=5  xt=12400    ← yellow
   2  DONE  pri=20 xt=12500    ← dim
```

Task status is color-coded: READY=green, RUN=yellow, BLOCK=red,
DONE/FREE=dim.

### Screen 6 — Help (Quick Reference)

```
  Quick Reference

  Buffers:
   0 1 N BUFFER name    Create buffer
   buf B.SUM/MIN/MAX    Tile reductions
   a b c B.ADD/SUB      Element-wise ops
   n buf B.SCALE/FILL   Modify buffer
  Kernels:
   1 1 2 0 KERNEL name  Register kernel
   buf kzero/kfill/kadd Sample kernels
  Pipelines:
   3 PIPELINE name      Create pipeline
   ' w pipe P.ADD/RUN   Build & execute
  Tasks:
   ' w 0 TASK name      Create task
   SCHEDULE / BG         Run tasks
  Storage:
   buf sec B.SAVE/LOAD  Persist buffers
   0 16 FILE name       Create file
  Data Ports:
   buf id PORT!          Bind NIC source
   POLL / n INGEST       Receive frames
   PORTS                 List bindings
  Tools:
   DASHBOARD / STATUS    System views
   ' w BENCH / .BENCH   Benchmark
```

Section headers are bold, content is normal text.

### Implementation Notes

The TUI is built entirely from ANSI escape sequences emitted via
the BIOS `EMIT` word — no special terminal hardware is required.

Key BIOS support: `KEY?` (non-blocking input check, added in v0.6)
polls the UART STATUS register (bit 1 = RX_AVAIL) without blocking.

The event loop in `SCREENS` uses `KEY?` to poll for input:
```forth
BEGIN
    KEY? IF KEY HANDLE-KEY THEN
    SCREEN-RUN @
0= UNTIL
```

---

## 7. Data Ports — NIC-Based External Data Ingestion (v1.1)

KDOS v1.1 includes **Data Ports** — a system for ingesting external data
through the NIC (Network Interface Controller) and routing it directly into
buffers for kernel processing.

### Design Philosophy

The same Forth code works identically whether data arrives from:
- **Test harness**: `inject_frame()` in Python tests
- **Python data sources**: `data_sources.py` programmatic injection
- **Real UDP network**: NIC's built-in UDP passthrough mode
- **Real hardware**: Swap the NIC emulator for a real Ethernet controller

This means kernels developed and tested in the emulator are **immediately
portable** to real hardware — no code changes needed.

### Frame Protocol

All data enters as NIC frames with a 6-byte header:

```
Offset  Size  Field
  +0    u8    SRC_ID       Source identifier (0-255)
  +1    u8    DTYPE        Data type (0=raw, 1=u8, 2=u16, 3=u64, 4=text, 5=cmd)
  +2    u16   SEQ          Sequence number (LE)
  +4    u16   PAYLOAD_LEN  Payload byte count (LE)
  +6    ...   PAYLOAD      Data bytes (up to 1466; IP/UDP headers remain inside the 1500-byte IP MTU)
```

### Port Binding

Each source ID (0-255) can be bound to a buffer descriptor:

| Word | Stack | Description |
|---|---|---|
| `PORT!` | `( buf id -- )` | Bind source ID to buffer |
| `UNPORT` | `( id -- )` | Unbind source |
| `PORT@` | `( id -- buf\|0 )` | Query binding (0 = unbound) |

### Frame Receive & Route

| Word | Stack | Description |
|---|---|---|
| `NET-RX?` | `( -- flag )` | Is a NIC frame waiting? |
| `RECV-FRAME` | `( -- flag )` | Receive and route a length-valid data-port frame |
| `POLL` | `( -- id\|-1 )` | Receive + route one frame |
| `INGEST` | `( n -- received )` | Receive + route up to n frames |

### Frame Header Accessors

After `RECV-FRAME`, the header fields are available:

| Word | Stack | Description |
|---|---|---|
| `FRAME-SRC` | `( -- id )` | Source identifier |
| `FRAME-TYPE` | `( -- type )` | Data type |
| `FRAME-SEQ` | `( -- seq )` | Sequence number |
| `FRAME-LEN` | `( -- len )` | Payload byte count |
| `FRAME-DATA` | `( -- addr )` | Payload start address |

### Introspection

| Word | Stack | Description |
|---|---|---|
| `PORTS` | `( -- )` | List all bound ports |
| `.FRAME` | `( -- )` | Print last received frame header |
| `PORT-STATS` | `( -- )` | Print rx/drop counters |

### Python Data Sources (`data_sources.py`)

The companion Python module provides data source classes that generate
frames matching the protocol:

| Class | Description |
|---|---|
| `SineSource` | Sine wave as U8 vector (amplitude, frequency, offset) |
| `CounterSource` | Incrementing byte counter (easy to verify) |
| `RandomSource` | Pseudo-random bytes (noise injection) |
| `ReplaySource` | Replay a fixed byte sequence in chunks |
| `CSVSource` | Read CSV column as U8 vector frames |

**Injection helpers**:
```python
from data_sources import CounterSource, SineSource, inject, inject_raw

# Inject 10 frames of incrementing bytes
src = CounterSource(src_id=1, length=64)
inject(system, src, count=10)

# Inject a single hand-crafted frame
inject_raw(system, src_id=5, payload=bytes([1,2,3,4]))

# Bridge to real hardware via UDP
from data_sources import send_udp
send_udp(SineSource(src_id=1), host='192.168.1.100', port=9000, count=100)
```

### End-to-End Example

```forth
\ 1. Create a receive buffer
0 1 64 BUFFER sensor

\ 2. Bind NIC source 1 to the buffer
sensor 1 PORT!

\ 3. Python side injects a CounterSource frame (bytes 0-63)
\    (via inject_frame or UDP)

\ 4. Receive and route
POLL .          \ prints 1 (source ID)

\ 5. Process with tile engine
sensor B.SUM .  \ prints 2016 (sum of 0+1+...+63)
sensor B.MIN .  \ prints 0
sensor B.MAX .  \ prints 63

\ 6. Run through a pipeline
3 PIPELINE data-pipe
: step-ingest  sensor 1 PORT!  POLL DROP ;
: step-process sensor B.SUM . ;
: step-report  ." done" CR ;
' step-ingest data-pipe P.ADD
' step-process data-pipe P.ADD
' step-report data-pipe P.ADD
data-pipe P.RUN
```

---

## 10. Relationship Between BIOS and OS

* BIOS Forth **never exits** — it is the bottom of the stack
* OS is a set of vocabularies layered on top
* UI screens are Forth words that emit UART escape sequences
* Kernel installation = defining Forth words that drive the tile engine
* Buffer creation = allocating data and writing a descriptor; alignment is a
  constructor-specific guarantee
* Scheduling = a Forth word that walks the pipeline DAG

If the OS faults:
* Trap handler drops to the BIOS Forth prompt
* All buffers, kernels, and pipeline state remain in RAM
* User can inspect with `DUMP`, `WORDS`, `@`, and tile ops
* Recovery = dropping vocabularies, not rebooting

---

## 11. Implementation Roadmap

See the **Roadmap to v1.0** section in Implementation Status above for
detailed phase descriptions and status.

Summary:
- **Phase 1**: Pipeline Engine (✅ v0.3)
- **Phase 2**: Storage & Persistence (✅ v0.4)
- **Phase 3**: Scheduler & Preemption (✅ v0.5)
- **Phase 4**: Interactive Screens (✅ v0.6)
- **Phase 5**: Data Ports (✅ v0.7)
- **Phase 6**: Advanced Kernels & Real-World Data (✅ v0.8)
- **Phase 7**: User Experience (✅ v0.9a–v0.9e, v1.0)
- **Phase 8**: Multicore (source surface qualified on one core; secondary
  dispatch, synchronization, and parallel speedup remain unimplemented)

---

## 12. Resulting Computer Identity

This machine is:

* not a PC
* not a workstation
* not an accelerator host

It is a **Kernel Computer**:

* where computation is installed as named, inspectable objects
* data is explored live through typed buffers, with tile alignment made
  explicit where the constructor actually guarantees it
* performance is visible in tile ops, cycle counts, and residency state
* the tile engine is the unquestioned center of gravity
* and the Forth console is always one fault away
