<!-- SPDX-FileCopyrightText: 2025-2026 Daniel Goldman -->
<!-- SPDX-License-Identifier: CC-BY-4.0 -->
# Megapad-64 Tools Reference

This document covers the five main host-side tools that make up the
Megapad-64 development environment:

1. **CLI & Debug Monitor** (`cli.py`) — boot, run, and inspect the system
2. **Assembler** (`asm.py`) — translate assembly source to machine code
3. **Disk Utility** (`diskutil.py`) — create and manage MP64FS disk images
4. **Test Suite** (`test_megapad64.py`, `test_system.py`) — verify everything works
5. **C++ Accelerator** (`emulator/accel/`) — optional multi-source execution kernel

The core tools are pure Python 3 with no external dependencies.
The optional C++ accelerator requires CPython 3.12 and pybind11.

---

## CLI & Debug Monitor

`cli.py` is the main entry point for running the Megapad-64 emulator.
It boots the system, provides a raw console connection to the BIOS/KDOS
REPL, and includes a full interactive debug monitor.

### Command-Line Flags

```bash
python cli.py [flags]
```

| Flag | Argument | Default | Description |
|------|----------|---------|-------------|
| `--bios` | FILE | — | BIOS binary (`.rom`) or assembly (`.asm`) to boot. Enters console mode. |
| `--forth` | FILE | — | Forth source file to inject via UART after BIOS boot. Repeatable. |
| `--storage` | FILE | — | MP64FS disk image to attach to the storage controller. |
| `--load` | FILE[@ADDR] | — | Load a raw binary into memory at ADDR (default 0). Repeatable. |
| `--assemble` | SRC OUT | — | Assemble SRC to OUT.rom and exit. No emulator started. |
| `--run` | — | off | Auto-boot and run after loading (non-BIOS mode). |
| `--ram` | KiB | 1024 | RAM size in kibibytes. |
| `--listing` / `-l` | — | off | Print assembler listing to stdout (assemble-only mode). |
| `--nic` | PORT | — | Enable NIC device with UDP passthrough on PORT. |
| `--nic-peer` | PORT | NIC+1 | UDP peer port for NIC communication. |
| `--nic-tap` | IFNAME | mp64tap0 | Wire NIC to a Linux TAP device for real L2 networking. Requires a pre-created TAP interface (see below). |
| `--cores` | N | 1 | Number of CPU cores (1–4 for multicore SoC). |
| `--clusters` | N | 0 | Number of four-microcore clusters (0–3). |
| `--lanes` | auto, 1, 2, or 4 | auto | Fixed host execution width. Automatic selection uses guest topology and process CPU affinity. |
| `--extmem` | MiB | 128 | External memory size in mebibytes. |
| `--headless` | — | off | Headless mode — no curses display, enables TCP terminal server on port 6464. |
| `--connect` | HOST:PORT | — | Connect a remote terminal to a headless instance. |

### Boot Modes

**BIOS + disk mode** (recommended) — use `--bios` + `--storage`:

```bash
python cli.py --bios bios.asm --storage sample.img
```

The assembler builds the BIOS, the CPU boots from address 0, detects the
disk, reads the MP64FS directory, and loads the first Forth-type file
(typically the `kdos.f` core) into Bank 0.  KDOS runs standard autoexec,
which enters XMEM userland, loads `networking.f`, configures the network,
and loads `tools.f`.  You land in the KDOS REPL with filesystem and network
support.  Press **Ctrl+]** to escape to the debug monitor.

**BIOS + UART injection** (development) — use `--bios` + `--forth`:

```bash
python cli.py --bios bios.asm --forth kdos.f
```

The `--forth` files are injected line-by-line through the UART after
BIOS boot.  With only `kdos.f`, this is a core-only environment: there is
no filesystem, autoexec, or networking module.  It is useful for testing
core source changes without rebuilding the disk image.

> **Don't combine `--forth kdos.f` with `--storage`** — the BIOS will
> auto-load KDOS from the disk, and `--forth` would load it again.

**Non-BIOS mode** — use `--load` and optionally `--run`:

```bash
python cli.py --load myprogram.rom@0x0 --run
```

Loads a raw binary and starts execution.  Without `--run`, you get the
debug monitor immediately.

**Assemble-only mode** — use `--assemble`:

```bash
python cli.py --assemble myprogram.asm myprogram.rom
```

Assembles the source file, writes the binary, prints the byte count, and
exits.  No emulator is started.

Add `-l` for a listing that interleaves addresses, hex bytes, and source:

```bash
python cli.py --assemble myprogram.asm myprogram.rom -l
```

### Debug Monitor

The debug monitor is an interactive prompt (`MP64>`) for inspecting and
controlling the emulated machine.  In BIOS mode, reach it with **Ctrl+]**.
In non-BIOS mode, it's the default interface.

#### Execution Control

| Command | Syntax | Description |
|---------|--------|-------------|
| `boot` | `boot [addr]` | Reset CPU and set PC to *addr* (default 0) |
| `reset` | `reset` | Hard reset the CPU |
| `step` | `step [n]` | Step *n* instructions (default 1). Shows disassembly per step. |
| `run` | `run [max]` | Run until halt, idle, or breakpoint. Default limit: 1,000,000 steps. |
| `continue` | `continue` | Alias for `run` |
| `console` | `console` | Return to BIOS console mode (Ctrl+] to come back) |

#### Breakpoints

| Command | Syntax | Description |
|---------|--------|-------------|
| `bp` | `bp [addr]` | Set a breakpoint at *addr*, or list all breakpoints |
| `bpd` | `bpd [addr]` | Delete breakpoint at *addr*, or clear all breakpoints |

#### Inspection

| Command | Syntax | Description |
|---------|--------|-------------|
| `regs` | `regs` | Show all CPU registers (R0–R15, PC, SP, flags, cycles) |
| `flags` | `flags` | Detailed flag display (Z, C, N, V, P, G, I, S, D, Q, T) |
| `dump` | `dump [addr] [len]` | Hex + ASCII memory dump (default: 128 bytes) |
| `disasm` | `disasm [addr] [n]` | Disassemble *n* instructions (default: 16 from PC). Current PC marked with `>>>`. |
| `cycles` | `cycles` | Show total CPU cycle count |
| `status` | `status` | Full system status dump (CPU + all devices) |
| `devices` | `devices` | List all MMIO devices with base address and size |

#### Memory & Register Modification

| Command | Syntax | Description |
|---------|--------|-------------|
| `setreg` | `setreg <reg> <value>` | Set a register (R0–R15, PC, SP) to a value |
| `setmem` | `setmem <addr> <bytes...>` | Write bytes to memory |
| `setmem` | `setmem <addr> "string"` | Write a string to memory |

#### Loading & Assembly

| Command | Syntax | Description |
|---------|--------|-------------|
| `load` | `load <file> [addr]` | Load a binary file into memory |
| `asm` | `asm <file> [addr]` | Assemble a `.asm` file and load the result |
| `asm` | `asm -e "code" [addr]` | Assemble inline code (`;` separates lines) |

#### Device Interaction

| Command | Syntax | Description |
|---------|--------|-------------|
| `send` | `send <text>` | Send text + newline to UART RX (simulates keyboard input) |
| `uart` | `uart` | Show UART buffer status (TX/RX counts, control register) |
| `storage` | `storage <sub>` | Storage subcommands: attach, create, detach, info, flush |
| `nic` | `nic <sub>` | NIC subcommands: show, inject, send, reset |
| `ramsize` | `ramsize [KiB]` | Show or change RAM size |

#### Exiting

| Command | Description |
|---------|-------------|
| `quit` / `exit` / `q` | Exit the monitor and emulator |

### Address Parsing

All commands that accept addresses understand:
- **Hexadecimal**: `0xFF00`, `0x100`
- **Decimal**: `256`, `1024`
- **Register names**: `r0`–`r15`, `pc`, `sp`

---

## Assembler

The assembler (`asm.py`) translates Megapad-64 assembly source into raw
machine code.  It's a classic **two-pass assembler** — pass 1 collects
labels and computes sizes, pass 2 emits bytes with resolved addresses.

### Usage

From the command line:

```bash
python cli.py --assemble source.asm output.rom
```

From the debug monitor:

```
MP64> asm source.asm 0x0
MP64> asm -e "ldi r1, 42; halt" 0x0
```

In inline mode (`-e`), semicolons separate lines.

### Directives

| Directive | Syntax | Description |
|-----------|--------|-------------|
| `.org` | `.org <address>` | Set the program counter. Pads with zeros to reach the address. |
| `.db` | `.db val, val, ...` | Emit 8-bit bytes (comma-separated) |
| `.dw` | `.dw val, val, ...` | Emit 16-bit words (little-endian) |
| `.dd` | `.dd val, val, ...` | Emit 32-bit doublewords (little-endian) |
| `.dq` | `.dq val, val, ...` | Emit 64-bit quadwords (little-endian). Supports label references. |
| `.ascii` | `.ascii "string"` | Emit raw string bytes (no null terminator) |
| `.asciiz` | `.asciiz "string"` | Emit string bytes + null terminator |

### String Escapes

`.ascii` and `.asciiz` support these escape sequences:

| Escape | Meaning |
|--------|---------|
| `\n` | Newline (0x0A) |
| `\r` | Carriage return (0x0D) |
| `\t` | Tab (0x09) |
| `\0` | Null (0x00) |
| `\\` | Literal backslash |
| `\"` | Literal double-quote |
| `\xHH` | Arbitrary hex byte |

### Labels

Labels are identifiers followed by a colon.  They record the current
program counter for use as branch targets or data references.

```asm
start:          ; define label "start" at current PC
    ldi r1, 0
    inc r1
    breq done   ; branch to "done" if zero
    lbr start   ; long branch back to "start"
done:
    halt
```

### Comments

Everything from `;` to end-of-line is a comment (respects quoted strings):

```asm
    ldi r1, 42    ; load the answer
    .ascii "hello; world"  ; semicolons in strings are preserved
```

### SKIP Pseudo-Instruction

`SKIP` is a conditional skip-next-instruction that emits 2 bytes (an EXT
prefix + a short branch with condition code).  It's useful for branchless
conditionals:

```asm
    cmpi r1, 10
    SKIPNE          ; skip next instruction if not equal
    ldi r2, 0xFF   ; this only executes when r1 == 10
    ; continues here either way
```

All standard condition codes work: `EQ`, `NE`, `CS`, `CC`, `MI`, `PL`,
`VS`, `VC`, `GT`, `LE`, `BQ`, `BNQ`, `SAT`, `EF`.  The unconditional
`SKIP` always skips.

### Supported Instructions

The assembler supports all 16 instruction families of the Megapad-64 ISA.
See the ISA Reference for the full instruction list.

| Family | Examples |
|--------|----------|
| SYS | `NOP`, `HALT`, `RET`, `RTI`, `CALL.L`, `TRAP`, `EI`, `DI` |
| INC/DEC | `INC R3`, `DEC R7` |
| BR/LBR | `BREQ label`, `LBRNE label`, `BR label` |
| MEM | `LDN R1`, `STR R2`, `LD.B R3, R4`, `ST.W R5, R6` |
| IMM | `LDI R1, 42`, `LDI64 R2, 0x123456789`, `ADDI R3, 10` |
| ALU | `ADD R1, R2`, `SUB R3, R4`, `CMP R5, R6`, `MOV R7, R8` |
| MULDIV | `MUL R1, R2`, `DIV R3, R4`, `UMOD R5, R6` |
| I/O | `OUT1 R1`, `INP3 R2` |
| CSR | `CSRR R1, 0x14`, `CSRW 0x15, R2` |
| MEX | `T.ADD`, `T.DOT`, `T.SUM`, `T.ZERO`, `T.TRANS`, `T.AMAC`, `T.ACC.TRY`, `T.ACC.CLEAR`, `T.ACC.LOAD`, `T.ACC.STORE`, `T.ACC.RELEASE` |
| EXT | `LDI64` (via prefix), `SKIP` conditions |

Full-TACC assembly keeps ownership and waiting visible:

```asm
    t.acc.try              ; nonblocking; inspect TACC_STATUS.MINE
    csrr r1, 0x1D          ; TACC_STATUS
    t.acc.clear            ; latch TMODE and initialize the owned bank
    t.amac                 ; TSRC0 × TSRC1, widened lane-wise into TACC
    t.acc.store            ; canonical 256-byte image to TDST
    t.acc.release          ; zeroize and relinquish ownership
```

`t.amac r7` selects scalar broadcast from the low active element of R7, and
`t.amac inplace` uses TDST and TSRC0 as its sources. The lifecycle spellings
have no implicit wait or scheduler policy.

### How Two-Pass Assembly Works

**Pass 1 — Label Collection:**
1. Strip comments from each line
2. Record label addresses in a symbol table
3. Compute instruction sizes (each mnemonic has a known byte count)
4. Process directives (`.org` adjusts PC, `.db`/`.dw`/etc. advance by data size)

**Pass 2 — Byte Emission:**
1. Iterate lines again, emitting machine code bytes
2. Resolve label references in branch targets and immediates
3. Compute relative branch offsets from current PC
4. Range-check offsets (8-bit for `BR`, 16-bit for `LBR`)

---

## Disk Utility

`diskutil.py` creates and manages **MP64FS** disk images from 15 through
65536 sectors.  Every image uses marker 1 with capacity-derived bitmap,
directory, and data geometry.  See the Filesystem Specification for the
on-disk format.

### Command-Line Subcommands

```bash
python diskutil.py <subcommand> [args]
```

| Subcommand | Syntax | Description |
|------------|--------|-------------|
| `format` | `format [-o FILE] [--sectors N]` | Create a blank formatted image; defaults to 2048 sectors |
| `inject` | `inject <image> <file> [--type TYPE]` | Add a host file to the disk image |
| `ls` | `ls <image>` | List all entries (name, size, type, parent, flags) |
| `cat` | `cat <image> <name>` | Read a root file and write it to stdout |
| `rm` | `rm <image> <name> [--path PATH]` | Remove a file from the selected directory |
| `mkdir` | `mkdir <image> <name> [--path PATH]` | Create a subdirectory under the selected path |
| `check` | `check <image>` | Verify stored content CRCs |
| `compact` | `compact <image>` | Rewrite files into one contiguous extent each |
| `info` | `info <image>` | Show filesystem info (superblock, free space) |
| `sample` | `sample [-o FILE]` | Build the standard sample image with all content |

### File Type Flags

Use `--type` with the `inject` subcommand:

| Type Name | Code | Description |
|-----------|------|-------------|
| `raw` | 1 | Raw binary data |
| `text` | 2 | Plain text |
| `forth` | 3 | Forth source (loadable with `LOAD` in KDOS) |
| `doc` | 4 | Documentation topic (browsable with `DOC`) |
| `data` | 5 | Structured application data |
| `tutorial` | 6 | Tutorial/lesson (walkable with `TUTORIAL`) |
| `bundle` | 7 | Pipeline bundle (loadable with `BUNDLE-LOAD`) |

### Example Workflows

**Create a custom disk image:**

```bash
# Create an empty formatted image
python diskutil.py format -o myimage.img --sectors 65536

# Add the KDOS source (BIOS auto-boots the first Forth-type file)
python diskutil.py inject myimage.img kdos.f --type forth

# Add a documentation file
python diskutil.py inject myimage.img mydoc.txt --type doc

# Create a directory and add a file beneath it
python diskutil.py mkdir myimage.img tools
python diskutil.py inject myimage.img helper.f --type forth --path /tools

# Verify
python diskutil.py ls myimage.img
```

**Build the standard sample image:**

```bash
python diskutil.py sample
# Creates sample.img with:
#   kdos.f,
#   10 documentation topics,
#   5 tutorials,
#   demo-data file,
#   demo-bundle (pipeline bundle)
```

### Python API

The `MP64FS` class can be used programmatically:

```python
from diskutil import FTYPE_FORTH, MP64FS

fs = MP64FS()
fs.format()
fs.inject_file("hello.f", b': greet ." Hello!" CR ;\n', ftype=FTYPE_FORTH)

for entry in fs.list_files():
    print(entry.name, entry.used_bytes, 'bytes')

content = fs.read_file("hello.f")
fs.delete_file("hello.f")
fs.save("myimage.img")
```

### The Sample Image Contents

`build_sample_image()` populates the image with 22 files:

| File | Type | Description |
|------|------|-------------|
| `kdos.f` | Forth | Packed Bank 0 KDOS core (loaded first by the BIOS) |
| `networking.f` | Forth | Packed userland Ethernet-to-TLS stack, sockets, and data-port transport |
| `getting-started` | Doc | Introduction and first steps |
| `buffers` | Doc | Buffer subsystem guide |
| `kernels` | Doc | Kernel registry guide |
| `pipelines` | Doc | Pipeline guide |
| `data-ports` | Doc | Data ingestion guide |
| `scheduler` | Doc | Task scheduler guide |
| `screens` | Doc | Interactive TUI guide (9 screens) |
| `storage` | Doc | MP64FS & storage guide |
| `tile-engine` | Doc | Seven-engine tile/TACC topology, lifecycle, explicit waiting, and multi-step kernels |
| `reference` | Doc | Quick reference card (with DESCRIBE) |
| `hello-world` | Tutorial | First Forth program |
| `first-kernel` | Tutorial | Creating a kernel |
| `build-pipeline` | Tutorial | Building a pipeline |
| `data-ingest` | Tutorial | Setting up data ports |
| `custom-kernel` | Tutorial | Writing custom kernels |
| `demo-data` | Data | 256-byte test data file |
| `demo-bundle` | Bundle | Demo pipeline bundle (load with `BUNDLE-LOAD`) |
| `autoexec.f` | Forth | Enters userland, loads networking, configures the link, then loads `tools.f` |
| `graphics.f` | Forth | Framebuffer / tile-engine graphics module, available for explicit loading |
| `tools.f` | Forth | Network tools: HTTP/HTTPS/FTP/Gopher client, provisional non-interoperable FTPS helper, DNS-LOOKUP |

---

## Test Suite

The project has a broad test suite across host, guest, RTL, and live-network
layers. Numeric counts in this older inventory are a snapshot rather than a
current qualification claim; collect the selected tests or inspect their
source before citing totals. Heavyweight, worker-spawning, multicore capstone,
and live/TAP runs remain approval-gated by `AGENTS.md`.

### Test Files

| File | What It Covers |
|------|----------------|
| `test_megapad64.py` | CPU instruction set and integration programs |
| `test_system.py` | Devices, BIOS/KDOS, filesystem, multicore, crypto, networking, privilege, framebuffer, external memory, and userland |
| `test_kdos_signatures.py` | KDOS's ASN.1/DER and X.509 parsers, RSA and ECDSA signatures, and TLS certificate checks, on the system test's networking snapshot |
| `test_kdos_trust.py` | MPTA trust bundles, global and scoped anchors, path building, and captured public chains |
| `test_kdos_tls_client.py` | The TLS 1.3 client: ALPN offers and selection, ClientHello and ServerHello, key schedule, Finished, handshake states, and the exporter |
| `test_networking.py` | NIC backends and deterministic network integration |
| `test_live_net.py` | Approval-gated TAP/internet journeys |
| `test_tacc_isa.py` | Locked encodings, ownership, formats, arithmetic, image, and fault oracle |
| `test_full_core_tile_engine.py` | Four private full-core engines and three cluster-shared domains |
| `test_tacc_cycle_api.py` | Exact lifecycle, arithmetic, transfer, cancellation, and counter timing |
| `test_tile_engine_memory_arbitration.py` | Seven-source memory-port and shared image-stage arbitration |
| `test_native_tacc_external_phy.py` | Native 64-bit external-PHY serialization and fault semantics |
| `test_timed_tacc_external_phy.py` | Strict-cycle external response, timeout, reset, and recovery behavior |
| `test_tacc_contention.py` | Approval-gated exact 1/2/4-worker contention comparison |

### Test Classes in `test_system.py`

| Class | Coverage Area |
|-------|--------------|
| `TestUART` | UART TX callback, RX inject, TX drain |
| `TestTimer` | Timer tick counting |
| `TestStorage` | Disk image create, read/write sectors, no-image handling |
| `TestDeviceBus` | MMIO routing to UART and SystemInfo devices |
| `TestNIC` | NIC: MAC, frame inject/recv, DMA, reset, counters, MTU |
| `TestSystemMMIO` | CPU-level MMIO: UART TX, SystemInfo read, RAM passthrough |
| `TestBIOS` | All BIOS Forth words — arithmetic, stack, comparisons, memory, control flow, strings, variables, constants, colon definitions, I/O, timer, return stack, loops, CREATE/DOES>, EVALUATE, and more |
| `TestMulticore` | Multicore: core ID, IPI send/recv, mailbox, spinlock, wake |
| `TestAssemblerBranchRange` | Assembler branch range validation, SKIP instruction |
| `TestKDOS` | KDOS: buffers, kernels, pipelines, tasks, data ports, NIC ingestion, documentation browser, scheduler, tile engine, advanced kernels, TUI screens, filesystem commands, benchmarking |
| `TestKDOSAllocator` | ALLOCATE, FREE, RESIZE, heap management |
| `TestKDOSExceptions` | CATCH, THROW, nested catch, rethrow |
| `TestKDOSCRC` | CRC-BUF, CRC32-BUF, CRC32C-BUF, CRC64-BUF |
| `TestKDOSDiagnostics` | `DIAG`, `.CRC-DIAG`, `.BIST-STATUS`, `.TILE-DIAG`, `.ICACHE`, `.PERF`, CRC ownership cleanup |
| `TestKDOSAES` | AES-ENCRYPT, AES-DECRYPT, .AES-STATUS |
| `TestKDOSSHA3Checkpoint2` | Checked SHA3-256/512, SHAKE128/256, SHAKE-READ/SHAKE-STREAM, status propagation |
| `TestKDOSCrypto` | HASH, HMAC, ENCRYPT, DECRYPT, VERIFY |
| `TestDiskUtil` | `diskutil.py`: format, inject, read, list, delete, sample image builder |
| `TestBIOSHardening` | FSLOAD edge cases (multi-sector, colon defs, dot-quote, nested evaluate, empty, comments-only, long line), error line context, stack underflow detection, EVALUATE depth limit, dictionary-full guard |
| `TestKDOSHardening` | SCREENS TUI renders (all 9 screens), header/footer verification, disk-only boot end-to-end tests |
| `TestKDOSFilesystem` | End-to-end KDOS FS: FORMAT, MKFILE, DIR, CATALOG, CAT, RMFILE, RENAME, FWRITE/FREAD, FS-FREE, SAVE-BUFFER, DOC/DESCRIBE/TOPICS/LESSONS |
| `TestKDOSFileCrypto` | FENCRYPT, FDECRYPT, FS-KEY!, ENCRYPTED? |
| `TestPipelineBundles` | Pipeline bundle serialization, BUNDLE-SAVE, BUNDLE-LOAD, round-trip |
| `TestKDOSMulticore` | KDOS multicore: CORE-RUN, CORE-WAIT, BARRIER, LOCK/UNLOCK, P.RUN-PAR, CORES |
| `TestKDOSNetStack` | Full network stack: Ethernet, ARP, IPv4, ICMP, UDP, DHCP, DNS, TCP (32 tests) |
| `TestSQuote` | S" string word tests |
| `TestKDOSTRNG` | RANDOM, RANDOM8, SEED-RNG, RANDOM32, RANDOM16, RAND-RANGE |
| `TestKDOSHKDF` | HKDF-Extract, HKDF-Expand, SHA-3 HMAC key derivation |
| `TestKDOSTLSRecord` | TLS 1.3 record layer: content type, length, AES-GCM encrypt/decrypt |
| `TestKDOSTLSCredentials` | Lower-owned server credentials, opaque handles, signer lifecycle, cancellation, and cleanup |
| `TestKDOSTLSServerClientHello` | Full-width raw and exact-child ClientHello admission, real TCP/TLSPlaintext reassembly, complete ACK-paced attached server-flight emission, exact-child protected ingress/EOF cleanup, bounded rejected 0-RTT, client-Finished authentication/publication, independent-oracle composition, and rollback |
| `TestKDOSTLSAppData` | TLS 1.3 application data: TLS-SEND, TLS-RECV, TLS-CLOSE |
| `TestKDOSSocket` | TCP listen/accept, TLS client sockets, exact ownership/close, and fail-closed TLS-listener coverage |
| `TestFieldALU` | Field ALU: FADD–FPOW, MUL_RAW, edge cases, X25519 compatibility |
| `TestFieldALUSecp256k1` | Field ALU with secp256k1 prime |
| `TestFieldALUP256` | Field ALU with P-256 prime |
| `TestFieldALUCustom` | Field ALU custom modulus operations |
| `TestFieldALUNewModes` | Field ALU advanced modes (MONTMUL, MONTRED, etc.) |
| `TestFieldALUCrossPrime` | Field ALU cross-prime correctness checks |
| `TestNTT` | NTT engine: forward/inverse round-trip, pointwise ops, both moduli |
| `TestMLKEM` | ML-KEM-512: KeyGen, Encaps, Decaps, known-answer vectors |
| `TestPQExchange` | Hybrid PQ exchange: X25519 + ML-KEM + HKDF derivation |
| `TestNetHardening` | Network hardening: truncated headers, bad checksums, floods, stress |
| `TestPrivilege` | Privilege levels: user-mode traps, supervisor MMIO access |
| `TestMPU` | Memory protection unit: region config, access checks |
| `TestClusterMPU` | Cluster-level MPU: per-core isolation |
| `TestAppLoad` | Application loading: ELF-like binary load + relocate |
| `TestKDOSComparison` | Extended Forth comparison words |
| `TestKDOSLoadBuffer` | LOAD-BUFFER multi-sector Forth source loading |
| `TestKDOSSocketReady` | Socket readiness polling |
| `TestKDOSRing` | Ring buffer data structure |
| `TestKDOSHashTable` | Hash table: insert, lookup, delete, rehash |
| `TestKDOSFramebuffer` | Framebuffer MMIO: pixel write, scroll, clear |
| `TestKDOSModuleSystem` | Module loading: `LOAD`, `PROVIDED`, `MODULE?`, `REQUIRE`, `MODULES`, relative paths, stack contracts, and rollback |
| `TestKDOSDynamicModuleRegistry` | Dynamic exact-ID registry: growth beyond the former boundary, long shared-prefix IDs, cycles, allocation failure, XMEM reset, and no-XMEM operation |
| `TestKDOSGraphicsModule` | Graphics module: sprites, tiles, palette |
| `TestHeadlessDisplay` | Headless display: TCP terminal server mode |
| `TestPortSend` | Data port send/recv, cross-task communication |
| `TestKDOSFP16` | FP16/bfloat16 tile arithmetic |
| `TestKDOSAutoexec` | autoexec.f boot chain (userland networking, link configuration, and tools) |
| `TestKDOSExtMem` | External memory: alloc, read/write, userland dictionary |
| `TestToolsModule` | tools.f: HTTP, HTTPS, FTP, Gopher, DNS-LOOKUP |
| `TestKDOSUserland` | Userland memory isolation: per-process dictionary, HERE/ALLOT |

### Networking Test Classes

| File | Class | Coverage Area |
|------|-------|---------------|
| `test_networking.py` | `TestNICBackends` | Backend lifecycle, loopback/UDP/TAP roundtrip, and graceful shutdown |
| `test_networking.py` | `TestBackwardCompat` | Default NIC, inject/drain, and legacy passthrough |
| `test_live_net.py` | `TestLiveBIOS` | NET status and MAC access over a real TAP device |
| `test_live_net.py` | `TestLiveARP` | Gateway resolution, ARP table, and request handling |
| `test_live_net.py` | `TestLiveICMP` | Outbound and inbound ping journeys |
| `test_live_net.py` | `TestLiveUDP` | UDP send/receive through the host |
| `test_live_net.py` | `TestLiveIntegration` | Link initialization, status, and backend statistics |
| `test_live_net.py` | `TestLiveHardening` | TAP noise, runt/flood handling, and composed traffic |
| `test_live_net.py` | `TestLiveEndToEnd` | Gateway, DNS, SCROLL, and outbound TLS-client journeys |
| `test_live_net.py` | `TestLiveTAPBackend` | TAP backend lifecycle and frame transmission |

### Running Tests

```bash
# Optional C++ accelerator
make accel                                                 # build C++ extension
make test                                                  # full suite, background
make test-status                                           # check progress

# Run a specific test class
make test-one K=TestKDOS

# Run a specific test
make test-one K=test_buffer_create
```

Full-TACC development uses the isolated sequential runner:

```bash
MP64_RUNTIME_NAMESPACE=megapad-full-tacc \
  make test-sequential TEST_PATH=tests/test_tacc_cycle_api.py
```

`tests/test_tacc_contention.py` and the reduced-core TACC gate construct
native worker-backed systems. Obtain resource approval and run each by itself;
do not overlap either with another test suite.

### Accelerated and Focused Tests

The optional C++ accelerator reimplements the CPU step loop in pybind11.
`emulator/system.py` imports it automatically when the shared library is present;
otherwise it falls back to pure Python. The Makefile's current foreground
qualification path is sequential.

```bash
python -m venv .venv && .venv/bin/pip install pybind11 pytest
make accel                   # build the C++ extension
make test-sequential TEST_PATH=tests/test_system.py K=TestKDOSTLSServerClientHello
make test-one K=test_name     # isolated monitored selection
make test-quick               # small BIOS/CPU smoke
make test                     # broad sequential background suite
make bench                    # raw CPU speed comparison
```

Every test target builds the accelerator first, and that step copies its
3 MB library into place even when nothing has changed. Pytest's cache plugin
rewrote a 1.1 MB file of test IDs on each run as well. Runs through
fantasy-engine's test tool (`python3 -m fantasy_engine.testing`) build the
accelerator once per run and turn the cache off, which brings one test file's
run from about 4.5 MB of writes to about 0.2 MB. Proposed: the `accel` target
writes nothing when the library is current, which removes the remaining copy
from every test target.

Obtain approval before worker-spawning, unusually large-budget,
greater-than-4-GiB, or broad resource-heavy runs. Never overlap test suites.
Live TAP/internet qualification uses `make test-net` and is not ordinary unit
evidence.

### Test Infrastructure

The test files include several helper functions:

| Helper | Description |
|--------|-------------|
| `make_cpu()` | Create a fresh `MegaPad64` CPU instance |
| `capture_output()` | Attach an output capture callback to the UART; returns a byte list |
| `bytes_to_str()` | Convert a captured byte buffer to a printable string |
| `_next_line_chunk()` | Return bytes up to next newline for line-at-a-time UART injection |

**KDOS snapshot caching:** The `TestKDOS` class uses pickle-based
snapshots (`.kdos_snapshot_*.pkl`) to avoid re-loading the entire KDOS
Forth source for every test method.  The first test in the class pays
the boot cost; subsequent tests restore from the cached snapshot.

---

## Project File Summary

| File | Purpose |
|------|---------|
| `emulator/megapad64.py` | CPU and tile-engine emulator |
| `emulator/accel/` | Optional multi-source pybind11 execution kernel |
| `emulator/accel_wrapper.py` | Drop-in wrapper for the C++ CPU core |
| `emulator/system.py` | SoC/device/memory integration and batched execution |
| `cli.py` | Boot modes, debug monitor, and headless terminal server |
| `asm.py` | Two-pass assembler and listing output |
| `emulator/devices.py` | MMIO device models and accelerator facades |
| `nic_backends.py` | Loopback, UDP-tunnel, and Linux TAP backends |
| `data_sources.py` | Simulated network data sources |
| `diskutil.py` | MP64FS image utility |
| `bios.asm` | Forth BIOS source (`make bios.rom` builds the untracked binary image) |
| `kdos.f` | Bank 0 KDOS core |
| `networking.f` | Loadable Ethernet-through-TLS and socket module |
| `tools.f` / `graphics.f` | Optional network-tool and graphics modules |
| `autoexec.f` | Userland/network/module boot chain |
| `tests/` | Host, guest, integration, resource-gated, and live-network tests |
| `setup_accel.py` / `bench_accel.py` | Accelerator build and benchmark drivers |
| `Makefile` | Current build, sequential test, monitoring, sanitizer, and live-network targets |
| `tests/conftest.py` | Shared fixtures, snapshot caching, and live status |
