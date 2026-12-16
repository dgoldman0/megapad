<!-- SPDX-FileCopyrightText: 2025-2026 Daniel Goldman -->
<!-- SPDX-License-Identifier: CC-BY-4.0 -->
# Microcores: kernels, fetch traffic and QoS

Status: direction accepted on 2026-10-27; no kernel is implemented. This
note records why the microcores sit idle, the agreed way to give them work,
two places where the RTL and boot fell short of the design (the RTL's closed
on 2026-12-11), and ideas for keeping microcore memory traffic away from the
full cores. It schedules no work.
Akashic's side, the kernels it would run and where extra cores help Desk, is
Akashic's `docs/concurrency/microcore-kernels.md`.

## 1. Why the microcores sit idle

Each of the three clusters has four microcores that share a multiplier and
divider, one FP unit, one tile/MEX engine, CRC and SHA-2 state, a 1 KiB
scratchpad, a hardware barrier, and one bus port to the main arbiter
([architecture.md](architecture.md#micro-core-architecture),
`rtl/core/mp64_cluster.v`, [floating-point.md](floating-point.md) §8.7).
Nothing in KDOS, MegaPad's system modules or Akashic runs on them. Only ISA
tests, cluster tests and benchmarks do.

They cannot run today's BIOS Forth:

- **By design**, microcores drop the CDP1802-heritage features. The D, Q and T
  registers, the MEMALU family (which includes `STXI`), port I/O,
  `GLO`/`GHI`/`PLO`/`PHI` and `RET`/`DIS`/`MARK`/`SAV`/`SEQ`/`REQ` trap as
  `ILLEGAL_OP` ([architecture.md](architecture.md#micro-core-architecture)).
  Every EXT.DICT sub-op traps as well ([isa-reference.md](isa-reference.md)).
- **The BIOS uses those instructions on ordinary paths.** `compile_call`
  stores call bytes with `SEX`, `GLO` and `STXI`; `emit_char` uses `SEQ` and
  `REQ` as its UART-busy semaphore; FIND issues `DFIND` (`bios.asm`).
- **Boot gives microcores nothing to run on.** The emulator holds reduced
  cores at reset (`emulator/system.py`), and no code sets up their stacks.

The first two points are design. Microcores keep loads, stores, arithmetic,
branches, `CALL.L`/`RET.L` and the cluster units, so code that avoids the
dropped instructions can run on them. The last point is not design; section
3 covers it. Until 2026-12-11 the RTL microcore also had only 16 general
registers, where the BIOS loads R16, R17 and R19 on every core it starts;
section 3 records the change.

## 2. Direction: kernel words compiled for microcores

Microcores run kernels: small words written in a restricted Forth subset that
the BIOS JIT compiles into native code using only the instructions a
microcore keeps. Kernels are neither hand-written machine code nor general
Forth.

A kernel word:

- uses only an admitted kernel vocabulary, checked when the word is
  compiled. It has no dictionary access, no heap or `ALLOT`, no I/O and no
  `THROW`;
- reads and writes only buffers its caller provides. On the Akashic side
  this is the worker-job contract and its `PURE`, `SNAPSHOT-READ` and
  `EXCLUSIVE-BUFFER` classes;
- keeps its data stack in registers. The compiler assigns stack positions to
  registers and spills only into a small per-microcore area, so the kernel
  touches memory for its data alone;
- reports failure through a result code rather than an exception.

Launch, completion and the calling convention still need a design (section
6). They can use the cluster barrier, the mailbox or a scratchpad flag. The
mailbox reaches every core in the RTL as it does in the emulator: since
2026-11-11 each microcore has its IPI line and its external-flag line from
the mailbox, and sends, reads its status and acknowledges through the
mailbox's registers. A microcore has no CSR path to the mailbox, so each of
those is a bus access through its cluster's port.

## 3. Two gaps to close

- **Register count: 32** (decided 2026-10-27, built 2026-12-11).
  Microcores run the same ISA as full cores minus the 1802-heritage
  features, so they get all 32 registers, which the emulator already
  modelled. Thirty-two keeps one register model for kernel compilation and
  leaves room for register-held kernel stacks, so fewer spills compete for
  the cluster's bus port. The cost is 16 more 64-bit registers in each
  microcore, 1,024 flip-flops. The RTL microcore had 16 and ignored REX's
  extension bits, so an instruction naming R17 used R1. It now has 32 and
  takes the bits from `rex_bits`, the function the full core uses too, in
  every register field: INC, DEC, MEM, IMM, ALU, SEP, SEX, MULDIV, CALL.L,
  CRC, SHA-2 and EXT.FP, whose T byte names Rt in five bits. The shared
  length decoder now gives a REX body its unprefixed length; before, REX +
  LDI took the ten-byte EXT.IMM64 length on both cores.
  `rtl/sim/gen_micro_rex_program.py` assembles two R16-R31 programs and
  records the emulator microcore's final state; `tb_cpu_micro.v` and
  `tb_cluster.v` run them on the RTL and compare every register, FLAGS, the
  selectors, FPCSR and memory, and `tests/test_microcore_rex_program.py`
  holds the native and Python emulator to the same files.
- **Stacks and entry.** Boot leaves microcores halted with no stack. The
  kernel runtime must give each microcore a spill area and an entry
  convention before any kernel runs. The original microcore notes leaned the
  same way: each microcore owns its own stack region
  ([IDEAS-scratchpad.md](IDEAS-scratchpad.md) §1, Open Questions).

## 4. Fetch traffic and QoS

A microcore has no instruction cache. It fetches each instruction byte
through its cluster's arbiter into an 11-byte instruction buffer
(`rtl/core/mp64_cpu_micro.v`). Busy microcores therefore take main-bus time
from the full cores, including core 0, which runs Desk.

The design's answer stands: two-level QoS, with hard QoS at the main arbiter
and equal peers inside each cluster
([IDEAS-scratchpad.md](IDEAS-scratchpad.md) §1, Two-Level QoS). The ideas
below cut the traffic at its source so that QoS limits rarely bind. They do
not replace QoS or change what a microcore is.

Two parts of that design are missing today:

- `rtl/bus/mp64_bus.v` implements weighted round-robin with a weight of 1 to
  255 per port and a bandwidth limit per port for each 65,536-cycle epoch.
  The SoC ties the QoS CSR sideband off (`qos_csr_wen` is `1'b0` in
  `mp64_soc.v`), so every port keeps its reset weight of 1 and no limit.
  The CSR table in [architecture.md](architecture.md) records the same gap.
  Wiring the sideband restores the designed hard QoS.
- The original design gave each cluster a shared 1–2 KiB instruction cache.
  `mp64_cluster.v` was built without it.

Ideas, cheapest first:

1. **Run kernels from the cluster scratchpad.** The cluster already serves
   scratchpad addresses internally in one cycle and never sends them to its
   main-bus port (scratchpad address detection in `mp64_cluster.v`). A kernel
   copied there costs the main bus nothing to fetch. The scratchpad holds
   1 KiB, shared with data, so this suits small kernels. Check first that
   fetching code from it works: the RTL moves whole qwords to and from the
   scratchpad, Python microcores use byte access, and the byte scratchpad
   words are not yet qualified across backends
   ([memory-management.md](memory-management.md)).
2. **Fetch a 64-bit word at a time.** Today every instruction byte is its own
   request. A one-word fetch buffer per microcore, not a cache, would cut fetch
   requests several-fold.
3. **Build the shared cluster instruction cache the design called for.** It
   serves kernels larger than the scratchpad. The four microcores of a cluster
   usually run the same kernel, so one copy serves all of them.
4. **Keep kernel stacks in registers** (section 2), which leaves memory
   traffic to the data a kernel processes.
5. **Move bulk data through the tile engine.** Each cluster has its own
   512-bit tile memory port, separate from its main-bus port.
6. **Schedule around the interactive core.** Background kernels run while
   core 0 waits for input, and they check a pause flag between blocks that
   core 0 sets when it starts a frame. This is a software rule on top of QoS,
   not a replacement for it.

## 5. Uses

Akashic's candidate consumers are audio processing, hashing, search,
simulation and analysis, and plot math. Akashic's
`docs/concurrency/microcore-kernels.md` describes them and the rule that a
shared kernel facility waits for independent consumers to prove a common
contract.

## 6. Open questions

- The kernel vocabulary, and how the compiler checks a word against it.
- Launch and completion: barrier, mailbox or scratchpad flag. The mailbox
  now reaches microcores in the RTL.
- Whether microcores can fetch from the scratchpad on every backend (idea 1).
- Which fetch ideas to build, and in what order, once a first kernel is
  measured.
- Wiring the QoS sideband, and the default weights and limits for cluster
  ports.
