<!-- SPDX-FileCopyrightText: 2025-2026 Daniel Goldman -->
<!-- SPDX-License-Identifier: CC-BY-4.0 -->
# Native semantic execution

Native acceleration was developed on `simulator-runtime`, starting from
rich-terminal vertical `c10058b`. It is independent of the MP64 emulator's
C++/DBT extension. The Python semantic dispatcher remains the correctness
reference and owns operations outside each admitted native interval.

**Current checkpoint — November 10, 2026:** each native operation is now
written once and compiled for a general and a direct path
([`simulator/accel/API.md`](../simulator/accel/API.md) describes both). The
general path is the engine as it was. The direct path uses only what a run
has already proved: stack cells inside the page last qualified for each
stack, ordinary scalars inside the hot page, return cells the run typed
itself, and call sites already bound. It holds the instruction pointer, both
stack pointers and the step count in host registers. It declines whatever it
cannot prove, with nothing done, and the general path then performs that
operation. Guest work, step counts and exit boundaries are unchanged, so
this helps only the simulator.

`bench_native_dispatch.py`'s eleven kernels run 1.9 to 6.2 times faster with
the same steps and results: arithmetic 2.26 to 0.58 ms, calls in a counted
loop 3.63 to 0.61 ms, `EXECUTE` 4.05 to 0.69 ms, reads scattered over four
pages 2.98 to 1.13 ms, and a kernel that is mostly one block copy 2.26 to
1.19 ms. With the direct path left out of the build, the engine runs within
8% of its former speed on kernels without counted loops, and 1.6 to 2.0
times faster on those with them, because a return cell found untyped is now
remembered for the run. Through `bench_unified_desktop.py`'s headless typing
journey, a typed character shows in 0.066 to 0.072 s where it took 0.082 to
0.087 s, and about nine tenths of the Desktop's native steps take the direct
path. Each figure is the better of two or more alternating runs on one
machine that was doing other work. The Desktop's remaining host time is
mostly Python around the engine.

`tests/simulator/test_native_direct_path.py` compares the reference with the
engine on sparse pages and on dense memory, at every step budget, across
short native intervals, at the edges of stacks sized to the cell, on return
cells typed outside the run, and over 240 random programs. One test
requires every operation in its body to take the direct path once the first
pass has qualified it. Six faults planted one at a time in the direct path's
own code each fail the file. The simulator selector passes 3,291 tests on
either executor, and the native tests pass under the address and
undefined-behaviour sanitizers.

Three changes around the engine follow it. Calls to `CREATE ... DOES>`
children, which Akashic uses for its component state and its deferred words,
run in the engine (`OP_DOES`, MegaPad `4d2cbd92`): native entries while Desk
starts fall from 47,829 to 20,423, and from 757 to 544 for a typed character.
The Python owner plans a word's operations from a table by type and works out
a call's entry once for each word (`73bef418`): the first typed character,
which plans the typing path, shows in 0.12 s where it took 0.19 s. An
unquantized native entry runs 65,536 steps, a session quantum's span, where
it ran 8,192: with the faster engine the return to the dispatcher had become
a fifth to a third of a compute-bound run. With all four changes the eleven
kernels run 2.0 to 8.1 times faster than before the checkpoint (arithmetic
2.28 to 0.41 ms, calls in a counted loop 3.78 to 0.52 ms, scattered reads
2.99 to 0.88 ms), the headless Desktop is ready in 5.2 to 5.5 s where it
took 6.1 to 6.2 s, and a typed character shows in 0.063 to 0.065 s where it
took 0.082 to 0.087 s.

What the engine still leaves to Python while the Desktop runs is mostly
device words: the spinlock words, `KEY?` and the UART read of the guest's
idle poll, and `TYPE`. Each has its service in Python,
so running one in the engine means giving the engine that service's state.
The CRC words and the disk words now run in the engine
(`simulator/accel/API.md`, "CRC words" and "Disk words"): their services
are native code that the Python words and the engine both call, and the CRC
service feeds through the recurrence the emulator's CRC unit uses.

**Quantum checkpoint — September 26, 2026:** MegaPad `182ee52` makes the
session's host quantum configurable and lets a native entry run to the
quantum boundary instead of stopping every 8,192 steps inside it. MegaPad
`a649f32` then defaults native sessions to 65,536 steps; the Python reference
keeps 8,192. Guest work per keystroke is unchanged, so this helps only the
simulator. Through the ordinary Desktop, median isolated feedback falls from
0.649 s to 0.416 s and the burst median from 1.076 s to 0.561 s (three
alternating runs per size). The gain is in the input-to-frame stage.
Beyond 32,768 steps the fixed per-boundary host cost is mostly gone; the
remaining host time is per-frame output processing, and 131,072 steps shows
no further gain because the guest polls longer while it waits for each
boundary. All 22 typing runs show identical milestone pixels, and the full
Desktop journey passes. Paired Akashic
`docs/rich-terminal/SIMULATOR-QUANTUM-PERFORMANCE-20260926.md` and
`local_testing/evidence/simulator-quantum-20260926.json` hold all runs,
profiles, bindings, and limitations.

**Call and fetch checkpoint — September 17, 2026:** MegaPad `4693d4f` adds prepared
call-target caching, direct plan carry across calls/returns, return-slot-indexed
continuation changes, and address/fetch superinstructions. A Python entry
guard skips native marshalling when the next operation cannot fit its existing
semantic allowance. The interface, 24-byte instruction records, fresh return
cookies, original IR entry points, shared stack bytes, clocks and 8,192-step
owner boundaries are preserved. Akashic production is unchanged at `eb97390`.

Three alternating physical typing pairs record median native time of
217.745 → 196.896 ms, about 10% lower, and zero-progress native calls of
814 → 31. Observed isolated feedback medians are 0.678 → 0.651 s and burst
medians 0.978 → 0.902 s. Results vary substantially; one burst is slower,
another effectively unchanged, and final-character drain medians are slightly
worse. These are modest interpreter gains, not a precise causal estimate of
visible latency improvement. Roughly 16 million guest steps per update remain.

The combined bounded kernels preserve exact work/results across five process
pairs. Direct reads improve 1.114×, while other kernels range 0.944–1.064×.
Earlier isolated slice gains do not consistently compound. A follow-up that
copied each instruction into a local was slower in most kernels and discarded.
All trials, including slower ones, remain in the paired evidence.

The native-selected selector passes 912 checks in 12.92 s. The full ordinary
Desktop journey passes 18 visible milestones, 21 interactions, 27 physical
ACKs and both CELL fallback gates in 137.064 s, peaking at 443.207 MiB.
All 114 paired typing characters appear with identical milestone pixels.
A final unprofiled run shows all 19 characters, 0.624 s isolated feedback and
0.880 s burst median; typing remains far from fluid. Every build, selector and
physical run is sequential under unchanged resource guards. Paired Akashic
`docs/rich-terminal/SIMULATOR-CALLS-PERFORMANCE-20260917.md` and
`local_testing/evidence/simulator-calls-20260917.json` preserve source/binary
bindings, all measurements, qualification and interpretation limits.

**Suspension checkpoint — September 16, 2026:** MegaPad `9b4041f` reads complete
suspension snapshots through the native memory resolver and interns immutable
ordinary continuation values until native-plan invalidation. Fresh raw
cookies, inactive retained slots, full mutation comparisons, semantic clocks
and 8,192-step owner boundaries are preserved. Custom stacks and memory retain
the reference path. Akashic production remains at `b68b801`.

Three alternating current/previous physical typing pairs reduce median
settlement from 39.86 to 19.52 ms. Observed isolated feedback medians are
0.856 → 0.736 s and burst medians 1.298 → 1.067 s, with substantial host
variation; the complete observed difference is not a proven causal speedup.
All 114 characters appear, and all initial/isolated/final milestone pixels
match exactly across the six runs. A final unprofiled current run records
0.697 s isolated feedback and a 1.035 s burst median. Typing remains far from
the roughly 100 ms target, with about 18 million guest steps per update.

The full ordinary Desktop journey passes 18 milestones, 21 interactions,
27 physical ACKs and both CELL fallback gates, peaking at 444.078 MiB.
Focused selectors pass 276, 501 and 35 checks respectively (overlapping sets),
including native quantum/exception/shared-session behavior. All tests run
sequentially under unchanged resource and step guards. Paired Akashic
`docs/rich-terminal/TYPING-OWNER-PERFORMANCE-20260916.md` and
`local_testing/evidence/typing-owner-20260916.json` record complete timings,
bindings, pixel comparisons, qualification and limits of the interpretation.

**Earlier composition checkpoint — September 16, 2026:** MegaPad `e98c91e` reuses glyph
rasters within each rich composition and skips proven empty ink. Paired
Akashic `1c7dd9a` removes repeated whole-document scans during mounted-widget
association. Isolated typing falls from 1.121 s to 0.948 s, while burst median
delay remains about 1.58 s. All 19 characters remain visible; the roughly
100 ms target remains unmet. Physical composition falls from 133–172 ms to
50–62 ms. Seven saved real frames replay with identical pixels/hit maps and
2.79–2.99x faster composition. The interpreter binary remains `fe31e71`.

The final sampled first-character interval uses 33.2 million guest steps,
99.98% native. Residual planning and delta comparison still use about
15.6 million steps; native dispatch and host boundary/snapshot work remain
material. The full X11 Desk/menu journey passes 18 milestones, 21 inputs,
27 post-flip ACKs, and both CELL fallback gates in 139.113 s, peaking at
442.949 MiB. The milestone/input sequences match the previous journey;
intermediate offer counts can differ. All physical checks ran sequentially
under unchanged resource guards. Compositor/viewer checks pass 114 cases.
See paired Akashic `docs/rich-terminal/RENDERING-PERFORMANCE-20260916.md`
and `local_testing/evidence/rendering-typing-20260916.json` for attribution,
method limits, and qualification.

The preceding interpreter-only pass at `fe31e71` / Akashic `5bd5ac5`
reduced isolated typing from 1.262 s to 1.121 s and burst median delay from
2.531 s to 1.591 s, with production Forth unchanged from `de6a6aa`.
Bounded bulk/pointer kernels improved 66–104x by staying native. Existing
arithmetic/field kernels stayed within 2%, while the other existing kernels
improved 1.10–1.21x. These are kernel-specific gains. See paired Akashic
`docs/rich-terminal/INTERPRETER-BULK-PERFORMANCE-20260916.md`,
`docs/rich-terminal/TYPING-PERFORMANCE-20260916.md` and
`local_testing/evidence/typing-20260916.md` for matched timings and bindings.

**September 13 integration checkpoint:** The `rich-interaction-fixes` work
is merged into both local mains. Hosted identity reads and cell increments
remain native, while the shared viewer and paired Akashic projection correct
menu layering and reduce repeated rich publication work. Native remains opt-in.
The September 8 measurements and failure description below are historical
provenance; the complete current Desktop journey passes, including Sound Lab.

Both C++ extensions were force-rebuilt sequentially in MegaPad main. Native
parity, popup compositor/input and emulator/simulator shared-source selectors
passed all 127 checks; paired Akashic passed 395 focused checks. A fresh ordinary
source-mode physical Desktop run from Akashic `c0cb351` and MegaPad `598ca0c`
passed on X11, including Pad and Daybook interactions and extra View/Go popup
checks: 33 physical ACKs, 21 inputs and 18 captured milestones in 224.407s.
That elapsed time includes the extended journey and is not a matched-workload
comparison with earlier runs. Peak physical-run RSS was 438.512 MiB; the
3.5 GiB cap and 900-second watchdog were unchanged.

Both old worktrees were removed after their merged ancestry, clean state,
preserved artifacts and lack of active process references were rechecked.
The full integration ledger is paired Akashic
`local_testing/evidence/rich-main-integration-20260913.md`; fresh physical
evidence is under its `local_testing/out/rich-main-integration-20260913/`.
Preservation and build/test records remain in the workspace archive
`worktree-retirement-archives/2026-09-13-rich-interaction/`.

## Python that remains — recorded November 16, 2026

The emulator and the simulator move towards C++ throughout, for full speed
and clean code. New work in either is written in C++, with Python only as
thin glue to it, and the native extensions are always built. The move of
Akashic's ext4 tests onto the simulator put the storage faults, the request
observer, the CRC recurrence and the simulator's storage service and disk
words in C++ ([storage-faults.md](storage-faults.md)). This Python logic
remains:

- the disk-image writer, `HostImageFile` in `shared/storage.py`, which the
  C++ storage service calls on every write and flush and the emulator's
  controller also uses;
- the emulator's storage controller, `Storage` in `emulator/devices.py`;
- `shared/crc.py`, a second CRC recurrence beside `shared/accel/crc.h`, used
  by the emulator's Python CPU (`emulator/megapad64.py`) and as a test oracle;
- the spinlock bank, `simulator/spinlocks.py`, whose words return to Python;
- `KEY?`, the UART read and `TYPE`;
- the simulator's other Python services: SHA, AES, field arithmetic, NTT,
  KEM and the timer;
- the Python semantic executor, which embedded simulator runtimes still
  select by default and which this document calls the correctness reference.

None of it is scheduled, and nothing new joins the list.

## Typing execution follow-up — September 16, 2026

A profiled ordinary Pad character performed 49.6 million native semantic
steps and spent 1.76 s inside native execution, plus 0.15 s in settlement.
That observer-enabled run is attribution evidence, not unprofiled latency.
The simulator is a material bottleneck alongside repeated guest validation.

The executor now reuses exact qualified page spans within each bounded native
interval, avoids zeroing scratch that is initialized before use, uses
unaligned-safe full-cell loads/stores on little-endian hosts, and retains the
current plan pointer until the execution token changes. Memory remains the
same shared sparse backing. Step counts, timer advancement, fallback faults,
continuation cookies, and the 8,192-step native interval are unchanged.

The Python/native parity selector passes 96 cases, including sub-cell pages,
unaligned access, partial final regions, missing-page writes, host page
replacement between intervals, and observable stack scratch results.
`bench_native_dispatch.py` runs bounded kernels sequentially and records
all trial times, semantic counts, results, and the native binary hash. Initial
median speedups are 3.05x arithmetic, 2.68x field reads/calls, 2.01x counted
loop/calls, and 2.82x scattered reads, with identical steps and results.
These kernels do not establish physical typing latency.

The associated input correction distinguishes temporary model/result waits
from invalid input. The viewer retains bounded keyboard intentions through
ordinary frame transitions and binds them only when a complete current frame
has been physically ACKed. Frame-specific control activations are discarded;
reset, lease loss, attachment/presentation/geometry change, or revision
regression clears the keyboard queue. The viewer/driver/core selector passes
106 cases. A physical ordinary Desktop rerun before this executor change
showed all 19 individually scheduled characters at 5 characters/second; its
single-character latency was still 2.435 s. The paired Akashic typing ledger
records physical results as they become available.

The following host-boundary slice retains all semantic owner boundaries and
full suspension-mutation checks. Return snapshots decode their already-read
cells in one loop, including stale continuation removal, instead of a Python
call and generator entry per stack slot. Explicit OS handoffs now follow
Python's configured thread-switch interval rather than every tiny native
batch. The owner still releases its lock and checks input/progress at every
original boundary; guest work counts and virtual timers are unchanged. Idle
waits continue using the existing condition-variable path. Stack, native,
shared-session and clock selectors pass 154 checks in 1.68 s.

## Interpreter superinstructions — September 16, 2026

Plan installation recognizes literal/constant plus simple arithmetic,
bitwise, shift, or comparison operations, and `DUP` followed by a conditional
branch. These pairs share one dispatch and operand load. Every original IR
index remains present, including entry directly into the second operation.
A pair executes only if its entire semantic allowance and transient stack
storage are available; otherwise the original first instruction executes.
Popped literal/duplicate bytes remain in shared memory. No step, clock,
scheduler, callback, or fault boundary is removed.

The native equivalence selector passes 185 cases, including every budget
boundary of a branching literal/constant example, signed/shift edges,
temporary stack overflow, underflow, missing-page allocation, fragmented
stack cells, and branches entering a pair's original second instruction.
Kernel timing is recorded separately from physical Desktop qualification.

Stack operations also reuse a qualified page for the whole input/output
span, loading cells directly into local operands and writing results directly
to the same shared bytes. This removes repeated address resolution per cell.
Cross-page, sparse, and fragmented spans retain scalar handling; cached
pointers never survive a native interval. The expanded parity selector passes
194 cases, including multi-cell operations at different page alignments.

Prepared plans record compact per-instruction entry costs, including zero for
Python-owned positions. Reaching a known stop or an operation that cannot fit
the remaining semantic allowance continues directly in Python instead of
making a zero-progress C++ call with the same stack metadata. These costs share
dictionary-generation invalidation with the native plan, and cached plans do
not allocate a preparation work list on each entry. Profiling distinguishes
these `skipped:` boundaries from actual `empty:` native calls.

Identity-bound `EXECUTE` now enters an already prepared colon target in C++,
using the same continuation cookie and original return IP as a static call.
Cold targets, primitives, source accelerators, invalid tokens and transient
failures retain reference dispatch. Dynamic calls remain two semantic ticks;
dictionary invalidation also discards their available target plans. This is
an interpreter call fast path, not machine-code generation or a source cache.
`bench_native_dispatch.py` includes a bounded dynamic-call kernel in addition
to the original four workloads.

The sequential native execution/loop/memory/clock, stack snapshot, session
clock and shared-session selector passes 462 cases in 4.38 s. Dynamic-call
checks cover every budget boundary, multiple targets in one native interval,
cold/primitive/invalid targets, return-stack overflow, word shadowing and
dictionary rollback with XT reuse.

## Bulk primitives and stack frontiers — September 16, 2026

Native execution now includes ordinary `COMPARE`, `FILL`, `CMOVE`, `CMOVE>`
and `MOVE`, plus `SP@` and `RP@`. Complete byte-span preflight preserves
sparse allocation, full-prefix faults, directional overlap and source
snapshots even when host page objects alias. Device, crossing, wrapping and
return-stack memory spans retain reference execution and partial effects.

Successful `RP@` operations return a capture delta, settled into Python's
unbounded capture generation before any callback, fault or host suspension.
Overflow retains registration before the reference push fault. The extension
and Python owner use one current internal interface and are rebuilt together.
No timing, step, stack or watchdog limit changed. The native-default sequential
bulk/execution/memory/loop/clock/quantum/CATCH/snapshot/session selector passes
726 cases in 7.72 s, including cancellation and captures crossing intervals.

The benchmark adds bounded compare, fill, copy and pointer kernels. An older
extension with a different interface must be archived together with its matching
`simulator` Python package under `--extension-dir`; the output binds both the
extension and Python boundary hashes.

Bulk byte-span handlers are explicitly kept outside the scalar dispatch loop.
Moving their allocation and cleanup into one helper reduced the compiled hot
run body from 10,875 to 8,675 bytes on this build. Five alternating sequential
process pairs increased throughput of the existing scalar kernels by
2.8–14.0% against the initial inline bulk implementation, with identical work
and results. Paired Akashic's bulk performance report preserves the full
before/after kernel measurements and physical qualification.

## Build and select

```
make simulator-accel
MEGAFORTH_EXECUTOR=native make test-simulator SIMULATOR_TEST_PATH=tests/simulator/test_native_execution.py
```

`MegaForthRuntime(execution_backend="python" | "native" | "auto")` selects the
executor explicitly. When omitted, `MEGAFORTH_EXECUTOR` supplies the selection;
the code default is `python` (the correctness reference). Current physical
acceptance and typing qualification select `native`. `native` requires the extension
and fails clearly when it is missing. `auto` uses the extension when installed
and otherwise uses Python. Runtime status exposes the actual executor and
native work counters; these are separate from semantic diagnostic counters.

A native entry runs until the next Python-owned operation, the step budget, or
the dispatcher's host quantum boundary, whichever comes first. Without a host
quantum (for example, inside nested dispatch), each entry is limited to the
65,536-step `UNQUANTIZED_NATIVE_INTERVAL_STEPS`, the span a native session's
quantum runs. These are internal returns to the same dispatcher, not
guest-visible boundaries.

No Forth source cache, terminal-specific replacement, guest timing weakening,
new applet path, or enlarged watchdog is part of this work.

Set `MEGAFORTH_NATIVE_PROFILE=1` for diagnostic exit counts and elapsed native
call/settlement nanoseconds in `native_execution_stats["profile"]`. Counts name
the original unexecuted IR boundary (and target word for calls), including
zero-progress attempts. An exit at a two-step operation with only one remaining
step may reflect the allowance rather than unsupported coverage. Profiling is
off by default; profiled wall times are diagnostic, not throughput evidence.
Snapshot counters at identical boundaries: the CELL helper's native counters
cover begin/cursor/commit as well as the narrower timed row-write interval.

## Admitted native intervals

The native compiler preserves the existing semantic IR indices and execution
tokens. Native code performs arithmetic, branches, ordinary scalar memory,
data-stack operations, and nested colon calls using the same sparse guest
pages. There is no copied address space or unobservable shadow data stack.
Native calls write the same return-continuation cookies as Python, and export
changed metadata even for popped slots. Dictionary publication/rollback,
DOES> installation, and source-accelerator installation invalidate plans.
Only identity-bound original BIOS primitives receive native implementations.

Unsupported operations and unsafe or faulting spans return at their original
IR boundary before any step or effect of that operation. Python then owns its
normal fault ordering and partial effects. Native now includes `>R`, `R>`, `R@`
and ordinary continuations from preceding intervals. It checks continuation
type and raw cookie, preserves type deletion even for equal-cookie user pushes,
and leaves root/fault/stale continuation handling in Python. Counted
`DO`/`?DO`/`LOOP`/`+LOOP`/`UNLOOP` operations and identity-bound `I`/`J`
now use the same native ordered return stack. `+LOOP` preserves the BIOS
modular equality rule, including zero increments and limit crossings.
Identity-bound `TRUE`, `FALSE`, `CELLS`, `UM*`, `COREID`, `TASK-ID`, and `CELL+`
also stay native.
Pair return-stack operations, unprepared/non-colon dynamic execution,
stack-pointer restoration, and device/service access remain in Python. Successful
native prefixes settle their exact watchdog, diagnostic, and timer counts
before the next Python operation or host boundary. Native execution does not
invent IDL, reset a budget, or admit external events between guest boundaries.

The extension retains the GIL only for bounded execution intervals. Custom
clock callbacks, custom semantic service types, or custom stack/memory types
remain on the reference path so their observable behavior is preserved.
See `simulator/accel/API.md` for the internal boundary.

Host suspension snapshots decode the complete active stack span in bulk from
the already-qualified sparse backing. Return snapshots still validate every
active continuation cookie and remove stale metadata; resumed execution still
compares every data and return entry. Stack bounds, host quanta, and raw-memory
mutation detection are unchanged. This improvement also serves the Python
executor; custom stack and memory types retain scalar snapshot dispatch.

The native executor now also assembles these complete tuples without Python
per-cell dispatch. Its resolver retains exact continuation objects and checks
raw cookies, with the same stale active-type cleanup. Reference snapshotting
still serves the Python executor and unsupported native contexts. Ordinary
native continuation values are reused by original call site, while raw slot
cookies remain unique and dictionary invalidation clears the value cache.

Dictionary publication maintains the highest live header/code-slot end. A
new definition starting at or above that bound cannot overlap an existing
header, so forward source loading avoids a full dictionary scan per word.
Lower-address publication retains the original complete overlap check,
including the new initial body, and rollback recomputes the live bound.
This changes source-preparation cost without caching any compiled Forth.

## Profile-guided follow-up — September 12, 2026

The full ordinary source-mode Desktop journey passes after the loop, snapshot,
scalar-memory and dictionary-publication improvements. Both source checkouts
were clean at launch (MegaPad `08b37d5`, Akashic `fb4e5d9`). The same canonical
journey completed 20 post-flip offer ACKs, 14 authorized inputs, 11 visible
milestones and both CELL fallback gates. Outer time fell from 511.819576s to
185.862142s. First complete Desk ACK fell from 204.060423s to 71.895276s;
Desk-to-Pad editing from 54.811594s to 18.246871s; and Desk-to-Daybook task
insertion from 131.867425s to 43.034026s. These are unprofiled same-profile
observations on a shared host, not balanced pinned-host benchmark trials.

The profile guided each slice: frequent loop/primitive exits, repeated scalar
snapshot reads, redundant native page lookup per byte, then 616 million
header-end lookups while publishing 35,106 words. After maintaining the live
header bound, the cold preparation profile recorded 84,641 header-end lookups
and the same definitions and 11,035,530 preparation steps. Profiled timings
are diagnostic and excluded from the physical speed comparison.

Focused sequential checks passed, including a separate ASan/UBSan native
extension with 161 passing memory/execution/loop cases. Final physical sampled
aggregate RSS peaked at about 402 MiB, with at least 10.36 GiB system memory
available and peak one-minute load 8.64 on 16 CPUs. Native remains opt-in and
no feature work was started. The paired Akashic evidence ledger is
`local_testing/evidence/simulator-native-followup-20260912.md`, with raw profile,
benchmark, frame, revision, sanitizer and resource bindings.

## Return-stack slice qualification — September 12, 2026

The existing bounded CELL helper measured 1.696597s before versus 0.262753s
after, a 6.457x improvement over the previous native executor. The after
Python/native pair measured 4.545609s / 0.262753s (17.300x), preserving the same
2,432,950 row-feed steps, 560 cells, committed frames and timer state. Successful
native entries across the wider exercise fell from 176,413 to 6,185, with
average intervals increasing from 13.0 to 400.2 steps. The optional profile
confirms return-stack exits are gone; TRUE, UM*, loop control and CRC-FEED remain
frequent boundaries. Their counts are not wall-time attribution.

Sequential focused runtime, differential, stack, clock, source-overlay,
CATCH/THROW, session, dual-backend terminal and audio checks passed. The
physical run at MegaPad `4ac8c60` / Akashic `9c2977b` then passed all eleven
milestones, twenty post-flip offer ACKs and fourteen revision-bound inputs.
Initial/final CELL fallback passed. The first complete Desk ACK was 204.060423s,
Daybook task-added was 335.927848s, and the final Sound Lab ACK was 497.698337s.
The runner finished at 509.028191s; outer elapsed time was 511.819576s.

The new Desk-to-Daybook interval is 131.867425s versus the earlier native
213.876463s and emulator 91.962938s. Interactive execution still has room to
improve. These historical physical runs are operational comparisons on shared
hosts and different revisions, not controlled matched-head benchmarks.
The full run used the unchanged 900s watchdog, ordinary checked cold source,
and monitored resources: maximum sampled aggregate RSS 370,696 KiB and minimum
system available memory about 9.8 GiB. No new Forth cache or timing shortcut was
introduced. The complete artifact/validation ledger is paired Akashic
`local_testing/evidence/simulator-improvements-20260912.md`.

## Initial qualification and measurement — September 8, 2026

Sequential checks at the first native slice:

- 115 clock-batching cases passed in 0.19 seconds against repeated single ticks.
- 103 existing runtime, execution-quantum, real CATCH/THROW, memory, and source
  acceleration cases passed with native execution selected, in 10.24 seconds.
- 28 session/server plus native differential cases passed in 1.53 seconds.
  The 20 differential cases compare exact steps, stacks, pointers, retained
  stack bytes, memory, errors, dictionary state, and fallback side effects.

The existing Akashic production-source CELL fixture was run sequentially on
Python and native executors: 280x2 actual cells inside caller bounds 280x84,
with its unchanged 3,000,000-step per-row watchdog. Akashic source is `78608e7`
(the later `2a90108` commit adds evidence only). Both cases committed the same
560 cells, revision 2, 4,848 decoded frame bytes, and 2,432,950 feed steps.

| Interval | Python | Initial native | Observed ratio |
| --- | ---: | ---: | ---: |
| Unified CELL feed | 4.555204 s | 1.789607 s | 2.545x |
| Initial direct PT snapshot rows | 0.448448 s | 0.043848 s | 10.227x |
| Complete small fixture | 6.077742 s | 2.452930 s | 2.478x |

These are one sequential kernel comparison on a shared host, not a full
Desktop speed claim. Raw output is in paired Akashic
`local_testing/out/close-20260908-cell-feed/native-first.jsonl`. The first
native implementation still crosses into Python frequently during the range
predicates used by unified publication. Return-stack operations are a possible
future coverage improvement; no further optimization is part of this slice.

The reproducible `bench_semantic_cell_feed.py` helper binds repository/source
and extension hashes, enforces unchanged fixture bounds, and checks Python/native
frame, timer, memory-result and semantic-work equivalence. Run it from this
checkout with the paired Akashic checkout selected explicitly:

```
python bench_semantic_cell_feed.py --akashic-root ../akashic --output /tmp/semantic-cell-feed.json
```

Its sequential verification pair measured 4.112512 s versus 1.845714 s for the
unified feed (2.228x), and 0.380753 s versus 0.042558 s for initial PT rows
(8.947x). Both pairs are recorded; they establish useful kernel improvement,
not a full Desktop throughput result.

The prior Python simulator reached the first complete rich Desk ACK at
897.181846 seconds and timed out at 900 seconds. The accelerated emulator's
corresponding ACK was 486.098092 seconds and its full journey passed. Detailed
source bindings and timing boundaries are in paired Akashic
`local_testing/evidence/rich-desktop-speed-decision-20260908.md`.

## Physical Desktop result and integration limitations — September 8, 2026 (historical)

The ordinary source-mode `desktop-apt1` run used Akashic `2a90108` (same Forth
as `78608e7`) and MegaPad `3ea7bdc`, clean at launch, with the native executor,
real X11 viewer and the existing 900-second deadline. No cached source or
expanded watchdog was used.

| Exact physical ACK milestone | Python simulator | Native simulator | Earlier emulator |
| --- | ---: | ---: | ---: |
| First complete rich Desk | 897.181846 s | 383.162947 s | 486.098092 s |
| Pad edited | Not reached | 469.611251 s | 524.156537 s |
| Daybook task added | Not reached | 597.039410 s | 578.061030 s |

Native reached the first Desk 2.342x sooner than Python. It reached actual Pad
and Daybook interactions, with revision-authorized input after physical ACKs.
However, Desk-to-Daybook-task took 213.876463 s versus the emulator's 91.962938 s;
the emulator caught up during subsequent interactions. The older emulator
baseline predates the small Akashic CELL validation correction, so this is a
practical comparison, not a matched-head backend benchmark.

The simulator completed 10 milestones, 18 acknowledged offers and 14 inputs,
then paused with `MMIOAccessError: MMIO service rejected read preflight` during
the later ordinary Sound Lab stage. Its graph initialization probes AudioOut,
which the simulator platform does not expose. A focused AudioOut status read
at `0xFFFFFF0000000C01` fails identically in Python and native configurations.
The exact live failing address was not captured; this is a source-supported
cause candidate, not a replay of the live fault. Diagnostics were saved and
the failed runner interrupted. Full simulator acceptance did not pass.

The user authorized merging this measured state with its limitations recorded.
Native remains optional and Python remains the default. The emulator retains
the successful full-journey baseline; native is useful for startup and focused
fixtures but is not established as a faster complete Desktop path. AudioOut
coverage, failure propagation to the acceptance harness, and further native
coverage remain follow-up work, not requirements silently claimed complete.
The complete revision/timing/artifact ledger is paired Akashic
`local_testing/evidence/rich-desktop-native-simulator-checkpoint-20260908.md`.
