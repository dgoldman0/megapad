<!-- SPDX-FileCopyrightText: 2025-2026 Daniel Goldman -->
<!-- SPDX-License-Identifier: CC-BY-4.0 -->
# Native semantic execution boundary

The extension and its Python owner are built from the same checkout and use
one current internal interface. Rebuild the extension after changing this
boundary with `python setup_simulator_accel.py build_ext --inplace --force`.
The extension exports `SEMANTIC_API_VERSION = 22`; its Python owner checks this
version before admission. An explicit native request rejects older builds;
automatic selection keeps the reference executor and the Python dictionary
when the version mismatches. The simulator's CRC and storage services are
classes of this extension, so a runtime needs a matching build whichever
executor runs Forth, and refuses an older one when it makes those services.
So are the platform's attachment table, its native devices and the spinlock
bank (`platform_bindings.h`; section "Platform devices" below).

`_megaforth_native.NativeProgram(regions, page_size, continuation_type,
dense_regions=())` retains sparse ordinary regions as `(base, size, pages)`
triples. `pages` is the existing sparse
region's dictionary of page index to fixed-size bytearray. The executor holds
the GIL and uses those same bytearrays; there is no copied guest address space.
Scalar preflight resolves each page fragment once. A scalar wholly inside a
page retains one contiguous byte pointer; cross-page scalars retain per-byte
pointers for their qualified fragments, including sub-cell page sizes. Loads
and stores remain explicit little-endian byte operations and require no host
alignment. On little-endian hosts, contiguous full cells use unaligned-safe
`memcpy` loads/stores. Missing read fragments supply zero; missing write pages return to
Python before any effects. Page pointers are cached only within one native run. Exact qualified page
spans are reused separately for data-stack, return-stack, and ordinary memory
access. Partial final region pages remain clipped to their region. All caches
expire before Python can replace or materialize a page, and ordinary access
to return-stack backing still falls through before the cache lookup.

The optional `dense_regions` iterable contains distinct `(base, size, buffer)`
descriptors. Each buffer must export writable, one-dimensional, C-contiguous
bytes, with capacity exactly equal to the nonzero declared size. The program
retains a buffer lease through its own independent view until it is destroyed
or collected (see Ownership and collection below),
keeping its exporter alive and preventing resizing. Releasing the caller's
view does not affect this lease. All sparse and dense guest spans must be nonwrapping and
mutually disjoint; dense host byte spans must not overlap each other either.
Malformed construction does not publish a program or retain partial leases.
`clear()` invalidates plans, retaining all region leases and shared bytes.

Dense scalar and bulk preflight resolves directly to the pinned pointer plus
region offset; it performs no Python page-dictionary lookup or per-page view
allocation. A hot span may cover the whole dense region, but wrapping,
cross-region and ordinary return-stack exclusion checks still precede access.
Dense output never requires sparse page materialization. Both storage forms
retain the same stack, continuation, fault and little-endian contracts.

Python selects dense storage only through
`SparseAddressSpace(..., dense_backing=owner)` or `dense_backing=True`, or the corresponding platform
factory argument. `shared.memory_backing.DenseMemoryBacking` allocates a
separate zero-filled exporter for each `(base, size)` region and holds private
pins; `buffer_at(base)` gives each client an independent writable view.
The supplied owner's geometry must exactly match all configured ordinary
regions. `True` allocates an owner from the constructor's already-validated
region geometry, avoiding a second topology definition. The read-only
`memory.dense_backing` property exposes the selected owner (or `None`).
The canonical `SparseAddressSpace` outer type and all MMIO routing remain
unchanged. Default construction stays sparse. `resident_page_count` counts
written sparse pages, or all configured dense pages rounded up separately
per region. Clients serialize writes and execution; no GIL release, backing
replacement, transition copying, or hybrid execution is introduced here.

`install(xt, operations, overlaid=False)` installs a plan of `(opcode, a, b)`
triples, one per original IR operation, so branch targets and returned IPs
remain original IR indices. An overlaid plan belongs to a word with a Python
execution overlay: Python may enter it after the overlay declines, and a
return may resume inside it, but a native `EXECUTE` never enters it, and
calls to such a word compile to stops, so every entry meets the overlay
first. `clear()` drops all plans. The Python owner invalidates plans when
the dictionary removes a definition or reclaims a body, and for mutable
execution bindings; publishing a new definition leaves them valid. Opcode
constants are exported with the `OP_` prefix.

Installation also recognizes literal/constant arithmetic, address pushes
followed by scalar fetches, and `DUP` conditional branch superinstructions
without removing either original index. A whole pair
must fit the allowance and pass preflight; otherwise its original first
instruction runs. Intermediate popped bytes are still materialized. Stack
operations may resolve an entire operand span through a qualified page;
fragmented, absent and cross-page spans retain scalar handling.

Each operation's effect is written once, in `NativeProgram::effect`, and
compiled for two ways of reaching the machine's state. The general path
resolves every cell as described above, takes a return cell's kind from the
run's change record or from Python's continuation dictionary, and binds a call
site's plan at its first call. It performs every operation. The direct path
uses only what the run has already proved: stack cells inside the backed page
last qualified for that stack, ordinary scalars inside the hot ordinary page,
return cells the run itself has typed, and call sites already bound. It holds
the instruction pointer, both stack pointers and the step count in host
registers. Byte-span primitives, tile words and machine routines are the
general path's alone, and the direct path does not run inside a machine
callback. It is built on little-endian hosts.

A run tries the direct path at every operation boundary. Whatever that path
cannot prove it declines without effect, and the general path performs the
operation; what the general path declines returns to Python at the same
original boundary. Results, step counts and exit boundaries therefore do not
depend on which path ran an operation. When an allowance has fewer steps left
than the costliest fused pair needs, the general path runs them, because it
checks the allowance exactly. A return cell that Python's dictionary leaves
untyped is entered in the run's change record as a user cell, so that a later
look at it needs no dictionary; exported, that entry erases a type that was not
there. `NativeProgram.direct_steps` counts the steps a program has run on the
direct path, for tests and profiles.

Address/fetch pairs cover literal and plain created/constant addresses followed
by `@`, `C@`, `W@` or `L@`. Both operations pass preflight before either commits.
The pushed address is written before the read, preserving partial aliases
between the source bytes and that stack slot. Direct entry into the original
fetch still executes the ordinary instruction.

`COMPARE` and `FILL` preflight complete ordinary byte spans, retaining one
inline chunk for the common single-page case and a caller-sized page list for
longer spans. Comparisons preserve unsigned byte order and validate both full
common prefixes before using an early difference. Missing read pages supply
zero. Zero fills skip absent pages without allocation; nonzero fills needing
new pages return to Python before any effects. MMIO, region crossings, wrapped
spans and return-stack overlap keep their reference fault and side effects.
Both primitives retain their two semantic ticks, including zero-length work.

`CMOVE`, `CMOVE>` and `MOVE` use the same byte-span preflight and preserve
their distinct forward, backward and snapshot overlap semantics. Ordinary
copies snapshot their source before writing, including when host-replaced
page objects alias. Missing destination pages, MMIO, wrapping and crossing
spans return to Python before mutation so the reference byte loops retain
their partial writes and fault order. Zero-length copies do not inspect the
addresses; `MOVE` also skips nonempty self-copies at any address. No new
guest capacity or semantic step charge is introduced.

Bulk handlers stay outside the scalar dispatch loop in a non-inlined helper.
This keeps byte-span allocation and exception cleanup out of the hot loop;
the ordinary preflight, stack commit and original instruction boundary are
unchanged.

`run(xt, ip, data_state, return_state, continuations, remaining_steps, fpcsr=0)` accepts:

- `data_state = (floor, empty_pointer, pointer)`;
- `return_state = (floor, empty_pointer, pointer, continuation_cookie)`;
- the return stack's ordinary slot-to-`(Continuation, raw_cookie)` dictionary;
- a nonnegative allowance in the existing semantic-step units;
- the scalar service's current FPCSR cell (zero by default for raw callers).

It returns `(xt, ip, completed_steps, data_pointer, return_pointer,
continuation_cookie, continuation_updates, pointer_captures, fpcsr)`. The FPCSR
cell is returned on every exit, including zero progress and unsupported stack
states. Each continuation update is
`(slot_address, caller_xt, return_ip, raw_cookie)`. The Python owner installs
these as ordinary non-root, non-fault continuations, preserving updates to
already-popped slots, and updates the stack pointers and cookie counter. A zero
`caller_xt` is a type deletion from a user push, including one that wrote the
same raw value as the previous cookie. Zero is never a valid colon XT.

The Python owner interns immutable ordinary continuation values by original
`(caller_xt, return_ip)` until native-plan invalidation. This does not intern
raw cookies: each call still writes a fresh cookie, and each retained slot
keeps that cookie beside its frame. Root and fault frames are not interned.

`snapshot_stack((floor, empty_pointer, pointer), continuations=None)` reads
every active cell into an immutable bottom-to-top tuple. Passing the return
stack's exact metadata dictionary restores matching continuation objects,
including root and fault frames. Stale active types are removed only after
the complete snapshot has passed preflight; inactive types remain available
to `RP!`. Sparse holes read as zero without allocating backing. Page caches
are fresh for this call and support the same fragmented cells as execution.
Unsupported bounds, backing or metadata return `None` for reference fallback.
The owner admits only canonical stacks backed by its exact sparse memory;
custom stack/memory behavior remains in Python. Snapshotting advances no
guest steps or clocks. Resumption still compares every data and return entry,
and data-mutation rejection precedes return snapshot cleanup.

`SP@` and `RP@` push the current pre-push data/return frontier. Each successful
native `RP@` increments the returned capture delta, which Python adds to the
unbounded return-stack capture generation before a callback, fault or host
suspension can observe the state. An overflowing `RP@` push returns to Python,
where registration still occurs before the push fault. Existing nested
dispatch, cancellation and escape guards consume the same capture evidence.

Native colon calls write exact opaque continuation cookies into the shared
return-stack bytes. Native returns can also consume preexisting ordinary
continuations, read lazily from the same dictionary and verified against shared
bytes and the exact `continuation_type`. Root/fault returns and stale metadata
return to Python before mutation. `>R`, `R>`, `R@` and the pair words `2>R`,
`2R>` and `2R@` use the single ordered return stack; exposed continuations are
never mistaken for user cells or loop indices. A pair word moves or copies both
cells in one operation, and stops before any effect unless both top return
cells are user cells, so Python raises the reference error. Counted loops use fixed-position limit/index pairs and preserve
modular equality termination, retained bytes, and type deletion on both
new frame slots. Identity-bound `I` and `J` never search past a continuation.
Identity-bound `EXECUTE` can enter an already installed colon plan, consuming
its XT and creating the same continuation as reference dispatch. Missing or
non-colon target plans fall through before effects; Python owns invalid-token,
stack-fault, service, and source-accelerator behavior. Dynamic-call target
availability is invalidated with the other plans.

Static call instructions retain their resolved plan object in the unused call
operand. `EXECUTE` reuses a cached plan only when the current XT matches.
These objects remain stable through map rehash and body replacement; an empty
replacement still falls through, and `clear()` destroys every cached target
with its containing plan. The dispatch loop carries the current plan directly
across calls and returns. Instruction records remain 24 bytes on the current
64-bit build. The extra FPCSR run argument/result does not change plan records.

Within a native interval, continuation changes use growable arrays indexed
relative to the entry return pointer, separately above and below it. They
allocate only the span reached by actual stack movement, not the unused return
stack capacity. Untouched slots remain distinct from explicit type deletions;
all changed inactive slots are exported for subsequent `RP!`. Allocation for
paired loop slots finishes before either type changes.

Native still excludes stack-pointer restoration, other dynamic execution, services other than the
identity-bound scalar FP operations described below, and any
ordinary memory access intersecting the return-stack backing interval.

`OP_LITERAL`, `OP_BRANCH`, `OP_BRANCH_ZERO`, `OP_CALL`, `OP_RETURN`,
`OP_STORE_VALUE`, `OP_STRING_LITERAL`, `OP_R_PUSH`, `OP_R_POP`, `OP_R_PEEK`,
`OP_DO`, `OP_QUESTION_DO`, `OP_LOOP`, `OP_PLUS_LOOP`, `OP_UNLOOP`,
`OP_R_PUSH_PAIR`, `OP_R_POP_PAIR`, `OP_R_PEEK_PAIR`, `OP_ABORT_IF` and `OP_IDLE` cost
one semantic step. `OP_ABORT_IF` is the test of a compiled
`ABORT"`: it consumes a zero flag and continues, and stops before any effect
on a true one, so Python performs the abort. Compiled calls to the original
`EVAL-STATUS`, `EVAL-LINE`, `EVAL-COLUMN`, `EVAL-DEPTH` and `EVAL-THROW`
plan as `OP_PUSH_CELL` of the fixed cell each pushes. `OP_PUSH_CELL`
(constant or plain created-body address), `OP_FETCH_VALUE`, and admitted
primitive-call operations cost two. `OP_STOP` is uncharged. `a` holds the
literal, branch IP, called XT, or data address where applicable;
`OP_STRING_LITERAL` uses `(a, b)` for the already-resolved address and length.
Arithmetic, stack, and scalar-memory primitive operations ignore `a` and `b`.
`CELL+` adds eight with the same unsigned cell wrapping as the reference
primitive. The original hosted `COREID` and `TASK-ID` callbacks become
`OP_COREID` and `OP_TASK_ID`, which push the core and the task a run serves
(below). These remain two-tick primitive calls; admission binds to the
original installed word objects, so later colon or host-callback definitions
with those names retain their ordinary behavior.

`OP_DOES` is a compiled call to a `CREATE ... DOES>` child. `a` is the child's
body address, and `b` is the index that `does_entry(xt, ip)` returned for the
defining word and the index of its first operation after `DOES>`. The
operation pushes the body address, pushes a continuation exactly as `OP_CALL`
does, and continues in the defining word's plan at that index. It costs two
semantic steps, the call's and the created word's own, as the reference
charges them. Both pushes pass preflight before either commits, and a full
stack or a defining word without a plan returns to Python unchanged. The
Python owner plans the defining word with its children's callers, and
`clear()` drops the entries with the plans. `EXECUTE` of a child's token is
still Python's.

`OP_SCALAR_FP` uses `(a, b)` for an FC operation byte and its operand count:
one for unary operations, two for binary operations, three for fused
multiply-add/subtract. Reading inputs top-first as `v`, the exact shared value
kernel receives `(Rd, Rs, Rt)` as `(v[0], v[0], 0)`, `(v[1], v[0], 0)`, or
`(v[0], v[2], v[1])`, respectively. FCMP has no cell result and is not admitted.
Invalid operation/arity descriptors, reserved rounding modes, missing operands
and unavailable output storage return unchanged before kernel execution.
Successful execution writes one full result cell and ORs its sticky flags
into the native FPCSR state. `OP_FPCSR_FETCH` pushes that state;
`OP_FPCSR_STORE` pops one cell and applies the existing `0x1f7` write mask,
which permits reserved rounding modes for later operation validation. Both
ignore `a` and `b`. These three opcodes each cost two semantic ticks.

The Python owner derives scalar plans from `shared.scalar_fp.BIOS_WORDS` and
binds the original installed Word identities. It captures the scalar service
owned by those BIOS closures; replacing `runtime.scalar_float` does not retarget
an existing word. Native FPCSR is settled into that captured service before
clock accounting, profiling, Python fallback, or a host boundary. A declined
operation leaves reference dispatch responsible for sequential operand pops,
fault callbacks and tick order. Direct primitive dispatch and `EXECUTE` of a
scalar primitive retain the Python service path; only compiled direct calls
use these native opcodes.

Every operation is preflighted before its ticks or effects. Unsupported
operations, missing plans, insufficient allowance, missing destination pages,
stack shape/capacity failures, and unsafe scalar memory spans return at that
uncharged original operation. Python then executes that exact operation,
including its normal partial fault effects. In particular, an allowance of
one does not admit a two-tick primitive call. Successful stack operations
write their ordinary shared bytes immediately, including retained bytes below
a popped frontier. Reads from missing ordinary pages return zero.

The Python owner stores compact entry costs with each prepared plan and
declines known stops or insufficient allowances before marshalling stacks.
These costs share plan-generation invalidation. The reference dispatcher
retains its partial-budget effects and original outer-IR quantum boundary;
the guard does not extend the native allowance or move a host boundary.

The Python owner settles the completed step count into the cumulative meter,
diagnostics, and exact timer state before executing a fallback operation or
publishing a host boundary. Native execution does not admit events, invent
IDL wakes, read wall time, or reset a watchdog. Empty/unsupported native runs
must fall through to the Python operation instead of being retried unchanged.

## Native dictionary

`_megaforth_native.NativeDictionary(start_address, active_limit, memory,
regions, page_size, dense_regions, has_external, external_base,
external_limit)` is the native backend's dictionary and side index. `memory`
is the owning `SparseAddressSpace` or `None`; the region descriptors are the
same ones `NativeProgram` receives and are validated by the shared
`guest_memory.h`. `simulator/native_dictionary.py` is its only intended
client and presents it through the Python `Dictionary` and
`HostedDictionaryIndex` interfaces; the Python classes stay the reference.

Records are kept in definition order and bound case-insensitively, newest
first. `define(name, initial_body, immediate, kind, constant, directive,
has_action, action_xt, action_ip, implementation)` publishes one header and
returns `(index, header_address, xt, uid)`. The kind is one of the exported
`KIND_*` values; Python implementation objects are kept for Python, and a
created word's action is kept natively. `find`, `resolve`, `live` and `view`
return a record's cached Python view, or its index when Python has not asked
for it yet; the facade then builds the view from `record_info(index)` and
stores it with `set_view`. `publish_rollback`, `rollback_to` and `set_latest`
return the removed XTs so the facade can drop cached views.

Guest bytes are written directly into the region pages, and a missing sparse
page is created as a zeroed page-sized `bytearray`, as the Python write path
does. A span outside one ordinary region goes through the `SparseAddressSpace`
methods instead, so its checks and exceptions are unchanged. The side index
keeps the BIOS slot layout, FNV-1a hash, probe order, publication order and
flag transitions of `HostedDictionaryIndex`.

Natively published colon definitions keep their IR in the record as
`IR_*` operations, `(kind, a, b)` with `WRITE_OUTPUT` and `ABORT_IF` payloads
held separately. `record_info` returns a `NativeColonBody` handle for such a
record; its `operations()` gives `(kind, a, b, payload)` tuples, from which
the facade builds the Python IR only when Python first reads it.

## Native line walker

`_megaforth_native.NativeLineWalker(dictionary, directive_values, primitives,
protocol, cells, evaluator_cells, evaluate_checked_xt, status_throw_xt,
bootstrap_base, bank0_base, bank0_limit)` runs one loader overlay's loop:
`WALK_SOURCE` for `SOURCE-EVALUATE-CHECKED` or `WALK_LOADER` for `_LD-WALK`.
`simulator/native_walker.py` is its only intended client. `directive_values`
maps the name of every `DirectiveKind` the walker handles to its value, which
is every kind but `NONAME`; a directive whose value is absent from the map
sends its line to Python. `primitives` binds the admitted
interpret-time and defining primitives by XT, and the walker captures each
record's identity at construction.

`walk(data_state, return_state, frames_depth, compiler, blocked, allowance,
dictionary_base, dictionary_limit, base_address, tap=False)` returns
`(outcome, current, evaluated, data_pointer, return_pointer, cookie, steps,
compiler, cleared_token, tap)`. Outcome 0 ends the overlay's loop, 1 hands back one measured
line still to be evaluated, and 2 asks Python to run the next whole
iteration. The caller settles the stack pointers, cookie counter and steps,
and takes back the open definition, exactly as after a native execution
interval; after an exception, `take_error_state()` returns the same tuple
for the lines already committed. `compiler` crosses the boundary as
`(name, location, compile_mode, temporary, operations, controls, pool)` and
comes back with the name token's column after the location. `stats()` gives
the lines evaluated natively and handed back.

With `tap` the walk also reports, for the token recorder, what the disposal
did with the tokens of each line it evaluated. The last element of the
result is then a list with one `(address, length, number, events)` for each
such line in order, `number` being the line's `EVAL-LINE`, and otherwise
`None`. An event is `(TAP_WORD, xt, token, input, comment)` for a word found,
where `input` is the bytes the cursor moved over while the word ran, or
`None` when the word was compiled as a call, and `comment` says that the word
is the `(` directive; `(TAP_NUMBER, value)` for a number converted; or
`(TAP_DEFINED, xt)` after the word that completed the line's definition. A
line handed back reports nothing.

A walker made with `WALK_RECORDS` has no line loop. It takes the record
lines of token streams for `TOKEN-REPLAY`: `cells[5]` is the address of
`EVAL-LINE`, and the other cells and the two XTs are unused.
`NativeTokenStream(records, table, slots)` holds one stream's records and the
words its slots are bound to, and holds them alone: `slot_count()` and
`slot_xt(slot)` read the bindings, and the walker's `bind_slot(stream, xt)`
adds one that Python's replay loop made. `replay(stream, index, line,
data_state, compiler, allowance, dictionary_base, dictionary_limit)`
evaluates record lines from the record at `index` until one needs Python and
returns `(index, line, data_pointer, steps, compiler)`. The record at the
returned index is the loop's to take, whether a line the walker rejected,
END, or a record it cannot decode, and nothing of it has been written. The
caller settles the data-stack pointer and the steps and takes back the open
definition as after `walk`; `take_error_state()` gives the same tuple after
an exception. `record_stats()` gives the record lines evaluated natively,
the record lines handed back and, once `collect_reasons(True)` has been
called, how many lines were handed back for each reason.

## Tile words

`run` takes an optional `tile_state = (mode, source0, source1, destination)`
with the TMODE register, TSRC0, TSRC1 and TDST. When it is given, the run
admits `OP_TILE_MODE_SET` (`FP16-MODE` and `BF16-MODE`, with the mode in
`a`), `OP_TILE_MODE_STORE` (`TMODE!`, keeping seven bits),
`OP_TILE_SOURCE0_STORE`, `OP_TILE_SOURCE1_STORE`,
`OP_TILE_DESTINATION_STORE` and `OP_TILE_BINARY` (`TADD`, `TSUB` or `TMUL`,
as `TILE_ADD`, `TILE_SUBTRACT` or `TILE_MULTIPLY` in `a`), each costing the
two ticks of an admitted primitive call. A binary operation declines before
any effect unless the mode names a defined format and both 64-byte sources
and the backed destination lie in ordinary memory outside the return
stack; it reads both sources before writing, and computes with the same
`tile_values` kernel the Python service uses. The result gains a last
element, `(mode, source0, source1, destination, operations)` or `None`,
which the owner publishes to the tile service and the Field ALU registers
and to the tile-operation accountant before anything else observes them.
The owner passes tile state only while the runtime keeps the tile service it
started with, bound to this extension's own `tile_execute_values`. It also
binds the service's identity guard with `bind_tile_guard(callable)`; the
program calls it once, at the first tile word of a run, and leaves every tile
word of that run to Python when it returns false.

## CRC words

The CRC service, `CRCService(capabilities, core_count=1)`
(`crc_service.h`), is native: a CRC unit for each core, each with the BIOS's
checked owner record, over `shared/accel/crc.h`, the recurrence the
emulator's CRC unit uses. A caller reaches its core's unit, and a core the
service does not have gets the STATE status. Python's CRC words call its
methods with their caller's `(COREID, TASK-ID)`; `mode`, `accumulator` and
`owner` describe core 0's unit and `unit_owner(core)` any core's. `bind_crc(service)` gives the program the
runtime's service, and `run` takes `crc=True` while the runtime still keeps
it; the run then admits `OP_CRC_MODE_STORE`, `OP_CRC_RESET`,
`OP_CRC_INIT_STORE`, `OP_CRC_FEED`, `OP_CRC_FEED_BYTE`, `OP_CRC_FETCH`,
`OP_CRC_RAW_FINAL_FETCH` and `OP_CRC_FINAL_FETCH`, the compiled calls of
`CRC-MODE!`, `CRC-RESET`, `CRC-INIT!`, `CRC-FEED`, `CRC-FEED-BYTE`, `CRC@`,
`CRC-RAW-FINAL@` and `CRC-FINAL@`, each costing the two ticks of an
admitted primitive call and calling the same service with the identity
`(core, task)` that `set_core` and `set_task` name. A word declines before
any effect when its stack does not fit. A replaced service keeps the words
in Python.

## The core and task a run serves

`set_core(core)` names the core whose turn the runtime runs, 0 to 255, and
`core` reads it back; the runtime sets it at every turn switch
(`simulator/cores.py`). `OP_COREID`, the compiled call of `COREID`, pushes
it, and the CRC words take it as their caller's core. A one-core runtime
leaves it at 0. `set_task(task)` names the task slot core 0 runs, from 0
for its foreground to 3, and `task` reads it back; the runtime sets it as a
slot's run begins and ends (`simulator/tasks.py`). `OP_TASK_ID`, the
compiled call of `TASK-ID`, pushes it while the run serves core 0 and 0 for
any other core, as the BIOS's `TASK-ID` answers, and the CRC words take the
same value as their caller's task.

## Disk words

The storage service, `StorageService` (`storage_service.h`), is native: one
storage unit's medium, its BIOS-visible controller state, and the checked
transfer and flush, with the test faults and request observer of
`shared/accel/storage_faults.h`. `simulator/storage.py` exports it as
`HostedStorageService`. The runtime binds each of its units to the
runtime's memory when it claims them (`bind_memory`). Python's disk words
call the service with that memory; a call with other memory reaches it for
that call alone. The host file that holds a medium is still
`shared.storage.HostImageFile`, which the service calls to mark the sectors
a write changes and to flush them.

`bind_storage(services, memory, lock_bank)` gives the program the
runtime's units in unit order, the memory they are bound to and the
runtime's native spinlock bank, and `run` takes `disk=True` while the
runtime still keeps all three. The run then admits
`OP_DISK_VALUE`, the compiled calls of `DISK@`, `DISK-SECTORS`,
`DISK-MEDIA-GEN`, `DISK-CAPS` and their `UNIT-DISK-*` forms, with the
register in operand `b`; `OP_DISK_TRANSFER`, the checked READ and WRITE
words; and `OP_DISK_FLUSH`, the checked FLUSH words. Operand `a` holds
`DISK_UNIT`, `DISK_GENERATION` and `DISK_WRITE`. Each costs the two ticks
of an admitted primitive call and calls the same service. A unit the
machine does not have reads as an empty slot.

A transfer or flush declines before any effect, leaving the word to
Python, when its service has an admission hook, which is Python, or when an
owner holds the filesystem lock, lock two, which the Python word takes and
releases. A transfer also declines when its service is bound to other
memory or its span reaches the return stack, whose cells only checked
pushes and pops change during a run. A transfer may create guest pages, so
the run then forgets the pages it found absent; a page that exists keeps
its bytes where they are. A subclass of the service or of the spinlock bank
runs its own Python, so the executor leaves those words to Python.

## Field raw multiply words

`OP_FIELD_MUL_RAW` (`FMUL-RAW`) and `OP_FIELD_MUL_ADD_RAW` (`FMUL-ADD-RAW`)
perform 256×256→512 raw multiplication and wrapped 512-bit multiply-accumulate
directly over ordinary guest memory when `run(..., field_raw=True)` admits
them. Before entering `run`, Python copies the active core's `previous_low`
and `previous_high` four-limb state via `set_field_raw(prev_lo, prev_hi)`.
Each instruction preflights all four 32-byte spans (`a`, `b`, `hi`, `lo`) before
any side effect, declining to Python on unmapped, wrapping, return-stack, or
unallocated sparse-write spans, and writes `hi` before `lo` so overlapping
spans match `HostedFieldALUService`. When `tile_state` is also active, the
instruction updates `tile_source0` (`TSRC0`) and `tile_destination` (`TDST`)
in place so chronological ordering with native tile words is preserved. After
`run`, `take_field_raw()` returns `None` if neither instruction executed, or
`(acc0..3, prev_hi0..3, operand_address, result_address)` to settle back into
`HostedFieldALUService`.

## TACC words

The full-width tile accumulator, `TACCService` (`tacc_service.h`), is
native: core 0's bank, its owner, valid and dirty state and latched format,
over the runtime's memory and, when the profile has chiplet ports, the
`ChipletLink` whose windows take store images. `simulator/tacc.py` exports
it as `HostedTACCService`, and the hosted tile service holds the runtime's
instance. Each operation takes the tile registers it reads as arguments and
returns `(fault, cause, address, length, retired, answer)`: the fault the
machine would raise (none, illegal, alignment or bus), what made a bus
fault, the address the machine reports, the span that faulted, the TACC
instructions completed and a refusing chiplet's answer. `tamac_scalars`
adds the TSRC0 it leaves, and `send` and `relay`, the checked image words,
add the status they give in place of a fault. The Python words raise the
fault and count the retired instructions. The program has no TACC
operations: every TACC word is a Python primitive that calls this service.

## Ownership and collection

`NativeProgram`, `NativeDictionary`, `NativeLineWalker`, `StorageService`
and `TACCService` take part in Python's cycle collection, through the one
type setup in `collected.h`. A
machine is a cycle through its dictionary: the runtime owns the dictionary,
and the dictionary owns every definition's implementation and cached view,
which lead back to the runtime. A line walker owns the dictionary as well,
and the program holds the machine's tile service and memory through its tile
guard. Each class shows the collector every Python reference it owns, so a
machine that nothing refers to any longer is freed in one collection, and
its memory with it.

| Class | Python references it owns |
|---|---|
| `NativeProgram` | the continuation type, the tile guard, the routine capsule, the CRC service, the storage services, the memory they are bound to, the spinlock bank, the platform MMIO table, the mailbox, each sparse region's page dictionary, each dense region's lease |
| `StorageService` | the medium, the host file, the observer and its hook, the memory it is bound to, that memory's page dictionaries and dense leases |
| `TACCService` | the memory it was made over, that memory's page dictionaries and dense leases, the chiplet link |
| `NativeDictionary` | `memory`, each record's implementation and cached view, its own reference to each page dictionary and its own dense leases |
| `NativeLineWalker` | the dictionary, the open definition's location, the state of a failed walk |

When the collector reclaims a cycle it empties the owners in it. A program
then holds no plan, routine, guard or region, and a run returns to Python at
once. A dictionary is detached and keeps its records' metadata with no
implementation and no cached view. A line walker drops the location and the
failed state and keeps its dictionary, which it refers into for as long as it
exists; the dictionary breaks the machine's cycle by dropping its own
references.

The collector may traverse an owner whenever Python code runs, and releasing
a reference can run Python code. An owner therefore moves a reference out of
its member or container before the reference is released, and a traversal
meets only live references. `publish_rollback` takes the removed records out
of the dictionary first for that reason.

`NativeColonBody` owns no Python reference. `TileIdentityGuard` keeps
classes, functions of theirs and a module, none of which a machine owns, and
stays outside collection.

## Platform devices

`PlatformTable` holds every MMIO window of the hosted platform. `attach(name,
device, windows)` claims half-open windows of the aperture for a device and
refuses one that overlaps another; `replace(name, device)` puts another
device in the same windows. A device is a native `MMIODevice`, or any Python
object with `preflight(offset, width, *, write)`, `read8(offset)` and
`write8(offset, value)`, which the table reaches through its adapter.
`preflight`, `read8` and `write8` give an access to the device whose window
holds its first byte, with the table's `requester`, a core's ID or a DMA
requester's negative number. A refusal calls the handler `set_refusal`
installs with `(name, message, offset, width, write)`, which raises the
device's own error, or raises `ValueError` without one; a Python device's
exceptions pass through unchanged. `lines(core)` collects the `LINE_IPI`,
`LINE_EXTERNAL_FLAG` and `LINE_WAKE` bits every device raises for a core,
and `name_at`, `python_target_at`, `device` and `windows` describe the
attachments.

The native devices are `SysInfo`, made from the board ID, the topology, the
memory geometry, the crypto capabilities and the chiplet ports' word;
`ChipletWindowDevice` over a `ChipletLink`; `Mailbox`, the shared model of
`shared/accel/mailbox.h`, over a `ChipletLink`'s participant table, a
`MailboxPending`, or a table of its own for a core count; and
`SpinlockBank`, the shared model of `shared/accel/spinlock_bank.h`, which
`simulator/spinlocks.py` exports as `HostedSpinlockBank` and whose window
the platform does not attach yet. Over a `ChipletLink`, the window device
and the mailbox step the chiplets before a read of a port register or of a
core's pending signals, through `STATUS` or the mailbox's `pending(core)`,
which returns the core's whole 64-bit pending mask, and both may share a
`SignalTakers`: its `takers` mask names the
cores that, as a worker's IPI handler does, acknowledge every port's
signal that a step inside their own access raises, leaving a full core's
signal pending for the core scheduler.

## Core scheduler

`CoreScheduler(cores, quantum)` is the C++ scheduler of the full cores
(`core_scheduler.h`, docs/multicore-simulator-plan.md, sections 4.3 and
4.4). Each core's `state(core)` is a `CoreState`: `AWAKE`, `ASLEEP` in IDL
with its `deadline(core)` in `MS@` milliseconds or None, or `IDLE`, a worker
without a job or core 0 without a host dispatch. `begin_next_turn()` gives
the next turn of the round to the lowest awake core after the last one
served, or returns -1 at the round's end; `turn_left` and `turn_used`
measure the running turn against the quantum, `account(steps)` adds to it,
and `end_turn(reason, deadline=None)` ends it for a `TurnEnd`: `QUANTUM` and
`SPIN` leave the core awake, `SLEEP` puts it to sleep and `DONE` makes it
idle. `finish_round()` returns the round's longest turn, which moves the
clock on. `wake(core)` makes a core awake, and `rest(core)` makes idle a
core whose turn is not running, when its work ended between its turns;
`apply_wakes(ipi_lines, terminal_input, now_ms)` wakes every sleeping or
idle core whose rule holds,
a raised IPI line (bit n for core n), terminal input for core 0, or a past
deadline, and `wake_mask` gives the same cores without waking them.
`steps(core)`, `turns(core)`, `any_awake()` and `earliest_deadline` describe
the cores for the host.

## Native worker turns and platform MMIO

`bind_platform(platform_table, mailbox, lock_bank, full_cores, total_cores)`
binds the runtime's native `PlatformTable`, `HostedMailbox`, `SpinlockBank`,
and immutable topology counts to `NativeProgram`. When `run` or `run_core_turn`
receives `platform_mmio=True`, scalar fetches and stores (`@`, `C@`, `W@`, `L@`,
`!`, `C!`, `W!`, `L!`) targeting the MMIO aperture route directly to pure-C++
devices (`SysInfo` reads, `HostedMailbox`, `SpinlockBank`, and
`ChipletWindowDevice`) without returning to Python, declining cleanly to Python
for Python-backed devices, `SysInfo` `CLUSTER_EN` writes, `AudioInputWindow`,
and refused preflights. `OP_NCORES`, `OP_NFULL`, and `OP_MICRO_Q` push the
bound topology counts when `platform_mmio=True`. When `spinlocks=True`,
`OP_SPIN_FETCH` (`SPIN@`) and `OP_SPIN_RELEASE` (`SPIN!`) access the bound
`SpinlockBank`; a busy acquire stops the interval with `TURN_SPIN`.
`last_stop_reason()` returns the `TURN_*` stop code (`TURN_PYTHON`,
`TURN_QUANTUM`, `TURN_SPIN`, `TURN_IDLE`, `TURN_DONE`) of the most recent run.

`NativeProgram` also maintains up to 64 resident C++ core slots so worker turns
stay in C++ across quantum yields, busy spinlocks, and `IDL` sleeps without
reconstructing Python continuation dictionaries:

- `init_core(core, xt, data_state, return_state, root_dispatch_id, fpcsr=0)`
  pushes a fresh root continuation onto guest memory and activates slot `core`.
- `adopt_core(core, xt, ip, data_state, return_state, continuations,
  root_dispatch_id, fpcsr=0)` imports a suspended Python execution into slot
  `core`.
- `run_core_turn(core, budget, allow_idle=True, tile_state=None, crc=False,
  disk=False, field_raw=False, spinlocks=False, platform_mmio=False)` runs one
  turn of resident slot `core`, returning `(stop_reason, steps, fpcsr,
  tile_result)`. `OP_IDLE` stops with `TURN_IDLE` when `allow_idle=True` and no
  mailbox signal is pending; `OP_RETURN` through a matching root continuation
  stops with `TURN_DONE` and retires residency.
- `evict_core(core)` exports `(xt, ip, data_pointer, data_min, return_pointer,
  return_min, cookie, pointer_captures, continuations)` and clears residency so
  Python can execute an unsupported operation or invalidate plans.
- `finish_core(core)` exports final stack pointers and metadata after
  `TURN_DONE`; `release_core(core)` discards a slot on cluster reset.
- `core_resident(core)`, `core_call_chain(core)`, and `core_peaks(core)`
  inspect resident slots for diagnostics without evicting them.

## Speculative parallel rounds

When every configured ordinary region uses dense guest memory (`is_dense()` is
true), `NativeProgram` supports GIL-released speculative parallel rounds across
1, 2, or 4 host lanes under the commit rule of
`docs/multicore-simulator-plan.md` section 4.8:

- `speculate_round(tasks, lanes)` pre-binds call and `DOES>` plan pointers,
  releases the Python GIL, and runs every core's speculative prefix across
  `lanes` host threads (the calling thread plus at most `lanes - 1` persistent
  helper threads joined cleanly in `~NativeProgram()` and `gc_clear()`). Each
  lane reads unmodified bytes directly from dense regions, writes into private
  4 KiB copy-on-write shadow pages with per-byte write masks, and records 8-byte
  read-cell bitmasks for every cell read before complete local overwrite. Any
  device access, MMIO, spinlock, `IDL`, bulk/tile/CRC/disk operation, MPU
  block, fault, or odd-quantum tail stops the speculative prefix cleanly at
  `TURN_SPEC_BOUNDARY` without mutating shared state.
- `commit_speculated_lane(lane_idx)` validates `(read_cells & committed_writes)
  == 0` in ascending core order, applies modified bytes atomically to the dense
  regions, merges continuation updates into `CoreSlot[core]`, and returns
  `(committed, stop_reason, steps, fpcsr)`. Conflicting lanes roll back with
  zero shared-state effects and rerun sequentially.
- `mark_spec_opaque()` marks the remainder of the current round's speculative
  batch opaque after a sequential remainder runs, forcing later lanes in that
  batch to rerun sequentially.
- `parallel_stats()` returns counts of `parallel_rounds`, `speculative_lanes`,
  `speculative_commits`, `speculative_full_commits`, and
  `speculative_rollbacks`. `CoreScheduler.next_core` exposes the lowest core ID
  not yet visited in the current round.
