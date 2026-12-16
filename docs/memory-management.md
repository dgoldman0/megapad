<!-- SPDX-FileCopyrightText: 2025-2026 Daniel Goldman -->
<!-- SPDX-License-Identifier: CC-BY-4.0 -->
# Memory Management on Megapad-64

This document describes how memory works on the Megapad-64 — the
physical regions, the allocators built on top of them, the multicore
model, and the design philosophy tying it all together.  It is the
single reference for anyone asking "how should I manage memory on
this system?"

---

## 1. Physical Memory Map

The Megapad-64 has no MMU.  Every address a program uses is a physical
address.  The hardware exposes four distinct memory regions, each on a
different bus with different characteristics:

```
 Address              Region          Size    Backing      Latency
 ─────────────────────────────────────────────────────────────────
 0x0000_0000          Bank 0          1 MiB   On-chip BRAM  1 cycle
   ├─ BIOS code + dict (~20 KB)
   ├─ KDOS core dictionary
   ├─ HERE ↓ (grows up)
   │    ... 32 KiB late-dictionary reserve ...
   ├─ Bank 0 heap (grows through its free list)
   ├─ data stack SP ↑ (grows down)
   └─ return stack
 0x000F_FFFF

 0x0010_0000          External RAM   up to    HyperRAM/SDRAM  6+ cycles
   ├─ Pre-init persistent/loader allocations                ~4 GiB
   ├─ Capacity-derived userland dictionary interval
   └─ Reserved XMEM allocator interval
 0xFEFF_FFFF (hardware max, before VRAM/HBW)

 0xFF00_0000          VRAM            4 MiB   Dedicated FB  varies
 0xFF3F_FFFF

 0xFFD0_0000          Banks 1–3      3 MiB   On-chip BRAM  1 cycle*
 0xFFFF_FFFF          (HBW math RAM)          (* tile has priority)

 0xFFFF_FF00_         MMIO           ~3 KB    Registers     1 cycle
 0000_0000+
```

### Why three heaps?

Because these are three different physical buses.  Address `0x1000` in
Bank 0 and address `0x101000` in XMEM are not the same memory accessed
through different names — they are different wires, different chips,
different latencies.  A programmer who doesn't know which bus they're
on will write code that "works" but runs 6× slower than necessary.

On a machine with an MMU, the OS hides this behind a flat virtual
address space.  That's useful when you have hundreds of processes that
shouldn't see each other, but it's actively harmful when you're one
programmer trying to write fast code.  The Megapad-64 keeps the map
visible because **the map is the performance model**.

---

## 2. The Five Allocation Strategies

The system provides five ways to obtain memory, each designed for a
specific lifetime and access pattern.

### 2.1 Dictionary — `ALLOT`, `CREATE`, `:`

The Forth dictionary grows upward from `HERE`.  Every `:` definition,
`CREATE`, `VARIABLE`, or `ALLOT` advances `HERE`.

- **Lifetime:** permanent until `MARKER` or `FORGET`.
- **Reclaim:** `MARKER` saves HERE/LATEST; executing the marker word passes
  that pair to BIOS `DICT-ROLLBACK`. `FORGET name` rolls back to `name` and
  unlinks everything after it. Both clear cached bindings and rebuild the
  caller-backed index.
- **Region:** Bank 0 (system dictionary) or External RAM (userland
  dictionary, see §6).
- **Cost:** O(1) per allocation. Rollback is O(dictionary entries + index
  capacity), because it validates the chain, clears the bounded table, and
  rebuilds latest-first.

```forth
VARIABLE MY-DATA          \ 8 bytes at HERE, permanent
CREATE SCRATCH 256 ALLOT  \ 256 bytes at HERE, permanent
MARKER CLEAN              \ snapshot
: FOO  ... ;              \ compiles past HERE
CLEAN                     \ rewind — FOO is gone
```

**When to use:** kernel definitions, long-lived data structures,
anything that should survive until the next `MARKER`.

**When not to use:** temporary buffers, per-request scratch, anything
you want to free independently.

### 2.2 General reclaimable heap — `ALLOCATE`, `FREE`, `RESIZE`

`ALLOCATE` is a region-aware front end.  When external memory is present it
uses the XMEM free-list/bump allocator; otherwise it uses the Bank 0 first-fit
heap.  `FREE` and `RESIZE` inspect the address and route it back to the owning
allocator.

A Bank 0 allocation has a 24-byte header (next pointer, usable size, and
allocation canary) and an eight-byte-aligned payload of at least 16 bytes. Its
sorted free list coalesces adjacent blocks. An XMEM allocation rounds its
payload to eight bytes with the same minimum, stores an 8-byte total-size
prefix, and lets `XMEM-ALLOT?` normalize the complete block to its 16-byte
recyclable boundary. That final padding belongs to the live allocation and is
recovered by `FREE`.

- **Lifetime:** until explicitly `FREE`d.
- **Region:** XMEM when present; otherwise Bank 0 above `HERE` and below the
  data stack.
- **Cost:** `ALLOCATE` searches the selected allocator's free list first-fit
  and `FREE` walks it to the block's address, each O(n) in listed blocks; the
  XMEM path may fall back to an O(1) bump allocation.
- **Constraint:** intended for serialized core-0 use. The XMEM `ALLOCATE` path
  enforces `?CORE0`, but the current source does not put the same guard on raw
  XMEM allocation/free/reset, XMEM `FREE`, or the shared `_RS-OLD` write at the
  start of XMEM `RESIZE`. See the multicore discrepancy in §5.1.
- **Size contract:** requests must be strictly positive. Values that cannot be
  aligned and represented in a signed cell fail before heap or free-list state
  changes.

`DMA-ALLOCATE`, `DMA-FREE`, and `DMA-RESIZE` explicitly select the Bank 0
heap even when XMEM is present.  They are the correct lifetime/placement API
for DMA payloads and for persistent system metadata, such as module-registry
entries, that must survive `XMEM-RESET`.

On first Bank 0 allocation, `HEAP-SETUP` tile-aligns the system dictionary and
places `HEAP-BASE` `LATE-DICT-RESERVE` bytes above it.  That named 32 KiB
reserve is available to modules that must still compile into Bank 0 after heap
initialization; heap allocations begin above the reserve rather than occupying
live late-dictionary space.

An ordinary `ALLOCATE` result obtained while XMEM is present must not be kept
across `XMEM-RESET`; the reset reclaims the general XMEM region above
`XMEM-FLOOR`, with the free blocks listed there.  Choose the explicit Bank 0
API when reset-independent lifetime is required.

```forth
1024 ALLOCATE ABORT" OOM"   ( addr )
\ ... use addr ...
FREE                        \ return to free list
```

**Bank 0 diagnostic words:**

| Word | Stack | Purpose |
|------|-------|---------|
| `.HEAP` | `( -- )` | Print base, free bytes, fragments, largest block, safety check |
| `HEAP-FREE-BYTES` | `( -- u )` | Total free bytes across all fragments |
| `HEAP-FRAG` | `( -- n )` | Number of free-list nodes (fragmentation = n−1) |
| `HEAP-LARGEST` | `( -- u )` | Size of the largest contiguous free block |
| `.HEAP` | `( -- )` | Print heap summary including the active foreground `DS_FLOOR` |

**When to use:** objects with independent lifetimes, growable buffers
(via `RESIZE`), anything that doesn't fit the arena or dictionary model.

**When not to use:** tight loops that allocate/free rapidly (fragmentation
risk without an MMU to hide it), secondary cores (uses shared scratch
variables).

### 2.3 Bump Allocators — `XMEM-ALLOT`, `HBW-ALLOT`

Simple pointer-advance allocators for the two large memory regions.

#### XMEM (External RAM)

```forth
XMEM-ALLOT   ( u -- addr )   \ bump-allocate u bytes
XMEM-ALLOT?  ( u -- addr ior ) \ checked form; 0/-1 on failure
XMEM-RESET   ( -- )          \ checked reset to floor (bulk free)
XMEM-FREE    ( -- u )        \ bytes remaining
.XMEM        ( -- )          \ print status
XMEM?        ( -- flag )     \ hardware present?
```

XMEM also has a **free-list** for individual block reclaim.  When an
arena backed by XMEM is destroyed, its backing block is returned to
the XMEM free-list via `XMEM-FREE-BLOCK`.  The list runs in address
order, and a returned block joins the free block that ends where it starts
and the one that starts where it ends, as the Bank 0 heap's free list does,
so blocks freed apart serve one larger request later.  Subsequent
`XMEM-ALLOT` calls take the first listed block that fits, the lowest, before
falling back to the bump pointer. A joined block that ends at `XMEM-HERE`
goes back to the bump tail instead of the list: `XMEM-HERE` moves down to its
start, or to `XMEM-FLOOR` when that is higher, so it is the top of the
allocated span rather than a high-water mark.

A request can also ask for a larger power-of-two alignment through
`XMEM-ALLOT-ALIGNED?` and `XMEM-ALLOT-ALIGNED`, as `XBUFFER` asks for a
64-byte tile boundary; `XMEM-ALLOT`, `XMEM-ALLOT?` and `ALLOCATE` take the
same path asking for no boundary.
The first listed block that holds the request from such a boundary gives it
up, and the parts of the block below and past it stay listed. When no listed
block holds it, the request starts at the first boundary at or above
`XMEM-HERE`, and the bytes below that boundary are listed the way a freed
span is, but without going back to the tail, so they serve later requests;
a request that fits nowhere, a boundary past `XMEM-LIMIT` among them,
changes nothing. Allocation and free sizes are normalized upward to 16 bytes,
the size of a free-list node. First-fit reuse therefore splits only on
recyclable boundaries: padding is temporary space owned by the live
allocation and is recovered when the caller frees with its original request
size. The underlying `(XMEM-RESET)` lowers the pointer to the floor and drops
the free blocks listed above it along with the rest of that span. Free blocks
below the floor stay listed, and a block that reaches past the floor keeps
its part below; the list runs in address order, so one walk to the floor
finds where to cut it.

XMEM allocation sizes are strictly positive. `XMEM-ALLOT` aborts on an
invalid or out-of-range request, while `XMEM-ALLOT?` returns `0 -1`. Bounds
checks reject an impossible original request before normalizing it, then
compare the rounded request with `limit - current` before advancing the bump
pointer. `XMEM-FREE-BLOCK` similarly validates both the original and rounded
span before writing free-list metadata; it also requires the span to start on
a 16-byte boundary and to lie below `XMEM-HERE`, the top of the allocated
span, and, under `HEAP-LOCK`, to overlap no listed free block. A rejected span
aborts with the lock free and the list unchanged, and a caller cannot
manufacture a future node beyond the current bump frontier. Once userland is initialized, the same
pre-write validation rejects any returned span that intersects
`[U-DICT-BASE,U-DICT-LIMIT)`. Wholly reclaimed pre-init buffers below the
dictionary base remain valid free-list nodes.

These checks do not prove ownership: the source keeps no allocation ledger.
The overlap check refuses a repeated free and any span that reaches into a
listed free block, but a span inside a live allocation, or a live allocation
freed while another owner still uses it, cannot be told from a valid return.
Callers must pass each valid owned allocation exactly once. `XMEM-FREE` and
`.XMEM` report the unused bump tail only, not bytes available in the free list.
The floor bounds bulk reset and how far a free lowers `XMEM-HERE`; free-list
insertion does not refuse a span below `XMEM-FLOOR`, so it is not an ownership
barrier for persistent XBUF or dictionary-index storage.

**Floor protection:** `XMEM-FLOOR` is the lowest address to which the bump
allocator may reset, and the lowest to which a freed top block lowers
`XMEM-HERE`. Before userland it protects persistent kernel XMEM
allocations: `XBUF`, the dictionary index and the networking module call
`XMEM-FLOOR-RAISE ( -- )`, which raises the floor to `XMEM-HERE` under
`HEAP-LOCK`, once their storage is allocated. Userland initialization advances
it to `U-DICT-LIMIT`, thereby protecting both those earlier objects and the
complete dictionary interval.
The public `XMEM-RESET` is a deferred checked action whose underlying
primitive never reclaims below the floor. KDOS's action keeps the dictionary
index bound: a table that grew above the floor is bound again, in a free
block the reset kept below the floor when one holds it, or else at the floor,
which rises past it. The networking module wraps that action with a
credential-aware check: on an XMEM machine it acquires TLS ownership, throws
`TLS-CREDENTIAL-E-BUSY` if ownership is contended or any credential is
active, and otherwise performs the reset. When
XMEM is absent, `XMEM-RESET` remains a no-op and does not disturb Bank 0 or
dictionary state.

#### TLS credential allocations

`TLS-CREDENTIAL-POOL-INIT` makes one persistent caller-sized pool. Its logical
size is exactly `count * 184`; XMEM adds only the normal 16-byte allocation
normalization. The pool is then protected below `XMEM-FLOOR`.
`TLS-CREDENTIAL-POOL-INIT` returns `TLS-CREDENTIAL-E-ALLOC` when XMEM is
absent. The canonical 1 MiB Bank-0 layout cannot safely source-load the full
networking module after KDOS establishes its heap, so the credential layer
does not advertise a dictionary fallback that the enclosing module cannot
use.

Each credential's copied leaf-first concatenated DER chain has an independent
XMEM `ALLOCATE` lifetime above the floor. TLS `CertificateEntry` framing and
per-entry extension vectors are not stored in this allocation; the server
handshake synthesizes them while streaming the flight.
Provisioning zeroes the complete payload extent before copying the logical
bytes. Failure and `TLS-CREDENTIAL-DELETE` wipe that complete payload,
including allocator padding, before `FREE`. Deletion also wipes the 184-byte
record except for the nonzero generation retained to make old handles stale.
All active credentials must be deleted before an XMEM reset can proceed; the
pool itself survives the admitted reset.

#### HBW (Math RAM)

```forth
HBW-ALLOT    ( u -- addr )   \ bump-allocate u bytes
HBW-ALLOT?   ( u -- addr ior ) \ checked form; 0/-1 on ordinary overflow
HBW-RESET    ( -- )          \ reset pointer (bulk free)
HBW-TALIGN   ( -- )          \ align to 64-byte tile boundary
HBW-FREE     ( -- u )        \ bytes remaining
.HBW         ( -- )          \ print status
```

HBW is a pure bump allocator with no individual free.  It has no
free-list.  In practice, HBW arenas are short-lived tile/SIMD
scratch buffers, and HBW is large (3 MiB), so abandoned slivers
are tolerable.

When HBW is present, zero-byte and exact-fit allocations succeed. Allocation
returns the old pointer, advances by exactly the requested cell, and neither
aligns nor clears storage. When HBW is absent, every allocation request,
including zero bytes, fails. `HBW-RESET` resets only the shared pointer; stale
addresses and bytes remain usable and may alias later allocations. All callers
therefore share one cooperatively managed arena with no lock or owner.

The current `graphics.f` placement at `HBW-BASE + 0x200000` does not advance
`HBW-HERE` and can overlap an ordinary third-MiB allocation. It is not a hidden
reservation contract. Graphics using HBW or XMEM must receive caller-owned
storage or obtain it through the ordinary visible allocator and then program
the framebuffer base from that allocation; dedicated VRAM remains separate.
This is one target-source composition
change shared by emulator and simulator, not a backend semantic divergence;
implementation remains deferred until work resumes beyond the current
rich-terminal stop line.

The safe domain is a nonwrapping request no larger than the remaining mapped
span. The current source adds before a signed `>` bound check even though its
stack comment calls the request unsigned, so a high-cell request can wrap and
be accepted. `HBW-TALIGN` also performs no limit check and can cross a
non-64-aligned configured limit. Canonical 3 MiB HBW geometry is aligned. These
are documented source limitations, not permission to substitute a different
host allocator.

**When to use XMEM:** large datasets, file contents, network buffers,
map data — anything big that doesn't need 1-cycle latency.

**When to use HBW:** tile engine working buffers, SIMD scratch, any
data the tile engine or DMA will access.  HBW banks have 512-bit
tile-width ports with tile priority; Bank 0 accesses compete with the
CPU.

### 2.4 Arenas — `ARENA-NEW`, `ARENA-ALLOT`, `ARENA-DESTROY`

Region-based scoped allocation.  An arena pre-allocates a backing block
from any of the three regions, then provides O(1) bump allocation and O(1)
pointer reset within it. Destruction performs one backing-release dispatch;
its cost and reclamation behavior depend on the source. No per-object headers,
no internal free-list, no fragmentation within the arena.

Full specification: [arenas.md](arenas.md)

```
┌─────────────────────────────────────────────┐
│  Arena backing region                        │
│  ┌──────┬──────┬──────┬────────────────┐    │
│  │ obj1 │ obj2 │ obj3 │    free        │    │
│  └──────┴──────┴──────┴────────────────┘    │
│  ^base                ^ptr             ^end │
└─────────────────────────────────────────────┘
```

#### Core API

```forth
\ Example checked helpers (not built-in KDOS words)
: MUST-ARENA  ( size source -- arena )
    ARENA-NEW ABORT" arena fail" ;
: MUST-ARENA-AT  ( desc size source -- )
    ARENA-NEW-AT ABORT" arena fail" ;

\ Create
4096 A-HEAP MUST-ARENA CONSTANT scratch
CREATE my-desc 32 ALLOT                   \ or: user-placed descriptor
my-desc 4096 A-XMEM MUST-ARENA-AT

\ Use
scratch 256 ARENA-ALLOT   ( addr )        \ O(1) bump
scratch 128 ARENA-ALLOT   ( addr2 )       \ O(1) bump

\ Inspect
scratch ARENA-USED  ( bytes-consumed )
scratch ARENA-FREE  ( bytes-remaining )

\ Rewind
scratch ARENA-RESET                       \ all allocs logically freed, O(1)

\ Destroy
scratch ARENA-DESTROY                     \ backing freed, descriptor zeroed
```

#### Sources

| Constant | Value | Backing region |
|----------|-------|----------------|
| `A-HEAP` | 0 | General reclaimable `ALLOCATE`/`FREE` route (XMEM when present, otherwise Bank 0) |
| `A-XMEM` | 1 | External RAM (XMEM bump + free-list) |
| `A-HBW` | 2 | HBW math RAM (bump only) |

`ARENA-NEW` stores the caller's requested capacity, not the backing
allocator's normalized size. Backing allocation happens before the four
descriptor stores, so a later dictionary fault can leak the span.
`ARENA-NEW-AT` likewise trusts its caller-provided destination and can leak or
partially publish if a store faults; it does not reject reuse of a still-live
descriptor.

The normal bump-allocation domain is a positive representable request within
capacity. Current source aligns through wrapping `7 + -8 AND` and then uses a
signed `<` comparison. High-cell inputs can consequently round to zero or
wrap the pointer below base. This is an open source defect, not large-size
support.

#### Snapshots

```forth
scratch ARENA-SNAP       ( snap )         \ save pointer
  \ ... tentative work ...
  ok? IF DROP ELSE scratch SWAP ARENA-ROLLBACK THEN
```

Snapshot tokens are bare addresses. Rollback checks only that the value lies
in the inclusive descriptor interval; it accepts future and unaligned values
that were never returned by `ARENA-SNAP`.

#### Scoped Arena Stack

```forth
scratch ARENA-PUSH                        \ push onto 4-deep stack
  256 AALLOT                              \ allocate from current arena
ARENA-POP
```

This supports **allocation-polymorphic code** under one coordinated owner —
library words can call `AALLOT` without knowing which arena (or which region)
is current. `ARENA-STK` and `ARENA-SP` are runtime-global, not task-local;
parallel owners must pass distinct descriptors and call `ARENA-ALLOT`
directly.

#### Arena-Scoped Buffers

```forth
65536 A-XMEM MUST-ARENA CONSTANT map-arena
2 8 4096 map-arena ARENA-BUFFER arena-data \ only 8-byte data alignment
map-arena ARENA-DESTROY                    \ unregister and destroy backing
```

`ARENA-BUFFER` does not guarantee the 64-byte alignment required by tile
operations. Destruction unlinks the descriptor from `BUFFERS`, but its named
constant and 16-byte dictionary link remain; the old name is dangling.

**When to use:** any pattern where multiple allocations share a
lifetime — parse buffers, tile map scratch, per-task working memory,
transactional computation, undo stacks.

**When not to use:** objects with independent lifetimes (use the heap),
data that must persist across arena resets, objects that need `RESIZE`.

### 2.5 Userland Dictionary — `ENTER-USERLAND`

When external RAM is present, KDOS seals a dictionary interval above every
XMEM allocation that is live at userland initialization. By default the
remaining hardware-reported capacity is divided equally between the
dictionary and general XMEM; this preserves useful capacity on both sides
without encoding a machine-specific byte ceiling. A boot profile with a
measured general-allocation requirement may call `U-XMEM-RESERVE!` before the
first `ENTER-USERLAND`; the complementary dictionary limit is then derived
from that request. BIOS validates the complete physical interval before KDOS
publishes any partition cell, then leaves the low-level bound disarmed until
`ENTER-USERLAND` redirects `HERE` into the sealed interval. All subsequent
`:` definitions, `CREATE`, `VARIABLE`, etc. compile there instead of Bank 0.

```forth
ENTER-USERLAND      \ HERE → XMEM userland zone
REQUIRE networking.f \ batched module load compiles in XMEM
REQUIRE tools.f      \ tools compile in the same userland dictionary
LEAVE-USERLAND      \ HERE → Bank 0 system dictionary
```

This is the boundary used by standard autoexec: the KDOS core remains in
Bank 0, while `networking.f`, `tools.f`, and later user definitions occupy
XMEM.  System words remain accessible — dictionary search walks from LATEST
regardless of where HERE points.  LOAD, APP-LOAD, and REQUIRE use separate
sector-rounded transfer allocations and release them after evaluation,
including the guarded THROW path; compiled definitions remain in the userland
dictionary rather than in those temporary buffers.

A `HERE/LATEST` checkpoint owns one contiguous active zone. Every definition
removed by `DICT-ROLLBACK` must lie between its saved and current `HERE`, and
no retained header may lie there. If post-checkpoint definitions cross between
Bank 0 and userland, rollback rejects the pair before mutation; keep separate
markers or compiler transactions on the two sides of a zone transition.

The canonical autoexec loader currently violates that rule only on its failure
path. `_AUTOEXEC-RUN` enters `_MOD-LOAD-BODY` and saves the outer loader's
checkpoint while `HERE` is still in Bank 0; the repository `autoexec.f` then
executes `ENTER-USERLAND`. Normal completion is unaffected because it does not
request a rewind. If later source evaluation fails, `_LD-FAIL` instead tries to
restore that Bank-0 checkpoint while the external dictionary bounds remain
active. `DICT-ROLLBACK` rejects the saved address below the active external
base, and canonical startup then reports the secondary `Userland dictionary
full` abort rather than the original source failure. This is an open cross-zone
loader rollback defect, not evidence that the userland dictionary exhausted
its capacity.

The BIOS owns the write boundary, not just the reporting words. Before each
atomic emitted span writes, it proves that complete span fits within the
inclusive base and exclusive limit by subtraction. Exact fit is valid; an
overrun, wrap, or rewind below the base fails before that span's first byte and
before its `HERE` or `LATEST` publication. Composite compiler words may have
already published earlier individually checked spans, so checked source
owners retain their existing HERE/LATEST rollback obligation. A caught fault
in either Bank 0 or userland returns
standard dictionary-full exception `-8`, so its owning loader can unwind and
retry. Interactive userland code outside a `CATCH` receives `Userland
dictionary full`; the corresponding Bank-0 diagnostic remains `dictionary
overflow`. Even native `WORD` is checked because its transient counted string
is written at `HERE` without advancing it.

The partition policy proves nonempty spans, not useful minimum dictionary
capacity or alignment of a nonstandard external-memory end. For example, a
17-byte external region produces a one-byte user dictionary and a 16-byte
general reserve, then moves XMEM HERE/floor to the resulting misaligned limit.
Very large positive reserve rounding can cross the signed-cell boundary; the
later signed minimum check then aborts before partition publication. These are
current source edges rather than recommended machine profiles.

Among the partition and allocator cells, a late initialization failure can
update only the `_U-AVAILABLE` scratch before a later `ABORT"`; the published
base, limit, saved HERE, allocator HERE/floor, and done flag remain unchanged.
Before initialization, `.USERLAND` computes its displayed reserve from a zero
dictionary limit and therefore prints the absolute external end. The display
is capacity-meaningful only after the partition is sealed. Entry and leave are
shared ordered state transitions, not locked transactions against corrupted
public cells or concurrent callers.

---

## 3. Memory Lifetime Hierarchy

```
Lifetime         Strategy           Reclaim             Region
────────────────────────────────────────────────────────────────
Permanent        Dictionary         MARKER / FORGET     Bank 0 / XMEM
Long-lived       General heap ALLOCATE  FREE            XMEM / Bank 0
Scoped           Arena              ARENA-DESTROY*      General / XMEM / HBW
Transactional    Arena + snapshot    ARENA-ROLLBACK      Any
Ephemeral        Bump (raw)         XMEM-RESET /        XMEM / HBW
                                    HBW-RESET
```

`*` Arena destruction immediately reclaims general and raw-XMEM backing, but
HBW backing remains abandoned until `HBW-RESET`.

The discipline is: **choose the shortest lifetime that fits**.

- If the data outlives the current operation → dictionary or heap.
- If it dies with the current operation → arena.
- If it dies with the current transaction → arena + snapshot.
- If it dies with the entire session → bump reset.

Arenas cover the vast majority of real workloads.  The heap exists for
the cases where objects have truly independent lifetimes.  The
dictionary is for code and long-lived data.

---

## 4. Fragmentation: Why It Matters Here

On a system with an MMU, external fragmentation is invisible — the OS
maps scattered physical pages behind contiguous virtual addresses.
**The Megapad-64 has no MMU.**  If the heap fragments into 100 small
blocks with no large contiguous region, a big allocation fails even
though the total free bytes are sufficient.  There is no virtual
memory to paper over it.

The defenses:

1. **Arenas eliminate fragmentation within their scope.**  Bump
   allocation can't fragment.  When the arena is destroyed, 100% of
   its backing is returned as a single contiguous block.

2. **Freed blocks coalesce.**  The Bank 0 heap and the XMEM free list both
   merge a freed block with the free blocks on either side (forward +
   backward coalescing), and a freed XMEM block that reaches `XMEM-HERE`
   goes back to the bump tail.  These policies keep fragmentation bounded
   for well-behaved alloc/free patterns.

3. **HEAP-FRAG tells you the truth.**  A perfectly defragmented heap
   has `HEAP-FRAG` = 1 (one large free block).  Higher values mean
   the free list has been split.  Monitor this during development.

4. **XMEM and HBW have bump allocation paths.** No fragmentation is
   possible within the bump region.  The XMEM free list can still hold
   holes between live blocks, which close as those blocks are freed;
   `XMEM-RESET` returns the span above `XMEM-FLOOR` to the bump region and
   keeps the free blocks listed below it.

**The system pushes you toward arenas precisely because arenas cannot
fragment.**  This is the correct default on a machine with no virtual
memory.

---

## 5. Multicore Memory Model

The Megapad-64 has 4 full cores and up to 12 micro-cores (3 clusters
of 4).  There is no hardware cache coherency protocol.  All cores
share the same physical address space.  Of the allocators, only the
external-memory allocator locks its shared state.

### 5.1 The Concurrency Contract

The Bank 0 heap and the arena constructors use shared scratch
`VARIABLE`s (`A-PREV`, `A-CURR`, `A-SIZE`, `AR-SZ`, `AR-SRC`, `AR-BLK`).
Two cores running them at once would corrupt these variables and
silently destroy the free list, so their words are core-0 only.

The external-memory allocator serializes its state instead. `XMEM-HERE`,
`XMEM-FLOOR`, the XMEM free list and the list's search scratch (`FL-PREV`,
`FL-CURR`, `FL-PPREV`, `FL-NEED`, `FL-MASK`) change only while a core holds
`HEAP-LOCK`, hardware spinlock 3: `(XMEM-ALLOT)` holds it across its
free-list search and its take from a listed block or the tail,
`XMEM-FREE-BLOCK` and `(XMEM-RESET)` across their writes, `XMEM-FLOOR-RAISE`
from its read of `XMEM-HERE` to its write of the floor, and `USERLAND-INIT` from its read of `XMEM-HERE` until it
has pushed `XMEM-HERE` and `XMEM-FLOOR` to the sealed dictionary limit, so no
allocation on another core lands in the dictionary zone; its refusals release
the lock before they abort. `XBUF`, the dictionary index and the networking
module raise the floor through `XMEM-FLOOR-RAISE`, so a free on another core
cannot lower `XMEM-HERE` between the read and the write and leave the floor
above it. `XMEM-ALLOT?` and `XMEM-ALLOT-ALIGNED?` allocate through
`(XMEM-ALLOT)`, and `XMEM-ALLOT` and `XMEM-ALLOT-ALIGNED` through those two. Any core may allocate and
free through these words; system modules whose words run on any core, such
as `chiplet.f`, take their memory this way. A caller must not hold
`HEAP-LOCK` around one of them: the spinlock grants a lock its own core
holds already without counting depth, so the inner release would end the
outer critical section.

Bank-0 allocation paths enforce `?CORE0`, as does the XMEM branch of public
`ALLOCATE`. Public XMEM `FREE` reaches the locked raw free, while XMEM
`RESIZE` writes shared `_RS-OLD` before its nested `ALLOCATE` performs the
guard. Thus the table below states the caller contract, not a claim that
every entry currently self-enforces it; the `RESIZE` discrepancy remains
open.

| Core-0 only | Why |
|---|---|
| `ALLOCATE`, `FREE`, `RESIZE` | Shared XMEM/Bank 0 allocator state + scratch |
| `DMA-ALLOCATE`, `DMA-FREE`, `DMA-RESIZE` | Shared Bank 0 heap free-list + scratch |
| `ARENA-NEW`, `ARENA-NEW-AT` | Uses AR-SZ, AR-SRC, AR-BLK |
| `ARENA-DESTROY` | Calls `FREE` or `XMEM-FREE-BLOCK` |

| Safe on any core with an exclusively owned descriptor | Why |
|---|---|
| `ARENA-ALLOT`, `ARENA-ALLOT?` | Pure stack + one arena-local pointer |
| `ARENA-FREE`, `ARENA-USED` | Read-only |
| `ARENA-RESET`, `ARENA-SNAP`, `ARENA-ROLLBACK` | Read or write only the owned descriptor |
| `@`, `!`, `C@`, `C!`, `MOVE`, `FILL` | Direct memory access |

`ARENA-PUSH`, `ARENA-POP`, `CURRENT-ARENA`, and `AALLOT` use one global
four-cell `ARENA-STK` plus `ARENA-SP`. They are unsynchronized, not task-local,
and not automatically unwound on abort. They must not be used as concurrent
per-core arena selection.

### 5.2 The Pattern: Core 0 as Memory Manager

Core 0 is the system's software MMU.  It performs the three MMU
functions — allocate, map, and protect — explicitly at task setup
time rather than implicitly on every memory access:

```forth
\ ── Core 0: set up ──
4096 A-XMEM MUST-ARENA CONSTANT c1-arena
4096 A-XMEM MUST-ARENA CONSTANT c2-arena
4096 A-XMEM MUST-ARENA CONSTANT c3-arena

\ ── Core 0: dispatch ──
' task1 1 CORE-RUN                          \ map (hand arena to core)
' task2 2 CORE-RUN
' task3 3 CORE-RUN
BARRIER                                     \ wait for all cores

\ ── Core 0: tear down ──
c1-arena ARENA-DESTROY                      \ reclaim
c2-arena ARENA-DESTROY
c3-arena ARENA-DESTROY
```

```forth
\ ── Secondary core: task body ──
: task1  ( -- )
    c1-arena 256 ARENA-ALLOT                \ direct private-descriptor bump
    ( ... compute ... ) ;
```

Each core writes only to its own descriptor and backing span. The lifecycle
still requires arena creation before dispatch and destruction after the
barrier; the global current-arena stack is deliberately not involved.

This is equivalent to an MMU that maps a private virtual address space
per process — but the "mapping" happens once at dispatch time in
software, costs zero cycles per memory access, and the programmer sees
exactly which bus the memory is on.

### 5.3 Micro-Core Clusters

Micro-core clusters share a 1 KiB scratchpad (`SPAD`) and a hardware
barrier.  For cluster workloads, core 0 can pre-allocate an HBW arena
and pass it to the cluster lead, which distributes sub-regions to
micro-cores:

`SPAD` is caller-relative cluster storage, not a portable core-0 address.
Current Python micro-cores provide byte access modulo 1 KiB, whereas current
RTL indexes `addr[9:3]` and transfers whole qwords, so KDOS byte words
`SPAD-C@` and `SPAD-C!` are not yet cross-backend qualified. Full-core access
has no legitimate cluster-local target. The hosted one-core simulator returns
the architectural sentinel but deliberately leaves it unmapped rather than
preserving an emulator fall-through alias.

```forth
\ Core 0: allocate HBW scratch for cluster 0
4096 A-HBW MUST-ARENA CONSTANT cl0-arena

\ Cluster lead (core 4): split among 4 micro-cores
: cluster-task  ( -- )
    cl0-arena 1024 ARENA-ALLOT   ( my-scratch )
    ( ... cluster lead distributes disjoint slices ... ) ;
```

---

## 6. The Userland Boundary

KDOS splits XMEM into two zones:

```
XMEM region:
  ┌──────────────────────────────┐  EXT-MEM-BASE
  │  BIOS dictionary index       │  first table, capacity-derived
  ├──────────────────────────────┤
  │  Other pre-init XBUF/loader  │
  ├──────────────────────────────┤  U-DICT-BASE
  │  Userland dictionary         │  ← HERE when ULAND=1
  │  (capacity-derived)          │
  ├──────────────────────────────┤  U-DICT-LIMIT = XMEM-FLOOR
  │  XMEM general allocator      │  ← XMEM-ALLOT / arenas
  │  (default or chosen reserve) │
  └──────────────────────────────┘  XMEM-LIMIT
```

The one-shot KDOS initializer reserves at most 1/128 of the free XMEM tail
above `XMEM-HERE` for the first table of the BIOS dictionary index, rounded down to a
power-of-two number of 16-byte slots. Reclaimed free-list bytes are not part of
this sizing input. The canonical 128 MiB arrangement uses 1 MiB. `XMEM-FLOOR`
protects that table, later kernel allocations, and the dictionary from
`XMEM-RESET`. When the index holds three quarters of its slots, KDOS doubles
it with a table from the XMEM allocator, taking at most half of the free bump
tail, and returns the old table to the free list
([dictionary-acceleration.md](dictionary-acceleration.md#growth)). The userland
interval is sealed by `USERLAND-INIT`, normally lazily on the first
`ENTER-USERLAND`, and is not reclaimable by the XMEM allocator.
`LEAVE-USERLAND` disables the active BIOS bounds and switches `HERE` back to
Bank 0 without affecting either XMEM side. `XMEM-INIT` is a boot-only
one-shot; use `XMEM-RESET` for the supported post-boot reset.

The module registry deliberately does not live in either XMEM zone.  Its
stable exact-ID entries and any grown bucket vector use the Bank 0 heap through
private `DMA-ALLOCATE`/`DMA-FREE` wrappers, so registrations made before or
after entering userland remain valid across `XMEM-RESET`.

The `XBUF` word allocates data buffers preferring XMEM (to conserve
Bank 0 dictionary space), then advances the floor:

```forth
16384 XBUF my-data   \ lives in XMEM, protected from XMEM-RESET
```

Publication is not transactional: on an XMEM system, allocation precedes the
`CONSTANT` definition and floor advance. A later dictionary-publication fault
can therefore leak an allocated block below the old floor. Boot composition
must leave dictionary room for the definition; this remains an open failure
atomicity gap rather than an implied rollback guarantee.

---

## 7. Quick Reference

### Creating Memory

| Need | Word | Region | Lifetime |
|------|------|--------|----------|
| Permanent definition | `: FOO ... ;` | Bank 0 / userland | Until `MARKER`/`FORGET` |
| Permanent variable | `VARIABLE X` | Bank 0 / userland | Until `MARKER`/`FORGET` |
| Permanent buffer | `CREATE BUF 256 ALLOT` | Bank 0 / userland | Until `MARKER`/`FORGET` |
| General reclaimable object | `256 ALLOCATE` | XMEM when present; otherwise Bank 0 | Until `FREE` |
| Explicit Bank 0 object | `256 DMA-ALLOCATE` | Bank 0 | Until `DMA-FREE` |
| Scoped scratch | `4096 A-HEAP ARENA-NEW` | Any | Until `ARENA-DESTROY` |
| Temp arena (no dict leak) | `desc 4096 A-XMEM ARENA-NEW-AT` | Any | Until `ARENA-DESTROY` |
| Raw bump (XMEM) | `4096 XMEM-ALLOT` | XMEM | Until `XMEM-RESET` |
| Raw bump (HBW) | `4096 HBW-ALLOT` | HBW | Until `HBW-RESET` |
| Tile scratch (XMEM) | `16384 XBUF name` | XMEM | Permanent (floor-protected) |

### Freeing Memory

| Strategy | Word | Cost | Scope |
|----------|------|------|-------|
| Dictionary rewind | `CLEAN` (marker word) | O(dictionary + index capacity) | Contiguous active-zone history after marker |
| Individual heap free | `addr FREE` | O(n) | One block |
| Arena destroy | `arena ARENA-DESTROY` | One backing-release dispatch | Entire arena where the source supports reclaim |
| Arena reset | `arena ARENA-RESET` | O(1) | All arena allocs (keeps backing) |
| Arena rollback | `arena snap ARENA-ROLLBACK` | O(1) | Allocs after snapshot |
| Checked bulk XMEM reset | `XMEM-RESET` | O(free blocks listed below the floor) | All XMEM above floor, only when no TLS credential is active; no-op without XMEM |
| Bulk HBW reset | `HBW-RESET` | O(1) | All HBW |

### Inspecting Memory

| Word | Output |
|------|--------|
| `.MEM` | Full system memory summary (dictionary, heap, HBW, XMEM, buffers, stack) |
| `.HEAP` | Heap base, free bytes, fragment count, largest block, safety flag |
| `.HBW` | HBW base, size, used, free |
| `.XMEM` | XMEM base, size, used, free |
| `.ARENA` | Per-arena: base, size, used, free, source name |
| `.USERLAND` | Userland mode, base, used, free |
| `STACK-BOUNDS@` | Read the active context's four hardware stack bounds (`ds-floor ds-top rs-floor rs-top`) |
| `HEAP-FRAG` | Number of free-list fragments |

---

## 8. Design Principles

### 8.1 Transparency Over Abstraction

Every address is physical.  Every allocator tells you which bus your
memory is on.  Every cost is visible.  There is no TLB hiding a
6-cycle XMEM access behind the same syntax as a 1-cycle Bank 0 access.

This is deliberate.  On a power-user Forth machine, the programmer is
trusted to make the right choice — but only if they have the information.
The three-region model isn't a limitation to be hidden; it's the
performance model to be exploited.

### 8.2 Arenas as the Default

The heap exists for objects with independent lifetimes.  But most
allocations don't have independent lifetimes — they're scratch for an
operation, buffers for a parse, working memory for a task.  Arenas
capture this directly:

- O(1) allocation (bump a pointer, no header overhead per object)
- O(1) deallocation (reset the pointer or free one backing block)
- Zero fragmentation within the arena
- Trivial accounting (`ARENA-USED` = one subtraction)

On a machine with no MMU, where fragmentation is a real and
unrecoverable failure mode, defaulting to arenas is not a preference —
it's a survival strategy.

### 8.3 Core 0 as Software MMU

An MMU performs allocation, mapping, and protection implicitly on every
memory access.  Core 0 performs the same three functions explicitly at
task dispatch time:

| MMU function | Core 0 equivalent | When |
|---|---|---|
| Page allocation | `ARENA-NEW` | Setup time |
| Address mapping | `WAKE-CORE` (pass arena base) | Dispatch time |
| Coordination guard | `?CORE0` | Enforced on shared allocator lifecycle calls |
| Object bounds | Arena bump check | Intended per allocation; signed/wrapping source defects remain |

The cost of a hardware MMU is attached to translation: a TLB hit is commonly
part of the access pipeline, while a miss may require a page walk. The cost of
the core-0 model is paid at task setup and teardown instead of performing a
translation lookup for every ordinary access. Exact IPC impact depends on the
concrete MMU, scalar pipeline, cache and workload; the old fixed 50% estimate
is not a current measurement and is not part of the architectural argument.

### 8.4 Predictable Timing

Every allocation strategy on the system has a known worst-case cost:

| Strategy | Worst case |
|----------|-----------|
| Dictionary `ALLOT` | O(1) — advance HERE |
| Arena `ARENA-ALLOT` | O(1) — advance ptr, bounds check |
| HBW/XMEM bump | O(1) — advance pointer, bounds check |
| XMEM bump with free-list | O(n) where n = freed arena blocks |
| General `ALLOCATE` | O(n) selected free-list search; XMEM may fall back to O(1) bump allocation |
| General `FREE` | O(1) XMEM free-list prepend, or O(n) Bank 0 sorted insert + coalesce |
| `DMA-ALLOCATE` / `DMA-FREE` | O(n) Bank 0 free-list search / sorted insert + coalesce |

For real-time workloads (tile engine, NIC frame assembly), only the
O(1) paths are acceptable.  The system is designed so that the fast
paths are the natural ones and the O(n) paths are reserved for setup
and teardown.

### 8.5 No Garbage Collection

Arenas are a deliberate alternative to GC.  The programmer scopes
lifetimes explicitly.  There are no type tags, no tracing, no stop-
the-world pauses, no write barriers, no finalisers.  The programmer
knows what's in the arena because they put it there.

This is a Forth value: the programmer sees everything, controls
everything, and accepts responsibility for everything.  Memory
management is not something that happens to you — it's something
you do.

---

## 9. Common Patterns

### 9.1 File Processing

```forth
: PROCESS-FILE  ( -- )
    8192 A-HEAP ARENA-NEW ABORT" OOM"
    DUP 4096 ARENA-ALLOT           ( arena buf )
    S" data.txt" READ-FILE
    ( ... parse buf ... )
    ARENA-DESTROY ;                \ backing reclaimed; descriptor remains
```

### 9.2 Tile Map with Undo

```forth
65536 A-XMEM MUST-ARENA CONSTANT map-arena

: TRY-BRUSH  ( x y tile -- )
    map-arena ARENA-SNAP
    ( ... paint into arena-backed tile buffer ... )
    ESCAPE? IF
        map-arena SWAP ARENA-ROLLBACK     \ undo
    ELSE
        DROP                               \ commit
    THEN ;
```

### 9.3 Per-Core Parallel Workload

```forth
VARIABLE c1-work
VARIABLE c2-work
VARIABLE c3-work

: SETUP-CORES  ( -- )
    4096 A-XMEM ARENA-NEW ABORT" OOM" c1-work !
    4096 A-XMEM ARENA-NEW ABORT" OOM" c2-work !
    4096 A-XMEM ARENA-NEW ABORT" OOM" c3-work ! ;

: TEARDOWN-CORES  ( -- )
    c1-work @ ARENA-DESTROY
    c2-work @ ARENA-DESTROY
    c3-work @ ARENA-DESTROY ;

: PARALLEL-COMPUTE  ( -- )
    SETUP-CORES
    ' worker1 1 CORE-RUN
    ' worker2 2 CORE-RUN
    ' worker3 3 CORE-RUN
    BARRIER
    TEARDOWN-CORES ;
```

### 9.4 Region-Agnostic Library Code

```forth
: BUILD-INDEX  ( n -- addr )
    8 * AALLOT                     \ uses whatever arena is current
    ( ... populate ... ) ;

\ Caller chooses the region:
my-xmem-arena ARENA-PUSH
  1024 BUILD-INDEX                 \ index in XMEM
ARENA-POP
```

### 9.5 Temporary Arena in a Loop (No Dictionary Leak)

```forth
CREATE LOOP-DESC 32 ALLOT          \ one 32-byte descriptor, reused

: ITER  ( -- )
    LOOP-DESC 4096 A-HEAP ARENA-NEW-AT ABORT" OOM"
    LOOP-DESC 256 ARENA-ALLOT      ( scratch )
    ( ... work ... )
    LOOP-DESC ARENA-DESTROY ;

\ Safe to call ITER 10,000 times — no dictionary growth
```

### 9.6 Choosing the Right Strategy

```
Need temporary scratch for one operation?
  └─ Arena  (ARENA-NEW / ARENA-DESTROY)

Need multiple objects with independent lifetimes?
  └─ Reclaimable allocation  (ALLOCATE / FREE)

Need permanent data or code?
  └─ Dictionary  (ALLOT / CREATE / :)

Need large storage with moderate latency?
  └─ XMEM arena  (A-XMEM)

Need HBW working storage with one shared lifetime?
  └─ HBW arena  (A-HBW; individual destroy abandons backing until HBW-RESET)

Need a tile-engine-aligned buffer?
  └─ BUFFER / HBW-BUFFER, or explicitly prove a manually aligned arena address

Running on a secondary core?
  └─ Arena only  (ARENA-ALLOT / AALLOT)
```

---

## 10. Diagnostic Workflow

When debugging memory issues, use this sequence:

```forth
.MEM                   \ overview: dict, heap, HBW, XMEM, buffers, stack
.HEAP                  \ heap detail: fragmentation, largest block, active DS_FLOOR
STACK-BOUNDS@ . . . .  \ active rs-top, rs-floor, ds-top, ds-floor
HEAP-FRAG .            \ 1 = perfect, higher = fragmented
my-arena .ARENA        \ per-arena utilisation
.USERLAND              \ userland dict usage
```

Hardware stack bounds enforce the heap/stack boundary on every push:
`HEAP-SETUP`, `(BANK0-ALLOCATE)`, `(BANK0-FREE)`, and `(BANK0-RESIZE)` update
core 0 foreground `DS_FLOOR` via `STACK-FLOOR!` to the live Bank-0 heap top
plus `/ALLOC-HDR` plus `STACK-RESERVE` (128 bytes), and `(BANK0-ALLOCATE)`
refuses any allocation whose new floor would pass `SP@`. Crossing `DS_FLOOR`
traps immediately with `-3` before reaching live heap memory.

If `HEAP-FRAG` is growing over time, you have a fragmentation problem.
Switch the affected workload to arenas — arenas cannot fragment.

---

## 11. Glossary

| Term | Meaning |
|------|---------|
| **Bank 0** | 1 MiB on-chip BRAM at address 0.  Holds BIOS, dictionary, heap, stacks. |
| **XMEM** | External RAM (HyperRAM/SDRAM).  Large, higher latency.  Starts at 0x0010_0000. |
| **HBW** | High-Bandwidth math RAM.  3 MiB on-chip BRAM at 0xFFD0_0000.  512-bit tile ports. |
| **Arena** | Pre-allocated region with O(1) bump allocation and O(1) pointer reset; destruction is source-dependent. |
| **Bump allocator** | Advances a pointer; no individual free.  Cannot fragment. |
| **Free-list** | Linked list of available blocks.  First-fit search.  Can fragment. |
| **Coalescing** | Merging adjacent free blocks to reduce fragmentation. |
| **XMEM floor** | Pointer below which `XMEM-RESET` will not reclaim.  Protects kernel data. |
| **Userland zone** | Capacity-derived, BIOS-bounded XMEM dictionary interval for networking, tools, and user-loaded code. |
| **Descriptor** | 32-byte arena metadata: base, size, ptr, source. |
| **?CORE0** | Runtime guard that aborts if `COREID` ≠ 0.  Protects shared-state allocators. |
