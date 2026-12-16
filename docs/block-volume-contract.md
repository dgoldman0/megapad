<!-- SPDX-FileCopyrightText: 2025-2026 Daniel Goldman -->
<!-- SPDX-License-Identifier: CC-BY-4.0 -->
# Block-device, volume, and partition contract

This document defines the KDOS storage-object ABI used by filesystems and by
future VFS instances.  It sits above the byte-addressed controller contract in
`storage-controller-contract.md`: a block device binds one physical media
generation, while a volume exposes a validated half-open slice of that block
device.

All sizes and offsets below are ABI.  Callers allocate the objects; KDOS
initializes and validates them.  Multi-byte object fields are native 64-bit
cells unless a field is explicitly described as bytes.

## Constants and ownership

| Constant | Value | Meaning |
| --- | ---: | --- |
| `STORAGE-ABI` | 1 | Object ABI version |
| `/BLOCK-DEVICE` | 128 | Bytes in one block-device descriptor |
| `/VOLUME` | 144 | Bytes in one volume descriptor |
| `SECTOR` | 512 | Logical sector size supported by this backend |
| `PART-WORKSPACE-MIN` | 5120 | Minimum caller-owned partition workspace |

`BD-OPEN-UNIT` creates one block-device reference to the medium currently
attached to a storage unit: unit 0 (`BOOT-UNIT`), the boot disk; unit 1
(`SETTINGS-UNIT`), the settings disk; unit 2 (`SYSTEM-UNIT`), the system
disk; or unit 3 (`USER-UNIT`), the user disk.  `BD-OPEN` is unit 0.  A
device's reads, writes, flushes and staleness all address its own unit.  The
settings disk's and the system disk's media are write-protected, so their
devices carry `VOL-F-READONLY`.  `VOL-RAW`, `VOL-SLICE`, and successful
partition discovery create volume references and increment the parent block
device's reference count.  `VOL-CLOSE` clears one volume and releases that
reference.  `BD-CLOSE` refuses to clear a block device while any volume still
refers to it.

Close operations are idempotent for already-invalid objects.  A caller must
not copy a live descriptor byte-for-byte: cookies and reference ownership
belong to the original object address.

Validation is structural and does not span-preflight an arbitrary descriptor
pointer or the nested parent pointer stored in a volume. A null pointer is
handled by the public validators, but an otherwise forged, truncated,
read-only, crossing, or unmapped object may fault while being inspected or
cleared. `BD.REFS` increments and decrements use unchecked wrapping cell
arithmetic. Copying authority can therefore double-release a parent or
underflow/overflow its count; the wrapping cookie allocator also has an ABA
horizon after `2^64-1` nonzero identities. Callers provide and protect the
complete object extents rather than relying on these words as safe pointer
probes.

A descriptor destination is caller-owned lifecycle state, not arbitrary
uninitialized storage.  Before its first construction it must be zero-filled;
on later construction it may instead contain the same caller's live object,
which the constructor will replace according to the operation's transactional
rules.  Likewise, every slot passed to a partition scanner must be either
zero-filled or an original live volume owned by that caller.  This lets
replacement and failure release parent references without interpreting random
bytes as an object.

Descriptor construction, rebinding, selection, and close are management-plane
operations.  Callers serialize them on core 0 (or with their own enclosing
administrative lock) and must not race them against I/O using the same object.
The public partition scanners provide that serialization internally.  Once
objects are stable, `BD-READ`/`WRITE`/`FLUSH` and volume I/O serialize complete
controller requests through the checked block lock; filesystem bindings add
their own cache/namespace locking above that boundary.

## Block-device ABI

| Offset | Bytes | Field | Public reader | Meaning |
| ---: | ---: | --- | --- | --- |
| 0 | 8 | magic | — | `BLOCK-DEVICE-MAGIC` when valid |
| 8 | 8 | ABI | — | `STORAGE-ABI` |
| 16 | 8 | cookie | `BD.COOKIE` | Nonzero object identity |
| 24 | 8 | backend kind | — | 1 for the Megapad controller |
| 32 | 8 | backend identity | `BD.UNIT` | The controller: its storage unit plus one; `BD.UNIT` gives the unit |
| 40 | 8 | media generation | `BD.MEDIA-GEN` | Attachment generation captured at open |
| 48 | 8 | sector size | `BD.SECTOR-SIZE` | 512 |
| 56 | 8 | sector count | `BD.SECTORS` | Exact attached capacity |
| 64 | 8 | capabilities | `BD.CAPS` | Controller capabilities captured at open |
| 72 | 8 | flags | `BD.FLAGS` | Includes `VOL-F-READONLY` when writes are unavailable |
| 80 | 8 | synchronization kind | — | Backend synchronization contract |
| 88 | 8 | volume references | `BD.REFS` | Address of the mutable reference-count cell |
| 96 | 8 | last ior | — | Diagnostic result from the last submitted operation |
| 104 | 8 | last completed | — | Confirmed sectors from the last submitted operation |
| 112 | 8 | last LBA | — | Diagnostic accepted-request LBA |
| 120 | 8 | last count | — | Diagnostic accepted-request sector count |

`BD-VALID?` requires the magic, ABI, nonzero cookie, 512-byte sector size,
nonzero capacity, and all mandatory controller capabilities.  The mandatory
mask is `BD-REQUIRED-CAPS = 0x79`: read, precise result, completion counter,
media generation, and atomic generation guard.  Write and flush remain
discoverable rather than mandatory so read-only backends can be represented.

The public block-device words are:

| Word | Stack effect | Contract |
| --- | --- | --- |
| `BD-OPEN-UNIT` | `( bd unit -- ior )` | Clear and bind a descriptor to the unit's current attachment |
| `BD-OPEN` | `( bd -- ior )` | `BD-OPEN-UNIT` on the boot disk, unit 0 |
| `BD.UNIT` | `( bd -- unit )` | The storage unit a descriptor addresses |
| `UNIT-DISK?` | `( unit -- flag )` | Whether the unit holds a medium |
| `BD-CLOSE` | `( bd -- ior )` | Clear an unreferenced descriptor; return busy while volumes exist |
| `BD-VALID?` | `( bd -- flag )` | Validate permanent descriptor structure and capabilities |
| `BD-STALE?` | `( bd -- flag )` | Compare the saved attachment generation with the controller |
| `BD-READ` | `( dma lba count bd -- completed ior )` | Guarded read into DMA memory |
| `BD-WRITE` | `( dma lba count bd -- completed ior )` | Guarded write from DMA memory |
| `BD-FLUSH` | `( bd -- ior )` | Guarded durability barrier |

## Volume ABI

| Offset | Bytes | Field | Public reader | Meaning |
| ---: | ---: | --- | --- | --- |
| 0 | 8 | magic | — | `VOLUME-MAGIC` when valid |
| 8 | 8 | ABI | — | `STORAGE-ABI` |
| 16 | 8 | cookie | `VOL.COOKIE` | Nonzero object identity |
| 24 | 8 | block device | `VOL.BD` | Parent descriptor address |
| 32 | 8 | block cookie | `VOL.BD-COOKIE` | Parent identity captured at creation |
| 40 | 8 | media generation | `VOL.MEDIA-GEN` | Parent generation captured at creation |
| 48 | 8 | base LBA | `VOL.BASE` | First parent-sector LBA in the slice |
| 56 | 8 | sector count | `VOL.SECTORS` | Length of the slice |
| 64 | 8 | sector size | `VOL.SECTOR-SIZE` | Inherited from the parent |
| 72 | 8 | flags | `VOL.FLAGS` | Inherited access flags |
| 80 | 8 | scheme | `VOL.SCHEME` | `RAW`, `MBR`, or `GPT` |
| 88 | 8 | index | `VOL.INDEX` | Zero-based source-table slot; zero for raw |
| 96 | 8 | MBR type | — | Partition type byte widened to a cell; zero otherwise |
| 104 | 16 | GPT type GUID | — | Raw 16-byte type GUID; zero for non-GPT volumes |
| 120 | 16 | GPT unique GUID | — | Raw 16-byte unique GUID; zero for non-GPT volumes |
| 136 | 8 | attributes/boot | — | GPT attributes, or MBR boot marker 0/`0x80` |

Scheme values are `VOL-SCHEME-RAW = 0`, `VOL-SCHEME-MBR = 1`, and
`VOL-SCHEME-GPT = 2`.  `VOL-F-READONLY = 1` is the currently defined access
flag.

`VOL-VALID?` validates the volume and its parent, requires the saved parent
cookie to match, and revalidates the complete slice against the parent
capacity.  `VOL-STALE?` additionally requires both saved generations to match
and asks the parent whether its attachment is still current.

The public volume words are:

| Word | Stack effect | Contract |
| --- | --- | --- |
| `VOL-SLICE` | `( base length scheme index bd vol -- ior )` | Construct one validated bounded slice |
| `VOL-RAW` | `( bd vol -- ior )` | Construct the identity slice `[0, BD.SECTORS)` |
| `VOL-CLOSE` | `( vol -- ior )` | Clear the volume and release its parent reference |
| `VOL-VALID?` | `( vol -- flag )` | Validate object identity, parent identity, and bounds |
| `VOL-STALE?` | `( vol -- flag )` | Validate the complete attachment-generation chain |
| `VOL-READ` | `( dma lba count vol -- completed ior )` | Read relative sectors from the slice |
| `VOL-WRITE` | `( dma lba count vol -- completed ior )` | Write relative sectors to the slice |
| `VOL-FLUSH` | `( vol -- ior )` | Flush through the parent block device |

Volume I/O translates a relative request only after validation:

```text
parent_lba = VOL.BASE + relative_lba
```

The range predicate is deliberately subtraction-based and treats cells as
unsigned.  A request is valid exactly when `count > 0`, `count <= length`, and
`lba <= length - count`.  Thus the sector ending exactly at the volume's end
is valid, zero-length requests are invalid, and arithmetic wraparound cannot
turn an out-of-range request into an accepted one.

## Singleton compatibility binding

`BOOT-BD` and `BOOT-RAW-VOLUME` are KDOS-global, runtime-local raw recovery
singletons on the boot disk, unit 0. `FS-VOLUME` points either to that raw
volume or to a caller-selected validated volume. This is a compatibility
binding for ordinary KDOS file paths; it does not replace independently owned
volumes used by Akashic VFS instances.

`STORAGE-OPEN` attempts `VOL-CLOSE`, then `BD-CLOSE`, discards both close
results, and only then attempts `BD-OPEN`. Replacement is destructive and is
not rolled back if a later step fails. In particular, an extra live volume can
make the block close busy after the raw singleton has already been cleared;
the subsequent open then returns `BD-E-BUSY` while that extra volume and block
remain live. The word publishes a new raw volume on success but does not clear
`FS-OK`; a direct management caller must invalidate filesystem cache state
before rebinding. `FS-VOLUME!` instead validates a current volume, publishes
its pointer, and clears `FS-OK`. It borrows the descriptor without incrementing
the parent reference count, so its owner must keep it live until selection
changes.

`SETTINGS-BD` and `SETTINGS-VOLUME` are the settings disk's raw singletons.
`SETTINGS-OPEN ( -- ior )` closes and reopens them in the same destructive
order on unit 1; the volume is read-only, and `FS-VOLUME` is left as it was.
A filesystem mounted on it reads the system settings, which only the host
changes.

`STORAGE-ENSURE` lazily opens the singleton only when the selection is invalid
and `FS-OK` is already zero. If the selection is invalid while `FS-OK` is
nonzero, it clears the marker and returns `VOL-E-STALE` without opening; a
later call may then open. A structurally valid but generation-stale selection
continues to return stale until an explicit management operation replaces it.

`DISK-IO-STATUS`, `DISK-IO-COMPLETED`, and `DISK-IO-IOR` are shared retained
diagnostics for the compatibility wrappers. Reads and writes update all three;
a zero-ior short completion is normalized to raw status 14 and
`BD-E-INTERNAL`, retaining the actual completed count. Flushes update status
and ior but preserve the preceding completed count. Stale read, write, and
selected-volume flush results clear `FS-OK`; `_RAW-DISK-FLUSH?` does not. These
cells, singleton management, selection lifetime, and diagnostic consumption
are unlocked global state. Concurrent calls can expose a noncoherent mixture
of the three diagnostics, so their caller must serialize them. The detailed
compatibility surface and Buffer-sector caveats are recorded in the
[KDOS reference](kdos-reference.md#7-storage--persistence).

## Generation safety and completion

A descriptor's media generation is part of its authority.  Every operation
first rejects an already-stale descriptor in software.  Reads, writes, and
flushes then submit the saved generation through the controller's guarded
command register, so a swap between the software check and command acceptance
still fails atomically.

The generation is u32, so an unavoidable ABA horizon remains after `2^32`
attachment events: guarded acceptance eliminates ordinary swap races but
cannot distinguish mathematical identity reuse after wraparound.

On a guarded generation mismatch:

- the controller confirms zero sectors and reports `MEDIA_REMOVED`;
- KDOS returns a nonzero ior carrying the stale flag;
- no DMA read or write occurs;
- replacement-media bytes are not read or modified; and
- a stale flush performs no durability operation.

Callers must treat `completed` as authoritative even on failure.  A zero ior
is success only when the requested count was confirmed in full.  Partial
controller results retain their raw cause and carry `IOR-F-PARTIAL`.

## Structured ior values

The low 32 bits of a storage ior are stable:

| Bits | Reader | Meaning |
| --- | --- | --- |
| 7..0 | `IOR>RAW` | Low-seven-bit controller or source cause; controller `PARTIAL` bit 7 is split into `IOR-F-PARTIAL` rather than retained here |
| 15..8 | `IOR>CODE` | Stable KDOS error class |
| 23..16 | `IOR>DOMAIN` | Block, device, volume, or partition domain |
| 31..24 | `IOR>FLAGS` | Partial, retryable, stale, corrupt, unsupported, or read-only |

Zero alone denotes success.  Public predicates include `IOR-PARTIAL?` and
`IOR-STALE?`.  The stable domains are block 1, device 2, volume 3, and
partition 4.  Range errors use code 18; partition capacity and workspace
errors use codes 21 and 22 respectively.

GPT's checked CRC source retains the low-seven-bit BIOS status in `IOR>RAW`.
Missing reflected/raw capability is raw 1, partition code 23, and the
unsupported flag; CRC ownership contention is raw 2 and partition code 24.
The scanner does not relabel either failure as corrupt media and does not fall
back to a private software checksum.

## Partition discovery API

All three scanners have the same caller-owned interface:

```forth
MBR-SCAN   ( bd volumes max workspace bytes -- count ior )
GPT-SCAN   ( bd volumes max workspace bytes -- count ior )
PART-SCAN  ( bd volumes max workspace bytes -- count ior )
```

`volumes` points to `max * /VOLUME` writable bytes whose slots satisfy the
zero-or-live lifecycle rule above.  `workspace` points to at least
`PART-WORKSPACE-MIN` writable bytes.  The output extent, workspace extent,
and live block-device descriptor must be pairwise disjoint.  GPT reuses the
workspace for repeated sector reads and temporarily zeros the header CRC field
at `workspace + 16`; overlap can overwrite an already staged output slot or a
live descriptor.  `count` is the number of consecutive valid volume objects
beginning at `volumes`.

These are caller-trusted extents, not checked-span interfaces.  The scanners
do not preflight writability, prove disjointness, or check multiplication wrap
in `max * /VOLUME`.  A forged live slot, truncated extent, or overlapping
buffer can fault or corrupt guest state rather than returning a structured
partition ior.

The public scanners serialize their shared parser state with machine
spinlock 0; callers must not enter them while already holding that lock.
Individual block transfers retain the checked storage layer's own lock.

Discovery is transactional.  Once `volumes` and `max` identify a writable
output extent, the scanner first closes every old object in it, stages
candidate slices without magic or parent references, validates the complete
table, rechecks media generation, and only then finalizes every volume.  Any
later error—including invalid device identity, insufficient workspace, or
insufficient output capacity—leaves every output slot clear and returns
`count = 0`; callers never receive either a stale prior result or a valid
prefix from a rejected table.  A null/zero output extent is rejected without
dereferencing it.  These guarantees cover structured returns under the caller
preconditions.  The public wrapper releases lock 0 and rethrows an unexpected
`THROW`; that exceptional path does not add a second output-clear pass.

`PART-SCAN` is the policy entry point.  It recognizes a protective MBR and
dispatches GPT, applies MBR validation to a nonempty ordinary table, and
publishes one raw identity volume when sector zero has no MBR signature or
has a signed but empty table.  Direct `MBR-SCAN` and `GPT-SCAN` are available
for explicit formats.  A protective MBR is GPT metadata and is never
published as an ordinary MBR volume.

### MBR validation

MBR discovery requires:

- the `0x55AA` signature at bytes 510..511;
- at most four primary entries;
- a boot marker of either 0 or `0x80`;
- nonempty entries with nonzero type, start LBA, and sector count;
- each half-open extent to fit completely within the block device; and
- no overlap between published extents.

An entry whose type is zero must also have zero boot marker, start, and count.
Extended-container types `0x05`, `0x0F`, and `0x85` are unsupported; KDOS does
not walk EBR chains.  A protective `0xEE` table is valid only as the sole
entry, beginning at LBA 1, covering the remaining addressable medium, and
with no boot marker.  `MBR-SCAN` reports that valid protective form as
unsupported so `PART-SCAN` can dispatch it to GPT.  `VOL.INDEX` preserves the
zero-based MBR table slot, including holes.

### GPT validation

GPT discovery requires a valid protective MBR and validates both GPT copies
before publishing any volume.  Validation includes:

- the `EFI PART` signature and supported revision;
- header-size bounds, the zero reserved field, and a zero reserved logical-
  block tail;
- each header's CRC-32 with its CRC field treated as zero;
- current, backup, usable-range, and entry-array LBAs within the device;
- supported nonzero entry count and entry size;
- overflow-safe entry-array byte and sector extents;
- matching primary/backup usable bounds, disk GUID, header size, entry count,
  entry size, and entry-array CRC declaration;
- valid nonoverlapping primary and backup metadata extents outside the usable
  range;
- the CRC-32 of each complete entry array;
- byte-for-byte agreement between the primary and backup entry arrays;
- nonempty entries with `first_lba <= last_lba`;
- every partition contained in the header's usable range and device; and
- no overlap between published partition extents.

An all-zero type GUID denotes an unused entry.  A used entry requires a
nonzero unique GUID, and unique GUIDs may not repeat.  It publishes its type
GUID, unique GUID, and attributes in the scheme-specific metadata area.
`VOL.SECTORS` is the inclusive GPT interval converted to a sector count:
`last_lba - first_lba + 1`.  `VOL.INDEX` is the zero-based entry-array slot.
Names are descriptive metadata and are not required for volume identity.

The current contract does not silently recover one GPT copy from the other.
Both headers, both arrays, and their mutual agreement are required; any
single-copy corruption rejects the table transactionally.

Generation guarding applies independently to every metadata read.  The scan
does not hold the block lock across the whole operation and is therefore not a
same-medium content snapshot against concurrent writes.  Attachment changes
fail through the saved generation, but callers must serialize other writers
while discovering partitions.

All GPT CRC-32 values use checked hardware mode 4 (CRC-32/ISO-HDLC).  A header
is checked in one transaction after temporarily zeroing its stored CRC field;
the field is restored even when acquisition is unsupported or busy.  Entry
arrays never retain ownership across storage I/O.  Each already-resident
sector chunk seeds mode 4 from the prior raw accumulator, feeds its exact byte
count, and uses raw finalization to release.  The final partial chunk is not
padded, and the IEEE all-ones XOR-out is applied once after the complete
declared array length.

## Qualification requirements

The executable storage-object suite must cover:

- descriptor construction, validation, close, and reference lifetime;
- successful read, write, and flush through both object layers;
- exact-end success, zero-count failure, out-of-range failure, and unsigned
  wraparound rejection;
- raw identity translation and bounded-slice translation;
- a media swap at guarded-command acceptance proving stale fail-closed
  behavior and replacement-media non-mutation;
- valid external MBR and GPT images;
- mode-4 GPT execution, multi-sector raw-state chaining, exact partial tails,
  capability absence, busy-owner preservation, and reacquisition after an
  injected later-sector read failure;
- independent primary/backup header and primary/backup array CRC corruption;
- corrupt signatures, extents, capacity, and workspace with no partial
  volume publication;
- disjoint caller-owned output/workspace geometry; and
- exact output clearing without touching a canary beyond the caller's `max`
  extent.
