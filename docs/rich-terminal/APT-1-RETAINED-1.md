<!-- SPDX-FileCopyrightText: 2025-2026 Daniel Goldman -->
<!-- SPDX-License-Identifier: CC-BY-4.0 -->
# APT-1 RETAINED-1 wire profile

Contract ID: `APT-1-RETAINED-1-2026-09-01`

Status: normative Phase 3 contract. This profile is additive to
`APT-1-CELL-1-2026-08-24`; every rule in APT-1 CELL-1 remains in force unless
this document explicitly narrows an extension point.

## 1. Scope and Akashic production vertical

RETAINED-1 adds bounded retained terminal output to an already active
APT-1 CELL-1 session. It does not replace the mandatory CELL-1 plane, ANSI
fallback, framing, negotiation, ordering, credit, close, reset, or authority
rules. A CELL-1 implementation may ignore the optional discovery query and
remain fully conforming.

Akashic consumes this profile through one generic, consumer-neutral
rich-terminal engine. Its UIDL-TUI driver may project semantic UIDL elements
as regions, styled glyph runs, vector paths, readouts, meters, status
indicators, bounded series, plots, waveforms, images, display cadence, and the
semantic CONTROL family. Reducing a UIDL control to a GLYPH_RUN keeps the
mandatory visual fallback but does not preserve its high-level control
semantics. `RET_CONTROLS` therefore carries renderer-neutral control identity,
hierarchy, state, ordering, optional bounds, labels, shortcuts, and
revision-bound activation while leaving representation to the selected
renderer. `RET_CONTROL_COLLECTIONS` adds text-area, logical-grid, and tab
semantics, `RET_CONTROL_ITEMS` adds item views, `RET_CONTROL_DOCUMENTS`
adds documents, and `RET_DIALOGS` adds dialogs, notices, buttons, and modal
regions, through that same namespace rather than an applet or renderer API.
Another trusted system renderer may use the same engine without creating
another protocol or session. No applet is a direct protocol consumer or
determines this profile's semantics or limits.

The profile is deliberately not a canvas command stream. Owners define a
bounded terminal-side materialization. A successful update commit atomically
changes that state. The terminal may coalesce physical display refreshes, but
it may not discard committed model state or samples other than the specified
bounded-history eviction.

The canonical intended physical product is a slow-refresh e-paper terminal,
with touch and full-color panels as eventual capabilities. RETAINED-1 remains
hardware-neutral: panel damage, full-versus-partial refresh, waveform and
ghosting policy, color conversion, rasterization, controller buffers, and the
hardware completion signal are all selected-sink concerns rather than wire or
UIDL semantics.

There is no protocol object called a presentation. `PRESENT_BEGIN` and
`PRESENT_COMMIT` are the frozen names of the atomic update envelope that can
carry CELL and retained changes together. Owners are authority and quota
namespaces within one terminal session, not presentations, documents, applets,
or application-visible scenes. Application and UIDL state remain outside the
wire and authoritative.

## 2. Base contract and scalar conventions

All messages use the APT-1 40-byte little-endian frame header, one directional
sequence space, session ID, wire `presentation_epoch`, CRC-32C, ordered lossless
transport, and cumulative byte credit. Unless a field says otherwise:

- unsigned integers are little-endian and must be in range before mutation;
- signed integers are two's-complement little-endian;
- reserved fields and unknown flag bits must be zero;
- identifiers are unsigned 64-bit integers and zero means `none` only where
  explicitly stated;
- payload sizes below are exact, except for the explicitly trailing byte or
  element arrays;
- ordinary retained frames consume byte credit exactly as CELL-1 frames do;
- all checked additions and multiplications must reject overflow rather than
  wrap; and
- a message is not partially applied. It is accepted in full, rejected in
  full, or causes the base contract's fatal structural failure.

`CELL_RECT32` is a signed i32 cell origin followed by positive u32 column and
row extents. Its exclusive mathematical endpoints are computed exactly in a
wider integer domain; they are not required to fit i32. An object's origin is
relative to its region's logical origin or its parent object's origin, and its
extent remains in cells. This geometry is neither normalized nor clamped to a
containing rectangle.

`UNORM32` is an unsigned 32-bit normalized scalar. It represents the closed
interval `[0, 1]` by `value / 4294967295`. POLYLINE points and stroke width use
UNORM32 within the object's already resolved CELL_RECT32; common object and
control bounds do not. Colors are four consecutive bytes in red, green, blue,
alpha order. Alpha is straight, not premultiplied.

## 3. Message registry

Direction is from the APT client (`C`) or terminal (`T`). `ordinary` means the
frame uses ordinary cumulative byte credit. `reserve` means the fixed frame may
use the APT-1 control reserve under Section 17.

| Type | Name | Direction | Class | Payload |
|---:|---|---|---|---|
| `000a` | `RET_RESULT` | T -> C | reserve | 48 bytes |
| `000b` | `OWNER_DROP` | C -> T | reserve | 32 bytes |
| `000c` | `RESOURCE_ABORT` | C -> T | reserve | 32 bytes |
| `0205` | `CONTROL_EVENT` | T -> C | ordinary | 40, 48, 56, or 64 bytes by kind |
| `1000` | `RESOURCE_BEGIN` | C -> T | ordinary | 48 bytes |
| `1001` | `RESOURCE_CHUNK` | C -> T | ordinary | 32-byte prefix + bytes |
| `1002` | `RESOURCE_COMMIT` | C -> T | ordinary | 24 bytes |
| `1003` | `RESOURCE_DROP` | C -> T | ordinary | 24 bytes |
| `2000` | `PRESENT_BEGIN` | C -> T | ordinary | 64 bytes |
| `2001` | `PRESENT_COMMIT` | C -> T | ordinary | 16 bytes |
| `2002` | `OWNER_OPEN` | C -> T | ordinary | 64 bytes |
| `2003` | `OWNER_RESIZE` | C -> T | ordinary | 64 bytes |
| `2010` | `REGION_DEFINE` | C -> T | ordinary, in transaction | 64 bytes |
| `2011` | `REGION_REPLACE` | C -> T | ordinary, in transaction | 64 bytes |
| `2012` | `REGION_DROP` | C -> T | ordinary, in transaction | 24 bytes |
| `2020` | `OBJECT_DEFINE` | C -> T | ordinary, in transaction | 64-byte prefix + body |
| `2021` | `OBJECT_REPLACE` | C -> T | ordinary, in transaction | 64-byte prefix + body |
| `2022` | `OBJECT_SET_VALUE` | C -> T | ordinary, in transaction | 32 bytes |
| `2023` | `OBJECT_SET_VISIBILITY` | C -> T | ordinary, in transaction | 32 bytes |
| `2024` | `OBJECT_DROP` | C -> T | ordinary, in transaction | 24 bytes |
| `3000` | `SERIES_DEFINE` | C -> T | ordinary, in transaction | 40 bytes |
| `3001` | `SERIES_APPEND` | C -> T | ordinary, in transaction | 40-byte prefix + samples |
| `3002` | `SERIES_REPLACE` | C -> T | ordinary, in transaction | 40-byte prefix + samples |
| `3003` | `SERIES_DROP` | C -> T | ordinary, in transaction | 24 bytes |
| `4000` | `CONTROL_DEFINE` | C -> T | ordinary, in transaction | 80-byte prefix + label + shortcut + optional semantic content |
| `4001` | `CONTROL_REPLACE` | C -> T | ordinary, in transaction | 80-byte prefix + label + shortcut + optional semantic content |
| `4002` | `CONTROL_DROP` | C -> T | ordinary, in transaction | 24 bytes |
| `8000` | `RET_QUERY` | C -> T | ordinary optional | 8 bytes |
| `8001` | `RET_CAPS` | T -> C | ordinary optional | 64 bytes |
| `8002` | `RET_FORMATS` | T -> C | ordinary optional | 64 bytes |
| `8003` | `PIXELS_QUERY` | C -> T | ordinary optional | 24 bytes |
| `8004` | `PIXELS` | T -> C | ordinary optional | 40 bytes |
| `8005` | `LAYOUT_QUERY` | C -> T | ordinary optional | 8 bytes |
| `8006` | `LAYOUT_METRICS` | T -> C | ordinary optional | 32 bytes |

The message IDs not listed here remain reserved by APT-1. In particular,
`0206..0fff`, `1004..1fff`, `2004..200f`, `2013..201f`, `2025..2fff`,
`3004..3fff`, `4003..7fff`, and `8007..ffff` have no meaning under this
contract. A sender must not emit them; a receiver still applies the base bit-15
optional-skip rule to the latter range.

## 4. Deterministic optional discovery

The query payload is:

```text
RET_QUERY <II>
  u32 tag                 = 0x31544552  (ASCII "RET1" in wire order)
  u32 reserved            = 0
```

The client may send exactly one `RET_QUERY` after both READY messages have
completed, the session is ACTIVE, and the client has received the successful
initial CELL snapshot TX_RESULT reporting revision one. It must send the query
outside a CELL or PRESENT transaction, outside resource upload, with no
result outstanding, and before sending any retained message. The same
CELL-snapshot-first rule applies after soft reset.
The query frame is exactly 48 complete ordinary bytes: its 40-byte header plus
8-byte payload. Let `S_before` be the client's cumulative ordinary sent-byte
counter immediately before RET_QUERY. The client checks and records
`S_query = S_before + 48`. Let `I` be the terminal receive-credit initial grant
from OFFER/READY. The unique query-release watermark is the checked sum
`G_query = I + S_query`. The client must not query if either sum exceeds u64.
It matches a received CREDIT by comparing its `cumulative_grant` payload with
`G_query`; the first payload greater than or equal to `G_query` covers the
complete query. Query sequence number, reverse-direction credit, and currently
unused client send allowance are not release watermarks.

As a separate reply-admission precondition, before sending the query the client
must have granted at least 208 currently unused terminal-to-client
ordinary bytes for the two complete 104-byte reply frames. A supporting client
receive maximum payload is therefore at least 64 bytes.

A RETAINED-1 terminal must answer in this exact terminal-stream order:

1. one `RET_CAPS` frame;
2. one `RET_FORMATS` frame; and
3. the first `CREDIT` whose cumulative value covers the complete query frame.

If the negotiated directional payload maxima cannot carry the fixed query and
two replies, or the terminal's advertised family maxima would not fit its
client-to-terminal payload maximum, the terminal gives the deterministic
CELL-only answer: no retained reply and only covering CREDIT. It must not emit
a truncated reply or advertise internally impossible capacities.

Both reply frames are exactly 64 payload bytes. They are ordinary frames and
therefore consume the terminal's outbound ordinary allowance. The terminal
must not send the covering CREDIT before both replies have been admitted to the
ordered stream. RET_CAPS and RET_FORMATS must be adjacent terminal sequence
frames: no CREDIT, input, control, or other optional frame may occur between
them. Frames already ordered before the terminal consumes the query may precede
CAPS; later frames may follow FORMATS. During this bounded reply admission the
terminal retains newly generated ordinary input under its negotiated queues.

A CELL-only terminal applies the APT-1 unknown-optional rule: it skips and
recredits `RET_QUERY` and sends no `RET_CAPS` or `RET_FORMATS`. Its first CREDIT
covering the query is the deterministic negative answer.

The client enables RETAINED-1 only if it receives one valid CAPS followed
immediately by one valid FORMATS before observing a CREDIT whose payload is at
least `G_query`. A missing, duplicate, reversed, malformed, internally
inconsistent, or late reply
is an unsupported-profile result, not permission to guess defaults. The client
continues CELL-1. A structurally valid optional reply that arrives after the
negative answer is skipped and recredited. Neither side may retry discovery in
the same `presentation_epoch`. A successful discovery marks retained
initialization required: retained content remains empty and hidden until one
RET_REPLACE_START/CONTINUE sequence completes with COMMIT_AND_REVEAL. RET_DELTA
is invalid before that first reveal.

### 4.1 RET_CAPS

`RET_CAPS` has exact layout `<IHHQIIIIIIIIQQ>`:

| Offset | Field | Type |
|---:|---|---|
| 0 | `tag` = `0x31544552` | u32 |
| 4 | `reserved0` = 0 | u16 |
| 6 | `reserved1` = 0 | u16 |
| 8 | `features` | u64 |
| 16 | `max_owner_records` | u32 |
| 20 | `max_live_owners` | u32 |
| 24 | `max_regions` | u32 |
| 28 | `max_resources` | u32 |
| 32 | `max_objects` | u32 |
| 36 | `max_series` | u32 |
| 40 | `max_operations_per_transaction` | u32 |
| 44 | `max_resource_chunk_bytes` | u32 |
| 48 | `max_retained_transaction_bytes` | u64 |
| 56 | `total_resource_bytes` | u64 |

Feature bits are:

| Bit | Name | Meaning |
|---:|---|---|
| 0 | `RET_CORE` | owners, regions, `GLYPH_RUN`, global transactions, hidden rebuild/reveal |
| 1 | `RET_VECTOR` | `GROUP` and `POLYLINE` objects |
| 2 | `RET_RGBA_IMAGE` | immutable picture resources and `IMAGE` objects |
| 3 | `RET_INSTRUMENT` | `READOUT`, `METER`, and `STATUS` objects |
| 4 | `RET_SERIES` | bounded i64 series, `PLOT`, and `WAVEFORM` objects |
| 5 | `RET_CADENCE` | bounded display cadence and physical coalescing |
| 6 | reserved `RET_MONO_DRCS` | same-phase addendum; must be zero here |
| 7 | reserved `RET_MOSAIC` | same-phase addendum; must be zero here |
| 8 | `RET_CONTROLS` | semantic menu controls and revision-bound activation |
| 9 | `RET_CONTROL_COLLECTIONS` | text-area, text-grid, tabset, and tab CONTROL kinds |
| 10 | `RET_CONTROL_ITEMS` | the item-view CONTROL kind and its item events |
| 11 | `RET_PANES` | explicit pane chrome, title, focus, and content-region relationship |
| 12 | `RET_STATUS_FIELDS` | structured single-row label/value status fields |
| 13 | `RET_TASKBARS` | fixed-slot taskbar, task, and launcher CONTROL kinds |
| 14 | `RET_FIELDS` | typed FIELD controls with explicit label/value slots |
| 15 | `RET_GRID_CELLS` | typed NUMBER, FORMULA, and ERROR roles in TEXT_GRID |
| 16 | `RET_CONTROL_DOCUMENTS` | the document CONTROL kind and its input |
| 17 | `RET_DIALOGS` | modal regions, the dialog and button CONTROL kinds, button activation, and dialog scrolling |
| 18 | `RET_CHROME` | structural `SCROLLBAR` and `DIVIDER` layout chrome objects |
| 19 | `RET_LAYOUT_METRICS` | numeric layout-metric discovery (`LAYOUT_QUERY` / `LAYOUT_METRICS`) |

Bits 20 through 63 are zero. `RET_CORE` is mandatory for every supporting
terminal. Every other advertised feature depends on `RET_CORE`. `RET_SERIES`
also requires `RET_INSTRUMENT`, because its visible consumers are `PLOT` and
`WAVEFORM`. `RET_CADENCE` may be advertised independently of SERIES.
`RET_CONTROLS` has no separate count or string maximum: it requires positive
`max_objects` and `total_utf8_bytes`, and uses those existing bounds as defined
in Sections 5, 6, and 9.1. `RET_CONTROL_COLLECTIONS` requires `RET_CONTROLS` and
uses the same limits; it adds no item-count or content-byte policy maximum.
`RET_CONTROL_ITEMS` requires `RET_CONTROL_COLLECTIONS` and likewise adds no
maximum of its own, and so does `RET_CONTROL_DOCUMENTS`.
`RET_TASKBARS` requires `RET_CONTROLS`, independently of the collection and
item-view features. It adds no capacity field: roots and entries consume the
existing object and UTF-8 reservations. Its minimum inbound payload is the
existing 80-byte CONTROL prefix and its complete transaction floor is 280
bytes for one empty TASKBAR root. Entry label and shortcut bytes must fit the
actual negotiated payload, transaction, and aggregate UTF-8 bounds. Support
does not automatically enable the feature in existing product policies.

`RET_FIELDS` requires `RET_CONTROLS`, independently of the collection, item,
and taskbar families. It adds no capacity field. A FIELD and each of its
choices consume the existing object reservation; its outer label and content
text consume aggregate UTF-8 capacity. Its smallest payload is 176 bytes and
its complete transaction floor is 376 bytes. The caller must explicitly enable
the family only on a complete supported display path.

`RET_DIALOGS` requires `RET_CONTROLS`, independently of the collection, item,
taskbar, and field families. It adds no capacity field. Each DIALOG and BUTTON
consumes one slot of the existing object reservation, and a dialog's title and
message and a button's label and shortcut consume aggregate UTF-8 capacity.
Its smallest payload is 136 bytes, a DIALOG with no title and no message, and
its complete transaction floor is 336 bytes. A modal region is an ordinary
region and consumes the existing region reservation. The caller must
explicitly enable the family only on a complete supported display path.

`RET_GRID_CELLS` requires `RET_CONTROL_COLLECTIONS` and extends only the role
values accepted in TEXT_GRID STX1 content. It adds no format field, payload
layout, capacity, or event kind. Existing collection payload, transaction,
object, and UTF-8 bounds apply unchanged. A caller explicitly advertises the
family; ordinary CONTENT grids remain valid without it.

All maxima are terminal policy supplied by its caller. This contract does not
assign desktop-, application-, or implementation-specific numeric caps.
`max_live_owners <= max_owner_records`. The core owner, region, operation, and
transaction maxima are positive. Object and glyph-run capacities are
caller-selected: zero accepts only the owner/region lifecycle, while a positive
glyph-run bound requires positive object and aggregate UTF-8 capacity.
Feature-dependent maxima are positive when their feature is set and zero only
when the corresponding family is absent.
`max_retained_transaction_bytes` includes frame headers and payloads from
`PRESENT_BEGIN` through `PRESENT_COMMIT`, and must fit both the base negotiated
transaction maximum and exact credit policy. It is never inferred from memory
available at mutation time.

The retained transaction maximum must admit BEGIN plus COMMIT plus at least one
maximum-sized operation from every advertised family that publishes an item
maximum. The general checked floor is
`200 + maximum_retained_operation_payload`. Exact family floors are 264 for
CORE with no objects, `280 + max_glyph_run_bytes` when glyph runs are enabled,
`280 + 8 * max_path_points` for VECTOR,
`max(304 + max_glyph_run_bytes, 312)` for INSTRUMENT, 296 for RGBA_IMAGE, and
`max(240 + 16 * max_samples_per_append, 312)` for SERIES. CONTROLS adds no
item-size maximum; it instead requires the negotiated inbound payload and
retained transaction maxima to admit at least one canonical MENU_BAR root,
whose minimum complete transaction is 280 bytes. `RET_CONTROL_COLLECTIONS`
raises that floor to 352 bytes for one CONTROL prefix plus the 72-byte
zero-item STX1 body, which also covers the 56-byte smallest ITM1 body of
`RET_CONTROL_ITEMS` and the 32-byte smallest DOC1 body of
`RET_CONTROL_DOCUMENTS`. These are complete frame bytes, not payload bytes.
`RET_PANES` depends only on CORE and requires positive object and aggregate
UTF-8 capacity and at least two regions for distinct chrome and content. Its
operation-count minimum remains one: those regions can be staged in earlier
transactions. It adds no per-title maximum; the frame, transaction and
aggregate UTF-8 bounds limit each title. Its smallest PANE has a 104-byte
payload and a 304-byte complete transaction. A caller must explicitly enable
the family; implementations must not enlarge an existing product policy's
advertised features merely because its decoder supports PANE.
`RET_STATUS_FIELDS` likewise depends only on CORE and requires positive object
and aggregate UTF-8 capacity. Its smallest STATUS_FIELD has a 96-byte payload
and a 296-byte complete transaction. Each label and value is bounded by the
existing frame, transaction and aggregate UTF-8 limits; there is no per-string
maximum. A caller explicitly opts into this family only when the full display
path supports it. Existing product policies retain their selected features.
Advertising a payload maximum that cannot be used in one valid transaction is
inconsistent discovery.

A PRESENT CELL_REPLACE with RET_NONE at geometry `(cols,rows)` requires exact
checked bytes `216 + rows * (52 + 8 * cols)` plus four bytes per cluster word
(`APT-1-WIRE.md` Section 9). Mixed retained operations add their complete
`40 + payload_length` frame bytes to that baseline. RETAINED-1 discovery is
valid only if the cluster-free baseline at the current geometry fits
`max_retained_transaction_bytes`; the terminal must also
reject/defer any later RESIZE before publication unless the requested geometry
fits that maximum, the base transaction maximum, payload bounds, and available
credit. It may not publish an accepted resize that can be rebuilt only by the
now-forbidden legacy snapshot path.

### 4.2 RET_FORMATS

`RET_FORMATS` has exact layout `<IIIIIIIIIIQQQ>`:

| Offset | Field | Type |
|---:|---|---|
| 0 | `bounds_format` = 2 (`CELL_RECT32`) | u32 |
| 4 | `color_format` = 1 (`RGBA8`) | u32 |
| 8 | `image_formats` | u32 |
| 12 | `max_image_width` | u32 |
| 16 | `max_image_height` | u32 |
| 20 | `max_path_points` | u32 |
| 24 | `max_glyph_run_bytes` | u32 |
| 28 | `max_samples_per_append` | u32 |
| 32 | `max_history_per_series` | u32 |
| 36 | `minimum_presentation_interval_us` | u32 |
| 40 | `total_sample_slots` | u64 |
| 48 | `total_utf8_bytes` | u64 |
| 56 | `total_path_points` | u64 |

`image_formats` is the set of picture formats the terminal takes, one bit
each: bit 0 raw row-major sRGB straight-alpha RGBA8, bit 1 QOI, bit 2 PNG and
bit 3 JPEG files (Section 8); other bits are zero. It is zero when
`RET_RGBA_IMAGE` is absent. When that feature is set, bit 0 is set, since every
terminal that shows pictures takes raw pixels. Image width and height are
positive exactly when that feature is set, and they bound the decoded picture
in every format. `max_path_points` and `total_path_points` are positive
exactly when VECTOR is set. `total_path_points` is the terminal's budget for
the points of every live owner's lines, from which each owner reserves its
`path_point_quota` (Section 5).
`max_glyph_run_bytes` is positive exactly when glyph-run objects are enabled;
that requires positive `max_objects` and sufficient aggregate UTF-8 capacity.
INSTRUMENT also requires that text capacity because READOUT formatting shares
the same caller-provided bound.
Samples-per-append, history-per-series, and total sample slots are positive
exactly when SERIES is set. `minimum_presentation_interval_us` is positive
exactly when CADENCE is set and otherwise zero. It is a renderer admission
bound, not a clock source or permission to invent samples.
CONTROLS adds no field to `RET_FORMATS`; its count and string storage consume
the existing object and aggregate UTF-8 bounds.
PANES and STATUS_FIELDS likewise add no `RET_FORMATS` field and use those same bounds.

Advertised maxima must describe at least one usable maximum-sized item:
`total_utf8_bytes >= max_glyph_run_bytes` when glyph runs are enabled;
`max_samples_per_append <= max_history_per_series <= total_sample_slots` when
SERIES is set; `max_path_points <= total_path_points` when VECTOR is set; and
checked
`max_image_width * max_image_height * 4 <= total_resource_bytes` when IMAGE is
set. `max_objects` is positive when any object feature is set, and `max_series`
is positive exactly when SERIES is set. Values may be smaller than another
implementation's policy, but may not be self-contradictory.

Every advertised bound is a hard acceptance bound for the `presentation_epoch`.
The terminal may reject an owner quota that cannot be reserved within these
bounds, but it may not advertise a value and then accept an owner on the
assumption that some unrelated owner will use less.

Capabilities must also be consistent with both negotiated base payload maxima.
RET_CORE requires a client-to-terminal payload maximum of at least 64 and a
terminal-to-client maximum of at least 64. IMAGE requires at least 96 inbound
bytes, for an IMAGE with `CLIP`, and `32 + max_resource_chunk_bytes` must fit. VECTOR requires
`80 + 8 * max_path_points` to fit. `80 + max_glyph_run_bytes` must fit when
glyph runs are enabled. INSTRUMENT also requires
`104 + max_glyph_run_bytes` to fit and at least 112 bytes
for the largest fixed body. SERIES requires at least 112 bytes and
`40 + 16 * max_samples_per_append` to fit, covering explicit samples. All
arithmetic is checked. CONTROLS requires at least 80 inbound payload bytes for
the fixed prefix, at least 40 terminal-to-client payload bytes for
`CONTROL_EVENT`, and a retained transaction maximum of at least 280 bytes.
`RET_CONTROL_COLLECTIONS` requires at least 152 inbound payload bytes so one
CONTROL prefix and the smallest STX1 body fit, at least 64 terminal-to-client
payload bytes for a positioned `CONTROL_EVENT`, and a retained transaction
maximum of at least 352 bytes. `RET_CONTROL_ITEMS` needs no more: its
smallest body and its 64-byte item events fit those minima. Nor does
`RET_CONTROL_DOCUMENTS`, whose smallest body is 32 bytes and whose events are
`SCROLL` and `FOLLOW`. `RET_FIELDS`
requires at least 176 inbound payload bytes for CONTROL plus FDC1, 376 complete
transaction bytes, and 56 outbound payload bytes for ADJUST. The existing CORE
outbound minimum of 64 remains in force and already covers that event and the
64-byte `PLACE` and `EXTEND` a TEXT field takes. `RET_DIALOGS` requires at
least 136 inbound payload bytes for CONTROL plus the smallest DLG1 body and
336 complete transaction bytes; its events, a button's `ACTIVATE` and a
dialog's 48-byte `SCROLL`, fit the CORE outbound minimum. A client must
treat an inconsistent reply pair as the deterministic unsupported-profile
outcome.

## 5. Shared transaction and revision domain

CELL-1 transactions remain valid and unchanged. RETAINED-1 adds
`PRESENT_BEGIN`/`PRESENT_COMMIT` for retained-only or mixed cell/retained
updates. Both transaction families use one session-wide transaction slot, one
strictly increasing nonzero transaction-ID allocator, and one global 64-bit
model revision within the `presentation_epoch`.

A transaction ID used by either family must be greater than every previously
started transaction ID in that epoch. A sender must not begin either family
while the other is open or while the preceding `TX_RESULT` is outstanding. An
open resource upload does not hold this slot: complete transactions may run
between the upload's frames (Section 8).
Every successful CELL `TX_COMMIT`, `SNAPSHOT_COMMIT`, or `PRESENT_COMMIT`
increments the same revision by exactly one. An abort or rejected transaction
does not increment it. Existing `TX_RESULT` reports the resulting global
revision for either family.

Because base SNAPSHOT_COMMIT assigns revision one, it is permitted only as the
pre-discovery revision-zero-to-one initial CELL step or mandatory post-soft-reset
CELL recovery step. Assigning one is exactly the single global increment in
those cases. After RETAINED-1 becomes enabled in an epoch, legacy
SNAPSHOT_BEGIN is invalid. A resize or any later replace-all CELL update must use
PRESENT_BEGIN with CELL_REPLACE; its successful PRESENT_COMMIT increments the
current global revision normally. This restriction prevents a resize snapshot
from rewinding retained revision.

An implementation must expose the resulting global revision to input event
normalization. Existing KEY/TEXT/POINTER/RESIZE/FOCUS `model_revision` fields
therefore refer to this model revision once RETAINED-1 is enabled.
While a hidden replacement/layout target exists, the terminal emits no
normalized KEY/TEXT/POINTER/FOCUS event: intermediate commits advance the
global revision but do not have a matching visible retained view. The frontend
must retain bounded raw intent or apply backpressure rather than mis-stamp or
silently reroute it. RESIZE, reset, close, credit, and result control retain
their explicit lifecycle behavior.

### 5.1 PRESENT_BEGIN

`PRESENT_BEGIN` has exact layout `<QQQQIIIIIIII>`:

| Offset | Field | Type |
|---:|---|---|
| 0 | `transaction_id` | u64 |
| 8 | `base_revision` | u64 |
| 16 | `geometry_generation` | u64 |
| 24 | `declared_transaction_bytes` | u64 |
| 32 | `cols` | u32 |
| 36 | `rows` | u32 |
| 40 | `cell_span_count` | u32 |
| 44 | `cell_count` | u32 |
| 48 | `retained_operation_count` | u32 |
| 52 | `cell_mode` | u32 |
| 56 | `retained_mode` | u32 |
| 60 | `reserved` = 0 | u32 |

`base_revision` must equal the current global revision. `cols`, `rows`, and
`geometry_generation` must equal the terminal's currently selected geometry.
The generation is the terminal-issued generation carried by its accepted
RESIZE event; before any resize it is zero. A stale geometry transaction is
rejected without staging.

`declared_transaction_bytes` is the exact sum of all complete 40-byte frame
headers and payloads from this BEGIN through its COMMIT, inclusive. It is
positive, no greater than `max_retained_transaction_bytes`, no greater than the
base negotiated transaction maximum, and completely covered by already
available ordinary byte credit before BEGIN is sent. Transaction frames remain
charged until commit or abort exactly as in CELL-1.

`cell_mode` is:

- 0 `CELL_NONE`: both cell counts are zero and no CELL_SPAN/CURSOR follows;
- 1 `CELL_DELTA`: counts describe a normal CELL-1 delta; or
- 2 `CELL_REPLACE`: `cell_span_count` equals `rows`, `cell_count` equals the
  checked product `cols * rows`, and the body contains exactly one full-width
  span `(row, 0, cols)` for each row in ascending order.

`retained_mode` is:

- 0 `RET_NONE`: retained operation count is zero;
- 1 `RET_DELTA`: operations target the active retained model;
- 2 `RET_REPLACE_START`: stage an empty hidden retained replacement that will
  supersede any old hidden target only if this transaction commits;
- 3 `RET_REPLACE_CONTINUE`: target that hidden replacement;
- 4 `RET_LAYOUT_START`: stage a copy-on-write layout target from the active
  retained model that will supersede any old hidden target only if this
  transaction commits; or
- 5 `RET_LAYOUT_CONTINUE`: target that hidden layout model.

Values outside these enums are transaction errors. A BEGIN with both modes zero
is invalid. A DELTA cannot run while a hidden replacement/layout is pending or
while reset/resize requires rebuild. `RET_REPLACE_START` may begin or restart a
full hidden replacement in any retained state, including while replacement or
layout work is pending; full replacement is also a valid stronger response to a
required layout rebuild. `RET_LAYOUT_START` is invalid unless a layout rebuild is
required. Initial successful discovery, soft-reset replay, and resize
respectively establish the required initial-replacement, replacement, or layout
condition. CONTINUE is invalid without the matching hidden target.

START never destroys prior hidden work at BEGIN time. The prospective new
target is transaction staging. Abort, semantic rejection, stale revision, bad
counts/bytes, or failed commit leaves the previously committed hidden target
unchanged. Only a successful START commit atomically replaces it.

`retained_operation_count` must not exceed the advertised per-transaction
maximum. RET_NONE requires zero. RET_DELTA requires at least one retained
operation. START and CONTINUE may carry zero operations so an empty replacement
or a final validating reveal does not require a dummy semantic mutation.

Only REGION_DEFINE/REPLACE/DROP, OBJECT_DEFINE/REPLACE/SET_VALUE/
SET_VISIBILITY/DROP, SERIES_DEFINE/APPEND/REPLACE/DROP, and
CONTROL_DEFINE/REPLACE/DROP count as retained mutation frames and may occupy
the retained body. Owner, resource, discovery, input, lifecycle result, credit,
reset, error, and close frames are prohibited inside PRESENT.

Frames inside the transaction are canonical and contiguous: exactly
`cell_span_count` CELL_SPAN frames, then exactly one CURSOR when cell mode is not
NONE, then exactly `retained_operation_count` retained mutation frames, then
PRESENT_COMMIT. CELL_DELTA spans use the existing payload and scalar rules.
CELL_REPLACE uses only the canonical full-width row spans above; alternative
gapless splitting is invalid. With RET_NONE its complete transaction byte count
is exactly `216 + rows * (52 + 8 * cols)` plus four bytes per cluster word; a
mixed transaction adds every retained operation's complete frame bytes. A
CELL_DELTA or CELL_REPLACE body whose cluster tails would not fit is sent with
its cluster cells degraded, as `APT-1-WIRE.md` Section 11.1 requires. No other frame may intervene. Exact
count, cell coverage, operation, byte, reference, quota, and graph validation
occurs before atomic commit.

Logical scene usage is target-local. For each owner, the active target and a
committed hidden target independently check region count, combined
object/control/semantic-item count, series count, complete
GLYPH_RUN/READOUT/control label/shortcut/semantic-content UTF-8 bytes,
declared series history sample slots, and POLYLINE points against the same
owner reservation. Those two logical scene ledgers are not summed. Controls use an
independent identity namespace, but each CONTROL record and each carried STX1
item consume one object-quota slot; their complete text consumes the same UTF-8
quota as object text. A RET_DELTA commit validates the proposed active ledger;
START/CONTINUE validates the proposed hidden ledger. A drop in a hidden
transaction changes hidden usage only and never releases or mutates active
usage. Physical backing/staging must nevertheless be capacity-provisioned for
active and hidden targets to coexist.

Resource count and resource bytes are different: they form one owner-wide
actual resource-store usage ledger. It includes every committed resource,
including unreferenced resources and distinct old/new resources retained during
replacement, plus the declared count/bytes of the one open upload. A resource
referenced by both active and hidden targets is counted once; references do not
create a second resource allocation. This owner-wide ledger must stay within
`resource_quota` and `resource_byte_quota` throughout upload, commit, reveal,
and drop.

Every successfully committed intermediate hidden graph must be structurally
representable: owner authority, quotas, typed payloads, parent acyclicity, and
all references within the graph must already validate. Replacement transactions
therefore define regions and series before dependent objects and define menu
parents before dependent controls, either in an earlier committed hidden
transaction or earlier in the same transaction.
Intermediate graphs may be incomplete only by omitting desired items not yet
defined and, for LAYOUT, by retaining regions stamped with the prior geometry.
They never contain dangling references or partially decoded items. The active
model remains untouched. REVEAL additionally requires the complete hidden graph
to be internally consistent and, for LAYOUT, every surviving region stamped
with the current generation.

### 5.2 PRESENT_COMMIT and abort

`PRESENT_COMMIT` has exact layout `<QII>`:

```text
u64 transaction_id
u32 disposition
u32 reserved = 0
```

`disposition` is 0 `COMMIT` or 1 `COMMIT_AND_REVEAL`. DELTA requires COMMIT.
REPLACE/LAYOUT intermediate commits require COMMIT. A final hidden transaction
uses COMMIT_AND_REVEAL. Reveal is valid only if the entire hidden model is
self-consistent, every owner's hidden scene ledger independently fits its fixed
reservation, owner-wide resource usage still fits its resource reservation,
and the advertised physical/model bounds remain satisfied. Reveal does not
alter the aggregate owner reservation ledger. It promotes hidden scene usage to
active and retires the old active logical ledger atomically; immutable old view
backing may remain physically retained until consumers release it. A replacement
reveal swaps the hidden retained model for the active one. A layout reveal
additionally requires every live region to have been defined or replaced
against the current geometry generation. The swap and any mixed CELL change
become visible at one logical output boundary.

The existing `TX_ABORT <QH6x>` aborts a PRESENT transaction. It discards only
that transaction's staging. It does not discard an already committed hidden
rebuild target; reset, close, a successfully committed new START, or hard reset
does that. RETAINED-1 does not add a result to base TX_ABORT: an abort is
completed by ordered frame consumption and credit release under CELL-1. A
PRESENT_COMMIT, successful or rejected, produces the existing TX_RESULT.

## 6. Owner identity and quotas

All retained items have the authority key:

```text
(session_id, presentation_epoch, owner_id, owner_generation,
 item_namespace, item_id)
```

The wire carries owner ID and generation on every owner-bound message. The
header supplies session and epoch. Owner IDs and generations are nonzero. The
same numeric item ID in different namespaces is distinct. Namespaces are
REGION, RESOURCE, OBJECT, SERIES, and CONTROL. CONTROL has its own monotone
high-water independent of OBJECT even though both consume the same
`object_quota` and advertised `max_objects` reservation. Stable-keyed STX1
items have no independent wire namespace or high-water, but each also consumes
one slot from that shared reservation.

`OWNER_OPEN` has exact layout `<QQIIIIQQQQ>`:

| Offset | Field | Type |
|---:|---|---|
| 0 | `owner_id` | u64 |
| 8 | `owner_generation` | u64 |
| 16 | `region_quota` | u32 |
| 20 | `resource_quota` | u32 |
| 24 | `object_quota` | u32 |
| 28 | `series_quota` | u32 |
| 32 | `resource_byte_quota` | u64 |
| 40 | `utf8_byte_quota` | u64 |
| 48 | `sample_slot_quota` | u64 |
| 56 | `path_point_quota` | u64 |

The terminal reserves all quotas atomically before returning success. Each
individual count quota must not exceed its corresponding advertised maximum,
and the sum of region, resource, object, and series count quotas respectively
across all live owners must not exceed `max_regions`, `max_resources`,
`max_objects`, and `max_series`. `object_quota` is one shared reservation for
the target's combined OBJECT records, CONTROL records, STX1 and ITM1 items,
and DOC1 blocks;
it is not multiplied when CONTROLS is advertised. Resource-byte, UTF-8-byte,
sample-slot, and path-point reservations across all live owners likewise must
not exceed their advertised totals. Checked addition precedes mutation. An
individually valid request whose aggregate would exceed any total returns
RET_NO_CAPACITY and changes no owner record or reservation. A zero quota is
valid for an unused feature family. An open with a feature-dependent nonzero
quota is invalid when that feature is absent. A POLYLINE consumes its
`point_count` from the path-point quota, so a terminal reserves room only for
the points its owners ask for, never for every object being a line of the
largest size.

Region, combined object/control/semantic-item, series, UTF-8, sample-slot, and
path-point quotas bound each logical scene target independently: active usage and
committed hidden usage must each fit the same owner reservation and
are not added together. Control labels, shortcuts, and semantic-content text
share the UTF-8 ledger with GLYPH_RUN and READOUT text. Resource count and
bytes instead bound the one owner-wide resource-store usage described in
Section 5. Physical memory for simultaneous active, hidden, transaction,
upload, and immutable-view backing is a separate advertised/policy capacity
obligation; it does not change the logical quota arithmetic.

Owner records include live owners and tombstones and are bounded by
`max_owner_records`; live owners are additionally bounded by `max_live_owners`.
Opening a never-seen owner creates a live record. Reopening a tombstoned ID
requires a generation strictly greater than the tombstone generation. An exact
duplicate open of a live `(id,generation)` with identical quotas succeeds
idempotently; different quotas are a conflict. A generation less than or equal
to a tombstone, or a different generation for a live ID, is stale authority.

`OWNER_OPEN` is serialized outside transactions and resource upload. One
`RET_RESULT` completes it before another lifecycle request.

`OWNER_RESIZE` asks the terminal to change a live owner's reservation. It has
the `OWNER_OPEN` layout and carries the owner's complete new quota set. Every
field must be at most its advertised maximum. Every field except
`resource_quota` and `resource_byte_quota` must also be at least the owner's
current quota: those reservations bound each scene target, which active and
hidden usage must each fit, so they never shrink within an owner generation.
The two resource fields may be lower than the current quota, down to the
owner's current owner-wide resource usage, so an owner can give back resource
space it no longer uses. No upload may be open during the request, so that
usage is exactly the owner's committed resources. The terminal checks the new
aggregate sums exactly as for an open, with the owner's old reservation
replaced by the new one, and installs the new reservation atomically before
RET_OK. A request equal to the current quotas succeeds and changes nothing. A
request that would exceed any aggregate total returns RET_NO_CAPACITY and
leaves every reservation unchanged; a request that only lowers resource
fields always fits. A field below what this paragraph allows is RET_INVALID.
`OWNER_RESIZE` follows the same serialization and reset-crossing rules as
`OWNER_OPEN`. The terminal keeps a count of refused reservations and the last
refusal (owner, requested quotas, quotas still held) for host status and logs;
nothing about a refusal is shown on screen, and the owner's content keeps its
CELL fallback.

`OWNER_DROP` is a control-reserve message with exact layout `<QQQQ>`:

```text
u64 transaction_id
u64 base_revision
u64 owner_id
u64 owner_generation
```

It is valid only with no transaction, upload, or result outstanding. The
transaction ID and base revision use the shared global rules. The terminal
atomically drops every live region, resource, object, series, and control for
the exact owner generation, releases its quota reservations, creates/updates
the owner tombstone, increments the global revision, and returns normal
`TX_RESULT`.
Dropping the exact tombstone again is idempotent: it succeeds, advances the
revision once for that ordered request, and changes no allocations. A stale or
different live generation is rejected. Base-revision mismatch produces
TX_RESULT status 3 and no mutation; every other owner/ID/scalar rejection
produces status 2. Exact live or exact-tombstone success produces status 0 and
the incremented revision. No numeric item ID from a dropped generation may be
reused within that generation. Idempotence here is exact allocation/authority
state; each newly ordered successful drop request remains revisioned.

Only status 0 completes the drop: it tombstones the binding, releases the owner
reservation, removes the matching model, and advances the revision. Status 2 or
3 is a recoverable OWNER_DROP lifecycle rejection and must report the unchanged
current revision. It leaves the live/tombstone ledger, owner reservation and
usage, active and hidden model, immutable resources, and broker lease authority
unchanged. The broker must not optimistically remove any of those before the
result; after status 2 or 3 it retains the exact binding and authoritative
desired state and may retry with a newer transaction ID, reconcile its mirrored
revision, or enter coordinated reset. Sequence and transaction-ID high-water
consumed by the rejected request do not roll back. OWNER_DROP does not broaden
recoverability beyond the two retained exceptions explicitly defined in
Section 15; base CELL and mixed/CELL-including failures remain fatal.

There is one reset-settlement status in addition to those ordinary outcomes. If
an already-emitted SOFT_RESET_REQUEST crosses an OWNER_DROP that was emitted by
the client but not accepted by the terminal, the terminal MUST consume the drop
without applying it and return old-epoch TX_RESULT for that OWNER_DROP
transaction ID with status 1 and the unchanged revision equal to the request's
`last_revision`. The broker retains the exact live or tombstoned binding and all
owner state until the new-epoch reset ACK retires the epoch. This status 1 is
legal only for that crossed-reset cancellation; it is not an OWNER_DROP
validation status and does not authorize old-epoch retry before ACK.

## 7. Lifecycle result

`RET_RESULT` has exact layout `<HHIQQQQQ>` (48 bytes):

| Offset | Field | Type |
|---:|---|---|
| 0 | `request_type` | u16 |
| 2 | `status` | u16 |
| 4 | `detail` | u32 |
| 8 | `owner_id` | u64 |
| 16 | `owner_generation` | u64 |
| 24 | `item_id` | u64 |
| 32 | `current_revision` | u64 |
| 40 | `accepted_bytes` | u64 |

`request_type` is the type being completed. `detail` is zero unless a field
rule defines a bounded index; no rule in this contract does, so senders emit
zero. `item_id` is zero for owner requests. `accepted_bytes` is the committed
resource byte length only for successful RESOURCE_COMMIT and zero otherwise.
For resource requests, `owner_id`, `owner_generation`, and `item_id` echo the
request's owner, generation, and resource ID even when the request is rejected;
they never substitute the tuple of a different session-wide upload.

Status values are:

| Value | Name | Meaning |
|---:|---|---|
| 0 | `RET_OK` | request completed |
| 1 | `RET_INVALID` | well-framed scalar/state request is invalid |
| 2 | `RET_STALE_OWNER` | owner ID/generation lacks authority |
| 3 | `RET_NO_CAPACITY` | declared quota/storage cannot be reserved |
| 4 | `RET_DUPLICATE_ID` | ID violates monotonic/duplicate definition rule |
| 5 | `RET_IN_USE` | resource/owner lifecycle conflicts with live references |
| 6 | `RET_BAD_CONTENT` | an uploaded file does not decode to its declared picture |
| 7 | `RET_ABORTED` | upload was explicitly or semantically aborted |

Exactly one RET_RESULT is sent for OWNER_OPEN, OWNER_RESIZE, RESOURCE_BEGIN, RESOURCE_COMMIT,
RESOURCE_DROP, and RESOURCE_ABORT. A rejected RESOURCE_CHUNK also sends exactly
one RET_RESULT with request type RESOURCE_CHUNK. It destroys an upload only for
an exact-upload semantic rejection under Section 8; a wrong tuple leaves the
actual session-wide upload unchanged. A valid chunk is acknowledged only by
covering CREDIT. OWNER_DROP uses TX_RESULT. Lifecycle errors are not transaction
downgrades and do not mutate the active model. The result frame is fixed
control-reserve traffic. The client must service it before issuing another
lifecycle request.

Lifecycle status selection is deterministic:

| Request/condition | Status | State after result |
|---|---|---|
| OWNER_OPEN exact live duplicate with identical quotas | RET_OK | existing live record unchanged |
| OWNER_OPEN stale/different generation | RET_STALE_OWNER | unchanged |
| OWNER_OPEN scalar, feature, or quota-above-advertised error | RET_INVALID | unchanged |
| OWNER_OPEN valid reservation cannot fit record/global totals | RET_NO_CAPACITY | unchanged |
| OWNER_RESIZE allowed quotas that fit the global totals | RET_OK | reservation replaced by the request |
| OWNER_RESIZE absent, dropped, or different-generation owner | RET_STALE_OWNER | unchanged |
| OWNER_RESIZE scalar, feature, disallowed-shrink, or quota-above-advertised error | RET_INVALID | unchanged |
| OWNER_RESIZE valid growth cannot fit global totals | RET_NO_CAPACITY | unchanged |
| RESOURCE_BEGIN stale owner | RET_STALE_OWNER | no upload opened |
| RESOURCE_BEGIN ID at/below namespace high-water | RET_DUPLICATE_ID | no upload opened |
| RESOURCE_BEGIN invalid format/dimensions/length/flags | RET_INVALID | no upload opened |
| RESOURCE_BEGIN valid declaration cannot fit owner-wide reserved resource usage or bounded physical staging | RET_NO_CAPACITY | no upload opened; aggregate owner reservations unchanged |
| RESOURCE_CHUNK owner ID/generation differs from the open upload tuple | RET_STALE_OWNER | actual upload and usage unchanged |
| RESOURCE_CHUNK exact live owner but absent/wrong resource tuple | RET_INVALID | actual upload and usage unchanged |
| RESOURCE_CHUNK exact-upload offset/length/overrun error | RET_INVALID | exact upload destroyed; usage/staging released |
| RESOURCE_COMMIT owner ID/generation differs from the open upload tuple | RET_STALE_OWNER | actual upload and usage unchanged |
| RESOURCE_COMMIT exact live owner but absent/wrong resource tuple | RET_INVALID | actual upload and usage unchanged |
| RESOURCE_COMMIT exact-upload incomplete data | RET_INVALID | exact upload destroyed; usage/staging released |
| RESOURCE_COMMIT exact-upload file that does not decode to its declared size | RET_BAD_CONTENT | exact upload destroyed; usage/staging released |
| RESOURCE_DROP absent/wrong tuple | RET_INVALID or RET_STALE_OWNER | unchanged |
| RESOURCE_DROP referenced by active or hidden model | RET_IN_USE | unchanged |
| RESOURCE_ABORT exact upload and valid reason | RET_ABORTED | upload destroyed |
| RESOURCE_ABORT absent/wrong tuple or reason | RET_INVALID or RET_STALE_OWNER | matching exact upload unchanged on bad reason; unrelated upload unchanged |

For rows offering two statuses, wrong owner generation is RET_STALE_OWNER and
an absent item under an otherwise exact live owner is RET_INVALID. No receiver
selects status from local exception text.

## 8. Immutable RGBA resources

Resources are immutable pictures. A client uploads each in one of the formats
the terminal advertises in `RET_FORMATS`:

| Format | Bytes sent |
|---:|---|
| 1 | raw row-major sRGB straight-alpha RGBA8, with no row padding |
| 2 | a QOI file |
| 3 | a PNG file |
| 4 | a JPEG file |

Format `n` is advertised by bit `n - 1` of `image_formats`. The terminal
decodes a file into sRGB straight-alpha RGBA8 pixels, and those pixels are the
resource it holds and draws, whatever format they came in. It takes a file's
colour values as sRGB, ignoring any embedded colour profile or gamma. A JPEG
decodes opaque. An animated file is its default image. The client sends a
file's bytes as they are, so it need not decode or scale a picture the
terminal decodes.

Resource IDs are owner-local, nonzero, and strictly increasing within an owner
generation. The terminal knows a resource only by owner, generation and ID; it
compares no content.

Only one resource upload may exist session-wide. No owner lifecycle request,
RESOURCE_DROP, PIXELS_QUERY, or second upload may overlap it. Transactions
may: between the upload's frames, that is after BEGIN's successful RET_RESULT,
after the CREDIT covering each chunk, and before COMMIT or ABORT, the client
may run complete CELL and PRESENT transactions, so an upload never holds up the
screen. RESOURCE_CHUNK, RESOURCE_COMMIT, and RESOURCE_ABORT go only outside a
transaction and while no TX_RESULT is outstanding, and no transaction begins
while a chunk awaits its covering CREDIT, so an upload's frames never
interleave with a transaction's. A transaction can reference only committed
resources, so it never names the resource being uploaded. OWNER_OPEN has
already reserved the owner's count and byte quota. Before acknowledging BEGIN, the
terminal must atomically charge the declared resource count and bytes to that
owner's remaining owner-wide resource usage and acquire its bounded physical
upload staging. Neither action changes any owner's quota reservation or the
aggregate live-owner reservation sums.

The open upload is identified by the exact tuple `(owner_id, owner_generation,
resource_id)`. After base framing/state validation, RESOURCE_CHUNK and
RESOURCE_COMMIT compare that tuple before offset, length, completeness,
decoding, or other destructive validation. If an upload is open and owner ID or generation
differs—even when the frame names another independently live owner—the result is
RET_STALE_OWNER. If the owner tuple matches but the resource differs, the result
is RET_INVALID. With no open upload, a stale owner tuple is RET_STALE_OWNER and
an otherwise exact live owner/resource request is RET_INVALID. Every such tuple
rejection consumes the offending frame and sends its result but leaves the
actual open upload, accepted offset, owner-wide resource usage, and physical
staging unchanged. It cannot destroy or abort another owner's upload.

`RESOURCE_BEGIN` has exact layout `<QQQIIIIQ32s>`:

```text
u64 owner_id
u64 owner_generation
u64 resource_id
u32 format              (1 raw RGBA8, 2 QOI, 3 PNG, 4 JPEG)
u32 width
u32 height
u32 flags               = 0
u64 byte_length
```

The format is one the terminal advertises. Width and height are the decoded
picture's, positive and within RET_FORMATS. `byte_length` counts the bytes
sent: for raw pixels it must equal checked `width * height * 4`, and for a file
it is the file's length, which is positive. One resource-count slot and the
decoded size, checked `width * height * 4`, must fit the opening owner's
remaining reserved usage, whatever the format, and `byte_length` must be
representable by the implementation's negotiated physical staging policy. A successful
RET_RESULT opens the upload; chunks sent before it are state errors. Another
owner's idle usage does not admit this resource and an upload does not alter
aggregate owner reservations.

`RESOURCE_CHUNK` begins with exact prefix `<QQQQ>` followed by bytes:

```text
u64 owner_id
u64 owner_generation
u64 resource_id
u64 offset
u8  data[payload_length - 32]
```

Data is nonempty and no longer than `max_resource_chunk_bytes`. Offset must
equal the number of bytes already accepted; chunks are contiguous, ordered,
and non-overlapping. The client must observe CREDIT covering one complete chunk
before sending the next, so bounded receiver storage never depends on an
unbounded run of chunks. Because transactions run between chunks, a
transaction waits behind at most one chunk. The terminal, which knows its own
link, therefore advertises a `max_resource_chunk_bytes` that the link carries
in about one frame's time, and the client sends chunks of that size, the last
carrying what remains. A well-framed chunk with stale authority returns
RET_STALE_OWNER and a same-owner wrong resource returns RET_INVALID without
touching the actual upload, as specified above. Only after the full upload tuple
matches do bad offset, empty data, excessive chunk length, checked end-offset
overflow, or end past declared byte length return RET_INVALID and destroy that
exact upload. The terminal consumes the complete frame, releases the destroyed
upload's uncommitted owner-wide resource-usage charge and physical staging, and
sends RET_RESULT for RESOURCE_CHUNK. The owner's quota reservation and aggregate
reservation ledger remain unchanged. It never accepts a prefix or retains a
retryable partial chunk.

`RESOURCE_COMMIT <QQQ>` names owner, generation, and resource. It is valid only
for the exact open upload tuple and after exactly `byte_length` bytes. A wrong
owner/generation returns RET_STALE_OWNER and a same-owner absent/wrong resource
returns RET_INVALID; neither changes the actual upload. For an exact tuple,
incomplete data returns RET_INVALID and destroys the upload. Otherwise the
terminal decodes a file before publishing the immutable resource and returning
RET_OK; raw pixels need no decoding. A file that does not decode, or decodes
to another width or height than declared, returns RET_BAD_CONTENT and
destroys the exact upload without creating the ID. Each exact-upload rejection releases its
uncommitted owner-wide resource-usage charge and physical staging but no owner
quota reservation. No exact-upload COMMIT error leaves a commit-uncertain
upload open. The acknowledged resource ID high-water remains consumed.

`RESOURCE_ABORT` is a reserve message with exact layout `<QQQH6x>`: owner,
generation, resource ID, and reason. Reason is 0 caller cancel, 1 reset/rebuild
cancel, or 2 local shutdown; other values are invalid. It destroys only the
matching open upload and returns RET_ABORTED. It never publishes a resource.

`RESOURCE_DROP <QQQ>` names owner, generation, and resource. It succeeds only
outside a transaction/upload and when the resource has no reference in either
the active model or a committed hidden rebuild. It releases that resource's
owner-wide count and byte usage and returns RET_OK. It does not shrink the
owner reservation or aggregate live-owner reservation sums; an owner gives
that space back with OWNER_RESIZE. Dropping an absent ID is RET_INVALID; IDs
are not reused.

### 8.1 Pixel size of a picture area

Before it makes an image resource, a client can ask how many pixels a cell
rectangle covers on the selected surface, so that it never decodes, holds,
or sends more pixels than the screen can show. The answer is advice only. The
terminal still scales every resource to its IMAGE object's rectangle by the
object's fit, whatever size the resource has.

`PIXELS_QUERY` has exact layout `<QiiII>`:

```text
u64 query_id
i32 cell_x
i32 cell_y
u32 cols
u32 rows
```

The rectangle is a `CELL_RECT32` in the selected surface's cell grid.
`query_id` is a nonzero value that the client chooses and the answer echoes.
The client may send a query only while RETAINED-1 is enabled with
`RET_RGBA_IMAGE`, the session is ACTIVE, and no CELL or PRESENT transaction,
resource upload, or RET_RESULT is outstanding. At most one query may be
unanswered: the client sends another only after it has received the answer to
the last. A query with a zero ID or a zero extent, or one that breaks any of
these rules, is a fatal protocol error under the base contract. A terminal
without `RET_RGBA_IMAGE` skips and recredits the query under the APT-1
unknown-optional rule and sends no answer.

The terminal answers each query with exactly one `PIXELS` frame of exact
layout `<QQiiIIII>`:

```text
u64 query_id
u64 geometry_generation
i32 cell_x
i32 cell_y
u32 cols
u32 rows
u32 pixel_width
u32 pixel_height
```

It echoes the query's ID and rectangle and names the geometry generation, as
RESIZE carries it, for which it computed the answer. `pixel_width` and
`pixel_height` count the physical pixels the whole rectangle would cover at
the selected sink's current cell scale, including any part outside the
surface; a count larger than u32 can hold is answered as the u32 maximum.
Where parts of the surface differ in pixel density, the terminal
answers for the densest part the rectangle covers. Both are zero when no sink
is selected or the selected sink has no pixel raster; one is never zero
without the other.

The answer is ordinary terminal-to-client traffic, sent in stream order after
the terminal consumes the query. Input the terminal sent in the meantime may
have used the client's grant, so the client needs no spare grant to ask. If
the grant has no room for the 80-byte answer frame when the terminal consumes
the query, the terminal owes the answer: it sends no other ordinary frame
until a CREDIT makes room and the answer has gone. The query frame is
recredited as any ordinary frame is.

An answer stays useful while its geometry generation is current, and the
terminal never sends an answer nobody asked for. After a RESIZE with a newer
generation or a soft reset, the client asks again if it needs to. The
selected sink can also change without either, so a client may ask again at
any time. A soft reset or epoch end cancels an unanswered query, which then
gets no answer.

## 9. Regions

Regions bind retained logical coordinates and physical clipping to the
selected cell geometry. DEFINE and REPLACE have exact layout
`<QQQiiIIIIIIiI>`:

```text
u64 owner_id
u64 owner_generation
u64 region_id
i32 logical_x
i32 logical_y
u32 logical_cols
u32 logical_rows
u32 clip_x
u32 clip_y
u32 clip_cols
u32 clip_rows
i32 z_order
u32 flags
```

`logical_cols` and `logical_rows` are positive. The logical rectangle may be
partially or wholly outside the selected surface; exact origin-plus-extent
addition is performed in a wider integer domain and does not impose an i32
endpoint ceiling. Flags bit 0 is initial visibility, bit 1 enables the
independent physical clip, bit 2, `MODAL`, which requires `RET_DIALOGS`,
makes the region a modal scope as described below, and bit 3, `GROUND`, which
requires `RET_CHROME`, fills the region's clipped viewport with the terminal
look's opaque surface ground before painting its draws; other bits are zero. When bit 1 is clear, all four
clip fields are canonically zero. When bit 1 is set, the all-zero clip is the
sole fully-clipped encoding. Otherwise both clip extents are positive, the clip
lies within the selected surface, and it lies within the intersection of that
surface and the logical rectangle. A noncanonical empty or out-of-intersection
clip rejects the transaction.

Renderers first resolve every object's full logical cell rectangle, then
intersect paint and hit-test geometry with the region's physical clip (when
enabled) and the selected surface. They do not rewrite, clamp, or crop retained
model geometry. Native raster rectangles, draw calls, and temporary surfaces
must be constructed only from the bounded visible intersection; a legal large
or offscreen logical rectangle is not permission to allocate a logical-size
offscreen buffer.

Region IDs are nonzero and strictly increasing on DEFINE. REPLACE requires an
existing exact-owner region and is its complete definition. `REGION_DROP
<QQQ>` names owner, generation, and ID. Commit validates that no surviving
object or control refers to a dropped region. Overlapping regions render by
signed region z-order, then owner ID, then region ID in ascending back-to-front
order. Within one region, objects and control roots render in ascending signed
z-order; at equal z-order objects render before control roots, and IDs break
the remaining ties in ascending order. A control's descendants render with
their root, except that an open menu popup renders after every other draw of
its region.

The selected renderer's immutable hit map follows that same painter order.
Each visible region contributes an occlusion barrier for its logical rectangle
intersected with its physical clip and the selected surface, followed by that
region's control targets. Reverse hit-testing first selects a control in the
top region or stops at its barrier, so an empty region or one containing only
non-control draws cannot click through to a lower region. Within a region, the
topmost control surface under a point takes it, so a control drawn over part
of another, such as a button inside a dialog, receives the points it covers.
Non-control draws
remain pointer-transparent relative to controls in the same region: the
current generic OBJECT vocabulary carries neither object input policy nor
per-pixel opacity semantics, and changing that rule requires an explicit
renderer-neutral semantic extension rather than pixel inference.

A visible `MODAL` region is a modal scope. Its barrier already keeps every
point it covers from the regions beneath it. In addition, every control of a
region beneath it whose root bounds meet that barrier is inactive while the
modal region is visible: the terminal emits no `CONTROL_EVENT` for it, and the
renderer may show it as inactive, for example dimmed, without hiding it,
moving it, or changing its committed state. A client places a prompt or a
dialog in a modal region whose rectangle covers the part of the screen the
prompt or dialog holds modal, such as its application's pane, and places the
prompt's or dialog's own controls in that region. A barrier point that none of
the modal region's controls covers still shows CELL or residual content, and
a raw pointer gesture may start there as below; the client decides what such
input means while its modal scope is open.

A region barrier point that no control surface covers shows CELL or residual
content, so a pointer gesture may start there and reach the client as raw
`POINTER` at that cell (APT-1 Section 12). The visible root bounds of every
`MENU_BAR`, `TABSET`, `TEXT_AREA`, `TEXT_GRID`, `ITEM_VIEW`, `DOCUMENT`,
`TASKBAR`, `FIELD`, `DIALOG`, and `BUTTON`, and every open menu popup, are
control surfaces laid out by the renderer: a point on one never starts a raw
gesture. It resolves to an activatable target, to a `TEXT_AREA`/`TEXT_GRID`
position, an `ITEM_VIEW` item, or a `DOCUMENT` link under SEMANTIC-CONTENT-1,
to a TEXT `FIELD` position under Section 9.2, or to nothing.

Regions are stamped with PRESENT_BEGIN `geometry_generation`. A resize makes
the active retained plane hidden and layout-rebuild-required. A layout reveal
is invalid until every surviving region is stamped with the new generation.

### 9.1 Semantic controls

`RET_CONTROLS` defines the independent CONTROL identity namespace and its menu
kinds; `RET_CONTROL_COLLECTIONS` adds text, grid, and tab kinds,
`RET_CONTROL_ITEMS` the item view, `RET_TASKBARS` taskbar roots and entries,
`RET_FIELDS` typed fields, `RET_CONTROL_DOCUMENTS` the document, and
`RET_DIALOGS` dialogs and buttons, in that same namespace. `CONTROL_DEFINE` and `CONTROL_REPLACE` have the exact
80-byte prefix `<QQQHHiQQIiiIIIII>`, followed immediately by `label_bytes`
bytes, `shortcut_bytes` bytes, and `content_bytes` bytes with no padding:

| Offset | Field | Type |
|---:|---|---|
| 0 | `owner_id` | u64 |
| 8 | `owner_generation` | u64 |
| 16 | `control_id` | u64 |
| 24 | `control_kind` | u16 |
| 26 | `state` | u16 |
| 28 | `z_order` | i32 |
| 32 | `region_id` | u64 |
| 40 | `parent_control_id` | u64 |
| 48 | `order` | u32 |
| 52 | `cell_x` | optional i32 |
| 56 | `cell_y` | optional i32 |
| 60 | `cell_cols` | optional u32 |
| 64 | `cell_rows` | optional u32 |
| 68 | `label_bytes` | u32 |
| 72 | `shortcut_bytes` | u32 |
| 76 | `content_bytes` | u32 |

The checked sum `80 + label_bytes + shortcut_bytes + content_bytes` is the
exact payload length and must fit the negotiated inbound payload maximum. The
label and shortcut are well-formed UTF-8 scalar text and contain no C0 control
scalar or DEL. They are logical text: the renderer lays each one out as one
AUTO paragraph under `APT-1-TEXT.md` Section 10. There is no control-specific
label, shortcut, content-item, or payload capacity. The complete variable record must fit this frame and the
retained transaction maximum; all carried semantic text counts against the
owner's existing aggregate UTF-8 reservation.

Control kinds are:

| Value | Name |
|---:|---|
| 1 | `MENU_BAR` |
| 2 | `MENU` |
| 3 | `MENU_ITEM` |
| 4 | `MENU_SEPARATOR` |
| 5 | `TEXT_AREA` (requires `RET_CONTROL_COLLECTIONS`) |
| 6 | `TEXT_GRID` (requires `RET_CONTROL_COLLECTIONS`) |
| 7 | `TABSET` (requires `RET_CONTROL_COLLECTIONS`) |
| 8 | `TAB` (requires `RET_CONTROL_COLLECTIONS`) |
| 9 | `ITEM_VIEW` (requires `RET_CONTROL_ITEMS`) |
| 10 | `TASKBAR` (requires `RET_TASKBARS`) |
| 11 | `TASK` (requires `RET_TASKBARS`) |
| 12 | `LAUNCHER` (requires `RET_TASKBARS`) |
| 13 | `FIELD` (requires `RET_FIELDS`) |
| 14 | `DOCUMENT` (requires `RET_CONTROL_DOCUMENTS`) |
| 15 | `DIALOG` (requires `RET_DIALOGS`) |
| 16 | `BUTTON` (requires `RET_DIALOGS`) |

Menu controls, `TABSET`, `TAB`, `TASKBAR`, `TASK`, and `LAUNCHER` require
`content_bytes = 0`. `DIALOG` requires the canonical DLG1 content of Section
9.3 and `BUTTON` the canonical BTN1 content of Section 9.4. `TEXT_AREA`
and `TEXT_GRID` require one canonical STX1 text collection, `ITEM_VIEW`
one canonical ITM1 item collection, and `DOCUMENT` one canonical DOC1
document. Their exact header, item, block, graph, state,
replacement, and quota rules are specified in the MegaPad-owned
`docs/rich-terminal/SEMANTIC-CONTENT-1.md` contract. Menu and collection
roots use the same CELL_RECT32 geometry contract. TEXT_GRID content carrying NUMBER, FORMULA,
or ERROR roles requires `RET_GRID_CELLS`; headers and ordinary CONTENT cells
remain part of `RET_CONTROL_COLLECTIONS`. These roles describe guest-supplied
display text and never authorize host numeric parsing or formula evaluation.
FIELD requires the canonical
FDC1 content specified in Section 9.2.

State bits are:

| Bit | Name | Meaning |
|---:|---|---|
| 0 | `VISIBLE` | this control is locally visible |
| 1 | `ENABLED` | this control is locally enabled |
| 2 | `OPEN` | this menu's child surface is open |
| 3 | `SELECTED` | this kind's authoritative selection/focus state |
| 4 | `CHECKED` | this menu item carries checked state |
| 5 | `MINIMIZED` | this task's application is minimized |

Bits 6 through 15 are zero. The all-zero bound tuple means bounds are absent;
otherwise the cell origins are signed i32 and both extents are positive u32.
Their exact endpoints use the same wider-integer rule as every CELL_RECT32, and
root bounds are relative to the named region's logical origin. TASK and
LAUNCHER bounds are instead relative to their TASKBAR root. Bounds constrain
the renderer-neutral root placement/available rectangle but do not prescribe
fonts, menu metrics, popup direction, pixels, or hit boxes. The selected
renderer owns exact descendant menu geometry, bounded clipping,
rasterization, and hit testing.

The final menu control graph is canonical:

* `MENU_BAR` is a menu root with `parent_control_id = 0`, `order = 0`, a
  present positive bounds tuple, and a caller-selected signed `z_order`;
* `MENU` has a same-owner, same-generation, same-region `MENU_BAR` parent;
* `MENU_ITEM` and `MENU_SEPARATOR` have a same-owner, same-generation,
  same-region `MENU` parent;
* every non-root menu control has zero bounds and `z_order = 0`; `order` is unique
  among children of one parent, need not be contiguous, and determines sibling
  order before `control_id` is used as the final tie-breaker;
* `MENU_BAR` has empty label and shortcut and permits only `VISIBLE` and
  `ENABLED`;
* `MENU` requires a nonempty label, has an empty shortcut, and permits only
  `VISIBLE`, `ENABLED`, `OPEN`, and `SELECTED`;
* `MENU_ITEM` requires a nonempty label, permits an optional shortcut, and
  permits only `VISIBLE`, `ENABLED`, `SELECTED`, and `CHECKED`;
* `MENU_SEPARATOR` has empty label and shortcut and permits only `VISIBLE`;
* `OPEN` or `SELECTED` requires that same control's `VISIBLE` and `ENABLED`
  bits; and
* one MENU_BAR has at most one `OPEN` MENU and at most one `SELECTED` MENU;
  one MENU has at most one `SELECTED` MENU_ITEM. More than one MENU_ITEM may be
  `CHECKED`.

Visibility and enablement cascade through ancestors. Children of a MENU are
effectively invisible while that menu lacks `OPEN`, even if their local
`VISIBLE` bit remains set. These rules make the fixed-depth parent graph
acyclic without a separate depth or control-count limit.

The taskbar graph uses explicit guest-authored cell slots:

* `TASKBAR` is a root with `parent_control_id = 0`, `order = 0`, one positive
  row of bounds, and caller-selected signed `z_order`. Its label, shortcut,
  and content are empty. It permits only `VISIBLE` and `ENABLED`.
* `TASK` and `LAUNCHER` have a same-owner, same-generation, same-region
  TASKBAR parent and `z_order = 0`. Their bounds are present, with nonnegative
  `cell_x`, `cell_y = 0`, positive `cell_cols`, and `cell_rows = 1`. The exact
  wider-integer right endpoint must not exceed the root's width.
* Each entry has a nonempty label and optional shortcut. Both strings are
  strict UTF-8 scalar text and exclude C0, DEL/C1, U+2028, and U+2029. The
  additional single-line exclusions apply only to these new control kinds.
* TASK permits `VISIBLE`, `ENABLED`, `SELECTED`, and `MINIMIZED`. A selected
  task must be locally visible and enabled and cannot also be minimized.
  LAUNCHER permits only `VISIBLE` and `ENABLED`.
* All child slots, including hidden or disabled entries, are pairwise
  disjoint. Abutting slots and unclaimed gaps are valid. Child `order` values
  are unique within the root and need not be contiguous. At most one TASK
  per root is selected. The complete transaction's final graph determines
  these sibling constraints, so an atomic selection transfer can publish
  either entry first.

Taskbar visibility and enablement cascade from its root. Minimized tasks
remain activatable when effectively visible and enabled. The guest decides
what activation means for its task or launcher; the terminal emits the
existing ACTIVATE event and never changes task selection, minimization,
application lifecycle, or launcher state itself. The renderer keeps the exact
entry slot and root geometry across appearances, clips its material and
typography to those slots, and claims the entire visible taskbar root as a
control surface. Empty gaps and disabled entries do not become raw POINTER
targets. App titles or CELL glyphs never supply inferred task identity.

Dialogs and buttons are roots:

* `DIALOG` and `BUTTON` have `parent_control_id = 0`, `order = 0`, present
  positive bounds, and a caller-selected signed `z_order`. Neither has
  children.
* A `DIALOG`'s label is its optional title and its shortcut is empty. It
  permits only `VISIBLE`. A `BUTTON` has a nonempty label and an optional
  shortcut, and permits `VISIBLE`, `ENABLED`, and `SELECTED`, which marks the
  button that has the keyboard.
* Both strings of both kinds are strict UTF-8 scalar text and exclude C0,
  DEL/C1, U+2028, and U+2029.

A dialog's contents are other roots of the same owner, generation, and region
whose bounds lie inside the dialog's bounds and whose `z_order` is greater
than the dialog's: its buttons, and any fields, item views, or other controls
the client puts inside it. A renderer that presents a dialog other than
visually, such as by speech, presents those contents as part of it. The
renderer draws the dialog's own frame, title, and message, and the contents
draw over it in painter order. A dialog with the DLG1 `NOTICE` flag is a
notice: a transient message that the client shows and later drops on its
own, usually with no contents. The guest decides what activating a button
means; the terminal emits `ACTIVATE` and never closes a dialog, changes its
contents, or changes a button's state itself.

`CONTROL_DEFINE` requires a nonzero ID strictly greater than the owner's prior
CONTROL high-water. That high-water is independent of the OBJECT high-water;
equal numeric IDs in the two namespaces are distinct. `CONTROL_REPLACE`
requires an existing exact-target control and resends its complete wire record.
Menu, TABSET, and TASKBAR records remain state-only replacements; TAB, TASK,
and LAUNCHER may replace state, label, and shortcut; BUTTON may replace state,
label, shortcut, and its BTN1 content; TEXT_AREA, TEXT_GRID,
ITEM_VIEW, DOCUMENT, FIELD, and DIALOG may replace state and their complete content. Changed
content requires a strictly newer content revision; state-only changes preserve
the current content revision. FIELD labels and DIALOG titles remain fixed for their identity. Every identity, kind,
authority, hierarchy, order, bounds, and geometry field remains exact. The
proposed value still undergoes normal control policy, dependency, quota, and
final-graph validation.
Taskbar geometry and hierarchy follow the same stable-identity rule: resize
or layout changes use the existing rebuild flow, dropping old controls and
defining new controls with fresh IDs where their bounds, parent, or order
change. TASKBAR does not add a geometry-changing CONTROL_REPLACE exception.
`CONTROL_DROP <QQQ>` names owner, generation, and control ID. A surviving child
of a dropped control makes commit invalid. IDs are not reused within an owner
generation.

Each committed control consumes one slot from the target's existing
`object_quota`. Each STX1 or ITM1 item carried by a text, grid, or item-view
control, and each DOC1 block carried by a document, consumes one additional
slot because it is a separately retained,
stable-keyed value that a selected renderer may need to
materialize. Each FDC1 choice consumes one additional slot, including choices
that are not the current value. OBJECTs, controls, and semantic items are summed before the
comparison. Label, shortcut, and semantic-content text bytes are summed with
GLYPH_RUN and READOUT text against the same `utf8_byte_quota`. The terminal
adds no `max_controls`, `max_semantic_items`, control-text maximum, or other
hard capacity. Negotiated inbound payload, retained transaction bytes, the
shared object quota, and the aggregate UTF-8 quota are the complete logical
bounds.

The selected rich renderer owns each accepted semantic control's
representation and any applicable hit-test geometry. The client must not also
describe the same claimed rich area as a duplicate glyph/object control; the
mandatory CELL plane remains a complete independent fallback. The terminal
does not mutate `OPEN`, `SELECTED`, or application activation state as a side
effect of local interaction. It reports intent and the client publishes any
resulting authoritative state in a later transaction.

`CONTROL_EVENT` (`0205`) is an ordinary terminal-to-client input frame. Its
40-byte `<QQQHHIQ>` prefix is followed by a tail chosen by `event_kind`:

| Offset | Field | Type |
|---:|---|---|
| 0 | `owner_id` | u64 |
| 8 | `owner_generation` | u64 |
| 16 | `control_id` | u64 |
| 24 | `event_kind` | u16 |
| 26 | `modifiers` | u16 |
| 28 | `reserved` = 0 | u32 |
| 32 | `model_revision` | u64 |
| 40 | kind-specific tail | see below |

| Kind | Name | Exact payload | Target kinds | Feature |
|---:|---|---:|---|---|
| 1 | `ACTIVATE` | 40 bytes | `MENU`, `MENU_ITEM`, `TAB`, `TASK`, `LAUNCHER`, writable INTEGER or CHOICE `FIELD`, `BUTTON` | 8; `TAB` also 9; task entries also 13; FIELD also 14; BUTTON also 17 |
| 2 | `PLACE` | 64 bytes | `TEXT_AREA`, `TEXT_GRID`, writable TEXT `FIELD` | 8 and 9; FIELD 8 and 14 |
| 3 | `EXTEND` | 64 bytes | `TEXT_AREA`, writable TEXT `FIELD` | 8 and 9; FIELD 8 and 14 |
| 4 | `SCROLL` | 48 bytes | `TEXT_AREA`, `TEXT_GRID`, `ITEM_VIEW`, `DOCUMENT`, `DIALOG` without `NOTICE` | 8 and 9; `ITEM_VIEW` also 10; `DOCUMENT` also 16; `DIALOG` 8 and 17 |
| 5 | `FOLLOW` | 64 bytes | `TEXT_AREA`, `DOCUMENT` | 8 and 9; `DOCUMENT` also 16 |
| 6 | `SELECT` | 64 bytes | `ITEM_VIEW` | 8, 9, and 10 |
| 7 | `OPEN` | 64 bytes | `ITEM_VIEW` | 8, 9, and 10 |
| 8 | `EXPAND` | 64 bytes | `ITEM_VIEW` | 8, 9, and 10 |
| 9 | `COLLAPSE` | 64 bytes | `ITEM_VIEW` | 8, 9, and 10 |
| 10 | `CHECK` | 64 bytes | `ITEM_VIEW` | 8, 9, and 10 |
| 11 | `ADJUST` | 56 bytes | writable INTEGER or CHOICE `FIELD` | 8 and 14 |

`PLACE`, `EXTEND`, and `FOLLOW` end with the position tail `<QQII>`: u64
`content_revision`, u64 `item_key`, u32 `scalar_offset`, and u32 `reserved` =
0. `SELECT`, `OPEN`, `EXPAND`, `COLLAPSE`, and `CHECK` end with the item tail
of the same shape, u64 `content_revision`, u64 `item_key`, and two u32
`reserved` = 0. `SCROLL` ends with `<hhI>`: i16 horizontal wheel detents, i16
vertical wheel detents, and u32 `reserved` = 0, with at least one nonzero
detent count. `ADJUST` ends with `<Qq>`: positive u64 `content_revision` and
nonzero signed i64 `adjustment`. It carries no item key, scalar offset, or wheel
fields. The amount is an adjustment-step count/direction interpreted by the
guest against this exact committed FDC1 content. The guest chooses application
boundary behavior and publishes the resulting value; the host never changes
the retained field value in response to this intent. All other kind values,
lengths, and nonzero reserved fields are
invalid. Modifier bits are the APT-1 KEY modifier bits and all other bits are
zero. SEMANTIC-CONTENT-1 defines how a position names STX1 or DOC1 content
and an item names ITM1 content, and Section 9.2 how a position names a TEXT
field's value.

The terminal may emit an event only for the exact active owner generation and
control ID of a target kind listed for it, when the complete current control
and all of its ancestors are effectively visible and enabled, and no visible
`MODAL` region above its region makes it inactive (Section 9). `MENU_BAR`,
`MENU_SEPARATOR`, `TABSET`, and `TASKBAR` never emit `CONTROL_EVENT`. A
`DIALOG`, which has no enabled state, emits only `SCROLL`, while it and its
ancestors are effectively visible, and a notice emits none. FIELD events
require writable content. `ACTIVATE` and
`ADJUST` require INTEGER or CHOICE content, and `ADJUST` also the exact
current `content_revision`; `PLACE` and `EXTEND` require TEXT content. A
BUTTON activates when it is effectively visible and enabled.

The event's `model_revision` is exactly the current global revision of the
complete composite containing the hit-tested control, after that same revision
has been physically presented and acknowledged by the selected view sink. A
hidden target, an unacknowledged view, a superseded control record, or a newer
logical revision pending display cannot produce `CONTROL_EVENT`; bounded raw
intent is retained/backpressured until an exact current view is eligible or is
discarded as stale. The client revalidates owner, generation, control identity,
kind, state, revision, and any position before routing the event through its
authoritative UIDL/widget action path.

### 9.2 Typed FIELD content (FDC1)

FIELD is a root CONTROL with positive bounds, `parent_control_id = 0`,
`order = 0`, a caller-selected signed z order, an optional label, and an empty
shortcut. Allowed state bits are VISIBLE, ENABLED, and SELECTED. SELECTED still
requires visible and enabled state. The optional outer label is immutable for
that control identity; its layout slot is committed in FDC1. The root's bounds,
region, identity and hierarchy follow the normal immutable CONTROL replacement
rules. Complete newer content may replace type, value, choices, constraints,
label/value slots, and read-only metadata atomically.

The content starts with exact `<IHHQIIiiIIiiIIqqqqII>` (96 bytes):

| Offset | Field | Type |
|---:|---|---|
| 0 | tag = `0x31434446` (`FDC1`) | u32 |
| 4 | version = 1 | u16 |
| 6 | kind: INTEGER=1, CHOICE=2, TEXT=3 | u16 |
| 8 | content revision, positive | u64 |
| 16 | flags: READ_ONLY bit 0, MASKED bit 1; other bits zero | u32 |
| 20 | reserved = 0 | u32 |
| 24 | label x, y, columns, rows | i32, i32, u32, u32 |
| 40 | value x, y, columns, rows | i32, i32, u32, u32 |
| 56 | current numeric value | i64 |
| 64 | minimum | i64 |
| 72 | maximum | i64 |
| 80 | step | i64 |
| 88 | choice count | u32 |
| 92 | trailing text byte count | u32 |

Both rectangles are relative to the root's origin. Their mathematical
endpoints use exact addition. Value bounds have positive extents and are fully
contained in the root. Label bounds have positive extents exactly when the
outer CONTROL label is nonempty, and otherwise are canonical all-zero. Every
nonempty label rectangle is fully contained in the root. The two rectangles
do not overlap; touching edges are valid. The renderer preserves the declared
rectangles and independently clips each single-line string within its slot.
It must not infer geometry from the label or value, reflow adjacent controls,
or clip a grapheme into a neighboring slot.

INTEGER requires `minimum <= value <= maximum` and `step > 0`; signed i64
extremes are valid when these constraints hold. There is no alignment-to-step
requirement on the current value. Choice count and trailing text byte count
are zero. Its display text is the ordinary signed decimal representation of
the committed value.

CHOICE requires positive choice count, zero minimum, maximum, step, and text
byte count, and a current value matching exactly one choice. Each choice is
`<qII>` (16 bytes): signed i64 value, u32 label byte count, and reserved u32
zero, immediately followed by its label bytes. Labels are nonempty, values are
unique, and wire order is semantic choice order. Duplicate display labels are
valid because choice identity is the signed value. Display text is the label
of the current value; it must not use the value as an array index.

TEXT requires zero value, minimum, maximum, step, and choice count. The header
is followed by the 16-byte edit record `<IIII>`: u32 caret, u32 anchor, u32
scroll, and u32 placeholder byte count. Then come the exact UTF-8 value, whose
length is the header's trailing text byte count, and the exact placeholder
bytes. An empty value and an empty placeholder are valid. The value is the
text as it stands, which the guest may still be editing.

The value is one paragraph of automatic direction (`APT-1-TEXT.md` Section
7.1), laid out as SEMANTIC-CONTENT-1 lays out a TEXT_AREA row: its characters
take their cells in visual order, a value that resolves to LTR starts at the
value slot's left edge, and one that resolves to RTL is mirrored and starts at
its right edge. `scroll` counts cells from the value's start edge, as a
TEXT_AREA's column origin does, and is at most the value's width in cells
(`APT-1-TEXT.md` Section 4). The caret and the anchor are Unicode-scalar
offsets into the value, each at most its scalar count. The client places them
on character boundaries; a renderer treats an offset inside a character as
that character's start. An anchor equal to the caret means there is no
selection. While the field is `SELECTED`, which for a TEXT field means it has
the keyboard, and is not READ_ONLY, the renderer shows the caret and any
selection between anchor and caret as `APT-1-TEXT.md` Section 9.2 says;
otherwise it shows neither. While the value is empty, the renderer shows the
placeholder in the value slot, laid out like a value with no scroll, in a look
distinct from a value. A placeholder is never a value and has no positions.

MASKED is valid only on TEXT. It says the value stands for a secret: the
guest sends one mask character for each character of the secret, never the
secret itself, and the caret, anchor, and scroll count those mask characters.
A renderer shows the value as sent and must not offer to copy it.

The host never edits a TEXT value. A primary press on the value slot of a
writable TEXT field sends `PLACE`, and a press with Shift held, or motion with
the primary button held after a `PLACE` on the same field, sends `EXTEND`.
Their position tail carries the field's FDC1 content revision, item key zero,
and the scalar offset that `APT-1-TEXT.md` Section 9.1 gives for the point in
the terminal's layout of the value at its scroll: the start of the character
drawn under the point, the value's end for a point past its content on its
end side, and offset zero for an empty value. During such motion a point
outside the value slot is first clamped to the slot's nearest edge. A press on
the label slot or on a gap emits nothing. The client revalidates the event as
for any position and routes it to the widget whose state the field carries,
which focuses the field if needed, moves its caret, or for `EXTEND` its caret
while keeping or starting its selection, and publishes the result in a later
transaction. Keys and text reach the guest through the ordinary input path.

Outer FIELD labels, choice labels, TEXT values, and placeholders are clean single-line
Unicode-scalar UTF-8. C0 (`U+0000..001F`), DEL and C1 (`U+007F..009F`), and
`U+2028` and `U+2029` are forbidden. Each exact byte count is independently
checked; no padding or trailing bytes are valid. The sum of outer label and
all content text bytes, placeholders included, consumes aggregate UTF-8 quota.
One root plus every
choice consumes object quota, including hidden or read-only controls. Numeric
display formatting adds no stored guest UTF-8 bytes. There are no family-local
text or choice limits beyond the wire widths and enclosing negotiated quotas.

READ_ONLY controls remain displayable and may retain descriptive selection,
but cannot emit ACTIVATE, ADJUST, PLACE, or EXTEND. Host interaction reports intent without
changing any committed value, choice, flags, caret, or selection. A producer handles
ADJUST using its own clamp, wrap, or refusal policy, and publishes complete
newer FDC1 content when the value changes. A stale content revision cannot be
reinterpreted against a newer choice list or numeric constraint set.

Unsupported FDC1 versions, kinds or flags, MASKED on a field that is not TEXT,
a caret, anchor, or scroll out of range, noncanonical unused fields,
malformed strings, and invalid geometry reject the entire transaction.
Feature discovery remains optional, with complete CELL fallback when FIELDS
is unavailable or unrecognized. Supporting a codec does not automatically
enlarge an existing product's advertised policy.

### 9.3 Dialog content (DLG1)

DIALOG content starts with the exact 56-byte header `<IHHQIIiiIIiiII>`, and
the exact message bytes follow it with no padding:

| Offset | Field | Type |
|---:|---|---|
| 0 | tag = `0x31474C44` (`DLG1`) | u32 |
| 4 | version = 1 | u16 |
| 6 | flags: NOTICE bit 0, HAS_SCROLL bit 1, HAS_LINE_LOOKS bit 2; other bits zero | u16 |
| 8 | content revision, positive | u64 |
| 16 | severity | u32 |
| 20 | message byte count | u32 |
| 24 | title x, y, columns, rows | i32, i32, u32, u32 |
| 40 | message x, y, columns, rows | i32, i32, u32, u32 |

Severity is `NEUTRAL=0`, `INFO=1`, `SUCCESS=2`, `WARNING=3`, or `ERROR=4`, as
for STATUS_FIELD (Section 11.11); other values are reserved. Severity and
NOTICE are guest-authored metadata, and the renderer chooses their look.

Both rectangles are relative to the root's origin, with exact endpoint
arithmetic. The title rectangle has positive extents exactly when the CONTROL
label is nonempty, and the message rectangle exactly when the message is
nonempty; an absent rectangle is canonical all-zero. Each present rectangle
lies fully inside the root, and the two do not overlap. Touching edges are
valid.

The message is clean Unicode-scalar UTF-8 whose lines are separated by U+000A
LINE FEED. It contains no other C0 scalar, no DEL or C1, and neither U+2028
nor U+2029. A message with `n` line feeds has `n + 1` lines, at most the
message rectangle's rows, and an empty line is valid. The client breaks the
message into lines; the renderer never rewraps or joins them. Line `i` is
shown on row `i` of the message rectangle, counted from its top, as one
paragraph of automatic direction aligned to its start edge, and the title is
shown in the title rectangle the same way. Both are logical text laid out as
renderer-laid-out labels are (`APT-1-TEXT.md` Section 10), and a line or title
wider than its rectangle is clipped at its end side.

Optional trailers follow the message bytes with no padding, in bit order:

- When `HAS_SCROLL` (bit 1) is set (only on non-notice dialogs with a nonempty
  message), 12 bytes `<III` carry `(scroll_top, scroll_total, scroll_view)` with
  `scroll_total >= 1`, `scroll_view >= 1`, and
  `scroll_top <= max(0, scroll_total - scroll_view)`. When `scroll_total >
  scroll_view`, the renderer paints a look-owned scrollbar beside the message.
- When `HAS_LINE_LOOKS` (bit 2) is set (only with a nonempty message), exactly
  one byte per visible message line carries its semantic emphasis role:
  `TEXT=0`, `LABEL=1`, `VALUE=2`, `FAULT=3`, `HEADING=4`, `HINT=5`; other values
  are reserved. Neither trailer consumes aggregate UTF-8 quota.

The renderer draws the dialog's frame and background over its root, its title
and message in their rectangles, and nothing else; the dialog's contents draw
over it (Section 9.1). A press on the dialog itself, outside its contents,
goes nowhere. A wheel over a dialog that is not a notice sends `SCROLL`: the
client moves the message by the detents, as its own wheel would, and
publishes the lines then in view; the renderer never moves the message
itself. Title and message bytes consume aggregate UTF-8 quota.
Changed severity, flags, message, or rectangles require complete newer DLG1
content with a strictly newer content revision. Unsupported versions, flags,
or severities, malformed text, more lines than message rows, noncanonical
unused fields, and invalid geometry reject the entire transaction.

### 9.4 Button content (BTN1)

BUTTON content is the exact 8-byte `<IHH>`:

| Offset | Field | Type |
|---:|---|---|
| 0 | tag = `0x314E5442` (`BTN1`) | u32 |
| 4 | version = 1 | u16 |
| 6 | flags: DEFAULT bit 0, CANCEL bit 1, DESTRUCTIVE bit 2; other bits zero | u16 |

DEFAULT marks the button that the guest's ordinary confirming key, such as
Enter, chooses, and CANCEL the one its ordinary cancelling key, such as
Escape, chooses. DESTRUCTIVE marks a button whose action discards or deletes
something, and excludes DEFAULT. The flags are guest-authored metadata for
the renderer's look; the terminal never applies keys against them. The label
is shown inside the root as one paragraph of automatic direction, laid out as
a renderer-laid-out label and clipped at its end side, and the shortcut, when
present, the same way. A press on an effectively visible and enabled button
sends `ACTIVATE`, and a press on a disabled one emits nothing. Unsupported
versions or flags and DESTRUCTIVE with DEFAULT reject the entire transaction.

## 10. Generic objects

OBJECT_DEFINE and OBJECT_REPLACE start with exact common prefix
`<QQQHHiQQiiII>` (64 bytes), followed by the exact type body in Section 11:

| Offset | Field | Type |
|---:|---|---|
| 0 | `owner_id` | u64 |
| 8 | `owner_generation` | u64 |
| 16 | `object_id` | u64 |
| 24 | `object_type` | u16 |
| 26 | `flags` | u16 |
| 28 | `z_order` | i32 |
| 32 | `region_id` | u64 |
| 40 | `parent_object_id` | u64 |
| 48 | `cell_x` | i32 |
| 52 | `cell_y` | i32 |
| 56 | `cell_cols` | u32 |
| 60 | `cell_rows` | u32 |

Object flag bit 0 is initial visibility; all other bits are zero. Both extents
are positive and exact exclusive endpoints are computed in a wider integer
domain without an i32 endpoint cap. With parent zero, the cell origin is
relative to the region's logical origin. A nonzero parent must be a GROUP of
the same owner and region; the cell origin is relative to that parent object's
origin. Parentage does not normalize or crop the child rectangle. The final
parent graph must be acyclic. Group visibility cascades; object and region
z-order compare signed, with object ID as the deterministic final tie-breaker.

DEFINE requires a nonzero ID strictly greater than the owner's prior object
high-water mark. REPLACE requires an existing exact-owner object and the same
object type; it is a complete definition. All referenced regions, parents,
resources, and series must survive the same commit. Validation is against the
transaction's final graph, so an ordered set may define dependencies earlier
in the same transaction and may repair references before commit.

`OBJECT_SET_VALUE <QQQq>` names owner, generation, object ID, and signed i64
value. It is valid only for READOUT, METER, and STATUS. Meter values must remain
within its declared range. `OBJECT_SET_VISIBILITY <QQQB7x>` carries a canonical
boolean byte 0 or 1. `OBJECT_DROP <QQQ>` drops the object at commit; surviving
children make commit invalid. These operations count as one retained operation
each.

## 11. Object types and exact bodies

Object type values are:

| Value | Name | Required feature |
|---:|---|---|
| 1 | `GROUP` | VECTOR |
| 2 | `POLYLINE` | VECTOR |
| 3 | `IMAGE` | RGBA_IMAGE |
| 4 | `GLYPH_RUN` | CORE |
| 5 | `READOUT` | INSTRUMENT |
| 6 | `METER` | INSTRUMENT |
| 7 | `STATUS` | INSTRUMENT |
| 8 | `PLOT` | SERIES |
| 9 | `WAVEFORM` | SERIES |
| 10 | `PANE` | PANES |
| 11 | `STATUS_FIELD` | STATUS_FIELDS |
| 12 | `SCROLLBAR` | CHROME |
| 13 | `DIVIDER` | CHROME |

No object type in this table defines an input-producing semantic UI control.
PANE explicitly describes pane chrome and a region relationship; it preserves
the generic OBJECT pointer behavior. The APT-1 base
contract reserves `4000` through `4FFF` for semantic controls; this profile now
defines `CONTROL_DEFINE`, `CONTROL_REPLACE`, and `CONTROL_DROP` at `4000`
through `4002` under `RET_CONTROLS`; feature bit 9 adds text, grid, and tab
kinds, feature bit 10 the item view, and feature bit 16 the document, to
those same messages. Controls remain outside the OBJECT namespace
even though OBJECTs, CONTROL records, STX1 and ITM1 items, and DOC1 blocks
share the owner
object-count and aggregate UTF-8 quotas. A complete GLYPH_RUN screen still cannot, by
itself, satisfy the semantic-control vertical.

### 11.1 GROUP

GROUP has no type body; payload length is exactly 64. It establishes a nested
coordinate and visibility scope. Nesting depth has no separate semantic cap;
it is already bounded by the accepted object quota, and implementations must
validate/traverse iteratively if their native call stack is smaller.

### 11.2 POLYLINE

The body is `<II4BI>` followed by `point_count` points `<II>`:

```text
u32 point_count
u32 stroke_width          (UNORM32 fraction of min(object width,height))
u8  red, green, blue, alpha
u32 path_flags            (bit 0 = closed; other bits zero)
repeat point_count:
  u32 x, y                (UNORM32 relative to object bounds)
```

`point_count` is at least 2 and at most `max_path_points`; `stroke_width` is
nonzero. The points consume the transaction target's path-point usage: a
DEFINE adds `point_count`, a REPLACE changes it by the difference, and a DROP
releases it. Active and hidden usage are checked independently against the
same owner path-point reservation under Section 5. Paths use straight
segments with round joins and round end caps. A closed path adds the
last-to-first segment; it does not imply fill.

### 11.3 IMAGE

The body begins with exact `<QIBB2x>` (16 bytes): resource ID, fit mode,
opacity, and flags. Fit 0 stretches, 1 contains, and 2 covers. Opacity is
0..255 and multiplies resource alpha. The resource must be the same owner
generation, in any format. The renderer resamples the picture to its fitted
size with a filter of its choosing.

Flags bit 0 is `BACKDROP`. With it set, the renderer first paints its own
opaque background over the object's whole rectangle, within its clip, and
then the picture. Letterbox bars, transparent pixels, and pixels faded by
opacity then show that background, never the CELL plane or any other content
beneath the object. Opacity does not apply to the backdrop, and its colour is
the renderer's choice. BACKDROP changes only paint; pointer behavior stays
the generic OBJECT rule.

Flags bit 1 is `CLIP`. With it set, the body continues with exact `<IIII>`
(16 bytes): x, y, cols, and rows of a clip rectangle in cells, relative to
the object's origin. Both extents are positive and the rectangle lies within
the object's. The renderer fits and places the picture against the object's
whole rectangle, as without `CLIP`, and paints the picture and any backdrop
only inside the clip rectangle. A client uses it to show the part of a
picture that a scrolled view shows, such as a figure partly scrolled out of
a `DOCUMENT`. Without `CLIP` the body is exactly 16 bytes, and with it
exactly 32. Other flag bits are zero.

### 11.4 GLYPH_RUN

The body begins with exact `<4B4BHHI>` (16 bytes), followed by `text_bytes`
UTF-8:

```text
u8  foreground_rgba[4]
u8  background_rgba[4]
u16 attributes            (CELL bits 0,1,2,3,5,6; all other bits zero)
u16 reserved = 0
u32 text_bytes
u8  text[text_bytes]
```

Text is well-formed UTF-8 scalar text, contains no CR, LF, or NUL, and is at
most `max_glyph_run_bytes`. A zero maximum disables GLYPH_RUN objects entirely;
when the maximum is positive, empty text is valid and may paint only the run
background.

The text is display text in visual order, as taken from cells
(`APT-1-TEXT.md` Section 10). The renderer segments it into characters and
gives each character as many slots as its width, left to right; the object's
bounds are divided into as many equal slots as the text's total width. The
renderer applies no bidi reordering, mirroring, or joining to it. A producer
puts two adjacent cells in one run only when segmenting their joined scalars
breaks between them, so segmenting a run always reproduces its cells. A
character of width 0 takes no slot.

The renderer composites the background, resolves bold, dim, italic, underline,
reverse, and strike attributes, and rasterizes the glyphs with its authoritative
terminal fonts. CELL blink bit 4 is not admitted because GLYPH_RUN carries no
presentation-phase cadence; a sender requesting it is rejected rather than
acknowledged with missing styling. No font identifier or host-measured glyph
metric crosses the wire. Font choice does not affect accounting: the exact text
byte count contributes to the transaction target's post-commit UTF-8 usage and
must fit that target's copy of the owner reservation under Section 5.

### 11.5 READOUT

The body begins with exact `<8BIIqqII>` (40 bytes), followed by `unit_bytes`
UTF-8:

```text
u8  foreground_rgba[4]
u8  background_rgba[4]
u32 format                (0 integer, 1 fixed, 2 percent)
u32 decimal_places
i64 initial_value
i64 scale
u32 unit_bytes
u32 reserved = 0
u8  unit[unit_bytes]
```

Integer format requires decimal_places zero and scale one. Fixed and percent
require positive scale. Fixed formats the exact mathematical signed rational
`value / scale`. Percent formats the exact mathematical signed rational
`100 * value / scale` and then appends one ASCII `%`. The percent computation
must use a sufficiently wide intermediate or an equivalent checked
quotient/remainder decomposition; an otherwise valid signed i64 value must not
be rejected merely because the intermediate `100 * value` would overflow i64.

The canonical numeric bytes are ASCII signed decimal with no leading zero
except the single zero before a fractional part. When `decimal_places` is zero,
fixed and percent emit no decimal point and no fractional digits. When it is
positive, they emit one ASCII `.` followed by exactly `decimal_places` digits.
The exact unit UTF-8 bytes follow immediately with no implicit separator. No
positive plus sign is emitted; a negative mathematical value retains one ASCII
minus sign even if its rounded magnitude is zero. Signed rational formatting
rounds the final display digit to nearest with ties away from zero; requested
trailing fractional digits are retained. Only the checked formatted-length and
owner-quota preflight below bounds the representation size.

Before DEFINE, REPLACE, or OBJECT_SET_VALUE mutates staging, the receiver must
compute the complete formatted byte length—including minus sign, digits,
decimal point, percent sign, and unit—using checked arithmetic without first
allocating an unbounded string. That length must be at most
`max_glyph_run_bytes` and the transaction target's post-commit sum of
GLYPH_RUN text plus complete
READOUT formatted bytes must fit that target's copy of the owner's
`utf8_byte_quota`. The complete formatted READOUT consumes target-local usage;
its unit is not charged a second time. Failure is a transaction error and
leaves the prior object/value and active or hidden usage unchanged. Unit text
independently obeys GLYPH_RUN UTF-8 scalar/control rules.

### 11.6 METER

The body is exact `<8BIIqqqQ>` (48 bytes): foreground RGBA, background RGBA,
orientation (0 horizontal, 1 vertical), meter flags (bit 0 show numeric value),
minimum i64, maximum i64, initial value i64, and reserved u64 zero. Minimum is
strictly less than maximum and value lies inclusively within the range.

### 11.7 STATUS

The body is exact `<8BqIIQ>` (32 bytes): inactive RGBA, active RGBA, initial
i64 value, shape (0 circle, 1 square, 2 diamond), status flags zero, and
reserved u64 zero. Zero is inactive and every nonzero value is active.

### 11.8 PLOT

The body is exact `<Qqq8BII>` (40 bytes): same-owner series ID, minimum i64,
maximum i64, line RGBA, fill RGBA, plot flags, and reserved zero. Minimum is
less than maximum. Plot flag bit 0 fills to the minimum and bit 1 draws sample
points; other bits are zero. The oldest committed timestamp maps to the left
edge and newest to the right; intermediate X positions are linear in timestamp.
A single sample is centered. Values map linearly between the declared vertical
minimum and maximum and are clipped to the object bounds.

### 11.9 WAVEFORM

The body is exact `<Qqq8BqII>` (48 bytes): same-owner series ID, minimum i64,
maximum i64, trace RGBA, zero-line RGBA, zero-line value i64, waveform flags,
and reserved zero. Minimum is less than maximum and includes the zero-line
value. Flag bit 0 draws the zero line; other bits are zero.
Timestamp and value mapping is identical to PLOT.

### 11.10 PANE

PANE is an explicit renderer-neutral description of pane chrome. It uses the
existing OBJECT identity, complete DEFINE/REPLACE, visibility, drop, quota,
transaction and revision rules. The common prefix's CELL_RECT32 is the outer
pane rectangle. `parent_object_id` must be zero. The common owner tuple is its
exact wire authority; an application identity, title or focus state grants no
additional authority.

Its body is the 40-byte `<IHHQiiIIII>` header followed immediately by
`title_bytes` bytes with no padding:

| Offset | Field | Type |
|---:|---|---|
| 0 | tag = `0x31454E50` (`PNE1`) | u32 |
| 4 | version = 1 | u16 |
| 6 | state, bit 0 = `FOCUSED`; other bits zero | u16 |
| 8 | content region ID, nonzero | u64 |
| 16 | content x, relative to the pane's outer origin | i32 |
| 20 | content y, relative to the pane's outer origin | i32 |
| 24 | content columns, positive | u32 |
| 28 | content rows, positive | u32 |
| 32 | title byte count | u32 |
| 36 | reserved = 0 | u32 |

Content bounds must be fully contained within the outer rectangle. Endpoints
use exact mathematical addition rather than wrapping or an i32 endpoint cap.
A focused pane must have its common visibility bit set. Focus is committed
descriptive state: it does not grant keyboard focus, create an input target,
or authorize a host-local focus transition. `OBJECT_SET_VALUE` does not apply
to PANE; title, content and focus changes use complete OBJECT_REPLACE.

The title is clean single-line Unicode-scalar UTF-8. C0 (`U+0000..001F`), DEL
and C1 (`U+007F..009F`), and `U+2028` and `U+2029` are forbidden. Empty text is
valid. The exact title bytes consume the existing owner aggregate UTF-8 quota;
the PANE consumes one object slot. Each complete payload and transaction must
fit their advertised limits. The title always remains semantic metadata. A
renderer may paint it in the first outer cell row, with one cell of horizontal
inset, only when content y is at least one and outer width is at least three.
Otherwise it omits the visual title. Clipping or shortening a title must never
shift or consume the declared content rectangle.

The content region must be distinct from the pane's chrome region and belong
to the same exact owner generation. It must exist before the pane is defined.
The final graph must contain both regions, and at most one PANE may bind each
content region. The content region must use an explicit physical clip. Its
all-zero clip remains the canonical fully clipped form; every nonempty clip
must fit inside the content rectangle translated through the chrome region's
logical origin and the pane's outer origin. Ordinary REGION validation also
requires the clip to fit the selected surface and that content region's own
logical rectangle. The region's logical geometry is not rewritten.

The content region must paint after the chrome region: for their shared owner,
`(content.z_order, content.region_id)` is strictly greater than
`(chrome.z_order, chrome.region_id)`. This preserves the existing region
occlusion and control hit-map authority. A region replacement, pane replacement,
or drop is validated against the transaction's final graph; a producer may
repair both sides together before committing. Hiding or dropping pane chrome
does not implicitly hide, drop, or reparent content. Producer intent changes
both explicit records atomically when their visibility should change together.

The renderer draws pane material only in outer-minus-content chrome and leaves
the content rectangle untouched. Curves, colors and materials are host choices
bounded by that geometry. PANE remains pointer-transparent under the OBJECT
rules; existing raw pointer and semantic CONTROL routing are unchanged. Controls
and other objects belong to the pane through their existing content-region
membership, without new cross-namespace parentage or glyph-derived inference.

An old client that does not recognize advertised bit 11 follows the existing
unsupported-discovery rule and retains the complete CELL fallback. A client
must not emit PANE when the terminal omits the feature. Unsupported PNE1 versions,
reserved state, malformed titles, or an invalid relationship reject the whole
transaction under Section 15; they are never silently skipped or partially
applied. CELL remains the independent complete visual fallback. A sink may
advertise PANES only when its complete compose and exact-acknowledgement path
supports the family.

### 11.11 STATUS_FIELD

STATUS_FIELD publishes one row of descriptive status as separate label and
value strings. It uses ordinary OBJECT identity, DEFINE/REPLACE, visibility,
drop, owner quota, transaction, and revision rules. The CELL_RECT32 bounds must
have exactly one row. `parent_object_id` may be zero or reference a same-owner,
same-region GROUP under the existing object graph rules; GROUP publication
still independently requires VECTOR. STATUS_FIELDS itself requires only CORE.

The body is a 32-byte `<IHHIIIIQ>` header followed immediately by the exact
label bytes and then the exact value bytes, with no padding:

| Offset | Field | Type |
|---:|---|---|
| 0 | tag = `0x31465453` (`STF1`) | u32 |
| 4 | version = 1 | u16 |
| 6 | flags, bit 0 = `EMPHASIZED`; other bits zero | u16 |
| 8 | severity | u32 |
| 12 | label columns | u32 |
| 16 | label byte count | u32 |
| 20 | value byte count | u32 |
| 24 | reserved = 0 | u64 |

Severity is `NEUTRAL=0`, `INFO=1`, `SUCCESS=2`, `WARNING=3`, or `ERROR=4`.
Other values are reserved. Severity and emphasis are guest-authored committed
metadata; the host chooses their material and colors. Neither creates an
activation, keyboard-focus transition, or host-generated status change.

The label occupies the first `label_cols` columns; the value occupies all
remaining columns in the declared bounds. `0 <= label_cols <= bounds.cols`.
A nonempty label requires positive label columns, and a nonempty value requires
at least one value column. An empty label may reserve positive label columns.
Both strings may be empty. The host clips or shortens each string within its
own assigned slot and keeps both slot origins and the outer geometry fixed.
It must not transfer unused label columns to the value, enlarge a row, wrap,
or infer slot boundaries from text content. Partial graphemes must not be
painted across slot boundaries.

Both strings are independently valid single-line Unicode-scalar UTF-8. C0
(`U+0000..001F`), DEL and C1 (`U+007F..009F`), and `U+2028` and `U+2029` are
forbidden. A byte split within a UTF-8 scalar is invalid even if concatenating
the strings would produce valid text. The sum of exact label and value byte
counts consumes owner aggregate UTF-8 quota, including hidden objects. Each
field consumes one object slot. Empty strings consume zero text bytes. Complete
payloads and transactions must fit the advertised limits.

STATUS_FIELD is pointer-transparent like other OBJECTs. It has no semantic
input event and grants no input authority; revision-bound raw POINTER routing
continues under existing rules. `OBJECT_SET_VALUE` does not apply. Label,
value, split, severity, and emphasis changes use complete OBJECT_REPLACE, which
preserves the committed object's identity and fixed guest-authored geometry
unless the producer explicitly supplies new bounds.

A client must retain complete CELL fallback and must not publish STATUS_FIELD
when bit 12 is absent. Old clients that reject the new discovery bit retain
CELL under the existing unsupported-discovery rule. Unsupported STF1 versions,
reserved flags or severity, malformed text, and invalid slot geometry reject
the whole transaction under Section 15. A renderer must not silently omit an
advertised status field or infer status fields from ordinary CELL glyphs.

### 11.12 SCROLLBAR

SCROLLBAR publishes one read-only proportional scrollbar track and thumb over a
bounded content extent. It uses ordinary OBJECT identity, DEFINE/REPLACE,
visibility, drop, owner quota, transaction, and revision rules, carries zero
UTF-8 text, and requires `RET_CHROME` (bit 18) plus positive `max_objects`.
Its minimum inbound payload is 88 bytes (64-byte OBJECT prefix + 24-byte body)
and its complete transaction floor is 288 bytes.

The body is a 24-byte `<IHHIIII>` structure:

| Offset | Field | Type |
|---:|---|---|
| 0 | tag = `0x31524253` (`SBR1`) | u32 |
| 4 | version = 1 | u16 |
| 6 | flags: bit 0 = `HORIZONTAL` (0 vertical, 1 horizontal), bit 1 = `FOCUSED`; bits 2..15 zero | u16 |
| 8 | `total` content extent | u32 |
| 12 | `offset` scroll position | u32 |
| 16 | `visible` viewport extent | u32 |
| 20 | reserved = 0 | u32 |

When `total > 0`, `visible` must be positive. When `total <= visible`, `offset`
must be zero (the content fits without scrolling). When `total > visible`,
`offset <= total - visible`. SCROLLBAR is pointer-transparent like other
OBJECTs; updates use complete OBJECT_REPLACE.

### 11.13 DIVIDER

DIVIDER publishes one read-only vertical or horizontal layout hairline. It uses
ordinary OBJECT identity, DEFINE/REPLACE, visibility, drop, owner quota,
transaction, and revision rules, carries zero UTF-8 text, and requires
`RET_CHROME` (bit 18) plus positive `max_objects`. Its payload is 80 bytes
(64-byte OBJECT prefix + 16-byte body).

The body is a 16-byte `<IHHQ>` structure:

| Offset | Field | Type |
|---:|---|---|
| 0 | tag = `0x31564944` (`DIV1`) | u32 |
| 4 | version = 1 | u16 |
| 6 | flags: bit 0 = `HORIZONTAL` (0 vertical, 1 horizontal), bit 1 = `EMPHASIZED`; bits 2..15 zero | u16 |
| 8 | reserved = 0 | u64 |

DIVIDER is pointer-transparent like other OBJECTs; updates use complete
OBJECT_REPLACE.

## 12. Bounded i64 series

Series IDs are nonzero and strictly increasing within an owner generation.
Series history capacity consumes the transaction target's sample-slot usage at
DEFINE time. Active and hidden series usage are checked independently against
the same owner sample-slot reservation under Section 5. Committed history is a
bounded ordered ring; it is retained terminal state, not an unbounded telemetry
archive.

`SERIES_DEFINE <QQQIIQ>` (40 bytes) carries owner ID, generation, series ID,
history capacity, timestamp mode, and uniform interval microseconds. Capacity
is positive and no greater than `max_history_per_series`. Mode 0 is EXPLICIT
and requires interval zero. Mode 1 is UNIFORM and requires a positive interval.

SERIES_APPEND and SERIES_REPLACE share a 40-byte prefix `<QQQIIQ>`:

```text
u64 owner_id
u64 owner_generation
u64 series_id
u32 sample_count
u32 timestamp_mode
u64 first_timestamp_us
```

The mode must equal the series definition. Count is positive, no greater than
`max_samples_per_append`, and no greater than the series capacity. UNIFORM then
carries exactly `sample_count` signed i64 values; timestamp `i` is checked
`first_timestamp_us + i * uniform_interval_us`. EXPLICIT requires
`first_timestamp_us` zero and then carries exactly `sample_count` pairs
`<Qq>`: timestamp microseconds and signed i64 value.

Timestamps within a payload are strictly increasing. APPEND's first timestamp
must be greater than the currently newest timestamp. If committed existing
count plus append count exceeds capacity, exactly the oldest excess samples are
evicted atomically. REPLACE discards the prior history and installs only its
payload; it is used for replay and resynchronization. `SERIES_DROP <QQQ>` drops
an unreferenced series in the transaction's final graph and releases its
target-local sample-slot usage.

Timestamps use an owner-defined monotonic microsecond origin. The terminal
compares and maps values only within one series; it neither compares origins
across owners/series nor interprets them as wall time. A history longer than one
append maximum is replayed by DEFINE, a bounded initial REPLACE or APPEND, then
ordered APPEND chunks across hidden transactions. REPLACE is not an implicit
unbounded replay message.

The terminal draws committed samples only. It must not extrapolate from its
local clock, repeat the last sample as a new sample, interpolate a new stored
sample, or fabricate timestamps. Rendering may connect committed points
visually.

## 13. Display cadence

Logical commit and physical display are separate. Every successful commit
updates the retained model and global revision immediately. When CADENCE is
advertised, the terminal may delay or coalesce physical display so the
interval between retained display refreshes is at least
`minimum_presentation_interval_us`.

The acknowledgement which advances displayed revision and input eligibility is
local to the selected view sink; it is not another APT message. The sink must
consume every nonempty plane and cross its documented completion boundary for
the exact immutable offer. A software reference sink may define that boundary
at successful host display-API submission, but such evidence does not establish
hardware scanout or panel completion. A physical e-paper sink acknowledges only
after its controller reports completion for the exact refresh and any required
settling interval has elapsed. It must not acknowledge merely because
composition, buffer transfer, or refresh-command submission finished.

The exact offered view, referenced backing, scope, and renderer hit map remain
pinned until acknowledgement or revocation. A touch arriving while the panel
is busy may be retained only as bounded raw intent; it cannot become normalized
semantic input for an unacknowledged revision.

Coalescing may omit superseded intermediate property images on screen. It may
not omit ordered transactions, TX_RESULT, model revisions, owner/resource
lifecycle, series samples, or bounded-history eviction. A COMMIT_AND_REVEAL is
one atomic physical boundary with any mixed CELL replacement. Close and reset
may discard an unpresented model only under their explicit lifecycle rules.

Cadence is not permission for indefinite starvation. While renderer/service
polling continues, the terminal must display the newest pending committed view
at the first eligible display opportunity after the advertised minimum
interval. An intermediate physical view superseded before that opportunity may
be skipped. Protocol parsing, logical commits, result delivery, credit, reset,
and close continue independently of renderer eligibility.

Normalized interactive input may be published only against a physically
presented view carrying the event's current global revision. If cadence has a
newer logical view pending, the terminal presents that view at the next eligible
opportunity before releasing input, retaining/backpressuring bounded raw intent
in the meantime. It never labels input for a revision the user could not yet
have observed.

CADENCE defines no local-clock sample generation and provides no real-time
delivery guarantee. The UIDL retained backend chooses publication cadence
against the advertised minimum, while semantic series retain authoritative
sample timing in SERIES payloads.

## 14. Reset, resize, snapshot, and replay

### 14.1 Soft reset

The base soft-reset handshake is unchanged. On successful ACK, the terminal
increments `presentation_epoch`, drops all owners/resources/regions/objects/
series/controls/hidden targets, and resets the global revision and
transaction-ID scope to zero. Directional sequences and cumulative credit do
not restart; they continue monotonically across soft reset exactly as required
by APT-1 CELL-1. Discovery must run again in the new epoch.

The base accepted/crossed-COMMIT settlement applies unchanged to
PRESENT_COMMIT. An accepted PRESENT commit and its TX_RESULT precede
construction of SOFT_RESET_REQUEST; a PRESENT_COMMIT crossed by an already
emitted request is discarded and settled by status 1 with unchanged revision
before ACK. This reset-only status is recoverable even for a mixed/CELL-including
PRESENT because the mandatory new-epoch CELL snapshot invalidates and rebuilds
the optimistic front.

The terminal must defer a locally planned SOFT_RESET_REQUEST while an accepted
OWNER_OPEN, OWNER_RESIZE, or RESOURCE lifecycle request still owes RET_RESULT, or while an
accepted OWNER_DROP still owes TX_RESULT. It first emits the exact old-epoch
result, clears that bounded lifecycle/result slot, and only then constructs the
reset request. A successfully accepted OWNER_DROP therefore advances revision
and emits status 0 before `last_revision` is read. Terminal-to-client sequence
order makes every such result arrive before the request.

A reset request may nevertheless cross a lifecycle request already emitted by
the client but not yet accepted by the terminal. If the client receives
SOFT_RESET_REQUEST while awaiting RET_RESULT or OWNER_DROP TX_RESULT, it holds
the reset pending and does not advance epoch or send ACK. The terminal consumes
that one already-issued old-epoch request, emits its ordered old-epoch result,
and accepts no new lifecycle request except the matching RESOURCE_ABORT required
below. The client consumes the result, performs any resulting resource-upload
abort, and only then sends the new-epoch ACK. No RET_RESULT or TX_RESULT may
remain outstanding or cross that ACK.

A crossed OWNER_DROP is settled by the reset-only status 1 rule in Section 6,
never status 0: applying it would advance revision beyond the already-emitted
request's `last_revision`. The exact binding/model/reservation remains unchanged
until ACK retires the old epoch. The broker consumes status 1 and proceeds to
ACK without retrying that drop in the old epoch.

The same hold applies when an emitted RESOURCE_CHUNK has no definitive outcome
yet; no transaction can then be open, because none begins while a chunk awaits
its covering CREDIT. The terminal consumes that complete old-epoch chunk and resolves it in
exactly one of two ways before reset may advance: an accepted chunk is followed
by a CREDIT whose cumulative watermark covers all client ordinary bytes through
that complete chunk, while a rejected chunk is followed by its RESOURCE_CHUNK
RET_RESULT. For a rejected chunk, that RET_RESULT must precede any CREDIT
watermark that covers the rejected frame, so the client cannot mistake reclaimed
byte credit for acceptance. The client compares the echoed result tuple with its
stored exact upload tuple.

After covering CREDIT for an accepted exact chunk, the client sends
RESOURCE_ABORT for the actual upload in the old epoch and waits for its
RET_RESULT. After an exact-tuple RESOURCE_CHUNK RET_INVALID, Section 8 has
already destroyed that upload, so the client sends no abort. A wrong-owner/
generation RET_STALE_OWNER or same-owner wrong-resource RET_INVALID preserves
the unrelated actual upload; the client therefore sends RESOURCE_ABORT naming
that stored exact tuple and waits for its RET_RESULT before ACK. If no actual
upload was open, there is nothing to abort. The client sends SOFT_RESET_ACK only
after the applicable path completes; no chunk outcome, required abort, or
RET_RESULT may cross the ACK.

Apart from the pending-chunk case above, if a resource upload is open when
SOFT_RESET_REQUEST arrives, the client first settles any transaction under the
base rule: it sends TX_ABORT for one genuinely open, or waits for the
outstanding TX_RESULT of one whose COMMIT it already emitted. Resource frames
never go inside a transaction or past an outstanding TX_RESULT, so only then
does the client send RESOURCE_ABORT in the old epoch and wait for its old-epoch
RET_RESULT. It then sends SOFT_RESET_ACK in the new epoch. No upload byte or
result crosses the ACK.

The first client data message after reset remains the mandatory CELL-1
`SNAPSHOT_BEGIN`; its successful commit establishes revision one. Only after
that TX_RESULT does the client send RET_QUERY. If RETAINED-1 is rediscovered,
the broker then reopens owners, reuploads needed resources, and builds a hidden
retained replacement using RET_REPLACE_START/CONTINUE. Only a validating
COMMIT_AND_REVEAL makes retained content visible. Until reveal, the committed
CELL snapshot is the complete visible terminal output. The exact order is CELL
snapshot/result, discovery, owner open, resource replay, retained hidden
replace, reveal.

### 14.2 Resize

An accepted RESIZE selects new geometry and generation under the base host-port
contract. The client first commits an exact CELL replacement at that geometry
using PRESENT_BEGIN CELL_REPLACE; legacy SNAPSHOT_BEGIN is invalid because the
global revision is nonzero. The successful PRESENT_COMMIT increments that
revision rather than assigning one. This transaction may also use
RET_LAYOUT_START, but it must commit without reveal so the CELL replacement is
the complete visible fallback. Later RET_LAYOUT_CONTINUE transactions replace
every surviving region for the accepted geometry generation.
COMMIT_AND_REVEAL atomically exposes the relaid-out retained plane, optionally
mixed with a final CELL delta.

The terminal must never scale stale cell-anchored regions as an implicit resize
policy. A second resize before reveal discards the hidden layout target and
requires the sequence above for the newest generation. Latest-wins host intent
does not authorize half admission of wire RESIZE and geometry.

### 14.3 Drop and replay

Owner drop is exact-generation, idempotent, revisioned, and terminal-acknowledged
as specified in Section 6. A broker restart, soft reset, hard reset, or detach
does not infer that prior wire authority is reusable. Replay allocates bindings
for the current session/epoch and uses generations newer than any same-epoch
tombstone.

Hard reset or detach destroys the whole retained plane. Structural session loss
instead freezes the authoritative protocol model and makes it unusable for any
further wire mutation; all authority and allocations remain quarantined. The
host retains the last published immutable CELL/retained view and its referenced
backing for display/diagnosis until coordinated hard reset, detach, or a valid
close boundary retires it. As in CELL-1, structural loss does not authorize
binary-to-ANSI fallback and does not release quarantined quota for reuse.

## 15. Validation and failure classes

Header, length, CRC, sequence, session, epoch, credit, and frame-boundary faults
remain fatal under APT-1. A retained sender must not use ERROR effects to
downgrade them.

A well-framed lifecycle request is completed by RET_RESULT. A well-framed
transaction semantic error is completed by nonzero TX_RESULT and leaves active
state unchanged. This includes stale revision/geometry, bad exact counts or
declared bytes, quota overflow, unsupported object or control family, invalid
final graph, wrong authority, and hidden-mode misuse.

Outside the base reset-settlement exception, RETAINED-1 defines exactly two
recoverable nonzero-result cases. First, a retained-only PRESENT transaction
(`cell_mode = CELL_NONE`) is recoverable when its broker retained the complete
authoritative desired request: it may
reconcile or retry from the unchanged revision and committed hidden/active
model. Second, OWNER_DROP status 2 or 3 is recoverable under Section 6 because
the broker retains the exact authoritative binding and never optimistically
removes the owner model or reservation. Only OWNER_DROP status 0 tombstones and
releases that authority. A mixed or CELL-including PRESENT rejection has the
base optimistic-front-buffer failure semantics and makes the session unusable
for deltas; it requires synchronized close or coordinated hard reset. Legacy
CELL/SNAPSHOT rejection and every other nonzero TX_RESULT are governed by the
base failure rule. The only OWNER_DROP status 1 exception is Section 14.1's
crossed-reset settlement, which proceeds directly to ACK rather than resuming
old-epoch work. No client may assume a partially accepted delta.

Receiving a retained family before successful discovery, a lifecycle frame
while another lifecycle result is outstanding, or a nontransaction mutation
frame is a state error. Unknown reserved opcodes with bit 15 clear are mandatory
and must not be skipped as future behavior. The full `8000..ffff` range has the
base optional-skip semantics.

## 16. Minimum Akashic UIDL conformance journey

### 16.1 Desk, Pad, and Daybook implementation checkpoint

The blocking vertical uses the real Desk composition with the canonical Pad
text editor and Daybook calendar both launched and live. It must use their
unchanged ordinary descriptors, UCTX/UIDL documents, mounted widgets, state,
Desk tiling/focus/input loop, and normal TUI draw lifecycle. No source-special
fixture, special Sound Lab path, applet scene API, terminal-mode branch, or
renderer reservation in UIDL may substitute for that composition.

This profile defines the required first in-place semantic-control contract in
Section 9.1. The selected Desktop implementation now carries ordinary menu
controls from the real composition across the generic UIDL projection with
semantic kind, CONTROL identity, state, hierarchy/order, optional bounds,
selection/open state, label/shortcut, and activation binding intact. The
terminal selects their visual representation; neither the applet nor UIDL may
carry a protocol control ID, terminal buffer reservation, or renderer-specific
scene description.

The generic rich path must carry the substantive Desk chrome, Pad editor, and
Daybook calendar/agenda state through aggregate screen-owner admission,
bounded publication, immutable composite selection, and the physical view
sink. It must show at least one real Pad edit and one real Daybook navigation or
selection, then preserve the ordinary Daybook-to-Pad shared-resource route. The
required semantic control must be visibly rendered from that projection and
activated by normalized input bound to the exact selected revision. The sink
makes that revision input-eligible only after every nonempty selected plane has
been completely composed and the exact offer has crossed that sink's documented
acknowledgement boundary; acceptance also observes the resulting ordinary
application-state change. A software reference boundary at display-API
submission does not qualify a hardware-panel claim.

The selected full-vertical extension then launches Sound Lab through Desk's
ordinary catalog and launcher, after the Pad/Daybook checkpoint above remains
live. The launcher is normal foreground TUI paint: its intersected UIDL
documents contribute no semantic slice for that draw, so residual projection
owns both their visible pixels and hit area atomically. Once dismissed, normal
document semantics return from the next completed draw. Sound Lab contributes
one mounted generic `DATA_GRAPHICS` snapshot containing the complete
`READOUT`/`METER`/`STATUS` instrument family. Neither the overlay nor Sound Lab
may name a terminal, protocol object, renderer, retained reservation, or
application-specific scene. Acceptance must preserve the exercised Pad tab and
editor state and Daybook navigation state while the normally launched
instrument graph crosses the same immutable-composite acknowledgement boundary.

CELL remains mandatory complete fallback. Retaining a scene diagnostically,
promoting a composite, exposing only CELL pixels, projecting the whole screen
only as GLYPH_RUN output, or overlaying one retained glyph run on a
CELL-rendered Desk/editor/calendar does not complete this checkpoint.
Local attachment/capture refusal, or aggregate projection refusal before
OWNER_OPEN, must leave CELL usable, but refused CELL pixels are not
rich-rendering acceptance evidence.

The checkpoint did not authorize partial capability advertisement. At the
checkpoint the checked-in `desktop-apt1` reference profile advertised exactly
`RET_CORE`, `RET_INSTRUMENT`, `RET_CONTROLS`, and `RET_CONTROL_COLLECTIONS`:
residual glyph runs, the complete readout/meter/status instrument family, menu
and collection control storage/model/rendering, acknowledgement-bound
menu/tab activation, and generic UIDL/widget projection were implemented as
one slice. The profile has since added each further family only once that
family was complete end to end, and Akashic's engine documentation records
its current selection. A family the profile does not advertise is not an
acceptance prerequisite for this vertical.

### 16.2 Production qualification

A production RETAINED-1 qualification must use the real CELL-1 implementation,
real retained model, caller-provided capacities, and actual UIDL/UCTX lifecycle.
The minimum Akashic journey is:

1. negotiate APT-1 CELL-1 and reach ACTIVE;
2. commit the initial CELL snapshot and receive its successful TX_RESULT;
3. discover RETAINED-1 and validate both fixed replies before covering CREDIT;
4. attach the live UCTXs through private local backend records, freeze one
   renderer-neutral aggregate screen candidate, and open its bounded aggregate
   projection owner without exposing wire authority to application code;
5. build the initial hidden replacement with RET_REPLACE_START followed by at
   least one separate RET_REPLACE_CONTINUE transaction, then reveal regions plus
   at least one polyline, glyph run, readout, meter, status, bounded series, plot,
   waveform, and canonical menu-bar/menu/menu-item tree;
6. after RETAINED-1 is enabled, commit a real legacy TX_BEGIN/CELL_SPAN/CURSOR/
   TX_COMMIT delta and prove it shares the global transaction-ID and revision
   domain with the surrounding PRESENT commits;
7. append explicit and uniform i64 samples without local-clock extrapolation;
8. deliver one `CONTROL_EVENT ACTIVATE` for an exact visible/enabled menu item
   tied to the exact selected-sink-acknowledged current global revision;
9. accept a resize and transmit a real PRESENT CELL_REPLACE using exactly the
   canonical full-width row spans; then use RET_LAYOUT_START followed by at
   least one separate RET_LAYOUT_CONTINUE transaction before reveal at the new
   geometry generation;
10. perform a soft reset, CELL snapshot, discovery/owner replay, and a hidden
    RET_REPLACE_START plus RET_REPLACE_CONTINUE replay before reveal;
11. drop the aggregate owner and complete synchronized close to unchanged ANSI.

The global live-owner reservation-sum rule is separately qualified by a
low-level RETAINED-1 protocol conformance profile that advertises at least two
owner records and two live owners. That profile submits two individually valid
OWNER_OPEN quota requests whose aggregate exceeds one advertised global total
and observes RET_NO_CAPACITY with the prior ledger unchanged. It does not add a
second wire owner to the selected one-owner Desktop composition.

The journey must exercise ordinary-credit backpressure, the 4096-byte control
reserve, a rejected over-quota lifecycle request, transaction bytes retained
through commit/abort processing plus the separate post-COMMIT TX_RESULT gate,
and one hidden multi-transaction rebuild.
Image upload in each advertised format, PIXELS answers, BACKDROP painting, and giving
resource space back with OWNER_RESIZE must be qualified before advertising
RGBA_IMAGE; none is a prerequisite when that optional bit is clear.

## 17. Control reserve lifecycle

The base 4096-byte control reserve is shared, not multiplied by this profile.
When RETAINED-1 is enabled, the fixed frames `RET_RESULT`, `OWNER_DROP`, and
`RESOURCE_ABORT` join the base allowlist. They may use reserve only for their
exact fixed payloads above and only to terminate or advance the matching
bounded lifecycle. RESOURCE_BEGIN/CHUNK/COMMIT/DROP, discovery replies,
PRESENT transactions, object/region/series/control operations, `CONTROL_EVENT`,
and arbitrary ERROR detail remain ordinary-credit traffic.

Control-reserve occupancy is reclaimed when the corresponding complete frame is
consumed in order under its bounded lifecycle. Those bytes are never ordinary
`released_bytes`, never increase a CREDIT watermark, and never consume ordinary
credit in the first place. A transaction's ordinary bytes remain charged until
commit or abort releases staging; after COMMIT, the separate TX_RESULT gate
still blocks another BEGIN. An upload chunk remains ordinary charged data until
covering CREDIT. Reserve cannot be borrowed to continue bulk upload, retained
replay, or ordinary mutation. Close/reset/error traffic keeps priority over
retained lifecycle traffic where the finite reserve cannot hold every candidate
simultaneously.

## 18. Conformance artifacts

Implementations must share byte-exact vectors for:

- positive and negative discovery, including reply-before-covering-CREDIT;
- every fixed payload and every variable body family;
- a legacy TX_BEGIN/TX_COMMIT after retained enablement, proving global
  transaction-ID and revision interleaving between CELL and PRESENT;
- mixed CELL/retained commit and byte/count preflight;
- a real resize PRESENT CELL_REPLACE with exactly `rows` canonical full-width
  spans, rather than a preconditioned state or legacy SNAPSHOT;
- multi-transaction RET_REPLACE_START/RET_REPLACE_CONTINUE and
  RET_LAYOUT_START/RET_LAYOUT_CONTINUE journeys using numeric modes 2/3 and 4/5;
- owner quota reservation, an aggregate RET_NO_CAPACITY from individually valid
  requests, tombstone, stale generation, and idempotent drop;
- an upload in each advertised format, a file that does not decode and one
  that decodes to another size, the decoded-size charge, ordered chunks,
  exact-upload abort/destruction, wrong-tuple CHUNK/COMMIT preservation, and
  in-use drop;
- CELL and PRESENT transactions between an upload's chunks, a chunk refused
  inside a transaction, and a soft reset that settles an open transaction
  before aborting the open upload;
- object graph/reference validation and exact typed-body lengths;
- byte-exact CONTROL DEFINE/REPLACE/DROP and EVENT payloads, canonical menu
  hierarchy/kind/state/bounds/string rejection, independent CONTROL high-water,
  shared object/UTF-8 quota exhaustion, and refusal to emit activation before
  the exact visible/enabled view revision is selected-sink acknowledged;
- TEXT field edit records, placeholders, and MASKED values with their
  range and canonical-field refusals, and `PLACE` and `EXTEND` positions in
  LTR, RTL, scrolled, and empty values;
- DLG1 and BTN1 bodies with their geometry, line, and flag refusals; a modal
  region whose controls stay active while every control beneath it emits
  nothing; and a button inside a dialog taking the points it covers;
- explicit/uniform series append, ring eviction, replace, and timestamp errors;
- resize layout hiding/reveal and reset CELL-first replay, including a valid
  crossed CELL/PRESENT COMMIT and crossed OWNER_DROP each settled by old-epoch
  TX_RESULT status 1 with unchanged revision before the new-epoch ACK; and
- reserve exhaustion proving bulk retained frames cannot consume control bytes.

Vectors must include complete 40-byte headers, CRC-32C, directional sequence,
session, epoch, expected credit watermark, expected global revision, visible
CELL state, active/hidden retained state, quota ledger, and result status. The
quota state must distinguish owner reservation, active scene usage,
hidden scene usage, and owner-wide resource count/byte usage; a single combined
`used` total is nonconforming. A parser-only success is not a conformance
success.

Every transcript has a machine-readable expected-state sidecar containing an
ordered state record after each consumed frame. The manifest names both files.
At minimum each record carries directional sequences and ordinary sent/released/
grant counters, separate per-direction control-reserve occupancy,
`presentation_epoch`, model revision, and transaction-ID high-water,
open/result/upload lifecycle,
selected geometry/generation, visible CELL digest,
active and hidden retained digests/mode, owner reservations, separate
active and hidden scene usage, owner-wide resource usage, live/tombstone ledger,
and the emitted result/status. An independently implemented deterministic state
reducer consumes the decoded transcript plus declared initial state and derives
those records for comparison. The transcript encoder/generator must not also be
the source of expected reducer state, and hand-authored terminal-only end-state
assertions do not satisfy this requirement.
