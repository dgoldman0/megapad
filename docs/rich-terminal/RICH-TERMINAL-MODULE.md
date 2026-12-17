<!-- SPDX-FileCopyrightText: 2025-2026 Daniel Goldman -->
<!-- SPDX-License-Identifier: CC-BY-4.0 -->
# `rich-terminal.f` module boundary

Status: normative for the optional APT-1 guest implementation.

## 1. Placement

`rich-terminal.f` is a source-loadable MegaPad userland module. Its
role matches `networking.f`: KDOS supplies bounded hardware primitives and the
module supplies the higher-level protocol only when a caller loads it.

The provider identifier is `rich-terminal.f` (15 bytes). A normal
boot, ANSI application, or Akashic session does not require or automatically
load it. Autoexec policy is outside the module and must remain opt-in for the
first milestone.

No APT parser, cell transaction model, negotiation state, retained discovery
state, or enhanced input decoder is compiled into KDOS. The module requires no
new BIOS or MMIO mapping; it uses the existing UART and terminal-geometry
primitives. If future physical flow control requires hardware support, BIOS
exposes only that bounded primitive and the protocol policy remains here.

## 2. Supported absence

The following are ordinary supported configurations:

* the module is not present on disk;
* the module is present but not loaded;
* it is loaded but no caller requests an enhanced session;
* a caller requests a session and the terminal ignores or refuses APT-1; and
* an active session is synchronously closed, or an externally reset and
  drained lost attachment is replaced, and operation continues through ANSI.

None may prevent KDOS, the ANSI terminal, or Akashic's cell UI from working.

## 3. Ownership

Before negotiation, UART input belongs to the existing ANSI/key path. A caller
explicitly acquires a rich-terminal session and supplies bounded storage and
timeouts. The module interposes on raw terminal input from `PT-START` until a
proven ANSI-safe close/reset boundary, including while resynchronizing,
closing, or quarantined in `LOST`.

From successful `PT-START` through `OPEN`, `ACTIVE`, resynchronization, close,
or loss, the module exclusively owns framed rich-terminal bytes and returns
normalized input events through its API. It releases ownership on a
pre-`OPEN` refusal/timeout, a valid `CLOSE_ACK`, or an external attachment
reset that advances the link epoch and drains both directions. A post-`OPEN`
structural failure enters `PT-ST-LOST` and retains ownership; it is not an
ANSI fallback boundary. Buffered enhanced bytes are never passed into the
ANSI key decoder.

Probe failure restores the prior ANSI owner and forces a cell redraw if any
probe bytes could have affected physical display output. Ordinary key bytes
received before the enhanced switch boundary retain their original order.

## 4. Public responsibility

The module owns:

* the APT-1 ANSI-safe negotiation state machine;
* framed encoding and incremental decoding;
* session ID, sequence, wire `presentation_epoch`, and credit accounting;
* one non-nested outgoing transaction;
* replace-all snapshot transmission;
* normalized key, text, pointer, focus, resize, and semantic-control event
  decoding;
* explicitly requested RETAINED-1 discovery, exact CAPS/FORMATS validation,
  and lifecycle-bounded access to the accepted records;
* the shared CELL/PRESENT transaction-ID, revision, sequence, byte, credit, and
  completion gate;
* core OWNER_OPEN/OWNER_RESIZE/OWNER_DROP and immutable picture resource lifecycle
  publication, exact RET_RESULT reconciliation, and covering-CREDIT chunk
  settlement;
* PRESENT construction for CELL_NONE/DELTA/REPLACE, fixed retained region
  DEFINE/REPLACE/DROP operations, typed retained-object
  DEFINE/REPLACE/mutation/DROP operations, typed bounded-series
  DEFINE/APPEND/REPLACE/DROP operations, and typed semantic-control
  DEFINE/REPLACE/DROP operations; and
* close, hard failure, soft cache reset, and fallback.

It does not own consumer focus, host regions, widgets, retained semantic
objects, owner/item allocation policy, quota derivation, replay planning, or
the Akashic front/back cell buffers. The core retained writers accept bounded
wire-neutral intent from a single internal rich-terminal engine; they are not
an independently discoverable scene or mutation API.

The module admits in-place RETAINED-1 feature bit 8 `RET_CONTROLS`, supplies
typed MENU_BAR/MENU/MENU_ITEM/MENU_SEPARATOR writers, and decodes
revision-bound `CONTROL_EVENT ACTIVATE`. With bit 9 `RET_CONTROL_COLLECTIONS`
it also decodes the positioned `PLACE`, `EXTEND`, and `FOLLOW` kinds and
`SCROLL`, and with bit 10 `RET_CONTROL_ITEMS` the item kinds `SELECT`,
`OPEN`, `EXPAND`, `COLLAPSE`, and `CHECK`, whose tail has the position
tail's shape with a zero offset, each at its one exact length. `SCROLL` and
`FOLLOW` on a bit-16 `DOCUMENT` decode as on a text area. Their tails stay in the session event buffer, like
TEXT data, until the next `PT-SERVICE`; the typed readers above return zero on
an event without that tail. This completes only the MegaPad guest
transport boundary. Independent CONTROL high-water validation, shared
object/UTF-8 quota accounting, semantic routing, and the physical-display
acknowledgement gate remain above or across that boundary. A terminal may offer
the feature only when those authorities are present. The module exposes no raw
`4000`-family frame escape hatch.

## 5. Caller-owned capacity

Initialization receives caller-owned frame scratch storage, incoming parser
storage, transaction limits, and event storage. The module validates these
against the terminal's negotiated limits before opening. It does not silently
substitute a smaller fixed screen, truncate transactions, or allocate an
unbounded transcript.

The module defines these status values, shared with the Akashic adapter:

| Value | Name | Meaning |
| ---: | --- | --- |
| 0 | `PT-S-OK` | Operation accepted. |
| 1 | `PT-S-WOULD-BLOCK` | Capacity/credit unavailable; no progress. |
| 2 | `PT-S-SESSION-LOST` | The enhanced session is no longer usable. |
| 3 | `PT-S-INVALID` | Invalid caller arguments or call order. |
| 4 | `PT-S-UNSUPPORTED` | Negotiation was refused, ignored, or timed out. |
| 5 | `PT-S-TOO-LARGE` | The request fits the negotiated limits only without its cluster tails. |

The first implementation preserves these public stack contracts:

```forth
PT-SESSION-SIZE     ( -- bytes )
PT-EVENT-SIZE       ( -- bytes )
PT-COMPLETION-SIZE  ( -- bytes )
PT-INIT             ( rx-a rx-u tx-a tx-u event-a event-u session -- status )
PT-STORAGE-DISJOINT? ( a u session -- flag )
PT-LAYOUT-SERIAL@   ( session -- serial )
PT-START            ( session -- status )
PT-SERVICE          ( session -- status )
PT-SERVICE-PENDING? ( session -- flag )
PT-STATE@           ( session -- state )
PT-ACTIVE?          ( session -- flag )
PT-SNAPSHOT-NEEDED? ( session -- flag )
PT-RESULT-BUSY?     ( session -- flag )
PT-STREAM-OWNED?    ( -- flag )
PT-OWNS?            ( session -- flag )
PT-LEGACY-PENDING?  ( session -- flag )

PT-RETAINED-DISCOVER   ( session -- status )
PT-RETAINED-STATE@     ( session -- state )
PT-RET-GRID-CELLS?     ( session -- flag )
PT-RET-CHROME?         ( session -- flag )
PT-RET-LAYOUT-METRICS? ( session -- flag )
PT-RETAINED-AVAILABLE? ( session -- flag )
PT-RETAINED-CAPS@      ( session -- a u )
PT-RETAINED-FORMATS@   ( session -- a u )
PT-OUTBOUND-MAX-PAYLOAD@ ( session -- bytes )
PT-PIXELS-QUERY        ( query-id x y cols rows session -- status )
PT-PIXELS-STATE@       ( session -- state )
PT-PIXELS-ANSWER@      ( session -- a u )
PT-LAYOUT-QUERY        ( query-id session -- status )
PT-LAYOUT-STATE@       ( session -- state )
PT-LAYOUT-ANSWER@      ( session -- a u )

PT-COMPLETION-POLL  ( completion session -- status has-completion )

PT-OWNER-OPEN       ( owner generation region-q resource-q object-q series-q
                      resource-byte-q utf8-byte-q sample-slot-q path-point-q
                      session -- status )
PT-OWNER-RESIZE     ( owner generation region-q resource-q object-q series-q
                      resource-byte-q utf8-byte-q sample-slot-q path-point-q
                      session -- status )
PT-OWNER-DROP       ( owner generation session -- status )
PT-RESOURCE-FORMAT? ( format session -- flag )
PT-RESOURCE-BEGIN   ( owner generation resource format width height flags
                      byte-length session -- status )
PT-RESOURCE-CHUNK   ( owner generation resource offset data-a data-u session
                      -- status )
PT-RESOURCE-COMMIT  ( owner generation resource session -- status )
PT-RESOURCE-DROP    ( owner generation resource session -- status )
PT-RESOURCE-ABORT   ( owner generation resource reason session -- status )

PT-PRESENT-BEGIN    ( cols rows cell-spans cells cluster-words retained-ops
                      retained-frame-bytes cell-mode retained-mode session
                      -- status )
PT-REGION-DEFINE    ( owner generation region logical-x logical-y
                      logical-cols logical-rows clip-x clip-y clip-cols
                      clip-rows z flags session -- status )
PT-REGION-REPLACE   ( owner generation region logical-x logical-y
                      logical-cols logical-rows clip-x clip-y clip-cols
                      clip-rows z flags session -- status )
PT-REGION-DROP      ( owner generation region session -- status )
PT-SERIES-DEFINE    ( owner generation series capacity timestamp-mode
                      interval-us session -- status )
PT-SERIES-APPEND    ( owner generation series timestamp-mode
                      first-timestamp-us samples-a samples-u session
                      -- status )
PT-SERIES-REPLACE   ( owner generation series timestamp-mode
                      first-timestamp-us samples-a samples-u session
                      -- status )
PT-SERIES-DROP      ( owner generation series session -- status )
PT-GROUP-DEFINE     ( owner generation object region parent
                      x y cols rows z visible session -- status )
PT-GROUP-REPLACE    ( owner generation object region parent
                      x y cols rows z visible session -- status )
PT-POLYLINE-DEFINE  ( owner generation object region parent
                      x y cols rows z visible stroke-width
                      red green blue alpha path-flags points-a points-u
                      session -- status )
PT-POLYLINE-REPLACE ( owner generation object region parent
                      x y cols rows z visible stroke-width
                      red green blue alpha path-flags points-a points-u
                      session -- status )
PT-IMAGE-DEFINE     ( owner generation object region parent
                      x y cols rows z visible resource fit opacity
                      flags clip-x clip-y clip-cols clip-rows
                      session -- status )
PT-IMAGE-REPLACE    ( owner generation object region parent
                      x y cols rows z visible resource fit opacity
                      flags clip-x clip-y clip-cols clip-rows
                      session -- status )
PT-GLYPH-RUN-DEFINE ( owner generation object region parent
                      x y cols rows z visible
                      fg-red fg-green fg-blue fg-alpha
                      bg-red bg-green bg-blue bg-alpha attrs
                      text-a text-u session -- status )
PT-GLYPH-RUN-REPLACE ( owner generation object region parent
                       x y cols rows z visible
                       fg-red fg-green fg-blue fg-alpha
                       bg-red bg-green bg-blue bg-alpha attrs
                       text-a text-u session -- status )
PT-READOUT-DEFINE   ( owner generation object region parent
                      x y cols rows z visible fg-red fg-green fg-blue
                      fg-alpha bg-red bg-green bg-blue bg-alpha format
                      decimal-places initial-value scale unit-a unit-u session
                      -- status )
PT-READOUT-REPLACE  ( owner generation object region parent
                      x y cols rows z visible fg-red fg-green fg-blue
                      fg-alpha bg-red bg-green bg-blue bg-alpha format
                      decimal-places initial-value scale unit-a unit-u session
                      -- status )
PT-METER-DEFINE     ( owner generation object region parent
                      x y cols rows z visible fg-red fg-green fg-blue
                      fg-alpha bg-red bg-green bg-blue bg-alpha orientation
                      meter-flags minimum maximum initial-value session
                      -- status )
PT-METER-REPLACE    ( owner generation object region parent
                      x y cols rows z visible fg-red fg-green fg-blue
                      fg-alpha bg-red bg-green bg-blue bg-alpha orientation
                      meter-flags minimum maximum initial-value session
                      -- status )
PT-STATUS-DEFINE    ( owner generation object region parent
                      x y cols rows z visible inactive-red
                      inactive-green inactive-blue inactive-alpha active-red
                      active-green active-blue active-alpha initial-value shape
                      session -- status )
PT-STATUS-REPLACE   ( owner generation object region parent
                      x y cols rows z visible inactive-red
                      inactive-green inactive-blue inactive-alpha active-red
                      active-green active-blue active-alpha initial-value shape
                      session -- status )
PT-PLOT-DEFINE      ( owner generation object region parent
                      x y cols rows z visible series minimum maximum
                      line-red line-green line-blue line-alpha fill-red
                      fill-green fill-blue fill-alpha plot-flags session
                      -- status )
PT-PLOT-REPLACE     ( owner generation object region parent
                      x y cols rows z visible series minimum maximum
                      line-red line-green line-blue line-alpha fill-red
                      fill-green fill-blue fill-alpha plot-flags session
                      -- status )
PT-WAVEFORM-DEFINE  ( owner generation object region parent
                      x y cols rows z visible series minimum maximum
                      trace-red trace-green trace-blue trace-alpha zero-red
                      zero-green zero-blue zero-alpha zero-value waveform-flags
                      session -- status )
PT-WAVEFORM-REPLACE ( owner generation object region parent
                      x y cols rows z visible series minimum maximum
                      trace-red trace-green trace-blue trace-alpha zero-red
                      zero-green zero-blue zero-alpha zero-value waveform-flags
                      session -- status )
PT-PANE-DEFINE    ( owner generation object region parent
                      x y cols rows z visible content-region content-x
                      content-y content-cols content-rows pane-state
                      title-a title-u session -- status )
PT-PANE-REPLACE   ( owner generation object region parent
                      x y cols rows z visible content-region content-x
                      content-y content-cols content-rows pane-state
                      title-a title-u session -- status )
PT-STATUS-FIELD-DEFINE ( owner generation object region parent
                      x y cols rows z visible label-cols severity field-state
                      label-a label-u value-a value-u session -- status )
PT-STATUS-FIELD-REPLACE ( owner generation object region parent
                      x y cols rows z visible label-cols severity field-state
                      label-a label-u value-a value-u session -- status )
PT-OBJECT-SET-VALUE ( owner generation object value session -- status )
PT-OBJECT-SET-VISIBILITY ( owner generation object visible session -- status )
PT-OBJECT-DROP      ( owner generation object session -- status )
PT-CONTROL-DEFINE   ( owner generation control kind state z region parent order
                      x y cols rows label-a label-u shortcut-a
                      shortcut-u content-a content-u session -- status )
PT-CONTROL-REPLACE  ( owner generation control kind state z region parent order
                      x y cols rows label-a label-u shortcut-a
                      shortcut-u content-a content-u session -- status )
PT-CONTROL-DROP     ( owner generation control session -- status )
PT-PRESENT-COMMIT   ( disposition session -- status )

PT-TX-BEGIN         ( cols rows span-count cell-count cluster-words session
                      -- status )
PT-SNAPSHOT-BEGIN   ( cols rows span-count cell-count cluster-words session
                      -- status )
PT-SPAN-BEGIN       ( row col count cluster-words session -- status )
PT-CELL             ( cp fg bg attrs session -- status )
PT-CLUSTER-CELL     ( cp fg bg attrs extras-a extras-n session -- status )
PT-CURSOR           ( row col visible session -- status )
PT-TX-COMMIT        ( session -- status )
PT-TX-ABORT         ( reason session -- status )

PT-EVENT-POLL       ( event session -- status has-event )
PT-CONTROL-EVENT-OWNER@      ( event -- owner )
PT-CONTROL-EVENT-GENERATION@ ( event -- generation )
PT-CONTROL-EVENT-ID@         ( event -- control )
PT-CONTROL-EVENT-ADJUSTMENT@ ( event -- signed-step-count )
PT-CONTROL-EVENT-KIND@       ( event -- kind )
PT-CONTROL-EVENT-MODIFIERS@  ( event -- modifiers )
PT-CONTROL-EVENT-CONTENT-REVISION@ ( event -- revision )
PT-CONTROL-EVENT-ITEM-KEY@   ( event -- key )
PT-CONTROL-EVENT-OFFSET@     ( event -- scalar-offset )
PT-CONTROL-EVENT-WHEEL-X@    ( event -- detents )
PT-CONTROL-EVENT-WHEEL-Y@    ( event -- detents )
PT-LEGACY-POLL      ( session -- byte has-byte )
PT-CLOSE            ( reason session -- status )
```

The region writer carries an independent logical CELL_RECT32 and physical
surface clip. Logical origins are signed i32, logical extents are positive
u32, and their exact endpoints may extend beyond i32. When the clipping flag
is clear the four clip arguments are canonically zero. When it is set, all-zero
means fully clipped; otherwise the positive clip is within the selected
surface and its intersection with the logical rectangle. Object and optional
root-control `x y cols rows` use the same signed-origin/positive-extent cell
contract, relative to the region logical origin or parent-object origin.
Menu and tab descendants pass the canonical all-zero absent tuple. TASK and
LAUNCHER descendants instead carry explicit one-row rectangles relative to
their TASKBAR parent, preserving the guest's exact cell slots. PT does not
normalize, clamp, or crop these values. POLYLINE's inner point coordinates and
stroke width remain UNORM32 within the resolved object.

`PT-STORAGE-DISJOINT?` accepts only a nonempty, nonwrapping candidate span and
a valid initialized session. It returns true only when the candidate is
disjoint from the session record and the session's complete borrowed RX, TX,
and event spans. Composed adapters must use this predicate before clearing or
retaining any additional caller-owned storage; they do not learn the private
borrowed addresses.

`PT-LAYOUT-SERIAL@` names the `PT-INIT` that fixed a session's borrowed
geometry. It is nonzero for a valid initialized session, different after any
later `PT-INIT` (serials are never reused, even for the same spans), and zero
otherwise. Only `PT-INIT` sets the session record and its RX, TX, and event
spans, so a `PT-STORAGE-DISJOINT?` result for an unchanged span holds while
the serial is unchanged. A composed adapter that checks the same storage on
every service turn may keep one proof per serial instead of repeating it. Like
the predicate, the query only reads.

`PT-START` is nonblocking and is the only call that initiates negotiation.
`PT-SERVICE` incrementally advances negotiation, framed input, timeouts,
credit, reset, and close without waiting for another byte. `PT-LEGACY-POLL`
returns ordinary bytes held while a probe was being distinguished from ANSI;
it never returns enhanced binary.

`PT-SERVICE-PENDING?` is the read-only companion a caller uses before
sleeping. It is true while `PT-SERVICE`, or the owner polling an event or
completion, could make progress without new input. That covers unread UART
bytes beyond one call's bounded read, a complete buffered frame, a pending
event or completion, owed credit that may be sent now, a held reset that
nothing blocks, retained activation or discovery that may proceed, and
sequence exhaustion. It is also true during probing, opening, and closing,
which advance on their own deadlines. A steady ACTIVE or RESYNCING session
waiting only for input reports false. Everything else PT waits for arrives as
UART input, which ends an `IDLE-UNTIL` sleep, so a caller that sees false may
sleep until input or its own next deadline.

RETAINED-1 discovery is not an automatic consequence of opening a CELL-1
session. `PT-RETAINED-DISCOVER` is the caller's explicit opt-in; the call
records intent but emits no bytes. It may be made before `PT-START` or on a
live session and is idempotent within the caller-owned session. The opt-in
survives soft reset and synchronized close/reopen, while `PT-INIT` clears it.
A caller that never invokes it remains a CELL-only client and never sends
`RET_QUERY`.

After opt-in, `PT-SERVICE` waits for the successful initial CELL snapshot
result, an empty transaction slot, no outstanding result, and the exact
directional credit preconditions before sending the epoch's one query. It
classifies the covering-CREDIT-only response as `PT-RET-ST-CELL-ONLY`, and
publishes `PT-RET-ST-AVAILABLE` only after validating one adjacent exact
CAPS/FORMATS pair and then receiving the covering CREDIT. The raw record
accessors return `0 0` unless that public state is currently AVAILABLE; close,
loss, ANSI state, and reset therefore cannot expose stale records.
`PT-OUTBOUND-MAX-PAYLOAD@` returns the negotiated client-to-terminal scalar
ceiling while the session is active (including resynchronization) and zero
otherwise. It exposes no borrowed session storage and lets an upper engine
preflight variable-payload families that intentionally define no private text
cap.

The public retained states are `PT-RET-ST-PENDING`,
`PT-RET-ST-QUERYING`, `PT-RET-ST-AVAILABLE`,
`PT-RET-ST-CELL-ONLY`, and `PT-RET-ST-INACTIVE`. Pending covers an opted-in
live session whose mandatory snapshot has not settled. Querying covers query
publication through its covering CREDIT, including a malformed or incomplete
positive reply that will resolve to CELL-only at that watermark.

After `OPEN`, the first `PT-CLOSE` irrevocably latches its reason and one
absolute settlement/publication deadline. New writers and discovery are then
refused while the underlying ACTIVE/RESYNCING state remains able to receive an
already-emitted result. `PT-SERVICE` may reconcile that result, finish a crossed
reset acknowledgement, and retry CLOSE, but receive dispatch only records the
reset; the dedicated close scheduler checks the original deadline before it
may emit RESET_ACK. Pending input events are discarded on both sides of that
bounded receive pass so their backpressure cannot hide expiry. Ordinary output
and repeated close calls cannot restart the bound. `PT-S-OK` means the close frame was published
and the state is `PT-ST-CLOSING`; the same deadline remains authoritative while
the caller continues `PT-SERVICE` until `PT-ST-ANSI`. Only the valid
acknowledgement releases the stream. Expiry or a structural fault enters
`PT-ST-LOST`.
If a valid crossed reset arrives at the final outbound sequence, it is
subsumed by the already-latched CLOSE when RESET_ACK cannot fit; at the
penultimate sequence, RESET_ACK is sent first and CLOSE uses the final slot.
Neither case may replace the first close reason or restart its deadline.
`PT-CLOSE` then returns `PT-S-SESSION-LOST` and keeps ownership until the
caller performs an external attachment reset/drain and reinitializes the
session at that proven boundary.

Transaction begin uses the exact span, cell, and cluster-word counts to
preflight all frame bytes: `176 + 52 * span-count + 8 * cell-count + 4 *
cluster-words` (`APT-1-WIRE.md` Section 9). Negotiation guarantees that a
maximum-width row span fits one payload. After a successful begin, valid calls
matching those counts cannot return `WOULD-BLOCK`. `PT-SPAN-BEGIN` opens one
declared span with its own cluster words, and exactly `count` calls to
`PT-CELL` or `PT-CLUSTER-CELL` complete it. The module encodes every field; it
does not accept a pointer to Akashic's native packed cell.

Cells follow `APT-1-TEXT.md` as `APT-1-WIRE.md` Section 11 applies it: the
caller lays text out, and the module encodes and checks the cells.
`PT-ATTR-WIDE` marks a wide character's lead and `PT-ATTR-CONTINUATION` its
right half, which has scalar zero and its lead's colors and style bits. A lead
never carries a scalar that Section 5 of the text rules replaces. A pair
inside one span is checked when its second cell is written; a pair that
crosses the span's edge is checked by the terminal against its model.
`PT-CLUSTER-CELL` writes a lead whose character has further display scalars:
it borrows `extras-n` little-endian u32 scalars at `extras-a` until it
returns, sets `PT-ATTR-CLUSTER`, and appends the span tail. The span's last
cell must complete exactly its declared words.

A begin or span whose cluster tails would take it past the negotiated maximum
payload or transaction, when it would fit without them, returns
`PT-S-TOO-LARGE` without output. The caller then sends the transaction again
with every cluster cell degraded to U+FFFD, as `APT-1-WIRE.md` Section 11.1
requires. A span can meet that limit only after its begin, so the caller
checks each span's payload, `12 + 8 * count + 4 * cluster-words`, against
`PT-OUTBOUND-MAX-PAYLOAD@` before it begins.

`PT-SNAPSHOT-NEEDED?` is true after opening and after an accepted soft reset.
Only a successful `TX_RESULT` for a snapshot commit clears it. Normal delta
begin while it is true returns `PT-S-INVALID` without output.

`PT-RESULT-BUSY?` is true while PT admits no new transaction or lifecycle
request: a result, lifecycle reply or completion is outstanding, or a soft
reset or close is pending. A begin that its state and arguments would
otherwise admit returns `PT-S-WOULD-BLOCK` then. A
snapshot already committed answers `PT-SNAPSHOT-NEEDED?` until its result, so
a caller that forces a snapshot whenever one is needed waits while
`PT-RESULT-BUSY?` is true; forcing in that gap sends a second complete
snapshot once the first succeeds. When the barrier clears, the need remains
only if the snapshot failed or a reset or resize raised it again.

After positive retained discovery, ordinary CELL delta transactions remain
available through the existing public words and share PT's one transaction-ID,
result, and revision domain with PRESENT. Legacy replace-all snapshots are
forbidden by RETAINED-1.
`PT-SNAPSHOT-BEGIN` therefore returns `PT-S-UNSUPPORTED` while the discovery
state is AVAILABLE. A rich-terminal consumer must not opt in unless it owns the
bounded semantic/replay state needed to drive PT's PRESENT writer through later
resize and replacement. The generic CELL adapter does not opt in. A soft reset
returns discovery to pending and allows the mandatory revision-zero-to-one CELL
recovery snapshot before the module rediscovers retained support.

If resize arrives after positive discovery, the module records the new
geometry and layout-required state but preserves the global model revision.
It does not fabricate the legacy revision-zero snapshot sequence;
the owning rich-terminal engine first publishes canonical PRESENT CELL_REPLACE
and then completes the retained layout/reveal or closes.
An exact positive discovery reply followed by RESIZE before its covering CREDIT
uses the same PRESENT capacity preflight and preserves the revision; once the
covering CREDIT arrives, the still-empty retained plane starts its required
initial replacement at the accepted geometry. A later RESIZE supersedes an
unstarted older replacement and is admitted only after the same exact checks.

Local commit acceptance leaves exactly one transaction awaiting `TX_RESULT`.
All transaction-begin and lifecycle words return `PT-S-WOULD-BLOCK` until the
outstanding result is processed by `PT-SERVICE`; retained completions must also
be polled before another writer is admitted. Except for the narrow retained
exceptions below, a failed result changes the session to lost before another
event can be returned; this module requires a hard attachment reset and drain
before ANSI can be restored.

The retained APIs make the narrow RETAINED-1 result exceptions explicit rather
than weakening that CELL rule. `PT-COMPLETION-POLL` returns one fixed 80-byte
native descriptor containing completion kind, completed request type, status,
detail, transaction ID, revision, owner tuple, item, and accepted bytes.
OWNER_OPEN and OWNER_RESIZE always complete through RET_RESULT. A resize
names the owner's complete new quota set. Each field is at least the current
one, except the resource count and bytes, which may drop to the resources in
use so that an owner gives space back; RET_NO_CAPACITY leaves the old
reservation in force and is an ordinary answer, not a loss. The path-point
quota reserves the points of the owner's lines; like every other quota it may
not exceed what `RET_FORMATS` advertised, so it is zero without VECTOR. OWNER_DROP and PRESENT complete
through TX_RESULT. RESOURCE_BEGIN, RESOURCE_COMMIT, RESOURCE_DROP, and
RESOURCE_ABORT complete through RET_RESULT, as does a rejected RESOURCE_CHUNK.
An accepted RESOURCE_CHUNK has no wire result: only cumulative CREDIT covering
its complete frame proves acceptance. At that exact watermark PT publishes a
local RET-kind completion with request RESOURCE_CHUNK, status RET_OK, the exact
upload tuple, and that chunk's data-byte count. It neither advances the local
accepted offset nor admits another lifecycle writer before that boundary.
Once retained discovery is positive, successful legacy CELL
deltas also produce a completion so the upper engine observes their place in
the shared transaction/revision domain; CELL-only callers retain the original
automatic settlement behavior. PT accepts a nonzero PRESENT result without
loss only when the transaction was retained-only, and accepts ordinary
OWNER_DROP status 2 or 3 without loss; the consumer must retain authoritative
desired state and poll the completion before PT admits another writer. Mixed
or CELL-bearing PRESENT, legacy CELL, and SNAPSHOT rejections retain the base
fail-closed behavior.

Owner lifecycle publication is temporarily backpressured while an accepted
resize still requires its first PRESENT CELL_REPLACE. It returns
`PT-S-WOULD-BLOCK`, not `PT-S-UNSUPPORTED`, because retained support remains
negotiated. A crossed soft reset similarly holds result completion and its
new-epoch acknowledgement in order; cumulative CREDIT and caller-requested
close wait until that bounded settlement is complete.

The resource API takes the picture formats `PT-RESOURCE-RGBA8`,
`PT-RESOURCE-QOI`, `PT-RESOURCE-PNG` and `PT-RESOURCE-JPEG`, as the terminal
advertises them; `PT-RESOURCE-FORMAT?` says whether it takes one. BEGIN
requires an advertised format, positive negotiated dimensions, flags zero, a
decoded size `width * height * 4` within the advertised resource bytes, and a
byte length that is exactly that size for raw pixels and positive for a file.
CHUNK requires a nonempty, contiguous exact-offset span no larger than the
advertised resource-chunk maximum or negotiated payload ceiling. Borrowed chunk
spans remain valid only for the call and must be disjoint from the session and
TX scratch; invalid or blocked calls emit no bytes and make no local lifecycle
progress.
Only one exact upload tuple is tracked session-wide. Its declared length and
covering-CREDIT-confirmed offset are protocol state inside the caller-sized
session record, not a retained image allocation or fixed image-capacity policy.
An open upload does not hold the transaction slot. `PT-TX-BEGIN` and
`PT-PRESENT-BEGIN` may run between its frames and wait only for an unpolled
result, which a chunk is until its covering CREDIT, while CHUNK, COMMIT, DROP,
and ABORT are refused inside a transaction. Frames therefore keep reaching
the screen during an upload, each waiting behind at most one chunk.

`PT-RESOURCE-ABORT-CALLER-CANCEL`,
`PT-RESOURCE-ABORT-RESET-REBUILD`, and
`PT-RESOURCE-ABORT-LOCAL-SHUTDOWN` are the three wire reasons. If a soft reset
crosses an open upload, PT first aborts an open transaction or waits for the
result of one already committed, and settles an in-flight chunk, then emits
the exact old-epoch RESET_REBUILD abort from the tracked tuple and waits for
its RET_RESULT and exposed completion to be polled. Only then may it publish the
new-epoch RESET_ACK. The upper engine therefore does not acquire a second
transport-cleanup state machine.

`PT-LAYOUT-QUERY` asks the terminal for its 32-byte numeric `LAYOUT_METRICS`
record (`min_control_rows`, `list_row_height`, `pane_inset_{left,top,right,bottom}`,
`pane_gap_{cols,rows}`) under the same quiescence rules as `PT-PIXELS-QUERY`.
It returns `PT-S-UNSUPPORTED` unless `RET_LAYOUT_METRICS` (bit 19, checked by
`PT-RET-LAYOUT-METRICS?`) is advertised, and `PT-LAYOUT-STATE@` /
`PT-LAYOUT-ANSWER@` expose the pending/answered record.

`PT-PIXELS-QUERY` asks how many pixels a cell rectangle covers on the
selected surface, under the same quiescence as an owner request: ACTIVE, no
transaction, upload, or unpolled result. It is `PT-S-UNSUPPORTED` without
RGBA_IMAGE and `PT-S-WOULD-BLOCK` while another question is unanswered. The
session keeps the exact query, and an answer that does not echo it, arrives
unasked, or pairs a zero with a nonzero dimension fails the session.
`PT-PIXELS-STATE@` reports `PT-PIXELS-NONE`, `PT-PIXELS-PENDING`, or
`PT-PIXELS-ANSWERED`; `PT-PIXELS-ANSWER@` returns the exact 40-byte PIXELS
payload once answered. A soft reset, lost discovery, or close cancels an
unanswered question. The query and answer live in the caller-sized session
record, which grows by 72 bytes for them.

`PT-PRESENT-BEGIN` derives transaction ID, base revision, geometry generation,
and exact declared bytes, which include four bytes per cluster word of its CELL
spans. `retained-frame-bytes` is the exact sum of complete
40-byte headers plus payloads for the declared retained operations. PT
preflights the complete BEGIN-through-COMMIT byte and sequence budget before it
emits BEGIN, then checks every operation against the declared count and byte
sum. There is no public raw retained-operation escape hatch. Typed region,
object, series, and semantic-control words validate semantic arguments and keep
their exact message type, common prefix, type body, little-endian assembly, and
TX scratch private. Empty glyph-run text is canonical `0 0`; a nonempty source
is borrowed only until the call returns and must satisfy the negotiated
glyph-run byte ceiling, scalar UTF-8 rules, control exclusions, and
disjointness from the session and TX scratch. Control labels and shortcuts use
the same borrowed-span discipline, reject C0 and DEL, and are bounded by the
caller-provided TX scratch, exact negotiated payload and declared transaction
bytes, plus the owner's terminal-side aggregate UTF-8 quota. No separate
control-text capacity is introduced.

`PT-CONTROL-TASKBAR`, `PT-CONTROL-TASK`, and `PT-CONTROL-LAUNCHER` (10–12)
extend the existing typed `PT-CONTROL-DEFINE` and `PT-CONTROL-REPLACE` writers
under the additive `RET_TASKBARS` feature (bit 13). TASKBARS depends on CONTROLS
and inherits its 80-byte inbound payload and 280-byte retained-transaction
minima; no new body format, input action, or private capacity is introduced.
The writers return `PT-S-UNSUPPORTED` without output or accounting changes
when this family is unavailable. `PT-CONTROL-DROP` keeps its existing tuple
and terminal-side kind lookup.

A TASKBAR is a root with parent and order zero, positive width and exactly one
row, empty label/shortcut/content, and only VISIBLE and ENABLED state bits.
TASK and LAUNCHER have a nonzero TASKBAR parent, zero z, u32 order, and explicit
parent-local bounds with nonnegative x, y zero, positive width, and one row.
Their label is nonempty, shortcut optional, and content empty. TASK accepts
VISIBLE, ENABLED, SELECTED, and `PT-CONTROL-F-MINIMIZED` (bit 5); SELECTED
requires VISIBLE and ENABLED and excludes MINIMIZED. LAUNCHER accepts only
VISIBLE and ENABLED. The new family rejects C1 and U+2028/U+2029 in addition
to existing label/shortcut UTF-8, C0, DEL, span-alias, and quota checks.
Earlier control kinds keep their established text rules.

The terminal validates same-owner/same-region parentage, child containment,
nonoverlap, and at most one selected task in the final graph. PT keeps no
parallel control table. Task and launcher activation uses the existing
revision-bound `PT-CONTROL-ACTIVATE` event; the guest decides which application
to activate or launch, then publishes the resulting state.

`RET_GRID_CELLS` (bit 15) extends STX1 TEXT_GRID item roles with
`PT-TEXT-ROLE-NUMBER`, `PT-TEXT-ROLE-FORMULA`, and `PT-TEXT-ROLE-ERROR` (4–6).
Existing `PT-TEXT-ROLE-CONTENT`, `PT-TEXT-ROLE-ROW-HEADER`, and
`PT-TEXT-ROLE-COLUMN-HEADER` are 1–3. `PT-RET-GRID-CELLS?` reports the
negotiated feature. It depends on CONTROL_COLLECTIONS and inherits that
family's capacities and wire format. The guest publishes the displayed text,
logical slots, and semantic role; evaluation and value authority remain with
the application.

Before admitting a TEXT_GRID DEFINE or REPLACE, PT walks the bounded STX1
header and item records, checking the tag, version, reserved header word,
roles 1–6, item count, text/style-run spans, and exact final length. A malformed
walk returns `PT-S-INVALID`. A valid record containing roles 4–6 returns
`PT-S-UNSUPPORTED` when GRID_CELLS is unavailable, without emission or
transaction accounting changes. Ordinary roles 1–3 continue to publish under
CONTROL_COLLECTIONS alone. All temporary traversal pointers are scrubbed.
Full STX1 text, geometry, flags, style semantics, item identity, and quota
validation remain terminal-owned.

`PT-CONTROL-FIELD` (13) uses the existing CONTROL writers with an exact
canonical FDC1 content span. It requires `RET_FIELDS` (bit 14), which depends
on CONTROLS independently of collections. Discovery requires a 176-byte
inbound payload, a 376-byte retained transaction, and a 56-byte outbound
payload; actual label/content bytes must fit the negotiated bounds. FIELD
is a positive root rectangle with parent/order zero, optional label, empty
shortcut, and VISIBLE/ENABLED/SELECTED state bits. Selected fields must be
visible and enabled. The caller retains the complete CELL fallback whenever
the feature is unavailable.

The 96-byte FDC1 header carries a positive content revision, field kind,
flags, explicit root-relative label/value rectangles, numeric value/range/
step, choice count, and text byte count. `PT-FIELD-INTEGER` (1) requires an
inclusive range containing the value and a positive step. `PT-FIELD-CHOICE`
(2) requires unique signed values with nonempty labels and a declared current
value; range and step are zero. `PT-FIELD-TEXT` (3) has zero numeric fields
and a 16-byte edit record after the header (caret, anchor, scroll, and
placeholder bytes), followed by the exact UTF-8 value and then the
placeholder. PT checks the record's exact length and that the caret and
anchor lie within the value's scalars; the scroll's bound is the value's
width in cells, which the terminal's text rules check.
`PT-FIELD-F-READ-ONLY` and `PT-FIELD-F-MASKED` are the flags, and MASKED is
valid only on TEXT: a masked value holds one mask character for each
character of the secret, never the secret. Label bounds are all-zero exactly
when the CONTROL label is empty; otherwise both label and value slots are
positive, contained in the root, and disjoint. FDC1 strings, placeholders,
and the FIELD label exclude C0/C1, DEL, U+2028, and U+2029.

PT validates the complete borrowed FDC1 span, including reserved fields,
canonical lengths, choice uniqueness, geometry, and string content, before
emission. It allocates no persistent field state or choice table; duplicate
choice detection rescans preceding records within the bounded input. Existing
span-alias checks and terminal owner quotas apply, and temporary content
pointers are cleared before return.

`PT-CONTROL-DIALOG` (15) and `PT-CONTROL-BUTTON` (16) use the same writers
and require `RET_DIALOGS` (bit 17), which `PT-RET-DIALOGS?` reports; it
depends on CONTROLS, and discovery requires a 136-byte inbound payload and a
336-byte retained transaction. Both are positive roots with parent and order
zero. A dialog has an optional title as its label, an empty shortcut, only
the VISIBLE state, and an exact DLG1 body: tag, version 1, the
`PT-DIALOG-F-NOTICE` flag, a positive revision, a severity from 0 to 4, its
message length, a title slot present exactly when the title is, and a
message slot present exactly when the message is, both inside the root and
apart. The message is UTF-8 whose lines are separated by line feeds, with no
other C0 and no DEL, C1, U+2028, or U+2029, and no more lines than its slot
has rows. A button has a nonempty label, an optional shortcut,
VISIBLE/ENABLED/SELECTED, and an exact 8-byte BTN1 body of
`PT-BUTTON-F-DEFAULT`, `PT-BUTTON-F-CANCEL`, and `PT-BUTTON-F-DESTRUCTIVE`,
never destructive and default. `PT-REGION-F-MODAL` (region flag bit 2) makes
a region a modal scope; the region writers pass flags through and the
terminal checks them.

`PT-OBJECT-SCROLLBAR` (12), `PT-OBJECT-DIVIDER` (13), and region flag bit 3
`PT-REGION-F-GROUND` (0x08, opaque look-owned surface ground) require `RET_CHROME`
(bit 18), which `PT-RET-CHROME?` reports; discovery requires positive
`max_objects`, an 88-byte inbound payload, and a 288-byte retained transaction.
`PT-SCROLLBAR-DEFINE` and `PT-SCROLLBAR-REPLACE` emit the 88-byte SBR1 object
with `PT-SCROLLBAR-HORIZONTAL` / `PT-SCROLLBAR-FOCUSED` flags and canonical
`(total, offset, visible)` extents; `PT-DIVIDER-DEFINE` and
`PT-DIVIDER-REPLACE` emit the 80-byte DIV1 object with `PT-DIVIDER-HORIZONTAL`
/ `PT-DIVIDER-EMPHASIZED` flags.

`PT-CONTROL-ADJUST` (11) is the existing CONTROL_EVENT prefix plus a 16-byte
tail containing content revision and a nonzero signed step count. It is
gated by FIELDS independently of collections. PLACE and EXTEND, which also
name positions in a TEXT field's value with item key zero, are admitted
under FIELDS as well as under the collections; FOLLOW, SCROLL, and the item
events still need a nonzero key and their families. `PT-CONTROL-EVENT-ADJUSTMENT@`
returns that signed count only for an ADJUST descriptor with the exact tail;
`PT-CONTROL-EVENT-CONTENT-REVISION@` accepts ADJUST's 16-byte tail and the
existing positioned/item 24-byte tails. Other event types, wrong kinds, and
wrong tail sizes return zero. An adjustment proposes a change; the guest
retains value authority and publishes the accepted replacement and revision.

`PT-SERIES-TIMESTAMP-EXPLICIT` and `PT-SERIES-TIMESTAMP-UNIFORM` select the
two protocol timestamp modes. APPEND and REPLACE take an aligned borrowed span
of native 64-bit semantic cells, not a packed wire body. UNIFORM interprets one
signed value cell per sample and carries `first-timestamp-us` in the prefix;
EXPLICIT requires that prefix field to be zero and interprets timestamp/value
cell pairs. PT derives the positive sample count from the exact span length,
checks divisibility, negotiated per-append bounds, source range and
disjointness, and strictly increasing timestamps within an explicit payload.
It then encodes every timestamp and value little-endian into private TX scratch.
The upper engine retains per-series definitions/history and replay authority;
PT introduces no series table or hard-coded history capacity of its own.

`PT-PANE-DEFINE` and `PT-PANE-REPLACE` require the additive `RET_PANES`
feature (bit 11) and use object kind `PT-OBJECT-PANE` (10). The standard
64-byte OBJECT prefix is followed by the canonical PNE1 header and borrowed
UTF-8 title. `parent` is zero; the content region is nonzero and distinct from
the pane's own region. Content bounds are pane-local, positive, and contained
by the outer rectangle. Title metadata never reserves or shifts guest cells.
The renderer displays it one cell inside the first row only when content
starts below that row and the pane has at least three columns; otherwise
the title remains metadata and the guest retains the full content geometry.
`PT-PANE-FOCUSED` is the sole pane-state bit and requires a visible object.
Title bytes exclude C0/C1 controls, DEL, and U+2028/U+2029, and use canonical
`0 0` for an empty title. The borrowed title must be disjoint from the session
and TX scratch; it is copied before return and its address is then cleared.

PANES requires CORE, capacity for at least two distinct regions, positive
shared object and aggregate UTF-8 capacities, at least 104 inbound payload
bytes, and a 304-byte retained transaction
maximum. It adds no per-title capacity. A terminal without PANES can continue
publishing its other retained families; a pane writer returns
`PT-S-UNSUPPORTED` before emitting bytes or advancing transaction accounting.
The caller keeps the complete CELL fallback. Existing guests that reject the
new capability bit retain their established deterministic CELL-only outcome.
The terminal validates final same-owner content-region binding, explicit clip
containment, and unique binding at commit; the guest keeps no graph cache.

`PT-STATUS-FIELD-DEFINE` and `PT-STATUS-FIELD-REPLACE` require the additive
`RET_STATUS_FIELDS` feature (bit 12) and use `PT-OBJECT-STATUS-FIELD` (11).
The standard OBJECT prefix is followed by the canonical 32-byte STF1 header
and exact label then value bytes. `rows` must be one. `label-cols` fixes the
label's share of the object width, from zero through `cols`; a nonempty label
requires a positive label width and a nonempty value requires `label-cols`
strictly below `cols`. Text clips to these declared slots without shifting
either one. `parent` may identify a same-region GROUP under the ordinary
OBJECT hierarchy rules, which the terminal validates at commit.

Severity accepts `PT-SEVERITY-NEUTRAL`, `PT-SEVERITY-INFO`,
`PT-SEVERITY-SUCCESS`, `PT-SEVERITY-WARNING`, or `PT-SEVERITY-ERROR` (0–4).
`PT-STATUS-FIELD-EMPHASIZED` is the sole field-state bit. Both strings follow
the pane title's canonical UTF-8 and control-character exclusions. Empty
strings use `0 0`; nonempty borrowed spans must avoid session storage and TX
scratch. Label and value may share read-only source storage. All borrowed
addresses are cleared before return, including rejected calls. Fields are
display objects, so they introduce no control or input identity. Replace
the complete field to change its text, severity, emphasis, or width split.

STATUS_FIELDS requires CORE, positive shared object and aggregate UTF-8
capacities, an inbound payload limit of at least 96 bytes, and a retained
transaction maximum of at least 296 bytes. Actual strings must fit the
negotiated frame and transaction bounds. It adds no private string quota or
local scene table. Unsupported writers return `PT-S-UNSUPPORTED` without
emission or accounting changes, leaving the caller's CELL fallback intact.

The object writers expose the protocol's renderer-neutral GROUP, POLYLINE,
IMAGE, GLYPH_RUN, READOUT, METER, STATUS, PLOT, WAVEFORM, PANE, and STATUS_FIELD
records. POLYLINE
accepts an aligned borrowed span of native coordinate-cell pairs and derives
the point count; READOUT accepts a borrowed canonical UTF-8 unit span. Both are
range-checked and caller-bounded; scalar fields and coordinate cells are
serialized field-by-field, while validated UTF-8 bytes are copied exactly
before the call returns. Fixed bodies accept typed semantic scalars and
canonical enum/flag values exposed as public constants. References,
graph/high-water rules, object history, aggregate quota state, and replay
remain with the upper engine and terminal; MegaPad allocates no retained scene
table. Generic value, visibility, and drop writers expose only the three exact
protocol mutations and share PRESENT's declared operation, byte, sequence, and
credit accounting. Because SET_VALUE is deliberately stateless, MegaPad cannot
know the target object's kind, a METER's declared range, or a READOUT's exact
post-format target quota. It validates the bounded mutation tuple and feature;
the terminal's transaction model remains authoritative for those
target-dependent checks.

Object booleans use `PT-OBJECT-HIDDEN` and `PT-OBJECT-VISIBLE`. Public typed
constants also cover `PT-POLYLINE-CLOSED`, the three `PT-IMAGE-FIT-*` modes,
the `PT-IMAGE-BACKDROP` and `PT-IMAGE-CLIP` image flags (with `PT-IMAGE-CLIP`
the four clip values name a rectangle of positive extents within the object,
and without it they are zero),
the three `PT-READOUT-*` formats, horizontal/vertical and show-value meter
options, the three `PT-STATUS-*` shapes, the two `PT-PLOT-*` flags, and
`PT-WAVEFORM-DRAW-ZERO-LINE`; callers do not pass reserved wire fields.

The mode constants are `PT-CELL-NONE`, `PT-CELL-DELTA`,
`PT-CELL-REPLACE`, `PT-RET-NONE`, `PT-RET-DELTA`,
`PT-RET-REPLACE-START`, `PT-RET-REPLACE-CONTINUE`,
`PT-RET-LAYOUT-START`, and `PT-RET-LAYOUT-CONTINUE`. Commit disposition is
`PT-COMMIT` or `PT-COMMIT-AND-REVEAL`. PT tracks only the coarse wire rebuild
state needed to reject an impossible START/CONTINUE/DELTA sequence; semantic
model and replay authority remain in the upper rich-terminal engine.
CELL_REPLACE is canonical full-row replacement both for the required resize
boundary and for a caller-selected replace-all update while ACTIVE. RET_NONE,
RET_DELTA, and either START mode require COMMIT. A final matching CONTINUE may
use COMMIT_AND_REVEAL and may include CELL_REPLACE so both planes become visible
at one logical boundary.

## 6. Akashic adapter

Akashic retains its ANSI backend as the default. Its optional neutral
rich-terminal engine binds only to a live module session, serializes semantic
work above PT, and translates native cells field-by-field into CELL-1/PRESENT
spans. The engine does not duplicate the module's wire parser, UART ownership,
session state machine, transaction allocator, revision, credit, or result
slot.

System composition loads this MegaPad module at boot when the configured
hardware includes the optional rich terminal, following the established
`networking.f` pattern. Akashic consumes the resulting public `PT-*` runtime
ABI. No Akashic source file may `REQUIRE` a filesystem path into MegaPad, copy
this module, or pull it into Akashic's linked source closure. The relevant
composition order is therefore:

```forth
REQUIRE rich-terminal.f
\ continue booting the independently packaged Akashic system
```

The generic Akashic engine and its separate UIDL-TUI adapter may depend on the
already-loaded public `PT-*` words and bind only to a caller-supplied live
session. They do not create or auto-open a hidden global session, and Desk or
applets do not receive a separate service, broker, or scene API.

If the module is absent or inactive, the adapter is not constructed. An
acknowledged close atomically restores the ANSI backend, leaves
application/domain state in Akashic, and requests a full ANSI cell redraw.
Session loss instead leaves Akashic quiet with the APT backend and input owner
still bound until an external reset/drain boundary proves ANSI safe.

## 7. Initial conformance

The lightweight module tests prove:

1. KDOS and ANSI behavior without loading the module are unchanged;
2. loading the module alone emits no bytes and changes no input ownership;
3. an ignored probe times out and returns the original owner;
4. successful negotiation establishes exclusive framed ownership;
5. acknowledged close and externally drained hard reset restore ANSI
   ownership, while structural loss alone does not; and
6. an Akashic adapter can send one real cell snapshot through the public API;
7. a caller that explicitly opts in sends deterministic discovery only after
   its successful snapshot, and the covering-CREDIT-only answer leaves it on
   CELL-1 without exposing partial capability records;
8. positive discovery can open one bounded owner, poll its exact RET_RESULT,
   commit a hidden PRESENT containing a real fixed region, and poll the shared
   TX_RESULT completion; and
9. an ordinary legacy CELL delta after retained enablement interleaves in the
   same transaction-ID and global revision domain; and
10. focused structural locks pin RET_CONTROLS discovery consistency, exact
    CONTROL DEFINE/REPLACE/DROP packing and transaction admission order, and
    typed revision-bound CONTROL_EVENT decoding.

The integrated **guest** path now crosses the semantic-control boundary.
Akashic captures ordinary UIDL menu trees, combines their semantic claims with
residual GLYPH_RUN coverage from the same normal draw, publishes the result
through these typed PT words, and routes a typed `CONTROL_EVENT` back through
the ordinary authoritative UIDL action path. The MegaPad model, code-native
Pygame compositor, shared viewer transport, exact offer acknowledgement, and
revision-bound hit map carry the same exact-offer retained-wire identity end to
end. A complete retained replacement assigns fresh control IDs; application
continuity across it comes from semantic state under unchanged outer lineage,
not from treating those wire IDs as permanent application identity.

A recorded reference-sink journey at Akashic `d24540e` with MegaPad `c7045d6`
shows the complete Desk, Pad File-menu activation/open/close, a real Pad edit,
a real Daybook task addition and date navigation, and the ordinary
Daybook-to-Pad shared-resource handoff through this path. Its evidence boundary
is explicitly `pygame.display.flip()`: it proves exact host display-API
submission and acknowledgement, not UART delivery, hardware scanout, or panel
refresh. The task's unique marker disappeared from Daybook tile 2 after normal
`Right` input and reappeared with the Daybook heading in Pad tile 0 after
Daybook's normal `Ctrl+O` capability route. This qualifies those exact
committed heads for the selected Desk/Pad/Daybook checkpoint.

The later collection checkpoint at Akashic `dd27f34` with MegaPad `29bdfd6`
carried the same ordinary journey through canonical `TEXT_AREA`, `TEXT_GRID`,
`TABSET`, and `TAB` values and acknowledged activation of Pad's original tab.
The current full-vertical run at Akashic `4b6a475` with the same MegaPad head
then opened Desk's ordinary launcher, launched its normal Sound Lab descriptor,
and physically composed one generic instrument region containing exactly eight
`READOUT`, two `METER`, and three `STATUS` objects while retaining the exercised
Pad and Daybook application state. All 19 immutable offers crossed the exact
`pygame.display.flip()` acknowledgement boundary, and all 14 inputs were bound
to the exact offers that had crossed it. These runs qualify
the selected software/reference-view path, not UART delivery, hardware scanout,
or panel refresh.

Against the earlier `3404fe9`/`8941782` baseline, post-first-offer decoded
traffic fell from 1,386 frames / 190,131 bytes to 221 frames / 24,541 bytes,
and the duplicate complete object/control forest disappeared. Total decoded
traffic fell 41.3% by frame count and 17.7% by byte count. This is a
steady-state publication win, not a cold-start speed claim: total guest work
rose 1.8%, while the single-run elapsed time was effectively flat.

### 7.1 Performance interpretation

The eight post-first actions retired 69.0--123.0 million guest instructions,
averaging 89.4 million. Those are architectural work counts, not emulator
virtual cycles or RTL clocks. As arithmetic scenarios, a 2 GHz implementation
at 1--2 average CPI would spend roughly 35--123 ms on that guest work; the
checked-in portable RTL does not claim that CPI and has a roughly four-clock
floor for a common warm simple instruction. Hardware usability must then add
physical transport, composition, and display completion. The current decoded
byte counts imply materially longer serialization for the first snapshot at
115,200 baud, and e-paper completion may dominate after arrival; the exact
derived lower bounds and the still-open UART seam are recorded in
[`MEGAPAD-TERMINAL-HOST-PORT.md`](MEGAPAD-TERMINAL-HOST-PORT.md#41-physical-uart-status-and-evidence-boundary).

A saved or precompiled Forth dictionary can remove source compilation from
cold boot, but does not reduce these already-loaded interaction instruction
counts. Improving them requires ordinary software/code-generation work;
reaching roughly 1--2 average CPI is a separate MegaPad RTL/ASIC concern. The
functional emulator may remain instruction-level while its deterministic
virtual-cycle model continues to drive devices, scheduling, and replay.

The current Pygame acceptance runner continues through the ordinary
Daybook-to-Pad shared-resource handoff, Pad tab restoration, Desk launcher, and
normally launched Sound Lab instrument graph and closes the selected
software/viewer vertical. Immutable RGBA resource upload, IMAGE model
publication, exact
shared-session offers, viewer verification, and physical IMAGE composition now
have focused qualification. Bounded SERIES wire/model/view support and the
complete typed MegaPad object publication boundary also have focused
qualification. Full semantic replay, retained resize, physical UART delivery,
and a hardware panel sink remain separate and unqualified.

## 8. Desk, Pad, Daybook, and Sound Lab development checkpoint

The typed GLYPH_RUN and semantic-control writers, hybrid draw-plane projection,
immutable display offer, and post-flip acknowledgement path now form the
implemented reference-host semantic path. They prove that ordinary semantic
menus, styled backgrounds, and terminal glyphs can survive module, model,
session, shared wire, and selected-viewer ownership boundaries. A complete
GLYPH_RUN projection remains the renderer-neutral styled-terminal fallback; it
does not substitute for a genuine semantic control.

The cross-repository slice uses the real Desk composition with the canonical
Pad and Daybook applets both launched and live through their normal
descriptors, host/UCTX lifecycle, Desk tiling/focus/input loop, unified
CELL/rich publisher, and selected reference viewer. The rich plane must be
derived from the ordinary TUI draw lifecycle and cover Desk chrome, UIDL
renderers, mounted widgets, and applet painting through the shared draw
boundary. Applications must not construct protocol scenes or select terminal
mode.

The implemented cross-repository bridge maps RETAINED-1's `RET_CONTROLS` menu
slice from that same ordinary lifecycle. It preserves a real
MENU_BAR/MENU/MENU_ITEM hierarchy, independent control identity, canonical
state and order, optional bounds, selection/open state, label/shortcut, and
activation binding without exposing APT IDs to the application or asking the
applet to author a renderer scene. The selected renderer owns its menu
geometry, clipping, rasterization, and hit testing. It may publish
`CONTROL_EVENT ACTIVATE` only after the exact visible/enabled composite revision
has crossed the selected sink's acknowledgement boundary.
GLYPH_RUN remains the complete visual fallback for content that has no richer
projection, but drawing a menu only as glyphs does not satisfy this semantic
slice. The selected composition now uses the complete numeric-instrument
family through Sound Lab's mounted generic `DATA_GRAPHICS` widget. Images,
vectors, and bounded series remain outside this selected vertical even though
their lower MegaPad paths have focused qualification.

MegaPad's additive `RET_CONTROL_COLLECTIONS` foundation now admits and projects
renderer-neutral text-area, text-grid, tabset, and tab draw values, including
multiple independent roots in one ordinary owner/region. The exact values now
also cross the shared-viewer wire, with text content carried as canonical STX1
rather than a duplicate JSON item schema. Collection-family checks at the
scene, view, and shared-wire seams use two immutable facts derived during the
canonical STX1 item pass, so fail-closed reassertion does not add another item
scan. The reference Pygame sink now paints all three root kinds from the
complete CELL base, renders persistent TEXT_AREA selection/caret state, and
publishes only enabled TAB children in the same-pass immutable hit map. TAB
activation therefore reuses the exact selected-sink-acknowledged revision path
already used by menus. TEXT_AREA and TEXT_GRID item-addressed pointer input
remain deferred because the current event cannot name an STX1 item revision,
key, or scalar offset. The current Akashic `desktop-apt1` profile advertises bit
9, supplies these values from ordinary UIDL/canonical-widget capture, and has
exercised them end to end. Desk, Pad, and Daybook remain unchanged clients with
automatic residual coverage; none supplies a collection provider.

The selected `RET_INSTRUMENT` path likewise consumes ordinary mounted
`DATA_GRAPHICS` values rather than an application scene. The current Sound Lab
graph contributes one region with eight `READOUT`, two `METER`, and three
`STATUS` objects; the typed PT writer, retained model, shared-view projection,
and physical renderer carry that complete advertised family. Series, vector,
and image remain separate optional families and are not implied by this pass.

The guest CONTROL writer is now extended in place rather than split into a
second encoder. It accepts retained mask `0x1FF3F`, requires bit 8 whenever
bit 9 is present and bit 9 whenever bit 10 or bit 16 is, admits kinds 5
through 8 only for a negotiated bit-9 session, admits kind 9, `ITEM_VIEW`,
only for a bit-10 session and with at least the 56-byte smallest ITM1 body,
and admits kind 14, `DOCUMENT`, only for a bit-16 session and with at least
the 32-byte smallest DOC1 body.
TEXT_AREA and TEXT_GRID require at least the fixed 72-byte STX1 header; the
caller supplies the complete canonical STX1 body as one bounded span, while the
terminal remains the authority for its item and graph validation. All three
borrowed label, shortcut, and content spans must be nonwrapping, mutually
disjoint, and disjoint from the live session and TX staging; no borrowed
address from those source spans survives the call. Discovery audits the exact
152-byte outbound-payload, 192-byte TX-staging, and 352-byte
retained-transaction minima before accepting bit 9. A focused target-Forth
oracle locks the resulting 152-byte CONTROL payload and complete APT frame. No
generic MegaPad default advertises bit 9 implicitly; the explicit selected
Akashic `desktop-apt1` policy now does so with derived caller-owned capacities.

That above-transport work is now complete for the selected collection and
instrument families: generic Akashic snapshots account for canonical widget
bodies through their ordinary lifecycle, and the current product journey passes
end to end. The real applets remain regression witnesses and consumers rather
than sources of applet-owned protocol code.
Session configuration already chooses `max_payload` from the greater of the
CELL-row and retained client-to-terminal requirements, preventing an otherwise
valid retained policy from silently falling back during discovery. The real
largest collection must fit both that negotiated payload and the guest's
caller-supplied TX staging before the policy advertises bit 9. The selected
Akashic `desktop-apt1` product derives a 917,648-byte TX minimum from its full
CELL, collection, and `DATA_GRAPHICS` envelope; the 8 KiB focused Forth fixtures
are not a product capacity.

The early physical renderer deliberately exposes the product direction rather
than postponing visual judgment until Desktop acceptance: a clean deep-neutral
surface, restrained blue accent, proportional sans-serif control typography,
rounded menu and popup geometry, clear hover/pressed/selected/disabled states,
shortcuts, separators, and checked items. These are renderer-owned code-native
primitives and fonts, not bitmap fixtures and not a return to the text-only
CELL look. The visual system may be refined as real UIDL menus arrive, while
the semantic records remain renderer-neutral. Collection rasterization likewise
uses only root bounds, logical viewport geometry, item roles/state, semantic
order, and renderer-owned font metrics; it contains no Pad or Daybook geometry.
Later e-paper damage is derived from the completed raster, never from STX1
revisions or semantic rectangles.

Acceptance requires a complete visible Desk frame, a real Pad edit and visible
caret/state change, a real Daybook navigation or selection, the ordinary
Daybook-to-Pad shared-resource route, the normal Desk launcher overlay, and its
ordinary Sound Lab launch with the complete advertised instrument family. At
least one ordinary semantic control
from that composition must also be projected as a control, visibly rendered
through the selected rich renderer, and activated through normalized input
bound to its exact displayed revision. That revision becomes input-eligible
only after the complete composite containing the control crosses the selected
sink's documented completion boundary and is exactly acknowledged; the
resulting ordinary application state change must then be visible. CELL remains
complete fallback, but a frame whose
substantive Desk/editor/calendar pixels came only from CELL does not prove the
rich renderer. Wire bytes, accepted model state, an immutable composite, a
GLYPH_RUN-only screen, or one isolated glyph-run overlay do not complete the
checkpoint.

The current contract evolves in place; do not add a numbered successor,
parallel legacy path, Sound Lab fixture, applet-specific scene, or
renderer-reservation markup. The reference Pygame/Desktop journey above has
crossed the collection-control, ordinary shared-resource, foreground-overlay,
instrument, and selected display-sink gates. The current executable evidence is
Akashic `4b6a475` with MegaPad `29bdfd6`; the earlier `d24540e`/`c7045d6` run
remains historical menu-plus-residual evidence. Reset/resize and other
production cases, sustained cadence,
persistence, physical UART, and hardware-panel qualification remain separate
sequential work under the resource gate.
