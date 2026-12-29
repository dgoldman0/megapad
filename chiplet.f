\ SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
\ SPDX-License-Identifier: Apache-2.0
\ =====================================================================
\  chiplet.f -- KDOS system module for chiplets
\ =====================================================================
\
\  Two layers in one module (release plan Part 9a, decided 2026-11-11):
\
\  - The general chiplet words serve any chiplet and name none: the
\    ports, identity, lending, boot, stop, reset and doorbells of
\    docs/chiplet-link.md, lendable memory for each port, and the queue
\    pairs and offers of its section 8.
\  - Above them, managed data's words (docs/managed-data.md section 14):
\    MegaPad's side of the function of class 1, which LM1's collector
\    serves.  Its records, windows, handles, store logs, regions and
\    failure handling follow that document.  When LM1 fails, the module
\    stops it and, where the records show the shared heap sound, serves
\    the heap itself with MegaPad's never-free engine, the stand-in of
\    recovery's stage 1 (sections 11 and 13).
\
\  Load after KDOS in userland:  ENTER-USERLAND  REQUIRE chiplet.f
\
\  Locks: CHIP-LOCK (13) guards the port window's shared PORT_SEL and the
\  lend pool; OBJ-LOCK (14) guards managed data's handle table, owners,
\  shape registry, the stand-in's blocks and the function's state as one
\  core takes a failure's decision.  Neither is held across a wait, and a
\  core that holds OBJ-LOCK may take CHIP-LOCK, never the other way.
\
\  Waiting: a core waits for a chiplet with the loop of _CHIP-SLEEP.  It
\  reads MBOX_STATUS, at which the hosted simulator steps its chiplets,
\  acknowledges the port's doorbell, looks at its queues, and then sleeps
\  with IDLE-UNTIL until a signal or the next millisecond.  A doorbell that
\  arrives after the acknowledgement keeps the core's pending bit set, so
\  the sleep that follows ends at once and no signal is lost.

PROVIDED chiplet.f

\ =====================================================================
\  Status codes and settings
\ =====================================================================

-1001 CONSTANT CHIP-E-ABSENT     \ no chiplet on the port, or no such port
-1002 CONSTANT CHIP-E-TIMEOUT    \ the chiplet missed a deadline
-1003 CONSTANT CHIP-E-BROKEN     \ a queue the chiplet writes broke
-1004 CONSTANT CHIP-E-NOMEM      \ no lendable memory, or no free lent range
-1005 CONSTANT CHIP-E-REFUSED    \ the chiplet refused a request

13 CONSTANT CHIP-LOCK

\ The deadline MegaPad gives each request, in milliseconds.  The bounds
\ of managed-data.md section 16 are still to be measured.
VARIABLE CHIP-DEADLINE   100 CHIP-DEADLINE !

\ =====================================================================
\  The port window (docs/chiplet-link.md sections 1 and 2)
\ =====================================================================

0xFFFFFF0000000E00 CONSTANT _CHIP-WIN
0xFFFFFF0000000370 CONSTANT _CHIP-INFO       \ System Info CHIPLET_PORTS
0xFFFFFF0000000508 CONSTANT _MBOX-SEND
0xFFFFFF0000000509 CONSTANT _MBOX-STATUS
0xFFFFFF000000050A CONSTANT _MBOX-ACK

0x80 CONSTANT _P-CTRL        0x88 CONSTANT _P-STATUS
0x90 CONSTANT _P-FAULT-ADDR  0x98 CONSTANT _P-FAULT-INFO
0xA0 CONSTANT _P-RANGE-SEL   0xA8 CONSTANT _P-RANGE-BASE
0xB0 CONSTANT _P-RANGE-LIMIT 0xB8 CONSTANT _P-RANGE-RIGHTS
0xC8 CONSTANT _P-ID-INDEX    0xD0 CONSTANT _P-ID-DATA
0xD8 CONSTANT _P-BOOT-ADDR   0xE0 CONSTANT _P-BOOT-LEN
0xE8 CONSTANT _P-BOOT-ARG    0xF0 CONSTANT _P-WINDOW

1 CONSTANT _CTRL-ENABLE      2 CONSTANT _CTRL-RESET-HOLD
4 CONSTANT _CTRL-STOP-REQ    8 CONSTANT _CTRL-DOORBELL-EN
32 CONSTANT _CTRL-BORROW-EN
1 CONSTANT _ST-PRESENT       2 CONSTANT _ST-STOPPED
4 CONSTANT _ST-READY         8 CONSTANT _ST-BUSY
16 CONSTANT _ST-FAULT

1 CONSTANT CHIP-READ
3 CONSTANT CHIP-READ-WRITE

\ PORT_COUNT, which System Info repeats and which reads zero on a die
\ built without ports.
: CHIP-PORTS   ( -- n )   _CHIP-INFO @ 0xFF AND ;
: CHIP-RANGES  ( -- n )   _CHIP-INFO @ 16 RSHIFT 0xFF AND ;
\ The mailbox ID of a port: the first port's ID plus its number.
: CHIP-ID      ( port -- id )   _CHIP-INFO @ 8 RSHIFT 0xFF AND + ;

\ The selected port's registers.  PORT_SEL is shared by every core, so
\ the callers of these hold CHIP-LOCK.
: _CHIP-SEL  ( port -- )   _CHIP-WIN 8 + ! ;
: _CHIP@     ( offset port -- x )   _CHIP-SEL _CHIP-WIN + @ ;
: _CHIP!     ( x offset port -- )   _CHIP-SEL _CHIP-WIN + ! ;

: CHIP@  ( offset port -- x )   CHIP-LOCK LOCK _CHIP@ CHIP-LOCK UNLOCK ;
: CHIP!  ( x offset port -- )   CHIP-LOCK LOCK _CHIP! CHIP-LOCK UNLOCK ;

: CHIP-PRESENT?  ( port -- flag )
    DUP 0< OVER CHIP-PORTS < 0= OR IF DROP FALSE EXIT THEN
    _P-STATUS SWAP CHIP@ _ST-PRESENT AND 0<> ;

: CHIP-WINDOW@  ( port -- addr )
    DUP 0< OVER CHIP-PORTS < 0= OR IF DROP 0 EXIT THEN
    _P-WINDOW SWAP CHIP@ ;

\ One word of the chiplet's identity record, read over the sideband.
: CHIP-ID@  ( index port -- x )
    CHIP-LOCK LOCK
    TUCK _P-ID-INDEX SWAP _CHIP!
    _P-ID-DATA SWAP _CHIP@
    CHIP-LOCK UNLOCK ;

\ Install a lent range in one step from its staged base and limit; rights
\ of zero withdraw it.  The caller holds CHIP-LOCK.
: _CHIP-RANGE!  ( base limit rights slot port -- )
    >R  _P-RANGE-SEL R@ _CHIP!
    ROT _P-RANGE-BASE R@ _CHIP!
    SWAP _P-RANGE-LIMIT R@ _CHIP!
    _P-RANGE-RIGHTS R> _CHIP! ;

: CHIP-LEND  ( base limit rights slot port -- ior )
    DUP CHIP-PRESENT? 0= IF 2DROP 2DROP DROP CHIP-E-ABSENT EXIT THEN
    OVER CHIP-RANGES U< 0= IF 2DROP 2DROP DROP CHIP-E-NOMEM EXIT THEN
    CHIP-LOCK LOCK _CHIP-RANGE! CHIP-LOCK UNLOCK 0 ;

: CHIP-UNLEND  ( slot port -- )
    >R >R 0 0 0 R> R> CHIP-LOCK LOCK _CHIP-RANGE! CHIP-LOCK UNLOCK ;

\ Read and clear the refusal record.
: CHIP-FAULT@  ( port -- addr info )
    CHIP-LOCK LOCK
    _P-FAULT-ADDR OVER _CHIP@  _P-FAULT-INFO 2 PICK _CHIP@
    _ST-FAULT _P-STATUS 3 PICK _CHIP!
    ROT DROP
    CHIP-LOCK UNLOCK ;

\ Signal the port as this core, and take the port's signal to this core.
\ Reading MBOX_STATUS first lets the hosted simulator step its chiplets.
: CHIP-RING  ( port -- )   CHIP-ID _MBOX-SEND C! ;
: _CHIP-ACK  ( port -- )   _MBOX-STATUS C@ DROP  CHIP-ID _MBOX-ACK C! ;
\ Ring a core, as the mailbox lets one core signal another.
: _CHIP-RING-CORE  ( core -- )   _MBOX-SEND C! ;

\ =====================================================================
\  Deadlines and sleeping
\ =====================================================================

: CHIP-DEADLINE@  ( -- ms )   MS@ CHIP-DEADLINE @ + ;
: _CHIP-PAST?     ( deadline -- flag )   MS@ SWAP U> ;
\ Sleep until a signal or the next millisecond, never past DEADLINE.
: _CHIP-NAP  ( deadline -- )   MS@ 1+ MIN IDLE-UNTIL ;

\ =====================================================================
\  Private memory and the lend pool
\ =====================================================================
\
\  A port's lendable memory comes from external memory in chunks, each
\  lent to the port as one range: what MegaPad writes in chunks lent for
\  reading, what the chiplet writes in chunks lent for reading and
\  writing.  Each chunk belongs to an owner, a function or the port
\  itself, so the owner's memory goes back to KDOS whole.  An owner's
\  records are carved from its chunks; a chunk that fills is followed by
\  one twice the size of all before it.  A block, such as one of managed
\  data's heap blocks, is a chunk of its own, which can go back alone.
\  The port's lent ranges bound how many chunks a port holds at once.
\
\  One port holds the growing region instead, for what it lends for
\  reading and writing once it has asked for it (CHIP-REGION).  The region
\  lies at the top of external memory, is lent as one range, and grows
\  down by lowering KDOS's XMEM-LIMIT, so only memory bounds it.  KDOS's
\  allocator grows up from below, which leaves room for only one region
\  to grow in place, so only one port can hold it.  The port's read-write
\  chunks and blocks are then pieces of the region: a new piece takes a
\  gap a returned one left, or the region grows by it, and as pieces go
\  back the region shrinks to its lowest piece.  The region's range spans
\  its gaps, so a returned piece stays open to the chiplet until a piece
\  of the same port takes it again, zeroed, or the region shrinks past it.
\  What MegaPad lends for reading keeps its chunks, one range each.

\ Zeroed external memory of MegaPad's own, never lent.  KDOS's allocator
\ holds HEAP-LOCK while it changes its state, so any core may take memory
\ here and give it back with XMEM-FREE-BLOCK.
: _CHIP-PRIVATE  ( u -- addr ior )
    DUP >R XMEM-ALLOT? ?DUP IF R> DROP EXIT THEN
    DUP R> 0 FILL 0 ;

\ Private zeroed allocation that uses external memory when present (multicore
\ safe) and falls back to Bank 0 ALLOCATE when running without external memory.
: _CHIP-ALLOC  ( u -- addr ior )
    XMEM? IF _CHIP-PRIVATE EXIT THEN
    DUP >R ALLOCATE ?DUP IF R> DROP EXIT THEN
    DUP R> 0 FILL 0 ;
: _CHIP-FREE  ( addr u -- )
    XMEM? IF XMEM-FREE-BLOCK ELSE DROP FREE THEN ;

10 CELLS CONSTANT _CK
\ Chunk fields.
0 CONSTANT CK.USED   1 CONSTANT CK.PORT   2 CONSTANT CK.OWNER
3 CONSTANT CK.RIGHTS 4 CONSTANT CK.SLOT   5 CONSTANT CK.BASE
6 CONSTANT CK.LIMIT  7 CONSTANT CK.HERE   8 CONSTANT CK.RAW
9 CONSTANT CK.KIND                        \ 0 an arena, 1 a block

\ The chunk table: an entry for each range of each port at first, and
\ twice as many whenever the region's pieces fill it.  Its users hold
\ CHIP-LOCK.
VARIABLE _CHUNKS     0 _CHUNKS !
VARIABLE _CHUNK-CAP  0 _CHUNK-CAP !
: _CHUNK-N  ( -- n )   _CHUNK-CAP @ ;
: _CHUNK    ( i -- addr )   _CK * _CHUNKS @ + ;
: CK@  ( chunk field -- x )   CELLS + @ ;
: CK!  ( x chunk field -- )   CELLS + ! ;

: _CHUNKS-READY  ( -- ior )
    _CHUNKS @ IF 0 EXIT THEN
    CHIP-PORTS CHIP-RANGES * 1 MAX DUP _CK * _CHIP-PRIVATE ?DUP IF NIP NIP EXIT THEN
    _CHUNKS ! _CHUNK-CAP ! 0 ;

: _CHUNKS-GROW  ( -- ior )
    _CHUNK-CAP @ 2* DUP _CK * _CHIP-PRIVATE ?DUP IF NIP NIP EXIT THEN
    _CHUNKS @ OVER _CHUNK-CAP @ _CK * MOVE
    _CHUNKS @ _CHUNK-CAP @ _CK * XMEM-FREE-BLOCK
    _CHUNKS ! _CHUNK-CAP ! 0 ;

\ The growing region: the port that holds it, or -1; its range; and its
\ span [_RG-BASE, _RG-TOP), whose base is KDOS's XMEM-LIMIT.
VARIABLE _RG-PORT   -1 _RG-PORT !
VARIABLE _RG-SLOT   VARIABLE _RG-BASE   VARIABLE _RG-TOP

\ Each port's image slot while it boots, or -1.
CREATE _CHIP-IMAGE-SLOT  CHIP-PORTS 1 MAX CELLS ALLOT
_CHIP-IMAGE-SLOT CHIP-PORTS 1 MAX CELLS -1 FILL

: _SLOT-USED?  ( slot port -- flag )
    2DUP CELLS _CHIP-IMAGE-SLOT + @ = IF 2DROP TRUE EXIT THEN
    2DUP _RG-PORT @ = SWAP _RG-SLOT @ = AND IF 2DROP TRUE EXIT THEN
    _CHUNK-N 0 ?DO
        I _CHUNK DUP CK.USED CK@ IF
            DUP CK.PORT CK@ 2 PICK = SWAP CK.SLOT CK@ 3 PICK = AND IF
                2DROP TRUE UNLOOP EXIT
            THEN
        ELSE DROP THEN
    LOOP 2DROP FALSE ;

\ A lent range slot the port does not use, or -1.
: _FREE-SLOT  ( port -- slot )
    CHIP-RANGES 0 ?DO
        I OVER _SLOT-USED? 0= IF DROP I UNLOOP EXIT THEN
    LOOP DROP -1 ;

: _FREE-CHUNK  ( -- chunk | 0 )
    _CHUNK-N 0 ?DO
        I _CHUNK DUP CK.USED CK@ 0= IF UNLOOP EXIT THEN DROP
    LOOP 0 ;

\ The bytes the owner's arena chunks of these rights on the port hold.
: _OWNER-BYTES  ( rights owner port -- u )
    0 _CHUNK-N 0 ?DO
        I _CHUNK DUP CK.USED CK@ IF
            DUP CK.PORT CK@ 3 PICK = OVER CK.OWNER CK@ 5 PICK = AND
            OVER CK.RIGHTS CK@ 6 PICK = AND OVER CK.KIND CK@ 0= AND IF
                DUP CK.LIMIT CK@ SWAP CK.BASE CK@ - +
            ELSE DROP THEN
        ELSE DROP THEN
    LOOP NIP NIP NIP ;

VARIABLE _NEW-SIZE   VARIABLE _NEW-RIGHTS   VARIABLE _NEW-OWNER
VARIABLE _NEW-PORT   VARIABLE _NEW-KIND

\ ---- The growing region; its words' callers hold CHIP-LOCK ----

\ Whether CHUNK is a piece of the region.
: _RG-PIECE?  ( chunk -- flag )
    DUP CK.PORT CK@ _RG-PORT @ = SWAP CK.SLOT CK@ _RG-SLOT @ = AND ;

\ Whether [A, A+U) meets a piece of the region.
: _RG-MEETS?  ( a u -- flag )
    OVER + SWAP
    _CHUNK-N 0 ?DO
        I _CHUNK DUP CK.USED CK@ OVER _RG-PIECE? AND IF
            DUP CK.BASE CK@ 3 PICK U< SWAP CK.LIMIT CK@ 2 PICK U> AND IF
                2DROP TRUE UNLOOP EXIT
            THEN
        ELSE DROP THEN
    LOOP 2DROP FALSE ;

\ U bytes in a gap of the region, tried at its base and above each piece,
\ or 0.
: _RG-FIT  ( u -- addr | 0 )
    _RG-BASE @ OVER + _RG-TOP @ U> 0= IF
        _RG-BASE @ OVER _RG-MEETS? 0= IF DROP _RG-BASE @ EXIT THEN
    THEN
    _CHUNK-N 0 ?DO
        I _CHUNK DUP CK.USED CK@ OVER _RG-PIECE? AND IF
            CK.LIMIT CK@
            2DUP + _RG-TOP @ U> 0= IF
                2DUP SWAP _RG-MEETS? 0= IF NIP UNLOOP EXIT THEN
            THEN DROP
        ELSE DROP THEN
    LOOP DROP 0 ;

\ Lend the region as it now lies, in one step.
: _RG-LEND  ( -- )
    _RG-BASE @ _RG-TOP @ CHIP-READ-WRITE _RG-SLOT @ _RG-PORT @ _CHIP-RANGE! ;

\ Grow the region down by U bytes and lend it again: the new piece's
\ address, or 0 when KDOS's allocator has not U bytes to spare below it.
: _RG-GROW  ( u -- addr | 0 )
    _XMEM-ACQUIRE
    XMEM-LIMIT @ _RG-BASE @ <>  OVER XMEM-LIMIT @ XMEM-HERE @ - U>  OR IF
        _XMEM-RELEASE DROP 0 EXIT
    THEN
    XMEM-LIMIT @ SWAP - DUP XMEM-LIMIT !  _XMEM-RELEASE
    DUP _RG-BASE !  _RG-LEND ;

\ Once a piece has gone back: raise the region's base to its lowest piece,
\ giving the memory below back to KDOS, and withdraw the range of a
\ region that holds no piece.  The port keeps the region.
: _RG-SHRINK  ( -- )
    _RG-TOP @
    _CHUNK-N 0 ?DO
        I _CHUNK DUP CK.USED CK@ OVER _RG-PIECE? AND IF CK.BASE CK@ MIN ELSE DROP THEN
    LOOP
    DUP _RG-BASE @ = IF DROP EXIT THEN
    _XMEM-ACQUIRE DUP XMEM-LIMIT ! _XMEM-RELEASE
    DUP _RG-BASE !
    _RG-TOP @ = IF 0 0 0 _RG-SLOT @ _RG-PORT @ _CHIP-RANGE! ELSE _RG-LEND THEN ;

\ Place CHUNK, the one being made, in the region: in a gap, or where the
\ region grows by it.
: _RG-PLACE  ( chunk -- chunk ior )
    _NEW-SIZE @ _RG-FIT ?DUP 0= IF _NEW-SIZE @ _RG-GROW THEN
    ?DUP 0= IF DROP 0 CHIP-E-NOMEM EXIT THEN
    OVER CK.BASE CK!
    DUP CK.BASE CK@ OVER CK.RAW CK!
    _RG-SLOT @ OVER CK.SLOT CK!  0 ;

\ Give PORT the growing region for what it lends for reading and writing
\ from now on.  One port holds it, and keeps it; CHIP-E-NOMEM when another
\ port holds it or no range is free.
: CHIP-REGION  ( port -- ior )
    CHIP-LOCK LOCK
    _CHUNKS-READY ?DUP IF NIP CHIP-LOCK UNLOCK EXIT THEN
    _RG-PORT @ 0< 0= IF
        _RG-PORT @ = IF 0 ELSE CHIP-E-NOMEM THEN CHIP-LOCK UNLOCK EXIT
    THEN
    DUP _FREE-SLOT DUP 0< IF 2DROP CHIP-LOCK UNLOCK CHIP-E-NOMEM EXIT THEN
    _RG-SLOT !  _RG-PORT !
    _XMEM-ACQUIRE XMEM-LIMIT @ _XMEM-RELEASE DUP _RG-BASE ! _RG-TOP !
    CHIP-LOCK UNLOCK 0 ;

\ A new chunk of _NEW-SIZE bytes, 64-byte aligned, zeroed and lent: a
\ piece of the region for a port that holds it and rights to read and
\ write, otherwise memory of its own lent as one range.  The caller holds
\ CHIP-LOCK.
: _CHUNK-MAKE  ( -- chunk ior )
    _CHUNKS-READY ?DUP IF 0 SWAP EXIT THEN
    _FREE-CHUNK ?DUP 0= IF
        _CHUNKS-GROW ?DUP IF 0 SWAP EXIT THEN  _FREE-CHUNK
    THEN
    _NEW-RIGHTS @ CHIP-READ-WRITE = _NEW-PORT @ _RG-PORT @ = AND IF
        _RG-PLACE ?DUP IF EXIT THEN
    ELSE
        _NEW-PORT @ _FREE-SLOT DUP 0< IF 2DROP 0 CHIP-E-NOMEM EXIT THEN
        ( chunk slot )
        _NEW-SIZE @ 64 + XMEM-ALLOT? IF 2DROP DROP 0 CHIP-E-NOMEM EXIT THEN
        ( chunk slot raw )
        2 PICK CK.RAW CK!
        OVER CK.SLOT CK!
        DUP CK.RAW CK@ 63 + -64 AND OVER CK.BASE CK!
    THEN
    DUP CK.BASE CK@ _NEW-SIZE @ + OVER CK.LIMIT CK!
    DUP CK.BASE CK@ OVER CK.HERE CK!
    _NEW-PORT @ OVER CK.PORT CK!
    _NEW-OWNER @ OVER CK.OWNER CK!
    _NEW-RIGHTS @ OVER CK.RIGHTS CK!
    _NEW-KIND @ OVER CK.KIND CK!
    DUP CK.BASE CK@ _NEW-SIZE @ 0 FILL
    TRUE OVER CK.USED CK!
    DUP _RG-PIECE? 0= IF
        DUP CK.BASE CK@ OVER CK.LIMIT CK@ 2 PICK CK.RIGHTS CK@
        3 PICK CK.SLOT CK@ 4 PICK CK.PORT CK@ _CHIP-RANGE!
    THEN
    0 ;

\ A piece of the region goes back to the region; any other chunk is
\ withdrawn and goes back to KDOS.  The caller holds CHIP-LOCK.
: _CHUNK-DROP  ( chunk -- )
    DUP _RG-PIECE? IF _CK 0 FILL _RG-SHRINK EXIT THEN
    DUP CK.SLOT CK@ OVER CK.PORT CK@ >R >R 0 0 0 R> R> _CHIP-RANGE!
    DUP CK.RAW CK@ OVER CK.LIMIT CK@ 2 PICK CK.BASE CK@ - 64 + XMEM-FREE-BLOCK
    _CK 0 FILL ;

: _ROUND64  ( u -- u' )   63 + -64 AND ;

\ U bytes of zeroed lendable memory for OWNER on PORT, lent with RIGHTS.
\ The arguments go to the _NEW- variables only once CHIP-LOCK is held,
\ since every core lends through them.
: CHIP-LEND-ALLOT  ( u rights owner port -- addr ior )
    CHIP-LOCK LOCK
    _NEW-PORT ! _NEW-OWNER ! _NEW-RIGHTS ! _ROUND64 _NEW-SIZE !
    _CHUNKS-READY ?DUP IF CHIP-LOCK UNLOCK 0 SWAP EXIT THEN
    _CHUNK-N 0 ?DO
        I _CHUNK DUP CK.USED CK@ OVER CK.KIND CK@ 0= AND
        OVER CK.PORT CK@ _NEW-PORT @ = AND
        OVER CK.OWNER CK@ _NEW-OWNER @ = AND
        OVER CK.RIGHTS CK@ _NEW-RIGHTS @ = AND IF
            DUP CK.LIMIT CK@ OVER CK.HERE CK@ - _NEW-SIZE @ U< 0= IF
                DUP CK.HERE CK@ TUCK _NEW-SIZE @ + SWAP CK.HERE CK!
                CHIP-LOCK UNLOCK 0 UNLOOP EXIT
            THEN
        THEN DROP
    LOOP
    \ A new chunk, at least the request and twice the owner's chunks so far.
    _NEW-SIZE @  _NEW-RIGHTS @ _NEW-OWNER @ _NEW-PORT @ _OWNER-BYTES 2*  4096 MAX MAX
    _NEW-SIZE @ SWAP _NEW-SIZE !  ( asked )
    0 _NEW-KIND !
    _CHUNK-MAKE ?DUP IF NIP NIP CHIP-LOCK UNLOCK 0 SWAP EXIT THEN
    ( asked chunk )
    DUP CK.HERE CK@ ROT OVER + ROT CK.HERE CK!
    CHIP-LOCK UNLOCK 0 ;

\ A block of U bytes, a chunk of its own lent for reading and writing.
: CHIP-LEND-BLOCK  ( u owner port -- addr ior )
    CHIP-LOCK LOCK
    _NEW-PORT ! _NEW-OWNER ! _ROUND64 _NEW-SIZE !
    CHIP-READ-WRITE _NEW-RIGHTS !  1 _NEW-KIND !
    _CHUNK-MAKE ?DUP IF NIP CHIP-LOCK UNLOCK 0 SWAP EXIT THEN
    DUP CK.LIMIT CK@ OVER CK.HERE CK!
    CK.BASE CK@
    CHIP-LOCK UNLOCK 0 ;

\ Withdraw and free the block at ADDR.
: CHIP-UNLEND-BLOCK  ( addr port -- )
    CHIP-LOCK LOCK
    _CHUNK-N 0 ?DO
        I _CHUNK DUP CK.USED CK@ OVER CK.KIND CK@ 1 = AND
        OVER CK.PORT CK@ 3 PICK = AND OVER CK.BASE CK@ 4 PICK = AND IF
            _CHUNK-DROP
        ELSE DROP THEN
    LOOP 2DROP
    CHIP-LOCK UNLOCK ;

\ Withdraw and free every chunk OWNER holds on PORT.
: CHIP-UNLEND-OWNER  ( owner port -- )
    CHIP-LOCK LOCK
    _CHUNKS @ IF
        _CHUNK-N 0 ?DO
            I _CHUNK DUP CK.USED CK@ OVER CK.PORT CK@ 3 PICK = AND
            OVER CK.OWNER CK@ 4 PICK = AND IF _CHUNK-DROP ELSE DROP THEN
        LOOP
    THEN 2DROP
    CHIP-LOCK UNLOCK ;

\ The bytes OWNER holds lent on PORT, its blocks included.
: CHIP-LENT-BYTES  ( owner port -- u )
    CHIP-LOCK LOCK
    0 _CHUNK-N 0 ?DO
        I _CHUNK DUP CK.USED CK@ OVER CK.PORT CK@ 4 PICK = AND
        OVER CK.OWNER CK@ 5 PICK = AND IF
            DUP CK.LIMIT CK@ SWAP CK.BASE CK@ - +
        ELSE DROP THEN
    LOOP NIP NIP
    CHIP-LOCK UNLOCK ;

\ =====================================================================
\  Queues and queue pairs (docs/chiplet-link.md section 8)
\ =====================================================================
\
\  A pair as MegaPad keeps it, in its own memory:
\    the four parts' addresses, the two capacities, the core the chiplet
\    rings and the port; MegaPad's counts (TAIL of the queue to the
\    chiplet, HEAD of the queue from it) and the chiplet's as last read;
\    the tag of MegaPad's request in flight and its reply; the word that
\    serves the chiplet's requests ( entry pair -- ), one that takes a
\    reply MegaPad does not wait for ( pair -- ), and one that says, as a
\    request's deadline passes, whether its reply waits on MegaPad itself
\    ( pair -- flag ), so that the request waits on (section 8).

0 CONSTANT P.TO-RING     1 CONSTANT P.TO-HEAD    2 CONSTANT P.FROM-RING
3 CONSTANT P.FROM-HEAD   4 CONSTANT P.TO-CAP     5 CONSTANT P.FROM-CAP
6 CONSTANT P.NOTIFY      7 CONSTANT P.PORT       8 CONSTANT P.TAIL
9 CONSTANT P.HEAD-SEEN   10 CONSTANT P.HEAD      11 CONSTANT P.TAIL-SEEN
12 CONSTANT P.TAG        13 CONSTANT P.READY     14 CONSTANT P.HANDLER
15 CONSTANT P.DONE       16 CONSTANT P.PATIENT   17 CONSTANT P.ON-REPLY
18 CONSTANT P.REPLY
26 CELLS CONSTANT _PAIR-SIZE                     \ the reply's eight cells last

: P@  ( pair field -- x )   CELLS + @ ;
: P!  ( x pair field -- )   CELLS + ! ;
: P'  ( pair field -- addr )   CELLS + ;

\ An entry's words.
0 CONSTANT E.HEADER   1 CONSTANT E.TAG     2 CONSTANT E.IN-ADDR
3 CONSTANT E.IN-LEN   4 CONSTANT E.OUT-ADDR 5 CONSTANT E.OUT-LEN
6 CONSTANT E.ARG0     7 CONSTANT E.ARG1
64 CONSTANT _ENTRY
0x10000 CONSTANT _REPLY-BIT

: E@  ( entry field -- x )   CELLS + @ ;
: E!  ( x entry field -- )   CELLS + ! ;
: E-OP      ( entry -- op )   @ 0xFFFF AND ;
: E-STATUS  ( entry -- st )   @ 32 RSHIFT ;
: E-REPLY?  ( entry -- flag )   @ _REPLY-BIT AND 0<> ;

0 CONSTANT CHIP-OK       1 CONSTANT CHIP-UNSUPPORTED
2 CONSTANT CHIP-CANCELLED   3 CONSTANT CHIP-FAILED   4 CONSTANT CHIP-REFUSED
1 CONSTANT _OP-CANCEL    2 CONSTANT _OP-OFFER
3 CONSTANT _OP-LEND      4 CONSTANT _OP-ASK

\ Per-core scratch entries: one each for taking, replying and asking.
CREATE _CHIP-SCRATCH  NCORES 3 * _ENTRY * ALLOT
: _TAKE-BUF   ( -- entry )   COREID 3 * _ENTRY * _CHIP-SCRATCH + ;
: _SEND-BUF   ( -- entry )   _TAKE-BUF _ENTRY + ;
: _ASK-BUF    ( -- entry )   _TAKE-BUF _ENTRY 2* + ;
: _ENTRY-CLEAR  ( entry -- )   _ENTRY 0 FILL ;

\ One part of PAIR: U bytes lent with RIGHTS for OWNER on the pair's port.
: _PAIR-LEND  ( pair u rights owner -- pair addr ior )
    3 PICK P.PORT P@ CHIP-LEND-ALLOT ;

\ A pair whose part could not be lent goes back; its lent parts stay the
\ owner's until the owner's memory goes back.
: _PAIR-UNMAKE  ( pair addr ior -- 0 ior )
    NIP SWAP _PAIR-SIZE XMEM-FREE-BLOCK 0 SWAP ;

\ A pair for OWNER on PORT whose queues hold TO and FROM entries, and
\ whose entries the chiplet signals to core NOTIFY.  The arguments go into
\ the pair as soon as it exists, and OWNER waits on the return stack, so
\ several cores, or tasks of one core, make pairs at once.
: CHIP-PAIR-MAKE  ( to from notify owner port -- pair ior )
    _PAIR-SIZE _CHIP-PRIVATE ?DUP IF >R 2DROP 2DROP 2DROP R> 0 SWAP EXIT THEN
    TUCK P.PORT P!  SWAP >R
    TUCK P.NOTIFY P!  TUCK P.FROM-CAP P!  TUCK P.TO-CAP P!
    DUP P.TO-CAP P@ 1+ _ENTRY * CHIP-READ R@ _PAIR-LEND
    ?DUP IF _PAIR-UNMAKE R> DROP EXIT THEN OVER P.TO-RING P!
    _ENTRY CHIP-READ-WRITE R@ _PAIR-LEND
    ?DUP IF _PAIR-UNMAKE R> DROP EXIT THEN OVER P.TO-HEAD P!
    DUP P.FROM-CAP P@ 1+ _ENTRY * CHIP-READ-WRITE R@ _PAIR-LEND
    ?DUP IF _PAIR-UNMAKE R> DROP EXIT THEN OVER P.FROM-RING P!
    _ENTRY CHIP-READ R@ _PAIR-LEND
    ?DUP IF _PAIR-UNMAKE R> DROP EXIT THEN OVER P.FROM-HEAD P!
    R> DROP 0 ;

\ The six-word record that names the pair to the chiplet.
: CHIP-PAIR-RECORD!  ( pair addr -- )
    >R
    DUP P.TO-RING P@ R@ !
    DUP P.TO-HEAD P@ R@ 8 + !
    DUP P.FROM-RING P@ R@ 16 + !
    DUP P.FROM-HEAD P@ R@ 24 + !
    DUP P.TO-CAP P@ OVER P.FROM-CAP P@ 32 LSHIFT OR R@ 32 + !
    P.NOTIFY P@ R> 40 + ! ;

\ Put ENTRY on the queue to the chiplet: 0 put, 1 full, or CHIP-E-BROKEN
\ when the chiplet's HEAD moved backwards or past MegaPad's TAIL.
: _PAIR-PUT  ( entry pair -- n )
    DUP P.TAIL P@ OVER P.HEAD-SEEN P@ - OVER P.TO-CAP P@ U< 0= IF
        DUP P.TO-HEAD P@ @
        DUP 2 PICK P.HEAD-SEEN P@ U< OVER 3 PICK P.TAIL P@ U> OR IF
            DROP 2DROP CHIP-E-BROKEN EXIT
        THEN
        OVER P.HEAD-SEEN P!
        DUP P.TAIL P@ OVER P.HEAD-SEEN P@ - OVER P.TO-CAP P@ U< 0= IF
            2DROP 1 EXIT
        THEN
    THEN
    \ The entry, then TAIL, then the doorbell.
    DUP P.TAIL P@ OVER P.TO-CAP P@ 1- AND 1+ _ENTRY * OVER P.TO-RING P@ +
    ROT SWAP _ENTRY MOVE
    DUP P.TAIL P@ 1+ OVER P.TAIL P!
    DUP P.TAIL P@ OVER P.TO-RING P@ !
    P.PORT P@ CHIP-RING 0 ;

\ Take the next entry from the chiplet into BUF: true when there was one.
: _PAIR-TAKE  ( buf pair -- flag ior )
    DUP P.FROM-RING P@ @
    DUP 2 PICK P.TAIL-SEEN P@ U<
    OVER 3 PICK P.HEAD P@ - 3 PICK P.FROM-CAP P@ U> OR IF
        DROP 2DROP FALSE CHIP-E-BROKEN EXIT
    THEN
    OVER P.TAIL-SEEN P!
    DUP P.HEAD P@ OVER P.TAIL-SEEN P@ = IF 2DROP FALSE 0 EXIT THEN
    DUP P.HEAD P@ OVER P.FROM-CAP P@ 1- AND 1+ _ENTRY * OVER P.FROM-RING P@ +
    ROT _ENTRY MOVE
    DUP P.HEAD P@ 1+ OVER P.HEAD P!
    DUP P.HEAD P@ SWAP P.FROM-HEAD P@ !
    TRUE 0 ;

\ Begin a reply to REQUEST, with STATUS, in this core's send entry.
: CHIP-REPLY-BEGIN  ( status request -- entry )
    _SEND-BUF _ENTRY-CLEAR
    DUP E-OP _REPLY-BIT OR ROT 32 LSHIFT OR _SEND-BUF !
    E.TAG E@ _SEND-BUF E.TAG E!  _SEND-BUF ;

\ Put ENTRY on PAIR, waiting for room until the deadline.
: CHIP-PUT  ( entry pair -- ior )
    CHIP-DEADLINE@ >R
    BEGIN
        2DUP _PAIR-PUT DUP 1 =
    WHILE
        DROP R@ _CHIP-PAST? IF 2DROP R> DROP CHIP-E-TIMEOUT EXIT THEN
        DUP P.PORT P@ _CHIP-ACK  R@ _CHIP-NAP
    REPEAT
    NIP NIP R> DROP ;

: CHIP-REPLY  ( status request pair -- ior )   >R CHIP-REPLY-BEGIN R> CHIP-PUT ;

\ A broken queue (3), or a chiplet that missed a deadline (5), ends the
\ port's service: the functions on the port hear of it first, and may stop
\ the chiplet before the port is held in reset (CHIP-PORT-FAILED, below).
DEFER _CHIP-FAILED   ( cause port -- )
: _CHIP-FAILED-NONE  ( cause port -- )   2DROP ;
' _CHIP-FAILED-NONE IS _CHIP-FAILED

\ Take every entry waiting on PAIR: the reply MegaPad waits for, replies to
\ requests it gave up on, and the chiplet's own requests.
: CHIP-PAIR-SERVE  ( pair -- ior )
    BEGIN
        _TAKE-BUF OVER _PAIR-TAKE ?DUP IF NIP NIP EXIT THEN
    WHILE
        _TAKE-BUF E-REPLY? IF
            DUP P.ON-REPLY P@ ?DUP IF
                _TAKE-BUF 2 PICK ROT EXECUTE
            ELSE
                _TAKE-BUF E.TAG E@ OVER P.TAG P@ = OVER P.READY P@ 0= AND IF
                    _TAKE-BUF OVER P.REPLY P' _ENTRY MOVE
                    TRUE OVER P.READY P!
                    DUP P.DONE P@ ?DUP IF OVER SWAP EXECUTE THEN
                THEN
            THEN
        ELSE
            _TAKE-BUF E-OP _OP-CANCEL <> IF
                DUP P.HANDLER P@ ?DUP IF
                    _TAKE-BUF 2 PICK ROT EXECUTE
                ELSE
                    CHIP-UNSUPPORTED _TAKE-BUF 2 PICK CHIP-REPLY DROP
                THEN
            THEN
        THEN
    REPEAT DROP 0 ;

\ =====================================================================
\  Ranges a chiplet lends to MegaPad (docs/chiplet-link.md section 8)
\ =====================================================================

8 CELLS CONSTANT _LR
0 CONSTANT LR.USED    1 CONSTANT LR.PORT    2 CONSTANT LR.CLASS
3 CONSTANT LR.BASE    4 CONSTANT LR.LEN     5 CONSTANT LR.RIGHTS
6 CONSTANT LR.SEQ

VARIABLE _LENTS       0 _LENTS !
VARIABLE _LENT-CAP    0 _LENT-CAP !
VARIABLE _LENT-SEQ    0 _LENT-SEQ !
VARIABLE _LR-BASE     VARIABLE _LR-LEN     VARIABLE _LR-RIGHTS
VARIABLE _LR-CLASS    VARIABLE _LR-PORT    VARIABLE _LR-BEST

: _LENT  ( i -- addr )   _LR * _LENTS @ + ;
: LR@    ( entry field -- x )   CELLS + @ ;
: LR!    ( x entry field -- )   CELLS + ! ;

: _LENTS-READY  ( -- ior )
    _LENTS @ IF 0 EXIT THEN
    16 DUP _LR * _CHIP-ALLOC ?DUP IF NIP NIP EXIT THEN
    _LENTS ! _LENT-CAP ! 0 ;

: _LENTS-GROW  ( -- ior )
    _LENT-CAP @ 2* DUP _LR * _CHIP-ALLOC ?DUP IF NIP NIP EXIT THEN
    _LENTS @ OVER _LENT-CAP @ _LR * MOVE
    _LENTS @ _LENT-CAP @ _LR * _CHIP-FREE
    _LENTS ! _LENT-CAP ! 0 ;

: _CHIP-LEND-CLEAR-PORT  ( port -- )
    CHIP-LOCK LOCK
    _LENTS @ IF
        _LENT-CAP @ 0 ?DO
            I _LENT DUP LR.USED LR@ IF
                DUP LR.PORT LR@ 2 PICK = IF _LR 0 FILL ELSE DROP THEN
            ELSE DROP THEN
        LOOP
    THEN DROP
    CHIP-LOCK UNLOCK ;

: _CHIP-LEND-FIND  ( -- ent | 0 )
    _LENT-CAP @ 0 ?DO
        I _LENT DUP LR.USED LR@ IF
            DUP LR.PORT LR@ _LR-PORT @ =
            OVER LR.CLASS LR@ _LR-CLASS @ = AND
            OVER LR.BASE LR@ _LR-BASE @ = AND IF UNLOOP EXIT THEN
        THEN DROP
    LOOP 0 ;

: _CHIP-LEND-FREE  ( -- ent | 0 )
    _LENT-CAP @ 0 ?DO
        I _LENT DUP LR.USED LR@ 0= IF UNLOOP EXIT THEN DROP
    LOOP 0 ;

: _CHIP-LEND-APPLY  ( entry port -- status )
    CHIP-LOCK LOCK
    _LR-PORT !
    DUP E.IN-ADDR E@ _LR-BASE !
    DUP E.IN-LEN  E@ _LR-LEN  !
    E.ARG0 E@ DUP 3 AND _LR-RIGHTS !  32 RSHIFT _LR-CLASS !
    _LR-CLASS @ 0= IF CHIP-LOCK UNLOCK CHIP-REFUSED EXIT THEN
    _LR-RIGHTS @ 0= IF
        _LENTS @ IF _CHIP-LEND-FIND ELSE 0 THEN
        ?DUP IF _LR 0 FILL CHIP-OK ELSE CHIP-REFUSED THEN
        CHIP-LOCK UNLOCK EXIT
    THEN
    _LR-BASE @ 63 AND 0<>
    _LR-LEN @ 0= OR
    _LR-LEN @ 63 AND 0<> OR
    _LR-BASE @ _LR-LEN @ + _LR-BASE @ U< OR IF
        CHIP-LOCK UNLOCK CHIP-REFUSED EXIT
    THEN
    _LENTS-READY IF CHIP-LOCK UNLOCK CHIP-REFUSED EXIT THEN
    _CHIP-LEND-FIND ?DUP 0= IF
        _CHIP-LEND-FREE ?DUP 0= IF
            _LENTS-GROW IF CHIP-LOCK UNLOCK CHIP-REFUSED EXIT THEN
            _CHIP-LEND-FREE
        THEN
    THEN
    TRUE OVER LR.USED LR!
    _LR-PORT @ OVER LR.PORT LR!
    _LR-CLASS @ OVER LR.CLASS LR!
    _LR-BASE @ OVER LR.BASE LR!
    _LR-LEN @ OVER LR.LEN LR!
    _LR-RIGHTS @ OVER LR.RIGHTS LR!
    _LENT-SEQ @ 1+ DUP _LENT-SEQ ! SWAP LR.SEQ LR!
    CHIP-LOCK UNLOCK CHIP-OK ;

: _CHIP-HANDLE-LEND  ( entry pair -- )
    OVER OVER P.PORT P@ _CHIP-LEND-APPLY -ROT CHIP-REPLY DROP ;

: CHIP-LEND-RANGE@  ( class port -- base len flag )
    CHIP-LOCK LOCK
    _LR-PORT ! _LR-CLASS !  0 _LR-BEST !
    _LENTS @ IF
        _LENT-CAP @ 0 ?DO
            I _LENT DUP LR.USED LR@ IF
                DUP LR.PORT LR@ _LR-PORT @ =
                OVER LR.CLASS LR@ _LR-CLASS @ = AND IF
                    _LR-BEST @ DUP 0= IF DROP DUP _LR-BEST !
                    ELSE LR.SEQ LR@ OVER LR.SEQ LR@ U< IF DUP _LR-BEST ! THEN THEN
                THEN
            THEN DROP
        LOOP
    THEN
    _LR-BEST @ ?DUP IF
        DUP LR.BASE LR@ SWAP LR.LEN LR@ TRUE
    ELSE
        0 0 FALSE
    THEN
    CHIP-LOCK UNLOCK ;

: CHIP-LEND-CHECK?  ( addr len class port -- flag )
    CHIP-LOCK LOCK
    _LR-PORT ! _LR-CLASS ! _LR-LEN ! _LR-BASE !
    _LR-BASE @ 63 AND 0<> _LR-LEN @ 0= OR
    _LR-BASE @ _LR-LEN @ + _LR-BASE @ U< OR
    _LENTS @ 0= OR IF CHIP-LOCK UNLOCK FALSE EXIT THEN
    _LENT-CAP @ 0 ?DO
        I _LENT DUP LR.USED LR@ IF
            DUP LR.PORT LR@ _LR-PORT @ =
            OVER LR.CLASS LR@ _LR-CLASS @ = AND
            OVER LR.RIGHTS LR@ 2 AND 0<> AND IF
                DUP LR.BASE LR@ _LR-BASE @ SWAP U< 0= IF
                    _LR-BASE @ OVER LR.BASE LR@ -
                    OVER LR.LEN LR@ OVER U< 0= IF
                        SWAP LR.LEN LR@ SWAP - _LR-LEN @ U< 0= IF
                            CHIP-LOCK UNLOCK TRUE UNLOOP EXIT
                        THEN
                    ELSE 2DROP THEN
                ELSE DROP THEN
            ELSE DROP THEN
        ELSE DROP THEN
    LOOP
    CHIP-LOCK UNLOCK FALSE ;

\ =====================================================================
\  Ports in use: their control queues, boot and reset
\ =====================================================================
\
\  Each port MegaPad boots has a control block, CHIPCTRL, lent for
\  reading, naming the control queues' pair, whose doorbells reach the
\  core that booted the port.  That core serves the control queues and
\  the pairs the port's functions are granted.

0 CONSTANT PS.BOOTED   1 CONSTANT PS.CONTROL   2 CONSTANT PS.PAIR
3 CONSTANT PS.SERVED   4 CONSTANT PS.DOWN
5 CELLS CONSTANT _PS
CREATE _CHIP-PORT-STATE  CHIP-PORTS 1 MAX _PS * ALLOT
_CHIP-PORT-STATE CHIP-PORTS 1 MAX _PS * 0 FILL
: PS'  ( port field -- addr )   CELLS SWAP _PS * + _CHIP-PORT-STATE + ;

\ Hold the chiplet in reset: RESET_HOLD alone, which closes the port.
: _CHIP-HOLD  ( port -- )
    _CTRL-RESET-HOLD _P-CTRL ROT CHIP!  ;

\ Whether the port is booted and not held down since.
: CHIP-UP?  ( port -- flag )   DUP PS.BOOTED PS' @ SWAP PS.DOWN PS' @ 0= AND ;

\ Multi-subscriber hooks for port failure and reset, chained alongside
\ the single-target _CHIP-FAILED, _CHIP-BEFORE-RESET and _CHIP-RESET-HOOK
\ DEFERs that managed data uses.
VARIABLE _CHIP-FAILED-HOOKS   0 _CHIP-FAILED-HOOKS !
VARIABLE _CHIP-BEFORE-HOOKS   0 _CHIP-BEFORE-HOOKS !
VARIABLE _CHIP-AFTER-HOOKS    0 _CHIP-AFTER-HOOKS !

: _CHIP-ADD-HOOK  ( xt list-var -- )
    HERE OVER @ , ROT , SWAP ! ;
: _CHIP-RUN-HOOK1  ( port list-var -- )
    @ BEGIN DUP WHILE
        2DUP 8 + @ EXECUTE @
    REPEAT 2DROP ;
: _CHIP-RUN-HOOK2  ( cause port list-var -- )
    @ BEGIN DUP WHILE
        2 PICK 2 PICK 2 PICK 8 + @ EXECUTE @
    REPEAT DROP 2DROP ;

\ The port's service ended by CAUSE: its functions hear of it, then the
\ port is held in reset whatever they did, as chiplet-link.md section 8
\ answers a broken queue or a cancel that goes unanswered, and then they
\ hear of the reset, as after CHIP-RESET.
DEFER _CHIP-RESET-HOOK     ( port -- )
: CHIP-PORT-FAILED  ( cause port -- )
    2DUP _CHIP-FAILED
    2DUP _CHIP-FAILED-HOOKS _CHIP-RUN-HOOK2
    NIP
    DUP _CHIP-HOLD  TRUE OVER PS.DOWN PS' !
    DUP _CHIP-LEND-CLEAR-PORT
    DUP _CHIP-RESET-HOOK
    _CHIP-AFTER-HOOKS _CHIP-RUN-HOOK1 ;

0x4C52544350494843 CONSTANT _CHIPCTRL     \ ASCII CHIPCTRL

\ Words that serve a function's OFFER, by class: ( entry pair -- ).
VARIABLE _CHIP-CLASSES   0 _CHIP-CLASSES !
: CHIP-CLASS!  ( xt class -- )
    HERE _CHIP-CLASSES @ , SWAP , SWAP , _CHIP-CLASSES ! ;
: _CHIP-CLASS-XT  ( class -- xt | 0 )
    _CHIP-CLASSES @
    BEGIN DUP WHILE
        DUP 8 + @ 2 PICK = IF NIP 16 + @ EXIT THEN @
    REPEAT NIP ;

\ Words that serve a chiplet's ASK for a MegaPad-provided function, by class.
VARIABLE _CHIP-ASKS   0 _CHIP-ASKS !
: CHIP-ASK!  ( xt class -- )
    HERE _CHIP-ASKS @ , SWAP , SWAP , _CHIP-ASKS ! ;
: _CHIP-ASK-XT  ( class -- xt | 0 )
    _CHIP-ASKS @
    BEGIN DUP WHILE
        DUP 8 + @ 2 PICK = IF NIP 16 + @ EXIT THEN @
    REPEAT NIP ;

\ The control queues' requests: OFFER, LEND and ASK.
: _CHIP-CONTROL-REQUEST  ( entry pair -- )
    OVER E-OP
    DUP _OP-OFFER = IF
        DROP OVER E.ARG0 E@ 0xFFFFFFFF AND _CHIP-CLASS-XT ?DUP IF EXECUTE EXIT THEN
        CHIP-REFUSED -ROT CHIP-REPLY DROP EXIT
    THEN
    DUP _OP-LEND = IF
        DROP _CHIP-HANDLE-LEND EXIT
    THEN
    _OP-ASK = IF
        OVER E.ARG0 E@ 0xFFFFFFFF AND _CHIP-ASK-XT ?DUP IF EXECUTE EXIT THEN
        CHIP-REFUSED -ROT CHIP-REPLY DROP EXIT
    THEN
    CHIP-UNSUPPORTED -ROT CHIP-REPLY DROP ;

\ A pair the core it names serves along with the port's control queues.
: CHIP-SERVE-PAIR  ( pair -- ior )
    16 _CHIP-PRIVATE ?DUP IF NIP NIP EXIT THEN
    TUCK 8 + !
    DUP 8 + @ P.PORT P@ PS.SERVED PS' DUP @ 2 PICK ! !
    0 ;
: CHIP-UNSERVE-PAIR  ( pair -- )
    DUP P.PORT P@ PS.SERVED PS'
    BEGIN DUP @ WHILE
        DUP @ 8 + @ 2 PICK = IF
            DUP @ DUP @ ROT ! 16 XMEM-FREE-BLOCK DROP EXIT
        THEN @
    REPEAT 2DROP ;

\ Serve what waits for this core on every port it serves.  A failure, in
\ a pair's handler or found in a queue, holds the port down and may end
\ its functions and free their pairs, so the walk of the port's pairs
\ stops once the port is down.
: _CHIP-SERVICE  ( -- )
    CHIP-PORTS 0 ?DO
        I CHIP-UP? IF
            I _CHIP-ACK
            I PS.PAIR PS' @ DUP P.NOTIFY P@ COREID = IF
                CHIP-PAIR-SERVE IF 3 I CHIP-PORT-FAILED THEN
            ELSE DROP THEN
            I PS.DOWN PS' @ IF 0 ELSE I PS.SERVED PS' @ THEN
            BEGIN DUP WHILE
                DUP 8 + @ DUP P.NOTIFY P@ COREID = IF
                    CHIP-PAIR-SERVE IF 3 I CHIP-PORT-FAILED DROP 0
                    ELSE I PS.DOWN PS' @ IF DROP 0 ELSE @ THEN THEN
                ELSE DROP @ THEN
            REPEAT DROP
        THEN
    LOOP ;

\ Serve the port until DEADLINE, for a caller that waits for something
\ the port's functions do.
: CHIP-SERVE  ( deadline port -- )
    BEGIN OVER _CHIP-PAST? 0= WHILE
        _CHIP-SERVICE OVER _CHIP-NAP
    REPEAT 2DROP ;

: CHIP-DOWN?  ( port -- flag )   PS.DOWN PS' @ ;

\ Hold the chiplet in reset.  The port's functions hear of it before the
\ reset, so that one whose records outlive the chiplet can ask it to stop
\ first (chiplet-link.md section 8), and after it, so that what they lent
\ goes back once nothing uses it.
DEFER _CHIP-BEFORE-RESET   ( port -- )
: _CHIP-RESET-NONE  ( port -- )   DROP ;
' _CHIP-RESET-NONE IS _CHIP-BEFORE-RESET
' _CHIP-RESET-NONE IS _CHIP-RESET-HOOK
: CHIP-RESET  ( port -- )
    DUP _CHIP-BEFORE-RESET
    DUP _CHIP-BEFORE-HOOKS _CHIP-RUN-HOOK1
    DUP _CHIP-HOLD  TRUE OVER PS.DOWN PS' !
    DUP _CHIP-LEND-CLEAR-PORT
    DUP _CHIP-RESET-HOOK
    _CHIP-AFTER-HOOKS _CHIP-RUN-HOOK1 ;

\ Ask the chiplet to stop, and wait until it has or the deadline passes.
: CHIP-STOP  ( port -- ior )
    _P-CTRL OVER CHIP@ _CTRL-STOP-REQ OR _P-CTRL 2 PICK CHIP!
    CHIP-DEADLINE@
    BEGIN
        _P-STATUS 2 PICK CHIP@ _ST-STOPPED AND IF 2DROP 0 EXIT THEN
        DUP _CHIP-PAST? IF 2DROP CHIP-E-TIMEOUT EXIT THEN
        DUP _CHIP-NAP
    AGAIN ;

\ Wait for the port's signal, then acknowledge it.  IPI-PENDING reads the
\ whole pending mask, where MBOX_STATUS shows IDs 0 to 7 and misses every
\ port of the standard die, whose sixteen cores take IDs 0 to 15.
: CHIP-WAIT  ( port -- )
    BEGIN
        IPI-PENDING OVER CHIP-ID 1 SWAP LSHIFT AND 0=
    WHILE 0 IDLE-UNTIL REPEAT
    _CHIP-ACK ;

\ Bring the chiplet up as docs/chiplet-link.md section 6 orders it: the
\ control block written and lent, the image lent read-only, BOOT_ADDR,
\ BOOT_LEN and BOOT_ARG named, and the chiplet released, then READY.
\ The image's range is withdrawn once the chiplet is up.  A chiplet that
\ runs is reset as CHIP-RESET resets it, so its functions hear of it.
VARIABLE _BOOT-PORT
: _BOOT-FAIL  ( ior -- ior )   _BOOT-PORT @ _CHIP-HOLD ;
: CHIP-BOOT  ( addr len port -- ior )
    DUP CHIP-PRESENT? 0= IF DROP 2DROP CHIP-E-ABSENT EXIT THEN
    DUP _BOOT-PORT !
    DUP CHIP-UP? IF CHIP-RESET ELSE _CHIP-HOLD THEN
    _BOOT-PORT @ PS.BOOTED PS' @ 0= IF
        8 8 COREID 0 _BOOT-PORT @ CHIP-PAIR-MAKE ?DUP IF NIP NIP NIP EXIT THEN
        ['] _CHIP-CONTROL-REQUEST OVER P.HANDLER P!
        _BOOT-PORT @ PS.PAIR PS' !
        64 CHIP-READ 0 _BOOT-PORT @ CHIP-LEND-ALLOT ?DUP IF NIP NIP NIP EXIT THEN
        _CHIPCTRL OVER !  1 OVER 8 + !
        _BOOT-PORT @ PS.PAIR PS' @ OVER 16 + CHIP-PAIR-RECORD!
        _BOOT-PORT @ PS.CONTROL PS' !
        TRUE _BOOT-PORT @ PS.BOOTED PS' !
    THEN
    \ The control queues start empty at each boot.
    _BOOT-PORT @ PS.PAIR PS' @ >R
    0 R@ P.TAIL P!  0 R@ P.HEAD-SEEN P!  0 R@ P.HEAD P!  0 R@ P.TAIL-SEEN P!
    R@ P.TO-RING P@ R@ P.TO-CAP P@ 1+ _ENTRY * 0 FILL
    0 R@ P.TO-HEAD P@ !  0 R@ P.FROM-RING P@ !  0 R@ P.FROM-HEAD P@ !
    R> DROP
    ( addr len )
    DUP IF
        CHIP-LOCK LOCK _BOOT-PORT @ _FREE-SLOT CHIP-LOCK UNLOCK
        DUP 0< IF DROP 2DROP CHIP-E-NOMEM _BOOT-FAIL EXIT THEN
        DUP _BOOT-PORT @ CELLS _CHIP-IMAGE-SLOT + !
        >R 2DUP OVER + CHIP-READ R> _BOOT-PORT @ CHIP-LEND ?DUP IF NIP NIP _BOOT-FAIL EXIT THEN
    THEN
    _P-BOOT-LEN _BOOT-PORT @ CHIP!  _P-BOOT-ADDR _BOOT-PORT @ CHIP!
    _BOOT-PORT @ PS.CONTROL PS' @ _P-BOOT-ARG _BOOT-PORT @ CHIP!
    FALSE _BOOT-PORT @ PS.DOWN PS' !
    _CTRL-ENABLE _CTRL-DOORBELL-EN OR _CTRL-BORROW-EN OR _P-CTRL _BOOT-PORT @ CHIP!
    CHIP-DEADLINE@
    BEGIN
        _P-STATUS _BOOT-PORT @ CHIP@ _ST-READY AND 0=
    WHILE
        DUP _CHIP-PAST? IF DROP CHIP-E-TIMEOUT _BOOT-FAIL EXIT THEN
        DUP _CHIP-NAP
    REPEAT DROP
    _BOOT-PORT @ CELLS _CHIP-IMAGE-SLOT + @ DUP 0< 0= IF
        _BOOT-PORT @ CHIP-UNLEND  -1 _BOOT-PORT @ CELLS _CHIP-IMAGE-SLOT + !
    ELSE DROP THEN
    0 ;

\ =====================================================================
\  Requests
\ =====================================================================

\ Whether the reply PAIR waits for waits on MegaPad itself, by the word
\ the pair's function named; a pair with none never does.
: _CHIP-PATIENT?  ( pair -- flag )
    DUP P.PATIENT P@ ?DUP IF EXECUTE ELSE DROP FALSE THEN ;

\ Wait until PAIR holds the reply MegaPad waits for, serving the port
\ meanwhile: true when it came before DEADLINE.  A deadline that passes
\ while the reply waits on MegaPad itself starts again, so that only the
\ chiplet's own delay counts against it.
: _CHIP-AWAIT  ( deadline pair -- flag ior )
    BEGIN
        DUP P.PORT P@ CHIP-DOWN? IF 2DROP FALSE CHIP-E-ABSENT EXIT THEN
        _CHIP-SERVICE
        DUP P.PORT P@ _CHIP-ACK
        DUP CHIP-PAIR-SERVE ?DUP IF NIP NIP FALSE SWAP EXIT THEN
        DUP P.READY P@ IF 2DROP TRUE 0 EXIT THEN
        OVER _CHIP-PAST? IF
            DUP _CHIP-PATIENT? 0= IF 2DROP FALSE 0 EXIT THEN
            NIP CHIP-DEADLINE@ SWAP
        THEN
        OVER _CHIP-NAP
    AGAIN ;

\ A wait for a reply that ended in IOR: a queue of the pair that broke
\ ends the port's service.
: _CHIP-AWAIT-FAILED  ( pair flag ior -- ior )
    NIP DUP CHIP-E-BROKEN = IF 3 ROT P.PORT P@ CHIP-PORT-FAILED ELSE NIP THEN ;

\ Send ENTRY as a request on PAIR and wait for its reply, which lands in
\ the pair's reply entry.  A request that misses its deadline is
\ cancelled, and when the cancel goes unanswered too the port's service
\ ends: its functions hear of it and the port is reset.  The deadline
\ counts only the chiplet's own delay (_CHIP-AWAIT).
: CHIP-REQUEST  ( entry pair -- ior )
    DUP P.TAG P@ 1+ OVER P.TAG P!  FALSE OVER P.READY P!
    DUP P.TAG P@ 2 PICK E.TAG E!
    TUCK CHIP-PUT ?DUP IF NIP EXIT THEN
    CHIP-DEADLINE@ OVER _CHIP-AWAIT ?DUP IF _CHIP-AWAIT-FAILED EXIT THEN
    IF DROP 0 EXIT THEN
    \ The cancel's one answer is the request's reply.
    _SEND-BUF _ENTRY-CLEAR  _OP-CANCEL _SEND-BUF !
    DUP P.TAG P@ _SEND-BUF E.TAG E!
    _SEND-BUF OVER CHIP-PUT ?DUP IF NIP EXIT THEN
    CHIP-DEADLINE@ OVER _CHIP-AWAIT ?DUP IF _CHIP-AWAIT-FAILED EXIT THEN
    IF DROP 0 EXIT THEN
    5 SWAP P.PORT P@ CHIP-PORT-FAILED CHIP-E-TIMEOUT ;

\ =====================================================================
\  Managed data (docs/managed-data.md): constants and state
\ =====================================================================

1 CONSTANT OBJ-CLASS
14 CONSTANT OBJ-LOCK
1 CONSTANT _OBJ-OWNER            \ the function's owner in the lend pool

-1101 CONSTANT OBJ-E-ABSENT      \ no engine serves managed data
-1102 CONSTANT OBJ-E-FAILED      \ the shared heap is lost
-1103 CONSTANT OBJ-E-STALE       \ the handle names no live slot
-1104 CONSTANT OBJ-E-OWNER       \ the owner token is not two positive cells
-1105 CONSTANT OBJ-E-WINDOW      \ in a window where none may be, or outside one
-1106 CONSTANT OBJ-E-KIND        \ not a reference, a fixnum, or of the shape
-1107 CONSTANT OBJ-E-RANGE       \ a field or byte outside its object, or no fixnum
-1108 CONSTANT OBJ-E-CORRUPT     \ a word that breaks LM1's object model
-1109 CONSTANT OBJ-E-NOMEM       \ no memory for a region, a segment or a log

0x100 CONSTANT _OP-ATTACH   0x101 CONSTANT _OP-REGION
0x102 CONSTANT _OP-SHAPE    0x103 CONSTANT _OP-COLLECT
0x180 CONSTANT _OP-GROW     0x181 CONSTANT _OP-RETURN
0x182 CONSTANT _OP-NOTICE   0x183 CONSTANT _OP-KIND
0x100 CONSTANT OBJ-NO-MEMORY   0x101 CONSTANT OBJ-BAD-RECORD
0x102 CONSTANT OBJ-NO-RESUME

\ The records of section 9, by offset.
0x00444547414E414D CONSTANT _MANAGED      \ ASCII MANAGED and a zero
0x00 CONSTANT MC.MAGIC      0x08 CONSTANT MC.VERSION    0x10 CONSTANT MC.CORES
0x18 CONSTANT MC.CORE-TABLE 0x20 CONSTANT MC.LM1-BLOCK  0x28 CONSTANT MC.HANDLE-DIR
0x30 CONSTANT MC.STATE      0x38 CONSTANT MC.CAUSE      0x40 CONSTANT MC.BLOCKS
0x48 CONSTANT MC.SHAPES
0x00 CONSTANT CR.WINDOW     0x08 CONSTANT CR.REGION     0x10 CONSTANT CR.FILL
0x18 CONSTANT CR.LOG-RING   0x20 CONSTANT CR.LOG-CAP    0x28 CONSTANT CR.TAIL
0x40 CONSTANT CR.PAIR       128 CONSTANT _CR
0x00 CONSTANT LB.HOLD       0x08 CONSTANT LB.WINDOW-LIMIT 0x10 CONSTANT LB.HOLD-LIMIT
0x18 CONSTANT LB.HOLD-GAP   0x20 CONSTANT LB.SHAPE-CONS 0x28 CONSTANT LB.SHAPE-VECTOR
0x30 CONSTANT LB.SHAPE-BYTES 0x38 CONSTANT LB.SHAPE-STRING 0x40 CONSTANT LB.MOVE
0x48 CONSTANT LB.MOVE-SET   0x50 CONSTANT LB.SHAPE-RANGE 0x80 CONSTANT LB.CORES
0x00 CONSTANT CE.LOG-HEAD   0x10 CONSTANT CE.NEXT-BASE  0x18 CONSTANT CE.NEXT-LIMIT
0x20 CONSTANT CE.NEXT-SERIAL 64 CONSTANT _CE

0 CONSTANT W-CLOSED   1 CONSTANT W-OPEN   2 CONSTANT W-WAITING
1 CONSTANT H-HELD     2 CONSTANT H-ACTIVE 4 CONSTANT H-FAILED

0x05 CONSTANT _NIL    0x0D CONSTANT _T
0xFFF8000000000000 CONSTANT _METADATA     \ bits 63:51 of a reference
0x0007FFFFFFFFFFF8 CONSTANT _ADDR-BITS

\ Settings, read when the function starts: the handle table's first
\ segment, a power of two, and the entries of each core's first log.
VARIABLE OBJ-HANDLE-FIRST   64 OBJ-HANDLE-FIRST !
VARIABLE OBJ-LOG-ENTRIES    256 OBJ-LOG-ENTRIES !

\ The function's state.  The two states that serve are _S-LM1 and
\ _S-STANDIN, in which MegaPad's never-free engine serves the heap in LM1's
\ place (section 13); while one core stops LM1 and applies the rule of
\ section 11, the state reads _S-DECIDING and the other cores wait.
0 CONSTANT _S-ABSENT      \ no function
1 CONSTANT _S-ATTACHING   \ ATTACH sent, its reply not yet in
2 CONSTANT _S-LM1         \ LM1 serves
3 CONSTANT _S-DECIDING    \ a core stops LM1 and applies the rule
4 CONSTANT _S-STANDIN     \ MegaPad's never-free engine serves
5 CONSTANT _S-LOST        \ the heap is lost, its memory held
6 CONSTANT _S-RETURNED    \ the heap is lost, its memory back with KDOS
\ STATE in the control block (section 9).
0 CONSTANT MS-LM1   1 CONSTANT MS-STANDIN   2 CONSTANT MS-LOST
VARIABLE _OBJ-STATE   0 _OBJ-STATE !
VARIABLE _OBJ-PORT    VARIABLE _OBJ-GRANT   VARIABLE _OBJ-GRANT-REC
VARIABLE _OBJ-CB      VARIABLE _OBJ-CT      VARIABLE _OBJ-LB
VARIABLE _OBJ-HD      VARIABLE _OBJ-BL      VARIABLE _OBJ-SR
VARIABLE _OBJ-CAUSE   0 _OBJ-CAUSE !
VARIABLE _OBJ-RESET   \ LM1 has been reset, and BUSY found clear, since the failure
VARIABLE _OBJ-ATTACH-STATUS
\ The evidence latch: LM1 wrote wrong words (section 11).
VARIABLE _OBJ-LATCH   FALSE _OBJ-LATCH !
\ Handles live: the stand-in drops a heap that nothing reaches (section 13).
VARIABLE _OBJ-LIVE    0 _OBJ-LIVE !
\ The row of section 11's rule that made the last decision, and how the
\ stop before it went: 0 LM1 was held in reset already, 1 it answered
\ STOPPED, 2 the request's deadline passed first.
VARIABLE OBJ-ROW      0 OBJ-ROW !
VARIABLE OBJ-STOPPED  0 OBJ-STOPPED !
\ The stand-in's newest block, from which it carves regions in a row.
VARIABLE _SI-HERE   VARIABLE _SI-LIMIT
CREATE _OBJ-ATTACH-BUF  _ENTRY ALLOT
\ The built-in shapes LM1 stated at ATTACH.
VARIABLE _SH-CONS  VARIABLE _SH-VECTOR  VARIABLE _SH-BYTES  VARIABLE _SH-STRING
\ The NOTICEs LM1 sent: how many, and the last one's kind, ARG1 and address.
VARIABLE OBJ-NOTICES  VARIABLE OBJ-NOTICE-KIND  VARIABLE OBJ-NOTICE-ARG
VARIABLE OBJ-NOTICE-ADDR

\ Each core's own state, in MegaPad's memory.
0 CONSTANT OC.DEPTH   1 CONSTANT OC.SEEN    2 CONSTANT OC.BASE
3 CONSTANT OC.LIMIT   4 CONSTANT OC.BUMP    5 CONSTANT OC.MADE
6 CONSTANT OC.LOGGED  7 CONSTANT OC.RING    8 CONSTANT OC.CAP
9 CONSTANT OC.TAIL    10 CONSTANT OC.PAIR   11 CONSTANT OC.SERIAL
12 CONSTANT OC.OD-EPOCH 13 CONSTANT OC.OD-SINCE 14 CONSTANT OC.OD-KIND
15 CONSTANT OC.ARG0   16 CONSTANT OC.ARG1   17 CONSTANT OC.STATUS
18 CONSTANT OC.FULL   19 CONSTANT OC.TMP
24 CELLS CONSTANT _OC
CREATE _OBJ-CORE  NCORES _OC * ALLOT
: _OC'  ( field -- addr )   CELLS COREID _OC * + _OBJ-CORE + ;
: OC@   ( field -- x )   _OC' @ ;
: OC!   ( x field -- )   _OC' ! ;
: _OBJ-CORES-CLEAR  ( -- )
    _OBJ-CORE NCORES _OC * 0 FILL
    NCORES 0 ?DO -1 I _OC * _OBJ-CORE + OC.SEEN CELLS + ! LOOP ;
_OBJ-CORES-CLEAR

\ This core's record and its entry in LM1's block.
: _REC      ( -- addr )   COREID _CR * _OBJ-CT @ + ;
: _REC-OF   ( core -- addr )   _CR * _OBJ-CT @ + ;
: _ENT      ( -- addr )   COREID _CE * LB.CORES + _OBJ-LB @ + ;
: _HOLD@    ( -- hold )   _OBJ-LB @ @ ;
: _WINDOW!  ( state -- )   _REC CR.WINDOW + ! ;

\ =====================================================================
\  Engines and failure (sections 11 and 13)
\ =====================================================================

\ Whether an engine serves: LM1, or MegaPad's never-free engine in LM1's
\ place.
: OBJ-READY?  ( -- flag )   _OBJ-STATE @ DUP _S-LM1 = SWAP _S-STANDIN = OR ;
\ Which engine serves: 0 none, 1 LM1, 2 MegaPad's never-free engine; and
\ the CAUSE of the failure that put MegaPad's engine in LM1's place or
\ lost the heap, else 0.
: OBJ-ENGINE  ( -- engine cause )
    _OBJ-STATE @ DUP _S-LM1 = IF DROP 1 ELSE _S-STANDIN = IF 2 ELSE 0 THEN THEN
    _OBJ-CAUSE @ ;

\ While one core stops LM1 and applies the rule, the others wait for its
\ decision (section 11), a millisecond at a time.  The deciding core waits
\ for no other core, so the wait ends.
: _OBJ-AWAIT-DECISION  ( -- )
    BEGIN _OBJ-STATE @ _S-DECIDING = WHILE MS@ 1+ IDLE-UNTIL REPEAT ;

\ 0 while an engine serves; otherwise the status every word returns.
: _OBJ-SERVES  ( -- ior )
    _OBJ-AWAIT-DECISION
    OBJ-READY? IF 0 EXIT THEN
    _OBJ-STATE @ _S-LOST < IF OBJ-E-ABSENT ELSE OBJ-E-FAILED THEN ;

\ Whether a window is open on any core, by the window words.
: _OBJ-ANY-OPEN?  ( -- flag )
    NCORES 0 ?DO I _REC-OF CR.WINDOW + @ W-OPEN = IF TRUE UNLOOP EXIT THEN LOOP
    FALSE ;

\ Whether a core other than this one has its window open.
: _OBJ-OTHER-OPEN?  ( -- flag )
    NCORES 0 ?DO
        I COREID <> IF I _REC-OF CR.WINDOW + @ W-OPEN = IF TRUE UNLOOP EXIT THEN THEN
    LOOP FALSE ;

\ The handle table's private side: for each slot its generation, owner,
\ place in the owner's list and serial, in segments shaped as the table's.
0 CONSTANT HS.GEN   1 CONSTANT HS.OWNER   2 CONSTANT HS.NEXT
3 CONSTANT HS.PREV  4 CONSTANT HS.SERIAL
5 CELLS CONSTANT _HS
CREATE _OBJ-SIDE  64 CELLS ALLOT          \ the side segments' bases
VARIABLE _OBJ-FREE-SLOT    \ the free list's first slot, index + 1, or 0
VARIABLE _OBJ-SLOTS        \ slots in the table
\ Owners: id, generation, newest handle (index + 1), next serial.
4 CELLS CONSTANT _OW
VARIABLE _OBJ-OWNERS   VARIABLE _OBJ-OWNER-N   VARIABLE _OBJ-OWNER-CAP

: _HD-FIRST  ( -- n )   _OBJ-HD @ @ ;
: _HD-SEGS   ( -- n )   _OBJ-HD @ 8 + @ ;
\ The segment holding slot INDEX and the slot's place in it.
: _SEG  ( index -- k pos )
    0 BEGIN
        2DUP 1+ 1 SWAP LSHIFT 1- _HD-FIRST * U< 0=
    WHILE 1+ REPEAT
    TUCK 1 SWAP LSHIFT 1- _HD-FIRST * - ;
: _SLOT  ( index -- addr )   _SEG CELLS SWAP CELLS _OBJ-HD @ 16 + + @ + ;
: _SIDE  ( index -- addr )   _SEG _HS * SWAP CELLS _OBJ-SIDE + @ + ;
: HS@  ( index field -- x )   CELLS SWAP _SIDE + @ ;
: HS!  ( x index field -- )   CELLS SWAP _SIDE + ! ;

\ Return every bit of the function's memory to KDOS once no core has a
\ window open and LM1 has been reset, since until then LM1 may still hold
\ references into it (section 11, fix).
: _OBJ-FREE-PRIVATE  ( -- )
    _OBJ-HD @ IF
        _HD-SEGS 0 ?DO
            I CELLS _OBJ-SIDE + @ ?DUP IF
                _HD-FIRST I LSHIFT _HS * XMEM-FREE-BLOCK
            THEN
        LOOP
    THEN
    _OBJ-SIDE 64 CELLS 0 FILL
    _OBJ-OWNERS @ ?DUP IF _OBJ-OWNER-CAP @ _OW * XMEM-FREE-BLOCK THEN
    0 _OBJ-OWNERS !  0 _OBJ-OWNER-N !  0 _OBJ-OWNER-CAP !
    _OBJ-GRANT @ ?DUP IF DUP CHIP-UNSERVE-PAIR _PAIR-SIZE XMEM-FREE-BLOCK THEN
    NCORES 0 ?DO
        I _OC * _OBJ-CORE + OC.PAIR CELLS + @ ?DUP IF _PAIR-SIZE XMEM-FREE-BLOCK THEN
    LOOP ;
\ The cores that may wait on LM1 or on a decision are rung, so that each
\ wait looks again at what it waits for.
: _OBJ-RING-ALL  ( -- )
    NCORES 0 ?DO I COREID <> IF I _CHIP-RING-CORE THEN LOOP ;

\ The memory goes back under OBJ-LOCK, so two cores that close their
\ windows at once return it once, and an offer of the function sees the
\ heap lost until its memory is back.
: _OBJ-RETURN?  ( -- )
    OBJ-LOCK LOCK
    _OBJ-STATE @ _S-LOST = _OBJ-RESET @ AND _OBJ-ANY-OPEN? 0= AND IF
        _OBJ-FREE-PRIVATE
        _OBJ-OWNER _OBJ-PORT @ CHIP-UNLEND-OWNER
        0 _OBJ-GRANT !  0 _OBJ-CB !  0 _OBJ-CT !  0 _OBJ-LB !  0 _OBJ-HD !
        0 _OBJ-BL !  0 _OBJ-SR !  0 _OBJ-FREE-SLOT !  0 _OBJ-SLOTS !
        _OBJ-CORES-CLEAR
        _S-RETURNED _OBJ-STATE !
    THEN
    OBJ-LOCK UNLOCK ;

\ The heap is lost (section 11): STATE reads LOST with the failure's
\ CAUSE, every core that may wait is rung, so that each wait ends in
\ OBJ-E-FAILED, and the memory goes back once no window is open and LM1
\ has been reset.  The caller holds the decision (_S-DECIDING).
: _OBJ-LOSE  ( -- )
    MS-LOST _OBJ-CB @ MC.STATE + !  _OBJ-CAUSE @ _OBJ-CB @ MC.CAUSE + !
    _S-LOST _OBJ-STATE !
    _OBJ-RING-ALL
    _OBJ-RETURN? ;

\ This core takes the decision, when LM1 serves or attaches or the
\ stand-in serves: true then, with the state it found kept in _OBJ-WAS.
\ False when another core decides or has decided, which this core waits
\ for, or when no function is there to decide on.
VARIABLE _OBJ-WAS
: _OBJ-CLAIM  ( -- flag )
    OBJ-LOCK LOCK
    _OBJ-STATE @ DUP _S-ATTACHING _S-DECIDING WITHIN SWAP _S-STANDIN = OR IF
        _OBJ-STATE @ _OBJ-WAS !  _S-DECIDING _OBJ-STATE !
        OBJ-LOCK UNLOCK TRUE EXIT
    THEN
    OBJ-LOCK UNLOCK  _OBJ-AWAIT-DECISION FALSE ;

\ The function fails by CAUSE (section 11): 1 LM1 set FAILED, 2 a check of
\ LM1's words failed, 3 a queue broke, 4 a hold was overdue, 5 a full log
\ or a request outlived its deadline, 6 a reset for any other reason.
\ Recovery, below, defines it.
DEFER _OBJ-FAIL  ( cause -- )

\ Evidence that LM1 wrote wrong words sets the evidence latch, and the
\ heap is lost at once, or by the decision another core is making.
: _OBJ-EVIDENCE  ( -- )   TRUE _OBJ-LATCH !  2 _OBJ-FAIL ;
: _OBJ-CORRUPT  ( -- ior )   _OBJ-EVIDENCE OBJ-E-FAILED ;

\ The port's service ended: a broken queue (3) or a missed deadline (5).
: _OBJ-PORT-FAILED  ( cause port -- )
    _OBJ-PORT @ = _OBJ-STATE @ _S-ATTACHING _S-DECIDING WITHIN AND
    IF _OBJ-FAIL ELSE DROP THEN ;
' _OBJ-PORT-FAILED IS _CHIP-FAILED

\ A reset of the port for any other reason (6): before it, LM1 is stopped
\ and the rule decides, as for any failure; after it, a lost heap's memory
\ may go back, once BUSY is clear.
: _OBJ-BEFORE-RESET  ( port -- )
    _OBJ-PORT @ = _OBJ-STATE @ _S-ATTACHING _S-DECIDING WITHIN AND
    IF 6 _OBJ-FAIL THEN ;
' _OBJ-BEFORE-RESET IS _CHIP-BEFORE-RESET

\ Once LM1 is held in reset, wait for BUSY to clear, for at most a
\ request's deadline, since an access already admitted runs to its end
\ (chiplet-link.md section 6).  Only then can LM1 write nothing more, and
\ the function's memory may go back.
: _OBJ-QUIESCED  ( -- )
    CHIP-DEADLINE@
    BEGIN _P-STATUS _OBJ-PORT @ CHIP@ _ST-BUSY AND WHILE
        DUP _CHIP-PAST? IF DROP EXIT THEN
        DUP _CHIP-NAP
    REPEAT DROP
    TRUE _OBJ-RESET ! ;

: _OBJ-PORT-RESET  ( port -- )
    _OBJ-PORT @ = _OBJ-STATE @ _S-ABSENT <> AND IF
        _OBJ-QUIESCED  _OBJ-STATE @ _S-LOST = IF _OBJ-RETURN? THEN
    THEN ;
' _OBJ-PORT-RESET IS _CHIP-RESET-HOOK

\ =====================================================================
\  References (section 6)
\ =====================================================================

\ Whether ADDR lies in a block of the shared heap, as the block list
\ names the blocks MegaPad granted.
: _OBJ-IN-HEAP?  ( addr -- flag )
    _OBJ-BL @ DUP @ 0 ?DO
        2DUP I 16 * 16 + + @ -
        OVER I 16 * 24 + + @ U< IF 2DROP TRUE UNLOOP EXIT THEN
    LOOP 2DROP FALSE ;

\ Whether a tagged word has one of the two reference tags, 001 for an
\ object and 011 for a cons cell, in bits 2:0.
: _REF?  ( t -- flag )   7 AND DUP 1 = SWAP 3 = OR ;

\ Section 6's check of a tagged word as a reference: tag 001 or 011, zero
\ in bits 63:51, and an address in the shared heap.  A word with a
\ reference tag that fails is corrupt, and is never followed.
: _OBJ-REF-CHECK  ( t -- r ior )
    DUP _REF? 0= IF DROP 0 OBJ-E-KIND EXIT THEN
    DUP _METADATA AND IF DROP 0 OBJ-E-CORRUPT EXIT THEN
    DUP _ADDR-BITS AND _OBJ-IN-HEAP? 0= IF DROP 0 OBJ-E-CORRUPT EXIT THEN
    0 ;

\ A word read from the shared heap or a handle slot, as a reference.  A
\ word with a reference tag that fails is evidence that LM1 wrote wrong
\ words: it sets the evidence latch, and the heap is lost (section 11).
: OBJ>REF  ( t -- r ior )
    _OBJ-SERVES ?DUP IF NIP 0 SWAP EXIT THEN
    _OBJ-REF-CHECK DUP OBJ-E-CORRUPT = IF _OBJ-EVIDENCE THEN ;

\ A value a store may write into a tagged field: any tagged word but a
\ header, a reference only into the shared heap.  The value is MegaPad's
\ own, so a bad one is refused without the latch.
: _OBJ-VALUE?  ( t -- ior )
    DUP 7 AND 7 = IF DROP OBJ-E-KIND EXIT THEN
    DUP _REF? IF _OBJ-REF-CHECK NIP EXIT THEN DROP 0 ;

: _OBJ-ADDR  ( r -- addr )   _ADDR-BITS AND ;

\ A sound header of one of the four kinds MegaPad reads and makes, not a
\ forwarding pointer.  Its GC bits are ignored.  While the stand-in serves
\ an adopted heap, a header that fails the check loses the heap (section
\ 11, row 8).
1 CONSTANT K-CONS   2 CONSTANT K-VECTOR   3 CONSTANT K-BYTES   16 CONSTANT K-RECORD
: H-SUB    ( h -- sub )   3 RSHIFT 0x1F AND ;
: H-SIZE   ( h -- n )   8 RSHIFT 0xFFFF AND ;
: H-SHAPE  ( h -- id )   24 RSHIFT 0xFFFFFFFF AND ;
: _OBJ-HEADER-CHECK  ( r -- h ior )
    DUP _OBJ-ADDR _OBJ-IN-HEAP? 0= IF DROP 0 OBJ-E-CORRUPT EXIT THEN
    _OBJ-ADDR @
    DUP 7 AND 7 <> IF DROP 0 OBJ-E-CORRUPT EXIT THEN
    DUP 56 RSHIFT 0xFF = IF DROP 0 OBJ-E-CORRUPT EXIT THEN
    DUP H-SUB DUP K-CONS = OVER K-VECTOR = OR OVER K-BYTES = OR SWAP K-RECORD = OR
    0= IF DROP 0 OBJ-E-CORRUPT EXIT THEN
    0 ;
: _OBJ-HEADER  ( r -- h ior )
    _OBJ-HEADER-CHECK DUP IF _OBJ-STATE @ _S-STANDIN = IF _OBJ-EVIDENCE THEN THEN ;

\ The address of field I.
: _FIELD  ( r i -- addr )   1+ CELLS SWAP _OBJ-ADDR + ;

\ =====================================================================
\  Values (section 14)
\ =====================================================================

: OBJ-NIL  ( -- t )   _NIL ;
: OBJ-T    ( -- t )   _T ;
: INT>OBJ  ( n -- t ior )
    DUP 2* DUP 2/ ROT = IF 0 ELSE DROP 0 OBJ-E-RANGE THEN ;
: OBJ>INT  ( t -- n ior )
    DUP 1 AND IF DROP 0 OBJ-E-KIND EXIT THEN 2/ 0 ;

\ Whether a window word must be open, or closed, for a word to run.
: _OBJ-IN   ( -- ior )
    _OBJ-SERVES ?DUP IF EXIT THEN OC.DEPTH OC@ 0= IF OBJ-E-WINDOW EXIT THEN 0 ;
: _OBJ-OUT  ( -- ior )
    _OBJ-SERVES ?DUP IF EXIT THEN OC.DEPTH OC@ IF OBJ-E-WINDOW EXIT THEN 0 ;

: _OBJ-ALLOT-REC  ( u rights -- addr ior )   _OBJ-OWNER _OBJ-PORT @ CHIP-LEND-ALLOT ;
: _NEXT-POW2  ( n -- p )   1 BEGIN 2DUP U> WHILE 2* REPEAT NIP ;

\ =====================================================================
\  Requests on a core's own pair (section 10)
\ =====================================================================

\ Whether the reply this core waits for waits on MegaPad itself: a
\ collection's, while the hold reads HELD without ACTIVE and another
\ core's window reads OPEN.  The delay is then MegaPad's own, and the
\ request waits on (section 3).
: _OBJ-PATIENT?  ( pair -- flag )
    DROP _ASK-BUF E-OP _OP-COLLECT <> IF FALSE EXIT THEN
    _HOLD@ DUP H-HELD AND 0<> SWAP H-ACTIVE AND 0= AND _OBJ-OTHER-OPEN? AND ;

\ This core's pair, made before its first request and named in its
\ record, where LM1 reads it at the core's first ring.  A core keeps one
\ request unanswered at a time, so the pair holds two entries each way.
: _OBJ-PAIR  ( -- pair ior )
    OC.PAIR OC@ ?DUP IF 0 EXIT THEN
    2 2 COREID _OBJ-OWNER _OBJ-PORT @ CHIP-PAIR-MAKE ?DUP IF EXIT THEN
    ['] _OBJ-PATIENT? OVER P.PATIENT P!
    DUP _REC CR.PAIR + CHIP-PAIR-RECORD!
    DUP OC.PAIR OC! 0 ;

\ The stand-in's answer to the request in this core's ask entry; recovery,
\ below, defines it.
DEFER _SI-ASK  ( -- status ior )

\ A request on this core's pair: the reply's status, with its arguments
\ kept in OC.ARG0 and OC.ARG1.  A request that gets no reply while LM1
\ serves has missed its deadline (cause 5), and the request then goes to
\ whichever engine the failure leaves serving: the stand-in answers it
\ itself, a request sent LM1 before the failure included (section 10).
: _OBJ-ASK  ( op in-addr in-len arg0 -- status ior )
    _ASK-BUF _ENTRY-CLEAR
    _ASK-BUF E.ARG0 E!  _ASK-BUF E.IN-LEN E!  _ASK-BUF E.IN-ADDR E!  _ASK-BUF !
    BEGIN
        _OBJ-SERVES ?DUP IF 0 SWAP EXIT THEN
        _OBJ-STATE @ _S-STANDIN = IF _SI-ASK EXIT THEN
        _OBJ-PAIR ?DUP IF NIP 0 SWAP EXIT THEN
        _ASK-BUF OVER CHIP-REQUEST 0= IF
            P.REPLY P'
            DUP E.ARG0 E@ OC.ARG0 OC!  DUP E.ARG1 E@ OC.ARG1 OC!
            E-STATUS DUP OC.STATUS OC! 0 EXIT
        THEN
        DROP
        _OBJ-STATE @ _S-LM1 = IF 5 _OBJ-FAIL THEN
    AGAIN ;

\ =====================================================================
\  The records, the grant and ATTACH (sections 9 and 10)
\ =====================================================================

\ The block list and the shape registry grow by being written anew,
\ larger, and then named in the control block.  The caller holds OBJ-LOCK.
VARIABLE _LA-LIST   VARIABLE _LA-OFF
: _OBJ-LIST-ADD  ( a b list-var control-offset -- ior )
    _LA-OFF ! _LA-LIST !
    _LA-LIST @ @ DUP @ SWAP 8 + @ = IF
        _LA-LIST @ @ 8 + @ 2* DUP 16 * 16 + CHIP-READ _OBJ-ALLOT-REC IF
            2DROP 2DROP OBJ-E-NOMEM EXIT
        THEN
        _LA-LIST @ @ OVER _LA-LIST @ @ @ 16 * 16 + MOVE
        TUCK 8 + !  DUP _LA-LIST @ !  _OBJ-CB @ _LA-OFF @ + !
    THEN
    _LA-LIST @ @ DUP @ 16 * 16 + + TUCK 8 + ! !
    _LA-LIST @ @ @ 1+ _LA-LIST @ @ !  0 ;

\ The entry of list LIST whose first word is A, or 0.
: _OBJ-LIST-FIND  ( a list -- entry | 0 )
    DUP @ 0 ?DO
        DUP I 16 * 16 + + @ 2 PICK = IF I 16 * 16 + + NIP UNLOOP EXIT THEN
    LOOP 2DROP 0 ;

\ The registry's copy of the description of shape ID, or 0.
: _OBJ-KIND-DESC  ( id -- desc | 0 )
    _OBJ-SR @ _OBJ-LIST-FIND DUP IF 8 + @ THEN ;

\ ---- LM1's requests on the grant's pair: GROW, RETURN and NOTICE ----

VARIABLE _GR-LEN
\ A block of at least the bytes asked, lent for reading and writing, added
\ to the block list before the reply names it.
: _OBJ-GROW  ( entry pair -- )
    _OBJ-STATE @ _S-LM1 <> IF OBJ-NO-MEMORY -ROT CHIP-REPLY DROP EXIT THEN
    OVER E.ARG0 E@ 4096 MAX _ROUND64 _GR-LEN !
    _GR-LEN @ _OBJ-OWNER _OBJ-PORT @ CHIP-LEND-BLOCK IF
        DROP OBJ-NO-MEMORY -ROT CHIP-REPLY DROP EXIT
    THEN
    OBJ-LOCK LOCK DUP _GR-LEN @ _OBJ-BL MC.BLOCKS _OBJ-LIST-ADD OBJ-LOCK UNLOCK IF
        _OBJ-PORT @ CHIP-UNLEND-BLOCK OBJ-NO-MEMORY -ROT CHIP-REPLY DROP EXIT
    THEN
    >R CHIP-OK ROT CHIP-REPLY-BEGIN R> OVER E.ARG0 E!  _GR-LEN @ OVER E.ARG1 E!
    SWAP CHIP-PUT DROP ;

\ A block LM1 no longer uses: taken back, then struck from the list.
: _OBJ-RETURN-BLOCK  ( entry pair -- )
    OVER E.IN-ADDR E@ _OBJ-BL @ _OBJ-LIST-FIND ?DUP IF
        DUP @ _OBJ-PORT @ CHIP-UNLEND-BLOCK
        OBJ-LOCK LOCK
        _OBJ-BL @ DUP @ 1- 16 * 16 + + SWAP 16 MOVE
        _OBJ-BL @ @ 1- _OBJ-BL @ !
        OBJ-LOCK UNLOCK
        CHIP-OK
    ELSE CHIP-REFUSED THEN
    -ROT CHIP-REPLY DROP ;

\ A NOTICE: an overdue window (1), corrupt data (2) or a broken log (3).
: _OBJ-NOTICE  ( entry pair -- )
    OVER E.ARG0 E@ OBJ-NOTICE-KIND !  OVER E.ARG1 E@ OBJ-NOTICE-ARG !
    OVER E.IN-ADDR E@ OBJ-NOTICE-ADDR !  1 OBJ-NOTICES +!
    CHIP-OK -ROT CHIP-REPLY DROP ;

: _OBJ-LM1-REQUEST  ( entry pair -- )
    OVER E-OP _OP-GROW = IF _OBJ-GROW EXIT THEN
    OVER E-OP _OP-RETURN = IF _OBJ-RETURN-BLOCK EXIT THEN
    OVER E-OP _OP-NOTICE = IF _OBJ-NOTICE EXIT THEN
    CHIP-UNSUPPORTED -ROT CHIP-REPLY DROP ;

\ ATTACH's reply.  On OK LM1's block holds the hold word clear, its bounds
\ and the four built-in shapes, nonzero and distinct; anything else ends
\ the function (cause 2) before it serves.
: _OBJ-ATTACHED  ( pair -- )
    _OBJ-STATE @ _S-ATTACHING <> IF DROP EXIT THEN
    P.REPLY P' E-STATUS DUP _OBJ-ATTACH-STATUS ! IF 2 _OBJ-FAIL EXIT THEN
    _OBJ-LB @ >R
    R@ LB.SHAPE-CONS + @ _SH-CONS !     R@ LB.SHAPE-VECTOR + @ _SH-VECTOR !
    R@ LB.SHAPE-BYTES + @ _SH-BYTES !   R@ LB.SHAPE-STRING + @ _SH-STRING !
    R@ LB.HOLD + @ 0<>
    R@ LB.WINDOW-LIMIT + @ 0= OR  R@ LB.HOLD-LIMIT + @ 0= OR  R> LB.HOLD-GAP + @ 0= OR
    _SH-CONS @ 0= OR _SH-VECTOR @ 0= OR _SH-BYTES @ 0= OR _SH-STRING @ 0= OR
    _SH-CONS @ _SH-VECTOR @ = OR _SH-CONS @ _SH-BYTES @ = OR _SH-CONS @ _SH-STRING @ = OR
    _SH-VECTOR @ _SH-BYTES @ = OR _SH-VECTOR @ _SH-STRING @ = OR _SH-BYTES @ _SH-STRING @ = OR
    IF 2 _OBJ-FAIL EXIT THEN
    _S-LM1 _OBJ-STATE ! ;

VARIABLE _OF-ENTRY   VARIABLE _OF-PAIR   VARIABLE _OF-MEM   VARIABLE _OF-LEN

\ The grant's pair, the shared heap's first block, and the records of
\ section 9, all in the function's own lendable memory.  The port takes
\ the growing region first, so that what LM1 writes, the heap's blocks
\ among it, grows as far as memory allows; a port that cannot have it
\ lends from chunks.
: _OBJ-BUILD  ( -- ior )
    _OBJ-PORT @ CHIP-REGION DROP
    _OF-ENTRY @ E.ARG1 E@ 0xFFFFFFFF AND 2 MAX _NEXT-POW2 DUP
    COREID _OBJ-OWNER _OBJ-PORT @ CHIP-PAIR-MAKE ?DUP IF NIP EXIT THEN
    DUP _OBJ-GRANT !
    ['] _OBJ-LM1-REQUEST OVER P.HANDLER P!  ['] _OBJ-ATTACHED SWAP P.DONE P!
    _OF-ENTRY @ E.OUT-LEN E@ 4096 MAX _ROUND64 DUP _OF-LEN !
    CHIP-READ-WRITE _OBJ-ALLOT-REC ?DUP IF NIP EXIT THEN _OF-MEM !
    64 CHIP-READ _OBJ-ALLOT-REC ?DUP IF NIP EXIT THEN
    _OBJ-GRANT @ OVER CHIP-PAIR-RECORD!
    _OF-MEM @ OVER 0x30 + !  _OF-LEN @ OVER 0x38 + !  _OBJ-GRANT-REC !
    128 CHIP-READ _OBJ-ALLOT-REC ?DUP IF NIP EXIT THEN _OBJ-CB !
    NCORES _CR * CHIP-READ _OBJ-ALLOT-REC ?DUP IF NIP EXIT THEN _OBJ-CT !
    NCORES _CE * LB.CORES + CHIP-READ-WRITE _OBJ-ALLOT-REC ?DUP IF NIP EXIT THEN _OBJ-LB !
    0x210 CHIP-READ _OBJ-ALLOT-REC ?DUP IF NIP EXIT THEN _OBJ-HD !
    8 16 * 16 + CHIP-READ _OBJ-ALLOT-REC ?DUP IF NIP EXIT THEN _OBJ-BL !
    8 16 * 16 + CHIP-READ _OBJ-ALLOT-REC ?DUP IF NIP EXIT THEN _OBJ-SR !
    OBJ-HANDLE-FIRST @ 1 MAX _NEXT-POW2 _OBJ-HD @ !  0 _OBJ-HD @ 8 + !
    1 _OBJ-BL @ !  8 _OBJ-BL @ 8 + !  _OF-MEM @ _OBJ-BL @ 16 + !  _OF-LEN @ _OBJ-BL @ 24 + !
    0 _OBJ-SR @ !  8 _OBJ-SR @ 8 + !
    _OBJ-CB @ >R
    _MANAGED R@ MC.MAGIC + !  1 R@ MC.VERSION + !  NCORES R@ MC.CORES + !
    _OBJ-CT @ R@ MC.CORE-TABLE + !  _OBJ-LB @ R@ MC.LM1-BLOCK + !
    _OBJ-HD @ R@ MC.HANDLE-DIR + !  0 R@ MC.STATE + !  0 R@ MC.CAUSE + !
    _OBJ-BL @ R@ MC.BLOCKS + !  _OBJ-SR @ R> MC.SHAPES + !
    0 ;

\ LM1 offers managed data: MegaPad grants it a pair and the heap's first
\ block, builds its records, and sends ATTACH to start it afresh.  While
\ a function serves, the stand-in included, or a lost heap's memory is
\ held, the offer is refused.
: _OBJ-OFFER  ( entry pair -- )
    _OBJ-STATE @ DUP _S-ABSENT = SWAP _S-RETURNED = OR 0= IF
        CHIP-REFUSED -ROT CHIP-REPLY DROP EXIT
    THEN
    _OF-PAIR ! _OF-ENTRY !
    _OF-PAIR @ P.PORT P@ _OBJ-PORT !
    _OBJ-CORES-CLEAR  0 _OBJ-CAUSE !  FALSE _OBJ-RESET !  0 OBJ-NOTICES !
    0 _OBJ-FREE-SLOT !  0 _OBJ-SLOTS !  0 _OBJ-GRANT !
    FALSE _OBJ-LATCH !  0 _OBJ-LIVE !  0 OBJ-ROW !  0 OBJ-STOPPED !
    0 _SI-HERE !  0 _SI-LIMIT !
    _OBJ-BUILD IF
        CHIP-REFUSED _OF-ENTRY @ _OF-PAIR @ CHIP-REPLY DROP
        _OBJ-GRANT @ ?DUP IF _PAIR-SIZE XMEM-FREE-BLOCK THEN  0 _OBJ-GRANT !
        _OBJ-OWNER _OBJ-PORT @ CHIP-UNLEND-OWNER  _S-ABSENT _OBJ-STATE ! EXIT
    THEN
    CHIP-OK _OF-ENTRY @ CHIP-REPLY-BEGIN
    _OBJ-GRANT-REC @ OVER E.IN-ADDR E!  64 OVER E.IN-LEN E!
    _OF-PAIR @ CHIP-PUT DROP
    _OBJ-GRANT @ CHIP-SERVE-PAIR DROP
    _S-ATTACHING _OBJ-STATE !
    _OBJ-ATTACH-BUF _ENTRY-CLEAR  _OP-ATTACH _OBJ-ATTACH-BUF !
    _OBJ-CB @ _OBJ-ATTACH-BUF E.IN-ADDR E!  128 _OBJ-ATTACH-BUF E.IN-LEN E!
    _OBJ-GRANT @ DUP P.TAG P@ 1+ OVER P.TAG P!  FALSE OVER P.READY P!
    P.TAG P@ _OBJ-ATTACH-BUF E.TAG E!
    _OBJ-ATTACH-BUF _OBJ-GRANT @ CHIP-PUT DROP ;
' _OBJ-OFFER OBJ-CLASS CHIP-CLASS!

\ Serve PORT until managed data is up, for a caller that has booted it.
: OBJ-START  ( port -- ior )
    DROP CHIP-DEADLINE@
    BEGIN
        _OBJ-AWAIT-DECISION
        OBJ-READY? IF DROP 0 EXIT THEN
        \ A lost heap whose memory is held refuses offers; once its memory
        \ is back, a restarted LM1's offer starts the function afresh.
        _OBJ-STATE @ _S-LOST = IF DROP OBJ-E-FAILED EXIT THEN
        DUP _CHIP-PAST? IF DROP OBJ-E-ABSENT EXIT THEN
        _CHIP-SERVICE DUP _CHIP-NAP
    AGAIN ;

\ =====================================================================
\  Recovery (sections 11 and 13)
\ =====================================================================
\
\  When LM1's service ends, the core that finds it stops LM1, holds it in
\  reset and waits for BUSY to clear, so that the records show LM1's
\  writes up to one point and none after it.  The rule then reads them.
\  Where they show the heap sound, MegaPad's never-free engine, the
\  stand-in, adopts it and serves it in LM1's place with the same words
\  and records; elsewhere the heap is lost.  The stand-in runs on the core
\  that needs it: a core answers its own requests, and the core that
\  decides adopts the heap.

\ The epoch a hold word or a move word names.
: _EPOCH  ( w -- epoch )   3 RSHIFT ;

\ Stop LM1: unless it is held in reset already, ask it to stop and wait
\ for STOPPED for at most a request's deadline; hold it in reset; then wait
\ for BUSY to clear.  LM1 answers a stop only between moves (LM1's
\ spec/05-memory-gc.md section 12.9), so a stop it answers never leaves a
\ hold flipping.
: _OBJ-STOP  ( -- )
    _P-CTRL _OBJ-PORT @ CHIP@ _CTRL-RESET-HOLD AND IF
        0 OBJ-STOPPED !
    ELSE
        _OBJ-PORT @ CHIP-STOP IF 2 ELSE 1 THEN OBJ-STOPPED !
        _OBJ-PORT @ _CHIP-HOLD
    THEN
    TRUE _OBJ-PORT @ PS.DOWN PS' !
    _OBJ-PORT @ _CHIP-LEND-CLEAR-PORT
    _OBJ-PORT @ _CHIP-AFTER-HOOKS _CHIP-RUN-HOOK1
    _OBJ-QUIESCED ;

\ ---- The rule ----

VARIABLE _RU-HOLD   VARIABLE _RU-MOVE

\ Whether the records contradict each other (row 2): ACTIVE without HELD;
\ a move word with an undefined phase, NONE with an epoch, an epoch past
\ HOLD's, FLIPPING for a hold that has ended, or this epoch's phase while
\ the hold is not ACTIVE; EPOCH below the epoch a core last saw; LOG_HEAD
\ above TAIL; or a NEXT base, or a NEXT limit, outside the blocks.
: _OBJ-CONTRADICT?  ( -- flag )
    _RU-HOLD @ DUP H-ACTIVE AND SWAP H-HELD AND 0= AND IF TRUE EXIT THEN
    _RU-MOVE @ 7 AND 2 > IF TRUE EXIT THEN
    _RU-MOVE @ IF
        _RU-MOVE @ 7 AND 0= IF TRUE EXIT THEN
        _RU-MOVE @ _EPOCH _RU-HOLD @ _EPOCH U> IF TRUE EXIT THEN
        _RU-MOVE @ 7 AND 1 =  _RU-MOVE @ _EPOCH _RU-HOLD @ _EPOCH U< AND IF TRUE EXIT THEN
        _RU-MOVE @ _EPOCH _RU-HOLD @ _EPOCH =  _RU-HOLD @ H-ACTIVE AND 0= AND
        IF TRUE EXIT THEN
    THEN
    NCORES 0 ?DO
        I _OC * _OBJ-CORE + OC.SEEN CELLS + @
        DUP -1 <> SWAP _RU-HOLD @ _EPOCH U> AND IF TRUE UNLOOP EXIT THEN
        I _CE * LB.CORES + _OBJ-LB @ + CE.LOG-HEAD + @  I _REC-OF CR.TAIL + @
        U> IF TRUE UNLOOP EXIT THEN
        \ Each NEXT word alone: a cut may fall between the base and the limit
        \ of a grant LM1 is writing, before it raises NEXT_SERIAL.
        I _CE * LB.CORES + _OBJ-LB @ + DUP CE.NEXT-BASE + @ ?DUP IF
            _OBJ-IN-HEAP? 0= IF DROP TRUE UNLOOP EXIT THEN
        THEN
        CE.NEXT-LIMIT + @ ?DUP IF
            1- _OBJ-IN-HEAP? 0= IF TRUE UNLOOP EXIT THEN
        THEN
    LOOP FALSE ;

\ The rule of section 11: the row that decides from the records as they
\ lie, or 0 while LM1 may still write.  1 FAILED or the evidence latch, 2
\ records that contradict each other, and 7 a hold cut while it flips
\ lose the heap; 3 HELD clear, 4 HELD without ACTIVE, 5 ACTIVE with MOVE
\ reading NONE or an earlier epoch, and 6 ACTIVE with MOVE reading FIXED
\ for this epoch adopt it.  It writes nothing.
: _OBJ-RULE  ( -- row )
    _P-CTRL _OBJ-PORT @ CHIP@ _CTRL-RESET-HOLD AND 0=
    _P-STATUS _OBJ-PORT @ CHIP@ _ST-BUSY AND OR IF 0 EXIT THEN
    _HOLD@ _RU-HOLD !  _OBJ-LB @ LB.MOVE + @ _RU-MOVE !
    _RU-HOLD @ H-FAILED AND _OBJ-LATCH @ OR IF 1 EXIT THEN
    _OBJ-CONTRADICT? IF 2 EXIT THEN
    _RU-HOLD @ H-HELD AND 0= IF 3 EXIT THEN
    _RU-HOLD @ H-ACTIVE AND 0= IF 4 EXIT THEN
    _RU-MOVE @ 0= IF 5 EXIT THEN
    _RU-MOVE @ _EPOCH _RU-HOLD @ _EPOCH U< IF 5 EXIT THEN
    _RU-MOVE @ 7 AND 2 = IF 6 EXIT THEN
    7 ;

\ ---- The stand-in ----

\ The shared heap's bytes, by the block list.
: _OBJ-HEAP-BYTES  ( -- u )
    0 _OBJ-BL @ DUP @ 0 ?DO DUP I 16 * 24 + + @ ROT + SWAP LOOP DROP ;

\ A new block for the stand-in, of at least BYTES and at least the heap so
\ far, so that its blocks stay few as LM1's GROW keeps them: a piece of the
\ port's growing region, named on the block list before any region in it
\ is granted.  The caller holds OBJ-LOCK.
: _SI-BLOCK  ( bytes -- ior )
    _OBJ-HEAP-BYTES MAX _ROUND64 >R
    R@ _OBJ-OWNER _OBJ-PORT @ CHIP-LEND-BLOCK IF DROP R> DROP OBJ-E-NOMEM EXIT THEN
    DUP R@ _OBJ-BL MC.BLOCKS _OBJ-LIST-ADD IF
        _OBJ-PORT @ CHIP-UNLEND-BLOCK R> DROP OBJ-E-NOMEM EXIT
    THEN
    DUP _SI-HERE !  R> + _SI-LIMIT !  0 ;

\ The size of region the stand-in grants CORE: what the core held last,
\ or 4 KiB for a core that held none.
: _SI-SIZE  ( core -- u )
    _OC * _OBJ-CORE + DUP OC.LIMIT CELLS + @ SWAP OC.BASE CELLS + @ - 4096 MAX ;

\ A region of at least BYTES for CORE, carved from the stand-in's newest
\ block, or from a new one, and never from space LM1 managed: NEXT_BASE
\ and NEXT_LIMIT, then NEXT_SERIAL raised, as LM1 writes a grant.  The
\ caller holds OBJ-LOCK.
: _SI-GRANT  ( bytes core -- ior )
    >R _ROUND64
    _SI-LIMIT @ _SI-HERE @ - OVER U< IF
        DUP _SI-BLOCK ?DUP IF NIP R> DROP EXIT THEN
    THEN
    _SI-HERE @ TUCK + DUP _SI-HERE !          ( base limit )
    R> _CE * LB.CORES + _OBJ-LB @ + >R
    R@ CE.NEXT-LIMIT + !  R@ CE.NEXT-BASE + !
    R@ CE.NEXT-SERIAL + @ 1+ R> CE.NEXT-SERIAL + !  0 ;

\ The stand-in adopts the heap (section 13).  It trusts none of LM1's last
\ decisions, so it replaces every core's NEXT grant with a region in a new
\ block; a core keeps the region it holds until it next takes one.  It
\ ends the interrupted hold where END? says so, after the grants, so that
\ a core the hold's end wakes finds its region waiting; drops the logs;
\ records STATE as STAND-IN with the failure's CAUSE; and rings every
\ other core.  It never moves or frees anything, so every handle, and
\ every reference an open window holds, stays valid.
: _OBJ-ADOPT  ( end? -- ior )
    0 _SI-HERE !  0 _SI-LIMIT !
    OBJ-LOCK LOCK
    NCORES 0 ?DO
        I _CE * LB.CORES + _OBJ-LB @ + CE.NEXT-SERIAL + @ IF
            I _SI-SIZE I _SI-GRANT ?DUP IF OBJ-LOCK UNLOCK NIP UNLOOP EXIT THEN
        THEN
    LOOP
    OBJ-LOCK UNLOCK
    IF _HOLD@ _EPOCH 1+ 3 LSHIFT _OBJ-LB @ LB.HOLD + ! THEN
    NCORES 0 ?DO
        I _REC-OF CR.TAIL + @  I _CE * LB.CORES + _OBJ-LB @ + CE.LOG-HEAD + !
    LOOP
    MS-STANDIN _OBJ-CB @ MC.STATE + !  _OBJ-CAUSE @ _OBJ-CB @ MC.CAUSE + !
    _S-STANDIN _OBJ-STATE !
    _OBJ-RING-ALL  0 ;

\ Whether any core's window word reads OPEN or WAITING: a core that waits
\ to open a window will reach the heap as soon as it opens.
: _OBJ-ANY-WINDOW?  ( -- flag )
    NCORES 0 ?DO I _REC-OF CR.WINDOW + @ IF TRUE UNLOOP EXIT THEN LOOP FALSE ;

\ Until stage 2 is built, the stand-in serves an adopted heap only while
\ something can reach it (section 13): once no handle is live and no
\ window is open or waiting to open, the heap is lost, its memory goes
\ back, and a restarted LM1's offer starts the function afresh.
: _SI-DROP?  ( -- )
    _OBJ-STATE @ _S-STANDIN <> IF EXIT THEN
    _OBJ-LIVE @ IF EXIT THEN
    _OBJ-ANY-WINDOW? IF EXIT THEN
    _OBJ-CLAIM 0= IF EXIT THEN
    _OBJ-WAS @ _S-STANDIN = _OBJ-LIVE @ 0= AND _OBJ-ANY-WINDOW? 0= AND
    IF _OBJ-LOSE ELSE _OBJ-WAS @ _OBJ-STATE ! THEN ;

\ The rule's decision: rows 3 to 6 adopt the heap, rows 4 to 6 ending the
\ hold as well; the others lose it.  OBJ-ROW keeps the row.
: _OBJ-DECIDE  ( -- )
    _OBJ-RULE DUP OBJ-ROW !
    DUP 3 7 WITHIN IF
        3 <> _OBJ-ADOPT IF _OBJ-LOSE EXIT THEN
        _SI-DROP? EXIT
    THEN DROP _OBJ-LOSE ;

\ The function fails by CAUSE.  FAILED and the evidence latch lose the heap
\ at once, and LM1's private work goes on (row 1); a function that has not
\ yet served is stopped and lost; any other failure stops LM1, and the
\ rule decides.  While the stand-in serves, only evidence loses the heap
\ (row 8).  One failure is handled at a time: a core that fails the
\ function while another decides waits for the decision.
: _OBJ-FAIL-NOW  ( cause -- )
    BEGIN _OBJ-CLAIM 0= WHILE
        _OBJ-LATCH @ _OBJ-STATE @ _S-STANDIN = AND 0= IF DROP EXIT THEN
    REPEAT
    _OBJ-WAS @ _S-STANDIN = IF
        DROP _OBJ-LATCH @ IF 8 OBJ-ROW ! _OBJ-LOSE ELSE _S-STANDIN _OBJ-STATE ! THEN EXIT
    THEN
    DUP _OBJ-CAUSE !
    DUP 3 = IF TRUE _OBJ-LATCH ! THEN
    _OBJ-WAS @ _S-ATTACHING = IF DROP _OBJ-STOP _OBJ-LOSE EXIT THEN
    1 = _OBJ-LATCH @ OR IF 1 OBJ-ROW ! _OBJ-LOSE EXIT THEN
    _OBJ-STOP _OBJ-DECIDE ;
' _OBJ-FAIL-NOW IS _OBJ-FAIL

\ ---- The stand-in's answers to requests (section 10) ----

\ REGION: a region in a new block, of at least the bytes asked and the
\ size of the core's last region.
: _SI-REGION  ( -- status )
    _ASK-BUF E.ARG0 E@ COREID _SI-SIZE MAX
    OBJ-LOCK LOCK COREID _SI-GRANT OBJ-LOCK UNLOCK
    IF OBJ-NO-MEMORY ELSE CHIP-OK THEN ;

\ COLLECT: OK at once, every byte of the heap counted live and the epoch
\ unchanged.
: _SI-COLLECT  ( -- status )
    _OBJ-HEAP-BYTES OC.ARG0 OC!  _HOLD@ _EPOCH OC.ARG1 OC!  CHIP-OK ;

\ A description's length in bytes: its three counts, its kinds and its
\ name (section 8).
: _SI-DESC-LEN  ( desc -- u )   DUP @ OVER 8 + @ + CELLS SWAP 16 + @ + 24 + ;

\ The bytes of the UTF-8 character that byte B leads, or 0.
: _UTF8-LEAD  ( b -- k )
    DUP 0x80 < IF DROP 1 EXIT THEN
    DUP 0xE0 AND 0xC0 = IF DROP 2 EXIT THEN
    DUP 0xF0 AND 0xE0 = IF DROP 3 EXIT THEN
    0xF8 AND 0xF0 = IF 4 ELSE 0 THEN ;
\ Whether the bytes after the first of a K-byte character continue it.
: _UTF8-CONT?  ( addr k -- flag )
    TRUE SWAP 1 ?DO OVER I + C@ 0xC0 AND 0x80 <> IF DROP FALSE LEAVE THEN LOOP NIP ;
: _UTF8?  ( addr n -- flag )
    BEGIN DUP WHILE
        OVER C@ _UTF8-LEAD
        DUP 0= OVER 3 PICK > OR IF DROP 2DROP FALSE EXIT THEN
        2 PICK OVER _UTF8-CONT? 0= IF DROP 2DROP FALSE EXIT THEN
        TUCK - >R + R>
    REPEAT 2DROP TRUE ;

\ Whether the LEN-byte description at DESC is sound, as LM1 checks a
\ SHAPE request's: counts a header can hold, a kind it knows for each
\ field, a registered shape for a record field, and a name of whole UTF-8
\ characters.
VARIABLE _SD
: _SI-DESC-OK?  ( desc len -- flag )
    SWAP _SD !
    DUP 24 < IF DROP FALSE EXIT THEN
    _SD @ @ 0xFFFF U>  _SD @ 8 + @ 0xFFFF U> OR IF DROP FALSE EXIT THEN
    _SD @ @ _SD @ 8 + @ + 1+ 0xFFFF U> IF DROP FALSE EXIT THEN
    _SD @ 16 + @ OVER U> IF DROP FALSE EXIT THEN
    _SD @ @ _SD @ 8 + @ + CELLS 24 +  SWAP _SD @ 16 + @ -  U> IF FALSE EXIT THEN
    _SD @ @ 0 ?DO
        _SD @ 24 + I CELLS + @ DUP 0xFFFFFFFF AND SWAP 32 RSHIFT     ( kind id )
        OVER 9 < IF NIP IF FALSE UNLOOP EXIT THEN
        ELSE SWAP 9 <> IF DROP FALSE UNLOOP EXIT THEN
            _OBJ-KIND-DESC 0= IF FALSE UNLOOP EXIT THEN
        THEN
    LOOP
    _SD @ 8 + @ 0 ?DO
        _SD @ 24 + _SD @ @ I + CELLS + @ 16 19 WITHIN 0= IF FALSE UNLOOP EXIT THEN
    LOOP
    _SD @ 24 + _SD @ @ _SD @ 8 + @ + CELLS +  _SD @ 16 + @  _UTF8? ;

\ The registry's ID for a description equal to DESC, or 0.
: _SI-FIND  ( desc -- id | 0 )
    _OBJ-SR @ DUP @ 0 ?DO
        DUP I 16 * 16 + +                       ( desc list entry )
        DUP 8 + @  3 PICK _SI-DESC-LEN  OVER _SI-DESC-LEN  OVER = IF
            4 PICK OVER 2SWAP COMPARE 0= IF @ NIP NIP UNLOOP EXIT THEN
        ELSE 2DROP THEN
        DROP
    LOOP 2DROP 0 ;

\ A new shape ID from the upper part of SHAPE_RANGE: above every ID the
\ registry holds there, and above the built-in shapes; 0 when none is left.
: _SI-NEW-ID  ( -- id )
    _OBJ-LB @ LB.SHAPE-RANGE + @ 32 RSHIFT
    _SH-CONS @ _SH-VECTOR @ MAX _SH-BYTES @ MAX _SH-STRING @ MAX 1+ MAX
    _OBJ-SR @ DUP @ 0 ?DO
        DUP I 16 * 16 + + @ ROT 2DUP U< 0= IF DROP 1+ ELSE NIP THEN SWAP
    LOOP DROP
    DUP 0xFFFFFFFF U> IF DROP 0 THEN ;

\ SHAPE: the ID the registry holds for the same description, or else a new
\ ID, entered in the registry before the answer; BAD_RECORD for a
\ description LM1 would refuse.
: _SI-SHAPE  ( -- status )
    _ASK-BUF E.IN-ADDR E@  DUP _ASK-BUF E.IN-LEN E@ _SI-DESC-OK? 0= IF
        DROP OBJ-BAD-RECORD EXIT
    THEN
    OBJ-LOCK LOCK
    DUP _SI-FIND ?DUP IF NIP OC.ARG0 OC! OBJ-LOCK UNLOCK CHIP-OK EXIT THEN
    _SI-NEW-ID ?DUP 0= IF DROP OBJ-LOCK UNLOCK OBJ-NO-MEMORY EXIT THEN
    DUP OC.ARG0 OC!
    SWAP _OBJ-SR MC.SHAPES _OBJ-LIST-ADD OBJ-LOCK UNLOCK
    IF OBJ-NO-MEMORY ELSE CHIP-OK THEN ;

: _SI-ASK-NOW  ( -- status ior )
    _ASK-BUF E-OP
    DUP _OP-REGION = IF DROP _SI-REGION ELSE
    DUP _OP-SHAPE = IF DROP _SI-SHAPE ELSE
    _OP-COLLECT = IF _SI-COLLECT ELSE CHIP-UNSUPPORTED THEN THEN THEN
    DUP OC.STATUS OC! 0 ;
' _SI-ASK-NOW IS _SI-ASK

\ =====================================================================
\  Windows and holds (section 3)
\ =====================================================================

\ A held hold that has lasted, at one epoch, more than twice HOLD_LIMIT:
\ ACTIVE so long, or HELD without ACTIVE so long with no window open,
\ which makes the delay LM1's (section 3, the fix of an unended hold).
: _OBJ-OVERDUE?  ( hold -- flag )
    DUP H-ACTIVE AND IF 1 ELSE _OBJ-OTHER-OPEN? IF 0 ELSE 2 THEN THEN
    DUP 0= IF 2DROP 0 OC.OD-KIND OC! FALSE EXIT THEN
    SWAP 3 RSHIFT
    2DUP OC.OD-EPOCH OC@ = SWAP OC.OD-KIND OC@ = AND 0= IF
        OC.OD-EPOCH OC! OC.OD-KIND OC! MS@ OC.OD-SINCE OC! FALSE EXIT
    THEN 2DROP
    MS@ OC.OD-SINCE OC@ - 1000000 *  _OBJ-LB @ LB.HOLD-LIMIT + @ 2* > ;

\ Whether [BASE, LIMIT) can be this core's region: inside the shared heap
\ and overlapping no other core's.  A core that has not opened a window
\ since the last hold still names the region that hold retired, which LM1
\ may already have granted again, so only regions of this epoch count.
: _OBJ-REGION-OK?  ( base limit -- flag )
    2DUP U< 0= IF 2DROP FALSE EXIT THEN
    OVER 7 AND IF 2DROP FALSE EXIT THEN
    OVER _OBJ-IN-HEAP? OVER 1- _OBJ-IN-HEAP? AND 0= IF 2DROP FALSE EXIT THEN
    NCORES 0 ?DO
        I COREID <> I _OC * _OBJ-CORE + OC.SEEN CELLS + @ OC.SEEN OC@ = AND IF
            I _OC * _OBJ-CORE + DUP OC.BASE CELLS + @ SWAP OC.LIMIT CELLS + @
            OVER IF
                3 PICK U> SWAP 2 PICK U< AND IF 2DROP FALSE UNLOOP EXIT THEN
            ELSE 2DROP THEN
        THEN
    LOOP 2DROP TRUE ;

\ Take the region LM1 left this core in its NEXT fields, if it raised
\ NEXT_SERIAL since the last one the core took; the serial is read
\ before the base and limit.  With none, the core holds no region.
: _OBJ-TAKE-NEXT  ( -- took? ior )
    _ENT CE.NEXT-SERIAL + @ DUP OC.SERIAL OC@ = IF
        DROP 0 OC.BASE OC! 0 OC.LIMIT OC! 0 OC.BUMP OC! 0 _REC CR.REGION + !
        FALSE 0 EXIT
    THEN
    OC.SERIAL OC!
    _ENT CE.NEXT-BASE + @ _ENT CE.NEXT-LIMIT + @
    2DUP _OBJ-REGION-OK? 0= IF 2DROP FALSE _OBJ-CORRUPT EXIT THEN
    \ FILL at the base: the core has made nothing in its new region yet.
    OC.LIMIT OC!  DUP OC.BASE OC! DUP OC.BUMP OC!
    DUP _REC CR.FILL + !  _REC CR.REGION + !
    TRUE 0 ;

\ ---- The store log (section 7) ----

: _OBJ-LOG-HEAD@  ( -- n )   _ENT CE.LOG-HEAD + @ ;

\ The core's first ring, lent for reading and named in its record before
\ any TAIL counts entries in it.
: _OBJ-LOG-MAKE  ( -- ior )
    OBJ-LOG-ENTRIES @ 2 MAX _NEXT-POW2 DUP CELLS CHIP-READ _OBJ-ALLOT-REC
    ?DUP IF NIP NIP OBJ-E-NOMEM SWAP DROP EXIT THEN
    DUP OC.RING OC! _REC CR.LOG-RING + !
    DUP OC.CAP OC! _REC CR.LOG-CAP + ! 0 ;

\ Outside a window, once LM1 has drained a ring this core found full, the
\ core moves to one twice as large: the new ring's address and capacity
\ first, and only then a TAIL that counts entries in it.
: _OBJ-LOG-GROW  ( -- )
    OC.FULL OC@ 0= IF EXIT THEN
    _OBJ-LOG-HEAD@ OC.TAIL OC@ <> IF EXIT THEN
    OC.CAP OC@ 2* DUP CELLS CHIP-READ _OBJ-ALLOT-REC IF 2DROP EXIT THEN
    DUP OC.RING OC! _REC CR.LOG-RING + !
    DUP OC.CAP OC! _REC CR.LOG-CAP + !
    FALSE OC.FULL OC! ;

\ A full ring: TAIL stored, the port rung, and LM1 given the deadline of a
\ request to move LOG_HEAD, inside a window or outside one.  Past the
\ deadline the function fails (cause 5); a stand-in that adopts the heap
\ moves LOG_HEAD to TAIL, and the core goes on.  The stand-in drains a
\ full log at once.
: _OBJ-LOG-WAIT  ( -- ior )
    OC.TAIL OC@ _REC CR.TAIL + !
    _OBJ-STATE @ _S-STANDIN = IF OC.TAIL OC@ _ENT CE.LOG-HEAD + ! 0 EXIT THEN
    TRUE OC.FULL OC!
    _OBJ-PORT @ CHIP-RING
    _OBJ-LOG-HEAD@ CHIP-DEADLINE@
    BEGIN
        _OBJ-SERVES ?DUP IF NIP NIP EXIT THEN
        OVER _OBJ-LOG-HEAD@ <> IF 2DROP 0 EXIT THEN
        _OBJ-STATE @ _S-STANDIN = IF 2DROP OC.TAIL OC@ _ENT CE.LOG-HEAD + ! 0 EXIT THEN
        _CHIP-SERVICE
        OVER _OBJ-LOG-HEAD@ <> IF 2DROP 0 EXIT THEN
        DUP _CHIP-PAST? IF 5 _OBJ-FAIL ELSE DUP _CHIP-NAP THEN
    AGAIN ;

\ An entry for a reference stored at ADDR: the word first, then the entry,
\ and TAIL after both, whenever the ring is half full and at the close.
\ While the stand-in serves, no entry is made: a heap that is never
\ collected needs none, and neither does a restarted LM1 (section 13).
: _OBJ-LOG  ( addr -- ior )
    _OBJ-STATE @ _S-STANDIN = IF DROP 0 EXIT THEN
    OC.RING OC@ 0= IF _OBJ-LOG-MAKE ?DUP IF NIP EXIT THEN THEN
    BEGIN
        _OBJ-LOG-HEAD@ _REC CR.TAIL + @ U> IF DROP _OBJ-CORRUPT EXIT THEN
        OC.TAIL OC@ _OBJ-LOG-HEAD@ - OC.CAP OC@ U< 0=
    WHILE
        _OBJ-LOG-WAIT ?DUP IF NIP EXIT THEN
    REPEAT
    OC.TAIL OC@ OC.CAP OC@ 1- AND CELLS OC.RING OC@ + !
    OC.TAIL OC@ 1+ OC.TAIL OC!  TRUE OC.LOGGED OC!
    OC.TAIL OC@ _OBJ-LOG-HEAD@ - OC.CAP OC@ 2/ U< 0= IF
        OC.TAIL OC@ _REC CR.TAIL + !  _OBJ-PORT @ CHIP-RING
    THEN 0 ;

\ ---- Opening and closing ----

\ Sleep while the hold lasts, serving the port, until a signal or the
\ next millisecond.  The service acknowledges the port's doorbell before
\ the hold word is read again, so a ring at the hold's end is never lost.
: _OBJ-SLEEP  ( -- )
    _CHIP-SERVICE
    _OBJ-STATE @ _S-LM1 = IF _HOLD@ H-HELD AND IF MS@ 1+ IDLE-UNTIL THEN THEN ;

\ An outermost open (section 3, steps 1 to 4).  A hold found overdue fails
\ the function (cause 4), and the open then tries again under whichever
\ engine the rule leaves serving.
: _OBJ-OPEN-OUTER  ( -- ior )
    _OBJ-LOG-GROW
    BEGIN
        _OBJ-SERVES ?DUP IF
            W-CLOSED _WINDOW!  _OBJ-STATE @ _S-LOST = IF _OBJ-RETURN? THEN EXIT
        THEN
        W-OPEN _WINDOW!
        _HOLD@
        DUP H-FAILED AND IF DROP W-CLOSED _WINDOW! 1 _OBJ-FAIL OBJ-E-FAILED EXIT THEN
        DUP H-HELD AND 0= IF
            1 OC.DEPTH OC!
            3 RSHIFT DUP OC.SEEN OC@ = IF DROP 0 EXIT THEN
            \ EPOCH never moves back.
            DUP OC.SEEN OC@ U< OC.SEEN OC@ -1 <> AND IF
                DROP 0 OC.DEPTH OC! W-CLOSED _WINDOW! _OBJ-CORRUPT EXIT
            THEN
            \ A hold has ended since the last open: take the region LM1 left.
            OC.SEEN OC!  _OBJ-TAKE-NEXT NIP ?DUP IF
                0 OC.DEPTH OC! W-CLOSED _WINDOW! _OBJ-RETURN? EXIT
            THEN
            0 EXIT
        THEN
        W-WAITING _WINDOW!  _OBJ-PORT @ CHIP-RING
        _HOLD@ DUP H-HELD AND IF
            _OBJ-OVERDUE? IF 4 _OBJ-FAIL ELSE _OBJ-SLEEP THEN
        ELSE DROP THEN
        DROP
    AGAIN ;

\ An outermost close (section 3): FILL and TAIL first, then CLOSED, then
\ a ring if a hold waits.  While the stand-in serves, the core's log is
\ drained as it closes, and a heap that nothing reaches any more is
\ dropped (section 13).
: _OBJ-CLOSE-OUTER  ( -- )
    _OBJ-STATE @ _S-LM1 _S-LOST WITHIN IF
        OC.MADE OC@ IF OC.BUMP OC@ _REC CR.FILL + !  FALSE OC.MADE OC! THEN
        OC.LOGGED OC@ IF OC.TAIL OC@ _REC CR.TAIL + !  FALSE OC.LOGGED OC! THEN
        W-CLOSED _WINDOW!
        _OBJ-STATE @ _S-LM1 = IF _HOLD@ H-HELD AND IF _OBJ-PORT @ CHIP-RING THEN EXIT THEN
        _OBJ-AWAIT-DECISION
        _OBJ-STATE @ _S-STANDIN = IF
            _REC CR.TAIL + @ _ENT CE.LOG-HEAD + !  _SI-DROP? EXIT
        THEN
    THEN
    _OBJ-STATE @ _S-LOST = IF W-CLOSED _WINDOW! _OBJ-RETURN? THEN ;

: OBJ-OPEN  ( -- ior )
    _OBJ-SERVES ?DUP IF EXIT THEN
    OC.DEPTH OC@ IF OC.DEPTH OC@ 1+ OC.DEPTH OC! 0 EXIT THEN
    _OBJ-OPEN-OUTER ;

: OBJ-CLOSE  ( -- )
    OC.DEPTH OC@ 0= IF EXIT THEN
    OC.DEPTH OC@ 1- DUP OC.DEPTH OC! IF EXIT THEN
    _OBJ-CLOSE-OUTER ;

\ Run XT in a window, closing it on return or exception; a failed open
\ throws its status.
: OBJ-WITHIN  ( i*x xt -- j*x )
    OBJ-OPEN ?DUP IF NIP THROW THEN
    CATCH OBJ-CLOSE THROW ;

\ Let a waiting hold pass: true when one may have, and every reference
\ read before is then invalid.
: OBJ-POLL  ( -- flag )
    OC.DEPTH OC@ 0= IF FALSE EXIT THEN
    _OBJ-SERVES IF FALSE EXIT THEN
    _HOLD@ H-HELD AND 0= IF FALSE EXIT THEN
    OC.DEPTH OC@ >R
    _OBJ-CLOSE-OUTER  0 OC.DEPTH OC!
    _OBJ-OPEN-OUTER ?DUP IF R> DROP THROW THEN
    R> OC.DEPTH OC!  TRUE ;

\ KDOS's QUIT callback, then the aborting core's window closed: ABORT and
\ QUIT reset the return stack, where no close survives.
: _OBJ-QUIT  ( -- )
    _KDOS-QUIT
    OC.DEPTH OC@ IF 1 OC.DEPTH OC! OBJ-CLOSE THEN ;
' _OBJ-QUIT QUIT-XT!

\ ---- Regions (section 8) ----

\ A region holding at least BYTES: FILL stored, then a REGION request.
: _OBJ-REGION  ( bytes -- ior )
    OC.BASE OC@ IF OC.BUMP OC@ _REC CR.FILL + ! THEN
    >R _OP-REGION 0 0 R@ _OBJ-ASK ?DUP IF NIP R> DROP EXIT THEN
    DUP CHIP-OK = IF
        DROP _OBJ-TAKE-NEXT ?DUP IF NIP R> DROP EXIT THEN
        0= IF R> DROP _OBJ-CORRUPT EXIT THEN
        OC.LIMIT OC@ OC.BASE OC@ - R> U< IF _OBJ-CORRUPT EXIT THEN
        0 EXIT
    THEN
    R> DROP
    DUP OBJ-NO-MEMORY = IF DROP OBJ-E-NOMEM EXIT THEN
    DROP _HOLD@ H-FAILED AND IF 1 _OBJ-FAIL THEN OBJ-E-FAILED ;

\ BYTES at the region's next free byte, asking for a region when they do
\ not fit.
: _OBJ-ALLOT  ( bytes -- addr ior )
    OC.BASE OC@ IF
        OC.BUMP OC@ OVER + OC.LIMIT OC@ U> 0= IF
            OC.BUMP OC@ TUCK + OC.BUMP OC!  TRUE OC.MADE OC!  0 EXIT
        THEN
    THEN
    DUP _OBJ-REGION ?DUP IF NIP 0 SWAP EXIT THEN
    OC.BUMP OC@ TUCK + OC.BUMP OC!  TRUE OC.MADE OC!  0 ;

\ Whether ADDR lies in this core's current region, whose objects the hold
\ that retires it traces whole.
: _OBJ-IN-REGION?  ( addr -- flag )
    OC.BASE OC@ DUP 0= IF 2DROP FALSE EXIT THEN
    - OC.LIMIT OC@ OC.BASE OC@ - U< ;

\ =====================================================================
\  Reading, inside a window (sections 5 and 6)
\ =====================================================================

\ Field I, unchecked: rule 1's direct read.
: OBJ@  ( r i -- t )   _FIELD @ ;

: OBJ-SHAPE@  ( r -- shape ior )
    _OBJ-IN ?DUP IF NIP 0 SWAP EXIT THEN
    _OBJ-HEADER ?DUP IF NIP 0 SWAP EXIT THEN H-SHAPE 0 ;

\ A vector's elements, a bytevector's bytes, or a record's tagged fields.
: OBJ-LENGTH  ( r -- n ior )
    _OBJ-IN ?DUP IF NIP 0 SWAP EXIT THEN
    DUP _OBJ-HEADER ?DUP IF NIP NIP 0 SWAP EXIT THEN
    H-SUB K-CONS = IF DROP 0 OBJ-E-KIND EXIT THEN
    0 _FIELD @ 2/ 0 ;

: _OBJ-CONS-FIELD  ( r i -- t ior )
    _OBJ-IN ?DUP IF NIP NIP 0 SWAP EXIT THEN
    OVER _OBJ-HEADER ?DUP IF NIP NIP NIP 0 SWAP EXIT THEN
    DUP H-SUB K-CONS <> SWAP H-SIZE 2 <> OR IF 2DROP 0 OBJ-E-KIND EXIT THEN
    _FIELD @ 0 ;
: OBJ-CAR  ( r -- t ior )   0 _OBJ-CONS-FIELD ;
: OBJ-CDR  ( r -- t ior )   1 _OBJ-CONS-FIELD ;

\ The address of a record's raw word J, after its tagged fields.
: _OBJ-RAW-ADDR  ( r j -- addr ior )
    OVER _OBJ-HEADER ?DUP IF NIP NIP NIP 0 SWAP EXIT THEN
    DUP H-SUB K-RECORD <> IF DROP 2DROP 0 OBJ-E-KIND EXIT THEN
    H-SIZE 1- 2 PICK 0 _FIELD @ 2/ -
    OVER U> 0= IF 2DROP 0 OBJ-E-RANGE EXIT THEN
    OVER 0 _FIELD @ 2/ 1+ + _FIELD 0 ;

: OBJ-RAW@  ( r j -- x ior )
    _OBJ-IN ?DUP IF NIP NIP 0 SWAP EXIT THEN
    _OBJ-RAW-ADDR ?DUP IF EXIT THEN @ 0 ;

\ Copy a bytevector's bytes into the buffer, as many as fit.
: OBJ>SPAN  ( r buf len -- n ior )
    _OBJ-IN ?DUP IF >R 2DROP DROP 0 R> EXIT THEN
    2 PICK _OBJ-HEADER ?DUP IF >R DROP 2DROP DROP 0 R> EXIT THEN
    H-SUB K-BYTES <> IF 2DROP DROP 0 OBJ-E-KIND EXIT THEN
    2 PICK 0 _FIELD @ 2/ MIN
    >R SWAP 1 _FIELD SWAP R@ MOVE R> 0 ;

\ =====================================================================
\  Writing, inside a window (section 7)
\ =====================================================================

\ Whether field I of R is a tagged field a store may write: a cons's car
\ or cdr, a vector's element, a record's tagged field, never a header, a
\ record's count or a length.
: _OBJ-TAGGED-FIELD?  ( r i -- ior )
    OVER _OBJ-HEADER ?DUP IF NIP NIP NIP EXIT THEN
    DUP H-SUB K-CONS = IF DROP NIP 2 U< IF 0 ELSE OBJ-E-RANGE THEN EXIT THEN
    DUP H-SUB K-VECTOR = IF H-SIZE 1 SWAP WITHIN NIP IF 0 ELSE OBJ-E-RANGE THEN EXIT THEN
    DUP H-SUB K-RECORD = IF
        DROP OVER 0 _FIELD @ 2/ 1+ 1 SWAP WITHIN NIP IF 0 ELSE OBJ-E-RANGE THEN EXIT
    THEN
    DROP 2DROP OBJ-E-KIND ;

\ Store a tagged word into field I, logging a reference unless the object
\ lies in this core's current region.
: OBJ!  ( t r i -- ior )
    _OBJ-IN ?DUP IF NIP NIP NIP EXIT THEN
    2DUP _OBJ-TAGGED-FIELD? ?DUP IF NIP NIP NIP EXIT THEN
    2 PICK _OBJ-VALUE? ?DUP IF NIP NIP NIP EXIT THEN
    _FIELD 2DUP !
    SWAP _REF? IF
        DUP _OBJ-IN-REGION? IF DROP 0 ELSE _OBJ-LOG THEN
    ELSE DROP 0 THEN ;

: OBJ-RAW!  ( x r j -- ior )
    _OBJ-IN ?DUP IF NIP NIP NIP EXIT THEN
    _OBJ-RAW-ADDR ?DUP IF NIP NIP EXIT THEN ! 0 ;

\ Copy a span's bytes into a bytevector from byte AT on.
: OBJ-BYTES!  ( src len r at -- ior )
    _OBJ-IN ?DUP IF >R 2DROP 2DROP R> EXIT THEN
    OVER _OBJ-HEADER ?DUP IF >R DROP 2DROP 2DROP R> EXIT THEN
    H-SUB K-BYTES <> IF 2DROP 2DROP OBJ-E-KIND EXIT THEN
    2 PICK OVER + 2 PICK 0 _FIELD @ 2/ U> IF 2DROP 2DROP OBJ-E-RANGE EXIT THEN
    SWAP 1 _FIELD + SWAP MOVE 0 ;

\ =====================================================================
\  Making objects, inside a window (sections 5 and 8)
\ =====================================================================

: _HDR  ( sub size shape -- h )   24 LSHIFT SWAP 8 LSHIFT OR SWAP 3 LSHIFT OR 7 OR ;

: OBJ-CONS  ( car cdr -- r ior )
    _OBJ-IN ?DUP IF NIP NIP 0 SWAP EXIT THEN
    OVER _OBJ-VALUE? ?DUP IF NIP NIP 0 SWAP EXIT THEN
    DUP _OBJ-VALUE? ?DUP IF NIP NIP 0 SWAP EXIT THEN
    24 _OBJ-ALLOT ?DUP IF NIP NIP NIP 0 SWAP EXIT THEN
    K-CONS 2 _SH-CONS @ _HDR OVER !
    TUCK 16 + !  TUCK 8 + !  3 OR 0 ;

\ A header's size counts up to 65,535 fields, so a vector holds at most
\ 65,534 elements until LM1's extended header is defined (section 16).
: OBJ-VECTOR  ( fill n -- r ior )
    _OBJ-IN ?DUP IF NIP NIP 0 SWAP EXIT THEN
    DUP 0xFFFE U> IF 2DROP 0 OBJ-E-RANGE EXIT THEN
    OVER _OBJ-VALUE? ?DUP IF NIP NIP 0 SWAP EXIT THEN
    DUP 2 + CELLS _OBJ-ALLOT ?DUP IF NIP NIP NIP 0 SWAP EXIT THEN
    K-VECTOR 2 PICK 1+ _SH-VECTOR @ _HDR OVER !
    OVER 2* OVER 8 + !
    SWAP 0 ?DO 2DUP I 2 + CELLS + ! LOOP
    NIP 1 OR 0 ;

: _OBJ-BYTEVECTOR  ( src len shape -- r ior )
    >R
    _OBJ-IN ?DUP IF NIP NIP 0 SWAP R> DROP EXIT THEN
    DUP 7 + 3 RSHIFT 1+
    DUP 0xFFFF U> IF DROP 2DROP 0 OBJ-E-RANGE R> DROP EXIT THEN
    DUP 1+ CELLS _OBJ-ALLOT ?DUP IF NIP NIP NIP NIP 0 SWAP R> DROP EXIT THEN
    OC.TMP OC!
    K-BYTES SWAP R> _HDR OC.TMP OC@ !
    DUP 2* OC.TMP OC@ 8 + !
    DUP IF 0 OC.TMP OC@ 16 + 2 PICK 1- 3 RSHIFT CELLS + ! THEN
    OC.TMP OC@ 16 + SWAP MOVE
    OC.TMP OC@ 1 OR 0 ;
: OBJ-BYTES   ( src len -- r ior )   _SH-BYTES @ _OBJ-BYTEVECTOR ;
: OBJ-STRING  ( src len -- r ior )   _SH-STRING @ _OBJ-BYTEVECTOR ;

\ A record of a registered shape: nil in its tagged fields, zero in its
\ raw words.
: OBJ-RECORD  ( shape -- r ior )
    _OBJ-IN ?DUP IF NIP 0 SWAP EXIT THEN
    DUP _OBJ-KIND-DESC ?DUP 0= IF DROP 0 OBJ-E-KIND EXIT THEN
    DUP @ SWAP 8 + @
    2DUP + 1+ DUP 1+ CELLS _OBJ-ALLOT ?DUP IF NIP NIP NIP NIP NIP 0 SWAP EXIT THEN
    OC.TMP OC!
    K-RECORD SWAP 4 PICK _HDR OC.TMP OC@ !
    OVER 2* OC.TMP OC@ 8 + !
    OVER 0 ?DO _NIL OC.TMP OC@ I 2 + CELLS + ! LOOP
    SWAP 2 + SWAP 0 ?DO 0 OC.TMP OC@ 2 PICK I + CELLS + ! LOOP
    2DROP OC.TMP OC@ 1 OR 0 ;

\ =====================================================================
\  Handles and owners (section 4)
\ =====================================================================

: _OW'  ( o -- addr )   1- _OW * _OBJ-OWNERS @ + ;

: _OBJ-OWNER-OK?  ( id gen -- ior )   0> SWAP 0> AND IF 0 ELSE OBJ-E-OWNER THEN ;

\ The owner (index + 1) the token names, or 0.
: _OBJ-OWNER-FIND  ( id gen -- o | 0 )
    _OBJ-OWNER-N @ 0 ?DO
        I _OW * _OBJ-OWNERS @ + DUP @ 3 PICK = SWAP 8 + @ 2 PICK = AND IF
            2DROP I 1+ UNLOOP EXIT
        THEN
    LOOP 2DROP 0 ;

\ A free entry of the owner table, which doubles when full.  The caller
\ holds OBJ-LOCK.
: _OBJ-OWNER-MAKE  ( id gen -- o | 0 )
    0 0 _OBJ-OWNER-FIND ?DUP 0= IF
        _OBJ-OWNER-N @ _OBJ-OWNER-CAP @ = IF
            _OBJ-OWNER-CAP @ 2* 16 MAX DUP _OW * _CHIP-PRIVATE IF 2DROP 2DROP 0 EXIT THEN
            _OBJ-OWNERS @ ?DUP IF OVER _OBJ-OWNER-N @ _OW * MOVE
                _OBJ-OWNERS @ _OBJ-OWNER-CAP @ _OW * XMEM-FREE-BLOCK THEN
            _OBJ-OWNERS !  _OBJ-OWNER-CAP !
        THEN
        _OBJ-OWNER-N @ 1+ DUP _OBJ-OWNER-N !
    THEN
    >R  R@ _OW' 8 + !  R@ _OW' !  0 R@ _OW' 16 + !  0 R@ _OW' 24 + !  R> ;

\ The slots: a new segment when every slot is in use, zeroed and listed
\ in the directory before its first slot is used.  The 32-bit index is the
\ only bound.  The caller holds OBJ-LOCK.
: _OBJ-GROW-TABLE  ( -- ior )
    _HD-SEGS DUP 64 = IF DROP OBJ-E-NOMEM EXIT THEN
    _HD-FIRST OVER LSHIFT
    _OBJ-SLOTS @ OVER + 0xFFFFFFFF U> IF 2DROP OBJ-E-NOMEM EXIT THEN
    DUP CELLS CHIP-READ-WRITE _OBJ-ALLOT-REC IF DROP 2DROP OBJ-E-NOMEM EXIT THEN
    OVER _HS * _CHIP-PRIVATE IF 2DROP 2DROP OBJ-E-NOMEM EXIT THEN
    3 PICK CELLS _OBJ-SIDE + !
    2 PICK CELLS _OBJ-HD @ 16 + + !
    OVER 1+ _OBJ-HD @ 8 + !
    _OBJ-SLOTS @ TUCK + DUP _OBJ-SLOTS !
    BEGIN 2DUP < WHILE
        1- DUP _OBJ-FREE-SLOT @ SWAP HS.NEXT HS!  DUP 1+ _OBJ-FREE-SLOT !
    REPEAT
    2DROP DROP 0 ;

: _OBJ-TAKE-SLOT  ( -- index ior )
    _OBJ-FREE-SLOT @ 0= IF _OBJ-GROW-TABLE ?DUP IF 0 SWAP EXIT THEN THEN
    _OBJ-FREE-SLOT @ 1-  DUP HS.NEXT HS@ _OBJ-FREE-SLOT !
    DUP HS.GEN HS@ 0= IF 1 OVER HS.GEN HS! THEN 0 ;

\ The slot joins its owner's list, newest first, with the owner's next
\ serial.  The caller holds OBJ-LOCK.
: _OBJ-LINK  ( index o -- )
    2DUP SWAP HS.OWNER HS!
    DUP _OW' 24 + DUP @ DUP 1+ ROT ! 2 PICK HS.SERIAL HS!
    DUP _OW' 16 + @
    DUP 3 PICK HS.NEXT HS!  0 3 PICK HS.PREV HS!
    ?DUP IF 2 PICK 1+ SWAP 1- HS.PREV HS! THEN
    SWAP 1+ SWAP _OW' 16 + ! ;

\ Release a slot: out of its owner's list, freed inside the window, its
\ generation raised.  A slot whose generation reaches 2^32 - 1 is retired.
\ The caller holds OBJ-LOCK.
: _OBJ-RELEASE  ( index -- )
    >R
    R@ HS.NEXT HS@  R@ HS.PREV HS@
    DUP IF OVER SWAP 1- HS.NEXT HS! ELSE DROP DUP R@ HS.OWNER HS@ _OW' 16 + ! THEN
    ?DUP IF R@ HS.PREV HS@ SWAP 1- HS.PREV HS! THEN
    0 R@ _SLOT !
    0 R@ HS.OWNER HS!  -1 _OBJ-LIVE +!
    R@ HS.GEN HS@ 1+ DUP R@ HS.GEN HS!
    0xFFFFFFFF <> IF _OBJ-FREE-SLOT @ R@ HS.NEXT HS!  R@ 1+ _OBJ-FREE-SLOT ! THEN
    R> DROP ;

\ A handle's slot, or OBJ-E-STALE: an index beyond the table, a free slot,
\ or another generation.
: _OBJ-CHECK  ( h -- index ior )
    DUP 0xFFFFFFFF AND SWAP 32 RSHIFT
    OVER _OBJ-SLOTS @ U< 0= IF 2DROP 0 OBJ-E-STALE EXIT THEN
    OVER HS.OWNER HS@ 0= IF 2DROP 0 OBJ-E-STALE EXIT THEN
    OVER HS.GEN HS@ <> IF DROP 0 OBJ-E-STALE EXIT THEN 0 ;

\ A handle owned by the token, for a reference or for nil.
: OBJ-HANDLE  ( t id gen -- h ior )
    _OBJ-IN ?DUP IF >R DROP 2DROP 0 R> EXIT THEN
    2DUP _OBJ-OWNER-OK? ?DUP IF >R DROP 2DROP 0 R> EXIT THEN
    2 PICK _NIL <> IF 2 PICK _OBJ-REF-CHECK NIP ?DUP IF >R DROP 2DROP 0 R> EXIT THEN THEN
    OBJ-LOCK LOCK
    2DUP _OBJ-OWNER-FIND ?DUP 0= IF 2DUP _OBJ-OWNER-MAKE THEN
    ?DUP 0= IF OBJ-LOCK UNLOCK DROP 2DROP 0 OBJ-E-NOMEM EXIT THEN
    NIP NIP
    _OBJ-TAKE-SLOT ?DUP IF OBJ-LOCK UNLOCK >R 2DROP DROP 0 R> EXIT THEN
    TUCK SWAP _OBJ-LINK  1 _OBJ-LIVE +!
    OBJ-LOCK UNLOCK
    2DUP _SLOT !
    OVER _NIL <> IF DUP _SLOT _OBJ-LOG ?DUP IF NIP NIP 0 SWAP EXIT THEN THEN
    NIP DUP HS.GEN HS@ 32 LSHIFT OR 0 ;

\ The object the handle names; OBJ-E-KIND while it names none.
: OBJ-GET  ( h -- r ior )
    _OBJ-IN ?DUP IF NIP 0 SWAP EXIT THEN
    _OBJ-CHECK ?DUP IF NIP 0 SWAP EXIT THEN
    _SLOT @ DUP _NIL = IF DROP 0 OBJ-E-KIND EXIT THEN
    OBJ>REF ;

: OBJ-SET  ( r h -- ior )
    _OBJ-IN ?DUP IF NIP NIP EXIT THEN
    _OBJ-CHECK ?DUP IF NIP NIP EXIT THEN
    OVER _NIL <> IF OVER _OBJ-REF-CHECK NIP ?DUP IF NIP NIP EXIT THEN THEN
    _SLOT 2DUP !  SWAP _NIL <> IF _OBJ-LOG ELSE DROP 0 THEN ;

\ Release one handle, in a window of its own when called outside one.
: OBJ-DROP  ( h -- ior )
    _OBJ-SERVES ?DUP IF NIP EXIT THEN
    _OBJ-CHECK ?DUP IF NIP EXIT THEN
    OC.DEPTH OC@ 0= DUP IF OBJ-OPEN ?DUP IF NIP NIP EXIT THEN THEN
    OBJ-LOCK LOCK
    OVER HS.OWNER HS@ IF SWAP _OBJ-RELEASE ELSE NIP THEN
    OBJ-LOCK UNLOCK
    IF OBJ-CLOSE THEN 0 ;

\ The serial the owner's next handle takes.
: OBJ-OWNER-MARK  ( id gen -- mark )
    OBJ-READY? 0= IF 2DROP 0 EXIT THEN
    _OBJ-OWNER-FIND ?DUP IF _OW' 24 + @ ELSE 0 THEN ;

: _OBJ-RELEASE-SINCE  ( mark o -- )
    BEGIN
        DUP _OW' 16 + @ DUP IF 1- HS.SERIAL HS@ 2 PICK U< 0= ELSE DROP FALSE THEN
    WHILE
        DUP _OW' 16 + @ 1- _OBJ-RELEASE
    REPEAT 2DROP ;

\ Release the owner's handles made since the mark.  Once the heap is lost
\ releasing succeeds and does nothing.
: OBJ-OWNER-RELEASE-TO  ( mark id gen -- ior )
    _OBJ-STATE @ _S-LOST < 0= IF DROP 2DROP 0 EXIT THEN
    _OBJ-SERVES ?DUP IF NIP NIP NIP EXIT THEN
    2DUP _OBJ-OWNER-OK? ?DUP IF NIP NIP NIP EXIT THEN
    _OBJ-OWNER-FIND ?DUP 0= IF DROP 0 EXIT THEN
    OC.DEPTH OC@ 0= DUP IF OBJ-OPEN IF 2DROP DROP 0 EXIT THEN THEN
    >R OBJ-LOCK LOCK _OBJ-RELEASE-SINCE OBJ-LOCK UNLOCK
    R> IF OBJ-CLOSE THEN 0 ;

\ Release every handle the owner holds, in as many short windows as it
\ needs, outside a window; the owner's entry is then free.
: OBJ-OWNER-RELEASE  ( id gen -- ior )
    _OBJ-STATE @ _S-LOST < 0= IF 2DROP 0 EXIT THEN
    _OBJ-SERVES ?DUP IF NIP NIP EXIT THEN
    OC.DEPTH OC@ IF 2DROP OBJ-E-WINDOW EXIT THEN
    2DUP _OBJ-OWNER-OK? ?DUP IF NIP NIP EXIT THEN
    _OBJ-OWNER-FIND ?DUP 0= IF 0 EXIT THEN
    \ The owner's entry is freed inside the last window, since the close
    \ that ends it may drop a heap nothing reaches, owner table and all.
    BEGIN
        OBJ-OPEN IF DROP 0 EXIT THEN
        OBJ-LOCK LOCK
        32 0 DO DUP _OW' 16 + @ ?DUP IF 1- _OBJ-RELEASE ELSE LEAVE THEN LOOP
        DUP _OW' 16 + @ 0= DUP IF 0 2 PICK _OW' !  0 2 PICK _OW' 8 + ! THEN
        OBJ-LOCK UNLOCK
        OBJ-CLOSE
    UNTIL DROP 0 ;

\ =====================================================================
\  Kinds and collections, outside a window (sections 8 and 10)
\ =====================================================================

\ Register a record kind.  The description is copied into memory lent for
\ reading, which the registry keeps; LM1 checks it and gives the ID, and
\ the registry holds the kind before any core uses the ID.  A description
\ LM1 refuses gives OBJ-E-KIND, with LM1's status in OBJ-STATUS.
: OBJ-STATUS  ( -- status )   OC.STATUS OC@ ;
: OBJ-SHAPE  ( desc len -- shape ior )
    _OBJ-OUT ?DUP IF NIP NIP 0 SWAP EXIT THEN
    DUP 24 < IF 2DROP 0 OBJ-E-RANGE EXIT THEN
    DUP CHIP-READ _OBJ-ALLOT-REC IF DROP 2DROP 0 OBJ-E-NOMEM EXIT THEN
    >R TUCK R@ SWAP MOVE
    _OP-SHAPE R@ ROT 0 _OBJ-ASK ?DUP IF R> DROP NIP 0 SWAP EXIT THEN
    DUP CHIP-OK <> IF
        R> DROP
        DUP OBJ-NO-MEMORY = IF DROP 0 OBJ-E-NOMEM EXIT THEN
        CHIP-FAILED = IF 0 OBJ-E-FAILED ELSE 0 OBJ-E-KIND THEN EXIT
    THEN
    DROP OC.ARG0 OC@ R>
    OVER _OBJ-KIND-DESC IF DROP 0 EXIT THEN
    OBJ-LOCK LOCK OVER SWAP _OBJ-SR MC.SHAPES _OBJ-LIST-ADD OBJ-LOCK UNLOCK ;

\ Ask for a collection: 0 the young objects, 1 the whole shared heap, 2
\ the whole heap moving every object it can.  OBJ-COLLECTED then gives
\ the reply's live bytes and epoch.
: OBJ-COLLECT  ( how -- ior )
    _OBJ-OUT ?DUP IF NIP EXIT THEN
    >R _OP-COLLECT 0 0 R> _OBJ-ASK ?DUP IF NIP EXIT THEN
    DUP CHIP-OK = IF DROP 0 EXIT THEN
    CHIP-FAILED = IF _HOLD@ H-FAILED AND IF 1 _OBJ-FAIL THEN OBJ-E-FAILED ELSE OBJ-E-KIND THEN ;
: OBJ-COLLECTED  ( -- live epoch )   OC.ARG0 OC@ OC.ARG1 OC@ ;

\ The bytes of lendable memory the function holds, for its owner checks.
: OBJ-MEMORY  ( -- u )   _OBJ-PORT @ 0< IF 0 EXIT THEN _OBJ-OWNER _OBJ-PORT @ CHIP-LENT-BYTES ;

\ =====================================================================
\  Sandbox execution (class 2, version 1; docs/chiplet-link.md s8)
\ =====================================================================

2 CONSTANT SANDBOX-CLASS
4 CONSTANT _SBOX-OWNER

0x100 CONSTANT LSBOX-OP-RUN

8 CONSTANT _LS-MAX
10 CELLS CONSTANT _LS-SLOT-SZ
0 CONSTANT LS.STATE     \ 0 free, 1 pending, 2 done, 3 cancelling
1 CONSTANT LS.TAG
2 CONSTANT LS.REQ-OFF
3 CONSTANT LS.REQ-SZ
4 CONSTANT LS.OUT-OFF
5 CONSTANT LS.OUT-SZ
6 CONSTANT LS.OUT-LEN
7 CONSTANT LS.CLASS
8 CONSTANT LS.DETAIL
9 CONSTANT LS.STATUS

VARIABLE _LS-READY      FALSE _LS-READY !
VARIABLE _LS-PORT       -1 _LS-PORT !
VARIABLE _LS-PAIR       0 _LS-PAIR !
VARIABLE _LS-MEM        0 _LS-MEM !
VARIABLE _LS-MEM-LEN    0 _LS-MEM-LEN !
VARIABLE _LS-GRANT-REC  0 _LS-GRANT-REC !
VARIABLE _LS-NEXT-TAG   0 _LS-NEXT-TAG !

CREATE _LS-SLOTS  _LS-MAX _LS-SLOT-SZ * ALLOT
_LS-SLOTS _LS-MAX _LS-SLOT-SZ * 0 FILL
: _LS-SLOT  ( i -- addr )   _LS-SLOT-SZ * _LS-SLOTS + ;
: LS@  ( slot field -- x )   CELLS + @ ;
: LS!  ( x slot field -- )   CELLS + ! ;

: LSBOX-READY?  ( -- flag )
    _LS-READY @ 0<> DUP IF DROP _LS-PORT @ CHIP-UP? THEN ;

: LSBOX-MEM  ( -- addr len )
    LSBOX-READY? IF _LS-MEM @ _LS-MEM-LEN @ ELSE 0 0 THEN ;

\ Find slot matching TAG (state != 0), or 0.  Caller holds CHIP-LOCK.
: _LS-FIND  ( tag -- slot | 0 )
    DUP 0= IF EXIT THEN
    _LS-MAX 0 ?DO
        I _LS-SLOT DUP LS.STATE LS@ IF
            DUP LS.TAG LS@ 2 PICK = IF NIP UNLOOP EXIT THEN
        THEN DROP
    LOOP DROP 0 ;

\ Whether [q0, q1) overlaps [s0, s0 + slen) when slen != 0.
: _LS-SPAN-HIT?  ( q0 q1 s0 slen -- flag )
    DUP 0= IF 2DROP 2DROP FALSE EXIT THEN
    OVER +
    3 PICK SWAP U< -ROT SWAP U< AND NIP ;

\ Whether [q0, q1) overlaps either reserved slice of SLOT.
: _LS-SLOT-MEETS?  ( q0 q1 slot -- flag )
    DUP LS.STATE LS@ 0= IF DROP 2DROP FALSE EXIT THEN
    >R
    2DUP R@ LS.REQ-OFF LS@ R@ LS.REQ-SZ LS@ _LS-SPAN-HIT? IF
        R> DROP 2DROP TRUE EXIT
    THEN
    R@ LS.OUT-OFF LS@ R> LS.OUT-SZ LS@ _LS-SPAN-HIT? ;

\ Whether [off, off + need) overlaps any reserved req or out slice.
\ Caller holds CHIP-LOCK.
: _LS-MEETS?  ( off need -- flag )
    OVER +
    _LS-MAX 0 ?DO
        2DUP I _LS-SLOT _LS-SLOT-MEETS? IF 2DROP TRUE UNLOOP EXIT THEN
    LOOP 2DROP FALSE ;

\ Whether [off, off + need) lies inside [0, _LS-MEM-LEN) and is free.
: _LS-FIT-AT?  ( need off -- flag )
    2DUP + DUP 2 PICK U< IF DROP 2DROP FALSE EXIT THEN
    _LS-MEM-LEN @ U> IF 2DROP FALSE EXIT THEN
    SWAP _LS-MEETS? 0= ;

\ First-fit 64-byte-aligned offset in [_LS-MEM, _LS-MEM + _LS-MEM-LEN).
\ Caller holds CHIP-LOCK.
: _LS-FIT  ( need -- off ok )
    DUP 0= IF DROP 0 TRUE EXIT THEN
    DUP _LS-MEM-LEN @ U> IF DROP 0 FALSE EXIT THEN
    DUP 0 _LS-FIT-AT? IF DROP 0 TRUE EXIT THEN
    _LS-MAX 0 ?DO
        I _LS-SLOT DUP LS.STATE LS@ IF
            DUP LS.REQ-SZ LS@ IF
                2DUP DUP LS.REQ-OFF LS@ SWAP LS.REQ-SZ LS@ +
                TUCK _LS-FIT-AT? IF NIP NIP TRUE UNLOOP EXIT THEN DROP
            THEN
            DUP LS.OUT-SZ LS@ IF
                2DUP DUP LS.OUT-OFF LS@ SWAP LS.OUT-SZ LS@ +
                TUCK _LS-FIT-AT? IF NIP NIP TRUE UNLOOP EXIT THEN DROP
            THEN
        THEN DROP
    LOOP DROP 0 FALSE ;

: _LS-ON-REPLY  ( entry pair -- )
    DROP
    CHIP-LOCK LOCK
    DUP E.TAG E@ _LS-FIND ?DUP IF
        DUP LS.STATE LS@ 3 = IF
            _LS-SLOT-SZ 0 FILL DROP
        ELSE
            DUP LS.STATE LS@ 1 = IF
                OVER E.OUT-LEN E@ OVER LS.OUT-SZ LS@ U> IF
                    0 OVER LS.OUT-LEN LS!
                    0 OVER LS.CLASS LS!
                    0 OVER LS.DETAIL LS!
                    CHIP-FAILED OVER LS.STATUS LS!
                ELSE
                    OVER E.OUT-LEN E@ OVER LS.OUT-LEN LS!
                    OVER E.ARG0 E@ OVER LS.CLASS LS!
                    OVER E.ARG1 E@ OVER LS.DETAIL LS!
                    OVER E-STATUS  OVER LS.STATUS LS!
                THEN
                0 OVER LS.REQ-SZ LS!
                2 SWAP LS.STATE LS!
                DROP
            ELSE 2DROP THEN
        THEN
    ELSE DROP THEN
    CHIP-LOCK UNLOCK ;

: _LS-PORT-FAILED  ( cause port -- )
    NIP _LS-PORT @ <> IF EXIT THEN
    FALSE _LS-READY ! ;
' _LS-PORT-FAILED _CHIP-FAILED-HOOKS _CHIP-ADD-HOOK

: _LS-PORT-RESET  ( port -- )
    _LS-PORT @ <> IF EXIT THEN
    FALSE _LS-READY !
    _LS-PAIR @ ?DUP IF DUP CHIP-UNSERVE-PAIR _PAIR-SIZE XMEM-FREE-BLOCK THEN
    0 _LS-PAIR !
    _SBOX-OWNER _LS-PORT @ CHIP-UNLEND-OWNER
    0 _LS-MEM !  0 _LS-MEM-LEN !  0 _LS-GRANT-REC !
    CHIP-LOCK LOCK
    _LS-SLOTS _LS-MAX _LS-SLOT-SZ * 0 FILL
    CHIP-LOCK UNLOCK
    -1 _LS-PORT ! ;
' _LS-PORT-RESET _CHIP-AFTER-HOOKS _CHIP-ADD-HOOK

VARIABLE _SO-ENTRY   VARIABLE _SO-PAIR   VARIABLE _SO-PORT
VARIABLE _SO-MEM     VARIABLE _SO-LEN

: _LSBOX-OFFER  ( entry pair -- )
    LSBOX-READY? IF CHIP-REFUSED -ROT CHIP-REPLY DROP EXIT THEN
    OVER E.ARG0 E@ 32 RSHIFT 1 <> IF CHIP-REFUSED -ROT CHIP-REPLY DROP EXIT THEN
    _SO-PAIR ! _SO-ENTRY !
    _SO-PAIR @ P.PORT P@ _SO-PORT !
    _SO-PORT @ CHIP-REGION DROP
    _SO-ENTRY @ E.ARG1 E@ 0xFFFFFFFF AND
    DUP 0= IF DROP 8 ELSE 1 MAX 64 MIN _NEXT-POW2 64 MIN THEN
    DUP COREID _SBOX-OWNER _SO-PORT @ CHIP-PAIR-MAKE IF
        DROP CHIP-REFUSED _SO-ENTRY @ _SO-PAIR @ CHIP-REPLY DROP EXIT
    THEN
    DUP _LS-PAIR !
    ['] _LS-ON-REPLY OVER P.ON-REPLY P!  DROP
    _SO-ENTRY @ E.OUT-LEN E@
    DUP 0= IF DROP 65536 ELSE 8192 MAX 131072 MIN _ROUND64 THEN
    DUP _SO-LEN !
    CHIP-READ-WRITE _SBOX-OWNER _SO-PORT @ CHIP-LEND-ALLOT IF
        DROP
        _LS-PAIR @ _PAIR-SIZE XMEM-FREE-BLOCK  0 _LS-PAIR !
        _SBOX-OWNER _SO-PORT @ CHIP-UNLEND-OWNER
        CHIP-REFUSED _SO-ENTRY @ _SO-PAIR @ CHIP-REPLY DROP EXIT
    THEN
    _SO-MEM !
    64 CHIP-READ _SBOX-OWNER _SO-PORT @ CHIP-LEND-ALLOT IF
        DROP
        _LS-PAIR @ _PAIR-SIZE XMEM-FREE-BLOCK  0 _LS-PAIR !
        _SBOX-OWNER _SO-PORT @ CHIP-UNLEND-OWNER
        CHIP-REFUSED _SO-ENTRY @ _SO-PAIR @ CHIP-REPLY DROP EXIT
    THEN
    _LS-PAIR @ OVER CHIP-PAIR-RECORD!
    _SO-MEM @ OVER 0x30 + !  _SO-LEN @ OVER 0x38 + !
    _LS-GRANT-REC !
    _LS-PAIR @ CHIP-SERVE-PAIR IF
        _LS-PAIR @ _PAIR-SIZE XMEM-FREE-BLOCK  0 _LS-PAIR !
        _SBOX-OWNER _SO-PORT @ CHIP-UNLEND-OWNER
        CHIP-REFUSED _SO-ENTRY @ _SO-PAIR @ CHIP-REPLY DROP EXIT
    THEN
    _SO-PORT @ _LS-PORT !
    _SO-MEM @ _LS-MEM !
    _SO-LEN @ _LS-MEM-LEN !
    CHIP-LOCK LOCK _LS-SLOTS _LS-MAX _LS-SLOT-SZ * 0 FILL CHIP-LOCK UNLOCK
    TRUE _LS-READY !
    CHIP-OK _SO-ENTRY @ CHIP-REPLY-BEGIN
    _LS-GRANT-REC @ OVER E.IN-ADDR E!  64 OVER E.IN-LEN E!
    _SO-PAIR @ CHIP-PUT DROP ;
' _LSBOX-OFFER SANDBOX-CLASS CHIP-CLASS!

: LSBOX-START  ( port -- ior )
    DUP CHIP-PRESENT? 0= OVER CHIP-UP? 0= OR IF DROP CHIP-E-ABSENT EXIT THEN
    CHIP-DEADLINE@
    BEGIN
        LSBOX-READY? _LS-PORT @ 3 PICK = AND IF 2DROP 0 EXIT THEN
        OVER CHIP-DOWN? IF 2DROP CHIP-E-ABSENT EXIT THEN
        _CHIP-SERVICE
        LSBOX-READY? _LS-PORT @ 3 PICK = AND IF 2DROP 0 EXIT THEN
        DUP _CHIP-PAST? IF 2DROP CHIP-E-TIMEOUT EXIT THEN
        DUP _CHIP-NAP
    AGAIN ;

: _LS-SERVE  ( -- )
    _CHIP-SERVICE
    LSBOX-READY? IF
        _LS-PAIR @ ?DUP IF
            CHIP-PAIR-SERVE IF 3 _LS-PORT @ CHIP-PORT-FAILED THEN
        THEN
    THEN ;

: _LS-RESERVE  ( req-sz out-sz -- slot ior )
    CHIP-LOCK LOCK
    0 _LS-MAX 0 ?DO
        I _LS-SLOT LS.STATE LS@ 0= IF DROP I _LS-SLOT LEAVE THEN
    LOOP
    DUP 0= IF DROP 2DROP CHIP-LOCK UNLOCK 0 CHIP-E-NOMEM EXIT THEN
    2 PICK _LS-FIT 0= IF
        DROP DROP 2DROP CHIP-LOCK UNLOCK 0 CHIP-E-NOMEM EXIT
    THEN
    OVER _LS-SLOT-SZ 0 FILL
    OVER LS.REQ-OFF LS!
    2 PICK OVER LS.REQ-SZ LS!
    1 OVER LS.STATE LS!
    OVER _LS-FIT 0= IF
        DROP _LS-SLOT-SZ 0 FILL 2DROP CHIP-LOCK UNLOCK 0 CHIP-E-NOMEM EXIT
    THEN
    OVER LS.OUT-OFF LS!
    SWAP OVER LS.OUT-SZ LS!
    NIP
    _LS-NEXT-TAG @ 1+ DUP 0= IF DROP 1 THEN DUP _LS-NEXT-TAG !
    OVER LS.TAG LS!
    CHIP-LOCK UNLOCK 0 ;

: _LS-RESERVE-TRY  ( req-sz out-sz -- slot ior )
    2DUP _LS-RESERVE DUP CHIP-E-NOMEM = IF
        2DROP _LS-SERVE _LS-RESERVE EXIT
    THEN
    >R >R 2DROP R> R> ;

: _LS-UNRESERVE  ( slot -- )
    CHIP-LOCK LOCK  _LS-SLOT-SZ 0 FILL  CHIP-LOCK UNLOCK ;

: _LS-PUT-ENTRY  ( slot tag -- tag ior )
    _ASK-BUF _LS-PAIR @ CHIP-PUT ?DUP IF
        NIP SWAP _LS-UNRESERVE
        DUP CHIP-E-BROKEN = IF 3 _LS-PORT @ CHIP-PORT-FAILED THEN
        0 SWAP EXIT
    THEN
    NIP 0 ;

: LSBOX-SUBMIT  ( req-addr req-len out-cap -- tag ior )
    LSBOX-READY? 0= IF 2DROP DROP 0 CHIP-E-ABSENT EXIT THEN
    DUP 0< 2 PICK 0> 0= OR 3 PICK 0= OR IF 2DROP DROP 0 CHIP-E-REFUSED EXIT THEN
    OVER _LS-MEM-LEN @ U> OVER _LS-MEM-LEN @ U> OR IF 2DROP DROP 0 CHIP-E-NOMEM EXIT THEN
    96 MAX _ROUND64
    OVER _ROUND64 SWAP _LS-RESERVE-TRY ?DUP IF
        >R DROP 2DROP 0 R> EXIT
    THEN
    DUP >R
    DUP LS.REQ-OFF LS@ _LS-MEM @ +
    _ASK-BUF _ENTRY-CLEAR
    LSBOX-OP-RUN _ASK-BUF !
    OVER LS.TAG LS@ _ASK-BUF E.TAG E!
    DUP _ASK-BUF E.IN-ADDR E!
    2 PICK _ASK-BUF E.IN-LEN E!
    OVER LS.OUT-OFF LS@ _LS-MEM @ + _ASK-BUF E.OUT-ADDR E!
    SWAP LS.OUT-SZ LS@ _ASK-BUF E.OUT-LEN E!
    SWAP MOVE
    R> DUP LS.TAG LS@ _LS-PUT-ENTRY ;

\ Copy reply from a completed slot (STATE = 2) into dst-addr (up to dst-cap
\ bytes) and free the slot.  Caller holds CHIP-LOCK.
: _LS-TAKE-SLOT  ( dst-addr dst-cap slot -- out-len class detail status )
    SWAP 0 MAX
    2 PICK 0= IF DROP 0 THEN
    OVER LS.OUT-LEN LS@
    2DUP MIN ?DUP IF
        3 PICK LS.OUT-OFF LS@ _LS-MEM @ +
        5 PICK ROT MOVE
    THEN
    DUP ROT U>
    2 PICK LS.STATUS LS@ SWAP IF DROP CHIP-E-NOMEM THEN
    2 PICK LS.CLASS LS@
    3 PICK LS.DETAIL LS@
    ROT
    >R >R >R >R
    _LS-SLOT-SZ 0 FILL DROP
    R> R> R> R> ;

: LSBOX-POLL  ( tag dst-addr dst-cap -- out-len class detail status done? )
    _LS-SERVE
    CHIP-LOCK LOCK
    2 PICK _LS-FIND ?DUP 0= IF
        CHIP-LOCK UNLOCK 2DROP DROP 0 0 0 0 FALSE EXIT
    THEN
    DUP LS.STATE LS@ 2 = IF
        >R ROT DROP R> _LS-TAKE-SLOT
        CHIP-LOCK UNLOCK TRUE EXIT
    THEN
    DUP LS.STATE LS@ 3 = IF
        DROP CHIP-LOCK UNLOCK 2DROP DROP 0 0 0 CHIP-CANCELLED TRUE EXIT
    THEN
    LSBOX-READY? 0= IF
        _LS-SLOT-SZ 0 FILL CHIP-LOCK UNLOCK 2DROP DROP 0 0 0 CHIP-FAILED TRUE EXIT
    THEN
    DROP CHIP-LOCK UNLOCK 2DROP DROP 0 0 0 0 FALSE ;

: _LS-SEND-CANCEL  ( tag -- ior )
    LSBOX-READY? 0= IF DROP CHIP-E-ABSENT EXIT THEN
    _SEND-BUF _ENTRY-CLEAR
    _OP-CANCEL _SEND-BUF !  _SEND-BUF E.TAG E!
    _SEND-BUF _LS-PAIR @ CHIP-PUT
    DUP CHIP-E-BROKEN = IF 3 _LS-PORT @ CHIP-PORT-FAILED THEN ;

: LSBOX-CANCEL  ( tag -- ior )
    LSBOX-READY? 0= IF DROP CHIP-E-ABSENT EXIT THEN
    CHIP-LOCK LOCK
    DUP _LS-FIND ?DUP 0= IF CHIP-LOCK UNLOCK DROP 0 EXIT THEN
    DUP LS.STATE LS@ 2 = IF
        _LS-SLOT-SZ 0 FILL CHIP-LOCK UNLOCK DROP 0 EXIT
    THEN
    DUP LS.STATE LS@ 3 = IF
        DROP CHIP-LOCK UNLOCK DROP 0 EXIT
    THEN
    3 SWAP LS.STATE LS!
    CHIP-LOCK UNLOCK
    _LS-SEND-CANCEL ;

: _LS-WAIT-UNTIL  ( tag dst-addr dst-cap deadline -- out-len class detail status done? )
    BEGIN
        3 PICK 3 PICK 3 PICK LSBOX-POLL IF
            >R >R >R >R 2DROP 2DROP R> R> R> R> TRUE EXIT
        THEN
        2DROP 2DROP
        LSBOX-READY? 0= IF 2DROP 2DROP 0 0 0 CHIP-FAILED TRUE EXIT THEN
        DUP _CHIP-PAST? IF 2DROP 2DROP 0 0 0 0 FALSE EXIT THEN
        DUP _CHIP-NAP
    AGAIN ;

: LSBOX-AWAIT  ( tag dst-addr dst-cap -- out-len class detail status )
    CHIP-LOCK LOCK
    2 PICK _LS-FIND DUP IF LS.STATE LS@ THEN
    CHIP-LOCK UNLOCK
    DUP 0= IF DROP 2DROP DROP 0 0 0 CHIP-FAILED EXIT THEN
    3 = IF 2DROP DROP _LS-SERVE 0 0 0 CHIP-CANCELLED EXIT THEN
    2 PICK 2 PICK 2 PICK CHIP-DEADLINE@ _LS-WAIT-UNTIL IF
        >R >R >R >R 2DROP DROP R> R> R> R> EXIT
    THEN
    2DROP 2DROP
    2 PICK _LS-SEND-CANCEL DROP
    2 PICK 2 PICK 2 PICK CHIP-DEADLINE@ _LS-WAIT-UNTIL IF
        >R >R >R >R 2DROP DROP R> R> R> R> EXIT
    THEN
    2DROP 2DROP
    CHIP-LOCK LOCK 2 PICK _LS-FIND ?DUP IF _LS-SLOT-SZ 0 FILL THEN CHIP-LOCK UNLOCK
    2DROP DROP
    LSBOX-READY? IF 5 _LS-PORT @ CHIP-PORT-FAILED THEN
    0 0 0 CHIP-FAILED ;

: LSBOX-RUN  ( req-addr req-len dst-addr dst-cap -- out-len class detail ior )
    DUP 0< IF 2DROP 2DROP 0 0 0 CHIP-E-REFUSED EXIT THEN
    2DUP >R >R NIP
    LSBOX-SUBMIT ?DUP IF NIP R> R> 2DROP >R 0 0 0 R> EXIT THEN
    R> R> LSBOX-AWAIT ;

\ =====================================================================
\  Leviathan task execution (class 3, version 1)
\ =====================================================================

3 CONSTANT TASK-CLASS
2 CONSTANT _TASK-OWNER

0x100 CONSTANT LTASK-OP-EVAL-LISP
0x101 CONSTANT LTASK-OP-EXEC-CODE
0x102 CONSTANT LTASK-OP-PING

16 CONSTANT _LT-MAX
8 CELLS CONSTANT _LT-SLOT-SZ
0 CONSTANT LT.STATE    \ 0 free, 1 pending, 2 done, 3 abandoned-pending
1 CONSTANT LT.TAG
2 CONSTANT LT.OFF
3 CONSTANT LT.LEN
4 CONSTANT LT.RES
5 CONSTANT LT.STATUS
6 CONSTANT LT.DETAIL

VARIABLE _LT-READY       FALSE _LT-READY !
VARIABLE _LT-PORT        -1 _LT-PORT !
VARIABLE _LT-PAIR        0 _LT-PAIR !
VARIABLE _LT-MEM         0 _LT-MEM !
VARIABLE _LT-MEM-LEN     0 _LT-MEM-LEN !
VARIABLE _LT-GRANT-REC   0 _LT-GRANT-REC !
VARIABLE _LT-NEXT-TAG    0 _LT-NEXT-TAG !
VARIABLE _LT-LAST-DETAIL 0 _LT-LAST-DETAIL !

CREATE _LT-SLOTS  _LT-MAX _LT-SLOT-SZ * ALLOT
_LT-SLOTS _LT-MAX _LT-SLOT-SZ * 0 FILL
: _LT-SLOT  ( i -- addr )   _LT-SLOT-SZ * _LT-SLOTS + ;
: LT@  ( slot field -- x )   CELLS + @ ;
: LT!  ( x slot field -- )   CELLS + ! ;

: LTASK-READY?  ( -- flag )
    _LT-READY @ 0<> DUP IF DROP _LT-PORT @ CHIP-UP? THEN ;

: LTASK-MEM  ( -- addr len )
    LTASK-READY? IF _LT-MEM @ _LT-MEM-LEN @ ELSE 0 0 THEN ;

\ Find slot matching TAG (state != 0), or 0.  Caller holds CHIP-LOCK.
: _LT-FIND  ( tag -- slot | 0 )
    DUP 0= IF EXIT THEN
    _LT-MAX 0 ?DO
        I _LT-SLOT DUP LT.STATE LT@ IF
            DUP LT.TAG LT@ 2 PICK = IF NIP UNLOOP EXIT THEN
        THEN DROP
    LOOP DROP 0 ;

\ Whether [off, off+need) overlaps any active pending slice (state 1 or 3).
\ Caller holds CHIP-LOCK.
: _LT-MEETS?  ( off need -- flag )
    OVER + SWAP
    _LT-MAX 0 ?DO
        I _LT-SLOT DUP LT.STATE LT@ DUP 1 = SWAP 3 = OR OVER LT.LEN LT@ 0<> AND IF
            DUP LT.OFF LT@ 3 PICK U<
            SWAP DUP LT.OFF LT@ SWAP LT.LEN LT@ + 2 PICK U> AND IF
                2DROP TRUE UNLOOP EXIT
            THEN
        ELSE DROP THEN
    LOOP 2DROP FALSE ;

\ First-fit offset inside [_LT-MEM, _LT-MEM + _LT-MEM-LEN) for NEED bytes.
\ Caller holds CHIP-LOCK.
: _LT-FIT  ( need -- off ok )
    DUP 0= IF DROP 0 TRUE EXIT THEN
    DUP _LT-MEM-LEN @ U> IF DROP 0 FALSE EXIT THEN
    0 OVER _LT-MEETS? 0= IF DROP 0 TRUE EXIT THEN
    _LT-MAX 0 ?DO
        I _LT-SLOT DUP LT.STATE LT@ DUP 1 = SWAP 3 = OR OVER LT.LEN LT@ 0<> AND IF
            DUP LT.OFF LT@ SWAP LT.LEN LT@ +
            2DUP + _LT-MEM-LEN @ U> 0= IF
                2DUP SWAP _LT-MEETS? 0= IF NIP TRUE UNLOOP EXIT THEN
            THEN DROP
        ELSE DROP THEN
    LOOP DROP 0 FALSE ;

: _LT-ON-REPLY  ( entry pair -- )
    DROP
    CHIP-LOCK LOCK
    DUP E.TAG E@ _LT-FIND ?DUP IF
        DUP LT.STATE LT@ 3 = IF
            _LT-SLOT-SZ 0 FILL DROP
        ELSE
            OVER E.ARG0 E@ OVER LT.RES LT!
            OVER E-STATUS  OVER LT.STATUS LT!
            OVER E.ARG1 E@ OVER LT.DETAIL LT!
            0 OVER LT.LEN LT!
            2 SWAP LT.STATE LT!
            DROP
        THEN
    ELSE DROP THEN
    CHIP-LOCK UNLOCK ;

: _LT-PORT-RESET  ( port -- )
    _LT-PORT @ <> IF EXIT THEN
    FALSE _LT-READY !
    _LT-PAIR @ ?DUP IF DUP CHIP-UNSERVE-PAIR _PAIR-SIZE XMEM-FREE-BLOCK THEN
    0 _LT-PAIR !
    _TASK-OWNER _LT-PORT @ CHIP-UNLEND-OWNER
    0 _LT-MEM !  0 _LT-MEM-LEN !  0 _LT-GRANT-REC !
    CHIP-LOCK LOCK
    _LT-SLOTS _LT-MAX _LT-SLOT-SZ * 0 FILL
    CHIP-LOCK UNLOCK
    -1 _LT-PORT ! ;
' _LT-PORT-RESET _CHIP-AFTER-HOOKS _CHIP-ADD-HOOK

VARIABLE _LO-ENTRY   VARIABLE _LO-PAIR   VARIABLE _LO-PORT
VARIABLE _LO-MEM     VARIABLE _LO-LEN

: _LTASK-OFFER  ( entry pair -- )
    LTASK-READY? IF CHIP-REFUSED -ROT CHIP-REPLY DROP EXIT THEN
    OVER E.ARG0 E@ 32 RSHIFT 1 <> IF CHIP-REFUSED -ROT CHIP-REPLY DROP EXIT THEN
    _LO-PAIR ! _LO-ENTRY !
    _LO-PAIR @ P.PORT P@ _LO-PORT !
    _LO-PORT @ CHIP-REGION DROP
    _LO-ENTRY @ E.ARG1 E@ 0xFFFFFFFF AND
    DUP 0= IF DROP 8 ELSE 1 MAX 64 MIN _NEXT-POW2 64 MIN THEN
    DUP COREID _TASK-OWNER _LO-PORT @ CHIP-PAIR-MAKE IF
        DROP CHIP-REFUSED _LO-ENTRY @ _LO-PAIR @ CHIP-REPLY DROP EXIT
    THEN
    DUP _LT-PAIR !
    ['] _LT-ON-REPLY OVER P.ON-REPLY P!  DROP
    _LO-ENTRY @ E.OUT-LEN E@
    DUP 0= IF DROP 16384 ELSE 4096 MAX 65536 MIN _ROUND64 THEN
    DUP _LO-LEN !
    CHIP-READ-WRITE _TASK-OWNER _LO-PORT @ CHIP-LEND-ALLOT IF
        DROP
        _LT-PAIR @ _PAIR-SIZE XMEM-FREE-BLOCK  0 _LT-PAIR !
        _TASK-OWNER _LO-PORT @ CHIP-UNLEND-OWNER
        CHIP-REFUSED _LO-ENTRY @ _LO-PAIR @ CHIP-REPLY DROP EXIT
    THEN
    _LO-MEM !
    64 CHIP-READ _TASK-OWNER _LO-PORT @ CHIP-LEND-ALLOT IF
        DROP
        _LT-PAIR @ _PAIR-SIZE XMEM-FREE-BLOCK  0 _LT-PAIR !
        _TASK-OWNER _LO-PORT @ CHIP-UNLEND-OWNER
        CHIP-REFUSED _LO-ENTRY @ _LO-PAIR @ CHIP-REPLY DROP EXIT
    THEN
    _LT-PAIR @ OVER CHIP-PAIR-RECORD!
    _LO-MEM @ OVER 0x30 + !  _LO-LEN @ OVER 0x38 + !
    _LT-GRANT-REC !
    _LT-PAIR @ CHIP-SERVE-PAIR IF
        _LT-PAIR @ _PAIR-SIZE XMEM-FREE-BLOCK  0 _LT-PAIR !
        _TASK-OWNER _LO-PORT @ CHIP-UNLEND-OWNER
        CHIP-REFUSED _LO-ENTRY @ _LO-PAIR @ CHIP-REPLY DROP EXIT
    THEN
    _LO-PORT @ _LT-PORT !
    _LO-MEM @ _LT-MEM !
    _LO-LEN @ _LT-MEM-LEN !
    CHIP-LOCK LOCK _LT-SLOTS _LT-MAX _LT-SLOT-SZ * 0 FILL CHIP-LOCK UNLOCK
    TRUE _LT-READY !
    CHIP-OK _LO-ENTRY @ CHIP-REPLY-BEGIN
    _LT-GRANT-REC @ OVER E.IN-ADDR E!  64 OVER E.IN-LEN E!
    _LO-PAIR @ CHIP-PUT DROP ;
' _LTASK-OFFER TASK-CLASS CHIP-CLASS!

: LTASK-START  ( port -- ior )
    DUP CHIP-PRESENT? 0= OVER CHIP-UP? 0= OR IF DROP CHIP-E-ABSENT EXIT THEN
    CHIP-DEADLINE@
    BEGIN
        LTASK-READY? _LT-PORT @ 3 PICK = AND IF 2DROP 0 EXIT THEN
        OVER CHIP-DOWN? IF 2DROP CHIP-E-ABSENT EXIT THEN
        _CHIP-SERVICE
        LTASK-READY? _LT-PORT @ 3 PICK = AND IF 2DROP 0 EXIT THEN
        DUP _CHIP-PAST? IF 2DROP CHIP-E-TIMEOUT EXIT THEN
        DUP _CHIP-NAP
    AGAIN ;

: _LT-SERVE  ( -- )
    _CHIP-SERVICE
    LTASK-READY? IF
        _LT-PAIR @ ?DUP IF
            CHIP-PAIR-SERVE IF 3 _LT-PORT @ CHIP-PORT-FAILED THEN
        THEN
    THEN ;

: _LT-RESERVE  ( need -- slot tag off ior )
    DUP IF _ROUND64 THEN
    CHIP-LOCK LOCK
    0 _LT-MAX 0 ?DO
        I _LT-SLOT LT.STATE LT@ 0= IF DROP I _LT-SLOT LEAVE THEN
    LOOP
    DUP 0= IF 2DROP CHIP-LOCK UNLOCK 0 0 0 CHIP-E-NOMEM EXIT THEN
    OVER _LT-FIT 0= IF
        DROP 2DROP CHIP-LOCK UNLOCK 0 0 0 CHIP-E-NOMEM EXIT
    THEN
    _LT-NEXT-TAG @ 1+ DUP 0= IF DROP 1 THEN DUP _LT-NEXT-TAG !
    2 PICK >R
    DUP R@ LT.TAG LT!
    OVER R@ LT.OFF LT!
    3 PICK R@ LT.LEN LT!
    0 R@ LT.RES LT!  0 R@ LT.STATUS LT!  0 R@ LT.DETAIL LT!
    1 R> LT.STATE LT!
    >R >R NIP R> R> SWAP 0
    CHIP-LOCK UNLOCK ;

: _LT-RESERVE-TRY  ( need -- slot tag off ior )
    >R R@ _LT-RESERVE DUP CHIP-E-NOMEM = IF
        2DROP 2DROP _LT-SERVE R> _LT-RESERVE EXIT
    THEN R> DROP ;

: _LT-UNRESERVE  ( slot -- )
    CHIP-LOCK LOCK  _LT-SLOT-SZ 0 FILL  CHIP-LOCK UNLOCK ;

: _LT-PUT-ENTRY  ( slot tag -- tag ior )
    _ASK-BUF _LT-PAIR @ CHIP-PUT ?DUP IF
        SWAP DROP SWAP _LT-UNRESERVE
        DUP CHIP-E-BROKEN = IF 3 _LT-PORT @ CHIP-PORT-FAILED THEN
        0 SWAP EXIT
    THEN
    NIP 0 ;

: LTASK-SUBMIT-LISP  ( src len arg n-args -- tag ior )
    LTASK-READY? 0= IF 2DROP 2DROP 0 CHIP-E-ABSENT EXIT THEN
    DUP 0< OVER 1 > OR IF 2DROP 2DROP 0 CHIP-E-REFUSED EXIT THEN
    2 PICK 0> 0= IF 2DROP 2DROP 0 CHIP-E-REFUSED EXIT THEN
    2 PICK _LT-RESERVE-TRY ?DUP IF
        >R 2DROP DROP 2DROP 2DROP 0 R> EXIT
    THEN
    _LT-MEM @ + >R >R >R
    _ASK-BUF _ENTRY-CLEAR
    LTASK-OP-EVAL-LISP _ASK-BUF !
    DUP _ASK-BUF E.ARG1 E!
    IF _ASK-BUF E.ARG0 E! ELSE DROP THEN
    DUP _ASK-BUF E.IN-LEN E!
    R> R> R>
    DUP _ASK-BUF E.IN-ADDR E!
    OVER _ASK-BUF E.TAG E!
    -ROT >R >R
    SWAP MOVE
    R> R> _LT-PUT-ENTRY ;

: LTASK-SUBMIT-LISP-ARGS  ( src len args-addr n-args -- tag ior )
    LTASK-READY? 0= IF 2DROP 2DROP 0 CHIP-E-ABSENT EXIT THEN
    DUP 0< OVER 8 > OR IF 2DROP 2DROP 0 CHIP-E-REFUSED EXIT THEN
    2 PICK 0> 0= IF 2DROP 2DROP 0 CHIP-E-REFUSED EXIT THEN
    DUP 0= IF NIP 0 SWAP LTASK-SUBMIT-LISP EXIT THEN
    DUP 1 = IF SWAP @ SWAP LTASK-SUBMIT-LISP EXIT THEN
    2 PICK _ROUND64 64 + _LT-RESERVE-TRY ?DUP IF
        >R 2DROP DROP 2DROP 2DROP 0 R> EXIT
    THEN
    _LT-MEM @ + >R >R >R
    _ASK-BUF _ENTRY-CLEAR
    LTASK-OP-EVAL-LISP _ASK-BUF !
    DUP _ASK-BUF E.ARG1 E!
    8 * DUP _ASK-BUF E.OUT-LEN E!
    R> R> R>
    DUP _ASK-BUF E.IN-ADDR E!
    OVER _ASK-BUF E.TAG E!
    -ROT >R >R
    DUP >R
    3 PICK _ROUND64 +
    DUP _ASK-BUF E.OUT-ADDR E!
    SWAP MOVE
    DUP _ASK-BUF E.IN-LEN E!
    R> SWAP MOVE
    R> R> _LT-PUT-ENTRY ;

: LTASK-POLL  ( tag -- res status done? )
    _LT-SERVE
    CHIP-LOCK LOCK
    _LT-FIND ?DUP 0= IF CHIP-LOCK UNLOCK 0 0 FALSE EXIT THEN
    DUP LT.STATE LT@ 2 = IF
        DUP LT.DETAIL LT@ _LT-LAST-DETAIL !
        DUP LT.RES LT@ OVER LT.STATUS LT@ ROT _LT-SLOT-SZ 0 FILL
        CHIP-LOCK UNLOCK TRUE EXIT
    THEN
    LTASK-READY? 0= IF
        _LT-SLOT-SZ 0 FILL CHIP-LOCK UNLOCK 0 CHIP-FAILED TRUE EXIT
    THEN
    DROP CHIP-LOCK UNLOCK 0 0 FALSE ;

: LTASK-CANCEL  ( tag -- ior )
    LTASK-READY? 0= IF DROP CHIP-E-ABSENT EXIT THEN
    _SEND-BUF _ENTRY-CLEAR
    _OP-CANCEL _SEND-BUF !  _SEND-BUF E.TAG E!
    _SEND-BUF _LT-PAIR @ CHIP-PUT
    DUP CHIP-E-BROKEN = IF 3 _LT-PORT @ CHIP-PORT-FAILED THEN ;

: _LT-DISCARD  ( tag -- )
    CHIP-LOCK LOCK
    _LT-FIND ?DUP IF
        DUP LT.STATE LT@ 2 = IF _LT-SLOT-SZ 0 FILL ELSE 3 SWAP LT.STATE LT! THEN
    THEN
    CHIP-LOCK UNLOCK ;

: _LT-WAIT-UNTIL  ( tag deadline -- res status done? )
    BEGIN
        OVER LTASK-POLL IF >R >R 2DROP R> R> TRUE EXIT THEN 2DROP
        LTASK-READY? 0= IF 2DROP 0 CHIP-FAILED TRUE EXIT THEN
        DUP _CHIP-PAST? IF 2DROP 0 0 FALSE EXIT THEN
        DUP _CHIP-NAP
    AGAIN ;

: LTASK-AWAIT  ( tag -- res status )
    CHIP-LOCK LOCK DUP _LT-FIND CHIP-LOCK UNLOCK 0= IF DROP 0 CHIP-FAILED EXIT THEN
    DUP CHIP-DEADLINE@ _LT-WAIT-UNTIL IF >R NIP R> EXIT THEN 2DROP
    DUP LTASK-CANCEL DROP
    DUP CHIP-DEADLINE@ _LT-WAIT-UNTIL IF >R NIP R> EXIT THEN 2DROP
    CHIP-LOCK LOCK _LT-FIND ?DUP IF _LT-SLOT-SZ 0 FILL THEN CHIP-LOCK UNLOCK
    LTASK-READY? IF 5 _LT-PORT @ CHIP-PORT-FAILED THEN
    0 CHIP-FAILED ;

: LTASK-PING  ( x -- x' ior )
    LTASK-READY? 0= IF DROP 0 CHIP-E-ABSENT EXIT THEN
    0 _LT-RESERVE-TRY ?DUP IF >R 2DROP DROP DROP 0 R> EXIT THEN
    DROP
    _ASK-BUF _ENTRY-CLEAR
    LTASK-OP-PING _ASK-BUF !
    DUP _ASK-BUF E.TAG E!
    ROT _ASK-BUF E.ARG0 E!
    _LT-PUT-ENTRY ?DUP IF NIP 0 SWAP EXIT THEN
    LTASK-AWAIT ;

: LTASK-EVAL-LISP  ( src len arg n-args -- res ior )
    LTASK-SUBMIT-LISP ?DUP IF NIP 0 SWAP EXIT THEN
    LTASK-AWAIT ;

: LTASK-EXEC-CODE  ( code len arg0 arg1 -- res ior )
    LTASK-READY? 0= IF 2DROP 2DROP 0 CHIP-E-ABSENT EXIT THEN
    2 PICK DUP 0> 0= SWAP 3 AND 0<> OR IF 2DROP 2DROP 0 CHIP-E-REFUSED EXIT THEN
    2 PICK _LT-RESERVE-TRY ?DUP IF
        >R 2DROP DROP 2DROP 2DROP 0 R> EXIT
    THEN
    _LT-MEM @ + >R >R >R
    _ASK-BUF _ENTRY-CLEAR
    LTASK-OP-EXEC-CODE _ASK-BUF !
    _ASK-BUF E.ARG1 E!  _ASK-BUF E.ARG0 E!
    DUP _ASK-BUF E.IN-LEN E!
    R> R> R>
    DUP _ASK-BUF E.IN-ADDR E!
    OVER _ASK-BUF E.TAG E!
    -ROT >R >R
    SWAP MOVE
    R> R> _LT-PUT-ENTRY ?DUP IF NIP 0 SWAP EXIT THEN
    LTASK-AWAIT ;

\ =====================================================================
\  Borrowed tile work (class 4, version 1; chiplet-interconnect-plan.md s7)
\ =====================================================================

4 CONSTANT TILE-CLASS
3 CONSTANT _TILE-OWNER

0x100 CONSTANT TILE-OP-RUN
0x100 CONSTANT TILE-E-KERNEL
0x101 CONSTANT TILE-E-INPUT
0x102 CONSTANT TILE-E-OUTPUT
0x103 CONSTANT TILE-E-STORE

4 CELLS CONSTANT _TK
0 CONSTANT TK.USED   1 CONSTANT TK.XT   2 CONSTANT TK.PARAM   3 CONSTANT TK.FLAGS

VARIABLE _TK-TABLE   0 _TK-TABLE !
VARIABLE _TK-CAP     0 _TK-CAP !
VARIABLE _TILE-BUFS  0 _TILE-BUFS !

: _TK-ENT  ( idx -- addr )   _TK * _TK-TABLE @ + ;
: TK@      ( ent field -- x )   CELLS + @ ;
: TK!      ( x ent field -- )   CELLS + ! ;

: _TK-READY  ( -- ior )
    _TK-TABLE @ IF 0 EXIT THEN
    64 DUP _TK * _CHIP-ALLOC ?DUP IF NIP NIP EXIT THEN
    _TK-TABLE ! _TK-CAP ! 0 ;

: _TK-GROW  ( -- ior )
    _TK-CAP @ 2* DUP _TK * _CHIP-ALLOC ?DUP IF NIP NIP EXIT THEN
    _TK-TABLE @ OVER _TK-CAP @ _TK * MOVE
    _TK-TABLE @ _TK-CAP @ _TK * _CHIP-FREE
    _TK-TABLE ! _TK-CAP ! 0 ;

: _TILE-BUF@  ( -- addr ior )
    _TILE-BUFS @ 0= IF
        CHIP-LOCK LOCK
        _TILE-BUFS @ 0= IF
            NCORES 256 * 64 + _CHIP-ALLOC ?DUP IF NIP CHIP-LOCK UNLOCK 0 SWAP EXIT THEN
            _TILE-BUFS !
        THEN
        CHIP-LOCK UNLOCK
    THEN
    _TILE-BUFS @ 63 + -64 AND COREID 256 * + 0 ;

: _TILE-LANES  ( flags -- n )
    3 AND DUP 0= IF DROP 64 EXIT THEN
    DUP 3 = IF DROP 16 EXIT THEN DROP 32 ;

: _TILE-TMODE  ( flags -- mode )
    3 AND
    DUP 0= IF DROP 0x00 EXIT THEN
    DUP 1 = IF DROP 0x11 EXIT THEN
    2 = IF 0x04 ELSE 0x06 THEN ;

: _TILE-ACTIVE  ( flags -- bytes )
    3 AND 2 < IF 256 ELSE 128 THEN ;

: _TILE-CAND-BYTES  ( flags -- bytes )
    DUP 4 AND IF DROP 8 EXIT THEN
    8 RSHIFT 0xFF AND 1 MAX 64 * ;

: _TK-FIND  ( kid -- ent | 0 )
    DUP 1 < IF DROP 0 EXIT THEN
    _TK-TABLE @ 0= IF DROP 0 EXIT THEN
    1- DUP _TK-CAP @ U< 0= IF DROP 0 EXIT THEN
    _TK-ENT DUP TK.USED TK@ 0= IF DROP 0 THEN ;

: TILE-SVC-REGISTER  ( xt param flags -- kid ior )
    2 PICK 0= IF 2DROP DROP 0 CHIP-E-REFUSED EXIT THEN
    CHIP-LOCK LOCK
    _TK-READY ?DUP IF >R 2DROP DROP CHIP-LOCK UNLOCK 0 R> EXIT THEN
    -1 _TK-CAP @ 0 ?DO
        I _TK-ENT TK.USED TK@ 0= IF DROP I LEAVE THEN
    LOOP
    DUP 0< IF
        DROP _TK-CAP @
        _TK-GROW ?DUP IF >R DROP 2DROP DROP CHIP-LOCK UNLOCK 0 R> EXIT THEN
    THEN
    DUP _TK-ENT >R
    SWAP R@ TK.FLAGS TK!
    SWAP R@ TK.PARAM TK!
    SWAP R@ TK.XT TK!
    TRUE R> TK.USED TK!
    1+
    CHIP-LOCK UNLOCK 0 ;

: TILE-SVC-UNREGISTER  ( kid -- )
    CHIP-LOCK LOCK
    _TK-FIND ?DUP IF _TK 0 FILL THEN
    CHIP-LOCK UNLOCK ;

12 CELLS CONSTANT _TR
0 CONSTANT TR.IN     1 CONSTANT TR.COUNT   2 CONSTANT TR.OUT
3 CONSTANT TR.XT     4 CONSTANT TR.PARAM   5 CONSTANT TR.FLAGS
6 CONSTANT TR.LANES  7 CONSTANT TR.STRIDE  8 CONSTANT TR.BUF
9 CONSTANT TR.DONE  10 CONSTANT TR.TAG    11 CONSTANT TR.PAIR
CREATE _TILE-RUN-ST  NCORES _TR * ALLOT
: _TR'  ( field -- addr )   CELLS COREID _TR * + _TILE-RUN-ST + ;
: TR@   ( field -- x )   _TR' @ ;
: TR!   ( x field -- )   _TR' ! ;

: TILE-SVC-RUN-LOCAL  ( in-addr count out-addr kid -- images status )
    CHIP-LOCK LOCK
    _TK-FIND DUP IF
        DUP TK.XT TK@ TR.XT TR!
        DUP TK.PARAM TK@ TR.PARAM TR!
        TK.FLAGS TK@ TR.FLAGS TR!
        TRUE
    ELSE DROP FALSE THEN
    CHIP-LOCK UNLOCK
    0= IF 2DROP DROP 0 TILE-E-KERNEL EXIT THEN
    TR.OUT TR!  TR.COUNT TR!  TR.IN TR!
    TR.COUNT TR@ 0= IF 0 CHIP-OK EXIT THEN
    _TILE-BUF@ IF DROP 0 CHIP-E-NOMEM EXIT THEN TR.BUF TR!
    TR.FLAGS TR@ _TILE-LANES DUP TR.LANES TR!
    TR.FLAGS TR@ _TILE-CAND-BYTES * TR.STRIDE TR!
    0 TR.DONE TR!
    BEGIN TR.DONE TR@ TR.LANES TR@ * TR.COUNT TR@ U< WHILE
        TR.BUF TR@ 256 0 FILL
        TR.IN TR@ TR.DONE TR@ TR.STRIDE TR@ * +
        TR.COUNT TR@ TR.DONE TR@ TR.LANES TR@ * - TR.LANES TR@ MIN
        TR.PARAM TR@ TR.BUF TR@ TR.XT TR@ EXECUTE
        ?DUP IF TR.DONE TR@ SWAP EXIT THEN
        TR.FLAGS TR@ _TILE-ACTIVE DUP 256 < IF
            TR.BUF TR@ OVER + SWAP 256 SWAP - 0 FILL
        ELSE DROP THEN
        TR.BUF TR@  TR.OUT TR@ TR.DONE TR@ 256 * +  256 MOVE
        TR.DONE TR@ 1+ TR.DONE TR!
    REPEAT
    TR.DONE TR@ CHIP-OK ;

VARIABLE _TL-READY      FALSE _TL-READY !
VARIABLE _TL-PORT       -1 _TL-PORT !
VARIABLE _TL-PAIR       0 _TL-PAIR !
VARIABLE _TL-MEM        0 _TL-MEM !
VARIABLE _TL-MEM-LEN    0 _TL-MEM-LEN !
VARIABLE _TL-GRANT-REC  0 _TL-GRANT-REC !

: TILE-SVC-READY?  ( -- flag )
    _TL-READY @ 0<> DUP IF DROP _TL-PORT @ CHIP-UP? THEN ;

: _TILE-PORT-RESET  ( port -- )
    _TL-PORT @ <> IF EXIT THEN
    FALSE _TL-READY !
    _TL-PAIR @ ?DUP IF DUP CHIP-UNSERVE-PAIR _PAIR-SIZE XMEM-FREE-BLOCK THEN
    0 _TL-PAIR !
    _TILE-OWNER _TL-PORT @ CHIP-UNLEND-OWNER
    0 _TL-MEM !  0 _TL-MEM-LEN !  0 _TL-GRANT-REC !
    -1 _TL-PORT ! ;
' _TILE-PORT-RESET _CHIP-AFTER-HOOKS _CHIP-ADD-HOOK

: _TILE-REPLY  ( status images detail -- )
    _SEND-BUF _ENTRY-CLEAR
    _SEND-BUF E.ARG1 E!
    DUP _SEND-BUF E.ARG0 E!
    256 * _SEND-BUF E.OUT-LEN E!
    32 LSHIFT TILE-OP-RUN OR _REPLY-BIT OR _SEND-BUF !
    TR.TAG TR@ _SEND-BUF E.TAG E!
    _SEND-BUF TR.PAIR TR@ CHIP-PUT DROP ;

: _TILE-CANCELLED?  ( -- flag )
    TR.PAIR TR@ >R
    R@ P.FROM-RING P@ @
    DUP R@ P.HEAD P@ = IF DROP R> DROP FALSE EXIT THEN
    DUP R@ P.TAIL-SEEN P@ U< OVER R@ P.HEAD P@ - R@ P.FROM-CAP P@ U> OR IF
        DROP R> DROP FALSE EXIT
    THEN
    R@ P.TAIL-SEEN P!
    R@ P.HEAD P@ R@ P.FROM-CAP P@ 1- AND 1+ _ENTRY * R@ P.FROM-RING P@ +
    DUP E-REPLY? 0= OVER E-OP _OP-CANCEL = AND SWAP E.TAG E@ TR.TAG TR@ = AND IF
        R@ P.HEAD P@ 1+ DUP R@ P.HEAD P! R@ P.FROM-HEAD P@ !
        R> DROP TRUE EXIT
    THEN
    R> DROP FALSE ;

: _TILE-RUN  ( entry pair -- )
    TR.PAIR TR!
    DUP E.TAG E@ TR.TAG TR!
    DUP E.IN-ADDR E@ TR.IN TR!
    DUP E.OUT-ADDR E@ TR.OUT TR!
    DUP E.ARG1 E@ TR.COUNT TR!
    DUP E.IN-LEN E@ SWAP DUP E.OUT-LEN E@ SWAP E.ARG0 E@
    CHIP-LOCK LOCK
    _TK-FIND DUP IF
        DUP TK.XT TK@ TR.XT TR!
        DUP TK.PARAM TK@ TR.PARAM TR!
        TK.FLAGS TK@ TR.FLAGS TR!
        TRUE
    ELSE DROP FALSE THEN
    CHIP-LOCK UNLOCK
    0= IF 2DROP TILE-E-KERNEL 0 0 _TILE-REPLY EXIT THEN
    TR.COUNT TR@ 0= IF 2DROP CHIP-OK 0 0 _TILE-REPLY EXIT THEN
    TR.COUNT TR@ _TL-MEM-LEN @ U> IF 2DROP TILE-E-INPUT 0 0 _TILE-REPLY EXIT THEN
    TR.FLAGS TR@ _TILE-CAND-BYTES TR.COUNT TR@ *
    2 PICK U> IF 2DROP TILE-E-INPUT 0 0 _TILE-REPLY EXIT THEN
    TR.IN TR@ _TL-MEM @ U< IF 2DROP TILE-E-INPUT 0 0 _TILE-REPLY EXIT THEN
    TR.IN TR@ _TL-MEM @ -
    DUP _TL-MEM-LEN @ U> IF DROP 2DROP TILE-E-INPUT 0 0 _TILE-REPLY EXIT THEN
    _TL-MEM-LEN @ SWAP -  2 PICK U< IF 2DROP TILE-E-INPUT 0 0 _TILE-REPLY EXIT THEN
    NIP
    TR.FLAGS TR@ _TILE-LANES DUP TR.LANES TR!
    TR.FLAGS TR@ _TILE-CAND-BYTES * TR.STRIDE TR!
    TR.COUNT TR@ TR.LANES TR@ + 1- TR.LANES TR@ /  256 *
    TUCK U< IF DROP TILE-E-OUTPUT 0 0 _TILE-REPLY EXIT THEN
    TR.OUT TR@ SWAP TILE-CLASS _TL-PORT @ CHIP-LEND-CHECK? 0= IF
        TILE-E-OUTPUT 0 0 _TILE-REPLY EXIT
    THEN
    _TL-PORT @ CHIP-WINDOW@ DUP 0= IF DROP TILE-E-STORE 0 0 _TILE-REPLY EXIT THEN
    TR.OUT TR@ + TR.OUT TR!
    _TILE-BUF@ IF DROP CHIP-FAILED 0 0 _TILE-REPLY EXIT THEN TR.BUF TR!
    0 TR.DONE TR!
    BEGIN TR.DONE TR@ TR.LANES TR@ * TR.COUNT TR@ U< WHILE
        _TILE-CANCELLED? IF CHIP-CANCELLED TR.DONE TR@ 0 _TILE-REPLY EXIT THEN
        TR.BUF TR@ 256 0 FILL
        TR.IN TR@ TR.DONE TR@ TR.STRIDE TR@ * +
        TR.COUNT TR@ TR.DONE TR@ TR.LANES TR@ * - TR.LANES TR@ MIN
        TR.PARAM TR@ TR.BUF TR@ TR.XT TR@ EXECUTE
        ?DUP IF CHIP-FAILED TR.DONE TR@ ROT _TILE-REPLY EXIT THEN
        TACC-CLAIM? 0= IF TILE-E-STORE TR.DONE TR@ 1 _TILE-REPLY EXIT THEN
        TR.FLAGS TR@ _TILE-TMODE TMODE!
        TR.BUF TR@  TR.OUT TR@ TR.DONE TR@ 256 * +  TACC-RELAY
        TACC-RELEASE
        ?DUP IF TILE-E-STORE TR.DONE TR@ ROT _TILE-REPLY EXIT THEN
        TR.DONE TR@ 1+ TR.DONE TR!
    REPEAT
    CHIP-OK TR.DONE TR@ 0 _TILE-REPLY ;

: _TILE-REQUEST  ( entry pair -- )
    OVER E-OP TILE-OP-RUN = IF _TILE-RUN EXIT THEN
    CHIP-UNSUPPORTED -ROT CHIP-REPLY DROP ;

VARIABLE _TA-ENTRY   VARIABLE _TA-PAIR   VARIABLE _TA-PORT
VARIABLE _TA-MEM     VARIABLE _TA-LEN

: _TILE-ASK  ( entry pair -- )
    TILE-SVC-READY? IF CHIP-REFUSED -ROT CHIP-REPLY DROP EXIT THEN
    OVER E.ARG0 E@ 32 RSHIFT 1 <> IF CHIP-REFUSED -ROT CHIP-REPLY DROP EXIT THEN
    _TA-PAIR ! _TA-ENTRY !
    _TA-PAIR @ P.PORT P@ _TA-PORT !
    _TA-PORT @ CHIP-REGION DROP
    _TA-ENTRY @ E.ARG1 E@ 0xFFFFFFFF AND
    DUP 0= IF DROP 8 ELSE 1 MAX 64 MIN _NEXT-POW2 64 MIN THEN
    DUP COREID _TILE-OWNER _TA-PORT @ CHIP-PAIR-MAKE IF
        DROP CHIP-REFUSED _TA-ENTRY @ _TA-PAIR @ CHIP-REPLY DROP EXIT
    THEN
    DUP _TL-PAIR !
    ['] _TILE-REQUEST OVER P.HANDLER P!  DROP
    _TA-ENTRY @ E.OUT-LEN E@
    DUP 0= IF DROP 16384 ELSE 4096 MAX 65536 MIN _ROUND64 THEN
    DUP _TA-LEN !
    CHIP-READ-WRITE _TILE-OWNER _TA-PORT @ CHIP-LEND-ALLOT IF
        DROP
        _TL-PAIR @ _PAIR-SIZE XMEM-FREE-BLOCK  0 _TL-PAIR !
        _TILE-OWNER _TA-PORT @ CHIP-UNLEND-OWNER
        CHIP-REFUSED _TA-ENTRY @ _TA-PAIR @ CHIP-REPLY DROP EXIT
    THEN
    _TA-MEM !
    64 CHIP-READ _TILE-OWNER _TA-PORT @ CHIP-LEND-ALLOT IF
        DROP
        _TL-PAIR @ _PAIR-SIZE XMEM-FREE-BLOCK  0 _TL-PAIR !
        _TILE-OWNER _TA-PORT @ CHIP-UNLEND-OWNER
        CHIP-REFUSED _TA-ENTRY @ _TA-PAIR @ CHIP-REPLY DROP EXIT
    THEN
    _TL-PAIR @ OVER CHIP-PAIR-RECORD!
    _TA-MEM @ OVER 0x30 + !  _TA-LEN @ OVER 0x38 + !
    _TL-GRANT-REC !
    _TL-PAIR @ CHIP-SERVE-PAIR IF
        _TL-PAIR @ _PAIR-SIZE XMEM-FREE-BLOCK  0 _TL-PAIR !
        _TILE-OWNER _TA-PORT @ CHIP-UNLEND-OWNER
        CHIP-REFUSED _TA-ENTRY @ _TA-PAIR @ CHIP-REPLY DROP EXIT
    THEN
    _TA-PORT @ _TL-PORT !
    _TA-MEM @ _TL-MEM !
    _TA-LEN @ _TL-MEM-LEN !
    TRUE _TL-READY !
    CHIP-OK _TA-ENTRY @ CHIP-REPLY-BEGIN
    _TL-GRANT-REC @ OVER E.IN-ADDR E!  64 OVER E.IN-LEN E!
    _TA-PAIR @ CHIP-PUT DROP ;
' _TILE-ASK TILE-CLASS CHIP-ASK!

: TILE-SVC-POLL  ( -- )
    _CHIP-SERVICE
    TILE-SVC-READY? IF
        _TL-PAIR @ ?DUP IF
            CHIP-PAIR-SERVE IF 3 _TL-PORT @ CHIP-PORT-FAILED THEN
        THEN
    THEN ;
