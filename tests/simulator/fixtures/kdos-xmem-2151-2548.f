\ =====================================================================
\  §1.12a  External Memory Allocator
\ =====================================================================
\
\  Allocator for external RAM (HyperRAM / SDRAM) starting at
\  EXT-MEM-BASE (typically 0x0010_0000, right after 1 MiB Bank 0).
\  A request takes the first free block that fits, which is the lowest,
\  or else advances XMEM-HERE.  A freed block is listed in address order
\  and joined with the free blocks on either side, as the Bank 0 heap
\  joins its blocks (§1.1), so neighbours freed apart serve one larger
\  request.
\
\  On systems without external memory (EXT-MEM-SIZE = 0) all words
\  degrade gracefully: XMEM? returns false, XMEM-ALLOT aborts,
\  XMEM-FREE returns 0.
\
\  XMEM?        ( -- flag )     true if external memory is present
\  XMEM-INIT    ( -- )          initialise ext mem allocator
\  XMEM-ALLOT   ( u -- addr )   allocate u bytes, return start addr
\  XMEM-FREE-BLOCK ( addr u -- ) return a block of u bytes
\  XMEM-TALIGN  ( -- )          align XMEM-HERE to 64-byte tile boundary
\  XMEM-RESET   ( -- )          reclaim all ext mem above XMEM-FLOOR
\  XMEM-FLOOR-RAISE ( -- )      raise XMEM-FLOOR to XMEM-HERE
\  XMEM-FREE    ( -- u )        bytes remaining in ext mem
\  .XMEM        ( -- )          display ext mem status

\ XMEM-HERE is the top of the allocated span: [XMEM-HERE, XMEM-LIMIT) is
\ free, and a freed block that ends at XMEM-HERE lowers it.  XMEM-FLOOR is
\ the lowest it may go back to, by a free or by XMEM-RESET; XMEM-FLOOR-RAISE
\ moves it up to XMEM-HERE.
VARIABLE XMEM-HERE       0 XMEM-HERE !
VARIABLE XMEM-LIMIT      0 XMEM-LIMIT !
VARIABLE XMEM-INIT-DONE  0 XMEM-INIT-DONE !
VARIABLE XMEM-FLOOR      0 XMEM-FLOOR !

\ -- XMEM free-list for individual block reclaim --
\   Each freed block stores at its address:
\     +0  size   (bytes)
\     +8  next   (ptr to the next free block, at a higher address, or 0)
\   The list runs in address order.  A freed block joins the block that
\   ends where it starts and the block that starts where it ends, so no
\   two listed blocks touch.
\   Requests are rounded up to 16 bytes, the minimum recyclable block.
\   XMEM-FREE-BLOCK accepts the original positive request size and applies
\   the same normalization, so sub-node tails never become unrecoverable.
VARIABLE XMEM-FL     0 XMEM-FL !    \ free-list head (0 = empty)
VARIABLE FL-PREV                     \ search scratch
VARIABLE FL-CURR                     \ search scratch
VARIABLE FL-NEED                     \ requested bytes during first-fit
VARIABLE FL-PPREV                    \ free: the block before FL-PREV

\ The allocator's state, XMEM-HERE and XMEM-FLOOR with the free list and its
\ search scratch, is shared by every core that allocates: KDOS's own words on core
\ 0, and system modules whose words run on any core, such as chiplet.f.
\ Each word that changes it holds HEAP-LOCK, hardware spinlock 3 (section
\ 8.7), for the accesses the change makes, at most one walk of the free
\ list, and never across a wait.  It takes the lock with SPIN@ and SPIN!,
\ since LOCK and UNLOCK come later in this file, and tries a busy lock
\ again at once: the holder runs no longer than that walk, and the
\ simulator ends a core's turn when it finds a lock busy.  SPIN@ grants a lock its own core holds already, with
\ no depth count, so no caller holds HEAP-LOCK around an allocator word.
3 CONSTANT HEAP-LOCK
: _XMEM-ACQUIRE  ( -- )   BEGIN HEAP-LOCK SPIN@ 0= UNTIL ;
: _XMEM-RELEASE  ( -- )   HEAP-LOCK SPIN! ;

\ USERLAND-INIT installs an interval-aware validator later in this file.  The
\ indirection is required because XMEM-FREE-BLOCK is defined before the
\ userland partition state.  Prior to initialization every returned block is
\ necessarily below the future dictionary base.
: (_XMEM-FREE-SPAN-CHECK)  ( addr size -- )  2DROP ;
DEFER _XMEM-FREE-SPAN-CHECK
' (_XMEM-FREE-SPAN-CHECK) IS _XMEM-FREE-SPAN-CHECK

: _XMEM-NORMALIZE-SIZE  ( u -- u' )
    15 + -16 AND ;

\ (XMEM-FL-SEEK) ( addr -- )
\   Walk the free list to addr.  FL-CURR becomes the first free block at or
\   above addr, FL-PREV the last below it and FL-PPREV the one before that,
\   each 0 when there is none.  The caller holds HEAP-LOCK.
: (XMEM-FL-SEEK)  ( addr -- )
    >R 0 0 XMEM-FL @
    BEGIN DUP IF DUP R@ U< ELSE 0 THEN WHILE
        ROT DROP DUP 8 + @
    REPEAT
    R> DROP FL-CURR ! FL-PREV ! FL-PPREV ! ;

\ _XMEM-FL-CELL ( block -- cell )  the cell that points past block
\   A free block's next field, or XMEM-FL itself for 0, the list's start.
: _XMEM-FL-CELL  ( block -- cell )
    ?DUP IF 8 + ELSE XMEM-FL THEN ;

\ (XMEM-FL-JOIN) ( addr size -- addr' size' code )
\   Check a normalized span against XMEM-HERE and the free blocks beside
\   it, and join it with the free blocks it touches.  Code 0 leaves the
\   joined block, with FL-PREV and FL-CURR at the free blocks below and
\   above it.  Code 1, when the span does not lie below XMEM-HERE, and
\   code 2, when a free block overlaps it, as one does after a double free
\   or the free of a span inside a free block, leave the span as it came.
\   Nothing is written to the list.  The caller holds HEAP-LOCK.
: (XMEM-FL-JOIN)  ( addr size -- addr' size' code )
    \ A returned block must lie in the span allocated so far.  This rejects
    \ manufactured future free-list nodes before USERLAND-INIT as well as
    \ after the dictionary/general-XMEM partition is sealed.
    OVER XMEM-HERE @ U< 0= IF 1 EXIT THEN
    2DUP SWAP XMEM-HERE @ SWAP - U> IF 1 EXIT THEN
    OVER (XMEM-FL-SEEK)
    FL-CURR @ ?DUP IF 2 PICK - OVER U< IF 2 EXIT THEN THEN
    FL-PREV @ ?DUP IF DUP @ + 2 PICK U> IF 2 EXIT THEN THEN
    \ Join the block that starts where the span ends ...
    FL-CURR @ ?DUP IF
        >R 2DUP + R@ = IF R@ @ + R> 8 + @ FL-CURR ! ELSE R> DROP THEN
    THEN
    \ ... and the block that ends where it starts.
    FL-PREV @ ?DUP IF
        DUP DUP @ + 3 PICK = IF
            ROT DROP TUCK @ +  FL-PPREV @ FL-PREV !
        ELSE DROP THEN
    THEN
    0 ;

\ (XMEM-FL-LINK) ( addr size -- )
\   List a block that (XMEM-FL-JOIN) left, between FL-PREV and FL-CURR.  A
\   size of 0 lists nothing and only unlinks the free blocks it joined.
\   The caller holds HEAP-LOCK.
: (XMEM-FL-LINK)  ( addr size -- )
    ?DUP 0= IF DROP FL-CURR @ FL-PREV @ _XMEM-FL-CELL ! EXIT THEN
    OVER !  FL-CURR @ OVER 8 + !  FL-PREV @ _XMEM-FL-CELL ! ;

\ (XMEM-FL-INSERT) ( addr size -- code )
\   Take a normalized span back: join it as (XMEM-FL-JOIN) does, with the
\   same code.  When the joined block ends at XMEM-HERE, lower XMEM-HERE to
\   its start, or to XMEM-FLOOR when that is higher, and list only the part
\   below; list any other joined block whole.  A refusal changes nothing.
\   The caller holds HEAP-LOCK.
: (XMEM-FL-INSERT)  ( addr size -- code )
    (XMEM-FL-JOIN) ?DUP IF NIP NIP EXIT THEN
    \ A block that ends at XMEM-HERE goes back above the list.
    2DUP + XMEM-HERE @ = IF
        OVER XMEM-FLOOR @ MAX
        DUP 3 PICK 3 PICK + U< IF DUP XMEM-HERE ! NIP OVER - ELSE DROP THEN
    THEN
    (XMEM-FL-LINK) 0 ;

\ XMEM-FREE-BLOCK ( addr size -- )  return a block to the XMEM free-list
\   Validates that addr is 16-byte aligned and falls within
\   [EXT-MEM-BASE, XMEM-LIMIT), the positive original request fits, its
\   16-byte-normalized span does not exceed XMEM-LIMIT, and the span keeps
\   out of the userland dictionary.  Under HEAP-LOCK, (XMEM-FL-INSERT)
\   checks the span against XMEM-HERE and the free blocks beside it before
\   it lists the span.  Every refusal aborts with the lock free and the
\   list unchanged.
: XMEM-FREE-BLOCK  ( addr size -- )
    DUP 1 < ABORT" XMEM-FREE: block too small"
    OVER EXT-MEM-BASE < ABORT" XMEM-FREE: addr below base"
    OVER XMEM-LIMIT @ >= ABORT" XMEM-FREE: exceeds limit"
    \ Check size <= limit-addr before any address addition.  The old
    \ addr+size comparison could wrap and admit a span crossing the limit.
    2DUP SWAP XMEM-LIMIT @ SWAP - >
    ABORT" XMEM-FREE: exceeds limit"
    _XMEM-NORMALIZE-SIZE
    \ Rounding is part of the owned span, so validate it independently.
    2DUP SWAP XMEM-LIMIT @ SWAP - >
    ABORT" XMEM-FREE: exceeds limit"
    \ Every block the allocator hands out starts on a 16-byte boundary.
    OVER 15 AND ABORT" XMEM-FREE: misaligned"
    2DUP _XMEM-FREE-SPAN-CHECK
    _XMEM-ACQUIRE (XMEM-FL-INSERT) _XMEM-RELEASE
    DUP 1 = ABORT" XMEM-FREE: above XMEM-HERE"
    ABORT" XMEM-FREE: overlaps a free block" ;

\ _XMEM-FL-REPLACE ( replacement -- )
\   Replace FL-CURR in the free-list with replacement (or unlink it when 0).
: _XMEM-FL-REPLACE  ( replacement -- )
    FL-PREV @ 0= IF
        XMEM-FL !
    ELSE
        FL-PREV @ 8 + !
    THEN ;

\ (XMEM-FL-FIND) ( u -- addr true | false )
\   First-fit search of the address-ordered XMEM free-list.  A larger
\   reclaimed block is split so a small allocation cannot strand the unused
\   tail, which stays listed in its place.  The caller holds HEAP-LOCK.
: (XMEM-FL-FIND)  ( u -- addr true | false )
    FL-NEED !
    0 FL-PREV !   XMEM-FL @ FL-CURR !
    BEGIN FL-CURR @ WHILE
        FL-CURR @ @ FL-NEED @ >= IF       \ curr.size >= need ?
            FL-CURR @ @ FL-NEED @ -
            DUP 16 >= IF
                \ Keep the tail as a recyclable free block with the current
                \ successor.  Normalized requests put its header at least
                \ 16 bytes beyond the current node.
                FL-CURR @ FL-NEED @ +
                SWAP OVER !
                FL-CURR @ 8 + @ OVER 8 + !
                _XMEM-FL-REPLACE
            ELSE
                DROP FL-CURR @ 8 + @ _XMEM-FL-REPLACE
            THEN
            FL-CURR @ TRUE EXIT
        THEN
        FL-CURR @ FL-PREV !
        FL-CURR @ 8 + @ FL-CURR !
    REPEAT
    FALSE ;

\ XMEM? ( -- flag )  true if external memory hardware reports non-zero size
: XMEM?  ( -- flag )
    EXT-MEM-SIZE 0> ;

\ XMEM-INIT ( -- )  read base/size from SysInfo, set up pointers
: XMEM-INIT  ( -- )
    XMEM-INIT-DONE @ IF EXIT THEN
    XMEM? IF
        EXT-MEM-BASE XMEM-HERE !
        EXT-MEM-BASE EXT-MEM-SIZE + XMEM-LIMIT !
    ELSE
        0 XMEM-HERE !  0 XMEM-LIMIT !
    THEN
    1 XMEM-INIT-DONE ! ;

\ XMEM-ALLOT? ( u -- addr ior )  allocate u bytes from ext mem, or fail
\   Rounds positive requests to 16 bytes, tries the free-list first
\   (first-fit), then falls back to bump allocation, holding HEAP-LOCK for
\   both.
: XMEM-ALLOT?  ( u -- addr ior )
    XMEM? 0= IF DROP 0 -1 EXIT THEN
    DUP 0< OVER 0= OR IF DROP 0 -1 EXIT THEN
    DUP XMEM-LIMIT @ EXT-MEM-BASE - > IF DROP 0 -1 EXIT THEN
    _XMEM-NORMALIZE-SIZE
    _XMEM-ACQUIRE
    DUP (XMEM-FL-FIND) IF NIP 0 _XMEM-RELEASE EXIT THEN
    \ Prove the request fits in the remaining span before adding it to the
    \ bump pointer; base+size must never be used as the bounds check.
    DUP XMEM-LIMIT @ XMEM-HERE @ - > IF
        DROP 0 -1 _XMEM-RELEASE EXIT
    THEN
    XMEM-HERE @ SWAP
    OVER +
    XMEM-HERE ! 0
    _XMEM-RELEASE ;

\ XMEM-ALLOT ( u -- addr )  allocate u bytes from ext mem, or abort
: XMEM-ALLOT  ( u -- addr )
    XMEM? 0= ABORT" No external memory"
    DUP 0< OVER 0= OR ABORT" Invalid ext mem size"
    XMEM-ALLOT? ABORT" Ext mem overflow" ;

\ =====================================================================
\  §1.0b  Xmem-aware allocation dispatch
\ =====================================================================
\
\  When extended memory is available, ALLOCATE routes to XMEM-ALLOT?
\  with an 8-byte prefix storing the total block size (usable + 8).
\  FREE reads this total to return the full block to XMEM-FREE-BLOCK.
\  DMA-ALLOCATE / DMA-FREE always use the Bank 0 heap (required by
\  DMA engines that dereference s.mem[] directly).

\ ALLOCATE ( u -- addr ior )
\   Xmem-aware: routes to xmem when available, Bank 0 otherwise.
: ALLOCATE  ( u -- addr ior )
    XMEM? IF
        ?CORE0
        \ The aligned payload plus its 8-byte prefix must remain a positive
        \ signed cell.  Reject before either addition or free-list search.
        DUP 0< OVER 0= OR
        OVER 0x7FFFFFFFFFFFFFF0 > OR IF DROP 0 -1 EXIT THEN
        \ Round to 8-byte alignment, minimum 16, add 8-byte prefix
        7 + -8 AND DUP 16 < IF DROP 16 THEN 8 +  ( total )
        DUP XMEM-ALLOT?                  ( total addr ior )
        IF  2DROP 0 -1 EXIT  THEN       ( total addr )
        TUCK !                           \ store total at addr  ( addr )
        8 +  0  EXIT                     \ return addr+8, ior=0
    THEN
    (BANK0-ALLOCATE) ;

\ FREE ( addr -- )
\   Auto-routes: xmem pointers → XMEM-FREE-BLOCK, Bank 0 → (BANK0-FREE).
: FREE  ( addr -- )
    DUP 0= IF DROP EXIT THEN
    DUP MEM-SIZE >= IF
        \ Xmem block: total-size stored 8 bytes before user pointer
        8 -  DUP @                       ( block-addr total-size )
        XMEM-FREE-BLOCK  EXIT
    THEN
    (BANK0-FREE) ;

\ RESIZE ( a1 u -- a2 ior )
\   Xmem blocks: alloc new, copy, free old (no in-place growth).
\   Bank 0 blocks: full in-place resize support.
VARIABLE _RS-OLD   \ saved old-addr for xmem resize
: RESIZE  ( a1 u -- a2 ior )
    OVER MEM-SIZE >= IF
        \ Xmem path: alloc new, copy min(old,new), free old
        OVER _RS-OLD !                   \ save a1
        DUP ALLOCATE IF DROP DROP -1 EXIT THEN  ( a1 u a2 )
        SWAP                             ( a1 a2 u )
        _RS-OLD @ 8 - @  8 -            ( a1 a2 u old-usable )
        MIN                              ( a1 a2 copy-len )
        >R SWAP R>                       ( a2 a1 copy-len )
        2 PICK SWAP CMOVE               ( a2 ; copied a1→a2 )
        _RS-OLD @ FREE  0  EXIT
    THEN
    (BANK0-RESIZE) ;

\ DMA-ALLOCATE ( u -- addr ior )
\   Always allocates from Bank 0 heap (DMA-safe).
: DMA-ALLOCATE  ( u -- addr ior )
    (BANK0-ALLOCATE) ;

\ DMA-FREE ( addr -- )
\   Free a Bank 0 heap block.
: DMA-FREE  ( addr -- )
    (BANK0-FREE) ;

\ DMA-RESIZE ( a1 u -- a2 ior )
\   Resize a Bank 0 heap block.
: DMA-RESIZE  ( a1 u -- a2 ior )
    (BANK0-RESIZE) ;

\ XMEM-TALIGN ( -- )  align XMEM-HERE up to a 64-byte boundary
\   The bytes it passes over become a free block, joined with a free block
\   that ends where they start.  They are listed without going back to the
\   tail, as a freed block that reaches XMEM-HERE would, so the next bump
\   allocation starts on the boundary.  A boundary above XMEM-LIMIT leaves
\   XMEM-HERE where it is.
: XMEM-TALIGN  ( -- )
    _XMEM-ACQUIRE
    XMEM-HERE @ DUP 63 + -64 AND
    2DUP = OVER XMEM-LIMIT @ U> OR IF 2DROP _XMEM-RELEASE EXIT THEN
    \ The gap lies below the new XMEM-HERE and above every listed block, so
    \ the join cannot refuse it.
    DUP XMEM-HERE !  OVER -
    (XMEM-FL-JOIN) IF 2DROP ELSE (XMEM-FL-LINK) THEN
    _XMEM-RELEASE ;

\ (XMEM-RESET) ( -- )  primitive external-memory bulk reset
\   Lowers XMEM-HERE to XMEM-FLOOR, or to the base when no floor is set, so
\   it never resets below the userland zone.  The free blocks listed above
\   the floor go back to the bump region with the rest of that span; those
\   below it stay listed, and a block that reaches past it keeps the part
\   below.  The list runs in address order, so one walk to the floor finds
\   where to cut it.
: (XMEM-RESET)  ( -- )
    XMEM? IF
        _XMEM-ACQUIRE
        XMEM-FLOOR @ ?DUP 0= IF EXT-MEM-BASE THEN
        DUP XMEM-HERE !  DUP (XMEM-FL-SEEK)
        FL-PREV @ ?DUP IF TUCK - OVER @ MIN OVER ! ELSE DROP 0 THEN
        0 SWAP _XMEM-FL-CELL !
        _XMEM-RELEASE
    THEN ;

\ The public action is deferred so later lower subsystems with persistent
\ allocations can refuse a destructive reset while an owned object is live.
DEFER XMEM-RESET
' (XMEM-RESET) IS XMEM-RESET

\ XMEM-FLOOR-RAISE ( -- )  protect every allocation so far from XMEM-RESET
\   Raises XMEM-FLOOR to XMEM-HERE, reading the one and writing the other
\   under HEAP-LOCK.  A free on another core therefore cannot lower
\   XMEM-HERE between the two and leave the floor above it, where a reset
\   would raise XMEM-HERE to the floor and strand the span between.
: XMEM-FLOOR-RAISE  ( -- )
    _XMEM-ACQUIRE  XMEM-HERE @ XMEM-FLOOR !  _XMEM-RELEASE ;

\ XMEM-FREE ( -- u )  bytes remaining in ext mem
: XMEM-FREE  ( -- u )
    XMEM? IF XMEM-LIMIT @ XMEM-HERE @ - ELSE 0 THEN ;

\ .XMEM ( -- )  display external memory status
: .XMEM  ( -- )
    ."  External RAM:" CR
    XMEM? IF
        ."    Base  = " EXT-MEM-BASE . CR
        ."    Size  = " EXT-MEM-SIZE . ."  bytes" CR
        ."    Used  = " XMEM-HERE @ EXT-MEM-BASE - . ."  bytes" CR
        ."    Free  = " XMEM-FREE . ."  bytes" CR
    ELSE
        ."    (not present)" CR
    THEN ;

XMEM-INIT      \ initialise at load time

\ XBUF ( size "name" -- )  Allocate a data buffer, preferring ext mem.
\   When ext mem is present, the buffer lives in XMEM (saving system
\   dictionary space); otherwise falls back to a normal CREATE/ALLOT.
\   Either way, executing "name" pushes the buffer's start address.
\   Also advances XMEM-FLOOR to protect kernel allocations from XMEM-RESET.
: XBUF  ( size "name" -- )
    XMEM? IF
        XMEM-ALLOT CONSTANT
        XMEM-FLOOR-RAISE
    ELSE
        CREATE ALLOT
    THEN ;
