\ =====================================================================
\  networking.f — KDOS Loadable Networking Module
\ =====================================================================
\
\  Ethernet, ARP, IPv4, ICMP, UDP, DHCP, DNS, TCP, TLS, sockets,
\  and the UDP-backed data-port transport.  Load after KDOS with:
\
\      JIT-ON
\      ENTER-USERLAND
\      REQUIRE networking.f
\      JIT-OFF
\
\  REQUIRE is intentional: KDOS reads the large source into external memory
\  in guarded batches without aliasing the BIOS buffer that is still loading
\  KDOS during autoboot.  The caller owns JIT policy; standard autoexec
\  enables it.

PROVIDED networking.f

\ =====================================================================
\  §16  Network Stack — Ethernet Framing
\ =====================================================================
\
\  Bottom-up network stack built on the NIC hardware (§10 data ports).
\  §16 covers Ethernet II frame layout: MAC addresses, EtherType,
\  constants, and frame build/parse words.
\
\  Ethernet II DMA frame layout (no VLAN and no FCS):
\  Link adapters must generate/verify the wire FCS outside this buffer.
\    +0   6 bytes   Destination MAC
\    +6   6 bytes   Source MAC
\    +12  2 bytes   EtherType (big-endian)
\    +14  ...       Payload (up to the 1500-byte IPv4 MTU)
\
\  All multi-byte network fields are big-endian (network byte order).

\ -- Network byte order helpers (big-endian 16-bit) --
: N>H  ( be16 -- he16 )   DUP 8 RSHIFT SWAP 255 AND 8 LSHIFT OR ;
: H>N  ( he16 -- be16 )   N>H ;   \ same swap operation

\ -- Big-endian 16-bit memory access --
: NW@  ( addr -- u16 )   DUP C@ 8 LSHIFT  SWAP 1 + C@ OR ;
: NW!  ( u16 addr -- )   OVER 8 RSHIFT OVER C!  1 + SWAP 255 AND SWAP C! ;

\ -- Ethernet constants --
6  CONSTANT /MAC            \ MAC address length
14 CONSTANT /ETH-HDR        \ Ethernet header length (no VLAN)
1500 CONSTANT IP-MTU        \ Maximum IPv4 packet carried as Ethernet payload
1514 CONSTANT ETH-MTU       \ Maximum no-FCS Ethernet frame size
1500 CONSTANT ETH-MAX-PLD   \ Maximum Ethernet payload

\ -- EtherType constants (big-endian values as seen on wire) --
2048  CONSTANT ETYPE-IP4    \ 0x0800  IPv4
2054  CONSTANT ETYPE-ARP    \ 0x0806  ARP
34525 CONSTANT ETYPE-IP6    \ 0x86DD  IPv6 (reserved, not implemented)

\ -- Broadcast MAC --
CREATE MAC-BCAST  255 C, 255 C, 255 C, 255 C, 255 C, 255 C,

\ -- Our MAC address (6 bytes, copied from NIC at init) --
CREATE MY-MAC  6 ALLOT
: MAC-INIT  ( -- )   NET-MAC@ MY-MAC 6 CMOVE ;

\ -- Shared network transmit-workspace owner --
\ TCP, IP, ARP, UDP, and Ethernet serialize through module-global staging
\ buffers.  Hardware spinlocks are reentrant only by physical core and carry
\ no recursion depth, so lock 12 is paired with an exact core/task owner and
\ software depth.  TLS/credential callers acquire locks 10/11 before this
\ lower lock; the network layer never acquires either upper lock.
12 CONSTANT NET-TX-LOCK
VARIABLE NET-TX-OWNER-CORE
VARIABLE NET-TX-OWNER-TASK
VARIABLE NET-TX-OWNER-DEPTH

: _NET-TX-OWNER-CLEAR  ( -- )
    -1 NET-TX-OWNER-CORE !
    -1 NET-TX-OWNER-TASK !
    0 NET-TX-OWNER-DEPTH ! ;

: _NET-TX-OWNER?  ( -- flag )
    COREID NET-TX-OWNER-CORE @ =
    TASK-ID NET-TX-OWNER-TASK @ = AND ;

: NET-TX-TRY  ( -- ior )
    NET-TX-OWNER-DEPTH @ 0> IF
        _NET-TX-OWNER? 0= IF -1 EXIT THEN
        NET-TX-OWNER-DEPTH @ 1+ DUP 0> 0= IF DROP -1 EXIT THEN
        NET-TX-OWNER-DEPTH ! 0 EXIT
    THEN
    NET-TX-LOCK SPIN@ IF -1 EXIT THEN
    COREID NET-TX-OWNER-CORE !
    TASK-ID NET-TX-OWNER-TASK !
    1 NET-TX-OWNER-DEPTH !
    0 ;

: NET-TX-ACQUIRE  ( -- )
    BEGIN NET-TX-TRY DUP WHILE DROP YIELD? REPEAT DROP ;

: NET-TX-RELEASE  ( -- )
    NET-TX-OWNER-DEPTH @ 0= IF EXIT THEN
    _NET-TX-OWNER? 0= IF EXIT THEN
    NET-TX-OWNER-DEPTH @ 1- DUP NET-TX-OWNER-DEPTH ! IF EXIT THEN
    -1 NET-TX-OWNER-TASK !
    -1 NET-TX-OWNER-CORE !
    NET-TX-LOCK SPIN! ;

: (_NET-TX-WAIT-IDLE)  ( -- )
    BEGIN NET-STATUS 1 AND WHILE YIELD? REPEAT ;

: NET-TX-ACQUIRE-IDLE  ( -- )
    NET-TX-ACQUIRE
    ['] (_NET-TX-WAIT-IDLE) CATCH DUP IF
        >R NET-TX-RELEASE R> THROW
    THEN DROP ;

: (_NET-TX-BUSY?)  ( -- flag )
    NET-STATUS 1 AND 0<> ;

: NET-TX-ADMIT-TRY  ( -- ior )
    NET-TX-TRY DUP IF EXIT THEN DROP
    ['] (_NET-TX-BUSY?) CATCH DUP IF
        >R NET-TX-RELEASE R> THROW
    THEN DROP
    IF NET-TX-RELEASE -1 ELSE 0 THEN ;

: _NET-TX-CATCH-RETURN  ( throw-code -- )
    >R NET-TX-RELEASE R> ?DUP IF THROW THEN ;

_NET-TX-OWNER-CLEAR

\ -- Ethernet TX frame buffer (maximum no-FCS frame) --
CREATE ETH-TX-BUF  ETH-MTU ALLOT

\ -- Ethernet RX frame buffer (maximum no-FCS frame) --
CREATE ETH-RX-BUF  ETH-MTU ALLOT

\ -- Frame header field accessors (given frame base address) --
: ETH-DST   ( frame -- addr )  ;               \ +0
: ETH-SRC   ( frame -- addr )  6 + ;           \ +6
: ETH-TYPE  ( frame -- etype ) 12 + NW@ ;      \ +12, big-endian
: ETH-TYPE! ( etype frame -- ) 12 + NW! ;      \ +12, big-endian
: ETH-PLD   ( frame -- addr )  /ETH-HDR + ;    \ +14

\ -- MAC comparison --
: MAC=  ( addr1 addr2 -- flag )   6 SAMESTR? ;

\ -- Print MAC address --
: .MAC  ( addr -- )
    BASE @ >R HEX
    6 0 DO
        DUP I + C@
        DUP 16 < IF 48 EMIT THEN   \ leading zero for single hex digit
        .
        I 5 < IF 58 EMIT THEN      \ colon separator
    LOOP DROP
    R> BASE ! ;

\ -- Debug: print Ethernet frame header --
: .ETH  ( frame -- )
    ."  dst=" DUP ETH-DST .MAC
    ."   src=" DUP ETH-SRC .MAC
    ."   type=" ETH-TYPE . CR ;

\ -- ETH-BUILD: construct an Ethernet frame in a buffer --
\   ( dst-mac src-mac etype payload pay-len frame -- total-len )
\   Copies dst MAC, src MAC, writes EtherType, copies payload.
\   Returns total frame length (14 + pay-len).
VARIABLE _EB-LEN
: ETH-BUILD  ( dst src etype payload paylen frame -- total )
    >R                              \ save frame addr
    DUP 0< OVER ETH-MAX-PLD > OR IF
        2DROP 2DROP DROP R> DROP 0 EXIT
    THEN
    DUP _EB-LEN !                   \ save paylen
    R@ /ETH-HDR + SWAP CMOVE       \ copy payload to frame+14
    R@ ETH-TYPE!                    \ write EtherType (big-endian)
    R@ ETH-SRC /MAC CMOVE          \ copy src MAC to frame+6
    R@ ETH-DST /MAC CMOVE          \ copy dst MAC to frame+0
    R> DROP                         \ discard frame addr
    _EB-LEN @ /ETH-HDR + ;         \ paylen + 14 = total length

\ -- ETH-BUILD-TX: build frame in ETH-TX-BUF with MY-MAC as source --
\   ( dst-mac etype payload paylen -- total-len )
VARIABLE _ETB-ETYPE
VARIABLE _ETB-PAY
VARIABLE _ETB-PAYLEN
: ETH-BUILD-TX  ( dst etype payload paylen -- total )
    _ETB-PAYLEN !  _ETB-PAY !  _ETB-ETYPE !
    \ stack: dst
    _ETB-PAYLEN @ 0< _ETB-PAYLEN @ ETH-MAX-PLD > OR IF DROP 0 EXIT THEN
    MY-MAC _ETB-ETYPE @ _ETB-PAY @ _ETB-PAYLEN @
    ETH-TX-BUF ETH-BUILD ;

\ -- ETH-PARSE: extract fields from a received frame in ETH-RX-BUF --
\   ( frame -- dst-mac src-mac etype payload paylen )
\   Pushes field addresses/values for inspection.
\   paylen must be computed from total frame length minus /ETH-HDR.
\   This word pushes addresses — caller uses the accessors.

VARIABLE ETH-RX-LEN   0 ETH-RX-LEN !   \ last received frame length

: ETH-FRAME-PAYLEN  ( -- n )   ETH-RX-LEN @ /ETH-HDR - 0 MAX ;
: ETH-IS-IP4?   ( frame -- flag )   ETH-TYPE ETYPE-IP4 = ;
: ETH-IS-ARP?   ( frame -- flag )   ETH-TYPE ETYPE-ARP = ;
: ETH-FOR-US?   ( frame -- flag )
    DUP ETH-DST MY-MAC MAC=         \ unicast to us?
    SWAP ETH-DST MAC-BCAST MAC= OR ; \ or broadcast?

\ -- ETH-SEND: transmit an Ethernet frame via NIC DMA --
\   ( frame len -- )
\   Uses NET-SEND BIOS primitive (sets DMA addr + len, issues SEND cmd).
: (ETH-SEND)  ( frame len -- )
    NET-SEND
    (_NET-TX-WAIT-IDLE) ;

: ETH-SEND  ( frame len -- )
    DUP /ETH-HDR < OVER ETH-MTU > OR IF 2DROP EXIT THEN
    NET-TX-ACQUIRE-IDLE
    ['] (ETH-SEND) CATCH _NET-TX-CATCH-RETURN ;

\ -- ETH-SEND-TX: build and send in one step --
\   The private body requires NET-TX ownership.  The public compatibility word
\   waits for both the shared workspace and the asynchronous NIC DMA buffer.
: (ETH-SEND-TX)  ( dst etype payload paylen -- )
    (_NET-TX-WAIT-IDLE)
    ETH-BUILD-TX                    \ ( total-len )
    DUP 0= IF DROP EXIT THEN
    ETH-TX-BUF SWAP NET-SEND ;     \ send from ETH-TX-BUF

: ETH-SEND-TX  ( dst etype payload paylen -- )
    NET-TX-ACQUIRE-IDLE
    ['] (ETH-SEND-TX) CATCH _NET-TX-CATCH-RETURN ;

\ -- ETH-SEND-TX-TRY: nonblocking, ownership-safe shared-buffer send --
\   ( dst etype payload paylen -- ior )
\   STATUS bit 0 owns the asynchronous RTL TX DMA.  Check it before touching
\   ETH-TX-BUF so neither a rejected command nor a new frame can overwrite
\   bytes still being fetched for the preceding transmission.
: (ETH-SEND-TX-TRY-PUBLIC)  ( dst etype payload paylen -- ior )
    ETH-BUILD-TX
    DUP 0= IF DROP -1 EXIT THEN
    ETH-TX-BUF SWAP NET-SEND
    0 ;

: ETH-SEND-TX-TRY  ( dst etype payload paylen -- ior )
    NET-TX-ADMIT-TRY IF 2DROP 2DROP -1 EXIT THEN
    ['] (ETH-SEND-TX-TRY-PUBLIC) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ Private nonblocking emitter for callers that already own NET-TX.  Keeping
\ the reentrant depth unchanged lets a TCP caller retain ownership through its
\ replay-buffer copy and sequence-state commit after NET-SEND returns.
: (ETH-SEND-TX-TRY)  ( dst etype payload paylen -- ior )
    NET-STATUS 1 AND IF 2DROP 2DROP -1 EXIT THEN
    ETH-BUILD-TX
    DUP 0= IF DROP -1 EXIT THEN
    ETH-TX-BUF SWAP NET-SEND 0 ;

\ -- Transmit statistics --
VARIABLE ETH-TX-COUNT   0 ETH-TX-COUNT !

: (ETH-SEND-COUNTED)  ( frame len -- )
    NET-SEND
    (_NET-TX-WAIT-IDLE)
    1 ETH-TX-COUNT +! ;

: ETH-SEND-COUNTED  ( frame len -- )
    DUP /ETH-HDR < OVER ETH-MTU > OR IF 2DROP EXIT THEN
    NET-TX-ACQUIRE-IDLE
    ['] (ETH-SEND-COUNTED) CATCH _NET-TX-CATCH-RETURN ;

\ -- ETH-RECV: receive an Ethernet frame from NIC into ETH-RX-BUF --
\   ( -- len | 0 )
\   Returns frame length or 0 if no frame available.
\   Stores the length in ETH-RX-LEN for ETH-FRAME-PAYLEN.
VARIABLE ETH-RX-COUNT   0 ETH-RX-COUNT !

: (ETH-RECV)  ( -- len )
    NET-RX? 0= IF 0 ETH-RX-LEN ! 0 EXIT THEN  \ no frame waiting
    ETH-RX-BUF NET-RECV             \ receive into ETH-RX-BUF
    \ Do not expose runts or impossible lengths to header accessors.
    DUP /ETH-HDR <  OVER ETH-MTU > OR IF
        DROP 0 ETH-RX-LEN ! 0 EXIT
    THEN
    DUP ETH-RX-LEN !               \ save length
    DUP 0<> IF 1 ETH-RX-COUNT +! THEN ;

: ETH-RECV  ( -- len )
    NET-TX-ADMIT-TRY IF 0 ETH-RX-LEN ! 0 EXIT THEN
    ['] (ETH-RECV) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ -- NET-IDLE: sleep until network or terminal input, or 20 ms --
\   One wait of a polling loop.  Callers count NET-IDLE calls as their
\   timeout, so the 20 ms bound keeps those timeouts in real time: 200
\   calls are about 4 s with no traffic.  Input ends the wait at once.
: NET-IDLE  ( -- )  20 IDLE-MS ;

\ -- ETH-RECV-WAIT: blocking receive with timeout (in attempts) --
\   ( max-attempts -- len | 0 )
: ETH-RECV-WAIT  ( n -- len )
    0 DO
        ETH-RECV DUP 0<> IF UNLOOP EXIT THEN
        DROP
        NET-IDLE
    LOOP
    0 ;

\ -- ETH-RECV-FILTER: receive, keep only frames for us --
\   ( -- len | 0 )
: ETH-RECV-FILTER  ( -- len )
    ETH-RECV DUP 0= IF EXIT THEN     \ no frame → 0
    ETH-RX-BUF ETH-FOR-US? 0= IF
        DROP 0                        \ not for us → discard
    THEN ;

\ -- Network statistics --
: .NET-STATS  ( -- )
    ."  tx=" ETH-TX-COUNT @ .
    ."  rx=" ETH-RX-COUNT @ . CR ;

\ =====================================================================
\  §16.1  ARP — Address Resolution Protocol
\ =====================================================================
\
\  ARP maps IPv4 addresses to MAC addresses.  We maintain a small
\  static table (8 entries) and support request/reply for resolution.
\
\  ARP table entry layout (32 bytes):
\    +0   4 bytes   IPv4 address (network byte order)
\    +4   6 bytes   MAC address
\    +10  2 bytes   state: free / incomplete / reachable / failed
\    +16  8 bytes   monotonic ms at last accepted probe
\    +24  8 bytes   accepted probe count
\
\  ARP packet layout (28 bytes, inside Ethernet payload):
\    +0   2 bytes   HTYPE (0x0001 = Ethernet)
\    +2   2 bytes   PTYPE (0x0800 = IPv4)
\    +4   1 byte    HLEN  (6)
\    +5   1 byte    PLEN  (4)
\    +6   2 bytes   OPER  (1=request, 2=reply)
\    +8   6 bytes   SHA   (sender hardware address)
\    +14  4 bytes   SPA   (sender protocol address)
\    +18  6 bytes   THA   (target hardware address)
\    +24  4 bytes   TPA   (target protocol address)

\ -- ARP constants --
32 CONSTANT /ARP-ENTRY
8  CONSTANT ARP-MAX-ENTRIES
28 CONSTANT /ARP-PKT
0 CONSTANT ARPS-FREE
1 CONSTANT ARPS-INCOMPLETE
2 CONSTANT ARPS-REACHABLE
3 CONSTANT ARPS-FAILED
1000 CONSTANT ARP-PROBE-INTERVAL   \ milliseconds between accepted probes
3 CONSTANT ARP-MAX-PROBES          \ accepted probes before failure
1000 CONSTANT ARP-FAILED-HOLD-MS    \ retain failure for all current waiters

\ -- ARP table (8 entries × 32 bytes = 256 bytes) --
CREATE ARP-TABLE  ARP-MAX-ENTRIES /ARP-ENTRY * ALLOT
ARP-TABLE ARP-MAX-ENTRIES /ARP-ENTRY * 0 FILL

\ -- Our IPv4 address (4 bytes, network byte order) --
CREATE MY-IP  4 ALLOT
MY-IP 4 0 FILL                 \ 0.0.0.0 until configured

\ -- Gateway and subnet --
CREATE GW-IP  4 ALLOT
GW-IP 4 0 FILL                 \ 0.0.0.0 until configured
CREATE NET-MASK  4 ALLOT
255 NET-MASK C!  255 NET-MASK 1+ C!  255 NET-MASK 2 + C!  0 NET-MASK 3 + C!
\ default 255.255.255.0

\ -- ARP entry accessors --
: ARP-ENTRY  ( idx -- addr )    /ARP-ENTRY * ARP-TABLE + ;
: ARP-E.IP   ( entry -- addr )  ;          \ +0
: ARP-E.MAC  ( entry -- addr )  4 + ;      \ +4
: ARP-E.STATE ( entry -- addr ) 10 + ;      \ +10
: ARP-E.FLAGS ( entry -- addr ) 12 + ;      \ +12
: ARP-E.STAMP ( entry -- addr ) 16 + ;      \ +16
: ARP-E.PROBES ( entry -- addr ) 24 + ;     \ +24
: ARP-E.VALID? ( entry -- flag ) ARP-E.STATE W@ ARPS-REACHABLE = ;
1 CONSTANT ARP-F-REPLY-PENDING
VARIABLE ARP-EVICT-CURSOR  0 ARP-EVICT-CURSOR !

\ -- IPv4 address comparison (4 bytes) --
: IP=  ( addr1 addr2 -- flag )   4 SAMESTR? ;

\ -- IP address store/fetch helpers --
: IP!  ( a b c d addr -- )   \ store dotted quad a.b.c.d
    >R
    R@ 3 + C!    \ d at addr+3
    R@ 2 + C!    \ c at addr+2
    R@ 1+ C!     \ b at addr+1
    R> C! ;      \ a at addr+0

: IP@  ( addr -- a b c d )   \ fetch dotted quad a.b.c.d
    DUP C@ SWAP
    DUP 1+ C@ SWAP
    DUP 2 + C@ SWAP
    3 + C@ ;

\ -- Set our IP address (dotted quad) --
: IP-SET  ( b0 b1 b2 b3 -- )   MY-IP IP! ;

\ -- Print IPv4 address (compact, no trailing space) --
: .IP  ( addr -- )
    DUP C@ .N  46 EMIT
    DUP 1+ C@ .N  46 EMIT
    DUP 2 + C@ .N  46 EMIT
    3 + C@ .N ;

\ -- NEXT-HOP: determine ARP target for a destination IP --
\   If dst is on our subnet (same masked network), ARP-resolve dst
\   directly. Otherwise, ARP-resolve the gateway.
\   If GW-IP is 0.0.0.0 (unconfigured), treat all destinations as on-link.
\   ( dst-ip -- arp-target )
: NEXT-HOP  ( dst -- target )
    \ If gateway is unconfigured (0.0.0.0), treat everything as on-link
    GW-IP C@ GW-IP 1+ C@ OR GW-IP 2 + C@ OR GW-IP 3 + C@ OR
    0= IF EXIT THEN    \ no gateway → return dst as-is
    \ Compute dst AND mask
    DUP C@            NET-MASK C@            AND  >R
    DUP 1+ C@         NET-MASK 1+ C@         AND  >R
    DUP 2 + C@        NET-MASK 2 + C@        AND  >R
    DUP 3 + C@        NET-MASK 3 + C@        AND  >R
    \ Compute my-ip AND mask
    MY-IP C@           NET-MASK C@            AND
    MY-IP 1+ C@        NET-MASK 1+ C@         AND
    MY-IP 2 + C@       NET-MASK 2 + C@        AND
    MY-IP 3 + C@       NET-MASK 3 + C@        AND
    \ Compare: my-masked[3] == dst-masked[3], etc
    R> = SWAP R> = AND SWAP R> = AND SWAP R> = AND
    IF EXIT THEN    \ on-subnet: return dst as-is
    DROP GW-IP ;    \ off-subnet: return gateway

\ -- ARP-LOOKUP: find MAC for a given IPv4 address --
\   ( ip-addr -- mac-addr | 0 )
: ARP-LOOKUP  ( ip -- mac|0 )
    ARP-MAX-ENTRIES 0 DO
        I ARP-ENTRY DUP ARP-E.VALID? IF
            DUP ARP-E.IP 2 PICK IP= IF
                ARP-E.MAC NIP UNLOOP EXIT
            THEN
        THEN
        DROP
    LOOP
    DROP 0 ;

\ -- ARP-FIND: find any owned neighbor entry, regardless of state --
: ARP-FIND  ( ip -- entry | 0 )
    ARP-MAX-ENTRIES 0 DO
        I ARP-ENTRY DUP ARP-E.STATE W@ ARPS-FREE <> IF
            DUP ARP-E.IP 2 PICK IP= IF NIP UNLOOP EXIT THEN
        THEN
        DROP
    LOOP
    DROP 0 ;

\ -- ARP-INSERT: add or update an entry in the ARP table --
\   ( ip-addr mac-addr -- )
\   If ip already exists, update MAC.  Otherwise use first free slot.
VARIABLE _ARP-SLOT
VARIABLE _ARP-CAND
VARIABLE _ARP-EXISTING
VARIABLE _ARP-KEEP-FLAGS

\ Choose capacity for a new neighbor.  A free slot wins; otherwise evict one
\ reachable cache entry in round-robin order.  INCOMPLETE and FAILED entries
\ carry live discovery/failure publication and are never overwritten.
: ARP-SELECT-SLOT  ( -- idx | -1 )
    ARP-MAX-ENTRIES 0 DO
        I ARP-ENTRY ARP-E.STATE W@ ARPS-FREE = IF I UNLOOP EXIT THEN
    LOOP
    ARP-MAX-ENTRIES 0 DO
        ARP-EVICT-CURSOR @ I + ARP-MAX-ENTRIES MOD DUP _ARP-CAND !
        ARP-ENTRY
        DUP ARP-E.STATE W@ ARPS-REACHABLE =
        SWAP ARP-E.FLAGS W@ ARP-F-REPLY-PENDING AND 0= AND IF
            _ARP-CAND @ 1+ ARP-MAX-ENTRIES MOD ARP-EVICT-CURSOR !
            _ARP-CAND @ UNLOOP EXIT
        THEN
    LOOP
    -1 ;

: ARP-INSERT  ( ip mac -- )
    -1 _ARP-SLOT !
    0 _ARP-EXISTING !
    \ A reachable reply atomically supersedes an in-progress or failed probe
    \ for the same neighbor.  Unrelated discovery/failure entries remain.
    ARP-MAX-ENTRIES 0 DO
        I ARP-ENTRY DUP ARP-E.STATE W@ ARPS-FREE <> IF
            ARP-E.IP 2 PICK IP= IF
                I _ARP-SLOT !  -1 _ARP-EXISTING !  LEAVE
            THEN
        ELSE DROP THEN
    LOOP
    _ARP-SLOT @ -1 = IF ARP-SELECT-SLOT _ARP-SLOT ! THEN
    _ARP-SLOT @ -1 = IF 2DROP EXIT THEN  \ table full
    _ARP-SLOT @ ARP-ENTRY >R
    _ARP-EXISTING @ IF
        R@ ARP-E.FLAGS W@ ARP-F-REPLY-PENDING AND
    ELSE 0 THEN
    _ARP-KEEP-FLAGS !
    0 R@ ARP-E.STATE W!                  \ invalidate during publication
    OVER R@ ARP-E.IP 4 CMOVE            \ copy IP
    R@ ARP-E.MAC 6 CMOVE                \ copy MAC
    DROP                                 \ drop ip-addr
    _ARP-KEEP-FLAGS @ R@ ARP-E.FLAGS W!
    0 R@ ARP-E.STAMP !
    0 R@ ARP-E.PROBES !
    ARPS-REACHABLE R> ARP-E.STATE W! ;  \ state is the final publication

\ -- ARP-ENSURE: coalesce one pending neighbor-resolution intent --
\   Returns the existing or newly reserved entry, or 0 when the bounded table
\   has no reclaimable slot.  It does not transmit.
VARIABLE _ARPE-IP
VARIABLE _ARPE-SLOT
: ARP-ENSURE  ( ip -- entry | 0 )
    _ARPE-IP !
    -1 _ARPE-SLOT !
    ARP-MAX-ENTRIES 0 DO
        I ARP-ENTRY DUP ARP-E.STATE W@ ARPS-FREE <> IF
            DUP ARP-E.IP _ARPE-IP @ IP= IF UNLOOP EXIT THEN
        THEN
        DROP
    LOOP
    ARP-SELECT-SLOT _ARPE-SLOT !
    _ARPE-SLOT @ -1 = IF 0 EXIT THEN
    _ARPE-SLOT @ ARP-ENTRY >R
    R@ /ARP-ENTRY 0 FILL
    _ARPE-IP @ R@ ARP-E.IP 4 CMOVE
    ARPS-INCOMPLETE R@ ARP-E.STATE W!
    R> ;

\ -- ARP-CLEAR: clear the ARP table --
: ARP-CLEAR  ( -- )
    ARP-TABLE ARP-MAX-ENTRIES /ARP-ENTRY * 0 FILL
    0 ARP-EVICT-CURSOR ! ;

\ -- .ARP: print the ARP table --
: .ARP  ( -- )
    ."  --- ARP table ---" CR
    ARP-MAX-ENTRIES 0 DO
        I ARP-ENTRY DUP ARP-E.VALID? IF
            ."    " DUP ARP-E.IP .IP ."   -> " ARP-E.MAC .MAC CR
        ELSE
            DROP
        THEN
    LOOP ;

\ -- 10b: ARP request / reply build + parse + resolve --
\ ARP payload is 28 bytes (Ethernet/IPv4):
\   +0  HTYPE  2B  0x0001 (Ethernet)
\   +2  PTYPE  2B  0x0800 (IPv4)
\   +4  HLEN   1B  6
\   +5  PLEN   1B  4
\   +6  OPER   2B  1=request  2=reply
\   +8  SHA    6B  sender MAC
\  +14  SPA    4B  sender IP
\  +18  THA    6B  target MAC
\  +24  TPA    4B  target IP

1 CONSTANT ARP-OP-REQUEST
2 CONSTANT ARP-OP-REPLY

CREATE ARP-PKT-BUF  /ARP-PKT ALLOT   \ 28-byte scratch for building ARP

\ -- field offsets within ARP payload --
: ARP-F.HTYPE  ( buf -- addr )        ;             \ +0
: ARP-F.PTYPE  ( buf -- addr )  2 + ;               \ +2
: ARP-F.HLEN   ( buf -- addr )  4 + ;               \ +4
: ARP-F.PLEN   ( buf -- addr )  5 + ;               \ +5
: ARP-F.OPER   ( buf -- addr )  6 + ;               \ +6
: ARP-F.SHA    ( buf -- addr )  8 + ;               \ +8
: ARP-F.SPA    ( buf -- addr )  14 + ;              \ +14
: ARP-F.THA    ( buf -- addr )  18 + ;              \ +18
: ARP-F.TPA    ( buf -- addr )  24 + ;              \ +24

\ -- ARP-FILL-HDR: set the invariant Ethernet/IPv4 header fields --
: ARP-FILL-HDR  ( buf -- )
    DUP /ARP-PKT 0 FILL        \ zero entire buffer
    DUP ARP-F.HTYPE  0 SWAP C!  DUP ARP-F.HTYPE 1+ 1 SWAP C!   \ HTYPE=1 (BE)
    DUP ARP-F.PTYPE  8 SWAP C!  DUP ARP-F.PTYPE 1+ 0 SWAP C!   \ PTYPE=0x0800 (BE)
    DUP ARP-F.HLEN   6 SWAP C!                                   \ HLEN=6
    ARP-F.PLEN   4 SWAP C! ;                                     \ PLEN=4

\ -- ARP-SET-OPER: write operation code (big-endian 16-bit) --
: ARP-SET-OPER  ( op buf -- )
    ARP-F.OPER  SWAP DUP 8 RSHIFT  ( addr lo hi )
    2 PICK C!  SWAP 1+ C! ;

\ -- ARP-BUILD-REQUEST: build ARP request for target IP --
\ ( target-ip -- buf len )   buf = ARP-PKT-BUF, len = /ARP-PKT
: ARP-BUILD-REQUEST
    ARP-PKT-BUF ARP-FILL-HDR
    ARP-OP-REQUEST ARP-PKT-BUF ARP-SET-OPER
    \ SHA = MY-MAC
    MY-MAC ARP-PKT-BUF ARP-F.SHA 6 CMOVE
    \ SPA = MY-IP
    MY-IP ARP-PKT-BUF ARP-F.SPA 4 CMOVE
    \ THA = 00:00:00:00:00:00  (already zeroed)
    \ TPA = target-ip
    ARP-PKT-BUF ARP-F.TPA 4 CMOVE
    ARP-PKT-BUF /ARP-PKT ;

\ -- ARP-BUILD-REPLY: build ARP reply to a received ARP request --
\ ( rx-arp-buf -- buf len )  builds reply in ARP-PKT-BUF
: ARP-BUILD-REPLY  ( rx-arp -- buf len )
    ARP-PKT-BUF ARP-FILL-HDR
    ARP-OP-REPLY ARP-PKT-BUF ARP-SET-OPER
    \ SHA = MY-MAC
    MY-MAC ARP-PKT-BUF ARP-F.SHA 6 CMOVE
    \ SPA = MY-IP
    MY-IP ARP-PKT-BUF ARP-F.SPA 4 CMOVE
    \ THA = requester's SHA
    DUP ARP-F.SHA ARP-PKT-BUF ARP-F.THA 6 CMOVE
    \ TPA = requester's SPA
    ARP-F.SPA ARP-PKT-BUF ARP-F.TPA 4 CMOVE
    ARP-PKT-BUF /ARP-PKT ;

\ -- ARP-BUILD-REPLY-TO: rebuild a deferred reply from neighbor ownership --
: ARP-BUILD-REPLY-TO  ( entry -- buf len )
    ARP-PKT-BUF ARP-FILL-HDR
    ARP-OP-REPLY ARP-PKT-BUF ARP-SET-OPER
    MY-MAC ARP-PKT-BUF ARP-F.SHA 6 CMOVE
    MY-IP ARP-PKT-BUF ARP-F.SPA 4 CMOVE
    DUP ARP-E.MAC ARP-PKT-BUF ARP-F.THA 6 CMOVE
    ARP-E.IP ARP-PKT-BUF ARP-F.TPA 4 CMOVE
    ARP-PKT-BUF /ARP-PKT ;

\ -- ARP-SEND-REQUEST: broadcast ARP request for target IP --
\ ( target-ip -- )
: (ARP-SEND-REQUEST)
    ARP-BUILD-REQUEST               \ ( buf len )
    >R >R                           \ save buf,len on R
    MAC-BCAST ETYPE-ARP R> R>       \ ( dst etype buf len )
    (ETH-SEND-TX) ;

: ARP-SEND-REQUEST
    NET-TX-ACQUIRE-IDLE
    ['] (ARP-SEND-REQUEST) CATCH _NET-TX-CATCH-RETURN ;

\ Nonblocking ARP probe used by cooperative TCP maintenance.  It never waits
\ for NIC ownership or a reply, and reports success only after the request is
\ admitted to the NIC.
: (ARP-SEND-REQUEST-TRY)  ( target-ip -- ior )
    ARP-BUILD-REQUEST
    >R >R MAC-BCAST ETYPE-ARP R> R>
    (ETH-SEND-TX-TRY) ;

: ARP-SEND-REQUEST-TRY  ( target-ip -- ior )
    NET-TX-ADMIT-TRY IF DROP -1 EXIT THEN
    ['] (ARP-SEND-REQUEST-TRY) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

VARIABLE _ASREP-ENTRY
: (ARP-SEND-REPLY-TRY)  ( entry -- ior )
    DUP _ASREP-ENTRY !
    ARP-BUILD-REPLY-TO
    >R >R _ASREP-ENTRY @ ARP-E.MAC ETYPE-ARP R> R>
    (ETH-SEND-TX-TRY) ;

: ARP-SEND-REPLY-TRY  ( entry -- ior )
    NET-TX-ADMIT-TRY IF DROP -1 EXIT THEN
    ['] (ARP-SEND-REPLY-TRY) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ -- ARP-PARSE-REPLY: extract sender MAC+IP from ARP reply into table --
\ ( arp-buf -- )  feeds ARP-INSERT with sender info
: ARP-PARSE-REPLY  ( arp-buf -- )
    DUP ARP-F.SPA SWAP ARP-F.SHA   \ ( spa sha )
    ARP-INSERT ;

\ -- ARP-IS-REQUEST?: check if ARP payload is a request (OPER=1) --
: ARP-IS-REQUEST?  ( arp-buf -- flag )
    ARP-F.OPER DUP C@ 8 LSHIFT SWAP 1+ C@ +  \ big-endian 16-bit
    ARP-OP-REQUEST = ;

\ -- ARP-IS-REPLY?: check if ARP payload is a reply (OPER=2) --
: ARP-IS-REPLY?  ( arp-buf -- flag )
    ARP-F.OPER DUP C@ 8 LSHIFT SWAP 1+ C@ +
    ARP-OP-REPLY = ;

\ -- ARP-FOR-US?: check if ARP TPA matches MY-IP --
: ARP-FOR-US?  ( arp-buf -- flag )
    ARP-F.TPA MY-IP IP= ;

\ -- ARP-PKT-VALID?: validate the fixed Ethernet/IPv4 ARP tuple. --
\   The caller must first prove that all 28 payload bytes were captured.
: ARP-PKT-VALID?  ( arp-buf -- flag )
    DUP ARP-F.HTYPE NW@ 1 <> IF DROP 0 EXIT THEN
    DUP ARP-F.PTYPE NW@ ETYPE-IP4 <> IF DROP 0 EXIT THEN
    DUP ARP-F.HLEN C@ /MAC <> IF DROP 0 EXIT THEN
    DUP ARP-F.PLEN C@ 4 <> IF DROP 0 EXIT THEN
    DUP ARP-F.OPER NW@ DUP ARP-OP-REQUEST =
    SWAP ARP-OP-REPLY = OR
    SWAP DROP ;

\ -- ARP-FRAME-VALID?: prove capture length and L2/L3 sender agreement. --
: ARP-FRAME-VALID?  ( -- flag )
    ETH-RX-LEN @ /ETH-HDR /ARP-PKT + < IF 0 EXIT THEN
    ETH-RX-BUF ETH-IS-ARP? 0= IF 0 EXIT THEN
    ETH-RX-BUF ETH-PLD DUP ARP-PKT-VALID? 0= IF DROP 0 EXIT THEN
    ARP-F.SHA ETH-RX-BUF ETH-SRC MAC= ;

VARIABLE _ARP-CHECK-IP
: ARP-REPLY-FOR?  ( expected-sender-ip -- flag )
    _ARP-CHECK-IP !
    ARP-FRAME-VALID? 0= IF 0 EXIT THEN
    ETH-RX-BUF ETH-FOR-US? 0= IF 0 EXIT THEN
    ETH-RX-BUF ETH-PLD DUP ARP-IS-REPLY? 0= IF DROP 0 EXIT THEN
    DUP ARP-F.TPA MY-IP IP= 0= IF DROP 0 EXIT THEN
    DUP ARP-F.THA MY-MAC MAC= 0= IF DROP 0 EXIT THEN
    ARP-F.SPA _ARP-CHECK-IP @ IP= ;

CREATE _ARP-RES-IP 4 ALLOT \ owned target IP for ARP-RESOLVE
VARIABLE _ARP-RES-IDLE  \ consecutive empty receive windows
VARIABLE _ARP-RES-SEEN  \ unrelated frames consumed while waiting
\ -- ARP-RESOLVE: resolve IP to MAC, sending request if needed --
\ ( ip-addr -- mac-addr | 0 )
\ First checks table; if miss, sends request & waits for reply.
: ARP-RESOLVE  ( ip -- mac|0 )
    DUP ARP-LOOKUP DUP 0<> IF
        NIP EXIT   \ found in table
    THEN
    DROP                      \ drop the 0
    DUP _ARP-RES-IP 4 CMOVE   \ save before ETH-RX-BUF can be reused
    DUP ARP-ENSURE DROP       \ let async reply learning publish this neighbor
    ARP-SEND-REQUEST           \ broadcast request (consumes ip)
    \ Bound both quiet waits and noisy-link work.  Received broadcast
    \ traffic must not consume the whole reply window before our reply.
    0 _ARP-RES-IDLE !
    0 _ARP-RES-SEEN !
    BEGIN
        3 ETH-RECV-WAIT           \ ( len ) — ETH-RECV uses ETH-RX-BUF internally
        DUP 0 > IF
            0 _ARP-RES-IDLE !
            1 _ARP-RES-SEEN +!
            _ARP-RES-IP ARP-REPLY-FOR? IF
                    ETH-RX-BUF ETH-PLD ARP-PARSE-REPLY
                    _ARP-RES-IP ARP-LOOKUP
                    DUP 0<> IF
                        SWAP DROP   \ drop recv len under mac
                        EXIT
                    THEN
                    DROP   \ drop 0 from failed lookup
            THEN
        ELSE
            1 _ARP-RES-IDLE +!
        THEN
        DROP   \ drop recv len
        _ARP-RES-IDLE @ 10 >=
        _ARP-RES-SEEN @ 64 >= OR
    UNTIL
    0 ;        \ timeout — no reply

\ -- 10c: ARP auto-responder / reply learner --
\ A validated reply addressed to this host is learned even when it belongs to
\ a cooperative, nonblocking probe.  Requests are learned and answered.
\ Returns: -1 if a valid local ARP packet was consumed, 0 otherwise.

: ARP-HANDLE  ( -- flag )
    \ Assumes a frame is already in ETH-RX-BUF
    ARP-FRAME-VALID? 0= IF 0 EXIT THEN
    ETH-RX-BUF ETH-FOR-US? 0= IF 0 EXIT THEN
    ETH-RX-BUF ETH-PLD DUP ARP-IS-REPLY? IF
        ETH-RX-BUF ETH-DST MY-MAC MAC= 0= IF DROP 0 EXIT THEN
        DUP ARP-F.TPA MY-IP IP= 0= IF DROP 0 EXIT THEN
        DUP ARP-F.THA MY-MAC MAC= 0= IF DROP 0 EXIT THEN
        ARP-PARSE-REPLY -1 EXIT
    THEN
    DROP
    ETH-RX-BUF ETH-PLD ARP-IS-REQUEST? 0= IF 0 EXIT THEN
    ETH-RX-BUF ETH-PLD ARP-FOR-US? 0= IF 0 EXIT THEN
    \ It's an ARP request for us — learn the sender
    ETH-RX-BUF ETH-PLD ARP-PARSE-REPLY   \ record sender MAC+IP
    \ The learned entry owns the reply after ETH-RX-BUF is reused.  Make one
    \ nonblocking attempt now and leave the intent queued on backpressure.
    ETH-RX-BUF ETH-PLD ARP-F.SPA ARP-FIND DUP IF
        DUP ARP-E.FLAGS W@ ARP-F-REPLY-PENDING OR
        OVER ARP-E.FLAGS W!
        DUP ARP-SEND-REPLY-TRY 0= IF
            DUP ARP-E.FLAGS W@ ARP-F-REPLY-PENDING INVERT AND
            OVER ARP-E.FLAGS W!
        THEN
    THEN
    DROP
    -1 ;    \ handled

\ -- ARP-POLL: receive one frame; auto-reply if ARP request for us --
\   Returns: received frame length (0 if nothing), with flag on top
\   ( -- len handled? )
: ARP-POLL  ( -- len handled? )
    ETH-RECV DUP 0= IF 0 EXIT THEN   \ no frame → 0 0
    ARP-HANDLE ;

\ ---------------------------------------------------------------------
\  §16.2  IPv4 — minimal, no fragmentation
\ ---------------------------------------------------------------------
\ IPv4 header (20 bytes, no options):
\   +0   ver/ihl  1B   0x45 (v4, 5×4=20 byte header)
\   +1   DSCP/ECN 1B   0x00
\   +2   total-len 2B  header+payload (big-endian)
\   +4   ident    2B   packet ID
\   +6   flags/fo 2B   0x4000 = Don't Fragment
\   +8   TTL      1B   default 64
\   +9   protocol 1B   1=ICMP  6=TCP  17=UDP
\  +10   checksum 2B   header checksum (big-endian)
\  +12   src-ip   4B
\  +16   dst-ip   4B

20 CONSTANT /IP-HDR
1  CONSTANT IP-PROTO-ICMP
6  CONSTANT IP-PROTO-TCP
17 CONSTANT IP-PROTO-UDP
IP-MTU /IP-HDR - CONSTANT IP-PAYLOAD-MAX

CREATE IP-TX-BUF  IP-MTU ALLOT             \ complete IPv4 packet buffer

VARIABLE IP-IDENT    \ rolling packet ID
0 IP-IDENT !

\ -- IPv4 header field accessors (from start of IP header) --
: IP-H.VER     ( hdr -- addr )           ;    \ +0
: IP-H.DSCP    ( hdr -- addr )  1 +  ;        \ +1
: IP-H.TLEN    ( hdr -- addr )  2 +  ;        \ +2  total length (BE)
: IP-H.IDENT   ( hdr -- addr )  4 +  ;        \ +4
: IP-H.FLAGS   ( hdr -- addr )  6 +  ;        \ +6  flags+frag offset (BE)
: IP-H.TTL     ( hdr -- addr )  8 +  ;        \ +8
: IP-H.PROTO   ( hdr -- addr )  9 +  ;        \ +9
: IP-H.CKSUM   ( hdr -- addr )  10 + ;        \ +10 checksum (BE)
: IP-H.SRC     ( hdr -- addr )  12 + ;        \ +12 source IP
: IP-H.DST     ( hdr -- addr )  16 + ;        \ +16 dest IP
: IP-H.DATA    ( hdr -- addr )  /IP-HDR + ;   \ +20 payload

\ -- NW16!: store 16-bit big-endian --
: NW16!  ( val addr -- )
    OVER 8 RSHIFT OVER C!  1+ SWAP 255 AND SWAP C! ;

\ -- NW16@: fetch 16-bit big-endian --
: NW16@  ( addr -- val )
    DUP C@ 8 LSHIFT SWAP 1+ C@ + ;

\ -- IP-CHECKSUM: compute ones-complement checksum over n bytes --
\   ( addr n -- cksum )
VARIABLE _IPCS-SUM
VARIABLE _IPCS-LEN
: IP-CHECKSUM  ( addr n -- cksum )
    DUP 0< IF 2DROP 65535 EXIT THEN
    _IPCS-LEN !
    0 _IPCS-SUM !
    _IPCS-LEN @ 2 / 0 DO            \ iterate complete 16-bit words
        DUP NW16@ _IPCS-SUM @ +
        _IPCS-SUM !
        2 +
    LOOP
    \ Internet checksums pad an odd trailing byte in the high octet; the
    \ pad is conceptual and must not read beyond the admitted message.
    _IPCS-LEN @ 1 AND IF
        DUP C@ 8 LSHIFT _IPCS-SUM @ + _IPCS-SUM !
    THEN
    DROP
    \ fold carries
    _IPCS-SUM @
    BEGIN DUP 65535 > WHILE
        DUP 65535 AND SWAP 16 RSHIFT +
    REPEAT
    65535 XOR ;   \ ones complement

\ -- IP-FILL-HDR: fill invariant IPv4 header fields --
\   ( proto payload-len dst-ip buf -- )
VARIABLE _IPF-BUF
VARIABLE _IPF-DST
VARIABLE _IPF-PLEN
: IP-FILL-HDR  ( proto paylen dst-ip buf -- )
    _IPF-BUF !  _IPF-DST !  _IPF-PLEN !
    \ zero header
    _IPF-BUF @ /IP-HDR 0 FILL
    \ ver/ihl = 0x45
    69 _IPF-BUF @ IP-H.VER C!
    \ total length = header + payload
    _IPF-PLEN @ /IP-HDR + _IPF-BUF @ IP-H.TLEN NW16!
    \ ident
    IP-IDENT @ _IPF-BUF @ IP-H.IDENT NW16!
    IP-IDENT @ 1+ 65535 AND IP-IDENT !
    \ flags = Don't Fragment (0x4000)
    16384 _IPF-BUF @ IP-H.FLAGS NW16!
    \ TTL = 64
    64 _IPF-BUF @ IP-H.TTL C!
    \ protocol
    _IPF-BUF @ IP-H.PROTO C!   \ proto still on stack
    \ source = MY-IP
    MY-IP _IPF-BUF @ IP-H.SRC 4 CMOVE
    \ destination
    _IPF-DST @ _IPF-BUF @ IP-H.DST 4 CMOVE
    \ checksum (computed over header with cksum field = 0)
    _IPF-BUF @ /IP-HDR IP-CHECKSUM
    _IPF-BUF @ IP-H.CKSUM NW16! ;

\ -- IP-BUILD: build IPv4 packet in IP-TX-BUF --
\   ( proto dst-ip payload paylen -- buf total-len )
VARIABLE _IPB-PAY
VARIABLE _IPB-PLEN
: IP-BUILD  ( proto dst-ip payload paylen -- buf total-len )
    _IPB-PLEN !  _IPB-PAY !
    \ Preserve the historical two-result contract, but fail closed before
    \ mutating the static packet buffer when the payload cannot fit.
    _IPB-PLEN @ 0< _IPB-PLEN @ IP-PAYLOAD-MAX > OR IF
        2DROP 0 0 EXIT
    THEN
    \ IP-FILL-HDR ( proto paylen dst-ip buf -- )
    _IPB-PLEN @  SWAP  IP-TX-BUF  IP-FILL-HDR
    \ copy payload after header
    _IPB-PAY @ IP-TX-BUF IP-H.DATA _IPB-PLEN @ CMOVE
    IP-TX-BUF  _IPB-PLEN @ /IP-HDR + ;

\ -- IP-PARSE: extract fields from a received IPv4 header --
\   ( ip-hdr -- proto src-ip dst-ip payload paylen )
: IP-PARSE  ( hdr -- proto src dst data datalen )
    DUP IP-H.PROTO C@            \ proto
    OVER IP-H.SRC                \ src-ip addr
    2 PICK IP-H.DST              \ dst-ip addr
    3 PICK IP-H.DATA             \ payload addr
    4 PICK IP-H.TLEN NW16@
    /IP-HDR -                    \ payload length
    >R >R >R >R >R
    DROP                         \ drop original hdr
    R> R> R> R> R> ;

\ -- IP-VERIFY-CKSUM: check if IP header checksum is valid --
\   ( ip-hdr -- flag )  returns -1 if valid
: IP-VERIFY-CKSUM  ( hdr -- flag )
    /IP-HDR IP-CHECKSUM 0= IF -1 ELSE 0 THEN ;

\ -- IP-LIMITED-BCAST?: recognize 255.255.255.255 only. --
: IP-LIMITED-BCAST?  ( ip -- flag )
    DUP C@ 255 =
    OVER 1+ C@ 255 = AND
    OVER 2 + C@ 255 = AND
    SWAP 3 + C@ 255 = AND ;

: IP-ZERO?  ( ip -- flag )
    DUP C@
    OVER 1+ C@ OR
    OVER 2 + C@ OR
    SWAP 3 + C@ OR 0= ;

: IP-DST-FOR-US?  ( hdr -- flag )
    IP-H.DST DUP IP-LIMITED-BCAST? IF DROP -1 EXIT THEN
    MY-IP IP-ZERO? IF DROP 0 EXIT THEN
    MY-IP IP= ;

\ -- IP-RX-VALID?: validate a captured Ethernet+IPv4 packet before any --
\ -- upper layer is allowed to inspect variable-length fields. --
\   This minimal stack deliberately rejects IPv4 options (IHL must be 5)
\   and all fragments.  Ethernet padding after IP total-length is allowed.
\   ( captured-frame-len -- ip-total-len flag )
VARIABLE _IPRV-FRAME-LEN
VARIABLE _IPRV-HDR
VARIABLE _IPRV-TLEN
: IP-RX-VALID?  ( frame-len -- ip-len flag )
    _IPRV-FRAME-LEN !
    _IPRV-FRAME-LEN @ /ETH-HDR /IP-HDR + < IF 0 0 EXIT THEN
    ETH-RX-BUF ETH-IS-IP4? 0= IF 0 0 EXIT THEN
    ETH-RX-BUF ETH-FOR-US? 0= IF 0 0 EXIT THEN
    ETH-RX-BUF ETH-PLD DUP _IPRV-HDR !
    C@ DUP 4 RSHIFT 4 <> IF DROP 0 0 EXIT THEN
    15 AND 5 <> IF 0 0 EXIT THEN
    _IPRV-HDR @ IP-DST-FOR-US? 0= IF 0 0 EXIT THEN
    _IPRV-HDR @ IP-H.TLEN NW16@ DUP _IPRV-TLEN !
    /IP-HDR < IF 0 0 EXIT THEN
    _IPRV-TLEN @ IP-MTU > IF 0 0 EXIT THEN
    _IPRV-TLEN @ /ETH-HDR + _IPRV-FRAME-LEN @ > IF 0 0 EXIT THEN
    \ Reject the reserved flag, MF, and every nonzero fragment offset.  DF is
    \ the only flag this non-fragmenting stack accepts.
    _IPRV-HDR @ IP-H.FLAGS NW16@ 49151 AND 0<> IF 0 0 EXIT THEN
    _IPRV-HDR @ IP-VERIFY-CKSUM 0= IF 0 0 EXIT THEN
    _IPRV-TLEN @ -1 ;

\ -- 11b: IP-SEND — ARP-resolve → Ethernet → NIC TX --

VARIABLE _IPS-PROTO
VARIABLE _IPS-DST
VARIABLE _IPS-PAY
VARIABLE _IPS-PLEN
VARIABLE _IPS-BUF
VARIABLE _IPS-TLEN
CREATE _IPS-NEXT 4 ALLOT

\ -- IP-SEND: build + send an IPv4 packet over Ethernet --
\   ( proto dst-ip payload paylen -- ior )
\   ior = 0 on success, -1 if ARP resolution failed
\   Uses NEXT-HOP to route via gateway when dst is off-subnet.
: (IP-SEND)  ( proto dst-ip payload paylen -- ior )
    _IPS-PLEN !  _IPS-PAY !  _IPS-DST !  _IPS-PROTO !
    \ Validate before ARP resolution or packet construction: an invalid
    \ request neither transmits a resolution frame nor writes a prefix.
    _IPS-PLEN @ 0< _IPS-PLEN @ IP-PAYLOAD-MAX > OR IF -1 EXIT THEN
    \ Materialize the complete packet while dst/payload still refer to the
    \ caller's capture.  A cache-miss ARP receive may reuse ETH-RX-BUF.
    _IPS-PROTO @ _IPS-DST @ _IPS-PAY @ _IPS-PLEN @ IP-BUILD
    _IPS-TLEN !  _IPS-BUF !
    \ Determine L2 next-hop (gateway if off-subnet)
    _IPS-DST @ NEXT-HOP _IPS-NEXT 4 CMOVE
    _IPS-NEXT ARP-RESOLVE DUP 0= IF
        DROP -1 EXIT                   \ ARP failure
    THEN
    \ stack: mac; packet is already owned in IP-TX-BUF
    _IPS-BUF @ _IPS-TLEN @
    >R >R                              \ R: total-len buf
    ETYPE-IP4 R> R>                    \ stack: mac etype buf total-len
    (ETH-SEND-TX)
    0 ;                                \ success

: IP-SEND  ( proto dst-ip payload paylen -- ior )
    NET-TX-ACQUIRE-IDLE
    ['] (IP-SEND) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ -- IP-SEND-CACHED: one nonblocking send attempt using only ARP cache --
\   ( proto dst-ip payload paylen -- ior )
\   ior = 0 on success, -1 if the request is invalid, the next-hop MAC is not
\   already known, or the local TX engine is busy.  It never sends an ARP
\   request, receives a frame, waits, or calls NET-IDLE.  A cooperative owner
\   can therefore progress discovery and TX backpressure outside its lock.
VARIABLE _IPSC-PROTO
VARIABLE _IPSC-DST
VARIABLE _IPSC-PAY
VARIABLE _IPSC-PLEN
VARIABLE _IPSC-BUF
VARIABLE _IPSC-TLEN
VARIABLE _IPSC-MAC
: (IP-SEND-CACHED)  ( proto dst-ip payload paylen -- ior )
    _IPSC-PLEN !  _IPSC-PAY !  _IPSC-DST !  _IPSC-PROTO !
    _IPSC-PLEN @ 0< _IPSC-PLEN @ IP-PAYLOAD-MAX > OR IF -1 EXIT THEN
    _IPSC-DST @ NEXT-HOP ARP-LOOKUP DUP 0= IF DROP -1 EXIT THEN
    _IPSC-MAC !
    _IPSC-PROTO @ _IPSC-DST @ _IPSC-PAY @ _IPSC-PLEN @ IP-BUILD
    DUP 0= IF 2DROP -1 EXIT THEN
    _IPSC-TLEN !  _IPSC-BUF !
    _IPSC-MAC @ ETYPE-IP4 _IPSC-BUF @ _IPSC-TLEN @ (ETH-SEND-TX-TRY) ;

: IP-SEND-CACHED  ( proto dst-ip payload paylen -- ior )
    NET-TX-TRY IF 2DROP 2DROP -1 EXIT THEN
    ['] (IP-SEND-CACHED) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ -- 11c: IP-RECV — demux incoming Ethernet frames by EtherType --

\ -- IP-RECV: receive an IP packet from the network --
\   Polls ETH-RECV; if EtherType=IPv4 and checksum valid,
\   returns pointer to IP header in ETH-RX-BUF and its length.
\   Also auto-handles ARP requests via ARP-HANDLE.
\   ( -- ip-hdr ip-len | 0 0 )
: IP-RECV  ( -- hdr len | 0 0 )
    ETH-RECV DUP 0= IF 0 EXIT THEN    \ no frame → 0 0
    \ Is it ARP? Handle transparently
    ETH-RX-BUF ETH-IS-ARP? IF
        DROP ARP-HANDLE DROP
        0 0 EXIT
    THEN
    IP-RX-VALID? 0= IF DROP 0 0 EXIT THEN
    \ IP-RX-VALID? returned the bounded total length.
    ETH-RX-BUF ETH-PLD SWAP ;

\ -- IP-RECV-WAIT: blocking IP receive with timeout --
\   ( max-attempts -- hdr len | 0 0 )
: IP-RECV-WAIT  ( n -- hdr len | 0 0 )
    0 DO
        IP-RECV DUP 0<> IF UNLOOP EXIT THEN
        2DROP
    LOOP
    0 0 ;

\ ---------------------------------------------------------------------
\  §16.3  ICMP — echo request / echo reply
\ ---------------------------------------------------------------------
\ ICMP header (8 bytes for echo req/rep):
\   +0  type      1B   8=echo-request  0=echo-reply
\   +1  code      1B   0
\   +2  checksum  2B   (big-endian, over entire ICMP message)
\   +4  ident     2B   (big-endian)
\   +6  seq       2B   (big-endian)
\   +8  data      nB   echo payload

8   CONSTANT /ICMP-HDR
8   CONSTANT ICMP-TYPE-ECHO-REQ
0   CONSTANT ICMP-TYPE-ECHO-REP
IP-PAYLOAD-MAX /ICMP-HDR - CONSTANT ICMP-PAYLOAD-MAX
CREATE ICMP-BUF  IP-PAYLOAD-MAX ALLOT      \ complete ICMP message

\ -- ICMP field accessors --
: ICMP-H.TYPE   ( buf -- addr )          ;       \ +0
: ICMP-H.CODE   ( buf -- addr )  1 +  ;          \ +1
: ICMP-H.CKSUM  ( buf -- addr )  2 +  ;          \ +2
: ICMP-H.IDENT  ( buf -- addr )  4 +  ;          \ +4
: ICMP-H.SEQ    ( buf -- addr )  6 +  ;          \ +6
: ICMP-H.DATA   ( buf -- addr )  /ICMP-HDR + ;   \ +8

\ -- ICMP-IS-ECHO-REQ?: check type=8 --
: ICMP-IS-ECHO-REQ?  ( icmp-buf -- flag )
    ICMP-H.TYPE C@ ICMP-TYPE-ECHO-REQ = ;

\ -- ICMP-IS-ECHO-REP?: check type=0 --
: ICMP-IS-ECHO-REP?  ( icmp-buf -- flag )
    ICMP-H.TYPE C@ ICMP-TYPE-ECHO-REP = ;

VARIABLE ICMP-SEQ    0 ICMP-SEQ !

\ -- ICMP-RX: admit a complete, checksummed ICMP message. --
\   IP-RECV has already bounded ip-len to the captured IPv4 total length;
\   this second boundary prevents type/checksum/echo-field access on a
\   truncated IP payload.
\   ( ip-hdr ip-len -- icmp-buf icmp-len | 0 0 )
VARIABLE _ICRX-HDR
VARIABLE _ICRX-LEN
VARIABLE _ICRX-BUF
: ICMP-RX  ( ip-hdr ip-len -- icmp-buf icmp-len | 0 0 )
    _ICRX-LEN !  _ICRX-HDR !
    _ICRX-LEN @ /IP-HDR /ICMP-HDR + < IF 0 0 EXIT THEN
    _ICRX-LEN @ IP-MTU > IF 0 0 EXIT THEN
    _ICRX-HDR @ IP-H.TLEN NW16@ _ICRX-LEN @ <> IF 0 0 EXIT THEN
    _ICRX-HDR @ IP-H.PROTO C@ IP-PROTO-ICMP <> IF 0 0 EXIT THEN
    _ICRX-LEN @ /IP-HDR - _ICRX-LEN !
    _ICRX-HDR @ IP-H.DATA DUP _ICRX-BUF !
    _ICRX-LEN @ 2DUP IP-CHECKSUM 0<> IF 2DROP 0 0 EXIT THEN ;

\ -- ICMP-BUILD-ECHO-REQ: build echo request --
\   ( payload paylen -- buf total-len )
VARIABLE _ICR-PLEN
VARIABLE _ICR-PAY
: ICMP-BUILD-ECHO-REQ  ( payload paylen -- buf total-len )
    _ICR-PLEN !  _ICR-PAY !
    _ICR-PLEN @ 0< _ICR-PLEN @ ICMP-PAYLOAD-MAX > OR IF
        0 0 EXIT
    THEN
    \ Clear header area
    ICMP-BUF /ICMP-HDR 0 FILL
    \ Type=8 (echo request)
    ICMP-TYPE-ECHO-REQ ICMP-BUF ICMP-H.TYPE C!
    \ Ident = 0x4D50 ("MP")
    19792 ICMP-BUF ICMP-H.IDENT NW16!
    \ Seq number
    ICMP-SEQ @ ICMP-BUF ICMP-H.SEQ NW16!
    ICMP-SEQ @ 1+ 65535 AND ICMP-SEQ !
    \ Copy payload
    _ICR-PAY @ ICMP-BUF ICMP-H.DATA _ICR-PLEN @ CMOVE
    \ Compute checksum over entire ICMP message
    ICMP-BUF _ICR-PLEN @ /ICMP-HDR + IP-CHECKSUM
    ICMP-BUF ICMP-H.CKSUM NW16!
    ICMP-BUF _ICR-PLEN @ /ICMP-HDR + ;

\ -- ICMP-BUILD-ECHO-REP: build echo reply from received echo request --
\   Copies ident, seq, and data from request; sets type=0.
\   ( icmp-req req-total-len -- buf rep-total-len )
VARIABLE _ICREP-REQ
VARIABLE _ICREP-LEN
: ICMP-BUILD-ECHO-REP  ( req rlen -- buf rlen )
    _ICREP-LEN !  _ICREP-REQ !
    _ICREP-LEN @ /ICMP-HDR <
    _ICREP-LEN @ IP-PAYLOAD-MAX > OR IF 0 0 EXIT THEN
    _ICREP-REQ @ ICMP-BUF _ICREP-LEN @ CMOVE
    ICMP-TYPE-ECHO-REP ICMP-BUF ICMP-H.TYPE C!   \ type=0
    \ Recompute checksum
    0 ICMP-BUF ICMP-H.CKSUM NW16!   \ zero checksum field
    ICMP-BUF _ICREP-LEN @ IP-CHECKSUM \ compute over full ICMP message
    ICMP-BUF ICMP-H.CKSUM NW16!
    ICMP-BUF _ICREP-LEN @ ;

\ -- 12b: ICMP auto-responder --

\ -- ICMP-HANDLE: handle an incoming ICMP echo request --
\   Assumes IP-RECV has been called and ip-hdr is on the stack.
\   If it's an echo request for us, sends a reply. Returns flag.
\   ( ip-hdr ip-len -- flag )   -1 if handled
CREATE _ICH-SRC 4 ALLOT
VARIABLE _ICH-HDR
: ICMP-HANDLE  ( ip-hdr ip-len -- flag )
    OVER _ICH-HDR !
    ICMP-RX DUP 0= IF 2DROP 0 EXIT THEN
    OVER ICMP-IS-ECHO-REQ? 0= IF 2DROP 0 EXIT THEN
    OVER ICMP-H.CODE C@ 0<> IF 2DROP 0 EXIT THEN
    \ ETH-RX-BUF is reused by a cache-miss ARP exchange, so retain the
    \ admitted sender address in owned storage before the nested send path.
    _ICH-HDR @ IP-H.SRC _ICH-SRC 4 CMOVE
    \ Build echo reply
    ICMP-BUILD-ECHO-REP                       \ ( buf rlen )
    \ Send via IP to the sender
    >R >R
    IP-PROTO-ICMP _ICH-SRC R> R>             \ ( proto dst buf len )
    IP-SEND DROP                              \ ignore ior
    -1 ;

\ -- PING-POLL: receive one IP frame, auto-reply to pings --
\   ( -- flag )  -1 if ping was handled, 0 otherwise
: PING-POLL  ( -- flag )
    IP-RECV DUP 0= IF DROP EXIT THEN    \ no frame → 0
    ICMP-HANDLE ;

\ -- 32a: PING command — user-facing ICMP echo request --
\ Sends N echo requests to the target IP, waits for replies, prints RTT.
\ Uses PERF-CYCLES for timing.  Target can be on- or off-subnet (NEXT-HOP).

CREATE PING-TARGET  4 ALLOT           \ target IP for current ping
VARIABLE PING-EXPECT-SEQ              \ sequence expected by current wait
VARIABLE PING-RTT                     \ cycle count at send time
VARIABLE PING-SENT                    \ number of echo requests sent
VARIABLE PING-RCVD                    \ number of echo replies received
CREATE PING-PAY  8 ALLOT             \ static payload buffer for echo
PING-PAY 8 65 FILL                   \ fill with 'A'

\ -- PING-SEND1: send one ICMP echo request to PING-TARGET --
\   ( seq -- ior )
: PING-SEND1  ( seq -- ior )
    DUP PING-EXPECT-SEQ !
    ICMP-SEQ !                        \ set sequence number
    PING-PAY 8 ICMP-BUILD-ECHO-REQ   \ ( buf total-len )
    >R >R
    IP-PROTO-ICMP PING-TARGET R> R>   \ ( proto dst buf len )
    IP-SEND ;

\ -- PING-WAIT-REPLY: poll for ICMP echo reply, return flag --
\   Polls up to max-attempts, handles ARP/ICMP passively.
\   ( max-attempts -- reply-flag )
VARIABLE _PWR-SRC-OK
VARIABLE _PWR-BUF
VARIABLE _PWR-LEN
: PING-WAIT-REPLY  ( n -- flag )
    0 DO
        IP-RECV DUP 0<> IF            \ got a frame
            OVER IP-H.SRC PING-TARGET IP= _PWR-SRC-OK !
            ICMP-RX _PWR-LEN ! _PWR-BUF !
            _PWR-LEN @ 0<> IF
                _PWR-SRC-OK @
                _PWR-BUF @ ICMP-IS-ECHO-REP? AND
                _PWR-BUF @ ICMP-H.CODE C@ 0= AND
                _PWR-BUF @ ICMP-H.IDENT NW16@ 19792 = AND
                _PWR-BUF @ ICMP-H.SEQ NW16@ PING-EXPECT-SEQ @ = AND
                IF -1 UNLOOP EXIT THEN       \ matched our request
            THEN
        ELSE
            2DROP                      \ drop the no-frame pair
            NET-IDLE
        THEN
    LOOP
    0 ;                                \ timeout
\   ( ip-addr count -- )
\   Prints summary: bytes, seq, RTT in cycles.
VARIABLE _PING-T0
VARIABLE _PING-FLAG
: PING  ( ip count -- )
    SWAP PING-TARGET 4 CMOVE          \ save target IP
    0 PING-SENT !  0 PING-RCVD !
    ."  PING " PING-TARGET .IP CR
    ( count ) 0 DO
        I PING-SEND1 0= IF
            1 PING-SENT +!
            PERF-CYCLES _PING-T0 !    \ record start time
            50 PING-WAIT-REPLY        \ ( flag )
            _PING-FLAG !
            PERF-CYCLES _PING-T0 @ -  \ elapsed = end - start
            _PING-FLAG @ IF
                1 PING-RCVD +!
                ."    Reply seq=" I .N
                ."   time=" .N ."  cy" CR
            ELSE
                DROP                   \ discard elapsed
                ."    Request timeout seq=" I .N CR
            THEN
        ELSE
            1 PING-SENT +!
            ."    ARP failure seq=" I .N CR
        THEN
    LOOP
    ."  --- " PING-TARGET .IP ."   ping statistics ---" CR
    PING-SENT @ .N ."  sent, "
    PING-RCVD @ .N ."  received" CR ;

\ -- PING-IP: convenience wrapper with dotted-quad --
\   ( a b c d count -- )
CREATE PING-IP-BUF  4 ALLOT
: PING-IP  ( a b c d n -- )
    >R  PING-IP-BUF IP!
    PING-IP-BUF R> PING ;

\ ---------------------------------------------------------------------
\  §16.4  UDP — connectionless datagrams
\ ---------------------------------------------------------------------
\ UDP header (8 bytes):
\   +0  src-port  2B   big-endian
\   +2  dst-port  2B   big-endian
\   +4  length    2B   header + data (big-endian)
\   +6  checksum  2B   pseudo-header checksum (big-endian)

8 CONSTANT /UDP-HDR
IP-PAYLOAD-MAX /UDP-HDR - CONSTANT UDP-PAYLOAD-MAX

CREATE UDP-TX-BUF  IP-PAYLOAD-MAX ALLOT    \ complete max-size UDP datagram

\ -- UDP header field accessors --
: UDP-H.SPORT  ( buf -- addr )           ;   \ +0
: UDP-H.DPORT  ( buf -- addr )  2 +  ;      \ +2
: UDP-H.LEN    ( buf -- addr )  4 +  ;      \ +4
: UDP-H.CKSUM  ( buf -- addr )  6 +  ;      \ +6
: UDP-H.DATA   ( buf -- addr )  /UDP-HDR + ; \ +8

\ -- UDP-CHECKSUM: compute UDP checksum with IPv4 pseudo-header --
\   Pseudo-header: src-ip(4) + dst-ip(4) + 0 + proto(1) + udp-len(2)
\   Then the UDP header + data.
\   ( src-ip dst-ip udp-buf udp-len -- cksum )
VARIABLE _UCK-SUM
: UDP-CHECKSUM  ( src-ip dst-ip udp-buf udp-len -- cksum )
    0 _UCK-SUM !
    \ Accumulate pseudo-header: src-ip (4 bytes → 2 words)
    >R >R                              \ R: udp-buf udp-len→ wait, order: R: udp-len udp-buf
    SWAP                               \ ( dst-ip src-ip )
    DUP NW16@ _UCK-SUM @ + _UCK-SUM !  \ src-ip[0:1]
    2 + NW16@ _UCK-SUM @ + _UCK-SUM !  \ src-ip[2:3]
    DUP NW16@ _UCK-SUM @ + _UCK-SUM !  \ dst-ip[0:1]
    2 + NW16@ _UCK-SUM @ + _UCK-SUM !  \ dst-ip[2:3]
    \ proto=17 as 16-bit: 0x0011
    17 _UCK-SUM @ + _UCK-SUM !
    \ udp-len
    R> R>                              \ ( udp-buf udp-len )
    DUP _UCK-SUM @ + _UCK-SUM !       \ add udp-len to sum
    \ Accumulate UDP header + data (16-bit words)
    DUP 1 AND >R                       \ R: odd-flag
    2 / 0 DO
        DUP NW16@ _UCK-SUM @ + _UCK-SUM !
        2 +
    LOOP
    R> IF DUP C@ 8 LSHIFT _UCK-SUM @ + _UCK-SUM ! THEN
    DROP
    \ Fold carries
    _UCK-SUM @
    BEGIN DUP 65535 > WHILE
        DUP 65535 AND SWAP 16 RSHIFT +
    REPEAT
    65535 XOR ;

\ -- UDP-BUILD: build a UDP datagram in UDP-TX-BUF --
\   ( src-port dst-port payload paylen -- buf udp-total-len )
\   Note: caller must supply src-ip/dst-ip for checksum via UDP-FILL-CKSUM
VARIABLE _UDB-PLEN
VARIABLE _UDB-PAY
: UDP-BUILD  ( sport dport payload paylen -- buf total )
    _UDB-PLEN !  _UDB-PAY !
    _UDB-PLEN @ 0< _UDB-PLEN @ UDP-PAYLOAD-MAX > OR IF
        2DROP 0 0 EXIT
    THEN
    \ Zero header
    UDP-TX-BUF /UDP-HDR 0 FILL
    \ dst-port, src-port
    UDP-TX-BUF UDP-H.DPORT NW16!
    UDP-TX-BUF UDP-H.SPORT NW16!
    \ length = header + payload
    _UDB-PLEN @ /UDP-HDR +
    UDP-TX-BUF UDP-H.LEN NW16!
    \ Copy payload
    _UDB-PAY @ UDP-TX-BUF UDP-H.DATA _UDB-PLEN @ CMOVE
    \ Checksum left as 0 (caller fills via UDP-FILL-CKSUM)
    UDP-TX-BUF  _UDB-PLEN @ /UDP-HDR + ;

\ -- UDP-FILL-CKSUM: compute and store the UDP checksum --
\   ( src-ip dst-ip udp-buf udp-len -- )
VARIABLE _UFC-BUF
VARIABLE _UFC-LEN
: UDP-FILL-CKSUM  ( src-ip dst-ip buf len -- )
    _UFC-LEN !  _UFC-BUF !
    \ Zero the checksum field
    0 _UFC-BUF @ UDP-H.CKSUM NW16!
    \ Compute checksum  ( src-ip dst-ip buf len -- cksum )
    _UFC-BUF @ _UFC-LEN @  UDP-CHECKSUM
    \ Per RFC 768: if checksum is 0, transmit 0xFFFF
    DUP 0= IF DROP 65535 THEN
    _UFC-BUF @ UDP-H.CKSUM NW16! ;

\ -- UDP-PARSE: extract fields from a received UDP datagram --
\   ( udp-buf -- sport dport data datalen )
: UDP-PARSE  ( buf -- sport dport data datalen )
    DUP UDP-H.SPORT NW16@
    OVER UDP-H.DPORT NW16@
    2 PICK UDP-H.DATA
    3 PICK UDP-H.LEN NW16@ /UDP-HDR -
    >R >R >R >R
    DROP
    R> R> R> R> ;

\ -- UDP-VERIFY-CKSUM: verify UDP checksum --
\   ( src-ip dst-ip udp-buf udp-len -- flag )   -1 if valid, 0 if bad
: UDP-VERIFY-CKSUM  ( src-ip dst-ip buf len -- flag )
    \ A zero UDP checksum explicitly means "not supplied" for IPv4.
    1 PICK UDP-H.CKSUM NW16@ 0= IF 2DROP 2DROP -1 EXIT THEN
    UDP-CHECKSUM 0= IF -1 ELSE 0 THEN ;

\ -- 13b: UDP-SEND / UDP-RECV, port demux table --

\ -- Port demux table: maps listening ports to handler XTs --
\   Each entry: 2-cell (port, xt). Up to 8 listeners.
8 CONSTANT /UDP-PORT-MAX
CREATE UDP-PORT-TABLE  /UDP-PORT-MAX 2 * CELLS ALLOT
: UDP-PORT-CLEAR  ( -- )
    UDP-PORT-TABLE /UDP-PORT-MAX 2 * CELLS 0 FILL ;
UDP-PORT-CLEAR

\ -- UDP-PORT-BIND: register a handler for a port --
\   ( port xt -- flag )  -1 if bound, 0 if table full
: UDP-PORT-BIND  ( port xt -- flag )
    /UDP-PORT-MAX 0 DO
        UDP-PORT-TABLE I 2 * CELLS +
        DUP @ 0= IF          \ empty slot
            >R               \ save slot addr
            OVER R@ !        \ store port
            R> CELL+ !       \ store xt
            DROP -1           \ success
            UNLOOP EXIT
        THEN
        DROP
    LOOP
    2DROP 0 ;                 \ table full

\ -- UDP-PORT-UNBIND: remove a port binding --
\   ( port -- )
: UDP-PORT-UNBIND  ( port -- )
    /UDP-PORT-MAX 0 DO
        UDP-PORT-TABLE I 2 * CELLS +
        DUP @ 2 PICK = IF
            DUP 0 SWAP !               \ clear port
            CELL+ 0 SWAP !             \ clear xt
            DROP UNLOOP EXIT
        THEN
        DROP
    LOOP
    DROP ;

\ -- UDP-PORT-LOOKUP: find handler for a port --
\   ( port -- xt | 0 )
: UDP-PORT-LOOKUP  ( port -- xt | 0 )
    /UDP-PORT-MAX 0 DO
        UDP-PORT-TABLE I 2 * CELLS +
        DUP @ 2 PICK = IF
            CELL+ @ NIP
            UNLOOP EXIT
        THEN
        DROP
    LOOP
    DROP 0 ;

\ -- UDP-SEND: send a UDP datagram over IPv4 --
\   ( dst-ip dst-port src-port payload paylen -- ior )
\   ior = 0 on success, -1 on ARP failure
VARIABLE _UDS-DST
VARIABLE _UDS-DPORT
VARIABLE _UDS-SPORT
VARIABLE _UDS-PAY
VARIABLE _UDS-PLEN
: (UDP-SEND)  ( dst-ip dport sport payload paylen -- ior )
    _UDS-PLEN !  _UDS-PAY !  _UDS-SPORT !  _UDS-DPORT !  _UDS-DST !
    _UDS-PLEN @ 0< _UDS-PLEN @ UDP-PAYLOAD-MAX > OR IF -1 EXIT THEN
    \ Build UDP datagram
    _UDS-SPORT @ _UDS-DPORT @ _UDS-PAY @ _UDS-PLEN @
    UDP-BUILD                           \ ( buf udp-len )
    DUP 0= IF 2DROP -1 EXIT THEN
    \ Fill checksum
    2DUP >R >R                          \ save buf/len on R
    MY-IP _UDS-DST @ R> R>             \ ( buf len src dst buf len )
    UDP-FILL-CKSUM                      \ ( buf len )
    \ Send via IP
    >R >R
    IP-PROTO-UDP _UDS-DST @ R> R>      \ ( proto dst buf len )
    IP-SEND ;

: UDP-SEND  ( dst-ip dport sport payload paylen -- ior )
    NET-TX-ACQUIRE-IDLE
    ['] (UDP-SEND) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ -- UDP-RECV: receive a UDP datagram from the network --
\   Receives an IP frame, checks for UDP, verifies checksum.
\   Returns source IP address pointer, UDP header pointer, and UDP length.
\   Also auto-handles ARP (via IP-RECV) and ICMP ping.
\   ( -- src-ip udp-buf udp-len | 0 0 0 )
VARIABLE _UDR-HDR
VARIABLE _UDR-IPLEN
VARIABLE _UDR-BUF
VARIABLE _UDR-LEN
: UDP-RECV  ( -- src-ip udp-buf udp-len | 0 0 0 )
    IP-RECV DUP 0= IF DROP 0 0 EXIT THEN    \ no frame → 0 0 0
    _UDR-IPLEN !  _UDR-HDR !
    \ Auto-handle ICMP pings
    _UDR-HDR @ IP-H.PROTO C@ IP-PROTO-ICMP = IF
        _UDR-HDR @ _UDR-IPLEN @ ICMP-HANDLE DROP
        0 0 0 EXIT
    THEN
    \ Check for UDP
    _UDR-HDR @ IP-H.PROTO C@ IP-PROTO-UDP <> IF
        0 0 0 EXIT
    THEN
    \ Validate the complete UDP header and its length before reading the
    \ checksum field or allowing UDP-CHECKSUM to walk the datagram.
    _UDR-IPLEN @ /IP-HDR - DUP /UDP-HDR < IF
        DROP 0 0 0 EXIT
    THEN
    DROP
    _UDR-HDR @ IP-H.DATA DUP _UDR-BUF !
    UDP-H.LEN NW16@ DUP _UDR-LEN !
    /UDP-HDR < IF 0 0 0 EXIT THEN
    _UDR-LEN @ _UDR-IPLEN @ /IP-HDR - <> IF
        0 0 0 EXIT
    THEN
    \ Verify UDP checksum
    _UDR-HDR @ IP-H.SRC
    _UDR-HDR @ IP-H.DST
    _UDR-BUF @
    _UDR-LEN @
    UDP-VERIFY-CKSUM 0= IF
        0 0 0 EXIT
    THEN
    \ Return ( src-ip udp-buf udp-len )
    _UDR-HDR @ IP-H.SRC
    _UDR-BUF @
    _UDR-LEN @ ;

\ -- UDP-DISPATCH: receive and dispatch to bound port handler --
\   Calls the registered handler xt with ( src-ip sport data dlen -- )
\   ( -- flag )  -1 if dispatched, 0 if not
: UDP-DISPATCH  ( -- flag )
    UDP-RECV DUP 0= IF DROP DROP EXIT THEN    \ no frame → 0
    \ Stack: ( src-ip udp-buf udp-len )
    DROP                                       \ drop udp-len
    DUP UDP-H.DPORT NW16@                     \ get dest port
    UDP-PORT-LOOKUP DUP 0= IF                 \ no handler?
        DROP DROP DROP 0 EXIT
    THEN
    \ Stack: ( src-ip udp-buf xt )
    >R                                         \ save xt
    DUP UDP-H.SPORT NW16@                     \ ( src-ip udp-buf sport )
    OVER UDP-H.DATA                            \ ( src-ip udp-buf sport data )
    2 PICK UDP-H.LEN NW16@ /UDP-HDR -         \ ( src-ip udp-buf sport data dlen )
    >R >R >R
    DROP                                       \ drop udp-buf
    R> R> R>                                   \ ( src-ip sport data dlen )
    R> EXECUTE                                 \ call handler
    -1 ;

\ ---------------------------------------------------------------------
\  §16.5  DHCP — Dynamic Host Configuration Protocol
\ ---------------------------------------------------------------------
\ DHCP uses BOOTP format over UDP 67(server)/68(client).
\ Simplified packet layout (first 240 bytes):
\   +0   op       1B   1=BOOTREQUEST 2=BOOTREPLY
\   +1   htype    1B   1=Ethernet
\   +2   hlen     1B   6
\   +3   hops     1B   0
\   +4   xid      4B   transaction ID
\   +8   secs     2B   0
\  +10   flags    2B   0x8000=broadcast
\  +12   ciaddr   4B   client IP
\  +16   yiaddr   4B   "your" IP (offered)
\  +20   siaddr   4B   server IP
\  +24   giaddr   4B   gateway IP
\  +28   chaddr  16B   client hardware address (MAC + padding)
\  +44   sname   64B   server hostname (unused)
\ +108   file   128B   boot filename (unused)
\ +236   magic    4B   99.130.83.99 = DHCP magic cookie
\ +240   options  var  DHCP options (type, len, data...)

240 CONSTANT /DHCP-HDR
CREATE DHCP-BUF  /DHCP-HDR 312 + ALLOT   \ 548 bytes max (options up to 312)

\ DNS-SERVER-IP: declared here so DHCP can populate it from option 6.
\ Default value (8.8.8.8) is set later in §16.6 DNS.
CREATE DNS-SERVER-IP  4 ALLOT
8 8 8 8 DNS-SERVER-IP IP!

\ DHCP message types (option 53)
1 CONSTANT DHCP-DISCOVER
2 CONSTANT DHCP-OFFER
3 CONSTANT DHCP-REQUEST
5 CONSTANT DHCP-ACK
6 CONSTANT DHCP-NAK

\ DHCP field accessors
: DHCP-F.OP     ( buf -- addr )             ;       \ +0
: DHCP-F.HTYPE  ( buf -- addr )   1 +  ;            \ +1
: DHCP-F.HLEN   ( buf -- addr )   2 +  ;            \ +2
: DHCP-F.XID    ( buf -- addr )   4 +  ;            \ +4
: DHCP-F.FLAGS  ( buf -- addr )  10 + ;              \ +10
: DHCP-F.CIADDR ( buf -- addr )  12 + ;              \ +12
: DHCP-F.YIADDR ( buf -- addr )  16 + ;              \ +16
: DHCP-F.SIADDR ( buf -- addr )  20 + ;              \ +20
: DHCP-F.CHADDR ( buf -- addr )  28 + ;              \ +28
: DHCP-F.MAGIC  ( buf -- addr ) 236 + ;              \ +236
: DHCP-F.OPTS   ( buf -- addr ) 240 + ;              \ +240

VARIABLE DHCP-XID    305419896 DHCP-XID !   \ 0x12345678

: DHCP-NEW-XID  ( -- )
    RANDOM32 DHCP-XID ! ;

1472 CONSTANT DHCP-MSG-MAX
VARIABLE DHCP-MSG-BASE  0 DHCP-MSG-BASE !
VARIABLE DHCP-MSG-END   0 DHCP-MSG-END !

\ Bind all DHCP field and option access to one captured UDP payload.
: DHCP-BOUNDS!  ( buf len -- flag )
    DUP /DHCP-HDR <  OVER DHCP-MSG-MAX > OR IF
        2DROP 0 DHCP-MSG-BASE ! 0 DHCP-MSG-END ! 0 EXIT
    THEN
    OVER DHCP-MSG-BASE !
    + DHCP-MSG-END !
    -1 ;

: DHCP-MSG-BOUNDED?  ( buf -- flag )
    DUP DHCP-MSG-BASE @ =
    SWAP /DHCP-HDR + DHCP-MSG-END @ <= AND ;

\ Convert validated UDP metadata to a bounded DHCP message pointer.
: DHCP-UDP-DATA  ( udp-buf udp-len -- dhcp-buf | 0 )
    DUP /UDP-HDR < IF 2DROP 0 EXIT THEN
    /UDP-HDR - SWAP UDP-H.DATA SWAP
    2DUP DHCP-BOUNDS! 0= IF 2DROP 0 EXIT THEN
    DROP ;

VARIABLE _DOV-PTR
VARIABLE _DOV-LEN
: DHCP-OPTIONS-VALID?  ( buf -- flag )
    DUP DHCP-MSG-BOUNDED? 0= IF DROP 0 EXIT THEN
    DHCP-F.OPTS _DOV-PTR !
    BEGIN
        _DOV-PTR @ DHCP-MSG-END @ >= IF 0 EXIT THEN
        _DOV-PTR @ C@ DUP 255 = IF DROP -1 EXIT THEN
        DUP 0= IF
            DROP _DOV-PTR @ 1+ _DOV-PTR !
        ELSE
            DROP
            _DOV-PTR @ 2 + DHCP-MSG-END @ > IF 0 EXIT THEN
            _DOV-PTR @ 1+ C@ DUP _DOV-LEN !
            _DOV-PTR @ 2 + + DHCP-MSG-END @ > IF 0 EXIT THEN
            _DOV-PTR @ 2 + _DOV-LEN @ + _DOV-PTR !
        THEN
    AGAIN ;

\ -- DHCP-VALIDATE-REPLY: strict validation of incoming DHCP reply --
\   Checks: op=BOOTREPLY(2), magic cookie, xid match, chaddr match
\   ( dhcp-buf -- flag )  -1 if valid, 0 if invalid
: DHCP-VALIDATE-REPLY  ( buf -- flag )
    DUP DHCP-MSG-BOUNDED? 0= IF DROP 0 EXIT THEN
    DUP DHCP-OPTIONS-VALID? 0= IF DROP 0 EXIT THEN
    \ Check op = BOOTREPLY (2)
    DUP DHCP-F.OP C@ 2 <> IF DROP 0 EXIT THEN
    DUP DHCP-F.HTYPE C@ 1 <> IF DROP 0 EXIT THEN
    DUP DHCP-F.HLEN C@ 6 <> IF DROP 0 EXIT THEN
    \ Check magic cookie = 99.130.83.99
    DUP DHCP-F.MAGIC DUP C@ 99 <> IF 2DROP 0 EXIT THEN
    DUP 1+ C@ 130 <> IF 2DROP 0 EXIT THEN
    DUP 2 + C@ 83 <> IF 2DROP 0 EXIT THEN
    3 + C@ 99 <> IF DROP 0 EXIT THEN
    \ Check XID matches
    DUP DHCP-F.XID NW16@ 16 LSHIFT
    OVER DHCP-F.XID 2 + NW16@ OR
    DHCP-XID @ <> IF DROP 0 EXIT THEN
    \ Check chaddr matches MY-MAC (first 6 bytes)
    DUP DHCP-F.CHADDR MY-MAC 6 TUCK COMPARE 0<> IF DROP 0 EXIT THEN
    DROP -1 ;

\ -- DHCP-FILL-COMMON: fill common BOOTP fields --
\   ( buf -- )
: DHCP-FILL-COMMON  ( buf -- )
    DUP /DHCP-HDR 312 + 0 FILL      \ zero entire buffer
    1 OVER DHCP-F.OP C!              \ op = BOOTREQUEST
    1 OVER DHCP-F.HTYPE C!           \ htype = Ethernet
    6 OVER DHCP-F.HLEN C!            \ hlen = 6
    \ xid (4 bytes, big-endian) using two 16-bit stores
    DHCP-XID @ DUP 16 RSHIFT 2 PICK DHCP-F.XID NW16!
    65535 AND OVER DHCP-F.XID 2 + NW16!
    \ flags = broadcast (0x8000)
    32768 OVER DHCP-F.FLAGS NW16!
    \ chaddr = our MAC (6 bytes)
    MY-MAC OVER DHCP-F.CHADDR 6 CMOVE
    \ magic cookie: 99.130.83.99
    DUP DHCP-F.MAGIC
    99 OVER C!  130 OVER 1+ C!  83 OVER 2 + C!  99 SWAP 3 + C!
    DROP ;

\ -- DHCP-ADD-MSGTYPE: append message type option --
\   ( opt-ptr type -- opt-ptr' )
: DHCP-ADD-MSGTYPE  ( ptr type -- ptr' )
    OVER     53 SWAP C!        \ option 53
    OVER 1+   1 SWAP C!        \ length 1
    OVER 2 +     C!            \ value = type
    3 + ;

\ -- DHCP-ADD-END: append end option --
\   ( opt-ptr -- opt-ptr' )
: DHCP-ADD-END  ( ptr -- ptr' )
    255 OVER C!  1+ ;

\ -- DHCP-ADD-REQIP: append requested IP option (50) --
\   ( opt-ptr ip-addr -- opt-ptr' )
: DHCP-ADD-REQIP  ( ptr ip -- ptr' )
    OVER      50 SWAP C!      \ option 50
    OVER 1+    4 SWAP C!      \ length 4
    OVER 2 + SWAP 4 CMOVE     \ copy 4 IP bytes
    6 + ;

\ -- DHCP-ADD-SERVERID: append server identifier option (54) --
\   ( opt-ptr ip-addr -- opt-ptr' )
: DHCP-ADD-SERVERID  ( ptr ip -- ptr' )
    OVER      54 SWAP C!
    OVER 1+    4 SWAP C!
    OVER 2 + SWAP 4 CMOVE
    6 + ;

\ -- DHCP-ADD-PARAMLIST: append Parameter Request List option (55) --
\   Requests: subnet(1), router(3), DNS(6), lease-time(51)
\   ( opt-ptr -- opt-ptr' )
: DHCP-ADD-PARAMLIST  ( ptr -- ptr' )
    55 OVER C!              \ option 55
     4 OVER 1+ C!           \ length 4
     1 OVER 2 + C!          \ subnet mask
     3 OVER 3 + C!          \ router
     6 OVER 4 + C!          \ DNS server
    51 OVER 5 + C!          \ lease time
    6 + ;

VARIABLE _DHB-LEN
: DHCP-FINISH-BUILD  ( end-ptr -- buf len )
    DHCP-BUF - DUP _DHB-LEN !
    DHCP-BUF _DHB-LEN @ DHCP-BOUNDS! DROP
    DHCP-BUF SWAP ;

\ -- DHCP-BUILD-DISCOVER: build a DHCP DISCOVER packet --
\   ( -- buf len )
: DHCP-BUILD-DISCOVER  ( -- buf len )
    DHCP-NEW-XID
    DHCP-BUF DHCP-FILL-COMMON
    DHCP-BUF DHCP-F.OPTS
    DHCP-DISCOVER DHCP-ADD-MSGTYPE
    DHCP-ADD-PARAMLIST
    DHCP-ADD-END
    DHCP-FINISH-BUILD ;

\ -- DHCP-BUILD-REQUEST: build a DHCP REQUEST packet --
\   Requests the offered IP, includes server ID.
\   ( offered-ip server-ip -- buf len )
VARIABLE _DHR-OIP
VARIABLE _DHR-SIP
: DHCP-BUILD-REQUEST  ( offered-ip server-ip -- buf len )
    _DHR-SIP !  _DHR-OIP !
    DHCP-BUF DHCP-FILL-COMMON
    DHCP-BUF DHCP-F.OPTS
    DHCP-REQUEST DHCP-ADD-MSGTYPE
    _DHR-OIP @ DHCP-ADD-REQIP
    _DHR-SIP @ DHCP-ADD-SERVERID
    DHCP-ADD-END
    DHCP-FINISH-BUILD ;

\ -- DHCP-SEND: send a DHCP packet via broadcast UDP --
\   ( buf len -- )  uses src-ip 0.0.0.0, dst-ip 255.255.255.255
VARIABLE _DHS-BUF
VARIABLE _DHS-LEN
CREATE DHCP-BCAST-IP  255 C, 255 C, 255 C, 255 C,
CREATE DHCP-ZERO-IP      0 C,   0 C,   0 C,   0 C,
: DHCP-SEND  ( buf len -- )
    _DHS-LEN !  _DHS-BUF !
    \ Build UDP datagram: sport=68, dport=67
    68 67 _DHS-BUF @ _DHS-LEN @ UDP-BUILD   \ ( udp-buf udp-len )
    DUP 0= IF 2DROP EXIT THEN
    \ Fill UDP checksum with src=0.0.0.0, dst=255.255.255.255
    2DUP >R >R
    DHCP-ZERO-IP DHCP-BCAST-IP R> R> UDP-FILL-CKSUM
    \ Build IP header around UDP payload
    \ IP-FILL-HDR ( proto paylen dst-ip buf -- )
    IP-PROTO-UDP OVER DHCP-BCAST-IP IP-TX-BUF IP-FILL-HDR
    \ Override src=0.0.0.0 (we don't have an IP yet)
    DHCP-ZERO-IP IP-TX-BUF IP-H.SRC 4 CMOVE
    \ Recompute IP header checksum
    0 IP-TX-BUF IP-H.CKSUM NW16!
    IP-TX-BUF /IP-HDR IP-CHECKSUM IP-TX-BUF IP-H.CKSUM NW16!
    \ Copy UDP data after IP header
    \ stack: ( udp-buf udp-len )
    >R
    IP-TX-BUF IP-H.DATA R@ CMOVE     \ copy udp-buf → IP payload area
    \ Send raw Ethernet broadcast
    MAC-BCAST ETYPE-IP4
    IP-TX-BUF R> /IP-HDR +           \ ( mac etype ip-buf total-len )
    ETH-SEND-TX ;

\ -- DHCP-GET-MSGTYPE: extract message type from bounded DHCP options --
\   ( buf -- type | 0 )
VARIABLE _DGM-PTR
VARIABLE _DGM-CODE
VARIABLE _DGM-LEN
: DHCP-GET-MSGTYPE  ( buf -- type )
    DUP DHCP-OPTIONS-VALID? 0= IF DROP 0 EXIT THEN
    DHCP-F.OPTS _DGM-PTR !
    BEGIN
        _DGM-PTR @ C@ DUP _DGM-CODE !
        255 = IF 0 EXIT THEN
        _DGM-CODE @ 0= IF
            _DGM-PTR @ 1+ _DGM-PTR !
        ELSE
            _DGM-PTR @ 1+ C@ _DGM-LEN !
            _DGM-CODE @ 53 = IF
                _DGM-LEN @ 1 <> IF 0 EXIT THEN
                _DGM-PTR @ 2 + C@ EXIT
            THEN
            _DGM-PTR @ 2 + _DGM-LEN @ + _DGM-PTR !
        THEN
    AGAIN ;

\ -- DHCP-GET-OPTION: extract an option from a bounded DHCP packet --
\   ( buf option-code -- addr len | 0 0 )
VARIABLE _DGO-CODE
VARIABLE _DGO-PTR
VARIABLE _DGO-LEN
: DHCP-GET-OPTION  ( buf code -- addr len | 0 0 )
    _DGO-CODE !
    DUP DHCP-OPTIONS-VALID? 0= IF DROP 0 0 EXIT THEN
    DHCP-F.OPTS _DGO-PTR !
    BEGIN
        _DGO-PTR @ C@ DUP 255 = IF DROP 0 0 EXIT THEN
        DUP 0= IF
            DROP _DGO-PTR @ 1+ _DGO-PTR !
        ELSE
            _DGO-PTR @ 1+ C@ _DGO-LEN !
            _DGO-CODE @ = IF
                _DGO-PTR @ 2 + _DGO-LEN @ EXIT
            THEN
            _DGO-PTR @ 2 + _DGO-LEN @ + _DGO-PTR !
        THEN
    AGAIN ;

\ -- DHCP-PARSE-OFFER: parse DHCP OFFER, extract offered IP + server IP --
\   ( dhcp-buf -- offered-ip server-ip | 0 0 )
CREATE DHCP-OFFERED-IP  4 ALLOT
CREATE DHCP-SERVER-IP   4 ALLOT
CREATE DHCP-GW-OFFER    4 ALLOT
CREATE DHCP-MASK-OFFER  4 ALLOT
: DHCP-PARSE-OFFER  ( buf -- offered-ip server-ip | 0 0 )
    DUP DHCP-GET-MSGTYPE DHCP-OFFER <> IF DROP 0 0 EXIT THEN
    \ Offered IP = yiaddr
    DUP DHCP-F.YIADDR DHCP-OFFERED-IP 4 CMOVE
    \ Server IP = siaddr (or option 54)
    DUP DHCP-F.SIADDR DHCP-SERVER-IP 4 CMOVE
    \ Try option 54 (server identifier) as override
    DUP 54 DHCP-GET-OPTION DUP 4 >= IF
        DROP DHCP-SERVER-IP 4 CMOVE
    ELSE
        2DROP
    THEN
    \ Extract subnet mask (option 1) if present
    DUP 1 DHCP-GET-OPTION DUP 4 >= IF
        DROP DHCP-MASK-OFFER 4 CMOVE
    ELSE
        2DROP
    THEN
    \ Extract router/gateway (option 3) if present
    DUP 3 DHCP-GET-OPTION DUP 4 >= IF
        DROP DHCP-GW-OFFER 4 CMOVE
    ELSE
        2DROP
    THEN
    DROP
    DHCP-OFFERED-IP  DHCP-SERVER-IP ;

\ -- DHCP-PARSE-ACK: parse DHCP ACK, configure network --
\   ( dhcp-buf -- flag )  -1 if ACK applied, 0 if not ACK
: DHCP-PARSE-ACK  ( buf -- flag )
    DUP DHCP-GET-MSGTYPE DHCP-ACK <> IF DROP 0 EXIT THEN
    \ Set MY-IP from yiaddr
    DUP DHCP-F.YIADDR MY-IP 4 CMOVE
    \ Set subnet mask from option 1
    DUP 1 DHCP-GET-OPTION DUP 4 >= IF
        DROP NET-MASK 4 CMOVE
    ELSE
        2DROP
    THEN
    \ Set gateway from option 3
    DUP 3 DHCP-GET-OPTION DUP 4 >= IF
        DROP GW-IP 4 CMOVE
    ELSE
        2DROP
    THEN
    \ Set DNS server from option 6 (first 4 bytes = primary DNS)
    DUP 6 DHCP-GET-OPTION DUP 4 >= IF
        DROP DNS-SERVER-IP 4 CMOVE
    ELSE
        2DROP
    THEN
    DROP -1 ;

\ -- DHCP-WAIT-REPLY: wait for a validated DHCP reply on port 68 --
\   ( max-attempts expected-type -- dhcp-buf | 0 )
\   Returns pointer to DHCP data or 0. Validates reply and type.
VARIABLE _DHW-SRC
VARIABLE _DHW-UDP
VARIABLE _DHW-ULEN
VARIABLE _DHW-EXPECTED
: DHCP-WAIT-REPLY  ( n expected-type -- dhcp-buf | 0 )
    _DHW-EXPECTED !
    0 DO
        UDP-RECV DUP 0<> IF
            _DHW-ULEN !  _DHW-UDP !  _DHW-SRC !
            _DHW-UDP @ UDP-H.SPORT NW16@ 67 =
            _DHW-UDP @ UDP-H.DPORT NW16@ 68 = AND IF
                _DHW-UDP @ _DHW-ULEN @ DHCP-UDP-DATA DUP 0<> IF
                    DUP DHCP-VALIDATE-REPLY IF
                        DUP DHCP-GET-MSGTYPE _DHW-EXPECTED @ = IF
                            UNLOOP EXIT
                        THEN
                    THEN
                    DROP
                ELSE
                    DROP
                THEN
            THEN
        ELSE
            2DROP DROP
        THEN
        NET-IDLE
    LOOP
    0 ;

\ -- DHCP-START: run DHCP client with retry/backoff --
\   Retries DISCOVER up to 4 times with increasing wait attempts.
\   ( -- flag )  -1 if success, 0 if failed
VARIABLE _DHST-OIP
VARIABLE _DHST-SIP
: DHCP-START  ( -- flag )
    4 0 DO                           \ retry loop (up to 4 attempts)
        \ Step 1: Send DISCOVER (generates new XID each time)
        DHCP-BUILD-DISCOVER DHCP-SEND
        \ Step 2: Wait for OFFER (increasing patience: 50, 100, 200, 400)
        50 I 0 ?DO 2 * LOOP
        DHCP-OFFER DHCP-WAIT-REPLY
        DUP 0<> IF
            \ Parse OFFER
            DUP DHCP-PARSE-OFFER
            OVER 0= IF 2DROP DROP ELSE
                _DHST-SIP !  _DHST-OIP !
                DROP                     \ drop dhcp-buf
                \ Step 3: Send REQUEST
                _DHST-OIP @ _DHST-SIP @ DHCP-BUILD-REQUEST DHCP-SEND
                \ Step 4: Wait for ACK
                100 DHCP-ACK DHCP-WAIT-REPLY
                DUP 0<> IF
                    DHCP-PARSE-ACK
                    UNLOOP EXIT
                THEN
                DROP
            THEN
        ELSE
            DROP                         \ drop 0
        THEN
    LOOP
    0 ;

\ ---------------------------------------------------------------------
\  §16.6  DNS — Domain Name System (A-record client)
\ ---------------------------------------------------------------------
\ DNS query/response format:
\   +0   ID        2B   transaction ID
\   +2   flags     2B   0x0100 = standard query (RD=1)
\   +4   QDCOUNT   2B   number of questions (1)
\   +6   ANCOUNT   2B   number of answers
\   +8   NSCOUNT   2B   0
\  +10   ARCOUNT   2B   0
\  +12   question  var  encoded domain name + type + class
\        answer    var  name + type + class + TTL + rdlen + rdata

12 CONSTANT /DNS-HDR
253 CONSTANT DNS-NAME-MAX
CREATE DNS-BUF  512 ALLOT  \ max DNS message
\ DNS-SERVER-IP is declared in §16.5 (DHCP) so DHCP-PARSE-ACK can set it.

VARIABLE DNS-ID   RANDOM16 DNS-ID !
VARIABLE DNS-QUERY-LEN      0 DNS-QUERY-LEN !
VARIABLE DNS-QUESTION-LEN   0 DNS-QUESTION-LEN !

VARIABLE _DDV-ADDR
VARIABLE _DDV-LEN
VARIABLE _DDV-LABEL
: DNS-DOMAIN-VALID?  ( addr len -- flag )
    _DDV-LEN !  _DDV-ADDR !
    _DDV-LEN @ 1 < _DDV-LEN @ DNS-NAME-MAX > OR IF 0 EXIT THEN
    0 _DDV-LABEL !
    _DDV-LEN @ 0 DO
        _DDV-ADDR @ I + C@ 46 = IF
            _DDV-LABEL @ 0= IF 0 UNLOOP EXIT THEN
            0 _DDV-LABEL !
        ELSE
            1 _DDV-LABEL +!
            _DDV-LABEL @ 63 > IF 0 UNLOOP EXIT THEN
        THEN
    LOOP
    _DDV-LABEL @ 0<> ;

\ -- DNS-ENCODE-NAME: encode domain name in DNS wire format --
\   Converts "example.com" → [7]example[3]com[0]
\   ( c-addr len buf -- buf end-ptr )
\   c-addr/len is the domain string; buf is where to write.
VARIABLE _DNE-BUF
VARIABLE _DNE-LEN
VARIABLE _DNE-SRC
VARIABLE _DNE-LPTR
: DNS-ENCODE-NAME  ( src slen buf -- buf end )
    _DNE-BUF !              \ save output buffer
    _DNE-LEN !  _DNE-SRC !  \ save source string
    _DNE-BUF @              \ output pointer
    DUP _DNE-LPTR !         \ save label length position
    1+                      \ advance past length byte
    0                        \ label-count = 0
    _DNE-LEN @ 0 DO
        _DNE-SRC @ I + C@
        DUP 46 = IF          \ '.' found
            DROP
            \ store label length at _DNE-LPTR
            OVER _DNE-LPTR @ -  1-   _DNE-LPTR @ C!
            \ set new label length position
            OVER _DNE-LPTR !
            SWAP 1+ SWAP     \ advance output ptr past length byte
        ELSE
            2 PICK C!        \ store character
            SWAP 1+ SWAP     \ advance output ptr
        THEN
    LOOP
    DROP                     \ drop label-count
    \ Store final label length
    DUP _DNE-LPTR @ -  1-  _DNE-LPTR @ C!
    \ Terminate with 0-length label
    0 OVER C!  1+
    _DNE-BUF @ SWAP ;

\ -- DNS-BUILD-QUERY: build a DNS A-record query --
\   ( domain-addr domain-len -- buf total-len )
VARIABLE _DNQ-DADDR
VARIABLE _DNQ-DLEN
: DNS-BUILD-QUERY  ( daddr dlen -- buf total )
    0 DNS-QUERY-LEN !  0 DNS-QUESTION-LEN !
    2DUP DNS-DOMAIN-VALID? 0= IF 2DROP 0 0 EXIT THEN
    _DNQ-DLEN !  _DNQ-DADDR !
    DNS-BUF 512 0 FILL
    \ Header
    DNS-ID @ DNS-BUF NW16!           \ ID
    256 DNS-BUF 2 + NW16!            \ flags = 0x0100 (RD=1)
    1 DNS-BUF 4 + NW16!              \ QDCOUNT = 1
    \ Question section: encoded name + type(A=1) + class(IN=1)
    _DNQ-DADDR @ _DNQ-DLEN @ DNS-BUF /DNS-HDR + DNS-ENCODE-NAME
    NIP                               \ drop buf, keep end ptr
    DUP 1 SWAP NW16!  2 +            \ QTYPE = A (1)
    DUP 1 SWAP NW16!  2 +            \ QCLASS = IN (1)
    DNS-BUF - DUP DNS-QUERY-LEN !     \ total length
    DUP /DNS-HDR - DNS-QUESTION-LEN !
    RANDOM16 DNS-ID !                  \ random ID per query
    DNS-BUF SWAP ;

\ -- DNS-PARSE-RESPONSE: parse DNS response, extract first A record IP --
\   ( buf len -- ip-addr | 0 )   ip-addr points to 4-byte resolved IP
\   Returns 0 if no A record found or response indicates error.
CREATE DNS-RESULT-IP  4 ALLOT

\ Bounded DNS message/name cursor.  Compression pointers are not followed by
\ this A-record parser, but both pointer bytes and the target offset must lie
\ inside the captured message.
VARIABLE _DNS-MSG-BASE
VARIABLE _DNS-MSG-END
VARIABLE _DNS-NAME-PTR
VARIABLE _DNS-NAME-LABEL
VARIABLE _DNS-NAME-OFFSET
: DNS-SKIP-NAME  ( ptr -- ptr' flag )
    _DNS-NAME-PTR !
    BEGIN
        _DNS-NAME-PTR @ _DNS-MSG-END @ >= IF 0 0 EXIT THEN
        _DNS-NAME-PTR @ C@ DUP _DNS-NAME-LABEL !
        0= IF _DNS-NAME-PTR @ 1+ -1 EXIT THEN
        _DNS-NAME-LABEL @ 192 AND 192 = IF
            _DNS-NAME-PTR @ 2 + _DNS-MSG-END @ > IF 0 0 EXIT THEN
            _DNS-NAME-LABEL @ 63 AND 8 LSHIFT
            _DNS-NAME-PTR @ 1+ C@ OR DUP _DNS-NAME-OFFSET !
            _DNS-MSG-END @ _DNS-MSG-BASE @ - >= IF 0 0 EXIT THEN
            _DNS-NAME-PTR @ 2 + -1 EXIT
        THEN
        _DNS-NAME-LABEL @ 192 AND 0<> IF 0 0 EXIT THEN
        _DNS-NAME-PTR @ 1+ _DNS-NAME-LABEL @ +
        DUP _DNS-MSG-END @ > IF DROP 0 0 EXIT THEN
        _DNS-NAME-PTR !
    AGAIN ;

VARIABLE _DNP-BUF
VARIABLE _DNP-LEN
VARIABLE _DNP-PTR
VARIABLE _DNP-ANCOUNT
VARIABLE _DNP-RDLEN
: DNS-PARSE-RESPONSE  ( buf len -- ip | 0 )
    _DNP-LEN !  _DNP-BUF !
    _DNP-LEN @ /DNS-HDR < _DNP-LEN @ 512 > OR IF 0 EXIT THEN
    _DNP-BUF @ _DNS-MSG-BASE !
    _DNP-BUF @ _DNP-LEN @ + _DNS-MSG-END !
    \ Check response flag (bit 15 of flags = QR must be 1)
    _DNP-BUF @ 2 + NW16@ 32768 AND 0= IF 0 EXIT THEN
    \ Standard query opcode only, and reject truncated UDP responses.
    _DNP-BUF @ 2 + NW16@ 30720 AND 0<> IF 0 EXIT THEN
    _DNP-BUF @ 2 + NW16@ 512 AND 0<> IF 0 EXIT THEN
    \ Check RCODE (lower 4 bits of flags) = 0
    _DNP-BUF @ 2 + NW16@ 15 AND 0<> IF 0 EXIT THEN
    \ This resolver sent exactly one A/IN question.
    _DNP-BUF @ 4 + NW16@ 1 <> IF 0 EXIT THEN
    _DNP-BUF @ 6 + NW16@ _DNP-ANCOUNT !
    _DNP-BUF @ /DNS-HDR + DNS-SKIP-NAME 0= IF DROP 0 EXIT THEN
    _DNP-PTR !
    _DNP-PTR @ 4 + _DNS-MSG-END @ > IF 0 EXIT THEN
    _DNP-PTR @ NW16@ 1 <> IF 0 EXIT THEN
    _DNP-PTR @ 2 + NW16@ 1 <> IF 0 EXIT THEN
    _DNP-PTR @ 4 + _DNP-PTR !
    \ Now sitting at the answer section
    _DNP-ANCOUNT @ 0 DO
        _DNP-PTR @ DNS-SKIP-NAME 0= IF DROP 0 UNLOOP EXIT THEN
        _DNP-PTR !
        _DNP-PTR @ 10 + _DNS-MSG-END @ > IF 0 UNLOOP EXIT THEN
        _DNP-PTR @ 8 + NW16@ DUP _DNP-RDLEN !
        _DNP-PTR @ 10 + + _DNS-MSG-END @ > IF 0 UNLOOP EXIT THEN
        \ Read TYPE (2B), CLASS (2B), and only then bounded RDATA.
        _DNP-PTR @ NW16@ 1 = IF
            _DNP-PTR @ 2 + NW16@ 1 = IF
                \ TTL at +4 (4B), RDLENGTH at +8 (2B), RDATA at +10
                _DNP-RDLEN @ 4 = IF
                    _DNP-PTR @ 10 + DNS-RESULT-IP 4 CMOVE
                    DNS-RESULT-IP
                    UNLOOP EXIT
                THEN
            THEN
        THEN
        _DNP-PTR @ 10 + _DNP-RDLEN @ + _DNP-PTR !
    LOOP
    0 ;

\ Match the transaction and exact echoed question retained in DNS-BUF.
\ Source/destination tuple checks belong to DNS-RESOLVE, where UDP metadata
\ is still available.
VARIABLE _DNM-BUF
VARIABLE _DNM-LEN
: DNS-RESPONSE-MATCH?  ( buf len -- flag )
    _DNM-LEN !  _DNM-BUF !
    DNS-QUERY-LEN @ 0= IF 0 EXIT THEN
    _DNM-LEN @ /DNS-HDR < IF 0 EXIT THEN
    _DNM-BUF @ NW16@ DNS-BUF NW16@ <> IF 0 EXIT THEN
    _DNM-BUF @ 4 + NW16@ 1 <> IF 0 EXIT THEN
    DNS-QUESTION-LEN @ 0= IF 0 EXIT THEN
    /DNS-HDR DNS-QUESTION-LEN @ + _DNM-LEN @ > IF 0 EXIT THEN
    _DNM-BUF @ /DNS-HDR +
    DNS-BUF /DNS-HDR +
    DNS-QUESTION-LEN @ SAMESTR? ;

\ -- DNS-RESOLVE: resolve a domain name to an IP address --
\   ( c-addr len -- ip-addr | 0 )
\   Sends DNS query to DNS-SERVER-IP, waits for response.
VARIABLE _DNR-DADDR
VARIABLE _DNR-DLEN
VARIABLE _DNR-SRC
VARIABLE _DNR-UDP
VARIABLE _DNR-ULEN
: DNS-RESOLVE  ( daddr dlen -- ip | 0 )
    _DNR-DLEN !  _DNR-DADDR !
    \ Build query
    _DNR-DADDR @ _DNR-DLEN @ DNS-BUILD-QUERY
    DUP 0= IF 2DROP 0 EXIT THEN
    \ Send via UDP to DNS server, port 53
    \ DNS-BUILD-QUERY returns ( buf total )
    \ UDP-SEND expects ( dst-ip dport sport payload paylen )
    >R >R
    DNS-SERVER-IP 53 12345 R> R>     \ ( dst-ip dport sport payload paylen )
    UDP-SEND 0<> IF 0 EXIT THEN
    \ Wait for response on our port 12345
    50 0 DO
        UDP-RECV DUP 0<> IF
            _DNR-ULEN !  _DNR-UDP !  _DNR-SRC !
            _DNR-SRC @ DNS-SERVER-IP IP=
            _DNR-UDP @ UDP-H.SPORT NW16@ 53 = AND
            _DNR-UDP @ UDP-H.DPORT NW16@ 12345 = AND IF
                _DNR-UDP @ UDP-H.DATA
                _DNR-ULEN @ /UDP-HDR -
                2DUP DNS-RESPONSE-MATCH? IF
                    DNS-PARSE-RESPONSE
                    UNLOOP EXIT
                THEN
                2DROP
            THEN
        ELSE
            2DROP DROP               \ drop the three no-frame zeros
        THEN
        NET-IDLE
    LOOP
    0 ;

\ DNS-LOOKUP ( "name" -- ip | 0 )  Parse domain from input, resolve via DNS.
: DNS-LOOKUP  BL WORD COUNT DNS-RESOLVE ;

\ =====================================================================
\  §16.7  TCP — Transmission Control Protocol (RFC 793/9293)
\ =====================================================================
\ Bounded TCP implementation: 3-way handshake, one retained data segment,
\ a receive ring, fast/RTO retransmit, and graceful teardown.  This is a
\ deliberately stop-and-wait sender, not a general sliding-window engine.
\
\ Design:
\   - 16–256 TCB (Transmission Control Block) slots (dynamic, XMEM-scaled)
\   - Each TCB owns one retained 1460-byte TX segment and a 4096-byte RX ring
\   - TIME_WAIT reaper (60 s 2×MSL) with scavenge-on-alloc
\   - Data RTO = 1 s initial, bounded exponential backoff and retry count
\   - ISN via RANDOM32 for security
\   - MSS = 1460 (Ethernet MTU − IP − TCP headers)

\ -- TCP constants --
20 CONSTANT /TCP-HDR              \ minimum TCP header (no options)
16 VALUE /TCP-MAX-CONN            \ max simultaneous connections (set by NET-TABLES-INIT)
1460 CONSTANT TCP-MSS             \ Max Segment Size (1500-20-20)
4096 CONSTANT /TCP-RXBUF          \ per-connection RX ring buffer
1460 CONSTANT /TCP-TXBUF          \ per-connection TX buffer (1 MSS)
1000 CONSTANT TCP-RTO-INITIAL     \ initial data retransmit timeout (ms)
60000 CONSTANT TCP-RTO-MAX        \ maximum data retransmit timeout (ms)
5 CONSTANT TCP-MAX-RETRIES        \ retransmissions before terminal failure
1001 CONSTANT TCP-FAIL-RETRY-EXHAUSTED
1002 CONSTANT TCP-FAIL-PEER-RESET
1003 CONSTANT TCP-FAIL-PROTOCOL
1004 CONSTANT TCP-FAIL-NEIGHBOR-UNREACHABLE
1005 CONSTANT TCP-FAIL-ADMISSION-TIMEOUT
1 CONSTANT TCP-F-ACK-PENDING      \ cumulative/window ACK still owed
2 CONSTANT TCP-F-ARP-PENDING      \ retained replay awaits neighbor discovery
4 CONSTANT TCP-F-CONTROL-STALLED  \ due control replay not locally admitted
-4214 CONSTANT NET-E-TABLES-INITIALIZED
-4215 CONSTANT NET-E-TABLES-LIVE

\ -- TCP flags (bit positions in flags byte) --
1   CONSTANT TCP-FIN
2   CONSTANT TCP-SYN
4   CONSTANT TCP-RST
8   CONSTANT TCP-PSH
16  CONSTANT TCP-ACK
32  CONSTANT TCP-URG

\ -- TCP states (RFC 793 state machine) --
0  CONSTANT TCPS-CLOSED
1  CONSTANT TCPS-LISTEN
2  CONSTANT TCPS-SYN-SENT
3  CONSTANT TCPS-SYN-RCVD
4  CONSTANT TCPS-ESTABLISHED
5  CONSTANT TCPS-FIN-WAIT-1
6  CONSTANT TCPS-FIN-WAIT-2
7  CONSTANT TCPS-CLOSE-WAIT
8  CONSTANT TCPS-CLOSING
9  CONSTANT TCPS-LAST-ACK
10 CONSTANT TCPS-TIME-WAIT
11 CONSTANT TCPS-FAILED            \ owner-visible terminal failure; owner reclaims
12 CONSTANT TCPS-RESERVED          \ allocator-owned, not yet protocol-visible

\ =====================================================================
\  TCB — Transmission Control Block
\ =====================================================================
\ Each TCB is a contiguous region.  Field offsets:
\   +0   STATE       1 cell    TCP state enum
\   +8   LOCAL-PORT  1 cell    local port number
\  +16   REMOTE-PORT 1 cell    remote port number
\  +24   REMOTE-IP   4 bytes   remote IPv4 address
\  +32   SND-UNA     1 cell    oldest unACKed seq
\  +40   SND-NXT     1 cell    next seq to send
\  +48   SND-WND     1 cell    send window (peer's RWND)
\  +56   RCV-NXT     1 cell    next expected seq from peer
\  +64   RCV-WND     1 cell    our receive window
\  +72   ISS         1 cell    initial send seq
\  +80   IRS         1 cell    initial recv seq (peer's ISN)
\  +88   RTO-TIMER   1 cell    MS@ at last retained-data attempt or TIME_WAIT entry
\  +96   RTO-VALUE   1 cell    current data RTO in milliseconds
\ +104   RETRIES     1 cell    retransmit attempt count
\ +112   TX-BUF      1460B     outgoing data (1 MSS)
\ +1572  TX-LEN      1 cell    bytes in TX-BUF
\ +1580  RX-BUF      4096B     incoming data ring
\ +5676  RX-HEAD     1 cell    ring read position
\ +5684  RX-TAIL     1 cell    ring write position
\ +5692  RX-COUNT    1 cell    bytes available in RX ring
\ +5700  CWND        1 cell    congestion window (bytes)
\ +5708  SSTHRESH    1 cell    slow-start threshold
\ +5716  DUP-ACKS    1 cell    duplicate ACK counter
\ +5724  AQ-HEAD     1 cell    accept-queue read index (listeners only)
\ +5732  AQ-TAIL     1 cell    accept-queue write index
\ +5740  AQ-COUNT    1 cell    accept-queue entries queued
\ +5748  AQ-SLOTS    64 bytes  8 TCB-pointer slots (8×8)
\ +5812  (pad to 5816)
\ +5816  FLAGS        1 cell    durable maintenance intents
\ +5824  FAILURE      1 cell    exact terminal TCP-FAIL-* reason
\ +5832  GENERATION   1 cell    nonzero slot incarnation; never reused
\ +5840  PARENT-H1    1 cell    passive listener slot+1 while unclaimed
\ +5848  PARENT-GEN   1 cell    exact passive listener incarnation
\ +5856  OWNER        1 cell    exact attached socket/context address
\ +5864  AUTH-STATE   1 cell    passive/queued/attached ownership state
\ +5872  AQ-RESERVED  1 cell    half-open plus completed backlog reservations
\ +5880  AQ-GENS      64 bytes  generation paired with each AQ-SLOTS token
\ +5944  CONTROL-STALL 1 cell    first due control non-admission timestamp
5952 CONSTANT /TCB               \ size of one TCB

\ -- TCB table (dynamic, XMEM-backed) --
VARIABLE TCP-TCBS   0 TCP-TCBS !

\ -- TCB field accessors (add to TCB base) --
: TCB.STATE       ( tcb -- addr )          ;
: TCB.LOCAL-PORT  ( tcb -- addr )  8  + ;
: TCB.REMOTE-PORT ( tcb -- addr )  16 + ;
: TCB.REMOTE-IP   ( tcb -- addr )  24 + ;
: TCB.SND-UNA     ( tcb -- addr )  32 + ;
: TCB.SND-NXT     ( tcb -- addr )  40 + ;
: TCB.SND-WND     ( tcb -- addr )  48 + ;
: TCB.RCV-NXT     ( tcb -- addr )  56 + ;
: TCB.RCV-WND     ( tcb -- addr )  64 + ;
: TCB.ISS         ( tcb -- addr )  72 + ;
: TCB.IRS         ( tcb -- addr )  80 + ;
: TCB.RTO-TIMER   ( tcb -- addr )  88 + ;
: TCB.RTO-VALUE   ( tcb -- addr )  96 + ;
: TCB.RETRIES     ( tcb -- addr ) 104 + ;
: TCB.TX-BUF      ( tcb -- addr ) 112 + ;
: TCB.TX-LEN      ( tcb -- addr ) 1572 + ;
: TCB.RX-BUF      ( tcb -- addr ) 1580 + ;
: TCB.RX-HEAD     ( tcb -- addr ) 5676 + ;
: TCB.RX-TAIL     ( tcb -- addr ) 5684 + ;
: TCB.RX-COUNT    ( tcb -- addr ) 5692 + ;
: TCB.CWND        ( tcb -- addr ) 5700 + ;
: TCB.SSTHRESH    ( tcb -- addr ) 5708 + ;
: TCB.DUP-ACKS    ( tcb -- addr ) 5716 + ;
: TCB.AQ-HEAD     ( tcb -- addr ) 5724 + ;
: TCB.AQ-TAIL     ( tcb -- addr ) 5732 + ;
: TCB.AQ-COUNT    ( tcb -- addr ) 5740 + ;
: TCB.AQ-SLOTS    ( tcb -- addr ) 5748 + ;
: TCB.FLAGS       ( tcb -- addr ) 5816 + ;
: TCB.FAILURE     ( tcb -- addr ) 5824 + ;
: TCB.GENERATION  ( tcb -- addr ) 5832 + ;
: TCB.PARENT-H1   ( tcb -- addr ) 5840 + ;
: TCB.PARENT-GEN  ( tcb -- addr ) 5848 + ;
: TCB.OWNER       ( tcb -- addr ) 5856 + ;
: TCB.AUTH-STATE  ( tcb -- addr ) 5864 + ;
: TCB.AQ-RESERVED ( tcb -- addr ) 5872 + ;
: TCB.AQ-GENS     ( tcb -- addr ) 5880 + ;
: TCB.CONTROL-STALL ( tcb -- addr ) 5944 + ;

0 CONSTANT TCP-AUTH-NONE
1 CONSTANT TCP-AUTH-HALF-OPEN
2 CONSTANT TCP-AUTH-QUEUED
3 CONSTANT TCP-AUTH-ATTACHED

\ -- Accept-queue constants --
8 CONSTANT /AQ-CAP                \ max completed connections per listener

\ -- AQ-FULL? ( tcb -- flag ) --
: AQ-FULL?  ( tcb -- flag )
    DUP TCB.AQ-COUNT @ /AQ-CAP >=
    SWAP TCB.AQ-RESERVED @ /AQ-CAP >= OR ;

: AQ-RESERVE  ( listener -- flag )
    DUP TCB.STATE @ TCPS-LISTEN <> IF DROP 0 EXIT THEN
    DUP AQ-FULL? IF DROP 0 EXIT THEN
    1 SWAP TCB.AQ-RESERVED +!
    -1 ;

: AQ-RELEASE  ( listener -- )
    DUP TCB.AQ-RESERVED @ 0> IF
        -1 SWAP TCB.AQ-RESERVED +!
    ELSE
        DROP
    THEN ;

\ -- AQ-PUSH: enqueue a completed TCB pointer into listener's accept queue --
\   ( new-tcb listener-tcb -- flag )  flag: -1 ok, 0 full
VARIABLE _AQP-CHILD
VARIABLE _AQP-LISTENER

: AQ-PUSH  ( new-tcb listener -- flag )
    _AQP-LISTENER ! _AQP-CHILD !
    _AQP-LISTENER @ TCB.STATE @ TCPS-LISTEN <> IF 0 EXIT THEN
    _AQP-LISTENER @ TCB.AQ-COUNT @ /AQ-CAP >= IF 0 EXIT THEN
    _AQP-LISTENER @ TCB.AQ-RESERVED @
    _AQP-LISTENER @ TCB.AQ-COUNT @ <= IF 0 EXIT THEN
    _AQP-CHILD @ TCB.AUTH-STATE @ TCP-AUTH-HALF-OPEN <> IF 0 EXIT THEN
    _AQP-CHILD @ TCB.PARENT-H1 @
    _AQP-LISTENER @ TCP-TCBS @ - /TCB / 1+ <> IF 0 EXIT THEN
    _AQP-CHILD @ TCB.PARENT-GEN @
    _AQP-LISTENER @ TCB.GENERATION @ <> IF 0 EXIT THEN
    _AQP-LISTENER @ TCB.AQ-TAIL @ 8 *
    DUP _AQP-LISTENER @ TCB.AQ-SLOTS +
    _AQP-CHILD @ TCP-TCBS @ - /TCB / 1+ SWAP !
    _AQP-LISTENER @ TCB.AQ-GENS +
    _AQP-CHILD @ TCB.GENERATION @ SWAP !
    _AQP-LISTENER @ TCB.AQ-TAIL @ 1+ /AQ-CAP MOD
    _AQP-LISTENER @ TCB.AQ-TAIL !
    1 _AQP-LISTENER @ TCB.AQ-COUNT +!
    TCP-AUTH-QUEUED _AQP-CHILD @ TCB.AUTH-STATE !
    -1 ;

\ -- AQ-POP: dequeue the oldest generation-bearing child token --
\   ( listener-tcb -- slot+1 generation | 0 0 )
VARIABLE _AQPOP-LISTENER
VARIABLE _AQPOP-OFF
VARIABLE _AQPOP-H1
VARIABLE _AQPOP-GEN

: AQ-POP  ( listener -- h1 generation | 0 0 )
    DUP TCB.AQ-COUNT @ 0= IF DROP 0 0 EXIT THEN
    DUP _AQPOP-LISTENER !
    TCB.AQ-HEAD @ 8 * _AQPOP-OFF !
    _AQPOP-LISTENER @ TCB.AQ-SLOTS _AQPOP-OFF @ +
    DUP @ _AQPOP-H1 ! 0 SWAP !
    _AQPOP-LISTENER @ TCB.AQ-GENS _AQPOP-OFF @ +
    DUP @ _AQPOP-GEN ! 0 SWAP !
    _AQPOP-LISTENER @ TCB.AQ-HEAD @ 1+ /AQ-CAP MOD
    _AQPOP-LISTENER @ TCB.AQ-HEAD !
    -1 _AQPOP-LISTENER @ TCB.AQ-COUNT +!
    _AQPOP-LISTENER @ AQ-RELEASE
    _AQPOP-H1 @ _AQPOP-GEN @ ;

: AQ-PEEK  ( listener -- h1 generation | 0 0 )
    DUP TCB.AQ-COUNT @ 0= IF DROP 0 0 EXIT THEN
    DUP TCB.AQ-HEAD @ 8 *
    2DUP SWAP TCB.AQ-SLOTS + @
    >R SWAP TCB.AQ-GENS + @ R> SWAP ;

\ -- TCB table allocation --
\   Sized by NET-TABLES-INIT based on available XMEM.
\   Each TCB is 5952 bytes; the complete network-table set grows to fill
\   up to 25% of XMEM (capped at 256 connections).
: TCP-TCBS-SETUP  ( -- )
    TCP-TCBS @ IF NET-E-TABLES-INITIALIZED THROW THEN
    /TCB /TCP-MAX-CONN *             ( size )
    XMEM? IF
        XMEM-ALLOT                    ( addr — in ext RAM )
    ELSE
        DUP ?DICT-ROOM HERE SWAP ALLOT ( addr — in Bank 0 )
    THEN
    DUP TCP-TCBS !
    /TCB /TCP-MAX-CONN * 0 FILL ;

\ (deferred to NET-TABLES-INIT below)

\ -- TCB-N: get TCB pointer for connection index 0..N-1 --
: TCB-N  ( n -- tcb )  /TCB * TCP-TCBS @ + ;

: TCB-MEMBER?  ( tcb -- flag )
    TCP-TCBS @ DUP 0= IF 2DROP 0 EXIT THEN
    2DUP U< IF 2DROP 0 EXIT THEN
    - DUP /TCB MOD 0= SWAP /TCB /TCP-MAX-CONN * U< AND ;

: TCB>H1  ( tcb -- slot+1 )  TCP-TCBS @ - /TCB / 1+ ;

: TCB-HANDLE@  ( tcb -- slot+1 generation )
    DUP TCB>H1 SWAP TCB.GENERATION @ ;

: TCB-HANDLE-RESOLVE  ( slot+1 generation -- tcb | 0 )
    DUP 0= IF 2DROP 0 EXIT THEN
    OVER DUP 1 < SWAP /TCP-MAX-CONN > OR IF 2DROP 0 EXIT THEN
    SWAP 1- TCB-N SWAP
    OVER TCB.GENERATION @ OVER <> IF 2DROP 0 EXIT THEN
    DROP
    DUP TCB.STATE @ DUP TCPS-CLOSED = SWAP TCPS-RESERVED = OR IF
        DROP 0
    THEN ;

: TCB-ATTACHED-TO?  ( tcb generation owner -- flag )
    >R
    OVER TCB-MEMBER? 0= IF 2DROP R> DROP 0 EXIT THEN
    DUP 0= R@ 0= OR IF 2DROP R> DROP 0 EXIT THEN
    OVER TCB.GENERATION @ =
    OVER TCB.AUTH-STATE @ TCP-AUTH-ATTACHED = AND
    SWAP TCB.OWNER @ R> = AND ;

\ Generationless compatibility I/O is valid only while no higher-layer
\ owner has attached the TCB.  Socket and TLS paths use the exact
\ owner-qualified operations below instead of this raw authority lane.
: TCB-RAW-CALL?  ( tcb -- flag )
    DUP TCB-MEMBER? 0= IF DROP 0 EXIT THEN
    DUP TCB.OWNER @ 0=
    SWAP TCB.AUTH-STATE @ TCP-AUTH-NONE = AND ;

\ -- TCB-INIT: initialise a TCB to CLOSED --
0x7FFFFFFFFFFFFFFF CONSTANT TCB-GENERATION-LAST

: TCB-INIT  ( tcb -- )
    DUP TCB.GENERATION @
    DUP TCB-GENERATION-LAST = IF DROP -1 THEN
    OVER /TCB 0 FILL
    OVER TCB.GENERATION !
    TCPS-CLOSED SWAP TCB.STATE !  ;

: TCB-CLAIM  ( tcb -- )
    DUP TCB.GENERATION @ DUP TCB-GENERATION-LAST U< 0= IF
        DROP
        DUP /TCB 0 FILL
        -1 OVER TCB.GENERATION !
        TCPS-CLOSED SWAP TCB.STATE ! EXIT
    THEN
    1+
    OVER /TCB 0 FILL
    OVER TCB.GENERATION !
    TCPS-RESERVED SWAP TCB.STATE ! ;

\ -- TCP-INIT-ALL: zero all TCBs --
: (TCP-INIT-ALL)  ( -- )
    /TCP-MAX-CONN 0 DO I TCB-N TCB-INIT LOOP ;

\ (deferred to NET-TABLES-INIT)

\ -- TCB-USAGE: count active (non-CLOSED) TCBs --
: TCB-USAGE  ( -- used total )
    0                                  ( count )
    /TCP-MAX-CONN 0 DO
        I TCB-N TCB.STATE @ TCPS-CLOSED <> IF 1+ THEN
    LOOP
    /TCP-MAX-CONN ;                    ( used total )

\ -- TIME_WAIT reaper constants --
\ 2×MSL = 60 000 ms (RFC 793 recommends 2 min, we use 60 s)
60000 CONSTANT TCP-2MSL

\ -- TCB-REAP-TW: reclaim expired TIME_WAIT TCBs --
\   Uses RTO-TIMER field to store the MS@ uptime when the TCB entered
\   TIME_WAIT.  If (now − stamp) ≥ TCP-2MSL, reclaim.  2MSL is an
\   interval, so it is measured on uptime: setting the wall clock must
\   neither reclaim a protected four-tuple early nor pin it forever.
: TCB-REAP-TW  ( -- )
    MS@                                ( now )
    /TCP-MAX-CONN 0 DO
        I TCB-N DUP TCB.STATE @ TCPS-TIME-WAIT = IF
            DUP TCB.RTO-TIMER @        ( now tcb stamp )
            2 PICK SWAP -              ( now tcb elapsed )
            TCP-2MSL >= IF
                TCB-INIT               ( now -- reclaimed )
            ELSE
                DROP                   ( now )
            THEN
        ELSE
            DROP                       ( now )
        THEN
    LOOP
    DROP ;                             ( -- )

\ -- TCB-FLUSH-TIMEWAIT: force-reclaim all TIME_WAIT TCBs (test helper) --
: TCB-FLUSH-TIMEWAIT  ( -- )
    /TCP-MAX-CONN 0 DO
        I TCB-N DUP TCB.STATE @ TCPS-TIME-WAIT = IF
            TCB-INIT
        ELSE
            DROP
        THEN
    LOOP ;

\ -- TCB-ALLOC: find a free (CLOSED) TCB, return index or -1 --
\   On failure, runs the TIME_WAIT reaper once and retries.
: (TCB-ALLOC)  ( -- idx | -1 )
    /TCP-MAX-CONN 0 DO
        I TCB-N DUP TCB.STATE @ TCPS-CLOSED =
        OVER TCB.GENERATION @ TCB-GENERATION-LAST U< AND IF
            TCB-CLAIM I UNLOOP EXIT
        THEN
        DROP
    LOOP
    \ No free slot — reap expired TIME_WAIT and retry
    TCB-REAP-TW
    /TCP-MAX-CONN 0 DO
        I TCB-N DUP TCB.STATE @ TCPS-CLOSED =
        OVER TCB.GENERATION @ TCB-GENERATION-LAST U< AND IF
            TCB-CLAIM I UNLOOP EXIT
        THEN
        DROP
    LOOP -1 ;

: TCB-ALLOC  ( -- idx | -1 )
    NET-TX-TRY IF -1 EXIT THEN
    ['] (TCB-ALLOC) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ -- TCB-FIND: find TCB matching local-port + remote-port + remote-ip --
\   ( lport rport rip -- tcb | 0 )
VARIABLE _TCF-LP
VARIABLE _TCF-RP
VARIABLE _TCF-RIP
: TCB-FIND  ( lport rport rip -- tcb | 0 )
    _TCF-RIP !  _TCF-RP !  _TCF-LP !
    /TCP-MAX-CONN 0 DO
        I TCB-N DUP TCB.STATE @ DUP TCPS-CLOSED <>
        SWAP TCPS-RESERVED <> AND IF
            DUP TCB.LOCAL-PORT @ _TCF-LP @ = IF
            DUP TCB.REMOTE-PORT @ _TCF-RP @ = IF
            DUP TCB.REMOTE-IP 4 _TCF-RIP @ 4 COMPARE 0= IF
                UNLOOP EXIT           \ found — leave tcb on stack
            THEN THEN THEN
        THEN
        DROP
    LOOP 0 ;

: TCB-PARENT-RESOLVE  ( child -- listener | 0 )
    DUP TCB.PARENT-H1 @ SWAP TCB.PARENT-GEN @ TCB-HANDLE-RESOLVE
    DUP IF
        DUP TCB.STATE @ TCPS-LISTEN <> IF DROP 0 THEN
    THEN ;

: TCP-PASSIVE-RELEASE  ( half-open-child -- )
    DUP TCB.AUTH-STATE @ TCP-AUTH-HALF-OPEN <> IF DROP EXIT THEN
    DUP TCB-PARENT-RESOLVE ?DUP IF AQ-RELEASE THEN
    TCB-INIT ;

VARIABLE _TLR-H1
VARIABLE _TLR-GEN

: TCP-LISTENER-RECLAIM-CHILDREN  ( listener -- )
    DUP TCB-HANDLE@ _TLR-GEN ! _TLR-H1 !
    /TCP-MAX-CONN 0 DO
        I TCB-N DUP TCB.AUTH-STATE @ DUP TCP-AUTH-HALF-OPEN =
        SWAP TCP-AUTH-QUEUED = OR IF
            DUP TCB.PARENT-H1 @ _TLR-H1 @ =
            OVER TCB.PARENT-GEN @ _TLR-GEN @ = AND IF
                TCB-INIT
            ELSE
                DROP
            THEN
        ELSE
            DROP
        THEN
    LOOP
    DUP TCB.AQ-SLOTS /AQ-CAP 8 * 0 FILL
    DUP TCB.AQ-GENS /AQ-CAP 8 * 0 FILL
    0 OVER TCB.AQ-HEAD !
    0 OVER TCB.AQ-TAIL !
    0 OVER TCB.AQ-COUNT !
    0 SWAP TCB.AQ-RESERVED ! ;

-4230 CONSTANT TCP-ACCEPT-E-BUSY
-4231 CONSTANT TCP-ACCEPT-E-EMPTY
-4232 CONSTANT TCP-ACCEPT-E-STALE
-4233 CONSTANT TCP-ACCEPT-E-STATE
-4234 CONSTANT TCP-ACCEPT-E-OWNED

VARIABLE _TCPAC-LISTENER
VARIABLE _TCPAC-LISTENER-GEN
VARIABLE _TCPAC-LISTENER-OWNER
VARIABLE _TCPAC-OWNER
VARIABLE _TCPAC-H1
VARIABLE _TCPAC-GEN
VARIABLE _TCPAC-TCB
VARIABLE _TCPAT-TCB
VARIABLE _TCPAT-GEN
VARIABLE _TCPAT-OWNER

: TCB-OWNER-IN-USE?  ( owner -- flag )
    /TCP-MAX-CONN 0 DO
        I TCB-N DUP TCB.AUTH-STATE @ TCP-AUTH-ATTACHED = IF
            TCB.OWNER @ OVER = IF DROP -1 UNLOOP EXIT THEN
        ELSE
            DROP
        THEN
    LOOP
    DROP 0 ;

: _TCPAC-PARENT-MATCH?  ( -- flag )
    _TCPAC-TCB @ TCB.PARENT-H1 @ _TCPAC-LISTENER @ TCB>H1 =
    _TCPAC-TCB @ TCB.PARENT-GEN @
    _TCPAC-LISTENER-GEN @ = AND
    _TCPAC-TCB @ TCB.AUTH-STATE @ TCP-AUTH-QUEUED = AND ;

: _TCPAC-RECLAIM-POPPED  ( -- )
    TCP-AUTH-NONE _TCPAC-TCB @ TCB.AUTH-STATE !
    _TCPAC-TCB @ TCB-INIT ;

: _TCPAC-DISCARD-PEEKED  ( -- )
    \ A corrupt queue token must never authorize reclaiming a live TCB whose
    \ exact passive lineage does not name this listener.  Removing the local
    \ token releases only this listener's reservation.  An unowned queued
    \ child with no live parent is an orphan and can be reclaimed; a child
    \ naming another live listener must be preserved with that reservation.
    _TCPAC-LISTENER @ AQ-POP 2DROP
    _TCPAC-TCB @ TCB-MEMBER? IF
        _TCPAC-TCB @ TCB.AUTH-STATE @ TCP-AUTH-QUEUED =
        _TCPAC-TCB @ TCB.OWNER @ 0= AND IF
            _TCPAC-TCB @ TCB-PARENT-RESOLVE 0= IF
                _TCPAC-TCB @ TCB-INIT
            THEN
        THEN
    THEN ;

: (TCP-ACCEPT-CLAIM)  ( listener listener-gen listener-owner child-owner -- tcb child-gen ior )
    _TCPAC-OWNER ! _TCPAC-LISTENER-OWNER !
    _TCPAC-LISTENER-GEN ! _TCPAC-LISTENER !
    _TCPAC-OWNER @ 0= _TCPAC-LISTENER-OWNER @ 0= OR IF
        0 0 TCP-ACCEPT-E-OWNED EXIT
    THEN
    _TCPAC-LISTENER @ TCB-MEMBER? 0= IF
        0 0 TCP-ACCEPT-E-STALE EXIT
    THEN
    _TCPAC-LISTENER @ _TCPAC-LISTENER-GEN @
    _TCPAC-LISTENER-OWNER @ TCB-ATTACHED-TO? 0= IF
        0 0 TCP-ACCEPT-E-STALE EXIT
    THEN
    _TCPAC-LISTENER @ TCB.STATE @ TCPS-LISTEN <> IF
        0 0 TCP-ACCEPT-E-STATE EXIT
    THEN
    _TCPAC-OWNER @ TCB-OWNER-IN-USE? IF
        0 0 TCP-ACCEPT-E-OWNED EXIT
    THEN
    _TCPAC-LISTENER @ AQ-PEEK _TCPAC-GEN ! _TCPAC-H1 !
    _TCPAC-H1 @ 0= IF 0 0 TCP-ACCEPT-E-EMPTY EXIT THEN
    _TCPAC-H1 @ _TCPAC-GEN @ TCB-HANDLE-RESOLVE DUP 0= IF
        DROP _TCPAC-LISTENER @ AQ-POP 2DROP
        0 0 TCP-ACCEPT-E-STALE EXIT
    THEN
    _TCPAC-TCB !
    _TCPAC-PARENT-MATCH? 0= IF
        _TCPAC-DISCARD-PEEKED 0 0 TCP-ACCEPT-E-STALE EXIT
    THEN
    _TCPAC-TCB @ TCB.OWNER @ 0<> IF
        _TCPAC-DISCARD-PEEKED 0 0 TCP-ACCEPT-E-OWNED EXIT
    THEN
    _TCPAC-TCB @ TCB.STATE @ DUP TCPS-ESTABLISHED =
    SWAP TCPS-CLOSE-WAIT = OR 0= IF
        _TCPAC-LISTENER @ AQ-POP 2DROP
        _TCPAC-RECLAIM-POPPED
        0 0 TCP-ACCEPT-E-STATE EXIT
    THEN
    _TCPAC-LISTENER @ AQ-POP 2DROP
    _TCPAC-OWNER @ _TCPAC-TCB @ TCB.OWNER !
    TCP-AUTH-ATTACHED _TCPAC-TCB @ TCB.AUTH-STATE !
    _TCPAC-TCB @ _TCPAC-GEN @ 0 ;

: TCP-ACCEPT-CLAIM  ( listener listener-gen listener-owner child-owner -- tcb child-gen ior )
    NET-TX-TRY IF 2DROP 2DROP 0 0 TCP-ACCEPT-E-BUSY EXIT THEN
    ['] (TCP-ACCEPT-CLAIM) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

: (TCP-ATTACH)  ( tcb owner -- generation ior )
    _TCPAT-OWNER ! _TCPAT-TCB !
    _TCPAT-OWNER @ 0= IF 0 TCP-ACCEPT-E-OWNED EXIT THEN
    _TCPAT-TCB @ TCB-MEMBER? 0= IF 0 TCP-ACCEPT-E-STALE EXIT THEN
    _TCPAT-TCB @ TCB.GENERATION @ 0= IF 0 TCP-ACCEPT-E-STALE EXIT THEN
    _TCPAT-TCB @ TCB.STATE @ DUP TCPS-LISTEN =
    OVER TCPS-SYN-SENT = OR
    OVER TCPS-ESTABLISHED = OR
    SWAP TCPS-CLOSE-WAIT = OR 0= IF 0 TCP-ACCEPT-E-STATE EXIT THEN
    _TCPAT-TCB @ TCB.OWNER @ 0<>
    _TCPAT-TCB @ TCB.AUTH-STATE @ TCP-AUTH-NONE <> OR IF
        0 TCP-ACCEPT-E-OWNED EXIT
    THEN
    _TCPAT-OWNER @ TCB-OWNER-IN-USE? IF 0 TCP-ACCEPT-E-OWNED EXIT THEN
    _TCPAT-OWNER @ _TCPAT-TCB @ TCB.OWNER !
    TCP-AUTH-ATTACHED _TCPAT-TCB @ TCB.AUTH-STATE !
    _TCPAT-TCB @ TCB.GENERATION @ 0 ;

: TCP-ATTACH  ( tcb owner -- generation ior )
    NET-TX-TRY IF 2DROP 0 TCP-ACCEPT-E-BUSY EXIT THEN
    ['] (TCP-ATTACH) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

: (TCP-DETACH)  ( tcb generation owner -- ior )
    _TCPAT-OWNER ! _TCPAT-GEN ! _TCPAT-TCB !
    _TCPAT-TCB @ TCB-MEMBER? 0= IF TCP-ACCEPT-E-STALE EXIT THEN
    _TCPAT-TCB @ _TCPAT-GEN @ _TCPAT-OWNER @ TCB-ATTACHED-TO? 0= IF
        TCP-ACCEPT-E-STALE EXIT
    THEN
    0 _TCPAT-TCB @ TCB.OWNER !
    TCP-AUTH-NONE _TCPAT-TCB @ TCB.AUTH-STATE !
    0 ;

: TCP-DETACH  ( tcb generation owner -- ior )
    NET-TX-TRY IF 2DROP DROP TCP-ACCEPT-E-BUSY EXIT THEN
    ['] (TCP-DETACH) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ -- TCB-FIND-LPORT: find TCB in LISTEN state on local port --
: TCB-FIND-LPORT  ( lport -- tcb | 0 )
    /TCP-MAX-CONN 0 DO
        I TCB-N DUP TCB.STATE @ TCPS-LISTEN = IF
            DUP TCB.LOCAL-PORT @ 2 PICK = IF
                NIP UNLOOP EXIT
            THEN
        THEN
        DROP
    LOOP DROP 0 ;

\ -- TCP uint32 sequence helpers --
\   Native cells are 64-bit, so every TCP sequence result must be explicitly
\   reduced modulo 2^32.  Legitimate flights are at most one MSS and therefore
\   never approach the serial-number half-space ambiguity.
: SEQ32  ( u -- u32 )  0xFFFFFFFF AND ;
: SEQ+  ( seq delta -- seq' )  + SEQ32 ;
: SEQ-DIST  ( seq base -- u32 )  - SEQ32 ;
: SEQ<  ( a b -- flag )  - SEQ32 0x80000000 AND 0<> ;
: SEQ>=  ( a b -- flag )  SEQ< 0= ;
: SEQ>  ( a b -- flag )  SWAP SEQ< ;

: TCP-FLIGHT  ( tcb -- u )
    DUP TCB.SND-NXT @ SWAP TCB.SND-UNA @ SEQ-DIST ;

\ =====================================================================
\  TCP header build / parse
\ =====================================================================
\ TCP header (20 bytes minimum):
\   +0   src-port   2B (BE)
\   +2   dst-port   2B (BE)
\   +4   seq        4B (BE)
\   +8   ack        4B (BE)
\  +12   data-off   1B  (upper 4 bits = header length in 32-bit words)
\  +13   flags      1B  (FIN=0x01 SYN=0x02 RST=0x04 PSH=0x08 ACK=0x10)
\  +14   window     2B (BE)
\  +16   checksum   2B (BE)
\  +18   urgent     2B (BE)

\ -- TCP header field accessors --
: TCP-H.SPORT   ( hdr -- addr )          ;    \ +0
: TCP-H.DPORT   ( hdr -- addr )  2 +  ;       \ +2
: TCP-H.SEQ     ( hdr -- addr )  4 +  ;       \ +4
: TCP-H.ACK     ( hdr -- addr )  8 +  ;       \ +8
: TCP-H.DOFF    ( hdr -- addr )  12 + ;        \ +12 data offset
: TCP-H.FLAGS   ( hdr -- addr )  13 + ;        \ +13
: TCP-H.WIN     ( hdr -- addr )  14 + ;        \ +14
: TCP-H.CKSUM   ( hdr -- addr )  16 + ;        \ +16
: TCP-H.URG     ( hdr -- addr )  18 + ;        \ +18
: TCP-H.DATA    ( hdr -- addr )  /TCP-HDR + ;  \ +20 (no options)

\ -- NW32!: store 32-bit big-endian --
: NW32!  ( val addr -- )
    OVER 24 RSHIFT OVER C!  1+
    OVER 16 RSHIFT 255 AND OVER C!  1+
    OVER 8  RSHIFT 255 AND OVER C!  1+
    SWAP 255 AND SWAP C! ;

\ -- NW32@: fetch 32-bit big-endian --
: NW32@  ( addr -- val )
    DUP C@ 24 LSHIFT
    OVER 1+ C@ 16 LSHIFT +
    OVER 2 + C@ 8 LSHIFT +
    SWAP 3 + C@ + ;

\ -- TCP TX buffer --
CREATE TCP-TX-PKT  /IP-HDR /TCP-HDR + TCP-MSS + ALLOT

\ -- TCP-BUILD: build a TCP segment --
\   ( tcb flags payload paylen -- buf total-len )
\   Builds in TCP-TX-PKT (IP header filled by IP-SEND later).
VARIABLE _TB-TCB
VARIABLE _TB-SEQ
VARIABLE _TB-FLAGS
VARIABLE _TB-PLD
VARIABLE _TB-PLEN
: TCP-BUILD-AT  ( tcb seq flags payload paylen -- buf total-len )
    _TB-PLEN !  _TB-PLD !  _TB-FLAGS !  _TB-SEQ !  _TB-TCB !
    _TB-PLEN @ 0< _TB-PLEN @ TCP-MSS > OR IF 0 0 EXIT THEN
    \ Zero header area
    TCP-TX-PKT /TCP-HDR 0 FILL
    \ Source port
    _TB-TCB @ TCB.LOCAL-PORT @ TCP-TX-PKT TCP-H.SPORT NW16!
    \ Dest port
    _TB-TCB @ TCB.REMOTE-PORT @ TCP-TX-PKT TCP-H.DPORT NW16!
    \ Sequence number
    _TB-SEQ @ SEQ32 TCP-TX-PKT TCP-H.SEQ NW32!
    \ ACK number (only if ACK flag set)
    _TB-FLAGS @ TCP-ACK AND IF
        _TB-TCB @ TCB.RCV-NXT @ TCP-TX-PKT TCP-H.ACK NW32!
    THEN
    \ Data offset: 5 (20 bytes header, no options) → upper nibble
    80 TCP-TX-PKT TCP-H.DOFF C!   \ 5 << 4 = 0x50
    \ Flags
    _TB-FLAGS @ TCP-TX-PKT TCP-H.FLAGS C!
    \ Window
    _TB-TCB @ TCB.RCV-WND @ TCP-TX-PKT TCP-H.WIN NW16!
    \ Copy payload after header
    _TB-PLEN @ 0 > IF
        _TB-PLD @ TCP-TX-PKT TCP-H.DATA _TB-PLEN @ CMOVE
    THEN
    \ Checksum = 0 for now; filled by TCP-FILL-CKSUM
    0 TCP-TX-PKT TCP-H.CKSUM NW16!
    TCP-TX-PKT  /TCP-HDR _TB-PLEN @ + ;

: TCP-BUILD  ( tcb flags payload paylen -- buf total-len )
    >R >R >R
    DUP TCB.SND-NXT @
    R> R> R> TCP-BUILD-AT ;

\ -- TCP-CHECKSUM: compute TCP checksum with pseudo-header --
\   Exactly like UDP-CHECKSUM but proto=6 instead of 17.
\   ( src-ip dst-ip tcp-buf tcp-len -- cksum )
VARIABLE _TCK-SUM
: TCP-CHECKSUM  ( src-ip dst-ip tcp-buf tcp-len -- cksum )
    0 _TCK-SUM !
    >R >R                              \ R: tcp-len tcp-buf
    SWAP                               \ ( dst-ip src-ip )
    DUP NW16@ _TCK-SUM @ + _TCK-SUM !  \ src-ip[0:1]
    2 + NW16@ _TCK-SUM @ + _TCK-SUM !  \ src-ip[2:3]
    DUP NW16@ _TCK-SUM @ + _TCK-SUM !  \ dst-ip[0:1]
    2 + NW16@ _TCK-SUM @ + _TCK-SUM !  \ dst-ip[2:3]
    \ proto = 6 (TCP)
    6 _TCK-SUM @ + _TCK-SUM !
    R> R>                              \ ( tcp-buf tcp-len )
    DUP _TCK-SUM @ + _TCK-SUM !       \ add tcp-len to sum
    \ Accumulate TCP header + data (16-bit words)
    DUP 1 AND >R                       \ R: odd-flag
    2 / 0 DO
        DUP NW16@ _TCK-SUM @ + _TCK-SUM !
        2 +
    LOOP
    R> IF DUP C@ 8 LSHIFT _TCK-SUM @ + _TCK-SUM ! THEN
    DROP
    \ Fold carries
    _TCK-SUM @
    BEGIN DUP 65535 > WHILE
        DUP 65535 AND SWAP 16 RSHIFT +
    REPEAT
    65535 XOR ;

\ -- TCP-FILL-CKSUM: compute and store the TCP checksum --
\   ( src-ip dst-ip tcp-buf tcp-len -- )
VARIABLE _TFC-BUF
VARIABLE _TFC-LEN
: TCP-FILL-CKSUM  ( src-ip dst-ip buf len -- )
    _TFC-LEN !  _TFC-BUF !
    \ Zero the checksum field
    0 _TFC-BUF @ TCP-H.CKSUM NW16!
    \ Compute checksum
    _TFC-BUF @ _TFC-LEN @  TCP-CHECKSUM
    \ Per TCP spec: if checksum is 0, keep 0 (unlike UDP)
    _TFC-BUF @ TCP-H.CKSUM NW16! ;

\ -- TCP-VERIFY-CKSUM: verify TCP checksum --
\   ( src-ip dst-ip tcp-buf tcp-len -- flag )  -1 if valid, 0 if bad
: TCP-VERIFY-CKSUM  ( src-ip dst-ip buf len -- flag )
    TCP-CHECKSUM 0= IF -1 ELSE 0 THEN ;

\ -- TCP-PARSE: extract fields from a bounded TCP segment --
\   ( tcp-buf tcp-len -- sport dport seq ack flags win datalen )
VARIABLE _TP-BUF
VARIABLE _TP-LEN
VARIABLE _TP-HLEN
: TCP-PARSE  ( buf tcp-len -- sport dport seq ack flags win datalen )
    _TP-LEN !  _TP-BUF !
    _TP-LEN @ /TCP-HDR < IF 0 0 0 0 0 0 0 EXIT THEN
    _TP-BUF @ TCP-H.DOFF C@ 4 RSHIFT 4 * DUP _TP-HLEN !
    /TCP-HDR < _TP-HLEN @ _TP-LEN @ > OR IF 0 0 0 0 0 0 0 EXIT THEN
    _TP-BUF @ TCP-H.SPORT NW16@
    _TP-BUF @ TCP-H.DPORT NW16@
    _TP-BUF @ TCP-H.SEQ NW32@
    _TP-BUF @ TCP-H.ACK NW32@
    _TP-BUF @ TCP-H.FLAGS C@
    _TP-BUF @ TCP-H.WIN NW16@
    _TP-LEN @ _TP-HLEN @ - ;

\ =====================================================================
\  TCP segment send / receive
\ =====================================================================

\ -- TCP segment emission --
\   Explicit-sequence variants let retransmission serialize at SND-UNA
\   without temporarily corrupting SND-NXT.  The cached variant is a single
\   nonblocking attempt; the compatibility variant retains blocking IP-SEND
\   for control paths until their cooperative replay conversion.
VARIABLE _TSS-TCB
VARIABLE _TSS-SEQ
VARIABLE _TSS-FLAGS
VARIABLE _TSS-PAY
VARIABLE _TSS-LEN
VARIABLE _TSS-CACHED
: (TCP-SEND-SEG-AT)  ( tcb seq flags payload paylen cached? -- ior )
    _TSS-CACHED !
    _TSS-LEN !  _TSS-PAY !  _TSS-FLAGS !  _TSS-SEQ !  _TSS-TCB !
    _TSS-LEN @ 0< _TSS-LEN @ TCP-MSS > OR IF -1 EXIT THEN
    _TSS-TCB @ _TSS-SEQ @ _TSS-FLAGS @ _TSS-PAY @ _TSS-LEN @
    TCP-BUILD-AT                        \ ( buf seg-len )
    DUP 0= IF 2DROP -1 EXIT THEN
    \ Fill checksum: need MY-IP and remote-ip
    2DUP >R >R
    MY-IP _TSS-TCB @ TCB.REMOTE-IP R> R>  \ ( buf len src dst buf len )
    TCP-FILL-CKSUM                      \ ( buf len )
    \ Send via IP-SEND
    >R >R
    IP-PROTO-TCP _TSS-TCB @ TCB.REMOTE-IP R> R>  \ ( proto dst buf len )
    _TSS-CACHED @ IF IP-SEND-CACHED ELSE IP-SEND THEN ;

: TCP-SEND-SEG-AT  ( tcb seq flags payload paylen -- ior )
    NET-TX-ACQUIRE-IDLE
    4 PICK TCB-RAW-CALL? 0= IF
        2DROP 2DROP DROP NET-TX-RELEASE -1 EXIT
    THEN
    0 ['] (TCP-SEND-SEG-AT) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

: TCP-SEND-SEG-CACHED-AT  ( tcb seq flags payload paylen -- ior )
    NET-TX-ADMIT-TRY IF 2DROP 2DROP DROP -1 EXIT THEN
    4 PICK TCB-RAW-CALL? 0= IF
        2DROP 2DROP DROP NET-TX-RELEASE -1 EXIT
    THEN
    -1 ['] (TCP-SEND-SEG-AT) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

: (TCP-SEND-SEG)  ( tcb flags payload paylen -- ior )
    >R >R >R
    DUP TCB.SND-NXT @
    R> R> R> 0 (TCP-SEND-SEG-AT) ;

: (TCP-SEND-SEG-CACHED)  ( tcb flags payload paylen -- ior )
    >R >R >R
    DUP TCB.SND-NXT @
    R> R> R> -1 (TCP-SEND-SEG-AT) ;

: TCP-SEND-SEG  ( tcb flags payload paylen -- ior )
    NET-TX-ACQUIRE-IDLE
    3 PICK TCB-RAW-CALL? 0= IF
        2DROP 2DROP NET-TX-RELEASE -1 EXIT
    THEN
    ['] (TCP-SEND-SEG) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

: TCP-SEND-SEG-CACHED  ( tcb flags payload paylen -- ior )
    NET-TX-ADMIT-TRY IF 2DROP 2DROP -1 EXIT THEN
    3 PICK TCB-RAW-CALL? 0= IF
        2DROP 2DROP NET-TX-RELEASE -1 EXIT
    THEN
    ['] (TCP-SEND-SEG-CACHED) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

: (TCP-SEND-CTL)  ( tcb flags -- ior )
    0 0 (TCP-SEND-SEG) ;

: (TCP-SEND-CTL-CACHED)  ( tcb flags -- ior )
    0 0 (TCP-SEND-SEG-CACHED) ;

\ -- TCP-SEND-CTL: send a control segment (no payload) --
\   ( tcb flags -- ior )
: TCP-SEND-CTL  ( tcb flags -- ior )
    0 0 TCP-SEND-SEG ;

: TCP-SEND-CTL-CACHED  ( tcb flags -- ior )
    0 0 TCP-SEND-SEG-CACHED ;

\ -- Durable cumulative/window ACK intent --
\ Mark before attempting emission and clear only after the NIC accepts a
\ current ACK.  This makes a zero-window reopen survive NIC or ARP
\ backpressure instead of depending on a one-shot side effect of TCP-RECV.
: TCP-ACK-PENDING?  ( tcb -- flag )
    TCB.FLAGS @ TCP-F-ACK-PENDING AND 0<> ;

: TCP-MARK-ACK-PENDING  ( tcb -- )
    DUP TCB.FLAGS @ TCP-F-ACK-PENDING OR SWAP TCB.FLAGS ! ;

: TCP-CLEAR-ACK-PENDING  ( tcb -- )
    DUP TCB.FLAGS @ TCP-F-ACK-PENDING INVERT AND SWAP TCB.FLAGS ! ;

VARIABLE _TACK-TCB
: (TCP-ACK-TRY)  ( tcb -- ior )
    _TACK-TCB !
    _TACK-TCB @ TCB-MEMBER? 0= IF -1 EXIT THEN
    _TACK-TCB @ TCP-MARK-ACK-PENDING
    _TACK-TCB @ TCP-ACK (TCP-SEND-CTL-CACHED)
    DUP 0= IF
        _TACK-TCB @ TCP-CLEAR-ACK-PENDING
        _TACK-TCB @ TCB.FLAGS @ TCP-F-ARP-PENDING INVERT AND
        _TACK-TCB @ TCB.FLAGS !
    ELSE
        _TACK-TCB @ TCB.REMOTE-IP NEXT-HOP ARP-LOOKUP 0= IF
            _TACK-TCB @ TCB.FLAGS @ TCP-F-ARP-PENDING OR
            _TACK-TCB @ TCB.FLAGS !
            _TACK-TCB @ TCB.REMOTE-IP NEXT-HOP ARP-ENSURE DROP
        THEN
    THEN ;

: TCP-ACK-TRY  ( tcb -- ior )
    NET-TX-TRY IF DROP -1 EXIT THEN
    DUP TCB-RAW-CALL? 0= IF DROP NET-TX-RELEASE -1 EXIT THEN
    ['] (TCP-ACK-TRY) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ -- TCP-RETRANSMIT-DATA: replay the retained suffix at SND-UNA --
\   This is a cache-only one-shot attempt and never advances SND-NXT.
VARIABLE _TRD-TCB
: (TCP-RETRANSMIT-DATA)  ( tcb -- ior )
    DUP _TRD-TCB !
    TCB.TX-LEN @ 0> 0= IF -1 EXIT THEN
    _TRD-TCB @
    _TRD-TCB @ TCB.SND-UNA @
    TCP-ACK TCP-PSH OR
    _TRD-TCB @ TCB.TX-BUF
    _TRD-TCB @ TCB.TX-LEN @
    -1 (TCP-SEND-SEG-AT) ;

: TCP-RETRANSMIT-DATA  ( tcb -- ior )
    NET-TX-TRY IF DROP -1 EXIT THEN
    DUP TCB-RAW-CALL? 0= IF DROP NET-TX-RELEASE -1 EXIT THEN
    ['] (TCP-RETRANSMIT-DATA) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ -- TCP-SEND-RST: send a RST in response to unexpected segment --
\   ( remote-ip rport lport seq ack flags -- )
\   Builds a raw RST without a TCB.
VARIABLE _TR-RIPVAR
VARIABLE _TR-SEQ
VARIABLE _TR-ACK
VARIABLE _TR-FLAGS
CREATE _TR-PSEUDO-TCB  /TCB ALLOT
: (TCP-SEND-RST)  ( remote-ip rport lport seq ack flags -- )
    _TR-FLAGS ! _TR-ACK ! _TR-SEQ !
    _TR-PSEUDO-TCB /TCB 0 FILL
    _TR-PSEUDO-TCB TCB.LOCAL-PORT !
    _TR-PSEUDO-TCB TCB.REMOTE-PORT !
    _TR-RIPVAR !
    _TR-RIPVAR @ _TR-PSEUDO-TCB TCB.REMOTE-IP 4 CMOVE
    _TR-SEQ @ _TR-PSEUDO-TCB TCB.SND-NXT !
    _TR-ACK @ _TR-PSEUDO-TCB TCB.RCV-NXT !
    0 _TR-PSEUDO-TCB TCB.RCV-WND !
    _TR-PSEUDO-TCB _TR-FLAGS @ (TCP-SEND-CTL) DROP ;

: TCP-SEND-RST  ( remote-ip rport lport seq ack flags -- )
    NET-TX-ACQUIRE-IDLE
    ['] (TCP-SEND-RST) CATCH _NET-TX-CATCH-RETURN ;

\ =====================================================================
\  TCP RX ring buffer operations
\ =====================================================================

\ -- TCP-RX-PUSH: add data to a TCB's RX ring buffer --
\   ( tcb addr len -- actual )
\   Returns number of bytes actually pushed (may be less if ring full).
VARIABLE _TRP-TCB
VARIABLE _TRP-SRC
VARIABLE _TRP-LEN
VARIABLE _TRP-ACTUAL
: (TCP-RX-PUSH)  ( tcb addr len -- actual )
    _TRP-LEN !  _TRP-SRC !  _TRP-TCB !
    _TRP-LEN @ 0< IF 0 EXIT THEN
    \ Available space = RXBUF size - current count
    /TCP-RXBUF _TRP-TCB @ TCB.RX-COUNT @ -
    _TRP-LEN @ MIN  _TRP-ACTUAL !
    _TRP-ACTUAL @ 0= IF 0 EXIT THEN
    \ Copy byte by byte into ring (simple; could optimize later)
    _TRP-ACTUAL @ 0 DO
        _TRP-SRC @ I + C@
        _TRP-TCB @ TCB.RX-BUF
        _TRP-TCB @ TCB.RX-TAIL @ + C!
        _TRP-TCB @ TCB.RX-TAIL @  1+ /TCP-RXBUF MOD
        _TRP-TCB @ TCB.RX-TAIL !
    LOOP
    _TRP-ACTUAL @ _TRP-TCB @ TCB.RX-COUNT +!
    _TRP-ACTUAL @ ;

: TCP-RX-PUSH  ( tcb addr len -- actual )
    NET-TX-TRY IF 2DROP DROP 0 EXIT THEN
    2 PICK TCB-RAW-CALL? 0= IF 2DROP DROP NET-TX-RELEASE 0 EXIT THEN
    ['] (TCP-RX-PUSH) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ -- TCP-RX-POP: read data from a TCB's RX ring buffer --
\   ( tcb addr maxlen -- actual )
VARIABLE _TRPOP-TCB
VARIABLE _TRPOP-DST
VARIABLE _TRPOP-MAX
VARIABLE _TRPOP-ACTUAL
: (TCP-RX-POP)  ( tcb addr maxlen -- actual )
    _TRPOP-MAX !  _TRPOP-DST !  _TRPOP-TCB !
    _TRPOP-MAX @ 0< IF 0 EXIT THEN
    _TRPOP-TCB @ TCB.RX-COUNT @
    _TRPOP-MAX @ MIN  _TRPOP-ACTUAL !
    _TRPOP-ACTUAL @ 0= IF 0 EXIT THEN
    _TRPOP-ACTUAL @ 0 DO
        _TRPOP-TCB @ TCB.RX-BUF
        _TRPOP-TCB @ TCB.RX-HEAD @ + C@
        _TRPOP-DST @ I + C!
        _TRPOP-TCB @ TCB.RX-HEAD @  1+ /TCP-RXBUF MOD
        _TRPOP-TCB @ TCB.RX-HEAD !
    LOOP
    _TRPOP-ACTUAL @ NEGATE _TRPOP-TCB @ TCB.RX-COUNT +!
    \ Recalculate receive window and send window-update ACK (RFC 793)
    /TCP-RXBUF _TRPOP-TCB @ TCB.RX-COUNT @ - _TRPOP-TCB @ TCB.RCV-WND !
    \ Terminal owners may drain already-buffered bytes, but cannot emit more
    \ protocol traffic.  Every live window update is durable until accepted.
    _TRPOP-TCB @ TCB.STATE @ TCPS-FAILED <> IF
        _TRPOP-TCB @ (TCP-ACK-TRY) DROP
    THEN
    _TRPOP-ACTUAL @ ;

: TCP-RX-POP  ( tcb addr maxlen -- actual )
    NET-TX-TRY IF 2DROP DROP 0 EXIT THEN
    2 PICK TCB-RAW-CALL? 0= IF 2DROP DROP NET-TX-RELEASE 0 EXIT THEN
    ['] (TCP-RX-POP) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ =====================================================================
\  TCP state machine — input processing (RFC 793 §3.9)
\ =====================================================================

\ Helper: generate initial sequence number
: TCP-GEN-ISN  ( -- isn )  RANDOM32 ;

\ -- TCP-INPUT: process a received TCP segment --
\   Called with the IP header pointer and total IP length.
\   Demuxes to the correct TCB and drives the state machine.
\   ( ip-hdr ip-len -- )
VARIABLE _TI-HDR
VARIABLE _TI-IPLEN
VARIABLE _TI-TCPHDR
VARIABLE _TI-TCPLEN
VARIABLE _TI-TCB
VARIABLE _TI-SEQ
VARIABLE _TI-ACK
VARIABLE _TI-FLAGS
VARIABLE _TI-WIN
VARIABLE _TI-DATALEN
VARIABLE _TI-SPORT
VARIABLE _TI-DPORT
VARIABLE _TI-DATA
VARIABLE _TI-HLEN
VARIABLE _TI-RST-ACK

\ TCP never answers traffic addressed to the limited broadcast address.
\ IP admits that destination for UDP/DHCP, so reset suppression belongs at
\ this transport boundary rather than in the shared IPv4 validator.
: TCP-RESET-ELIGIBLE?  ( -- flag )
    _TI-HDR @ IP-H.DST IP-LIMITED-BCAST? 0= ;

: TCP-RESET-FOR-INPUT  ( -- )
    TCP-RESET-ELIGIBLE? 0= IF EXIT THEN
    _TI-FLAGS @ TCP-ACK AND IF
        \ ACK-bearing refusals use SEG.ACK as the sequence and do not set ACK
        \ in the response (RFC 9293 reset generation).
        _TI-HDR @ IP-H.SRC _TI-SPORT @ _TI-DPORT @
        _TI-ACK @ 0 TCP-RST (TCP-SEND-RST)
    ELSE
        \ Otherwise acknowledge the complete segment sequence space,
        \ including payload and the control bytes consumed by SYN and FIN.
        _TI-SEQ @ _TI-DATALEN @ SEQ+
        _TI-FLAGS @ TCP-SYN AND IF 1 SEQ+ THEN
        _TI-FLAGS @ TCP-FIN AND IF 1 SEQ+ THEN
        _TI-RST-ACK !
        _TI-HDR @ IP-H.SRC _TI-SPORT @ _TI-DPORT @
        0 _TI-RST-ACK @ TCP-RST TCP-ACK OR (TCP-SEND-RST)
    THEN ;

\ -- Strict cumulative ACK processing for the retained-segment profile --
VARIABLE _TAT-TCB
VARIABLE _TAT-DELTA
VARIABLE _TAT-OLD-LEN
VARIABLE _TAT-ACKED
VARIABLE _TAT-NEW-LEN
: TCP-TX-TRIM  ( tcb delta -- acknowledged-data )
    _TAT-DELTA !  _TAT-TCB !
    _TAT-TCB @ TCB.TX-LEN @ _TAT-OLD-LEN !
    _TAT-DELTA @ _TAT-OLD-LEN @ MIN _TAT-ACKED !
    _TAT-OLD-LEN @ _TAT-ACKED @ - _TAT-NEW-LEN !
    _TAT-NEW-LEN @ 0> IF
        _TAT-TCB @ TCB.TX-BUF _TAT-ACKED @ +
        _TAT-TCB @ TCB.TX-BUF
        _TAT-NEW-LEN @ CMOVE
    THEN
    \ Erase the vacated tail so a complete ACK cannot leave replayable data.
    _TAT-TCB @ TCB.TX-BUF _TAT-NEW-LEN @ +
    _TAT-ACKED @ 0 FILL
    _TAT-NEW-LEN @ _TAT-TCB @ TCB.TX-LEN !
    _TAT-ACKED @ ;

VARIABLE _TCWA-TCB
VARIABLE _TCWA-BYTES
: TCP-CWND-ACK  ( tcb acknowledged-data -- )
    _TCWA-BYTES !  _TCWA-TCB !
    _TCWA-BYTES @ 0> 0= IF EXIT THEN
    _TCWA-TCB @ TCB.CWND @ DUP 0= IF
        DROP TCP-MSS _TCWA-TCB @ TCB.CWND ! EXIT
    THEN
    _TCWA-TCB @ TCB.SSTHRESH @ < IF
        _TCWA-BYTES @ _TCWA-TCB @ TCB.CWND +!
    ELSE
        TCP-MSS _TCWA-BYTES @ * _TCWA-TCB @ TCB.CWND @ /
        1 MAX _TCWA-TCB @ TCB.CWND +!
    THEN ;

VARIABLE _TAP-TCB
VARIABLE _TAP-DELTA
VARIABLE _TAP-FLIGHT
VARIABLE _TAP-ACKED
: TCP-ACK-ADVANCE  ( tcb delta -- )
    _TAP-DELTA !  _TAP-TCB !
    _TAP-TCB @ _TAP-DELTA @ TCP-TX-TRIM _TAP-ACKED !
    _TI-ACK @ SEQ32 _TAP-TCB @ TCB.SND-UNA !
    _TI-WIN @ _TAP-TCB @ TCB.SND-WND !
    0 _TAP-TCB @ TCB.RETRIES !
    0 _TAP-TCB @ TCB.DUP-ACKS !
    TCP-RTO-INITIAL _TAP-TCB @ TCB.RTO-VALUE !
    _TAP-TCB @ TCB.TX-LEN @ 0> IF
        MS@ _TAP-TCB @ TCB.RTO-TIMER !
    ELSE
        0 _TAP-TCB @ TCB.RTO-TIMER !
        _TAP-TCB @ TCB.FLAGS @ TCP-F-ARP-PENDING INVERT AND
        _TAP-TCB @ TCB.FLAGS !
    THEN
    _TAP-TCB @ _TAP-ACKED @ TCP-CWND-ACK ;

: TCP-DUP-ACK?  ( tcb -- flag )
    DUP TCB.TX-LEN @ 0> 0= IF DROP 0 EXIT THEN
    DUP TCB.SND-WND @ _TI-WIN @ <> IF DROP 0 EXIT THEN
    DROP
    _TI-DATALEN @ 0=
    _TI-FLAGS @ TCP-ACK = AND ;

VARIABLE _TDA-TCB
: TCP-DUP-ACK  ( tcb -- )
    DUP _TDA-TCB !
    1 SWAP TCB.DUP-ACKS +!
    _TDA-TCB @ TCB.DUP-ACKS @ 3 = IF
        _TDA-TCB @ TCB.CWND @ 2 / TCP-MSS MAX
        DUP _TDA-TCB @ TCB.SSTHRESH !
        _TDA-TCB @ TCB.CWND !
        \ A cache miss is backpressure, not a retransmission.  Leave the
        \ original timer running so cooperative maintenance can resolve it.
        _TDA-TCB @ (TCP-RETRANSMIT-DATA) 0= IF
            MS@ _TDA-TCB @ TCB.RTO-TIMER !
            _TDA-TCB @ TCP-CLEAR-ACK-PENDING
            _TDA-TCB @ TCB.FLAGS @ TCP-F-ARP-PENDING INVERT AND
            _TDA-TCB @ TCB.FLAGS !
        ELSE
            _TDA-TCB @ TCB.REMOTE-IP NEXT-HOP ARP-LOOKUP 0= IF
                _TDA-TCB @ TCB.FLAGS @ TCP-F-ARP-PENDING OR
                _TDA-TCB @ TCB.FLAGS !
                _TDA-TCB @ TCB.REMOTE-IP NEXT-HOP ARP-ENSURE DROP
            THEN
        THEN
    THEN ;

\ Terminal peer events must remain owner-visible just like retry exhaustion;
\ immediate TCB-INIT would let the allocator attach a different connection to
\ a still-authenticated TLS context's raw pointer.  FAILURE carries the exact
\ terminal reason while RETRIES remains an honest wire-retransmission count.
: TCP-UNOWNED-TEARDOWN?  ( tcb -- flag )
    DUP TCB.OWNER @ 0=
    OVER TCB.AUTH-STATE @ TCP-AUTH-NONE = AND
    OVER TCB.STATE @ DUP TCPS-SYN-SENT =
    OVER TCPS-FIN-WAIT-1 = OR
    OVER TCPS-FIN-WAIT-2 = OR
    OVER TCPS-CLOSING = OR
    OVER TCPS-LAST-ACK = OR
    SWAP TCPS-TIME-WAIT = OR AND
    SWAP DROP ;

: TCP-FAIL  ( tcb reason -- )
    OVER TCB.AUTH-STATE @ TCP-AUTH-HALF-OPEN = IF
        DROP TCP-PASSIVE-RELEASE EXIT
    THEN
    OVER TCP-UNOWNED-TEARDOWN? IF DROP TCB-INIT EXIT THEN
    OVER TCB.TX-BUF TCP-MSS 0 FILL
    0 2 PICK TCB.TX-LEN !
    0 2 PICK TCB.RTO-TIMER !
    0 2 PICK TCB.DUP-ACKS !
    0 2 PICK TCB.FLAGS !
    OVER TCB.FAILURE !
    TCPS-FAILED SWAP TCB.STATE ! ;

VARIABLE _TAPROC-TCB
: TCP-ACK-PROCESS  ( tcb -- advanced? )
    DUP _TAPROC-TCB !
    _TI-ACK @ OVER TCB.SND-UNA @ SEQ-DIST _TAP-DELTA !
    TCP-FLIGHT _TAP-FLIGHT !
    _TAP-DELTA @ 0= IF
        _TI-WIN @ _TAPROC-TCB @ TCB.SND-WND @ <> IF
            _TI-WIN @ _TAPROC-TCB @ TCB.SND-WND !
            0 _TAPROC-TCB @ TCB.DUP-ACKS !
        ELSE
            _TAPROC-TCB @ TCP-DUP-ACK? IF
                _TAPROC-TCB @ TCP-DUP-ACK
            THEN
        THEN
        0 EXIT
    THEN
    _TAP-FLIGHT @ 0= _TAP-DELTA @ _TAP-FLIGHT @ > OR IF 0 EXIT THEN
    _TAPROC-TCB @ _TAP-DELTA @ TCP-ACK-ADVANCE
    -1 ;

\ -- TCP-INPUT-LISTEN: handle SYN on a listening TCB --
\   Allocates a FRESH TCB for the new connection.  The listener
\   stays in LISTEN state so no SYNs are lost between accept calls.
\   ( listener-tcb -- )
: TCP-INPUT-LISTEN  ( tcb -- )
    \ LISTEN ignores resets, but every ACK is unacceptable and receives the
    \ same bare reset as an unmatched four-tuple.  This check precedes the
    \ bounded bare-SYN profile so an ACK is never silently discarded.
    _TI-FLAGS @ TCP-RST AND IF DROP EXIT THEN
    _TI-FLAGS @ TCP-ACK AND IF TCP-RESET-FOR-INPUT DROP EXIT THEN
    \ This bounded passive profile admits only an initial bare SYN with no
    \ payload.  Ambiguous control combinations never allocate a child.
    _TI-FLAGS @ TCP-SYN <>
    _TI-DATALEN @ 0<> OR IF DROP EXIT THEN
    \ Reserve backlog across both half-open and completed children.
    DUP AQ-RESERVE 0= IF DROP EXIT THEN
    \ Allocate a fresh TCB for this connection
    TCB-ALLOC DUP -1 = IF
        DROP DUP AQ-RELEASE DROP EXIT
    THEN
    TCB-N >R                               ( listener  R: new-tcb )
    \ Copy listener's local port to new TCB
    DUP TCB.LOCAL-PORT @ R@ TCB.LOCAL-PORT !
    DUP TCB>H1 R@ TCB.PARENT-H1 !
    DUP TCB.GENERATION @ R@ TCB.PARENT-GEN !
    DROP                                   ( R: new-tcb )
    TCP-AUTH-HALF-OPEN R@ TCB.AUTH-STATE !
    \ Set up connection state in the new TCB
    _TI-HDR @ IP-H.SRC R@ TCB.REMOTE-IP 4 CMOVE
    _TI-SPORT @ R@ TCB.REMOTE-PORT !
    _TI-SEQ @ 1 SEQ+ R@ TCB.RCV-NXT !      \ SYN consumes 1 seq
    _TI-SEQ @ R@ TCB.IRS !
    TCP-GEN-ISN DUP R@ TCB.ISS !
    DUP R@ TCB.SND-NXT !
    R@ TCB.SND-UNA !
    _TI-WIN @ R@ TCB.SND-WND !
    /TCP-RXBUF R@ TCB.RCV-WND !
    TCP-MSS R@ TCB.CWND !
    65535 R@ TCB.SSTHRESH !
    TCP-RTO-INITIAL R@ TCB.RTO-VALUE !
    \ Send SYN+ACK
    R@ TCP-SYN TCP-ACK OR 0 0 (TCP-SEND-SEG) IF
        R> TCP-PASSIVE-RELEASE EXIT
    THEN
    TCPS-SYN-RCVD R@ TCB.STATE !
    \ SYN consumes 1 seq number — advance SND-NXT past it
    R@ TCB.ISS @ 1 SEQ+ R@ TCB.SND-NXT !
    0 R@ TCB.RETRIES !
    TCP-RTO-INITIAL R@ TCB.RTO-VALUE !
    MS@ R> TCB.RTO-TIMER ! ;

\ A local ARP/NIC admission stall belongs to one control lifecycle.  Clear it
\ when that lifecycle completes or before a newly admitted control segment
\ starts another one, so an old SYN/SYN+ACK stall cannot age a later FIN.
: TCP-CONTROL-STALL-CLEAR  ( tcb -- )
    0 OVER TCB.CONTROL-STALL !
    DUP TCB.FLAGS @
    TCP-F-CONTROL-STALLED TCP-F-ARP-PENDING OR INVERT AND
    SWAP TCB.FLAGS ! ;

\ -- TCP-INPUT-SYN-SENT: handle segment in SYN-SENT state --
\   Expecting SYN+ACK from peer (active open).
: TCP-INPUT-SYN-SENT  ( tcb -- )
    >R
    \ A reset is authoritative only when it acknowledges this exact SYN.
    _TI-FLAGS @ TCP-RST AND IF
        _TI-FLAGS @ TCP-ACK AND
        _TI-ACK @ R@ TCB.ISS @ 1 SEQ+ = AND IF
            R> TCP-FAIL-PEER-RESET TCP-FAIL
        ELSE
            R> DROP
        THEN
        EXIT
    THEN
    \ This profile does not implement simultaneous open.  Admit only a bare
    \ SYN+ACK whose acknowledgment covers this exact active-open SYN.
    _TI-FLAGS @ TCP-SYN TCP-ACK OR <>
    _TI-DATALEN @ 0<> OR
    _TI-ACK @ R@ TCB.ISS @ 1 SEQ+ <> OR IF R> DROP EXIT THEN
    \ Accept connection
    _TI-SEQ @ R@ TCB.IRS !
    _TI-SEQ @ 1 SEQ+ R@ TCB.RCV-NXT !
    _TI-ACK @ R@ TCB.SND-UNA !
    _TI-WIN @ R@ TCB.SND-WND !
    \ Advance SND-NXT past our SYN
    R@ TCB.ISS @ 1 SEQ+ R@ TCB.SND-NXT !
    0 R@ TCB.RETRIES !
    0 R@ TCB.RTO-TIMER !
    TCP-RTO-INITIAL R@ TCB.RTO-VALUE !
    R@ TCP-CONTROL-STALL-CLEAR
    TCPS-ESTABLISHED R@ TCB.STATE !
    \ The final ACK is durable across NIC and neighbor backpressure.
    R> (TCP-ACK-TRY) DROP ;

\ -- TCP-INPUT-ESTABLISHED-ETC: common handler for states 4-10 --
\   Handles data delivery, ACK processing, FIN processing.
: TCP-INPUT-ESTABLISHED-ETC  ( tcb -- )
    >R
    \ --- Check RST ---
    _TI-FLAGS @ TCP-RST AND IF
        \ TIME_WAIT protects the retired four-tuple; an in-window reset does
        \ not shorten that quarantine.
        R@ TCB.STATE @ TCPS-TIME-WAIT = IF R> DROP EXIT THEN
        \ A matching tuple alone is not enough to authorize teardown.
        _TI-SEQ @ R@ TCB.RCV-NXT @ <> IF R> DROP EXIT THEN
        R> TCP-FAIL-PEER-RESET TCP-FAIL EXIT
    THEN
    \ --- Check SYN ---
    \ A four-tuple alone does not authorize teardown.  Ignore an unacceptable
    \ sequence; challenge an in-window unexpected SYN with a durable ACK.
    _TI-FLAGS @ TCP-SYN AND IF
        \ A lost final ACK makes the peer replay its exact SYN+ACK.  Re-ACK it
        \ without treating it as a fresh SYN or disturbing established state.
        R@ TCB.STATE @ TCPS-ESTABLISHED =
        _TI-FLAGS @ TCP-SYN TCP-ACK OR = AND
        _TI-DATALEN @ 0= AND
        _TI-SEQ @ R@ TCB.IRS @ = AND
        _TI-ACK @ R@ TCB.ISS @ 1 SEQ+ = AND IF
            R@ (TCP-ACK-TRY) DROP R> DROP EXIT
        THEN
        _TI-SEQ @ R@ TCB.RCV-NXT @ = IF R@ (TCP-ACK-TRY) DROP THEN
        R> DROP EXIT
    THEN
    \ --- Process ACK ---
    _TI-FLAGS @ TCP-ACK AND
    _TI-SEQ @ R@ TCB.RCV-NXT @ = AND IF
        R@ TCP-ACK-PROCESS DROP
        R@ TCB.STATE @ TCPS-SYN-RCVD =
        R@ TCB.SND-NXT @ R@ TCB.SND-UNA @ = AND IF
            \ Publish only through the exact listener incarnation that
            \ reserved this child.  Failure reclaims the reservation and TCB.
            R@ TCP-CONTROL-STALL-CLEAR
            TCPS-ESTABLISHED R@ TCB.STATE !
            R@ TCB-PARENT-RESOLVE DUP IF
                R@ SWAP AQ-PUSH 0= IF
                    R@ TCP-PASSIVE-RELEASE
                    R> DROP EXIT
                THEN
            ELSE
                DROP R@ TCP-PASSIVE-RELEASE
                R> DROP EXIT
            THEN
        THEN
        \ Handle FIN-WAIT-1 → FIN-WAIT-2 if all data ACKed
        R@ TCB.STATE @ TCPS-FIN-WAIT-1 = IF
            R@ TCB.SND-NXT @ R@ TCB.SND-UNA @ = IF
                R@ TCP-CONTROL-STALL-CLEAR
                TCPS-FIN-WAIT-2 R@ TCB.STATE !
                MS@ R@ TCB.RTO-TIMER !
            THEN
        THEN
        \ Handle CLOSING → TIME-WAIT (stamp entry time for reaper)
        R@ TCB.STATE @ TCPS-CLOSING =
        R@ TCB.SND-NXT @ R@ TCB.SND-UNA @ = AND IF
            R@ TCP-CONTROL-STALL-CLEAR
            TCPS-TIME-WAIT R@ TCB.STATE !
            MS@ R@ TCB.RTO-TIMER !
        THEN
        \ Handle LAST-ACK → CLOSED
        R@ TCB.STATE @ TCPS-LAST-ACK = IF
            \ Only the ACK covering our FIN completes LAST-ACK.  A duplicate
            \ or old ACK must retain the TCB and its retransmission state.
            R@ TCB.SND-NXT @ R@ TCB.SND-UNA @ = IF
                R@ TCB-INIT
                R> DROP EXIT
            THEN
        THEN
    THEN
    \ --- Process data (ESTABLISHED, FIN-WAIT-1, FIN-WAIT-2) ---
    _TI-DATALEN @ 0 > IF
        R@ TCB.STATE @ TCPS-ESTABLISHED =
        R@ TCB.STATE @ TCPS-FIN-WAIT-1 = OR
        R@ TCB.STATE @ TCPS-FIN-WAIT-2 = OR IF
            \ Check sequence number matches expected
            _TI-SEQ @ R@ TCB.RCV-NXT @ = IF
                \ Push data into RX ring
                R@ _TI-DATA @ _TI-DATALEN @ (TCP-RX-PUSH)
                R@ TCB.RCV-NXT @ SWAP SEQ+ R@ TCB.RCV-NXT !
                \ Update receive window
                /TCP-RXBUF R@ TCB.RX-COUNT @ - R@ TCB.RCV-WND !
                \ Send or durably queue the cumulative ACK.
                R@ (TCP-ACK-TRY) DROP
            ELSE
                \ Out-of-order: send or durably queue a duplicate ACK.
                R@ (TCP-ACK-TRY) DROP
            THEN
        THEN
    THEN
    \ --- Process FIN ---
    _TI-FLAGS @ TCP-FIN AND IF
        _TI-SEQ @ _TI-DATALEN @ SEQ+ R@ TCB.RCV-NXT @ = IF
            \ Consume a new FIN only in states whose receive side is open.
            \ Other states challenge it with the current cumulative ACK.
            R@ TCB.STATE @ DUP TCPS-ESTABLISHED =
            OVER TCPS-FIN-WAIT-1 = OR
            SWAP TCPS-FIN-WAIT-2 = OR IF
                R@ TCB.RCV-NXT @ 1 SEQ+ R@ TCB.RCV-NXT !
                R@ TCB.STATE @
                CASE
                    TCPS-ESTABLISHED OF
                        TCPS-CLOSE-WAIT R@ TCB.STATE !
                        R@ (TCP-ACK-TRY) DROP
                    ENDOF
                    TCPS-FIN-WAIT-1 OF
                        TCPS-CLOSING R@ TCB.STATE !
                        R@ (TCP-ACK-TRY) DROP
                    ENDOF
                    TCPS-FIN-WAIT-2 OF
                        TCPS-TIME-WAIT R@ TCB.STATE !
                        MS@ R@ TCB.RTO-TIMER !
                        R@ (TCP-ACK-TRY) DROP
                    ENDOF
                ENDCASE
            ELSE
                R@ (TCP-ACK-TRY) DROP
            THEN
        ELSE
            \ Re-ACK an already consumed FIN.  TIME_WAIT also restarts 2MSL
            \ so a lost final ACK cannot let an old incarnation reappear.
            _TI-SEQ @ _TI-DATALEN @ SEQ+ 1 SEQ+
            R@ TCB.RCV-NXT @ = IF
                R@ TCB.STATE @ TCPS-TIME-WAIT = IF
                    MS@ R@ TCB.RTO-TIMER !
                THEN
                R@ (TCP-ACK-TRY) DROP
            THEN
        THEN
    THEN
    R> DROP ;

\ -- TCP-INPUT: process a received TCP segment --
\   Called with the IP header pointer and total IP length.
\   Demuxes to the correct TCB and drives the state machine.
\   ( ip-hdr ip-len -- )
: TCP-INPUT  ( ip-hdr ip-len -- )
    _TI-IPLEN !  _TI-HDR !
    \ The IP layer admits only a fixed 20-byte header, but TCP still has a
    \ variable header.  Prove every TCP field and option byte lies inside the
    \ admitted IP total length before checksum or state-machine access.
    _TI-HDR @ IP-H.PROTO C@ IP-PROTO-TCP <> IF EXIT THEN
    _TI-IPLEN @ _TI-HDR @ IP-H.TLEN NW16@ <> IF EXIT THEN
    _TI-IPLEN @ /IP-HDR - DUP _TI-TCPLEN !
    /TCP-HDR < IF EXIT THEN
    \ Extract TCP header from IP payload
    _TI-HDR @ IP-H.DATA _TI-TCPHDR !
    _TI-TCPHDR @ TCP-H.DOFF C@ 4 RSHIFT 4 * DUP _TI-HLEN !
    /TCP-HDR < IF EXIT THEN
    _TI-HLEN @ _TI-TCPLEN @ > IF EXIT THEN
    \ Verify TCP checksum
    _TI-HDR @ IP-H.SRC
    _TI-HDR @ IP-H.DST
    _TI-TCPHDR @ _TI-TCPLEN @
    TCP-VERIFY-CKSUM 0= IF EXIT THEN
    \ Extract header fields
    _TI-TCPHDR @ TCP-H.SPORT NW16@  _TI-SPORT !
    _TI-TCPHDR @ TCP-H.DPORT NW16@  _TI-DPORT !
    _TI-TCPHDR @ TCP-H.SEQ NW32@    _TI-SEQ !
    _TI-TCPHDR @ TCP-H.ACK NW32@    _TI-ACK !
    _TI-TCPHDR @ TCP-H.FLAGS C@     _TI-FLAGS !
    _TI-TCPHDR @ TCP-H.WIN NW16@    _TI-WIN !
    \ Data starts after the already-bounded variable TCP header.
    _TI-TCPHDR @ _TI-HLEN @ + _TI-DATA !
    \ Data length = TCP segment length - TCP header length
    _TI-TCPLEN @ _TI-HLEN @ - _TI-DATALEN !
    \ Look up TCB: try exact match first, then LISTEN match
    _TI-DPORT @ _TI-SPORT @ _TI-HDR @ IP-H.SRC TCB-FIND
    DUP 0= IF
        DROP _TI-DPORT @ TCB-FIND-LPORT
    THEN
    DUP 0= IF
        \ No matching TCB — send RST (unless incoming is RST)
        _TI-FLAGS @ TCP-RST AND 0= IF
            TCP-RESET-FOR-INPUT
        THEN
        DROP EXIT
    THEN
    _TI-TCB !
    \ Dispatch on TCB state
    _TI-TCB @ TCB.STATE @
    CASE
        TCPS-LISTEN   OF  _TI-TCB @ TCP-INPUT-LISTEN   ENDOF
        TCPS-SYN-SENT OF  _TI-TCB @ TCP-INPUT-SYN-SENT ENDOF
        \ Delivery failure is owner-observable terminal state.  A late RST,
        \ SYN, or ACK cannot recycle or rewrite the TCB before that owner has
        \ reported the failure and explicitly closed or aborted it.
        TCPS-FAILED   OF                                  ENDOF
        \ All other states use a common handler
        _TI-TCB @ TCP-INPUT-ESTABLISHED-ETC
    ENDCASE ;

\ =====================================================================
\  TCP user API — connect, listen, send, recv, close
\ =====================================================================

\ -- TCP-CONNECT: active open (client) --
\   ( remote-ip remote-port local-port -- tcb | 0 )
VARIABLE _TC-RIP
VARIABLE _TC-RPORT
VARIABLE _TC-LPORT

49152 CONSTANT TCP-EPHEMERAL-FIRST
65535 CONSTANT TCP-EPHEMERAL-LAST
VARIABLE TCP-EPHEMERAL-NEXT
TCP-EPHEMERAL-FIRST TCP-EPHEMERAL-NEXT !
VARIABLE _TEP-RIP
VARIABLE _TEP-RPORT

: TCP-EPHEMERAL-PORT  ( rip rport -- lport | 0 )
    _TEP-RPORT ! _TEP-RIP !
    TCP-EPHEMERAL-LAST TCP-EPHEMERAL-FIRST - 1+ 0 DO
        TCP-EPHEMERAL-NEXT @ DUP
        DUP TCP-EPHEMERAL-LAST = IF
            DROP TCP-EPHEMERAL-FIRST
        ELSE
            1+
        THEN
        TCP-EPHEMERAL-NEXT !
        DUP TCB-FIND-LPORT 0= IF
            DUP _TEP-RPORT @ _TEP-RIP @ TCB-FIND 0= IF UNLOOP EXIT THEN
        THEN
        DROP
    LOOP
    0 ;

: (TCP-CONNECT)  ( rip rport lport -- tcb | 0 )
    _TC-LPORT !  _TC-RPORT !  _TC-RIP !
    _TC-LPORT @ 0= IF
        _TC-RIP @ _TC-RPORT @ TCP-EPHEMERAL-PORT DUP 0= IF EXIT THEN
        _TC-LPORT !
    THEN
    \ Without SO_REUSE semantics, an active open cannot borrow a listener's
    \ local port even though exact-tuple demultiplexing would find it first.
    _TC-LPORT @ TCB-FIND-LPORT IF 0 EXIT THEN
    _TC-LPORT @ _TC-RPORT @ _TC-RIP @ TCB-FIND IF 0 EXIT THEN
    (TCB-ALLOC) DUP -1 = IF DROP 0 EXIT THEN
    TCB-N >R
    _TC-LPORT @ R@ TCB.LOCAL-PORT !
    _TC-RPORT @ R@ TCB.REMOTE-PORT !
    _TC-RIP @ R@ TCB.REMOTE-IP 4 CMOVE
    TCP-GEN-ISN DUP R@ TCB.ISS !
    DUP R@ TCB.SND-NXT !
    R@ TCB.SND-UNA !
    /TCP-RXBUF R@ TCB.RCV-WND !
    TCP-MSS R@ TCB.CWND !
    65535 R@ TCB.SSTHRESH !
    TCP-RTO-INITIAL R@ TCB.RTO-VALUE !
    TCPS-SYN-SENT R@ TCB.STATE !
    \ Send SYN
    R@ TCP-SYN 0 0 (TCP-SEND-SEG) IF
        R> TCB-INIT 0 EXIT
    THEN
    0 R@ TCB.RETRIES !
    TCP-RTO-INITIAL R@ TCB.RTO-VALUE !
    MS@ R@ TCB.RTO-TIMER !
    R@ TCB.ISS @ 1 SEQ+ R@ TCB.SND-NXT !
    R> ;

: TCP-CONNECT  ( rip rport lport -- tcb | 0 )
    NET-TX-TRY IF 2DROP DROP 0 EXIT THEN
    ['] (TCP-CONNECT) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

VARIABLE _TCOA-RIP
VARIABLE _TCOA-RPORT
VARIABLE _TCOA-LPORT
VARIABLE _TCOA-OWNER
VARIABLE _TCOA-TCB

: (TCP-CONNECT-ATTACH)  ( rip rport lport owner -- tcb generation ior )
    _TCOA-OWNER ! _TCOA-LPORT ! _TCOA-RPORT ! _TCOA-RIP !
    _TCOA-OWNER @ 0= IF 0 0 TCP-ACCEPT-E-OWNED EXIT THEN
    _TCOA-OWNER @ TCB-OWNER-IN-USE? IF 0 0 TCP-ACCEPT-E-OWNED EXIT THEN
    _TCOA-RIP @ _TCOA-RPORT @ _TCOA-LPORT @ (TCP-CONNECT)
    DUP 0= IF DROP 0 0 TCP-ACCEPT-E-STATE EXIT THEN
    DUP _TCOA-TCB ! _TCOA-OWNER @ (TCP-ATTACH)
    DUP IF
        DROP DROP _TCOA-TCB @ TCB-INIT
        0 0 TCP-ACCEPT-E-OWNED EXIT
    THEN
    DROP _TCOA-TCB @ SWAP 0 ;

: TCP-CONNECT-ATTACH  ( rip rport lport owner -- tcb generation ior )
    NET-TX-TRY IF 2DROP 2DROP 0 0 TCP-ACCEPT-E-BUSY EXIT THEN
    ['] (TCP-CONNECT-ATTACH) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ -- TCP-LISTEN: passive open (server) --
\   ( local-port -- tcb | 0 )
\   Initialises the accept queue (head=0, tail=0, count=0) so
\   completed connections can be enqueued by TCP-INPUT-ESTABLISHED-ETC.
: (TCP-LISTEN)  ( lport -- tcb | 0 )
    DUP TCB-FIND-LPORT 0<> IF DROP 0 EXIT THEN
    (TCB-ALLOC) DUP -1 = IF DROP 0 EXIT THEN
    TCB-N >R
    R@ TCB.LOCAL-PORT !
    /TCP-RXBUF R@ TCB.RCV-WND !
    TCP-MSS R@ TCB.CWND !
    65535 R@ TCB.SSTHRESH !
    TCPS-LISTEN R@ TCB.STATE !
    R> ;

: TCP-LISTEN  ( lport -- tcb | 0 )
    NET-TX-TRY IF DROP 0 EXIT THEN
    ['] (TCP-LISTEN) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ -- TCP-SEND: queue data for transmission --
\   ( tcb addr len -- actual )
\   Copies data into the TCB's TX-BUF and sends a segment.
\   Returns number of bytes actually accepted (up to 1 MSS).
VARIABLE _TSND-TCB
VARIABLE _TSND-SRC
VARIABLE _TSND-LEN
VARIABLE _TSND-CAP

: TCP-NEIGHBOR-READY?  ( tcb -- flag )
    DUP TCB.REMOTE-IP NEXT-HOP
    DUP ARP-LOOKUP 0<> IF 2DROP -1 EXIT THEN
    DUP ARP-ENSURE DROP
    DROP
    DROP 0 ;

: TCP-EMIT-READY?  ( -- flag )  NET-STATUS 1 AND 0= ;

: TCP-SEND-CAPACITY  ( tcb -- u )
    DUP TCB.STATE @ DUP TCPS-ESTABLISHED =
    SWAP TCPS-CLOSE-WAIT = OR 0= IF DROP 0 EXIT THEN
    DUP TCB.TX-LEN @ 0<> IF DROP 0 EXIT THEN
    DUP TCP-FLIGHT 0<> IF DROP 0 EXIT THEN
    DUP TCB.SND-WND @
    SWAP TCB.CWND @ MIN
    TCP-MSS MIN
    0 MAX ;

: (TCP-SEND-READY?)  ( tcb -- flag )
    DUP TCP-SEND-CAPACITY 0= IF DROP 0 EXIT THEN
    TCP-NEIGHBOR-READY? 0= IF 0 EXIT THEN
    TCP-EMIT-READY? ;

: TCP-SEND-READY?  ( tcb -- flag )
    NET-TX-TRY IF DROP 0 EXIT THEN
    DUP TCB-RAW-CALL? 0= IF DROP NET-TX-RELEASE 0 EXIT THEN
    ['] (TCP-SEND-READY?) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ TCP-SEND-ACCEPT performs the single emission-and-commit operation after its
\ caller has made an admission decision.  It either commits all LEN bytes or
\ leaves every sequence/replay field unchanged; it can never accept a prefix.
: (TCP-SEND-ACCEPT)  ( tcb addr len -- actual )
    _TSND-LEN !  _TSND-SRC !  _TSND-TCB !
    \ The data path is cache-only.  Cache miss or local emission failure
    \ accepts no bytes and leaves retransmit/sequence state unchanged.
    _TSND-TCB @ TCP-ACK TCP-PSH OR
    _TSND-SRC @ _TSND-LEN @ (TCP-SEND-SEG-CACHED) IF 0 EXIT THEN
    \ Retain only successfully emitted data for retransmission.
    TCP-TX-PKT TCP-H.DATA _TSND-TCB @ TCB.TX-BUF _TSND-LEN @ CMOVE
    _TSND-LEN @ _TSND-TCB @ TCB.TX-LEN !
    _TSND-TCB @ TCB.SND-NXT @ _TSND-LEN @ SEQ+
    _TSND-TCB @ TCB.SND-NXT !
    0 _TSND-TCB @ TCB.RETRIES !
    0 _TSND-TCB @ TCB.DUP-ACKS !
    0 _TSND-TCB @ TCB.FAILURE !
    _TSND-TCB @ TCB.FLAGS @
    TCP-F-ACK-PENDING TCP-F-ARP-PENDING OR INVERT AND
    _TSND-TCB @ TCB.FLAGS !
    TCP-RTO-INITIAL _TSND-TCB @ TCB.RTO-VALUE !
    MS@ _TSND-TCB @ TCB.RTO-TIMER !
    _TSND-LEN @ ;

: TCP-SEND-ACCEPT  ( tcb addr len -- actual )
    NET-TX-TRY IF 2DROP DROP 0 EXIT THEN
    2 PICK TCB-RAW-CALL? 0= IF 2DROP DROP NET-TX-RELEASE 0 EXIT THEN
    ['] (TCP-SEND-ACCEPT) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

: (TCP-SEND)  ( tcb addr len -- actual )
    _TSND-LEN !  _TSND-SRC !  _TSND-TCB !
    _TSND-LEN @ 0> 0= IF 0 EXIT THEN
    _TSND-TCB @ (TCP-SEND-READY?) 0= IF 0 EXIT THEN
    _TSND-TCB @ TCP-SEND-CAPACITY _TSND-CAP !
    _TSND-LEN @ _TSND-CAP @ MIN _TSND-LEN !
    _TSND-TCB @ _TSND-SRC @ _TSND-LEN @ (TCP-SEND-ACCEPT) ;

: TCP-SEND  ( tcb addr len -- actual )
    NET-TX-TRY IF 2DROP DROP 0 EXIT THEN
    2 PICK TCB-RAW-CALL? 0= IF 2DROP DROP NET-TX-RELEASE 0 EXIT THEN
    ['] (TCP-SEND) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ -- TCP-SEND-EXACT: all-or-none wrapper for protected protocol records --
VARIABLE _TSE-TCB
VARIABLE _TSE-SRC
VARIABLE _TSE-LEN
: (TCP-SEND-EXACT)  ( tcb addr len -- actual )
    _TSE-LEN !  _TSE-SRC !  _TSE-TCB !
    _TSE-LEN @ 0> 0= IF 0 EXIT THEN
    _TSE-TCB @ TCP-SEND-CAPACITY _TSE-LEN @ < IF 0 EXIT THEN
    _TSE-TCB @ (TCP-SEND-READY?) 0= IF 0 EXIT THEN
    _TSE-TCB @ _TSE-SRC @ _TSE-LEN @ (TCP-SEND-ACCEPT) ;

: TCP-SEND-EXACT  ( tcb addr len -- actual )
    NET-TX-TRY IF 2DROP DROP 0 EXIT THEN
    2 PICK TCB-RAW-CALL? 0= IF 2DROP DROP NET-TX-RELEASE 0 EXIT THEN
    ['] (TCP-SEND-EXACT) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ -- TCP-RECV: read received data from RX ring --
\   ( tcb addr maxlen -- actual )
: TCP-RECV  ( tcb addr maxlen -- actual )
    TCP-RX-POP ;

VARIABLE _TCPIO-TCB
VARIABLE _TCPIO-GEN
VARIABLE _TCPIO-OWNER
VARIABLE _TCPIO-BUF
VARIABLE _TCPIO-LEN

: _TCPIO-AUTHORIZED?  ( -- flag )
    _TCPIO-TCB @ TCB-MEMBER? IF
        _TCPIO-TCB @ _TCPIO-GEN @ _TCPIO-OWNER @ TCB-ATTACHED-TO?
    ELSE
        0
    THEN ;

: _TCPIO-SEND-LIVE?  ( -- flag )
    _TCPIO-TCB @ TCB.STATE @ DUP TCPS-ESTABLISHED =
    SWAP TCPS-CLOSE-WAIT = OR ;

: _TCPIO-RECV-LIVE?  ( -- flag )
    _TCPIO-TCB @ TCB.STATE @ TCPS-ESTABLISHED = ;

: (TCP-OWNER-SEND)  ( tcb gen owner addr len -- actual ior )
    _TCPIO-LEN ! _TCPIO-BUF ! _TCPIO-OWNER ! _TCPIO-GEN ! _TCPIO-TCB !
    _TCPIO-AUTHORIZED? 0= IF 0 TCP-ACCEPT-E-STALE EXIT THEN
    _TCPIO-SEND-LIVE? 0= IF 0 TCP-ACCEPT-E-STATE EXIT THEN
    _TCPIO-TCB @ _TCPIO-BUF @ _TCPIO-LEN @ (TCP-SEND) 0 ;

: TCP-OWNER-SEND  ( tcb gen owner addr len -- actual ior )
    NET-TX-TRY IF 2DROP 2DROP DROP 0 TCP-ACCEPT-E-BUSY EXIT THEN
    ['] (TCP-OWNER-SEND) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

: (TCP-OWNER-SEND-EXACT)  ( tcb gen owner addr len -- actual ior )
    _TCPIO-LEN ! _TCPIO-BUF ! _TCPIO-OWNER ! _TCPIO-GEN ! _TCPIO-TCB !
    _TCPIO-AUTHORIZED? 0= IF 0 TCP-ACCEPT-E-STALE EXIT THEN
    _TCPIO-SEND-LIVE? 0= IF 0 TCP-ACCEPT-E-STATE EXIT THEN
    _TCPIO-TCB @ _TCPIO-BUF @ _TCPIO-LEN @ (TCP-SEND-EXACT) 0 ;

: TCP-OWNER-SEND-EXACT  ( tcb gen owner addr len -- actual ior )
    NET-TX-TRY IF 2DROP 2DROP DROP 0 TCP-ACCEPT-E-BUSY EXIT THEN
    ['] (TCP-OWNER-SEND-EXACT) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

: (TCP-OWNER-SEND-READY?)  ( tcb gen owner -- ready? ior )
    _TCPIO-OWNER ! _TCPIO-GEN ! _TCPIO-TCB !
    _TCPIO-AUTHORIZED? 0= IF 0 TCP-ACCEPT-E-STALE EXIT THEN
    _TCPIO-SEND-LIVE? 0= IF 0 TCP-ACCEPT-E-STATE EXIT THEN
    _TCPIO-TCB @ (TCP-SEND-READY?) 0 ;

: TCP-OWNER-SEND-READY?  ( tcb gen owner -- ready? ior )
    NET-TX-TRY IF 2DROP DROP 0 TCP-ACCEPT-E-BUSY EXIT THEN
    ['] (TCP-OWNER-SEND-READY?) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

: (TCP-OWNER-RECV)  ( tcb gen owner addr maxlen -- actual ior )
    _TCPIO-LEN ! _TCPIO-BUF ! _TCPIO-OWNER ! _TCPIO-GEN ! _TCPIO-TCB !
    _TCPIO-AUTHORIZED? 0= IF 0 TCP-ACCEPT-E-STALE EXIT THEN
    _TCPIO-TCB @ TCB.RX-COUNT @ 0= _TCPIO-RECV-LIVE? 0= AND IF
        0 TCP-ACCEPT-E-STATE EXIT
    THEN
    _TCPIO-TCB @ _TCPIO-BUF @ _TCPIO-LEN @ (TCP-RX-POP) 0 ;

: TCP-OWNER-RECV  ( tcb gen owner addr maxlen -- actual ior )
    NET-TX-TRY IF 2DROP 2DROP DROP 0 TCP-ACCEPT-E-BUSY EXIT THEN
    ['] (TCP-OWNER-RECV) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ -- TCP close/abort lifecycle --
\ Owner-qualified callers validate and perform the protocol transition under
\ one NET transaction.  A failed FIN admission preserves both owner and TCB.
VARIABLE _TCC-TCB

: (TCP-CLOSE-TRY)  ( tcb -- ior )
    DUP _TCC-TCB ! TCB.STATE @
    CASE
        TCPS-ESTABLISHED OF
            _TCC-TCB @ TCB.TX-LEN @ 0<>
            _TCC-TCB @ TCP-FLIGHT 0<> OR IF TCP-ACCEPT-E-BUSY EXIT THEN
            _TCC-TCB @ TCP-FIN TCP-ACK OR 0 0 (TCP-SEND-SEG) DUP IF EXIT THEN DROP
            _TCC-TCB @ TCP-CONTROL-STALL-CLEAR
            TCPS-FIN-WAIT-1 _TCC-TCB @ TCB.STATE !
            _TCC-TCB @ TCB.SND-NXT @ 1 SEQ+
            _TCC-TCB @ TCB.SND-NXT !
            0 _TCC-TCB @ TCB.RETRIES !
            TCP-RTO-INITIAL _TCC-TCB @ TCB.RTO-VALUE !
            MS@ _TCC-TCB @ TCB.RTO-TIMER !
            0
        ENDOF
        TCPS-CLOSE-WAIT OF
            _TCC-TCB @ TCB.TX-LEN @ 0<>
            _TCC-TCB @ TCP-FLIGHT 0<> OR IF TCP-ACCEPT-E-BUSY EXIT THEN
            _TCC-TCB @ TCP-FIN TCP-ACK OR 0 0 (TCP-SEND-SEG) DUP IF EXIT THEN DROP
            _TCC-TCB @ TCP-CONTROL-STALL-CLEAR
            TCPS-LAST-ACK _TCC-TCB @ TCB.STATE !
            _TCC-TCB @ TCB.SND-NXT @ 1 SEQ+
            _TCC-TCB @ TCB.SND-NXT !
            0 _TCC-TCB @ TCB.RETRIES !
            TCP-RTO-INITIAL _TCC-TCB @ TCB.RTO-VALUE !
            MS@ _TCC-TCB @ TCB.RTO-TIMER !
            0
        ENDOF
        TCPS-LISTEN OF
            _TCC-TCB @ TCP-LISTENER-RECLAIM-CHILDREN
            _TCC-TCB @ TCB-INIT 0
        ENDOF
        TCPS-SYN-SENT OF _TCC-TCB @ TCB-INIT 0 ENDOF
        TCPS-FAILED OF _TCC-TCB @ TCB-INIT 0 ENDOF
        TCPS-FIN-WAIT-1 OF 0 ENDOF
        TCPS-FIN-WAIT-2 OF 0 ENDOF
        TCPS-CLOSING OF 0 ENDOF
        TCPS-LAST-ACK OF 0 ENDOF
        TCPS-TIME-WAIT OF 0 ENDOF
        TCP-ACCEPT-E-STATE SWAP
    ENDCASE ;

: TCP-CLOSE-TRY  ( unowned-tcb -- ior )
    NET-TX-TRY IF DROP TCP-ACCEPT-E-BUSY EXIT THEN
    DUP TCB-MEMBER? 0= IF DROP NET-TX-RELEASE TCP-ACCEPT-E-STALE EXIT THEN
    DUP TCB.OWNER @ 0<>
    OVER TCB.AUTH-STATE @ TCP-AUTH-NONE <> OR IF
        DROP NET-TX-RELEASE TCP-ACCEPT-E-OWNED EXIT
    THEN
    ['] (TCP-CLOSE-TRY) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

: TCP-CLOSE  ( unowned-tcb -- )  TCP-CLOSE-TRY DROP ;

VARIABLE _TCO-TCB
VARIABLE _TCO-GEN
VARIABLE _TCO-OWNER

: (TCP-OWNER-CLOSE)  ( tcb generation owner -- ior )
    _TCO-OWNER ! _TCO-GEN ! _TCO-TCB !
    _TCO-TCB @ _TCO-GEN @ _TCO-OWNER @ TCB-ATTACHED-TO? 0= IF
        TCP-ACCEPT-E-STALE EXIT
    THEN
    _TCO-TCB @ (TCP-CLOSE-TRY) DUP IF EXIT THEN DROP
    0 _TCO-TCB @ TCB.OWNER !
    TCP-AUTH-NONE _TCO-TCB @ TCB.AUTH-STATE !
    0 ;

: TCP-OWNER-CLOSE  ( tcb generation owner -- ior )
    NET-TX-TRY IF 2DROP DROP TCP-ACCEPT-E-BUSY EXIT THEN
    2 PICK TCB-MEMBER? 0= IF
        2DROP DROP
        NET-TX-RELEASE TCP-ACCEPT-E-STALE EXIT
    THEN
    ['] (TCP-OWNER-CLOSE) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ -- TCP-ABORT: synchronously abandon and reclaim a connection --
\   ( tcb -- status )
\
\ Local reclamation is unconditional and does not wait for network progress.
\ For a synchronized connection, make one best-effort RST+ACK notification
\ only when the next-hop MAC is already cached.  An abort never starts ARP
\ resolution, polls the NIC, or changes the graceful TCP-CLOSE path.
0 CONSTANT TCP-ABORT-S-LOCAL
1 CONSTANT TCP-ABORT-S-RST-SENT
2 CONSTANT TCP-ABORT-S-ALREADY-CLOSED

: _TCP-ABORT-SYNCHRONIZED?  ( state -- flag )
    DUP TCPS-SYN-RCVD >= SWAP TCPS-LAST-ACK <= AND ;

: _TCP-ABORT-RST?  ( tcb -- flag )
    \ The cached segment path is the only L2 operation: abort never starts
    \ discovery, waits for the NIC, or mutates shared packet scratch unlocked.
    TCP-RST TCP-ACK OR (TCP-SEND-CTL-CACHED) 0= ;

: _TCP-ABORT-DRAIN-AQ  ( listener -- )
    \ Exact parent generations let listener teardown reclaim both half-open
    \ and completed children without trusting queue pointers.
    TCP-LISTENER-RECLAIM-CHILDREN ;

VARIABLE _TCA-TCB
VARIABLE _TCA-STATUS

: (TCP-ABORT)  ( tcb -- status )
    DUP _TCA-TCB !
    TCB.STATE @ DUP TCPS-CLOSED = IF
        DROP TCP-ABORT-S-ALREADY-CLOSED EXIT
    THEN
    DUP TCPS-LISTEN = IF
        DROP
        _TCA-TCB @ _TCP-ABORT-DRAIN-AQ
        _TCA-TCB @ TCB-INIT
        TCP-ABORT-S-LOCAL EXIT
    THEN
    _TCP-ABORT-SYNCHRONIZED? IF
        _TCA-TCB @ _TCP-ABORT-RST? IF
            TCP-ABORT-S-RST-SENT
        ELSE
            TCP-ABORT-S-LOCAL
        THEN
    ELSE
        TCP-ABORT-S-LOCAL
    THEN
    _TCA-STATUS !
    _TCA-TCB @ TCB-INIT
    _TCA-STATUS @ ;

: TCP-ABORT-TRY  ( unowned-tcb -- status ior )
    NET-TX-TRY IF DROP TCP-ABORT-S-LOCAL TCP-ACCEPT-E-BUSY EXIT THEN
    DUP TCB-MEMBER? 0= IF
        DROP NET-TX-RELEASE
        TCP-ABORT-S-ALREADY-CLOSED TCP-ACCEPT-E-STALE EXIT
    THEN
    DUP TCB.OWNER @ 0<>
    OVER TCB.AUTH-STATE @ TCP-AUTH-NONE <> OR IF
        DROP NET-TX-RELEASE TCP-ABORT-S-LOCAL TCP-ACCEPT-E-OWNED EXIT
    THEN
    ['] (TCP-ABORT) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN
    0 ;

: TCP-ABORT  ( unowned-tcb -- status )
    TCP-ABORT-TRY DROP ;

VARIABLE _TCAO-TCB
VARIABLE _TCAO-GEN
VARIABLE _TCAO-OWNER

: (TCP-OWNER-ABORT)  ( tcb generation owner -- status ior )
    _TCAO-OWNER ! _TCAO-GEN ! _TCAO-TCB !
    _TCAO-TCB @ _TCAO-GEN @ _TCAO-OWNER @ TCB-ATTACHED-TO? 0= IF
        TCP-ABORT-S-LOCAL TCP-ACCEPT-E-STALE EXIT
    THEN
    _TCAO-TCB @ (TCP-ABORT) 0 ;

: TCP-OWNER-ABORT  ( tcb generation owner -- status ior )
    NET-TX-TRY IF 2DROP DROP TCP-ABORT-S-LOCAL TCP-ACCEPT-E-BUSY EXIT THEN
    2 PICK TCB-MEMBER? 0= IF
        2DROP DROP
        NET-TX-RELEASE TCP-ABORT-S-LOCAL TCP-ACCEPT-E-STALE EXIT
    THEN
    ['] (TCP-OWNER-ABORT) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ Blocking lifecycle cleanup for an operation that already owns higher-level
\ authority.  Arguments remain on the data stack until NET is acquired, so no
\ task can overwrite the shared internal scratch while this caller waits.
: TCP-OWNER-ABORT-ACQUIRE  ( tcb generation owner -- status ior )
    NET-TX-ACQUIRE
    ['] (TCP-OWNER-ABORT) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ -- Data retransmission timer service --
\   One due TCB is serviced per TCP-POLL call.  TCPS-FAILED is deliberately
\   not allocator-visible; the owning socket/TLS context must observe and
\   explicitly reclaim a terminal delivery failure.
VARIABLE _TRTO-TCB
VARIABLE _TRTO-NOW
: TCP-DATA-RTO-DUE-AT?  ( tcb now -- flag )
    _TRTO-NOW !  _TRTO-TCB !
    _TRTO-TCB @ TCB.TX-LEN @ 0> 0= IF 0 EXIT THEN
    _TRTO-TCB @ TCB.STATE @ DUP TCPS-ESTABLISHED < IF DROP 0 EXIT THEN
    TCPS-LAST-ACK > IF 0 EXIT THEN
    _TRTO-TCB @ TCB.RTO-VALUE @ 0> 0= IF 0 EXIT THEN
    _TRTO-NOW @ _TRTO-TCB @ TCB.RTO-TIMER @ -
    _TRTO-TCB @ TCB.RTO-VALUE @ >= ;

: TCP-DATA-RTO-DUE?  ( tcb now -- flag )
    TCP-DATA-RTO-DUE-AT? ;

: TCP-DATA-RTO-FAIL  ( tcb -- )
    TCP-FAIL-RETRY-EXHAUSTED TCP-FAIL ;

VARIABLE _TRS-TCB
: TCP-DATA-RTO-STEP  ( tcb -- )
    DUP _TRS-TCB !
    TCB.RETRIES @ TCP-MAX-RETRIES >= IF
        _TRS-TCB @ TCP-DATA-RTO-FAIL EXIT
    THEN
    \ ARP cache loss is recoverable local state.  Coalesce neighbor discovery
    \ and leave data, retry budget, congestion state, and RTO stamp unchanged.
    _TRS-TCB @ TCP-NEIGHBOR-READY? 0= IF
        _TRS-TCB @ TCB.FLAGS @ TCP-F-ARP-PENDING OR
        _TRS-TCB @ TCB.FLAGS !
        _TRS-TCB @ TCB.REMOTE-IP NEXT-HOP ARP-ENSURE DROP
        EXIT
    THEN
    TCP-EMIT-READY? 0= IF EXIT THEN
    _TRS-TCB @ (TCP-RETRANSMIT-DATA) IF EXIT THEN
    \ Congestion and retry state change only after a replay reaches the NIC.
    _TRS-TCB @ TCB.CWND @ 2 / TCP-MSS MAX
    _TRS-TCB @ TCB.SSTHRESH !
    TCP-MSS _TRS-TCB @ TCB.CWND !
    1 _TRS-TCB @ TCB.RETRIES +!
    _TRS-TCB @ TCP-CLEAR-ACK-PENDING
    _TRS-TCB @ TCB.FLAGS @ TCP-F-ARP-PENDING INVERT AND
    _TRS-TCB @ TCB.FLAGS !
    MS@ _TRS-TCB @ TCB.RTO-TIMER !
    _TRS-TCB @ TCB.RTO-VALUE @ 2 * TCP-RTO-MAX MIN
    TCP-RTO-INITIAL MAX _TRS-TCB @ TCB.RTO-VALUE ! ;

VARIABLE _THO-TCB
VARIABLE _THO-NOW

60000 CONSTANT TCP-FIN-WAIT-2-TIMEOUT

\ RETRIES counts only segments admitted to the wire.  CONTROL-STALL separately
\ timestamps the first due replay that ARP/NIC backpressure did not admit.  A
\ later wire admission or the exact transition completing that control
\ lifecycle clears it, so ordinary exponential RTO wait is never confused with
\ local non-admission and the timestamp cannot leak into a later lifecycle.
: TCP-CONTROL-STALL-START  ( tcb -- )
    DUP TCB.FLAGS @ TCP-F-CONTROL-STALLED AND IF DROP EXIT THEN
    MS@ OVER TCB.CONTROL-STALL !
    DUP TCB.FLAGS @ TCP-F-CONTROL-STALLED OR SWAP TCB.FLAGS ! ;

: TCP-CONTROL-STALL-EXPIRED?  ( tcb -- flag )
    DUP TCB.FLAGS @ TCP-F-CONTROL-STALLED AND 0= IF DROP 0 EXIT THEN
    DUP TCB.CONTROL-STALL @ MS@ SWAP - TCP-RTO-MAX >= SWAP DROP ;

: TCP-CONTROL-STALL-WAIT  ( tcb -- expired? )
    DUP TCP-CONTROL-STALL-START TCP-CONTROL-STALL-EXPIRED? ;

: TCP-CONTROL-STALL-FAIL  ( tcb -- )
    TCP-FAIL-ADMISSION-TIMEOUT TCP-FAIL ;

: TCP-CONTROL-NEIGHBOR-WAIT  ( tcb -- )
    DUP TCB.FLAGS @ TCP-F-ARP-PENDING OR OVER TCB.FLAGS !
    TCB.REMOTE-IP NEXT-HOP ARP-ENSURE DROP ;

: TCP-CONTROL-RETRY-ADMITTED  ( tcb -- )
    DUP TCP-CONTROL-STALL-CLEAR
    DUP TCB.RETRIES 1 SWAP +!
    DUP TCB.FLAGS @ TCP-F-ARP-PENDING INVERT AND OVER TCB.FLAGS !
    DUP MS@ SWAP TCB.RTO-TIMER !
    DUP TCB.RTO-VALUE @ 2 * TCP-RTO-MAX MIN
    TCP-RTO-INITIAL MAX SWAP TCB.RTO-VALUE ! ;

: TCP-ACTIVE-OPEN-RTO-DUE-AT?  ( tcb now -- flag )
    _THO-NOW ! _THO-TCB !
    _THO-TCB @ TCB.STATE @ TCPS-SYN-SENT =
    _THO-TCB @ TCB.RTO-VALUE @ 0> AND
    _THO-NOW @ _THO-TCB @ TCB.RTO-TIMER @ -
    _THO-TCB @ TCB.RTO-VALUE @ >= AND ;

: TCP-ACTIVE-OPEN-RTO-STEP  ( tcb -- )
    DUP _THO-TCB ! TCB.STATE @ TCPS-SYN-SENT <> IF EXIT THEN
    _THO-TCB @ TCB.RETRIES @ TCP-MAX-RETRIES >= IF
        _THO-TCB @ TCP-DATA-RTO-FAIL
        EXIT
    THEN
    _THO-TCB @ TCP-NEIGHBOR-READY? 0= IF
        _THO-TCB @ TCP-CONTROL-STALL-WAIT IF
            _THO-TCB @ TCP-CONTROL-STALL-FAIL EXIT
        THEN
        _THO-TCB @ TCP-CONTROL-NEIGHBOR-WAIT EXIT
    THEN
    TCP-EMIT-READY? 0= IF
        _THO-TCB @ TCP-CONTROL-STALL-WAIT IF
            _THO-TCB @ TCP-CONTROL-STALL-FAIL
        THEN EXIT
    THEN
    _THO-TCB @ _THO-TCB @ TCB.ISS @
    TCP-SYN 0 0 -1 (TCP-SEND-SEG-AT) DUP IF
        DROP _THO-TCB @ TCP-CONTROL-STALL-WAIT IF
            _THO-TCB @ TCP-CONTROL-STALL-FAIL
        THEN EXIT
    THEN DROP
    _THO-TCB @ TCP-CONTROL-RETRY-ADMITTED ;

: TCP-FIN-RTO-DUE-AT?  ( tcb now -- flag )
    _THO-NOW ! _THO-TCB !
    _THO-TCB @ TCB.STATE @ DUP TCPS-FIN-WAIT-1 =
    OVER TCPS-CLOSING = OR
    SWAP TCPS-LAST-ACK = OR
    _THO-TCB @ TCP-FLIGHT 1 = AND
    _THO-TCB @ TCB.RTO-VALUE @ 0> AND
    _THO-NOW @ _THO-TCB @ TCB.RTO-TIMER @ -
    _THO-TCB @ TCB.RTO-VALUE @ >= AND ;

: TCP-FIN-RTO-STEP  ( tcb -- )
    DUP _THO-TCB !
    DUP TCB.STATE @ DUP TCPS-FIN-WAIT-1 =
    OVER TCPS-CLOSING = OR
    SWAP TCPS-LAST-ACK = OR
    SWAP TCP-FLIGHT 1 = AND 0= IF EXIT THEN
    _THO-TCB @ TCB.RETRIES @ TCP-MAX-RETRIES >= IF
        _THO-TCB @ TCP-DATA-RTO-FAIL EXIT
    THEN
    _THO-TCB @ TCP-NEIGHBOR-READY? 0= IF
        _THO-TCB @ TCP-CONTROL-STALL-WAIT IF
            _THO-TCB @ TCP-CONTROL-STALL-FAIL EXIT
        THEN
        _THO-TCB @ TCP-CONTROL-NEIGHBOR-WAIT EXIT
    THEN
    TCP-EMIT-READY? 0= IF
        _THO-TCB @ TCP-CONTROL-STALL-WAIT IF
            _THO-TCB @ TCP-CONTROL-STALL-FAIL
        THEN EXIT
    THEN
    _THO-TCB @ _THO-TCB @ TCB.SND-UNA @
    TCP-FIN TCP-ACK OR 0 0 -1 (TCP-SEND-SEG-AT) DUP IF
        DROP _THO-TCB @ TCP-CONTROL-STALL-WAIT IF
            _THO-TCB @ TCP-CONTROL-STALL-FAIL
        THEN EXIT
    THEN DROP
    _THO-TCB @ TCP-CONTROL-RETRY-ADMITTED ;

: TCP-FIN-WAIT-2-DUE-AT?  ( tcb now -- flag )
    _THO-NOW ! _THO-TCB !
    _THO-TCB @ TCB.STATE @ TCPS-FIN-WAIT-2 =
    _THO-NOW @ _THO-TCB @ TCB.RTO-TIMER @ -
    TCP-FIN-WAIT-2-TIMEOUT >= AND ;

: TCP-HALF-OPEN-RTO-DUE-AT?  ( tcb now -- flag )
    _THO-NOW ! _THO-TCB !
    _THO-TCB @ TCB.STATE @ TCPS-SYN-RCVD =
    _THO-TCB @ TCB.AUTH-STATE @ TCP-AUTH-HALF-OPEN = AND
    _THO-TCB @ TCB.OWNER @ 0= AND
    _THO-TCB @ TCB.RTO-VALUE @ 0> AND
    _THO-NOW @ _THO-TCB @ TCB.RTO-TIMER @ -
    _THO-TCB @ TCB.RTO-VALUE @ >= AND ;

: TCP-HALF-OPEN-RTO-STEP  ( tcb -- )
    DUP _THO-TCB !
    DUP TCB.STATE @ TCPS-SYN-RCVD =
    OVER TCB.AUTH-STATE @ TCP-AUTH-HALF-OPEN = AND
    SWAP TCB.OWNER @ 0= AND 0= IF EXIT THEN
    _THO-TCB @ TCB.RETRIES @ TCP-MAX-RETRIES >= IF
        _THO-TCB @ TCP-PASSIVE-RELEASE EXIT
    THEN
    _THO-TCB @ TCP-NEIGHBOR-READY? 0= IF
        _THO-TCB @ TCP-CONTROL-STALL-WAIT IF
            _THO-TCB @ TCP-PASSIVE-RELEASE EXIT
        THEN
        _THO-TCB @ TCP-CONTROL-NEIGHBOR-WAIT EXIT
    THEN
    TCP-EMIT-READY? 0= IF
        _THO-TCB @ TCP-CONTROL-STALL-WAIT IF
            _THO-TCB @ TCP-PASSIVE-RELEASE
        THEN EXIT
    THEN
    _THO-TCB @ _THO-TCB @ TCB.ISS @
    TCP-SYN TCP-ACK OR 0 0 -1 (TCP-SEND-SEG-AT) DUP IF
        DROP _THO-TCB @ TCP-CONTROL-STALL-WAIT IF
            _THO-TCB @ TCP-PASSIVE-RELEASE
        THEN EXIT
    THEN DROP
    _THO-TCB @ TCP-CONTROL-RETRY-ADMITTED ;

\ -- Cooperative network maintenance --
\ One flat round-robin scan covers neighbor probes/replies and every TCB.
\ Each poll performs at most one wire attempt or terminal publication, while
\ a cache-miss coalescing step may continue scanning to reach its ARP entry.
VARIABLE NET-MAINT-CURSOR  0 NET-MAINT-CURSOR !
VARIABLE _NMS-TOTAL
VARIABLE _NMS-INDEX
VARIABLE _NMS-ENTRY
VARIABLE _NMS-TCB
VARIABLE _NMS-NOW
VARIABLE _AFR-ENTRY

: ARP-FAILED-REFERENCED?  ( entry -- flag )
    _AFR-ENTRY !
    /TCP-MAX-CONN 0 DO
        I TCB-N DUP TCB.FLAGS @ TCP-F-ARP-PENDING AND IF
            TCB.REMOTE-IP NEXT-HOP
            _AFR-ENTRY @ ARP-E.IP IP= IF -1 UNLOOP EXIT THEN
        ELSE
            DROP
        THEN
    LOOP
    0 ;

: ARP-MAINT-STEP  ( entry now -- claimed? )
    _NMS-NOW ! _NMS-ENTRY !
    _NMS-ENTRY @ ARP-E.FLAGS W@ ARP-F-REPLY-PENDING AND IF
        _NMS-ENTRY @ ARP-SEND-REPLY-TRY DUP 0= IF
            _NMS-ENTRY @ ARP-E.FLAGS W@
            ARP-F-REPLY-PENDING INVERT AND
            _NMS-ENTRY @ ARP-E.FLAGS W!
        THEN
        DROP -1 EXIT
    THEN
    _NMS-ENTRY @ ARP-E.STATE W@ ARPS-FAILED = IF
        _NMS-NOW @ _NMS-ENTRY @ ARP-E.STAMP @ -
        ARP-FAILED-HOLD-MS < IF 0 EXIT THEN
        _NMS-ENTRY @ ARP-FAILED-REFERENCED? IF 0 EXIT THEN
        _NMS-ENTRY @ /ARP-ENTRY 0 FILL
        -1 EXIT
    THEN
    _NMS-ENTRY @ ARP-E.STATE W@ ARPS-INCOMPLETE <> IF 0 EXIT THEN
    _NMS-ENTRY @ ARP-E.PROBES @ 0> IF
        _NMS-NOW @ _NMS-ENTRY @ ARP-E.STAMP @ -
        ARP-PROBE-INTERVAL < IF 0 EXIT THEN
    THEN
    _NMS-ENTRY @ ARP-E.PROBES @ ARP-MAX-PROBES >= IF
        _NMS-NOW @ _NMS-ENTRY @ ARP-E.STAMP !
        ARPS-FAILED _NMS-ENTRY @ ARP-E.STATE W!
        -1 EXIT
    THEN
    _NMS-ENTRY @ ARP-E.IP ARP-SEND-REQUEST-TRY 0= IF
        1 _NMS-ENTRY @ ARP-E.PROBES +!
        _NMS-NOW @ _NMS-ENTRY @ ARP-E.STAMP !
    THEN
    -1 ;

: TCP-NEIGHBOR-STATE  ( tcb -- state )
    TCB.REMOTE-IP NEXT-HOP ARP-FIND DUP 0= IF DROP ARPS-FREE EXIT THEN
    ARP-E.STATE W@ ;

: TCP-MAINT-STEP  ( tcb now -- claimed? )
    _NMS-NOW ! DUP _NMS-TCB !
    TCB.STATE @ TCPS-FAILED = IF 0 EXIT THEN
    _NMS-TCB @ TCB.FLAGS @ TCP-F-ARP-PENDING AND IF
        _NMS-TCB @ TCP-NEIGHBOR-STATE DUP ARPS-FAILED = IF
            DROP
            _NMS-TCB @ TCB.STATE @ TCPS-TIME-WAIT = IF
                _NMS-TCB @ TCB.FLAGS @
                TCP-F-ACK-PENDING TCP-F-ARP-PENDING OR INVERT AND
                _NMS-TCB @ TCB.FLAGS !
            ELSE
                _NMS-TCB @ TCP-FAIL-NEIGHBOR-UNREACHABLE TCP-FAIL
            THEN
            -1 EXIT
        THEN
        ARPS-REACHABLE = IF
            _NMS-TCB @ TCB.FLAGS @ TCP-F-ARP-PENDING INVERT AND
            _NMS-TCB @ TCB.FLAGS !
        THEN
    THEN
    _NMS-TCB @ _NMS-NOW @ TCP-HALF-OPEN-RTO-DUE-AT? IF
        _NMS-TCB @ TCP-HALF-OPEN-RTO-STEP -1 EXIT
    THEN
    _NMS-TCB @ _NMS-NOW @ TCP-ACTIVE-OPEN-RTO-DUE-AT? IF
        _NMS-TCB @ TCP-ACTIVE-OPEN-RTO-STEP -1 EXIT
    THEN
    _NMS-TCB @ _NMS-NOW @ TCP-FIN-RTO-DUE-AT? IF
        _NMS-TCB @ TCP-FIN-RTO-STEP -1 EXIT
    THEN
    _NMS-TCB @ _NMS-NOW @ TCP-FIN-WAIT-2-DUE-AT? IF
        _NMS-TCB @ TCP-DATA-RTO-FAIL -1 EXIT
    THEN
    _NMS-TCB @ _NMS-NOW @ TCP-DATA-RTO-DUE-AT? IF
        _NMS-TCB @ TCP-DATA-RTO-STEP -1 EXIT
    THEN
    _NMS-TCB @ TCP-ACK-PENDING? IF
        _NMS-TCB @ (TCP-ACK-TRY) DROP -1 EXIT
    THEN
    0 ;

: (TCP-RTO-SERVICE)  ( -- )
    MS@ _NMS-NOW !
    ARP-MAX-ENTRIES /TCP-MAX-CONN + _NMS-TOTAL !
    _NMS-TOTAL @ 0= IF EXIT THEN
    NET-MAINT-CURSOR @ _NMS-TOTAL @ MOD NET-MAINT-CURSOR !
    _NMS-TOTAL @ 0 DO
        NET-MAINT-CURSOR @ I + _NMS-TOTAL @ MOD DUP _NMS-INDEX !
        ARP-MAX-ENTRIES < IF
            _NMS-INDEX @ ARP-ENTRY _NMS-NOW @ ARP-MAINT-STEP
        ELSE
            _NMS-INDEX @ ARP-MAX-ENTRIES - TCB-N
            _NMS-NOW @ TCP-MAINT-STEP
        THEN
        IF
            _NMS-INDEX @ 1+ _NMS-TOTAL @ MOD NET-MAINT-CURSOR !
            UNLOOP EXIT
        THEN
    LOOP ;

: TCP-RTO-SERVICE  ( -- )
    NET-TX-TRY IF EXIT THEN
    ['] (TCP-RTO-SERVICE) CATCH _NET-TX-CATCH-RETURN ;

\ -- TCP-POLL: poll network for incoming TCP segments --
\   Receives one IP frame; if TCP, processes it.
\   ( -- )
VARIABLE _TPL-HDR
VARIABLE _TPL-LEN
: (TCP-POLL)  ( -- )
    IP-RECV DUP 0= IF 2DROP TCP-RTO-SERVICE EXIT THEN
    _TPL-LEN !  _TPL-HDR !
    \ Handle ICMP pings transparently
    _TPL-HDR @ IP-H.PROTO C@ IP-PROTO-ICMP = IF
        _TPL-HDR @ _TPL-LEN @ ICMP-HANDLE DROP
        TCP-RTO-SERVICE EXIT
    THEN
    \ If TCP, process
    _TPL-HDR @ IP-H.PROTO C@ IP-PROTO-TCP = IF
        _TPL-HDR @ _TPL-LEN @ TCP-INPUT
    THEN
    \ Give an already-queued ACK first chance to retire retained data, then
    \ service at most one timer.  Empty polls still advance retransmission.
    TCP-RTO-SERVICE ;

: TCP-POLL  ( -- )
    NET-TX-TRY IF EXIT THEN
    ['] (TCP-POLL) CATCH _NET-TX-CATCH-RETURN ;

\ -- TCP-POLL-WAIT: blocking TCP poll with timeout --
\   ( max-attempts -- )
: TCP-POLL-WAIT  ( n -- )
    0 DO TCP-POLL NET-IDLE LOOP ;

100 CONSTANT TCP-EXACT-WAIT-POLLS
VARIABLE _TSEW-TCB
VARIABLE _TSEW-SRC
VARIABLE _TSEW-LEN

\ Blocking compatibility helper for the existing client handshake.  Unlike
\ TCP-SEND-EXACT itself, this pumps ingress and idles between bounded attempts
\ so an asynchronous final ACK can release NIC ownership before ClientHello
\ or Finished is admitted.  Cooperative server/application paths do not use
\ this helper.
: TCP-SEND-EXACT-WAIT  ( tcb addr len attempts -- actual )
    >R _TSEW-LEN ! _TSEW-SRC ! _TSEW-TCB ! R>
    0 ?DO
        _TSEW-TCB @ _TSEW-SRC @ _TSEW-LEN @ TCP-SEND-EXACT
        DUP _TSEW-LEN @ = IF UNLOOP EXIT THEN
        DROP TCP-POLL
        _TSEW-TCB @ TCB.STATE @ DUP TCPS-FAILED =
        SWAP TCPS-CLOSED = OR IF 0 UNLOOP EXIT THEN
        _TSEW-TCB @ TCP-NEIGHBOR-READY? 0= IF 0 UNLOOP EXIT THEN
        _TSEW-TCB @ TCP-SEND-READY? 0= IF
            \ TX completion has no guaranteed wake IRQ.  Poll that bounded
            \ hardware ownership interval; use IDL only when progress really
            \ depends on an inbound ACK/window update.
            TCP-EMIT-READY? 0= IF
                BEGIN TCP-EMIT-READY? 0= WHILE REPEAT
            ELSE
                NET-IDLE
            THEN
        THEN
    LOOP
    0 ;

\ TCP-WAIT-ESTABLISHED ( tcb max-attempts -- flag )
\   Poll until this active-open TCB reaches ESTABLISHED. Unlike the generic
\   pump above, it never idles after the requested state has been reached.
: TCP-WAIT-ESTABLISHED  ( tcb n -- flag )
    0 ?DO
        DUP TCB.STATE @ TCPS-ESTABLISHED = IF
            DROP -1 UNLOOP EXIT
        THEN
        TCP-POLL
        DUP TCB.STATE @ TCPS-ESTABLISHED = IF
            DROP -1 UNLOOP EXIT
        THEN
        DUP TCB.STATE @ TCPS-SYN-SENT <> IF
            DROP 0 UNLOOP EXIT
        THEN
        NET-IDLE
    LOOP
    DROP 0 ;

\ TCP-WAIT-RX ( tcb max-attempts -- flag )
\   Poll until this established TCB has readable bytes. Data received with a
\   peer FIN remains readable; a state change without data fails immediately.
: TCP-WAIT-RX  ( tcb n -- flag )
    0 ?DO
        DUP TCB.RX-COUNT @ 0> IF
            DROP -1 UNLOOP EXIT
        THEN
        DUP TCB.STATE @ TCPS-ESTABLISHED <> IF
            DROP 0 UNLOOP EXIT
        THEN
        TCP-POLL
        DUP TCB.RX-COUNT @ 0> IF
            DROP -1 UNLOOP EXIT
        THEN
        DUP TCB.STATE @ TCPS-ESTABLISHED <> IF
            DROP 0 UNLOOP EXIT
        THEN
        NET-IDLE
    LOOP
    DROP 0 ;

\ =====================================================================
\  §16.7a  ASN.1/DER Minimal Parser
\ =====================================================================
\
\  Minimal tag-length-value parser for DER-encoded X.509 certificates.
\  Non-recursive, bounded stack depth.  Only handles the subset needed
\  for leaf certificate parsing (SEQUENCE, INTEGER, BIT STRING,
\  OCTET STRING, OID, UTCTime, GeneralizedTime, context-tagged [0]-[3]).
\
\  DER-TAG@    ( addr -- tag )
\  DER-LEN@    ( addr -- len hdr-bytes )
\  DER-NEXT    ( addr -- val-addr val-len next-addr )
\  DER-ENTER   ( addr -- inner-addr inner-len )
\  DER-SKIP    ( addr -- next-addr )
\  DER-FIND-TAG ( addr limit tag -- val-addr val-len | 0 0 )

\ DER-TAG@ ( addr -- tag )   read single tag byte
: DER-TAG@ ( addr -- tag )   C@ ;

\ DER-LEN@ ( addr -- len hdr-bytes )
\   addr points to first length byte (after tag).
\   Returns decoded length and number of header bytes consumed (1..5).
\   Handles short form (≤127) and long form (81 xx, 82 xx xx, etc.).
: DER-LEN@ ( addr -- len hdr-bytes )
    DUP C@
    DUP 128 < IF                          \ short form
        NIP 1 EXIT                        \ len=byte, consumed=1
    THEN
    127 AND                                \ number of length bytes
    DUP 1 = IF
        DROP 1+ C@ 2 EXIT                 \ 81 xx → len, consumed=2
    THEN
    DUP 2 = IF
        DROP 1+ DUP C@ 8 LSHIFT
        SWAP 1+ C@ OR 3 EXIT             \ 82 xx xx → len, consumed=3
    THEN
    DUP 3 = IF
        DROP 1+ DUP C@ 16 LSHIFT
        OVER 1+ C@ 8 LSHIFT OR
        SWAP 2 + C@ OR 4 EXIT            \ 83 xx xx xx → len, consumed=4
    THEN
    \ 4-byte length (rare but possible for large certs)
    DROP 1+ DUP C@ 24 LSHIFT
    OVER 1+ C@ 16 LSHIFT OR
    OVER 2 + C@ 8 LSHIFT OR
    SWAP 3 + C@ OR 5                      \ 84 xx xx xx xx → len, consumed=5
;

\ DER-NEXT ( addr -- val-addr val-len next-addr )
\   Parse one TLV element.  addr points to the tag byte.
\   Returns pointer to value, value length, and address of next element.
: DER-NEXT ( addr -- val-addr val-len next-addr )
    DUP 1+                                \ ( addr addr+1 )
    DER-LEN@                              \ ( addr len hdr-bytes )
    ROT 1+ +                              \ ( len val-addr )  val=addr+1+hdr
    SWAP                                  \ ( val-addr len )
    2DUP +                                \ ( val-addr len next-addr )
;

\ DER-ENTER ( addr -- inner-addr inner-len )
\   Enter a constructed element (SEQUENCE, SET, context-tagged).
\   addr points to tag; returns contents pointer and length.
: DER-ENTER ( addr -- inner-addr inner-len )
    DER-NEXT DROP ;                        \ val-addr val-len (drop next)

\ DER-SKIP ( addr -- next-addr )
\   Skip one TLV element entirely.
: DER-SKIP ( addr -- next-addr )
    DER-NEXT NIP NIP ;                     \ next-addr

\ DER-FIND-TAG ( addr limit tag -- val-addr val-len | 0 0 )
\   Walk TLV elements from addr up to addr+limit, find first with matching tag.
\   Returns 0 0 if not found.
VARIABLE _DFT-LIM
VARIABLE _DFT-TAG

: DER-FIND-TAG ( addr limit tag -- val-addr val-len | 0 0 )
    _DFT-TAG !  OVER + _DFT-LIM !
    BEGIN
        DUP _DFT-LIM @ < WHILE
        DUP C@ _DFT-TAG @ = IF
            DER-NEXT DROP EXIT             \ found: val-addr val-len
        THEN
        DER-SKIP                           \ skip this element
    REPEAT
    DROP 0 0                               \ not found
;

\ =====================================================================
\  §16.7b  X.509 Leaf Certificate Parser
\ =====================================================================
\
\  Parse a DER-encoded X.509v3 certificate (leaf only, no chain walk).
\  Extract fields needed for TLS: subject public key, signature,
\  Subject Alternative Names (for hostname verification).
\
\  Certificate ::= SEQUENCE {
\    tbsCertificate       SEQUENCE { ... }
\    signatureAlgorithm   SEQUENCE { OID, ... }
\    signatureValue       BIT STRING
\  }
\
\  tbsCertificate ::= SEQUENCE {
\    version         [0] EXPLICIT INTEGER
\    serialNumber    INTEGER
\    signature       SEQUENCE { OID }
\    issuer          SEQUENCE { ... }
\    validity        SEQUENCE { notBefore, notAfter }
\    subject         SEQUENCE { ... }
\    subjectPKInfo   SEQUENCE { algorithm, subjectPublicKey }
\    ...extensions   [3] EXPLICIT SEQUENCE { ... }
\  }

\ --- Scratch buffers for X.509 parse results ---
CREATE _X509-PUBKEY     256 ALLOT    \ extracted public key bytes
VARIABLE _X509-PUBKEY-LEN
VARIABLE _X509-PUBKEY-ALGO          \ an X509-KEY-* type, or 0x0807 for Ed25519
CREATE _X509-SIG        256 ALLOT   \ extracted signature bytes
VARIABLE _X509-SIG-LEN
VARIABLE _X509-SIG-ALGO             \ signature algorithm of the cert
CREATE _X509-TBS-HASH    32 ALLOT   \ SHA-256 hash of tbsCertificate
VARIABLE _X509-TBS-PTR              \ pointer to raw tbsCertificate
VARIABLE _X509-TBS-LEN              \ length of raw tbsCertificate (incl tag+len)
\ SAN (Subject Alternative Name) — for hostname matching
CREATE _X509-SAN        256 ALLOT   \ raw SAN extension value
VARIABLE _X509-SAN-LEN

\ --- Well-known OID constants ---
\ ecPublicKey       1.2.840.10045.2.1 = 06 07 2A 86 48 CE 3D 02 01
\ prime256v1 (P256) 1.2.840.10045.3.1.7 = 06 08 2A 86 48 CE 3D 03 01 07
\ sha256WithRSA     1.2.840.113549.1.1.11 = 06 09 2A 86 48 86 F7 0D 01 01 0B
\ ecdsa-with-SHA256 1.2.840.10045.4.3.2 = 06 08 2A 86 48 CE 3D 04 03 02
\ id-ce-subjectAltName 2.5.29.17 = 06 03 55 1D 11
\ Ed25519           1.3.101.112 = 06 03 2B 65 70

\ OID bytes for matching (without the 06 tag+len prefix)
CREATE OID-EC-PUBKEY    42 C, 134 C, 72 C, 206 C, 61 C, 2 C, 1 C,
7 CONSTANT /OID-EC-PUBKEY

CREATE OID-P256         42 C, 134 C, 72 C, 206 C, 61 C, 3 C, 1 C, 7 C,
8 CONSTANT /OID-P256

CREATE OID-ECDSA-SHA256 42 C, 134 C, 72 C, 206 C, 61 C, 4 C, 3 C, 2 C,
8 CONSTANT /OID-ECDSA-SHA256

CREATE OID-RSA-ENCRYPTION 42 C, 134 C, 72 C, 134 C, 247 C, 13 C, 1 C, 1 C, 1 C,
9 CONSTANT /OID-RSA-ENCRYPTION

CREATE OID-RSA-SHA256 42 C, 134 C, 72 C, 134 C, 247 C, 13 C, 1 C, 1 C, 11 C,
9 CONSTANT /OID-RSA-SHA256

CREATE OID-ED25519      43 C, 101 C, 112 C,
3 CONSTANT /OID-ED25519

CREATE OID-SAN          85 C, 29 C, 17 C,
3 CONSTANT /OID-SAN

\ X509-OID-MATCH ( oid-addr oid-len known-addr known-len -- flag )
\   Compare two OID value byte sequences.  Returns -1 if match, 0 if not.
: X509-OID-MATCH ( a1 l1 a2 l2 -- flag )
    ROT OVER <> IF 2DROP DROP 0 EXIT THEN   \ lengths differ → no match
    0 DO                                      \ compare byte by byte
        OVER I + C@  OVER I + C@ <> IF
            2DROP 0 UNLOOP EXIT
        THEN
    LOOP
    2DROP -1
;

\ X509-PARSE-SPKI ( spki-addr -- algo )
\   Parse SubjectPublicKeyInfo SEQUENCE.
\   Extracts algorithm OID → algo code, and raw public key → _X509-PUBKEY.
\   Returns: 0x0403 for ECDSA-P256, 0x0807 for Ed25519, 0 for unknown.
VARIABLE _XSPKI-PTR
VARIABLE _XSPKI-ALG-OID
VARIABLE _XSPKI-ALG-OLEN

: X509-PARSE-SPKI ( spki-seq-val spki-seq-len -- algo )
    DROP                                  \ drop len (we walk by TLV)
    \ First child: algorithm SEQUENCE
    DUP DER-ENTER                         \ alg-val alg-len
    DROP                                  \ alg-val (first OID inside)
    DUP DER-NEXT DROP                     \ oid-val oid-len
    2DUP OID-EC-PUBKEY /OID-EC-PUBKEY X509-OID-MATCH IF
        2DROP DROP
        \ EC key — skip entire algorithm SEQUENCE at SPKI level
        DER-SKIP                          \ skip algorithm SEQUENCE
        \ Now at subjectPublicKey BIT STRING
        DUP C@ 3 = IF                    \ tag=03 (BIT STRING)
            DER-NEXT DROP                 \ bs-val bs-len
            \ BIT STRING: first byte = unused bits (should be 0)
            1- SWAP 1+ SWAP               \ skip unused-bits byte
            \ For EC: this is 04 || x || y (65 bytes for P-256)
            DUP 128 MIN _X509-PUBKEY-LEN !
            _X509-PUBKEY SWAP 128 MIN CMOVE
            0x0403 EXIT                   \ ECDSA-P256-SHA256
        THEN
        DROP 0 EXIT                       \ malformed
    THEN
    2DUP OID-ED25519 /OID-ED25519 X509-OID-MATCH IF
        2DROP DROP
        DER-SKIP                          \ skip algorithm SEQUENCE
        DUP C@ 3 = IF                    \ BIT STRING
            DER-NEXT DROP
            1- SWAP 1+ SWAP              \ skip unused-bits
            DUP 32 MIN _X509-PUBKEY-LEN !
            _X509-PUBKEY SWAP 32 MIN CMOVE
            0x0807 EXIT                   \ Ed25519
        THEN
        DROP 0 EXIT
    THEN
    2DROP 2DROP 0                          \ unknown algorithm
;

\ X509-PARSE-EXTENSIONS ( ext-seq-val ext-seq-len -- )
\   Walk X.509v3 extensions, extract SAN if present.
VARIABLE _XPE-LIM

: X509-PARSE-EXTENSIONS ( addr len -- )
    OVER + _XPE-LIM !
    BEGIN DUP _XPE-LIM @ < WHILE
        DUP DER-ENTER                     \ ext-seq-val ext-seq-len
        DROP                              \ first child = OID
        DUP DER-NEXT DROP                 \ oid-val oid-len
        2DUP OID-SAN /OID-SAN X509-OID-MATCH IF
            2DROP
            \ SAN found — skip OID, optional critical BOOLEAN, then OCTET STRING
            DER-SKIP                      \ skip OID
            DUP C@ 1 = IF DER-SKIP THEN  \ skip critical BOOLEAN if present
            DER-NEXT DROP                 \ octet-val octet-len (SAN value)
            DUP 256 MIN _X509-SAN-LEN !
            _X509-SAN SWAP 256 MIN CMOVE
            DROP                          \ done with this extension
        ELSE
            2DROP DROP
        THEN
        \ Advance to next extension in outer SEQUENCE
        DER-SKIP                          \ skip this ext SEQUENCE
    REPEAT DROP
;

\ X509-PARSE ( cert clen -- flag )
\   Parse a DER-encoded X.509 certificate.
\   Fills _X509-PUBKEY, _X509-PUBKEY-ALGO, _X509-SIG, _X509-SAN, etc.
\   Returns 0 on success, -1 on error.
VARIABLE _XP-CERT
VARIABLE _XP-CLEN
VARIABLE _XP-TBS
VARIABLE _XP-TBSLEN

: X509-PARSE ( cert clen -- flag )
    _XP-CLEN !  _XP-CERT !
    0 _X509-SAN-LEN !
    0 _X509-PUBKEY-LEN !
    0 _X509-SIG-LEN !
    \ Outermost SEQUENCE
    _XP-CERT @ C@ 48 <> IF -1 EXIT THEN     \ must be SEQUENCE (0x30)
    \ First child of outer SEQUENCE = tbsCertificate SEQUENCE tag
    _XP-CERT @ DER-NEXT DROP                 \ ( val-addr val-len )
    DROP                                     \ ( val-addr ) = tbs tag start
    _X509-TBS-PTR !                          \ store; stack clean
    \ Get TBS total raw size (tag + length + content)
    _X509-TBS-PTR @ DER-NEXT                 \ tbs-val tbs-len after-tbs
    NIP                                      \ tbs-val after-tbs
    _X509-TBS-PTR @ - _X509-TBS-LEN !       \ TBS raw len = after - start
    DROP                                     \ clean stack (tbs-val not needed here)
    \ Hash tbsCertificate for signature verification later
    _X509-TBS-PTR @ _X509-TBS-LEN @ _X509-TBS-HASH SHA256
    IF -1 EXIT THEN
    \ Walk inside tbsCertificate
    _X509-TBS-PTR @ DER-ENTER DROP           \ tbs contents start
    \ Field 0: version [0] EXPLICIT — skip if present (tag=0xA0)
    DUP C@ 160 = IF DER-SKIP THEN           \ skip [0] version
    \ Field 1: serialNumber INTEGER — skip
    DER-SKIP
    \ Field 2: signature algorithm SEQUENCE — skip (we use outer sig alg)
    DER-SKIP
    \ Field 3: issuer SEQUENCE — skip
    DER-SKIP
    \ Field 4: validity SEQUENCE — skip (Phase 2 will check dates)
    DER-SKIP
    \ Field 5: subject SEQUENCE — skip (hostname check uses SAN)
    DER-SKIP
    \ Field 6: subjectPublicKeyInfo SEQUENCE — PARSE
    DUP C@ 48 <> IF DROP -1 EXIT THEN       \ must be SEQUENCE
    DUP DER-ENTER                            \ ( pos spki-val spki-len )
    X509-PARSE-SPKI                          \ ( pos algo )
    _X509-PUBKEY-ALGO !                      \ ( pos )
    DER-SKIP                                 \ advance past SPKI
    \ Fields 7+: extensions [3] EXPLICIT — optional
    DUP C@ 163 = IF                          \ tag = 0xA3 = [3] EXPLICIT
        DER-ENTER                            \ ( ext-outer-val ext-outer-len )
        DROP                                 \ inner SEQUENCE of extensions
        DUP C@ 48 = IF
            DER-ENTER                        \ ( ext-seq-val ext-seq-len )
            X509-PARSE-EXTENSIONS
        ELSE
            DROP
        THEN
    ELSE
        DROP
    THEN
    _X509-PUBKEY-ALGO @ 0= IF -1 ELSE 0 THEN
;

\ X509-CHECK-HOST ( hostname hlen -- flag )
\   Verify hostname against extracted SAN dNSNames.
\   Returns 0 if matched, -1 if no match found.
\   Supports wildcard *.example.com matching (leftmost label only).
VARIABLE _XCH-HOST
VARIABLE _XCH-HLEN

VARIABLE _DNV-A
VARIABLE _DNV-U
VARIABLE _DNV-WILDCARD
VARIABLE _DNV-LABEL-U
VARIABLE _DNV-DOTS

: _DNV-ALNUM? ( c -- flag )
    DUP 65 91 WITHIN OVER 97 123 WITHIN OR SWAP 48 58 WITHIN OR ;

: DNS-NAME-VALID? ( addr len allow-wildcard -- flag )
    _DNV-WILDCARD ! _DNV-U ! _DNV-A !
    _DNV-U @ 1 < _DNV-U @ DNS-NAME-MAX > OR IF FALSE EXIT THEN
    0 _DNV-LABEL-U ! 0 _DNV-DOTS !
    _DNV-U @ 0 DO
        _DNV-A @ I + C@
        DUP 46 = IF
            DROP
            _DNV-LABEL-U @ 0= IF FALSE UNLOOP EXIT THEN
            _DNV-A @ I + 1- C@ 45 = IF FALSE UNLOOP EXIT THEN
            0 _DNV-LABEL-U ! 1 _DNV-DOTS +!
        ELSE
            DUP 42 = IF
                DROP
                _DNV-WILDCARD @ 0= I 0<> OR IF FALSE UNLOOP EXIT THEN
                _DNV-U @ 3 < _DNV-A @ 1+ C@ 46 <> OR IF
                    FALSE UNLOOP EXIT
                THEN
            ELSE
                DUP _DNV-ALNUM? SWAP 45 = OR 0= IF FALSE UNLOOP EXIT THEN
                _DNV-LABEL-U @ 0= _DNV-A @ I + C@ 45 = AND IF
                    FALSE UNLOOP EXIT
                THEN
            THEN
            1 _DNV-LABEL-U +!
            _DNV-LABEL-U @ 63 > IF FALSE UNLOOP EXIT THEN
        THEN
    LOOP
    _DNV-LABEL-U @ 0= IF FALSE EXIT THEN
    _DNV-A @ _DNV-U @ + 1- C@ 45 = IF FALSE EXIT THEN
    _DNV-A @ C@ 42 = _DNV-DOTS @ 2 < AND IF FALSE EXIT THEN
    TRUE ;

: _XCH-LOWER ( c -- c )
    DUP 65 91 WITHIN IF 32 + THEN ;

\ _XCH-IEQUAL ( a1 a2 len -- flag )  case-insensitive byte compare
: _XCH-IEQUAL ( a1 a2 len -- flag )
    0 DO
        OVER I + C@ _XCH-LOWER
        OVER I + C@ _XCH-LOWER
        <> IF 2DROP FALSE UNLOOP EXIT THEN
    LOOP
    2DROP TRUE
;

\ _XCH-EXACT? ( dns-addr dns-len -- flag )  exact match against _XCH-HOST
: _XCH-EXACT? ( addr len -- flag )
    DUP _XCH-HLEN @ <> IF 2DROP FALSE EXIT THEN
    _XCH-HOST @ SWAP _XCH-IEQUAL
;

\ _XCH-WILDCARD? ( dns-addr dns-len -- flag )
\   Match "*.suffix" against hostname.  dns must start with "*.".
\   Matches if hostname has at least one dot and suffix after first dot matches.
VARIABLE _XCW-DPTR
VARIABLE _XCW-DLEN

: _XCH-WILDCARD? ( addr len -- flag )
    _XCW-DLEN !  _XCW-DPTR !
    \ Must start with "*." and have at least 3 chars
    _XCW-DLEN @ 3 < IF FALSE EXIT THEN
    _XCW-DPTR @ C@ 42 <> IF FALSE EXIT THEN    \ '*'
    _XCW-DPTR @ 1+ C@ 46 <> IF FALSE EXIT THEN \ '.'
    \ Find first '.' in hostname
    _XCH-HLEN @ 0 DO
        _XCH-HOST @ I + C@ 46 = IF
            \ Hostname suffix starts at I+1
            _XCH-HLEN @ I 1+ -                  \ suffix-len
            _XCW-DLEN @ 2 -                      \ dns-suffix-len (skip "*.")
            <> IF FALSE UNLOOP EXIT THEN
            _XCH-HOST @ I 1+  +                  \ host-suffix-addr
            _XCW-DPTR @ 2 +                      \ dns-suffix-addr
            _XCH-HLEN @ I 1+ -                   \ len
            _XCH-IEQUAL UNLOOP EXIT
        THEN
    LOOP
    FALSE                                        \ no dot in hostname
;

: X509-CHECK-HOST ( hostname hlen -- flag )
    _XCH-HLEN !  _XCH-HOST !
    _X509-SAN-LEN @ 0= IF -1 EXIT THEN
    \ Walk SAN — may be a bare SEQUENCE or the raw extension value
    _X509-SAN
    _X509-SAN _X509-SAN-LEN @ +                 \ limit
    SWAP                                         \ ( limit pos )
    \ If starts with SEQUENCE tag, enter it
    DUP C@ 48 = IF
        DER-ENTER                                \ ( limit inner-addr inner-len )
        ROT DROP                                 \ ( inner-addr inner-len )
        OVER + SWAP                              \ ( new-limit new-pos )
    THEN
    BEGIN 2DUP > WHILE                           \ ( limit pos )
        DUP C@ 130 = IF                          \ dNSName context [2]
            DUP DER-NEXT                         \ ( limit pos dns-val dns-len next )
            >R >R >R                             \ R: next dns-len dns-val
            R> R>                                \ ( limit pos dns-val dns-len )
            2DUP _XCH-WILDCARD? IF
                2DROP 2DROP R> DROP 0 EXIT       \ MATCH (wildcard)
            THEN
            _XCH-EXACT? IF
                DROP R> DROP 0 EXIT              \ MATCH (exact)
            THEN
            DROP R>                              \ ( limit next )
        ELSE
            DER-SKIP                             \ skip non-dNSName
        THEN
    REPEAT
    2DROP -1                                     \ no match
;

\ =====================================================================
\  §16.7b.1  Bounded DER and X.509 certificate descriptors
\ =====================================================================
\
\  The original leaf parser above predates hostile-input bounds checking.
\  TLS path validation uses this descriptor parser exclusively.  Descriptor
\  slices borrow the certificate buffer and remain valid for that lifetime.

VARIABLE _DB-A
VARIABLE _DB-LIMIT
VARIABLE _DB-NLEN
VARIABLE _DB-LEN
VARIABLE _DB-VAL
VARIABLE _DB-NEXT
VARIABLE _DB-TAG

: DER-READ ( addr limit -- ior )
    _DB-LIMIT ! _DB-A !
    _DB-A @ 2 + _DB-LIMIT @ > IF -1 EXIT THEN
    _DB-A @ C@ DUP _DB-TAG ! 31 AND 31 = IF -1 EXIT THEN
    _DB-A @ 1+ C@ DUP 128 < IF
        _DB-LEN ! 0 _DB-NLEN !
    ELSE
        DUP 128 = IF DROP -1 EXIT THEN
        127 AND DUP 0= OVER 4 > OR IF DROP -1 EXIT THEN
        DUP _DB-NLEN !
        _DB-A @ 2 + OVER + _DB-LIMIT @ > IF DROP -1 EXIT THEN
        _DB-A @ 2 + C@ 0= IF DROP -1 EXIT THEN
        0 _DB-LEN !
        0 DO
            _DB-LEN @ 8 LSHIFT
            _DB-A @ 2 + I + C@ OR _DB-LEN !
        LOOP
        _DB-LEN @ 128 < IF -1 EXIT THEN
    THEN
    _DB-A @ 2 + _DB-NLEN @ + DUP _DB-VAL !
    DUP _DB-LIMIT @ > IF DROP -1 EXIT THEN
    _DB-LIMIT @ SWAP - _DB-LEN @ < IF -1 EXIT THEN
    _DB-VAL @ _DB-LEN @ + _DB-NEXT !
    0 ;

0   CONSTANT XC.CERT-A
8   CONSTANT XC.CERT-U
16  CONSTANT XC.TBS-A
24  CONSTANT XC.TBS-U
32  CONSTANT XC.ISSUER-A
40  CONSTANT XC.ISSUER-U
48  CONSTANT XC.SUBJECT-A
56  CONSTANT XC.SUBJECT-U
64  CONSTANT XC.NOT-BEFORE
72  CONSTANT XC.NOT-AFTER
80  CONSTANT XC.PUB-A
88  CONSTANT XC.PUB-U
96  CONSTANT XC.PUB-ALGO
104 CONSTANT XC.SIG-A
112 CONSTANT XC.SIG-U
120 CONSTANT XC.SIG-ALGO
128 CONSTANT XC.SAN-A
136 CONSTANT XC.SAN-U
144 CONSTANT XC.FLAGS
152 CONSTANT XC.PATH-LEN
160 CONSTANT XC.KEY-USAGE
168 CONSTANT XC.EKU
176 CONSTANT XC.SKI-A
184 CONSTANT XC.SKI-U
192 CONSTANT XC.AKI-A
200 CONSTANT XC.AKI-U
208 CONSTANT XC.PUB-E-A    \ an RSA key's public exponent, big-endian
216 CONSTANT XC.PUB-E-U
224 CONSTANT XC.SPKI-A     \ the whole SubjectPublicKeyInfo
232 CONSTANT XC.SPKI-U
240 CONSTANT XC.NC-A       \ the NameConstraints value, or 0
248 CONSTANT XC.NC-U
256 CONSTANT /X509-CERT

1   CONSTANT XCF-CA
2   CONSTANT XCF-BC-SEEN
4   CONSTANT XCF-KU-SEEN
8   CONSTANT XCF-EKU-SEEN
16  CONSTANT XCF-SAN-SEEN
32  CONSTANT XCF-UNKNOWN-CRITICAL
64  CONSTANT XCF-NC-SEEN

1 CONSTANT XEKU-SERVER-AUTH
2 CONSTANT XEKU-ANY

: X509-CERT-INIT ( cert -- )
    DUP /X509-CERT 0 FILL
    -1 SWAP XC.PATH-LEN + ! ;

: _XC-FLAG+ ( flag cert -- )
    XC.FLAGS + DUP @ ROT OR SWAP ! ;

VARIABLE _XTD-OK
VARIABLE _XTD-YEAR
VARIABLE _XTD-MON
VARIABLE _XTD-DAY
VARIABLE _XTD-HOUR
VARIABLE _XTD-MIN
VARIABLE _XTD-SEC
VARIABLE _XTD-DAYS

: _XTD-DIGIT ( addr -- n )
    C@ 48 - DUP 0< OVER 9 > OR IF DROP 0 0 _XTD-OK ! THEN ;

: _XTD-2 ( addr -- n )
    DUP _XTD-DIGIT 10 * SWAP 1+ _XTD-DIGIT + ;

: _XTD-4 ( addr -- n )
    DUP _XTD-2 100 * SWAP 2 + _XTD-2 + ;

: _XTD-LEAP? ( year -- flag )
    DUP 400 MOD 0= IF DROP TRUE EXIT THEN
    DUP 100 MOD 0= IF DROP FALSE EXIT THEN
    4 MOD 0= ;

: _XTD-MONTH-DAYS ( month year -- days )
    SWAP
    DUP 2 = IF DROP _XTD-LEAP? IF 29 ELSE 28 THEN EXIT THEN
    DUP 4 = OVER 6 = OR OVER 9 = OR SWAP 11 = OR
    IF DROP 30 ELSE DROP 31 THEN ;

: X509-TIME-PARSE ( value len tag -- epoch-seconds ior )
    >R 1 _XTD-OK !
    R@ 23 = IF
        DUP 13 <> IF R> DROP 2DROP 0 -1 EXIT THEN
        OVER 12 + C@ 90 <> IF R> DROP 2DROP 0 -1 EXIT THEN
        OVER _XTD-2 DUP 50 >= IF 1900 + ELSE 2000 + THEN
        _XTD-YEAR !
        OVER 2 + _XTD-2 _XTD-MON !
        OVER 4 + _XTD-2 _XTD-DAY !
        OVER 6 + _XTD-2 _XTD-HOUR !
        OVER 8 + _XTD-2 _XTD-MIN !
        OVER 10 + _XTD-2 _XTD-SEC !
    ELSE
        R@ 24 <> IF R> DROP 2DROP 0 -1 EXIT THEN
        DUP 15 <> IF R> DROP 2DROP 0 -1 EXIT THEN
        OVER 14 + C@ 90 <> IF R> DROP 2DROP 0 -1 EXIT THEN
        OVER _XTD-4 _XTD-YEAR !
        OVER 4 + _XTD-2 _XTD-MON !
        OVER 6 + _XTD-2 _XTD-DAY !
        OVER 8 + _XTD-2 _XTD-HOUR !
        OVER 10 + _XTD-2 _XTD-MIN !
        OVER 12 + _XTD-2 _XTD-SEC !
    THEN
    R> DROP 2DROP
    _XTD-OK @ 0= IF 0 -1 EXIT THEN
    _XTD-YEAR @ 1950 < _XTD-YEAR @ 9999 > OR IF 0 -1 EXIT THEN
    _XTD-MON @ 1 < _XTD-MON @ 12 > OR IF 0 -1 EXIT THEN
    _XTD-DAY @ 1 < IF 0 -1 EXIT THEN
    _XTD-MON @ _XTD-YEAR @ _XTD-MONTH-DAYS
    _XTD-DAY @ < IF 0 -1 EXIT THEN
    _XTD-HOUR @ 23 > _XTD-MIN @ 59 > OR _XTD-SEC @ 59 > OR
    IF 0 -1 EXIT THEN
    0 _XTD-DAYS !
    _XTD-YEAR @ 1970 >= IF
        _XTD-YEAR @ 1970 ?DO
            I _XTD-LEAP? IF 366 ELSE 365 THEN _XTD-DAYS +!
        LOOP
    ELSE
        1970 _XTD-YEAR @ ?DO
            I _XTD-LEAP? IF 366 ELSE 365 THEN NEGATE _XTD-DAYS +!
        LOOP
    THEN
    _XTD-MON @ 1 ?DO
        I _XTD-YEAR @ _XTD-MONTH-DAYS _XTD-DAYS +!
    LOOP
    _XTD-DAY @ 1- _XTD-DAYS +!
    _XTD-DAYS @ 86400 *
    _XTD-HOUR @ 3600 * + _XTD-MIN @ 60 * + _XTD-SEC @ + 0 ;

CREATE OID-BASIC-CONSTRAINTS 85 C, 29 C, 19 C,
3 CONSTANT /OID-BASIC-CONSTRAINTS
CREATE OID-KEY-USAGE 85 C, 29 C, 15 C,
3 CONSTANT /OID-KEY-USAGE
CREATE OID-EXT-KEY-USAGE 85 C, 29 C, 37 C,
3 CONSTANT /OID-EXT-KEY-USAGE
CREATE OID-SUBJECT-KEY-ID 85 C, 29 C, 14 C,
3 CONSTANT /OID-SUBJECT-KEY-ID
CREATE OID-AUTHORITY-KEY-ID 85 C, 29 C, 35 C,
3 CONSTANT /OID-AUTHORITY-KEY-ID
CREATE OID-SERVER-AUTH 43 C, 6 C, 1 C, 5 C, 5 C, 7 C, 3 C, 1 C,
8 CONSTANT /OID-SERVER-AUTH
CREATE OID-ANY-EKU 85 C, 29 C, 37 C, 0 C,
4 CONSTANT /OID-ANY-EKU
CREATE OID-NAME-CONSTRAINTS 85 C, 29 C, 30 C,
3 CONSTANT /OID-NAME-CONSTRAINTS
CREATE OID-ECDSA-SHA384 42 C, 134 C, 72 C, 206 C, 61 C, 4 C, 3 C, 3 C,
8 CONSTANT /OID-ECDSA-SHA384
CREATE OID-RSA-SHA384    42 C, 134 C, 72 C, 134 C, 247 C, 13 C, 1 C, 1 C, 12 C,
9 CONSTANT /OID-RSA-SHA384
CREATE OID-RSA-SHA512    42 C, 134 C, 72 C, 134 C, 247 C, 13 C, 1 C, 1 C, 13 C,
9 CONSTANT /OID-RSA-SHA512
CREATE OID-P384 43 C, 129 C, 4 C, 0 C, 34 C,
5 CONSTANT /OID-P384

\ Signature algorithms, by their TLS SignatureScheme values.  Any other
\ well-formed AlgorithmIdentifier parses as X509-SIG-OTHER, which no
\ check accepts: a trust anchor's own signature, which nothing checks, may
\ use any algorithm.
0    CONSTANT X509-SIG-OTHER
1025 CONSTANT X509-SIG-RSA-SHA256
1281 CONSTANT X509-SIG-RSA-SHA384
1537 CONSTANT X509-SIG-RSA-SHA512
1027 CONSTANT X509-SIG-ECDSA-SHA256
1283 CONSTANT X509-SIG-ECDSA-SHA384

\ Public key types.  An RSA key's modulus is a whole number of bytes from
\ 2048 to 8192 bits and its exponent odd, from 3 to below 2^33, the
\ largest BoringSSL accepts.  An EC key is an uncompressed P-256 or P-384
\ point.
1 CONSTANT X509-KEY-RSA
2 CONSTANT X509-KEY-P256
3 CONSTANT X509-KEY-P384
256  CONSTANT X509-RSA-MIN-BYTES
1024 CONSTANT X509-RSA-MAX-BYTES
-2   CONSTANT X509-PARSE-UNSUPPORTED

VARIABLE _XCB-A
VARIABLE _XCB-B
VARIABLE _XCB-U

: _XC-BYTES= ( a b len -- flag )
    _XCB-U ! _XCB-B ! _XCB-A !
    _XCB-U @ 0 DO
        _XCB-A @ I + C@ _XCB-B @ I + C@ <> IF FALSE UNLOOP EXIT THEN
    LOOP TRUE ;

: _XC-SLICE= ( a1 u1 a2 u2 -- flag )
    ROT OVER <> IF 2DROP DROP FALSE EXIT THEN
    _XC-BYTES= ;

VARIABLE _XA-POS
VARIABLE _XA-LIMIT
VARIABLE _XA-END
VARIABLE _XA-NEXT
VARIABLE _XA-AFTER-OID
VARIABLE _XA-OID-A
VARIABLE _XA-OID-U

: _XA-OID? ( oid oid-u -- flag )
    _XA-OID-A @ _XA-OID-U @ X509-OID-MATCH ;

\ The parameters after the OID are exactly one NULL.
: _XA-NULL-PARAMS? ( -- flag )
    _XA-AFTER-OID @ _XA-END @ DER-READ IF FALSE EXIT THEN
    _DB-TAG @ 5 = _DB-LEN @ 0= AND _DB-NEXT @ _XA-END @ = AND ;

\ X509-PARSE-ALG ( item limit -- algo ior )
\   Parse one AlgorithmIdentifier, an OID and at most one parameter
\   element.  The algorithms the verifier checks must carry exactly their
\   standard parameters: a NULL for RSA PKCS#1 v1.5 (RFC 4055), none for
\   ECDSA (RFC 5758).  _XA-NEXT holds the address after the identifier.
: X509-PARSE-ALG ( item limit -- algo ior )
    _XA-LIMIT ! _XA-POS !
    _XA-POS @ _XA-LIMIT @ DER-READ IF 0 -1 EXIT THEN
    _DB-TAG @ 48 <> IF 0 -1 EXIT THEN
    _DB-VAL @ _DB-LEN @ + _XA-END !
    _DB-NEXT @ _XA-NEXT !
    _DB-VAL @ _XA-END @ DER-READ IF 0 -1 EXIT THEN
    _DB-TAG @ 6 <> _DB-LEN @ 0= OR IF 0 -1 EXIT THEN
    _DB-VAL @ _XA-OID-A ! _DB-LEN @ _XA-OID-U !
    _DB-NEXT @ _XA-AFTER-OID !
    _XA-AFTER-OID @ _XA-END @ <> IF
        _XA-AFTER-OID @ _XA-END @ DER-READ IF 0 -1 EXIT THEN
        _DB-NEXT @ _XA-END @ <> IF 0 -1 EXIT THEN
    THEN
    OID-ECDSA-SHA256 /OID-ECDSA-SHA256 _XA-OID? IF
        _XA-AFTER-OID @ _XA-END @ <> IF 0 -1 EXIT THEN
        X509-SIG-ECDSA-SHA256 0 EXIT
    THEN
    OID-ECDSA-SHA384 /OID-ECDSA-SHA384 _XA-OID? IF
        _XA-AFTER-OID @ _XA-END @ <> IF 0 -1 EXIT THEN
        X509-SIG-ECDSA-SHA384 0 EXIT
    THEN
    OID-RSA-SHA256 /OID-RSA-SHA256 _XA-OID? IF
        _XA-NULL-PARAMS? 0= IF 0 -1 EXIT THEN
        X509-SIG-RSA-SHA256 0 EXIT
    THEN
    OID-RSA-SHA384 /OID-RSA-SHA384 _XA-OID? IF
        _XA-NULL-PARAMS? 0= IF 0 -1 EXIT THEN
        X509-SIG-RSA-SHA384 0 EXIT
    THEN
    OID-RSA-SHA512 /OID-RSA-SHA512 _XA-OID? IF
        _XA-NULL-PARAMS? 0= IF 0 -1 EXIT THEN
        X509-SIG-RSA-SHA512 0 EXIT
    THEN
    X509-SIG-OTHER 0 ;

VARIABLE _XS-POS
VARIABLE _XS-LIMIT
VARIABLE _XS-END
VARIABLE _XS-NEXT
VARIABLE _XS-ALG-END
VARIABLE _XS-ALG-NEXT
VARIABLE _XS-CERT
VARIABLE _XS-RSA-END
VARIABLE _XS-BITS-A
VARIABLE _XS-BITS-U
VARIABLE _XS-INT-A
VARIABLE _XS-INT-U
VARIABLE _XS-KEY

\ The subjectPublicKey BIT STRING, with no unused bits, ends the SPKI.
: _XS-BITS ( -- ior )
    _XS-ALG-NEXT @ _XS-END @ DER-READ IF -1 EXIT THEN
    _DB-TAG @ 3 <> _DB-LEN @ 1 < OR IF -1 EXIT THEN
    _DB-VAL @ C@ 0<> _DB-NEXT @ _XS-END @ <> OR IF -1 EXIT THEN
    _DB-VAL @ 1+ _XS-BITS-A !  _DB-LEN @ 1- _XS-BITS-U !  0 ;

\ The INTEGER just read is positive and minimally encoded; its magnitude,
\ without a sign byte, goes to _XS-INT-A and _XS-INT-U.
: _XS-POSITIVE ( -- ior )
    _DB-TAG @ 2 <> _DB-LEN @ 0= OR IF -1 EXIT THEN
    _DB-VAL @ C@ 128 AND IF -1 EXIT THEN
    _DB-VAL @ C@ 0= IF
        _DB-LEN @ 1 = IF -1 EXIT THEN
        _DB-VAL @ 1+ C@ 128 AND 0= IF -1 EXIT THEN
        _DB-VAL @ 1+ _XS-INT-A !  _DB-LEN @ 1- _XS-INT-U !  0 EXIT
    THEN
    _DB-VAL @ _XS-INT-A !  _DB-LEN @ _XS-INT-U !  0 ;

\ The parsed RSA key is a key at all: an odd modulus and an odd exponent of
\ at least 3.
: _XS-RSA-VALID? ( -- flag )
    _XS-CERT @ XC.PUB-A + @ _XS-CERT @ XC.PUB-U + @ + 1- C@ 1 AND 0= IF
        FALSE EXIT
    THEN
    _XS-CERT @ XC.PUB-E-A + @ _XS-CERT @ XC.PUB-E-U + @ + 1- C@ 1 AND 0= IF
        FALSE EXIT
    THEN
    _XS-CERT @ XC.PUB-E-U + @ 1 > IF TRUE EXIT THEN
    _XS-CERT @ XC.PUB-E-A + @ C@ 3 >= ;

\ ... and in the profile: a modulus of whole bytes from 2048 to 8192 bits,
\ an exponent below 2^33.
: _XS-RSA-PROFILE? ( -- flag )
    _XS-CERT @ XC.PUB-U + @ DUP X509-RSA-MIN-BYTES < SWAP
    X509-RSA-MAX-BYTES > OR IF FALSE EXIT THEN
    _XS-CERT @ XC.PUB-A + @ C@ 128 AND 0= IF FALSE EXIT THEN
    _XS-CERT @ XC.PUB-E-U + @ DUP 5 > IF DROP FALSE EXIT THEN
    5 = IF _XS-CERT @ XC.PUB-E-A + @ C@ 1 > IF FALSE EXIT THEN THEN
    TRUE ;

\ rsaEncryption: exactly a NULL parameter, and a DER RSAPublicKey filling
\ the BIT STRING.
: _XS-RSA ( -- next ior )
    _DB-NEXT @ _XS-ALG-END @ DER-READ IF _XS-POS @ -1 EXIT THEN
    _DB-TAG @ 5 <> _DB-LEN @ 0<> OR _DB-NEXT @ _XS-ALG-END @ <> OR
    IF _XS-POS @ -1 EXIT THEN
    _XS-BITS IF _XS-POS @ -1 EXIT THEN
    _XS-BITS-A @ _XS-BITS-U @ + _XS-RSA-END !
    _XS-BITS-A @ _XS-RSA-END @ DER-READ IF _XS-POS @ -1 EXIT THEN
    _DB-TAG @ 48 <> _DB-NEXT @ _XS-RSA-END @ <> OR
    IF _XS-POS @ -1 EXIT THEN
    _DB-VAL @ _DB-LEN @ + _XS-RSA-END !
    _DB-VAL @ _XS-RSA-END @ DER-READ IF _XS-POS @ -1 EXIT THEN
    _XS-POSITIVE IF _XS-POS @ -1 EXIT THEN
    _XS-INT-A @ _XS-CERT @ XC.PUB-A + !
    _XS-INT-U @ _XS-CERT @ XC.PUB-U + !
    _DB-NEXT @ _XS-RSA-END @ DER-READ IF _XS-POS @ -1 EXIT THEN
    _XS-POSITIVE IF _XS-POS @ -1 EXIT THEN
    _DB-NEXT @ _XS-RSA-END @ <> IF _XS-POS @ -1 EXIT THEN
    _XS-INT-A @ _XS-CERT @ XC.PUB-E-A + !
    _XS-INT-U @ _XS-CERT @ XC.PUB-E-U + !
    _XS-RSA-VALID? 0= IF _XS-POS @ -1 EXIT THEN
    _XS-RSA-PROFILE? 0= IF _XS-NEXT @ X509-PARSE-UNSUPPORTED EXIT THEN
    X509-KEY-RSA _XS-CERT @ XC.PUB-ALGO + !
    _XS-NEXT @ 0 ;

\ id-ecPublicKey with a named P-256 or P-384 curve and an uncompressed
\ point of that curve's length.
: _XS-EC ( -- next ior )
    _DB-NEXT @ _XS-ALG-END @ DER-READ IF _XS-POS @ -1 EXIT THEN
    _DB-NEXT @ _XS-ALG-END @ <> IF _XS-POS @ -1 EXIT THEN
    0 _XS-KEY !
    _DB-TAG @ 6 = IF
        _DB-VAL @ _DB-LEN @ OID-P256 /OID-P256 X509-OID-MATCH IF
            X509-KEY-P256 _XS-KEY !
        THEN
        _DB-VAL @ _DB-LEN @ OID-P384 /OID-P384 X509-OID-MATCH IF
            X509-KEY-P384 _XS-KEY !
        THEN
    THEN
    _XS-BITS IF _XS-POS @ -1 EXIT THEN
    _XS-KEY @ 0= IF _XS-NEXT @ X509-PARSE-UNSUPPORTED EXIT THEN
    _XS-BITS-U @ _XS-KEY @ X509-KEY-P256 = IF 65 ELSE 97 THEN <>
    _XS-BITS-A @ C@ 4 <> OR IF _XS-NEXT @ X509-PARSE-UNSUPPORTED EXIT THEN
    _XS-BITS-A @ _XS-CERT @ XC.PUB-A + !
    _XS-BITS-U @ _XS-CERT @ XC.PUB-U + !
    _XS-KEY @ _XS-CERT @ XC.PUB-ALGO + !
    _XS-NEXT @ 0 ;

\ X509-PARSE-SPKI-DESC ( item limit cert -- next ior )
\   Parse a SubjectPublicKeyInfo into the descriptor.  A well-formed key of
\   another algorithm, curve or size answers X509-PARSE-UNSUPPORTED.
: X509-PARSE-SPKI-DESC ( item limit cert -- next ior )
    _XS-CERT ! _XS-LIMIT ! _XS-POS !
    _XS-POS @ _XS-LIMIT @ DER-READ IF _XS-POS @ -1 EXIT THEN
    _DB-TAG @ 48 <> IF _XS-POS @ -1 EXIT THEN
    _DB-VAL @ _DB-LEN @ + _XS-END !
    _DB-NEXT @ _XS-NEXT !
    _XS-POS @ _XS-CERT @ XC.SPKI-A + !
    _XS-NEXT @ _XS-POS @ - _XS-CERT @ XC.SPKI-U + !
    _DB-VAL @ _XS-END @ DER-READ IF _XS-POS @ -1 EXIT THEN
    _DB-TAG @ 48 <> IF _XS-POS @ -1 EXIT THEN
    _DB-VAL @ _DB-LEN @ + _XS-ALG-END !
    _DB-NEXT @ _XS-ALG-NEXT !
    _DB-VAL @ _XS-ALG-END @ DER-READ IF _XS-POS @ -1 EXIT THEN
    _DB-TAG @ 6 <> IF _XS-POS @ -1 EXIT THEN
    _DB-VAL @ _DB-LEN @ OID-RSA-ENCRYPTION /OID-RSA-ENCRYPTION
    X509-OID-MATCH IF _XS-RSA EXIT THEN
    _DB-VAL @ _DB-LEN @ OID-EC-PUBKEY /OID-EC-PUBKEY
    X509-OID-MATCH IF _XS-EC EXIT THEN
    _XS-BITS IF _XS-POS @ -1 EXIT THEN
    _XS-NEXT @ X509-PARSE-UNSUPPORTED ;

VARIABLE _XE-POS
VARIABLE _XE-LIMIT
VARIABLE _XE-END
VARIABLE _XE-NEXT
VARIABLE _XE-OID-A
VARIABLE _XE-OID-U
VARIABLE _XE-CRITICAL
VARIABLE _XE-V-A
VARIABLE _XE-V-U
VARIABLE _XE-CERT

: _XE-SEEN? ( flag -- flag )
    _XE-CERT @ XC.FLAGS + @ AND 0<> ;

: _XE-BC ( -- ior )
    XCF-BC-SEEN _XE-SEEN? IF -1 EXIT THEN
    XCF-BC-SEEN _XE-CERT @ _XC-FLAG+
    _XE-V-A @ DUP _XE-V-U @ + DER-READ IF -1 EXIT THEN
    _DB-TAG @ 48 <> _DB-NEXT @ _XE-V-A @ _XE-V-U @ + <> OR IF -1 EXIT THEN
    _DB-VAL @ _DB-LEN @ + _XE-END !
    _DB-VAL @ DUP _XE-END @ = IF DROP 0 EXIT THEN
    DUP _XE-END @ DER-READ IF DROP -1 EXIT THEN
    _DB-TAG @ 1 = IF
        _DB-LEN @ 1 <> IF DROP -1 EXIT THEN
        _DB-VAL @ C@ DUP 0<> SWAP 255 <> AND IF DROP -1 EXIT THEN
        _DB-VAL @ C@ IF XCF-CA _XE-CERT @ _XC-FLAG+ THEN
        DROP _DB-NEXT @
    THEN
    DUP _XE-END @ = IF DROP 0 EXIT THEN
    DUP _XE-END @ DER-READ IF DROP -1 EXIT THEN
    _DB-TAG @ 2 <> _DB-LEN @ 0= OR _DB-LEN @ 4 > OR IF DROP -1 EXIT THEN
    _DB-VAL @ C@ 128 AND IF DROP -1 EXIT THEN
    _XE-CERT @ XC.FLAGS + @ XCF-CA AND 0= IF DROP -1 EXIT THEN
    0 _DB-LEN @ 0 DO 8 LSHIFT _DB-VAL @ I + C@ OR LOOP
    _XE-CERT @ XC.PATH-LEN + !
    _DB-NEXT @ _XE-END @ <> IF DROP -1 EXIT THEN
    DROP 0 ;

: _XE-KU ( -- ior )
    XCF-KU-SEEN _XE-SEEN? IF -1 EXIT THEN
    XCF-KU-SEEN _XE-CERT @ _XC-FLAG+
    _XE-V-A @ DUP _XE-V-U @ + DER-READ IF -1 EXIT THEN
    _DB-TAG @ 3 <> _DB-LEN @ 2 < OR IF -1 EXIT THEN
    _DB-NEXT @ _XE-V-A @ _XE-V-U @ + <> IF -1 EXIT THEN
    _DB-VAL @ C@ 7 > IF -1 EXIT THEN
    _DB-VAL @ _DB-LEN @ + 1- C@
    1 _DB-VAL @ C@ LSHIFT 1- AND IF -1 EXIT THEN
    _DB-VAL @ 1+ C@ _XE-CERT @ XC.KEY-USAGE + ! 0 ;

: _XE-EKU ( -- ior )
    XCF-EKU-SEEN _XE-SEEN? IF -1 EXIT THEN
    XCF-EKU-SEEN _XE-CERT @ _XC-FLAG+
    _XE-V-A @ DUP _XE-V-U @ + DER-READ IF -1 EXIT THEN
    _DB-TAG @ 48 <> _DB-NEXT @ _XE-V-A @ _XE-V-U @ + <> OR IF -1 EXIT THEN
    _DB-VAL @ _DB-LEN @ + _XE-END ! _DB-VAL @
    BEGIN DUP _XE-END @ < WHILE
        DUP _XE-END @ DER-READ IF DROP -1 EXIT THEN
        _DB-TAG @ 6 <> IF DROP -1 EXIT THEN
        _DB-VAL @ _DB-LEN @ OID-SERVER-AUTH /OID-SERVER-AUTH
        X509-OID-MATCH IF
            _XE-CERT @ XC.EKU + DUP @ XEKU-SERVER-AUTH OR SWAP !
        THEN
        _DB-VAL @ _DB-LEN @ OID-ANY-EKU /OID-ANY-EKU
        X509-OID-MATCH IF
            _XE-CERT @ XC.EKU + DUP @ XEKU-ANY OR SWAP !
        THEN
        DROP _DB-NEXT @
    REPEAT
    _XE-END @ <> IF -1 ELSE 0 THEN ;

: _XE-SAN ( -- ior )
    XCF-SAN-SEEN _XE-SEEN? IF -1 EXIT THEN
    XCF-SAN-SEEN _XE-CERT @ _XC-FLAG+
    _XE-V-A @ DUP _XE-V-U @ + DER-READ IF -1 EXIT THEN
    _DB-TAG @ 48 <> _DB-NEXT @ _XE-V-A @ _XE-V-U @ + <> OR IF -1 EXIT THEN
    _DB-VAL @ _XE-CERT @ XC.SAN-A + !
    _DB-LEN @ _XE-CERT @ XC.SAN-U + ! 0 ;

: _XE-SKI ( -- ior )
    _XE-CERT @ XC.SKI-A + @ IF -1 EXIT THEN
    _XE-V-A @ DUP _XE-V-U @ + DER-READ IF -1 EXIT THEN
    _DB-TAG @ 4 <> _DB-LEN @ 0= OR IF -1 EXIT THEN
    _DB-NEXT @ _XE-V-A @ _XE-V-U @ + <> IF -1 EXIT THEN
    _DB-VAL @ _XE-CERT @ XC.SKI-A + !
    _DB-LEN @ _XE-CERT @ XC.SKI-U + ! 0 ;

: _XE-AKI ( -- ior )
    _XE-CERT @ XC.AKI-A + @ IF -1 EXIT THEN
    _XE-V-A @ DUP _XE-V-U @ + DER-READ IF -1 EXIT THEN
    _DB-TAG @ 48 <> _DB-NEXT @ _XE-V-A @ _XE-V-U @ + <> OR IF -1 EXIT THEN
    _DB-VAL @ _DB-LEN @ + _XE-END ! _DB-VAL @
    BEGIN DUP _XE-END @ < WHILE
        DUP _XE-END @ DER-READ IF DROP -1 EXIT THEN
        _DB-TAG @ 128 = IF
            _DB-VAL @ _XE-CERT @ XC.AKI-A + !
            _DB-LEN @ _XE-CERT @ XC.AKI-U + ! DROP 0 EXIT
        THEN
        DROP _DB-NEXT @
    REPEAT
    DROP 0 ;

\ --- NameConstraints (RFC 5280 section 4.2.1.10) ---
\ A NameConstraints value holds a permitted set [0], an excluded set [1] or
\ both, in that order, each a nonempty list of GeneralSubtrees.  A subtree
\ is one base GeneralName; DER leaves out minimum's default, and RFC 5280
\ forbids maximum.  An IP address base is an address and mask of four or
\ sixteen bytes each, and a directory name base one Name.
VARIABLE _XNV-END
VARIABLE _XNV-POS
VARIABLE _XNV-SEEN
VARIABLE _XNV-SET-END
VARIABLE _XNV-SUB-END

\ _DB-* holds a GeneralName of a known form, constructed where it must be.
: _XNV-FORM? ( -- flag )
    _DB-TAG @ 192 AND 128 <> IF FALSE EXIT THEN
    _DB-TAG @ 31 AND DUP 8 > IF DROP FALSE EXIT THEN
    DUP 0= OVER 3 = OR OVER 4 = OR SWAP 5 = OR
    _DB-TAG @ 32 AND 0<> = ;

\ One GeneralSubtree at pos: a base and nothing after it.
: _XNV-SUBTREE? ( pos limit -- next flag )
    DER-READ IF 0 FALSE EXIT THEN
    _DB-TAG @ 48 <> IF 0 FALSE EXIT THEN
    _DB-NEXT @ >R
    _DB-VAL @ DUP _DB-LEN @ + DUP _XNV-SUB-END !
    DER-READ IF R> FALSE EXIT THEN
    _DB-NEXT @ _XNV-SUB-END @ <> IF R> FALSE EXIT THEN
    _XNV-FORM? 0= IF R> FALSE EXIT THEN
    _DB-TAG @ 31 AND 7 = IF
        _DB-LEN @ DUP 8 <> SWAP 32 <> AND IF R> FALSE EXIT THEN
    THEN
    _DB-TAG @ 31 AND 4 = IF
        _DB-VAL @ DUP _DB-LEN @ + DUP >R DER-READ
        IF R> DROP R> FALSE EXIT THEN
        _DB-TAG @ 48 <> _DB-NEXT @ R> <> OR IF R> FALSE EXIT THEN
    THEN
    R> TRUE ;

\ The set _DB-* now holds: a nonempty list of subtrees.
: _XNV-SET? ( -- flag )
    _DB-LEN @ 0= IF FALSE EXIT THEN
    _DB-VAL @ DUP _DB-LEN @ + _XNV-SET-END !
    BEGIN DUP _XNV-SET-END @ < WHILE
        _XNV-SET-END @ _XNV-SUBTREE? 0= IF DROP FALSE EXIT THEN
    REPEAT
    _XNV-SET-END @ = ;

\ X509-NC-VALID? ( a u -- flag )
\   a u is a whole NameConstraints value of the form above.
: X509-NC-VALID? ( a u -- flag )
    OVER + DUP _XNV-END !
    DER-READ IF FALSE EXIT THEN
    _DB-TAG @ 48 <> _DB-NEXT @ _XNV-END @ <> OR IF FALSE EXIT THEN
    _DB-VAL @ _DB-LEN @ + _XNV-END !
    0 _XNV-SEEN !
    _DB-VAL @
    BEGIN DUP _XNV-END @ < WHILE
        _XNV-END @ DER-READ IF FALSE EXIT THEN
        _DB-NEXT @ _XNV-POS !
        _DB-TAG @ 160 = IF
            _XNV-SEEN @ IF FALSE EXIT THEN
            1 _XNV-SEEN !
        ELSE
            _DB-TAG @ 161 <> _XNV-SEEN @ 2 AND OR IF FALSE EXIT THEN
            _XNV-SEEN @ 2 OR _XNV-SEEN !
        THEN
        _XNV-SET? 0= IF FALSE EXIT THEN
        _XNV-POS @
    REPEAT
    _XNV-END @ = _XNV-SEEN @ 0<> AND ;

: _XE-NC ( -- ior )
    XCF-NC-SEEN _XE-SEEN? IF -1 EXIT THEN
    XCF-NC-SEEN _XE-CERT @ _XC-FLAG+
    _XE-V-A @ _XE-V-U @ X509-NC-VALID? 0= IF -1 EXIT THEN
    _XE-V-A @ _XE-CERT @ XC.NC-A + !
    _XE-V-U @ _XE-CERT @ XC.NC-U + ! 0 ;

: X509-PARSE-EXT ( item limit cert -- next ior )
    _XE-CERT ! _XE-LIMIT ! _XE-POS ! 0 _XE-CRITICAL !
    _XE-POS @ _XE-LIMIT @ DER-READ IF _XE-POS @ -1 EXIT THEN
    _DB-TAG @ 48 <> IF _XE-POS @ -1 EXIT THEN
    _DB-VAL @ _DB-LEN @ + _XE-END ! _DB-NEXT @ _XE-NEXT !
    _DB-VAL @ _XE-END @ DER-READ IF _XE-POS @ -1 EXIT THEN
    _DB-TAG @ 6 <> IF _XE-POS @ -1 EXIT THEN
    _DB-VAL @ _XE-OID-A ! _DB-LEN @ _XE-OID-U ! _DB-NEXT @
    DUP _XE-END @ < IF
        DUP _XE-END @ DER-READ IF DROP _XE-POS @ -1 EXIT THEN
        _DB-TAG @ 1 = IF
            _DB-LEN @ 1 <> IF DROP _XE-POS @ -1 EXIT THEN
            _DB-VAL @ C@ 255 = IF 1 _XE-CRITICAL ! ELSE
                _DB-VAL @ C@ 0<> IF DROP _XE-POS @ -1 EXIT THEN
            THEN
            DROP _DB-NEXT @
        THEN
    THEN
    DUP _XE-END @ DER-READ IF DROP _XE-POS @ -1 EXIT THEN
    _DB-TAG @ 4 <> IF DROP _XE-POS @ -1 EXIT THEN
    _DB-VAL @ _XE-V-A ! _DB-LEN @ _XE-V-U !
    _DB-NEXT @ _XE-END @ <> IF DROP _XE-POS @ -1 EXIT THEN DROP
    _XE-OID-A @ _XE-OID-U @ OID-BASIC-CONSTRAINTS /OID-BASIC-CONSTRAINTS
    X509-OID-MATCH IF _XE-BC ELSE
    _XE-OID-A @ _XE-OID-U @ OID-KEY-USAGE /OID-KEY-USAGE
    X509-OID-MATCH IF _XE-KU ELSE
    _XE-OID-A @ _XE-OID-U @ OID-EXT-KEY-USAGE /OID-EXT-KEY-USAGE
    X509-OID-MATCH IF _XE-EKU ELSE
    _XE-OID-A @ _XE-OID-U @ OID-SAN /OID-SAN
    X509-OID-MATCH IF _XE-SAN ELSE
    _XE-OID-A @ _XE-OID-U @ OID-SUBJECT-KEY-ID /OID-SUBJECT-KEY-ID
    X509-OID-MATCH IF _XE-SKI ELSE
    _XE-OID-A @ _XE-OID-U @ OID-AUTHORITY-KEY-ID /OID-AUTHORITY-KEY-ID
    X509-OID-MATCH IF _XE-AKI ELSE
    _XE-OID-A @ _XE-OID-U @ OID-NAME-CONSTRAINTS /OID-NAME-CONSTRAINTS
    X509-OID-MATCH IF _XE-NC ELSE
        _XE-CRITICAL @ IF
            XCF-UNKNOWN-CRITICAL _XE-CERT @ _XC-FLAG+ -1
        ELSE 0 THEN
    THEN THEN THEN THEN THEN THEN THEN
    DUP IF DROP _XE-POS @ -1 ELSE DROP _XE-NEXT @ 0 THEN ;

VARIABLE _XDP-CERT-A
VARIABLE _XDP-CERT-U
VARIABLE _XDP-LIMIT
VARIABLE _XDP-OUT
VARIABLE _XDP-OUTER-END
VARIABLE _XDP-TBS-END
VARIABLE _XDP-POS
VARIABLE _XDP-ALG
VARIABLE _XDP-ALG-A
VARIABLE _XDP-ALG-U
VARIABLE _XDP-EXT-SEEN
VARIABLE _XDP-EXT-END
VARIABLE _XDP-AFTER-EXT

: X509-DESC-PARSE ( cert-a cert-u descriptor -- ior )
    _XDP-OUT ! _XDP-CERT-U ! _XDP-CERT-A !
    _XDP-OUT @ X509-CERT-INIT
    _XDP-CERT-U @ 1 < IF -1 EXIT THEN
    _XDP-CERT-A @ _XDP-CERT-U @ +
    DUP _XDP-CERT-A @ U< IF DROP -1 EXIT THEN
    _XDP-LIMIT !
    _XDP-CERT-A @ _XDP-LIMIT @ DER-READ IF -1 EXIT THEN
    _DB-TAG @ 48 <> _DB-NEXT @ _XDP-LIMIT @ <> OR IF -1 EXIT THEN
    _XDP-CERT-A @ _XDP-OUT @ XC.CERT-A + !
    _XDP-CERT-U @ _XDP-OUT @ XC.CERT-U + !
    _DB-VAL @ _DB-LEN @ + _XDP-OUTER-END ! _DB-VAL @
    DUP _XDP-OUTER-END @ DER-READ IF DROP -1 EXIT THEN
    _DB-TAG @ 48 <> IF DROP -1 EXIT THEN
    DUP _XDP-OUT @ XC.TBS-A + !
    _DB-NEXT @ OVER - _XDP-OUT @ XC.TBS-U + !
    _DB-VAL @ _DB-LEN @ + _XDP-TBS-END !
    DROP _DB-NEXT @ DUP _XDP-OUTER-END @ X509-PARSE-ALG
    IF 2DROP -1 EXIT THEN
    DUP _XDP-ALG ! _XDP-OUT @ XC.SIG-ALGO + !
    DUP _XDP-ALG-A ! _XA-NEXT @ SWAP - _XDP-ALG-U !
    _XA-NEXT @ _XDP-OUTER-END @ DER-READ IF -1 EXIT THEN
    _DB-TAG @ 3 <> _DB-LEN @ 2 < OR IF -1 EXIT THEN
    _DB-VAL @ C@ 0<> _DB-NEXT @ _XDP-OUTER-END @ <> OR IF -1 EXIT THEN
    _DB-VAL @ 1+ _XDP-OUT @ XC.SIG-A + !
    _DB-LEN @ 1- _XDP-OUT @ XC.SIG-U + !
    _XDP-OUT @ XC.TBS-A + @ _XDP-TBS-END @ DER-READ IF -1 EXIT THEN
    _DB-TAG @ 48 <> IF -1 EXIT THEN
    _DB-VAL @ _XDP-POS !
    \ Version must be v3: [0] EXPLICIT INTEGER 2.
    _XDP-POS @ _XDP-TBS-END @ DER-READ IF -1 EXIT THEN
    _DB-TAG @ 160 <> IF -1 EXIT THEN
    _DB-VAL @ DUP _DB-LEN @ + DER-READ IF -1 EXIT THEN
    _DB-TAG @ 2 <> _DB-LEN @ 1 <> OR _DB-VAL @ C@ 2 <> OR IF -1 EXIT THEN
    _DB-NEXT @ _DB-VAL @ _DB-LEN @ + <> IF -1 EXIT THEN
    _DB-NEXT @ _XDP-POS !
    \ Serial number.
    _XDP-POS @ _XDP-TBS-END @ DER-READ IF -1 EXIT THEN
    _DB-TAG @ 2 <> _DB-LEN @ 0= OR _DB-VAL @ C@ 128 AND OR IF -1 EXIT THEN
    _DB-NEXT @ _XDP-POS !
    \ The TBS and outer signature AlgorithmIdentifiers are the same bytes.
    _XDP-POS @ _XDP-TBS-END @ X509-PARSE-ALG IF 2DROP -1 EXIT THEN
    DROP _XDP-POS @ _XA-NEXT @ OVER - _XDP-ALG-A @ _XDP-ALG-U @ _XC-SLICE=
    0= IF -1 EXIT THEN _XA-NEXT @ _XDP-POS !
    \ Issuer Name.
    _XDP-POS @ _XDP-TBS-END @ DER-READ IF -1 EXIT THEN
    _DB-TAG @ 48 <> IF -1 EXIT THEN
    _XDP-POS @ _XDP-OUT @ XC.ISSUER-A + !
    _DB-NEXT @ _XDP-POS @ - _XDP-OUT @ XC.ISSUER-U + !
    _DB-NEXT @ _XDP-POS !
    \ Validity.
    _XDP-POS @ _XDP-TBS-END @ DER-READ IF -1 EXIT THEN
    _DB-TAG @ 48 <> IF -1 EXIT THEN
    _DB-VAL @ _DB-LEN @ + _XE-END ! _DB-VAL @
    DUP _XE-END @ DER-READ IF DROP -1 EXIT THEN
    _DB-VAL @ _DB-LEN @ _DB-TAG @ X509-TIME-PARSE
    IF DROP DROP -1 EXIT THEN
    _XDP-OUT @ XC.NOT-BEFORE + ! DROP _DB-NEXT @
    DUP _XE-END @ DER-READ IF DROP -1 EXIT THEN
    _DB-VAL @ _DB-LEN @ _DB-TAG @ X509-TIME-PARSE
    IF DROP DROP -1 EXIT THEN
    _XDP-OUT @ XC.NOT-AFTER + ! DROP
    _DB-NEXT @ _XE-END @ <> IF -1 EXIT THEN
    _DB-NEXT @ _XDP-POS !
    \ Subject Name.
    _XDP-POS @ _XDP-TBS-END @ DER-READ IF -1 EXIT THEN
    _DB-TAG @ 48 <> IF -1 EXIT THEN
    _XDP-POS @ _XDP-OUT @ XC.SUBJECT-A + !
    _DB-NEXT @ _XDP-POS @ - _XDP-OUT @ XC.SUBJECT-U + !
    _DB-NEXT @ _XDP-POS !
    _XDP-POS @ _XDP-TBS-END @ _XDP-OUT @ X509-PARSE-SPKI-DESC
    DUP IF NIP EXIT THEN DROP _XDP-POS !
    0 _XDP-EXT-SEEN !
    BEGIN _XDP-POS @ _XDP-TBS-END @ < WHILE
        _XDP-POS @ _XDP-TBS-END @ DER-READ IF -1 EXIT THEN
        _DB-TAG @ 129 = _DB-TAG @ 130 = OR IF
            _DB-NEXT @ _XDP-POS !
        ELSE
            _DB-TAG @ 163 <> _XDP-EXT-SEEN @ OR IF -1 EXIT THEN
            1 _XDP-EXT-SEEN !
            _DB-NEXT @ _XDP-AFTER-EXT !
            _DB-VAL @ DUP _DB-LEN @ + DER-READ IF -1 EXIT THEN
            _DB-TAG @ 48 <> _DB-NEXT @ _DB-VAL @ _DB-LEN @ + <> OR
            IF -1 EXIT THEN
            _DB-VAL @ _DB-LEN @ + _XDP-EXT-END ! _DB-VAL @
            BEGIN DUP _XDP-EXT-END @ < WHILE
                DUP _XDP-EXT-END @ _XDP-OUT @ X509-PARSE-EXT
                IF DROP -1 EXIT THEN NIP
            REPEAT
            DROP _XDP-AFTER-EXT @ _XDP-POS !
        THEN
    REPEAT
    _XDP-POS @ _XDP-TBS-END @ <> IF -1 EXIT THEN
    _XDP-OUT @ XC.FLAGS + @ XCF-UNKNOWN-CRITICAL AND IF -1 EXIT THEN
    0 ;

CREATE _X509-CERT0 /X509-CERT ALLOT

: X509-PARSE ( cert clen -- flag )
    2DUP _X509-CERT0 X509-DESC-PARSE DUP IF NIP NIP EXIT THEN DROP
    2DROP
    _X509-CERT0 XC.TBS-A + @ _X509-TBS-PTR !
    _X509-CERT0 XC.TBS-U + @ _X509-TBS-LEN !
    _X509-TBS-PTR @ _X509-TBS-LEN @ _X509-TBS-HASH SHA256
    IF -1 EXIT THEN
    _X509-CERT0 XC.PUB-U + @ DUP 256 > IF DROP -1 EXIT THEN
    DUP _X509-PUBKEY-LEN !
    _X509-CERT0 XC.PUB-A + @ _X509-PUBKEY ROT CMOVE
    _X509-CERT0 XC.PUB-ALGO + @ _X509-PUBKEY-ALGO !
    _X509-CERT0 XC.SIG-U + @ DUP 256 > IF DROP -1 EXIT THEN
    DUP _X509-SIG-LEN !
    _X509-CERT0 XC.SIG-A + @ _X509-SIG ROT CMOVE
    _X509-CERT0 XC.SIG-ALGO + @ _X509-SIG-ALGO !
    _X509-CERT0 XC.SAN-U + @ DUP 256 > IF DROP -1 EXIT THEN
    DUP _X509-SAN-LEN !
    _X509-CERT0 XC.SAN-A + @ _X509-SAN ROT CMOVE
    0 ;

VARIABLE _XH-CERT
VARIABLE _XH-POS
VARIABLE _XH-END

: X509-DESC-CHECK-HOST ( hostname hlen cert -- flag )
    _XH-CERT ! _XCH-HLEN ! _XCH-HOST !
    _XCH-HLEN @ 1 < _XCH-HLEN @ DNS-NAME-MAX > OR IF -1 EXIT THEN
    _XCH-HOST @ _XCH-HLEN @ FALSE DNS-NAME-VALID? 0= IF -1 EXIT THEN
    _XH-CERT @ XC.SAN-U + @ 0= IF -1 EXIT THEN
    _XH-CERT @ XC.SAN-A + @ DUP _XH-POS !
    _XH-CERT @ XC.SAN-U + @ + _XH-END !
    BEGIN _XH-POS @ _XH-END @ < WHILE
        _XH-POS @ _XH-END @ DER-READ IF -1 EXIT THEN
        _DB-TAG @ 130 = IF
            _DB-LEN @ 0= IF -1 EXIT THEN
            _DB-VAL @ _DB-LEN @ TRUE DNS-NAME-VALID? IF
                _DB-VAL @ _DB-LEN @ 2DUP _XCH-WILDCARD? IF
                    2DROP 0 EXIT
                THEN
                _XCH-EXACT? IF 0 EXIT THEN
            THEN
        THEN
        _DB-NEXT @ _XH-POS !
    REPEAT
    -1 ;

: X509-CHECK-HOST ( hostname hlen -- flag )
    _X509-CERT0 X509-DESC-CHECK-HOST ;

\ =====================================================================
\  §16.7b.1a  Name constraints
\ =====================================================================
\
\  A CA's NameConstraints limit the names of every certificate below it on
\  a path.  DNS names and IP addresses are checked against both permitted
\  and excluded subtrees, and directory names against permitted subtrees,
\  by their leading RDNs.  A certificate fails a constraint it cannot be
\  checked against: a name of another form under a subtree of that form,
\  or a directory name under an excluded directory subtree.
\
\  X509-NC-CERT-OK? ( nc-a nc-u cert -- flag )
\    TRUE when every name of cert lies within the constraints nc-a nc-u, a
\    NameConstraints value X509-NC-VALID? accepts.  Its names are its
\    subject, unless that is empty, and every subjectAltName.

VARIABLE _XNC-A         \ the constraints' content
VARIABLE _XNC-END
VARIABLE _XNC-CERT
VARIABLE _XNC-NAME-A    \ the name under test
VARIABLE _XNC-NAME-U
VARIABLE _XNC-KIND      \ its GeneralName form
VARIABLE _XNC-HAVE      \ a subtree of that form was seen
VARIABLE _XNC-HIT       \ a subtree of that form holds the name
VARIABLE _XNC-EXCLUDED

VARIABLE _XDW-N
VARIABLE _XDW-NU
VARIABLE _XDW-B
VARIABLE _XDW-BU

\ A DNS name lies within a subtree base: an empty base holds every name, a
\ base with a leading dot holds only names below it, and any other base
\ holds itself and the names below it.  ASCII case is ignored.
: _XNC-DNS-WITHIN? ( name name-u base base-u -- flag )
    _XDW-BU ! _XDW-B ! _XDW-NU ! _XDW-N !
    _XDW-BU @ 0= IF TRUE EXIT THEN
    _XDW-B @ C@ 46 = IF
        _XDW-NU @ _XDW-BU @ <= IF FALSE EXIT THEN
        _XDW-N @ _XDW-NU @ + _XDW-BU @ -
        _XDW-B @ _XDW-BU @ _XCH-IEQUAL EXIT
    THEN
    _XDW-NU @ _XDW-BU @ = IF
        _XDW-N @ _XDW-B @ _XDW-BU @ _XCH-IEQUAL EXIT
    THEN
    _XDW-NU @ _XDW-BU @ 1+ <= IF FALSE EXIT THEN
    _XDW-N @ _XDW-NU @ + _XDW-BU @ - 1- C@ 46 <> IF FALSE EXIT THEN
    _XDW-N @ _XDW-NU @ + _XDW-BU @ -
    _XDW-B @ _XDW-BU @ _XCH-IEQUAL ;

\ The current DNS name and a base.  Against an excluded base a wildcard
\ *.B also counts when the base lies below B, since the wildcard may name
\ the excluded host.
: _XNC-DNS-HOLDS? ( base base-u -- flag )
    2DUP _XNC-NAME-A @ _XNC-NAME-U @ 2SWAP _XNC-DNS-WITHIN? IF
        2DROP TRUE EXIT
    THEN
    _XNC-EXCLUDED @ 0= IF 2DROP FALSE EXIT THEN
    _XNC-NAME-U @ 3 < IF 2DROP FALSE EXIT THEN
    _XNC-NAME-A @ C@ 42 <> _XNC-NAME-A @ 1+ C@ 46 <> OR IF
        2DROP FALSE EXIT
    THEN
    \ the base without its leading dot, against B
    DUP IF OVER C@ 46 = IF 1- SWAP 1+ SWAP THEN THEN
    _XNC-NAME-A @ 2 + _XNC-NAME-U @ 2 -
    _XNC-DNS-WITHIN? ;

\ The current IP address and a base of address and mask.
: _XNC-IP-HOLDS? ( base base-u -- flag )
    _XNC-NAME-U @ 2* <> IF DROP FALSE EXIT THEN
    _XNC-NAME-U @ 0 ?DO
        _XNC-NAME-A @ I + C@ OVER _XNC-NAME-U @ + I + C@ AND
        OVER I + C@ 2 PICK _XNC-NAME-U @ + I + C@ AND
        <> IF DROP FALSE UNLOOP EXIT THEN
    LOOP DROP TRUE ;

VARIABLE _XND-B
VARIABLE _XND-BU

\ The current directory name, a Name, begins with the RDNs of the base.
: _XNC-DN-HOLDS? ( base base-u -- flag )
    OVER + DER-READ IF FALSE EXIT THEN
    _DB-VAL @ _XND-B !  _DB-LEN @ _XND-BU !
    _XNC-NAME-A @ DUP _XNC-NAME-U @ + DER-READ IF FALSE EXIT THEN
    _DB-LEN @ _XND-BU @ < IF FALSE EXIT THEN
    _DB-VAL @ _XND-B @ _XND-BU @ _XC-BYTES= ;

: _XNC-HOLDS? ( base base-u -- flag )
    _XNC-KIND @ 2 = IF _XNC-DNS-HOLDS? EXIT THEN
    _XNC-KIND @ 7 = IF _XNC-IP-HOLDS? EXIT THEN
    _XNC-KIND @ 4 = IF _XNC-DN-HOLDS? EXIT THEN
    2DROP FALSE ;

VARIABLE _XNS-TAG
VARIABLE _XNS-POS
VARIABLE _XNS-NEXT
VARIABLE _XNS-END
VARIABLE _XNS-SUB

\ Over the subtrees of the set tagged set-tag, 160 permitted or 161
\ excluded, note whether one has the current name's form and whether one
\ of those holds it.
: _XNC-SCAN ( set-tag -- )
    DUP _XNS-TAG ! 161 = _XNC-EXCLUDED !
    FALSE _XNC-HAVE ! FALSE _XNC-HIT !
    _XNC-A @ _XNS-POS !
    BEGIN _XNS-POS @ _XNC-END @ < WHILE
        _XNS-POS @ _XNC-END @ DER-READ IF EXIT THEN
        _DB-NEXT @ _XNS-NEXT !
        _DB-TAG @ _XNS-TAG @ = IF
            _DB-VAL @ _DB-LEN @ + _XNS-END !
            _DB-VAL @ _XNS-POS !
            BEGIN _XNS-POS @ _XNS-END @ < WHILE
                _XNS-POS @ _XNS-END @ DER-READ IF EXIT THEN
                _DB-NEXT @ _XNS-SUB !
                _DB-VAL @ DUP _DB-LEN @ + DER-READ IF EXIT THEN
                _DB-TAG @ 31 AND _XNC-KIND @ = IF
                    TRUE _XNC-HAVE !
                    _DB-VAL @ _DB-LEN @ _XNC-HOLDS? IF TRUE _XNC-HIT ! THEN
                THEN
                _XNS-SUB @ _XNS-POS !
            REPEAT
        THEN
        _XNS-NEXT @ _XNS-POS !
    REPEAT ;

\ One name of the certificate, of GeneralName form kind.
: _XNC-NAME-OK? ( name name-u kind -- flag )
    _XNC-KIND ! _XNC-NAME-U ! _XNC-NAME-A !
    160 _XNC-SCAN
    _XNC-KIND @ DUP 2 = OVER 4 = OR SWAP 7 = OR IF
        _XNC-HAVE @ _XNC-HIT @ 0= AND IF FALSE EXIT THEN
    ELSE
        _XNC-HAVE @ IF FALSE EXIT THEN
    THEN
    161 _XNC-SCAN
    _XNC-KIND @ DUP 2 = SWAP 7 = OR IF _XNC-HIT @ 0= EXIT THEN
    _XNC-HAVE @ 0= ;

VARIABLE _XNW-POS
VARIABLE _XNW-END

: X509-NC-CERT-OK? ( nc-a nc-u cert -- flag )
    _XNC-CERT !
    OVER + DER-READ IF FALSE EXIT THEN
    _DB-VAL @ _XNC-A !  _DB-VAL @ _DB-LEN @ + _XNC-END !
    _XNC-CERT @ XC.SUBJECT-U + @ 2 > IF
        _XNC-CERT @ XC.SUBJECT-A + @ _XNC-CERT @ XC.SUBJECT-U + @ 4
        _XNC-NAME-OK? 0= IF FALSE EXIT THEN
    THEN
    _XNC-CERT @ XC.SAN-A + @ DUP _XNW-POS !
    _XNC-CERT @ XC.SAN-U + @ + _XNW-END !
    BEGIN _XNW-POS @ _XNW-END @ < WHILE
        _XNW-POS @ _XNW-END @ DER-READ IF FALSE EXIT THEN
        _DB-NEXT @ _XNW-POS !
        _DB-VAL @ _DB-LEN @ _DB-TAG @ 31 AND
        _XNC-NAME-OK? 0= IF FALSE EXIT THEN
    REPEAT
    TRUE ;

\ =====================================================================
\  §16.7b.2  Trust anchors
\ =====================================================================
\
\  TLS-TRUST-LOAD ( bundle-a bundle-u -- ior ) replaces the machine's trust
\  anchors with an MPTA version 2 bundle, copied into storage sized to it.
\  The header is "MPTA", a 16-bit version, a 16-bit record count and a
\  64-bit generation, all big-endian.  Each record is a 16-bit flags field,
\  the 16-bit lengths of its scope and of its imposed name constraints, the
\  32-bit length of its certificate and a 64-bit distrust-after time, then
\  those three byte strings in that order.
\
\  A record without a scope is a global anchor, which may end the path of
\  any host that no scoped anchor binds.  A scoped anchor, a private root,
\  binds the host its scope names, and with TTAF-SUBDOMAINS every host below
\  it: such a host's path may end only at a scoped anchor that names it.  A
\  nonzero distrust-after time refuses paths whose leaf was issued after
\  it, as Mozilla's root program sets for some roots.  Imposed name
\  constraints, a NameConstraints value, hold every certificate with the
\  anchor's subject, as NSS holds some roots, beside the anchor's own.

0 CONSTANT TTA-DESC
/X509-CERT      CONSTANT TTA-SCOPE-A
/X509-CERT 8 +  CONSTANT TTA-SCOPE-U
/X509-CERT 16 + CONSTANT TTA-FLAGS
/X509-CERT 24 + CONSTANT TTA-DISTRUST
/X509-CERT 32 + CONSTANT TTA-NC-A
/X509-CERT 40 + CONSTANT TTA-NC-U
/X509-CERT 48 + CONSTANT /TLS-TRUST-ANCHOR

1 CONSTANT TTAF-SUBDOMAINS
2 CONSTANT TLS-TRUST-FORMAT          \ the MPTA version TLS-TRUST-LOAD reads
18 CONSTANT /TLS-TRUST-RECORD-HEADER

0 CONSTANT TLS-CERT-OK
-4101 CONSTANT TLS-CERT-MALFORMED
-4102 CONSTANT TLS-CERT-NO-TRUST
-4103 CONSTANT TLS-CERT-NOT-YET-VALID
-4104 CONSTANT TLS-CERT-EXPIRED
-4105 CONSTANT TLS-CERT-HOSTNAME
-4106 CONSTANT TLS-CERT-BAD-SIGNATURE
-4107 CONSTANT TLS-CERT-CONSTRAINT
-4108 CONSTANT TLS-CERT-UNSUPPORTED
-4109 CONSTANT TLS-CERT-CLOCK
-4110 CONSTANT TLS-CERT-ALLOC
-4111 CONSTANT TLS-CERT-DISTRUSTED

VARIABLE TLS-TRUST-BLOB              \ the loaded bundle's copy
VARIABLE _TTB-CAP
VARIABLE TLS-TRUST-TABLE             \ the anchors
VARIABLE _TTT-CAP
VARIABLE TLS-TRUST-COUNT
VARIABLE TLS-TRUST-VERSION
VARIABLE TLS-TRUST-GENERATION
VARIABLE TLS-CERT-LAST-ERROR
0 TLS-TRUST-BLOB !  0 _TTB-CAP !  0 TLS-TRUST-TABLE !  0 _TTT-CAP !
0 TLS-TRUST-COUNT !

: TLS-TRUST@ ( index -- anchor )
    /TLS-TRUST-ANCHOR * TLS-TRUST-TABLE @ + ;

: TLS-TRUST-RESET ( -- )
    TLS-TRUST-TABLE @ ?DUP IF TLS-TRUST-COUNT @ /TLS-TRUST-ANCHOR * 0 FILL THEN
    0 TLS-TRUST-COUNT ! 0 TLS-TRUST-VERSION ! 0 TLS-TRUST-GENERATION ! ;

: _BE16@ ( addr -- u )
    DUP C@ 8 LSHIFT SWAP 1+ C@ OR ;

: _BE24@ ( addr -- u )
    DUP C@ 16 LSHIFT OVER 1+ C@ 8 LSHIFT OR SWAP 2 + C@ OR ;

: _BE32@ ( addr -- u )
    DUP C@ 24 LSHIFT OVER 1+ C@ 16 LSHIFT OR
    OVER 2 + C@ 8 LSHIFT OR SWAP 3 + C@ OR ;

VARIABLE _BE64-A
: _BE64@ ( addr -- u )
    _BE64-A ! 0
    8 0 DO 8 LSHIFT _BE64-A @ I + C@ OR LOOP ;

VARIABLE _TTR-U
VARIABLE _TTR-BUF
VARIABLE _TTR-CAP

\ Room for u bytes in the buffer whose address and capacity live in
\ buf-var and cap-var.  Storage only grows; it is kept for the next load.
: _TT-ROOM ( u buf-var cap-var -- ior )
    _TTR-CAP ! _TTR-BUF ! _TTR-U !
    _TTR-U @ _TTR-CAP @ @ <= IF 0 EXIT THEN
    _TTR-BUF @ @ ?DUP IF FREE 0 _TTR-BUF @ ! 0 _TTR-CAP @ ! THEN
    _TTR-U @ ALLOCATE IF DROP TLS-CERT-ALLOC EXIT THEN
    _TTR-BUF @ !  _TTR-U @ _TTR-CAP @ !  0 ;

VARIABLE _TTL-A
VARIABLE _TTL-U
VARIABLE _TTL-POS
VARIABLE _TTL-END
VARIABLE _TTL-N
VARIABLE _TTL-FLAGS
VARIABLE _TTL-SCOPE-A
VARIABLE _TTL-SCOPE-U
VARIABLE _TTL-NC-A
VARIABLE _TTL-NC-U
VARIABLE _TTL-CERT-A
VARIABLE _TTL-CERT-U
VARIABLE _TTL-DISTRUST
VARIABLE _TTL-ANCHOR

\ The record the _TTL-* fields describe becomes the next anchor.
: _TLS-TRUST-ADD ( -- ior )
    _TTL-FLAGS @ TTAF-SUBDOMAINS INVERT AND IF TLS-CERT-MALFORMED EXIT THEN
    _TTL-SCOPE-U @ IF
        _TTL-SCOPE-A @ _TTL-SCOPE-U @ FALSE DNS-NAME-VALID? 0=
        IF TLS-CERT-MALFORMED EXIT THEN
    ELSE
        _TTL-FLAGS @ IF TLS-CERT-MALFORMED EXIT THEN
    THEN
    _TTL-NC-U @ IF
        _TTL-NC-A @ _TTL-NC-U @ X509-NC-VALID? 0= IF TLS-CERT-MALFORMED EXIT THEN
    THEN
    TLS-TRUST-COUNT @ TLS-TRUST@ _TTL-ANCHOR !
    _TTL-CERT-A @ _TTL-CERT-U @ _TTL-ANCHOR @ TTA-DESC + X509-DESC-PARSE
    DUP X509-PARSE-UNSUPPORTED = IF DROP TLS-CERT-UNSUPPORTED EXIT THEN
    IF TLS-CERT-MALFORMED EXIT THEN
    _TTL-ANCHOR @ TTA-DESC + DUP XC.FLAGS + @
    DUP XCF-BC-SEEN AND 0= SWAP XCF-CA AND 0= OR IF
        DROP TLS-CERT-CONSTRAINT EXIT
    THEN
    DUP XC.FLAGS + @ XCF-KU-SEEN AND IF
        DUP XC.KEY-USAGE + @ 4 AND 0= IF DROP TLS-CERT-CONSTRAINT EXIT THEN
    THEN
    DROP
    _TTL-SCOPE-A @ _TTL-ANCHOR @ TTA-SCOPE-A + !
    _TTL-SCOPE-U @ _TTL-ANCHOR @ TTA-SCOPE-U + !
    _TTL-FLAGS @ _TTL-ANCHOR @ TTA-FLAGS + !
    _TTL-DISTRUST @ _TTL-ANCHOR @ TTA-DISTRUST + !
    _TTL-NC-A @ _TTL-ANCHOR @ TTA-NC-A + !
    _TTL-NC-U @ _TTL-ANCHOR @ TTA-NC-U + !
    1 TLS-TRUST-COUNT +! TLS-CERT-OK ;

\ The record at _TTL-POS, read into the _TTL-* fields.
: _TLS-TRUST-RECORD ( -- ior )
    _TTL-END @ _TTL-POS @ - /TLS-TRUST-RECORD-HEADER < IF
        TLS-CERT-MALFORMED EXIT
    THEN
    _TTL-POS @ _BE16@ _TTL-FLAGS !
    _TTL-POS @ 2 + _BE16@ _TTL-SCOPE-U !
    _TTL-POS @ 4 + _BE16@ _TTL-NC-U !
    _TTL-POS @ 6 + _BE32@ _TTL-CERT-U !
    _TTL-POS @ 10 + _BE64@ _TTL-DISTRUST !
    _TTL-SCOPE-U @ DNS-NAME-MAX > _TTL-CERT-U @ 8192 > OR IF
        TLS-CERT-MALFORMED EXIT
    THEN
    _TTL-POS @ /TLS-TRUST-RECORD-HEADER + DUP _TTL-SCOPE-A !
    _TTL-SCOPE-U @ + DUP _TTL-NC-A !
    _TTL-NC-U @ + DUP _TTL-CERT-A !
    _TTL-CERT-U @ + DUP _TTL-END @ > IF DROP TLS-CERT-MALFORMED EXIT THEN
    _TTL-POS !
    _TTL-NC-U @ 0= IF 0 _TTL-NC-A ! THEN
    _TLS-TRUST-ADD ;

: TLS-TRUST-LOAD ( bundle-a bundle-u -- ior )
    TLS-TRUST-RESET
    DUP 16 < IF 2DROP TLS-CERT-MALFORMED EXIT THEN
    _TTL-U ! _TTL-A !
    _TTL-U @ TLS-TRUST-BLOB _TTB-CAP _TT-ROOM ?DUP IF EXIT THEN
    _TTL-A @ TLS-TRUST-BLOB @ _TTL-U @ CMOVE
    TLS-TRUST-BLOB @ _TTL-A !
    _TTL-A @ C@ 77 <> _TTL-A @ 1+ C@ 80 <> OR
    _TTL-A @ 2 + C@ 84 <> OR _TTL-A @ 3 + C@ 65 <> OR
    IF TLS-CERT-MALFORMED EXIT THEN
    _TTL-A @ 4 + _BE16@ TLS-TRUST-FORMAT <> IF TLS-CERT-UNSUPPORTED EXIT THEN
    _TTL-A @ 6 + _BE16@ _TTL-N !
    _TTL-N @ /TLS-TRUST-ANCHOR * TLS-TRUST-TABLE _TTT-CAP _TT-ROOM
    ?DUP IF EXIT THEN
    _TTL-A @ 16 + _TTL-POS !
    _TTL-A @ _TTL-U @ + _TTL-END !
    _TTL-N @ 0 ?DO
        _TLS-TRUST-RECORD ?DUP IF TLS-TRUST-RESET UNLOOP EXIT THEN
    LOOP
    _TTL-POS @ _TTL-END @ <> IF TLS-TRUST-RESET TLS-CERT-MALFORMED EXIT THEN
    TLS-TRUST-FORMAT TLS-TRUST-VERSION !
    _TTL-A @ 8 + _BE64@ TLS-TRUST-GENERATION !
    TLS-CERT-OK ;

VARIABLE _XCV-CERT
VARIABLE _XCV-NOW

: X509-CHECK-VALIDITY ( cert now -- ior )
    _XCV-NOW ! _XCV-CERT !
    _XCV-NOW @ 1577836800 < IF TLS-CERT-CLOCK EXIT THEN
    _XCV-NOW @ _XCV-CERT @ XC.NOT-BEFORE + @ < IF
        TLS-CERT-NOT-YET-VALID EXIT
    THEN
    _XCV-NOW @ _XCV-CERT @ XC.NOT-AFTER + @ > IF
        TLS-CERT-EXPIRED EXIT
    THEN
    TLS-CERT-OK ;

VARIABLE _XVS-CHILD
VARIABLE _XVS-ISSUER
CREATE _XVS-HASH 64 ALLOT

: _X509-NAME-LINK? ( child issuer -- flag )
    _XVS-ISSUER ! _XVS-CHILD !
    _XVS-CHILD @ XC.ISSUER-A + @ _XVS-CHILD @ XC.ISSUER-U + @
    _XVS-ISSUER @ XC.SUBJECT-A + @ _XVS-ISSUER @ XC.SUBJECT-U + @
    _XC-SLICE= 0= IF FALSE EXIT THEN
    _XVS-CHILD @ XC.AKI-U + @ _XVS-ISSUER @ XC.SKI-U + @ AND IF
        _XVS-CHILD @ XC.AKI-A + @ _XVS-CHILD @ XC.AKI-U + @
        _XVS-ISSUER @ XC.SKI-A + @ _XVS-ISSUER @ XC.SKI-U + @
        _XC-SLICE= EXIT
    THEN
    TRUE ;

VARIABLE _XSC-HOST
VARIABLE _XSC-HOST-U
VARIABLE _XSC-SCOPE
VARIABLE _XSC-SCOPE-U

: _TLS-SCOPE-MATCH? ( host host-u anchor -- flag )
    DUP TTA-SCOPE-U + @ _XSC-SCOPE-U !
    DUP TTA-SCOPE-A + @ _XSC-SCOPE !
    TTA-FLAGS + @ >R _XSC-HOST-U ! _XSC-HOST !
    _XSC-SCOPE-U @ 0= IF R> DROP TRUE EXIT THEN
    _XSC-HOST-U @ _XSC-SCOPE-U @ = IF
        _XSC-HOST @ _XSC-SCOPE @ _XSC-HOST-U @ _XCH-IEQUAL
        DUP IF R> DROP EXIT THEN DROP
    THEN
    R> TTAF-SUBDOMAINS AND 0= IF FALSE EXIT THEN
    _XSC-HOST-U @ _XSC-SCOPE-U @ 1+ <= IF FALSE EXIT THEN
    _XSC-HOST @ _XSC-HOST-U @ _XSC-SCOPE-U @ - 1- + C@ 46 <> IF FALSE EXIT THEN
    _XSC-HOST @ _XSC-HOST-U @ _XSC-SCOPE-U @ - +
    _XSC-SCOPE @ _XSC-SCOPE-U @ _XCH-IEQUAL ;

VARIABLE _XPC-CERT
VARIABLE _XPC-CA-BELOW

: _X509-CA-CONSTRAINTS ( cert ca-below -- ior )
    _XPC-CA-BELOW ! _XPC-CERT !
    _XPC-CERT @ XC.FLAGS + @ DUP XCF-BC-SEEN AND 0=
    SWAP XCF-CA AND 0= OR IF TLS-CERT-CONSTRAINT EXIT THEN
    _XPC-CERT @ XC.FLAGS + @ XCF-KU-SEEN AND IF
        _XPC-CERT @ XC.KEY-USAGE + @ 4 AND 0= IF TLS-CERT-CONSTRAINT EXIT THEN
    THEN
    _XPC-CERT @ XC.FLAGS + @ XCF-EKU-SEEN AND IF
        _XPC-CERT @ XC.EKU + @ XEKU-SERVER-AUTH XEKU-ANY OR AND 0= IF
            TLS-CERT-CONSTRAINT EXIT
        THEN
    THEN
    _XPC-CERT @ XC.PATH-LEN + @ DUP 0>= IF
        _XPC-CA-BELOW @ < IF TLS-CERT-CONSTRAINT EXIT THEN
    ELSE DROP THEN
    TLS-CERT-OK ;

\ =====================================================================
\  §16.7c  P-256 ECDSA Verification
\ =====================================================================
\
\  NIST P-256 (secp256r1) elliptic curve signature verification.
\  Uses the Field ALU coprocessor (§1.10) for modular arithmetic.
\
\  Curve: y² = x³ + ax + b  over GF(p)
\    p = 2²⁵⁶ − 2²²⁴ + 2¹⁹² + 2⁹⁶ − 1
\    a = p − 3
\    b = 0x5AC635D8AA3A93E7B3EBBD55769886BC651D06B0CC53B0F63BCE3C3E27D2604B
\    G = (Gx, Gy)  — base point
\    n = order of G
\
\  Point representation: Jacobian coordinates (X, Y, Z) where
\    affine (x, y) = (X/Z², Y/Z³).

\ --- P-256 Constants (little-endian 32-byte buffers) ---
\ All values stored little-endian to match Field ALU memory format.

\ P-256 base point Gx
CREATE P256-GX
    150 C, 194 C, 152 C, 216 C, 69 C, 57 C, 161 C, 244 C,
    160 C, 51 C, 235 C, 45 C, 129 C, 125 C, 3 C, 119 C,
    242 C, 64 C, 164 C, 99 C, 229 C, 230 C, 188 C, 248 C,
    71 C, 66 C, 44 C, 225 C, 242 C, 209 C, 23 C, 107 C,
\ = 0x6B17D1F2E12C4247F8BCE6E563A440F277037D812DEB33A0F4A13945D898C296

\ P-256 base point Gy
CREATE P256-GY
    245 C, 81 C, 191 C, 55 C, 104 C, 64 C, 182 C, 203 C,
    206 C, 94 C, 49 C, 107 C, 87 C, 51 C, 206 C, 43 C,
    22 C, 158 C, 15 C, 124 C, 74 C, 235 C, 231 C, 142 C,
    155 C, 127 C, 26 C, 254 C, 226 C, 66 C, 227 C, 79 C,
\ = 0x4FE342E2FE1A7F9B8EE7EB4A7C0F9E162BCE33576B315ECECBB6406837BF51F5

\ P-256 curve order n (little-endian)
CREATE P256-N
    81 C, 37 C, 99 C, 252 C, 194 C, 202 C, 185 C, 243 C,
    132 C, 158 C, 23 C, 167 C, 173 C, 250 C, 230 C, 188 C,
    255 C, 255 C, 255 C, 255 C, 255 C, 255 C, 255 C, 255 C,
    0 C, 0 C, 0 C, 0 C, 255 C, 255 C, 255 C, 255 C,
\ = 0xFFFFFFFF00000000FFFFFFFFFFFFFFFFBCE6FAADA7179E84F3B9CAC2FC632551

\ P-256 field prime p (little-endian)
CREATE P256-P
    255 C, 255 C, 255 C, 255 C, 255 C, 255 C, 255 C, 255 C,
    255 C, 255 C, 255 C, 255 C, 0 C, 0 C, 0 C, 0 C,
    0 C, 0 C, 0 C, 0 C, 0 C, 0 C, 0 C, 0 C,
    1 C, 0 C, 0 C, 0 C, 255 C, 255 C, 255 C, 255 C,
\ = 0xFFFFFFFF00000001000000000000000000000000FFFFFFFFFFFFFFFFFFFFFFFF

\ P-256 parameter a = p - 3 (little-endian)
CREATE P256-A
    252 C, 255 C, 255 C, 255 C, 255 C, 255 C, 255 C, 255 C,
    255 C, 255 C, 255 C, 255 C, 0 C, 0 C, 0 C, 0 C,
    0 C, 0 C, 0 C, 0 C, 0 C, 0 C, 0 C, 0 C,
    1 C, 0 C, 0 C, 0 C, 255 C, 255 C, 255 C, 255 C,
\ = 0xFFFFFFFF00000001000000000000000000000000FFFFFFFFFFFFFFFFFFFFFFFC

\ P-256 parameter b (little-endian)
CREATE P256-B
    75 C, 96 C, 210 C, 39 C, 62 C, 60 C, 206 C, 59 C,
    246 C, 176 C, 83 C, 204 C, 176 C, 6 C, 29 C, 101 C,
    188 C, 134 C, 152 C, 118 C, 85 C, 189 C, 235 C, 179 C,
    231 C, 147 C, 58 C, 170 C, 216 C, 53 C, 198 C, 90 C,
\ = 0x5AC635D8AA3A93E7B3EBBD55769886BC651D06B0CC53B0F63BCE3C3E27D2604B

\ --- Jacobian Point Scratch Buffers ---
\ Each coordinate is 32 bytes.  We need several temp points.
CREATE _EC-T1  32 ALLOT    \ temp field element
CREATE _EC-T2  32 ALLOT
CREATE _EC-T3  32 ALLOT
CREATE _EC-T4  32 ALLOT
CREATE _EC-T5  32 ALLOT
CREATE _EC-T6  32 ALLOT

\ Jacobian result point
CREATE _EC-RX  32 ALLOT
CREATE _EC-RY  32 ALLOT
CREATE _EC-RZ  32 ALLOT

\ Second Jacobian point for add
CREATE _EC-QX  32 ALLOT
CREATE _EC-QY  32 ALLOT
CREATE _EC-QZ  32 ALLOT

\ Accumulator point for scalar mul
CREATE _EC-AX  32 ALLOT
CREATE _EC-AY  32 ALLOT
CREATE _EC-AZ  32 ALLOT

\ u1*G result
CREATE _EC-U1X 32 ALLOT
CREATE _EC-U1Y 32 ALLOT
CREATE _EC-U1Z 32 ALLOT

\ u2*Q result
CREATE _EC-U2X 32 ALLOT
CREATE _EC-U2Y 32 ALLOT
CREATE _EC-U2Z 32 ALLOT

\ Identity / zero constant
CREATE _EC-ZERO 32 ALLOT
_EC-ZERO 32 0 FILL

\ One constant
CREATE _EC-ONE 32 ALLOT
_EC-ONE 32 0 FILL
1 _EC-ONE C!

\ --- Secret-scalar P-256 base-point substrate ---
\
\ The verification path below uses public-data Jacobian arithmetic and is not
\ suitable for signing.  This separate path uses the complete Renes-Costello-
\ Batina formulas for a=-3 in homogeneous projective coordinates:
\
\     (X:Y:Z) -> (X/Z, Y/Z), infinity = (0:1:0)
\
\ Every admitted scalar executes 256 double/add/select rounds.  Selection is
\ arithmetic rather than FCMOV because the current RTL FCMOV write-enable is
\ conditional on the selected bit.  This is a fixed architectural schedule;
\ it is not a claim of physical power-analysis resistance.

960 CONSTANT /P256-SECRET-WORK
CREATE _P256-SECRET-WORK /P256-SECRET-WORK ALLOT
_P256-SECRET-WORK /P256-SECRET-WORK 0 FILL

: _P256S-K          _P256-SECRET-WORK ;          \ owned scalar copy
: _P256S-BIT        _P256-SECRET-WORK 32 + ;     \ 256-bit 0/1 selector
: _P256S-ZERO       _P256-SECRET-WORK 64 + ;
: _P256S-ONE        _P256-SECRET-WORK 96 + ;
: _P256S-B          _P256-SECRET-WORK 128 + ;
: _P256S-GX         _P256-SECRET-WORK 160 + ;
: _P256S-GY         _P256-SECRET-WORK 192 + ;
: _P256S-RX         _P256-SECRET-WORK 224 + ;
: _P256S-RY         _P256-SECRET-WORK 256 + ;
: _P256S-RZ         _P256-SECRET-WORK 288 + ;
: _P256S-DX         _P256-SECRET-WORK 320 + ;
: _P256S-DY         _P256-SECRET-WORK 352 + ;
: _P256S-DZ         _P256-SECRET-WORK 384 + ;
: _P256S-AX         _P256-SECRET-WORK 416 + ;
: _P256S-AY         _P256-SECRET-WORK 448 + ;
: _P256S-AZ         _P256-SECRET-WORK 480 + ;
: _P256S-T0         _P256-SECRET-WORK 512 + ;
: _P256S-T1         _P256-SECRET-WORK 544 + ;
: _P256S-T2         _P256-SECRET-WORK 576 + ;
: _P256S-T3         _P256-SECRET-WORK 608 + ;
: _P256S-T4         _P256-SECRET-WORK 640 + ;
: _P256S-SEL-T      _P256-SECRET-WORK 672 + ;
: _P256S-ZINV       _P256-SECRET-WORK 704 + ;
: _P256S-AFF-X      _P256-SECRET-WORK 736 + ;
: _P256S-AFF-Y      _P256-SECRET-WORK 768 + ;
: _P256S-RANGE-DIFF _P256-SECRET-WORK 800 + ;
: _P256S-IN         _P256-SECRET-WORK 808 + ;
: _P256S-OUT-X      _P256-SECRET-WORK 816 + ;
: _P256S-OUT-Y      _P256-SECRET-WORK 824 + ;
: _P256S-RANGE-ACC  _P256-SECRET-WORK 832 + ;
: _P256S-OV-A       _P256-SECRET-WORK 832 + ;   \ pre-validation alias
: _P256S-OV-A-U     _P256-SECRET-WORK 840 + ;   \ scratch shares this lane
: _P256S-OV-B       _P256-SECRET-WORK 848 + ;
: _P256S-OV-B-U     _P256-SECRET-WORK 856 + ;
: _P256S-POW-SINK   _P256-SECRET-WORK 864 + ;
: _P256S-HW-LO      _P256-SECRET-WORK 896 + ;
: _P256S-HW-HI      _P256-SECRET-WORK 928 + ;
\ The three pointer cells occupy padding in the range-difference lane.  The
\ allocation ends exactly after the final 32-byte hardware cleanup sink; no
\ unrelated reserve or product-capacity limit is hidden in this workspace.

\ The base point the secret path multiplies, affine and little-endian:
\ P256-GX and P256-GY, or a peer's point already validated on the curve.
\ Zero means the curve's base point.
VARIABLE _P256S-BASE-X
VARIABLE _P256S-BASE-Y

-4301 CONSTANT _P256S-E-RANGE
-4302 CONSTANT _P256S-E-ALIAS
-4303 CONSTANT _P256S-E-SCALAR

: _P256S-METADATA-WIPE ( -- )
    0 _P256S-IN ! 0 _P256S-OUT-X ! 0 _P256S-OUT-Y !
    0 _P256S-BASE-X ! 0 _P256S-BASE-Y ! ;

: _P256S-WORK-WIPE ( -- )
    _P256-SECRET-WORK /P256-SECRET-WORK 0 FILL ;

: _P256S-WIPE ( -- )
    _P256S-WORK-WIPE
    _P256S-METADATA-WIPE ;

: _P256S-SETUP ( -- )
    \ Preserve owner-qualified pointers while zeroing the single bounded
    \ allocation that also contains their metadata lanes.
    _P256S-IN @ _P256S-OUT-X @ _P256S-OUT-Y @
    _P256S-WORK-WIPE
    _P256S-OUT-Y ! _P256S-OUT-X ! _P256S-IN !
    _EC-ONE _P256S-ONE 32 MOVE
    P256-B  _P256S-B   32 MOVE
    _P256S-BASE-X @ ?DUP 0= IF P256-GX THEN _P256S-GX 32 MOVE
    _P256S-BASE-Y @ ?DUP 0= IF P256-GY THEN _P256S-GY 32 MOVE ;

\ Fixed 32-byte range qualification and copy.  The final borrow from k-n is
\ one exactly when k<n.  An all-byte OR rejects zero.  Invalid scalar bytes
\ are replaced arithmetically by the safe dummy scalar one so the expensive
\ path can still run without a secret-dependent early exit.
: _P256S-VALIDATE-SELECT ( scalar -- )
    0 _P256S-RANGE-DIFF !
    0 _P256S-RANGE-ACC !
    32 0 DO
        DUP I + C@ DUP _P256S-RANGE-ACC @ OR _P256S-RANGE-ACC !
        P256-N I + C@ - _P256S-RANGE-DIFF @ -
        63 RSHIFT 1 AND _P256S-RANGE-DIFF !
    LOOP
    _P256S-RANGE-ACC @ 0<> _P256S-RANGE-DIFF @ AND
    DUP _P256S-RANGE-ACC !
    0 SWAP -                         \ valid mask: all-zero or all-one
    32 0 DO
        OVER I + C@ OVER AND
        _P256S-ONE I + C@ 2 PICK INVERT AND OR
        _P256S-K I + C!
    LOOP
    2DROP ;

\ RCB Algorithm 6, specialized to a=-3.  Input R and output D are disjoint.
\ Fixed cost: 3 FSQR + 10 FMUL + 21 FADD/FSUB = 34 Field calls.
: _P256S-RCB-DOUBLE-A3 ( -- )
    _P256S-RX _P256S-T0 FSQR
    _P256S-RY _P256S-T1 FSQR
    _P256S-RZ _P256S-T2 FSQR
    _P256S-RX _P256S-RY _P256S-T3 FMUL
    _P256S-T3 _P256S-T3 _P256S-T3 FADD
    _P256S-RX _P256S-RZ _P256S-DZ FMUL
    _P256S-DZ _P256S-DZ _P256S-DZ FADD
    _P256S-B _P256S-T2 _P256S-DY FMUL
    _P256S-DY _P256S-DZ _P256S-DY FSUB
    _P256S-DY _P256S-DY _P256S-DX FADD
    _P256S-DX _P256S-DY _P256S-DY FADD
    _P256S-T1 _P256S-DY _P256S-DX FSUB
    _P256S-T1 _P256S-DY _P256S-DY FADD
    _P256S-DX _P256S-DY _P256S-DY FMUL
    _P256S-DX _P256S-T3 _P256S-DX FMUL
    _P256S-T2 _P256S-T2 _P256S-T3 FADD
    _P256S-T2 _P256S-T3 _P256S-T2 FADD
    _P256S-B _P256S-DZ _P256S-DZ FMUL
    _P256S-DZ _P256S-T2 _P256S-DZ FSUB
    _P256S-DZ _P256S-T0 _P256S-DZ FSUB
    _P256S-DZ _P256S-DZ _P256S-T3 FADD
    _P256S-T3 _P256S-DZ _P256S-DZ FADD
    _P256S-T0 _P256S-T0 _P256S-T3 FADD
    _P256S-T3 _P256S-T0 _P256S-T0 FADD
    _P256S-T0 _P256S-T2 _P256S-T0 FSUB
    _P256S-T0 _P256S-DZ _P256S-T0 FMUL
    _P256S-DY _P256S-T0 _P256S-DY FADD
    _P256S-RY _P256S-RZ _P256S-T0 FMUL
    _P256S-T0 _P256S-T0 _P256S-T0 FADD
    _P256S-T0 _P256S-DZ _P256S-DZ FMUL
    _P256S-DX _P256S-DZ _P256S-DX FSUB
    _P256S-T0 _P256S-T1 _P256S-DZ FMUL
    _P256S-DZ _P256S-DZ _P256S-DZ FADD
    _P256S-DZ _P256S-DZ _P256S-DZ FADD ;

\ RCB Algorithm 5, specialized to a=-3 and affine Q=G.  Input D and output A
\ are disjoint.  Fixed cost: 13 FMUL + 23 FADD/FSUB = 36 Field calls.
: _P256S-RCB-MIXED-ADD-G-A3 ( -- )
    _P256S-DX _P256S-GX _P256S-T0 FMUL
    _P256S-DY _P256S-GY _P256S-T1 FMUL
    _P256S-GX _P256S-GY _P256S-T3 FADD
    _P256S-DX _P256S-DY _P256S-T4 FADD
    _P256S-T3 _P256S-T4 _P256S-T3 FMUL
    _P256S-T0 _P256S-T1 _P256S-T4 FADD
    _P256S-T3 _P256S-T4 _P256S-T3 FSUB
    _P256S-GY _P256S-DZ _P256S-T4 FMUL
    _P256S-T4 _P256S-DY _P256S-T4 FADD
    _P256S-GX _P256S-DZ _P256S-AY FMUL
    _P256S-AY _P256S-DX _P256S-AY FADD
    _P256S-B _P256S-DZ _P256S-AZ FMUL
    _P256S-AY _P256S-AZ _P256S-AX FSUB
    _P256S-AX _P256S-AX _P256S-AZ FADD
    _P256S-AX _P256S-AZ _P256S-AX FADD
    _P256S-T1 _P256S-AX _P256S-AZ FSUB
    _P256S-T1 _P256S-AX _P256S-AX FADD
    _P256S-B _P256S-AY _P256S-AY FMUL
    _P256S-DZ _P256S-DZ _P256S-T1 FADD
    _P256S-T1 _P256S-DZ _P256S-T2 FADD
    _P256S-AY _P256S-T2 _P256S-AY FSUB
    _P256S-AY _P256S-T0 _P256S-AY FSUB
    _P256S-AY _P256S-AY _P256S-T1 FADD
    _P256S-T1 _P256S-AY _P256S-AY FADD
    _P256S-T0 _P256S-T0 _P256S-T1 FADD
    _P256S-T1 _P256S-T0 _P256S-T0 FADD
    _P256S-T0 _P256S-T2 _P256S-T0 FSUB
    _P256S-T4 _P256S-AY _P256S-T1 FMUL
    _P256S-T0 _P256S-AY _P256S-T2 FMUL
    _P256S-AX _P256S-AZ _P256S-AY FMUL
    _P256S-AY _P256S-T2 _P256S-AY FADD
    _P256S-T3 _P256S-AX _P256S-AX FMUL
    _P256S-AX _P256S-T1 _P256S-AX FSUB
    _P256S-T4 _P256S-AZ _P256S-AZ FMUL
    _P256S-T3 _P256S-T0 _P256S-T1 FMUL
    _P256S-AZ _P256S-T1 _P256S-AZ FADD ;

: _P256S-LOAD-BIT ( round -- )
    _P256S-BIT 32 0 FILL
    DUP 3 RSHIFT 31 SWAP - _P256S-K + C@
    SWAP 7 AND 7 SWAP - RSHIFT 1 AND
    _P256S-BIT C! ;

: _P256S-SELECT-R ( -- )
    _P256S-AX _P256S-DX _P256S-SEL-T FSUB
    _P256S-SEL-T _P256S-BIT _P256S-SEL-T FMUL
    _P256S-DX _P256S-SEL-T _P256S-RX FADD
    _P256S-AY _P256S-DY _P256S-SEL-T FSUB
    _P256S-SEL-T _P256S-BIT _P256S-SEL-T FMUL
    _P256S-DY _P256S-SEL-T _P256S-RY FADD
    _P256S-AZ _P256S-DZ _P256S-SEL-T FSUB
    _P256S-SEL-T _P256S-BIT _P256S-SEL-T FMUL
    _P256S-DZ _P256S-SEL-T _P256S-RZ FADD ;

: _P256S-SECRET-G-MUL ( -- )
    PRIME-P256
    _P256S-ZERO _P256S-RX 32 MOVE
    _P256S-ONE  _P256S-RY 32 MOVE
    _P256S-ZERO _P256S-RZ 32 MOVE
    256 0 DO
        _P256S-RCB-DOUBLE-A3
        _P256S-RCB-MIXED-ADD-G-A3
        I _P256S-LOAD-BIT
        _P256S-SELECT-R
    LOOP
    _P256S-RZ _P256S-ZINV FINV
    _P256S-RX _P256S-ZINV _P256S-AFF-X FMUL
    _P256S-RY _P256S-ZINV _P256S-AFF-Y FMUL ;

\ Clear only the Field state touched by this path.  FINV(0) overwrites the
\ inversion engine's base/accumulator; FMUL-RAW(0,0) clears ACC and both
\ persistent raw-multiply previous-result halves.  REDC/X25519 state is not
\ touched and is intentionally outside this claim.
: _P256S-FIELD-CLEAR ( -- )
    _P256S-ZERO 32 0 FILL
    PRIME-P256
    _P256S-ZERO _P256S-POW-SINK FINV
    _P256S-ZERO _P256S-ZERO _P256S-HW-LO _P256S-HW-HI FMUL-RAW ;

: _P256S-CLEANUP ( -- )
    _P256S-FIELD-CLEAR
    _P256S-WIPE ;

: _P256S-SECRET-RUN ( -- )
    _P256S-SETUP
    _P256S-IN @ _P256S-VALIDATE-SELECT
    _P256S-SECRET-G-MUL ;

\ EC-DOUBLE ( Px Py Pz Rx Ry Rz -- )
\   Point doubling in Jacobian coordinates on P-256.
\   If Py==0, result is point at infinity (0,1,0).
\   Uses: _EC-T1.._EC-T6 as scratch.
\   All field ops under PRIME-P256.
VARIABLE _ECD-PX  VARIABLE _ECD-PY  VARIABLE _ECD-PZ
VARIABLE _ECD-RX  VARIABLE _ECD-RY  VARIABLE _ECD-RZ

: EC-DOUBLE ( Px Py Pz Rx Ry Rz -- )
    _ECD-RZ !  _ECD-RY !  _ECD-RX !
    _ECD-PZ !  _ECD-PY !  _ECD-PX !
    PRIME-P256
    \ M = 3*X² + a*Z⁴
    _ECD-PX @ _ECD-PX @ _EC-T1 FMUL             \ T1 = X²
    _EC-T1 _EC-T1 _EC-T2 FADD                    \ T2 = 2X²
    _EC-T2 _EC-T1 _EC-T2 FADD                    \ T2 = 3X²
    _ECD-PZ @ _ECD-PZ @ _EC-T3 FMUL              \ T3 = Z²
    _EC-T3 _EC-T3 _EC-T3 FMUL                    \ T3 = Z⁴
    P256-A _EC-T3 _EC-T3 FMUL                    \ T3 = a*Z⁴
    _EC-T2 _EC-T3 _EC-T1 FADD                    \ T1 = M = 3X² + aZ⁴
    \ S = 4*X*Y²
    _ECD-PY @ _ECD-PY @ _EC-T2 FMUL              \ T2 = Y²
    _ECD-PX @ _EC-T2 _EC-T3 FMUL                 \ T3 = X*Y²
    _EC-T3 _EC-T3 _EC-T4 FADD                    \ T4 = 2*X*Y²
    _EC-T4 _EC-T4 _EC-T4 FADD                    \ T4 = S = 4*X*Y²
    \ Rx = M² - 2S
    _EC-T1 _EC-T1 _ECD-RX @ FMUL                 \ Rx = M²
    _EC-T4 _EC-T4 _EC-T5 FADD                    \ T5 = 2S
    _ECD-RX @ _EC-T5 _ECD-RX @ FSUB              \ Rx = M² - 2S
    \ Ry = M*(S - Rx) - 8*Y⁴
    _EC-T4 _ECD-RX @ _EC-T5 FSUB                 \ T5 = S - Rx
    _EC-T1 _EC-T5 _ECD-RY @ FMUL                 \ Ry = M*(S-Rx)
    _EC-T2 _EC-T2 _EC-T5 FMUL                    \ T5 = Y⁴
    _EC-T5 _EC-T5 _EC-T6 FADD                    \ T6 = 2Y⁴
    _EC-T6 _EC-T6 _EC-T6 FADD                    \ T6 = 4Y⁴
    _EC-T6 _EC-T6 _EC-T6 FADD                    \ T6 = 8Y⁴
    _ECD-RY @ _EC-T6 _ECD-RY @ FSUB              \ Ry = M*(S-Rx) - 8Y⁴
    \ Rz = 2*Y*Z
    _ECD-PY @ _ECD-PZ @ _ECD-RZ @ FMUL           \ Rz = Y*Z
    _ECD-RZ @ _ECD-RZ @ _ECD-RZ @ FADD           \ Rz = 2*Y*Z
;

\ EC-ADD ( P1x P1y P1z P2x P2y P2z Rx Ry Rz -- )
\   Point addition in Jacobian coordinates.  Handles P1==inf, P2==inf,
\   P1==P2 (calls EC-DOUBLE), P1==-P2 (returns inf).
\   Uses scratch: _EC-T1.._EC-T6.
VARIABLE _ECA-P1X  VARIABLE _ECA-P1Y  VARIABLE _ECA-P1Z
VARIABLE _ECA-P2X  VARIABLE _ECA-P2Y  VARIABLE _ECA-P2Z
VARIABLE _ECA-RX   VARIABLE _ECA-RY   VARIABLE _ECA-RZ

: EC-ADD ( P1x P1y P1z P2x P2y P2z Rx Ry Rz -- )
    _ECA-RZ !  _ECA-RY !  _ECA-RX !
    _ECA-P2Z !  _ECA-P2Y !  _ECA-P2X !
    _ECA-P1Z !  _ECA-P1Y !  _ECA-P1X !
    PRIME-P256
    \ Check P1 = infinity (Z1==0)
    _ECA-P1Z @ _EC-ZERO _EC-T1 FCEQ
    _EC-T1 C@ 0<> IF    \ P1 is infinity → result = P2
        _ECA-P2X @ _ECA-RX @ 32 CMOVE
        _ECA-P2Y @ _ECA-RY @ 32 CMOVE
        _ECA-P2Z @ _ECA-RZ @ 32 CMOVE EXIT
    THEN
    \ Check P2 = infinity (Z2==0)
    _ECA-P2Z @ _EC-ZERO _EC-T1 FCEQ
    _EC-T1 C@ 0<> IF    \ P2 is infinity → result = P1
        _ECA-P1X @ _ECA-RX @ 32 CMOVE
        _ECA-P1Y @ _ECA-RY @ 32 CMOVE
        _ECA-P1Z @ _ECA-RZ @ 32 CMOVE EXIT
    THEN
    \ U1 = X1*Z2², U2 = X2*Z1²
    _ECA-P2Z @ _ECA-P2Z @ _EC-T1 FMUL          \ T1 = Z2²
    _ECA-P1X @ _EC-T1 _EC-T2 FMUL               \ T2 = U1 = X1*Z2²
    _ECA-P1Z @ _ECA-P1Z @ _EC-T3 FMUL           \ T3 = Z1²
    _ECA-P2X @ _EC-T3 _EC-T4 FMUL               \ T4 = U2 = X2*Z1²
    \ S1 = Y1*Z2³, S2 = Y2*Z1³
    _EC-T1 _ECA-P2Z @ _EC-T1 FMUL               \ T1 = Z2³
    _ECA-P1Y @ _EC-T1 _EC-T5 FMUL               \ T5 = S1 = Y1*Z2³
    _EC-T3 _ECA-P1Z @ _EC-T3 FMUL               \ T3 = Z1³
    _ECA-P2Y @ _EC-T3 _EC-T6 FMUL               \ T6 = S2 = Y2*Z1³
    \ H = U2 - U1
    _EC-T4 _EC-T2 _EC-T1 FSUB                    \ T1 = H = U2 - U1
    \ R = S2 - S1
    _EC-T6 _EC-T5 _EC-T3 FSUB                    \ T3 = R = S2 - S1
    \ If H==0: either same point (double) or inverse (infinity)
    _EC-T1 _EC-ZERO _EC-T4 FCEQ
    _EC-T4 C@ 0<> IF
        _EC-T3 _EC-ZERO _EC-T4 FCEQ
        _EC-T4 C@ 0<> IF
            \ H==0 and R==0 → P1==P2, use doubling
            _ECA-P1X @ _ECA-P1Y @ _ECA-P1Z @
            _ECA-RX @ _ECA-RY @ _ECA-RZ @ EC-DOUBLE EXIT
        THEN
        \ H==0, R≠0 → P1==-P2, result = infinity
        _EC-ZERO _ECA-RX @ 32 CMOVE
        _EC-ONE  _ECA-RY @ 32 CMOVE
        _EC-ZERO _ECA-RZ @ 32 CMOVE EXIT
    THEN
    \ H² and H³
    _EC-T1 _EC-T1 _EC-T4 FMUL                    \ T4 = H²
    _EC-T4 _EC-T1 _EC-T6 FMUL                    \ T6 = H³
    \ U1*H²
    _EC-T2 _EC-T4 _EC-T2 FMUL                    \ T2 = U1*H²
    \ Rx = R² - H³ - 2*U1*H²
    _EC-T3 _EC-T3 _ECA-RX @ FMUL                 \ Rx = R²
    _ECA-RX @ _EC-T6 _ECA-RX @ FSUB              \ Rx = R² - H³
    _EC-T2 _EC-T2 _EC-T4 FADD                    \ T4 = 2*U1*H²
    _ECA-RX @ _EC-T4 _ECA-RX @ FSUB              \ Rx = R²-H³-2*U1*H²
    \ Ry = R*(U1*H² - Rx) - S1*H³
    _EC-T2 _ECA-RX @ _EC-T4 FSUB                 \ T4 = U1*H² - Rx
    \ (T2 was overwritten as 2*U1*H² above; we need the original U1*H².)
    \ Fix: T2 currently = 2*U1*H².  We need U1*H² = T4/2... no.
    \ Let's recalculate: T4 = 2*U1*H²  so U1*H² = T4/2 ... messy.
    \ Instead let's re-derive from T4:  U1*H² - Rx = (T4/2 ... no)

    \ Actually T2 = U1*H² before it was doubled.  We doubled it IN T4.
    \ T2 itself was overwritten by U1*H².  Then T4=T2+T2=2*U1*H².
    \ But we already used T2 as source for T4 = T2+T2, so T2 still = U1*H².
    \ FADD doesn't modify its source operands — only writes to dest.
    \ So T2 still holds U1*H².   Good.
    _EC-T2 _ECA-RX @ _EC-T4 FSUB                 \ T4 = U1*H² - Rx
    _EC-T3 _EC-T4 _ECA-RY @ FMUL                 \ Ry = R*(U1*H²-Rx)
    _EC-T5 _EC-T6 _EC-T4 FMUL                    \ T4 = S1*H³
    _ECA-RY @ _EC-T4 _ECA-RY @ FSUB              \ Ry = R*(U1*H²-Rx)-S1*H³
    \ Rz = H*Z1*Z2
    _EC-T1 _ECA-P1Z @ _EC-T4 FMUL               \ T4 = H*Z1
    _EC-T4 _ECA-P2Z @ _ECA-RZ @ FMUL            \ Rz = H*Z1*Z2
;

\ EC-AFFINE ( Jx Jy Jz Ax Ay -- )
\   Convert Jacobian (X, Y, Z) → affine (x, y) = (X/Z², Y/Z³).
VARIABLE _ECAF-JX  VARIABLE _ECAF-JY  VARIABLE _ECAF-JZ
VARIABLE _ECAF-AX  VARIABLE _ECAF-AY

: EC-AFFINE ( Jx Jy Jz Ax Ay -- )
    _ECAF-AY !  _ECAF-AX !
    _ECAF-JZ !  _ECAF-JY !  _ECAF-JX !
    PRIME-P256
    _ECAF-JZ @ _EC-T1 FINV                       \ T1 = Z⁻¹
    _EC-T1 _EC-T1 _EC-T2 FMUL                    \ T2 = Z⁻²
    _EC-T2 _EC-T1 _EC-T3 FMUL                    \ T3 = Z⁻³
    _ECAF-JX @ _EC-T2 _ECAF-AX @ FMUL            \ Ax = X*Z⁻²
    _ECAF-JY @ _EC-T3 _ECAF-AY @ FMUL            \ Ay = Y*Z⁻³
;

\ EC-MUL ( k Px Py Rx Ry -- )
\   Scalar multiplication: R = k*P  (double-and-add, MSB first).
\   k is a 32-byte little-endian scalar, matching Field ALU values.
\   P is affine (Px, Py).
\   Result R is affine (Rx, Ry).  Uses _EC-AX/AY/AZ as accumulator.
VARIABLE _ECM-K   VARIABLE _ECM-PX  VARIABLE _ECM-PY
VARIABLE _ECM-RX  VARIABLE _ECM-RY

: EC-MUL ( k Px Py Rx Ry -- )
    _ECM-RY !  _ECM-RX !
    _ECM-PY !  _ECM-PX !  _ECM-K !
    PRIME-P256
    \ Init accumulator to infinity (0, 1, 0)
    _EC-ZERO _EC-AX 32 CMOVE
    _EC-ONE  _EC-AY 32 CMOVE
    _EC-ZERO _EC-AZ 32 CMOVE
    \ Set up P in Jacobian: (Px, Py, 1)
    _ECM-PX @ _EC-QX 32 CMOVE
    _ECM-PY @ _EC-QY 32 CMOVE
    _EC-ONE   _EC-QZ 32 CMOVE
    \ Double-and-add, MSB first, 256 bits
    256 0 DO
        \ Double accumulator
        _EC-AX _EC-AY _EC-AZ
        _EC-RX _EC-RY _EC-RZ EC-DOUBLE
        _EC-RX _EC-AX 32 CMOVE
        _EC-RY _EC-AY 32 CMOVE
        _EC-RZ _EC-AZ 32 CMOVE
        \ Test bit from most-significant to least-significant.
        31 I 3 RSHIFT - _ECM-K @ + C@    \ byte
        7 I 7 AND - RSHIFT 1 AND         \ bit value
        IF
            \ Add P to accumulator
            _EC-AX _EC-AY _EC-AZ
            _EC-QX _EC-QY _EC-QZ
            _EC-RX _EC-RY _EC-RZ EC-ADD
            _EC-RX _EC-AX 32 CMOVE
            _EC-RY _EC-AY 32 CMOVE
            _EC-RZ _EC-AZ 32 CMOVE
        THEN
    LOOP
    \ Convert to affine
    _EC-AX _EC-AY _EC-AZ _ECM-RX @ _ECM-RY @ EC-AFFINE
;

\ --- ECDSA Signature Decoding ---
\ DER-encoded ECDSA signature: SEQUENCE { INTEGER r, INTEGER s }
\ Each INTEGER may have a leading 0x00 byte if MSB is set.
CREATE _ECDSA-R   32 ALLOT    \ decoded r (32 bytes, zero-padded)
CREATE _ECDSA-S   32 ALLOT    \ decoded s (32 bytes, zero-padded)

VARIABLE _BN-A
VARIABLE _BN-B
VARIABLE _BN-OUT
VARIABLE _BN-BORROW

: _BN256-ZERO? ( addr -- flag )
    32 0 DO
        DUP I + C@ 0<> IF DROP FALSE UNLOOP EXIT THEN
    LOOP
    DROP TRUE ;

: _BN256-U< ( a b -- flag )
    _BN-B ! _BN-A !
    32 0 DO
        _BN-A @ 31 I - + C@
        _BN-B @ 31 I - + C@
        2DUP <> IF < UNLOOP EXIT THEN
        2DROP
    LOOP
    FALSE ;

: _BN256-SUB ( a b out -- )
    _BN-OUT ! _BN-B ! _BN-A ! 0 _BN-BORROW !
    32 0 DO
        _BN-A @ I + C@ _BN-B @ I + C@ - _BN-BORROW @ -
        DUP 0< IF 256 + 1 _BN-BORROW ! ELSE 0 _BN-BORROW ! THEN
        _BN-OUT @ I + C!
    LOOP ;

VARIABLE _B2L-SRC
VARIABLE _B2L-LEN
VARIABLE _B2L-DST

\ Copy len big-endian bytes into w little-endian bytes, zero-padded.
: _BE>LE-W ( src len dst w -- )
    OVER SWAP 0 FILL
    _B2L-DST ! _B2L-LEN ! _B2L-SRC !
    _B2L-LEN @ 0 ?DO
        _B2L-SRC @ I + C@
        _B2L-DST @ _B2L-LEN @ 1- I - + C!
    LOOP ;

: _BE>LE32 ( src len dst -- )  32 _BE>LE-W ;

VARIABLE _EDS-POS
VARIABLE _EDS-END
VARIABLE _EDS-LEN
VARIABLE _EDS-DST
VARIABLE _EDS-W
VARIABLE _EDS-R
VARIABLE _EDS-S

\ Read one positive, minimally encoded DER INTEGER of at most _EDS-W
\ bytes into dst, little-endian and zero-padded to that width.
: _ECDSA-DECODE-INT ( pos end dst -- next flag )
    _EDS-DST ! _EDS-END ! _EDS-POS !
    _EDS-POS @ 2 + _EDS-END @ > IF _EDS-POS @ -1 EXIT THEN
    _EDS-POS @ C@ 2 <> IF _EDS-POS @ -1 EXIT THEN
    _EDS-POS @ 1+ C@ DUP _EDS-LEN !
    DUP 0= OVER _EDS-W @ 1+ > OR IF DROP _EDS-POS @ -1 EXIT THEN
    _EDS-POS @ 2 + OVER + DUP _EDS-END @ > IF
        DROP DROP _EDS-POS @ -1 EXIT
    THEN
    SWAP DROP                         \ next
    _EDS-POS @ 2 +                   \ next value
    _EDS-LEN @ _EDS-W @ 1+ = IF
        DUP C@ 0<> IF 2DROP _EDS-POS @ -1 EXIT THEN
        DUP 1+ C@ 128 AND 0= IF 2DROP _EDS-POS @ -1 EXIT THEN
        1+ _EDS-W @
    ELSE
        DUP C@ 128 AND IF 2DROP _EDS-POS @ -1 EXIT THEN
        _EDS-LEN @ 1 > IF
            DUP C@ 0= IF
                DUP 1+ C@ 128 AND 0= IF
                    2DROP _EDS-POS @ -1 EXIT
                THEN
            THEN
        THEN
        _EDS-LEN @
    THEN
    _EDS-DST @ _EDS-W @ _BE>LE-W 0 ;

\ _ECDSA-DECODE ( sig slen r s w -- flag )
\   Decode a DER ECDSA-Sig-Value, a SEQUENCE of two INTEGERs of at most w
\   bytes, into little-endian r and s of w bytes.  0 on success, -1 on
\   error.  The short-form SEQUENCE length covers curves up to P-384.
: _ECDSA-DECODE ( sig slen r s w -- flag )
    _EDS-W ! _EDS-S ! _EDS-R !
    2DUP + _EDS-END !
    DUP 8 < OVER _EDS-W @ 2* 8 + > OR IF 2DROP -1 EXIT THEN
    OVER C@ 48 <> IF 2DROP -1 EXIT THEN
    OVER 1+ C@ OVER 2 - <> IF 2DROP -1 EXIT THEN
    DROP 2 + _EDS-END @ _EDS-R @ _ECDSA-DECODE-INT
    IF DROP -1 EXIT THEN
    _EDS-END @ _EDS-S @ _ECDSA-DECODE-INT
    IF DROP -1 EXIT THEN
    _EDS-END @ <> IF -1 EXIT THEN
    0 ;

\ ECDSA-DECODE-SIG ( sig slen -- flag )
\   Decode a DER-encoded P-256 signature into _ECDSA-R and _ECDSA-S.
\   Returns 0 on success, -1 on error.
: ECDSA-DECODE-SIG ( sig slen -- flag )
    _ECDSA-R _ECDSA-S 32 _ECDSA-DECODE ;

\ --- Modular arithmetic over the curve order n ---
\ We need s⁻¹ mod n and multiplications mod n for ECDSA verify.
\ Use PRIME-CUSTOM with P256-N loaded as the prime.

\ A zero p_inv selects the Field ALU's ordinary modular reduction.  The
\ Montgomery interface requires a full 256-bit inverse and Montgomery-domain
\ operands; the former 64-bit value satisfied neither contract.
CREATE _P256-N-INV 32 ALLOT
_P256-N-INV 32 0 FILL

\ ECDSA-MOD-N-INV ( a out -- )  compute a^(n-2) mod n via FINV
: ECDSA-MOD-N-INIT ( -- )
    3 GF-PRIME                             \ custom prime
    P256-N _P256-N-INV LOAD-PRIME ;        \ load n and its inverse

\ ECDSA-P256-VERIFY ( hash pubkey sig slen -- flag )
\   Verify an ECDSA-P256-SHA256 signature.
\   hash  = 32-byte SHA-256 digest of the signed content
\   pubkey = 65 bytes (04 || x || y) uncompressed P-256 public key
\   sig   = DER-encoded signature, slen = its length
\   Returns 0 on valid, -1 on invalid.
VARIABLE _EPV-HASH
VARIABLE _EPV-PUB
CREATE _EPV-QX 32 ALLOT
CREATE _EPV-QY 32 ALLOT
CREATE _EPV-U1 32 ALLOT
CREATE _EPV-U2 32 ALLOT
CREATE _EPV-SINV 32 ALLOT
CREATE _EPV-AX 32 ALLOT
CREATE _EPV-AY 32 ALLOT
CREATE _EPV-Z 32 ALLOT
CREATE _EPV-V 32 ALLOT

: _EPV-PUBKEY-VALID? ( pubkey -- flag )
    DUP C@ 4 <> IF DROP FALSE EXIT THEN
    DUP 1+ 32 _EPV-QX _BE>LE32
    33 + 32 _EPV-QY _BE>LE32
    _EPV-QX P256-P _BN256-U< 0= IF FALSE EXIT THEN
    _EPV-QY P256-P _BN256-U< 0= IF FALSE EXIT THEN
    PRIME-P256
    _EPV-QY _EPV-QY _EC-T1 FMUL
    _EPV-QX _EPV-QX _EC-T2 FMUL
    _EC-T2 _EPV-QX _EC-T2 FMUL
    P256-A _EPV-QX _EC-T3 FMUL
    _EC-T2 _EC-T3 _EC-T2 FADD
    _EC-T2 P256-B _EC-T2 FADD
    _EC-T1 _EC-T2 _EC-T3 FCEQ
    _EC-T3 C@ 0<> ;

: ECDSA-P256-VERIFY ( hash pubkey sig slen -- flag )
    \ 1. Decode DER signature → r, s
    ECDSA-DECODE-SIG
    0<> IF 2DROP -1 EXIT THEN
    _EPV-PUB !  _EPV-HASH !
    \ 2. Validate scalar ranges and the uncompressed public point.
    _ECDSA-R _BN256-ZERO? IF -1 EXIT THEN
    _ECDSA-S _BN256-ZERO? IF -1 EXIT THEN
    _ECDSA-R P256-N _BN256-U< 0= IF -1 EXIT THEN
    _ECDSA-S P256-N _BN256-U< 0= IF -1 EXIT THEN
    _EPV-PUB @ _EPV-PUBKEY-VALID? 0= IF -1 EXIT THEN
    \ SHA-256 and X.509 integers are big-endian; the Field ALU is LE.
    _EPV-HASH @ 32 _EPV-Z _BE>LE32
    \ 3. Compute s⁻¹ mod n
    ECDSA-MOD-N-INIT
    _ECDSA-S _EPV-SINV FINV                \ s_inv = s^(n-2) mod n
    \ 4. u1 = hash * s⁻¹ mod n
    _EPV-Z _EPV-SINV _EPV-U1 FMUL
    \ 5. u2 = r * s⁻¹ mod n
    _ECDSA-R _EPV-SINV _EPV-U2 FMUL
    \ 6. R = u1*G + u2*Q
    PRIME-P256
    _EPV-U1 P256-GX P256-GY _EC-U1X _EC-U1Y EC-MUL    \ u1*G
    _EC-AZ _BN256-ZERO? IF _EC-ZERO ELSE _EC-ONE THEN
    _EC-U1Z 32 CMOVE
    _EPV-U2 _EPV-QX _EPV-QY _EC-U2X _EC-U2Y EC-MUL    \ u2*Q
    _EC-AZ _BN256-ZERO? IF _EC-ZERO ELSE _EC-ONE THEN
    _EC-U2Z 32 CMOVE
    \ Add the two affine points (convert to Jacobian, add, convert back)
    _EC-U1X _EC-U1Y _EC-U1Z
    _EC-U2X _EC-U2Y _EC-U2Z
    _EC-RX _EC-RY _EC-RZ EC-ADD
    _EC-RZ _BN256-ZERO? IF -1 EXIT THEN
    _EC-RX _EC-RY _EC-RZ _EPV-AX _EPV-AY EC-AFFINE
    \ 7. Check r = Rx mod n.  Since p < 2n, at most one subtraction.
    _EPV-AX P256-N _BN256-U< IF
        _EPV-AX _EPV-V 32 CMOVE
    ELSE
        _EPV-AX P256-N _EPV-V _BN256-SUB
    THEN
    _ECDSA-R _EPV-V _EC-T1 FCEQ
    _EC-T1 C@ 0<> IF 0 ELSE -1 THEN
;

\ =====================================================================
\  §16.7c.1  Multi-precision Montgomery arithmetic and RSA verification
\ =====================================================================
\
\  Numbers are little-endian strings of 256-bit digits, the Field ALU's
\  operand width; a number of D digits occupies 32*D bytes.  A Montgomery
\  context holds one odd modulus n of D digits with R = 2^(256*D): the
\  digit inverse n' = -n^-1 mod 2^256, R^2 mod n, the number one, and the
\  product scratch.
\
\  MPM-MUL is coarsely integrated operand scanning (CIOS) with 256-bit
\  words.  Each step T[j] + a[j]*b[i] + C runs as one FMUL-RAW and two
\  FMUL-ADD-RAW on the Field ALU.  The 512-bit sum cannot wrap, because
\  (2^256-1) + (2^256-1)^2 + (2^256-1) = 2^512-1, so the carry digit C
\  comes back exact in the high half.  RSA of every width and the P-384
\  field and scalar arithmetic share this one definition; a hardware
\  Montgomery unit would replace MPM-MUL behind the same words.
\
\  The scratch below is shared, so these words run on core 0 under their
\  caller's serialization, as the other certificate primitives do.

CREATE _MPM-ONE 32 ALLOT
_MPM-ONE 32 0 FILL  1 _MPM-ONE C!
CREATE _MPM-ZERO 32 ALLOT
_MPM-ZERO 32 0 FILL
CREATE _MPM-TWO 32 ALLOT
_MPM-TWO 32 0 FILL  2 _MPM-TWO C!
CREATE _MPM-LO 32 ALLOT
CREATE _MPM-HI 32 ALLOT
CREATE _MPM-C 32 ALLOT
CREATE _MPM-M 32 ALLOT
CREATE _MPM-X0 32 ALLOT
CREATE _MPM-X1 32 ALLOT

\ (C, dst) <- t + a*b + C, with the carry digit C in _MPM-C.
: _MPM-STEP ( t a b dst -- )
    >R _MPM-LO _MPM-HI FMUL-RAW
    _MPM-ONE _MPM-LO _MPM-HI FMUL-ADD-RAW
    _MPM-C _MPM-ONE R> _MPM-C FMUL-ADD-RAW ;

\ (hi, lo) <- t + C.
: _MPM-ADD-C ( t lo hi -- )
    >R >R _MPM-ONE _MPM-LO _MPM-HI FMUL-RAW
    _MPM-C _MPM-ONE R> R> FMUL-ADD-RAW ;

\ --- Limb arithmetic on 64-bit cells ---

VARIABLE _MPA-A
VARIABLE _MPA-B
VARIABLE _MPA-D
VARIABLE _MPC-N

\ dst <- a + b over limbs cells, answering the carry, 0 or 1.  dst may be
\ a or b.
: _MP-ADD ( a b dst limbs -- carry )
    >R _MPA-D ! _MPA-B ! _MPA-A !
    0 R> 0 ?DO
        _MPA-A @ I CELLS + @
        _MPA-B @ I CELLS + @ OVER +
        TUCK U> 1 AND
        -ROT OVER +
        DUP _MPA-D @ I CELLS + !
        0= AND OR
    LOOP ;

\ dst <- a - b over limbs cells, answering the borrow, 0 or 1.  dst may
\ be a or b.
: _MP-SUB ( a b dst limbs -- borrow )
    >R _MPA-D ! _MPA-B ! _MPA-A !
    0 R> 0 ?DO
        _MPA-A @ I CELLS + @
        _MPA-B @ I CELLS + @
        2DUP U< 1 AND -ROT -
        ROT OVER 0= OVER AND -ROT -
        _MPA-D @ I CELLS + !
        OR
    LOOP ;

: _MP-U< ( a b limbs -- flag )
    DUP _MPC-N ! 0 ?DO
        OVER _MPC-N @ 1- I - CELLS + @
        OVER _MPC-N @ 1- I - CELLS + @
        2DUP <> IF U< NIP NIP UNLOOP EXIT THEN
        2DROP
    LOOP
    2DROP FALSE ;

: _MP-ZERO? ( a limbs -- flag )
    0 ?DO
        DUP I CELLS + @ IF DROP FALSE UNLOOP EXIT THEN
    LOOP
    DROP TRUE ;

\ The bit length of one cell, and of a number, zero for zero.
: _MP-CELL-BITS ( x -- n )
    0 SWAP BEGIN ?DUP WHILE 1 RSHIFT SWAP 1+ SWAP REPEAT ;

: _MP-BITS ( a limbs -- bits )
    DUP 0 ?DO
        2DUP 1- I - CELLS + @ ?DUP IF
            _MP-CELL-BITS SWAP 1- I - 6 LSHIFT + NIP UNLOOP EXIT
        THEN
    LOOP
    2DROP 0 ;

\ Copy u big-endian bytes into a number of digits digits, zero-padded.
: _MP-BE> ( src u dst digits -- )  5 LSHIFT _BE>LE-W ;

\ Copy a number's low u bytes out big-endian.
: _MP>BE ( src dst u -- )
    DUP 0 ?DO
        2 PICK OVER 1- I - + C@
        2 PICK I + C!
    LOOP
    DROP 2DROP ;

\ --- Contexts ---

\ A context is a header, then the modulus, n', R^2 and one, then the
\ product scratch of D+2 digits.
 0 CONSTANT MPM.DIGITS
 8 CONSTANT MPM.BITS
16 CONSTANT MPM.N
24 CONSTANT MPM.NINV
32 CONSTANT MPM.R2
40 CONSTANT MPM.UNIT
48 CONSTANT MPM.T

: MPM-CONTEXT-SIZE ( digits -- u )  7 LSHIFT 160 + ;

: _MPM-LIMBS ( ctx -- limbs )  MPM.DIGITS + @ 2 LSHIFT ;

VARIABLE _MPM-X

\ out <- a + b mod n, for a, b < n.
: MPM-ADD ( a b out ctx -- )
    _MPM-X ! DUP >R _MPM-X @ _MPM-LIMBS _MP-ADD
    R@ _MPM-X @ MPM.N + @ _MPM-X @ _MPM-LIMBS _MP-U< 0= OR IF
        R@ _MPM-X @ MPM.N + @ R@ _MPM-X @ _MPM-LIMBS _MP-SUB DROP
    THEN
    R> DROP ;

\ out <- a - b mod n, for a, b < n.
: MPM-SUB ( a b out ctx -- )
    _MPM-X ! DUP >R _MPM-X @ _MPM-LIMBS _MP-SUB IF
        R@ _MPM-X @ MPM.N + @ R@ _MPM-X @ _MPM-LIMBS _MP-ADD DROP
    THEN
    R> DROP ;

VARIABLE _MPM-CTX
VARIABLE _MPM-DG
VARIABLE _MPM-TA
VARIABLE _MPM-NA
VARIABLE _MPM-A
VARIABLE _MPM-B
VARIABLE _MPM-BI

: _MPM-T@ ( j -- addr )  5 LSHIFT _MPM-TA @ + ;

\ out <- a*b*R^-1 mod n, for a, b < n.  out may be a or b.
: MPM-MUL ( a b out ctx -- )
    DUP _MPM-CTX !
    DUP MPM.DIGITS + @ _MPM-DG !
    DUP MPM.N + @ _MPM-NA !
    MPM.T + @ _MPM-TA !
    >R _MPM-B ! _MPM-A !
    _MPM-TA @ _MPM-DG @ 2 + 5 LSHIFT 0 FILL
    _MPM-DG @ 0 DO
        I 5 LSHIFT _MPM-B @ + _MPM-BI !
        \ T <- T + a*b[i]
        _MPM-C 32 0 FILL
        _MPM-DG @ 0 DO
            I _MPM-T@  I 5 LSHIFT _MPM-A @ +  _MPM-BI @  I _MPM-T@
            _MPM-STEP
        LOOP
        _MPM-DG @ _MPM-T@ DUP _MPM-DG @ 1+ _MPM-T@ _MPM-ADD-C
        \ m <- T[0]*n' mod 2^256, then T <- (T + m*n) / 2^256
        0 _MPM-T@ _MPM-CTX @ MPM.NINV + @ _MPM-M _MPM-HI FMUL-RAW
        _MPM-C 32 0 FILL
        0 _MPM-T@ _MPM-M _MPM-NA @ _MPM-LO _MPM-STEP
        _MPM-DG @ 1 ?DO
            I _MPM-T@  _MPM-M  I 5 LSHIFT _MPM-NA @ +  I 1- _MPM-T@
            _MPM-STEP
        LOOP
        _MPM-DG @ _MPM-T@  _MPM-DG @ 1- _MPM-T@  _MPM-C _MPM-ADD-C
        _MPM-DG @ 1+ _MPM-T@  _MPM-DG @ _MPM-T@  _MPM-HI _MPM-ADD-C
    LOOP
    \ T < 2n, so one subtraction reduces it.
    _MPM-DG @ _MPM-T@ 4 _MP-ZERO? 0=
    0 _MPM-T@ _MPM-NA @ _MPM-DG @ 2 LSHIFT _MP-U< 0= OR IF
        0 _MPM-T@ _MPM-NA @ 0 _MPM-T@ _MPM-DG @ 2 LSHIFT _MP-SUB DROP
    THEN
    0 _MPM-T@ R> _MPM-DG @ 5 LSHIFT MOVE ;

\ x <- 2x mod n, for x < n.
: _MPM-DOUBLE ( x ctx -- )
    >R DUP DUP DUP R@ _MPM-LIMBS _MP-ADD
    OVER R@ MPM.N + @ R@ _MPM-LIMBS _MP-U< 0= OR IF
        DUP R@ MPM.N + @ OVER R@ _MPM-LIMBS _MP-SUB DROP
    THEN
    DROP R> DROP ;

\ n' = -n^-1 mod 2^256 by Newton's iteration x <- x*(2 - n*x), which
\ doubles the correct low bits each round: odd n is its own inverse mod 8,
\ and seven rounds reach 384 bits.
: _MPM-NINV ( ctx -- )
    DUP MPM.N + @ _MPM-X0 32 MOVE
    7 0 DO
        DUP MPM.N + @ _MPM-X0 _MPM-X1 _MPM-HI FMUL-RAW
        _MPM-TWO _MPM-X1 _MPM-X1 4 _MP-SUB DROP
        _MPM-X0 _MPM-X1 _MPM-X0 _MPM-HI FMUL-RAW
    LOOP
    _MPM-ZERO _MPM-X0 ROT MPM.NINV + @ 4 _MP-SUB DROP ;

VARIABLE _MPM-I

\ R^2 mod n: from 2^(bits-1), which is below n, double to R mod n and on to
\ 2^D * R, the Montgomery form of 2^D; eight Montgomery squarings then give
\ the form of (2^D)^256 = R, which is R^2.
: _MPM-R2 ( ctx -- )
    _MPM-I !
    _MPM-I @ MPM.R2 + @ _MPM-I @ MPM.DIGITS + @ 5 LSHIFT 0 FILL
    _MPM-I @ MPM.BITS + @ 1-
    DUP 3 RSHIFT _MPM-I @ MPM.R2 + @ +
    1 ROT 7 AND LSHIFT SWAP C!
    _MPM-I @ MPM.DIGITS + @ 8 LSHIFT _MPM-I @ MPM.BITS + @ - 1+
    _MPM-I @ MPM.DIGITS + @ +
    0 ?DO _MPM-I @ MPM.R2 + @ _MPM-I @ _MPM-DOUBLE LOOP
    8 0 DO
        _MPM-I @ MPM.R2 + @ DUP DUP _MPM-I @ MPM-MUL
    LOOP ;

\ Set up a context for an odd modulus of digits little-endian digits whose
\ top digit is not zero.  The modulus is copied in.  ior is 0 or -1.
: MPM-INIT ( modulus digits ctx -- ior )
    OVER 1 < IF DROP 2DROP -1 EXIT THEN
    _MPM-I !
    DUP _MPM-I @ MPM.DIGITS + !
    5 LSHIFT
    _MPM-I @ 64 + _MPM-I @ MPM.N + !
    DUP _MPM-I @ 64 + + _MPM-I @ MPM.NINV + !
    DUP _MPM-I @ 96 + + _MPM-I @ MPM.R2 + !
    DUP 2* _MPM-I @ 96 + + _MPM-I @ MPM.UNIT + !
    DUP 3 * _MPM-I @ 96 + + _MPM-I @ MPM.T + !
    _MPM-I @ MPM.N + @ SWAP MOVE
    _MPM-I @ MPM.N + @ C@ 1 AND 0= IF -1 EXIT THEN
    _MPM-I @ MPM.N + @ _MPM-I @ MPM.DIGITS + @ 1- 5 LSHIFT +
        4 _MP-ZERO? IF -1 EXIT THEN
    _MPM-I @ MPM.N + @ _MPM-I @ _MPM-LIMBS _MP-BITS
    DUP 2 < IF DROP -1 EXIT THEN
    _MPM-I @ MPM.BITS + !
    _MPM-I @ MPM.UNIT + @ _MPM-I @ MPM.DIGITS + @ 5 LSHIFT 0 FILL
    1 _MPM-I @ MPM.UNIT + @ C!
    _MPM-I @ DUP _MPM-NINV _MPM-R2
    0 ;

\ a -> a*R mod n, and back.
: MPM-TO ( a out ctx -- )  >R SWAP R@ MPM.R2 + @ ROT R> MPM-MUL ;
: MPM-FROM ( a out ctx -- )  >R SWAP R@ MPM.UNIT + @ ROT R> MPM-MUL ;

VARIABLE _MPE-BASE
VARIABLE _MPE-EXP
VARIABLE _MPE-EXP-U
VARIABLE _MPE-OUT
VARIABLE _MPE-CTX
VARIABLE _MPE-STARTED

\ out <- base^exp, both in Montgomery form; exp is exp-u big-endian bytes.
\ out must not be base.
: MPM-EXP ( base exp exp-u out ctx -- )
    _MPE-CTX ! _MPE-OUT ! _MPE-EXP-U ! _MPE-EXP ! _MPE-BASE !
    0 _MPE-STARTED !
    _MPE-EXP-U @ 0 ?DO
        _MPE-EXP @ I + C@
        8 0 DO
            _MPE-STARTED @ IF
                _MPE-OUT @ DUP DUP _MPE-CTX @ MPM-MUL
            THEN
            DUP 128 AND IF
                _MPE-STARTED @ IF
                    _MPE-OUT @ _MPE-BASE @ _MPE-OUT @ _MPE-CTX @ MPM-MUL
                ELSE
                    _MPE-BASE @ _MPE-OUT @
                    _MPE-CTX @ MPM.DIGITS + @ 5 LSHIFT MOVE
                    -1 _MPE-STARTED !
                THEN
            THEN
            2*
        LOOP
        DROP
    LOOP
    _MPE-STARTED @ 0= IF
        _MPE-CTX @ MPM.UNIT + @ _MPE-OUT @ _MPE-CTX @ MPM-TO
    THEN ;

\ --- RSA public keys and signature verification ---
\
\ An RSA public key is four cells: the big-endian modulus and its length
\ in bytes, then the big-endian public exponent and its length.  The
\ verification words take a digest of 32, 48 or 64 bytes, which selects
\ SHA-256, SHA-384 or SHA-512, and answer 0 for a valid signature, -1 for
\ an invalid one, RSA-E-BUSY when RSA runs elsewhere or off core 0, and
\ RSA-E-ALLOC when its workspace cannot grow.

 0 CONSTANT RSAK.N
 8 CONSTANT RSAK.N-U
16 CONSTANT RSAK.E
24 CONSTANT RSAK.E-U
32 CONSTANT /RSA-KEY

-2 CONSTANT RSA-E-BUSY
-3 CONSTANT RSA-E-ALLOC

\ One workspace, grown to the widest modulus seen: a context and three
\ numbers, the signature, the accumulator and the encoded message.
VARIABLE _RSA-WS
VARIABLE _RSA-WS-U
VARIABLE _RSA-DG
VARIABLE _RSA-KEY
VARIABLE _RSA-BUSY
0 _RSA-WS !  0 _RSA-WS-U !  0 _RSA-BUSY !

: _RSA-CTX ( -- ctx )  _RSA-WS @ ;
: _RSA-S ( -- a )  _RSA-WS @ _RSA-DG @ MPM-CONTEXT-SIZE + ;
: _RSA-ACC ( -- a )  _RSA-S _RSA-DG @ 5 LSHIFT + ;
: _RSA-EM ( -- a )  _RSA-ACC _RSA-DG @ 5 LSHIFT + ;

: _RSA-WORKSPACE ( digits -- ior )
    DUP MPM-CONTEXT-SIZE SWAP 96 * +
    DUP _RSA-WS-U @ <= IF DROP 0 EXIT THEN
    _RSA-WS @ ?DUP IF FREE 0 _RSA-WS ! 0 _RSA-WS-U ! THEN
    DUP ALLOCATE IF 2DROP RSA-E-ALLOC EXIT THEN
    _RSA-WS ! _RSA-WS-U ! 0 ;

\ Admit the key and set up its context: a canonical modulus (nonzero top
\ byte, odd) and an exponent of at most the modulus' length.
: _RSA-PREPARE ( key -- ior )
    DUP _RSA-KEY !
    DUP RSAK.N-U + @ 1 < IF DROP -1 EXIT THEN
    DUP RSAK.E-U + @ 1 < IF DROP -1 EXIT THEN
    DUP RSAK.E-U + @ OVER RSAK.N-U + @ > IF DROP -1 EXIT THEN
    DUP RSAK.N + @ C@ 0= IF DROP -1 EXIT THEN
    DUP RSAK.N + @ OVER RSAK.N-U + @ + 1- C@ 1 AND 0= IF DROP -1 EXIT THEN
    RSAK.N-U + @ 31 + 5 RSHIFT _RSA-DG !
    _RSA-DG @ _RSA-WORKSPACE ?DUP IF EXIT THEN
    _RSA-KEY @ RSAK.N + @ _RSA-KEY @ RSAK.N-U + @ _RSA-S _RSA-DG @ _MP-BE>
    _RSA-S _RSA-DG @ _RSA-CTX MPM-INIT ;

\ em <- sig^e mod n, big-endian at the modulus' length, for the prepared key.
: _RSA-APPLY ( sig sig-u em -- ior )
    >R
    DUP _RSA-KEY @ RSAK.N-U + @ <> IF 2DROP R> DROP -1 EXIT THEN
    _RSA-S _RSA-DG @ _MP-BE>
    _RSA-S _RSA-CTX MPM.N + @ _RSA-DG @ 2 LSHIFT _MP-U< 0= IF
        R> DROP -1 EXIT
    THEN
    _RSA-S _RSA-S _RSA-CTX MPM-TO
    _RSA-S _RSA-KEY @ RSAK.E + @ _RSA-KEY @ RSAK.E-U + @
        _RSA-ACC _RSA-CTX MPM-EXP
    _RSA-ACC _RSA-ACC _RSA-CTX MPM-FROM
    _RSA-ACC R> _RSA-KEY @ RSAK.N-U + @ _MP>BE
    0 ;

: _RSA-ENTER ( -- flag )
    COREID IF FALSE EXIT THEN
    _RSA-BUSY @ IF FALSE EXIT THEN
    -1 _RSA-BUSY ! TRUE ;

: _RSA-PUBLIC-BODY ( sig sig-u key em -- ior )
    >R _RSA-PREPARE ?DUP IF NIP NIP R> DROP EXIT THEN
    R> _RSA-APPLY ;

\ em <- sig^e mod n at the modulus' length.  ior is 0, -1 for an invalid
\ key or a signature that is not below the modulus, RSA-E-BUSY or
\ RSA-E-ALLOC.
: RSA-PUBLIC ( sig sig-u key em -- ior )
    _RSA-ENTER 0= IF 2DROP 2DROP RSA-E-BUSY EXIT THEN
    ['] _RSA-PUBLIC-BODY CATCH
    0 _RSA-BUSY !
    ?DUP IF >R 2DROP 2DROP R> THROW THEN ;

\ DigestInfo prefixes, RFC 8017 section 9.2, note 1.
CREATE _RSA-DI-SHA256
    48 C, 49 C, 48 C, 13 C, 6 C, 9 C, 96 C, 134 C, 72 C, 1 C,
    101 C, 3 C, 4 C, 2 C, 1 C, 5 C, 0 C, 4 C, 32 C,
CREATE _RSA-DI-SHA384
    48 C, 65 C, 48 C, 13 C, 6 C, 9 C, 96 C, 134 C, 72 C, 1 C,
    101 C, 3 C, 4 C, 2 C, 2 C, 5 C, 0 C, 4 C, 48 C,
CREATE _RSA-DI-SHA512
    48 C, 81 C, 48 C, 13 C, 6 C, 9 C, 96 C, 134 C, 72 C, 1 C,
    101 C, 3 C, 4 C, 2 C, 3 C, 5 C, 0 C, 4 C, 64 C,
19 CONSTANT /RSA-DIGESTINFO

: _RSA-DIGESTINFO ( hash-u -- prefix | 0 )
    DUP 32 = IF DROP _RSA-DI-SHA256 EXIT THEN
    DUP 48 = IF DROP _RSA-DI-SHA384 EXIT THEN
    64 = IF _RSA-DI-SHA512 ELSE 0 THEN ;

VARIABLE _RPK-H
VARIABLE _RPK-HU
VARIABLE _RPK-EM
VARIABLE _RPK-K
VARIABLE _RPK-DI

\ EMSA-PKCS1-v1_5: em is 00 01 FF..FF 00 DigestInfo H, k bytes long, with
\ at least eight FF bytes.
: _RSA-PKCS1-EM? ( hash hash-u em k -- flag )
    _RPK-K ! _RPK-EM ! _RPK-HU ! _RPK-H !
    _RPK-HU @ _RSA-DIGESTINFO DUP _RPK-DI ! 0= IF -1 EXIT THEN
    _RPK-K @ 3 - /RSA-DIGESTINFO - _RPK-HU @ -
    DUP 8 < IF DROP -1 EXIT THEN
    _RPK-EM @ C@ 0<> _RPK-EM @ 1+ C@ 1 <> OR IF DROP -1 EXIT THEN
    DUP 0 ?DO
        _RPK-EM @ 2 + I + C@ 255 <> IF DROP -1 UNLOOP EXIT THEN
    LOOP
    _RPK-EM @ 2 + +
    DUP C@ IF DROP -1 EXIT THEN
    1+ DUP _RPK-DI @ /RSA-DIGESTINFO _XC-BYTES= 0= IF DROP -1 EXIT THEN
    /RSA-DIGESTINFO + _RPK-H @ _RPK-HU @ _XC-BYTES= IF 0 ELSE -1 THEN ;

VARIABLE _RH-A1
VARIABLE _RH-U1
VARIABLE _RH-A2
VARIABLE _RH-U2
VARIABLE _RH-DST
VARIABLE _RH-U

\ dst <- Hash(a1 || a2) for the hash whose digest is hash-u bytes: 32, 48
\ or 64.  Answers the BIOS status.
: _RSA-HASH2 ( a1 u1 a2 u2 dst hash-u -- status )
    _RH-U ! _RH-DST ! _RH-U2 ! _RH-A2 ! _RH-U1 ! _RH-A1 !
    _RH-U @ 32 = IF
        SHA256-INIT ?DUP IF EXIT THEN
        _RH-A1 @ _RH-U1 @ SHA256-UPDATE ?DUP IF SHA256-CLEAR DROP EXIT THEN
        _RH-A2 @ _RH-U2 @ SHA256-UPDATE ?DUP IF SHA256-CLEAR DROP EXIT THEN
        _RH-DST @ SHA256-FINAL EXIT
    THEN
    _RH-U @ 48 = IF SHA384-INIT ELSE SHA512-INIT THEN
    ?DUP IF EXIT THEN
    _RH-A1 @ _RH-U1 @ SHA512-UPDATE ?DUP IF SHA512-CLEAR DROP EXIT THEN
    _RH-A2 @ _RH-U2 @ SHA512-UPDATE ?DUP IF SHA512-CLEAR DROP EXIT THEN
    _RH-DST @ _RH-U @ 48 = IF SHA384-FINAL ELSE SHA512-FINAL THEN ;

: _RSA-BE32! ( u addr -- )
    OVER 24 RSHIFT 255 AND OVER C!
    OVER 16 RSHIFT 255 AND OVER 1+ C!
    OVER 8 RSHIFT 255 AND OVER 2 + C!
    SWAP 255 AND SWAP 3 + C! ;

CREATE _RSA-MGF-OUT 64 ALLOT
CREATE _RSA-MGF-CTR 4 ALLOT
VARIABLE _RMG-SEED
VARIABLE _RMG-HU
VARIABLE _RMG-DST
VARIABLE _RMG-LEN
VARIABLE _RMG-OFF
VARIABLE _RMG-I

\ dst[0..len) ^= MGF1(seed, len), seed and hash both hash-u bytes.
: _RSA-MGF1-XOR ( seed hash-u dst len -- status )
    _RMG-LEN ! _RMG-DST ! _RMG-HU ! _RMG-SEED !
    0 _RMG-OFF ! 0 _RMG-I !
    BEGIN _RMG-OFF @ _RMG-LEN @ < WHILE
        _RMG-I @ _RSA-MGF-CTR _RSA-BE32!
        _RMG-SEED @ _RMG-HU @ _RSA-MGF-CTR 4 _RSA-MGF-OUT _RMG-HU @
        _RSA-HASH2 ?DUP IF EXIT THEN
        _RMG-LEN @ _RMG-OFF @ - _RMG-HU @ MIN 0 ?DO
            _RSA-MGF-OUT I + C@
            _RMG-DST @ _RMG-OFF @ + I + DUP C@ ROT XOR SWAP C!
        LOOP
        _RMG-HU @ _RMG-OFF +!
        1 _RMG-I +!
    REPEAT
    0 ;

CREATE _RSA-PSS-MP 72 ALLOT       \ 8 zero bytes || mHash
CREATE _RSA-PSS-H2 64 ALLOT
VARIABLE _RPS-H
VARIABLE _RPS-HU
VARIABLE _RPS-EM
VARIABLE _RPS-EMLEN
VARIABLE _RPS-ZB
VARIABLE _RPS-DBLEN

\ EMSA-PSS verification, RFC 8017 section 9.1.2, with MGF1 over the same
\ hash and a salt as long as the hash, as TLS 1.3 requires.  em is the
\ k-byte RSA output and bits the modulus' bit length, so emBits = bits-1.
\ The check unmasks em in place.
: _RSA-PSS-EM? ( hash hash-u em k bits -- flag )
    1- DUP 7 + 3 RSHIFT DUP _RPS-EMLEN !
    3 LSHIFT SWAP - _RPS-ZB !
    \ Output bytes above emLen are zero.
    _RPS-EMLEN @ - DUP 0 ?DO
        OVER I + C@ IF 2DROP 2DROP -1 UNLOOP EXIT THEN
    LOOP
    + _RPS-EM !
    _RPS-HU ! _RPS-H !
    _RPS-HU @ _RSA-DIGESTINFO 0= IF -1 EXIT THEN
    _RPS-EMLEN @ _RPS-HU @ 2* 2 + < IF -1 EXIT THEN
    _RPS-EM @ _RPS-EMLEN @ + 1- C@ 188 <> IF -1 EXIT THEN
    _RPS-EMLEN @ _RPS-HU @ - 1- _RPS-DBLEN !
    \ The leftmost 8*emLen-emBits bits are zero before and after unmasking.
    _RPS-EM @ C@ 255 _RPS-ZB @ RSHIFT INVERT AND 255 AND IF -1 EXIT THEN
    _RPS-EM @ _RPS-DBLEN @ + _RPS-HU @ _RPS-EM @ _RPS-DBLEN @
        _RSA-MGF1-XOR IF -1 EXIT THEN
    _RPS-EM @ C@ 255 _RPS-ZB @ RSHIFT AND _RPS-EM @ C!
    \ DB = zeros || 01 || salt
    _RPS-DBLEN @ _RPS-HU @ - 1- 0 ?DO
        _RPS-EM @ I + C@ IF -1 UNLOOP EXIT THEN
    LOOP
    _RPS-EM @ _RPS-DBLEN @ _RPS-HU @ - 1- + C@ 1 <> IF -1 EXIT THEN
    \ H = Hash(8 zero bytes || mHash || salt)
    _RSA-PSS-MP 8 0 FILL
    _RPS-H @ _RSA-PSS-MP 8 + _RPS-HU @ MOVE
    _RSA-PSS-MP 8 _RPS-HU @ +
    _RPS-EM @ _RPS-DBLEN @ + _RPS-HU @ - _RPS-HU @
    _RSA-PSS-H2 _RPS-HU @ _RSA-HASH2 IF -1 EXIT THEN
    _RSA-PSS-H2 _RPS-EM @ _RPS-DBLEN @ + _RPS-HU @ _XC-BYTES=
    IF 0 ELSE -1 THEN ;

VARIABLE _RV-H
VARIABLE _RV-HU

: _RSA-VERIFY-PREFIX ( hash hash-u sig sig-u key -- ior )
    >R 2SWAP _RV-HU ! _RV-H ! R>
    _RSA-PREPARE ?DUP IF NIP NIP EXIT THEN
    _RSA-EM _RSA-APPLY ;

: _RSA-PKCS1-BODY ( hash hash-u sig sig-u key -- flag )
    _RSA-VERIFY-PREFIX ?DUP IF EXIT THEN
    _RV-H @ _RV-HU @ _RSA-EM _RSA-KEY @ RSAK.N-U + @ _RSA-PKCS1-EM? ;

: _RSA-PSS-BODY ( hash hash-u sig sig-u key -- flag )
    _RSA-VERIFY-PREFIX ?DUP IF EXIT THEN
    _RV-H @ _RV-HU @ _RSA-EM _RSA-KEY @ RSAK.N-U + @
    _RSA-CTX MPM.BITS + @ _RSA-PSS-EM? ;

: _RSA-GATED ( hash hash-u sig sig-u key xt -- flag )
    _RSA-ENTER 0= IF DROP 2DROP 2DROP DROP RSA-E-BUSY EXIT THEN
    CATCH
    0 _RSA-BUSY !
    ?DUP IF >R 2DROP 2DROP DROP R> THROW THEN ;

: RSA-PKCS1-VERIFY ( hash hash-u sig sig-u key -- flag )
    ['] _RSA-PKCS1-BODY _RSA-GATED ;

: RSA-PSS-VERIFY ( hash hash-u sig sig-u key -- flag )
    ['] _RSA-PSS-BODY _RSA-GATED ;

\ The public exponent every certificate key in the current profile uses.
CREATE RSA-E-65537  1 C, 0 C, 1 C,

\ =====================================================================
\  §16.7c.3  P-384 ECDSA verification
\ =====================================================================
\
\  NIST P-384 over the Montgomery module: two-digit contexts for the field
\  prime p and the group order n, Jacobian points with a = -3, and
\  Shamir's joint double-and-add for u1*G + u2*Q.  Field values stay in
\  Montgomery form; every number is 64 bytes, two little-endian digits
\  whose top 128 bits are zero.  The P-256 path above runs on the Field
\  ALU's built-in prime; P-384 has no such prime, so this software path
\  is the one definition until a wider field unit replaces MPM-MUL.

CREATE P384-P
    255 C, 255 C, 255 C, 255 C, 0 C, 0 C, 0 C, 0 C,
    0 C, 0 C, 0 C, 0 C, 255 C, 255 C, 255 C, 255 C,
    254 C, 255 C, 255 C, 255 C, 255 C, 255 C, 255 C, 255 C,
    255 C, 255 C, 255 C, 255 C, 255 C, 255 C, 255 C, 255 C,
    255 C, 255 C, 255 C, 255 C, 255 C, 255 C, 255 C, 255 C,
    255 C, 255 C, 255 C, 255 C, 255 C, 255 C, 255 C, 255 C,
    0 C, 0 C, 0 C, 0 C, 0 C, 0 C, 0 C, 0 C,
    0 C, 0 C, 0 C, 0 C, 0 C, 0 C, 0 C, 0 C,
\ = 0xFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFE
\     FFFFFFFF0000000000000000FFFFFFFF

CREATE P384-N
    115 C, 41 C, 197 C, 204 C, 106 C, 25 C, 236 C, 236 C,
    122 C, 167 C, 176 C, 72 C, 178 C, 13 C, 26 C, 88 C,
    223 C, 45 C, 55 C, 244 C, 129 C, 77 C, 99 C, 199 C,
    255 C, 255 C, 255 C, 255 C, 255 C, 255 C, 255 C, 255 C,
    255 C, 255 C, 255 C, 255 C, 255 C, 255 C, 255 C, 255 C,
    255 C, 255 C, 255 C, 255 C, 255 C, 255 C, 255 C, 255 C,
    0 C, 0 C, 0 C, 0 C, 0 C, 0 C, 0 C, 0 C,
    0 C, 0 C, 0 C, 0 C, 0 C, 0 C, 0 C, 0 C,
\ = 0xFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFC7634D81F4372DDF
\     581A0DB248B0A77AECEC196ACCC52973

CREATE P384-B
    239 C, 42 C, 236 C, 211 C, 237 C, 200 C, 133 C, 42 C,
    157 C, 209 C, 46 C, 138 C, 141 C, 57 C, 86 C, 198 C,
    90 C, 135 C, 19 C, 80 C, 143 C, 8 C, 20 C, 3 C,
    18 C, 65 C, 129 C, 254 C, 110 C, 156 C, 29 C, 24 C,
    25 C, 45 C, 248 C, 227 C, 107 C, 5 C, 142 C, 152 C,
    228 C, 231 C, 62 C, 226 C, 167 C, 47 C, 49 C, 179 C,
    0 C, 0 C, 0 C, 0 C, 0 C, 0 C, 0 C, 0 C,
    0 C, 0 C, 0 C, 0 C, 0 C, 0 C, 0 C, 0 C,
\ = 0xB3312FA7E23EE7E4988E056BE3F82D19181D9C6EFE8141120314088F5013875A
\     C656398D8A2ED19D2A85C8EDD3EC2AEF

CREATE P384-GX
    183 C, 10 C, 118 C, 114 C, 56 C, 94 C, 84 C, 58 C,
    108 C, 41 C, 85 C, 191 C, 93 C, 242 C, 2 C, 85 C,
    56 C, 42 C, 84 C, 130 C, 224 C, 65 C, 247 C, 89 C,
    152 C, 155 C, 167 C, 139 C, 98 C, 59 C, 29 C, 110 C,
    116 C, 173 C, 32 C, 243 C, 30 C, 199 C, 177 C, 142 C,
    55 C, 5 C, 139 C, 190 C, 34 C, 202 C, 135 C, 170 C,
    0 C, 0 C, 0 C, 0 C, 0 C, 0 C, 0 C, 0 C,
    0 C, 0 C, 0 C, 0 C, 0 C, 0 C, 0 C, 0 C,

CREATE P384-GY
    95 C, 14 C, 234 C, 144 C, 124 C, 29 C, 67 C, 122 C,
    157 C, 129 C, 126 C, 29 C, 206 C, 177 C, 96 C, 10 C,
    192 C, 184 C, 240 C, 181 C, 19 C, 49 C, 218 C, 233 C,
    124 C, 20 C, 154 C, 40 C, 189 C, 29 C, 244 C, 248 C,
    41 C, 220 C, 146 C, 146 C, 191 C, 152 C, 158 C, 93 C,
    111 C, 44 C, 38 C, 150 C, 74 C, 222 C, 23 C, 54 C,
    0 C, 0 C, 0 C, 0 C, 0 C, 0 C, 0 C, 0 C,
    0 C, 0 C, 0 C, 0 C, 0 C, 0 C, 0 C, 0 C,

2 MPM-CONTEXT-SIZE CONSTANT /P384-CTX
CREATE _P384-FP /P384-CTX ALLOT      \ arithmetic modulo p
CREATE _P384-FN /P384-CTX ALLOT      \ arithmetic modulo n
CREATE _P384-N-2 48 ALLOT            \ n-2, big-endian: the inverse's exponent

\ Montgomery forms of b, the generator and one, modulo p.
CREATE _P384-MB 64 ALLOT
CREATE _P384-MGX 64 ALLOT
CREATE _P384-MGY 64 ALLOT
CREATE _P384-MONE 64 ALLOT

P384-P 2 _P384-FP MPM-INIT DROP
P384-N 2 _P384-FN MPM-INIT DROP
P384-N _P384-N-2 48 _MP>BE
_P384-N-2 47 + DUP C@ 2 - SWAP C!
P384-B _P384-MB _P384-FP MPM-TO
P384-GX _P384-MGX _P384-FP MPM-TO
P384-GY _P384-MGY _P384-FP MPM-TO
_P384-FP MPM.UNIT + @ _P384-MONE _P384-FP MPM-TO

: _F* ( a b out -- )  _P384-FP MPM-MUL ;
: _F+ ( a b out -- )  _P384-FP MPM-ADD ;
: _F- ( a b out -- )  _P384-FP MPM-SUB ;
: _F0? ( a -- flag )  8 _MP-ZERO? ;
: _F= ( a b -- flag )  64 _XC-BYTES= ;

\ Field temporaries.
CREATE _PT1 64 ALLOT
CREATE _PT2 64 ALLOT
CREATE _PT3 64 ALLOT
CREATE _PT4 64 ALLOT
CREATE _PT5 64 ALLOT
CREATE _PT6 64 ALLOT
CREATE _PT7 64 ALLOT
CREATE _PT8 64 ALLOT
CREATE _PT9 64 ALLOT
CREATE _PT10 64 ALLOT

\ The accumulator point, Jacobian; Z = 0 is the point at infinity.
CREATE _PAX 64 ALLOT
CREATE _PAY 64 ALLOT
CREATE _PAZ 64 ALLOT

\ The table: G and Q affine, G+Q Jacobian.
CREATE _PQX 64 ALLOT
CREATE _PQY 64 ALLOT
CREATE _PSX 64 ALLOT
CREATE _PSY 64 ALLOT
CREATE _PSZ 64 ALLOT

\ Doubling with a = -3 (dbl-2001-b), in place on the accumulator.
: _P384-DOUBLE ( -- )
    _PAZ _PAZ _PT1 _F*                 \ delta = Z^2
    _PAY _PAY _PT2 _F*                 \ gamma = Y^2
    _PAX _PT2 _PT3 _F*                 \ beta = X*gamma
    _PAX _PT1 _PT4 _F-
    _PAX _PT1 _PT5 _F+
    _PT4 _PT5 _PT4 _F*
    _PT4 _PT4 _PT5 _F+
    _PT5 _PT4 _PT4 _F+                 \ alpha = 3*(X-delta)*(X+delta)
    _PAY _PAZ _PT5 _F+
    _PT5 _PT5 _PT5 _F*
    _PT5 _PT2 _PT5 _F-
    _PT5 _PT1 _PAZ _F-                 \ Z3 = (Y+Z)^2-gamma-delta
    _PT4 _PT4 _PT5 _F*
    _PT3 _PT3 _PT6 _F+
    _PT6 _PT6 _PT6 _F+                 \ 4*beta
    _PT6 _PT6 _PT7 _F+                 \ 8*beta
    _PT5 _PT7 _PAX _F-                 \ X3 = alpha^2-8*beta
    _PT6 _PAX _PT6 _F-
    _PT4 _PT6 _PT6 _F*
    _PT2 _PT2 _PT2 _F*
    _PT2 _PT2 _PT2 _F+
    _PT2 _PT2 _PT2 _F+
    _PT2 _PT2 _PT2 _F+                 \ 8*gamma^2
    _PT6 _PT2 _PAY _F- ;               \ Y3 = alpha*(4*beta-X3)-8*gamma^2

: _P384-INFINITY ( -- )  _PAZ 64 0 FILL ;

\ Add the affine point (x, y) to the accumulator (madd-2007-bl).
: _P384-ADD-AFFINE ( x y -- )
    _PAZ _F0? IF
        _PAY 64 MOVE _PAX 64 MOVE _P384-MONE _PAZ 64 MOVE EXIT
    THEN
    _PAZ _PAZ _PT1 _F*                 \ Z1Z1
    OVER _PT1 _PT2 _F*                 \ U2 = x*Z1Z1
    DUP _PAZ _PT3 _F*
    _PT3 _PT1 _PT3 _F*                 \ S2 = y*Z1*Z1Z1
    _PT2 _PAX _PT2 _F-                 \ H = U2-X1
    _PT3 _PAY _PT3 _F-                 \ S2-Y1
    _PT2 _F0? IF
        2DROP
        _PT3 _F0? IF _P384-DOUBLE ELSE _P384-INFINITY THEN EXIT
    THEN
    2DROP
    _PT3 _PT3 _PT3 _F+                 \ r = 2*(S2-Y1)
    _PT2 _PT2 _PT4 _F*                 \ HH
    _PT4 _PT4 _PT5 _F+
    _PT5 _PT5 _PT5 _F+                 \ I = 4*HH
    _PT2 _PT5 _PT6 _F*                 \ J = H*I
    _PAX _PT5 _PT7 _F*                 \ V = X1*I
    _PAY _PT6 _PT9 _F*
    _PT9 _PT9 _PT9 _F+                 \ 2*Y1*J
    _PAZ _PT2 _PT8 _F+
    _PT8 _PT8 _PT8 _F*
    _PT8 _PT1 _PT8 _F-
    _PT8 _PT4 _PAZ _F-                 \ Z3 = (Z1+H)^2-Z1Z1-HH
    _PT3 _PT3 _PT8 _F*
    _PT8 _PT6 _PT8 _F-
    _PT7 _PT7 _PT10 _F+
    _PT8 _PT10 _PAX _F-                \ X3 = r^2-J-2*V
    _PT7 _PAX _PT7 _F-
    _PT3 _PT7 _PT7 _F*
    _PT7 _PT9 _PAY _F- ;               \ Y3 = r*(V-X3)-2*Y1*J

\ Add the Jacobian table point G+Q to the accumulator (add-2007-bl).
: _P384-ADD-SUM ( -- )
    _PSZ _F0? IF EXIT THEN
    _PAZ _F0? IF
        _PSX _PAX 64 MOVE _PSY _PAY 64 MOVE _PSZ _PAZ 64 MOVE EXIT
    THEN
    _PAZ _PAZ _PT1 _F*                 \ Z1Z1
    _PSZ _PSZ _PT2 _F*                 \ Z2Z2
    _PAX _PT2 _PT3 _F*                 \ U1
    _PSX _PT1 _PT4 _F*                 \ U2
    _PAY _PSZ _PT5 _F*
    _PT5 _PT2 _PT5 _F*                 \ S1
    _PSY _PAZ _PT6 _F*
    _PT6 _PT1 _PT6 _F*                 \ S2
    _PT4 _PT3 _PT4 _F-                 \ H = U2-U1
    _PT6 _PT5 _PT6 _F-                 \ S2-S1
    _PT4 _F0? IF
        _PT6 _F0? IF _P384-DOUBLE ELSE _P384-INFINITY THEN EXIT
    THEN
    _PT6 _PT6 _PT6 _F+                 \ r = 2*(S2-S1)
    _PT4 _PT4 _PT7 _F+
    _PT7 _PT7 _PT7 _F*                 \ I = (2*H)^2
    _PT4 _PT7 _PT8 _F*                 \ J = H*I
    _PT3 _PT7 _PT3 _F*                 \ V = U1*I
    _PAZ _PSZ _PT9 _F+
    _PT9 _PT9 _PT9 _F*
    _PT9 _PT1 _PT9 _F-
    _PT9 _PT2 _PT9 _F-
    _PT9 _PT4 _PAZ _F*                 \ Z3 = ((Z1+Z2)^2-Z1Z1-Z2Z2)*H
    _PT6 _PT6 _PT9 _F*
    _PT9 _PT8 _PT9 _F-
    _PT3 _PT3 _PT10 _F+
    _PT9 _PT10 _PAX _F-                \ X3 = r^2-J-2*V
    _PT3 _PAX _PT3 _F-
    _PT6 _PT3 _PT3 _F*
    _PT5 _PT8 _PT5 _F*
    _PT5 _PT5 _PT5 _F+
    _PT3 _PT5 _PAY _F- ;               \ Y3 = r*(V-X3)-2*S1*J

\ Scalars, regular (not Montgomery) numbers modulo n.
CREATE _P384-R 64 ALLOT
CREATE _P384-S 64 ALLOT
CREATE _P384-E 64 ALLOT
CREATE _P384-W 64 ALLOT
CREATE _P384-U1 64 ALLOT
CREATE _P384-U2 64 ALLOT
CREATE _P384-T 64 ALLOT

: _P384-BIT ( scalar bit -- 0|1 )
    DUP 6 RSHIFT CELLS ROT + @ SWAP 63 AND RSHIFT 1 AND ;

\ The accumulator <- u1*G + u2*Q.
: _P384-JOINT ( -- )
    _P384-INFINITY
    \ G+Q, starting from G with Z = one.
    _P384-MGX _PAX 64 MOVE _P384-MGY _PAY 64 MOVE _P384-MONE _PAZ 64 MOVE
    _PQX _PQY _P384-ADD-AFFINE
    _PAX _PSX 64 MOVE _PAY _PSY 64 MOVE _PAZ _PSZ 64 MOVE
    _P384-INFINITY
    384 0 DO
        _PAZ _F0? 0= IF _P384-DOUBLE THEN
        _P384-U1 383 I - _P384-BIT
        _P384-U2 383 I - _P384-BIT
        2DUP AND IF
            2DROP _P384-ADD-SUM
        ELSE
            IF DROP _PQX _PQY _P384-ADD-AFFINE
            ELSE IF _P384-MGX _P384-MGY _P384-ADD-AFFINE THEN
            THEN
        THEN
    LOOP ;

\ a*b mod n for regular a and b: the Montgomery product of a with b's
\ Montgomery form is the regular product.
: _P384-NMUL ( a b out -- )
    >R _P384-T _P384-FN MPM-TO
    _P384-T R> _P384-FN MPM-MUL ;

\ The public point: 04 || X || Y, coordinates below p, on the curve.  Its
\ Montgomery coordinates land in _PQX and _PQY.
: _P384-PUBKEY ( pubkey -- flag )
    DUP C@ 4 <> IF DROP FALSE EXIT THEN
    DUP 1+ 48 _PQX 2 _MP-BE>
    49 + 48 _PQY 2 _MP-BE>
    _PQX P384-P 8 _MP-U< 0= IF FALSE EXIT THEN
    _PQY P384-P 8 _MP-U< 0= IF FALSE EXIT THEN
    _PQX _PQX _P384-FP MPM-TO
    _PQY _PQY _P384-FP MPM-TO
    \ y^2 = x^3 - 3x + b
    _PQY _PQY _PT1 _F*
    _PQX _PQX _PT2 _F*
    _PT2 _PQX _PT2 _F*
    _PQX _PQX _PT3 _F+
    _PT3 _PQX _PT3 _F+
    _PT2 _PT3 _PT2 _F-
    _PT2 _P384-MB _PT2 _F+
    _PT1 _PT2 _F= ;

\ ECDSA-P384-VERIFY ( hash hash-u pubkey sig slen -- flag )
\   Verify an ECDSA P-384 signature over a digest.  The leftmost 384 bits
\   of the digest are used, as FIPS 186-5 specifies, so SHA-384 is the
\   natural hash.  pubkey is 97 bytes, 04 || X || Y; sig is the DER
\   ECDSA-Sig-Value.  Answers 0 for valid and -1 for invalid.
VARIABLE _E3-HASH
VARIABLE _E3-HU

: ECDSA-P384-VERIFY ( hash hash-u pubkey sig slen -- flag )
    _P384-R 64 0 FILL _P384-S 64 0 FILL
    _P384-R _P384-S 48 _ECDSA-DECODE IF 2DROP DROP -1 EXIT THEN
    _P384-PUBKEY 0= IF 2DROP -1 EXIT THEN
    _E3-HU ! _E3-HASH !
    \ 1 <= r, s < n
    _P384-R 8 _MP-ZERO? IF -1 EXIT THEN
    _P384-S 8 _MP-ZERO? IF -1 EXIT THEN
    _P384-R P384-N 8 _MP-U< 0= IF -1 EXIT THEN
    _P384-S P384-N 8 _MP-U< 0= IF -1 EXIT THEN
    \ e: the digest's leftmost 384 bits, reduced once modulo n
    _E3-HASH @ _E3-HU @ 48 MIN _P384-E 2 _MP-BE>
    _P384-E P384-N 8 _MP-U< 0= IF
        _P384-E P384-N _P384-E 8 _MP-SUB DROP
    THEN
    \ w = s^(n-2) mod n; u1 = e*w, u2 = r*w
    _P384-S _P384-T _P384-FN MPM-TO
    _P384-T _P384-N-2 48 _P384-W _P384-FN MPM-EXP
    _P384-W _P384-W _P384-FN MPM-FROM
    _P384-E _P384-W _P384-U1 _P384-NMUL
    _P384-R _P384-W _P384-U2 _P384-NMUL
    _P384-JOINT
    _PAZ _F0? IF -1 EXIT THEN
    \ r = X/Z^2 mod n, checked as X == r*Z^2 for r and, below p, r+n.
    _PAZ _PAZ _PT1 _F*
    _P384-R _PT2 _P384-FP MPM-TO
    _PT2 _PT1 _PT2 _F*
    _PT2 _PAX _F= IF 0 EXIT THEN
    _P384-R P384-N _PT3 8 _MP-ADD DROP
    _PT3 P384-P 8 _MP-U< 0= IF -1 EXIT THEN
    _PT3 _PT2 _P384-FP MPM-TO
    _PT2 _PT1 _PT2 _F*
    _PT2 _PAX _F= IF 0 ELSE -1 THEN ;

\ =====================================================================
\  §16.7c.2  X.509 path building
\ =====================================================================
\
\  This layer follows the signature primitives so every compiled call has
\  a concrete native target.  Presented certificates may come in any order
\  and include extras; the authenticated leaf is always descriptor zero.
\
\  X509-VERIFY-SIGNED-BY ( child issuer -- ior )
\    Check child's signature with issuer's key: ECDSA P-256 with SHA-256,
\    ECDSA P-384 with SHA-384 (the pairs Mozilla's root policy allows),
\    or RSA PKCS#1 v1.5 with SHA-256, -384 or -512.
\
\  X509-PATH-BEGIN ( certs count hostname hlen now -- ior )
\  X509-PATH-STEP  ( -- ior )
\    Search for a path from the leaf, through presented CA certificates,
\    to a trust anchor that may vouch for the host.  The search backtracks
\    over every candidate issuer, anchors first, and each STEP checks at
\    most one signature, so a caller polling it stays responsive.  BEGIN
\    answers X509-PATH-PENDING once the search has started, or the leaf's
\    failure; STEP answers X509-PATH-PENDING while work remains, 0 for a
\    complete path, or the most recent specific failure of a candidate,
\    TLS-CERT-NO-TRUST when no candidate came close.  Descriptors must
\    stay valid until the search ends.
\
\  X509-VERIFY-CHAIN ( certs count hostname hlen now -- ior )
\    The whole search at once.
\
\  On every candidate issuer the search checks the name chain, basic
\  constraints, key usage, extended key usage, path length, validity at
\  now and the name constraints of every CA above each certificate.  An
\  anchor must also allow the host and must not distrust the leaf's
\  issuance date.  Signatures already checked this boot between the same
\  intermediate's bytes and the same issuer key are not checked again: a
\  successful path adds its intermediates' edges to that cache, keyed by
\  SHA-256 over the child certificate and the issuer's public key info.

1 CONSTANT X509-PATH-PENDING
8 CONSTANT X509-CHAIN-MAX

\ The issuer's RSA key as an RSA-KEY record.
CREATE _XVS-RSA-KEY /RSA-KEY ALLOT

: _XVS-RSA-KEY! ( issuer -- )
    DUP XC.PUB-A + @ _XVS-RSA-KEY RSAK.N + !
    DUP XC.PUB-U + @ _XVS-RSA-KEY RSAK.N-U + !
    DUP XC.PUB-E-A + @ _XVS-RSA-KEY RSAK.E + !
    XC.PUB-E-U + @ _XVS-RSA-KEY RSAK.E-U + ! ;

\ The digest length of a signature algorithm, or 0.
: _X509-SIG-HASH-U ( sig-algo -- u )
    DUP X509-SIG-ECDSA-SHA256 = OVER X509-SIG-RSA-SHA256 = OR IF DROP 32 EXIT THEN
    DUP X509-SIG-ECDSA-SHA384 = OVER X509-SIG-RSA-SHA384 = OR IF DROP 48 EXIT THEN
    X509-SIG-RSA-SHA512 = IF 64 ELSE 0 THEN ;

\ The key type a signature algorithm needs.
: _X509-SIG-KEY ( sig-algo -- key-type )
    DUP X509-SIG-ECDSA-SHA256 = IF DROP X509-KEY-P256 EXIT THEN
    X509-SIG-ECDSA-SHA384 = IF X509-KEY-P384 ELSE X509-KEY-RSA THEN ;

VARIABLE _XVS-HU

: X509-VERIFY-SIGNED-BY ( child issuer -- ior )
    2DUP _X509-NAME-LINK? 0= IF 2DROP TLS-CERT-CONSTRAINT EXIT THEN
    _XVS-ISSUER ! _XVS-CHILD !
    _XVS-CHILD @ XC.SIG-ALGO + @ DUP _X509-SIG-HASH-U DUP _XVS-HU !
    0= IF DROP TLS-CERT-UNSUPPORTED EXIT THEN
    _X509-SIG-KEY _XVS-ISSUER @ XC.PUB-ALGO + @ <> IF
        TLS-CERT-UNSUPPORTED EXIT
    THEN
    _XVS-CHILD @ XC.TBS-A + @ _XVS-CHILD @ XC.TBS-U + @ 0 0
        _XVS-HASH _XVS-HU @ _RSA-HASH2
    IF TLS-CERT-BAD-SIGNATURE EXIT THEN
    _XVS-ISSUER @ XC.PUB-ALGO + @ X509-KEY-P256 = IF
        _XVS-HASH _XVS-ISSUER @ XC.PUB-A + @
        _XVS-CHILD @ XC.SIG-A + @ _XVS-CHILD @ XC.SIG-U + @
        ECDSA-P256-VERIFY
    ELSE _XVS-ISSUER @ XC.PUB-ALGO + @ X509-KEY-P384 = IF
        _XVS-HASH 48 _XVS-ISSUER @ XC.PUB-A + @
        _XVS-CHILD @ XC.SIG-A + @ _XVS-CHILD @ XC.SIG-U + @
        ECDSA-P384-VERIFY
    ELSE
        _XVS-ISSUER @ _XVS-RSA-KEY!
        _XVS-HASH _XVS-HU @
        _XVS-CHILD @ XC.SIG-A + @ _XVS-CHILD @ XC.SIG-U + @
        _XVS-RSA-KEY RSA-PKCS1-VERIFY
    THEN THEN
    IF TLS-CERT-BAD-SIGNATURE ELSE TLS-CERT-OK THEN ;

\ --- The per-boot cache of verified intermediate edges ---
32 CONSTANT /XEC-KEY
VARIABLE _XEC-TABLE
VARIABLE _XEC-CAP
VARIABLE _XEC-N
0 _XEC-TABLE !  0 _XEC-CAP !  0 _XEC-N !
CREATE _XEC-KEY /XEC-KEY ALLOT

\ _XEC-KEY <- SHA-256(child certificate || issuer SubjectPublicKeyInfo)
: _XEC-KEY! ( child issuer -- ior )
    >R DUP XC.CERT-A + @ SWAP XC.CERT-U + @
    R@ XC.SPKI-A + @ R> XC.SPKI-U + @
    _XEC-KEY /XEC-KEY _RSA-HASH2 ;

: _XEC-FIND ( key -- flag )
    _XEC-N @ 0 ?DO
        DUP _XEC-TABLE @ I /XEC-KEY * + /XEC-KEY _XC-BYTES= IF
            DROP TRUE UNLOOP EXIT
        THEN
    LOOP DROP FALSE ;

VARIABLE _XEC-NEW
: _XEC-ADD ( key -- )
    DUP _XEC-FIND IF DROP EXIT THEN
    _XEC-N @ _XEC-CAP @ >= IF
        _XEC-CAP @ 2* 16 MAX DUP /XEC-KEY * ALLOCATE IF 2DROP DROP EXIT THEN
        _XEC-NEW !
        _XEC-TABLE @ ?DUP IF
            DUP _XEC-NEW @ _XEC-N @ /XEC-KEY * CMOVE FREE
        THEN
        _XEC-NEW @ _XEC-TABLE !  _XEC-CAP !
    THEN
    _XEC-TABLE @ _XEC-N @ /XEC-KEY * + /XEC-KEY CMOVE
    1 _XEC-N +! ;

\ Forget every cached edge.
: X509-EDGE-CACHE-CLEAR ( -- )  0 _XEC-N ! ;

\ --- The search ---
VARIABLE _XPV-CERTS
VARIABLE _XPV-N
VARIABLE _XPV-HOST
VARIABLE _XPV-HOST-U
VARIABLE _XPV-NOW
VARIABLE _XPV-USED        \ bit i: presented certificate i is on the path
VARIABLE _XPV-DEPTH       \ the path's top; -1 once every candidate failed
VARIABLE _XPV-BOUND       \ a scoped anchor names the host
VARIABLE _XPV-ERR         \ the most recent specific failure
VARIABLE _XPV-STATE       \ X509-PATH-PENDING while searching, else the result
VARIABLE _XPV-SPENT       \ this step has checked its signature
VARIABLE _XPV-C           \ the candidate issuer
VARIABLE _XPV-I           \ its presented index
VARIABLE _XPV-A           \ the candidate anchor
VARIABLE _XPV-NC-A
VARIABLE _XPV-NC-U
TLS-CERT-NO-TRUST _XPV-STATE !
CREATE _XPV-NODE  X509-CHAIN-MAX CELLS ALLOT     \ presented index by depth
CREATE _XPV-CAND  X509-CHAIN-MAX CELLS ALLOT     \ next candidate by depth
CREATE _XPV-KEYED X509-CHAIN-MAX CELLS ALLOT     \ an edge key was made
CREATE _XPV-EKEYS X509-CHAIN-MAX /XEC-KEY * ALLOT

: _XPV-CERT@ ( index -- cert )
    /X509-CERT * _XPV-CERTS @ + ;

: _XPV-NODE@ ( depth -- cert )
    CELLS _XPV-NODE + @ _XPV-CERT@ ;

: _XPV-CHILD ( -- cert )
    _XPV-DEPTH @ _XPV-NODE@ ;

: _X509-SELF-ISSUED? ( cert -- flag )
    DUP XC.ISSUER-A + @ OVER XC.ISSUER-U + @
    ROT DUP XC.SUBJECT-A + @ SWAP XC.SUBJECT-U + @ _XC-SLICE= ;

\ The CA certificates below the current candidate that count toward its
\ path length: those on the path above the leaf, less self-issued ones.
: _XPV-CA-BELOW ( -- n )
    0 _XPV-DEPTH @ 1+ 1 ?DO
        I _XPV-NODE@ _X509-SELF-ISSUED? 0= IF 1+ THEN
    LOOP ;

\ The constraints nc-a nc-u allow every certificate on the path, except
\ self-issued ones above the leaf.
: _XPV-NC-OK? ( nc-a nc-u -- flag )
    _XPV-NC-U ! _XPV-NC-A !
    _XPV-NC-U @ 0= IF TRUE EXIT THEN
    _XPV-DEPTH @ 1+ 0 ?DO
        I _XPV-NODE@
        I IF DUP _X509-SELF-ISSUED? IF DROP ELSE
            _XPV-NC-A @ _XPV-NC-U @ ROT X509-NC-CERT-OK?
            0= IF FALSE UNLOOP EXIT THEN
        THEN ELSE
            _XPV-NC-A @ _XPV-NC-U @ ROT X509-NC-CERT-OK?
            0= IF FALSE UNLOOP EXIT THEN
        THEN
    LOOP TRUE ;

\ The candidate issuer cert's own name constraints, and those an anchor
\ with its subject imposes, allow the path.
: _XPV-ISSUER-NC-OK? ( cert -- flag )
    DUP XC.NC-A + @ OVER XC.NC-U + @ _XPV-NC-OK? 0= IF DROP FALSE EXIT THEN
    TLS-TRUST-COUNT @ 0 ?DO
        I TLS-TRUST@ TTA-NC-U + @ IF
            DUP XC.SUBJECT-A + @ OVER XC.SUBJECT-U + @
            I TLS-TRUST@ TTA-DESC + DUP XC.SUBJECT-A + @ SWAP XC.SUBJECT-U + @
            _XC-SLICE= IF
                I TLS-TRUST@ DUP TTA-NC-A + @ SWAP TTA-NC-U + @
                _XPV-NC-OK? 0= IF DROP FALSE UNLOOP EXIT THEN
            THEN
        THEN
    LOOP DROP TRUE ;

\ A scoped anchor names the host.
: _XPV-BIND ( -- )
    FALSE _XPV-BOUND !
    TLS-TRUST-COUNT @ 0 ?DO
        I TLS-TRUST@ TTA-SCOPE-U + @ IF
            _XPV-HOST @ _XPV-HOST-U @ I TLS-TRUST@ _TLS-SCOPE-MATCH? IF
                TRUE _XPV-BOUND ! LEAVE
            THEN
        THEN
    LOOP ;

\ The anchor may vouch for the host: a global anchor when no scoped anchor
\ binds it, otherwise a scoped anchor that names it.
: _XPV-ANCHOR-FOR-HOST? ( anchor -- flag )
    DUP TTA-SCOPE-U + @ 0= IF DROP _XPV-BOUND @ 0= EXIT THEN
    _XPV-BOUND @ 0= IF DROP FALSE EXIT THEN
    _XPV-HOST @ _XPV-HOST-U @ ROT _TLS-SCOPE-MATCH? ;

: _XPV-LEAF-CHECK ( cert -- ior )
    DUP XC.FLAGS + @ XCF-CA AND IF DROP TLS-CERT-CONSTRAINT EXIT THEN
    DUP XC.FLAGS + @ XCF-KU-SEEN AND IF
        DUP XC.KEY-USAGE + @ 128 AND 0= IF DROP TLS-CERT-CONSTRAINT EXIT THEN
    THEN
    DUP XC.FLAGS + @ XCF-EKU-SEEN AND IF
        DUP XC.EKU + @ XEKU-SERVER-AUTH XEKU-ANY OR AND 0= IF
            DROP TLS-CERT-CONSTRAINT EXIT
        THEN
    THEN
    DUP _XPV-NOW @ X509-CHECK-VALIDITY DUP IF NIP EXIT THEN DROP
    _XPV-HOST @ _XPV-HOST-U @ ROT X509-DESC-CHECK-HOST
    IF TLS-CERT-HOSTNAME ELSE TLS-CERT-OK THEN ;

: _XPV-FAIL ( ior -- )  _XPV-ERR ! ;

\ The signature on the edge from the current child to issuer.  An
\ intermediate's edge is looked up in the cache first, keyed for adding
\ once the path is complete; anything else spends this step's signature.
: _XPV-EDGE? ( issuer -- flag )
    _XPV-CHILD SWAP
    _XPV-DEPTH @ IF
        FALSE _XPV-DEPTH @ CELLS _XPV-KEYED + !
        2DUP _XEC-KEY! 0= IF
            _XEC-KEY _XPV-DEPTH @ /XEC-KEY * _XPV-EKEYS + /XEC-KEY CMOVE
            TRUE _XPV-DEPTH @ CELLS _XPV-KEYED + !
            _XEC-KEY _XEC-FIND IF 2DROP TRUE EXIT THEN
        THEN
    THEN
    TRUE _XPV-SPENT !
    X509-VERIFY-SIGNED-BY ?DUP IF _XPV-FAIL FALSE EXIT THEN
    TRUE ;

\ Candidate results: 0 a complete path, 1 pushed, 2 refused.
: _XPV-TRY-ANCHOR ( anchor -- result )
    _XPV-A !
    _XPV-CHILD _XPV-A @ TTA-DESC + _X509-NAME-LINK? 0= IF 2 EXIT THEN
    _XPV-A @ _XPV-ANCHOR-FOR-HOST? 0= IF 2 EXIT THEN
    _XPV-A @ TTA-DISTRUST + @ ?DUP IF
        0 _XPV-CERT@ XC.NOT-BEFORE + @ < IF
            TLS-CERT-DISTRUSTED _XPV-FAIL 2 EXIT
        THEN
    THEN
    _XPV-A @ TTA-DESC + _XPV-CA-BELOW _X509-CA-CONSTRAINTS
    ?DUP IF _XPV-FAIL 2 EXIT THEN
    _XPV-A @ TTA-DESC + _XPV-NOW @ X509-CHECK-VALIDITY
    ?DUP IF _XPV-FAIL 2 EXIT THEN
    _XPV-A @ TTA-DESC + _XPV-ISSUER-NC-OK? 0= IF
        TLS-CERT-CONSTRAINT _XPV-FAIL 2 EXIT
    THEN
    _XPV-A @ TTA-DESC + _XPV-EDGE? IF 0 ELSE 2 THEN ;

: _XPV-PUSH ( index -- )
    1 _XPV-DEPTH +!
    DUP _XPV-DEPTH @ CELLS _XPV-NODE + !
    0 _XPV-DEPTH @ CELLS _XPV-CAND + !
    FALSE _XPV-DEPTH @ CELLS _XPV-KEYED + !
    1 SWAP LSHIFT _XPV-USED @ OR _XPV-USED ! ;

: _XPV-POP ( -- )
    1 _XPV-DEPTH @ CELLS _XPV-NODE + @ LSHIFT INVERT _XPV-USED @ AND
    _XPV-USED !
    -1 _XPV-DEPTH +! ;

: _XPV-TRY-PRESENTED ( index -- result )
    DUP _XPV-I !
    1 SWAP LSHIFT _XPV-USED @ AND IF 2 EXIT THEN
    _XPV-I @ _XPV-CERT@ _XPV-C !
    _XPV-CHILD _XPV-C @ _X509-NAME-LINK? 0= IF 2 EXIT THEN
    _XPV-DEPTH @ 1+ X509-CHAIN-MAX >= IF 2 EXIT THEN
    _XPV-C @ _XPV-CA-BELOW _X509-CA-CONSTRAINTS ?DUP IF _XPV-FAIL 2 EXIT THEN
    _XPV-C @ _XPV-NOW @ X509-CHECK-VALIDITY ?DUP IF _XPV-FAIL 2 EXIT THEN
    _XPV-C @ _XPV-ISSUER-NC-OK? 0= IF TLS-CERT-CONSTRAINT _XPV-FAIL 2 EXIT THEN
    _XPV-C @ _XPV-EDGE? 0= IF 2 EXIT THEN
    _XPV-I @ _XPV-PUSH 1 ;

\ The next candidate issuer for the current child: anchors, then the
\ presented certificates after the leaf; -1 when none remain.
: _XPV-NEXT ( -- k | -1 )
    _XPV-DEPTH @ CELLS _XPV-CAND + DUP @
    DUP TLS-TRUST-COUNT @ _XPV-N @ + 1- >= IF 2DROP -1 EXIT THEN
    SWAP 1 SWAP +! ;

: _XPV-TRY ( k -- result )
    DUP TLS-TRUST-COUNT @ < IF TLS-TRUST@ _XPV-TRY-ANCHOR EXIT THEN
    TLS-TRUST-COUNT @ - 1+ _XPV-TRY-PRESENTED ;

: _XPV-FINISH ( ior -- ior )  DUP _XPV-STATE ! ;

\ The path is complete: cache its intermediates' edges.
: _XPV-SUCCEED ( -- 0 )
    _XPV-DEPTH @ 1+ 1 ?DO
        I CELLS _XPV-KEYED + @ IF
            I /XEC-KEY * _XPV-EKEYS + _XEC-ADD
        THEN
    LOOP
    0 _XPV-FINISH ;

: X509-PATH-STEP ( -- ior )
    _XPV-STATE @ X509-PATH-PENDING <> IF _XPV-STATE @ EXIT THEN
    FALSE _XPV-SPENT !
    BEGIN
        _XPV-DEPTH @ 0< IF _XPV-ERR @ _XPV-FINISH EXIT THEN
        _XPV-SPENT @ IF X509-PATH-PENDING EXIT THEN
        _XPV-NEXT DUP 0< IF
            DROP _XPV-POP
        ELSE
            _XPV-TRY 0= IF _XPV-SUCCEED EXIT THEN
        THEN
    AGAIN ;

: X509-PATH-BEGIN ( certs count hostname hlen now -- ior )
    _XPV-NOW ! _XPV-HOST-U ! _XPV-HOST ! _XPV-N ! _XPV-CERTS !
    _XPV-N @ 0= _XPV-N @ X509-CHAIN-MAX > OR IF
        TLS-CERT-MALFORMED _XPV-FINISH EXIT
    THEN
    TLS-TRUST-COUNT @ 0= IF TLS-CERT-NO-TRUST _XPV-FINISH EXIT THEN
    0 _XPV-CERT@ _XPV-LEAF-CHECK ?DUP IF _XPV-FINISH EXIT THEN
    _XPV-BIND
    0 _XPV-DEPTH ! 0 _XPV-NODE ! 0 _XPV-CAND ! FALSE _XPV-KEYED ! 1 _XPV-USED !
    TLS-CERT-NO-TRUST _XPV-ERR !
    X509-PATH-PENDING _XPV-FINISH ;

: X509-VERIFY-CHAIN ( certs count hostname hlen now -- ior )
    X509-PATH-BEGIN
    BEGIN DUP X509-PATH-PENDING = WHILE DROP X509-PATH-STEP REPEAT ;

\ Give up a pending search, so that nothing resumes it.  The search keeps
\ its certificates in the caller's message, so a new handshake does this
\ before its ClientHello: its own Certificate message starts a new search
\ even when it lands where the old one was, at the same length.
: X509-PATH-ABANDON ( -- )
    _XPV-STATE @ X509-PATH-PENDING = IF TLS-CERT-NO-TRUST _XPV-STATE ! THEN ;

\ --- SNI host buffer (used by §16.7d and §16.10 ClientHello) ---
\ DNS names admit the RFC maximum of 253 bytes.  Keep the expanded byte arena
\ out of the system dictionary when external memory is available.
DNS-NAME-MAX CONSTANT TLS-SNI-HOST-CAPACITY
256 CONSTANT TLS-SNI-HOST-STORAGE
TLS-SNI-HOST-STORAGE XBUF TLS-SNI-HOST
VARIABLE TLS-SNI-LEN

\ TLS 1.3 handshake message types used by certificate and handshake layers.
1  CONSTANT TLSHT-CLIENT-HELLO
2  CONSTANT TLSHT-SERVER-HELLO
4  CONSTANT TLSHT-NEW-SESSION-TICKET
24 CONSTANT TLSHT-KEY-UPDATE
8  CONSTANT TLSHT-ENCRYPTED-EXT
11 CONSTANT TLSHT-CERTIFICATE
15 CONSTANT TLSHT-CERT-VERIFY
20 CONSTANT TLSHT-FINISHED
\ TLS 1.2's own handshake messages (RFC 5246 7.4).
0  CONSTANT TLSHT-HELLO-REQUEST
12 CONSTANT TLSHT-SERVER-KEY-EXCHANGE
13 CONSTANT TLSHT-CERT-REQUEST
14 CONSTANT TLSHT-SERVER-HELLO-DONE
16 CONSTANT TLSHT-CLIENT-KEY-EXCHANGE
1025 CONSTANT TLS-SIG-RSA-PKCS1-SHA256

\ ALPN protocol identifiers are opaque caller-provided bytes.  These two
\ values remain only as a temporary compatibility selector for the existing
\ TLS-CONNECT-ALPN HTTP caller; they are not the generic representation.
0 CONSTANT TLS-ALPN-NONE
1 CONSTANT TLS-ALPN-HTTP11
255 CONSTANT TLS-ALPN-NAME-MAX
CREATE TLS-ALPN-HTTP11-NAME
    104 C, 116 C, 116 C, 112 C, 47 C, 49 C, 46 C, 49 C,
8 CONSTANT /TLS-ALPN-HTTP11-NAME

\ =====================================================================
\  §16.7d  TLS Certificate & CertificateVerify Processing
\ =====================================================================
\
\  Words for extracting and verifying server identity during TLS 1.3
\  handshake.  Wired into TLS-PROCESS-HS-MSG (§16.9).
\
\  TLS-PARSE-CERTIFICATE  ( msg mlen -- flag )
\  TLS-VERIFY-CERT-SIG    ( ctx msg mlen -- flag )

\ --- Scratch buffers for server certificate data ---
\ The authenticated leaf's key: an RSA modulus up to the profile's largest
\ and its exponent, or an EC point.
CREATE _TLS-SERVER-PUBKEY X509-RSA-MAX-BYTES ALLOT
VARIABLE _TLS-SERVER-PUBKEY-LEN
VARIABLE _TLS-SERVER-PUBKEY-ALGO       \ X509-KEY-*
CREATE _TLS-SERVER-PUBKEY-E 8 ALLOT
VARIABLE _TLS-SERVER-PUBKEY-E-U

\ TLS-PARSE-CERTIFICATE ( msg mlen -- ior )
\   Parse a complete TLS 1.3 server Certificate message and start the
\   search for its path: X509-PATH-PENDING, then TLS-CERTIFICATE-STEP
\   until it answers otherwise, or the failure.  The certificate
\   descriptors borrow the message bytes, which must stay in place until
\   the search ends.  Only the authenticated leaf key is copied.
\
\ TLS-CERTIFICATE-STEP ( -- ior )
\   One step of that search, checking at most one signature: answers
\   X509-PATH-PENDING while it continues, 0 once the leaf's key is kept,
\   or the failure.
X509-CHAIN-MAX CONSTANT TLS-PEER-CERT-MAX
/X509-CERT TLS-PEER-CERT-MAX * XBUF TLS-PEER-CERTS
VARIABLE TLS-PEER-CERT-COUNT

VARIABLE _TPC-MSG
VARIABLE _TPC-MLEN
VARIABLE _TPC-POS
VARIABLE _TPC-END
VARIABLE _TPC-LIST-END
VARIABLE _TPC-CERT-U
VARIABLE _TPC-EXT-U
VARIABLE _TPC-KEEP
VARIABLE _TPC-FORM-12      \ the message has TLS 1.2's form

: _TPC-RESULT ( ior -- ior )
    DUP TLS-CERT-LAST-ERROR ! ;

: _TPC-RESET ( -- )
    0 TLS-PEER-CERT-COUNT !
    0 _TLS-SERVER-PUBKEY-LEN !
    0 _TLS-SERVER-PUBKEY-ALGO !
    _TLS-SERVER-PUBKEY X509-RSA-MAX-BYTES 0 FILL
    _TLS-SERVER-PUBKEY-E 8 0 FILL 0 _TLS-SERVER-PUBKEY-E-U !
    TLS-CERT-NO-TRUST _XPV-STATE !
    0 TLS-CERT-LAST-ERROR ! ;

\ TLS 1.2's Certificate (RFC 5246 7.4.2) is TLS 1.3's without the request
\ context and without each entry's extensions; FORM-12? selects it.
: (TLS-PARSE-CERTIFICATE-FORM) ( msg mlen form-12? -- ior )
    >R _TPC-MLEN !  _TPC-MSG !
    _TPC-RESET  R> _TPC-FORM-12 !
    _TPC-MLEN @ 8 < IF TLS-CERT-MALFORMED _TPC-RESULT EXIT THEN
    _TPC-MSG @ C@ TLSHT-CERTIFICATE <> IF
        TLS-CERT-MALFORMED _TPC-RESULT EXIT
    THEN
    _TPC-MSG @ 1+ _BE24@ _TPC-MLEN @ 4 - <> IF
        TLS-CERT-MALFORMED _TPC-RESULT EXIT
    THEN
    _TPC-MSG @ _TPC-MLEN @ + _TPC-END !

    \ This client only accepts the main-handshake server context, which is
    \ required to be empty.  Post-handshake authentication is not supported.
    _TPC-FORM-12 @ IF
        _TPC-MSG @ 4 + _TPC-POS !
    ELSE
        _TPC-MSG @ 4 + C@ 0<> IF TLS-CERT-MALFORMED _TPC-RESULT EXIT THEN
        _TPC-MSG @ 5 + _TPC-POS !
    THEN
    _TPC-POS @ 3 + _TPC-END @ > IF TLS-CERT-MALFORMED _TPC-RESULT EXIT THEN
    _TPC-POS @ _BE24@ DUP 0= IF
        DROP TLS-CERT-MALFORMED _TPC-RESULT EXIT
    THEN
    _TPC-POS @ 3 + DUP _TPC-POS ! SWAP + _TPC-LIST-END !
    _TPC-LIST-END @ _TPC-END @ <> IF TLS-CERT-MALFORMED _TPC-RESULT EXIT THEN

    BEGIN _TPC-POS @ _TPC-LIST-END @ < WHILE
        TLS-PEER-CERT-COUNT @ TLS-PEER-CERT-MAX >= IF
            TLS-CERT-MALFORMED _TPC-RESULT EXIT
        THEN
        _TPC-POS @ 3 + _TPC-LIST-END @ > IF
            TLS-CERT-MALFORMED _TPC-RESULT EXIT
        THEN
        _TPC-POS @ _BE24@ DUP _TPC-CERT-U !
        DUP 128 < SWAP 8192 > OR IF TLS-CERT-MALFORMED _TPC-RESULT EXIT THEN
        _TPC-POS @ 3 + _TPC-POS !
        _TPC-LIST-END @ _TPC-POS @ -
        _TPC-CERT-U @ _TPC-FORM-12 @ IF 0 ELSE 2 THEN + < IF
            TLS-CERT-MALFORMED _TPC-RESULT EXIT
        THEN
        1 _TPC-KEEP !
        _TPC-POS @ _TPC-CERT-U @
        TLS-PEER-CERT-COUNT @ /X509-CERT * TLS-PEER-CERTS +
        X509-DESC-PARSE ?DUP IF
            DUP X509-PARSE-UNSUPPORTED =
            TLS-PEER-CERT-COUNT @ 0= AND IF
                DROP TLS-CERT-UNSUPPORTED _TPC-RESULT EXIT
            THEN
            DROP
            TLS-PEER-CERT-COUNT @ 0= IF
                TLS-CERT-MALFORMED _TPC-RESULT EXIT
            THEN
            0 _TPC-KEEP !
        THEN
        _TPC-CERT-U @ _TPC-POS +!

        _TPC-FORM-12 @ 0= IF
            _TPC-POS @ _BE16@ _TPC-EXT-U !
            2 _TPC-POS +!
            _TPC-LIST-END @ _TPC-POS @ - _TPC-EXT-U @ < IF
                TLS-CERT-MALFORMED _TPC-RESULT EXIT
            THEN
            _TPC-EXT-U @ _TPC-POS +!
        THEN
        _TPC-KEEP @ IF 1 TLS-PEER-CERT-COUNT +! THEN
    REPEAT

    TLS-PEER-CERT-COUNT @ 0= IF TLS-CERT-MALFORMED _TPC-RESULT EXIT THEN
    TLS-SNI-LEN @ DUP 1 < SWAP TLS-SNI-HOST-CAPACITY > OR IF
        TLS-CERT-HOSTNAME _TPC-RESULT EXIT
    THEN
    TLS-PEER-CERTS TLS-PEER-CERT-COUNT @
    TLS-SNI-HOST TLS-SNI-LEN @ EPOCH@ 1000 /
    X509-PATH-BEGIN DUP X509-PATH-PENDING = IF EXIT THEN
    _TPC-RESULT ;

: TLS-PARSE-CERTIFICATE ( msg mlen -- ior )  0 (TLS-PARSE-CERTIFICATE-FORM) ;
: TLS12-PARSE-CERTIFICATE ( msg mlen -- ior )  -1 (TLS-PARSE-CERTIFICATE-FORM) ;

\ The path is complete: keep the leaf's key for CertificateVerify.
: _TPC-KEEP-LEAF ( -- )
    TLS-PEER-CERTS XC.PUB-U + @ DUP _TLS-SERVER-PUBKEY-LEN !
    TLS-PEER-CERTS XC.PUB-A + @ _TLS-SERVER-PUBKEY ROT CMOVE
    TLS-PEER-CERTS XC.PUB-ALGO + @ _TLS-SERVER-PUBKEY-ALGO !
    TLS-PEER-CERTS XC.PUB-E-U + @ DUP _TLS-SERVER-PUBKEY-E-U !
    TLS-PEER-CERTS XC.PUB-E-A + @ _TLS-SERVER-PUBKEY-E ROT CMOVE ;

: TLS-CERTIFICATE-STEP ( -- ior )
    X509-PATH-STEP DUP X509-PATH-PENDING = IF EXIT THEN
    DUP IF _TPC-RESULT EXIT THEN
    DROP _TPC-KEEP-LEAF TLS-CERT-OK _TPC-RESULT ;

\ =====================================================================
\  §16.8  TLS 1.3 Record Layer
\ =====================================================================
\
\  TLS 1.3 (RFC 8446) record-level encrypt/decrypt.
\  Cipher suite: X25519 + AES-256-GCM + SHA3-256 (non-standard hash).
\
\  Record format (§5.1):
\    ContentType      = 23 (app_data) for all encrypted records
\    ProtocolVersion  = 0x0303
\    Length           = len(ciphertext) + 16 (tag)
\    EncryptedRecord  = AES-256-GCM( inner_plaintext || content_type )
\
\  Nonce (§5.3):  nonce = write_iv XOR padded_seqnum
\    padded_seqnum = 4 zero bytes || 8-byte sequence number (big-endian)
\
\  Uses AES-ENCRYPT-AEAD / AES-DECRYPT-AEAD from §1.5.

\ --- Content Type Constants ---
21 CONSTANT TLS-CT-ALERT
22 CONSTANT TLS-CT-HANDSHAKE
23 CONSTANT TLS-CT-APP-DATA
20 CONSTANT TLS-CT-CCS

\ --- TLS Context Structure ---
\  Per-connection TLS state.  The capacity-derived context table has one
\  context per configured TCB slot.
\
\  Offset  Field          Size  Description
\  +0      STATE          8     0=NONE 1=HS 2=ESTABLISHED 3=CLOSING
\  +8      TCB-IDX        8     Associated TCB slot index
\  +16     WR-KEY         32    Our write key (e.g., client_traffic_key)
\  +48     WR-IV          12    Our write IV
\  +60     PAD            4     (alignment)
\  +64     WR-SEQ         8     Write sequence number
\  +72     RD-KEY         32    Peer write key (e.g., server_traffic_key)
\  +104    RD-IV          12    Peer write IV
\  +116    PAD            4     (alignment)
\  +120    RD-SEQ         8     Read sequence number
\  +128    HS-STATE       8     Handshake sub-state
\  +136    TRANSCRIPT     32    Running SHA3-256 transcript hash
\  +168    HS-SECRET      32    Handshake secret
\  +200    MS-SECRET      32    Master secret
\  +232    MY-PRIVKEY     32    X25519 ephemeral private key
\  +264    MY-PUBKEY      32    X25519 ephemeral public key
\  +296    PEER-PUBKEY    32    Peer X25519 public key
\  +328    SHARED-SECRET  32    X25519 shared secret
\  +360    EARLY-SECRET   32    Early secret (from HKDF-Extract)
\  +392    C-HS-TRAFFIC   32    Client handshake traffic secret
\  +424    S-HS-TRAFFIC   32    Server handshake traffic secret
\  +456    C-AP-TRAFFIC   32    Client application traffic secret
\  +488    S-AP-TRAFFIC   32    Server application traffic secret
\  +520    PSK            32    Pre-shared key (reserved)
\  +552    PEER-AUTH      8     1 after chain and CertificateVerify succeed
\  +560    ERROR          8     Last connection-level TLS status
\  +568    ALPN-PROFILE   8     Temporary NONE/HTTP compatibility selector
\  +576    ALPN-NEGOTIATED 8    Temporary HTTP compatibility result
\  +584    HELLO-PROFILE  8     Standard or private hybrid wire profile
\  +592    APP-OFF        8     Offset of unread decrypted application data
\  +600    APP-LEN        8     Bytes of unread decrypted application data
\  +608    ALPN-NAME-LEN  8     Exact configured protocol-name length
\  +616    ALPN-NAME      255   Owned configured protocol-name bytes
\  +871    KEY-UPDATE-OWED 1    The peer asked for this side's KeyUpdate
\  +872    ALPN-SELECTED-LEN 8  Exact selected name length, zero until proven
\  +880    ROLE           8     NONE, CLIENT, or SERVER
\  +888    SUITE          8     Negotiated cipher suite; zero until sealed
\  +896    HASH-ID        8     Hash paired with the negotiated suite
\  +904    EXPORTER-MS   32     TLS 1.3 exporter master secret
\  +936    RX-REC-LEN     8     Bytes retained in this context's record lane
\  +944    RX-REC-ERROR   8     Sticky malformed-record indication
\  +952    RX-HS-LEN      8     Post-handshake bytes retained by this context
\  +960    RX-HS-ERROR    8     Sticky malformed post-handshake indication
\  +968    TCB-GENERATION 8     Exact reciprocal transport incarnation
\  +976    GENERATION     8     Nonzero TLS context incarnation
\  +984    SOCKET-OWNER   8     Exact owning TLS socket descriptor or zero
\  +992    CLOSE-PHASE    8     Slot lifecycle and close_notify/FIN phase
\  +1000   CLIENT-RANDOM  32    ClientHello.random, kept for TLS 1.2
\  +1032   SERVER-RANDOM  32    ServerHello.random of a TLS 1.2 handshake
\  +1064   MASTER         48    TLS 1.2 master secret (extended, RFC 7627)
\  +1112   KX-GROUP       8     The ECDHE group, when not x25519 alone: TLS 1.2's
\                               ServerKeyExchange's, or a HelloRetryRequest's
\  +1120   PEER-POINT     64    The server's secp256r1 point: x, then y, little-endian
\  +1184   HRR-SUITE      8     The suite a HelloRetryRequest named, zero before one
\  Total: 1192 bytes

1192 CONSTANT /TLS-CTX
16 VALUE TLS-MAX-CTX              \ set by NET-TABLES-INIT

: TLS-CTX.STATE       ( ctx -- addr )       ;  \ +0
: TLS-CTX.TCB         ( ctx -- addr )  8 +  ;
: TLS-CTX.WR-KEY      ( ctx -- addr )  16 + ;
: TLS-CTX.WR-IV       ( ctx -- addr )  48 + ;
: TLS-CTX.WR-SEQ      ( ctx -- addr )  64 + ;
: TLS-CTX.RD-KEY      ( ctx -- addr )  72 + ;
: TLS-CTX.RD-IV       ( ctx -- addr )  104 + ;
: TLS-CTX.RD-SEQ      ( ctx -- addr )  120 + ;
: TLS-CTX.HS-STATE    ( ctx -- addr )  128 + ;
: TLS-CTX.TRANSCRIPT  ( ctx -- addr )  136 + ;
: TLS-CTX.HS-SECRET   ( ctx -- addr )  168 + ;
: TLS-CTX.MS-SECRET   ( ctx -- addr )  200 + ;
: TLS-CTX.MY-PRIVKEY  ( ctx -- addr )  232 + ;
: TLS-CTX.MY-PUBKEY   ( ctx -- addr )  264 + ;
: TLS-CTX.PEER-PUBKEY ( ctx -- addr )  296 + ;
: TLS-CTX.SHARED      ( ctx -- addr )  328 + ;
: TLS-CTX.EARLY       ( ctx -- addr )  360 + ;
: TLS-CTX.C-HS-TRAFFIC ( ctx -- addr ) 392 + ;
: TLS-CTX.S-HS-TRAFFIC ( ctx -- addr ) 424 + ;
: TLS-CTX.C-AP-TRAFFIC ( ctx -- addr ) 456 + ;
: TLS-CTX.S-AP-TRAFFIC ( ctx -- addr ) 488 + ;
: TLS-CTX.PSK          ( ctx -- addr ) 520 + ;
: TLS-CTX.PEER-AUTH    ( ctx -- addr ) 552 + ;
: TLS-CTX.ERROR        ( ctx -- addr ) 560 + ;
: TLS-CTX.ALPN-PROFILE ( ctx -- addr ) 568 + ;
: TLS-CTX.ALPN-NEGOTIATED ( ctx -- addr ) 576 + ;
: TLS-CTX.HELLO-PROFILE ( ctx -- addr ) 584 + ;
: TLS-CTX.APP-OFF     ( ctx -- addr ) 592 + ;
: TLS-CTX.APP-LEN     ( ctx -- addr ) 600 + ;
: TLS-CTX.ALPN-NAME-LEN ( ctx -- addr ) 608 + ;
: TLS-CTX.ALPN-NAME   ( ctx -- addr ) 616 + ;
: TLS-CTX.KEY-UPDATE-OWED ( ctx -- addr ) 871 + ;
: TLS-CTX.ALPN-SELECTED-LEN ( ctx -- addr ) 872 + ;
: TLS-CTX.ROLE        ( ctx -- addr ) 880 + ;
: TLS-CTX.SUITE       ( ctx -- addr ) 888 + ;
: TLS-CTX.HASH-ID     ( ctx -- addr ) 896 + ;
: TLS-CTX.EXPORTER-MS ( ctx -- addr ) 904 + ;
: TLS-CTX.RX-REC-LEN  ( ctx -- addr ) 936 + ;
: TLS-CTX.RX-REC-ERROR ( ctx -- addr ) 944 + ;
: TLS-CTX.RX-HS-LEN   ( ctx -- addr ) 952 + ;
: TLS-CTX.RX-HS-ERROR ( ctx -- addr ) 960 + ;
: TLS-CTX.TCB-GENERATION ( ctx -- addr ) 968 + ;
: TLS-CTX.GENERATION ( ctx -- addr ) 976 + ;
: TLS-CTX.SOCKET-OWNER ( ctx -- addr ) 984 + ;
: TLS-CTX.CLOSE-PHASE ( ctx -- addr ) 992 + ;
: TLS-CTX.CLIENT-RANDOM ( ctx -- addr ) 1000 + ;
: TLS-CTX.SERVER-RANDOM ( ctx -- addr ) 1032 + ;
: TLS-CTX.MASTER     ( ctx -- addr ) 1064 + ;
: TLS-CTX.KX-GROUP   ( ctx -- addr ) 1112 + ;
: TLS-CTX.PEER-POINT ( ctx -- addr ) 1120 + ;
: TLS-CTX.HRR-SUITE  ( ctx -- addr ) 1184 + ;

-1 CONSTANT TLS-CLOSE-FREE
0 CONSTANT TLS-CLOSE-NONE
1 CONSTANT TLS-CLOSE-ALERT-SENT

\ -- TLS context table (dynamic, XMEM-backed) --
VARIABLE TLS-CTXS   0 TLS-CTXS !

: TLS-CTXS-SETUP  ( -- )
    TLS-CTXS @ IF NET-E-TABLES-INITIALIZED THROW THEN
    /TLS-CTX TLS-MAX-CTX *
    XMEM? IF XMEM-ALLOT ELSE DUP ?DICT-ROOM HERE SWAP ALLOT THEN
    DUP TLS-CTXS !
    /TLS-CTX TLS-MAX-CTX * 0 FILL ;

\ (deferred to NET-TABLES-INIT below)

\ TLS-CTX@ ( idx -- ctx-addr )  Get context by index (0..N-1).
: TLS-CTX@ ( idx -- ctx )
    /TLS-CTX * TLS-CTXS @ + ;

\ Retained as owned TLS parser scratch and part of explicit alias rejection;
\ membership itself is stack-only so public preflight cannot race through it.
VARIABLE _TCM-CTX

: TLS-CTX-MEMBER? ( ctx -- flag )
    TLS-CTXS @ DUP 0= IF 2DROP 0 EXIT THEN
    2DUP U< IF 2DROP 0 EXIT THEN
    -
    DUP /TLS-CTX MOD 0= SWAP /TLS-CTX TLS-MAX-CTX * U< AND ;

0x7FFFFFFFFFFFFFFF CONSTANT TLS-CTX-GENERATION-LAST

: TLS-CTX-CLAIMED?  ( ctx -- flag )
    DUP TLS-CTX-MEMBER? 0= IF DROP 0 EXIT THEN
    DUP TLS-CTX.GENERATION @
    DUP 0<> SWAP TLS-CTX-GENERATION-LAST U> 0= AND
    SWAP TLS-CTX.CLOSE-PHASE @ TLS-CLOSE-FREE <> AND ;

: (TLS-CTX-CLAIM)  ( ctx -- flag )
    DUP TLS-CTX-CLAIMED? IF DROP 0 EXIT THEN
    DUP TLS-CTX.GENERATION @ DUP TLS-CTX-GENERATION-LAST U< 0= IF
        2DROP 0 EXIT
    THEN
    1+ >R
    DUP /TLS-CTX 0 FILL
    R> SWAP TLS-CTX.GENERATION ! -1 ;

: (TLS-CTX-RELEASE)  ( ctx -- )
    DUP TLS-CTX-CLAIMED? 0= IF DROP EXIT THEN
    DUP TLS-CTX.GENERATION @
    >R DUP /TLS-CTX 0 FILL
    R> OVER TLS-CTX.GENERATION !
    TLS-CLOSE-FREE SWAP TLS-CTX.CLOSE-PHASE ! ;

: TLS-CTX-ATTACHED-TO?  ( ctx generation owner -- flag )
    >R
    OVER TLS-CTX-MEMBER? 0= IF 2DROP R> DROP 0 EXIT THEN
    DUP 0= R@ 0= OR IF 2DROP R> DROP 0 EXIT THEN
    OVER TLS-CTX.GENERATION @ =
    SWAP TLS-CTX.SOCKET-OWNER @ R> = AND ;

\ Raw context APIs and socket-owned context APIs are deliberately disjoint.
\ Once a descriptor publishes reciprocal ownership, only socket wrappers may
\ enter the parenthesized TLS operations while retaining the TLS owner.
: TLS-CTX-RAW-CALL?  ( ctx -- flag )
    DUP TLS-CTX-MEMBER? 0= IF DROP 0 EXIT THEN
    TLS-CTX.SOCKET-OWNER @ 0= ;

\ TLS lifecycle and transport bindings use a deferred owner gate because the
\ context layout precedes the lock implementation in this source module.
DEFER _TLS-OWNER-HELD?
: _TLS-OWNER-NOT-YET?  ( -- flag )  0 ;
' _TLS-OWNER-NOT-YET? IS _TLS-OWNER-HELD?

\ --- TLS State Constants ---
0 CONSTANT TLSS-NONE
1 CONSTANT TLSS-HANDSHAKE
2 CONSTANT TLSS-ESTABLISHED
3 CONSTANT TLSS-CLOSING

\ --- TLS Endpoint Roles ---
\ Zero is deliberately invalid for cryptographic dispatch.  A context's role
\ is assigned immediately after allocation and may not change while live.
0 CONSTANT TLS-ROLE-NONE
1 CONSTANT TLS-ROLE-CLIENT
2 CONSTANT TLS-ROLE-SERVER

\ --- Handshake Sub-States ---
0 CONSTANT TLSH-IDLE
1 CONSTANT TLSH-CLIENT-HELLO-SENT
2 CONSTANT TLSH-SERVER-HELLO-RCVD
3 CONSTANT TLSH-EE-RCVD
4 CONSTANT TLSH-CERT-RCVD
5 CONSTANT TLSH-CV-RCVD
6 CONSTANT TLSH-SERVER-FINISHED
7 CONSTANT TLSH-CLIENT-FINISHED-PENDING
8 CONSTANT TLSH-APPLICATION-READY
9 CONSTANT TLSH-CONNECTED
10 CONSTANT TLSH-SERVER-WAIT-CLIENT-HELLO
11 CONSTANT TLSH-SERVER-CLIENT-HELLO
12 CONSTANT TLSH-SERVER-HELLO
13 CONSTANT TLSH-SERVER-FLIGHT-READY
\ A TLS 1.2 client handshake, after its ServerHello: the server's
\ certificate, its key exchange, ServerHelloDone, when the client's flight
\ (ClientKeyExchange, ChangeCipherSpec, Finished) is due, then sent, then
\ the server's ChangeCipherSpec.  The server's Finished leads to
\ TLSH-APPLICATION-READY as in TLS 1.3.
20 CONSTANT TLSH-12-SERVER-HELLO
21 CONSTANT TLSH-12-CERT
22 CONSTANT TLSH-12-KEY-EXCHANGE
23 CONSTANT TLSH-12-FLIGHT-DUE
24 CONSTANT TLSH-12-FLIGHT-SENT
25 CONSTANT TLSH-12-SERVER-CCS
\ After a HelloRetryRequest the second ClientHello is due; the driver sends
\ TLS-HELLO-RETRY's record, and TLS-HELLO-RETRY-SENT returns the state to
\ TLSH-CLIENT-HELLO-SENT.
26 CONSTANT TLSH-CH2-DUE

0 CONSTANT TLS-E-OK
-4201 CONSTANT TLS-E-PEER-ALERT
-4202 CONSTANT TLS-E-POST-HANDSHAKE
-4203 CONSTANT TLS-E-RECORD
-4204 CONSTANT TLS-E-STATE
-4205 CONSTANT TLS-E-ALPN-CONFIG
-4206 CONSTANT TLS-E-BUSY
-4207 CONSTANT TLS-E-EXPORT-STATE
-4208 CONSTANT TLS-E-EXPORT-PARAM
-4209 CONSTANT TLS-E-EXPORT-RANGE
-4210 CONSTANT TLS-E-EXPORT-ALIAS
-4211 CONSTANT TLS-E-EXPORT-CRYPTO
-4212 CONSTANT TLS-E-LOCAL-ALERT
-4213 CONSTANT TLS-E-HANDSHAKE-PARAM
-4216 CONSTANT TLS-E-HANDSHAKE-CRYPTO
-4217 CONSTANT TLS-E-HANDSHAKE-CANCELLED
-4218 CONSTANT TLS-E-TRANSPORT
-4219 CONSTANT TLS-E-WOULD-BLOCK
-4220 CONSTANT TLS-E-EARLY-DATA-LIMIT
-4221 CONSTANT TLS-E-PEER-FINISHED
-4222 CONSTANT TLS-E-HANDSHAKE-TIMEOUT

VARIABLE _TLS-TCB-CTX
VARIABLE _TLS-TCB-TCB

: _TLS-CTX>TCB  ( ctx -- tcb | 0 )
    DUP TLS-CTX-MEMBER? 0= IF DROP 0 EXIT THEN
    DUP _TLS-TCB-CTX ! TLS-CTX.TCB @ DUP _TLS-TCB-TCB !
    DUP 0= IF EXIT THEN
    DUP TCB-MEMBER? 0= IF DROP 0 EXIT THEN
    _TLS-TCB-CTX @ TLS-CTX.TCB-GENERATION @
    _TLS-TCB-CTX @ TCB-ATTACHED-TO? 0= IF 0 EXIT THEN
    _TLS-TCB-TCB @ ;

: _TLS-ATTACH-TCB  ( ctx tcb -- ior )
    \ Shared TLS/TCB scratch belongs to the TLS owner.  Refuse an unlocked
    \ caller before publishing either argument so it cannot corrupt an
    \ in-flight exact attachment transaction.
    _TLS-OWNER-HELD? 0= IF 2DROP TLS-E-BUSY EXIT THEN
    _TLS-TCB-TCB ! _TLS-TCB-CTX !
    _TLS-TCB-CTX @ TLS-CTX-MEMBER? 0= IF TLS-E-STATE EXIT THEN
    _TLS-TCB-CTX @ TLS-CTX-CLAIMED? 0= IF TLS-E-STATE EXIT THEN
    _TLS-TCB-CTX @ TLS-CTX.ROLE @ DUP TLS-ROLE-CLIENT =
    SWAP TLS-ROLE-SERVER = OR 0= IF TLS-E-STATE EXIT THEN
    _TLS-TCB-CTX @ TLS-CTX.TCB @ 0<>
    _TLS-TCB-CTX @ TLS-CTX.TCB-GENERATION @ 0<> OR IF
        TLS-E-STATE EXIT
    THEN
    NET-TX-ACQUIRE
    _TLS-TCB-TCB @ _TLS-TCB-CTX @ (TCP-ATTACH) DUP IF
        2DROP NET-TX-RELEASE TLS-E-TRANSPORT EXIT
    THEN
    DROP
    _TLS-TCB-TCB @ _TLS-TCB-CTX @ TLS-CTX.TCB !
    _TLS-TCB-CTX @ TLS-CTX.TCB-GENERATION !
    NET-TX-RELEASE
    TLS-E-OK ;

: _TLS-DETACH-TCB  ( ctx -- tcb | 0 )
    _TLS-OWNER-HELD? 0= IF DROP 0 EXIT THEN
    NET-TX-ACQUIRE
    DUP _TLS-TCB-CTX ! _TLS-CTX>TCB
    DUP 0= IF NET-TX-RELEASE EXIT THEN
    DUP _TLS-TCB-TCB !
    _TLS-TCB-TCB @ _TLS-TCB-CTX @ TLS-CTX.TCB-GENERATION @
    _TLS-TCB-CTX @ (TCP-DETACH) IF
        DROP NET-TX-RELEASE 0 EXIT
    THEN
    0 _TLS-TCB-CTX @ TLS-CTX.TCB-GENERATION !
    0 _TLS-TCB-CTX @ TLS-CTX.TCB !
    NET-TX-RELEASE
    ;

: _TLS-OWNER-CLOSE-TCB  ( ctx -- ior )
    _TLS-TCB-CTX !
    _TLS-TCB-CTX @ TLS-CTX.TCB @
    _TLS-TCB-CTX @ TLS-CTX.TCB-GENERATION @
    _TLS-TCB-CTX @ TCP-OWNER-CLOSE DUP 0= IF
        0 _TLS-TCB-CTX @ TLS-CTX.TCB-GENERATION !
        0 _TLS-TCB-CTX @ TLS-CTX.TCB !
    THEN ;

: _TLS-OWNER-ABORT-TCB  ( ctx -- status ior )
    _TLS-TCB-CTX !
    _TLS-TCB-CTX @ TLS-CTX.TCB @
    _TLS-TCB-CTX @ TLS-CTX.TCB-GENERATION @
    _TLS-TCB-CTX @ TCP-OWNER-ABORT DUP 0= IF
        0 _TLS-TCB-CTX @ TLS-CTX.TCB-GENERATION !
        0 _TLS-TCB-CTX @ TLS-CTX.TCB !
    THEN ;

: _TLS-OWNER-ABORT-TCB-WAIT  ( ctx -- status ior )
    _TLS-TCB-CTX !
    _TLS-TCB-CTX @ TLS-CTX.TCB @
    _TLS-TCB-CTX @ TLS-CTX.TCB-GENERATION @
    _TLS-TCB-CTX @ TCP-OWNER-ABORT-ACQUIRE DUP 0= IF
        0 _TLS-TCB-CTX @ TLS-CTX.TCB-GENERATION !
        0 _TLS-TCB-CTX @ TLS-CTX.TCB !
    THEN ;

: _TLS-TCP-AUTHORITY  ( ctx -- tcb generation ctx )
    DUP TLS-CTX.TCB @ SWAP
    DUP TLS-CTX.TCB-GENERATION @ SWAP ;

: _TLS-OWNER-SEND-READY?  ( ctx -- ready? ior )
    _TLS-TCP-AUTHORITY TCP-OWNER-SEND-READY? ;

: _TLS-OWNER-SEND-EXACT  ( ctx addr len -- actual ior )
    >R >R _TLS-TCP-AUTHORITY R> R> TCP-OWNER-SEND-EXACT ;

: _TLS-OWNER-RECV  ( ctx addr maxlen -- actual ior )
    >R >R _TLS-TCP-AUTHORITY R> R> TCP-OWNER-RECV ;

VARIABLE _TLSOW-CTX
VARIABLE _TLSOW-SRC
VARIABLE _TLSOW-LEN

: _TLS-OWNER-SEND-EXACT-WAIT  ( ctx addr len attempts -- actual )
    >R _TLSOW-LEN ! _TLSOW-SRC ! _TLSOW-CTX ! R>
    0 ?DO
        _TLSOW-CTX @ _TLSOW-SRC @ _TLSOW-LEN @
        _TLS-OWNER-SEND-EXACT
        DUP IF 2DROP 0 UNLOOP EXIT THEN DROP
        DUP _TLSOW-LEN @ = IF UNLOOP EXIT THEN
        DROP TCP-POLL
        _TLSOW-CTX @ _TLS-CTX>TCB DUP 0= IF DROP 0 UNLOOP EXIT THEN
        TCB.STATE @ DUP TCPS-FAILED = SWAP TCPS-CLOSED = OR IF
            0 UNLOOP EXIT
        THEN
        _TLSOW-CTX @ _TLS-OWNER-SEND-READY?
        DUP IF 2DROP 0 UNLOOP EXIT THEN DROP 0= IF
            TCP-EMIT-READY? 0= IF
                BEGIN TCP-EMIT-READY? 0= WHILE REPEAT
            ELSE
                NET-IDLE
            THEN
        THEN
    LOOP
    0 ;

\ Fatal TLS alert descriptions returned by peer-input parsers.  Positive
\ values are wire descriptions; negative values remain local KDOS statuses.
10  CONSTANT TLS-AD-UNEXPECTED-MESSAGE
40  CONSTANT TLS-AD-HANDSHAKE-FAILURE
47  CONSTANT TLS-AD-ILLEGAL-PARAMETER
50  CONSTANT TLS-AD-DECODE-ERROR
70  CONSTANT TLS-AD-PROTOCOL-VERSION
80  CONSTANT TLS-AD-INTERNAL-ERROR
109 CONSTANT TLS-AD-MISSING-EXTENSION
110 CONSTANT TLS-AD-UNSUPPORTED-EXTENSION
120 CONSTANT TLS-AD-NO-APPLICATION-PROTOCOL
20  CONSTANT TLS-AD-BAD-RECORD-MAC
22  CONSTANT TLS-AD-RECORD-OVERFLOW
51  CONSTANT TLS-AD-DECRYPT-ERROR

\ --- Machine-Wide TLS Workspace Owner ---
\ Locks 8 and 9 belong to checked BIOS crypto and KDOS HMAC/HKDF.  TLS owns
\ lock 10 and always acquires it before either lower lock.  Hardware locks are
\ reentrant only by physical core and have no depth, so software additionally
\ binds recursion to both core and task and refuses a different task on the
\ same core without touching the hardware lock.
10 CONSTANT TLS-OWNER-LOCK
VARIABLE TLS-OWNER-CORE
VARIABLE TLS-OWNER-TASK
VARIABLE TLS-OWNER-DEPTH

: _TLS-OWNER-CLEAR ( -- )
    -1 TLS-OWNER-CORE ! -1 TLS-OWNER-TASK ! 0 TLS-OWNER-DEPTH ! ;

: _TLS-OWNER? ( -- flag )
    COREID TLS-OWNER-CORE @ =
    TASK-ID TLS-OWNER-TASK @ = AND ;

' _TLS-OWNER? IS _TLS-OWNER-HELD?

: TLS-OWNER-TRY ( -- ior )
    TLS-OWNER-DEPTH @ 0> IF
        _TLS-OWNER? 0= IF TLS-E-BUSY EXIT THEN
        TLS-OWNER-DEPTH @ 1+ DUP 0> 0= IF DROP TLS-E-BUSY EXIT THEN
        TLS-OWNER-DEPTH ! TLS-E-OK EXIT
    THEN
    TLS-OWNER-LOCK SPIN@ IF TLS-E-BUSY EXIT THEN
    COREID TLS-OWNER-CORE ! TASK-ID TLS-OWNER-TASK !
    1 TLS-OWNER-DEPTH ! TLS-E-OK ;

: TLS-OWNER-ACQUIRE ( -- )
    BEGIN TLS-OWNER-TRY DUP WHILE DROP YIELD? REPEAT DROP ;

: TLS-OWNER-RELEASE ( -- )
    TLS-OWNER-DEPTH @ 0= IF EXIT THEN
    _TLS-OWNER? 0= IF EXIT THEN
    TLS-OWNER-DEPTH @ 1- DUP TLS-OWNER-DEPTH ! IF EXIT THEN
    -1 TLS-OWNER-CORE ! -1 TLS-OWNER-TASK !
    TLS-OWNER-LOCK SPIN! ;

\ Public lifetime operations serialize reuse through the same TLS owner as
\ every context mutator.  Internal code that already holds the owner uses the
\ parenthesized bodies so an incarnation cannot be claimed or wiped twice.
: TLS-CTX-CLAIM  ( ctx -- flag )
    TLS-OWNER-TRY IF DROP 0 EXIT THEN
    DUP TLS-CTX-MEMBER? 0= IF DROP TLS-OWNER-RELEASE 0 EXIT THEN
    DUP TLS-CTX.STATE @ TLSS-NONE =
    OVER TLS-CTX.ROLE @ TLS-ROLE-NONE = AND
    OVER TLS-CTX.TCB @ 0= AND
    OVER TLS-CTX.TCB-GENERATION @ 0= AND
    OVER TLS-CTX.SOCKET-OWNER @ 0= AND 0= IF
        DROP TLS-OWNER-RELEASE 0 EXIT
    THEN
    (TLS-CTX-CLAIM) >R TLS-OWNER-RELEASE R> ;

: TLS-CTX-RELEASE  ( ctx -- ior )
    TLS-OWNER-TRY IF DROP TLS-E-BUSY EXIT THEN
    DUP TLS-CTX-MEMBER? 0= IF
        DROP TLS-OWNER-RELEASE TLS-E-STATE EXIT
    THEN
    DUP TLS-CTX-CLAIMED? 0= IF
        DROP TLS-OWNER-RELEASE TLS-E-STATE EXIT
    THEN
    DUP TLS-CTX-RAW-CALL? 0= IF
        DROP TLS-OWNER-RELEASE TLS-E-STATE EXIT
    THEN
    \ Public release is only a quiescent raw-lifetime operation.  Live roles,
    \ transport bindings, and socket ownership are dismantled by the exact
    \ close/abort paths, which call the parenthesized body while owning TLS.
    DUP TLS-CTX.STATE @ TLSS-NONE <>
    OVER TLS-CTX.ROLE @ TLS-ROLE-NONE <> OR
    OVER TLS-CTX.TCB @ 0<> OR
    OVER TLS-CTX.TCB-GENERATION @ 0<> OR
    OVER TLS-CTX.SOCKET-OWNER @ 0<> OR IF
        DROP TLS-OWNER-RELEASE TLS-E-STATE EXIT
    THEN
    (TLS-CTX-RELEASE)
    TLS-OWNER-RELEASE TLS-E-OK ;

: _TLS-OWNER-RETURN ( ior -- ior )
    >R TLS-OWNER-RELEASE R> ;

_TLS-OWNER-CLEAR

\ The record layer and several documented mutation APIs precede the server
\ emitter metadata in this module.  They compile against this deferred gate;
\ the lock-free, scratch-free implementation is bound after the pure context
\ membership predicate and emitter metadata have both been declared.
DEFER _TLS-SERVER-FLIGHT-ACTIVE?
: _TLS-NO-SERVER-FLIGHT-ACTIVE?  ( ctx -- flag )  DROP 0 ;
' _TLS-NO-SERVER-FLIGHT-ACTIVE? IS _TLS-SERVER-FLIGHT-ACTIVE?
DEFER _TLS-SERVER-INGRESS-ACTIVE?
: _TLS-NO-SERVER-INGRESS-ACTIVE?  ( ctx -- flag )  DROP 0 ;
' _TLS-NO-SERVER-INGRESS-ACTIVE? IS _TLS-SERVER-INGRESS-ACTIVE?
DEFER _TLS-SERVER-DRIVER-ACTIVE?
: _TLS-NO-SERVER-DRIVER-ACTIVE?  ( ctx -- flag )  DROP 0 ;
' _TLS-NO-SERVER-DRIVER-ACTIVE? IS _TLS-SERVER-DRIVER-ACTIVE?

\ One scratch-free predicate protects every upper-driver-owned server phase.
\ The emitter and client-flight implementations bind the two deferred halves
\ later in the module, after their per-context metadata has been declared.
: _TLS-SERVER-PROTOCOL-OWNED?  ( ctx -- flag )
    DUP _TLS-SERVER-FLIGHT-ACTIVE?
    SWAP _TLS-SERVER-INGRESS-ACTIVE? OR ;

: TLS-EXPORTER-WIPE ( ctx -- )
    TLS-CTX.EXPORTER-MS 32 0 FILL ;

\ TLS-ALPN-CONFIGURE ( ctx name-a name-u -- ior )
\   Copy one exact, required ALPN ProtocolName into connection-owned storage.
\   A zero length intentionally disables ALPN.  Invalid input leaves the
\   previous configuration and negotiation result untouched.
VARIABLE _TAC-CTX
VARIABLE _TAC-NAME
VARIABLE _TAC-LEN

: (TLS-ALPN-CONFIGURE) ( ctx name-a name-u -- ior )
    _TAC-LEN ! _TAC-NAME ! _TAC-CTX !
    _TAC-CTX @ 0= IF TLS-E-ALPN-CONFIG EXIT THEN
    _TAC-CTX @ TLS-CTX.STATE @ TLSS-NONE <> IF
        TLS-E-ALPN-CONFIG EXIT
    THEN
    _TAC-LEN @ DUP 0< SWAP TLS-ALPN-NAME-MAX > OR IF
        TLS-E-ALPN-CONFIG EXIT
    THEN
    _TAC-LEN @ 0> _TAC-NAME @ 0= AND IF TLS-E-ALPN-CONFIG EXIT THEN
    _TAC-LEN @ 0> IF
        _TAC-NAME @ _TAC-LEN @ + _TAC-NAME @ U<
    ELSE
        FALSE
    THEN IF
        TLS-E-ALPN-CONFIG EXIT
    THEN
    \ MOVE admits a caller slice that aliases this same context.  Publish the
    \ new length only after validation and the complete bounded copy.
    _TAC-LEN @ 0> IF
        _TAC-NAME @ _TAC-CTX @ TLS-CTX.ALPN-NAME _TAC-LEN @ MOVE
    THEN
    _TAC-LEN @ TLS-ALPN-NAME-MAX < IF
        _TAC-CTX @ TLS-CTX.ALPN-NAME _TAC-LEN @ +
        TLS-ALPN-NAME-MAX _TAC-LEN @ - 0 FILL
    THEN
    _TAC-LEN @ _TAC-CTX @ TLS-CTX.ALPN-NAME-LEN !
    0 _TAC-CTX @ TLS-CTX.ALPN-SELECTED-LEN !
    TLS-ALPN-NONE _TAC-CTX @ TLS-CTX.ALPN-PROFILE !
    TLS-ALPN-NONE _TAC-CTX @ TLS-CTX.ALPN-NEGOTIATED !
    TLS-E-OK ;

: TLS-ALPN-CONFIGURE ( ctx name-a name-u -- ior )
    TLS-OWNER-TRY IF 2DROP DROP TLS-E-BUSY EXIT THEN
    (TLS-ALPN-CONFIGURE) _TLS-OWNER-RETURN ;

: TLS-ALPN-CONFIGURED ( ctx -- name-a name-u )
    DUP TLS-CTX.ALPN-NAME SWAP TLS-CTX.ALPN-NAME-LEN @ ;

: TLS-ALPN-SELECTED ( ctx -- name-a name-u )
    DUP TLS-CTX.STATE @ TLSS-ESTABLISHED <>
    OVER TLS-CTX.PEER-AUTH @ 1 <> OR IF DROP 0 0 EXIT THEN
    DUP TLS-CTX.ALPN-NAME SWAP TLS-CTX.ALPN-SELECTED-LEN @ ;

\ Seal the temporary HTTP selector into the same owned generic storage used
\ by all other protocols.  A conflicting direct-field configuration fails.
VARIABLE _TAP-CTX

: _TLS-ALPN-PREPARE ( ctx -- ior )
    _TAP-CTX !
    _TAP-CTX @ TLS-CTX.ALPN-PROFILE @ TLS-ALPN-NONE = IF
        TLS-E-OK EXIT
    THEN
    _TAP-CTX @ TLS-CTX.ALPN-PROFILE @ TLS-ALPN-HTTP11 <> IF
        TLS-E-ALPN-CONFIG EXIT
    THEN
    _TAP-CTX @ TLS-CTX.ALPN-NAME-LEN @ 0= IF
        _TAP-CTX @ TLS-ALPN-HTTP11-NAME /TLS-ALPN-HTTP11-NAME
        TLS-ALPN-CONFIGURE DUP IF EXIT THEN DROP
        TLS-ALPN-HTTP11 _TAP-CTX @ TLS-CTX.ALPN-PROFILE !
        TLS-E-OK EXIT
    THEN
    _TAP-CTX @ TLS-CTX.ALPN-NAME-LEN @ /TLS-ALPN-HTTP11-NAME <>
    IF TLS-E-ALPN-CONFIG EXIT THEN
    _TAP-CTX @ TLS-CTX.ALPN-NAME TLS-ALPN-HTTP11-NAME
    /TLS-ALPN-HTTP11-NAME _XC-BYTES= 0= IF TLS-E-ALPN-CONFIG EXIT THEN
    TLS-E-OK ;

\ TLS-ALPN-BUILD-OFFER ( ctx out-a out-u -- written ior )
\   Serialize one complete ALPN ClientHello extension from the context-owned
\   ProtocolName.  Zero configured bytes intentionally emits no extension.
\   Bounds are checked before the destination is modified.
VARIABLE _TABO-CTX
VARIABLE _TABO-OUT
VARIABLE _TABO-CAP
VARIABLE _TABO-LEN
VARIABLE _TABO-NEED
VARIABLE _TRO-A
VARIABLE _TRO-A-U
VARIABLE _TRO-B
VARIABLE _TRO-B-U

: _TLS-RANGES-OVERLAP? ( a a-u b b-u -- flag )
    _TRO-B-U ! _TRO-B ! _TRO-A-U ! _TRO-A !
    _TRO-A-U @ 0= _TRO-B-U @ 0= OR IF 0 EXIT THEN
    _TRO-A @ _TRO-B @ _TRO-B-U @ + U<
    _TRO-B @ _TRO-A @ _TRO-A-U @ + U< AND ;

: (TLS-ALPN-BUILD-OFFER) ( ctx out-a out-u -- written ior )
    _TABO-CAP ! _TABO-OUT ! _TABO-CTX !
    _TABO-CTX @ 0= IF 0 TLS-E-ALPN-CONFIG EXIT THEN
    _TABO-CTX @ TLS-CTX.ALPN-NAME-LEN @ DUP _TABO-LEN !
    DUP 0< SWAP TLS-ALPN-NAME-MAX > OR IF
        0 TLS-E-ALPN-CONFIG EXIT
    THEN
    _TABO-LEN @ 0= IF 0 TLS-E-OK EXIT THEN
    _TABO-LEN @ 7 + _TABO-NEED !
    _TABO-OUT @ 0= _TABO-CAP @ 0< OR
    _TABO-CAP @ _TABO-NEED @ < OR IF
        0 TLS-E-ALPN-CONFIG EXIT
    THEN
    _TABO-OUT @ _TABO-NEED @ + _TABO-OUT @ U< IF
        0 TLS-E-ALPN-CONFIG EXIT
    THEN
    _TABO-OUT @ _TABO-NEED @
    _TABO-CTX @ TLS-CTX.ALPN-NAME _TABO-LEN @
    _TLS-RANGES-OVERLAP? IF 0 TLS-E-ALPN-CONFIG EXIT THEN
    \ Copy the possibly overlapping source before writing the header.  MOVE
    \ supplies memmove semantics for ordinary caller-side aliases; output may
    \ not overlap the sealed context storage itself.
    _TABO-CTX @ TLS-CTX.ALPN-NAME
    _TABO-OUT @ 7 + _TABO-LEN @ MOVE
    16 _TABO-OUT @ NW16!
    _TABO-LEN @ 3 + _TABO-OUT @ 2 + NW16!
    _TABO-LEN @ 1+ _TABO-OUT @ 4 + NW16!
    _TABO-LEN @ _TABO-OUT @ 6 + C!
    _TABO-NEED @ TLS-E-OK ;

: TLS-ALPN-BUILD-OFFER ( ctx out-a out-u -- written ior )
    TLS-OWNER-TRY IF 2DROP DROP 0 TLS-E-BUSY EXIT THEN
    (TLS-ALPN-BUILD-OFFER)
    >R >R TLS-OWNER-RELEASE R> R> ;

\ TLS-ALPN-CHECK-SELECTION ( ctx ext-a ext-u -- ior )
\   Validate complete EncryptedExtensions ALPN extension_data without
\   publishing a result.  The full EncryptedExtensions parser uses this form
\   so a later duplicate or malformed extension cannot leave a partial result.
VARIABLE _TAAS-CTX
VARIABLE _TAAS-EXT
VARIABLE _TAAS-LEN
VARIABLE _TAAS-NAME-LEN

: TLS-ALPN-CHECK-SELECTION ( ctx ext-a ext-u -- ior )
    _TAAS-LEN ! _TAAS-EXT ! _TAAS-CTX !
    _TAAS-CTX @ 0= _TAAS-EXT @ 0= OR IF TLS-E-ALPN-CONFIG EXIT THEN
    _TAAS-CTX @ TLS-CTX.ALPN-NAME-LEN @ 0= IF
        TLS-E-ALPN-CONFIG EXIT
    THEN
    _TAAS-LEN @ 3 < IF TLS-E-ALPN-CONFIG EXIT THEN
    _TAAS-EXT @ _TAAS-LEN @ + _TAAS-EXT @ U< IF
        TLS-E-ALPN-CONFIG EXIT
    THEN
    _TAAS-EXT @ _BE16@ 2 + _TAAS-LEN @ <> IF
        TLS-E-ALPN-CONFIG EXIT
    THEN
    _TAAS-EXT @ 2 + C@ DUP _TAAS-NAME-LEN !
    DUP 0= SWAP 3 + _TAAS-LEN @ <> OR IF
        TLS-E-ALPN-CONFIG EXIT
    THEN
    _TAAS-NAME-LEN @ _TAAS-CTX @ TLS-CTX.ALPN-NAME-LEN @ <> IF
        TLS-E-ALPN-CONFIG EXIT
    THEN
    _TAAS-EXT @ 3 + _TAAS-CTX @ TLS-CTX.ALPN-NAME
    _TAAS-NAME-LEN @ _XC-BYTES= 0= IF TLS-E-ALPN-CONFIG EXIT THEN
    TLS-E-OK ;

\ TLS-ALPN-ACCEPT-SELECTION ( ctx ext-a ext-u -- ior )
\   Standalone exact selection parser.  Publication occurs only after all
\   nested lengths and bytes have passed the check above.
: (TLS-ALPN-ACCEPT-SELECTION) ( ctx ext-a ext-u -- ior )
    TLS-ALPN-CHECK-SELECTION DUP IF EXIT THEN DROP
    _TAAS-NAME-LEN @ _TAAS-CTX @ TLS-CTX.ALPN-SELECTED-LEN !
    _TAAS-CTX @ TLS-CTX.ALPN-PROFILE @ TLS-ALPN-HTTP11 = IF
        TLS-ALPN-HTTP11 _TAAS-CTX @ TLS-CTX.ALPN-NEGOTIATED !
    THEN
    TLS-E-OK ;

: TLS-ALPN-ACCEPT-SELECTION ( ctx ext-a ext-u -- ior )
    TLS-OWNER-TRY IF 2DROP DROP TLS-E-BUSY EXIT THEN
    2 PICK _TLS-SERVER-PROTOCOL-OWNED? IF
        2DROP DROP TLS-E-BUSY _TLS-OWNER-RETURN EXIT
    THEN
    (TLS-ALPN-ACCEPT-SELECTION) _TLS-OWNER-RETURN ;

\ Owner-qualified entry to the secret-scalar substrate.  This remains an
\ internal primitive: TLS credential provisioning will own private-key bytes
\ and expose only an opaque generational handle.  Inputs and outputs are
\ little-endian Field values.  Scalar contents with admitted, non-aliasing
\ spans run the same full path; an invalid scalar runs that path with the
\ dummy scalar one and leaves both output spans unchanged.  The base point
\ is the curve's, or for ECDH a peer's point its caller validated on the
\ curve; the complete formulas take any such point.
: _P256S-ARGS-STATUS ( scalar out-x out-y -- ior )
    _P256S-OUT-Y ! _P256S-OUT-X ! _P256S-IN !
    _P256S-IN @ 32 CALLER-SPAN-STATUS IF _P256S-E-RANGE EXIT THEN
    _P256S-OUT-X @ 32 CALLER-SPAN-STATUS IF _P256S-E-RANGE EXIT THEN
    _P256S-OUT-Y @ 32 CALLER-SPAN-STATUS IF _P256S-E-RANGE EXIT THEN
    TLS-E-OK ;

: _P256S-RANGES-OVERLAP? ( a a-u b b-u -- flag )
    _P256S-OV-B-U ! _P256S-OV-B !
    _P256S-OV-A-U ! _P256S-OV-A !
    _P256S-OV-A @ _P256S-OV-B @ _P256S-OV-B-U @ + U<
    _P256S-OV-B @ _P256S-OV-A @ _P256S-OV-A-U @ + U< AND ;

: _P256S-OUTPUT-STATIC-ALIAS? ( out -- flag )
    32 P256-GX _EC-ONE 32 + P256-GX - _P256S-RANGES-OVERLAP? ;

: _P256S-ARGS-ALIAS? ( -- flag )
    _P256S-IN @ 32 _P256-SECRET-WORK /P256-SECRET-WORK
    _P256S-RANGES-OVERLAP?
    _P256S-OUT-X @ 32 _P256-SECRET-WORK /P256-SECRET-WORK
    _P256S-RANGES-OVERLAP? OR
    _P256S-OUT-Y @ 32 _P256-SECRET-WORK /P256-SECRET-WORK
    _P256S-RANGES-OVERLAP? OR
    _P256S-IN @ 32 _P256S-OUT-X @ 32 _P256S-RANGES-OVERLAP? OR
    _P256S-IN @ 32 _P256S-OUT-Y @ 32 _P256S-RANGES-OVERLAP? OR
    _P256S-OUT-X @ 32 _P256S-OUT-Y @ 32 _P256S-RANGES-OVERLAP? OR
    _P256S-IN @ 32 TLS-OWNER-CORE
    TLS-OWNER-DEPTH 1 CELLS + TLS-OWNER-CORE - _P256S-RANGES-OVERLAP? OR
    _P256S-OUT-X @ 32 TLS-OWNER-CORE
    TLS-OWNER-DEPTH 1 CELLS + TLS-OWNER-CORE - _P256S-RANGES-OVERLAP? OR
    _P256S-OUT-Y @ 32 TLS-OWNER-CORE
    TLS-OWNER-DEPTH 1 CELLS + TLS-OWNER-CORE - _P256S-RANGES-OVERLAP? OR
    _P256S-OUT-X @ _P256S-OUTPUT-STATIC-ALIAS? OR
    _P256S-OUT-Y @ _P256S-OUTPUT-STATIC-ALIAS? OR
    _P256S-BASE-X @ 32 _P256-SECRET-WORK /P256-SECRET-WORK
    _P256S-RANGES-OVERLAP? OR
    _P256S-BASE-Y @ 32 _P256-SECRET-WORK /P256-SECRET-WORK
    _P256S-RANGES-OVERLAP? OR ;

: _P256S-UNWIND ( throw -- )
    >R _P256S-CLEANUP TLS-OWNER-RELEASE R> THROW ;

: _P256S-FINISH ( ior -- ior )
    >R _P256S-CLEANUP TLS-OWNER-RELEASE R> ;

: _P256-SECRET-MUL-CHECKED ( scalar base-x base-y out-x out-y -- ior )
    TLS-OWNER-TRY IF 2DROP 2DROP DROP TLS-E-BUSY EXIT THEN
    2SWAP _P256S-BASE-Y ! _P256S-BASE-X !
    _P256S-ARGS-STATUS DUP IF _P256S-FINISH EXIT THEN DROP
    _P256S-BASE-X @ 32 CALLER-SPAN-STATUS
    _P256S-BASE-Y @ 32 CALLER-SPAN-STATUS OR IF
        _P256S-E-RANGE _P256S-FINISH EXIT
    THEN
    _P256S-ARGS-ALIAS? IF _P256S-E-ALIAS _P256S-FINISH EXIT THEN
    ['] _P256S-SECRET-RUN CATCH DUP IF _P256S-UNWIND THEN DROP
    _P256S-RANGE-ACC @ IF
        _P256S-AFF-X _P256S-OUT-X @ 32 MOVE
        _P256S-AFF-Y _P256S-OUT-Y @ 32 MOVE
        TLS-E-OK
    ELSE
        _P256S-E-SCALAR
    THEN
    _P256S-FINISH ;

: _P256-SECRET-BASE-MUL-CHECKED ( scalar out-x out-y -- ior )
    >R >R P256-GX P256-GY R> R> _P256-SECRET-MUL-CHECKED ;

\ --- RFC 6979 ECDSA-P256-SHA256 signing substrate ---
\
\ This raw-key entry remains internal.  The credential layer below will keep
\ private bytes in lower-owned storage and resolve only an opaque handle into
\ this operation while lock 10 is held.  RFC 6979 generation is organized as
\ fixed four-trial batches.  Every trial performs a real fixed-schedule base
\ multiplication and complete r/s arithmetic, including trials after the
\ first usable signature.  If all four fail the RFC range or ECDSA r/s tests,
\ the exact rejection transition is retained and another four-trial batch is
\ run.  Four is therefore a timing batch, never an attempt or functionality
\ limit.
\
\ The private path has a fixed architectural instruction/Field schedule in
\ the ordinary one-batch case.  It is not a physical DPA-resistance claim.
\ Canonical DER construction follows only after r and s are accepted; its
\ public output length and byte copies are intentionally not part of the
\ private fixed-schedule claim.

856 CONSTANT /ECDSA-P256-SIGN-WORK
CREATE _ECDSA-P256-SIGN-WORK /ECDSA-P256-SIGN-WORK ALLOT
_ECDSA-P256-SIGN-WORK /ECDSA-P256-SIGN-WORK 0 FILL

: _EPS-K          _ECDSA-P256-SIGN-WORK ;          \ RFC K, big-endian bytes
: _EPS-V          _ECDSA-P256-SIGN-WORK 32 + ;     \ RFC V / candidate, BE
: _EPS-HOUT       _ECDSA-P256-SIGN-WORK 64 + ;
: _EPS-D          _ECDSA-P256-SIGN-WORK 96 + ;     \ selected private d, LE
: _EPS-H1         _ECDSA-P256-SIGN-WORK 128 + ;    \ bits2octets(h1), LE
: _EPS-NONCE      _ECDSA-P256-SIGN-WORK 160 + ;    \ selected/dummy k, LE
: _EPS-X          _ECDSA-P256-SIGN-WORK 192 + ;
: _EPS-Y          _ECDSA-P256-SIGN-WORK 224 + ;
: _EPS-RC         _ECDSA-P256-SIGN-WORK 256 + ;
: _EPS-SC         _ECDSA-P256-SIGN-WORK 288 + ;
: _EPS-R          _ECDSA-P256-SIGN-WORK 320 + ;
: _EPS-S          _ECDSA-P256-SIGN-WORK 352 + ;
: _EPS-TMP        _ECDSA-P256-SIGN-WORK 384 + ;
: _EPS-ZERO       _ECDSA-P256-SIGN-WORK 416 + ;
: _EPS-ONE        _ECDSA-P256-SIGN-WORK 448 + ;
: _EPS-MSG        _ECDSA-P256-SIGN-WORK 480 + ;    \ maximum HMAC message: 97
\ Seven scrubbed alignment bytes follow the 97-byte message lane.
: _EPS-DER        _ECDSA-P256-SIGN-WORK 584 + ;    \ exact P-256 DER max: 72
: _EPS-KEY        _ECDSA-P256-SIGN-WORK 656 + ;
: _EPS-HASH       _ECDSA-P256-SIGN-WORK 664 + ;
: _EPS-OUT        _ECDSA-P256-SIGN-WORK 672 + ;
: _EPS-CAP        _ECDSA-P256-SIGN-WORK 680 + ;
: _EPS-KEY-VALID  _ECDSA-P256-SIGN-WORK 688 + ;
: _EPS-BORROW     _ECDSA-P256-SIGN-WORK 696 + ;
: _EPS-ACC        _ECDSA-P256-SIGN-WORK 704 + ;
: _EPS-CAND-VALID _ECDSA-P256-SIGN-WORK 712 + ;
: _EPS-FOUND      _ECDSA-P256-SIGN-WORK 720 + ;
: _EPS-MASK       _ECDSA-P256-SIGN-WORK 728 + ;
: _EPS-HMAC-IOR   _ECDSA-P256-SIGN-WORK 736 + ;
: _EPS-DER-POS    _ECDSA-P256-SIGN-WORK 744 + ;
: _EPS-DER-VLEN   _ECDSA-P256-SIGN-WORK 752 + ;
: _EPS-DER-PAD    _ECDSA-P256-SIGN-WORK 760 + ;
: _EPS-DER-SRC    _ECDSA-P256-SIGN-WORK 768 + ;
: _EPS-DER-LEN    _ECDSA-P256-SIGN-WORK 776 + ;
: _EPS-R-LEN      _ECDSA-P256-SIGN-WORK 784 + ;
: _EPS-R-PAD      _ECDSA-P256-SIGN-WORK 792 + ;
: _EPS-S-LEN      _ECDSA-P256-SIGN-WORK 800 + ;
: _EPS-S-PAD      _ECDSA-P256-SIGN-WORK 808 + ;
: _EPS-OV-A       _ECDSA-P256-SIGN-WORK 816 + ;
: _EPS-OV-A-U     _ECDSA-P256-SIGN-WORK 824 + ;
: _EPS-OV-B       _ECDSA-P256-SIGN-WORK 832 + ;
: _EPS-OV-B-U     _ECDSA-P256-SIGN-WORK 840 + ;
: _EPS-PHASE      _ECDSA-P256-SIGN-WORK 848 + ;
\ The allocation ends at the last live cell.  Its two newly composed private
\ lanes are this exact 856 bytes plus the separate 960-byte P-256 lane: 1,816
\ bytes.  Existing lower HMAC/SHA scratch is separately owned and accounted.

-4311 CONSTANT _EPS-E-RANGE
-4312 CONSTANT _EPS-E-ALIAS
-4313 CONSTANT _EPS-E-KEY
-4314 CONSTANT _EPS-E-CAPACITY
-4315 CONSTANT _EPS-E-CRYPTO
-4316 CONSTANT _EPS-E-INTERNAL
-4317 CONSTANT _EPS-E-CANCELLED
-4391 CONSTANT _EPS-X-HMAC
-4392 CONSTANT _EPS-X-INTERNAL
-4393 CONSTANT _EPS-X-CANCELLED

\ An opaque credential operation may arm one exact cancellation-generation
\ cell while it invokes the raw signer.  Raw qualification calls leave the
\ address zero.  The signer samples only after a complete four-trial batch,
\ so cancellation cannot truncate a trial, publish partial arithmetic, or
\ become an attempt limit.  Cleanup always disarms the borrowed cell.
VARIABLE _EPS-CANCEL-A
VARIABLE _EPS-CANCEL-GENERATION
0 _EPS-CANCEL-A ! 0 _EPS-CANCEL-GENERATION !

: _EPS-CANCELLED? ( -- flag )
    _EPS-CANCEL-A @ ?DUP IF
        @ _EPS-CANCEL-GENERATION @ =
    ELSE
        FALSE
    THEN ;

: _EPS-CANCEL-DISARM ( -- )
    0 _EPS-CANCEL-A ! 0 _EPS-CANCEL-GENERATION ! ;

: _EPS-WORK-WIPE ( -- )
    _ECDSA-P256-SIGN-WORK /ECDSA-P256-SIGN-WORK 0 FILL ;

: _EPS-SETUP ( -- )
    \ Preserve the already-qualified call metadata across the exact wipe.
    _EPS-KEY @ _EPS-HASH @ _EPS-OUT @ _EPS-CAP @
    _EPS-WORK-WIPE
    _EPS-CAP ! _EPS-OUT ! _EPS-HASH ! _EPS-KEY !
    1 _EPS-ONE C! ;

: _EPS-RANGES-OVERLAP? ( a a-u b b-u -- flag )
    _EPS-OV-B-U ! _EPS-OV-B ! _EPS-OV-A-U ! _EPS-OV-A !
    _EPS-OV-A @ _EPS-OV-B @ _EPS-OV-B-U @ + U<
    _EPS-OV-B @ _EPS-OV-A @ _EPS-OV-A-U @ + U< AND ;

: _EPS-INTERNAL-ALIAS? ( a a-u -- flag )
    2DUP _ECDSA-P256-SIGN-WORK /ECDSA-P256-SIGN-WORK
    _EPS-RANGES-OVERLAP? IF 2DROP TRUE EXIT THEN
    2DUP _P256-SECRET-WORK /P256-SECRET-WORK
    _EPS-RANGES-OVERLAP? IF 2DROP TRUE EXIT THEN
    2DUP TLS-OWNER-CORE
    TLS-OWNER-DEPTH 1 CELLS + TLS-OWNER-CORE -
    _EPS-RANGES-OVERLAP? IF 2DROP TRUE EXIT THEN
    2DUP P256-GX _EC-ONE 32 + P256-GX -
    _EPS-RANGES-OVERLAP? IF 2DROP TRUE EXIT THEN
    2DUP _P256-N-INV 32
    _EPS-RANGES-OVERLAP? IF 2DROP TRUE EXIT THEN
    2DUP HMAC256-IPAD
    _HMAC256-MSG-LEN 1 CELLS + HMAC256-IPAD -
    _EPS-RANGES-OVERLAP? IF 2DROP TRUE EXIT THEN
    2DUP _EPS-CANCEL-A
    _EPS-CANCEL-GENERATION 1 CELLS + _EPS-CANCEL-A -
    _EPS-RANGES-OVERLAP? IF 2DROP TRUE EXIT THEN
    2DROP FALSE ;

: _EPS-ARGS-STATUS ( d-le hash-be out cap -- ior )
    _EPS-CAP ! _EPS-OUT ! _EPS-HASH ! _EPS-KEY !
    _EPS-CAP @ 0< IF _EPS-E-RANGE EXIT THEN
    _EPS-KEY @ 32 CALLER-SPAN-STATUS IF _EPS-E-RANGE EXIT THEN
    _EPS-HASH @ 32 CALLER-SPAN-STATUS IF _EPS-E-RANGE EXIT THEN
    TLS-E-OK ;

: _EPS-INPUT-ALIAS? ( -- flag )
    _EPS-KEY @ 32 _EPS-INTERNAL-ALIAS?
    _EPS-HASH @ 32 _EPS-INTERNAL-ALIAS? OR ;

: _EPS-OUTPUT-STATUS ( -- ior )
    _EPS-CAP @ _EPS-DER-LEN @ < IF _EPS-E-CAPACITY EXIT THEN
    _EPS-OUT @ _EPS-DER-LEN @ CALLER-SPAN-STATUS IF
        _EPS-E-RANGE EXIT
    THEN
    _EPS-OUT @ _EPS-DER-LEN @ _EPS-INTERNAL-ALIAS? IF
        _EPS-E-ALIAS EXIT
    THEN
    _EPS-OUT @ _EPS-DER-LEN @ _EPS-KEY @ 32
    _EPS-RANGES-OVERLAP? IF _EPS-E-ALIAS EXIT THEN
    _EPS-OUT @ _EPS-DER-LEN @ _EPS-HASH @ 32
    _EPS-RANGES-OVERLAP? IF _EPS-E-ALIAS EXIT THEN
    TLS-E-OK ;

\ Validate d with a fixed 32-byte LE scan and select d or the safe dummy one
\ arithmetically.  The invalid-key path completes the whole signing body but
\ cannot publish its dummy signature.
: _EPS-PRIVATE-SELECT ( -- )
    0 _EPS-BORROW ! 0 _EPS-ACC !
    32 0 DO
        _EPS-KEY @ I + C@ DUP _EPS-ACC @ OR _EPS-ACC !
        P256-N I + C@ - _EPS-BORROW @ -
        63 RSHIFT 1 AND _EPS-BORROW !
    LOOP
    _EPS-ACC @ 0<> _EPS-BORROW @ AND
    DUP _EPS-KEY-VALID ! 0 SWAP - _EPS-MASK !
    32 0 DO
        _EPS-KEY @ I + C@ _EPS-MASK @ AND
        _EPS-ONE I + C@ _EPS-MASK @ INVERT AND OR
        _EPS-D I + C!
    LOOP ;

: _EPS-HASH-REDUCE ( -- )
    \ SHA-256 is big-endian; the Field engine is little-endian.  Since a
    \ 256-bit digest is below 2n, ordinary custom reduction is one fixed call.
    32 0 DO
        _EPS-HASH @ I + C@ _EPS-H1 31 I - + C!
    LOOP
    ECDSA-MOD-N-INIT
    _EPS-H1 _EPS-ZERO _EPS-H1 FADD ;

: _EPS-PREPROCESS ( -- )
    _EPS-PRIVATE-SELECT
    _EPS-HASH-REDUCE ;

: _EPS-HMAC-INTO ( key msg msg-u out -- )
    HMAC-SHA256 DUP IF
        _EPS-HMAC-IOR ! _EPS-X-HMAC THROW
    THEN DROP ;

: _EPS-RFC-MSG97 ( octet -- )
    _EPS-PHASE !
    _EPS-V _EPS-MSG 32 MOVE
    _EPS-PHASE @ _EPS-MSG 32 + C!
    32 0 DO
        _EPS-D I + C@ _EPS-MSG 64 I - + C!
        _EPS-H1 I + C@ _EPS-MSG 96 I - + C!
    LOOP ;

: _EPS-RFC-INIT ( -- )
    _EPS-K 32 0 FILL
    _EPS-V 32 1 FILL
    0 _EPS-RFC-MSG97
    _EPS-K 32 _EPS-MSG 97 _EPS-HOUT _EPS-HMAC-INTO
    _EPS-HOUT _EPS-K 32 MOVE
    _EPS-K 32 _EPS-V 32 _EPS-HOUT _EPS-HMAC-INTO
    _EPS-HOUT _EPS-V 32 MOVE
    1 _EPS-RFC-MSG97
    _EPS-K 32 _EPS-MSG 97 _EPS-HOUT _EPS-HMAC-INTO
    _EPS-HOUT _EPS-K 32 MOVE
    _EPS-K 32 _EPS-V 32 _EPS-HOUT _EPS-HMAC-INTO
    _EPS-HOUT _EPS-V 32 MOVE ;

: _EPS-RFC-CANDIDATE ( -- )
    _EPS-K 32 _EPS-V 32 _EPS-HOUT _EPS-HMAC-INTO
    _EPS-HOUT _EPS-V 32 MOVE ;

: _EPS-RFC-REJECT ( -- )
    _EPS-V _EPS-MSG 32 MOVE
    0 _EPS-MSG 32 + C!
    _EPS-K 32 _EPS-MSG 33 _EPS-HOUT _EPS-HMAC-INTO
    _EPS-HOUT _EPS-K 32 MOVE
    _EPS-K 32 _EPS-V 32 _EPS-HOUT _EPS-HMAC-INTO
    _EPS-HOUT _EPS-V 32 MOVE ;

\ Interpret the RFC candidate as BE, qualify it against n with a fixed scan,
\ and select it or dummy one into the LE scalar consumed by P-256.
: _EPS-CANDIDATE-SELECT ( -- )
    0 _EPS-BORROW ! 0 _EPS-ACC !
    32 0 DO
        _EPS-V 31 I - + C@ DUP _EPS-X I + C!
        DUP _EPS-ACC @ OR _EPS-ACC !
        P256-N I + C@ - _EPS-BORROW @ -
        63 RSHIFT 1 AND _EPS-BORROW !
    LOOP
    _EPS-ACC @ 0<> _EPS-BORROW @ AND
    DUP _EPS-CAND-VALID ! 0 SWAP - _EPS-MASK !
    32 0 DO
        _EPS-X I + C@ _EPS-MASK @ AND
        _EPS-ONE I + C@ _EPS-MASK @ INVERT AND OR
        _EPS-NONCE I + C!
    LOOP ;

\ Select the first completely valid r/s pair without a secret-dependent
\ write-enable.  Later valid trials still perform the same arithmetic/copies.
: _EPS-SELECT-RS ( -- )
    _EPS-CAND-VALID @ _EPS-FOUND @ 0= AND
    0 SWAP - _EPS-MASK !
    32 0 DO
        _EPS-RC I + C@ _EPS-MASK @ AND
        _EPS-R I + C@ _EPS-MASK @ INVERT AND OR
        _EPS-R I + C!
        _EPS-SC I + C@ _EPS-MASK @ AND
        _EPS-S I + C@ _EPS-MASK @ INVERT AND OR
        _EPS-S I + C!
    LOOP
    _EPS-CAND-VALID @ _EPS-FOUND @ OR _EPS-FOUND ! ;

: _EPS-SIGN-TRIAL ( -- )
    _EPS-RFC-CANDIDATE
    _EPS-CANDIDATE-SELECT
    _EPS-NONCE _EPS-X _EPS-Y _P256-SECRET-BASE-MUL-CHECKED
    ?DUP IF _EPS-HMAC-IOR ! _EPS-X-INTERNAL THROW THEN
    ECDSA-MOD-N-INIT
    _EPS-X _EPS-ZERO _EPS-RC FADD
    _EPS-RC _EPS-D _EPS-TMP FMUL
    _EPS-H1 _EPS-TMP _EPS-TMP FADD
    _EPS-NONCE _EPS-Y FINV
    _EPS-Y _EPS-TMP _EPS-SC FMUL
    0 _EPS-ACC !
    32 0 DO _EPS-RC I + C@ _EPS-ACC @ OR _EPS-ACC ! LOOP
    _EPS-CAND-VALID @ _EPS-ACC @ 0<> AND _EPS-CAND-VALID !
    0 _EPS-ACC !
    32 0 DO _EPS-SC I + C@ _EPS-ACC @ OR _EPS-ACC ! LOOP
    _EPS-CAND-VALID @ _EPS-ACC @ 0<> AND _EPS-CAND-VALID !
    _EPS-SELECT-RS ;

\ Unrolled deliberately: the normal batch is four candidate HMACs, three
\ rejection transitions, and four complete signing trials.  Together with
\ initialization this is exactly fourteen HMAC-SHA256 operations.
: _EPS-FOUR-TRIAL-BATCH ( -- )
    0 _EPS-FOUND !
    _EPS-SIGN-TRIAL
    _EPS-RFC-REJECT
    _EPS-SIGN-TRIAL
    _EPS-RFC-REJECT
    _EPS-SIGN-TRIAL
    _EPS-RFC-REJECT
    _EPS-SIGN-TRIAL ;

: _EPS-DER-MEASURE ( src-le -- value-u pad )
    _EPS-DER-SRC ! 32 _EPS-DER-VLEN !
    BEGIN
        _EPS-DER-VLEN @ 1 >
    WHILE
        _EPS-DER-SRC @ _EPS-DER-VLEN @ 1- + C@ 0= IF
            -1 _EPS-DER-VLEN +!
        ELSE
            _EPS-DER-SRC @ _EPS-DER-VLEN @ 1- + C@ 128 AND 0<>
            IF 1 ELSE 0 THEN _EPS-DER-PAD !
            _EPS-DER-VLEN @ _EPS-DER-PAD @ EXIT
        THEN
    REPEAT
    _EPS-DER-SRC @ C@ 128 AND 0<> IF 1 ELSE 0 THEN _EPS-DER-PAD !
    _EPS-DER-VLEN @ _EPS-DER-PAD @ ;

: _EPS-DER-C, ( byte -- )
    _EPS-DER _EPS-DER-POS @ + C!
    1 _EPS-DER-POS +! ;

: _EPS-DER-EMIT-INT ( src-le value-u pad -- )
    _EPS-DER-PAD ! _EPS-DER-VLEN ! _EPS-DER-SRC !
    2 _EPS-DER-C,
    _EPS-DER-VLEN @ _EPS-DER-PAD @ + _EPS-DER-C,
    _EPS-DER-PAD @ IF 0 _EPS-DER-C, THEN
    _EPS-DER-VLEN @ 0 DO
        _EPS-DER-SRC @ _EPS-DER-VLEN @ 1- I - + C@
        _EPS-DER-C,
    LOOP ;

: _EPS-BUILD-DER ( -- )
    _EPS-R _EPS-DER-MEASURE _EPS-R-PAD ! _EPS-R-LEN !
    _EPS-S _EPS-DER-MEASURE _EPS-S-PAD ! _EPS-S-LEN !
    6 _EPS-R-LEN @ + _EPS-R-PAD @ +
      _EPS-S-LEN @ + _EPS-S-PAD @ + _EPS-DER-LEN !
    0 _EPS-DER-POS !
    48 _EPS-DER-C,
    _EPS-DER-LEN @ 2 - _EPS-DER-C,
    _EPS-R _EPS-R-LEN @ _EPS-R-PAD @ _EPS-DER-EMIT-INT
    _EPS-S _EPS-S-LEN @ _EPS-S-PAD @ _EPS-DER-EMIT-INT ;

: _EPS-PRIVATE-CORE ( -- )
    _EPS-PREPROCESS
    _EPS-RFC-INIT
    BEGIN
        _EPS-FOUR-TRIAL-BATCH
        \ Cancellation is observed only after all four real trials.  Check
        \ before accepting a found pair so a request already present at this
        \ boundary suppresses ordinary first-batch publication.  The owning
        \ credential layer arbitrates any later request against staged DER.
        _EPS-CANCELLED? IF _EPS-X-CANCELLED THROW THEN
        _EPS-FOUND @ 0=
    WHILE
        \ Candidate four needs the same RFC rejection transition before the
        \ next batch.  There is intentionally no total batch-count cap.
        _EPS-RFC-REJECT
    REPEAT ;

: _EPS-BODY ( -- der-u ior )
    _EPS-SETUP
    _EPS-PRIVATE-CORE
    _EPS-BUILD-DER
    _EPS-KEY-VALID @ 0= IF 0 _EPS-E-KEY EXIT THEN
    _EPS-OUTPUT-STATUS DUP IF 0 SWAP EXIT THEN DROP
    _EPS-DER _EPS-OUT @ _EPS-DER-LEN @ MOVE
    _EPS-DER-LEN @ TLS-E-OK ;

: _EPS-FIELD-CLEAR ( -- )
    \ Clear the custom-n inversion base/accumulator, ACC, and both persistent
    \ raw-multiply previous halves.  The custom modulus and exponent are
    \ public; leave the architectural selector back on P-256 afterward.
    _EPS-ZERO 32 0 FILL
    ECDSA-MOD-N-INIT
    _EPS-ZERO _EPS-X FINV
    _EPS-ZERO _EPS-ZERO _EPS-X _EPS-Y FMUL-RAW
    PRIME-P256 ;

: _EPS-CLEANUP ( -- )
    \ This also covers a throw while the nested P-256 lane is live.
    _EPS-CANCEL-DISARM
    _P256S-CLEANUP
    _EPS-FIELD-CLEAR
    _EPS-WORK-WIPE ;

: _EPS-FINISH ( der-u ior -- der-u ior )
    >R >R _EPS-CLEANUP TLS-OWNER-RELEASE R> R> ;

: _EPS-UNWIND ( throw -- )
    >R _EPS-CLEANUP TLS-OWNER-RELEASE R> THROW ;

: _ECDSA-P256-SHA256-SIGN-CHECKED ( d-le hash-be der-a der-cap -- der-u ior )
    TLS-OWNER-TRY IF 2DROP 2DROP 0 TLS-E-BUSY EXIT THEN
    _EPS-ARGS-STATUS DUP IF 0 SWAP _EPS-FINISH EXIT THEN DROP
    _EPS-INPUT-ALIAS? IF 0 _EPS-E-ALIAS _EPS-FINISH EXIT THEN
    ['] _EPS-BODY CATCH
    DUP IF
        DUP _EPS-X-HMAC = IF
            DROP 0 _EPS-E-CRYPTO _EPS-FINISH EXIT
        THEN
        DUP _EPS-X-INTERNAL = IF
            DROP 0 _EPS-E-INTERNAL _EPS-FINISH EXIT
        THEN
        DUP _EPS-X-CANCELLED = IF
            DROP 0 _EPS-E-CANCELLED _EPS-FINISH EXIT
        THEN
        _EPS-UNWIND
    THEN DROP
    _EPS-FINISH ;

\ =====================================================================
\  §16.7c.1  Lower-owned TLS server credentials
\ =====================================================================
\
\ Credentials live in a caller-sized pool established once by a core-0
\ control-plane operation.  Pool capacity is not derived from connection
\ count and has no compile-time product maximum.  The public identity is two
\ cells `(slot+1, generation)`: no pointer is exposed, generation zero is
\ invalid, and a slot is permanently retired rather than wrapping its
\ generation.  This is an accidental-exposure boundary inside KDOS, not an
\ HSM or a protection claim against privileged local memory inspection.
\
\ Provisioning accepts a leaf-first concatenation of self-delimiting DER
\ Certificate values and one 32-byte little-endian P-256 scalar.  It never
\ stores TLS CertificateEntry framing or connection-dependent extensions.
\ The complete chain is copied into one exact allocation.  Every entry must
\ have the exact shallow X.509 Certificate envelope; only the leaf is deeply
\ parsed, and its public key must exactly equal the fixed-schedule `dG` result
\ before the record is published.  DER size and entry count have no private
\ policy cap: the sum of DER bytes plus the five bytes of empty-extension TLS
\ framing per entry must fit the protocol's uint24 Certificate-list bound.

184 CONSTANT /TLS-CREDENTIAL

0   CONSTANT TC.STATE
8   CONSTANT TC.GENERATION
16  CONSTANT TC.REFS
24  CONSTANT TC.NEXT-SIGN
32  CONSTANT TC.ACTIVE-SIGN
40  CONSTANT TC.CANCEL-SIGN
48  CONSTANT TC.CHAIN-A
56  CONSTANT TC.CHAIN-U
64  CONSTANT TC.CERT-COUNT
72  CONSTANT TC.SCHEME
80  CONSTANT TC.PRIVATE
112 CONSTANT TC.PUBLIC

0 CONSTANT TCS-FREE
1 CONSTANT TCS-ACTIVE
2 CONSTANT TCS-RETIRED

1027 CONSTANT TLS-SIG-ECDSA-SECP256R1-SHA256
0xFFFFFB CONSTANT TLS-CREDENTIAL-WIRE-LIST-MAX

0     CONSTANT TLS-CREDENTIAL-OK
-4320 CONSTANT TLS-CREDENTIAL-E-STATE
-4321 CONSTANT TLS-CREDENTIAL-E-RANGE
-4322 CONSTANT TLS-CREDENTIAL-E-ALLOC
-4323 CONSTANT TLS-CREDENTIAL-E-CAPACITY
-4324 CONSTANT TLS-CREDENTIAL-E-STALE
-4325 CONSTANT TLS-CREDENTIAL-E-CERT
-4326 CONSTANT TLS-CREDENTIAL-E-PROFILE
-4327 CONSTANT TLS-CREDENTIAL-E-KEY
-4328 CONSTANT TLS-CREDENTIAL-E-MISMATCH
-4329 CONSTANT TLS-CREDENTIAL-E-BUSY
-4330 CONSTANT TLS-CREDENTIAL-E-ALIAS
-4331 CONSTANT TLS-CREDENTIAL-E-CRYPTO
-4332 CONSTANT TLS-CREDENTIAL-E-CANCELLED
-4333 CONSTANT TLS-CREDENTIAL-E-NO-ACTIVE
-4334 CONSTANT TLS-CREDENTIAL-E-RETIRED

11 CONSTANT TLS-CREDENTIAL-LOCK

VARIABLE TLS-CREDENTIALS       0 TLS-CREDENTIALS !
VARIABLE TLS-CREDENTIAL-CAPACITY 0 TLS-CREDENTIAL-CAPACITY !
VARIABLE TLS-CREDENTIAL-ACTIVE 0 TLS-CREDENTIAL-ACTIVE !
VARIABLE TLS-CREDENTIAL-POOL-ALLOCATED 0 TLS-CREDENTIAL-POOL-ALLOCATED !
VARIABLE _TC-LOCK-OWNER-CORE -1 _TC-LOCK-OWNER-CORE !
VARIABLE _TC-LOCK-OWNER-TASK -1 _TC-LOCK-OWNER-TASK !

CREATE _TC-LEAF /X509-CERT ALLOT
CREATE _TC-DER-STAGE 72 ALLOT
CREATE _TC-PUBLIC-STAGE 65 ALLOT
CREATE _TC-X 32 ALLOT
CREATE _TC-Y 32 ALLOT
CREATE _TC-PRIVATE-STAGE 32 ALLOT

VARIABLE _TC-POOL-BYTES
VARIABLE _TC-SLOT
VARIABLE _TC-GENERATION
VARIABLE _TC-INDEX
VARIABLE _TC-I
VARIABLE _TC-COUNT
VARIABLE _TC-POS
VARIABLE _TC-END
VARIABLE _TC-CERT-U
VARIABLE _TC-CERT-END
VARIABLE _TC-INNER-POS
VARIABLE _TC-WIRE-U
VARIABLE _TC-CHAIN-A
VARIABLE _TC-CHAIN-LEN
VARIABLE _TC-PRIVATE-A
VARIABLE _TC-COPY-A
VARIABLE _TC-H1
VARIABLE _TC-H2
VARIABLE _TC-HASH
VARIABLE _TC-OUT
VARIABLE _TC-CAP
VARIABLE _TC-WRITTEN
VARIABLE _TC-IOR
VARIABLE _TC-OP-GEN
VARIABLE _TC-PUB-OUT
VARIABLE _TC-SCHEME-OUT
VARIABLE _TC-CHAIN-OUT
VARIABLE _TC-PIN-CHAIN-A
VARIABLE _TC-PIN-CHAIN-U
VARIABLE _TC-PIN-COUNT
VARIABLE _TC-PIN-SCHEME
CREATE _TC-STATIC-END

: _TC@ ( index -- record )
    /TLS-CREDENTIAL * TLS-CREDENTIALS @ + ;

: _TC-LOCK-OWNER? ( -- flag )
    COREID _TC-LOCK-OWNER-CORE @ =
    TASK-ID _TC-LOCK-OWNER-TASK @ = AND ;

: _TC-LOCK-TRY ( -- ior )
    \ Hardware spinlocks are depthless and reentrant by physical core.  The
    \ software owner prevents another task on that core from appearing to
    \ acquire and later releasing the real owner's lock.
    _TC-LOCK-OWNER-CORE @ -1 <> IF TLS-CREDENTIAL-E-BUSY EXIT THEN
    TLS-CREDENTIAL-LOCK SPIN@ IF TLS-CREDENTIAL-E-BUSY EXIT THEN
    \ Publish core last; it is the validity field for the owner pair.
    TASK-ID _TC-LOCK-OWNER-TASK !
    COREID _TC-LOCK-OWNER-CORE !
    TLS-CREDENTIAL-OK ;

: _TC-LOCK ( -- )
    BEGIN _TC-LOCK-TRY DUP WHILE DROP YIELD? REPEAT DROP ;

: _TC-UNLOCK ( -- )
    _TC-LOCK-OWNER? 0= IF EXIT THEN
    -1 _TC-LOCK-OWNER-TASK !
    -1 _TC-LOCK-OWNER-CORE !
    TLS-CREDENTIAL-LOCK SPIN! ;

: _TC-META-WIPE ( -- )
    _TC-LEAF /X509-CERT 0 FILL
    _TC-DER-STAGE 72 0 FILL
    _TC-PUBLIC-STAGE 65 0 FILL
    _TC-X 32 0 FILL
    _TC-Y 32 0 FILL
    _TC-PRIVATE-STAGE 32 0 FILL
    0 _TC-POOL-BYTES ! 0 _TC-SLOT ! 0 _TC-GENERATION ! 0 _TC-INDEX !
    0 _TC-I ! 0 _TC-COUNT ! 0 _TC-POS ! 0 _TC-END !
    0 _TC-CERT-U ! 0 _TC-CERT-END ! 0 _TC-INNER-POS ! 0 _TC-WIRE-U !
    0 _TC-CHAIN-A ! 0 _TC-CHAIN-LEN !
    0 _TC-PRIVATE-A ! 0 _TC-COPY-A ! 0 _TC-H1 ! 0 _TC-H2 !
    0 _TC-HASH ! 0 _TC-OUT ! 0 _TC-CAP ! 0 _TC-WRITTEN !
    0 _TC-IOR ! 0 _TC-OP-GEN ! 0 _TC-PUB-OUT ! 0 _TC-SCHEME-OUT !
    0 _TC-CHAIN-OUT !
    0 _TC-PIN-CHAIN-A ! 0 _TC-PIN-CHAIN-U ! 0 _TC-PIN-COUNT !
    0 _TC-PIN-SCHEME ! ;

: _TC-ALLOCATION-U ( allocation-a -- allocated-payload-u )
    DUP MEM-SIZE >= IF
        8 - @ _XMEM-NORMALIZE-SIZE 8 -
    ELSE
        /ALLOC-HDR - 8 + @
    THEN ;

: _TC-ALLOCATION-SPAN ( allocation-a -- owner-a owner-u )
    DUP MEM-SIZE >= IF
        DUP _TC-ALLOCATION-U 8 + SWAP 8 - SWAP
    ELSE
        DUP _TC-ALLOCATION-U /ALLOC-HDR +
        SWAP /ALLOC-HDR - SWAP
    THEN ;

: _TC-COPY-FREE ( -- )
    _TC-COPY-A @ ?DUP IF
        DUP DUP _TC-ALLOCATION-U 0 FILL FREE
        0 _TC-COPY-A !
    THEN ;

: _TC-STAGE-WIPE ( -- )
    _TC-LEAF /X509-CERT 0 FILL
    _TC-DER-STAGE 72 0 FILL
    _TC-PUBLIC-STAGE 65 0 FILL
    _TC-X 32 0 FILL
    _TC-Y 32 0 FILL
    _TC-PRIVATE-STAGE 32 0 FILL ;

: _TC-ARGS-SPAN ( addr len -- ior )
    CALLER-SPAN-STATUS IF TLS-CREDENTIAL-E-RANGE ELSE 0 THEN ;

: _TC-RANGES-OVERLAP? ( a a-u b b-u -- flag )
    \ This stack-only form cannot corrupt an argument that happens to point
    \ at the generic TLS overlap scratch.  All credential caller spans have
    \ already passed CALLER-SPAN-STATUS before reaching this predicate.
    2DUP + 4 PICK SWAP U<
    4 PICK 4 PICK + 3 PICK SWAP U< AND
    NIP NIP NIP NIP ;

: _TC-LOWER-ALIAS? ( addr len -- flag )
    \ Reproduce the raw signer's complete owned envelope with the pure
    \ credential overlap predicate.  Calling _EPS-INTERNAL-ALIAS? here would
    \ write its comparison scratch after the signer had already scrubbed it.
    2DUP _ECDSA-P256-SIGN-WORK /ECDSA-P256-SIGN-WORK
    _TC-RANGES-OVERLAP? IF 2DROP TRUE EXIT THEN
    2DUP _P256-SECRET-WORK /P256-SECRET-WORK
    _TC-RANGES-OVERLAP? IF 2DROP TRUE EXIT THEN
    2DUP TLS-OWNER-CORE
    TLS-OWNER-DEPTH 1 CELLS + TLS-OWNER-CORE -
    _TC-RANGES-OVERLAP? IF 2DROP TRUE EXIT THEN
    2DUP P256-GX _EC-ONE 32 + P256-GX -
    _TC-RANGES-OVERLAP? IF 2DROP TRUE EXIT THEN
    2DUP _P256-N-INV 32
    _TC-RANGES-OVERLAP? IF 2DROP TRUE EXIT THEN
    2DUP HMAC256-IPAD
    _HMAC256-MSG-LEN 1 CELLS + HMAC256-IPAD -
    _TC-RANGES-OVERLAP? IF 2DROP TRUE EXIT THEN
    2DUP _EPS-CANCEL-A
    _EPS-CANCEL-GENERATION 1 CELLS + _EPS-CANCEL-A -
    _TC-RANGES-OVERLAP? IF 2DROP TRUE EXIT THEN
    2DROP FALSE ;

: _TC-OWNED-ALIAS? ( addr len -- flag )
    DUP 0= IF 2DROP FALSE EXIT THEN
    \ Compose the raw signer's complete lower-owned envelope first.  It
    \ includes the TLS owner cells, P-256/ECDSA/HMAC lanes, and the exact
    \ cancellation-hook span; credential staging must not bypass it.
    2DUP _TC-LOWER-ALIAS? IF 2DROP TRUE EXIT THEN
    \ _TLS-RANGES-OVERLAP? writes these four scratch cells, so credential
    \ admission must reject their span using the non-mutating predicate.
    2DUP _TRO-A _TRO-B-U 1 CELLS + _TRO-A -
    _TC-RANGES-OVERLAP? IF 2DROP TRUE EXIT THEN
    2DUP
    TLS-CREDENTIALS _TC-STATIC-END TLS-CREDENTIALS -
    _TC-RANGES-OVERLAP? IF 2DROP TRUE EXIT THEN
    2DUP
    TLS-CREDENTIALS @ TLS-CREDENTIAL-POOL-ALLOCATED @
    _TC-RANGES-OVERLAP? IF 2DROP TRUE EXIT THEN
    TLS-CREDENTIAL-CAPACITY @ 0 DO
        I _TC@ DUP TC.STATE + @ TCS-ACTIVE = IF
            TC.CHAIN-A + @ _TC-ALLOCATION-SPAN
            2OVER 2SWAP
            _TC-RANGES-OVERLAP? IF
                2DROP TRUE UNLOOP EXIT
            THEN
        ELSE
            DROP
        THEN
    LOOP
    2DROP FALSE ;

: _TC-HANDLE-RESOLVE ( slot+1 generation -- record ior )
    _TC-GENERATION !
    DUP 1 < OVER TLS-CREDENTIAL-CAPACITY @ > OR IF
        DROP 0 TLS-CREDENTIAL-E-STALE EXIT
    THEN
    1- _TC@ DUP _TC-SLOT !
    DUP TC.STATE + @ TCS-ACTIVE <>
    OVER TC.GENERATION + @ _TC-GENERATION @ <> OR IF
        DROP 0 TLS-CREDENTIAL-E-STALE EXIT
    THEN
    0 ;

\ Cancellation cannot use the shared credential metadata: it deliberately
\ runs on another core while the signer owns lock 10 and those cells.  This
\ resolver therefore uses only its data stack plus one saved generation.
: _TC-CANCEL-RESOLVE ( slot+1 generation -- record ior )
    >R
    DUP 1 < OVER TLS-CREDENTIAL-CAPACITY @ > OR IF
        DROP R> DROP 0 TLS-CREDENTIAL-E-STALE EXIT
    THEN
    1- _TC@ DUP TC.STATE + @ TCS-ACTIVE <>
    OVER TC.GENERATION + @ R@ <> OR IF
        DROP R> DROP 0 TLS-CREDENTIAL-E-STALE EXIT
    THEN
    R> DROP 0 ;

: _TC-NEXT-GENERATION ( record -- generation ior )
    TC.GENERATION + @ DUP 0= IF DROP 1 0 EXIT THEN
    DUP 1+ DUP 0= IF
        2DROP 0 TLS-CREDENTIAL-E-RETIRED EXIT
    THEN
    NIP 0 ;

: _TC-FIND-FREE ( -- ior )
    TLS-CREDENTIAL-CAPACITY @ 0 DO
        I _TC@ DUP TC.STATE + @ TCS-FREE = IF
            DUP _TC-SLOT !
            DUP _TC-NEXT-GENERATION DUP 0= IF
                DROP _TC-GENERATION ! DROP
                I _TC-INDEX ! 0 UNLOOP EXIT
            THEN
            \ A generation that cannot advance retires this slot.  Continue
            \ the same search so another caller-provided slot can be used.
            DROP DROP TCS-RETIRED SWAP TC.STATE + !
        ELSE
            DROP
        THEN
    LOOP
    TLS-CREDENTIAL-E-CAPACITY ;

: _TC-PROVISION-ARGS ( chain-a chain-u private-a -- ior )
    _TC-PRIVATE-A ! _TC-CHAIN-LEN ! _TC-CHAIN-A !
    _TC-CHAIN-LEN @ DUP 1 < SWAP TLS-CREDENTIAL-WIRE-LIST-MAX > OR IF
        TLS-CREDENTIAL-E-RANGE EXIT
    THEN
    _TC-CHAIN-A @ _TC-CHAIN-LEN @ _TC-ARGS-SPAN IF
        TLS-CREDENTIAL-E-RANGE EXIT
    THEN
    _TC-PRIVATE-A @ 32 _TC-ARGS-SPAN IF
        TLS-CREDENTIAL-E-RANGE EXIT
    THEN
    _TC-CHAIN-A @ _TC-CHAIN-LEN @ _TC-OWNED-ALIAS? IF
        TLS-CREDENTIAL-E-ALIAS EXIT
    THEN
    _TC-PRIVATE-A @ 32 _TC-OWNED-ALIAS? IF
        TLS-CREDENTIAL-E-ALIAS EXIT
    THEN
    _TC-CHAIN-A @ _TC-CHAIN-LEN @ _TC-PRIVATE-A @ 32
    _TC-RANGES-OVERLAP? IF TLS-CREDENTIAL-E-ALIAS EXIT THEN
    _TC-PRIVATE-A @ _TC-PRIVATE-STAGE 32 MOVE
    0 ;

\ Validate one exact shallow X.509 Certificate envelope.  This deliberately
\ does not interpret an intermediate's TBS fields or algorithms: it proves
\ the outer SEQUENCE contains exactly a TBS SEQUENCE, AlgorithmIdentifier
\ SEQUENCE, and a nonempty byte-aligned signature BIT STRING.
: _TC-CERT-ENVELOPE ( cert-a cert-end -- ior )
    _TC-CERT-END ! _TC-INNER-POS !
    _TC-INNER-POS @ _TC-CERT-END @ DER-READ IF
        TLS-CREDENTIAL-E-CERT EXIT
    THEN
    _DB-TAG @ 48 <> IF TLS-CREDENTIAL-E-CERT EXIT THEN
    _DB-VAL @ _TC-INNER-POS !
    _DB-NEXT @ _TC-CERT-END @ <> IF TLS-CREDENTIAL-E-CERT EXIT THEN
    _TC-INNER-POS @ _TC-CERT-END @ DER-READ IF
        TLS-CREDENTIAL-E-CERT EXIT
    THEN
    _DB-TAG @ 48 <> IF TLS-CREDENTIAL-E-CERT EXIT THEN
    _DB-NEXT @ _TC-INNER-POS !
    _TC-INNER-POS @ _TC-CERT-END @ DER-READ IF
        TLS-CREDENTIAL-E-CERT EXIT
    THEN
    _DB-TAG @ 48 <> IF TLS-CREDENTIAL-E-CERT EXIT THEN
    _DB-NEXT @ _TC-INNER-POS !
    _TC-INNER-POS @ _TC-CERT-END @ DER-READ IF
        TLS-CREDENTIAL-E-CERT EXIT
    THEN
    _DB-TAG @ 3 <> _DB-LEN @ 2 < OR IF TLS-CREDENTIAL-E-CERT EXIT THEN
    _DB-VAL @ C@ IF TLS-CREDENTIAL-E-CERT EXIT THEN
    _DB-NEXT @ _TC-CERT-END @ <> IF TLS-CREDENTIAL-E-CERT EXIT THEN
    0 ;

\ Validate the copied leaf-first concatenated DER chain with no entry-count
\ limit.  Only the leaf is deeply parsed.  The running wire size reserves the
\ exact uint24 length and empty uint16 extensions each CertificateEntry will
\ acquire when the server handshake streams it.
: _TC-CHAIN-VALIDATE ( -- ior )
    _TC-COPY-A @ _TC-POS !
    _TC-COPY-A @ _TC-CHAIN-LEN @ + _TC-END !
    0 _TC-COUNT !
    0 _TC-WIRE-U !
    BEGIN _TC-POS @ _TC-END @ < WHILE
        _TC-POS @ _TC-END @ DER-READ IF TLS-CREDENTIAL-E-CERT EXIT THEN
        _DB-TAG @ 48 <> IF TLS-CREDENTIAL-E-CERT EXIT THEN
        _DB-NEXT @ DUP _TC-CERT-END !
        _TC-POS @ - _TC-CERT-U !
        _TC-POS @ _TC-CERT-END @ _TC-CERT-ENVELOPE DUP IF EXIT THEN DROP
        _TC-CERT-U @ TLS-CREDENTIAL-WIRE-LIST-MAX 5 - > IF
            TLS-CREDENTIAL-E-RANGE EXIT
        THEN
        TLS-CREDENTIAL-WIRE-LIST-MAX _TC-WIRE-U @ -
        _TC-CERT-U @ 5 + < IF TLS-CREDENTIAL-E-RANGE EXIT THEN
        _TC-CERT-U @ 5 + _TC-WIRE-U +!
        _TC-COUNT @ 0= IF
            _TC-POS @ _TC-CERT-U @ _TC-LEAF X509-DESC-PARSE DUP IF
                DUP X509-PARSE-UNSUPPORTED = IF
                    DROP TLS-CREDENTIAL-E-PROFILE EXIT
                THEN
                DROP TLS-CREDENTIAL-E-CERT EXIT
            THEN DROP
            _TC-LEAF XC.PUB-ALGO + @ X509-KEY-P256 <>
            _TC-LEAF XC.PUB-U + @ 65 <> OR
            _TC-LEAF XC.PUB-A + @ C@ 4 <> OR IF
                TLS-CREDENTIAL-E-PROFILE EXIT
            THEN
            _TC-LEAF XC.FLAGS + @ DUP XCF-CA AND IF
                DROP TLS-CREDENTIAL-E-PROFILE EXIT
            THEN
            DUP XCF-KU-SEEN AND IF
                _TC-LEAF XC.KEY-USAGE + @ 128 AND 0= IF
                    DROP TLS-CREDENTIAL-E-PROFILE EXIT
                THEN
            THEN
            XCF-EKU-SEEN AND IF
                _TC-LEAF XC.EKU + @ XEKU-SERVER-AUTH XEKU-ANY OR
                AND 0= IF TLS-CREDENTIAL-E-PROFILE EXIT THEN
            THEN
            _TC-LEAF XC.PUB-A + @ _TC-PUBLIC-STAGE 65 MOVE
        THEN
        _TC-CERT-END @ _TC-POS !
        1 _TC-COUNT +!
    REPEAT
    _TC-POS @ _TC-END @ <> _TC-COUNT @ 0= OR IF
        TLS-CREDENTIAL-E-CERT EXIT
    THEN
    0 ;

: _TC-DERIVE-PUBLIC ( -- ior )
    _TC-PRIVATE-STAGE _TC-X _TC-Y _P256-SECRET-BASE-MUL-CHECKED
    DUP _P256S-E-SCALAR = IF DROP TLS-CREDENTIAL-E-KEY EXIT THEN
    DUP TLS-E-BUSY = IF DROP TLS-CREDENTIAL-E-BUSY EXIT THEN
    DUP IF DROP TLS-CREDENTIAL-E-CRYPTO EXIT THEN DROP
    4 _TC-PUBLIC-STAGE C@ <> IF TLS-CREDENTIAL-E-MISMATCH EXIT THEN
    32 0 DO
        _TC-X 31 I - + C@ _TC-PUBLIC-STAGE 1+ I + C@ <> IF
            TLS-CREDENTIAL-E-MISMATCH UNLOOP EXIT
        THEN
        _TC-Y 31 I - + C@ _TC-PUBLIC-STAGE 33 + I + C@ <> IF
            TLS-CREDENTIAL-E-MISMATCH UNLOOP EXIT
        THEN
    LOOP
    0 ;

: _TC-PUBLISH-PROVISION ( -- slot+1 generation ior )
    _TC-FIND-FREE DUP IF
        0 0 ROT EXIT
    THEN DROP
    \ Publish state last.  All pointer, key, and generation fields are valid
    \ before another registry reader can resolve this handle.
    _TC-SLOT @ /TLS-CREDENTIAL 0 FILL
    _TC-GENERATION @ _TC-SLOT @ TC.GENERATION + !
    _TC-COPY-A @ _TC-SLOT @ TC.CHAIN-A + !
    _TC-CHAIN-LEN @ _TC-SLOT @ TC.CHAIN-U + !
    _TC-COUNT @ _TC-SLOT @ TC.CERT-COUNT + !
    TLS-SIG-ECDSA-SECP256R1-SHA256 _TC-SLOT @ TC.SCHEME + !
    _TC-PRIVATE-STAGE _TC-SLOT @ TC.PRIVATE + 32 MOVE
    _TC-PUBLIC-STAGE _TC-SLOT @ TC.PUBLIC + 65 MOVE
    TCS-ACTIVE _TC-SLOT @ TC.STATE + !
    1 TLS-CREDENTIAL-ACTIVE +!
    0 _TC-COPY-A !
    _TC-INDEX @ 1+ _TC-GENERATION @ 0 ;

: _TC-PROVISION-UNWIND ( throw -- )
    >R
    _TC-COPY-FREE
    _TC-STAGE-WIPE
    TLS-OWNER-RELEASE
    R> THROW ;

\ TLS-CREDENTIAL-PROVISION
\   ( der-chain-a der-chain-u private-le -- slot+1 generation ior )
\ The caller key is admitted only at this import boundary.  On every failure
\ no slot is published and the copied DER chain is wiped before being freed.
: TLS-CREDENTIAL-PROVISION ( chain-a chain-u private-a -- slot+1 gen ior )
    COREID IF 2DROP DROP 0 0 TLS-CREDENTIAL-E-STATE EXIT THEN
    TLS-OWNER-TRY IF 2DROP DROP 0 0 TLS-CREDENTIAL-E-BUSY EXIT THEN
    TLS-CREDENTIALS @ 0= IF
        2DROP DROP 0 0 TLS-CREDENTIAL-E-STATE _TLS-OWNER-RETURN EXIT
    THEN
    _TC-STAGE-WIPE 0 _TC-COPY-A !
    _TC-PROVISION-ARGS DUP IF
        _TC-STAGE-WIPE
        0 0 ROT _TLS-OWNER-RETURN EXIT
    THEN DROP
    _TC-CHAIN-LEN @ ALLOCATE DUP IF
        2DROP _TC-STAGE-WIPE
        0 0 TLS-CREDENTIAL-E-ALLOC _TLS-OWNER-RETURN EXIT
    THEN DROP _TC-COPY-A !
    _TC-COPY-A @ DUP _TC-ALLOCATION-U 0 FILL
    _TC-CHAIN-A @ _TC-COPY-A @ _TC-CHAIN-LEN @ MOVE
    _TC-CHAIN-VALIDATE DUP IF
        _TC-COPY-FREE _TC-STAGE-WIPE
        0 0 ROT _TLS-OWNER-RETURN EXIT
    THEN DROP
    ['] _TC-DERIVE-PUBLIC CATCH
    DUP IF _TC-PROVISION-UNWIND THEN DROP
    DUP IF
        _TC-COPY-FREE _TC-STAGE-WIPE
        0 0 ROT _TLS-OWNER-RETURN EXIT
    THEN DROP
    _TC-LOCK-TRY DUP IF
        _TC-COPY-FREE _TC-STAGE-WIPE
        0 0 ROT _TLS-OWNER-RETURN EXIT
    THEN DROP
    _TC-PUBLISH-PROVISION
    _TC-UNLOCK
    _TC-IOR ! _TC-GENERATION ! _TC-H1 !
    _TC-IOR @ IF _TC-COPY-FREE THEN
    _TC-STAGE-WIPE
    _TC-H1 @ _TC-GENERATION @ _TC-IOR @
    >R >R >R TLS-OWNER-RELEASE R> R> R> ;

\ TLS-CREDENTIAL-POOL-INIT ( count -- ior )
\   Establish a caller-selected pool once.  The exact record allocation is
\   protected below XMEM-FLOOR before publication; no runtime reset can
\   invalidate live credential records.  The loadable networking module and
\   its dynamic tables already require XMEM in the canonical board geometry,
\   so do not advertise a dictionary fallback that cannot host the module.
\   DER chains are individually reclaimable allocations above the
\   floor and XMEM-RESET is refused while any credential is active.
: TLS-CREDENTIAL-POOL-INIT ( count -- ior )
    COREID IF DROP TLS-CREDENTIAL-E-STATE EXIT THEN
    TLS-OWNER-TRY IF DROP TLS-CREDENTIAL-E-BUSY EXIT THEN
    TLS-CREDENTIALS @ IF DROP TLS-CREDENTIAL-E-STATE _TLS-OWNER-RETURN EXIT THEN
    XMEM? 0= IF DROP TLS-CREDENTIAL-E-ALLOC _TLS-OWNER-RETURN EXIT THEN
    DUP 1 < OVER 0x7FFFFFFFFFFFFFF0 /TLS-CREDENTIAL / > OR IF
        DROP TLS-CREDENTIAL-E-RANGE _TLS-OWNER-RETURN EXIT
    THEN
    DUP /TLS-CREDENTIAL * DUP _TC-POOL-BYTES !
    DUP _XMEM-NORMALIZE-SIZE _TC-I ! XMEM-ALLOT?
    DUP IF
        2DROP DROP TLS-CREDENTIAL-E-ALLOC _TLS-OWNER-RETURN EXIT
    THEN DROP
    DUP _TC-I @ 0 FILL
    TLS-CREDENTIALS !
    TLS-CREDENTIAL-CAPACITY !
    _TC-I @ TLS-CREDENTIAL-POOL-ALLOCATED !
    XMEM-HERE @ XMEM-FLOOR !
    0 TLS-CREDENTIAL-ACTIVE !
    _TC-META-WIPE
    TLS-CREDENTIAL-OK _TLS-OWNER-RETURN ;

\ Return the leaf key and certificate count without exposing owned storage.
\ Exact outputs are optional only as complete pairs: public-a may be zero to
\ query scheme/count, while a nonzero key destination must span 65 bytes.
: TLS-CREDENTIAL-PUBLIC ( slot+1 generation public-a scheme-a -- count ior )
    TLS-OWNER-TRY IF 2DROP 2DROP 0 TLS-CREDENTIAL-E-BUSY EXIT THEN
    _TC-SCHEME-OUT ! _TC-PUB-OUT ! _TC-H2 ! _TC-H1 !
    _TC-H1 @ _TC-H2 @ _TC-HANDLE-RESOLVE DUP IF
        NIP 0 SWAP _TLS-OWNER-RETURN EXIT
    THEN DROP _TC-SLOT !
    _TC-PUB-OUT @ IF
        _TC-PUB-OUT @ 65 _TC-ARGS-SPAN IF
            0 TLS-CREDENTIAL-E-RANGE _TLS-OWNER-RETURN EXIT
        THEN
    THEN
    _TC-SCHEME-OUT @ IF
        _TC-SCHEME-OUT @ 1 CELLS _TC-ARGS-SPAN IF
            0 TLS-CREDENTIAL-E-RANGE _TLS-OWNER-RETURN EXIT
        THEN
    THEN
    _TC-PUB-OUT @ IF
        _TC-PUB-OUT @ 65 _TC-OWNED-ALIAS? IF
            0 TLS-CREDENTIAL-E-ALIAS _TLS-OWNER-RETURN EXIT
        THEN
    THEN
    _TC-SCHEME-OUT @ IF
        _TC-SCHEME-OUT @ 1 CELLS _TC-OWNED-ALIAS? IF
            0 TLS-CREDENTIAL-E-ALIAS _TLS-OWNER-RETURN EXIT
        THEN
    THEN
    _TC-PUB-OUT @ 0<> _TC-SCHEME-OUT @ 0<> AND IF
        _TC-PUB-OUT @ 65 _TC-SCHEME-OUT @ 1 CELLS
        _TC-RANGES-OVERLAP? IF
            0 TLS-CREDENTIAL-E-ALIAS _TLS-OWNER-RETURN EXIT
        THEN
    THEN
    _TC-PUB-OUT @ IF _TC-SLOT @ TC.PUBLIC + _TC-PUB-OUT @ 65 MOVE THEN
    _TC-SCHEME-OUT @ IF
        _TC-SLOT @ TC.SCHEME + @ _TC-SCHEME-OUT @ !
    THEN
    _TC-SLOT @ TC.CERT-COUNT + @ 0 _TLS-OWNER-RETURN ;

\ Copy the exact owned concatenated DER chain into caller storage.  A zero
\ output with zero capacity is a length query; every other insufficient/invalid
\ destination leaves caller memory unchanged.
: TLS-CREDENTIAL-CHAIN ( slot+1 generation out-a out-cap -- u ior )
    TLS-OWNER-TRY IF 2DROP 2DROP 0 TLS-CREDENTIAL-E-BUSY EXIT THEN
    _TC-CAP ! _TC-CHAIN-OUT ! _TC-H2 ! _TC-H1 !
    _TC-H1 @ _TC-H2 @ _TC-HANDLE-RESOLVE DUP IF
        NIP 0 SWAP _TLS-OWNER-RETURN EXIT
    THEN DROP _TC-SLOT !
    _TC-SLOT @ TC.CHAIN-U + @ _TC-CHAIN-LEN !
    _TC-CHAIN-OUT @ 0= _TC-CAP @ 0= AND IF
        _TC-CHAIN-LEN @ 0 _TLS-OWNER-RETURN EXIT
    THEN
    _TC-CAP @ 0< IF
        0 TLS-CREDENTIAL-E-RANGE _TLS-OWNER-RETURN EXIT
    THEN
    _TC-CAP @ _TC-CHAIN-LEN @ < IF
        0 TLS-CREDENTIAL-E-CAPACITY _TLS-OWNER-RETURN EXIT
    THEN
    _TC-CHAIN-OUT @ _TC-CHAIN-LEN @ _TC-ARGS-SPAN IF
        0 TLS-CREDENTIAL-E-RANGE _TLS-OWNER-RETURN EXIT
    THEN
    _TC-CHAIN-OUT @ _TC-CHAIN-LEN @ _TC-OWNED-ALIAS? IF
        0 TLS-CREDENTIAL-E-ALIAS _TLS-OWNER-RETURN EXIT
    THEN
    _TC-SLOT @ TC.CHAIN-A + @ _TC-CHAIN-OUT @ _TC-CHAIN-LEN @ MOVE
    _TC-CHAIN-LEN @ 0 _TLS-OWNER-RETURN ;

: _TC-SIGN-STATUS ( eps-ior -- credential-ior )
    DUP 0= IF EXIT THEN
    DUP _EPS-E-CANCELLED = IF DROP TLS-CREDENTIAL-E-CANCELLED EXIT THEN
    DUP _EPS-E-CAPACITY = IF DROP TLS-CREDENTIAL-E-CAPACITY EXIT THEN
    DUP _EPS-E-RANGE = IF DROP TLS-CREDENTIAL-E-RANGE EXIT THEN
    DUP _EPS-E-ALIAS = IF DROP TLS-CREDENTIAL-E-ALIAS EXIT THEN
    DUP TLS-E-BUSY = IF DROP TLS-CREDENTIAL-E-BUSY EXIT THEN
    DROP TLS-CREDENTIAL-E-CRYPTO ;

: _TC-SIGN-ACTIVATE ( -- ior )
    _TC-LOCK-TRY DUP IF EXIT THEN DROP
    _TC-SLOT @ TC.STATE + @ TCS-ACTIVE <>
    _TC-SLOT @ TC.GENERATION + @ _TC-GENERATION @ <> OR IF
        _TC-UNLOCK TLS-CREDENTIAL-E-STALE EXIT
    THEN
    _TC-SLOT @ TC.ACTIVE-SIGN + @ 0<> IF
        _TC-UNLOCK TLS-CREDENTIAL-E-BUSY EXIT
    THEN
    _TC-SLOT @ TC.REFS + @ 1+ DUP 0= IF
        DROP _TC-UNLOCK TLS-CREDENTIAL-E-CAPACITY EXIT
    THEN
    _TC-I !
    _TC-SLOT @ TC.NEXT-SIGN + @ 1+ DUP 0= IF
        DROP _TC-UNLOCK TLS-CREDENTIAL-E-RETIRED EXIT
    THEN
    DUP _TC-OP-GEN !
    _TC-SLOT @ TC.NEXT-SIGN + !
    _TC-OP-GEN @ _TC-SLOT @ TC.ACTIVE-SIGN + !
    0 _TC-SLOT @ TC.CANCEL-SIGN + !
    _TC-I @ _TC-SLOT @ TC.REFS + !
    _TC-UNLOCK 0 ;

: _TC-SIGN-FINISH ( -- cancelled )
    \ Signing still owns TLS lock 10, so delete/provision cannot invalidate
    \ the record.  Lock 11 arbitrates a late cancellation request against the
    \ staged DER before caller publication.
    _TC-LOCK
    _TC-SLOT @ TC.CANCEL-SIGN + @ _TC-OP-GEN @ =
    >R
    _TC-SLOT @ TC.REFS + DUP @ 1- SWAP !
    0 _TC-SLOT @ TC.ACTIVE-SIGN + !
    0 _TC-SLOT @ TC.CANCEL-SIGN + !
    _TC-UNLOCK R> ;

\ Internal server-flight credential lease.  The locked body also supports the
\ atomic secure-listener transaction, which must retain lock 11 until its NET
\ publication or rollback is complete.
: _TC-PIN-BORROW-LOCKED
    ( slot+1 gen -- chain-a chain-u cert-count scheme ior )
    _TLS-OWNER? 0= _TC-LOCK-OWNER? 0= OR IF
        2DROP 0 0 0 0 TLS-CREDENTIAL-E-BUSY EXIT
    THEN
    _TC-GENERATION ! _TC-H1 !
    _TC-H1 @ _TC-GENERATION @ _TC-HANDLE-RESOLVE DUP IF
        NIP >R 0 0 0 0 R> EXIT
    THEN DROP _TC-SLOT !
    _TC-SLOT @ TC.REFS + @ 1+ DUP 0= IF
        DROP 0 0 0 0 TLS-CREDENTIAL-E-CAPACITY EXIT
    THEN
    _TC-SLOT @ TC.REFS + !
    _TC-SLOT @ TC.CHAIN-A + @ _TC-PIN-CHAIN-A !
    _TC-SLOT @ TC.CHAIN-U + @ _TC-PIN-CHAIN-U !
    _TC-SLOT @ TC.CERT-COUNT + @ _TC-PIN-COUNT !
    _TC-SLOT @ TC.SCHEME + @ _TC-PIN-SCHEME !
    _TC-PIN-CHAIN-A @ _TC-PIN-CHAIN-U @ _TC-PIN-COUNT @
    _TC-PIN-SCHEME @ TLS-CREDENTIAL-OK ;

\ The ordinary context-begin path borrows and releases lock 11 internally.
\ No pointer escapes the lower TLS engine, and delete cannot reclaim the
\ allocation while any flight/sign reference remains.
: _TC-PIN-BORROW ( slot+1 gen -- chain-a chain-u cert-count scheme ior )
    _TLS-OWNER? 0= IF 2DROP 0 0 0 0 TLS-CREDENTIAL-E-BUSY EXIT THEN
    _TC-LOCK-TRY DUP IF >R 2DROP 0 0 0 0 R> EXIT THEN DROP
    _TC-PIN-BORROW-LOCKED
    >R >R >R >R >R _TC-UNLOCK R> R> R> R> R> ;

\ Publication already owns TLS -> credential -> NET.  This body performs the
\ exact reference decrement without recursively acquiring depthless lock 11.
: _TC-UNPIN-LOCKED ( slot+1 gen -- ior )
    _TLS-OWNER? 0= _TC-LOCK-OWNER? 0= OR IF
        2DROP TLS-CREDENTIAL-E-BUSY EXIT
    THEN
    _TC-GENERATION ! _TC-H1 !
    _TC-H1 @ _TC-GENERATION @ _TC-HANDLE-RESOLVE DUP IF
        NIP EXIT
    THEN DROP _TC-SLOT !
    _TC-SLOT @ TC.REFS + DUP @ DUP 0= IF
        2DROP TLS-CREDENTIAL-E-STATE EXIT
    THEN
    1- SWAP !
    TLS-CREDENTIAL-OK ;

: _TC-UNPIN ( slot+1 gen -- ior )
    _TLS-OWNER? 0= IF 2DROP TLS-CREDENTIAL-E-BUSY EXIT THEN
    _TC-GENERATION ! _TC-H1 !
    _TC-LOCK-TRY DUP IF EXIT THEN DROP
    _TC-H1 @ _TC-GENERATION @ _TC-UNPIN-LOCKED
    >R _TC-UNLOCK R> ;

: _TC-SIGN-RUN ( -- der-u ior )
    _TC-SLOT @ TC.PRIVATE + _TC-HASH @ _TC-DER-STAGE 72
    _ECDSA-P256-SHA256-SIGN-CHECKED ;

: _TC-SIGN-UNWIND ( throw -- )
    \ The raw signer cleans and releases its nested owner depth before an
    \ unknown THROW escapes.  This layer must still unpin the credential,
    \ clear its hook/staging, release the outer owner depth, and rethrow.
    >R
    _EPS-CANCEL-DISARM
    _TC-SIGN-FINISH DROP
    _TC-DER-STAGE 72 0 FILL
    TLS-OWNER-RELEASE
    R> THROW ;

\ TLS-CREDENTIAL-SIGN
\   ( slot+1 generation hash-be der-a der-cap -- der-u ior )
\ Resolve and pin the lower key under lock 10, sign only into a lower staging
\ lane, then arbitrate a late cancel under lock 11 before atomic publication.
: TLS-CREDENTIAL-SIGN ( slot+1 gen hash out cap -- der-u ior )
    TLS-OWNER-TRY IF DROP 2DROP 2DROP 0 TLS-CREDENTIAL-E-BUSY EXIT THEN
    _TC-CAP ! _TC-OUT ! _TC-HASH ! _TC-H2 ! _TC-H1 !
    _TC-H1 @ _TC-H2 @ _TC-HANDLE-RESOLVE DUP IF
        NIP 0 SWAP _TLS-OWNER-RETURN EXIT
    THEN DROP _TC-SLOT !
    _TC-GENERATION @ _TC-SLOT @ TC.GENERATION + @ <> IF
        0 TLS-CREDENTIAL-E-STALE _TLS-OWNER-RETURN EXIT
    THEN
    _TC-DER-STAGE 72 0 FILL
    _TC-HASH @ 32 _TC-ARGS-SPAN IF
        0 TLS-CREDENTIAL-E-RANGE _TLS-OWNER-RETURN EXIT
    THEN
    _TC-HASH @ 32 _TC-OWNED-ALIAS? IF
        0 TLS-CREDENTIAL-E-ALIAS _TLS-OWNER-RETURN EXIT
    THEN
    _TC-CAP @ 0< IF 0 TLS-CREDENTIAL-E-RANGE _TLS-OWNER-RETURN EXIT THEN
    _TC-SIGN-ACTIVATE DUP IF
        0 SWAP _TLS-OWNER-RETURN EXIT
    THEN DROP
    _TC-SLOT @ TC.CANCEL-SIGN + _EPS-CANCEL-A !
    _TC-OP-GEN @ _EPS-CANCEL-GENERATION !
    ['] _TC-SIGN-RUN CATCH
    DUP IF _TC-SIGN-UNWIND THEN DROP
    \ A normal raw return can be BUSY before its cleanup path acquired a
    \ nested owner depth.  Disarm explicitly on every return nonetheless.
    _EPS-CANCEL-DISARM
    _TC-IOR ! _TC-WRITTEN !
    _TC-SIGN-FINISH _TC-I !
    _TC-IOR @ _TC-SIGN-STATUS _TC-IOR !
    _TC-I @ IF TLS-CREDENTIAL-E-CANCELLED _TC-IOR ! THEN
    _TC-IOR @ 0= IF
        _TC-CAP @ _TC-WRITTEN @ < IF
            TLS-CREDENTIAL-E-CAPACITY _TC-IOR !
        ELSE
            _TC-OUT @ _TC-WRITTEN @ _TC-ARGS-SPAN IF
                TLS-CREDENTIAL-E-RANGE _TC-IOR !
            ELSE
                _TC-OUT @ _TC-WRITTEN @ _TC-OWNED-ALIAS? IF
                    TLS-CREDENTIAL-E-ALIAS _TC-IOR !
                ELSE
                    _TC-OUT @ _TC-WRITTEN @ _TC-HASH @ 32
                    _TC-RANGES-OVERLAP? IF
                        TLS-CREDENTIAL-E-ALIAS _TC-IOR !
                    ELSE
                        _TC-DER-STAGE _TC-OUT @ _TC-WRITTEN @ MOVE
                    THEN
                THEN
            THEN
        THEN
    THEN
    _TC-IOR @ IF 0 _TC-WRITTEN ! THEN
    _TC-DER-STAGE 72 0 FILL
    _TC-WRITTEN @ _TC-IOR @
    >R >R TLS-OWNER-RELEASE R> R> ;

\ A cancellation request takes only lock 11 so a different physical core can
\ publish it while signing owns lock 10.  Same-core cooperative tasks cannot
\ preempt the monolithic private operation; Checkpoint 4's handshake machine
\ will provide caller-visible begin/poll/cancel progress.
: TLS-CREDENTIAL-SIGN-CANCEL ( slot+1 generation -- ior )
    \ A same-core caller cannot run concurrently with the monolithic signer;
    \ refusing it also prevents cooperative reentry through depthless lock 11.
    TLS-OWNER-DEPTH @ 0>
    TLS-OWNER-CORE @ COREID = AND IF
        2DROP TLS-CREDENTIAL-E-BUSY EXIT
    THEN
    _TC-LOCK-TRY DUP IF >R 2DROP R> EXIT THEN DROP
    _TC-CANCEL-RESOLVE DUP IF
        NIP _TC-UNLOCK EXIT
    THEN DROP
    DUP TC.ACTIVE-SIGN + @ DUP 0= IF
        2DROP _TC-UNLOCK TLS-CREDENTIAL-E-NO-ACTIVE EXIT
    THEN
    SWAP TC.CANCEL-SIGN + !
    _TC-UNLOCK 0 ;

\ TLS-CREDENTIAL-DELETE ( slot+1 generation -- ior )
\ Revocation is synchronous and fail-closed.  A live sign owns lock 10, so
\ delete returns BUSY before it can resolve or wipe the referenced record.
: TLS-CREDENTIAL-DELETE ( slot+1 generation -- ior )
    COREID IF 2DROP TLS-CREDENTIAL-E-STATE EXIT THEN
    TLS-OWNER-TRY IF 2DROP TLS-CREDENTIAL-E-BUSY EXIT THEN
    _TC-GENERATION ! _TC-H1 !
    _TC-LOCK-TRY DUP IF _TLS-OWNER-RETURN EXIT THEN DROP
    _TC-H1 @ _TC-GENERATION @ _TC-HANDLE-RESOLVE DUP IF
        NIP _TC-UNLOCK _TLS-OWNER-RETURN EXIT
    THEN DROP _TC-SLOT !
    _TC-SLOT @ TC.REFS + @ IF
        _TC-UNLOCK TLS-CREDENTIAL-E-BUSY _TLS-OWNER-RETURN EXIT
    THEN
    _TC-SLOT @ TC.CHAIN-A + @ _TC-COPY-A !
    _TC-SLOT @ TC.CHAIN-U + @ _TC-CHAIN-LEN !
    _TC-SLOT @ TC.GENERATION + @ _TC-GENERATION !
    \ Preserve the nonzero generation after wiping so stale handles cannot
    \ revive when this same slot is reused.
    _TC-SLOT @ /TLS-CREDENTIAL 0 FILL
    _TC-GENERATION @ _TC-SLOT @ TC.GENERATION + !
    TCS-FREE _TC-SLOT @ TC.STATE + !
    -1 TLS-CREDENTIAL-ACTIVE +!
    _TC-UNLOCK
    _TC-COPY-FREE
    _TC-STAGE-WIPE
    0 _TLS-OWNER-RETURN ;

\ Runtime XMEM bulk reset is incompatible with a live exact certificate blob.
\ Wrap the reset action already installed, KDOS's, which keeps the
\ dictionary index bound, and publish the checked result.
' XMEM-RESET >BODY @ CONSTANT _TLS-XMEM-RESET-NEXT
: (TLS-XMEM-RESET) ( -- )
    \ With no external memory the primitive is an unconditional no-op.  The
    \ credential pool itself requires XMEM, so there is no persistent Bank-0
    \ credential allocation to reconcile.
    XMEM? 0= IF EXIT THEN
    ?CORE0
    TLS-OWNER-TRY IF TLS-CREDENTIAL-E-BUSY THROW THEN
    TLS-CREDENTIAL-ACTIVE @ IF
        TLS-OWNER-RELEASE TLS-CREDENTIAL-E-BUSY THROW
    THEN
    _TLS-XMEM-RESET-NEXT EXECUTE
    TLS-OWNER-RELEASE ;

' (TLS-XMEM-RESET) IS XMEM-RESET

0  CONSTANT TLS-CONNECT-E-OK
1  CONSTANT TLS-CONNECT-E-CONFIG
2  CONSTANT TLS-CONNECT-E-ALLOC
3  CONSTANT TLS-CONNECT-E-CLIENT-HELLO
4  CONSTANT TLS-CONNECT-E-TCP-OPEN
5  CONSTANT TLS-CONNECT-E-TCP-ESTABLISH
6  CONSTANT TLS-CONNECT-E-CLIENT-SEND
7  CONSTANT TLS-CONNECT-E-SERVER-WAIT
8  CONSTANT TLS-CONNECT-E-SERVER-RECORD
9  CONSTANT TLS-CONNECT-E-SERVER-PROCESS
10 CONSTANT TLS-CONNECT-E-HANDSHAKE-WAIT
11 CONSTANT TLS-CONNECT-E-HANDSHAKE-RECORD
12 CONSTANT TLS-CONNECT-E-HANDSHAKE-PROCESS
13 CONSTANT TLS-CONNECT-E-FINISHED
14 CONSTANT TLS-CONNECT-E-AUTH
15 CONSTANT TLS-CONNECT-E-BUSY
VARIABLE TLS-CONNECT-LAST-ERROR
TLS-CONNECT-E-OK TLS-CONNECT-LAST-ERROR !

\ --- Scratch Buffers for Record Layer ---
CREATE TLS-NONCE-BUF  12 ALLOT        \ constructed per-record nonce
CREATE TLS-REC-HDR     5 ALLOT        \ 5-byte TLS record header (AAD)
CREATE TLS-PAD-BUF    16 ALLOT        \ plaintext padding to 16B boundary
1500 CONSTANT /TLS-INNER-BUF
/TLS-INNER-BUF XBUF TLS-INNER-BUF   \ inner plaintext + content type byte
1520 XBUF TLS-CIPHER-BUF            \ ciphertext output
16640 XBUF TLS-PLAIN-BUF            \ maximum TLSInnerPlaintext scratch

\ --- TLS Nonce Construction ---
\ TLS-BUILD-NONCE ( iv seq out -- )
\   nonce = iv XOR (0x00000000 || seq_be64)
\   iv is 12 bytes, seq is a 64-bit cell (native endian).
\   out receives 12 bytes.
: TLS-BUILD-NONCE ( iv seq out -- )
    >R                         \ R: out
    \ Convert seq to 8-byte big-endian in out[4..11]
    \ First, copy iv to out
    SWAP R@ 12 CMOVE           \ copy iv → out.  Stack: seq  R: out
    \ XOR seq bytes into out[4..11] (big-endian)
    DUP 56 RSHIFT 255 AND R@  4 + C@ XOR R@  4 + C!
    DUP 48 RSHIFT 255 AND R@  5 + C@ XOR R@  5 + C!
    DUP 40 RSHIFT 255 AND R@  6 + C@ XOR R@  6 + C!
    DUP 32 RSHIFT 255 AND R@  7 + C@ XOR R@  7 + C!
    DUP 24 RSHIFT 255 AND R@  8 + C@ XOR R@  8 + C!
    DUP 16 RSHIFT 255 AND R@  9 + C@ XOR R@  9 + C!
    DUP  8 RSHIFT 255 AND R@ 10 + C@ XOR R@ 10 + C!
                  255 AND R@ 11 + C@ XOR R@ 11 + C!
    R> DROP
;

\ --- TLS Record Encryption ---
\ TLS-ENCRYPT-RECORD ( ctx content-type plaintext plen rec-buf -- rec-len )
\   Builds a TLS 1.3 encrypted record:
\     rec-buf = [type=23 | ver=0x0303 | length(BE16)] ++ ciphertext ++ tag
\   The inner plaintext = plaintext || content_type_byte (no padding).
\   AES-GCM handles non-16-aligned plaintext via partial final block.
\   Returns total record length (5 + plen + 1 + 16).
VARIABLE _TER-CTX
VARIABLE _TER-CTYPE
VARIABLE _TER-PT
VARIABLE _TER-PLEN
VARIABLE _TER-REC
VARIABLE _TER-ILEN    \ inner length = plen + 1 (data + content_type)

\ Record words are compiled before the handshake's suite-dispatch helpers.
\ The installed action validates the context-owned suite/hash pairing and
\ selects the corresponding AES width before each record operation.
DEFER TLS-SET-AES-MODE
\ Whether the context's sealed suite is a TLS 1.2 one, whose records carry
\ an explicit nonce and their own content type (installed with the
\ profiles, below).
DEFER TLS-RECORD-12?  ( ctx -- flag )

\ --- TLS 1.2 AEAD records (RFC 5246 6.2.3.3, RFC 5288, RFC 9325 7.2.1) ---
\   record = [type | 03 03 | length] ++ explicit nonce ++ ciphertext ++ tag
\ The explicit nonce is the record's 64-bit sequence number, big-endian, as
\ RFC 9325 recommends; the GCM nonce is the 4-byte salt from the key block
\ (the first four bytes of the IV field) followed by it.  The additional
\ data is the sequence number, the type, the version and the plaintext's
\ length.  The content type is the record's own: TLS 1.2 has no inner one.
CREATE TLS12-AAD 13 ALLOT

: _TLS12-BE64!  ( u addr -- )
    8 0 DO  OVER 56 I 8 * - RSHIFT 255 AND  OVER I + C!  LOOP 2DROP ;

\ The additional data for a record of TYPE and plaintext length U, at SEQ.
: _TLS12-AAD!  ( seq type u -- )
    >R >R TLS12-AAD _TLS12-BE64!
    R> TLS12-AAD 8 + C!  3 TLS12-AAD 9 + C!  3 TLS12-AAD 10 + C!
    R@ 8 RSHIFT 255 AND TLS12-AAD 11 + C!  R> 255 AND TLS12-AAD 12 + C! ;

\ The GCM nonce from the IV field's salt and the explicit nonce at EXPLICIT.
: _TLS12-NONCE!  ( iv explicit -- )
    SWAP TLS-NONCE-BUF 4 CMOVE  TLS-NONCE-BUF 4 + 8 CMOVE ;

\ Uses (TLS-ENCRYPT-RECORD)'s arguments: the plaintext is protected
\ straight into the record, after its header and explicit nonce.
: (TLS12-ENCRYPT-RECORD)  ( -- reclen )
    _TER-PLEN @ DUP 0< SWAP /TLS-INNER-BUF >= OR IF 0 EXIT THEN
    _TER-CTX @ TLS-SET-AES-MODE IF 0 EXIT THEN
    _TER-CTYPE @ _TER-REC @ C!
    3 _TER-REC @ 1+ C!  3 _TER-REC @ 2 + C!
    _TER-PLEN @ 8 + 16 +
    DUP 8 RSHIFT _TER-REC @ 3 + C!  255 AND _TER-REC @ 4 + C!
    _TER-CTX @ TLS-CTX.WR-SEQ @ _TER-REC @ 5 + _TLS12-BE64!
    _TER-CTX @ TLS-CTX.WR-IV _TER-REC @ 5 + _TLS12-NONCE!
    _TER-CTX @ TLS-CTX.WR-SEQ @ _TER-CTYPE @ _TER-PLEN @ _TLS12-AAD!
    _TER-CTX @ TLS-CTX.WR-KEY  TLS-NONCE-BUF  TLS12-AAD 13
    _TER-PT @  _TER-REC @ 13 +  _TER-PLEN @
    AES-ENCRYPT-AEAD DROP
    AES-TAG-BUF  _TER-REC @ 13 + _TER-PLEN @ +  16 CMOVE
    TLS12-AAD 13 0 FILL  TLS-NONCE-BUF 12 0 FILL
    _TER-CTX @ TLS-CTX.WR-SEQ DUP @ 1+ SWAP !
    _TER-PLEN @ 13 + 16 + ;

: (TLS-ENCRYPT-RECORD) ( ctx ctype pt plen rec -- reclen )
    _TER-REC !  _TER-PLEN !  _TER-PT !
    _TER-CTYPE !  _TER-CTX !
    _TER-CTX @ TLS-RECORD-12? IF (TLS12-ENCRYPT-RECORD) EXIT THEN
    \ The inner buffer must also hold the trailing content-type byte.
    _TER-PLEN @ DUP 0< SWAP /TLS-INNER-BUF >= OR IF
        0 EXIT
    THEN
    _TER-CTX @ TLS-SET-AES-MODE IF 0 EXIT THEN
    \ 1. Build inner plaintext: data || content_type (exact, no padding)
    _TER-PT @ TLS-INNER-BUF _TER-PLEN @ CMOVE
    _TER-CTYPE @ TLS-INNER-BUF _TER-PLEN @ + C!
    _TER-PLEN @ 1+ _TER-ILEN !
    \ 2. Build nonce from write IV + write seq
    _TER-CTX @ TLS-CTX.WR-IV
    _TER-CTX @ TLS-CTX.WR-SEQ @
    TLS-NONCE-BUF TLS-BUILD-NONCE
    \ 3. Build AAD (5-byte record header)
    TLS-CT-APP-DATA TLS-REC-HDR C!
    3 TLS-REC-HDR 1 + C!   3 TLS-REC-HDR 2 + C!
    _TER-ILEN @ 16 +
    DUP 8 RSHIFT TLS-REC-HDR 3 + C!
    255 AND      TLS-REC-HDR 4 + C!
    \ 4. Copy header to rec-buf
    TLS-REC-HDR _TER-REC @ 5 CMOVE
    \ 5. Encrypt with AAD
    _TER-CTX @ TLS-CTX.WR-KEY  TLS-NONCE-BUF
    TLS-REC-HDR 5
    TLS-INNER-BUF  _TER-REC @ 5 +  _TER-ILEN @
    AES-ENCRYPT-AEAD DROP
    \ 6. Copy tag after ciphertext
    AES-TAG-BUF  _TER-REC @ 5 + _TER-ILEN @ +  16 CMOVE
    \ 7. Increment write sequence number
    _TER-CTX @ TLS-CTX.WR-SEQ DUP @ 1+ SWAP !
    \ 8. Return total record length
    _TER-ILEN @ 5 + 16 + ;

: TLS-ENCRYPT-RECORD ( ctx ctype pt plen rec -- reclen )
    TLS-OWNER-TRY IF 2DROP 2DROP DROP 0 EXIT THEN
    4 PICK TLS-CTX-RAW-CALL? 0= IF
        2DROP 2DROP DROP TLS-OWNER-RELEASE 0 EXIT
    THEN
    4 PICK DUP _TLS-SERVER-FLIGHT-ACTIVE?
    SWAP _TLS-SERVER-INGRESS-ACTIVE? OR IF
        2DROP 2DROP DROP TLS-OWNER-RELEASE 0 EXIT
    THEN
    (TLS-ENCRYPT-RECORD)
    >R TLS-OWNER-RELEASE R> ;

\ --- TLS Record Decryption ---
\ TLS-DECRYPT-RECORD ( ctx rec-buf rec-len plain-buf -- ctype plen | -1 0 )
\   Decrypts a TLS 1.3 record.
\   rec-buf starts with 5-byte header, then ciphertext, then 16-byte tag.
\   Returns content type and plaintext length, or -1 0 on auth failure.
VARIABLE _TDR-CTX
VARIABLE _TDR-REC
VARIABLE _TDR-RLEN
VARIABLE _TDR-PLAIN
VARIABLE _TDR-CLEN

\ A TLS 1.2 record, with (TLS-DECRYPT-RECORD-CHECKED)'s arguments and
\ results.  Anything shorter than an explicit nonce and a tag fails as an
\ authentication failure would; a record of another version, or longer than
\ 2^14 bytes of plaintext, is malformed.
: (TLS12-DECRYPT-RECORD-CHECKED)  ( -- ctype plen auth-failed ior )
    _TDR-RLEN @ 5 8 + 16 + < IF -1 0 -1 TLS-E-OK EXIT THEN
    _TDR-REC @ 1+ C@ 3 <> _TDR-REC @ 2 + C@ 3 <> OR IF
        -1 0 0 TLS-E-RECORD EXIT
    THEN
    _TDR-RLEN @ 5 - 8 - 16 - DUP _TDR-CLEN !
    16384 > IF -1 0 0 TLS-E-RECORD EXIT THEN
    _TDR-CTX @ TLS-SET-AES-MODE DUP IF >R -1 0 0 R> EXIT THEN DROP
    _TDR-CTX @ TLS-CTX.RD-IV _TDR-REC @ 5 + _TLS12-NONCE!
    _TDR-CTX @ TLS-CTX.RD-SEQ @ _TDR-REC @ C@ _TDR-CLEN @ _TLS12-AAD!
    _TDR-CTX @ TLS-CTX.RD-KEY  TLS-NONCE-BUF  TLS12-AAD 13
    _TDR-REC @ 13 +  _TDR-PLAIN @  _TDR-CLEN @
    _TDR-REC @ 13 + _TDR-CLEN @ +
    AES-DECRYPT-AEAD
    TLS12-AAD 13 0 FILL  TLS-NONCE-BUF 12 0 FILL
    0<> IF -1 0 -1 TLS-E-OK EXIT THEN
    _TDR-CTX @ TLS-CTX.RD-SEQ DUP @ 1+ SWAP !
    _TDR-REC @ C@ _TDR-CLEN @ 0 TLS-E-OK ;

: (TLS-DECRYPT-RECORD-CHECKED)
    ( ctx rec rlen plain -- ctype plen auth-failed ior )
    _TDR-PLAIN !  _TDR-RLEN !  _TDR-REC !  _TDR-CTX !
    _TDR-CTX @ TLS-RECORD-12? IF (TLS12-DECRYPT-RECORD-CHECKED) EXIT THEN
    \ Anything shorter than an AEAD tag cannot be deprotected.  Classify it
    \ like every other authentication failure so ingress reports
    \ bad_record_mac and leaves the read sequence untouched.  A tag-only
    \ record is still passed through GCM: an invalid tag has the same result,
    \ while a valid tag authenticates an empty (therefore malformed)
    \ TLSInnerPlaintext and advances the sequence before unexpected_message.
    _TDR-RLEN @ 21 < IF -1 0 -1 TLS-E-OK EXIT THEN
    \ Encrypted payload length = rec-len - 5 (header) - 16 (tag)
    _TDR-RLEN @ 5 - 16 -  DUP _TDR-CLEN !
    \ RFC 8446 section 5.4 limits the complete encoded TLSInnerPlaintext
    \ (content, type, and padding) to 2^14+1 bytes.  The wider generic
    \ TLSCiphertext allowance reserves room for suites with larger expansion.
    DUP 16385 > IF DROP -1 0 0 TLS-E-RECORD EXIT THEN
    DROP
    _TDR-CTX @ TLS-SET-AES-MODE DUP IF
        >R -1 0 0 R> EXIT
    THEN DROP
    \ 1. Build nonce from read IV + read seq
    _TDR-CTX @ TLS-CTX.RD-IV
    _TDR-CTX @ TLS-CTX.RD-SEQ @
    TLS-NONCE-BUF TLS-BUILD-NONCE
    \ 2. Decrypt: AES-DECRYPT-AEAD(rd-key, nonce, hdr, 5, ct, plain, clen, tag)
    _TDR-CTX @ TLS-CTX.RD-KEY  TLS-NONCE-BUF
    _TDR-REC @ 5                                     \ AAD = rec[0..4], len=5
    _TDR-REC @ 5 +                                   \ ciphertext start
    _TDR-PLAIN @                                     \ plaintext output
    _TDR-CLEN @                                      \ cipher_len
    _TDR-REC @ 5 + _TDR-CLEN @ +                     \ tag address
    AES-DECRYPT-AEAD                                  \ → flag (0=ok, -1=fail)
    0<> IF -1 0 -1 TLS-E-OK EXIT THEN
    \ 3. Increment read sequence number
    _TDR-CTX @ TLS-CTX.RD-SEQ DUP @ 1+ SWAP !
    \ 4. Extract inner content type = last non-zero byte of plaintext
    _TDR-CLEN @
    BEGIN
        1-
        DUP 0< IF DROP -1 0 0 TLS-E-RECORD EXIT THEN
        DUP _TDR-PLAIN @ + C@ 0<>
    UNTIL
    DUP _TDR-PLAIN @ + C@ SWAP 0 TLS-E-OK ;          \ ctype plen 0 0

\ Compatibility core for existing callers that only distinguish successful
\ plaintext from any failure.  The server client-flight engine uses the
\ checked form above so a local profile/setup error can never look like
\ unauthenticated rejected early data.
: (TLS-DECRYPT-RECORD) ( ctx rec rlen plain -- ctype plen | -1 0 )
    (TLS-DECRYPT-RECORD-CHECKED)
    DUP IF 2DROP 2DROP -1 0 EXIT THEN
    DROP IF 2DROP -1 0 THEN ;

: TLS-DECRYPT-RECORD ( ctx rec rlen plain -- ctype plen | -1 0 )
    TLS-OWNER-TRY IF 2DROP 2DROP -1 0 EXIT THEN
    3 PICK TLS-CTX-RAW-CALL? 0= IF
        2DROP 2DROP TLS-OWNER-RELEASE -1 0 EXIT
    THEN
    3 PICK DUP _TLS-SERVER-FLIGHT-ACTIVE?
    SWAP _TLS-SERVER-INGRESS-ACTIVE? OR IF
        2DROP 2DROP TLS-OWNER-RELEASE -1 0 EXIT
    THEN
    (TLS-DECRYPT-RECORD)
    >R >R TLS-OWNER-RELEASE R> R> ;

\ .TLS-STATUS ( ctx -- )  Print TLS context status.
: .TLS-STATUS ( ctx -- )
    DUP TLS-CTX.STATE @
    DUP TLSS-NONE        = IF DROP ."  TLS: none" CR ELSE
    DUP TLSS-HANDSHAKE   = IF DROP ."  TLS: handshake" CR ELSE
    DUP TLSS-ESTABLISHED = IF DROP ."  TLS: established" CR ELSE
    DUP TLSS-CLOSING     = IF DROP ."  TLS: closing" CR ELSE
    DROP ."  TLS: unknown" CR
    THEN THEN THEN THEN
    DROP                              \ drop ctx
;

\ =====================================================================
\  §16.9  TLS 1.3 Handshake (RFC 8446)
\ =====================================================================
\
\  Full TLS 1.3 handshake state machine (client side).
\  Dual-mode cipher suites:
\    0x1301  TLS_AES_128_GCM_SHA256     (standard, for real servers)
\    0xFF01  TLS_X25519_AES_256_GCM_SHA3_256  (private, MP64-to-MP64)
\
\  ClientHello offers both suites; the validated ServerHello seals an exact
\  suite/hash pairing into the connection context.  All hash/HMAC/HKDF and
\  record-cipher calls dispatch through that context-owned profile.
\
\  Flow: CH → SH → [EncExt] → [Cert] → [CertVerify] → Finished → Finished
\
\  Certificate paths, hostname, CertificateVerify, and message order are
\  authenticated by the bounded P-256 profile in §16.7.  HelloRetryRequest
\  remains unsupported; only the exact TLS 1.3 compatibility CCS is ignored.

\ --- Cipher Suites ---
4865  CONSTANT TLS-SUITE-AES128-SHA256   \ 0x1301 standard
65281 CONSTANT TLS-SUITE-X25519-SHA3     \ 0xFF01 private

\ TLS 1.2 suites a client may negotiate: RFC 9325's recommended set, ECDHE
\ with AES-GCM, here its two AES-128-GCM suites with the SHA-256 PRF.  Each
\ is offered after TLS 1.3's suite and is sealed only for a client context
\ (TLS-CRYPTO-PROFILE).
49199 CONSTANT TLS-SUITE-ECDHE-RSA-AES128     \ 0xC02F ..._RSA_WITH_AES_128_GCM_SHA256
49195 CONSTANT TLS-SUITE-ECDHE-ECDSA-AES128   \ 0xC02B ..._ECDSA_WITH_AES_128_GCM_SHA256

\ --- Named Groups for key_share ---
29    CONSTANT TLS-GROUP-X25519       \ 0x001D
23    CONSTANT TLS-GROUP-SECP256R1    \ 0x0017, TLS 1.2's ECDHE only
65024 CONSTANT TLS-GROUP-HYBRID-PQ   \ 0xFE00 private X25519+ML-KEM-512

0 CONSTANT TLS-HELLO-STANDARD
1 CONSTANT TLS-HELLO-HYBRID

\ --- Hybrid PQ Handshake Scratch Buffers ---
\  Shared across connections (only one handshake at a time).
VARIABLE TLS-HS-GROUP                   \ negotiated key_share group
CREATE TLS-HS-KYBER-SEED 64 ALLOT      \ seed for Kyber keygen
CREATE TLS-HS-KYBER-PK  800 ALLOT      \ our ephemeral Kyber public key
CREATE TLS-HS-KYBER-SK  1632 ALLOT     \ our ephemeral Kyber secret key
CREATE TLS-HS-KYBER-CT  768 ALLOT      \ peer Kyber ciphertext (from SH)

\ --- Context-Owned Crypto Dispatch ---
\ Suite is the publication marker: an unset or mismatched suite/hash pair is
\ invalid and every status-bearing operation fails closed.  This removes the
\ process-global mode bit that allowed one connection (or an exporter) to
\ silently change another connection's transcript, HKDF, or record cipher.
0 CONSTANT TLS-HASH-NONE
1 CONSTANT TLS-HASH-SHA256
2 CONSTANT TLS-HASH-SHA3-256

0 CONSTANT TLS-CRYPTO-NONE
1 CONSTANT TLS-CRYPTO-AES128-SHA256
2 CONSTANT TLS-CRYPTO-AES256-SHA3
\ TLS 1.2: AES-128-GCM with the SHA-256 PRF.
3 CONSTANT TLS-CRYPTO-12-AES128-SHA256

\ The TLS 1.2 profile a client's sealed suite and hash name, or none.
: _TLS-CRYPTO-12-PROFILE ( ctx -- profile )
    DUP TLS-CTX.ROLE @ TLS-ROLE-CLIENT <> IF DROP TLS-CRYPTO-NONE EXIT THEN
    DUP TLS-CTX.SUITE @ DUP TLS-SUITE-ECDHE-RSA-AES128 =
    SWAP TLS-SUITE-ECDHE-ECDSA-AES128 = OR
    SWAP TLS-CTX.HASH-ID @ TLS-HASH-SHA256 = AND IF
        TLS-CRYPTO-12-AES128-SHA256
    ELSE
        TLS-CRYPTO-NONE
    THEN ;

: TLS-CRYPTO-PROFILE ( ctx -- profile )
    DUP 0= IF DROP TLS-CRYPTO-NONE EXIT THEN
    DUP TLS-CTX.ROLE @ DUP TLS-ROLE-CLIENT <
    SWAP TLS-ROLE-SERVER > OR IF DROP TLS-CRYPTO-NONE EXIT THEN
    DUP TLS-CTX.SUITE @ TLS-SUITE-AES128-SHA256 =
    OVER TLS-CTX.HASH-ID @ TLS-HASH-SHA256 = AND IF
        DROP TLS-CRYPTO-AES128-SHA256 EXIT
    THEN
    DUP TLS-CTX.SUITE @ TLS-SUITE-X25519-SHA3 =
    OVER TLS-CTX.HASH-ID @ TLS-HASH-SHA3-256 = AND IF
        DROP TLS-CRYPTO-AES256-SHA3 EXIT
    THEN
    _TLS-CRYPTO-12-PROFILE ;

\ Whether PROFILE is one of TLS 1.2's.
: TLS-CRYPTO-12?  ( profile -- flag )  TLS-CRYPTO-12-AES128-SHA256 = ;

VARIABLE _TCD-CTX
VARIABLE _TCD-A
VARIABLE _TCD-AU
VARIABLE _TCD-B
VARIABLE _TCD-BU
VARIABLE _TCD-C
VARIABLE _TCD-CU

: _TCD-WIPE  ( -- )
    0 _TCD-CTX ! 0 _TCD-A ! 0 _TCD-AU ! 0 _TCD-B !
    0 _TCD-BU ! 0 _TCD-C ! 0 _TCD-CU ! ;

: _TCD-UNWIND  ( throw -- )
    >R _TCD-WIPE R>
    DUP 0> IF THROW THEN
    >R TLS-OWNER-RELEASE R> THROW ;

: _TCD-FINISH  ( status -- status )
    >R _TCD-WIPE TLS-OWNER-RELEASE R> ;

\ One no-argument dispatch core runs after its public arguments have been
\ staged under lock 10.  Lower HMAC/HKDF guards release locks 8/9 before an
\ ordinary rethrow; this matching guard erases pointer metadata and restores
\ the recursive lock-10 depth before preserving that exact exception.
: _TCD-GUARD  ( xt -- status )
    CATCH DUP IF _TCD-UNWIND THEN DROP _TCD-FINISH ;

: _TLS-HASH-DISPATCH  ( -- status )
    _TCD-CTX @ TLS-CRYPTO-PROFILE
    DUP TLS-CRYPTO-AES128-SHA256 =
    OVER TLS-CRYPTO-12-AES128-SHA256 = OR IF
        DROP _TCD-A @ _TCD-AU @ _TCD-C @ SHA256
        EXIT
    THEN
    TLS-CRYPTO-AES256-SHA3 = IF
        _TCD-A @ _TCD-AU @ _TCD-C @ SHA3 EXIT
    THEN
    TLS-E-STATE ;

: _TLS-HMAC-DISPATCH  ( -- status )
    _TCD-CTX @ TLS-CRYPTO-PROFILE
    DUP TLS-CRYPTO-AES128-SHA256 =
    OVER TLS-CRYPTO-12-AES128-SHA256 = OR IF
        DROP _TCD-A @ _TCD-AU @ _TCD-B @ _TCD-BU @ _TCD-C @
        HMAC-SHA256 EXIT
    THEN
    TLS-CRYPTO-AES256-SHA3 = IF
        _TCD-A @ _TCD-AU @ _TCD-B @ _TCD-BU @ _TCD-C @ HMAC EXIT
    THEN
    TLS-E-STATE ;

: _TLS-HKDF-EXTRACT-DISPATCH  ( -- status )
    _TCD-CTX @ TLS-CRYPTO-PROFILE
    DUP TLS-CRYPTO-AES128-SHA256 = IF
        DROP _TCD-A @ _TCD-AU @ _TCD-B @ _TCD-BU @ _TCD-C @
        HKDF-SHA256-EXTRACT EXIT
    THEN
    TLS-CRYPTO-AES256-SHA3 = IF
        _TCD-A @ _TCD-AU @ _TCD-B @ _TCD-BU @ _TCD-C @ HKDF-EXTRACT EXIT
    THEN
    TLS-E-STATE ;

: _TLS-HKDF-EXPAND-DISPATCH  ( -- status )
    _TCD-CTX @ TLS-CRYPTO-PROFILE
    DUP TLS-CRYPTO-AES128-SHA256 = IF
        DROP _TCD-A @ _TCD-B @ _TCD-BU @ _TCD-CU @ _TCD-C @
        HKDF-SHA256-EXPAND EXIT
    THEN
    TLS-CRYPTO-AES256-SHA3 = IF
        _TCD-A @ _TCD-B @ _TCD-BU @ _TCD-CU @ _TCD-C @ HKDF-EXPAND EXIT
    THEN
    TLS-E-STATE ;

: TLS-HASH ( ctx addr len out -- status )
    TLS-OWNER-TRY IF 2DROP 2DROP TLS-E-BUSY EXIT THEN
    _TCD-C ! _TCD-AU ! _TCD-A ! _TCD-CTX !
    ['] _TLS-HASH-DISPATCH _TCD-GUARD ;

: TLS-HMAC ( ctx key klen msg mlen out -- status )
    TLS-OWNER-TRY IF 2DROP 2DROP 2DROP TLS-E-BUSY EXIT THEN
    _TCD-C ! _TCD-BU ! _TCD-B ! _TCD-AU ! _TCD-A ! _TCD-CTX !
    ['] _TLS-HMAC-DISPATCH _TCD-GUARD ;

: TLS-HKDF-EXTRACT ( ctx salt slen ikm ilen out -- status )
    TLS-OWNER-TRY IF 2DROP 2DROP 2DROP TLS-E-BUSY EXIT THEN
    _TCD-C ! _TCD-BU ! _TCD-B ! _TCD-AU ! _TCD-A ! _TCD-CTX !
    ['] _TLS-HKDF-EXTRACT-DISPATCH _TCD-GUARD ;

: TLS-HKDF-EXPAND ( ctx prk info ilen len out -- status )
    TLS-OWNER-TRY IF 2DROP 2DROP 2DROP TLS-E-BUSY EXIT THEN
    _TCD-C ! _TCD-CU ! _TCD-BU ! _TCD-B ! _TCD-A ! _TCD-CTX !
    ['] _TLS-HKDF-EXPAND-DISPATCH _TCD-GUARD ;

: TLS-KEY-LEN ( ctx -- n )
    TLS-OWNER-TRY IF DROP 0 EXIT THEN
    TLS-CRYPTO-PROFILE
    DUP TLS-CRYPTO-AES128-SHA256 =
    OVER TLS-CRYPTO-12-AES128-SHA256 = OR IF
        DROP TLS-OWNER-RELEASE 16 EXIT
    THEN
    TLS-CRYPTO-AES256-SHA3 = IF 32 ELSE 0 THEN
    >R TLS-OWNER-RELEASE R> ;

: (TLS-SET-AES-MODE) ( ctx -- ior )
    TLS-OWNER-TRY IF DROP TLS-E-BUSY EXIT THEN
    TLS-CRYPTO-PROFILE
    DUP TLS-CRYPTO-AES128-SHA256 =
    OVER TLS-CRYPTO-12-AES128-SHA256 = OR IF
        DROP 1 AES-KEY-MODE! TLS-E-OK _TLS-OWNER-RETURN EXIT
    THEN
    TLS-CRYPTO-AES256-SHA3 = IF
        0 AES-KEY-MODE! TLS-E-OK _TLS-OWNER-RETURN EXIT
    THEN
    TLS-E-STATE _TLS-OWNER-RETURN ;

' (TLS-SET-AES-MODE) IS TLS-SET-AES-MODE

: (TLS-RECORD-12?)  ( ctx -- flag )  TLS-CRYPTO-PROFILE TLS-CRYPTO-12? ;
' (TLS-RECORD-12?) IS TLS-RECORD-12?

\ --- TLS 1.2 PRF (RFC 5246 section 5) ---
\ TLS12-PRF ( ctx secret slen label llen seed seedlen out olen -- status )
\   PRF(secret, label, seed) = P_hash(secret, label || seed), with
\   HMAC-SHA-256, the hash of both suites a TLS 1.2 context may hold:
\     A(1) = HMAC(secret, label || seed),  A(i+1) = HMAC(secret, A(i)),
\     output = HMAC(secret, A(1) || label || seed) || HMAC(secret, A(2) ...
\   cut to OLEN bytes.  Label and seed together take at most
\   TLS12-PRF-INPUT-MAX bytes, which every TLS 1.2 use fits: the extended
\   master secret's label and session hash, key expansion's label and the
\   two randoms, and Finished's label and transcript hash.  Answers 0, or
\   TLS-E-STATE for a context that holds no TLS 1.2 profile, or a bound.
128 CONSTANT TLS12-PRF-INPUT-MAX
CREATE _T12P-AB 32 TLS12-PRF-INPUT-MAX + ALLOT   \ A(i) || label || seed
CREATE _T12P-OUT 32 ALLOT
VARIABLE _T12P-CTX
VARIABLE _T12P-S
VARIABLE _T12P-SU
VARIABLE _T12P-LSU       \ label || seed length
VARIABLE _T12P-O
VARIABLE _T12P-OU

: _T12P-WIPE  ( -- )
    _T12P-AB 32 TLS12-PRF-INPUT-MAX + 0 FILL  _T12P-OUT 32 0 FILL
    0 _T12P-CTX ! 0 _T12P-S ! 0 _T12P-SU ! 0 _T12P-O ! 0 _T12P-OU ! ;

: _T12P-HMAC  ( msg mlen -- status )
    >R >R _T12P-CTX @ _T12P-S @ _T12P-SU @ R> R> _T12P-OUT TLS-HMAC ;

: (TLS12-PRF)  ( -- status )
    _T12P-CTX @ TLS-CRYPTO-PROFILE TLS-CRYPTO-12? 0= IF TLS-E-STATE EXIT THEN
    \ A(1)
    _T12P-AB 32 + _T12P-LSU @ _T12P-HMAC ?DUP IF EXIT THEN
    _T12P-OUT _T12P-AB 32 CMOVE
    BEGIN _T12P-OU @ 0> WHILE
        _T12P-AB 32 _T12P-LSU @ + _T12P-HMAC ?DUP IF EXIT THEN
        _T12P-OUT _T12P-O @ _T12P-OU @ 32 MIN CMOVE
        _T12P-OU @ 32 MIN DUP _T12P-O +!  NEGATE _T12P-OU +!
        _T12P-OU @ 0> IF
            _T12P-AB 32 _T12P-HMAC ?DUP IF EXIT THEN
            _T12P-OUT _T12P-AB 32 CMOVE
        THEN
    REPEAT 0 ;

: TLS12-PRF  ( ctx secret slen label llen seed seedlen out olen -- status )
    _T12P-OU ! _T12P-O !
    2>R 2>R _T12P-SU ! _T12P-S ! _T12P-CTX ! 2R> 2R>
    ( label llen seed seedlen )
    2 PICK OVER + DUP _T12P-LSU !
    TLS12-PRF-INPUT-MAX > _T12P-OU @ 0< OR
    _T12P-SU @ 0< OR 3 PICK 0< OR OVER 0< OR IF
        2DROP 2DROP _T12P-WIPE TLS-E-STATE EXIT
    THEN
    \ label || seed after the slot of A(i).
    2SWAP DUP >R _T12P-AB 32 + SWAP CMOVE
    _T12P-AB 32 + R> + SWAP CMOVE
    (TLS12-PRF) _T12P-WIPE ;

\ The TLS 1.2 PRF hash's length for CTX: 32, or 0 for no TLS 1.2 profile.
: TLS12-HASH-LEN  ( ctx -- n )
    TLS-CRYPTO-PROFILE TLS-CRYPTO-12? IF 32 ELSE 0 THEN ;

\ --- Scratch Buffers for Handshake ---
\ RFC 8446 HkdfLabel: uint16 length + uint8 label + uint8 context.
\ The two opaque vectors may each occupy their complete uint8 range.
514 CONSTANT TLS-HKDF-LABEL-CAPACITY
CREATE TLS-HKDF-LABEL TLS-HKDF-LABEL-CAPACITY ALLOT
73728 CONSTANT TLS-HS-TR-MAX
TLS-HS-TR-MAX XBUF TLS-HS-TRANSCRIPT
VARIABLE TLS-HS-TR-LEN
VARIABLE TLS-HS-TR-ERROR

\ The handshake transcript's hash with the PRF's hash, in _T12-HASH.
CREATE _T12-HASH 32 ALLOT
: _T12-TRANSCRIPT-HASH  ( ctx -- status )
    TLS-HS-TR-ERROR @ IF DROP TLS-E-STATE EXIT THEN
    TLS-HS-TRANSCRIPT TLS-HS-TR-LEN @ _T12-HASH TLS-HASH ;
TLS-HS-TR-MAX 4 + CONSTANT TLS-HS-RBUF-MAX
TLS-HS-RBUF-MAX XBUF TLS-HS-RBUF
VARIABLE TLS-HS-RBUF-LEN
VARIABLE TLS-HS-RBUF-ERROR
\ Application receive calls may yield with either an incomplete TLS record,
\ unread authenticated plaintext, or an incomplete post-handshake message.
\ Those bytes are connection state, not scratch.  Give each context two fixed
\ lanes: one maximum record and one maximum admitted handshake message.
\
\ A server additionally retains the protocol-derived maximum ClientHello
\ handshake message (uint16 cipher and extension vectors), one complete
\ phase-unioned arena, an immutable compact server-message ledger, and exact
\ scalar metadata.  During ClientHello admission the union is the complete
\ duplicate-extension bitmap.  After flight preparation has irreversibly
\ consumed that bitmap, the same connection-owned bytes hold one pending
\ TCP-sized TLS record plus its emitter state.  These are indexed by context
\ so parsing or
\ flight backpressure never borrows another connection's bytes or imposes a
\ private suite/extension-count cap.  Connection count later derives from
\ this full cost.
16896 CONSTANT TLS-RX-RECORD-CAPACITY
TLS-HS-RBUF-MAX 7 + -8 AND CONSTANT TLS-RX-RETAINED-CAPACITY
131146 CONSTANT TLS-SERVER-CH-CAPACITY
TLS-SERVER-CH-CAPACITY 7 + -8 AND CONSTANT TLS-SERVER-CH-STRIDE
8192 CONSTANT TLS-SERVER-EXT-BITMAP-CAPACITY
512 CONSTANT TLS-SERVER-LEDGER-CAPACITY
200 CONSTANT TLS-SERVER-META-CAPACITY
TLS-RX-RECORD-CAPACITY TLS-RX-RETAINED-CAPACITY +
TLS-SERVER-CH-STRIDE + TLS-SERVER-EXT-BITMAP-CAPACITY +
TLS-SERVER-LEDGER-CAPACITY + TLS-SERVER-META-CAPACITY + 7 + -8 AND
CONSTANT /TLS-RX-WORKSPACE
VARIABLE TLS-RX-WORKSPACES  0 TLS-RX-WORKSPACES !

: TLS-RX-WORKSPACES-SETUP  ( -- )
    TLS-RX-WORKSPACES @ IF NET-E-TABLES-INITIALIZED THROW THEN
    /TLS-RX-WORKSPACE TLS-MAX-CTX *
    XMEM? IF XMEM-ALLOT ELSE DUP ?DICT-ROOM HERE SWAP ALLOT THEN
    DUP TLS-RX-WORKSPACES !
    /TLS-RX-WORKSPACE TLS-MAX-CTX * 0 FILL ;

: _TLS-CTX>INDEX  ( ctx -- index )
    TLS-CTXS @ - /TLS-CTX / ;

: TLS-RXW@  ( ctx -- workspace )
    _TLS-CTX>INDEX /TLS-RX-WORKSPACE * TLS-RX-WORKSPACES @ + ;

: TLS-RXW.RECORD  ( ctx -- address )
    TLS-RXW@ ;

: TLS-RXW.RETAINED  ( ctx -- address )
    TLS-RXW@ TLS-RX-RECORD-CAPACITY + ;

: TLS-RXW.SERVER-CH  ( ctx -- address )
    TLS-RXW.RETAINED TLS-RX-RETAINED-CAPACITY + ;

: TLS-RXW.SERVER-EXT-BITMAP  ( ctx -- address )
    TLS-RXW.SERVER-CH TLS-SERVER-CH-STRIDE + ;

\ The extension bitmap is dead after TLS-SERVER-PREPARE-HELLO succeeds.  Its
\ one-way phase union then owns the exact pending ciphertext across transport
\ backpressure.  TCP-MSS is already defined by the retained TCP layer.
TCP-MSS CONSTANT TLS-SERVER-PENDING-CAPACITY
TLS-SERVER-PENDING-CAPACITY 7 + -8 AND
CONSTANT TLS-SERVER-PENDING-STRIDE

: TLS-RXW.SERVER-PENDING  ( ctx -- address )
    TLS-RXW.SERVER-EXT-BITMAP ;

: TLS-RXW.SERVER-EMIT-META  ( ctx -- address )
    TLS-RXW.SERVER-PENDING TLS-SERVER-PENDING-STRIDE + ;

: TLS-RXW.SERVER-LEDGER  ( ctx -- address )
    TLS-RXW.SERVER-EXT-BITMAP TLS-SERVER-EXT-BITMAP-CAPACITY + ;

: TLS-RXW.SERVER-META  ( ctx -- address )
    TLS-RXW.SERVER-LEDGER TLS-SERVER-LEDGER-CAPACITY + ;

0   CONSTANT TSM.FLAGS
8   CONSTANT TSM.CH-LEN
16  CONSTANT TSM.CH-FILLED
24  CONSTANT TSM.CRED-H1
32  CONSTANT TSM.CRED-GEN
40  CONSTANT TSM.CHAIN-A
48  CONSTANT TSM.CHAIN-U
56  CONSTANT TSM.CERT-COUNT
64  CONSTANT TSM.CRED-SCHEME
72  CONSTANT TSM.WIRE-LIST-U
80  CONSTANT TSM.FLIGHT-PHASE
88  CONSTANT TSM.PHASE-OFF
96  CONSTANT TSM.CHAIN-OFF
104 CONSTANT TSM.CURRENT-CERT-U
112 CONSTANT TSM.CERT-INDEX
120 CONSTANT TSM.SH-LEN
128 CONSTANT TSM.EE-LEN
136 CONSTANT TSM.CV-LEN
144 CONSTANT TSM.FIN-LEN
152 CONSTANT TSM.TRANSCRIPT-PHASE
160 CONSTANT TSM.GROUP
168 CONSTANT TSM.SIGALGS-OFF
176 CONSTANT TSM.SIGALGS-U
184 CONSTANT TSM.CERT-SIGALGS-OFF
192 CONSTANT TSM.CERT-SIGALGS-U

\ Outbound server-flight state in the post-ClientHello phase union.  Pending
\ state is published last when staging or transport-result publication
\ completes.  The driver claim is nonrecursive and protects the interval in
\ which TLS lock 10 is deliberately released around the transport callback.
0   CONSTANT TSE.DRIVER-CLAIMED
8   CONSTANT TSE.DRIVER-CORE
16  CONSTANT TSE.DRIVER-TASK
24  CONSTANT TSE.PHASE
32  CONSTANT TSE.PENDING-STATE
40  CONSTANT TSE.PENDING-KIND
48  CONSTANT TSE.PENDING-LEN
56  CONSTANT TSE.PENDING-PLAIN-LEN
64  CONSTANT TSE.PENDING-SEQ
72  CONSTANT TSE.SEND-XT
80  CONSTANT TSE.RESULT
88  CONSTANT TSE.THROW
96  CONSTANT TSE.NEXT-PHASE
104 CONSTANT TSE.NEXT-PHASE-OFF
112 CONSTANT TSE.NEXT-CHAIN-OFF
120 CONSTANT TSE.NEXT-CURRENT-CERT-U
128 CONSTANT TSE.NEXT-CERT-INDEX
136 CONSTANT TSE.TCB-SEAL
144 CONSTANT TSE.TCB-GEN-SEAL
152 CONSTANT /TLS-SERVER-EMIT-META

\ Inbound client-flight state follows the emitter metadata in the same
\ one-way post-ClientHello phase union.  Keeping it outside the emitter's
\ pending lane and metadata preserves the completed phase marker used by
\ lifecycle gates while giving rejected early data connection-owned
\ accounting.  Record and Finished fragments use the existing per-context
\ RECORD and RETAINED lanes rather than another allocation.
: TLS-RXW.SERVER-INGRESS-META  ( ctx -- address )
    TLS-RXW.SERVER-EMIT-META /TLS-SERVER-EMIT-META + ;

0  CONSTANT TSI.STATE
8  CONSTANT TSI.EARLY-BUDGET
16 CONSTANT TSI.EARLY-USED
24 CONSTANT TSI.EARLY-OPEN
32 CONSTANT TSI.TERMINAL-PROGRESS
40 CONSTANT TSI.TERMINAL-DESC
48 CONSTANT TSI.TERMINAL-IOR
56 CONSTANT TSI.PEER-ALERT-LEVEL
64 CONSTANT /TLS-SERVER-INGRESS-META

0 CONSTANT TLS-SERVER-INGRESS-IDLE
1 CONSTANT TLS-SERVER-INGRESS-READY
2 CONSTANT TLS-SERVER-INGRESS-COMPLETE
3 CONSTANT TLS-SERVER-INGRESS-TERMINAL-PENDING
4 CONSTANT TLS-SERVER-INGRESS-TERMINAL-COMPLETE

0 CONSTANT TLS-SERVER-INGRESS-NONE
1 CONSTANT TLS-SERVER-INGRESS-RECORD
2 CONSTANT TLS-SERVER-INGRESS-FINISHED
3 CONSTANT TLS-SERVER-INGRESS-SEND-FATAL
4 CONSTANT TLS-SERVER-INGRESS-SEND-CLOSE
5 CONSTANT TLS-SERVER-INGRESS-PEER-ALERT

0 CONSTANT TLS-SERVER-DISPOSITION-NONE
1 CONSTANT TLS-SERVER-DISPOSITION-COMPLETE

0 CONSTANT TLS-SERVER-EMIT-PHASE-NONE
1 CONSTANT TLS-SERVER-EMIT-PHASE-SH
2 CONSTANT TLS-SERVER-EMIT-PHASE-EE
3 CONSTANT TLS-SERVER-EMIT-PHASE-CERT-HEADER
4 CONSTANT TLS-SERVER-EMIT-PHASE-CERT-ENTRY-HEADER
5 CONSTANT TLS-SERVER-EMIT-PHASE-CERT-DER
6 CONSTANT TLS-SERVER-EMIT-PHASE-CERT-ENTRY-EXT
7 CONSTANT TLS-SERVER-EMIT-PHASE-CV-MESSAGE
8 CONSTANT TLS-SERVER-EMIT-PHASE-FIN-MESSAGE
9 CONSTANT TLS-SERVER-EMIT-PHASE-APP-CUTOVER
10 CONSTANT TLS-SERVER-EMIT-PHASE-FINISHED

0 CONSTANT TLS-SERVER-PENDING-EMPTY
1 CONSTANT TLS-SERVER-PENDING-READY
2 CONSTANT TLS-SERVER-PENDING-RESULT

0 CONSTANT TLS-SERVER-PENDING-PLAINTEXT
1 CONSTANT TLS-SERVER-PENDING-PROTECTED

0 CONSTANT TLS-SERVER-EMIT-NONE
1 CONSTANT TLS-SERVER-EMIT-RECORD
2 CONSTANT TLS-SERVER-EMIT-COMPLETE

-2 CONSTANT _TSSE-RESULT-BUSY

1 CONSTANT TSMF-CRED-PINNED
2 CONSTANT TSMF-CLIENT-HELLO-VALID
4 CONSTANT TSMF-EARLY-DATA-OFFERED
8 CONSTANT TSMF-CERT-SIG-FALLBACK
16 CONSTANT TSMF-CERT-SIG-SHA1

: _TLS-SERVER-EMIT-UNION-WIPE  ( ctx -- )
    TLS-RXW.SERVER-EXT-BITMAP TLS-SERVER-EXT-BITMAP-CAPACITY 0 FILL ;

: _TLS-SERVER-EMIT-INIT  ( ctx -- )
    DUP _TLS-SERVER-EMIT-UNION-WIPE
    DUP TLS-RXW.SERVER-EMIT-META >R
    DUP TLS-CTX.TCB @ R@ TSE.TCB-SEAL + !
    TLS-CTX.TCB-GENERATION @ R@ TSE.TCB-GEN-SEAL + !
    TLS-SERVER-EMIT-PHASE-SH R> TSE.PHASE + ! ;

0   CONSTANT TSL.SH
122 CONSTANT TSL.EE
390 CONSTANT TSL.CV
470 CONSTANT TSL.FIN

\ Deterministic compact server messages retained across flight backpressure.
\ ServerHello occupies [0,122); EncryptedExtensions starts at 122.
122 CONSTANT TLS-SERVER-SH-MAX
268 CONSTANT TLS-SERVER-EE-MAX
80 CONSTANT TLS-SERVER-CV-MAX
40 CONSTANT TLS-SERVER-FIN-MAX

\ Prepared-flight and replay markers are scalar protocol state, not capacity
\ limits.  Later stages extend these enums as additional immutable messages
\ become ready for the same upper driver.
0 CONSTANT TLS-SERVER-FLIGHT-NONE
1 CONSTANT TLS-SERVER-FLIGHT-SERVER-HELLO
2 CONSTANT TLS-SERVER-FLIGHT-COMPLETE
0 CONSTANT TLS-SERVER-TRANSCRIPT-NONE
1 CONSTANT TLS-SERVER-TRANSCRIPT-CH-SH
2 CONSTANT TLS-SERVER-TRANSCRIPT-SERVER-FINISHED

: _TLS-SERVER-PINNED?  ( ctx -- flag )
    DUP TLS-CTX-MEMBER? 0= IF DROP 0 EXIT THEN
    DUP TLS-CTX.ROLE @ TLS-ROLE-SERVER =
    SWAP TLS-RXW.SERVER-META TSM.FLAGS + @
    TSMF-CRED-PINNED AND 0<> AND ;

: _TLS-ANY-CONTEXT-LIVE?  ( -- flag )
    TLS-CTXS @ 0= IF 0 EXIT THEN
    TLS-MAX-CTX 0 DO
        I TLS-CTX@ DUP TLS-CTX.STATE @ TLSS-NONE <>
        OVER TLS-CTX.TCB @ 0<> OR
        OVER TLS-CTX.TCB-GENERATION @ 0<> OR
        OVER TLS-CTX.SOCKET-OWNER @ 0<> OR
        SWAP _TLS-SERVER-PINNED? OR IF -1 UNLOOP EXIT THEN
    LOOP 0 ;

\ A reset must not sever a plain descriptor, passive reservation, or queued
\ child from its only transport incarnation.  Generations intentionally
\ survive TCB-INIT and therefore do not by themselves make a slot live.
: _TCP-ANY-TCB-LIVE?  ( -- flag )
    TCP-TCBS @ 0= IF 0 EXIT THEN
    /TCP-MAX-CONN 0 DO
        I TCB-N
        DUP TCB.STATE @ TCPS-CLOSED <>
        OVER TCB.OWNER @ 0<> OR
        OVER TCB.AUTH-STATE @ TCP-AUTH-NONE <> OR
        OVER TCB.PARENT-H1 @ 0<> OR
        OVER TCB.PARENT-GEN @ 0<> OR
        OVER TCB.AQ-COUNT @ 0<> OR
        OVER TCB.AQ-RESERVED @ 0<> OR
        SWAP DROP IF -1 UNLOOP EXIT THEN
    LOOP 0 ;

\ This remains a test/load utility, but it may not orphan a live TCP/TLS
\ transport or the only metadata for a pinned server credential.  Hold TLS
\ and then NET while checking both tables and keep NET through the reset, so
\ no plain or protected publication can race between admission and erasure.
: (TCP-INIT-ALL-CHECKED)  ( -- )
    _TLS-ANY-CONTEXT-LIVE? _TCP-ANY-TCB-LIVE? OR IF
        NET-E-TABLES-LIVE THROW
    THEN
    (TCP-INIT-ALL) ;

: TCP-INIT-ALL  ( -- )
    TLS-OWNER-TRY DUP IF THROW THEN DROP
    NET-TX-ACQUIRE
    ['] (TCP-INIT-ALL-CHECKED) CATCH >R
    NET-TX-RELEASE
    TLS-OWNER-RELEASE
    R> ?DUP IF THROW THEN ;

: TLS-SERVER-WORKSPACE-WIPE  ( ctx -- )
    DUP _TLS-SERVER-PROTOCOL-OWNED? IF DROP EXIT THEN
    DUP _TLS-SERVER-PINNED? IF DROP EXIT THEN
    TLS-RXW.SERVER-CH
    TLS-SERVER-CH-STRIDE TLS-SERVER-EXT-BITMAP-CAPACITY +
    TLS-SERVER-LEDGER-CAPACITY + TLS-SERVER-META-CAPACITY +
    0 FILL ;

: _TLS-RX-WIPE-RAW  ( ctx -- )
    DUP TLS-RXW@ /TLS-RX-WORKSPACE 0 FILL
    DUP TLS-CTX.RX-REC-LEN 0 SWAP !
    DUP TLS-CTX.RX-REC-ERROR 0 SWAP !
    DUP TLS-CTX.RX-HS-LEN 0 SWAP !
    DUP TLS-CTX.RX-HS-ERROR 0 SWAP !
    DUP TLS-CTX.APP-OFF 0 SWAP !
    TLS-CTX.APP-LEN 0 SWAP ! ;

: (TLS-RX-WIPE)  ( ctx -- )
    DUP _TLS-SERVER-PROTOCOL-OWNED? IF DROP EXIT THEN
    _TLS-RX-WIPE-RAW ;

: TLS-RX-WIPE  ( ctx -- )
    DUP _TLS-SERVER-PROTOCOL-OWNED? IF DROP EXIT THEN
    DUP _TLS-SERVER-PINNED? IF DROP EXIT THEN
    _TLS-RX-WIPE-RAW ;

VARIABLE _TSPR-CTX
VARIABLE _TSPR-META
VARIABLE _TSPR-IOR

: _TLS-SERVER-PIN-CLEAR  ( -- )
    _TSPR-META @ TSM.FLAGS + DUP @
    TSMF-CRED-PINNED INVERT AND SWAP !
    _TSPR-META @ TSM.CRED-H1 +
    TSM.WIRE-LIST-U TSM.CRED-H1 - 1 CELLS + 0 FILL ;

: _TLS-SERVER-PIN-RELEASE-FINISH  ( credential-ior -- credential-ior )
    DUP _TSPR-IOR ! IF _TSPR-IOR @ EXIT THEN
    _TLS-SERVER-PIN-CLEAR TLS-CREDENTIAL-OK ;

\ Release the immutable credential lease before erasing its only handle.
\ An unsuccessful release deliberately leaves every metadata byte intact so
\ close/abort can retry without leaking or guessing at lower ownership.
: _TLS-SERVER-PIN-RELEASE  ( ctx -- credential-ior )
    DUP _TLS-SERVER-DRIVER-ACTIVE? IF
        DROP TLS-CREDENTIAL-E-BUSY EXIT
    THEN
    DUP _TLS-SERVER-PINNED? 0= IF DROP TLS-CREDENTIAL-OK EXIT THEN
    DUP _TSPR-CTX ! TLS-RXW.SERVER-META _TSPR-META !
    _TSPR-META @ TSM.CRED-H1 + @
    _TSPR-META @ TSM.CRED-GEN + @ _TC-UNPIN
    _TLS-SERVER-PIN-RELEASE-FINISH ;

\ The publication transaction already owns credential lock 11 and must not
\ mistake that authority for contention in the depthless public unpin path.
: _TLS-SERVER-PIN-RELEASE-LOCKED  ( ctx -- credential-ior )
    DUP _TLS-SERVER-DRIVER-ACTIVE? IF
        DROP TLS-CREDENTIAL-E-BUSY EXIT
    THEN
    DUP _TLS-SERVER-PINNED? 0= IF DROP TLS-CREDENTIAL-OK EXIT THEN
    DUP _TSPR-CTX ! TLS-RXW.SERVER-META _TSPR-META !
    _TSPR-META @ TSM.CRED-H1 + @
    _TSPR-META @ TSM.CRED-GEN + @ _TC-UNPIN-LOCKED
    _TLS-SERVER-PIN-RELEASE-FINISH ;

: _TLS-CREDENTIAL-IOR>TLS  ( credential-ior -- tls-ior )
    DUP TLS-CREDENTIAL-OK = IF EXIT THEN
    TLS-CREDENTIAL-E-BUSY = IF TLS-E-BUSY ELSE TLS-E-STATE THEN ;

VARIABLE _TSCB-CTX
VARIABLE _TSCB-H1
VARIABLE _TSCB-GEN
VARIABLE _TSCB-ALPN
VARIABLE _TSCB-ALPN-U
VARIABLE _TSCB-META
VARIABLE _TSCB-CHAIN-A
VARIABLE _TSCB-CHAIN-U
VARIABLE _TSCB-CERT-COUNT
VARIABLE _TSCB-SCHEME
VARIABLE _TSCB-IOR

: _TLS-PURE-RANGES-OVERLAP?  ( a a-u b b-u -- flag )
    2DUP + 4 PICK SWAP U<
    4 PICK 4 PICK + 3 PICK SWAP U< AND
    NIP NIP NIP NIP ;

: _TLS-PURE-CTX-MEMBER?  ( ctx -- flag )
    TLS-CTXS @ DUP 0= IF 2DROP 0 EXIT THEN
    2DUP U< IF 2DROP 0 EXIT THEN
    - DUP /TLS-CTX MOD 0= SWAP /TLS-CTX TLS-MAX-CTX * U< AND ;

: (_TLS-SERVER-FLIGHT-ACTIVE?)  ( ctx -- flag )
    DUP _TLS-PURE-CTX-MEMBER? 0= IF DROP 0 EXIT THEN
    DUP TLS-CTX.ROLE @ TLS-ROLE-SERVER =
    OVER TLS-RXW.SERVER-META TSM.FLIGHT-PHASE + @
    TLS-SERVER-FLIGHT-COMPLETE = AND
    OVER TLS-RXW.SERVER-EMIT-META TSE.PHASE + @
    DUP TLS-SERVER-EMIT-PHASE-SH >=
    SWAP TLS-SERVER-EMIT-PHASE-FINISHED < AND AND
    SWAP DROP ;
' (_TLS-SERVER-FLIGHT-ACTIVE?) IS _TLS-SERVER-FLIGHT-ACTIVE?

: (_TLS-SERVER-INGRESS-ACTIVE?)  ( ctx -- flag )
    DUP _TLS-PURE-CTX-MEMBER? 0= IF DROP 0 EXIT THEN
    DUP TLS-CTX.ROLE @ TLS-ROLE-SERVER =
    OVER TLS-RXW.SERVER-META TSM.FLIGHT-PHASE + @
    TLS-SERVER-FLIGHT-COMPLETE = AND
    SWAP TLS-RXW.SERVER-EMIT-META TSE.PHASE + @
    TLS-SERVER-EMIT-PHASE-FINISHED = AND ;
' (_TLS-SERVER-INGRESS-ACTIVE?) IS _TLS-SERVER-INGRESS-ACTIVE?

: (_TLS-SERVER-DRIVER-ACTIVE?)  ( ctx -- flag )
    DUP _TLS-SERVER-FLIGHT-ACTIVE? 0= IF DROP 0 EXIT THEN
    TLS-RXW.SERVER-EMIT-META TSE.DRIVER-CLAIMED + @ 0<> ;
' (_TLS-SERVER-DRIVER-ACTIVE?) IS _TLS-SERVER-DRIVER-ACTIVE?

: _TLS-PURE-SERVER-PINNED?  ( ctx -- flag )
    DUP _TLS-PURE-CTX-MEMBER? 0= IF DROP 0 EXIT THEN
    DUP TLS-CTX.ROLE @ TLS-ROLE-SERVER =
    SWAP TLS-RXW.SERVER-META TSM.FLAGS + @
    TSMF-CRED-PINNED AND 0<> AND ;

: _TSCB-INPUT-ALIASES-SCRATCH?  ( addr len -- flag )
    DUP 0= IF 2DROP 0 EXIT THEN
    2DUP TLS-OWNER-CORE TLS-OWNER-DEPTH 1 CELLS + TLS-OWNER-CORE -
    _TLS-PURE-RANGES-OVERLAP? IF 2DROP -1 EXIT THEN
    2DUP _TCM-CTX 1 CELLS _TLS-PURE-RANGES-OVERLAP?
    IF 2DROP -1 EXIT THEN
    2DUP _TRO-A _TRO-B-U 1 CELLS + _TRO-A -
    _TLS-PURE-RANGES-OVERLAP? IF 2DROP -1 EXIT THEN
    2DUP _TSCB-CTX _TSCB-IOR 1 CELLS + _TSCB-CTX -
    _TLS-PURE-RANGES-OVERLAP? IF 2DROP -1 EXIT THEN
    2DUP _TAC-CTX _TAC-LEN 1 CELLS + _TAC-CTX -
    _TLS-PURE-RANGES-OVERLAP? IF 2DROP -1 EXIT THEN
    2DROP 0 ;

: _TSCB-PUBLIC-PREFLIGHT  ( alpn-a alpn-u -- ior )
    DUP 0< OVER TLS-ALPN-NAME-MAX > OR IF
        2DROP TLS-E-ALPN-CONFIG EXIT
    THEN
    DUP 0> IF
        OVER 0= IF 2DROP TLS-E-ALPN-CONFIG EXIT THEN
        2DUP CALLER-SPAN-STATUS IF 2DROP TLS-E-ALPN-CONFIG EXIT THEN
        2DUP _TSCB-INPUT-ALIASES-SCRATCH? IF
            2DROP TLS-E-ALPN-CONFIG EXIT
        THEN
    THEN
    2DROP TLS-E-OK ;

: _TLS-SERVER-BEGIN-VALIDATE  ( -- ior )
    _TSCB-CTX @ _TLS-PURE-CTX-MEMBER? 0= IF TLS-E-STATE EXIT THEN
    _TSCB-CTX @ TLS-CTX.STATE @ TLSS-NONE <>
    _TSCB-CTX @ TLS-CTX.ROLE @ TLS-ROLE-NONE <> OR
    _TSCB-CTX @ TLS-CTX.TCB @ 0<> OR
    _TSCB-CTX @ TLS-CTX.TCB-GENERATION @ 0<> OR
    _TSCB-CTX @ TLS-CTX.SOCKET-OWNER @ 0<> OR
    _TSCB-CTX @ _TLS-SERVER-PINNED? OR IF TLS-E-STATE EXIT THEN
    _TSCB-ALPN-U @ DUP 0< SWAP TLS-ALPN-NAME-MAX > OR IF
        TLS-E-ALPN-CONFIG EXIT
    THEN
    _TSCB-ALPN-U @ 0> IF
        _TSCB-ALPN @ 0= IF TLS-E-ALPN-CONFIG EXIT THEN
        _TSCB-ALPN @ _TSCB-ALPN-U @ CALLER-SPAN-STATUS IF
            TLS-E-ALPN-CONFIG EXIT
        THEN
        _TSCB-ALPN @ _TSCB-ALPN-U @ _TSCB-INPUT-ALIASES-SCRATCH? IF
            TLS-E-ALPN-CONFIG EXIT
        THEN
        _TSCB-ALPN @ _TSCB-ALPN-U @
        _TSCB-CTX @ /TLS-CTX _TLS-PURE-RANGES-OVERLAP? IF
            TLS-E-ALPN-CONFIG EXIT
        THEN
        _TSCB-ALPN @ _TSCB-ALPN-U @
        _TSCB-CTX @ TLS-RXW@ /TLS-RX-WORKSPACE
        _TLS-PURE-RANGES-OVERLAP? IF TLS-E-ALPN-CONFIG EXIT THEN
    THEN
    TLS-E-OK ;

: _TLS-SERVER-BEGIN-FAIL  ( ior -- ior )
    >R _TSCB-CTX @ (TLS-RX-WIPE)
    _TSCB-CTX @ (TLS-CTX-RELEASE) R> ;

\ Initialize one unbound server-role context for deterministic handshake
\ work.  The secure-accept boundary composes this transaction with the exact
\ accepted child; no persistent listener policy is hidden here.
: _TSCB-BEGIN-PREPARE
    ( ctx credential-h1 credential-gen alpn-a alpn-u -- ior )
    _TSCB-ALPN-U ! _TSCB-ALPN ! _TSCB-GEN ! _TSCB-H1 ! _TSCB-CTX !
    _TLS-SERVER-BEGIN-VALIDATE DUP IF EXIT THEN DROP
    _TSCB-CTX @ (TLS-RX-WIPE)
    _TSCB-CTX @ TLS-CTX-CLAIM 0= IF TLS-E-STATE EXIT THEN
    _TSCB-CTX @ _TSCB-ALPN @ _TSCB-ALPN-U @
    (TLS-ALPN-CONFIGURE) DUP IF _TLS-SERVER-BEGIN-FAIL EXIT THEN DROP
    TLS-E-OK ;

: _TSCB-PIN-PUBLISH
    ( chain-a chain-u cert-count scheme credential-ior -- ior )
    _TSCB-IOR ! _TSCB-SCHEME ! _TSCB-CERT-COUNT !
    _TSCB-CHAIN-U ! _TSCB-CHAIN-A !
    _TSCB-IOR @ DUP IF _TLS-SERVER-BEGIN-FAIL EXIT THEN DROP
    _TSCB-CTX @ TLS-RXW.SERVER-META _TSCB-META !
    _TSCB-H1 @ _TSCB-META @ TSM.CRED-H1 + !
    _TSCB-GEN @ _TSCB-META @ TSM.CRED-GEN + !
    _TSCB-CHAIN-A @ _TSCB-META @ TSM.CHAIN-A + !
    _TSCB-CHAIN-U @ _TSCB-META @ TSM.CHAIN-U + !
    _TSCB-CERT-COUNT @ _TSCB-META @ TSM.CERT-COUNT + !
    _TSCB-SCHEME @ _TSCB-META @ TSM.CRED-SCHEME + !
    _TSCB-CHAIN-U @ _TSCB-CERT-COUNT @ 5 * +
    _TSCB-META @ TSM.WIRE-LIST-U + !
    TSMF-CRED-PINNED _TSCB-META @ TSM.FLAGS + !
    TLS-ROLE-SERVER _TSCB-CTX @ TLS-CTX.ROLE !
    TLS-HELLO-STANDARD _TSCB-CTX @ TLS-CTX.HELLO-PROFILE !
    TLS-E-OK _TSCB-CTX @ TLS-CTX.ERROR !
    TLSH-SERVER-WAIT-CLIENT-HELLO _TSCB-CTX @ TLS-CTX.HS-STATE !
    TLSS-HANDSHAKE _TSCB-CTX @ TLS-CTX.STATE !
    TLS-E-OK ;

: (TLS-SERVER-CONTEXT-BEGIN)
    ( ctx credential-h1 credential-gen alpn-a alpn-u -- ior )
    _TSCB-BEGIN-PREPARE DUP IF EXIT THEN DROP
    _TSCB-H1 @ _TSCB-GEN @ _TC-PIN-BORROW _TSCB-PIN-PUBLISH ;

\ Secure accept already owns TLS and credential locks while listener policy is
\ stable under NET.  This sibling keeps that canonical lock order intact by
\ borrowing the configured credential through the already-held locked body.
: _TLS-SERVER-CONTEXT-BEGIN-LOCKED
    ( ctx credential-h1 credential-gen alpn-a alpn-u -- ior )
    _TSCB-BEGIN-PREPARE DUP IF EXIT THEN DROP
    _TSCB-H1 @ _TSCB-GEN @ _TC-PIN-BORROW-LOCKED
    DUP IF _TLS-CREDENTIAL-IOR>TLS THEN
    _TSCB-PIN-PUBLISH ;

: TLS-SERVER-CONTEXT-BEGIN
    ( ctx credential-h1 credential-gen alpn-a alpn-u -- ctx-generation ior )
    4 PICK _TLS-PURE-CTX-MEMBER? 0= IF
        2DROP 2DROP DROP 0 TLS-E-STATE EXIT
    THEN
    4 PICK TLS-CTX.STATE @ TLSS-NONE <> IF
        2DROP 2DROP DROP 0 TLS-E-STATE EXIT
    THEN
    4 PICK TLS-CTX.ROLE @ TLS-ROLE-NONE <> IF
        2DROP 2DROP DROP 0 TLS-E-STATE EXIT
    THEN
    4 PICK TLS-CTX.TCB @ 0<> IF
        2DROP 2DROP DROP 0 TLS-E-STATE EXIT
    THEN
    4 PICK TLS-CTX.TCB-GENERATION @ 0<> IF
        2DROP 2DROP DROP 0 TLS-E-STATE EXIT
    THEN
    4 PICK TLS-CTX.SOCKET-OWNER @ 0<> IF
        2DROP 2DROP DROP 0 TLS-E-STATE EXIT
    THEN
    4 PICK _TLS-PURE-SERVER-PINNED? IF
        2DROP 2DROP DROP 0 TLS-E-STATE EXIT
    THEN
    2DUP _TSCB-PUBLIC-PREFLIGHT DUP IF
        >R 2DROP 2DROP DROP 0 R> EXIT
    THEN DROP
    TLS-OWNER-TRY IF 2DROP 2DROP DROP 0 TLS-E-BUSY EXIT THEN
    (TLS-SERVER-CONTEXT-BEGIN) >R
    R@ IF 0 ELSE _TSCB-CTX @ TLS-CTX.GENERATION @ THEN
    TLS-OWNER-RELEASE R> ;

: _TLS-SERVER-CONTEXT-FREE?  ( ctx -- flag )
    DUP _TLS-PURE-CTX-MEMBER? 0= IF DROP 0 EXIT THEN
    DUP TLS-CTX-CLAIMED? 0=
    OVER TLS-CTX.STATE @ TLSS-NONE = AND
    OVER TLS-CTX.ROLE @ TLS-ROLE-NONE = AND
    OVER TLS-CTX.TCB @ 0= AND
    OVER TLS-CTX.TCB-GENERATION @ 0= AND
    OVER TLS-CTX.SOCKET-OWNER @ 0= AND
    SWAP _TLS-PURE-SERVER-PINNED? 0= AND ;

: _TLS-SERVER-CONTEXT-FREE@  ( -- ctx | 0 )
    TLS-MAX-CTX 0 DO
        I TLS-CTX@ DUP _TLS-SERVER-CONTEXT-FREE? IF UNLOOP EXIT THEN
        DROP
    LOOP 0 ;

VARIABLE _TSAA-CTX
VARIABLE _TSAA-CTX-GEN
VARIABLE _TSAA-LISTENER
VARIABLE _TSAA-LISTENER-GEN
VARIABLE _TSAA-LISTENER-OWNER
VARIABLE _TSAA-TCB
VARIABLE _TSAA-TCB-GEN

: _TSAA-WIPE  ( -- )
    0 _TSAA-CTX ! 0 _TSAA-CTX-GEN !
    0 _TSAA-LISTENER ! 0 _TSAA-LISTENER-GEN !
    0 _TSAA-LISTENER-OWNER ! 0 _TSAA-TCB ! 0 _TSAA-TCB-GEN ! ;

: _TSAA-CONTEXT-READY?  ( ctx -- flag )
    DUP _TLS-PURE-CTX-MEMBER? 0= IF DROP 0 EXIT THEN
    DUP TLS-CTX-CLAIMED?
    OVER TLS-CTX.STATE @ TLSS-HANDSHAKE = AND
    OVER TLS-CTX.ROLE @ TLS-ROLE-SERVER = AND
    OVER TLS-CTX.HS-STATE @ TLSH-SERVER-WAIT-CLIENT-HELLO = AND
    OVER TLS-CTX.ERROR @ TLS-E-OK = AND
    OVER TLS-CTX.HELLO-PROFILE @ TLS-HELLO-STANDARD = AND
    OVER TLS-CTX.SUITE @ 0= AND
    OVER TLS-CTX.HASH-ID @ 0= AND
    OVER TLS-CTX.PEER-AUTH @ 0= AND
    OVER TLS-CTX.WR-SEQ @ 0= AND
    OVER TLS-CTX.RD-SEQ @ 0= AND
    OVER TLS-CTX.CLOSE-PHASE @ TLS-CLOSE-NONE = AND
    OVER TLS-CTX.TCB @ 0= AND
    OVER TLS-CTX.TCB-GENERATION @ 0= AND
    OVER TLS-CTX.SOCKET-OWNER @ 0= AND
    OVER _TLS-SERVER-PINNED? AND
    OVER _TLS-SERVER-PROTOCOL-OWNED? 0= AND
    OVER _TLS-SERVER-DRIVER-ACTIVE? 0= AND
    SWAP DROP ;

: _TSAA-TRANSPORT-IOR>TLS  ( tcp-ior -- tls-ior )
    TCP-ACCEPT-E-EMPTY = IF TLS-E-WOULD-BLOCK ELSE TLS-E-TRANSPORT THEN ;

\ Atomically transfer one exact queued child into a prepared raw server
\ context.  (TCP-ACCEPT-CLAIM) has already attached the child to CTX, so the
\ only successful post-pop operations are publication of the same child and
\ generation in the reciprocal TLS fields.  Requires TLS owner, then NET.
: (TLS-SERVER-ACCEPT-ATTACH)
    ( ctx ctx-gen listener listener-gen listener-owner -- ior )
    _TSAA-LISTENER-OWNER ! _TSAA-LISTENER-GEN !
    _TSAA-LISTENER ! _TSAA-CTX-GEN ! _TSAA-CTX !
    _TSAA-CTX @ _TSAA-CONTEXT-READY? 0= IF TLS-E-STATE EXIT THEN
    _TSAA-CTX-GEN @ DUP 0= IF DROP TLS-E-STATE EXIT THEN
    _TSAA-CTX @ TLS-CTX.GENERATION @ <> IF TLS-E-STATE EXIT THEN
    _TSAA-LISTENER @ _TSAA-LISTENER-GEN @
    _TSAA-LISTENER-OWNER @ _TSAA-CTX @ (TCP-ACCEPT-CLAIM)
    DUP IF
        >R 2DROP R> _TSAA-TRANSPORT-IOR>TLS EXIT
    THEN DROP
    _TSAA-TCB-GEN ! _TSAA-TCB !
    _TSAA-TCB @ _TSAA-CTX @ TLS-CTX.TCB !
    _TSAA-TCB-GEN @ _TSAA-CTX @ TLS-CTX.TCB-GENERATION !
    TLS-E-OK ;

: TLS-SERVER-ACCEPT-ATTACH
    ( ctx ctx-gen listener listener-gen listener-owner -- ior )
    NET-TX-OWNER-DEPTH @ 0> _NET-TX-OWNER? AND IF
        2DROP 2DROP DROP TLS-E-BUSY EXIT
    THEN
    TLS-OWNER-TRY IF 2DROP 2DROP DROP TLS-E-BUSY EXIT THEN
    NET-TX-TRY IF
        2DROP 2DROP DROP TLS-OWNER-RELEASE TLS-E-BUSY EXIT
    THEN
    ['] (TLS-SERVER-ACCEPT-ATTACH) CATCH >R
    _TSAA-WIPE
    NET-TX-RELEASE
    TLS-OWNER-RELEASE
    R> ?DUP IF THROW THEN ;

\ --- Atomic TLS 1.3 ClientHello admission ---
\ The parser consumes the complete handshake message, without a record
\ header.  Its input lane is context-owned XMEM so the protocol's complete
\ uint16 cipher-suite and extension vectors remain admissible.  Selection is
\ staged in owner-serialized scratch and published only after the entire
\ duplicate-proved extension walk and all cross-extension checks succeed.

0  CONSTANT TLS-CH-EXT-SERVER-NAME
10 CONSTANT TLS-CH-EXT-SUPPORTED-GROUPS
13 CONSTANT TLS-CH-EXT-SIGNATURE-ALGORITHMS
16 CONSTANT TLS-CH-EXT-ALPN
41 CONSTANT TLS-CH-EXT-PRE-SHARED-KEY
42 CONSTANT TLS-CH-EXT-EARLY-DATA
43 CONSTANT TLS-CH-EXT-SUPPORTED-VERSIONS
44 CONSTANT TLS-CH-EXT-COOKIE
45 CONSTANT TLS-CH-EXT-PSK-KEY-EXCHANGE-MODES
50 CONSTANT TLS-CH-EXT-SIGNATURE-ALGORITHMS-CERT
51 CONSTANT TLS-CH-EXT-KEY-SHARE

VARIABLE _TPCH-CTX
VARIABLE _TPCH-META
VARIABLE _TPCH-LEN
VARIABLE _TPCH-P
VARIABLE _TPCH-REM
VARIABLE _TPCH-VEC-P
VARIABLE _TPCH-VEC-U
VARIABLE _TPCH-COMP-P
VARIABLE _TPCH-COMP-U
VARIABLE _TPCH-EXT-TYPE
VARIABLE _TPCH-EXT-U
VARIABLE _TPCH-ALERT
VARIABLE _TPCH-HAVE-SUITE
VARIABLE _TPCH-HAVE-VERSIONS
VARIABLE _TPCH-HAVE-TLS13
VARIABLE _TPCH-HAVE-GROUPS
VARIABLE _TPCH-HAVE-X25519-GROUP
VARIABLE _TPCH-GROUPS-P
VARIABLE _TPCH-GROUPS-U
VARIABLE _TPCH-HAVE-KEY-SHARE
VARIABLE _TPCH-SHARES-P
VARIABLE _TPCH-SHARES-U
VARIABLE _TPCH-HAVE-X25519-SHARE
VARIABLE _TPCH-HAVE-SIGALGS
VARIABLE _TPCH-HAVE-SIGNATURE
VARIABLE _TPCH-SIGALGS-P
VARIABLE _TPCH-SIGALGS-U
VARIABLE _TPCH-CERT-SIGALGS-P
VARIABLE _TPCH-CERT-SIGALGS-U
VARIABLE _TPCH-HAVE-ALPN
VARIABLE _TPCH-HAVE-ALPN-MATCH
VARIABLE _TPCH-SEEN-PSK
VARIABLE _TPCH-PSK-P
VARIABLE _TPCH-PSK-U
VARIABLE _TPCH-HAVE-PSK-MODES
VARIABLE _TPCH-EARLY-DATA
CREATE _TPCH-SHARE 32 ALLOT
CREATE _TPCH-SNI-TYPES 32 ALLOT

VARIABLE _TPBM-TYPE
VARIABLE _TPBM-A
VARIABLE _TPBM-MASK

: _TPCH-BITMAP-WIPE  ( -- )
    _TPCH-CTX @ TLS-RXW.SERVER-EXT-BITMAP
    TLS-SERVER-EXT-BITMAP-CAPACITY 0 FILL ;

\ Return true when a uint16 value was already present; otherwise mark it.
: _TPCH-BIT-SEEN?  ( type -- seen )
    _TPBM-TYPE !
    _TPCH-CTX @ TLS-RXW.SERVER-EXT-BITMAP _TPBM-A !
    1 _TPBM-TYPE @ 7 AND LSHIFT _TPBM-MASK !
    _TPBM-A @ _TPBM-TYPE @ 3 RSHIFT + DUP C@
    _TPBM-MASK @ AND IF DROP -1 EXIT THEN
    DUP C@ _TPBM-MASK @ OR SWAP C! 0 ;

: _TPCH-CANDIDATES-WIPE  ( -- )
    0 _TPCH-HAVE-SUITE !
    0 _TPCH-HAVE-VERSIONS ! 0 _TPCH-HAVE-TLS13 !
    0 _TPCH-HAVE-GROUPS ! 0 _TPCH-HAVE-X25519-GROUP !
    0 _TPCH-GROUPS-P ! 0 _TPCH-GROUPS-U !
    0 _TPCH-HAVE-KEY-SHARE ! 0 _TPCH-SHARES-P ! 0 _TPCH-SHARES-U !
    0 _TPCH-HAVE-X25519-SHARE !
    0 _TPCH-HAVE-SIGALGS ! 0 _TPCH-HAVE-SIGNATURE !
    0 _TPCH-SIGALGS-P ! 0 _TPCH-SIGALGS-U !
    0 _TPCH-CERT-SIGALGS-P ! 0 _TPCH-CERT-SIGALGS-U !
    0 _TPCH-HAVE-ALPN ! 0 _TPCH-HAVE-ALPN-MATCH !
    0 _TPCH-SEEN-PSK ! 0 _TPCH-PSK-P ! 0 _TPCH-PSK-U !
    0 _TPCH-HAVE-PSK-MODES ! 0 _TPCH-EARLY-DATA !
    0 _TPCH-COMP-P ! 0 _TPCH-COMP-U !
    _TPCH-SHARE 32 0 FILL
    _TPCH-SNI-TYPES 32 0 FILL ;

: _TPCH-RETURN  ( alert -- alert )
    _TPCH-ALERT ! _TPCH-BITMAP-WIPE _TPCH-CANDIDATES-WIPE
    _TPCH-ALERT @ ;

: _TPCH-SKIP?  ( u -- flag )
    DUP 0< IF DROP 0 EXIT THEN
    DUP _TPCH-REM @ U> IF DROP 0 EXIT THEN
    DUP _TPCH-P +! NEGATE _TPCH-REM +! -1 ;

VARIABLE _TPSM-P
VARIABLE _TPSM-REM
VARIABLE _TPSM-WANT
VARIABLE _TPSM-FOUND

: _TPCH-U16-CONTAINS?  ( a u value -- flag )
    _TPSM-WANT ! _TPSM-REM ! _TPSM-P ! 0 _TPSM-FOUND !
    BEGIN _TPSM-REM @ 2 >= WHILE
        _TPSM-P @ _BE16@ _TPSM-WANT @ = IF -1 _TPSM-FOUND ! THEN
        2 _TPSM-P +! -2 _TPSM-REM +!
    REPEAT
    _TPSM-FOUND @ ;

VARIABLE _TPXE-A
VARIABLE _TPXE-U
VARIABLE _TPXE-P
VARIABLE _TPXE-REM
VARIABLE _TPXE-LEN
VARIABLE _TPXE-N
VARIABLE _TPXE-HOST
VARIABLE _TPXE-TYPE

: _TPCH-EXT-SUPPORTED-VERSIONS  ( -- alert )
    -1 _TPCH-HAVE-VERSIONS !
    _TPXE-U @ 3 < IF TLS-AD-DECODE-ERROR EXIT THEN
    _TPXE-A @ C@ DUP _TPXE-LEN !
    DUP 2 < SWAP 1 AND 0<> OR IF TLS-AD-DECODE-ERROR EXIT THEN
    _TPXE-LEN @ 1+ _TPXE-U @ <> IF TLS-AD-DECODE-ERROR EXIT THEN
    _TPXE-A @ 1+ _TPXE-LEN @ 772 _TPCH-U16-CONTAINS?
    _TPCH-HAVE-TLS13 ! 0 ;

: _TPCH-EXT-SUPPORTED-GROUPS  ( -- alert )
    -1 _TPCH-HAVE-GROUPS !
    _TPXE-U @ 4 < IF TLS-AD-DECODE-ERROR EXIT THEN
    _TPXE-A @ _BE16@ DUP _TPXE-LEN !
    DUP 2 < SWAP 1 AND 0<> OR IF TLS-AD-DECODE-ERROR EXIT THEN
    _TPXE-LEN @ 2 + _TPXE-U @ <> IF TLS-AD-DECODE-ERROR EXIT THEN
    _TPXE-A @ 2 + DUP _TPCH-GROUPS-P !
    _TPXE-LEN @ DUP _TPCH-GROUPS-U !
    TLS-GROUP-X25519 _TPCH-U16-CONTAINS?
    _TPCH-HAVE-X25519-GROUP ! 0 ;

: _TPCH-EXT-SIGNATURE-LIST  ( required -- alert )
    _TPXE-U @ 4 < IF DROP TLS-AD-DECODE-ERROR EXIT THEN
    _TPXE-A @ _BE16@ DUP _TPXE-LEN !
    DUP 2 < SWAP 1 AND 0<> OR IF DROP TLS-AD-DECODE-ERROR EXIT THEN
    _TPXE-LEN @ 2 + _TPXE-U @ <> IF DROP TLS-AD-DECODE-ERROR EXIT THEN
    IF
        -1 _TPCH-HAVE-SIGALGS !
        _TPXE-A @ 2 + DUP _TPCH-SIGALGS-P !
        _TPXE-LEN @ DUP _TPCH-SIGALGS-U !
        TLS-SIG-ECDSA-SECP256R1-SHA256 _TPCH-U16-CONTAINS?
        _TPCH-HAVE-SIGNATURE !
    ELSE
        _TPXE-A @ 2 + _TPCH-CERT-SIGALGS-P !
        _TPXE-LEN @ _TPCH-CERT-SIGALGS-U !
    THEN
    0 ;

: _TPCH-EXT-KEY-SHARE  ( -- alert )
    -1 _TPCH-HAVE-KEY-SHARE !
    _TPXE-U @ 2 < IF TLS-AD-DECODE-ERROR EXIT THEN
    _TPXE-A @ _BE16@ DUP _TPXE-LEN !
    2 + _TPXE-U @ <> IF TLS-AD-DECODE-ERROR EXIT THEN
    _TPXE-A @ 2 + DUP _TPCH-SHARES-P ! _TPXE-P !
    _TPXE-LEN @ DUP _TPCH-SHARES-U ! _TPXE-REM !
    BEGIN _TPXE-REM @ 0> WHILE
        _TPXE-REM @ 4 < IF TLS-AD-DECODE-ERROR EXIT THEN
        _TPXE-P @ 2 + _BE16@ DUP 0= IF DROP TLS-AD-DECODE-ERROR EXIT THEN
        _TPXE-N ! 4 _TPXE-P +! -4 _TPXE-REM +!
        _TPXE-N @ _TPXE-REM @ U> IF TLS-AD-DECODE-ERROR EXIT THEN
        _TPXE-N @ DUP _TPXE-P +! NEGATE _TPXE-REM +!
    REPEAT 0 ;

: _TPCH-EXT-ALPN  ( -- alert )
    -1 _TPCH-HAVE-ALPN !
    _TPXE-U @ 4 < IF TLS-AD-DECODE-ERROR EXIT THEN
    _TPXE-A @ _BE16@ DUP _TPXE-LEN !
    DUP 0= IF DROP TLS-AD-DECODE-ERROR EXIT THEN
    2 + _TPXE-U @ <> IF TLS-AD-DECODE-ERROR EXIT THEN
    _TPXE-A @ 2 + _TPXE-P ! _TPXE-LEN @ _TPXE-REM !
    BEGIN _TPXE-REM @ 0> WHILE
        _TPXE-REM @ 1 < IF TLS-AD-DECODE-ERROR EXIT THEN
        _TPXE-P @ C@ DUP 0= IF DROP TLS-AD-DECODE-ERROR EXIT THEN
        _TPXE-N ! 1 _TPXE-P +! -1 _TPXE-REM +!
        _TPXE-N @ _TPXE-REM @ U> IF TLS-AD-DECODE-ERROR EXIT THEN
        _TPXE-N @ _TPCH-CTX @ TLS-CTX.ALPN-NAME-LEN @ = IF
            _TPXE-P @ _TPCH-CTX @ TLS-CTX.ALPN-NAME _TPXE-N @
            _XC-BYTES= IF -1 _TPCH-HAVE-ALPN-MATCH ! THEN
        THEN
        _TPXE-N @ DUP _TPXE-P +! NEGATE _TPXE-REM +!
    REPEAT 0 ;

VARIABLE _TPPSK-P
VARIABLE _TPPSK-REM
VARIABLE _TPPSK-IDENT-U
VARIABLE _TPPSK-BINDER-U
VARIABLE _TPPSK-N
VARIABLE _TPPSK-IDENT-COUNT
VARIABLE _TPPSK-BINDER-COUNT

: _TPCH-EXT-PSK  ( -- alert )
    _TPXE-U @ 44 < IF TLS-AD-DECODE-ERROR EXIT THEN
    _TPXE-A @ _BE16@ DUP _TPPSK-IDENT-U !
    7 < IF TLS-AD-DECODE-ERROR EXIT THEN
    _TPPSK-IDENT-U @ _TPXE-U @ 4 - U> IF
        TLS-AD-DECODE-ERROR EXIT
    THEN
    _TPXE-A @ 2 + _TPPSK-P !
    _TPPSK-IDENT-U @ _TPPSK-REM ! 0 _TPPSK-IDENT-COUNT !
    BEGIN _TPPSK-REM @ 0> WHILE
        _TPPSK-REM @ 7 < IF TLS-AD-DECODE-ERROR EXIT THEN
        _TPPSK-P @ _BE16@ DUP 0= IF
            DROP TLS-AD-DECODE-ERROR EXIT
        THEN _TPPSK-N !
        2 _TPPSK-P +! -2 _TPPSK-REM +!
        _TPPSK-N @ 4 + _TPPSK-REM @ U> IF
            TLS-AD-DECODE-ERROR EXIT
        THEN
        _TPPSK-N @ 4 + DUP _TPPSK-P +! NEGATE _TPPSK-REM +!
        1 _TPPSK-IDENT-COUNT +!
    REPEAT
    _TPXE-A @ 2 + _TPPSK-IDENT-U @ + DUP _BE16@
    DUP _TPPSK-BINDER-U ! 33 < IF
        DROP TLS-AD-DECODE-ERROR EXIT
    THEN
    DUP 2 + _TPPSK-BINDER-U @ +
    _TPXE-A @ _TPXE-U @ + <> IF
        DROP TLS-AD-DECODE-ERROR EXIT
    THEN
    2 + _TPPSK-P ! _TPPSK-BINDER-U @ _TPPSK-REM !
    0 _TPPSK-BINDER-COUNT !
    BEGIN _TPPSK-REM @ 0> WHILE
        _TPPSK-REM @ 33 < IF TLS-AD-DECODE-ERROR EXIT THEN
        _TPPSK-P @ C@ DUP 32 < IF
            DROP TLS-AD-DECODE-ERROR EXIT
        THEN _TPPSK-N !
        1 _TPPSK-P +! -1 _TPPSK-REM +!
        _TPPSK-N @ _TPPSK-REM @ U> IF TLS-AD-DECODE-ERROR EXIT THEN
        _TPPSK-N @ DUP _TPPSK-P +! NEGATE _TPPSK-REM +!
        1 _TPPSK-BINDER-COUNT +!
    REPEAT
    _TPPSK-IDENT-COUNT @ _TPPSK-BINDER-COUNT @ <> IF
        TLS-AD-DECODE-ERROR EXIT
    THEN
    0 ;

: _TPCH-EXT-PSK-MODES  ( -- alert )
    -1 _TPCH-HAVE-PSK-MODES !
    _TPXE-U @ 2 < IF TLS-AD-DECODE-ERROR EXIT THEN
    _TPXE-A @ C@ DUP 0= IF DROP TLS-AD-DECODE-ERROR EXIT THEN
    DUP 1+ _TPXE-U @ <> IF DROP TLS-AD-DECODE-ERROR EXIT THEN
    \ PskKeyExchangeMode is extensible.  This profile never selects a PSK,
    \ so unknown values are parsed and ignored rather than made fatal.
    DROP
    0 ;

: _TPCH-SNI-TYPE-SEEN?  ( type -- seen )
    DUP 3 RSHIFT _TPCH-SNI-TYPES + >R
    1 SWAP 7 AND LSHIFT
    R@ C@ OVER AND IF R> DROP DROP -1 EXIT THEN
    R@ C@ OR R> C! 0 ;

: _TPCH-EXT-SERVER-NAME  ( -- alert )
    _TPXE-U @ 6 < IF TLS-AD-DECODE-ERROR EXIT THEN
    _TPXE-A @ _BE16@ DUP _TPXE-LEN !
    DUP 0= IF DROP TLS-AD-DECODE-ERROR EXIT THEN
    2 + _TPXE-U @ <> IF TLS-AD-DECODE-ERROR EXIT THEN
    _TPXE-A @ 2 + _TPXE-P ! _TPXE-LEN @ _TPXE-REM !
    _TPCH-SNI-TYPES 32 0 FILL
    BEGIN _TPXE-REM @ 0> WHILE
        _TPXE-REM @ 3 < IF TLS-AD-DECODE-ERROR EXIT THEN
        _TPXE-P @ C@ DUP _TPXE-TYPE ! _TPCH-SNI-TYPE-SEEN? IF
            TLS-AD-ILLEGAL-PARAMETER EXIT
        THEN
        _TPXE-P @ 1+ _BE16@ DUP 0= IF
            DROP TLS-AD-DECODE-ERROR EXIT
        THEN _TPXE-N !
        3 _TPXE-P +! -3 _TPXE-REM +!
        _TPXE-N @ _TPXE-REM @ U> IF TLS-AD-DECODE-ERROR EXIT THEN
        _TPXE-N @ DUP _TPXE-P +! NEGATE _TPXE-REM +!
    REPEAT 0 ;

: _TPCH-DISPATCH-EXT  ( type a u -- alert )
    _TPXE-U ! _TPXE-A ! _TPXE-TYPE !
    _TPXE-TYPE @ CASE
        TLS-CH-EXT-SERVER-NAME OF _TPCH-EXT-SERVER-NAME ENDOF
        TLS-CH-EXT-SUPPORTED-GROUPS OF _TPCH-EXT-SUPPORTED-GROUPS ENDOF
        TLS-CH-EXT-SIGNATURE-ALGORITHMS OF
            -1 _TPCH-EXT-SIGNATURE-LIST
        ENDOF
        TLS-CH-EXT-ALPN OF _TPCH-EXT-ALPN ENDOF
        TLS-CH-EXT-PRE-SHARED-KEY OF _TPCH-EXT-PSK ENDOF
        TLS-CH-EXT-EARLY-DATA OF
            _TPXE-U @ IF TLS-AD-DECODE-ERROR
            ELSE -1 _TPCH-EARLY-DATA ! 0 THEN
        ENDOF
        TLS-CH-EXT-SUPPORTED-VERSIONS OF
            _TPCH-EXT-SUPPORTED-VERSIONS
        ENDOF
        TLS-CH-EXT-COOKIE OF TLS-AD-ILLEGAL-PARAMETER ENDOF
        TLS-CH-EXT-PSK-KEY-EXCHANGE-MODES OF
            _TPCH-EXT-PSK-MODES
        ENDOF
        TLS-CH-EXT-SIGNATURE-ALGORITHMS-CERT OF
            0 _TPCH-EXT-SIGNATURE-LIST
        ENDOF
        TLS-CH-EXT-KEY-SHARE OF _TPCH-EXT-KEY-SHARE ENDOF
        0 SWAP
    ENDCASE ;

VARIABLE _TPKC-GP
VARIABLE _TPKC-GREM
VARIABLE _TPKC-KP
VARIABLE _TPKC-KREM
VARIABLE _TPKC-GROUP
VARIABLE _TPKC-KU
VARIABLE _TPKC-FIND-P
VARIABLE _TPKC-FIND-REM
VARIABLE _TPKC-FOUND

: _TPCH-VALIDATE-GROUPS-AND-SHARES  ( -- alert )
    _TPCH-BITMAP-WIPE
    _TPCH-GROUPS-P @ _TPKC-GP ! _TPCH-GROUPS-U @ _TPKC-GREM !
    BEGIN _TPKC-GREM @ 0> WHILE
        _TPKC-GP @ _BE16@ _TPCH-BIT-SEEN? IF
            TLS-AD-ILLEGAL-PARAMETER EXIT
        THEN
        2 _TPKC-GP +! -2 _TPKC-GREM +!
    REPEAT
    _TPCH-BITMAP-WIPE
    _TPCH-SHARES-P @ _TPKC-KP ! _TPCH-SHARES-U @ _TPKC-KREM !
    _TPCH-GROUPS-P @ _TPKC-FIND-P !
    _TPCH-GROUPS-U @ _TPKC-FIND-REM !
    BEGIN _TPKC-KREM @ 0> WHILE
        _TPKC-KP @ _BE16@ DUP _TPKC-GROUP !
        _TPCH-BIT-SEEN? IF TLS-AD-ILLEGAL-PARAMETER EXIT THEN
        _TPKC-KP @ 2 + _BE16@ _TPKC-KU !
        4 _TPKC-KP +! -4 _TPKC-KREM +!
        0 _TPKC-FOUND !
        BEGIN
            _TPKC-FIND-REM @ 0> _TPKC-FOUND @ 0= AND
        WHILE
            _TPKC-FIND-P @ _BE16@ _TPKC-GROUP @ = IF
                -1 _TPKC-FOUND !
            THEN
            2 _TPKC-FIND-P +! -2 _TPKC-FIND-REM +!
        REPEAT
        _TPKC-FOUND @ 0= IF TLS-AD-ILLEGAL-PARAMETER EXIT THEN
        _TPKC-GROUP @ TLS-GROUP-X25519 = IF
            _TPKC-KU @ 32 <> IF TLS-AD-ILLEGAL-PARAMETER EXIT THEN
            _TPKC-KP @ _TPCH-SHARE 32 MOVE
            -1 _TPCH-HAVE-X25519-SHARE !
        THEN
        _TPKC-KU @ DUP _TPKC-KP +! NEGATE _TPKC-KREM +!
    REPEAT
    0 ;

: _TPCH-CROSS-CHECK  ( -- alert )
    _TPCH-HAVE-VERSIONS @ 0= _TPCH-HAVE-TLS13 @ 0= OR IF
        TLS-AD-PROTOCOL-VERSION EXIT
    THEN
    _TPCH-COMP-U @ 1 <> IF TLS-AD-ILLEGAL-PARAMETER EXIT THEN
    _TPCH-COMP-P @ C@ IF TLS-AD-ILLEGAL-PARAMETER EXIT THEN
    _TPCH-SEEN-PSK @ IF
        _TPCH-HAVE-PSK-MODES @ 0= IF TLS-AD-MISSING-EXTENSION EXIT THEN
    THEN
    _TPCH-EARLY-DATA @ IF
        _TPCH-SEEN-PSK @ 0= IF TLS-AD-ILLEGAL-PARAMETER EXIT THEN
    THEN
    _TPCH-HAVE-SUITE @ 0= IF TLS-AD-HANDSHAKE-FAILURE EXIT THEN
    _TPCH-SEEN-PSK @ IF
        _TPCH-HAVE-GROUPS @ 0<> _TPCH-HAVE-KEY-SHARE @ 0<> <> IF
            TLS-AD-MISSING-EXTENSION EXIT
        THEN
        _TPCH-HAVE-SIGALGS @ 0=
        _TPCH-HAVE-GROUPS @ 0= OR
        _TPCH-HAVE-KEY-SHARE @ 0= OR IF
            TLS-AD-HANDSHAKE-FAILURE EXIT
        THEN
    ELSE
        _TPCH-HAVE-SIGALGS @ 0=
        _TPCH-HAVE-GROUPS @ 0= OR
        _TPCH-HAVE-KEY-SHARE @ 0= OR IF
            TLS-AD-MISSING-EXTENSION EXIT
        THEN
    THEN
    _TPCH-HAVE-SIGNATURE @ 0=
    _TPCH-HAVE-X25519-GROUP @ 0= OR IF
        TLS-AD-HANDSHAKE-FAILURE EXIT
    THEN
    _TPCH-VALIDATE-GROUPS-AND-SHARES DUP IF EXIT THEN DROP
    _TPCH-HAVE-X25519-SHARE @ 0= IF
        TLS-AD-HANDSHAKE-FAILURE EXIT
    THEN
    _TPCH-CTX @ TLS-CTX.ALPN-NAME-LEN @ 0> IF
        _TPCH-HAVE-ALPN @ 0= IF TLS-AD-MISSING-EXTENSION EXIT THEN
        _TPCH-HAVE-ALPN-MATCH @ 0= IF
            TLS-AD-NO-APPLICATION-PROTOCOL EXIT
        THEN
    THEN
    0 ;

: _TPCH-COMMIT  ( -- )
    _TPCH-LEN @ _TPCH-META @ TSM.CH-LEN + !
    _TPCH-LEN @ _TPCH-META @ TSM.CH-FILLED + !
    _TPCH-SHARE _TPCH-CTX @ TLS-CTX.PEER-PUBKEY 32 MOVE
    _TPCH-CTX @ TLS-CTX.ALPN-NAME-LEN @
    _TPCH-HAVE-ALPN-MATCH @ 0= IF DROP 0 THEN
    _TPCH-CTX @ TLS-CTX.ALPN-SELECTED-LEN !
    TLS-GROUP-X25519 _TPCH-META @ TSM.GROUP + !
    _TPCH-SIGALGS-P @
    _TPCH-CTX @ TLS-RXW.SERVER-CH -
    _TPCH-META @ TSM.SIGALGS-OFF + !
    _TPCH-SIGALGS-U @ _TPCH-META @ TSM.SIGALGS-U + !
    _TPCH-CERT-SIGALGS-P @ DUP IF
        _TPCH-CTX @ TLS-RXW.SERVER-CH -
    THEN _TPCH-META @ TSM.CERT-SIGALGS-OFF + !
    _TPCH-CERT-SIGALGS-U @ _TPCH-META @ TSM.CERT-SIGALGS-U + !
    _TPCH-META @ TSM.FLAGS + DUP @
    TSMF-CLIENT-HELLO-VALID OR
    _TPCH-EARLY-DATA @ IF TSMF-EARLY-DATA-OFFERED OR THEN
    SWAP !
    TLS-HASH-SHA256 _TPCH-CTX @ TLS-CTX.HASH-ID !
    TLS-SUITE-AES128-SHA256 _TPCH-CTX @ TLS-CTX.SUITE !
    TLSH-SERVER-CLIENT-HELLO _TPCH-CTX @ TLS-CTX.HS-STATE ! ;

: _TLS-SERVER-SIGNATURE-ALGORITHMS  ( ctx -- a u )
    DUP TLS-RXW.SERVER-META >R
    TLS-RXW.SERVER-CH
    R@ TSM.SIGALGS-OFF + @ +
    R> TSM.SIGALGS-U + @ ;

: _TLS-SERVER-CERT-SIGNATURE-ALGORITHMS  ( ctx -- a u )
    DUP TLS-RXW.SERVER-META >R
    R@ TSM.CERT-SIGALGS-U + @ ?DUP IF
        SWAP TLS-RXW.SERVER-CH
        R> TSM.CERT-SIGALGS-OFF + @ + SWAP
    ELSE
        R> DROP _TLS-SERVER-SIGNATURE-ALGORITHMS
    THEN ;

\ --- Generic pinned-chain certificate-signature policy ---
\
\ X509-PARSE-ALG is deliberately the verifier's narrow executable profile.
\ A TLS server needs a separate shallow classifier: it may transmit a sole
\ configured chain whose issuer algorithms KDOS does not itself execute, but
\ it must still distinguish an advertised match, the standards-defined
\ non-SHA-1 fallback, and a forbidden or indeterminate SHA-1 path.  Every
\ parser below is length-bounded and walks the pinned DER without allocating
\ a descriptor array or imposing a certificate-count limit.

CREATE OID-RSA-MD2       42 C, 134 C, 72 C, 134 C, 247 C, 13 C, 1 C, 1 C, 2 C,
9 CONSTANT /OID-RSA-MD2
CREATE OID-RSA-MD5       42 C, 134 C, 72 C, 134 C, 247 C, 13 C, 1 C, 1 C, 4 C,
9 CONSTANT /OID-RSA-MD5
CREATE OID-RSA-SHA1      42 C, 134 C, 72 C, 134 C, 247 C, 13 C, 1 C, 1 C, 5 C,
9 CONSTANT /OID-RSA-SHA1
CREATE OID-RSA-PSS       42 C, 134 C, 72 C, 134 C, 247 C, 13 C, 1 C, 1 C, 10 C,
9 CONSTANT /OID-RSA-PSS
CREATE OID-RSA-SHA224    42 C, 134 C, 72 C, 134 C, 247 C, 13 C, 1 C, 1 C, 14 C,
9 CONSTANT /OID-RSA-SHA224
CREATE OID-MGF1          42 C, 134 C, 72 C, 134 C, 247 C, 13 C, 1 C, 1 C, 8 C,
9 CONSTANT /OID-MGF1

CREATE OID-ECDSA-SHA1    42 C, 134 C, 72 C, 206 C, 61 C, 4 C, 1 C,
7 CONSTANT /OID-ECDSA-SHA1
CREATE OID-ECDSA-SHA224  42 C, 134 C, 72 C, 206 C, 61 C, 4 C, 3 C, 1 C,
8 CONSTANT /OID-ECDSA-SHA224
CREATE OID-ECDSA-SHA512  42 C, 134 C, 72 C, 206 C, 61 C, 4 C, 3 C, 4 C,
8 CONSTANT /OID-ECDSA-SHA512
CREATE OID-DSA-SHA1      42 C, 134 C, 72 C, 206 C, 56 C, 4 C, 3 C,
7 CONSTANT /OID-DSA-SHA1
CREATE OID-DSA-SHA224    96 C, 134 C, 72 C, 1 C, 101 C, 3 C, 4 C, 3 C, 1 C,
9 CONSTANT /OID-DSA-SHA224
CREATE OID-DSA-SHA256    96 C, 134 C, 72 C, 1 C, 101 C, 3 C, 4 C, 3 C, 2 C,
9 CONSTANT /OID-DSA-SHA256
CREATE OID-ED448         43 C, 101 C, 113 C,
3 CONSTANT /OID-ED448

CREATE OID-HASH-SHA1     43 C, 14 C, 3 C, 2 C, 26 C,
5 CONSTANT /OID-HASH-SHA1
CREATE OID-HASH-SHA224   96 C, 134 C, 72 C, 1 C, 101 C, 3 C, 4 C, 2 C, 4 C,
9 CONSTANT /OID-HASH-SHA224
CREATE OID-HASH-SHA256   96 C, 134 C, 72 C, 1 C, 101 C, 3 C, 4 C, 2 C, 1 C,
9 CONSTANT /OID-HASH-SHA256
CREATE OID-HASH-SHA384   96 C, 134 C, 72 C, 1 C, 101 C, 3 C, 4 C, 2 C, 2 C,
9 CONSTANT /OID-HASH-SHA384
CREATE OID-HASH-SHA512   96 C, 134 C, 72 C, 1 C, 101 C, 3 C, 4 C, 2 C, 3 C,
9 CONSTANT /OID-HASH-SHA512

1  CONSTANT XSF-SHA1
2  CONSTANT XSF-FORBIDDEN
4  CONSTANT XSF-PSS
8  CONSTANT XSF-NON-TLS-PARAMS
16 CONSTANT XSF-NEEDS-ISSUER
32 CONSTANT XSF-UNKNOWN

1 CONSTANT XAF-RSA
2 CONSTANT XAF-ECDSA
3 CONSTANT XAF-DSA
4 CONSTANT XAF-EDDSA
5 CONSTANT XAF-PSS

VARIABLE _XPH-ITEM
VARIABLE _XPH-LIMIT
VARIABLE _XPH-END
VARIABLE _XPH-NEXT
VARIABLE _XPH-OID-A
VARIABLE _XPH-OID-U
VARIABLE _XPH-PARAM-P
VARIABLE _XPH-HASH

: _XPH-OID?  ( known-a known-u -- flag )
    _XPH-OID-A @ _XPH-OID-U @ 2SWAP X509-OID-MATCH ;

: _XPH-PARAM-OK?  ( -- flag )
    _XPH-PARAM-P @ _XPH-END @ = IF -1 EXIT THEN
    _XPH-PARAM-P @ _XPH-END @ DER-READ IF 0 EXIT THEN
    _DB-TAG @ 5 = _DB-LEN @ 0= AND _DB-NEXT @ _XPH-END @ = AND ;

: _XPH-ONE-PARAM?  ( -- flag )
    _XPH-PARAM-P @ _XPH-END @ = IF -1 EXIT THEN
    _XPH-PARAM-P @ _XPH-END @ DER-READ IF 0 EXIT THEN
    _DB-NEXT @ _XPH-END @ = ;

\ Parse a hash AlgorithmIdentifier into a normalized digest identifier.
\ Unknown but well-formed OIDs return hash zero; the PSS caller will classify
\ them as indeterminate rather than guessing that they are non-SHA-1.
: _XPH-HASH-AI  ( item limit -- ior )
    _XPH-LIMIT ! _XPH-ITEM ! 0 _XPH-HASH !
    _XPH-ITEM @ _XPH-LIMIT @ DER-READ IF -1 EXIT THEN
    _DB-TAG @ 48 <> IF -1 EXIT THEN
    _DB-VAL @ _DB-LEN @ + _XPH-END ! _DB-NEXT @ _XPH-NEXT !
    _DB-VAL @ _XPH-END @ DER-READ IF -1 EXIT THEN
    _DB-TAG @ 6 <> _DB-LEN @ 0= OR IF -1 EXIT THEN
    _DB-VAL @ _XPH-OID-A ! _DB-LEN @ _XPH-OID-U !
    _DB-NEXT @ _XPH-PARAM-P !
    OID-HASH-SHA1 /OID-HASH-SHA1 _XPH-OID? IF 1 _XPH-HASH ! THEN
    OID-HASH-SHA224 /OID-HASH-SHA224 _XPH-OID? IF
        224 _XPH-HASH !
    THEN
    OID-HASH-SHA256 /OID-HASH-SHA256 _XPH-OID? IF
        256 _XPH-HASH !
    THEN
    OID-HASH-SHA384 /OID-HASH-SHA384 _XPH-OID? IF
        384 _XPH-HASH !
    THEN
    OID-HASH-SHA512 /OID-HASH-SHA512 _XPH-OID? IF
        512 _XPH-HASH !
    THEN
    _XPH-HASH @ IF _XPH-PARAM-OK? ELSE _XPH-ONE-PARAM? THEN
    0= IF -1 EXIT THEN
    0 ;

VARIABLE _XPI-A
VARIABLE _XPI-END
VARIABLE _XPI-CLASS

\ Validate one unbounded canonical nonnegative INTEGER and classify only the
\ small values needed by PSS.  Every other valid width becomes -1; it is not
\ accumulated into a machine cell and therefore introduces no integer cap.
: _XPI-CLASSIFY  ( item limit -- ior )
    _XPI-END ! _XPI-A ! -1 _XPI-CLASS !
    _XPI-A @ _XPI-END @ DER-READ IF -1 EXIT THEN
    _DB-TAG @ 2 <> _DB-LEN @ 0= OR _DB-NEXT @ _XPI-END @ <> OR IF
        -1 EXIT
    THEN
    _DB-VAL @ C@ 128 AND IF -1 EXIT THEN
    _DB-LEN @ 1 > IF
        _DB-VAL @ C@ 0= _DB-VAL @ 1+ C@ 128 AND 0= AND IF -1 EXIT THEN
    THEN
    _DB-LEN @ 1 = IF
        _DB-VAL @ C@
        DUP 1 = IF DROP 1 _XPI-CLASS ! 0 EXIT THEN
        DUP 20 = IF DROP 20 _XPI-CLASS ! 0 EXIT THEN
        DUP 28 = IF DROP 28 _XPI-CLASS ! 0 EXIT THEN
        DUP 32 = IF DROP 32 _XPI-CLASS ! 0 EXIT THEN
        DUP 48 = IF DROP 48 _XPI-CLASS ! 0 EXIT THEN
        64 = IF 64 _XPI-CLASS ! THEN
    THEN 0 ;

VARIABLE _XAI-ITEM
VARIABLE _XAI-LIMIT
VARIABLE _XAI-END
VARIABLE _XAI-NEXT
VARIABLE _XAI-OID-A
VARIABLE _XAI-OID-U
VARIABLE _XAI-PARAM-P
VARIABLE _XAI-SCHEME
VARIABLE _XAI-FLAGS
VARIABLE _XAI-FAMILY
VARIABLE _XAI-HASH
VARIABLE _XAI-MGF-HASH
VARIABLE _XAI-SALT
VARIABLE _XAI-TRAILER
VARIABLE _XAI-PSS-POS
VARIABLE _XAI-PSS-END
VARIABLE _XAI-PSS-NEXT
VARIABLE _XAI-PSS-WRAP-A
VARIABLE _XAI-PSS-WRAP-END
VARIABLE _XAI-PSS-TAG
VARIABLE _XAI-PSS-LAST-TAG
VARIABLE _XAI-MGF-LIMIT

: _XAI-OID?  ( known-a known-u -- flag )
    _XAI-OID-A @ _XAI-OID-U @ 2SWAP X509-OID-MATCH ;

: _XAI-PARAM-ABSENT?  ( -- flag )
    _XAI-PARAM-P @ _XAI-END @ = ;

: _XAI-PARAM-NULL?  ( allow-absent -- flag )
    _XAI-PARAM-ABSENT? IF EXIT THEN DROP
    _XAI-PARAM-P @ _XAI-END @ DER-READ IF 0 EXIT THEN
    _DB-TAG @ 5 = _DB-LEN @ 0= AND _DB-NEXT @ _XAI-END @ = AND ;

: _XAI-ONE-PARAM?  ( -- flag )
    _XAI-PARAM-ABSENT? IF -1 EXIT THEN
    _XAI-PARAM-P @ _XAI-END @ DER-READ IF 0 EXIT THEN
    _DB-NEXT @ _XAI-END @ = ;

: _XAI-ORDINARY  ( scheme flags family hash -- ior )
    _XAI-HASH ! _XAI-FAMILY ! _XAI-FLAGS ! _XAI-SCHEME ! 0 ;

: _XAI-PSS-MGF  ( item limit -- ior )
    DUP _XAI-MGF-LIMIT !
    DER-READ IF -1 EXIT THEN
    _DB-TAG @ 48 <> _DB-NEXT @ _XAI-MGF-LIMIT @ <> OR IF -1 EXIT THEN
    _DB-VAL @ _DB-LEN @ + _XAI-PSS-WRAP-END !
    _DB-NEXT @ _XAI-PSS-NEXT ! _DB-VAL @
    DUP _XAI-PSS-WRAP-END @ DER-READ IF DROP -1 EXIT THEN
    _DB-TAG @ 6 <> IF DROP -1 EXIT THEN
    _DB-VAL @ _DB-LEN @ OID-MGF1 /OID-MGF1 X509-OID-MATCH 0= IF
        DROP _DB-NEXT @ DUP _XAI-PSS-WRAP-END @ = IF
            DROP 0 _XAI-MGF-HASH ! 0 EXIT
        THEN
        _XAI-PSS-WRAP-END @ DER-READ IF -1 EXIT THEN
        _DB-NEXT @ _XAI-PSS-WRAP-END @ <> IF -1 EXIT THEN
        0 _XAI-MGF-HASH ! 0 EXIT
    THEN
    DROP _DB-NEXT @ DUP _XAI-PSS-WRAP-END @ >= IF DROP -1 EXIT THEN
    _XAI-PSS-WRAP-END @ _XPH-HASH-AI DUP IF EXIT THEN DROP
    _XPH-NEXT @ _XAI-PSS-WRAP-END @ <> IF -1 EXIT THEN
    _XPH-HASH @ _XAI-MGF-HASH ! 0 ;

: _XAI-PSS-PARSE  ( -- ior )
    _XAI-PARAM-ABSENT? IF -1 EXIT THEN
    _XAI-PARAM-P @ _XAI-END @ DER-READ IF -1 EXIT THEN
    _DB-TAG @ 48 <> _DB-NEXT @ _XAI-END @ <> OR IF -1 EXIT THEN
    _DB-VAL @ _XAI-PSS-POS ! _DB-VAL @ _DB-LEN @ + _XAI-PSS-END !
    1 _XAI-HASH ! 1 _XAI-MGF-HASH ! 20 _XAI-SALT ! 1 _XAI-TRAILER !
    159 _XAI-PSS-LAST-TAG !
    BEGIN _XAI-PSS-POS @ _XAI-PSS-END @ < WHILE
        _XAI-PSS-POS @ _XAI-PSS-END @ DER-READ IF -1 EXIT THEN
        _DB-TAG @ DUP 160 < OVER 163 > OR IF DROP -1 EXIT THEN
        DUP _XAI-PSS-LAST-TAG @ <= IF DROP -1 EXIT THEN
        DUP _XAI-PSS-TAG ! _XAI-PSS-LAST-TAG !
        _DB-VAL @ _XAI-PSS-WRAP-A !
        _DB-VAL @ _DB-LEN @ + _XAI-PSS-WRAP-END !
        _DB-NEXT @ _XAI-PSS-NEXT !
        _XAI-PSS-TAG @ 160 = IF
            _XAI-PSS-WRAP-A @ _XAI-PSS-WRAP-END @ _XPH-HASH-AI
            DUP IF EXIT THEN DROP
            _XPH-NEXT @ _XAI-PSS-WRAP-END @ <> IF -1 EXIT THEN
            _XPH-HASH @ _XAI-HASH !
        THEN
        _XAI-PSS-TAG @ 161 = IF
            _XAI-PSS-WRAP-A @ _XAI-PSS-WRAP-END @ _XAI-PSS-MGF
            DUP IF EXIT THEN DROP
            _XAI-PSS-NEXT @ _XAI-PSS-WRAP-END @ <> IF -1 EXIT THEN
        THEN
        _XAI-PSS-TAG @ 162 = IF
            _XAI-PSS-WRAP-A @ _XAI-PSS-WRAP-END @ _XPI-CLASSIFY
            DUP IF EXIT THEN DROP _XPI-CLASS @ _XAI-SALT !
        THEN
        _XAI-PSS-TAG @ 163 = IF
            _XAI-PSS-WRAP-A @ _XAI-PSS-WRAP-END @ _XPI-CLASSIFY
            DUP IF EXIT THEN DROP
            _XPI-CLASS @ 1 <> IF -1 EXIT THEN
        THEN
        _XAI-PSS-NEXT @ _XAI-PSS-POS !
    REPEAT
    XSF-PSS XSF-NEEDS-ISSUER OR _XAI-FLAGS !
    XAF-PSS _XAI-FAMILY ! 0 _XAI-SCHEME !
    _XAI-HASH @ 0= _XAI-MGF-HASH @ 0= OR IF
        _XAI-FLAGS @ XSF-UNKNOWN OR _XAI-FLAGS ! 0 EXIT
    THEN
    _XAI-HASH @ 1 = _XAI-MGF-HASH @ 1 = OR IF
        _XAI-FLAGS @ XSF-SHA1 XSF-NON-TLS-PARAMS OR OR _XAI-FLAGS !
        0 EXIT
    THEN
    _XAI-HASH @ 224 = _XAI-MGF-HASH @ 224 = OR IF
        _XAI-FLAGS @ XSF-FORBIDDEN XSF-NON-TLS-PARAMS OR OR
        _XAI-FLAGS ! 0 EXIT
    THEN
    _XAI-HASH @ _XAI-MGF-HASH @ = IF
        _XAI-HASH @ 256 = _XAI-SALT @ 32 = AND IF
            2052 _XAI-SCHEME ! 0 EXIT
        THEN
        _XAI-HASH @ 384 = _XAI-SALT @ 48 = AND IF
            2053 _XAI-SCHEME ! 0 EXIT
        THEN
        _XAI-HASH @ 512 = _XAI-SALT @ 64 = AND IF
            2054 _XAI-SCHEME ! 0 EXIT
        THEN
    THEN
    _XAI-FLAGS @ XSF-NON-TLS-PARAMS OR _XAI-FLAGS ! 0 ;

: _XAI-PARSE  ( item limit -- ior )
    _XAI-LIMIT ! _XAI-ITEM !
    0 _XAI-SCHEME ! 0 _XAI-FLAGS ! 0 _XAI-FAMILY !
    0 _XAI-HASH ! 0 _XAI-MGF-HASH ! -1 _XAI-SALT ! 1 _XAI-TRAILER !
    _XAI-ITEM @ _XAI-LIMIT @ DER-READ IF -1 EXIT THEN
    _DB-TAG @ 48 <> IF -1 EXIT THEN
    _DB-VAL @ _DB-LEN @ + _XAI-END ! _DB-NEXT @ _XAI-NEXT !
    _DB-VAL @ _XAI-END @ DER-READ IF -1 EXIT THEN
    _DB-TAG @ 6 <> _DB-LEN @ 0= OR IF -1 EXIT THEN
    _DB-VAL @ _XAI-OID-A ! _DB-LEN @ _XAI-OID-U !
    _DB-NEXT @ _XAI-PARAM-P !

    OID-RSA-PSS /OID-RSA-PSS _XAI-OID? IF _XAI-PSS-PARSE EXIT THEN

    OID-RSA-SHA256 /OID-RSA-SHA256 _XAI-OID? IF
        -1 _XAI-PARAM-NULL? 0= IF -1 EXIT THEN
        1025 0 XAF-RSA 256 _XAI-ORDINARY EXIT
    THEN
    OID-RSA-SHA384 /OID-RSA-SHA384 _XAI-OID? IF
        -1 _XAI-PARAM-NULL? 0= IF -1 EXIT THEN
        1281 0 XAF-RSA 384 _XAI-ORDINARY EXIT
    THEN
    OID-RSA-SHA512 /OID-RSA-SHA512 _XAI-OID? IF
        -1 _XAI-PARAM-NULL? 0= IF -1 EXIT THEN
        1537 0 XAF-RSA 512 _XAI-ORDINARY EXIT
    THEN
    OID-RSA-SHA1 /OID-RSA-SHA1 _XAI-OID? IF
        0 _XAI-PARAM-NULL? 0= IF -1 EXIT THEN
        513 XSF-SHA1 XAF-RSA 1 _XAI-ORDINARY EXIT
    THEN
    OID-RSA-MD2 /OID-RSA-MD2 _XAI-OID? IF
        0 _XAI-PARAM-NULL? 0= IF -1 EXIT THEN
        0 XSF-FORBIDDEN XAF-RSA 2 _XAI-ORDINARY EXIT
    THEN
    OID-RSA-MD5 /OID-RSA-MD5 _XAI-OID? IF
        0 _XAI-PARAM-NULL? 0= IF -1 EXIT THEN
        0 XSF-FORBIDDEN XAF-RSA 5 _XAI-ORDINARY EXIT
    THEN
    OID-RSA-SHA224 /OID-RSA-SHA224 _XAI-OID? IF
        -1 _XAI-PARAM-NULL? 0= IF -1 EXIT THEN
        0 XSF-FORBIDDEN XAF-RSA 224 _XAI-ORDINARY EXIT
    THEN

    OID-ECDSA-SHA256 /OID-ECDSA-SHA256 _XAI-OID? IF
        _XAI-PARAM-ABSENT? 0= IF -1 EXIT THEN
        1027 XSF-NEEDS-ISSUER XAF-ECDSA 256 _XAI-ORDINARY EXIT
    THEN
    OID-ECDSA-SHA384 /OID-ECDSA-SHA384 _XAI-OID? IF
        _XAI-PARAM-ABSENT? 0= IF -1 EXIT THEN
        1283 XSF-NEEDS-ISSUER XAF-ECDSA 384 _XAI-ORDINARY EXIT
    THEN
    OID-ECDSA-SHA512 /OID-ECDSA-SHA512 _XAI-OID? IF
        _XAI-PARAM-ABSENT? 0= IF -1 EXIT THEN
        1539 XSF-NEEDS-ISSUER XAF-ECDSA 512 _XAI-ORDINARY EXIT
    THEN
    OID-ECDSA-SHA1 /OID-ECDSA-SHA1 _XAI-OID? IF
        _XAI-PARAM-ABSENT? 0= IF -1 EXIT THEN
        515 XSF-SHA1 XAF-ECDSA 1 _XAI-ORDINARY EXIT
    THEN
    OID-ECDSA-SHA224 /OID-ECDSA-SHA224 _XAI-OID? IF
        _XAI-PARAM-ABSENT? 0= IF -1 EXIT THEN
        0 XSF-FORBIDDEN XAF-ECDSA 224 _XAI-ORDINARY EXIT
    THEN

    OID-ED25519 /OID-ED25519 _XAI-OID? IF
        _XAI-PARAM-ABSENT? 0= IF -1 EXIT THEN
        2055 0 XAF-EDDSA 256 _XAI-ORDINARY EXIT
    THEN
    OID-ED448 /OID-ED448 _XAI-OID? IF
        _XAI-PARAM-ABSENT? 0= IF -1 EXIT THEN
        2056 0 XAF-EDDSA 456 _XAI-ORDINARY EXIT
    THEN
    OID-DSA-SHA1 /OID-DSA-SHA1 _XAI-OID? IF
        _XAI-PARAM-ABSENT? 0= IF -1 EXIT THEN
        0 XSF-SHA1 XSF-FORBIDDEN OR XAF-DSA 1 _XAI-ORDINARY EXIT
    THEN
    OID-DSA-SHA224 /OID-DSA-SHA224 _XAI-OID? IF
        _XAI-PARAM-ABSENT? 0= IF -1 EXIT THEN
        0 XSF-FORBIDDEN XAF-DSA 224 _XAI-ORDINARY EXIT
    THEN
    OID-DSA-SHA256 /OID-DSA-SHA256 _XAI-OID? IF
        _XAI-PARAM-ABSENT? 0= IF -1 EXIT THEN
        0 XSF-FORBIDDEN XAF-DSA 256 _XAI-ORDINARY EXIT
    THEN

    _XAI-ONE-PARAM? 0= IF -1 EXIT THEN
    XSF-UNKNOWN _XAI-FLAGS ! 0 ;

VARIABLE _XCS-CERT-A
VARIABLE _XCS-CERT-END
VARIABLE _XCS-OUTER-END
VARIABLE _XCS-TBS-P
VARIABLE _XCS-TBS-END
VARIABLE _XCS-AFTER-TBS
VARIABLE _XCS-POS
VARIABLE _XCS-OUT-RAW-A
VARIABLE _XCS-OUT-RAW-U
VARIABLE _XCS-OUT-SCHEME
VARIABLE _XCS-OUT-FLAGS
VARIABLE _XCS-OUT-FAMILY
VARIABLE _XCS-OUT-HASH
VARIABLE _XCS-OUT-MGF
VARIABLE _XCS-OUT-SALT
VARIABLE _XCS-OUT-TRAILER
VARIABLE _XCS-AFTER-VERSION
VARIABLE _XIC-A
VARIABLE _XIC-U

: _XIC-NONNEGATIVE?  ( a u -- flag )
    _XIC-U ! _XIC-A !
    _XIC-U @ 0= IF 0 EXIT THEN
    _XIC-A @ C@ 128 AND IF 0 EXIT THEN
    _XIC-U @ 1 > IF
        _XIC-A @ C@ 0= _XIC-A @ 1+ C@ 128 AND 0= AND IF 0 EXIT THEN
    THEN -1 ;

: _XCS-VERSION?  ( a end -- flag )
    DER-READ IF 0 EXIT THEN
    _DB-TAG @ 2 <> _DB-LEN @ 1 <> OR _DB-NEXT @ _XCS-POS @ <> OR IF
        0 EXIT
    THEN
    _DB-VAL @ C@ 3 < ;

: _XCS-SNAPSHOT-OUTER  ( -- )
    _XAI-ITEM @ _XCS-OUT-RAW-A !
    _XAI-NEXT @ _XAI-ITEM @ - _XCS-OUT-RAW-U !
    _XAI-SCHEME @ _XCS-OUT-SCHEME !
    _XAI-FLAGS @ _XCS-OUT-FLAGS !
    _XAI-FAMILY @ _XCS-OUT-FAMILY !
    _XAI-HASH @ _XCS-OUT-HASH !
    _XAI-MGF-HASH @ _XCS-OUT-MGF !
    _XAI-SALT @ _XCS-OUT-SALT !
    _XAI-TRAILER @ _XCS-OUT-TRAILER ! ;

: _XCS-ALGORITHMS-SAME?  ( -- flag )
    _XAI-SCHEME @ _XCS-OUT-SCHEME @ =
    _XAI-FLAGS @ _XCS-OUT-FLAGS @ = AND
    _XAI-FAMILY @ _XCS-OUT-FAMILY @ = AND
    _XAI-HASH @ _XCS-OUT-HASH @ = AND
    _XAI-MGF-HASH @ _XCS-OUT-MGF @ = AND
    _XAI-SALT @ _XCS-OUT-SALT @ = AND
    _XAI-TRAILER @ _XCS-OUT-TRAILER @ = AND
    DUP 0= IF EXIT THEN
    _XAI-FLAGS @ XSF-UNKNOWN AND
    _XAI-FLAGS @ XSF-PSS AND _XAI-SALT @ -1 = AND OR IF
        DROP _XCS-OUT-RAW-A @ _XCS-OUT-RAW-U @
        _XAI-ITEM @ _XAI-NEXT @ _XAI-ITEM @ - _XC-SLICE=
    THEN ;

\ Return a normalized candidate TLS SignatureScheme and orthogonal flags.
\ The classifier parses only the exact Certificate/TBS signature envelope;
\ it does not apply leaf constraints or authenticate the chain.
: _X509-CERT-SIG-CLASSIFY  ( cert-a cert-end -- scheme flags ior )
    _XCS-CERT-END ! _XCS-CERT-A !
    _XCS-CERT-A @ _XCS-CERT-END @ DER-READ IF 0 0 -1 EXIT THEN
    _DB-TAG @ 48 <> _DB-NEXT @ _XCS-CERT-END @ <> OR IF 0 0 -1 EXIT THEN
    _DB-VAL @ _DB-LEN @ + _XCS-OUTER-END ! _DB-VAL @
    DUP _XCS-OUTER-END @ DER-READ IF DROP 0 0 -1 EXIT THEN
    _DB-TAG @ 48 <> IF DROP 0 0 -1 EXIT THEN
    _DB-VAL @ _XCS-TBS-P ! _DB-VAL @ _DB-LEN @ + _XCS-TBS-END !
    _DB-NEXT @ _XCS-AFTER-TBS ! DROP
    _XCS-AFTER-TBS @ _XCS-OUTER-END @ _XAI-PARSE
    DUP IF DROP 0 0 -1 EXIT THEN DROP
    _XCS-SNAPSHOT-OUTER
    _XAI-NEXT @ _XCS-OUTER-END @ DER-READ IF 0 0 -1 EXIT THEN
    _DB-TAG @ 3 <> _DB-LEN @ 2 < OR _DB-VAL @ C@ 0<> OR
    _DB-NEXT @ _XCS-OUTER-END @ <> OR IF 0 0 -1 EXIT THEN

    _XCS-TBS-P @ _XCS-TBS-END @ DER-READ IF 0 0 -1 EXIT THEN
    _DB-TAG @ 160 = IF
        _DB-NEXT @ _XCS-AFTER-VERSION !
        _DB-VAL @ _DB-LEN @ + _XCS-POS !
        _DB-VAL @ _XCS-POS @ _XCS-VERSION? 0= IF 0 0 -1 EXIT THEN
        _XCS-AFTER-VERSION @ _XCS-POS !
        _XCS-POS @ _XCS-TBS-END @ DER-READ IF 0 0 -1 EXIT THEN
    THEN
    _DB-TAG @ 2 <> IF 0 0 -1 EXIT THEN
    _DB-VAL @ _DB-LEN @ _XIC-NONNEGATIVE? 0= IF 0 0 -1 EXIT THEN
    _DB-NEXT @ _XCS-POS !
    _XCS-POS @ _XCS-TBS-END @ _XAI-PARSE
    DUP IF DROP 0 0 -1 EXIT THEN DROP
    _XCS-ALGORITHMS-SAME? 0= IF 0 0 -1 EXIT THEN
    _XAI-SCHEME @ _XAI-FLAGS @ 0 ;

VARIABLE _TSCP-CTX
VARIABLE _TSCP-META
VARIABLE _TSCP-BITMAP
VARIABLE _TSCP-LIST-P
VARIABLE _TSCP-LIST-U
VARIABLE _TSCP-POS
VARIABLE _TSCP-END
VARIABLE _TSCP-NEXT
VARIABLE _TSCP-COUNT
VARIABLE _TSCP-SCHEME
VARIABLE _TSCP-FLAGS
VARIABLE _TSCP-FALLBACK
VARIABLE _TSCP-SHA1

: _TSCP-SCRATCH-WIPE  ( -- )
    _TSCP-BITMAP @ ?DUP IF TLS-SERVER-EXT-BITMAP-CAPACITY 0 FILL THEN
    0 _TSCP-CTX ! 0 _TSCP-META ! 0 _TSCP-BITMAP !
    0 _TSCP-LIST-P ! 0 _TSCP-LIST-U !
    0 _TSCP-POS ! 0 _TSCP-END ! 0 _TSCP-NEXT !
    0 _TSCP-COUNT ! 0 _TSCP-SCHEME ! 0 _TSCP-FLAGS !
    0 _TSCP-FALLBACK ! 0 _TSCP-SHA1 ! ;

: _TSCP-BIT-SET  ( scheme -- )
    DUP 3 RSHIFT _TSCP-BITMAP @ + DUP C@
    ROT 7 AND 1 SWAP LSHIFT OR SWAP C! ;

: _TSCP-BIT?  ( scheme -- flag )
    DUP 3 RSHIFT _TSCP-BITMAP @ + C@
    SWAP 7 AND 1 SWAP LSHIFT AND 0<> ;

: _TSCP-BITMAP-WIPE  ( -- )
    _TSCP-BITMAP @ TLS-SERVER-EXT-BITMAP-CAPACITY 0 FILL ;

: _TSCP-SUCCESS  ( -- alert )
    _TSCP-META @ TSM.FLAGS + DUP @
    TSMF-CERT-SIG-FALLBACK TSMF-CERT-SIG-SHA1 OR INVERT AND
    _TSCP-FALLBACK @ IF TSMF-CERT-SIG-FALLBACK OR THEN
    _TSCP-SHA1 @ IF TSMF-CERT-SIG-SHA1 OR THEN
    SWAP ! _TSCP-SCRATCH-WIPE 0 ;

: _TSCP-RETURN  ( alert -- alert )
    >R _TSCP-SCRATCH-WIPE R> ;

\ Apply the effective certificate-signature list to every transmitted entry.
\ This registry has one pinned chain and no alternate-chain selector.  A
\ recognized non-SHA-1 mismatch therefore records the RFC sole-chain fallback
\ and continues.  SHA-1 requires its exact legacy offer; forbidden algorithms
\ cannot be made usable by an offer, and an indeterminate OID is a local
\ credential/configuration error because its SHA-1 status cannot be proven.
: _TLS-SERVER-CERTIFICATE-POLICY  ( ctx -- alert )
    DUP _TSCP-CTX ! TLS-RXW.SERVER-META _TSCP-META !
    _TSCP-CTX @ TLS-RXW.SERVER-EXT-BITMAP _TSCP-BITMAP !
    _TSCP-BITMAP-WIPE 0 _TSCP-FALLBACK ! 0 _TSCP-SHA1 !
    _TSCP-META @ TSM.FLAGS + DUP @
    TSMF-CERT-SIG-FALLBACK TSMF-CERT-SIG-SHA1 OR INVERT AND SWAP !
    _TSCP-CTX @ _TLS-SERVER-CERT-SIGNATURE-ALGORITHMS
    _TSCP-LIST-U ! _TSCP-LIST-P !
    _TSCP-LIST-U @ DUP 2 < SWAP 1 AND OR IF
        TLS-AD-INTERNAL-ERROR _TSCP-RETURN EXIT
    THEN
    _TSCP-LIST-U @ 0 DO
        _TSCP-LIST-P @ I + _BE16@ _TSCP-BIT-SET
    2 +LOOP
    _TSCP-META @ TSM.CHAIN-A + @ DUP _TSCP-POS !
    _TSCP-META @ TSM.CHAIN-U + @ + DUP _TSCP-END !
    _TSCP-POS @ U< IF TLS-AD-INTERNAL-ERROR _TSCP-RETURN EXIT THEN
    0 _TSCP-COUNT !
    BEGIN _TSCP-POS @ _TSCP-END @ < WHILE
        _TSCP-POS @ _TSCP-END @ DER-READ IF
            TLS-AD-INTERNAL-ERROR _TSCP-RETURN EXIT
        THEN
        _DB-TAG @ 48 <> IF TLS-AD-INTERNAL-ERROR _TSCP-RETURN EXIT THEN
        _DB-NEXT @ DUP _TSCP-NEXT !
        _TSCP-POS @ SWAP _X509-CERT-SIG-CLASSIFY
        DUP IF 2DROP DROP TLS-AD-INTERNAL-ERROR _TSCP-RETURN EXIT THEN
        DROP _TSCP-FLAGS ! _TSCP-SCHEME !
        _TSCP-FLAGS @ XSF-UNKNOWN AND IF
            TLS-AD-INTERNAL-ERROR _TSCP-RETURN EXIT
        THEN
        _TSCP-FLAGS @ XSF-FORBIDDEN AND IF
            TLS-AD-HANDSHAKE-FAILURE _TSCP-RETURN EXIT
        THEN
        _TSCP-FLAGS @ XSF-SHA1 AND IF
            _TSCP-SCHEME @ DUP 0= IF
                DROP TLS-AD-HANDSHAKE-FAILURE _TSCP-RETURN EXIT
            THEN
            _TSCP-BIT? 0= IF
                TLS-AD-HANDSHAKE-FAILURE _TSCP-RETURN EXIT
            THEN
            -1 _TSCP-SHA1 !
        ELSE
            _TSCP-SCHEME @ DUP 0= IF
                DROP -1 _TSCP-FALLBACK !
            ELSE
                _TSCP-BIT? 0=
                _TSCP-FLAGS @ XSF-NEEDS-ISSUER AND OR IF
                    -1 _TSCP-FALLBACK !
                THEN
            THEN
        THEN
        _TSCP-COUNT @ 1+ DUP 0= IF
            DROP TLS-AD-INTERNAL-ERROR _TSCP-RETURN EXIT
        THEN _TSCP-COUNT !
        _TSCP-NEXT @ _TSCP-POS !
    REPEAT
    _TSCP-POS @ _TSCP-END @ <>
    _TSCP-COUNT @ _TSCP-META @ TSM.CERT-COUNT + @ <> OR IF
        TLS-AD-INTERNAL-ERROR _TSCP-RETURN EXIT
    THEN
    _TSCP-SUCCESS ;

: (TLS-PARSE-RETAINED-CLIENT-HELLO)  ( ctx mlen -- alert )
    _TPCH-LEN ! DUP _TPCH-CTX ! TLS-RXW.SERVER-META _TPCH-META !
    _TPCH-BITMAP-WIPE _TPCH-CANDIDATES-WIPE
    _TPCH-LEN @ DUP 0< SWAP TLS-SERVER-CH-CAPACITY > OR IF
        TLS-AD-DECODE-ERROR _TPCH-RETURN EXIT
    THEN
    _TPCH-LEN @ 4 < IF TLS-AD-DECODE-ERROR _TPCH-RETURN EXIT THEN
    _TPCH-CTX @ TLS-RXW.SERVER-CH DUP _TPCH-P !
    C@ TLSHT-CLIENT-HELLO <> IF
        TLS-AD-UNEXPECTED-MESSAGE _TPCH-RETURN EXIT
    THEN
    _TPCH-P @ 1+ _BE24@ 4 + _TPCH-LEN @ <> IF
        TLS-AD-DECODE-ERROR _TPCH-RETURN EXIT
    THEN
    4 _TPCH-P +! _TPCH-LEN @ 4 - _TPCH-REM !
    _TPCH-REM @ 34 < IF TLS-AD-DECODE-ERROR _TPCH-RETURN EXIT THEN
    _TPCH-P @ _BE16@ 771 <> IF
        TLS-AD-PROTOCOL-VERSION _TPCH-RETURN EXIT
    THEN
    34 _TPCH-SKIP? DROP
    _TPCH-REM @ 1 < IF TLS-AD-DECODE-ERROR _TPCH-RETURN EXIT THEN
    _TPCH-P @ C@ DUP 32 > IF
        DROP TLS-AD-DECODE-ERROR _TPCH-RETURN EXIT
    THEN
    1 _TPCH-SKIP? DROP
    _TPCH-SKIP? 0= IF TLS-AD-DECODE-ERROR _TPCH-RETURN EXIT THEN
    _TPCH-REM @ 2 < IF TLS-AD-DECODE-ERROR _TPCH-RETURN EXIT THEN
    _TPCH-P @ _BE16@ DUP _TPCH-VEC-U !
    DUP 2 < SWAP 1 AND 0<> OR IF
        TLS-AD-DECODE-ERROR _TPCH-RETURN EXIT
    THEN
    2 _TPCH-SKIP? DROP
    _TPCH-VEC-U @ _TPCH-REM @ U> IF
        TLS-AD-DECODE-ERROR _TPCH-RETURN EXIT
    THEN
    _TPCH-P @ _TPCH-VEC-P ! _TPCH-VEC-U @ _TPCH-EXT-U !
    BEGIN _TPCH-EXT-U @ 0> WHILE
        _TPCH-VEC-P @ _BE16@ TLS-SUITE-AES128-SHA256 = IF
            -1 _TPCH-HAVE-SUITE !
        THEN
        2 _TPCH-VEC-P +! -2 _TPCH-EXT-U +!
    REPEAT
    _TPCH-VEC-U @ _TPCH-SKIP? DROP
    _TPCH-REM @ 1 < IF TLS-AD-DECODE-ERROR _TPCH-RETURN EXIT THEN
    _TPCH-P @ C@ DUP 0= IF
        DROP TLS-AD-DECODE-ERROR _TPCH-RETURN EXIT
    THEN
    DUP _TPCH-COMP-U ! _TPCH-P @ 1+ _TPCH-COMP-P !
    1 _TPCH-SKIP? DROP
    _TPCH-SKIP? 0= IF TLS-AD-DECODE-ERROR _TPCH-RETURN EXIT THEN
    _TPCH-REM @ 0= IF
        TLS-AD-PROTOCOL-VERSION _TPCH-RETURN EXIT
    THEN
    _TPCH-REM @ 2 < IF TLS-AD-DECODE-ERROR _TPCH-RETURN EXIT THEN
    _TPCH-P @ _BE16@ _TPCH-EXT-U !
    2 _TPCH-SKIP? DROP
    _TPCH-EXT-U @ _TPCH-REM @ <> IF
        TLS-AD-DECODE-ERROR _TPCH-RETURN EXIT
    THEN
    BEGIN _TPCH-REM @ 0> WHILE
        _TPCH-REM @ 4 < IF TLS-AD-DECODE-ERROR _TPCH-RETURN EXIT THEN
        _TPCH-P @ _BE16@ DUP _TPCH-EXT-TYPE !
        _TPCH-BIT-SEEN? IF
            TLS-AD-ILLEGAL-PARAMETER _TPCH-RETURN EXIT
        THEN
        _TPCH-P @ 2 + _BE16@ _TPCH-EXT-U !
        4 _TPCH-SKIP? DROP
        _TPCH-EXT-U @ _TPCH-REM @ U> IF
            TLS-AD-DECODE-ERROR _TPCH-RETURN EXIT
        THEN
        _TPCH-SEEN-PSK @ IF
            TLS-AD-ILLEGAL-PARAMETER _TPCH-RETURN EXIT
        THEN
        _TPCH-EXT-TYPE @ TLS-CH-EXT-PRE-SHARED-KEY = IF
            _TPCH-EXT-U @ _TPCH-REM @ <> IF
                TLS-AD-ILLEGAL-PARAMETER _TPCH-RETURN EXIT
            THEN
            -1 _TPCH-SEEN-PSK !
            _TPCH-P @ _TPCH-PSK-P ! _TPCH-EXT-U @ _TPCH-PSK-U !
        THEN
        _TPCH-EXT-TYPE @ _TPCH-P @ _TPCH-EXT-U @
        _TPCH-DISPATCH-EXT DUP IF _TPCH-RETURN EXIT THEN DROP
        _TPCH-EXT-U @ _TPCH-SKIP? DROP
    REPEAT
    _TPCH-CROSS-CHECK DUP IF _TPCH-RETURN EXIT THEN DROP
    _TPCH-COMMIT 0 _TPCH-RETURN ;

: _TPCH-CONTEXT-READY?  ( ctx -- flag )
    DUP TLS-CTX-MEMBER? 0= IF DROP 0 EXIT THEN
    DUP TLS-CTX.STATE @ TLSS-HANDSHAKE =
    OVER TLS-CTX.ROLE @ TLS-ROLE-SERVER = AND
    OVER TLS-CTX.HS-STATE @ TLSH-SERVER-WAIT-CLIENT-HELLO = AND
    OVER TLS-CTX.ERROR @ TLS-E-OK = AND
    OVER TLS-CTX.SUITE @ 0= AND
    OVER TLS-CTX.HASH-ID @ 0= AND
    OVER _TLS-SERVER-PINNED? AND
    OVER TLS-RXW.SERVER-META TSM.CRED-SCHEME + @
    TLS-SIG-ECDSA-SECP256R1-SHA256 = AND
    SWAP DROP ;

VARIABLE _TPCH-IN
VARIABLE _TPCH-IN-U
VARIABLE _TPCH-IOR

: _TPCH-INPUT-ALIASES-SCRATCH?  ( addr len -- flag )
    DUP 0= IF 2DROP 0 EXIT THEN
    2DUP TLS-OWNER-CORE TLS-OWNER-DEPTH 1 CELLS + TLS-OWNER-CORE -
    _TLS-PURE-RANGES-OVERLAP? IF 2DROP -1 EXIT THEN
    2DUP _TCM-CTX 1 CELLS _TLS-PURE-RANGES-OVERLAP?
    IF 2DROP -1 EXIT THEN
    2DUP _TRO-A _TRO-B-U 1 CELLS + _TRO-A -
    _TLS-PURE-RANGES-OVERLAP? IF 2DROP -1 EXIT THEN
    2DUP _TPCH-CTX _TPCH-IOR 1 CELLS + _TPCH-CTX -
    _TLS-PURE-RANGES-OVERLAP? IF 2DROP -1 EXIT THEN
    2DUP _TPBM-TYPE _TPBM-MASK 1 CELLS + _TPBM-TYPE -
    _TLS-PURE-RANGES-OVERLAP? IF 2DROP -1 EXIT THEN
    2DUP _TPSM-P _TPSM-FOUND 1 CELLS + _TPSM-P -
    _TLS-PURE-RANGES-OVERLAP? IF 2DROP -1 EXIT THEN
    2DUP _TPXE-A _TPXE-TYPE 1 CELLS + _TPXE-A -
    _TLS-PURE-RANGES-OVERLAP? IF 2DROP -1 EXIT THEN
    2DUP _TPPSK-P _TPPSK-BINDER-COUNT 1 CELLS + _TPPSK-P -
    _TLS-PURE-RANGES-OVERLAP? IF 2DROP -1 EXIT THEN
    2DUP _TPKC-GP _TPKC-FOUND 1 CELLS + _TPKC-GP -
    _TLS-PURE-RANGES-OVERLAP? IF 2DROP -1 EXIT THEN
    2DROP 0 ;

: _TPCH-PUBLIC-PREFLIGHT  ( ctx msg mlen -- ior )
    ROT >R
    DUP 0< OVER TLS-SERVER-CH-CAPACITY > OR IF
        2DROP R> DROP TLS-E-HANDSHAKE-PARAM EXIT
    THEN
    2DUP CALLER-SPAN-STATUS IF
        2DROP R> DROP TLS-E-HANDSHAKE-PARAM EXIT
    THEN
    2DUP _TPCH-INPUT-ALIASES-SCRATCH? IF
        2DROP R> DROP TLS-E-HANDSHAKE-PARAM EXIT
    THEN
    R@ _TLS-PURE-CTX-MEMBER? 0= IF
        2DROP R> DROP TLS-E-STATE EXIT
    THEN
    2DUP R@ /TLS-CTX _TLS-PURE-RANGES-OVERLAP? IF
        2DROP R> DROP TLS-E-HANDSHAKE-PARAM EXIT
    THEN
    2DUP R@ TLS-RXW@ /TLS-RX-WORKSPACE
    _TLS-PURE-RANGES-OVERLAP? IF
        2DROP R> DROP TLS-E-HANDSHAKE-PARAM EXIT
    THEN
    2DROP R> DROP TLS-E-OK ;

: _TPCH-INPUT-VALIDATE  ( -- ior )
    _TPCH-CTX @ _TPCH-CONTEXT-READY? 0= IF TLS-E-STATE EXIT THEN
    \ An attached server must ingest through its exact reciprocal TCB.  The
    \ raw copy/parser remains useful only before transport authority exists.
    _TPCH-CTX @ TLS-CTX.TCB @ 0<>
    _TPCH-CTX @ TLS-CTX.TCB-GENERATION @ 0<> OR
    _TPCH-CTX @ TLS-CTX.SOCKET-OWNER @ 0<> OR IF
        TLS-E-STATE EXIT
    THEN
    _TPCH-IN-U @ DUP 0< SWAP TLS-SERVER-CH-CAPACITY > OR IF
        TLS-E-HANDSHAKE-PARAM EXIT
    THEN
    _TPCH-IN @ _TPCH-IN-U @ CALLER-SPAN-STATUS IF
        TLS-E-HANDSHAKE-PARAM EXIT
    THEN
    _TPCH-IN @ _TPCH-IN-U @
    _TPCH-CTX @ /TLS-CTX _TLS-RANGES-OVERLAP? IF
        TLS-E-HANDSHAKE-PARAM EXIT
    THEN
    _TPCH-IN @ _TPCH-IN-U @
    _TPCH-CTX @ TLS-RXW@ /TLS-RX-WORKSPACE
    _TLS-RANGES-OVERLAP? IF TLS-E-HANDSHAKE-PARAM EXIT THEN
    TLS-E-OK ;

: (TLS-PARSE-CLIENT-HELLO)  ( ctx msg mlen -- alert ior )
    _TPCH-IN-U ! _TPCH-IN ! _TPCH-CTX !
    _TPCH-INPUT-VALIDATE DUP IF 0 SWAP EXIT THEN DROP
    _TPCH-IN @ _TPCH-CTX @ TLS-RXW.SERVER-CH _TPCH-IN-U @ MOVE
    _TPCH-CTX @ _TPCH-IN-U @ (TLS-PARSE-RETAINED-CLIENT-HELLO)
    DUP IF
        _TPCH-CTX @ TLS-RXW.SERVER-CH TLS-SERVER-CH-STRIDE 0 FILL
    THEN
    TLS-E-OK ;

: TLS-PARSE-CLIENT-HELLO  ( ctx msg mlen -- alert ior )
    2 PICK 2 PICK 2 PICK _TPCH-PUBLIC-PREFLIGHT DUP IF
        >R 2DROP DROP 0 R> EXIT
    THEN DROP
    TLS-OWNER-TRY IF 2DROP DROP 0 TLS-E-BUSY EXIT THEN
    (TLS-PARSE-CLIENT-HELLO)
    >R >R TLS-OWNER-RELEASE R> R> ;

\ --- Deterministic server hello serialization and phase-1 transcript ---

: _TLS-BE24!  ( u addr -- )
    >R DUP 16 RSHIFT 255 AND R@ C!
    DUP 8 RSHIFT 255 AND R@ 1+ C!
    255 AND R> 2 + C! ;

VARIABLE _TSBH-CTX
VARIABLE _TSBH-META
VARIABLE _TSBH-OUT
VARIABLE _TSBH-CH
VARIABLE _TSBH-SID-U
VARIABLE _TSBH-P
VARIABLE _TSBH-U

\ Serialize one exact TLS 1.3 ServerHello from already staged random and
\ X25519 public bytes.  Entropy and scalar multiplication are separate so
\ deterministic vectors can qualify the wire encoding directly.
: _TLS-SERVER-BUILD-SERVER-HELLO  ( ctx -- u )
    DUP _TSBH-CTX ! TLS-RXW.SERVER-META _TSBH-META !
    _TSBH-CTX @ TLS-RXW.SERVER-LEDGER TSL.SH + _TSBH-OUT !
    _TSBH-CTX @ TLS-RXW.SERVER-CH DUP _TSBH-CH !
    38 + C@ DUP _TSBH-SID-U !
    90 + DUP TLS-SERVER-SH-MAX > IF DROP 0 EXIT THEN _TSBH-U !
    TLSHT-SERVER-HELLO _TSBH-OUT @ C!
    _TSBH-U @ 4 - _TSBH-OUT @ 1+ _TLS-BE24!
    771 _TSBH-OUT @ 4 + NW16!
    \ Bytes [6,38) already contain the staged server random.
    _TSBH-SID-U @ _TSBH-OUT @ 38 + C!
    _TSBH-CH @ 39 + _TSBH-OUT @ 39 + _TSBH-SID-U @ MOVE
    _TSBH-OUT @ 39 + _TSBH-SID-U @ + _TSBH-P !
    TLS-SUITE-AES128-SHA256 _TSBH-P @ NW16! 2 _TSBH-P +!
    0 _TSBH-P @ C! 1 _TSBH-P +!
    46 _TSBH-P @ NW16! 2 _TSBH-P +!
    43 _TSBH-P @ NW16! 2 _TSBH-P +!
    2 _TSBH-P @ NW16! 2 _TSBH-P +!
    772 _TSBH-P @ NW16! 2 _TSBH-P +!
    51 _TSBH-P @ NW16! 2 _TSBH-P +!
    36 _TSBH-P @ NW16! 2 _TSBH-P +!
    TLS-GROUP-X25519 _TSBH-P @ NW16! 2 _TSBH-P +!
    32 _TSBH-P @ NW16! 2 _TSBH-P +!
    _TSBH-CTX @ TLS-CTX.MY-PUBKEY _TSBH-P @ 32 MOVE
    32 _TSBH-P +!
    _TSBH-P @ _TSBH-OUT @ - _TSBH-U @ <> IF 0 EXIT THEN
    _TSBH-U @ ;

VARIABLE _TSBE-CTX
VARIABLE _TSBE-OUT
VARIABLE _TSBE-NAME-U

: _TLS-SERVER-BUILD-ENCRYPTED-EXTENSIONS  ( ctx -- u )
    DUP _TSBE-CTX ! TLS-RXW.SERVER-LEDGER TSL.EE + _TSBE-OUT !
    _TSBE-CTX @ TLS-CTX.ALPN-SELECTED-LEN @ DUP _TSBE-NAME-U !
    DUP 0< OVER TLS-ALPN-NAME-MAX > OR IF DROP 0 EXIT THEN
    DROP
    _TSBE-NAME-U @ _TSBE-CTX @ TLS-CTX.ALPN-NAME-LEN @ <> IF
        0 EXIT
    THEN
    _TSBE-OUT @ TLS-SERVER-EE-MAX 0 FILL
    TLSHT-ENCRYPTED-EXT _TSBE-OUT @ C!
    _TSBE-NAME-U @ 0= IF
        2 _TSBE-OUT @ 1+ _TLS-BE24!
        0 _TSBE-OUT @ 4 + NW16! 6 EXIT
    THEN
    _TSBE-NAME-U @ 9 + _TSBE-OUT @ 1+ _TLS-BE24!
    _TSBE-NAME-U @ 7 + _TSBE-OUT @ 4 + NW16!
    16 _TSBE-OUT @ 6 + NW16!
    _TSBE-NAME-U @ 3 + _TSBE-OUT @ 8 + NW16!
    _TSBE-NAME-U @ 1+ _TSBE-OUT @ 10 + NW16!
    _TSBE-NAME-U @ _TSBE-OUT @ 12 + C!
    _TSBE-CTX @ TLS-CTX.ALPN-NAME
    _TSBE-OUT @ 13 + _TSBE-NAME-U @ MOVE
    _TSBE-NAME-U @ 13 + ;

VARIABLE _TSHX-CTX

\ Compute the public share and shared secret from a context-owned staged
\ private scalar.  X25519 clamps internally.  An all-zero shared secret is a
\ peer key-share failure, not a local crypto failure.
: _TLS-SERVER-X25519  ( ctx -- alert )
    _TSHX-CTX !
    _TSHX-CTX @ TLS-CTX.MY-PRIVKEY X25519-BASE
    _TSHX-CTX @ TLS-CTX.MY-PUBKEY X25519
    _TSHX-CTX @ TLS-CTX.MY-PRIVKEY
    _TSHX-CTX @ TLS-CTX.PEER-PUBKEY
    _TSHX-CTX @ TLS-CTX.SHARED X25519
    _TSHX-CTX @ TLS-CTX.SHARED _BN256-ZERO?
    IF
        _TSHX-CTX @ TLS-CTX.MY-PRIVKEY 32 0 FILL
        _TSHX-CTX @ TLS-CTX.MY-PUBKEY 32 0 FILL
        _TSHX-CTX @ TLS-CTX.SHARED 32 0 FILL
        TLS-AD-ILLEGAL-PARAMETER
    ELSE
        0
    THEN ;

VARIABLE _TSHH-CTX
VARIABLE _TSHH-META
VARIABLE _TSHH-OUT
VARIABLE _TSHH-TOUCHED
VARIABLE _TSHH-SH-U

: _TSHH-WIPE  ( -- )
    0 _TSHH-CTX ! 0 _TSHH-META ! 0 _TSHH-OUT !
    0 _TSHH-TOUCHED ! 0 _TSHH-SH-U ! ;

: _TSHH-CLEAR  ( -- status )
    _TSHH-TOUCHED @ IF SHA256-CLEAR ELSE SHA256-OK THEN ;

: _TSHH-BODY  ( -- status )
    _TSHH-CTX @ TLS-RXW.SERVER-META _TSHH-META !
    _TSHH-CTX @ TLS-CTX.TRANSCRIPT _TSHH-OUT !
    _TSHH-CTX @ TLS-CTX.ROLE @ TLS-ROLE-SERVER <>
    _TSHH-CTX @ TLS-CRYPTO-PROFILE
    TLS-CRYPTO-AES128-SHA256 <> OR
    _TSHH-META @ TSM.FLAGS + @ TSMF-CLIENT-HELLO-VALID AND 0= OR IF
        TLS-E-STATE EXIT
    THEN
    _TSHH-META @ TSM.CH-LEN + @ DUP 4 <
    OVER _TSHH-META @ TSM.CH-FILLED + @ <> OR
    SWAP TLS-SERVER-CH-CAPACITY > OR IF TLS-E-STATE EXIT THEN
    _TSHH-META @ TSM.SH-LEN + @ DUP _TSHH-SH-U !
    DUP 90 < SWAP TLS-SERVER-SH-MAX > OR IF TLS-E-STATE EXIT THEN
    _TSHH-SH-U @
    _TSHH-CTX @ TLS-RXW.SERVER-CH 38 + C@ 90 + <> IF
        TLS-E-STATE EXIT
    THEN
    _TSHH-CTX @ TLS-RXW.SERVER-LEDGER TSL.SH + DUP C@
    TLSHT-SERVER-HELLO <> IF DROP TLS-E-STATE EXIT THEN
    1+ _BE24@ 4 + _TSHH-SH-U @ <> IF TLS-E-STATE EXIT THEN
    _TSHH-OUT @ 32 SHA2-SPAN-STATUS IF TLS-E-HANDSHAKE-PARAM EXIT THEN
    -1 _TSHH-TOUCHED !
    SHA256-INIT DUP IF EXIT THEN DROP
    _TSHH-CTX @ TLS-RXW.SERVER-CH
    _TSHH-META @ TSM.CH-LEN + @ SHA256-UPDATE DUP IF EXIT THEN DROP
    _TSHH-CTX @ TLS-RXW.SERVER-LEDGER TSL.SH +
    _TSHH-META @ TSM.SH-LEN + @ SHA256-UPDATE DUP IF EXIT THEN DROP
    _TSHH-OUT @ SHA256-FINAL ;

: _TSHH-UNWIND  ( throw -- )
    >R _TSHH-CLEAR
    ?DUP IF R> DROP _TSHH-WIPE THROW THEN
    _TSHH-WIPE R> THROW ;

: _TSHH-FINISH  ( body-status -- ior )
    >R _TSHH-CLEAR
    ?DUP IF DROP R> DROP _TSHH-WIPE TLS-E-HANDSHAKE-CRYPTO EXIT THEN
    R> DUP 0> IF DROP TLS-E-HANDSHAKE-CRYPTO THEN
    >R _TSHH-WIPE R> ;

\ Hash exactly ClientHello || ServerHello while the caller owns lock 10.
\ The checked SHA transaction is finalized and cleared before any HKDF/HMAC
\ call may begin, so lower lock 8 never spans key-schedule work or a yield.
: (_TLS-SERVER-HELLO-TRANSCRIPT-HASH)  ( ctx -- ior )
    _TSHH-CTX ! 0 _TSHH-TOUCHED !
    ['] _TSHH-BODY CATCH
    DUP IF _TSHH-UNWIND THEN DROP
    _TSHH-FINISH ;

: TLS-PLAIN-WIPE  ( -- )
    TLS-PLAIN-BUF 16640 0 FILL ;
\ The largest admitted hybrid ClientHello is 1537 bytes with maximum DNS SNI
\ and a maximum-width ALPN ProtocolName.  The builder measures the complete
\ record against this arena before changing any handshake state.
1537 CONSTANT TLS-CH-BUF-CAPACITY
TLS-CH-BUF-CAPACITY XBUF TLS-CH-BUF
CREATE TLS-HS-HASH 32 ALLOT
CREATE TLS-TEMP-SECRET 32 ALLOT
CREATE TLS-TEMP-SECRET2 32 ALLOT
CREATE TLS-FINISHED-KEY 32 ALLOT
CREATE TLS-VERIFY-DATA 32 ALLOT
CREATE TLS-FINISHED-MSG 40 ALLOT
CREATE _TLS-ZERO-SECRET 32 ALLOT
_TLS-ZERO-SECRET 32 0 FILL
CREATE _TLS-SUPPLIED-HASH 32 ALLOT

: TLS-HANDSHAKE-SECRETS-WIPE ( ctx | 0 -- )
    ?DUP IF
        DUP TLS-CTX.HS-SECRET 32 0 FILL
        DUP TLS-CTX.MS-SECRET 32 0 FILL
        DUP TLS-CTX.MY-PRIVKEY 32 0 FILL
        DUP TLS-CTX.SHARED 32 0 FILL
        DUP TLS-CTX.EARLY 32 0 FILL
        DUP TLS-CTX.C-HS-TRAFFIC 32 0 FILL
        DUP TLS-CTX.S-HS-TRAFFIC 32 0 FILL
        TLS-CTX.MASTER 48 0 FILL
    THEN
    _T12-HASH 32 0 FILL
    TLS-TEMP-SECRET 32 0 FILL TLS-TEMP-SECRET2 32 0 FILL
    _TLS-SUPPLIED-HASH 32 0 FILL
    TLS-FINISHED-KEY 32 0 FILL TLS-VERIFY-DATA 32 0 FILL
    TLS-HS-HASH 32 0 FILL TLS-FINISHED-MSG 40 0 FILL
    X25519-PRIV 32 0 FILL X25519-SHARED 32 0 FILL
    _PQ-SS-X 32 0 FILL _PQ-SS-K 32 0 FILL _PQ-CAT 64 0 FILL
    _PQ-PRK 32 0 FILL _PQ-COIN 32 0 FILL
    TLS-HS-KYBER-SEED 64 0 FILL TLS-HS-KYBER-SK 1632 0 FILL ;

: TLS-WRITE-SECRET-WIPE ( ctx -- )
    DUP TLS-CTX.WR-KEY 32 0 FILL
    DUP TLS-CTX.WR-IV 16 0 FILL
    TLS-CTX.WR-SEQ 0 SWAP ! ;

: TLS-READ-SECRET-WIPE ( ctx -- )
    DUP TLS-CTX.RD-KEY 32 0 FILL
    DUP TLS-CTX.RD-IV 16 0 FILL
    TLS-CTX.RD-SEQ 0 SWAP ! ;

: TLS-TRAFFIC-SECRETS-WIPE ( ctx -- )
    DUP TLS-CTX.C-AP-TRAFFIC 32 0 FILL
    TLS-CTX.S-AP-TRAFFIC 32 0 FILL ;

: TLS-RECORD-SECRETS-WIPE ( ctx -- )
    DUP TLS-TRAFFIC-SECRETS-WIPE
    DUP TLS-WRITE-SECRET-WIPE
    TLS-READ-SECRET-WIPE ;

\ Pre-compute hash of empty string for both modes.
CREATE TLS-EMPTY-HASH-SHA3 32 ALLOT
VARIABLE TLS-EMPTY-HASH-SHA3-STATUS
0 0 TLS-EMPTY-HASH-SHA3 SHA3 TLS-EMPTY-HASH-SHA3-STATUS !
CREATE TLS-EMPTY-HASH-SHA256
227 C, 176 C, 196 C, 66 C, 152 C, 252 C, 28 C, 20 C,
154 C, 251 C, 244 C, 200 C, 153 C, 111 C, 185 C, 36 C,
39 C, 174 C, 65 C, 228 C, 100 C, 155 C, 147 C, 76 C,
164 C, 149 C, 153 C, 27 C, 120 C, 82 C, 184 C, 85 C,

\ TLS-EMPTY-HASH ( ctx -- addr | 0 )  Return the profile's empty hash.
: TLS-EMPTY-HASH ( ctx -- addr | 0 )
    TLS-CRYPTO-PROFILE
    DUP TLS-CRYPTO-AES128-SHA256 = IF
        DROP TLS-EMPTY-HASH-SHA256 EXIT
    THEN
    TLS-CRYPTO-AES256-SHA3 = IF TLS-EMPTY-HASH-SHA3 ELSE 0 THEN ;

\ --- TLS 1.3 Label Strings ---
\ Labels WITHOUT "tls13 " prefix (added by TLS-EXPAND-LABEL).
CREATE TLS-L-DERIVED    100 C, 101 C, 114 C, 105 C, 118 C, 101 C, 100 C,
7 CONSTANT /TLS-L-DERIVED

CREATE TLS-L-C-HS-TR   99 C, 32 C, 104 C, 115 C, 32 C, 116 C, 114 C, 97 C, 102 C, 102 C, 105 C, 99 C,
12 CONSTANT /TLS-L-C-HS-TR

CREATE TLS-L-S-HS-TR   115 C, 32 C, 104 C, 115 C, 32 C, 116 C, 114 C, 97 C, 102 C, 102 C, 105 C, 99 C,
12 CONSTANT /TLS-L-S-HS-TR

CREATE TLS-L-KEY   107 C, 101 C, 121 C,
3 CONSTANT /TLS-L-KEY

CREATE TLS-L-IV   105 C, 118 C,
2 CONSTANT /TLS-L-IV

CREATE TLS-L-TRAFFIC-UPD
116 C, 114 C, 97 C, 102 C, 102 C, 105 C, 99 C, 32 C, 117 C, 112 C, 100 C,
11 CONSTANT /TLS-L-TRAFFIC-UPD

CREATE TLS-L-C-AP-TR   99 C, 32 C, 97 C, 112 C, 32 C, 116 C, 114 C, 97 C, 102 C, 102 C, 105 C, 99 C,
12 CONSTANT /TLS-L-C-AP-TR

CREATE TLS-L-S-AP-TR   115 C, 32 C, 97 C, 112 C, 32 C, 116 C, 114 C, 97 C, 102 C, 102 C, 105 C, 99 C,
12 CONSTANT /TLS-L-S-AP-TR

CREATE TLS-L-EXP-MASTER
    101 C, 120 C, 112 C, 32 C, 109 C, 97 C, 115 C, 116 C, 101 C, 114 C,
10 CONSTANT /TLS-L-EXP-MASTER

CREATE TLS-L-FINISHED   102 C, 105 C, 110 C, 105 C, 115 C, 104 C, 101 C, 100 C,
8 CONSTANT /TLS-L-FINISHED

\ --- TLS-EXPAND-LABEL ---
\ TLS-EXPAND-LABEL ( ctx secret label llen context clen olen out -- status )
\   Construct HkdfLabel and call HKDF-EXPAND.
\   HkdfLabel = length(2BE) || (6+llen)(1) || "tls13 " || label || clen(1) || ctx
VARIABLE _TEL-TLS-CTX
VARIABLE _TEL-SECRET
VARIABLE _TEL-LABEL
VARIABLE _TEL-LLEN
VARIABLE _TEL-CTXP
VARIABLE _TEL-CLEN
VARIABLE _TEL-OLEN
VARIABLE _TEL-OUT

: _TEL-WIPE ( -- )
    TLS-HKDF-LABEL TLS-HKDF-LABEL-CAPACITY 0 FILL
    0 _TEL-TLS-CTX ! 0 _TEL-SECRET ! 0 _TEL-LABEL ! 0 _TEL-LLEN !
    0 _TEL-CTXP ! 0 _TEL-CLEN ! 0 _TEL-OLEN ! 0 _TEL-OUT ! ;

: _TEL-RETURN ( ior -- ior )
    >R _TEL-WIPE TLS-OWNER-RELEASE R> ;

: _TEL-UNWIND  ( throw -- )
    >R _TEL-WIPE R>
    DUP 0> IF THROW THEN
    >R TLS-OWNER-RELEASE R> THROW ;

: _TEL-GUARD  ( xt -- status )
    CATCH DUP IF _TEL-UNWIND THEN DROP _TEL-RETURN ;

: _TLS-EXPAND-LABEL-DISPATCH  ( -- status )
    _TEL-TLS-CTX @ TLS-CRYPTO-PROFILE TLS-CRYPTO-NONE = IF
        TLS-E-STATE EXIT
    THEN
    _TEL-LLEN @ DUP 1 < SWAP 249 > OR IF
        TLS-E-STATE EXIT
    THEN
    _TEL-CLEN @ DUP 0< SWAP 255 > OR IF
        TLS-E-STATE EXIT
    THEN
    _TEL-OLEN @ DUP 0< SWAP 8160 > OR IF
        TLS-E-STATE EXIT
    THEN
    _TEL-SECRET @ 32 CALLER-SPAN-STATUS IF
        TLS-E-STATE EXIT
    THEN
    _TEL-LABEL @ _TEL-LLEN @ CALLER-SPAN-STATUS IF
        TLS-E-STATE EXIT
    THEN
    _TEL-CTXP @ _TEL-CLEN @ CALLER-SPAN-STATUS IF
        TLS-E-STATE EXIT
    THEN
    _TEL-OUT @ _TEL-OLEN @ CALLER-SPAN-STATUS IF
        TLS-E-STATE EXIT
    THEN
    \ [0-1] output length (big-endian)
    _TEL-OLEN @ 8 RSHIFT TLS-HKDF-LABEL C!
    _TEL-OLEN @ 255 AND TLS-HKDF-LABEL 1+ C!
    \ [2] total label length = 6 + llen
    _TEL-LLEN @ 6 + TLS-HKDF-LABEL 2 + C!
    \ [3..8] "tls13 "
    116 TLS-HKDF-LABEL 3 + C!
    108 TLS-HKDF-LABEL 4 + C!
    115 TLS-HKDF-LABEL 5 + C!
    49  TLS-HKDF-LABEL 6 + C!
    51  TLS-HKDF-LABEL 7 + C!
    32  TLS-HKDF-LABEL 8 + C!
    \ [9..9+llen-1] label bytes
    _TEL-LABEL @ TLS-HKDF-LABEL 9 + _TEL-LLEN @ CMOVE
    \ [9+llen] context length
    _TEL-CLEN @ TLS-HKDF-LABEL 9 + _TEL-LLEN @ + C!
    \ [10+llen..] context bytes (if any)
    _TEL-CLEN @ 0> IF
        _TEL-CTXP @ TLS-HKDF-LABEL 10 + _TEL-LLEN @ + _TEL-CLEN @ CMOVE
    THEN
    \ HKDF-EXPAND( prk, info, info_len, output_len, output )
    \ info_len = 2 + 1 + 6 + llen + 1 + clen = 10 + llen + clen
    _TEL-TLS-CTX @ _TEL-SECRET @ TLS-HKDF-LABEL
    _TEL-LLEN @ 10 + _TEL-CLEN @ +
    _TEL-OLEN @ _TEL-OUT @ TLS-HKDF-EXPAND
;

: TLS-EXPAND-LABEL ( ctx secret label llen context clen olen out -- status )
    TLS-OWNER-TRY IF 2DROP 2DROP 2DROP 2DROP TLS-E-BUSY EXIT THEN
    _TEL-OUT !  _TEL-OLEN !  _TEL-CLEN !  _TEL-CTXP !
    _TEL-LLEN !  _TEL-LABEL !  _TEL-SECRET ! _TEL-TLS-CTX !
    ['] _TLS-EXPAND-LABEL-DISPATCH _TEL-GUARD ;

\ TLS-VERIFY-CERT-SIG ( ctx msg mlen -- flag )
\   Verify a TLS 1.3 CertificateVerify message with the leaf's key.
\   RFC 8446 §4.4.3:
\     content = 0x20*64 || "TLS 1.3, server CertificateVerify" || 0x00 || H(transcript)
\   The schemes are those ClientHello offers: ECDSA P-256 with SHA-256 and
\   P-384 with SHA-384, and RSA-PSS for rsaEncryption keys with SHA-256,
\   -384 or -512, whose hash also hashes the content.
\   Returns 0 on valid, -1 on invalid/unsupported.
1027 CONSTANT TLS-SIG-ECDSA-P256-SHA256
1283 CONSTANT TLS-SIG-ECDSA-P384-SHA384
2052 CONSTANT TLS-SIG-RSA-PSS-RSAE-SHA256
2053 CONSTANT TLS-SIG-RSA-PSS-RSAE-SHA384
2054 CONSTANT TLS-SIG-RSA-PSS-RSAE-SHA512

VARIABLE _TCV-CTX
VARIABLE _TCV-MSG
VARIABLE _TCV-MLEN
VARIABLE _TCV-ALGO
VARIABLE _TCV-SIG-U
VARIABLE _TCV-HU
VARIABLE _TCV-KEY
CREATE _TCV-CONTENT 130 ALLOT        \ 64 + 33 + 1 + 32 = 130 bytes
CREATE _TCV-HASH    64 ALLOT
CREATE _TCV-RSA-KEY /RSA-KEY ALLOT    \ the leaf's RSA key, for RSA-PSS
VARIABLE _TCV-SIG-A                   \ the signature's bytes
VARIABLE _TCV-PKCS1                   \ RSA signs with PKCS #1 v1.5, not PSS

\ The scheme's digest length and the key type it needs; 0 0 when the
\ scheme is not one ClientHello offered.
: _TCV-SCHEME ( scheme -- hash-u key-type )
    DUP TLS-SIG-ECDSA-P256-SHA256 = IF DROP 32 X509-KEY-P256 EXIT THEN
    DUP TLS-SIG-ECDSA-P384-SHA384 = IF DROP 48 X509-KEY-P384 EXIT THEN
    DUP TLS-SIG-RSA-PSS-RSAE-SHA256 = IF DROP 32 X509-KEY-RSA EXIT THEN
    DUP TLS-SIG-RSA-PSS-RSAE-SHA384 = IF DROP 48 X509-KEY-RSA EXIT THEN
    TLS-SIG-RSA-PSS-RSAE-SHA512 = IF 64 X509-KEY-RSA ELSE 0 0 THEN ;

\ The signature's length suits the key.
: _TCV-SIG-LENGTH? ( -- flag )
    _TCV-KEY @ X509-KEY-RSA = IF
        _TCV-SIG-U @ _TLS-SERVER-PUBKEY-LEN @ = EXIT
    THEN
    _TCV-SIG-U @ 8 <
    _TCV-SIG-U @ _TCV-KEY @ X509-KEY-P256 = IF 72 ELSE 104 THEN > OR 0= ;

\ Whether the signature at _TCV-SIG-A, _TCV-SIG-U bytes long, signs the
\ _TCV-HU-byte digest in _TCV-HASH under the leaf's key of type _TCV-KEY:
\ ECDSA on P-256 (the digest's leftmost 32 bytes) or P-384, or RSA with
\ PKCS #1 v1.5 when _TCV-PKCS1 holds, else RSA-PSS.  0 when it does.
: _TCV-VERIFY ( -- flag )
    _TCV-KEY @ X509-KEY-P256 = IF
        _TCV-HASH _TLS-SERVER-PUBKEY
        _TCV-SIG-A @ _TCV-SIG-U @ ECDSA-P256-VERIFY EXIT
    THEN
    _TCV-KEY @ X509-KEY-P384 = IF
        _TCV-HASH _TCV-HU @ _TLS-SERVER-PUBKEY
        _TCV-SIG-A @ _TCV-SIG-U @ ECDSA-P384-VERIFY EXIT
    THEN
    _TLS-SERVER-PUBKEY _TCV-RSA-KEY RSAK.N + !
    _TLS-SERVER-PUBKEY-LEN @ _TCV-RSA-KEY RSAK.N-U + !
    _TLS-SERVER-PUBKEY-E _TCV-RSA-KEY RSAK.E + !
    _TLS-SERVER-PUBKEY-E-U @ _TCV-RSA-KEY RSAK.E-U + !
    _TCV-HASH _TCV-HU @ _TCV-SIG-A @ _TCV-SIG-U @ _TCV-RSA-KEY
    _TCV-PKCS1 @ IF RSA-PKCS1-VERIFY ELSE RSA-PSS-VERIFY THEN 0<> ;

: TLS-VERIFY-CERT-SIG ( ctx msg mlen -- flag )
    _TCV-MLEN !  _TCV-MSG !  _TCV-CTX !
    TLS-HS-TR-ERROR @ IF -1 EXIT THEN
    _TCV-MLEN @ 8 < IF -1 EXIT THEN
    _TCV-MSG @ C@ TLSHT-CERT-VERIFY <> IF -1 EXIT THEN
    _TCV-MSG @ 1+ _BE24@ _TCV-MLEN @ 4 - <> IF -1 EXIT THEN
    _TCV-MSG @ 4 + _BE16@ _TCV-ALGO !
    _TCV-MSG @ 6 + _BE16@ _TCV-SIG-U !
    _TCV-SIG-U @ 8 + _TCV-MLEN @ <> IF -1 EXIT THEN
    _TCV-ALGO @ _TCV-SCHEME _TCV-KEY ! _TCV-HU !
    _TCV-HU @ 0= IF -1 EXIT THEN
    _TLS-SERVER-PUBKEY-ALGO @ _TCV-KEY @ <> IF -1 EXIT THEN
    _TCV-SIG-LENGTH? 0= IF -1 EXIT THEN
    \ Build verification content:
    \ 64 bytes of 0x20
    _TCV-CONTENT 64 32 FILL
    \ "TLS 1.3, server CertificateVerify" (33 bytes)
    S" TLS 1.3, server CertificateVerify"
    _TCV-CONTENT 64 + SWAP CMOVE           \ copy context string
    0 _TCV-CONTENT 64 + 33 + C!            \ trailing 0x00 separator
    \ Hash current transcript (up to but not including this CV message)
    _TCV-CTX @ TLS-HS-TRANSCRIPT TLS-HS-TR-LEN @ _TCV-HASH TLS-HASH
    IF -1 EXIT THEN
    \ Append transcript hash
    _TCV-HASH _TCV-CONTENT 98 + 32 CMOVE   \ 64+33+1 = 98
    \ Hash the content with the scheme's hash
    _TCV-CONTENT 130 0 0 _TCV-HASH _TCV-HU @ _RSA-HASH2 IF -1 EXIT THEN
    _TCV-MSG @ 8 + _TCV-SIG-A !  0 _TCV-PKCS1 !
    _TCV-VERIFY ;

\ --- TLS 1.2 ServerKeyExchange (RFC 5246 7.4.3, RFC 8422 5.4) ---
\ TLS12-VERIFY-KEY-EXCHANGE ( ctx msg mlen -- flag )
\   ECDHE parameters: named_curve (3) with one of the groups ClientHello
\   offers, x25519 and its 32-byte point or secp256r1 and its 65-byte
\   uncompressed point, which must lie on the curve; then a signature over
\   client_random, server_random and those parameters, by a scheme
\   ClientHello offered: ECDSA with SHA-256 or SHA-384 under the leaf's EC
\   key, whichever its curve, or RSA-PSS or PKCS #1 v1.5 with SHA-256, -384
\   or -512 under its RSA key.  Nothing signs with SHA-1.  On success the
\   group and the server's point are kept for the client's flight.
\   Answers 0, or -1.
VARIABLE _T12K-KIND      \ 1 an EC key, 2 an RSA key
VARIABLE _T12K-PU        \ the server's point's length
CREATE _T12K-POINT-LE 64 ALLOT   \ a secp256r1 point: x, then y, little-endian

\ The scheme's digest length, key kind and whether RSA signs with PKCS #1
\ v1.5; 0 0 0 for a scheme ClientHello did not offer.
: _T12K-SCHEME  ( scheme -- hash-u kind pkcs1? )
    DUP 1027 = IF DROP 32 1 0 EXIT THEN      \ ecdsa_secp256r1_sha256
    DUP 1283 = IF DROP 48 1 0 EXIT THEN      \ ecdsa_secp384r1_sha384
    DUP 2052 = IF DROP 32 2 0 EXIT THEN      \ rsa_pss_rsae_sha256
    DUP 2053 = IF DROP 48 2 0 EXIT THEN      \ rsa_pss_rsae_sha384
    DUP 2054 = IF DROP 64 2 0 EXIT THEN      \ rsa_pss_rsae_sha512
    DUP 1025 = IF DROP 32 2 -1 EXIT THEN     \ rsa_pkcs1_sha256
    DUP 1281 = IF DROP 48 2 -1 EXIT THEN     \ rsa_pkcs1_sha384
    1537 = IF 64 2 -1 ELSE 0 0 0 THEN ;      \ rsa_pkcs1_sha512

\ The kind of the leaf's key: 1 EC, 2 RSA, 0 neither.
: _T12K-LEAF-KIND  ( -- kind )
    _TLS-SERVER-PUBKEY-ALGO @
    DUP X509-KEY-P256 = OVER X509-KEY-P384 = OR IF DROP 1 EXIT THEN
    X509-KEY-RSA = IF 2 ELSE 0 THEN ;

\ The server's point, at offset 8: x25519's 32 bytes, or secp256r1's 65,
\ checked on the curve and kept little-endian.  Answers its length, or 0.
: _T12K-POINT  ( -- u )
    _TCV-MSG @ 5 + _BE16@ DUP TLS-GROUP-X25519 = IF
        DROP _TCV-MSG @ 7 + C@ 32 = IF 32 ELSE 0 THEN EXIT
    THEN
    TLS-GROUP-SECP256R1 <> IF 0 EXIT THEN
    _TCV-MSG @ 7 + C@ 65 <> IF 0 EXIT THEN
    _TCV-MSG @ 8 + _EPV-PUBKEY-VALID? 0= IF 0 EXIT THEN
    _EPV-QX _T12K-POINT-LE 32 MOVE  _EPV-QY _T12K-POINT-LE 32 + 32 MOVE
    65 ;

: TLS12-VERIFY-KEY-EXCHANGE  ( ctx msg mlen -- flag )
    _TCV-MLEN ! _TCV-MSG ! _TCV-CTX !
    _TCV-MLEN @ 52 < IF -1 EXIT THEN
    _TCV-MSG @ C@ TLSHT-SERVER-KEY-EXCHANGE <> IF -1 EXIT THEN
    _TCV-MSG @ 1+ _BE24@ _TCV-MLEN @ 4 - <> IF -1 EXIT THEN
    _TCV-MSG @ 4 + C@ 3 <> IF -1 EXIT THEN                \ named_curve
    \ The point and the signature's scheme and length lie in the message.
    _TCV-MSG @ 7 + C@ 12 + _TCV-MLEN @ > IF -1 EXIT THEN
    _T12K-POINT DUP _T12K-PU ! 0= IF -1 EXIT THEN
    _TCV-MSG @ 8 + _T12K-PU @ +
    DUP _BE16@ _T12K-SCHEME _TCV-PKCS1 ! _T12K-KIND ! _TCV-HU !
    _TCV-HU @ 0= IF DROP -1 EXIT THEN
    2 + DUP _BE16@ _TCV-SIG-U !  2 + _TCV-SIG-A !
    _TCV-SIG-U @ _T12K-PU @ 12 + + _TCV-MLEN @ <> IF -1 EXIT THEN
    _T12K-LEAF-KIND _T12K-KIND @ <> IF -1 EXIT THEN
    _TLS-SERVER-PUBKEY-ALGO @ _TCV-KEY !
    _TCV-SIG-LENGTH? 0= IF -1 EXIT THEN
    \ client_random || server_random lie together in the context.
    _TCV-CTX @ TLS-CTX.CLIENT-RANDOM 64  _TCV-MSG @ 4 + _T12K-PU @ 4 +
    _TCV-HASH _TCV-HU @ _RSA-HASH2 IF -1 EXIT THEN
    _TCV-VERIFY DUP IF EXIT THEN DROP
    _T12K-PU @ 32 = IF
        _TCV-MSG @ 8 + _TCV-CTX @ TLS-CTX.PEER-PUBKEY 32 CMOVE
        TLS-GROUP-X25519
    ELSE
        _T12K-POINT-LE _TCV-CTX @ TLS-CTX.PEER-POINT 64 CMOVE
        TLS-GROUP-SECP256R1
    THEN _TCV-CTX @ TLS-CTX.KX-GROUP !
    0 ;

\ --- Transcript Management ---
: TLS-TR-RESET ( -- )
    TLS-HS-TRANSCRIPT TLS-HS-TR-MAX 0 FILL
    0 TLS-HS-TR-LEN ! 0 TLS-HS-TR-ERROR ! ;

: TLS-HS-RBUF-RESET ( -- )
    TLS-HS-RBUF TLS-HS-RBUF-MAX 0 FILL
    0 TLS-HS-RBUF-LEN ! 0 TLS-HS-RBUF-ERROR ! ;

VARIABLE _TTA-SRC
VARIABLE _TTA-LEN

: TLS-TR-APPEND ( addr len -- )
    _TTA-LEN !  _TTA-SRC !
    _TTA-LEN @ 0<
    _TTA-LEN @ TLS-HS-TR-LEN @ + TLS-HS-TR-MAX > OR IF
        -1 TLS-HS-TR-ERROR ! EXIT
    THEN
    _TTA-SRC @ TLS-HS-TRANSCRIPT TLS-HS-TR-LEN @ + _TTA-LEN @ CMOVE
    _TTA-LEN @ TLS-HS-TR-LEN @ + TLS-HS-TR-LEN !
;

\ --- TLS-DERIVE-DERIVED ---
\ TLS-DERIVE-DERIVED ( ctx secret out -- status )
\   = HKDF-Expand-Label(Secret, "derived", Hash(""), 32)
VARIABLE _TDD-CTX
VARIABLE _TDD-SECRET
VARIABLE _TDD-OUT

: TLS-DERIVE-DERIVED ( ctx secret out -- status )
    _TDD-OUT ! _TDD-SECRET ! _TDD-CTX !
    \ A failed load-time checked hash must not feed an uninitialized digest
    \ into the private SHA3 key schedule.  The standard SHA-256 suite keeps
    \ using its fixed empty-hash constant independently.
    _TDD-CTX @ TLS-CRYPTO-PROFILE TLS-CRYPTO-AES256-SHA3 = IF
        TLS-EMPTY-HASH-SHA3-STATUS @ DUP IF
            EXIT
        THEN DROP
    THEN
    _TDD-CTX @ TLS-CRYPTO-PROFILE TLS-CRYPTO-NONE = IF
        TLS-E-STATE EXIT
    THEN
    _TDD-CTX @ _TDD-SECRET @ TLS-L-DERIVED /TLS-L-DERIVED
    _TDD-CTX @ TLS-EMPTY-HASH DUP 0= IF
        DROP TLS-E-STATE EXIT
    THEN
    32 32 _TDD-OUT @ TLS-EXPAND-LABEL
;

\ --- TLS-DERIVE-SECRET ---
\ TLS-DERIVE-SECRET ( ctx secret label llen out -- status )
\   = HKDF-Expand-Label(Secret, Label, Hash(Messages), 32)
\   Messages = current transcript buffer.
VARIABLE _TDS-CTX
VARIABLE _TDS-SECRET
VARIABLE _TDS-LABEL
VARIABLE _TDS-LLEN
VARIABLE _TDS-HASH
VARIABLE _TDS-OUT

: (TLS-DERIVE-SECRET-HASH) ( ctx secret label llen hash out -- status )
    _TDS-OUT ! _TDS-HASH ! _TDS-LLEN ! _TDS-LABEL !
    _TDS-SECRET ! _TDS-CTX !
    _TDS-CTX @ _TDS-SECRET @ _TDS-LABEL @ _TDS-LLEN @
    _TDS-HASH @ 32 32 _TDS-OUT @ TLS-EXPAND-LABEL ;

\ (TLS-DERIVE-SECRET-HASH)
\   ( ctx secret label llen transcript-hash out -- status )
\ Derive from one caller-supplied 32-byte transcript digest.  Server flight
\ replay uses this form so a uint24 Certificate never needs to fit the legacy
\ byte-log arena.
: (TLS-DERIVE-SECRET) ( ctx secret label llen out -- status )
    _TDS-OUT ! _TDS-LLEN ! _TDS-LABEL ! _TDS-SECRET ! _TDS-CTX !
    \ Hash transcript → TLS-HS-HASH.
    _TDS-CTX @ TLS-HS-TRANSCRIPT TLS-HS-TR-LEN @ TLS-HS-HASH TLS-HASH
    DUP IF EXIT THEN DROP
    _TDS-CTX @ _TDS-SECRET @ _TDS-LABEL @ _TDS-LLEN @
    TLS-HS-HASH _TDS-OUT @ (TLS-DERIVE-SECRET-HASH) ;

: TLS-DERIVE-SECRET ( ctx secret label llen out -- status )
    TLS-OWNER-TRY IF 2DROP 2DROP DROP TLS-E-BUSY EXIT THEN
    (TLS-DERIVE-SECRET) _TLS-OWNER-RETURN
;

\ --- Role-correct traffic-secret selection and epoch installation ---
\ Traffic secrets retain their RFC endpoint names in the context.  Record
\ directions are local: a client's write secret is c_* while a server's
\ write secret is s_*.  Invalid/unsealed roles never select a secret.
: _TLS-LOCAL-HS-TRAFFIC ( ctx -- secret | 0 )
    DUP 0= IF EXIT THEN
    DUP TLS-CTX.ROLE @ TLS-ROLE-CLIENT = IF
        TLS-CTX.C-HS-TRAFFIC EXIT
    THEN
    DUP TLS-CTX.ROLE @ TLS-ROLE-SERVER = IF
        TLS-CTX.S-HS-TRAFFIC EXIT
    THEN
    DROP 0 ;

: _TLS-PEER-HS-TRAFFIC ( ctx -- secret | 0 )
    DUP 0= IF EXIT THEN
    DUP TLS-CTX.ROLE @ TLS-ROLE-CLIENT = IF
        TLS-CTX.S-HS-TRAFFIC EXIT
    THEN
    DUP TLS-CTX.ROLE @ TLS-ROLE-SERVER = IF
        TLS-CTX.C-HS-TRAFFIC EXIT
    THEN
    DROP 0 ;

: _TLS-LOCAL-AP-TRAFFIC ( ctx -- secret | 0 )
    DUP 0= IF EXIT THEN
    DUP TLS-CTX.ROLE @ TLS-ROLE-CLIENT = IF
        TLS-CTX.C-AP-TRAFFIC EXIT
    THEN
    DUP TLS-CTX.ROLE @ TLS-ROLE-SERVER = IF
        TLS-CTX.S-AP-TRAFFIC EXIT
    THEN
    DROP 0 ;

: _TLS-PEER-AP-TRAFFIC ( ctx -- secret | 0 )
    DUP 0= IF EXIT THEN
    DUP TLS-CTX.ROLE @ TLS-ROLE-CLIENT = IF
        TLS-CTX.S-AP-TRAFFIC EXIT
    THEN
    DUP TLS-CTX.ROLE @ TLS-ROLE-SERVER = IF
        TLS-CTX.C-AP-TRAFFIC EXIT
    THEN
    DROP 0 ;

VARIABLE _TIS-CTX
VARIABLE _TIS-SECRET

: _TLS-INSTALL-WR-SECRET ( ctx secret -- status )
    _TIS-SECRET ! _TIS-CTX !
    _TIS-CTX @ 0= _TIS-SECRET @ 0= OR IF TLS-E-STATE EXIT THEN
    _TIS-CTX @ _TIS-SECRET @
    TLS-L-KEY /TLS-L-KEY 0 0 _TIS-CTX @ TLS-KEY-LEN
    _TIS-CTX @ TLS-CTX.WR-KEY
    TLS-EXPAND-LABEL DUP IF EXIT THEN DROP
    _TIS-CTX @ _TIS-SECRET @
    TLS-L-IV /TLS-L-IV 0 0 12 _TIS-CTX @ TLS-CTX.WR-IV
    TLS-EXPAND-LABEL DUP IF EXIT THEN DROP
    0 _TIS-CTX @ TLS-CTX.WR-SEQ !
    TLS-E-OK ;

: _TLS-INSTALL-RD-SECRET ( ctx secret -- status )
    _TIS-SECRET ! _TIS-CTX !
    _TIS-CTX @ 0= _TIS-SECRET @ 0= OR IF TLS-E-STATE EXIT THEN
    _TIS-CTX @ _TIS-SECRET @
    TLS-L-KEY /TLS-L-KEY 0 0 _TIS-CTX @ TLS-KEY-LEN
    _TIS-CTX @ TLS-CTX.RD-KEY
    TLS-EXPAND-LABEL DUP IF EXIT THEN DROP
    _TIS-CTX @ _TIS-SECRET @
    TLS-L-IV /TLS-L-IV 0 0 12 _TIS-CTX @ TLS-CTX.RD-IV
    TLS-EXPAND-LABEL DUP IF EXIT THEN DROP
    0 _TIS-CTX @ TLS-CTX.RD-SEQ !
    TLS-E-OK ;

\ --- TLS 1.3 KeyUpdate (RFC 8446 4.6.3, 7.2) ---
\ A connection keeps both application traffic secrets for its life.  A
\ KeyUpdate moves one direction to the next generation,
\   secret_N+1 = HKDF-Expand-Label(secret_N, "traffic upd", "", Hash.length),
\ installs that direction's key and IV from it, restarts its sequence at 0
\ and overwrites the old secret.  Every TLS 1.3 profile here hashes to 32
\ bytes.
: _TLS-NEXT-TRAFFIC  ( ctx secret -- status )
    2DUP TLS-L-TRAFFIC-UPD /TLS-L-TRAFFIC-UPD 0 0 32 TLS-TEMP-SECRET
    TLS-EXPAND-LABEL ?DUP IF NIP NIP TLS-TEMP-SECRET 32 0 FILL EXIT THEN
    NIP TLS-TEMP-SECRET SWAP 32 MOVE  TLS-TEMP-SECRET 32 0 FILL  0 ;

\ The peer's traffic, after its KeyUpdate.
: _TLS-KEY-UPDATE-READ  ( ctx -- status )
    DUP DUP _TLS-PEER-AP-TRAFFIC _TLS-NEXT-TRAFFIC ?DUP IF NIP EXIT THEN
    DUP _TLS-PEER-AP-TRAFFIC _TLS-INSTALL-RD-SECRET ;

\ This side's traffic, after it sent its own KeyUpdate.
: _TLS-KEY-UPDATE-WRITE  ( ctx -- status )
    DUP DUP _TLS-LOCAL-AP-TRAFFIC _TLS-NEXT-TRAFFIC ?DUP IF NIP EXIT THEN
    DUP _TLS-LOCAL-AP-TRAFFIC _TLS-INSTALL-WR-SECRET ;

\ --- Key Schedule Phase 1 ---
\ TLS-KS-HANDSHAKE ( ctx -- status )
\   Derive and install role-correct handshake traffic keys.
\   Prerequisite: ctx.SHARED filled, transcript = CH||SH.
VARIABLE _TKSH-CTX

: _TKSH-FAIL ( ior -- ior )
    DUP _TKSH-CTX @ TLS-CTX.ERROR !
    _TKSH-CTX @ DUP IF DUP TLS-RECORD-SECRETS-WIPE THEN
    TLS-HANDSHAKE-SECRETS-WIPE ;

: (TLS-KS-HANDSHAKE-HASH) ( ctx transcript-hash -- status )
    _TDS-HASH ! _TKSH-CTX !
    _TDS-HASH @ _TLS-SUPPLIED-HASH 32 MOVE
    \ Reject an unsealed role/profile before touching traffic or schedule
    \ state.  Failures after admission wipe every partially derived epoch.
    _TKSH-CTX @ DUP 0= IF DROP TLS-E-STATE EXIT THEN
    DUP TLS-CTX.ERROR @ TLS-E-OK <> IF DROP TLS-E-STATE EXIT THEN
    TLS-CRYPTO-PROFILE TLS-CRYPTO-NONE = IF TLS-E-STATE EXIT THEN
    \ Set AES key mode for negotiated suite
    _TKSH-CTX @ TLS-SET-AES-MODE DUP IF _TKSH-FAIL EXIT THEN DROP
    \ 1. Early Secret = HKDF-Extract(0*32, 0*32)
    _TKSH-CTX @ 0 0  _TLS-ZERO-SECRET 32
    _TKSH-CTX @ TLS-CTX.EARLY TLS-HKDF-EXTRACT
    DUP IF _TKSH-FAIL EXIT THEN DROP
    \ 2. derived_es = Expand-Label(ES, "derived", empty_hash, 32)
    _TKSH-CTX @ _TKSH-CTX @ TLS-CTX.EARLY
    TLS-TEMP-SECRET TLS-DERIVE-DERIVED
    DUP IF _TKSH-FAIL EXIT THEN DROP
    \ 3. HS = HKDF-Extract(derived_es, shared_secret)
    _TKSH-CTX @ TLS-TEMP-SECRET 32  _TKSH-CTX @ TLS-CTX.SHARED 32
    _TKSH-CTX @ TLS-CTX.HS-SECRET  TLS-HKDF-EXTRACT
    DUP IF _TKSH-FAIL EXIT THEN DROP
    \ 4. c_hs_traffic = Derive-Secret(HS, "c hs traffic", Hash(CH||SH))
    _TKSH-CTX @ _TKSH-CTX @ TLS-CTX.HS-SECRET
    TLS-L-C-HS-TR /TLS-L-C-HS-TR
    _TLS-SUPPLIED-HASH _TKSH-CTX @ TLS-CTX.C-HS-TRAFFIC
    (TLS-DERIVE-SECRET-HASH)
    DUP IF _TKSH-FAIL EXIT THEN DROP
    \ 5. s_hs_traffic = Derive-Secret(HS, "s hs traffic", Hash(CH||SH))
    _TKSH-CTX @ _TKSH-CTX @ TLS-CTX.HS-SECRET
    TLS-L-S-HS-TR /TLS-L-S-HS-TR
    _TLS-SUPPLIED-HASH _TKSH-CTX @ TLS-CTX.S-HS-TRAFFIC
    (TLS-DERIVE-SECRET-HASH)
    DUP IF _TKSH-FAIL EXIT THEN DROP
    \ Install local-write and peer-read epochs from the endpoint role.
    _TKSH-CTX @ DUP _TLS-LOCAL-HS-TRAFFIC
    _TLS-INSTALL-WR-SECRET DUP IF _TKSH-FAIL EXIT THEN DROP
    _TKSH-CTX @ DUP _TLS-PEER-HS-TRAFFIC
    _TLS-INSTALL-RD-SECRET DUP IF _TKSH-FAIL EXIT THEN DROP
    TLS-E-OK
;

: (TLS-KS-HANDSHAKE) ( ctx -- status )
    _TKSH-CTX !
    \ Preserve non-admitted failure atomicity: an invalid context/profile has
    \ no schedule transaction to revoke.  Once admitted, any transcript hash
    \ failure is terminal and receives the same cleanup as HKDF/install.
    _TKSH-CTX @ DUP 0= IF DROP TLS-E-STATE EXIT THEN
    DUP TLS-CTX.ERROR @ TLS-E-OK <> IF DROP TLS-E-STATE EXIT THEN
    TLS-CRYPTO-PROFILE TLS-CRYPTO-NONE = IF TLS-E-STATE EXIT THEN
    _TKSH-CTX @ TLS-HS-TRANSCRIPT TLS-HS-TR-LEN @ TLS-HS-HASH TLS-HASH
    DUP IF _TKSH-FAIL EXIT THEN DROP
    _TKSH-CTX @ TLS-HS-HASH (TLS-KS-HANDSHAKE-HASH) ;

: TLS-KS-HANDSHAKE ( ctx -- status )
    TLS-OWNER-TRY IF DROP TLS-E-BUSY EXIT THEN
    DUP DUP _TLS-SERVER-FLIGHT-ACTIVE?
    SWAP _TLS-SERVER-INGRESS-ACTIVE? OR IF
        DROP TLS-E-BUSY _TLS-OWNER-RETURN EXIT
    THEN
    (TLS-KS-HANDSHAKE) _TLS-OWNER-RETURN ;

\ --- Atomic server hello and handshake-epoch preparation ---
\
\ TLS-SERVER-PREPARE-HELLO ( ctx -- alert ior )
\   Starting from one admitted, retained ClientHello, prepare the immutable
\   ServerHello and EncryptedExtensions, derive the role-correct handshake
\   epochs, and publish TLSH-SERVER-HELLO last.  A peer-policy failure returns
\   a positive wire alert with ior zero.  Local failures return alert zero and
\   a terminal status while retaining the ClientHello and credential pin for
\   alert/abort cleanup.

VARIABLE _TSPH-CTX
VARIABLE _TSPH-META
VARIABLE _TSPH-SH-U
VARIABLE _TSPH-EE-U

: _TSPH-SCRATCH-WIPE  ( -- )
    TLS-TEMP-SECRET 32 0 FILL
    TLS-TEMP-SECRET2 32 0 FILL
    _TLS-SUPPLIED-HASH 32 0 FILL
    TLS-HS-HASH 32 0 FILL
    TLS-FINISHED-KEY 32 0 FILL
    TLS-VERIFY-DATA 32 0 FILL
    TLS-FINISHED-MSG 40 0 FILL
    _TCD-WIPE _TEL-WIPE _TSHH-WIPE _TSCP-SCRATCH-WIPE
    0 _TDD-CTX ! 0 _TDD-SECRET ! 0 _TDD-OUT !
    0 _TDS-CTX ! 0 _TDS-SECRET ! 0 _TDS-LABEL ! 0 _TDS-LLEN !
    0 _TDS-HASH ! 0 _TDS-OUT !
    0 _TIS-CTX ! 0 _TIS-SECRET ! 0 _TKSH-CTX !
    0 _TSBH-CTX ! 0 _TSBH-META ! 0 _TSBH-OUT ! 0 _TSBH-CH !
    0 _TSBH-SID-U ! 0 _TSBH-P ! 0 _TSBH-U !
    0 _TSBE-CTX ! 0 _TSBE-OUT ! 0 _TSBE-NAME-U !
    0 _TSHX-CTX !
    0 _TSPH-META ! 0 _TSPH-SH-U ! 0 _TSPH-EE-U !
    0 _TSPH-CTX ! ;

: _TLS-SERVER-PHASE-WIPE  ( ctx -- )
    ?DUP IF
        DUP _TLS-SERVER-PROTOCOL-OWNED? IF DROP EXIT THEN
        DUP _TLS-SERVER-EMIT-UNION-WIPE
        DUP TLS-RXW.SERVER-LEDGER TLS-SERVER-LEDGER-CAPACITY 0 FILL
        DUP TLS-RXW.SERVER-META TSM.FLIGHT-PHASE +
        TSM.GROUP TSM.FLIGHT-PHASE - 0 FILL
        DUP TLS-CTX.TRANSCRIPT 32 0 FILL
        DUP TLS-CTX.MY-PUBKEY 32 0 FILL
        DUP TLS-EXPORTER-WIPE
        DUP TLS-RECORD-SECRETS-WIPE
        TLS-HANDSHAKE-SECRETS-WIPE
    THEN ;

: _TSPH-PHASE-WIPE  ( -- )
    _TSPH-CTX @ _TLS-SERVER-PHASE-WIPE ;

: _TSPH-CONTEXT-READY?  ( ctx -- flag )
    DUP TLS-CTX-MEMBER? 0= IF DROP 0 EXIT THEN
    DUP TLS-CTX.STATE @ TLSS-HANDSHAKE =
    OVER TLS-CTX.ROLE @ TLS-ROLE-SERVER = AND
    OVER TLS-CTX.HS-STATE @ TLSH-SERVER-CLIENT-HELLO = AND
    OVER TLS-CTX.ERROR @ TLS-E-OK = AND
    OVER TLS-CRYPTO-PROFILE TLS-CRYPTO-AES128-SHA256 = AND
    OVER _TLS-SERVER-PINNED? AND
    OVER TLS-RXW.SERVER-META TSM.FLAGS + @
    TSMF-CLIENT-HELLO-VALID AND 0<> AND
    OVER TLS-RXW.SERVER-META TSM.GROUP + @
    TLS-GROUP-X25519 = AND
    SWAP DROP ;

: _TSPH-LOCAL-FAIL  ( ior -- alert ior )
    DUP _TSPH-CTX @ TLS-CTX.ERROR !
    >R _TSPH-PHASE-WIPE 0 R> ;

: _TSPH-PEER-FAIL  ( alert -- alert ior )
    >R _TSPH-PHASE-WIPE R> 0 ;

\ Revalidate and reset only phase-owned outputs.  The deterministic vector
\ path calls this under the same owner, stages 64 bytes at MY-PRIVKEY, then
\ invokes _TSPH-RUN-STAGED; the public path obtains those bytes from entropy.
: _TSPH-BEGIN  ( ctx -- alert ior )
    DUP _TSPH-CTX ! TLS-RXW.SERVER-META _TSPH-META !
    _TSPH-CTX @ _TSPH-CONTEXT-READY? 0= IF 0 TLS-E-STATE EXIT THEN
    _TSPH-META @ TSM.CH-LEN + @ DUP 4 <
    OVER _TSPH-META @ TSM.CH-FILLED + @ <> OR
    SWAP TLS-SERVER-CH-CAPACITY > OR IF 0 TLS-E-STATE EXIT THEN
    _TSPH-PHASE-WIPE
    _TSPH-CTX @ _TLS-SERVER-CERTIFICATE-POLICY
    DUP IF _TSPH-PEER-FAIL EXIT THEN DROP
    0 0 ;

: _TSPH-RUN-STAGED  ( -- alert ior )
    \ The second half of the one checked fill temporarily holds ServerRandom.
    _TSPH-CTX @ TLS-CTX.MY-PUBKEY
    _TSPH-CTX @ TLS-RXW.SERVER-LEDGER TSL.SH 6 + + 32 MOVE
    _TSPH-CTX @ _TLS-SERVER-X25519
    DUP IF _TSPH-PEER-FAIL EXIT THEN DROP
    \ The private scalar has no consumer after the shared secret is complete.
    _TSPH-CTX @ TLS-CTX.MY-PRIVKEY 32 0 FILL
    _TSPH-CTX @ _TLS-SERVER-BUILD-SERVER-HELLO DUP _TSPH-SH-U !
    DUP 0= IF DROP TLS-E-STATE _TSPH-LOCAL-FAIL EXIT THEN
    _TSPH-META @ TSM.SH-LEN + !
    _TSPH-CTX @ _TLS-SERVER-BUILD-ENCRYPTED-EXTENSIONS DUP _TSPH-EE-U !
    DUP 0= IF DROP TLS-E-STATE _TSPH-LOCAL-FAIL EXIT THEN
    _TSPH-META @ TSM.EE-LEN + !
    _TSPH-CTX @ (_TLS-SERVER-HELLO-TRANSCRIPT-HASH)
    DUP IF _TSPH-LOCAL-FAIL EXIT THEN DROP
    _TSPH-CTX @ _TSPH-CTX @ TLS-CTX.TRANSCRIPT
    (TLS-KS-HANDSHAKE-HASH)
    DUP IF _TSPH-LOCAL-FAIL EXIT THEN DROP
    \ Shared input and the early schedule are superseded by HS-SECRET now.
    _TSPH-CTX @ TLS-CTX.SHARED 32 0 FILL
    _TSPH-CTX @ TLS-CTX.EARLY 32 0 FILL
    TLS-SERVER-FLIGHT-SERVER-HELLO
    _TSPH-META @ TSM.FLIGHT-PHASE + !
    0 _TSPH-META @ TSM.PHASE-OFF + !
    TLS-SERVER-TRANSCRIPT-CH-SH
    _TSPH-META @ TSM.TRANSCRIPT-PHASE + !
    \ This is the sole publication marker for a complete prepared phase.
    TLSH-SERVER-HELLO _TSPH-CTX @ TLS-CTX.HS-STATE !
    0 0 ;

: _TSPH-BODY  ( -- alert ior )
    _TSPH-CTX @ _TSPH-BEGIN
    2DUP OR IF EXIT THEN 2DROP
    _TSPH-CTX @ TLS-CTX.MY-PRIVKEY 64 ENTROPY-FILL
    DUP IF
        DUP 1 = IF DROP TLS-E-HANDSHAKE-CRYPTO ELSE DROP TLS-E-STATE THEN
        _TSPH-LOCAL-FAIL EXIT
    THEN DROP
    _TSPH-RUN-STAGED ;

: _TSPH-UNWIND  ( throw -- )
    >R
    TLS-E-HANDSHAKE-CRYPTO _TSPH-CTX @ TLS-CTX.ERROR !
    _TSPH-PHASE-WIPE _TSPH-SCRATCH-WIPE
    R> DUP 0> IF THROW THEN
    >R TLS-OWNER-RELEASE R> THROW ;

: _TSPH-FINISH  ( alert ior -- alert ior )
    >R >R _TSPH-SCRATCH-WIPE TLS-OWNER-RELEASE R> R> ;

: _TSPH-GUARD  ( ctx xt -- alert ior )
    SWAP _TSPH-CTX !
    CATCH DUP IF _TSPH-UNWIND THEN DROP _TSPH-FINISH ;

: TLS-SERVER-PREPARE-HELLO  ( ctx -- alert ior )
    DUP _TLS-PURE-CTX-MEMBER? 0= IF DROP 0 TLS-E-STATE EXIT THEN
    TLS-OWNER-TRY IF DROP 0 TLS-E-BUSY EXIT THEN
    DUP _TLS-SERVER-DRIVER-ACTIVE? IF
        DROP TLS-OWNER-RELEASE 0 TLS-E-BUSY EXIT
    THEN
    ['] _TSPH-BODY _TSPH-GUARD ;

\ Persistent upper-layer operations carry address plus generation.  Prove that
\ saved incarnation under the same TLS transaction that begins preparation.
: TLS-SERVER-PREPARE-HELLO-EXACT  ( ctx generation -- alert ior )
    OVER _TLS-PURE-CTX-MEMBER? 0= IF 2DROP 0 TLS-E-STATE EXIT THEN
    DUP 0= IF 2DROP 0 TLS-E-STATE EXIT THEN
    NET-TX-OWNER-DEPTH @ 0> _NET-TX-OWNER? AND IF
        2DROP 0 TLS-E-BUSY EXIT
    THEN
    _TC-LOCK-OWNER? IF 2DROP 0 TLS-E-BUSY EXIT THEN
    TLS-OWNER-DEPTH @ IF 2DROP 0 TLS-E-BUSY EXIT THEN
    TLS-OWNER-TRY IF 2DROP 0 TLS-E-BUSY EXIT THEN
    DUP 2 PICK TLS-CTX.GENERATION @ <>
    2 PICK TLS-CTX-CLAIMED? 0= OR IF
        2DROP TLS-OWNER-RELEASE 0 TLS-E-STATE EXIT
    THEN
    DROP
    DUP _TLS-SERVER-DRIVER-ACTIVE? IF
        DROP TLS-OWNER-RELEASE 0 TLS-E-BUSY EXIT
    THEN
    ['] _TSPH-BODY _TSPH-GUARD ;

\ --- Streamed server Certificate transcript substrate ---
\
\ The credential owns concatenated DER, not TLS framing, and its complete
\ uint24-bounded wire image need not fit a transient message arena.  Replay
\ the immutable ClientHello/ServerHello/EncryptedExtensions base, then hash
\ the Certificate header and every exact CertificateEntry directly from the
\ pinned XMEM chain.  The resulting digest is staged atomically for the later
\ CertificateVerify signer; no certificate-count or copied-message cap is
\ introduced here.

CREATE _TLS-SERVER-TRANSCRIPT-STAGE 32 ALLOT
CREATE _TSFT-DIGEST 32 ALLOT
CREATE _TSFT-CERT-HEADER 8 ALLOT
CREATE _TSFT-ENTRY-HEADER 3 ALLOT
CREATE _TSFT-ENTRY-EXTENSIONS 2 ALLOT

1 CONSTANT _TSFT-THROUGH-CERTIFICATE
2 CONSTANT _TSFT-THROUGH-CV
3 CONSTANT _TSFT-THROUGH-FINISHED
4 CONSTANT _TSFT-THROUGH-CLIENT-FINISHED

\ These exact framing words are shared with the later protected-flight
\ emitter.  Keeping the synthesized bytes in one place prevents the streamed
\ transcript and streamed wire image from acquiring subtly different uint24
\ geometry.
: _TLS-SERVER-CERTIFICATE-HEADER!  ( wire-list-u out -- )
    DUP 8 0 FILL
    TLSHT-CERTIFICATE OVER C!
    >R
    DUP 4 + R@ 1+ _TLS-BE24!
    0 R@ 4 + C!
    R> 5 + _TLS-BE24! ;

: _TLS-SERVER-CERTIFICATE-ENTRY-HEADER!  ( cert-u out -- )
    DUP 3 0 FILL _TLS-BE24! ;

VARIABLE _TSFT-CTX
VARIABLE _TSFT-META
VARIABLE _TSFT-CH-U
VARIABLE _TSFT-SH-U
VARIABLE _TSFT-EE-U
VARIABLE _TSFT-CHAIN-A
VARIABLE _TSFT-CHAIN-U
VARIABLE _TSFT-WIRE-U
VARIABLE _TSFT-EXPECTED-COUNT
VARIABLE _TSFT-POS
VARIABLE _TSFT-END
VARIABLE _TSFT-NEXT
VARIABLE _TSFT-CERT-U
VARIABLE _TSFT-COUNT
VARIABLE _TSFT-WIRE-CHECK
VARIABLE _TSFT-TOUCHED
VARIABLE _TSFT-MSG
VARIABLE _TSFT-NAME-U
VARIABLE _TSFT-TARGET
VARIABLE _TSFT-CV-A
VARIABLE _TSFT-CV-U
VARIABLE _TSFT-FIN-A
VARIABLE _TSFT-FIN-U
VARIABLE _TSFT-CFIN-A
VARIABLE _TSFT-CFIN-U
VARIABLE _TSFT-SIG-U

: _TSFT-SCRATCH-WIPE  ( -- )
    _TSFT-DIGEST 32 0 FILL
    _TSFT-CERT-HEADER 8 0 FILL
    _TSFT-ENTRY-HEADER 3 0 FILL
    _TSFT-ENTRY-EXTENSIONS 2 0 FILL
    0 _TSFT-META ! 0 _TSFT-CH-U ! 0 _TSFT-SH-U ! 0 _TSFT-EE-U !
    0 _TSFT-CHAIN-A ! 0 _TSFT-CHAIN-U ! 0 _TSFT-WIRE-U !
    0 _TSFT-EXPECTED-COUNT ! 0 _TSFT-POS ! 0 _TSFT-END !
    0 _TSFT-NEXT ! 0 _TSFT-CERT-U ! 0 _TSFT-COUNT !
    0 _TSFT-WIRE-CHECK ! 0 _TSFT-TOUCHED !
    0 _TSFT-MSG ! 0 _TSFT-NAME-U ! 0 _TSFT-CTX !
    0 _TSFT-TARGET ! 0 _TSFT-CV-A ! 0 _TSFT-CV-U !
    0 _TSFT-FIN-A ! 0 _TSFT-FIN-U !
    0 _TSFT-CFIN-A ! 0 _TSFT-CFIN-U ! 0 _TSFT-SIG-U !
    0 _DB-A ! 0 _DB-LIMIT ! 0 _DB-NLEN ! 0 _DB-LEN !
    0 _DB-VAL ! 0 _DB-NEXT ! 0 _DB-TAG ! ;

: _TLS-SERVER-TRANSCRIPT-STAGE-WIPE  ( -- )
    _TLS-SERVER-TRANSCRIPT-STAGE 32 0 FILL ;

: _TSFT-SERVER-HELLO-VALID?  ( -- flag )
    _TSFT-CTX @ TLS-RXW.SERVER-LEDGER TSL.SH +
    _TSFT-MSG !
    _TSFT-MSG @ C@ TLSHT-SERVER-HELLO <> IF FALSE EXIT THEN
    _TSFT-MSG @ 1+ _BE24@ 4 + _TSFT-SH-U @ <> IF FALSE EXIT THEN
    _TSFT-MSG @ 4 + _BE16@ 771 <> IF FALSE EXIT THEN
    _TSFT-MSG @ 38 + C@
    _TSFT-CTX @ TLS-RXW.SERVER-CH 38 + C@ <> IF FALSE EXIT THEN
    _TSFT-MSG @ 39 +
    _TSFT-CTX @ TLS-RXW.SERVER-CH 39 +
    _TSFT-CTX @ TLS-RXW.SERVER-CH 38 + C@ _XC-BYTES=
    0= IF FALSE EXIT THEN
    _TSFT-MSG @ 39 + _TSFT-CTX @ TLS-RXW.SERVER-CH 38 + C@ +
    _TSFT-MSG !
    _TSFT-MSG @ _BE16@ TLS-SUITE-AES128-SHA256 <> IF FALSE EXIT THEN
    _TSFT-MSG @ 2 + C@ IF FALSE EXIT THEN
    _TSFT-MSG @ 3 + _BE16@ 46 <> IF FALSE EXIT THEN
    _TSFT-MSG @ 5 + _BE16@ 43 <> IF FALSE EXIT THEN
    _TSFT-MSG @ 7 + _BE16@ 2 <> IF FALSE EXIT THEN
    _TSFT-MSG @ 9 + _BE16@ 772 <> IF FALSE EXIT THEN
    _TSFT-MSG @ 11 + _BE16@ 51 <> IF FALSE EXIT THEN
    _TSFT-MSG @ 13 + _BE16@ 36 <> IF FALSE EXIT THEN
    _TSFT-MSG @ 15 + _BE16@ TLS-GROUP-X25519 <> IF FALSE EXIT THEN
    _TSFT-MSG @ 17 + _BE16@ 32 <> IF FALSE EXIT THEN
    _TSFT-MSG @ 19 + _TSFT-CTX @ TLS-CTX.MY-PUBKEY
    32 _XC-BYTES= ;

: _TSFT-ENCRYPTED-EXTENSIONS-VALID?  ( -- flag )
    _TSFT-CTX @ TLS-RXW.SERVER-LEDGER TSL.EE +
    _TSFT-MSG !
    _TSFT-CTX @ TLS-CTX.ALPN-SELECTED-LEN @ DUP _TSFT-NAME-U !
    _TSFT-CTX @ TLS-CTX.ALPN-NAME-LEN @ <> IF FALSE EXIT THEN
    _TSFT-MSG @ C@ TLSHT-ENCRYPTED-EXT <> IF FALSE EXIT THEN
    _TSFT-MSG @ 1+ _BE24@ 4 + _TSFT-EE-U @ <> IF FALSE EXIT THEN
    _TSFT-MSG @ 4 + _BE16@ 6 + _TSFT-EE-U @ <> IF FALSE EXIT THEN
    _TSFT-NAME-U @ 0= IF _TSFT-EE-U @ 6 = EXIT THEN
    _TSFT-NAME-U @ TLS-ALPN-NAME-MAX > IF FALSE EXIT THEN
    _TSFT-NAME-U @ 13 + _TSFT-EE-U @ <> IF FALSE EXIT THEN
    _TSFT-MSG @ 6 + _BE16@ 16 <> IF FALSE EXIT THEN
    _TSFT-MSG @ 8 + _BE16@ _TSFT-NAME-U @ 3 + <> IF FALSE EXIT THEN
    _TSFT-MSG @ 10 + _BE16@ _TSFT-NAME-U @ 1+ <> IF FALSE EXIT THEN
    _TSFT-MSG @ 12 + C@ _TSFT-NAME-U @ <> IF FALSE EXIT THEN
    _TSFT-MSG @ 13 + _TSFT-CTX @ TLS-CTX.ALPN-NAME
    _TSFT-NAME-U @ _XC-BYTES= ;

: _TSFT-CV-VALID?  ( -- flag )
    _TSFT-CV-U @ DUP 8 < SWAP TLS-SERVER-CV-MAX > OR IF
        FALSE EXIT
    THEN
    _TSFT-CV-A @ _TSFT-CV-U @ CALLER-SPAN-STATUS IF FALSE EXIT THEN
    _TSFT-CV-A @ _TSFT-MSG !
    _TSFT-MSG @ C@ TLSHT-CERT-VERIFY <> IF FALSE EXIT THEN
    _TSFT-MSG @ 1+ _BE24@ 4 + _TSFT-CV-U @ <> IF FALSE EXIT THEN
    _TSFT-MSG @ 4 + _BE16@
    TLS-SIG-ECDSA-SECP256R1-SHA256 <> IF FALSE EXIT THEN
    _TSFT-MSG @ 6 + _BE16@ DUP _TSFT-SIG-U !
    8 + _TSFT-CV-U @ <> IF FALSE EXIT THEN
    _TSFT-SIG-U @ DUP 8 < SWAP 72 > OR IF FALSE EXIT THEN
    _TSFT-MSG @ 8 + _TSFT-MSG @ _TSFT-CV-U @ + DER-READ
    IF FALSE EXIT THEN
    _DB-TAG @ 48 =
    _DB-NEXT @ _TSFT-MSG @ _TSFT-CV-U @ + = AND ;

: _TSFT-FINISHED-VALID?  ( -- flag )
    _TSFT-FIN-U @ 36 <> IF FALSE EXIT THEN
    _TSFT-FIN-A @ _TSFT-FIN-U @ CALLER-SPAN-STATUS IF FALSE EXIT THEN
    _TSFT-FIN-A @ _TSFT-MSG !
    _TSFT-MSG @ C@ TLSHT-FINISHED =
    _TSFT-MSG @ 1+ _BE24@ 32 = AND ;

: _TSFT-CLIENT-FINISHED-VALID?  ( -- flag )
    _TSFT-CFIN-U @ 36 <> IF FALSE EXIT THEN
    _TSFT-CFIN-A @ _TSFT-CFIN-U @ CALLER-SPAN-STATUS IF FALSE EXIT THEN
    _TSFT-CFIN-A @ _TSFT-MSG !
    _TSFT-MSG @ C@ TLSHT-FINISHED =
    _TSFT-MSG @ 1+ _BE24@ 32 = AND ;

: _TSFT-CONTEXT-PHASE-VALID?  ( -- flag )
    _TSFT-TARGET @ _TSFT-THROUGH-CLIENT-FINISHED = IF
        _TSFT-CTX @ TLS-CTX.HS-STATE @ TLSH-CLIENT-FINISHED-PENDING =
        _TSFT-CTX @ TLS-RXW.SERVER-META TSM.FLIGHT-PHASE + @
        TLS-SERVER-FLIGHT-COMPLETE = AND
        _TSFT-CTX @ TLS-RXW.SERVER-META TSM.TRANSCRIPT-PHASE + @
        TLS-SERVER-TRANSCRIPT-SERVER-FINISHED = AND
        _TSFT-CTX @ TLS-RXW.SERVER-EMIT-META TSE.PHASE + @
        TLS-SERVER-EMIT-PHASE-FINISHED = AND EXIT
    THEN
    _TSFT-CTX @ TLS-CTX.HS-STATE @ TLSH-SERVER-HELLO =
    _TSFT-CTX @ TLS-RXW.SERVER-META TSM.FLIGHT-PHASE + @
    TLS-SERVER-FLIGHT-SERVER-HELLO = AND
    _TSFT-CTX @ TLS-RXW.SERVER-META TSM.TRANSCRIPT-PHASE + @
    TLS-SERVER-TRANSCRIPT-CH-SH = AND ;

: _TSFT-VALIDATE  ( -- ior )
    _TSFT-CTX @ DUP TLS-CTX-MEMBER? 0= IF DROP TLS-E-STATE EXIT THEN
    DUP TLS-CTX.STATE @ TLSS-HANDSHAKE =
    OVER TLS-CTX.ROLE @ TLS-ROLE-SERVER = AND
    OVER TLS-CTX.ERROR @ TLS-E-OK = AND
    OVER TLS-CRYPTO-PROFILE TLS-CRYPTO-AES128-SHA256 = AND
    OVER _TLS-SERVER-PINNED? AND 0= IF DROP TLS-E-STATE EXIT THEN
    _TSFT-CONTEXT-PHASE-VALID? 0= IF TLS-E-STATE EXIT THEN
    TLS-RXW.SERVER-META DUP _TSFT-META !
    DUP TSM.FLAGS + @ TSMF-CLIENT-HELLO-VALID AND 0= IF
        DROP TLS-E-STATE EXIT
    THEN
    DUP TSM.PHASE-OFF + @ 0<> IF DROP TLS-E-STATE EXIT THEN DROP
    _TSFT-META @ TSM.CH-LEN + @ DUP 4 <
    OVER _TSFT-META @ TSM.CH-FILLED + @ <> OR
    OVER TLS-SERVER-CH-CAPACITY > OR IF
        DROP TLS-E-STATE EXIT
    THEN _TSFT-CH-U !
    _TSFT-META @ TSM.SH-LEN + @ DUP _TSFT-SH-U !
    DUP 90 < SWAP TLS-SERVER-SH-MAX > OR IF
        TLS-E-STATE EXIT
    THEN
    _TSFT-CTX @ TLS-RXW.SERVER-CH 38 + C@ 90 +
    _TSFT-SH-U @ <> IF TLS-E-STATE EXIT THEN
    _TSFT-SERVER-HELLO-VALID? 0= IF TLS-E-STATE EXIT THEN
    _TSFT-META @ TSM.EE-LEN + @ DUP _TSFT-EE-U !
    DUP 6 < SWAP TLS-SERVER-EE-MAX > OR IF TLS-E-STATE EXIT THEN
    _TSFT-ENCRYPTED-EXTENSIONS-VALID? 0= IF TLS-E-STATE EXIT THEN
    _TSFT-META @ TSM.CHAIN-A + @ DUP 0= IF
        DROP TLS-E-STATE EXIT
    THEN _TSFT-CHAIN-A !
    _TSFT-META @ TSM.CHAIN-U + @ DUP 1 < IF
        DROP TLS-E-STATE EXIT
    THEN _TSFT-CHAIN-U !
    _TSFT-CHAIN-A @ _TSFT-CHAIN-U @ CALLER-SPAN-STATUS IF
        TLS-E-STATE EXIT
    THEN
    _TSFT-META @ TSM.CERT-COUNT + @ DUP 1 < IF
        DROP TLS-E-STATE EXIT
    THEN
    DUP TLS-CREDENTIAL-WIRE-LIST-MAX 5 / > IF
        DROP TLS-E-STATE EXIT
    THEN _TSFT-EXPECTED-COUNT !
    _TSFT-META @ TSM.WIRE-LIST-U + @ DUP _TSFT-WIRE-U !
    DUP 1 < SWAP TLS-CREDENTIAL-WIRE-LIST-MAX > OR IF
        TLS-E-STATE EXIT
    THEN
    TLS-CREDENTIAL-WIRE-LIST-MAX _TSFT-EXPECTED-COUNT @ 5 * -
    _TSFT-CHAIN-U @ < IF TLS-E-STATE EXIT THEN
    _TSFT-CHAIN-U @ _TSFT-EXPECTED-COUNT @ 5 * +
    _TSFT-WIRE-U @ <> IF TLS-E-STATE EXIT THEN
    _TSFT-TARGET @ _TSFT-THROUGH-CERTIFICATE = IF TLS-E-OK EXIT THEN
    _TSFT-TARGET @ _TSFT-THROUGH-CV = IF
        _TSFT-CV-VALID? IF TLS-E-OK ELSE TLS-E-STATE THEN EXIT
    THEN
    _TSFT-TARGET @ _TSFT-THROUGH-FINISHED < IF TLS-E-STATE EXIT THEN
    _TSFT-CV-VALID? 0= IF TLS-E-STATE EXIT THEN
    _TSFT-FINISHED-VALID? 0= IF TLS-E-STATE EXIT THEN
    _TSFT-TARGET @ _TSFT-THROUGH-CLIENT-FINISHED = IF
        _TSFT-CLIENT-FINISHED-VALID? 0= IF TLS-E-STATE EXIT THEN
    THEN
    TLS-E-OK ;

: _TSFT-UPDATE  ( addr len -- status )
    SHA256-UPDATE ;

: _TSFT-STREAM-CERTIFICATE  ( -- ior )
    _TSFT-CHAIN-A @ DUP _TSFT-POS !
    _TSFT-CHAIN-U @ + _TSFT-END !
    0 _TSFT-COUNT ! 0 _TSFT-WIRE-CHECK !
    BEGIN _TSFT-POS @ _TSFT-END @ < WHILE
        _TSFT-POS @ _TSFT-END @ DER-READ IF TLS-E-STATE EXIT THEN
        _DB-TAG @ 48 <> IF TLS-E-STATE EXIT THEN
        _DB-NEXT @ DUP _TSFT-NEXT ! _TSFT-POS @ - DUP
        1 < OVER 0xFFFFFF > OR IF DROP TLS-E-STATE EXIT THEN
        DUP _TSFT-CERT-U !
        _TSFT-ENTRY-HEADER _TLS-SERVER-CERTIFICATE-ENTRY-HEADER!
        _TSFT-ENTRY-HEADER 3 _TSFT-UPDATE DUP IF EXIT THEN DROP
        _TSFT-POS @ _TSFT-CERT-U @ _TSFT-UPDATE DUP IF EXIT THEN DROP
        _TSFT-ENTRY-EXTENSIONS 2 _TSFT-UPDATE DUP IF EXIT THEN DROP
        TLS-CREDENTIAL-WIRE-LIST-MAX _TSFT-WIRE-CHECK @ -
        _TSFT-CERT-U @ 5 + < IF TLS-E-STATE EXIT THEN
        _TSFT-CERT-U @ 5 + _TSFT-WIRE-CHECK +!
        _TSFT-COUNT @ 1+ DUP 0= IF
            DROP TLS-E-STATE EXIT
        THEN _TSFT-COUNT !
        _TSFT-NEXT @ _TSFT-POS !
    REPEAT
    _TSFT-POS @ _TSFT-END @ <>
    _TSFT-COUNT @ _TSFT-EXPECTED-COUNT @ <> OR
    _TSFT-WIRE-CHECK @ _TSFT-WIRE-U @ <> OR IF
        TLS-E-STATE EXIT
    THEN TLS-E-OK ;

: _TSFT-BODY  ( -- ior )
    _TSFT-VALIDATE DUP IF EXIT THEN DROP
    _TSFT-ENTRY-EXTENSIONS 2 0 FILL
    _TSFT-WIRE-U @ _TSFT-CERT-HEADER
    _TLS-SERVER-CERTIFICATE-HEADER!
    -1 _TSFT-TOUCHED !
    SHA256-INIT DUP IF EXIT THEN DROP
    _TSFT-CTX @ TLS-RXW.SERVER-CH _TSFT-CH-U @
    _TSFT-UPDATE DUP IF EXIT THEN DROP
    _TSFT-CTX @ TLS-RXW.SERVER-LEDGER TSL.SH + _TSFT-SH-U @
    _TSFT-UPDATE DUP IF EXIT THEN DROP
    _TSFT-CTX @ TLS-RXW.SERVER-LEDGER TSL.EE + _TSFT-EE-U @
    _TSFT-UPDATE DUP IF EXIT THEN DROP
    _TSFT-CERT-HEADER 8 _TSFT-UPDATE DUP IF EXIT THEN DROP
    _TSFT-STREAM-CERTIFICATE DUP IF EXIT THEN DROP
    _TSFT-TARGET @ _TSFT-THROUGH-CERTIFICATE > IF
        _TSFT-CV-A @ _TSFT-CV-U @
        _TSFT-UPDATE DUP IF EXIT THEN DROP
    THEN
    _TSFT-TARGET @ _TSFT-THROUGH-FINISHED >= IF
        _TSFT-FIN-A @ _TSFT-FIN-U @
        _TSFT-UPDATE DUP IF EXIT THEN DROP
    THEN
    _TSFT-TARGET @ _TSFT-THROUGH-CLIENT-FINISHED = IF
        _TSFT-CFIN-A @ _TSFT-CFIN-U @
        _TSFT-UPDATE DUP IF EXIT THEN DROP
    THEN
    _TSFT-DIGEST SHA256-FINAL DUP IF EXIT THEN DROP
    _TSFT-DIGEST _TLS-SERVER-TRANSCRIPT-STAGE 32 MOVE
    TLS-E-OK ;

: _TSFT-CLEAR  ( -- status )
    _TSFT-TOUCHED @ IF SHA256-CLEAR ELSE SHA256-OK THEN ;

: _TSFT-UNWIND  ( throw -- )
    >R _TSFT-CLEAR
    ?DUP IF R> DROP _TSFT-SCRATCH-WIPE THROW THEN
    _TSFT-SCRATCH-WIPE R> THROW ;

: _TSFT-FINISH  ( body-status -- ior )
    >R _TSFT-CLEAR
    ?DUP IF
        DROP R> DROP _TSFT-SCRATCH-WIPE TLS-E-HANDSHAKE-CRYPTO EXIT
    THEN
    R> DUP 0> IF DROP TLS-E-HANDSHAKE-CRYPTO THEN
    >R _TSFT-SCRATCH-WIPE R> ;

: _TSFT-GUARD  ( ctx xt -- ior )
    SWAP _TSFT-CTX !
    CATCH DUP IF _TSFT-UNWIND THEN DROP _TSFT-FINISH ;

: (_TLS-SERVER-CERTIFICATE-TRANSCRIPT-HASH)  ( ctx -- ior )
    _TLS-OWNER? 0= IF DROP TLS-E-BUSY EXIT THEN
    _TSFT-THROUGH-CERTIFICATE _TSFT-TARGET !
    0 _TSFT-CV-A ! 0 _TSFT-CV-U ! 0 _TSFT-FIN-A ! 0 _TSFT-FIN-U !
    0 _TSFT-CFIN-A ! 0 _TSFT-CFIN-U !
    0 _TSFT-TOUCHED !
    ['] _TSFT-BODY _TSFT-GUARD ;

: (_TLS-SERVER-TRANSCRIPT-THROUGH-CV-HASH)  ( ctx cv-a cv-u -- ior )
    _TLS-OWNER? 0= IF 2DROP DROP TLS-E-BUSY EXIT THEN
    _TSFT-CV-U ! _TSFT-CV-A ! 0 _TSFT-FIN-A ! 0 _TSFT-FIN-U !
    0 _TSFT-CFIN-A ! 0 _TSFT-CFIN-U !
    _TSFT-THROUGH-CV _TSFT-TARGET ! 0 _TSFT-TOUCHED !
    ['] _TSFT-BODY _TSFT-GUARD ;

: (_TLS-SERVER-TRANSCRIPT-THROUGH-FINISHED-HASH)
    ( ctx cv-a cv-u fin-a fin-u -- ior )
    _TLS-OWNER? 0= IF 2DROP 2DROP DROP TLS-E-BUSY EXIT THEN
    _TSFT-FIN-U ! _TSFT-FIN-A ! _TSFT-CV-U ! _TSFT-CV-A !
    0 _TSFT-CFIN-A ! 0 _TSFT-CFIN-U !
    _TSFT-THROUGH-FINISHED _TSFT-TARGET ! 0 _TSFT-TOUCHED !
    ['] _TSFT-BODY _TSFT-GUARD ;

: (_TLS-SERVER-TRANSCRIPT-THROUGH-CLIENT-FINISHED-HASH)
    ( ctx client-fin-a client-fin-u -- ior )
    _TLS-OWNER? 0= IF 2DROP DROP TLS-E-BUSY EXIT THEN
    _TSFT-CFIN-U ! _TSFT-CFIN-A !
    DUP TLS-RXW.SERVER-META DUP
    TSM.CV-LEN + @ _TSFT-CV-U !
    TSM.FIN-LEN + @ _TSFT-FIN-U !
    DUP TLS-RXW.SERVER-LEDGER TSL.CV + _TSFT-CV-A !
    DUP TLS-RXW.SERVER-LEDGER TSL.FIN + _TSFT-FIN-A !
    _TSFT-THROUGH-CLIENT-FINISHED _TSFT-TARGET ! 0 _TSFT-TOUCHED !
    ['] _TSFT-BODY _TSFT-GUARD ;

\ --- Key Schedule Phase 2 ---
\ TLS-KS-APPLICATION ( ctx -- status )
\   Complete the client-side application schedule after its Finished record
\   has been protected.  The split internal operations below also let the
\   server install only its write epoch after sending Server Finished, retain
\   the client handshake read epoch, and install the peer application read
\   epoch only after authenticating Client Finished.
VARIABLE _TKSA-CTX

: _TKSA-PENDING-WIPE ( -- )
    TLS-TEMP-SECRET 32 0 FILL TLS-TEMP-SECRET2 32 0 FILL ;

: _TKSA-FAIL ( ior -- ior )
    _TKSA-CTX @ ?DUP IF
        OVER OVER TLS-CTX.ERROR !
        DUP TLS-EXPORTER-WIPE
        DUP TLS-RECORD-SECRETS-WIPE
        TLS-HANDSHAKE-SECRETS-WIPE
    ELSE
        _TKSA-PENDING-WIPE
    THEN ;

: (TLS-KS-APPLICATION-DERIVE-HASH) ( ctx transcript-hash -- status )
    _TDS-HASH ! _TKSA-CTX !
    _TDS-HASH @ _TLS-SUPPLIED-HASH 32 MOVE
    _TKSA-CTX @ DUP 0= IF DROP TLS-E-STATE EXIT THEN
    DUP TLS-CTX.ERROR @ TLS-E-OK <> IF DROP TLS-E-STATE EXIT THEN
    TLS-CRYPTO-PROFILE TLS-CRYPTO-NONE = IF TLS-E-STATE EXIT THEN
    _TKSA-PENDING-WIPE
    _TKSA-CTX @ TLS-CTX.EXPORTER-MS 32 0 FILL
    \ 1. derived_hs = Expand-Label(HS, "derived", empty_hash, 32)
    _TKSA-CTX @ _TKSA-CTX @ TLS-CTX.HS-SECRET
    TLS-TEMP-SECRET TLS-DERIVE-DERIVED
    DUP IF _TKSA-FAIL EXIT THEN DROP
    \ 2. MS = HKDF-Extract(derived_hs, 0*32)
    _TKSA-CTX @ TLS-TEMP-SECRET 32  _TLS-ZERO-SECRET 32
    _TKSA-CTX @ TLS-CTX.MS-SECRET  TLS-HKDF-EXTRACT
    DUP IF _TKSA-FAIL EXIT THEN DROP
    \ 3. c_ap_traffic = Derive-Secret(MS, "c ap traffic", Hash(full))
    _TKSA-CTX @ _TKSA-CTX @ TLS-CTX.MS-SECRET
    TLS-L-C-AP-TR /TLS-L-C-AP-TR
    _TLS-SUPPLIED-HASH _TKSA-CTX @ TLS-CTX.C-AP-TRAFFIC
    (TLS-DERIVE-SECRET-HASH)
    DUP IF _TKSA-FAIL EXIT THEN DROP
    \ 4. s_ap_traffic = Derive-Secret(MS, "s ap traffic", Hash(full))
    _TKSA-CTX @ _TKSA-CTX @ TLS-CTX.MS-SECRET
    TLS-L-S-AP-TR /TLS-L-S-AP-TR
    _TLS-SUPPLIED-HASH _TKSA-CTX @ TLS-CTX.S-AP-TRAFFIC
    (TLS-DERIVE-SECRET-HASH)
    DUP IF _TKSA-FAIL EXIT THEN DROP
    \ 5. exporter_master_secret = Derive-Secret(MS, "exp master", Hash(full))
    _TKSA-CTX @ _TKSA-CTX @ TLS-CTX.MS-SECRET
    TLS-L-EXP-MASTER /TLS-L-EXP-MASTER
    _TLS-SUPPLIED-HASH TLS-TEMP-SECRET2 (TLS-DERIVE-SECRET-HASH)
    DUP IF _TKSA-FAIL EXIT THEN DROP
    \ Stage the exporter only after every derivation succeeds.  Establishment
    \ remains a separate authenticated publication boundary.
    TLS-TEMP-SECRET2 _TKSA-CTX @ TLS-CTX.EXPORTER-MS 32 MOVE
    _TKSA-PENDING-WIPE
    TLS-E-OK ;

: (TLS-KS-APPLICATION-DERIVE) ( ctx -- status )
    _TKSA-CTX !
    _TKSA-CTX @ TLS-HS-TRANSCRIPT TLS-HS-TR-LEN @ TLS-HS-HASH TLS-HASH
    DUP IF _TKSA-FAIL EXIT THEN DROP
    _TKSA-CTX @ TLS-HS-HASH (TLS-KS-APPLICATION-DERIVE-HASH) ;

: (TLS-KS-APPLICATION-WRITE) ( ctx -- status )
    _TKSA-CTX !
    _TKSA-CTX @ DUP _TLS-LOCAL-AP-TRAFFIC
    _TLS-INSTALL-WR-SECRET DUP IF _TKSA-FAIL EXIT THEN ;

: (TLS-KS-APPLICATION-READ) ( ctx -- status )
    _TKSA-CTX !
    _TKSA-CTX @ DUP _TLS-PEER-AP-TRAFFIC
    _TLS-INSTALL-RD-SECRET DUP IF _TKSA-FAIL EXIT THEN ;

: (TLS-KS-APPLICATION) ( ctx -- status )
    _TKSA-CTX !
    \ Both roles derive from the transcript through Server Finished.  The
    \ client has already authenticated that Finished; the server deliberately
    \ has not authenticated its peer until Client Finished arrives.
    _TKSA-CTX @ DUP 0= IF DROP TLS-E-STATE EXIT THEN
    DUP TLS-CTX.ERROR @ TLS-E-OK <> IF DROP TLS-E-STATE EXIT THEN
    DUP TLS-CRYPTO-PROFILE TLS-CRYPTO-NONE = IF DROP TLS-E-STATE EXIT THEN
    DUP TLS-CTX.HS-STATE @ TLSH-SERVER-FINISHED <> IF
        DROP TLS-E-STATE EXIT
    THEN
    DUP TLS-CTX.ROLE @ TLS-ROLE-CLIENT = IF
        TLS-CTX.PEER-AUTH @ 1 <> IF TLS-E-STATE EXIT THEN
    ELSE
        DUP TLS-CTX.ROLE @ TLS-ROLE-SERVER <> IF
            DROP TLS-E-STATE EXIT
        THEN
        TLS-CTX.PEER-AUTH @ 0<> IF TLS-E-STATE EXIT THEN
    THEN
    \ A configured protocol is required, exact, and not published until the
    \ complete EncryptedExtensions message has passed validation.
    _TKSA-CTX @ TLS-CTX.ALPN-NAME-LEN @ DUP 0> IF
        _TKSA-CTX @ TLS-CTX.ALPN-SELECTED-LEN @ <>
        IF TLS-E-STATE EXIT THEN
    ELSE
        DROP
        _TKSA-CTX @ TLS-CTX.ALPN-SELECTED-LEN @ 0<> IF
            TLS-E-STATE EXIT
        THEN
    THEN
    _TKSA-CTX @ (TLS-KS-APPLICATION-DERIVE)
    DUP IF EXIT THEN DROP
    _TKSA-CTX @ (TLS-KS-APPLICATION-WRITE)
    DUP IF EXIT THEN DROP
    _TKSA-CTX @ TLS-CTX.ROLE @ TLS-ROLE-CLIENT = IF
        _TKSA-CTX @ (TLS-KS-APPLICATION-READ)
        DUP IF EXIT THEN DROP
        TLSH-APPLICATION-READY _TKSA-CTX @ TLS-CTX.HS-STATE !
    ELSE
        \ Preserve the C-HS read key and its sequence until Client Finished
        \ has been decrypted, verified, and appended by the server engine.
        TLSH-CLIENT-FINISHED-PENDING _TKSA-CTX @ TLS-CTX.HS-STATE !
    THEN
    TLS-E-OK
;

\ Internal server cutover.  The caller must have verified and appended Client
\ Finished while RD still names the C-HS epoch.  Authentication is published
\ only after the C-AP read epoch installs successfully.
: (TLS-KS-SERVER-READ-APPLICATION) ( ctx -- status )
    _TKSA-CTX !
    _TKSA-CTX @ DUP 0= IF DROP TLS-E-STATE EXIT THEN
    DUP TLS-CTX.ERROR @ TLS-E-OK <> IF DROP TLS-E-STATE EXIT THEN
    DUP TLS-CTX.ROLE @ TLS-ROLE-SERVER <>
    OVER TLS-CTX.HS-STATE @ TLSH-CLIENT-FINISHED-PENDING <> OR
    OVER TLS-CTX.PEER-AUTH @ 0<> OR IF
        DROP TLS-E-STATE EXIT
    THEN DROP
    \ This server-only cutover must not use _TKSA-FAIL: a failed C-AP read
    \ installation is terminal, but the already-valid S-AP write epoch must
    \ survive long enough for the transport adapter to emit a fatal alert.
    _TKSA-CTX @ DUP _TLS-PEER-AP-TRAFFIC
    _TLS-INSTALL-RD-SECRET DUP IF
        _TKSA-CTX @ TLS-READ-SECRET-WIPE EXIT
    THEN DROP
    1 _TKSA-CTX @ TLS-CTX.PEER-AUTH !
    TLSH-APPLICATION-READY _TKSA-CTX @ TLS-CTX.HS-STATE !
    TLS-E-OK ;

: TLS-KS-APPLICATION ( ctx -- status )
    TLS-OWNER-TRY IF DROP TLS-E-BUSY EXIT THEN
    DUP DUP _TLS-SERVER-FLIGHT-ACTIVE?
    SWAP _TLS-SERVER-INGRESS-ACTIVE? OR IF
        DROP TLS-E-BUSY _TLS-OWNER-RETURN EXIT
    THEN
    (TLS-KS-APPLICATION) _TLS-OWNER-RETURN ;

\ --- ClientHello Builder ---
\ TLS-BUILD-CLIENT-HELLO ( ctx -- addr len )
\   Build either a standard public-web profile (0x1301 + X25519) or the
\   explicit private hybrid profile (0x1301/0xFF01 + 0xFE00/X25519).
\   The private profile combines X25519 with ML-KEM-512 and is never offered
\   by ordinary TLS-CONNECT callers.
\   Appends handshake message to transcript.
\   Returns buffer address and total length.

\ (TLS-SNI-HOST and TLS-SNI-LEN moved to §16.7d above)

VARIABLE _TBCH-CTX
VARIABLE _TBCH-POS
VARIABLE _TBCH-HYBRID
VARIABLE _TBCH-FIXED

\ Helper: store byte at current position, advance.
: _TBCH-C! ( byte -- )
    TLS-CH-BUF _TBCH-POS @ + C!  1 _TBCH-POS +! ;

: _TBCH-W! ( u16 -- )  DUP 8 RSHIFT _TBCH-C!  255 AND _TBCH-C! ;

: TLS-BUILD-CLIENT-HELLO ( ctx -- addr len )
    DUP 0= IF DROP 0 0 EXIT THEN
    _TBCH-CTX !
    \ Direct low-level builders historically receive a zeroed context.  Seal
    \ that not-yet-live context as a client here; reject any explicit role
    \ conflict rather than preserving an unsafe ambient cryptographic mode.
    _TBCH-CTX @ TLS-CTX.ROLE @ TLS-ROLE-NONE = IF
        TLS-ROLE-CLIENT _TBCH-CTX @ TLS-CTX.ROLE !
    THEN
    _TBCH-CTX @ TLS-CTX.ROLE @ TLS-ROLE-CLIENT <> IF 0 0 EXIT THEN
    _TBCH-CTX @ TLS-CTX.SUITE @ 0<>
    _TBCH-CTX @ TLS-CTX.HASH-ID @ 0<> OR IF 0 0 EXIT THEN
    TLS-SNI-LEN @ DUP 0< SWAP TLS-SNI-HOST-CAPACITY > OR IF
        0 0 EXIT
    THEN
    _TBCH-CTX @ TLS-CTX.HELLO-PROFILE @
    DUP TLS-HELLO-STANDARD < SWAP TLS-HELLO-HYBRID > OR IF 0 0 EXIT THEN
    _TBCH-CTX @ TLS-CTX.HELLO-PROFILE @ TLS-HELLO-HYBRID =
    _TBCH-HYBRID !
    TLS-SNI-LEN @ 0> IF
        TLS-SNI-HOST TLS-SNI-LEN @ FALSE DNS-NAME-VALID? 0=
        IF 0 0 EXIT THEN
    THEN
    \ Seal the temporary HTTP selector only after every non-ALPN input has
    \ passed validation.  Every admitted maximum now fits the arena, so the
    \ remaining size preflight cannot expose a partially prepared attempt.
    _TBCH-CTX @ _TLS-ALPN-PREPARE IF 0 0 EXIT THEN
    _TBCH-CTX @ TLS-CTX.ALPN-NAME-LEN @
    DUP 0< SWAP TLS-ALPN-NAME-MAX > OR IF 0 0 EXIT THEN
    \ Compute and bound the complete record before changing any TLS state.
    \ Fixed extension bytes, then the fixed body.  The standard hello also
    \ offers TLS 1.2: two more suites, a second version, PKCS #1 schemes
    \ for a ServerKeyExchange, secp256r1 for its ECDHE, and
    \ ec_point_formats, extended_master_secret and renegotiation_info.
    _TBCH-HYBRID @ IF 927 77 ELSE 114 79 THEN
    _TBCH-FIXED !
    TLS-SNI-LEN @ 0> IF TLS-SNI-LEN @ 9 + + THEN
    _TBCH-CTX @ TLS-CTX.ALPN-NAME-LEN @ ?DUP IF 7 + + THEN
    DUP _TBCH-FIXED @ + 9 + TLS-CH-BUF-CAPACITY > IF
        DROP 0 0 EXIT
    THEN
    >R
    TLS-TR-RESET
    TLS-HS-RBUF-RESET
    _TPC-RESET
    0 _TBCH-CTX @ TLS-CTX.PEER-AUTH !
    TLS-ALPN-NONE _TBCH-CTX @ TLS-CTX.ALPN-NEGOTIATED !
    0 _TBCH-CTX @ TLS-CTX.ALPN-SELECTED-LEN !
    0 _TBCH-POS !
    \ Generate the standard X25519 share. Private hybrid callers additionally
    \ generate an ML-KEM-512 keypair for their private-use share.
    X25519-KEYGEN
    X25519-PRIV _TBCH-CTX @ TLS-CTX.MY-PRIVKEY 32 CMOVE
    X25519-PUB  _TBCH-CTX @ TLS-CTX.MY-PUBKEY  32 CMOVE
    _TBCH-HYBRID @ IF
        64 0 DO RANDOM8 TLS-HS-KYBER-SEED I + C! LOOP
        TLS-HS-KYBER-SEED TLS-HS-KYBER-PK TLS-HS-KYBER-SK KYBER-KEYGEN
    THEN
    TLS-GROUP-X25519 TLS-HS-GROUP !   \ default until server picks
    \ R: preflighted extension length
    \ --- [0] TLS Record Header (5 bytes) ---
    TLS-CT-HANDSHAKE _TBCH-C!                     \ [0] = 22
    3 _TBCH-C!   1 _TBCH-C!                       \ [1-2] = 0x0301
    R@ _TBCH-FIXED @ 4 + + DUP 8 RSHIFT _TBCH-C! \ [3-4] fragment_length
    255 AND _TBCH-C!
    \ --- [5] Handshake Header (4 bytes) ---
    TLSHT-CLIENT-HELLO _TBCH-C!                   \ [5] = 1
    R@ _TBCH-FIXED @ + DUP 16 RSHIFT 255 AND _TBCH-C! \ [6-8] hs_length
    DUP 8 RSHIFT 255 AND _TBCH-C!
    255 AND _TBCH-C!
    \ --- [9] ClientHello Body ---
    3 _TBCH-C!   3 _TBCH-C!                       \ [9-10] version 0x0303
    32 0 DO RANDOM8 _TBCH-C! LOOP                 \ [11-42] random
    TLS-CH-BUF 11 + _TBCH-CTX @ TLS-CTX.CLIENT-RANDOM 32 CMOVE
    32 _TBCH-C!                                    \ [43] sid_len=32
    32 0 DO RANDOM8 _TBCH-C! LOOP                 \ [44-75] sid
    0 _TBCH-C!
    _TBCH-HYBRID @ IF 4 ELSE 6 THEN _TBCH-C!      \ cipher suites length
    19 _TBCH-C!  1 _TBCH-C!                       \ [78-79] 0x1301 (standard)
    _TBCH-HYBRID @ IF
        255 _TBCH-C!  1 _TBCH-C!                  \ 0xFF01 private suite
    ELSE
        \ TLS 1.2's suites, ECDHE_RSA with AES-128 first (RFC 9325 4.2.1).
        TLS-SUITE-ECDHE-RSA-AES128 _TBCH-W!
        TLS-SUITE-ECDHE-ECDSA-AES128 _TBCH-W!
    THEN
    1 _TBCH-C!                                     \ comp_len=1
    0 _TBCH-C!                                     \ null compression
    R@ 8 RSHIFT _TBCH-C!                          \ extensions length
    R> 255 AND _TBCH-C!
    \ --- Extensions (starting at [86]) ---
    \ 1. SNI (0x0000) — only if hostname is set
    TLS-SNI-LEN @ 0> IF
        0 _TBCH-C!  0 _TBCH-C!                    \ type = 0x0000
        TLS-SNI-LEN @ 5 + DUP 8 RSHIFT _TBCH-C!  \ ext_len = 5+N
        255 AND _TBCH-C!
        TLS-SNI-LEN @ 3 + DUP 8 RSHIFT _TBCH-C!  \ server_name_list_len = 3+N
        255 AND _TBCH-C!
        0 _TBCH-C!                                 \ name_type = 0 (host_name)
        TLS-SNI-LEN @ DUP 8 RSHIFT _TBCH-C!       \ name_len
        255 AND _TBCH-C!
        TLS-SNI-HOST TLS-CH-BUF _TBCH-POS @ +     \ copy hostname
        TLS-SNI-LEN @ CMOVE
        TLS-SNI-LEN @ _TBCH-POS +!
    THEN
    \ 2. supported_versions (0x002B): TLS 1.3, and for the standard hello
    \ TLS 1.2 after it (7 or 9 bytes)
    0 _TBCH-C!  43 _TBCH-C!                       \ type = 0x002B
    _TBCH-HYBRID @ IF
        0 _TBCH-C!  3  _TBCH-C!                   \ ext_len = 3
        2 _TBCH-C!                                 \ versions_len = 2
        3 _TBCH-C!  4  _TBCH-C!                   \ 0x0304 (TLS 1.3)
    ELSE
        0 _TBCH-C!  5  _TBCH-C!                   \ ext_len = 5
        4 _TBCH-C!                                 \ versions_len = 4
        3 _TBCH-C!  4  _TBCH-C!                   \ 0x0304 (TLS 1.3)
        3 _TBCH-C!  3  _TBCH-C!                   \ 0x0303 (TLS 1.2)
    THEN
    \ 3. key_share (0x0033)
    0 _TBCH-C!  51 _TBCH-C!
    _TBCH-HYBRID @ IF
        3 _TBCH-C!  106 _TBCH-C!                  \ ext_len=874
        3 _TBCH-C!  104 _TBCH-C!                  \ entries_len=872
        TLS-GROUP-HYBRID-PQ DUP 8 RSHIFT _TBCH-C!
        255 AND _TBCH-C!                           \ private group 0xFE00
        3 _TBCH-C!  64 _TBCH-C!                   \ key_len=832
        _TBCH-CTX @ TLS-CTX.MY-PUBKEY
        TLS-CH-BUF _TBCH-POS @ + 32 CMOVE
        32 _TBCH-POS +!
        TLS-HS-KYBER-PK TLS-CH-BUF _TBCH-POS @ + 800 CMOVE
        800 _TBCH-POS +!
    ELSE
        0 _TBCH-C!  38 _TBCH-C!                   \ ext_len=38
        0 _TBCH-C!  36 _TBCH-C!                   \ entries_len=36
    THEN
    \ Standard X25519 entry (also provides hybrid fallback).
    0 _TBCH-C!  29 _TBCH-C!                       \ group = x25519 (0x001D)
    0 _TBCH-C!  32 _TBCH-C!                       \ key_len = 32
    _TBCH-CTX @ TLS-CTX.MY-PUBKEY                  \ copy public key
    TLS-CH-BUF _TBCH-POS @ + 32 CMOVE
    32 _TBCH-POS +!
    \ 4. signature_algorithms (0x000D): CertificateVerify schemes, and for
    \ the standard hello the PKCS #1 schemes a TLS 1.2 ServerKeyExchange may
    \ use.  TLS 1.3's CertificateVerify still refuses those, and nothing
    \ offers SHA-1.
    0 _TBCH-C!  13 _TBCH-C!                       \ type = 0x000D
    _TBCH-HYBRID @ IF
        0 _TBCH-C!  12 _TBCH-C!                   \ ext_len = 12
        0 _TBCH-C!  10 _TBCH-C!                   \ list_len = 10 (5 algos)
    ELSE
        0 _TBCH-C!  18 _TBCH-C!                   \ ext_len = 18
        0 _TBCH-C!  16 _TBCH-C!                   \ list_len = 16 (8 algos)
    THEN
    4 _TBCH-C!  3  _TBCH-C!                       \ ECDSA-P256-SHA256 (0x0403)
    5 _TBCH-C!  3  _TBCH-C!                       \ ECDSA-P384-SHA384 (0x0503)
    8 _TBCH-C!  4  _TBCH-C!                       \ RSA-PSS-RSAE-SHA256 (0x0804)
    8 _TBCH-C!  5  _TBCH-C!                       \ RSA-PSS-RSAE-SHA384 (0x0805)
    8 _TBCH-C!  6  _TBCH-C!                       \ RSA-PSS-RSAE-SHA512 (0x0806)
    _TBCH-HYBRID @ 0= IF
        4 _TBCH-C!  1  _TBCH-C!                   \ RSA-PKCS1-SHA256 (0x0401)
        5 _TBCH-C!  1  _TBCH-C!                   \ RSA-PKCS1-SHA384 (0x0501)
        6 _TBCH-C!  1  _TBCH-C!                   \ RSA-PKCS1-SHA512 (0x0601)
    THEN
    \ 5. signature_algorithms_cert (0x0032): certificate signatures
    0 _TBCH-C!  50 _TBCH-C!                       \ type = 0x0032
    0 _TBCH-C!  12 _TBCH-C!                       \ ext_len = 12
    0 _TBCH-C!  10 _TBCH-C!                       \ list_len = 10 (5 algos)
    4 _TBCH-C!  3  _TBCH-C!                       \ ECDSA-P256-SHA256 (0x0403)
    5 _TBCH-C!  3  _TBCH-C!                       \ ECDSA-P384-SHA384 (0x0503)
    4 _TBCH-C!  1  _TBCH-C!                       \ RSA-PKCS1-SHA256 (0x0401)
    5 _TBCH-C!  1  _TBCH-C!                       \ RSA-PKCS1-SHA384 (0x0501)
    6 _TBCH-C!  1  _TBCH-C!                       \ RSA-PKCS1-SHA512 (0x0601)
    \ 6. supported_groups (0x000A): two groups in either hello
    0 _TBCH-C!  10 _TBCH-C!                       \ type = 0x000A
    0 _TBCH-C!  6 _TBCH-C!                        \ ext_len = 6
    0 _TBCH-C!  4 _TBCH-C!                        \ list_len = 4
    _TBCH-HYBRID @ IF
        TLS-GROUP-HYBRID-PQ DUP 8 RSHIFT _TBCH-C!
        255 AND _TBCH-C!
    THEN
    0 _TBCH-C!  29 _TBCH-C!                       \ x25519 (0x001D)
    _TBCH-HYBRID @ 0= IF
        \ TLS 1.2's ECDHE may also use secp256r1 (RFC 9325 4.2.1), after
        \ x25519; TLS 1.3's key_share stays x25519's alone.
        0 _TBCH-C!  23 _TBCH-C!                   \ secp256r1 (0x0017)
        \ For TLS 1.2 (RFC 9325 3.5, 4.2.1): uncompressed points only,
        \ the extended master secret, and an empty renegotiation_info.
        0 _TBCH-C!  11 _TBCH-C!                   \ ec_point_formats (0x000B)
        0 _TBCH-C!  2  _TBCH-C!                   \ ext_len = 2
        1 _TBCH-C!  0  _TBCH-C!                   \ [uncompressed]
        0 _TBCH-C!  23 _TBCH-C!                   \ extended_master_secret (0x0017)
        0 _TBCH-C!  0  _TBCH-C!                   \ ext_len = 0
        255 _TBCH-C!  1 _TBCH-C!                  \ renegotiation_info (0xFF01)
        0 _TBCH-C!  1  _TBCH-C!                   \ ext_len = 1
        0 _TBCH-C!                                 \ renegotiated_connection = empty
    THEN
    \ 7. ALPN (0x0010), offering the caller's one exact required protocol.
    _TBCH-CTX @ TLS-CH-BUF _TBCH-POS @ +
    TLS-CH-BUF-CAPACITY _TBCH-POS @ - TLS-ALPN-BUILD-OFFER
    DUP IF 2DROP 0 0 EXIT THEN DROP _TBCH-POS +!
    \ Set handshake state; a search an earlier handshake left pending ends.
    X509-PATH-ABANDON
    TLSS-HANDSHAKE _TBCH-CTX @ TLS-CTX.STATE !
    TLSH-CLIENT-HELLO-SENT _TBCH-CTX @ TLS-CTX.HS-STATE !
    \ Append handshake message to transcript (skip 5-byte record header)
    TLS-CH-BUF 5 +  _TBCH-POS @ 5 -  TLS-TR-APPEND
    \ Return buffer + total length
    TLS-CH-BUF _TBCH-POS @
;

\ --- ServerHello Parser ---
\ TLS-PARSE-SERVER-HELLO ( ctx msg mlen -- flag )
\   Parse ServerHello handshake message (without TLS record header).
\   msg starts at handshake type byte.  Extracts peer X25519 public key.
\   Seals the negotiated suite/hash pair into the client context only after
\   the complete message validates.
\   Returns 0 on success, -1 on error.
VARIABLE _TPSH-CTX
VARIABLE _TPSH-MSG
VARIABLE _TPSH-MLEN
VARIABLE _TPSH-POS
VARIABLE _TPSH-SIDLEN
VARIABLE _TPSH-EXTLEN
VARIABLE _TPSH-ETYPE
VARIABLE _TPSH-ELEN
VARIABLE _TPSH-SUITE
VARIABLE _TPSH-END
VARIABLE _TPSH-EEND
VARIABLE _TPSH-KLEN
VARIABLE _TPSH-SEEN-VERSION
VARIABLE _TPSH-SEEN-KEYSHARE

\ The outcome of the server's ALPN answer, in TLS 1.3's EncryptedExtensions
\ or TLS 1.2's ServerHello: SEEN? says whether the server sent the
\ extension, already checked against the one name offered, and LEN is the
\ selected name's length.  An offer needs its selection and a selection
\ needs its offer.  Answers 0 or -1.
: _TLS-ALPN-SETTLE  ( ctx seen? len -- flag )
    >R
    OVER TLS-CTX.ALPN-NAME-LEN @ 0> OVER 0= AND IF R> DROP 2DROP -1 EXIT THEN
    OVER TLS-CTX.ALPN-NAME-LEN @ 0= OVER AND IF R> DROP 2DROP -1 EXIT THEN
    IF
        R@ OVER TLS-CTX.ALPN-SELECTED-LEN !
        DUP TLS-CTX.ALPN-PROFILE @ TLS-ALPN-HTTP11 = IF
            TLS-ALPN-HTTP11 OVER TLS-CTX.ALPN-NEGOTIATED !
        THEN
    THEN DROP R> DROP 0 ;

\ --- TLS 1.2 ServerHello (RFC 5246 7.4.1.3, RFC 9325) ---
\ A ServerHello without supported_versions negotiates TLS 1.2, which this
\ client accepts only with one of the two suites it offered, no
\ compression, the extended master secret and an empty
\ renegotiation_info, and only extensions it asked for.  A server random
\ that ends in RFC 8446's downgrade sentinel is refused, since this client
\ offered TLS 1.3.
: TLS-SUITE-12?  ( suite -- flag )
    DUP TLS-SUITE-ECDHE-RSA-AES128 = SWAP TLS-SUITE-ECDHE-ECDSA-AES128 = OR ;

CREATE TLS12-DOWNGRADE  68 C, 79 C, 87 C, 78 C, 71 C, 82 C, 68 C,  \ "DOWNGRD"

: _TLS12-DOWNGRADE?  ( random -- flag )
    24 + DUP TLS12-DOWNGRADE 7 _XC-BYTES= SWAP 7 + C@ 2 < AND ;

1  CONSTANT _T12SH-SNI
2  CONSTANT _T12SH-EPF
4  CONSTANT _T12SH-EMS
8  CONSTANT _T12SH-RI
16 CONSTANT _T12SH-ALPN
VARIABLE _T12SH-SEEN
VARIABLE _T12SH-ALPN-LEN
VARIABLE _T12SH-P

\ Marks BIT seen and answers whether it was not seen before.
: _T12SH-ONCE  ( bit -- ok? )
    DUP _T12SH-SEEN @ AND IF DROP 0 EXIT THEN _T12SH-SEEN @ OR _T12SH-SEEN ! -1 ;

\ An ECPointFormatList holding the uncompressed format (0).
: _T12SH-EPF-OK?  ( a u -- flag )
    DUP 2 < IF 2DROP 0 EXIT THEN
    OVER C@ OVER 1- <> IF 2DROP 0 EXIT THEN
    1- SWAP 1+ SWAP
    0 ?DO DUP I + C@ 0= IF DROP -1 UNLOOP EXIT THEN LOOP DROP 0 ;

\ One extension of a TLS 1.2 ServerHello, by type, body and length.
: _T12SH-EXT  ( type a u -- ok? )
    ROT
    DUP 0 = IF DROP NIP 0= _T12SH-SNI _T12SH-ONCE AND EXIT THEN
    DUP 23 = IF DROP NIP 0= _T12SH-EMS _T12SH-ONCE AND EXIT THEN
    DUP 65281 = IF
        DROP 1 = SWAP C@ 0= AND _T12SH-RI _T12SH-ONCE AND EXIT
    THEN
    DUP 11 = IF DROP _T12SH-EPF-OK? _T12SH-EPF _T12SH-ONCE AND EXIT THEN
    DUP 16 = IF
        DROP _T12SH-ALPN _T12SH-ONCE 0= IF 2DROP 0 EXIT THEN
        _TPSH-CTX @ 2 PICK 2 PICK TLS-ALPN-CHECK-SELECTION IF 2DROP 0 EXIT THEN
        DROP 2 + C@ _T12SH-ALPN-LEN ! -1 EXIT
    THEN
    DROP 2DROP 0 ;

\ Every extension of the ServerHello's block, under TLS 1.2's rules.
\ Whether the one name ClientHello offered is http/1.1.
: _T12SH-HTTP11-OFFERED?  ( -- flag )
    _TPSH-CTX @ TLS-CTX.ALPN-NAME-LEN @ /TLS-ALPN-HTTP11-NAME = IF
        _TPSH-CTX @ TLS-CTX.ALPN-NAME TLS-ALPN-HTTP11-NAME
        /TLS-ALPN-HTTP11-NAME _XC-BYTES=
    ELSE
        0
    THEN ;

: _T12SH-EXTS  ( -- flag )
    0 _T12SH-SEEN ! 0 _T12SH-ALPN-LEN !
    _TPSH-EEND @ _TPSH-EXTLEN @ - _T12SH-P !
    BEGIN _T12SH-P @ _TPSH-EEND @ < WHILE
        _T12SH-P @ 4 + _TPSH-EEND @ > IF -1 EXIT THEN
        _T12SH-P @ 2 + _BE16@ _TPSH-ELEN !
        _T12SH-P @ 4 + _TPSH-ELEN @ + _TPSH-EEND @ > IF -1 EXIT THEN
        _T12SH-P @ _BE16@ _T12SH-P @ 4 + _TPSH-ELEN @ _T12SH-EXT 0= IF
            -1 EXIT
        THEN
        _T12SH-P @ 4 + _TPSH-ELEN @ + _T12SH-P !
    REPEAT
    _T12SH-SEEN @ _T12SH-EMS AND 0= IF -1 EXIT THEN
    _T12SH-SEEN @ _T12SH-RI AND 0= IF -1 EXIT THEN
    \ A TLS 1.2 server may answer no ALPN, and HTTPS then runs HTTP/1.1, so
    \ an offer of http/1.1 stands as selected.  An answer the server does
    \ send must still be the one name offered, as in TLS 1.3.
    _T12SH-SEEN @ _T12SH-ALPN AND 0= _T12SH-HTTP11-OFFERED? AND IF
        _TPSH-CTX @ -1 /TLS-ALPN-HTTP11-NAME _TLS-ALPN-SETTLE EXIT
    THEN
    _TPSH-CTX @ _T12SH-SEEN @ _T12SH-ALPN AND 0<> _T12SH-ALPN-LEN @
    _TLS-ALPN-SETTLE ;

\ Accepts the parsed ServerHello as TLS 1.2's and seals its suite.
: _TLS12-SH-ACCEPT  ( -- flag )
    _TPSH-SEEN-KEYSHARE @ IF -1 EXIT THEN
    _TPSH-SUITE @ TLS-SUITE-12? 0= IF -1 EXIT THEN
    _TPSH-CTX @ TLS-CTX.HELLO-PROFILE @ TLS-HELLO-STANDARD <> IF -1 EXIT THEN
    _TPSH-MSG @ 6 + _TLS12-DOWNGRADE? IF -1 EXIT THEN
    _T12SH-EXTS IF -1 EXIT THEN
    _TPSH-MSG @ 6 + _TPSH-CTX @ TLS-CTX.SERVER-RANDOM 32 CMOVE
    \ HASH-ID first and SUITE last, as for TLS 1.3.
    TLS-HASH-SHA256 _TPSH-CTX @ TLS-CTX.HASH-ID !
    _TPSH-SUITE @ _TPSH-CTX @ TLS-CTX.SUITE !
    0 ;

CREATE TLS-HRR-RANDOM
    207 C, 33 C, 173 C, 116 C, 229 C, 154 C, 97 C, 17 C,
    190 C, 29 C, 140 C, 2 C, 30 C, 101 C, 184 C, 145 C,
    194 C, 162 C, 17 C, 22 C, 122 C, 187 C, 140 C, 94 C,
    7 C, 158 C, 9 C, 226 C, 200 C, 168 C, 51 C, 156 C,

: TLS-PARSE-SERVER-HELLO ( ctx msg mlen -- flag )
    _TPSH-MLEN !  _TPSH-MSG !  _TPSH-CTX !
    0 _TPSH-SEEN-VERSION ! 0 _TPSH-SEEN-KEYSHARE !
    _TPSH-CTX @ 0= IF -1 EXIT THEN
    _TPSH-CTX @ TLS-CTX.ROLE @ TLS-ROLE-CLIENT <> IF -1 EXIT THEN
    _TPSH-CTX @ TLS-CTX.SUITE @ 0<>
    _TPSH-CTX @ TLS-CTX.HASH-ID @ 0<> OR IF -1 EXIT THEN
    _TPSH-MLEN @ 44 < IF -1 EXIT THEN
    _TPSH-MSG @ C@ TLSHT-SERVER-HELLO <> IF -1 EXIT THEN
    _TPSH-MSG @ 1+ _BE24@ _TPSH-MLEN @ 4 - <> IF -1 EXIT THEN
    _TPSH-MSG @ _TPSH-MLEN @ + _TPSH-END !
    _TPSH-MSG @ 4 + _BE16@ 771 <> IF -1 EXIT THEN
    _TPSH-MSG @ 6 + TLS-HRR-RANDOM 32 _XC-BYTES= IF -1 EXIT THEN

    _TPSH-MSG @ 38 + C@ _TPSH-SIDLEN !
    _TPSH-SIDLEN @ 32 > IF -1 EXIT THEN
    39 _TPSH-SIDLEN @ + _TPSH-POS !
    _TPSH-MSG @ _TPSH-POS @ + 5 + _TPSH-END @ > IF -1 EXIT THEN
    _TPSH-MSG @ _TPSH-POS @ + _BE16@ _TPSH-SUITE !
    _TPSH-SUITE @ TLS-SUITE-AES128-SHA256 <>
    _TPSH-SUITE @ TLS-SUITE-X25519-SHA3 <> AND
    _TPSH-SUITE @ TLS-SUITE-12? 0= AND IF -1 EXIT THEN
    _TPSH-CTX @ TLS-CTX.HELLO-PROFILE @ TLS-HELLO-STANDARD =
    _TPSH-SUITE @ TLS-SUITE-X25519-SHA3 = AND IF -1 EXIT THEN
    _TPSH-POS @ 2 + _TPSH-POS !
    _TPSH-MSG @ _TPSH-POS @ + C@ 0<> IF -1 EXIT THEN
    _TPSH-POS @ 1+ _TPSH-POS !
    _TPSH-MSG @ _TPSH-POS @ + _BE16@ _TPSH-EXTLEN !
    _TPSH-POS @ 2 + _TPSH-POS !
    _TPSH-MSG @ _TPSH-POS @ + _TPSH-EXTLEN @ + _TPSH-EEND !
    _TPSH-EEND @ _TPSH-END @ <> IF -1 EXIT THEN

    BEGIN _TPSH-MSG @ _TPSH-POS @ + _TPSH-EEND @ < WHILE
        _TPSH-MSG @ _TPSH-POS @ + 4 + _TPSH-EEND @ > IF -1 EXIT THEN
        _TPSH-MSG @ _TPSH-POS @ + DUP _BE16@ _TPSH-ETYPE !
        2 + _BE16@ _TPSH-ELEN !
        _TPSH-POS @ 4 + _TPSH-POS !
        _TPSH-MSG @ _TPSH-POS @ + _TPSH-ELEN @ + _TPSH-EEND @ > IF -1 EXIT THEN

        _TPSH-ETYPE @ 51 = IF
            _TPSH-SEEN-KEYSHARE @ IF -1 EXIT THEN
            1 _TPSH-SEEN-KEYSHARE !
            _TPSH-ELEN @ 4 < IF -1 EXIT THEN
            _TPSH-MSG @ _TPSH-POS @ + DUP _BE16@
            DUP TLS-HS-GROUP !
            SWAP 2 + _BE16@ _TPSH-KLEN !
            _TPSH-KLEN @ 4 + _TPSH-ELEN @ <> IF DROP -1 EXIT THEN
            \ After a HelloRetryRequest the share is of the group it named.
            DUP _TPSH-CTX @ TLS-CTX.KX-GROUP @ ?DUP 0= IF TLS-GROUP-X25519 THEN <>
            _TPSH-CTX @ TLS-CTX.HRR-SUITE @ 0<> AND IF DROP -1 EXIT THEN
            DUP TLS-GROUP-X25519 = IF
                DROP
                _TPSH-KLEN @ 32 <> IF -1 EXIT THEN
                _TPSH-MSG @ _TPSH-POS @ 4 + +
                _TPSH-CTX @ TLS-CTX.PEER-PUBKEY 32 CMOVE
            ELSE DUP TLS-GROUP-SECP256R1 = IF
                DROP
                _TPSH-CTX @ TLS-CTX.HRR-SUITE @ 0= IF -1 EXIT THEN
                _TPSH-KLEN @ 65 <> IF -1 EXIT THEN
                _TPSH-MSG @ _TPSH-POS @ 4 + + _EPV-PUBKEY-VALID? 0= IF -1 EXIT THEN
                _EPV-QX _TPSH-CTX @ TLS-CTX.PEER-POINT 32 MOVE
                _EPV-QY _TPSH-CTX @ TLS-CTX.PEER-POINT 32 + 32 MOVE
            ELSE TLS-GROUP-HYBRID-PQ = IF
                _TPSH-CTX @ TLS-CTX.HELLO-PROFILE @ TLS-HELLO-HYBRID <>
                IF -1 EXIT THEN
                _TPSH-KLEN @ 800 <> IF -1 EXIT THEN
                _TPSH-MSG @ _TPSH-POS @ 4 + +
                DUP _TPSH-CTX @ TLS-CTX.PEER-PUBKEY 32 CMOVE
                32 + TLS-HS-KYBER-CT 768 CMOVE
            ELSE
                -1 EXIT
            THEN THEN THEN
        THEN

        _TPSH-ETYPE @ 43 = IF
            _TPSH-SEEN-VERSION @ IF -1 EXIT THEN
            1 _TPSH-SEEN-VERSION !
            _TPSH-ELEN @ 2 <> IF -1 EXIT THEN
            _TPSH-MSG @ _TPSH-POS @ + _BE16@ 772 <> IF -1 EXIT THEN
        THEN
        _TPSH-POS @ _TPSH-ELEN @ + _TPSH-POS !
    REPEAT
    \ No supported_versions: TLS 1.2, which a HelloRetryRequest rules out.
    _TPSH-SEEN-VERSION @ 0= IF
        _TPSH-CTX @ TLS-CTX.HRR-SUITE @ IF -1 EXIT THEN
        _TLS12-SH-ACCEPT EXIT
    THEN
    _TPSH-SEEN-KEYSHARE @ 0= IF -1 EXIT THEN
    _TPSH-SUITE @ TLS-SUITE-12? IF -1 EXIT THEN
    \ TLS 1.3's ServerHello echoes the session id the client sent, which
    \ the ClientHello in TLS-CH-BUF holds (RFC 8446 4.1.3); TLS 1.2's names
    \ the server's own.
    _TPSH-SIDLEN @ TLS-CH-BUF 43 + C@ <> IF -1 EXIT THEN
    _TPSH-SIDLEN @ IF
        _TPSH-MSG @ 39 + TLS-CH-BUF 44 + _TPSH-SIDLEN @ _XC-BYTES= 0= IF
            -1 EXIT
        THEN
    THEN
    \ After a HelloRetryRequest, its suite (RFC 8446 4.1.4).
    _TPSH-CTX @ TLS-CTX.HRR-SUITE @ ?DUP IF
        _TPSH-SUITE @ <> IF -1 EXIT THEN
    THEN
    \ Publish HASH-ID first and SUITE last.  SUITE is the sealed marker read
    \ by TLS-CRYPTO-PROFILE, so no caller can observe a half-selected pair.
    _TPSH-SUITE @ TLS-SUITE-AES128-SHA256 = IF
        TLS-HASH-SHA256
    ELSE
        TLS-HASH-SHA3-256
    THEN _TPSH-CTX @ TLS-CTX.HASH-ID !
    _TPSH-SUITE @ _TPSH-CTX @ TLS-CTX.SUITE !
    0
;

VARIABLE _TPEE-MSG
VARIABLE _TPEE-MLEN
VARIABLE _TPEE-CTX
VARIABLE _TPEE-POS
VARIABLE _TPEE-END
VARIABLE _TPEE-TYPE
VARIABLE _TPEE-LEN
VARIABLE _TPEE-SEEN-ALPN
VARIABLE _TPEE-ALPN-LEN

: (TLS-PARSE-ENCRYPTED-EXT) ( ctx msg mlen -- flag )
    _TPEE-MLEN ! _TPEE-MSG ! _TPEE-CTX !
    0 _TPEE-SEEN-ALPN ! 0 _TPEE-ALPN-LEN !
    TLS-ALPN-NONE _TPEE-CTX @ TLS-CTX.ALPN-NEGOTIATED !
    0 _TPEE-CTX @ TLS-CTX.ALPN-SELECTED-LEN !
    _TPEE-MLEN @ 6 < IF -1 EXIT THEN
    _TPEE-MSG @ C@ TLSHT-ENCRYPTED-EXT <> IF -1 EXIT THEN
    _TPEE-MSG @ 1+ _BE24@ _TPEE-MLEN @ 4 - <> IF -1 EXIT THEN
    _TPEE-MSG @ 4 + _BE16@ _TPEE-MLEN @ 6 - <> IF -1 EXIT THEN
    _TPEE-MSG @ _TPEE-MLEN @ + _TPEE-END !
    _TPEE-MSG @ 6 + _TPEE-POS !
    BEGIN _TPEE-POS @ _TPEE-END @ < WHILE
        _TPEE-POS @ 4 + _TPEE-END @ > IF -1 EXIT THEN
        _TPEE-POS @ _BE16@ _TPEE-TYPE !
        _TPEE-POS @ 2 + _BE16@ _TPEE-LEN !
        4 _TPEE-POS +!
        _TPEE-POS @ _TPEE-LEN @ + _TPEE-END @ > IF -1 EXIT THEN
        _TPEE-TYPE @ 16 = IF
            _TPEE-SEEN-ALPN @ IF -1 EXIT THEN
            1 _TPEE-SEEN-ALPN !
            _TPEE-CTX @ _TPEE-POS @ _TPEE-LEN @
            TLS-ALPN-CHECK-SELECTION IF -1 EXIT THEN
            _TPEE-POS @ 2 + C@ _TPEE-ALPN-LEN !
        THEN
        _TPEE-LEN @ _TPEE-POS +!
    REPEAT
    _TPEE-CTX @ _TPEE-SEEN-ALPN @ _TPEE-ALPN-LEN @ _TLS-ALPN-SETTLE ;

: TLS-PARSE-ENCRYPTED-EXT ( ctx msg mlen -- flag )
    TLS-OWNER-TRY IF 2DROP DROP -1 EXIT THEN
    2 PICK _TLS-SERVER-PROTOCOL-OWNED? IF
        2DROP DROP TLS-OWNER-RELEASE -1 EXIT
    THEN
    (TLS-PARSE-ENCRYPTED-EXT)
    >R TLS-OWNER-RELEASE R> ;

\ --- Finished MAC Verification ---
\ TLS-VERIFY-FINISHED ( ctx traffic-secret verify-data -- flag )
\   Verify a Finished message's verify_data (32 bytes).
\   Returns 0 if valid, -1 if not.
VARIABLE _TVF-CTX
VARIABLE _TVF-SECRET
VARIABLE _TVF-HASH
VARIABLE _TVF-VERIFY

VARIABLE _TFM-CTX
VARIABLE _TFM-SECRET
VARIABLE _TFM-HASH
VARIABLE _TFM-OUT

: (TLS-FINISHED-MAC-HASH) ( ctx traffic-secret hash out -- status )
    _TFM-OUT ! _TFM-HASH ! _TFM-SECRET ! _TFM-CTX !
    _TFM-HASH @ _TLS-SUPPLIED-HASH 32 MOVE
    \ finished_key = HKDF-Expand-Label(secret, "finished", "", 32)
    _TFM-CTX @ _TFM-SECRET @
    TLS-L-FINISHED /TLS-L-FINISHED  0 0  32  TLS-FINISHED-KEY
    TLS-EXPAND-LABEL DUP IF EXIT THEN DROP
    \ verify_data = HMAC(finished_key, transcript_hash)
    _TFM-CTX @ TLS-FINISHED-KEY 32
    _TLS-SUPPLIED-HASH 32 _TFM-OUT @ TLS-HMAC ;

\ --- Atomic server CertificateVerify and Finished construction ---
\
\ TLS-SERVER-PREPARE-FLIGHT ( ctx -- ior )
\   Sign the virtual Certificate transcript, construct immutable
\   CertificateVerify and Finished messages, replay through Server Finished,
\   and derive (but do not install) application/exporter secrets.  The active
\   record epochs remain S-HS write and C-HS read until protected replay has
\   committed the final Finished ciphertext to TCP.

CREATE _TSPF-CV-STAGE 80 ALLOT
CREATE _TSPF-FIN-STAGE 40 ALLOT
CREATE _TSPF-CONTENT 130 ALLOT
CREATE _TSPF-SIGN-HASH 32 ALLOT
CREATE _TSPF-CERT-HASH 32 ALLOT
CREATE _TSPF-CV-HASH 32 ALLOT
CREATE _TSPF-FINAL-HASH 32 ALLOT

VARIABLE _TSPF-CTX
VARIABLE _TSPF-META
VARIABLE _TSPF-SIG-U
VARIABLE _TSPF-CV-U
VARIABLE _TSPF-ADMITTED

: _TSPF-SCRATCH-WIPE  ( -- )
    _TSPF-CV-STAGE 80 0 FILL _TSPF-FIN-STAGE 40 0 FILL
    _TSPF-CONTENT 130 0 FILL _TSPF-SIGN-HASH 32 0 FILL
    _TSPF-CERT-HASH 32 0 FILL _TSPF-CV-HASH 32 0 FILL
    _TSPF-FINAL-HASH 32 0 FILL
    _TLS-SERVER-TRANSCRIPT-STAGE-WIPE _TSFT-SCRATCH-WIPE
    TLS-TEMP-SECRET 32 0 FILL TLS-TEMP-SECRET2 32 0 FILL
    _TLS-SUPPLIED-HASH 32 0 FILL TLS-HS-HASH 32 0 FILL
    TLS-FINISHED-KEY 32 0 FILL TLS-VERIFY-DATA 32 0 FILL
    TLS-FINISHED-MSG 40 0 FILL
    _TCD-WIPE _TEL-WIPE
    0 _TDD-CTX ! 0 _TDD-SECRET ! 0 _TDD-OUT !
    0 _TDS-CTX ! 0 _TDS-SECRET ! 0 _TDS-LABEL ! 0 _TDS-LLEN !
    0 _TDS-HASH ! 0 _TDS-OUT !
    0 _TFM-CTX ! 0 _TFM-SECRET ! 0 _TFM-HASH ! 0 _TFM-OUT !
    0 _TKSA-CTX !
    0 _TSPF-META ! 0 _TSPF-SIG-U ! 0 _TSPF-CV-U !
    0 _TSPF-ADMITTED ! 0 _TSPF-CTX ! ;

: _TSPF-ATTEMPT-WIPE  ( -- )
    _TSPF-CTX @ ?DUP IF
        DUP TLS-RXW.SERVER-LEDGER TSL.CV +
        TLS-SERVER-LEDGER-CAPACITY TSL.CV - 0 FILL
        DUP TLS-RXW.SERVER-META TSM.CV-LEN + 2 CELLS 0 FILL
        DUP TLS-EXPORTER-WIPE
        DUP TLS-CTX.MS-SECRET 32 0 FILL
        DUP TLS-CTX.C-AP-TRAFFIC 32 0 FILL
        TLS-CTX.S-AP-TRAFFIC 32 0 FILL
    THEN ;

: _TSPF-CONTEXT-READY?  ( -- flag )
    _TSPF-CTX @ DUP TLS-CTX-MEMBER? 0= IF DROP FALSE EXIT THEN
    DUP TLS-CTX.STATE @ TLSS-HANDSHAKE =
    OVER TLS-CTX.ROLE @ TLS-ROLE-SERVER = AND
    OVER TLS-CTX.HS-STATE @ TLSH-SERVER-HELLO = AND
    OVER TLS-CTX.ERROR @ TLS-E-OK = AND
    OVER TLS-CRYPTO-PROFILE TLS-CRYPTO-AES128-SHA256 = AND
    OVER _TLS-SERVER-PINNED? AND
    OVER TLS-CTX.WR-SEQ @ 0= AND
    OVER TLS-CTX.RD-SEQ @ 0= AND
    SWAP DROP ;

: _TSPF-BEGIN  ( -- ior )
    _TSPF-CTX @ TLS-RXW.SERVER-META _TSPF-META !
    _TSPF-CONTEXT-READY? 0= IF TLS-E-STATE EXIT THEN
    _TSPF-META @ TSM.FLIGHT-PHASE + @
    TLS-SERVER-FLIGHT-SERVER-HELLO <>
    _TSPF-META @ TSM.PHASE-OFF + @ 0<> OR
    _TSPF-META @ TSM.CHAIN-OFF + @ 0<> OR
    _TSPF-META @ TSM.CURRENT-CERT-U + @ 0<> OR
    _TSPF-META @ TSM.CERT-INDEX + @ 0<> OR
    _TSPF-META @ TSM.CV-LEN + @ 0<> OR
    _TSPF-META @ TSM.FIN-LEN + @ 0<> OR
    _TSPF-META @ TSM.TRANSCRIPT-PHASE + @
    TLS-SERVER-TRANSCRIPT-CH-SH <> OR IF TLS-E-STATE EXIT THEN
    _TSPF-META @ TSM.CRED-SCHEME + @
    TLS-SIG-ECDSA-SECP256R1-SHA256 <> IF TLS-E-STATE EXIT THEN
    _TSPF-ATTEMPT-WIPE -1 _TSPF-ADMITTED ! TLS-E-OK ;

: _TSPF-CONTENT!  ( -- ior )
    _TSPF-CONTENT 130 0 FILL _TSPF-CONTENT 64 32 FILL
    S" TLS 1.3, server CertificateVerify"
    DUP 33 <> IF 2DROP TLS-E-STATE EXIT THEN
    _TSPF-CONTENT 64 + SWAP MOVE
    0 _TSPF-CONTENT 97 + C!
    _TSPF-CERT-HASH _TSPF-CONTENT 98 + 32 MOVE
    _TSPF-CONTENT 130 _TSPF-SIGN-HASH SHA256
    DUP 0> IF DROP TLS-E-HANDSHAKE-CRYPTO THEN ;

: _TSPF-SIGN  ( -- ior )
    _TSPF-META @ TSM.CRED-H1 + @
    _TSPF-META @ TSM.CRED-GEN + @
    _TSPF-SIGN-HASH _TSPF-CV-STAGE 8 + 72
    TLS-CREDENTIAL-SIGN
    DUP IF NIP EXIT THEN DROP
    DUP 8 < OVER 72 > OR IF DROP TLS-E-HANDSHAKE-CRYPTO EXIT THEN
    DUP _TSPF-SIG-U ! 8 + DUP _TSPF-CV-U !
    DUP TLS-SERVER-CV-MAX > IF DROP TLS-E-HANDSHAKE-CRYPTO EXIT THEN
    DROP
    TLSHT-CERT-VERIFY _TSPF-CV-STAGE C!
    _TSPF-SIG-U @ 4 + _TSPF-CV-STAGE 1+ _TLS-BE24!
    TLS-SIG-ECDSA-SECP256R1-SHA256 _TSPF-CV-STAGE 4 + NW16!
    _TSPF-SIG-U @ _TSPF-CV-STAGE 6 + NW16!
    TLS-E-OK ;

: _TSPF-FINISHED!  ( -- ior )
    _TSPF-FIN-STAGE 40 0 FILL
    TLSHT-FINISHED _TSPF-FIN-STAGE C!
    32 _TSPF-FIN-STAGE 1+ _TLS-BE24!
    _TSPF-CTX @ _TSPF-CTX @ TLS-CTX.S-HS-TRAFFIC
    _TSPF-CV-HASH _TSPF-FIN-STAGE 4 +
    (TLS-FINISHED-MAC-HASH)
    DUP 0> IF DROP TLS-E-HANDSHAKE-CRYPTO THEN ;

: _TSPF-PUBLISH  ( -- ior )
    _TSPF-CV-STAGE _TSPF-CTX @ TLS-RXW.SERVER-LEDGER TSL.CV +
    _TSPF-CV-U @ MOVE
    _TSPF-FIN-STAGE _TSPF-CTX @ TLS-RXW.SERVER-LEDGER TSL.FIN +
    36 MOVE
    _TSPF-CV-U @ _TSPF-META @ TSM.CV-LEN + !
    36 _TSPF-META @ TSM.FIN-LEN + !
    _TSPF-FINAL-HASH _TSPF-CTX @ TLS-CTX.TRANSCRIPT 32 MOVE
    TLS-SERVER-TRANSCRIPT-SERVER-FINISHED
    _TSPF-META @ TSM.TRANSCRIPT-PHASE + !
    TLS-SERVER-FLIGHT-COMPLETE _TSPF-META @ TSM.FLIGHT-PHASE + !
    _TSPF-CTX @ _TLS-SERVER-EMIT-INIT
    TLSH-SERVER-FLIGHT-READY _TSPF-CTX @ TLS-CTX.HS-STATE !
    TLS-E-OK ;

: _TSPF-BODY  ( -- ior )
    _TSPF-BEGIN DUP IF EXIT THEN DROP
    _TSPF-CTX @ (_TLS-SERVER-CERTIFICATE-TRANSCRIPT-HASH)
    DUP IF EXIT THEN DROP
    _TLS-SERVER-TRANSCRIPT-STAGE _TSPF-CERT-HASH 32 MOVE
    _TSPF-CONTENT! DUP IF EXIT THEN DROP
    _TSPF-SIGN DUP IF EXIT THEN DROP
    _TSPF-CTX @ _TSPF-CV-STAGE _TSPF-CV-U @
    (_TLS-SERVER-TRANSCRIPT-THROUGH-CV-HASH)
    DUP IF EXIT THEN DROP
    _TLS-SERVER-TRANSCRIPT-STAGE _TSPF-CV-HASH 32 MOVE
    _TSPF-FINISHED! DUP IF EXIT THEN DROP
    _TSPF-CTX @ _TSPF-CV-STAGE _TSPF-CV-U @
    _TSPF-FIN-STAGE 36
    (_TLS-SERVER-TRANSCRIPT-THROUGH-FINISHED-HASH)
    DUP IF EXIT THEN DROP
    _TLS-SERVER-TRANSCRIPT-STAGE _TSPF-FINAL-HASH 32 MOVE
    _TSPF-CTX @ _TSPF-FINAL-HASH (TLS-KS-APPLICATION-DERIVE-HASH)
    DUP IF EXIT THEN DROP
    _TSPF-PUBLISH ;

: _TSPF-RESULT  ( ior -- ior )
    DUP 0= IF EXIT THEN
    _TSPF-ADMITTED @ 0= IF EXIT THEN
    DUP TLS-CREDENTIAL-E-BUSY = IF
        DROP _TSPF-ATTEMPT-WIPE TLS-E-BUSY EXIT
    THEN
    DUP TLS-CREDENTIAL-E-CANCELLED = IF
        DROP _TSPF-ATTEMPT-WIPE TLS-E-HANDSHAKE-CANCELLED EXIT
    THEN
    DROP TLS-E-HANDSHAKE-CRYPTO
    DUP _TSPF-CTX @ TLS-CTX.ERROR !
    _TSPF-CTX @ _TLS-SERVER-PHASE-WIPE ;

: _TSPF-UNWIND  ( throw -- )
    >R
    _TSPF-ADMITTED @ IF
        TLS-E-HANDSHAKE-CRYPTO DUP _TSPF-CTX @ TLS-CTX.ERROR !
        _TSPF-CTX @ _TLS-SERVER-PHASE-WIPE
    THEN
    _TSPF-SCRATCH-WIPE
    R> DUP 0> IF THROW THEN
    >R TLS-OWNER-RELEASE R> THROW ;

: _TSPF-FINISH  ( ior -- ior )
    _TSPF-RESULT >R _TSPF-SCRATCH-WIPE TLS-OWNER-RELEASE R> ;

: _TSPF-GUARD  ( ctx xt -- ior )
    SWAP _TSPF-CTX ! 0 _TSPF-ADMITTED !
    CATCH DUP IF _TSPF-UNWIND THEN DROP _TSPF-FINISH ;

: TLS-SERVER-PREPARE-FLIGHT  ( ctx -- ior )
    DUP _TLS-PURE-CTX-MEMBER? 0= IF DROP TLS-E-STATE EXIT THEN
    TLS-OWNER-TRY IF DROP TLS-E-BUSY EXIT THEN
    DUP _TLS-SERVER-DRIVER-ACTIVE? IF
        DROP TLS-E-BUSY _TLS-OWNER-RETURN EXIT
    THEN
    ['] _TSPF-BODY _TSPF-GUARD ;

\ As above, but for the signing/flight preparation transaction.  Validation
\ and mutation are indivisible with respect to slot release and reuse.
: TLS-SERVER-PREPARE-FLIGHT-EXACT  ( ctx generation -- ior )
    OVER _TLS-PURE-CTX-MEMBER? 0= IF 2DROP TLS-E-STATE EXIT THEN
    DUP 0= IF 2DROP TLS-E-STATE EXIT THEN
    NET-TX-OWNER-DEPTH @ 0> _NET-TX-OWNER? AND IF
        2DROP TLS-E-BUSY EXIT
    THEN
    _TC-LOCK-OWNER? IF 2DROP TLS-E-BUSY EXIT THEN
    TLS-OWNER-DEPTH @ IF 2DROP TLS-E-BUSY EXIT THEN
    TLS-OWNER-TRY IF 2DROP TLS-E-BUSY EXIT THEN
    DUP 2 PICK TLS-CTX.GENERATION @ <>
    2 PICK TLS-CTX-CLAIMED? 0= OR IF
        2DROP TLS-E-STATE _TLS-OWNER-RETURN EXIT
    THEN
    DROP
    DUP _TLS-SERVER-DRIVER-ACTIVE? IF
        DROP TLS-E-BUSY _TLS-OWNER-RETURN EXIT
    THEN
    ['] _TSPF-BODY _TSPF-GUARD ;

: (TLS-VERIFY-FINISHED-HASH-CHECKED)
    ( ctx secret hash verify-data -- mismatch ior )
    _TVF-VERIFY ! _TVF-HASH ! _TVF-SECRET ! _TVF-CTX !
    _TVF-VERIFY @ TLS-FINISHED-MSG 32 MOVE
    _TVF-CTX @ _TVF-SECRET @ _TVF-HASH @ TLS-VERIFY-DATA
    (TLS-FINISHED-MAC-HASH) DUP IF 0 SWAP EXIT THEN DROP
    TLS-VERIFY-DATA TLS-FINISHED-MSG 32 VERIFY TLS-E-OK ;

: (TLS-VERIFY-FINISHED-HASH) ( ctx secret hash verify-data -- flag )
    (TLS-VERIFY-FINISHED-HASH-CHECKED) DUP IF
        2DROP -1 EXIT
    THEN DROP ;

: (TLS-VERIFY-FINISHED) ( ctx traffic-secret verify-data -- flag )
    _TVF-VERIFY ! _TVF-SECRET ! _TVF-CTX !
    TLS-HS-TR-ERROR @ IF -1 EXIT THEN
    _TVF-CTX @ TLS-HS-TRANSCRIPT TLS-HS-TR-LEN @ TLS-HS-HASH TLS-HASH
    IF -1 EXIT THEN
    _TVF-CTX @ _TVF-SECRET @ TLS-HS-HASH _TVF-VERIFY @
    (TLS-VERIFY-FINISHED-HASH) ;

: TLS-VERIFY-FINISHED ( ctx traffic-secret verify-data -- flag )
    TLS-OWNER-TRY IF 2DROP DROP -1 EXIT THEN
    (TLS-VERIFY-FINISHED)
    >R TLS-OWNER-RELEASE R>
;

VARIABLE _TVPF-CTX
VARIABLE _TVPF-VERIFY

: TLS-VERIFY-PEER-FINISHED ( ctx verify-data -- flag )
    _TVPF-VERIFY ! _TVPF-CTX !
    _TVPF-CTX @ _TLS-PEER-HS-TRAFFIC DUP 0= IF DROP -1 EXIT THEN
    _TVPF-CTX @ SWAP _TVPF-VERIFY @ TLS-VERIFY-FINISHED ;

\ --- Role-correct Finished Builder ---
\ TLS-BUILD-FINISHED ( ctx rec -- reclen )
\   Build and encrypt the local endpoint's Finished message.
\   Does NOT append to transcript (caller manages for key derivation order).
\   Returns encrypted record length.
VARIABLE _TBF-CTX
VARIABLE _TBF-REC
VARIABLE _TBF-SECRET
VARIABLE _TBF-HASH

: (TLS-BUILD-FINISHED-HASH) ( ctx hash rec -- reclen )
    _TBF-REC ! _TBF-HASH ! _TBF-CTX !
    _TBF-CTX @ _TLS-LOCAL-HS-TRAFFIC DUP 0= IF DROP 0 EXIT THEN
    _TBF-SECRET !
    _TBF-CTX @ _TBF-SECRET @ _TBF-HASH @ TLS-VERIFY-DATA
    (TLS-FINISHED-MAC-HASH) IF 0 EXIT THEN
    \ Build Finished handshake message (36 bytes)
    TLSHT-FINISHED  TLS-FINISHED-MSG C!
    0  TLS-FINISHED-MSG 1 + C!
    0  TLS-FINISHED-MSG 2 + C!
    32 TLS-FINISHED-MSG 3 + C!
    TLS-VERIFY-DATA TLS-FINISHED-MSG 4 + 32 CMOVE
    \ Encrypt: TLS-ENCRYPT-RECORD(ctx, HANDSHAKE, msg, 36, rec)
    _TBF-CTX @ TLS-CT-HANDSHAKE TLS-FINISHED-MSG 36 _TBF-REC @
    (TLS-ENCRYPT-RECORD)
;

: (TLS-BUILD-FINISHED) ( ctx rec -- reclen )
    _TBF-REC ! _TBF-CTX !
    TLS-HS-TR-ERROR @ IF 0 EXIT THEN
    _TBF-CTX @ TLS-HS-TRANSCRIPT TLS-HS-TR-LEN @ TLS-HS-HASH TLS-HASH
    IF 0 EXIT THEN
    _TBF-CTX @ TLS-HS-HASH _TBF-REC @ (TLS-BUILD-FINISHED-HASH) ;

: TLS-BUILD-FINISHED ( ctx rec -- reclen )
    TLS-OWNER-TRY IF 2DROP 0 EXIT THEN
    OVER TLS-CTX-RAW-CALL? 0= IF
        2DROP TLS-OWNER-RELEASE 0 EXIT
    THEN
    OVER _TLS-SERVER-PROTOCOL-OWNED? IF
        2DROP TLS-OWNER-RELEASE 0 EXIT
    THEN
    (TLS-BUILD-FINISHED)
    >R TLS-OWNER-RELEASE R> ;

\ --- Handshake Message Processor ---
\ TLS-PROCESS-HS-MSG ( ctx msg mlen -- flag )
\   Process a received handshake message (decrypted, no record header).
\   Dispatches on handshake type, updates transcript and state.
\   Returns 0 for success, X509-PATH-PENDING while a Certificate's path
\   search continues, when the caller calls again with the same message,
\   and another nonzero value for an error.
VARIABLE _TPHM-CTX
VARIABLE _TPHM-MSG
VARIABLE _TPHM-MLEN
VARIABLE _TPHM-TYPE
VARIABLE _TPHM-JOB-CTX       \ the Certificate whose path search is pending
VARIABLE _TPHM-JOB-MSG
VARIABLE _TPHM-JOB-U
0 _TPHM-JOB-CTX !

: _TPHM-RESUMING? ( -- flag )
    _TPHM-JOB-CTX @ _TPHM-CTX @ =
    _TPHM-JOB-MSG @ _TPHM-MSG @ = AND
    _TPHM-JOB-U @ _TPHM-MLEN @ = AND
    _XPV-STATE @ X509-PATH-PENDING = AND ;

: _TPHM-EXPECT? ( hs-state -- flag )
    _TPHM-CTX @ TLS-CTX.HS-STATE @ =
    _TPHM-CTX @ TLS-CTX.STATE @ TLSS-HANDSHAKE = AND ;

\ A Certificate message in state EXPECT, of TLS 1.2's form when FORM-12?
\ holds; its path authenticated, the state becomes NEXT.  The search checks
\ one signature per call; the caller calls again with the same message
\ while it answers X509-PATH-PENDING.
VARIABLE _TPHM-FORM-12
VARIABLE _TPHM-NEXT

: _TPHM-CERTIFICATE ( expect next form-12? -- flag )
    _TPHM-FORM-12 ! _TPHM-NEXT !
    _TPHM-EXPECT? 0= IF -1 EXIT THEN
    \ Authenticate the complete path before retaining the leaf key.
    _TPHM-RESUMING? IF
        TLS-CERTIFICATE-STEP
    ELSE
        0 _TPHM-CTX @ TLS-CTX.PEER-AUTH !
        _TPHM-MSG @ _TPHM-MLEN @ _TPHM-FORM-12 @ (TLS-PARSE-CERTIFICATE-FORM)
        DUP X509-PATH-PENDING = IF DROP TLS-CERTIFICATE-STEP THEN
    THEN
    DUP X509-PATH-PENDING = IF
        _TPHM-CTX @ _TPHM-JOB-CTX !  _TPHM-MSG @ _TPHM-JOB-MSG !
        _TPHM-MLEN @ _TPHM-JOB-U ! EXIT
    THEN
    0 _TPHM-JOB-CTX !
    DUP 0<> IF EXIT THEN DROP         \ path failed: abort
    _TPHM-MSG @ _TPHM-MLEN @ TLS-TR-APPEND
    TLS-HS-TR-ERROR @ IF -1 EXIT THEN
    _TPHM-NEXT @ _TPHM-CTX @ TLS-CTX.HS-STATE !
    0 ;

\ --- TLS 1.2 key schedule and the client's flight ---
\ (RFC 5246 6.3, 7.4.7, 7.4.9 and 8.1; RFC 7627; RFC 8422 5.7)
\ Once ServerHelloDone arrived, TLS12-CLIENT-FLIGHT ( ctx rec -- reclen )
\ builds the client's whole flight into REC: ClientKeyExchange with a fresh
\ point of the group the server chose, ChangeCipherSpec, and Finished sealed
\ under the new keys.  The premaster secret is the shared secret: X25519's,
\ or the x of secp256r1's shared point (RFC 8422 5.10); the master secret is
\ the extended one, PRF(premaster, "extended master secret",
\ Hash(ClientHello .. ClientKeyExchange)); the key block gives each
\ direction its AES key and its 4-byte GCM salt.  The read keys serve only
\ once the server's ChangeCipherSpec arrived (TLS12-SERVER-CCS).  Answers
\ the flight's length, or 0.
CREATE _T12F-KB 80 ALLOT      \ key block: two keys of up to 32 bytes, two salts
CREATE _T12F-SEED 64 ALLOT    \ server_random || client_random
CREATE _T12F-PMS 32 ALLOT
CREATE _T12F-CKE 70 ALLOT     \ ClientKeyExchange, its point up to 65 bytes
VARIABLE _T12F-CKE-U
CREATE _T12F-K 32 ALLOT       \ a secp256r1 scalar, little-endian
CREATE _T12F-QX 32 ALLOT      \ its point k*G
CREATE _T12F-QY 32 ALLOT
CREATE _T12F-SX 32 ALLOT      \ the shared point k*Q
CREATE _T12F-SY 32 ALLOT
CREATE _T12F-FIN 16 ALLOT     \ client Finished
CREATE _T12F-HDR 5 ALLOT
CREATE _T12-EXPECT 12 ALLOT   \ the server Finished's verify_data
VARIABLE _T12F-CTX
VARIABLE _T12F-REC
VARIABLE _T12F-POS
VARIABLE _T12F-KEY-U
VARIABLE _T12V-CTX
VARIABLE _T12V-OUT

: _T12F-WIPE  ( -- )
    _T12F-KB 80 0 FILL  _T12F-SEED 64 0 FILL  _T12F-PMS 32 0 FILL
    _T12F-FIN 16 0 FILL  X25519-PRIV 32 0 FILL  X25519-SHARED 32 0 FILL
    _T12F-K 32 0 FILL  _T12F-SX 32 0 FILL  _T12F-SY 32 0 FILL ;

\ verify_data for LABEL over the transcript so far: 12 bytes at OUT.
: _T12-VERIFY-DATA  ( ctx label-a label-u out -- status )
    _T12V-OUT ! ROT DUP _T12V-CTX ! _T12-TRANSCRIPT-HASH ?DUP IF NIP NIP EXIT THEN
    >R >R _T12V-CTX @ DUP TLS-CTX.MASTER 48 R> R>
    _T12-HASH _T12V-CTX @ TLS12-HASH-LEN _T12V-OUT @ 12 TLS12-PRF ;

\ The extended master secret, from the premaster secret and the session
\ hash: the transcript through ClientKeyExchange.
: _T12F-MASTER  ( -- status )
    _T12F-CTX @ _T12-TRANSCRIPT-HASH ?DUP IF EXIT THEN
    _T12F-CTX @ _T12F-PMS 32 S" extended master secret"
    _T12-HASH _T12F-CTX @ TLS12-HASH-LEN
    _T12F-CTX @ TLS-CTX.MASTER 48 TLS12-PRF ;

\ The key block: client_write_key, server_write_key, then the client's and
\ the server's 4-byte salts, into the write and read fields.
: _T12F-KEYS  ( -- status )
    _T12F-CTX @ TLS-KEY-LEN DUP _T12F-KEY-U ! 0= IF TLS-E-STATE EXIT THEN
    _T12F-CTX @ TLS-CTX.SERVER-RANDOM _T12F-SEED 32 CMOVE
    _T12F-CTX @ TLS-CTX.CLIENT-RANDOM _T12F-SEED 32 + 32 CMOVE
    _T12F-CTX @ DUP TLS-CTX.MASTER 48 S" key expansion" _T12F-SEED 64
    _T12F-KB _T12F-KEY-U @ 2 * 8 + TLS12-PRF ?DUP IF EXIT THEN
    _T12F-KB _T12F-CTX @ TLS-CTX.WR-KEY _T12F-KEY-U @ CMOVE
    _T12F-KB _T12F-KEY-U @ + _T12F-CTX @ TLS-CTX.RD-KEY _T12F-KEY-U @ CMOVE
    _T12F-KB _T12F-KEY-U @ 2 * + _T12F-CTX @ TLS-CTX.WR-IV 4 CMOVE
    _T12F-KB _T12F-KEY-U @ 2 * 4 + + _T12F-CTX @ TLS-CTX.RD-IV 4 CMOVE
    0 _T12F-CTX @ TLS-CTX.WR-SEQ !  0 _T12F-CTX @ TLS-CTX.RD-SEQ !
    0 ;

\ 32 bytes from SRC to DST in the other byte order.
: _T12F-REVERSE  ( src dst -- )
    32 0 DO OVER 31 I - + C@ OVER I + C! LOOP 2DROP ;

\ x25519: a fresh key pair, the shared secret, and ClientKeyExchange with
\ the client's 32-byte point.  Answers 0, or -1.
: _T12F-X25519  ( -- flag )
    X25519-KEYGEN
    _T12F-CTX @ TLS-CTX.PEER-PUBKEY X25519-DH
    X25519-SHARED _BN256-ZERO? IF -1 EXIT THEN
    X25519-SHARED _T12F-PMS 32 CMOVE
    TLSHT-CLIENT-KEY-EXCHANGE _T12F-CKE C!
    0 _T12F-CKE 1+ C!  0 _T12F-CKE 2 + C!  33 _T12F-CKE 3 + C!
    32 _T12F-CKE 4 + C!  X25519-PUB _T12F-CKE 5 + 32 CMOVE
    37 _T12F-CKE-U !  0 ;

\ secp256r1: a fresh scalar, drawn again when it falls outside [1, n-1],
\ multiplied by the base point for the client's point and by the server's
\ point for the shared one, both on the fixed-schedule secret path; the
\ premaster secret is the shared point's x, and ClientKeyExchange carries
\ the client's point uncompressed.  Answers 0, or -1.
: _T12F-P256  ( -- flag )
    BEGIN
        32 0 DO RANDOM8 _T12F-K I + C! LOOP
        _T12F-K _T12F-QX _T12F-QY _P256-SECRET-BASE-MUL-CHECKED
        DUP _P256S-E-SCALAR =
    WHILE DROP REPEAT
    IF -1 EXIT THEN
    _T12F-K _T12F-CTX @ TLS-CTX.PEER-POINT DUP 32 +
    _T12F-SX _T12F-SY _P256-SECRET-MUL-CHECKED IF -1 EXIT THEN
    _T12F-SX _BN256-ZERO? IF -1 EXIT THEN
    _T12F-SX _T12F-PMS _T12F-REVERSE
    TLSHT-CLIENT-KEY-EXCHANGE _T12F-CKE C!
    0 _T12F-CKE 1+ C!  0 _T12F-CKE 2 + C!  66 _T12F-CKE 3 + C!
    65 _T12F-CKE 4 + C!  4 _T12F-CKE 5 + C!
    _T12F-QX _T12F-CKE 6 + _T12F-REVERSE
    _T12F-QY _T12F-CKE 38 + _T12F-REVERSE
    70 _T12F-CKE-U !  0 ;

: _T12F-PUT  ( a u -- )  _T12F-REC @ _T12F-POS @ + SWAP DUP _T12F-POS +! CMOVE ;

: _T12F-HEADER  ( type u -- )
    SWAP _T12F-HDR C!  3 _T12F-HDR 1+ C!  3 _T12F-HDR 2 + C!
    DUP 8 RSHIFT _T12F-HDR 3 + C!  255 AND _T12F-HDR 4 + C!
    _T12F-HDR 5 _T12F-PUT ;

: (TLS12-CLIENT-FLIGHT)  ( ctx rec -- reclen )
    _T12F-REC ! _T12F-CTX !  0 _T12F-POS !
    _T12F-CTX @ TLS-CTX.ROLE @ TLS-ROLE-CLIENT <> IF 0 EXIT THEN
    _T12F-CTX @ TLS-CTX.PEER-AUTH @ 1 <> IF 0 EXIT THEN
    _T12F-CTX @ TLS-CTX.HS-STATE @ TLSH-12-FLIGHT-DUE <> IF 0 EXIT THEN
    _T12F-CTX @ TLS-RECORD-12? 0= IF 0 EXIT THEN
    \ ServerHelloDone ends the server's flight: nothing may follow it.
    TLS-HS-RBUF-LEN @ IF 0 EXIT THEN
    \ A fresh key pair of the server's group, the premaster secret, and
    \ ClientKeyExchange with the client's point.
    _T12F-CTX @ TLS-CTX.KX-GROUP @ CASE
        TLS-GROUP-X25519 OF _T12F-X25519 ENDOF
        TLS-GROUP-SECP256R1 OF _T12F-P256 ENDOF
        >R -1 R>
    ENDCASE
    _T12F-CTX @ TLS-CTX.PEER-POINT 64 0 FILL
    IF _T12F-WIPE 0 EXIT THEN
    _T12F-CKE _T12F-CKE-U @ TLS-TR-APPEND TLS-HS-TR-ERROR @ IF _T12F-WIPE 0 EXIT THEN
    _T12F-MASTER IF _T12F-WIPE 0 EXIT THEN
    _T12F-KEYS IF _T12F-WIPE 0 EXIT THEN
    \ Finished over the transcript through ClientKeyExchange; the server's
    \ Finished covers this one too.
    TLSHT-FINISHED _T12F-FIN C!
    0 _T12F-FIN 1+ C!  0 _T12F-FIN 2 + C!  12 _T12F-FIN 3 + C!
    _T12F-CTX @ S" client finished" _T12F-FIN 4 + _T12-VERIFY-DATA IF
        _T12F-WIPE 0 EXIT
    THEN
    _T12F-FIN 16 TLS-TR-APPEND TLS-HS-TR-ERROR @ IF _T12F-WIPE 0 EXIT THEN
    \ The flight: ClientKeyExchange in clear, ChangeCipherSpec, Finished.
    TLS-CT-HANDSHAKE _T12F-CKE-U @ _T12F-HEADER  _T12F-CKE _T12F-CKE-U @ _T12F-PUT
    TLS-CT-CCS 1 _T12F-HEADER  1 _T12F-HDR C!  _T12F-HDR 1 _T12F-PUT
    _T12F-CTX @ TLS-CT-HANDSHAKE _T12F-FIN 16 _T12F-REC @ _T12F-POS @ +
    (TLS-ENCRYPT-RECORD) DUP 0= IF _T12F-WIPE EXIT THEN _T12F-POS +!
    TLSH-12-FLIGHT-SENT _T12F-CTX @ TLS-CTX.HS-STATE !
    _T12F-WIPE _T12F-POS @ ;

: TLS12-CLIENT-FLIGHT  ( ctx rec -- reclen )
    TLS-OWNER-TRY IF 2DROP 0 EXIT THEN
    (TLS12-CLIENT-FLIGHT) >R TLS-OWNER-RELEASE R> ;

\ The server's ChangeCipherSpec, the exact record, after the client's
\ flight: from here the server's records are sealed under the read keys,
\ from sequence 0.  Answers 0, or -1.
: TLS12-SERVER-CCS  ( ctx rec rlen -- flag )
    6 <> IF 2DROP -1 EXIT THEN
    DUP C@ TLS-CT-CCS <> OVER 1+ C@ 3 <> OR OVER 2 + C@ 3 <> OR
    OVER 3 + _BE16@ 1 <> OR SWAP 5 + C@ 1 <> OR IF DROP -1 EXIT THEN
    DUP TLS-CTX.HS-STATE @ TLSH-12-FLIGHT-SENT <> IF DROP -1 EXIT THEN
    0 OVER TLS-CTX.RD-SEQ !
    TLSH-12-SERVER-CCS SWAP TLS-CTX.HS-STATE !  0 ;

\ Whether the server's verify_data is PRF(master, "server finished",
\ Hash(transcript)) cut to 12 bytes, compared in constant time.  0 when it is.
: TLS12-VERIFY-SERVER-FINISHED  ( ctx verify-data -- flag )
    >R S" server finished" _T12-EXPECT _T12-VERIFY-DATA IF R> DROP -1 EXIT THEN
    _T12-EXPECT R> 12 VERIFY  _T12-EXPECT 12 0 FILL ;

\ One message of a TLS 1.2 handshake, after its ServerHello.  A
\ CertificateRequest ends it, since this client presents no certificate,
\ and so does any other message out of place.
: _TLS12-HS-MSG  ( -- flag )
    _TPHM-TYPE @ TLSHT-CERTIFICATE = IF
        TLSH-12-SERVER-HELLO TLSH-12-CERT -1 _TPHM-CERTIFICATE EXIT
    THEN
    _TPHM-TYPE @ TLSHT-SERVER-KEY-EXCHANGE = IF
        TLSH-12-CERT _TPHM-EXPECT? 0= IF -1 EXIT THEN
        TLS-CERT-LAST-ERROR @ IF -1 EXIT THEN
        _TPHM-CTX @ _TPHM-MSG @ _TPHM-MLEN @ TLS12-VERIFY-KEY-EXCHANGE
        IF -1 EXIT THEN
        _TPHM-MSG @ _TPHM-MLEN @ TLS-TR-APPEND
        TLS-HS-TR-ERROR @ IF -1 EXIT THEN
        \ The server signed this handshake's randoms with the leaf's key.
        1 _TPHM-CTX @ TLS-CTX.PEER-AUTH !
        TLSH-12-KEY-EXCHANGE _TPHM-CTX @ TLS-CTX.HS-STATE !
        0 EXIT
    THEN
    _TPHM-TYPE @ TLSHT-SERVER-HELLO-DONE = IF
        TLSH-12-KEY-EXCHANGE _TPHM-EXPECT? 0= IF -1 EXIT THEN
        _TPHM-MLEN @ 4 <> IF -1 EXIT THEN
        _TPHM-MSG @ _TPHM-MLEN @ TLS-TR-APPEND
        TLS-HS-TR-ERROR @ IF -1 EXIT THEN
        TLSH-12-FLIGHT-DUE _TPHM-CTX @ TLS-CTX.HS-STATE !
        0 EXIT
    THEN
    _TPHM-TYPE @ TLSHT-FINISHED = IF
        TLSH-12-SERVER-CCS _TPHM-EXPECT? 0= IF -1 EXIT THEN
        _TPHM-CTX @ TLS-CTX.PEER-AUTH @ 1 <> IF -1 EXIT THEN
        _TPHM-MLEN @ 16 <> IF -1 EXIT THEN
        _TPHM-CTX @ _TPHM-MSG @ 4 + TLS12-VERIFY-SERVER-FINISHED IF
            0 _TPHM-CTX @ TLS-CTX.PEER-AUTH ! -1 EXIT
        THEN
        TLSH-APPLICATION-READY _TPHM-CTX @ TLS-CTX.HS-STATE !
        0 EXIT
    THEN
    -1 ;

\ --- HelloRetryRequest (RFC 8446 4.1.4, 4.4.1) ---
\ A ServerHello whose random is TLS-HRR-RANDOM asks for a second
\ ClientHello.  The standard hello takes one, and only one: it must echo
\ the client's session id, name TLS 1.3 and TLS_AES_128_GCM_SHA256, and
\ ask for a change, secp256r1's key share, the one offered group the client
\ did not send a share of, a cookie, or both.  Any other extension, group,
\ suite, version, or a repeat ends the handshake.  The second ClientHello
\ is the first with its key share replaced by one of secp256r1, from a
\ fresh scalar on the fixed-schedule secret path, and the cookie added
\ last.  TLS-CH-BUF holds it, and bounds it: a cookie too long to fit
\ beside the rest ends the handshake.  The transcript then restarts as
\ message_hash, the ClientHello's hash, the HelloRetryRequest and the
\ second ClientHello, and TLSH-CH2-DUE asks the driver to send it.
VARIABLE TLS-CH2-LEN      \ the second ClientHello's record length
VARIABLE _HRR-CTX
VARIABLE _HRR-MSG
VARIABLE _HRR-END
VARIABLE _HRR-POS
VARIABLE _HRR-SEEN        \ the extensions seen, as _HRR-SV, -KS and -CK bits
VARIABLE _HRR-GROUP
VARIABLE _HRR-COOKIE-A
VARIABLE _HRR-COOKIE-U
VARIABLE _HRR-OUT         \ the second ClientHello's length so far
VARIABLE _HRR-EXTS        \ the offset of its extensions' length
VARIABLE _HRR-P           \ the walk over the first ClientHello's extensions
1 CONSTANT _HRR-SV
2 CONSTANT _HRR-KS
4 CONSTANT _HRR-CK
CREATE _HRR-B 2 ALLOT
CREATE _HRR-T 32 ALLOT
CREATE _HRR-QX 32 ALLOT
CREATE _HRR-QY 32 ALLOT
CREATE _HRR-HASH 32 ALLOT
CREATE _HRR-MH  254 C, 0 C, 0 C, 32 C,     \ message_hash, 32 bytes

\ Whether the ServerHello message A U is a HelloRetryRequest.
: TLS-HRR?  ( a u -- flag )
    38 < IF DROP 0 EXIT THEN  6 + TLS-HRR-RANDOM 32 _XC-BYTES= ;

\ One extension of the HelloRetryRequest, TYPE with body A U: 0 when it
\ is one the request may carry, once.
: _HRR-EXT  ( type a u -- flag )
    ROT DUP 43 = IF
        DROP _HRR-SEEN @ _HRR-SV AND IF 2DROP -1 EXIT THEN
        _HRR-SEEN @ _HRR-SV OR _HRR-SEEN !
        2 <> IF DROP -1 EXIT THEN
        _BE16@ 772 <> EXIT
    THEN
    DUP 51 = IF
        DROP _HRR-SEEN @ _HRR-KS AND IF 2DROP -1 EXIT THEN
        _HRR-SEEN @ _HRR-KS OR _HRR-SEEN !
        2 <> IF DROP -1 EXIT THEN
        _BE16@ _HRR-GROUP !  0 EXIT
    THEN
    44 = IF
        _HRR-SEEN @ _HRR-CK AND IF 2DROP -1 EXIT THEN
        _HRR-SEEN @ _HRR-CK OR _HRR-SEEN !
        \ cookie<1..2^16-1> fills the extension.
        DUP 3 < IF 2DROP -1 EXIT THEN
        OVER _BE16@ 2 + OVER <> IF 2DROP -1 EXIT THEN
        2 - _HRR-COOKIE-U !  2 + _HRR-COOKIE-A !  0 EXIT
    THEN
    2DROP -1 ;

\ The HelloRetryRequest between _HRR-MSG and _HRR-END, at least 76 bytes:
\ 0 when it is one this client answers.
: _HRR-PARSE  ( -- flag )
    _HRR-MSG @ 4 + _BE16@ 771 <> IF -1 EXIT THEN
    _HRR-MSG @ 38 + C@ 32 <> IF -1 EXIT THEN
    _HRR-MSG @ 39 + TLS-HS-TRANSCRIPT 39 + 32 _XC-BYTES= 0= IF -1 EXIT THEN
    _HRR-MSG @ 71 + _BE16@ TLS-SUITE-AES128-SHA256 <> IF -1 EXIT THEN
    _HRR-MSG @ 73 + C@ IF -1 EXIT THEN
    _HRR-MSG @ 74 + _BE16@ 76 + _HRR-MSG @ + _HRR-END @ <> IF -1 EXIT THEN
    76 _HRR-POS !
    BEGIN _HRR-MSG @ _HRR-POS @ + _HRR-END @ < WHILE
        _HRR-MSG @ _HRR-POS @ + 4 + _HRR-END @ > IF -1 EXIT THEN
        _HRR-MSG @ _HRR-POS @ + DUP _BE16@ SWAP 2 + _BE16@        ( type u )
        _HRR-MSG @ _HRR-POS @ + 4 + OVER + _HRR-END @ > IF 2DROP -1 EXIT THEN
        _HRR-MSG @ _HRR-POS @ + 4 + SWAP                            ( type a u )
        DUP 4 + _HRR-POS +!
        _HRR-EXT IF -1 EXIT THEN
    REPEAT
    _HRR-SEEN @ _HRR-SV AND 0= IF -1 EXIT THEN
    _HRR-SEEN @ _HRR-KS AND IF
        _HRR-GROUP @ TLS-GROUP-SECP256R1 <> IF -1 EXIT THEN
    ELSE
        _HRR-SEEN @ _HRR-CK AND 0= IF -1 EXIT THEN
    THEN 0 ;

\ A U appended to the second ClientHello in TLS-CH-BUF: 0 while it fits.
: _HRR-PUT  ( a u -- flag )
    DUP _HRR-OUT @ + TLS-CH-BUF-CAPACITY > IF 2DROP -1 EXIT THEN
    TLS-CH-BUF _HRR-OUT @ + SWAP DUP _HRR-OUT +! CMOVE 0 ;
: _HRR-PUT8  ( u -- flag )  _HRR-B C!  _HRR-B 1 _HRR-PUT ;
: _HRR-PUT16  ( u -- flag )  _HRR-B NW16!  _HRR-B 2 _HRR-PUT ;
: _HRR-PUT-BE  ( le -- flag )  _HRR-T _T12F-REVERSE  _HRR-T 32 _HRR-PUT ;

\ The first ClientHello, which the transcript holds alone: the address of
\ its extensions' length, or 0.
: _HRR-CH1-EXTS  ( -- a | 0 )
    TLS-HS-TRANSCRIPT
    DUP C@ TLSHT-CLIENT-HELLO <> IF DROP 0 EXIT THEN
    DUP 1+ _BE24@ 4 + TLS-HS-TR-LEN @ <> IF DROP 0 EXIT THEN
    DUP 38 + C@ 39 + +
    DUP _BE16@ 2 + +
    DUP C@ 1+ +
    DUP _BE16@ 2 + OVER + TLS-HS-TRANSCRIPT TLS-HS-TR-LEN @ + <> IF DROP 0 THEN ;

\ secp256r1's key share: a fresh scalar in MY-PRIVKEY, drawn again when it
\ falls outside [1, n-1], and its point, uncompressed.
: _HRR-KEY-SHARE  ( -- flag )
    BEGIN
        32 0 DO RANDOM8 _HRR-CTX @ TLS-CTX.MY-PRIVKEY I + C! LOOP
        _HRR-CTX @ TLS-CTX.MY-PRIVKEY _HRR-QX _HRR-QY
        _P256-SECRET-BASE-MUL-CHECKED
        DUP _P256S-E-SCALAR =
    WHILE DROP REPEAT
    IF -1 EXIT THEN
    51 _HRR-PUT16 IF -1 EXIT THEN  71 _HRR-PUT16 IF -1 EXIT THEN
    69 _HRR-PUT16 IF -1 EXIT THEN
    TLS-GROUP-SECP256R1 _HRR-PUT16 IF -1 EXIT THEN
    65 _HRR-PUT16 IF -1 EXIT THEN  4 _HRR-PUT8 IF -1 EXIT THEN
    _HRR-QX _HRR-PUT-BE IF -1 EXIT THEN  _HRR-QY _HRR-PUT-BE ;

\ The second ClientHello's record in TLS-CH-BUF, from the first.
: _HRR-BUILD  ( -- flag )
    _HRR-CH1-EXTS DUP 0= IF DROP -1 EXIT THEN _HRR-P !
    0 _HRR-OUT !
    \ The headers; their lengths are known at the end.  A record after a
    \ HelloRetryRequest names version 0x0303 (RFC 8446 5.1).
    TLS-CT-HANDSHAKE _HRR-PUT8 IF -1 EXIT THEN
    771 _HRR-PUT16 IF -1 EXIT THEN  0 _HRR-PUT16 IF -1 EXIT THEN
    TLSHT-CLIENT-HELLO _HRR-PUT8 IF -1 EXIT THEN
    0 _HRR-PUT8 IF -1 EXIT THEN  0 _HRR-PUT16 IF -1 EXIT THEN
    \ The body as it was, up to its extensions.
    TLS-HS-TRANSCRIPT 4 + _HRR-P @ OVER - _HRR-PUT IF -1 EXIT THEN
    _HRR-OUT @ _HRR-EXTS !  0 _HRR-PUT16 IF -1 EXIT THEN
    \ Its extensions as they were, but the key share when it changes.
    _HRR-P @ 2 + _HRR-P !
    BEGIN _HRR-P @ TLS-HS-TRANSCRIPT TLS-HS-TR-LEN @ + < WHILE
        _HRR-P @ _BE16@ 51 =  _HRR-SEEN @ _HRR-KS AND 0<> AND IF
            _HRR-KEY-SHARE IF -1 EXIT THEN
        ELSE
            _HRR-P @ DUP 2 + _BE16@ 4 + _HRR-PUT IF -1 EXIT THEN
        THEN
        _HRR-P @ 2 + _BE16@ 4 + _HRR-P +!
    REPEAT
    _HRR-SEEN @ _HRR-CK AND IF
        44 _HRR-PUT16 IF -1 EXIT THEN
        _HRR-COOKIE-U @ 2 + _HRR-PUT16 IF -1 EXIT THEN
        _HRR-COOKIE-U @ _HRR-PUT16 IF -1 EXIT THEN
        _HRR-COOKIE-A @ _HRR-COOKIE-U @ _HRR-PUT IF -1 EXIT THEN
    THEN
    \ The lengths: the extensions', the handshake's and the record's.
    _HRR-OUT @ _HRR-EXTS @ - 2 -  TLS-CH-BUF _HRR-EXTS @ + NW16!
    _HRR-OUT @ 9 - DUP 16 RSHIFT TLS-CH-BUF 6 + C!
    TLS-CH-BUF 7 + NW16!
    _HRR-OUT @ 5 - TLS-CH-BUF 3 + NW16!  0 ;

\ The transcript after the HelloRetryRequest: message_hash with the first
\ ClientHello's hash, the request, and the second ClientHello.
: _HRR-TRANSCRIPT  ( -- flag )
    TLS-HS-TR-ERROR @ IF -1 EXIT THEN
    TLS-HS-TRANSCRIPT TLS-HS-TR-LEN @ _HRR-HASH SHA256 IF -1 EXIT THEN
    TLS-TR-RESET
    _HRR-MH 4 TLS-TR-APPEND  _HRR-HASH 32 TLS-TR-APPEND
    _HRR-MSG @ _HRR-END @ OVER - TLS-TR-APPEND
    TLS-CH-BUF 5 + _HRR-OUT @ 5 - TLS-TR-APPEND
    _HRR-HASH 32 0 FILL
    TLS-HS-TR-ERROR @ 0<> ;

\ CTX's answer to the HelloRetryRequest MSG MLEN: 0 when the second
\ ClientHello is due.
: _TLS-HELLO-RETRY  ( ctx msg mlen -- flag )
    OVER + _HRR-END ! _HRR-MSG ! _HRR-CTX !
    _HRR-CTX @ TLS-CTX.HELLO-PROFILE @ TLS-HELLO-STANDARD <> IF -1 EXIT THEN
    _HRR-CTX @ TLS-CTX.HRR-SUITE @ IF -1 EXIT THEN
    _HRR-END @ _HRR-MSG @ - 76 < IF -1 EXIT THEN
    0 _HRR-SEEN ! 0 _HRR-GROUP ! 0 _HRR-COOKIE-A ! 0 _HRR-COOKIE-U !
    _HRR-PARSE IF -1 EXIT THEN
    _HRR-BUILD IF -1 EXIT THEN
    _HRR-TRANSCRIPT IF -1 EXIT THEN
    _HRR-SEEN @ _HRR-KS AND IF TLS-GROUP-SECP256R1 ELSE 0 THEN
    _HRR-CTX @ TLS-CTX.KX-GROUP !
    TLS-SUITE-AES128-SHA256 _HRR-CTX @ TLS-CTX.HRR-SUITE !
    _HRR-OUT @ TLS-CH2-LEN !
    TLSH-CH2-DUE _HRR-CTX @ TLS-CTX.HS-STATE !  0 ;

\ The second ClientHello's record while it is due, or 0 0.
: TLS-HELLO-RETRY  ( ctx -- a u )
    TLS-CTX.HS-STATE @ TLSH-CH2-DUE = IF TLS-CH-BUF TLS-CH2-LEN @ ELSE 0 0 THEN ;

\ The driver sent it: the second ServerHello comes next.
: TLS-HELLO-RETRY-SENT  ( ctx -- )
    DUP TLS-CTX.HS-STATE @ TLSH-CH2-DUE <> IF DROP EXIT THEN
    TLSH-CLIENT-HELLO-SENT SWAP TLS-CTX.HS-STATE ! ;

: TLS-PROCESS-HS-MSG ( ctx msg mlen -- flag )
    2 PICK _TLS-SERVER-PROTOCOL-OWNED? IF 2DROP DROP -1 EXIT THEN
    _TPHM-MLEN !  _TPHM-MSG !  _TPHM-CTX !
    _TPHM-MLEN @ 4 < IF -1 EXIT THEN
    _TPHM-MSG @ 1+ _BE24@ _TPHM-MLEN @ 4 - <> IF -1 EXIT THEN
    _TPHM-MSG @ C@ _TPHM-TYPE !
    _TPHM-TYPE @ TLSHT-SERVER-HELLO = IF
        TLSH-CLIENT-HELLO-SENT _TPHM-EXPECT? 0= IF -1 EXIT THEN
        _TPHM-MSG @ _TPHM-MLEN @ TLS-HRR? IF
            _TPHM-CTX @ _TPHM-MSG @ _TPHM-MLEN @ _TLS-HELLO-RETRY EXIT
        THEN
        _TPHM-CTX @ _TPHM-MSG @ _TPHM-MLEN @ TLS-PARSE-SERVER-HELLO
        DUP 0<> IF EXIT THEN DROP
        \ Append SH to transcript
        _TPHM-MSG @ _TPHM-MLEN @ TLS-TR-APPEND
        TLS-HS-TR-ERROR @ IF -1 EXIT THEN
        \ TLS 1.2's key exchange comes with ServerKeyExchange.
        _TPHM-CTX @ TLS-RECORD-12? IF
            TLSH-12-SERVER-HELLO _TPHM-CTX @ TLS-CTX.HS-STATE ! 0 EXIT
        THEN
        \ Compute shared secret — dispatch by negotiated group
        TLS-HS-GROUP @ TLS-GROUP-HYBRID-PQ = IF
            \ Hybrid PQ: X25519 DH + Kyber decaps + HKDF combine
            _TPHM-CTX @ TLS-CTX.MY-PRIVKEY X25519-PRIV 32 CMOVE
            _TPHM-CTX @ TLS-CTX.PEER-PUBKEY X25519-DH
            X25519-SHARED _PQ-SS-X 32 CMOVE
            TLS-HS-KYBER-CT TLS-HS-KYBER-SK _PQ-SS-K KYBER-DECAPS
            _PQ-SS-X _PQ-CAT 32 CMOVE
            _PQ-SS-K _PQ-CAT 32 + 32 CMOVE
            _TPHM-CTX @ TLS-CTX.SHARED PQ-DERIVE
            IF -1 EXIT THEN
        ELSE TLS-HS-GROUP @ TLS-GROUP-SECP256R1 = IF
            \ secp256r1, after a HelloRetryRequest: the shared point's x.
            _TPHM-CTX @ TLS-CTX.MY-PRIVKEY
            _TPHM-CTX @ TLS-CTX.PEER-POINT DUP 32 +  _HRR-QX _HRR-QY
            _P256-SECRET-MUL-CHECKED IF -1 EXIT THEN
            _HRR-QX _BN256-ZERO? IF -1 EXIT THEN
            _HRR-QX _TPHM-CTX @ TLS-CTX.SHARED _T12F-REVERSE
            _HRR-QX 32 0 FILL  _HRR-QY 32 0 FILL
        ELSE
            \ Plain X25519
            _TPHM-CTX @ TLS-CTX.MY-PRIVKEY X25519-PRIV 32 CMOVE
            _TPHM-CTX @ TLS-CTX.PEER-PUBKEY X25519-DH
            X25519-SHARED _BN256-ZERO? IF -1 EXIT THEN
            X25519-SHARED _TPHM-CTX @ TLS-CTX.SHARED 32 CMOVE
        THEN THEN
        \ Key schedule phase 1
        _TPHM-CTX @ TLS-KS-HANDSHAKE IF -1 EXIT THEN
        TLSH-SERVER-HELLO-RCVD _TPHM-CTX @ TLS-CTX.HS-STATE !
        0 EXIT
    THEN
    _TPHM-CTX @ TLS-RECORD-12? IF _TLS12-HS-MSG EXIT THEN
    _TPHM-TYPE @ TLSHT-ENCRYPTED-EXT = IF
        TLSH-SERVER-HELLO-RCVD _TPHM-EXPECT? 0= IF -1 EXIT THEN
        _TPHM-CTX @ _TPHM-MSG @ _TPHM-MLEN @ TLS-PARSE-ENCRYPTED-EXT
        IF -1 EXIT THEN
        _TPHM-MSG @ _TPHM-MLEN @ TLS-TR-APPEND
        TLS-HS-TR-ERROR @ IF -1 EXIT THEN
        TLSH-EE-RCVD _TPHM-CTX @ TLS-CTX.HS-STATE !
        0 EXIT
    THEN
    _TPHM-TYPE @ TLSHT-CERTIFICATE = IF
        TLSH-EE-RCVD TLSH-CERT-RCVD 0 _TPHM-CERTIFICATE EXIT
    THEN
    _TPHM-TYPE @ TLSHT-CERT-VERIFY = IF
        TLSH-CERT-RCVD _TPHM-EXPECT? 0= IF -1 EXIT THEN
        TLS-CERT-LAST-ERROR @ IF -1 EXIT THEN
        \ Verify signature BEFORE appending CV to transcript
        \ (signature is over transcript hash up to this point)
        _TPHM-CTX @ _TPHM-MSG @ _TPHM-MLEN @ TLS-VERIFY-CERT-SIG
        DUP 0<> IF
            0 _TPHM-CTX @ TLS-CTX.PEER-AUTH ! EXIT
        THEN DROP
        _TPHM-MSG @ _TPHM-MLEN @ TLS-TR-APPEND
        TLS-HS-TR-ERROR @ IF
            0 _TPHM-CTX @ TLS-CTX.PEER-AUTH ! -1 EXIT
        THEN
        1 _TPHM-CTX @ TLS-CTX.PEER-AUTH !
        TLSH-CV-RCVD _TPHM-CTX @ TLS-CTX.HS-STATE !
        0 EXIT
    THEN
    _TPHM-TYPE @ TLSHT-FINISHED = IF
        TLSH-CV-RCVD _TPHM-EXPECT? 0= IF -1 EXIT THEN
        _TPHM-CTX @ TLS-CTX.PEER-AUTH @ 1 <> IF -1 EXIT THEN
        _TPHM-MLEN @ 36 <> IF -1 EXIT THEN
        \ Verify server Finished MAC (transcript without this Finished)
        _TPHM-CTX @ _TPHM-MSG @ 4 + TLS-VERIFY-PEER-FINISHED
        DUP 0<> IF
            0 _TPHM-CTX @ TLS-CTX.PEER-AUTH ! EXIT
        THEN DROP
        \ Append server Finished to transcript
        _TPHM-MSG @ _TPHM-MLEN @ TLS-TR-APPEND
        TLS-HS-TR-ERROR @ IF
            0 _TPHM-CTX @ TLS-CTX.PEER-AUTH ! -1 EXIT
        THEN
        TLSH-SERVER-FINISHED _TPHM-CTX @ TLS-CTX.HS-STATE !
        0 EXIT
    THEN
    -1
;

\ --- Handshake Completion ---
\ TLS-HANDSHAKE-COMPLETE ( ctx rec -- reclen )
\   After server Finished verified and appended to transcript:
\   1. Build+encrypt client Finished (using handshake keys)
\   2. Derive and stage application traffic/exporter secrets
\   The caller must send the complete record and then call
\   TLS-HANDSHAKE-PUBLISH before application or exporter access.
\   Returns encrypted client Finished record length.
VARIABLE _THC-CTX
VARIABLE _THC-REC

: (TLS-HANDSHAKE-COMPLETE) ( ctx rec -- reclen )
    _THC-REC !  _THC-CTX !
    _THC-CTX @ TLS-CTX.ROLE @ TLS-ROLE-CLIENT <>
    _THC-CTX @ TLS-CTX.PEER-AUTH @ 1 <> OR
    _THC-CTX @ TLS-CTX.HS-STATE @ TLSH-SERVER-FINISHED <> OR IF 0 EXIT THEN
    _THC-CTX @  _THC-REC @  (TLS-BUILD-FINISHED)
    DUP 0= IF EXIT THEN
    >R
    _THC-CTX @ TLS-KS-APPLICATION IF R> DROP 0 EXIT THEN
    R>
;

: TLS-HANDSHAKE-COMPLETE ( ctx rec -- reclen )
    TLS-OWNER-TRY IF 2DROP 0 EXIT THEN
    (TLS-HANDSHAKE-COMPLETE)
    >R TLS-OWNER-RELEASE R> ;

\ TLS-HANDSHAKE-PUBLISH ( ctx -- ior )
\   Publish ESTABLISHED only after TCP accepted the complete client Finished.
\   The exporter master secret remains; superseded schedule secrets are wiped.
: (TLS-HANDSHAKE-PUBLISH) ( ctx -- ior )
    DUP 0= IF DROP TLS-E-STATE EXIT THEN
    DUP TLS-CTX.STATE @ TLSS-HANDSHAKE <>
    OVER TLS-CTX.HS-STATE @ TLSH-APPLICATION-READY <> OR
    OVER TLS-CTX.PEER-AUTH @ 1 <> OR
    OVER TLS-CTX.ERROR @ TLS-E-OK <> OR
    OVER TLS-CRYPTO-PROFILE TLS-CRYPTO-NONE = OR IF
        DROP TLS-E-STATE EXIT
    THEN
    DUP _TLS-SERVER-PIN-RELEASE DUP IF
        NIP _TLS-CREDENTIAL-IOR>TLS EXIT
    THEN DROP
    DUP TLS-HANDSHAKE-SECRETS-WIPE
    DUP TLS-CTX.TRANSCRIPT 32 0 FILL
    DUP _TLS-RX-WIPE-RAW
    TLS-PLAIN-WIPE
    DUP TLSH-CONNECTED SWAP TLS-CTX.HS-STATE !
    TLSS-ESTABLISHED SWAP TLS-CTX.STATE !
    TLS-TR-RESET TLS-HS-RBUF-RESET TLS-E-OK
;

: _TLS-SERVER-TRANSPORT-BOUND?  ( ctx -- flag )
    DUP _TLS-PURE-CTX-MEMBER? 0= IF DROP 0 EXIT THEN
    DUP TLS-CTX.ROLE @ TLS-ROLE-SERVER = >R
    DUP TLS-CTX.TCB @ 0<>
    OVER TLS-CTX.TCB-GENERATION @ 0<> OR
    OVER TLS-RXW.SERVER-EMIT-META TSE.TCB-SEAL + @ 0<> OR
    SWAP TLS-RXW.SERVER-EMIT-META TSE.TCB-GEN-SEAL + @ 0<> OR
    R> AND ;

: TLS-HANDSHAKE-PUBLISH ( ctx -- ior )
    TLS-OWNER-TRY IF DROP TLS-E-BUSY EXIT THEN
    DUP _TLS-SERVER-TRANSPORT-BOUND? IF
        DROP TLS-E-STATE _TLS-OWNER-RETURN EXIT
    THEN
    (TLS-HANDSHAKE-PUBLISH) _TLS-OWNER-RETURN ;

\ =====================================================================
\  §16.9a  TLS 1.3 Exporters (RFC 8446 §7.5)
\ =====================================================================
\
\ TLS-EXPORT
\ ( ctx label-a label-u context-a context-u out-a out-u -- ior )
\
\ The caller receives only derived output.  EXPORTER-MS is never returned.
\ The destination is published with one final MOVE after both HKDF expansions
\ succeed, and all intermediate/result scratch is wiped on every return.

CREATE TLS-L-EXPORTER
    101 C, 120 C, 112 C, 111 C, 114 C, 116 C, 101 C, 114 C,
8 CONSTANT /TLS-L-EXPORTER

32 CONSTANT TLS-EXPORT-HASH-LEN
8160 CONSTANT TLS-EXPORT-OUTPUT-MAX
CREATE TLS-EXPORT-INNER 32 ALLOT
CREATE TLS-EXPORT-CONTEXT-HASH 32 ALLOT
TLS-EXPORT-OUTPUT-MAX XBUF TLS-EXPORT-RESULT

VARIABLE _TEX-CTX
VARIABLE _TEX-LABEL
VARIABLE _TEX-LLEN
VARIABLE _TEX-CONTEXT
VARIABLE _TEX-CLEN
VARIABLE _TEX-OUT
VARIABLE _TEX-OLEN

: _TEX-BUFFERS-WIPE ( -- )
    TLS-EXPORT-INNER 32 0 FILL
    TLS-EXPORT-CONTEXT-HASH 32 0 FILL
    TLS-EXPORT-RESULT TLS-EXPORT-OUTPUT-MAX 0 FILL ;

: _TEX-META-WIPE ( -- )
    0 _TEX-CTX ! 0 _TEX-LABEL ! 0 _TEX-LLEN !
    0 _TEX-CONTEXT ! 0 _TEX-CLEN ! 0 _TEX-OUT ! 0 _TEX-OLEN ! ;

: _TEX-WIPE ( -- )
    _TEX-BUFFERS-WIPE _TEX-META-WIPE ;

: _TEX-RETURN ( ior -- ior )
    >R _TEX-WIPE TLS-OWNER-RELEASE R> ;

: _TEX-VALIDATE-RETURN ( ior -- ior )
    >R _TEX-META-WIPE TLS-OWNER-RELEASE R> ;

: _TEX-INTERNAL-OVERLAP? ( addr len -- flag )
    DUP 0= IF 2DROP 0 EXIT THEN
    2DUP TLS-CTXS @ /TLS-CTX TLS-MAX-CTX * _TLS-RANGES-OVERLAP? IF
        2DROP -1 EXIT
    THEN
    2DUP TLS-RX-WORKSPACES @ /TLS-RX-WORKSPACE TLS-MAX-CTX *
    _TLS-RANGES-OVERLAP? IF 2DROP -1 EXIT THEN
    2DUP TLS-HKDF-LABEL TLS-HKDF-LABEL-CAPACITY
    _TLS-RANGES-OVERLAP? IF 2DROP -1 EXIT THEN
    2DUP TLS-EXPORT-INNER 32 _TLS-RANGES-OVERLAP? IF 2DROP -1 EXIT THEN
    2DUP TLS-EXPORT-CONTEXT-HASH 32 _TLS-RANGES-OVERLAP? IF
        2DROP -1 EXIT
    THEN
    TLS-EXPORT-RESULT TLS-EXPORT-OUTPUT-MAX _TLS-RANGES-OVERLAP? ;

: _TEX-LABEL-VALID? ( -- flag )
    _TEX-LLEN @ 0 DO
        _TEX-LABEL @ I + C@ DUP 32 < SWAP 126 > OR IF
            0 UNLOOP EXIT
        THEN
    LOOP -1 ;

: _TEX-VALIDATE ( -- ior )
    _TEX-CTX @ TLS-CTX-MEMBER? 0= IF TLS-E-EXPORT-STATE EXIT THEN
    _TEX-CTX @ TLS-CTX-CLAIMED? 0= IF TLS-E-EXPORT-STATE EXIT THEN
    _TEX-CTX @ TLS-CTX-RAW-CALL? 0= IF TLS-E-EXPORT-STATE EXIT THEN
    _TEX-CTX @ TLS-CTX.STATE @ TLSS-ESTABLISHED <>
    _TEX-CTX @ TLS-CTX.HS-STATE @ TLSH-CONNECTED <> OR
    _TEX-CTX @ TLS-CTX.PEER-AUTH @ 1 <> OR
    _TEX-CTX @ TLS-CTX.ERROR @ TLS-E-OK <> OR
    _TEX-CTX @ TLS-CRYPTO-PROFILE TLS-CRYPTO-NONE = OR IF
        TLS-E-EXPORT-STATE EXIT
    THEN
    _TEX-LLEN @ DUP 1 < SWAP 249 > OR IF TLS-E-EXPORT-PARAM EXIT THEN
    _TEX-CLEN @ 0< IF TLS-E-EXPORT-PARAM EXIT THEN
    _TEX-OLEN @ DUP 0< SWAP TLS-EXPORT-OUTPUT-MAX > OR IF
        TLS-E-EXPORT-PARAM EXIT
    THEN
    _TEX-LABEL @ _TEX-LLEN @ CALLER-SPAN-STATUS IF
        TLS-E-EXPORT-RANGE EXIT
    THEN
    _TEX-CONTEXT @ _TEX-CLEN @ CALLER-SPAN-STATUS IF
        TLS-E-EXPORT-RANGE EXIT
    THEN
    _TEX-OUT @ _TEX-OLEN @ CALLER-SPAN-STATUS IF
        TLS-E-EXPORT-RANGE EXIT
    THEN
    _TEX-LABEL-VALID? 0= IF TLS-E-EXPORT-PARAM EXIT THEN
    _TEX-LABEL @ _TEX-LLEN @ _TEX-INTERNAL-OVERLAP? IF
        TLS-E-EXPORT-ALIAS EXIT
    THEN
    _TEX-CONTEXT @ _TEX-CLEN @ _TEX-INTERNAL-OVERLAP? IF
        TLS-E-EXPORT-ALIAS EXIT
    THEN
    _TEX-OUT @ _TEX-OLEN @ _TEX-INTERNAL-OVERLAP? IF
        TLS-E-EXPORT-ALIAS EXIT
    THEN
    _TEX-OUT @ _TEX-OLEN @ _TEX-LABEL @ _TEX-LLEN @
    _TLS-RANGES-OVERLAP? IF TLS-E-EXPORT-ALIAS EXIT THEN
    _TEX-OUT @ _TEX-OLEN @ _TEX-CONTEXT @ _TEX-CLEN @
    _TLS-RANGES-OVERLAP? IF TLS-E-EXPORT-ALIAS EXIT THEN
    TLS-E-OK ;

: TLS-EXPORT
    ( ctx label-a label-u context-a context-u out-a out-u -- ior )
    TLS-OWNER-TRY IF 2DROP 2DROP 2DROP DROP TLS-E-BUSY EXIT THEN
    _TEX-OLEN ! _TEX-OUT ! _TEX-CLEN ! _TEX-CONTEXT !
    _TEX-LLEN ! _TEX-LABEL ! _TEX-CTX !
    _TEX-VALIDATE DUP IF _TEX-VALIDATE-RETURN EXIT THEN DROP
    \ Validation must precede the wipe: an invalid caller may point its
    \ destination at exporter scratch, and output is unchanged on refusal.
    _TEX-BUFFERS-WIPE
    \ Derive-Secret(EXPORTER-MS, caller label, Hash("")) without exposing it.
    _TEX-CTX @ _TEX-CTX @ TLS-CTX.EXPORTER-MS
    _TEX-LABEL @ _TEX-LLEN @
    _TEX-CTX @ TLS-EMPTY-HASH TLS-EXPORT-HASH-LEN
    TLS-EXPORT-HASH-LEN TLS-EXPORT-INNER TLS-EXPAND-LABEL
    IF TLS-E-EXPORT-CRYPTO _TEX-RETURN EXIT THEN
    \ Hash the raw caller context; arbitrary admitted lengths collapse to 32B.
    _TEX-CTX @ _TEX-CONTEXT @ _TEX-CLEN @
    TLS-EXPORT-CONTEXT-HASH TLS-HASH
    IF TLS-E-EXPORT-CRYPTO _TEX-RETURN EXIT THEN
    \ Expand the intermediate with the fixed RFC 8446 "exporter" label.
    _TEX-CTX @ TLS-EXPORT-INNER
    TLS-L-EXPORTER /TLS-L-EXPORTER
    TLS-EXPORT-CONTEXT-HASH TLS-EXPORT-HASH-LEN
    _TEX-OLEN @ TLS-EXPORT-RESULT TLS-EXPAND-LABEL
    IF TLS-E-EXPORT-CRYPTO _TEX-RETURN EXIT THEN
    TLS-EXPORT-RESULT _TEX-OUT @ _TEX-OLEN @ MOVE
    TLS-E-OK _TEX-RETURN ;

: _TLS-CONNECTION-REVOKE ( ctx -- )
    DUP _TLS-SERVER-PROTOCOL-OWNED? IF DROP EXIT THEN
    0 OVER TLS-CTX.PEER-AUTH !
    DUP TLS-EXPORTER-WIPE
    DUP TLS-RECORD-SECRETS-WIPE
    DUP TLS-HANDSHAKE-SECRETS-WIPE
    DUP TLS-CTX.TRANSCRIPT 32 0 FILL
    TLS-PLAIN-WIPE
    DUP _TLS-SERVER-PIN-RELEASE DROP
    DUP TLS-RX-WIPE
    TLSS-CLOSING SWAP TLS-CTX.STATE ! ;

\ Transport retry exhaustion is distinct from ordinary write backpressure.
\ Surface it through the context's sticky status, erase the live traffic
\ secrets, and reclaim the terminal TCB only after its TLS owner observes it.
: _TLS-TRANSPORT-FAILED? ( ctx -- flag )
    DUP _TLS-SERVER-PROTOCOL-OWNED? IF DROP 0 EXIT THEN
    \ Already-authenticated application plaintext outranks a later terminal
    \ transport disposition.  Keep the epoch and exact TCB binding until the
    \ caller drains every retained byte; the first later observation publishes
    \ the sticky failure, revokes secrets, and reclaims the failed transport.
    DUP TLS-CTX.APP-LEN @ 0> IF DROP 0 EXIT THEN
    DUP _TLS-CTX>TCB DUP 0= IF
        DROP
        DUP TLS-CTX.TCB @ 0<>
        OVER TLS-CTX.TCB-GENERATION @ 0<> OR IF
            DUP TLS-E-TRANSPORT SWAP TLS-CTX.ERROR !
            DUP _TLS-CONNECTION-REVOKE
            DROP -1 EXIT
        THEN
        DROP 0 EXIT
    THEN
    TCB.STATE @ TCPS-FAILED = IF
        DUP TLS-E-TRANSPORT SWAP TLS-CTX.ERROR !
        DUP _TLS-CONNECTION-REVOKE
        DUP _TLS-OWNER-ABORT-TCB 2DROP
        DROP -1 EXIT
    THEN
    DROP 0 ;

: (TLS-IO-STATUS) ( ctx -- ior )
    DUP TLS-CTX-MEMBER? 0= IF DROP TLS-E-STATE EXIT THEN
    DUP TLS-CTX-CLAIMED? 0= IF DROP TLS-E-STATE EXIT THEN
    DUP TLS-CTX.ROLE @ DUP TLS-ROLE-CLIENT =
    SWAP TLS-ROLE-SERVER = OR 0= IF DROP TLS-E-STATE EXIT THEN
    DUP TLS-CTX.STATE @ TLSS-NONE = IF DROP TLS-E-STATE EXIT THEN
    DUP _TLS-SERVER-PROTOCOL-OWNED? IF DROP TLS-E-BUSY EXIT THEN
    DUP _TLS-TRANSPORT-FAILED? IF DROP TLS-E-TRANSPORT EXIT THEN
    TLS-CTX.ERROR @ ;

\ Public sticky I/O status.  A first observation of transport exhaustion
\ revokes the TLS epoch and reclaims its terminal TCB under the TLS owner.
: TLS-IO-STATUS ( ctx -- ior )
    TLS-OWNER-TRY IF DROP TLS-E-BUSY EXIT THEN
    DUP TLS-CTX-RAW-CALL? 0= IF
        DROP TLS-E-STATE _TLS-OWNER-RETURN EXIT
    THEN
    (TLS-IO-STATUS) >R TLS-OWNER-RELEASE R> ;

\ --- Attached initial TLSPlaintext ClientHello ingress ---
\ The first production-facing server reader reassembles one complete
\ ClientHello across TLSPlaintext records and arbitrary TCP segmentation.  A
\ call completes at most one current record, so backpressure stays visible and
\ a following TCP record remains in the exact accepted child's receive ring.
\ The handshake header supplies the protocol-derived bound; trailing or
\ coalesced handshake bytes are rejected instead of silently consumed.
\ Progress distinguishes a committed nonfinal record from true backpressure,
\ so an edge-triggered upper driver knows when to step again immediately.
16384 CONSTANT TLS-PLAINTEXT-FRAGMENT-MAX
0 CONSTANT TLS-SERVER-CLIENT-HELLO-NONE
1 CONSTANT TLS-SERVER-CLIENT-HELLO-RECORD
2 CONSTANT TLS-SERVER-CLIENT-HELLO-COMPLETE

\ Exact attached server readers share one owner-qualified receive primitive.
\ The caller owns TLS lock 10 and supplies the context whose reciprocal TCB
\ authority is already sealed by the server handshake.  A positive short read
\ is retained in the context lane and remains ordinary stream backpressure.
VARIABLE _TSAR-CTX
VARIABLE _TSAR-NEED
VARIABLE _TSAR-MISSING
VARIABLE _TSAR-ACTUAL
VARIABLE _TSAR-TCP-IOR

: _TSAR-SCRATCH-WIPE  ( -- )
    0 _TSAR-CTX ! 0 _TSAR-NEED ! 0 _TSAR-MISSING !
    0 _TSAR-ACTUAL ! 0 _TSAR-TCP-IOR ! ;

: _TLS-SERVER-ATTACHED-READ-TO  ( ctx need -- ior )
    _TSAR-NEED ! _TSAR-CTX !
    _TSAR-NEED @ DUP 0< SWAP TLS-RX-RECORD-CAPACITY > OR IF
        TLS-E-STATE EXIT
    THEN
    _TSAR-CTX @ TLS-CTX.RX-REC-LEN @ _TSAR-NEED @ >= IF
        TLS-E-OK EXIT
    THEN
    _TSAR-NEED @ _TSAR-CTX @ TLS-CTX.RX-REC-LEN @ -
    DUP _TSAR-MISSING !
    _TSAR-CTX @ _TSAR-CTX @ TLS-RXW.RECORD
    _TSAR-CTX @ TLS-CTX.RX-REC-LEN @ + ROT
    _TLS-OWNER-RECV
    _TSAR-TCP-IOR ! _TSAR-ACTUAL !
    _TSAR-TCP-IOR @ DUP IF
        TCP-ACCEPT-E-BUSY = IF TLS-E-BUSY ELSE TLS-E-TRANSPORT THEN
        EXIT
    THEN DROP
    _TSAR-ACTUAL @ DUP 0< IF DROP TLS-E-TRANSPORT EXIT THEN
    DUP _TSAR-MISSING @ > IF DROP TLS-E-TRANSPORT EXIT THEN
    _TSAR-CTX @ TLS-CTX.RX-REC-LEN +!
    _TSAR-CTX @ TLS-CTX.RX-REC-LEN @ _TSAR-NEED @ >= IF
        TLS-E-OK
    ELSE
        TLS-E-WOULD-BLOCK
    THEN ;

VARIABLE _TSCH-CTX
VARIABLE _TSCH-CTX-GEN
VARIABLE _TSCH-META
VARIABLE _TSCH-TOTAL
VARIABLE _TSCH-TCB
VARIABLE _TSCH-TCB-GEN
VARIABLE _TSCH-FRAGMENT
VARIABLE _TSCH-FILLED
VARIABLE _TSCH-EXPECTED
VARIABLE _TSCH-NEXT-FILLED
VARIABLE _TSCH-PROGRESS
VARIABLE _TSCH-ALERT
VARIABLE _TSCH-IOR

: _TSCH-SCRATCH-WIPE  ( -- )
    _TSAR-SCRATCH-WIPE
    0 _TSCH-CTX ! 0 _TSCH-CTX-GEN ! 0 _TSCH-META ! 0 _TSCH-TOTAL !
    0 _TSCH-TCB ! 0 _TSCH-TCB-GEN !
    0 _TSCH-FRAGMENT ! 0 _TSCH-FILLED ! 0 _TSCH-EXPECTED !
    0 _TSCH-NEXT-FILLED !
    0 _TSCH-PROGRESS ! 0 _TSCH-ALERT ! 0 _TSCH-IOR ! ;

: _TSCH-PARTIAL-VALID?  ( -- flag )
    _TSCH-CTX @ TLS-RXW.SERVER-META DUP _TSCH-META !
    TSM.CH-FILLED + @ DUP 0< IF DROP 0 EXIT THEN
    DUP TLS-SERVER-CH-CAPACITY > IF DROP 0 EXIT THEN
    _TSCH-FILLED !
    _TSCH-META @ TSM.CH-LEN + @ DUP 0< IF DROP 0 EXIT THEN
    DUP TLS-SERVER-CH-CAPACITY > IF DROP 0 EXIT THEN
    _TSCH-EXPECTED !
    _TSCH-FILLED @ 0= IF _TSCH-EXPECTED @ 0= EXIT THEN
    _TSCH-CTX @ TLS-RXW.SERVER-CH C@ TLSHT-CLIENT-HELLO <> IF
        0 EXIT
    THEN
    _TSCH-FILLED @ 4 < IF _TSCH-EXPECTED @ 0= EXIT THEN
    _TSCH-CTX @ TLS-RXW.SERVER-CH 1+ _BE24@ 4 +
    _TSCH-EXPECTED @ <> IF 0 EXIT THEN
    \ Exact completion is consumed by the parser before the owner is released;
    \ only a strict prefix is a valid state between public calls.
    _TSCH-FILLED @ _TSCH-EXPECTED @ < ;

: _TSCH-CONTEXT-VALID?  ( ctx -- flag )
    DUP _TPCH-CONTEXT-READY?
    OVER TLS-CTX-CLAIMED? AND
    OVER TLS-CTX.HELLO-PROFILE @ TLS-HELLO-STANDARD = AND
    OVER TLS-CTX.SOCKET-OWNER @ 0= AND
    OVER TLS-CTX.CLOSE-PHASE @ TLS-CLOSE-NONE = AND
    OVER TLS-CTX.TCB @ 0<> AND
    OVER TLS-CTX.TCB-GENERATION @ 0<> AND
    OVER TLS-CTX.PEER-AUTH @ 0= AND
    OVER TLS-CTX.WR-SEQ @ 0= AND
    OVER TLS-CTX.RD-SEQ @ 0= AND
    OVER TLS-CTX.APP-OFF @ 0= AND
    OVER TLS-CTX.APP-LEN @ 0= AND
    OVER TLS-CTX.RX-REC-LEN @ DUP 0>=
    SWAP TLS-RX-RECORD-CAPACITY <= AND AND
    OVER TLS-CTX.RX-REC-ERROR @ 0= AND
    OVER TLS-CTX.RX-HS-LEN @ 0= AND
    OVER TLS-CTX.RX-HS-ERROR @ 0= AND
    OVER TLS-RXW.SERVER-META TSM.FLAGS + @
    TSMF-CRED-PINNED = AND
    OVER _TLS-SERVER-PROTOCOL-OWNED? 0= AND
    SWAP DROP
    _TSCH-PARTIAL-VALID? AND ;

: _TSCH-RECORD-CLEAR  ( -- )
    _TSCH-CTX @ TLS-CTX.RX-REC-LEN @ DUP 0> IF
        _TSCH-CTX @ TLS-RXW.RECORD SWAP 0 FILL
    ELSE
        DROP
    THEN
    0 _TSCH-CTX @ TLS-CTX.RX-REC-LEN ! ;

: _TSCH-RECORD-WIPE  ( -- )
    _TSCH-CTX @ TLS-RXW.RECORD TLS-RX-RECORD-CAPACITY 0 FILL
    0 _TSCH-CTX @ TLS-CTX.RX-REC-LEN ! ;

: _TSCH-CLIENT-HELLO-CLEAR  ( -- )
    _TSCH-CTX @ TLS-RXW.SERVER-CH TLS-SERVER-CH-STRIDE 0 FILL
    0 _TSCH-CTX @ TLS-RXW.SERVER-META TSM.CH-LEN + !
    0 _TSCH-CTX @ TLS-RXW.SERVER-META TSM.CH-FILLED + ! ;

: _TSCH-BINDING-CLEAR  ( -- )
    0 _TSCH-CTX @ TLS-CTX.TCB-GENERATION !
    0 _TSCH-CTX @ TLS-CTX.TCB ! ;

\ Abort only the incarnation retained by this TLS context.  A stale lower
\ token means that incarnation was already disposed; clear local authority
\ without touching the replacement occupying the same TCB address.
: _TSCH-EXACT-ABORT  ( -- ior )
    _TSCH-CTX @ TLS-CTX.TCB @ _TSCH-TCB !
    _TSCH-CTX @ TLS-CTX.TCB-GENERATION @ _TSCH-TCB-GEN !
    _TSCH-TCB @ _TSCH-TCB-GEN @ OR 0= IF TLS-E-OK EXIT THEN
    _TSCH-TCB @ 0= _TSCH-TCB-GEN @ 0= OR IF
        TLS-E-TRANSPORT EXIT
    THEN
    _TSCH-TCB @ _TSCH-TCB-GEN @ _TSCH-CTX @
    TCP-OWNER-ABORT-ACQUIRE
    DUP 0= IF 2DROP _TSCH-BINDING-CLEAR TLS-E-OK EXIT THEN
    DUP TCP-ACCEPT-E-STALE = IF
        2DROP _TSCH-BINDING-CLEAR TLS-E-OK EXIT
    THEN
    NIP ;

: _TSCH-TRANSPORT-TERMINAL  ( -- )
    0 _TSCH-ALERT ! TLS-E-TRANSPORT _TSCH-IOR !
    TLS-E-TRANSPORT _TSCH-CTX @ TLS-CTX.ERROR !
    _TSCH-RECORD-WIPE _TSCH-CLIENT-HELLO-CLEAR
    _TSCH-EXACT-ABORT DUP IF
        DROP TLSS-CLOSING _TSCH-CTX @ TLS-CTX.STATE ! EXIT
    THEN DROP
    _TSCH-CTX @ _TLS-CONNECTION-REVOKE ;

: _TSCH-PROTOCOL-FAIL  ( alert -- )
    _TSCH-ALERT ! TLS-E-OK _TSCH-IOR !
    _TSCH-RECORD-CLEAR _TSCH-CLIENT-HELLO-CLEAR
    \ The returned wire alert is fatal.  Retain the reciprocal transport and
    \ credential pin for a later alert sender or TLS-ABORT, but never admit a
    \ second ClientHello after the caller has observed this peer failure.
    TLS-E-RECORD _TSCH-CTX @ TLS-CTX.ERROR !
    0 _TSCH-CTX @ TLS-CTX.PEER-AUTH !
    TLSS-CLOSING _TSCH-CTX @ TLS-CTX.STATE ! ;

: _TSCH-HEADER-ALERT  ( -- alert )
    _TSCH-CTX @ TLS-RXW.RECORD C@ TLS-CT-HANDSHAKE <> IF
        TLS-AD-UNEXPECTED-MESSAGE EXIT
    THEN
    _TSCH-CTX @ TLS-RXW.RECORD 1+ C@ 3 <> IF
        TLS-AD-PROTOCOL-VERSION EXIT
    THEN
    _TSCH-CTX @ TLS-RXW.RECORD 2 + C@
    DUP 1 = SWAP 3 = OR 0= IF TLS-AD-PROTOCOL-VERSION EXIT THEN
    _TSCH-CTX @ TLS-RXW.RECORD 3 + _BE16@
    DUP 0= IF DROP TLS-AD-DECODE-ERROR EXIT THEN
    TLS-PLAINTEXT-FRAGMENT-MAX > IF TLS-AD-RECORD-OVERFLOW EXIT THEN
    0 ;

\ Make one owner-qualified receive attempt toward NEED.  Positive partial
\ progress is retained but still reported as WOULD-BLOCK.  NET contention is
\ separately retryable; every stale/dead/malformed transport result is
\ terminal for this exact TLS attachment.
: _TSCH-READ-TO  ( need -- ior )
    _TSCH-CTX @ SWAP _TLS-SERVER-ATTACHED-READ-TO ;

: _TSCH-READ-FAIL  ( ior -- )
    DUP TLS-E-TRANSPORT = IF
        DROP _TSCH-TRANSPORT-TERMINAL
    ELSE
        _TSCH-IOR !
    THEN ;

: _TSCH-RESULT  ( -- progress alert ior )
    _TSCH-PROGRESS @ _TSCH-ALERT @ _TSCH-IOR @ ;

: _TSCH-APPEND-FRAGMENT  ( -- alert )
    _TSCH-CTX @ TLS-RXW.SERVER-META DUP _TSCH-META !
    TSM.CH-FILLED + @ _TSCH-FILLED !
    _TSCH-META @ TSM.CH-LEN + @ _TSCH-EXPECTED !
    _TSCH-CTX @ TLS-RXW.RECORD 3 + _BE16@ _TSCH-FRAGMENT !
    _TSCH-FILLED @ 0= IF
        _TSCH-CTX @ TLS-RXW.RECORD 5 + C@
        TLSHT-CLIENT-HELLO <> IF TLS-AD-UNEXPECTED-MESSAGE EXIT THEN
    THEN
    _TSCH-FILLED @ _TSCH-FRAGMENT @ + DUP _TSCH-NEXT-FILLED !
    TLS-SERVER-CH-CAPACITY > IF TLS-AD-DECODE-ERROR EXIT THEN
    _TSCH-EXPECTED @ IF
        _TSCH-NEXT-FILLED @ _TSCH-EXPECTED @ > IF
            TLS-AD-DECODE-ERROR EXIT
        THEN
    THEN
    _TSCH-CTX @ TLS-RXW.RECORD 5 +
    _TSCH-CTX @ TLS-RXW.SERVER-CH _TSCH-FILLED @ +
    _TSCH-FRAGMENT @ MOVE
    _TSCH-NEXT-FILLED @ _TSCH-META @ TSM.CH-FILLED + !
    _TSCH-NEXT-FILLED @ 4 >= _TSCH-EXPECTED @ 0= AND IF
        _TSCH-CTX @ TLS-RXW.SERVER-CH 1+ _BE24@ 4 +
        DUP _TSCH-EXPECTED !
        TLS-SERVER-CH-CAPACITY > IF TLS-AD-DECODE-ERROR EXIT THEN
        _TSCH-EXPECTED @ _TSCH-META @ TSM.CH-LEN + !
    THEN
    _TSCH-EXPECTED @ IF
        _TSCH-NEXT-FILLED @ _TSCH-EXPECTED @ > IF
            TLS-AD-DECODE-ERROR EXIT
        THEN
    THEN
    0 ;

: _TSCH-PROCESS-RECORD  ( -- )
    _TSCH-APPEND-FRAGMENT DUP IF
        _TSCH-PROTOCOL-FAIL EXIT
    THEN DROP
    _TSCH-RECORD-CLEAR
    _TSCH-EXPECTED @ 0=
    _TSCH-NEXT-FILLED @ _TSCH-EXPECTED @ < OR IF
        TLS-SERVER-CLIENT-HELLO-RECORD _TSCH-PROGRESS ! EXIT
    THEN
    _TSCH-CTX @ _TSCH-EXPECTED @
    (TLS-PARSE-RETAINED-CLIENT-HELLO)
    DUP IF
        _TSCH-PROTOCOL-FAIL
    ELSE
        DROP TLS-SERVER-CLIENT-HELLO-COMPLETE _TSCH-PROGRESS !
    THEN ;

: (TLS-SERVER-CLIENT-HELLO-STEP)  ( -- progress alert ior )
    TLS-SERVER-CLIENT-HELLO-NONE _TSCH-PROGRESS !
    0 _TSCH-ALERT ! TLS-E-OK _TSCH-IOR ! 0 _TSCH-TOTAL !
    5 _TSCH-READ-TO DUP IF
        _TSCH-READ-FAIL _TSCH-RESULT EXIT
    THEN DROP
    _TSCH-HEADER-ALERT ?DUP IF
        _TSCH-PROTOCOL-FAIL _TSCH-RESULT EXIT
    THEN
    _TSCH-CTX @ TLS-RXW.RECORD 3 + _BE16@ 5 +
    _TSCH-TOTAL !
    _TSCH-CTX @ TLS-CTX.RX-REC-LEN @ _TSCH-TOTAL @ > IF
        TLS-E-STATE _TSCH-IOR ! _TSCH-RESULT EXIT
    THEN
    _TSCH-TOTAL @ _TSCH-READ-TO DUP IF
        _TSCH-READ-FAIL _TSCH-RESULT EXIT
    THEN DROP
    _TSCH-PROCESS-RECORD
    _TSCH-RESULT ;

: _TSCH-RELEASE  ( progress alert ior -- progress alert ior )
    >R >R >R _TSCH-SCRATCH-WIPE TLS-OWNER-RELEASE R> R> R> ;

: _TSCH-OWNER-TO-ONE  ( -- )
    BEGIN
        TLS-OWNER-DEPTH @ 1 > _TLS-OWNER? AND
    WHILE
        TLS-OWNER-RELEASE
    REPEAT ;

: _TSCH-STEP-BODY  ( -- )
    (TLS-SERVER-CLIENT-HELLO-STEP)
    _TSCH-IOR ! _TSCH-ALERT ! _TSCH-PROGRESS ! ;

\ A lower invariant throw has already crossed a boundary whose exact
\ disposition is unknown.  Do no further lower I/O here: erase retained peer
\ bytes, publish a terminal status, and preserve authority for TLS-ABORT.
: _TSCH-RECOVERY-FALLBACK  ( -- )
    TLS-SERVER-CLIENT-HELLO-NONE _TSCH-PROGRESS !
    0 _TSCH-ALERT ! TLS-E-TRANSPORT _TSCH-IOR !
    _TSCH-CTX @ DUP _TLS-PURE-CTX-MEMBER? 0= IF DROP EXIT THEN
    DUP TLS-CTX-CLAIMED? 0= IF DROP EXIT THEN
    TLS-E-TRANSPORT OVER TLS-CTX.ERROR !
    0 OVER TLS-CTX.PEER-AUTH !
    DROP
    \ A lower receive may have copied bytes before throwing from its ACK path,
    \ so the published length is not a sufficient wipe bound here.
    _TSCH-RECORD-WIPE _TSCH-CLIENT-HELLO-CLEAR
    TLSS-CLOSING _TSCH-CTX @ TLS-CTX.STATE ! ;

: TLS-SERVER-CLIENT-HELLO-STEP
    ( ctx ctx-generation -- progress alert ior )
    OVER _TLS-PURE-CTX-MEMBER? 0= IF
        2DROP TLS-SERVER-CLIENT-HELLO-NONE 0 TLS-E-STATE EXIT
    THEN
    DUP 0= IF
        2DROP TLS-SERVER-CLIENT-HELLO-NONE 0 TLS-E-STATE EXIT
    THEN
    NET-TX-OWNER-DEPTH @ 0> _NET-TX-OWNER? AND IF
        2DROP TLS-SERVER-CLIENT-HELLO-NONE 0 TLS-E-BUSY EXIT
    THEN
    TLS-OWNER-DEPTH @ IF
        2DROP TLS-SERVER-CLIENT-HELLO-NONE 0 TLS-E-BUSY EXIT
    THEN
    TLS-OWNER-TRY IF
        2DROP TLS-SERVER-CLIENT-HELLO-NONE 0 TLS-E-BUSY EXIT
    THEN
    _TSCH-CTX-GEN ! _TSCH-CTX !
    _TSCH-CTX @ TLS-CTX.GENERATION @ _TSCH-CTX-GEN @ <>
    _TSCH-CTX @ TLS-CTX-CLAIMED? 0= OR IF
        TLS-SERVER-CLIENT-HELLO-NONE 0 TLS-E-STATE _TSCH-RELEASE EXIT
    THEN
    _TSCH-CTX @ _TSCH-CONTEXT-VALID? 0= IF
        TLS-SERVER-CLIENT-HELLO-NONE 0 TLS-E-STATE _TSCH-RELEASE EXIT
    THEN
    ['] _TSCH-STEP-BODY CATCH ?DUP IF
        DROP _TSCH-OWNER-TO-ONE _TSCH-RECOVERY-FALLBACK
    THEN
    _TSCH-OWNER-TO-ONE _TSCH-RESULT _TSCH-RELEASE ;

\ =====================================================================
\  §16.9b  TLS 1.3 Server Flight Emission
\ =====================================================================
\
\ TLS-SERVER-FLIGHT-STEP-WITH ( ctx send-xt -- progress ior )
\   Advance at most one retained server-flight record.  SEND-XT has stack
\   effect ( ctx record-a record-u -- actual ) and is always invoked without
\   TLS lock 10.  RECORD-A is borrowed and read-only for that call.  Zero is
\   backpressure; the exact length means the callback has synchronously
\   accepted or independently retained every byte; any other result is
\   terminal.  The callback must return without owning TLS lock 10.
\
\ This generic callback boundary remains socket-independent and requires an
\ exact zero transport seal.  TLS-SERVER-FLIGHT-STEP is the separate attached
\ entry: it uses only the accepted child's sealed reciprocal authority and
\ never grants a caller-selected callback access to that transport token.
\ Its `( ctx ctx-generation -- progress ior )` handle also rejects a stale
\ context incarnation before any retained record or TCP state can mutate.
\
\ Plaintext ServerHello has an ordinary TLSPlaintext header and consumes no
\ protected-record sequence.  Later handshake messages are encrypted exactly
\ once into the context-owned pending lane.  A zero-result retry therefore
\ offers byte-identical ciphertext and the same nonce.  Committed cursors and
\ WR-SEQ advance only after exact transport admission.

22 CONSTANT TLS-SERVER-PROTECTED-OVERHEAD
TCP-MSS TLS-SERVER-PROTECTED-OVERHEAD -
CONSTANT TLS-SERVER-PROTECTED-PLAIN-MAX

VARIABLE _TSSE-CTX
VARIABLE _TSSE-META
VARIABLE _TSSE-EMETA
VARIABLE _TSSE-PHASE
VARIABLE _TSSE-OFF
VARIABLE _TSSE-CHAIN-OFF
VARIABLE _TSSE-CERT-U
VARIABLE _TSSE-CERT-INDEX
VARIABLE _TSSE-SRC
VARIABLE _TSSE-U
VARIABLE _TSSE-OUT-U
VARIABLE _TSSE-LEFT
VARIABLE _TSSE-STOP
VARIABLE _TSSE-SEQ
VARIABLE _TSSE-REC-U
VARIABLE _TSSE-IOR
VARIABLE _TSSE-SEND-XT
VARIABLE _TSSE-SEALED-TCB
VARIABLE _TSSE-SEALED-GEN

VARIABLE _TSSE-GUARD-CTX
VARIABLE _TSSE-GUARD-XT
VARIABLE _TSSE-GUARD-ACTION
VARIABLE _TSSE-GUARD-PROGRESS
VARIABLE _TSSE-GUARD-IOR

: _TSSE-RECORD-SCRATCH-WIPE  ( -- )
    TLS-INNER-BUF /TLS-INNER-BUF 0 FILL
    TLS-CIPHER-BUF 1520 0 FILL
    TLS-NONCE-BUF 12 0 FILL TLS-REC-HDR 5 0 FILL
    TLS-PAD-BUF 16 0 FILL AES-TAG-BUF 16 0 FILL
    _TSFT-CERT-HEADER 8 0 FILL
    _TSFT-ENTRY-HEADER 3 0 FILL
    _TSFT-ENTRY-EXTENSIONS 2 0 FILL
    0 _DB-A ! 0 _DB-LIMIT ! 0 _DB-NLEN ! 0 _DB-LEN !
    0 _DB-VAL ! 0 _DB-NEXT ! 0 _DB-TAG !
    0 _TER-CTX ! 0 _TER-CTYPE ! 0 _TER-PT !
    0 _TER-PLEN ! 0 _TER-REC ! 0 _TER-ILEN !
    0 _TSSE-META ! 0 _TSSE-EMETA ! 0 _TSSE-PHASE !
    0 _TSSE-OFF ! 0 _TSSE-CHAIN-OFF ! 0 _TSSE-CERT-U !
    0 _TSSE-CERT-INDEX ! 0 _TSSE-SRC ! 0 _TSSE-U !
    0 _TSSE-OUT-U ! 0 _TSSE-LEFT ! 0 _TSSE-STOP !
    0 _TSSE-SEQ ! 0 _TSSE-REC-U ! 0 _TSSE-IOR ! 0 _TSSE-SEND-XT !
    0 _TSSE-SEALED-TCB ! 0 _TSSE-SEALED-GEN !
    0 _TSSE-CTX ! ;

: _TSSE-PENDING-WIPE  ( ctx -- )
    DUP TLS-RXW.SERVER-PENDING TLS-SERVER-PENDING-STRIDE 0 FILL
    TLS-RXW.SERVER-EMIT-META TSE.PENDING-STATE +
    TSE.TCB-SEAL TSE.PENDING-STATE - 0 FILL ;

: _TSSE-DRIVER-OURS?  ( ctx -- flag )
    TLS-RXW.SERVER-EMIT-META
    DUP TSE.DRIVER-CLAIMED + @ 0<> IF
        DUP TSE.DRIVER-CORE + @ COREID =
        SWAP TSE.DRIVER-TASK + @ TASK-ID = AND EXIT
    THEN
    DROP 0 ;

: _TSSE-DRIVER-CLAIM  ( ctx -- ior )
    DUP TLS-RXW.SERVER-EMIT-META DUP TSE.DRIVER-CLAIMED + @ IF
        2DROP TLS-E-BUSY EXIT
    THEN
    COREID OVER TSE.DRIVER-CORE + !
    TASK-ID OVER TSE.DRIVER-TASK + !
    -1 SWAP TSE.DRIVER-CLAIMED + !
    DROP TLS-E-OK ;

: _TSSE-DRIVER-TAKEOVER  ( ctx -- )
    TLS-RXW.SERVER-EMIT-META
    COREID OVER TSE.DRIVER-CORE + !
    TASK-ID OVER TSE.DRIVER-TASK + !
    -1 SWAP TSE.DRIVER-CLAIMED + ! ;

: _TSSE-DRIVER-CLEAR  ( ctx -- )
    TLS-RXW.SERVER-EMIT-META
    DUP TSE.DRIVER-CORE + 2 CELLS 0 FILL
    TSE.DRIVER-CLAIMED + 0 SWAP ! ;

: _TSSE-PENDING-VALID?  ( ctx send-xt -- flag )
    _TSSE-SEND-XT ! _TSSE-CTX !
    _TSSE-CTX @ TLS-RXW.SERVER-EMIT-META _TSSE-EMETA !
    _TSSE-EMETA @ TSE.SEND-XT + @ _TSSE-SEND-XT @ <> IF 0 EXIT THEN
    _TSSE-EMETA @ TSE.PENDING-LEN + @ DUP 0>
    SWAP TLS-SERVER-PENDING-CAPACITY <= AND 0= IF 0 EXIT THEN
    _TSSE-EMETA @ TSE.PENDING-PLAIN-LEN + @ DUP 0>
    SWAP TLS-SERVER-PROTECTED-PLAIN-MAX <= AND 0= IF 0 EXIT THEN
    _TSSE-EMETA @ TSE.PENDING-KIND + @
    DUP TLS-SERVER-PENDING-PLAINTEXT = IF
        DROP
        _TSSE-EMETA @ TSE.PENDING-PLAIN-LEN + @ 5 +
        _TSSE-EMETA @ TSE.PENDING-LEN + @ =
        _TSSE-EMETA @ TSE.PENDING-SEQ + @ 0= AND
        _TSSE-EMETA @ TSE.PHASE + @ TLS-SERVER-EMIT-PHASE-SH = AND
        _TSSE-CTX @ TLS-RXW.SERVER-PENDING C@ TLS-CT-HANDSHAKE = AND
    ELSE
        TLS-SERVER-PENDING-PROTECTED = IF
            _TSSE-EMETA @ TSE.PENDING-PLAIN-LEN + @
            TLS-SERVER-PROTECTED-OVERHEAD +
            _TSSE-EMETA @ TSE.PENDING-LEN + @ =
            _TSSE-EMETA @ TSE.PENDING-SEQ + @
            _TSSE-CTX @ TLS-CTX.WR-SEQ @ = AND
            _TSSE-EMETA @ TSE.PHASE + @ TLS-SERVER-EMIT-PHASE-EE >= AND
            _TSSE-EMETA @ TSE.PHASE + @
            TLS-SERVER-EMIT-PHASE-FIN-MESSAGE <= AND
            _TSSE-CTX @ TLS-RXW.SERVER-PENDING C@
            TLS-CT-APP-DATA = AND
        ELSE
            0
        THEN
    THEN
    DUP 0= IF EXIT THEN DROP
    _TSSE-CTX @ TLS-RXW.SERVER-PENDING 1+ C@ 3 =
    _TSSE-CTX @ TLS-RXW.SERVER-PENDING 2 + C@ 3 = AND
    _TSSE-CTX @ TLS-RXW.SERVER-PENDING 3 + NW16@
    _TSSE-EMETA @ TSE.PENDING-LEN + @ 5 - = AND ;

: _TSSE-LOAD  ( ctx -- )
    DUP _TSSE-CTX !
    DUP TLS-RXW.SERVER-META _TSSE-META !
    TLS-RXW.SERVER-EMIT-META DUP _TSSE-EMETA !
    DUP TSE.PHASE + @ _TSSE-PHASE !
    DROP
    _TSSE-META @ TSM.PHASE-OFF + @ _TSSE-OFF !
    _TSSE-META @ TSM.CHAIN-OFF + @ _TSSE-CHAIN-OFF !
    _TSSE-META @ TSM.CURRENT-CERT-U + @ _TSSE-CERT-U !
    _TSSE-META @ TSM.CERT-INDEX + @ _TSSE-CERT-INDEX ! ;

: _TSSE-SEAL@  ( ctx -- tcb generation )
    TLS-RXW.SERVER-EMIT-META
    DUP TSE.TCB-SEAL + @ SWAP TSE.TCB-GEN-SEAL + @ ;

: _TSSE-SEAL-ZERO?  ( ctx -- flag )
    _TSSE-SEAL@ OR 0= ;

: _TSSE-SEAL-CURRENT?  ( ctx -- flag )
    DUP _TSSE-SEAL@
    2 PICK TLS-CTX.TCB-GENERATION @ = >R
    SWAP TLS-CTX.TCB @ = R> AND ;

: _TSSE-SEAL-BOUND?  ( ctx -- flag )
    DUP _TSSE-SEAL@ SWAP 0<> SWAP 0<> AND
    SWAP _TSSE-SEAL-CURRENT? AND ;

: _TSSE-CONTINUITY-VALID?  ( ctx -- flag )
    DUP _TSSE-SEAL-ZERO? IF
        DUP TLS-CTX.TCB @ 0=
        SWAP TLS-CTX.TCB-GENERATION @ 0= AND
    ELSE
        _TSSE-SEAL-BOUND?
    THEN ;

: _TSSE-PROTOCOL-VALID?  ( ctx -- flag )
    DUP _TLS-PURE-CTX-MEMBER? 0= IF DROP 0 EXIT THEN
    DUP TLS-CTX.STATE @ TLSS-HANDSHAKE =
    OVER TLS-CTX.ROLE @ TLS-ROLE-SERVER = AND
    OVER TLS-CTX.ERROR @ TLS-E-OK = AND
    OVER _TLS-SERVER-PINNED? AND
    OVER TLS-RXW.SERVER-META TSM.FLIGHT-PHASE + @
    TLS-SERVER-FLIGHT-COMPLETE = AND
    OVER TLS-RXW.SERVER-META TSM.TRANSCRIPT-PHASE + @
    TLS-SERVER-TRANSCRIPT-SERVER-FINISHED = AND
    OVER TLS-RXW.SERVER-EMIT-META TSE.PHASE + @
    DUP TLS-SERVER-EMIT-PHASE-SH >=
    SWAP TLS-SERVER-EMIT-PHASE-FINISHED <= AND AND
    OVER TLS-RXW.SERVER-EMIT-META TSE.PHASE + @
    TLS-SERVER-EMIT-PHASE-FINISHED = IF
        OVER TLS-CTX.HS-STATE @ TLSH-CLIENT-FINISHED-PENDING = AND
    ELSE
        OVER TLS-CTX.HS-STATE @ TLSH-SERVER-FLIGHT-READY = AND
    THEN
    SWAP DROP ;

: _TSSE-CONTEXT-VALID?  ( ctx -- flag )
    DUP _TSSE-PROTOCOL-VALID? 0= IF DROP 0 EXIT THEN
    _TSSE-CONTINUITY-VALID? ;

: _TSSE-PLAINTEXT-HEADER!  ( len out -- )
    >R
    TLS-CT-HANDSHAKE R@ C!
    3 R@ 1+ C! 3 R@ 2 + C!
    R@ 3 + NW16!
    R> DROP ;

: _TSSE-NEXT-CURSOR!  ( -- )
    _TSSE-PHASE @ _TSSE-EMETA @ TSE.NEXT-PHASE + !
    _TSSE-OFF @ _TSSE-EMETA @ TSE.NEXT-PHASE-OFF + !
    _TSSE-CHAIN-OFF @ _TSSE-EMETA @ TSE.NEXT-CHAIN-OFF + !
    _TSSE-CERT-U @ _TSSE-EMETA @ TSE.NEXT-CURRENT-CERT-U + !
    _TSSE-CERT-INDEX @ _TSSE-EMETA @ TSE.NEXT-CERT-INDEX + ! ;

: _TSSE-PUBLISH-READY  ( kind record-u plaintext-u seq -- )
    _TSSE-SEQ ! _TSSE-OUT-U ! _TSSE-REC-U !
    _TSSE-EMETA @ TSE.PENDING-KIND + !
    _TSSE-REC-U @ _TSSE-EMETA @ TSE.PENDING-LEN + !
    _TSSE-OUT-U @ _TSSE-EMETA @ TSE.PENDING-PLAIN-LEN + !
    _TSSE-SEQ @ _TSSE-EMETA @ TSE.PENDING-SEQ + !
    _TSSE-SEND-XT @ _TSSE-EMETA @ TSE.SEND-XT + !
    0 _TSSE-EMETA @ TSE.RESULT + !
    0 _TSSE-EMETA @ TSE.THROW + !
    TLS-SERVER-PENDING-READY _TSSE-EMETA @ TSE.PENDING-STATE + ! ;

: _TSSE-STAGE-SERVER-HELLO  ( -- ior )
    _TSSE-CTX @ _TSSE-PENDING-WIPE
    _TSSE-META @ TSM.SH-LEN + @ DUP _TSSE-U !
    DUP 90 < SWAP TLS-SERVER-SH-MAX > OR IF TLS-E-STATE EXIT THEN
    _TSSE-U @ 5 + DUP TLS-SERVER-PENDING-CAPACITY > IF
        DROP TLS-E-STATE EXIT
    THEN _TSSE-REC-U !
    _TSSE-U @ _TSSE-CTX @ TLS-RXW.SERVER-PENDING
    _TSSE-PLAINTEXT-HEADER!
    _TSSE-CTX @ TLS-RXW.SERVER-LEDGER TSL.SH +
    _TSSE-CTX @ TLS-RXW.SERVER-PENDING 5 + _TSSE-U @ MOVE
    TLS-SERVER-EMIT-PHASE-EE _TSSE-PHASE !
    0 _TSSE-OFF ! 0 _TSSE-CHAIN-OFF !
    0 _TSSE-CERT-U ! 0 _TSSE-CERT-INDEX !
    _TSSE-NEXT-CURSOR!
    TLS-SERVER-PENDING-PLAINTEXT _TSSE-REC-U @ _TSSE-U @ 0
    _TSSE-PUBLISH-READY
    TLS-E-OK ;

: _TSSE-COPY-SLICE  ( src total-u -- ior )
    _TSSE-U ! _TSSE-SRC !
    _TSSE-OFF @ DUP 0< OVER _TSSE-U @ > OR IF
        DROP TLS-E-STATE EXIT
    THEN DROP
    _TSSE-U @ _TSSE-OFF @ - _TSSE-LEFT @ MIN _TSSE-U !
    _TSSE-SRC @ _TSSE-OFF @ +
    TLS-INNER-BUF _TSSE-OUT-U @ + _TSSE-U @ MOVE
    _TSSE-U @ _TSSE-OFF +!
    _TSSE-U @ _TSSE-OUT-U +!
    _TSSE-U @ NEGATE _TSSE-LEFT +!
    TLS-E-OK ;

: _TSSE-LOAD-CERTIFICATE  ( -- ior )
    _TSSE-CHAIN-OFF @ DUP 0<
    OVER _TSSE-META @ TSM.CHAIN-U + @ >= OR IF
        DROP TLS-E-STATE EXIT
    THEN DROP
    _TSSE-CERT-INDEX @ DUP 0<
    OVER _TSSE-META @ TSM.CERT-COUNT + @ >= OR IF
        DROP TLS-E-STATE EXIT
    THEN DROP
    _TSSE-META @ TSM.CHAIN-A + @ _TSSE-CHAIN-OFF @ + DUP _TSSE-SRC !
    _TSSE-META @ TSM.CHAIN-A + @ _TSSE-META @ TSM.CHAIN-U + @ +
    DER-READ IF TLS-E-STATE EXIT THEN
    _DB-TAG @ 48 <> IF TLS-E-STATE EXIT THEN
    _DB-NEXT @ _TSSE-SRC @ - DUP
    1 < OVER 0xFFFFFF > OR IF DROP TLS-E-STATE EXIT THEN
    _TSSE-CERT-U !
    TLS-SERVER-EMIT-PHASE-CERT-ENTRY-HEADER _TSSE-PHASE !
    0 _TSSE-OFF !
    TLS-E-OK ;

: _TSSE-FILL-EE  ( -- ior )
    _TSSE-CTX @ TLS-RXW.SERVER-LEDGER TSL.EE +
    _TSSE-META @ TSM.EE-LEN + @ DUP
    6 < OVER TLS-SERVER-EE-MAX > OR IF
        2DROP TLS-E-STATE EXIT
    THEN
    _TSSE-COPY-SLICE DUP IF EXIT THEN DROP
    _TSSE-OFF @ _TSSE-META @ TSM.EE-LEN + @ = IF
        TLS-SERVER-EMIT-PHASE-CERT-HEADER _TSSE-PHASE !
        0 _TSSE-OFF ! -1 _TSSE-STOP !
    THEN
    TLS-E-OK ;

: _TSSE-FILL-CERTIFICATE-HEADER  ( -- ior )
    _TSSE-META @ TSM.WIRE-LIST-U + @ DUP
    1 < OVER TLS-CREDENTIAL-WIRE-LIST-MAX > OR IF
        DROP TLS-E-STATE EXIT
    THEN
    _TSFT-CERT-HEADER _TLS-SERVER-CERTIFICATE-HEADER!
    _TSFT-CERT-HEADER 8 _TSSE-COPY-SLICE DUP IF EXIT THEN DROP
    _TSSE-OFF @ 8 = IF _TSSE-LOAD-CERTIFICATE EXIT THEN
    TLS-E-OK ;

: _TSSE-FILL-CERTIFICATE-ENTRY-HEADER  ( -- ior )
    _TSSE-CERT-U @ DUP 1 < IF DROP TLS-E-STATE EXIT THEN
    _TSFT-ENTRY-HEADER _TLS-SERVER-CERTIFICATE-ENTRY-HEADER!
    _TSFT-ENTRY-HEADER 3 _TSSE-COPY-SLICE DUP IF EXIT THEN DROP
    _TSSE-OFF @ 3 = IF
        TLS-SERVER-EMIT-PHASE-CERT-DER _TSSE-PHASE !
        0 _TSSE-OFF !
    THEN
    TLS-E-OK ;

: _TSSE-FILL-CERTIFICATE-DER  ( -- ior )
    _TSSE-META @ TSM.CHAIN-A + @ _TSSE-CHAIN-OFF @ +
    _TSSE-CERT-U @ _TSSE-COPY-SLICE DUP IF EXIT THEN DROP
    _TSSE-OFF @ _TSSE-CERT-U @ = IF
        _TSSE-CERT-U @ _TSSE-CHAIN-OFF +!
        TLS-SERVER-EMIT-PHASE-CERT-ENTRY-EXT _TSSE-PHASE !
        0 _TSSE-OFF !
    THEN
    TLS-E-OK ;

: _TSSE-FILL-CERTIFICATE-ENTRY-EXT  ( -- ior )
    _TSFT-ENTRY-EXTENSIONS 2 0 FILL
    _TSFT-ENTRY-EXTENSIONS 2 _TSSE-COPY-SLICE DUP IF EXIT THEN DROP
    _TSSE-OFF @ 2 = IF
        1 _TSSE-CERT-INDEX +! 0 _TSSE-CERT-U ! 0 _TSSE-OFF !
        _TSSE-CHAIN-OFF @ _TSSE-META @ TSM.CHAIN-U + @ = IF
            _TSSE-CERT-INDEX @
            _TSSE-META @ TSM.CERT-COUNT + @ <> IF TLS-E-STATE EXIT THEN
            TLS-SERVER-EMIT-PHASE-CV-MESSAGE _TSSE-PHASE !
            -1 _TSSE-STOP !
        ELSE
            _TSSE-LOAD-CERTIFICATE DUP IF EXIT THEN DROP
        THEN
    THEN
    TLS-E-OK ;

: _TSSE-FILL-CV  ( -- ior )
    _TSSE-CTX @ TLS-RXW.SERVER-LEDGER TSL.CV +
    _TSSE-META @ TSM.CV-LEN + @ DUP
    8 < OVER TLS-SERVER-CV-MAX > OR IF
        2DROP TLS-E-STATE EXIT
    THEN
    _TSSE-COPY-SLICE DUP IF EXIT THEN DROP
    _TSSE-OFF @ _TSSE-META @ TSM.CV-LEN + @ = IF
        TLS-SERVER-EMIT-PHASE-FIN-MESSAGE _TSSE-PHASE !
        0 _TSSE-OFF ! -1 _TSSE-STOP !
    THEN
    TLS-E-OK ;

: _TSSE-FILL-FINISHED  ( -- ior )
    _TSSE-CTX @ TLS-RXW.SERVER-LEDGER TSL.FIN +
    _TSSE-META @ TSM.FIN-LEN + @ DUP
    36 <> IF 2DROP TLS-E-STATE EXIT THEN
    _TSSE-COPY-SLICE DUP IF EXIT THEN DROP
    _TSSE-OFF @ _TSSE-META @ TSM.FIN-LEN + @ = IF
        TLS-SERVER-EMIT-PHASE-APP-CUTOVER _TSSE-PHASE !
        0 _TSSE-OFF ! -1 _TSSE-STOP !
    THEN
    TLS-E-OK ;

: _TSSE-FILL-PROTECTED  ( -- ior )
    TLS-SERVER-PROTECTED-PLAIN-MAX _TSSE-LEFT !
    0 _TSSE-OUT-U ! 0 _TSSE-STOP !
    BEGIN
        _TSSE-LEFT @ 0> _TSSE-STOP @ 0= AND
    WHILE
        _TSSE-PHASE @ CASE
            TLS-SERVER-EMIT-PHASE-EE OF _TSSE-FILL-EE ENDOF
            TLS-SERVER-EMIT-PHASE-CERT-HEADER OF
                _TSSE-FILL-CERTIFICATE-HEADER ENDOF
            TLS-SERVER-EMIT-PHASE-CERT-ENTRY-HEADER OF
                _TSSE-FILL-CERTIFICATE-ENTRY-HEADER ENDOF
            TLS-SERVER-EMIT-PHASE-CERT-DER OF
                _TSSE-FILL-CERTIFICATE-DER ENDOF
            TLS-SERVER-EMIT-PHASE-CERT-ENTRY-EXT OF
                _TSSE-FILL-CERTIFICATE-ENTRY-EXT ENDOF
            TLS-SERVER-EMIT-PHASE-CV-MESSAGE OF _TSSE-FILL-CV ENDOF
            TLS-SERVER-EMIT-PHASE-FIN-MESSAGE OF
                _TSSE-FILL-FINISHED ENDOF
            TLS-E-STATE SWAP
        ENDCASE
        DUP IF EXIT THEN DROP
    REPEAT
    _TSSE-OUT-U @ 0> IF TLS-E-OK ELSE TLS-E-STATE THEN ;

: _TSSE-STAGE-PROTECTED  ( -- ior )
    _TSSE-CTX @ _TSSE-PENDING-WIPE
    _TSSE-CTX @ TLS-CTX.WR-SEQ @ DUP -1 = IF
        DROP TLS-E-RECORD EXIT
    THEN _TSSE-SEQ !
    _TSSE-FILL-PROTECTED DUP IF
        _TSSE-CTX @ TLS-CTX.WR-SEQ _TSSE-SEQ @ SWAP !
        EXIT
    THEN DROP
    _TSSE-NEXT-CURSOR!
    _TSSE-CTX @ TLS-CT-HANDSHAKE TLS-INNER-BUF _TSSE-OUT-U @
    _TSSE-CTX @ TLS-RXW.SERVER-PENDING (TLS-ENCRYPT-RECORD)
    _TSSE-REC-U !
    _TSSE-SEQ @ _TSSE-CTX @ TLS-CTX.WR-SEQ !
    _TSSE-REC-U @ _TSSE-OUT-U @ TLS-SERVER-PROTECTED-OVERHEAD + <>
    _TSSE-REC-U @ TLS-SERVER-PENDING-CAPACITY > OR IF
        TLS-E-HANDSHAKE-CRYPTO EXIT
    THEN
    TLS-SERVER-PENDING-PROTECTED _TSSE-REC-U @ _TSSE-OUT-U @
    _TSSE-SEQ @ _TSSE-PUBLISH-READY
    TLS-E-OK ;

: _TSSE-STAGE  ( ctx -- ior )
    _TSSE-LOAD
    _TSSE-PHASE @ TLS-SERVER-EMIT-PHASE-SH = IF
        _TSSE-STAGE-SERVER-HELLO
    ELSE
        _TSSE-STAGE-PROTECTED
    THEN
    DUP IF _TSSE-CTX @ _TSSE-PENDING-WIPE THEN
    >R _TSSE-RECORD-SCRATCH-WIPE R> ;

: _TSSE-COMMIT-CURSOR  ( ctx -- )
    DUP TLS-RXW.SERVER-META >R
    TLS-RXW.SERVER-EMIT-META DUP TSE.NEXT-PHASE + @
    OVER TSE.PHASE + !
    DUP TSE.NEXT-PHASE-OFF + @ R@ TSM.PHASE-OFF + !
    DUP TSE.NEXT-CHAIN-OFF + @ R@ TSM.CHAIN-OFF + !
    DUP TSE.NEXT-CURRENT-CERT-U + @ R@ TSM.CURRENT-CERT-U + !
    TSE.NEXT-CERT-INDEX + @ R> TSM.CERT-INDEX + ! ;

: _TSSE-SEALED-ABORT-WITH  ( ctx abort-xt -- ior )
    >R
    DUP _TSSE-SEAL@ _TSSE-SEALED-GEN ! _TSSE-SEALED-TCB !
    _TSSE-SEALED-TCB @ _TSSE-SEALED-GEN @ OR 0= IF
        DROP R> DROP TLS-E-OK EXIT
    THEN
    _TSSE-SEALED-TCB @ 0= _TSSE-SEALED-GEN @ 0= OR IF
        DROP R> DROP TLS-E-TRANSPORT EXIT
    THEN
    _TSSE-SEALED-TCB @ _TSSE-SEALED-GEN @ ROT
    R> EXECUTE
    DUP 0= IF 2DROP TLS-E-OK EXIT THEN
    DUP TCP-ACCEPT-E-STALE = IF 2DROP TLS-E-OK EXIT THEN
    NIP ;

: _TSSE-SEALED-ABORT  ( ctx -- ior )
    ['] TCP-OWNER-ABORT-ACQUIRE _TSSE-SEALED-ABORT-WITH ;

: _TSSE-SEALED-ABORT-TRY  ( ctx -- ior )
    ['] TCP-OWNER-ABORT _TSSE-SEALED-ABORT-WITH ;

: _TSSE-TERMINAL  ( ctx ior -- progress ior )
    DUP 0= IF DROP TLS-E-TRANSPORT THEN _TSSE-IOR !
    _TSSE-CTX !
    _TSSE-IOR @ _TSSE-CTX @ TLS-CTX.ERROR !
    _TSSE-CTX @ _TSSE-SEALED-ABORT DUP IF
        DROP
        _TSSE-CTX @ _TSSE-DRIVER-CLEAR
        _TSSE-IOR @ >R _TSSE-RECORD-SCRATCH-WIPE
        TLS-SERVER-EMIT-NONE R> EXIT
    THEN DROP
    _TSSE-CTX @ _TSSE-DRIVER-CLEAR
    _TSSE-CTX @ _TLS-SERVER-EMIT-UNION-WIPE
    0 _TSSE-CTX @ TLS-CTX.TCB-GENERATION !
    0 _TSSE-CTX @ TLS-CTX.TCB !
    _TSSE-CTX @ _TLS-CONNECTION-REVOKE
    _TSSE-IOR @ >R _TSSE-RECORD-SCRATCH-WIPE
    TLS-SERVER-EMIT-NONE R> ;

: _TSSE-FINALIZE  ( ctx -- progress ior )
    DUP _TSSE-DRIVER-OURS? 0= IF DROP
        TLS-SERVER-EMIT-NONE TLS-E-BUSY EXIT
    THEN
    DUP _TSSE-CONTEXT-VALID? 0= IF TLS-E-TRANSPORT _TSSE-TERMINAL EXIT THEN
    DUP TLS-RXW.SERVER-EMIT-META DUP _TSSE-EMETA !
    TSE.PENDING-STATE + @ TLS-SERVER-PENDING-RESULT <> IF
        DROP TLS-SERVER-EMIT-NONE TLS-E-BUSY EXIT
    THEN
    DUP DUP TLS-RXW.SERVER-EMIT-META TSE.SEND-XT + @
    _TSSE-PENDING-VALID? 0= IF
        TLS-E-TRANSPORT _TSSE-TERMINAL EXIT
    THEN
    _TSSE-EMETA @ TSE.THROW + @ IF
        TLS-E-TRANSPORT _TSSE-TERMINAL EXIT
    THEN
    _TSSE-EMETA @ TSE.RESULT + @ DUP _TSSE-RESULT-BUSY = IF
        DROP
        DUP _TSSE-SEAL-BOUND? 0= IF
            TLS-E-TRANSPORT _TSSE-TERMINAL EXIT
        THEN
        TLS-SERVER-PENDING-READY _TSSE-EMETA @ TSE.PENDING-STATE + !
        0 _TSSE-EMETA @ TSE.RESULT + !
        DUP _TSSE-DRIVER-CLEAR DROP
        TLS-SERVER-EMIT-NONE TLS-E-BUSY EXIT
    THEN DROP
    _TSSE-EMETA @ TSE.RESULT + @ DUP 0= IF
        DROP
        TLS-SERVER-PENDING-READY _TSSE-EMETA @ TSE.PENDING-STATE + !
        0 _TSSE-EMETA @ TSE.RESULT + !
        DUP _TSSE-DRIVER-CLEAR DROP
        TLS-SERVER-EMIT-NONE TLS-E-WOULD-BLOCK EXIT
    THEN
    _TSSE-EMETA @ TSE.PENDING-LEN + @ <> IF
        TLS-E-TRANSPORT _TSSE-TERMINAL EXIT
    THEN
    _TSSE-EMETA @ TSE.PENDING-KIND + @
    TLS-SERVER-PENDING-PROTECTED = IF
        DUP TLS-CTX.WR-SEQ @ _TSSE-EMETA @ TSE.PENDING-SEQ + @ <> IF
            TLS-E-TRANSPORT _TSSE-TERMINAL EXIT
        THEN
        _TSSE-EMETA @ TSE.PENDING-SEQ + @ 1+
        OVER TLS-CTX.WR-SEQ !
    THEN
    DUP _TSSE-COMMIT-CURSOR
    DUP _TSSE-PENDING-WIPE
    DUP TLS-RXW.SERVER-EMIT-META TSE.PHASE + @
    TLS-SERVER-EMIT-PHASE-APP-CUTOVER = IF
        DUP (TLS-KS-APPLICATION-WRITE) DUP IF
            _TSSE-TERMINAL EXIT
        THEN DROP
        TLSH-CLIENT-FINISHED-PENDING OVER TLS-CTX.HS-STATE !
        TLS-SERVER-EMIT-PHASE-FINISHED
        OVER TLS-RXW.SERVER-EMIT-META TSE.PHASE + !
        DUP _TSSE-DRIVER-CLEAR DROP
        TLS-SERVER-EMIT-COMPLETE TLS-E-OK EXIT
    THEN
    DUP _TSSE-DRIVER-CLEAR DROP
    TLS-SERVER-EMIT-RECORD TLS-E-OK ;

: _TSSE-PREPARE  ( ctx send-xt -- action progress ior )
    _TSSE-SEND-XT ! DUP _TSSE-CTX !
    DUP _TLS-PURE-CTX-MEMBER? 0= IF
        DROP 0 TLS-SERVER-EMIT-NONE TLS-E-STATE EXIT
    THEN
    DUP TLS-RXW.SERVER-EMIT-META DUP _TSSE-EMETA !
    TSE.PENDING-STATE + @ TLS-SERVER-PENDING-RESULT = IF
        DUP TLS-RXW.SERVER-EMIT-META TSE.SEND-XT + @
        _TSSE-SEND-XT @ <> IF
            DROP 0 TLS-SERVER-EMIT-NONE TLS-E-STATE EXIT
        THEN
        DUP _TSSE-DRIVER-TAKEOVER
        _TSSE-FINALIZE >R >R 0 R> R> EXIT
    THEN
    DUP _TSSE-CONTEXT-VALID? 0= IF
        DROP 0 TLS-SERVER-EMIT-NONE TLS-E-STATE EXIT
    THEN
    DUP TLS-RXW.SERVER-EMIT-META DUP _TSSE-EMETA !
    TSE.PHASE + @ TLS-SERVER-EMIT-PHASE-FINISHED = IF
        DROP 0 TLS-SERVER-EMIT-COMPLETE TLS-E-OK EXIT
    THEN
    _TSSE-EMETA @ TSE.PENDING-STATE + @
    DUP TLS-SERVER-PENDING-EMPTY = IF
        DROP
        DUP _TSSE-DRIVER-CLAIM DUP IF
            NIP 0 TLS-SERVER-EMIT-NONE ROT EXIT
        THEN DROP
        DUP _TSSE-STAGE DUP IF
            _TSSE-TERMINAL >R >R 0 R> R> EXIT
        THEN DROP
        DROP 1 TLS-SERVER-EMIT-NONE TLS-E-OK EXIT
    THEN
    DUP TLS-SERVER-PENDING-READY = IF
        DROP
        _TSSE-EMETA @ TSE.DRIVER-CLAIMED + @ IF
            DROP 0 TLS-SERVER-EMIT-NONE TLS-E-BUSY EXIT
        THEN
        DUP TLS-RXW.SERVER-EMIT-META TSE.SEND-XT + @
        _TSSE-SEND-XT @ <> IF
            DROP 0 TLS-SERVER-EMIT-NONE TLS-E-STATE EXIT
        THEN
        DUP _TSSE-SEND-XT @ _TSSE-PENDING-VALID? 0= IF
            DUP _TSSE-DRIVER-TAKEOVER
            TLS-E-TRANSPORT _TSSE-TERMINAL
            >R >R 0 R> R> EXIT
        THEN
        DUP _TSSE-DRIVER-CLAIM DUP IF
            NIP 0 TLS-SERVER-EMIT-NONE ROT EXIT
        THEN DROP
        DROP 1 TLS-SERVER-EMIT-NONE TLS-E-OK EXIT
    THEN
    DROP
    _TSSE-EMETA @ TSE.DRIVER-CLAIMED + @ IF
        DROP 0 TLS-SERVER-EMIT-NONE TLS-E-BUSY EXIT
    THEN
    DUP _TSSE-DRIVER-TAKEOVER
    TLS-E-TRANSPORT _TSSE-TERMINAL
    >R >R 0 R> R> ;

: _TSSE-OWNER-TO-ONE  ( -- )
    BEGIN
        TLS-OWNER-DEPTH @ 1 > _TLS-OWNER? AND
    WHILE
        TLS-OWNER-RELEASE
    REPEAT ;

: _TSSE-GUARD-CLEAR  ( -- )
    0 _TSSE-GUARD-CTX ! 0 _TSSE-GUARD-XT !
    0 _TSSE-GUARD-ACTION ! 0 _TSSE-GUARD-PROGRESS !
    0 _TSSE-GUARD-IOR ! ;

: _TSSE-TERMINAL-BODY  ( -- )
    _TSSE-GUARD-CTX @ _TSSE-GUARD-IOR @ _TSSE-TERMINAL
    _TSSE-GUARD-IOR ! _TSSE-GUARD-PROGRESS ! ;

: _TSSE-RECOVERY-FALLBACK  ( -- )
    _TSSE-GUARD-CTX @ DUP TLS-CTX-MEMBER? 0= IF DROP EXIT THEN
    DUP _TSSE-DRIVER-CLEAR
    \ Terminal cleanup itself threw, so the exact transport disposition is
    \ unknown.  Erase retained wire bytes and callback state, but preserve the
    \ emitter phase/seal plus the reciprocal TLS fields and credential pin.
    \ TLS-ABORT can then retry exact reclaim; wiping the union here would lose
    \ the only sealed incarnation token while a child may still be attached.
    DUP _TSSE-PENDING-WIPE
    _TSSE-GUARD-IOR @ OVER TLS-CTX.ERROR !
    0 OVER TLS-CTX.PEER-AUTH !
    DUP TLS-EXPORTER-WIPE
    DUP TLS-RECORD-SECRETS-WIPE
    DUP TLS-HANDSHAKE-SECRETS-WIPE
    DUP TLS-CTX.TRANSCRIPT 32 0 FILL
    TLSS-CLOSING SWAP TLS-CTX.STATE !
    TLS-PLAIN-WIPE _TSSE-RECORD-SCRATCH-WIPE ;

: _TSSE-RECOVER  ( ior -- )
    DUP 0= IF DROP TLS-E-HANDSHAKE-CRYPTO THEN _TSSE-GUARD-IOR !
    _TSSE-OWNER-TO-ONE
    ['] _TSSE-TERMINAL-BODY CATCH ?DUP IF
        DROP _TSSE-OWNER-TO-ONE
        _TSSE-RECOVERY-FALLBACK
        TLS-SERVER-EMIT-NONE _TSSE-GUARD-PROGRESS !
    THEN ;

: _TSSE-PREPARE-BODY  ( -- )
    _TSSE-GUARD-CTX @ _TSSE-GUARD-XT @ _TSSE-PREPARE
    _TSSE-GUARD-IOR ! _TSSE-GUARD-PROGRESS !
    _TSSE-GUARD-ACTION ! ;

: _TSSE-PREPARE-GUARD  ( ctx send-xt -- action progress ior )
    _TSSE-GUARD-XT ! _TSSE-GUARD-CTX !
    ['] _TSSE-PREPARE-BODY CATCH ?DUP IF
        DROP TLS-E-HANDSHAKE-CRYPTO _TSSE-RECOVER
        0 _TSSE-GUARD-ACTION !
    THEN
    _TSSE-GUARD-ACTION @ _TSSE-GUARD-PROGRESS @ _TSSE-GUARD-IOR @
    >R >R >R _TSSE-GUARD-CLEAR R> R> R> ;

: _TSSE-FINALIZE-BODY  ( -- )
    _TSSE-GUARD-CTX @ _TSSE-FINALIZE
    _TSSE-GUARD-IOR ! _TSSE-GUARD-PROGRESS ! ;

: _TSSE-FINALIZE-GUARD  ( ctx -- progress ior )
    _TSSE-GUARD-CTX !
    ['] _TSSE-FINALIZE-BODY CATCH ?DUP IF
        DROP TLS-E-HANDSHAKE-CRYPTO _TSSE-RECOVER
    THEN
    _TSSE-GUARD-PROGRESS @ _TSSE-GUARD-IOR @
    >R >R _TSSE-GUARD-CLEAR R> R> ;

: _TSSE-CALL  ( ctx send-xt -- ctx actual )
    SWAP DUP DUP TLS-RXW.SERVER-PENDING
    OVER TLS-RXW.SERVER-EMIT-META TSE.PENDING-LEN + @
    4 ROLL EXECUTE ;

: _TSSE-PUBLISH-RESULT  ( ctx actual -- ctx )
    OVER TLS-RXW.SERVER-EMIT-META TSE.RESULT + !
    0 OVER TLS-RXW.SERVER-EMIT-META TSE.THROW + !
    TLS-SERVER-PENDING-RESULT
    OVER TLS-RXW.SERVER-EMIT-META TSE.PENDING-STATE + ! ;

: _TSSE-PUBLISH-THROW  ( ctx send-xt throw -- ctx )
    >R DROP
    0 OVER TLS-RXW.SERVER-EMIT-META TSE.RESULT + !
    R> OVER TLS-RXW.SERVER-EMIT-META TSE.THROW + !
    TLS-SERVER-PENDING-RESULT
    OVER TLS-RXW.SERVER-EMIT-META TSE.PENDING-STATE + ! ;

: _TSSE-PUBLISH-OWNER-VIOLATION  ( ctx -- ctx )
    0 OVER TLS-RXW.SERVER-EMIT-META TSE.RESULT + !
    -1 OVER TLS-RXW.SERVER-EMIT-META TSE.THROW + ! ;

\ Publish the terminal callback result before releasing ownership leaked by
\ the callback.  Otherwise a waiting driver could commit the original result
\ between the final release and this caller's violation publication.
: _TSSE-CONTAIN-CALLBACK-OWNER  ( ctx -- ctx )
    TLS-OWNER-DEPTH @ 0> IF
        _TLS-OWNER? IF
            _TSSE-PUBLISH-OWNER-VIOLATION
            BEGIN TLS-OWNER-DEPTH @ WHILE TLS-OWNER-RELEASE REPEAT
        THEN
    THEN
    ;

: _TSSE-STEP-OWNED  ( ctx send-xt -- progress ior )
    2DUP _TSSE-PREPARE-GUARD
    >R >R
    IF
        R> DROP R> DROP
        _TSSE-RECORD-SCRATCH-WIPE
        TLS-OWNER-RELEASE
        ['] _TSSE-CALL CATCH
        DUP IF _TSSE-PUBLISH-THROW ELSE DROP _TSSE-PUBLISH-RESULT THEN
        _TSSE-CONTAIN-CALLBACK-OWNER
        TLS-OWNER-TRY DUP IF
            NIP TLS-SERVER-EMIT-NONE SWAP EXIT
        THEN DROP
        _TSSE-FINALIZE-GUARD
        >R >R TLS-OWNER-RELEASE R> R> EXIT
    THEN
    2DROP R> R>
    >R >R TLS-OWNER-RELEASE R> R> ;

: TLS-SERVER-FLIGHT-STEP-WITH  ( ctx send-xt -- progress ior )
    DUP 0= IF
        2DROP TLS-SERVER-EMIT-NONE TLS-E-STATE EXIT
    THEN
    OVER _TLS-PURE-CTX-MEMBER? 0= IF
        2DROP TLS-SERVER-EMIT-NONE TLS-E-STATE EXIT
    THEN
    TLS-OWNER-DEPTH @ IF
        2DROP TLS-SERVER-EMIT-NONE TLS-E-BUSY EXIT
    THEN
    TLS-OWNER-TRY IF
        2DROP TLS-SERVER-EMIT-NONE TLS-E-BUSY EXIT
    THEN
    OVER _TSSE-SEAL-ZERO? 0= IF
        2DROP TLS-OWNER-RELEASE
        TLS-SERVER-EMIT-NONE TLS-E-STATE EXIT
    THEN
    _TSSE-STEP-OWNED ;

: _TLS-SERVER-SEALED-TCP-SEND  ( ctx record-a record-u -- actual )
    >R >R
    DUP _TSSE-SEAL@ 2 PICK R> R> TCP-OWNER-SEND-EXACT
    DUP 0= IF DROP NIP EXIT THEN
    TCP-ACCEPT-E-BUSY = IF
        2DROP _TSSE-RESULT-BUSY
    ELSE
        2DROP -1
    THEN ;

: TLS-SERVER-FLIGHT-STEP  ( ctx ctx-generation -- progress ior )
    OVER _TLS-PURE-CTX-MEMBER? 0= IF
        2DROP TLS-SERVER-EMIT-NONE TLS-E-STATE EXIT
    THEN
    NET-TX-OWNER-DEPTH @ 0> _NET-TX-OWNER? AND IF
        2DROP TLS-SERVER-EMIT-NONE TLS-E-BUSY EXIT
    THEN
    TLS-OWNER-DEPTH @ IF
        2DROP TLS-SERVER-EMIT-NONE TLS-E-BUSY EXIT
    THEN
    TLS-OWNER-TRY IF
        2DROP TLS-SERVER-EMIT-NONE TLS-E-BUSY EXIT
    THEN
    DUP 0= 2 PICK TLS-CTX.GENERATION @ 2 PICK <> OR
    2 PICK TLS-CTX-CLAIMED? 0= OR IF
        2DROP TLS-OWNER-RELEASE
        TLS-SERVER-EMIT-NONE TLS-E-STATE EXIT
    THEN
    OVER _TSSE-SEAL-BOUND? 0= IF
        2DROP TLS-OWNER-RELEASE
        TLS-SERVER-EMIT-NONE TLS-E-STATE EXIT
    THEN
    DROP ['] _TLS-SERVER-SEALED-TCP-SEND _TSSE-STEP-OWNED ;

\ =====================================================================
\  §16.10  TLS 1.3 Application Data (RFC 8446 §5.1)
\ =====================================================================
\
\  High-level words for sending/receiving application data over an
\  established TLS connection.  Uses the record layer from §16.8.
\
\  TLS-SEND-DATA  ( ctx addr len -- actual )
\  TLS-RECV-DATA  ( ctx addr maxlen -- actual | -1 )
\  TLS-SEND-ALERT ( ctx level desc -- )
\  TLS-CLOSE      ( ctx -- ior )

1600 XBUF TLS-SEND-REC
16896 XBUF TLS-RECV-REC

\ --- TLS-SEND-DATA ---
\ Encrypt plaintext as app_data record and send via TCP.
VARIABLE _TSD-CTX
VARIABLE _TSD-SRC
VARIABLE _TSD-LEN
VARIABLE _TSD-TCB

\ This side's KeyUpdate, update_not_requested, as one handshake record
\ under the current write keys.  Once TCP has taken the whole record the
\ write keys move to the next generation; a failed move ends the
\ connection, since the peer reads every later record under the next
\ keys.  A record TCP refuses keeps the debt for the next send.
CREATE TLS-KEY-UPDATE-MSG  24 C, 0 C, 0 C, 1 C, 0 C,

: _TLS-SEND-KEY-UPDATE  ( ctx -- )
    DUP TLS-CT-HANDSHAKE TLS-KEY-UPDATE-MSG 5 TLS-SEND-REC (TLS-ENCRYPT-RECORD)
    DUP 0= IF 2DROP EXIT THEN
    OVER TLS-SEND-REC ROT _TLS-OWNER-SEND-EXACT     ( ctx actual ior )
    SWAP 0> 0= OR IF -1 SWAP TLS-CTX.WR-SEQ +! EXIT THEN
    0 OVER TLS-CTX.KEY-UPDATE-OWED C!
    DUP _TLS-KEY-UPDATE-WRITE IF
        TLS-E-RECORD OVER TLS-CTX.ERROR !
        _TLS-CONNECTION-REVOKE EXIT
    THEN DROP ;

: (TLS-SEND-DATA) ( ctx addr len -- actual )
    _TSD-LEN !  _TSD-SRC !  _TSD-CTX !
    _TSD-CTX @ TLS-CTX-MEMBER? 0= IF 0 EXIT THEN
    _TSD-CTX @ TLS-CTX-CLAIMED? 0= IF 0 EXIT THEN
    _TSD-LEN @ 0> 0= IF 0 EXIT THEN
    _TSD-CTX @ _TLS-SERVER-PROTOCOL-OWNED? IF 0 EXIT THEN
    _TSD-CTX @ _TLS-TRANSPORT-FAILED? IF 0 EXIT THEN
    _TSD-CTX @ TLS-CTX.STATE @ TLSS-ESTABLISHED <> IF 0 EXIT THEN
    _TSD-CTX @ TLS-CTX.PEER-AUTH @ 1 <> IF 0 EXIT THEN
    \ The TCP implementation owns one retransmit buffer.  Do not encrypt or
    \ overwrite it until the preceding record (including client Finished) is
    \ acknowledged; cooperative callers interpret zero as backpressure.
    _TSD-CTX @ _TLS-OWNER-SEND-READY?
    DUP IF 2DROP 0 EXIT THEN DROP 0= IF 0 EXIT THEN
    \ A KeyUpdate the peer asked for goes ahead of the next application
    \ data (RFC 8446 4.6.3); the data then waits for TCP to take it.
    _TSD-CTX @ TLS-CTX.KEY-UPDATE-OWED C@ IF
        _TSD-CTX @ _TLS-SEND-KEY-UPDATE 0 EXIT
    THEN
    _TSD-LEN @ 1400 MIN _TSD-LEN !
    \ Encrypt
    _TSD-CTX @  TLS-CT-APP-DATA  _TSD-SRC @  _TSD-LEN @
    TLS-SEND-REC  (TLS-ENCRYPT-RECORD)
    DUP 0= IF DROP 0 EXIT THEN
    \ Send via TCP
    _TSD-CTX @ TLS-SEND-REC ROT _TLS-OWNER-SEND-EXACT
    DUP IF
        2DROP -1 _TSD-CTX @ TLS-CTX.WR-SEQ +! 0 EXIT
    THEN DROP
    DUP 0> IF
        DROP _TSD-LEN @
    ELSE
        \ No record was accepted by TCP, so retry must reuse this nonce.
        DROP -1 _TSD-CTX @ TLS-CTX.WR-SEQ +! 0
    THEN
;

: TLS-SEND-DATA ( ctx addr len -- actual )
    TLS-OWNER-TRY IF 2DROP DROP 0 EXIT THEN
    2 PICK TLS-CTX-RAW-CALL? 0= IF
        2DROP DROP TLS-OWNER-RELEASE 0 EXIT
    THEN
    (TLS-SEND-DATA) >R TLS-OWNER-RELEASE R> ;

\ -- TLS record reassembly --
\   Real servers send multiple TLS records in one TCP segment
\   (e.g. ServerHello + CCS + encrypted HS in one burst).
\   We must split the byte stream into individual records using
\   the 5-byte TLS record header (type[1] version[2] length[2]).

VARIABLE TLS-RBUF-LEN   \ bytes accumulated in TLS-RECV-REC
VARIABLE TLS-RBUF-ERROR \ sticky malformed-record indication

: TLS-RBUF-RESET ( -- )
    TLS-RECV-REC TLS-RX-RECORD-CAPACITY 0 FILL
    0 TLS-RBUF-LEN ! 0 TLS-RBUF-ERROR ! ;

: TLS-RECORD-HEADER? ( rec -- flag )
    DUP 1+ C@ 3 = SWAP 2 + C@ 3 = AND ;

VARIABLE _TRSV-REC
VARIABLE _TRSV-RLEN

: TLS-RECORD-SIZE? ( rec rlen -- flag )
    _TRSV-RLEN ! _TRSV-REC !
    _TRSV-RLEN @ 5 < IF 0 EXIT THEN
    _TRSV-REC @ C@ TLS-CT-APP-DATA = IF
        _TRSV-RLEN @ 16645 <=
    ELSE
        _TRSV-RLEN @ 16389 <=
    THEN ;

VARIABLE _TCCS-REC
VARIABLE _TCCS-RLEN

: TLS-COMPAT-CCS? ( rec rlen -- flag )
    _TCCS-RLEN ! _TCCS-REC !
    _TCCS-RLEN @ 6 <> IF 0 EXIT THEN
    _TCCS-REC @ C@ TLS-CT-CCS =
    _TCCS-REC @ TLS-RECORD-HEADER? AND
    _TCCS-REC @ 3 + _BE16@ 1 = AND
    _TCCS-REC @ 5 + C@ 1 = AND ;

\ TLS-RBUF-FILL ( tcb need -- flag )
\   Ensure TLS-RECV-REC has at least 'need' bytes.
\   Returns -1 on success, 0 on timeout.
: TLS-RBUF-FILL ( tcb need -- flag )
    2000 0 DO
        TLS-RBUF-LEN @ OVER >= IF 2DROP -1 UNLOOP EXIT THEN
        OVER                                  \ tcb
        TLS-RECV-REC TLS-RBUF-LEN @ +        \ dst = buf + got
        2 PICK TLS-RBUF-LEN @ -               \ read only current record bytes
        TCP-RECV
        DUP 0> IF
            TLS-RBUF-LEN +!
            TLS-RBUF-LEN @ OVER >= IF 2DROP -1 UNLOOP EXIT THEN
        ELSE
            DROP
        THEN
        TCP-POLL NET-IDLE
    LOOP
    2DROP 0 ;

\ TLS-RBUF-CONSUME ( n -- )
\   Remove the first n bytes, shift remainder to front.
VARIABLE _TRBC-USED
VARIABLE _TRBC-LEFT

: TLS-RBUF-CONSUME ( n -- )
    _TRBC-USED !
    TLS-RBUF-LEN @ _TRBC-USED @ - 0 MAX _TRBC-LEFT !
    _TRBC-LEFT @ IF
        TLS-RECV-REC _TRBC-USED @ + TLS-RECV-REC _TRBC-LEFT @ CMOVE
    THEN
    TLS-RECV-REC _TRBC-LEFT @ +
    TLS-RX-RECORD-CAPACITY _TRBC-LEFT @ - 0 FILL
    _TRBC-LEFT @ TLS-RBUF-LEN ! ;

\ _TLS-RBUF-RECORD-TOTAL ( -- total | 0 )
\   The whole length (5 + body_len) of the record whose header heads
\   TLS-RECV-REC, or 0 after marking TLS-RBUF-ERROR when that header is no
\   TLS record header or its length is out of bounds.
: _TLS-RBUF-RECORD-TOTAL  ( -- total | 0 )
    TLS-RECV-REC TLS-RECORD-HEADER? 0= IF -1 TLS-RBUF-ERROR ! 0 EXIT THEN
    TLS-RECV-REC 3 + C@ 8 LSHIFT  TLS-RECV-REC 4 + C@ OR  5 +
    TLS-RECV-REC OVER TLS-RECORD-SIZE? 0= IF
        DROP -1 TLS-RBUF-ERROR ! 0
    THEN ;

\ TLS-READ-RECORD ( tcb -- rlen | 0 )
\   Read exactly one complete TLS record into TLS-RECV-REC from a TCB no
\   one owns.  Returns total record length (5 + body_len) or 0 on failure.
: TLS-READ-RECORD ( tcb -- rlen | 0 )
    DUP 5 TLS-RBUF-FILL 0= IF DROP 0 EXIT THEN
    _TLS-RBUF-RECORD-TOTAL ?DUP 0= IF DROP 0 EXIT THEN
    SWAP OVER TLS-RBUF-FILL 0= IF DROP 0 EXIT THEN ;

\ _TLS-OWNER-RBUF-STEP ( ctx need -- filled? ior )
\   One receive toward NEED bytes in TLS-RECV-REC from the TCP stream the
\   context owns, through the exact-owner receive: it reads only the
\   current record's bytes.  IOR is nonzero when the context's ownership
\   refuses the receive.
: _TLS-OWNER-RBUF-STEP  ( ctx need -- filled? ior )
    TLS-RBUF-LEN @ OVER >= IF 2DROP -1 0 EXIT THEN
    OVER TLS-RECV-REC TLS-RBUF-LEN @ +
    2 PICK TLS-RBUF-LEN @ -
    _TLS-OWNER-RECV                         ( ctx need actual ior )
    ?DUP IF >R 2DROP DROP 0 R> EXIT THEN
    DUP 0> IF TLS-RBUF-LEN +! ELSE DROP THEN
    NIP TLS-RBUF-LEN @ SWAP >= 0 ;

\ TLS-OWNER-RBUF-FILL ( ctx need -- flag )
\   Ensure TLS-RECV-REC holds NEED bytes, polling the network between
\   receives.  Returns -1 on success, 0 on timeout or a refused receive.
: TLS-OWNER-RBUF-FILL  ( ctx need -- flag )
    2000 0 DO
        2DUP _TLS-OWNER-RBUF-STEP
        IF DROP 2DROP 0 UNLOOP EXIT THEN
        IF 2DROP -1 UNLOOP EXIT THEN
        TCP-POLL NET-IDLE
    LOOP
    2DROP 0 ;

: TLS-OWNER-READ-RECORD  ( ctx -- rlen | 0 )
    DUP 5 TLS-OWNER-RBUF-FILL 0= IF DROP 0 EXIT THEN
    _TLS-RBUF-RECORD-TOTAL ?DUP 0= IF DROP 0 EXIT THEN
    SWAP OVER TLS-OWNER-RBUF-FILL 0= IF DROP 0 EXIT THEN ;

\ --- Non-blocking owned reads, for a caller that polls ---
\ A transport that opens TLS a phase per poll owns its TCB from the
\ connect on, so it reads the handshake's records through the exact-owner
\ receive, one attempt per call.

\ TLS-OWNER-RBUF-FILL-NB ( ctx need -- flag )
\   One receive toward NEED bytes: true once TLS-RECV-REC holds them.  A
\   receive the context's ownership refuses marks TLS-RBUF-ERROR, so the
\   caller stops rather than waiting.  A busy network, or a stream with
\   nothing left to read, answers not yet and leaves the connection's
\   state to the caller's own checks.
: TLS-OWNER-RBUF-FILL-NB  ( ctx need -- flag )
    _TLS-OWNER-RBUF-STEP ?DUP IF
        TCP-ACCEPT-E-STALE = IF -1 TLS-RBUF-ERROR ! THEN
        DROP 0
    THEN ;

\ TLS-OWNER-READ-RECORD-NB ( ctx -- rlen | 0 )
\   One complete record in TLS-RECV-REC once its bytes have all arrived,
\   else 0: with TLS-RBUF-ERROR set when the record or the receive failed.
: TLS-OWNER-READ-RECORD-NB  ( ctx -- rlen | 0 )
    DUP 5 TLS-OWNER-RBUF-FILL-NB 0= IF DROP 0 EXIT THEN
    _TLS-RBUF-RECORD-TOTAL ?DUP 0= IF DROP 0 EXIT THEN
    SWAP OVER TLS-OWNER-RBUF-FILL-NB 0= IF DROP 0 EXIT THEN ;

\ -- Connection-owned nonblocking receive path --
\ The blocking compatibility handshake holds TLS owner lock 10 across its
\ complete use of TLS-RECV-REC.  Application receive does not, so partial
\ records must instead remain in the exact context that owns their TCP stream.
\ Read only the bytes needed for the current record.  This also prevents an
\ authenticated plaintext remainder from having to coexist with a prefetched
\ following record in the same context workspace.
VARIABLE _TARF-CTX
VARIABLE _TARF-NEED
VARIABLE _TARF-TCB

: TLS-APP-RBUF-FILL-NB  ( ctx need -- flag )
    _TARF-NEED ! _TARF-CTX !
    _TARF-CTX @ TLS-CTX.RX-REC-LEN @ _TARF-NEED @ >= IF -1 EXIT THEN
    _TARF-CTX @
    _TARF-CTX @ TLS-RXW.RECORD
    _TARF-CTX @ TLS-CTX.RX-REC-LEN @ +
    _TARF-NEED @ _TARF-CTX @ TLS-CTX.RX-REC-LEN @ -
    _TLS-OWNER-RECV
    DUP IF 2DROP 0 EXIT THEN DROP
    DUP 0> IF
        _TARF-CTX @ TLS-CTX.RX-REC-LEN +!
    ELSE
        DROP
    THEN
    _TARF-CTX @ TLS-CTX.RX-REC-LEN @ _TARF-NEED @ >= ;

VARIABLE _TARR-CTX
VARIABLE _TARR-TOTAL

: TLS-APP-READ-RECORD-NB  ( ctx -- rlen | 0 )
    _TARR-CTX !
    _TARR-CTX @ 5 TLS-APP-RBUF-FILL-NB 0= IF 0 EXIT THEN
    _TARR-CTX @ TLS-RXW.RECORD TLS-RECORD-HEADER? 0= IF
        -1 _TARR-CTX @ TLS-CTX.RX-REC-ERROR ! 0 EXIT
    THEN
    _TARR-CTX @ TLS-RXW.RECORD 3 + _BE16@ 5 + DUP _TARR-TOTAL !
    _TARR-CTX @ TLS-RXW.RECORD SWAP TLS-RECORD-SIZE? 0= IF
        -1 _TARR-CTX @ TLS-CTX.RX-REC-ERROR ! 0 EXIT
    THEN
    _TARR-CTX @ _TARR-TOTAL @ TLS-APP-RBUF-FILL-NB 0= IF 0 EXIT THEN
    _TARR-TOTAL @ ;

VARIABLE _TARC-CTX
VARIABLE _TARC-USED
VARIABLE _TARC-LEFT

: TLS-APP-RBUF-CONSUME  ( ctx used -- )
    _TARC-USED ! _TARC-CTX !
    _TARC-CTX @ TLS-CTX.RX-REC-LEN @ _TARC-USED @ -
    0 MAX _TARC-LEFT !
    _TARC-LEFT @ IF
        _TARC-CTX @ TLS-RXW.RECORD _TARC-USED @ +
        _TARC-CTX @ TLS-RXW.RECORD _TARC-LEFT @ CMOVE
    THEN
    _TARC-CTX @ TLS-RXW.RECORD _TARC-LEFT @ +
    TLS-RX-RECORD-CAPACITY _TARC-LEFT @ - 0 FILL
    _TARC-LEFT @ _TARC-CTX @ TLS-CTX.RX-REC-LEN ! ;

\ --- TLS-RECV-DATA ---
\ Receive TCP data, decrypt, and return plaintext.
\ Returns actual bytes received, or -1 on decryption error, or 0 if nothing.
VARIABLE _TRD-CTX
VARIABLE _TRD-DST
VARIABLE _TRD-MAXLEN
VARIABLE _TRD-RLEN
VARIABLE _TRD-COPY
VARIABLE _TRD-PLEN

: _TLS-RECV-INTERNAL-OVERLAP? ( addr len -- flag )
    DUP 0= IF 2DROP 0 EXIT THEN
    2DUP _TEX-INTERNAL-OVERLAP? IF 2DROP -1 EXIT THEN
    2DUP TLS-INNER-BUF /TLS-INNER-BUF _TLS-RANGES-OVERLAP? IF
        2DROP -1 EXIT
    THEN
    2DUP TLS-CIPHER-BUF 1520 _TLS-RANGES-OVERLAP? IF 2DROP -1 EXIT THEN
    2DUP TLS-PLAIN-BUF 16640 _TLS-RANGES-OVERLAP? IF 2DROP -1 EXIT THEN
    2DUP TLS-HS-TRANSCRIPT TLS-HS-TR-MAX _TLS-RANGES-OVERLAP? IF
        2DROP -1 EXIT
    THEN
    2DUP TLS-HS-RBUF TLS-HS-RBUF-MAX _TLS-RANGES-OVERLAP? IF
        2DROP -1 EXIT
    THEN
    2DUP TLS-CH-BUF TLS-CH-BUF-CAPACITY _TLS-RANGES-OVERLAP? IF
        2DROP -1 EXIT
    THEN
    2DUP TLS-SEND-REC 1600 _TLS-RANGES-OVERLAP? IF 2DROP -1 EXIT THEN
    TLS-RECV-REC TLS-RX-RECORD-CAPACITY _TLS-RANGES-OVERLAP? ;

\ =====================================================================
\  §16.9c  TLS 1.3 Server Client-Finished Ingress
\ =====================================================================
\
\ TLS-SERVER-CLIENT-FLIGHT-BEGIN ( ctx early-wire-budget -- ior )
\   Seal a caller/configuration-provided wire-byte budget for discarding
\   rejected 0-RTT records.  A zero budget is valid.  The budget is consulted
\   only when ClientHello actually offered early_data.
\ TLS-SERVER-CLIENT-FLIGHT-BEGIN-ATTACHED
\   ( ctx ctx-generation early-wire-budget -- ior )
\   Begin the same protocol state while retaining the exact accepted child
\   sealed by the completed server flight.
\
\ TLS-SERVER-CLIENT-FLIGHT-FEED
\   ( ctx bytes-a bytes-u -- consumed progress alert-desc ior )
\   Copy at most enough stream bytes to process one complete TLS record.  A
\   partial record is retained by the connection and reports WOULD-BLOCK.
\   Rejected early data is found by trial C-HS decryption as required by RFC
\   8446; failed records consume the sealed wire-byte budget without advancing
\   the C-HS sequence.  The first authenticated record closes that discard
\   window permanently.  Exact client Finished verification installs C-AP
\   read and returns TLS-SERVER-INGRESS-FINISHED.  Establishment remains the
\   existing explicit TLS-HANDSHAKE-PUBLISH boundary.  ALERT-DESC is a
\   terminal detail, not a claim of wire transmission.  PROGRESS explicitly
\   distinguishes SEND-FATAL, SEND-CLOSE, and a peer alert that needs no
\   response.  Terminal input retains only the S-AP write epoch for the later
\   authoritative transport adapter.
\
\ TLS-SERVER-CLIENT-FLIGHT-STEP ( ctx ctx-generation -- progress alert ior )
\   Read and process at most one record directly from that sealed child.
\   Header/body TCP segmentation remains visible as WOULD-BLOCK; a committed
\   record returns RECORD so an edge-triggered upper driver can step again.

VARIABLE _TSCFI-CTX
VARIABLE _TSCFI-CTX-GEN
VARIABLE _TSCFI-BUDGET

: _TSCFI-WIPE  ( -- )
    0 _TSCFI-CTX ! 0 _TSCFI-CTX-GEN ! 0 _TSCFI-BUDGET ! ;

: _TLS-SERVER-INGRESS-LANES-WIPE  ( ctx -- )
    DUP TLS-RXW.RECORD TLS-RX-RECORD-CAPACITY 0 FILL
    DUP TLS-RXW.RETAINED 36 0 FILL
    DUP TLS-CTX.RX-REC-LEN 0 SWAP !
    DUP TLS-CTX.RX-REC-ERROR 0 SWAP !
    DUP TLS-CTX.RX-HS-LEN 0 SWAP !
    TLS-CTX.RX-HS-ERROR 0 SWAP ! ;

: _TSCFI-PROTOCOL-READY?  ( ctx -- flag )
    DUP _TLS-PURE-CTX-MEMBER? 0= IF DROP 0 EXIT THEN
    DUP TLS-CTX.STATE @ TLSS-HANDSHAKE =
    OVER TLS-CTX.ROLE @ TLS-ROLE-SERVER = AND
    OVER TLS-CTX.HS-STATE @ TLSH-CLIENT-FINISHED-PENDING = AND
    OVER TLS-CTX.ERROR @ TLS-E-OK = AND
    OVER TLS-CTX.PEER-AUTH @ 0= AND
    OVER TLS-CTX.RD-SEQ @ 0= AND
    OVER _TLS-SERVER-PINNED? AND
    OVER TLS-RXW.SERVER-META TSM.FLIGHT-PHASE + @
    TLS-SERVER-FLIGHT-COMPLETE = AND
    OVER TLS-RXW.SERVER-META TSM.TRANSCRIPT-PHASE + @
    TLS-SERVER-TRANSCRIPT-SERVER-FINISHED = AND
    OVER TLS-RXW.SERVER-EMIT-META TSE.PHASE + @
    TLS-SERVER-EMIT-PHASE-FINISHED = AND
    OVER TLS-RXW.SERVER-INGRESS-META TSI.STATE + @
    TLS-SERVER-INGRESS-IDLE = AND
    OVER TLS-CTX.RX-REC-LEN @ 0= AND
    OVER TLS-CTX.RX-REC-ERROR @ 0= AND
    OVER TLS-CTX.RX-HS-LEN @ 0= AND
    SWAP TLS-CTX.RX-HS-ERROR @ 0= AND ;

: _TSCFI-UNATTACHED?  ( ctx -- flag )
    DUP _TSSE-SEAL-ZERO?
    OVER TLS-CTX.TCB @ 0= AND
    SWAP TLS-CTX.TCB-GENERATION @ 0= AND ;

: _TSCFI-CONTEXT-READY?  ( ctx -- flag )
    DUP _TSCFI-PROTOCOL-READY?
    SWAP _TSCFI-UNATTACHED? AND ;

: _TSCFI-ATTACHED-READY?  ( ctx -- flag )
    DUP _TSCFI-PROTOCOL-READY?
    SWAP _TSSE-SEAL-BOUND? AND ;

: _TSCFI-INITIALIZE  ( -- ior )
    _TSCFI-CTX @ _TLS-SERVER-INGRESS-LANES-WIPE
    _TSCFI-CTX @ TLS-RXW.SERVER-INGRESS-META
    /TLS-SERVER-INGRESS-META 0 FILL
    _TSCFI-BUDGET @ _TSCFI-CTX @ TLS-RXW.SERVER-INGRESS-META
    TSI.EARLY-BUDGET + !
    _TSCFI-CTX @ TLS-RXW.SERVER-META TSM.FLAGS + @
    TSMF-EARLY-DATA-OFFERED AND IF
        -1 _TSCFI-CTX @ TLS-RXW.SERVER-INGRESS-META TSI.EARLY-OPEN + !
    THEN
    TLS-SERVER-INGRESS-READY
    _TSCFI-CTX @ TLS-RXW.SERVER-INGRESS-META TSI.STATE + !
    TLS-E-OK ;

: (TLS-SERVER-CLIENT-FLIGHT-BEGIN)  ( ctx early-wire-budget -- ior )
    _TSCFI-BUDGET ! _TSCFI-CTX !
    _TSCFI-BUDGET @ 0< IF TLS-E-HANDSHAKE-PARAM EXIT THEN
    _TSCFI-CTX @ _TSCFI-CONTEXT-READY? 0= IF TLS-E-STATE EXIT THEN
    _TSCFI-INITIALIZE ;

: TLS-SERVER-CLIENT-FLIGHT-BEGIN  ( ctx early-wire-budget -- ior )
    OVER _TLS-PURE-CTX-MEMBER? 0= IF 2DROP TLS-E-STATE EXIT THEN
    DUP 0< IF 2DROP TLS-E-HANDSHAKE-PARAM EXIT THEN
    TLS-OWNER-TRY IF 2DROP TLS-E-BUSY EXIT THEN
    (TLS-SERVER-CLIENT-FLIGHT-BEGIN)
    >R _TSCFI-WIPE TLS-OWNER-RELEASE R> ;

\ Seal ingress to the exact accepted child already retained by the completed
\ server flight.  The separate entry keeps caller-fed protocol tests unable to
\ acquire transport authority merely by supplying a context address.
: TLS-SERVER-CLIENT-FLIGHT-BEGIN-ATTACHED
    ( ctx ctx-generation early-wire-budget -- ior )
    2 PICK _TLS-PURE-CTX-MEMBER? 0= IF
        2DROP DROP TLS-E-STATE EXIT
    THEN
    OVER 0= IF 2DROP DROP TLS-E-STATE EXIT THEN
    DUP 0< IF 2DROP DROP TLS-E-HANDSHAKE-PARAM EXIT THEN
    NET-TX-OWNER-DEPTH @ 0> _NET-TX-OWNER? AND IF
        2DROP DROP TLS-E-BUSY EXIT
    THEN
    TLS-OWNER-DEPTH @ IF 2DROP DROP TLS-E-BUSY EXIT THEN
    TLS-OWNER-TRY IF 2DROP DROP TLS-E-BUSY EXIT THEN
    _TSCFI-BUDGET ! _TSCFI-CTX-GEN ! _TSCFI-CTX !
    _TSCFI-CTX @ TLS-CTX.GENERATION @ _TSCFI-CTX-GEN @ <>
    _TSCFI-CTX @ TLS-CTX-CLAIMED? 0= OR IF
        TLS-E-STATE
    ELSE
        _TSCFI-CTX @ _TSCFI-ATTACHED-READY? 0= IF
            TLS-E-STATE
        ELSE
            _TSCFI-INITIALIZE
        THEN
    THEN
    >R _TSCFI-WIPE TLS-OWNER-RELEASE R> ;

VARIABLE _TSCF-CTX
VARIABLE _TSCF-ATTACHED
VARIABLE _TSCF-IN
VARIABLE _TSCF-IN-U
VARIABLE _TSCF-CONSUMED
VARIABLE _TSCF-PROGRESS
VARIABLE _TSCF-ALERT
VARIABLE _TSCF-IOR
VARIABLE _TSCF-NEED
VARIABLE _TSCF-TAKE
VARIABLE _TSCF-TOTAL
VARIABLE _TSCF-CTYPE
VARIABLE _TSCF-PLEN
VARIABLE _TSCF-META
VARIABLE _TSCF-OLD
VARIABLE _TSCF-SEQ
VARIABLE _TSCF-AUTH-FAILED
VARIABLE _TSCF-DECRYPT-IOR
VARIABLE _TSCFS-CTX-GEN
VARIABLE _TSCFS-LOWER-ACTIVE

\ All dictionary-resident scratch reachable from client-flight validation,
\ crypto, transcript replay, and credential release lies in this one named
\ half-open envelope.  XBUF and other dynamic ownership arenas are qualified
\ separately below.
HERE CONSTANT _TLS-INGRESS-STATIC-END

: _TSCF-RESULT  ( -- consumed progress alert ior )
    _TSCF-CONSUMED @ _TSCF-PROGRESS @ _TSCF-ALERT @ _TSCF-IOR @ ;

: _TSCF-CRYPTO-SCRATCH-WIPE  ( -- )
    TLS-PLAIN-WIPE
    TLS-INNER-BUF /TLS-INNER-BUF 0 FILL
    TLS-CIPHER-BUF 1520 0 FILL
    TLS-NONCE-BUF 12 0 FILL TLS-REC-HDR 5 0 FILL
    TLS-PAD-BUF 16 0 FILL AES-TAG-BUF 16 0 FILL
    AES-BLK-IN 16 0 FILL AES-BLK-OUT 16 0 FILL
    AES-AAD-PAD 16 0 FILL AES-PARTIAL-PAD 16 0 FILL
    0 _AEAD-AAD ! 0 _AEAD-AADLEN ! 0 _AEAD-REM !
    0 _TDR-CTX ! 0 _TDR-REC ! 0 _TDR-RLEN !
    0 _TDR-PLAIN ! 0 _TDR-CLEN !
    0 TLS-HANDSHAKE-SECRETS-WIPE
    _TLS-SERVER-TRANSCRIPT-STAGE-WIPE _TSFT-SCRATCH-WIPE
    \ The checked dispatcher and label builder already erase their complete
    \ scratch on every status/throw return.  Clear their pointer metadata
    \ directly here; calling _TEL-WIPE again would needlessly traverse the
    \ 514-byte label arena on every tiny partial stream feed.
    _TCD-WIPE
    0 _TEL-TLS-CTX ! 0 _TEL-SECRET ! 0 _TEL-LABEL ! 0 _TEL-LLEN !
    0 _TEL-CTXP ! 0 _TEL-CLEN ! 0 _TEL-OLEN ! 0 _TEL-OUT !
    0 _TVF-CTX ! 0 _TVF-SECRET ! 0 _TVF-HASH ! 0 _TVF-VERIFY !
    0 _TFM-CTX ! 0 _TFM-SECRET ! 0 _TFM-HASH ! 0 _TFM-OUT !
    0 _TDD-CTX ! 0 _TDD-SECRET ! 0 _TDD-OUT !
    0 _TDS-CTX ! 0 _TDS-SECRET ! 0 _TDS-LABEL !
    0 _TDS-LLEN ! 0 _TDS-HASH ! 0 _TDS-OUT !
    0 _TIS-CTX ! 0 _TIS-SECRET ! 0 _TKSA-CTX !
    0 _TRSV-REC ! 0 _TRSV-RLEN ! 0 _TCCS-REC ! 0 _TCCS-RLEN !
    0 _TRO-A ! 0 _TRO-A-U ! 0 _TRO-B ! 0 _TRO-B-U !
    \ Constant-time comparison, context membership, byte comparison, and
    \ credential unpinning all retain dictionary-resident operands.  None is
    \ part of the connection's durable state, so erase them before releasing
    \ the TLS owner on every partial, successful, and terminal return.
    0 _VERIFY-ACC !
    0 _XCB-A ! 0 _XCB-B ! 0 _XCB-U ! 0 _TCM-CTX !
    0 _TSPR-CTX ! 0 _TSPR-META ! 0 _TSPR-IOR !
    0 _TC-SLOT ! 0 _TC-GENERATION ! 0 _TC-H1 ! ;

: _TSCF-GUARD-META-WIPE  ( -- )
    0 _TSCF-IN ! 0 _TSCF-IN-U !
    0 _TSCF-NEED ! 0 _TSCF-TAKE ! 0 _TSCF-TOTAL !
    0 _TSCF-CTYPE ! 0 _TSCF-PLEN ! 0 _TSCF-META !
    0 _TSCF-OLD ! 0 _TSCF-SEQ !
    0 _TSCF-AUTH-FAILED ! 0 _TSCF-DECRYPT-IOR ! ;

: _TSCF-POINTERS-WIPE  ( -- )
    0 _TSCF-CTX ! 0 _TSCF-ATTACHED ! 0 _TSCF-IN ! 0 _TSCF-IN-U !
    0 _TSCF-CONSUMED ! 0 _TSCF-PROGRESS ! 0 _TSCF-ALERT !
    0 _TSCF-IOR ! 0 _TSCF-NEED ! 0 _TSCF-TAKE ! 0 _TSCF-TOTAL !
    0 _TSCF-CTYPE ! 0 _TSCF-PLEN ! 0 _TSCF-META !
    0 _TSCF-OLD ! 0 _TSCF-SEQ !
    0 _TSCF-AUTH-FAILED ! 0 _TSCF-DECRYPT-IOR ! ;

: _TSCF-RECORD-CLEAR  ( -- )
    _TSCF-CTX @ TLS-CTX.RX-REC-LEN @ DUP 0> IF
        _TSCF-CTX @ TLS-RXW.RECORD SWAP 0 FILL
    ELSE
        DROP
    THEN
    0 _TSCF-CTX @ TLS-CTX.RX-REC-LEN ! ;

: _TSCF-TERMINAL  ( terminal-progress detail ior -- )
    _TSCF-IOR ! _TSCF-ALERT ! _TSCF-PROGRESS !
    TLS-PLAIN-WIPE
    _TSCF-IOR @ _TSCF-CTX @ TLS-CTX.ERROR !
    0 _TSCF-CTX @ TLS-CTX.PEER-AUTH !
    _TSCF-CTX @ TLS-EXPORTER-WIPE
    _TSCF-CTX @ TLS-READ-SECRET-WIPE
    _TSCF-CTX @ TLS-TRAFFIC-SECRETS-WIPE
    _TSCF-CTX @ TLS-HANDSHAKE-SECRETS-WIPE
    _TSCF-CTX @ TLS-CTX.TRANSCRIPT 32 0 FILL
    _TSCF-CTX @ _TLS-SERVER-INGRESS-LANES-WIPE
    _TSCF-CTX @ _TLS-SERVER-PIN-RELEASE DUP IF
        \ Preserve the generational handle so close/abort can retry the
        \ release.  The peer disposition is no longer authoritative once
        \ local ownership cleanup has failed.
        DROP
        TLS-SERVER-INGRESS-SEND-FATAL _TSCF-PROGRESS !
        TLS-AD-INTERNAL-ERROR _TSCF-ALERT !
        TLS-E-HANDSHAKE-CRYPTO DUP _TSCF-IOR !
        _TSCF-CTX @ TLS-CTX.ERROR !
    ELSE
        DROP
    THEN
    TLSS-CLOSING _TSCF-CTX @ TLS-CTX.STATE !
    \ The disposition and retained write epoch are one terminal ownership unit.
    \ Publish its state last so neither repeated FEED nor the future adapter
    \ can observe a half-cleared fatal boundary.
    _TSCF-PROGRESS @ _TSCF-META @ TSI.TERMINAL-PROGRESS + !
    _TSCF-ALERT @ _TSCF-META @ TSI.TERMINAL-DESC + !
    _TSCF-IOR @ _TSCF-META @ TSI.TERMINAL-IOR + !
    TLS-SERVER-INGRESS-TERMINAL-PENDING _TSCF-META @ TSI.STATE + ! ;

: _TSCF-COPY-TO  ( need -- )
    _TSCF-NEED !
    _TSCF-NEED @ _TSCF-CTX @ TLS-CTX.RX-REC-LEN @ -
    _TSCF-IN-U @ _TSCF-CONSUMED @ - MIN
    0 MAX DUP _TSCF-TAKE !
    0= IF EXIT THEN
    _TSCF-IN @ _TSCF-CONSUMED @ +
    _TSCF-CTX @ TLS-RXW.RECORD
    _TSCF-CTX @ TLS-CTX.RX-REC-LEN @ +
    _TSCF-TAKE @ MOVE
    _TSCF-TAKE @ _TSCF-CONSUMED +!
    _TSCF-TAKE @ _TSCF-CTX @ TLS-CTX.RX-REC-LEN +! ;

: _TSCF-EARLY-DISCARD?  ( -- flag )
    _TSCF-META @ TSI.EARLY-OPEN + @ -1 <> IF 0 EXIT THEN
    _TSCF-META @ TSI.EARLY-BUDGET + @ DUP 0< IF DROP 0 EXIT THEN
    _TSCF-META @ TSI.EARLY-USED + @ DUP 0< IF 2DROP 0 EXIT THEN
    2DUP < IF 2DROP 0 EXIT THEN
    - _TSCF-TOTAL @ >= ;

: _TSCF-DISCARD-EARLY  ( -- )
    _TSCF-TOTAL @ _TSCF-META @ TSI.EARLY-USED + +!
    _TSCF-RECORD-CLEAR
    TLS-SERVER-INGRESS-RECORD _TSCF-PROGRESS !
    TLS-E-OK _TSCF-IOR ! ;

: _TSCF-FINISH-CLIENT  ( -- )
    _TSCF-CTX @ _TSCF-CTX @ TLS-CTX.C-HS-TRAFFIC
    _TSCF-CTX @ TLS-CTX.TRANSCRIPT
    _TSCF-CTX @ TLS-RXW.RETAINED 4 +
    (TLS-VERIFY-FINISHED-HASH-CHECKED) DUP IF
        2DROP TLS-SERVER-INGRESS-SEND-FATAL
        TLS-AD-INTERNAL-ERROR TLS-E-HANDSHAKE-CRYPTO
        _TSCF-TERMINAL EXIT
    THEN DROP IF
        TLS-SERVER-INGRESS-SEND-FATAL
        TLS-AD-DECRYPT-ERROR TLS-E-PEER-FINISHED
        _TSCF-TERMINAL EXIT
    THEN
    _TSCF-CTX @ _TSCF-CTX @ TLS-RXW.RETAINED 36
    (_TLS-SERVER-TRANSCRIPT-THROUGH-CLIENT-FINISHED-HASH)
    DUP IF
        DROP TLS-SERVER-INGRESS-SEND-FATAL
        TLS-AD-INTERNAL-ERROR TLS-E-HANDSHAKE-CRYPTO
        _TSCF-TERMINAL EXIT
    THEN DROP
    _TSCF-CTX @ (TLS-KS-SERVER-READ-APPLICATION) DUP IF
        DROP TLS-SERVER-INGRESS-SEND-FATAL
        TLS-AD-INTERNAL-ERROR TLS-E-HANDSHAKE-CRYPTO
        _TSCF-TERMINAL EXIT
    THEN DROP
    _TLS-SERVER-TRANSCRIPT-STAGE _TSCF-CTX @ TLS-CTX.TRANSCRIPT 32 MOVE
    _TSCF-CTX @ TLS-RXW.RETAINED 36 0 FILL
    0 _TSCF-CTX @ TLS-CTX.RX-HS-LEN !
    0 _TSCF-META @ TSI.EARLY-OPEN + !
    TLS-SERVER-INGRESS-COMPLETE _TSCF-META @ TSI.STATE + !
    TLS-SERVER-INGRESS-FINISHED _TSCF-PROGRESS !
    TLS-E-OK _TSCF-IOR ! ;

: _TSCF-PROCESS-HANDSHAKE  ( -- )
    _TSCF-CTX @ TLS-CTX.RX-HS-LEN @ _TSCF-OLD !
    _TSCF-PLEN @ 0= IF
        TLS-SERVER-INGRESS-SEND-FATAL
        TLS-AD-UNEXPECTED-MESSAGE TLS-E-PEER-FINISHED
        _TSCF-TERMINAL EXIT
    THEN
    _TSCF-PLEN @ 0<
    _TSCF-OLD @ _TSCF-PLEN @ + 36 > OR IF
        TLS-SERVER-INGRESS-SEND-FATAL
        TLS-AD-DECODE-ERROR TLS-E-PEER-FINISHED
        _TSCF-TERMINAL EXIT
    THEN
    _TSCF-PLEN @ IF
        TLS-PLAIN-BUF _TSCF-CTX @ TLS-RXW.RETAINED _TSCF-OLD @ +
        _TSCF-PLEN @ MOVE
        _TSCF-PLEN @ _TSCF-CTX @ TLS-CTX.RX-HS-LEN +!
    THEN
    TLS-PLAIN-WIPE _TSCF-RECORD-CLEAR
    _TSCF-CTX @ TLS-CTX.RX-HS-LEN @ 4 >= IF
        _TSCF-CTX @ TLS-RXW.RETAINED C@ TLSHT-FINISHED <> IF
            TLS-SERVER-INGRESS-SEND-FATAL
            TLS-AD-UNEXPECTED-MESSAGE TLS-E-PEER-FINISHED
            _TSCF-TERMINAL EXIT
        THEN
        _TSCF-CTX @ TLS-RXW.RETAINED 1+ _BE24@ 32 <> IF
            TLS-SERVER-INGRESS-SEND-FATAL
            TLS-AD-DECODE-ERROR TLS-E-PEER-FINISHED
            _TSCF-TERMINAL EXIT
        THEN
    THEN
    _TSCF-CTX @ TLS-CTX.RX-HS-LEN @ 36 = IF
        _TSCF-FINISH-CLIENT EXIT
    THEN
    TLS-SERVER-INGRESS-RECORD _TSCF-PROGRESS !
    TLS-E-OK _TSCF-IOR ! ;

: _TSCF-PROCESS-ALERT  ( -- )
    _TSCF-PLEN @ 2 <> IF
        TLS-SERVER-INGRESS-SEND-FATAL
        TLS-AD-DECODE-ERROR TLS-E-RECORD _TSCF-TERMINAL EXIT
    THEN
    TLS-PLAIN-BUF C@ DUP 1 <> SWAP 2 <> AND IF
        TLS-SERVER-INGRESS-SEND-FATAL
        TLS-AD-DECODE-ERROR TLS-E-RECORD _TSCF-TERMINAL EXIT
    THEN
    TLS-PLAIN-BUF C@ _TSCF-META @ TSI.PEER-ALERT-LEVEL + !
    \ Preserve the peer's exact description.  close_notify requires a local
    \ close_notify response; every other protected peer alert terminates the
    \ handshake without fabricating a second alert.
    TLS-PLAIN-BUF 1+ C@ DUP 0= IF
        DROP TLS-SERVER-INGRESS-SEND-CLOSE 0 TLS-E-PEER-ALERT
    ELSE
        TLS-SERVER-INGRESS-PEER-ALERT SWAP TLS-E-PEER-ALERT
    THEN
    _TSCF-TERMINAL ;

: _TSCF-PROCESS-RECORD  ( -- )
    _TSCF-CTX @ TLS-RXW.RECORD _TSCF-TOTAL @ TLS-COMPAT-CCS? IF
        _TSCF-RECORD-CLEAR
        TLS-SERVER-INGRESS-RECORD _TSCF-PROGRESS !
        TLS-E-OK _TSCF-IOR ! EXIT
    THEN
    _TSCF-CTX @ TLS-RXW.RECORD C@ TLS-CT-APP-DATA <> IF
        TLS-SERVER-INGRESS-SEND-FATAL
        TLS-AD-UNEXPECTED-MESSAGE TLS-E-RECORD _TSCF-TERMINAL EXIT
    THEN
    _TSCF-CTX @ TLS-CTX.RD-SEQ @ _TSCF-SEQ !
    _TSCF-CTX @ _TSCF-CTX @ TLS-RXW.RECORD _TSCF-TOTAL @ TLS-PLAIN-BUF
    (TLS-DECRYPT-RECORD-CHECKED)
    _TSCF-DECRYPT-IOR ! _TSCF-AUTH-FAILED !
    _TSCF-PLEN ! _TSCF-CTYPE !
    _TSCF-DECRYPT-IOR @ IF
        TLS-PLAIN-WIPE
        _TSCF-DECRYPT-IOR @ TLS-E-RECORD = IF
            TLS-SERVER-INGRESS-SEND-FATAL
            TLS-AD-UNEXPECTED-MESSAGE TLS-E-RECORD
        ELSE
            TLS-SERVER-INGRESS-SEND-FATAL
            TLS-AD-INTERNAL-ERROR TLS-E-HANDSHAKE-CRYPTO
        THEN
        _TSCF-TERMINAL EXIT
    THEN
    _TSCF-AUTH-FAILED @ IF
        TLS-PLAIN-WIPE
        \ Trial rejection is safe only if authenticated-record state was
        \ untouched.  A lower decrypter that advances on tag failure turns a
        \ peer record into a local epoch-corruption fault, never early data.
        _TSCF-CTX @ TLS-CTX.RD-SEQ @ _TSCF-SEQ @ <> IF
            TLS-SERVER-INGRESS-SEND-FATAL
            TLS-AD-INTERNAL-ERROR TLS-E-HANDSHAKE-CRYPTO
            _TSCF-TERMINAL EXIT
        THEN
        _TSCF-EARLY-DISCARD? IF _TSCF-DISCARD-EARLY EXIT THEN
        TLS-SERVER-INGRESS-SEND-FATAL
        _TSCF-META @ TSI.EARLY-OPEN + @ -1 = IF
            TLS-AD-UNEXPECTED-MESSAGE TLS-E-EARLY-DATA-LIMIT
        ELSE
            TLS-AD-BAD-RECORD-MAC TLS-E-RECORD
        THEN
        _TSCF-TERMINAL EXIT
    THEN
    0 _TSCF-META @ TSI.EARLY-OPEN + !
    _TSCF-CTYPE @ TLS-CT-HANDSHAKE = IF
        _TSCF-PROCESS-HANDSHAKE EXIT
    THEN
    _TSCF-CTYPE @ TLS-CT-ALERT = IF
        _TSCF-PROCESS-ALERT EXIT
    THEN
    TLS-SERVER-INGRESS-SEND-FATAL
    TLS-AD-UNEXPECTED-MESSAGE TLS-E-PEER-FINISHED _TSCF-TERMINAL ;

: _TSCF-META-VALID?  ( -- flag )
    _TSCF-META @ TSI.EARLY-BUDGET + @ DUP 0< IF DROP 0 EXIT THEN
    _TSCF-META @ TSI.EARLY-USED + @ DUP 0< IF 2DROP 0 EXIT THEN
    2DUP < IF 2DROP 0 EXIT THEN
    2DROP
    _TSCF-META @ TSI.EARLY-OPEN + @ DUP 0= SWAP -1 = OR ;

: _TSCF-PROTOCOL-VALID?  ( -- flag )
    _TSCF-CTX @ DUP _TLS-PURE-CTX-MEMBER? 0= IF DROP 0 EXIT THEN
    DUP TLS-CTX.STATE @ TLSS-HANDSHAKE =
    OVER TLS-CTX.ROLE @ TLS-ROLE-SERVER = AND
    OVER TLS-CTX.HS-STATE @ TLSH-CLIENT-FINISHED-PENDING = AND
    OVER TLS-CTX.ERROR @ TLS-E-OK = AND
    OVER TLS-CTX.PEER-AUTH @ 0= AND
    OVER _TLS-SERVER-PINNED? AND
    OVER TLS-RXW.SERVER-META TSM.FLIGHT-PHASE + @
    TLS-SERVER-FLIGHT-COMPLETE = AND
    OVER TLS-RXW.SERVER-META TSM.TRANSCRIPT-PHASE + @
    TLS-SERVER-TRANSCRIPT-SERVER-FINISHED = AND
    OVER TLS-RXW.SERVER-EMIT-META TSE.PHASE + @
    TLS-SERVER-EMIT-PHASE-FINISHED = AND
    OVER TLS-RXW.SERVER-INGRESS-META TSI.STATE + @
    TLS-SERVER-INGRESS-READY = AND
    OVER TLS-CTX.RX-REC-LEN @ DUP 0>=
    SWAP TLS-RX-RECORD-CAPACITY <= AND AND
    OVER TLS-CTX.RX-REC-ERROR @ 0= AND
    OVER TLS-CTX.RX-HS-LEN @ DUP 0>= SWAP 36 <= AND AND
    OVER TLS-CTX.RX-HS-ERROR @ 0= AND
    SWAP DROP _TSCF-META-VALID? AND ;

: _TSCF-CONTINUITY-VALID?  ( -- flag )
    _TSCF-ATTACHED @ IF
        _TSCF-CTX @ _TSSE-SEAL-BOUND?
    ELSE
        _TSCF-CTX @ _TSCFI-UNATTACHED?
    THEN ;

: _TSCF-CONTEXT-VALID?  ( -- flag )
    _TSCF-PROTOCOL-VALID? _TSCF-CONTINUITY-VALID? AND ;

: (TLS-SERVER-CLIENT-FLIGHT-FEED)
    ( -- consumed progress alert ior )
    0 _TSCF-CONSUMED ! TLS-SERVER-INGRESS-NONE _TSCF-PROGRESS !
    0 _TSCF-ALERT ! TLS-E-OK _TSCF-IOR ! 0 _TSCF-TOTAL !
    _TSCF-CTX @ TLS-RXW.SERVER-INGRESS-META _TSCF-META !
    \ Sticky results remain visible only through the same continuity class
    \ that created them.  A raw caller cannot observe or drive an attached
    \ completion/disposition merely by naming its context address.
    _TSCF-CONTINUITY-VALID? 0= IF
        TLS-E-STATE _TSCF-IOR ! _TSCF-RESULT EXIT
    THEN
    _TSCF-META @ TSI.STATE + @ DUP
    TLS-SERVER-INGRESS-TERMINAL-PENDING = SWAP
    TLS-SERVER-INGRESS-TERMINAL-COMPLETE = OR IF
        _TSCF-META @ TSI.TERMINAL-PROGRESS + @ _TSCF-PROGRESS !
        _TSCF-META @ TSI.TERMINAL-DESC + @ _TSCF-ALERT !
        _TSCF-META @ TSI.TERMINAL-IOR + @ _TSCF-IOR !
        _TSCF-RESULT EXIT
    THEN
    _TSCF-META @ TSI.STATE + @ TLS-SERVER-INGRESS-COMPLETE = IF
        TLS-SERVER-INGRESS-FINISHED _TSCF-PROGRESS ! _TSCF-RESULT EXIT
    THEN
    _TSCF-CONTEXT-VALID? 0= IF
        TLS-E-STATE _TSCF-IOR ! _TSCF-RESULT EXIT
    THEN
    _TSCF-CTX @ TLS-CTX.RX-REC-LEN @ 5 < IF 5 _TSCF-COPY-TO THEN
    _TSCF-CTX @ TLS-CTX.RX-REC-LEN @ 5 < IF
        TLS-E-WOULD-BLOCK _TSCF-IOR ! _TSCF-RESULT EXIT
    THEN
    _TSCF-CTX @ TLS-RXW.RECORD TLS-RECORD-HEADER? 0= IF
        TLS-SERVER-INGRESS-SEND-FATAL
        TLS-AD-DECODE-ERROR TLS-E-RECORD _TSCF-TERMINAL
        _TSCF-RESULT EXIT
    THEN
    _TSCF-CTX @ TLS-RXW.RECORD 3 + _BE16@ 5 + _TSCF-TOTAL !
    \ The sealed AES-GCM profile expands by exactly 16 bytes.  Reject a
    \ declared encoded inner larger than RFC 8446 permits before retaining
    \ its body or ever treating it as rejected early data.
    _TSCF-TOTAL @ 16406 > IF
        TLS-SERVER-INGRESS-SEND-FATAL
        TLS-AD-RECORD-OVERFLOW TLS-E-RECORD _TSCF-TERMINAL
        _TSCF-RESULT EXIT
    THEN
    _TSCF-CTX @ TLS-RXW.RECORD _TSCF-TOTAL @ TLS-RECORD-SIZE? 0= IF
        TLS-SERVER-INGRESS-SEND-FATAL
        TLS-AD-RECORD-OVERFLOW TLS-E-RECORD _TSCF-TERMINAL
        _TSCF-RESULT EXIT
    THEN
    _TSCF-CTX @ TLS-CTX.RX-REC-LEN @ _TSCF-TOTAL @ > IF
        TLS-SERVER-INGRESS-SEND-FATAL
        TLS-AD-INTERNAL-ERROR TLS-E-HANDSHAKE-CRYPTO _TSCF-TERMINAL
        _TSCF-RESULT EXIT
    THEN
    _TSCF-TOTAL @ _TSCF-COPY-TO
    _TSCF-CTX @ TLS-CTX.RX-REC-LEN @ _TSCF-TOTAL @ < IF
        TLS-E-WOULD-BLOCK _TSCF-IOR ! _TSCF-RESULT EXIT
    THEN
    _TSCF-PROCESS-RECORD _TSCF-RESULT ;

: _TSCF-INPUT-ALIASES-DYNAMIC?  ( bytes-a bytes-u -- flag )
    2DUP TLS-CTXS @ /TLS-CTX TLS-MAX-CTX *
    _TLS-PURE-RANGES-OVERLAP? IF 2DROP -1 EXIT THEN
    2DUP TLS-RX-WORKSPACES @ /TLS-RX-WORKSPACE TLS-MAX-CTX *
    _TLS-PURE-RANGES-OVERLAP? IF 2DROP -1 EXIT THEN
    2DUP TLS-CREDENTIALS @ TLS-CREDENTIAL-POOL-ALLOCATED @
    _TLS-PURE-RANGES-OVERLAP? IF 2DROP -1 EXIT THEN
    2DUP TLS-INNER-BUF /TLS-INNER-BUF _TLS-PURE-RANGES-OVERLAP?
    IF 2DROP -1 EXIT THEN
    2DUP TLS-CIPHER-BUF 1520 _TLS-PURE-RANGES-OVERLAP?
    IF 2DROP -1 EXIT THEN
    2DUP TLS-PLAIN-BUF 16640 _TLS-PURE-RANGES-OVERLAP?
    IF 2DROP -1 EXIT THEN
    2DUP TLS-HS-TRANSCRIPT TLS-HS-TR-MAX _TLS-PURE-RANGES-OVERLAP?
    IF 2DROP -1 EXIT THEN
    2DUP TLS-HS-RBUF TLS-HS-RBUF-MAX _TLS-PURE-RANGES-OVERLAP?
    IF 2DROP -1 EXIT THEN
    2DUP TLS-CH-BUF TLS-CH-BUF-CAPACITY _TLS-PURE-RANGES-OVERLAP?
    IF 2DROP -1 EXIT THEN
    2DUP TLS-SEND-REC 1600 _TLS-PURE-RANGES-OVERLAP?
    IF 2DROP -1 EXIT THEN
    TLS-RECV-REC TLS-RX-RECORD-CAPACITY _TLS-PURE-RANGES-OVERLAP? ;

: _TSCF-INPUT-ALIASES-MUTABLE?  ( bytes-a bytes-u -- flag )
    DUP 0= IF 2DROP 0 EXIT THEN
    \ Complete named static envelopes replace a fragile call-graph list.
    2DUP AES-BLK-IN
    _HKDF256-COUNTER 1 CELLS + AES-BLK-IN -
    _TLS-PURE-RANGES-OVERLAP? IF 2DROP -1 EXIT THEN
    2DUP _DB-A _TLS-INGRESS-STATIC-END _DB-A -
    _TLS-PURE-RANGES-OVERLAP? IF 2DROP -1 EXIT THEN
    _TSCF-INPUT-ALIASES-DYNAMIC? ;

: _TSCF-PUBLIC-PREFLIGHT  ( ctx bytes-a bytes-u -- ior )
    2 PICK _TLS-PURE-CTX-MEMBER? 0= IF
        2DROP DROP TLS-E-STATE EXIT
    THEN
    DUP 0< IF 2DROP DROP TLS-E-HANDSHAKE-PARAM EXIT THEN
    DUP 0> IF
        OVER 0= IF 2DROP DROP TLS-E-HANDSHAKE-PARAM EXIT THEN
        2DUP CALLER-SPAN-STATUS IF
            2DROP DROP TLS-E-HANDSHAKE-PARAM EXIT
        THEN
        2DUP _TSCF-INPUT-ALIASES-MUTABLE? IF
            2DROP DROP TLS-E-HANDSHAKE-PARAM EXIT
        THEN
    THEN
    2DROP DROP TLS-E-OK ;

: _TSCF-FEED-BODY  ( -- )
    (TLS-SERVER-CLIENT-FLIGHT-FEED)
    _TSCF-IOR ! _TSCF-ALERT ! _TSCF-PROGRESS ! _TSCF-CONSUMED ! ;

: TLS-SERVER-CLIENT-FLIGHT-FEED
    ( ctx bytes-a bytes-u -- consumed progress alert ior )
    2 PICK 2 PICK 2 PICK _TSCF-PUBLIC-PREFLIGHT DUP 0<> IF
        >R 2DROP DROP 0 TLS-SERVER-INGRESS-NONE 0 R> EXIT
    THEN DROP
    TLS-OWNER-TRY IF
        2DROP DROP 0 TLS-SERVER-INGRESS-NONE 0 TLS-E-BUSY EXIT
    THEN
    _TSCF-IN-U ! _TSCF-IN ! _TSCF-CTX ! 0 _TSCF-ATTACHED !
    ['] _TSCF-FEED-BODY CATCH ?DUP IF
        DROP
        _TSSE-OWNER-TO-ONE
        0 _TSCF-CONSUMED ! TLS-SERVER-INGRESS-NONE _TSCF-PROGRESS !
        TLS-SERVER-INGRESS-SEND-FATAL
        TLS-AD-INTERNAL-ERROR TLS-E-HANDSHAKE-CRYPTO _TSCF-TERMINAL
    THEN
    _TSSE-OWNER-TO-ONE
    _TSCF-CRYPTO-SCRATCH-WIPE _TSCF-GUARD-META-WIPE
    _TSCF-CONSUMED @ _TSCF-PROGRESS @ _TSCF-ALERT @ _TSCF-IOR @
    >R >R >R >R
    _TSCF-POINTERS-WIPE
    TLS-OWNER-RELEASE
    R> R> R> R> ;

: _TSCFS-STICKY-TRANSPORT  ( -- )
    _TSCF-CTX @ TLS-RXW.SERVER-INGRESS-META DUP _TSCF-META !
    TLS-SERVER-INGRESS-NONE OVER TSI.TERMINAL-PROGRESS + !
    0 OVER TSI.TERMINAL-DESC + !
    TLS-E-TRANSPORT OVER TSI.TERMINAL-IOR + !
    TLS-SERVER-INGRESS-TERMINAL-PENDING SWAP TSI.STATE + ! ;

\ A normal lower terminal result has known transport disposition.  Reclaim
\ only the sealed incarnation; stale means it was already disposed and must
\ never touch a replacement in the same TCB slot.  If reclaim itself cannot
\ complete, retain the binding, credential pin, and a sticky transport result
\ so TLS-ABORT can retry without reconstructing authority.
: _TSCFS-TRANSPORT-TERMINAL  ( -- )
    -1 _TSCFS-LOWER-ACTIVE !
    0 _TSCF-CONSUMED ! TLS-SERVER-INGRESS-NONE _TSCF-PROGRESS !
    0 _TSCF-ALERT ! TLS-E-TRANSPORT _TSCF-IOR !
    TLS-E-TRANSPORT _TSCF-CTX @ TLS-CTX.ERROR !
    0 _TSCF-CTX @ TLS-CTX.PEER-AUTH !
    _TSCF-CTX @ TLS-EXPORTER-WIPE
    _TSCF-CTX @ TLS-RECORD-SECRETS-WIPE
    _TSCF-CTX @ TLS-HANDSHAKE-SECRETS-WIPE
    _TSCF-CTX @ TLS-CTX.TRANSCRIPT 32 0 FILL
    _TSCF-CTX @ _TLS-SERVER-INGRESS-LANES-WIPE
    TLSS-CLOSING _TSCF-CTX @ TLS-CTX.STATE !
    _TSCF-CTX @ _TSSE-SEALED-ABORT DUP IF
        DROP _TSCFS-STICKY-TRANSPORT
    ELSE
        DROP
        0 _TSCF-CTX @ TLS-CTX.TCB-GENERATION !
        0 _TSCF-CTX @ TLS-CTX.TCB !
        _TSCF-CTX @ _TLS-SERVER-EMIT-UNION-WIPE
        _TSCF-CTX @ _TLS-CONNECTION-REVOKE
    THEN
    0 _TSSE-SEALED-TCB ! 0 _TSSE-SEALED-GEN !
    0 _TSCFS-LOWER-ACTIVE ! ;

: _TSCFS-READ-TO  ( need -- ior )
    -1 _TSCFS-LOWER-ACTIVE !
    _TSCF-CTX @ SWAP _TLS-SERVER-ATTACHED-READ-TO
    0 _TSCFS-LOWER-ACTIVE ! ;

: _TSCFS-READ-FAIL  ( ior -- )
    DUP TLS-E-TRANSPORT = IF
        DROP _TSCFS-TRANSPORT-TERMINAL
    ELSE
        _TSCF-IOR !
    THEN ;

: _TSCFS-EXPECTED-PARTIAL?  ( -- flag )
    _TSCF-PROGRESS @ TLS-SERVER-INGRESS-NONE =
    _TSCF-ALERT @ 0= AND
    _TSCF-IOR @ TLS-E-WOULD-BLOCK = AND ;

: _TSCFS-STEP-BODY  ( -- )
    0 _TSCF-CONSUMED ! TLS-SERVER-INGRESS-NONE _TSCF-PROGRESS !
    0 _TSCF-ALERT ! TLS-E-OK _TSCF-IOR ! 0 _TSCF-TOTAL !
    _TSCF-CTX @ TLS-RXW.SERVER-INGRESS-META _TSCF-META !
    _TSCF-META @ TSI.STATE + @ DUP
    TLS-SERVER-INGRESS-TERMINAL-PENDING = OVER
    TLS-SERVER-INGRESS-TERMINAL-COMPLETE = OR SWAP
    TLS-SERVER-INGRESS-COMPLETE = OR IF
        _TSCF-FEED-BODY EXIT
    THEN
    _TSCF-CONTEXT-VALID? 0= IF TLS-E-STATE _TSCF-IOR ! EXIT THEN
    5 _TSCFS-READ-TO DUP IF _TSCFS-READ-FAIL EXIT THEN DROP
    \ Run the core once with an empty caller slice.  It authenticates the
    \ retained header and derives the exact body bound without copying.
    _TSCF-FEED-BODY
    _TSCFS-EXPECTED-PARTIAL? 0= IF EXIT THEN
    _TSCF-TOTAL @ _TSCFS-READ-TO DUP IF _TSCFS-READ-FAIL EXIT THEN DROP
    _TSCF-FEED-BODY ;

\ A receive throw may occur after peer bytes were copied but before the lower
\ ACK path returned.  Erase the complete retained lanes and publish terminal
\ state without guessing whether another lower operation is safe.  The exact
\ seal and reciprocal binding remain available to TLS-ABORT.
: _TSCFS-TRANSPORT-FALLBACK  ( -- )
    0 _TSCF-CONSUMED ! TLS-SERVER-INGRESS-NONE _TSCF-PROGRESS !
    0 _TSCF-ALERT ! TLS-E-TRANSPORT _TSCF-IOR !
    _TSCF-CTX @ DUP _TLS-PURE-CTX-MEMBER? 0= IF DROP EXIT THEN
    DUP TLS-CTX-CLAIMED? 0= IF DROP EXIT THEN
    TLS-E-TRANSPORT OVER TLS-CTX.ERROR !
    0 OVER TLS-CTX.PEER-AUTH !
    DUP TLS-EXPORTER-WIPE
    DUP TLS-RECORD-SECRETS-WIPE
    DUP TLS-HANDSHAKE-SECRETS-WIPE
    DUP TLS-CTX.TRANSCRIPT 32 0 FILL
    DUP _TLS-SERVER-INGRESS-LANES-WIPE
    TLSS-CLOSING OVER TLS-CTX.STATE !
    _TSSE-SEAL-BOUND? IF _TSCFS-STICKY-TRANSPORT THEN ;

: _TSCFS-PROTOCOL-FALLBACK  ( -- )
    0 _TSCF-CONSUMED ! TLS-SERVER-INGRESS-NONE _TSCF-PROGRESS !
    _TSCF-CTX @ TLS-RXW.SERVER-INGRESS-META _TSCF-META !
    TLS-SERVER-INGRESS-SEND-FATAL
    TLS-AD-INTERNAL-ERROR TLS-E-HANDSHAKE-CRYPTO _TSCF-TERMINAL ;

: _TSCFS-RECOVER  ( -- )
    _TSSE-OWNER-TO-ONE
    _TSCFS-LOWER-ACTIVE @ IF
        _TSCFS-TRANSPORT-FALLBACK
    ELSE
        _TSCFS-PROTOCOL-FALLBACK
    THEN ;

: _TSCFS-RELEASE  ( -- progress alert ior )
    _TSSE-OWNER-TO-ONE
    _TSCF-CRYPTO-SCRATCH-WIPE _TSCF-GUARD-META-WIPE
    _TSAR-SCRATCH-WIPE
    0 _TSSE-SEALED-TCB ! 0 _TSSE-SEALED-GEN !
    _TSCF-PROGRESS @ _TSCF-ALERT @ _TSCF-IOR @
    >R >R >R
    _TSCF-POINTERS-WIPE
    0 _TSCFS-CTX-GEN ! 0 _TSCFS-LOWER-ACTIVE !
    TLS-OWNER-RELEASE
    R> R> R> ;

: TLS-SERVER-CLIENT-FLIGHT-STEP
    ( ctx ctx-generation -- progress alert ior )
    OVER _TLS-PURE-CTX-MEMBER? 0= IF
        2DROP TLS-SERVER-INGRESS-NONE 0 TLS-E-STATE EXIT
    THEN
    DUP 0= IF 2DROP TLS-SERVER-INGRESS-NONE 0 TLS-E-STATE EXIT THEN
    NET-TX-OWNER-DEPTH @ 0> _NET-TX-OWNER? AND IF
        2DROP TLS-SERVER-INGRESS-NONE 0 TLS-E-BUSY EXIT
    THEN
    TLS-OWNER-DEPTH @ IF
        2DROP TLS-SERVER-INGRESS-NONE 0 TLS-E-BUSY EXIT
    THEN
    TLS-OWNER-TRY IF
        2DROP TLS-SERVER-INGRESS-NONE 0 TLS-E-BUSY EXIT
    THEN
    _TSCFS-CTX-GEN ! _TSCF-CTX !
    _TSCF-CTX @ TLS-CTX.GENERATION @ _TSCFS-CTX-GEN @ <>
    _TSCF-CTX @ TLS-CTX-CLAIMED? 0= OR
    _TSCF-CTX @ _TSSE-SEAL-BOUND? 0= OR IF
        TLS-SERVER-INGRESS-NONE _TSCF-PROGRESS !
        0 _TSCF-ALERT ! TLS-E-STATE _TSCF-IOR !
        _TSCFS-RELEASE EXIT
    THEN
    -1 _TSCF-ATTACHED ! 0 _TSCF-IN ! 0 _TSCF-IN-U !
    ['] _TSCFS-STEP-BODY CATCH ?DUP IF DROP _TSCFS-RECOVER THEN
    _TSCFS-RELEASE ;

\ =====================================================================
\  §16.9d  Attached Server Terminal Disposition
\ =====================================================================
\
\ TLS-SERVER-INGRESS-DISPOSITION-STEP
\   ( ctx ctx-generation -- progress ior )
\
\ Consume the sticky terminal classification produced by the attached client
\ flight.  SEND-FATAL emits protected `[2, description]`, SEND-CLOSE emits
\ protected `[1, close_notify]`, and PEER-ALERT completes without a response.
\ No caller supplies alert bytes or transport authority.  The exact accepted
\ child and its context incarnation remain the only authority.
\
\ The completed flight's pending lane retains one 24-byte alert ciphertext
\ across TCP backpressure.  Encryption is performed once at the current S-AP
\ sequence and the sequence is restored until TCP admits the complete record.
\ COMPLETE means alert admission (or an intentional no-response), not ACK or
\ FIN completion.  TLS-CLOSE-TRY performs that later transport handoff.

24 CONSTANT TLS-SERVER-DISPOSITION-RECORD-LEN
CREATE _TSDP-ALERT 2 ALLOT
VARIABLE _TSDP-CTX
VARIABLE _TSDP-CTX-GEN
VARIABLE _TSDP-META
VARIABLE _TSDP-EMETA
VARIABLE _TSDP-PROGRESS
VARIABLE _TSDP-IOR
VARIABLE _TSDP-SEQ
VARIABLE _TSDP-REC-U
VARIABLE _TSDP-ACTUAL

: _TSDP-CRYPTO-WIPE  ( -- )
    _TSDP-ALERT 2 0 FILL
    _TSSE-RECORD-SCRATCH-WIPE ;

: _TSDP-SCRATCH-WIPE  ( -- )
    _TSDP-CRYPTO-WIPE
    0 _TSDP-CTX ! 0 _TSDP-CTX-GEN !
    0 _TSDP-META ! 0 _TSDP-EMETA !
    0 _TSDP-PROGRESS ! 0 _TSDP-IOR !
    0 _TSDP-SEQ ! 0 _TSDP-REC-U ! 0 _TSDP-ACTUAL ! ;

: _TSDP-BASE-VALID?  ( -- flag )
    _TSDP-CTX @ DUP _TLS-PURE-CTX-MEMBER? 0= IF DROP 0 EXIT THEN
    DUP TLS-CTX-CLAIMED? 0= IF DROP 0 EXIT THEN
    DUP TLS-CTX.GENERATION @ _TSDP-CTX-GEN @ =
    OVER TLS-CTX.ROLE @ TLS-ROLE-SERVER = AND
    OVER TLS-CTX.STATE @ TLSS-CLOSING = AND
    OVER TLS-CTX.HS-STATE @ TLSH-CLIENT-FINISHED-PENDING = AND
    OVER TLS-CTX.PEER-AUTH @ 0= AND
    OVER TLS-CTX.SOCKET-OWNER @ 0= AND
    OVER TLS-RXW.SERVER-META TSM.FLIGHT-PHASE + @
    TLS-SERVER-FLIGHT-COMPLETE = AND
    OVER TLS-RXW.SERVER-META TSM.TRANSCRIPT-PHASE + @
    TLS-SERVER-TRANSCRIPT-SERVER-FINISHED = AND
    OVER TLS-RXW.SERVER-EMIT-META TSE.PHASE + @
    TLS-SERVER-EMIT-PHASE-FINISHED = AND
    OVER _TSSE-SEAL-BOUND? AND
    SWAP DROP ;

: _TSDP-DESCRIPTION-VALID?  ( description -- flag )
    DUP 0>= SWAP 255 <= AND ;

: _TSDP-PEER-LEVEL-VALID?  ( -- flag )
    _TSDP-META @ TSI.PEER-ALERT-LEVEL + @ DUP 1 = SWAP 2 = OR ;

: _TSDP-CLASSIFICATION-VALID?  ( -- flag )
    _TSDP-CTX @ TLS-CTX.ERROR @
    _TSDP-META @ TSI.TERMINAL-IOR + @ <> IF 0 EXIT THEN
    _TSDP-META @ TSI.TERMINAL-PROGRESS + @
    DUP TLS-SERVER-INGRESS-SEND-FATAL = IF
        DROP _TSDP-META @ TSI.TERMINAL-IOR + @ DUP 0<
        SWAP TLS-E-PEER-ALERT <> AND
        _TSDP-META @ TSI.PEER-ALERT-LEVEL + @ 0= AND
        _TSDP-META @ TSI.TERMINAL-DESC + @
        DUP 0> SWAP _TSDP-DESCRIPTION-VALID? AND AND EXIT
    THEN
    DUP TLS-SERVER-INGRESS-SEND-CLOSE = IF
        DROP _TSDP-META @ TSI.TERMINAL-IOR + @ TLS-E-PEER-ALERT =
        _TSDP-PEER-LEVEL-VALID? AND
        _TSDP-META @ TSI.TERMINAL-DESC + @ 0= AND EXIT
    THEN
    TLS-SERVER-INGRESS-PEER-ALERT = IF
        _TSDP-META @ TSI.TERMINAL-IOR + @ TLS-E-PEER-ALERT =
        _TSDP-META @ TSI.TERMINAL-DESC + @
        DUP 0> SWAP _TSDP-DESCRIPTION-VALID? AND
        _TSDP-PEER-LEVEL-VALID? AND AND EXIT
    THEN
    0 ;

: _TSDP-PENDING-EMPTY?  ( -- flag )
    _TSDP-EMETA @ TSE.DRIVER-CLAIMED + @ 0=
    _TSDP-EMETA @ TSE.PENDING-STATE + @
    TLS-SERVER-PENDING-EMPTY = AND ;

: _TSDP-PENDING-VALID?  ( -- flag )
    _TSDP-EMETA @ TSE.DRIVER-CLAIMED + @ 0=
    _TSDP-EMETA @ TSE.PENDING-STATE + @
    TLS-SERVER-PENDING-READY = AND
    _TSDP-EMETA @ TSE.PENDING-KIND + @
    TLS-SERVER-PENDING-PROTECTED = AND
    _TSDP-EMETA @ TSE.PENDING-LEN + @
    TLS-SERVER-DISPOSITION-RECORD-LEN = AND
    _TSDP-EMETA @ TSE.PENDING-PLAIN-LEN + @ 2 = AND
    _TSDP-EMETA @ TSE.PENDING-SEQ + @
    _TSDP-CTX @ TLS-CTX.WR-SEQ @ = AND
    _TSDP-EMETA @ TSE.SEND-XT + @
    ['] _TLS-SERVER-SEALED-TCP-SEND = AND
    _TSDP-EMETA @ TSE.RESULT + @ 0= AND
    _TSDP-EMETA @ TSE.THROW + @ 0= AND
    _TSDP-CTX @ TLS-RXW.SERVER-PENDING C@ TLS-CT-APP-DATA = AND
    _TSDP-CTX @ TLS-RXW.SERVER-PENDING 1+ C@ 3 = AND
    _TSDP-CTX @ TLS-RXW.SERVER-PENDING 2 + C@ 3 = AND
    _TSDP-CTX @ TLS-RXW.SERVER-PENDING 3 + NW16@
    TLS-SERVER-DISPOSITION-RECORD-LEN 5 - = AND ;

: _TSDP-SEALED-LIVE-IOR  ( -- ior )
    _TSDP-CTX @ _TSSE-SEAL@ _TSDP-CTX @
    TCP-OWNER-SEND-READY? NIP
    DUP 0= IF EXIT THEN
    TCP-ACCEPT-E-BUSY = IF TLS-E-BUSY ELSE TLS-E-TRANSPORT THEN ;

: _TSDP-STICKY-TRANSPORT  ( -- )
    TLS-SERVER-INGRESS-NONE _TSDP-META @ TSI.TERMINAL-PROGRESS + !
    0 _TSDP-META @ TSI.TERMINAL-DESC + !
    TLS-E-TRANSPORT _TSDP-META @ TSI.TERMINAL-IOR + !
    TLS-SERVER-INGRESS-TERMINAL-PENDING
    _TSDP-META @ TSI.STATE + ! ;

: _TSDP-TERMINAL-WIPE  ( -- )
    _TSDP-IOR @ _TSDP-CTX @ TLS-CTX.ERROR !
    0 _TSDP-CTX @ TLS-CTX.PEER-AUTH !
    _TSDP-CTX @ _TSSE-PENDING-WIPE
    _TSDP-CTX @ TLS-EXPORTER-WIPE
    _TSDP-CTX @ TLS-RECORD-SECRETS-WIPE
    _TSDP-CTX @ TLS-HANDSHAKE-SECRETS-WIPE
    _TSDP-CTX @ TLS-CTX.TRANSCRIPT 32 0 FILL
    _TSDP-CTX @ _TLS-SERVER-INGRESS-LANES-WIPE
    TLSS-CLOSING _TSDP-CTX @ TLS-CTX.STATE ! ;

: _TSDP-FAIL-CLOSED  ( ior -- )
    DUP 0= IF DROP TLS-E-TRANSPORT THEN _TSDP-IOR !
    TLS-SERVER-DISPOSITION-NONE _TSDP-PROGRESS !
    _TSDP-TERMINAL-WIPE
    _TSDP-CTX @ _TSSE-SEALED-ABORT DUP IF
        DROP TLS-E-TRANSPORT _TSDP-IOR !
        TLS-E-TRANSPORT _TSDP-CTX @ TLS-CTX.ERROR !
        _TSDP-STICKY-TRANSPORT
    ELSE
        DROP
        0 _TSDP-CTX @ TLS-CTX.TCB-GENERATION !
        0 _TSDP-CTX @ TLS-CTX.TCB !
        _TSDP-CTX @ _TLS-SERVER-EMIT-UNION-WIPE
        _TSDP-CTX @ _TLS-CONNECTION-REVOKE
    THEN ;

\ A throw after entering the lower exact send has unknown admission.  Never
\ retry its nonce or guess at transport teardown; retain only the exact seal
\ and binding needed by TLS-ABORT.
: _TSDP-UNKNOWN-FAIL  ( -- )
    _TSSE-OWNER-TO-ONE
    TLS-SERVER-DISPOSITION-NONE _TSDP-PROGRESS !
    TLS-E-TRANSPORT _TSDP-IOR !
    _TSDP-CTX @ DUP _TLS-PURE-CTX-MEMBER? 0= IF DROP EXIT THEN
    DUP TLS-CTX-CLAIMED? 0= IF DROP EXIT THEN
    DROP
    _TSDP-TERMINAL-WIPE
    _TSDP-CTX @ TLS-RXW.SERVER-INGRESS-META _TSDP-META !
    _TSDP-STICKY-TRANSPORT ;

: _TSDP-STAGE  ( -- ior )
    _TSDP-CTX @ _TSSE-PENDING-WIPE
    _TSDP-CTX @ TLS-CTX.WR-SEQ @ DUP -1 = IF
        DROP TLS-E-RECORD EXIT
    THEN _TSDP-SEQ !
    _TSDP-META @ TSI.TERMINAL-PROGRESS + @
    TLS-SERVER-INGRESS-SEND-FATAL = IF 2 ELSE 1 THEN
    _TSDP-ALERT C!
    _TSDP-META @ TSI.TERMINAL-PROGRESS + @
    TLS-SERVER-INGRESS-SEND-FATAL = IF
        _TSDP-META @ TSI.TERMINAL-DESC + @
    ELSE
        0
    THEN _TSDP-ALERT 1+ C!
    _TSDP-CTX @ TLS-CT-ALERT _TSDP-ALERT 2
    _TSDP-CTX @ TLS-RXW.SERVER-PENDING (TLS-ENCRYPT-RECORD)
    _TSDP-REC-U !
    _TSDP-SEQ @ _TSDP-CTX @ TLS-CTX.WR-SEQ !
    _TSDP-CRYPTO-WIPE
    _TSDP-REC-U @ TLS-SERVER-DISPOSITION-RECORD-LEN <> IF
        _TSDP-CTX @ _TSSE-PENDING-WIPE
        TLS-E-HANDSHAKE-CRYPTO EXIT
    THEN
    TLS-SERVER-PENDING-PROTECTED
    _TSDP-EMETA @ TSE.PENDING-KIND + !
    TLS-SERVER-DISPOSITION-RECORD-LEN
    _TSDP-EMETA @ TSE.PENDING-LEN + !
    2 _TSDP-EMETA @ TSE.PENDING-PLAIN-LEN + !
    _TSDP-SEQ @ _TSDP-EMETA @ TSE.PENDING-SEQ + !
    ['] _TLS-SERVER-SEALED-TCP-SEND
    _TSDP-EMETA @ TSE.SEND-XT + !
    0 _TSDP-EMETA @ TSE.RESULT + !
    0 _TSDP-EMETA @ TSE.THROW + !
    TLS-SERVER-PENDING-READY
    _TSDP-EMETA @ TSE.PENDING-STATE + !
    TLS-E-OK ;

: _TSDP-COMPLETE  ( -- )
    _TSDP-EMETA @ TSE.PENDING-SEQ + @ DUP -1 = IF
        DROP TLS-E-TRANSPORT _TSDP-FAIL-CLOSED EXIT
    THEN
    1+ _TSDP-CTX @ TLS-CTX.WR-SEQ !
    _TSDP-META @ TSI.TERMINAL-PROGRESS + @
    TLS-SERVER-INGRESS-SEND-CLOSE = IF
        TLS-CLOSE-ALERT-SENT _TSDP-CTX @ TLS-CTX.CLOSE-PHASE !
    THEN
    _TSDP-CTX @ _TSSE-PENDING-WIPE
    _TSDP-CTX @ TLS-WRITE-SECRET-WIPE
    _TSDP-CTX @ TLS-TRAFFIC-SECRETS-WIPE
    TLS-SERVER-INGRESS-TERMINAL-COMPLETE
    _TSDP-META @ TSI.STATE + !
    TLS-SERVER-DISPOSITION-COMPLETE _TSDP-PROGRESS !
    TLS-E-OK _TSDP-IOR ! ;

: _TSDP-COMPLETE-NO-RESPONSE  ( -- )
    _TSDP-CTX @ _TSSE-PENDING-WIPE
    _TSDP-CTX @ TLS-WRITE-SECRET-WIPE
    _TSDP-CTX @ TLS-TRAFFIC-SECRETS-WIPE
    TLS-SERVER-INGRESS-TERMINAL-COMPLETE
    _TSDP-META @ TSI.STATE + !
    TLS-SERVER-DISPOSITION-COMPLETE _TSDP-PROGRESS !
    TLS-E-OK _TSDP-IOR ! ;

: _TSDP-STEP-BODY  ( -- )
    TLS-SERVER-DISPOSITION-NONE _TSDP-PROGRESS !
    TLS-E-OK _TSDP-IOR !
    _TSDP-CTX @ TLS-RXW.SERVER-INGRESS-META _TSDP-META !
    _TSDP-CTX @ TLS-RXW.SERVER-EMIT-META _TSDP-EMETA !
    _TSDP-BASE-VALID? 0= IF TLS-E-STATE _TSDP-IOR ! EXIT THEN
    _TSDP-META @ TSI.STATE + @
    TLS-SERVER-INGRESS-TERMINAL-COMPLETE = IF
        _TSDP-PENDING-EMPTY? IF
            TLS-SERVER-DISPOSITION-COMPLETE _TSDP-PROGRESS !
        ELSE
            TLS-E-STATE _TSDP-IOR !
        THEN
        EXIT
    THEN
    _TSDP-META @ TSI.STATE + @
    TLS-SERVER-INGRESS-TERMINAL-PENDING <> IF
        TLS-E-STATE _TSDP-IOR ! EXIT
    THEN
    _TSDP-META @ TSI.TERMINAL-PROGRESS + @
    TLS-SERVER-INGRESS-NONE = IF
        _TSDP-META @ TSI.TERMINAL-IOR + @ _TSDP-IOR ! EXIT
    THEN
    _TSDP-CLASSIFICATION-VALID? 0= IF
        TLS-E-TRANSPORT _TSDP-FAIL-CLOSED EXIT
    THEN
    _TSDP-META @ TSI.TERMINAL-PROGRESS + @
    TLS-SERVER-INGRESS-PEER-ALERT = IF
        _TSDP-PENDING-EMPTY? IF
            _TSDP-SEALED-LIVE-IOR DUP IF
                DUP TLS-E-BUSY = IF
                    _TSDP-IOR !
                ELSE
                    DROP TLS-E-TRANSPORT _TSDP-FAIL-CLOSED
                THEN
            ELSE
                DROP _TSDP-COMPLETE-NO-RESPONSE
            THEN
        ELSE
            TLS-E-TRANSPORT _TSDP-FAIL-CLOSED
        THEN
        EXIT
    THEN
    _TSDP-EMETA @ TSE.PENDING-STATE + @
    TLS-SERVER-PENDING-EMPTY = IF
        _TSDP-STAGE DUP IF _TSDP-FAIL-CLOSED EXIT THEN DROP
    ELSE
        _TSDP-PENDING-VALID? 0= IF
            TLS-E-TRANSPORT _TSDP-FAIL-CLOSED EXIT
        THEN
    THEN
    _TSDP-CTX @ _TSDP-CTX @ TLS-RXW.SERVER-PENDING
    TLS-SERVER-DISPOSITION-RECORD-LEN
    _TLS-SERVER-SEALED-TCP-SEND _TSDP-ACTUAL !
    _TSDP-ACTUAL @ _TSSE-RESULT-BUSY = IF
        TLS-E-BUSY _TSDP-IOR ! EXIT
    THEN
    _TSDP-ACTUAL @ 0= IF
        TLS-E-WOULD-BLOCK _TSDP-IOR ! EXIT
    THEN
    _TSDP-ACTUAL @ TLS-SERVER-DISPOSITION-RECORD-LEN <> IF
        TLS-E-TRANSPORT _TSDP-FAIL-CLOSED EXIT
    THEN
    _TSDP-COMPLETE ;

: _TSDP-RETURN  ( -- progress ior )
    _TSDP-PROGRESS @ _TSDP-IOR @ >R >R
    _TSDP-SCRATCH-WIPE
    TLS-OWNER-RELEASE
    R> R> ;

: TLS-SERVER-INGRESS-DISPOSITION-STEP
    ( ctx ctx-generation -- progress ior )
    OVER _TLS-PURE-CTX-MEMBER? 0= IF
        2DROP TLS-SERVER-DISPOSITION-NONE TLS-E-STATE EXIT
    THEN
    DUP 0= IF
        2DROP TLS-SERVER-DISPOSITION-NONE TLS-E-STATE EXIT
    THEN
    NET-TX-OWNER-DEPTH @ 0> _NET-TX-OWNER? AND IF
        2DROP TLS-SERVER-DISPOSITION-NONE TLS-E-BUSY EXIT
    THEN
    TLS-OWNER-DEPTH @ IF
        2DROP TLS-SERVER-DISPOSITION-NONE TLS-E-BUSY EXIT
    THEN
    TLS-OWNER-TRY IF
        2DROP TLS-SERVER-DISPOSITION-NONE TLS-E-BUSY EXIT
    THEN
    _TSDP-CTX-GEN ! _TSDP-CTX !
    ['] _TSDP-STEP-BODY CATCH ?DUP IF
        DROP _TSDP-UNKNOWN-FAIL
    THEN
    _TSDP-RETURN ;

: _TLS-RECV-DESTINATION? ( addr len -- flag )
    2DUP CALLER-SPAN-STATUS IF 2DROP 0 EXIT THEN
    _TLS-RECV-INTERNAL-OVERLAP? 0= ;

VARIABLE _TAD-CTX
VARIABLE _TAD-DST
VARIABLE _TAD-MAXLEN
VARIABLE _TAD-PLEN
VARIABLE _TAD-COPY

\ -- Authenticated post-handshake messages --
\
\ Resumption is not implemented, but public TLS 1.3 servers commonly send
\ NewSessionTicket immediately before their first application-data record.
\ Decode the complete bounded structure before discarding it.  The owning
\ connection's retained lane provides bounded reassembly when a ticket spans
\ protected records.
604800 CONSTANT TLS-NST-MAX-LIFETIME
42     CONSTANT TLS-EXT-EARLY-DATA

VARIABLE _TNST-MSG
VARIABLE _TNST-MLEN
VARIABLE _TNST-POS
VARIABLE _TNST-END
VARIABLE _TNST-U
VARIABLE _TNST-EEND
VARIABLE _TNST-ETYPE
VARIABLE _TNST-ELEN
VARIABLE _TNST-EXTS
VARIABLE _TNST-CUR
VARIABLE _TNST-SCAN

: _TNST-EXT-SEEN? ( -- flag )
    _TNST-EXTS @ _TNST-SCAN !
    BEGIN _TNST-SCAN @ _TNST-CUR @ < WHILE
        _TNST-SCAN @ _BE16@ _TNST-ETYPE @ = IF -1 EXIT THEN
        _TNST-SCAN @ 2 + _BE16@ 4 + _TNST-SCAN +!
    REPEAT
    0 ;

: TLS-PARSE-NEW-SESSION-TICKET ( msg mlen -- ior )
    _TNST-MLEN ! _TNST-MSG !
    _TNST-MLEN @ 18 < IF -1 EXIT THEN
    _TNST-MSG @ C@ TLSHT-NEW-SESSION-TICKET <> IF -1 EXIT THEN
    _TNST-MSG @ 1+ _BE24@ _TNST-MLEN @ 4 - <> IF -1 EXIT THEN
    _TNST-MSG @ _TNST-MLEN @ + _TNST-END !
    _TNST-MSG @ 4 + _TNST-POS !

    \ ticket_lifetime, ticket_age_add, and ticket_nonce length.
    _TNST-POS @ 9 + _TNST-END @ > IF -1 EXIT THEN
    _TNST-POS @ _BE32@ TLS-NST-MAX-LIFETIME > IF -1 EXIT THEN
    8 _TNST-POS +!
    _TNST-POS @ C@ _TNST-U ! 1 _TNST-POS +!
    _TNST-POS @ _TNST-U @ + _TNST-END @ > IF -1 EXIT THEN
    _TNST-U @ _TNST-POS +!

    \ ticket is a nonempty uint16-length vector.
    _TNST-POS @ 2 + _TNST-END @ > IF -1 EXIT THEN
    _TNST-POS @ _BE16@ DUP 0= IF DROP -1 EXIT THEN _TNST-U !
    2 _TNST-POS +!
    _TNST-POS @ _TNST-U @ + _TNST-END @ > IF -1 EXIT THEN
    _TNST-U @ _TNST-POS +!

    \ The extension vector must consume the message exactly and every type
    \ must be unique.  Unknown extensions are otherwise ignored; early_data
    \ has an exact uint32 payload.
    _TNST-POS @ 2 + _TNST-END @ > IF -1 EXIT THEN
    _TNST-POS @ _BE16@ _TNST-U ! 2 _TNST-POS +!
    _TNST-POS @ _TNST-U @ + DUP _TNST-EEND !
    _TNST-END @ <> IF -1 EXIT THEN
    _TNST-POS @ _TNST-EXTS !
    BEGIN _TNST-POS @ _TNST-EEND @ < WHILE
        _TNST-POS @ 4 + _TNST-EEND @ > IF -1 EXIT THEN
        _TNST-POS @ _TNST-CUR !
        _TNST-POS @ DUP _BE16@ _TNST-ETYPE !
        2 + _BE16@ _TNST-ELEN ! 4 _TNST-POS +!
        _TNST-POS @ _TNST-ELEN @ + _TNST-EEND @ > IF -1 EXIT THEN
        _TNST-EXT-SEEN? IF -1 EXIT THEN
        _TNST-ETYPE @ TLS-EXT-EARLY-DATA = IF
            _TNST-ELEN @ 4 <> IF -1 EXIT THEN
        THEN
        _TNST-ELEN @ _TNST-POS +!
    REPEAT
    0 ;

VARIABLE _TPPH-PTR
VARIABLE _TPPH-REM
VARIABLE _TPPH-TOTAL
VARIABLE _TPPH-CTX
VARIABLE _TPPH-OLD

\ _TLS-POST-KEY-UPDATE ( ctx -- ior )
\   A complete KeyUpdate heads the context's retained post-handshake
\   bytes.  RFC 8446 4.6.3: its body is one byte, update_not_requested (0)
\   or update_requested (1), and it ends its record, since the peer's next
\   record is sealed under the next keys, so nothing may follow it.  The
\   read keys move to the next generation; when the peer asked, this side
\   owes its own KeyUpdate, which its next send carries first.
: _TLS-POST-KEY-UPDATE  ( ctx -- ior )
    DUP TLS-CTX.RX-HS-LEN @ 5 <>
    OVER TLS-RXW.RETAINED 1+ _BE24@ 1 <> OR
    OVER TLS-RXW.RETAINED 4 + C@ 1 U> OR IF
        -1 SWAP TLS-CTX.RX-HS-ERROR ! -1 EXIT
    THEN
    DUP TLS-RXW.RETAINED 4 + C@ IF
        1 OVER TLS-CTX.KEY-UPDATE-OWED C!
    THEN
    DUP TLS-RXW.RETAINED TLS-HS-RBUF-MAX 0 FILL
    0 OVER TLS-CTX.RX-HS-LEN !
    _TLS-KEY-UPDATE-READ IF -1 ELSE 0 THEN ;

: (TLS-PROCESS-POST-HANDSHAKE) ( ctx plain plen -- ior )
    _TPPH-REM ! _TPPH-PTR ! _TPPH-CTX !
    _TPPH-CTX @ TLS-CTX-MEMBER? 0= IF TLS-E-STATE EXIT THEN
    _TPPH-CTX @ TLS-CTX-CLAIMED? 0= IF TLS-E-STATE EXIT THEN
    _TPPH-CTX @ TLS-CTX.STATE @ TLSS-ESTABLISHED <>
    _TPPH-CTX @ TLS-CTX.PEER-AUTH @ 1 <> OR IF TLS-E-STATE EXIT THEN
    _TPPH-CTX @ TLS-CTX.RX-HS-ERROR @ IF -1 EXIT THEN
    _TPPH-REM @ 0<
    _TPPH-CTX @ TLS-CTX.RX-HS-LEN @ _TPPH-REM @ +
    TLS-HS-RBUF-MAX > OR IF
        -1 _TPPH-CTX @ TLS-CTX.RX-HS-ERROR ! -1 EXIT
    THEN
    _TPPH-PTR @ _TPPH-CTX @ TLS-RXW.RETAINED
    _TPPH-CTX @ TLS-CTX.RX-HS-LEN @ + _TPPH-REM @ CMOVE
    _TPPH-REM @ _TPPH-CTX @ TLS-CTX.RX-HS-LEN +!

    BEGIN _TPPH-CTX @ TLS-CTX.RX-HS-LEN @ 4 >= WHILE
        \ Once the complete handshake header is authenticated, fail closed
        \ on CertificateRequest and every type but KeyUpdate and, to a
        \ client, NewSessionTicket, which only servers send (RFC 8446
        \ 4.6.1), and on any post-handshake message at all in TLS 1.2.
        _TPPH-CTX @ TLS-RXW.RETAINED C@ DUP TLSHT-NEW-SESSION-TICKET =
        _TPPH-CTX @ TLS-CTX.ROLE @ TLS-ROLE-CLIENT = AND
        SWAP TLSHT-KEY-UPDATE = OR 0=
        _TPPH-CTX @ TLS-RECORD-12? OR IF
            -1 _TPPH-CTX @ TLS-CTX.RX-HS-ERROR ! -1 EXIT
        THEN
        _TPPH-CTX @ TLS-RXW.RETAINED 1+ _BE24@ 4 + DUP _TPPH-TOTAL !
        TLS-HS-RBUF-MAX > IF
            -1 _TPPH-CTX @ TLS-CTX.RX-HS-ERROR ! -1 EXIT
        THEN
        _TPPH-CTX @ TLS-CTX.RX-HS-LEN @ _TPPH-TOTAL @ < IF 0 EXIT THEN
        _TPPH-CTX @ TLS-RXW.RETAINED C@ TLSHT-KEY-UPDATE = IF
            _TPPH-CTX @ _TLS-POST-KEY-UPDATE EXIT
        THEN
        _TPPH-CTX @ TLS-RXW.RETAINED _TPPH-TOTAL @
        TLS-PARSE-NEW-SESSION-TICKET 0<> IF
            -1 _TPPH-CTX @ TLS-CTX.RX-HS-ERROR ! -1 EXIT
        THEN
        _TPPH-CTX @ TLS-CTX.RX-HS-LEN @ _TPPH-OLD !
        _TPPH-CTX @ TLS-RXW.RETAINED _TPPH-TOTAL @ +
        _TPPH-CTX @ TLS-RXW.RETAINED
        _TPPH-OLD @ _TPPH-TOTAL @ - CMOVE
        _TPPH-TOTAL @ NEGATE _TPPH-CTX @ TLS-CTX.RX-HS-LEN +!
        _TPPH-CTX @ TLS-RXW.RETAINED
        _TPPH-CTX @ TLS-CTX.RX-HS-LEN @ +
        _TPPH-OLD @ _TPPH-CTX @ TLS-CTX.RX-HS-LEN @ - 0 FILL
    REPEAT
    _TPPH-CTX @ TLS-CTX.RX-HS-LEN @ 0= IF
        _TPPH-CTX @ TLS-RXW.RETAINED TLS-HS-RBUF-MAX 0 FILL
    THEN
    0 ;

: TLS-PROCESS-POST-HANDSHAKE ( ctx plain plen -- ior )
    TLS-OWNER-TRY IF 2DROP DROP TLS-E-BUSY EXIT THEN
    2 PICK TLS-CTX-RAW-CALL? 0= IF
        2DROP DROP TLS-E-STATE _TLS-OWNER-RETURN EXIT
    THEN
    2 PICK _TLS-SERVER-PROTOCOL-OWNED? IF
        2DROP DROP TLS-E-BUSY _TLS-OWNER-RETURN EXIT
    THEN
    (TLS-PROCESS-POST-HANDSHAKE) _TLS-OWNER-RETURN ;

: _TLS-APP-DELIVER  ( ctx dst maxlen plaintext-len -- actual )
    _TAD-PLEN ! _TAD-MAXLEN ! _TAD-DST ! _TAD-CTX !
    _TAD-MAXLEN @ 0> 0= _TAD-PLEN @ 0> 0= OR IF 0 EXIT THEN
    _TAD-PLEN @ _TAD-MAXLEN @ MIN _TAD-COPY !
    _TAD-PLEN @ _TAD-COPY @ > IF
        TLS-PLAIN-BUF _TAD-COPY @ +
        _TAD-CTX @ TLS-RXW.RETAINED
        _TAD-PLEN @ _TAD-COPY @ - CMOVE
        0 _TAD-CTX @ TLS-CTX.APP-OFF !
        _TAD-PLEN @ _TAD-COPY @ - _TAD-CTX @ TLS-CTX.APP-LEN !
    ELSE
        0 _TAD-CTX @ TLS-CTX.APP-OFF !
        0 _TAD-CTX @ TLS-CTX.APP-LEN !
    THEN
    TLS-PLAIN-BUF _TAD-DST @ _TAD-COPY @ CMOVE
    TLS-PLAIN-WIPE
    _TAD-COPY @ ;

VARIABLE _TPA-CTX
VARIABLE _TPA-DATA
VARIABLE _TPA-LEN

: (TLS-PROCESS-ALERT) ( ctx data len -- status )
    _TPA-LEN ! _TPA-DATA ! _TPA-CTX !
    _TPA-CTX @ TLS-CTX-CLAIMED? 0= IF TLS-E-STATE EXIT THEN
    _TPA-CTX @ TLS-CTX.STATE @ DUP TLSS-HANDSHAKE =
    OVER TLSS-ESTABLISHED = OR
    SWAP TLSS-CLOSING = OR 0= IF TLS-E-STATE EXIT THEN
    _TPA-LEN @ 2 <> IF
        TLS-E-RECORD _TPA-CTX @ TLS-CTX.ERROR !
        _TPA-CTX @ _TLS-CONNECTION-REVOKE -1 EXIT
    THEN
    _TPA-DATA @ C@ DUP 1 <> SWAP 2 <> AND IF
        TLS-E-RECORD _TPA-CTX @ TLS-CTX.ERROR !
        _TPA-CTX @ _TLS-CONNECTION-REVOKE -1 EXIT
    THEN
    _TPA-DATA @ 1+ C@ 0= IF
        TLS-E-OK _TPA-CTX @ TLS-CTX.ERROR !
        \ Retain the write epoch only long enough to send the required
        \ close_notify response.  Application I/O and exporters are already
        \ revoked by CLOSING/PEER-AUTH; the local response wipes the epoch.
        \ No KeyUpdate can follow, so both traffic secrets go now.
        0 _TPA-CTX @ TLS-CTX.PEER-AUTH !
        _TPA-CTX @ TLS-EXPORTER-WIPE
        _TPA-CTX @ TLS-READ-SECRET-WIPE
        _TPA-CTX @ TLS-TRAFFIC-SECRETS-WIPE
        _TPA-CTX @ _TLS-SERVER-PIN-RELEASE DROP
        _TPA-CTX @ TLS-RX-WIPE
        TLSS-CLOSING _TPA-CTX @ TLS-CTX.STATE ! 0 EXIT
    THEN
    TLS-E-PEER-ALERT _TPA-CTX @ TLS-CTX.ERROR !
    _TPA-CTX @ _TLS-CONNECTION-REVOKE -1 ;

: TLS-PROCESS-ALERT ( ctx data len -- status )
    TLS-OWNER-TRY IF 2DROP DROP TLS-E-BUSY EXIT THEN
    2 PICK TLS-CTX-RAW-CALL? 0= IF
        2DROP DROP TLS-E-STATE _TLS-OWNER-RETURN EXIT
    THEN
    2 PICK _TLS-SERVER-PROTOCOL-OWNED? IF
        2DROP DROP TLS-E-BUSY _TLS-OWNER-RETURN EXIT
    THEN
    (TLS-PROCESS-ALERT) _TLS-OWNER-RETURN ;

: _TLS-RECORD-FAIL ( ctx -- -1 )
    TLS-E-RECORD OVER TLS-CTX.ERROR !
    _TLS-CONNECTION-REVOKE -1 ;

: _TLS-POST-HANDSHAKE-FAIL ( ctx -- -1 )
    TLS-E-POST-HANDSHAKE OVER TLS-CTX.ERROR !
    _TLS-CONNECTION-REVOKE -1 ;

\ _TLS-RECV-RECORD ( -- result done? )
\   Read, open and act on one record of _TRD-CTX's stream.  DONE? is false
\   only when the record carried a post-handshake message the connection
\   accepts, a NewSessionTicket or a fragment of one, and the receive goes
\   on to the next record; RESULT is then 0.  Otherwise RESULT is the
\   receive's answer: the application bytes delivered, 0 when no complete
\   record has arrived or after a close_notify, or -1 when the record, an
\   alert or a post-handshake message the client refuses ended the
\   connection.
: _TLS-RECV-RECORD  ( -- result done? )
    \ Non-blocking record read — caller polls via TCP-POLL NET-IDLE
    _TRD-CTX @ TLS-APP-READ-RECORD-NB
    DUP 0= IF
        DROP _TRD-CTX @ TLS-CTX.RX-REC-ERROR @ IF
            _TRD-CTX @ _TLS-RECORD-FAIL
        ELSE
            \ TCP EOF without an authenticated close_notify is TLS
            \ truncation, not a clean end-of-stream.  The caller drained
            \ retained plaintext before this transport-state check.
            _TRD-CTX @ _TLS-CTX>TCB ?DUP IF
                TCB.STATE @ TCPS-CLOSE-WAIT = IF
                    TLS-E-RECORD _TRD-CTX @ TLS-CTX.ERROR !
                    _TRD-CTX @ _TLS-CONNECTION-REVOKE -1
                ELSE
                    0
                THEN
            ELSE
                0
            THEN
        THEN
        -1 EXIT
    THEN
    _TRD-RLEN !
    \ Decrypt
    TLS-PLAIN-WIPE
    _TRD-CTX @  _TRD-CTX @ TLS-RXW.RECORD
    _TRD-RLEN @  TLS-PLAIN-BUF
    (TLS-DECRYPT-RECORD)
    _TRD-CTX @ _TRD-RLEN @ TLS-APP-RBUF-CONSUME
    \ Stack: ctype plen  (or -1 0)
    DUP 0= IF
        OVER TLS-CT-HANDSHAKE = IF
            2DROP TLS-PLAIN-WIPE
            _TRD-CTX @ _TLS-POST-HANDSHAKE-FAIL -1 EXIT
        THEN
        2DROP TLS-PLAIN-WIPE
        _TRD-CTX @ _TLS-RECORD-FAIL -1 EXIT
    THEN
    \ A fragmented NewSessionTicket must be completed by HANDSHAKE records;
    \ accepting application data or alerts here would silently abandon an
    \ authenticated but structurally incomplete post-handshake message.
    _TRD-CTX @ TLS-CTX.RX-HS-LEN @ 0<>
    2 PICK TLS-CT-HANDSHAKE <> AND IF
        2DROP TLS-PLAIN-WIPE
        _TRD-CTX @ _TLS-POST-HANDSHAKE-FAIL -1 EXIT
    THEN
    OVER TLS-CT-HANDSHAKE = IF
        SWAP DROP DUP _TRD-PLEN !
        _TRD-CTX @ TLS-PLAIN-BUF ROT (TLS-PROCESS-POST-HANDSHAKE)
        >R TLS-PLAIN-WIPE R>
        IF _TRD-CTX @ _TLS-POST-HANDSHAKE-FAIL -1 ELSE 0 0 THEN EXIT
    THEN
    OVER TLS-CT-ALERT = IF
        SWAP DROP DUP _TRD-PLEN !
        \ The receive entry already retains TLS ownership.  Enter the internal
        \ alert transition so socket-owned contexts do not cross the raw API.
        _TRD-CTX @ TLS-PLAIN-BUF ROT (TLS-PROCESS-ALERT)
        >R TLS-PLAIN-WIPE R> -1 EXIT
    THEN
    OVER TLS-CT-APP-DATA <> IF
        2DROP TLS-PLAIN-WIPE
        _TRD-CTX @ _TLS-POST-HANDSHAKE-FAIL -1 EXIT
    THEN
    SWAP DROP
    \ Copy one caller-sized slice and retain any remainder for later calls.
    >R _TRD-CTX @ _TRD-DST @ _TRD-MAXLEN @ R> _TLS-APP-DELIVER -1 ;

: (TLS-RECV-DATA) ( ctx addr maxlen -- actual | -1 )
    _TRD-MAXLEN !  _TRD-DST !  _TRD-CTX !
    _TRD-CTX @ TLS-CTX-MEMBER? 0= IF 0 EXIT THEN
    _TRD-CTX @ _TLS-SERVER-PROTOCOL-OWNED? IF 0 EXIT THEN
    _TRD-CTX @ _TLS-TRANSPORT-FAILED? IF -1 EXIT THEN
    _TRD-CTX @ TLS-CTX.STATE @ TLSS-ESTABLISHED <> IF 0 EXIT THEN
    _TRD-CTX @ TLS-CTX.PEER-AUTH @ 1 <> IF 0 EXIT THEN
    _TRD-MAXLEN @ 0> 0= IF 0 EXIT THEN
    _TRD-DST @ _TRD-MAXLEN @ _TLS-RECV-DESTINATION? 0= IF 0 EXIT THEN
    \ A decrypted record may be larger than the caller's receive slice.
    \ Drain its retained plaintext before reading or decrypting another record.
    _TRD-CTX @ TLS-CTX.APP-LEN @ 0> IF
        _TRD-CTX @ TLS-CTX.APP-LEN @ _TRD-MAXLEN @ MIN _TRD-COPY !
        _TRD-CTX @ TLS-RXW.RETAINED
        _TRD-CTX @ TLS-CTX.APP-OFF @ +
        _TRD-DST @ _TRD-COPY @ CMOVE
        _TRD-CTX @ TLS-RXW.RETAINED
        _TRD-CTX @ TLS-CTX.APP-OFF @ + _TRD-COPY @ 0 FILL
        _TRD-COPY @ _TRD-CTX @ TLS-CTX.APP-OFF +!
        _TRD-COPY @ NEGATE _TRD-CTX @ TLS-CTX.APP-LEN +!
        _TRD-CTX @ TLS-CTX.APP-LEN @ 0= IF
            0 _TRD-CTX @ TLS-CTX.APP-OFF !
        THEN
        _TRD-COPY @ EXIT
    THEN
    \ A post-handshake message carries no application data, so the receive
    \ reads on past it: a zero answer then means no complete record waits,
    \ and a socket that reads ready after it has reached close_notify.
    BEGIN _TLS-RECV-RECORD 0= WHILE DROP REPEAT ;

: TLS-RECV-DATA ( ctx addr maxlen -- actual | -1 )
    TLS-OWNER-TRY IF 2DROP DROP 0 EXIT THEN
    2 PICK TLS-CTX-RAW-CALL? 0= IF
        2DROP DROP TLS-OWNER-RELEASE 0 EXIT
    THEN
    (TLS-RECV-DATA) >R TLS-OWNER-RELEASE R> ;

\ --- TLS-SEND-ALERT ---
\ Send a TLS alert (e.g., close_notify = level=1, desc=0).
CREATE TLS-ALERT-BUF 2 ALLOT
VARIABLE _TSA-CTX
VARIABLE _TSA-SENT
VARIABLE _TSA-TCB

: _TLS-LOCAL-ALERT-FINISH ( -- )
    TLS-ALERT-BUF C@ 2 = IF
        TLS-E-LOCAL-ALERT _TSA-CTX @ TLS-CTX.ERROR !
        _TSA-CTX @ _TLS-CONNECTION-REVOKE EXIT
    THEN
    _TSA-SENT @
    TLS-ALERT-BUF C@ 1 = AND
    TLS-ALERT-BUF 1+ C@ 0= AND IF
        TLS-E-OK _TSA-CTX @ TLS-CTX.ERROR !
        _TSA-CTX @ _TLS-CONNECTION-REVOKE
    THEN ;

: _TLS-ALERT-UNSENT ( -- ior )
    _TLS-LOCAL-ALERT-FINISH
    TLS-ALERT-BUF C@ 2 = IF
        TLS-E-LOCAL-ALERT
    ELSE
        TLS-E-WOULD-BLOCK
    THEN ;

: _TLS-ALERT-WRITE-OPEN?  ( ctx -- flag )
    DUP TLS-CTX.STATE @ TLSS-ESTABLISHED =
    OVER TLS-CTX.PEER-AUTH @ 1 = AND
    OVER TLS-CTX.STATE @ TLSS-CLOSING =
    2 PICK TLS-CTX.ERROR @ TLS-E-OK = AND
    TLS-ALERT-BUF C@ 1 = AND
    TLS-ALERT-BUF 1+ C@ 0= AND OR
    SWAP DROP ;

: (TLS-SEND-ALERT) ( ctx level desc -- ior )
    2 PICK TLS-CTX-MEMBER? 0= IF 2DROP DROP TLS-E-STATE EXIT THEN
    2 PICK TLS-CTX-CLAIMED? 0= IF 2DROP DROP TLS-E-STATE EXIT THEN
    2 PICK _TLS-SERVER-PROTOCOL-OWNED? IF
        2DROP DROP TLS-E-BUSY EXIT
    THEN
    TLS-ALERT-BUF 1+ C!   TLS-ALERT-BUF C!
    _TSA-CTX !
    0 _TSA-SENT !
    _TSA-CTX @ _TLS-TRANSPORT-FAILED? IF TLS-E-TRANSPORT EXIT THEN
    _TSA-CTX @ _TLS-ALERT-WRITE-OPEN? 0= IF
        _TLS-ALERT-UNSENT EXIT
    THEN
    _TSA-CTX @ _TLS-OWNER-SEND-READY?
    DUP IF 2DROP _TLS-ALERT-UNSENT EXIT THEN DROP 0= IF
        _TLS-ALERT-UNSENT EXIT
    THEN
    _TSA-CTX @  TLS-CT-ALERT  TLS-ALERT-BUF  2
    TLS-SEND-REC  (TLS-ENCRYPT-RECORD)
    DUP 0= IF DROP _TLS-ALERT-UNSENT EXIT THEN
    \ Send via TCP
    _TSA-CTX @ TLS-SEND-REC ROT _TLS-OWNER-SEND-EXACT
    DUP IF
        2DROP -1 _TSA-CTX @ TLS-CTX.WR-SEQ +!
        _TLS-ALERT-UNSENT EXIT
    THEN DROP
    DUP 0= IF
        DROP -1 _TSA-CTX @ TLS-CTX.WR-SEQ +!
        _TLS-ALERT-UNSENT EXIT
    ELSE
        DROP -1 _TSA-SENT !
    THEN
    TLS-ALERT-BUF C@ 1 =
    TLS-ALERT-BUF 1+ C@ 0= AND IF
        TLS-CLOSE-ALERT-SENT _TSA-CTX @ TLS-CTX.CLOSE-PHASE !
    THEN
    _TLS-LOCAL-ALERT-FINISH
    TLS-E-OK
;

: TLS-SEND-ALERT-TRY ( ctx level desc -- ior )
    TLS-OWNER-TRY IF 2DROP DROP TLS-E-BUSY EXIT THEN
    2 PICK TLS-CTX-RAW-CALL? 0= IF
        2DROP DROP TLS-E-STATE _TLS-OWNER-RETURN EXIT
    THEN
    (TLS-SEND-ALERT) >R TLS-OWNER-RELEASE R> ;

: TLS-SEND-ALERT ( ctx level desc -- )
    TLS-SEND-ALERT-TRY DROP ;

\ --- TLS-CLOSE ---
\ Send close_notify alert and close TCP connection.
VARIABLE _TCL-CTX

: _TLS-SERVER-ATTACHED-INGRESS-STATE?  ( ctx ingress-state -- flag )
    >R
    DUP _TLS-SERVER-INGRESS-ACTIVE?
    OVER _TSSE-SEAL-BOUND? AND
    OVER TLS-CTX.STATE @ TLSS-CLOSING = AND
    SWAP TLS-RXW.SERVER-INGRESS-META TSI.STATE + @ R> = AND ;

: _TLS-SERVER-DISPOSITION-PENDING?  ( ctx -- flag )
    TLS-SERVER-INGRESS-TERMINAL-PENDING
    _TLS-SERVER-ATTACHED-INGRESS-STATE? ;

: _TLS-SERVER-DISPOSITION-COMPLETE?  ( ctx -- flag )
    TLS-SERVER-INGRESS-TERMINAL-COMPLETE
    _TLS-SERVER-ATTACHED-INGRESS-STATE? ;

: _TLS-SERVER-SEALED-RAW?  ( ctx -- flag )
    DUP _TLS-PURE-CTX-MEMBER? 0= IF DROP 0 EXIT THEN
    DUP TLS-CTX-CLAIMED?
    OVER TLS-CTX.ROLE @ TLS-ROLE-SERVER = AND
    OVER TLS-CTX.SOCKET-OWNER @ 0= AND
    SWAP _TSSE-SEAL-BOUND? AND ;

: (TLS-CLOSE) ( ctx -- ior )
    _TCL-CTX !
    _TCL-CTX @ TLS-CTX-MEMBER? 0= IF TLS-E-STATE EXIT THEN
    _TCL-CTX @ TLS-CTX-CLAIMED? 0= IF TLS-E-STATE EXIT THEN
    _TCL-CTX @ _TLS-SERVER-DISPOSITION-PENDING? IF
        TLS-E-BUSY EXIT
    THEN
    _TCL-CTX @ _TLS-SERVER-DRIVER-ACTIVE? IF TLS-E-BUSY EXIT THEN
    _TCL-CTX @ TLS-CTX.CLOSE-PHASE @ TLS-CLOSE-NONE = IF
        _TCL-CTX @ TLS-CTX.STATE @ TLSS-ESTABLISHED =
        _TCL-CTX @ TLS-CTX.PEER-AUTH @ 1 = AND
        _TCL-CTX @ TLS-CTX.STATE @ TLSS-CLOSING =
        _TCL-CTX @ TLS-CTX.ERROR @ TLS-E-OK = AND OR IF
            _TCL-CTX @ 1 0 (TLS-SEND-ALERT) DUP IF EXIT THEN DROP
        THEN
    THEN
    _TCL-CTX @ TLS-CTX.TCB @ 0<>
    _TCL-CTX @ TLS-CTX.TCB-GENERATION @ 0<> OR IF
        _TCL-CTX @ _TLS-CTX>TCB 0= IF
            \ A completed attached disposition has already settled its TLS
            \ response.  Its retained seal can prove a reused TCB stale, so
            \ release only the old context instead of trapping it forever.
            _TCL-CTX @ _TLS-SERVER-DISPOSITION-COMPLETE? 0= IF
                TLS-E-TRANSPORT EXIT
            THEN
            _TCL-CTX @ _TSSE-SEALED-ABORT-TRY DUP IF
                TCP-ACCEPT-E-BUSY = IF
                    TLS-E-WOULD-BLOCK
                ELSE
                    TLS-E-TRANSPORT
                THEN
                EXIT
            THEN DROP
            0 _TCL-CTX @ TLS-CTX.TCB-GENERATION !
            0 _TCL-CTX @ TLS-CTX.TCB !
        ELSE
            _TCL-CTX @ _TLS-OWNER-CLOSE-TCB DUP IF
                TCP-ACCEPT-E-BUSY = IF
                    TLS-E-WOULD-BLOCK
                ELSE
                    TLS-E-TRANSPORT
                THEN
                EXIT
            THEN DROP
        THEN
    THEN
    _TCL-CTX @ _TLS-SERVER-PIN-RELEASE DUP IF
        _TLS-CREDENTIAL-IOR>TLS EXIT
    THEN DROP
    _TCL-CTX @ _TLS-SERVER-EMIT-UNION-WIPE
    _TCL-CTX @ _TLS-RX-WIPE-RAW
    _TCL-CTX @ (TLS-CTX-RELEASE)
    TLS-E-OK
;

: TLS-CLOSE-TRY ( ctx -- ior )
    TLS-OWNER-TRY IF DROP TLS-E-BUSY EXIT THEN
    DUP TLS-CTX-RAW-CALL? 0= IF
        DROP TLS-E-STATE _TLS-OWNER-RETURN EXIT
    THEN
    (TLS-CLOSE) _TLS-OWNER-RETURN ;

: TLS-CLOSE ( ctx -- ior )  TLS-CLOSE-TRY ;

\ --- TLS-ABORT ---
\ Reclaim the associated TCB immediately and wipe the complete context.
\ The only possible wire action is TCP-ABORT's cached-route RST; this word
\ never emits close_notify, resolves ARP, polls, or waits.
0 CONSTANT TLS-ABORT-S-LOCAL
1 CONSTANT TLS-ABORT-S-RST-SENT
2 CONSTANT TLS-ABORT-S-NONE
3 CONSTANT TLS-ABORT-S-BUSY

VARIABLE _TLA-CTX
VARIABLE _TLA-STATUS

: (TLS-ABORT)  ( ctx -- status )
    _TLA-CTX !
    _TLA-CTX @ TLS-CTX-MEMBER? 0= IF TLS-ABORT-S-BUSY EXIT THEN
    _TLA-CTX @ TLS-CTX-CLAIMED? 0= IF TLS-ABORT-S-NONE EXIT THEN
    _TLA-CTX @ _TLS-SERVER-DRIVER-ACTIVE? IF TLS-ABORT-S-BUSY EXIT THEN
    TLS-ABORT-S-NONE _TLA-STATUS !
    _TLA-CTX @ TLS-CTX.STATE @ TLSS-NONE <> IF
        TLS-ABORT-S-LOCAL _TLA-STATUS !
    THEN
    \ TCB authority is exact even if TLS state is only partly initialized.
    _TLA-CTX @ TLS-CTX.TCB @ 0<>
    _TLA-CTX @ TLS-CTX.TCB-GENERATION @ 0<> OR IF
        _TLA-CTX @ _TLS-CTX>TCB 0= IF
            \ Explicit abort may dismantle any raw sealed server phase.  A
            \ retained attached seal proves that a missing or reused child is
            \ no longer ours; socket-owned and zero-seal contexts do not get
            \ this stale-authority exception.
            _TLA-CTX @ _TLS-SERVER-SEALED-RAW? 0= IF
                TLS-ABORT-S-BUSY EXIT
            THEN
            _TLA-CTX @ _TSSE-SEALED-ABORT-TRY DUP IF
                DROP TLS-ABORT-S-BUSY EXIT
            THEN DROP
            0 _TLA-CTX @ TLS-CTX.TCB-GENERATION !
            0 _TLA-CTX @ TLS-CTX.TCB !
        ELSE
            _TLA-CTX @ _TLS-OWNER-ABORT-TCB DUP IF
                2DROP TLS-ABORT-S-BUSY EXIT
            THEN
            DROP TCP-ABORT-S-RST-SENT = IF
                TLS-ABORT-S-RST-SENT _TLA-STATUS !
            ELSE
                TLS-ABORT-S-LOCAL _TLA-STATUS !
            THEN
        THEN
    THEN
    \ Credential ownership is dismantled only after exact transport authority
    \ has been reclaimed: credentials must not disappear beneath a live peer.
    \ If unpin is busy, the context token and pin metadata remain retryable,
    \ although the exact TCB binding may already have been reclaimed above.
    _TLA-CTX @ _TLS-SERVER-PIN-RELEASE IF
        TLS-ABORT-S-BUSY EXIT
    THEN
    _TLA-CTX @ _TLS-SERVER-EMIT-UNION-WIPE
    _TLA-CTX @ _TLS-RX-WIPE-RAW
    _TLA-CTX @ (TLS-CTX-RELEASE)
    _TLA-STATUS @ ;

: TLS-ABORT ( ctx -- status )
    TLS-OWNER-TRY IF DROP TLS-ABORT-S-BUSY EXIT THEN
    DUP TLS-CTX-RAW-CALL? 0= IF
        DROP TLS-ABORT-S-BUSY TLS-OWNER-RELEASE EXIT
    THEN
    (TLS-ABORT) >R TLS-OWNER-RELEASE R> ;

\ Persistent lower-engine owners carry an address plus generation.  A terminal
\ step may already have revoked and released that incarnation, so cleanup
\ treats a generation mismatch as "the old operation is retired" and must
\ never run a generationless close/abort against the replacement.
VARIABLE _TLSX-CTX
VARIABLE _TLSX-GEN
VARIABLE _TLSX-RETIRED
VARIABLE _TLSX-IOR

: _TLSX-WIPE  ( -- )
    0 _TLSX-CTX ! 0 _TLSX-GEN ! 0 _TLSX-RETIRED ! 0 _TLSX-IOR ! ;

: _TLSX-CURRENT?  ( -- flag )
    _TLSX-CTX @ DUP TLS-CTX-MEMBER? 0= IF DROP 0 EXIT THEN
    DUP TLS-CTX-CLAIMED?
    SWAP TLS-CTX.GENERATION @ _TLSX-GEN @ = AND ;

: _TLSX-CLOSE-BODY  ( -- )
    _TLSX-CURRENT? 0= IF
        -1 _TLSX-RETIRED ! TLS-E-OK _TLSX-IOR ! EXIT
    THEN
    _TLSX-CTX @ TLS-CTX-RAW-CALL? 0= IF
        TLS-E-STATE _TLSX-IOR ! EXIT
    THEN
    _TLSX-CTX @ (TLS-CLOSE) DUP _TLSX-IOR !
    0= IF -1 _TLSX-RETIRED ! THEN ;

: _TLSX-ABORT-BODY  ( -- )
    _TLSX-CURRENT? 0= IF
        -1 _TLSX-RETIRED ! TLS-E-OK _TLSX-IOR ! EXIT
    THEN
    _TLSX-CTX @ TLS-CTX-RAW-CALL? 0= IF
        TLS-E-STATE _TLSX-IOR ! EXIT
    THEN
    _TLSX-CTX @ (TLS-ABORT)
    TLS-ABORT-S-BUSY = IF
        TLS-E-BUSY _TLSX-IOR !
    ELSE
        -1 _TLSX-RETIRED ! TLS-E-OK _TLSX-IOR !
    THEN ;

: _TLSX-RETURN  ( -- retired? ior )
    _TLSX-RETIRED @ _TLSX-IOR @ >R >R
    _TLSX-WIPE TLS-OWNER-RELEASE R> R> ;

: TLS-SERVER-CLOSE-EXACT-TRY  ( ctx generation -- retired? ior )
    OVER _TLS-PURE-CTX-MEMBER? 0= IF 2DROP 0 TLS-E-STATE EXIT THEN
    DUP 0= IF 2DROP 0 TLS-E-STATE EXIT THEN
    NET-TX-OWNER-DEPTH @ 0> _NET-TX-OWNER? AND IF
        2DROP 0 TLS-E-BUSY EXIT
    THEN
    _TC-LOCK-OWNER? IF 2DROP 0 TLS-E-BUSY EXIT THEN
    TLS-OWNER-DEPTH @ IF 2DROP 0 TLS-E-BUSY EXIT THEN
    TLS-OWNER-TRY IF 2DROP 0 TLS-E-BUSY EXIT THEN
    _TLSX-GEN ! _TLSX-CTX !
    ['] _TLSX-CLOSE-BODY CATCH ?DUP IF
        DROP _TSSE-OWNER-TO-ONE
        0 _TLSX-RETIRED ! TLS-E-TRANSPORT _TLSX-IOR !
    THEN
    _TLSX-RETURN ;

: TLS-ABORT-EXACT  ( ctx generation -- retired? ior )
    OVER _TLS-PURE-CTX-MEMBER? 0= IF 2DROP 0 TLS-E-STATE EXIT THEN
    DUP 0= IF 2DROP 0 TLS-E-STATE EXIT THEN
    NET-TX-OWNER-DEPTH @ 0> _NET-TX-OWNER? AND IF
        2DROP 0 TLS-E-BUSY EXIT
    THEN
    _TC-LOCK-OWNER? IF 2DROP 0 TLS-E-BUSY EXIT THEN
    TLS-OWNER-DEPTH @ IF 2DROP 0 TLS-E-BUSY EXIT THEN
    TLS-OWNER-TRY IF 2DROP 0 TLS-E-BUSY EXIT THEN
    _TLSX-GEN ! _TLSX-CTX !
    ['] _TLSX-ABORT-BODY CATCH ?DUP IF
        DROP _TSSE-OWNER-TO-ONE
        0 _TLSX-RETIRED ! TLS-E-TRANSPORT _TLSX-IOR !
    THEN
    _TLSX-RETURN ;

VARIABLE _TLCF-CTX

: (TLS-CLOSE-FINAL)  ( ctx -- ior )
    _TLCF-CTX !
    _TLCF-CTX @ TLS-CTX-CLAIMED? 0= IF TLS-E-OK EXIT THEN
    TCP-EXACT-WAIT-POLLS 0 DO
        _TLCF-CTX @ (TLS-CLOSE)
        DUP 0= IF UNLOOP EXIT THEN
        TLS-E-WOULD-BLOCK <> IF LEAVE THEN
        TCP-POLL NET-IDLE
    LOOP
    \ This API is for terminal ownership paths: if graceful progress cannot
    \ complete inside its existing bounded poll budget, reclaim rather than
    \ returning a live context that the caller is about to discard.
    TCP-EXACT-WAIT-POLLS 0 DO
        _TLCF-CTX @ (TLS-ABORT) DUP TLS-ABORT-S-BUSY <> IF
            DROP TLS-E-OK UNLOOP EXIT
        THEN
        DROP YIELD?
    LOOP
    TLS-E-BUSY ;

: TLS-CLOSE-FINAL  ( ctx -- ior )
    \ Terminal cleanup waits for the upper owner.  Zero has one meaning:
    \ graceful close or the abort fallback has disposed of the context.
    \ A nonzero return retains the context token for retry; abort fallback may
    \ already have reclaimed its transport before credential unpin reported busy.
    TLS-OWNER-ACQUIRE
    DUP TLS-CTX-RAW-CALL? 0= IF
        DROP TLS-OWNER-RELEASE TLS-E-STATE EXIT
    THEN
    ['] (TLS-CLOSE-FINAL) CATCH >R
    TLS-OWNER-RELEASE
    R> ?DUP IF THROW THEN ;

\ =====================================================================
\  §16.11  TLS 1.3 Connection API
\ =====================================================================
\
\  User-facing words for TLS connections.
\
\  TLS-CONNECT ( rip rport lport -- ctx | 0 )
\    Allocate TLS context, do TCP connect, run full TLS handshake.
\    Blocks until handshake completes or times out.
\  TLS-CONNECT-NAMED ( rip rport lport name-a name-u -- ctx | 0 )
\    As above, requiring one exact caller-provided ALPN ProtocolName.
\  TLS-CONNECT-ALPN ( rip rport lport profile -- ctx | 0 )
\    Temporary compatibility wrapper for NONE or HTTP/1.1 only.
\
\  TLS-SEND ( ctx addr len -- actual )
\    Encrypt and send application data.  (Alias for TLS-SEND-DATA.)
\
\  TLS-RECV ( ctx addr maxlen -- actual | -1 )
\    Receive and decrypt application data.  (Alias for TLS-RECV-DATA.)

\ -- TLS context allocator --
: (TLS-CTX-ALLOC) ( -- ctx | 0 )
    TLS-MAX-CTX 0 DO
        I TLS-CTX@ DUP TLS-CTX.STATE @ TLSS-NONE =
        OVER TLS-CTX.ROLE @ TLS-ROLE-NONE = AND
        OVER TLS-CTX.TCB @ 0= AND
        OVER TLS-CTX.TCB-GENERATION @ 0= AND
        OVER TLS-CTX.SOCKET-OWNER @ 0= AND
        OVER _TLS-SERVER-PINNED? 0= AND IF
            DUP (TLS-CTX-CLAIM) IF UNLOOP EXIT THEN
        THEN
        DROP
    LOOP 0 ;

: TLS-CTX-ALLOC ( -- ctx | 0 )
    TLS-OWNER-TRY IF 0 EXIT THEN
    (TLS-CTX-ALLOC) >R TLS-OWNER-RELEASE R> ;

\ -- One record of a client handshake --
\ TLS-CLIENT-RECORD ( ctx rec rlen -- a u status )
\   Classifies one record a client receives during its handshake, for
\   either driver: KDOS's TLS-CONNECT and Akashic's cooperative transport.
\   Status TLS-CREC-BYTES answers the handshake bytes the record carries,
\   for reassembly; TLS-CREC-SKIP a record that only moves the handshake
\   on, TLS 1.3's compatibility ChangeCipherSpec or TLS 1.2's
\   ChangeCipherSpec; TLS-CREC-FAILED a record the handshake refuses, with
\   0 0.  Until a ServerHello arrived, and in TLS 1.2 until the client's
\   flight, handshake records come in clear.  TLS 1.3 seals the rest of the
\   server's flight; TLS 1.2 seals only its Finished, after its
\   ChangeCipherSpec, which must not split a message.  Plaintext of a
\   sealed record lies in TLS-PLAIN-BUF until the caller wipes it.
0  CONSTANT TLS-CREC-BYTES
1  CONSTANT TLS-CREC-SKIP
-1 CONSTANT TLS-CREC-FAILED

VARIABLE _TCR-CTX
VARIABLE _TCR-REC
VARIABLE _TCR-LEN

: _TCR-FAIL  ( -- a u status )  0 0 TLS-CREC-FAILED ;

: _TCR-CLEAR  ( -- a u status )
    _TCR-REC @ C@ TLS-CT-HANDSHAKE <> IF _TCR-FAIL EXIT THEN
    _TCR-REC @ 5 + _TCR-LEN @ 5 - TLS-CREC-BYTES ;

\ A sealed record whose content must be handshake messages.
: _TCR-SEALED  ( -- a u status )
    TLS-PLAIN-WIPE
    _TCR-CTX @ _TCR-REC @ _TCR-LEN @ TLS-PLAIN-BUF (TLS-DECRYPT-RECORD)
    OVER TLS-CT-HANDSHAKE <> OVER 0= OR IF 2DROP _TCR-FAIL EXIT THEN
    NIP TLS-PLAIN-BUF SWAP TLS-CREC-BYTES ;

: (TLS-CLIENT-RECORD)  ( ctx rec rlen -- a u status )
    _TCR-LEN ! _TCR-REC ! _TCR-CTX !
    _TCR-LEN @ 5 < IF _TCR-FAIL EXIT THEN
    _TCR-CTX @ TLS-CTX.HS-STATE @
    DUP TLSH-CLIENT-HELLO-SENT = IF
        DROP
        \ A server may send its compatibility ChangeCipherSpec after a
        \ HelloRetryRequest, ahead of its second ServerHello (RFC 8446 D.4).
        _TCR-CTX @ TLS-CTX.HRR-SUITE @ IF
            _TCR-REC @ _TCR-LEN @ TLS-COMPAT-CCS? IF 0 0 TLS-CREC-SKIP EXIT THEN
        THEN
        _TCR-CLEAR EXIT
    THEN
    _TCR-CTX @ TLS-RECORD-12? IF
        DUP TLSH-12-SERVER-HELLO = OVER TLSH-12-CERT = OR
        OVER TLSH-12-KEY-EXCHANGE = OR IF DROP _TCR-CLEAR EXIT THEN
        DUP TLSH-12-FLIGHT-SENT = IF
            DROP TLS-HS-RBUF-LEN @ IF _TCR-FAIL EXIT THEN
            _TCR-CTX @ _TCR-REC @ _TCR-LEN @ TLS12-SERVER-CCS IF
                _TCR-FAIL EXIT
            THEN
            0 0 TLS-CREC-SKIP EXIT
        THEN
        TLSH-12-SERVER-CCS = IF _TCR-SEALED EXIT THEN
        _TCR-FAIL EXIT
    THEN
    \ TLS 1.3, after its ServerHello and before the server's Finished.
    DUP TLSH-SERVER-HELLO-RCVD < SWAP TLSH-CV-RCVD > OR IF _TCR-FAIL EXIT THEN
    _TCR-REC @ C@ TLS-CT-CCS = IF
        _TCR-REC @ _TCR-LEN @ TLS-COMPAT-CCS? IF
            0 0 TLS-CREC-SKIP
        ELSE
            _TCR-FAIL
        THEN EXIT
    THEN
    _TCR-REC @ C@ TLS-CT-APP-DATA <> IF _TCR-FAIL EXIT THEN
    _TCR-SEALED ;

: TLS-CLIENT-RECORD  ( ctx rec rlen -- a u status )
    TLS-OWNER-TRY IF 2DROP DROP _TCR-FAIL EXIT THEN
    (TLS-CLIENT-RECORD) >R >R >R TLS-OWNER-RELEASE R> R> R> ;

\ -- Process multiple HS messages from one decrypted record --
\   A single encrypted record may contain EncryptedExtensions,
\   Certificate, CertificateVerify, and Finished concatenated.
VARIABLE _TPMS-CTX
VARIABLE _TPMS-PTR
VARIABLE _TPMS-REM
VARIABLE _TPMS-TOTAL

: TLS-PROCESS-HS-MSGS ( ctx plain plen -- flag )
    _TPMS-REM !  _TPMS-PTR !  _TPMS-CTX !
    TLS-HS-RBUF-ERROR @ IF -1 EXIT THEN
    _TPMS-REM @ 0<
    TLS-HS-RBUF-LEN @ _TPMS-REM @ + TLS-HS-RBUF-MAX > OR IF
        -1 TLS-HS-RBUF-ERROR ! -1 EXIT
    THEN
    _TPMS-PTR @ TLS-HS-RBUF TLS-HS-RBUF-LEN @ + _TPMS-REM @ CMOVE
    _TPMS-REM @ TLS-HS-RBUF-LEN +!

    BEGIN TLS-HS-RBUF-LEN @ 4 >= WHILE
        TLS-HS-RBUF 1+ _BE24@ 4 + DUP _TPMS-TOTAL !
        TLS-HS-RBUF-MAX > IF -1 TLS-HS-RBUF-ERROR ! -1 EXIT THEN
        TLS-HS-RBUF-LEN @ _TPMS-TOTAL @ < IF 0 EXIT THEN
        _TPMS-CTX @ TLS-HS-RBUF _TPMS-TOTAL @ TLS-PROCESS-HS-MSG
        BEGIN DUP X509-PATH-PENDING = WHILE
            DROP _TPMS-CTX @ TLS-HS-RBUF _TPMS-TOTAL @ TLS-PROCESS-HS-MSG
        REPEAT
        0<> IF -1 TLS-HS-RBUF-ERROR ! -1 EXIT THEN
        TLS-HS-RBUF _TPMS-TOTAL @ + TLS-HS-RBUF
        TLS-HS-RBUF-LEN @ _TPMS-TOTAL @ - CMOVE
        _TPMS-TOTAL @ NEGATE TLS-HS-RBUF-LEN +!
    REPEAT
    0 ;

\ -- TLS-CONNECT --
VARIABLE _TLSC-CTX
VARIABLE _TLSC-TCB
VARIABLE _TLSC-RLEN
VARIABLE _TLSC-PRIOR      \ the handshake state before a record
VARIABLE _TLSC-NAME
VARIABLE _TLSC-NAME-LEN
VARIABLE _TLSC-HELLO
VARIABLE _TLSC-CH-ADDR
VARIABLE _TLSC-CH-LEN

: _TLSC-ABORT-TCB  ( -- flag )
    _TLSC-CTX @ ?DUP IF
        DUP TLS-CTX.TCB @ 0<>
        OVER TLS-CTX.TCB-GENERATION @ 0<> OR IF
            \ Handshake failure is terminal.  TLS already owns the upper lock,
            \ so wait for NET rather than losing the only live authority to a
            \ transient lock collision.
            _TLS-OWNER-ABORT-TCB-WAIT DUP IF
                DUP TCP-ACCEPT-E-STALE = IF
                    \ No reciprocal transport incarnation remains owned by
                    \ this context; clear only the stale local token.
                    2DROP
                    0 _TLSC-CTX @ TLS-CTX.TCB-GENERATION !
                    0 _TLSC-CTX @ TLS-CTX.TCB ! -1 EXIT
                THEN
                2DROP 0 EXIT
            THEN
            2DROP -1 EXIT
        THEN
        DROP
    THEN
    _TLSC-TCB @ ?DUP IF
        TCP-ABORT-TRY DUP IF 2DROP 0 EXIT THEN 2DROP
    THEN
    -1 ;

: _TLSC-FAIL ( -- 0 )
    \ A failed authenticated handshake is terminal, not graceful shutdown.
    \ Reclaim immediately so retained ClientHello/Finished data cannot lose
    \ its owner and later strand a TCPS-FAILED slot.
    _TLSC-ABORT-TCB IF
        _TLSC-CTX @ ?DUP IF
            DUP TLS-HANDSHAKE-SECRETS-WIPE
            DUP TLS-RX-WIPE (TLS-CTX-RELEASE)
        THEN
    THEN
    TLS-PLAIN-WIPE TLS-RBUF-RESET TLS-HS-RBUF-RESET TLS-TR-RESET
    0 _TLSC-TCB ! 0 _TLSC-CTX !
    0 _TLSC-CH-ADDR ! 0 _TLSC-CH-LEN ! 0 ;

: (TLS-CONNECT-NAMED-MODE) ( rip rport lport name-a name-u hello -- ctx | 0 )
    TLS-CONNECT-E-OK TLS-CONNECT-LAST-ERROR !
    _TLSC-HELLO ! _TLSC-NAME-LEN ! _TLSC-NAME !
    _TLSC-HELLO @ DUP TLS-HELLO-STANDARD < SWAP TLS-HELLO-HYBRID > OR IF
        TLS-CONNECT-E-CONFIG TLS-CONNECT-LAST-ERROR !
        2DROP DROP 0 EXIT
    THEN
    _TLSC-NAME-LEN @ DUP 0< SWAP TLS-ALPN-NAME-MAX > OR
    _TLSC-NAME-LEN @ 0> _TLSC-NAME @ 0= AND OR IF
        TLS-CONNECT-E-CONFIG TLS-CONNECT-LAST-ERROR !
        2DROP DROP 0 EXIT
    THEN
    TLS-SNI-LEN @ DUP 1 < SWAP TLS-SNI-HOST-CAPACITY > OR
    TLS-TRUST-COUNT @ 0= OR IF
        TLS-CONNECT-E-CONFIG TLS-CONNECT-LAST-ERROR !
        2DROP DROP 0 EXIT
    THEN
    0 _TLSC-CTX ! 0 _TLSC-TCB !
    >R >R >R
    \ 1. Allocate TLS context
    TLS-CTX-ALLOC DUP 0= IF
        TLS-CONNECT-E-ALLOC TLS-CONNECT-LAST-ERROR !
        R> R> R> 2DROP DROP EXIT
    THEN
    _TLSC-CTX !
    _TLSC-CTX @ TLS-RX-WIPE
    TLS-ROLE-CLIENT _TLSC-CTX @ TLS-CTX.ROLE !
    _TLSC-CTX @ _TLSC-NAME @ _TLSC-NAME-LEN @ TLS-ALPN-CONFIGURE IF
        TLS-CONNECT-E-CONFIG TLS-CONNECT-LAST-ERROR !
        R> R> R> 2DROP DROP _TLSC-FAIL EXIT
    THEN
    _TLSC-HELLO @ _TLSC-CTX @ TLS-CTX.HELLO-PROFILE !
    \ 2. Prepare ClientHello before opening TCP. Ephemeral key generation can
    \ be expensive on small targets; doing it after connect lets public peers
    \ expire an otherwise healthy idle connection.
    _TLSC-CTX @ TLS-BUILD-CLIENT-HELLO
    _TLSC-CH-LEN ! _TLSC-CH-ADDR !
    _TLSC-CH-LEN @ 0= IF
        TLS-CONNECT-E-CLIENT-HELLO TLS-CONNECT-LAST-ERROR !
        R> R> R> 2DROP DROP _TLSC-FAIL EXIT
    THEN
    \ 3. Open and attach TCP as one network transaction.  A failed lock
    \ admission cannot strand an ownerless SYN-SENT TCB.
    R> R> R> _TLSC-CTX @ TCP-CONNECT-ATTACH
    DUP IF
        TLS-CONNECT-E-TCP-OPEN TLS-CONNECT-LAST-ERROR !
        DROP 2DROP _TLSC-FAIL EXIT
    THEN
    DROP
    _TLSC-CTX @ TLS-CTX.TCB-GENERATION !
    DUP _TLSC-TCB ! _TLSC-CTX @ TLS-CTX.TCB !
    \ 4. Wait for TCP established
    _TLSC-TCB @ 50 TCP-WAIT-ESTABLISHED 0= IF
        TLS-CONNECT-E-TCP-ESTABLISH TLS-CONNECT-LAST-ERROR !
        _TLSC-FAIL EXIT
    THEN
    \ 5. Send the prepared ClientHello immediately.
    _TLSC-CTX @ _TLSC-CH-ADDR @ _TLSC-CH-LEN @
    TCP-EXACT-WAIT-POLLS _TLS-OWNER-SEND-EXACT-WAIT
    _TLSC-CH-LEN @ <> IF
        TLS-CONNECT-E-CLIENT-SEND TLS-CONNECT-LAST-ERROR !
        _TLSC-FAIL EXIT
    THEN
    \ 6. Init record reassembly buffer & wait for the server's flight
    TLS-RBUF-RESET
    _TLSC-TCB @ 100 TCP-WAIT-RX 0= IF
        TLS-CONNECT-E-SERVER-WAIT TLS-CONNECT-LAST-ERROR !
        _TLSC-FAIL EXIT
    THEN
    \ 7. The server's flight, one record at a time (TLS-CLIENT-RECORD),
    \ until TLS 1.3 needs only the client's Finished or TLS 1.2 is complete.
    \ TLS 1.2's own flight goes out once ServerHelloDone arrived.
    BEGIN
        _TLSC-CTX @ TLS-CTX.HS-STATE @ DUP TLSH-SERVER-FINISHED <>
        SWAP TLSH-APPLICATION-READY <> AND
    WHILE
        _TLSC-CTX @ TLS-CTX.HS-STATE @ TLSH-12-FLIGHT-DUE = IF
            _TLSC-CTX @ TLS-SEND-REC TLS12-CLIENT-FLIGHT
            DUP 0= IF
                TLS-CONNECT-E-FINISHED TLS-CONNECT-LAST-ERROR !
                DROP _TLSC-FAIL EXIT
            THEN
            DUP _TLSC-RLEN !
            _TLSC-CTX @ TLS-SEND-REC ROT
            TCP-EXACT-WAIT-POLLS _TLS-OWNER-SEND-EXACT-WAIT
            _TLSC-RLEN @ <> IF
                TLS-CONNECT-E-FINISHED TLS-CONNECT-LAST-ERROR !
                _TLSC-FAIL EXIT
            THEN
        ELSE _TLSC-CTX @ TLS-CTX.HS-STATE @ TLSH-CH2-DUE = IF
            \ A HelloRetryRequest asked for the second ClientHello.
            _TLSC-CTX @ TLS-HELLO-RETRY DUP _TLSC-RLEN !
            _TLSC-CTX @ -ROT TCP-EXACT-WAIT-POLLS _TLS-OWNER-SEND-EXACT-WAIT
            _TLSC-RLEN @ <> IF
                TLS-CONNECT-E-CLIENT-SEND TLS-CONNECT-LAST-ERROR !
                _TLSC-FAIL EXIT
            THEN
            _TLSC-CTX @ TLS-HELLO-RETRY-SENT
        ELSE
            _TLSC-CTX @ TLS-CTX.HS-STATE @ _TLSC-PRIOR !
            _TLSC-TCB @ 100 TCP-WAIT-RX 0= IF
                TLS-CONNECT-E-HANDSHAKE-WAIT TLS-CONNECT-LAST-ERROR !
                _TLSC-FAIL EXIT
            THEN
            _TLSC-CTX @ TLS-OWNER-READ-RECORD
            DUP 0= IF
                TLS-CONNECT-E-HANDSHAKE-RECORD TLS-CONNECT-LAST-ERROR !
                DROP _TLSC-FAIL EXIT
            THEN
            _TLSC-RLEN !
            \ A record in clear carries its bytes in TLS-RECV-REC: they are
            \ taken before the record is consumed.
            _TLSC-CTX @ TLS-RECV-REC _TLSC-RLEN @ TLS-CLIENT-RECORD
            DUP TLS-CREC-FAILED = IF
                TLS-CONNECT-E-HANDSHAKE-RECORD TLS-CONNECT-LAST-ERROR !
                DROP 2DROP TLS-PLAIN-WIPE _TLSC-FAIL EXIT
            THEN
            TLS-CREC-SKIP = IF
                2DROP
            ELSE
                _TLSC-CTX @ -ROT TLS-PROCESS-HS-MSGS IF
                    TLS-CONNECT-E-HANDSHAKE-PROCESS TLS-CONNECT-LAST-ERROR !
                    TLS-PLAIN-WIPE _TLSC-FAIL EXIT
                THEN
            THEN
            _TLSC-RLEN @ TLS-RBUF-CONSUME
            TLS-PLAIN-WIPE
            \ TLS 1.3 keeps nothing in clear behind its ServerHello or its
            \ HelloRetryRequest.
            _TLSC-PRIOR @ TLSH-CLIENT-HELLO-SENT =
            _TLSC-CTX @ TLS-CTX.HS-STATE @ DUP TLSH-SERVER-HELLO-RCVD =
            SWAP TLSH-CH2-DUE = OR AND
            TLS-HS-RBUF-LEN @ 0<> AND IF
                TLS-CONNECT-E-SERVER-PROCESS TLS-CONNECT-LAST-ERROR !
                _TLSC-FAIL EXIT
            THEN
        THEN THEN
    REPEAT
    TLS-HS-RBUF-ERROR @ TLS-HS-RBUF-LEN @ 0<> OR IF
        TLS-CONNECT-E-HANDSHAKE-RECORD TLS-CONNECT-LAST-ERROR !
        _TLSC-FAIL EXIT
    THEN
    \ 8. TLS 1.3 sends its Finished and installs its application keys;
    \ TLS 1.2 sent its Finished with its flight.
    _TLSC-CTX @ TLS-CTX.HS-STATE @ TLSH-SERVER-FINISHED = IF
        _TLSC-CTX @  TLS-SEND-REC  TLS-HANDSHAKE-COMPLETE
        DUP 0= IF
            TLS-CONNECT-E-FINISHED TLS-CONNECT-LAST-ERROR !
            DROP _TLSC-FAIL EXIT
        THEN
        DUP _TLSC-RLEN !
        _TLSC-CTX @  TLS-SEND-REC  ROT
        TCP-EXACT-WAIT-POLLS _TLS-OWNER-SEND-EXACT-WAIT
        _TLSC-RLEN @ <> IF
            TLS-CONNECT-E-FINISHED TLS-CONNECT-LAST-ERROR !
            _TLSC-FAIL EXIT
        THEN
    THEN
    \ 9. Publish the connection.
    _TLSC-CTX @ TLS-HANDSHAKE-PUBLISH IF
        TLS-CONNECT-E-AUTH TLS-CONNECT-LAST-ERROR !
        _TLSC-FAIL EXIT
    THEN
    TLS-RBUF-RESET
    _TLSC-CTX @ TLS-CTX.STATE @ TLSS-ESTABLISHED <>
    _TLSC-CTX @ TLS-CTX.PEER-AUTH @ 1 <> OR IF
        TLS-CONNECT-E-AUTH TLS-CONNECT-LAST-ERROR !
        _TLSC-FAIL EXIT
    THEN
    \ 10. Return context
    _TLSC-CTX @
;

: TLS-CONNECT-NAMED-MODE ( rip rport lport name-a name-u hello -- ctx | 0 )
    TLS-OWNER-TRY IF
        TLS-CONNECT-E-BUSY TLS-CONNECT-LAST-ERROR !
        2DROP 2DROP 2DROP 0 EXIT
    THEN
    (TLS-CONNECT-NAMED-MODE)
    >R TLS-OWNER-RELEASE R> ;

\ TLS-CONNECT-NAMED ( rip rport lport name-a name-u -- ctx | 0 )
\   Connect using one exact, caller-provided required ALPN ProtocolName.
\   Zero length intentionally makes no ALPN offer.  The name is copied into
\   the allocated context before ClientHello construction.
: TLS-CONNECT-NAMED ( rip rport lport name-a name-u -- ctx | 0 )
    TLS-HELLO-STANDARD TLS-CONNECT-NAMED-MODE ;

: TLS-CONNECT-HYBRID-NAMED ( rip rport lport name-a name-u -- ctx | 0 )
    TLS-HELLO-HYBRID TLS-CONNECT-NAMED-MODE ;

\ Temporary migration bridge for the current HTTP caller.  The generic named
\ entry points above are the production contract; no new protocol enum is to
\ be added here.
VARIABLE _TLSCP-RIP
VARIABLE _TLSCP-RPORT
VARIABLE _TLSCP-LPORT
VARIABLE _TLSCP-PROFILE
VARIABLE _TLSCP-HELLO

: _TLSCP-RETURN ( ctx -- ctx )
    >R TLS-OWNER-RELEASE R> ;

: TLS-CONNECT-MODE ( rip rport lport profile hello -- ctx | 0 )
    TLS-OWNER-TRY IF
        TLS-CONNECT-E-BUSY TLS-CONNECT-LAST-ERROR !
        2DROP 2DROP DROP 0 EXIT
    THEN
    _TLSCP-HELLO ! _TLSCP-PROFILE ! _TLSCP-LPORT !
    _TLSCP-RPORT ! _TLSCP-RIP !
    _TLSCP-PROFILE @ TLS-ALPN-NONE = IF
        _TLSCP-RIP @ _TLSCP-RPORT @ _TLSCP-LPORT @ 0 0
        _TLSCP-HELLO @ (TLS-CONNECT-NAMED-MODE) _TLSCP-RETURN EXIT
    THEN
    _TLSCP-PROFILE @ TLS-ALPN-HTTP11 <> IF
        TLS-CONNECT-E-CONFIG TLS-CONNECT-LAST-ERROR ! 0 _TLSCP-RETURN EXIT
    THEN
    _TLSCP-RIP @ _TLSCP-RPORT @ _TLSCP-LPORT @
    TLS-ALPN-HTTP11-NAME /TLS-ALPN-HTTP11-NAME _TLSCP-HELLO @
    (TLS-CONNECT-NAMED-MODE)
    DUP IF
        TLS-ALPN-HTTP11 OVER TLS-CTX.ALPN-PROFILE !
        TLS-ALPN-HTTP11 OVER TLS-CTX.ALPN-NEGOTIATED !
    THEN _TLSCP-RETURN ;

: TLS-CONNECT-ALPN ( rip rport lport profile -- ctx | 0 )
    TLS-HELLO-STANDARD TLS-CONNECT-MODE ;

: TLS-CONNECT-HYBRID-ALPN ( rip rport lport profile -- ctx | 0 )
    TLS-HELLO-HYBRID TLS-CONNECT-MODE ;

: TLS-CONNECT ( rip rport lport -- ctx | 0 )
    TLS-ALPN-NONE TLS-CONNECT-ALPN ;

: TLS-CONNECT-HYBRID ( rip rport lport -- ctx | 0 )
    TLS-ALPN-NONE TLS-CONNECT-HYBRID-ALPN ;

\ -- TLS-SEND / TLS-RECV convenience aliases --
: TLS-SEND ( ctx addr len -- actual )  TLS-SEND-DATA ;
: TLS-RECV ( ctx addr maxlen -- actual | -1 )  TLS-RECV-DATA ;

\ =====================================================================
\  §17  Socket API
\ =====================================================================
\
\  BSD-style socket abstraction over TCP and TLS.
\
\  Socket descriptor table: 2× /TCP-MAX-CONN slots (dynamic).
\  Each socket is 344 bytes.  The common authority header is followed by one
\  protocol-bounded secure-listener policy; ordinary descriptors leave that
\  tail zero.  Keeping policy beside its listener avoids a hidden fixed pool.
\    +0   STATE      8    0=FREE 1=TCP 2=TLS 3=LISTENING 4=ACCEPTED
\                          5=CONNECTING (private in-progress reservation)
\    +8   TCB/CTX    8    TCB pointer (TCP) or TLS-CTX pointer (TLS)
\    +16  LOCAL-PORT 8    Local port number
\    +24  FLAGS      8    Bit0: TLS mode
\    +32  HANDLE-GEN 8    exact TCB or TLS-context generation for HANDLE
\    +40  POLICY-STATE 8  secure-listener policy lifecycle
\    +48  CRED-H1      8  pinned credential handle
\    +56  CRED-GEN     8  exact credential generation
\    +64  EARLY-BUDGET 8  rejected-0RTT wire budget
\    +72  TIMEOUT-MS   8  handshake and terminal-progress deadline
\    +80  ALPN-LEN     8  copied ProtocolName length (0..255)
\    +88  ALPN       256  copied ProtocolName plus one zero pad byte
\
\  API:
\    SOCKET     ( type -- sd | -1 )   type: 0=TCP, 1=TLS
\    BIND       ( sd port -- ior )
\    LISTEN     ( sd -- ior )
\    TLS-LISTEN ( sd cred-h1 cred-gen alpn-a alpn-u early-budget timeout-ms
\                 -- listener-h1 listener-gen ior )
\    SOCK-ACCEPT ( sd -- new-sd | -1 )
\    CONNECT    ( sd rip rport -- ior )
\    SEND       ( sd addr len -- actual )
\    RECV       ( sd addr maxlen -- actual )
\    CLOSE      ( sd -- ior )

\ --- Socket Constants ---
344 CONSTANT /SOCK
32 VALUE SOCK-MAX                 \ set by NET-TABLES-INIT (2× /TCP-MAX-CONN)

0 CONSTANT SOCKST-FREE
1 CONSTANT SOCKST-TCP
2 CONSTANT SOCKST-TLS
3 CONSTANT SOCKST-LISTENING
4 CONSTANT SOCKST-ACCEPTED
5 CONSTANT SOCKST-CONNECTING

0 CONSTANT SOCK-TYPE-TCP
1 CONSTANT SOCK-TYPE-TLS

0 CONSTANT SOCK-TLS-POLICY-NONE
1 CONSTANT SOCK-TLS-POLICY-LIVE
2 CONSTANT SOCK-TLS-POLICY-CLOSING

\ --- Socket Descriptor Table (dynamic, XMEM-backed) ---
VARIABLE SOCK-TABLE   0 SOCK-TABLE !

: SOCK-TABLE-SETUP  ( -- )
    SOCK-TABLE @ IF NET-E-TABLES-INITIALIZED THROW THEN
    /SOCK SOCK-MAX *
    XMEM? IF XMEM-ALLOT ELSE DUP ?DICT-ROOM HERE SWAP ALLOT THEN
    DUP SOCK-TABLE !
    /SOCK SOCK-MAX * 0 FILL ;

\ (deferred to NET-TABLES-INIT below)

\ =====================================================================
\  NET-TABLES-INIT — compute connection limits from available XMEM
\ =====================================================================
\  Sizes /TCP-MAX-CONN dynamically so the network stack uses as much
\  XMEM as is available (up to 256 connections).  The standard loader
\  requires XMEM; a manually loaded no-XMEM build must fit one complete
\  table set in Bank 0 and is not a qualified deployment profile.
\
\  Budget: we reserve up to 25% of XMEM for networking tables.
\    Logical cost = /TCB + /TLS-CTX + /TLS-RX-WORKSPACE
\                 + 2×/SOCK = 238520 bytes per connection.
\    XMEM normalizes each table allocation independently to 16 bytes, so
\    capacity uses the exact aggregate rather than flooring this quotient.
\
\  Called once at load time.

/TCB /TLS-CTX + /TLS-RX-WORKSPACE + /SOCK 2 * +
CONSTANT /NET-CONN-LOGICAL

: NET-XMEM-TABLE-BYTES  ( connections -- bytes )
    DUP /TCB * _XMEM-NORMALIZE-SIZE
    OVER /TLS-CTX * _XMEM-NORMALIZE-SIZE +
    OVER /TLS-RX-WORKSPACE * _XMEM-NORMALIZE-SIZE +
    SWAP 2 * /SOCK * _XMEM-NORMALIZE-SIZE + ;

: NET-XMEM-CAPACITY  ( budget -- connections )
    DUP /NET-CONN-LOGICAL / 256 MIN
    BEGIN
        DUP NET-XMEM-TABLE-BYTES 2 PICK >
    WHILE
        1-
    REPEAT
    NIP ;

: NET-TABLES-INIT  ( -- )
    TCP-TCBS @ TLS-CTXS @ OR TLS-RX-WORKSPACES @ OR SOCK-TABLE @ OR IF
        NET-E-TABLES-INITIALIZED THROW
    THEN
    XMEM? IF
        XMEM-FREE                      ( avail )
        4 /                            ( 25% of XMEM )
        NET-XMEM-CAPACITY
        DUP 1 < ABORT" Insufficient XMEM for network tables"
    ELSE
        /NET-CONN-LOGICAL ?DICT-ROOM
        1                              ( one complete Bank-0 workspace )
    THEN
    DUP  TO /TCP-MAX-CONN
    DUP  TO TLS-MAX-CTX
    2 *  TO SOCK-MAX                   ( 2× connections for listeners )
    TCP-TCBS-SETUP
    TLS-CTXS-SETUP
    TLS-RX-WORKSPACES-SETUP
    SOCK-TABLE-SETUP
    TCP-INIT-ALL
    \ Protect network tables from XMEM-RESET
    XMEM? IF XMEM-HERE @ XMEM-FLOOR ! THEN
;

NET-TABLES-INIT

: SOCK-N ( n -- addr )  /SOCK * SOCK-TABLE @ + ;
: SOCK.STATE      ( sd -- addr )           ;
: SOCK.HANDLE     ( sd -- addr )   8  + ;
: SOCK.LOCAL-PORT ( sd -- addr )   16 + ;
: SOCK.FLAGS      ( sd -- addr )   24 + ;
: SOCK.HANDLE-GEN ( sd -- addr )   32 + ;
: SOCK.TLS-POLICY-STATE ( sd -- addr ) 40 + ;
: SOCK.TLS-CRED-H1      ( sd -- addr ) 48 + ;
: SOCK.TLS-CRED-GEN     ( sd -- addr ) 56 + ;
: SOCK.TLS-EARLY-BUDGET ( sd -- addr ) 64 + ;
: SOCK.TLS-TIMEOUT-MS   ( sd -- addr ) 72 + ;
: SOCK.TLS-ALPN-LEN     ( sd -- addr ) 80 + ;
: SOCK.TLS-ALPN         ( sd -- addr ) 88 + ;

: SOCK-MEMBER?  ( sd -- flag )
    SOCK-TABLE @ DUP 0= IF 2DROP 0 EXIT THEN
    2DUP U< IF 2DROP 0 EXIT THEN
    - DUP /SOCK MOD 0= SWAP /SOCK SOCK-MAX * U< AND ;

\ Clear descriptor payload first and publish FREE last.  Allocation can never
\ observe a reusable slot while an earlier lifecycle operation is wiping it.
: SOCK-RELEASE  ( sd -- )
    DUP 8 + /SOCK 8 - 0 FILL
    SOCKST-FREE SWAP SOCK.STATE ! ;

: SOCK-TCB@  ( sd -- tcb | 0 )
    DUP SOCK-MEMBER? 0= IF DROP 0 EXIT THEN
    DUP SOCK.HANDLE @ DUP 0= IF NIP EXIT THEN
    DUP TCB-MEMBER? 0= IF 2DROP 0 EXIT THEN
    DUP 2 PICK SOCK.HANDLE-GEN @ 3 PICK TCB-ATTACHED-TO? 0= IF
        2DROP 0 EXIT
    THEN
    NIP ;

VARIABLE _STOR-TCB
VARIABLE _STOR-GEN
VARIABLE _STOR-OWNER

: (TCP-OWNER-RX-READY?)  ( tcb generation owner -- flag ior )
    _STOR-OWNER ! _STOR-GEN ! _STOR-TCB !
    _STOR-TCB @ TCB-MEMBER? 0= IF 0 TCP-ACCEPT-E-STALE EXIT THEN
    _STOR-TCB @ _STOR-GEN @ _STOR-OWNER @ TCB-ATTACHED-TO? 0= IF
        0 TCP-ACCEPT-E-STALE EXIT
    THEN
    _STOR-TCB @ TCB.RX-COUNT @ 0>
    _STOR-TCB @ TCB.STATE @ DUP TCPS-CLOSE-WAIT =
    SWAP TCPS-FAILED = OR OR
    0 ;

: TCP-OWNER-RX-READY?  ( tcb generation owner -- flag ior )
    NET-TX-TRY IF 2DROP DROP 0 TCP-ACCEPT-E-BUSY EXIT THEN
    ['] (TCP-OWNER-RX-READY?) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ --- SOCKET ( type -- sd | -1 ) ---
\ Allocate a new socket descriptor.
VARIABLE _SOK-TYPE

: (SOCKET)  ( type -- sd | -1 )
    _SOK-TYPE !
    SOCK-MAX 0 DO
        I SOCK-N SOCK.STATE @ SOCKST-FREE = IF
            I SOCK-N /SOCK 0 FILL
            _SOK-TYPE @ 1 AND I SOCK-N SOCK.FLAGS !
            _SOK-TYPE @ 1 AND IF SOCKST-TLS ELSE SOCKST-TCP THEN
            I SOCK-N SOCK.STATE !
            I SOCK-N UNLOOP EXIT
        THEN
    LOOP -1 ;

: SOCKET  ( type -- sd | -1 )
    NET-TX-TRY IF DROP -1 EXIT THEN
    ['] (SOCKET) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ --- BIND ( sd port -- ior ) ---
VARIABLE _SBIND-SD
VARIABLE _SBIND-PORT

: (BIND) ( sd port -- ior )
    _SBIND-PORT ! _SBIND-SD !
    _SBIND-SD @ SOCK-MEMBER? 0= IF -1 EXIT THEN
    _SBIND-SD @ SOCK.STATE @ DUP SOCKST-TCP = SWAP SOCKST-TLS = OR 0= IF
        -1 EXIT
    THEN
    _SBIND-SD @ SOCK.HANDLE @ 0<>
    _SBIND-SD @ SOCK.HANDLE-GEN @ 0<> OR IF -1 EXIT THEN
    _SBIND-PORT @ _SBIND-SD @ SOCK.LOCAL-PORT ! 0 ;

: BIND ( sd port -- ior )
    NET-TX-TRY IF 2DROP -1 EXIT THEN
    ['] (BIND) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ --- LISTEN ( sd -- ior ) ---
\ Move to LISTENING state, open TCP passive listener.
VARIABLE _SLSN-SD
VARIABLE _SLSN-TCB
VARIABLE _SLSN-GEN

: (LISTEN) ( sd -- ior )
    _SLSN-SD !
    _SLSN-SD @ SOCK-MEMBER? 0= IF -1 EXIT THEN
    \ A TLS-marked listener is not a plaintext listener with a copied flag.
    \ Secure listeners are configured only through TLS-LISTEN; this generic
    \ entry deliberately remains TCP-only.
    _SLSN-SD @ SOCK.STATE @ SOCKST-TCP <>
    _SLSN-SD @ SOCK.FLAGS @ 1 AND 0<> OR IF -1 EXIT THEN
    _SLSN-SD @ SOCK.HANDLE @ 0<>
    _SLSN-SD @ SOCK.HANDLE-GEN @ 0<> OR IF -1 EXIT THEN
    _SLSN-SD @ SOCK.LOCAL-PORT @ (TCP-LISTEN)
    DUP 0= IF DROP -1 EXIT THEN
    DUP _SLSN-TCB !
    _SLSN-SD @ (TCP-ATTACH) DUP IF
        2DROP _SLSN-TCB @ (TCP-ABORT) DROP -1 EXIT
    THEN
    DROP _SLSN-GEN !
    _SLSN-TCB @ _SLSN-SD @ SOCK.HANDLE !
    _SLSN-GEN @ _SLSN-SD @ SOCK.HANDLE-GEN !
    SOCKST-LISTENING _SLSN-SD @ SOCK.STATE !
    0
;

: LISTEN ( sd -- ior )
    NET-TX-TRY IF DROP -1 EXIT THEN
    ['] (LISTEN) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ --- SOCK-ACCEPT ( sd -- new-sd | -1 ) ---
\ Dequeue a completed connection from the listener's accept queue.
\ The listener TCB stays in LISTEN — no re-open needed.
VARIABLE _SACC-SD
VARIABLE _SACC-TCB
VARIABLE _SACC-GEN
VARIABLE _SACC-NEW-SD

: (SOCK-ACCEPT) ( sd -- new-sd | -1 )
    _SACC-SD !
    _SACC-SD @ SOCK-MEMBER? 0= IF -1 EXIT THEN
    _SACC-SD @ SOCK.STATE @ SOCKST-LISTENING <> IF -1 EXIT THEN
    \ Defense in depth for a descriptor whose flag was corrupted after a
    \ valid TCP LISTEN.  Refuse before dequeuing or exposing its child TCB.
    _SACC-SD @ SOCK.FLAGS @ 1 AND IF -1 EXIT THEN
    _SACC-SD @ SOCK-TCB@ DUP 0= IF DROP -1 EXIT THEN
    _SACC-TCB !
    \ Reserve the descriptor before consuming the queue head.
    _SACC-SD @ SOCK.FLAGS @ 1 AND (SOCKET)
    DUP -1 = IF EXIT THEN _SACC-NEW-SD !
    _SACC-TCB @ _SACC-SD @ SOCK.HANDLE-GEN @ _SACC-SD @
    _SACC-NEW-SD @ (TCP-ACCEPT-CLAIM)
    DUP IF
        DROP 2DROP _SACC-NEW-SD @ SOCK-RELEASE -1 EXIT
    THEN
    DROP _SACC-GEN ! _SACC-TCB !
    _SACC-TCB @ _SACC-NEW-SD @ SOCK.HANDLE !
    _SACC-GEN @ _SACC-NEW-SD @ SOCK.HANDLE-GEN !
    SOCKST-ACCEPTED _SACC-NEW-SD @ SOCK.STATE !
    _SACC-SD @ SOCK.LOCAL-PORT @ _SACC-NEW-SD @ SOCK.LOCAL-PORT !
    _SACC-NEW-SD @
;

: SOCK-ACCEPT ( sd -- new-sd | -1 )
    NET-TX-TRY IF DROP -1 EXIT THEN
    ['] (SOCK-ACCEPT) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

: (SOCK-CONNECT-CLAIM)  ( sd -- original-state | -1 )
    DUP SOCK-MEMBER? 0= IF DROP -1 EXIT THEN
    DUP SOCK.HANDLE @ 0<>
    OVER SOCK.HANDLE-GEN @ 0<> OR IF DROP -1 EXIT THEN
    DUP SOCK.STATE @ DUP SOCKST-TCP = SWAP SOCKST-TLS = OR 0= IF
        DROP -1 EXIT
    THEN
    DUP SOCK.STATE @ SWAP SOCKST-CONNECTING SWAP SOCK.STATE ! ;

: SOCK-CONNECT-CLAIM  ( sd -- original-state | -1 )
    NET-TX-TRY IF DROP -1 EXIT THEN
    ['] (SOCK-CONNECT-CLAIM) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

VARIABLE _SCON-RB-SD
VARIABLE _SCON-RB-STATE

: (SOCK-CONNECT-ROLLBACK)  ( sd original-state -- )
    _SCON-RB-STATE ! _SCON-RB-SD !
    _SCON-RB-SD @ SOCK.STATE @ SOCKST-CONNECTING = IF
        _SCON-RB-STATE @ _SCON-RB-SD @ SOCK.STATE !
    THEN ;

: SOCK-CONNECT-ROLLBACK  ( sd original-state -- )
    NET-TX-ACQUIRE
    ['] (SOCK-CONNECT-ROLLBACK) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ Cooperative callers use the same rollback body without waiting for NET.
: SOCK-CONNECT-ROLLBACK-TRY  ( sd original-state -- ior )
    NET-TX-TRY IF 2DROP TCP-ACCEPT-E-BUSY EXIT THEN
    ['] (SOCK-CONNECT-ROLLBACK) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN
    0 ;

VARIABLE _SCON-PUB-SD
VARIABLE _SCON-PUB-STATE
VARIABLE _SCON-PUB-HANDLE
VARIABLE _SCON-PUB-GEN

: (SOCK-CONNECT-PUBLISH)  ( sd original-state handle generation -- flag )
    _SCON-PUB-GEN ! _SCON-PUB-HANDLE !
    _SCON-PUB-STATE ! _SCON-PUB-SD !
    _SCON-PUB-SD @ SOCK-MEMBER? 0= IF 0 EXIT THEN
    _SCON-PUB-STATE @ SOCKST-TCP <> IF 0 EXIT THEN
    _SCON-PUB-HANDLE @ TCB-MEMBER? 0= IF 0 EXIT THEN
    _SCON-PUB-SD @ SOCK.STATE @ SOCKST-CONNECTING =
    _SCON-PUB-SD @ SOCK.FLAGS @ 1 AND 0= AND
    _SCON-PUB-SD @ SOCK.HANDLE @ 0= AND
    _SCON-PUB-SD @ SOCK.HANDLE-GEN @ 0= AND
    _SCON-PUB-HANDLE @ _SCON-PUB-GEN @ _SCON-PUB-SD @
    TCB-ATTACHED-TO? AND IF
        _SCON-PUB-HANDLE @ _SCON-PUB-SD @ SOCK.HANDLE !
        _SCON-PUB-GEN @ _SCON-PUB-SD @ SOCK.HANDLE-GEN !
        _SCON-PUB-HANDLE @ TCB.LOCAL-PORT @
        _SCON-PUB-SD @ SOCK.LOCAL-PORT !
        _SCON-PUB-STATE @ _SCON-PUB-SD @ SOCK.STATE ! -1
    ELSE
        0
    THEN ;

: SOCK-CONNECT-PUBLISH  ( sd original-state handle generation -- flag )
    NET-TX-ACQUIRE
    ['] (SOCK-CONNECT-PUBLISH) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ Descriptor kind is sampled under NET only for dispatch.  Each selected path
\ resolves and validates the descriptor again inside its complete authority
\ transaction, so this snapshot never authorizes I/O by itself.
: (SOCK-TLS?)  ( sd -- flag )
    DUP SOCK-MEMBER? 0= IF DROP 0 EXIT THEN
    DUP SOCK.STATE @ SOCKST-TLS =
    SWAP SOCK.FLAGS @ 1 AND 0<> AND ;

: SOCK-TLS?  ( sd -- flag )
    NET-TX-TRY IF DROP 0 EXIT THEN
    ['] (SOCK-TLS?) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

: (SOCK-TLS-LISTENER?)  ( sd -- flag )
    DUP SOCK-MEMBER? 0= IF DROP 0 EXIT THEN
    DUP SOCK.STATE @ SOCKST-LISTENING =
    OVER SOCK.FLAGS @ 1 AND 0<> AND
    SWAP SOCK.TLS-POLICY-STATE @ DUP SOCK-TLS-POLICY-LIVE =
    SWAP SOCK-TLS-POLICY-CLOSING = OR AND ;

: SOCK-TLS-LISTENER?  ( sd -- flag )
    \ Lifecycle dispatch requires a truthful kind snapshot: reporting false
    \ merely because NET is busy could route a secure listener through the
    \ plain teardown path and strand its credential pin.
    NET-TX-ACQUIRE
    ['] (SOCK-TLS-LISTENER?) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

VARIABLE _STLS-SD
VARIABLE _STLS-CTX
VARIABLE _STLS-GEN
VARIABLE _STLS-A
VARIABLE _STLS-U

\ Requires TLS owner and NET owner.  A TLS descriptor is authority only when
\ both tables name the same nonzero context incarnation and socket owner.
: (SOCK-TLS-RESOLVE)  ( sd -- ctx generation | 0 0 )
    _STLS-SD !
    _STLS-SD @ SOCK-MEMBER? 0= IF 0 0 EXIT THEN
    _STLS-SD @ SOCK.STATE @ SOCKST-TLS <>
    _STLS-SD @ SOCK.FLAGS @ 1 AND 0= OR IF 0 0 EXIT THEN
    _STLS-SD @ SOCK.HANDLE @ DUP TLS-CTX-MEMBER? 0= IF DROP 0 0 EXIT THEN
    _STLS-CTX !
    _STLS-SD @ SOCK.HANDLE-GEN @ DUP 0= IF DROP 0 0 EXIT THEN
    _STLS-GEN !
    _STLS-CTX @ _STLS-GEN @ _STLS-SD @ TLS-CTX-ATTACHED-TO? 0= IF
        0 0 EXIT
    THEN
    _STLS-CTX @ _STLS-GEN @ ;

: SOCK-TLS-RESOLVE  ( sd -- ctx generation | 0 0 )
    _TLS-OWNER? 0= IF DROP 0 0 EXIT THEN
    NET-TX-ACQUIRE
    ['] (SOCK-TLS-RESOLVE) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ Readiness and status probes may not block behind an unrelated network-table
\ owner.  TLS ownership still stabilizes the context/socket edge while this
\ brief NET transaction validates the reciprocal descriptor generation.
: _SOCK-TLS-RESOLVE-TRY  ( sd -- ctx generation ior )
    _TLS-OWNER? 0= IF DROP 0 0 TLS-E-BUSY EXIT THEN
    NET-TX-TRY IF DROP 0 0 TLS-E-BUSY EXIT THEN
    ['] (SOCK-TLS-RESOLVE) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN
    0 ;

\ Publish reciprocal TLS/socket authority as one TLS->NET transaction.  The
\ descriptor remains CONNECTING until every pointer and generation is durable.
: (SOCK-TLS-PUBLISH)  ( sd ctx -- flag )
    _STLS-CTX ! _STLS-SD !
    _STLS-SD @ SOCK-MEMBER? 0= IF 0 EXIT THEN
    _STLS-SD @ SOCK.STATE @ SOCKST-CONNECTING <>
    _STLS-SD @ SOCK.FLAGS @ 1 AND 0= OR IF 0 EXIT THEN
    _STLS-SD @ SOCK.HANDLE @ 0<>
    _STLS-SD @ SOCK.HANDLE-GEN @ 0<> OR IF 0 EXIT THEN
    _STLS-CTX @ TLS-CTX-MEMBER? 0= IF 0 EXIT THEN
    _STLS-CTX @ TLS-CTX.GENERATION @ DUP 0= IF DROP 0 EXIT THEN
    _STLS-GEN !
    _STLS-CTX @ TLS-CTX.SOCKET-OWNER @ 0<> IF 0 EXIT THEN
    _STLS-CTX @ TLS-CTX.STATE @ TLSS-ESTABLISHED <>
    _STLS-CTX @ TLS-CTX.PEER-AUTH @ 1 <> OR IF 0 EXIT THEN
    _STLS-CTX @ _TLS-CTX>TCB DUP 0= IF DROP 0 EXIT THEN
    TCB.LOCAL-PORT @ _STLS-SD @ SOCK.LOCAL-PORT !
    _STLS-SD @ _STLS-CTX @ TLS-CTX.SOCKET-OWNER !
    _STLS-CTX @ _STLS-SD @ SOCK.HANDLE !
    _STLS-GEN @ _STLS-SD @ SOCK.HANDLE-GEN !
    SOCKST-TLS _STLS-SD @ SOCK.STATE !
    -1 ;

: SOCK-TLS-PUBLISH  ( sd ctx -- flag )
    _TLS-OWNER? 0= IF 2DROP 0 EXIT THEN
    NET-TX-ACQUIRE
    ['] (SOCK-TLS-PUBLISH) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ The caller retains TLS ownership; ordinary NET contention is retryable.
: SOCK-TLS-PUBLISH-TRY  ( sd ctx -- published? ior )
    _TLS-OWNER? 0= IF 2DROP 0 TLS-E-BUSY EXIT THEN
    NET-TX-TRY IF 2DROP 0 TLS-E-BUSY EXIT THEN
    ['] (SOCK-TLS-PUBLISH) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN
    0 ;

\ Publish one successfully authenticated attached server context as a TLS
\ descriptor.  The complete transaction owns TLS -> credential -> NET, proves
\ exact child authority and descriptor capacity, then unpins and publishes
\ both sides of the socket edge.  BUSY/capacity failures leave the raw
\ authenticated context byte-for-byte retryable; stale transport authority
\ remains sealed and explicitly abortable.
VARIABLE _TSSP-CTX
VARIABLE _TSSP-CTX-GEN
VARIABLE _TSSP-SD
VARIABLE _TSSP-IOR
VARIABLE _TSSP-NET-HELD
VARIABLE _TSSP-CRED-HELD
VARIABLE _TSSP-COMMIT-STARTED
VARIABLE _TSSP-QUARANTINED-SD

: _TSSP-SCRATCH-WIPE  ( -- )
    0 _TSSP-CTX ! 0 _TSSP-CTX-GEN ! 0 _TSSP-SD !
    0 _TSSP-IOR ! 0 _TSSP-NET-HELD ! 0 _TSSP-CRED-HELD !
    0 _TSSP-COMMIT-STARTED ! ;

: _TSSP-BASE-VALID?  ( -- flag )
    _TSSP-CTX @ DUP _TLS-PURE-CTX-MEMBER? 0= IF DROP 0 EXIT THEN
    DUP TLS-CTX-CLAIMED? 0= IF DROP 0 EXIT THEN
    DUP TLS-CTX.GENERATION @ _TSSP-CTX-GEN @ =
    OVER TLS-CTX.ROLE @ TLS-ROLE-SERVER = AND
    OVER TLS-CTX.STATE @ TLSS-HANDSHAKE = AND
    OVER TLS-CTX.HS-STATE @ TLSH-APPLICATION-READY = AND
    OVER TLS-CTX.PEER-AUTH @ 1 = AND
    OVER TLS-CTX.ERROR @ TLS-E-OK = AND
    OVER TLS-CTX.SOCKET-OWNER @ 0= AND
    OVER TLS-CRYPTO-PROFILE TLS-CRYPTO-NONE <> AND
    OVER _TLS-SERVER-TRANSPORT-BOUND? AND
    OVER _TLS-SERVER-PINNED? AND
    OVER TLS-RXW.SERVER-META TSM.FLIGHT-PHASE + @
    TLS-SERVER-FLIGHT-COMPLETE = AND
    OVER TLS-RXW.SERVER-META TSM.TRANSCRIPT-PHASE + @
    TLS-SERVER-TRANSCRIPT-SERVER-FINISHED = AND
    OVER TLS-RXW.SERVER-EMIT-META TSE.PHASE + @
    TLS-SERVER-EMIT-PHASE-FINISHED = AND
    OVER TLS-RXW.SERVER-EMIT-META TSE.DRIVER-CLAIMED + @ 0= AND
    OVER TLS-RXW.SERVER-EMIT-META TSE.PENDING-STATE + @
    TLS-SERVER-PENDING-EMPTY = AND
    OVER TLS-RXW.SERVER-EMIT-META TSE.PENDING-LEN + @ 0= AND
    OVER TLS-RXW.SERVER-INGRESS-META TSI.STATE + @
    TLS-SERVER-INGRESS-COMPLETE = AND
    OVER TLS-RXW.SERVER-INGRESS-META TSI.EARLY-OPEN + @ 0= AND
    OVER TLS-CTX.RX-REC-LEN @ 0= AND
    OVER TLS-CTX.RX-REC-ERROR @ 0= AND
    OVER TLS-CTX.RX-HS-LEN @ 0= AND
    OVER TLS-CTX.RX-HS-ERROR @ 0= AND
    OVER _TSSE-SEAL-BOUND? AND
    SWAP DROP ;

: _TSSP-NET-VALID?  ( -- flag )
    _TSSP-BASE-VALID? 0= IF 0 EXIT THEN
    _TSSP-CTX @ _TLS-CTX>TCB 0<> ;

: _TSSP-SD-RELEASE  ( -- )
    _TSSP-SD @ DUP 0<> IF
        DUP SOCK-MEMBER? IF SOCK-RELEASE ELSE DROP THEN
    ELSE
        DROP
    THEN
    0 _TSSP-SD ! ;

: _TSSP-NET-RELEASE  ( -- )
    _TSSP-NET-HELD @ IF
        0 _TSSP-NET-HELD ! NET-TX-RELEASE
    THEN ;

: _TSSP-CRED-RELEASE  ( -- )
    _TSSP-CRED-HELD @ IF
        0 _TSSP-CRED-HELD ! _TC-UNLOCK
    THEN ;

: _TSSP-LOWER-RELEASE  ( -- )
    _TSSP-NET-RELEASE _TSSP-CRED-RELEASE ;

\ Once the credential lease is released, rollback is impossible.  This
\ locked body uses the already-held exact NET authority directly, so cleanup
\ cannot report ordinary lock contention after commit begins.
: _TSSP-COMMIT-RECLAIM?  ( -- flag )
    _TLS-OWNER? 0= _TSSP-CRED-HELD @ 0= OR
    _TSSP-NET-HELD @ 0= OR IF 0 EXIT THEN
    _TSSP-SD @ DUP SOCK-MEMBER? 0= IF DROP 0 EXIT THEN
    DUP SOCK.STATE @ SOCKST-CONNECTING <>
    OVER SOCK.HANDLE @ 0<> OR
    OVER SOCK.HANDLE-GEN @ 0<> OR IF DROP 0 EXIT THEN
    DROP
    _TSSP-CTX @ DUP TLS-CTX-MEMBER? 0= IF DROP 0 EXIT THEN
    DUP TLS-CTX-CLAIMED? 0= IF DROP 0 EXIT THEN
    DUP TLS-CTX.SOCKET-OWNER @ 0<> IF DROP 0 EXIT THEN
    DUP _TLS-SERVER-PINNED? IF DROP 0 EXIT THEN
    DUP _TLS-CTX>TCB 0= IF DROP 0 EXIT THEN
    DUP TLS-CTX.TCB @
    OVER TLS-CTX.TCB-GENERATION @
    2 PICK (TCP-OWNER-ABORT)
    DUP IF 2DROP DROP 0 EXIT THEN
    2DROP
    0 OVER TLS-CTX.TCB-GENERATION !
    0 OVER TLS-CTX.TCB !
    DUP _TLS-SERVER-EMIT-UNION-WIPE
    DUP _TLS-RX-WIPE-RAW
    (TLS-CTX-RELEASE) -1 ;

\ Any unexpected failure in the otherwise store-only publication tail aborts
\ the exact raw context before its private descriptor is reusable.  A broken
\ internal invariant instead quarantines CONNECTING: recycling that slot while
\ a partly published context might remain would turn a defensive path into an
\ ownership transfer bug.
: _TSSP-COMMIT-ABORT  ( ior -- )
    _TSSP-IOR !
    _TSSP-COMMIT-RECLAIM? IF
        0 _TSSP-COMMIT-STARTED !
        _TSSP-SD-RELEASE EXIT
    THEN
    _TSSP-SD @ _TSSP-QUARANTINED-SD !
    0 _TSSP-SD !
    0 _TSSP-COMMIT-STARTED !
    TLS-E-TRANSPORT _TSSP-IOR ! ;

: _TSSP-BODY  ( -- )
    0 _TSSP-SD ! TLS-E-OK _TSSP-IOR !
    _TSSP-BASE-VALID? 0= IF TLS-E-STATE _TSSP-IOR ! EXIT THEN
    _TC-LOCK-TRY DUP IF
        _TLS-CREDENTIAL-IOR>TLS _TSSP-IOR ! EXIT
    THEN DROP -1 _TSSP-CRED-HELD !
    NET-TX-TRY IF
        TLS-E-BUSY _TSSP-IOR ! _TSSP-CRED-RELEASE EXIT
    THEN
    -1 _TSSP-NET-HELD !
    _TSSP-NET-VALID? 0= IF
        TLS-E-TRANSPORT _TSSP-IOR ! _TSSP-LOWER-RELEASE EXIT
    THEN
    SOCK-TYPE-TLS (SOCKET) DUP -1 = IF
        DROP TLS-E-BUSY _TSSP-IOR ! _TSSP-LOWER-RELEASE EXIT
    THEN _TSSP-SD !
    _TSSP-SD @ (SOCK-CONNECT-CLAIM) SOCKST-TLS <> IF
        _TSSP-SD-RELEASE TLS-E-STATE _TSSP-IOR !
        _TSSP-LOWER-RELEASE EXIT
    THEN
    _TSSP-CTX @ _TLS-SERVER-PIN-RELEASE-LOCKED DUP IF
        _TLS-CREDENTIAL-IOR>TLS _TSSP-IOR !
        _TSSP-SD-RELEASE _TSSP-LOWER-RELEASE EXIT
    THEN
    DROP -1 _TSSP-COMMIT-STARTED !
    _TSSP-CTX @ (TLS-HANDSHAKE-PUBLISH) DUP IF
        _TSSP-COMMIT-ABORT _TSSP-LOWER-RELEASE EXIT
    THEN DROP
    _TSSP-SD @ _TSSP-CTX @ (SOCK-TLS-PUBLISH) 0= IF
        \ The reservation, context, and exact TCB were stable under this NET
        \ transaction, so failure is an internal contract breach.  Do not
        \ leave the now-established raw context reachable without a socket.
        TLS-E-STATE _TSSP-COMMIT-ABORT
    ELSE
        0 _TSSP-COMMIT-STARTED !
    THEN
    _TSSP-LOWER-RELEASE ;

: _TSSP-RECOVER  ( throw -- )
    DROP
    _TSSP-NET-HELD @ IF
        _TSSP-COMMIT-STARTED @ IF
            TLS-E-TRANSPORT _TSSP-COMMIT-ABORT
        ELSE
            _TSSP-SD-RELEASE
        THEN
    THEN
    _TSSP-LOWER-RELEASE
    0 _TSSP-SD ! TLS-E-TRANSPORT _TSSP-IOR ! ;

: _TSSP-RETURN  ( -- sd ior )
    _TSSP-SD @ _TSSP-IOR @ >R >R
    _TSSP-SCRATCH-WIPE TLS-OWNER-RELEASE
    R> R> ;

: TLS-SERVER-SOCKET-PUBLISH  ( ctx ctx-generation -- sd ior )
    OVER _TLS-PURE-CTX-MEMBER? 0= IF
        2DROP 0 TLS-E-STATE EXIT
    THEN
    DUP 0= IF 2DROP 0 TLS-E-STATE EXIT THEN
    NET-TX-OWNER-DEPTH @ 0> _NET-TX-OWNER? AND IF
        2DROP 0 TLS-E-BUSY EXIT
    THEN
    _TC-LOCK-OWNER? IF 2DROP 0 TLS-E-BUSY EXIT THEN
    TLS-OWNER-DEPTH @ IF 2DROP 0 TLS-E-BUSY EXIT THEN
    TLS-OWNER-TRY IF 2DROP 0 TLS-E-BUSY EXIT THEN
    _TSSP-CTX-GEN ! _TSSP-CTX !
    ['] _TSSP-BODY CATCH ?DUP IF _TSSP-RECOVER THEN
    _TSSP-RETURN ;

\ ---------------------------------------------------------------------
\  Atomic secure listener policy
\ ---------------------------------------------------------------------
\
\ TLS-LISTEN copies every setting needed by later caller-owned accept
\ operations and pins the exact credential for the listener lifetime.  The
\ ordinary LISTEN entry remains TCP-only: there is no interval in which a TLS
\ descriptor is an unconfigured plaintext listener.
VARIABLE _TLSL-SD
VARIABLE _TLSL-CRED-H1
VARIABLE _TLSL-CRED-GEN
VARIABLE _TLSL-ALPN
VARIABLE _TLSL-ALPN-U
VARIABLE _TLSL-EARLY-BUDGET
VARIABLE _TLSL-TIMEOUT-MS
VARIABLE _TLSL-TCB
VARIABLE _TLSL-TCB-GEN
VARIABLE _TLSL-IOR
VARIABLE _TLSL-CRED-HELD
VARIABLE _TLSL-NET-HELD
VARIABLE _TLSL-PINNED
VARIABLE _TLSL-COMMITTED

: _TLSL-WIPE  ( -- )
    0 _TLSL-SD ! 0 _TLSL-CRED-H1 ! 0 _TLSL-CRED-GEN !
    0 _TLSL-ALPN ! 0 _TLSL-ALPN-U ! 0 _TLSL-EARLY-BUDGET !
    0 _TLSL-TIMEOUT-MS ! 0 _TLSL-TCB ! 0 _TLSL-TCB-GEN !
    0 _TLSL-IOR ! 0 _TLSL-CRED-HELD ! 0 _TLSL-NET-HELD !
    0 _TLSL-PINNED ! 0 _TLSL-COMMITTED ! ;

: _TLSL-ALPN-PREFLIGHT  ( alpn-a alpn-u -- ior )
    DUP 0< OVER TLS-ALPN-NAME-MAX > OR IF
        2DROP TLS-E-ALPN-CONFIG EXIT
    THEN
    DUP 0= IF 2DROP TLS-E-OK EXIT THEN
    OVER 0= IF 2DROP TLS-E-ALPN-CONFIG EXIT THEN
    2DUP CALLER-SPAN-STATUS IF 2DROP TLS-E-ALPN-CONFIG EXIT THEN
    2DUP _TLSL-SD _TLSL-COMMITTED 1 CELLS + _TLSL-SD -
    _TLS-PURE-RANGES-OVERLAP? IF 2DROP TLS-E-ALPN-CONFIG EXIT THEN
    2DUP _TSCF-INPUT-ALIASES-MUTABLE? IF
        2DROP TLS-E-ALPN-CONFIG EXIT
    THEN
    2DUP TCP-TCBS @ /TCB /TCP-MAX-CONN *
    _TLS-PURE-RANGES-OVERLAP? IF 2DROP TLS-E-ALPN-CONFIG EXIT THEN
    SOCK-TABLE @ DUP IF
        >R 2DUP R> /SOCK SOCK-MAX * _TLS-PURE-RANGES-OVERLAP? IF
            2DROP TLS-E-ALPN-CONFIG EXIT
        THEN
    ELSE
        DROP
    THEN
    2DROP TLS-E-OK ;

: _TLSL-DESCRIPTOR-READY?  ( -- flag )
    _TLSL-SD @ DUP SOCK-MEMBER? 0= IF DROP 0 EXIT THEN
    DUP SOCK.STATE @ SOCKST-TLS =
    OVER SOCK.FLAGS @ 1 AND 0<> AND
    OVER SOCK.HANDLE @ 0= AND
    OVER SOCK.HANDLE-GEN @ 0= AND
    OVER SOCK.TLS-POLICY-STATE @ SOCK-TLS-POLICY-NONE = AND
    OVER SOCK.TLS-CRED-H1 @ 0= AND
    OVER SOCK.TLS-CRED-GEN @ 0= AND
    OVER SOCK.TLS-ALPN-LEN @ 0= AND
    OVER SOCK.LOCAL-PORT @ 0> AND
    SWAP SOCK.LOCAL-PORT @ 65535 <= AND ;

: _TLSL-DESCRIPTOR-CLEAR  ( -- )
    _TLSL-SD @ DUP SOCK-MEMBER? 0= IF DROP EXIT THEN
    DUP SOCK.STATE @ SOCKST-LISTENING =
    OVER SOCK.STATE @ SOCKST-TLS = OR 0= IF DROP EXIT THEN
    0 OVER SOCK.HANDLE ! 0 OVER SOCK.HANDLE-GEN !
    DUP 40 + /SOCK 40 - 0 FILL
    SOCKST-TLS SWAP SOCK.STATE ! ;

: _TLSL-TCB-ROLLBACK  ( -- )
    _TLSL-TCB @ DUP 0= IF DROP EXIT THEN
    DUP TCB-MEMBER? 0= IF DROP 0 _TLSL-TCB ! EXIT THEN
    _TLSL-TCB-GEN @ IF
        DROP
        _TLSL-TCB @ _TLSL-TCB-GEN @ _TLSL-SD @ (TCP-OWNER-ABORT)
        DUP IF
            DUP TCP-ACCEPT-E-STALE <> IF TLS-E-TRANSPORT _TLSL-IOR ! THEN
        THEN
        2DROP
    ELSE
        (TCP-ABORT) DROP
    THEN
    0 _TLSL-TCB ! 0 _TLSL-TCB-GEN !
    _TLSL-DESCRIPTOR-CLEAR ;

: _TLSL-PIN-ROLLBACK  ( -- )
    _TLSL-PINNED @ 0= IF EXIT THEN
    _TLSL-CRED-H1 @ _TLSL-CRED-GEN @ _TC-UNPIN-LOCKED
    DUP IF
        _TLS-CREDENTIAL-IOR>TLS _TLSL-IOR !
        \ Preserve the exact pin as descriptor-owned quarantine.  This path
        \ is an internal invariant failure, but it must still be retryable.
        _TLSL-NET-HELD @ IF
            _TLSL-SD @ DUP SOCK-MEMBER? IF
                DUP 40 + /SOCK 40 - 0 FILL
                _TLSL-CRED-H1 @ OVER SOCK.TLS-CRED-H1 !
                _TLSL-CRED-GEN @ OVER SOCK.TLS-CRED-GEN !
                SOCK-TLS-POLICY-CLOSING OVER SOCK.TLS-POLICY-STATE !
                SOCKST-LISTENING SWAP SOCK.STATE !
                0 _TLSL-PINNED !
            ELSE
                DROP
            THEN
        THEN
        EXIT
    THEN
    DROP 0 _TLSL-PINNED ! ;

: _TLSL-ROLLBACK  ( -- )
    _TLSL-NET-HELD @ IF _TLSL-TCB-ROLLBACK THEN
    _TLSL-PIN-ROLLBACK ;

: _TLSL-PUBLISH  ( -- )
    _TLSL-TCB @ _TLSL-SD @ SOCK.HANDLE !
    _TLSL-TCB-GEN @ _TLSL-SD @ SOCK.HANDLE-GEN !
    _TLSL-CRED-H1 @ _TLSL-SD @ SOCK.TLS-CRED-H1 !
    _TLSL-CRED-GEN @ _TLSL-SD @ SOCK.TLS-CRED-GEN !
    _TLSL-EARLY-BUDGET @ _TLSL-SD @ SOCK.TLS-EARLY-BUDGET !
    _TLSL-TIMEOUT-MS @ _TLSL-SD @ SOCK.TLS-TIMEOUT-MS !
    _TLSL-ALPN-U @ _TLSL-SD @ SOCK.TLS-ALPN-LEN !
    _TLSL-SD @ SOCK.TLS-ALPN 256 0 FILL
    _TLSL-ALPN-U @ IF
        _TLSL-ALPN @ _TLSL-SD @ SOCK.TLS-ALPN _TLSL-ALPN-U @ MOVE
    THEN
    SOCK-TLS-POLICY-LIVE _TLSL-SD @ SOCK.TLS-POLICY-STATE !
    SOCKST-LISTENING _TLSL-SD @ SOCK.STATE !
    -1 _TLSL-COMMITTED ! 0 _TLSL-PINNED ! ;

: _TLSL-BODY  ( -- )
    TLS-E-OK _TLSL-IOR !
    _TC-LOCK-TRY DUP IF
        _TLS-CREDENTIAL-IOR>TLS _TLSL-IOR ! EXIT
    THEN DROP -1 _TLSL-CRED-HELD !
    _TLSL-CRED-H1 @ _TLSL-CRED-GEN @ _TC-PIN-BORROW-LOCKED
    DUP IF
        _TLS-CREDENTIAL-IOR>TLS _TLSL-IOR ! 2DROP 2DROP EXIT
    THEN
    DROP 2DROP 2DROP -1 _TLSL-PINNED !
    NET-TX-TRY IF TLS-E-BUSY _TLSL-IOR ! EXIT THEN
    -1 _TLSL-NET-HELD !
    _TLSL-DESCRIPTOR-READY? 0= IF TLS-E-STATE _TLSL-IOR ! EXIT THEN
    _TLSL-SD @ SOCK.LOCAL-PORT @ (TCP-LISTEN)
    DUP 0= IF DROP TLS-E-BUSY _TLSL-IOR ! EXIT THEN
    DUP _TLSL-TCB !
    _TLSL-SD @ (TCP-ATTACH) DUP IF
        >R DROP R> DROP TLS-E-TRANSPORT _TLSL-IOR ! EXIT
    THEN
    DROP _TLSL-TCB-GEN !
    _TLSL-PUBLISH ;

: _TLSL-RETURN  ( -- listener-h1 listener-gen ior )
    _TLSL-COMMITTED @ 0= IF _TLSL-ROLLBACK THEN
    _TLSL-COMMITTED @ _TLSL-IOR @ 0= AND IF
        _TLSL-TCB @ TCB>H1 _TLSL-TCB-GEN @
    ELSE
        0 0
    THEN
    _TLSL-IOR @ >R >R >R
    _TLSL-NET-HELD @ IF 0 _TLSL-NET-HELD ! NET-TX-RELEASE THEN
    _TLSL-CRED-HELD @ IF 0 _TLSL-CRED-HELD ! _TC-UNLOCK THEN
    _TLSL-WIPE TLS-OWNER-RELEASE R> R> R> ;

: _TLSL-FAIL  ( sd h1 gen alpn-a alpn-u budget timeout ior -- 0 0 ior )
    >R 2DROP 2DROP 2DROP DROP 0 0 R> ;

: TLS-LISTEN
    ( sd cred-h1 cred-gen alpn-a alpn-u early-budget timeout-ms -- listener-h1 listener-gen ior )
    DUP 0> 0= IF
        TLS-E-HANDSHAKE-PARAM _TLSL-FAIL EXIT
    THEN
    OVER 0< IF
        TLS-E-HANDSHAKE-PARAM _TLSL-FAIL EXIT
    THEN
    3 PICK 3 PICK _TLSL-ALPN-PREFLIGHT DUP IF
        _TLSL-FAIL EXIT
    THEN DROP
    NET-TX-OWNER-DEPTH @ 0> _NET-TX-OWNER? AND IF
        TLS-E-BUSY _TLSL-FAIL EXIT
    THEN
    _TC-LOCK-OWNER? IF
        TLS-E-BUSY _TLSL-FAIL EXIT
    THEN
    TLS-OWNER-DEPTH @ IF
        TLS-E-BUSY _TLSL-FAIL EXIT
    THEN
    TLS-OWNER-TRY IF
        TLS-E-BUSY _TLSL-FAIL EXIT
    THEN
    _TLSL-TIMEOUT-MS ! _TLSL-EARLY-BUDGET !
    _TLSL-ALPN-U ! _TLSL-ALPN ! _TLSL-CRED-GEN !
    _TLSL-CRED-H1 ! _TLSL-SD !
    ['] _TLSL-BODY CATCH ?DUP IF
        DROP TLS-E-TRANSPORT _TLSL-IOR !
    THEN
    _TLSL-RETURN ;

\ ---------------------------------------------------------------------
\  Atomic queued-child to TLS-context claim
\ ---------------------------------------------------------------------
\
\ TLS-LISTEN returns an opaque TCB handle plus its generation.  Paired with
\ the caller-retained socket descriptor, those three cells name one listener
\ incarnation without exposing a raw table pointer.  Claim validates that
\ reciprocal authority, allocates and credential-pins one server context, and
\ transfers exactly one queued child directly into it.  No plaintext accepted
\ socket is ever published.  Ordinary empty/context-capacity/lock contention
\ returns zero authority and leaves both the queue and context generations
\ unchanged.
VARIABLE _SAC-SD VARIABLE _SAC-H1 VARIABLE _SAC-LG VARIABLE _SAC-L
VARIABLE _SAC-C VARIABLE _SAC-E VARIABLE _SAC-HOLD
\ A caught throw or impossible expected-error cleanup failure leaves its
\ claimed context permanently allocator-invisible and blocks later claims.
\ There is no recovery API, so the quarantined context itself is the latch.
VARIABLE _SAC-QC 0 _SAC-QC !

: _SAC-CLEAR  ( -- )
    0 _SAC-SD ! 0 _SAC-H1 ! 0 _SAC-LG ! 0 _SAC-L !
    0 _SAC-C ! 0 _SAC-E ! 0 _SAC-HOLD ! ;

: _SAC-RELEASE  ( -- )
    _SAC-HOLD @ 2 = IF NET-TX-RELEASE THEN
    _SAC-HOLD @ IF _TC-UNLOCK THEN 0 _SAC-HOLD ! ;

: _SAC-LISTENER@  ( -- tcb | 0 )
    _SAC-SD @ DUP (SOCK-TLS-LISTENER?) 0= IF DROP 0 EXIT THEN
    DUP SOCK.TLS-POLICY-STATE @ SOCK-TLS-POLICY-LIVE <> IF DROP 0 EXIT THEN
    DROP
    _SAC-H1 @ _SAC-LG @ TCB-HANDLE-RESOLVE DUP 0= IF EXIT THEN
    DUP _SAC-LG @ _SAC-SD @ TCB-ATTACHED-TO?
    OVER TCB.STATE @ TCPS-LISTEN = AND
    OVER _SAC-SD @ SOCK.HANDLE @ = AND
    _SAC-LG @ _SAC-SD @ SOCK.HANDLE-GEN @ = AND
    IF EXIT THEN DROP 0 ;

: _SAC-DROP?  ( -- retired? )
    _SAC-C @ _TLS-SERVER-PIN-RELEASE-LOCKED DUP IF DROP 0 EXIT THEN DROP
    _SAC-C @ _TLS-SERVER-EMIT-UNION-WIPE
    _SAC-C @ _TLS-RX-WIPE-RAW
    _SAC-C @ (TLS-CTX-RELEASE) 0 _SAC-C ! -1 ;

: _SAC-QUARANTINE  ( -- )
    _SAC-C @ _SAC-QC !
    0 _SAC-C ! TLS-E-TRANSPORT _SAC-E ! ;

: _SAC-CATCH  ( throw -- )
    DROP TLS-E-TRANSPORT _SAC-E !
    _SAC-C @ ?DUP IF
        TLS-CTX-CLAIMED? IF _SAC-QUARANTINE ELSE 0 _SAC-C ! THEN
    THEN ;

: _SAC-BODY  ( -- )
    0 _SAC-E !
    _SAC-QC @ IF TLS-E-TRANSPORT _SAC-E ! EXIT THEN
    _TC-LOCK-TRY DUP IF _TLS-CREDENTIAL-IOR>TLS _SAC-E ! EXIT THEN
    DROP 1 _SAC-HOLD !
    NET-TX-TRY IF TLS-E-BUSY _SAC-E ! EXIT THEN 2 _SAC-HOLD !
    _SAC-LISTENER@ DUP 0= IF DROP TLS-E-STATE _SAC-E ! EXIT THEN
    DUP _SAC-L ! TCB.AQ-COUNT @ 0= IF TLS-E-WOULD-BLOCK _SAC-E ! EXIT THEN
    _TLS-SERVER-CONTEXT-FREE@ DUP 0= IF
        DROP TLS-E-BUSY _SAC-E ! EXIT
    THEN _SAC-C !
    _SAC-C @ _SAC-SD @ SOCK.TLS-CRED-H1 @
    _SAC-SD @ SOCK.TLS-CRED-GEN @ _SAC-SD @ SOCK.TLS-ALPN
    _SAC-SD @ SOCK.TLS-ALPN-LEN @ _TLS-SERVER-CONTEXT-BEGIN-LOCKED
    DUP IF
        _SAC-E ! _SAC-C @ TLS-CTX-CLAIMED?
        IF _SAC-QUARANTINE ELSE 0 _SAC-C ! THEN EXIT
    THEN DROP
    _SAC-C @ DUP TLS-CTX.GENERATION @
    _SAC-L @ _SAC-LG @ _SAC-SD @ (TLS-SERVER-ACCEPT-ATTACH)
    DUP IF
        _SAC-E ! _SAC-DROP? 0= IF _SAC-QUARANTINE THEN EXIT
    THEN DROP ;

: _SAC-RETURN  ( -- ctx ctx-generation ior )
    _SAC-E @ IF 0 0 ELSE _SAC-C @ DUP TLS-CTX.GENERATION @ THEN
    _SAC-E @ >R >R >R
    _TSAA-WIPE _SAC-RELEASE _SAC-CLEAR TLS-OWNER-RELEASE R> R> R> ;

: _SAC-FAIL  ( sd h1 gen ior -- 0 0 ior )
    >R 2DROP DROP 0 0 R> ;

: TLS-SERVER-ACCEPT-CLAIM
    ( listener-sd listener-h1 listener-generation -- ctx ctx-generation ior )
    2 PICK SOCK-MEMBER? 0= IF TLS-E-STATE _SAC-FAIL EXIT THEN
    OVER DUP 1 < SWAP /TCP-MAX-CONN > OR IF
        TLS-E-STATE _SAC-FAIL EXIT
    THEN
    DUP 0= IF TLS-E-STATE _SAC-FAIL EXIT THEN
    NET-TX-OWNER-DEPTH @ 0> _NET-TX-OWNER? AND IF
        TLS-E-BUSY _SAC-FAIL EXIT
    THEN
    _TC-LOCK-OWNER? IF TLS-E-BUSY _SAC-FAIL EXIT THEN
    TLS-OWNER-DEPTH @ IF TLS-E-BUSY _SAC-FAIL EXIT THEN
    TLS-OWNER-TRY IF TLS-E-BUSY _SAC-FAIL EXIT THEN
    _TSAA-WIPE _SAC-CLEAR
    _SAC-LG ! _SAC-H1 ! _SAC-SD !
    ['] _SAC-BODY CATCH ?DUP IF _SAC-CATCH THEN _SAC-RETURN ;


\ Publication failure is unreachable while CONNECTING remains reserved, but
\ defensive cleanup must still reclaim the exact client transport before the
\ descriptor becomes reusable.  Exact preflight prevents retrying a stale ctx.
: SOCK-TLS-CONNECT-ABORT  ( ctx -- flag )
    DUP TLS-CTX-MEMBER? 0= IF DROP 0 EXIT THEN
    \ CONNECT owns TLS and the context is not socket-published yet.  Wait for
    \ the lower lock once; permanent stale authority is not retryable BUSY.
    DUP TLS-CTX.TCB @ 0<>
    OVER TLS-CTX.TCB-GENERATION @ 0<> OR IF
        DUP _TLS-CTX>TCB 0= IF DROP 0 EXIT THEN
        DUP _TLS-OWNER-ABORT-TCB-WAIT DUP IF
            2DROP DROP 0 EXIT
        THEN
        2DROP
    THEN
    DUP _TLS-SERVER-PIN-RELEASE IF DROP 0 EXIT THEN
    DUP _TLS-SERVER-EMIT-UNION-WIPE
    DUP _TLS-RX-WIPE-RAW
    (TLS-CTX-RELEASE) -1 ;

: SOCK-CONNECT-ABORT-ROLLBACK  ( sd original-state tcb generation -- -1 )
    2DUP 5 PICK TCP-OWNER-ABORT-ACQUIRE
    DUP IF
        DUP TCP-ACCEPT-E-STALE = IF
            \ Blocking acquisition removes BUSY.  STALE means this exact TCB
            \ authority is already gone, so restoring the still-empty
            \ descriptor cannot orphan transport state.
            2DROP 2DROP
            2DUP SOCK-CONNECT-ROLLBACK 2DROP -1 EXIT
        THEN
        2DROP 2DROP 2DROP -1 EXIT
    THEN
    2DROP 2DROP
    2DUP SOCK-CONNECT-ROLLBACK 2DROP -1 ;

: CONNECT ( sd rip rport -- ior )
    ROT DUP SOCK-MEMBER? 0= IF 2DROP DROP -1 EXIT THEN
    DUP SOCK-CONNECT-CLAIM DUP -1 = IF 2DROP 2DROP -1 EXIT THEN
    2SWAP                              \ sd original-state rip rport
    2 PICK SOCKST-TLS = IF
        TLS-OWNER-TRY IF
            2DROP 2DUP SOCK-CONNECT-ROLLBACK 2DROP -1 EXIT
        THEN
        3 PICK SOCK.LOCAL-PORT @ TLS-CONNECT
        DUP 0= IF
            DROP 2DUP SOCK-CONNECT-ROLLBACK 2DROP
            TLS-OWNER-RELEASE -1 EXIT
        THEN
        2 PICK OVER SOCK-TLS-PUBLISH IF
            2DROP DROP TLS-OWNER-RELEASE 0
        ELSE
            DUP SOCK-TLS-CONNECT-ABORT IF
                DROP 2DUP SOCK-CONNECT-ROLLBACK 2DROP
            ELSE
                DROP 2DROP
            THEN
            TLS-OWNER-RELEASE -1
        THEN
    ELSE
        3 PICK SOCK.LOCAL-PORT @ 4 PICK TCP-CONNECT-ATTACH
        IF
            2DROP 2DUP SOCK-CONNECT-ROLLBACK 2DROP -1 EXIT
        THEN
        OVER 50 TCP-WAIT-ESTABLISHED IF
            2OVER 2OVER SOCK-CONNECT-PUBLISH IF
                2DROP 2DROP 0
            ELSE
                SOCK-CONNECT-ABORT-ROLLBACK
            THEN
        ELSE
            SOCK-CONNECT-ABORT-ROLLBACK
        THEN
    THEN
;

VARIABLE _SSIO-SD
VARIABLE _SSIO-A
VARIABLE _SSIO-U

: (SOCK-TCP-SEND)  ( sd addr len -- actual )
    _SSIO-U ! _SSIO-A ! _SSIO-SD !
    _SSIO-SD @ SOCK-MEMBER? 0= IF 0 EXIT THEN
    _SSIO-SD @ SOCK.STATE @ DUP SOCKST-TCP =
    SWAP SOCKST-ACCEPTED = OR 0= IF 0 EXIT THEN
    _SSIO-SD @ SOCK.HANDLE @
    _SSIO-SD @ SOCK.HANDLE-GEN @
    _SSIO-SD @ _SSIO-A @ _SSIO-U @ (TCP-OWNER-SEND) DROP ;

: SOCK-TCP-SEND  ( sd addr len -- actual )
    NET-TX-TRY IF 2DROP DROP 0 EXIT THEN
    ['] (SOCK-TCP-SEND) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

: (SOCK-TCP-RECV)  ( sd addr len -- actual )
    _SSIO-U ! _SSIO-A ! _SSIO-SD !
    _SSIO-SD @ SOCK-MEMBER? 0= IF 0 EXIT THEN
    _SSIO-SD @ SOCK.STATE @ DUP SOCKST-TCP =
    SWAP SOCKST-ACCEPTED = OR 0= IF 0 EXIT THEN
    _SSIO-SD @ SOCK.HANDLE @
    _SSIO-SD @ SOCK.HANDLE-GEN @
    _SSIO-SD @ _SSIO-A @ _SSIO-U @ (TCP-OWNER-RECV) DROP ;

: SOCK-TCP-RECV  ( sd addr len -- actual )
    NET-TX-TRY IF 2DROP DROP 0 EXIT THEN
    ['] (SOCK-TCP-RECV) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

: (SOCK-TLS-SEND)  ( sd addr len -- actual )
    _STLS-U ! _STLS-A ! _STLS-SD !
    _STLS-SD @ SOCK-TLS-RESOLVE _STLS-GEN ! _STLS-CTX !
    _STLS-CTX @ 0= IF 0 EXIT THEN
    _STLS-CTX @ _STLS-A @ _STLS-U @ (TLS-SEND-DATA) ;

: SOCK-TLS-SEND  ( sd addr len -- actual )
    TLS-OWNER-TRY IF 2DROP DROP 0 EXIT THEN
    ['] (SOCK-TLS-SEND) CATCH >R
    TLS-OWNER-RELEASE
    R> ?DUP IF THROW THEN ;

: (SOCK-TLS-RECV)  ( sd addr maxlen -- actual | -1 )
    _STLS-U ! _STLS-A ! _STLS-SD !
    _STLS-SD @ SOCK-TLS-RESOLVE _STLS-GEN ! _STLS-CTX !
    _STLS-CTX @ 0= IF 0 EXIT THEN
    _STLS-CTX @ _STLS-A @ _STLS-U @ (TLS-RECV-DATA) ;

: SOCK-TLS-RECV  ( sd addr maxlen -- actual | -1 )
    TLS-OWNER-TRY IF 2DROP DROP 0 EXIT THEN
    ['] (SOCK-TLS-RECV) CATCH >R
    TLS-OWNER-RELEASE
    R> ?DUP IF THROW THEN ;

\ --- SEND/RECV ---
: SEND ( sd addr len -- actual )
    2 PICK SOCK-TLS? IF
        SOCK-TLS-SEND
    ELSE
        SOCK-TCP-SEND
    THEN ;

: RECV ( sd addr maxlen -- actual )
    2 PICK SOCK-TLS? IF
        SOCK-TLS-RECV
    ELSE
        SOCK-TCP-RECV
    THEN ;

VARIABLE _SPC-SD
VARIABLE _SPC-TCB
VARIABLE _SPC-GEN

: (SOCK-PLAIN-CLOSE-TRY)  ( sd -- ior )
    _SPC-SD !
    _SPC-SD @ SOCK-MEMBER? 0= IF TCP-ACCEPT-E-STALE EXIT THEN
    _SPC-SD @ SOCK.STATE @ DUP SOCKST-TCP =
    OVER SOCKST-ACCEPTED = OR
    SWAP SOCKST-LISTENING = OR 0= IF TCP-ACCEPT-E-STATE EXIT THEN
    _SPC-SD @ SOCK.FLAGS @ 1 AND IF TCP-ACCEPT-E-STATE EXIT THEN
    _SPC-SD @ SOCK.HANDLE @ 0= IF
        _SPC-SD @ SOCK.HANDLE-GEN @ 0= IF
            _SPC-SD @ SOCK-RELEASE 0 EXIT
        THEN
        TCP-ACCEPT-E-STALE EXIT
    THEN
    _SPC-SD @ SOCK-TCB@ DUP 0= IF DROP TCP-ACCEPT-E-STALE EXIT THEN
    _SPC-TCB !
    _SPC-SD @ SOCK.HANDLE-GEN @ _SPC-GEN !
    _SPC-SD @ SOCK.STATE @ SOCKST-LISTENING = IF
        _SPC-TCB @ _SPC-GEN @ _SPC-SD @ (TCP-OWNER-ABORT)
        DUP IF NIP EXIT THEN
        2DROP
    ELSE
        _SPC-TCB @ _SPC-GEN @ _SPC-SD @ (TCP-OWNER-CLOSE)
        DUP IF EXIT THEN DROP
    THEN
    _SPC-SD @ SOCK-RELEASE 0 ;

: SOCK-PLAIN-CLOSE-TRY  ( sd -- ior )
    NET-TX-TRY IF DROP TCP-ACCEPT-E-BUSY EXIT THEN
    ['] (SOCK-PLAIN-CLOSE-TRY) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ Secure-listener close owns the listener TCB and the policy credential pin.
\ It snapshots only routing data under NET, then performs the mutating
\ transaction in the global TLS -> credential -> NET order.  A child already
\ claimed by an upper driver owns its own exact TCB and credential pin; a
\ pre-claim close race is rejected by exact listener validation.
VARIABLE _STLL-SD
VARIABLE _STLL-CRED-H1
VARIABLE _STLL-CRED-GEN
VARIABLE _STLL-TCB
VARIABLE _STLL-TCB-GEN
VARIABLE _STLL-IOR
VARIABLE _STLL-CRED-HELD
VARIABLE _STLL-NET-HELD

: _STLL-WIPE  ( -- )
    0 _STLL-SD ! 0 _STLL-CRED-H1 ! 0 _STLL-CRED-GEN !
    0 _STLL-TCB ! 0 _STLL-TCB-GEN ! 0 _STLL-IOR !
    0 _STLL-CRED-HELD ! 0 _STLL-NET-HELD ! ;

: _STLL-SNAPSHOT  ( -- ior )
    _STLL-SD @ (SOCK-TLS-LISTENER?) 0= IF TLS-E-STATE EXIT THEN
    _STLL-SD @ SOCK.TLS-CRED-H1 @ DUP 0= IF
        DROP TLS-E-STATE EXIT
    THEN _STLL-CRED-H1 !
    _STLL-SD @ SOCK.TLS-CRED-GEN @ DUP 0= IF
        DROP TLS-E-STATE EXIT
    THEN _STLL-CRED-GEN !
    TLS-E-OK ;

: _STLL-EXACT?  ( -- flag )
    _STLL-SD @ DUP (SOCK-TLS-LISTENER?) 0= IF DROP 0 EXIT THEN
    DUP SOCK.TLS-CRED-H1 @ _STLL-CRED-H1 @ =
    SWAP SOCK.TLS-CRED-GEN @ _STLL-CRED-GEN @ = AND ;

: _STLL-ABORT-TCB  ( -- ior )
    _STLL-SD @ SOCK.HANDLE @ DUP 0= IF
        DROP _STLL-SD @ SOCK.HANDLE-GEN @ 0= IF TLS-E-OK ELSE TLS-E-STATE THEN
        EXIT
    THEN _STLL-TCB !
    _STLL-SD @ SOCK.HANDLE-GEN @ DUP 0= IF
        DROP TLS-E-STATE EXIT
    THEN _STLL-TCB-GEN !
    _STLL-TCB @ _STLL-TCB-GEN @ _STLL-SD @ (TCP-OWNER-ABORT)
    DUP IF
        DUP TCP-ACCEPT-E-STALE = IF
            2DROP
        ELSE
            2DROP TLS-E-TRANSPORT EXIT
        THEN
    ELSE
        2DROP
    THEN
    0 _STLL-SD @ SOCK.HANDLE !
    0 _STLL-SD @ SOCK.HANDLE-GEN !
    TLS-E-OK ;

: _STLL-BODY  ( -- )
    TLS-E-OK _STLL-IOR !
    NET-TX-TRY IF TLS-E-BUSY _STLL-IOR ! EXIT THEN
    -1 _STLL-NET-HELD !
    _STLL-SNAPSHOT DUP _STLL-IOR !
    0 _STLL-NET-HELD ! NET-TX-RELEASE DROP
    _STLL-IOR @ IF EXIT THEN
    _TC-LOCK-TRY DUP IF
        _TLS-CREDENTIAL-IOR>TLS _STLL-IOR ! EXIT
    THEN DROP -1 _STLL-CRED-HELD !
    NET-TX-TRY IF TLS-E-BUSY _STLL-IOR ! EXIT THEN
    -1 _STLL-NET-HELD !
    _STLL-EXACT? 0= IF TLS-E-BUSY _STLL-IOR ! EXIT THEN
    SOCK-TLS-POLICY-CLOSING _STLL-SD @ SOCK.TLS-POLICY-STATE !
    _STLL-ABORT-TCB DUP IF _STLL-IOR ! EXIT THEN DROP
    _STLL-CRED-H1 @ _STLL-CRED-GEN @ _TC-UNPIN-LOCKED
    DUP IF _TLS-CREDENTIAL-IOR>TLS _STLL-IOR ! EXIT THEN DROP
    _STLL-SD @ SOCK-RELEASE ;

: _STLL-RETURN  ( -- ior )
    _STLL-IOR @ >R
    _STLL-NET-HELD @ IF 0 _STLL-NET-HELD ! NET-TX-RELEASE THEN
    _STLL-CRED-HELD @ IF 0 _STLL-CRED-HELD ! _TC-UNLOCK THEN
    _STLL-WIPE TLS-OWNER-RELEASE R> ;

: SOCK-TLS-LISTENER-CLOSE-TRY  ( sd -- ior )
    DUP SOCK-MEMBER? 0= IF DROP TLS-E-STATE EXIT THEN
    NET-TX-OWNER-DEPTH @ 0> _NET-TX-OWNER? AND IF DROP TLS-E-BUSY EXIT THEN
    _TC-LOCK-OWNER? IF DROP TLS-E-BUSY EXIT THEN
    TLS-OWNER-DEPTH @ IF DROP TLS-E-BUSY EXIT THEN
    TLS-OWNER-TRY IF DROP TLS-E-BUSY EXIT THEN
    _STLL-SD !
    ['] _STLL-BODY CATCH ?DUP IF
        DROP TLS-E-TRANSPORT _STLL-IOR !
    THEN
    _STLL-RETURN ;

VARIABLE _STLR-SD
VARIABLE _STLR-CTX
VARIABLE _STLR-GEN

: (SOCK-TLS-CLOSE-RESOLVE)  ( sd -- ctx generation ior )
    _STLS-SD !
    _STLS-SD @ SOCK-MEMBER? 0= IF 0 0 TCP-ACCEPT-E-STALE EXIT THEN
    _STLS-SD @ SOCK.STATE @ SOCKST-TLS <>
    _STLS-SD @ SOCK.FLAGS @ 1 AND 0= OR IF
        0 0 TCP-ACCEPT-E-STATE EXIT
    THEN
    _STLS-SD @ SOCK.HANDLE @ 0= IF
        _STLS-SD @ SOCK.HANDLE-GEN @ 0= IF
            _STLS-SD @ SOCK-RELEASE 0 0 0 EXIT
        THEN
        0 0 TCP-ACCEPT-E-STALE EXIT
    THEN
    _STLS-SD @ (SOCK-TLS-RESOLVE)
    2DUP OR 0= IF 2DROP 0 0 TCP-ACCEPT-E-STALE ELSE 0 THEN ;

: SOCK-TLS-CLOSE-RESOLVE  ( sd -- ctx generation ior )
    _TLS-OWNER? 0= IF DROP 0 0 TLS-E-BUSY EXIT THEN
    NET-TX-ACQUIRE
    ['] (SOCK-TLS-CLOSE-RESOLVE) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

: (SOCK-TLS-RELEASE-EXACT)  ( sd ctx generation -- flag )
    _STLR-GEN ! _STLR-CTX ! _STLR-SD !
    _STLR-SD @ SOCK-MEMBER? 0= IF 0 EXIT THEN
    _STLR-SD @ SOCK.STATE @ SOCKST-TLS <>
    _STLR-SD @ SOCK.FLAGS @ 1 AND 0= OR IF 0 EXIT THEN
    _STLR-SD @ SOCK.HANDLE @ _STLR-CTX @ <>
    _STLR-SD @ SOCK.HANDLE-GEN @ _STLR-GEN @ <> OR IF 0 EXIT THEN
    _STLR-SD @ SOCK-RELEASE -1 ;

: SOCK-TLS-RELEASE-EXACT  ( sd ctx generation -- flag )
    _TLS-OWNER? 0= IF 2DROP DROP 0 EXIT THEN
    NET-TX-ACQUIRE
    ['] (SOCK-TLS-RELEASE-EXACT) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

\ An established-port owner already knows that its descriptor is TLS.  These
\ exact try entries therefore avoid both generic kind snapshots and every
\ blocking NET acquisition.  TLS ownership serializes the reciprocal edge;
\ NET remains held from descriptor resolution through context teardown and
\ exact descriptor release, so a successful lower retirement cannot leave a
\ stale live descriptor merely because a second NET acquisition contended.
VARIABLE _STLXT-SD
VARIABLE _STLXT-CTX
VARIABLE _STLXT-GEN
VARIABLE _STLXT-IOR
VARIABLE _STLXT-STATUS

: _STLXT-WIPE  ( -- )
    0 _STLXT-SD ! 0 _STLXT-CTX ! 0 _STLXT-GEN !
    0 _STLXT-IOR ! 0 _STLXT-STATUS ! ;

: _STLXT-CLAIM  ( sd -- ior )
    \ Refuse same-task recursion before touching depth-counted locks; the
    \ transaction uses module scratch and must have exactly one driver.
    NET-TX-OWNER-DEPTH @ 0> _NET-TX-OWNER? AND IF
        DROP TLS-E-BUSY EXIT
    THEN
    _TC-LOCK-OWNER? IF DROP TLS-E-BUSY EXIT THEN
    TLS-OWNER-DEPTH @ IF DROP TLS-E-BUSY EXIT THEN
    TLS-OWNER-TRY IF DROP TLS-E-BUSY EXIT THEN
    NET-TX-TRY IF
        DROP TLS-OWNER-RELEASE TLS-E-BUSY EXIT
    THEN
    _STLXT-SD ! TLS-E-TRANSPORT _STLXT-IOR !
    TLS-ABORT-S-BUSY _STLXT-STATUS ! TLS-E-OK ;

: _STLXT-CLOSE-BODY  ( -- )
    _STLXT-SD @ (SOCK-TLS-CLOSE-RESOLVE)
    DUP IF >R 2DROP R> _STLXT-IOR ! EXIT THEN DROP
    _STLXT-GEN ! _STLXT-CTX !
    \ The resolver releases a well-formed empty TLS descriptor itself.
    _STLXT-CTX @ 0= IF TLS-E-OK _STLXT-IOR ! EXIT THEN
    _STLXT-CTX @ (TLS-CLOSE) DUP _STLXT-IOR ! IF EXIT THEN
    _STLXT-SD @ _STLXT-CTX @ _STLXT-GEN @
    (SOCK-TLS-RELEASE-EXACT) 0= IF
        TCP-ACCEPT-E-STALE _STLXT-IOR !
    THEN ;

: _STLXT-CLOSE-RETURN  ( -- ior )
    _STLXT-IOR @ >R _STLXT-WIPE
    NET-TX-RELEASE TLS-OWNER-RELEASE R> ;

: SOCK-TLS-CLOSE-EXACT-TRY  ( sd -- ior )
    _STLXT-CLAIM DUP IF EXIT THEN DROP
    ['] _STLXT-CLOSE-BODY CATCH ?DUP IF
        DROP TLS-E-TRANSPORT _STLXT-IOR !
    THEN
    _STLXT-CLOSE-RETURN ;

: _STLXT-ABORT-BODY  ( -- )
    _STLXT-SD @ (SOCK-TLS-CLOSE-RESOLVE)
    DUP IF
        >R 2DROP R> _STLXT-IOR !
        TLS-ABORT-S-BUSY _STLXT-STATUS ! EXIT
    THEN DROP
    _STLXT-GEN ! _STLXT-CTX !
    \ The resolver releases a well-formed empty TLS descriptor itself.
    _STLXT-CTX @ 0= IF
        TLS-ABORT-S-NONE _STLXT-STATUS !
        TLS-E-OK _STLXT-IOR ! EXIT
    THEN
    _STLXT-CTX @ (TLS-ABORT) DUP _STLXT-STATUS !
    DUP TLS-ABORT-S-BUSY = IF
        DROP TLS-E-BUSY _STLXT-IOR ! EXIT
    THEN DROP
    _STLXT-SD @ _STLXT-CTX @ _STLXT-GEN @
    (SOCK-TLS-RELEASE-EXACT) IF
        TLS-E-OK _STLXT-IOR !
    ELSE
        TCP-ACCEPT-E-STALE _STLXT-IOR !
    THEN ;

: _STLXT-ABORT-RETURN  ( -- status ior )
    _STLXT-STATUS @ _STLXT-IOR @ >R >R _STLXT-WIPE
    NET-TX-RELEASE TLS-OWNER-RELEASE R> R> ;

: SOCK-TLS-ABORT-EXACT-TRY  ( sd -- status ior )
    _STLXT-CLAIM DUP IF TLS-ABORT-S-BUSY SWAP EXIT THEN DROP
    ['] _STLXT-ABORT-BODY CATCH ?DUP IF
        DROP TLS-ABORT-S-BUSY _STLXT-STATUS !
        TLS-E-TRANSPORT _STLXT-IOR !
    THEN
    _STLXT-ABORT-RETURN ;

: (SOCK-TLS-CLOSE-TRY)  ( sd -- ior )
    _STLS-SD !
    _STLS-SD @ SOCK-TLS-CLOSE-RESOLVE
    DUP IF >R 2DROP R> EXIT THEN DROP
    _STLS-GEN ! _STLS-CTX !
    _STLS-CTX @ 0= IF 0 EXIT THEN
    _STLS-CTX @ (TLS-CLOSE) DUP IF EXIT THEN DROP
    _STLS-SD @ _STLS-CTX @ _STLS-GEN @ SOCK-TLS-RELEASE-EXACT
    IF 0 ELSE TCP-ACCEPT-E-STALE THEN ;

: SOCK-TLS-CLOSE-TRY  ( sd -- ior )
    TLS-OWNER-TRY IF DROP TLS-E-BUSY EXIT THEN
    ['] (SOCK-TLS-CLOSE-TRY) CATCH >R
    TLS-OWNER-RELEASE
    R> ?DUP IF THROW THEN ;

\ Immediate exact teardown for callers that cannot continue graceful close.
\ Returns TLS abort status plus ior; an empty unconnected descriptor reports
\ TLS-ABORT-S-NONE/0 and is released locally.
: (SOCK-TLS-ABORT)  ( sd -- status ior )
    _STLS-SD !
    _STLS-SD @ SOCK-TLS-CLOSE-RESOLVE
    DUP IF >R 2DROP TLS-ABORT-S-BUSY R> EXIT THEN DROP
    _STLS-GEN ! _STLS-CTX !
    _STLS-CTX @ 0= IF TLS-ABORT-S-NONE 0 EXIT THEN
    _STLS-CTX @ (TLS-ABORT) DUP TLS-ABORT-S-BUSY = IF
        TCP-ACCEPT-E-BUSY EXIT
    THEN
    _STLS-SD @ _STLS-CTX @ _STLS-GEN @ SOCK-TLS-RELEASE-EXACT 0= IF
        TCP-ACCEPT-E-STALE EXIT
    THEN
    0 ;

: SOCK-TLS-ABORT  ( sd -- status ior )
    TLS-OWNER-TRY IF DROP TLS-ABORT-S-BUSY TLS-E-BUSY EXIT THEN
    ['] (SOCK-TLS-ABORT) CATCH >R
    TLS-OWNER-RELEASE
    R> ?DUP IF THROW THEN ;

: SOCK-CLOSE-TLS?  ( sd -- flag )
    NET-TX-ACQUIRE
    ['] (SOCK-TLS?) CATCH >R
    NET-TX-RELEASE
    R> ?DUP IF THROW THEN ;

: SOCK-ABORT  ( sd -- status ior )
    DUP SOCK-TLS-LISTENER? IF
        SOCK-TLS-LISTENER-CLOSE-TRY DUP IF
            TLS-ABORT-S-BUSY SWAP
        ELSE
            TLS-ABORT-S-LOCAL SWAP
        THEN
        EXIT
    THEN
    DUP SOCK-CLOSE-TLS? IF SOCK-TLS-ABORT EXIT THEN
    NET-TX-ACQUIRE
    DUP SOCK-MEMBER? 0= IF
        DROP NET-TX-RELEASE TCP-ABORT-S-ALREADY-CLOSED
        TCP-ACCEPT-E-STALE EXIT
    THEN
    DUP SOCK.STATE @ DUP SOCKST-TCP =
    OVER SOCKST-ACCEPTED = OR
    SWAP SOCKST-LISTENING = OR 0= IF
        DROP NET-TX-RELEASE TCP-ABORT-S-LOCAL
        TCP-ACCEPT-E-STATE EXIT
    THEN
    DUP SOCK.FLAGS @ 1 AND IF
        DROP NET-TX-RELEASE TCP-ABORT-S-LOCAL
        TCP-ACCEPT-E-STATE EXIT
    THEN
    DUP SOCK.HANDLE @ 0= IF
        DUP SOCK.HANDLE-GEN @ 0= IF
            SOCK-RELEASE NET-TX-RELEASE TCP-ABORT-S-ALREADY-CLOSED 0 EXIT
        THEN
        DROP NET-TX-RELEASE TCP-ABORT-S-LOCAL TCP-ACCEPT-E-STALE EXIT
    THEN
    DUP SOCK-TCB@ DUP 0= IF
        2DROP NET-TX-RELEASE TCP-ABORT-S-LOCAL TCP-ACCEPT-E-STALE EXIT
    THEN
    \ Retain only sd beneath the exact `(tcb generation owner)` call.
    OVER SOCK.HANDLE-GEN @ 2 PICK (TCP-OWNER-ABORT)
    DUP IF
        >R NIP NET-TX-RELEASE R> EXIT
    THEN
    DROP >R SOCK-RELEASE NET-TX-RELEASE R> 0 ;

\ A checked close uses a blocking kind snapshot so transient NET ownership is
\ not misreported as a terminal wrong-kind error.  The selected closer still
\ revalidates complete authority inside its own transaction.
\ --- CLOSE ( sd -- ior ) ---
: CLOSE-TRY  ( sd -- ior )
    DUP SOCK-TLS-LISTENER? IF
        SOCK-TLS-LISTENER-CLOSE-TRY
    ELSE DUP SOCK-CLOSE-TLS? IF
        SOCK-TLS-CLOSE-TRY
    ELSE
        SOCK-PLAIN-CLOSE-TRY
    THEN THEN
;

: CLOSE ( sd -- ior )  CLOSE-TRY ;

\ SOCKET-READY? ( sd -- flag )  Non-blocking read-event check.
\ Returns -1 for buffered data, orderly EOF, truncation, or terminal failure.
\ A caller drains data first; a ready zero-length TLS read paired with a zero
\ SOCK-TLS-IO-STATUS is authenticated close_notify rather than backpressure.
: (SOCKET-READY?)  ( sd -- flag )
    DUP SOCK-MEMBER? 0= IF DROP 0 EXIT THEN
    DUP SOCK.STATE @ DUP SOCKST-TCP = SWAP SOCKST-ACCEPTED = OR 0= IF
        DROP 0 EXIT
    THEN
    DUP SOCK.HANDLE @ OVER SOCK.HANDLE-GEN @ ROT
    (TCP-OWNER-RX-READY?) DROP ;

: (SOCK-TLS-READY?)  ( sd -- flag )
    _STLS-SD !
    _STLS-SD @ _SOCK-TLS-RESOLVE-TRY
    DUP IF 2DROP DROP 0 EXIT THEN DROP
    _STLS-GEN ! _STLS-CTX !
    _STLS-CTX @ 0= IF 0 EXIT THEN
    _STLS-CTX @ (TLS-IO-STATUS)
    DUP TLS-E-BUSY = IF DROP 0 EXIT THEN
    TLS-E-OK <> IF -1 EXIT THEN
    _STLS-CTX @ TLS-CTX.STATE @ TLSS-CLOSING = IF -1 EXIT THEN
    _STLS-CTX @ TLS-CTX.APP-LEN @ 0> IF -1 EXIT THEN
    _STLS-CTX @ _TLS-TCP-AUTHORITY TCP-OWNER-RX-READY? DROP ;

: SOCK-TLS-READY?  ( sd -- flag )
    TLS-OWNER-TRY IF DROP 0 EXIT THEN
    ['] (SOCK-TLS-READY?) CATCH >R
    TLS-OWNER-RELEASE
    R> ?DUP IF THROW THEN ;

\ Sticky TLS disposition through reciprocal descriptor authority.  Raw
\ TLS-IO-STATUS remains unavailable after socket publication; this is the
\ only descriptor path that may observe/reclaim a failed protected transport.
: (SOCK-TLS-IO-STATUS)  ( sd -- ior )
    _SOCK-TLS-RESOLVE-TRY
    DUP IF >R 2DROP R> EXIT THEN DROP
    DROP
    DUP 0= IF DROP TLS-E-STATE EXIT THEN
    (TLS-IO-STATUS) ;

: SOCK-TLS-IO-STATUS  ( sd -- ior )
    TLS-OWNER-TRY IF DROP TLS-E-BUSY EXIT THEN
    ['] (SOCK-TLS-IO-STATUS) CATCH >R
    TLS-OWNER-RELEASE
    R> ?DUP IF THROW THEN ;

: SOCKET-READY?  ( sd -- flag )
    DUP SOCK-TLS? IF SOCK-TLS-READY? ELSE
        NET-TX-TRY IF DROP 0 EXIT THEN
        ['] (SOCKET-READY?) CATCH >R
        NET-TX-RELEASE
        R> ?DUP IF THROW THEN
    THEN ;

\ .SOCKET ( sd -- )  Print socket status.
: .SOCKET ( sd -- )
    DUP SOCK-MEMBER? 0= IF DROP ."  socket: invalid" CR EXIT THEN
    DUP SOCK.STATE @
    DUP SOCKST-FREE = IF DROP ."  socket: free" CR ELSE
    DUP SOCKST-TCP  = IF DROP ."  socket: TCP connected" CR ELSE
    DUP SOCKST-TLS  = IF DROP ."  socket: TLS connected" CR ELSE
    DUP SOCKST-LISTENING = IF DROP ."  socket: listening" CR ELSE
    DUP SOCKST-ACCEPTED  = IF DROP ."  socket: accepted" CR ELSE
    DROP ."  socket: unknown" CR
    THEN THEN THEN THEN THEN
    DROP
;

\ =====================================================================
\  §10.1  Data Port Transport — UDP-Based Send/Receive
\ =====================================================================
\
\  Data ports ride on the §16 network stack via UDP port 9000.
\  Inbound: UDP frames on port 9000 are dispatched to _PORT-RX-HANDLER,
\           which copies the §10 payload into FRAME-BUF and routes to
\           the bound buffer via the port table.
\  Outbound: PORT-SEND wraps buffer data in a §10 frame header and
\            sends via UDP-SEND to PORT-DST-IP on port 9000.
\
\  PORT-INIT is called by this module's initialization tail.

\ -- Transport constants --
9000 CONSTANT PORT-UDP       \ well-known UDP port for data ports
1472 CONSTANT PORT-FRAME-MAX \ IPv4 MTU minus 20-byte IP and 8-byte UDP headers
1466 CONSTANT PORT-PAYLOAD-MAX \ PORT-FRAME-MAX minus data-port header

\ -- Outbound destination (configurable, default 10.0.0.2) --
CREATE PORT-DST-IP  4 ALLOT
CREATE _PORT-BCAST-MAC  6 ALLOT
_PORT-BCAST-MAC 6 255 FILL   \ default: broadcast MAC

\ -- TX stats and buffer --
VARIABLE PORT-TX        0 PORT-TX !
VARIABLE TX-SEQ         0 TX-SEQ !
VARIABLE TX-FRAME-BUF   1499 ALLOT

\ -- Build 6-byte frame header in TX-FRAME-BUF --
VARIABLE _PBH-ID
VARIABLE _PBH-DT
VARIABLE _PBH-LEN
: _PORT-BUILD-HDR  ( id dtype paylen -- )
    _PBH-LEN !  _PBH-DT !  _PBH-ID !
    _PBH-ID @ TX-FRAME-BUF C!
    _PBH-DT @ TX-FRAME-BUF 1+ C!
    TX-SEQ @ DUP 255 AND TX-FRAME-BUF 2 + C!
    8 RSHIFT TX-FRAME-BUF 3 + C!
    _PBH-LEN @ DUP 255 AND TX-FRAME-BUF 4 + C!
    8 RSHIFT TX-FRAME-BUF 5 + C! ;

\ -- Map buffer type -> frame DTYPE --
: _PORT-BUF-DTYPE  ( buf -- dtype )
    B.TYPE
    CASE
        0 OF 0 ENDOF
        1 OF 1 ENDOF
        2 OF 2 ENDOF
        3 OF 0 ENDOF
        SWAP DROP 0 SWAP
    ENDCASE ;

\ -- PORT-SEND ( buf id -- )  send buffer data via UDP --
VARIABLE _PS-BUF
VARIABLE _PS-ID
: PORT-SEND  ( buf id -- )
    _PS-ID !  _PS-BUF !
    _PS-BUF @ B.BYTES
    DUP 0= IF DROP EXIT THEN
    DUP 0< OVER PORT-PAYLOAD-MAX > OR IF
        DROP 1 PORT-DROP +! EXIT
    THEN
    >R
    _PS-ID @  _PS-BUF @ _PORT-BUF-DTYPE  R@  _PORT-BUILD-HDR
    _PS-BUF @ B.DATA  TX-FRAME-BUF /FRAME-HDR +  R@ CMOVE
    PORT-DST-IP PORT-UDP PORT-UDP
    TX-FRAME-BUF  R> /FRAME-HDR +
    UDP-SEND DUP 0<> IF DROP 1 PORT-DROP +! EXIT THEN DROP
    1 PORT-TX +!
    1 TX-SEQ +! ;

\ -- PORT-SEND-SLICE ( buf off len id -- )  send sub-range via UDP --
VARIABLE _PSS-BUF
VARIABLE _PSS-OFF
VARIABLE _PSS-LEN
VARIABLE _PSS-ID
: PORT-SEND-SLICE  ( buf off len id -- )
    _PSS-ID !  _PSS-LEN !  _PSS-OFF !  _PSS-BUF !
    _PSS-OFF @ 0< _PSS-LEN @ 0< OR
    _PSS-LEN @ PORT-PAYLOAD-MAX > OR IF
        1 PORT-DROP +! EXIT
    THEN
    _PSS-LEN @ 0= IF EXIT THEN
    \ Reject an incomplete slice instead of sending a shorter prefix.
    _PSS-OFF @ _PSS-BUF @ B.BYTES > IF
        1 PORT-DROP +! EXIT
    THEN
    _PSS-LEN @ _PSS-BUF @ B.BYTES _PSS-OFF @ - > IF
        1 PORT-DROP +! EXIT
    THEN
    _PSS-ID @  _PSS-BUF @ _PORT-BUF-DTYPE  _PSS-LEN @  _PORT-BUILD-HDR
    _PSS-BUF @ B.DATA _PSS-OFF @ +
    TX-FRAME-BUF /FRAME-HDR +  _PSS-LEN @ CMOVE
    PORT-DST-IP PORT-UDP PORT-UDP
    TX-FRAME-BUF  _PSS-LEN @ /FRAME-HDR +
    UDP-SEND DUP 0<> IF DROP 1 PORT-DROP +! EXIT THEN DROP
    1 PORT-TX +!
    1 TX-SEQ +! ;

\ -- PORT-DST-SET ( b0 b1 b2 b3 -- )  change outbound destination IP --
: PORT-DST-SET  ( b0 b1 b2 b3 -- )  PORT-DST-IP IP! ;

\ -- Inbound reception via UDP-DISPATCH handler --
VARIABLE _POLL-RESULT   -1 _POLL-RESULT !
VARIABLE _PRX-DATA
VARIABLE _PRX-LEN

: _PORT-RX-HANDLER  ( src-ip sport data dlen -- )
    _PRX-LEN !  _PRX-DATA !  2DROP
    \ Validate the captured app frame before copying it or reading fields.
    _PRX-LEN @ /FRAME-HDR <
    _PRX-LEN @ PORT-FRAME-MAX > OR IF
        1 PORT-DROP +!  -1 _POLL-RESULT !  EXIT
    THEN
    _PRX-DATA @ 4 + W@ /FRAME-HDR + _PRX-LEN @ <> IF
        1 PORT-DROP +!  -1 _POLL-RESULT !  EXIT
    THEN
    _PRX-DATA @ FRAME-BUF _PRX-LEN @ CMOVE
    FRAME-SRC PORT@ DUP 0= IF
        DROP 1 PORT-DROP +!  -1 _POLL-RESULT !
    ELSE
        ROUTE-BUF !
        \ A route is all-or-nothing.  Delivering a bounded prefix would leave
        \ stale destination suffix bytes while reporting the frame as routed.
        FRAME-LEN ROUTE-BUF @ B.BYTES > IF
            1 PORT-DROP +!  -1 _POLL-RESULT !  EXIT
        THEN
        FRAME-DATA  ROUTE-BUF @ B.DATA
        FRAME-LEN
        CMOVE
        1 PORT-RX +!
        FRAME-SRC _POLL-RESULT !
    THEN ;

\ -- RECV-FRAME ( -- flag )  receive one §10 frame from UDP --
: RECV-FRAME  ( -- flag )
    -1 _POLL-RESULT !
    UDP-DISPATCH DROP
    _POLL-RESULT @ -1 <> ;

\ -- ROUTE-FRAME ( -- id|-1 )  receive and route one frame --
: ROUTE-FRAME  ( -- id|-1 )
    -1 _POLL-RESULT !
    UDP-DISPATCH DROP
    _POLL-RESULT @ ;

\ -- POLL ( -- id|-1 )  receive and route one data port frame --
: POLL  ( -- id|-1 )  ROUTE-FRAME ;

\ -- INGEST ( n -- received )  poll for up to n frames --
: INGEST  ( n -- received )
    0 SWAP
    0 DO POLL -1 <> IF 1 + THEN LOOP ;

\ -- .PORT-STATS ( -- )  port stats including TX counter --
: .PORT-STATS  ( -- )
    ."  ports=" PORT-COUNT @ .
    ."  rx=" PORT-RX @ .
    ."  tx=" PORT-TX @ .
    ."  drop=" PORT-DROP @ . ;

\ -- PORT-INIT ( -- )  bind UDP port and seed ARP for default dest --
: PORT-INIT  ( -- )
    10 0 0 2 PORT-DST-IP IP!
    PORT-DST-IP _PORT-BCAST-MAC ARP-INSERT
    PORT-UDP ['] _PORT-RX-HANDLER UDP-PORT-BIND DROP ;


\ =====================================================================
\  Networking Module Initialization
\ =====================================================================

MAC-INIT
10 64 0 2 IP-SET
PORT-INIT
