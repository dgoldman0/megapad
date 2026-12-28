\ SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
\ SPDX-License-Identifier: Apache-2.0
\ =====================================================================
\  uroko.f -- Uroko on-machine checker, kind registry, and base effects
\ =====================================================================
\
\  Uroko is the language of Leviathan, MegaPad with the LM1 chiplet.
\  It gives every word a checked stack effect and describes cells by
\  kinds inside ordinary Forth stack comments, as in:
\
\      ( buf: span  c: concept -- n: u )
\
\  MegaPad compiles each word with the BIOS's native compiler; this
\  module layers Uroko's kind registry, EFFECT table, and abstract
\  stack-effect and kind checker above it with no second code generator.
\  Akashic's docs/language/checker.md specifies the kinds and rules.
\
\  Load after KDOS:
\      ENTER-USERLAND
\      REQUIRE uroko.f

PROVIDED uroko.f

\ =====================================================================
\  1. Public Kind IDs, Error Codes, and Arena Layout
\ =====================================================================

 0 CONSTANT UK-CELL          1 CONSTANT UK-LIT
 2 CONSTANT UK-N             3 CONSTANT UK-U
 4 CONSTANT UK-FLAG          5 CONSTANT UK-CHAR
 6 CONSTANT UK-ADDR          7 CONSTANT UK-XT
 8 CONSTANT UK-TASK          9 CONSTANT UK-STRUCT
10 CONSTANT UK-TAGGED       11 CONSTANT UK-REF
12 CONSTANT UK-RECORD       13 CONSTANT UK-STRING
14 CONSTANT UK-VECTOR       15 CONSTANT UK-BYTES
16 CONSTANT UK-LIST         17 CONSTANT UK-HANDLE
255 CONSTANT UK-SPAN

 0 CONSTANT UERR-NONE        1 CONSTANT UERR-DECL
 2 CONSTANT UERR-UNDEF       3 CONSTANT UERR-MISMATCH
 4 CONSTANT UERR-BRANCH      5 CONSTANT UERR-LOOP-DEPTH
 6 CONSTANT UERR-RSTACK      7 CONSTANT UERR-I-AFTER-R
 8 CONSTANT UERR-KIND        9 CONSTANT UERR-MANAGED-MIX
10 CONSTANT UERR-HANDLE     11 CONSTANT UERR-WRITE-REF
12 CONSTANT UERR-STORE-REF  13 CONSTANT UERR-SPAN
14 CONSTANT UERR-XT-EFFECT  15 CONSTANT UERR-XT-UNKNOWN

\ Arena layout (66,368 bytes allocated once via ALLOCATE -> XMEM when active):
\   +0      kinds[96]       96 * 48   =  4608  (+0 name[32] +32 parent +40 aux)
\   +4608   effs[224]      224 * 200  = 44800  (+0 name[32] +32 flags +40 in[8] +104 out1[8] +168 out2[4])
\   +49408  cur_snap         1 * 912  =   912  (+0 sp +8 fl +16 rp +48 items[24*24] +624 ritems[12*24])
\   +50320  ctl_snaps[8]     8 * 912  =  7296
\   +57616  exit_snaps[4]    4 * 912  =  3648
\   +61264  swap_snap        1 * 912  =   912
\   +62176  srcbuf          2048 B             (captured : ... ; definition)
\   +64224  linebuf          512 B             (U: scratch)
\   +64736  namebuf          128 B             (name scratch)
\   +64864  tempbuf          256 B             (UROKO-KIND scratch)
\   +65120  in_names         256 B             (8 * 32 input span names)
\   +65376  inbuf            192 B             (8 * 24 popped call inputs)
\   +65568  ctl_meta         192 B             (8*3 cells: kind, depth, extra)
\   +65760  val_tmp           96 B             (4 * 24 temp abstract values)
\   +65856  state            512 B             (64 checker state cells)

VARIABLE _UA  0 _UA !

\ State cell indices inside _UA + 65856:
\   0 kind_cnt   1 base_kinds  2 eff_cnt     3 base_effs
\   4 find_cnt   5 last_err    6 strict      7 next_id
\   8 next_span  9 do_compile 10 start_err  11 cur_eff
\  12 has_decl  13 aborted    14 ctl_sp     15 exit_cnt
\  16 p_a       17 p_u        18 p_pos      19 b_a
\  20 b_u       21 b_pos      22 src_a      23 src_u
\  24 src_pos   25 in_def     26 def_len    27 tl_a
\  28 tl_u      29 tl_p       30 pe_id      31 pe_side
\  32 pe_nin    33 pe_no1     34 pe_no2     35 pe_alt2
\  36 pe_var    37 pe_sgrp    38 pe_dash    39 pe_err
\  40 pe_tka    41 pe_tku     42 pe_k       43 pe_ae
\  44 pe_hlds   45 pe_po      46 tl_t1a     47 tl_t1u
\  48 tl_t2a    49 tl_t2u     50 na         51 nu
\  52 tmp0      53 tmp1       54 tmp2       55 tmp3
\  56 tmp4      57 tmp5       58 tmp6       59 tmp7

: _US   ( i -- a )     CELLS _UA @ 65856 + + ;
: _US@  ( i -- v )     _US @ ;
: _US!  ( v i -- )     _US ! ;
: _US+  ( n i -- )     _US +! ;
: _UB   ( off -- a )   _UA @ + ;

: _U-FINDING!  ( err -- )
    DUP 5 _US!  0<> IF 1 4 _US+ THEN ;

: _U-UPPER  ( c -- c' )
    DUP [CHAR] a >= OVER [CHAR] z <= AND IF 32 - THEN ;

\ =====================================================================
\  2. Compact String, Cursor, Token-List, and Number Helpers
\ =====================================================================

: _U-COPY-UP31  ( a u dst -- )
    52 _US! 31 MIN 53 _US! 54 _US!
    53 _US@ 52 _US@ C!
    53 _US@ 0 ?DO
        54 _US@ I + C@ _U-UPPER
        52 _US@ 1 + I + C!
    LOOP ;

: _U-CSTR=  ( cbuf a u -- flag )
    54 _US! 53 _US! 52 _US!
    52 _US@ C@ 54 _US@ <> IF 0 EXIT THEN
    54 _US@ 0 ?DO
        52 _US@ 1 + I + C@
        53 _US@ I + C@ _U-UPPER
        <> IF 0 UNLOOP EXIT THEN
    LOOP -1 ;

: _U-STR=  ( a1 u1 a2 u2 -- flag )
    ROT OVER <> IF 2DROP DROP 0 EXIT THEN
    54 _US! 53 _US! 52 _US!
    54 _US@ 0 ?DO
        52 _US@ I + C@ _U-UPPER
        53 _US@ I + C@ _U-UPPER
        <> IF 0 UNLOOP EXIT THEN
    LOOP -1 ;

\ Read next space-delimited word from (a u) starting at pos -> ( wa wu next-pos )
: _U-NEXT-WS  ( a u pos -- wa wu next-pos )
    54 _US! 53 _US! 52 _US!
    BEGIN 54 _US@ 53 _US@ < WHILE
        52 _US@ 54 _US@ + C@ 32 <= IF 1 54 _US+ ELSE
            54 _US@ 55 _US!
            BEGIN 54 _US@ 53 _US@ < WHILE
                52 _US@ 54 _US@ + C@ 32 <= IF
                    52 _US@ 55 _US@ +  54 _US@ 55 _US@ -  54 _US@ EXIT
                THEN
                1 54 _US+
            REPEAT
            52 _US@ 55 _US@ +  54 _US@ 55 _US@ -  54 _US@ EXIT
        THEN
    REPEAT
    52 _US@ 0 54 _US@ ;

\ Find 0-based index of token (a u) in space-separated list (la lu), or -1
: _U-LIST-IDX  ( a u la lu -- idx )
    59 _US! 58 _US! 57 _US! 56 _US!
    0 0  ( pos idx )
    BEGIN
        >R >R 58 _US@ 59 _US@ R> _U-NEXT-WS
        R> SWAP >R  ( wa wu idx  R: next-pos )
        OVER 0<> WHILE
        >R 56 _US@ 57 _US@ _U-STR= IF R> R> DROP EXIT THEN
        R> 1 + R> SWAP
    REPEAT
    DROP 2DROP R> DROP -1 ;

: _U-HEX-DIG  ( c -- d ok )
    _U-UPPER
    DUP [CHAR] 0 >= OVER [CHAR] 9 <= AND IF [CHAR] 0 - -1 EXIT THEN
    DUP [CHAR] A >= OVER [CHAR] F <= AND IF [CHAR] A - 10 + -1 EXIT THEN
    DROP 0 0 ;

: _U-PARSE-NUM  ( a u -- val ok )
    53 _US! 52 _US!
    53 _US@ 0= IF 0 0 EXIT THEN
    0 54 _US!  10 55 _US!  0 56 _US!
    52 _US@ C@ [CHAR] - = IF -1 54 _US!  1 56 _US! THEN
    56 _US@ 53 _US@ >= IF 0 0 EXIT THEN
    56 _US@ 2 + 53 _US@ < IF
        52 _US@ 56 _US@ + C@ [CHAR] 0 =
        52 _US@ 56 _US@ + 1 + C@ _U-UPPER [CHAR] X = AND IF
            16 55 _US!  2 56 _US+
        THEN
    THEN
    56 _US@ 53 _US@ >= IF 0 0 EXIT THEN
    0 57 _US!
    53 _US@ 56 _US@ ?DO
        52 _US@ I + C@ _U-HEX-DIG
        0= IF DROP 0 0 UNLOOP EXIT THEN
        DUP 55 _US@ >= IF DROP 0 0 UNLOOP EXIT THEN
        57 _US@ 55 _US@ * + 57 _US!
    LOOP
    57 _US@ 54 _US@ IF NEGATE THEN -1 ;

\ =====================================================================
\  3. Kind Table & Refinement Hierarchy
\ =====================================================================

: _UK-ENTRY  ( id -- a )  48 * _UA @ + ;

: UROKO-REFINES?  ( k1 k2 -- flag )
    53 _US! 52 _US!  0 54 _US!
    BEGIN
        52 _US@ 0< IF 0 EXIT THEN
        52 _US@ 53 _US@ = IF -1 EXIT THEN
        54 _US@ 32 >= IF 0 EXIT THEN
        1 54 _US+
        52 _US@ _UK-ENTRY 32 + @ 52 _US!
    AGAIN ;

: _UK-ROOT  ( k -- root )
    52 _US!  0 53 _US!
    BEGIN
        52 _US@ _UK-ENTRY 32 + @ DUP 0< IF DROP 52 _US@ EXIT THEN
        53 _US@ 32 >= IF DROP 52 _US@ EXIT THEN
        1 53 _US+  52 _US!
    AGAIN ;

: _UK-PNUM?  ( k -- f )
    DUP UK-N = OVER UK-U = OR SWAP UK-CHAR = OR ;

: _UK-FIND  ( a u -- id found )
    57 _US! 56 _US!
    0 _US@ 0 ?DO
        I _UK-ENTRY 56 _US@ 57 _US@ _U-CSTR= IF I -1 UNLOOP EXIT THEN
    LOOP -1 0 ;

: _UK-ADD  ( a u parent aux -- id )
    0 _US@ 96 >= IF 2DROP 2DROP -1 EXIT THEN
    0 _US@ >R
    R@ _UK-ENTRY 40 + !
    R@ _UK-ENTRY 32 + !
    R@ _UK-ENTRY _U-COPY-UP31
    1 0 _US+  R> ;

: _UK-FIND-PARAM  ( form inner -- id found )
    53 _US! 52 _US!
    0 _US@ 0 ?DO
        I _UK-ENTRY 40 + @
        DUP 0xFF AND 52 _US@ =
        SWAP 8 RSHIFT 0xFF AND 53 _US@ = AND IF I -1 UNLOOP EXIT THEN
    LOOP -1 0 ;

: _UK-MAKE-LIST  ( inner -- id err )
    DUP UK-SPAN = IF DROP -1 UERR-DECL EXIT THEN
    DUP _UK-ROOT DUP UK-TAGGED = OVER UK-FLAG = OR SWAP UK-CHAR = OR
    0= IF DROP -1 UERR-DECL EXIT THEN
    DUP UK-TAGGED = IF DROP UK-LIST UERR-NONE EXIT THEN
    DUP 1 SWAP _UK-FIND-PARAM IF NIP UERR-NONE EXIT THEN DROP
    DUP >R _UK-ENTRY 32 + @ DUP 0< IF DROP UK-LIST ELSE RECURSE DROP THEN
    R> 8 LSHIFT 1 OR  S" list(?)" 2SWAP _UK-ADD
    DUP 0< IF UERR-DECL ELSE UERR-NONE THEN ;

: _UK-MAKE-HANDLE  ( inner -- id err )
    DUP UK-SPAN = IF DROP -1 UERR-DECL EXIT THEN
    DUP UK-REF UROKO-REFINES? OVER UK-LIST UROKO-REFINES? OR
    0= IF DROP -1 UERR-DECL EXIT THEN
    DUP UK-REF = IF DROP UK-HANDLE UERR-NONE EXIT THEN
    DUP 2 SWAP _UK-FIND-PARAM IF NIP UERR-NONE EXIT THEN DROP
    DUP >R _UK-ENTRY 32 + @ DUP 0< IF DROP UK-HANDLE ELSE
        DUP UK-REF UROKO-REFINES? OVER UK-LIST UROKO-REFINES? OR IF
            RECURSE DROP
        ELSE DROP UK-HANDLE THEN
    THEN
    R> 8 LSHIFT 2 OR  S" handle(?)" 2SWAP _UK-ADD
    DUP 0< IF UERR-DECL ELSE UERR-NONE THEN ;

: _UK-COMPAT  ( val-k param-k -- err )
    57 _US! 56 _US!
    57 _US@ UK-CELL = 57 _US@ UK-LIT = OR
    56 _US@ UK-CELL = 56 _US@ UK-LIT = OR OR
    56 _US@ 57 _US@ = OR IF UERR-NONE EXIT THEN
    56 _US@ 57 _US@ UROKO-REFINES? IF UERR-NONE EXIT THEN
    57 _US@ 56 _US@ UROKO-REFINES? IF UERR-NONE EXIT THEN
    56 _US@ _UK-ROOT 58 _US!  57 _US@ _UK-ROOT 59 _US!
    58 _US@ 59 _US@ = IF
        58 _US@ UK-TAGGED = 58 _US@ UK-HANDLE = OR IF UERR-MANAGED-MIX ELSE UERR-KIND THEN EXIT
    THEN
    56 _US@ UK-REF UROKO-REFINES? 57 _US@ UK-ADDR = AND IF UERR-NONE EXIT THEN
    58 _US@ UK-HANDLE = 59 _US@ UK-HANDLE = OR IF UERR-HANDLE EXIT THEN
    58 _US@ UK-TAGGED = 59 _US@ UK-TAGGED = OR IF UERR-MANAGED-MIX EXIT THEN
    58 _US@ UK-XT = 59 _US@ UK-XT = OR IF UERR-KIND EXIT THEN
    58 _US@ UK-TASK = 59 _US@ UK-TASK = OR IF UERR-KIND EXIT THEN
    58 _US@ _UK-PNUM? 58 _US@ UK-FLAG = OR
    59 _US@ _UK-PNUM? 59 _US@ UK-FLAG = OR AND IF UERR-NONE EXIT THEN
    58 _US@ UK-ADDR = 59 _US@ UK-FLAG = AND IF UERR-NONE EXIT THEN
    UERR-KIND ;

: _UK-JOIN  ( k1 k2 -- k )
    2DUP = IF DROP EXIT THEN
    OVER UK-LIT = IF NIP EXIT THEN
    DUP UK-LIT = IF DROP EXIT THEN
    OVER _UK-PNUM? OVER _UK-PNUM? AND IF 2DROP UK-N EXIT THEN
    2DROP UK-CELL ;

: _UK-INIT-BUILTINS  ( -- )
    0 0 _US!
    S" cell lit n u flag char addr xt task struct tagged ref record string vector bytes list handle"
    57 _US! 56 _US!  0 58 _US!
    BEGIN
        56 _US@ 57 _US@ 58 _US@ _U-NEXT-WS 58 _US!
        DUP 0<> WHILE
        0 _US@ CASE
             9 OF UK-ADDR ENDOF
            11 OF UK-TAGGED ENDOF
            12 OF UK-REF ENDOF
            13 OF UK-REF ENDOF
            14 OF UK-REF ENDOF
            15 OF UK-REF ENDOF
            16 OF UK-TAGGED ENDOF
            DUP DROP -1
        ENDCASE
        0 _UK-ADD DROP
    REPEAT 2DROP
    0 _US@ 1 _US! ;

\ =====================================================================
\  4. Effect Table & Initialization
\ =====================================================================

: _UE-ENTRY  ( id -- a )      200 * 4608 _UB + ;
: _UE-FL@    ( id -- f )      _UE-ENTRY 32 + @ ;
: _UE-FL!    ( f id -- )      _UE-ENTRY 32 + ! ;
: _UE-NIN    ( id -- n )      _UE-FL@ 8 RSHIFT 0xFF AND ;
: _UE-NOUT1  ( id -- n )      _UE-FL@ 16 RSHIFT 0xFF AND ;
: _UE-IN@    ( i id -- s )    _UE-ENTRY 40 + SWAP CELLS + @ ;
: _UE-IN!    ( s i id -- )    _UE-ENTRY 40 + SWAP CELLS + ! ;
: _UE-OUT1@  ( i id -- s )    _UE-ENTRY 104 + SWAP CELLS + @ ;
: _UE-OUT1!  ( s i id -- )    _UE-ENTRY 104 + SWAP CELLS + ! ;
: _UE-OUT2!  ( s i id -- )    _UE-ENTRY 168 + SWAP CELLS + ! ;

: _UE-FIND  ( a u -- id found )
    57 _US! 56 _US!
    2 _US@ 0= IF -1 0 EXIT THEN
    2 _US@ 1 -
    BEGIN DUP 0 >= WHILE
        DUP _UE-ENTRY C@ 0<> IF
            DUP _UE-ENTRY 56 _US@ 57 _US@ _U-CSTR= IF -1 EXIT THEN
        THEN
        1 -
    REPEAT DROP -1 0 ;

: _UE-ALLOC  ( -- id )
    2 _US@ 224 >= IF -1 EXIT THEN
    2 _US@  DUP _UE-ENTRY 200 0 FILL  1 2 _US+ ;

: _UE-SET-CNT  ( id nin nout1 nout2 extra -- )
    52 _US!
    0xFF AND 24 LSHIFT SWAP 0xFF AND 16 LSHIFT OR SWAP 0xFF AND 8 LSHIFT OR
    52 _US@ OR 1 OR SWAP _UE-FL! ;

\ Clean seed helper using state slots 46..51 & 55 (never R@ across ?DO!)
: _U-SEED-PRIMS-GROUP  ( la lu nin nout kin kout -- )
    51 _US! 50 _US! 49 _US! 48 _US! 47 _US! 46 _US!  0 29 _US!
    BEGIN
        46 _US@ 47 _US@ 29 _US@ _U-NEXT-WS 29 _US!
        DUP 0<> WHILE
        _UE-ALLOC DUP 0< IF DROP 2DROP EXIT THEN 55 _US!
        55 _US@ _UE-ENTRY _U-COPY-UP31
        55 _US@ 48 _US@ 49 _US@ 0 36 _UE-SET-CNT   \ base(32) | inferred(4)
        48 _US@ 0 ?DO 50 _US@ I 55 _US@ _UE-IN! LOOP
        49 _US@ 0 ?DO 51 _US@ I 55 _US@ _UE-OUT1! LOOP
    REPEAT 2DROP ;

: _U-SEED-CORE  ( -- )
    S" * / MOD AND OR XOR LSHIFT RSHIFT MAX" 2 1 UK-N UK-N _U-SEED-PRIMS-GROUP
    S" 2* 2/ NEGATE ABS INVERT CELLS"        1 1 UK-N UK-N _U-SEED-PRIMS-GROUP
    S" = <> < > <= >= U< U>"                 2 1 UK-CELL UK-FLAG _U-SEED-PRIMS-GROUP
    S" 0= 0<> 0< 0>"                         1 1 UK-CELL UK-FLAG _U-SEED-PRIMS-GROUP
    S" . U."                                 1 0 UK-CELL UK-CELL _U-SEED-PRIMS-GROUP
    S" CR"                                   0 0 UK-CELL UK-CELL _U-SEED-PRIMS-GROUP
    S" BL"                                   0 1 UK-CELL UK-CHAR _U-SEED-PRIMS-GROUP
    S" DEPTH"                                0 1 UK-CELL UK-U    _U-SEED-PRIMS-GROUP
    S" TRUE FALSE"                           0 1 UK-CELL UK-FLAG _U-SEED-PRIMS-GROUP ;

: _U-INIT  ( -- )
    _UA @ 0<> IF EXIT THEN
    66368 ALLOCATE ABORT" uroko: arena allocate failed"
    DUP _UA !  66368 0 FILL
    1 7 _US!  1 8 _US!
    _UK-INIT-BUILTINS
    _U-SEED-CORE ;

\ =====================================================================
\  5. Stack Comment, holds:, and kind: Parser
\ =====================================================================

: _UP-NEXT  ( -- a u )
    BEGIN 18 _US@ 17 _US@ < WHILE
        16 _US@ 18 _US@ + C@ 32 <= IF 1 18 _US+ ELSE
            16 _US@ 18 _US@ + C@ [CHAR] ) = IF
                16 _US@ 18 _US@ + 1  1 18 _US+ EXIT
            THEN
            18 _US@ 52 _US!
            BEGIN 18 _US@ 17 _US@ < WHILE
                16 _US@ 18 _US@ + C@
                DUP 32 <= OVER [CHAR] ) = OR IF DROP 16 _US@ 52 _US@ + 18 _US@ 52 _US@ - EXIT THEN
                [CHAR] ( = IF 1 18 _US+  16 _US@ 52 _US@ + 18 _US@ 52 _US@ - EXIT THEN
                1 18 _US+
            REPEAT
            16 _US@ 52 _US@ + 18 _US@ 52 _US@ - EXIT
        THEN
    REPEAT
    16 _US@ 0 ;

: _U-SCAN-PAREN  ( a u start -- in-a in-u next-pos closed )
    1 + DUP 55 _US! 54 _US!  53 _US! 52 _US!  1 56 _US!
    BEGIN 54 _US@ 53 _US@ < WHILE
        52 _US@ 54 _US@ + C@
        DUP [CHAR] ( = IF 1 56 _US+ THEN
        [CHAR] ) = IF
            -1 56 _US+
            56 _US@ 0= IF
                52 _US@ 55 _US@ +  54 _US@ 55 _US@ -  54 _US@ 1 +  -1 EXIT
            THEN
        THEN
        1 54 _US+
    REPEAT
    52 _US@ 55 _US@ +  53 _US@ 55 _US@ -  54 _US@  0 ;

: _UP-BALANCED  ( -- a u closed )
    18 _US@ 52 _US!  1 53 _US!
    BEGIN 18 _US@ 17 _US@ < WHILE
        16 _US@ 18 _US@ + C@
        DUP [CHAR] ( = IF 1 53 _US+ THEN
        [CHAR] ) = IF
            -1 53 _US+
            53 _US@ 0= IF 16 _US@ 52 _US@ +  18 _US@ 52 _US@ -  1 18 _US+ -1 EXIT THEN
        THEN
        1 18 _US+
    REPEAT
    16 _US@ 52 _US@ +  18 _US@ 52 _US@ -  0 ;

: _UP-SIMPLE-KIND  ( a u -- kind aux-eff err )
    2DUP S" span" _U-STR= IF 2DROP UK-SPAN 0 UERR-NONE EXIT THEN
    _UK-FIND IF
        DUP _UK-ENTRY 40 + @ DUP 0xFF AND 3 = IF
            8 RSHIFT 0xFFFF AND NIP UK-XT SWAP UERR-NONE EXIT
        THEN
        DROP 0 UERR-NONE EXIT
    THEN
    DROP UK-CELL 0 UERR-DECL ;

\ Parse kind without xt( ... ): plain, span, list( k ), handle( k )
: _U-PARSE-KIND-NOXT  ( -- kind aux-eff err )
    _UP-NEXT DUP 0= IF 2DROP UK-CELL 0 UERR-DECL EXIT THEN
    2DUP S" list(" _U-STR= >R
    2DUP S" handle(" _U-STR=
    DUP R@ OR IF
        >R 2DROP _UP-BALANCED 0= IF R> R> 2DROP 2DROP UK-CELL 0 UERR-DECL EXIT THEN
        16 _US@ >R 17 _US@ >R 18 _US@ >R
        17 _US! 16 _US! 0 18 _US!
        _UP-NEXT DUP 0= IF
            2DROP R> 18 _US! R> 17 _US! R> 16 _US! R> R> 2DROP UK-CELL 0 UERR-DECL EXIT
        THEN
        _UP-SIMPLE-KIND 55 _US! DROP
        R> 18 _US! R> 17 _US! R> 16 _US!
        55 _US@ UERR-NONE <> IF DROP R> R> 2DROP UK-CELL 0 UERR-DECL EXIT THEN
        R> R> DROP IF _UK-MAKE-HANDLE ELSE _UK-MAKE-LIST THEN
        0 SWAP EXIT
    THEN
    DROP R> DROP _UP-SIMPLE-KIND ;

: _U-VAR-TOK?  ( a u -- flag )
    2DUP S" ..." _U-STR= IF 2DROP -1 EXIT THEN
    2DUP S" .." _U-STR= IF 2DROP -1 EXIT THEN
    DUP 3 = IF OVER 1 + C@ [CHAR] * = IF 2DROP -1 EXIT THEN THEN
    2DROP 0 ;

: _U-PARSE-TOK?  ( a u -- flag )
    DUP 2 < IF 2DROP 0 EXIT THEN
    DROP C@ DUP 34 = SWAP [CHAR] < = OR ;

: _U-COLON-END?  ( a u -- flag )
    DUP 2 < IF 2DROP 0 EXIT THEN  1 - + C@ [CHAR] : = ;

: _U-NAME-FACT  ( a u -- fact )
    2DUP S" 0" _U-STR= >R 2DUP S" false" _U-STR= R> OR IF 2DROP 1 EXIT THEN
    2DUP S" true" _U-STR= >R 2DUP S" -1" _U-STR= R> OR IF 2DROP 2 EXIT THEN
    _U-PARSE-NUM IF 0= IF 1 ELSE 2 THEN EXIT THEN DROP 0 ;

\ Flat effect parser for xt( ... ) -> ( eff-id err )
: _U-PARSE-EFF-FLAT  ( a u -- eff-id err )
    16 _US@ >R 17 _US@ >R 18 _US@ >R
    17 _US! 16 _US! 0 18 _US!
    _UE-ALLOC DUP 0< IF DROP R> 18 _US! R> 17 _US! R> 16 _US! -1 UERR-DECL EXIT THEN
    >R  0 0 0 0  ( side ni no err_and_var  R: saved... id )
    \ Use slots 52..55? No, _U-STR= clobbers 52..54! Keep flat counters on R or clean slots 46..51!
    2DROP 2DROP
    R> 46 _US!  0 47 _US! 0 48 _US! 0 49 _US! 0 50 _US! 0 51 _US!
    \ 46=id 47=side 48=ni 49=no 50=err 51=var_sgrp(low8=var, high8=sgrp)
    BEGIN _UP-NEXT DUP 0<> WHILE
        2DUP S" --" _U-STR= IF 2DROP 1 47 _US!
        ELSE 2DUP _U-VAR-TOK? IF 2DROP 51 _US@ 1 OR 51 _US!
        ELSE 2DUP _U-PARSE-TOK? IF 2DROP
        ELSE 2DUP _U-COLON-END? IF
            2DROP _U-PARSE-KIND-NOXT
            DUP UERR-NONE <> IF 50 _US! 2DROP ELSE
                2DROP DUP UK-SPAN = IF
                    DROP 51 _US@ 256 + 51 _US!
                    51 _US@ 8 RSHIFT 12 LSHIFT
                    DUP UK-ADDR OR 0x100 OR
                    47 _US@ 0= IF 48 _US@ 8 < IF 48 _US@ 46 _US@ _UE-IN! 1 48 _US+ ELSE DROP THEN
                    ELSE 49 _US@ 8 < IF 49 _US@ 46 _US@ _UE-OUT1! 1 49 _US+ ELSE DROP THEN THEN
                    UK-U OR 0x200 OR
                    47 _US@ 0= IF 48 _US@ 8 < IF 48 _US@ 46 _US@ _UE-IN! 1 48 _US+ ELSE DROP THEN
                    ELSE 49 _US@ 8 < IF 49 _US@ 46 _US@ _UE-OUT1! 1 49 _US+ ELSE DROP THEN THEN
                ELSE
                    47 _US@ 0= IF 48 _US@ 8 < IF 48 _US@ 46 _US@ _UE-IN! 1 48 _US+ ELSE DROP THEN
                    ELSE 49 _US@ 8 < IF 49 _US@ 46 _US@ _UE-OUT1! 1 49 _US+ ELSE DROP THEN THEN
                THEN
            THEN
        ELSE
            2DROP UK-CELL
            47 _US@ 0= IF 48 _US@ 8 < IF 48 _US@ 46 _US@ _UE-IN! 1 48 _US+ ELSE DROP THEN
            ELSE 49 _US@ 8 < IF 49 _US@ 46 _US@ _UE-OUT1! 1 49 _US+ ELSE DROP THEN THEN
        THEN THEN THEN THEN
    REPEAT 2DROP
    46 _US@ 48 _US@ 49 _US@ 0 51 _US@ 1 AND IF 2 ELSE 0 THEN _UE-SET-CNT
    R> 18 _US! R> 17 _US! R> 16 _US!
    46 _US@  47 _US@ 0= IF UERR-DECL ELSE 50 _US@ THEN ;

: _U-PARSE-KIND  ( -- kind aux-eff err )
    _UP-NEXT DUP 0= IF 2DROP UK-CELL 0 UERR-DECL EXIT THEN
    2DUP S" xt(" _U-STR= IF
        2DROP _UP-BALANCED 0= IF 2DROP UK-CELL 0 UERR-DECL EXIT THEN
        _U-PARSE-EFF-FLAT >R 1 + R> UK-XT -ROT EXIT
    THEN
    DUP NEGATE 18 _US+ 2DROP _U-PARSE-KIND-NOXT ;

: _UPEF-PUSH  ( slot -- )
    31 _US@ 0= IF
        32 _US@ 8 < IF 32 _US@ 30 _US@ _UE-IN! 1 32 _US+ ELSE DROP THEN
    ELSE 35 _US@ 0= IF
        33 _US@ 8 < IF 33 _US@ 30 _US@ _UE-OUT1! 1 33 _US+ ELSE DROP THEN
    ELSE
        34 _US@ 4 < IF 34 _US@ 30 _US@ _UE-OUT2! 1 34 _US+ ELSE DROP THEN
    THEN THEN ;

: _U-FIND-SPAN-SRC  ( a u -- part-of )
    57 _US! 56 _US!
    BEGIN 57 _US@ 1 > WHILE
        56 _US@ 57 _US@ 1 - + C@ [CHAR] ' = IF -1 57 _US+ ELSE
            32 _US@ 0 ?DO
                I 32 * 65120 _UB + 56 _US@ 57 _US@ _U-CSTR= IF I 1 + UNLOOP EXIT THEN
            LOOP 0 EXIT
        THEN
    REPEAT 0 ;

: _U-PARSE-EFFECT  ( a u -- eff-id err )
    17 _US! 16 _US! 0 18 _US!
    _UE-ALLOC DUP 0< IF DROP -1 UERR-DECL EXIT THEN
    30 _US!  0 31 _US! 0 32 _US! 0 33 _US! 0 34 _US!
    0 35 _US! 0 36 _US! 0 37 _US! 0 38 _US! 0 39 _US!
    8 0 ?DO 0 I 32 * 65120 _UB + C! LOOP
    BEGIN _UP-NEXT DUP 0<> WHILE
        2DUP S" --" _U-STR= IF 2DROP 1 31 _US! -1 38 _US!
        ELSE 2DUP S" |" _U-STR= IF 2DROP 31 _US@ IF -1 35 _US! ELSE -1 36 _US! THEN
        ELSE 2DUP _U-VAR-TOK? IF 2DROP -1 36 _US!
        ELSE 2DUP _U-PARSE-TOK? IF 2DROP
        ELSE 2DUP _U-COLON-END? IF
            41 _US! 40 _US!
            40 _US@ 41 _US@ S" holds:" _U-STR= 44 _US!
            _U-PARSE-KIND DUP UERR-NONE <> IF 39 _US! 2DROP ELSE
                DROP 43 _US! 42 _US!
                44 _US@ IF
                    42 _US@ UK-SPAN = IF UERR-DECL 39 _US! ELSE
                        UK-ADDR 42 _US@ 18 LSHIFT OR 43 _US@ 34 LSHIFT OR _UPEF-PUSH
                    THEN
                ELSE 42 _US@ UK-SPAN = IF
                    1 37 _US+  0 45 _US!
                    31 _US@ 0= IF
                        32 _US@ 8 < IF 40 _US@ 41 _US@ 1 - 32 _US@ 32 * 65120 _UB + _U-COPY-UP31 THEN
                    ELSE
                        40 _US@ 41 _US@ 1 - 2DUP + 1 - C@ [CHAR] ' = IF
                            _U-FIND-SPAN-SRC 45 _US!
                        ELSE 2DROP THEN
                    THEN
                    37 _US@ 12 LSHIFT 45 _US@ 26 LSHIFT OR
                    DUP UK-ADDR OR 0x100 OR _UPEF-PUSH
                    UK-U OR 0x200 OR _UPEF-PUSH
                ELSE
                    42 _US@ 43 _US@ 34 LSHIFT OR _UPEF-PUSH
                THEN THEN
            THEN
        ELSE
            2DUP _U-NAME-FACT >R
            2DUP S" true" _U-STR= >R 2DUP S" false" _U-STR= R> OR IF 2DROP UK-FLAG
            ELSE 2DUP _U-PARSE-NUM IF DROP 2DROP UK-LIT ELSE DROP 2DROP UK-CELL THEN THEN
            31 _US@ IF R> 16 LSHIFT OR ELSE R> DROP THEN _UPEF-PUSH
        THEN THEN THEN THEN THEN
    REPEAT 2DROP
    38 _US@ 0= IF -1 2 _US+ -1 UERR-NONE EXIT THEN
    30 _US@ 32 _US@ 33 _US@ 34 _US@
    36 _US@ IF 2 ELSE 0 THEN  35 _US@ IF 8 OR THEN  _UE-SET-CNT
    30 _US@ 39 _US@ ;

: _U-PARSE-HOLDS  ( a u -- kind eff is-decl err )
    17 _US! 16 _US! 0 18 _US!
    _UP-NEXT S" holds:" _U-STR= 0= IF 0 0 0 UERR-NONE EXIT THEN
    _U-PARSE-KIND 45 _US! 43 _US! 42 _US!
    42 _US@ UK-SPAN = IF 0 0 -1 UERR-DECL EXIT THEN
    _UP-NEXT NIP 0<> IF 0 0 -1 UERR-DECL EXIT THEN
    42 _US@ 43 _US@ -1 45 _US@ ;

: _U-PARSE-KIND-DECL  ( a u -- is-decl err )
    17 _US! 16 _US! 0 18 _US!
    _UP-NEXT S" kind:" _U-STR= 0= IF 0 UERR-NONE EXIT THEN
    _UP-NEXT DUP 0= IF 2DROP -1 UERR-DECL EXIT THEN
    41 _US! 40 _US!
    40 _US@ 41 _US@ S" span" _U-STR= IF -1 UERR-DECL EXIT THEN
    40 _US@ 41 _US@ _UK-FIND IF 1 _US@ < IF -1 UERR-DECL EXIT THEN ELSE DROP THEN
    _U-PARSE-KIND 45 _US! 43 _US! 42 _US!
    45 _US@ UERR-NONE <> IF -1 45 _US@ EXIT THEN
    _UP-NEXT NIP 0<> IF -1 UERR-DECL EXIT THEN
    42 _US@ UK-SPAN = IF -1 UERR-DECL EXIT THEN
    42 _US@ UK-XT = 43 _US@ 0<> AND IF
        43 _US@ 1 - _UE-FL@ 2 AND 0<> IF -1 UERR-DECL EXIT THEN
        40 _US@ 41 _US@ _UK-FIND IF
            _UK-ENTRY 40 + @ DUP 0xFF AND 3 <> IF DROP -1 UERR-DECL EXIT THEN
            8 RSHIFT 0xFFFF AND 43 _US@ <> IF -1 UERR-DECL EXIT THEN
            -1 UERR-NONE EXIT
        ELSE DROP THEN
        40 _US@ 41 _US@ UK-XT 43 _US@ 8 LSHIFT 3 OR _UK-ADD
        0< IF -1 UERR-DECL ELSE -1 UERR-NONE THEN EXIT
    THEN
    42 _US@ UK-CELL = 42 _US@ UK-XT = OR IF -1 UERR-DECL EXIT THEN
    40 _US@ 41 _US@ _UK-FIND IF
        DUP _UK-ENTRY 40 + @ 0xFF AND 3 = IF DROP -1 UERR-DECL EXIT THEN
        _UK-ENTRY 32 + @ 42 _US@ <> IF -1 UERR-DECL EXIT THEN
        -1 UERR-NONE EXIT
    ELSE DROP THEN
    40 _US@ 41 _US@ 42 _US@ 0x10000 _UK-ADD
    0< IF -1 UERR-DECL ELSE -1 UERR-NONE THEN ;

\ =====================================================================
\  6. Public EFFECT & UROKO-KIND Words (Executed Live at Load Time)
\ =====================================================================

: _U-REG-EFFECT  ( na nu ea eu -- err )
    _U-INIT 2SWAP 51 _US! 50 _US!
    _U-PARSE-EFFECT DUP UERR-NONE <> IF NIP _U-FINDING! 5 _US@ EXIT THEN
    DROP DUP 0< IF DROP UERR-DECL _U-FINDING! UERR-DECL EXIT THEN
    >R 50 _US@ 51 _US@ R> _UE-ENTRY _U-COPY-UP31 UERR-NONE ;

: EFFECT  ( "name" -- )
    _U-INIT
    BL WORD COUNT DUP 0= IF 2DROP EXIT THEN
    31 MIN 48 _US!  64736 _UB 48 _US@ MOVE
    10 WORD COUNT 49 _US! 47 _US!  0
    BEGIN DUP 49 _US@ < WHILE
        47 _US@ OVER + C@ [CHAR] ( = IF
            47 _US@ 49 _US@ ROT _U-SCAN-PAREN
            0= IF 2DROP DROP UERR-DECL _U-FINDING! EXIT THEN
            DROP 64736 _UB 48 _US@ 2SWAP _U-REG-EFFECT DROP EXIT
        THEN
        1 +
    REPEAT DROP UERR-DECL _U-FINDING! ;

: UROKO-KIND  ( "name" "base" -- )
    _U-INIT
    BL WORD COUNT DUP 0= IF 2DROP UERR-DECL _U-FINDING! EXIT THEN
    31 MIN 48 _US!  64736 _UB 48 _US@ MOVE
    10 WORD COUNT 180 MIN 49 _US!
    64864 _UB 256 0 FILL
    S" kind: " 64864 _UB SWAP MOVE
    64736 _UB 64864 _UB 6 + 48 _US@ MOVE
    32 64864 _UB 6 + 48 _US@ + C!
    64864 _UB 7 + 48 _US@ + 49 _US@ MOVE
    64864 _UB 7 48 _US@ + 49 _US@ + _U-PARSE-KIND-DECL NIP _U-FINDING! ;

\ =====================================================================
\  7. Base Word Effect Declarations (BIOS & KDOS)
\ =====================================================================

EFFECT HERE      ( -- a: addr )
EFFECT ALLOT     ( n: n -- )
EFFECT FILL      ( a: addr u: u c: char -- )
EFFECT MOVE      ( src: addr dst: addr u: u -- )
EFFECT CMOVE     ( src: addr dst: addr u: u -- )
EFFECT CMOVE>    ( src: addr dst: addr u: u -- )
EFFECT OFF       ( a: addr -- )
EFFECT ON        ( a: addr -- )
EFFECT 2@        ( a: addr -- x1 x2 )
EFFECT 2!        ( x1 x2 a: addr -- )
EFFECT ALLOCATE  ( u: u -- a: addr ior: n )
EFFECT FREE      ( a: addr -- )
EFFECT RESIZE    ( a1: addr u: u -- a2: addr ior: n )

EFFECT COMPARE   ( s1: span s2: span -- n: n )
EFFECT COUNT     ( a: addr -- s: span )
EFFECT SOURCE    ( -- s: span )
EFFECT TYPE      ( s: span -- )
EFFECT ACCEPT    ( buf: span -- n: u )
EFFECT EMIT      ( c: char -- )
EFFECT KEY       ( -- c: char )

EFFECT WITHIN    ( n: n lo: n hi: n -- f: flag )

EFFECT COLS            ( -- cols: u )
EFFECT ROWS            ( -- rows: u )
EFFECT TERMSIZE        ( -- cols: u rows: u )
EFFECT RESIZED?        ( -- resized: flag )
EFFECT RESIZE-DENIED?  ( -- denied: flag )
EFFECT RESIZE-REQUEST  ( cols: u rows: u -- )

EFFECT HBW-BASE      ( -- a: addr )
EFFECT HBW-SIZE      ( -- u: u )
EFFECT EXT-MEM-BASE  ( -- a: addr )
EFFECT EXT-MEM-SIZE  ( -- u: u )
EFFECT VRAM-BASE     ( -- a: addr )
EFFECT VRAM-SIZE     ( -- u: u )
EFFECT N-FULL        ( -- n: u )
EFFECT MICRO?        ( id: u -- micro: flag )
EFFECT KERNEL?       ( xt -- is-kernel: flag )
EFFECT KERNEL-RUN    ( arg xt core: u -- status: n )
EFFECT KERNEL-WAIT   ( core: u -- result: n )
EFFECT KERNEL-STATUS ( core: u -- xt )
EFFECT KERNEL-RESULT@ ( core: u -- result: n )

EFFECT _RELOC-ACTIVE  ( -- holds: flag )
EFFECT _RELOC-COUNT   ( -- holds: u )
EFFECT _RELOC-BUF     ( -- holds: addr )
EFFECT _RELOC-CAP     ( -- holds: u )

: _U-MARK-BASE  ( -- )
    2 _US@ 3 _US!
    2 _US@ 0 ?DO I _UE-FL@ 32 OR I _UE-FL! LOOP ;
_U-MARK-BASE

\ =====================================================================
\  8. Abstract Interpreter State & Primitive Engine
\ =====================================================================

: _USN-CUR   ( -- a )       49408 _UB ;
: _USN-CTL   ( i -- a )     912 * 50320 _UB + ;
: _USN-EX    ( i -- a )     912 * 57616 _UB + ;
: _USN-DEP   ( sn -- d )    DUP @ SWAP 8 + @ - ;
: _USN-IT    ( i sn -- a )  48 + SWAP 24 * + ;
: _USN-RIT   ( i sn -- a )  624 + SWAP 24 * + ;
: _UT-BUF    ( i -- a )     24 * 65760 _UB + ;
: _UV-ST     ( m id sp b -- )  >R R@ 16 + ! R@ 8 + ! R> ! ;
: _UV-LD     ( b -- m id sp )  >R R@ @ R@ 8 + @ R> 16 + @ ;
: _U-NID     ( -- id )      7 _US@ DUP 1 + 7 _US! ;
: _U-NSP     ( -- s )       8 _US@ DUP 1 + 8 _US! ;

: _U-PUSH  ( m id sp -- )
    _USN-CUR @ DUP 24 >= IF DROP 2DROP DROP -1 13 _US! EXIT THEN
    DUP 1 + _USN-CUR !  _USN-CUR _USN-IT _UV-ST ;

: _U-MAKE-INPUT  ( -- m id sp )
    _USN-CUR 8 + @ DUP 52 _US!  1 + _USN-CUR 8 + !
    12 _US@ IF
        11 _US@ _UE-NIN DUP 0<> IF
            1 - 52 _US@ - DUP 0 >= IF
                11 _US@ _UE-IN@ 53 _US!
                53 _US@ 0xFF AND
                53 _US@ 8 RSHIFT 0xF AND 8 LSHIFT OR
                53 _US@ 18 RSHIFT 0xFF AND DUP 16 LSHIFT ROT OR SWAP
                53 _US@ 34 RSHIFT 0xFFFF AND SWAP 0<> IF 24 LSHIFT ELSE 40 LSHIFT THEN OR
                _U-NID
                53 _US@ 12 RSHIFT 0xF AND DUP 0<> IF 10000 + THEN
                EXIT
            THEN
        THEN DROP
    THEN
    UK-CELL _U-NID 0 ;

: _U-POP  ( -- m id sp )
    _USN-CUR @ DUP 0= IF DROP _U-MAKE-INPUT EXIT THEN
    1 - DUP _USN-CUR !  _USN-CUR _USN-IT _UV-LD ;

: _U-RPUSH  ( m id sp -- )
    _USN-CUR 16 + @ DUP 12 >= IF DROP 2DROP DROP UERR-RSTACK _U-FINDING! -1 13 _US! EXIT THEN
    DUP 1 + _USN-CUR 16 + !  _USN-CUR _USN-RIT _UV-ST ;

: _U-RPOP  ( -- m id sp ok )
    _USN-CUR 16 + @ DUP 0= IF DROP 0 0 0 0 EXIT THEN
    1 - DUP _USN-CUR 16 + !  _USN-CUR _USN-RIT _UV-LD -1 ;

: _U-RPEEK  ( off -- a ok )
    _USN-CUR 16 + @ 1 - SWAP - DUP 0< IF DROP 0 0 EXIT THEN
    _USN-CUR _USN-RIT -1 ;

: _U-CHK-K  ( m pk -- )
    SWAP 0xFF AND SWAP _UK-COMPAT DUP UERR-NONE <> IF _U-FINDING! ELSE DROP THEN ;

: _U-CHK-SPAN  ( ab lb -- )
    OVER @ UK-ADDR _U-CHK-K  DUP @ UK-U _U-CHK-K
    SWAP 16 + @ 0xFFFFFFFF AND 52 _US!
    16 + @ DUP 0xFFFFFFFF AND 53 _US!  32 RSHIFT 0xFFFFFFFF AND 54 _US!
    52 _US@ 0= 53 _US@ 0= AND IF EXIT THEN
    52 _US@ 53 _US@ = IF EXIT THEN
    52 _US@ 0<> 54 _US@ 52 _US@ = AND IF EXIT THEN
    52 _US@ 0<> 53 _US@ 0<> AND IF UERR-SPAN _U-FINDING! THEN ;

: _U-EFF-EQ?  ( e1 e2 -- f )
    2DUP = IF 2DROP -1 EXIT THEN
    1 - SWAP 1 -  2DUP _UE-NIN SWAP _UE-NIN <> IF 2DROP 0 EXIT THEN
    _UE-NOUT1 SWAP _UE-NOUT1 = ;

: _U-APPLY  ( eff-id -- )
    46 _US!
    46 _US@ _UE-FL@ 2 AND 0<> IF UERR-MISMATCH _U-FINDING! -1 13 _US! EXIT THEN
    46 _US@ _UE-NIN 47 _US!  46 _US@ _UE-NOUT1 48 _US!
    47 _US@ 0 ?DO _U-POP  47 _US@ 1 - I - 24 * 65376 _UB + _UV-ST LOOP
    47 _US@ 0 ?DO
        I 46 _US@ _UE-IN@ 49 _US!
        I 24 * 65376 _UB +
        49 _US@ 8 RSHIFT 0xF AND DUP 1 = IF
            DROP I 1 + 47 _US@ < IF DUP I 1 + 24 * 65376 _UB + _U-CHK-SPAN THEN DROP
        ELSE 2 = IF DROP ELSE
            DUP @ 49 _US@ 0xFF AND _U-CHK-K
            49 _US@ 34 RSHIFT 0xFFFF AND DUP 0<> IF
                OVER @ 40 RSHIFT 0xFFFF AND DUP 0<> IF
                    SWAP _U-EFF-EQ? 0= IF UERR-XT-EFFECT _U-FINDING! THEN
                ELSE 2DROP THEN
            ELSE DROP THEN
            DROP
        THEN THEN
    LOOP
    8 _US@ 50 _US!
    48 _US@ 0 ?DO
        I 46 _US@ _UE-OUT1@ 49 _US!
        49 _US@ 0xFF AND
        49 _US@ 8 RSHIFT 0xF AND 8 LSHIFT OR
        49 _US@ 16 RSHIFT 3 AND 12 LSHIFT OR
        49 _US@ 18 RSHIFT 0xFF AND DUP 16 LSHIFT ROT OR SWAP
        49 _US@ 34 RSHIFT 0xFFFF AND SWAP 0<> IF 24 LSHIFT ELSE 40 LSHIFT THEN OR
        46 _US@ _UE-FL@ 16 AND 0<> IF 2 56 LSHIFT OR THEN
        _U-NID
        49 _US@ 26 RSHIFT 0xFF AND DUP 0<> IF
            1 - 24 * 65376 _UB + 16 + @ 0xFFFFFFFF AND
        ELSE DROP 49 _US@ 12 RSHIFT 0xF AND DUP 0<> IF
            50 _US@ + DUP 8 _US@ >= IF DUP 1 + 8 _US! THEN
        THEN THEN
        _U-PUSH
    LOOP ;

\ Arithmetic / memory / execute special primitives
: _U-P-ADD  ( -- )
    _U-POP 1 _UT-BUF _UV-ST  _U-POP 0 _UT-BUF _UV-ST
    0 _UT-BUF @ 0xFF AND _UK-ROOT
    DUP UK-TAGGED = OVER UK-HANDLE = OR OVER UK-XT = OR SWAP UK-TASK = OR
    1 _UT-BUF @ 0xFF AND _UK-ROOT
    DUP UK-TAGGED = OVER UK-HANDLE = OR OVER UK-XT = OR SWAP UK-TASK = OR OR IF
        UERR-MANAGED-MIX _U-FINDING! UK-CELL _U-NID 0 _U-PUSH EXIT
    THEN
    0 _UT-BUF @ 0xFF AND UK-ADDR UROKO-REFINES? IF
        UK-ADDR
        1 _UT-BUF @ 16 RSHIFT 0xFF AND DUP 0<> IF
            16 LSHIFT OR  1 _UT-BUF @ 24 RSHIFT 0xFFFF AND 24 LSHIFT OR
        ELSE DROP 0 _UT-BUF @ 56 RSHIFT 2 AND 0<> IF
            0 _UT-BUF @ 0xFFFFFF 16 LSHIFT AND OR  2 56 LSHIFT OR
        THEN THEN
        _U-NID 0 _UT-BUF 16 + @ _U-PUSH EXIT
    THEN
    1 _UT-BUF @ 0xFF AND UK-ADDR UROKO-REFINES? IF
        UK-ADDR
        0 _UT-BUF @ 16 RSHIFT 0xFF AND DUP 0<> IF
            16 LSHIFT OR  0 _UT-BUF @ 24 RSHIFT 0xFFFF AND 24 LSHIFT OR
        ELSE DROP 1 _UT-BUF @ 56 RSHIFT 2 AND 0<> IF
            1 _UT-BUF @ 0xFFFFFF 16 LSHIFT AND OR  2 56 LSHIFT OR
        THEN THEN
        _U-NID 1 _UT-BUF 16 + @ _U-PUSH EXIT
    THEN
    UK-N _U-NID 0 _U-PUSH ;

: _U-P-SUB  ( -- )
    _U-POP 1 _UT-BUF _UV-ST  _U-POP 0 _UT-BUF _UV-ST
    0 _UT-BUF @ 0xFF AND UK-ADDR UROKO-REFINES?
    1 _UT-BUF @ 0xFF AND UK-ADDR UROKO-REFINES? AND IF UK-N _U-NID 0 _U-PUSH EXIT THEN
    0 _UT-BUF @ 0xFF AND UK-ADDR UROKO-REFINES? IF UK-ADDR _U-NID 0 _UT-BUF 16 + @ _U-PUSH EXIT THEN
    UK-N _U-NID 0 _U-PUSH ;

: _U-P-MIN  ( -- )
    _U-POP 1 _UT-BUF _UV-ST  _U-POP 0 _UT-BUF _UV-ST
    0 _UT-BUF @ UK-N _U-CHK-K  1 _UT-BUF @ UK-N _U-CHK-K
    UK-U _U-NID
    0 _UT-BUF 16 + @ 0xFFFFFFFF AND
    1 _UT-BUF 16 + @ 0xFFFFFFFF AND 32 LSHIFT OR  _U-PUSH ;

: _U-P-FETCH  ( ret-k -- )
    _U-POP 0 _UT-BUF _UV-ST  0 _UT-BUF @ 0xFF AND
    DUP _UK-ROOT UK-HANDLE = IF 2DROP UERR-HANDLE _U-FINDING! UK-CELL _U-NID 0 _U-PUSH EXIT THEN
    UK-ADDR _UK-COMPAT DUP UERR-NONE <> IF _U-FINDING! DROP UK-CELL _U-NID 0 _U-PUSH EXIT THEN DROP
    0 _UT-BUF @ 16 RSHIFT 0xFF AND DUP 0<> IF
        NIP  0 _UT-BUF @ 24 RSHIFT 0xFFFF AND 40 LSHIFT OR  _U-NID 0 _U-PUSH EXIT
    THEN DROP _U-NID 0 _U-PUSH ;

: _U-P-STORE  ( -- )
    _U-POP 1 _UT-BUF _UV-ST  _U-POP 0 _UT-BUF _UV-ST
    1 _UT-BUF @ 0xFF AND
    DUP _UK-ROOT UK-HANDLE = IF DROP UERR-HANDLE _U-FINDING! EXIT THEN
    DUP UK-REF UROKO-REFINES? IF DROP UERR-WRITE-REF _U-FINDING! EXIT THEN
    UK-ADDR _UK-COMPAT DUP UERR-NONE <> IF _U-FINDING! EXIT THEN DROP
    0 _UT-BUF @ 0xFF AND UK-REF UROKO-REFINES? IF UERR-STORE-REF _U-FINDING! EXIT THEN
    1 _UT-BUF @ 16 RSHIFT 0xFF AND DUP 0<> IF
        0 _UT-BUF @ SWAP _U-CHK-K
        1 _UT-BUF @ 24 RSHIFT 0xFFFF AND DUP 0<> IF
            0 _UT-BUF @ 40 RSHIFT 0xFFFF AND DUP 0<> IF
                SWAP _U-EFF-EQ? 0= IF UERR-XT-EFFECT _U-FINDING! THEN
            ELSE 2DROP UERR-XT-EFFECT _U-FINDING! THEN
        ELSE DROP THEN
    ELSE DROP THEN ;

: _U-P-EXEC  ( -- )
    _U-POP 0 _UT-BUF _UV-ST
    0 _UT-BUF @ 0xFF AND UK-XT _UK-COMPAT DUP UERR-NONE <> IF _U-FINDING! -1 13 _US! EXIT THEN DROP
    0 _UT-BUF @ 40 RSHIFT 0xFFFF AND DUP 0= IF DROP UERR-XT-UNKNOWN _U-FINDING! -1 13 _US! EXIT THEN
    1 - _U-APPLY ;

\ =====================================================================
\  9. Control Flow & Return-Stack Abstract Rules
\ =====================================================================

: _U-CM  ( i off -- a )  SWAP 24 * + 65568 _UB + ;

: _U-CTL-PUSH  ( kind depth -- )
    14 _US@ DUP 8 >= IF 2DROP DROP UERR-BRANCH _U-FINDING! -1 13 _US! EXIT THEN
    DUP >R  8 _U-CM !  R@ 0 _U-CM !
    _USN-CUR R@ _USN-CTL 912 MOVE  R> 1 + 14 _US! ;

: _U-JOIN  ( snap -- )
    52 _US!
    52 _US@ _USN-DEP _USN-CUR _USN-DEP <> IF UERR-BRANCH _U-FINDING! -1 13 _US! EXIT THEN
    52 _US@ 16 + @ _USN-CUR 16 + @ <> IF UERR-RSTACK _U-FINDING! -1 13 _US! EXIT THEN
    52 _US@ @ _USN-CUR @ MIN 0 ?DO
        I 52 _US@ _USN-IT @ 0xFF AND
        I _USN-CUR _USN-IT @ 0xFF AND  _UK-JOIN
        I _USN-CUR _USN-IT @ 0xFF INVERT AND OR  I _USN-CUR _USN-IT !
    LOOP ;

: _U-CTL-OP  ( idx -- )
    CASE
        0 OF _U-POP 0 _UT-BUF _UV-ST  1 _USN-CUR _USN-DEP _U-CTL-PUSH
             0 14 _US@ 1 - 16 _U-CM ! ENDOF                                       \ IF
        1 OF                                                                      \ ELSE
            14 _US@ 0= IF UERR-BRANCH _U-FINDING! -1 13 _US! EXIT THEN
            14 _US@ 1 - DUP 0 _U-CM @ 1 <> IF DROP UERR-BRANCH _U-FINDING! -1 13 _US! EXIT THEN
            >R
            60 _US@ R@ 16 _U-CM !  0 60 _US!
            _USN-CUR 61264 _UB 912 MOVE
            R@ _USN-CTL _USN-CUR 912 MOVE
            61264 _UB R@ _USN-CTL 912 MOVE  2 R> 0 _U-CM !
        ENDOF
        2 OF                                                                      \ THEN
            14 _US@ 0= IF UERR-BRANCH _U-FINDING! -1 13 _US! EXIT THEN
            14 _US@ 1 - DUP 14 _US!
            DUP 0 _U-CM @ DUP 1 = SWAP 2 = OR 0= IF DROP UERR-BRANCH _U-FINDING! -1 13 _US! EXIT THEN
            DUP 16 _U-CM @  ( idx saved-exited )
            60 _US@ IF
                IF DROP ELSE _USN-CTL _USN-CUR 912 MOVE  0 60 _US! THEN
            ELSE
                IF DROP ELSE _USN-CTL _U-JOIN THEN
            THEN
        ENDOF
        3 OF 3 _USN-CUR _USN-DEP _U-CTL-PUSH ENDOF                               \ BEGIN
        4 OF _U-POP 0 _UT-BUF _UV-ST  4 _USN-CUR _USN-DEP _U-CTL-PUSH ENDOF      \ WHILE
        5 OF                                                                      \ UNTIL
            _U-POP 0 _UT-BUF _UV-ST
            14 _US@ 0= IF UERR-LOOP-DEPTH _U-FINDING! -1 13 _US! EXIT THEN
            14 _US@ 1 - DUP 14 _US!
            DUP 0 _U-CM @ 3 <> IF DROP UERR-LOOP-DEPTH _U-FINDING! -1 13 _US! EXIT THEN
            8 _U-CM @ _USN-CUR _USN-DEP <> IF UERR-LOOP-DEPTH _U-FINDING! -1 13 _US! THEN
        ENDOF
        6 OF                                                                      \ AGAIN
            14 _US@ 0= IF UERR-LOOP-DEPTH _U-FINDING! -1 13 _US! EXIT THEN
            14 _US@ 1 - DUP 14 _US!
            DUP 0 _U-CM @ 3 <> IF DROP UERR-LOOP-DEPTH _U-FINDING! -1 13 _US! EXIT THEN
            8 _U-CM @ _USN-CUR _USN-DEP <> IF UERR-LOOP-DEPTH _U-FINDING! -1 13 _US! THEN
        ENDOF
        7 OF                                                                      \ REPEAT
            14 _US@ 2 < IF UERR-LOOP-DEPTH _U-FINDING! -1 13 _US! EXIT THEN
            14 _US@ 1 - DUP 14 _US! DUP 0 _U-CM @ 4 <> IF DROP UERR-LOOP-DEPTH _U-FINDING! -1 13 _US! EXIT THEN >R
            14 _US@ 1 - DUP 14 _US! DUP 0 _U-CM @ 3 <> IF DROP R> DROP UERR-LOOP-DEPTH _U-FINDING! -1 13 _US! EXIT THEN
            8 _U-CM @ _USN-CUR _USN-DEP <> IF R> DROP UERR-LOOP-DEPTH _U-FINDING! -1 13 _US! EXIT THEN
            R> _USN-CTL _USN-CUR 912 MOVE
        ENDOF
        8 OF                                                                      \ DO / ?DO
            _U-POP 1 _UT-BUF _UV-ST  _U-POP 0 _UT-BUF _UV-ST
            1 _UT-BUF @ 0xFF AND DUP UK-ADDR = OVER UK-CELL = OR 0= IF DROP UK-N THEN
            4 56 LSHIFT OR _U-NID 0 _U-RPUSH  5 _USN-CUR _USN-DEP _U-CTL-PUSH
        ENDOF
        9 OF                                                                      \ LOOP / +LOOP
            14 _US@ 0= IF UERR-LOOP-DEPTH _U-FINDING! -1 13 _US! EXIT THEN
            14 _US@ 1 - DUP 14 _US! DUP 0 _U-CM @ 5 <> IF DROP UERR-LOOP-DEPTH _U-FINDING! -1 13 _US! EXIT THEN
            8 _U-CM @ _USN-CUR _USN-DEP <> IF UERR-LOOP-DEPTH _U-FINDING! -1 13 _US! EXIT THEN
            _U-RPOP 0= IF 2DROP DROP UERR-RSTACK _U-FINDING! -1 13 _US! EXIT THEN
            2DROP 56 RSHIFT 4 AND 0= IF UERR-RSTACK _U-FINDING! -1 13 _US! THEN
        ENDOF
        10 OF                                                                     \ I
            0 _U-RPEEK 0= IF DROP UERR-RSTACK _U-FINDING! UK-N _U-NID 0 _U-PUSH EXIT THEN
            @ DUP 56 RSHIFT 4 AND 0= IF DROP UERR-I-AFTER-R _U-FINDING! UK-N _U-NID 0 _U-PUSH EXIT THEN
            0xFF AND _U-NID 0 _U-PUSH
        ENDOF
        11 OF                                                                     \ J
            1 _U-RPEEK 0= IF DROP UERR-RSTACK _U-FINDING! UK-N _U-NID 0 _U-PUSH EXIT THEN
            @ DUP 56 RSHIFT 4 AND 0= IF DROP UERR-I-AFTER-R _U-FINDING! UK-N _U-NID 0 _U-PUSH EXIT THEN
            0xFF AND _U-NID 0 _U-PUSH
        ENDOF
        12 OF                                                                     \ UNLOOP
            _U-RPOP 0= IF 2DROP DROP UERR-RSTACK _U-FINDING! -1 13 _US! EXIT THEN
            2DROP 56 RSHIFT 4 AND 0= IF UERR-RSTACK _U-FINDING! -1 13 _US! THEN
        ENDOF
        13 OF                                                                     \ EXIT
            _USN-CUR 16 + @ 0<> IF UERR-RSTACK _U-FINDING! -1 13 _US! EXIT THEN
            15 _US@ 4 < IF _USN-CUR 15 _US@ _USN-EX 912 MOVE  1 15 _US+ THEN
            -1 60 _US!
        ENDOF
        14 OF 6 _USN-CUR _USN-DEP _U-CTL-PUSH ENDOF                               \ CASE
        15 OF                                                                     \ OF
            _U-POP 0 _UT-BUF _UV-ST  _U-POP 1 _UT-BUF _UV-ST
            1 _UT-BUF _UV-LD _U-PUSH  7 _USN-CUR _USN-DEP _U-CTL-PUSH
            _U-POP 0 _UT-BUF _UV-ST
        ENDOF
        16 OF                                                                     \ ENDOF
            14 _US@ 0= IF UERR-BRANCH _U-FINDING! -1 13 _US! EXIT THEN
            14 _US@ 1 - DUP 14 _US! DUP 0 _U-CM @ 7 <> IF DROP UERR-BRANCH _U-FINDING! -1 13 _US! EXIT THEN
            15 _US@ 4 < IF _USN-CUR 15 _US@ _USN-EX 912 MOVE  1 15 _US+ THEN
            _USN-CTL _USN-CUR 912 MOVE
        ENDOF
        17 OF                                                                     \ ENDCASE
            _U-POP 0 _UT-BUF _UV-ST
            14 _US@ 0= IF UERR-BRANCH _U-FINDING! -1 13 _US! EXIT THEN
            14 _US@ 1 - DUP 14 _US! 0 _U-CM @ 6 <> IF UERR-BRANCH _U-FINDING! -1 13 _US! THEN
        ENDOF
    ENDCASE ;

\ =====================================================================
\  10. Compact Body Stepper (Shuffles, Control, Prims, Calls)
\ =====================================================================

: _UB-NEXT  ( -- a u )
    19 _US@ 20 _US@ 21 _US@ _U-NEXT-WS 21 _US! ;

: _UB-SKIP-NL  ( -- )
    BEGIN 21 _US@ 20 _US@ < WHILE
        19 _US@ 21 _US@ + C@ 10 = IF 1 21 _US+ EXIT THEN  1 21 _US+
    REPEAT ;

: _UB-SKIP-Q  ( -- )
    21 _US@ 20 _US@ < IF 1 21 _US+ THEN
    BEGIN 21 _US@ 20 _US@ < WHILE
        19 _US@ 21 _US@ + C@ DUP 34 = IF DROP 1 21 _US+ EXIT THEN
        10 = IF EXIT THEN  1 21 _US+
    REPEAT ;

: _U-DO-SHUFFLE  ( idx -- )
    CASE
         0 OF _U-POP 0 _UT-BUF _UV-ST  0 _UT-BUF _UV-LD _U-PUSH  0 _UT-BUF _UV-LD _U-PUSH ENDOF
         1 OF _U-POP 0 _UT-BUF _UV-ST ENDOF
         2 OF _U-POP 1 _UT-BUF _UV-ST _U-POP 0 _UT-BUF _UV-ST  1 _UT-BUF _UV-LD _U-PUSH 0 _UT-BUF _UV-LD _U-PUSH ENDOF
         3 OF _U-POP 1 _UT-BUF _UV-ST _U-POP 0 _UT-BUF _UV-ST  0 _UT-BUF _UV-LD _U-PUSH 1 _UT-BUF _UV-LD _U-PUSH 0 _UT-BUF _UV-LD _U-PUSH ENDOF
         4 OF _U-POP 1 _UT-BUF _UV-ST _U-POP 0 _UT-BUF _UV-ST  1 _UT-BUF _UV-LD _U-PUSH ENDOF
         5 OF _U-POP 1 _UT-BUF _UV-ST _U-POP 0 _UT-BUF _UV-ST  1 _UT-BUF _UV-LD _U-PUSH 0 _UT-BUF _UV-LD _U-PUSH 1 _UT-BUF _UV-LD _U-PUSH ENDOF
         6 OF _U-POP 2 _UT-BUF _UV-ST _U-POP 1 _UT-BUF _UV-ST _U-POP 0 _UT-BUF _UV-ST  1 _UT-BUF _UV-LD _U-PUSH 2 _UT-BUF _UV-LD _U-PUSH 0 _UT-BUF _UV-LD _U-PUSH ENDOF
         7 OF _U-POP 2 _UT-BUF _UV-ST _U-POP 1 _UT-BUF _UV-ST _U-POP 0 _UT-BUF _UV-ST  2 _UT-BUF _UV-LD _U-PUSH 0 _UT-BUF _UV-LD _U-PUSH 1 _UT-BUF _UV-LD _U-PUSH ENDOF
         8 OF _U-POP 1 _UT-BUF _UV-ST _U-POP 0 _UT-BUF _UV-ST  0 _UT-BUF _UV-LD _U-PUSH 1 _UT-BUF _UV-LD _U-PUSH 0 _UT-BUF _UV-LD _U-PUSH 1 _UT-BUF _UV-LD _U-PUSH ENDOF
         9 OF _U-POP 0 _UT-BUF _UV-ST _U-POP 0 _UT-BUF _UV-ST ENDOF
        10 OF _U-POP 3 _UT-BUF _UV-ST _U-POP 2 _UT-BUF _UV-ST _U-POP 1 _UT-BUF _UV-ST _U-POP 0 _UT-BUF _UV-ST
              2 _UT-BUF _UV-LD _U-PUSH 3 _UT-BUF _UV-LD _U-PUSH 0 _UT-BUF _UV-LD _U-PUSH 1 _UT-BUF _UV-LD _U-PUSH ENDOF
        11 OF _U-POP 3 _UT-BUF _UV-ST _U-POP 2 _UT-BUF _UV-ST _U-POP 1 _UT-BUF _UV-ST _U-POP 0 _UT-BUF _UV-ST
              0 _UT-BUF _UV-LD _U-PUSH 1 _UT-BUF _UV-LD _U-PUSH 2 _UT-BUF _UV-LD _U-PUSH 3 _UT-BUF _UV-LD _U-PUSH
              0 _UT-BUF _UV-LD _U-PUSH 1 _UT-BUF _UV-LD _U-PUSH ENDOF
        12 OF _U-POP _U-RPUSH ENDOF
        13 OF _U-RPOP 0= IF 2DROP DROP UERR-RSTACK _U-FINDING! -1 13 _US! ELSE _U-PUSH THEN ENDOF
        14 OF 0 _U-RPEEK 0= IF DROP UERR-RSTACK _U-FINDING! -1 13 _US! ELSE _UV-LD _U-PUSH THEN ENDOF
        15 OF _U-POP 1 _UT-BUF _UV-ST _U-POP 0 _UT-BUF _UV-ST  0 _UT-BUF _UV-LD _U-RPUSH 1 _UT-BUF _UV-LD _U-RPUSH ENDOF
        16 OF _U-RPOP 0= IF 2DROP DROP UERR-RSTACK _U-FINDING! -1 13 _US! EXIT THEN 1 _UT-BUF _UV-ST
              _U-RPOP 0= IF 2DROP DROP UERR-RSTACK _U-FINDING! -1 13 _US! EXIT THEN 0 _UT-BUF _UV-ST
              0 _UT-BUF _UV-LD _U-PUSH 1 _UT-BUF _UV-LD _U-PUSH ENDOF
        17 OF 1 _U-RPEEK 0= IF DROP UERR-RSTACK _U-FINDING! -1 13 _US! EXIT THEN _UV-LD _U-PUSH
              0 _U-RPEEK 0= IF DROP UERR-RSTACK _U-FINDING! -1 13 _US! EXIT THEN _UV-LD _U-PUSH ENDOF
    ENDCASE ;

: _U-DO-SPECIAL  ( idx -- )
    CASE
         0 OF 0 _U-CTL-OP ENDOF    1 OF 1 _U-CTL-OP ENDOF    2 OF 2 _U-CTL-OP ENDOF
         3 OF 3 _U-CTL-OP ENDOF    4 OF 4 _U-CTL-OP ENDOF    5 OF 5 _U-CTL-OP ENDOF
         6 OF 6 _U-CTL-OP ENDOF    7 OF 7 _U-CTL-OP ENDOF    8 OF 8 _U-CTL-OP ENDOF
         9 OF 8 _U-CTL-OP ENDOF   10 OF 9 _U-CTL-OP ENDOF
        11 OF _U-POP 0 _UT-BUF _UV-ST 9 _U-CTL-OP ENDOF
        12 OF 10 _U-CTL-OP ENDOF  13 OF 11 _U-CTL-OP ENDOF  14 OF 12 _U-CTL-OP ENDOF
        15 OF ENDOF               16 OF 13 _U-CTL-OP ENDOF  17 OF 14 _U-CTL-OP ENDOF
        18 OF 15 _U-CTL-OP ENDOF  19 OF 16 _U-CTL-OP ENDOF  20 OF 17 _U-CTL-OP ENDOF
        21 OF 12 _US@ IF 11 _US@ _U-APPLY ELSE UERR-UNDEF _U-FINDING! THEN ENDOF
        22 OF _UB-NEXT 2DROP UK-CHAR _U-NID 0 _U-PUSH ENDOF
        23 OF _UB-NEXT 2DROP UK-CHAR _U-NID 0 _U-PUSH ENDOF
        24 OF _UB-NEXT _UE-FIND IF UK-XT SWAP 1 + 40 LSHIFT OR ELSE DROP UK-XT THEN _U-NID 0 _U-PUSH ENDOF
        25 OF _U-P-ADD ENDOF      26 OF _U-P-SUB ENDOF      27 OF _U-P-MIN ENDOF
        28 OF _U-POP 0 _UT-BUF _UV-ST 0 _UT-BUF @ 0xFF AND UK-ADDR UROKO-REFINES? IF UK-ADDR ELSE UK-N THEN _U-NID 0 _UT-BUF 16 + @ _U-PUSH ENDOF
        29 OF UK-CELL _U-P-FETCH ENDOF  30 OF UK-CHAR _U-P-FETCH ENDOF
        31 OF UK-U _U-P-FETCH ENDOF     32 OF UK-U _U-P-FETCH ENDOF
        33 OF _U-P-STORE ENDOF          34 OF _U-P-STORE ENDOF
        35 OF _U-P-STORE ENDOF          36 OF _U-P-STORE ENDOF
        37 OF _U-P-STORE ENDOF          38 OF _U-P-EXEC ENDOF
        39 OF _U-POP 0 _UT-BUF _UV-ST 0 _UT-BUF @ 0xFF AND UK-ADDR UROKO-REFINES? IF UK-ADDR ELSE UK-N THEN _U-NID 0 _UT-BUF 16 + @ _U-PUSH ENDOF
        40 OF _U-POP 0 _UT-BUF _UV-ST 0 _UT-BUF @ 0xFF AND UK-ADDR UROKO-REFINES? IF UK-ADDR ELSE UK-N THEN _U-NID 0 _UT-BUF 16 + @ _U-PUSH ENDOF
    ENDCASE ;

: _U-STEP  ( a u -- )
    49 _US! 48 _US!
    48 _US@ C@ [CHAR] \ = IF _UB-SKIP-NL EXIT THEN
    48 _US@ 49 _US@ S" (" _U-STR= IF
        19 _US@ 20 _US@ 21 _US@ 1 - _U-SCAN-PAREN DROP 21 _US! 2DROP EXIT
    THEN
    \ Quoted words S", .", ABORT"
    49 _US@ 2 = IF
        48 _US@ 1 + C@ 34 = IF
            48 _US@ C@ _U-UPPER [CHAR] S = IF
                _UB-SKIP-Q _U-NSP >R
                UK-ADDR 0x100 OR _U-NID R@ _U-PUSH
                UK-U 0x200 OR _U-NID R> _U-PUSH EXIT
            THEN
            48 _US@ C@ [CHAR] . = IF _UB-SKIP-Q EXIT THEN
        THEN
    THEN
    49 _US@ 6 = IF
        48 _US@ 5 S" ABORT" _U-STR= 48 _US@ 5 + C@ 34 = AND IF
            _UB-SKIP-Q _U-POP 0 _UT-BUF _UV-ST EXIT
        THEN
    THEN
    48 _US@ 49 _US@
    S" DUP DROP SWAP OVER NIP TUCK ROT -ROT 2DUP 2DROP 2SWAP 2OVER >R R> R@ 2>R 2R> 2R@"
    _U-LIST-IDX DUP 0 >= IF _U-DO-SHUFFLE EXIT THEN DROP
    48 _US@ 49 _US@
    S" IF ELSE THEN BEGIN WHILE UNTIL AGAIN REPEAT DO ?DO LOOP +LOOP I J UNLOOP LEAVE EXIT CASE OF ENDOF ENDCASE RECURSE [CHAR] CHAR ['] + - MIN CELL+ @ C@ W@ L@ ! C! W! L! +! EXECUTE 1+ 1-"
    _U-LIST-IDX DUP 0 >= IF _U-DO-SPECIAL EXIT THEN DROP
    48 _US@ 49 _US@ _UE-FIND IF
        6 _US@ IF DUP _UE-FL@ 36 AND 0= IF DROP UERR-UNDEF _U-FINDING! -1 13 _US! EXIT THEN THEN
        _U-APPLY EXIT
    THEN DROP
    48 _US@ 49 _US@ _U-PARSE-NUM IF
        UK-LIT SWAP 0= IF 1 ELSE 2 THEN 12 LSHIFT OR  1 56 LSHIFT OR
        _U-NID 0 _U-PUSH EXIT
    THEN DROP
    UERR-UNDEF _U-FINDING! -1 13 _US! ;

\ =====================================================================
\  11. Colon Definition Checker & Source Driver
\ =====================================================================

: _U-FINISH-DEF  ( -- )
    13 _US@ IF EXIT THEN
    14 _US@ 0<> IF UERR-BRANCH _U-FINDING! EXIT THEN
    _USN-CUR 16 + @ 0<> IF UERR-RSTACK _U-FINDING! EXIT THEN
    15 _US@ 0 ?DO
        I _USN-EX _USN-DEP _USN-CUR _USN-DEP <> IF UERR-BRANCH _U-FINDING! UNLOOP EXIT THEN
    LOOP
    _USN-CUR 8 + @ 46 _US!   _USN-CUR @ 47 _US!
    12 _US@ IF
        11 _US@ _UE-FL@ 2 AND 0= IF
            11 _US@ _UE-NIN 46 _US@ - 48 _US!
            48 _US@ 0< IF UERR-MISMATCH _U-FINDING! EXIT THEN
            47 _US@ 48 _US@ + 11 _US@ _UE-NOUT1 <> IF UERR-MISMATCH _U-FINDING! EXIT THEN
            47 _US@ 0 ?DO
                I _USN-CUR _USN-IT @  I 48 _US@ + 11 _US@ _UE-OUT1@ 0xFF AND  _U-CHK-K
            LOOP
        THEN
    THEN
    _UE-ALLOC DUP 0< IF DROP EXIT THEN 49 _US!
    61 _US@ 62 _US@ 49 _US@ _UE-ENTRY _U-COPY-UP31
    12 _US@ IF
        11 _US@ _UE-FL@ 4 OR 49 _US@ _UE-FL!
        8 0 ?DO I 11 _US@ _UE-IN@ I 49 _US@ _UE-IN! LOOP
        8 0 ?DO I 11 _US@ _UE-OUT1@ I 49 _US@ _UE-OUT1! LOOP
        47 _US@ 1 = 11 _US@ _UE-NOUT1 1 = AND IF
            0 _USN-CUR _USN-IT @ 16 RSHIFT 0xFF AND DUP 0<> IF
                0 49 _US@ _UE-OUT1@ SWAP 18 LSHIFT OR
                0 _USN-CUR _USN-IT @ 24 RSHIFT 0xFFFF AND 34 LSHIFT OR
                0 49 _US@ _UE-OUT1!
            ELSE DROP THEN
        THEN
    ELSE
        49 _US@ 46 _US@ 47 _US@ 0 4 _UE-SET-CNT
        47 _US@ 8 MIN 0 ?DO
            I _USN-CUR _USN-IT @ DUP 0xFF AND
            OVER 16 RSHIFT 0xFF AND 18 LSHIFT OR
            SWAP 24 RSHIFT 0xFFFF AND 34 LSHIFT OR
            I 49 _US@ _UE-OUT1!
        LOOP
    THEN ;

: _U-CHECK-COLON  ( a u -- )
    20 _US! 19 _US! 0 21 _US!
    _USN-CUR 912 0 FILL  0 14 _US! 0 15 _US! 0 13 _US! 0 60 _US!
    0 12 _US! -1 11 _US!
    _UB-NEXT DUP 0= IF 2DROP UERR-DECL _U-FINDING! EXIT THEN
    62 _US! 61 _US!  -1 46 _US!
    BEGIN _UB-NEXT DUP 0<> WHILE
        2DUP S" ;" _U-STR= IF 2DROP _U-FINISH-DEF EXIT THEN
        46 _US@ IF
            2DUP S" (" _U-STR= IF
                2DROP 19 _US@ 20 _US@ 21 _US@ 1 - _U-SCAN-PAREN
                0= IF DROP 2DROP UERR-DECL _U-FINDING! 0 46 _US! ELSE
                    21 _US! _U-PARSE-EFFECT DUP UERR-NONE <> IF _U-FINDING! DROP ELSE
                        DROP DUP 0 >= IF 11 _US! -1 12 _US! ELSE DROP THEN
                    THEN 0 46 _US!
                THEN
            ELSE 0 46 _US! _U-STEP THEN
        ELSE _U-STEP THEN
        13 _US@ IF EXIT THEN
    REPEAT 2DROP UERR-DECL _U-FINDING! ;

: _U-REG-DATA  ( a u kind hk he -- )
    44 _US! 43 _US! 42 _US! 62 _US! 61 _US!
    _UE-ALLOC DUP 0< IF DROP EXIT THEN 30 _US!
    61 _US@ 62 _US@ 30 _US@ _UE-ENTRY _U-COPY-UP31
    30 _US@ 0 1 0  4 42 _US@ 4 = IF 16 OR THEN  _UE-SET-CNT
    42 _US@ 1 = 42 _US@ 4 = OR IF UK-ADDR 43 _US@ 18 LSHIFT OR 44 _US@ 34 LSHIFT OR
    ELSE 42 _US@ 2 = IF UK-LIT 43 _US@ 18 LSHIFT OR 44 _US@ 34 LSHIFT OR
    ELSE 43 _US@ DUP 0= IF DROP UK-CELL THEN 44 _US@ 34 LSHIFT OR THEN THEN
    0 30 _US@ _UE-OUT1! ;

\ Append one line (a u) to srcbuf, stripping trailing CR/LF/spaces and
\ any top-level backslash comment so BIOS EVALUATE sees clean space-delimited tokens.
: _U-APPEND-DEF  ( a u -- )
    53 _US! 52 _US!  0 54 _US!  0 55 _US!
    \ Find end before any unnested '\' comment (preceded by start or space)
    BEGIN 54 _US@ 53 _US@ < WHILE
        52 _US@ 54 _US@ + C@
        DUP [CHAR] ( = IF 1 55 _US+ THEN
        DUP [CHAR] ) = IF 55 _US@ 0> IF -1 55 _US+ THEN THEN
        [CHAR] \ = 55 _US@ 0= AND IF
            54 _US@ 0= IF 54 _US@ 53 _US! ELSE
                52 _US@ 54 _US@ 1 - + C@ 32 <= IF 54 _US@ 53 _US! THEN
            THEN
        THEN
        1 54 _US+
    REPEAT
    \ Trim trailing whitespace / CR / LF
    BEGIN 53 _US@ 0> WHILE
        52 _US@ 53 _US@ 1 - + C@ 32 <= IF -1 53 _US+ ELSE
            53 _US@ 26 _US@ + 1 + 2047 > IF EXIT THEN
            52 _US@ 62176 _UB 26 _US@ + 53 _US@ MOVE
            53 _US@ 26 _US+
            32 62176 _UB 26 _US@ + C!  1 26 _US+ EXIT
        THEN
    REPEAT ;

: _U-HAS-SEMI?  ( a u -- flag )
    47 _US! 46 _US!  0 48 _US!
    BEGIN 46 _US@ 47 _US@ 48 _US@ _U-NEXT-WS 48 _US! DUP 0<> WHILE
        OVER C@ [CHAR] \ = IF 2DROP 0 EXIT THEN
        2DUP S" (" _U-STR= IF
            2DROP 46 _US@ 47 _US@ 48 _US@ 1 - _U-SCAN-PAREN
            0= IF DROP 2DROP 0 EXIT THEN 48 _US! 2DROP
        ELSE 2DUP S" ;" _U-STR= IF 2DROP -1 EXIT ELSE 2DROP THEN THEN
    REPEAT 2DROP 0 ;

: _U-TOP-HOLDS  ( a u kind -- )
    >R 62 _US! 61 _US!
    27 _US@ 28 _US@ 29 _US@ _U-NEXT-WS 29 _US! S" (" _U-STR= IF
        27 _US@ 28 _US@ 29 _US@ 1 - _U-SCAN-PAREN
        0= IF DROP 2DROP R> DROP UERR-DECL _U-FINDING! EXIT THEN
        DROP _U-PARSE-HOLDS DUP UERR-NONE <> IF _U-FINDING! DROP 2DROP R> DROP EXIT THEN
        DROP IF 61 _US@ 62 _US@ 2SWAP R> -ROT _U-REG-DATA EXIT THEN 2DROP
    THEN
    61 _US@ 62 _US@ R> 0 0 _U-REG-DATA ;

: _U-PROC-LINE  ( a u -- )
    28 _US! 27 _US! 0 29 _US!
    25 _US@ IF
        27 _US@ 28 _US@ _U-APPEND-DEF
        27 _US@ 28 _US@ _U-HAS-SEMI? IF
            0 25 _US!  4 _US@ 10 _US!
            62176 _UB 2 + 26 _US@ 2 - _U-CHECK-COLON
            9 _US@ 4 _US@ 10 _US@ = AND IF 62176 _UB 26 _US@ EVALUATE THEN
        THEN EXIT
    THEN
    27 _US@ 28 _US@ 29 _US@ _U-NEXT-WS 29 _US! DUP 0= IF 2DROP EXIT THEN
    47 _US! 46 _US!
    46 _US@ C@ [CHAR] \ = IF EXIT THEN
    46 _US@ 47 _US@ S" ( : EFFECT VARIABLE CREATE" _U-LIST-IDX CASE
        0 OF
            27 _US@ 28 _US@ 29 _US@ 1 - _U-SCAN-PAREN
            0= IF DROP 2DROP UERR-DECL _U-FINDING! EXIT THEN
            DROP _U-PARSE-KIND-DECL DUP UERR-NONE <> IF _U-FINDING! DROP EXIT THEN 2DROP EXIT
        ENDOF
        1 OF
            0 26 _US!
            27 _US@ 29 _US@ 1 - + 28 _US@ 29 _US@ 1 - - _U-APPEND-DEF
            27 _US@ 28 _US@ _U-HAS-SEMI? IF
                4 _US@ 10 _US!  62176 _UB 2 + 26 _US@ 2 - _U-CHECK-COLON
                9 _US@ 4 _US@ 10 _US@ = AND IF 62176 _UB 26 _US@ EVALUATE THEN
            ELSE -1 25 _US! THEN EXIT
        ENDOF
        2 OF
            27 _US@ 28 _US@ 29 _US@ _U-NEXT-WS 29 _US! DUP 0= IF 2DROP UERR-DECL _U-FINDING! EXIT THEN
            49 _US! 48 _US!
            27 _US@ 28 _US@ 29 _US@ _U-NEXT-WS 29 _US! S" (" _U-STR= 0= IF UERR-DECL _U-FINDING! EXIT THEN
            27 _US@ 28 _US@ 29 _US@ 1 - _U-SCAN-PAREN
            0= IF DROP 2DROP UERR-DECL _U-FINDING! EXIT THEN
            DROP 48 _US@ 49 _US@ 2SWAP _U-REG-EFFECT DROP EXIT
        ENDOF
        3 OF
            27 _US@ 28 _US@ 29 _US@ _U-NEXT-WS 29 _US! DUP 0<> IF 1 _U-TOP-HOLDS ELSE 2DROP THEN
            9 _US@ IF 27 _US@ 28 _US@ EVALUATE THEN EXIT
        ENDOF
        4 OF
            27 _US@ 28 _US@ 29 _US@ _U-NEXT-WS 29 _US! DUP 0<> IF 4 _U-TOP-HOLDS ELSE 2DROP THEN
            9 _US@ IF 27 _US@ 28 _US@ EVALUATE THEN EXIT
        ENDOF
    ENDCASE
    27 _US@ 28 _US@ 29 _US@ _U-NEXT-WS 29 _US! DUP 0<> IF
        2DUP S" CONSTANT" _U-STR= IF
            2DROP 27 _US@ 28 _US@ 29 _US@ _U-NEXT-WS 29 _US! DUP 0<> IF 2 _U-TOP-HOLDS ELSE 2DROP THEN
            9 _US@ IF 27 _US@ 28 _US@ EVALUATE THEN EXIT
        THEN
        2DUP S" VALUE" _U-STR= IF
            2DROP 27 _US@ 28 _US@ 29 _US@ _U-NEXT-WS 29 _US! DUP 0<> IF 3 _U-TOP-HOLDS ELSE 2DROP THEN
            9 _US@ IF 27 _US@ 28 _US@ EVALUATE THEN EXIT
        THEN
        2DROP
    ELSE 2DROP THEN
    9 _US@ IF 27 _US@ 28 _US@ EVALUATE THEN ;

: _U-RUN-SOURCE  ( a u compile? -- findings )
    _U-INIT 9 _US! 23 _US! 22 _US! 0 24 _US! 0 25 _US!
    4 _US@ >R
    BEGIN 24 _US@ 23 _US@ < WHILE
        24 _US@ DUP >R
        BEGIN DUP 23 _US@ < WHILE
            22 _US@ OVER + C@ 10 = IF
                22 _US@ R@ + OVER R@ - ROT 1 + 24 _US! _U-PROC-LINE 23 _US@
            ELSE 1 + THEN
        REPEAT DROP
        24 _US@ R@ = IF 22 _US@ R@ + 23 _US@ R@ - 23 _US@ 24 _US! _U-PROC-LINE THEN
        R> DROP
    REPEAT
    4 _US@ R> - ;

\ =====================================================================
\  12. Public Uroko Slice 1 API
\ =====================================================================

: UROKO-CHECK  ( a u -- findings )  0 _U-RUN-SOURCE ;
: UROKO-EVAL   ( a u -- findings )  -1 _U-RUN-SOURCE ;

: U:  ( -- )
    _U-INIT
    10 WORD COUNT DUP 0= IF 2DROP UERR-DECL _U-FINDING! EXIT THEN
    500 MIN 52 _US!
    [CHAR] : 64224 _UB C!  32 64224 _UB 1 + C!
    64224 _UB 2 + 52 _US@ MOVE
    64224 _UB 52 _US@ 2 + UROKO-EVAL DROP ;

: UROKO-CLEAR-FINDINGS  ( -- )  0 4 _US!  0 5 _US! ;
: UROKO-RESET  ( -- )
    _U-INIT  1 _US@ 0 _US!  3 _US@ 2 _US!  UROKO-CLEAR-FINDINGS ;

: UROKO-FINDINGS   ( -- n )   4 _US@ ;
: UROKO-LAST-ERR   ( -- err ) 5 _US@ ;
: UROKO-STRICT-ON  ( -- )     -1 6 _US! ;
: UROKO-STRICT-OFF ( -- )      0 6 _US! ;
: UROKO-STRICT?    ( -- f )   6 _US@ ;
: UROKO-KIND?      ( a u -- id found )      _U-INIT _UK-FIND ;
: UROKO-EFFECT?    ( a u -- in out found )
    _U-INIT _UE-FIND 0= IF DROP 0 0 0 EXIT THEN
    DUP _UE-NIN SWAP _UE-NOUT1 -1 ;
