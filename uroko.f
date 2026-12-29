\ SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
\ SPDX-License-Identifier: Apache-2.0
\ =====================================================================
\  uroko.f -- Uroko on-machine checker, word registry, quotations,
\             managed-data rules 1-8, and RECORD declarations
\ =====================================================================
\
\  Uroko is the language of Leviathan, MegaPad with the LM1 chiplet.
\  It gives every word a checked stack effect and describes cells by
\  kinds inside ordinary Forth stack comments, as in:
\
\      ( buf: span  c: concept -- n: u )
\
\  MegaPad compiles each word with the BIOS's native compiler; this
\  module layers Uroko's kind registry, Word-Value Descriptor ABI
\  (1-based canonical word-ids), static { ... } quotations with CALL,
\  RECORD declarations, and abstract stack/kind/managed-data checker
\  above it with no second code generator.
\
\  Load after KDOS:
\      ENTER-USERLAND
\      REQUIRE uroko.f

PROVIDED uroko.f

\ =====================================================================
\  1. Public Kind IDs, Error Codes, Word Flags, and Arena Layout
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
18 CONSTANT UK-WORD         19 CONSTANT UK-TILES
255 CONSTANT UK-SPAN

 0 CONSTANT UENG-MEGAPAD     1 CONSTANT UENG-LM1

     0 CONSTANT UTX-OK      -1 CONSTANT UTX-CANCELLED
 -1201 CONSTANT UTX-ESCAPE  -1202 CONSTANT UTX-FAILED

 0 CONSTANT UERR-NONE        1 CONSTANT UERR-DECL
 2 CONSTANT UERR-UNDEF       3 CONSTANT UERR-MISMATCH
 4 CONSTANT UERR-BRANCH      5 CONSTANT UERR-LOOP-DEPTH
 6 CONSTANT UERR-RSTACK      7 CONSTANT UERR-I-AFTER-R
 8 CONSTANT UERR-KIND        9 CONSTANT UERR-MANAGED-MIX
10 CONSTANT UERR-HANDLE     11 CONSTANT UERR-WRITE-REF
12 CONSTANT UERR-STORE-REF  13 CONSTANT UERR-SPAN
14 CONSTANT UERR-XT-EFFECT  15 CONSTANT UERR-XT-UNKNOWN
16 CONSTANT UERR-WIN-PAIR   17 CONSTANT UERR-REF-DEAD
18 CONSTANT UERR-WAIT-IN-WIN
19 CONSTANT UERR-UNBOUNDED-WIN
20 CONSTANT UERR-R-IN-DO    21 CONSTANT UERR-LIMIT
22 CONSTANT UERR-TASK-RO    23 CONSTANT UERR-TASK-ARG

  1 CONSTANT UWF-NEEDS-WIN     2 CONSTANT UWF-OUTSIDE-WIN
  4 CONSTANT UWF-MAY-WAIT      8 CONSTANT UWF-MAY-POLL
 16 CONSTANT UWF-LM1-OK       32 CONSTANT UWF-QUOT
 64 CONSTANT UWF-RECORD-OP   128 CONSTANT UWF-OPENS-WIN
256 CONSTANT UWF-CLOSES-WIN  512 CONSTANT UWF-MANAGED-VAR
1024 CONSTANT UWF-USES-TILES 2048 CONSTANT UWF-USES-OBJ

0x4000 CONSTANT _UMF-RO-IN

\ Arena layout (182,400 bytes allocated once via ALLOCATE -> XMEM/Bank0;
\ Lisp lowering scratch overlays _UA-CTL, which is idle outside checking):
1488 CONSTANT _U-SNAP-SZ    \ 48 + 48*24 + 12*24 = 1488 B per snapshot
1616 CONSTANT _U-QF-SZ      \ 1488 (cur_snap) + 128 (saved state cells)

     0 CONSTANT _UA-KINDS   \ kinds[96]        96 * 48    =   4608
  4608 CONSTANT _UA-WORDS   \ words[288]      288 * 240   =  69120
 73728 CONSTANT _UA-CUR     \ cur_snap          1 * 1488  =   1488
 75216 CONSTANT _UA-CTL     \ ctl_snaps[16]    16 * 1488  =  23808
 75216 CONSTANT _UA-LPOOL   \ lisp_pool (overlays _UA-CTL)    8192
 83408 CONSTANT _UA-LOUT    \ lisp_out  (overlays _UA-CTL)    4096
 87504 CONSTANT _UA-LLET    \ lisp_let  (overlays _UA-CTL)    2048
 89552 CONSTANT _UA-LSTK    \ lisp_stk[32]     32 * 24    =    768
 90320 CONSTANT _UA-LRSTK   \ lisp_rstk[12]    12 * 24    =    288
 90608 CONSTANT _UA-LCTL    \ lisp_ctl[8]       8 * 80    =    640
 91248 CONSTANT _UA-LSV     \ lisp_sv[128]    128 * 24    =   3072
 94320 CONSTANT _UA-LEX     \ lisp_early[8]     8 * 48    =    384
 94704 CONSTANT _UA-LDEP    \ lisp_deps[32]    32 * 8     =    256
 99024 CONSTANT _UA-EX      \ exit_snaps[12]   12 * 1488  =  17856
116880 CONSTANT _UA-SWAP    \ swap_snap         1 * 1488  =   1488
118368 CONSTANT _UA-QF      \ qframes[4]        4 * 1616  =   6464
124832 CONSTANT _UA-BODY    \ body_pool                       8192
133024 CONSTANT _UA-RECS    \ recs[16]         16 * 840   =  13440
146464 CONSTANT _UA-RHEAP   \ rec_heap                        4096
150560 CONSTANT _UA-SRC     \ srcbuf                          4096
154656 CONSTANT _UA-EMIT    \ emitbuf                         4096
158752 CONSTANT _UA-LINE    \ linebuf                         1024
159776 CONSTANT _UA-NAME    \ namebuf                          256
160032 CONSTANT _UA-TEMP    \ tempbuf                          256
160288 CONSTANT _UA-INAM    \ in_names          8 * 32    =    256
160544 CONSTANT _UA-INBUF   \ inbuf             8 * 24    =    192
160736 CONSTANT _UA-CM      \ ctl_meta         16 * 24    =    384
161120 CONSTANT _UA-VTMP    \ val_tmp           4 * 24    =     96
161216 CONSTANT _UA-QL      \ quot_list[32]    32 * 32    =   1024
162240 CONSTANT _UA-INK     \ in_kinds          5 * 64    =    320
162560 CONSTANT _UA-STATE   \ state           192 * 8     =   1536
164096 CONSTANT _UA-SAH     \ sa_handles[128] 128 * 32    =   4096
168192 CONSTANT _UA-RW      \ rewrites[256]   256 * 40    =  10240
178432 CONSTANT _UA-SP      \ sp_buf                           512
178944 CONSTANT _UA-HWTMP   \ hwrap_tmp                        512
179456 CONSTANT _UA-AS      \ rt_astack        64 * 8     =    512
179968 CONSTANT _UA-HS      \ rt_hstack        64 * 16    =   1024
180992 CONSTANT _UA-FS      \ rt_fstack        16 * 24    =    384
181376 CONSTANT _UA-TASKS
16 CONSTANT UROKO-TASK-CAPACITY
72 CONSTANT _U-TASK-BYTES   \ state, engine, word, arg, result, status, flags, tag, serial
UROKO-TASK-CAPACITY _U-TASK-BYTES * CONSTANT _U-TABLE-BYTES
_UA-TASKS _U-TABLE-BYTES + CONSTANT _UA-SIZE

VARIABLE _UA  0 _UA !

\ State cell indices inside _UA + _UA-STATE (192 cells):
\   0 kind_cnt   1 base_kinds  2 eff_cnt     3 base_effs
\   4 find_cnt   5 last_err    6 strict      7 next_id
\   8 next_span  9 do_compile 10 start_err  11 cur_eff
\  12 has_decl  13 aborted    14 ctl_sp     15 exit_cnt
\  16 p_a       17 p_u        18 p_pos      19 b_a
\  20 b_u       21 b_pos      22 src_a      23 src_u
\  24 src_pos   25 in_def     26 def_len    27 tl_a
\  28 tl_u      29 tl_p       30..45 pe_*   46..51 mid-scratch
\  52..59 leaf-scratch        60 exited     61 def_na
\  62 def_nu    63 body_used  64 base_bused 65 rec_cnt
\  66 rh_used   67 cur_wfl    68 cur_polled 69 qdepth
\  70 quot_cnt  71 def_boff   72 def_bend   73 last_wid
\  74 emit_len  75 r_rid      76 r_kid      77 r_nt
\  78 r_nr      79 r_nf       80 r_has_obj  81 r_comp
\  82..89 quot/rec scratch    90..95 win/join scratch
\  96 cur_in_src              97 def_start_err
\  98..99 join scratch       100 expecting_decl
\ 101 owner_id  102 owner_gen 103 auto_mode 104 m_auto_wins
\ 105 m_auto_polls 106 m_auto_handles 107 m_auto_wrappers
\ 108 chip_bound 109 sa_wdep 110 sa_hser   111 sa_poll_cnt
\ 112 rw_cnt    113 cur_open_rw 114 auto_in_win
\ 115 tok_start 116 tok_end   117 cur_has_exp_win 118 cur_is_ref_abi
\ 119 cur_mvar  120..125 slice3 scratch 126 rt_asp 127 rt_hsp
\ 128 ctl_base  129 exit_base 130 emit_ovf  131 src_ovf
\ 132 rt_wdep   133 rt_fsp    134 def_semi  135 def_needs_safe
\ 136 mach_ovr  137 mach_lm1  138 mach_tiles 139 cur_task_id
\ 140 task_ser  141 ro_mask   142..143 task scratch
\ 144 lpool_u   145 lout_u    146 llet_u    147 lstk_sp
\ 148 lrstk_sp  149 lctl_sp   150 lsv_sp    151 lex_sp
\ 152 ltmp_cnt  153 lerr      154 lwid0     155 ldep_cnt
\ 156..175 lisp lowering scratch
\ 180 submitted 181 LM-1 submissions 182 last engine 183 issue serial

: _US   ( i -- a )     CELLS _UA @ _UA-STATE + + ;
: _US@  ( i -- v )     _US @ ;
: _US!  ( v i -- )     _US ! ;
: _US+  ( n i -- )     _US +! ;
: _UB   ( off -- a )   _UA @ + ;

: _U-FINDING!  ( err -- )
    DUP 5 _US!  0<> IF 1 4 _US+ THEN ;

: _U-UPPER  ( c -- c' )
    DUP [CHAR] a >= OVER [CHAR] z <= AND IF 32 - THEN ;

\ =====================================================================
\  2. Compact String, Cursor, Token-List, Number, and Emit Helpers
\ =====================================================================

: _U-COPY-UP31  ( a u dst -- )
    52 _US! 31 MIN 53 _US! 54 _US!
    53 _US@ 52 _US@ C!
    53 _US@ 0 ?DO
        54 _US@ I + C@ _U-UPPER
        52 _US@ 1 + I + C!
    LOOP ;

: _U-CSTR=  ( cbuf a u -- flag )
    2 PICK C@ OVER <> IF DROP 2DROP 0 EXIT THEN
    54 _US! 53 _US! 52 _US!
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
    >R OVER 52 _US! OVER + SWAP R> +
    BEGIN 2DUP > WHILE
        DUP C@ 32 <= IF 1 + ELSE
            DUP
            BEGIN 2 PICK OVER > WHILE
                DUP C@ 32 <= IF
                    ROT DROP DUP ROT TUCK -
                    ROT 52 _US@ - EXIT
                THEN
                1 +
            REPEAT
            ROT DROP DUP ROT TUCK -
            ROT 52 _US@ - EXIT
        THEN
    REPEAT
    NIP 52 _US@ SWAP OVER - 0 SWAP ;

\ Find 0-based index of token (a u) in uppercase space-separated list (la lu), or -1
: _U-LIST-IDX  ( a u la lu -- idx )
    OVER + >R  ROT 56 _US!  SWAP 57 _US!
    57 _US@ 0= IF DROP R> DROP -1 EXIT THEN
    56 _US@ C@ _U-UPPER 55 _US!
    0 SWAP
    BEGIN DUP R@ < WHILE
        DUP C@ 32 <= IF 1 + ELSE
            DUP
            BEGIN DUP R@ < DUP IF DROP DUP C@ 32 > THEN WHILE 1 + REPEAT
            2DUP SWAP - 57 _US@ = IF
                OVER C@ 55 _US@ = IF
                    OVER 57 _US@ 56 _US@ 57 _US@ _U-STR= IF
                        2DROP R> DROP EXIT
                    THEN
                THEN
            THEN
            NIP SWAP 1 + SWAP
        THEN
    REPEAT
    2DROP R> DROP -1 ;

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

: _U-U>STR  ( u dst -- len )
    52 _US!  DUP 0= IF DROP [CHAR] 0 52 _US@ C! 1 EXIT THEN
    0 53 _US!
    BEGIN DUP 0> WHILE
        DUP 10 MOD [CHAR] 0 +  _UA-TEMP _UB 192 + 53 _US@ + C!
        1 53 _US+  10 /
    REPEAT DROP
    53 _US@ 0 ?DO
        _UA-TEMP _UB 192 + 53 _US@ 1 - I - + C@
        52 _US@ I + C!
    LOOP 53 _US@ ;

: _UEB-RST  ( -- )      0 74 _US!  0 130 _US! ;
: _UEB-OVF  ( -- )
    130 _US@ 0= IF -1 130 _US!  UERR-LIMIT _U-FINDING!  -1 13 _US! THEN ;
: _UEB-C    ( c -- )
    74 _US@ 4095 < IF _UA-EMIT _UB 74 _US@ + C! 1 74 _US+ ELSE DROP _UEB-OVF THEN ;
: _UEB-S    ( a u -- )
    DUP 74 _US@ + 4095 > IF 2DROP _UEB-OVF EXIT THEN
    DUP >R _UA-EMIT _UB 74 _US@ + SWAP MOVE R> 74 _US+ ;
: _UEB-U    ( u -- )
    _UA-TEMP _UB 128 + _U-U>STR _UA-TEMP _UB 128 + SWAP _UEB-S ;

\ Evaluate arbitrarily long Forth strings in <= 240-byte token-safe chunks
\ so BIOS's 255-byte TIB limit is never crossed.
: _U-EVAL-LONG  ( a u -- )
    DUP 240 <= IF EVALUATE EXIT THEN
    87 _US! 86 _US!
    BEGIN 87 _US@ 0> WHILE
        87 _US@ 240 <= IF 86 _US@ 87 _US@ EVALUATE 0 87 _US! ELSE
            0 88 _US!  0 89 _US!  0 52 _US!  0 53 _US!
            BEGIN 89 _US@ 240 < WHILE
                86 _US@ 89 _US@ + C@
                53 _US@ IF
                    34 = IF 0 53 _US! THEN
                ELSE
                    DUP [CHAR] ( = IF 1 52 _US+ THEN
                    DUP [CHAR] ) = IF 52 _US@ 0> IF -1 52 _US+ THEN THEN
                    DUP 34 = 52 _US@ 0= AND IF -1 53 _US! THEN
                    32 <= 52 _US@ 0= AND IF 89 _US@ 88 _US! THEN
                THEN
                1 89 _US+
            REPEAT
            88 _US@ 0= IF
                86 _US@ 240 EVALUATE  240 86 _US+  -240 87 _US+
            ELSE
                86 _US@ 88 _US@ EVALUATE
                88 _US@ 1 + DUP 86 _US+ NEGATE 87 _US+
            THEN
        THEN
    REPEAT ;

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

: _UK-IS-REF?  ( k -- f )
    DUP UK-REF UROKO-REFINES? SWAP UK-LIST UROKO-REFINES? OR ;

: _UK-FIND  ( a u -- id found )
    57 _US! 56 _US!
    0 _US@ 0 ?DO
        I _UK-ENTRY 56 _US@ 57 _US@ _U-CSTR= IF I -1 UNLOOP EXIT THEN
    LOOP -1 0 ;

: _UK-ADD  ( a u parent aux -- id )
    0 _US@ 96 >= IF 2DROP 2DROP UERR-LIMIT _U-FINDING! -1 13 _US! -1 EXIT THEN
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
    DUP UK-SPAN = OVER UK-TILES = OR IF DROP -1 UERR-DECL EXIT THEN
    DUP _UK-ROOT DUP UK-TAGGED = OVER UK-FLAG = OR SWAP UK-CHAR = OR
    0= IF DROP -1 UERR-DECL EXIT THEN
    DUP UK-TAGGED = IF DROP UK-LIST UERR-NONE EXIT THEN
    DUP 1 SWAP _UK-FIND-PARAM IF NIP UERR-NONE EXIT THEN DROP
    DUP >R _UK-ENTRY 32 + @ DUP 0< IF DROP UK-LIST ELSE RECURSE DROP THEN
    R> 8 LSHIFT 1 OR  S" list(?)" 2SWAP _UK-ADD
    DUP 0< IF UERR-LIMIT ELSE UERR-NONE THEN ;

: _UK-MAKE-HANDLE  ( inner -- id err )
    DUP UK-SPAN = OVER UK-TILES = OR IF DROP -1 UERR-DECL EXIT THEN
    DUP _UK-IS-REF? 0= IF DROP -1 UERR-DECL EXIT THEN
    DUP UK-REF = IF DROP UK-HANDLE UERR-NONE EXIT THEN
    DUP 2 SWAP _UK-FIND-PARAM IF NIP UERR-NONE EXIT THEN DROP
    DUP >R _UK-ENTRY 32 + @ DUP 0< IF DROP UK-HANDLE ELSE
        DUP _UK-IS-REF? IF RECURSE DROP ELSE DROP UK-HANDLE THEN
    THEN
    R> 8 LSHIFT 2 OR  S" handle(?)" 2SWAP _UK-ADD
    DUP 0< IF UERR-LIMIT ELSE UERR-NONE THEN ;

\ Rule 7-strict kind compatibility:
\ - Upward refinement (val refines param) is always allowed.
\ - Plain UK-CELL is compatible with any kind for plain Forth interop.
\ - Plain UK-ADDR may narrow to a UK-STRUCT subtype (plain Forth structs).
\ - UK-LIT fits plain kinds (not managed tagged/ref/handle).
\ - Managed kinds (tagged -> ref, ref -> record, handle -> handle(k)) never
\   narrow implicitly: they require OBJ>REF, OBJ>INT, >record, or typed slots.
\ - UK-XT (raw Forth XT) and UK-WORD (portable Uroko word-id) are strictly
\   distinct root kinds (UERR-KIND).
: _UK-COMPAT  ( val-k param-k -- err )
    57 _US! 56 _US!
    57 _US@ UK-CELL = 57 _US@ UK-LIT = OR
    56 _US@ UK-CELL = OR
    56 _US@ 57 _US@ = OR IF UERR-NONE EXIT THEN
    56 _US@ 57 _US@ UROKO-REFINES? IF UERR-NONE EXIT THEN
    56 _US@ UK-LIT = IF
        57 _US@ _UK-ROOT DUP UK-TAGGED = IF DROP UERR-MANAGED-MIX EXIT THEN
        UK-HANDLE = IF UERR-HANDLE EXIT THEN
        UERR-NONE EXIT
    THEN
    56 _US@ UK-ADDR = 57 _US@ UK-STRUCT UROKO-REFINES? AND IF UERR-NONE EXIT THEN
    56 _US@ _UK-ROOT 58 _US!  57 _US@ _UK-ROOT 59 _US!
    58 _US@ 59 _US@ = IF
        58 _US@ UK-TAGGED = 58 _US@ UK-HANDLE = OR IF UERR-MANAGED-MIX ELSE UERR-KIND THEN EXIT
    THEN
    56 _US@ UK-REF UROKO-REFINES? 57 _US@ UK-ADDR = AND IF UERR-NONE EXIT THEN
    58 _US@ UK-HANDLE = 59 _US@ UK-HANDLE = OR IF UERR-HANDLE EXIT THEN
    58 _US@ UK-TAGGED = 59 _US@ UK-TAGGED = OR IF UERR-MANAGED-MIX EXIT THEN
    58 _US@ UK-XT = 59 _US@ UK-XT = OR IF UERR-KIND EXIT THEN
    58 _US@ UK-WORD = 59 _US@ UK-WORD = OR IF UERR-KIND EXIT THEN
    58 _US@ UK-TASK = 59 _US@ UK-TASK = OR IF UERR-KIND EXIT THEN
    58 _US@ _UK-PNUM? 58 _US@ UK-FLAG = OR
    59 _US@ _UK-PNUM? 59 _US@ UK-FLAG = OR AND IF UERR-NONE EXIT THEN
    58 _US@ UK-ADDR = 59 _US@ UK-FLAG = AND IF UERR-NONE EXIT THEN
    UERR-KIND ;

: _UK-JOIN  ( k1 k2 -- k )
    2DUP = IF DROP EXIT THEN
    OVER UK-LIT = IF NIP EXIT THEN
    DUP UK-LIT = IF DROP EXIT THEN
    2DUP UROKO-REFINES? IF NIP EXIT THEN
    2DUP SWAP UROKO-REFINES? IF DROP EXIT THEN
    OVER _UK-PNUM? OVER _UK-PNUM? AND IF 2DROP UK-N EXIT THEN
    2DROP UK-CELL ;

: _UK-INIT-BUILTINS  ( -- )
    0 0 _US!
    S" cell lit n u flag char addr xt task struct tagged ref record string vector bytes list handle word tiles"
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
            19 OF UK-ADDR ENDOF
            DUP DROP -1
        ENDCASE
        0 _UK-ADD DROP
    REPEAT 2DROP
    0 _US@ 1 _US! ;

\ =====================================================================
\  4. Word Registry (v0.1.0 Descriptor ABI) & Body Pool
\ =====================================================================

: _UE-ENTRY  ( id -- a )      240 * _UA-WORDS _UB + ;
: _UE-FL@    ( id -- f )      _UE-ENTRY 32 + @ ;
: _UE-FL!    ( f id -- )      _UE-ENTRY 32 + ! ;
: _UE-NIN    ( id -- n )      _UE-FL@ 8 RSHIFT 0xFF AND ;
: _UE-NOUT1  ( id -- n )      _UE-FL@ 16 RSHIFT 0xFF AND ;
: _UE-IN@    ( i id -- s )    _UE-ENTRY 40 + SWAP CELLS + @ ;
: _UE-IN!    ( s i id -- )    _UE-ENTRY 40 + SWAP CELLS + ! ;
: _UE-OUT1@  ( i id -- s )    _UE-ENTRY 104 + SWAP CELLS + @ ;
: _UE-OUT1!  ( s i id -- )    _UE-ENTRY 104 + SWAP CELLS + ! ;
: _UE-OUT2!  ( s i id -- )    _UE-ENTRY 168 + SWAP CELLS + ! ;
: _UW-WFL@   ( id -- f )      _UE-ENTRY 200 + @ ;
: _UW-WFL!   ( f id -- )      _UE-ENTRY 200 + ! ;
: _UW-XT@    ( id -- xt )     _UE-ENTRY 208 + @ ;
: _UW-XT!    ( xt id -- )     _UE-ENTRY 208 + ! ;
: _UW-XTH@   ( id -- xt )     _UE-ENTRY 216 + @ ;
: _UW-XTH!   ( xt id -- )     _UE-ENTRY 216 + ! ;
: _UW-BOFF@  ( id -- o )      _UE-ENTRY 224 + @ ;
: _UW-BOFF!  ( o id -- )      _UE-ENTRY 224 + ! ;
: _UW-BLEN@  ( id -- l )      _UE-ENTRY 232 + @ ;
: _UW-BLEN!  ( l id -- )      _UE-ENTRY 232 + ! ;
: _U-AUTO?   ( -- f )         9 _US@ 0<> 103 _US@ 0<> AND ;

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
    2 _US@ 288 >= IF UERR-LIMIT _U-FINDING! -1 13 _US! -1 EXIT THEN
    2 _US@  DUP _UE-ENTRY 240 0 FILL  1 2 _US+ ;

: _UE-SET-CNT  ( id nin nout1 nout2 extra -- )
    52 _US!
    0xFF AND 24 LSHIFT SWAP 0xFF AND 16 LSHIFT OR SWAP 0xFF AND 8 LSHIFT OR
    52 _US@ OR 1 OR SWAP _UE-FL! ;

: _U-STORE-BODY  ( a u -- off len )
    53 _US! 52 _US!
    BEGIN 53 _US@ 0> WHILE
        52 _US@ C@ 32 <= IF 1 52 _US+  -1 53 _US+ ELSE
            BEGIN 53 _US@ 0> WHILE
                52 _US@ 53 _US@ 1 - + C@ 32 <= IF -1 53 _US+ ELSE
                    53 _US@ 63 _US@ + 8192 > IF UERR-LIMIT _U-FINDING! -1 13 _US! 0 0 EXIT THEN
                    63 _US@ 54 _US!
                    52 _US@ _UA-BODY _UB 54 _US@ + 53 _US@ MOVE
                    53 _US@ 63 _US+
                    54 _US@ 53 _US@ EXIT
                THEN
            REPEAT 0 0 EXIT
        THEN
    REPEAT 0 0 ;

: _U-BIND-XT  ( id -- )
    DUP _UE-ENTRY C@ 0= IF DROP EXIT THEN
    DUP _UE-ENTRY FIND IF SWAP _UW-XT! ELSE 2DROP THEN ;

: _U-SET-WORD-WFL  ( a u wfl -- )
    >R _UE-FIND IF R> SWAP _UW-WFL! ELSE DROP R> DROP THEN ;

: _U-SEED-PRIMS-GROUP  ( la lu nin nout kin kout wfl -- )
    82 _US! 51 _US! 50 _US! 49 _US! 48 _US! 47 _US! 46 _US!  0 29 _US!
    BEGIN
        46 _US@ 47 _US@ 29 _US@ _U-NEXT-WS 29 _US!
        DUP 0<> WHILE
        _UE-ALLOC DUP 0< IF DROP 2DROP EXIT THEN 55 _US!
        55 _US@ _UE-ENTRY _U-COPY-UP31
        55 _US@ 48 _US@ 49 _US@ 0 36 _UE-SET-CNT
        82 _US@ 55 _US@ _UW-WFL!
        48 _US@ 0 ?DO 50 _US@ I 55 _US@ _UE-IN! LOOP
        49 _US@ 0 ?DO 51 _US@ I 55 _US@ _UE-OUT1! LOOP
    REPEAT 2DROP ;

: _U-SEED-CORE  ( -- )
    S" * / MOD AND OR XOR LSHIFT RSHIFT MAX" 2 1 UK-N UK-N UWF-LM1-OK _U-SEED-PRIMS-GROUP
    S" 2* 2/ NEGATE ABS INVERT CELLS"        1 1 UK-N UK-N UWF-LM1-OK _U-SEED-PRIMS-GROUP
    S" = <> < > <= >= U< U>"                 2 1 UK-CELL UK-FLAG UWF-LM1-OK _U-SEED-PRIMS-GROUP
    S" 0= 0<> 0< 0>"                         1 1 UK-CELL UK-FLAG UWF-LM1-OK _U-SEED-PRIMS-GROUP
    S" . U."                                 1 0 UK-CELL UK-CELL 0 _U-SEED-PRIMS-GROUP
    S" CR"                                   0 0 UK-CELL UK-CELL 0 _U-SEED-PRIMS-GROUP
    S" BL"                                   0 1 UK-CELL UK-CHAR UWF-LM1-OK _U-SEED-PRIMS-GROUP
    S" DEPTH"                                0 1 UK-CELL UK-U    0 _U-SEED-PRIMS-GROUP
    S" TRUE FALSE"                           0 1 UK-CELL UK-FLAG UWF-LM1-OK _U-SEED-PRIMS-GROUP
    S" THROW"                                1 0 UK-N UK-CELL    UWF-LM1-OK _U-SEED-PRIMS-GROUP ;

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
        DUP 0xFF AND 4 = IF
            8 RSHIFT 0xFFFF AND NIP UK-WORD SWAP UERR-NONE EXIT
        THEN
        DROP 0 UERR-NONE EXIT
    THEN
    DROP UK-CELL 0 UERR-DECL ;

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

: _U-PARSE-EFF-FLAT  ( a u -- eff-id err )
    16 _US@ >R 17 _US@ >R 18 _US@ >R
    17 _US! 16 _US! 0 18 _US!
    _UE-ALLOC DUP 0< IF DROP R> 18 _US! R> 17 _US! R> 16 _US! -1 UERR-LIMIT EXIT THEN
    46 _US!  0 47 _US! 0 48 _US! 0 49 _US! 0 50 _US! 0 51 _US!
    BEGIN _UP-NEXT DUP 0<> WHILE
        2DUP S" --" _U-STR= IF 2DROP 1 47 _US!
        ELSE 2DUP _U-VAR-TOK? IF 2DROP 51 _US@ 1 OR 51 _US!
        ELSE 2DUP _U-PARSE-TOK? IF 2DROP
        ELSE 2DUP _U-COLON-END? IF
            2DROP _U-PARSE-KIND-NOXT
            DUP UERR-NONE <> IF 50 _US! 2DROP ELSE
                2DROP DUP UK-SPAN = OVER UK-TILES = OR IF
                    UK-TILES = IF UK-TILES ELSE UK-ADDR THEN 54 _US!
                    51 _US@ 256 + 51 _US!
                    51 _US@ 8 RSHIFT 12 LSHIFT
                    DUP 54 _US@ OR 0x100 OR
                    47 _US@ 0= IF 48 _US@ 8 < IF 48 _US@ 46 _US@ _UE-IN! 1 48 _US+ ELSE DROP UERR-LIMIT 50 _US! THEN
                    ELSE 49 _US@ 8 < IF 49 _US@ 46 _US@ _UE-OUT1! 1 49 _US+ ELSE DROP UERR-LIMIT 50 _US! THEN THEN
                    UK-U OR 0x200 OR
                    47 _US@ 0= IF 48 _US@ 8 < IF 48 _US@ 46 _US@ _UE-IN! 1 48 _US+ ELSE DROP UERR-LIMIT 50 _US! THEN
                    ELSE 49 _US@ 8 < IF 49 _US@ 46 _US@ _UE-OUT1! 1 49 _US+ ELSE DROP UERR-LIMIT 50 _US! THEN THEN
                ELSE
                    47 _US@ 0= IF 48 _US@ 8 < IF 48 _US@ 46 _US@ _UE-IN! 1 48 _US+ ELSE DROP UERR-LIMIT 50 _US! THEN
                    ELSE 49 _US@ 8 < IF 49 _US@ 46 _US@ _UE-OUT1! 1 49 _US+ ELSE DROP UERR-LIMIT 50 _US! THEN THEN
                THEN
            THEN
        ELSE
            2DROP UK-CELL
            47 _US@ 0= IF 48 _US@ 8 < IF 48 _US@ 46 _US@ _UE-IN! 1 48 _US+ ELSE DROP UERR-LIMIT 50 _US! THEN
            ELSE 49 _US@ 8 < IF 49 _US@ 46 _US@ _UE-OUT1! 1 49 _US+ ELSE DROP UERR-LIMIT 50 _US! THEN THEN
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
    2DUP S" word(" _U-STR= IF
        2DROP _UP-BALANCED 0= IF 2DROP UK-CELL 0 UERR-DECL EXIT THEN
        _U-PARSE-EFF-FLAT >R 1 + R> UK-WORD -ROT EXIT
    THEN
    DUP NEGATE 18 _US+ 2DROP _U-PARSE-KIND-NOXT ;

: _UPEF-PUSH  ( slot -- )
    31 _US@ 0= IF
        32 _US@ 8 < IF 32 _US@ 30 _US@ _UE-IN! 1 32 _US+ ELSE DROP UERR-LIMIT 39 _US! THEN
    ELSE 35 _US@ 0= IF
        33 _US@ 8 < IF 33 _US@ 30 _US@ _UE-OUT1! 1 33 _US+ ELSE DROP UERR-LIMIT 39 _US! THEN
    ELSE
        34 _US@ 4 < IF 34 _US@ 30 _US@ _UE-OUT2! 1 34 _US+ ELSE DROP UERR-LIMIT 39 _US! THEN
    THEN THEN ;

: _U-FIND-SPAN-SRC  ( a u -- part-of )
    57 _US! 56 _US!
    BEGIN 57 _US@ 1 > WHILE
        56 _US@ 57 _US@ 1 - + C@ [CHAR] ' = IF -1 57 _US+ ELSE
            32 _US@ 0 ?DO
                I 32 * _UA-INAM _UB + 56 _US@ 57 _US@ _U-CSTR= IF I 1 + UNLOOP EXIT THEN
            LOOP 0 EXIT
        THEN
    REPEAT 0 ;

: _U-PARSE-EFFECT  ( a u -- eff-id err )
    17 _US! 16 _US! 0 18 _US!
    _UE-ALLOC DUP 0< IF DROP -1 UERR-LIMIT EXIT THEN
    30 _US!  0 31 _US! 0 32 _US! 0 33 _US! 0 34 _US!
    0 35 _US! 0 36 _US! 0 37 _US! 0 38 _US! 0 39 _US!
    8 0 ?DO 0 I 32 * _UA-INAM _UB + C! LOOP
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
                    42 _US@ DUP UK-SPAN = SWAP UK-TILES = OR IF UERR-DECL 39 _US! ELSE
                        UK-ADDR 42 _US@ 18 LSHIFT OR 43 _US@ 34 LSHIFT OR _UPEF-PUSH
                    THEN
                ELSE 42 _US@ DUP UK-SPAN = SWAP UK-TILES = OR IF
                    1 37 _US+  0 45 _US!
                    31 _US@ 0= IF
                        32 _US@ 8 < IF 40 _US@ 41 _US@ 1 - 32 _US@ 32 * _UA-INAM _UB + _U-COPY-UP31 THEN
                    ELSE
                        40 _US@ 41 _US@ 1 - 2DUP + 1 - C@ [CHAR] ' = IF
                            _U-FIND-SPAN-SRC 45 _US!
                        ELSE 2DROP THEN
                    THEN
                    37 _US@ 12 LSHIFT 45 _US@ 26 LSHIFT OR
                    DUP 42 _US@ UK-TILES = IF UK-TILES ELSE UK-ADDR THEN OR 0x100 OR _UPEF-PUSH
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
    42 _US@ DUP UK-SPAN = SWAP UK-TILES = OR IF 0 0 -1 UERR-DECL EXIT THEN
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
    42 _US@ DUP UK-SPAN = SWAP UK-TILES = OR IF -1 UERR-DECL EXIT THEN
    42 _US@ DUP UK-XT = SWAP UK-WORD = OR 43 _US@ 0<> AND IF
        43 _US@ 1 - _UE-FL@ 2 AND 0<> IF -1 UERR-DECL EXIT THEN
        42 _US@ UK-WORD = IF 4 ELSE 3 THEN 44 _US!
        40 _US@ 41 _US@ _UK-FIND IF
            _UK-ENTRY 40 + @ DUP 0xFF AND 44 _US@ <> IF DROP -1 UERR-DECL EXIT THEN
            8 RSHIFT 0xFFFF AND 43 _US@ <> IF -1 UERR-DECL EXIT THEN
            -1 UERR-NONE EXIT
        ELSE DROP THEN
        40 _US@ 41 _US@ 42 _US@ 43 _US@ 8 LSHIFT 44 _US@ OR _UK-ADD
        0< IF -1 UERR-LIMIT ELSE -1 UERR-NONE THEN EXIT
    THEN
    42 _US@ UK-CELL = 42 _US@ UK-XT = OR 42 _US@ UK-WORD = OR IF -1 UERR-DECL EXIT THEN
    40 _US@ 41 _US@ _UK-FIND IF
        DUP _UK-ENTRY 40 + @ 0xFF AND DUP 3 = SWAP 4 = OR IF DROP -1 UERR-DECL EXIT THEN
        _UK-ENTRY 32 + @ 42 _US@ <> IF -1 UERR-DECL EXIT THEN
        -1 UERR-NONE EXIT
    ELSE DROP THEN
    40 _US@ 41 _US@ 42 _US@ 0x10000 _UK-ADD
    0< IF -1 UERR-LIMIT ELSE -1 UERR-NONE THEN ;

\ =====================================================================
\  6. Seed Managed-Data Words (managed-data.md s14), Wait Words, & Init
\ =====================================================================

: _U-SEED-EFF  ( na nu ea eu wfl -- )
    >R 2SWAP 51 _US! 50 _US!
    _U-PARSE-EFFECT DROP DUP 0< IF DROP R> DROP EXIT THEN
    DUP 50 _US@ 51 _US@ ROT _UE-ENTRY _U-COPY-UP31
    DUP _UE-FL@ 36 OR OVER _UE-FL!
    R> SWAP _UW-WFL! ;

: _U-MARK-WRITER  ( a u -- )
    _UE-FIND IF DUP _UE-FL@ 128 OR SWAP _UE-FL! ELSE DROP THEN ;

: _U-SEED-MANAGED1  ( -- )
    \ Windows
    S" OBJ-READY?" S" -- f: flag" 0 _U-SEED-EFF
    S" OBJ-ENGINE" S" -- engine: u cause: u" 0 _U-SEED-EFF
    S" OBJ-OPEN"   S" -- ior: n" UWF-OPENS-WIN _U-SEED-EFF
    S" OBJ-CLOSE"  S" --" UWF-CLOSES-WIN _U-SEED-EFF
    S" OBJ-WITHIN" S" i*x xt -- j*x" 0 _U-SEED-EFF
    S" OBJ-POLL"   S" -- reopened: flag" UWF-NEEDS-WIN UWF-MAY-POLL OR _U-SEED-EFF
    \ Handles and owners
    S" OBJ-HANDLE" S" t: tagged id: u gen: u -- h: handle ior: n" UWF-NEEDS-WIN UWF-USES-OBJ OR _U-SEED-EFF
    S" OBJ-GET"    S" h: handle -- r: ref ior: n" UWF-NEEDS-WIN UWF-USES-OBJ OR _U-SEED-EFF
    S" OBJ-SET"    S" r: ref h: handle -- ior: n" UWF-NEEDS-WIN UWF-USES-OBJ OR _U-SEED-EFF
    S" OBJ-DROP"   S" h: handle -- ior: n" 0 _U-SEED-EFF
    S" OBJ-OWNER-MARK"       S" id: u gen: u -- mark: u" 0 _U-SEED-EFF
    S" OBJ-OWNER-RELEASE-TO" S" mark: u id: u gen: u -- ior: n" 0 _U-SEED-EFF
    S" OBJ-OWNER-RELEASE"    S" id: u gen: u -- ior: n" UWF-OUTSIDE-WIN UWF-MAY-WAIT OR _U-SEED-EFF
    \ Reading
    S" OBJ@"       S" r: ref i: u -- t: tagged" UWF-NEEDS-WIN UWF-LM1-OK OR UWF-USES-OBJ OR _U-SEED-EFF
    S" OBJ-SHAPE@" S" r: ref -- shape: u ior: n" UWF-NEEDS-WIN UWF-LM1-OK OR UWF-USES-OBJ OR _U-SEED-EFF
    S" OBJ-LENGTH" S" r: ref -- n: u ior: n" UWF-NEEDS-WIN UWF-LM1-OK OR UWF-USES-OBJ OR _U-SEED-EFF
    S" OBJ>REF"    S" t: tagged -- r: ref ior: n" UWF-NEEDS-WIN UWF-LM1-OK OR UWF-USES-OBJ OR _U-SEED-EFF
    S" OBJ-CAR"    S" r: ref -- t: tagged ior: n" UWF-NEEDS-WIN UWF-LM1-OK OR UWF-USES-OBJ OR _U-SEED-EFF
    S" OBJ-CDR"    S" r: ref -- t: tagged ior: n" UWF-NEEDS-WIN UWF-LM1-OK OR UWF-USES-OBJ OR _U-SEED-EFF
    S" OBJ-RAW@"   S" r: ref j: u -- x ior: n" UWF-NEEDS-WIN UWF-LM1-OK OR UWF-USES-OBJ OR _U-SEED-EFF
    S" OBJ>SPAN"   S" r: ref buf: span -- n: u ior: n" UWF-NEEDS-WIN UWF-USES-OBJ OR _U-SEED-EFF ;

: _U-SEED-MANAGED2  ( -- )
    \ Writing and making
    S" OBJ!"       S" t: tagged r: ref i: u -- ior: n" UWF-NEEDS-WIN UWF-LM1-OK OR UWF-USES-OBJ OR _U-SEED-EFF
    S" OBJ-RAW!"   S" x r: ref j: u -- ior: n" UWF-NEEDS-WIN UWF-LM1-OK OR UWF-USES-OBJ OR _U-SEED-EFF
    S" OBJ-BYTES!" S" s: span r: ref at: u -- ior: n" UWF-NEEDS-WIN UWF-USES-OBJ OR _U-SEED-EFF
    S" OBJ!"       _U-MARK-WRITER
    S" OBJ-RAW!"   _U-MARK-WRITER
    S" OBJ-BYTES!" _U-MARK-WRITER
    S" OBJ-CONS"   S" car: tagged cdr: tagged -- r: ref ior: n" UWF-NEEDS-WIN UWF-LM1-OK OR UWF-USES-OBJ OR _U-SEED-EFF
    S" OBJ-VECTOR" S" fill: tagged n: u -- r: vector ior: n" UWF-NEEDS-WIN UWF-LM1-OK OR UWF-USES-OBJ OR _U-SEED-EFF
    S" OBJ-BYTES"  S" s: span -- r: bytes ior: n" UWF-NEEDS-WIN UWF-USES-OBJ OR _U-SEED-EFF
    S" OBJ-STRING" S" s: span -- r: string ior: n" UWF-NEEDS-WIN UWF-USES-OBJ OR _U-SEED-EFF
    S" OBJ-RECORD" S" shape: u -- r: record ior: n" UWF-NEEDS-WIN UWF-LM1-OK OR UWF-USES-OBJ OR _U-SEED-EFF
    \ Values
    S" OBJ-NIL"    S" -- t: tagged" UWF-LM1-OK _U-SEED-EFF
    S" OBJ-T"      S" -- t: tagged" UWF-LM1-OK _U-SEED-EFF
    S" INT>OBJ"    S" n: n -- t: tagged ior: n" UWF-LM1-OK _U-SEED-EFF
    S" OBJ>INT"    S" t: tagged -- n: n ior: n" UWF-LM1-OK _U-SEED-EFF
    \ Kinds and collections (outside window)
    S" OBJ-SHAPE"   S" desc: span -- shape: u ior: n" UWF-OUTSIDE-WIN UWF-MAY-WAIT OR _U-SEED-EFF
    S" OBJ-COLLECT" S" how: u -- ior: n" UWF-OUTSIDE-WIN UWF-MAY-WAIT OR _U-SEED-EFF
    \ Waiting words & plain-memory ERASE
    S" IDLE-UNTIL" S" deadline: u --" UWF-MAY-WAIT _U-SEED-EFF
    S" IDLE-MS"    S" ms: u --" UWF-MAY-WAIT _U-SEED-EFF
    S" MS"         S" ms: u --" UWF-MAY-WAIT _U-SEED-EFF
    S" YIELD"      S" --" UWF-MAY-WAIT _U-SEED-EFF
    S" CHIP-WAIT"    S" port: u --" UWF-MAY-WAIT _U-SEED-EFF
    S" CHIP-BOOT"    S" img: span port: u -- ior: n" UWF-MAY-WAIT _U-SEED-EFF
    S" ERASE"        S" a: addr u: u --" 0 _U-SEED-EFF
    S" UROKO-OWNER!" S" id: u gen: u --" 0 _U-SEED-EFF
    S" UROKO-OWNER@" S" -- id: u gen: u" 0 _U-SEED-EFF ;

: _U-SEED-TILES  ( -- )
    S" TDOT TMAC TFMA TDOTACC TAMAC TWMUL TACC-TRY TACC-CLEAR TACC-LOAD TACC-STORE TACC-RELEASE"
    0 0 UK-CELL UK-CELL UWF-USES-TILES _U-SEED-PRIMS-GROUP
    S" TSRC0! TSRC1! TDST!" 1 0 UK-ADDR UK-CELL UWF-USES-TILES _U-SEED-PRIMS-GROUP
    S" TMODE!"              1 0 UK-U UK-CELL UWF-USES-TILES _U-SEED-PRIMS-GROUP
    S" TMODE@ TACC-STATUS@" 0 1 UK-CELL UK-U UWF-USES-TILES _U-SEED-PRIMS-GROUP
    S" TACC-CLAIM?"         0 1 UK-CELL UK-FLAG UWF-USES-TILES _U-SEED-PRIMS-GROUP
    S" TAMAC-SCALAR"  S" x --" UWF-USES-TILES _U-SEED-EFF
    S" TAMAC-SCALARS" S" tiles: addr xs: addr n: u --" UWF-USES-TILES _U-SEED-EFF
    S" TACC-SEND"     S" dst: addr -- status: n" UWF-USES-TILES _U-SEED-EFF
    S" TACC-RELAY"    S" src: addr dst: addr -- status: n" UWF-USES-TILES _U-SEED-EFF
    S" TILE-DOT"      S" a: tiles b: tiles -- acc: n" UWF-USES-TILES _U-SEED-EFF
    S" TILE-MAC"      S" a: tiles b: tiles dst: tiles --" UWF-USES-TILES _U-SEED-EFF
    S" TILE-LOAD"     S" row: tiles --" UWF-USES-TILES _U-SEED-EFF
    S" TILE-STORE"    S" row: tiles --" UWF-USES-TILES _U-SEED-EFF ;

: _U-SEED-TASKS  ( -- )
    S" TASK"              S" arg w: word -- t: task" 0 _U-SEED-EFF
    S" AWAIT"             S" t: task -- r status: n" UWF-MAY-WAIT _U-SEED-EFF
    S" TASK-CANCEL"       S" t: task --" 0 _U-SEED-EFF
    S" TASK-DONE?"        S" t: task -- f: flag" 0 _U-SEED-EFF
    S" UROKO-TASK-ENGINE" S" t: task -- engine: u" 0 _U-SEED-EFF
    S" UROKO-MACHINE!"    S" has-lm1: flag has-tiles: flag --" 0 _U-SEED-EFF
    S" UROKO-MACHINE@"    S" -- has-lm1: flag has-tiles: flag" 0 _U-SEED-EFF
    S" UROKO-PLACE"       S" wid -- engine: u" 0 _U-SEED-EFF ;

: _U-NO-F     ( -- f )              0 ;
: _U-NO-IOR   ( -- ior )            -1 ;
: _U-NO-CLOSE ( -- )                ;
: _U-NO-GET   ( h -- r ior )        DROP 0 -1 ;
: _U-NO-HND   ( t id gen -- h ior ) DROP 2DROP 0 -1 ;
: _U-NO-SET   ( r h -- ior )        2DROP -1 ;
: _U-NO-DROP  ( h -- ior )          DROP -1 ;
: _U-NO-SHAPE ( a u -- sh ior )     2DROP 0 -1 ;
: _U-NO-HOLD    ( -- hold )                 0 ;
: _U-NO-ENG     ( -- eng cause )            0 0 ;
: _U-NO-LTSUB   ( a u arg n -- tag ior )    2DROP 2DROP 0 -1 ;
: _U-NO-LTPOLL  ( tag -- res st done? )     DROP 0 0 0 ;
: _U-NO-LTAWAIT ( tag -- res st )           DROP 0 3 ;
: _U-NO-DISC    ( tag -- )                  DROP ;
: _U-NO-EMIT    ( wid -- a u err )          DROP 0 0 UERR-KIND ;

DEFER _U-CJ-READY?   ( -- f: flag )
DEFER _U-CJ-OPEN     ( -- ior: n )
DEFER _U-CJ-CLOSE    ( -- )
DEFER _U-CJ-GET      ( h -- r ior )
DEFER _U-CJ-HANDLE   ( t id gen -- h ior )
DEFER _U-CJ-SET      ( r h -- ior )
DEFER _U-CJ-DROP     ( h -- ior )
DEFER _U-CJ-POLL     ( -- f: flag )
DEFER _U-CJ-SHAPE    ( a u -- sh ior )
DEFER _U-CJ-HOLD@    ( -- hold )
DEFER _U-CJ-ENGINE   ( -- eng cause )
DEFER _U-LT-READY?   ( -- f: flag )
DEFER _U-LT-SUB      ( a u arg n -- tag ior )
DEFER _U-LT-POLL     ( tag -- res st done? )
DEFER _U-LT-AWAIT    ( tag -- res st )
DEFER _U-LT-CANCEL   ( tag -- ior )
DEFER _U-LT-DISC     ( tag -- )
DEFER _U-EMIT-CLOS-D ( wid -- a u err )

' _U-NO-F       IS _U-CJ-READY?
' _U-NO-IOR     IS _U-CJ-OPEN
' _U-NO-CLOSE   IS _U-CJ-CLOSE
' _U-NO-GET     IS _U-CJ-GET
' _U-NO-HND     IS _U-CJ-HANDLE
' _U-NO-SET     IS _U-CJ-SET
' _U-NO-DROP    IS _U-CJ-DROP
' _U-NO-F       IS _U-CJ-POLL
' _U-NO-SHAPE   IS _U-CJ-SHAPE
' _U-NO-HOLD    IS _U-CJ-HOLD@
' _U-NO-ENG     IS _U-CJ-ENGINE
' _U-NO-F       IS _U-LT-READY?
' _U-NO-LTSUB   IS _U-LT-SUB
' _U-NO-LTPOLL  IS _U-LT-POLL
' _U-NO-LTAWAIT IS _U-LT-AWAIT
' _U-NO-DROP    IS _U-LT-CANCEL
' _U-NO-DISC    IS _U-LT-DISC
' _U-NO-EMIT    IS _U-EMIT-CLOS-D

: _U-BIND-ONE  ( na nu defer-xt -- )
    >R _UA-TEMP _UB _U-COPY-UP31
    _UA-TEMP _UB FIND IF R> >BODY ! ELSE DROP R> DROP THEN ;

: _U-TRY-BIND-CHIP  ( -- )
    108 _US@ IF EXIT THEN
    S" OBJ-READY?" _UA-TEMP _UB _U-COPY-UP31
    _UA-TEMP _UB FIND 0= IF DROP EXIT THEN
    ['] _U-CJ-READY? >BODY !
    S" OBJ-OPEN"   ['] _U-CJ-OPEN   _U-BIND-ONE
    S" OBJ-CLOSE"  ['] _U-CJ-CLOSE  _U-BIND-ONE
    S" OBJ-GET"    ['] _U-CJ-GET    _U-BIND-ONE
    S" OBJ-HANDLE" ['] _U-CJ-HANDLE _U-BIND-ONE
    S" OBJ-SET"    ['] _U-CJ-SET    _U-BIND-ONE
    S" OBJ-DROP"   ['] _U-CJ-DROP   _U-BIND-ONE
    S" OBJ-POLL"   ['] _U-CJ-POLL   _U-BIND-ONE
    S" OBJ-SHAPE"  ['] _U-CJ-SHAPE  _U-BIND-ONE
    S" _HOLD@"     ['] _U-CJ-HOLD@  _U-BIND-ONE
    S" OBJ-ENGINE" ['] _U-CJ-ENGINE _U-BIND-ONE
    -1 108 _US! ;

: _U-TRY-BIND-LTASK  ( -- )
    176 _US@ IF EXIT THEN
    S" LTASK-READY?" _UA-TEMP _UB _U-COPY-UP31
    _UA-TEMP _UB FIND 0= IF DROP EXIT THEN
    ['] _U-LT-READY? >BODY !
    S" LTASK-SUBMIT-LISP" ['] _U-LT-SUB    _U-BIND-ONE
    S" LTASK-POLL"        ['] _U-LT-POLL   _U-BIND-ONE
    S" LTASK-AWAIT"       ['] _U-LT-AWAIT  _U-BIND-ONE
    S" LTASK-CANCEL"      ['] _U-LT-CANCEL _U-BIND-ONE
    S" _LT-DISCARD"       ['] _U-LT-DISC   _U-BIND-ONE
    -1 176 _US! ;

: _U-CHIP-READY?  ( -- flag )
    _U-TRY-BIND-CHIP  108 _US@ IF _U-CJ-READY? ELSE 0 THEN ;

: _U-LTASK-READY?  ( -- flag )
    _U-TRY-BIND-LTASK  176 _US@ IF _U-LT-READY? 0<> ELSE 0 THEN ;

\ Standalone handle table (_UA-SAH: 128 * 32 B) & runtime spill/frame stacks
: _U-SA-SLOT  ( idx -- a )        32 * _UA-SAH _UB + ;
: _U-SA-PACK  ( id gen -- o )     0xFFFFFFFF AND SWAP 32 LSHIFT OR ;
: _U-SA-OPEN  ( -- ior )          1 109 _US+  0 ;
: _U-SA-CLOSE ( -- )              109 _US@ 0> IF -1 109 _US+ THEN ;
: _U-SA-POLL  ( -- flag )         111 _US@ 0> IF -1 111 _US+ -1 ELSE 0 THEN ;
: _U-SA-POLL! ( n -- )            111 _US! ;

: _U-SA-HCHK  ( h -- slot ok )
    DUP 0xFFFFFFFF AND SWAP 32 RSHIFT
    DUP 0= IF 2DROP 0 0 EXIT THEN
    OVER 128 U< 0= IF 2DROP 0 0 EXIT THEN
    SWAP _U-SA-SLOT
    DUP 16 + @ 0= IF 2DROP 0 0 EXIT THEN
    DUP 8 + @ ROT <> IF DROP 0 0 EXIT THEN
    -1 ;

: _U-SA-HMAKE  ( ref id gen -- h ior )
    109 _US@ 0= IF DROP 2DROP 0 -1101 EXIT THEN
    _U-SA-PACK 52 _US!  53 _US!
    128 0 ?DO
        I _U-SA-SLOT 16 + @ 0= IF
            I _U-SA-SLOT 54 _US!
            53 _US@ 54 _US@ !
            54 _US@ 8 + @ DUP 0= IF DROP 1 DUP 54 _US@ 8 + ! THEN
            52 _US@ 54 _US@ 16 + !
            110 _US@ 54 _US@ 24 + !  1 110 _US+
            32 LSHIFT I OR 0 UNLOOP EXIT
        THEN
    LOOP
    0 -1104 ;

: _U-SA-HGET  ( h -- r ior )
    109 _US@ 0= IF DROP 0 -1101 EXIT THEN
    _U-SA-HCHK 0= IF DROP 0 -1103 EXIT THEN @ 0 ;

: _U-SA-HSET  ( r h -- ior )
    109 _US@ 0= IF 2DROP -1101 EXIT THEN
    _U-SA-HCHK 0= IF 2DROP -1103 EXIT THEN ! 0 ;

: _U-SA-HDROP  ( h -- ior )
    _U-SA-HCHK 0= IF DROP -1103 EXIT THEN
    0 OVER !  0 OVER 16 + !
    DUP 8 + @ 1 + SWAP 8 + !  0 ;

: _U-WDEP@  ( -- n )              132 _US@ ;
: _U-ASP@   ( -- n )              126 _US@ ;
: _U-ASP!   ( n -- )              126 _US! ;
: _U-HSP@   ( -- n )              127 _US@ ;

: _U-APUSH  ( x -- )
    126 _US@ DUP 64 >= IF DROP DROP -1104 THROW THEN
    DUP 1 + 126 _US!  CELLS _UA-AS _UB + ! ;
: _U-APOP   ( -- x )
    126 _US@ DUP 0= IF DROP -1103 THROW THEN
    1 - DUP 126 _US!  CELLS _UA-AS _UB + @ ;
: _U-ADROP  ( n -- )
    126 _US@ SWAP - 0 MAX 126 _US! ;

: _U-HPUSH2  ( x is_temp -- )
    127 _US@ DUP 64 >= IF DROP 2DROP -1104 THROW THEN
    DUP 1 + 127 _US!
    16 * _UA-HS _UB +  DUP 8 + ROT SWAP !  ! ;
: _U-HPUSH   ( x -- )             0 _U-HPUSH2 ;
: _U-HPUSH-H ( h -- )            -1 _U-HPUSH2 ;
: _U-HPOP2   ( -- x is_temp )
    127 _US@ DUP 0= IF DROP -1103 THROW THEN
    1 - DUP 127 _US!
    16 * _UA-HS _UB +  DUP @ SWAP 8 + @ ;
: _U-HPOP    ( -- x )             _U-HPOP2 DROP ;

: _U-WIN-OPEN   ( -- ior )
    _U-CHIP-READY? IF _U-CJ-OPEN ELSE _U-SA-OPEN THEN
    DUP 0= IF 1 132 _US+ THEN ;
: _U-WIN-CLOSE  ( -- )
    132 _US@ 0> IF -1 132 _US+ THEN
    _U-CHIP-READY? IF _U-CJ-CLOSE ELSE _U-SA-CLOSE THEN ;
: _U-WIN-RUN    ( i*x xt -- j*x )
    _U-WIN-OPEN ?DUP IF NIP THROW THEN
    CATCH _U-WIN-CLOSE THROW ;
: _U-HGET       ( h -- r ior )
    _U-CHIP-READY? IF _U-CJ-GET ELSE _U-SA-HGET THEN ;
: _U-HMAKE      ( r -- h ior )
    101 _US@ 102 _US@
    _U-CHIP-READY? IF _U-CJ-HANDLE ELSE _U-SA-HMAKE THEN ;
: _U-HSET       ( r h -- ior )
    _U-CHIP-READY? IF _U-CJ-SET ELSE _U-SA-HSET THEN ;
: _U-HDROP      ( h -- ior )
    _U-CHIP-READY? IF _U-CJ-DROP ELSE _U-SA-HDROP THEN ;
: _U-POLL       ( -- flag )
    _U-CHIP-READY? IF _U-CJ-POLL ELSE _U-SA-POLL THEN ;
: _U-POLL-WAIT? ( -- flag )
    _U-CHIP-READY? IF _U-CJ-HOLD@ 1 AND 0<> ELSE 111 _US@ 0<> THEN ;

: _U-FPUSH  ( -- )
    133 _US@ DUP 16 >= IF DROP -1104 THROW THEN
    DUP 1 + 133 _US!
    3 * CELLS _UA-FS _UB +
    132 _US@ OVER !
    126 _US@ OVER 8 + !
    127 _US@ SWAP 16 + ! ;

: _U-FPOP-OK  ( -- )
    133 _US@ 0> IF -1 133 _US+ THEN ;

: _U-FPOP-ERR  ( -- )
    133 _US@ DUP 0= IF DROP EXIT THEN
    1 - DUP 133 _US!
    3 * CELLS _UA-FS _UB + >R
    BEGIN 127 _US@ R@ 16 + @ > WHILE
        _U-HPOP2 IF _U-HDROP DROP ELSE DROP THEN
    REPEAT
    R@ 8 + @ 126 _US!
    BEGIN 132 _US@ R@ @ > WHILE
        _U-WIN-CLOSE
    REPEAT
    R> DROP ;

: _U-SAFE-RUN  ( i*x xt -- j*x )
    _U-FPUSH CATCH ?DUP IF _U-FPOP-ERR THROW THEN _U-FPOP-OK ;

: _UR-IN-HEAP?  ( x -- flag )
    _UA-RHEAP _UB -  DUP 66 _US@ U< SWAP 7 AND 0= AND ;
: _UR-TASK@     ( r -- tid )         8 + @ ;
: _UR-CHK-ESC   ( val dst-tid -- )
    139 _US@ DUP 0= IF 2DROP DROP EXIT THEN
    ROT DUP _UR-IN-HEAP? 0= IF 2DROP DROP EXIT THEN
    _UR-TASK@ OVER =  -ROT <> AND
    IF UTX-ESCAPE THROW THEN ;
: _UR-PROMOTE   ( r tid -- )
    OVER _UR-IN-HEAP? 0= IF 2DROP EXIT THEN
    OVER _UR-TASK@ = IF 0 SWAP 8 + ! ELSE DROP THEN ;

: _U-MVAR!  ( r var -- ior )
    OVER 0 _UR-CHK-ESC
    DUP @ DUP 0<> IF
        2 PICK SWAP _U-HSET 0= IF 2DROP 0 EXIT THEN
    ELSE DROP THEN
    SWAP _U-HMAKE ?DUP IF NIP NIP EXIT THEN
    SWAP ! 0 ;

: _U-SPILL-REF  ( r -- )
    _U-CHIP-READY? IF
        DUP 5 = IF DROP 0 0 _U-HPUSH2 EXIT THEN
    THEN
    _U-HMAKE THROW -1 _U-HPUSH2 ;

: _U-UNSPILL-REF  ( -- r )
    _U-HPOP2 0= IF DROP 5 EXIT THEN
    DUP _U-HGET ?DUP IF NIP SWAP _U-HDROP DROP THROW THEN
    SWAP _U-HDROP DROP ;

: _U-INIT-DEFAULTS  ( -- )
    1 101 _US!  1 102 _US!  -1 103 _US!
    0 104 _US!  0 105 _US!  0 106 _US!  0 107 _US!
    0 109 _US!  0 110 _US!  0 111 _US!  0 126 _US!  0 127 _US!
    0 128 _US!  0 129 _US!  0 130 _US!  0 131 _US!
    0 132 _US!  0 133 _US!  0 134 _US!  0 135 _US!
    0 136 _US!  0 137 _US!  -1 138 _US! 0 139 _US!
    0 140 _US!  0 141 _US!
    0 180 _US!  0 181 _US!  -1 182 _US! ;

: _U-INIT  ( -- )
    _UA @ 0<> IF EXIT THEN
    _UA-SIZE ALLOCATE ABORT" uroko: arena allocate failed"
    DUP _UA !  _UA-SIZE 0 FILL
    1 7 _US!  1 8 _US!
    _U-INIT-DEFAULTS
    _UK-INIT-BUILTINS
    _U-SEED-CORE
    _U-SEED-MANAGED1
    _U-SEED-MANAGED2
    _U-SEED-TILES
    _U-SEED-TASKS
    _U-TRY-BIND-CHIP
    _U-TRY-BIND-LTASK ;

\ =====================================================================
\  7. Public EFFECT & UROKO-KIND Words & Base BIOS/KDOS Declarations
\ =====================================================================

: _U-REG-EFFECT  ( na nu ea eu -- err )
    _U-INIT 2SWAP 51 _US! 50 _US!
    _U-PARSE-EFFECT DUP UERR-NONE <> IF NIP _U-FINDING! 5 _US@ EXIT THEN
    DROP DUP 0< IF DROP UERR-DECL _U-FINDING! UERR-DECL EXIT THEN
    120 _US!  50 _US@ 51 _US@ 120 _US@ _UE-ENTRY _U-COPY-UP31
    0 121 _US!
    120 _US@ _UE-NIN 0 ?DO I 120 _US@ _UE-IN@ 0xFF AND _UK-IS-REF? IF UWF-NEEDS-WIN 121 _US! THEN LOOP
    120 _US@ _UE-NOUT1 0 ?DO I 120 _US@ _UE-OUT1@ 0xFF AND _UK-IS-REF? IF UWF-NEEDS-WIN 121 _US! THEN LOOP
    121 _US@ 120 _US@ _UW-WFL!
    UERR-NONE ;

: EFFECT  ( "name" -- )
    _U-INIT
    BL WORD COUNT DUP 0= IF 2DROP EXIT THEN
    31 MIN 48 _US!  _UA-NAME _UB 48 _US@ MOVE
    10 WORD COUNT 49 _US! 47 _US!  0
    BEGIN DUP 49 _US@ < WHILE
        47 _US@ OVER + C@ [CHAR] ( = IF
            47 _US@ 49 _US@ ROT _U-SCAN-PAREN
            0= IF 2DROP DROP UERR-DECL _U-FINDING! EXIT THEN
            DROP _UA-NAME _UB 48 _US@ 2SWAP _U-REG-EFFECT DROP EXIT
        THEN
        1 +
    REPEAT DROP UERR-DECL _U-FINDING! ;

: UROKO-KIND  ( "name" "base" -- )
    _U-INIT
    BL WORD COUNT DUP 0= IF 2DROP UERR-DECL _U-FINDING! EXIT THEN
    31 MIN 48 _US!  _UA-NAME _UB 48 _US@ MOVE
    10 WORD COUNT 180 MIN 49 _US!
    _UA-TEMP _UB 256 0 FILL
    S" kind: " _UA-TEMP _UB SWAP MOVE
    _UA-NAME _UB _UA-TEMP _UB 6 + 48 _US@ MOVE
    32 _UA-TEMP _UB 6 + 48 _US@ + C!
    _UA-TEMP _UB 7 + 48 _US@ + 49 _US@ MOVE
    _UA-TEMP _UB 7 48 _US@ + 49 _US@ + _U-PARSE-KIND-DECL NIP _U-FINDING! ;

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
    S" WITHIN"      UWF-LM1-OK   _U-SET-WORD-WFL
    S" KEY"         UWF-MAY-WAIT _U-SET-WORD-WFL
    S" ACCEPT"      UWF-MAY-WAIT _U-SET-WORD-WFL
    S" KERNEL-WAIT" UWF-MAY-WAIT _U-SET-WORD-WFL
    2 _US@ 3 _US!  63 _US@ 64 _US!
    2 _US@ 0 ?DO
        I _UE-FL@ 32 OR I _UE-FL!
        I _U-BIND-XT
    LOOP ;
_U-MARK-BASE

\ =====================================================================
\  8. RECORD Declarations & Standalone/Chiplet Runtime Support
\ =====================================================================

: _UR-ENTRY  ( idx -- a )   840 * _UA-RECS _UB + ;
: _UR-FLD    ( fi rid -- a ) _UR-ENTRY 72 + SWAP 48 * + ;

\ Standalone record slab runtime helpers (used when chiplet.f is absent).
\ Layout: +0 shape, +8 owner task_id (0=outer), +16 nt tagged, +16+nt*8 nr raw.
: _UR-NEW  ( shape nt nr -- r ior )
    + 2 + CELLS  DUP 66 _US@ + 4096 > IF 2DROP 0 -1 EXIT THEN
    _UA-RHEAP _UB 66 _US@ +  SWAP 66 _US+
    DUP ROT SWAP !  139 _US@ OVER 8 + !  0 ;
: _UR-T@  ( r i -- v )       2 + CELLS + @ ;
: _UR-T!  ( v r i -- ior )
    >R 2DUP _UR-TASK@ _UR-CHK-ESC  R> 2 + CELLS + ! 0 ;
: _UR-R@  ( r nt j -- v )    + 2 + CELLS + @ ;
: _UR-R!  ( v r nt j -- ior ) + 2 + CELLS + ! 0 ;
: _UR-NARROW  ( r shape -- r' ior )
    OVER @ = IF 0 ELSE DROP 0 -1 THEN ;

: _UR-FIND  ( a u -- rid found )
    57 _US! 56 _US!
    65 _US@ 0 ?DO
        I _UR-ENTRY 56 _US@ 57 _US@ _U-CSTR= IF I 1 + -1 UNLOOP EXIT THEN
    LOOP 0 0 ;

: _UR-BUILD-NAME  ( p1a p1u p2a p2u p3a p3u -- a u )
    87 _US! 86 _US!  85 _US! 84 _US!  83 _US! 82 _US!
    0 88 _US!
    83 _US@ 31 88 _US@ - MIN DUP 0> IF
        82 _US@ _UA-NAME _UB 88 _US@ + ROT DUP 88 _US+ MOVE
    ELSE DROP THEN
    85 _US@ 31 88 _US@ - MIN DUP 0> IF
        84 _US@ _UA-NAME _UB 88 _US@ + ROT DUP 88 _US+ MOVE
    ELSE DROP THEN
    87 _US@ 31 88 _US@ - MIN DUP 0> IF
        86 _US@ _UA-NAME _UB 88 _US@ + ROT DUP 88 _US+ MOVE
    ELSE DROP THEN
    _UA-NAME _UB 88 _US@ ;

: _UR-ADD-OP  ( na nu -- id )
    _UE-ALLOC DUP 0< IF NIP NIP EXIT THEN
    >R R@ _UE-ENTRY _U-COPY-UP31
    UWF-NEEDS-WIN UWF-LM1-OK OR UWF-RECORD-OP OR UWF-USES-OBJ OR R@ _UW-WFL!
    R> ;

: _UR-COMPILE-OP  ( id -- )
    81 _US@ 0= 130 _US@ 0<> OR IF DROP EXIT THEN
    _UA-EMIT _UB 74 _US@ _U-EVAL-LONG
    _U-BIND-XT ;

: _UR-FIND-BY-KID  ( kid -- shape )
    52 _US!
    65 _US@ 0 ?DO
        I 75 _US@ <> IF
            I _UR-ENTRY 32 + @ 52 _US@ = IF
                I _UR-ENTRY 64 + @ UNLOOP EXIT
            THEN
        THEN
    LOOP 0 ;

: _UR-TAG-KIND  ( uk -- kw )
    DUP UK-TAGGED = IF DROP 0 EXIT THEN
    DUP UK-FLAG   = IF DROP 2 EXIT THEN
    DUP UK-CHAR   = IF DROP 3 EXIT THEN
    DUP UK-LIST   UROKO-REFINES? IF DROP 5 EXIT THEN
    DUP UK-STRING UROKO-REFINES? IF DROP 6 EXIT THEN
    DUP UK-VECTOR UROKO-REFINES? IF DROP 7 EXIT THEN
    DUP UK-BYTES  UROKO-REFINES? IF DROP 8 EXIT THEN
    DUP UK-RECORD UROKO-REFINES? IF
        _UR-FIND-BY-KID DUP 0<> IF 32 LSHIFT 9 OR ELSE DROP 4 THEN EXIT
    THEN
    DUP UK-REF UROKO-REFINES? IF DROP 4 EXIT THEN
    DROP 0 ;

: _UR-RAW-KIND  ( uk -- rw )
    DUP UK-N = IF DROP 17 EXIT THEN
    UK-U = IF 18 ELSE 16 THEN ;

\ Build managed-data.md s8 binary shape descriptor in sp_buf (_UA-SP) and call OBJ-SHAPE
: _UR-REG-SHAPE  ( -- shape ok )
    _UA-SP _UB 512 0 FILL
    77 _US@ _UA-SP _UB !
    78 _US@ _UA-SP _UB 8 + !
    75 _US@ _UR-ENTRY C@ 120 _US!
    120 _US@ _UA-SP _UB 16 + !
    79 _US@ 0 ?DO
        I 75 _US@ _UR-FLD 121 _US!
        121 _US@ 32 + @ 122 _US!
        121 _US@ 40 + @ DUP 1 AND IF
            8 RSHIFT 0xFF AND 123 _US!
            122 _US@ DUP UK-SPAN = SWAP UK-TILES = OR IF
                16  _UA-SP _UB 24 + 77 _US@ 123 _US@ + CELLS + !
                18  _UA-SP _UB 24 + 77 _US@ 123 _US@ + 1 + CELLS + !
            ELSE
                122 _US@ _UR-RAW-KIND
                _UA-SP _UB 24 + 77 _US@ 123 _US@ + CELLS + !
            THEN
        ELSE
            8 RSHIFT 0xFF AND 123 _US!
            122 _US@ _UR-TAG-KIND
            _UA-SP _UB 24 + 123 _US@ CELLS + !
        THEN
    LOOP
    77 _US@ 78 _US@ + CELLS 24 + 124 _US!
    75 _US@ _UR-ENTRY 1 +  _UA-SP _UB 124 _US@ +  120 _US@  MOVE
    _UA-SP _UB  124 _US@ 120 _US@ +  _U-CJ-SHAPE
    IF DROP UERR-DECL _U-FINDING! 0 0 EXIT THEN
    DUP 75 _US@ _UR-ENTRY 64 + !  -1 ;

\ Emit generated runtime words for record rid (0-based in slot 75)
: _UR-GEN-MAKE  ( -- )
    S" MAKE-" 75 _US@ _UR-ENTRY COUNT S" " _UR-BUILD-NAME _UR-ADD-OP
    DUP 0< IF DROP EXIT THEN 89 _US!
    0 48 _US!  0 49 _US!  \ 48=nin, 49=sgrp
    79 _US@ 0 ?DO
        I 75 _US@ _UR-FLD 32 + @ 50 _US!
        I 75 _US@ _UR-FLD 40 + @ 16 RSHIFT 0xFFFF AND 51 _US!
        50 _US@ DUP UK-SPAN = SWAP UK-TILES = OR IF
            1 49 _US+
            48 _US@ 7 < IF
                50 _US@ UK-TILES = IF UK-TILES ELSE UK-ADDR THEN
                0x100 OR 49 _US@ 12 LSHIFT OR 48 _US@ 89 _US@ _UE-IN! 1 48 _US+
                UK-U    0x200 OR 49 _US@ 12 LSHIFT OR 48 _US@ 89 _US@ _UE-IN! 1 48 _US+
            THEN
        ELSE
            48 _US@ 8 < IF
                50 _US@ 51 _US@ 34 LSHIFT OR 48 _US@ 89 _US@ _UE-IN! 1 48 _US+
            THEN
        THEN
    LOOP
    89 _US@ 48 _US@ 2 0 4 _UE-SET-CNT
    76 _US@ 0 89 _US@ _UE-OUT1!
    UK-N    1 89 _US@ _UE-OUT1!
    81 _US@ IF
        _UEB-RST S" : " _UEB-S  89 _US@ _UE-ENTRY COUNT _UEB-S  32 _UEB-C
        80 _US@ IF
            75 _US@ _UR-ENTRY 64 + @ _UEB-U
            S"  OBJ-RECORD DUP IF >R DROP " _UEB-S
            48 _US@ 0 ?DO S" DROP " _UEB-S LOOP
            S" 0 R> EXIT THEN DROP >R " _UEB-S
        ELSE
            75 _US@ _UR-ENTRY 64 + @ _UEB-U 32 _UEB-C
            77 _US@ _UEB-U 32 _UEB-C 78 _US@ _UEB-U
            S"  _UR-NEW DUP IF >R DROP " _UEB-S
            48 _US@ 0 ?DO S" DROP " _UEB-S LOOP
            S" 0 R> EXIT THEN DROP >R " _UEB-S
        THEN
        79 _US@ 0 ?DO
            79 _US@ 1 - I - 75 _US@ _UR-FLD 50 _US!
            50 _US@ 40 + @ DUP 1 AND IF
                8 RSHIFT 0xFF AND 51 _US!
                50 _US@ 32 + @ DUP UK-SPAN = SWAP UK-TILES = OR IF
                    80 _US@ IF
                        S" R@ " _UEB-S 51 _US@ 1 + _UEB-U S"  OBJ-RAW! DROP R@ " _UEB-S
                        51 _US@ _UEB-U S"  OBJ-RAW! DROP " _UEB-S
                    ELSE
                        S" R@ " _UEB-S 77 _US@ _UEB-U 32 _UEB-C 51 _US@ 1 + _UEB-U
                        S"  _UR-R! DROP R@ " _UEB-S 77 _US@ _UEB-U 32 _UEB-C 51 _US@ _UEB-U
                        S"  _UR-R! DROP " _UEB-S
                    THEN
                ELSE
                    80 _US@ IF
                        S" R@ " _UEB-S 51 _US@ _UEB-U S"  OBJ-RAW! DROP " _UEB-S
                    ELSE
                        S" R@ " _UEB-S 77 _US@ _UEB-U 32 _UEB-C 51 _US@ _UEB-U S"  _UR-R! DROP " _UEB-S
                    THEN
                THEN
            ELSE
                8 RSHIFT 0xFF AND 51 _US!
                80 _US@ IF
                    S" R@ " _UEB-S 51 _US@ 1 + _UEB-U S"  OBJ! DROP " _UEB-S
                ELSE
                    S" R@ " _UEB-S 51 _US@ _UEB-U S"  _UR-T! DROP " _UEB-S
                THEN
            THEN
        LOOP
        S" R> 0 ;" _UEB-S
        89 _US@ _UR-COMPILE-OP
    THEN ;

: _UR-GEN-FIELD  ( fi -- )
    75 _US@ _UR-FLD 46 _US!
    46 _US@ 32 + @ 47 _US!                          \ fkind
    46 _US@ 40 + @ 48 _US!                          \ fmeta
    48 _US@ 1 AND 49 _US!                           \ is_raw
    48 _US@ 8 RSHIFT 0xFF AND 50 _US!               \ slot idx
    48 _US@ 16 RSHIFT 0xFFFF AND 51 _US!            \ aux_eff
    \ 1) Reader: <rec>.<field>
    75 _US@ _UR-ENTRY COUNT S" ." 46 _US@ COUNT _UR-BUILD-NAME _UR-ADD-OP
    DUP 0< IF DROP EXIT THEN 89 _US!
    76 _US@ 0 89 _US@ _UE-IN!
    47 _US@ DUP UK-SPAN = SWAP UK-TILES = OR IF
        89 _US@ 1 2 0 4 _UE-SET-CNT
        47 _US@ UK-TILES = IF UK-TILES ELSE UK-ADDR THEN
        0x100 OR 0x1000 OR 0 89 _US@ _UE-OUT1!
        UK-U    0x200 OR 0x1000 OR 1 89 _US@ _UE-OUT1!
    ELSE
        89 _US@ 1 1 0 4 _UE-SET-CNT
        47 _US@ 51 _US@ 34 LSHIFT OR 0 89 _US@ _UE-OUT1!
    THEN
    81 _US@ IF
        _UEB-RST S" : " _UEB-S 89 _US@ _UE-ENTRY COUNT _UEB-S 32 _UEB-C
        47 _US@ DUP UK-SPAN = SWAP UK-TILES = OR IF
            80 _US@ IF
                S" DUP " _UEB-S 50 _US@ _UEB-U S"  OBJ-RAW@ THROW SWAP " _UEB-S
                50 _US@ 1 + _UEB-U S"  OBJ-RAW@ THROW ;" _UEB-S
            ELSE
                S" DUP " _UEB-S 77 _US@ _UEB-U 32 _UEB-C 50 _US@ _UEB-U
                S"  _UR-R@ SWAP " _UEB-S 77 _US@ _UEB-U 32 _UEB-C 50 _US@ 1 + _UEB-U
                S"  _UR-R@ ;" _UEB-S
            THEN
        ELSE 49 _US@ IF
            80 _US@ IF 50 _US@ _UEB-U S"  OBJ-RAW@ THROW ;" _UEB-S
            ELSE 77 _US@ _UEB-U 32 _UEB-C 50 _US@ _UEB-U S"  _UR-R@ ;" _UEB-S THEN
        ELSE
            80 _US@ IF 50 _US@ 1 + _UEB-U S"  OBJ@ ;" _UEB-S
            ELSE 50 _US@ _UEB-U S"  _UR-T@ ;" _UEB-S THEN
        THEN THEN
        89 _US@ _UR-COMPILE-OP
    THEN
    \ 2) Writer: <rec>.<field>! (marked _UEF-WRITER = 128 in _UE-FL@)
    75 _US@ _UR-ENTRY COUNT S" ." 46 _US@ COUNT _UR-BUILD-NAME
    DUP 31 < IF 2DUP + [CHAR] ! SWAP C! 1 + THEN _UR-ADD-OP
    DUP 0< IF DROP EXIT THEN 89 _US!
    47 _US@ DUP UK-SPAN = SWAP UK-TILES = OR IF
        89 _US@ 3 1 0 132 _UE-SET-CNT
        47 _US@ UK-TILES = IF UK-TILES ELSE UK-ADDR THEN
        0x100 OR 0x1000 OR 0 89 _US@ _UE-IN!
        UK-U    0x200 OR 0x1000 OR 1 89 _US@ _UE-IN!
        76 _US@ 2 89 _US@ _UE-IN!
    ELSE
        89 _US@ 2 1 0 132 _UE-SET-CNT
        47 _US@ 51 _US@ 34 LSHIFT OR 0 89 _US@ _UE-IN!
        76 _US@ 1 89 _US@ _UE-IN!
    THEN
    UK-N 0 89 _US@ _UE-OUT1!
    81 _US@ IF
        _UEB-RST S" : " _UEB-S 89 _US@ _UE-ENTRY COUNT _UEB-S 32 _UEB-C
        47 _US@ DUP UK-SPAN = SWAP UK-TILES = OR IF
            80 _US@ IF
                S" DUP >R " _UEB-S 50 _US@ 1 + _UEB-U S"  OBJ-RAW! DROP R> " _UEB-S
                50 _US@ _UEB-U S"  OBJ-RAW! ;" _UEB-S
            ELSE
                S" DUP >R " _UEB-S 77 _US@ _UEB-U 32 _UEB-C 50 _US@ 1 + _UEB-U
                S"  _UR-R! DROP R> " _UEB-S 77 _US@ _UEB-U 32 _UEB-C 50 _US@ _UEB-U
                S"  _UR-R! ;" _UEB-S
            THEN
        ELSE 49 _US@ IF
            80 _US@ IF 50 _US@ _UEB-U S"  OBJ-RAW! ;" _UEB-S
            ELSE 77 _US@ _UEB-U 32 _UEB-C 50 _US@ _UEB-U S"  _UR-R! ;" _UEB-S THEN
        ELSE
            80 _US@ IF 50 _US@ 1 + _UEB-U S"  OBJ! ;" _UEB-S
            ELSE 50 _US@ _UEB-U S"  _UR-T! ;" _UEB-S THEN
        THEN THEN
        89 _US@ _UR-COMPILE-OP
    THEN ;

: _UR-GEN-NARROW  ( -- )
    S" >" 75 _US@ _UR-ENTRY COUNT S" " _UR-BUILD-NAME _UR-ADD-OP
    DUP 0< IF DROP EXIT THEN 89 _US!
    89 _US@ 1 2 0 4 _UE-SET-CNT
    UK-REF  0 89 _US@ _UE-IN!
    76 _US@ 0 89 _US@ _UE-OUT1!
    UK-N    1 89 _US@ _UE-OUT1!
    81 _US@ IF
        _UEB-RST S" : " _UEB-S 89 _US@ _UE-ENTRY COUNT _UEB-S 32 _UEB-C
        80 _US@ IF
            S" DUP OBJ-SHAPE@ IF 2DROP 0 -1 EXIT THEN " _UEB-S
            75 _US@ _UR-ENTRY 64 + @ _UEB-U S"  = IF 0 ELSE DROP 0 -1 THEN ;" _UEB-S
        ELSE
            75 _US@ _UR-ENTRY 64 + @ _UEB-U S"  _UR-NARROW ;" _UEB-S
        THEN
        89 _US@ _UR-COMPILE-OP
    THEN ;

: _U-PARSE-RECORD  ( na nu fa fu compile? -- err )
    _U-INIT 81 _US!  17 _US! 16 _US! 0 18 _US!  83 _US! 82 _US!
    83 _US@ 0= IF UERR-DECL _U-FINDING! UERR-DECL EXIT THEN
    82 _US@ 83 _US@ S" span" _U-STR= IF UERR-DECL _U-FINDING! UERR-DECL EXIT THEN
    65 _US@ 16 >= IF UERR-LIMIT _U-FINDING! -1 13 _US! UERR-LIMIT EXIT THEN
    \ Register kind refining UK-RECORD first so fields may self-reference!
    82 _US@ 83 _US@ _UK-FIND IF
        DUP 1 _US@ < IF DROP UERR-DECL _U-FINDING! UERR-DECL EXIT THEN
        DUP _UK-ENTRY 32 + @ UK-RECORD <> IF DROP UERR-DECL _U-FINDING! UERR-DECL EXIT THEN
    ELSE
        DROP 82 _US@ 83 _US@ UK-RECORD 0x10000 _UK-ADD
        DUP 0< IF DROP UERR-LIMIT EXIT THEN
    THEN 76 _US!
    65 _US@ 75 _US!  75 _US@ _UR-ENTRY 840 0 FILL
    82 _US@ 83 _US@ 75 _US@ _UR-ENTRY _U-COPY-UP31
    76 _US@ 75 _US@ _UR-ENTRY 32 + !
    75 _US@ 1 + 75 _US@ _UR-ENTRY 64 + !
    0 77 _US!  0 78 _US!  0 79 _US!
    BEGIN _UP-NEXT DUP 0<> WHILE
        2DUP _U-COLON-END? 0= IF 2DROP UERR-DECL _U-FINDING! UERR-DECL EXIT THEN
        2DUP S" holds:" _U-STR= IF 2DROP UERR-DECL _U-FINDING! UERR-DECL EXIT THEN
        1 - 85 _US! 84 _US!
        _U-PARSE-KIND DUP UERR-NONE <> IF NIP NIP _U-FINDING! 5 _US@ EXIT THEN
        DROP 43 _US! 42 _US!
        79 _US@ 16 >= IF UERR-LIMIT _U-FINDING! -1 13 _US! UERR-LIMIT EXIT THEN
        79 _US@ 75 _US@ _UR-FLD 46 _US!
        84 _US@ 85 _US@ 46 _US@ _U-COPY-UP31
        42 _US@ 46 _US@ 32 + !
        42 _US@ DUP UK-SPAN = SWAP UK-TILES = OR IF
            1 78 _US@ 8 LSHIFT OR 46 _US@ 40 + !
            2 78 _US+
        ELSE
            42 _US@ _UK-ROOT DUP UK-TAGGED = OVER UK-FLAG = OR SWAP UK-CHAR = OR IF
                77 _US@ 8 LSHIFT 43 _US@ 16 LSHIFT OR 46 _US@ 40 + !
                1 77 _US+
            ELSE
                1 78 _US@ 8 LSHIFT OR 43 _US@ 16 LSHIFT OR 46 _US@ 40 + !
                1 78 _US+
            THEN
        THEN
        1 79 _US+
    REPEAT 2DROP
    77 _US@ 75 _US@ _UR-ENTRY 40 + !
    78 _US@ 75 _US@ _UR-ENTRY 48 + !
    79 _US@ 75 _US@ _UR-ENTRY 56 + !
    1 65 _US+
    \ Use live chiplet.f + LM-1 OBJ-SHAPE when compiling and OBJ-READY? is true
    81 _US@ 0<> _U-CHIP-READY? AND 80 _US!
    80 _US@ IF
        _UR-REG-SHAPE NIP 0= IF UERR-DECL EXIT THEN
    THEN
    _UR-GEN-MAKE
    79 _US@ 0 ?DO I _UR-GEN-FIELD LOOP
    _UR-GEN-NARROW
    UERR-NONE ;

: RECORD  ( "name" -- )
    _U-INIT
    BL WORD COUNT DUP 0= IF 2DROP UERR-DECL _U-FINDING! EXIT THEN
    31 MIN 48 _US!  _UA-LINE _UB 48 _US@ MOVE
    10 WORD COUNT 49 _US! 47 _US!  0
    BEGIN DUP 49 _US@ < WHILE
        47 _US@ OVER + C@ [CHAR] ( = IF
            47 _US@ 49 _US@ ROT _U-SCAN-PAREN
            0= IF 2DROP DROP UERR-DECL _U-FINDING! EXIT THEN
            DROP _UA-LINE _UB 48 _US@ 2SWAP -1 _U-PARSE-RECORD DROP EXIT
        THEN
        1 +
    REPEAT DROP UERR-DECL _U-FINDING! ;

\ =====================================================================
\  9. Abstract Interpreter State, Managed-Data Rules 1-8, & Primitives
\ =====================================================================

: _USN-CUR   ( -- a )       _UA-CUR _UB ;
: _USN-CTL   ( i -- a )     128 _US@ + _U-SNAP-SZ * _UA-CTL _UB + ;
: _USN-EX    ( i -- a )     129 _US@ + _U-SNAP-SZ * _UA-EX _UB + ;
: _USN-DEP   ( sn -- d )    DUP @ SWAP 8 + @ - ;
: _USN-IT    ( i sn -- a )  48 + SWAP 24 * + ;
: _USN-RIT   ( i sn -- a )  1200 + SWAP 24 * + ;
: _UT-BUF    ( i -- a )     24 * _UA-VTMP _UB + ;
: _UV-ST     ( m id sp b -- )  >R R@ 16 + ! R@ 8 + ! R> ! ;
: _UV-LD     ( b -- m id sp )  >R R@ @ R@ 8 + @ R> 16 + @ ;
: _U-NID     ( -- id )      7 _US@ DUP 1 + 7 _US! ;
: _U-NSP     ( -- s )       8 _US@ DUP 1 + 8 _US! ;
: _U-IN-K    ( idx -- a )   69 _US@ 8 * + CELLS _UA-INK _UB + ;

: _U-WIN@    ( -- n )       _USN-CUR 24 + @ ;
: _U-WIN!    ( n -- )       _USN-CUR 24 + ! ;
: _U-EP@     ( -- ep )      _USN-CUR 32 + @ ;
: _U-EP!     ( ep -- )      _USN-CUR 32 + ! ;
: _U-SFL@    ( -- f )       _USN-CUR 40 + @ ;
: _U-SFL!    ( f -- )       _USN-CUR 40 + ! ;
: _U-EFF-WIN? ( -- f )      _U-WIN@ 0> _U-SFL@ 1 AND 0<> OR ;
: _U-NO-LM1  ( -- )         67 _US@ UWF-LM1-OK INVERT AND 67 _US! ;
: _U-CM      ( i off -- a ) SWAP 128 _US@ + 24 * + _UA-CM _UB + ;

: _U-IS-REF-M? ( m -- f )
    DUP 0xFF AND _UK-IS-REF? SWAP 56 RSHIFT 16 AND 0<> OR ;

: _U-CHK-LIVE  ( m id -- dead? )
    SWAP _U-IS-REF-M? 0= IF DROP 0 EXIT THEN
    DUP 0< IF DROP -1 EXIT THEN
    32 RSHIFT DUP 0= IF DROP 0 EXIT THEN
    DUP _U-EP@ <> _U-EFF-WIN? 0= OR IF
        DROP UERR-REF-DEAD _U-FINDING! -1 EXIT
    THEN DROP 0 ;

\ Rewrite table at _UA-RW: 256 entries * 40 bytes (+0 start +8 end +16 kind +24 arg1 +32 arg2)
\ kind low byte: 1=mvar-get 2=mvar-set 3=win-open 4=win-close 5=wait-pre 6=wait-post
\                7=poll-loop 8=poll-pre 9=poll-post 10=w-tick; bits 15..8 = qdepth
: _U-RW-ENTRY  ( i -- a )   40 * _UA-RW _UB + ;
: _U-RW-ADD    ( start end kind arg1 arg2 -- idx )
    112 _US@ 256 >= IF DROP 2DROP 2DROP UERR-LIMIT _U-FINDING! -1 13 _US! -1 EXIT THEN
    112 _US@ DUP >R _U-RW-ENTRY 120 _US!
    120 _US@ 32 + !  120 _US@ 24 + !
    DUP 0xFF AND DUP 1 >= OVER 9 <= AND SWAP DUP 11 = SWAP 12 = OR OR IF -1 135 _US! THEN
    69 _US@ 8 LSHIFT OR 120 _US@ 16 + !
    120 _US@ 8 + !  120 _US@ !
    1 112 _US+  R> ;

: _U-SCAN-STACK-REFS  ( -- n_spill ref_mask n_refs )
    -1 120 _US!  0 121 _US!  0 122 _US!
    _USN-CUR @ 0 ?DO
        I _USN-CUR _USN-IT @ _U-IS-REF-M? IF
            120 _US@ 0< IF I 120 _US! THEN
            1 122 _US+
        THEN
    LOOP
    120 _US@ 0< IF 0 0 0 EXIT THEN
    _USN-CUR @ 120 _US@ - 123 _US!
    123 _US@ 0 ?DO
        120 _US@ I + _USN-CUR _USN-IT @ _U-IS-REF-M? IF
            121 _US@  1 I LSHIFT OR  121 _US!
        THEN
    LOOP
    123 _US@ 121 _US@ 122 _US@ ;

: _U-REFRESH-REFS  ( old-ep -- )
    120 _US!
    _USN-CUR @ 0 ?DO
        I _USN-CUR _USN-IT DUP @ _U-IS-REF-M? IF
            DUP 8 + @ DUP 0 >= IF
                DUP 32 RSHIFT DUP 0= SWAP 120 _US@ = OR IF
                    0xFFFFFFFF AND _U-EP@ 32 LSHIFT OR SWAP 8 + !
                ELSE 2DROP THEN
            ELSE 2DROP THEN
        ELSE DROP THEN
    LOOP ;

: _U-OPEN-AUTO-WIN  ( pos -- )
    DUP 3 0 0 _U-RW-ADD 113 _US!
    -1 114 _US!
    _U-WIN@ 1 + _U-WIN!
    1 104 _US+ ;

: _U-TAKE-BRACK  ( -- use_brack )
    113 _US@ DUP 0 >= IF
        _U-RW-ENTRY 24 + DUP @ 0x10000 AND 0<>
        14 _US@ 0= AND _USN-CUR 16 + @ 0= AND
        IF DROP 0x10000 ELSE DUP @ 0x10000 INVERT AND SWAP ! 0 THEN
    ELSE DROP 0 THEN ;

: _U-CLOSE-AUTO-WIN  ( pos -- )
    114 _US@ 0= IF DROP EXIT THEN
    _U-TAKE-BRACK
    OVER SWAP 4 SWAP 0 _U-RW-ADD DROP
    _U-WIN@ 0> IF _U-WIN@ 1 - _U-WIN! THEN
    0 114 _US!  -1 113 _US!
    _U-EP@ 1 + _U-EP! ;

: _U-ENTER-WIN-USE  ( -- )
    _U-EFF-WIN? IF EXIT THEN
    _U-AUTO? 118 _US@ 0= AND 117 _US@ 0= AND 69 _US@ 0= AND 96 _US@ 0<> AND IF
        115 _US@ _U-OPEN-AUTO-WIN EXIT
    THEN
    67 _US@ UWF-MAY-WAIT AND 0<> IF UERR-WAIT-IN-WIN _U-FINDING! EXIT THEN
    _U-SFL@ 6 AND 0<> IF UERR-WIN-PAIR _U-FINDING! EXIT THEN
    _U-SFL@ 1 OR _U-SFL!
    67 _US@ UWF-NEEDS-WIN OR 67 _US! ;

: _U-CHK-OUTSIDE-WIN  ( -- )
    _U-EFF-WIN? IF UERR-WIN-PAIR _U-FINDING! EXIT THEN
    _U-SFL@ 4 OR _U-SFL!
    67 _US@ UWF-OUTSIDE-WIN OR 67 _US! ;

: _U-MARK-LOOP-POLLED  ( -- )
    -1 68 _US!
    14 _US@ 0= IF EXIT THEN
    14 _US@ 1 -
    BEGIN DUP 0 >= WHILE
        DUP 0 _U-CM @ 3 = IF -1 SWAP 16 _U-CM ! EXIT THEN
        1 -
    REPEAT DROP ;

: _U-PUSH  ( m id sp -- )
    _USN-CUR @ DUP 48 >= IF DROP 2DROP DROP UERR-LIMIT _U-FINDING! -1 13 _US! EXIT THEN
    DUP 1 + _USN-CUR !  _USN-CUR _USN-IT _UV-ST ;

: _U-MAKE-INPUT  ( -- m id sp )
    _USN-CUR 8 + @ DUP 90 _US!  1 + _USN-CUR 8 + !
    12 _US@ IF
        11 _US@ _UE-NIN DUP 0<> IF
            1 - 90 _US@ - DUP 0 >= IF
                DUP >R
                11 _US@ _UE-IN@ 91 _US!
                91 _US@ 0xFF AND
                91 _US@ 8 RSHIFT 0xF AND 8 LSHIFT OR
                91 _US@ 18 RSHIFT 0xFF AND DUP 16 LSHIFT ROT OR SWAP
                91 _US@ 34 RSHIFT 0xFFFF AND SWAP 0<> IF 24 LSHIFT ELSE 40 LSHIFT THEN OR
                1 R> LSHIFT 141 _US@ AND 0<> IF _UMF-RO-IN OR THEN
                _U-NID
                OVER 0xFF AND _UK-IS-REF? IF 1 32 LSHIFT OR THEN
                91 _US@ 12 RSHIFT 0xF AND DUP 0<> IF 10000 + THEN
                EXIT
            THEN
        THEN DROP
    THEN
    UK-CELL  141 _US@ 0<> IF _UMF-RO-IN OR THEN
    _U-NID  90 _US@ 8 < IF 90 _US@ 1 + 24 LSHIFT OR THEN
    0 ;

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
    OVER 56 RSHIFT 32 AND 0<> IF
        DUP UK-LIST UROKO-REFINES? OVER UK-TAGGED = OR OVER UK-CELL = OR IF 2DROP EXIT THEN
    THEN
    SWAP 0xFF AND SWAP _UK-COMPAT DUP UERR-NONE <> IF _U-FINDING! ELSE DROP THEN ;

: _U-CHK-K-ITEM  ( m id pk -- )
    90 _US! 91 _US! 92 _US!
    92 _US@ 0xFF AND UK-CELL = 12 _US@ 0= AND IF
        91 _US@ 24 RSHIFT 0xFF AND DUP 0<> IF
            1 - DUP 8 < IF
                _U-IN-K DUP @ UK-CELL = 90 _US@ UK-CELL <> 90 _US@ UK-LIT <> AND AND IF
                    90 _US@ SWAP !
                ELSE DROP THEN
                90 _US@ _UK-IS-REF? IF _U-ENTER-WIN-USE THEN
            ELSE DROP THEN
        ELSE DROP THEN
    THEN
    92 _US@ 90 _US@ _U-CHK-K ;

: _U-CHK-SPAN  ( ab lb addr-k -- )
    >R OVER @ R> _U-CHK-K  DUP @ UK-U _U-CHK-K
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

: _U-CHK-OUT-REFS  ( snap -- )
    90 _US!
    90 _US@ @ 0 ?DO
        I 90 _US@ _USN-IT DUP @ SWAP 8 + @
        OVER _U-IS-REF-M? OVER 0 >= AND IF
            NIP 32 RSHIFT
            DUP 0<> SWAP 90 _US@ 32 + @ <> AND
            90 _US@ 24 + @ 0= 90 _US@ 40 + @ 1 AND 0= AND OR IF
                UERR-REF-DEAD _U-FINDING!
                I 90 _US@ _USN-IT 8 + DUP @ 1 63 LSHIFT OR SWAP !
            THEN
        ELSE 2DROP THEN
    LOOP ;

: _U-INBUF-HAS-REF?  ( nin -- flag )
    0 ?DO
        I 24 * _UA-INBUF _UB + @ _U-IS-REF-M? IF -1 UNLOOP EXIT THEN
    LOOP 0 ;

: _U-AUTO-WAIT-SPLIT  ( nin nout -- )
    125 _US! 124 _US!
    _U-SCAN-STACK-REFS  123 _US! 122 _US! 121 _US!
    115 _US@ DUP 5
    121 _US@ 8 LSHIFT 124 _US@ OR _U-TAKE-BRACK OR
    122 _US@ _U-RW-ADD 0< IF EXIT THEN
    _U-WIN@ 0> IF _U-WIN@ 1 - _U-WIN! THEN
    0 114 _US!  -1 113 _US!
    _U-EP@ DUP 1 + _U-EP!
    121 _US@ 0> IF
        116 _US@ DUP 6
        121 _US@ 8 LSHIFT 125 _US@ OR
        122 _US@ _U-RW-ADD DUP 113 _US! 0< IF DROP EXIT THEN
        -1 114 _US!  _U-WIN@ 1 + _U-WIN!
        1 104 _US+  123 _US@ 106 _US+
        _U-REFRESH-REFS
    ELSE DROP THEN ;

: _U-AUTO-POLL-SPLIT  ( nin nout old-ep -- )
    >R 125 _US! 124 _US!
    _U-SCAN-STACK-REFS  123 _US! 122 _US! 121 _US!
    121 _US@ 0> IF
        115 _US@ DUP 8  121 _US@ 8 LSHIFT 124 _US@ OR  122 _US@ _U-RW-ADD 0< IF R> DROP EXIT THEN
        116 _US@ DUP 9  121 _US@ 8 LSHIFT 125 _US@ OR  122 _US@ _U-RW-ADD 0< IF R> DROP EXIT THEN
        123 _US@ 106 _US+
        R> _U-REFRESH-REFS
    ELSE R> DROP THEN ;

DEFER _U-RO-CALL-DEFER  ( wid0 child-mask -- out-ro-mask )
: _U-NO-RO-CALL  ( wid0 child-mask -- out-ro-mask )  2DROP 0 ;
' _U-NO-RO-CALL IS _U-RO-CALL-DEFER

: _U-IS-MAKE-OP?  ( eff-id -- flag )
    _UE-ENTRY COUNT DUP 5 >= IF DROP 5 S" MAKE-" _U-STR= ELSE 2DROP 0 THEN ;

\ Apply Word Registry entry `eff-id` (0-based)
: _U-APPLY  ( eff-id -- )
    46 _US!
    46 _US@ _UE-FL@ 2 AND 0<> IF UERR-MISMATCH _U-FINDING! -1 13 _US! EXIT THEN
    46 _US@ _UW-WFL@ 93 _US!
    \ Propagate LM1, tile, and object placement flags (RECURSE preserves self eligibility)
    46 _US@ 11 _US@ <> IF 93 _US@ UWF-LM1-OK AND 0= IF _U-NO-LM1 THEN THEN
    93 _US@ UWF-USES-TILES AND 0<> IF 67 _US@ UWF-USES-TILES OR 67 _US! _U-NO-LM1 THEN
    93 _US@ UWF-USES-OBJ AND 0<> IF 67 _US@ UWF-USES-OBJ OR 67 _US! THEN
    46 _US@ _UE-NIN 47 _US!  46 _US@ _UE-NOUT1 48 _US!
    47 _US@ 0 ?DO _U-POP  47 _US@ 1 - I - 24 * _UA-INBUF _UB + _UV-ST LOOP
    \ Check argument liveness first so a dead ref reports UERR-REF-DEAD cleanly
    0 94 _US!
    47 _US@ 0 ?DO
        I 24 * _UA-INBUF _UB + DUP @ SWAP 8 + @ _U-CHK-LIVE IF -1 94 _US! THEN
    LOOP
    \ Window & waiting rules (Rules 1, 2, 5 + automatic split around waits)
    93 _US@ UWF-OUTSIDE-WIN UWF-MAY-WAIT OR AND 0<>
    _U-AUTO? AND 114 _US@ 0<> AND 69 _US@ 0= AND 96 _US@ 0<> AND
    47 _US@ _U-INBUF-HAS-REF? 0= AND IF
        47 _US@ 48 _US@ _U-AUTO-WAIT-SPLIT
        93 _US@ UWF-MAY-WAIT AND 0<> IF 67 _US@ UWF-MAY-WAIT OR 67 _US! _U-NO-LM1 THEN
        93 _US@ UWF-OUTSIDE-WIN AND 0<> IF 67 _US@ UWF-OUTSIDE-WIN OR 67 _US! THEN
    ELSE
        93 _US@ UWF-OUTSIDE-WIN AND 0<> IF
            _U-CHK-OUTSIDE-WIN
            93 _US@ UWF-MAY-WAIT AND 0<> IF 67 _US@ UWF-MAY-WAIT OR 67 _US! THEN
        ELSE
            93 _US@ UWF-MAY-WAIT AND 0<> IF
                67 _US@ UWF-MAY-WAIT OR 67 _US!  _U-NO-LM1
                _U-EFF-WIN? IF UERR-WAIT-IN-WIN _U-FINDING! THEN
            THEN
            93 _US@ UWF-NEEDS-WIN AND 0<> 94 _US@ 0= AND IF _U-ENTER-WIN-USE THEN
        THEN
    THEN
    93 _US@ UWF-MAY-POLL AND 0<> IF
        67 _US@ UWF-MAY-POLL OR 67 _US!
        _U-MARK-LOOP-POLLED
        _U-EP@ DUP 1 + _U-EP!
        _U-AUTO? 96 _US@ 0<> AND IF
            47 _US@ 48 _US@ ROT _U-AUTO-POLL-SPLIT
        ELSE DROP THEN
    THEN
    \ Type-check inputs & collect RO input bitmask when checking read-only task inputs
    0 142 _US!
    47 _US@ 0 ?DO
        141 _US@ 0<> IF
            I 24 * _UA-INBUF _UB + @ _UMF-RO-IN AND 0<> IF
                142 _US@ 1 I LSHIFT OR 142 _US!
            THEN
        THEN
        I 46 _US@ _UE-IN@ 49 _US!
        I 24 * _UA-INBUF _UB +
        49 _US@ 8 RSHIFT 0xF AND DUP 1 = IF
            DROP I 1 + 47 _US@ < IF DUP I 1 + 24 * _UA-INBUF _UB + 49 _US@ 0xFF AND _U-CHK-SPAN THEN DROP
        ELSE 2 = IF DROP ELSE
            DUP @ OVER 8 + @ 49 _US@ 0xFF AND _U-CHK-K-ITEM
            49 _US@ 34 RSHIFT 0xFFFF AND DUP 0<> IF
                OVER @ 40 RSHIFT 0xFFFF AND DUP 0<> IF
                    SWAP _U-EFF-EQ? 0= IF UERR-XT-EFFECT _U-FINDING! THEN
                ELSE 2DROP THEN
            ELSE DROP THEN
            DROP
        THEN THEN
    LOOP
    \ Rule 2: flag direct mutation of a read-only task input via writer words
    0 143 _US!
    141 _US@ 0<> 142 _US@ 0<> AND IF
        46 _US@ _UE-FL@ 128 AND 0<> IF
            93 _US@ UWF-RECORD-OP AND 0<> IF 47 _US@ 1 - ELSE 47 _US@ 2 - THEN
            DUP 0 >= IF 1 SWAP LSHIFT 142 _US@ AND 0<> IF UERR-TASK-RO _U-FINDING! THEN ELSE DROP THEN
        ELSE
            46 _US@ _UW-BLEN@ 0= 46 _US@ _U-IS-MAKE-OP? 0= AND IF 0xFF 143 _US! THEN
        THEN
    THEN
    \ Push outputs (tagging any ref outputs with current epoch, managed vars with bit 62)
    8 _US@ 50 _US!
    48 _US@ 0 ?DO
        I 46 _US@ _UE-OUT1@ 49 _US!
        49 _US@ 0xFF AND
        49 _US@ 8 RSHIFT 0xF AND 8 LSHIFT OR
        49 _US@ 16 RSHIFT 3 AND 12 LSHIFT OR
        49 _US@ 18 RSHIFT 0xFF AND DUP 16 LSHIFT ROT OR SWAP
        49 _US@ 34 RSHIFT 0xFFFF AND SWAP 0<> IF 24 LSHIFT ELSE 40 LSHIFT THEN OR
        46 _US@ _UE-FL@ 16 AND 0<> IF 2 56 LSHIFT OR THEN
        93 _US@ UWF-MANAGED-VAR AND 0<> IF 64 56 LSHIFT OR THEN
        143 _US@ 1 I LSHIFT AND 0<> IF
            DUP 0xFF AND DUP _UK-IS-REF? SWAP UK-TAGGED = OR IF _UMF-RO-IN OR THEN
        THEN
        _U-NID
        OVER 0xFF AND _UK-IS-REF? IF _U-EP@ 32 LSHIFT OR THEN
        49 _US@ 26 RSHIFT 0xFF AND DUP 0<> IF
            1 - 24 * _UA-INBUF _UB + 16 + @ 0xFFFFFFFF AND
        ELSE DROP 49 _US@ 12 RSHIFT 0xF AND DUP 0<> IF
            50 _US@ + DUP 8 _US@ >= IF DUP 1 + 8 _US! THEN
        THEN THEN
        _U-PUSH
    LOOP
    \ Transitive Rule 2 check into user helpers with retained bodies (after _UA-INBUF is done)
    141 _US@ 0<> 142 _US@ 0<> AND 46 _US@ _UW-BLEN@ 0> AND 46 _US@ 11 _US@ <> AND IF
        48 _US@ >R  46 _US@ 142 _US@ _U-RO-CALL-DEFER  R>  ( out-ro-mask nout1 )
        DUP 0 ?DO
            OVER 1 I LSHIFT AND 0<> IF
                _USN-CUR @ OVER - I + DUP 0 >= IF
                    _USN-CUR _USN-IT DUP @
                    DUP 0xFF AND DUP _UK-IS-REF? SWAP UK-TAGGED = OR IF
                        _UMF-RO-IN OR SWAP !
                    ELSE 2DROP THEN
                ELSE DROP THEN
            THEN
        LOOP 2DROP
    THEN ;

\ Arithmetic, memory, managed-data, and indirect-call primitives
: _U-P-ADD  ( -- )
    _U-POP 1 _UT-BUF _UV-ST  _U-POP 0 _UT-BUF _UV-ST
    0 _UT-BUF DUP @ SWAP 8 + @ _U-CHK-LIVE DROP
    1 _UT-BUF DUP @ SWAP 8 + @ _U-CHK-LIVE DROP
    0 _UT-BUF @ 0xFF AND 90 _US!  1 _UT-BUF @ 0xFF AND 91 _US!
    \ Rule 4: ref + plain number produces a ref-derived addr (readable, never writable)
    90 _US@ UK-REF UROKO-REFINES? 91 _US@ _UK-ROOT DUP UK-TAGGED <> SWAP UK-HANDLE <> AND AND IF
        UK-ADDR 16 56 LSHIFT OR  0 _UT-BUF @ _UMF-RO-IN AND OR  0 _UT-BUF 8 + @  0 _U-PUSH EXIT
    THEN
    91 _US@ UK-REF UROKO-REFINES? 90 _US@ _UK-ROOT DUP UK-TAGGED <> SWAP UK-HANDLE <> AND AND IF
        UK-ADDR 16 56 LSHIFT OR  1 _UT-BUF @ _UMF-RO-IN AND OR  1 _UT-BUF 8 + @  0 _U-PUSH EXIT
    THEN
    90 _US@ _UK-ROOT
    DUP UK-TAGGED = OVER UK-HANDLE = OR OVER UK-XT = OR OVER UK-WORD = OR SWAP UK-TASK = OR
    91 _US@ _UK-ROOT
    DUP UK-TAGGED = OVER UK-HANDLE = OR OVER UK-XT = OR OVER UK-WORD = OR SWAP UK-TASK = OR OR IF
        UERR-MANAGED-MIX _U-FINDING! UK-CELL _U-NID 0 _U-PUSH EXIT
    THEN
    90 _US@ UK-ADDR UROKO-REFINES? IF
        UK-ADDR
        0 _UT-BUF @ 56 RSHIFT 16 AND 0<> IF 16 56 LSHIFT OR THEN
        0 _UT-BUF @ _UMF-RO-IN AND OR
        1 _UT-BUF @ 16 RSHIFT 0xFF AND DUP 0<> IF
            16 LSHIFT OR  1 _UT-BUF @ 24 RSHIFT 0xFFFF AND 24 LSHIFT OR
        ELSE DROP 0 _UT-BUF @ 56 RSHIFT 2 AND 0<> IF
            0 _UT-BUF @ 0xFFFFFF 16 LSHIFT AND OR  2 56 LSHIFT OR
        THEN THEN
        0 _UT-BUF @ 56 RSHIFT 16 AND 0<> IF 0 _UT-BUF 8 + @ ELSE _U-NID THEN
        0 _UT-BUF 16 + @ _U-PUSH EXIT
    THEN
    91 _US@ UK-ADDR UROKO-REFINES? IF
        UK-ADDR
        1 _UT-BUF @ 56 RSHIFT 16 AND 0<> IF 16 56 LSHIFT OR THEN
        1 _UT-BUF @ _UMF-RO-IN AND OR
        0 _UT-BUF @ 16 RSHIFT 0xFF AND DUP 0<> IF
            16 LSHIFT OR  0 _UT-BUF @ 24 RSHIFT 0xFFFF AND 24 LSHIFT OR
        ELSE DROP 1 _UT-BUF @ 56 RSHIFT 2 AND 0<> IF
            1 _UT-BUF @ 0xFFFFFF 16 LSHIFT AND OR  2 56 LSHIFT OR
        THEN THEN
        1 _UT-BUF @ 56 RSHIFT 16 AND 0<> IF 1 _UT-BUF 8 + @ ELSE _U-NID THEN
        1 _UT-BUF 16 + @ _U-PUSH EXIT
    THEN
    0 _UT-BUF DUP @ SWAP 8 + @ UK-N _U-CHK-K-ITEM
    1 _UT-BUF DUP @ SWAP 8 + @ UK-N _U-CHK-K-ITEM
    UK-N _U-NID 0 _U-PUSH ;

: _U-P-SUB  ( -- )
    _U-POP 1 _UT-BUF _UV-ST  _U-POP 0 _UT-BUF _UV-ST
    0 _UT-BUF DUP @ SWAP 8 + @ _U-CHK-LIVE DROP
    1 _UT-BUF DUP @ SWAP 8 + @ _U-CHK-LIVE DROP
    0 _UT-BUF @ 0xFF AND UK-REF UROKO-REFINES? IF
        1 _UT-BUF DUP @ SWAP 8 + @ UK-N _U-CHK-K-ITEM
        UK-ADDR 16 56 LSHIFT OR  0 _UT-BUF @ _UMF-RO-IN AND OR  0 _UT-BUF 8 + @ 0 _U-PUSH EXIT
    THEN
    0 _UT-BUF @ 0xFF AND UK-ADDR UROKO-REFINES?
    1 _UT-BUF @ 0xFF AND UK-ADDR UROKO-REFINES? AND IF UK-N _U-NID 0 _U-PUSH EXIT THEN
    0 _UT-BUF @ 0xFF AND UK-ADDR UROKO-REFINES? IF
        1 _UT-BUF DUP @ SWAP 8 + @ UK-N _U-CHK-K-ITEM
        UK-ADDR 0 _UT-BUF @ 56 RSHIFT 16 AND 0<> IF 16 56 LSHIFT OR THEN
        0 _UT-BUF @ _UMF-RO-IN AND OR
        0 _UT-BUF @ 56 RSHIFT 16 AND 0<> IF 0 _UT-BUF 8 + @ ELSE _U-NID THEN
        0 _UT-BUF 16 + @ _U-PUSH EXIT
    THEN
    0 _UT-BUF DUP @ SWAP 8 + @ UK-N _U-CHK-K-ITEM
    1 _UT-BUF DUP @ SWAP 8 + @ UK-N _U-CHK-K-ITEM
    UK-N _U-NID 0 _U-PUSH ;

: _U-P-STEP1  ( -- )
    _U-POP 0 _UT-BUF _UV-ST
    0 _UT-BUF DUP @ SWAP 8 + @ _U-CHK-LIVE DROP
    0 _UT-BUF @ 0xFF AND UK-REF UROKO-REFINES? IF
        UK-ADDR 16 56 LSHIFT OR  0 _UT-BUF @ _UMF-RO-IN AND OR  0 _UT-BUF 8 + @ 0 _U-PUSH EXIT
    THEN
    0 _UT-BUF @ 0xFF AND UK-ADDR UROKO-REFINES? IF
        UK-ADDR 0 _UT-BUF @ 56 RSHIFT 16 AND 0<> IF 16 56 LSHIFT OR THEN
        0 _UT-BUF @ _UMF-RO-IN AND OR
        0 _UT-BUF @ 56 RSHIFT 16 AND 0<> IF 0 _UT-BUF 8 + @ ELSE _U-NID THEN
        0 _UT-BUF 16 + @ _U-PUSH EXIT
    THEN
    0 _UT-BUF DUP @ SWAP 8 + @ UK-N _U-CHK-K-ITEM
    UK-N _U-NID 0 _U-PUSH ;

: _U-P-MIN  ( -- )
    _U-POP 1 _UT-BUF _UV-ST  _U-POP 0 _UT-BUF _UV-ST
    0 _UT-BUF DUP @ SWAP 8 + @ UK-N _U-CHK-K-ITEM
    1 _UT-BUF DUP @ SWAP 8 + @ UK-N _U-CHK-K-ITEM
    UK-U _U-NID
    0 _UT-BUF 16 + @ 0xFFFFFFFF AND
    1 _UT-BUF 16 + @ 0xFFFFFFFF AND 32 LSHIFT OR  _U-PUSH ;

: _U-P-FETCH  ( ret-k -- )
    _U-NO-LM1
    _U-POP 0 _UT-BUF _UV-ST
    0 _UT-BUF DUP @ SWAP 8 + @ _U-CHK-LIVE DROP
    0 _UT-BUF @ 56 RSHIFT 64 AND 0<> _U-AUTO? AND 96 _US@ 0<> AND IF
        DROP _U-ENTER-WIN-USE
        67 _US@ UWF-USES-OBJ OR 67 _US!
        115 _US@ 116 _US@ 1 0 0 _U-RW-ADD DROP
        0 _UT-BUF @ 16 RSHIFT 0xFF AND
        0 _UT-BUF @ 24 RSHIFT 0xFFFF AND 40 LSHIFT OR
        _U-NID _U-EP@ 32 LSHIFT OR 0 _U-PUSH EXIT
    THEN
    0 _UT-BUF @ 0xFF AND
    DUP _UK-ROOT UK-HANDLE = IF 2DROP UERR-HANDLE _U-FINDING! UK-CELL _U-NID 0 _U-PUSH EXIT THEN
    UK-ADDR _UK-COMPAT DUP UERR-NONE <> IF _U-FINDING! DROP UK-CELL _U-NID 0 _U-PUSH EXIT THEN DROP
    0 _UT-BUF @ 16 RSHIFT 0xFF AND DUP 0<> IF
        NIP  0 _UT-BUF @ 24 RSHIFT 0xFFFF AND 40 LSHIFT OR  _U-NID 0 _U-PUSH EXIT
    THEN DROP _U-NID 0 _U-PUSH ;

: _U-P-2FETCH  ( -- )
    _U-NO-LM1
    _U-POP 0 _UT-BUF _UV-ST
    0 _UT-BUF DUP @ SWAP 8 + @ _U-CHK-LIVE DROP
    0 _UT-BUF @ 0xFF AND
    DUP _UK-ROOT UK-HANDLE = IF DROP UERR-HANDLE _U-FINDING! ELSE
        UK-ADDR _UK-COMPAT DUP UERR-NONE <> IF _U-FINDING! ELSE DROP THEN
    THEN
    UK-CELL _U-NID 0 _U-PUSH  UK-CELL _U-NID 0 _U-PUSH ;

: _U-P-STORE  ( -- )
    _U-NO-LM1
    _U-POP 1 _UT-BUF _UV-ST  _U-POP 0 _UT-BUF _UV-ST
    1 _UT-BUF @ 56 RSHIFT 64 AND 0<> _U-AUTO? AND 96 _US@ 0<> AND IF
        0 _UT-BUF DUP @ SWAP 8 + @ _U-CHK-LIVE 0= IF _U-ENTER-WIN-USE THEN
        67 _US@ UWF-USES-OBJ OR 67 _US!
        0 _UT-BUF @  1 _UT-BUF @ 16 RSHIFT 0xFF AND  _U-CHK-K
        115 _US@ 116 _US@ 2 0 0 _U-RW-ADD DROP
        1 106 _US+ EXIT
    THEN
    141 _US@ 0<> 1 _UT-BUF @ _UMF-RO-IN AND 0<> AND IF UERR-TASK-RO _U-FINDING! EXIT THEN
    1 _UT-BUF @ 0xFF AND
    DUP _UK-ROOT UK-HANDLE = IF DROP UERR-HANDLE _U-FINDING! EXIT THEN
    1 _UT-BUF @ _U-IS-REF-M? IF DROP UERR-WRITE-REF _U-FINDING! EXIT THEN
    UK-ADDR _UK-COMPAT DUP UERR-NONE <> IF _U-FINDING! EXIT THEN DROP
    0 _UT-BUF @ _U-IS-REF-M? IF UERR-STORE-REF _U-FINDING! EXIT THEN
    1 _UT-BUF @ 16 RSHIFT 0xFF AND DUP 0<> IF
        0 _UT-BUF @ SWAP _U-CHK-K
        1 _UT-BUF @ 24 RSHIFT 0xFFFF AND DUP 0<> IF
            0 _UT-BUF @ 40 RSHIFT 0xFFFF AND DUP 0<> IF
                SWAP _U-EFF-EQ? 0= IF UERR-XT-EFFECT _U-FINDING! THEN
            ELSE 2DROP UERR-XT-EFFECT _U-FINDING! THEN
        ELSE DROP THEN
    ELSE DROP THEN ;

: _U-P-2STORE  ( -- )
    _U-NO-LM1
    _U-POP 2 _UT-BUF _UV-ST  _U-POP 1 _UT-BUF _UV-ST  _U-POP 0 _UT-BUF _UV-ST
    141 _US@ 0<> 2 _UT-BUF @ _UMF-RO-IN AND 0<> AND IF UERR-TASK-RO _U-FINDING! EXIT THEN
    2 _UT-BUF @ 0xFF AND
    DUP _UK-ROOT UK-HANDLE = IF DROP UERR-HANDLE _U-FINDING! EXIT THEN
    2 _UT-BUF @ _U-IS-REF-M? IF DROP UERR-WRITE-REF _U-FINDING! EXIT THEN
    UK-ADDR _UK-COMPAT DUP UERR-NONE <> IF _U-FINDING! EXIT THEN DROP
    0 _UT-BUF @ _U-IS-REF-M? 1 _UT-BUF @ _U-IS-REF-M? OR IF UERR-STORE-REF _U-FINDING! THEN ;

: _U-P-COMMA  ( -- )
    _U-NO-LM1  _U-POP 0 _UT-BUF _UV-ST
    0 _UT-BUF @ _U-IS-REF-M? IF UERR-STORE-REF _U-FINDING! THEN ;

: _U-P-MOVE  ( -- )
    _U-NO-LM1
    _U-POP 2 _UT-BUF _UV-ST  _U-POP 1 _UT-BUF _UV-ST  _U-POP 0 _UT-BUF _UV-ST
    0 _UT-BUF DUP @ SWAP 8 + @ _U-CHK-LIVE DROP
    0 _UT-BUF @ 0xFF AND DUP _UK-ROOT UK-HANDLE = IF DROP UERR-HANDLE _U-FINDING! ELSE
        UK-ADDR _UK-COMPAT DUP UERR-NONE <> IF _U-FINDING! ELSE DROP THEN
    THEN
    141 _US@ 0<> 1 _UT-BUF @ _UMF-RO-IN AND 0<> AND IF UERR-TASK-RO _U-FINDING! EXIT THEN
    1 _UT-BUF @ 0xFF AND DUP _UK-ROOT UK-HANDLE = IF DROP UERR-HANDLE _U-FINDING! EXIT THEN
    1 _UT-BUF @ _U-IS-REF-M? IF DROP UERR-WRITE-REF _U-FINDING! EXIT THEN
    UK-ADDR _UK-COMPAT DUP UERR-NONE <> IF _U-FINDING! EXIT THEN DROP
    2 _UT-BUF @ UK-U _U-CHK-K ;

: _U-P-FILL  ( -- )
    _U-NO-LM1
    _U-POP 2 _UT-BUF _UV-ST  _U-POP 1 _UT-BUF _UV-ST  _U-POP 0 _UT-BUF _UV-ST
    141 _US@ 0<> 0 _UT-BUF @ _UMF-RO-IN AND 0<> AND IF UERR-TASK-RO _U-FINDING! EXIT THEN
    0 _UT-BUF @ 0xFF AND DUP _UK-ROOT UK-HANDLE = IF DROP UERR-HANDLE _U-FINDING! EXIT THEN
    0 _UT-BUF @ _U-IS-REF-M? IF DROP UERR-WRITE-REF _U-FINDING! EXIT THEN
    UK-ADDR _UK-COMPAT DUP UERR-NONE <> IF _U-FINDING! EXIT THEN DROP
    1 _UT-BUF @ UK-U _U-CHK-K  2 _UT-BUF @ UK-CHAR _U-CHK-K ;

: _U-P-ERASE  ( -- )
    _U-NO-LM1
    _U-POP 1 _UT-BUF _UV-ST  _U-POP 0 _UT-BUF _UV-ST
    141 _US@ 0<> 0 _UT-BUF @ _UMF-RO-IN AND 0<> AND IF UERR-TASK-RO _U-FINDING! EXIT THEN
    0 _UT-BUF @ 0xFF AND DUP _UK-ROOT UK-HANDLE = IF DROP UERR-HANDLE _U-FINDING! EXIT THEN
    0 _UT-BUF @ _U-IS-REF-M? IF DROP UERR-WRITE-REF _U-FINDING! EXIT THEN
    UK-ADDR _UK-COMPAT DUP UERR-NONE <> IF _U-FINDING! EXIT THEN DROP
    1 _UT-BUF @ UK-U _U-CHK-K ;

: _U-P-OBJ-OPEN  ( -- )
    _U-NO-LM1  -1 117 _US!
    _U-WIN@ 1 + _U-WIN!
    _U-SFL@ 2 OR _U-SFL!
    UK-N _U-NID 0 _U-PUSH ;

: _U-P-OBJ-CLOSE  ( -- )
    _U-NO-LM1  -1 117 _US!
    _U-WIN@ 0= IF UERR-WIN-PAIR _U-FINDING! EXIT THEN
    _U-WIN@ 1 - DUP _U-WIN!
    0= _U-SFL@ 1 AND 0= AND IF _U-EP@ 1 + _U-EP! THEN ;

: _U-P-OBJ-POLL  ( -- )
    _U-NO-LM1
    _U-ENTER-WIN-USE
    67 _US@ UWF-MAY-POLL OR 67 _US!
    _U-MARK-LOOP-POLLED
    UK-FLAG 8 56 LSHIFT OR _U-NID 0 _U-PUSH ;

\ Rule 8: covariant OBJ-GET ( handle( k ) -- r: k  ior: n )
: _U-P-OBJ-GET  ( -- )
    _U-NO-LM1
    _U-ENTER-WIN-USE
    67 _US@ UWF-USES-OBJ OR 67 _US!
    _U-POP 0 _UT-BUF _UV-ST
    0 _UT-BUF DUP @ SWAP 8 + @ UK-HANDLE _U-CHK-K-ITEM
    0 _UT-BUF @ 0xFF AND _UK-ENTRY 40 + @
    DUP 0xFF AND 2 = IF 8 RSHIFT 0xFF AND ELSE DROP UK-REF THEN
    0 _UT-BUF @ _UMF-RO-IN AND OR
    _U-NID _U-EP@ 32 LSHIFT OR 0 _U-PUSH
    UK-N _U-NID 0 _U-PUSH ;

\ Covariant OBJ-HANDLE ( t: tagged id: u gen: u -- h: handle(k) ior: n )
: _U-P-OBJ-HANDLE  ( -- )
    _U-NO-LM1
    67 _US@ UWF-USES-OBJ OR 67 _US!
    _U-POP 2 _UT-BUF _UV-ST  _U-POP 1 _UT-BUF _UV-ST  _U-POP 0 _UT-BUF _UV-ST
    0 _UT-BUF DUP @ SWAP 8 + @ _U-CHK-LIVE 0= IF _U-ENTER-WIN-USE THEN
    0 _UT-BUF DUP @ SWAP 8 + @ UK-TAGGED _U-CHK-K-ITEM
    1 _UT-BUF DUP @ SWAP 8 + @ UK-U _U-CHK-K-ITEM
    2 _UT-BUF DUP @ SWAP 8 + @ UK-U _U-CHK-K-ITEM
    0 _UT-BUF @ 0xFF AND DUP _UK-IS-REF? IF
        _UK-MAKE-HANDLE DROP
    ELSE DROP UK-HANDLE THEN
    _U-NID 0 _U-PUSH
    UK-N _U-NID 0 _U-PUSH ;

\ Polymorphic empty list & covariant cons/car/cdr (LM1-eligible)
: _U-P-OBJ-NIL  ( -- )
    UK-LIST 32 56 LSHIFT OR _U-NID 0 _U-PUSH ;

: _U-P-OBJ-CONS  ( -- )
    67 _US@ UWF-USES-OBJ OR 67 _US!
    _U-POP 1 _UT-BUF _UV-ST  _U-POP 0 _UT-BUF _UV-ST
    0 _UT-BUF DUP @ SWAP 8 + @ _U-CHK-LIVE
    1 _UT-BUF DUP @ SWAP 8 + @ _U-CHK-LIVE OR 0= IF _U-ENTER-WIN-USE THEN
    0 _UT-BUF DUP @ SWAP 8 + @ UK-TAGGED _U-CHK-K-ITEM
    1 _UT-BUF DUP @ SWAP 8 + @ UK-TAGGED _U-CHK-K-ITEM
    0 _UT-BUF @ 0xFF AND 90 _US!  1 _UT-BUF @ 0xFF AND 91 _US!
    91 _US@ _UK-ENTRY 40 + @ DUP 0xFF AND 1 = IF
        8 RSHIFT 0xFF AND 92 _US!
        90 _US@ 92 _US@ UROKO-REFINES? IF 91 _US@
        ELSE 92 _US@ 90 _US@ UROKO-REFINES? IF 90 _US@ _UK-MAKE-LIST DROP
        ELSE UK-LIST THEN THEN
    ELSE
        DROP 91 _US@ UK-LIST = IF
            90 _US@ _UK-ROOT DUP UK-TAGGED = OVER UK-FLAG = OR SWAP UK-CHAR = OR IF
                90 _US@ _UK-MAKE-LIST DROP
            ELSE UK-LIST THEN
        ELSE UK-LIST THEN
    THEN
    _U-NID _U-EP@ 32 LSHIFT OR 0 _U-PUSH
    UK-N _U-NID 0 _U-PUSH ;

: _U-CHK-LIST-OR-REF  ( m id -- k )
    OVER 0xFF AND 90 _US!
    90 _US@ UK-LIST UROKO-REFINES? IF 2DROP 90 _US@ EXIT THEN
    UK-REF _U-CHK-K-ITEM  90 _US@ ;

: _U-P-OBJ-CAR  ( -- )
    67 _US@ UWF-USES-OBJ OR 67 _US!
    _U-POP 0 _UT-BUF _UV-ST
    0 _UT-BUF DUP @ SWAP 8 + @ _U-CHK-LIVE 0= IF _U-ENTER-WIN-USE THEN
    0 _UT-BUF DUP @ SWAP 8 + @ _U-CHK-LIST-OR-REF
    _UK-ENTRY 40 + @ DUP 0xFF AND 1 = IF 8 RSHIFT 0xFF AND ELSE DROP UK-TAGGED THEN
    0 _UT-BUF @ _UMF-RO-IN AND OR
    _U-NID OVER 0xFF AND _UK-IS-REF? IF _U-EP@ 32 LSHIFT OR THEN 0 _U-PUSH
    UK-N _U-NID 0 _U-PUSH ;

: _U-P-OBJ-CDR  ( -- )
    67 _US@ UWF-USES-OBJ OR 67 _US!
    _U-POP 0 _UT-BUF _UV-ST
    0 _UT-BUF DUP @ SWAP 8 + @ _U-CHK-LIVE 0= IF _U-ENTER-WIN-USE THEN
    0 _UT-BUF DUP @ SWAP 8 + @ _U-CHK-LIST-OR-REF
    DUP UK-LIST UROKO-REFINES? 0= IF DROP UK-TAGGED THEN
    0 _UT-BUF @ _UMF-RO-IN AND OR
    _U-NID OVER 0xFF AND _UK-IS-REF? IF _U-EP@ 32 LSHIFT OR THEN 0 _U-PUSH
    UK-N _U-NID 0 _U-PUSH ;

: _U-P-EXEC  ( -- )
    _U-POP 0 _UT-BUF _UV-ST
    0 _UT-BUF @ 0xFF AND UK-XT _UK-COMPAT DUP UERR-NONE <> IF _U-FINDING! -1 13 _US! EXIT THEN DROP
    0 _UT-BUF @ 40 RSHIFT 0xFFFF AND DUP 0= IF
        DROP _U-EFF-WIN? IF UERR-UNBOUNDED-WIN ELSE UERR-XT-UNKNOWN THEN
        _U-FINDING! -1 13 _US! EXIT
    THEN
    1 - _U-APPLY ;

: _U-P-CALL  ( -- )
    _U-POP 0 _UT-BUF _UV-ST
    0 _UT-BUF @ 0xFF AND UK-WORD _UK-COMPAT DUP UERR-NONE <> IF _U-FINDING! -1 13 _US! EXIT THEN DROP
    0 _UT-BUF @ 40 RSHIFT 0xFFFF AND DUP 0= IF
        DROP _U-EFF-WIN? IF UERR-UNBOUNDED-WIN ELSE UERR-XT-UNKNOWN THEN
        _U-FINDING! -1 13 _US! EXIT
    THEN
    1 - _U-APPLY ;

\ =====================================================================
\  10. Control Flow, Return-Stack (incl. UERR-R-IN-DO), & Snapshot Join
\ =====================================================================

: _U-CTL-PUSH  ( kind depth -- )
    128 _US@ 14 _US@ + 16 >= IF 2DROP UERR-LIMIT _U-FINDING! -1 13 _US! EXIT THEN
    14 _US@ DUP >R  8 _U-CM !  R@ 0 _U-CM !  0 R@ 16 _U-CM !
    _USN-CUR R@ _USN-CTL _U-SNAP-SZ MOVE  R> 1 + 14 _US! ;

: _U-EX-PUSH  ( -- )
    129 _US@ 15 _US@ + 12 >= IF UERR-LIMIT _U-FINDING! -1 13 _US! EXIT THEN
    _USN-CUR 15 _US@ _USN-EX _U-SNAP-SZ MOVE  1 15 _US+ ;

\ Join snapshot `snap` into `cur_snap` with exact window-depth & epoch lattice
: _U-JOIN-ITEMS  ( snap new-ep cnt is-r -- )
    95 _US! 94 _US! 93 _US! 92 _US!
    94 _US@ 0 ?DO
        95 _US@ IF I 92 _US@ _USN-RIT ELSE I 92 _US@ _USN-IT THEN 90 _US!
        95 _US@ IF I _USN-CUR _USN-RIT ELSE I _USN-CUR _USN-IT THEN 91 _US!
        95 _US@ 0= IF
            90 _US@ @ 0xFF AND 91 _US@ @ 0xFF AND _UK-JOIN
            91 _US@ @ 0xFF INVERT AND OR
            90 _US@ @ 16 56 LSHIFT _UMF-RO-IN OR AND OR  91 _US@ !
        THEN
        90 _US@ @ _U-IS-REF-M? 91 _US@ @ _U-IS-REF-M? OR IF
            90 _US@ 8 + @ 32 RSHIFT DUP 0= SWAP 92 _US@ 32 + @ = OR
            91 _US@ 8 + @ 32 RSHIFT DUP 0= SWAP _U-EP@ = OR AND IF
                91 _US@ 8 + @ 0xFFFFFFFF AND 93 _US@ 32 LSHIFT OR 91 _US@ 8 + !
            ELSE
                91 _US@ 8 + @ 0xFFFFFFFF AND 0x7FFFFFFF 32 LSHIFT OR 91 _US@ 8 + !
            THEN
        THEN
    LOOP ;

: _U-JOIN  ( snap -- )
    98 _US!
    98 _US@ _USN-DEP _USN-CUR _USN-DEP <> IF UERR-BRANCH _U-FINDING! -1 13 _US! EXIT THEN
    98 _US@ 16 + @ _USN-CUR 16 + @ <> IF UERR-RSTACK _U-FINDING! -1 13 _US! EXIT THEN
    98 _US@ 24 + @ _U-WIN@ <> IF UERR-WIN-PAIR _U-FINDING! -1 13 _US! EXIT THEN
    98 _US@ 40 + @ _U-SFL@ OR _U-SFL!
    98 _US@ 32 + @ _U-EP@ MAX 99 _US!
    98 _US@ 99 _US@ 98 _US@ @ _USN-CUR @ MIN 0 _U-JOIN-ITEMS
    98 _US@ 99 _US@ _USN-CUR 16 + @ -1 _U-JOIN-ITEMS
    99 _US@ _U-EP! ;

: _U-CHK-LOOP-POLL  ( ctl-idx ntop -- )
    124 _US!
    141 _US@ 0<> IF DROP EXIT THEN
    _U-EFF-WIN? IF
        DUP 16 _U-CM @ 0= IF
            _U-AUTO? 96 _US@ 0<> AND IF
                -1 SWAP 16 _U-CM !
                _U-SCAN-STACK-REFS  123 _US! 122 _US! 121 _US!
                115 _US@ DUP 7  121 _US@ 8 LSHIFT 124 _US@ OR  122 _US@ _U-RW-ADD DROP
                1 105 _US+  123 _US@ 106 _US+
                67 _US@ UWF-MAY-POLL OR 67 _US!
                -1 68 _US!
                _U-EP@ DUP 1 + _U-EP!  _U-REFRESH-REFS
            ELSE DROP UERR-UNBOUNDED-WIN _U-FINDING! THEN
        ELSE DROP THEN
    ELSE DROP THEN ;

: _U-SYNC-BRANCH-WIN  ( ctl-idx -- )
    _U-AUTO? 0= 117 _US@ 0<> OR 118 _US@ 0<> OR 69 _US@ 0<> OR 96 _US@ 0= OR IF DROP EXIT THEN
    _USN-CTL 24 + @
    DUP 0= _U-WIN@ 1 = AND 114 _US@ 0<> AND IF
        DROP 115 _US@ _U-CLOSE-AUTO-WIN EXIT
    THEN
    1 = _U-WIN@ 0= AND IF
        115 _US@ DUP 3 0 0 _U-RW-ADD 113 _US!
        -1 114 _US!  1 _U-WIN!  1 104 _US+
    THEN ;

: _U-CTL-OP  ( idx -- )
    CASE
        0 OF                                                                      \ IF
            _U-POP 0 _UT-BUF _UV-ST
            1 _USN-CUR _USN-DEP _U-CTL-PUSH
            0 14 _US@ 1 - 16 _U-CM !
            0 _UT-BUF @ 56 RSHIFT 8 AND 0<> IF _U-EP@ 1 + _U-EP! THEN
        ENDOF
        1 OF                                                                      \ ELSE
            14 _US@ 0= IF UERR-BRANCH _U-FINDING! -1 13 _US! EXIT THEN
            14 _US@ 1 - DUP 0 _U-CM @ 1 <> IF DROP UERR-BRANCH _U-FINDING! -1 13 _US! EXIT THEN
            60 _US@ 0= IF DUP _U-SYNC-BRANCH-WIN THEN
            >R
            60 _US@ R@ 16 _U-CM !  0 60 _US!
            _USN-CUR _UA-SWAP _UB _U-SNAP-SZ MOVE
            R@ _USN-CTL _USN-CUR _U-SNAP-SZ MOVE
            _UA-SWAP _UB R@ _USN-CTL _U-SNAP-SZ MOVE  2 R> 0 _U-CM !
            _U-AUTO? 117 _US@ 0= AND 118 _US@ 0= AND 69 _US@ 0= AND IF
                _U-WIN@ 0> 114 _US!
            THEN
        ENDOF
        2 OF                                                                      \ THEN
            14 _US@ 0= IF UERR-BRANCH _U-FINDING! -1 13 _US! EXIT THEN
            14 _US@ 1 - DUP 14 _US!
            DUP 0 _U-CM @ DUP 1 = SWAP 2 = OR 0= IF DROP UERR-BRANCH _U-FINDING! -1 13 _US! EXIT THEN
            DUP 16 _U-CM @
            60 _US@ IF
                IF DROP ELSE
                    _USN-CTL _USN-CUR _U-SNAP-SZ MOVE  0 60 _US!
                    _U-AUTO? 117 _US@ 0= AND 118 _US@ 0= AND 69 _US@ 0= AND IF
                        _U-WIN@ 0> 114 _US!
                    THEN
                THEN
            ELSE
                IF DROP ELSE
                    DUP _U-SYNC-BRANCH-WIN
                    _USN-CTL _U-JOIN
                THEN
            THEN
        ENDOF
        3 OF 3 _USN-CUR _USN-DEP _U-CTL-PUSH ENDOF                                \ BEGIN
        4 OF                                                                      \ WHILE
            _U-POP 0 _UT-BUF _UV-ST
            4 _USN-CUR _USN-DEP _U-CTL-PUSH
            0 _UT-BUF @ 56 RSHIFT 8 AND 0<> IF _U-EP@ 1 + _U-EP! THEN
        ENDOF
        5 OF                                                                      \ UNTIL
            _U-POP 0 _UT-BUF _UV-ST
            14 _US@ 0= IF UERR-LOOP-DEPTH _U-FINDING! -1 13 _US! EXIT THEN
            14 _US@ 1 - DUP 14 _US!
            DUP 0 _U-CM @ 3 <> IF DROP UERR-LOOP-DEPTH _U-FINDING! -1 13 _US! EXIT THEN
            DUP 1 _U-CHK-LOOP-POLL
            DUP _U-SYNC-BRANCH-WIN
            DUP _USN-CTL 24 + @ _U-WIN@ <> IF DROP UERR-WIN-PAIR _U-FINDING! -1 13 _US! EXIT THEN
            8 _U-CM @ _USN-CUR _USN-DEP <> IF UERR-LOOP-DEPTH _U-FINDING! -1 13 _US! THEN
        ENDOF
        6 OF                                                                      \ AGAIN
            14 _US@ 0= IF UERR-LOOP-DEPTH _U-FINDING! -1 13 _US! EXIT THEN
            14 _US@ 1 - DUP 14 _US!
            DUP 0 _U-CM @ 3 <> IF DROP UERR-LOOP-DEPTH _U-FINDING! -1 13 _US! EXIT THEN
            DUP 0 _U-CHK-LOOP-POLL
            DUP _U-SYNC-BRANCH-WIN
            DUP _USN-CTL 24 + @ _U-WIN@ <> IF DROP UERR-WIN-PAIR _U-FINDING! -1 13 _US! EXIT THEN
            8 _U-CM @ _USN-CUR _USN-DEP <> IF UERR-LOOP-DEPTH _U-FINDING! -1 13 _US! THEN
        ENDOF
        7 OF                                                                      \ REPEAT
            14 _US@ 2 < IF UERR-LOOP-DEPTH _U-FINDING! -1 13 _US! EXIT THEN
            14 _US@ 1 - DUP 14 _US! DUP 0 _U-CM @ 4 <> IF DROP UERR-LOOP-DEPTH _U-FINDING! -1 13 _US! EXIT THEN >R
            14 _US@ 1 - DUP 14 _US! DUP 0 _U-CM @ 3 <> IF DROP R> DROP UERR-LOOP-DEPTH _U-FINDING! -1 13 _US! EXIT THEN
            DUP 0 _U-CHK-LOOP-POLL
            DUP _U-SYNC-BRANCH-WIN
            DUP _USN-CTL 24 + @ _U-WIN@ <> IF DROP R> DROP UERR-WIN-PAIR _U-FINDING! -1 13 _US! EXIT THEN
            8 _U-CM @ _USN-CUR _USN-DEP <> IF R> DROP UERR-LOOP-DEPTH _U-FINDING! -1 13 _US! EXIT THEN
            R> _USN-CTL _U-JOIN
        ENDOF
        8 OF                                                                      \ DO / ?DO
            _U-POP 1 _UT-BUF _UV-ST  _U-POP 0 _UT-BUF _UV-ST
            1 _UT-BUF @ 0xFF AND DUP UK-ADDR = OVER UK-CELL = OR 0= IF DROP UK-N THEN
            4 56 LSHIFT OR _U-NID 0 _U-RPUSH  5 _USN-CUR _USN-DEP _U-CTL-PUSH
        ENDOF
        9 OF                                                                      \ LOOP / +LOOP
            14 _US@ 0= IF UERR-LOOP-DEPTH _U-FINDING! -1 13 _US! EXIT THEN
            14 _US@ 1 - DUP 14 _US! DUP 0 _U-CM @ 5 <> IF DROP UERR-LOOP-DEPTH _U-FINDING! -1 13 _US! EXIT THEN
            DUP _U-SYNC-BRANCH-WIN
            DUP _USN-CTL 24 + @ _U-WIN@ <> IF DROP UERR-WIN-PAIR _U-FINDING! -1 13 _US! EXIT THEN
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
            114 _US@ 0<> _U-WIN@ 1 = AND 69 _US@ 0= AND 96 _US@ 0<> AND IF
                113 _US@ DUP 0 >= IF
                    _U-RW-ENTRY 24 + DUP @ 0x10000 INVERT AND SWAP !
                ELSE DROP THEN
                115 _US@ DUP 4 0 0 _U-RW-ADD 0< IF EXIT THEN
                0 _U-WIN!
                _U-EX-PUSH
                1 _U-WIN!
                -1 60 _US! EXIT
            THEN
            _U-WIN@ 0<> IF UERR-WIN-PAIR _U-FINDING! -1 13 _US! EXIT THEN
            _U-EX-PUSH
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
            _U-EX-PUSH  13 _US@ IF DROP EXIT THEN
            _USN-CTL _USN-CUR _U-SNAP-SZ MOVE
        ENDOF
        17 OF                                                                     \ ENDCASE
            _U-POP 0 _UT-BUF _UV-ST
            14 _US@ 0= IF UERR-BRANCH _U-FINDING! -1 13 _US! EXIT THEN
            14 _US@ 1 - DUP 14 _US! 0 _U-CM @ 6 <> IF UERR-BRANCH _U-FINDING! -1 13 _US! THEN
        ENDOF
    ENDCASE ;

\ =====================================================================
\  11. Static { ... } Quotations, Shuffles, & Body Stepper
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

: _U-DROP-CHK-POLL  ( m id sp -- )
    2DROP 56 RSHIFT 8 AND 0<> IF _U-EP@ 1 + _U-EP! THEN ;

: _U-DO-SHUFFLE  ( idx -- )
    CASE
         0 OF _U-POP 0 _UT-BUF _UV-ST  0 _UT-BUF _UV-LD _U-PUSH  0 _UT-BUF _UV-LD _U-PUSH ENDOF
         1 OF _U-POP _U-DROP-CHK-POLL ENDOF
         2 OF _U-POP 1 _UT-BUF _UV-ST _U-POP 0 _UT-BUF _UV-ST  1 _UT-BUF _UV-LD _U-PUSH 0 _UT-BUF _UV-LD _U-PUSH ENDOF
         3 OF _U-POP 1 _UT-BUF _UV-ST _U-POP 0 _UT-BUF _UV-ST  0 _UT-BUF _UV-LD _U-PUSH 1 _UT-BUF _UV-LD _U-PUSH 0 _UT-BUF _UV-LD _U-PUSH ENDOF
         4 OF _U-POP 1 _UT-BUF _UV-ST _U-POP _U-DROP-CHK-POLL  1 _UT-BUF _UV-LD _U-PUSH ENDOF
         5 OF _U-POP 1 _UT-BUF _UV-ST _U-POP 0 _UT-BUF _UV-ST  1 _UT-BUF _UV-LD _U-PUSH 0 _UT-BUF _UV-LD _U-PUSH 1 _UT-BUF _UV-LD _U-PUSH ENDOF
         6 OF _U-POP 2 _UT-BUF _UV-ST _U-POP 1 _UT-BUF _UV-ST _U-POP 0 _UT-BUF _UV-ST  1 _UT-BUF _UV-LD _U-PUSH 2 _UT-BUF _UV-LD _U-PUSH 0 _UT-BUF _UV-LD _U-PUSH ENDOF
         7 OF _U-POP 2 _UT-BUF _UV-ST _U-POP 1 _UT-BUF _UV-ST _U-POP 0 _UT-BUF _UV-ST  2 _UT-BUF _UV-LD _U-PUSH 0 _UT-BUF _UV-LD _U-PUSH 1 _UT-BUF _UV-LD _U-PUSH ENDOF
         8 OF _U-POP 1 _UT-BUF _UV-ST _U-POP 0 _UT-BUF _UV-ST  0 _UT-BUF _UV-LD _U-PUSH 1 _UT-BUF _UV-LD _U-PUSH 0 _UT-BUF _UV-LD _U-PUSH 1 _UT-BUF _UV-LD _U-PUSH ENDOF
         9 OF _U-POP _U-DROP-CHK-POLL _U-POP _U-DROP-CHK-POLL ENDOF
        10 OF _U-POP 3 _UT-BUF _UV-ST _U-POP 2 _UT-BUF _UV-ST _U-POP 1 _UT-BUF _UV-ST _U-POP 0 _UT-BUF _UV-ST
              2 _UT-BUF _UV-LD _U-PUSH 3 _UT-BUF _UV-LD _U-PUSH 0 _UT-BUF _UV-LD _U-PUSH 1 _UT-BUF _UV-LD _U-PUSH ENDOF
        11 OF _U-POP 3 _UT-BUF _UV-ST _U-POP 2 _UT-BUF _UV-ST _U-POP 1 _UT-BUF _UV-ST _U-POP 0 _UT-BUF _UV-ST
              0 _UT-BUF _UV-LD _U-PUSH 1 _UT-BUF _UV-LD _U-PUSH 2 _UT-BUF _UV-LD _U-PUSH 3 _UT-BUF _UV-LD _U-PUSH
              0 _UT-BUF _UV-LD _U-PUSH 1 _UT-BUF _UV-LD _U-PUSH ENDOF
        12 OF _U-POP _U-RPUSH ENDOF
        \ Mechanical DO-frame check on R> (never pop a DO frame)
        13 OF
            0 _U-RPEEK 0= IF DROP UERR-RSTACK _U-FINDING! -1 13 _US! EXIT THEN
            @ 56 RSHIFT 4 AND 0<> IF UERR-RSTACK _U-FINDING! UK-N _U-NID 0 _U-PUSH EXIT THEN
            _U-RPOP DROP _U-PUSH
        ENDOF
        \ Mechanical DO-frame check on R@ (catches reading DO index instead of >R)
        14 OF
            0 _U-RPEEK 0= IF DROP UERR-RSTACK _U-FINDING! -1 13 _US! EXIT THEN
            DUP @ 56 RSHIFT 4 AND 0<> IF DROP UERR-R-IN-DO _U-FINDING! UK-N _U-NID 0 _U-PUSH EXIT THEN
            _UV-LD _U-PUSH
        ENDOF
        15 OF _U-POP 1 _UT-BUF _UV-ST _U-POP 0 _UT-BUF _UV-ST  0 _UT-BUF _UV-LD _U-RPUSH 1 _UT-BUF _UV-LD _U-RPUSH ENDOF
        16 OF
            0 _U-RPEEK 0= IF DROP UERR-RSTACK _U-FINDING! -1 13 _US! EXIT THEN
            @ 56 RSHIFT 4 AND 0<> IF UERR-RSTACK _U-FINDING! -1 13 _US! EXIT THEN
            _U-RPOP DROP 1 _UT-BUF _UV-ST
            0 _U-RPEEK 0= IF DROP UERR-RSTACK _U-FINDING! -1 13 _US! EXIT THEN
            @ 56 RSHIFT 4 AND 0<> IF UERR-RSTACK _U-FINDING! -1 13 _US! EXIT THEN
            _U-RPOP DROP 0 _UT-BUF _UV-ST
            0 _UT-BUF _UV-LD _U-PUSH 1 _UT-BUF _UV-LD _U-PUSH
        ENDOF
        17 OF
            1 _U-RPEEK 0= IF DROP UERR-RSTACK _U-FINDING! -1 13 _US! EXIT THEN
            DUP @ 56 RSHIFT 4 AND 0<> IF DROP UERR-R-IN-DO _U-FINDING! UK-N _U-NID 0 _U-PUSH UK-N _U-NID 0 _U-PUSH EXIT THEN
            _UV-LD _U-PUSH
            0 _U-RPEEK 0= IF DROP UERR-RSTACK _U-FINDING! -1 13 _US! EXIT THEN
            DUP @ 56 RSHIFT 4 AND 0<> IF DROP UERR-R-IN-DO _U-FINDING! UK-N _U-NID 0 _U-PUSH EXIT THEN
            _UV-LD _U-PUSH
        ENDOF
    ENDCASE ;

\ Saved checker frame helpers for nested { ... } / [: ... ;] checking
: _U-QF-BASE  ( d -- a )  _U-QF-SZ * _UA-QF _UB + ;

: _U-QF-PUSH  ( -- )
    69 _US@ _U-QF-BASE 82 _US!
    _USN-CUR 82 _US@ _U-SNAP-SZ MOVE
    82 _US@ _U-SNAP-SZ + 83 _US!
    11 _US@ 83 _US@       !   12 _US@ 83 _US@  8 + !
    13 _US@ 83 _US@ 16 +  !   14 _US@ 83 _US@ 24 + !
    15 _US@ 83 _US@ 32 +  !   19 _US@ 83 _US@ 40 + !
    20 _US@ 83 _US@ 48 +  !   21 _US@ 83 _US@ 56 + !
    60 _US@ 83 _US@ 64 +  !   61 _US@ 83 _US@ 72 + !
    62 _US@ 83 _US@ 80 +  !   67 _US@ 83 _US@ 88 + !
    68 _US@ 83 _US@ 96 +  !  128 _US@ 83 _US@ 104 + !
   129 _US@ 83 _US@ 112 + !  141 _US@ 83 _US@ 120 + !
    14 _US@ 128 _US+  15 _US@ 129 _US+
    1 69 _US+ ;

: _U-QF-POP  ( -- )
    -1 69 _US+
    69 _US@ _U-QF-BASE 82 _US!
    82 _US@ _USN-CUR _U-SNAP-SZ MOVE
    82 _US@ _U-SNAP-SZ + 83 _US!
    83 _US@       @ 11 _US!   83 _US@  8 + @ 12 _US!
    83 _US@ 16 +  @ 13 _US!   83 _US@ 24 + @ 14 _US!
    83 _US@ 32 +  @ 15 _US!   83 _US@ 40 + @ 19 _US!
    83 _US@ 48 +  @ 20 _US!   83 _US@ 56 + @ 21 _US!
    83 _US@ 64 +  @ 60 _US!   83 _US@ 72 + @ 61 _US!
    83 _US@ 80 +  @ 62 _US!   83 _US@ 88 + @ 67 _US!
    83 _US@ 96 +  @ 68 _US!   83 _US@ 104 + @ 128 _US!
    83 _US@ 112 + @ 129 _US!  83 _US@ 120 + @ 141 _US! ;

: _U-QL-ENTRY  ( i -- a )  32 * _UA-QL _UB + ;

: _U-QL-ADD  ( start end wid flags -- )
    70 _US@ 32 >= IF 2DROP 2DROP UERR-LIMIT _U-FINDING! -1 13 _US! EXIT THEN
    70 _US@ _U-QL-ENTRY >R
    R@ 24 + !  R@ 16 + !  R@ 8 + !  R> !
    1 70 _US+ ;

: _U-STR-WORD?  ( a u -- flag )
    DUP 2 = IF
        DROP DUP 1 + C@ 34 = SWAP C@ _U-UPPER DUP [CHAR] S = SWAP [CHAR] . = OR AND EXIT
    THEN
    DUP 6 = IF
        DROP DUP 5 S" ABORT" _U-STR= SWAP 5 + C@ 34 = AND EXIT
    THEN
    2DROP 0 ;

\ Scan matching closing token ( `}` or `;]` ) from current body position `21 _US@`.
\ Returns ( body-start body-end end-after-close closed? ) as offsets into 19 _US@.
: _U-SCAN-QUOT  ( is-brack -- bstart bend after ok )
    84 _US!  21 _US@ 82 _US!  1 83 _US!
    BEGIN
        21 _US@ 85 _US!
        _UB-NEXT DUP 0<> WHILE
        OVER C@ [CHAR] \ = IF 2DROP _UB-SKIP-NL ELSE
        2DUP S" (" _U-STR= IF
            2DROP 19 _US@ 20 _US@ 21 _US@ 1 - _U-SCAN-PAREN DROP 21 _US! 2DROP
        ELSE 2DUP _U-STR-WORD? IF
            2DROP _UB-SKIP-Q
        ELSE 84 _US@ 0= IF
            2DUP S" {" _U-STR= IF 2DROP 1 83 _US+ ELSE
            2DUP S" }" _U-STR= IF 2DROP -1 83 _US+
                83 _US@ 0= IF 82 _US@ 85 _US@ 21 _US@ -1 EXIT THEN
            ELSE 2DROP THEN THEN
        ELSE
            2DUP S" [:" _U-STR= IF 2DROP 1 83 _US+ ELSE
            2DUP S" ;]" _U-STR= IF 2DROP -1 83 _US+
                83 _US@ 0= IF 82 _US@ 85 _US@ 21 _US@ -1 EXIT THEN
            ELSE 2DROP THEN THEN
        THEN THEN THEN THEN
    REPEAT 2DROP 82 _US@ 21 _US@ 21 _US@ 0 ;

DEFER _U-STEP-DEFER  ( a u -- )

: _U-STEP-SLICE  ( start end -- )
    20 _US@ >R 21 _US@ >R
    20 _US! 21 _US!
    BEGIN _UB-NEXT DUP 0<> WHILE
        _U-STEP-DEFER
        13 _US@ IF R> 21 _US! R> 20 _US! EXIT THEN
    REPEAT 2DROP
    R> 21 _US! R> 20 _US! ;

: _U-CHECK-QUOT  ( is-brack -- )
    >R 21 _US@ R@ IF 2 ELSE 1 THEN -  ( qstart_tok_off  R: is-brack )
    R@ _U-SCAN-QUOT 0= IF
        2DROP 2DROP R> DROP UERR-DECL _U-FINDING! -1 13 _US! EXIT
    THEN
    \ Stack: ( qstart bstart bend after  R: is-brack )
    >R >R >R >R
    \ Peek next token to see if immediately followed by OBJ-WITHIN
    19 _US@ 20 _US@ 21 _US@ _U-NEXT-WS DROP S" OBJ-WITHIN" _U-STR=  ( is-within? )
    _UE-ALLOC DUP 0< IF
        2DROP R> R> R> R> R> 2DROP 2DROP DROP EXIT
    THEN
    ( is-within? qid  R: is-brack after bend bstart qstart )
    >R  \ R: is-brack after bend bstart qstart qid
    R> 89 _US!  R> 86 _US!  R> 87 _US!  R> 88 _US!  R> 85 _US!  R> 84 _US!
    \ 84=is-brack 85=after 86=qstart 87=bstart 88=bend 89=qid; TOS=is-within?
    >R
    19 _US@ 87 _US@ +  88 _US@ 87 _US@ -  _U-STORE-BODY
    89 _US@ _UW-BLEN!  89 _US@ _UW-BOFF!
    13 _US@ IF R> DROP EXIT THEN
    UWF-QUOT 89 _US@ _UW-WFL!
    \ Record in quot_list for compilation lowering if { ... } (not [: ... ;])
    84 _US@ 0= 96 _US@ 0<> AND IF
        86 _US@ 85 _US@ 89 _US@ 1 +
        R@ IF 1 ELSE 0 THEN  69 _US@ 4 LSHIFT OR  _U-QL-ADD
        13 _US@ IF R> DROP EXIT THEN
    THEN
    R@ IF
        \ Deferred to OBJ-WITHIN: compiler lowers { ... } -> <wid> UROKO-WORD-XT
        \ so runtime delivers UK-XT in both { ... } OBJ-WITHIN and [: ... ;] OBJ-WITHIN.
        87 _US@ 0 89 _US@ _UE-OUT2!
        88 _US@ 1 89 _US@ _UE-OUT2!
        65 89 _US@ _UE-FL!
        R> DROP
        UK-XT 89 _US@ 1 + 40 LSHIFT OR _U-NID 0 _U-PUSH EXIT
    THEN
    R> DROP
    \ Standalone { ... } (UK-WORD) or [: ... ;] (UK-XT): check on clean sub-snapshot
    69 _US@ 4 >= IF UERR-LIMIT _U-FINDING! -1 13 _US! EXIT THEN
    84 _US@ >R  89 _US@ >R  87 _US@ >R  88 _US@ >R
    _U-QF-PUSH
    _USN-CUR _U-SNAP-SZ 0 FILL  1 _U-EP!
    0 14 _US! 0 15 _US! 0 13 _US! 0 60 _US!
    0 12 _US! -1 11 _US!  UWF-LM1-OK 67 _US!  0 68 _US!
    8 0 ?DO UK-CELL I _U-IN-K ! LOOP
    R> R> SWAP  ( bstart bend )
    _U-STEP-SLICE
    \ Finish quotation inference into qid (top of R)
    R@ 89 _US!
    13 _US@ 0= IF
        14 _US@ 0<> IF UERR-BRANCH _U-FINDING! THEN
        _USN-CUR 16 + @ 0<> IF UERR-RSTACK _U-FINDING! THEN
        _U-WIN@ 0<> IF UERR-WIN-PAIR _U-FINDING! THEN
        _USN-CUR _U-CHK-OUT-REFS
        _USN-CUR 8 + @ 46 _US!  _USN-CUR @ 47 _US!
        46 _US@ 8 > 47 _US@ 8 > OR IF
            UERR-LIMIT _U-FINDING! -1 13 _US!
        ELSE
            89 _US@ 46 _US@ 47 _US@ 0 4 _UE-SET-CNT
            46 _US@ 0 ?DO
                46 _US@ 1 - I - _U-IN-K @ I 89 _US@ _UE-IN!
            LOOP
            47 _US@ 0 ?DO
                I _USN-CUR _USN-IT @ 52 _US!
                52 _US@ 0xFF AND
                52 _US@ 16 RSHIFT 0xFF AND DUP 18 LSHIFT ROT OR SWAP
                0<> IF 52 _US@ 24 RSHIFT ELSE 52 _US@ 40 RSHIFT THEN
                0xFFFF AND 34 LSHIFT OR
                I 89 _US@ _UE-OUT1!
            LOOP
            67 _US@ UWF-QUOT OR 89 _US@ _UW-WFL!
        THEN
    THEN
    13 _US@ >R
    _U-QF-POP
    R> IF R> DROP R> DROP -1 13 _US! EXIT THEN
    R> 1 +  R> IF UK-XT ELSE UK-WORD THEN  SWAP 40 LSHIFT OR _U-NID 0 _U-PUSH ;

\ OBJ-WITHIN: run quotation/xt one window deeper and forbid escaped refs on outermost close
: _U-P-OBJ-WITHIN  ( -- )
    _U-NO-LM1  -1 117 _US!
    _U-POP 0 _UT-BUF _UV-ST
    0 _UT-BUF @ 0xFF AND UK-XT _UK-COMPAT DUP UERR-NONE <> IF _U-FINDING! -1 13 _US! EXIT THEN DROP
    0 _UT-BUF @ 40 RSHIFT 0xFFFF AND DUP 0= IF
        DROP UERR-UNBOUNDED-WIN _U-FINDING! -1 13 _US! EXIT
    THEN
    1 - 90 _US!  \ 0-based qid
    _U-WIN@ 1 + _U-WIN!
    _U-SFL@ 2 OR _U-SFL!
    _USN-CUR @ 91 _US!   \ pre-OBJ-WITHIN stack height
    90 _US@ _UE-FL@ 64 AND 0<> IF
        69 _US@ 4 >= IF UERR-LIMIT _U-FINDING! -1 13 _US! EXIT THEN
        \ Deferred { ... } / [: ... ;] body: step directly on live caller stack inside window!
        14 _US@ >R  _U-WIN@ >R  91 _US@ >R  69 _US@ >R  90 _US@ >R
        1 69 _US+
        90 _US@ _UE-ENTRY 168 + @  90 _US@ _UE-ENTRY 176 + @  _U-STEP-SLICE
        R> DROP R> 69 _US! R> 91 _US!
        R> _U-WIN@ <> IF UERR-WIN-PAIR _U-FINDING! THEN
        R> 14 _US@ <> IF UERR-BRANCH _U-FINDING! THEN
    ELSE
        \ Non-deferred xt/quotation: apply inside open window (do not leak UWF-NEEDS-WIN)
        91 _US@ >R
        90 _US@ _U-APPLY
        R> 91 _US!
    THEN
    \ Close OBJ-WITHIN window
    _U-WIN@ 1 - DUP _U-WIN!
    0= _U-SFL@ 1 AND 0= AND IF
        _U-EP@ 1 + _U-EP!
        _USN-CUR _U-CHK-OUT-REFS
    THEN ;

: _U-P-TO  ( -- )
    _U-NO-LM1
    _UB-NEXT 2DROP
    _U-POP 0 _UT-BUF _UV-ST
    0 _UT-BUF @ _U-IS-REF-M? IF UERR-STORE-REF _U-FINDING! THEN ;

: _U-P-WORD-XT  ( -- )
    _U-NO-LM1
    _U-POP 0 _UT-BUF _UV-ST
    0 _UT-BUF @ 0xFF AND UK-WORD _UK-COMPAT DUP UERR-NONE <> IF _U-FINDING! ELSE DROP THEN
    0 _UT-BUF @ 0xFF INVERT AND UK-XT OR
    _U-NID 0 _U-PUSH ;

: _U-P-WTICK  ( -- )
    _UB-NEXT DUP 0= IF 2DROP UERR-DECL _U-FINDING! -1 13 _US! EXIT THEN
    _UE-FIND 0= IF DROP UERR-UNDEF _U-FINDING! -1 13 _US! EXIT THEN
    6 _US@ IF DUP _UE-FL@ 36 AND 0= IF DROP UERR-UNDEF _U-FINDING! -1 13 _US! EXIT THEN THEN
    1 +
    96 _US@ IF 115 _US@ 21 _US@ 10 3 PICK 0 _U-RW-ADD 0< IF DROP EXIT THEN THEN
    UK-WORD SWAP 40 LSHIFT OR _U-NID 0 _U-PUSH ;

: _U-RO-CALL  ( wid0 child-mask -- out-ro-mask )
    69 _US@ 4 >= IF 2DROP 0 EXIT THEN
    96 _US@ >R  >R >R
    _U-QF-PUSH
    _USN-CUR _U-SNAP-SZ 0 FILL  1 _U-EP!
    0 14 _US!  0 15 _US!  0 13 _US!  0 60 _US!  0 68 _US!  0 96 _US!
    R> 11 _US!  R> 141 _US!  -1 12 _US!  0 67 _US!
    11 _US@ _UW-WFL@ UWF-NEEDS-WIN AND 0<> IF _U-SFL@ 1 OR _U-SFL! THEN
    11 _US@ _UE-NIN 0 ?DO
        I 11 _US@ _UE-IN@ 0xFF AND _UK-IS-REF? IF _U-SFL@ 1 OR _U-SFL! THEN
    LOOP
    11 _US@ _UW-BOFF@ _UA-BODY _UB + 19 _US!
    11 _US@ _UW-BLEN@ 20 _US!  0 21 _US!
    0 20 _US@ _U-STEP-SLICE
    0  _USN-CUR @ 0 ?DO
        I _USN-CUR _USN-IT @ _UMF-RO-IN AND 0<> IF 1 I LSHIFT OR THEN
    LOOP
    _U-QF-POP
    R> 96 _US! ;

' _U-RO-CALL IS _U-RO-CALL-DEFER

: _U-CHECK-TASK-RO  ( wid0 -- err )
    DUP _UE-FL@ 128 AND 0<> IF DROP UERR-TASK-RO _U-FINDING! UERR-TASK-RO EXIT THEN
    DUP _UW-BLEN@ 0= IF DROP UERR-NONE EXIT THEN
    4 _US@ >R
    0xFF _U-RO-CALL DROP
    4 _US@ R> > IF 5 _US@ ELSE UERR-NONE THEN ;

: _U-P-TASK  ( -- )
    _U-NO-LM1
    _U-POP 1 _UT-BUF _UV-ST  _U-POP 0 _UT-BUF _UV-ST
    1 _UT-BUF @ 0xFF AND UK-WORD _UK-COMPAT UERR-NONE <> IF
        UERR-TASK-ARG _U-FINDING! UK-TASK _U-NID 0 _U-PUSH EXIT
    THEN
    1 _UT-BUF @ 40 RSHIFT 0xFFFF AND DUP 0= IF
        DROP UERR-TASK-ARG _U-FINDING! UK-TASK _U-NID 0 _U-PUSH EXIT
    THEN
    1 - 142 _US!
    142 _US@ _UE-FL@ 2 AND 0<>
    142 _US@ _UE-NIN 1 <> OR
    142 _US@ _UE-NOUT1 1 <> OR IF
        UERR-TASK-ARG _U-FINDING! UK-TASK _U-NID 0 _U-PUSH EXIT
    THEN
    0 _UT-BUF DUP @ SWAP 8 + @ _U-CHK-LIVE DROP
    0 142 _US@ _UE-IN@ 0xFF AND 143 _US!
    0 _UT-BUF @ 0xFF AND 90 _US!
    0 _UT-BUF @ _U-IS-REF-M? IF
        _U-AUTO? 118 _US@ 0= AND 69 _US@ 0= AND 96 _US@ 0<> AND IF
            143 _US@ _UK-ENTRY 40 + @ DUP 0xFF AND 2 = IF
                8 RSHIFT 0xFF AND
            ELSE DROP 143 _US@ THEN
            90 _US@ SWAP _UK-COMPAT UERR-NONE <> IF
                UERR-TASK-ARG _U-FINDING!
            ELSE
                115 _US@ 116 _US@ 11 0 0 _U-RW-ADD DROP
                1 106 _US+
            THEN
        ELSE
            UERR-STORE-REF _U-FINDING!
        THEN
    ELSE
        90 _US@ _UK-ROOT UK-HANDLE = 143 _US@ _UK-IS-REF? AND IF
            90 _US@ _UK-ENTRY 40 + @ DUP 0xFF AND 2 = IF
                8 RSHIFT 0xFF AND
            ELSE DROP UK-REF THEN
            143 _US@ _UK-COMPAT UERR-NONE <> IF UERR-TASK-ARG _U-FINDING! THEN
        ELSE
            90 _US@ 143 _US@ _UK-COMPAT UERR-NONE <> IF UERR-TASK-ARG _U-FINDING! THEN
        THEN
    THEN
    142 _US@ DUP >R _U-CHECK-TASK-RO DROP
    0 R> _UE-OUT1@ 0xFF AND
    UK-TASK SWAP 40 LSHIFT OR 1 48 LSHIFT OR _U-NID 0 _U-PUSH ;

: _U-P-AWAIT  ( -- )
    _U-NO-LM1
    _U-POP 0 _UT-BUF _UV-ST
    0 _UT-BUF @ 0xFF AND UK-TASK _UK-COMPAT DUP UERR-NONE <> IF _U-FINDING! ELSE DROP THEN
    0 _UT-BUF @ >R
    67 _US@ UWF-MAY-WAIT OR 67 _US!
    _U-AUTO? 114 _US@ 0<> AND 69 _US@ 0= AND 96 _US@ 0<> AND IF
        1 2 _U-AUTO-WAIT-SPLIT
    ELSE
        _U-EFF-WIN? IF UERR-WAIT-IN-WIN _U-FINDING! THEN
    THEN
    R> DUP 48 RSHIFT 1 AND IF
        40 RSHIFT 0xFF AND
        DUP _UK-IS-REF? IF
            _U-AUTO? 118 _US@ 0= AND 117 _US@ 0= AND 69 _US@ 0= AND 96 _US@ 0<> AND IF
                114 _US@ 0= IF 116 _US@ _U-OPEN-AUTO-WIN THEN
                116 _US@ DUP 12 0 0 _U-RW-ADD DROP
                _U-NID _U-EP@ 32 LSHIFT OR 0 _U-PUSH
            ELSE
                _UK-MAKE-HANDLE DROP _U-NID 0 _U-PUSH
            THEN
        ELSE
            _U-NID 0 _U-PUSH
        THEN
    ELSE
        DROP UK-CELL _U-NID 0 _U-PUSH
    THEN
    UK-N _U-NID 0 _U-PUSH ;

: _U-DO-SPECIAL2  ( idx -- )
    CASE
         0 OF _U-P-CALL ENDOF            \ CALL
         1 OF _U-P-2FETCH ENDOF          \ 2@
         2 OF _U-P-2STORE ENDOF          \ 2!
         3 OF _U-P-COMMA ENDOF           \ ,
         4 OF _U-P-MOVE ENDOF            \ MOVE
         5 OF _U-P-MOVE ENDOF            \ CMOVE
         6 OF _U-P-MOVE ENDOF            \ CMOVE>
         7 OF _U-P-FILL ENDOF            \ FILL
         8 OF _U-P-ERASE ENDOF           \ ERASE
         9 OF _U-P-TO ENDOF              \ TO
        10 OF _U-P-OBJ-OPEN ENDOF        \ OBJ-OPEN
        11 OF _U-P-OBJ-CLOSE ENDOF       \ OBJ-CLOSE
        12 OF _U-P-OBJ-POLL ENDOF        \ OBJ-POLL
        13 OF _U-P-OBJ-GET ENDOF         \ OBJ-GET
        14 OF _U-P-OBJ-HANDLE ENDOF      \ OBJ-HANDLE
        15 OF _U-P-OBJ-WITHIN ENDOF      \ OBJ-WITHIN
        16 OF _U-P-WORD-XT ENDOF         \ UROKO-WORD-XT
        17 OF 0 _U-CHECK-QUOT ENDOF      \ {
        18 OF -1 _U-CHECK-QUOT ENDOF     \ [:
        19 OF _U-P-OBJ-NIL ENDOF         \ OBJ-NIL
        20 OF _U-P-OBJ-CONS ENDOF        \ OBJ-CONS
        21 OF _U-P-OBJ-CAR ENDOF         \ OBJ-CAR
        22 OF _U-P-OBJ-CDR ENDOF         \ OBJ-CDR
        23 OF _U-P-WTICK ENDOF           \ W'
        24 OF _U-P-TASK ENDOF            \ TASK
        25 OF _U-P-AWAIT ENDOF           \ AWAIT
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
        21 OF                                                                     \ RECURSE
            141 _US@ 0= _U-EFF-WIN? AND 68 _US@ 0= AND IF UERR-UNBOUNDED-WIN _U-FINDING! THEN
            12 _US@ IF 11 _US@ _U-APPLY ELSE UERR-UNDEF _U-FINDING! THEN
        ENDOF
        22 OF _UB-NEXT 2DROP UK-CHAR _U-NID 0 _U-PUSH ENDOF
        23 OF _UB-NEXT 2DROP UK-CHAR _U-NID 0 _U-PUSH ENDOF
        24 OF _UB-NEXT _UE-FIND IF UK-XT SWAP 1 + 40 LSHIFT OR ELSE DROP UK-XT THEN _U-NID 0 _U-PUSH ENDOF
        25 OF _U-P-ADD ENDOF      26 OF _U-P-SUB ENDOF      27 OF _U-P-MIN ENDOF
        28 OF _U-NO-LM1 _U-P-STEP1 ENDOF
        29 OF UK-CELL _U-P-FETCH ENDOF  30 OF UK-CHAR _U-P-FETCH ENDOF
        31 OF UK-U _U-P-FETCH ENDOF     32 OF UK-U _U-P-FETCH ENDOF
        33 OF _U-P-STORE ENDOF          34 OF _U-P-STORE ENDOF
        35 OF _U-P-STORE ENDOF          36 OF _U-P-STORE ENDOF
        37 OF _U-P-STORE ENDOF          38 OF _U-P-EXEC ENDOF
        39 OF _U-P-STEP1 ENDOF          40 OF _U-P-STEP1 ENDOF
    ENDCASE ;

: _U-STEP  ( a u -- )
    49 _US! 48 _US!
    96 _US@ IF 48 _US@ 19 _US@ - DUP 115 _US! 49 _US@ + 116 _US! THEN
    48 _US@ C@ [CHAR] \ = IF _UB-SKIP-NL EXIT THEN
    48 _US@ 49 _US@ S" (" _U-STR= IF
        19 _US@ 20 _US@ 21 _US@ 1 - _U-SCAN-PAREN DROP 21 _US! 2DROP EXIT
    THEN
    49 _US@ 2 = IF
        48 _US@ 1 + C@ 34 = IF
            48 _US@ C@ _U-UPPER [CHAR] S = IF
                _UB-SKIP-Q _U-NO-LM1 _U-NSP >R
                UK-ADDR 0x100 OR _U-NID R@ _U-PUSH
                UK-U 0x200 OR _U-NID R> _U-PUSH EXIT
            THEN
            48 _US@ C@ [CHAR] . = IF _UB-SKIP-Q _U-NO-LM1 EXIT THEN
        THEN
    THEN
    49 _US@ 6 = IF
        48 _US@ 5 S" ABORT" _U-STR= 48 _US@ 5 + C@ 34 = AND IF
            _UB-SKIP-Q _U-NO-LM1 _U-POP 0 _UT-BUF _UV-ST EXIT
        THEN
    THEN
    48 _US@ C@ DUP [CHAR] 0 >= OVER [CHAR] 9 <= AND SWAP [CHAR] - = OR IF
        48 _US@ 49 _US@ _U-PARSE-NUM IF
            UK-LIT SWAP 0= IF 1 ELSE 2 THEN 12 LSHIFT OR  1 56 LSHIFT OR
            _U-NID 0 _U-PUSH EXIT
        THEN DROP
    THEN
    48 _US@ 49 _US@
    S" DUP DROP SWAP OVER NIP TUCK ROT -ROT 2DUP 2DROP 2SWAP 2OVER >R R> R@ 2>R 2R> 2R@"
    _U-LIST-IDX DUP 0 >= IF _U-DO-SHUFFLE EXIT THEN DROP
    48 _US@ 49 _US@
    S" IF ELSE THEN BEGIN WHILE UNTIL AGAIN REPEAT DO ?DO LOOP +LOOP I J UNLOOP LEAVE EXIT CASE OF ENDOF ENDCASE RECURSE [CHAR] CHAR ['] + - MIN CELL+ @ C@ W@ L@ ! C! W! L! +! EXECUTE 1+ 1-"
    _U-LIST-IDX DUP 0 >= IF _U-DO-SPECIAL EXIT THEN DROP
    48 _US@ 49 _US@
    S" CALL 2@ 2! , MOVE CMOVE CMOVE> FILL ERASE TO OBJ-OPEN OBJ-CLOSE OBJ-POLL OBJ-GET OBJ-HANDLE OBJ-WITHIN UROKO-WORD-XT { [: OBJ-NIL OBJ-CONS OBJ-CAR OBJ-CDR W' TASK AWAIT"
    _U-LIST-IDX DUP 0 >= IF _U-DO-SPECIAL2 EXIT THEN DROP
    48 _US@ 49 _US@ _UE-FIND IF
        6 _US@ IF DUP _UE-FL@ 36 AND 0= IF DROP UERR-UNDEF _U-FINDING! -1 13 _US! EXIT THEN THEN
        _U-APPLY EXIT
    THEN DROP
    UERR-UNDEF _U-FINDING! -1 13 _US! ;

' _U-STEP IS _U-STEP-DEFER

\ =====================================================================
\  12. Colon Checker, Quotation Lowering Compiler, & Source Driver
\ =====================================================================

: _U-FINISH-DEF  ( -- )
    13 _US@ IF
        4 _US@ 97 _US@ = IF UERR-LIMIT _U-FINDING! THEN
        EXIT
    THEN
    14 _US@ 0<> IF UERR-BRANCH _U-FINDING! EXIT THEN
    _USN-CUR 16 + @ 0<> IF UERR-RSTACK _U-FINDING! EXIT THEN
    _U-WIN@ 0<> IF UERR-WIN-PAIR _U-FINDING! EXIT THEN
    15 _US@ 0 ?DO
        I _USN-EX _USN-DEP _USN-CUR _USN-DEP <> IF UERR-BRANCH _U-FINDING! UNLOOP EXIT THEN
        I _USN-EX 24 + @ 0<> IF UERR-WIN-PAIR _U-FINDING! UNLOOP EXIT THEN
        I _USN-EX _U-CHK-OUT-REFS
    LOOP
    _USN-CUR _U-CHK-OUT-REFS
    _USN-CUR 8 + @ 46 _US!   _USN-CUR @ 47 _US!
    12 _US@ IF
        11 _US@ _UE-FL@ 2 AND 0= IF
            11 _US@ _UE-NIN 46 _US@ - 48 _US!
            48 _US@ 0< IF UERR-MISMATCH _U-FINDING! EXIT THEN
            47 _US@ 48 _US@ + 11 _US@ _UE-NOUT1 <> IF UERR-MISMATCH _U-FINDING! EXIT THEN
            47 _US@ 0 ?DO
                I 48 _US@ + 11 _US@ _UE-OUT1@ 49 _US!
                I _USN-CUR _USN-IT @ DUP 49 _US@ 0xFF AND _U-CHK-K
                49 _US@ 34 RSHIFT 0xFFFF AND DUP 0<> IF
                    SWAP 40 RSHIFT 0xFFFF AND DUP 0<> IF
                        SWAP _U-EFF-EQ? 0= IF UERR-XT-EFFECT _U-FINDING! THEN
                    ELSE 2DROP THEN
                ELSE 2DROP THEN
            LOOP
        THEN
    ELSE
        46 _US@ 8 > 47 _US@ 8 > OR IF UERR-LIMIT _U-FINDING! -1 13 _US! EXIT THEN
    THEN
    4 _US@ 97 _US@ <> 13 _US@ 0<> OR IF EXIT THEN
    _UE-ALLOC DUP 0< IF DROP EXIT THEN 49 _US!
    61 _US@ 62 _US@ 49 _US@ _UE-ENTRY _U-COPY-UP31
    67 _US@ 49 _US@ _UW-WFL!
    19 _US@ 71 _US@ +  72 _US@ 71 _US@ -  _U-STORE-BODY
    49 _US@ _UW-BLEN!  49 _US@ _UW-BOFF!
    13 _US@ IF EXIT THEN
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
        46 _US@ 0 ?DO
            46 _US@ 1 - I - _U-IN-K @ I 49 _US@ _UE-IN!
        LOOP
        47 _US@ 0 ?DO
            I _USN-CUR _USN-IT @ 52 _US!
            52 _US@ 0xFF AND
            52 _US@ 16 RSHIFT 0xFF AND DUP 18 LSHIFT ROT OR SWAP
            0<> IF 52 _US@ 24 RSHIFT ELSE 52 _US@ 40 RSHIFT THEN
            0xFFFF AND 34 LSHIFT OR
            I 49 _US@ _UE-OUT1!
        LOOP
    THEN
    49 _US@ 1 + 73 _US! ;

: _U-SCAN-DECL-REFS  ( -- )
    12 _US@ 0= IF EXIT THEN
    11 _US@ _UE-NIN 0 ?DO
        I 11 _US@ _UE-IN@ 0xFF AND _UK-IS-REF? IF
            _U-SFL@ 1 OR _U-SFL!
            67 _US@ UWF-NEEDS-WIN OR 67 _US!
            -1 118 _US!
        THEN
    LOOP
    11 _US@ _UE-NOUT1 0 ?DO
        I 11 _US@ _UE-OUT1@ 0xFF AND _UK-IS-REF? IF
            -1 118 _US!
        THEN
    LOOP ;

: _U-CHECK-COLON  ( a u start-pos -- )
    21 _US! 20 _US! 19 _US!
    _USN-CUR _U-SNAP-SZ 0 FILL  1 _U-EP!
    0 14 _US! 0 15 _US! 0 13 _US! 0 60 _US!
    0 12 _US! -1 11 _US!  UWF-LM1-OK 67 _US!  0 68 _US!
    0 69 _US! 0 70 _US! 0 73 _US!  4 _US@ 97 _US!  -1 96 _US!
    0 112 _US!  -1 113 _US!  0 114 _US!  0 117 _US!  0 118 _US!
    0 128 _US!  0 129 _US!  0 134 _US!  0 135 _US!  0 141 _US!
    8 0 ?DO UK-CELL I _U-IN-K ! LOOP
    _UB-NEXT DUP 0= IF 2DROP 0 96 _US! UERR-DECL _U-FINDING! EXIT THEN
    62 _US! 61 _US!  -1 100 _US!  21 _US@ 71 _US!
    BEGIN
        21 _US@ 72 _US!
        _UB-NEXT DUP 0<> WHILE
        2DUP S" ;" _U-STR= IF
            DROP 19 _US@ - DUP 115 _US! DUP 134 _US!  1 + 116 _US!
            114 _US@ IF 115 _US@ _U-CLOSE-AUTO-WIN THEN
            _U-FINISH-DEF 0 96 _US! EXIT
        THEN
        100 _US@ IF
            2DUP S" (" _U-STR= IF
                2DROP 19 _US@ 20 _US@ 21 _US@ 1 - _U-SCAN-PAREN
                0= IF DROP 2DROP UERR-DECL _U-FINDING! 0 100 _US! ELSE
                    21 _US! _U-PARSE-EFFECT DUP UERR-NONE <> IF _U-FINDING! DROP ELSE
                        DROP DUP 0 >= IF 11 _US! -1 12 _US! _U-SCAN-DECL-REFS ELSE DROP THEN
                    THEN 0 100 _US!  21 _US@ 71 _US!
                THEN
            ELSE 0 100 _US!  72 _US@ 71 _US!  _U-STEP THEN
        ELSE _U-STEP THEN
        13 _US@ IF
            4 _US@ 97 _US@ = IF UERR-LIMIT _U-FINDING! THEN
            0 96 _US! EXIT
        THEN
    REPEAT 2DROP 0 96 _US! UERR-DECL _U-FINDING! ;

: _U-EMIT-N-STR  ( a u n -- )
    125 _US! 124 _US! 123 _US!
    125 _US@ 0 ?DO 123 _US@ 124 _US@ _UEB-S LOOP ;

: _U-EMIT-SPILL-DOWN  ( n_spill ref_mask -- )
    121 _US! 120 _US!
    120 _US@ 0 ?DO
        120 _US@ 1 - I -  1 SWAP LSHIFT  121 _US@ AND IF
            S" _U-SPILL-REF " _UEB-S
        ELSE
            S" _U-HPUSH " _UEB-S
        THEN
    LOOP ;

: _U-EMIT-UNSPILL-UP  ( n_spill ref_mask -- )
    121 _US! 120 _US!
    120 _US@ 0 ?DO
        1 I LSHIFT  121 _US@ AND IF
            S" _U-UNSPILL-REF " _UEB-S
        ELSE
            S" _U-HPOP " _UEB-S
        THEN
    LOOP ;

: _U-EMIT-RW  ( rwi -- )
    _U-RW-ENTRY 122 _US!
    122 _US@ 16 + @ 0xFF AND CASE
        1 OF S" @ _U-HGET THROW" _UEB-S ENDOF
        2 OF S" _U-MVAR! THROW" _UEB-S ENDOF
        3 OF
            122 _US@ 24 + @ 0x10000 AND IF S"  [: " _UEB-S ELSE S"  _U-WIN-OPEN THROW " _UEB-S THEN
        ENDOF
        4 OF
            122 _US@ 24 + @ 0x10000 AND IF S"  ;] _U-WIN-RUN " _UEB-S ELSE S"  _U-WIN-CLOSE " _UEB-S THEN
        ENDOF
        5 OF
            32 _UEB-C
            122 _US@ 24 + @ DUP 8 RSHIFT 0xFF AND DUP 0> IF
                OVER 0xFF AND >R
                S" _U-APUSH " R@ _U-EMIT-N-STR
                122 _US@ 32 + @ _U-EMIT-SPILL-DOWN
                0x10000 AND IF
                    S" _U-APOP " R> _U-EMIT-N-STR  S" ;] _U-WIN-RUN " _UEB-S
                ELSE
                    S" _U-WIN-CLOSE " _UEB-S  S" _U-APOP " R> _U-EMIT-N-STR
                THEN
            ELSE
                DROP 0x10000 AND IF S" ;] _U-WIN-RUN " _UEB-S ELSE S" _U-WIN-CLOSE " _UEB-S THEN
            THEN
        ENDOF
        6 OF
            32 _UEB-C
            122 _US@ 24 + @ DUP 0x10000 AND IF S" [: " _UEB-S ELSE S" _U-WIN-OPEN THROW " _UEB-S THEN
            DUP 0xFF AND >R
            S" _U-APUSH " R@ _U-EMIT-N-STR
            8 RSHIFT 0xFF AND 122 _US@ 32 + @ _U-EMIT-UNSPILL-UP
            S" _U-APOP " R> _U-EMIT-N-STR
        ENDOF
        7 OF
            32 _UEB-C
            122 _US@ 24 + @ DUP 8 RSHIFT 0xFF AND DUP 0= IF
                2DROP S" _U-POLL DROP " _UEB-S
            ELSE
                S" _U-POLL-WAIT? IF " _UEB-S
                OVER 0xFF AND >R
                S" _U-APUSH " R@ _U-EMIT-N-STR
                DUP 122 _US@ 32 + @ _U-EMIT-SPILL-DOWN
                S" _U-POLL DROP " _UEB-S
                122 _US@ 32 + @ _U-EMIT-UNSPILL-UP
                DROP S" _U-APOP " R> _U-EMIT-N-STR
                S" THEN " _UEB-S
            THEN
        ENDOF
        8 OF
            32 _UEB-C
            122 _US@ 24 + @ DUP 0xFF AND >R
            S" _U-APUSH " R@ _U-EMIT-N-STR
            8 RSHIFT 0xFF AND 122 _US@ 32 + @ _U-EMIT-SPILL-DOWN
            S" _U-APOP " R> _U-EMIT-N-STR
        ENDOF
        9 OF
            32 _UEB-C
            122 _US@ 24 + @ DUP 0xFF AND >R
            S" _U-APUSH " R@ _U-EMIT-N-STR
            8 RSHIFT 0xFF AND 122 _US@ 32 + @ _U-EMIT-UNSPILL-UP
            S" _U-APOP " R> _U-EMIT-N-STR
        ENDOF
        10 OF
            122 _US@ 24 + @ _UEB-U
        ENDOF
        11 OF
            S" _U-TASK-LEND" _UEB-S
        ENDOF
        12 OF
            S"  _U-AWAIT-UNBOX " _UEB-S
        ENDOF
    ENDCASE ;

: _U-EMIT-INSERTS  ( pos tdep -- )
    89 _US! 88 _US!
    112 _US@ 0 ?DO
        I _U-RW-ENTRY DUP @ 88 _US@ =
        OVER 8 + @ 88 _US@ = AND
        SWAP 16 + @ 8 RSHIFT 89 _US@ = AND IF I _U-EMIT-RW THEN
    LOOP ;

\ Emit srcbuf[from..to) into emitbuf, firing rewrites and child quotations at `tdep`
: _U-EMIT-RANGE  ( from to tdep -- )
    84 _US! 83 _US! 82 _US!
    BEGIN 82 _US@ 83 _US@ < WHILE
        82 _US@ 84 _US@ _U-EMIT-INSERTS
        -1 85 _US!
        112 _US@ 0 ?DO
            I _U-RW-ENTRY DUP @ 82 _US@ =
            OVER 8 + @ 82 _US@ > AND
            SWAP 16 + @ 8 RSHIFT 84 _US@ = AND IF I 85 _US! LEAVE THEN
        LOOP
        85 _US@ 0 >= IF
            85 _US@ _U-EMIT-RW
            85 _US@ _U-RW-ENTRY 8 + @ 82 _US!
        ELSE
            -1 85 _US!
            70 _US@ 0 ?DO
                I _U-QL-ENTRY DUP @ 82 _US@ =
                SWAP 24 + @ 4 RSHIFT 84 _US@ = AND IF I 85 _US! LEAVE THEN
            LOOP
            85 _US@ 0 >= IF
                85 _US@ _U-QL-ENTRY >R
                R@ 16 + @ _UEB-U
                R@ 24 + @ 1 AND IF S"  UROKO-WORD-XT" _UEB-S THEN
                R> 8 + @ 82 _US!
            ELSE
                _UA-SRC _UB 82 _US@ + C@ _UEB-C
                1 82 _US+
            THEN
        THEN
    REPEAT
    83 _US@ 84 _US@ _U-EMIT-INSERTS ;

: _U-EVAL-NONAME  ( a u -- xt )  _U-EVAL-LONG ;

\ Compile every recorded { ... } quotation in descending nesting depth order,
\ storing each compiled :NONAME xt into its Word Registry descriptor.
: _U-COMPILE-QUOTS  ( -- )
    70 _US@ 0= IF EXIT THEN
    3 95 _US!
    BEGIN 95 _US@ 0 >= WHILE
        70 _US@ 0 ?DO
            I _U-QL-ENTRY 24 + @ 4 RSHIFT 95 _US@ = IF
                _UEB-RST S" :NONAME " _UEB-S
                I _U-QL-ENTRY DUP @ 1 + SWAP 8 + @ 1 - 95 _US@ 1 + _U-EMIT-RANGE
                S"  ;" _UEB-S
                130 _US@ IF UNLOOP EXIT THEN
                _UA-EMIT _UB 74 _US@ _U-EVAL-NONAME
                I _U-QL-ENTRY 16 + @ 1 - _UW-XT!
            THEN
        LOOP
        -1 95 _US+
    REPEAT ;

\ Synthesize and compile `<NAME>/H` dual-ABI handle wrapper for ref-ABI word `wid0`
: _U-GEN-HWRAP  ( wid0 -- )
    _U-AUTO? 0= IF DROP EXIT THEN
    DUP _UE-FL@ 2 AND 0<> IF DROP EXIT THEN
    DUP _UE-ENTRY C@ DUP 0= SWAP 29 > OR IF DROP EXIT THEN
    DUP _UE-ENTRY COUNT DUP 2 >= IF
        + 2 - 2 S" /H" _U-STR= IF DROP EXIT THEN
    ELSE 2DROP THEN
    120 _US!  \ wid0
    120 _US@ _UE-NIN 46 _US!  120 _US@ _UE-NOUT1 47 _US!
    -1 48 _US!  0 49 _US!     \ 48=in_kmin, 49=in_rcnt
    46 _US@ 0 ?DO
        I 120 _US@ _UE-IN@ 0xFF AND _UK-IS-REF? IF
            48 _US@ 0< IF I 48 _US! THEN  1 49 _US+
        THEN
    LOOP
    -1 50 _US!  0 51 _US!     \ 50=out_kmin, 51=out_rcnt
    47 _US@ 0 ?DO
        I 120 _US@ _UE-OUT1@ 0xFF AND _UK-IS-REF? IF
            50 _US@ 0< IF I 50 _US! THEN  1 51 _US+
        THEN
    LOOP
    49 _US@ 0= 51 _US@ 0= AND IF EXIT THEN
    _UE-ALLOC DUP 0< IF DROP EXIT THEN 121 _US!  \ hwid
    120 _US@ _UE-ENTRY COUNT DUP >R _UA-HWTMP _UB SWAP MOVE
    [CHAR] / _UA-HWTMP _UB R@ + C!  [CHAR] H _UA-HWTMP _UB R@ + 1 + C!
    _UA-HWTMP _UB R> 2 + 121 _US@ _UE-ENTRY _U-COPY-UP31
    120 _US@ _UE-FL@ 121 _US@ _UE-FL!
    120 _US@ _UW-WFL@ UWF-NEEDS-WIN UWF-LM1-OK OR INVERT AND 121 _US@ _UW-WFL!
    46 _US@ 0 ?DO
        I 120 _US@ _UE-IN@ DUP 0xFF AND _UK-IS-REF? IF
            0xFF AND _UK-MAKE-HANDLE DROP
        THEN I 121 _US@ _UE-IN!
    LOOP
    47 _US@ 0 ?DO
        I 120 _US@ _UE-OUT1@ DUP 0xFF AND _UK-IS-REF? IF
            0xFF AND _UK-MAKE-HANDLE DROP
        THEN I 121 _US@ _UE-OUT1!
    LOOP
    _UEB-RST S" :NONAME _U-WIN-OPEN THROW " _UEB-S
    49 _US@ 0> IF
        49 _US@ 1 = 48 _US@ 46 _US@ 1 - = AND IF
            S" _U-HGET THROW " _UEB-S
        ELSE
            S" _U-APUSH " 46 _US@ 48 _US@ - _U-EMIT-N-STR
            46 _US@ 48 _US@ ?DO
                I 120 _US@ _UE-IN@ 0xFF AND _UK-IS-REF? IF
                    S" _U-APOP _U-HGET THROW " _UEB-S
                ELSE
                    S" _U-APOP " _UEB-S
                THEN
            LOOP
        THEN
    THEN
    120 _US@ _UE-ENTRY COUNT _UEB-S  32 _UEB-C
    51 _US@ 0> IF
        51 _US@ 1 = 50 _US@ 47 _US@ 1 - = AND IF
            S" _U-HMAKE THROW " _UEB-S
        ELSE
            S" _U-APUSH " 47 _US@ 50 _US@ - _U-EMIT-N-STR
            47 _US@ 50 _US@ ?DO
                I 120 _US@ _UE-OUT1@ 0xFF AND _UK-IS-REF? IF
                    S" _U-APOP _U-HMAKE THROW _U-HPUSH-H " _UEB-S
                ELSE
                    S" _U-APOP _U-HPUSH " _UEB-S
                THEN
            LOOP
            S" _U-HPOP _U-APUSH " 47 _US@ 50 _US@ - _U-EMIT-N-STR
            S" _U-APOP " 47 _US@ 50 _US@ - _U-EMIT-N-STR
        THEN
    THEN
    S" _U-WIN-CLOSE ;" _UEB-S
    130 _US@ IF EXIT THEN
    _UA-EMIT _UB 74 _US@ _U-EVAL-NONAME
    _UEB-RST S" : " _UEB-S  121 _US@ _UE-ENTRY COUNT _UEB-S  32 _UEB-C
    _UEB-U S"  _U-SAFE-RUN ;" _UEB-S
    130 _US@ IF EXIT THEN
    _UA-EMIT _UB 74 _US@ _U-EVAL-LONG
    121 _US@ _U-BIND-XT
    121 _US@ _UW-XT@ 120 _US@ _UW-XTH!
    1 107 _US+ ;

: _U-COMPILE-DEF  ( -- )
    _U-COMPILE-QUOTS
    130 _US@ 13 _US@ OR IF EXIT THEN
    135 _US@ IF
        _UEB-RST S" :NONAME " _UEB-S
        71 _US@ 134 _US@ 0 _U-EMIT-RANGE
        S"  ;" _UEB-S
        130 _US@ IF EXIT THEN
        _UA-EMIT _UB 74 _US@ _U-EVAL-NONAME
        _UEB-RST S" : " _UEB-S  61 _US@ 62 _US@ _UEB-S  32 _UEB-C
        _UEB-U S"  _U-SAFE-RUN ;" _UEB-S
        130 _US@ IF EXIT THEN
        _UA-EMIT _UB 74 _US@ _U-EVAL-LONG
    ELSE
        _UEB-RST  0 26 _US@ 0 _U-EMIT-RANGE
        130 _US@ IF EXIT THEN
        _UA-EMIT _UB 74 _US@ _U-EVAL-LONG
    THEN
    73 _US@ DUP 0> IF
        1 - DUP _U-BIND-XT _U-GEN-HWRAP
    ELSE DROP THEN ;

: _U-REG-DATA  ( a u kind hk he -- )
    44 _US! 43 _US! 42 _US! 62 _US! 61 _US!
    _UE-ALLOC DUP 0< IF DROP EXIT THEN 30 _US!
    61 _US@ 62 _US@ 30 _US@ _UE-ENTRY _U-COPY-UP31
    30 _US@ 0 1 0  4 42 _US@ 4 = IF 16 OR THEN  _UE-SET-CNT
    42 _US@ 1 = 43 _US@ _UK-IS-REF? AND IF
        UWF-MANAGED-VAR 30 _US@ _UW-WFL!  -1 119 _US!
    ELSE 0 119 _US! THEN
    42 _US@ 1 = 42 _US@ 4 = OR IF UK-ADDR 43 _US@ 18 LSHIFT OR 44 _US@ 34 LSHIFT OR
    ELSE 42 _US@ 2 = IF UK-LIT 43 _US@ 18 LSHIFT OR 44 _US@ 34 LSHIFT OR
    ELSE 43 _US@ DUP 0= IF DROP UK-CELL THEN 44 _US@ 34 LSHIFT OR THEN THEN
    0 30 _US@ _UE-OUT1! ;

\ Append one line (a u) to srcbuf, stripping trailing CR/LF/spaces and
\ top-level backslash comments so BIOS EVALUATE sees clean tokens.
: _U-APPEND-DEF  ( a u -- )
    53 _US! 52 _US!  0 54 _US!  0 55 _US!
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
    BEGIN 53 _US@ 0> WHILE
        52 _US@ 53 _US@ 1 - + C@ 32 <= IF -1 53 _US+ ELSE
            53 _US@ 26 _US@ + 1 + 4095 > IF
                131 _US@ 0= IF -1 131 _US! UERR-LIMIT _U-FINDING! -1 13 _US! THEN EXIT
            THEN
            52 _US@ _UA-SRC _UB 26 _US@ + 53 _US@ MOVE
            53 _US@ 26 _US+
            32 _UA-SRC _UB 26 _US@ + C!  1 26 _US+ EXIT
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

: _U-FINISH-COLON-LINE  ( -- )
    131 _US@ IF 0 131 _US! EXIT THEN
    4 _US@ 10 _US!
    _UA-SRC _UB 26 _US@ 2 _U-CHECK-COLON
    13 _US@ 0<> 4 _US@ 10 _US@ = AND IF UERR-LIMIT _U-FINDING! THEN
    9 _US@ 13 _US@ 0= AND 4 _US@ 10 _US@ = AND IF _U-COMPILE-DEF THEN ;

: _U-PROC-LINE  ( a u -- )
    28 _US! 27 _US! 0 29 _US!
    25 _US@ IF
        27 _US@ 28 _US@ _U-APPEND-DEF
        27 _US@ 28 _US@ _U-HAS-SEMI? IF
            0 25 _US!  _U-FINISH-COLON-LINE
        THEN EXIT
    THEN
    27 _US@ 28 _US@ 29 _US@ _U-NEXT-WS 29 _US! DUP 0= IF 2DROP EXIT THEN
    47 _US! 46 _US!
    46 _US@ C@ [CHAR] \ = IF EXIT THEN
    46 _US@ 47 _US@ S" ( : EFFECT VARIABLE CREATE RECORD" _U-LIST-IDX CASE
        0 OF
            27 _US@ 28 _US@ 29 _US@ 1 - _U-SCAN-PAREN
            0= IF DROP 2DROP UERR-DECL _U-FINDING! EXIT THEN
            DROP _U-PARSE-KIND-DECL DUP UERR-NONE <> IF _U-FINDING! DROP EXIT THEN 2DROP EXIT
        ENDOF
        1 OF
            0 26 _US!  0 131 _US!
            27 _US@ 29 _US@ 1 - + 28 _US@ 29 _US@ 1 - - _U-APPEND-DEF
            27 _US@ 28 _US@ _U-HAS-SEMI? IF
                _U-FINISH-COLON-LINE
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
            0 119 _US!
            27 _US@ 28 _US@ 29 _US@ _U-NEXT-WS 29 _US! DUP 0<> IF 1 _U-TOP-HOLDS ELSE 2DROP THEN
            9 _US@ IF
                27 _US@ 28 _US@ _U-EVAL-LONG
                119 _US@ IF
                    _UEB-RST S" 0 " _UEB-S 61 _US@ 62 _US@ _UEB-S S"  !" _UEB-S
                    130 _US@ 0= IF _UA-EMIT _UB 74 _US@ _U-EVAL-LONG THEN
                THEN
            THEN EXIT
        ENDOF
        4 OF
            27 _US@ 28 _US@ 29 _US@ _U-NEXT-WS 29 _US! DUP 0<> IF 4 _U-TOP-HOLDS ELSE 2DROP THEN
            9 _US@ IF 27 _US@ 28 _US@ _U-EVAL-LONG THEN EXIT
        ENDOF
        5 OF
            27 _US@ 28 _US@ 29 _US@ _U-NEXT-WS 29 _US! DUP 0= IF 2DROP UERR-DECL _U-FINDING! EXIT THEN
            49 _US! 48 _US!
            27 _US@ 28 _US@ 29 _US@ _U-NEXT-WS 29 _US! S" (" _U-STR= 0= IF UERR-DECL _U-FINDING! EXIT THEN
            27 _US@ 28 _US@ 29 _US@ 1 - _U-SCAN-PAREN
            0= IF DROP 2DROP UERR-DECL _U-FINDING! EXIT THEN
            DROP 48 _US@ 49 _US@ 2SWAP 9 _US@ _U-PARSE-RECORD DROP EXIT
        ENDOF
    ENDCASE
    27 _US@ 28 _US@ 29 _US@ _U-NEXT-WS 29 _US! DUP 0<> IF
        2DUP S" CONSTANT" _U-STR= IF
            2DROP 27 _US@ 28 _US@ 29 _US@ _U-NEXT-WS 29 _US! DUP 0<> IF 2 _U-TOP-HOLDS ELSE 2DROP THEN
            9 _US@ IF 27 _US@ 28 _US@ _U-EVAL-LONG THEN EXIT
        THEN
        2DUP S" VALUE" _U-STR= IF
            2DROP 27 _US@ 28 _US@ 29 _US@ _U-NEXT-WS 29 _US! DUP 0<> IF 3 _U-TOP-HOLDS ELSE 2DROP THEN
            9 _US@ IF 27 _US@ 28 _US@ _U-EVAL-LONG THEN EXIT
        THEN
        2DROP
    ELSE 2DROP THEN
    9 _US@ IF 27 _US@ 28 _US@ _U-EVAL-LONG THEN ;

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
\  13. Public Uroko Slice 1, Slice 2, & Slice 3 API
\ =====================================================================

: UROKO-CHECK  ( a u -- findings )  0 _U-RUN-SOURCE ;
: UROKO-EVAL   ( a u -- findings )  -1 _U-RUN-SOURCE ;

: U:  ( -- )
    _U-INIT
    10 WORD COUNT DUP 0= IF 2DROP UERR-DECL _U-FINDING! EXIT THEN
    DUP 1020 > IF 2DROP UERR-LIMIT _U-FINDING! -1 13 _US! EXIT THEN
    52 _US!
    [CHAR] : _UA-LINE _UB C!  32 _UA-LINE _UB 1 + C!
    _UA-LINE _UB 2 + 52 _US@ MOVE
    _UA-LINE _UB 52 _US@ 2 + UROKO-EVAL DROP ;

: UROKO-OWNER!         ( id: u gen: u -- )    _U-INIT 102 _US! 101 _US! ;
: UROKO-OWNER@         ( -- id: u gen: u )    _U-INIT 101 _US@ 102 _US@ ;
: UROKO-AUTO-ON        ( -- )                 _U-INIT -1 103 _US! ;
: UROKO-AUTO-OFF       ( -- )                 _U-INIT  0 103 _US! ;
: UROKO-AUTO?          ( -- flag )            _U-INIT 103 _US@ ;
: UROKO-METRICS        ( -- w p h wr )        _U-INIT 104 _US@ 105 _US@ 106 _US@ 107 _US@ ;
: UROKO-CLEAR-METRICS  ( -- )
    _U-INIT 0 104 _US! 0 105 _US! 0 106 _US! 0 107 _US! ;

: UROKO-CLEAR-FINDINGS  ( -- )  0 4 _US!  0 5 _US! ;
: UROKO-RESET  ( -- )
    _U-INIT  1 _US@ 0 _US!  3 _US@ 2 _US!  64 _US@ 63 _US!
    0 65 _US!  0 66 _US!  _U-INIT-DEFAULTS
    _UA-SAH _UB 4096 0 FILL
    _UA-RHEAP _UB 4096 0 FILL
    _UA-TASKS _UB _U-TABLE-BYTES 0 FILL
    UROKO-CLEAR-FINDINGS ;

: UROKO-FINDINGS   ( -- n )   4 _US@ ;
: UROKO-LAST-ERR   ( -- err ) 5 _US@ ;
: UROKO-STRICT-ON  ( -- )     -1 6 _US! ;
: UROKO-STRICT-OFF ( -- )      0 6 _US! ;
: UROKO-STRICT?    ( -- f )   6 _US@ ;
: UROKO-KIND?      ( a u -- id found )      _U-INIT _UK-FIND ;
: UROKO-EFFECT?    ( a u -- in out found )
    _U-INIT _UE-FIND 0= IF DROP 0 0 0 EXIT THEN
    DUP _UE-NIN SWAP _UE-NOUT1 -1 ;

: UROKO-WORD?      ( a u -- wid found )
    _U-INIT _UE-FIND 0= IF DROP 0 0 EXIT THEN  1 + -1 ;

: UROKO-WORD-FLAGS ( wid -- wflags )
    _U-INIT DUP 1 < OVER 2 _US@ > OR IF DROP 0 EXIT THEN  1 - _UW-WFL@ ;

: UROKO-WORD-XT    ( wid -- xt )
    _U-INIT DUP 1 < OVER 2 _US@ > OR IF DROP 0 EXIT THEN  1 - _UW-XT@ ;

: UROKO-WORD-XTH   ( wid -- xt-h )
    _U-INIT DUP 1 < OVER 2 _US@ > OR IF DROP 0 EXIT THEN  1 - _UW-XTH@ ;

: UROKO-WORD-BODY  ( wid -- a u )
    _U-INIT DUP 1 < OVER 2 _US@ > OR IF DROP 0 0 EXIT THEN
    1 - DUP _UW-BLEN@ DUP 0= IF 2DROP 0 0 EXIT THEN
    SWAP _UW-BOFF@ _UA-BODY _UB + SWAP ;

: UROKO-RECORD?    ( a u -- rid found )
    _U-INIT _UR-FIND ;

: UROKO-RECORD-COUNTS ( rid -- n-tagged n-raw )
    _U-INIT DUP 1 < OVER 65 _US@ > OR IF DROP 0 0 EXIT THEN
    1 - _UR-ENTRY DUP 40 + @ SWAP 48 + @ ;

: UROKO-RECORD-SHAPE  ( rid -- shape )
    _U-INIT DUP 1 < OVER 65 _US@ > OR IF DROP 0 EXIT THEN
    1 - _UR-ENTRY 64 + @ ;

: CALL  ( i*x wid -- j*x )
    UROKO-WORD-XT DUP 0= IF -13 THROW THEN EXECUTE ;

: W'  ( "name" -- wid )
    _U-INIT
    BL WORD COUNT DUP 0= IF 2DROP -13 THROW THEN
    UROKO-WORD? 0= IF DROP -13 THROW THEN ;

\ Interpretive { ... } quotation literal (returns canonical 1-based word-id)
: {  ( -- wid )
    _U-INIT  0 26 _US!  0 131 _US!  1 82 _US!
    [CHAR] { _UA-SRC _UB C!  32 _UA-SRC _UB 1 + C!  2 26 _US!
    BEGIN
        BL WORD COUNT DUP 0<> WHILE
        2DUP S" {" _U-STR= IF 1 82 _US+ THEN
        2DUP S" }" _U-STR= IF -1 82 _US+ THEN
        DUP 26 _US@ + 1 + 4095 <= IF
            DUP >R _UA-SRC _UB 26 _US@ + SWAP MOVE
            R> 26 _US+  32 _UA-SRC _UB 26 _US@ + C!  1 26 _US+
        ELSE
            2DROP 131 _US@ 0= IF -1 131 _US! UERR-LIMIT _U-FINDING! -1 13 _US! THEN
        THEN
        82 _US@ 0= IF
            131 _US@ IF 0 131 _US! 0 EXIT THEN
            _USN-CUR _U-SNAP-SZ 0 FILL  1 _U-EP!
            0 14 _US! 0 15 _US! 0 13 _US! 0 60 _US!
            0 12 _US! -1 11 _US!  UWF-LM1-OK 67 _US!  0 68 _US!
            0 69 _US! 0 70 _US!  -1 96 _US!  -1 9 _US!
            0 112 _US!  -1 113 _US!  0 114 _US!  0 117 _US!  0 118 _US!
            0 128 _US!  0 129 _US!  0 135 _US!  0 141 _US!
            _UA-SRC _UB 19 _US!  26 _US@ 20 _US!  1 21 _US!
            4 _US@ 10 _US!
            0 _U-CHECK-QUOT  0 96 _US!
            13 _US@ 0<> 4 _US@ 10 _US@ = AND IF UERR-LIMIT _U-FINDING! THEN
            4 _US@ 10 _US@ <> 13 _US@ 0<> OR IF 0 EXIT THEN
            _U-COMPILE-QUOTS
            130 _US@ IF 0 EXIT THEN
            _U-POP 2DROP 40 RSHIFT 0xFFFF AND EXIT
        THEN
    REPEAT 2DROP UERR-DECL _U-FINDING! 0 ;

\ =====================================================================
\  14. Machine Description, Placement, Task Runtime, & Rule 2 Checker
\ =====================================================================

: UROKO-MACHINE!  ( has-lm1 has-tiles -- )
    _U-INIT  0<> 138 _US!  0<> 137 _US!  -1 136 _US! ;

: UROKO-MACHINE@  ( -- has-lm1 has-tiles )
    _U-INIT
    136 _US@ IF 137 _US@ 138 _US@ EXIT THEN
    _U-CHIP-READY? IF _U-CJ-ENGINE DROP 1 = ELSE 0 THEN
    _U-LTASK-READY? OR
    -1 ;

: UROKO-PLACE  ( wid -- engine )
    _U-INIT
    DUP 1 < OVER 2 _US@ > OR IF DROP UENG-MEGAPAD EXIT THEN
    UROKO-MACHINE@ DROP 0= IF DROP UENG-MEGAPAD EXIT THEN
    1 - _UW-WFL@
    DUP UWF-USES-TILES AND 0<> IF DROP UENG-MEGAPAD EXIT THEN
    UWF-LM1-OK AND 0<> IF UENG-LM1 ELSE UENG-MEGAPAD THEN ;

: UROKO-CHECK-TASK  ( wid -- err )
    _U-INIT
    DUP 1 < OVER 2 _US@ > OR IF DROP UERR-TASK-ARG _U-FINDING! UERR-TASK-ARG EXIT THEN
    1 - _U-CHECK-TASK-RO ;

: _U-TASK-SLOT   ( tid -- a )     1 - _U-TASK-BYTES * _UA-TASKS _UB + ;
: _U-TASK-VALID? ( tid -- flag )  DUP 1 >= SWAP UROKO-TASK-CAPACITY <= AND ;

: _U-TASK-ALLOC  ( -- tid )
    UROKO-TASK-CAPACITY 0 ?DO I 1 + _U-TASK-SLOT @ 0= IF I 1 + UNLOOP EXIT THEN LOOP
    UROKO-TASK-CAPACITY 0 ?DO I 1 + _U-TASK-SLOT @ 1 <> IF I 1 + UNLOOP EXIT THEN LOOP
    UERR-LIMIT _U-FINDING!  0 ;

: _U-REMOTE-UNTAG  ( raw-res slot -- res )
    DUP 16 + @ 1 -  0 SWAP _UE-OUT1@ 0xFF AND
    DUP UK-FLAG = IF
        2DROP DUP 0= SWAP 5 = OR IF 0 ELSE -1 THEN EXIT
    THEN
    UK-TAGGED = IF DROP EXIT THEN
    OVER 1 AND 0= IF DROP 2/ EXIT THEN
    OVER 7 AND DUP 1 = SWAP 3 = OR IF
        48 + @ 4 AND 0<> _U-CHIP-READY? AND IF
            _U-WIN-OPEN 0= IF
                DUP _U-HMAKE 0= IF NIP ELSE DROP THEN
                _U-WIN-CLOSE
            THEN
        THEN EXIT
    THEN
    DROP ;

: _U-REMOTE-FINISH  ( raw-res chip-st slot -- )
    >R
    R@ 48 + @ 1 AND 0<> IF
        R@ 24 + @ _U-HDROP DROP
        R@ 48 + @ 1 INVERT AND R@ 48 + !
    THEN
    DUP 0= IF
        DROP R@ _U-REMOTE-UNTAG
        R@ 32 + !  UTX-OK R@ 40 + !  2 R> ! EXIT
    THEN
    NIP
    2 = IF
        0 R@ 32 + !  UTX-CANCELLED R@ 40 + !  3 R> ! EXIT
    THEN
    0 R@ 32 + !  UTX-FAILED R@ 40 + !  2 R> ! ;

: _U-TASK-TRY-LM1  ( slot -- status )
    DUP 8 + @ UENG-LM1 <> IF DROP 0 EXIT THEN
    _U-LTASK-READY? 0= IF DROP 0 EXIT THEN
    DUP 16 + @ _U-EMIT-CLOS-D
    0<> IF 2DROP DROP 0 EXIT THEN
    DUP 0= IF 2DROP DROP 0 EXIT THEN
    2 PICK >R
    R@ 48 + @ 3 AND 0<> IF
        _U-WIN-OPEN IF R> DROP 2DROP DROP -1 EXIT THEN
        R@ 24 + @ _U-HGET
        _U-WIN-CLOSE
        IF DROP R> DROP 2DROP DROP -1 EXIT THEN
    ELSE
        0 R@ 16 + @ 1 - _UE-IN@ 0xFF AND UK-TAGGED = IF
            R@ 24 + @
        ELSE
            R@ 24 + @ 1 LSHIFT
        THEN
    THEN
    1 _U-LT-SUB
    IF DROP R> DROP DROP -1 EXIT THEN
    R@ 56 + !
    R@ 48 + @ 16 OR R@ 48 + !
    1 R> !
    DROP 1 ;

: _U-TASK-NEW  ( arg wid tflags -- tid )
    _U-INIT  >R
    DUP 1 < OVER 2 _US@ > OR IF
        R> 1 AND 0<> IF DROP _U-HDROP DROP ELSE 2DROP THEN
        UERR-TASK-ARG _U-FINDING! UTX-FAILED THROW
    THEN
    DUP 1 - 142 _US!
    R>
    0 142 _US@ _UE-OUT1@ 0xFF AND _UK-IS-REF? IF 4 OR THEN
    142 _US@ _UW-WFL@ UWF-NEEDS-WIN AND 0<> IF 8 OR THEN
    DUP 1 AND 0= 0 142 _US@ _UE-IN@ 0xFF AND _UK-IS-REF? AND IF
        _U-CHIP-READY? 2 PICK _UR-IN-HEAP? 0= OR IF 2 OR THEN
    THEN
    _U-TASK-ALLOC DUP 0= IF
        DROP 1 AND 0<> IF DROP _U-HDROP DROP ELSE 2DROP THEN
        UTX-FAILED THROW
    THEN
    \ Stack: ( arg wid tflags tid )
    DUP >R _U-TASK-SLOT >R
    \ A tag belongs to an engine. A selection needs an identity that also
    \ survives a change of engine, slot reuse and UROKO-RESET.
    1 183 _US+ 183 _US@ R@ 64 + !
    R@ 48 + !
    DUP UROKO-PLACE R@ 8 + !
    R@ 16 + !
    R@ 24 + !
    0 R@ 32 + !  UTX-OK R@ 40 + !
    R@ _U-TASK-TRY-LM1
    DUP 1 = IF
        DROP
        1 180 _US+  1 181 _US+  UENG-LM1 182 _US!
        R> DROP R> EXIT
    THEN
    0< IF
        R@ 48 + @ 1 AND 0<> IF R@ 24 + @ _U-HDROP DROP THEN
        0 R> !  R> DROP  UTX-FAILED THROW
    THEN
    140 _US@ 1 + DUP 140 _US! R@ 56 + !
    1 180 _US+  UENG-MEGAPAD 182 _US!
    1 R> !  R> ;

: TASK  ( arg wid -- tid )
    0 _U-TASK-NEW ;

: _U-TASK-LEND  ( ref wid -- tid )
    SWAP _U-HMAKE THROW SWAP 1 _U-TASK-NEW ;

: _U-AWAIT-UNBOX  ( res status -- res' status )
    DUP 0<> IF EXIT THEN
    _U-CHIP-READY? IF SWAP _U-HGET THROW SWAP THEN ;

: _U-TASK-RUN  ( tid -- res )
    _U-TASK-SLOT >R
    R@ 48 + @ 15 AND 0<> IF _U-WIN-OPEN THROW THEN
    R@ 24 + @
    R@ 48 + @ 3 AND 0<> IF _U-HGET THROW THEN
    R@ 16 + @ UROKO-WORD-XT DUP 0= IF DROP UTX-FAILED THROW THEN
    EXECUTE
    R@ 48 + @ 4 AND 0<> IF
        _U-CHIP-READY? IF _U-HMAKE THROW ELSE DUP R@ 56 + @ _UR-PROMOTE THEN
    THEN
    R@ 48 + @ 15 AND 0<> IF _U-WIN-CLOSE THEN
    R> DROP ;

: AWAIT  ( tid -- res status )
    _U-INIT
    DUP _U-TASK-VALID? 0= IF DROP 0 UTX-FAILED EXIT THEN
    DUP _U-TASK-SLOT >R
    R@ @ 2 = IF DROP R@ 32 + @ R> 40 + @ EXIT THEN
    R@ @ 3 = IF DROP R> DROP 0 UTX-CANCELLED EXIT THEN
    R@ @ 1 <> IF DROP R> DROP 0 UTX-FAILED EXIT THEN
    R@ 48 + @ 16 AND 0<> IF
        DROP R@ 56 + @ _U-LT-AWAIT
        R@ _U-REMOTE-FINISH
        R@ 32 + @ R> 40 + @ EXIT
    THEN
    139 _US@  R@ 56 + @ 139 _US!  >R
    _U-FPUSH
    ['] _U-TASK-RUN CATCH
    R> 139 _US!
    ?DUP IF
        NIP  _U-FPOP-ERR
        DUP UTX-ESCAPE <> IF DROP UTX-FAILED THEN
        R@ 48 + @ 1 AND 0<> IF R@ 24 + @ _U-HDROP DROP THEN
        0 R@ 32 + !  DUP R@ 40 + !  2 R> !
        0 SWAP EXIT
    THEN
    _U-FPOP-OK
    R@ 48 + @ 1 AND 0<> IF R@ 24 + @ _U-HDROP DROP THEN
    DUP R@ 32 + !  UTX-OK R@ 40 + !  2 R> !
    UTX-OK ;

: TASK-CANCEL  ( tid -- )
    _U-INIT
    DUP _U-TASK-VALID? 0= IF DROP EXIT THEN
    _U-TASK-SLOT DUP @ 1 = IF
        DUP 48 + @ 16 AND 0<> IF
            DUP 56 + @ _U-LT-CANCEL DROP
            DUP 48 + @ 1 AND 0<> IF
                DUP 56 + @ _U-LT-AWAIT 2DROP
                DUP 24 + @ _U-HDROP DROP
            ELSE
                DUP 56 + @ _U-LT-DISC
            THEN
            0 OVER 32 + !  UTX-CANCELLED OVER 40 + !  3 SWAP !
            EXIT
        THEN
        DUP 48 + @ 1 AND 0<> IF DUP 24 + @ _U-HDROP DROP THEN
        0 OVER 32 + !  UTX-CANCELLED OVER 40 + !  3 SWAP !
    ELSE DROP THEN ;

: TASK-DONE?  ( tid -- flag )
    _U-INIT
    DUP _U-TASK-VALID? 0= IF DROP -1 EXIT THEN
    _U-TASK-SLOT
    DUP @ 1 <> IF DROP -1 EXIT THEN
    DUP 48 + @ 16 AND 0<> IF
        DUP 56 + @ _U-LT-POLL IF
            ROT _U-REMOTE-FINISH -1 EXIT
        THEN 2DROP
    THEN
    DROP 0 ;

: UROKO-TASK-ENGINE  ( tid -- engine )
    _U-INIT
    DUP _U-TASK-VALID? 0= IF DROP UENG-MEGAPAD EXIT THEN
    _U-TASK-SLOT 8 + @ ;

: UROKO-TASK-STATS  ( -- total lm1-count last-engine )
    _U-INIT
    180 _US@  181 _US@  182 _US@ ;

\ Reading a snapshot never polls the chiplet or executes a deferred word.
\ State 1 is pending, 2 returned (see status), 3 cancelled. Serial zero
\ means absent. The engine reflects actual dispatch even on local fallback.
\ Copy the borrowed name before the next interpreter operation.
: UROKO-TASK-CLOCK  ( -- serial ) _U-INIT 183 _US@ ;

: UROKO-TASK-INFO  ( tid -- name-a name-u engine state status serial )
    _U-INIT
    DUP _U-TASK-VALID? IF
        _U-TASK-SLOT DUP @ IF
            >R R@ 16 + @ 1 - _UE-ENTRY COUNT
            R@ 48 + @ 16 AND IF UENG-LM1 ELSE UENG-MEGAPAD THEN
            R@ @ R@ 40 + @ R> 64 + @ EXIT
        THEN
    THEN
    DROP 0 0 0 0 0 0 ;

\ =====================================================================
\  15. On-Machine Stack-to-LM-1 Lisp S-Expression Lowering
\ =====================================================================

: _UL-FAIL  ( err -- )  153 _US@ 0= IF 153 _US! ELSE DROP THEN ;

: _ULP-C  ( c -- )
    144 _US@ 8192 < IF _UA-LPOOL _UB 144 _US@ + C! 1 144 _US+ ELSE DROP UERR-LIMIT _UL-FAIL THEN ;
: _ULP-S  ( a u -- )
    DUP 144 _US@ + 8192 > IF 2DROP UERR-LIMIT _UL-FAIL EXIT THEN
    DUP >R _UA-LPOOL _UB 144 _US@ + SWAP MOVE R> 144 _US+ ;
: _ULP-U  ( u -- )
    _UA-TEMP _UB 64 + _U-U>STR _UA-TEMP _UB 64 + SWAP _ULP-S ;
: _ULP-N  ( n -- )
    DUP 0< IF [CHAR] - _ULP-C NEGATE THEN _ULP-U ;
: _ULP-COPY  ( off len -- )
    DUP 144 _US@ + 8192 > IF 2DROP UERR-LIMIT _UL-FAIL EXIT THEN
    >R _UA-LPOOL _UB + _UA-LPOOL _UB 144 _US@ + R@ MOVE R> 144 _US+ ;

: _ULL-C  ( c -- )
    146 _US@ 2048 < IF _UA-LLET _UB 146 _US@ + C! 1 146 _US+ ELSE DROP UERR-LIMIT _UL-FAIL THEN ;
: _ULL-S  ( a u -- )
    DUP 146 _US@ + 2048 > IF 2DROP UERR-LIMIT _UL-FAIL EXIT THEN
    DUP >R _UA-LLET _UB 146 _US@ + SWAP MOVE R> 146 _US+ ;

: _ULO-C  ( c -- )
    145 _US@ 4096 < IF _UA-LOUT _UB 145 _US@ + C! 1 145 _US+ ELSE DROP UERR-LIMIT _UL-FAIL THEN ;
: _ULO-S  ( a u -- )
    DUP 145 _US@ + 4096 > IF 2DROP UERR-LIMIT _UL-FAIL EXIT THEN
    DUP >R _UA-LOUT _UB 145 _US@ + SWAP MOVE R> 145 _US+ ;
: _ULO-U  ( u -- )
    _UA-TEMP _UB 64 + _U-U>STR _UA-TEMP _UB 64 + SWAP _ULO-S ;

: _UL-LOWER  ( c -- c' )
    DUP [CHAR] A >= OVER [CHAR] Z <= AND IF 32 + THEN ;

: _UL-SYM-CHAR  ( c -- c' )
    _UL-LOWER
    DUP [CHAR] a >= OVER [CHAR] z <= AND IF EXIT THEN
    DUP [CHAR] 0 >= OVER [CHAR] 9 <= AND IF EXIT THEN
    DUP [CHAR] - = OVER [CHAR] _ = OR OVER [CHAR] ? = OR OVER [CHAR] ! = OR IF EXIT THEN
    DROP [CHAR] _ ;

: _UL-IS-ALPHA?  ( c -- flag )
    _UL-LOWER DUP [CHAR] a >= OVER [CHAR] z <= AND SWAP [CHAR] _ = OR ;

: _ULP-SYM  ( a u -- )
    160 _US! 159 _US!
    160 _US@ 0= IF S" f_anon" _ULP-S EXIT THEN
    159 _US@ C@ _UL-IS-ALPHA? 0= IF S" f_" _ULP-S THEN
    160 _US@ 0 ?DO 159 _US@ I + C@ _UL-SYM-CHAR _ULP-C LOOP ;

: _ULO-SYM  ( a u -- )
    160 _US! 159 _US!
    160 _US@ 0= IF S" f_anon" _ULO-S EXIT THEN
    159 _US@ C@ _UL-IS-ALPHA? 0= IF S" f_" _ULO-S THEN
    160 _US@ 0 ?DO 159 _US@ I + C@ _UL-SYM-CHAR _ULO-C LOOP ;

: _ULS-IT   ( i -- a )         24 * _UA-LSTK _UB + ;
: _ULR-IT   ( i -- a )         24 * _UA-LRSTK _UB + ;
: _ULC-IT   ( i -- a )         80 * _UA-LCTL _UB + ;
: _ULSV-IT  ( i -- a )         24 * _UA-LSV _UB + ;
: _ULEX-IT  ( i -- a )         48 * _UA-LEX _UB + ;

: _ULS-PUSH  ( off len fl -- )
    147 _US@ 32 >= IF 2DROP DROP UERR-LIMIT _UL-FAIL EXIT THEN
    147 _US@ _ULS-IT >R R@ 16 + ! R@ 8 + ! R> !  1 147 _US+ ;
: _ULS-POP   ( -- off len fl )
    147 _US@ 0= IF UERR-KIND _UL-FAIL 0 0 0 EXIT THEN
    -1 147 _US+  147 _US@ _ULS-IT >R R@ @ R@ 8 + @ R> 16 + @ ;

: _ULR-PUSH  ( off len fl -- )
    148 _US@ 12 >= IF 2DROP DROP UERR-LIMIT _UL-FAIL EXIT THEN
    148 _US@ _ULR-IT >R R@ 16 + ! R@ 8 + ! R> !  1 148 _US+ ;
: _ULR-POP   ( -- off len fl )
    148 _US@ 0= IF UERR-KIND _UL-FAIL 0 0 0 EXIT THEN
    -1 148 _US+  148 _US@ _ULR-IT >R R@ @ R@ 8 + @ R> 16 + @ ;

\ Hoist compound expression at stack slot `idx` into a `let*` temp `vK`
: _UL-HOIST  ( idx -- )
    _ULS-IT 161 _US!
    161 _US@ 16 + @ 1 AND 0= IF EXIT THEN
    144 _US@ 162 _US!
    [CHAR] v _ULP-C  152 _US@ _ULP-U  1 152 _US+
    144 _US@ 162 _US@ - 163 _US!
    153 _US@ IF EXIT THEN
    146 _US@ 0> IF 32 _ULL-C THEN
    [CHAR] ( _ULL-C
    _UA-LPOOL _UB 162 _US@ + 163 _US@ _ULL-S
    32 _ULL-C
    _UA-LPOOL _UB 161 _US@ @ + 161 _US@ 8 + @ _ULL-S
    [CHAR] ) _ULL-C
    162 _US@ 161 _US@ !
    163 _US@ 161 _US@ 8 + !
    161 _US@ 16 + @ 1 INVERT AND 161 _US@ 16 + ! ;

\ Wrap `(off len fl)` with any `let*` bindings in `_UA-LLET[let-start .. llet_u)`
: _UL-WRAP-LET  ( off len fl let-start -- off' len' fl' )
    161 _US! 164 _US! 163 _US! 162 _US!
    146 _US@ 161 _US@ <= IF 162 _US@ 163 _US@ 164 _US@ EXIT THEN
    144 _US@ >R
    S" (let* (" _ULP-S
    _UA-LLET _UB 161 _US@ +  146 _US@ 161 _US@ -
    DUP 0> IF OVER C@ 32 = IF 1 - SWAP 1 + SWAP THEN THEN
    _ULP-S
    S" ) " _ULP-S
    162 _US@ 163 _US@ _ULP-COPY
    [CHAR] ) _ULP-C
    161 _US@ 146 _US!
    R@ 144 _US@ R> - 164 _US@ 1 OR ;

: _UL-PUSH-LIT  ( a u fl -- )
    >R 144 _US@ >R _ULP-S R@ 144 _US@ R> - R> _ULS-PUSH ;

: _UL-UNARY  ( op-a op-u out-fl -- )
    161 _US! 160 _US! 159 _US!
    _ULS-POP DROP 163 _US! 162 _US!  153 _US@ IF EXIT THEN
    144 _US@ >R
    [CHAR] ( _ULP-C  159 _US@ 160 _US@ _ULP-S  32 _ULP-C
    162 _US@ 163 _US@ _ULP-COPY  [CHAR] ) _ULP-C
    R@ 144 _US@ R> - 161 _US@ 1 OR _ULS-PUSH ;

: _UL-UNARY-CONST  ( op-a op-u c-a c-u out-fl -- )
    165 _US! 164 _US! 163 _US! 160 _US! 159 _US!
    _ULS-POP DROP 162 _US! 161 _US!  153 _US@ IF EXIT THEN
    144 _US@ >R
    [CHAR] ( _ULP-C  159 _US@ 160 _US@ _ULP-S  32 _ULP-C
    161 _US@ 162 _US@ _ULP-COPY  32 _ULP-C
    163 _US@ 164 _US@ _ULP-S  [CHAR] ) _ULP-C
    R@ 144 _US@ R> - 165 _US@ 1 OR _ULS-PUSH ;

: _UL-BINARY  ( op-a op-u out-fl -- )
    161 _US! 160 _US! 159 _US!
    _ULS-POP DROP 165 _US! 164 _US!
    _ULS-POP DROP 163 _US! 162 _US!  153 _US@ IF EXIT THEN
    144 _US@ >R
    [CHAR] ( _ULP-C  159 _US@ 160 _US@ _ULP-S  32 _ULP-C
    162 _US@ 163 _US@ _ULP-COPY  32 _ULP-C
    164 _US@ 165 _US@ _ULP-COPY  [CHAR] ) _ULP-C
    R@ 144 _US@ R> - 161 _US@ 1 OR _ULS-PUSH ;

: _UL-WRAP-NOT  ( -- )
    S" not" 2 _UL-UNARY ;

: _UL-TO-BOOL  ( off len fl -- off' len' )
    DUP 2 AND 0<> IF DROP EXIT THEN
    1 AND 0<> IF
        \ Hoist compound cond into outer let* before converting to bool
        1 _ULS-PUSH  147 _US@ 1 - _UL-HOIST  _ULS-POP DROP
    THEN
    163 _US! 162 _US!
    144 _US@ >R
    S" (and " _ULP-S  162 _US@ 163 _US@ _ULP-COPY
    S"  (not (= " _ULP-S  162 _US@ 163 _US@ _ULP-COPY  S"  0)))" _ULP-S
    R@ 144 _US@ R> - ;

: _UL-CALL-WORD  ( wid0 -- )
    DUP _UW-WFL@ UWF-LM1-OK AND 0= OVER _UW-BLEN@ 0= OR IF DROP UERR-KIND _UL-FAIL EXIT THEN
    DUP _UE-NOUT1 1 > IF DROP UERR-KIND _UL-FAIL EXIT THEN
    166 _US!
    166 _US@ _UE-NIN 167 _US!
    147 _US@ 167 _US@ < IF UERR-KIND _UL-FAIL EXIT THEN
    147 _US@ 167 _US@ - 168 _US!
    144 _US@ >R
    [CHAR] ( _ULP-C  166 _US@ _UE-ENTRY COUNT _ULP-SYM
    167 _US@ 0 ?DO
        32 _ULP-C
        168 _US@ I + _ULS-IT DUP @ SWAP 8 + @ _ULP-COPY
    LOOP
    [CHAR] ) _ULP-C
    168 _US@ 147 _US!
    R@ 144 _US@ R> -
    166 _US@ _UE-NOUT1 1 = IF 1 _ULS-PUSH ELSE 2DROP THEN ;

: _UL-OP-IF  ( -- )
    149 _US@ 8 >= IF UERR-LIMIT _UL-FAIL EXIT THEN
    _ULS-POP _UL-TO-BOOL 163 _US! 162 _US!  153 _US@ IF EXIT THEN
    150 _US@ 147 _US@ + 128 > IF UERR-LIMIT _UL-FAIL EXIT THEN
    149 _US@ _ULC-IT 161 _US!
    162 _US@ 161 _US@ !
    163 _US@ 161 _US@ 8 + !
    150 _US@ 161 _US@ 16 + !
    147 _US@ 161 _US@ 24 + !
    147 _US@ 0 ?DO
        I _ULS-IT  150 _US@ I + _ULSV-IT  24 MOVE
    LOOP
    147 _US@ 150 _US+
    146 _US@ 161 _US@ 32 + !
    0 161 _US@ 64 + !
    0 161 _US@ 72 + !
    1 149 _US+ ;

: _UL-OP-ELSE  ( -- )
    149 _US@ 0= IF UERR-KIND _UL-FAIL EXIT THEN
    149 _US@ 1 - _ULC-IT 169 _US!
    169 _US@ 64 + @ 0<> IF UERR-KIND _UL-FAIL EXIT THEN
    147 _US@ 0> IF
        _ULS-POP  169 _US@ 32 + @ _UL-WRAP-LET
    ELSE
        169 _US@ 32 + @ 146 _US!  0 0 0
    THEN
    169 _US@ 56 + !  169 _US@ 48 + !  169 _US@ 40 + !
    169 _US@ 24 + @ 147 _US!
    169 _US@ 24 + @ 0 ?DO
        169 _US@ 16 + @ I + _ULSV-IT  I _ULS-IT  24 MOVE
    LOOP
    146 _US@ 169 _US@ 32 + !
    -1 169 _US@ 64 + ! ;

: _UL-EMIT-IF  ( c-off c-len t-off t-len e-off e-len -- off len fl )
    175 _US! 174 _US! 173 _US! 172 _US! 171 _US! 170 _US!
    144 _US@ >R
    S" (if " _ULP-S
    170 _US@ 171 _US@ _ULP-COPY  32 _ULP-C
    172 _US@ 173 _US@ _ULP-COPY  32 _ULP-C
    174 _US@ 175 _US@ _ULP-COPY  [CHAR] ) _ULP-C
    R@ 144 _US@ R> - 1 ;

: _UL-OP-EXIT  ( -- )
    149 _US@ 0= IF EXIT THEN
    149 _US@ 1 - _ULC-IT 169 _US!
    169 _US@ 64 + @ 0<> IF UERR-KIND _UL-FAIL EXIT THEN
    147 _US@ 0> IF
        _ULS-POP  169 _US@ 32 + @ _UL-WRAP-LET
    ELSE
        169 _US@ 32 + @ 146 _US!  0 0 0
    THEN
    169 _US@ 56 + !  169 _US@ 48 + !  169 _US@ 40 + !
    -1 169 _US@ 72 + ! ;

: _UL-OP-THEN  ( -- )
    149 _US@ 0= IF UERR-KIND _UL-FAIL EXIT THEN
    -1 149 _US+  149 _US@ _ULC-IT 169 _US!
    169 _US@ 72 + @ 0<> IF
        \ Early EXIT in THEN branch: restore pre-IF stack and record outer wrapper
        151 _US@ 8 >= IF UERR-LIMIT _UL-FAIL EXIT THEN
        169 _US@ 24 + @ 147 _US!
        169 _US@ 24 + @ 0 ?DO
            169 _US@ 16 + @ I + _ULSV-IT  I _ULS-IT  24 MOVE
        LOOP
        169 _US@ 16 + @ 150 _US!
        151 _US@ _ULEX-IT >R
        169 _US@ @      R@ !
        169 _US@ 8 + @  R@ 8 + !
        169 _US@ 40 + @ R@ 16 + !
        169 _US@ 48 + @ R@ 24 + !
        146 _US@        R> 32 + !
        1 151 _US+ EXIT
    THEN
    169 _US@ 64 + @ IF
        \ IF ... ELSE ... THEN
        147 _US@ 0> IF
            _ULS-POP  169 _US@ 32 + @ _UL-WRAP-LET
            DROP 165 _US! 164 _US!
            169 _US@ @  169 _US@ 8 + @
            169 _US@ 40 + @  169 _US@ 48 + @
            164 _US@ 165 _US@ _UL-EMIT-IF  _ULS-PUSH
        ELSE
            169 _US@ 32 + @ 146 _US!
        THEN
    ELSE
        \ IF ... THEN (no ELSE): implicit else is saved TOS from pre-IF stack
        147 _US@ 0> IF
            _ULS-POP  169 _US@ 32 + @ _UL-WRAP-LET
            DROP 165 _US! 164 _US!
            169 _US@ @  169 _US@ 8 + @
            164 _US@ 165 _US@
            169 _US@ 24 + @ 0> IF
                169 _US@ 16 + @ 169 _US@ 24 + @ 1 - + _ULSV-IT DUP @ SWAP 8 + @
            ELSE
                144 _US@ S" nil" _ULP-S 3
            THEN
            _UL-EMIT-IF  _ULS-PUSH
        ELSE
            169 _US@ 32 + @ 146 _US!
        THEN
    THEN
    169 _US@ 16 + @ 150 _US! ;

: _UL-DO-SHUF  ( idx -- )
    CASE
        0 OF \ DUP
            147 _US@ 1 < IF UERR-KIND _UL-FAIL EXIT THEN
            147 _US@ 1 - _UL-HOIST
            147 _US@ 1 - _ULS-IT _UV-LD _ULS-PUSH
        ENDOF
        1 OF _ULS-POP DROP 2DROP ENDOF                                            \ DROP
        2 OF _ULS-POP 1 _UT-BUF _UV-ST _ULS-POP 0 _UT-BUF _UV-ST
             1 _UT-BUF _UV-LD _ULS-PUSH 0 _UT-BUF _UV-LD _ULS-PUSH ENDOF          \ SWAP
        3 OF \ OVER
            147 _US@ 2 < IF UERR-KIND _UL-FAIL EXIT THEN
            147 _US@ 2 - _UL-HOIST
            147 _US@ 2 - _ULS-IT _UV-LD _ULS-PUSH
        ENDOF
        4 OF _ULS-POP 0 _UT-BUF _UV-ST _ULS-POP DROP 2DROP
             0 _UT-BUF _UV-LD _ULS-PUSH ENDOF                                     \ NIP
        5 OF \ TUCK
            147 _US@ 2 < IF UERR-KIND _UL-FAIL EXIT THEN
            147 _US@ 1 - _UL-HOIST
            _ULS-POP 1 _UT-BUF _UV-ST _ULS-POP 0 _UT-BUF _UV-ST
            1 _UT-BUF _UV-LD _ULS-PUSH 0 _UT-BUF _UV-LD _ULS-PUSH 1 _UT-BUF _UV-LD _ULS-PUSH
        ENDOF
        6 OF _ULS-POP 2 _UT-BUF _UV-ST _ULS-POP 1 _UT-BUF _UV-ST _ULS-POP 0 _UT-BUF _UV-ST
             1 _UT-BUF _UV-LD _ULS-PUSH 2 _UT-BUF _UV-LD _ULS-PUSH 0 _UT-BUF _UV-LD _ULS-PUSH ENDOF
        7 OF _ULS-POP 2 _UT-BUF _UV-ST _ULS-POP 1 _UT-BUF _UV-ST _ULS-POP 0 _UT-BUF _UV-ST
             2 _UT-BUF _UV-LD _ULS-PUSH 0 _UT-BUF _UV-LD _ULS-PUSH 1 _UT-BUF _UV-LD _ULS-PUSH ENDOF
        8 OF \ 2DUP
            147 _US@ 2 < IF UERR-KIND _UL-FAIL EXIT THEN
            147 _US@ 2 - _UL-HOIST  147 _US@ 1 - _UL-HOIST
            147 _US@ 2 - _ULS-IT _UV-LD _ULS-PUSH
            147 _US@ 2 - _ULS-IT _UV-LD _ULS-PUSH
        ENDOF
        9 OF _ULS-POP DROP 2DROP _ULS-POP DROP 2DROP ENDOF                        \ 2DROP
       10 OF _ULS-POP _ULR-PUSH ENDOF                                             \ >R
       11 OF _ULR-POP _ULS-PUSH ENDOF                                             \ R>
       12 OF
            148 _US@ 1 < IF UERR-KIND _UL-FAIL EXIT THEN
            148 _US@ 1 - _ULR-IT _UV-LD _ULS-PUSH
       ENDOF
    ENDCASE ;

: _UL-DO-ARITH  ( idx -- )
    CASE
         0 OF S" +"   0 _UL-BINARY ENDOF
         1 OF S" -"   0 _UL-BINARY ENDOF
         2 OF S" *"   0 _UL-BINARY ENDOF
         3 OF S" /"   0 _UL-BINARY ENDOF
         4 OF S" mod" 0 _UL-BINARY ENDOF
         5 OF S" +" S" 1" 0 _UL-UNARY-CONST ENDOF                                 \ 1+
         6 OF S" -" S" 1" 0 _UL-UNARY-CONST ENDOF                                 \ 1-
         7 OF S" *" S" 2" 0 _UL-UNARY-CONST ENDOF                                 \ 2*
         8 OF S" /" S" 2" 0 _UL-UNARY-CONST ENDOF                                 \ 2/
         9 OF                                                                     \ NEGATE
            _ULS-POP DROP 163 _US! 162 _US!  153 _US@ IF EXIT THEN
            144 _US@ >R S" (- 0 " _ULP-S 162 _US@ 163 _US@ _ULP-COPY [CHAR] ) _ULP-C
            R@ 144 _US@ R> - 1 _ULS-PUSH
         ENDOF
        10 OF                                                                     \ ABS
            147 _US@ 1 < IF UERR-KIND _UL-FAIL EXIT THEN
            147 _US@ 1 - _UL-HOIST  _ULS-POP DROP 163 _US! 162 _US!
            144 _US@ >R S" (if (< " _ULP-S 162 _US@ 163 _US@ _ULP-COPY
            S"  0) (- 0 " _ULP-S 162 _US@ 163 _US@ _ULP-COPY
            S" ) " _ULP-S 162 _US@ 163 _US@ _ULP-COPY [CHAR] ) _ULP-C
            R@ 144 _US@ R> - 1 _ULS-PUSH
        ENDOF
        11 OF S" ="  2 _UL-BINARY ENDOF
        12 OF S" ="  2 _UL-BINARY _UL-WRAP-NOT ENDOF                              \ <>
        13 OF S" <"  2 _UL-BINARY ENDOF
        14 OF S" >"  2 _UL-BINARY ENDOF
        15 OF S" <=" 2 _UL-BINARY ENDOF
        16 OF S" >=" 2 _UL-BINARY ENDOF
        17 OF S" =" S" 0" 2 _UL-UNARY-CONST ENDOF                                 \ 0=
        18 OF S" =" S" 0" 2 _UL-UNARY-CONST _UL-WRAP-NOT ENDOF                    \ 0<>
        19 OF S" <" S" 0" 2 _UL-UNARY-CONST ENDOF                                 \ 0<
        20 OF S" >" S" 0" 2 _UL-UNARY-CONST ENDOF                                 \ 0>
        21 OF S" and" 2 _UL-BINARY ENDOF
        22 OF S" or"  2 _UL-BINARY ENDOF
        23 OF                                                                     \ MIN
            147 _US@ 2 < IF UERR-KIND _UL-FAIL EXIT THEN
            147 _US@ 2 - _UL-HOIST  147 _US@ 1 - _UL-HOIST
            _ULS-POP DROP 165 _US! 164 _US!  _ULS-POP DROP 163 _US! 162 _US!
            144 _US@ >R S" (if (< " _ULP-S 162 _US@ 163 _US@ _ULP-COPY 32 _ULP-C
            164 _US@ 165 _US@ _ULP-COPY S" ) " _ULP-S
            162 _US@ 163 _US@ _ULP-COPY 32 _ULP-C 164 _US@ 165 _US@ _ULP-COPY [CHAR] ) _ULP-C
            R@ 144 _US@ R> - 1 _ULS-PUSH
        ENDOF
        24 OF                                                                     \ MAX
            147 _US@ 2 < IF UERR-KIND _UL-FAIL EXIT THEN
            147 _US@ 2 - _UL-HOIST  147 _US@ 1 - _UL-HOIST
            _ULS-POP DROP 165 _US! 164 _US!  _ULS-POP DROP 163 _US! 162 _US!
            144 _US@ >R S" (if (> " _ULP-S 162 _US@ 163 _US@ _ULP-COPY 32 _ULP-C
            164 _US@ 165 _US@ _ULP-COPY S" ) " _ULP-S
            162 _US@ 163 _US@ _ULP-COPY 32 _ULP-C 164 _US@ 165 _US@ _ULP-COPY [CHAR] ) _ULP-C
            R@ 144 _US@ R> - 1 _ULS-PUSH
        ENDOF
        25 OF                                                                     \ WITHIN
            147 _US@ 3 < IF UERR-KIND _UL-FAIL EXIT THEN
            147 _US@ 3 - _UL-HOIST
            _ULS-POP DROP 167 _US! 166 _US!
            _ULS-POP DROP 165 _US! 164 _US!
            _ULS-POP DROP 163 _US! 162 _US!
            144 _US@ >R S" (and (>= " _ULP-S 162 _US@ 163 _US@ _ULP-COPY 32 _ULP-C
            164 _US@ 165 _US@ _ULP-COPY S" ) (< " _ULP-S
            162 _US@ 163 _US@ _ULP-COPY 32 _ULP-C 166 _US@ 167 _US@ _ULP-COPY S" ))" _ULP-S
            R@ 144 _US@ R> - 3 _ULS-PUSH
        ENDOF
    ENDCASE ;

: _ULB-NEXT  ( -- a u )
    156 _US@ 157 _US@ 158 _US@ _U-NEXT-WS 158 _US! ;

: _ULB-SKIP-NL  ( -- )
    BEGIN 158 _US@ 157 _US@ < WHILE
        156 _US@ 158 _US@ + C@ 10 = IF 1 158 _US+ EXIT THEN  1 158 _US+
    REPEAT ;

: _UL-SCAN-BRACE  ( -- sa sl ok )
    158 _US@ 162 _US!  1 163 _US!
    BEGIN
        158 _US@ 164 _US!
        _ULB-NEXT DUP 0<> WHILE
        OVER C@ [CHAR] \ = IF 2DROP _ULB-SKIP-NL ELSE
        2DUP S" (" _U-STR= IF
            2DROP 156 _US@ 157 _US@ 158 _US@ 1 - _U-SCAN-PAREN DROP 158 _US! 2DROP
        ELSE 2DUP S" {" _U-STR= IF 2DROP 1 163 _US+
        ELSE 2DUP S" }" _U-STR= IF
            2DROP -1 163 _US+
            163 _US@ 0= IF 156 _US@ 162 _US@ +  164 _US@ 162 _US@ -  -1 EXIT THEN
        ELSE 2DROP THEN THEN THEN THEN
    REPEAT 2DROP 0 0 0 ;

DEFER _UL-STEP-SLICE-D  ( a u -- )

: _UL-DO-OBJ-CTL  ( idx -- )
    CASE
         0 OF S" t" 2 _UL-PUSH-LIT ENDOF                                          \ TRUE
         1 OF S" nil" 2 _UL-PUSH-LIT ENDOF                                        \ FALSE
         2 OF S" nil" 0 _UL-PUSH-LIT ENDOF                                        \ OBJ-NIL
         3 OF S" t" 2 _UL-PUSH-LIT ENDOF                                          \ OBJ-T
         4 OF S" cons" 0 _UL-BINARY  S" 0" 4 _UL-PUSH-LIT ENDOF                   \ OBJ-CONS
         5 OF S" car"  0 _UL-UNARY   S" 0" 4 _UL-PUSH-LIT ENDOF                   \ OBJ-CAR
         6 OF S" cdr"  0 _UL-UNARY   S" 0" 4 _UL-PUSH-LIT ENDOF                   \ OBJ-CDR
         7 OF S" 0" 4 _UL-PUSH-LIT ENDOF                                          \ INT>OBJ
         8 OF S" 0" 4 _UL-PUSH-LIT ENDOF                                          \ OBJ>INT
         9 OF S" 0" 4 _UL-PUSH-LIT ENDOF                                          \ OBJ>REF
        10 OF _ULS-POP DROP 2DROP ENDOF                                           \ THROW
        11 OF _UL-OP-IF ENDOF                                                     \ IF
        12 OF _UL-OP-ELSE ENDOF                                                   \ ELSE
        13 OF _UL-OP-THEN ENDOF                                                   \ THEN
        14 OF _UL-OP-EXIT ENDOF                                                   \ EXIT
        15 OF 154 _US@ _UL-CALL-WORD ENDOF                                        \ RECURSE
        16 OF                                                                     \ W'
            _ULB-NEXT DUP 0= IF 2DROP UERR-KIND _UL-FAIL EXIT THEN
            _UE-FIND 0= IF DROP UERR-KIND _UL-FAIL EXIT THEN
            0 8 _ULS-PUSH
        ENDOF
        17 OF                                                                     \ {
            _UL-SCAN-BRACE 0= IF 2DROP UERR-KIND _UL-FAIL EXIT THEN
            16 _ULS-PUSH
        ENDOF
        18 OF                                                                     \ CALL
            _ULS-POP DUP 8 AND 0<> IF DROP DROP _UL-CALL-WORD EXIT THEN
            16 AND 0<> IF
                156 _US@ >R 157 _US@ >R 158 _US@ >R
                _UL-STEP-SLICE-D
                R> 158 _US! R> 157 _US! R> 156 _US! EXIT
            THEN
            2DROP UERR-KIND _UL-FAIL
        ENDOF
    ENDCASE ;

: _UL-STEP-TOK  ( a u -- )
    160 _US! 159 _US!
    159 _US@ C@ [CHAR] \ = IF _ULB-SKIP-NL EXIT THEN
    159 _US@ 160 _US@ S" (" _U-STR= IF
        156 _US@ 157 _US@ 158 _US@ 1 - _U-SCAN-PAREN DROP 158 _US! 2DROP EXIT
    THEN
    159 _US@ C@ DUP [CHAR] 0 >= OVER [CHAR] 9 <= AND SWAP [CHAR] - = OR IF
        159 _US@ 160 _US@ _U-PARSE-NUM IF
            144 _US@ >R _ULP-N R@ 144 _US@ R> - 0 _ULS-PUSH EXIT
        THEN DROP
    THEN
    159 _US@ 160 _US@
    S" DUP DROP SWAP OVER NIP TUCK ROT -ROT 2DUP 2DROP >R R> R@"
    _U-LIST-IDX DUP 0 >= IF _UL-DO-SHUF EXIT THEN DROP
    159 _US@ 160 _US@
    S" + - * / MOD 1+ 1- 2* 2/ NEGATE ABS = <> < > <= >= 0= 0<> 0< 0> AND OR MIN MAX WITHIN"
    _U-LIST-IDX DUP 0 >= IF _UL-DO-ARITH EXIT THEN DROP
    159 _US@ 160 _US@
    S" TRUE FALSE OBJ-NIL OBJ-T OBJ-CONS OBJ-CAR OBJ-CDR INT>OBJ OBJ>INT OBJ>REF THROW IF ELSE THEN EXIT RECURSE W' { CALL"
    _U-LIST-IDX DUP 0 >= IF _UL-DO-OBJ-CTL EXIT THEN DROP
    159 _US@ 160 _US@ _UE-FIND IF _UL-CALL-WORD EXIT THEN DROP
    UERR-KIND _UL-FAIL ;

: _UL-STEP-SLICE  ( a u -- )
    157 _US! 156 _US! 0 158 _US!
    BEGIN _ULB-NEXT DUP 0<> WHILE
        _UL-STEP-TOK
        153 _US@ IF EXIT THEN
    REPEAT 2DROP ;

' _UL-STEP-SLICE IS _UL-STEP-SLICE-D

: _UL-EMIT-DEFUN  ( wid0 -- )
    DUP _UW-WFL@ UWF-LM1-OK AND 0= IF DROP UERR-KIND _UL-FAIL EXIT THEN
    DUP _UW-BLEN@ 0= IF DROP UERR-KIND _UL-FAIL EXIT THEN
    DUP _UE-NOUT1 1 > IF DROP UERR-KIND _UL-FAIL EXIT THEN
    154 _US!
    0 144 _US!  0 146 _US!  0 147 _US!  0 148 _US!
    0 149 _US!  0 150 _US!  0 151 _US!  0 152 _US!
    \ Push parameter symbols p0 .. p{nin-1}
    154 _US@ _UE-NIN 0 ?DO
        144 _US@ 162 _US!  [CHAR] p _ULP-C  I _ULP-U
        162 _US@ 144 _US@ 162 _US@ - 0 _ULS-PUSH
    LOOP
    154 _US@ _UW-BOFF@ _UA-BODY _UB +  154 _US@ _UW-BLEN@  _UL-STEP-SLICE
    153 _US@ IF EXIT THEN
    149 _US@ 0<> 148 _US@ 0<> OR 147 _US@ 1 > OR IF UERR-KIND _UL-FAIL EXIT THEN
    147 _US@ 0> IF _ULS-POP ELSE 144 _US@ S" nil" _ULP-S 3 0 THEN
    \ Unwind any early-exit IF wrappers from innermost to outermost
    BEGIN 151 _US@ 0> WHILE
        -1 151 _US+  151 _US@ _ULEX-IT 169 _US!
        169 _US@ 32 + @ _UL-WRAP-LET
        DROP 165 _US! 164 _US!
        169 _US@ @ 169 _US@ 8 + @ 169 _US@ 16 + @ 169 _US@ 24 + @
        164 _US@ 165 _US@ _UL-EMIT-IF
    REPEAT
    0 _UL-WRAP-LET
    DROP 163 _US! 162 _US!
    153 _US@ IF EXIT THEN
    S" (defun " _ULO-S  154 _US@ _UE-ENTRY COUNT _ULO-SYM  S"  (" _ULO-S
    154 _US@ _UE-NIN 0 ?DO
        I 0> IF 32 _ULO-C THEN  [CHAR] p _ULO-C  I _ULO-U
    LOOP
    S" ) " _ULO-S
    _UA-LPOOL _UB 162 _US@ + 163 _US@ _ULO-S
    [CHAR] ) _ULO-C ;

: UROKO-EMIT-LISP  ( wid -- a u err )
    _U-INIT
    DUP 1 < OVER 2 _US@ > OR IF DROP 0 0 UERR-KIND EXIT THEN
    0 145 _US!  0 153 _US!
    1 - _UL-EMIT-DEFUN
    153 _US@ IF 0 0 153 _US@ EXIT THEN
    _UA-LOUT _UB  145 _US@  UERR-NONE ;

: _UL-DEP-HAS?  ( wid0 -- flag )
    160 _US!
    155 _US@ 0 ?DO
        I CELLS _UA-LDEP _UB + @ 160 _US@ = IF -1 UNLOOP EXIT THEN
    LOOP 0 ;

: _UL-DEP-ADD  ( wid0 -- )
    DUP _UL-DEP-HAS? IF DROP EXIT THEN
    155 _US@ 32 >= IF DROP UERR-LIMIT _UL-FAIL EXIT THEN
    155 _US@ CELLS _UA-LDEP _UB + !  1 155 _US+ ;

: _UL-SCAN-DEPS  ( wid0 -- )
    DUP _UW-BOFF@ _UA-BODY _UB + 156 _US!  _UW-BLEN@ 157 _US!  0 158 _US!
    BEGIN _ULB-NEXT DUP 0<> WHILE
        OVER C@ [CHAR] \ = IF 2DROP _ULB-SKIP-NL ELSE
        2DUP S" (" _U-STR= IF
            2DROP 156 _US@ 157 _US@ 158 _US@ 1 - _U-SCAN-PAREN DROP 158 _US! 2DROP
        ELSE
            2DUP S" W'" _U-STR= IF 2DROP _ULB-NEXT THEN
            DUP 0<> IF
                _UE-FIND IF
                    DUP _UW-BLEN@ 0> OVER _UW-WFL@ UWF-LM1-OK AND 0<> AND IF
                        _UL-DEP-ADD
                    ELSE DROP THEN
                ELSE DROP THEN
            ELSE 2DROP THEN
        THEN THEN
        153 _US@ IF EXIT THEN
    REPEAT 2DROP ;

: UROKO-EMIT-CLOSURE  ( wid -- a u err )
    _U-INIT
    DUP 1 < OVER 2 _US@ > OR IF DROP 0 0 UERR-KIND EXIT THEN
    1 - DUP _UW-WFL@ UWF-LM1-OK AND 0= OVER _UW-BLEN@ 0= OR IF DROP 0 0 UERR-KIND EXIT THEN
    0 145 _US!  0 153 _US!  0 155 _US!
    _UL-DEP-ADD
    0 175 _US!
    BEGIN 175 _US@ 155 _US@ < 153 _US@ 0= AND WHILE
        175 _US@ CELLS _UA-LDEP _UB + @ _UL-SCAN-DEPS
        1 175 _US+
    REPEAT
    153 _US@ IF 0 0 153 _US@ EXIT THEN
    155 _US@ 0 ?DO
        I 0> IF 10 _ULO-C THEN
        155 _US@ 1 - I - CELLS _UA-LDEP _UB + @ _UL-EMIT-DEFUN
        153 _US@ IF UNLOOP 0 0 153 _US@ EXIT THEN
    LOOP
    _UA-LOUT _UB  145 _US@  UERR-NONE ;

' UROKO-EMIT-CLOSURE IS _U-EMIT-CLOS-D

: _U-BIND-LATE  ( -- )
    S" UROKO-OWNER!"      _UE-FIND IF _U-BIND-XT ELSE DROP THEN
    S" UROKO-OWNER@"      _UE-FIND IF _U-BIND-XT ELSE DROP THEN
    S" TASK"              _UE-FIND IF _U-BIND-XT ELSE DROP THEN
    S" AWAIT"             _UE-FIND IF _U-BIND-XT ELSE DROP THEN
    S" TASK-CANCEL"       _UE-FIND IF _U-BIND-XT ELSE DROP THEN
    S" TASK-DONE?"        _UE-FIND IF _U-BIND-XT ELSE DROP THEN
    S" UROKO-TASK-ENGINE" _UE-FIND IF _U-BIND-XT ELSE DROP THEN
    S" UROKO-MACHINE!"    _UE-FIND IF _U-BIND-XT ELSE DROP THEN
    S" UROKO-MACHINE@"    _UE-FIND IF _U-BIND-XT ELSE DROP THEN
    S" UROKO-PLACE"       _UE-FIND IF _U-BIND-XT ELSE DROP THEN ;
_U-BIND-LATE
