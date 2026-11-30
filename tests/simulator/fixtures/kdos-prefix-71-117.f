\ NAMEBUF -- the name component a dirent lookup uses: up to 24 chars, one
\   past the 23 an MP64FS name holds, and a NUL after; 31 bytes in all.
VARIABLE NAMEBUF  23 ALLOT

\ PATHBUF -- 264-byte scratch for full paths including '/' separators.
\   Populated by PARSE-NAME alongside NAMEBUF.  A path is at most 256
\   chars: a counted string's 255, and the t a token form's name adds.
VARIABLE PATHBUF  256 ALLOT

\ _PATH! ( c-addr u -- )
\   Store a path: all of it, NUL after it, in PATHBUF, and its first
\   24 chars in NAMEBUF, so a name too long for MP64FS matches no entry.
\   PN-LEN is the clamped NAMEBUF length.  The path may lie in PATHBUF.
VARIABLE PN-LEN

: _PATH!  ( c-addr u -- )
    DUP 256 > ABORT" Path too long" >R  \ R: pathlen (up to 256)
    PATHBUF R@ MOVE                     \ copy full path into PATHBUF
    PATHBUF R@ + 264 R@ - 0 FILL        \ clear an older path's tail
    NAMEBUF 31 0 FILL
    R> 24 MIN PN-LEN !                  \ clamp for NAMEBUF
    PATHBUF NAMEBUF PN-LEN @ CMOVE ;

\ PARSE-NAME ( "name" -- )
\   Parse next whitespace-delimited word and store it as _PATH! does.
: PARSE-NAME  ( "name" -- )
    BL WORD COUNT _PATH! ;

\ -- Stack safety utilities --

\ NEEDS ( n -- )  abort if stack has fewer than n items
: NEEDS  ( n -- )
    DEPTH 1 - >  ABORT" Stack underflow" ;

\ ASSERT ( flag -- )  abort if flag is false
: ASSERT  ( flag -- )
    0= ABORT" Assertion failed" ;

\ ['] — use BIOS primitive (includes reloc_record for binimg support)


\ .DEPTH ( -- )  show current stack depth
: .DEPTH  ( -- )  ."  [" DEPTH . ."  deep]" ;

\ 0>= ( x -- flag )  true if x ≥ 0
: 0>=  ( x -- flag )  0< INVERT ;

