# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""KDOS loads uroko.f and runs Uroko's on-machine checker in the hosted
simulator.

``uroko.f`` declares the effects of BIOS and KDOS words in Uroko's form,
one ``EFFECT NAME ( effect )`` line to a word, and layers Uroko's kind
registry, EFFECT table, and abstract stack-effect/kind checker above
BIOS's native compiler.  ``tests/test_uroko_module.py`` runs the same
module on the BIOS in the emulator.  This file also holds the
declarations to the words that ``bios.asm`` and ``kdos.f`` define, which
is how a renamed or misspelled word shows.
"""

from __future__ import annotations

import re
from pathlib import Path

from simulator.runtime import MegaForthRuntime
from simulator.storage import HostedStorageService
from tests.token_module_cases import volume

REPOSITORY_ROOT = Path(__file__).resolve().parents[2]
KDOS = (REPOSITORY_ROOT / "kdos.f").read_bytes()
UROKO = (REPOSITORY_ROOT / "uroko.f").read_bytes()

_ENTRY_RE = re.compile(
    r'^\s*\.dq\s+\S+[^\n]*\n\s*\.db\s+(0x[0-9A-Fa-f]+|\d+)[^\n]*\n'
    r'\s*\.ascii\s+"((?:[^"\\]|\\.)*)"',
    re.MULTILINE,
)
_KDOS_DEFINITION_RE = re.compile(
    r"(?:^|\s)(?::|VARIABLE|2VARIABLE|CONSTANT|2CONSTANT|CREATE|DEFER|VALUE)\s+(\S+)",
    re.IGNORECASE,
)


def declared_names() -> list[str]:
    """The word each EFFECT line declares, in the file's order."""
    return re.findall(r"^EFFECT\s+(\S+)", UROKO.decode("utf-8"), re.MULTILINE)


def bios_names() -> set[str]:
    """Every entry in the BIOS dictionary, by its uppercased name."""
    asm = (REPOSITORY_ROOT / "bios.asm").read_text(encoding="utf-8")
    names = set()
    for flags, raw in _ENTRY_RE.findall(asm):
        name = raw.replace('\\"', '"').replace("\\\\", "\\")
        if (int(flags, 0) & 0x7F) == len(name.encode("utf-8")):
            names.add(name.upper())
    return names


def _run(lines: list[str], *, files: dict[str, bytes] | None = None) -> str:
    vol_files = {"uroko.f": UROKO}
    if files:
        vol_files.update(files)
    runtime = MegaForthRuntime(
        storage=HostedStorageService(bytearray(volume(vol_files).img))
    )
    runtime.evaluate(KDOS, source_name="kdos.f")
    mark = len(runtime.uart_output)
    for line in lines:
        runtime.evaluate(line.encode(), source_name="case")
    assert runtime.main_context.returns.snapshot() == ()
    return bytes(runtime.uart_output[mark:]).decode("latin-1")


_SHARED_RUNTIME: tuple[MegaForthRuntime, int] | None = None


def _shared_checker_runtime() -> tuple[MegaForthRuntime, int]:
    """One KDOS + uroko.f simulator instance with a 4 KiB source staging
    buffer, reused across pure UROKO-CHECK cases via UROKO-RESET."""
    global _SHARED_RUNTIME
    if _SHARED_RUNTIME is None:
        runtime = MegaForthRuntime(
            storage=HostedStorageService(bytearray(volume({"uroko.f": UROKO}).img))
        )
        runtime.evaluate(KDOS, source_name="kdos.f")
        runtime.evaluate(b"REQUIRE uroko.f\n", source_name="setup")
        mark = len(runtime.uart_output)
        runtime.evaluate(
            b'4096 ALLOCATE ABORT" alloc" DUP CONSTANT _TSRC .\n',
            source_name="setup",
        )
        buf_addr = int(bytes(runtime.uart_output[mark:]).decode("latin-1").strip())
        _SHARED_RUNTIME = (runtime, buf_addr)
    return _SHARED_RUNTIME


def _check_source(source: str, *, eval_mode: bool = False, extra: list[str] | None = None) -> list[int]:
    """Pass SOURCE into UROKO-CHECK or UROKO-EVAL and return printed ints."""
    data = source.encode("utf-8")
    runtime, buf_addr = _shared_checker_runtime()
    runtime.evaluate(b"UROKO-RESET UROKO-STRICT-OFF\n", source_name="reset")
    runtime.memory.write_bytes(buf_addr, data)
    driver = "UROKO-EVAL" if eval_mode else "UROKO-CHECK"
    mark = len(runtime.uart_output)
    runtime.evaluate(
        f"_TSRC {len(data)} {driver} . UROKO-LAST-ERR .\n".encode(),
        source_name="case",
    )
    if extra:
        for line in extra:
            runtime.evaluate((line + "\n").encode(), source_name="extra")
    assert runtime.main_context.returns.snapshot() == ()
    return [int(tok) for tok in bytes(runtime.uart_output[mark:]).decode("latin-1").split()]


def test_every_declaration_names_a_bios_or_kdos_word() -> None:
    kdos_names = {
        name.upper() for name in _KDOS_DEFINITION_RE.findall(KDOS.decode("utf-8"))
    }
    names = declared_names()
    assert len(names) == len(set(names))
    assert [name for name in names
            if name.upper() not in bios_names() | kdos_names] == []


def test_kdos_loads_uroko_and_its_declarations_leave_the_stack_alone() -> None:
    output = _run([
        "7",
        "REQUIRE uroko.f",
        "MODULE? uroko.f .",
        "DEPTH . .",
        ": UROKO-AFTER  11 ;",
        "UROKO-AFTER .",
        "REQUIRE uroko.f",
        "DEPTH .",
    ])

    # Loaded once, with the 7 below it untouched; a second REQUIRE reads
    # nothing, and later definitions compile as before.
    assert " ".join(output.split()) == "-1 1 7 11 0"


def test_base_effect_declarations_populate_on_machine_table() -> None:
    output = _run([
        "REQUIRE uroko.f",
        'S" COMPARE" UROKO-EFFECT? . . .',
        'S" COUNT" UROKO-EFFECT? . . .',
        'S" ALLOCATE" UROKO-EFFECT? . . .',
        'S" TERMSIZE" UROKO-EFFECT? . . .',
        'S" _RELOC-COUNT" UROKO-EFFECT? . . .',
        'S" NO-SUCH-WORD" UROKO-EFFECT? . . .',
        "UROKO-FINDINGS .",
    ])
    # Stack printed TOS first: found out in
    assert " ".join(output.split()) == (
        "-1 1 4 "   # COMPARE: 4 -- 1
        "-1 2 1 "   # COUNT:   1 -- 2
        "-1 2 1 "   # ALLOCATE: 1 -- 2
        "-1 2 0 "   # TERMSIZE: 0 -- 2
        "-1 1 0 "   # _RELOC-COUNT: 0 -- 1
        "0 0 0 "    # missing
        "0"         # zero load findings
    )


def test_kind_registry_refinement_and_parametric_kinds() -> None:
    output = _run([
        "REQUIRE uroko.f",
        "UK-STRUCT UK-ADDR UROKO-REFINES? .",
        "UK-RECORD UK-REF UROKO-REFINES? .",
        "UK-RECORD UK-TAGGED UROKO-REFINES? .",
        "UK-HANDLE UK-ADDR UROKO-REFINES? .",
        "UK-HANDLE UK-REF UROKO-REFINES? .",
        "UROKO-KIND port struct",
        "UROKO-KIND concept record",
        'S" concept" UROKO-KIND? . DUP UK-REF UROKO-REFINES? . UK-ADDR UROKO-REFINES? .',
        'S" port" UROKO-KIND? . UK-ADDR UROKO-REFINES? .',
        "UROKO-FINDINGS .",
        # Malformed kind declaration records UERR-DECL (1)
        "UROKO-KIND bad gadget",
        "UROKO-FINDINGS . UROKO-LAST-ERR .",
    ])
    assert " ".join(output.split()) == (
        "-1 -1 -1 0 0 "
        "-1 -1 0 "
        "-1 -1 "
        "0 "
        "1 1"
    )


def test_interactive_u_colon_checks_and_compiles_natively() -> None:
    output = _run([
        "REQUIRE uroko.f",
        "U: 3DUP ( a b c -- a b c a b c ) DUP 2OVER ROT ;",
        "U: PICKY ( n: n -- n': n ) DUP 0< IF NEGATE ELSE 1+ THEN ;",
        "UROKO-FINDINGS .",
        "1 2 3 3DUP . . . . . .",
        "-5 PICKY . 5 PICKY .",
        # Bad stack comment is caught and not compiled
        "U: SHORT ( a b c -- ) DROP DROP ;",
        "UROKO-FINDINGS . UROKO-LAST-ERR .",
        "[DEFINED] SHORT .",
    ])
    assert " ".join(output.split()) == "0 3 2 1 3 2 1 5 6 1 3 0"


def test_return_stack_loops_and_control_flow_findings() -> None:
    assert _check_source(": PARK ( a b -- b ) >R DROP R> ;\n") == [0, 0]
    assert _check_source(": LEAK ( a -- ) >R ;\n") == [1, 6]           # UERR-RSTACK
    assert _check_source(": EARLY ( n -- ) 0 DO I 3 = IF EXIT THEN LOOP ;\n") == [1, 6]
    assert _check_source(": EARLY-OK ( n -- ) 0 DO I 3 = IF UNLOOP EXIT THEN LOOP ;\n") == [0, 0]
    assert _check_source(": MISREAD ( n -- ) 0 DO 5 >R I DROP R> DROP LOOP ;\n") == [1, 7]  # UERR-I-AFTER-R
    assert _check_source(": LOPSIDED ( a b -- c ) DUP IF + THEN ;\n") == [1, 4]  # UERR-BRANCH
    assert _check_source(": GROW ( n -- ) BEGIN DUP WHILE DUP 1- REPEAT DROP ;\n") == [1, 5]  # UERR-LOOP-DEPTH
    assert _check_source(": LOOP-OK ( n -- ) BEGIN DUP WHILE 1- REPEAT DROP ;\n") == [0, 0]
    assert _check_source(": COUNTDOWN ( n -- n' ) DUP IF 1- RECURSE THEN ;\n") == [0, 0]
    assert _check_source(
        ': BAD-CASE ( n -- a u ) CASE 1 OF S" one" ENDOF DROP S" many" ENDCASE ;\n'
    ) == [1, 4]


def test_span_tracking_min_bounds_and_primed_subspans() -> None:
    assert _check_source(
        ": GOOD-TYPE ( s: span -- ) TYPE ;\n"
        ": COMMON ( one: span two: span -- n: n ) ROT MIN TUCK COMPARE ;\n"
        ": SKIP1 ( s: span -- s': span ) 1- SWAP 1+ SWAP ;\n"
        ": REST ( s: span -- ) SKIP1 TYPE ;\n"
    ) == [0, 0]
    assert _check_source(": MIXED ( one: span two: span -- ) NIP NIP TYPE ;\n") == [1, 13]  # UERR-SPAN
    assert _check_source(
        ": SKIP1 ( s: span -- s': span ) 1- SWAP 1+ SWAP ;\n"
        ": CROSSED ( one: span two: span -- ) SKIP1 ROT DROP NIP TYPE ;\n"
    ) == [1, 13]


def test_managed_data_rules_handles_and_parametric_covariance() -> None:
    header = (
        "( kind: concept record )\n"
        "( kind: topic record )\n"
        "( kind: port struct )\n"
        "( kind: widget struct )\n"
        ": PORT-USE ( p: port -- n: n ) @ ;\n"
        ": SHOW-REC ( r: record -- ) DROP ;\n"
        ": WALK-RECS ( l: list( record ) -- ) DROP ;\n"
        ": WALK-TOPICS ( l: list( topic ) -- ) DROP ;\n"
        ": KEEP-REC-H ( h: handle( record ) -- ) DROP ;\n"
        ": KEEP-TOPIC-H ( h: handle( topic ) -- ) DROP ;\n"
        "VARIABLE SLOT\n"
    )
    # Valid reads, struct/addr mixing, and covariant list/handle refinements
    assert _check_source(header + (
        ": CONCEPT-READ ( c: concept -- t: tagged ) @ ;\n"
        ": FROM-ADDR ( a: addr -- n: n ) PORT-USE ;\n"
        ": WALK-CONCEPTS ( l: list( concept ) -- ) WALK-RECS ;\n"
        ": KEEP-CONCEPT-H ( h: handle( concept ) -- ) KEEP-REC-H ;\n"
    )) == [0, 0]
    # Rule 2: ! writes a managed object directly
    assert _check_source(header + ": WR ( x c: concept -- ) ! ;\n") == [1, 11]   # UERR-WRITE-REF
    # Rule 4: ! keeps a ref in plain memory
    assert _check_source(header + ": KEEP ( c: concept -- ) SLOT ! ;\n") == [1, 12]  # UERR-STORE-REF
    # Handle cannot be read through @ or mixed with ref
    assert _check_source(header + ": H-READ ( h: handle -- x ) @ ;\n") == [1, 10]   # UERR-HANDLE
    # Distinct named kinds (widget vs port) and flag as addr
    assert _check_source(header + ": BAD-W ( w: widget -- n: n ) PORT-USE ;\n") == [1, 8]  # UERR-KIND
    assert _check_source(": FLAG-ADDR ( n -- x ) 0= @ ;\n") == [1, 8]
    # Distinct object kinds & managed crossing plain data
    assert _check_source(header + ": BAD-STR ( s: string -- ) SHOW-REC ;\n") == [1, 9]    # UERR-MANAGED-MIX
    assert _check_source(header + ": BAD-PLAIN ( c: concept -- n: n ) PORT-USE ;\n") == [1, 9]
    assert _check_source(header + ": BAD-LIST ( l: list( concept ) -- ) WALK-TOPICS ;\n") == [1, 9]
    assert _check_source(header + ": BAD-HANDLE ( h: handle( concept ) -- ) KEEP-TOPIC-H ;\n") == [1, 9]


def test_typed_slots_named_effects_and_strict_mode() -> None:
    src = (
        "( kind: port struct )\n"
        "( kind: port-io xt( buf: span context -- count: u ) )\n"
        "VARIABLE HOOK ( holds: xt( c: char -- ) )\n"
        "8 CONSTANT _P-SEND ( holds: port-io )\n"
        ": P.SEND ( p: port -- a ) _P-SEND + ;\n"
        ": PORT-SEND ( buf: span p: port -- count: u )\n"
        "  DUP @ SWAP P.SEND @ EXECUTE ;\n"
        ": RUN-HOOK ( c: char -- ) HOOK @ EXECUTE ;\n"
        ": GOOD-INST ( -- ) ['] EMIT HOOK ! ;\n"
        ": TWO ( a b -- ) 2DROP ;\n"
    )
    assert _check_source(src) == [0, 0]
    # Storing wrong-effect xt into typed slot reports UERR-XT-EFFECT (14)
    assert _check_source(src + ": BAD-INST ( -- ) ['] TWO HOOK ! ;\n") == [1, 14]
    # Executing an untyped memory cell reports UERR-XT-UNKNOWN (15)
    assert _check_source("VARIABLE RAW\n: BLIND ( -- ) RAW @ EXECUTE ;\n") == [1, 15]
    # Strict mode rejects declared-only EFFECT words while accepting inferred/base words
    strict_out = _check_source(
        "EFFECT OPAQUE ( n -- n )\n: CALL-OP ( n -- n ) OPAQUE 1+ ;\n",
        extra=["UROKO-RESET UROKO-STRICT-ON"],
    )
    assert strict_out == [0, 0]
    output = _run([
        "REQUIRE uroko.f",
        "UROKO-STRICT-ON",
        "EFFECT OPAQUE ( n -- n )",
        "U: CALL-OP ( n -- n ) OPAQUE 1+ ;",
        "UROKO-FINDINGS . UROKO-LAST-ERR .",
        "UROKO-STRICT-OFF",
    ])
    assert " ".join(output.split()) == "1 2"  # UERR-UNDEF = 2


def test_word_registry_flags_xt_and_body_inference() -> None:
    output = _run([
        "REQUIRE uroko.f",
        "U: SQ ( n: n -- n: n ) DUP * ;",
        "U: SHOW ( n: n -- ) . ;",
        "U: NAP ( -- ) YIELD ;",
        "U: CALL-NAP ( -- ) NAP ;",
        'S" SQ" UROKO-WORD? . DUP UROKO-WORD-FLAGS . DUP UROKO-WORD-XT 0<> . UROKO-WORD-BODY NIP .',
        'S" SHOW" UROKO-WORD? DROP UROKO-WORD-FLAGS .',
        'S" NAP" UROKO-WORD? DROP UROKO-WORD-FLAGS .',
        'S" CALL-NAP" UROKO-WORD? DROP UROKO-WORD-FLAGS .',
        # Managed-data seeded entries carry exact flags and arities
        'S" OBJ-OPEN" UROKO-WORD? DROP UROKO-WORD-FLAGS .',
        'S" OBJ-CLOSE" UROKO-WORD? DROP UROKO-WORD-FLAGS .',
        'S" OBJ-POLL" UROKO-WORD? DROP UROKO-WORD-FLAGS .',
        'S" OBJ-OWNER-RELEASE" UROKO-WORD? DROP UROKO-WORD-FLAGS .',
        'S" OBJ@" UROKO-WORD? DROP UROKO-WORD-FLAGS .',
        'S" OBJ>SPAN" UROKO-EFFECT? . . .',
        'S" NO-SUCH" UROKO-WORD? . .',
        "UROKO-FINDINGS .",
    ])
    assert " ".join(output.split()) == (
        "-1 16 -1 5 "   # SQ: found, UWF-LM1-OK(16), xt!=0, len("DUP *")=5
        "0 "            # SHOW: I/O -> not LM1-ok
        "4 "            # NAP: UWF-MAY-WAIT(4)
        "4 "            # CALL-NAP: inferred bottom-up UWF-MAY-WAIT(4)
        "128 "          # OBJ-OPEN: UWF-OPENS-WIN(128)
        "256 "          # OBJ-CLOSE: UWF-CLOSES-WIN(256)
        "9 "            # OBJ-POLL: UWF-NEEDS-WIN(1)|UWF-MAY-POLL(8)
        "6 "            # OBJ-OWNER-RELEASE: UWF-OUTSIDE-WIN(2)|UWF-MAY-WAIT(4)
        "17 "           # OBJ@: UWF-NEEDS-WIN(1)|UWF-LM1-OK(16)
        "-1 2 3 "       # OBJ>SPAN: 3 in (ref + span), 2 out (u + ior)
        "0 0 "          # NO-SUCH missing
        "0"             # zero findings
    )
    # Bottom-up UWF-NEEDS-WIN and UWF-MAY-POLL inference (checker mode)
    assert _check_source(
        ": NEED-WIN ( r: ref -- n: u ) OBJ-LENGTH DROP ;\n"
        ": POLL-HELPER ( -- ) OBJ-POLL DROP ;\n"
        ": SELF-WIN ( h: handle -- n: u ) OBJ-OPEN DROP OBJ-GET DROP OBJ-LENGTH DROP OBJ-CLOSE ;\n",
        extra=[
            'S" NEED-WIN" UROKO-WORD? DROP UROKO-WORD-FLAGS .',
            'S" POLL-HELPER" UROKO-WORD? DROP UROKO-WORD-FLAGS .',
            'S" SELF-WIN" UROKO-WORD? DROP UROKO-WORD-FLAGS .',
        ],
    ) == [0, 0, 17, 9, 0]


def test_static_quotations_and_call() -> None:
    output = _run([
        "REQUIRE uroko.f",
        "3 { DUP * } CALL .",
        "4 { { 1+ } CALL 2* } CALL .",
        "U: APPLY-SQ ( n: n -- n: n ) { DUP * } CALL ;",
        "7 APPLY-SQ .",
        'S" APPLY-SQ" UROKO-WORD? DROP DUP UROKO-WORD-FLAGS . UROKO-WORD-XT 0<> .',
        "U: MAKE-Q ( -- q: word( n: n -- n: n ) ) { 1+ } ;",
        "41 MAKE-Q CALL .",
        "UROKO-FINDINGS .",
    ])
    assert " ".join(output.split()) == "9 10 49 16 -1 42 0"

    # Typed word slot with quotation + mismatch error
    assert _check_source(
        "VARIABLE FN ( holds: word( n: n -- n: n ) )\n"
        ": SET-OK ( -- ) { DUP * } FN ! ;\n"
        ": RUN-FN ( n: n -- n: n ) FN @ CALL ;\n"
    ) == [0, 0]
    assert _check_source(
        "VARIABLE FN ( holds: word( n: n -- n: n ) )\n"
        ": SET-BAD ( -- ) { + } FN ! ;\n"
    ) == [1, 14]  # UERR-XT-EFFECT
    # Non-xt to CALL -> UERR-KIND; unknown xt outside/inside window
    assert _check_source(": BAD-CALL ( n: n -- ) CALL ;\n") == [1, 8]  # UERR-KIND
    assert _check_source("VARIABLE RAW\n: BLIND-C ( -- ) RAW @ CALL ;\n") == [1, 15]  # UERR-XT-UNKNOWN
    assert _check_source(
        "VARIABLE RAW\n: BLIND-W ( -- ) OBJ-OPEN DROP RAW @ CALL OBJ-CLOSE ;\n"
    ) == [1, 19]  # UERR-UNBOUNDED-WIN
    # Flag propagation through CALL: wait in window & poll invalidation
    assert _check_source(
        ": WAIT-Q ( -- ) OBJ-OPEN DROP { YIELD } CALL OBJ-CLOSE ;\n"
    ) == [1, 18]  # UERR-WAIT-IN-WIN
    assert _check_source(
        ": POLL-Q ( h: handle -- n: u )\n"
        "  OBJ-OPEN DROP OBJ-GET DROP { OBJ-POLL DROP } CALL OBJ-LENGTH DROP OBJ-CLOSE ;\n"
    ) == [1, 17]  # UERR-REF-DEAD


def test_managed_data_rules_1_to_8() -> None:
    # Rule 1: window pairing & outside-window words
    assert _check_source(": OPEN-ONLY ( -- ) OBJ-OPEN DROP ;\n") == [1, 16]          # UERR-WIN-PAIR
    assert _check_source(": CLOSE-ONLY ( -- ) OBJ-CLOSE ;\n") == [1, 16]
    assert _check_source(": ONE-ARM ( f: flag -- ) IF OBJ-OPEN DROP THEN ;\n") == [1, 16]
    assert _check_source(
        ": EARLY-WIN ( f: flag -- ) OBJ-OPEN DROP IF EXIT THEN OBJ-CLOSE ;\n"
    ) == [1, 16]
    assert _check_source(
        ": REL-IN-WIN ( -- ) OBJ-OPEN DROP 1 1 OBJ-OWNER-RELEASE DROP OBJ-CLOSE ;\n"
    ) == [1, 16]
    assert _check_source(
        ": COLL-IN-WIN ( -- ) OBJ-OPEN DROP 0 OBJ-COLLECT DROP OBJ-CLOSE ;\n"
    ) == [1, 16]
    assert _check_source(
        ": GET-AFTER-CLOSE ( h: handle -- ) OBJ-OPEN DROP OBJ-CLOSE OBJ-GET 2DROP ;\n"
    ) == [1, 16]

    # Rule 2: references die on outermost close and poll true branch
    assert _check_source(
        ": ESC-REF ( h: handle -- r: ref ) OBJ-OPEN DROP OBJ-GET DROP OBJ-CLOSE ;\n"
    ) == [1, 17]  # UERR-REF-DEAD
    assert _check_source(
        ": USE-DEAD ( h: handle -- n: u )\n"
        "  OBJ-OPEN DROP OBJ-GET DROP OBJ-CLOSE OBJ-LENGTH DROP ;\n"
    ) == [1, 17]
    assert _check_source(
        ": STALE-NEXT-WIN ( h: handle -- n: u )\n"
        "  OBJ-OPEN DROP OBJ-GET DROP OBJ-CLOSE\n"
        "  OBJ-OPEN DROP OBJ-LENGTH DROP OBJ-CLOSE ;\n"
    ) == [1, 17]
    assert _check_source(
        ": WITHIN-ESC ( h: handle -- r: ref ) { OBJ-GET THROW } OBJ-WITHIN ;\n"
    ) == [1, 17]
    assert _check_source(
        ": POLL-TRUE-DEAD ( h: handle -- n: u )\n"
        "  OBJ-OPEN DROP OBJ-GET DROP\n"
        "  OBJ-POLL IF OBJ-LENGTH DROP ELSE OBJ-LENGTH DROP THEN OBJ-CLOSE ;\n"
    ) == [1, 17]
    assert _check_source(
        ": POLL-UNREFRESHED ( h: handle -- n: u )\n"
        "  OBJ-OPEN DROP OBJ-GET DROP OBJ-POLL IF THEN OBJ-LENGTH DROP OBJ-CLOSE ;\n"
    ) == [1, 17]
    assert _check_source(
        ": POLL-DROP-DEAD ( h: handle -- n: u )\n"
        "  OBJ-OPEN DROP OBJ-GET DROP OBJ-POLL DROP OBJ-LENGTH DROP OBJ-CLOSE ;\n"
    ) == [1, 17]
    assert _check_source(
        ": POLL-REFRESH-OK ( h: handle -- n: u )\n"
        "  OBJ-OPEN DROP DUP OBJ-GET THROW\n"
        "  OBJ-POLL IF DROP DUP OBJ-GET THROW THEN\n"
        "  NIP OBJ-LENGTH THROW OBJ-CLOSE ;\n"
    ) == [0, 0]

    # Rule 3 & 4: no storing refs, no writing refs (including ref-derived addrs)
    assert _check_source(": R-READ-OK ( r: ref -- x ) 8 + @ ;\n") == [0, 0]
    assert _check_source(": R-ADDR-WR ( x r: ref -- ) 8 + ! ;\n") == [1, 11]           # UERR-WRITE-REF
    assert _check_source(": R-2STORE ( x y r: ref -- ) 2! ;\n") == [1, 11]
    assert _check_source(": R-MOVE ( a: addr r: ref u: u -- ) MOVE ;\n") == [1, 11]
    assert _check_source(": R-FILL ( r: ref u: u c: char -- ) FILL ;\n") == [1, 11]
    assert _check_source(": R-ERASE ( r: ref u: u -- ) ERASE ;\n") == [1, 11]
    assert _check_source("VARIABLE BOX\n: R-KEEP2 ( x r: ref -- ) BOX 2! ;\n") == [1, 12]  # UERR-STORE-REF
    assert _check_source(": R-COMMA ( r: ref -- ) , ;\n") == [1, 12]
    assert _check_source("0 VALUE VBOX\n: R-TO ( r: ref -- ) TO VBOX ;\n") == [1, 12]

    # Rule 5: no waiting in a window or caller-window word
    assert _check_source(": WAIT-MS ( -- ) OBJ-OPEN DROP 10 MS OBJ-CLOSE ;\n") == [1, 18]  # UERR-WAIT-IN-WIN
    assert _check_source(": WAIT-KEY ( r: ref -- ) KEY 2DROP ;\n") == [1, 18]
    assert _check_source(": WAIT-YIELD ( r: ref -- ) YIELD DROP ;\n") == [1, 18]
    assert _check_source(": WAIT-WITHIN ( -- ) { 10 MS } OBJ-WITHIN ;\n") == [1, 18]

    # Rule 6: windows stay short (unbounded loops / recursion must poll)
    assert _check_source(": INF-WIN ( -- ) OBJ-OPEN DROP BEGIN AGAIN OBJ-CLOSE ;\n") == [1, 19]  # UERR-UNBOUNDED-WIN
    assert _check_source(
        ": WHILE-NO-POLL ( n: n -- ) OBJ-OPEN DROP BEGIN DUP WHILE 1- REPEAT DROP OBJ-CLOSE ;\n"
    ) == [1, 19]
    assert _check_source(
        ": REC-NO-POLL ( n: n r: ref -- ) OVER IF SWAP 1- SWAP RECURSE ELSE 2DROP THEN ;\n"
    ) == [1, 19]
    assert _check_source(
        ": POLL-LOOP-OK ( n: n -- ) OBJ-OPEN DROP BEGIN DUP WHILE OBJ-POLL DROP 1- REPEAT DROP OBJ-CLOSE ;\n"
    ) == [0, 0]
    assert _check_source(
        ": DO-LOOP-OK ( n: n -- ) OBJ-OPEN DROP 0 ?DO LOOP OBJ-CLOSE ;\n"
    ) == [0, 0]

    # Rule 7: values checked before use (OBJ>REF, OBJ>INT, INT>OBJ)
    assert _check_source(
        ": TAKE-R ( r: ref -- ) DROP ;\n"
        ": BAD-T2R ( t: tagged -- ) TAKE-R ;\n"
    ) == [1, 9]  # UERR-MANAGED-MIX
    assert _check_source(
        ": TAKE-R ( r: ref -- ) DROP ;\n"
        ": OK-T2R ( t: tagged -- ) OBJ>REF THROW TAKE-R ;\n"
    ) == [0, 0]
    assert _check_source(": BAD-T2N ( t: tagged -- n: n ) 1+ ;\n") == [1, 9]
    assert _check_source(": OK-T2N ( t: tagged -- n: n ) OBJ>INT THROW 1+ ;\n") == [0, 0]
    assert _check_source(
        ": TAKE-T ( t: tagged -- ) DROP ;\n"
        ": BAD-N2T ( n: n -- ) TAKE-T ;\n"
    ) == [1, 9]
    assert _check_source(
        ": TAKE-T ( t: tagged -- ) DROP ;\n"
        ": OK-N2T ( n: n -- ) INT>OBJ THROW TAKE-T ;\n"
    ) == [0, 0]

    # Rule 8: covariant OBJ-GET & handle separation
    assert _check_source(
        "( kind: concept record )\n"
        "( kind: topic record )\n"
        ": USE-C ( c: concept -- ) DROP ;\n"
        ": USE-TH ( h: handle( topic ) -- ) DROP ;\n"
        ": GET-OK ( h: handle( concept ) -- ) { OBJ-GET THROW USE-C } OBJ-WITHIN ;\n"
    ) == [0, 0]
    assert _check_source(
        "( kind: concept record )\n"
        "( kind: topic record )\n"
        ": USE-TH ( h: handle( topic ) -- ) DROP ;\n"
        ": BAD-H ( h: handle( concept ) -- ) USE-TH ;\n"
    ) == [1, 9]  # UERR-MANAGED-MIX
    assert _check_source(": BAD-GET ( n: n -- ) OBJ-OPEN DROP OBJ-GET 2DROP OBJ-CLOSE ;\n") == [1, 10]  # UERR-HANDLE


def test_mechanical_r_fetch_and_r_from_in_do_loop() -> None:
    assert _check_source(
        ": BUG-RFETCH ( x -- ) >R 4 0 ?DO R@ DROP LOOP R> DROP ;\n"
    ) == [1, 20]  # UERR-R-IN-DO
    assert _check_source(
        ": BUG-RFROM ( x -- ) >R 4 0 ?DO R> DROP LOOP R> DROP ;\n"
    ) == [1, 6]   # UERR-RSTACK
    assert _check_source(
        ": OK-INNER-R ( -- ) 4 0 ?DO 5 >R R@ DROP R> DROP LOOP ;\n"
    ) == [0, 0]


def test_record_declarations_and_study_concept_map_sketch() -> None:
    # Live RECORD execution (both normal record and span-carrying record)
    output = _run([
        "REQUIRE uroko.f",
        "RECORD concept ( name: string  links: list( concept )  seen: u )",
        "RECORD slice ( label: string  buf: span  off: u )",
        'S" concept" UROKO-RECORD? . UROKO-RECORD-COUNTS . .',
        'S" slice" UROKO-RECORD? . UROKO-RECORD-COUNTS . .',
        'S" concept.links" UROKO-WORD? DROP UROKO-WORD-FLAGS .',
        "111 222 42 MAKE-concept . DUP concept.name . DUP concept.links . DUP concept.seen .",
        "99 OVER concept.seen! . DUP concept.seen .",
        "DUP >concept . OVER = . DROP",
        "10 1000 32 7 MAKE-slice . DUP slice.buf . . DUP slice.off .",
        "DUP 2000 64 ROT slice.buf! . DUP slice.buf . .",
        # Runtime shape check rejects a slice passed to >concept
        ">concept . .",
        "UROKO-FINDINGS .",
    ])
    assert " ".join(output.split()) == (
        "-1 1 2 "           # concept: found, 1 raw, 2 tagged
        "-1 3 1 "           # slice:   found, 3 raw (span=2 + off=1), 1 tagged
        "81 "               # UWF-NEEDS-WIN(1)|UWF-LM1-OK(16)|UWF-RECORD-OP(64)
        "0 111 222 42 "     # MAKE-concept & readers
        "0 99 "             # concept.seen! & updated reader
        "0 -1 "             # >concept succeeds on concept
        "0 32 1000 7 "      # MAKE-slice & readers
        "0 64 2000 "        # slice.buf! & updated reader
        "-1 0 "             # >concept rejects slice (ior=-1, r=0)
        "0"                 # zero findings
    )

    # Study Concept Map sketch type-checking (checker mode)
    sketch = (
        "RECORD concept ( name: string  links: list( concept )  seen: u )\n"
        ": TITLE ( buf: span  c: concept -- n: u ) concept.name -ROT OBJ>SPAN THROW ;\n"
        ": TITLE-H ( buf: span  h: handle( concept ) -- n: u )\n"
        "  { OBJ-GET THROW TITLE } OBJ-WITHIN ;\n"
        ": TITLE-BRACK ( buf: span  h: handle( concept ) -- n: u )\n"
        "  [: OBJ-GET THROW concept.name -ROT OBJ>SPAN THROW ;] OBJ-WITHIN ;\n"
        ": GET-LINKS ( c: concept -- l: list( concept ) ) { concept.links } CALL ;\n"
        ": SET-SEEN ( c: concept -- ) DUP concept.seen 1+ SWAP concept.seen! THROW ;\n"
        ": NARROW-NAME ( r: ref -- s: string ) >concept THROW concept.name ;\n"
        ": MAKE-IT ( s: string  l: list( concept ) -- c: concept ) 0 MAKE-concept THROW ;\n"
    )
    assert _check_source(
        sketch,
        extra=[
            'S" TITLE" UROKO-WORD? DROP UROKO-WORD-FLAGS .',
            'S" TITLE-H" UROKO-WORD? DROP UROKO-WORD-FLAGS .',
            'S" GET-LINKS" UROKO-WORD? DROP UROKO-WORD-FLAGS .',
        ],
    ) == [0, 0, 1, 0, 17]  # TITLE=NEEDS-WIN(1), TITLE-H=0, GET-LINKS=NEEDS-WIN|LM1-OK(17)

    # Rule 7 & field type mismatches on RECORD words
    assert _check_source(
        "RECORD concept ( name: string  links: list( concept )  seen: u )\n"
        ": BAD-NARROW ( r: ref -- s: string ) concept.name ;\n"
    ) == [1, 9]  # UERR-MANAGED-MIX
    assert _check_source(
        "RECORD concept ( name: string  links: list( concept )  seen: u )\n"
        ": BAD-WRITE ( s: string  c: concept -- ior: n ) concept.links! ;\n"
    ) == [1, 9]  # UERR-MANAGED-MIX


def test_owner_context_auto_toggle_and_metrics_api() -> None:
    output = _run([
        "REQUIRE uroko.f",
        "UROKO-OWNER@ . .",
        "UROKO-AUTO? .",
        "UROKO-METRICS . . . .",
        "7 3 UROKO-OWNER!",
        "UROKO-OWNER@ . .",
        "UROKO-AUTO-OFF UROKO-AUTO? .",
        "UROKO-AUTO-ON UROKO-AUTO? .",
        "UROKO-RESET",
        "UROKO-OWNER@ . .",
        "UROKO-AUTO? .",
        "UROKO-METRICS . . . .",
    ])
    assert " ".join(output.split()) == (
        "1 1 "          # default owner (gen=1, id=1)
        "-1 "           # default auto ON
        "0 0 0 0 "      # initial metrics
        "3 7 "          # updated owner (gen=3, id=7)
        "0 -1 "         # toggle OFF then ON
        "1 1 -1 0 0 0 0"
    )

    # With UROKO-AUTO-OFF, U: enforces strict managed-data rules (no auto-poll/no auto-var)
    strict_src = (
        "RECORD concept ( name: string  links: list( concept )  seen: u )\n"
        "VARIABLE shown ( holds: concept )\n"
        ": BAD-STORE ( c: concept -- ) shown ! ;\n"
    )
    assert _check_source(
        strict_src,
        eval_mode=True,
        extra=[],
    ) == [0, 0]  # auto ON compiles cleanly!
    output2 = _run([
        "REQUIRE uroko.f",
        "UROKO-AUTO-OFF",
        "RECORD concept ( name: string  links: list( concept )  seen: u )",
        'S" VARIABLE shown ( holds: concept )" UROKO-EVAL DROP',
        "U: BAD-ST ( c: concept -- ) shown ! ;",
        "UROKO-LAST-ERR .",
        "UROKO-CLEAR-FINDINGS",
        "U: BAD-LP ( c: concept  n: u -- ) BEGIN DUP WHILE 1- REPEAT 2DROP ;",
        "UROKO-LAST-ERR .",
    ])
    assert " ".join(output2.split()) == "12 19"  # UERR-STORE-REF, UERR-UNBOUNDED-WIN


def test_dual_abi_handle_wrappers_and_exception_safety() -> None:
    runtime, _ = _shared_checker_runtime()
    runtime.evaluate(b": MOCK-STR 111 ; : OBJ-NIL 0 ;\n", source_name="mock")
    src = (
        "EFFECT MOCK-STR ( -- s: string )\n"
        "RECORD concept ( name: string  links: list( concept )  seen: u )\n"
        ": NEW-C ( n: u -- c: concept ) MOCK-STR OBJ-NIL ROT MAKE-concept THROW ;\n"
        ": BUMP-SEEN ( c: concept -- ) DUP concept.seen 1+ SWAP concept.seen! THROW ;\n"
        ": GET-SEEN ( c: concept -- n: u ) concept.seen ;\n"
        ": LINK-TWO ( a: concept  b: concept -- ) OVER concept.seen SWAP concept.seen! THROW DROP ;\n"
        ": MIXED-ARGS ( x: u  c: concept  y: u -- sum: u ) SWAP concept.seen + + ;\n"
        ": FAIL-C ( c: concept -- ) DROP -42 THROW ;\n"
        ": PLAIN-SQ ( n: n -- n: n ) DUP * ;\n"
    )
    out = _check_source(
        src,
        eval_mode=True,
        extra=[
            "UROKO-METRICS . . . .",
            'S" NEW-C" UROKO-WORD? DROP UROKO-WORD-XTH S" NEW-C/H" UROKO-WORD? DROP UROKO-WORD-XT = .',
            'S" BUMP-SEEN/H" UROKO-WORD? DROP UROKO-WORD-FLAGS .',
            'S" PLAIN-SQ" UROKO-WORD? DROP UROKO-WORD-XTH .',
            # Execute /H wrappers outside any window
            "42 NEW-C/H DUP BUMP-SEEN/H DUP GET-SEEN/H .",
            "10 NEW-C/H TUCK LINK-TWO/H DUP GET-SEEN/H .",
            # Mixed non-TOS handle argument order preserved
            "100 SWAP 7 MIXED-ARGS/H .",
            # Exception inside ref-ABI word closes wrapper window before re-throwing
            "5 NEW-C/H ' FAIL-C/H CATCH . DROP 109 _US@ .",
            # Stale handle (0) fails cleanly and closes window
            "0 ' BUMP-SEEN/H CATCH . DROP 109 _US@ .",
        ],
    )
    # findings=0, last_err=0, metrics: wrappers=6 handles=0 polls=0 wins=0
    assert out == [
        0, 0,
        6, 0, 0, 0,   # TOS-first: auto_wrappers=6, auto_handles=0, auto_polls=0, auto_wins=0
        -1,           # UROKO-WORD-XTH(NEW-C) == UROKO-WORD-XT(NEW-C/H)
        0,            # BUMP-SEEN/H flags: UWF-NEEDS-WIN=0, UWF-LM1-OK=0
        0,            # PLAIN-SQ has no /H wrapper
        43,           # 42 bumped to 43
        43,           # LINK-TWO copied 43 into second concept's seen
        150,          # 100 + 43 + 7
        -42, 0,       # FAIL-C/H threw -42 and closed window (sa_wdep == 0)
        -1103, 0,     # stale handle threw -1103 and closed window (sa_wdep == 0)
    ]


def test_managed_variable_auto_window_and_wait_splitting() -> None:
    runtime, _ = _shared_checker_runtime()
    # Mock MS also asserts that standalone window depth (109 _US@) is strictly 0 during wait!
    runtime.evaluate(
        b": MOCK-STR 111 ; : OBJ-NIL 0 ; : OBJ-GET _U-HGET ;\n"
        b": MS DROP 109 _US@ 0<> IF -99 THROW THEN ;\n",
        source_name="mock",
    )
    src = (
        "EFFECT MOCK-STR ( -- s: string )\n"
        "RECORD concept ( name: string  links: list( concept )  seen: u )\n"
        "VARIABLE shown ( holds: concept )\n"
        "VARIABLE plainbox\n"
        ": NEW-C ( n: u -- c: concept ) MOCK-STR OBJ-NIL ROT MAKE-concept THROW ;\n"
        ": BUMP-SEEN ( c: concept -- ) DUP concept.seen 1+ SWAP concept.seen! THROW ;\n"
        ": SET-SHOWN ( h: handle( concept ) -- ) OBJ-GET THROW shown ! ;\n"
        ": READ-SHOWN ( -- n: u ) shown @ concept.seen ;\n"
        ": SHOW-AND-PAUSE ( -- n1: u  n2: u ) shown @ concept.seen YIELD shown @ concept.seen ;\n"
        ": KEEP-REF-WAIT ( h: handle( concept ) -- n: u )\n"
        "  OBJ-GET THROW DUP BUMP-SEEN 1 MS concept.seen ;\n"
        ": MAYBE-READ ( f: flag -- n: u ) IF shown @ concept.seen ELSE 0 THEN ;\n"
    )
    out = _check_source(
        src,
        eval_mode=True,
        extra=[
            "UROKO-METRICS . . . .",
            'S" SET-SHOWN" UROKO-WORD? DROP UROKO-WORD-FLAGS .',
            'S" READ-SHOWN" UROKO-WORD? DROP UROKO-WORD-FLAGS .',
            'S" KEEP-REF-WAIT" UROKO-WORD? DROP UROKO-WORD-FLAGS .',
            "20 NEW-C/H DUP SET-SHOWN READ-SHOWN .",
            # Re-pointing shown reuses its existing handle slot without error
            "30 NEW-C/H DUP SET-SHOWN READ-SHOWN .",
            "SHOW-AND-PAUSE . .",
            # Live ref survives 1 MS via temp handle spill/restore and closes window
            "KEEP-REF-WAIT . 109 _US@ .",
            # Branch-local auto-window
            "TRUE MAYBE-READ . FALSE MAYBE-READ .",
            # Drop first unused handle
            "DROP",
        ],
    )
    # Metrics:
    # - NEW-C, BUMP-SEEN -> 2 /H wrappers
    # - SET-SHOWN -> 1 win, 1 handle (shown !)
    # - READ-SHOWN -> 1 win
    # - SHOW-AND-PAUSE -> 2 wins
    # - KEEP-REF-WAIT -> 2 wins, 1 handle (live ref spilled across 1 MS)
    # - MAYBE-READ -> 1 win
    # Totals: wins=7, polls=0, handles=2, wrappers=2
    assert out == [
        0, 0,
        2, 2, 0, 7,   # TOS-first: wrappers, handles, polls, wins
        0,            # SET-SHOWN owns its own window (UWF-NEEDS-WIN=0)
        0,            # READ-SHOWN owns its own window
        4,            # KEEP-REF-WAIT has UWF-MAY-WAIT (4), UWF-NEEDS-WIN=0
        20, 30,       # READ-SHOWN before and after re-pointing
        30, 30,       # SHOW-AND-PAUSE
        31, 0,        # KEEP-REF-WAIT bumped 30->31 across 1 MS, window closed (0)
        31, 0,        # MAYBE-READ true=31, false=0
    ]

    # Caller-window ref-ABI word waiting STILL reports UERR-WAIT-IN-WIN (18)
    assert _check_source(
        "RECORD concept ( name: string  links: list( concept )  seen: u )\n"
        ": BAD-REF-WAIT ( c: concept -- ) YIELD DROP ;\n",
        eval_mode=True,
    ) == [1, 18]

    # Ordinary VARIABLE (without holds: concept) STILL rejects storing a ref (UERR-STORE-REF = 12)
    assert _check_source(
        "RECORD concept ( name: string  links: list( concept )  seen: u )\n"
        "VARIABLE rawbox\n"
        ": BAD-RAW-STORE ( c: concept -- ) rawbox ! ;\n",
        eval_mode=True,
    ) == [1, 12]


def test_auto_poll_unbounded_loops_and_raw_check_strictness() -> None:
    runtime, _ = _shared_checker_runtime()
    runtime.evaluate(b": MOCK-STR 111 ; : OBJ-NIL 0 ;\n", source_name="mock")
    src = (
        "EFFECT MOCK-STR ( -- s: string )\n"
        "RECORD concept ( name: string  links: list( concept )  seen: u )\n"
        ": NEW-C ( n: u -- c: concept ) MOCK-STR OBJ-NIL ROT MAKE-concept THROW ;\n"
        ": WALK-SUM ( c: concept  n: u -- sum: u )\n"
        "  0 SWAP BEGIN DUP 0> WHILE\n"
        "    >R OVER concept.seen + R> 1-\n"
        "  REPEAT DROP NIP ;\n"
        ": CALL-WALK ( c: concept  n: u -- a: u  b: u )\n"
        "  OVER SWAP WALK-SUM SWAP concept.seen ;\n"
    )
    out = _check_source(
        src,
        eval_mode=True,
        extra=[
            "UROKO-METRICS . . . .",
            'S" WALK-SUM" UROKO-WORD? DROP UROKO-WORD-FLAGS .',
            # Arm 2 simulated standalone poll reopens so the spill/poll/unspill path runs live!
            "2 _U-SA-POLL!",
            "7 NEW-C/H DUP 5 WALK-SUM/H .",
            "1 _U-SA-POLL!",
            "4 CALL-WALK/H . .",
            "109 _US@ .",
        ],
    )
    # Metrics:
    # - wrappers: NEW-C/H, WALK-SUM/H, CALL-WALK/H = 3
    # - polls: WALK-SUM loop = 1
    # - handles: WALK-SUM loop live ref (1) + CALL-WALK spill across UWF-MAY-POLL callee (1) = 2
    # - wins: 0 (all caller-window ref-ABI words + their /H wrappers)
    assert out == [
        0, 0,
        3, 2, 1, 0,   # TOS-first: wrappers=3, handles=2, polls=1, wins=0
        25,           # WALK-SUM: UWF-NEEDS-WIN(1)|UWF-MAY-POLL(8)|UWF-LM1-OK(16)
        35,           # 7 * 5 = 35 with 2 live simulated polls
        7, 28,        # CALL-WALK/H: b=7 (TOS), a=28 (NOS) with simulated poll
        0,            # window cleanly closed
    ]

    # Raw UROKO-CHECK (auto OFF) STILL flags the unpolled loop as UERR-UNBOUNDED-WIN (19)
    walk_only = (
        "RECORD concept ( name: string  links: list( concept )  seen: u )\n"
        ": WALK-SUM ( c: concept  n: u -- sum: u )\n"
        "  0 SWAP BEGIN DUP 0> WHILE\n"
        "    >R OVER concept.seen + R> 1-\n"
        "  REPEAT DROP NIP ;\n"
    )
    assert _check_source(walk_only, eval_mode=False) == [1, 19]


def test_study_concept_map_draft_and_metrics() -> None:
    runtime, _ = _shared_checker_runtime()
    runtime.evaluate(b": MOCK-STR 111 ; : OBJ-NIL 0 ; : OBJ-GET _U-HGET ;\n", source_name="mock")
    # Full Study Concept Map draft compiled with ZERO manual windows/handles/polls!
    draft = (
        "EFFECT MOCK-STR ( -- s: string )\n"
        "RECORD concept ( name: string  links: list( concept )  seen: u )\n"
        "VARIABLE shown ( holds: concept )\n"
        ": NEW-CONCEPT ( n: u -- c: concept ) MOCK-STR OBJ-NIL ROT MAKE-concept THROW ;\n"
        ": BUMP-SEEN ( c: concept -- ) DUP concept.seen 1+ SWAP concept.seen! THROW ;\n"
        ": WALK-COUNT ( c: concept  steps: u -- total: u )\n"
        "  0 SWAP BEGIN DUP 0> WHILE >R OVER concept.seen + R> 1- REPEAT DROP NIP ;\n"
        ": SET-SHOWN ( h: handle( concept ) -- ) OBJ-GET THROW shown ! ;\n"
        ": SHOW-SEEN ( -- n: u ) shown @ concept.seen ;\n"
        ": SHOW-AND-YIELD ( -- n: u ) shown @ DUP BUMP-SEEN YIELD concept.seen ;\n"
    )
    out = _check_source(
        draft,
        eval_mode=True,
        extra=[
            "UROKO-METRICS . . . .",
            "10 NEW-CONCEPT/H DUP SET-SHOWN",
            "SHOW-SEEN .",
            "SHOW-AND-YIELD .",
            "SHOW-SEEN .",
            "3 WALK-COUNT/H .",
            "109 _US@ .",
        ],
    )
    # Study Concept Map draft metrics:
    # - auto_wins = 4 (SET-SHOWN: 1, SHOW-SEEN: 1, SHOW-AND-YIELD: 2)
    # - auto_polls = 1 (WALK-COUNT loop)
    # - auto_handles = 3 (shown !: 1, WALK-COUNT loop ref: 1, SHOW-AND-YIELD wait spill: 1)
    # - auto_wrappers = 3 (NEW-CONCEPT/H, BUMP-SEEN/H, WALK-COUNT/H)
    assert out == [
        0, 0,
        3, 3, 1, 4,   # TOS-first: wrappers=3, handles=3, polls=1, wins=4
        10,           # initial seen
        11,           # SHOW-AND-YIELD bumped and survived YIELD
        11,           # persisted in shown
        33,           # 11 * 3
        0,            # window closed
    ]


def test_capacity_limits_fail_closed_with_uerr_limit() -> None:
    # 1) Valid 28-item definition passes cleanly (stack cap raised 24 -> 48) and runs natively.
    ok28 = ": OK28 ( -- n: n ) " + ("1 " * 28) + ("+ " * 27) + ";\n"
    assert _check_source(ok28, eval_mode=True, extra=["OK28 ."]) == [0, 0, 28]

    # 2) Invalid 50-item definition (> 48 stack cap) under strict mode records
    #    UERR-LIMIT (21) and refuses compilation ([DEFINED] is 0).
    ov50 = ": OV50 ( -- ) " + ("1 " * 50) + ";\n"
    output = _run([
        "REQUIRE uroko.f",
        "UROKO-STRICT-ON",
        f'S" {ov50.strip()}" UROKO-EVAL . UROKO-LAST-ERR .',
        "[DEFINED] OV50 .",
        "UROKO-STRICT-OFF",
    ])
    assert " ".join(output.split()) == "1 21 0"

    # 3) Rewrite-table overflow (> 256 rewrites in one definition) records UERR-LIMIT (21)
    #    and refuses compilation (zero missing _U-WIN-CLOSE).
    #    `s @` adds 2 rewrites (auto-win + mvar-get) and each `YIELD` with a live ref
    #    adds 2 wait-split rewrites -> 128 YIELDs = 258 rewrites (> 256 cap).
    rw_ovf = (
        "RECORD concept ( name: string  seen: u )\n"
        "VARIABLE s ( holds: concept )\n"
        ": RW-OVF ( -- ) s @ " + ("YIELD " * 128) + "DROP ;\n"
    )
    assert _check_source(
        rw_ovf,
        eval_mode=True,
        extra=["[DEFINED] RW-OVF ."],
    ) == [1, 21, 0]

    # 4) Control-flow stack overflow (> 16 nested IFs) and exit-snapshot overflow (> 12 EXITs)
    #    both fail closed with UERR-LIMIT (21) and refuse compilation.
    ctl_ovf = ": CTL-OVF ( -- ) " + ("TRUE IF " * 17) + ("THEN " * 17) + ";\n"
    assert _check_source(ctl_ovf, eval_mode=True, extra=["[DEFINED] CTL-OVF ."]) == [1, 21, 0]

    ex_ovf = (
        ": EX-OVF ( n: n -- n: n ) "
        + "".join(f"DUP {i} = IF EXIT THEN " for i in range(13))
        + ";\n"
    )
    assert _check_source(ex_ovf, eval_mode=True, extra=["[DEFINED] EX-OVF ."]) == [1, 21, 0]


def test_auto_window_exception_safety_closes_window_and_drops_spills() -> None:
    runtime, _ = _shared_checker_runtime()
    runtime.evaluate(
        b": MOCK-STR 111 ; : OBJ-NIL 0 ; : OBJ-GET _U-HGET ;\n"
        b": FAIL-WAIT -77 THROW ;\n",
        source_name="mock",
    )
    src = (
        "EFFECT MOCK-STR ( -- s: string )\n"
        "EFFECT FAIL-WAIT ( -- )\n"
        "RECORD concept ( name: string  links: list( concept )  seen: u )\n"
        "VARIABLE shown ( holds: concept )\n"
        ": NEW-C ( n: u -- c: concept ) MOCK-STR OBJ-NIL ROT MAKE-concept THROW ;\n"
        ": SET-SHOWN ( h: handle( concept ) -- ) OBJ-GET THROW shown ! ;\n"
        ": MAYBE-READ ( f: flag -- n: u ) IF shown @ concept.seen ELSE 0 THEN ;\n"
        ": WAIT-SPILL-FAIL ( h: handle( concept ) -- n: u )\n"
        "  OBJ-GET THROW YIELD FAIL-WAIT concept.seen ;\n"
    )
    # Count live standalone handles helper (scans 128 standalone handle slots)
    runtime.evaluate(
        b": _SA-COUNT ( -- n ) 0 128 0 DO I _U-SA-SLOT 16 + @ 0<> IF 1+ THEN LOOP ;\n",
        source_name="mock",
    )
    # Mark FAIL-WAIT as UWF-MAY-WAIT so Uroko wait-splits around it while spilling the live ref!
    out = _check_source(
        src,
        eval_mode=True,
        extra=[
            # 1) Create concept, store into `shown`, then drop `shown`'s handle to make it stale!
            "42 NEW-C/H DUP SET-SHOWN",
            "shown @ _U-HDROP THROW",
            # Calling branched auto-window word hits OBJ-E-STALE (-1103) inside IF branch:
            # _U-SAFE-RUN MUST close the auto-window (_U-WDEP@ == 0, 109 _US@ == 0) and leave _U-HSP@ == 0.
            "TRUE ' MAYBE-READ CATCH . DROP _U-WDEP@ . 109 _US@ . _U-HSP@ .",
            # 2) Wait-split word spills live concept ref into a temp handle across YIELD,
            #    then FAIL-WAIT throws -77 inside the re-opened window:
            #    _U-SAFE-RUN MUST close the window and leak 0 temp spill handles!
            "_SA-COUNT SWAP",
            "' WAIT-SPILL-FAIL CATCH . DROP _U-WDEP@ . 109 _US@ . _U-HSP@ . _U-ASP@ .",
            "_SA-COUNT = .",
        ],
    )
    assert out == [
        0, 0,
        -1103, 0, 0, 0,       # stale handle in branched auto-window -> window & hsp clean
        -77, 0, 0, 0, 0,      # exception after wait-split -> window, hsp, asp clean
        -1,                   # live standalone handle count unchanged (0 leaked temp handles)
    ]

    # 3) Exception DURING a wait-split (while the temp spill handle sits live on rt_hstack)
    #    must drop that temp spill handle before re-throwing!
    mid_wait_out = _run([
        "REQUIRE uroko.f",
        ": MOCK-STR 111 ; : OBJ-NIL 0 ; : OBJ-GET _U-HGET ;",
        ": YIELD -88 THROW ;",
        ": _SA-COUNT ( -- n ) 0 128 0 DO I _U-SA-SLOT 16 + @ 0<> IF 1+ THEN LOOP ;",
        "EFFECT MOCK-STR ( -- s: string )",
        "RECORD concept ( name: string  links: list( concept )  seen: u )",
        "U: NEW-C ( n: u -- c: concept ) MOCK-STR OBJ-NIL ROT MAKE-concept THROW ;",
        "U: SPILL-DURING-WAIT ( h: handle( concept ) -- n: u ) OBJ-GET THROW YIELD concept.seen ;",
        "9 NEW-C/H",
        "_SA-COUNT SWAP",
        "' SPILL-DURING-WAIT CATCH . DROP _U-WDEP@ . _U-HSP@ . _U-ASP@ .",
        "_SA-COUNT = .",
    ])
    assert " ".join(mid_wait_out.split()) == "-88 0 0 0 -1"


def test_xt_vs_word_strict_separation_and_wtick() -> None:
    base = (
        ": FOO ( n: n -- n: n ) 1+ ;\n"
        "VARIABLE XTS ( holds: xt( n: n -- n: n ) )\n"
        "VARIABLE WDS ( holds: word( n: n -- n: n ) )\n"
    )
    # Strict producer/consumer mismatches -> UERR-KIND (8) and NOT compiled
    assert _check_source(base + ": B1 ( n: n -- n: n ) ['] FOO CALL ;\n", eval_mode=True, extra=["[DEFINED] B1 ."]) == [1, 8, 0]
    assert _check_source(base + ": B2 ( n: n -- n: n ) [: 1+ ;] CALL ;\n") == [1, 8]
    assert _check_source(base + ": B3 ( n: n -- n: n ) { 1+ } EXECUTE ;\n") == [1, 8]
    assert _check_source(base + ": B4 ( n: n -- n: n ) W' FOO EXECUTE ;\n") == [1, 8]
    assert _check_source(base + ": B5 ( -- x: xt ) ['] FOO UROKO-WORD-XT ;\n") == [1, 8]
    assert _check_source(base + ": B6 ( n: n -- n: n ) WDS @ OBJ-WITHIN ;\n") == [1, 8]
    assert _check_source(base + ": B7 ( n: n -- n: n ) W' FOO OBJ-WITHIN ;\n") == [1, 8]
    # Typed holds: slots strictly separate xt(...) and word(...)
    assert _check_source(base + ": B8 ( -- ) { 1+ } XTS ! ;\n") == [1, 8]
    assert _check_source(base + ": B9 ( -- ) W' FOO XTS ! ;\n") == [1, 8]
    assert _check_source(base + ": B10 ( -- ) ['] FOO WDS ! ;\n") == [1, 8]
    assert _check_source(base + ": B11 ( -- ) [: 1+ ;] WDS ! ;\n") == [1, 8]
    # Unknown word to W' -> UERR-UNDEF (2)
    assert _check_source(": B12 ( -- w: word ) W' NO-SUCH-WORD ;\n") == [1, 2]

    # Valid W', UROKO-WORD-XT, XTS, WDS, CALL, EXECUTE all compile and execute natively!
    good = (
        ": FOO ( n: n -- n: n ) 2 + ;\n"
        "VARIABLE XTS ( holds: xt( n: n -- n: n ) )\n"
        "VARIABLE WDS ( holds: word( n: n -- n: n ) )\n"
        ": USE-W-CALL ( n: n -- n: n ) W' FOO CALL ;\n"
        ": USE-W-EXEC ( n: n -- n: n ) W' FOO UROKO-WORD-XT EXECUTE ;\n"
        ": SET-XTS ( -- ) ['] FOO XTS ! ;\n"
        ": SET-XTS-BRIDGE ( -- ) W' FOO UROKO-WORD-XT XTS ! ;\n"
        ": RUN-XTS ( n: n -- n: n ) XTS @ EXECUTE ;\n"
        ": SET-WDS-Q ( -- ) { 10 + } WDS ! ;\n"
        ": SET-WDS-W ( -- ) W' FOO WDS ! ;\n"
        ": RUN-WDS ( n: n -- n: n ) WDS @ CALL ;\n"
        ": USE-NESTED-W ( n: n -- n: n ) { W' FOO CALL } CALL ;\n"
    )
    out = _check_source(
        good,
        eval_mode=True,
        extra=[
            "40 USE-W-CALL .",
            "40 USE-W-EXEC .",
            "SET-XTS 10 RUN-XTS .",
            "SET-XTS-BRIDGE 20 RUN-XTS .",
            "SET-WDS-Q 5 RUN-WDS .",
            "SET-WDS-W 5 RUN-WDS .",
            "8 USE-NESTED-W .",
            # Interactive top-level W'
            "100 W' FOO CALL .",
            "100 W' FOO UROKO-WORD-XT EXECUTE .",
        ],
    )
    assert out == [0, 0, 42, 42, 12, 22, 15, 7, 10, 102, 102]
