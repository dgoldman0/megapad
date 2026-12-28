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
