# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""KDOS loads uroko.f and runs Uroko's on-machine checker on the BIOS.

``uroko.f`` declares the effects of BIOS and KDOS words in Uroko's form,
one ``EFFECT NAME ( effect )`` line to a word, and layers Uroko's kind
registry, EFFECT table, and abstract stack-effect/kind checker above
BIOS's native compiler.  Here the emulator boots the BIOS and KDOS,
switches to userland as loadable system modules do, loads ``uroko.f``
with ``REQUIRE``, checks that every declared word exists in the BIOS/KDOS
dictionary, and verifies live native compilation and checking via ``U:``.
"""

from __future__ import annotations

import os
import re
import tempfile
from pathlib import Path

from tests.test_system import _KDOSTestBase
from tests.token_module_cases import volume

REPOSITORY_ROOT = Path(__file__).resolve().parents[1]
UROKO = (REPOSITORY_ROOT / "uroko.f").read_bytes()


class TestUrokoModule(_KDOSTestBase):
    """The module loads under KDOS, names real words, and checks definitions."""

    def _run_volume(self, lines: list[str]) -> str:
        with tempfile.NamedTemporaryFile(suffix=".img", delete=False) as f:
            path = f.name
        try:
            volume({"uroko.f": UROKO}).save(path)
            return self._run_kdos(lines, storage_image=path)
        finally:
            os.unlink(path)

    def test_kdos_loads_uroko_and_finds_every_word_it_declares(self):
        names = re.findall(r"^EFFECT\s+(\S+)", UROKO.decode("utf-8"), re.MULTILINE)
        # Each result is printed plus a constant, so the numbers below
        # appear in no echoed input line.  [DEFINED] answers 0 for a word
        # the system lacks, and the count of words found then falls short
        # of the declarations.
        lines = [
            "ENTER-USERLAND",
            "7",
            "REQUIRE uroko.f",
            "MODULE? uroko.f 1000 + .",
            "DEPTH 2000 + .",
            "0",
            *(f"[DEFINED] {name} -" for name in names),
            "3000 + .",
            "2000 + .",
        ]
        output = self._run_volume(lines)
        # Loaded, with the 7 below it untouched; every declared word found.
        for printed in ("999", "2001", str(3000 + len(names)), "2007"):
            self.assertRegex(output, rf"(?<![\d-]){printed}(?!\d)")

    def test_bios_uroko_checks_and_compiles_natively(self):
        lines = [
            "ENTER-USERLAND",
            "REQUIRE uroko.f",
            # Base EFFECT table populated live at load time
            'S" COMPARE" UROKO-EFFECT? DROP 4000 + . 4100 + .',
            # Interactive U: checks and compiles natively via BIOS
            "U: ADD2 ( n: n -- n: n ) 2 + ;",
            "40 ADD2 5000 + .",
            "UROKO-FINDINGS 6000 + .",
            # Mismatched stack comment is caught and not compiled
            "U: BAD-DEF ( a -- b c ) 1+ ;",
            "UROKO-LAST-ERR 7000 + .",
            "[DEFINED] BAD-DEF 7100 + .",
            # Managed-data rule 2: ! writing through ref
            "UROKO-CLEAR-FINDINGS",
            "UROKO-KIND concept record",
            "U: BAD-WR ( x c: concept -- ) ! ;",
            "UROKO-LAST-ERR 8000 + .",
            # Return-stack check: I after >R
            "UROKO-CLEAR-FINDINGS",
            "U: BAD-I ( n -- ) 0 DO 5 >R I DROP R> DROP LOOP ;",
            "UROKO-LAST-ERR 9000 + .",
            # Slice 2: { ... } static quotations + CALL executing natively on BIOS
            "UROKO-CLEAR-FINDINGS",
            "3 { DUP * } CALL 10000 + .",
            "U: BIOS-SQ ( n: n -- n: n ) { DUP * } CALL ;",
            "7 BIOS-SQ 11000 + .",
            'S" BIOS-SQ" UROKO-WORD? DROP UROKO-WORD-FLAGS 12000 + .',
            # Slice 2: RECORD declaration, counts, and native runtime accessors
            "RECORD concept ( name: string  links: list( concept )  seen: u )",
            'S" concept" UROKO-RECORD? DROP UROKO-RECORD-COUNTS 13000 + . 13100 + .',
            "11 22 42 MAKE-concept DROP DUP concept.seen 14000 + . 99 OVER concept.seen! DROP concept.seen 14100 + .",
            # Slice 2: mechanical R@-on-DO-frame check (UERR-R-IN-DO = 20)
            "UROKO-CLEAR-FINDINGS",
            "U: BAD-RDO ( x -- ) >R 4 0 ?DO R@ DROP LOOP R> DROP ;",
            "UROKO-LAST-ERR 15000 + .",
            # Slice 2: managed-data dead ref escaping closed window (UERR-REF-DEAD = 17)
            "UROKO-CLEAR-FINDINGS",
            "U: BAD-ESC ( h: handle -- r: ref ) OBJ-OPEN DROP OBJ-GET DROP OBJ-CLOSE ;",
            "UROKO-LAST-ERR 16000 + .",
            # Slice 3: dual-ABI /H wrapper, handle-backed VARIABLE, auto-window & wait split on BIOS
            "UROKO-CLEAR-FINDINGS UROKO-CLEAR-METRICS",
            ": MOCK-STR 11 ; : OBJ-NIL 0 ; : OBJ-GET _U-HGET ;",
            "EFFECT MOCK-STR ( -- s: string )",
            "UROKO-OWNER@ + 17000 + .",
            'S" VARIABLE shown ( holds: concept )" UROKO-EVAL DROP',
            "U: NEW-C ( n: u -- c: concept ) MOCK-STR OBJ-NIL ROT MAKE-concept THROW ;",
            "U: BUMP-C ( c: concept -- ) DUP concept.seen 1+ SWAP concept.seen! THROW ;",
            "U: SET-SH ( h: handle( concept ) -- ) OBJ-GET THROW shown ! ;",
            "U: READ-SH ( -- n: u ) shown @ concept.seen ;",
            "U: PAUSE-SH ( -- n: u ) shown @ DUP BUMP-C YIELD concept.seen ;",
            "41 NEW-C/H SET-SH PAUSE-SH 18000 + . READ-SH 18100 + .",
            'S" NEW-C" UROKO-WORD? DROP UROKO-WORD-XTH 0<> 19000 + .',
            "UROKO-METRICS 20000 + . 20100 + . 20200 + . 20300 + .",
            # Corrective pass on real BIOS:
            # 1) W' portable word-id & strict xt vs word separation
            "UROKO-CLEAR-FINDINGS",
            "40 W' ADD2 CALL 21000 + .",
            "U: BIOS-W ( n: n -- n: n ) W' ADD2 CALL ;",
            "U: BIOS-WXT ( n: n -- n: n ) W' ADD2 UROKO-WORD-XT EXECUTE ;",
            "40 BIOS-W 21100 + . 40 BIOS-WXT 21200 + .",
            "U: BAD-XTCALL ( n: n -- n: n ) ['] ADD2 CALL ;",
            "UROKO-LAST-ERR 22000 + . [DEFINED] BAD-XTCALL 22100 + .",
            "UROKO-CLEAR-FINDINGS",
            "U: BAD-WEXEC ( n: n -- n: n ) { 1+ } EXECUTE ;",
            "UROKO-LAST-ERR 22200 + .",
            # 2) UERR-LIMIT (21) fail-closed on >48-item stack overflow (NOT compiled!)
            "UROKO-CLEAR-FINDINGS UROKO-STRICT-ON",
            "U: OV50 ( -- ) " + ("1 " * 50) + ";",
            "UROKO-LAST-ERR 23000 + . [DEFINED] OV50 23100 + .",
            "UROKO-STRICT-OFF",
            # 3) Exception-safe _U-SAFE-RUN closes auto-window on stale-handle THROW on real BIOS
            "shown @ _U-HDROP THROW",
            "' READ-SH CATCH 25000 + . _U-WDEP@ 25100 + . _U-HSP@ 25200 + .",
            # Slice 4 on real BIOS: placement, TASK/AWAIT, UERR-TASK-RO, UTX-ESCAPE, & UROKO-EMIT-LISP
            "UROKO-CLEAR-FINDINGS",
            "U: B-TILE ( -- ) TDOTACC ;",
            "-1 -1 UROKO-MACHINE!",
            'S" BIOS-SQ" UROKO-WORD? DROP UROKO-PLACE 26000 + .',
            'S" B-TILE" UROKO-WORD? DROP UROKO-PLACE 26100 + .',
            "0 -1 UROKO-MACHINE!",
            'S" BIOS-SQ" UROKO-WORD? DROP UROKO-PLACE 26200 + .',
            "6 W' BIOS-SQ TASK DUP TASK-DONE? 26300 + . AWAIT 26400 + . 26500 + .",
            "U: B-MUT ( c: concept -- n: u ) 5 OVER concept.seen! THROW concept.seen ;",
            'S" B-MUT" UROKO-WORD? DROP UROKO-CHECK-TASK 26600 + .',
            "10 NEW-C/H SET-SH",
            "U: B-ESC ( n: u -- n: u ) NEW-C shown ! 1 ;",
            "33 W' B-ESC TASK AWAIT 28000 + . 26700 + .",
            "77 W' NEW-C TASK AWAIT 26800 + . DUP _UR-TASK@ 26900 + . concept.seen 27000 + .",
            'S" BIOS-SQ" UROKO-WORD? DROP UROKO-EMIT-LISP 27100 + . ." <<" TYPE ." >>" CR',
        ]
        output = self._run_volume(lines)
        for printed in (
            "4001", "4104",  # COMPARE: 1 out, 4 in
            "5042",          # 40 ADD2 = 42 (native BIOS execution)
            "6000",          # 0 findings so far
            "7003",          # UERR-MISMATCH = 3
            "7100",          # BAD-DEF was not compiled
            "8011",          # UERR-WRITE-REF = 11
            "9007",          # UERR-I-AFTER-R = 7
            "10009",         # 3 { DUP * } CALL = 9
            "11049",         # 7 BIOS-SQ = 49
            "12016",         # BIOS-SQ flags = UWF-LM1-OK (16)
            "13001", "13102",  # concept: 1 raw, 2 tagged
            "14042", "14199",  # concept.seen initial 42, updated 99
            "15020",         # UERR-R-IN-DO = 20
            "16017",         # UERR-REF-DEAD = 17
            "17002",         # default owner 1 + 1 = 2
            "18042", "18142",  # 41 bumped across YIELD to 42, persisted in shown
            "18999",         # UROKO-WORD-XTH != 0 (-1 + 19000 = 18999)
            "20002",         # auto_wrappers = 2 (NEW-C/H, BUMP-C/H)
            "20102",         # auto_handles = 2 (shown ! + PAUSE-SH wait spill)
            "20200",         # auto_polls = 0
            "20304",         # auto_wins = 4 (SET-SH:1, READ-SH:1, PAUSE-SH:2)
            "21042", "21142", "21242",  # W' ADD2 CALL & UROKO-WORD-XT EXECUTE on BIOS
            "22008", "22100",           # ['] ADD2 CALL rejected (UERR-KIND=8), not compiled
            "22208",                    # { 1+ } EXECUTE rejected (UERR-KIND=8)
            "23021", "23100",           # OV50 rejected (UERR-LIMIT=21), not compiled
            "23897", "25100", "25200",  # -1103+25000=23897, _U-WDEP@=0, _U-HSP@=0
            "26001", "26100", "26200",  # BIOS-SQ->LM1(1), B-TILE->MEGAPAD(0), 1-eng BIOS-SQ->MEGAPAD(0)
            "26300", "26400", "26536",  # TASK pending(0), AWAIT status=0, res=36
            "26622",                    # UROKO-CHECK-TASK on B-MUT = UERR-TASK-RO (22)
            "26799", "26700",           # -1201+28000=26799 (UTX-ESCAPE), res=0
            "26800", "26900", "27077",  # NEW-C task -> UTX-OK(0), promoted task_id=0, seen=77
            "27100",                    # UROKO-EMIT-LISP err=0
        ):
            self.assertRegex(output, rf"(?<![\d-]){printed}(?!\d)")
        self.assertIn("<<(defun bios-sq (p0) (* p0 p0))>>", output)
