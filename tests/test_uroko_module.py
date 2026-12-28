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
        ):
            self.assertRegex(output, rf"(?<![\d-]){printed}(?!\d)")
