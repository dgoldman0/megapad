# SPDX-FileCopyrightText: 2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Cross-chip end-to-end parity: Uroko on MegaPad lowered to LM-1 Lisp.

Boots MegaPad's hosted simulator with KDOS, ``chiplet.f``, and ``uroko.f``
attached to the real LM-1 C++ chiplet, defines Uroko programs spanning
arithmetic, conditionals, recursion, cons-list allocation, ``W' ... CALL``,
and static ``{ ... } CALL`` quotations, and verifies:

1. ``UROKO-PLACE`` places every LM-1-eligible word on ``UENG-LM1`` under a
   two-engine machine description and on ``UENG-MEGAPAD`` under a one-engine
   description, while keeping tile-kernel words (``UWF-USES-TILES``) on
   ``UENG-MEGAPAD`` even when LM-1 is present.
2. Every word runs natively on MegaPad (both directly and through ``TASK`` /
   ``AWAIT`` in one-engine mode), using real ``chiplet.f`` managed-data ops
   for ``SUM-PAIR``.
3. ``UROKO-EMIT-LISP`` and ``UROKO-EMIT-CLOSURE`` lower the retained Uroko
   bodies on-machine directly to LM-1 Lisp S-expressions.
4. Feeding the emitted S-expressions unchanged into LM-1's real
   ``lm1.compiler.Compiler`` -> ``lm1.asm.Assembler`` -> C++
   ``lm1.chiplet.Emulator`` produces bit-for-bit identical results to native
   MegaPad execution on every function and input.
"""

from __future__ import annotations

import os
import re
import sys
from pathlib import Path

import pytest

MEGAPAD = Path(__file__).resolve().parents[1]


def _find_lm1() -> Path:
    if os.environ.get("LM1_ROOT"):
        return Path(os.environ["LM1_ROOT"])
    candidates = [
        Path(__file__).absolute().parents[2] / "lm1",
        MEGAPAD.parent / "lm1",
    ]
    if os.environ.get("FE_WORKSPACE"):
        candidates.insert(0, Path(os.environ["FE_WORKSPACE"]) / "lm1")
    git_dir = MEGAPAD / ".git"
    if git_dir.is_file():
        text = git_dir.read_text(encoding="utf-8").strip()
        if text.startswith("gitdir:"):
            common = Path(text.split(":", 1)[1].strip()).resolve()
            if common.parent.name == "worktrees":
                candidates.append(common.parents[3] / "lm1")
    for cand in candidates:
        if (cand / "emu" / "lm1" / "chiplet.py").is_file():
            return cand
    return MEGAPAD.parent / "lm1"


LM1 = _find_lm1()
if not (LM1 / "emu" / "lm1" / "chiplet.py").is_file():
    pytest.skip("no LM-1 checkout at %s; LM1_ROOT names one" % LM1,
                allow_module_level=True)
sys.path.insert(0, str(LM1 / "emu"))
os.environ["MEGAPAD_ROOT"] = str(MEGAPAD)

from lm1 import chiplet as lm1_chiplet  # noqa: E402
from lm1.asm import Assembler  # noqa: E402
from lm1.compiler import Compiler, parse  # noqa: E402
from lm1.word import tag_fixnum, untag_fixnum  # noqa: E402

from simulator.errors import ForthAbort  # noqa: E402
from simulator.platform import Topology, create_address_space  # noqa: E402
from simulator.runtime import MegaForthRuntime  # noqa: E402

LIBRARY = lm1_chiplet.ensure_library()
EXT_SIZE = 16 << 20
KDOS = (MEGAPAD / "kdos.f").read_text(encoding="utf-8")
CHIPLET = (MEGAPAD / "chiplet.f").read_text(encoding="utf-8")
UROKO = (MEGAPAD / "uroko.f").read_text(encoding="utf-8")
BASE_CONFIG = "runtime=1,mem=64K,heap_block=0x10000,region_bytes=0x400"

_REPORT = re.compile(r"<(-?\d+) >")
_HOOK_IDS = iter(range(700_000, 1 << 30))

NURSERY_BASE = 0x3_0000
NURSERY_SIZE = 0x1_0000
OLDGEN_BASE = 0x5_0000
OLDGEN_SIZE = 0x2_0000


UROKO_PROGRAM = """\
: SQUARE ( n: n -- n: n )
    DUP * ;

: CLAMP-POS ( n: n -- n: n )
    DUP 0< IF DROP 0 ELSE THEN ;

: FACT ( n: n -- n: n )
    DUP 1 <= IF DROP 1 ELSE DUP 1- RECURSE * THEN ;

: FIB ( n: n -- n: n )
    DUP 2 < IF ELSE DUP 1- RECURSE SWAP 2 - RECURSE + THEN ;

: SUM-PAIR ( a: n  b: n -- s: n )
    SWAP INT>OBJ THROW SWAP INT>OBJ THROW
    OBJ-CONS THROW
    DUP OBJ-CAR THROW OBJ>INT THROW
    SWAP OBJ-CDR THROW OBJ>INT THROW + ;

: COMPOSE-SQ ( n: n -- n: n )
    W' SQUARE CALL ;

: QUOT-SQ ( n: n -- n: n )
    { DUP * } CALL ;

: COMPOSE-QUAD ( n: n -- n: n )
    W' SQUARE CALL { DUP * } CALL ;

: TILE-SCORE ( a: tiles  b: tiles -- acc: n )
    TILE-DOT ;
"""


class CrossChipHarness:
    """MegaPad simulator with live LM-1 chiplet + uroko.f."""

    def __init__(self) -> None:
        self.hook_id = next(_HOOK_IDS)
        memory = create_address_space(
            topology=Topology(full_cores=1),
            bank0_size=1 << 20,
            external_size=EXT_SIZE,
            chiplet_ports=1,
        )
        runtime = MegaForthRuntime(memory=memory)
        runtime.chiplet_ports.attach_module(
            0, LIBRARY, f"{BASE_CONFIG},hook_id={self.hook_id}"
        )
        now = [0]

        def monotonic_ns() -> int:
            now[0] += 20_000
            return now[0]

        runtime.rtc.bind_monotonic_clock(monotonic_ns)
        self.memory = memory
        self.runtime = runtime
        runtime.evaluate(KDOS.encode(), source_name="kdos.f")
        runtime.evaluate(CHIPLET.encode(), source_name="chiplet.f")
        runtime.evaluate(UROKO.encode(), source_name="uroko.f")
        runtime.evaluate(b': REPORT ( x -- ) ." <" . ." >" ;', source_name="setup")
        runtime.evaluate(
            b'4096 ALLOCATE ABORT" src" CONSTANT _USRC\n',
            source_name="setup",
        )
        runtime.drain_uart_output()
        assert self.run(["0 0 0 CHIP-BOOT REPORT", "0 OBJ-START REPORT"]) == [0, 0]

    def run(self, lines: list[str]) -> list[int]:
        for line in lines:
            try:
                self.runtime.evaluate(line.encode(), step_budget=400_000_000)
            except ForthAbort:
                pass
            self.runtime.run_rounds()
        return [int(v) for v in _REPORT.findall(
            self.runtime.drain_uart_output().decode("latin-1"))]

    def eval_uroko(self, source: str) -> list[int]:
        data = source.encode("utf-8")
        addr = self.run(["_USRC REPORT"])[0]
        self.memory.write_bytes(addr, data)
        return self.run([f"_USRC {len(data)} UROKO-EVAL REPORT UROKO-LAST-ERR REPORT"])

    def emit_lisp(self, word_name: str, *, closure: bool = False) -> str:
        emitter = "UROKO-EMIT-CLOSURE" if closure else "UROKO-EMIT-LISP"
        err, length, addr = self.run([
            f'S" {word_name}" UROKO-WORD? DROP {emitter} REPORT REPORT REPORT'
        ])
        assert err == 0, f"{emitter}({word_name}) failed with err={err}"
        assert length > 0
        return self.memory.read_bytes(addr, length).decode("ascii")


def run_on_lm1(
    lisp_source: str,
    fn_name: str,
    *args: int,
    max_instructions: int = 200_000,
) -> int:
    """Compile LISP_SOURCE on LM-1, invoke FN_NAME via LM-1's r1..r8 ABI,
    and return the untagged fixnum result from r1."""
    forms = parse(lisp_source)
    cc = Compiler()
    cc._emit_label("_start")
    cc._emit_instr("LI sp, 0x3FF8")
    cc._emit_instr("LI fp, 0")
    cc._emit_instr("BR _call_entry")
    cc._emit("")
    cc.compile_toplevel(forms)
    cc._emit_label("_call_entry")
    cc.emit_call_main(fn_name)

    asm_source = cc.get_output()
    os_words = Assembler().assemble_to_words(asm_source)

    emu = lm1_chiplet.Emulator(
        mem_size=1024 * 1024,
        nursery_base=NURSERY_BASE,
        nursery_size=NURSERY_SIZE,
        oldgen_base=OLDGEN_BASE,
        oldgen_size=OLDGEN_SIZE,
    )
    emu.mem.load_instructions(0, os_words)
    for t in emu.threads:
        t.pc = 0
    for i, val in enumerate(args, start=1):
        emu.thread.regs[i] = tag_fixnum(val)
    emu.run(max_instructions=max_instructions)
    return untag_fixnum(emu.thread.regs[1])


def test_uroko_megapad_to_lm1_lisp_lowering_end_to_end_parity() -> None:
    """Native MegaPad execution and LM-1 compiled execution agree bit-for-bit."""
    machine = CrossChipHarness()

    # Live LM-1 auto-detection via OBJ-ENGINE == 1 -> UROKO-MACHINE@ = (-1, -1)
    assert machine.run(["UROKO-MACHINE@ REPORT REPORT"]) == [-1, -1]
    assert machine.eval_uroko(UROKO_PROGRAM) == [0, 0]

    # 1) Machine-description placement: 2-engine vs 1-engine
    lm1_words = (
        "SQUARE", "CLAMP-POS", "FACT", "FIB",
        "SUM-PAIR", "COMPOSE-SQ", "QUOT-SQ", "COMPOSE-QUAD",
    )
    assert machine.run([
        "-1 -1 UROKO-MACHINE!",
        *(f'S" {w}" UROKO-WORD? DROP UROKO-PLACE REPORT' for w in lm1_words),
        'S" TILE-SCORE" UROKO-WORD? DROP UROKO-PLACE REPORT',
    ]) == [1, 1, 1, 1, 1, 1, 1, 1, 0]

    assert machine.run([
        "0 -1 UROKO-MACHINE!",
        *(f'S" {w}" UROKO-WORD? DROP UROKO-PLACE REPORT' for w in lm1_words),
        'S" TILE-SCORE" UROKO-WORD? DROP UROKO-PLACE REPORT',
    ]) == [0] * 9

    # 2) Execute every word natively on MegaPad (direct + TASK/AWAIT in 1-engine mode)
    unary_cases = [
        ("SQUARE", 6, 36),
        ("SQUARE", -9, 81),
        ("CLAMP-POS", -5, 0),
        ("CLAMP-POS", 0, 0),
        ("CLAMP-POS", 12, 12),
        ("FACT", 0, 1),
        ("FACT", 1, 1),
        ("FACT", 7, 5040),
        ("FIB", 0, 0),
        ("FIB", 1, 1),
        ("FIB", 10, 55),
        ("COMPOSE-SQ", 6, 36),
        ("QUOT-SQ", 6, 36),
        ("COMPOSE-QUAD", 3, 81),
    ]
    for word, arg, expected in unary_cases:
        direct_val, task_status, task_val = machine.run([
            f"{arg} {word} REPORT",
            f"{arg} W' {word} TASK AWAIT REPORT REPORT",
        ])
        assert direct_val == expected, f"MegaPad direct {word}({arg}) = {direct_val}"
        assert task_status == 0 and task_val == expected, (
            f"MegaPad TASK/AWAIT {word}({arg}) = ({task_val}, {task_status})"
        )

    binary_cases = [
        ("SUM-PAIR", 19, 23, 42),
        ("SUM-PAIR", -7, 50, 43),
    ]
    for word, a, b, expected in binary_cases:
        mp_val = machine.run([f"{a} {b} {word} REPORT"])[0]
        assert mp_val == expected, f"MegaPad {word}({a}, {b}) = {mp_val}"

    # 3) Lower every word on-machine to LM-1 Lisp via UROKO-EMIT-LISP / UROKO-EMIT-CLOSURE
    emitted_square = machine.emit_lisp("SQUARE")
    emitted_clamp = machine.emit_lisp("CLAMP-POS")
    emitted_fact = machine.emit_lisp("FACT")
    emitted_fib = machine.emit_lisp("FIB")
    emitted_sumpair = machine.emit_lisp("SUM-PAIR")
    emitted_compose_sq = machine.emit_lisp("COMPOSE-SQ", closure=True)
    emitted_quot_sq = machine.emit_lisp("QUOT-SQ")
    emitted_compose_quad = machine.emit_lisp("COMPOSE-QUAD", closure=True)

    assert emitted_square == "(defun square (p0) (* p0 p0))"
    assert emitted_clamp == "(defun clamp-pos (p0) (if (< p0 0) 0 p0))"
    assert emitted_fact == "(defun fact (p0) (if (<= p0 1) 1 (* p0 (fact (- p0 1)))))"
    assert emitted_fib == "(defun fib (p0) (if (< p0 2) p0 (+ (fib (- p0 1)) (fib (- p0 2)))))"
    assert emitted_sumpair == (
        "(defun sum-pair (p0 p1) (let* ((v0 (cons p0 p1))) (+ (car v0) (cdr v0))))"
    )
    assert emitted_compose_sq == (
        "(defun square (p0) (* p0 p0))\n(defun compose-sq (p0) (square p0))"
    )
    assert emitted_quot_sq == "(defun quot-sq (p0) (* p0 p0))"
    assert emitted_compose_quad == (
        "(defun square (p0) (* p0 p0))\n"
        "(defun compose-quad (p0) (let* ((v0 (square p0))) (* v0 v0)))"
    )

    # 4) Compile & execute EVERY emitted Lisp program on LM-1's real C++ chiplet
    #    and verify bit-for-bit parity with MegaPad native execution!
    lisp_sources = {
        "SQUARE": (emitted_square, "square"),
        "CLAMP-POS": (emitted_clamp, "clamp-pos"),
        "FACT": (emitted_fact, "fact"),
        "FIB": (emitted_fib, "fib"),
        "COMPOSE-SQ": (emitted_compose_sq, "compose-sq"),
        "QUOT-SQ": (emitted_quot_sq, "quot-sq"),
        "COMPOSE-QUAD": (emitted_compose_quad, "compose-quad"),
    }
    for word, arg, expected in unary_cases:
        src, fn = lisp_sources[word]
        lm1_val = run_on_lm1(src, fn, arg)
        assert lm1_val == expected, (
            f"LM-1 {fn}({arg}) = {lm1_val}, MegaPad = {expected}; lisp:\n{src}"
        )

    for word, a, b, expected in binary_cases:
        lm1_val = run_on_lm1(emitted_sumpair, "sum-pair", a, b)
        assert lm1_val == expected, (
            f"LM-1 sum-pair({a}, {b}) = {lm1_val}, MegaPad = {expected}; "
            f"lisp:\n{emitted_sumpair}"
        )
