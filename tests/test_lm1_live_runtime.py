# SPDX-FileCopyrightText: 2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Live end-to-end MegaPad <-> LM-1 Lisp runtime integration test.

Boots LM-1's real 21.6 KiB Lisp runtime image (``lm1.runtime_image``) over
MegaPad's real C++ chiplet port bridge (``CHIP-BOOT``) on the hosted MegaPad
simulator and verifies — with zero mocks and zero Python compiler calls in the
execution loop:

1. Pure LM-1 Lisp runtime boot (``runtime=0, mem=512K``):
   - ``CHIP-BOOT`` -> ``LTASK-START`` -> ``LTASK-READY?``
   - ``LTASK-PING``, ``LTASK-EVAL-LISP`` (negative fixnums, multi-arg, error
     recovery without wedging the runtime), and ``LTASK-EXEC-CODE`` (real
     assembled LM-1 code under Family 8 ``MKCAP`` ``PERM_X`` + User-mode
     capability/privilege trap recovery).
   - Live on-machine Uroko ``TASK`` / ``AWAIT`` / ``TASK-DONE?`` /
     ``TASK-CANCEL`` dispatch from ``uroko.f`` (`UROKO-EMIT-CLOSURE` ->
     `LTASK-SUBMIT-LISP` -> real LM-1 on-chip Lisp reader & evaluator) with
     bit-for-bit parity between 1-engine MegaPad (``UENG-MEGAPAD``) and
     2-engine live LM-1 (``UENG-LM1``), including concurrent in-flight tasks.
2. Combined Leviathan boot (``runtime=1, mem=512K``):
   - One ``CHIP-BOOT`` brings up BOTH Class 1 (Managed Data ``OBJ-START`` with
     real moving GC) AND Class 3 (Live LM-1 Lisp Tasks ``LTASK-START``) on the
     same port simultaneously.
   - MegaPad allocates a managed-data cons pair in shared memory (`OBJ-CONS`),
     passes it to a live Uroko ``TASK`` running on ``UENG-LM1`` whose on-chip
     LM-1 Lisp runtime reads ``car``/``cdr`` directly across the host link from
     MegaPad external memory, matches 1-engine MegaPad bit-for-bit, and
     survives a full moving GC (`2 OBJ-COLLECT`) with zero leaked handles.
3. Live Akashic ``chiplet-bridge.f`` composition (when sibling ``akashic``
   checkout is present):
   - ``CHIPLET-BIND!`` discovers ``CHIPLET-AVAILABLE?``, ``CHIPLET-MANAGED?``,
     and ``CHIPLET-TASKS?`` live, and executes ``CHIPLET-TASK-EVAL-LISP``
     directly on the booted LM-1 chiplet.
"""

from __future__ import annotations

import os
import re
import struct
import sys
from pathlib import Path

import pytest

MEGAPAD = Path(__file__).resolve().parents[1]


def _find_sibling(name: str, env_var: str, sentinel: str) -> Path | None:
    candidates = []
    if os.environ.get(env_var):
        candidates.append(Path(os.environ[env_var]))
    if os.environ.get("FE_WORKSPACE"):
        candidates.append(Path(os.environ["FE_WORKSPACE"]) / name)
    candidates.extend([
        Path(__file__).absolute().parents[2] / name,
        MEGAPAD.parent / name,
    ])
    git_dir = MEGAPAD / ".git"
    if git_dir.is_file():
        text = git_dir.read_text(encoding="utf-8").strip()
        if text.startswith("gitdir:"):
            common = Path(text.split(":", 1)[1].strip()).resolve()
            if common.parent.name == "worktrees":
                candidates.append(common.parents[3] / name)
    for cand in candidates:
        if (cand / sentinel).is_file():
            return cand
    return None


LM1 = _find_sibling("lm1", "LM1_ROOT", "emu/lm1/runtime_image.py")
if LM1 is None:
    pytest.skip("no LM-1 checkout with runtime_image.py", allow_module_level=True)
sys.path.insert(0, str(LM1 / "emu"))
os.environ["MEGAPAD_ROOT"] = str(MEGAPAD)

from lm1 import chiplet as lm1_chiplet  # noqa: E402
from lm1.asm import Assembler  # noqa: E402
from lm1.runtime_image import build_runtime_image  # noqa: E402
from lm1.word import tag_fixnum, untag_fixnum  # noqa: E402

from simulator.errors import ForthAbort  # noqa: E402
from simulator.memory import EXTERNAL_BASE  # noqa: E402
from simulator.platform import Topology, create_address_space  # noqa: E402
from simulator.runtime import MegaForthRuntime  # noqa: E402

LIBRARY = lm1_chiplet.ensure_library()
RUNTIME_IMAGE = build_runtime_image()
KDOS = (MEGAPAD / "kdos.f").read_text(encoding="utf-8")
CHIPLET = (MEGAPAD / "chiplet.f").read_text(encoding="utf-8")
UROKO = (MEGAPAD / "uroko.f").read_text(encoding="utf-8")
EXT_SIZE = 16 << 20

_REPORT = re.compile(r"<(-?\d+) >")
_HOOK_IDS = iter(range(820_000, 1 << 30))


UROKO_LIVE_PROGRAM = """\
: SQUARE ( n: n -- n: n )
    DUP * ;

: CLAMP-POS ( n: n -- n: n )
    DUP 0< IF DROP 0 ELSE THEN ;

: SUB-FIVE ( n: n -- n: n )
    -5 + ;

: FACT ( n: n -- n: n )
    DUP 1 <= IF DROP 1 ELSE DUP 1- RECURSE * THEN ;

: FIB ( n: n -- n: n )
    DUP 2 < IF ELSE DUP 1- RECURSE SWAP 2 - RECURSE + THEN ;

: COMPOSE-SQ ( n: n -- n: n )
    W' SQUARE CALL ;

: QUOT-SQ ( n: n -- n: n )
    { DUP * } CALL ;

: COMPOSE-QUAD ( n: n -- n: n )
    W' SQUARE CALL { DUP * } CALL ;

: TILE-SCORE ( a: tiles  b: tiles -- acc: n )
    TILE-DOT ;
"""

UROKO_SHARED_PAIR_PROGRAM = """\
: PAIR-SUM ( p: list -- s: n )
    DUP OBJ-CAR THROW OBJ>INT THROW
    SWAP OBJ-CDR THROW OBJ>INT THROW + ;

: RUN-PAIR-TASK ( a: n  b: n -- s: n )
    SWAP INT>OBJ THROW SWAP INT>OBJ THROW
    OBJ-CONS THROW
    W' PAIR-SUM TASK AWAIT DROP ;
"""


class LiveLM1Harness:
    """MegaPad hosted simulator booting LM-1's real Lisp runtime image."""

    def __init__(self, *, runtime_managed: bool = False) -> None:
        self.hook_id = next(_HOOK_IDS)
        memory = create_address_space(
            topology=Topology(full_cores=1),
            bank0_size=1 << 20,
            external_size=EXT_SIZE,
            chiplet_ports=1,
        )
        runtime = MegaForthRuntime(memory=memory)
        # mem=512K keeps LM-1 local SRAM strictly below MegaPad EXT_MEM_BASE
        # (0x0010_0000) so MegaPad lent memory routes cleanly across the link.
        cfg = (
            f"runtime={1 if runtime_managed else 0},mem=512K,"
            f"heap_block=0x10000,region_bytes=0x400,hook_id={self.hook_id}"
        )
        runtime.chiplet_ports.attach_module(0, LIBRARY, cfg)
        # 20 us simulated tick at ~200 MHz LM-1 corresponds to ~4096 LM-1
        # instructions per chiplet step (default 64 is for tiny micro-benches).
        runtime.chiplet_ports.set_budget(0, 4096)
        now = [0]

        def monotonic_ns() -> int:
            now[0] += 20_000
            return now[0]

        runtime.rtc.bind_monotonic_clock(monotonic_ns)
        self.memory = memory
        self.runtime = runtime
        runtime.evaluate(KDOS.encode(), source_name="kdos.f")
        runtime.evaluate(b"ENTER-USERLAND\n", source_name="userland")
        runtime.evaluate(CHIPLET.encode(), source_name="chiplet.f")
        runtime.evaluate(UROKO.encode(), source_name="uroko.f")
        runtime.evaluate(b': REPORT ( x -- ) ." <" . ." >" ;', source_name="setup")
        runtime.evaluate(
            b'8192 ALLOCATE ABORT" src" CONSTANT _USRC\n'
            b'4096 ALLOCATE ABORT" buf" CONSTANT _UBUF\n',
            source_name="setup",
        )
        # Stage the real LM-1 Lisp runtime image in MegaPad external memory
        # through KDOS XMEM-ALLOT so CHIP-BOOT lends it read-only cleanly.
        img_len = len(RUNTIME_IMAGE)
        runtime.drain_uart_output()
        img_addr = self.run([f"{img_len} 64 + XMEM-ALLOT REPORT"])[0]
        img_aligned = (img_addr + 63) & ~63
        self.memory.write_bytes(img_aligned, RUNTIME_IMAGE)
        self.img_addr = img_aligned
        self.img_len = img_len
        assert self.run([f"{img_aligned} {img_len} 0 CHIP-BOOT REPORT"]) == [0]

    def run(self, lines: list[str], *, budget: int = 800_000_000) -> list[int]:
        for line in lines:
            try:
                self.runtime.evaluate(line.encode(), step_budget=budget)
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

    def write_buf(self, data: bytes) -> tuple[int, int]:
        addr = self.run(["_UBUF REPORT"])[0]
        self.memory.write_bytes(addr, data)
        return addr, len(data)


def test_live_lm1_lisp_runtime_and_uroko_two_engine_parity() -> None:
    """Boot real LM-1 Lisp runtime (runtime=0), verify Class 3 ops and
    bit-for-bit 1-engine vs live 2-engine Uroko TASK parity."""
    m = LiveLM1Harness(runtime_managed=False)

    # 1) Start Class 3 task service and verify liveness + auto-detection
    assert m.run([
        "0 LTASK-START REPORT",
        "LTASK-READY? REPORT",
        "UROKO-MACHINE@ REPORT REPORT",
        "0x123456 LTASK-PING REPORT REPORT",
    ]) == [0, -1, -1, -1, 0, 0x123456]

    # 2) Direct LTASK-EVAL-LISP: negative fixnums, 2-arg call, and parse-error recovery
    expr = b"(+ -7 (* -5 3))"
    addr, n = m.write_buf(expr)
    ior, raw = m.run([f"{addr} {n} 0 0 LTASK-EVAL-LISP REPORT REPORT"])
    assert ior == 0 and untag_fixnum(raw) == -22

    # Multi-arg (2 args via LTASK-SUBMIT-LISP-ARGS + LTASK-AWAIT)
    fn2 = b"(defun add-scaled (a b) (+ (* a 10) b))"
    s_addr, s_len = m.write_buf(fn2)
    args_addr = s_addr + 256
    m.memory.write_bytes(args_addr, struct.pack("<QQ", tag_fixnum(-4), tag_fixnum(7)))
    ior, tag = m.run([f"{s_addr} {s_len} {args_addr} 2 LTASK-SUBMIT-LISP-ARGS REPORT REPORT"])
    assert ior == 0 and tag > 0
    st, raw = m.run([f"{tag} LTASK-AWAIT REPORT REPORT"])
    assert st == 0 and untag_fixnum(raw) == -33

    # Syntax error fails cleanly and runtime stays healthy for subsequent requests
    bad = b"(+ 1 2"
    b_addr, b_len = m.write_buf(bad)
    ior, _ = m.run([f"{b_addr} {b_len} 0 0 LTASK-EVAL-LISP REPORT REPORT"])
    assert ior != 0
    assert m.run(["99 LTASK-PING REPORT REPORT"]) == [0, 99]

    # 3) Direct LTASK-EXEC-CODE under Family 8 MKCAP PERM_X User-mode sandbox
    asm = Assembler()
    good_words = asm.assemble_to_words("""
        ADD.FIX r1, r1, r2
        ADD.FIX.IMM r1, r1, 2
        RET
    """)
    good_bytes = b"".join(struct.pack("<I", w) for w in good_words)
    c_addr, c_len = m.write_buf(good_bytes)
    ior, raw = m.run([
        f"{c_addr} {c_len} {tag_fixnum(19)} {tag_fixnum(22)} LTASK-EXEC-CODE REPORT REPORT"
    ])
    assert ior == 0 and untag_fixnum(raw) == 42

    # Privileged instruction in User mode traps TRAP_PRIVILEGE without wedging runtime
    bad_words = asm.assemble_to_words("""
        CTL.RD r1, r0, 0
        RET
    """)
    bad_bytes = b"".join(struct.pack("<I", w) for w in bad_words)
    c_addr, c_len = m.write_buf(bad_bytes)
    ior, cause = m.run([
        f"{c_addr} {c_len} 0 0 LTASK-EXEC-CODE REPORT REPORT"
    ])
    assert ior != 0 and cause == 0x62  # TRAP_PRIVILEGE
    assert m.run(["777 LTASK-PING REPORT REPORT"]) == [0, 777]

    # 4) Live Uroko TASK / AWAIT 1-engine vs 2-engine bit-for-bit parity!
    assert m.eval_uroko(UROKO_LIVE_PROGRAM) == [0, 0]

    cases = [
        ("SQUARE", 6, 36),
        ("SQUARE", -9, 81),
        ("CLAMP-POS", -5, 0),
        ("CLAMP-POS", 0, 0),
        ("CLAMP-POS", 12, 12),
        ("SUB-FIVE", 2, -3),
        ("SUB-FIVE", -10, -15),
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
    for word, arg, expected in cases:
        # 1-engine (MegaPad local)
        m.run(["0 -1 UROKO-MACHINE!"])
        eng1, st1, v1 = m.run([
            f"{arg} W' {word} TASK DUP UROKO-TASK-ENGINE REPORT AWAIT REPORT REPORT"
        ])
        # 2-engine (live booted LM-1 chiplet!)
        m.run(["-1 -1 UROKO-MACHINE!"])
        eng2, st2, v2 = m.run([
            f"{arg} W' {word} TASK DUP UROKO-TASK-ENGINE REPORT AWAIT REPORT REPORT"
        ])
        assert eng1 == 0 and st1 == 0 and v1 == expected, (
            f"1-engine {word}({arg}) -> eng={eng1}, v={v1}, st={st1}"
        )
        assert eng2 == 1 and st2 == 0 and v2 == expected, (
            f"2-engine live LM-1 {word}({arg}) -> eng={eng2}, v={v2}, st={st2}"
        )

    # 5) Concurrent in-flight Uroko tasks on live LM-1 + TASK-CANCEL
    m.run(["-1 -1 UROKO-MACHINE!"])
    st_a, val_a, st_b, val_b = m.run([
        "7 W' FACT TASK CONSTANT _T1",
        "10 W' FIB TASK CONSTANT _T2",
        "_T1 AWAIT REPORT REPORT",
        "_T2 AWAIT REPORT REPORT",
    ])
    assert (st_a, val_a) == (0, 5040), f"_T1 FACT(7) -> {(st_a, val_a)}"
    assert (st_b, val_b) == (0, 55), f"_T2 FIB(10) -> {(st_b, val_b)}"

    # Verify TASK-CANCEL marks task cancelled cleanly without wedging LM-1
    done_c, st_c, _, ping_ior, ping_val = m.run([
        "6 W' SQUARE TASK DUP TASK-CANCEL DUP TASK-DONE? REPORT AWAIT REPORT REPORT",
        "555 LTASK-PING REPORT REPORT",
    ])
    assert done_c == -1 and st_c == -1  # UTX-CANCELLED = -1
    assert ping_ior == 0 and ping_val == 555


def test_combined_leviathan_managed_data_and_live_lm1_tasks() -> None:
    """Single CHIP-BOOT with runtime=1 brings up BOTH Class 1 (Managed Data +
    moving GC) and Class 3 (Live LM-1 Lisp Tasks) on port 0, passes a MegaPad
    shared-heap cons pair to a live LM-1 Uroko TASK, and survives 2 OBJ-COLLECT."""
    m = LiveLM1Harness(runtime_managed=True)

    # Bring up BOTH Class 1 (Managed Data) and Class 3 (Lisp Tasks) on port 0
    assert m.run([
        "0 OBJ-START REPORT",
        "0 LTASK-START REPORT",
        "OBJ-ENGINE REPORT REPORT",
        "LTASK-READY? REPORT",
    ]) == [0, 0, 0, 1, -1]

    # Define Uroko words: PAIR-SUM (placed on LM-1) and RUN-PAIR-TASK (allocates
    # a shared-heap cons cell on MegaPad, lends it via TASK to PAIR-SUM, and
    # awaits the result across an auto-split window!).
    assert m.eval_uroko(UROKO_SHARED_PAIR_PROGRAM) == [0, 0]
    assert m.run(['S" PAIR-SUM" UROKO-WORD? DROP UROKO-PLACE REPORT']) == [1]

    # Run RUN-PAIR-TASK in 1-engine mode (MegaPad local) and 2-engine mode
    # (live LM-1 reading car/cdr across the host link from MegaPad external
    # memory!), then trigger a full moving GC and verify 0 leaked handles.
    out = m.run([
        "1 1 UROKO-OWNER!",
        "0 -1 UROKO-MACHINE!",
        "19 23 RUN-PAIR-TASK REPORT",
        "-7 50 RUN-PAIR-TASK REPORT",
        "-1 -1 UROKO-MACHINE!",
        "19 23 RUN-PAIR-TASK REPORT",
        "-7 50 RUN-PAIR-TASK REPORT",
        "2 OBJ-COLLECT REPORT",
        "1 1 OBJ-OWNER-RELEASE REPORT",
        "4242 LTASK-PING REPORT REPORT",
    ])
    assert out == [42, 43, 42, 43, 0, 0, 0, 4242], f"combined Leviathan mismatch: {out}"

    # If sibling Akashic checkout exists, also verify Akashic chiplet-bridge.f
    # discovers BOTH live Managed Data and live LM-1 Tasks cleanly!
    akashic = _find_sibling("akashic", "AKASHIC_ROOT", "akashic/runtime/chiplet-bridge.f")
    if akashic is not None:
        for rel in (
            "akashic/utils/uint-range.f",
            "akashic/utils/memory-span.f",
            "akashic/runtime/chiplet-bridge.f",
        ):
            lines = [
                ln for ln in (akashic / rel).read_text(encoding="utf-8").splitlines()
                if not ln.lstrip().startswith("REQUIRE ")
            ]
            m.runtime.evaluate(("\n".join(lines) + "\n").encode(), source_name=rel)
        m.runtime.drain_uart_output()
        expr = b"(+ 100 -58)"
        addr, length = m.write_buf(expr)
        bridge_out = m.run([
            "CHIPLET-AVAILABLE? REPORT",
            "CHIPLET-MANAGED? REPORT",
            "CHIPLET-TASKS? REPORT",
            f"{addr} {length} 0 0 CHIPLET-TASK-EVAL-LISP REPORT REPORT",
        ])
        assert bridge_out[0:3] == [-1, -1, -1]
        assert bridge_out[3] == 0 and untag_fixnum(bridge_out[4]) == 42
