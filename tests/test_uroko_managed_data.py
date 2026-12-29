# SPDX-FileCopyrightText: 2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Live integration of Uroko Slice 3 with chiplet.f and the LM-1 C++ chiplet.

Boots MegaPad's hosted simulator with the real LM-1 chiplet runtime
attached on port 0, loads KDOS, ``chiplet.f``, and ``uroko.f``, starts
managed data with ``OBJ-START``, and exercises Uroko's real ``OBJ-SHAPE``
record registration, dual-ABI ``/H`` wrappers, handle-backed managed
``VARIABLE``s, automatic window splitting around ``2 OBJ-COLLECT``, and
automatic loop polling across real LM-1 moving garbage collections.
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
            # <main>/megapad/.git/worktrees/<name> -> <main>/lm1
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
_HOOK_IDS = iter(range(500_000, 1 << 30))


class LiveLM1Machine:
    """Hosted MegaPad simulator running KDOS + chiplet.f + uroko.f against LM-1."""

    def __init__(self, config: str = "", cores: int = 1):
        self.hook_id = next(_HOOK_IDS)
        memory = create_address_space(
            topology=Topology(full_cores=cores),
            bank0_size=1 << 20,
            external_size=EXT_SIZE,
            chiplet_ports=1,
        )
        runtime = MegaForthRuntime(memory=memory)
        runtime.chiplet_ports.attach_module(
            0,
            LIBRARY,
            "%s,hook_id=%d%s" % (BASE_CONFIG, self.hook_id, "," + config if config else ""),
        )
        self.lm1 = lm1_chiplet.attached_model(self.hook_id)
        assert self.lm1 is not None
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
            b'4096 ALLOCATE ABORT" src" CONSTANT _USRC\n'
            b'CREATE _UBUF 128 ALLOT\n',
            source_name="setup",
        )
        runtime.drain_uart_output()
        # Boot LM-1 and start managed data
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
        self.runtime.evaluate(b"_USRC REPORT\n")
        addr = int(_REPORT.findall(
            self.runtime.drain_uart_output().decode("latin-1"))[-1])
        self.memory.write_bytes(addr, data)
        return self.run([f"_USRC {len(data)} UROKO-EVAL REPORT UROKO-LAST-ERR REPORT"])

    def read_buf(self, length: int) -> bytes:
        addr = self.run(["_UBUF REPORT"])[0]
        return self.memory.read_bytes(addr, length)


STUDY_CONCEPT_MAP = """\
RECORD concept ( name: string  links: list( concept )  seen: u )
RECORD note ( body: string )
VARIABLE shown ( holds: concept )

: NEW-CONCEPT ( s: span -- c: concept )
    OBJ-STRING THROW OBJ-NIL 0 MAKE-concept THROW ;

: TITLE ( buf: span  c: concept -- n: u )
    concept.name -ROT OBJ>SPAN THROW ;

: BUMP-SEEN ( c: concept -- )
    DUP concept.seen 1+ SWAP concept.seen! THROW ;

: ADD-LINK ( a: concept  b: concept -- )
    OVER concept.links OBJ-CONS THROW SWAP concept.links! THROW ;

: COUNT-LINKS ( c: concept -- n: u )
    concept.links 0 SWAP
    BEGIN DUP OBJ-NIL <> WHILE
        OBJ-CDR THROW SWAP 1+ SWAP
    REPEAT DROP ;

: SUM-LINK-SEEN ( c: concept -- sum: u )
    concept.links 0 SWAP
    BEGIN DUP OBJ-NIL <> WHILE
        DUP OBJ-CAR THROW >concept THROW concept.seen ROT + SWAP
        OBJ-CDR THROW
    REPEAT DROP ;

: SET-SHOWN ( h: handle( concept ) -- )
    OBJ-GET THROW shown ! ;

: SHOW-TITLE ( buf: span -- n: u )
    shown @ TITLE ;

: SHOW-SEEN ( -- n: u )
    shown @ concept.seen ;

: COLLECT-MID ( h: handle( concept ) -- n: u )
    OBJ-GET THROW DUP BUMP-SEEN 2 OBJ-COLLECT THROW concept.seen ;
"""


def test_uroko_study_concept_map_survives_lm1_moving_gc() -> None:
    machine = LiveLM1Machine()
    assert machine.run(["5 1 UROKO-OWNER!", "UROKO-OWNER@ REPORT REPORT"]) == [1, 5]

    # Compile full Study Concept Map module directly against live LM-1
    assert machine.eval_uroko(STUDY_CONCEPT_MAP) == [0, 0]

    # Real LM-1 shape registration via OBJ-SHAPE (shapes >= 0x100)
    shapes_info = machine.run([
        'S" concept" UROKO-RECORD? REPORT UROKO-RECORD-SHAPE REPORT',
        'S" note" UROKO-RECORD? REPORT UROKO-RECORD-SHAPE REPORT',
        "UROKO-METRICS REPORT REPORT REPORT REPORT",
    ])
    assert shapes_info[0] == -1 and shapes_info[1] >= 0x100
    assert shapes_info[2] == -1 and shapes_info[3] >= 0x100
    assert shapes_info[1] != shapes_info[3]
    assert machine.lm1.md(lm1_chiplet.MD_SHAPES) >= 2
    # Metrics (TOS-first: wrappers, handles, polls, wins):
    # - wrappers: NEW-CONCEPT/H, TITLE/H, BUMP-SEEN/H, ADD-LINK/H, COUNT-LINKS/H, SUM-LINK-SEEN/H = 6
    # - polls: COUNT-LINKS, SUM-LINK-SEEN = 2
    # - handles: shown ! (1) + COUNT-LINKS loop (1) + SUM-LINK-SEEN loop (1) + COLLECT-MID wait spill (1) = 4
    # - wins: SET-SHOWN (1) + SHOW-TITLE (1) + SHOW-SEEN (1) + COLLECT-MID (2) = 5
    assert shapes_info[4:] == [6, 4, 2, 5]

    # Build a 3-concept graph via auto-generated /H wrappers and store root in `shown`
    setup_res = machine.run([
        "VARIABLE H-ROOT  VARIABLE H-A  VARIABLE H-B  VARIABLE R-PRE  VARIABLE EP-PRE",
        'S" Root" NEW-CONCEPT/H H-ROOT !',
        'S" Alpha" NEW-CONCEPT/H H-A !',
        'S" Beta" NEW-CONCEPT/H H-B !',
        "H-A @ BUMP-SEEN/H",
        "H-B @ BUMP-SEEN/H  H-B @ BUMP-SEEN/H",
        "H-ROOT @ H-A @ ADD-LINK/H",
        "H-ROOT @ H-B @ ADD-LINK/H",
        "H-ROOT @ SET-SHOWN",
        # Verify shape ID in real LM-1 header matches registered shape, and capture pre-GC address
        ": SNAP-PRE OBJ-OPEN THROW H-ROOT @ OBJ-GET THROW DUP R-PRE ! "
        "OBJ-SHAPE@ THROW REPORT OBJ-CLOSE ; SNAP-PRE",
        "_HOLD@ 3 RSHIFT DUP EP-PRE ! REPORT",
        # Also verify >concept rejects a `note` record in live LM-1 mode
        ': CHK-NOTE OBJ-OPEN THROW S" hi" OBJ-STRING THROW MAKE-note THROW '
        ">concept REPORT REPORT OBJ-CLOSE ; CHK-NOTE",
    ])
    assert setup_res == [shapes_info[1], 0, -1, 0]

    # Promote to old generation (4 young collections), snapshot pre-GC address,
    # then run a full moving GC (2 OBJ-COLLECT) that relocates every old object!
    gc_res = machine.run([
        "0 OBJ-COLLECT REPORT  0 OBJ-COLLECT REPORT  0 OBJ-COLLECT REPORT  0 OBJ-COLLECT REPORT",
        ": SNAP-OLD OBJ-OPEN THROW H-ROOT @ OBJ-GET THROW R-PRE ! OBJ-CLOSE ; SNAP-OLD",
        "2 OBJ-COLLECT REPORT",
        "OBJ-COLLECTED REPORT REPORT",
        ": SNAP-POST OBJ-OPEN THROW H-ROOT @ OBJ-GET THROW R-PRE @ <> REPORT OBJ-CLOSE ; SNAP-POST",
    ])
    assert gc_res[0:5] == [0, 0, 0, 0, 0]
    epoch_after = gc_res[5]
    live_bytes = gc_res[6]
    moved_flag = gc_res[7]
    assert epoch_after > 0
    assert live_bytes > 0
    assert moved_flag == -1, "H-ROOT object did not relocate during 2 OBJ-COLLECT"
    assert machine.lm1.md(lm1_chiplet.MD_MOVED) > 0

    # After real LM-1 moving GC: every /H wrapper, shown variable, cons list, string & raw field works!
    post_res = machine.run([
        "_UBUF 64 H-ROOT @ TITLE/H REPORT",
        "_UBUF 64 SHOW-TITLE REPORT",
        "H-ROOT @ BUMP-SEEN/H",
        "SHOW-SEEN REPORT",
        "H-ROOT @ COUNT-LINKS/H REPORT",
        "H-ROOT @ SUM-LINK-SEEN/H REPORT",
        # Trigger ANOTHER live moving GC mid-word while a raw concept ref sits on the data stack!
        "H-ROOT @ COLLECT-MID REPORT",
        "OBJ-COLLECTED REPORT DROP",
    ])
    assert post_res[:7] == [4, 4, 1, 2, 3, 2, epoch_after + 1]
    assert machine.read_buf(4) == b"Root"

    # Release owner (5, 1) and confirm zero leaked handles and zero live bytes after full mark
    rel_res = machine.run([
        "5 1 OBJ-OWNER-RELEASE REPORT",
        "1 OBJ-COLLECT REPORT",
        "OBJ-COLLECTED DROP REPORT",
        "_OBJ-LIVE @ REPORT",
    ])
    assert rel_res == [0, 0, 0, 0]


def test_uroko_auto_poll_re_roots_live_list_under_live_lm1_hold() -> None:
    """An auto-polled Uroko loop walking an LM-1 cons list lets a concurrent
    core-1 moving GC (2 OBJ-COLLECT) relocate every cons cell and concept
    mid-loop, re-roots its live list cursor via a temp handle, and leaks none."""
    machine = LiveLM1Machine(cores=2)
    assert machine.run(["7 1 UROKO-OWNER!"]) == []
    assert machine.eval_uroko(STUDY_CONCEPT_MAP) == [0, 0]

    # Build a 4-link concept list and promote to old gen so 2 OBJ-COLLECT moves it
    assert machine.run([
        "VARIABLE HR  VARIABLE R0  VARIABLE C1-IOR  VARIABLE C1-DONE",
        ": C1-COLLECT2 2 OBJ-COLLECT C1-IOR ! TRUE C1-DONE ! ;",
        ": C1 ( xt -- ) FALSE C1-DONE ! 1 CORE-RUN ;",
        ": WAITHELD BEGIN _HOLD@ H-HELD AND 0= WHILE 0 _CHIP-ACK REPEAT ;",
        ": C1-WAIT 0 BEGIN 1+ 0 _CHIP-ACK C1-DONE @ OVER 2000000 = OR UNTIL DROP ;",
        'S" Hub" NEW-CONCEPT/H HR !',
        'S" N1" NEW-CONCEPT/H DUP BUMP-SEEN/H HR @ SWAP ADD-LINK/H',
        'S" N2" NEW-CONCEPT/H DUP BUMP-SEEN/H DUP BUMP-SEEN/H HR @ SWAP ADD-LINK/H',
        'S" N3" NEW-CONCEPT/H DUP BUMP-SEEN/H HR @ SWAP ADD-LINK/H',
        'S" N4" NEW-CONCEPT/H DUP BUMP-SEEN/H HR @ SWAP ADD-LINK/H',
        "0 OBJ-COLLECT THROW  0 OBJ-COLLECT THROW  0 OBJ-COLLECT THROW  0 OBJ-COLLECT THROW",
        "HR @ COUNT-LINKS/H REPORT",
        "HR @ SUM-LINK-SEEN/H REPORT",
    ]) == [4, 5]

    moved_before = machine.lm1.md(lm1_chiplet.MD_MOVED)
    # Open a window on core 0, start a moving 2 OBJ-COLLECT on core 1 until HELD is set,
    # then run SUM-LINK-SEEN (ref-ABI with auto-poll). Iteration 1's auto-poll spills the
    # live cons cursor, lets the moving GC relocate every object, and finishes the walk!
    got = machine.run([
        "OBJ-OPEN THROW HR @ OBJ-GET THROW R0 !",
        "' C1-COLLECT2 C1 WAITHELD",
        "_HOLD@ 3 RSHIFT REPORT",
        "R0 @ SUM-LINK-SEEN REPORT",
        "_HOLD@ 3 RSHIFT REPORT",
        "OBJ-CLOSE C1-WAIT C1-IOR @ REPORT",
        "7 1 OBJ-OWNER-RELEASE REPORT",
        "_OBJ-LIVE @ REPORT",
    ])
    ep_before, total_seen, ep_after, c1_ior, rel_ior, live_handles = got
    assert total_seen == 5
    assert ep_after == ep_before + 1, "auto-poll did not let the waiting moving GC pass"
    assert c1_ior == 0
    assert machine.lm1.md(lm1_chiplet.MD_MOVED) > moved_before
    assert rel_ior == 0
    assert live_handles == 0


def test_uroko_stale_handle_exception_closes_auto_window_and_allows_gc() -> None:
    """When an auto-windowed Uroko word (including branched / wait-split forms)
    throws OBJ-E-STALE (-1103) inside an auto-window, _U-SAFE-RUN closes the
    LM-1 managed-data window and drops any temp spill handles before re-throwing,
    so an immediate live 2 OBJ-COLLECT completes cleanly instead of wedging."""
    machine = LiveLM1Machine()
    assert machine.run(["9 1 UROKO-OWNER!"]) == []
    extra_words = (
        STUDY_CONCEPT_MAP
        + "\n: BRANCH-SEEN ( f: flag -- n: u )\n"
        + "    IF shown @ concept.seen ELSE 0 THEN ;\n"
    )
    assert machine.eval_uroko(extra_words) == [0, 0]

    # Create a concept, point `shown` at it, drop the user handle and then
    # explicitly drop `shown`'s own handle so `shown` holds a stale handle!
    res = machine.run([
        "VARIABLE H-TMP",
        'S" Live" NEW-CONCEPT/H DUP SET-SHOWN H-TMP !',
        "H-TMP @ OBJ-DROP THROW",
        "shown @ OBJ-DROP THROW",
        # 1) Branched auto-window word hits OBJ-E-STALE (-1103) inside IF branch
        "TRUE ' BRANCH-SEEN CATCH REPORT DROP _U-WDEP@ REPORT _U-HSP@ REPORT",
        # 2) SHOW-TITLE hits OBJ-E-STALE (-1103) inside straight auto-window
        "_UBUF 64 ' SHOW-TITLE CATCH REPORT 2DROP _U-WDEP@ REPORT _U-HSP@ REPORT",
        # 3) Wait-split word COLLECT-MID hits OBJ-E-STALE (-1103) on stale handle arg
        "shown @ ' COLLECT-MID CATCH REPORT DROP _U-WDEP@ REPORT _U-HSP@ REPORT",
        # Immediately run a live LM-1 moving collection: MUST succeed (ior=0), not wedge!
        "2 OBJ-COLLECT REPORT",
        "9 1 OBJ-OWNER-RELEASE REPORT",
        "_OBJ-LIVE @ REPORT",
    ])
    assert res == [
        -1103, 0, 0,   # BRANCH-SEEN threw OBJ-E-STALE, auto-window & hsp closed
        -1103, 0, 0,   # SHOW-TITLE threw OBJ-E-STALE, auto-window & hsp closed
        -1103, 0, 0,   # COLLECT-MID threw OBJ-E-STALE, auto-window & hsp closed
        0,             # 2 OBJ-COLLECT succeeded cleanly (window not wedged!)
        0,             # owner release clean
        0,             # zero leaked LM-1 handles
    ]
