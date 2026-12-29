# SPDX-FileCopyrightText: 2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Tests for chiplet.f Part 9a extensions (LEND, ASK, Class 3 tasks,
Class 4 borrowed tile work) and live Uroko LM-1 TASK dispatch.

Drives ``chiplet.f`` and ``uroko.f`` on the hosted MegaPad simulator against
``ManualChiplet`` over the real C++ chiplet port bridge (so every ring read,
write, lent-range admission check, doorbell, and ``TACC-RELAY`` window write
passes through ``shared/accel/chiplet_port.cpp``). When the sibling ``lm1``
checkout is present, Class 3 Lisp tasks are compiled and executed on LM-1's
real compiler, assembler, and C++ emulator.
"""

from __future__ import annotations

import os
import re
import struct
import sys
from pathlib import Path
from typing import Callable

import pytest

import _megaforth_native  # noqa: F401
from simulator.errors import ForthAbort
from simulator.platform import Topology, create_address_space
from simulator.runtime import MegaForthRuntime

MEGAPAD = Path(__file__).resolve().parents[1]
KDOS = (MEGAPAD / "kdos.f").read_text(encoding="utf-8")
CHIPLET = (MEGAPAD / "chiplet.f").read_text(encoding="utf-8")
UROKO = (MEGAPAD / "uroko.f").read_text(encoding="utf-8")

EXT_SIZE = 16 << 20
WINDOW_BASE = 0x0100_0000_0000_0000
MASK64 = (1 << 64) - 1

OP_CANCEL = 1
OP_OFFER = 2
OP_LEND = 3
OP_ASK = 4
REPLY_BIT = 1 << 16

CHIP_OK = 0
CHIP_UNSUPPORTED = 1
CHIP_CANCELLED = 2
CHIP_FAILED = 3
CHIP_REFUSED = 4

OBJ_CLASS = 1
SANDBOX_CLASS = 2
TASK_CLASS = 3
TILE_CLASS = 4

LTASK_OP_EVAL_LISP = 0x100
LTASK_OP_EXEC_CODE = 0x101
LTASK_OP_PING = 0x102

TILE_OP_RUN = 0x100
TILE_E_KERNEL = 0x100
TILE_E_INPUT = 0x101
TILE_E_OUTPUT = 0x102
TILE_E_STORE = 0x103

_REPORT = re.compile(r"<(-?\d+) >")


def _find_lm1() -> Path | None:
    candidates = []
    if os.environ.get("LM1_ROOT"):
        candidates.append(Path(os.environ["LM1_ROOT"]))
    if os.environ.get("FE_WORKSPACE"):
        candidates.append(Path(os.environ["FE_WORKSPACE"]) / "lm1")
    candidates.extend([
        Path(__file__).absolute().parents[2] / "lm1",
        MEGAPAD.parent / "lm1",
    ])
    for cand in candidates:
        if (cand / "emu" / "lm1" / "chiplet.py").is_file():
            return cand
    return None


def _eval_lisp_on_lm1(lisp_source: str, tagged_args: list[int]) -> int:
    """Compile and execute LISP_SOURCE on LM-1, returning the raw 64-bit tagged word in r1."""
    lm1_root = _find_lm1()
    assert lm1_root is not None
    if str(lm1_root / "emu") not in sys.path:
        sys.path.insert(0, str(lm1_root / "emu"))
    os.environ["MEGAPAD_ROOT"] = str(MEGAPAD)
    from lm1 import chiplet as lm1_chiplet
    from lm1.asm import Assembler
    from lm1.compiler import Compiler, parse

    forms = parse(lisp_source)
    # Entry function is the last (defun name ...) form emitted by UROKO-EMIT-CLOSURE
    fn_name = None
    for form in forms:
        if isinstance(form, list) and len(form) >= 2 and form[0] == "defun":
            fn_name = form[1]
    assert fn_name is not None, f"no defun in {lisp_source!r}"

    cc = Compiler()
    cc._emit_label("_start")
    cc._emit_instr("LI sp, 0x3FF8")
    cc._emit_instr("LI fp, 0")
    cc._emit_instr("BR _call_entry")
    cc._emit("")
    cc.compile_toplevel(forms)
    cc._emit_label("_call_entry")
    cc.emit_call_main(fn_name)
    os_words = Assembler().assemble_to_words(cc.get_output())

    emu = lm1_chiplet.Emulator(
        mem_size=1024 * 1024,
        nursery_base=0x3_0000,
        nursery_size=0x1_0000,
        oldgen_base=0x5_0000,
        oldgen_size=0x2_0000,
    )
    emu.mem.load_instructions(0, os_words)
    for t in emu.threads:
        t.pc = 0
    for i, val in enumerate(tagged_args, start=1):
        emu.thread.regs[i] = val & MASK64
    emu.run(max_instructions=200_000)
    return emu.thread.regs[1] & MASK64


class ChipletPair:
    """Chiplet-side view of a MegaPad queue pair (chiplet-link.md s8)."""

    def __init__(self, chiplet, rec_words: list[int]) -> None:
        self.chiplet = chiplet
        self.to_ring = rec_words[0]     # MegaPad writes, chiplet reads
        self.to_head = rec_words[1]     # chiplet writes HEAD
        self.from_ring = rec_words[2]   # chiplet writes, MegaPad reads
        self.from_head = rec_words[3]   # MegaPad writes HEAD
        self.to_cap = rec_words[4] & 0xFFFFFFFF
        self.from_cap = (rec_words[4] >> 32) & 0xFFFFFFFF
        self.notify = rec_words[5] & 0xFF
        self.in_head = 0
        self.out_tail = 0

    def _rd64(self, addr: int) -> int:
        code, done, words = self.chiplet.request(addr, 3, 0, False)
        assert code == 0 and done == 1, f"read64 failed at {addr:#x}: code={code}"
        return words[0]

    def _wr64(self, addr: int, val: int) -> None:
        code, done, _ = self.chiplet.request(addr, 3, 0, True, [val & MASK64])
        assert code == 0 and done == 1, f"write64 failed at {addr:#x}: code={code}"

    def _rd_entry(self, addr: int) -> list[int]:
        code, done, words = self.chiplet.request(addr, 3, 7, False)
        assert code == 0 and done == 8, f"read entry failed at {addr:#x}: code={code}"
        return list(words)

    def _wr_entry(self, addr: int, words: list[int]) -> None:
        assert len(words) == 8
        code, done, _ = self.chiplet.request(
            addr, 3, 7, True, [w & MASK64 for w in words]
        )
        assert code == 0 and done == 8, f"write entry failed at {addr:#x}: code={code}"

    def read_bytes(self, addr: int, length: int) -> bytes:
        out = bytearray()
        pos = addr
        end = addr + length
        while pos < end:
            aligned = pos & ~7
            w = self._rd64(aligned)
            raw = w.to_bytes(8, "little")
            lo = pos - aligned
            hi = min(8, end - aligned)
            out.extend(raw[lo:hi])
            pos += hi - lo
        return bytes(out)

    def write_bytes(self, addr: int, data: bytes) -> None:
        assert (addr & 7) == 0 and (len(data) & 7) == 0
        words = [
            int.from_bytes(data[i:i + 8], "little")
            for i in range(0, len(data), 8)
        ]
        # Write in chunks <= 256 words
        off = 0
        while off < len(words):
            chunk = words[off:off + 256]
            code, done, _ = self.chiplet.request(
                addr + off * 8, 3, len(chunk) - 1, True, chunk
            )
            assert code == 0 and done == len(chunk)
            off += len(chunk)

    def send(self, words: list[int], *, ring: bool = True) -> None:
        slot = self.out_tail & (self.from_cap - 1)
        self._wr_entry(self.from_ring + (slot + 1) * 64, words)
        self.out_tail += 1
        self._wr64(self.from_ring, self.out_tail)
        if ring:
            self.chiplet.ring(self.notify)

    def recv(self) -> list[int] | None:
        tail = self._rd64(self.to_ring)
        if self.in_head == tail:
            return None
        slot = self.in_head & (self.to_cap - 1)
        entry = self._rd_entry(self.to_ring + (slot + 1) * 64)
        self.in_head += 1
        self._wr64(self.to_head, self.in_head)
        return entry


class MockChipletHarness:
    """Hosted MegaPad simulator running KDOS + chiplet.f (+ optional uroko.f)
    against a Python-driven ManualChiplet on port 0."""

    def __init__(self, *, load_uroko: bool = False) -> None:
        self.memory = create_address_space(
            topology=Topology(full_cores=1),
            bank0_size=1 << 20,
            external_size=EXT_SIZE,
            chiplet_ports=1,
        )
        self.runtime = MegaForthRuntime(memory=self.memory)
        self.chiplet = _megaforth_native.ManualChiplet(
            [0x4348_4950_0000_0001, int.from_bytes(b"MOCKLM1", "little")]
        )
        self.runtime.chiplet_ports.link.attach_manual_chiplet(0, self.chiplet)

        self.now_ns = 0
        self.clock_step_ns = 20_000
        self.on_tick: Callable[[], None] | None = None
        self._release_seen = 0
        self.control: ChipletPair | None = None
        self.auto_ready = True

        def monotonic_ns() -> int:
            self.now_ns += self.clock_step_ns
            if self.auto_ready and self.chiplet.released and len(self.chiplet.releases) > self._release_seen:
                self._release_seen = len(self.chiplet.releases)
                self._attach_control_block()
                self.chiplet.set_status(True, False)
            if self.on_tick is not None:
                self.on_tick()
            return self.now_ns

        self.runtime.rtc.bind_monotonic_clock(monotonic_ns)
        self.runtime.evaluate(KDOS.encode(), source_name="kdos.f")
        self.runtime.evaluate(CHIPLET.encode(), source_name="chiplet.f")
        if load_uroko:
            self.runtime.evaluate(UROKO.encode(), source_name="uroko.f")
        self.runtime.evaluate(
            b': REPORT ( x -- ) ." <" . ." >" ;\n'
            b'4096 ALLOCATE ABORT" src" CONSTANT _SRC\n',
            source_name="setup",
        )
        self.runtime.drain_uart_output()

    def _attach_control_block(self) -> None:
        _, _, boot_arg = self.chiplet.releases[-1]
        code, done, words = self.chiplet.request(boot_arg, 3, 7, False)
        assert code == 0 and done == 8
        assert words[0] == int.from_bytes(b"CHIPCTRL", "little")
        assert words[1] == 1
        self.control = ChipletPair(self.chiplet, list(words[2:8]))

    def run(self, lines: list[str]) -> list[int]:
        for line in lines:
            try:
                self.runtime.evaluate(line.encode(), step_budget=200_000_000)
            except ForthAbort:
                pass
            self.runtime.run_rounds()
        return [
            int(v)
            for v in _REPORT.findall(
                self.runtime.drain_uart_output().decode("latin-1")
            )
        ]

    def boot(self) -> None:
        assert self.run(["0 0 0 CHIP-BOOT REPORT"]) == [0]
        assert self.control is not None

    def read_grant_record(self, addr: int) -> tuple[ChipletPair, int, int]:
        code, done, words = self.chiplet.request(addr, 3, 7, False)
        assert code == 0 and done == 8
        return ChipletPair(self.chiplet, list(words[0:6])), words[6], words[7]

    def ctrl_call(
        self,
        op: int,
        tag: int,
        *,
        in_addr: int = 0,
        in_len: int = 0,
        out_addr: int = 0,
        out_len: int = 0,
        arg0: int = 0,
        arg1: int = 0,
    ) -> list[int]:
        assert self.control is not None
        self.control.send([op, tag, in_addr, in_len, out_addr, out_len, arg0, arg1])
        self.run(["_CHIP-SERVICE"])
        reply = self.control.recv()
        assert reply is not None, f"no reply on control queue for op={op} tag={tag}"
        assert (reply[0] & 0xFFFF) == op
        assert (reply[0] & REPLY_BIT) != 0
        assert reply[1] == tag
        return reply

    def eval_uroko(self, source: str) -> list[int]:
        data = source.encode("utf-8")
        addr = self.run(["_SRC REPORT"])[0]
        self.memory.write_bytes(addr, data)
        return self.run([f"_SRC {len(data)} UROKO-EVAL REPORT UROKO-LAST-ERR REPORT"])


# ===========================================================================
# 1. CHIP-WINDOW@ and _OP-LEND range table
# ===========================================================================

def test_window_and_lend_range_lifecycle() -> None:
    h = MockChipletHarness()
    h.boot()

    # CHIP-WINDOW@ returns port 0's window base and 0 for out-of-range ports
    assert h.run(["0 CHIP-WINDOW@ REPORT", "-1 CHIP-WINDOW@ REPORT", "1 CHIP-WINDOW@ REPORT"]) == [
        WINDOW_BASE, 0, 0
    ]

    # Invalid LEND requests are REFUSED
    for idx, (in_addr, in_len, arg0) in enumerate([
        (0x1000, 0x1000, (0 << 32) | 3),                 # class 0 reserved
        (0x1008, 0x1000, (TILE_CLASS << 32) | 2),        # misaligned base
        (0x1000, 0, (TILE_CLASS << 32) | 2),             # zero length
        (0x1000, 100, (TILE_CLASS << 32) | 2),           # non-64B length
        (0xFFFF_FFFF_FFFF_FFC0, 0x80, (TILE_CLASS << 32) | 2),  # wraparound
        (0x1000, 0x1000, (TILE_CLASS << 32) | 0),        # withdraw unrecorded
    ], start=1):
        reply = h.ctrl_call(OP_LEND, idx, in_addr=in_addr, in_len=in_len, arg0=arg0)
        assert (reply[0] >> 32) == CHIP_REFUSED

    # Read-only lent range: visible in CHIP-LEND-RANGE@, rejected by CHIP-LEND-CHECK?
    reply = h.ctrl_call(OP_LEND, 10, in_addr=0x2000, in_len=0x400, arg0=(TILE_CLASS << 32) | 1)
    assert (reply[0] >> 32) == CHIP_OK
    assert h.run([
        "TILE-CLASS 0 CHIP-LEND-RANGE@ REPORT REPORT REPORT",
        "0x2000 256 TILE-CLASS 0 CHIP-LEND-CHECK? REPORT",
    ]) == [-1, 0x400, 0x2000, 0]

    # Upgrade same base to read-write (rights = 3)
    reply = h.ctrl_call(OP_LEND, 11, in_addr=0x2000, in_len=0x800, arg0=(TILE_CLASS << 32) | 3)
    assert (reply[0] >> 32) == CHIP_OK
    assert h.run([
        "TILE-CLASS 0 CHIP-LEND-RANGE@ REPORT REPORT REPORT",
        "0x2000 256 TILE-CLASS 0 CHIP-LEND-CHECK? REPORT",
        "0x2700 256 TILE-CLASS 0 CHIP-LEND-CHECK? REPORT",  # exact upper edge
        "0x2740 256 TILE-CLASS 0 CHIP-LEND-CHECK? REPORT",  # past upper edge
        "0x2008 256 TILE-CLASS 0 CHIP-LEND-CHECK? REPORT",  # misaligned
        "0x2000 0 TILE-CLASS 0 CHIP-LEND-CHECK? REPORT",    # zero len
        "0x2000 256 TASK-CLASS 0 CHIP-LEND-CHECK? REPORT",  # wrong class
    ]) == [-1, 0x800, 0x2000, -1, -1, 0, 0, 0, 0]

    # Growth-before-withdraw: lend a larger range, then withdraw the older one
    reply = h.ctrl_call(OP_LEND, 12, in_addr=0x8000, in_len=0x2000, arg0=(TILE_CLASS << 32) | 2)
    assert (reply[0] >> 32) == CHIP_OK
    assert h.run([
        "TILE-CLASS 0 CHIP-LEND-RANGE@ REPORT REPORT REPORT",
        "0x2000 256 TILE-CLASS 0 CHIP-LEND-CHECK? REPORT",
        "0x8000 256 TILE-CLASS 0 CHIP-LEND-CHECK? REPORT",
    ]) == [-1, 0x2000, 0x8000, -1, -1]

    reply = h.ctrl_call(OP_LEND, 13, in_addr=0x2000, in_len=0, arg0=(TILE_CLASS << 32) | 0)
    assert (reply[0] >> 32) == CHIP_OK
    assert h.run([
        "0x2000 256 TILE-CLASS 0 CHIP-LEND-CHECK? REPORT",
        "0x8000 256 TILE-CLASS 0 CHIP-LEND-CHECK? REPORT",
    ]) == [0, -1]

    # Grow range table past initial 16 slots (20 ranges recorded concurrently)
    for i in range(20):
        base = 0x10000 + i * 0x1000
        r = h.ctrl_call(OP_LEND, 20 + i, in_addr=base, in_len=0x400, arg0=(TASK_CLASS << 32) | 2)
        assert (r[0] >> 32) == CHIP_OK
    assert h.run([
        "0x10000 256 TASK-CLASS 0 CHIP-LEND-CHECK? REPORT",
        "0x23000 256 TASK-CLASS 0 CHIP-LEND-CHECK? REPORT",
        "TASK-CLASS 0 CHIP-LEND-RANGE@ REPORT REPORT REPORT",
    ]) == [-1, -1, -1, 0x400, 0x23000]

    # Port reset clears all recorded lent ranges for port 0
    assert h.run([
        "0 CHIP-RESET",
        "TILE-CLASS 0 CHIP-LEND-RANGE@ REPORT REPORT REPORT",
        "0x8000 256 TILE-CLASS 0 CHIP-LEND-CHECK? REPORT",
        "0x10000 256 TASK-CLASS 0 CHIP-LEND-CHECK? REPORT",
    ]) == [0, 0, 0, 0, 0]


# ===========================================================================
# 2. _OP-ASK & Class 4 Borrowed Tile Work (local & remote TACC-RELAY parity)
# ===========================================================================

_TILE_KERNELS_FORTH = """
\\ U8 row kernel (flags: fmt=0, row, row_tiles=1):
\\ For each candidate i in [0, count), sums the 64 bytes of row i, adds param,
\\ and writes the 32-bit little-endian sum to out-256 + 4*i.
VARIABLE _KU-IN   VARIABLE _KU-P   VARIABLE _KU-OUT
: KERN-U8-SUM  ( in count param out -- status )
    _KU-OUT !  _KU-P !  SWAP _KU-IN !
    0 ?DO
        0  64 0 DO  _KU-IN @ J 64 * + I + C@ +  LOOP
        _KU-P @ +  _KU-OUT @ I 4 * + L!
    LOOP 0 ;

\\ FP16 indexed kernel (flags: fmt=2, bit2=1 indexed):
\\ For each candidate i in [0, count), reads 64-bit index idx from in + 8*i,
\\ writes (idx + param) as 32-bit word into out + 4*i, AND intentionally stamps
\\ non-zero bytes in [128..255] so canonical FP16 zero-padding is verified!
: KERN-FP16-IDX  ( in count param out -- status )
    DUP 128 + 128 0xAA FILL
    _KU-OUT !  _KU-P !  SWAP _KU-IN !
    0 ?DO
        _KU-IN @ I 8 * + @ _KU-P @ +  _KU-OUT @ I 4 * + L!
    LOOP 0 ;

\\ Kernel that fails on the 2nd invocation (param points to counter var)
VARIABLE FAIL-COUNT
: KERN-FAIL-2ND  ( in count param out -- status )
    2DROP 2DROP
    FAIL-COUNT @ 1+ DUP FAIL-COUNT !
    2 = IF 0x42 ELSE 0 THEN ;
"""


def test_tile_svc_local_works_without_external_memory() -> None:
    """1-engine TILE-SVC-REGISTER / TILE-SVC-RUN-LOCAL works even in Bank-0-only mode."""
    rt = MegaForthRuntime()
    rt.evaluate(KDOS.encode(), source_name="kdos.f")
    rt.evaluate(CHIPLET.encode(), source_name="chiplet.f")
    rt.evaluate(_TILE_KERNELS_FORTH.encode(), source_name="kernels")
    rt.evaluate(b': REPORT ( x -- ) ." <" . ." >" ;\n', source_name="setup")
    rt.drain_uart_output()
    rt.evaluate(
        b"0 0 0 TILE-SVC-REGISTER REPORT REPORT\n"
        b"' KERN-U8-SUM 10 0x0100 TILE-SVC-REGISTER REPORT DUP REPORT CONSTANT K1\n"
        b"CREATE IN-ROWS 70 64 * ALLOT\n"
        b"CREATE OUT-IMGS 2 256 * ALLOT\n"
        b": FILL-ROWS 70 0 DO IN-ROWS I 64 * + 64 I 1+ FILL LOOP ; FILL-ROWS\n"
        b"IN-ROWS 70 OUT-IMGS K1 TILE-SVC-RUN-LOCAL REPORT REPORT\n"
        b"OUT-IMGS L@ REPORT  OUT-IMGS 63 4 * + L@ REPORT\n"
        b"OUT-IMGS 256 + L@ REPORT  OUT-IMGS 256 + 5 4 * + L@ REPORT\n"
        b"OUT-IMGS 256 + 6 4 * + L@ REPORT\n"
        b"K1 TILE-SVC-UNREGISTER\n"
        b"IN-ROWS 1 OUT-IMGS K1 TILE-SVC-RUN-LOCAL REPORT REPORT\n"
    )
    got = [int(v) for v in _REPORT.findall(rt.drain_uart_output().decode("latin-1"))]
    assert got == [
        -1005, 0,                 # xt=0 rejected with CHIP-E-REFUSED
        0, 1,                     # K1 = 1, ior = 0
        0, 2,                     # status = OK (0), images = 2
        64 * 1 + 10,              # candidate 0
        64 * 64 + 10,             # candidate 63
        64 * 65 + 10,             # candidate 64 (image 1, lane 0)
        64 * 70 + 10,             # candidate 69 (image 1, lane 5)
        0,                        # unused lane 6 in short final group is 0
        TILE_E_KERNEL, 0,         # unregistered K1 rejected with TILE-E-KERNEL
    ]


def test_chip_ask_and_borrowed_tile_work_end_to_end() -> None:
    h = MockChipletHarness()
    h.boot()
    assert h.run([_TILE_KERNELS_FORTH]) == []

    # 1) Custom CHIP-ASK! dispatch & unregistered class refusal
    assert h.run([
        "VARIABLE CUSTOM-SEEN  0 CUSTOM-SEEN !",
        ": MY-ASK ( entry pair -- ) 1 CUSTOM-SEEN ! CHIP-OK -ROT CHIP-REPLY DROP ;",
        "' MY-ASK 99 CHIP-ASK!",
    ]) == []
    assert (h.ctrl_call(OP_ASK, 1, arg0=(1 << 32) | 88)[0] >> 32) == CHIP_REFUSED
    assert (h.ctrl_call(OP_ASK, 2, arg0=(1 << 32) | 99)[0] >> 32) == CHIP_OK
    assert h.run(["CUSTOM-SEEN @ REPORT"]) == [1]

    # 2) Class 4 ASK wrong version refused; version 1 granted; duplicate ASK refused
    assert (h.ctrl_call(OP_ASK, 3, arg0=(2 << 32) | TILE_CLASS)[0] >> 32) == CHIP_REFUSED
    assert h.run(["TILE-SVC-READY? REPORT"]) == [0]

    reply = h.ctrl_call(OP_ASK, 4, arg0=(1 << 32) | TILE_CLASS, arg1=8, out_len=16384)
    assert (reply[0] >> 32) == CHIP_OK
    assert reply[3] == 64
    tile_pair, work_mem, work_len = h.read_grant_record(reply[2])
    assert work_len == 16384
    assert h.run(["TILE-SVC-READY? REPORT"]) == [-1]
    assert (h.ctrl_call(OP_ASK, 5, arg0=(1 << 32) | TILE_CLASS)[0] >> 32) == CHIP_REFUSED

    # Chiplet lends [0x1000, 0x2000) for TILE_CLASS results
    assert (h.ctrl_call(OP_LEND, 6, in_addr=0x1000, in_len=0x1000,
                        arg0=(TILE_CLASS << 32) | 3)[0] >> 32) == CHIP_OK

    # Register U8 row kernel (K1) and FP16 indexed kernel (K2) and grow table past 64
    k1, k2 = h.run([
        "' KERN-U8-SUM 7 0x0100 TILE-SVC-REGISTER THROW DUP REPORT CONSTANT K1",
        "' KERN-FP16-IDX 100 0x0006 TILE-SVC-REGISTER THROW DUP REPORT CONSTANT K2",
    ])
    assert k1 == 1 and k2 == 2

    # 3) Validation error statuses: KERNEL, INPUT, OUTPUT
    def tile_call(tag: int, in_addr: int, in_len: int, out_addr: int, out_len: int,
                  kid: int, count: int) -> list[int]:
        tile_pair.send([TILE_OP_RUN, tag, in_addr, in_len, out_addr, out_len, kid, count])
        h.run(["TILE-SVC-POLL"])
        r = tile_pair.recv()
        assert r is not None and r[1] == tag
        return r

    assert (tile_call(10, work_mem, 64, 0x1000, 256, 999, 1)[0] >> 32) == TILE_E_KERNEL
    assert (tile_call(11, work_mem - 64, 64, 0x1000, 256, k1, 1)[0] >> 32) == TILE_E_INPUT
    assert (tile_call(12, work_mem, 32, 0x1000, 256, k1, 1)[0] >> 32) == TILE_E_INPUT
    assert (tile_call(13, work_mem, 64, 0x3000, 256, k1, 1)[0] >> 32) == TILE_E_OUTPUT
    assert (tile_call(14, work_mem, 64, 0x1008, 256, k1, 1)[0] >> 32) == TILE_E_OUTPUT
    assert (tile_call(15, work_mem, 64, 0x1000, 128, k1, 1)[0] >> 32) == TILE_E_OUTPUT

    # 4) Multi-group U8 row run (70 candidates -> 2 images) + byte-for-byte local parity
    rows_bytes = b"".join(bytes([((i * 3 + 1) & 0xFF)]) * 64 for i in range(70))
    tile_pair.write_bytes(work_mem, rows_bytes)
    lw_start = len(h.chiplet.lent_writes)
    r = tile_call(20, work_mem, len(rows_bytes), 0x1000, 512, k1, 70)
    assert (r[0] >> 32) == CHIP_OK
    assert r[5] == 512      # OUT_LEN = 2 * 256
    assert r[6] == 2        # ARG0 = 2 images stored
    u8_writes = h.chiplet.lent_writes[lw_start:]
    assert len(u8_writes) == 2
    assert u8_writes[0][0] == 0x1000 and u8_writes[0][2] == 0
    assert u8_writes[1][0] == 0x1100 and u8_writes[1][2] == 0
    remote_u8 = bytes(u8_writes[0][1]) + bytes(u8_writes[1][1])

    # Run identical kernel locally via TILE-SVC-RUN-LOCAL and compare byte-for-byte!
    local_addr = h.run([
        "512 ALLOCATE THROW DUP CONSTANT _LOUT REPORT",
        f"{work_mem} 70 _LOUT K1 TILE-SVC-RUN-LOCAL REPORT REPORT",
    ])
    assert local_addr[1:] == [0, 2]
    local_u8 = h.memory.read_bytes(local_addr[0], 512)
    assert remote_u8 == local_u8
    # Spot check values: candidate 0 has byte 1 -> 64*1+7 = 71; lane 6 of img 1 is 0
    assert struct.unpack_from("<I", remote_u8, 0)[0] == 64 * 1 + 7
    assert struct.unpack_from("<I", remote_u8, 256 + 5 * 4)[0] == 64 * ((69 * 3 + 1) & 0xFF) + 7
    assert struct.unpack_from("<I", remote_u8, 256 + 6 * 4)[0] == 0

    # 5) Indexed FP16 kernel (35 candidates -> 2 groups of 32 + 3; 2 data units + 2 zero units!)
    idx_bytes = b"".join(struct.pack("<Q", i * 10) for i in range(35))
    tile_pair.write_bytes(work_mem, idx_bytes)
    lw_start = len(h.chiplet.lent_writes)
    r = tile_call(21, work_mem, len(idx_bytes), 0x1400, 512, k2, 35)
    assert (r[0] >> 32) == CHIP_OK and r[5] == 512 and r[6] == 2
    fp16_writes = h.chiplet.lent_writes[lw_start:]
    assert len(fp16_writes) == 2
    assert fp16_writes[0][0] == 0x1400
    assert len(fp16_writes[0][1]) == 128 and fp16_writes[0][2] == 2
    assert fp16_writes[1][0] == 0x1500
    assert len(fp16_writes[1][1]) == 128 and fp16_writes[1][2] == 2
    remote_fp16 = (
        bytes(fp16_writes[0][1]) + bytes(128)
        + bytes(fp16_writes[1][1]) + bytes(128)
    )
    assert h.run([f"{work_mem} 35 _LOUT K2 TILE-SVC-RUN-LOCAL REPORT REPORT"]) == [0, 2]
    assert remote_fp16 == h.memory.read_bytes(local_addr[0], 512)

    # 6) Store failure (chiplet refuses lent write -> TILE-E-STORE)
    h.chiplet.lent_code = 1  # MP64_CHIPLET_REFUSED
    r = tile_call(22, work_mem, len(rows_bytes), 0x1000, 512, k1, 70)
    assert (r[0] >> 32) == TILE_E_STORE and r[5] == 0 and r[6] == 0
    h.chiplet.lent_code = 0

    # 7) Mid-batch CANCEL (queued right behind TILE-OP-RUN in FROM_RING)
    tile_pair.send([TILE_OP_RUN, 23, work_mem, len(rows_bytes), 0x1000, 512, k1, 70], ring=False)
    tile_pair.send([OP_CANCEL, 23, 0, 0, 0, 0, 0, 0], ring=True)
    h.run(["TILE-SVC-POLL"])
    r = tile_pair.recv()
    assert r is not None and r[1] == 23 and (r[0] >> 32) == CHIP_CANCELLED and r[6] == 0

    # 8) Kernel registry grows cleanly beyond 64 slots
    extra_kids = h.run([
        ": REG70 70 0 DO ['] KERN-U8-SUM I 0x0100 TILE-SVC-REGISTER THROW DROP LOOP ;",
        "REG70 _TK-CAP @ REPORT",
    ])
    assert extra_kids == [128]

    # 9) Port reset tears down tile service & unlends owner memory, preserves kernels
    assert h.run([
        "0 CHIP-RESET",
        "TILE-SVC-READY? REPORT",
        "_TILE-OWNER 0 CHIP-LENT-BYTES REPORT",
    ]) == [0, 0]
    h.boot()
    reply2 = h.ctrl_call(OP_ASK, 30, arg0=(1 << 32) | TILE_CLASS, arg1=8, out_len=8192)
    assert (reply2[0] >> 32) == CHIP_OK
    assert h.run(["TILE-SVC-READY? REPORT"]) == [-1]


# ===========================================================================
# 3. Class 3 (TASK-CLASS = 3) Handshake, Async Multi-In-Flight, Cancel, Exec
# ===========================================================================

def test_class3_ltask_handshake_async_cancel_and_exec() -> None:
    h = MockChipletHarness()
    h.boot()

    # Before OFFER: LTASK-READY? is false, LTASK-MEM is (0, 0), ping returns ABSENT
    assert h.run([
        "LTASK-READY? REPORT",
        "LTASK-MEM REPORT REPORT",
        "42 LTASK-PING REPORT REPORT",
    ]) == [0, 0, 0, -1001, 0]

    # Wrong version REFUSED
    assert (h.ctrl_call(OP_OFFER, 1, arg0=(2 << 32) | TASK_CLASS)[0] >> 32) == CHIP_REFUSED
    assert h.run(["LTASK-READY? REPORT"]) == [0]

    # Valid OFFER(class=3, version=1) granted during LTASK-START!
    assert h.control is not None
    h.control.send([OP_OFFER, 2, 0, 0, 0, 16384, (1 << 32) | TASK_CLASS, 8])
    assert h.run(["0 LTASK-START REPORT", "LTASK-READY? REPORT"]) == [0, -1]
    grant_reply = h.control.recv()
    assert grant_reply is not None and (grant_reply[0] >> 32) == CHIP_OK and grant_reply[3] == 64
    task_pair, task_mem, task_len = h.read_grant_record(grant_reply[2])
    assert task_len == 16384
    assert h.run(["LTASK-MEM REPORT REPORT"]) == [16384, task_mem]

    # Duplicate OFFER refused while active
    assert (h.ctrl_call(OP_OFFER, 3, arg0=(1 << 32) | TASK_CLASS)[0] >> 32) == CHIP_REFUSED

    # Hook a simple synchronous responder onto ticks for LTASK-PING, EVAL-LISP, EXEC-CODE
    seen_reqs: list[dict] = []

    def respond_all() -> None:
        while True:
            req = task_pair.recv()
            if req is None:
                break
            op = req[0] & 0xFFFF
            tag = req[1]
            if op == LTASK_OP_PING:
                seen_reqs.append({"op": op, "tag": tag, "arg0": req[6]})
                task_pair.send([op | REPLY_BIT | (CHIP_OK << 32), tag, 0, 0, 0, 0, req[6], 0x4C4D3100])
            elif op == LTASK_OP_EVAL_LISP:
                src = task_pair.read_bytes(req[2], req[3]).decode("ascii")
                n_args = req[7]
                if n_args <= 1:
                    args = [req[6]] if n_args == 1 else []
                else:
                    raw = task_pair.read_bytes(req[4], req[5])
                    args = list(struct.unpack(f"<{n_args}Q", raw))
                seen_reqs.append({"op": op, "tag": tag, "src": src, "args": args, "in_addr": req[2], "out_addr": req[4], "out_len": req[5]})
                # Encode simple checksum result: sum(args) + len(src)
                res = (sum(args) + len(src)) & MASK64
                task_pair.send([op | REPLY_BIT | (CHIP_OK << 32), tag, 0, 0, 0, 0, res, 0])
            elif op == LTASK_OP_EXEC_CODE:
                code = task_pair.read_bytes(req[2], req[3])
                seen_reqs.append({"op": op, "tag": tag, "code": code, "arg0": req[6], "arg1": req[7]})
                res = (req[6] + req[7] + len(code)) & MASK64
                task_pair.send([op | REPLY_BIT | (CHIP_OK << 32), tag, 0, 0, 0, 0, res, 0])

    h.on_tick = respond_all

    # 1) LTASK-PING
    assert h.run(["0x12345678 LTASK-PING REPORT REPORT _LT-LAST-DETAIL @ REPORT"]) == [
        0, 0x12345678, 0x4C4D3100
    ]

    # 2) LTASK-EVAL-LISP (0 args & 1 arg)
    assert h.run([
        'S" (defun f () 1)" 0 0 LTASK-EVAL-LISP REPORT REPORT',
        'S" (defun g (x) x)" 100 1 LTASK-EVAL-LISP REPORT REPORT',
    ]) == [0, 14, 0, 115]
    assert seen_reqs[-2]["args"] == [] and seen_reqs[-2]["out_addr"] == 0
    assert seen_reqs[-1]["args"] == [100] and seen_reqs[-1]["out_addr"] == 0

    # 3) LTASK-SUBMIT-LISP-ARGS (3 args)
    multi_src = "(defun h (a b c) (+ a b c))"
    assert h.run([
        "CREATE _MARGS 10 , 20 , 30 ,",
        f'S" {multi_src}" _MARGS 3 LTASK-SUBMIT-LISP-ARGS REPORT LTASK-AWAIT REPORT REPORT',
    ]) == [0, 0, 60 + len(multi_src)]
    assert seen_reqs[-1]["args"] == [10, 20, 30] and seen_reqs[-1]["out_len"] == 24

    # 4) LTASK-EXEC-CODE
    assert h.run([
        "CREATE _CODE 8 ALLOT  0x11223344 _CODE L!  0x55667788 _CODE 4 + L!",
        "_CODE 8 1000 234 LTASK-EXEC-CODE REPORT REPORT",
    ]) == [0, 1242]
    assert seen_reqs[-1]["code"] == struct.pack("<II", 0x11223344, 0x55667788)

    # 5) Multi-in-flight async submit (4 concurrent tasks, distinct non-overlapping slices, out-of-order replies!)
    h.on_tick = None
    tags = h.run([
        'S" task-one"   10 1 LTASK-SUBMIT-LISP THROW DUP REPORT CONSTANT T1',
        'S" task-two"   20 1 LTASK-SUBMIT-LISP THROW DUP REPORT CONSTANT T2',
        'S" task-three" 30 1 LTASK-SUBMIT-LISP THROW DUP REPORT CONSTANT T3',
        'S" task-four"  40 1 LTASK-SUBMIT-LISP THROW DUP REPORT CONSTANT T4',
        # None replied yet -> LTASK-POLL returns (0 0 FALSE)
        "T1 LTASK-POLL REPORT REPORT REPORT",
        "T4 LTASK-POLL REPORT REPORT REPORT",
    ])
    t1, t2, t3, t4 = tags[:4]
    assert tags[4:] == [0, 0, 0, 0, 0, 0]
    assert len({t1, t2, t3, t4}) == 4

    # Chiplet reads all 4 requests before replying to ANY of them — verify distinct slices & intact sources!
    pending = {}
    for _ in range(4):
        req = task_pair.recv()
        assert req is not None
        src = task_pair.read_bytes(req[2], req[3]).decode("ascii")
        pending[req[1]] = (req[2], src, req[6])
    assert len({v[0] for v in pending.values()}) == 4  # 4 non-overlapping buffers!
    assert pending[t1][1] == "task-one" and pending[t1][2] == 10
    assert pending[t2][1] == "task-two" and pending[t2][2] == 20
    assert pending[t3][1] == "task-three" and pending[t3][2] == 30
    assert pending[t4][1] == "task-four" and pending[t4][2] == 40

    # Reply OUT OF ORDER: t4, t2, t1, t3
    for tg, ans in [(t4, 444), (t2, 222), (t1, 111), (t3, 333)]:
        task_pair.send([LTASK_OP_EVAL_LISP | REPLY_BIT | (CHIP_OK << 32), tg, 0, 0, 0, 0, ans, 0])

    # Poll/await in yet another order: t3 (poll), t1 (await), t4 (poll), t2 (await)
    assert h.run([
        "T3 LTASK-POLL REPORT REPORT REPORT",
        "T1 LTASK-AWAIT REPORT REPORT",
        "T4 LTASK-POLL REPORT REPORT REPORT",
        "T2 LTASK-AWAIT REPORT REPORT",
    ]) == [-1, 0, 333, 0, 111, -1, 0, 444, 0, 222]

    # 6) Explicit LTASK-CANCEL + CANCELLED reply
    tc = h.run(['S" cancel-me" 0 0 LTASK-SUBMIT-LISP THROW DUP REPORT CONSTANT TC'])[0]
    req = task_pair.recv()
    assert req is not None and req[1] == tc
    assert h.run(["TC LTASK-CANCEL REPORT"]) == [0]
    creq = task_pair.recv()
    assert creq is not None and (creq[0] & 0xFFFF) == OP_CANCEL and creq[1] == tc
    task_pair.send([LTASK_OP_EVAL_LISP | REPLY_BIT | (CHIP_CANCELLED << 32), tc, 0, 0, 0, 0, 0, 0])
    assert h.run(["TC LTASK-AWAIT REPORT REPORT"]) == [CHIP_CANCELLED, 0]

    # 7) Timeout in LTASK-AWAIT sends _OP-CANCEL; when answered, returns CHIP-CANCELLED
    def answer_cancel_only() -> None:
        while True:
            r = task_pair.recv()
            if r is None:
                break
            if (r[0] & 0xFFFF) == OP_CANCEL:
                task_pair.send([
                    LTASK_OP_EVAL_LISP | REPLY_BIT | (CHIP_CANCELLED << 32),
                    r[1], 0, 0, 0, 0, 0, 0,
                ])

    h.on_tick = answer_cancel_only
    assert h.run([
        "5 CHIP-DEADLINE !",
        'S" slow" 0 0 LTASK-SUBMIT-LISP THROW LTASK-AWAIT REPORT REPORT',
        "LTASK-READY? REPORT",
    ]) == [CHIP_CANCELLED, 0, -1]

    # 8) Port reset cleans up LTASK state & unlends _TASK-OWNER memory
    h.on_tick = None
    assert h.run([
        "0 CHIP-RESET",
        "LTASK-READY? REPORT",
        "_TASK-OWNER 0 CHIP-LENT-BYTES REPORT",
    ]) == [0, 0]


# ===========================================================================
# 4. Live Uroko TASK / AWAIT / TASK-DONE? / TASK-CANCEL over Class 3 -> LM-1
# ===========================================================================

_UROKO_LIVE_PROGRAM = """\
: SQUARE ( n: n -- n: n )
    DUP * ;

: NEG-SHIFT ( n: n -- n: n )
    -5 + ;

: FLIP-SIGN ( n: n -- n: n )
    NEGATE ;

: IS-NEG? ( n: n -- f: flag )
    0< ;

: FACT ( n: n -- n: n )
    DUP 1 <= IF DROP 1 ELSE DUP 1- RECURSE * THEN ;

: COMPOSE-SQ ( n: n -- n: n )
    W' SQUARE CALL ;

: TILE-W ( -- s: u )
    TACC-STATUS@ ;
"""


def test_uroko_live_lm1_task_dispatch_and_untagging() -> None:
    if _find_lm1() is None:
        pytest.skip("no LM-1 checkout available for live Lisp execution")

    h = MockChipletHarness(load_uroko=True)
    h.boot()
    assert h.control is not None

    # Before Class 3 offer (and without OBJ-START): UROKO-MACHINE@ reports (0, -1)
    assert h.run(["UROKO-MACHINE@ REPORT REPORT"]) == [-1, 0]

    # Offer Class 3 -> UROKO-MACHINE@ auto-detects live LM-1 via LTASK-READY?!
    h.control.send([OP_OFFER, 1, 0, 0, 0, 16384, (1 << 32) | TASK_CLASS, 16])
    assert h.run(["0 LTASK-START REPORT", "UROKO-MACHINE@ REPORT REPORT"]) == [0, -1, -1]
    grant_reply = h.control.recv()
    assert grant_reply is not None and (grant_reply[0] >> 32) == CHIP_OK
    task_pair, _, _ = h.read_grant_record(grant_reply[2])

    assert h.eval_uroko(_UROKO_LIVE_PROGRAM) == [0, 0]

    # Verify negative literal emission in UROKO-EMIT-LISP
    err, length, addr = h.run(['S" NEG-SHIFT" UROKO-WORD? DROP UROKO-EMIT-LISP REPORT REPORT REPORT'])
    assert err == 0
    assert h.memory.read_bytes(addr, length).decode("ascii") == "(defun neg-shift (p0) (+ p0 -5))"

    # Verify placement: LM-1 words -> 1, TILE-W -> 0
    assert h.run([
        'S" SQUARE" UROKO-WORD? DROP UROKO-PLACE REPORT',
        'S" NEG-SHIFT" UROKO-WORD? DROP UROKO-PLACE REPORT',
        'S" TILE-W" UROKO-WORD? DROP UROKO-PLACE REPORT',
    ]) == [1, 1, 0]

    wire_log: list[tuple[str, list[int]]] = []
    cancel_tags: list[int] = []
    auto_reply = [False]
    fail_next = [False]

    def drain_and_exec() -> None:
        while True:
            req = task_pair.recv()
            if req is None:
                break
            op = req[0] & 0xFFFF
            tag = req[1]
            if op == OP_CANCEL:
                cancel_tags.append(tag)
                task_pair.send([LTASK_OP_EVAL_LISP | REPLY_BIT | (CHIP_CANCELLED << 32), tag, 0, 0, 0, 0, 0, 0])
                continue
            assert op == LTASK_OP_EVAL_LISP
            src = task_pair.read_bytes(req[2], req[3]).decode("ascii")
            n_args = req[7]
            args = [req[6]] if n_args == 1 else []
            wire_log.append((src, args))
            if fail_next[0]:
                fail_next[0] = False
                task_pair.send([op | REPLY_BIT | (CHIP_FAILED << 32), tag, 0, 0, 0, 0, 0, 0])
            else:
                raw_res = _eval_lisp_on_lm1(src, args)
                task_pair.send([op | REPLY_BIT | (CHIP_OK << 32), tag, 0, 0, 0, 0, raw_res, 0])

    # Submit 5 concurrent remote Uroko tasks BEFORE LM-1 replies to any of them!
    tids = h.run([
        "6 W' SQUARE TASK DUP REPORT CONSTANT U1",
        "7 W' FACT TASK DUP REPORT CONSTANT U2",
        "2 W' NEG-SHIFT TASK DUP REPORT CONSTANT U3",
        "5 W' FLIP-SIGN TASK DUP REPORT CONSTANT U4",
        "-3 W' IS-NEG? TASK DUP REPORT CONSTANT U5",
        # None completed yet -> TASK-DONE? is 0 for all, engine is UENG-LM1 (1)
        "U1 TASK-DONE? REPORT U1 UROKO-TASK-ENGINE REPORT",
        "U4 TASK-DONE? REPORT U4 UROKO-TASK-ENGINE REPORT",
    ])
    assert tids[5:] == [0, 1, 0, 1]

    # Execute all 5 tasks on real LM-1 emulator and post replies!
    drain_and_exec()
    assert len(wire_log) == 5
    # Verify exact fixnum encoding on the wire (-3 -> -6 & MASK64)
    assert wire_log[4][1] == [(-6) & MASK64]

    # Poll U1 via TASK-DONE? (caches result) and AWAIT all 5!
    assert h.run([
        "U1 TASK-DONE? REPORT",
        "U1 AWAIT REPORT REPORT",
        "U2 AWAIT REPORT REPORT",
        "U3 AWAIT REPORT REPORT",
        "U4 AWAIT REPORT REPORT",
        "U5 AWAIT REPORT REPORT",
    ]) == [
        -1,         # U1 TASK-DONE? -> TRUE after reply
        0, 36,      # SQUARE(6) = 36
        0, 5040,    # FACT(7) = 5040
        0, -3,      # NEG-SHIFT(2) = -3 (negative literal + negative untag!)
        0, -5,      # FLIP-SIGN(5) = -5 (negative fixnum untag!)
        0, -1,      # IS-NEG?(-3) = TRUE (-1)
    ]

    # Now enable live tick execution for remaining single-line calls
    def tick_exec() -> None:
        if auto_reply[0]:
            drain_and_exec()

    h.on_tick = tick_exec
    auto_reply[0] = True

    # Closure lowering (COMPOSE-SQ -> square + compose-sq) and false boolean (IS-NEG?(4) -> 0)
    assert h.run([
        "6 W' COMPOSE-SQ TASK AWAIT REPORT REPORT",
        "4 W' IS-NEG? TASK AWAIT REPORT REPORT",
        # Quotation task
        "9 { DUP * } TASK AWAIT REPORT REPORT",
    ]) == [0, 36, 0, 0, 0, 81]

    # Remote failure maps to (0, UTX-FAILED = -1202)
    fail_next[0] = True
    assert h.run(["6 W' SQUARE TASK AWAIT REPORT REPORT"]) == [-1202, 0]

    # TASK-CANCEL on a live remote Uroko task sends _OP-CANCEL and returns (0, UTX-CANCELLED = -1)
    auto_reply[0] = False
    assert h.run([
        "6 W' SQUARE TASK CONSTANT UC",
        "UC TASK-CANCEL",
        "UC TASK-DONE? REPORT",
        "UC AWAIT REPORT REPORT",
    ]) == [-1, -1, 0]
    drain_and_exec()
    assert len(cancel_tags) == 1

    # 1-engine override runs locally on MegaPad without sending anything over the wire
    before_wire = len(wire_log)
    assert h.run([
        "0 -1 UROKO-MACHINE!",
        "8 W' SQUARE TASK DUP UROKO-TASK-ENGINE REPORT AWAIT REPORT REPORT",
    ]) == [0, 0, 64]
    assert len(wire_log) == before_wire


def test_standalone_uroko_without_chiplet_still_works() -> None:
    """Loading uroko.f WITHOUT chiplet.f remains 100% standalone-safe."""
    rt = MegaForthRuntime()
    rt.evaluate(KDOS.encode(), source_name="kdos.f")
    rt.evaluate(UROKO.encode(), source_name="uroko.f")
    rt.evaluate(b': REPORT ( x -- ) ." <" . ." >" ;\n', source_name="setup")
    rt.drain_uart_output()
    rt.evaluate(
        b"UROKO-MACHINE@ REPORT REPORT\n"
        b"U: SQ ( n: n -- n: n ) DUP * ;\n"
        b"U: SUB5 ( n: n -- n: n ) -5 + ;\n"
        b"7 W' SQ TASK DUP TASK-DONE? REPORT AWAIT REPORT REPORT\n"
        b"2 W' SUB5 TASK AWAIT REPORT REPORT\n"
        b"-1 -1 UROKO-MACHINE!\n"
        b"9 W' SQ TASK DUP UROKO-TASK-ENGINE REPORT AWAIT REPORT REPORT\n"
    )
    got = [int(v) for v in _REPORT.findall(rt.drain_uart_output().decode("latin-1"))]
    assert got == [
        -1, 0,       # has-tiles=-1, has-lm1=0
        0, 0, 49,    # pending=0, UTX-OK=0, res=49
        0, -3,       # UTX-OK=0, res=-3
        1, 0, 81,    # placement=1, falls back to local MegaPad, res=81
    ]


def test_class3_and_class4_coexist_with_managed_data_reset_hooks() -> None:
    """Chained reset/failure hooks clean up LEND, Class 3, and Class 4 alongside
    Class 1 managed data without exhausting port 0's 8 lent ranges."""
    h = MockChipletHarness()
    h.boot()
    assert h.control is not None

    # Grant BOTH Class 3 (TASK) and Class 4 (TILE) + LEND range on port 0 simultaneously
    r_task = h.ctrl_call(OP_OFFER, 1, arg0=(1 << 32) | TASK_CLASS, arg1=8, out_len=16384)
    assert (r_task[0] >> 32) == CHIP_OK
    r_tile = h.ctrl_call(OP_ASK, 2, arg0=(1 << 32) | TILE_CLASS, arg1=8, out_len=16384)
    assert (r_tile[0] >> 32) == CHIP_OK
    r_lend = h.ctrl_call(OP_LEND, 3, in_addr=0x1000, in_len=0x1000, arg0=(TILE_CLASS << 32) | 3)
    assert (r_lend[0] >> 32) == CHIP_OK

    # Register a sentinel on _CHIP-BEFORE-RESET / _CHIP-RESET-HOOK style custom hook
    assert h.run([
        "LTASK-READY? REPORT TILE-SVC-READY? REPORT",
        "0x1000 256 TILE-CLASS 0 CHIP-LEND-CHECK? REPORT",
        "VARIABLE HOOK-FIRED  0 HOOK-FIRED !",
        ": _TEST-AFTER ( port -- ) DROP 1 HOOK-FIRED +! ;",
        "' _TEST-AFTER _CHIP-AFTER-HOOKS _CHIP-ADD-HOOK",
        "0 CHIP-RESET",
        "LTASK-READY? REPORT TILE-SVC-READY? REPORT",
        "0x1000 256 TILE-CLASS 0 CHIP-LEND-CHECK? REPORT",
        "_TASK-OWNER 0 CHIP-LENT-BYTES REPORT _TILE-OWNER 0 CHIP-LENT-BYTES REPORT",
        "HOOK-FIRED @ REPORT",
    ]) == [
        -1, -1, -1,   # all three active before reset
        0, 0, 0,      # all three cleaned up after CHIP-RESET
        0, 0,         # both owners unlent completely
        1,            # chained hook ran alongside LTASK and TILE reset hooks
    ]


def test_uroko_remote_task_managed_handle_and_unanswered_cancel_reset() -> None:
    """Passing a handle(ref) or auto-lent ref into a remote Uroko TASK resolves
    it to the shared-heap ref on the wire, keeps the lent handle alive while in
    flight, releases it on AWAIT/CANCEL, preserves ref results, and resets the
    port if an LTASK-AWAIT cancel goes unanswered."""
    h = MockChipletHarness(load_uroko=True)
    h.boot()
    assert h.control is not None

    h.control.send([OP_OFFER, 1, 0, 0, 0, 16384, (1 << 32) | TASK_CLASS, 8])
    assert h.run(["0 LTASK-START REPORT"]) == [0]
    grant_reply = h.control.recv()
    assert grant_reply is not None and (grant_reply[0] >> 32) == CHIP_OK
    task_pair, _, _ = h.read_grant_record(grant_reply[2])

    src = """\
: PAIR-CAR ( p: ref -- n: n )
    OBJ-CAR THROW OBJ>INT THROW ;

: REF-ID ( p: ref -- r: ref )
    DUP DROP ;
"""
    assert h.eval_uroko(src) == [0, 0]

    # Fake shared-heap cons-cell tagged ref (low 3 bits = 0b011) in standalone handle table
    fake_cons_ref = 0x2000_0103
    h.run([
        ": _SA-LIVE ( -- n ) 0 128 0 DO I _U-SA-SLOT 16 + @ 0<> IF 1+ THEN LOOP ;",
        f"_U-WIN-OPEN THROW {fake_cons_ref} _U-HMAKE THROW CONSTANT H-PAIR _U-WIN-CLOSE",
    ])
    assert h.run(["_SA-LIVE REPORT"]) == [1]

    # 1) Passing handle(ref) directly to TASK resolves via _U-HGET -> sends raw fake_cons_ref
    assert h.run(["H-PAIR W' PAIR-CAR TASK CONSTANT T-H"]) == []
    req = task_pair.recv()
    assert req is not None and (req[0] & 0xFFFF) == LTASK_OP_EVAL_LISP
    assert req[6] == fake_cons_ref and req[7] == 1
    task_pair.send([LTASK_OP_EVAL_LISP | REPLY_BIT | (CHIP_OK << 32), req[1], 0, 0, 0, 0, (-14) & MASK64, 0])
    assert h.run(["T-H AWAIT REPORT REPORT", "_SA-LIVE REPORT"]) == [0, -7, 1]

    # 2) Auto-lent ref via _U-TASK-LEND keeps temp handle alive in flight, then drops on AWAIT
    assert h.run([
        f"_U-WIN-OPEN THROW {fake_cons_ref} W' PAIR-CAR _U-TASK-LEND CONSTANT T-L _U-WIN-CLOSE",
        "_SA-LIVE REPORT",
    ]) == [2]  # H-PAIR + temporary lent handle both live while task is pending
    req2 = task_pair.recv()
    assert req2 is not None and req2[6] == fake_cons_ref
    task_pair.send([LTASK_OP_EVAL_LISP | REPLY_BIT | (CHIP_OK << 32), req2[1], 0, 0, 0, 0, 84, 0])
    assert h.run(["T-L AWAIT REPORT REPORT", "_SA-LIVE REPORT"]) == [0, 42, 1]

    # 3) Ref result ((raw & 7) == 3) returned unchanged when managed-data chiplet is not active
    assert h.run(["H-PAIR W' REF-ID TASK CONSTANT T-R"]) == []
    req3 = task_pair.recv()
    assert req3 is not None and req3[6] == fake_cons_ref
    task_pair.send([LTASK_OP_EVAL_LISP | REPLY_BIT | (CHIP_OK << 32), req3[1], 0, 0, 0, 0, fake_cons_ref, 0])
    assert h.run(["T-R AWAIT REPORT REPORT"]) == [0, fake_cons_ref]

    # 4) Unanswered cancel in LTASK-AWAIT resets port and returns (0, CHIP-FAILED)
    h.on_tick = None
    assert h.run([
        "3 CHIP-DEADLINE !",
        'S" hung" 0 0 LTASK-SUBMIT-LISP THROW LTASK-AWAIT REPORT REPORT',
        "LTASK-READY? REPORT",
        "0 CHIP-DOWN? REPORT",
    ]) == [CHIP_FAILED, 0, 0, -1]
