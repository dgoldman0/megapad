# SPDX-FileCopyrightText: 2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Tests for chiplet.f Part 9c Class 2 Sandbox Link Client (SANDBOX-CLASS = 2).

Drives ``chiplet.f`` loaded in userland (``ENTER-USERLAND``) on the hosted
MegaPad simulator against ``ManualChiplet`` over the real C++ chiplet port
bridge (``shared/accel/chiplet_port.cpp``), verifying:

1. Class 2 ``OFFER`` handshake, queue/memory clamping, ``LSBOX-START``,
   ``LSBOX-READY?``, and ``LSBOX-MEM``.
2. Synchronous ``LSBOX-RUN`` with realistic ``"SBXREQ01"`` / ``"SBXRES01"``
   envelopes for ``OK``, ``GUEST-TRAP``, ``RESOURCE-EXHAUSTED``, and wire
   failures.
3. Up to 8 concurrent in-flight ``LSBOX-SUBMIT`` jobs with pairwise disjoint
   64-byte-aligned request and reply slices, out-of-order replies,
   ``LSBOX-POLL`` / ``LSBOX-AWAIT``, and working-memory slice reuse with zero
   leaks.
4. ``LSBOX-CANCEL`` (in-flight slice protection until reply, fire-and-forget
   reclamation, cancel-after-reply, cancel-then-await), insufficient
   ``dst-cap`` protection with canary guard verification, corrupt chiplet
   ``OUT_LEN`` rejection, and ``LSBOX-AWAIT`` timeout / unanswered-cancel
   port reset.
5. Coexistence of Class 2, Class 3, Class 4, and ``LEND`` on one 8-range port
   via ``CHIP-REGION``, plus clean teardown and re-boot after ``CHIP-RESET``.
"""

from __future__ import annotations

import re
import struct
from pathlib import Path
from typing import Callable

import _megaforth_native  # noqa: F401
from simulator.errors import ForthAbort
from simulator.platform import Topology, create_address_space
from simulator.runtime import MegaForthRuntime

MEGAPAD = Path(__file__).resolve().parents[1]
KDOS = (MEGAPAD / "kdos.f").read_text(encoding="utf-8")
CHIPLET = (MEGAPAD / "chiplet.f").read_text(encoding="utf-8")

EXT_SIZE = 16 << 20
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

CHIP_E_ABSENT = -1001
CHIP_E_TIMEOUT = -1002
CHIP_E_BROKEN = -1003
CHIP_E_NOMEM = -1004
CHIP_E_REFUSED = -1005

SANDBOX_CLASS = 2
TASK_CLASS = 3
TILE_CLASS = 4
LSBOX_OP_RUN = 0x100

# Sandbox result classes (matching Akashic sandbox/vm.f SBOX-VM-CLASS-*)
SBOX_CLASS_OK = 0
SBOX_CLASS_GUEST_TRAP = 4
SBOX_CLASS_RESOURCE_EXHAUSTED = 5
SBOX_CLASS_CANCELLED = 8
SBOX_CLASS_HOST_FAILURE = 9

SBOX_TRAP_DIVIDE_BY_ZERO = 8
SBOX_EXHAUST_INSTRUCTION_UNITS = 1

_REPORT = re.compile(r"<(-?\d+) >")


def make_sbxreq(
    entry_id: int,
    *,
    instr_budget: int = 10_000,
    val_budget: int = 1_000,
    copy_budget: int = 4_096,
    plan_bytes: bytes = b"\x01\x02\x03\x04plan-body",
    input_bytes: bytes = b"\x03\x00\x00\x00\x2a\x00\x00\x00",
) -> bytes:
    """Build a realistic canonical SBXREQ01 request envelope."""
    header = struct.pack(
        "<8sQQQQQQQ",
        b"SBXREQ01",
        1,
        entry_id,
        instr_budget,
        val_budget,
        copy_budget,
        len(plan_bytes),
        len(input_bytes),
    )
    return header + plan_bytes + input_bytes


def make_sbxres(
    result_class: int,
    detail: int,
    *,
    instr_used: int = 42,
    val_ops_used: int = 5,
    copy_bytes_used: int = 16,
    peak_stack: int = 4,
    peak_frames: int = 2,
    output_bytes: bytes = b"",
) -> bytes:
    """Build a realistic canonical SBXRES01 result envelope (96-byte header + payload)."""
    header = struct.pack(
        "<8sQQQQQQQQQQQ",
        b"SBXRES01",
        1,
        result_class,
        detail,
        instr_used,
        val_ops_used,
        copy_bytes_used,
        peak_stack,
        peak_frames,
        len(output_bytes),
        0,
        0,
    )
    assert len(header) == 96
    return header + output_bytes


class ChipletPair:
    """Chiplet-side view of a MegaPad queue pair (chiplet-link.md s8)."""

    def __init__(self, chiplet, rec_words: list[int]) -> None:
        self.chiplet = chiplet
        self.to_ring = rec_words[0]
        self.to_head = rec_words[1]
        self.from_ring = rec_words[2]
        self.from_head = rec_words[3]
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
        assert (addr & 7) == 0
        # Pad tail to an 8-byte boundary for word bursts (stays within 64B slice)
        padded = data + bytes((-len(data)) & 7)
        words = [
            int.from_bytes(padded[i:i + 8], "little")
            for i in range(0, len(padded), 8)
        ]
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


class SandboxChipletHarness:
    """Hosted MegaPad simulator running KDOS + userland chiplet.f against a
    Python-driven ManualChiplet on port 0."""

    def __init__(self) -> None:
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

        def monotonic_ns() -> int:
            self.now_ns += self.clock_step_ns
            if self.chiplet.released and len(self.chiplet.releases) > self._release_seen:
                self._release_seen = len(self.chiplet.releases)
                self._attach_control_block()
                self.chiplet.set_status(True, False)
            if self.on_tick is not None:
                self.on_tick()
            return self.now_ns

        self.runtime.rtc.bind_monotonic_clock(monotonic_ns)
        self.runtime.evaluate(KDOS.encode(), source_name="kdos.f")
        self.runtime.evaluate(b"ENTER-USERLAND\n", source_name="userland")
        self.runtime.evaluate(CHIPLET.encode(), source_name="chiplet.f")
        self.runtime.evaluate(
            b': REPORT ( x -- ) ." <" . ." >" ;\n'
            b'16384 ALLOCATE ABORT" req" CONSTANT _REQ\n'
            b'16384 ALLOCATE ABORT" dst" CONSTANT _DST\n'
            b': _LS-ACTIVE-SLOTS ( -- n )\n'
            b'    0 _LS-MAX 0 DO I _LS-SLOT LS.STATE LS@ 0<> IF 1+ THEN LOOP ;\n'
            b': _LS-RESERVED-BYTES ( -- u )\n'
            b'    0 _LS-MAX 0 DO\n'
            b'        I _LS-SLOT DUP LS.STATE LS@ IF\n'
            b'            DUP LS.REQ-SZ LS@ SWAP LS.OUT-SZ LS@ + +\n'
            b'        ELSE DROP THEN\n'
            b'    LOOP ;\n',
            source_name="setup",
        )
        self.runtime.drain_uart_output()
        self.req_addr, self.dst_addr = self.run(["_REQ REPORT _DST REPORT"])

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

    def offer_sandbox(
        self,
        *,
        tag: int = 1,
        qcap: int = 0,
        mem_bytes: int = 0,
        via_start: bool = True,
    ) -> tuple[ChipletPair, int, int]:
        assert self.control is not None
        self.control.send([
            OP_OFFER, tag, 0, 0, 0, mem_bytes, (1 << 32) | SANDBOX_CLASS, qcap
        ])
        if via_start:
            assert self.run(["0 LSBOX-START REPORT", "LSBOX-READY? REPORT"]) == [0, -1]
        else:
            self.run(["_CHIP-SERVICE"])
        reply = self.control.recv()
        assert reply is not None and (reply[0] >> 32) == CHIP_OK and reply[3] == 64
        return self.read_grant_record(reply[2])

    def write_req(self, payload: bytes, offset: int = 0) -> tuple[int, int]:
        addr = self.req_addr + offset
        self.memory.write_bytes(addr, payload)
        return addr, len(payload)


# ===========================================================================
# 1. Class 2 OFFER handshake, clamping, LSBOX-START, LSBOX-READY?, LSBOX-MEM
# ===========================================================================

def test_class2_offer_handshake_clamping_and_start() -> None:
    h = SandboxChipletHarness()
    h.boot()

    # Before OFFER: not ready, empty mem, operations fail with CHIP-E-ABSENT
    assert h.run([
        "LSBOX-READY? REPORT",
        "LSBOX-MEM REPORT REPORT",
        "_REQ 32 256 LSBOX-SUBMIT REPORT REPORT",
        "1 LSBOX-CANCEL REPORT",
        "_REQ 32 _DST 256 LSBOX-RUN REPORT REPORT REPORT REPORT",
    ]) == [
        0,
        0, 0,
        CHIP_E_ABSENT, 0,
        CHIP_E_ABSENT,
        CHIP_E_ABSENT, 0, 0, 0,
    ]

    # Wrong versions (0 and 2) are REFUSED
    assert (h.ctrl_call(OP_OFFER, 1, arg0=(0 << 32) | SANDBOX_CLASS)[0] >> 32) == CHIP_REFUSED
    assert (h.ctrl_call(OP_OFFER, 2, arg0=(2 << 32) | SANDBOX_CLASS)[0] >> 32) == CHIP_REFUSED
    assert h.run(["LSBOX-READY? REPORT"]) == [0]

    # Default OFFER (qcap=0 -> 8, out_len=0 -> 65536) granted during LSBOX-START
    sbox_pair, mem_addr, mem_len = h.offer_sandbox(tag=3, qcap=0, mem_bytes=0, via_start=True)
    assert sbox_pair.to_cap == 8 and sbox_pair.from_cap == 8
    assert mem_len == 65536
    assert (mem_addr & 63) == 0
    assert h.run(["LSBOX-MEM REPORT REPORT"]) == [65536, mem_addr]

    # Calling LSBOX-START again when already ready returns 0 immediately
    assert h.run(["0 LSBOX-START REPORT"]) == [0]

    # Duplicate OFFER while ready is REFUSED
    assert (h.ctrl_call(OP_OFFER, 4, arg0=(1 << 32) | SANDBOX_CLASS)[0] >> 32) == CHIP_REFUSED

    # Reset and verify low clamping (out_len=1024 -> 8192, qcap=5 -> 8)
    h.run(["0 CHIP-RESET"])
    h.boot()
    sbox_pair, mem_addr, mem_len = h.offer_sandbox(tag=5, qcap=5, mem_bytes=1024)
    assert sbox_pair.to_cap == 8 and sbox_pair.from_cap == 8
    assert mem_len == 8192
    assert h.run(["LSBOX-MEM REPORT REPORT"]) == [8192, mem_addr]

    # Reset and verify high clamping (out_len=262144 -> 131072, qcap=100 -> 64)
    h.run(["0 CHIP-RESET"])
    h.boot()
    sbox_pair, mem_addr, mem_len = h.offer_sandbox(tag=6, qcap=100, mem_bytes=262144)
    assert sbox_pair.to_cap == 64 and sbox_pair.from_cap == 64
    assert mem_len == 131072
    assert h.run(["LSBOX-MEM REPORT REPORT"]) == [131072, mem_addr]


# ===========================================================================
# 2. Synchronous LSBOX-RUN with realistic SBXREQ01 -> SBXRES01 payloads
# ===========================================================================

def test_lsbox_run_ok_trap_exhausted_and_validation() -> None:
    h = SandboxChipletHarness()
    h.boot()
    sbox_pair, mem_addr, mem_len = h.offer_sandbox()

    seen: list[dict] = []

    def handle_sandbox() -> None:
        while True:
            req = sbox_pair.recv()
            if req is None:
                break
            op = req[0] & 0xFFFF
            tag = req[1]
            assert op == LSBOX_OP_RUN
            in_addr, in_len, out_addr, out_len = req[2], req[3], req[4], req[5]
            assert (in_addr & 63) == 0 and (out_addr & 63) == 0
            assert mem_addr <= in_addr and in_addr + in_len <= mem_addr + mem_len
            assert mem_addr <= out_addr and out_addr + out_len <= mem_addr + mem_len
            raw = sbox_pair.read_bytes(in_addr, in_len)
            magic, ver, entry_id = struct.unpack_from("<8sQQ", raw, 0)
            assert magic == b"SBXREQ01" and ver == 1
            seen.append({"tag": tag, "entry_id": entry_id, "in_len": in_len, "out_len": out_len})

            if entry_id == 1:
                # OK with canonical value payload (UTF8 "hello-lm1")
                res = make_sbxres(
                    SBOX_CLASS_OK, 0,
                    instr_used=128, val_ops_used=9, copy_bytes_used=9,
                    output_bytes=b"\x05\x09\x00\x00\x00hello-lm1",
                )
                sbox_pair.write_bytes(out_addr, res)
                sbox_pair.send([
                    op | REPLY_BIT | (CHIP_OK << 32), tag,
                    0, 0, 0, len(res), SBOX_CLASS_OK, 0,
                ])
            elif entry_id == 2:
                # GUEST-TRAP (divide by zero) with usage counters
                res = make_sbxres(
                    SBOX_CLASS_GUEST_TRAP, SBOX_TRAP_DIVIDE_BY_ZERO,
                    instr_used=77, val_ops_used=3, copy_bytes_used=0,
                    peak_stack=6, peak_frames=3,
                )
                sbox_pair.write_bytes(out_addr, res)
                sbox_pair.send([
                    op | REPLY_BIT | (CHIP_OK << 32), tag,
                    0, 0, 0, len(res), SBOX_CLASS_GUEST_TRAP, SBOX_TRAP_DIVIDE_BY_ZERO,
                ])
            elif entry_id == 3:
                # RESOURCE-EXHAUSTED (instruction units) with usage counters
                res = make_sbxres(
                    SBOX_CLASS_RESOURCE_EXHAUSTED, SBOX_EXHAUST_INSTRUCTION_UNITS,
                    instr_used=10_000, val_ops_used=55, copy_bytes_used=128,
                    peak_stack=12, peak_frames=4,
                )
                sbox_pair.write_bytes(out_addr, res)
                sbox_pair.send([
                    op | REPLY_BIT | (CHIP_OK << 32), tag,
                    0, 0, 0, len(res),
                    SBOX_CLASS_RESOURCE_EXHAUSTED, SBOX_EXHAUST_INSTRUCTION_UNITS,
                ])
            else:
                # Wire-level CHIP_FAILED
                sbox_pair.send([
                    op | REPLY_BIT | (CHIP_FAILED << 32), tag,
                    0, 0, 0, 0, SBOX_CLASS_HOST_FAILURE, 99,
                ])

    h.on_tick = handle_sandbox

    # 1) OK result
    req1 = make_sbxreq(1)
    raddr, rlen = h.write_req(req1)
    expected_ok = make_sbxres(
        SBOX_CLASS_OK, 0,
        instr_used=128, val_ops_used=9, copy_bytes_used=9,
        output_bytes=b"\x05\x09\x00\x00\x00hello-lm1",
    )
    ior, detail, rclass, out_len = h.run([
        f"{raddr} {rlen} _DST 1024 LSBOX-RUN REPORT REPORT REPORT REPORT"
    ])
    assert (out_len, rclass, detail, ior) == (len(expected_ok), SBOX_CLASS_OK, 0, CHIP_OK)
    assert h.memory.read_bytes(h.dst_addr, out_len) == expected_ok

    # 2) GUEST-TRAP result
    req2 = make_sbxreq(2)
    raddr, rlen = h.write_req(req2)
    expected_trap = make_sbxres(
        SBOX_CLASS_GUEST_TRAP, SBOX_TRAP_DIVIDE_BY_ZERO,
        instr_used=77, val_ops_used=3, copy_bytes_used=0,
        peak_stack=6, peak_frames=3,
    )
    ior, detail, rclass, out_len = h.run([
        f"{raddr} {rlen} _DST 1024 LSBOX-RUN REPORT REPORT REPORT REPORT"
    ])
    assert (out_len, rclass, detail, ior) == (
        len(expected_trap), SBOX_CLASS_GUEST_TRAP, SBOX_TRAP_DIVIDE_BY_ZERO, CHIP_OK
    )
    assert h.memory.read_bytes(h.dst_addr, out_len) == expected_trap

    # 3) RESOURCE-EXHAUSTED result
    req3 = make_sbxreq(3)
    raddr, rlen = h.write_req(req3)
    expected_exh = make_sbxres(
        SBOX_CLASS_RESOURCE_EXHAUSTED, SBOX_EXHAUST_INSTRUCTION_UNITS,
        instr_used=10_000, val_ops_used=55, copy_bytes_used=128,
        peak_stack=12, peak_frames=4,
    )
    ior, detail, rclass, out_len = h.run([
        f"{raddr} {rlen} _DST 1024 LSBOX-RUN REPORT REPORT REPORT REPORT"
    ])
    assert (out_len, rclass, detail, ior) == (
        len(expected_exh), SBOX_CLASS_RESOURCE_EXHAUSTED, SBOX_EXHAUST_INSTRUCTION_UNITS, CHIP_OK
    )
    assert h.memory.read_bytes(h.dst_addr, out_len) == expected_exh

    # 4) Wire-level CHIP_FAILED
    req4 = make_sbxreq(4)
    raddr, rlen = h.write_req(req4)
    ior, detail, rclass, out_len = h.run([
        f"{raddr} {rlen} _DST 1024 LSBOX-RUN REPORT REPORT REPORT REPORT"
    ])
    assert (out_len, rclass, detail, ior) == (0, SBOX_CLASS_HOST_FAILURE, 99, CHIP_FAILED)

    # 5) Input argument validation
    assert h.run([
        "0 32 256 LSBOX-SUBMIT REPORT REPORT",
        "_REQ 0 256 LSBOX-SUBMIT REPORT REPORT",
        "_REQ 32 -1 LSBOX-SUBMIT REPORT REPORT",
        "_REQ 999999 256 LSBOX-SUBMIT REPORT REPORT",
        "_REQ 32 _DST -1 LSBOX-RUN REPORT REPORT REPORT REPORT",
    ]) == [
        CHIP_E_REFUSED, 0,
        CHIP_E_REFUSED, 0,
        CHIP_E_REFUSED, 0,
        CHIP_E_NOMEM, 0,
        CHIP_E_REFUSED, 0, 0, 0,
    ]
    assert h.run(["_LS-ACTIVE-SLOTS REPORT _LS-RESERVED-BYTES REPORT"]) == [0, 0]


# ===========================================================================
# 3. 8 concurrent in-flight jobs, out-of-order replies, and 0-leak slice reuse
# ===========================================================================

def test_concurrent_inflight_out_of_order_and_slice_reuse() -> None:
    h = SandboxChipletHarness()
    h.boot()
    sbox_pair, mem_addr, mem_len = h.offer_sandbox(qcap=16, mem_bytes=65536)

    # Submit 8 concurrent jobs with varying request sizes and out-cap sizes
    # (including small out-cap=32 to verify >= 96B rounded up to 64B -> 128B!).
    reqs: list[bytes] = []
    out_caps = [32, 96, 128, 200, 256, 384, 512, 1024]
    submit_lines: list[str] = []
    off = 0
    for i in range(8):
        payload = make_sbxreq(
            100 + i,
            plan_bytes=(bytes([0x40 + i]) * (64 + i * 37)),
            input_bytes=(bytes([0x80 + i]) * (16 + i * 9)),
        )
        reqs.append(payload)
        addr, length = h.write_req(payload, off)
        off += (length + 63) & ~63
        submit_lines.append(
            f"{addr} {length} {out_caps[i]} LSBOX-SUBMIT THROW DUP REPORT CONSTANT J{i}"
        )

    tags = h.run(submit_lines)
    assert len(tags) == 8 and len(set(tags)) == 8
    assert h.run(["_LS-ACTIVE-SLOTS REPORT"]) == [8]

    # 9th concurrent job hits slot limit cleanly -> (0, CHIP-E-NOMEM)
    assert h.run(["_REQ 64 256 LSBOX-SUBMIT REPORT REPORT"]) == [CHIP_E_NOMEM, 0]

    # Before any reply arrives, LSBOX-POLL returns (0 0 0 0 FALSE)
    assert h.run([
        "J0 _DST 1024 LSBOX-POLL REPORT REPORT REPORT REPORT REPORT",
        "J7 _DST 1024 LSBOX-POLL REPORT REPORT REPORT REPORT REPORT",
    ]) == [0, 0, 0, 0, 0, 0, 0, 0, 0, 0]

    # Chiplet drains all 8 requests BEFORE replying to any of them
    pending: dict[int, tuple[int, int, int, int, bytes]] = {}
    all_slices: list[tuple[int, int]] = []
    for _ in range(8):
        entry = sbox_pair.recv()
        assert entry is not None and (entry[0] & 0xFFFF) == LSBOX_OP_RUN
        tg, in_a, in_l, out_a, out_l = entry[1], entry[2], entry[3], entry[4], entry[5]
        assert (in_a & 63) == 0 and (out_a & 63) == 0
        assert out_l >= 128 and (out_l & 63) == 0
        assert mem_addr <= in_a and in_a + in_l <= mem_addr + mem_len
        assert mem_addr <= out_a and out_a + out_l <= mem_addr + mem_len
        in_sz = (in_l + 63) & ~63
        all_slices.append((in_a, in_a + in_sz))
        all_slices.append((out_a, out_a + out_l))
        pending[tg] = (in_a, in_l, out_a, out_l, sbox_pair.read_bytes(in_a, in_l))

    assert len(pending) == 8
    # Verify ALL 16 slices (8 req + 8 out) are strictly pairwise disjoint!
    all_slices.sort()
    for (s0, e0), (s1, e1) in zip(all_slices, all_slices[1:]):
        assert e0 <= s1, f"overlapping slices [{s0:#x},{e0:#x}) and [{s1:#x},{e1:#x})"

    # Verify every request payload matches byte-for-byte
    for i, tg in enumerate(tags):
        assert pending[tg][4] == reqs[i]
        expected_out_sz = (max(out_caps[i], 96) + 63) & ~63
        assert pending[tg][3] == expected_out_sz

    # Send replies OUT OF ORDER with distinct SBXRES01 payloads & classes/details
    reply_order = [7, 2, 5, 0, 6, 1, 4, 3]
    expected_replies: dict[int, tuple[bytes, int, int]] = {}
    for i in reply_order:
        tg = tags[i]
        out_a = pending[tg][2]
        rclass = SBOX_CLASS_OK if (i % 2 == 0) else SBOX_CLASS_GUEST_TRAP
        rdetail = 0 if (i % 2 == 0) else (i + 1)
        body = bytes([0x20 + i]) * (12 + i * 3) if rclass == SBOX_CLASS_OK else b""
        res = make_sbxres(rclass, rdetail, instr_used=100 + i, output_bytes=body)
        expected_replies[i] = (res, rclass, rdetail)
        sbox_pair.write_bytes(out_a, res)
        sbox_pair.send([
            LSBOX_OP_RUN | REPLY_BIT | (CHIP_OK << 32), tg,
            0, 0, 0, len(res), rclass, rdetail,
        ])

    # Poll/await in yet another order (mix of LSBOX-POLL and LSBOX-AWAIT)
    # First service replies so Job 0 is in STATE=2 (req_slice freed, out_slice protected!)
    h.run(["_CHIP-SERVICE"])
    # Take Job 3 first (opens a slot) and immediately submit a new Job X while Job 0 is still unpolled!
    res3, cls3, det3 = expected_replies[3]
    got3 = h.run(["J3 _DST 1024 LSBOX-POLL REPORT REPORT REPORT REPORT REPORT"])
    assert got3 == [-1, CHIP_OK, det3, cls3, len(res3)]
    assert h.memory.read_bytes(h.dst_addr, len(res3)) == res3

    # Submit Job X while Jobs 0,1,2,4,5,6,7 are still sitting in STATE=2 with unread out_slices:
    # Job X must NOT clobber any unread out_slice!
    req_x = make_sbxreq(999, plan_bytes=b"X" * 100)
    xa, xl = h.write_req(req_x, 8192)
    tx = h.run([f"{xa} {xl} 256 LSBOX-SUBMIT THROW DUP REPORT CONSTANT JX"])[0]
    ex = sbox_pair.recv()
    assert ex is not None and ex[1] == tx
    # Verify Job X's slices do not overlap ANY remaining unread out_slice
    x_req = (ex[2], ex[2] + ((ex[3] + 63) & ~63))
    x_out = (ex[4], ex[4] + ex[5])
    for j in [0, 1, 2, 4, 5, 6, 7]:
        oa, ol = pending[tags[j]][2], pending[tags[j]][3]
        assert x_req[1] <= oa or x_req[0] >= oa + ol
        assert x_out[1] <= oa or x_out[0] >= oa + ol
    res_x = make_sbxres(SBOX_CLASS_OK, 0, output_bytes=b"job-x-ok")
    sbox_pair.write_bytes(ex[4], res_x)
    sbox_pair.send([
        LSBOX_OP_RUN | REPLY_BIT | (CHIP_OK << 32), tx,
        0, 0, 0, len(res_x), SBOX_CLASS_OK, 0,
    ])

    # Now drain the remaining 7 original jobs + Job X
    for idx, use_poll in [(0, True), (5, False), (2, True), (7, False), (1, True), (6, False), (4, True)]:
        res, rclass, rdetail = expected_replies[idx]
        if use_poll:
            got = h.run([f"J{idx} _DST 2048 LSBOX-POLL REPORT REPORT REPORT REPORT REPORT"])
            assert got == [-1, CHIP_OK, rdetail, rclass, len(res)]
        else:
            got = h.run([f"J{idx} _DST 2048 LSBOX-AWAIT REPORT REPORT REPORT REPORT"])
            assert got == [CHIP_OK, rdetail, rclass, len(res)]
        assert h.memory.read_bytes(h.dst_addr, len(res)) == res

    gotx = h.run(["JX _DST 2048 LSBOX-AWAIT REPORT REPORT REPORT REPORT"])
    assert gotx == [CHIP_OK, 0, SBOX_CLASS_OK, len(res_x)]
    assert h.memory.read_bytes(h.dst_addr, len(res_x)) == res_x

    # Zero active slots and zero reserved bytes after all jobs complete!
    assert h.run(["_LS-ACTIVE-SLOTS REPORT _LS-RESERVED-BYTES REPORT"]) == [0, 0]

    # Reuse stress: 20 sequential 4 KiB req + 4 KiB out jobs (> 160 KiB total on 64 KiB pool)
    big_req = make_sbxreq(555, plan_bytes=b"P" * 4000)
    ba, bl = h.write_req(big_req)
    first_in_addrs: list[int] = []

    def echo_small() -> None:
        while True:
            e = sbox_pair.recv()
            if e is None:
                break
            first_in_addrs.append(e[2])
            res = make_sbxres(SBOX_CLASS_OK, 0, output_bytes=b"ok")
            sbox_pair.write_bytes(e[4], res)
            sbox_pair.send([
                LSBOX_OP_RUN | REPLY_BIT | (CHIP_OK << 32), e[1],
                0, 0, 0, len(res), SBOX_CLASS_OK, 0,
            ])

    h.on_tick = echo_small
    for _ in range(20):
        got = h.run([f"{ba} {bl} _DST 4096 LSBOX-RUN REPORT REPORT REPORT REPORT"])
        assert got[0] == CHIP_OK and got[3] == 98
    # Every single sequential job reuses offset 0 (mem_addr) -> 0 fragmentation / 0 leaks!
    assert all(a == mem_addr for a in first_in_addrs)
    assert h.run(["_LS-ACTIVE-SLOTS REPORT _LS-RESERVED-BYTES REPORT"]) == [0, 0]


# ===========================================================================
# 4. LSBOX-CANCEL, dst-cap overflow protection, corrupt OUT_LEN, timeouts
# ===========================================================================

def test_cancel_dst_cap_guard_corrupt_reply_and_timeouts() -> None:
    h = SandboxChipletHarness()
    h.boot()
    sbox_pair, mem_addr, _ = h.offer_sandbox()

    # 4a) Insufficient dst-cap protection (NO buffer overwrite past dst_cap!)
    req = make_sbxreq(10)
    ra, rl = h.write_req(req)
    big_res = make_sbxres(SBOX_CLASS_OK, 0, output_bytes=bytes(range(104)))  # 200 bytes total
    assert len(big_res) == 200

    # Surround dst window with 64-byte 0xA5 guard bands before and after
    guard_off = 64
    dst_cap = 64
    dst_base = h.dst_addr + guard_off
    h.memory.write_bytes(h.dst_addr, bytes([0xA5]) * 512)

    tg = h.run([f"{ra} {rl} 512 LSBOX-SUBMIT THROW DUP REPORT CONSTANT T-OVER"])[0]
    e = sbox_pair.recv()
    assert e is not None and e[1] == tg
    sbox_pair.write_bytes(e[4], big_res)
    sbox_pair.send([
        LSBOX_OP_RUN | REPLY_BIT | (CHIP_OK << 32), tg,
        0, 0, 0, len(big_res), SBOX_CLASS_OK, 7,
    ])
    got = h.run([f"T-OVER {dst_base} {dst_cap} LSBOX-POLL REPORT REPORT REPORT REPORT REPORT"])
    assert got == [-1, CHIP_E_NOMEM, 7, SBOX_CLASS_OK, len(big_res)]
    # First dst_cap bytes copied, guard bands completely untouched!
    assert h.memory.read_bytes(h.dst_addr, guard_off) == bytes([0xA5]) * guard_off
    assert h.memory.read_bytes(dst_base, dst_cap) == big_res[:dst_cap]
    assert h.memory.read_bytes(dst_base + dst_cap, 256) == bytes([0xA5]) * 256
    assert h.run(["_LS-ACTIVE-SLOTS REPORT _LS-RESERVED-BYTES REPORT"]) == [0, 0]

    # Also verify insufficient dst-cap via synchronous LSBOX-RUN with dst_cap=48 (< 96B header)
    h.memory.write_bytes(h.dst_addr, bytes([0x5A]) * 512)
    run_res = make_sbxres(SBOX_CLASS_GUEST_TRAP, 11, output_bytes=b"12345678")  # 104 bytes

    def reply_run_res() -> None:
        while True:
            ev = sbox_pair.recv()
            if ev is None:
                break
            assert ev[5] >= 128  # reserved slice >= 96B rounded to 64B!
            sbox_pair.write_bytes(ev[4], run_res)
            sbox_pair.send([
                LSBOX_OP_RUN | REPLY_BIT | (CHIP_OK << 32), ev[1],
                0, 0, 0, len(run_res), SBOX_CLASS_GUEST_TRAP, 11,
            ])

    h.on_tick = reply_run_res
    got_run = h.run([f"{ra} {rl} {dst_base} 48 LSBOX-RUN REPORT REPORT REPORT REPORT"])
    assert got_run == [CHIP_E_NOMEM, 11, SBOX_CLASS_GUEST_TRAP, len(run_res)]
    assert h.memory.read_bytes(h.dst_addr, guard_off) == bytes([0x5A]) * guard_off
    assert h.memory.read_bytes(dst_base, 48) == run_res[:48]
    assert h.memory.read_bytes(dst_base + 48, 256) == bytes([0x5A]) * 256
    h.on_tick = None

    # 4b) Corrupt chiplet reply.OUT_LEN > reserved OUT_SZ -> CHIP_FAILED, dst untouched
    h.memory.write_bytes(dst_base, bytes([0xCC]) * 128)
    tg_bad = h.run([f"{ra} {rl} 128 LSBOX-SUBMIT THROW DUP REPORT CONSTANT T-BAD"])[0]
    eb = sbox_pair.recv()
    assert eb is not None and eb[1] == tg_bad
    sbox_pair.send([
        LSBOX_OP_RUN | REPLY_BIT | (CHIP_OK << 32), tg_bad,
        0, 0, 0, 0x100000, SBOX_CLASS_OK, 0,
    ])
    got_bad = h.run([f"T-BAD {dst_base} 128 LSBOX-AWAIT REPORT REPORT REPORT REPORT"])
    assert got_bad == [CHIP_FAILED, 0, 0, 0]
    assert h.memory.read_bytes(dst_base, 128) == bytes([0xCC]) * 128
    assert h.run(["_LS-ACTIVE-SLOTS REPORT _LS-RESERVED-BYTES REPORT"]) == [0, 0]

    # 4c) LSBOX-CANCEL: sends _OP-CANCEL, keeps slices protected until reply, then reclaims!
    t1 = h.run([f"{ra} {rl} 512 LSBOX-SUBMIT THROW DUP REPORT CONSTANT TC1"])[0]
    e1 = sbox_pair.recv()
    assert e1 is not None and e1[1] == t1
    assert h.run(["TC1 LSBOX-CANCEL REPORT"]) == [0]
    creq = sbox_pair.recv()
    assert creq is not None and (creq[0] & 0xFFFF) == OP_CANCEL and creq[1] == t1

    # Submit T2 BEFORE chiplet replies to T1 -> T2 MUST NOT overlap T1's slices!
    t2 = h.run([f"{ra} {rl} 512 LSBOX-SUBMIT THROW DUP REPORT CONSTANT TC2"])[0]
    e2 = sbox_pair.recv()
    assert e2 is not None and e2[1] == t2
    t1_end = max(e1[2] + ((e1[3] + 63) & ~63), e1[4] + e1[5])
    assert e2[2] >= t1_end and e2[4] >= t1_end

    # Chiplet replies CHIP_CANCELLED to T1 -> fire-and-forget reclamation frees T1!
    sbox_pair.send([
        LSBOX_OP_RUN | REPLY_BIT | (CHIP_CANCELLED << 32), t1,
        0, 0, 0, 0, SBOX_CLASS_CANCELLED, 0,
    ])
    h.run(["_CHIP-SERVICE"])
    assert h.run(["_LS-ACTIVE-SLOTS REPORT"]) == [1]  # only T2 remains!

    # Submit T3 -> reuses T1's freed space starting at mem_addr!
    t3 = h.run([f"{ra} {rl} 256 LSBOX-SUBMIT THROW DUP REPORT CONSTANT TC3"])[0]
    e3 = sbox_pair.recv()
    assert e3 is not None and e3[1] == t3 and e3[2] == mem_addr

    # Cancel T2 AFTER its reply arrived (STATE=2) -> reclaimed immediately without leaking
    sbox_pair.send([
        LSBOX_OP_RUN | REPLY_BIT | (CHIP_OK << 32), t2,
        0, 0, 0, 0, SBOX_CLASS_OK, 0,
    ])
    h.run(["_CHIP-SERVICE"])
    assert h.run(["TC2 LSBOX-CANCEL REPORT", "_LS-ACTIVE-SLOTS REPORT"]) == [0, 1]

    # Cancel T3 then call LSBOX-AWAIT -> returns CHIP_CANCELLED cleanly and reclaims on reply
    assert h.run(["TC3 LSBOX-CANCEL REPORT"]) == [0]
    c3 = sbox_pair.recv()
    assert c3 is not None and (c3[0] & 0xFFFF) == OP_CANCEL and c3[1] == t3
    sbox_pair.send([
        LSBOX_OP_RUN | REPLY_BIT | (CHIP_CANCELLED << 32), t3,
        0, 0, 0, 0, SBOX_CLASS_CANCELLED, 0,
    ])
    assert h.run([f"TC3 _DST 256 LSBOX-AWAIT REPORT REPORT REPORT REPORT"]) == [
        CHIP_CANCELLED, 0, 0, 0
    ]
    assert h.run(["_LS-ACTIVE-SLOTS REPORT _LS-RESERVED-BYTES REPORT"]) == [0, 0]

    # 4d) LSBOX-AWAIT timeout sends _OP-CANCEL; when answered -> CHIP_CANCELLED, port stays up
    def answer_cancel_only() -> None:
        while True:
            ev = sbox_pair.recv()
            if ev is None:
                break
            if (ev[0] & 0xFFFF) == OP_CANCEL:
                sbox_pair.send([
                    LSBOX_OP_RUN | REPLY_BIT | (CHIP_CANCELLED << 32), ev[1],
                    0, 0, 0, 0, SBOX_CLASS_CANCELLED, 0,
                ])

    h.on_tick = answer_cancel_only
    assert h.run([
        "5 CHIP-DEADLINE !",
        f"{ra} {rl} _DST 256 LSBOX-RUN REPORT REPORT REPORT REPORT",
        "LSBOX-READY? REPORT",
        "_LS-ACTIVE-SLOTS REPORT _LS-RESERVED-BYTES REPORT",
    ]) == [CHIP_CANCELLED, 0, SBOX_CLASS_CANCELLED, 0, -1, 0, 0]

    # 4e) LSBOX-AWAIT unanswered cancel -> resets port, returns CHIP_FAILED, cleans up owner!
    h.on_tick = None
    assert h.run([
        "3 CHIP-DEADLINE !",
        f"{ra} {rl} _DST 256 LSBOX-RUN REPORT REPORT REPORT REPORT",
        "LSBOX-READY? REPORT",
        "0 CHIP-DOWN? REPORT",
        "_SBOX-OWNER 0 CHIP-LENT-BYTES REPORT",
        "_LS-ACTIVE-SLOTS REPORT _LS-RESERVED-BYTES REPORT",
    ]) == [CHIP_FAILED, 0, 0, 0, 0, -1, 0, 0, 0]


# ===========================================================================
# 5. Multi-class coexistence (Class 2 + 3 + 4 + LEND) & CHIP-RESET re-boot
# ===========================================================================

def test_multiclass_coexistence_reset_teardown_and_reboot() -> None:
    h = SandboxChipletHarness()
    h.boot()

    # Bring up Class 2 (SANDBOX), Class 3 (TASK), Class 4 (TILE), and LEND simultaneously!
    sbox_pair, _, _ = h.offer_sandbox(tag=1, qcap=8, mem_bytes=65536)
    r_task = h.ctrl_call(OP_OFFER, 2, arg0=(1 << 32) | TASK_CLASS, arg1=8, out_len=16384)
    assert (r_task[0] >> 32) == CHIP_OK
    r_tile = h.ctrl_call(OP_ASK, 3, arg0=(1 << 32) | TILE_CLASS, arg1=8, out_len=16384)
    assert (r_tile[0] >> 32) == CHIP_OK
    r_lend = h.ctrl_call(OP_LEND, 4, in_addr=0x1000, in_len=0x1000, arg0=(TILE_CLASS << 32) | 3)
    assert (r_lend[0] >> 32) == CHIP_OK

    # Leave an in-flight Class 2 job pending across CHIP-RESET
    req = make_sbxreq(77)
    ra, rl = h.write_req(req)
    assert h.run([
        f"{ra} {rl} 512 LSBOX-SUBMIT THROW DROP",
        "LSBOX-READY? REPORT LTASK-READY? REPORT TILE-SVC-READY? REPORT",
        "_LS-ACTIVE-SLOTS REPORT",
        "0 CHIP-RESET",
        "LSBOX-READY? REPORT LTASK-READY? REPORT TILE-SVC-READY? REPORT",
        "LSBOX-MEM REPORT REPORT",
        "_SBOX-OWNER 0 CHIP-LENT-BYTES REPORT",
        "_TASK-OWNER 0 CHIP-LENT-BYTES REPORT",
        "_TILE-OWNER 0 CHIP-LENT-BYTES REPORT",
        "_LS-ACTIVE-SLOTS REPORT _LS-RESERVED-BYTES REPORT",
    ]) == [
        -1, -1, -1,  # all 3 active before reset
        1,           # 1 in-flight sandbox job
        0, 0, 0,     # all 3 torn down after reset
        0, 0,        # LSBOX-MEM cleared
        0, 0, 0,     # all 3 owners unlent cleanly
        0, 0,        # slots & reserved bytes cleared
    ]

    # Re-boot port 0, re-offer Class 2, and execute a fresh SBXREQ01 -> SBXRES01 run!
    h.boot()
    sbox_pair2, mem2, len2 = h.offer_sandbox(tag=10, qcap=8, mem_bytes=32768)
    assert len2 == 32768 and h.run(["LSBOX-MEM REPORT REPORT"]) == [32768, mem2]

    expected = make_sbxres(SBOX_CLASS_OK, 0, instr_used=19, output_bytes=b"reboot-ok")

    def reply_after_reboot() -> None:
        while True:
            ev = sbox_pair2.recv()
            if ev is None:
                break
            sbox_pair2.write_bytes(ev[4], expected)
            sbox_pair2.send([
                LSBOX_OP_RUN | REPLY_BIT | (CHIP_OK << 32), ev[1],
                0, 0, 0, len(expected), SBOX_CLASS_OK, 0,
            ])

    h.on_tick = reply_after_reboot
    got = h.run([f"{ra} {rl} _DST 1024 LSBOX-RUN REPORT REPORT REPORT REPORT"])
    assert got == [CHIP_OK, 0, SBOX_CLASS_OK, len(expected)]
    assert h.memory.read_bytes(h.dst_addr, len(expected)) == expected
    assert h.run(["_LS-ACTIVE-SLOTS REPORT _LS-RESERVED-BYTES REPORT"]) == [0, 0]
