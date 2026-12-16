# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Real machine-code Forth SCROLLBAR and DIVIDER writers and discovery byte oracles."""

from __future__ import annotations

import re
import struct

from rich_terminal.apt1 import Frame, encode_frame
from rich_terminal.retained_wire import (
    DIVIDER_BODY_TAG,
    RetainedMessageType,
    SCROLLBAR_BODY_TAG,
)
from tests.test_rich_terminal_forth import (
    MODULE_PATH,
    RUN_BATCH_STEPS,
    SOURCE_LOAD_MAX_STEPS,
    _source_lines,
)
from tests.test_system import (
    KDOS_TEST_EXT_MEM_MIB,
    _KDOSTestBase,
    _next_line_chunk,
    capture_uart,
    make_system,
)


class TestChromeForth(_KDOSTestBase):
    def test_scrollbar_and_divider_writers_emit_exact_wire_bytes(self) -> None:
        memory, ext_memory, cpu_state = self._snapshot_data()
        system = make_system(ram_kib=1024, ext_mem_mib=KDOS_TEST_EXT_MEM_MIB)
        uart = capture_uart(system)
        system.cpu.mem[: len(memory)] = memory
        system._ext_mem[: len(ext_memory)] = ext_memory
        self._restore_cpu_state(system.cpu, cpu_state)
        system.uart._tx_ring_base = system.cpu.regs[19]

        sb_prefix = struct.pack(
            "<QQQHHiQQiiII",
            0x0102030405060708, 0x1112131415161718, 0x2122232425262728,
            12, 1, -3, 0x6162636465666768, 0, 19, 1, 1, 18,
        )
        dv_prefix = struct.pack(
            "<QQQHHiQQiiII",
            0x0102030405060708, 0x1112131415161718, 0x2122232425262729,
            13, 1, 2, 0x6162636465666768, 0, 10, 1, 1, 18,
        )
        reg_ground = struct.pack(
            "<QQQiiIIIIIIiI",
            0x0102030405060708, 0x1112131415161718, 1,
            0, 0, 40, 20, 0, 0, 0, 0, -4, 0x09,
        )
        frames = (
            (RetainedMessageType.OBJECT_DEFINE, sb_prefix + struct.pack("<IHHIIII", SCROLLBAR_BODY_TAG, 1, 0x02, 80, 15, 18, 0)),
            (RetainedMessageType.OBJECT_REPLACE, sb_prefix + struct.pack("<IHHIIII", SCROLLBAR_BODY_TAG, 1, 0x01, 10, 0, 18, 0)),
            (RetainedMessageType.OBJECT_DEFINE, dv_prefix + struct.pack("<IHHQ", DIVIDER_BODY_TAG, 1, 0x00, 0)),
            (RetainedMessageType.OBJECT_REPLACE, dv_prefix + struct.pack("<IHHQ", DIVIDER_BODY_TAG, 1, 0x03, 0)),
            (RetainedMessageType.REGION_DEFINE, reg_ground),
        )
        expected = b"".join(
            encode_frame(Frame(msg, 0x4142434445464748, seq, 9, payload), max_payload=128)
            for seq, (msg, payload) in enumerate(frames)
        )

        lines = ["ENTER-USERLAND", *_source_lines(MODULE_PATH)]
        lines += [
            "CREATE CH-RX 8192 ALLOT", "CREATE CH-TX 8192 ALLOT",
            "CREATE CH-EVENT PT-EVENT-SIZE ALLOT",
            "CREATE CH-STORAGE PT-SESSION-SIZE 7 + ALLOT",
            ": CH-S CH-STORAGE 7 + -8 AND ;",
            "CREATE CH-STATUSES 32 8 * ALLOT",
            "VARIABLE CH-I",
            ": CH-ST! CH-STATUSES CH-I @ 8 * + ! 1 CH-I +! ;",
            ": CH-FEAT! CH-S _PT.S.RET-CAPS 8 + _PT-U64! ;",
            ": CH-INIT 0 CH-I !",
            "  CH-RX 8192 CH-TX 8192 CH-EVENT PT-EVENT-SIZE CH-S PT-INIT CH-ST!",
            "  PT-ST-ACTIVE CH-S _PT.S.STATE !",
            "  128 CH-S _PT.S.PEER-MAX-PAY !",
            "  4096 CH-S _PT.S.PEER-MAX-TX !",
            "  8192 CH-S _PT.S.PEER-GRANT !",
            "  8192 CH-S _PT.S.PEER-INITIAL !",
            "  0x4142434445464748 CH-S _PT.S.SESSION-ID !",
            "  9 CH-S _PT.S.EPOCH !",
            "  -1 CH-S _PT.S.RET-ENABLED? !",
            "  _PT-RD-AVAILABLE CH-S _PT.S.RET-STATE !",
            "  0x40001 CH-FEAT!",
            "  -1 CH-S _PT.S.TX-OPEN? !",
            "  _PT-TX-PRESENT CH-S _PT.S.TX-KIND !",
            "  PT-CELL-NONE CH-S _PT.S.TX-CELL-MODE !",
            "  PT-RET-DELTA CH-S _PT.S.TX-RET-MODE !",
            f"  {len(frames)} CH-S _PT.S.TX-RET-OPS !",
            f"  {len(expected)} CH-S _PT.S.TX-RET-BYTES ! ;",
            ": CH-SB-BASE 0x0102030405060708 0x1112131415161718",
            "  0x2122232425262728 0x6162636465666768 0 19 1 1 18 -3 PT-OBJECT-VISIBLE ;",
            ": CH-DV-BASE 0x0102030405060708 0x1112131415161718",
            "  0x2122232425262729 0x6162636465666768 0 10 1 1 18 2 PT-OBJECT-VISIBLE ;",
            ": CH-RUN CH-INIT 30 EMIT TX-FLUSH",
            # Feature absent -> PT-S-UNSUPPORTED (5)
            "  1 CH-FEAT! CH-SB-BASE 0 80 0 18 CH-S PT-SCROLLBAR-DEFINE CH-ST!",
            "  CH-DV-BASE 0 CH-S PT-DIVIDER-DEFINE CH-ST!",
            "  0x0102030405060708 0x1112131415161718 1 0 0 40 20 0 0 0 0 -4 1 PT-REGION-F-GROUND OR CH-S PT-REGION-DEFINE CH-ST!",
            "  0x40001 CH-FEAT!",
            # Invalid args -> PT-S-INVALID (3)
            "  CH-SB-BASE 4 80 0 18 CH-S PT-SCROLLBAR-DEFINE CH-ST!",
            "  CH-SB-BASE 0 80 63 18 CH-S PT-SCROLLBAR-DEFINE CH-ST!",
            "  CH-SB-BASE 0 80 0 0 CH-S PT-SCROLLBAR-DEFINE CH-ST!",
            "  CH-SB-BASE 0 10 1 18 CH-S PT-SCROLLBAR-DEFINE CH-ST!",
            "  CH-DV-BASE 4 CH-S PT-DIVIDER-DEFINE CH-ST!",
            "  0x0102030405060708 0x1112131415161718 1 0 0 40 20 0 0 0 0 -4 0x11 CH-S PT-REGION-DEFINE CH-ST!",
            # Five valid frames -> PT-S-OK (0)
            "  CH-SB-BASE PT-SCROLLBAR-FOCUSED 80 15 18 CH-S PT-SCROLLBAR-DEFINE CH-ST!",
            "  CH-SB-BASE PT-SCROLLBAR-HORIZONTAL 10 0 18 CH-S PT-SCROLLBAR-REPLACE CH-ST!",
            "  CH-DV-BASE 0 CH-S PT-DIVIDER-DEFINE CH-ST!",
            "  CH-DV-BASE PT-DIVIDER-HORIZONTAL PT-DIVIDER-EMPHASIZED OR CH-S PT-DIVIDER-REPLACE CH-ST!",
            "  0x0102030405060708 0x1112131415161718 1 0 0 40 20 0 0 0 0 -4 1 PT-REGION-F-GROUND OR CH-S PT-REGION-DEFINE CH-ST!",
            "  31 EMIT TX-FLUSH",
            '  ." [CH" CH-I @ 0 ?DO 32 EMIT CH-STATUSES I 8 * + @ . LOOP ." ]" CR TX-FLUSH ;',
            "CH-RUN BYE",
        ]

        program = ("\n".join(lines) + "\n").encode()
        position = steps = 0
        while steps < SOURCE_LOAD_MAX_STEPS:
            if system.cpu.halted:
                break
            if system.cpu.idle and not system.uart.has_rx_data:
                if position >= len(program):
                    break
                chunk = _next_line_chunk(program, position)
                system.uart.inject_input(chunk)
                position += len(chunk)
                continue
            executed = system.run_batch(min(RUN_BATCH_STEPS, SOURCE_LOAD_MAX_STEPS - steps))
            steps += max(executed, 1)

        raw = bytes(uart)
        assert position == len(program)
        assert system.cpu.halted
        start = raw.index(b"\x1e") + 1
        end = raw.index(b"\x1f", start)
        wire = raw[start:end]
        assert wire == expected
        tail = raw[end + 1 :].decode("utf-8", errors="replace")
        match = re.search(r"\[CH\s+([0-9\s-]+)\]", tail)
        assert match, tail
        statuses = [int(tok) for tok in match.group(1).split()]
        # PT-INIT(0), 2 unsupported(4), 1 invalid(3, region without CHROME), 6 invalid(3), 5 valid(0)
        assert statuses == [0, 4, 4, 3, 3, 3, 3, 3, 3, 3, 0, 0, 0, 0, 0]
