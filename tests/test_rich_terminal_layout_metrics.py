# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Negotiated numeric LAYOUT_QUERY / LAYOUT_METRICS contract (RET_LAYOUT_METRICS)."""

from __future__ import annotations

import re
import struct

import pytest

from rich_terminal.appearance import FLOWING_APPEARANCE, REFERENCE_APPEARANCE
from rich_terminal.apt1 import Frame, encode_frame
from rich_terminal.retained_model import RetainedFeature, RetainedPolicy
from rich_terminal.retained_wire import (
    DEFAULT_LAYOUT_METRICS,
    LayoutMetrics,
    LayoutMetricsAnswer,
    LayoutQuery,
    RetainedMessageType,
    RetainedWireError,
    RetainedWireErrorCode,
    decode_layout_metrics,
    decode_layout_query,
    encode_layout_metrics,
    encode_layout_query,
)
from tests.test_rich_terminal_forth import (
    MODULE_PATH,
    RUN_BATCH_STEPS,
    SOURCE_LOAD_MAX_STEPS,
    _source_lines,
)
from tests.test_rich_terminal_chrome import _policy as _chrome_policy
from tests.test_rich_terminal_server import _open_retained_core
from tests.test_system import (
    KDOS_TEST_EXT_MEM_MIB,
    _KDOSTestBase,
    _next_line_chunk,
    capture_uart,
    make_system,
)


CONSOLE_METRICS = LayoutMetrics(
    min_control_rows=2,
    list_row_height=2,
    pane_inset_left=3,
    pane_inset_top=0,
    pane_inset_right=0,
    pane_inset_bottom=1,
    pane_gap_cols=3,
    pane_gap_rows=2,
)


def _policy(features: RetainedFeature = RetainedFeature.CORE | RetainedFeature.LAYOUT_METRICS):
    return _chrome_policy(
        features=features,
        max_retained_transaction_bytes=512,
        client_to_terminal_max_payload=256,
        base_max_transaction_bytes=512,
    )


def test_layout_metrics_defaults_and_codec_round_trip():
    assert DEFAULT_LAYOUT_METRICS.as_tuple() == (1, 1, 0, 0, 0, 0, 1, 1)
    assert REFERENCE_APPEARANCE.layout_metrics.as_tuple() == (2, 1, 0, 0, 0, 0, 1, 1)
    assert FLOWING_APPEARANCE.layout_metrics.as_tuple() == (2, 2, 0, 0, 0, 0, 1, 1)

    qraw = encode_layout_query(LayoutQuery(42))
    assert qraw == struct.pack("<Q", 42)
    assert decode_layout_query(qraw) == LayoutQuery(42)

    answer = LayoutMetricsAnswer(42, 7, CONSOLE_METRICS)
    araw = encode_layout_metrics(answer)
    assert len(araw) == 32
    assert araw == struct.pack("<QIHHHHHHHHI", 42, 7, 2, 2, 3, 0, 0, 1, 3, 2, 0)
    assert decode_layout_metrics(araw) == answer


@pytest.mark.parametrize(
    "raw,code",
    [
        (struct.pack("<Q", 0), RetainedWireErrorCode.SCALAR),
        (b"\x01\x02\x03", RetainedWireErrorCode.PAYLOAD),
    ],
)
def test_layout_query_rejects_noncanonical_payloads(raw, code):
    with pytest.raises(RetainedWireError) as err:
        decode_layout_query(raw)
    assert err.value.code is code


@pytest.mark.parametrize(
    "raw,code",
    [
        (b"\x00" * 31, RetainedWireErrorCode.PAYLOAD),
        (struct.pack("<QIHHHHHHHHI", 0, 1, 1, 1, 0, 0, 0, 0, 1, 1, 0), RetainedWireErrorCode.SCALAR),
        (struct.pack("<QIHHHHHHHHI", 1, 1, 0, 1, 0, 0, 0, 0, 1, 1, 0), RetainedWireErrorCode.SCALAR),
        (struct.pack("<QIHHHHHHHHI", 1, 1, 9, 1, 0, 0, 0, 0, 1, 1, 0), RetainedWireErrorCode.SCALAR),
        (struct.pack("<QIHHHHHHHHI", 1, 1, 1, 0, 0, 0, 0, 0, 1, 1, 0), RetainedWireErrorCode.SCALAR),
        (struct.pack("<QIHHHHHHHHI", 1, 1, 1, 1, 17, 0, 0, 0, 1, 1, 0), RetainedWireErrorCode.SCALAR),
        (struct.pack("<QIHHHHHHHHI", 1, 1, 1, 1, 0, 0, 0, 0, 1, 1, 1), RetainedWireErrorCode.RESERVED),
    ],
)
def test_layout_metrics_rejects_noncanonical_payloads(raw, code):
    with pytest.raises(RetainedWireError) as err:
        decode_layout_metrics(raw)
    assert err.value.code is code


def test_server_answers_layout_query_with_configured_metrics():
    core, encoder, decoder = _open_retained_core(retained_policy=_policy())
    core.set_layout_metrics(CONSOLE_METRICS)

    sent = core.feed_machine(
        encoder.encode(RetainedMessageType.LAYOUT_QUERY, encode_layout_query(LayoutQuery(99)))
    )
    frames = [frame for out in sent.outbound for frame in decoder.feed(out.payload)]
    replies = [f for f in frames if f.message_type == RetainedMessageType.LAYOUT_METRICS]
    assert len(replies) == 1
    answer = decode_layout_metrics(replies[0].payload)
    assert answer.query_id == 99
    assert answer.metrics == CONSOLE_METRICS


def test_server_skips_optional_layout_query_without_feature():
    core, encoder, decoder = _open_retained_core(
        retained_policy=_policy(features=RetainedFeature.CORE)
    )
    sent = core.feed_machine(
        encoder.encode(RetainedMessageType.LAYOUT_QUERY, encode_layout_query(LayoutQuery(5)))
    )
    frames = [frame for out in sent.outbound for frame in decoder.feed(out.payload)]
    assert not any(f.message_type == RetainedMessageType.LAYOUT_METRICS for f in frames)


def test_multi_row_status_field_and_taskbar_gated_by_layout_metrics():
    from rich_terminal.retained_scene import (
        ControlDefinition, ControlKind, ControlState, ObjectBounds, ObjectDefinition,
        SceneModelError, StatusFieldBody,
    )
    from tests.test_rich_terminal_pane_model import OWNER, begin, domain, regions

    for allow in (False, True):
        features = (
            RetainedFeature.CORE
            | RetainedFeature.STATUS_FIELDS
            | RetainedFeature.CONTROLS
            | RetainedFeature.TASKBARS
        )
        if allow:
            features |= RetainedFeature.LAYOUT_METRICS
        clock, _, scene = domain(selected_policy=_chrome_policy(
            features=features,
            max_objects=8,
            total_utf8_bytes=256,
            max_retained_transaction_bytes=4096,
            client_to_terminal_max_payload=1024,
            base_max_transaction_bytes=4096,
        ))
        begin(clock, scene)
        scene.define_region(regions()[0])
        sf = ObjectDefinition(
            owner=OWNER, object_id=1, region_id=1, parent_object_id=0,
            bounds=ObjectBounds(0, 0, 20, 2), z_order=0, visible=True,
            body=StatusFieldBody("Mode", "Console", 6),
        )
        visible = ControlState.VISIBLE | ControlState.ENABLED
        bar = ControlDefinition(
            OWNER, 10, ControlKind.TASKBAR, visible, 0, 1, 0, 0,
            ObjectBounds(0, 10, 30, 2), "", "",
        )
        task = ControlDefinition(
            OWNER, 11, ControlKind.TASK, visible | ControlState.SELECTED, 0, 1, 10, 0,
            ObjectBounds(0, 0, 12, 2), "Pad", "1",
        )
        if allow:
            scene.define_object(sf)
            scene.define_control(bar)
            scene.define_control(task)
        else:
            with pytest.raises(SceneModelError, match="LAYOUT_METRICS"):
                scene.define_object(sf)
            clock2, _, scene2 = domain(selected_policy=_chrome_policy(
                features=features,
                max_objects=8,
                total_utf8_bytes=256,
                max_retained_transaction_bytes=4096,
                client_to_terminal_max_payload=1024,
                base_max_transaction_bytes=4096,
            ))
            begin(clock2, scene2)
            scene2.define_region(regions()[0])
            with pytest.raises(SceneModelError, match="LAYOUT_METRICS"):
                scene2.define_control(bar)


class TestLayoutMetricsForth(_KDOSTestBase):
    def test_pt_layout_query_and_dispatch_round_trip(self) -> None:
        memory, ext_memory, cpu_state = self._snapshot_data()
        system = make_system(ram_kib=1024, ext_mem_mib=KDOS_TEST_EXT_MEM_MIB)
        uart = capture_uart(system)
        system.cpu.mem[: len(memory)] = memory
        system._ext_mem[: len(ext_memory)] = ext_memory
        self._restore_cpu_state(system.cpu, cpu_state)
        system.uart._tx_ring_base = system.cpu.regs[19]

        expected_query = encode_frame(
            Frame(
                RetainedMessageType.LAYOUT_QUERY,
                0x4142434445464748,
                0,
                9,
                encode_layout_query(LayoutQuery(77)),
            ),
            max_payload=128,
        )
        reply_payload = encode_layout_metrics(LayoutMetricsAnswer(77, 3, CONSOLE_METRICS))
        reply_words = " ".join(f"{b} LM-RX+" for b in reply_payload)

        lines = ["ENTER-USERLAND", *_source_lines(MODULE_PATH)]
        lines += [
            "CREATE LM-RX 8192 ALLOT", "CREATE LM-TX 8192 ALLOT",
            "CREATE LM-EVENT PT-EVENT-SIZE ALLOT",
            "CREATE LM-STORAGE PT-SESSION-SIZE 7 + ALLOT",
            ": LM-S LM-STORAGE 7 + -8 AND ;",
            "CREATE LM-IN 64 ALLOT  VARIABLE LM-IN-N",
            ": LM-RX+ ( b -- ) LM-IN LM-IN-N @ + C! 1 LM-IN-N +! ;",
            ": LM-FEAT! LM-S _PT.S.RET-CAPS 8 + _PT-U64! ;",
            "CREATE LM-ST 24 8 * ALLOT  VARIABLE LM-I",
            ": LM-ST! LM-ST LM-I @ 8 * + ! 1 LM-I +! ;",
            ": LM-RUN 0 LM-IN-N ! 0 LM-I !",
            "  LM-RX 8192 LM-TX 8192 LM-EVENT PT-EVENT-SIZE LM-S PT-INIT LM-ST!",
            "  PT-ST-ACTIVE LM-S _PT.S.STATE !",
            "  0 LM-S _PT.S.SNAPSHOT? !",
            "  128 LM-S _PT.S.PEER-MAX-PAY !",
            "  4096 LM-S _PT.S.PEER-MAX-TX !",
            "  8192 LM-S _PT.S.PEER-GRANT !",
            "  8192 LM-S _PT.S.PEER-INITIAL !",
            "  0x4142434445464748 LM-S _PT.S.SESSION-ID !",
            "  9 LM-S _PT.S.EPOCH !",
            "  -1 LM-S _PT.S.RET-ENABLED? !",
            "  _PT-RD-AVAILABLE LM-S _PT.S.RET-STATE !",
            "  30 EMIT TX-FLUSH",
            "  0x1 LM-FEAT!",
            "  LM-S PT-RET-LAYOUT-METRICS? LM-ST!",
            "  77 LM-S PT-LAYOUT-QUERY LM-ST!",
            "  0x80001 LM-FEAT!",
            "  LM-S PT-RET-LAYOUT-METRICS? LM-ST!",
            "  0 LM-S PT-LAYOUT-QUERY LM-ST!",
            "  77 LM-S PT-LAYOUT-QUERY LM-ST!",
            "  LM-S PT-LAYOUT-STATE@ LM-ST!",
            "  78 LM-S PT-LAYOUT-QUERY LM-ST!",
            "  31 EMIT TX-FLUSH",
            f"  {reply_words}",
            "  LM-IN _PT-RX-P ! 32 _PT-RX-LEN ! 72 _PT-RX-TOTAL !",
            "  _PT-M-LAYOUT-METRICS _PT-RX-TYPE ! 0 _PT-RX-SEQNO !",
            "  LM-S _PT-DISPATCH-LAYOUT-METRICS LM-ST!",
            "  LM-S PT-LAYOUT-STATE@ LM-ST!",
            "  LM-S PT-LAYOUT-ANSWER@ LM-ST! DUP 12 + W@ LM-ST! DUP 14 + W@ LM-ST!",
            "  DUP 16 + W@ LM-ST! DUP 22 + W@ LM-ST! DUP 24 + W@ LM-ST! 26 + W@ LM-ST!",
            '  ." [LM" LM-I @ 0 ?DO 32 EMIT LM-ST I 8 * + @ . LOOP ." ]" CR TX-FLUSH ;',
            "LM-RUN BYE",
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
        tail = raw[end + 1 :].decode("utf-8", errors="replace")
        match = re.search(r"\[LM\s+([0-9\s-]+)\]", tail)
        assert match, tail
        values = [int(tok) for tok in match.group(1).split()]
        # PT-INIT(0), has?(0), unsup(4), has?(-1), bad-id(3), ok(0), pending(1),
        # would-block(1), dispatch-ok(0), answered(2), len(32),
        # min_ctrl(2), list_row(2), inset_l(3), inset_b(1), gap_c(3), gap_r(2)
        assert values == [0, 0, 4, -1, 3, 0, 1, 1, 0, 2, 32, 2, 2, 3, 1, 3, 2], tail
        assert raw[start:end] == expected_query


def test_shared_session_display_layout_metrics_rpc_and_reset():
    from rich_terminal.appearance import CONSOLE_LAYOUT_METRICS
    from shared_session import SessionServer

    recorded = []

    class FakeMachine:
        def select_display_layout_metrics(self, metrics):
            recorded.append(metrics)

        def revoke_physical_display(self):
            recorded.append("revoked")
            return True

    server = SessionServer.__new__(SessionServer)
    import threading
    server._display_lock = threading.RLock()
    server._stopping = threading.Event()
    server._display_holder = None
    server._display_delivered = None
    server._display_ack = None
    server.machine = FakeMachine()

    params = {
        "min_control_rows": CONSOLE_LAYOUT_METRICS.min_control_rows,
        "list_row_height": CONSOLE_LAYOUT_METRICS.list_row_height,
        "pane_inset_left": CONSOLE_LAYOUT_METRICS.pane_inset_left,
        "pane_inset_top": CONSOLE_LAYOUT_METRICS.pane_inset_top,
        "pane_inset_right": CONSOLE_LAYOUT_METRICS.pane_inset_right,
        "pane_inset_bottom": CONSOLE_LAYOUT_METRICS.pane_inset_bottom,
        "pane_gap_cols": CONSOLE_LAYOUT_METRICS.pane_gap_cols,
        "pane_gap_rows": CONSOLE_LAYOUT_METRICS.pane_gap_rows,
    }
    # Without holding the display, selection is rejected.
    assert server._display_layout_metrics_for_connection(params, 1) == {
        "status": "stale_display",
        "selected": False,
    }
    assert recorded == []

    # Claim display as connection 1, then report metrics.
    assert server._claim_display(1) == {"status": "claimed", "claimed": True}
    assert server._display_layout_metrics_for_connection(params, 1) == {
        "status": "selected",
        "selected": True,
    }
    assert recorded == [CONSOLE_LAYOUT_METRICS]

    # Connection 2 cannot overwrite the holder's metrics.
    assert server._display_layout_metrics_for_connection(params, 2) == {
        "status": "stale_display",
        "selected": False,
    }
    assert recorded == [CONSOLE_LAYOUT_METRICS]

    # Invalid wire values fail validation before touching state.
    with pytest.raises(ValueError):
        server._display_layout_metrics_for_connection({**params, "min_control_rows": 0}, 1)

    # Releasing the display revokes and resets via machine.
    assert server._release_display_holder(1) is True
    assert recorded == [CONSOLE_LAYOUT_METRICS, "revoked"]
