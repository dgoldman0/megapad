# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""The native capture reader: sample clocks across graph interruptions,
invalid records, a reset device, and receiving while a guest call holds
Python's interpreter lock. A test sends the capture client's records itself,
so no PipeWire graph is needed."""

import socket
import struct
import subprocess
import sys
import threading
import time

import pytest

from host_audio.pipewire import PipeWireCapture
from simulator.memory import MMIO_BASE
from simulator.platform import create_address_space
from simulator.runtime import MegaForthRuntime

# The client's record header: graph clock, channels, rate, frames, first
# frame, ready time, next time, xrun count, frames dropped, send time.
HEADER = struct.Struct("<4I6Q")
DEST = 0x8000


def record(first, frames=4, *, graph=7, rate=48000, xrun=0, dropped=0, sent=0, channels=1):
    return HEADER.pack(graph, channels, rate, frames, first, 1000 + first, 0, xrun, dropped,
                       sent) + bytes(2 * frames * channels)


def connected(device, **bounds):
    ours, theirs = socket.socketpair(socket.AF_UNIX, socket.SOCK_SEQPACKET)
    options = dict(channels=1, max_block_frames=4, queue_frames=64) | bounds
    reader = device.capture(ours.fileno(), **options)
    ours.close()
    return reader, theirs


def until(condition, seconds=5):
    deadline = time.monotonic() + seconds
    while not condition():
        assert time.monotonic() < deadline, "the reader did not get there"
        time.sleep(0.002)


def take(memory, device):
    """Take the oldest block through the guest's window; the result code."""
    base = MMIO_BASE + device.OFFSET
    for at, value in ((8, DEST), (16, 1 << 20)):
        for i, b in enumerate(value.to_bytes(8, "little")):
            memory.write8(base + at + i, b)
    memory.write8(base, device.TAKE)
    return memory.read8(base + 2)


def test_known_gap_and_unlocated_capture_loss():
    memory = create_address_space()
    device = memory.mmio.audio_input
    reader, client = connected(device)
    for first, xrun in ((100, 0), (108, 2), (112, 4)):
        client.send(record(first, xrun=xrun))
    until(lambda: reader.blocks == 3)
    # The second record leaves a located gap of four frames; the third
    # reports an xrun with continuous indices, so it starts a new clock.
    assert (reader.restarts, reader.graph_xrun, reader.clock, reader.error) == (1, 4, 2, None)
    taken = []
    while take(memory, device) == device.OK:
        taken.append((device.last.clock, device.last.first))
    assert taken == [(1, 0), (1, 8), (2, 0)] and device.lost == 4
    reader.stop()
    assert not reader.running and reader.error is None and not device.attached
    client.close()


def test_a_reset_device_continues_on_a_new_clock():
    memory = create_address_space()
    device = memory.mmio.audio_input
    reader, client = connected(device)
    client.send(record(0))
    until(lambda: reader.blocks == 1)
    device.reset()
    client.send(record(4))
    until(lambda: reader.blocks == 2)
    assert (reader.clock, reader.restarts) == (2, 1)
    assert take(memory, device) == device.OK and (device.last.clock, device.last.first) == (2, 0)
    reader.stop()
    client.close()


@pytest.mark.parametrize("payload, kind, message", [
    (record(0, frames=5), ValueError, "truncated capture record"),
    (b"\x07" * 40, ValueError, "truncated capture record"),
    (record(0, frames=2, channels=2), ValueError, "invalid capture descriptor"),
    (record(0, rate=0), ValueError, "invalid capture descriptor"),
    (HEADER.pack(7, 1, 48000, 4, 0, 0, 0, 0, 0, 0) + bytes(6), ValueError,
     "invalid capture descriptor"),
])
def test_an_invalid_record_ends_the_reader_with_its_error(payload, kind, message):
    device = create_address_space().mmio.audio_input
    reader, client = connected(device)
    client.send(payload)
    until(lambda: not reader.running)
    assert isinstance(reader.error, kind) and message in str(reader.error)
    assert not device.attached
    reader.stop()
    assert isinstance(reader.error, kind)
    client.close()


def test_a_closed_client_ends_the_reader_and_a_stop_is_clean():
    device = create_address_space().mmio.audio_input
    reader, client = connected(device)
    assert not reader.wait_started(0.01)
    client.close()
    until(lambda: not reader.running)
    assert isinstance(reader.error, OSError) and "closed" in str(reader.error)
    stopped, other = connected(device)
    stopped.stop()
    stopped.stop()
    assert not stopped.running and stopped.error is None and not stopped.wait_started(0)
    other.close()


def test_timed_blocks_carry_their_transport_times():
    memory = create_address_space()
    device = memory.mmio.audio_input
    reader, client = connected(device, timing=True)
    sent = time.monotonic_ns()
    client.send(record(0, sent=sent))
    assert reader.wait_started(5)
    assert take(memory, device) == device.OK
    block = device.last
    assert block.sent_ns == sent and sent <= block.received_ns <= time.monotonic_ns()
    assert block.ready_ns == 1000
    reader.stop()
    client.close()


SENDER = r"""
import socket, struct, sys, time
fd, count, frames = map(int, sys.argv[1:4])
client = socket.socket(fileno=fd)
header = struct.Struct("<4I6Q")
sys.stdin.read(1)
for index in range(count):
    now = time.monotonic_ns()
    client.send(header.pack(7, 1, 48000, frames, index * frames, now, now, 0, 0, now)
                + bytes(2 * frames))
    time.sleep(0.02)
"""


def test_the_reader_receives_while_a_guest_call_holds_the_interpreter():
    memory = create_address_space()
    device = memory.mmio.audio_input
    runtime = MegaForthRuntime(execution_backend="native", memory=memory)
    runtime.evaluate(b": SPIN 0 DO LOOP ;", source_name="spin")
    # Size the guest call to about a second of this host's time, five times
    # the sender's 180 ms.
    began = time.monotonic()
    runtime.evaluate(b"1000000 SPIN", source_name="spin", step_budget=1_000_010)
    loops = min(200_000_000, max(1_000_000, int(1_000_000 / (time.monotonic() - began))))
    reader, client = connected(device, max_block_frames=480, queue_frames=48000, timing=True)
    sender = subprocess.Popen([sys.executable, "-c", SENDER, str(client.fileno()), "10", "480"],
                              pass_fds=(client.fileno(),), stdin=subprocess.PIPE)
    client.close()
    # A Python thread shows whether the interpreter lock stays with the call.
    ticks, stopping = [], threading.Event()

    def tick():
        while not stopping.is_set():
            ticks.append(time.monotonic_ns())
            time.sleep(0.001)

    ticker = threading.Thread(target=tick)
    ticker.start()
    switch = sys.getswitchinterval()
    sys.setswitchinterval(60)
    try:
        sender.stdin.write(b"g")
        sender.stdin.flush()
        start = time.monotonic_ns()
        runtime.evaluate(b"%d SPIN" % loops, source_name="spin", step_budget=loops + 10)
        end = time.monotonic_ns()
    finally:
        sys.setswitchinterval(switch)
        stopping.set()
        ticker.join()
    assert sender.wait(5) == 0
    assert not [t for t in ticks if start < t < end], "a Python thread ran during the call"
    until(lambda: reader.blocks == 10)
    received = []
    while take(memory, device) == device.OK:
        block = device.last
        assert block.sent_ns <= block.received_ns
        received.append(block.received_ns)
    assert len(received) == 10 and device.lost == 0
    assert all(start < t < end for t in received), "the reader waited for the call to end"
    reader.stop()


HELPER = """#!{python}
import socket, struct, sys, time
fd, channels, frames = int(sys.argv[2]), int(sys.argv[3]), int(sys.argv[4])
client = socket.socket(fileno=fd)
header = struct.Struct("<4I6Q")
for index in range(3):
    now = time.monotonic_ns() if sys.argv[5:] == ["--timing"] else 0
    client.send(header.pack(9, channels, 8000, frames, 10 + index * frames, now, now, 0, 5, now)
                + bytes(2 * frames * channels))
time.sleep(60)
"""


def test_a_session_starts_its_client_and_ends_cleanly(tmp_path):
    helper = tmp_path / "capture-client"
    helper.write_text(HELPER.format(python=sys.executable))
    helper.chmod(0o755)
    device = create_address_space().mmio.audio_input
    capture = PipeWireCapture(device, name="probe", channels=2, max_block_frames=4,
                              queue_frames=64, helper=helper, timing=True)
    with capture:
        assert capture.wait_started(5)
        until(lambda: capture.blocks == 3)
        assert (capture.clock, capture.restarts, capture.graph_xrun,
                capture.transport_dropped, capture.error) == (1, 0, 0, 5, None)
    assert capture.process.returncode is not None and capture.error is None
    assert not device.attached and device.queued_frames == 12
    with pytest.raises(RuntimeError):
        capture.__enter__()
