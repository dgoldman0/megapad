# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Explicit live RTC binding without semantic-step or interrupt clocking."""

from __future__ import annotations

from simulator.platform import create_address_space
from simulator.rich_terminal_host import SemanticBatchStop
from simulator.rtc import HostedRTCService, RTC_EPOCH, RTC_UPTIME
from simulator.runtime import MegaForthRuntime
from simulator.session import SimulatorMachineSession


def test_clock_mode_observation_does_not_sample_or_advance_time() -> None:
    rtc = HostedRTCService(2000, initial_uptime_ms=123)
    assert rtc.clock_mode == "manual"
    rtc.read8(RTC_UPTIME)
    rtc.read8(RTC_EPOCH)
    latches = (rtc.uptime_latch, rtc.epoch_latch)
    now_ns = [4_000_000_000]
    samples = []

    def monotonic_ns():
        samples.append(now_ns[0])
        return now_ns[0]

    rtc.bind_monotonic_clock(monotonic_ns)
    assert samples == [4_000_000_000]
    now_ns[0] += 25_000_000
    assert rtc.clock_mode == "host_monotonic"
    assert rtc.clock_mode == "host_monotonic"
    assert samples == [4_000_000_000]
    assert (rtc.uptime_latch, rtc.epoch_latch) == latches
    assert rtc.uptime_ms == 148
    assert samples == [4_000_000_000, 4_025_000_000]


def test_unbound_session_clock_stays_deterministic_across_host_quanta() -> None:
    memory = create_address_space(
        initial_epoch_ms=1_788_890_400_000,
        initial_uptime_ms=123,
    )
    runtime = MegaForthRuntime(memory=memory)
    runtime.evaluate(b": CLOCK-SPIN BEGIN MS@ DROP AGAIN ;")
    before = (runtime.rtc.uptime_ms, runtime.rtc.epoch_ms)

    with SimulatorMachineSession(
        runtime, "CLOCK-SPIN", semantic_quantum_steps=128
    ) as session:
        session.boot()
        for _ in range(3):
            result = session.run_boundary()
            assert result.stop_reason is SemanticBatchStop.YIELDED
            assert result.semantic_steps > 0
            assert result.external_events_applied == 0
        assert (runtime.rtc.uptime_ms, runtime.rtc.epoch_ms) == before


def test_bound_clock_retains_fractional_time_epoch_writes_and_latches() -> None:
    now_ns = [4_000_000_000]
    epoch = 1_788_890_400_000
    rtc = HostedRTCService(epoch, initial_uptime_ms=123)
    rtc.bind_monotonic_clock(lambda: now_ns[0])
    assert (rtc.uptime_ms, rtc.epoch_ms) == (123, epoch)

    rtc.read8(RTC_UPTIME)
    rtc.read8(RTC_EPOCH)
    latches = (rtc.uptime_latch, rtc.epoch_latch)
    now_ns[0] += 400_000
    assert rtc.uptime_ms == 123
    now_ns[0] += 600_000
    assert (rtc.uptime_ms, rtc.epoch_ms) == (124, epoch + 1)
    assert (rtc.uptime_latch, rtc.epoch_latch) == latches
    assert rtc.read8(RTC_EPOCH + 1) == (epoch >> 8) & 0xFF

    # Time elapsed while no guest ran still belongs to the live clock.  Staged
    # guest bytes change nothing; the byte-7 commit replaces the whole epoch
    # after that elapsed time settles, and the clock counts on from it.
    now_ns[0] += 125_000_000
    written_epoch = 1_800_000_000_042
    for index in range(7):
        rtc.write8(RTC_EPOCH + index, (written_epoch >> (8 * index)) & 0xFF)
    assert (rtc.uptime_ms, rtc.epoch_ms) == (249, epoch + 126)
    rtc.write8(RTC_EPOCH + 7, written_epoch >> 56)
    assert (rtc.uptime_ms, rtc.epoch_ms) == (249, written_epoch)
    now_ns[0] += 50_000_000
    assert (rtc.uptime_ms, rtc.epoch_ms) == (299, written_epoch + 50)
    assert (rtc.uptime_latch, rtc.epoch_latch) == latches
    rtc.read8(RTC_UPTIME)
    assert rtc.uptime_latch == 299
    assert rtc.epoch_latch == epoch
    rtc.read8(RTC_EPOCH)
    assert rtc.epoch_latch == written_epoch + 50


def test_source_clock_deadline_advances_only_with_elapsed_host_time() -> None:
    now_ns = [7_000_000_000]
    memory = create_address_space(initial_epoch_ms=1_788_890_400_000)
    memory.mmio.rtc.bind_monotonic_clock(lambda: now_ns[0])
    runtime = MegaForthRuntime(memory=memory)
    runtime.evaluate(
        b"VARIABLE CLOCK-READY "
        b": CLOCK-WAIT MS@ 50 + BEGIN DUP MS@ > WHILE REPEAT "
        b"DROP 1 CLOCK-READY ! ;"
    )
    ready = runtime.find("CLOCK-READY")
    assert ready is not None

    with SimulatorMachineSession(
        runtime, "CLOCK-WAIT", semantic_quantum_steps=128
    ) as session:
        session.boot()
        for _ in range(3):
            result = session.run_boundary()
            assert result.stop_reason is SemanticBatchStop.YIELDED
            assert result.semantic_steps > 0
            assert result.external_events_applied == 0
        assert runtime.memory.read64(ready.body_address) == 0
        now_ns[0] += 49_000_000
        assert session.run_boundary().stop_reason is SemanticBatchStop.YIELDED
        assert runtime.memory.read64(ready.body_address) == 0
        now_ns[0] += 1_000_000
        result = session.run_boundary()
        assert result.stop_reason is SemanticBatchStop.COMPLETED
        assert result.external_events_applied == 0
        assert runtime.memory.read64(ready.body_address) == 1
        assert runtime.rtc.uptime_ms == 50
        assert runtime.rtc.epoch_ms == 1_788_890_400_050
