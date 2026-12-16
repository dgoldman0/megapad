# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""RTC timing-mode tests."""

from unittest.mock import patch

from emulator.accel_wrapper import Megapad64
from asm import assemble
from emulator.devices import (
    CppRTCProxy,
    CppTimerProxy,
    MMIO_BASE,
    RTC,
    RTC_BASE,
    Timer,
)
from emulator.system import MegapadSystem


def _read_u64(device: RTC, offset: int) -> int:
    return sum(device.read8(offset + index) << (8 * index) for index in range(8))


def test_virtual_rtc_advances_from_emulated_cycles():
    rtc = RTC()
    epoch = rtc.epoch_ms

    assert epoch == 0
    assert (
        rtc.year,
        rtc.mon,
        rtc.day,
        rtc.hour,
        rtc.min,
        rtc.sec,
        rtc.dow,
    ) == (1970, 1, 1, 0, 0, 0, 4)

    rtc.tick(3 * RTC.MS_DIVISOR)

    assert _read_u64(rtc, 0x00) == 3
    assert _read_u64(rtc, 0x08) == epoch + 3
    assert rtc.clock_mode == "virtual"


def test_virtual_rtc_default_does_not_sample_python_host_clocks():
    unavailable = AssertionError("virtual RTC sampled a host clock")
    with patch("emulator.devices._time.time", side_effect=unavailable), patch(
        "emulator.devices._time.monotonic",
        side_effect=unavailable,
    ):
        reference = RTC()
        cpu = Megapad64(mem_size=64 * 1024)
        native = CppRTCProxy(cpu._cs)

    assert reference.epoch_ms == native.epoch_ms == 0


def test_explicit_virtual_rtc_epoch_seeds_reference_and_native_calendar():
    epoch_ms = 946_684_800_000  # 2000-01-01T00:00:00Z
    reference = RTC(initial_epoch_ms=epoch_ms)
    cpu = Megapad64(mem_size=64 * 1024)
    native = CppRTCProxy(cpu._cs, initial_epoch_ms=epoch_ms)

    assert native.snapshot() == reference.snapshot()
    assert (
        native.epoch_ms,
        native.year,
        native.mon,
        native.day,
        native.hour,
        native.min,
        native.sec,
        native.dow,
    ) == (epoch_ms, 2000, 1, 1, 0, 0, 0, 6)


def test_realtime_rtc_tracks_host_time_and_pauses_cleanly():
    clock = {"mono": 20.0, "wall": 1_000.0}
    with patch("emulator.devices._time.monotonic", side_effect=lambda: clock["mono"]), \
            patch("emulator.devices._time.time", side_effect=lambda: clock["wall"]):
        rtc = RTC(realtime=True)
        clock["mono"] = 20.250
        rtc.tick(1)

        assert _read_u64(rtc, 0x00) == 250
        assert _read_u64(rtc, 0x08) == 1_000_250
        assert rtc.clock_mode == "realtime"

        rtc.write8(0x18, 0)
        clock["mono"] = 25.0
        rtc.tick(10 * RTC.MS_DIVISOR)
        assert _read_u64(rtc, 0x00) == 250

        rtc.write8(0x18, 1)
        clock["mono"] = 25.100
        rtc.tick(1)
        assert _read_u64(rtc, 0x00) == 350


def test_cpp_realtime_rtc_sync_and_reanchor_paths_remain_callable():
    cpu = Megapad64(mem_size=64 * 1024)
    rtc = CppRTCProxy(cpu._cs, realtime=True)

    assert rtc.clock_mode == "realtime"

    # Each operation enters a different lock-owning path.  In particular,
    # these calls guard against accidentally re-locking the RTC mutex from
    # sync/reanchor helpers.
    rtc.tick(1)
    rtc.read8(0x00)
    rtc.read8(0x08)
    rtc.read8(0x10)
    rtc.write8(0x08, rtc.epoch_ms & 0xFF)
    rtc.write8(0x0F, (rtc.epoch_ms >> 56) & 0xFF)
    rtc.seed_epoch_ms(rtc.epoch_ms)

    rtc.write8(0x18, 0)
    paused = rtc.snapshot()
    rtc.tick(10 * RTC.MS_DIVISOR)
    rtc.read8(0x00)
    rtc.read8(0x08)
    rtc.read8(0x10)
    after_paused_reads = rtc.snapshot()

    assert after_paused_reads[2:13] == paused[2:13]

    rtc.write8(0x18, 1)
    rtc.tick(1)
    rtc.read8(0x00)
    assert rtc.ctrl == 1


def _timer_state(timer):
    return (
        timer.counter,
        timer.compare,
        timer.control,
        timer.status,
        timer.irq_pending,
    )


def test_native_timer_batch_tick_matches_repeated_single_ticks():
    scenarios = (
        (0xFFFF_FFFD, 0, 0x03, 5),
        (0xFFFF_FFFD, 0, 0x07, 5),
        (5, 5, 0x07, 4),
        (2, 3, 0x07, 10),
        (0xFFFF_FFFE, 2, 0x07, 8),
        (0xFFFF_FFFE, 1, 0x03, 4),
        (2, 3, 0x05, 4),
    )

    for counter, compare, control, cycles in scenarios:
        reference = Timer()
        cpu = Megapad64(mem_size=64 * 1024)
        native = CppTimerProxy(cpu._cs)
        for timer in (reference, native):
            timer.counter = counter
            timer.compare = compare
            timer.control = control

        native.tick(cycles)
        for _ in range(cycles):
            reference.tick(1)

        assert _timer_state(native) == _timer_state(reference)


def _rtc_pair():
    reference = RTC()
    cpu = Megapad64(mem_size=64 * 1024)
    native = CppRTCProxy(cpu._cs)
    return reference, native


def _set_state(device):
    device.realtime = False
    device.uptime_ms = 0x0102030405060708
    device.epoch_ms = 0x1112131415161718
    device.sec = 58
    device.min = 59
    device.hour = 23
    device.day = 28
    device.mon = 2
    device.year = 2024
    device.dow = 3
    device.ctrl = 0x03
    device.status = 0
    device.alarm_sec = 59
    device.alarm_min = 59
    device.alarm_hour = 23
    device.irq_pending = False
    device._ms_prescaler = RTC.MS_DIVISOR - 1
    device._sec_prescaler = 999


def _observable_state(device):
    return tuple(getattr(device, name) for name in (
        "uptime_ms", "epoch_ms", "sec", "min", "hour", "day", "mon",
        "year", "dow", "ctrl", "status", "alarm_sec", "alarm_min",
        "alarm_hour", "irq_pending", "_ms_prescaler", "_sec_prescaler",
        "epoch_valid", "_epoch_stage",
    ))


def test_cpp_rtc_matches_reference_tick_alarm_and_w1c():
    reference, native = _rtc_pair()
    for device in (reference, native):
        _set_state(device)
        device.tick(1)

    assert _observable_state(native) == _observable_state(reference)
    assert native.sec == 59
    assert native.status == 0x07
    assert native.irq_pending

    for device in (reference, native):
        device.write8(0x19, 0x07)
    assert _observable_state(native) == _observable_state(reference)
    assert not native.irq_pending


def test_cpp_rtc_matches_reference_latches_writes_and_pause():
    reference, native = _rtc_pair()
    for device in (reference, native):
        _set_state(device)
        device.ctrl = 1

    # Byte zero captures a stable eight-byte snapshot.
    assert reference.read8(0) == native.read8(0)
    reference.uptime_ms = native.uptime_ms = 0xFFEEDDCCBBAA9988
    assert [reference.read8(i) for i in range(1, 8)] == [
        native.read8(i) for i in range(1, 8)
    ]

    epoch = 0x8877665544332211
    for index in range(8):
        value = (epoch >> (8 * index)) & 0xFF
        reference.write8(0x08 + index, value)
        native.write8(0x08 + index, value)

    # The reference emulator preserves a partial millisecond while stopped.
    for device in (reference, native):
        device._ms_prescaler = RTC.MS_DIVISOR // 2
        device.write8(0x18, 0)
        device.tick(RTC.MS_DIVISOR)
        device.write8(0x18, 1)
        device.tick(RTC.MS_DIVISOR // 2)

    assert _observable_state(native) == _observable_state(reference)


def test_epoch_bytes_stage_until_byte_seven_commits():
    reference, native = _rtc_pair()
    value = 0x0123_4567_89AB_CDEF
    for device in (reference, native):
        device.ctrl = 0
        start = device.epoch_ms
        assert not device.epoch_valid
        assert device.read8(0x1D) == 0
        for index in range(7):
            device.write8(0x08 + index, (value >> (8 * index)) & 0xFF)
        assert device.epoch_ms == start
        assert device._epoch_stage == value & ((1 << 56) - 1)
        assert device.read8(0x1D) == 0
        device.write8(0x0F, value >> 56)
        assert device.epoch_ms == value
        assert device.read8(0x1D) == 1
        device.write8(0x1D, 0)          # read-only
        assert device.epoch_valid
    assert _observable_state(native) == _observable_state(reference)


def test_epoch_valid_follows_host_seeding():
    cpu = Megapad64(mem_size=64 * 1024)
    assert not RTC().epoch_valid
    assert not CppRTCProxy(cpu._cs).epoch_valid
    assert RTC(initial_epoch_ms=0).epoch_valid
    assert CppRTCProxy(cpu._cs, initial_epoch_ms=0).epoch_valid
    with patch("emulator.devices._time.time", return_value=1_000.0), patch(
        "emulator.devices._time.monotonic",
        return_value=5.0,
    ):
        assert RTC(realtime=True).epoch_valid
    for device in (RTC(), CppRTCProxy(cpu._cs)):
        device.seed_epoch_ms(1_760_000_000_000)
        assert device.epoch_valid
        assert device.epoch_ms == 1_760_000_000_000
    assert not MegapadSystem(ram_size=64 * 1024).rtc.epoch_valid
    assert MegapadSystem(
        ram_size=64 * 1024,
        rtc_epoch_ms=1_760_000_000_000,
    ).rtc.epoch_valid


def test_full_width_epoch_store_commits_once():
    system = MegapadSystem(ram_size=64 * 1024)
    system.rtc.ctrl = 0
    value = 0x0000_0199_A1B2_C3D4
    code = assemble(f"""
        ldi64 r11, {MMIO_BASE + RTC_BASE + 0x08}
        ldi64 r9, {value}
        str r11, r9
        ldi64 r10, {MMIO_BASE + RTC_BASE + 0x1D}
        ld.b r1, r10
        halt
    """)
    system.load_binary(0, code)
    system.boot()
    system.run_batch(100)

    assert system.rtc.epoch_ms == value
    assert system.rtc.epoch_valid
    assert system.cpu.regs[1] == 1


def test_system_rtc_access_widths_stay_in_native_batch_loop():
    system = MegapadSystem(ram_size=64 * 1024, num_cores=2)
    rtc_addr = MMIO_BASE + RTC_BASE
    code = assemble(f"""
        ldi64 r11, {rtc_addr}
        ldi64 r10, {rtc_addr + 0x10}
        ldi64 r9, 37
        st.b r10, r9
    loop:
        ld.b r1, r11
        ld.h r2, r11
        ld.w r3, r11
        ld.d r4, r11
        lbr loop
    """)
    system.load_binary(0, code)
    system.boot()
    for core in system.cores:
        core.halted = True
        core.idle = False
    secondary = system.cores[1]
    secondary.pc = 0
    secondary.halted = False

    callback_reads = 0
    callback_writes = 0
    original_read = secondary._mmio_read8
    original_write = secondary._mmio_write8

    def counted_read(addr):
        nonlocal callback_reads
        callback_reads += 1
        return original_read(addr)

    def counted_write(addr, value):
        nonlocal callback_writes
        callback_writes += 1
        return original_write(addr, value)

    secondary._mmio_read8 = counted_read
    secondary._mmio_write8 = counted_write
    executed = system.run_batch(10_000)

    assert executed == 10_000
    assert secondary._cs.rtc_enabled()
    assert system.rtc.sec == 37
    assert callback_reads == callback_writes == 0


def test_secondary_core_uses_shared_native_rtc():
    system = MegapadSystem(ram_size=64 * 1024, num_cores=2)
    expected = 0x0102030405060708
    system.rtc.ctrl = 0
    system.rtc.uptime_ms = expected

    assert system.cores[0]._cs.rtc_enabled()
    assert system.cores[1]._cs.rtc_enabled()
    assert system.cores[1]._cs.rtc_read8(RTC_BASE) == (expected & 0xFF)


def test_micro_core_rtc_fallback_reaches_the_shared_native_instance():
    system = MegapadSystem(
        ram_size=64 * 1024,
        num_cores=2,
        num_clusters=1,
    )
    expected = 0xA5
    system.rtc.ctrl = 0
    system.rtc.uptime_ms = expected
    micro = system.clusters[0].cores[0]

    assert micro.mem_read8(MMIO_BASE + RTC_BASE) == expected
    micro.mem_write8(MMIO_BASE + RTC_BASE + 0x10, 37)
    assert system.rtc.sec == 37
