# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Executable contract tests for the Megapad storage controller."""

from __future__ import annotations

import os
import subprocess
import sys

import pytest

from asm import assemble
from emulator.devices import (
    MMIO_BASE,
    SECTOR_SIZE,
    STORAGE_BASE,
    STORAGE_CAPS,
    STORAGE_CAP_COMPLETION,
    STORAGE_CAP_FLUSH,
    STORAGE_CAP_GEN_GUARD,
    STORAGE_CAP_MEDIA_GEN,
    STORAGE_CAP_PRECISE_RESULT,
    STORAGE_CAP_READ,
    STORAGE_CAP_WRITE,
    STORAGE_CMD_FLUSH,
    STORAGE_CMD_READ,
    STORAGE_CMD_RESET,
    STORAGE_CMD_STATUS,
    STORAGE_CMD_WRITE,
    STORAGE_RESULT_ADDRESS_OVERFLOW,
    STORAGE_RESULT_DMA_FAILURE,
    STORAGE_RESULT_DMA_INVALID,
    STORAGE_RESULT_FLUSH_FAILURE,
    STORAGE_RESULT_INVALID_COUNT,
    STORAGE_RESULT_LBA_RANGE,
    STORAGE_RESULT_MEDIA_FAILURE,
    STORAGE_RESULT_MEDIA_REMOVED,
    STORAGE_RESULT_NO_MEDIA,
    STORAGE_RESULT_OK,
    STORAGE_RESULT_PARTIAL,
    STORAGE_RESULT_RESET_ABORTED,
    STORAGE_RESULT_TIMEOUT,
    STORAGE_RESULT_UNSUPPORTED,
    STORAGE_RESULT_WRITE_PROTECTED,
    STORAGE_STATUS_BUSY,
    STORAGE_STATUS_ERROR,
    STORAGE_STATUS_MEDIA_CHANGED,
    STORAGE_STATUS_PRESENT,
    STORAGE_STATUS_REJECTED,
    STORAGE_STATUS_RESULT_VALID,
    STORAGE_STATUS_WRITE_PROTECTED,
    Storage,
)
from shared.storage import STORAGE_UNIT_TABLE
from emulator.system import (
    EXT_MEM_BASE,
    HBW_BASE,
    HBW_SIZE,
    MMIO_START,
    VRAM_BASE,
    MegapadSystem,
)


def _write_le(device: Storage, offset: int, value: int, size: int) -> None:
    for index in range(size):
        device.write8(offset + index, (value >> (8 * index)) & 0xFF)


def _read_le(device: Storage, offset: int, size: int) -> int:
    return sum(device.read8(offset + index) << (8 * index)
               for index in range(size))


def _attached_device(tmp_path, *, sectors=4, fill=0):
    path = tmp_path / "storage.img"
    path.write_bytes(bytes([fill]) * sectors * SECTOR_SIZE)
    memory = bytearray(8 * SECTOR_SIZE)
    device = Storage(str(path))
    device._mem_read = lambda address: memory[address]
    device._mem_write = lambda address, value: memory.__setitem__(address, value)
    device._mem_span_valid = lambda address, count: (
        0 <= address <= len(memory)
        and 0 < count <= len(memory) - address
    )
    return device, memory, path


def _program(device: Storage, *, sector=0, dma=0, count=1) -> None:
    _write_le(device, 0x02, sector, 4)
    _write_le(device, 0x06, dma, 8)
    device.write8(0x0E, count)


def _guarded_command(device: Storage, command: int, generation: int) -> None:
    _write_le(device, 0x20, generation, 4)
    device.write8(0x24, command)


def test_extended_register_map_is_little_endian_and_capability_complete(tmp_path):
    device, _memory, _path = _attached_device(tmp_path)

    assert device.size == 0x25
    assert _read_le(device, 0x11, 4) == 4
    assert _read_le(device, 0x1A, 4) == 1
    assert device.read8(0x1E) == STORAGE_CAPS
    assert STORAGE_CAPS == (
        STORAGE_CAP_READ
        | STORAGE_CAP_WRITE
        | STORAGE_CAP_FLUSH
        | STORAGE_CAP_PRECISE_RESULT
        | STORAGE_CAP_COMPLETION
        | STORAGE_CAP_MEDIA_GEN
        | STORAGE_CAP_GEN_GUARD
    )

    _write_le(device, 0x20, 0x7856_3412, 4)
    assert _read_le(device, 0x20, 4) == 0x7856_3412
    assert device.read8(0x24) == 0

    device.completion = 0x7856_3412
    assert bytes(device.read8(offset) for offset in range(0x16, 0x1A)) == (
        b"\x12\x34\x56\x78"
    )
    assert device.read8(0x01) == (
        STORAGE_STATUS_PRESENT | STORAGE_STATUS_MEDIA_CHANGED
    )


def test_legacy_setup_data_and_dma_push_registers_retain_their_meanings(
    tmp_path,
):
    device, _memory, _path = _attached_device(tmp_path)
    _write_le(device, 0x02, 0x1234_5678, 4)
    _write_le(device, 0x06, 0x8877_6655_4433_2211, 8)
    device.write8(0x0E, 0)
    device.write8(0x0F, 0xA5)
    device.write8(0x0F, 0x5A)

    assert _read_le(device, 0x02, 4) == 0x1234_5678
    assert _read_le(device, 0x06, 8) == 0x8877_6655_4433_2211
    assert device.read8(0x0E) == 0
    assert device.read8(0x0F) == 0xA5
    assert device.read8(0x0F) == 0x5A

    device.dma_addr = 0
    device._dma_push_ctr = 0
    for value in (0x08, 0x07, 0x06, 0x05, 0x04, 0x03, 0x02, 0x01):
        device.write8(0x10, value)
    assert device.dma_addr == 0x0102_0304_0506_0708


def test_media_generation_advances_once_per_successful_rebind(tmp_path):
    first = tmp_path / "first.img"
    second = tmp_path / "second.img"
    first.write_bytes(b"\x11" * SECTOR_SIZE)
    second.write_bytes(b"\x22" * SECTOR_SIZE)
    device = Storage(str(first))

    assert device.media_generation == 1
    device.load_image(str(first))
    assert device.media_generation == 2
    device.swap_image(str(second), save_current=False)
    assert device.media_generation == 3
    device.detach_image(save=False)
    assert device.media_generation == 4
    assert device.read8(0x01) & STORAGE_STATUS_MEDIA_CHANGED


def test_idle_media_change_preserves_setup_and_terminal_publication(tmp_path):
    first = tmp_path / "first.img"
    second = tmp_path / "second.img"
    first.write_bytes(b"\x11" * (2 * SECTOR_SIZE))
    second.write_bytes(b"\x22" * (3 * SECTOR_SIZE))
    device = Storage(str(first))
    device._mem_read = lambda _address: 0
    device._mem_write = lambda _address, _value: None
    device._mem_span_valid = lambda _address, _count: True

    device.write8(0x00, 0x7E)
    terminal = (device.result, device.completion, device.transferred)
    _program(device, sector=1, dma=0, count=1)
    device.write8(0x10, 0x34)
    _write_le(device, 0x20, 0x1234_5678, 4)

    device.swap_image(str(second), save_current=False)
    device.write8(0x10, 0x12)

    assert _read_le(device, 0x02, 4) == 1
    assert _read_le(device, 0x06, 8) == 0x1234
    assert device.read8(0x0E) == 1
    assert _read_le(device, 0x20, 4) == 0x1234_5678
    assert (device.result, device.completion, device.transferred) == terminal
    assert device.read8(0x01) & (
        STORAGE_STATUS_ERROR
        | STORAGE_STATUS_RESULT_VALID
        | STORAGE_STATUS_MEDIA_CHANGED
        | STORAGE_STATUS_PRESENT
    ) == (
        STORAGE_STATUS_ERROR
        | STORAGE_STATUS_RESULT_VALID
        | STORAGE_STATUS_MEDIA_CHANGED
        | STORAGE_STATUS_PRESENT
    )


def test_status_w1c_clears_only_sticky_bits(tmp_path):
    device, _memory, _path = _attached_device(tmp_path)
    device.rejected = True
    device.error = True
    device.result_valid = True
    device.write_protected = True

    device.write8(0x01, STORAGE_STATUS_REJECTED | STORAGE_STATUS_MEDIA_CHANGED)

    status = device.read8(0x01)
    assert not status & STORAGE_STATUS_REJECTED
    assert not status & STORAGE_STATUS_MEDIA_CHANGED
    assert status & STORAGE_STATUS_ERROR
    assert status & STORAGE_STATUS_RESULT_VALID
    assert status & STORAGE_STATUS_WRITE_PROTECTED
    assert status & STORAGE_STATUS_PRESENT


def test_successful_write_and_read_publish_one_completion_each(tmp_path):
    device, memory, _path = _attached_device(tmp_path, sectors=4)
    first = bytes((index * 3) & 0xFF for index in range(2 * SECTOR_SIZE))
    memory[32:32 + len(first)] = first
    _program(device, sector=1, dma=32, count=2)

    device.write8(0x00, STORAGE_CMD_WRITE)

    assert device.result == STORAGE_RESULT_OK
    assert device.completion == 1
    assert device.transferred == 2
    assert device.read8(0x01) & STORAGE_STATUS_RESULT_VALID
    assert not device.read8(0x01) & (STORAGE_STATUS_BUSY | STORAGE_STATUS_ERROR)
    assert bytes(device._image_data[SECTOR_SIZE:3 * SECTOR_SIZE]) == first

    memory[2048:2048 + len(first)] = b"\x00" * len(first)
    _program(device, sector=1, dma=2048, count=2)
    device.write8(0x00, STORAGE_CMD_READ)

    assert device.result == STORAGE_RESULT_OK
    assert device.completion == 2
    assert device.transferred == 2
    assert memory[2048:2048 + len(first)] == first


def test_system_guest_guarded_storage_uses_bounded_span_path(tmp_path):
    path = tmp_path / "canonical-span.img"
    nbytes = 2 * SECTOR_SIZE
    disk_payload = bytes((index * 11 + 3) & 0xFF for index in range(nbytes))
    path.write_bytes(disk_payload + b"\x00" * nbytes)
    system = MegapadSystem(
        ram_size=4096,
        storage_image=str(path),
        num_cores=1,
        num_clusters=0,
        hbw_size=0,
        ext_mem_size=0,
        vram_size=0,
        worker_count=1,
    )
    system.load_binary(0, assemble("st.b r1, r2\nhalt"))
    system.boot(entry=0)
    device = system.storage
    generation = device.media_generation
    dma_addr = 256
    first_token = device._dma_next_token

    def reject_byte_fsm():
        pytest.fail("canonical synchronous storage used the byte DMA FSM")

    device._drain_dma_immediate = reject_byte_fsm
    _program(device, sector=0, dma=dma_addr, count=2)
    _write_le(device, 0x20, generation, 4)
    system.cpu.regs[1] = MMIO_BASE + STORAGE_BASE + 0x24
    system.cpu.regs[2] = STORAGE_CMD_READ
    read_command = system.run_batch_stats(1)

    assert read_command.instructions_executed == 1
    assert system._shared_mem[dma_addr:dma_addr + nbytes] == disk_payload
    assert device.data_port_buf == disk_payload
    assert device.data_port_pos == 0
    assert device.result == STORAGE_RESULT_OK
    assert device.transferred == 2
    assert device.completion == 1
    assert device._dma_next_token == first_token + nbytes
    assert not device.busy
    assert device._dma_phase is None
    assert device._dma_pending is None

    memory_payload = bytes(
        (index * 13 + 5) & 0xFF for index in range(nbytes)
    )
    system._shared_mem[dma_addr:dma_addr + nbytes] = memory_payload
    _program(device, sector=2, dma=dma_addr, count=2)
    _write_le(device, 0x20, generation, 4)
    system.cpu.pc = 0
    system.cpu.regs[2] = STORAGE_CMD_WRITE
    write_command = system.run_batch_stats(1)

    assert write_command.instructions_executed == 1
    assert device._image_data[nbytes:2 * nbytes] == memory_payload
    assert device.data_port_buf == disk_payload
    assert device.data_port_pos == 0
    assert device.result == STORAGE_RESULT_OK
    assert device.transferred == 2
    assert device.completion == 2
    assert device._dma_next_token == first_token + 2 * nbytes
    assert not device.busy
    assert device._dma_phase is None
    assert device._dma_pending is None


def test_guarded_commands_succeed_only_for_the_bound_generation(tmp_path):
    device, memory, path = _attached_device(tmp_path, sectors=4)
    generation = device.media_generation
    payload = bytes((index * 7) & 0xFF for index in range(SECTOR_SIZE))
    memory[:SECTOR_SIZE] = payload
    _program(device, sector=1, dma=0, count=1)

    _guarded_command(device, STORAGE_CMD_WRITE, generation)

    assert device.result == STORAGE_RESULT_OK
    assert device.transferred == 1
    assert bytes(device._image_data[SECTOR_SIZE:2 * SECTOR_SIZE]) == payload

    memory[SECTOR_SIZE:2 * SECTOR_SIZE] = b"\x00" * SECTOR_SIZE
    _program(device, sector=1, dma=SECTOR_SIZE, count=1)
    _guarded_command(device, STORAGE_CMD_READ, generation)

    assert device.result == STORAGE_RESULT_OK
    assert device.transferred == 1
    assert memory[SECTOR_SIZE:2 * SECTOR_SIZE] == payload

    _guarded_command(device, STORAGE_CMD_FLUSH, generation)
    assert device.result == STORAGE_RESULT_OK
    assert device.transferred == 0
    assert path.read_bytes()[SECTOR_SIZE:2 * SECTOR_SIZE] == payload


@pytest.mark.parametrize(
    "command",
    (STORAGE_CMD_READ, STORAGE_CMD_WRITE, STORAGE_CMD_FLUSH),
)
def test_stale_guarded_command_has_no_dma_media_or_flush_effect(
    tmp_path, command
):
    device, memory, _old_path = _attached_device(
        tmp_path, sectors=2, fill=0x31
    )
    memory[:] = b"\xA7" * len(memory)
    original_memory = bytes(memory)
    dma_reads = []
    dma_writes = []
    device._mem_read = (
        lambda address: dma_reads.append(address) or memory[address]
    )
    device._mem_write = (
        lambda address, value: dma_writes.append((address, value))
        or memory.__setitem__(address, value)
    )
    flush_calls = []
    original_save = device.save_image

    def record_flush():
        flush_calls.append(True)
        original_save()

    device.save_image = record_flush
    _program(device, sector=0, dma=0, count=1)
    captured_generation = device.media_generation
    _write_le(device, 0x20, captured_generation, 4)

    replacement_path = tmp_path / "replacement.img"
    replacement_path.write_bytes(b"\x42" * (2 * SECTOR_SIZE))
    device.swap_image(str(replacement_path), save_current=False)
    original_media = bytes(device._image_data)
    original_file = replacement_path.read_bytes()

    device.write8(0x24, command)

    assert device.result == STORAGE_RESULT_MEDIA_REMOVED
    assert device.transferred == 0
    assert device.completion == 1
    assert not device.busy
    assert bytes(memory) == original_memory
    assert dma_reads == []
    assert dma_writes == []
    assert bytes(device._image_data) == original_media
    assert replacement_path.read_bytes() == original_file
    assert flush_calls == []


def test_status_noop_idle_reset_and_unsupported_completion(tmp_path):
    device, _memory, _path = _attached_device(tmp_path)
    device.completion = 0xFFFF_FFFF

    before = (device.read8(0x01), device.result, device.completion)
    device.write8(0x00, STORAGE_CMD_STATUS)
    assert (device.read8(0x01), device.result, device.completion) == before

    device.write8(0x00, 0x7E)
    assert device.result == STORAGE_RESULT_UNSUPPORTED
    assert device.completion == 0
    assert device.read8(0x01) & (
        STORAGE_STATUS_ERROR | STORAGE_STATUS_RESULT_VALID
    ) == (STORAGE_STATUS_ERROR | STORAGE_STATUS_RESULT_VALID)

    device.write8(0x00, STORAGE_CMD_RESET)
    assert device.completion == 0
    assert device.result == STORAGE_RESULT_OK
    assert not device.read8(0x01) & (
        STORAGE_STATUS_ERROR | STORAGE_STATUS_RESULT_VALID
    )


def test_zero_count_is_not_coerced_and_fails_before_dma(tmp_path):
    device, _memory, _path = _attached_device(tmp_path)
    reads = []
    original = bytes(device._image_data)
    device._mem_read = lambda address: reads.append(address) or 0
    _program(device, count=0)

    assert device.read8(0x0E) == 0
    device.write8(0x00, STORAGE_CMD_WRITE)

    assert device.result == STORAGE_RESULT_INVALID_COUNT
    assert device.completion == 1
    assert device.transferred == 0
    assert reads == []
    assert bytes(device._image_data) == original


@pytest.mark.parametrize(
    ("mutate", "expected"),
    (
        (lambda d: setattr(d, "sector_num", d.total_sectors),
         STORAGE_RESULT_LBA_RANGE),
        (lambda d: setattr(d, "dma_addr", (1 << 64) - SECTOR_SIZE + 1),
         STORAGE_RESULT_ADDRESS_OVERFLOW),
        (lambda d: setattr(d, "_mem_span_valid", lambda address, count: False),
         STORAGE_RESULT_DMA_INVALID),
        (lambda d: setattr(d, "write_protected", True),
         STORAGE_RESULT_WRITE_PROTECTED),
    ),
)
def test_preflight_failures_do_not_read_memory_or_mutate_media(
    tmp_path, mutate, expected
):
    device, _memory, _path = _attached_device(tmp_path)
    reads = []
    original = bytes(device._image_data)
    device._mem_read = lambda address: reads.append(address) or 0xA5
    _program(device)
    mutate(device)

    device.write8(0x00, STORAGE_CMD_WRITE)

    assert device.result == expected
    assert device.completion == 1
    assert device.transferred == 0
    assert reads == []
    assert bytes(device._image_data) == original


def test_no_media_is_distinct_from_invalid_geometry():
    device = Storage()
    device.sec_count = 0

    device.write8(0x00, STORAGE_CMD_READ)

    assert device.result == STORAGE_RESULT_NO_MEDIA
    assert device.completion == 1
    assert device.read8(0x01) == (
        STORAGE_STATUS_ERROR | STORAGE_STATUS_RESULT_VALID
    )


def test_stalled_command_owns_immutable_snapshot_and_rejects_busy_writes(tmp_path):
    device, memory, _path = _attached_device(tmp_path, fill=0x5A)
    device.write8(0x01, STORAGE_STATUS_MEDIA_CHANGED)
    _program(device, sector=1, dma=64, count=1)
    _write_le(device, 0x20, 0x1234_5678, 4)
    device.inject_fault("start", command=STORAGE_CMD_READ, action="stall")

    device.write8(0x00, STORAGE_CMD_READ)
    snapshot = device.active_request
    assert snapshot == (STORAGE_CMD_READ, 1, 64, 1, device.media_generation)
    assert device.stalled
    assert device.read8(0x01) == (STORAGE_STATUS_PRESENT | STORAGE_STATUS_BUSY)

    for offset in range(0x02, 0x11):
        device.write8(offset, 0xA5)
    for offset in range(0x20, 0x24):
        device.write8(offset, 0x5A)
    device.write8(0x24, STORAGE_CMD_WRITE)
    device.write8(0x00, STORAGE_CMD_WRITE)

    assert device.active_request == snapshot
    assert device.completion == 0
    assert device.read8(0x01) & STORAGE_STATUS_REJECTED
    assert device.read8(0x02) == 1
    assert device.read8(0x06) == 64
    assert device.read8(0x0E) == 1
    assert _read_le(device, 0x20, 4) == 0x1234_5678

    # STATUS W1C remains meaningful during a command.  Writes to the read-only
    # result block are harmless and do not create a fresh rejection.
    device.write8(0x01, STORAGE_STATUS_REJECTED)
    assert not device.read8(0x01) & STORAGE_STATUS_REJECTED
    for offset in range(0x11, 0x20):
        device.write8(offset, 0x5A)
    assert not device.read8(0x01) & STORAGE_STATUS_REJECTED
    device.write8(0x02, 0xEE)
    assert device.read8(0x01) & STORAGE_STATUS_REJECTED

    assert device.release_stall()
    assert memory[64:64 + SECTOR_SIZE] == b"\x5A" * SECTOR_SIZE
    assert device.completion == 1
    assert device.result == STORAGE_RESULT_OK
    assert device.transferred == 1
    assert device.read8(0x01) & STORAGE_STATUS_REJECTED

    device.write8(0x01, STORAGE_STATUS_REJECTED)
    assert not device.read8(0x01) & STORAGE_STATUS_REJECTED


def test_reset_aborts_stalled_command_once_without_side_effects(tmp_path):
    device, memory, _path = _attached_device(tmp_path)
    memory[:SECTOR_SIZE] = b"\xC3" * SECTOR_SIZE
    original = bytes(device._image_data)
    _program(device)
    _write_le(device, 0x20, 0xCAFE_BABE, 4)
    device.inject_fault("accept", command=STORAGE_CMD_WRITE, action="stall")
    device.write8(0x00, STORAGE_CMD_WRITE)

    device.write8(0x00, STORAGE_CMD_RESET)

    assert not device.busy
    assert not device.stalled
    assert device.active_request is None
    assert device.completion == 1
    assert device.result == STORAGE_RESULT_RESET_ABORTED
    assert device.transferred == 0
    assert bytes(device._image_data) == original
    assert device.expected_media_generation == 0
    assert not device.release_stall()


def test_detach_aborts_active_request_and_cannot_redirect_to_new_media(tmp_path):
    old_path = tmp_path / "old.img"
    new_path = tmp_path / "new.img"
    old_path.write_bytes(b"\x11" * SECTOR_SIZE)
    new_path.write_bytes(b"\x22" * SECTOR_SIZE)
    memory = bytearray(b"\xCC" * SECTOR_SIZE)
    device = Storage(str(old_path))
    device._mem_read = lambda address: memory[address]
    device._mem_write = lambda address, value: memory.__setitem__(address, value)
    device._mem_span_valid = lambda address, count: address == 0 and count == 512
    _program(device)
    initial_generation = device.media_generation
    device.inject_fault("start", command=STORAGE_CMD_READ, action="stall")
    device.write8(0x00, STORAGE_CMD_READ)

    device.detach_image(save=False)

    assert device.completion == 1
    assert device.result == STORAGE_RESULT_MEDIA_REMOVED
    assert device.media_generation == initial_generation + 1
    assert not device.read8(0x01) & STORAGE_STATUS_PRESENT
    assert memory == b"\xCC" * SECTOR_SIZE

    device.load_image(str(new_path))
    assert device.media_generation == initial_generation + 2
    assert memory == b"\xCC" * SECTOR_SIZE
    assert not device.release_stall()


def test_read_dma_fault_reports_exact_completed_sector_and_prefix(tmp_path):
    device, memory, _path = _attached_device(tmp_path, sectors=2)
    first = bytes(index & 0xFF for index in range(SECTOR_SIZE))
    second = bytes((index + 17) & 0xFF for index in range(SECTOR_SIZE))
    device._image_data[:] = first + second
    memory[:2 * SECTOR_SIZE] = b"\xCC" * (2 * SECTOR_SIZE)
    _program(device, count=2)
    device.inject_fault(
        "dma",
        STORAGE_RESULT_DMA_FAILURE,
        command=STORAGE_CMD_READ,
        sector_index=1,
        byte_index=10,
    )

    device.write8(0x00, STORAGE_CMD_READ)

    assert device.result == (STORAGE_RESULT_PARTIAL | STORAGE_RESULT_DMA_FAILURE)
    assert device.completion == 1
    assert device.transferred == 1
    assert memory[:SECTOR_SIZE] == first
    assert memory[SECTOR_SIZE:SECTOR_SIZE + 10] == second[:10]
    assert memory[SECTOR_SIZE + 10:2 * SECTOR_SIZE] == (
        b"\xCC" * (SECTOR_SIZE - 10)
    )


def test_read_callback_reentry_preserves_may_have_applied_result(tmp_path):
    device, memory, _path = _attached_device(
        tmp_path,
        sectors=1,
        fill=0xA6,
    )
    _program(device)

    def write_then_reset(address, value):
        memory[address] = value
        device.write8(0x00, STORAGE_CMD_RESET)

    device._mem_write = write_then_reset
    device.write8(0x00, STORAGE_CMD_READ)

    assert memory[0] == 0xA6
    assert device.result == (
        STORAGE_RESULT_PARTIAL | STORAGE_RESULT_RESET_ABORTED
    )
    assert device.completion == 1
    assert device.transferred == 0


@pytest.mark.parametrize("invalid_byte", (-1, 0x100, 1.5))
def test_write_rejects_invalid_dma_callback_bytes(tmp_path, invalid_byte):
    device, _memory, _path = _attached_device(
        tmp_path,
        sectors=1,
        fill=0x39,
    )
    original = bytes(device._image_data)
    device._mem_read = lambda _address: invalid_byte
    _program(device)

    device.write8(0x00, STORAGE_CMD_WRITE)

    assert device.result == STORAGE_RESULT_DMA_FAILURE
    assert device.completion == 1
    assert device.transferred == 0
    assert bytes(device._image_data) == original


def test_write_media_fault_reports_exact_completed_sector_and_prefix(tmp_path):
    device, memory, _path = _attached_device(tmp_path, sectors=2)
    first = b"\xA1" * SECTOR_SIZE
    second = b"\xB2" * SECTOR_SIZE
    memory[:2 * SECTOR_SIZE] = first + second
    _program(device, count=2)
    device.inject_fault(
        "media",
        STORAGE_RESULT_MEDIA_FAILURE,
        command=STORAGE_CMD_WRITE,
        sector_index=1,
        byte_index=10,
    )

    device.write8(0x00, STORAGE_CMD_WRITE)

    assert device.result == (
        STORAGE_RESULT_PARTIAL | STORAGE_RESULT_MEDIA_FAILURE
    )
    assert device.completion == 1
    assert device.transferred == 1
    assert device._image_data[:SECTOR_SIZE] == first
    assert device._image_data[SECTOR_SIZE:SECTOR_SIZE + 10] == second[:10]
    assert device._image_data[SECTOR_SIZE + 10:] == (
        b"\x00" * (SECTOR_SIZE - 10)
    )


def test_write_completion_fault_preserves_applied_count_and_uncertainty(tmp_path):
    device, memory, _path = _attached_device(tmp_path)
    memory[:SECTOR_SIZE] = b"\xD4" * SECTOR_SIZE
    _program(device)
    device.inject_fault(
        "write_complete",
        STORAGE_RESULT_MEDIA_FAILURE,
        command=STORAGE_CMD_WRITE,
    )

    device.write8(0x00, STORAGE_CMD_WRITE)

    assert device._image_data[:SECTOR_SIZE] == b"\xD4" * SECTOR_SIZE
    assert device.result == (
        STORAGE_RESULT_PARTIAL | STORAGE_RESULT_MEDIA_FAILURE
    )
    assert device.transferred == 1
    assert device.completion == 1


def test_start_timeout_is_clean_and_one_shot(tmp_path):
    device, memory, _path = _attached_device(tmp_path, fill=0x44)
    memory[:] = b"\x99" * len(memory)
    _program(device)
    device.inject_fault(
        "start", STORAGE_RESULT_TIMEOUT, command=STORAGE_CMD_READ
    )

    device.write8(0x00, STORAGE_CMD_READ)
    assert device.result == STORAGE_RESULT_TIMEOUT
    assert device.transferred == 0
    assert memory == b"\x99" * len(memory)

    device.write8(0x00, STORAGE_CMD_READ)
    assert device.result == STORAGE_RESULT_OK
    assert device.completion == 2
    assert memory[:SECTOR_SIZE] == b"\x44" * SECTOR_SIZE


def test_flush_is_the_explicit_durability_boundary(tmp_path, monkeypatch):
    device, memory, path = _attached_device(tmp_path)
    memory[:SECTOR_SIZE] = b"\xE5" * SECTOR_SIZE
    _program(device)
    device.write8(0x00, STORAGE_CMD_WRITE)

    assert path.read_bytes()[:SECTOR_SIZE] == b"\x00" * SECTOR_SIZE
    calls = []
    monkeypatch.setattr("shared.storage.os.fsync", lambda fd: calls.append(fd))

    device.write8(0x00, STORAGE_CMD_FLUSH)

    assert device.result == STORAGE_RESULT_OK
    assert device.completion == 2
    assert device.transferred == 0
    assert path.read_bytes()[:SECTOR_SIZE] == b"\xE5" * SECTOR_SIZE
    assert len(calls) == 1


def test_flush_faults_are_visible_and_host_oserror_is_contained(
    tmp_path, monkeypatch
):
    device, memory, path = _attached_device(tmp_path)
    memory[:SECTOR_SIZE] = b"\xF6" * SECTOR_SIZE
    _program(device)
    device.write8(0x00, STORAGE_CMD_WRITE)
    durable_before = path.read_bytes()

    device.inject_fault(
        "flush", STORAGE_RESULT_FLUSH_FAILURE, command=STORAGE_CMD_FLUSH
    )
    device.write8(0x00, STORAGE_CMD_FLUSH)
    assert device.result == STORAGE_RESULT_FLUSH_FAILURE
    assert path.read_bytes() == durable_before

    def fail_fsync(_fd):
        raise OSError("host unavailable")

    monkeypatch.setattr("shared.storage.os.fsync", fail_fsync)
    device.write8(0x00, STORAGE_CMD_FLUSH)
    assert device.result == (
        STORAGE_RESULT_PARTIAL | STORAGE_RESULT_FLUSH_FAILURE
    )
    assert device.completion == 3

    with pytest.raises(OSError, match="host unavailable"):
        device.save_image()


def test_guest_flush_survives_process_exit_without_session_close(tmp_path):
    path = tmp_path / "cold.img"
    path.write_bytes(b"\x00" * SECTOR_SIZE)
    writer = r"""
import os
import sys
from emulator.devices import Storage, STORAGE_CMD_FLUSH, STORAGE_CMD_WRITE

path = sys.argv[1]
memory = bytearray(b'Z' * 512)
device = Storage(path)
device._mem_read = lambda address: memory[address]
device._mem_write = lambda address, value: memory.__setitem__(address, value)
device._mem_span_valid = lambda address, count: address == 0 and count == 512
device.sector_num = 0
device.dma_addr = 0
device.sec_count = 1
device.write8(0, STORAGE_CMD_WRITE)
assert device.result == 0
device.write8(0, STORAGE_CMD_FLUSH)
assert device.result == 0
os._exit(0)
"""
    reader = r"""
import pathlib
import sys
sys.stdout.buffer.write(pathlib.Path(sys.argv[1]).read_bytes()[:512])
"""

    subprocess.run([sys.executable, "-c", writer, str(path)], check=True)
    cold = subprocess.run(
        [sys.executable, "-c", reader, str(path)],
        check=True,
        stdout=subprocess.PIPE,
    )

    assert cold.stdout == b"Z" * SECTOR_SIZE


def test_system_storage_dma_uses_real_physical_window_boundaries(tmp_path):
    path = tmp_path / "boot.img"
    path.write_bytes(b"\x7B" * SECTOR_SIZE)
    system = MegapadSystem(
        ram_size=4096,
        storage_image=str(path),
        hbw_size=4096,
        ext_mem_size=4096,
        vram_size=4096,
    )
    device = system.storage
    valid = (
        0,
        system.ram_size - SECTOR_SIZE,
        EXT_MEM_BASE,
        EXT_MEM_BASE + 4096 - SECTOR_SIZE,
        VRAM_BASE,
        VRAM_BASE + 4096 - SECTOR_SIZE,
        HBW_BASE,
        HBW_BASE + 4096 - SECTOR_SIZE,
    )
    invalid = (
        system.ram_size - SECTOR_SIZE + 1,
        EXT_MEM_BASE + 4096 - SECTOR_SIZE + 1,
        VRAM_BASE + 4096 - SECTOR_SIZE + 1,
        HBW_BASE + 4096 - SECTOR_SIZE + 1,
        MMIO_START,
    )

    for address in valid:
        _program(device, dma=address)
        device.write8(0x00, STORAGE_CMD_READ)
        assert device.result == STORAGE_RESULT_OK

    for address in invalid:
        _program(device, dma=address)
        device.write8(0x00, STORAGE_CMD_READ)
        assert device.result == STORAGE_RESULT_DMA_INVALID

    _program(device, dma=(1 << 64) - SECTOR_SIZE)
    device.write8(0x00, STORAGE_CMD_READ)
    assert device.result == STORAGE_RESULT_DMA_INVALID

    _program(device, dma=(1 << 64) - SECTOR_SIZE + 1)
    device.write8(0x00, STORAGE_CMD_READ)
    assert device.result == STORAGE_RESULT_ADDRESS_OVERFLOW


def test_configured_hbw_dma_does_not_alias_bank_zero(tmp_path):
    """Validation and routing use the same configured HBW boundary."""
    path = tmp_path / "expanded-hbw.img"
    path.write_bytes(b"\x7B" * SECTOR_SIZE)
    system = MegapadSystem(
        ram_size=4096,
        storage_image=str(path),
        hbw_size=HBW_SIZE + SECTOR_SIZE,
        ext_mem_size=0,
        vram_size=0,
    )
    device = system.storage
    extra_hbw_sector = HBW_BASE + HBW_SIZE
    system._shared_mem[:SECTOR_SIZE] = b"\xA5" * SECTOR_SIZE

    _program(device, dma=extra_hbw_sector)
    device.write8(0x00, STORAGE_CMD_READ)

    assert device.result == STORAGE_RESULT_OK
    assert system._hbw_mem[HBW_SIZE:HBW_SIZE + SECTOR_SIZE] == (
        b"\x7B" * SECTOR_SIZE
    )
    assert system._shared_mem[:SECTOR_SIZE] == b"\xA5" * SECTOR_SIZE

    system._hbw_mem[HBW_SIZE:HBW_SIZE + SECTOR_SIZE] = (
        b"\xC4" * SECTOR_SIZE
    )
    _program(device, dma=extra_hbw_sector)
    device.write8(0x00, STORAGE_CMD_WRITE)

    assert device.result == STORAGE_RESULT_OK
    assert device._image_data[:SECTOR_SIZE] == b"\xC4" * SECTOR_SIZE
    assert system._shared_mem[:SECTOR_SIZE] == b"\xA5" * SECTOR_SIZE


def test_system_cold_boot_resets_controller_but_preserves_media_identity(tmp_path):
    path = tmp_path / "boot.img"
    path.write_bytes(b"\x33" * SECTOR_SIZE)
    system = MegapadSystem(ram_size=4096, storage_image=str(path))
    device = system.storage
    generation = device.media_generation
    _program(device)
    device.inject_fault("start", command=STORAGE_CMD_READ, action="stall")
    device.write8(0x00, STORAGE_CMD_READ)
    assert device.busy

    system.boot()

    assert device.media_generation == generation
    assert device.read8(0x01) == STORAGE_STATUS_PRESENT
    assert device.completion == 0
    assert device.result == STORAGE_RESULT_OK
    assert device.active_request is None
    assert not device.stalled


def test_flush_writes_only_the_sectors_the_guest_changed(tmp_path):
    device, memory, path = _attached_device(tmp_path)
    memory[:SECTOR_SIZE] = b"\xE7" * SECTOR_SIZE
    _program(device, sector=1)
    device.write8(0x00, STORAGE_CMD_WRITE)
    device.write_sectors(2, 1, b"\xE8" * SECTOR_SIZE)
    # Bytes put in sector 3 behind the device's back show that the flush
    # leaves sectors nobody changed alone.
    with path.open("r+b") as stream:
        stream.seek(3 * SECTOR_SIZE)
        stream.write(b"\xEE" * SECTOR_SIZE)

    device.write8(0x00, STORAGE_CMD_FLUSH)

    assert device.result == STORAGE_RESULT_OK
    assert path.read_bytes() == (
        b"\x00" * SECTOR_SIZE
        + b"\xE7" * SECTOR_SIZE
        + b"\xE8" * SECTOR_SIZE
        + b"\xEE" * SECTOR_SIZE
    )


def _unit_id(unit) -> str:
    return unit.disk


PROTECTED_UNITS = tuple(unit for unit in STORAGE_UNIT_TABLE if unit.write_protected)
WRITABLE_UNITS = tuple(
    unit for unit in STORAGE_UNIT_TABLE if not unit.write_protected
)


def test_the_machine_has_four_storage_units_at_their_own_windows():
    """The boot disk, the settings disk, the system disk and the user disk,
    in unit order: where each controller answers, and whose medium is
    write-protected."""
    assert tuple(
        (unit.number, unit.disk, unit.mmio_offset, unit.write_protected)
        for unit in STORAGE_UNIT_TABLE
    ) == (
        (0, "boot", 0x0200, False),
        (1, "settings", 0x0280, True),
        (2, "system", 0x0D00, True),
        (3, "user", 0x0D80, False),
    )
    assert STORAGE_UNIT_TABLE[0].mmio_offset == STORAGE_BASE


@pytest.mark.parametrize("unit", PROTECTED_UNITS, ids=_unit_id)
def test_a_write_protected_medium_must_exist_and_is_never_written(tmp_path, unit):
    """The settings disk's and the system disk's media are write-protected:
    a missing image is an error rather than a new empty one, and nothing
    writes its file."""
    missing = tmp_path / "missing.img"
    with pytest.raises(FileNotFoundError):
        Storage(str(missing), base=unit.mmio_offset, write_protected=True)
    assert not missing.exists()
    with pytest.raises(FileNotFoundError):
        MegapadSystem(ram_size=4096, **{unit.image_name: str(missing)})
    assert not missing.exists()

    path = tmp_path / "protected.img"
    payload = bytes(range(256)) * 4
    path.write_bytes(payload)
    device = Storage(str(path), base=unit.mmio_offset, write_protected=True)
    memory = bytearray(SECTOR_SIZE)
    device._mem_read = lambda address: memory[address]
    device._mem_write = lambda address, value: memory.__setitem__(address, value)
    device._mem_span_valid = lambda address, count: (
        0 <= address and 0 < count <= len(memory) - address
    )
    assert device.base == unit.mmio_offset
    assert device.read8(0x01) & STORAGE_STATUS_WRITE_PROTECTED
    assert _read_le(device, 0x11, 4) == 2
    _guarded_command(device, STORAGE_CMD_WRITE, device.media_generation)
    assert device.result == STORAGE_RESULT_WRITE_PROTECTED
    device.save_image()
    device.detach_image(save=True)
    assert path.read_bytes() == payload


def _unit_sector(unit) -> bytes:
    """The first sector of UNIT's test image, unlike any other unit's."""
    return bytes((0x11 * (unit.number + 1),)) * SECTOR_SIZE


def _machine_with_disks(tmp_path, *, attached=STORAGE_UNIT_TABLE):
    """A machine with a four-sector image on each ATTACHED unit, and the
    images' paths by unit."""
    paths = {}
    for unit in attached:
        paths[unit] = tmp_path / f"{unit.disk}.img"
        paths[unit].write_bytes(_unit_sector(unit) + bytes(3 * SECTOR_SIZE))
    system = MegapadSystem(
        ram_size=4096,
        **{unit.image_name: str(path) for unit, path in paths.items()},
        num_cores=1,
        num_clusters=0,
        hbw_size=0,
        ext_mem_size=0,
        vram_size=0,
        worker_count=1,
    )
    system.load_binary(0, assemble("st.b r1, r2\nhalt"))
    system.boot(entry=0)
    return system, paths


def _guest_command(system, unit, command: int) -> None:
    """Have the guest give UNIT's controller COMMAND, bound to its medium."""
    disk = system._storage_controllers()[unit.number]
    _write_le(disk, 0x20, disk.media_generation, 4)
    system.cpu.pc = 0
    system.cpu.regs[1] = MMIO_BASE + unit.mmio_offset + 0x24
    system.cpu.regs[2] = command
    system.run_batch_stats(1)


@pytest.mark.parametrize("unit", STORAGE_UNIT_TABLE, ids=_unit_id)
def test_each_unit_is_its_own_controller_on_the_bus(tmp_path, unit):
    """Each storage unit's controller answers at its own window with its own
    medium, and no other controller sees its commands.  A guest read fills
    memory.  A guest write to a write-protected unit is refused and changes
    nothing; a writable unit takes it, and a flush brings its file up to
    its image."""
    system, paths = _machine_with_disks(tmp_path)
    controllers = system._storage_controllers()
    assert controllers == (
        system.storage,
        system.settings_storage,
        system.system_storage,
        system.user_storage,
    )
    disk = controllers[unit.number]
    others = tuple(other for other in controllers if other is not disk)
    assert disk.base == unit.mmio_offset
    assert disk.write_protected is unit.write_protected
    assert system.bus.find_device(unit.mmio_offset + 0x01) == (disk, 0x01)
    assert system.bus.find_device(unit.mmio_offset + 0x24) == (disk, 0x24)
    status = disk.read8(0x01)
    assert status & STORAGE_STATUS_PRESENT
    assert bool(status & STORAGE_STATUS_WRITE_PROTECTED) is unit.write_protected

    _program(disk, sector=0, dma=256, count=1)
    _guest_command(system, unit, STORAGE_CMD_READ)
    assert disk.result == STORAGE_RESULT_OK
    assert system._shared_mem[256:256 + SECTOR_SIZE] == _unit_sector(unit)

    _program(disk, sector=1, dma=256, count=1)
    _guest_command(system, unit, STORAGE_CMD_WRITE)
    assert disk.result == (
        STORAGE_RESULT_WRITE_PROTECTED
        if unit.write_protected
        else STORAGE_RESULT_OK
    )
    _guest_command(system, unit, STORAGE_CMD_FLUSH)
    assert disk.result == STORAGE_RESULT_OK
    assert disk.completion == 3
    written = bytes(SECTOR_SIZE) if unit.write_protected else _unit_sector(unit)
    assert disk._image_data[SECTOR_SIZE:2 * SECTOR_SIZE] == written
    assert paths[unit].read_bytes() == (
        _unit_sector(unit) + written + bytes(2 * SECTOR_SIZE)
    )

    assert all(other.completion == 0 for other in others)
    for other, path in paths.items():
        if other is not unit:
            assert path.read_bytes() == _unit_sector(other) + bytes(3 * SECTOR_SIZE)


@pytest.mark.parametrize("unit", STORAGE_UNIT_TABLE, ids=_unit_id)
def test_a_unit_given_no_image_holds_no_medium(tmp_path, unit):
    """An empty slot shows no medium, no capacity and no write protection,
    and its commands end NO_MEDIA, while every other unit holds its disk."""
    attached = tuple(other for other in STORAGE_UNIT_TABLE if other is not unit)
    system, _paths = _machine_with_disks(tmp_path, attached=attached)
    controllers = system._storage_controllers()
    disk = controllers[unit.number]
    assert disk.read8(0x01) == 0
    assert _read_le(disk, 0x11, 4) == 0
    for command in (STORAGE_CMD_READ, STORAGE_CMD_WRITE, STORAGE_CMD_FLUSH):
        _guarded_command(disk, command, disk.media_generation)
        assert disk.result == STORAGE_RESULT_NO_MEDIA
    for other in attached:
        assert controllers[other.number].read8(0x01) & STORAGE_STATUS_PRESENT


def test_a_machine_names_its_images_and_saves_only_its_writable_disks(tmp_path):
    """A machine reports the image arguments that rebuild it, and saving its
    disks writes the writable units' files and no write-protected unit's."""
    system, paths = _machine_with_disks(tmp_path)
    assert system.storage_image_arguments() == {
        "storage_image": str(paths[STORAGE_UNIT_TABLE[0]]),
        "settings_image": str(paths[STORAGE_UNIT_TABLE[1]]),
        "system_image": str(paths[STORAGE_UNIT_TABLE[2]]),
        "user_image": str(paths[STORAGE_UNIT_TABLE[3]]),
    }
    rebuilt = MegapadSystem(ram_size=4096, **system.storage_image_arguments())
    assert [
        controller.image_path for controller in rebuilt._storage_controllers()
    ] == [str(paths[unit]) for unit in STORAGE_UNIT_TABLE]

    changed = b"\x9D" * SECTOR_SIZE
    for controller in system._storage_controllers():
        controller.write_sectors(2, 1, changed)
    system.save_storage_images()
    for unit in STORAGE_UNIT_TABLE:
        third_sector = paths[unit].read_bytes()[2 * SECTOR_SIZE:3 * SECTOR_SIZE]
        assert third_sector == (
            bytes(SECTOR_SIZE) if unit.write_protected else changed
        )
    assert WRITABLE_UNITS and PROTECTED_UNITS


# ---------------------------------------------------------------------------
#  The guest-visible contract on both machines
# ---------------------------------------------------------------------------
#
# The emulator's controller and the simulator's checked service take their
# test faults and request observer from one native definition
# (shared/accel/storage_faults.h).  These tests run the same guest words on
# an emulator machine running the BIOS and on a simulator runtime, plant the
# same faults, and require the same results, guest memory, medium, host
# file and request record from both.  The register-level tests above stay
# with the emulator, whose controller alone has registers.

import re

from simulator.runtime import MegaForthRuntime
from simulator.storage import HostedStorageService

_BIOS_CODE: bytes | None = None
_REPORT = re.compile(r"<([0-9 ]+)>")
_BUFFER_BYTES = 300 * SECTOR_SIZE
_WORDS = [
    f"CREATE BUF {_BUFFER_BYTES} ALLOT",
    ': REPORT ( completed status -- ) ." <" . . ." >" ;',
    ": SUM ( a n -- sum ) 0 SWAP 0 ?DO OVER I + C@ + LOOP NIP ;",
]


def _bios_code() -> bytes:
    global _BIOS_CODE
    if _BIOS_CODE is None:
        root = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
        with open(os.path.join(root, "bios.asm"), encoding="utf-8") as source:
            _BIOS_CODE = assemble(source.read())
    return _BIOS_CODE


class _EmulatorMachine:
    """An emulator machine running the BIOS, its boot disk held in PATH."""

    def __init__(self, path):
        self.path = path
        self.system = MegapadSystem(ram_size=1024 * 1024, storage_image=str(path))
        self._sent = bytearray()
        self.system.uart.on_tx = self._sent.append
        self.system.load_binary(0, _bios_code())
        self.system.boot()
        self.storage = self.system.storage
        self.run([])

    def run(self, lines: list[str]) -> list[list[int]]:
        """Run LINES and return the reports they print."""
        data = "".join(line + "\n" for line in lines).encode()
        start = len(self._sent)
        position = 0
        steps = 0
        while steps < 400_000_000:
            cpu = self.system.cpu
            if cpu.halted:
                break
            if cpu.idle and not self.system.uart.has_rx_data:
                if position >= len(data):
                    break
                end = data.find(b"\n", position) + 1 or len(data)
                self.system.uart.inject_input(data[position:end])
                position = end
                continue
            steps += max(self.system.run_batch(100_000), 1)
        assert position == len(data), "the emulator did not take every line"
        return _reports(bytes(self._sent[start:]).decode("latin-1"))

    def medium(self) -> bytes:
        return bytes(self.storage._image_data)


class _SimulatorMachine:
    """A simulator runtime, its boot disk held in PATH."""

    def __init__(self, path):
        self.path = path
        self.storage = HostedStorageService(image_path=path)
        self.runtime = MegaForthRuntime(
            storage=self.storage, execution_backend="native"
        )

    def run(self, lines: list[str]) -> list[list[int]]:
        text = "".join(line + "\n" for line in lines).encode()
        self.runtime.evaluate(text, source_name="contract",
                              step_budget=4_000_000_000)
        return _reports(self.runtime.drain_uart_output().decode("latin-1"))

    def medium(self) -> bytes:
        return self.storage.image_bytes


def _reports(text: str) -> list[list[int]]:
    return [[int(value) for value in found.split()]
            for found in _REPORT.findall(text)]


_MACHINES = {"emulator": _EmulatorMachine, "simulator": _SimulatorMachine}


@pytest.fixture(params=tuple(_MACHINES))
def machine(request, tmp_path):
    """A machine of each kind, made from MEDIA, with the test's words."""

    def make(media: bytes):
        path = tmp_path / f"{request.param}.img"
        path.write_bytes(media)
        made = _MACHINES[request.param](path)
        made.run(_WORDS)
        return made

    return make


_WRITE_FAULTS = {
    # name: (fault, status, completed sectors, bytes landed on the medium)
    "media-mid-sector": (
        dict(stage="media", command=STORAGE_CMD_WRITE, sector_index=1,
             byte_index=100),
        STORAGE_RESULT_MEDIA_FAILURE | STORAGE_RESULT_PARTIAL, 1, 612),
    "media-first-byte": (
        dict(stage="media", command=STORAGE_CMD_WRITE, sector_index=0,
             byte_index=0),
        STORAGE_RESULT_MEDIA_FAILURE, 0, 0),
    "dma-third-sector": (
        dict(stage="dma", command=STORAGE_CMD_WRITE, sector_index=2,
             byte_index=7),
        STORAGE_RESULT_MEDIA_FAILURE | STORAGE_RESULT_PARTIAL, 2, 1024),
    "dma-first-byte": (
        dict(stage="dma", command=STORAGE_CMD_WRITE),
        STORAGE_RESULT_MEDIA_FAILURE, 0, 0),
    "write-complete": (
        dict(stage="write_complete", result=STORAGE_RESULT_TIMEOUT),
        STORAGE_RESULT_TIMEOUT | STORAGE_RESULT_PARTIAL, 3, 1536),
    # An OK that confirms fewer sectors than asked: the BIOS reports
    # INTERNAL.
    "lost-tail": (
        dict(stage="media", result=STORAGE_RESULT_OK,
             command=STORAGE_CMD_WRITE, sector_index=1, byte_index=0),
        0x0E | STORAGE_RESULT_PARTIAL, 1, 512),
    "accept": (
        dict(stage="accept", command=STORAGE_CMD_WRITE),
        STORAGE_RESULT_MEDIA_FAILURE, 0, 0),
    "start": (
        dict(stage="start", result=STORAGE_RESULT_TIMEOUT),
        STORAGE_RESULT_TIMEOUT, 0, 0),
    # Planted for a read, so a write passes it by.
    "other-command": (
        dict(stage="media", command=STORAGE_CMD_READ),
        STORAGE_RESULT_OK, 3, 1536),
}


@pytest.mark.parametrize("name", tuple(_WRITE_FAULTS))
def test_a_faulted_write_lands_what_the_controller_moved(machine, name):
    fault, status, completed, landed = _WRITE_FAULTS[name]
    disk = machine(bytes(64 * SECTOR_SIZE))
    disk.run([f"BUF {_BUFFER_BYTES} 0xA7 FILL"])
    disk.storage.inject_fault(**fault)
    assert disk.run(["BUF 20 3 DISK-WRITE-CHECKED REPORT"]) == [
        [status, completed]
    ]
    medium = disk.medium()
    region = medium[20 * SECTOR_SIZE:23 * SECTOR_SIZE]
    assert region == b"\xA7" * landed + bytes(len(region) - landed)
    assert medium[:20 * SECTOR_SIZE] == bytes(20 * SECTOR_SIZE)
    assert medium[23 * SECTOR_SIZE:] == bytes(41 * SECTOR_SIZE)
    assert len(disk.storage._faults) == (1 if name == "other-command" else 0)


_READ_FAULTS = {
    # name: (fault, status, completed sectors, bytes landed in memory)
    "media-third-sector": (
        dict(stage="media", command=STORAGE_CMD_READ, sector_index=2),
        STORAGE_RESULT_MEDIA_FAILURE | STORAGE_RESULT_PARTIAL, 2, 1024),
    "media-first-sector": (
        dict(stage="media", command=STORAGE_CMD_READ),
        STORAGE_RESULT_MEDIA_FAILURE, 0, 0),
    "dma-mid-sector": (
        dict(stage="dma", command=STORAGE_CMD_READ, sector_index=1,
             byte_index=300),
        STORAGE_RESULT_MEDIA_FAILURE | STORAGE_RESULT_PARTIAL, 1, 812),
    "dma-first-byte": (
        dict(stage="dma", command=STORAGE_CMD_READ),
        STORAGE_RESULT_MEDIA_FAILURE, 0, 0),
    # Five bytes reached memory before the fault, though no sector did.
    "dma-sixth-byte": (
        dict(stage="dma", command=STORAGE_CMD_READ, byte_index=5),
        STORAGE_RESULT_MEDIA_FAILURE | STORAGE_RESULT_PARTIAL, 0, 5),
    "start": (
        dict(stage="start", command=STORAGE_CMD_READ),
        STORAGE_RESULT_MEDIA_FAILURE, 0, 0),
    # A read takes each sector from the medium whole: a medium fault with
    # a byte index never meets it.
    "media-with-byte": (
        dict(stage="media", command=STORAGE_CMD_READ, byte_index=3),
        STORAGE_RESULT_OK, 3, 1536),
}


@pytest.mark.parametrize("name", tuple(_READ_FAULTS))
def test_a_faulted_read_lands_what_the_controller_moved(machine, name):
    fault, status, completed, landed = _READ_FAULTS[name]
    media = bytearray(64 * SECTOR_SIZE)
    media[20 * SECTOR_SIZE:23 * SECTOR_SIZE] = b"\x01" * (3 * SECTOR_SIZE)
    disk = machine(bytes(media))
    disk.run([f"BUF {_BUFFER_BYTES} 0 FILL"])
    disk.storage.inject_fault(**fault)
    assert disk.run([
        "BUF 20 3 DISK-READ-CHECKED REPORT",
        "BUF 1536 SUM 0 REPORT",
        "BUF 1536 + 1 SUM 0 REPORT",
    ]) == [[status, completed], [0, landed], [0, 0]]
    # The landed bytes are a prefix of the buffer.
    if landed:
        assert disk.run([f"BUF {landed} SUM 0 REPORT"]) == [[0, landed]]
    assert len(disk.storage._faults) == (1 if name == "media-with-byte" else 0)


@pytest.mark.parametrize(
    "result",
    (STORAGE_RESULT_FLUSH_FAILURE, STORAGE_RESULT_OK),
    ids=("refused", "lost"),
)
def test_a_faulted_flush_leaves_the_host_file_as_it_was(machine, result):
    disk = machine(bytes(8 * SECTOR_SIZE))
    disk.run(["BUF 512 0x5C FILL", "BUF 2 1 DISK-WRITE-CHECKED REPORT"])
    disk.storage.inject_fault("flush", result, command=STORAGE_CMD_FLUSH)
    assert disk.run(["DISK-FLUSH-CHECKED 0 REPORT"]) == [[0, result]]
    assert disk.path.read_bytes() == bytes(8 * SECTOR_SIZE)
    assert disk.run(["DISK-FLUSH-CHECKED 0 REPORT"]) == [[0, 0]]
    stored = disk.path.read_bytes()
    assert stored[2 * SECTOR_SIZE:3 * SECTOR_SIZE] == b"\x5C" * SECTOR_SIZE
    assert stored == disk.medium()


def test_a_fault_that_detaches_removes_the_medium_midway(machine):
    disk = machine(bytes(16 * SECTOR_SIZE))
    disk.run(["BUF 1536 0x33 FILL"])
    generation = disk.storage.media_generation
    disk.storage.inject_fault(
        "media", command=STORAGE_CMD_WRITE, sector_index=1, action="detach"
    )
    assert disk.run([
        "BUF 4 3 DISK-WRITE-CHECKED REPORT",
        f"0 UNIT-DISK@ {STORAGE_STATUS_PRESENT} AND 0 REPORT",
    ]) == [
        [STORAGE_RESULT_MEDIA_REMOVED | STORAGE_RESULT_PARTIAL, 1],
        [0, 0],
    ]
    assert disk.storage.media_generation == generation + 1


def test_the_observer_records_every_admitted_request_and_plants_planned_faults(
    machine,
):
    disk = machine(bytes(512 * SECTOR_SIZE))
    admitted = []
    observer = disk.storage.observe(
        lambda command, lba, count: admitted.append((command, lba, count))
    )
    # The second read after the first write fails at its first sector, and
    # the third write command, the second chunk of a 300-sector write,
    # fails at its eleventh sector.
    disk.storage.plan_fault(
        STORAGE_CMD_READ, 2, after_writes=1,
        stage="media", command=STORAGE_CMD_READ,
    )
    disk.storage.plan_fault(
        STORAGE_CMD_WRITE, 3,
        stage="media", command=STORAGE_CMD_WRITE, sector_index=10,
    )
    assert observer.pending == 2
    reports = disk.run([
        "BUF 10 2 DISK-READ-CHECKED REPORT",
        "BUF 20 2 DISK-WRITE-CHECKED REPORT",
        "BUF 11 1 DISK-READ-CHECKED REPORT",
        "BUF 12 1 DISK-READ-CHECKED REPORT",
        "DISK-FLUSH-CHECKED 0 REPORT",
        "BUF 100 300 DISK-WRITE-CHECKED REPORT",
        "DISK-FLUSH-CHECKED 0 REPORT",
    ])
    assert reports == [
        [0, 2], [0, 2], [0, 1],
        [STORAGE_RESULT_MEDIA_FAILURE, 0],
        [0, 0],
        [STORAGE_RESULT_MEDIA_FAILURE | STORAGE_RESULT_PARTIAL, 265],
        [0, 0],
    ]
    requests = (
        (STORAGE_CMD_READ, 10, 2), (STORAGE_CMD_WRITE, 20, 2),
        (STORAGE_CMD_READ, 11, 1), (STORAGE_CMD_READ, 12, 1),
        (STORAGE_CMD_FLUSH, 0, 0),
        (STORAGE_CMD_WRITE, 100, 255), (STORAGE_CMD_WRITE, 355, 45),
        (STORAGE_CMD_FLUSH, 0, 0),
    )
    assert observer.requests == requests
    assert tuple(admitted) == requests
    assert (observer.reads, observer.writes, observer.flushes) == (3, 3, 2)
    assert observer.pending == 0
    disk.storage.stop_observing()
    assert disk.run(["BUF 30 1 DISK-READ-CHECKED REPORT"]) == [[0, 1]]
    assert observer.requests == requests


def test_a_fault_is_planned_only_while_a_request_observer_is_attached(
    machine,
):
    disk = machine(bytes(4 * SECTOR_SIZE))
    with pytest.raises(RuntimeError, match="observe"):
        disk.storage.plan_fault(STORAGE_CMD_WRITE, 1, stage="media")


def test_both_machines_refuse_the_same_malformed_faults(machine):
    disk = machine(bytes(4 * SECTOR_SIZE))
    for fault, message in (
        (dict(stage="later"), "unknown storage fault stage: later"),
        (dict(stage="media", action="explode"),
         "unknown storage fault action: explode"),
        (dict(stage="media", action="stall"),
         "storage stalls are only safe at accept/start"),
        (dict(stage="media", result=0x100),
         "storage fault result must fit in one byte"),
        (dict(stage="media", command=-1),
         "storage fault command must fit in one byte"),
        (dict(stage="media", sector_index=-1),
         "storage fault sector index cannot be negative"),
        (dict(stage="media", byte_index=-1),
         "storage fault byte index cannot be negative"),
    ):
        with pytest.raises(ValueError, match=re.escape(message)):
            disk.storage.inject_fault(**fault)
    assert len(disk.storage._faults) == 0


def test_the_simulator_cannot_hold_a_request_stalled(tmp_path):
    path = tmp_path / "boot.img"
    path.write_bytes(bytes(4 * SECTOR_SIZE))
    disk = _SimulatorMachine(path)
    with pytest.raises(ValueError, match="cannot hold one stalled"):
        disk.storage.inject_fault("start", action="stall")
    assert len(disk.storage._faults) == 0
