# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Focused pseudo-BIOS acceptance for hosted checked block storage."""

from __future__ import annotations

from pathlib import Path

import pytest

from shared.cells import MASK64
from shared.storage import (
    SECTOR_SIZE,
    STORAGE_CAPS,
    STORAGE_CAP_GEN_GUARD,
    STORAGE_CMD_FLUSH,
    STORAGE_CMD_READ,
    STORAGE_RESULT_ADDRESS_OVERFLOW,
    STORAGE_RESULT_DMA_INVALID,
    STORAGE_RESULT_FLUSH_FAILURE,
    STORAGE_RESULT_INVALID_COUNT,
    STORAGE_RESULT_LBA_RANGE,
    STORAGE_RESULT_MEDIA_REMOVED,
    STORAGE_RESULT_NO_MEDIA,
    STORAGE_RESULT_PARTIAL,
    STORAGE_RESULT_TIMEOUT,
    STORAGE_RESULT_UNSUPPORTED,
    STORAGE_RESULT_WRITE_PROTECTED,
    STORAGE_STATUS_ERROR,
    STORAGE_STATUS_MEDIA_CHANGED,
    STORAGE_STATUS_PRESENT,
    STORAGE_STATUS_RESULT_VALID,
    STORAGE_STATUS_WRITE_PROTECTED,
    STORAGE_UNIT_TABLE,
)
from simulator.errors import ForthAbort
from simulator.memory import (
    EXTERNAL_BASE,
    HBW_BASE,
    MMIO_BASE,
    VRAM_BASE,
)
from simulator.platform import create_address_space
from simulator.runtime import MegaForthRuntime
from simulator.spinlocks import HostedSpinlockBank, SPINLOCK_ACQUIRED
from simulator.stacks import StackUnderflow
from simulator.storage import HostedStorageService


def _execute(
    runtime: MegaForthRuntime,
    name: str,
    *inputs: int,
) -> tuple[int, ...]:
    context = runtime.main_context
    assert context.data.snapshot() == ()
    for value in inputs:
        context.data.push(value)
    runtime.execute(name)
    result = context.data.snapshot()
    context.data.clear()
    assert context.returns.snapshot() == ()
    return result


def test_default_runtime_exposes_only_the_checked_absent_storage_profile() -> None:
    runtime = MegaForthRuntime()

    assert _execute(runtime, "DISK@") == (0,)
    assert _execute(runtime, "DISK-SECTORS") == (0,)
    assert _execute(runtime, "DISK-MEDIA-GEN") == (0,)
    assert _execute(runtime, "DISK-CAPS") == (STORAGE_CAPS,)
    assert _execute(runtime, "DISK-READ-CHECKED", 0, 0, 1) == (
        0,
        STORAGE_RESULT_NO_MEDIA,
    )
    assert _execute(runtime, "DISK-FLUSH-CHECKED") == (
        STORAGE_RESULT_NO_MEDIA,
    )
    assert runtime.storage.completion == 0


def test_storage_construction_validates_media_and_has_exclusive_runtime_ownership(
    tmp_path: Path,
) -> None:
    with pytest.raises(ValueError, match="multiple"):
        HostedStorageService(b"short")
    with pytest.raises(ValueError, match="mutually exclusive"):
        HostedStorageService(bytes(SECTOR_SIZE), image_path=tmp_path / "disk.img")
    with pytest.raises(ValueError, match="unsupported bits"):
        HostedStorageService(capabilities=0x80)
    with pytest.raises(ValueError, match="absent storage"):
        HostedStorageService(write_protected=True)
    with pytest.raises(TypeError, match="HostedStorageService"):
        MegaForthRuntime(storage=object())  # type: ignore[arg-type]

    storage = HostedStorageService(bytes(SECTOR_SIZE))
    runtime = MegaForthRuntime(storage=storage)
    assert runtime.storage is storage
    with pytest.raises(ValueError, match="already owned"):
        MegaForthRuntime(storage=storage)

    before = (
        storage.image_bytes,
        storage.image_path,
        storage.status,
        storage.media_generation,
    )
    with pytest.raises(TypeError):
        storage.attach(
            bytes((0xA7,)) * SECTOR_SIZE,
            image_path=object(),  # type: ignore[arg-type]
        )
    assert (
        storage.image_bytes,
        storage.image_path,
        storage.status,
        storage.media_generation,
    ) == before

    reusable_after_failure = HostedStorageService(bytes(SECTOR_SIZE))
    with pytest.raises(ValueError, match="dictionary start address"):
        MegaForthRuntime(
            dictionary_start=0,
            storage=reusable_after_failure,
        )
    reused_runtime = MegaForthRuntime(storage=reusable_after_failure)
    assert reused_runtime.storage is reusable_after_failure


def test_attachment_identity_status_and_terminal_publication_are_persistent() -> None:
    storage = HostedStorageService(bytes((0x31,)) * SECTOR_SIZE)
    runtime = MegaForthRuntime(storage=storage)

    assert storage.media_generation == 1
    assert storage.total_sectors == 1
    assert _execute(runtime, "DISK@") == (
        STORAGE_STATUS_PRESENT | STORAGE_STATUS_MEDIA_CHANGED,
    )
    assert _execute(runtime, "DISK-READ-CHECKED", 0, 0, 1) == (1, 0)
    assert storage.completion == 1
    assert storage.result == 0
    assert storage.transferred == 1

    storage.attach(bytes((0x52,)) * SECTOR_SIZE)
    assert storage.media_generation == 2
    assert storage.completion == 1
    assert storage.transferred == 1
    assert storage.status == (
        STORAGE_STATUS_PRESENT
        | STORAGE_STATUS_MEDIA_CHANGED
        | STORAGE_STATUS_RESULT_VALID
    )

    storage.detach()
    assert storage.media_generation == 3
    assert storage.total_sectors == 0
    assert storage.status == (
        STORAGE_STATUS_MEDIA_CHANGED | STORAGE_STATUS_RESULT_VALID
    )


def test_generation_checked_stack_underflow_leaves_native_inputs_untouched() -> None:
    runtime = MegaForthRuntime(
        storage=HostedStorageService(bytes(SECTOR_SIZE)),
    )
    observed: list[tuple[int, ...]] = []
    runtime.define_primitive(
        "_PROBE",
        lambda ctx: (ctx.data.pop(), observed.append(ctx.data.snapshot())) and None,
    )
    runtime.evaluate(b"' _PROBE FAULT-XT!")
    context = runtime.main_context
    context.data.push(99)

    with pytest.raises(ForthAbort, match="data stack underflow"):
        runtime.execute("DISK-READ-GEN-CHECKED")

    assert b"*** DATA STACK UNDERFLOW @" in runtime.drain_uart_output()
    assert observed == [(99,)]
    assert context.data.snapshot() == ()
    assert context.returns.snapshot() == ()


@pytest.mark.parametrize(
    "dma",
    (1, EXTERNAL_BASE + 7, VRAM_BASE + 7, HBW_BASE + 7),
)
def test_checked_io_admits_unaligned_spans_in_every_physical_memory_class(
    dma: int,
) -> None:
    memory = create_address_space(
        external_size=SECTOR_SIZE + 16,
        vram_size=SECTOR_SIZE + 16,
        hbw_size=SECTOR_SIZE + 16,
    )
    original = bytes(index & 0xFF for index in range(SECTOR_SIZE))
    storage = HostedStorageService(original)
    runtime = MegaForthRuntime(memory=memory, storage=storage)

    assert _execute(runtime, "DISK-READ-CHECKED", dma, 0, 1) == (1, 0)
    assert memory.read_bytes(dma, SECTOR_SIZE) == original

    memory.fill(dma, SECTOR_SIZE, 0xA5)
    assert _execute(runtime, "DISK-WRITE-CHECKED", dma, 0, 1) == (1, 0)
    assert storage.image_bytes == bytes((0xA5,)) * SECTOR_SIZE


def test_checked_transfer_splits_at_the_255_sector_controller_boundary() -> None:
    sector_count = 256
    memory = create_address_space(
        external_size=sector_count * SECTOR_SIZE,
    )
    image = b"".join(
        bytes((sector & 0xFF,)) * SECTOR_SIZE
        for sector in range(sector_count)
    )
    storage = HostedStorageService(image)
    runtime = MegaForthRuntime(memory=memory, storage=storage)

    assert _execute(
        runtime,
        "DISK-READ-GEN-CHECKED",
        EXTERNAL_BASE,
        0,
        sector_count,
        storage.media_generation,
    ) == (sector_count, 0)
    assert memory.read8(EXTERNAL_BASE) == 0
    assert memory.read8(EXTERNAL_BASE + 254 * SECTOR_SIZE) == 254
    assert memory.read8(EXTERNAL_BASE + 255 * SECTOR_SIZE) == 255
    assert storage.completion == 2
    assert storage.transferred == 1


def test_later_chunk_guard_reports_only_confirmed_pre_swap_progress() -> None:
    sector_count = 256
    old_image = (
        bytes((0x31,)) * (255 * SECTOR_SIZE)
        + bytes((0x42,)) * SECTOR_SIZE
    )
    replacement = bytes((0xE5,)) * (sector_count * SECTOR_SIZE)

    class SwapAtSecondReadAcceptanceStorage(HostedStorageService):
        def __init__(self) -> None:
            super().__init__(old_image)
            self.acceptances = 0

        def _before_guarded_accept(
            self,
            command: int,
            expected_generation: int,
        ) -> None:
            assert command == STORAGE_CMD_READ
            assert expected_generation == self.media_generation
            self.acceptances += 1
            if self.acceptances == 2:
                self.attach(replacement)

    memory = create_address_space(
        external_size=sector_count * SECTOR_SIZE,
    )
    storage = SwapAtSecondReadAcceptanceStorage()
    runtime = MegaForthRuntime(memory=memory, storage=storage)

    assert _execute(
        runtime,
        "DISK-READ-CHECKED",
        EXTERNAL_BASE,
        0,
        sector_count,
    ) == (
        255,
        STORAGE_RESULT_MEDIA_REMOVED | STORAGE_RESULT_PARTIAL,
    )
    assert memory.read8(EXTERNAL_BASE) == 0x31
    assert memory.read8(EXTERNAL_BASE + 254 * SECTOR_SIZE) == 0x31
    assert memory.read8(EXTERNAL_BASE + 255 * SECTOR_SIZE) == 0
    assert storage.image_bytes == replacement
    assert storage.completion == 2
    assert storage.result == STORAGE_RESULT_MEDIA_REMOVED
    assert storage.transferred == 0


def test_checked_validation_priority_and_physical_span_results_are_exact() -> None:
    original = bytes((0x44,)) * (4 * SECTOR_SIZE)
    storage = HostedStorageService(original)
    runtime = MegaForthRuntime(storage=storage)
    generation = storage.media_generation
    stale = generation + 1
    bank0 = runtime.memory.regions[0]
    assert _execute(runtime, "DISK@") == (
        STORAGE_STATUS_PRESENT | STORAGE_STATUS_MEDIA_CHANGED,
    )
    resident_before = runtime.memory.resident_page_count

    assert _execute(
        runtime,
        "DISK-READ-GEN-CHECKED",
        MASK64,
        99,
        0,
        stale,
    ) == (0, STORAGE_RESULT_MEDIA_REMOVED)
    assert _execute(runtime, "DISK-READ-CHECKED", 0, 0, 0) == (
        0,
        STORAGE_RESULT_INVALID_COUNT,
    )
    assert _execute(runtime, "DISK-READ-CHECKED", 0, 4, 1) == (
        0,
        STORAGE_RESULT_LBA_RANGE,
    )
    assert _execute(runtime, "DISK-READ-CHECKED", 0, 3, 2) == (
        0,
        STORAGE_RESULT_LBA_RANGE,
    )
    assert _execute(
        runtime,
        "DISK-READ-CHECKED",
        MASK64 - 255,
        0,
        1,
    ) == (0, STORAGE_RESULT_ADDRESS_OVERFLOW)
    assert _execute(
        runtime,
        "DISK-READ-CHECKED",
        MASK64 - 511,
        0,
        1,
    ) == (0, STORAGE_RESULT_DMA_INVALID)
    assert _execute(runtime, "DISK-READ-CHECKED", MMIO_BASE, 0, 1) == (
        0,
        STORAGE_RESULT_DMA_INVALID,
    )
    assert _execute(
        runtime,
        "DISK-READ-CHECKED",
        bank0.limit - SECTOR_SIZE // 2,
        0,
        1,
    ) == (0, STORAGE_RESULT_DMA_INVALID)

    assert runtime.memory.resident_page_count == resident_before
    assert storage.image_bytes == original
    assert storage.completion == 0
    assert storage.status == (
        STORAGE_STATUS_PRESENT | STORAGE_STATUS_MEDIA_CHANGED
    )

    storage.set_write_protected(True)
    assert _execute(runtime, "DISK-WRITE-CHECKED", MMIO_BASE, 0, 1) == (
        0,
        STORAGE_RESULT_DMA_INVALID,
    )
    assert _execute(runtime, "DISK-WRITE-CHECKED", 0, 0, 1) == (
        0,
        STORAGE_RESULT_WRITE_PROTECTED,
    )
    assert storage.image_bytes == original
    assert storage.completion == 1
    assert storage.result == STORAGE_RESULT_WRITE_PROTECTED
    assert storage.status & (
        STORAGE_STATUS_PRESENT
        | STORAGE_STATUS_WRITE_PROTECTED
        | STORAGE_STATUS_RESULT_VALID
        | STORAGE_STATUS_ERROR
    ) == (
        STORAGE_STATUS_PRESENT
        | STORAGE_STATUS_WRITE_PROTECTED
        | STORAGE_STATUS_RESULT_VALID
        | STORAGE_STATUS_ERROR
    )


def test_no_media_and_missing_capabilities_precede_later_validation() -> None:
    absent = MegaForthRuntime(storage=HostedStorageService(capabilities=0))
    assert _execute(
        absent,
        "DISK-READ-GEN-CHECKED",
        MASK64,
        MASK64,
        0,
        MASK64,
    ) == (0, STORAGE_RESULT_NO_MEDIA)

    storage = HostedStorageService(
        bytes(SECTOR_SIZE),
        capabilities=STORAGE_CAPS & ~STORAGE_CAP_GEN_GUARD,
    )
    unsupported = MegaForthRuntime(storage=storage)
    assert _execute(
        unsupported,
        "DISK-READ-GEN-CHECKED",
        MASK64,
        MASK64,
        0,
        MASK64,
    ) == (0, STORAGE_RESULT_UNSUPPORTED)
    assert _execute(unsupported, "DISK-FLUSH-CHECKED") == (
        STORAGE_RESULT_UNSUPPORTED,
    )
    assert storage.completion == 0


def test_checked_words_use_depthless_filesystem_lock_two() -> None:
    storage = HostedStorageService(bytes((0x73,)) * SECTOR_SIZE)
    runtime = MegaForthRuntime(storage=storage)
    runtime.spinlocks = HostedSpinlockBank(core_count=2)

    assert runtime.spinlocks.acquire(2, 1) == SPINLOCK_ACQUIRED
    context = runtime.main_context
    for value in (77, 0, 0, 1):
        context.data.push(value)
    runtime.execute("DISK-READ-CHECKED")
    assert context.data.snapshot() == (77, 0, STORAGE_RESULT_TIMEOUT)
    assert runtime.spinlocks.owner(2) == 1
    runtime.spinlocks.release(2, 1)
    context.data.clear()

    assert runtime.spinlocks.acquire(2, 0) == SPINLOCK_ACQUIRED
    assert _execute(runtime, "DISK-READ-CHECKED", 0, 0, 1) == (1, 0)
    assert runtime.spinlocks.owner(2) is None


def test_pathless_checked_flush_completes_as_a_semantic_barrier() -> None:
    storage = HostedStorageService(bytes(2 * SECTOR_SIZE))
    runtime = MegaForthRuntime(storage=storage)
    runtime.memory.fill(0, SECTOR_SIZE, 0xBC)

    assert _execute(runtime, "DISK-WRITE-CHECKED", 0, 1, 1) == (1, 0)
    assert storage.image_bytes[SECTOR_SIZE] == 0xBC
    assert _execute(runtime, "DISK-FLUSH-CHECKED") == (0,)
    assert storage.completion == 2
    assert storage.transferred == 0


def test_flush_writes_only_the_sectors_the_guest_changed(
    tmp_path: Path,
) -> None:
    path = tmp_path / "media.img"
    path.write_bytes(bytes(4 * SECTOR_SIZE))
    storage = HostedStorageService(image_path=path)
    runtime = MegaForthRuntime(storage=storage)
    runtime.memory.fill(0, SECTOR_SIZE, 0xE7)
    assert _execute(runtime, "DISK-WRITE-CHECKED", 0, 1, 1) == (1, 0)
    # Bytes put in sector 3 behind the device's back show that the flush
    # leaves sectors nobody changed alone.
    with path.open("r+b") as stream:
        stream.seek(3 * SECTOR_SIZE)
        stream.write(b"\xEE" * SECTOR_SIZE)

    assert _execute(runtime, "DISK-FLUSH-CHECKED") == (0,)
    assert path.read_bytes() == (
        bytes(SECTOR_SIZE)
        + b"\xE7" * SECTOR_SIZE
        + bytes(SECTOR_SIZE)
        + b"\xEE" * SECTOR_SIZE
    )

    # With nothing written since, a flush writes nothing.
    path.write_bytes(bytes(4 * SECTOR_SIZE))
    assert _execute(runtime, "DISK-FLUSH-CHECKED") == (0,)
    assert path.read_bytes() == bytes(4 * SECTOR_SIZE)


def test_media_attached_from_bytes_is_written_whole_by_the_first_flush(
    tmp_path: Path,
) -> None:
    path = tmp_path / "copy.img"
    path.write_bytes(b"\xEE" * (2 * SECTOR_SIZE))
    storage = HostedStorageService(bytes(SECTOR_SIZE))
    storage.attach(b"\x5A" * (2 * SECTOR_SIZE), image_path=path)
    runtime = MegaForthRuntime(storage=storage)

    assert _execute(runtime, "DISK-FLUSH-CHECKED") == (0,)
    assert path.read_bytes() == b"\x5A" * (2 * SECTOR_SIZE)


def test_media_its_file_holds_is_flushed_by_its_changes_alone(
    tmp_path: Path,
) -> None:
    path = tmp_path / "held.img"
    path.write_bytes(bytes(4 * SECTOR_SIZE))
    storage = HostedStorageService(bytes(SECTOR_SIZE))
    storage.attach(
        path.read_bytes(), image_path=path, file_holds_media=True
    )
    runtime = MegaForthRuntime(storage=storage)
    runtime.memory.fill(0, SECTOR_SIZE, 0x3C)
    assert _execute(runtime, "DISK-WRITE-CHECKED", 0, 2, 1) == (1, 0)
    # The file is taken to hold the medium, so a sector changed behind the
    # device's back stays as it is.
    with path.open("r+b") as stream:
        stream.write(b"\xEE" * SECTOR_SIZE)

    assert _execute(runtime, "DISK-FLUSH-CHECKED") == (0,)
    assert path.read_bytes() == (
        b"\xEE" * SECTOR_SIZE
        + bytes(SECTOR_SIZE)
        + b"\x3C" * SECTOR_SIZE
        + bytes(SECTOR_SIZE)
    )
    with pytest.raises(ValueError, match="needs the file's path"):
        storage.attach(bytes(SECTOR_SIZE), file_holds_media=True)


def test_an_adopted_medium_is_the_buffer_the_guest_writes(
    tmp_path: Path,
) -> None:
    import mmap

    medium = bytearray(2 * SECTOR_SIZE)
    storage = HostedStorageService(bytes(SECTOR_SIZE))
    storage.attach(medium, adopt=True)
    runtime = MegaForthRuntime(storage=storage)
    runtime.memory.fill(0, SECTOR_SIZE, 0x71)
    assert _execute(runtime, "DISK-WRITE-CHECKED", 0, 1, 1) == (1, 0)
    assert medium[SECTOR_SIZE:] == b"\x71" * SECTOR_SIZE

    # A private mapping takes the guest's writes and leaves its file alone.
    path = tmp_path / "mapped.img"
    path.write_bytes(b"\x22" * (2 * SECTOR_SIZE))
    with path.open("rb") as source, mmap.mmap(
        source.fileno(), 0, access=mmap.ACCESS_COPY
    ) as mapped:
        storage.attach(mapped, adopt=True)
        assert _execute(runtime, "DISK-WRITE-CHECKED", 0, 0, 1) == (1, 0)
        assert mapped[:SECTOR_SIZE] == b"\x71" * SECTOR_SIZE
        assert _execute(runtime, "DISK-READ-CHECKED", 4096, 1, 1) == (1, 0)
        assert runtime.memory.read_bytes(4096, SECTOR_SIZE) == (
            b"\x22" * SECTOR_SIZE
        )
        storage.detach()
    assert path.read_bytes() == b"\x22" * (2 * SECTOR_SIZE)

    with pytest.raises(TypeError, match="bytearray or a mapping"):
        storage.attach(bytes(SECTOR_SIZE), adopt=True)
    with pytest.raises(ValueError, match="multiple of"):
        storage.attach(bytearray(SECTOR_SIZE + 1), adopt=True)


def test_generation_guard_rejects_a_swap_at_flush_acceptance(
    tmp_path: Path,
) -> None:
    replacement = bytes((0xD7,)) * SECTOR_SIZE
    replacement_path = tmp_path / "replacement.img"

    class SwapAtFlushAcceptanceStorage(HostedStorageService):
        def _before_guarded_accept(
            self,
            command: int,
            expected_generation: int,
        ) -> None:
            assert command == STORAGE_CMD_FLUSH
            assert expected_generation == self.media_generation
            self.attach(replacement, image_path=replacement_path)

    storage = SwapAtFlushAcceptanceStorage(bytes(SECTOR_SIZE))
    runtime = MegaForthRuntime(storage=storage)
    generation = storage.media_generation

    assert _execute(
        runtime,
        "DISK-FLUSH-GEN-CHECKED",
        generation,
    ) == (STORAGE_RESULT_MEDIA_REMOVED,)
    assert storage.image_bytes == replacement
    assert not replacement_path.exists()
    assert storage.completion == 1
    assert storage.result == STORAGE_RESULT_MEDIA_REMOVED
    assert storage.transferred == 0


def test_flush_failure_reports_a_conservative_partial_result(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    storage = HostedStorageService(bytes(SECTOR_SIZE))
    storage.attach(bytes(SECTOR_SIZE), image_path=tmp_path / "unwritten.img")
    runtime = MegaForthRuntime(storage=storage)

    def fail_open(_path: Path, *_args: object, **_kwargs: object) -> None:
        raise OSError("deterministic flush failure")

    monkeypatch.setattr(Path, "open", fail_open)

    expected = STORAGE_RESULT_FLUSH_FAILURE | STORAGE_RESULT_PARTIAL
    assert _execute(
        runtime,
        "DISK-FLUSH-GEN-CHECKED",
        storage.media_generation,
    ) == (expected,)
    assert storage.result == expected
    assert storage.completion == 1
    assert storage.transferred == 0


def _unit_images() -> tuple[bytes, ...]:
    """One image for each storage unit, each of its own size and content."""
    return tuple(
        b"UNIT%d" % unit.number + bytes((unit.number + 2) * SECTOR_SIZE - 5)
        for unit in STORAGE_UNIT_TABLE
    )


def _runtime_with_every_disk(images: tuple[bytes, ...]) -> MegaForthRuntime:
    """A runtime holding IMAGES, each write-protected where its unit's
    medium is."""
    return MegaForthRuntime(**{
        unit.host_name: HostedStorageService(
            image, write_protected=unit.write_protected,
        )
        for unit, image in zip(STORAGE_UNIT_TABLE, images, strict=True)
    })


def test_unit_words_address_each_of_the_machines_disks() -> None:
    """Every storage unit answers the unit words with its own disk: the boot
    disk, the settings disk, the system disk and the user disk.  The
    settings disk's and the system disk's media are write-protected: they
    read, refuse every write and stay as they were.  The boot disk and the
    user disk take writes.  A unit past the last reads as an empty slot and
    transfers nothing."""
    images = _unit_images()
    runtime = _runtime_with_every_disk(images)
    assert tuple(
        (unit.number, unit.host_name, unit.write_protected)
        for unit in STORAGE_UNIT_TABLE
    ) == (
        (0, "storage", False),
        (1, "settings_storage", True),
        (2, "system_storage", True),
        (3, "user_storage", False),
    )
    assert runtime.storage_units == (
        runtime.storage,
        runtime.settings_storage,
        runtime.system_storage,
        runtime.user_storage,
    )
    assert _execute(runtime, "DISK-UNITS") == (4,)
    assert _execute(runtime, "UNIT-DISK@", 0) == _execute(runtime, "DISK@")

    for unit, image in zip(STORAGE_UNIT_TABLE, images):
        number = unit.number
        service = runtime.storage_units[number]
        generation = service.media_generation
        status, = _execute(runtime, "UNIT-DISK@", number)
        assert status & STORAGE_STATUS_PRESENT
        assert bool(status & STORAGE_STATUS_WRITE_PROTECTED) is unit.write_protected
        assert _execute(runtime, "UNIT-DISK-SECTORS", number) == (number + 2,)
        assert _execute(runtime, "UNIT-DISK-CAPS", number) == (STORAGE_CAPS,)
        assert _execute(runtime, "UNIT-DISK-MEDIA-GEN", number) == (generation,)

        assert _execute(
            runtime, "UNIT-DISK-READ-GEN-CHECKED", 1, 0, 1, generation, number,
        ) == (1, 0)
        assert runtime.memory.read_bytes(1, 5) == b"UNIT%d" % number
        written = _execute(
            runtime, "UNIT-DISK-WRITE-GEN-CHECKED", 1, 1, 1, generation, number,
        )
        if unit.write_protected:
            assert written == (0, STORAGE_RESULT_WRITE_PROTECTED)
            assert service.image_bytes == image
        else:
            assert written == (1, 0)
            assert service.image_bytes == (
                image[:SECTOR_SIZE]
                + image[:SECTOR_SIZE]
                + image[2 * SECTOR_SIZE:]
            )
        assert _execute(
            runtime, "UNIT-DISK-FLUSH-GEN-CHECKED", generation, number,
        ) == (0,)
        # A stale generation reaches no unit's medium.
        assert _execute(
            runtime, "UNIT-DISK-READ-GEN-CHECKED", 1, 0, 1, generation + 1,
            number,
        ) == (0, STORAGE_RESULT_MEDIA_REMOVED)

    for absent in (len(STORAGE_UNIT_TABLE), len(STORAGE_UNIT_TABLE) + 1, MASK64):
        for name in ("UNIT-DISK@", "UNIT-DISK-SECTORS", "UNIT-DISK-MEDIA-GEN",
                     "UNIT-DISK-CAPS"):
            assert _execute(runtime, name, absent) == (0,)
        for name in ("UNIT-DISK-READ-GEN-CHECKED", "UNIT-DISK-WRITE-GEN-CHECKED"):
            assert _execute(runtime, name, 1, 0, 1, 1, absent) == (
                0, STORAGE_RESULT_NO_MEDIA,
            )
        assert _execute(runtime, "UNIT-DISK-FLUSH-GEN-CHECKED", 1, absent) == (
            STORAGE_RESULT_NO_MEDIA,
        )


def test_each_unit_reaches_only_its_own_disk() -> None:
    """A write through one unit changes that unit's disk and no other."""
    images = _unit_images()
    for unit in STORAGE_UNIT_TABLE:
        if unit.write_protected:
            continue
        runtime = _runtime_with_every_disk(images)
        runtime.memory.write_bytes(1, b"\xC3" * SECTOR_SIZE)
        assert _execute(
            runtime, "UNIT-DISK-WRITE-GEN-CHECKED", 1, 0, 1,
            runtime.storage_units[unit.number].media_generation, unit.number,
        ) == (1, 0)
        for other, image in zip(STORAGE_UNIT_TABLE, images):
            assert (
                runtime.storage_units[other.number].image_bytes != image
            ) is (other is unit)


def test_a_unit_without_a_disk_holds_no_medium() -> None:
    runtime = MegaForthRuntime()
    for unit in STORAGE_UNIT_TABLE:
        number = unit.number
        assert _execute(runtime, "UNIT-DISK@", number) == (0,)
        assert _execute(runtime, "UNIT-DISK-SECTORS", number) == (0,)
        assert _execute(runtime, "UNIT-DISK-MEDIA-GEN", number) == (0,)
        assert _execute(runtime, "UNIT-DISK-CAPS", number) == (STORAGE_CAPS,)
        for name in ("UNIT-DISK-READ-GEN-CHECKED", "UNIT-DISK-WRITE-GEN-CHECKED"):
            assert _execute(runtime, name, 0, 0, 1, 0, number) == (
                0, STORAGE_RESULT_NO_MEDIA,
            )
        assert _execute(runtime, "UNIT-DISK-FLUSH-GEN-CHECKED", 0, number) == (
            STORAGE_RESULT_NO_MEDIA,
        )


def test_a_runtime_takes_each_units_disk_by_name_and_claims_it() -> None:
    """Each unit's argument takes that unit's disk, and nothing else may
    take it: one service cannot be two units' disk, nor another runtime's."""
    for unit in STORAGE_UNIT_TABLE:
        service = HostedStorageService(bytes(SECTOR_SIZE))
        runtime = MegaForthRuntime(**{unit.host_name: service})
        assert runtime.storage_units[unit.number] is service
        assert getattr(runtime, unit.host_name) is service
        assert [
            other.status & STORAGE_STATUS_PRESENT
            for other in runtime.storage_units
        ].count(STORAGE_STATUS_PRESENT) == 1
        with pytest.raises(ValueError, match="already owned"):
            MegaForthRuntime(**{unit.host_name: service})
        with pytest.raises(TypeError, match=f"{unit.host_name} must be"):
            MegaForthRuntime(**{unit.host_name: object()})
    shared = HostedStorageService(bytes(SECTOR_SIZE))
    with pytest.raises(ValueError, match="already owned"):
        MegaForthRuntime(system_storage=shared, user_storage=shared)


def test_unit_words_change_nothing_on_too_short_a_stack() -> None:
    runtime = MegaForthRuntime(storage=HostedStorageService(bytes(SECTOR_SIZE)))
    observed: list[tuple[int, ...]] = []
    runtime.define_primitive(
        "_PROBE",
        lambda ctx: (ctx.data.pop(), observed.append(ctx.data.snapshot())) and None,
    )
    runtime.evaluate(b"' _PROBE FAULT-XT!")
    context = runtime.main_context
    for name, depth in (("UNIT-DISK-READ-GEN-CHECKED", 4),
                        ("UNIT-DISK-WRITE-GEN-CHECKED", 4),
                        ("UNIT-DISK-FLUSH-GEN-CHECKED", 1)):
        observed.clear()
        for value in range(depth):
            context.data.push(9 - value)
        with pytest.raises(ForthAbort, match="data stack underflow"):
            runtime.execute(name)
        assert b"*** DATA STACK UNDERFLOW @" in runtime.drain_uart_output()
        assert observed == [tuple(9 - value for value in range(depth))]
        assert context.data.snapshot() == ()
