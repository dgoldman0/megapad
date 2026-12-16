# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Contiguous unchanged-source acceptance for KDOS external memory."""

from __future__ import annotations

import hashlib
import random
from pathlib import Path

import pytest

from shared.cells import MASK64, TRUE
from simulator.errors import ForthAbort
from simulator.memory import BANK0_DEFAULT_SIZE, EXTERNAL_BASE, MMIO_BASE
from simulator.platform import (
    SYSINFO_EXTERNAL_BASE,
    SYSINFO_EXTERNAL_SIZE,
    create_address_space,
)
from simulator.runtime import MegaForthRuntime, YieldedExecution
from simulator.spinlocks import HostedSpinlockBank, SPINLOCK_ACQUIRED
from tests.simulator.test_kdos_aes import (
    KDOS_GIT_BLOB,
    MEGAPAD_REVISION,
    _git_blob_id,
)
from tests.simulator.test_kdos_hbw import _load_hbw
from tests.simulator.test_kdos_x25519 import _execute


REPOSITORY_ROOT = Path(__file__).resolve().parents[2]
KDOS_SOURCE = REPOSITORY_ROOT / "kdos.f"
FIXTURE = Path(__file__).with_name("fixtures") / "kdos-xmem-2182-2620.f"

FIRST_LINE = 2182
LAST_LINE = 2620
SLICE_SHA256 = (
    "ce3ba72052ff6d658bd356e14e8f4d31168692bd026a26098516108c59e3eb94"
)
SLICE_GIT_BLOB = "3793d24ade139c4e5eb028fd72a03b26b2a480ad"
DEFINITIONS = (
    b"XMEM-HERE",
    b"XMEM-LIMIT",
    b"XMEM-INIT-DONE",
    b"XMEM-FLOOR",
    b"XMEM-FL",
    b"FL-PREV",
    b"FL-CURR",
    b"FL-NEED",
    b"FL-PPREV",
    b"FL-MASK",
    b"HEAP-LOCK",
    b"_XMEM-ACQUIRE",
    b"_XMEM-RELEASE",
    b"(_XMEM-FREE-SPAN-CHECK)",
    b"_XMEM-FREE-SPAN-CHECK",
    b"_XMEM-NORMALIZE-SIZE",
    b"(XMEM-FL-SEEK)",
    b"_XMEM-FL-CELL",
    b"(XMEM-FL-JOIN)",
    b"(XMEM-FL-LINK)",
    b"(XMEM-FL-INSERT)",
    b"XMEM-FREE-BLOCK",
    b"_XMEM-FL-REPLACE",
    b"_XMEM-FL-CARVE",
    b"(XMEM-FL-FIND)",
    b"XMEM?",
    b"XMEM-INIT",
    b"(XMEM-ALLOT)",
    b"XMEM-ALLOT?",
    b"XMEM-ALLOT-ALIGNED?",
    b"_XMEM-ALLOT-CHECK",
    b"XMEM-ALLOT-ALIGNED",
    b"XMEM-ALLOT",
    b"ALLOCATE",
    b"FREE",
    b"_RS-OLD",
    b"RESIZE",
    b"DMA-ALLOCATE",
    b"DMA-FREE",
    b"DMA-RESIZE",
    b"(XMEM-RESET)",
    b"XMEM-RESET",
    b"XMEM-FLOOR-RAISE",
    b"XMEM-FREE",
    b".XMEM",
    b"XBUF",
)
BIOS_WORDS = (b"EXT-MEM-BASE", b"EXT-MEM-SIZE", b"NIP", b"TUCK", b"SPIN@", b"SPIN!")

CANONICAL_EXTERNAL_SIZE = 128 * (1 << 20)


def _verified_slice() -> bytes:
    source = FIXTURE.read_bytes()
    assert len(source) == 19_654
    assert source.count(b"\n") == LAST_LINE - FIRST_LINE + 1
    assert hashlib.sha256(source).hexdigest() == SLICE_SHA256
    assert _git_blob_id(source) == SLICE_GIT_BLOB

    complete_kdos = KDOS_SOURCE.read_bytes()
    assert _git_blob_id(complete_kdos) == KDOS_GIT_BLOB
    lines = complete_kdos.splitlines(keepends=True)
    assert lines[FIRST_LINE - 2] == b"\n"
    assert source == b"".join(lines[FIRST_LINE - 1 : LAST_LINE])
    assert lines[LAST_LINE] == b"\n"
    return source


def _evaluate_xmem(runtime: MegaForthRuntime) -> MegaForthRuntime:
    result = runtime.evaluate(
        _verified_slice(),
        source_name=f"kdos.f@{MEGAPAD_REVISION}:{FIRST_LINE}-{LAST_LINE}",
    )
    assert tuple(word.name for word in result.definitions) == DEFINITIONS
    assert runtime.main_context.data.snapshot() == ()
    assert runtime.main_context.returns.snapshot() == ()
    return runtime


def _load_xmem(runtime: MegaForthRuntime | None = None) -> MegaForthRuntime:
    if runtime is None:
        runtime = MegaForthRuntime(
            memory=create_address_space(
                external_size=CANONICAL_EXTERNAL_SIZE
            )
        )
    return _evaluate_xmem(_load_hbw(runtime))


@pytest.fixture
def loaded_xmem() -> MegaForthRuntime:
    return _load_xmem()


def _body(runtime: MegaForthRuntime, name: str) -> int:
    word = runtime.find(name)
    assert word is not None
    return word.body_address


def _pointer(runtime: MegaForthRuntime, name: str) -> int:
    return runtime.memory.read64(_body(runtime, name))


def _small_xmem(size: int = 0x200) -> MegaForthRuntime:
    return _load_xmem(
        MegaForthRuntime(memory=create_address_space(external_size=size))
    )


HEAP_LOCK = 3


def _expect_abort(
    runtime: MegaForthRuntime,
    name: str,
    output: bytes,
    *inputs: int,
) -> None:
    context = runtime.main_context
    assert context.data.snapshot() == ()
    for value in inputs:
        context.data.push(value)
    with pytest.raises(ForthAbort, match='Forth ABORT"'):
        runtime.execute(name, step_budget=250_000)
    assert runtime.drain_uart_output() == output
    assert context.data.snapshot() == ()
    assert context.returns.snapshot() == ()
    # Every refusal leaves the allocator's lock free.
    assert runtime.spinlocks.owner(HEAP_LOCK) is None


def _free_list(runtime: MegaForthRuntime) -> list[tuple[int, int]]:
    """The free list's blocks, (address, size), in list order."""

    blocks = []
    node = _pointer(runtime, "XMEM-FL")
    while node:
        blocks.append((node, runtime.memory.read64(node)))
        node = runtime.memory.read64(node + 8)
        assert len(blocks) <= 4_096
    return blocks


def test_xmem_slice_is_exact_and_initializes_complete_ledger(
    loaded_xmem: MegaForthRuntime,
) -> None:
    assert len(DEFINITIONS) == 46
    for name in DEFINITIONS + BIOS_WORDS:
        assert loaded_xmem.find(name) is not None

    assert _execute(loaded_xmem, "XMEM?") == (TRUE,)
    assert _pointer(loaded_xmem, "XMEM-HERE") == EXTERNAL_BASE
    assert _pointer(loaded_xmem, "XMEM-LIMIT") == (
        EXTERNAL_BASE + CANONICAL_EXTERNAL_SIZE
    )
    assert _pointer(loaded_xmem, "XMEM-INIT-DONE") == 1
    assert _pointer(loaded_xmem, "XMEM-FL") == 0
    assert _pointer(loaded_xmem, "XMEM-FLOOR") == 0
    assert _execute(loaded_xmem, "XMEM-FREE") == (CANONICAL_EXTERNAL_SIZE,)
    assert loaded_xmem.uart_output == b""


def test_external_bios_words_read_bound_sysinfo_and_stack_primitives() -> None:
    external_size = 0x12_340
    runtime = MegaForthRuntime(
        memory=create_address_space(external_size=external_size)
    )

    assert (
        runtime.memory.read64(MMIO_BASE + SYSINFO_EXTERNAL_BASE)
        == EXTERNAL_BASE
    )
    assert (
        runtime.memory.read64(MMIO_BASE + SYSINFO_EXTERNAL_SIZE)
        == external_size
    )
    assert _execute(runtime, "EXT-MEM-BASE") == (EXTERNAL_BASE,)
    assert _execute(runtime, "EXT-MEM-SIZE") == (external_size,)
    assert _execute(runtime, "NIP", 0x11, 0x22) == (0x22,)
    assert _execute(runtime, "TUCK", 0x11, 0x22) == (0x22, 0x11, 0x22)


def test_xmem_checked_bump_allocation_normalizes_and_fails_atomically() -> None:
    runtime = _small_xmem(128)

    assert _execute(runtime, "XMEM-ALLOT", 1) == (EXTERNAL_BASE,)
    assert _pointer(runtime, "XMEM-HERE") == EXTERNAL_BASE + 16
    assert _execute(runtime, "XMEM-ALLOT?", 17) == (EXTERNAL_BASE + 16, 0)
    assert _pointer(runtime, "XMEM-HERE") == EXTERNAL_BASE + 48
    assert _execute(runtime, "XMEM-ALLOT?", 80) == (EXTERNAL_BASE + 48, 0)
    assert _pointer(runtime, "XMEM-HERE") == EXTERNAL_BASE + 128

    before = _pointer(runtime, "XMEM-HERE")
    for request in (0, MASK64, 129):
        assert _execute(runtime, "XMEM-ALLOT?", request) == (0, MASK64)
        assert _pointer(runtime, "XMEM-HERE") == before

    _expect_abort(runtime, "XMEM-ALLOT", b"Invalid ext mem size", 0)
    _expect_abort(runtime, "XMEM-ALLOT", b"Ext mem overflow", 129)
    assert _pointer(runtime, "XMEM-HERE") == before


def test_xmem_free_list_is_address_ordered_first_fit_and_splits_recyclable_tails() -> None:
    runtime = _small_xmem()
    first = _execute(runtime, "XMEM-ALLOT", 64)[0]
    assert _execute(runtime, "XMEM-ALLOT", 16) == (first + 64,)
    second = _execute(runtime, "XMEM-ALLOT", 32)[0]
    assert _execute(runtime, "XMEM-ALLOT", 16) == (EXTERNAL_BASE + 112,)
    top = EXTERNAL_BASE + 128

    # Freed highest first, the blocks are still listed lowest first.
    assert _execute(runtime, "XMEM-FREE-BLOCK", second, 32) == ()
    assert _execute(runtime, "XMEM-FREE-BLOCK", first, 64) == ()
    assert _free_list(runtime) == [(first, 64), (second, 32)]

    # The first block that fits is the lowest, and its tail stays listed in
    # its place.
    assert _execute(runtime, "XMEM-ALLOT", 48) == (first,)
    tail = first + 48
    assert _free_list(runtime) == [(tail, 16), (second, 32)]
    assert _execute(runtime, "XMEM-ALLOT", 32) == (second,)
    assert _free_list(runtime) == [(tail, 16)]
    assert _pointer(runtime, "XMEM-HERE") == top
    assert _execute(runtime, "XMEM-FREE") == (0x200 - 128,)


def test_xmem_free_joins_the_free_blocks_on_either_side() -> None:
    runtime = _small_xmem()
    a, b, c, d, e, f = (_execute(runtime, "XMEM-ALLOT", 32)[0] for _ in range(6))
    assert (b, c, d, e, f) == (a + 32, a + 64, a + 96, a + 128, a + 160)

    assert _execute(runtime, "XMEM-FREE-BLOCK", b, 32) == ()
    # c starts where b ends, so b takes it in ...
    assert _execute(runtime, "XMEM-FREE-BLOCK", c, 17) == ()
    assert _free_list(runtime) == [(b, 64)]
    # ... and a ends where b starts, so a takes both.
    assert _execute(runtime, "XMEM-FREE-BLOCK", a, 25) == ()
    assert _free_list(runtime) == [(a, 96)]
    # e stays apart while d is live; d then joins the blocks on both sides.
    assert _execute(runtime, "XMEM-FREE-BLOCK", e, 32) == ()
    assert _free_list(runtime) == [(a, 96), (e, 32)]
    assert _execute(runtime, "XMEM-FREE-BLOCK", d, 32) == ()
    assert _free_list(runtime) == [(a, 160)]

    # One request now takes all five blocks.
    assert _execute(runtime, "XMEM-ALLOT", 160) == (a,)
    assert _free_list(runtime) == []
    assert _pointer(runtime, "XMEM-HERE") == f + 32


def test_xmem_free_validation_preflights_before_guest_memory_writes() -> None:
    runtime = _small_xmem(128)
    assert _execute(runtime, "XMEM-ALLOT", 64) == (EXTERNAL_BASE,)
    runtime.memory.fill(EXTERNAL_BASE, 64, 0xA5)

    failures = (
        (EXTERNAL_BASE, 0, b"XMEM-FREE: block too small"),
        (EXTERNAL_BASE - 16, 16, b"XMEM-FREE: addr below base"),
        (EXTERNAL_BASE + 128, 16, b"XMEM-FREE: exceeds limit"),
        (EXTERNAL_BASE + 113, 1, b"XMEM-FREE: exceeds limit"),
        (EXTERNAL_BASE + 49, 1, b"XMEM-FREE: misaligned"),
        (EXTERNAL_BASE + 8, 16, b"XMEM-FREE: misaligned"),
        (EXTERNAL_BASE + 48, 32, b"XMEM-FREE: above XMEM-HERE"),
        (EXTERNAL_BASE + 64, 16, b"XMEM-FREE: above XMEM-HERE"),
    )
    for address, size, message in failures:
        _expect_abort(runtime, "XMEM-FREE-BLOCK", message, address, size)
        assert _pointer(runtime, "XMEM-FL") == 0
        assert runtime.memory.read_bytes(EXTERNAL_BASE, 64) == bytes([0xA5] * 64)


def test_xmem_free_refuses_spans_that_overlap_a_free_block() -> None:
    runtime = _small_xmem()
    a, b, c, d, e = (_execute(runtime, "XMEM-ALLOT", 32)[0] for _ in range(5))
    for block in (a, b, d):
        assert _execute(runtime, "XMEM-FREE-BLOCK", block, 32) == ()
    listed = [(a, 64), (d, 32)]
    assert _free_list(runtime) == listed
    runtime.memory.fill(c, 32, 0xA5)
    before = runtime.memory.read_bytes(a, 160)

    for address, size in (
        (a, 32),        # the first block again
        (b, 32),        # the second again, now part of the first's block
        (a + 16, 16),   # a span inside a free block
        (c - 16, 32),   # a span that reaches down into the block below
        (c + 16, 32),   # a span that reaches up into the block above
        (c, 64),        # a span that covers the block above
    ):
        _expect_abort(
            runtime,
            "XMEM-FREE-BLOCK",
            b"XMEM-FREE: overlaps a free block",
            address,
            size,
        )
        assert _free_list(runtime) == listed
        assert runtime.memory.read_bytes(a, 160) == before

    # The live block between them still returns, joining both.
    assert _execute(runtime, "XMEM-FREE-BLOCK", c, 32) == ()
    assert _free_list(runtime) == [(a, 128)]
    assert _pointer(runtime, "XMEM-HERE") == e + 32


def test_public_xmem_double_free_is_refused() -> None:
    runtime = _small_xmem(128)
    address, status = _execute(runtime, "ALLOCATE", 1)
    assert status == 0
    assert _execute(runtime, "ALLOCATE", 1) == (EXTERNAL_BASE + 40, 0)

    assert _execute(runtime, "FREE", address) == ()
    assert _free_list(runtime) == [(EXTERNAL_BASE, 32)]

    _expect_abort(runtime, "FREE", b"XMEM-FREE: overlaps a free block", address)
    assert _free_list(runtime) == [(EXTERNAL_BASE, 32)]
    assert runtime.memory.read64(EXTERNAL_BASE + 8) == 0


def test_public_allocate_free_and_resize_use_xmem_prefix_and_preserve_data() -> None:
    runtime = _small_xmem(0x200)
    address, status = _execute(runtime, "ALLOCATE", 20)
    assert status == 0
    assert address == EXTERNAL_BASE + 8
    assert runtime.memory.read64(EXTERNAL_BASE) == 32
    assert _pointer(runtime, "XMEM-HERE") == EXTERNAL_BASE + 32

    payload = bytes(range(24))
    runtime.memory.write_bytes(address, payload)
    resized, status = _execute(runtime, "RESIZE", address, 40)
    assert status == 0
    assert resized == EXTERNAL_BASE + 40
    assert runtime.memory.read64(EXTERNAL_BASE + 32) == 48
    assert runtime.memory.read_bytes(resized, 24) == payload
    assert _pointer(runtime, "XMEM-HERE") == EXTERNAL_BASE + 80
    assert _pointer(runtime, "XMEM-FL") == EXTERNAL_BASE
    assert runtime.memory.read64(EXTERNAL_BASE) == 32

    # The freed copy joins the old block below it, and the joined block ends
    # at XMEM-HERE, so it goes back and the next request starts at the base.
    assert _execute(runtime, "FREE", resized) == ()
    assert _pointer(runtime, "XMEM-HERE") == EXTERNAL_BASE
    assert _pointer(runtime, "XMEM-FL") == 0
    recycled, status = _execute(runtime, "ALLOCATE", 1)
    assert (recycled, status) == (EXTERNAL_BASE + 8, 0)


def test_xmem_resize_oom_returns_original_address_without_mutation() -> None:
    runtime = _small_xmem(64)
    address, status = _execute(runtime, "ALLOCATE", 20)
    assert status == 0
    payload = bytes(range(24))
    runtime.memory.write_bytes(address, payload)
    here = _pointer(runtime, "XMEM-HERE")

    assert _execute(runtime, "RESIZE", address, 64) == (address, MASK64)
    assert _pointer(runtime, "XMEM-HERE") == here
    assert runtime.memory.read_bytes(address, len(payload)) == payload
    assert _pointer(runtime, "XMEM-FL") == 0


def test_mixed_size_free_and_retake_cycles_keep_xmem_here_flat() -> None:
    runtime = _load_xmem()
    sizes = (40, 16, 200, 24, 96, 520, 8, 72)
    order = (3, 0, 6, 2, 7, 1, 5, 4)
    marks = []
    for _ in range(10):
        blocks = []
        for size in sizes:
            address, status = _execute(runtime, "ALLOCATE", size)
            assert status == 0
            blocks.append(address)
        for index in order:
            assert _execute(runtime, "FREE", blocks[index]) == ()
        marks.append(_pointer(runtime, "XMEM-HERE"))
        assert _free_list(runtime) == []
    assert marks == [EXTERNAL_BASE] * 10


def test_a_freed_block_at_xmem_here_lowers_it_with_its_free_neighbours() -> None:
    runtime = _small_xmem()
    a, b, c, d = (_execute(runtime, "XMEM-ALLOT", 32)[0] for _ in range(4))
    assert _pointer(runtime, "XMEM-HERE") == d + 32

    assert _execute(runtime, "XMEM-FREE-BLOCK", a, 32) == ()
    assert _execute(runtime, "XMEM-FREE-BLOCK", c, 32) == ()
    assert _free_list(runtime) == [(a, 32), (c, 32)]
    # d ends at XMEM-HERE, so it goes back, and takes c, which ends where d
    # starts, with it.
    assert _execute(runtime, "XMEM-FREE-BLOCK", d, 32) == ()
    assert _pointer(runtime, "XMEM-HERE") == c
    assert _free_list(runtime) == [(a, 32)]
    assert runtime.memory.read64(a + 8) == 0
    # b now ends at XMEM-HERE too, and a joins it on the way back.
    assert _execute(runtime, "XMEM-FREE-BLOCK", b, 32) == ()
    assert _pointer(runtime, "XMEM-HERE") == EXTERNAL_BASE
    assert _free_list(runtime) == []
    assert _execute(runtime, "XMEM-FREE") == (0x200,)

    # A block given back is no longer owned, so a second free is refused.
    _expect_abort(runtime, "XMEM-FREE-BLOCK", b"XMEM-FREE: above XMEM-HERE", d, 32)
    assert _pointer(runtime, "XMEM-HERE") == EXTERNAL_BASE
    assert _execute(runtime, "XMEM-ALLOT", 128) == (EXTERNAL_BASE,)


def test_a_freed_top_block_goes_back_no_lower_than_the_floor() -> None:
    runtime = _small_xmem(256)
    below = _execute(runtime, "XMEM-ALLOT", 32)[0]
    runtime.evaluate(b"XMEM-HERE @ XMEM-FLOOR !\n", source_name="floor")
    floor = below + 32
    assert _pointer(runtime, "XMEM-FLOOR") == floor

    # A block wholly below the floor stays listed though it ends at XMEM-HERE.
    assert _execute(runtime, "XMEM-FREE-BLOCK", below, 32) == ()
    assert _pointer(runtime, "XMEM-HERE") == floor
    assert _free_list(runtime) == [(below, 32)]

    # A block above the floor joins it, and the joined block goes back only
    # as far as the floor; the part below stays listed.
    assert _execute(runtime, "XMEM-ALLOT", 64) == (floor,)
    assert _free_list(runtime) == [(below, 32)]
    assert _execute(runtime, "XMEM-FREE-BLOCK", floor, 64) == ()
    assert _pointer(runtime, "XMEM-HERE") == floor
    assert _free_list(runtime) == [(below, 32)]
    assert _execute(runtime, "XMEM-FREE") == (256 - 32,)


def test_random_frees_keep_free_and_live_blocks_tiling_the_allocated_span() -> None:
    """Seeded random XMEM-ALLOT?, XMEM-ALLOT-ALIGNED?, XMEM-FREE-BLOCK,
    ALLOCATE and FREE: after every step the list is in address order, no two
    listed blocks touch, and the listed and the live blocks cover
    [EXT-MEM-BASE, XMEM-HERE) exactly once.  Aligned requests are taken both
    from listed blocks, whose parts below and past them stay listed, and
    from the tail, whose bytes below the boundary are listed."""

    rng = random.Random(20261206)
    runtime = _small_xmem(1 << 16)
    live: dict[int, int] = {}
    public: dict[int, int] = {}
    aligned_from = {"list": 0, "tail": 0}
    for step in range(300):
        if live and rng.random() < 0.45:
            block = rng.choice(sorted(live))
            pointer = next((p for p, b in public.items() if b == block), None)
            if pointer is None:
                # Any size that normalizes to the block's span returns it.
                size = live[block] - rng.randrange(0, 16)
                assert _execute(runtime, "XMEM-FREE-BLOCK", block, size) == ()
            else:
                assert _execute(runtime, "FREE", pointer) == ()
                del public[pointer]
            del live[block]
        else:
            request = rng.choice((1, 8, 16, 17, 24, 40, 64, 100, 256, 1000))
            kind = rng.random()
            if kind < 0.25:
                align = rng.choice((32, 64, 128, 256))
                here = _pointer(runtime, "XMEM-HERE")
                block, status = _execute(
                    runtime, "XMEM-ALLOT-ALIGNED?", request, align
                )
                if status:
                    continue
                assert block % align == 0, step
                aligned_from["list" if block < here else "tail"] += 1
                live[block] = (request + 15) & -16
            elif kind < 0.6:
                block, status = _execute(runtime, "XMEM-ALLOT?", request)
                if status:
                    continue
                live[block] = (request + 15) & -16
            else:
                pointer, status = _execute(runtime, "ALLOCATE", request)
                if status:
                    continue
                block = pointer - 8
                live[block] = (runtime.memory.read64(block) + 15) & -16
                public[pointer] = block
        listed = _free_list(runtime)
        for (low, size), (high, _) in zip(listed, listed[1:]):
            assert low + size < high, step
        here = EXTERNAL_BASE
        for block, size in sorted(listed + list(live.items())):
            assert block == here, step
            here = block + size
        assert here == _pointer(runtime, "XMEM-HERE"), step
    assert aligned_from["list"] and aligned_from["tail"], aligned_from


def test_dma_allocation_stays_in_bank0_when_public_heap_routes_to_xmem() -> None:
    runtime = _small_xmem()

    ordinary, ordinary_status = _execute(runtime, "ALLOCATE", 32)
    dma, dma_status = _execute(runtime, "DMA-ALLOCATE", 32)
    assert ordinary_status == dma_status == 0
    assert ordinary >= EXTERNAL_BASE
    assert 0 < dma < BANK0_DEFAULT_SIZE

    assert _execute(runtime, "DMA-FREE", dma) == ()
    assert _execute(runtime, "FREE", ordinary) == ()


def test_xbuf_sets_reset_floor_and_reset_reclaims_without_wiping() -> None:
    runtime = _small_xmem(256)
    result = runtime.evaluate(b"64 XBUF PERSIST\n", source_name="xbuf-test")
    assert tuple(word.name for word in result.definitions) == (b"PERSIST",)
    assert _execute(runtime, "PERSIST") == (EXTERNAL_BASE,)
    assert _pointer(runtime, "XMEM-HERE") == EXTERNAL_BASE + 64
    assert _pointer(runtime, "XMEM-FLOOR") == EXTERNAL_BASE + 64

    temporary = _execute(runtime, "XMEM-ALLOT", 32)[0]
    assert _execute(runtime, "XMEM-ALLOT", 32) == (temporary + 32,)
    runtime.memory.write_bytes(temporary + 16, b"stale tail bytes")
    assert _execute(runtime, "XMEM-FREE-BLOCK", temporary, 32) == ()
    assert _pointer(runtime, "XMEM-FL") == temporary
    assert _pointer(runtime, "XMEM-HERE") == EXTERNAL_BASE + 128

    assert _execute(runtime, "XMEM-RESET") == ()
    assert _pointer(runtime, "XMEM-HERE") == EXTERNAL_BASE + 64
    assert _pointer(runtime, "XMEM-FL") == 0
    assert _execute(runtime, "XMEM-FREE") == (192,)
    assert runtime.memory.read_bytes(temporary + 16, 16) == b"stale tail bytes"


def test_xmem_reset_keeps_the_free_blocks_below_the_floor() -> None:
    # With no floor set, the reset returns everything to the base.
    runtime = _small_xmem()
    first = _execute(runtime, "XMEM-ALLOT", 32)[0]
    assert _execute(runtime, "XMEM-ALLOT", 32) == (first + 32,)
    assert _execute(runtime, "XMEM-FREE-BLOCK", first, 32) == ()
    assert _free_list(runtime) == [(first, 32)]
    assert _execute(runtime, "XMEM-RESET") == ()
    assert _pointer(runtime, "XMEM-HERE") == EXTERNAL_BASE
    assert _free_list(runtime) == []

    # Four blocks below the floor and four above it.
    runtime = _small_xmem()
    blocks = [_execute(runtime, "XMEM-ALLOT", 32)[0] for _ in range(4)]
    runtime.evaluate(b"XMEM-HERE @ XMEM-FLOOR !\n", source_name="floor")
    blocks += [_execute(runtime, "XMEM-ALLOT", 32)[0] for _ in range(4)]
    assert blocks == [EXTERNAL_BASE + 32 * k for k in range(8)]
    floor = blocks[4]
    assert _pointer(runtime, "XMEM-FLOOR") == floor
    for block in (blocks[0], blocks[3], blocks[4], blocks[6]):
        assert _execute(runtime, "XMEM-FREE-BLOCK", block, 32) == ()
    # The fourth block joins the fifth, so one free block reaches past the
    # floor.
    assert _free_list(runtime) == [
        (blocks[0], 32),
        (blocks[3], 64),
        (blocks[6], 32),
    ]

    assert _execute(runtime, "XMEM-RESET") == ()
    assert _pointer(runtime, "XMEM-HERE") == floor
    # The free blocks below the floor stay listed, the joined one with only
    # its part below; the block above goes back with the span the reset
    # reclaims.
    assert _free_list(runtime) == [(blocks[0], 32), (blocks[3], 32)]
    assert runtime.memory.read64(blocks[3] + 8) == 0
    assert _execute(runtime, "XMEM-FREE") == (0x200 - 128,)

    # They serve the next requests before the tail does.
    assert _execute(runtime, "XMEM-ALLOT", 32) == (blocks[0],)
    assert _execute(runtime, "XMEM-ALLOT", 32) == (blocks[3],)
    assert _execute(runtime, "XMEM-ALLOT", 32) == (floor,)
    assert _free_list(runtime) == []


def test_floor_raise_waits_for_heap_lock_before_it_reads_xmem_here() -> None:
    runtime = _small_xmem()
    below, top = (_execute(runtime, "XMEM-ALLOT", 32)[0] for _ in range(2))
    assert below == EXTERNAL_BASE
    runtime.spinlocks = HostedSpinlockBank(core_count=2)
    assert runtime.spinlocks.acquire(HEAP_LOCK, 1) == SPINLOCK_ACQUIRED

    # While core 1 holds the allocator's lock, XMEM-FLOOR-RAISE on core 0
    # waits in _XMEM-ACQUIRE before it has read XMEM-HERE or written the
    # floor.
    waiting = runtime.run_until_blocked(
        "XMEM-FLOOR-RAISE",
        quantum_steps=5_000,
        step_budget=250_000,
    )
    assert isinstance(waiting, YieldedExecution)
    assert [
        runtime.dictionary.resolve(xt).name
        for xt in runtime.suspended_call_chain()
    ] == [b"_XMEM-ACQUIRE", b"XMEM-FLOOR-RAISE"]
    assert _pointer(runtime, "XMEM-FLOOR") == 0
    assert runtime.spinlocks.owner(HEAP_LOCK) == 1
    runtime.cancel_suspension(waiting.suspension)
    runtime.main_context.data.clear()

    # Once a free has given the top block back and the lock is free, the
    # floor rises to the lowered XMEM-HERE, not above it, so a reset leaves
    # XMEM-HERE where the free put it.
    runtime.spinlocks.release(HEAP_LOCK, 1)
    assert _execute(runtime, "XMEM-FREE-BLOCK", top, 32) == ()
    assert _pointer(runtime, "XMEM-HERE") == top
    assert _execute(runtime, "XMEM-FLOOR-RAISE") == ()
    assert _pointer(runtime, "XMEM-FLOOR") == top
    assert runtime.spinlocks.owner(HEAP_LOCK) is None
    assert _execute(runtime, "XMEM-RESET") == ()
    assert _pointer(runtime, "XMEM-HERE") == top
    assert _free_list(runtime) == []


def test_absent_xmem_routes_public_allocation_and_xbuf_to_bank0() -> None:
    runtime = _load_xmem(
        MegaForthRuntime(memory=create_address_space(external_size=0))
    )

    assert _execute(runtime, "EXT-MEM-BASE") == (0,)
    assert _execute(runtime, "EXT-MEM-SIZE") == (0,)
    assert _execute(runtime, "XMEM?") == (0,)
    assert _pointer(runtime, "XMEM-HERE") == 0
    assert _pointer(runtime, "XMEM-LIMIT") == 0
    assert _execute(runtime, "XMEM-ALLOT?", 1) == (0, MASK64)
    assert _execute(runtime, "XMEM-ALLOT?", 0) == (0, MASK64)
    assert _execute(runtime, "XMEM-ALLOT-ALIGNED?", 64, 64) == (0, MASK64)
    assert _execute(runtime, "XMEM-FREE") == (0,)
    _expect_abort(runtime, "XMEM-ALLOT", b"No external memory", 1)
    _expect_abort(runtime, "XMEM-ALLOT", b"No external memory", 0)
    _expect_abort(runtime, "XMEM-ALLOT-ALIGNED", b"No external memory", 64, 64)

    allocated, status = _execute(runtime, "ALLOCATE", 24)
    assert status == 0
    assert 0 < allocated < BANK0_DEFAULT_SIZE
    assert _execute(runtime, "FREE", allocated) == ()

    before = runtime.dictionary.here
    result = runtime.evaluate(b"32 XBUF LOCAL-BUF\n", source_name="xbuf-bank0")
    assert tuple(word.name for word in result.definitions) == (b"LOCAL-BUF",)
    local = runtime.find("LOCAL-BUF")
    assert local is not None
    assert _execute(runtime, "LOCAL-BUF") == (local.body_address,)
    assert runtime.dictionary.here == local.body_address + 32
    assert runtime.dictionary.here > before


def test_xmem_status_reports_only_live_bump_tail_for_present_and_absent() -> None:
    present = _small_xmem(256)
    assert _execute(present, "XMEM-ALLOT", 16) == (EXTERNAL_BASE,)
    assert _execute(present, "XMEM-ALLOT", 16) == (EXTERNAL_BASE + 16,)
    assert _execute(present, "XMEM-FREE-BLOCK", EXTERNAL_BASE, 16) == ()
    assert _execute(present, "XMEM-FREE") == (224,)
    assert _execute(present, ".XMEM") == ()
    assert present.drain_uart_output() == (
        b" External RAM:\r\n"
        b"   Base  = 1048576 \r\n"
        b"   Size  = 256  bytes\r\n"
        b"   Used  = 32  bytes\r\n"
        b"   Free  = 224  bytes\r\n"
    )
    # Freeing the top block gives both back to the tail.
    assert _execute(present, "XMEM-FREE-BLOCK", EXTERNAL_BASE + 16, 16) == ()
    assert _execute(present, "XMEM-FREE") == (256,)

    absent = _load_xmem(
        MegaForthRuntime(memory=create_address_space(external_size=0))
    )
    assert _execute(absent, ".XMEM") == ()
    assert absent.drain_uart_output() == (
        b" External RAM:\r\n"
        b"   (not present)\r\n"
    )


def test_aligned_allocation_from_the_tail_lists_the_bytes_below_its_boundary() -> None:
    runtime = _small_xmem()
    first = _execute(runtime, "XMEM-ALLOT", 16)[0]
    assert first == EXTERNAL_BASE
    boundary = EXTERNAL_BASE + 64
    assert _execute(runtime, "XMEM-ALLOT-ALIGNED?", 64, 64) == (boundary, 0)
    assert _pointer(runtime, "XMEM-HERE") == boundary + 64
    # The 48 bytes below the boundary are listed, not given back to the tail.
    assert _free_list(runtime) == [(first + 16, 48)]
    assert runtime.spinlocks.owner(HEAP_LOCK) is None

    # The listed block holds 16 bytes but no 16 from a 64-byte boundary, so
    # the next aligned request comes from an XMEM-HERE already on one, which
    # passes nothing over.  The aborting form returns the address alone.
    assert _execute(runtime, "XMEM-ALLOT-ALIGNED", 16, 64) == (boundary + 64,)
    assert _pointer(runtime, "XMEM-HERE") == boundary + 80
    assert _free_list(runtime) == [(first + 16, 48)]

    # A plain request the listed bytes can hold takes them.
    assert _execute(runtime, "XMEM-ALLOT", 48) == (first + 16,)
    assert _free_list(runtime) == []

    # Freed, the blocks go back to the tail together.
    assert _execute(runtime, "XMEM-FREE-BLOCK", first + 16, 48) == ()
    assert _execute(runtime, "XMEM-FREE-BLOCK", boundary + 64, 16) == ()
    assert _pointer(runtime, "XMEM-HERE") == boundary + 64
    assert _free_list(runtime) == [(first + 16, 48)]
    assert _execute(runtime, "XMEM-FREE-BLOCK", boundary, 64) == ()
    assert _pointer(runtime, "XMEM-HERE") == first + 16
    assert _free_list(runtime) == []


def test_aligned_allocation_carves_the_lowest_listed_block_that_holds_it() -> None:
    base = EXTERNAL_BASE
    assert base % 256 == 0
    runtime = _small_xmem(0x400)
    assert _execute(runtime, "XMEM-ALLOT", 16) == (base,)
    assert _execute(runtime, "XMEM-ALLOT", 64) == (base + 16,)
    assert _execute(runtime, "XMEM-ALLOT", 16) == (base + 80,)
    assert _execute(runtime, "XMEM-ALLOT", 160) == (base + 96,)
    assert _execute(runtime, "XMEM-ALLOT", 16) == (base + 256,)
    here = base + 272
    assert _execute(runtime, "XMEM-FREE-BLOCK", base + 16, 64) == ()
    assert _execute(runtime, "XMEM-FREE-BLOCK", base + 96, 160) == ()
    assert _free_list(runtime) == [(base + 16, 64), (base + 96, 160)]

    # The first block holds 64 bytes but not from a 64-byte boundary; the
    # second holds them from base+128, and its parts below and past them
    # stay listed in its place.
    assert _execute(runtime, "XMEM-ALLOT-ALIGNED?", 64, 64) == (base + 128, 0)
    assert _free_list(runtime) == [
        (base + 16, 64),
        (base + 96, 32),
        (base + 192, 64),
    ]
    # A block that starts on the boundary and holds the span exactly is
    # taken whole; one too small is passed over.
    assert _execute(runtime, "XMEM-ALLOT-ALIGNED?", 64, 64) == (base + 192, 0)
    assert _free_list(runtime) == [(base + 16, 64), (base + 96, 32)]
    # Parts of one node each stay listed on both sides.
    assert _execute(runtime, "XMEM-ALLOT-ALIGNED?", 32, 32) == (base + 32, 0)
    assert _free_list(runtime) == [
        (base + 16, 16),
        (base + 64, 16),
        (base + 96, 32),
    ]
    assert _pointer(runtime, "XMEM-HERE") == here
    assert runtime.spinlocks.owner(HEAP_LOCK) is None

    # Plain requests take the parts first fit, as before.
    assert _execute(runtime, "XMEM-ALLOT?", 16) == (base + 16, 0)
    assert _execute(runtime, "XMEM-ALLOT?", 32) == (base + 96, 0)
    assert _free_list(runtime) == [(base + 64, 16)]


def test_aligned_allocation_joins_the_bytes_below_its_boundary_with_a_free_block() -> None:
    runtime = _small_xmem()
    assert _execute(runtime, "XMEM-ALLOT", 16) == (EXTERNAL_BASE,)
    second = _execute(runtime, "XMEM-ALLOT", 16)[0]
    runtime.evaluate(b"XMEM-HERE @ XMEM-FLOOR !\n", source_name="floor")
    # The second block ends at XMEM-HERE, but the floor keeps it listed.
    assert _execute(runtime, "XMEM-FREE-BLOCK", second, 16) == ()
    assert _pointer(runtime, "XMEM-HERE") == second + 16
    assert _free_list(runtime) == [(second, 16)]

    boundary = EXTERNAL_BASE + 64
    assert _execute(runtime, "XMEM-ALLOT-ALIGNED?", 64, 64) == (boundary, 0)
    assert _pointer(runtime, "XMEM-HERE") == boundary + 64
    assert _free_list(runtime) == [(second, 48)]


def test_xmem_here_off_a_node_boundary_keeps_plain_bumps_and_lists_whole_nodes() -> None:
    # USERLAND-INIT leaves XMEM-HERE off a 16-byte boundary when it seals the
    # dictionary below a limit that is off one, as test_kdos_userland's
    # 17-byte geometry shows; stand that state up directly.
    base = EXTERNAL_BASE
    runtime = _small_xmem()
    runtime.evaluate(b"EXT-MEM-BASE 1+ XMEM-HERE !\n", source_name="off-boundary")
    # A plain request still starts at XMEM-HERE as it is.
    assert _execute(runtime, "XMEM-ALLOT?", 16) == (base + 1, 0)
    assert _pointer(runtime, "XMEM-HERE") == base + 17
    # An aligned request starts on its boundary, and of the bytes below it
    # only the whole nodes from their first 16-byte boundary on are listed.
    assert _execute(runtime, "XMEM-ALLOT-ALIGNED?", 16, 64) == (base + 64, 0)
    assert _free_list(runtime) == [(base + 32, 32)]
    assert _pointer(runtime, "XMEM-HERE") == base + 80
    assert runtime.spinlocks.owner(HEAP_LOCK) is None


def test_aligned_allocation_refuses_what_does_not_fit_and_changes_nothing() -> None:
    # The next boundary lies past a limit that is not on one.
    runtime = _small_xmem(63)
    assert _execute(runtime, "XMEM-ALLOT", 1) == (EXTERNAL_BASE,)
    assert _execute(runtime, "XMEM-ALLOT-ALIGNED?", 16, 64) == (0, MASK64)
    assert _pointer(runtime, "XMEM-HERE") == EXTERNAL_BASE + 16
    assert _free_list(runtime) == []
    assert _execute(runtime, "XMEM-FREE") == (47,)
    assert runtime.spinlocks.owner(HEAP_LOCK) is None
    assert _execute(runtime, "XMEM-ALLOT?", 32) == (EXTERNAL_BASE + 16, 0)

    # The boundary lies below the limit but the span does not fit past it:
    # the bytes below the boundary stay in the tail.
    runtime = _small_xmem(100)
    assert _execute(runtime, "XMEM-ALLOT", 1) == (EXTERNAL_BASE,)
    assert _execute(runtime, "XMEM-ALLOT-ALIGNED?", 64, 64) == (0, MASK64)
    assert _pointer(runtime, "XMEM-HERE") == EXTERNAL_BASE + 16
    assert _free_list(runtime) == []
    _expect_abort(runtime, "XMEM-ALLOT-ALIGNED", b"Ext mem overflow", 64, 64)
    assert _pointer(runtime, "XMEM-HERE") == EXTERNAL_BASE + 16

    # A span that ends at XMEM-LIMIT itself is taken.
    runtime = _small_xmem(128)
    assert _execute(runtime, "XMEM-ALLOT", 1) == (EXTERNAL_BASE,)
    assert _execute(runtime, "XMEM-ALLOT-ALIGNED?", 64, 64) == (
        EXTERNAL_BASE + 64,
        0,
    )
    assert _pointer(runtime, "XMEM-HERE") == EXTERNAL_BASE + 128
    assert _free_list(runtime) == [(EXTERNAL_BASE + 16, 48)]
    assert _execute(runtime, "XMEM-FREE") == (0,)


def test_aligned_allocation_refuses_bad_arguments_and_changes_nothing() -> None:
    runtime = _small_xmem()
    assert _execute(runtime, "XMEM-ALLOT", 16) == (EXTERNAL_BASE,)
    before = _pointer(runtime, "XMEM-HERE")
    # An align that is not a power of two of at least 16 is refused.
    for align in (0, 1, 8, 24, 48, 96, MASK64 & -64, MASK64):
        assert _execute(runtime, "XMEM-ALLOT-ALIGNED?", 16, align) == (0, MASK64)
    for request in (0, MASK64, 0x201):
        assert _execute(runtime, "XMEM-ALLOT-ALIGNED?", request, 64) == (0, MASK64)
    assert _pointer(runtime, "XMEM-HERE") == before
    assert _free_list(runtime) == []
    assert runtime.spinlocks.owner(HEAP_LOCK) is None
    _expect_abort(runtime, "XMEM-ALLOT-ALIGNED", b"Invalid ext mem size", 0, 64)
    _expect_abort(runtime, "XMEM-ALLOT-ALIGNED", b"Ext mem overflow", 0x201, 64)
    _expect_abort(runtime, "XMEM-ALLOT-ALIGNED", b"Ext mem overflow", 16, 48)
    assert _pointer(runtime, "XMEM-HERE") == before
    assert _free_list(runtime) == []


def test_xmem_pointer_and_free_list_are_shared_across_contexts() -> None:
    runtime = _small_xmem(128)
    peer = runtime.new_context()
    peer.data.push(16)
    runtime.execute("XMEM-ALLOT", context=peer, step_budget=250_000)
    assert peer.data.snapshot() == (EXTERNAL_BASE,)
    assert peer.returns.snapshot() == ()
    assert _execute(runtime, "XMEM-ALLOT", 16) == (EXTERNAL_BASE + 16,)

    peer.data.clear()
    peer.data.push(EXTERNAL_BASE)
    peer.data.push(16)
    runtime.execute("XMEM-FREE-BLOCK", context=peer, step_budget=250_000)
    assert peer.data.snapshot() == ()
    assert _pointer(runtime, "XMEM-FL") == EXTERNAL_BASE
    assert _execute(runtime, "XMEM-ALLOT", 16) == (EXTERNAL_BASE,)

    # Frees from either context lower the shared XMEM-HERE and leave the
    # lock free.
    assert _execute(runtime, "XMEM-FREE-BLOCK", EXTERNAL_BASE + 16, 16) == ()
    assert _pointer(runtime, "XMEM-HERE") == EXTERNAL_BASE + 16
    peer.data.push(EXTERNAL_BASE)
    peer.data.push(16)
    runtime.execute("XMEM-FREE-BLOCK", context=peer, step_budget=250_000)
    assert peer.data.snapshot() == ()
    assert _pointer(runtime, "XMEM-HERE") == EXTERNAL_BASE
    assert _pointer(runtime, "XMEM-FL") == 0
    assert runtime.spinlocks.owner(HEAP_LOCK) is None

    separate = _small_xmem(128)
    assert _pointer(separate, "XMEM-HERE") == EXTERNAL_BASE
    assert _pointer(separate, "XMEM-FL") == 0
