# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Focused BIOS scalar semantics needed by the KDOS allocator frontier."""

from __future__ import annotations

import pytest

from shared import scalar_fp
from shared.cells import MASK64, TRUE
from simulator.errors import ExecutionError, ForthAbort
from simulator.platform import create_address_space
from simulator.runtime import MegaForthRuntime


def test_rich_terminal_and_geometry_words_extend_the_core_append_only() -> None:
    runtime = MegaForthRuntime()

    frontier = tuple(
        name.encode("ascii") for name, _, _ in scalar_fp.BIOS_WORDS
    ) + (
        b"TDIV",
        b"TSQRT",
        b"FAULT-XT!",
        b"IDLE-UNTIL",
        b"IDLE-MS",
        b"DICT-INDEX-NOTIFY!",
        b"IPI-SEND",
        b"LITERAL",
        b"EPOCH!",
        b"EPOCH-VALID?",
        b"AES-MODE!",
        b"AES-CBC-IV!",
        b"SHA384-INIT",
        b"SHA384-FINAL",
        b"2ROT",
        b"DISK-UNITS",
        b"UNIT-DISK@",
        b"UNIT-DISK-SECTORS",
        b"UNIT-DISK-MEDIA-GEN",
        b"UNIT-DISK-CAPS",
        b"UNIT-DISK-READ-GEN-CHECKED",
        b"UNIT-DISK-WRITE-GEN-CHECKED",
        b"UNIT-DISK-FLUSH-GEN-CHECKED",
        b":NONAME",
        b"QUIT-XT!",
        b"SCAN",
        b"DICT-MACHINE-CODE?",
        b"TOKEN-REPLAY",
        b"BOOT-ID",
        b"TAMAC",
        b"TACC-TRY",
        b"TACC-CLEAR",
        b"TACC-LOAD",
        b"TACC-STORE",
        b"TACC-RELEASE",
        b"TACC-STATUS@",
        b"TACC-CLAIM?",
        b"TAMAC-SCALAR",
        b"TAMAC-SCALARS",
        b"TACC-SEND",
        b"TACC-RELAY",
        b"_RELOC-CAP",
        b"ACCEPT",
        b"VRAM-BASE",
        b"VRAM-SIZE",
        b"IPI-STATUS",
        b"IPI-ACK",
        b"MBOX!",
        b"MBOX@",
        b".S",
        b"PAUSE",
        b"TASK-YIELD",
        b"TASK?",
        b"#TASKS",
        b"IPI-PENDING",
        b"QUIT",
        b"STACK-FLOOR!",
        b"STACK-BOUNDS@",
        b"STACK-FAULT-BASE",
        b"KERNEL:",
        b";KERNEL",
        b"KERNEL?",
        b"KERNEL-RUN",
        b"KERNEL-WAIT",
        b"KERNEL-STATUS",
        b"KERNEL-RESULT@",
        b"KRN-CRC-INIT",
        b"KRN-CRC-SEED",
        b"KRN-CRC-B",
        b"KRN-CRC-Q",
        b"KRN-CRC-FIN",
        b"KRN-CRC-FINRAW",
        b"KRN-SHA256-INIT",
        b"KRN-SHA256-BLOCK",
        b"KRN-SHA256-WORD",
        b"KRN-SHA256-RELEASE",
    )
    assert len(runtime.dictionary.words) == 380 + len(frontier)
    words = runtime.dictionary.words[:-len(frontier)]
    assert tuple(
        word.name for word in runtime.dictionary.words[-len(frontier):]
    ) == frontier
    assert tuple(word.name for word in words[-61:]) == (
        b"UM*",
        b"WITHIN",
        b"MOVE",
        b"MS@",
        b"TX-FLUSH",
        b"COLS",
        b"ROWS",
        b"RESIZED?",
        b"TERMSIZE",
        b"RESIZE-DENIED?",
        b"RESIZE-REQUEST",
        b"BSWAP",
        b"NET-SEND",
        b"NET-RECV",
        b"NET-MAC@",
        b"ENTROPY-FILL",
        b"ENTROPY-READY?",
        b"[CHAR]",
        b"CHAR",
        b"/MOD",
        b"[DEFINED]",
        b"[UNDEFINED]",
        b"[IF]",
        b"[ELSE]",
        b"[THEN]",
        b"CASE",
        b"OF",
        b"ENDOF",
        b"ENDCASE",
        b"RECURSE",
        b"+LOOP",
        b"CMOVE>",
        b"ON",
        b"2!",
        b"2@",
        b"_RELOC-ACTIVE",
        b"_RELOC-COUNT",
        b"_RELOC-BUF",
        b"LATEST!",
        b"TAND",
        b"TOR",
        b"TXOR",
        b"TTRANS",
        b"ACC1@",
        b"TPOPCNT",
        b"TL1",
        b"TEMIN",
        b"TEMAX",
        b"TMINIDX",
        b"TMAXIDX",
        b"TWMUL",
        b"TMAC",
        b"TFMA",
        b"TABS",
        b"VALUE",
        b"TO",
        b"FP32-MODE",
        b"FP64-MODE",
        b"TCVT",
        b"TCMP",
        b"TVSEL",
    )


def test_accumulator_one_word_reads_the_shared_tile_register() -> None:
    runtime = MegaForthRuntime()
    runtime.field.replace_accumulator_words(0, (11, 22, 33, 44))

    runtime.execute("ACC1@")

    assert runtime.main_context.data.snapshot() == (22,)


@pytest.mark.parametrize(
    ("value", "expected"),
    (
        (0, 0),
        (0x0102_0304_0506_0708, 0x0807_0605_0403_0201),
        (0xFF00_0000_0000_0080, 0x8000_0000_0000_00FF),
    ),
)
def test_bswap_reverses_all_eight_cell_bytes(
    value: int,
    expected: int,
) -> None:
    runtime = MegaForthRuntime()
    context = runtime.new_context()
    context.data.push(value)

    runtime.execute("BSWAP", context=context)
    assert context.data.snapshot() == (expected,)

    runtime.execute("BSWAP", context=context)
    assert context.data.snapshot() == (value,)


def test_three_cell_rotations_match_bios_stack_order() -> None:
    runtime = MegaForthRuntime()
    context = runtime.new_context()

    for value in (11, 22, 33):
        context.data.push(value)
    runtime.execute("ROT", context=context)
    assert context.data.snapshot() == (22, 33, 11)

    runtime.execute("-ROT", context=context)
    assert context.data.snapshot() == (11, 22, 33)


def test_double_rotation_matches_bios_stack_order_and_refuses_underflow() -> None:
    runtime = MegaForthRuntime()
    context = runtime.new_context()

    for value in (1, 2, 3, 4, 5, 6, 7):
        context.data.push(value)
    runtime.execute("2ROT", context=context)
    assert context.data.snapshot() == (1, 4, 5, 6, 7, 2, 3)

    short = runtime.new_context()
    for value in (1, 2, 3, 4, 5):
        short.data.push(value)
    with pytest.raises(ForthAbort, match="data stack underflow"):
        runtime.execute("2ROT", context=short)
    assert b"*** DATA STACK UNDERFLOW @" in runtime.drain_uart_output()
    assert short.data.snapshot() == ()


@pytest.mark.parametrize(
    ("offset", "expected"),
    (
        (0, (10, 20, 30, 40)),
        (1, (10, 20, 40, 30)),
        (2, (10, 30, 40, 20)),
        (3, (20, 30, 40, 10)),
    ),
)
def test_roll_moves_the_selected_cell_to_the_top(
    offset: int,
    expected: tuple[int, ...],
) -> None:
    runtime = MegaForthRuntime()
    context = runtime.new_context()
    for value in (10, 20, 30, 40, offset):
        context.data.push(value)

    runtime.execute("ROLL", context=context)

    assert context.data.snapshot() == expected


def test_roll_consumes_its_offset_before_a_guarded_underflow() -> None:
    runtime = MegaForthRuntime()
    context = runtime.new_context()
    context.data.push(99)
    context.data.push(2)

    with pytest.raises(ForthAbort, match="data stack underflow"):
        runtime.execute("ROLL", context=context)

    assert b"*** DATA STACK UNDERFLOW @" in runtime.drain_uart_output()
    assert context.data.snapshot() == ()


def test_allocator_logic_words_use_full_width_cells_and_signed_less_than() -> None:
    runtime = MegaForthRuntime()
    context = runtime.new_context()

    runtime.evaluate(
        b"0xF000 0x0FF0 OR "
        b"0xAAAA 0x0FF0 XOR "
        b"-1 0 < "
        b"-1 0 <> "
        b"0 0<> "
        b"7 0<>",
        context=context,
    )

    assert context.data.snapshot() == (
        0xFFF0,
        0xA55A,
        TRUE,
        TRUE,
        0,
        TRUE,
    )


@pytest.mark.parametrize(
    ("dividend", "divisor", "expected"),
    (
        (7, 3, 2),
        (-7, 3, -2),
        (7, -3, -2),
        (-7, -3, 2),
        ((1 << 63) - 1, 3, ((1 << 63) - 1) // 3),
    ),
)
def test_signed_division_is_exact_and_truncates_toward_zero(
    dividend: int,
    divisor: int,
    expected: int,
) -> None:
    runtime = MegaForthRuntime()
    context = runtime.new_context()
    context.data.push(dividend)
    context.data.push(divisor)

    runtime.execute("/", context=context)

    assert context.data.snapshot() == (expected & MASK64,)


@pytest.mark.parametrize(
    ("dividend", "divisor"),
    ((1, 0), (-(1 << 63), -1)),
)
def test_signed_division_reports_architectural_traps(
    dividend: int,
    divisor: int,
) -> None:
    runtime = MegaForthRuntime()
    context = runtime.new_context()
    context.data.push(dividend)
    context.data.push(divisor)

    with pytest.raises(ExecutionError, match="division trapped"):
        runtime.execute("/", context=context)


@pytest.mark.parametrize(
    ("dividend", "divisor", "expected"),
    (
        (7, 3, 1),
        (-7, 3, -1),
        (7, -3, 1),
        (-7, -3, -1),
        ((1 << 63) - 1, -3, 1),
        (-(1 << 63), -1, 0),
    ),
)
def test_signed_modulo_is_exact_and_truncates_toward_zero(
    dividend: int,
    divisor: int,
    expected: int,
) -> None:
    runtime = MegaForthRuntime()
    context = runtime.new_context()
    context.data.push(dividend)
    context.data.push(divisor)

    runtime.execute("MOD", context=context)

    assert context.data.snapshot() == (expected & MASK64,)


def test_signed_modulo_reports_zero_divisor() -> None:
    runtime = MegaForthRuntime()
    context = runtime.new_context()
    context.data.push(1)
    context.data.push(0)

    with pytest.raises(ExecutionError, match="modulo trapped"):
        runtime.execute("MOD", context=context)


@pytest.mark.parametrize(
    ("left", "right"),
    (
        (0, MASK64),
        (1, MASK64),
        (1 << 63, 2),
        (MASK64, MASK64),
        (0x0123_4567_89AB_CDEF, 0xFEDC_BA98_7654_3210),
    ),
)
def test_unsigned_multiply_publishes_low_then_high_cells(
    left: int,
    right: int,
) -> None:
    runtime = MegaForthRuntime()
    context = runtime.new_context()
    context.data.push(0xA55A)
    context.data.push(left)
    context.data.push(right)

    runtime.execute("UM*", context=context)

    product = left * right
    assert context.data.snapshot() == (
        0xA55A,
        product & MASK64,
        (product >> 64) & MASK64,
    )


@pytest.mark.parametrize(
    ("value", "low", "high", "expected"),
    (
        (5, 0, 10, TRUE),
        (10, 0, 10, 0),
        (MASK64 - 1, MASK64 - 2, 2, TRUE),
        (0, MASK64 - 2, 2, TRUE),
        (2, MASK64 - 2, 2, 0),
        (7, 9, 9, 0),
    ),
)
def test_within_uses_unsigned_wrapping_interval_semantics(
    value: int,
    low: int,
    high: int,
    expected: int,
) -> None:
    runtime = MegaForthRuntime()
    context = runtime.new_context()
    context.data.push(value)
    context.data.push(low)
    context.data.push(high)

    runtime.execute("WITHIN", context=context)

    assert context.data.snapshot() == (expected,)


@pytest.mark.parametrize(
    ("value", "expected"),
    (
        (0, 0),
        (1, MASK64),
        (MASK64, 1),
        (1 << 63, 1 << 63),
    ),
)
def test_negate_is_twos_complement_cell_negation(
    value: int,
    expected: int,
) -> None:
    runtime = MegaForthRuntime()
    context = runtime.new_context()
    context.data.push(value)

    runtime.execute("NEGATE", context=context)

    assert context.data.snapshot() == (expected,)


@pytest.mark.parametrize(
    ("name", "left", "right", "expected"),
    (
        ("MIN", -1, 1, MASK64),
        ("MIN", 1, -1, MASK64),
        ("MIN", -(1 << 63), (1 << 63) - 1, 1 << 63),
        ("MAX", -1, 1, 1),
        ("MAX", 1, -1, 1),
        ("MAX", -(1 << 63), (1 << 63) - 1, (1 << 63) - 1),
    ),
)
def test_min_and_max_compare_signed_cells(
    name: str,
    left: int,
    right: int,
    expected: int,
) -> None:
    runtime = MegaForthRuntime()
    context = runtime.new_context()
    context.data.push(left)
    context.data.push(right)

    runtime.execute(name, context=context)

    assert context.data.snapshot() == (expected,)


@pytest.mark.parametrize(
    ("value", "expected"),
    (
        (10, 5),
        (1, 0),
        (-1, MASK64),
        (-3, MASK64 - 1),
        (-(1 << 63), 0xC000_0000_0000_0000),
    ),
)
def test_two_divide_is_an_arithmetic_right_shift(
    value: int,
    expected: int,
) -> None:
    runtime = MegaForthRuntime()
    context = runtime.new_context()
    context.data.push(value)

    runtime.execute("2/", context=context)

    assert context.data.snapshot() == (expected,)


def test_true_false_cr_and_talign_are_real_bios_words() -> None:
    runtime = MegaForthRuntime()
    original_here = runtime.dictionary.here

    runtime.evaluate(b"TRUE FALSE CR TALIGN")

    assert runtime.main_context.data.snapshot() == (TRUE, 0)
    assert runtime.drain_uart_output() == b"\r\n"
    assert runtime.dictionary.here == (original_here + 63) & ~63


@pytest.mark.parametrize(
    ("address", "expected"),
    (
        (0, 8),
        (0x1020_3040_5060_7080, 0x1020_3040_5060_7088),
        (MASK64, 7),
    ),
)
def test_cell_plus_advances_one_wrapping_machine_cell(
    address: int,
    expected: int,
) -> None:
    runtime = MegaForthRuntime()
    context = runtime.new_context()
    context.data.push(0xCAFE)
    context.data.push(address)

    runtime.execute("CELL+", context=context)

    assert context.data.snapshot() == (0xCAFE, expected)


def test_bank0_dictionary_reports_the_optional_user_interval_as_disabled() -> None:
    runtime = MegaForthRuntime()

    runtime.evaluate(b"DICT-BASE@ DICT-LIMIT@")

    assert runtime.dictionary_base == 0
    assert runtime.dictionary_limit == 0
    assert runtime.main_context.data.snapshot() == (0, 0)


def test_talign_rejects_growth_above_the_guarded_bank0_ceiling_atomically() -> None:
    memory = create_address_space(bank0_size=0x1_0010)
    runtime = MegaForthRuntime(memory=memory)

    def escape_dictionary_fault(_context) -> None:
        raise ExecutionError("guarded dictionary capacity")

    hook = runtime.define_primitive(
        "HOST-DICTIONARY-FAULT",
        escape_dictionary_fault,
    )
    runtime.main_context.data.push(hook.xt)
    runtime.execute("DICT-FAULT-XT!")
    guarded_ceiling = runtime.main_context.data.pointer - 256
    runtime.dictionary.allot(
        guarded_ceiling + 1 - runtime.dictionary.here
    )
    here = runtime.dictionary.here

    with pytest.raises(ExecutionError, match="guarded dictionary capacity"):
        runtime.execute("TALIGN")

    assert runtime.dictionary.here == here
