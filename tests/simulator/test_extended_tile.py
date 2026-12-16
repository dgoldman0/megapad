# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Focused executable-oracle coverage for the hosted extended tile surface."""

from __future__ import annotations

import pytest

from asm import assemble
from emulator.megapad64 import CSR_TCTRL, CSR_TMODE
from emulator.megapad64 import Megapad64 as PythonMegapad64
from shared.cells import MASK64
from shared import ieee_fp
from simulator.memory import MemoryAccessError
from simulator.runtime import MegaForthRuntime
from simulator.tile import UnsupportedTileModeError


FP16_FORMAT = ieee_fp.FP16.ew
BF16_FORMAT = ieee_fp.BF16.ew
FP32_FORMAT = ieee_fp.FP32.ew
FP64_FORMAT = ieee_fp.FP64.ew


def encode_tile_float(value: float, format_code: int) -> int:
    return ieee_fp.from_double(ieee_fp.FORMAT_BY_EW[format_code], value)


SOURCE0 = 0x100
SOURCE1 = 0x140
DESTINATION = 0x180
TILE_BYTES = 64


def _lane_tile(width: int, values: tuple[int, ...]) -> bytes:
    mask = (1 << (width * 8)) - 1
    lanes = TILE_BYTES // width
    return b"".join(
        (values[index % len(values)] & mask).to_bytes(width, "little")
        for index in range(lanes)
    )


def _float_tile(format_code: int, values: tuple[float, ...]) -> bytes:
    return _lane_tile(
        2,
        tuple(encode_tile_float(value, format_code) for value in values),
    )


def _run_oracle(
    instruction: str,
    *,
    mode: int,
    source0: bytes,
    source1: bytes,
    destination: bytes,
    control: int = 0,
    accumulator: tuple[int, ...] = (11, 22, 33, 44),
) -> tuple[bytes, tuple[int, ...], int]:
    cpu = PythonMegapad64(mem_size=0x400)
    cpu.load_bytes(0, assemble(instruction))
    cpu.pc = 0
    cpu.mem[SOURCE0 : SOURCE0 + TILE_BYTES] = source0
    cpu.mem[SOURCE1 : SOURCE1 + TILE_BYTES] = source1
    cpu.mem[DESTINATION : DESTINATION + TILE_BYTES] = destination
    cpu.mem[DESTINATION + TILE_BYTES : DESTINATION + 2 * TILE_BYTES] = bytes(
        (0xC3,)
    ) * TILE_BYTES
    # Write TMODE and TCTRL through the architectural CSR path, which keeps
    # only their defined bits, as the hosted service does.
    cpu.csr_write(CSR_TMODE, mode)
    cpu.csr_write(CSR_TCTRL, control)
    cpu.tsrc0 = SOURCE0
    cpu.tsrc1 = SOURCE1
    cpu.tdst = DESTINATION
    cpu.acc = list(accumulator)
    cpu.step()
    return (
        bytes(cpu.mem[DESTINATION : DESTINATION + 2 * TILE_BYTES]),
        tuple(cpu.acc),
        cpu.tctrl,
    )


def _run_hosted(
    operation: str,
    *,
    mode: int,
    source0: bytes,
    source1: bytes,
    destination: bytes,
    control: int = 0,
    accumulator: tuple[int, ...] = (11, 22, 33, 44),
) -> tuple[MegaForthRuntime, bytes, tuple[int, ...], int]:
    runtime = MegaForthRuntime()
    runtime.memory.write_bytes(SOURCE0, source0)
    runtime.memory.write_bytes(SOURCE1, source1)
    runtime.memory.write_bytes(DESTINATION, destination)
    runtime.memory.write_bytes(
        DESTINATION + TILE_BYTES,
        bytes((0xC3,)) * TILE_BYTES,
    )
    runtime.tile.set_mode(mode)
    runtime.tile.set_control(control)
    runtime.tile.set_source0(SOURCE0)
    runtime.tile.set_source1(SOURCE1)
    runtime.tile.set_destination(DESTINATION)
    runtime.field.replace_accumulator_words(0, accumulator)

    getattr(runtime.tile, operation)()

    return (
        runtime,
        runtime.memory.read_bytes(DESTINATION, 2 * TILE_BYTES),
        runtime.tile.accumulator,
        runtime.tile.control,
    )


def _assert_matches_oracle(
    operation: str,
    instruction: str,
    **state: object,
) -> MegaForthRuntime:
    expected = _run_oracle(instruction, **state)  # type: ignore[arg-type]
    runtime, *actual = _run_hosted(operation, **state)  # type: ignore[arg-type]
    assert tuple(actual) == expected
    assert runtime.diagnostics.perf_tileops == 1
    return runtime


@pytest.mark.parametrize(
    ("operation", "instruction"),
    (
        pytest.param("bitwise_and", "t.and", id="and"),
        pytest.param("bitwise_or", "t.or", id="or"),
        pytest.param("bitwise_xor", "t.xor", id="xor"),
        pytest.param("elementwise_minimum", "t.min", id="min"),
        pytest.param("elementwise_maximum", "t.max", id="max"),
        pytest.param("absolute", "t.abs", id="abs"),
    ),
)
@pytest.mark.parametrize(
    ("mode", "width", "left_values", "right_values"),
    (
        pytest.param(0x00, 1, (0, 1, 0x7F, 0x80, 0xFF), (0x55, 2), id="u8"),
        pytest.param(
            0x11,
            2,
            (-32768, -9, -1, 0, 7, 32767),
            (3, -11, 2),
            id="i16",
        ),
        pytest.param(
            0x13,
            8,
            (-(1 << 63), -3, MASK64, 17),
            (1, -7, 5),
            id="i64",
        ),
    ),
)
def test_integer_elementwise_operations_match_the_executable_machine(
    operation: str,
    instruction: str,
    mode: int,
    width: int,
    left_values: tuple[int, ...],
    right_values: tuple[int, ...],
) -> None:
    _assert_matches_oracle(
        operation,
        instruction,
        mode=mode,
        source0=_lane_tile(width, left_values),
        source1=_lane_tile(width, right_values),
        destination=bytes((0xA5,)) * TILE_BYTES,
        control=0xA3,
    )


@pytest.mark.parametrize(
    ("format_code", "nan_bits", "canonical_nan"),
    (
        pytest.param(FP16_FORMAT, 0xFD55, 0x7E00, id="fp16"),
        pytest.param(BF16_FORMAT, 0xFF95, 0x7FC0, id="bf16"),
    ),
)
def test_fp_elementwise_operations_preserve_raw_and_nan_semantics(
    format_code: int,
    nan_bits: int,
    canonical_nan: int,
) -> None:
    left = _lane_tile(2, (nan_bits, 0x8000, 0xFFFF, 0x3555))
    right = _lane_tile(2, (0x3C00, 0x0000, 0x0F0F, 0xAAAA))
    destination = bytes((0xA5,)) * TILE_BYTES
    for operation, instruction in (
        ("bitwise_and", "t.and"),
        ("bitwise_or", "t.or"),
        ("bitwise_xor", "t.xor"),
        ("elementwise_minimum", "t.min"),
        ("elementwise_maximum", "t.max"),
        ("absolute", "t.abs"),
    ):
        runtime = _assert_matches_oracle(
            operation,
            instruction,
            mode=format_code,
            source0=left,
            source1=right,
            destination=destination,
        )
        first = int.from_bytes(
            runtime.memory.read_bytes(DESTINATION, 2),
            "little",
        )
        if operation in ("elementwise_minimum", "elementwise_maximum"):
            assert first == canonical_nan
        elif operation == "absolute":
            assert first == nan_bits & 0x7FFF

    # IEEE 754-2019 minimum/maximum order -0 below +0 whichever operand
    # carries it (docs/floating-point.md §3.8).
    signed_zero = _lane_tile(2, (0x8000,))
    positive_zero = _lane_tile(2, (0x0000,))
    for operation, instruction, expected in (
        ("elementwise_minimum", "t.min", b"\x00\x80"),
        ("elementwise_maximum", "t.max", b"\x00\x00"),
    ):
        runtime = _assert_matches_oracle(
            operation,
            instruction,
            mode=format_code,
            source0=signed_zero,
            source1=positive_zero,
            destination=destination,
        )
        assert runtime.memory.read_bytes(DESTINATION, 2) == expected
        runtime = _assert_matches_oracle(
            operation,
            instruction,
            mode=format_code,
            source0=positive_zero,
            source1=signed_zero,
            destination=destination,
        )
        assert runtime.memory.read_bytes(DESTINATION, 2) == expected


def test_transpose_is_an_in_place_byte_matrix_operation() -> None:
    original = bytes(range(TILE_BYTES))
    runtime = _assert_matches_oracle(
        "transpose",
        "t.trans",
        mode=3,
        source0=bytes((0x11,)) * TILE_BYTES,
        source1=bytes((0x22,)) * TILE_BYTES,
        destination=original,
        control=0xA3,
    )
    assert runtime.memory.read_bytes(DESTINATION, TILE_BYTES) == bytes(
        original[row * 8 + column]
        for column in range(8)
        for row in range(8)
    )


@pytest.mark.parametrize(
    ("operation", "instruction", "mode", "source"),
    (
        pytest.param(
            "popcount",
            "t.popcnt",
            0x02,
            _lane_tile(4, (0xFFFF0000, 0x01010101, 0)),
            id="popcount-u32",
        ),
        pytest.param(
            "l1_norm",
            "t.l1",
            0x11,
            _lane_tile(2, (-32768, -7, 0, 9)),
            id="l1-i16",
        ),
        pytest.param(
            "l1_norm",
            "t.l1",
            FP16_FORMAT | 0x10,
            _lane_tile(2, (0xFFFF, 0x8000, 0x7FFF, 1)),
            id="l1-fp-raw-signed",
        ),
    ),
)
def test_integer_style_reductions_match_full_accumulator_control(
    operation: str,
    instruction: str,
    mode: int,
    source: bytes,
) -> None:
    initial = (MASK64 - 8, MASK64, MASK64, MASK64)
    for control in (0, 1, 3):
        _assert_matches_oracle(
            operation,
            instruction,
            mode=mode,
            source0=source,
            source1=bytes(TILE_BYTES),
            destination=bytes((0xA5,)) * TILE_BYTES,
            control=control,
            accumulator=initial,
        )


@pytest.mark.parametrize(
    ("operation", "instruction"),
    (
        pytest.param("minimum_index", "t.minidx", id="minimum"),
        pytest.param("maximum_index", "t.maxidx", id="maximum"),
    ),
)
def test_integer_index_reductions_retain_the_running_extremum_contract(
    operation: str,
    instruction: str,
) -> None:
    source = _lane_tile(2, (-7, 4, -2, 11, 0, -13, 9, 3))
    for control, accumulator in (
        (0, (51, 52, 53, 54)),
        (1, (91, MASK64 - 9, 93, 94)),
        (3, (81, 82, 83, 84)),
    ):
        _assert_matches_oracle(
            operation,
            instruction,
            mode=0x11,
            source0=source,
            source1=bytes(TILE_BYTES),
            destination=bytes(TILE_BYTES),
            control=control,
            accumulator=accumulator,
        )


@pytest.mark.parametrize(
    ("format_code", "nan_bits"),
    (
        pytest.param(FP16_FORMAT, 0xFD55, id="fp16"),
        pytest.param(BF16_FORMAT, 0x7F95, id="bf16"),
    ),
)
def test_fp_index_reductions_skip_nan_and_ignore_accumulate(
    format_code: int,
    nan_bits: int,
) -> None:
    mixed = _lane_tile(
        2,
        (
            nan_bits,
            encode_tile_float(-2.0, format_code),
            encode_tile_float(3.0, format_code),
            nan_bits,
        ),
    )
    all_nan = _lane_tile(2, (nan_bits,))
    for operation, instruction in (
        ("minimum_index", "t.minidx"),
        ("maximum_index", "t.maxidx"),
    ):
        for source in (mixed, all_nan):
            _assert_matches_oracle(
                operation,
                instruction,
                mode=format_code,
                source0=source,
                source1=bytes(TILE_BYTES),
                destination=bytes(TILE_BYTES),
                control=1,
                accumulator=(91, 92, 93, 94),
            )


@pytest.mark.parametrize(
    ("mode", "width", "left", "right"),
    (
        pytest.param(0x00, 1, (255, 3, 17), (2, 7), id="u8"),
        pytest.param(0x11, 2, (-32768, -3, 17), (-1, 7), id="i16"),
        pytest.param(0x02, 4, (0xFFFF_FFFF, 3), (2, 7), id="u32"),
        pytest.param(
            0x13,
            8,
            (-(1 << 63), -3, 17),
            (-1, 7),
            id="i64",
        ),
    ),
)
def test_integer_widening_multiply_populates_both_destination_tiles(
    mode: int,
    width: int,
    left: tuple[int, ...],
    right: tuple[int, ...],
) -> None:
    _assert_matches_oracle(
        "widening_multiply",
        "t.wmul",
        mode=mode,
        source0=_lane_tile(width, left),
        source1=_lane_tile(width, right),
        destination=bytes((0xA5,)) * TILE_BYTES,
    )


@pytest.mark.parametrize("format_code", (FP16_FORMAT, BF16_FORMAT))
def test_fp_widening_multiply_populates_all_32_fp32_lanes(
    format_code: int,
) -> None:
    left = _float_tile(format_code, tuple(float(index + 1) for index in range(32)))
    right = _float_tile(format_code, (0.5,) * 31 + (-3.0,))
    runtime = _assert_matches_oracle(
        "widening_multiply",
        "t.wmul",
        mode=format_code,
        source0=left,
        source1=right,
        destination=bytes((0xA5,)) * TILE_BYTES,
    )
    assert runtime.memory.read_bytes(DESTINATION + 124, 4) != bytes(4)


@pytest.mark.parametrize(
    ("mode", "width", "source0", "source1", "destination"),
    (
        pytest.param(0x00, 1, (2, 3), (11, 13), (23, 29), id="u8"),
        pytest.param(0x11, 2, (-2, 3), (11, -13), (23, -29), id="i16"),
        pytest.param(0x02, 4, (2, 3), (11, 13), (23, 29), id="u32"),
        pytest.param(0x13, 8, (-2, 3), (11, -13), (23, -29), id="i64"),
    ),
)
@pytest.mark.parametrize(
    ("operation", "instruction"),
    (
        pytest.param("multiply_accumulate", "t.mac", id="mac"),
        pytest.param("fused_multiply_add", "t.fma", id="fma"),
    ),
)
def test_integer_multiply_add_operations_match_every_lane_width(
    mode: int,
    width: int,
    source0: tuple[int, ...],
    source1: tuple[int, ...],
    destination: tuple[int, ...],
    operation: str,
    instruction: str,
) -> None:
    _assert_matches_oracle(
        operation,
        instruction,
        mode=mode,
        source0=_lane_tile(width, source0),
        source1=_lane_tile(width, source1),
        destination=_lane_tile(width, destination),
        control=0xA3,
    )


@pytest.mark.parametrize("format_code", (FP16_FORMAT, BF16_FORMAT))
@pytest.mark.parametrize(
    ("operation", "instruction"),
    (
        pytest.param("multiply_accumulate", "t.mac", id="mac"),
        pytest.param("fused_multiply_add", "t.fma", id="fma"),
    ),
)
def test_fp_multiply_add_operations_match_rounding_and_nan_behavior(
    format_code: int,
    operation: str,
    instruction: str,
) -> None:
    _assert_matches_oracle(
        operation,
        instruction,
        mode=format_code,
        source0=_float_tile(format_code, (2.0, -3.0, float("nan"))),
        source1=_float_tile(format_code, (5.0, 4.0, 1.0)),
        destination=_float_tile(format_code, (1.0, 2.0, 3.0)),
    )


@pytest.mark.parametrize(
    "operation",
    (
        "multiply_accumulate",
        "minimum_index",
    ),
)
def test_extended_operations_publish_nothing_when_a_required_span_faults(
    operation: str,
) -> None:
    runtime = MegaForthRuntime()
    memory = runtime.memory
    bank0 = memory.regions[0]
    memory.write_bytes(SOURCE0, bytes((2,)) * TILE_BYTES)
    memory.write_bytes(SOURCE1, bytes((3,)) * TILE_BYTES)
    valid_destination = bank0.limit - TILE_BYTES
    memory.write_bytes(valid_destination, bytes((0xA5,)) * TILE_BYTES)
    runtime.tile.set_mode(0)
    runtime.tile.set_control(3)
    runtime.tile.set_source0(SOURCE0)
    runtime.tile.set_source1(SOURCE1)
    runtime.tile.set_destination(valid_destination)
    runtime.field.replace_accumulator_words(0, (11, 22, 33, 44))

    if operation == "multiply_accumulate":
        runtime.tile.set_destination(bank0.limit - TILE_BYTES // 2)
    elif operation == "minimum_index":
        runtime.tile.set_source0(bank0.limit - TILE_BYTES // 2)

    with pytest.raises(MemoryAccessError):
        getattr(runtime.tile, operation)()

    assert memory.read_bytes(valid_destination, TILE_BYTES) == bytes((0xA5,)) * 64
    assert runtime.tile.accumulator == (11, 22, 33, 44)
    assert runtime.tile.control == 3
    assert runtime.diagnostics.perf_tileops == 0


def test_widening_multiply_keeps_its_first_ordered_write_if_the_second_faults(
) -> None:
    runtime = MegaForthRuntime()
    memory = runtime.memory
    bank0 = memory.regions[0]
    destination = bank0.limit - TILE_BYTES
    memory.write_bytes(SOURCE0, bytes((2,)) * TILE_BYTES)
    memory.write_bytes(SOURCE1, bytes((3,)) * TILE_BYTES)
    memory.write_bytes(destination, bytes((0xA5,)) * TILE_BYTES)
    runtime.tile.set_mode(0)
    runtime.tile.set_control(3)
    runtime.tile.set_source0(SOURCE0)
    runtime.tile.set_source1(SOURCE1)
    runtime.tile.set_destination(destination)
    runtime.field.replace_accumulator_words(0, (11, 22, 33, 44))

    with pytest.raises(MemoryAccessError):
        runtime.tile.widening_multiply()

    assert memory.read_bytes(destination, TILE_BYTES) == b"\x06\x00" * 32
    assert runtime.tile.accumulator == (11, 22, 33, 44)
    assert runtime.tile.control == 3
    assert runtime.diagnostics.perf_tileops == 0


def test_mode_words_and_register_widths() -> None:
    """The format words select their EW; TMODE keeps [6:0], TCTRL [1:0]."""

    runtime = MegaForthRuntime()
    context = runtime.main_context
    for word, mode in (
        ("FP16-MODE", 4),
        ("BF16-MODE", 5),
        ("FP32-MODE", 6),
        ("FP64-MODE", 7),
    ):
        runtime.execute(word, step_budget=10_000)
        assert runtime.tile.mode == mode
    assert context.data.snapshot() == ()

    context.data.push(MASK64)
    runtime.execute("TMODE!", step_budget=10_000)
    context.data.push(MASK64)
    runtime.execute("TCTRL!", step_budget=10_000)
    assert (runtime.tile.mode, runtime.tile.control) == (0x7F, 0x03)


def _wide_float_tile(format_code: int, values: tuple[float, ...]) -> bytes:
    fmt = ieee_fp.FORMAT_BY_EW[format_code]
    return _lane_tile(
        fmt.width // 8,
        tuple(ieee_fp.from_double(fmt, value) for value in values),
    )


@pytest.mark.parametrize(
    "format_code",
    (pytest.param(FP32_FORMAT, id="fp32"), pytest.param(FP64_FORMAT, id="fp64")),
)
@pytest.mark.parametrize(
    ("operation", "instruction"),
    (
        ("add", "t.add"),
        ("subtract", "t.sub"),
        ("bitwise_and", "t.and"),
        ("bitwise_or", "t.or"),
        ("bitwise_xor", "t.xor"),
        ("elementwise_minimum", "t.min"),
        ("elementwise_maximum", "t.max"),
        ("absolute", "t.abs"),
        ("multiply", "t.mul"),
        ("multiply_accumulate", "t.mac"),
        ("fused_multiply_add", "t.fma"),
    ),
)
def test_fp32_fp64_elementwise_operations_match_the_executable_machine(
    format_code: int,
    operation: str,
    instruction: str,
) -> None:
    """FP32 and FP64 element-wise results come from the shared reference."""
    tiny = 2.0 ** -1074 if format_code == FP64_FORMAT else 2.0 ** -149
    _assert_matches_oracle(
        operation,
        instruction,
        mode=format_code,
        source0=_wide_float_tile(
            format_code, (1.5, -0.0, float("inf"), float("nan"), tiny, 3.25)),
        source1=_wide_float_tile(
            format_code, (2.0 ** -30, 0.0, 0.0, 1.0, tiny, -3.25)),
        destination=_wide_float_tile(
            format_code, (1.0, -0.0, 5.0, 2.0, -tiny, 1e30)),
    )


def test_fp32_widening_multiply_writes_exact_binary64_products() -> None:
    left = _wide_float_tile(
        FP32_FORMAT, tuple(1.0 + index * 2.0 ** -23 for index in range(16)))
    right = _wide_float_tile(FP32_FORMAT, (3.0,) * 15 + (-(2.0 ** -149),))
    runtime = _assert_matches_oracle(
        "widening_multiply",
        "t.wmul",
        mode=FP32_FORMAT,
        source0=left,
        source1=right,
        destination=bytes((0xA5,)) * TILE_BYTES,
    )
    last = int.from_bytes(runtime.memory.read_bytes(DESTINATION + 120, 8),
                          "little")
    assert ieee_fp.to_double(ieee_fp.FP64, last) == -(
        (1.0 + 15 * 2.0 ** -23) * 2.0 ** -149)


def test_fp64_widening_multiply_fails_closed() -> None:
    """FP64 WMUL is illegal (docs/floating-point.md §5.2)."""
    runtime = MegaForthRuntime()
    runtime.memory.write_bytes(DESTINATION, bytes((0x5A,)) * 2 * TILE_BYTES)
    runtime.tile.set_mode(FP64_FORMAT)
    runtime.tile.set_source0(SOURCE0)
    runtime.tile.set_source1(SOURCE1)
    runtime.tile.set_destination(DESTINATION)
    runtime.field.replace_accumulator_words(0, (11, 22, 33, 44))
    with pytest.raises(UnsupportedTileModeError):
        runtime.tile.widening_multiply()
    assert runtime.memory.read_bytes(DESTINATION, 2 * TILE_BYTES) == bytes(
        (0x5A,)) * 2 * TILE_BYTES
    assert runtime.tile.accumulator == (11, 22, 33, 44)
    assert runtime.diagnostics.perf_tileops == 0


@pytest.mark.parametrize(
    "format_code",
    (pytest.param(FP32_FORMAT, id="fp32"), pytest.param(FP64_FORMAT, id="fp64")),
)
@pytest.mark.parametrize("control", (0, 1, 2, 3))
@pytest.mark.parametrize(
    ("operation", "instruction"),
    (
        ("dot", "t.dot"),
        ("sum", "t.sum"),
        ("minimum", "t.rmin"),
        ("maximum", "t.rmax"),
        ("sum_squares", "t.sumsq"),
        ("l1_norm", "t.l1"),
        ("minimum_index", "t.minidx"),
        ("maximum_index", "t.maxidx"),
    ),
)
def test_fp32_fp64_reductions_publish_binary64(
    format_code: int,
    control: int,
    operation: str,
    instruction: str,
) -> None:
    """FP32/FP64 reductions publish binary64 results to the accumulator
    (docs/floating-point.md §4) exactly as the executable machine does."""
    values = (1.5, -0.0, 2.0 ** -40, float("nan"), -7.25, 1e10, 3.0, -2.0)
    fp64 = ieee_fp.FP64
    _assert_matches_oracle(
        operation,
        instruction,
        mode=format_code,
        source0=_wide_float_tile(format_code, values * 2),
        source1=_wide_float_tile(format_code, tuple(reversed(values)) * 2),
        destination=bytes((0xA5,)) * TILE_BYTES,
        control=control,
        accumulator=(
            ieee_fp.from_double(fp64, 0.5),
            ieee_fp.from_double(fp64, -1.0),
            fp64.canonical_nan,
            ieee_fp.from_double(fp64, 4.0),
        ),
    )


def _oracle_region(instruction: str, mode: int, source: bytes,
                   source1: bytes, destination: bytes
                   ) -> tuple[bytes, tuple[int, ...]]:
    cpu = PythonMegapad64(mem_size=0x1000)
    cpu.load_bytes(0, assemble(instruction))
    cpu.pc = 0
    cpu.mem[0x400:0x400 + len(source)] = source
    cpu.mem[0x600:0x640] = source1
    cpu.mem[0x800:0x800 + len(destination)] = destination
    cpu.csr_write(CSR_TMODE, mode)
    cpu.tsrc0, cpu.tsrc1, cpu.tdst = 0x400, 0x600, 0x800
    cpu.step()
    return bytes(cpu.mem[0x800:0x800 + len(destination)]), tuple(cpu.acc)


def _hosted_region(operation, mode: int, source: bytes, source1: bytes,
                   destination: bytes) -> bytes:
    runtime = MegaForthRuntime()
    runtime.memory.write_bytes(0x400, source)
    runtime.memory.write_bytes(0x600, source1)
    runtime.memory.write_bytes(0x800, destination)
    runtime.tile.set_mode(mode)
    runtime.tile.set_source0(0x400)
    runtime.tile.set_source1(0x600)
    runtime.tile.set_destination(0x800)
    operation(runtime.tile)
    assert runtime.diagnostics.perf_tileops == 1
    return runtime.memory.read_bytes(0x800, len(destination))


_FORMAT_CODES = ("u8", "u16", "u32", "u64", "fp16", "bf16", "fp32", "fp64")


@pytest.mark.parametrize("mode", (0x00, 0x11, 0x13, FP16_FORMAT, BF16_FORMAT,
                                  FP32_FORMAT, FP64_FORMAT))
@pytest.mark.parametrize("predicate", range(8))
def test_compare_mask_and_select_match_the_executable_machine(
    mode: int,
    predicate: int,
) -> None:
    import random

    rng = random.Random(f"{mode}/{predicate}")
    left = bytes(rng.getrandbits(8) for _ in range(64))
    right = left[:32] + bytes(rng.getrandbits(8) for _ in range(32))
    destination = bytes(rng.getrandbits(8) for _ in range(64))
    names = ("eq", "ne", "lt", "le", "gt", "ge", "unord", "ord")
    assert _hosted_region(
        lambda tile: tile.compare_mask(predicate), mode, left, right,
        destination,
    ) == _oracle_region(f"t.cmp {names[predicate]}", mode, left, right,
                        destination)[0]
    assert _hosted_region(
        lambda tile: tile.select(), mode, left, right, destination,
    ) == _oracle_region("t.vsel", mode, left, right, destination)[0]


@pytest.mark.parametrize(
    ("source", "target"),
    [(s, t) for s in range(8) for t in range(8)
     if s != t and (s >= 4 or t >= 4)],
)
def test_convert_matches_the_executable_machine(source: int,
                                                target: int) -> None:
    import random

    widths = (1, 2, 4, 8, 2, 2, 4, 8)
    k = max(widths[source], widths[target]) // min(widths[source],
                                                    widths[target])
    reads = k if widths[target] < widths[source] else 1
    rng = random.Random(f"{source}/{target}")
    region = bytes(rng.getrandbits(8) for _ in range(64 * reads))
    destination = bytes((0x5A,)) * 512
    for mode_bits in (0x00, 0x50):
        mode = source | mode_bits
        assert _hosted_region(
            lambda tile: tile.convert(target), mode, region, bytes(64),
            destination,
        ) == _oracle_region(f"t.cvt {_FORMAT_CODES[target]}", mode, region,
                            bytes(64), destination)[0]


def test_convert_compare_and_select_words_fail_closed() -> None:
    """Integer-to-integer TCVT, TCMP predicates above 7, and reserved
    targets raise before any memory change, as the instructions trap."""
    runtime = MegaForthRuntime()
    runtime.memory.write_bytes(0x800, bytes((0x5A,)) * 64)
    runtime.tile.set_destination(0x800)
    runtime.tile.set_mode(0x00)
    for call in (lambda: runtime.tile.convert(1),
                 lambda: runtime.tile.convert(99),
                 lambda: runtime.tile.compare_mask(8)):
        with pytest.raises(UnsupportedTileModeError):
            call()
    assert runtime.memory.read_bytes(0x800, 64) == bytes((0x5A,)) * 64


@pytest.mark.parametrize("mode", (FP16_FORMAT, BF16_FORMAT, FP32_FORMAT,
                                  FP64_FORMAT))
def test_divide_and_square_root_match_the_executable_machine(mode: int
                                                             ) -> None:
    import random

    rng = random.Random(f"div/{mode}")
    for _ in range(6):
        left = bytes(rng.getrandbits(8) for _ in range(64))
        right = bytes(rng.getrandbits(8) for _ in range(64))
        destination = bytes(rng.getrandbits(8) for _ in range(64))
        assert _hosted_region(
            lambda tile: tile.divide(), mode, left, right, destination,
        ) == _oracle_region("t.div", mode, left, right, destination)[0]
        assert _hosted_region(
            lambda tile: tile.square_root(), mode, left, right, destination,
        ) == _oracle_region("t.sqrt", mode, left, right, destination)[0]


def test_divide_and_square_root_fail_closed_in_integer_formats() -> None:
    runtime = MegaForthRuntime()
    runtime.memory.write_bytes(0x800, bytes((0x5A,)) * 64)
    runtime.tile.set_destination(0x800)
    runtime.tile.set_mode(0x02)
    for call in (runtime.tile.divide, runtime.tile.square_root):
        with pytest.raises(UnsupportedTileModeError):
            call()
    assert runtime.memory.read_bytes(0x800, 64) == bytes((0x5A,)) * 64
