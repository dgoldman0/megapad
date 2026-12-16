# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Contiguous unchanged-source acceptance for the KDOS Field-ALU slice."""

from __future__ import annotations

import hashlib
from pathlib import Path

import pytest

from shared.field import (
    BUILTIN_PRIMES,
    FIELD_BYTES,
    FIELD_MASK,
    MONTGOMERY_RADIX,
    PRIME_25519,
    PRIME_P256,
    PRIME_SECP256K1,
    active_prime,
    field_add,
    field_inverse,
    field_multiply,
    field_power,
    field_square,
    field_subtract,
    montgomery_multiply,
    raw_multiply_add,
    raw_product,
)
from simulator.field import HostedFieldALUService
from simulator.memory import (
    EXTERNAL_BASE,
    SparseAddressSpace,
    UnmappedAddressError,
)
from simulator.platform import create_address_space
from simulator.runtime import MegaForthRuntime
from tests.simulator.test_kdos_aes import (
    KDOS_GIT_BLOB,
    MEGAPAD_REVISION,
    _git_blob_id,
)
from tests.simulator.test_kdos_x25519 import (
    RFC_POINT_ONE,
    RFC_RESULT_ONE,
    RFC_SCALAR_ONE,
    _execute,
    _load_x25519,
)


REPOSITORY_ROOT = Path(__file__).resolve().parents[2]
KDOS_SOURCE = REPOSITORY_ROOT / "kdos.f"
FIXTURE = Path(__file__).with_name("fixtures") / "kdos-field-1555-1587.f"

FIRST_LINE = 1555
LAST_LINE = 1587
SLICE_SHA256 = "c21426c25b912423ff9ad3a0d32aafb9910c2612416a394c4fea4f8388e96b9c"
SLICE_GIT_BLOB = "878fb49b86ff3dc888d394100b1f48389411472e"
DEFINITIONS = (
    b"PRIME-25519",
    b"PRIME-SECP",
    b"PRIME-P256",
    b"PRIME-CUSTOM",
    b"_FA",
    b"_FB",
    b"_FR",
    b"_FRH",
)
BIOS_WORDS = (
    "GF-A!",
    "GF-R@",
    "GF-PRIME",
    "LOAD-PRIME",
    "FADD",
    "FSUB",
    "FMUL",
    "FSQR",
    "FINV",
    "FPOW",
    "FMUL-RAW",
    "FCMOV",
    "FCEQ",
    "FMAC",
    "FMUL-ADD-RAW",
)

A_ADDRESS = 0x2B_000
B_ADDRESS = 0x2B_040
RESULT_ADDRESS = 0x2B_080
HIGH_ADDRESS = 0x2B_0C0
PRIME_ADDRESS = 0x2B_100
INVERSE_ADDRESS = 0x2B_140
CONDITION_ADDRESS = 0x2B_180
X_RESULT_ADDRESS = 0x2B_1C0


def _verified_slice() -> bytes:
    source = FIXTURE.read_bytes()
    assert len(source) == 1403
    assert source.count(b"\n") == LAST_LINE - FIRST_LINE + 1
    assert hashlib.sha256(source).hexdigest() == SLICE_SHA256
    assert _git_blob_id(source) == SLICE_GIT_BLOB

    complete_kdos = KDOS_SOURCE.read_bytes()
    assert _git_blob_id(complete_kdos) == KDOS_GIT_BLOB
    lines = complete_kdos.splitlines(keepends=True)
    assert lines[FIRST_LINE - 2] == b"\n"
    assert lines[LAST_LINE] == b"\n"
    assert source == b"".join(lines[FIRST_LINE - 1 : LAST_LINE])
    return source


def _evaluate_field(runtime: MegaForthRuntime) -> MegaForthRuntime:
    result = runtime.evaluate(
        _verified_slice(),
        source_name=f"kdos.f@{MEGAPAD_REVISION}:{FIRST_LINE}-{LAST_LINE}",
    )
    assert tuple(word.name for word in result.definitions) == DEFINITIONS
    assert runtime.main_context.data.snapshot() == ()
    assert runtime.main_context.returns.snapshot() == ()
    return runtime


def _load_field(runtime: MegaForthRuntime | None = None) -> MegaForthRuntime:
    return _evaluate_field(_load_x25519(runtime))


@pytest.fixture
def loaded_field() -> MegaForthRuntime:
    return _load_field()


def _write_u256(runtime: MegaForthRuntime, address: int, value: int) -> None:
    assert 0 <= value <= FIELD_MASK
    runtime.memory.write_bytes(address, value.to_bytes(FIELD_BYTES, "little"))


def _read_u256(runtime: MegaForthRuntime, address: int) -> int:
    return int.from_bytes(
        runtime.memory.read_bytes(address, FIELD_BYTES),
        "little",
    )


def test_field_slice_is_exact_and_publishes_complete_ledger(
    loaded_field: MegaForthRuntime,
) -> None:
    for name in DEFINITIONS:
        assert loaded_field.find(name) is not None
    for name in BIOS_WORDS:
        assert loaded_field.find(name) is not None

    assert _execute(loaded_field, "PRIME-25519") == ()
    assert loaded_field.field.prime_selection(0) == 0
    assert _execute(loaded_field, "PRIME-SECP") == ()
    assert loaded_field.field.prime_selection(0) == 1
    assert _execute(loaded_field, "PRIME-P256") == ()
    assert loaded_field.field.prime_selection(0) == 2
    assert _execute(loaded_field, "PRIME-CUSTOM") == ()
    assert loaded_field.field.prime_selection(0) == 3

    for name, following in zip(DEFINITIONS[4:], DEFINITIONS[5:]):
        word = loaded_field.find(name)
        next_word = loaded_field.find(following)
        assert word is not None
        assert next_word is not None
        assert next_word.header_address - word.body_address == FIELD_BYTES
        assert loaded_field.memory.read_bytes(word.body_address, FIELD_BYTES) == (
            bytes(FIELD_BYTES)
        )
    final = loaded_field.find("_FRH")
    assert final is not None
    assert loaded_field.dictionary.here - final.body_address == FIELD_BYTES
    assert loaded_field.memory.read_bytes(final.body_address, FIELD_BYTES) == (
        bytes(FIELD_BYTES)
    )
    assert loaded_field.uart_output == b""


def test_shared_field_values_cover_builtin_and_native_edge_semantics() -> None:
    assert BUILTIN_PRIMES == (PRIME_25519, PRIME_SECP256K1, PRIME_P256)
    assert active_prime(0, 0) == PRIME_25519
    assert active_prime(1, 0) == PRIME_SECP256K1
    assert active_prime(2, 0) == PRIME_P256
    assert active_prime(3, 251) == 251
    assert active_prime(3, 0) == PRIME_25519

    assert field_add(PRIME_25519 - 1, 1, PRIME_25519) == 0
    assert field_subtract(5, 12, PRIME_25519) == PRIME_25519 - 7
    assert field_multiply(123, 456, PRIME_25519) == 123 * 456
    assert field_square(123, PRIME_25519) == 123 * 123
    assert field_inverse(5, PRIME_25519) * 5 % PRIME_25519 == 1
    assert field_power(7, 13, PRIME_25519) == pow(7, 13, PRIME_25519)

    # The C++/RTL ALU assumes canonical addends and subtracts p only once.
    # This deliberately differs from the Python emulator's full `% p` here.
    assert field_add(20, 20, 17) == 23
    assert field_subtract(3, 40, 17) == (17 - 37) & FIELD_MASK


def test_shared_montgomery_and_raw_results_include_low_to_high_carry() -> None:
    prime = 251
    inverse = (-pow(prime, -1, MONTGOMERY_RADIX)) % MONTGOMERY_RADIX
    first = 11 * MONTGOMERY_RADIX % prime
    second = 17 * MONTGOMERY_RADIX % prime
    assert montgomery_multiply(first, second, prime, inverse) == (
        11 * 17 * MONTGOMERY_RADIX % prime
    )

    assert raw_product(FIELD_MASK, FIELD_MASK) == (1, FIELD_MASK - 1)
    assert raw_multiply_add(FIELD_MASK, 1, 1, 0) == (0, 1)


def test_bios_accumulator_transfer_and_custom_prime_latch(
    loaded_field: MegaForthRuntime,
) -> None:
    value = int.from_bytes(bytes(range(FIELD_BYTES)), "little")
    _write_u256(loaded_field, A_ADDRESS, value)
    loaded_field.memory.fill(RESULT_ADDRESS, FIELD_BYTES, 0xA5)

    assert _execute(loaded_field, "GF-A!", A_ADDRESS) == ()
    assert loaded_field.field.accumulator(0) == bytes(range(FIELD_BYTES))
    assert _execute(loaded_field, "GF-R@", RESULT_ADDRESS) == ()
    assert _read_u256(loaded_field, RESULT_ADDRESS) == value

    prime = 251
    inverse = (-pow(prime, -1, MONTGOMERY_RADIX)) % MONTGOMERY_RADIX
    _write_u256(loaded_field, PRIME_ADDRESS, prime)
    _write_u256(loaded_field, INVERSE_ADDRESS, inverse)
    assert _execute(loaded_field, "PRIME-P256") == ()
    assert _execute(
        loaded_field,
        "LOAD-PRIME",
        PRIME_ADDRESS,
        INVERSE_ADDRESS,
    ) == ()
    assert loaded_field.field.custom_prime(0) == prime
    assert loaded_field.field.montgomery_inverse(0) == inverse
    assert loaded_field.field.prime_selection(0) == 2
    assert loaded_field.field.accumulator(0) == prime.to_bytes(32, "little")
    assert loaded_field.field.operand_address(0) == INVERSE_ADDRESS

    assert _execute(loaded_field, "GF-PRIME", 7) == ()
    assert loaded_field.field.prime_selection(0) == 3


@pytest.mark.parametrize(
    ("name", "first", "second", "expected"),
    (
        ("FADD", 12, 30, 42),
        ("FSUB", 5, 12, PRIME_25519 - 7),
        ("FMUL", 123, 456, 123 * 456),
        ("FPOW", 7, 13, pow(7, 13, PRIME_25519)),
    ),
)
def test_binary_bios_words_use_address_operands(
    loaded_field: MegaForthRuntime,
    name: str,
    first: int,
    second: int,
    expected: int,
) -> None:
    _write_u256(loaded_field, A_ADDRESS, first)
    _write_u256(loaded_field, B_ADDRESS, second)
    loaded_field.memory.fill(RESULT_ADDRESS, FIELD_BYTES, 0xA5)
    assert _execute(
        loaded_field,
        name,
        A_ADDRESS,
        B_ADDRESS,
        RESULT_ADDRESS,
    ) == ()
    assert _read_u256(loaded_field, RESULT_ADDRESS) == expected
    assert loaded_field.field.previous_low(0) == expected


@pytest.mark.parametrize(
    ("name", "value", "expected"),
    (
        ("FSQR", 123, 123 * 123),
        ("FINV", 5, pow(5, PRIME_25519 - 2, PRIME_25519)),
    ),
)
def test_unary_bios_words_use_address_operands(
    loaded_field: MegaForthRuntime,
    name: str,
    value: int,
    expected: int,
) -> None:
    _write_u256(loaded_field, A_ADDRESS, value)
    assert _execute(
        loaded_field,
        name,
        A_ADDRESS,
        RESULT_ADDRESS,
    ) == ()
    assert _read_u256(loaded_field, RESULT_ADDRESS) == expected


def test_only_multiply_and_square_use_custom_montgomery_mode(
    loaded_field: MegaForthRuntime,
) -> None:
    prime = 251
    inverse = (-pow(prime, -1, MONTGOMERY_RADIX)) % MONTGOMERY_RADIX
    first = 11 * MONTGOMERY_RADIX % prime
    second = 17 * MONTGOMERY_RADIX % prime
    _write_u256(loaded_field, PRIME_ADDRESS, prime)
    _write_u256(loaded_field, INVERSE_ADDRESS, inverse)
    _write_u256(loaded_field, A_ADDRESS, first)
    _write_u256(loaded_field, B_ADDRESS, second)
    assert _execute(
        loaded_field,
        "LOAD-PRIME",
        PRIME_ADDRESS,
        INVERSE_ADDRESS,
    ) == ()
    assert _execute(loaded_field, "PRIME-CUSTOM") == ()

    assert _execute(
        loaded_field,
        "FMUL",
        A_ADDRESS,
        B_ADDRESS,
        RESULT_ADDRESS,
    ) == ()
    assert _read_u256(loaded_field, RESULT_ADDRESS) == (
        11 * 17 * MONTGOMERY_RADIX % prime
    )
    assert _execute(
        loaded_field,
        "FSQR",
        A_ADDRESS,
        RESULT_ADDRESS,
    ) == ()
    assert _read_u256(loaded_field, RESULT_ADDRESS) == (
        11 * 11 * MONTGOMERY_RADIX % prime
    )

    assert _execute(
        loaded_field,
        "FINV",
        A_ADDRESS,
        RESULT_ADDRESS,
    ) == ()
    assert _read_u256(loaded_field, RESULT_ADDRESS) == pow(
        first,
        prime - 2,
        prime,
    )


def test_raw_multiply_mac_and_raw_mac_share_previous_result(
    loaded_field: MegaForthRuntime,
) -> None:
    _write_u256(loaded_field, A_ADDRESS, 3)
    _write_u256(loaded_field, B_ADDRESS, 5)
    assert _execute(
        loaded_field,
        "FMUL-RAW",
        A_ADDRESS,
        B_ADDRESS,
        RESULT_ADDRESS,
        HIGH_ADDRESS,
    ) == ()
    assert _read_u256(loaded_field, RESULT_ADDRESS) == 15
    assert _read_u256(loaded_field, HIGH_ADDRESS) == 0

    _write_u256(loaded_field, A_ADDRESS, 7)
    _write_u256(loaded_field, B_ADDRESS, 11)
    assert _execute(
        loaded_field,
        "FMAC",
        A_ADDRESS,
        B_ADDRESS,
        RESULT_ADDRESS,
    ) == ()
    assert _read_u256(loaded_field, RESULT_ADDRESS) == 92

    _write_u256(loaded_field, A_ADDRESS, FIELD_MASK)
    _write_u256(loaded_field, B_ADDRESS, 1)
    assert _execute(
        loaded_field,
        "FMUL-RAW",
        A_ADDRESS,
        B_ADDRESS,
        RESULT_ADDRESS,
        HIGH_ADDRESS,
    ) == ()
    _write_u256(loaded_field, A_ADDRESS, 1)
    assert _execute(
        loaded_field,
        "FMUL-ADD-RAW",
        A_ADDRESS,
        B_ADDRESS,
        RESULT_ADDRESS,
        HIGH_ADDRESS,
    ) == ()
    assert _read_u256(loaded_field, RESULT_ADDRESS) == 0
    assert _read_u256(loaded_field, HIGH_ADDRESS) == 1
    assert loaded_field.field.previous_low(0) == 0
    assert loaded_field.field.previous_high(0) == 1


def test_raw_low_and_high_destinations_may_alias(
    loaded_field: MegaForthRuntime,
) -> None:
    _write_u256(loaded_field, A_ADDRESS, FIELD_MASK)
    _write_u256(loaded_field, B_ADDRESS, FIELD_MASK)
    assert _execute(
        loaded_field,
        "FMUL-RAW",
        A_ADDRESS,
        B_ADDRESS,
        RESULT_ADDRESS,
        RESULT_ADDRESS,
    ) == ()
    low, high = raw_product(FIELD_MASK, FIELD_MASK)
    assert _read_u256(loaded_field, RESULT_ADDRESS) == low
    assert loaded_field.field.previous_low(0) == low
    assert loaded_field.field.previous_high(0) == high


def test_conditional_move_and_equality_preserve_the_hardware_data_contract(
    loaded_field: MegaForthRuntime,
) -> None:
    _write_u256(loaded_field, A_ADDRESS, 2)
    _write_u256(loaded_field, B_ADDRESS, 3)
    assert _execute(
        loaded_field,
        "FADD",
        A_ADDRESS,
        B_ADDRESS,
        RESULT_ADDRESS,
    ) == ()
    assert loaded_field.field.previous_low(0) == 5

    _write_u256(loaded_field, A_ADDRESS, 42)
    _write_u256(loaded_field, B_ADDRESS, 99)
    assert _execute(loaded_field, "GF-A!", A_ADDRESS) == ()
    loaded_field.memory.write8(CONDITION_ADDRESS, 0)
    assert _execute(
        loaded_field,
        "FCMOV",
        B_ADDRESS,
        CONDITION_ADDRESS,
    ) == ()
    assert int.from_bytes(loaded_field.field.accumulator(0), "little") == 42
    assert loaded_field.field.previous_low(0) == 5

    loaded_field.memory.write8(CONDITION_ADDRESS, 0x80)
    assert _execute(
        loaded_field,
        "FCMOV",
        B_ADDRESS,
        CONDITION_ADDRESS,
    ) == ()
    assert int.from_bytes(loaded_field.field.accumulator(0), "little") == 99
    assert loaded_field.field.previous_low(0) == 99

    for right, expected in ((42, 1), (43, 0)):
        _write_u256(loaded_field, A_ADDRESS, 42)
        _write_u256(loaded_field, B_ADDRESS, right)
        assert _execute(
            loaded_field,
            "FCEQ",
            A_ADDRESS,
            B_ADDRESS,
            RESULT_ADDRESS,
        ) == ()
        assert _read_u256(loaded_field, RESULT_ADDRESS) == expected
        assert loaded_field.field.previous_low(0) == expected
        # This is the raw GF.CEQ diagnostic.  BIOS result stores overwrite
        # architectural flags before the Forth word returns.
        assert loaded_field.field.zero_flag(0) is bool(expected)


def test_false_conditional_move_still_reads_operand(
    loaded_field: MegaForthRuntime,
) -> None:
    loaded_field.memory.write8(CONDITION_ADDRESS, 0)
    context = loaded_field.main_context
    context.data.push(0xDEAD_BEEF)
    context.data.push(CONDITION_ADDRESS)
    with pytest.raises(UnmappedAddressError):
        loaded_field.execute("FCMOV", step_budget=250_000)
    assert context.data.snapshot() == ()
    assert context.returns.snapshot() == ()
    assert loaded_field.field.operand_address(0) == 0xDEAD_BEEF


def test_binary_results_can_alias_either_complete_input(
    loaded_field: MegaForthRuntime,
) -> None:
    _write_u256(loaded_field, A_ADDRESS, 123)
    _write_u256(loaded_field, B_ADDRESS, 456)
    assert _execute(
        loaded_field,
        "FMUL",
        A_ADDRESS,
        B_ADDRESS,
        A_ADDRESS,
    ) == ()
    assert _read_u256(loaded_field, A_ADDRESS) == 123 * 456
    assert _read_u256(loaded_field, B_ADDRESS) == 456

    _write_u256(loaded_field, A_ADDRESS, 123)
    _write_u256(loaded_field, B_ADDRESS, 456)
    assert _execute(
        loaded_field,
        "FMUL",
        A_ADDRESS,
        B_ADDRESS,
        B_ADDRESS,
    ) == ()
    assert _read_u256(loaded_field, A_ADDRESS) == 123
    assert _read_u256(loaded_field, B_ADDRESS) == 123 * 456


def test_raw_high_fault_keeps_acc_but_not_previous_result() -> None:
    memory = SparseAddressSpace(bank0_size=0x80)
    service = HostedFieldALUService(core_count=1)
    memory.write_bytes(0x00, FIELD_MASK.to_bytes(32, "little"))
    memory.write_bytes(0x20, FIELD_MASK.to_bytes(32, "little"))
    service.load_accumulator(0, 0x00, memory)
    service.set_operand_address(0, 0x20)
    service.set_result_address(0, 0x70)

    with pytest.raises(UnmappedAddressError):
        service.multiply_raw(0, memory)
    low, high = raw_product(FIELD_MASK, FIELD_MASK)
    assert int.from_bytes(service.accumulator(0), "little") == low
    assert memory.read_bytes(0x70, 16) == high.to_bytes(32, "little")[:16]
    assert service.previous_low(0) == 0
    assert service.previous_high(0) == 0


def test_raw_low_fault_follows_high_and_previous_commit() -> None:
    memory = create_address_space(external_size=0x100)
    runtime = _load_field(MegaForthRuntime(memory=memory))
    _write_u256(runtime, A_ADDRESS, FIELD_MASK)
    _write_u256(runtime, B_ADDRESS, FIELD_MASK)
    low_address = EXTERNAL_BASE + 0xF0
    high_address = EXTERNAL_BASE + 0x80
    memory.fill(low_address, 16, 0xA5)
    memory.fill(high_address, 32, 0xA5)
    context = runtime.main_context
    for value in (A_ADDRESS, B_ADDRESS, low_address, high_address):
        context.data.push(value)

    with pytest.raises(UnmappedAddressError):
        runtime.execute("FMUL-RAW", step_budget=250_000)
    low, high = raw_product(FIELD_MASK, FIELD_MASK)
    assert context.data.snapshot() == ()
    assert context.returns.snapshot() == ()
    assert memory.read_bytes(high_address, 32) == high.to_bytes(32, "little")
    assert memory.read_bytes(low_address, 16) == low.to_bytes(32, "little")[:16]
    assert int.from_bytes(runtime.field.accumulator(0), "little") == low
    assert runtime.field.previous_low(0) == low
    assert runtime.field.previous_high(0) == high


def test_custom_prime_latches_before_a_deferred_inverse_fault() -> None:
    memory = SparseAddressSpace(bank0_size=0x80)
    service = HostedFieldALUService(core_count=1)
    memory.write_bytes(0x00, (251).to_bytes(32, "little"))
    service.load_accumulator(0, 0x00, memory)
    service.set_operand_address(0, 0x70)

    with pytest.raises(UnmappedAddressError):
        service.latch_custom_prime(0, memory)
    assert service.custom_prime(0) == 251
    assert service.montgomery_inverse(0) == 0


def test_x25519_and_field_mac_share_one_per_core_previous_result(
    loaded_field: MegaForthRuntime,
) -> None:
    loaded_field.memory.write_bytes(A_ADDRESS, RFC_SCALAR_ONE)
    loaded_field.memory.write_bytes(B_ADDRESS, RFC_POINT_ONE)
    assert _execute(
        loaded_field,
        "X25519",
        A_ADDRESS,
        B_ADDRESS,
        X_RESULT_ADDRESS,
    ) == ()
    assert loaded_field.memory.read_bytes(X_RESULT_ADDRESS, 32) == RFC_RESULT_ONE
    previous = int.from_bytes(RFC_RESULT_ONE, "little")
    assert loaded_field.field.previous_low(0) == previous

    _write_u256(loaded_field, A_ADDRESS, 1)
    _write_u256(loaded_field, B_ADDRESS, 1)
    assert _execute(loaded_field, "PRIME-25519") == ()
    assert _execute(
        loaded_field,
        "FMAC",
        A_ADDRESS,
        B_ADDRESS,
        RESULT_ADDRESS,
    ) == ()
    assert _read_u256(loaded_field, RESULT_ADDRESS) == field_add(
        1,
        previous,
        PRIME_25519,
    )


def test_service_reset_clears_all_per_core_field_state() -> None:
    memory = SparseAddressSpace(bank0_size=0x100)
    service = HostedFieldALUService(core_count=2)
    memory.write_bytes(0, (251).to_bytes(32, "little"))
    memory.write_bytes(32, (17).to_bytes(32, "little"))
    service.load_accumulator(1, 0, memory)
    service.set_operand_address(1, 32)
    service.set_result_address(1, 64)
    service.select_prime(1, 3)
    service.latch_custom_prime(1, memory)
    service.add(1, memory)
    service.equal(1, memory)
    service.reset()

    for core_id in range(2):
        assert service.accumulator(core_id) == bytes(32)
        assert service.operand_address(core_id) == 0
        assert service.result_address(core_id) == 0
        assert service.prime_selection(core_id) == 0
        assert service.custom_prime(core_id) == 0
        assert service.montgomery_inverse(core_id) == 0
        assert service.previous_low(core_id) == 0
        assert service.previous_high(core_id) == 0
        assert service.zero_flag(core_id) is False


def _field_snapshot(runtime: MegaForthRuntime, core_id: int = 0) -> tuple:
    f = runtime.field
    return (
        f.accumulator_words(core_id),
        f.previous_low(core_id),
        f.previous_high(core_id),
        f.operand_address(core_id),
        f.result_address(core_id),
    )


def test_native_field_raw_matches_python_across_chains_overlaps_and_wraparound() -> None:
    def run_case(backend: str):
        memory = create_address_space(external_size=0x4000)
        runtime = MegaForthRuntime(memory=memory, execution_backend=backend)
        base = EXTERNAL_BASE + 0x100
        a1 = base + 0x00
        b1 = base + 0x20
        a2 = base + 0x40
        b2 = base + 0x60
        lo = base + 0x80
        hi = base + 0xA0
        ov = base + 0x100
        # Back every target page so sparse writes stay on the native path.
        memory.fill(base, 0x200, 0)
        _write_u256(runtime, a1, FIELD_MASK)
        _write_u256(runtime, b1, FIELD_MASK)
        _write_u256(runtime, a2, (1 << 255) + 0x0123456789ABCDEF)
        _write_u256(runtime, b2, FIELD_MASK - 17)
        runtime.evaluate(
            (
                f": run-raw "
                f"  {a1} {b1} {lo} {hi} FMUL-RAW "
                f"  {a2} {b2} {lo} {hi} FMUL-ADD-RAW "
                f"  {a1} {b1} {lo} {hi} FMUL-ADD-RAW "
                # Overlapping destinations: lo == hi (low must overwrite high)
                f"  {a2} {b2} {ov} {ov} FMUL-RAW "
                # Partial overlap: lo starts 16 bytes inside hi
                f"  {a1} {b2} {ov + 0x50} {ov + 0x40} FMUL-ADD-RAW "
                # Input/output aliasing: a == lo, b == hi
                f"  {a2} {b2} {a2} {b2} FMUL-ADD-RAW ;\n"
            ).encode("ascii"),
            source_name="native_field_raw",
            step_budget=500_000,
        )
        if backend == "native":
            runtime._native_execution.profile_enabled = True
        before_steps = runtime.diagnostics.semantic_cycles
        runtime.execute("run-raw", step_budget=500_000)
        steps = runtime.diagnostics.semantic_cycles - before_steps
        mem_snap = memory.read_bytes(base, 0x200)
        field_snap = _field_snapshot(runtime)
        exits = (
            dict(runtime._native_execution.exit_counts)
            if backend == "native"
            else None
        )
        planned = (
            runtime._native_execution._field_raw_planned
            if backend == "native"
            else None
        )
        return steps, mem_snap, field_snap, exits, planned

    py_steps, py_mem, py_field, _, _ = run_case("python")
    nat_steps, nat_mem, nat_field, exits, planned = run_case("native")
    assert planned is True
    assert not any("FMUL-RAW" in k or "FMUL-ADD-RAW" in k for k in exits), exits
    assert nat_steps == py_steps
    assert nat_mem == py_mem
    assert nat_field == py_field


def test_native_field_raw_interleaves_with_tile_registers_in_exact_order() -> None:
    def run_case(backend: str):
        memory = create_address_space(external_size=0x2000)
        runtime = MegaForthRuntime(memory=memory, execution_backend=backend)
        base = EXTERNAL_BASE + 0x100
        a = base + 0x00
        b = base + 0x20
        lo = base + 0x40
        hi = base + 0x60
        t0 = base + 0x100
        t1 = base + 0x140
        td = base + 0x180
        memory.fill(base, 0x300, 0)
        _write_u256(runtime, a, 0x112233445566778899AABBCCDDEEFF01)
        _write_u256(runtime, b, 0xCAFEBABE00112233445566778899AABB)
        memory.write_bytes(t0, bytes(range(64)))
        memory.write_bytes(t1, bytes([3] * 64))
        runtime.evaluate(
            (
                f": interleave "
                # Tile sets TSRC0/TDST, then FMUL-RAW overwrites both
                f"  0 TMODE! {t0} TSRC0! {t1} TSRC1! {td} TDST! TADD "
                f"  {a} {b} {lo} {hi} FMUL-RAW "
                # Tile restores TSRC0/TDST after FMUL-RAW and runs again
                f"  {t0} TSRC0! {td} TDST! TADD "
                f"  {a} {b} {lo} {hi} FMUL-ADD-RAW "
                f"  {t0 + 64} TSRC0! ;\n"
            ).encode("ascii"),
            source_name="field_tile_interleave",
            step_budget=500_000,
        )
        runtime.execute("interleave", step_budget=500_000)
        return (
            memory.read_bytes(base, 0x300),
            _field_snapshot(runtime),
            runtime.tile.source0,
            runtime.tile.destination,
        )

    assert run_case("native") == run_case("python")


def test_native_field_raw_declines_cleanly_on_faults_sparse_pages_and_hooks(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    # Mid-interval FMUL-RAW followed by faulting FMUL-RAW must settle the
    # first op's registers before Python executes and raises on the second.
    def run_fault(backend: str):
        memory = create_address_space(external_size=0x200)
        runtime = MegaForthRuntime(memory=memory, execution_backend=backend)
        base = EXTERNAL_BASE + 0x00
        a = base + 0x00
        b = base + 0x20
        lo = base + 0x40
        hi = base + 0x60
        bad_lo = EXTERNAL_BASE + 0x1F0
        memory.fill(base, 0x100, 0)
        _write_u256(runtime, a, 0x123456789ABCDEF)
        _write_u256(runtime, b, FIELD_MASK)
        runtime.evaluate(
            f": two {a} {b} {lo} {hi} FMUL-RAW {a} {b} {bad_lo} {hi} FMUL-ADD-RAW ;\n".encode(),
            source_name="field_fault",
            step_budget=500_000,
        )
        with pytest.raises(UnmappedAddressError):
            runtime.execute("two", step_budget=500_000)
        return (
            memory.read_bytes(base, 0x200),
            _field_snapshot(runtime),
        )

    assert run_fault("native") == run_fault("python")

    # Return-stack overlap and unallocated sparse write page both fall back
    # cleanly to Python with identical results.
    def run_sparse_and_rstack(backend: str):
        memory = create_address_space(external_size=0x4000)
        runtime = MegaForthRuntime(memory=memory, execution_backend=backend)
        a = EXTERNAL_BASE + 0x00
        b = EXTERNAL_BASE + 0x20
        # Leave page at EXTERNAL_BASE + 0x2000 unallocated so write triggers fallback.
        lo = EXTERNAL_BASE + 0x2000
        hi = EXTERNAL_BASE + 0x2020
        _write_u256(runtime, a, 999999937)
        _write_u256(runtime, b, 1000000007)
        runtime.evaluate(
            f": sparse {a} {b} {lo} {hi} FMUL-RAW {a} {b} {lo} {hi} FMUL-ADD-RAW ;\n".encode(),
            source_name="field_sparse",
            step_budget=500_000,
        )
        runtime.execute("sparse", step_budget=500_000)
        return (
            _read_u256(runtime, lo),
            _read_u256(runtime, hi),
            _field_snapshot(runtime),
        )

    assert run_sparse_and_rstack("native") == run_sparse_and_rstack("python")

    # Monkeypatching HostedFieldALUService declines native FMUL-RAW.
    memory = create_address_space(external_size=0x1000)
    runtime = MegaForthRuntime(memory=memory, execution_backend="native")
    base = EXTERNAL_BASE
    memory.fill(base, 0x100, 0)
    _write_u256(runtime, base, 7)
    _write_u256(runtime, base + 0x20, 11)
    calls = []
    original = HostedFieldALUService.multiply_raw

    def spy(self, core_id, mem):
        calls.append(core_id)
        return original(self, core_id, mem)

    monkeypatch.setattr(HostedFieldALUService, "multiply_raw", spy)
    runtime.evaluate(
        f": hooked {base} {base + 0x20} {base + 0x40} {base + 0x60} FMUL-RAW ;\n".encode(),
        source_name="field_hooked",
        step_budget=500_000,
    )
    runtime.execute("hooked", step_budget=500_000)
    assert calls == [0]
    assert _read_u256(runtime, base + 0x40) == 77

    # Wrapping address (2^64 - 16) falls back cleanly and raises UnmappedAddressError.
    wrap_mem = create_address_space(external_size=0x1000)
    wrap_rt = MegaForthRuntime(memory=wrap_mem, execution_backend="native")
    wrap_mem.fill(EXTERNAL_BASE, 0x100, 0)
    _write_u256(wrap_rt, EXTERNAL_BASE, 5)
    _write_u256(wrap_rt, EXTERNAL_BASE + 0x20, 9)
    wrap_addr = (1 << 64) - 16
    wrap_rt.evaluate(
        f": wrap {EXTERNAL_BASE} {EXTERNAL_BASE + 0x20} {wrap_addr} {EXTERNAL_BASE + 0x60} FMUL-RAW ;\n".encode(),
        source_name="field_wrap",
        step_budget=500_000,
    )
    with pytest.raises(UnmappedAddressError):
        wrap_rt.execute("wrap", step_budget=500_000)
    assert wrap_rt.field.previous_low(0) == 45
    assert wrap_rt.field.previous_high(0) == 0


def test_native_field_raw_isolated_across_cores() -> None:
    from simulator.platform import Topology

    def run_case(backend: str):
        memory = create_address_space(
            topology=Topology(full_cores=2), external_size=0x2000
        )
        runtime = MegaForthRuntime(
            memory=memory, execution_backend=backend, turn_quantum_steps=300
        )
        base = EXTERNAL_BASE + 0x100
        memory.fill(base, 0x200, 0)
        _write_u256(runtime, base + 0x00, 123456789)
        _write_u256(runtime, base + 0x20, 987654321)
        _write_u256(runtime, base + 0x40, FIELD_MASK - 3)
        _write_u256(runtime, base + 0x60, FIELD_MASK - 5)
        runtime.evaluate(
            (
                f": burn 600 0 DO LOOP ;\n"
                f": c0-step {base + 0x00} {base + 0x20} {base + 0x80} {base + 0xA0} FMUL-RAW "
                f"  burn {base + 0x00} {base + 0x20} {base + 0x80} {base + 0xA0} FMUL-ADD-RAW ;\n"
                f": c1-step {base + 0x40} {base + 0x60} {base + 0xC0} {base + 0xE0} FMUL-RAW "
                f"  burn {base + 0x40} {base + 0x60} {base + 0xC0} {base + 0xE0} FMUL-ADD-RAW ;\n"
                f": both ['] c1-step 1 WAKE-CORE c0-step BEGIN 1 CORE-STATUS 0= UNTIL ;\n"
            ).encode("ascii"),
            source_name="field_multicore",
            step_budget=2_000_000,
        )
        runtime.execute("both", step_budget=2_000_000)
        return (
            memory.read_bytes(base, 0x200),
            _field_snapshot(runtime, 0),
            _field_snapshot(runtime, 1),
        )

    assert run_case("native") == run_case("python")


