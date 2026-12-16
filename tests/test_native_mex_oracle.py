# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Differential oracles for the native MEX implementation.

The pure-Python CPU is the executable ISA oracle.  Every test runs the same
assembled instruction and initial state through the Python and accelerated
CPUs, then compares the complete MEX-visible result.  The comparison includes
both destination tiles where an operation can widen, all four accumulators,
flags, TCTRL, PC advancement, halt behaviour, and cycle accounting.

These tests intentionally exercise boundary values.  Native safety probes that
could crash the interpreter run in a subprocess so a bad accelerator produces
an ordinary, diagnostic pytest failure rather than taking down the test worker.
"""

from __future__ import annotations

import random

import json
import subprocess
import sys
import textwrap
from collections.abc import Callable
from typing import Any, Literal

import pytest

import _mp64_accel
from emulator.accel_wrapper import Megapad64 as NativeMegapad64
from asm import assemble
from emulator.megapad64 import (
    CLUSTER_SPAD_ADDR,
    CSR_TACC_STATUS,
    CSR_TCTRL,
    CSR_TMODE,
    EW_BF16,
    EW_FP16,
    EW_FP32,
    EW_FP64,
    EW_U16,
    EW_U32,
    EW_U64,
    EW_U8,
    HaltError,
    IVEC_ALIGN_FAULT,
    IVEC_BUS_FAULT,
    IVEC_ILLEGAL_OP,
    MASK64,
    TACC_CANONICAL_NAN,
    TACC_IMAGE_BYTES,
    TACC_OWNER_NONE,
    Megapad64 as PythonMegapad64,
    TrapError,
)
from shared import ieee_fp, tile_float


MEM_SIZE = 4096
SRC0 = 0x400
SRC1 = 0x500
DST0 = 0x600
DST1 = DST0 + 64

CPUFactory = type[PythonMegapad64] | type[NativeMegapad64]
Watchers = dict[str, Callable[[], bytes]]
Dispatch = Literal["native", "fallback"]


def _elem_bytes(ew: int) -> int:
    return 2 if ew in (EW_FP16, EW_BF16) else 1 << ew


def _lane_count(ew: int) -> int:
    return 64 // _elem_bytes(ew)


def _integer_tile(ew: int, values: list[int]) -> bytes:
    elem_bytes = _elem_bytes(ew)
    lanes = _lane_count(ew)
    mask = (1 << (8 * elem_bytes)) - 1
    repeated = [values[i % len(values)] & mask for i in range(lanes)]
    return b"".join(value.to_bytes(elem_bytes, "little") for value in repeated)


def _integer_accumulator_image(ew: int, values: list[int]) -> bytes:
    accumulator_bytes = 4 if ew == EW_U8 else 8
    lanes = _lane_count(ew)
    mask = (1 << (8 * accumulator_bytes)) - 1
    active = b"".join(
        (values[lane % len(values)] & mask).to_bytes(
            accumulator_bytes,
            "little",
        )
        for lane in range(lanes)
    )
    return active + bytes(TACC_IMAGE_BYTES - len(active))


def _fp_accumulator_image(values: list[int]) -> bytes:
    active = b"".join(
        (values[lane % len(values)] & 0xFFFF_FFFF).to_bytes(4, "little")
        for lane in range(32)
    )
    return active + bytes(TACC_IMAGE_BYTES - len(active))


def _floating_tile(ew: int, values: list[float]) -> bytes:
    fmt = ieee_fp.FORMAT_BY_EW[ew]
    lanes = _lane_count(ew)
    repeated = [values[i % len(values)] for i in range(lanes)]
    return b"".join(
        ieee_fp.from_double(fmt, value).to_bytes(2, "little")
        for value in repeated
    )


def _floating_tile_exact(ew: int, values: list[float]) -> bytes:
    """Encode explicit lanes and zero-fill every lane the caller omitted."""
    lanes = _lane_count(ew)
    assert len(values) <= lanes
    return _floating_tile(ew, values + [0.0] * (lanes - len(values)))


def _watch_bank(cpu: Any, addr: int, size: int = 64) -> Callable[[], bytes]:
    return lambda: bytes(cpu.mem[(addr + offset) % cpu.mem_size]
                         for offset in range(size))


def _seed_common_state(
    cpu: Any,
    *,
    tmode: int,
    src0: bytes,
    src1: bytes,
    dst0: bytes | None = None,
    dst1: bytes | None = None,
    tctrl: int = 0,
    acc: tuple[int, int, int, int] = (
        0x1111_1111_1111_1111,
        0x2222_2222_2222_2222,
        0x3333_3333_3333_3333,
        0x4444_4444_4444_4444,
    ),
) -> Watchers:
    """Install distinct operands and observable sentinel state."""
    assert len(src0) == len(src1) == 64
    dst0 = bytes([0xA5]) * 64 if dst0 is None else dst0
    dst1 = bytes([0x5A]) * 64 if dst1 is None else dst1
    assert len(dst0) == len(dst1) == 64

    cpu.tmode = tmode
    cpu.tctrl = tctrl
    cpu.tsrc0 = SRC0
    cpu.tsrc1 = SRC1
    cpu.tdst = DST0
    cpu.acc = list(acc)
    cpu.flags_unpack(0b1010_1100)

    cpu.mem[SRC0:SRC0 + 64] = src0
    cpu.mem[SRC1:SRC1 + 64] = src1
    cpu.mem[DST0:DST0 + 64] = dst0
    cpu.mem[DST1:DST1 + 64] = dst1

    return {
        "src0": _watch_bank(cpu, SRC0),
        "src1": _watch_bank(cpu, SRC1),
        "dst0": _watch_bank(cpu, DST0),
        "dst1": _watch_bank(cpu, DST1),
    }


def _restore_tacc_state(
    cpu: Any,
    *,
    image: bytes | bytearray,
    owner: int | None = None,
    valid: bool = True,
    dirty: bool = True,
    ew: int = EW_U8,
    signed: int = 0,
    epoch: int = 17,
) -> None:
    image = bytes(image)
    assert len(image) == TACC_IMAGE_BYTES
    owner = cpu.core_id if owner is None else owner
    state = {
        "tacc": image,
        "tacc_owner": owner,
        "tacc_valid": valid,
        "tacc_dirty": dirty,
        "tacc_format_ew": ew,
        "tacc_format_signed": signed,
        "tacc_busy": False,
        "tacc_force_pending": False,
        "tacc_epoch": epoch,
    }
    if isinstance(cpu, NativeMegapad64):
        cpu._cs.tacc_restore(state)
        return
    cpu.tacc[:] = image
    for name, value in state.items():
        if name != "tacc":
            setattr(cpu, name, value)


def _snapshot(cpu: Any, watchers: Watchers) -> dict[str, Any]:
    """Capture all state and memory that MEX execution may observably change."""
    return {
        "regs": tuple(cpu.regs[index] for index in range(32)),
        "selectors": (cpu.psel, cpu.xsel, cpu.spsel),
        "acc": tuple(cpu.acc),
        "flags": (
            cpu.flag_z,
            cpu.flag_c,
            cpu.flag_n,
            cpu.flag_v,
            cpu.flag_p,
            cpu.flag_g,
            cpu.flag_i,
            cpu.flag_s,
        ),
        "flags_packed": cpu.flags_pack(),
        "scalar": (cpu.d_reg, cpu.q_out, cpu.t_reg),
        "cursor": (cpu.sb, cpu.sr, cpu.sc, cpu.sw),
        "tile": (
            cpu.tmode,
            cpu.tctrl,
            cpu.tsrc0,
            cpu.tsrc1,
            cpu.tdst,
            cpu.tstride_r,
            cpu.tstride_c,
            cpu.ttile_h,
            cpu.ttile_w,
        ),
        "tacc": (
            bytes(cpu.tacc),
            cpu.tacc_owner,
            bool(cpu.tacc_valid),
            bool(cpu.tacc_dirty),
            cpu.tacc_format_ew,
            cpu.tacc_format_signed,
            bool(cpu.tacc_busy),
            bool(cpu.tacc_force_pending),
            cpu.tacc_epoch,
        ),
        "interrupt": (cpu.ivt_base, cpu.ivec_id, cpu.trap_addr, cpu.ef_flags),
        "pc": cpu.pc,
        "halted": bool(cpu.halted),
        "idle": bool(cpu.idle),
        "cycle_count": cpu.cycle_count,
        "performance": (
            cpu.perf_enable,
            cpu.perf_cycles,
            cpu.perf_stalls,
            cpu.perf_tileops,
            cpu.perf_extmem,
        ),
        "bist": (
            cpu.bist_status,
            cpu.bist_fail_addr,
            cpu.bist_fail_data,
            cpu.tile_selftest,
            cpu.tile_st_detail,
        ),
        "icache": (
            cpu.icache_enabled,
            cpu.icache_hits,
            cpu.icache_misses,
        ),
        "protection": (cpu.priv_level, cpu.mpu_base, cpu.mpu_limit),
        "identity": (cpu.core_id, cpu.num_cores),
        "ext_modifier": cpu._ext_modifier,
        "memory:bank0": bytes(cpu.mem),
        **{f"memory:{name}": read() for name, read in watchers.items()},
    }


def _state_differences(
    oracle: dict[str, Any],
    native: dict[str, Any],
) -> list[str]:
    oracle_flat = _flatten(oracle)
    native_flat = _flatten(native)
    assert oracle_flat.keys() == native_flat.keys()
    return [
        f"{key}: {_format_difference(oracle_flat[key], native_flat[key])}"
        for key in oracle_flat
        if oracle_flat[key] != native_flat[key]
    ]


def _install_dispatch_probe(
    cpu: NativeMegapad64,
    expected_dispatch: Dispatch,
    watchers: Watchers,
) -> list[dict[str, Any]]:
    """Record the exact state handed to Python, or forbid fallback entirely."""
    original_fallback = cpu._step_python_fallback
    pre_fallback: list[dict[str, Any]] = []

    def instrumented_fallback() -> int:
        pre_fallback.append(_snapshot(cpu, watchers))
        if expected_dispatch == "native":
            pytest.fail("native-designated MEX instruction entered Python fallback")
        return original_fallback()

    cpu._step_python_fallback = instrumented_fallback
    return pre_fallback


def _assert_dispatch(
    expected_dispatch: Dispatch,
    before_mex: dict[str, Any],
    pre_fallback: list[dict[str, Any]],
) -> None:
    expected_count = 1 if expected_dispatch == "fallback" else 0
    assert len(pre_fallback) == expected_count, (
        f"expected {expected_dispatch} dispatch, observed "
        f"{len(pre_fallback)} Python fallback call(s)"
    )
    if expected_dispatch == "fallback":
        differences = _state_differences(before_mex, pre_fallback[0])
        assert not differences, (
            "native MEX mutated state before handing the instruction to "
            "Python fallback:\n  " + "\n  ".join(differences)
        )


def _execute_one_then_halt(
    cpu_type: CPUFactory,
    instruction: str,
    setup: Callable[[Any], Watchers],
    *,
    expected_dispatch: Dispatch | None = None,
) -> dict[str, Any]:
    cpu = cpu_type(mem_size=MEM_SIZE)
    watchers = setup(cpu)
    program = assemble(f"{instruction}\nhalt")
    cpu.load_bytes(0, program)
    cpu.pc = 0

    before_mex = _snapshot(cpu, watchers)
    pre_fallback: list[dict[str, Any]] = []
    if cpu_type is NativeMegapad64:
        assert expected_dispatch is not None
        pre_fallback = _install_dispatch_probe(cpu, expected_dispatch, watchers)

    mex_cycles = cpu.step()
    if cpu_type is NativeMegapad64:
        assert expected_dispatch is not None
        _assert_dispatch(expected_dispatch, before_mex, pre_fallback)
    after_mex = _snapshot(cpu, watchers)

    halt_cycles = cpu.step()
    after_halt = _snapshot(cpu, watchers)

    with pytest.raises(HaltError):
        cpu.step()

    return {
        "instruction_bytes": bytes(program),
        "mex_cycles": mex_cycles,
        "after_mex": after_mex,
        "halt_cycles": halt_cycles,
        "after_halt": after_halt,
        "post_halt_exception": HaltError.__name__,
    }


def _format_difference(oracle: Any, native: Any) -> str:
    if isinstance(oracle, bytes) and isinstance(native, bytes):
        mismatch = next(
            (i for i, (left, right) in enumerate(zip(oracle, native))
             if left != right),
            min(len(oracle), len(native)),
        )
        start = max(0, mismatch - 4)
        end = min(max(len(oracle), len(native)), mismatch + 5)
        return (
            f"first byte mismatch at +{mismatch}: "
            f"oracle[{start}:{end}]={oracle[start:end].hex()} "
            f"native[{start}:{end}]={native[start:end].hex()}"
        )
    return f"oracle={oracle!r}, native={native!r}"


@pytest.mark.parametrize("cpu_type", [PythonMegapad64, NativeMegapad64])
def test_tmode_and_tctrl_keep_only_their_defined_bits(
    cpu_type: CPUFactory,
) -> None:
    """TMODE keeps [6:0] and TCTRL keeps [1:0] on every write path."""
    cpu = cpu_type(mem_size=MEM_SIZE)
    cpu.csr_write(CSR_TMODE, MASK64)
    cpu.csr_write(CSR_TCTRL, MASK64)
    assert cpu.csr_read(CSR_TMODE) == 0x7F
    assert cpu.csr_read(CSR_TCTRL) == 0x03

    code = assemble(
        "ldi64 r1, 0xFFFFFFFFFFFFFF88\n"
        f"csrw {CSR_TMODE}, r1\n"
        f"csrw {CSR_TCTRL}, r1\n"
        f"csrr r2, {CSR_TMODE}\n"
        f"csrr r3, {CSR_TCTRL}\n"
    )
    cpu.load_bytes(0, code)
    cpu.pc = 0
    for _ in range(5):
        cpu.step()
    # 0x88 keeps EW 8 (reserved) and drops bit 7; TCTRL keeps neither bit.
    assert (cpu.regs[2], cpu.regs[3]) == (0x08, 0x00)


_RESERVED_MODE_INSTRUCTIONS = (
    "t.add", "t.dot", "t.sum", "t.zero", "t.shuffle", "t.load2d",
)
# Operations FP32/FP64 do not admit yet (TDIV and TSQRT land in Phase 8) or
# at all (PACK, UNPACK, VSHR, VSHL, VCLZ, and noncanonical EXT.8 encodings).
_WIDE_FLOAT_UNADMITTED = (
    "t.pack", "t.unpack", "t.vshr", "t.vshl", "t.vclz", "t.sqrt r5",
    "t.sqrt inplace", ".db 0xF8, 0xE0, 0x0C",
    "t.vsel inplace", ".db 0xF8, 0xE0, 0x6E",
    ".db 0xF8, 0xE4, 0x46, 0x03", ".db 0xF8, 0xE0, 0x47",
)
_UNADMITTED_CASES = (
    [
        pytest.param(mode, instruction, id=f"{name}-{instruction}")
        for mode, name in ((0x08, "reserved-8"), (0x1F, "reserved-15-signed"))
        for instruction in _RESERVED_MODE_INSTRUCTIONS
    ]
    + [
        pytest.param(mode, instruction, id=f"{name}-{instruction}")
        for mode, name in ((0x06, "fp32"), (0x07, "fp64"))
        for instruction in _WIDE_FLOAT_UNADMITTED
    ]
    + [pytest.param(0x07, "t.wmul", id="fp64-t.wmul")]
    + [
        pytest.param(mode, instruction, id=f"{name}-{instruction}")
        for mode, name in ((0x04, "fp16"), (0x05, "bf16"))
        for instruction in ("t.vshr", "t.vshl", "t.vclz", "t.pack",
                            "t.unpack", "t.sqrt r5")
    ]
    + [
        # TCVT between two integer formats, to a reserved target, and TCMP
        # with nonzero function bits [7:6] are illegal in integer formats too.
        pytest.param(0x00, "t.cvt u16", id="u8-cvt-integer-pair"),
        pytest.param(0x06, "t.cvt fp32", id="fp32-cvt-same-format"),
        pytest.param(0x07, "t.cvt fp64", id="fp64-cvt-same-format"),
        pytest.param(0x00, "t.cvt 9", id="u8-cvt-reserved-target"),
        pytest.param(0x01, ".db 0xF8, 0xE0, 0x8F", id="u16-cmp-high-bits"),
        pytest.param(0x02, "t.div", id="u32-div"),
        pytest.param(0x00, "t.sqrt", id="u8-sqrt"),
    ]
)


@pytest.mark.parametrize(("tmode", "instruction"), _UNADMITTED_CASES)
def test_unadmitted_tile_operations_trap_before_any_access(
    tmode: int,
    instruction: str,
) -> None:
    """Reserved EW codes and every operation a format does not admit trap
    IVEC_ILLEGAL_OP before memory, ACC, or TCTRL changes."""
    reads: list[int] = []

    def setup(cpu: Any) -> Watchers:
        watchers = _seed_common_state(
            cpu,
            tmode=tmode,
            src0=bytes((index * 3 + 1) & 0xFF for index in range(64)),
            src1=bytes((index * 5 + 7) & 0xFF for index in range(64)),
            tctrl=0x2,
        )
        original_read8 = cpu.mem_read8

        def counting_read8(address: int) -> int:
            reads.append(address)
            return original_read8(address)

        cpu.mem_read8 = counting_read8
        return watchers

    result = _assert_trapping_tacc_matches_oracle(
        instruction,
        setup,
        expected_dispatch="fallback",
    )
    before = result["before"]
    after = result["after"]
    assert result["ivec_id"] == IVEC_ILLEGAL_OP
    assert reads == []
    assert after["memory:bank0"] == before["memory:bank0"]
    assert after["acc"] == before["acc"]
    assert after["tile"] == before["tile"]
    assert after["flags"] == before["flags"]


@pytest.mark.parametrize("cpu_type", [PythonMegapad64, NativeMegapad64])
@pytest.mark.parametrize(
    ("ew", "signed"),
    [(EW_U16, 1), (EW_BF16, 0)],
)
def test_tacc_status_packs_the_four_bit_format(
    cpu_type: CPUFactory,
    ew: int,
    signed: int,
) -> None:
    """FORMAT_EW is [8:5], FORMAT_SIGNED [9], FORCE_PENDING [10]."""
    cpu = cpu_type(mem_size=MEM_SIZE)
    _restore_tacc_state(cpu, image=bytes(TACC_IMAGE_BYTES), ew=ew,
                        signed=signed)
    status = cpu.csr_read(CSR_TACC_STATUS)
    assert status & 0x1F == 0b01111
    assert (status >> 5) & 0xF == ew
    assert (status >> 9) & 1 == signed
    assert (status >> 10) & 1 == 0
    assert (status >> 11) & 0x1F == 0
    assert (status >> 16) & 0x1F == cpu.core_id
    assert status >> 21 == 0


@pytest.mark.parametrize(
    "tmode",
    [
        pytest.param(0x03, id="u64-is-not-a-tacc-format"),
        pytest.param(0x08, id="reserved-8-is-not-u8"),
        pytest.param(0x09, id="reserved-9-is-not-u16"),
        pytest.param(0x0F, id="reserved-15"),
    ],
)
def test_tacc_clear_decodes_the_full_four_bit_format(tmode: int) -> None:
    def setup(cpu: Any) -> Watchers:
        watchers = _seed_common_state(
            cpu,
            tmode=tmode,
            src0=bytes(64),
            src1=bytes(64),
        )
        _restore_tacc_state(
            cpu,
            image=bytes(TACC_IMAGE_BYTES),
            valid=False,
            dirty=False,
            ew=0,
        )
        return watchers

    result = _assert_trapping_tacc_matches_oracle("t.acc.clear", setup)
    assert result["ivec_id"] == IVEC_ILLEGAL_OP
    assert result["after"]["tacc"] == result["before"]["tacc"]


@pytest.mark.parametrize(
    "raw",
    [
        pytest.param("e107", id="reserved-tmul-function"),
        pytest.param("e126", id="noncanonical-tamac"),
        pytest.param("e906", id="illegal-tamac-immediate"),
        pytest.param("f8e307", id="reserved-lifecycle-function"),
        pytest.param("f8e322", id="noncanonical-lifecycle"),
        pytest.param("f8e70200", id="noncanonical-lifecycle-selector"),
    ],
)
def test_invalid_tacc_namespace_reaches_python_before_native_mutation(
    raw: str,
) -> None:
    cpu = NativeMegapad64(mem_size=MEM_SIZE)
    watchers = _seed_common_state(
        cpu,
        tmode=EW_U8,
        src0=bytes((index * 3 + 1) & 0xFF for index in range(64)),
        src1=bytes((index * 5 + 7) & 0xFF for index in range(64)),
    )
    _restore_tacc_state(
        cpu,
        image=bytes((index * 11 + 9) & 0xFF for index in range(256)),
    )
    cpu.load_bytes(0, bytes.fromhex(raw))
    cpu.pc = 0
    before = _snapshot(cpu, watchers)
    pre_fallback: list[dict[str, Any]] = []

    def stop_at_fallback() -> int:
        pre_fallback.append(_snapshot(cpu, watchers))
        return 97

    cpu._step_python_fallback = stop_at_fallback

    assert cpu.step() == 97
    assert pre_fallback == [before]
    assert _snapshot(cpu, watchers) == before


@pytest.mark.parametrize("immediate", [0x07, 0x0E, 0x86])
def test_non_tacc_immediate_tmul_stays_native(immediate: int) -> None:
    cpu = NativeMegapad64(mem_size=MEM_SIZE)
    source = bytes([3]) * 64
    watchers = _seed_common_state(
        cpu,
        tmode=EW_U8,
        src0=source,
        src1=bytes(64),
    )
    _restore_tacc_state(
        cpu,
        image=bytes((index * 17 + 3) & 0xFF for index in range(256)),
        ew=EW_U8,
    )
    cpu.load_bytes(0, bytes((0xE9, immediate)))
    cpu.pc = 0
    before = _snapshot(cpu, watchers)
    pre_fallback = _install_dispatch_probe(
        cpu,
        "native",
        watchers,
    )

    assert cpu.step() == 2
    _assert_dispatch("native", before, pre_fallback)
    assert bytes(cpu.mem[DST0:DST0 + 64]) == bytes(
        [(3 * immediate) & 0xFF]
    ) * 64
    assert _snapshot(cpu, watchers)["tacc"] == before["tacc"]


def _flatten(value: Any, prefix: str = "") -> dict[str, Any]:
    if not isinstance(value, dict):
        return {prefix: value}
    flattened: dict[str, Any] = {}
    for key, child in value.items():
        child_prefix = f"{prefix}.{key}" if prefix else key
        flattened.update(_flatten(child, child_prefix))
    return flattened


def _assert_native_matches_oracle(
    instruction: str,
    setup: Callable[[Any], Watchers],
    *,
    expected_dispatch: Dispatch,
) -> dict[str, Any]:
    oracle = _execute_one_then_halt(PythonMegapad64, instruction, setup)
    native = _execute_one_then_halt(
        NativeMegapad64,
        instruction,
        setup,
        expected_dispatch=expected_dispatch,
    )
    differences = _state_differences(oracle, native)
    assert not differences, (
        f"native MEX diverged for {instruction!r}:\n  "
        + "\n  ".join(differences)
    )
    return oracle


def _execute_tacc_sequence(
    cpu_type: CPUFactory,
    instruction: str,
    setup: Callable[[Any], Watchers],
    *,
    repeats: int,
    expected_dispatch: Dispatch | None = None,
) -> dict[str, Any]:
    cpu = cpu_type(mem_size=MEM_SIZE)
    watchers = setup(cpu)
    encoded = bytes(assemble(instruction))
    cpu.load_bytes(0, encoded * repeats)
    cpu.pc = 0
    before = _snapshot(cpu, watchers)
    pre_fallback: list[dict[str, Any]] = []
    if cpu_type is NativeMegapad64 and expected_dispatch is not None:
        pre_fallback = _install_dispatch_probe(
            cpu,
            expected_dispatch,
            watchers,
        )

    cycles = []
    states = []
    for _ in range(repeats):
        before_step = _snapshot(cpu, watchers)
        fallback_count = len(pre_fallback)
        cycles.append(cpu.step())
        if cpu_type is NativeMegapad64 and expected_dispatch is not None:
            _assert_dispatch(
                expected_dispatch,
                before_step,
                pre_fallback[fallback_count:],
            )
        states.append(_snapshot(cpu, watchers))

    return {
        "encoded": encoded,
        "before": before,
        "cycles": tuple(cycles),
        "states": tuple(states),
    }


def _assert_tacc_sequence_matches_oracle(
    instruction: str,
    setup: Callable[[Any], Watchers],
    *,
    repeats: int = 1,
    expected_dispatch: Dispatch,
) -> dict[str, Any]:
    oracle = _execute_tacc_sequence(
        PythonMegapad64,
        instruction,
        setup,
        repeats=repeats,
    )
    native = _execute_tacc_sequence(
        NativeMegapad64,
        instruction,
        setup,
        repeats=repeats,
        expected_dispatch=expected_dispatch,
    )
    assert native["cycles"] == oracle["cycles"]
    for step_index, (oracle_state, native_state) in enumerate(
        zip(oracle["states"], native["states"], strict=True),
        start=1,
    ):
        differences = _state_differences(oracle_state, native_state)
        assert not differences, (
            f"native TACC diverged for {instruction!r}, step {step_index}:\n  "
            + "\n  ".join(differences)
        )
    return oracle


def _execute_trapping_tacc(
    cpu_type: CPUFactory,
    instruction: str,
    setup: Callable[[Any], Watchers],
    *,
    expected_dispatch: Dispatch | None = None,
) -> dict[str, Any]:
    cpu = cpu_type(mem_size=MEM_SIZE)
    watchers = setup(cpu)
    encoded = bytes(assemble(instruction))
    cpu.load_bytes(0, encoded)
    cpu.pc = 0
    before = _snapshot(cpu, watchers)
    pre_fallback: list[dict[str, Any]] = []
    if cpu_type is NativeMegapad64 and expected_dispatch is not None:
        pre_fallback = _install_dispatch_probe(
            cpu,
            expected_dispatch,
            watchers,
        )

    with pytest.raises(TrapError) as raised:
        cpu.step()

    if cpu_type is NativeMegapad64 and expected_dispatch is not None:
        _assert_dispatch(expected_dispatch, before, pre_fallback)
    return {
        "encoded": encoded,
        "ivec_id": raised.value.ivec_id,
        "before": before,
        "after": _snapshot(cpu, watchers),
    }


def _assert_trapping_tacc_matches_oracle(
    instruction: str,
    setup: Callable[[Any], Watchers],
    *,
    expected_dispatch: Dispatch | None = None,
) -> dict[str, Any]:
    oracle = _execute_trapping_tacc(
        PythonMegapad64,
        instruction,
        setup,
    )
    native = _execute_trapping_tacc(
        NativeMegapad64,
        instruction,
        setup,
        expected_dispatch=expected_dispatch,
    )
    assert native["ivec_id"] == oracle["ivec_id"]
    differences = _state_differences(oracle["after"], native["after"])
    assert not differences, (
        f"native TACC trap diverged for {instruction!r}:\n  "
        + "\n  ".join(differences)
    )
    return oracle


def _assert_tacc_retirement(
    before: dict[str, Any],
    after: dict[str, Any],
    *,
    instruction_bytes: int,
    cycles: int,
) -> None:
    assert after["pc"] == before["pc"] + instruction_bytes
    assert after["cycle_count"] - before["cycle_count"] == cycles
    before_perf = before["performance"]
    after_perf = after["performance"]
    assert after_perf[0] == before_perf[0]
    assert after_perf[1] - before_perf[1] == cycles
    assert after_perf[2] == before_perf[2]
    assert after_perf[3] == before_perf[3] + 1
    assert after_perf[4] == before_perf[4]


def _assert_tacc_fault_accounting(
    before: dict[str, Any],
    after: dict[str, Any],
    *,
    instruction_bytes: int,
    cycles: int,
) -> None:
    assert after["pc"] == before["pc"] + instruction_bytes
    assert after["cycle_count"] - before["cycle_count"] == cycles
    before_perf = before["performance"]
    after_perf = after["performance"]
    assert after_perf[0] == before_perf[0]
    assert after_perf[1] - before_perf[1] == cycles
    assert after_perf[2:] == before_perf[2:]


def _assert_tacc_legacy_isolation(
    before: dict[str, Any],
    after: dict[str, Any],
    *,
    allow_destination_write: bool = False,
    allow_trap_state: bool = False,
) -> None:
    psel = before["selectors"][0]
    assert tuple(
        value for index, value in enumerate(after["regs"]) if index != psel
    ) == tuple(
        value for index, value in enumerate(before["regs"]) if index != psel
    )
    for key in (
        "selectors",
        "acc",
        "flags",
        "flags_packed",
        "scalar",
        "cursor",
        "tile",
        "bist",
        "protection",
        "identity",
    ):
        assert after[key] == before[key], key
    if not allow_trap_state:
        assert after["interrupt"] == before["interrupt"]
    for key in ("memory:src0", "memory:src1"):
        assert after[key] == before[key], key
    if not allow_destination_write:
        for key in ("memory:dst0", "memory:dst1"):
            assert after[key] == before[key], key


@pytest.mark.parametrize(
    ("case", "instruction", "ew", "signed", "expected_cycles"),
    [
        pytest.param(
            "try",
            "t.acc.try",
            EW_U8,
            0,
            2,
            id="try-claims-free-engine",
        ),
        pytest.param(
            "try-owned",
            "t.acc.try",
            EW_U8,
            0,
            2,
            id="try-is-idempotent-for-owner",
        ),
        pytest.param(
            "clear",
            "t.acc.clear",
            EW_U16,
            1,
            2,
            id="clear-latches-signed-u16",
        ),
        pytest.param(
            "load",
            "t.acc.load",
            EW_U32,
            1,
            6,
            id="load-canonicalizes-u32-image",
        ),
        pytest.param(
            "store",
            "t.acc.store",
            EW_U16,
            1,
            6,
            id="store-clears-dirty",
        ),
        pytest.param(
            "release",
            "t.acc.release",
            EW_U8,
            0,
            2,
            id="release-wipes-and-bumps-epoch",
        ),
    ],
)
def test_tacc_lifecycle_and_transfers_dispatch_natively(
    case: str,
    instruction: str,
    ew: int,
    signed: int,
    expected_cycles: int,
) -> None:
    load_image = bytes((index * 5 + 3) & 0xFF for index in range(256))
    stored_image = bytes((index * 7 + 11) & 0xFF for index in range(256))

    def setup(cpu: Any) -> Watchers:
        watchers = _seed_common_state(
            cpu,
            tmode=ew | (signed << 4),
            src0=bytes([0x31]) * 64,
            src1=bytes([0x42]) * 64,
        )
        if case == "try":
            _restore_tacc_state(
                cpu,
                image=bytes(TACC_IMAGE_BYTES),
                owner=TACC_OWNER_NONE,
                valid=False,
                dirty=False,
                ew=0,
                signed=0,
            )
        elif case == "load":
            _restore_tacc_state(
                cpu,
                image=bytes([0xA5]) * TACC_IMAGE_BYTES,
                ew=EW_U8,
            )
            cpu.mem[SRC0:SRC0 + TACC_IMAGE_BYTES] = load_image
        elif case == "store":
            _restore_tacc_state(
                cpu,
                image=stored_image,
                ew=ew,
                signed=signed,
            )
        else:
            _restore_tacc_state(
                cpu,
                image=bytes([0xA5]) * TACC_IMAGE_BYTES,
                ew=EW_U8,
            )
        return watchers

    result = _assert_tacc_sequence_matches_oracle(
        instruction,
        setup,
        expected_dispatch="native",
    )
    before = result["before"]
    after = result["states"][0]
    assert result["cycles"] == (expected_cycles,)
    _assert_tacc_retirement(
        before,
        after,
        instruction_bytes=len(result["encoded"]),
        cycles=expected_cycles,
    )
    _assert_tacc_legacy_isolation(
        before,
        after,
        allow_destination_write=case == "store",
    )

    image, owner, valid, dirty, latched_ew, latched_signed, busy, pending, epoch = (
        after["tacc"]
    )
    assert not busy
    assert not pending
    if case == "try":
        assert owner == 0
        assert not valid
        assert not dirty
        assert image == bytes(TACC_IMAGE_BYTES)
    elif case == "try-owned":
        assert after["tacc"] == before["tacc"]
    elif case == "clear":
        assert (owner, valid, dirty) == (0, True, True)
        assert (latched_ew, latched_signed) == (EW_U16, 1)
        assert image == bytes(TACC_IMAGE_BYTES)
    elif case == "load":
        assert (owner, valid, dirty) == (0, True, False)
        assert (latched_ew, latched_signed) == (EW_U32, 1)
        assert image == load_image[:128] + bytes(128)
    elif case == "store":
        assert (owner, valid, dirty) == (0, True, False)
        assert after["memory:bank0"][DST0:DST0 + 256] == stored_image
    else:
        assert owner == TACC_OWNER_NONE
        assert not valid
        assert not dirty
        assert (latched_ew, latched_signed) == (0, 0)
        assert image == bytes(TACC_IMAGE_BYTES)
        assert epoch == before["tacc"][-1] + 1


@pytest.mark.parametrize(
    (
        "ew",
        "signed",
        "instruction",
        "source_a_values",
        "source_b_values",
        "initial_values",
        "repeats",
        "expected_cycles",
    ),
    [
        pytest.param(
            EW_U8,
            0,
            "t.amac",
            [0xFF, 0x80, 1, 0],
            [0xFF, 2, 0xFF, 0],
            [0xFFFF_FFF0, 0x8000_0000, 0xFFFF_FFFF, 0],
            2,
            7,
            id="u8-unsigned-tile-wrap-repeat",
        ),
        pytest.param(
            EW_U8,
            1,
            "t.amac r7",
            [0x80, 0x7F, 0xFF, 1],
            [0x80],
            [0x8000_0000, 0x7FFF_FFFF, 1, 0xFFFF_FFFF],
            1,
            6,
            id="u8-signed-broadcast-extremes",
        ),
        pytest.param(
            EW_U16,
            0,
            "t.amac r7",
            [0xFFFF, 0x8000, 1, 0],
            [0xFFFF],
            [0xFFFF_FFFF_FFFF_FFF0, 0, 1, MASK64],
            2,
            4,
            id="u16-unsigned-broadcast-wrap-repeat",
        ),
        pytest.param(
            EW_U16,
            1,
            "t.amac",
            [0x8000, 0x7FFF, 0xFFFF, 1],
            [0xFFFF, 2, 3, 0x8000],
            [MASK64, 0x7FFF_FFFF_FFFF_FFFF, 1, 0],
            1,
            5,
            id="u16-signed-tile-extremes",
        ),
        pytest.param(
            EW_U32,
            0,
            "t.amac",
            [0xFFFF_FFFF, 0x8000_0000, 1, 0],
            [0xFFFF_FFFF, 2, 0xFFFF_FFFF, 0],
            [MASK64, 0x8000_0000_0000_0000, 1, 0],
            2,
            4,
            id="u32-unsigned-tile-wrap-repeat",
        ),
        pytest.param(
            EW_U32,
            1,
            "t.amac inplace",
            [0x8000_0000, 0x7FFF_FFFF, 0xFFFF_FFFF, 1],
            [0xFFFF_FFFF, 2, 3, 0x8000_0000],
            [MASK64, 0x7FFF_FFFF_FFFF_FFFF, 1, 0],
            1,
            4,
            id="u32-signed-inplace-extremes",
        ),
    ],
)
def test_integer_tacc_tamac_dispatches_natively_with_exact_widening(
    ew: int,
    signed: int,
    instruction: str,
    source_a_values: list[int],
    source_b_values: list[int],
    initial_values: list[int],
    repeats: int,
    expected_cycles: int,
) -> None:
    source_a = _integer_tile(ew, source_a_values)
    source_b = _integer_tile(ew, source_b_values)
    initial_image = _integer_accumulator_image(ew, initial_values)

    def setup(cpu: Any) -> Watchers:
        if instruction.endswith("inplace"):
            watchers = _seed_common_state(
                cpu,
                tmode=ew | (signed << 4),
                src0=source_b,
                src1=bytes([0xD7]) * 64,
                dst0=source_a,
            )
        else:
            watchers = _seed_common_state(
                cpu,
                tmode=ew | (signed << 4),
                src0=source_a,
                src1=source_b,
            )
        if "r7" in instruction:
            source_mask = (1 << (8 << ew)) - 1
            cpu.regs[7] = (
                0xA5A5_5A5A_0000_0000
                | (source_b_values[0] & source_mask)
            )
        _restore_tacc_state(
            cpu,
            image=initial_image,
            ew=ew,
            signed=signed,
        )
        return watchers

    result = _assert_tacc_sequence_matches_oracle(
        instruction,
        setup,
        repeats=repeats,
        expected_dispatch="native",
    )
    assert result["cycles"] == (expected_cycles,) * repeats
    previous = result["before"]
    for after in result["states"]:
        _assert_tacc_retirement(
            previous,
            after,
            instruction_bytes=len(result["encoded"]),
            cycles=expected_cycles,
        )
        previous = after
    _assert_tacc_legacy_isolation(result["before"], result["states"][-1])

    source_bits = 8 << ew
    source_mask = (1 << source_bits) - 1
    accumulator_bits = 32 if ew == EW_U8 else 64
    accumulator_mask = (1 << accumulator_bits) - 1
    lane_a = source_a_values[0] & source_mask
    lane_b = source_b_values[0] & source_mask
    if signed:
        sign_bit = 1 << (source_bits - 1)
        if lane_a & sign_bit:
            lane_a -= 1 << source_bits
        if lane_b & sign_bit:
            lane_b -= 1 << source_bits
    expected_lane0 = (
        initial_values[0] + repeats * lane_a * lane_b
    ) & accumulator_mask
    lane_bytes = accumulator_bits // 8
    final_image = result["states"][-1]["tacc"][0]
    assert int.from_bytes(final_image[:lane_bytes], "little") == expected_lane0
    if ew == EW_U32:
        assert final_image[128:] == bytes(128)


@pytest.mark.parametrize(
    (
        "ew",
        "instruction",
        "source_a_values",
        "source_b_values",
        "expected_cycles",
        "expected_lane0",
    ),
    [
        pytest.param(
            EW_FP16,
            "t.amac",
            [0x0001, 0x8000, 0x3C00, 0xBC00],
            [0x3C00, 0x4000, 0x3800, 0x0001],
            7,
            None,
            id="fp16-finite-subnormal-signed-zero",
        ),
        pytest.param(
            EW_BF16,
            "t.amac r7",
            [0x0001, 0x8000, 0x3F80, 0xBF80],
            [0x3F00],
            6,
            None,
            id="bf16-finite-subnormal-signed-zero-broadcast",
        ),
        pytest.param(
            EW_FP16,
            "t.amac inplace",
            [0x7E01, 0x3C00, 0x4000, 0x0000],
            [0x3C00, 0x3C00, 0x3C00, 0x3C00],
            7,
            TACC_CANONICAL_NAN,
            id="fp16-nan-inplace",
        ),
        pytest.param(
            EW_BF16,
            "t.amac",
            [0x7F80, 0x3F80, 0x4000, 0x0000],
            [0x0000, 0x3F80, 0x3F80, 0x3F80],
            7,
            TACC_CANONICAL_NAN,
            id="bf16-infinity-times-zero",
        ),
    ],
)
def test_fp_tacc_tamac_is_native_and_bit_exact(
    ew: int,
    instruction: str,
    source_a_values: list[int],
    source_b_values: list[int],
    expected_cycles: int,
    expected_lane0: int | None,
) -> None:
    source_a = _integer_tile(ew, source_a_values)
    source_b = _integer_tile(ew, source_b_values)
    initial_image = _fp_accumulator_image(
        [0, 0x8000_0000, 0x3F80_0001, 0xBF80_0000]
    )

    def setup(cpu: Any) -> Watchers:
        if instruction.endswith("inplace"):
            watchers = _seed_common_state(
                cpu,
                tmode=ew,
                src0=source_b,
                src1=bytes([0xD7]) * 64,
                dst0=source_a,
            )
        else:
            watchers = _seed_common_state(
                cpu,
                tmode=ew,
                src0=source_a,
                src1=source_b,
            )
        if "r7" in instruction:
            cpu.regs[7] = 0xA5A5_5A5A_0000_0000 | source_b_values[0]
        _restore_tacc_state(cpu, image=initial_image, ew=ew)
        return watchers

    result = _assert_tacc_sequence_matches_oracle(
        instruction,
        setup,
        expected_dispatch="native",
    )
    before = result["before"]
    after = result["states"][0]
    assert result["cycles"] == (expected_cycles,)
    _assert_tacc_retirement(
        before,
        after,
        instruction_bytes=len(result["encoded"]),
        cycles=expected_cycles,
    )
    _assert_tacc_legacy_isolation(before, after)
    assert after["tacc"][0][128:] == bytes(128)
    if expected_lane0 is not None:
        assert int.from_bytes(after["tacc"][0][:4], "little") == expected_lane0


@pytest.mark.parametrize(
    ("instruction", "source_cycles"),
    [("t.amac", 2), ("t.amac r7", 1), ("t.amac inplace", 2)],
)
@pytest.mark.parametrize(
    ("ew", "arithmetic_cycles", "active_bytes"),
    [
        pytest.param(EW_FP32, 8, 128, id="fp32"),
        pytest.param(EW_FP64, 4, 64, id="fp64"),
    ],
)
def test_wide_fp_tacc_tamac_is_native_and_bit_exact(
    ew: int,
    arithmetic_cycles: int,
    active_bytes: int,
    instruction: str,
    source_cycles: int,
) -> None:
    """FP32 TAMAC adds exact binary64 products once per lane; FP64 TAMAC is
    a binary64 FMA per lane (docs/floating-point.md §7)."""
    fmt = ieee_fp.FORMAT_BY_EW[ew]
    lanes = 64 // (fmt.width // 8)
    rng = random.Random(f"tamac/{ew}/{instruction}")
    for _ in range(12):
        source_a = bytes(tile_float.pack_lanes(
            fmt, _random_float_lanes(rng, fmt, lanes)))
        source_b = bytes(tile_float.pack_lanes(
            fmt, _random_float_lanes(rng, fmt, lanes)))
        accumulators = _random_float_lanes(rng, ieee_fp.FP64, 16)
        initial_image = b"".join(
            value.to_bytes(8, "little") for value in accumulators
        )[:active_bytes]
        initial_image += bytes(TACC_IMAGE_BYTES - len(initial_image))
        register = rng.getrandbits(64)

        def setup(cpu: Any) -> Watchers:
            if instruction.endswith("inplace"):
                watchers = _seed_common_state(
                    cpu,
                    tmode=ew,
                    src0=source_b,
                    src1=bytes([0xD7]) * 64,
                    dst0=source_a,
                )
            else:
                watchers = _seed_common_state(
                    cpu,
                    tmode=ew,
                    src0=source_a,
                    src1=source_b,
                )
            cpu.regs[7] = register
            _restore_tacc_state(cpu, image=initial_image, ew=ew)
            return watchers

        result = _assert_tacc_sequence_matches_oracle(
            instruction,
            setup,
            expected_dispatch="native",
        )
        after = result["states"][0]
        assert result["cycles"] == (1 + source_cycles + arithmetic_cycles,)
        assert after["tacc"][0][active_bytes:] == bytes(
            TACC_IMAGE_BYTES - active_bytes)


@pytest.mark.parametrize(
    ("case", "instruction", "expected_ivec", "expected_trap_addr"),
    [
        pytest.param(
            "misaligned-load",
            "t.acc.load",
            IVEC_ALIGN_FAULT,
            SRC0 + 1,
            id="load-alignment-before-read",
        ),
        pytest.param(
            "crossing-store",
            "t.acc.store",
            IVEC_BUS_FAULT,
            MEM_SIZE,
            id="store-complete-span-before-write",
        ),
        pytest.param(
            "second-tamac-source",
            "t.amac",
            IVEC_BUS_FAULT,
            MEM_SIZE,
            id="tamac-all-sources-before-first-read",
        ),
        pytest.param(
            "unowned-tamac",
            "t.amac",
            IVEC_ILLEGAL_OP,
            0xBADC_0DE,
            id="tamac-ownership-before-read",
        ),
        pytest.param(
            "format-mismatch",
            "t.amac",
            IVEC_ILLEGAL_OP,
            0xBADC_0DE,
            id="tamac-format-before-read",
        ),
    ],
)
def test_tacc_preflight_faults_before_any_memory_or_state_mutation(
    case: str,
    instruction: str,
    expected_ivec: int,
    expected_trap_addr: int,
) -> None:
    initial_image = bytes((index * 13 + 5) & 0xFF for index in range(256))

    def setup(cpu: Any) -> Watchers:
        watchers = _seed_common_state(
            cpu,
            tmode=EW_U8,
            src0=bytes([2]) * 64,
            src1=bytes([3]) * 64,
        )
        _restore_tacc_state(cpu, image=initial_image, ew=EW_U8)
        cpu.trap_addr = 0xBADC_0DE
        accesses: list[int] = []
        watchers["callback-count"] = lambda: len(accesses).to_bytes(8, "little")
        if case == "misaligned-load":
            cpu.tsrc0 = SRC0 + 1
            original_read8 = cpu.mem_read8

            def counting_read8(address: int) -> int:
                accesses.append(address)
                return original_read8(address)

            cpu.mem_read8 = counting_read8
        elif case == "crossing-store":
            cpu.tdst = MEM_SIZE - 128
            original_write8 = cpu.mem_write8

            def counting_write8(address: int, value: int) -> None:
                accesses.append(address)
                original_write8(address, value)

            cpu.mem_write8 = counting_write8
        else:
            if case == "unowned-tamac":
                _restore_tacc_state(
                    cpu,
                    image=bytes(TACC_IMAGE_BYTES),
                    owner=TACC_OWNER_NONE,
                    valid=False,
                    dirty=False,
                    ew=0,
                )
            elif case == "format-mismatch":
                cpu.tmode = EW_U16
            elif case != "second-tamac-source":
                raise AssertionError(f"unknown preflight case: {case}")
            cpu.tsrc1 = MEM_SIZE
            original_read8 = cpu.mem_read8

            def counting_read8(address: int) -> int:
                accesses.append(address)
                return original_read8(address)

            cpu.mem_read8 = counting_read8
        return watchers

    result = _assert_trapping_tacc_matches_oracle(
        instruction,
        setup,
        expected_dispatch="fallback",
    )
    before = result["before"]
    after = result["after"]
    assert result["ivec_id"] == expected_ivec
    assert after["interrupt"][2] == expected_trap_addr
    assert after["memory:callback-count"] == bytes(8)
    assert after["tacc"] == before["tacc"]
    assert after["memory:bank0"] == before["memory:bank0"]
    _assert_tacc_fault_accounting(
        before,
        after,
        instruction_bytes=len(result["encoded"]),
        cycles=2,
    )
    _assert_tacc_legacy_isolation(
        before,
        after,
        allow_trap_state=True,
    )


@pytest.mark.parametrize(
    ("source_address", "expected_ivec"),
    [
        pytest.param(
            SRC1 + 1,
            IVEC_ALIGN_FAULT,
            id="misaligned-second-source",
        ),
        pytest.param(
            CLUSTER_SPAD_ADDR,
            IVEC_BUS_FAULT,
            id="cluster-scratchpad-source",
        ),
    ],
)
def test_native_tamac_source_preflight_delegates_without_access(
    source_address: int,
    expected_ivec: int,
) -> None:
    initial_image = bytes((index * 13 + 5) & 0xFF for index in range(256))

    def setup(cpu: Any) -> Watchers:
        watchers = _seed_common_state(
            cpu,
            tmode=EW_U8,
            src0=bytes([2]) * 64,
            src1=bytes([3]) * 64,
        )
        _restore_tacc_state(cpu, image=initial_image, ew=EW_U8)
        cpu.tsrc1 = source_address
        return watchers

    result = _assert_trapping_tacc_matches_oracle(
        "t.amac",
        setup,
        expected_dispatch="fallback",
    )
    before = result["before"]
    after = result["after"]
    assert result["ivec_id"] == expected_ivec
    assert after["interrupt"][2] == source_address
    assert after["tacc"] == before["tacc"]
    assert after["memory:bank0"] == before["memory:bank0"]
    _assert_tacc_fault_accounting(
        before,
        after,
        instruction_bytes=len(result["encoded"]),
        cycles=2,
    )
    _assert_tacc_legacy_isolation(
        before,
        after,
        allow_trap_state=True,
    )


def test_tacc_load_second_beat_fault_is_atomic_with_exact_metadata() -> None:
    initial_image = bytes([0x5A]) * TACC_IMAGE_BYTES

    def setup(cpu: Any) -> Watchers:
        watchers = _seed_common_state(
            cpu,
            tmode=EW_U8,
            src0=bytes([0xC3]) * 64,
            src1=bytes([0xD4]) * 64,
        )
        cpu.mem[SRC0:SRC0 + TACC_IMAGE_BYTES] = bytes([0xC3]) * 256
        _restore_tacc_state(cpu, image=initial_image, ew=EW_U8)
        original_read8 = cpu.mem_read8
        reads: list[int] = []

        def faulting_read8(address: int) -> int:
            reads.append(address)
            if address == SRC0 + 64:
                assert cpu.tacc_busy
                cpu.trap_addr = address
                raise TrapError(IVEC_BUS_FAULT)
            return original_read8(address)

        cpu.mem_read8 = faulting_read8
        watchers["callback-count"] = lambda: len(reads).to_bytes(8, "little")
        return watchers

    result = _assert_trapping_tacc_matches_oracle(
        "t.acc.load",
        setup,
        expected_dispatch="fallback",
    )
    before = result["before"]
    after = result["after"]
    assert result["ivec_id"] == IVEC_BUS_FAULT
    assert after["interrupt"][2] == SRC0 + 64
    assert int.from_bytes(after["memory:callback-count"], "little") == 65
    assert after["tacc"] == before["tacc"]
    assert after["memory:bank0"] == before["memory:bank0"]
    _assert_tacc_fault_accounting(
        before,
        after,
        instruction_bytes=len(result["encoded"]),
        cycles=4,
    )
    _assert_tacc_legacy_isolation(
        before,
        after,
        allow_trap_state=True,
    )


@pytest.mark.parametrize("dirty", [False, True], ids=["clean", "dirty"])
def test_tacc_store_second_beat_fault_preserves_acknowledged_prefix_and_state(
    dirty: bool,
) -> None:
    initial_image = bytes(range(TACC_IMAGE_BYTES))
    destination_before = bytes([0xCC]) * TACC_IMAGE_BYTES

    def setup(cpu: Any) -> Watchers:
        watchers = _seed_common_state(
            cpu,
            tmode=EW_U8,
            src0=bytes([0x31]) * 64,
            src1=bytes([0x42]) * 64,
        )
        cpu.mem[DST0:DST0 + TACC_IMAGE_BYTES] = destination_before
        _restore_tacc_state(
            cpu,
            image=initial_image,
            dirty=dirty,
            ew=EW_U8,
        )
        original_write8 = cpu.mem_write8
        writes: list[int] = []

        def faulting_write8(address: int, value: int) -> None:
            writes.append(address)
            if address == DST0 + 73:
                assert cpu.tacc_busy
                cpu.trap_addr = address
                raise TrapError(IVEC_BUS_FAULT)
            original_write8(address, value)

        cpu.mem_write8 = faulting_write8
        watchers["callback-count"] = lambda: len(writes).to_bytes(8, "little")
        return watchers

    result = _assert_trapping_tacc_matches_oracle(
        "t.acc.store",
        setup,
        expected_dispatch="fallback",
    )
    before = result["before"]
    after = result["after"]
    assert result["ivec_id"] == IVEC_BUS_FAULT
    assert after["interrupt"][2] == DST0 + 64
    assert int.from_bytes(after["memory:callback-count"], "little") == 74
    assert after["tacc"] == before["tacc"]
    expected_destination = (
        initial_image[:64] + destination_before[64:]
    )
    assert (
        after["memory:bank0"][DST0:DST0 + TACC_IMAGE_BYTES]
        == expected_destination
    )
    _assert_tacc_fault_accounting(
        before,
        after,
        instruction_bytes=len(result["encoded"]),
        cycles=4,
    )
    _assert_tacc_legacy_isolation(
        before,
        after,
        allow_destination_write=True,
        allow_trap_state=True,
    )


@pytest.mark.parametrize(
    ("region", "attach_name", "base"),
    [
        pytest.param("hbw", "attach_hbw", 0x1_0000, id="hbw"),
        pytest.param("ext", "attach_ext_mem", 0x2_0000, id="ext"),
        pytest.param("vram", "attach_vram", 0x3_0000, id="vram"),
    ],
)
@pytest.mark.parametrize(
    "operation",
    [
        pytest.param("t.amac", id="tamac-read"),
        pytest.param("t.acc.load", id="image-load"),
        pytest.param("t.acc.store", id="image-store"),
    ],
)
def test_native_tacc_uses_preflight_resolved_attached_memory(
    region: str,
    attach_name: str,
    base: int,
    operation: str,
) -> None:
    source_a = _integer_tile(EW_U16, [1, 2, 0xFFFF, 0x8000])
    source_b = _integer_tile(EW_U16, [3, 4, 2, 2])
    load_image = bytes((index * 9 + 5) & 0xFF for index in range(256))
    stored_image = bytes((index * 7 + 11) & 0xFF for index in range(256))

    def setup(cpu: Any) -> Watchers:
        aperture = bytearray([0xA5] * TACC_IMAGE_BYTES)
        getattr(cpu, attach_name)(
            aperture,
            base,
            len(aperture),
        )
        watchers = _seed_common_state(
            cpu,
            tmode=EW_U16,
            src0=bytes([0x31]) * 64,
            src1=bytes([0x42]) * 64,
        )
        watchers[region] = lambda: bytes(aperture)
        if operation == "t.amac":
            aperture[:64] = source_a
            aperture[64:128] = source_b
            cpu.tsrc0 = base
            cpu.tsrc1 = base + 64
            _restore_tacc_state(
                cpu,
                image=bytes(TACC_IMAGE_BYTES),
                ew=EW_U16,
            )
        elif operation == "t.acc.load":
            aperture[:] = load_image
            cpu.tsrc0 = base
            _restore_tacc_state(
                cpu,
                image=bytes([0xCC]) * TACC_IMAGE_BYTES,
                ew=EW_U8,
            )
        else:
            cpu.tdst = base
            _restore_tacc_state(
                cpu,
                image=stored_image,
                ew=EW_U16,
            )
        return watchers

    _assert_tacc_sequence_matches_oracle(
        operation,
        setup,
        expected_dispatch="native",
    )


@pytest.mark.parametrize(
    ("ew", "tile_a", "tile_b"),
    [
        pytest.param(
            EW_U8,
            _integer_tile(EW_U8, [0, 1, 17, 250]),
            _integer_tile(EW_U8, [3, 5, 9, 11]),
            id="u8-64-lanes",
        ),
        pytest.param(
            EW_U16,
            _integer_tile(EW_U16, [0, 1, 0x1234, 0xFF00]),
            _integer_tile(EW_U16, [7, 11, 0x101, 0xF0]),
            id="u16-32-lanes",
        ),
        pytest.param(
            EW_U32,
            _integer_tile(EW_U32, [0, 1, 0x1234_5678, 0xFFFF_0000]),
            _integer_tile(EW_U32, [13, 17, 0x101, 0xF0]),
            id="u32-16-lanes",
        ),
        pytest.param(
            EW_U64,
            _integer_tile(
                EW_U64,
                [0, 1, 0x1234_5678_9ABC_DEF0, 0xFFFF_FFFF_FFFF_0000],
            ),
            _integer_tile(EW_U64, [19, 23, 0x101, 0xF0]),
            id="u64-8-lanes",
        ),
        pytest.param(
            EW_FP16,
            _floating_tile(EW_FP16, [-8.0, -0.5, 1.0, 31.0]),
            _floating_tile(EW_FP16, [0.5, 2.0, -3.0, 1.0]),
            id="fp16-full-32-lanes",
        ),
        pytest.param(
            EW_BF16,
            _floating_tile(EW_BF16, [-8.0, -0.5, 1.0, 31.0]),
            _floating_tile(EW_BF16, [0.5, 2.0, -3.0, 1.0]),
            id="bf16-full-32-lanes",
        ),
    ],
)
def test_talu_add_covers_every_legal_element_width(
    ew: int,
    tile_a: bytes,
    tile_b: bytes,
) -> None:
    def setup(cpu: Any) -> Watchers:
        return _seed_common_state(cpu, tmode=ew, src0=tile_a, src1=tile_b)

    result = _assert_native_matches_oracle(
        "t.add", setup, expected_dispatch="native"
    )
    assert len(result["after_mex"]["memory:dst0"]) == 64


@pytest.mark.parametrize(
    ("case_id", "instruction", "tmode", "tile_a", "tile_b"),
    [
        pytest.param(
            "unsigned-saturating-add",
            "t.add",
            EW_U64 | 0x20,
            _integer_tile(EW_U64, [MASK64, MASK64 - 1, 10, 0]),
            _integer_tile(EW_U64, [1, 8, 20, MASK64]),
            id="unsigned-saturating-add",
        ),
        pytest.param(
            "unsigned-saturating-sub",
            "t.sub",
            EW_U64 | 0x20,
            _integer_tile(EW_U64, [MASK64, 1, 0, 20]),
            _integer_tile(EW_U64, [1, 2, 1, 10]),
            id="unsigned-saturating-sub",
        ),
        pytest.param(
            "signed-saturating-add",
            "t.add",
            EW_U64 | 0x10 | 0x20,
            _integer_tile(EW_U64, [(1 << 63) - 1, 1 << 63, -7, 7]),
            _integer_tile(EW_U64, [1, -1, -9, 9]),
            id="signed-saturating-add",
        ),
        pytest.param(
            "signed-saturating-sub",
            "t.sub",
            EW_U64 | 0x10 | 0x20,
            _integer_tile(EW_U64, [1 << 63, (1 << 63) - 1, -7, 7]),
            _integer_tile(EW_U64, [1, -1, 9, -9]),
            id="signed-saturating-sub",
        ),
        pytest.param(
            "signed-abs-including-int64-min",
            "t.abs",
            EW_U64 | 0x10,
            _integer_tile(EW_U64, [1 << 63, -9, -1, 7]),
            _integer_tile(EW_U64, [0]),
            id="signed-abs-including-int64-min",
        ),
        pytest.param(
            "unsigned-rounded-right-shift",
            "t.vshr",
            EW_U64 | 0x40,
            _integer_tile(EW_U64, [MASK64, 7, 8, 9]),
            _integer_tile(EW_U64, [1, 1, 2, 3]),
            id="unsigned-rounded-right-shift",
        ),
        pytest.param(
            "signed-rounded-right-shift",
            "t.vshr",
            EW_U64 | 0x10 | 0x40,
            _integer_tile(
                EW_U64,
                [(1 << 63) - 1, -17, -16, 8],
            ),
            _integer_tile(EW_U64, [1, 2, 2, 3]),
            id="signed-rounded-right-shift",
        ),
        pytest.param(
            "unsigned-wrapping-multiply",
            "t.mul",
            EW_U64,
            _integer_tile(EW_U64, [MASK64, 1 << 63, 7, 11]),
            _integer_tile(EW_U64, [2, 3, 5, 13]),
            id="unsigned-wrapping-multiply",
        ),
        pytest.param(
            "signed-wrapping-multiply",
            "t.mul",
            EW_U64 | 0x10,
            _integer_tile(
                EW_U64,
                [-(1 << 63), (1 << 63) - 1, -3, 11],
            ),
            _integer_tile(EW_U64, [-1, 2, 7, 13]),
            id="signed-wrapping-multiply",
        ),
    ],
)
def test_ew_u64_mode_boundaries(
    case_id: str,
    instruction: str,
    tmode: int,
    tile_a: bytes,
    tile_b: bytes,
) -> None:
    del case_id

    def setup(cpu: Any) -> Watchers:
        return _seed_common_state(
            cpu,
            tmode=tmode,
            src0=tile_a,
            src1=tile_b,
        )

    _assert_native_matches_oracle(
        instruction, setup, expected_dispatch="native"
    )


@pytest.mark.parametrize(
    "ew",
    [
        pytest.param(EW_U8, id="u8"),
        pytest.param(EW_U16, id="u16"),
        pytest.param(EW_U32, id="u32"),
        pytest.param(EW_U64, id="u64"),
    ],
)
def test_integer_fma_is_elementwise_and_preserves_accumulators(ew: int) -> None:
    values_a = _integer_tile(ew, [2, 3, 5, 7])
    values_b = _integer_tile(ew, [11, 13, 17, 19])
    existing = _integer_tile(ew, [23, 29, 31, 37])

    def setup(cpu: Any) -> Watchers:
        return _seed_common_state(
            cpu,
            tmode=ew,
            src0=values_a,
            src1=values_b,
            dst0=existing,
        )

    _assert_native_matches_oracle(
        "t.fma", setup, expected_dispatch="fallback"
    )


@pytest.mark.parametrize(
    "ew",
    [
        pytest.param(EW_U8, id="u8"),
        pytest.param(EW_U16, id="u16"),
        pytest.param(EW_U32, id="u32"),
        pytest.param(EW_U64, id="u64"),
    ],
)
def test_integer_dot_replaces_the_full_256_bit_accumulator(ew: int) -> None:
    if ew == EW_U64:
        values_a = _integer_tile(ew, [MASK64, MASK64 - 1])
        values_b = _integer_tile(ew, [MASK64, 3])
    else:
        values_a = _integer_tile(ew, [1, 2, 3, 4])
        values_b = _integer_tile(ew, [5, 7, 11, 13])

    def setup(cpu: Any) -> Watchers:
        return _seed_common_state(
            cpu,
            tmode=ew,
            src0=values_a,
            src1=values_b,
            tctrl=0,
        )

    _assert_native_matches_oracle(
        "t.dot", setup, expected_dispatch="fallback"
    )


def test_integer_dotacc_populates_all_four_chunk_accumulators() -> None:
    values_a = _integer_tile(EW_U16, list(range(1, 33)))
    values_b = _integer_tile(EW_U16, [1, 2, 3, 4])

    def setup(cpu: Any) -> Watchers:
        return _seed_common_state(
            cpu,
            tmode=EW_U16,
            src0=values_a,
            src1=values_b,
            tctrl=0x3,
        )

    _assert_native_matches_oracle(
        "t.dotacc", setup, expected_dispatch="fallback"
    )


@pytest.mark.parametrize(
    "instruction",
    [
        pytest.param("t.sum", id="sum"),
        pytest.param("t.rmin", id="min"),
        pytest.param("t.rmax", id="max"),
        pytest.param("t.popcnt", id="popcnt"),
        pytest.param("t.l1", id="l1"),
        pytest.param("t.sumsq", id="sumsq"),
        pytest.param("t.minidx", id="minidx"),
        pytest.param("t.maxidx", id="maxidx"),
    ],
)
def test_integer_reduction_opcode_and_accumulator_state(instruction: str) -> None:
    source = _integer_tile(
        EW_U16,
        [-7, 4, -2, 11, 0, -13, 9, 3],
    )

    def setup(cpu: Any) -> Watchers:
        return _seed_common_state(
            cpu,
            tmode=EW_U16 | 0x10,
            src0=source,
            src1=bytes(64),
            tctrl=0x3,
        )

    _assert_native_matches_oracle(
        instruction, setup, expected_dispatch="fallback"
    )


def test_u64_reduction_carries_into_the_full_256_bit_accumulator() -> None:
    source = _integer_tile(EW_U64, [MASK64])

    def setup(cpu: Any) -> Watchers:
        return _seed_common_state(
            cpu,
            tmode=EW_U64,
            src0=source,
            src1=bytes(64),
            tctrl=0,
        )

    _assert_native_matches_oracle(
        "t.sum", setup, expected_dispatch="fallback"
    )


def test_signed_u64_dot_extremes_use_the_python_256_bit_oracle() -> None:
    source_a = _integer_tile(
        EW_U64,
        [-(1 << 63), (1 << 63) - 1, -1, 2],
    )
    source_b = _integer_tile(EW_U64, [-1, 2, -(1 << 63), -3])

    def setup(cpu: Any) -> Watchers:
        return _seed_common_state(
            cpu,
            tmode=EW_U64 | 0x10,
            src0=source_a,
            src1=source_b,
            tctrl=0x3,
        )

    _assert_native_matches_oracle(
        "t.dot", setup, expected_dispatch="fallback"
    )


@pytest.mark.parametrize(
    ("instruction", "values"),
    [
        pytest.param(
            "t.sum",
            [(1 << 63) - 1, 1, -(1 << 63), -1],
            id="signed-sum-overflow-boundaries",
        ),
        pytest.param(
            "t.l1",
            [-(1 << 63), -1, 0, 1],
            id="signed-l1-int64-min",
        ),
        pytest.param(
            "t.sumsq",
            [-(1 << 63), (1 << 63) - 1, -1, 1],
            id="signed-sumsq-wide-result",
        ),
    ],
)
def test_signed_u64_reduction_extremes_are_transactional_fallbacks(
    instruction: str,
    values: list[int],
) -> None:
    source = _integer_tile(EW_U64, values)

    def setup(cpu: Any) -> Watchers:
        return _seed_common_state(
            cpu,
            tmode=EW_U64 | 0x10,
            src0=source,
            src1=bytes(64),
            tctrl=0x3,
        )

    _assert_native_matches_oracle(
        instruction, setup, expected_dispatch="fallback"
    )


@pytest.mark.parametrize(
    "ew",
    [
        pytest.param(EW_FP16, id="fp16"),
        pytest.param(EW_BF16, id="bf16"),
    ],
)
def test_fp_wmul_writes_every_lane_across_both_destination_tiles(ew: int) -> None:
    # Lane 31 is unique so a truncated 16-lane implementation cannot pass.
    values_a = [float(index + 1) for index in range(32)]
    values_b = [0.5] * 31 + [-3.0]
    source_a = _floating_tile(ew, values_a)
    source_b = _floating_tile(ew, values_b)

    def setup(cpu: Any) -> Watchers:
        return _seed_common_state(
            cpu,
            tmode=ew,
            src0=source_a,
            src1=source_b,
        )

    oracle = _assert_native_matches_oracle(
        "t.wmul", setup, expected_dispatch="native"
    )
    assert oracle["after_mex"]["memory:dst1"][-4:] != bytes(4)


@pytest.mark.parametrize(
    ("ew", "large"),
    [
        pytest.param(EW_FP16, 65504.0, id="fp16"),
        pytest.param(EW_BF16, 8192.0, id="bf16"),
    ],
)
def test_finite_fp_dot_uses_the_canonical_tree_on_adversarial_order(
    ew: int,
    large: float,
) -> None:
    # The canonical pairwise tree rounds (large^2 + 1) to large^2 in binary32
    # before -large^2 arrives, so the middle 1.0 is lost exactly as RTL does.
    source_a = _floating_tile_exact(ew, [large, 1.0, -large])
    source_b = _floating_tile_exact(ew, [large, 1.0, large])

    def setup(cpu: Any) -> Watchers:
        return _seed_common_state(
            cpu,
            tmode=ew,
            src0=source_a,
            src1=source_b,
            tctrl=0x2,
        )

    oracle = _assert_native_matches_oracle(
        "t.dot", setup, expected_dispatch="native"
    )
    assert oracle["after_mex"]["acc"] == (0, 0, 0, 0)


@pytest.mark.parametrize(
    ("ew", "large"),
    [
        pytest.param(EW_FP16, 65504.0, id="fp16"),
        pytest.param(EW_BF16, 8192.0, id="bf16"),
    ],
)
def test_finite_fp_dotacc_uses_each_chunk_subtree(
    ew: int,
    large: float,
) -> None:
    source_a_values: list[float] = []
    source_b_values: list[float] = []
    for residual in (1.0, 2.0, 3.0, 4.0):
        source_a_values.extend([large, residual, -large, 0, 0, 0, 0, 0])
        source_b_values.extend([large, 1.0, large, 0, 0, 0, 0, 0])
    source_a = _floating_tile_exact(ew, source_a_values)
    source_b = _floating_tile_exact(ew, source_b_values)

    def setup(cpu: Any) -> Watchers:
        return _seed_common_state(
            cpu,
            tmode=ew,
            src0=source_a,
            src1=source_b,
            tctrl=0x2,
        )

    oracle = _assert_native_matches_oracle(
        "t.dotacc", setup, expected_dispatch="native"
    )
    # Every chunk's residual is absorbed by large^2 at the first tree level.
    assert oracle["after_mex"]["acc"] == (0, 0, 0, 0)


@pytest.mark.parametrize(
    ("instruction", "ew", "values", "expected_acc0"),
    [
        pytest.param(
            "t.sum",
            EW_FP16,
            [65504.0, 2 ** -24, -65504.0],
            0x0000_0000,
            id="fp16-sum-cancellation",
        ),
        pytest.param(
            "t.sum",
            EW_BF16,
            [float(2 ** 30), 1.0, float(-(2 ** 30))],
            0x0000_0000,
            id="bf16-sum-cancellation",
        ),
        pytest.param(
            "t.sumsq",
            EW_FP16,
            [4096.0, 1.0, 1.0, 1.0],
            0x4B80_0001,
            id="fp16-sumsq-rounding",
        ),
        pytest.param(
            "t.sumsq",
            EW_BF16,
            [4096.0, 1.0, 1.0, 1.0],
            0x4B80_0001,
            id="bf16-sumsq-rounding",
        ),
    ],
)
def test_fp_sum_and_sumsq_use_the_canonical_tree(
    instruction: str,
    ew: int,
    values: list[float],
    expected_acc0: int,
) -> None:
    # Pairwise in lane order: (2^24 + 1) ties to 2^24, then + (1 + 1) = 2^24 + 2.
    source = _floating_tile_exact(ew, values)

    def setup(cpu: Any) -> Watchers:
        return _seed_common_state(
            cpu,
            tmode=ew,
            src0=source,
            src1=bytes(64),
            tctrl=0x2,
        )

    oracle = _assert_native_matches_oracle(
        instruction, setup, expected_dispatch="native"
    )
    assert oracle["after_mex"]["acc"][0] == expected_acc0


@pytest.mark.parametrize(
    "instruction",
    [
        pytest.param("t.rmin", id="rmin"),
        pytest.param("t.rmax", id="rmax"),
        pytest.param("t.minidx", id="minidx"),
        pytest.param("t.maxidx", id="maxidx"),
    ],
)
@pytest.mark.parametrize(
    "ew",
    [
        pytest.param(EW_FP16, id="fp16"),
        pytest.param(EW_BF16, id="bf16"),
    ],
)
def test_finite_fp_min_max_reductions_remain_native(
    instruction: str,
    ew: int,
) -> None:
    source = _floating_tile_exact(ew, [3.0, -2.0, 5.0, 1.0])

    def setup(cpu: Any) -> Watchers:
        return _seed_common_state(
            cpu,
            tmode=ew,
            src0=source,
            src1=bytes(64),
            tctrl=0x2,
        )

    _assert_native_matches_oracle(
        instruction, setup, expected_dispatch="native"
    )


@pytest.mark.parametrize(
    "instruction",
    [
        pytest.param("t.rmin", id="rmin"),
        pytest.param("t.rmax", id="rmax"),
        pytest.param("t.minidx", id="minidx"),
        pytest.param("t.maxidx", id="maxidx"),
    ],
)
@pytest.mark.parametrize(
    ("ew", "nan_bits"),
    [
        pytest.param(EW_FP16, 0xFD55, id="fp16-negative-nan"),
        pytest.param(EW_BF16, 0x7F95, id="bf16-payload-nan"),
    ],
)
def test_nonfinite_fp_min_max_reductions_are_native(
    instruction: str,
    ew: int,
    nan_bits: int,
) -> None:
    source = nan_bits.to_bytes(2, "little") * _lane_count(ew)

    def setup(cpu: Any) -> Watchers:
        return _seed_common_state(
            cpu,
            tmode=ew,
            src0=source,
            src1=bytes(64),
            tctrl=0x2,
        )

    _assert_native_matches_oracle(
        instruction, setup, expected_dispatch="native"
    )


@pytest.mark.parametrize(
    ("instruction", "ew", "first", "second", "expected_bits"),
    [
        pytest.param(op, ew, first, second, expected, id=case_id)
        for op in ("t.min", "t.max")
        for ew, sign_bit, width_name in (
            (EW_FP16, 0x8000, "fp16"),
            (EW_BF16, 0x8000, "bf16"),
        )
        for first, second, order_name in (
            (0.0, -0.0, "positive-first"),
            (-0.0, 0.0, "negative-first"),
        )
        for expected in (sign_bit if op == "t.min" else 0x0000,)
        for case_id in (f"{width_name}-{op[2:]}-{order_name}",)
    ],
)
def test_fp_min_max_order_negative_zero_below_positive_zero(
    instruction: str,
    ew: int,
    first: float,
    second: float,
    expected_bits: int,
) -> None:
    source_a = _floating_tile(ew, [first])
    source_b = _floating_tile(ew, [second])

    def setup(cpu: Any) -> Watchers:
        return _seed_common_state(
            cpu,
            tmode=ew,
            src0=source_a,
            src1=source_b,
        )

    oracle = _assert_native_matches_oracle(
        instruction, setup, expected_dispatch="native"
    )
    assert int.from_bytes(
        oracle["after_mex"]["memory:dst0"][:2], "little"
    ) == expected_bits


@pytest.mark.parametrize(
    ("instruction", "ew", "nan_bits", "canonical_bits"),
    [
        pytest.param(
            instruction,
            ew,
            nan_bits,
            canonical_bits,
            id=f"{width_name}-{instruction[2:]}",
        )
        for instruction in ("t.min", "t.max")
        for ew, nan_bits, canonical_bits, width_name in (
            (EW_FP16, 0x7D55, 0x7E00, "fp16"),
            (EW_BF16, 0x7F95, 0x7FC0, "bf16"),
        )
    ],
)
def test_fp_min_max_canonicalize_nan_without_fallback(
    instruction: str,
    ew: int,
    nan_bits: int,
    canonical_bits: int,
) -> None:
    source_a = nan_bits.to_bytes(2, "little") * _lane_count(ew)
    source_b = _floating_tile(ew, [1.0])

    def setup(cpu: Any) -> Watchers:
        return _seed_common_state(
            cpu,
            tmode=ew,
            src0=source_a,
            src1=source_b,
        )

    oracle = _assert_native_matches_oracle(
        instruction, setup, expected_dispatch="native"
    )
    assert int.from_bytes(
        oracle["after_mex"]["memory:dst0"][:2], "little"
    ) == canonical_bits


@pytest.mark.parametrize(
    ("instruction", "ew"),
    [
        pytest.param(
            instruction,
            ew,
            id=f"{width_name}-{instruction[2:]}-infinite-source",
        )
        for instruction in (
            "t.add",
            "t.sub",
            "t.mul",
            "t.dot",
            "t.wmul",
            "t.mac",
            "t.fma",
            "t.dotacc",
        )
        for ew, width_name in ((EW_FP16, "fp16"), (EW_BF16, "bf16"))
    ],
)
def test_nonfinite_fp_arithmetic_sources_are_native(
    instruction: str,
    ew: int,
) -> None:
    source_a = _floating_tile_exact(ew, [float("inf")])
    source_b = _floating_tile_exact(ew, [1.0])

    def setup(cpu: Any) -> Watchers:
        return _seed_common_state(
            cpu,
            tmode=ew,
            src0=source_a,
            src1=source_b,
            tctrl=0x2,
        )

    _assert_native_matches_oracle(
        instruction, setup, expected_dispatch="native"
    )


@pytest.mark.parametrize(
    ("instruction", "source_b_bits", "result_kind"),
    [
        pytest.param("t.add", 0x7F7F, "tile", id="add"),
        pytest.param("t.sub", 0xFF7F, "tile", id="sub"),
        pytest.param("t.mul", 0x7F7F, "tile", id="mul"),
        pytest.param("t.wmul", 0x7F7F, "wide", id="wmul"),
        pytest.param("t.dot", 0x7F7F, "dot", id="dot-acc-zero"),
        pytest.param("t.mac", 0x7F7F, "tile", id="mac"),
        pytest.param("t.fma", 0x7F7F, "tile", id="fma"),
        pytest.param(
            "t.dotacc",
            0x7F7F,
            "dotacc",
            id="dotacc-acc-zero",
        ),
    ],
)
def test_fp32_range_bf16_overflow_is_native_infinity(
    instruction: str,
    source_b_bits: int,
    result_kind: str,
) -> None:
    max_finite = (0x7F7F).to_bytes(2, "little") * _lane_count(EW_BF16)
    source_b = (
        source_b_bits.to_bytes(2, "little") * _lane_count(EW_BF16)
    )

    def setup(cpu: Any) -> Watchers:
        return _seed_common_state(
            cpu,
            tmode=EW_BF16,
            src0=max_finite,
            src1=source_b,
            dst0=max_finite,
            tctrl=0x2 if result_kind in ("dot", "dotacc") else 0,
        )

    oracle = _assert_native_matches_oracle(
        instruction,
        setup,
        expected_dispatch="native",
    )
    after_mex = oracle["after_mex"]
    bf16_infinity_tile = (0x7F80).to_bytes(2, "little") * 32
    fp32_infinity_tile = (0x7F80_0000).to_bytes(4, "little") * 16

    if result_kind == "tile":
        assert after_mex["memory:dst0"] == bf16_infinity_tile
    elif result_kind == "wide":
        assert after_mex["memory:dst0"] == fp32_infinity_tile
        assert after_mex["memory:dst1"] == fp32_infinity_tile
    elif result_kind == "dot":
        assert after_mex["acc"] == (0x7F80_0000, 0, 0, 0)
    else:
        assert result_kind == "dotacc"
        assert after_mex["acc"] == (0x7F80_0000,) * 4


def test_bf16_dotacc_later_chunk_overflow_is_native_for_every_chunk() -> None:
    one = (0x3F80).to_bytes(2, "little")
    max_finite = (0x7F7F).to_bytes(2, "little")
    source = one * 8 + max_finite * 8 + one * 16

    def setup(cpu: Any) -> Watchers:
        return _seed_common_state(
            cpu,
            tmode=EW_BF16,
            src0=source,
            src1=source,
            tctrl=0x2,
        )

    oracle = _assert_native_matches_oracle(
        "t.dotacc",
        setup,
        expected_dispatch="native",
    )
    assert oracle["after_mex"]["acc"] == (
        0x4100_0000,
        0x7F80_0000,
        0x4100_0000,
        0x4100_0000,
    )


@pytest.mark.parametrize(
    ("source_a_bits", "source_b_bits", "expected_bits"),
    [
        pytest.param(0x7F7F, 0x7B00, 0x7F80, id="positive"),
        pytest.param(0xFF7F, 0xFB00, 0xFF80, id="negative"),
    ],
)
def test_native_bf16_rounding_overflow_produces_signed_infinity(
    source_a_bits: int,
    source_b_bits: int,
    expected_bits: int,
) -> None:
    source_a = source_a_bits.to_bytes(2, "little") * 32
    source_b = source_b_bits.to_bytes(2, "little") * 32

    def setup(cpu: Any) -> Watchers:
        return _seed_common_state(
            cpu,
            tmode=EW_BF16,
            src0=source_a,
            src1=source_b,
        )

    oracle = _assert_native_matches_oracle(
        "t.add",
        setup,
        expected_dispatch="native",
    )
    assert oracle["after_mex"]["memory:dst0"] == (
        expected_bits.to_bytes(2, "little") * 32
    )


@pytest.mark.parametrize(
    ("instruction", "ew"),
    [
        pytest.param(
            instruction,
            ew,
            id=f"{width_name}-{instruction[2:]}-infinite-destination",
        )
        for instruction in ("t.mac", "t.fma")
        for ew, width_name in ((EW_FP16, "fp16"), (EW_BF16, "bf16"))
    ],
)
def test_nonfinite_fp_mac_destination_is_native(
    instruction: str,
    ew: int,
) -> None:
    source_a = _floating_tile_exact(ew, [2.0])
    source_b = _floating_tile_exact(ew, [3.0])
    destination = _floating_tile_exact(ew, [float("inf")])

    def setup(cpu: Any) -> Watchers:
        return _seed_common_state(
            cpu,
            tmode=ew,
            src0=source_a,
            src1=source_b,
            dst0=destination,
        )

    _assert_native_matches_oracle(
        instruction, setup, expected_dispatch="native"
    )


def test_bf16_add_nan_result_is_canonical() -> None:
    source_a = (0x7F8D).to_bytes(2, "little") + bytes(62)
    source_b = (0x7FDF).to_bytes(2, "little") + bytes(62)

    def setup(cpu: Any) -> Watchers:
        return _seed_common_state(
            cpu,
            tmode=EW_BF16,
            src0=source_a,
            src1=source_b,
        )

    oracle = _assert_native_matches_oracle(
        "t.add", setup, expected_dispatch="native"
    )
    assert int.from_bytes(
        oracle["after_mex"]["memory:dst0"][:2], "little"
    ) == 0x7FC0


@pytest.mark.parametrize(
    ("instruction", "ew"),
    [
        pytest.param(
            instruction,
            ew,
            id=f"{width_name}-{instruction[2:]}-nonfinite-accacc",
        )
        for instruction in ("t.dot", "t.dotacc")
        for ew, width_name in ((EW_FP16, "fp16"), (EW_BF16, "bf16"))
    ],
)
def test_nonfinite_fp_accacc_is_native(
    instruction: str,
    ew: int,
) -> None:
    source_a = _floating_tile_exact(ew, [1.0])
    source_b = _floating_tile_exact(ew, [1.0])

    def setup(cpu: Any) -> Watchers:
        return _seed_common_state(
            cpu,
            tmode=ew,
            src0=source_a,
            src1=source_b,
            tctrl=0x1,
            acc=(0x7F80_0000, 0x7FC0_0000, 0xFF80_0000, 0),
        )

    _assert_native_matches_oracle(
        instruction, setup, expected_dispatch="native"
    )


@pytest.mark.parametrize(
    ("instruction", "expected_bytes"),
    [
        pytest.param("t.trans", b"\xE3\x00", id="funct0-trans"),
        pytest.param("t.shuffle", b"\xE3\x01", id="funct1-shuffle"),
        pytest.param("t.movbank", b"\xE3\x02", id="funct2-movbank"),
        pytest.param("t.loadc", b"\xE3\x03", id="funct3-loadc"),
        pytest.param("t.zero", b"\xE3\x04", id="funct4-zero"),
        pytest.param("t.pack", b"\xE3\x05", id="funct5-pack"),
        pytest.param("t.unpack", b"\xE3\x06", id="funct6-unpack"),
        pytest.param("t.rrot 5", b"\xE3\x07\x05", id="funct7-rrot"),
    ],
)
def test_tsys_encoding_and_public_behavior_use_explicit_fallback(
    instruction: str,
    expected_bytes: bytes,
) -> None:
    assert bytes(assemble(instruction)) == expected_bytes
    source0 = bytes((index * 3 + 1) & 0xFF for index in range(64))
    source1 = bytes(63 - index for index in range(64))
    destination = bytes((index * 5 + 7) & 0xFF for index in range(64))
    cursor = bytes((index * 7 + 9) & 0xFF for index in range(64))

    def setup(cpu: Any) -> Watchers:
        tmode = EW_U16 if instruction == "t.pack" else EW_U8
        watchers = _seed_common_state(
            cpu,
            tmode=tmode,
            src0=source0,
            src1=source1,
            dst0=destination,
        )
        # Python's architectural cursor is (SR*SW+SC)*64 in bank SB.
        cpu.sb = 0
        cpu.sr = 10
        cpu.sc = 0
        cpu.sw = 1
        cursor_addr = 10 * 64
        cpu.mem[cursor_addr:cursor_addr + 64] = cursor
        watchers["cursor"] = _watch_bank(cpu, cursor_addr)
        return watchers

    _assert_native_matches_oracle(
        instruction, setup, expected_dispatch="fallback"
    )


def test_common_run_stops_after_mex_halt_and_reports_cycles() -> None:
    source_a = _floating_tile(EW_FP16, [2.0, 3.0, 5.0, 7.0])
    source_b = _floating_tile(EW_FP16, [11.0, 13.0, 17.0, 19.0])

    def run(cpu_type: CPUFactory) -> dict[str, Any]:
        cpu = cpu_type(mem_size=MEM_SIZE)
        watchers = _seed_common_state(
            cpu,
            tmode=EW_FP16,
            src0=source_a,
            src1=source_b,
        )
        program = assemble("t.wmul\nhalt\nnop")
        cpu.load_bytes(0, program)
        cpu.pc = 0
        before_mex = _snapshot(cpu, watchers)
        pre_fallback: list[dict[str, Any]] = []
        if cpu_type is NativeMegapad64:
            pre_fallback = _install_dispatch_probe(cpu, "native", watchers)
        reported_cycles = cpu.run(max_steps=20)
        if cpu_type is NativeMegapad64:
            _assert_dispatch("native", before_mex, pre_fallback)
        return {
            "reported_cycles": reported_cycles,
            "state": _snapshot(cpu, watchers),
        }

    oracle = run(PythonMegapad64)
    native = run(NativeMegapad64)
    assert oracle["reported_cycles"] == oracle["state"]["cycle_count"]
    differences = _state_differences(oracle, native)
    assert not differences, (
        "accelerated run() did not preserve MEX cycle/stop semantics:\n  "
        + "\n  ".join(differences)
    )


@pytest.mark.parametrize(
    ("instruction", "expected_dispatch"),
    [
        pytest.param("t.add", "native", id="native-talu"),
        pytest.param("t.sum", "fallback", id="fallback-reduction"),
    ],
)
def test_run_steps_preserves_native_and_fallback_dispatch(
    instruction: str,
    expected_dispatch: Dispatch,
) -> None:
    source_a = _integer_tile(EW_U64, [MASK64, 7, 11, 13])
    source_b = _integer_tile(EW_U64, [1, 3, 5, 17])
    program = assemble(f"{instruction}\nhalt")

    def setup(cpu: Any) -> Watchers:
        return _seed_common_state(
            cpu,
            tmode=EW_U64,
            src0=source_a,
            src1=source_b,
            tctrl=0x2,
        )

    oracle_cpu = PythonMegapad64(mem_size=MEM_SIZE)
    oracle_watchers = setup(oracle_cpu)
    oracle_cpu.load_bytes(0, program)
    oracle_cpu.pc = 0
    oracle_cpu.step()

    native_cpu = NativeMegapad64(mem_size=MEM_SIZE)
    native_watchers = setup(native_cpu)
    native_cpu.load_bytes(0, program)
    native_cpu.pc = 0
    before_mex = _snapshot(native_cpu, native_watchers)
    pre_fallback = _install_dispatch_probe(
        native_cpu, expected_dispatch, native_watchers
    )

    steps_executed, stop_reason = native_cpu.run_steps(max_steps=1)

    assert (steps_executed, stop_reason) == (1, 0)
    _assert_dispatch(expected_dispatch, before_mex, pre_fallback)
    differences = _state_differences(
        _snapshot(oracle_cpu, oracle_watchers),
        _snapshot(native_cpu, native_watchers),
    )
    assert not differences, (
        f"run_steps diverged for {instruction!r}:\n  "
        + "\n  ".join(differences)
    )


def test_run_steps_preserves_native_prefix_before_python_fallback() -> None:
    source_a = _integer_tile(EW_U64, [1, 2, 3, 4])
    source_b = _integer_tile(EW_U64, [5, 6, 7, 8])
    program = assemble("nop\nt.sum\nhalt")

    def setup(cpu: Any) -> Watchers:
        watchers = _seed_common_state(
            cpu,
            tmode=EW_U64,
            src0=source_a,
            src1=source_b,
            tctrl=0x2,
        )
        cpu.load_bytes(0, program)
        cpu.pc = 0
        return watchers

    oracle_cpu = PythonMegapad64(mem_size=MEM_SIZE)
    oracle_watchers = setup(oracle_cpu)
    assert oracle_cpu.step() == 1
    after_native_prefix = _snapshot(oracle_cpu, oracle_watchers)

    raw_cpu = NativeMegapad64(mem_size=MEM_SIZE)
    raw_watchers = setup(raw_cpu)
    raw_result = _mp64_accel.run_steps(
        raw_cpu._cs,
        mmio_read8=raw_cpu._mmio_read8,
        mmio_write8=raw_cpu._mmio_write8,
        on_output=raw_cpu._do_output,
        csr_read_override=None,
        mmio_start=0xFFFF_FF00_0000_0000,
        mmio_end=0xFFFF_FF80_0000_0000,
        max_steps=2,
    )

    assert (
        raw_result.steps_executed,
        raw_result.total_cycles,
        raw_result.stop_reason,
    ) == (1, 1, 3)
    differences = _state_differences(
        after_native_prefix,
        _snapshot(raw_cpu, raw_watchers),
    )
    assert not differences, (
        "raw run_steps did not stop transactionally at the fallback boundary:\n  "
        + "\n  ".join(differences)
    )

    assert oracle_cpu.step() == 1
    after_fallback = _snapshot(oracle_cpu, oracle_watchers)

    native_cpu = NativeMegapad64(mem_size=MEM_SIZE)
    native_watchers = setup(native_cpu)
    pre_fallback = _install_dispatch_probe(
        native_cpu, "fallback", native_watchers
    )

    assert native_cpu.run_steps(max_steps=2) == (2, 0)
    _assert_dispatch("fallback", after_native_prefix, pre_fallback)
    differences = _state_differences(
        after_fallback,
        _snapshot(native_cpu, native_watchers),
    )
    assert not differences, (
        "wrapper lost prefix progress or diverged after Python fallback:\n  "
        + "\n  ".join(differences)
    )


@pytest.mark.parametrize(
    ("region", "attach_name", "base"),
    [
        pytest.param("hbw", "attach_hbw", 0x1_0000, id="hbw"),
        pytest.param("ext", "attach_ext_mem", 0x2_0000, id="ext"),
        pytest.param("vram", "attach_vram", 0x3_0000, id="vram"),
    ],
)
@pytest.mark.parametrize(
    "access",
    [
        pytest.param("read", id="read"),
        pytest.param("write", id="write"),
    ],
)
@pytest.mark.parametrize(
    ("offset", "complete_tile"),
    [
        pytest.param(64, True, id="exact-final-tile"),
        pytest.param(65, False, id="63-byte-tail"),
    ],
)
def test_attached_region_tail_requires_a_complete_64_byte_tile(
    region: str,
    attach_name: str,
    base: int,
    access: str,
    offset: int,
    complete_tile: bool,
) -> None:
    aperture_template = bytearray(
        (index * 3 + 1) & 0xFF for index in range(128)
    )
    source0 = bytes((index * 5 + 7) & 0xFF for index in range(64))
    source1 = bytes((index * 7 + 11) & 0xFF for index in range(64))
    destination = bytes([0xA5] * 64)

    def setup(cpu: Any) -> Watchers:
        # Seed Bank 0 so that a tile access falling through to it would be
        # both observable and destructive.
        cpu.mem[:] = bytes(
            (index * 13 + 0x3D) & 0xFF for index in range(MEM_SIZE)
        )
        aperture = bytearray(aperture_template)
        getattr(cpu, attach_name)(aperture, base, len(aperture))
        watchers = _seed_common_state(
            cpu,
            tmode=EW_U8,
            src0=source0,
            src1=source1,
            dst0=destination,
        )
        if access == "read":
            cpu.tsrc0 = base + offset
        else:
            cpu.tdst = base + offset
        watchers[region] = lambda: bytes(aperture)
        return watchers

    if complete_tile:
        oracle = _assert_native_matches_oracle(
            "t.add", setup, expected_dispatch="native"
        )
        if access == "read":
            expected = bytes(
                (left + right) & 0xFF
                for left, right in zip(aperture_template[64:128], source1)
            )
            assert oracle["after_mex"]["memory:dst0"] == expected
        else:
            assert (
                oracle["after_mex"][f"memory:{region}"][64:]
                != bytes(aperture_template[64:])
            )
        return

    # A tile that leaves its region lies outside the memory map: a bus
    # fault at the tile's address that moves nothing.
    result = _assert_trapping_tacc_matches_oracle(
        "t.add", setup, expected_dispatch="native"
    )
    assert result["ivec_id"] == IVEC_BUS_FAULT
    after = result["after"]
    assert after["interrupt"][2] == base + offset
    assert after[f"memory:{region}"] == bytes(aperture_template)
    assert after["memory:dst0"] == destination
    assert after["memory:bank0"] == result["before"]["memory:bank0"]


@pytest.mark.parametrize(
    "access",
    [
        pytest.param("read", id="read"),
        pytest.param("write", id="write"),
    ],
)
def test_main_memory_final_63_bytes_are_a_bus_fault_not_a_tile(
    access: str,
) -> None:
    tail_address = MEM_SIZE - 63
    initial_memory = bytes(
        (index * 11 + 0x27) & 0xFF for index in range(MEM_SIZE)
    )
    source0 = bytes((index * 3 + 1) & 0xFF for index in range(64))
    source1 = bytes((index * 5 + 9) & 0xFF for index in range(64))

    def setup(cpu: Any) -> Watchers:
        cpu.mem[:] = initial_memory
        watchers = _seed_common_state(
            cpu,
            tmode=EW_U8,
            src0=source0,
            src1=source1,
        )
        if access == "read":
            cpu.tsrc0 = tail_address
        else:
            cpu.tdst = tail_address
        return watchers

    # The tile's last byte lies past Bank 0, outside the memory map.
    result = _assert_trapping_tacc_matches_oracle(
        "t.add", setup, expected_dispatch="native"
    )
    assert result["ivec_id"] == IVEC_BUS_FAULT
    after = result["after"]
    assert after["interrupt"][2] == tail_address
    assert after["memory:bank0"] == result["before"]["memory:bank0"]


@pytest.mark.parametrize(
    ("region", "attach_name"),
    [
        pytest.param("hbw", "attach_hbw", id="hbw"),
        pytest.param("ext", "attach_ext_mem", id="ext"),
        pytest.param("vram", "attach_vram", id="vram"),
    ],
)
@pytest.mark.parametrize(
    "access",
    [
        pytest.param("ld.h r1, r2", id="load-halfword"),
        pytest.param("st.h r1, r2", id="store-halfword"),
    ],
)
@pytest.mark.parametrize(
    "boundary",
    [
        pytest.param("enter", id="enter-aperture"),
        pytest.param("exit", id="exit-aperture"),
    ],
)
def test_scalar_halfword_crosses_aperture_tail_byte_by_byte(
    region: str,
    attach_name: str,
    access: str,
    boundary: str,
) -> None:
    """Mirror system.py's byte routing at a scalar aperture boundary.

    The two-byte aperture directly follows a 256-byte Bank 0.  A halfword
    that enters it from Bank 0 crosses two mapped regions byte by byte; one
    that leaves it runs into no memory and is a bus fault at that byte,
    with no byte written.
    """
    program_address = 0x80
    base = 256
    start_address = base - 1 if boundary == "enter" else base + 1

    def run(cpu_type: CPUFactory) -> dict[str, Any]:
        cpu = cpu_type(mem_size=256)
        cpu.mem[:] = bytes((index * 7 + 5) & 0xFF for index in range(256))
        aperture = bytearray([0xAA, 0xBB])
        getattr(cpu, attach_name)(aperture, base, len(aperture))

        original_read8 = cpu.mem_read8
        original_write8 = cpu.mem_write8

        def mapped_read8(addr: int) -> int:
            address = addr & MASK64
            if base <= address < base + len(aperture):
                return aperture[address - base]
            return original_read8(address)

        def mapped_write8(addr: int, value: int) -> None:
            address = addr & MASK64
            if base <= address < base + len(aperture):
                aperture[address - base] = value & 0xFF
            else:
                original_write8(address, value)

        def mapped_read16(addr: int) -> int:
            return (
                mapped_read8(addr)
                | (mapped_read8((addr + 1) & MASK64) << 8)
            )

        def mapped_write16(addr: int, value: int) -> None:
            # Both bytes resolve before either moves, as the native core's
            # bytewise route does.
            mapped_read16(addr)
            mapped_write8(addr, value)
            mapped_write8((addr + 1) & MASK64, value >> 8)

        cpu.mem_read8 = mapped_read8
        cpu.mem_write8 = mapped_write8
        cpu.mem_read16 = mapped_read16
        cpu.mem_write16 = mapped_write16

        cpu.regs[1] = start_address
        cpu.regs[2] = start_address
        if access.startswith("ld"):
            cpu.mem[base - 1] = 0xCC
        else:
            cpu.regs[2] = 0xCCDD
        cpu.load_bytes(program_address, assemble(access))
        cpu.pc = program_address
        trap = None
        try:
            cycles = cpu.step()
        except TrapError as raised:
            cycles = None
            trap = raised.ivec_id
        return {
            "cycles": cycles,
            "trap": trap,
            "state": _snapshot(cpu, {region: lambda: bytes(aperture)}),
        }

    oracle = run(PythonMegapad64)
    native = run(NativeMegapad64)
    differences = _state_differences(oracle, native)
    assert not differences, (
        f"scalar {access} crossed the {region} {boundary} boundary "
        "differently:\n  "
        + "\n  ".join(differences)
    )
    if boundary == "exit":
        assert oracle["trap"] == IVEC_BUS_FAULT
        assert oracle["state"]["interrupt"][2] == base + 2
        assert oracle["state"][f"memory:{region}"] == b"\xAA\xBB"
    elif access.startswith("ld"):
        assert oracle["trap"] is None
        assert oracle["state"]["regs"][1] == 0xAACC
    else:
        assert oracle["trap"] is None
        assert oracle["state"][f"memory:{region}"] == b"\xCC\xBB"
        assert oracle["state"]["memory:bank0"][base - 1] == 0xDD


def test_attached_regions_support_exact_tiles_near_uint64_max() -> None:
    hbw_base = MASK64 - 191
    ext_base = MASK64 - 127
    vram_base = MASK64 - 63
    source0_template = bytearray((index * 3 + 1) & 0xFF for index in range(64))
    source1_template = bytearray((index * 5 + 7) & 0xFF for index in range(64))
    destination_template = bytearray([0xA5] * 64)

    def setup(cpu: Any) -> Watchers:
        source0 = bytearray(source0_template)
        source1 = bytearray(source1_template)
        destination = bytearray(destination_template)
        cpu.attach_hbw(source0, hbw_base, 64)
        cpu.attach_ext_mem(source1, ext_base, 64)
        cpu.attach_vram(destination, vram_base, 64)
        cpu.tmode = EW_U8
        cpu.tctrl = 0
        cpu.tsrc0 = hbw_base
        cpu.tsrc1 = ext_base
        cpu.tdst = vram_base
        cpu.acc = [1, 2, 3, 4]
        cpu.flags_unpack(0b1010_1100)
        return {
            "hbw": lambda: bytes(source0),
            "ext": lambda: bytes(source1),
            "vram": lambda: bytes(destination),
        }

    oracle = _assert_native_matches_oracle(
        "t.add", setup, expected_dispatch="native"
    )
    assert oracle["after_mex"]["memory:vram"] != bytes(destination_template)


@pytest.mark.parametrize(
    ("region", "attach_name"),
    [
        pytest.param("hbw", "attach_hbw", id="hbw"),
        pytest.param("ext", "attach_ext_mem", id="ext"),
        pytest.param("vram", "attach_vram", id="vram"),
    ],
)
@pytest.mark.parametrize(
    "access",
    [
        pytest.param("read", id="read"),
        pytest.param("write", id="write"),
    ],
)
def test_near_uint64_max_address_cannot_overflow_aperture_bounds(
    region: str,
    attach_name: str,
    access: str,
) -> None:
    """A failed range check must not turn into an out-of-bounds host pointer.

    The aperture starts at address 0, so a tile address 32 bytes below 2^64,
    whose end wraps past zero, would pass a bounds check that overflowed.
    The tile lies outside the memory map: both cores fault at its address
    and move nothing.  The program sits in Bank 0 above the aperture, which
    holds the addresses below 64.
    """
    script = textwrap.dedent(
        f"""
        import json
        import resource

        from emulator.accel_wrapper import Megapad64
        from asm import assemble
        from emulator.megapad64 import MASK64, TrapError

        resource.setrlimit(resource.RLIMIT_CORE, (0, 0))
        cpu = Megapad64(mem_size=512)
        aperture = bytearray(range(64))
        cpu.{attach_name}(aperture, 0, 64)
        cpu.mem[:] = bytes((index * 11 + 3) & 0xff for index in range(512))
        cpu.tmode = 0
        cpu.mem[128:192] = bytes([1]) * 64
        cpu.mem[192:256] = bytes([2]) * 64
        cpu.mem[256:320] = bytes([0xA5]) * 64
        if {access!r} == "read":
            cpu.tsrc0 = MASK64 - 31
            cpu.tsrc1 = 128
            cpu.tdst = 256
        else:
            cpu.tsrc0 = 128
            cpu.tsrc1 = 192
            cpu.tdst = MASK64 - 31
        cpu.load_bytes(0x180, assemble("t.add\\nhalt"))
        cpu.pc = 0x180

        def forbid_fallback():
            raise AssertionError("overflowing aperture address left native path")

        cpu._step_python_fallback = forbid_fallback
        try:
            mex_cycles = cpu.step()
            ivec_id = None
        except TrapError as trap:
            mex_cycles = None
            ivec_id = trap.ivec_id
        print(json.dumps({{
            "mex_cycles": mex_cycles,
            "ivec_id": ivec_id,
            "trap_addr": cpu.trap_addr,
            "pc": cpu.pc,
            "cycle_count": cpu.cycle_count,
            "acc": list(cpu.acc),
            "flags": cpu.flags_pack(),
            "tctrl": cpu.tctrl,
            "mem": bytes(cpu.mem).hex(),
            "aperture": bytes(aperture).hex(),
        }}, sort_keys=True))
        """
    )
    completed = subprocess.run(
        [sys.executable, "-c", script],
        check=False,
        capture_output=True,
        text=True,
        timeout=10,
    )
    assert completed.returncode == 0, (
        f"native MEX crashed during overflowing {region} {access} "
        f"(returncode={completed.returncode}, stderr={completed.stderr!r})"
    )
    native = json.loads(completed.stdout)

    cpu = PythonMegapad64(mem_size=512)
    aperture = bytearray(range(64))
    getattr(cpu, attach_name)(aperture, 0, 64)
    cpu.mem[:] = bytes((index * 11 + 3) & 0xFF for index in range(512))
    cpu.tmode = 0
    cpu.mem[128:192] = bytes([1]) * 64
    cpu.mem[192:256] = bytes([2]) * 64
    cpu.mem[256:320] = bytes([0xA5]) * 64
    if access == "read":
        cpu.tsrc0 = MASK64 - 31
        cpu.tsrc1 = 128
        cpu.tdst = 256
    else:
        cpu.tsrc0 = 128
        cpu.tsrc1 = 192
        cpu.tdst = MASK64 - 31
    cpu.load_bytes(0x180, assemble("t.add\nhalt"))
    cpu.pc = 0x180
    memory_before = bytes(cpu.mem)
    with pytest.raises(TrapError) as trap:
        cpu.step()
    oracle = {
        "mex_cycles": None,
        "ivec_id": trap.value.ivec_id,
        "trap_addr": cpu.trap_addr,
        "pc": cpu.pc,
        "cycle_count": cpu.cycle_count,
        "acc": list(cpu.acc),
        "flags": cpu.flags_pack(),
        "tctrl": cpu.tctrl,
        "mem": bytes(cpu.mem).hex(),
        "aperture": bytes(aperture).hex(),
    }
    assert oracle["ivec_id"] == IVEC_BUS_FAULT
    assert oracle["trap_addr"] == MASK64 - 31
    assert bytes.fromhex(oracle["mem"]) == memory_before
    assert bytes.fromhex(oracle["aperture"]) == bytes(range(64))
    assert native == oracle


def test_halt_exception_class_is_the_public_oracle() -> None:
    """Guard the helper itself: both public CPUs expose the same halt error."""
    for cpu_type in (PythonMegapad64, NativeMegapad64):
        cpu = cpu_type(mem_size=128)
        cpu.load_bytes(0, assemble("halt"))
        cpu.step()
        with pytest.raises(HaltError):
            cpu.step()


# ---------------------------------------------------------------------------
# Seeded native/oracle differential over FP16/BF16 tile operations
# ---------------------------------------------------------------------------

_FP_DIFFERENTIAL_INSTRUCTIONS = (
    "t.add", "t.sub", "t.and", "t.or", "t.xor", "t.min", "t.max", "t.abs",
    "t.mul", "t.dot", "t.wmul", "t.mac", "t.fma", "t.dotacc",
    "t.sum", "t.rmin", "t.rmax", "t.l1", "t.sumsq", "t.minidx", "t.maxidx",
    "t.add r3", "t.mul r3", "t.fma r3", "t.dot r3",
    ".db 0xE8, 0x07",  # immediate ADD
    ".db 0xE9, 0x05",  # immediate MUL
    ".db 0xEC, 0x01",  # in-place SUB
    ".db 0xED, 0x04",  # in-place FMA
)


def _random_float_lanes(rng: random.Random, fmt: Any, count: int) -> list[int]:
    specials = (
        0, fmt.sign_bit, fmt.infinity, fmt.infinity | fmt.sign_bit,
        fmt.canonical_nan, fmt.infinity | 1, fmt.sign_bit | fmt.infinity | 5,
        1, fmt.sign_bit | 1, fmt.max_finite, fmt.max_finite | fmt.sign_bit,
        (1 << fmt.fraction_bits) - 1, 1 << fmt.fraction_bits,
    )
    anchor_exponent = rng.randrange(1, fmt.exponent_field_max)
    lanes = []
    for _ in range(count):
        choice = rng.random()
        if choice < 0.12:
            lanes.append(rng.choice(specials))
        elif choice < 0.45:
            lanes.append(rng.getrandbits(fmt.width))
        else:
            exponent = min(
                fmt.exponent_field_max - 1,
                max(0, anchor_exponent + rng.randint(-3, 3)),
            )
            lanes.append(
                (rng.getrandbits(1) << (fmt.width - 1))
                | (exponent << fmt.fraction_bits)
                | rng.getrandbits(fmt.fraction_bits)
            )
    return lanes


@pytest.mark.parametrize("instruction", _FP_DIFFERENTIAL_INSTRUCTIONS)
@pytest.mark.parametrize(
    "ew",
    [pytest.param(EW_FP16, id="fp16"), pytest.param(EW_BF16, id="bf16")],
)
def test_fp_mex_native_matches_oracle_on_seeded_tiles(
    instruction: str,
    ew: int,
) -> None:
    fmt = ieee_fp.FORMAT_BY_EW[ew]
    rng = random.Random(f"{instruction}/{ew}")
    for tctrl in (0, 1, 2, 3):
        for _ in range(6):
            src0 = bytes(tile_float.pack_lanes(
                fmt, _random_float_lanes(rng, fmt, 32)))
            src1 = bytes(tile_float.pack_lanes(
                fmt, _random_float_lanes(rng, fmt, 32)))
            dst0 = bytes(tile_float.pack_lanes(
                fmt, _random_float_lanes(rng, fmt, 32)))
            acc = tuple(
                ieee_fp.from_double(
                    ieee_fp.FP32,
                    ieee_fp.to_double(fmt, _random_float_lanes(rng, fmt, 1)[0]),
                ) | (rng.getrandbits(32) << 32 if rng.random() < 0.3 else 0)
                for _ in range(4)
            )
            register = rng.getrandbits(64)

            def setup(cpu: Any) -> Watchers:
                watchers = _seed_common_state(
                    cpu,
                    tmode=ew,
                    src0=src0,
                    src1=src1,
                    dst0=dst0,
                    tctrl=tctrl,
                    acc=acc,
                )
                cpu.regs[3] = register
                return watchers

            _assert_native_matches_oracle(
                instruction, setup, expected_dispatch="native"
            )


_WIDE_FP_DIFFERENTIAL_INSTRUCTIONS = (
    "t.add", "t.sub", "t.and", "t.or", "t.xor", "t.min", "t.max", "t.abs",
    "t.mul", "t.wmul", "t.mac", "t.fma", "t.dot", "t.dotacc",
    "t.sum", "t.rmin", "t.rmax", "t.l1", "t.sumsq", "t.minidx", "t.maxidx",
    "t.add r3", "t.mul r3", "t.fma r3", "t.dot r3",
    ".db 0xE8, 0x07",  # immediate ADD
    ".db 0xE9, 0xFF",  # immediate MUL
    ".db 0xEA, 0x21",  # immediate TRED (SUM of the tile)
    ".db 0xEC, 0x01",  # in-place SUB
    ".db 0xED, 0x04",  # in-place FMA
    ".db 0xED, 0x05",  # in-place DOTACC
)


@pytest.mark.parametrize("instruction", _WIDE_FP_DIFFERENTIAL_INSTRUCTIONS)
@pytest.mark.parametrize(
    "ew",
    [pytest.param(EW_FP32, id="fp32"), pytest.param(EW_FP64, id="fp64")],
)
def test_wide_fp_native_matches_oracle_on_seeded_tiles(
    instruction: str,
    ew: int,
) -> None:
    """FP32/FP64 element-wise operations, reductions, and dot products run
    natively and bit-exactly, under every accumulator control."""
    if ew == EW_FP64 and instruction == "t.wmul":
        pytest.skip("FP64 WMUL is illegal (covered by the trap test)")
    fmt = ieee_fp.FORMAT_BY_EW[ew]
    lanes = 64 // (fmt.width // 8)
    rng = random.Random(f"{instruction}/{ew}")
    for index in range(24):
        src0 = bytes(tile_float.pack_lanes(
            fmt, _random_float_lanes(rng, fmt, lanes)))
        src1 = bytes(tile_float.pack_lanes(
            fmt, _random_float_lanes(rng, fmt, lanes)))
        dst0 = bytes(tile_float.pack_lanes(
            fmt, _random_float_lanes(rng, fmt, lanes)))
        register = rng.getrandbits(64)
        tctrl = index % 4
        acc = tuple(
            _random_float_lanes(rng, ieee_fp.FP64, 1)[0] for _ in range(4)
        )

        def setup(cpu: Any) -> Watchers:
            watchers = _seed_common_state(
                cpu,
                tmode=ew,
                src0=src0,
                src1=src1,
                dst0=dst0,
                tctrl=tctrl,
                acc=acc,
            )
            cpu.regs[3] = register
            return watchers

        _assert_native_matches_oracle(
            instruction, setup, expected_dispatch="native"
        )


@pytest.mark.parametrize(
    "instruction",
    ["t.zero", "t.trans", "t.shuffle", "t.movbank", "t.loadc", "t.load2d",
     "t.store2d", "t.popcnt", ".db 0xE3, 0x07, 0x05"],
)
@pytest.mark.parametrize(
    "ew",
    [pytest.param(EW_FP32, id="fp32"), pytest.param(EW_FP64, id="fp64")],
)
def test_wide_fp_raw_lane_operations_match_oracle(
    instruction: str,
    ew: int,
) -> None:
    """Raw lane operations run in FP32/FP64 at the format's lane width."""
    rng = random.Random(f"raw/{instruction}/{ew}")
    src0 = bytes(rng.getrandbits(8) for _ in range(64))
    src1 = bytes(rng.getrandbits(8) for _ in range(64))

    def setup(cpu: Any) -> Watchers:
        watchers = _seed_common_state(
            cpu,
            tmode=ew,
            src0=src0,
            src1=src1,
            tctrl=0x1,
        )
        # Keep the LOADC/LOAD2D/STORE2D cursor clear of the program at 0.
        cpu.sc = 48
        return watchers

    _assert_native_matches_oracle(
        instruction, setup, expected_dispatch="fallback"
    )


@pytest.mark.parametrize("cpu_type", [PythonMegapad64, NativeMegapad64])
def test_float_tile_extra_cycles_follow_the_timing_table(
    cpu_type: CPUFactory,
) -> None:
    """docs/floating-point.md §10, measured against the zero-cost AND."""
    reductions = ("t.dot", "t.dotacc", "t.sum", "t.l1", "t.sumsq", "t.rmin",
                  "t.minidx", "t.popcnt")
    expected = {
        EW_FP16: {"t.add": 0, "t.sub": 0, "t.min": 0, "t.mul": 1,
                  "t.mac": 2, "t.fma": 2, "t.wmul": 2,
                  **dict(zip(reductions, (3, 3, 0, 0, 0, 0, 0, 0)))},
        EW_FP32: {"t.add": 4, "t.sub": 4, "t.min": 0, "t.mul": 4,
                  "t.mac": 4, "t.fma": 4, "t.wmul": 5,
                  **dict(zip(reductions, (13, 12, 9, 9, 13, 0, 0, 0)))},
        EW_FP64: {"t.add": 4, "t.sub": 4, "t.min": 0, "t.mul": 4,
                  "t.mac": 4, "t.fma": 4,
                  **dict(zip(reductions, (9, 8, 5, 5, 9, 0, 0, 0)))},
    }

    def cycles(ew: int, instruction: str) -> int:
        cpu = cpu_type(mem_size=MEM_SIZE)
        _seed_common_state(cpu, tmode=ew, src0=bytes(64), src1=bytes(64))
        cpu.load_bytes(0, assemble(instruction))
        cpu.pc = 0
        return cpu.step()

    for ew, table in expected.items():
        base = cycles(ew, "t.and")
        for instruction, extra in table.items():
            assert cycles(ew, instruction) - base == extra, (ew, instruction)


_ALL_TILE_FORMATS = (0x00, 0x10, 0x01, 0x11, 0x02, 0x12, 0x03, 0x13,
                     EW_FP16, EW_BF16, EW_FP32, EW_FP64)


def _random_format_tile(rng: random.Random, tmode: int) -> bytes:
    ew = tmode & 0xF
    if ew >= EW_FP16:
        fmt = ieee_fp.FORMAT_BY_EW[ew]
        return bytes(tile_float.pack_lanes(
            fmt, _random_float_lanes(rng, fmt, 64 // (fmt.width // 8))))
    width = 1 << ew
    lanes = []
    for _ in range(64 // width):
        pick = rng.random()
        if pick < 0.2:
            lanes.append(rng.choice((0, 1, (1 << (8 * width)) - 1,
                                     1 << (8 * width - 1))))
        else:
            lanes.append(rng.getrandbits(8 * width))
    return b"".join(lane.to_bytes(width, "little") for lane in lanes)


@pytest.mark.parametrize(
    "instruction",
    ["t.vsel", "t.vsel r3"]
    + [f"t.cmp {pred}{form}" for pred in
       ("eq", "ne", "lt", "le", "gt", "ge", "unord", "ord")
       for form in ("", ", r3", ", inplace")],
)
@pytest.mark.parametrize("tmode", _ALL_TILE_FORMATS)
def test_select_and_compare_masks_match_oracle(
    instruction: str,
    tmode: int,
) -> None:
    """VSEL and TCMP run natively and bit-exactly in every format."""
    rng = random.Random(f"{instruction}/{tmode}")
    for index in range(8):
        src0 = _random_format_tile(rng, tmode)
        src1 = src0 if index == 0 else _random_format_tile(rng, tmode)
        dst0 = _random_format_tile(rng, tmode)
        register = rng.getrandbits(64)

        def setup(cpu: Any) -> Watchers:
            watchers = _seed_common_state(
                cpu, tmode=tmode, src0=src0, src1=src1, dst0=dst0,
            )
            cpu.regs[3] = register
            return watchers

        _assert_native_matches_oracle(
            instruction, setup, expected_dispatch="native"
        )


@pytest.mark.parametrize(
    "instruction", ["t.div", "t.div r3", "t.div inplace", "t.sqrt"])
@pytest.mark.parametrize("tmode", (EW_FP16, EW_BF16, EW_FP32, EW_FP64))
def test_divide_and_square_root_match_oracle(
    instruction: str,
    tmode: int,
) -> None:
    """TDIV and TSQRT run natively, correctly rounded, at the §10 cost."""
    rng = random.Random(f"{instruction}/{tmode}")
    for index in range(8):
        src0 = _random_format_tile(rng, tmode)
        src1 = src0 if index == 0 else _random_format_tile(rng, tmode)
        dst0 = _random_format_tile(rng, tmode)
        register = rng.getrandbits(64)

        def setup(cpu: Any) -> Watchers:
            watchers = _seed_common_state(
                cpu, tmode=tmode, src0=src0, src1=src1, dst0=dst0,
            )
            cpu.regs[3] = register
            return watchers

        _assert_native_matches_oracle(
            instruction, setup, expected_dispatch="native"
        )


_TCVT_PAIRS = [
    (source, target)
    for source in range(8)
    for target in range(8)
    if source != target and (source >= EW_FP16 or target >= EW_FP16)
]


@pytest.mark.parametrize(("source", "target"), _TCVT_PAIRS)
@pytest.mark.parametrize("mode_bits", [0x00, 0x10, 0x40, 0x50])
def test_tcvt_region_matches_oracle(
    source: int,
    target: int,
    mode_bits: int,
) -> None:
    """TCVT converts every format pair natively; signedness and
    float-to-int rounding come from TMODE[4] and TMODE[6]."""
    names = ("u8", "u16", "u32", "u64", "fp16", "bf16", "fp32", "fp64")
    widths = (1, 2, 4, 8, 2, 2, 4, 8)
    k = max(widths[source], widths[target]) // min(
        widths[source], widths[target])
    reads = k if widths[target] < widths[source] else 1
    writes = k if widths[target] > widths[source] else 1
    rng = random.Random(f"tcvt/{source}/{target}/{mode_bits}")
    region = b"".join(_random_format_tile(rng, source | (mode_bits & 0x10))
                      for _ in range(reads))
    base = 0x800

    def setup(cpu: Any) -> Watchers:
        watchers = _seed_common_state(
            cpu, tmode=source | mode_bits, src0=bytes(64), src1=bytes(64),
        )
        cpu.mem[base:base + len(region)] = region
        cpu.mem[0xC00:0xE00] = bytes([0x5A]) * 0x200
        cpu.tsrc0 = base
        cpu.tdst = 0xC00
        watchers["region"] = lambda: bytes(cpu.mem[0xC00:0xE00])
        return watchers

    result = _assert_native_matches_oracle(
        f"t.cvt {names[target]}", setup, expected_dispatch="native"
    )
    assert result["mex_cycles"] == 2 + 4 + (k - 1)
    written = result["after_mex"]["memory:region"]
    assert written[64 * writes:] == bytes([0x5A]) * (0x200 - 64 * writes)


@pytest.mark.parametrize(
    ("encoding", "length"),
    [
        pytest.param(bytes((0xE3, 0x07, 0x02)), 3, id="rrot"),
        pytest.param(bytes((0xE7, 0x07, 0x03, 0x02)), 4, id="broadcast-rrot"),
        pytest.param(bytes((0xEF, 0x07, 0x02)), 3, id="in-place-rrot"),
        pytest.param(bytes((0xE5, 0x00, 0x03)), 3, id="broadcast-mul"),
        pytest.param(bytes((0xEB, 0x07)), 2, id="immediate-tsys"),
        pytest.param(bytes((0xE0, 0x00)), 2, id="talu"),
    ],
)
def test_skip_steps_over_the_complete_mex_encoding(
    encoding: bytes,
    length: int,
) -> None:
    """RROT carries a control byte after any broadcast register byte; the
    immediate form forces function 0 and never does.  Each encoding is
    followed by 0x02 so a short skip would halt one byte early."""

    program = bytes((0xF6, 0x30)) + encoding + bytes((0x02,))
    assert len(encoding) == length
    for cpu_type in (PythonMegapad64, NativeMegapad64):
        cpu = cpu_type(mem_size=MEM_SIZE)
        cpu.load_bytes(0, program)
        cpu.pc = 0
        with pytest.raises(HaltError):
            for _ in range(8):
                cpu.step()
        assert cpu.pc == 2 + length + 1, cpu_type.__name__
