# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""ALU and IMM flags against the ISA reference's full-precision rule.

docs/isa-reference.md (Flags Register) gives every flag-setting operation
its rule: C and V of ADD, ADC, SUB, SBB, CMP and NEG come from the exact
result, not from a sum wrapped to 64 bits, MOV changes no flag, and only CMP
and CMPI set G.  The oracle here restates that rule with Python's unbounded
integers and runs each operation once over edge operands and both carry
inputs on the Python model and the native engine, full core and microcore.
``rtl/sim/tb_alu.v`` holds the RTL's shared ALU to the same rule, and the
R16-R31 program (``rtl/sim/gen_micro_rex_program.py``) compares the RTL
microcore's FLAGS with the emulator's after every operation.
"""

from __future__ import annotations

import itertools

import pytest

from emulator.accel_wrapper import Megapad64 as NativeMegapad64
from emulator.accel_wrapper import Megapad64Micro as NativeMegapad64Micro
from emulator.megapad64 import CSR_ICACHE_CTRL, Megapad64, Megapad64Micro


MASK = (1 << 64) - 1
MIN_SIGNED = -(1 << 63)
MAX_SIGNED = (1 << 63) - 1
START = 0x100

EDGES = (
    0, 1, 2, 5, 0x7F, 0x80, 0xFF,
    0x0123_4567_89AB_CDEF,
    0x7FFF_FFFF_FFFF_FFFE, 0x7FFF_FFFF_FFFF_FFFF,
    0x8000_0000_0000_0000, 0x8000_0000_0000_0001,
    0xFFFF_FFFF_FFFF_FFFE, 0xFFFF_FFFF_FFFF_FFFF,
)
SHIFT_COUNTS = (0, 1, 4, 31, 63, 64, 65, 0xFFFF_FFFF_FFFF_FFC1)
IMMEDIATES = (0x00, 0x01, 0x05, 0x7F, 0x80, 0xFE, 0xFF)

# FLAGS bits: [S I G P V N C Z].  Two settings of the flags the instruction
# reads or must keep: everything clear, and everything but I set.
PRESETS = (0x00, 0x02, 0xBF, 0xBD)

ALU_NAMES = ("ADD", "ADC", "SUB", "SBB", "AND", "OR", "XOR", "CMP",
             "MOV", "NOT", "NEG", "SHL", "SHR", "SAR", "ROL", "ROR")
IMM_NAMES = {0x2: "ADDI", 0x3: "ANDI", 0x4: "ORI", 0x5: "XORI",
             0x6: "CMPI", 0x7: "SUBI"}


def _signed(value: int) -> int:
    return value - (1 << 64) if value >> 63 else value


def _parity(value: int) -> int:
    return 1 - bin(value & 0xFF).count("1") % 2


def _overflows(exact: int) -> int:
    return 0 if MIN_SIGNED <= exact <= MAX_SIGNED else 1


def _flags(byte: int) -> dict[str, int]:
    return {name: (byte >> bit) & 1 for bit, name in
            enumerate(("Z", "C", "N", "V", "P", "G", "I", "S"))}


def _pack(flags: dict[str, int]) -> int:
    return sum(flags[name] << bit for bit, name in
               enumerate(("Z", "C", "N", "V", "P", "G", "I", "S")))


def oracle(name: str, a: int, b: int, preset: int) -> tuple[int | None, int]:
    """Return (value written to Rd or None, FLAGS) for one operation."""
    f = _flags(preset)
    carry = f["C"]
    result: int | None
    if name in ("ADD", "ADDI", "ADC"):
        carry_in = carry if name == "ADC" else 0
        result = (a + b + carry_in) & MASK
        f["C"] = int(a + b + carry_in > MASK)
        f["V"] = _overflows(_signed(a) + _signed(b) + carry_in)
    elif name in ("SUB", "SUBI", "CMP", "CMPI", "SBB", "NEG"):
        first, borrow = a, 0
        if name == "SBB":
            borrow = 1 - carry
        if name == "NEG":
            first = 0
        result = (first - b - borrow) & MASK
        f["C"] = int(first - b - borrow >= 0)          # no borrow
        f["V"] = _overflows(_signed(first) - _signed(b) - borrow)
        if name in ("CMP", "CMPI"):
            f["G"] = int(first > b)
    elif name in ("AND", "ANDI", "OR", "ORI", "XOR", "XORI", "NOT"):
        result = {"AND": a & b, "ANDI": a & b, "OR": a | b, "ORI": a | b,
                  "XOR": a ^ b, "XORI": a ^ b, "NOT": ~b & MASK}[name]
        f["C"] = 0
        f["V"] = 0
    elif name == "MOV":
        return b, preset
    elif name in ("SHL", "SHR", "SAR"):
        count = b & 63
        if name == "SHL":
            result = (a << count) & MASK
            f["C"] = (a >> (64 - count)) & 1 if count else 0
        elif name == "SHR":
            result = a >> count
            f["C"] = (a >> (count - 1)) & 1 if count else 0
        else:
            result = (_signed(a) >> count) & MASK
            f["C"] = (a >> (count - 1)) & 1 if count else 0
    elif name in ("ROL", "ROR"):
        count = b & 63
        if name == "ROL":
            result = ((a << count) | (a >> (64 - count))) & MASK
        else:
            result = ((a >> count) | (a << (64 - count))) & MASK
    else:
        raise AssertionError(name)
    f["Z"] = int(result == 0)
    f["N"] = result >> 63
    f["P"] = _parity(result)
    if name in ("CMP", "CMPI"):
        return None, _pack(f)
    return result, _pack(f)


FACTORIES = {
    "python-full": lambda: Megapad64(mem_size=0x1000),
    "native-full": lambda: NativeMegapad64(mem_size=0x1000),
    "python-micro": lambda: Megapad64Micro(mem_size=0x1000, core_id=4,
                                           num_cores=16),
    "native-micro": lambda: NativeMegapad64Micro(mem_size=0x1000, core_id=4,
                                                 num_cores=16),
}


def _execute(cpu, code: bytes, a: int, b: int, preset: int):
    cpu.load_bytes(START, code)
    # A full core's I-cache keeps the previous instruction's line; enable
    # and invalidate it so the new bytes are fetched.  Microcores have none.
    cpu.csr_write(CSR_ICACHE_CTRL, 3)
    cpu.pc = START
    cpu.regs[1] = a
    cpu.regs[2] = b
    cpu.flags_unpack(preset)
    cpu.step()
    assert cpu.pc == START + len(code)
    return cpu.regs[1], cpu.flags_pack()


@pytest.mark.parametrize("backend", sorted(FACTORIES))
def test_register_alu_flags_follow_the_full_precision_rule(backend):
    cpu = FACTORIES[backend]()
    mismatches = []
    for sub, name in enumerate(ALU_NAMES):
        code = bytes((0x70 | sub, 0x12))           # op R1, R2
        operands = EDGES if sub < 0xB else SHIFT_COUNTS
        for a, b, preset in itertools.product(EDGES, operands, PRESETS):
            value, flags = _execute(cpu, code, a, b, preset)
            want_value, want_flags = oracle(name, a, b, preset)
            if want_value is None:
                want_value = a
            if (value, flags) != (want_value, want_flags):
                mismatches.append(
                    f"{name} {a:#x}, {b:#x} flags {preset:#04x}: "
                    f"got {value:#x} {flags:#04x}, "
                    f"want {want_value:#x} {want_flags:#04x}")
    assert mismatches == [], "\n".join(mismatches[:20])


@pytest.mark.parametrize("backend", sorted(FACTORIES))
def test_immediate_flags_follow_the_full_precision_rule(backend):
    cpu = FACTORIES[backend]()
    mismatches = []
    for sub, name in IMM_NAMES.items():
        for a, imm, preset in itertools.product(EDGES, IMMEDIATES, PRESETS):
            code = bytes((0x60 | sub, 0x10, imm))     # op R1, imm8
            # ADDI, CMPI and SUBI sign-extend the immediate; the logic
            # operations zero-extend it.
            operand = imm
            if name in ("ADDI", "CMPI", "SUBI") and imm & 0x80:
                operand = imm | (MASK ^ 0xFF)
            value, flags = _execute(cpu, code, a, 0, preset)
            want_value, want_flags = oracle(name, a, operand, preset)
            if want_value is None:
                want_value = a
            if (value, flags) != (want_value, want_flags):
                mismatches.append(
                    f"{name} {a:#x}, {imm:#04x} flags {preset:#04x}: "
                    f"got {value:#x} {flags:#04x}, "
                    f"want {want_value:#x} {want_flags:#04x}")
    assert mismatches == [], "\n".join(mismatches[:20])


@pytest.mark.parametrize("backend", sorted(FACTORIES))
def test_immediate_loads_and_shifts_change_no_flag(backend):
    cpu = FACTORIES[backend]()
    for code in (
        bytes((0x60, 0x10, 0x00)),                    # LDI R1, 0
        bytes((0xF0, 0x60, 0x10)) + bytes(8),         # EXT.IMM64 LDI R1, 0
        bytes((0x61, 0x10, 0x00, 0x80)),              # LHI R1, 0x8000
        bytes((0x68, 0x1F)), bytes((0x69, 0x1F)),     # LSLI / LSRI R1, 15
        bytes((0x6A, 0x1F)), bytes((0x6B, 0x1F)),     # ASRI / ROLI R1, 15
    ):
        for a, preset in itertools.product(EDGES, PRESETS):
            _, flags = _execute(cpu, code, a, 0, preset)
            assert flags == preset, (code.hex(), a, preset)


def test_documented_edge_cases():
    """The cases the RTL and the emulator used to disagree on."""
    assert oracle("ADC", 0, MAX_SIGNED, 0x02)[1] & 0x08       # V
    assert not oracle("SBB", 5, MASK, 0x00)[1] & 0x02         # borrow
    assert oracle("ADC", 7, MASK, 0x02)[1] & 0x02             # carry out
    assert oracle("NEG", 0, 0, 0x00)[1] & 0x02                # no borrow
    assert not oracle("NEG", 0, 1, 0x00)[1] & 0x02
    assert oracle("NEG", 0, 1 << 63, 0x00)[1] & 0x08          # V
    assert oracle("SUB", 9, 1, 0x00)[1] & 0x20 == 0           # G kept
    assert oracle("MOV", 0, 0, 0xBD) == (0, 0xBD)
