# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""A fetch fault retires none of the instruction, and no trap leaves a prefix.

docs/isa-reference.md (Trap Entry Sequence): a bus fault while fetching any
byte of an instruction, its modifier prefix, its body, or a byte a taken
SKIP reads to size what it skips, saves the address of the instruction's
first byte, so RTI retries the whole instruction; and trap entry clears the
modifier, so a handler's first instruction never runs under a prefix the
trapped instruction latched.  Faults that arise while an instruction
executes keep saving the address after it.  Each case runs on the Python
model and the native engine, full core and microcore; the RTL benches
(tb_cpu_micro.v, tb_cpu_smoke.v) retry the same shapes after a one-shot
fault.
"""

from __future__ import annotations

import pytest

from emulator.accel_wrapper import Megapad64 as NativeMegapad64
from emulator.accel_wrapper import Megapad64Micro as NativeMegapad64Micro
from emulator.megapad64 import (
    IVEC_BUS_FAULT,
    Megapad64,
    Megapad64Micro,
    TrapError,
)


MEM_SIZE = 0x1000
IVT = 0x700
HANDLER = 0x800
STACK = 0xF00
HANDLER_CODE = bytes((0x16, 0x02))          # INC R6; HALT

FACTORIES = {
    "python-full": lambda: Megapad64(mem_size=MEM_SIZE),
    "native-full": lambda: NativeMegapad64(mem_size=MEM_SIZE),
    "python-micro": lambda: Megapad64Micro(mem_size=MEM_SIZE, core_id=4,
                                           num_cores=16),
    "native-micro": lambda: NativeMegapad64Micro(mem_size=MEM_SIZE,
                                                 core_id=4, num_cores=16),
}

# (name, address, bytes, R2, expected vector, expected saved PC)
CASES = (
    # REX.N at memory's last byte: its body INC R20 lies beyond memory.
    ("prefixed body", MEM_SIZE - 1, bytes((0xF4,)), 0, IVEC_BUS_FAULT,
     MEM_SIZE - 1),
    # REX.S ADD R1, R17 whose register byte lies beyond memory.
    ("prefixed body's last byte", MEM_SIZE - 2, bytes((0xF1, 0x70)), 0,
     IVEC_BUS_FAULT, MEM_SIZE - 2),
    # LDI R1, imm8 whose immediate lies beyond memory.
    ("unprefixed last byte", MEM_SIZE - 2, bytes((0x60, 0x10)), 0,
     IVEC_BUS_FAULT, MEM_SIZE - 2),
    # A taken SKIP.EQ at memory's end: sizing its target reads beyond it.
    ("skip lookahead", MEM_SIZE - 2, bytes((0xF6, 0x31)), 0,
     IVEC_BUS_FAULT, MEM_SIZE - 2),
    # REX.N LDN R1, R2 from beyond memory faults while it executes: the
    # saved PC is the address after it, and the handler still runs
    # unprefixed.
    ("prefixed execution fault", 0x100, bytes((0xF4, 0x50, 0x12)), 0x2000,
     IVEC_BUS_FAULT, 0x103),
)


def _prepare(cpu, address: int, code: bytes, r2: int) -> None:
    for vector in range(16):
        cpu.load_bytes(IVT + 8 * vector, HANDLER.to_bytes(8, "little"))
    cpu.load_bytes(HANDLER, HANDLER_CODE)
    cpu.load_bytes(address, code)
    cpu.ivt_base = IVT
    cpu.regs[15] = STACK
    cpu.regs[1] = 7
    cpu.regs[2] = r2
    cpu.flags_unpack(0x01)                  # Z: the SKIP is taken
    cpu.pc = address


def _run_to_halt(cpu, limit: int = 8) -> None:
    """Step until HALT, entering each trap's handler.  The native wrapper
    enters a handler inside step(); the Python model raises the trap."""
    for _ in range(limit):
        if cpu.halted:
            return
        try:
            cpu.step()
        except TrapError as trap:
            cpu._trap(trap.ivec_id)
    raise AssertionError("program did not halt")


@pytest.mark.parametrize("backend", sorted(FACTORIES))
@pytest.mark.parametrize("case", CASES, ids=[case[0] for case in CASES])
def test_fault_saves_the_retry_point_and_clears_the_prefix(backend, case):
    _name, address, code, r2, vector, saved_pc = case
    cpu = FACTORIES[backend]()
    _prepare(cpu, address, code, r2)
    _run_to_halt(cpu)
    assert cpu.ivec_id == vector
    frame = STACK - 16                      # PC, then FLAGS above it
    assert cpu.mem_read64(frame) == saved_pc
    # The handler's first instruction, INC R6, ran once and without the
    # prefix.
    assert (cpu.regs[6], cpu.regs[22]) == (1, 0)
    assert cpu._ext_modifier == -1
    assert cpu.regs[1] == 7                 # nothing of the instruction ran
