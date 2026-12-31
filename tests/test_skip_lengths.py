# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""A taken SKIP passes the whole next instruction, its prefix included.

docs/isa-reference.md (SKIP Pseudo-Instruction): a modifier prefix and the
body it modifies are one instruction, and the modifier gives the body the
length it has when it runs, so EXT.IMM64 + LDI is eleven bytes, EXT.SKIP +
BR two, and EXT.ETALU removes RROT's control byte.  Each encoding below is
one complete instruction; a taken SKIP in front of it must advance PC by
exactly its length, and a SKIP not taken by none, on the Python model and
the native engine, full core and microcore.  The RTL's SKIP lookahead is
held to the same lengths by the R16-R31 program and tb_opcodes.v.
"""

from __future__ import annotations

import pytest

from emulator.accel_wrapper import Megapad64 as NativeMegapad64
from emulator.accel_wrapper import Megapad64Micro as NativeMegapad64Micro
from emulator.megapad64 import CSR_ICACHE_CTRL, Megapad64, Megapad64Micro


START = 0x100
SKIP_EQ = bytes((0xF6, 0x31))

# Complete unprefixed bodies, one of each length rule.
BODIES = {
    "nop": bytes((0x01,)),
    "call.l": bytes((0x0D, 0x05)),
    "inc": bytes((0x15,)),
    "br": bytes((0x30, 0x05)),
    "lbr": bytes((0x40, 0x00, 0x05)),
    "ldn": bytes((0x50, 0x12)),
    "ld.d": bytes((0x5F, 0x12, 0x01)),
    "ldi": bytes((0x60, 0x10, 0x05)),
    "lhi": bytes((0x61, 0x10, 0x34, 0x12)),
    "addi": bytes((0x62, 0x10, 0x05)),
    "lsli": bytes((0x68, 0x13)),
    "glo": bytes((0x6C, 0x10)),
    "add": bytes((0x70, 0x12)),
    "ldx": bytes((0x80,)),
    "out": bytes((0x91,)),
    "sep": bytes((0xA4,)),
    "sex": bytes((0xB4,)),
    "mul": bytes((0xC0, 0x12)),
    "rori": bytes((0xCE, 0x10, 0x05)),
    "csrr": bytes((0xD0, 0x00)),
    "talu": bytes((0xE0, 0x00)),
    "talu-broadcast": bytes((0xE4, 0x00, 0x03)),
    "tsys": bytes((0xE3, 0x01)),
    "rrot": bytes((0xE3, 0x07, 0x05)),
    "rrot-broadcast": bytes((0xE7, 0x07, 0x03, 0x05)),
    "tsys-immediate": bytes((0xEB, 0x07)),
    "string": bytes((0xF9, 0x00, 0x12)),
    "dict": bytes((0xFA, 0x00, 0x12)),
    "crc.init": bytes((0xFB, 0x00)),
    "crc.b": bytes((0xFB, 0x01, 0x12)),
    "fadd": bytes((0xFC, 0x00, 0x12)),
    "fma": bytes((0xFC, 0x07, 0x12, 0x03)),
}

# Bodies whose length a modifier changes, written whole.
MODIFIED = {
    "imm64 ldi": bytes((0xF0, 0x60, 0x10)) + bytes(range(1, 9)),
    "imm64 lhi": bytes((0xF0, 0x61, 0x10, 0x34, 0x12)),
    "imm64 addi": bytes((0xF0, 0x62, 0x10, 0x05)),
    "skip skip": bytes((0xF6, 0x31)),
    "etalu rrot": bytes((0xF8, 0xE3, 0x07)),
    "etalu rrot-broadcast": bytes((0xF8, 0xE7, 0x07, 0x03)),
    "etalu tsys": bytes((0xF8, 0xE3, 0x01)),
    "etalu tacc": bytes((0xF8, 0xE3, 0x04)),
    "double prefix": bytes((0xF1, 0xF2)),
    "prefix unassigned": bytes((0xF3, 0xFD)),
    "unassigned": bytes((0xFD,)),
    "illegal": bytes((0xFF,)),
}


def _encodings() -> dict[str, bytes]:
    encodings = dict(BODIES)
    for prefix in (0xF0, 0xF1, 0xF2, 0xF3, 0xF4, 0xF5, 0xF6, 0xF7, 0xF8):
        for name, body in BODIES.items():
            label = f"{prefix:02x} {name}"
            if prefix == 0xF0 and name in ("ldi", "lhi", "addi"):
                continue        # written whole in MODIFIED
            if prefix == 0xF6 and name == "br":
                continue        # EXT.SKIP + BR is a one-byte body
            if prefix == 0xF8 and name.startswith(("tsys", "rrot")):
                continue        # EXT.ETALU drops RROT's control byte
            encodings[label] = bytes((prefix,)) + body
    encodings.update(MODIFIED)
    return encodings


ENCODINGS = _encodings()

FACTORIES = {
    "python-full": lambda: Megapad64(mem_size=0x1000),
    "native-full": lambda: NativeMegapad64(mem_size=0x1000),
    "python-micro": lambda: Megapad64Micro(mem_size=0x1000, core_id=4,
                                           num_cores=16),
    "native-micro": lambda: NativeMegapad64Micro(mem_size=0x1000, core_id=4,
                                                 num_cores=16),
}


def _skip_over(cpu, encoding: bytes, taken: bool) -> int:
    code = SKIP_EQ + encoding + bytes(16)
    cpu.load_bytes(START, code)
    # A full core's I-cache keeps the previous encoding's line; enable and
    # invalidate it so the new bytes are fetched.  Microcores have none.
    cpu.csr_write(CSR_ICACHE_CTRL, 3)
    cpu.pc = START
    cpu.flags_unpack(0x01 if taken else 0x00)       # Z decides SKIP.EQ
    cpu.step()
    return cpu.pc - (START + len(SKIP_EQ))


@pytest.mark.parametrize("backend", sorted(FACTORIES))
def test_a_taken_skip_passes_the_whole_instruction(backend):
    cpu = FACTORIES[backend]()
    wrong = {}
    for name, encoding in ENCODINGS.items():
        advance = _skip_over(cpu, encoding, taken=True)
        if advance != len(encoding):
            wrong[name] = (advance, len(encoding))
    assert wrong == {}, wrong


@pytest.mark.parametrize("backend", sorted(FACTORIES))
def test_a_skip_not_taken_leaves_the_instruction_to_run(backend):
    cpu = FACTORIES[backend]()
    for name, encoding in ENCODINGS.items():
        assert _skip_over(cpu, encoding, taken=False) == 0, name


@pytest.mark.parametrize("backend", sorted(FACTORIES))
def test_imm64_changes_only_ldi(backend):
    """EXT.IMM64 before ADDI or LHI is consumed with no effect."""
    cpu = FACTORIES[backend]()
    for code, expected in (
        (bytes((0xF0, 0x62, 0x10, 0x05)), 0x1234 + 5),
        (bytes((0xF0, 0x61, 0x10, 0xCD, 0xAB)), 0xABCD_0000_0000_1234),
        (bytes((0xF0, 0x60, 0x10)) + (0x1122334455667788).to_bytes(8, "little"),
         0x1122334455667788),
    ):
        cpu.load_bytes(START, code + bytes(16))
        cpu.csr_write(CSR_ICACHE_CTRL, 3)
        cpu.pc = START
        cpu.regs[1] = 0x1234
        cpu.step()
        assert (cpu.pc, cpu.regs[1]) == (START + len(code), expected), code
