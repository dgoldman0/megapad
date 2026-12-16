# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""SHA.DIN, SHA.DOUT and SHA.PAD as the ISA reference describes them.

docs/isa-reference.md (SHA-2 Sub-Operations): SHA.DIN feeds Rs[7:0] into
the block buffer at TSRC0 + R0, advances R0, copies it to Rd and compresses
when R0 reaches the block size; SHA.DOUT reads digest word H[R[Rs] & 7].
These cases hold the Python model and the native engine, full core and
microcore, to that model: sixty-four SHA.DIN of the padded one-block message
"abc" give SHA-256("abc") (FIPS 180-4) through SHA.DOUT, as tb_opcodes.v
and tb_cluster.v check on the RTL's two cores, and SHA.DIN's block test and
SHA.PAD's offset use the whole 64-bit R0 on both implementations.
"""

from __future__ import annotations

import pytest

from emulator.accel_wrapper import Megapad64 as NativeMegapad64
from emulator.accel_wrapper import Megapad64Micro as NativeMegapad64Micro
from asm import assemble
from emulator.megapad64 import CSR_SHA_MSGLEN, Megapad64, Megapad64Micro


MASK = (1 << 64) - 1
ABC_DIGEST = (0xBA7816BF, 0x8F01CFEA, 0x414140DE, 0x5DAE2223,
              0xB00361A3, 0x96177A9C, 0xB410FF61, 0xF20015AD)
SOURCE = 0x400
BUFFER = 0x500
RESULTS = 0x600

FACTORIES = {
    "python-full": lambda: Megapad64(mem_size=0x1000),
    "native-full": lambda: NativeMegapad64(mem_size=0x1000),
    "python-micro": lambda: Megapad64Micro(mem_size=0x1000, core_id=4,
                                           num_cores=16),
    "native-micro": lambda: NativeMegapad64Micro(mem_size=0x1000, core_id=4,
                                                 num_cores=16),
}

PROGRAM = f"""
    ldi r0, 0
    ldi64 r1, {BUFFER:#x}
    csrw 0x16, r1
    sha.init 0
    ldi64 r5, {SOURCE:#x}
feed:
    ld.b r19, r5
    sha.din r7, r19
    inc r5
    cmpi r7, 0
    brne feed
    ldi64 r12, {RESULTS:#x}
    ldi r9, 0
read:
    sha.dout r20, r9
    str r12, r20
    addi r12, 8
    inc r9
    cmpi r9, 8
    brne read
    csrr r2, 0x83
    halt
"""


def _padded_abc() -> bytes:
    block = bytearray(64)
    block[0:3] = b"abc"
    block[3] = 0x80
    block[63] = 24          # the message length in bits, big-endian
    return bytes(block)


def _run(cpu, limit: int = 5000) -> None:
    for _ in range(limit):
        if cpu.halted:
            return
        cpu.step()
    raise AssertionError("program did not halt")


@pytest.mark.parametrize("backend", sorted(FACTORIES))
def test_din_feeds_a_block_and_dout_reads_the_digest_by_value(backend):
    cpu = FACTORIES[backend]()
    cpu.load_bytes(0, assemble(PROGRAM))
    cpu.load_bytes(SOURCE, _padded_abc())
    cpu.pc = 0
    _run(cpu)
    assert (cpu.regs[7], cpu.regs[0]) == (0, 0)
    assert cpu.regs[2] == 512                       # SHA_MSGLEN, by CSRR
    assert cpu.csr_read(CSR_SHA_MSGLEN) == 512      # and through the host
    assert bytes(cpu.mem[BUFFER:BUFFER + 64]) == _padded_abc()
    words = tuple(cpu.mem_read64(RESULTS + 8 * index) for index in range(8))
    assert words == ABC_DIGEST
    assert cpu.regs[20] == ABC_DIGEST[7]


def _sha_state(cpu) -> tuple:
    return (tuple(cpu.regs[index] for index in range(21)),
            cpu.csr_read(CSR_SHA_MSGLEN),
            bytes(cpu.mem[0x700:0x900]),
            tuple(cpu.csr_read(0x19 + index) for index in range(4)))


@pytest.mark.parametrize("micro", (False, True), ids=("full", "micro"))
def test_din_completes_a_block_whatever_r0s_high_bits(micro):
    """R0 = 0xFFFF..FF: R0 + 1 reaches the block size without wrapping, so
    the byte, stored at TSRC0 + R0 = 0x800, completes the block at TSRC0."""
    states = []
    for factory in (Megapad64Micro, NativeMegapad64Micro) if micro else (
            Megapad64, NativeMegapad64):
        cpu = (factory(mem_size=0x1000, core_id=4, num_cores=16) if micro
               else factory(mem_size=0x1000))
        cpu.load_bytes(0x100, assemble(
            "sha.init 0\nsha.din r7, r6\nhalt"))
        cpu.pc = 0x100
        cpu.csr_write(0x16, 0x801)           # TSRC0
        cpu.regs[0] = MASK
        cpu.regs[6] = 0xA5
        cpu.regs[7] = 0x77
        _run(cpu)
        assert (cpu.regs[0], cpu.regs[7]) == (0, 0)
        assert cpu.mem[0x800] == 0xA5
        states.append(_sha_state(cpu))
    assert states[0] == states[1]


@pytest.mark.parametrize("micro", (False, True), ids=("full", "micro"))
def test_pad_places_its_marker_by_the_whole_offset(micro):
    """R0 = 0x8000_0003: the padding starts at byte 3 of the block."""
    states = []
    for factory in (Megapad64Micro, NativeMegapad64Micro) if micro else (
            Megapad64, NativeMegapad64):
        cpu = (factory(mem_size=0x1000, core_id=4, num_cores=16) if micro
               else factory(mem_size=0x1000))
        cpu.load_bytes(0x100, assemble("sha.init 0\nsha.pad\nhalt"))
        cpu.pc = 0x100
        cpu.csr_write(0x16, 0x800)           # TSRC0
        cpu.regs[0] = 0x8000_0003
        cpu.load_bytes(0x700, bytes([0xEE]) * 0x200)
        _run(cpu)
        assert cpu.mem[0x803] == 0x80
        assert cpu.mem[0x7FF] == 0xEE
        states.append(_sha_state(cpu))
    assert states[0] == states[1]
