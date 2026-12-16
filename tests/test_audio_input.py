# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""The PCM input on both machines: its register window, sample clocks, loss,
checked writes into guest memory, and the shapes of access the window takes."""
import pytest

from asm import assemble
from emulator.megapad64 import IVEC_BUS_FAULT, TrapError
from simulator.memory import MMIO_BASE, MMIOAccessError
from simulator.platform import create_address_space
from emulator.system import MMIO_START, MegapadSystem


@pytest.fixture(params=["simulator", "emulator"])
def machine(request):
    if request.param == "simulator":
        m = create_address_space()
        return m.mmio.audio_input, m.write8, m.read8
    system = MegapadSystem(num_cores=1)
    return system.audio_input, system.cpu.mem_write8, system.cpu.mem_read8


def test_input_register_transaction(machine):
    device, write, read = machine
    base = MMIO_BASE + device.OFFSET

    def put(at, value):
        for i, b in enumerate(value.to_bytes(8, "little")):
            write(base + at + i, b)

    def get(at):
        return int.from_bytes(bytes(read(base + at + i) for i in range(8)), "little")

    def take(addr, capacity):
        put(8, addr)
        put(16, capacity)
        write(base, device.TAKE)
        return read(base + 2)

    dest = 0x5000
    assert read(base + 1) == 0x80 and take(dest, 16) == device.EMPTY
    with pytest.raises(TypeError):
        device.attach(48000.5, 1, 2)
    with pytest.raises(ValueError):
        device.attach(0, 1, 2)
    clock = device.attach(48000, 2, 4)
    with pytest.raises(RuntimeError):
        device.attach(48000, 2, 4)
    samples = bytearray(range(12))
    assert device.offer(clock, 0, samples, 100)
    samples[:] = bytes(12)
    with pytest.raises(ValueError):
        device.offer(clock, 3, bytes(6), 150)
    with pytest.raises(TypeError):
        device.offer(clock, 3, "text", 150)
    assert not device.offer(clock, 3, bytes(8), 200)
    assert device.lost == 2 and read(base + 1) == 0x83
    assert take(dest, 11) == device.SHORT and get(24) == 3
    assert take(MMIO_BASE, 12) == device.ADDRESS
    assert take((1 << 64) - 2, 12) == device.ADDRESS
    assert device.queued_frames == 3 and device.last is None
    write(base, 2)
    assert read(base + 2) == device.COMMAND
    assert take(dest, 12) == device.OK
    assert bytes(read(dest + i) for i in range(12)) == bytes(range(12))
    assert get(32) == 0 and get(40) == clock and get(48) == 2
    assert read(base + 56) | read(base + 57) << 8 == 48000 % 65536
    assert (read(base + 60), read(base + 62)) == (2, 1)
    last = device.last
    assert (last.pcm, last.first, last.frames, last.clock, last.rate, last.channels,
            last.ready_ns, last.sent_ns, last.received_ns) == (
        bytes(range(12)), 0, 3, clock, 48000, 2, 100, 0, 0)
    assert device.offer(clock, 7, bytes(4), 300)
    assert device.lost == 4 and device.peak_frames == 3
    device.detach(clock)
    assert not device.attached and read(base + 1) == 0x82
    assert not device.offer(clock, 8, bytes(4), 301)
    next_clock = device.attach(44100, 1, 4)
    with pytest.raises(TypeError):
        device.offer(next_clock, 0.5, bytes(2), 400)
    assert next_clock != clock and device.offer(next_clock, 0, bytes(2), 400)
    assert take(dest, 12) == device.OK and get(32) == 7 and get(40) == clock
    assert take(dest, 12) == device.OK and get(32) == 0 and get(40) == next_clock
    assert take(dest, 12) == device.EMPTY
    device.reset()
    assert read(base + 1) == 0x80 and not device.offer(next_clock, 1, bytes(2), 500)
    assert device.lost == 0 and device.last is None and device.attach(8000, 1, 1) > next_clock


def test_waiting_ends_with_a_block_or_the_producer():
    device = create_address_space().mmio.audio_input
    assert not device.wait(0)
    clock = device.attach(8000, 1, 2)
    assert not device.wait(0.01)
    assert device.offer(clock, 0, bytes(2), 1) and device.wait(None)
    device.reset()
    assert not device.wait(None)


@pytest.mark.parametrize("width, offset", [(2, 1), (4, 2), (8, 4), (8, 60)])
def test_the_simulator_refuses_a_misaligned_or_crossing_access(width, offset):
    m = create_address_space()
    address = MMIO_BASE + m.mmio.audio_input.OFFSET + offset
    read = {2: m.read16, 4: m.read32, 8: m.read64}[width]
    with pytest.raises(MMIOAccessError):
        read(address)


# ---------------------------------------------------------------------------
#  Guest code on the emulator's native cores
# ---------------------------------------------------------------------------

PROGRAM = 0x200
DEST = 0x8000


def _start(source):
    system = MegapadSystem(ram_size=1 << 16, num_cores=1, hbw_size=0, ext_mem_size=0,
                           vram_size=0)
    system.load_binary(0, assemble("spin:\n    br spin\n"))
    system.boot(entry=0)
    system.load_binary(PROGRAM, assemble(source))
    cpu = system.cpu
    cpu.pc = PROGRAM
    cpu.halted = False
    return system, cpu


def test_guest_code_takes_a_block_through_the_native_window():
    window = MMIO_START + 0xC40
    system, cpu = _start(f"""
        ldi64 r9, {window + 8}
        ldi64 r1, {DEST}
        str r9, r1
        ldi64 r9, {window + 16}
        ldi64 r1, 64
        str r9, r1
        ldi64 r9, {window}
        ldi64 r1, 1
        st.b r9, r1
        ldi64 r9, {window + 2}
        ld.b r4, r9
        ldi64 r9, {window + 24}
        ldn r5, r9
        ldi64 r9, {window + 32}
        ldn r6, r9
        ldi64 r9, {window + 56}
        ld.w r7, r9
        ldi64 r9, {window + 60}
        ld.h r8, r9
        ldi64 r9, {window + 1}
        ld.b r10, r9
        halt
    """)
    device = system.audio_input
    clock = device.attach(48000, 1, 64)
    assert device.offer(clock, 5, bytes(range(1, 9)), 77)
    for _ in range(400):
        if cpu.halted:
            break
        system.run_batch(64)
    assert cpu.halted
    assert (cpu.regs[4], cpu.regs[5], cpu.regs[6], cpu.regs[7], cpu.regs[8], cpu.regs[10]) == (
        device.OK, 4, 5, 48000, 1, 0x81)
    assert bytes(system.cpu.mem_read8(DEST + i) for i in range(8)) == bytes(range(1, 9))
    assert device.lost == 5 and device.last.first == 5
    assert device.offer(clock, 9, bytes(2), 78)
    system.boot(entry=0)
    assert not device.attached and device.queued_frames == 0


@pytest.mark.parametrize("load, offset", [("ld.h", 1), ("ld.w", 2), ("ldn", 4), ("ldn", 60)])
def test_guest_code_takes_a_bus_fault_on_a_misaligned_access(load, offset):
    address = MMIO_START + 0xC40 + offset
    system, cpu = _start(f"""
        ldi64 r9, {address}
        {load} r4, r9
        halt
    """)
    cpu.step()
    with pytest.raises(TrapError) as fault:
        cpu.step()
    assert fault.value.ivec_id == IVEC_BUS_FAULT
    assert cpu.trap_addr == address
