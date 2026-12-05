"""Input ownership, sample clocks, overruns and checked writes on both machines."""
import pytest

from shared.audio_input import ADDRESS, EMPTY, INPUT_OFFSET, OK, SHORT
from simulator.memory import MMIO_BASE
from simulator.platform import create_address_space
from system import MegapadSystem


@pytest.fixture(params=["simulator", "emulator"])
def machine(request):
    if request.param == "simulator":
        m = create_address_space()
        return m.mmio.audio_input, m.write8, m.read8
    system = MegapadSystem(num_cores=1)
    return system.audio_input, system.cpu.mem_write8, system.cpu.mem_read8


def test_input_register_transaction(machine):
    device, write, read = machine
    base = MMIO_BASE + INPUT_OFFSET

    def put(at, value):
        for i, b in enumerate(value.to_bytes(8, "little")):
            write(base + at + i, b)

    def get(at):
        return int.from_bytes(bytes(read(base + at + i) for i in range(8)), "little")

    def take(addr, capacity):
        put(8, addr)
        put(16, capacity)
        write(base, 1)
        return read(base + 2)

    dest = 0x5000
    assert take(dest, 16) == EMPTY
    with pytest.raises(TypeError):
        device.attach(48000.5, 1, 2)
    clock = device.attach(48000, 2, 4)
    samples = bytearray(range(12))
    assert device.offer(clock, 0, samples, 100)
    samples[:] = bytes(12)
    assert not device.offer(clock, 3, bytes(8), 200)
    assert device.lost == 2 and read(base + 1) == 0x83
    assert take(dest, 11) == SHORT and get(24) == 3
    assert take(MMIO_BASE, 12) == ADDRESS
    assert take((1 << 64) - 2, 12) == ADDRESS
    assert take(dest, 12) == OK
    assert bytes(read(dest+i) for i in range(12)) == bytes(range(12))
    assert get(32) == 0 and get(40) == clock and get(48) == 2
    assert device.offer(clock, 7, bytes(4), 300)
    assert device.lost == 4
    device.detach(clock)
    assert not device.offer(clock, 8, bytes(4), 301)
    next_clock = device.attach(44100, 1, 4)
    with pytest.raises(TypeError):
        device.offer(next_clock, 0.5, bytes(2), 400)
    assert next_clock != clock and device.offer(next_clock, 0, bytes(2), 400)
    assert take(dest, 12) == OK and get(32) == 7 and get(40) == clock
    assert take(dest, 12) == OK and get(32) == 0 and get(40) == next_clock
    assert take(dest, 12) == EMPTY
    device.reset()
    assert read(base + 1) == 0x80 and not device.offer(next_clock, 1, bytes(2), 500)
