"""Bounded PCM input shared by the instruction machine and hosted runtime."""

from collections import deque
from dataclasses import dataclass
from operator import index
from threading import Condition

INPUT_OFFSET = 0xC40
INPUT_SIZE = 64
TAKE = 1
OK, EMPTY, SHORT, ADDRESS, COMMAND = range(5)
MAX64 = (1 << 64) - 1


@dataclass(frozen=True)
class CapturedBlock:
    pcm: bytes
    first: int
    frames: int
    clock: int
    rate: int
    channels: int
    ready_ns: int


class AudioInputModel:
    """One producer, one guest consumer. A new attachment starts a distinct clock."""

    def __init__(self):
        self._changed = Condition()
        self._queue = deque()
        self._write = None
        self._serial = 0
        self.reset()

    def bind_writer(self, write):
        """The backend must validate the complete ordinary-memory span before writing."""
        if self._write is not None:
            raise RuntimeError("audio input already bound")
        self._write = write

    def reset(self):
        with self._changed:
            self._queue.clear()
            self._active = False
            self._queued = self._next = self.lost = self.peak_frames = 0
            self._registers = bytearray(INPUT_SIZE)
            self._registers[2] = EMPTY
            self.last = None
            self._changed.notify_all()

    def attach(self, rate, channels, capacity_frames):
        rate, channels, capacity_frames = map(index, (rate, channels, capacity_frames))
        if not (0 < rate < 1 << 32 and 0 < channels < 1 << 16 and capacity_frames > 0):
            raise ValueError("invalid PCM format or queue capacity")
        with self._changed:
            if self._active:
                raise RuntimeError("an audio input producer is already attached")
            if self._queued > capacity_frames:
                raise ValueError("new queue bound is smaller than undrained input")
            if self._serial == MAX64:
                raise OverflowError("audio clock identifiers exhausted")
            self._serial += 1
            self._rate, self._channels, self._capacity = rate, channels, capacity_frames
            self._active = True
            self._next = 0
            return self._serial

    def detach(self, clock):
        with self._changed:
            if clock == self._serial:
                self._active = False
                self._changed.notify_all()

    def offer(self, clock, first, pcm, ready_ns):
        """Accept or drop a whole interleaved S16LE block. first is relative to attachment."""
        if not isinstance(pcm, (bytes, bytearray, memoryview)):
            raise TypeError("PCM must be bytes-like")
        first, ready_ns = index(first), index(ready_ns)
        data = bytes(pcm)
        with self._changed:
            if not self._active or clock != self._serial:
                return False
            frames, tail = divmod(len(data), self._channels * 2)
            if (not frames or tail or first < self._next or first + frames > MAX64
                    or ready_ns < 0):
                raise ValueError("invalid sample interval")
            self.lost += first - self._next
            self._next = first + frames
            if self._queued + frames > self._capacity:
                self.lost += frames
                return False
            self._queue.append(CapturedBlock(data, first, frames, clock, self._rate,
                                             self._channels, ready_ns))
            self._queued += frames
            self.peak_frames = max(self.peak_frames, self._queued)
            self._changed.notify()
            return True

    def wait(self, timeout=None):
        """Wait on host wall time for readable input or source closure."""
        with self._changed:
            self._changed.wait_for(lambda: self._queue or not self._active, timeout)
            return bool(self._queue)

    def read8(self, offset):
        if offset == 1:
            with self._changed:
                return 0x80 | int(self._active) | (2 if self._queue else 0)
        return self._registers[offset]

    def write8(self, offset, value):
        if 8 <= offset < 24:
            self._registers[offset] = value & 255
        elif offset == 0:
            with self._changed:
                self._registers[2] = self._take() if value == TAKE else COMMAND

    def _take(self):
        r = self._registers
        r[48:56] = (self.lost & MAX64).to_bytes(8, "little")
        if not self._queue:
            return EMPTY
        block = self._queue[0]
        r[24:32] = block.frames.to_bytes(8, "little")
        r[32:40] = block.first.to_bytes(8, "little")
        r[40:48] = block.clock.to_bytes(8, "little")
        r[56:60] = block.rate.to_bytes(4, "little")
        r[60:62] = block.channels.to_bytes(2, "little")
        r[62] = 1
        if len(block.pcm) > int.from_bytes(r[16:24], "little"):
            return SHORT
        destination = int.from_bytes(r[8:16], "little")
        if self._write is None or destination + len(block.pcm) > 1 << 64:
            return ADDRESS
        try:
            self._write(destination, block.pcm)
        except (ValueError, IndexError, OverflowError):
            return ADDRESS
        self.last = self._queue.popleft()
        self._queued -= block.frames
        return OK
