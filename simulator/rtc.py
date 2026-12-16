# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Deterministic hosted model of the admitted RTC clock subwindow.

The read-only uptime and writable epoch registers are independent, latched
64-bit millisecond clocks.  The default service advances only when its caller
requests it.  A live server may explicitly bind a monotonic nanosecond source;
elapsed host time then advances both current values without replacing guest
epoch writes or changing the independent register latches.  Calendar, alarm,
and control registers remain outside this service.

Guest writes to epoch bytes 0-6 only stage them; the byte-7 write commits all
eight at once and sets the wall-clock VALID bit, read at the one-byte
EPOCH_STAT register.  VALID starts clear unless the host seeds the epoch, and
the guest can never clear it.
"""

from __future__ import annotations

from collections.abc import Callable

from shared.cells import MASK64


RTC_UPTIME = 0xB00
RTC_UPTIME_SIZE = 8
RTC_UPTIME_LIMIT = RTC_UPTIME + RTC_UPTIME_SIZE
RTC_EPOCH = 0xB08
RTC_EPOCH_SIZE = 8
RTC_EPOCH_LIMIT = RTC_EPOCH + RTC_EPOCH_SIZE
RTC_EPOCH_COMMIT = RTC_EPOCH_LIMIT - 1
RTC_EPOCH_STAT = 0xB1D
RTC_EPOCH_VALID = 0x01

_INTEGER_WIDTHS = frozenset((1, 2, 4, 8))


class RTCAccessError(ValueError):
    """One direct access does not belong to the admitted RTC subwindow."""

    def __init__(
        self,
        message: str,
        *,
        offset: int,
        width: int,
        write: bool,
    ) -> None:
        self.offset = offset
        self.width = width
        self.write = write
        super().__init__(message)


class HostedRTCService:
    """Runtime-local deterministic uptime and epoch registers."""

    __slots__ = (
        "_epoch_latch",
        "_epoch_ms",
        "_epoch_stage",
        "_epoch_valid",
        "_uptime_latch",
        "_uptime_ms",
        "_monotonic_ns",
        "_last_monotonic_ns",
        "_remainder_ns",
    )

    def __init__(
        self,
        initial_epoch_ms: int | None = None,
        *,
        initial_uptime_ms: int = 0,
    ) -> None:
        # An explicit initial epoch is a host seed, so it sets the clock.
        self._epoch_valid = initial_epoch_ms is not None
        self._epoch_ms = self._require_u64(
            0 if initial_epoch_ms is None else initial_epoch_ms,
            label="initial epoch milliseconds",
        )
        self._epoch_stage = 0
        self._uptime_ms = self._require_u64(
            initial_uptime_ms,
            label="initial uptime milliseconds",
        )
        self._epoch_latch = 0
        self._uptime_latch = 0
        self._monotonic_ns: Callable[[], int] | None = None
        self._last_monotonic_ns = 0
        self._remainder_ns = 0

    def bind_monotonic_clock(self, clock_ns: Callable[[], int]) -> None:
        """Opt into elapsed host time while preserving both current clocks.

        The caller seeds the epoch before binding.  This source supplies only
        monotonic elapsed nanoseconds, never a replacement wall-clock epoch.
        Binding before boot also makes ordinary source-loading clock reads
        progress, without a dispatcher or timer interrupt dependency.
        """

        if not callable(clock_ns):
            raise TypeError("monotonic clock must be callable")
        self._sync_clock()
        now = self._require_monotonic_ns(clock_ns())
        self._monotonic_ns = clock_ns
        self._last_monotonic_ns = now

    @property
    def clock_mode(self) -> str:
        """Report the selected source without sampling or advancing it."""

        return "manual" if self._monotonic_ns is None else "host_monotonic"

    @staticmethod
    def _require_monotonic_ns(value: int) -> int:
        if isinstance(value, bool) or not isinstance(value, int):
            raise TypeError("monotonic nanoseconds must be an integer")
        if value < 0:
            raise ValueError("monotonic nanoseconds must be non-negative")
        return value

    def _sync_clock(self) -> None:
        source = self._monotonic_ns
        if source is None:
            return
        now = self._require_monotonic_ns(source())
        if now < self._last_monotonic_ns:
            raise ValueError("monotonic clock moved backwards")
        elapsed_ms, remainder_ns = divmod(
            now - self._last_monotonic_ns + self._remainder_ns,
            1_000_000,
        )
        self._last_monotonic_ns = now
        self._remainder_ns = remainder_ns
        self._uptime_ms = (self._uptime_ms + elapsed_ms) & MASK64
        self._epoch_ms = (self._epoch_ms + elapsed_ms) & MASK64

    @property
    def uptime_ms(self) -> int:
        """Return the current host-controlled uptime-millisecond value."""

        self._sync_clock()
        return self._uptime_ms

    @property
    def uptime_latch(self) -> int:
        """Return the uptime retained by the most recent low-byte read."""

        return self._uptime_latch

    @property
    def epoch_ms(self) -> int:
        """Return the current host-controlled epoch-millisecond value."""

        self._sync_clock()
        return self._epoch_ms

    @property
    def epoch_latch(self) -> int:
        """Return the value retained by the most recent low-byte read."""

        return self._epoch_latch

    @property
    def epoch_valid(self) -> bool:
        """Report whether a commit or host seed has set the wall clock."""

        return self._epoch_valid

    @property
    def epoch_stage(self) -> int:
        """Return epoch bytes 0-6 staged for the next byte-7 commit."""

        return self._epoch_stage

    def set_epoch_ms(self, value: int) -> None:
        """Seed the epoch from the host and mark the wall clock valid.

        The latch and any staged guest bytes are unchanged.
        """

        value = self._require_u64(
            value,
            label="epoch milliseconds",
        )
        self._sync_clock()
        self._epoch_ms = value
        self._epoch_valid = True

    def set_uptime_ms(self, value: int) -> None:
        """Replace deterministic uptime without changing either clock latch."""

        value = self._require_u64(
            value,
            label="uptime milliseconds",
        )
        self._sync_clock()
        self._uptime_ms = value

    def advance_ms(self, delta: int) -> None:
        """Advance the current epoch modulo the 64-bit register width."""

        if isinstance(delta, bool) or not isinstance(delta, int):
            raise TypeError("epoch advance must be a non-negative integer")
        if delta < 0:
            raise ValueError("epoch advance must be a non-negative integer")
        self._sync_clock()
        self._epoch_ms = (self._epoch_ms + delta) & MASK64

    def advance_uptime_ms(self, delta: int) -> None:
        """Advance uptime modulo uint64 without changing the epoch clock."""

        if isinstance(delta, bool) or not isinstance(delta, int):
            raise TypeError("uptime advance must be a non-negative integer")
        if delta < 0:
            raise ValueError("uptime advance must be a non-negative integer")
        self._sync_clock()
        self._uptime_ms = (self._uptime_ms + delta) & MASK64

    def preflight(self, offset: int, width: int, *, write: bool) -> None:
        """Admit supported-width spans wholly inside one clock register."""

        if isinstance(offset, bool) or not isinstance(offset, int):
            raise TypeError("RTC offset must be an integer")
        if isinstance(width, bool) or not isinstance(width, int):
            raise TypeError("RTC width must be an integer")
        if width not in _INTEGER_WIDTHS:
            self._reject(
                "RTC width must be 1, 2, 4, or 8 bytes",
                offset=offset,
                width=width,
                write=write,
            )
        limit = offset + width
        in_uptime = RTC_UPTIME <= offset and limit <= RTC_UPTIME_LIMIT
        in_epoch = RTC_EPOCH <= offset and limit <= RTC_EPOCH_LIMIT
        in_stat = offset == RTC_EPOCH_STAT and width == 1
        if not in_uptime and not in_epoch and not in_stat:
            self._reject(
                "access is outside one admitted RTC clock register",
                offset=offset,
                width=width,
                write=write,
            )
        if in_uptime and write:
            self._reject(
                "the RTC uptime register is read-only",
                offset=offset,
                width=width,
                write=True,
            )
        if in_stat and write:
            self._reject(
                "the RTC epoch status register is read-only",
                offset=offset,
                width=width,
                write=True,
            )

    def read8(self, offset: int) -> int:
        """Read one byte, latching its complete clock at the low byte."""

        self._require_byte_offset(offset, write=False)
        if offset == RTC_EPOCH_STAT:
            return RTC_EPOCH_VALID if self._epoch_valid else 0
        if offset in (RTC_UPTIME, RTC_EPOCH):
            self._sync_clock()
        if offset == RTC_UPTIME:
            self._uptime_latch = self._uptime_ms
        if offset < RTC_UPTIME_LIMIT:
            shift = (offset - RTC_UPTIME) * 8
            return (self._uptime_latch >> shift) & 0xFF
        if offset == RTC_EPOCH:
            self._epoch_latch = self._epoch_ms
        shift = (offset - RTC_EPOCH) * 8
        return (self._epoch_latch >> shift) & 0xFF

    def write8(self, offset: int, value: int) -> None:
        """Stage one epoch byte; the byte-7 write commits all eight."""

        self._require_byte_offset(offset, write=True)
        if offset < RTC_UPTIME_LIMIT:
            self._reject(
                "the RTC uptime register is read-only",
                offset=offset,
                width=1,
                write=True,
            )
        if offset == RTC_EPOCH_STAT:
            self._reject(
                "the RTC epoch status register is read-only",
                offset=offset,
                width=1,
                write=True,
            )
        if isinstance(value, bool) or not isinstance(value, int):
            raise TypeError("RTC byte value must be an integer")
        if not 0 <= value <= 0xFF:
            raise ValueError("RTC byte value must be in range 0..255")
        if offset < RTC_EPOCH_COMMIT:
            shift = (offset - RTC_EPOCH) * 8
            mask = 0xFF << shift
            self._epoch_stage = (self._epoch_stage & ~mask) | (value << shift)
            return
        self._sync_clock()
        self._epoch_ms = (value << 56) | self._epoch_stage
        self._epoch_valid = True

    def _require_byte_offset(self, offset: int, *, write: bool) -> None:
        if isinstance(offset, bool) or not isinstance(offset, int):
            raise TypeError("RTC offset must be an integer")
        if offset != RTC_EPOCH_STAT and not RTC_UPTIME <= offset < RTC_EPOCH_LIMIT:
            self._reject(
                "byte access is outside the admitted RTC clock subwindow",
                offset=offset,
                width=1,
                write=write,
            )

    @staticmethod
    def _require_u64(value: int, *, label: str) -> int:
        if isinstance(value, bool) or not isinstance(value, int):
            raise TypeError(f"{label} must be a uint64 integer")
        if not 0 <= value <= MASK64:
            raise ValueError(f"{label} must be a uint64 integer")
        return value

    @staticmethod
    def _reject(
        message: str,
        *,
        offset: int,
        width: int,
        write: bool,
    ) -> None:
        raise RTCAccessError(
            message,
            offset=offset,
            width=width,
            write=write,
        )


__all__ = [
    "RTC_EPOCH",
    "RTC_EPOCH_COMMIT",
    "RTC_EPOCH_LIMIT",
    "RTC_EPOCH_SIZE",
    "RTC_EPOCH_STAT",
    "RTC_EPOCH_VALID",
    "RTC_UPTIME",
    "RTC_UPTIME_LIMIT",
    "RTC_UPTIME_SIZE",
    "HostedRTCService",
    "RTCAccessError",
]
