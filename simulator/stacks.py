# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Ordered MegaForth data and return stacks.

The hosted runtime keeps return continuations, user ``>R`` values, and loop
parameters on one stack.  Keeping that ordering explicit is important: a
continuation is not a marker that words such as ``I`` may silently search
past.
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Iterable, TypeAlias

from shared.cells import CELL_BYTES, MASK64, u64
from simulator.memory import SparseAddressSpace


# 16 cells (128 bytes) below every hardware stack floor for the BIOS fault
# path (matches STACK-RESERVE in bios.asm and kdos.f).
STACK_RESERVE_CELLS = 16
STACK_RESERVE = STACK_RESERVE_CELLS * CELL_BYTES


class StackError(RuntimeError):
    """Base class for simulator stack failures."""


class StackUnderflow(StackError):
    """An operation required more stack entries than were present."""

    def __init__(
        self,
        stack: str,
        operation: str,
        *,
        required: int,
        available: int,
        address: int = 0,
    ) -> None:
        self.stack = stack
        self.operation = operation
        self.required = required
        self.available = available
        self.address = u64(address)
        noun = "entry" if required == 1 else "entries"
        super().__init__(
            f"{stack} stack underflow during {operation}: "
            f"requires {required} {noun}, has {available}"
        )


class StackOverflow(StackError):
    """A downward-growing backed stack has no free cell remaining."""

    def __init__(
        self,
        stack: str,
        *,
        floor: int,
        address: int | None = None,
    ) -> None:
        self.stack = stack
        self.floor = floor
        self.address = u64(floor - CELL_BYTES if address is None else address)
        super().__init__(
            f"{stack} stack overflow: no cell remains above "
            f"0x{floor:016x}"
        )


class StackPointerError(StackError):
    """A guest stack-pointer restore names an invalid stack boundary."""

    def __init__(
        self,
        stack: str,
        pointer: object,
        *,
        floor: int,
        empty_pointer: int,
        reason: str,
    ) -> None:
        self.stack = stack
        self.pointer = pointer
        self.floor = floor
        self.empty_pointer = empty_pointer
        self.reason = reason
        super().__init__(
            f"invalid {stack} stack pointer {pointer!r}: {reason}; expected an "
            f"8-byte boundary in [0x{floor:016x}, "
            f"0x{empty_pointer:016x}]"
        )


class ReturnStackShapeError(StackError):
    """The ordered return stack does not have the required entry kinds."""

    def __init__(self, operation: str, expected: str, actual: str) -> None:
        self.operation = operation
        self.expected = expected
        self.actual = actual
        super().__init__(
            f"return stack shape error during {operation}: "
            f"expected {expected}, found {actual}"
        )


@dataclass(frozen=True, slots=True)
class FaultAbort:
    """What the runtime does when a guest fault callback returns.

    It writes ``report`` to the UART, as BIOS does, and aborts with
    ``message``.
    """

    report: bytes
    message: str


@dataclass(frozen=True, slots=True)
class Continuation:
    """Internal colon-definition continuation stored on the return stack.

    A ``fault_abort`` continuation sits beneath a guest fault callback; a
    callback that returns into it aborts instead of resuming.
    """

    xt: int
    ip: int
    root: bool = False
    dispatch_id: int = 0
    fault_abort: FaultAbort | None = None

    def __post_init__(self) -> None:
        object.__setattr__(self, "xt", u64(self.xt))
        object.__setattr__(self, "ip", u64(self.ip))
        object.__setattr__(self, "dispatch_id", u64(self.dispatch_id))
        if self.dispatch_id and not self.root:
            raise ValueError("only a root continuation may name a dispatch")
        if self.root and self.fault_abort is not None:
            raise ValueError("a continuation cannot be both root and fault-abort")


@dataclass(frozen=True, slots=True, eq=False)
class MachineReturn:
    """A machine routine's CALL.L return address at a callback site.

    The slot holds the real return address, as it would on the chip. ``entry``
    is the parked machine entry that resumes when Forth returns into it.
    """

    entry: object
    raw: int


ReturnEntry: TypeAlias = int | Continuation | MachineReturn
_CONTROL_ENTRIES = (Continuation, MachineReturn)


def _backing_bounds(
    memory: SparseAddressSpace | None,
    floor: int | None,
    empty_pointer: int | None,
    *,
    stack: str,
    backing_floor: int | None = None,
) -> tuple[int, int, int] | None:
    """Validate one optional caller-owned, downward-growing stack span."""

    if memory is None:
        if floor is not None or empty_pointer is not None or backing_floor is not None:
            raise ValueError(
                f"unbacked {stack} stack cannot specify guest pointer bounds"
            )
        return None
    if not isinstance(memory, SparseAddressSpace):
        raise TypeError("stack memory must be a SparseAddressSpace or None")
    if floor is None or empty_pointer is None:
        raise ValueError(
            f"backed {stack} stack requires floor and empty_pointer"
        )
    effective_backing = floor if backing_floor is None else backing_floor
    if (
        not isinstance(floor, int)
        or not isinstance(empty_pointer, int)
        or not isinstance(effective_backing, int)
    ):
        raise TypeError("stack pointer bounds must be integers")
    if (
        not 0 <= effective_backing <= MASK64
        or not 0 <= floor <= MASK64
        or not 0 <= empty_pointer <= MASK64
    ):
        raise ValueError("stack pointer bounds must be uint64 addresses")
    if effective_backing > floor:
        raise ValueError("stack backing floor must not exceed floor")
    if floor >= empty_pointer:
        raise ValueError("stack floor must be below its empty pointer")
    if (
        effective_backing % CELL_BYTES
        or floor % CELL_BYTES
        or empty_pointer % CELL_BYTES
    ):
        raise ValueError("stack pointer bounds must be 8-byte aligned")
    containing_region = next(
        (
            region
            for region in memory.regions
            if region.base <= effective_backing and empty_pointer <= region.limit
        ),
        None,
    )
    if containing_region is None:
        raise ValueError("complete stack bounds must lie in one memory region")
    return effective_backing, floor, empty_pointer


class DataStack:
    """A LIFO stack of unsigned 64-bit guest cells."""

    def __init__(
        self,
        cells: Iterable[int] = (),
        *,
        memory: SparseAddressSpace | None = None,
        floor: int | None = None,
        empty_pointer: int | None = None,
        backing_floor: int | None = None,
    ) -> None:
        bounds = _backing_bounds(
            memory,
            floor,
            empty_pointer,
            stack="data",
            backing_floor=backing_floor,
        )
        initial_cells = tuple(u64(cell) for cell in cells)
        self._memory = memory
        self._memory_view = None
        self._cells: list[int] | None
        self._backing_floor: int | None
        self._raw_floor: int | None
        self._floor: int | None
        self._empty_pointer: int | None
        self._pointer: int | None
        self._min_pointer: int | None
        self._peak_depth = 0
        self._reserve_active = False
        if bounds is None:
            self._cells = list(initial_cells)
            self._backing_floor = None
            self._raw_floor = None
            self._floor = None
            self._empty_pointer = None
            self._pointer = None
            self._min_pointer = None
            self._peak_depth = len(initial_cells)
            return

        self._cells = None
        self._backing_floor, self._floor, self._empty_pointer = bounds
        self._raw_floor = self._floor
        assert memory is not None
        self._memory_view = memory._qualify_ordinary_span(
            self._backing_floor,
            self._empty_pointer - self._backing_floor,
        )
        self._pointer = self._empty_pointer
        self._min_pointer = self._empty_pointer
        if len(initial_cells) > self.capacity:
            raise StackOverflow(
                "data",
                floor=self._floor,
                address=u64(self._floor - CELL_BYTES),
            )
        for cell in initial_cells:
            self.push(cell)

    @property
    def backed(self) -> bool:
        """Whether cells occupy the caller's shared guest address space."""

        return self._memory is not None

    @property
    def pointer(self) -> int:
        """Return the guest address of TOS, or the empty-stack boundary."""

        self._require_backing("read its pointer")
        assert self._pointer is not None
        return self._pointer

    @property
    def floor(self) -> int:
        """Return the lowest valid pointer in this caller-owned stack span."""

        self._require_backing("read its floor")
        assert self._floor is not None
        return self._floor

    @property
    def reported_floor(self) -> int:
        """Return the raw unaligned floor value as hardware CSR DS_FLOOR holds."""

        self._require_backing("read its floor")
        assert self._raw_floor is not None
        return self._raw_floor

    @property
    def backing_floor(self) -> int:
        """Return the start of the qualified backing span (including reserve)."""

        self._require_backing("read its backing floor")
        assert self._backing_floor is not None
        return self._backing_floor

    @property
    def min_pointer(self) -> int:
        """Return the lowest pointer reached by this backed stack."""

        self._require_backing("read its minimum pointer")
        assert self._min_pointer is not None
        return self._min_pointer

    @property
    def peak_depth(self) -> int:
        """Return the peak cell depth reached by this stack."""

        if self._memory is None:
            return self._peak_depth
        assert self._empty_pointer is not None
        assert self._min_pointer is not None
        return (self._empty_pointer - self._min_pointer) // CELL_BYTES

    def reset_peak_depth(self) -> None:
        """Reset peak tracking to the current stack frontier."""

        if self._memory is None:
            assert self._cells is not None
            self._peak_depth = len(self._cells)
        else:
            self._min_pointer = self._pointer

    def note_min_pointer(self, pointer: int) -> None:
        """Record a lowest pointer observed natively."""

        if self._min_pointer is not None and pointer < self._min_pointer:
            self._min_pointer = pointer

    def set_floor(self, floor: int) -> None:
        """Move the active floor within the qualified backing span."""

        self._require_backing("change its floor")
        assert self._backing_floor is not None
        assert self._empty_pointer is not None
        raw = u64(floor)
        self._raw_floor = raw
        aligned = (raw + CELL_BYTES - 1) & ~(CELL_BYTES - 1)
        if aligned < self._backing_floor:
            aligned = self._backing_floor
        elif aligned > self._empty_pointer:
            aligned = self._empty_pointer
        self._floor = aligned

    def set_reserve_active(self, active: bool) -> None:
        """Enable or disable the 16-cell fault-handler reserve below floor."""

        self._reserve_active = bool(active)

    def in_bounds(self) -> bool:
        """Whether a backed stack's pointer lies inside [floor, empty_pointer]."""

        if self._memory is None:
            return True
        assert self._pointer is not None
        assert self._floor is not None
        assert self._empty_pointer is not None
        return self._floor <= self._pointer <= self._empty_pointer

    def _active_floor(self) -> int:
        assert self._floor is not None
        if not self._reserve_active:
            return self._floor
        assert self._backing_floor is not None
        return max(self._backing_floor, self._floor - STACK_RESERVE)

    @property
    def empty_pointer(self) -> int:
        """Return the pointer value representing an empty backed stack."""

        self._require_backing("read its empty pointer")
        assert self._empty_pointer is not None
        return self._empty_pointer

    @property
    def capacity(self) -> int:
        """Return the bounded cell capacity of a backed stack."""

        self._require_backing("read its capacity")
        assert self._floor is not None
        assert self._empty_pointer is not None
        return (self._empty_pointer - self._floor) // CELL_BYTES

    def push(self, cell: int) -> None:
        value = u64(cell)
        if self._memory is None:
            assert self._cells is not None
            self._cells.append(value)
            if len(self._cells) > self._peak_depth:
                self._peak_depth = len(self._cells)
            return
        target = self._push_address()
        assert self._memory_view is not None
        self._memory_view.write64(target, value)
        self._pointer = target
        if self._min_pointer is not None and target < self._min_pointer:
            self._min_pointer = target

    def push_pair(self, first: int, second: int) -> None:
        """Push ``first`` deeper and ``second`` on top, atomically checked."""

        first_value = u64(first)
        second_value = u64(second)
        self.require_push_capacity(2)
        self.push(first_value)
        self.push(second_value)

    def pop(self) -> int:
        self._require(1, "pop")
        if self._memory is None:
            assert self._cells is not None
            return self._cells.pop()
        assert self._pointer is not None
        assert self._memory_view is not None
        value = self._memory_view.read64(self._pointer)
        self._pointer += CELL_BYTES
        return value

    def pop_pair(self, operation: str = "pop pair") -> tuple[int, int]:
        """Pop and return one ``( first second )`` pair without reordering."""

        self._require(2, operation)
        second = self.peek()
        first = self.peek(1)
        self._discard_entries(2)
        return first, second

    def peek(self, offset: int = 0) -> int:
        """Return the cell *offset* entries below the top without removing it."""

        if offset < 0:
            raise ValueError("data stack peek offset must be nonnegative")
        self._require(offset + 1, "peek")
        if self._memory is None:
            assert self._cells is not None
            return self._cells[-1 - offset]
        assert self._pointer is not None
        assert self._memory_view is not None
        return self._memory_view.read64(self._pointer + offset * CELL_BYTES)

    def replace_top(self, cell: int) -> None:
        """Replace TOS in place without changing the stack frontier."""

        self._require(1, "replace TOS")
        value = u64(cell)
        if self._memory is None:
            assert self._cells is not None
            self._cells[-1] = value
            return
        assert self._pointer is not None
        assert self._memory_view is not None
        self._memory_view.write64(self._pointer, value)

    def depth(self) -> int:
        if self._memory is None:
            assert self._cells is not None
            return len(self._cells)
        assert self._pointer is not None
        assert self._empty_pointer is not None
        return (self._empty_pointer - self._pointer) // CELL_BYTES

    def clear(self) -> None:
        """Discard every guest cell in the active task's data stack."""

        if self._memory is None:
            assert self._cells is not None
            self._cells.clear()
        else:
            # Machine stack pops never erase RAM.  Clearing moves only the
            # active frontier so SP! may still expose retained bytes later.
            self._pointer = self._empty_pointer

    def snapshot(self) -> tuple[int, ...]:
        """Return an immutable bottom-to-top view of the stack."""

        if self._memory is None:
            assert self._cells is not None
            return tuple(self._cells)
        if type(self) is DataStack and type(self._memory) is SparseAddressSpace:
            assert self._memory_view is not None
            assert self._pointer is not None
            # All active cells are inside the constructor-qualified backing.
            # Decode pages in bulk, retaining the exact full snapshot used by
            # suspension mutation checks. Custom stacks keep their peek path.
            return self._memory_view.read_cells(self._pointer, self.depth())[::-1]
        return tuple(
            self.peek(offset)
            for offset in range(self.depth() - 1, -1, -1)
        )

    def set_pointer(self, pointer: int) -> None:
        """Set a backed data-stack frontier without changing retained bytes."""

        self._validate_pointer(pointer)
        self._pointer = pointer
        if self._min_pointer is not None and pointer < self._min_pointer:
            self._min_pointer = pointer

    def restore_from_top(self) -> None:
        """Implement BIOS ``SP!``: load DSP from TOS without a normal pop."""

        self._require_backing("restore its pointer from TOS")
        self._require(1, "SP!")
        assert self._pointer is not None
        assert self._memory_view is not None
        target = self._memory_view.read64(self._pointer)
        self._validate_pointer(target)
        self._pointer = target
        if self._min_pointer is not None and target < self._min_pointer:
            self._min_pointer = target

    def require_push_capacity(self, count: int) -> None:
        """Fail before mutation unless *count* more cells fit this stack."""

        if not isinstance(count, int) or count < 0:
            raise TypeError("data stack push count must be a nonnegative integer")
        if self._memory is None:
            return
        assert self._pointer is not None
        assert self._floor is not None
        limit = self._active_floor()
        if self._pointer - count * CELL_BYTES < limit:
            fault_addr = u64(min(self._pointer - CELL_BYTES, limit - CELL_BYTES))
            raise StackOverflow("data", floor=self._floor, address=fault_addr)

    def _require(self, required: int, operation: str) -> None:
        available = self.depth()
        if available < required:
            addr = (
                u64(self._empty_pointer + CELL_BYTES)
                if self._empty_pointer is not None
                else 0
            )
            raise StackUnderflow(
                "data",
                operation,
                required=required,
                available=available,
                address=addr,
            )

    def _push_address(self) -> int:
        assert self._pointer is not None
        assert self._floor is not None
        limit = self._active_floor()
        target = self._pointer - CELL_BYTES
        if target < limit:
            raise StackOverflow("data", floor=self._floor, address=u64(target))
        return target

    def _discard_entries(self, count: int) -> None:
        if self._memory is None:
            assert self._cells is not None
            del self._cells[-count:]
        else:
            assert self._pointer is not None
            self._pointer += count * CELL_BYTES

    def _validate_pointer(self, pointer: object) -> None:
        self._require_backing("set its pointer")
        assert self._floor is not None
        assert self._empty_pointer is not None
        limit = self._active_floor()
        reason: str | None = None
        if not isinstance(pointer, int):
            reason = "pointer is not an integer"
        elif not limit <= pointer <= self._empty_pointer:
            reason = "pointer is outside the caller-owned stack span"
        elif pointer % CELL_BYTES:
            reason = "pointer is not 8-byte aligned"
        if reason is not None:
            raise StackPointerError(
                "data",
                pointer,
                floor=self._floor,
                empty_pointer=self._empty_pointer,
                reason=reason,
            )

    def _require_backing(self, operation: str) -> None:
        if self._memory is None:
            raise RuntimeError(f"unbacked data stack cannot {operation}")


class ReturnStack:
    """The single ordered stack for user cells, loops, and continuations."""

    def __init__(
        self,
        *,
        memory: SparseAddressSpace | None = None,
        floor: int | None = None,
        empty_pointer: int | None = None,
        backing_floor: int | None = None,
    ) -> None:
        bounds = _backing_bounds(
            memory,
            floor,
            empty_pointer,
            stack="return",
            backing_floor=backing_floor,
        )
        self._memory = memory
        self._memory_view = None
        self._entries: list[ReturnEntry] | None
        self._continuations: dict[int, tuple[Continuation, int]]
        self._pointer_capture_generation = 0
        self._continuation_cookie = 0
        self._backing_floor: int | None
        self._raw_floor: int | None
        self._floor: int | None
        self._empty_pointer: int | None
        self._pointer: int | None
        self._min_pointer: int | None
        self._peak_depth = 0
        self._reserve_active = False
        if bounds is None:
            self._entries = []
            self._continuations = {}
            self._backing_floor = None
            self._raw_floor = None
            self._floor = None
            self._empty_pointer = None
            self._pointer = None
            self._min_pointer = None
        else:
            self._entries = None
            self._continuations = {}
            self._backing_floor, self._floor, self._empty_pointer = bounds
            self._raw_floor = self._floor
            assert memory is not None
            self._memory_view = memory._qualify_ordinary_span(
                self._backing_floor,
                self._empty_pointer - self._backing_floor,
            )
            self._pointer = self._empty_pointer
            self._min_pointer = self._empty_pointer

    @property
    def backed(self) -> bool:
        """Whether entries occupy the caller's shared guest address space."""

        return self._memory is not None

    @property
    def pointer(self) -> int:
        """Return the guest address of the active top return-stack slot."""

        self._require_backing("read its pointer")
        assert self._pointer is not None
        return self._pointer

    @property
    def floor(self) -> int:
        """Return the lowest valid pointer in this caller-owned stack span."""

        self._require_backing("read its floor")
        assert self._floor is not None
        return self._floor

    @property
    def reported_floor(self) -> int:
        """Return the raw unaligned floor value as hardware CSR RS_FLOOR holds."""

        self._require_backing("read its floor")
        assert self._raw_floor is not None
        return self._raw_floor

    @property
    def backing_floor(self) -> int:
        """Return the start of the qualified backing span (including reserve)."""

        self._require_backing("read its backing floor")
        assert self._backing_floor is not None
        return self._backing_floor

    @property
    def min_pointer(self) -> int:
        """Return the lowest pointer reached by this backed stack."""

        self._require_backing("read its minimum pointer")
        assert self._min_pointer is not None
        return self._min_pointer

    @property
    def peak_depth(self) -> int:
        """Return the peak cell depth reached by this stack."""

        if self._memory is None:
            return self._peak_depth
        assert self._empty_pointer is not None
        assert self._min_pointer is not None
        return (self._empty_pointer - self._min_pointer) // CELL_BYTES

    def reset_peak_depth(self) -> None:
        """Reset peak tracking to the current stack frontier."""

        if self._memory is None:
            assert self._entries is not None
            self._peak_depth = len(self._entries)
        else:
            self._min_pointer = self._pointer

    def note_min_pointer(self, pointer: int) -> None:
        """Record a lowest pointer observed natively."""

        if self._min_pointer is not None and pointer < self._min_pointer:
            self._min_pointer = pointer

    def set_floor(self, floor: int) -> None:
        """Move the active floor within the qualified backing span."""

        self._require_backing("change its floor")
        assert self._backing_floor is not None
        assert self._empty_pointer is not None
        raw = u64(floor)
        self._raw_floor = raw
        aligned = (raw + CELL_BYTES - 1) & ~(CELL_BYTES - 1)
        if aligned < self._backing_floor:
            aligned = self._backing_floor
        elif aligned > self._empty_pointer:
            aligned = self._empty_pointer
        self._floor = aligned

    def set_reserve_active(self, active: bool) -> None:
        """Enable or disable the 16-cell fault-handler reserve below floor."""

        self._reserve_active = bool(active)

    def in_bounds(self) -> bool:
        """Whether a backed stack's pointer lies inside [floor, empty_pointer]."""

        if self._memory is None:
            return True
        assert self._pointer is not None
        assert self._floor is not None
        assert self._empty_pointer is not None
        return self._floor <= self._pointer <= self._empty_pointer

    def _active_floor(self) -> int:
        assert self._floor is not None
        if not self._reserve_active:
            return self._floor
        assert self._backing_floor is not None
        return max(self._backing_floor, self._floor - STACK_RESERVE)

    @property
    def empty_pointer(self) -> int:
        """Return the pointer value representing an empty backed stack."""

        self._require_backing("read its empty pointer")
        assert self._empty_pointer is not None
        return self._empty_pointer

    @property
    def capacity(self) -> int:
        """Return the bounded cell capacity of a backed return stack."""

        self._require_backing("read its capacity")
        assert self._floor is not None
        assert self._empty_pointer is not None
        return (self._empty_pointer - self._floor) // CELL_BYTES

    def push(self, cell: int) -> None:
        """Implement the stack mutation performed by user ``>R``."""

        value = u64(cell)
        if self._memory is None:
            assert self._entries is not None
            self._entries.append(value)
            if len(self._entries) > self._peak_depth:
                self._peak_depth = len(self._entries)
            return
        target = self._push_address()
        assert self._memory_view is not None
        self._memory_view.write64(target, value)
        self._continuations.pop(target, None)
        self._pointer = target
        if self._min_pointer is not None and target < self._min_pointer:
            self._min_pointer = target

    def push_pair(self, first: int, second: int) -> None:
        """Push ``first`` deeper and ``second`` on top, atomically checked."""

        first_value = u64(first)
        second_value = u64(second)
        self.require_push_capacity(2)
        self.push(first_value)
        self.push(second_value)

    def peek_for_pop(self) -> int:
        """Validate ``R>``'s top user cell without mutating the stack."""

        entry = self._peek_entry(0, "R>")
        if isinstance(entry, _CONTROL_ENTRIES):
            raise self._shape_error("R>", "user cell", entry)
        return entry

    def pop(self) -> int:
        """Implement user ``R>``, rejecting an exposed continuation."""

        entry = self._peek_entry(0, "R>")
        if isinstance(entry, _CONTROL_ENTRIES):
            raise self._shape_error("R>", "user cell", entry)
        self._discard_entries(1)
        return entry

    def peek(self) -> int:
        """Implement user ``R@``, rejecting an exposed continuation."""

        entry = self._peek_entry(0, "R@")
        if isinstance(entry, _CONTROL_ENTRIES):
            raise self._shape_error("R@", "user cell", entry)
        return entry

    def pop_pair(self, operation: str = "2R>") -> tuple[int, int]:
        """Remove and return one ordered user-cell pair without searching."""

        pair = self.peek_pair(operation)
        self._discard_entries(2)
        return pair

    def peek_pair(self, operation: str = "2R@") -> tuple[int, int]:
        """Return the two top user cells as ``( deeper, top )``."""

        self._require(2, operation)
        second = self._peek_entry(0, operation)
        first = self._peek_entry(1, operation)
        if isinstance(second, _CONTROL_ENTRIES):
            raise self._shape_error(operation, "top user cell", second)
        if isinstance(first, _CONTROL_ENTRIES):
            raise self._shape_error(operation, "deeper user cell", first)
        return first, second

    def push_continuation(
        self,
        xt: int,
        ip: int,
        *,
        root: bool = False,
        dispatch_id: int = 0,
        fault_abort: FaultAbort | None = None,
    ) -> Continuation:
        continuation = Continuation(
            xt=xt,
            ip=ip,
            root=root,
            dispatch_id=dispatch_id,
            fault_abort=fault_abort,
        )
        if self._memory is None:
            assert self._entries is not None
            self._entries.append(continuation)
            if len(self._entries) > self._peak_depth:
                self._peak_depth = len(self._entries)
            return continuation
        target = self._push_address()
        # The dispatcher needs richer metadata than one machine cell.  Retain
        # it by address while exposing a deterministic opaque cookie to
        # ordinary guest memory reads.  In particular, writing the semantic
        # XT into this machine-private slot must not preserve its host type.
        raw = self._next_continuation_cookie(continuation.xt)
        assert self._memory_view is not None
        self._memory_view.write64(target, raw)
        self._continuations[target] = (continuation, raw)
        self._pointer = target
        if self._min_pointer is not None and target < self._min_pointer:
            self._min_pointer = target
        return continuation

    def pop_continuation(self) -> Continuation:
        entry = self._peek_entry(0, "return")
        if not isinstance(entry, Continuation):
            raise self._shape_error("return", "continuation", entry)
        self._discard_entries(1)
        return entry

    def mark_machine_return(self, entry: MachineReturn) -> None:
        """Type the top slot, which already holds ``entry.raw``, as a machine return."""

        self._require_backing("hold machine returns")
        assert self._pointer is not None
        assert self._memory_view is not None
        if self._pointer == self._empty_pointer:
            raise StackUnderflow("return", "machine return", required=1, available=0)
        if self._memory_view.read64(self._pointer) != entry.raw:
            raise ValueError("the top return slot does not hold this machine return address")
        self._continuations[self._pointer] = (entry, entry.raw)

    def adopt_machine_return(self, entry: MachineReturn, slot: int) -> None:
        """Type ``slot``, a live cell holding ``entry.raw``, as a machine return.

        A natively begun callback leaves its machine return at any depth
        below newer frames; the cell already holds the return address.
        """

        self._require_backing("hold machine returns")
        assert self._pointer is not None
        assert self._memory_view is not None
        if not self._pointer <= slot < self._empty_pointer or slot % CELL_BYTES:
            raise ValueError("a machine return must be a live return stack cell")
        if self._memory_view.read64(slot) != entry.raw:
            raise ValueError("the return slot does not hold this machine return address")
        self._continuations[slot] = (entry, entry.raw)

    def set_machine_frontier(self, pointer: int) -> None:
        """Adopt the stack pointer a machine routine left.

        Machine CALL.L and RET.L wrote the cells above it directly. Typed
        metadata that earlier Forth frames left in those slots no longer
        matches their bytes, so reading a slot treats it as a plain cell.
        """

        self._validate_pointer(pointer)
        self._pointer = pointer
        if self._min_pointer is not None and pointer < self._min_pointer:
            self._min_pointer = pointer

    def holds_machine_return(self, entry: MachineReturn, slot: int) -> bool:
        """Whether ``entry`` is still live at ``slot``, not unwound or overwritten."""

        if self._memory is None or self._pointer is None or self._pointer > slot:
            return False
        typed = self._continuations.get(slot)
        if typed is None or typed[0] is not entry:
            return False
        assert self._memory_view is not None
        return self._memory_view.read64(slot) == entry.raw

    def has_fault_abort_continuation(self) -> bool:
        """Whether a live guest-fault fail-closed frame remains."""

        return any(
            isinstance(entry, Continuation) and entry.fault_abort is not None
            for entry in self.snapshot()
        )

    def enter_do(self, limit: int, index: int) -> None:
        """Place one ``DO`` loop frame as limit followed by index."""

        self.push(limit)
        self.push(index)

    def loop(self) -> bool:
        """Advance ``LOOP`` and return whether its body should repeat.

        The increment is modulo 2**64.  Reaching the limit terminates the
        loop and removes exactly its index and limit; otherwise only the
        index entry is replaced.
        """

        return self._advance_loop(1, operation="LOOP")

    def plus_loop(self, increment: int) -> bool:
        """Advance ``+LOOP`` with the BIOS equality-based contract.

        The caller supplies one cell interpreted modulo 2**64. Crossing the
        limit does not terminate the loop: only exact equality after the
        increment removes the frame.
        """

        return self._advance_loop(increment, operation="+LOOP")

    def _advance_loop(self, increment: int, *, operation: str) -> bool:
        limit, index = self._loop_frame(operation, offset=0)
        next_index = u64(index + increment)
        if next_index == limit:
            self._discard_entries(2)
            return False
        if self._memory is None:
            assert self._entries is not None
            self._entries[-1] = next_index
        else:
            assert self._pointer is not None
            assert self._memory_view is not None
            self._memory_view.write64(self._pointer, next_index)
        return True

    def i(self) -> int:
        """Return the innermost loop index at its exact stack position."""

        _, index = self._loop_frame("I", offset=0)
        return index

    def j(self) -> int:
        """Return the next-outer loop index at its exact stack position."""

        self._require(4, "J")
        self._loop_frame("J", offset=0)
        _, index = self._loop_frame("J", offset=2)
        return index

    def unloop(self) -> None:
        """Remove exactly the current loop's index and limit."""

        self._loop_frame("UNLOOP", offset=0)
        self._discard_entries(2)

    def depth(self) -> int:
        if self._memory is None:
            assert self._entries is not None
            return len(self._entries)
        assert self._pointer is not None
        assert self._empty_pointer is not None
        return (self._empty_pointer - self._pointer) // CELL_BYTES

    def clear(self) -> None:
        """Discard user cells, loop frames, and internal continuations."""

        if self._memory is None:
            assert self._entries is not None
            self._entries.clear()
        else:
            # Retain bytes and continuation metadata.  A later RP! may restore
            # a saved frontier into these exact slots.  Live RP@ registrations
            # also survive until the enclosing host guard observes ABORT and
            # restores its dispatch-scoped capture checkpoint.
            self._pointer = self._empty_pointer

    def snapshot(self) -> tuple[ReturnEntry, ...]:
        """Return an immutable bottom-to-top view of the ordered stack."""

        if self._memory is None:
            assert self._entries is not None
            return tuple(self._entries)
        if type(self) is ReturnStack and type(self._memory) is SparseAddressSpace:
            assert self._memory_view is not None
            assert self._pointer is not None
            assert self._empty_pointer is not None
            cells = self._memory_view.read_cells(self._pointer, self.depth())
            entries = []
            continuations = self._continuations
            address = self._pointer
            for raw in cells:
                typed = continuations.get(address)
                if typed is None:
                    entries.append(raw)
                elif raw == typed[1]:
                    entries.append(typed[0])
                else:
                    # The same stale-type removal as scalar _decode_entry.
                    # Inactive slots remain untouched for a later RP!.
                    del continuations[address]
                    entries.append(raw)
                address += CELL_BYTES
            entries.reverse()
            return tuple(entries)
        return tuple(
            self._peek_entry(offset, "snapshot")
            for offset in range(self.depth() - 1, -1, -1)
        )

    def restore(self, snapshot: tuple[ReturnEntry, ...]) -> None:
        """Restore an earlier snapshot after an aborted semantic dispatch.

        Ordinary raised failures have no resumable instruction pointer.
        Restoring the complete ordered stack therefore prevents a budget
        abort or primitive failure from leaving internal continuations and
        partially advanced loop frames in a reusable task context. IDL uses
        the runtime's separate explicit suspension path and does not call
        this failure restore while blocked.
        """

        if not isinstance(snapshot, tuple):
            raise TypeError("return stack snapshot must be a tuple")
        entries: list[ReturnEntry] = []
        for entry in snapshot:
            if isinstance(entry, (Continuation, MachineReturn)):
                entries.append(entry)
            elif isinstance(entry, int):
                entries.append(u64(entry))
            else:
                raise TypeError(
                    "return stack snapshot entries must be cells or continuations"
                )
        if self._memory is None:
            self._entries = entries
            return

        assert self._empty_pointer is not None
        active_cap = (self._empty_pointer - self._active_floor()) // CELL_BYTES
        if len(entries) > active_cap:
            assert self._floor is not None
            raise StackOverflow(
                "return",
                floor=self._floor,
                address=u64(self._active_floor() - CELL_BYTES),
            )
        self._pointer = self._empty_pointer
        self._pointer_capture_generation = 0
        for entry in entries:
            if isinstance(entry, Continuation):
                self.push_continuation(
                    entry.xt,
                    entry.ip,
                    root=entry.root,
                    dispatch_id=entry.dispatch_id,
                    fault_abort=entry.fault_abort,
                )
            elif isinstance(entry, MachineReturn):
                self.push(entry.raw)
                self.mark_machine_return(entry)
            else:
                self.push(entry)

    def set_pointer(self, pointer: int) -> None:
        """Set a backed return-stack frontier without erasing retained slots."""

        self._validate_pointer(pointer)
        self._pointer = pointer
        if self._min_pointer is not None and pointer < self._min_pointer:
            self._min_pointer = pointer

    def capture_pointer(self) -> int:
        """Return and register a frontier observed in this host dispatch."""

        pointer = self.pointer
        self._pointer_capture_generation += 1
        return pointer

    def require_push_capacity(self, count: int) -> None:
        """Fail before mutation unless *count* more cells fit this stack."""

        if not isinstance(count, int) or count < 0:
            raise TypeError("return stack push count must be a nonnegative integer")
        if self._memory is None:
            return
        assert self._pointer is not None
        assert self._floor is not None
        limit = self._active_floor()
        if self._pointer - count * CELL_BYTES < limit:
            fault_addr = u64(min(self._pointer - CELL_BYTES, limit - CELL_BYTES))
            raise StackOverflow("return", floor=self._floor, address=fault_addr)

    def pointer_capture_checkpoint(self) -> int:
        """Capture ``RP@`` registrations around one host dispatch boundary."""

        return self._pointer_capture_generation

    def restore_pointer_captures(self, checkpoint: int) -> None:
        """Restore a trusted capture registry after nested/failed dispatch."""

        if not isinstance(checkpoint, int) or checkpoint < 0:
            raise TypeError(
                "return pointer capture checkpoint must be a nonnegative integer"
            )
        self._pointer_capture_generation = checkpoint

    def has_pointer_captures_after(self, checkpoint: int) -> bool:
        """Whether this dispatch observed any additional ``RP@`` frontier."""

        if not isinstance(checkpoint, int) or checkpoint < 0:
            raise TypeError(
                "return pointer capture checkpoint must be a nonnegative integer"
            )
        return self._pointer_capture_generation > checkpoint

    def _peek_entry(self, offset: int, operation: str) -> ReturnEntry:
        self._require(offset + 1, operation)
        if self._memory is None:
            assert self._entries is not None
            return self._entries[-1 - offset]
        assert self._pointer is not None
        assert self._memory_view is not None
        address = self._pointer + offset * CELL_BYTES
        raw = self._memory_view.read64(address)
        return self._decode_entry(address, raw)

    def _decode_entry(self, address: int, raw: int) -> ReturnEntry:
        typed = self._continuations.get(address)
        if typed is None:
            return raw
        continuation, expected_raw = typed
        if raw == expected_raw:
            return continuation
        # A raw guest store replaced this return slot.  Shared memory is
        # authoritative; do not resurrect stale host-only type metadata.
        del self._continuations[address]
        return raw

    def _loop_frame(self, operation: str, *, offset: int) -> tuple[int, int]:
        """Read one fixed-position limit/index pair without searching."""

        self._require(offset + 2, operation)
        index_entry = self._peek_entry(offset, operation)
        limit_entry = self._peek_entry(offset + 1, operation)
        if isinstance(index_entry, _CONTROL_ENTRIES):
            raise self._shape_error(
                operation,
                f"loop index cell at offset {offset}",
                index_entry,
            )
        if isinstance(limit_entry, _CONTROL_ENTRIES):
            raise self._shape_error(
                operation,
                f"loop limit cell at offset {offset + 1}",
                limit_entry,
            )
        return limit_entry, index_entry

    def _require(self, required: int, operation: str) -> None:
        available = self.depth()
        if available < required:
            addr = (
                u64(self._empty_pointer + CELL_BYTES)
                if self._empty_pointer is not None
                else 0
            )
            raise StackUnderflow(
                "return",
                operation,
                required=required,
                available=available,
                address=addr,
            )

    def _discard_entries(self, count: int) -> None:
        if self._memory is None:
            assert self._entries is not None
            del self._entries[-count:]
        else:
            assert self._pointer is not None
            self._pointer += count * CELL_BYTES

    def _push_address(self) -> int:
        assert self._pointer is not None
        assert self._floor is not None
        limit = self._active_floor()
        target = self._pointer - CELL_BYTES
        if target < limit:
            raise StackOverflow("return", floor=self._floor, address=u64(target))
        return target

    def _validate_pointer(self, pointer: object) -> None:
        self._require_backing("set its pointer")
        assert self._floor is not None
        assert self._empty_pointer is not None
        limit = self._active_floor()
        reason: str | None = None
        if not isinstance(pointer, int):
            reason = "pointer is not an integer"
        elif not limit <= pointer <= self._empty_pointer:
            reason = "pointer is outside the caller-owned stack span"
        elif pointer % CELL_BYTES:
            reason = "pointer is not 8-byte aligned"
        if reason is not None:
            raise StackPointerError(
                "return",
                pointer,
                floor=self._floor,
                empty_pointer=self._empty_pointer,
                reason=reason,
            )

    def _require_backing(self, operation: str) -> None:
        if self._memory is None:
            raise RuntimeError(f"unbacked return stack cannot {operation}")

    def _next_continuation_cookie(self, xt: int) -> int:
        while True:
            self._continuation_cookie += 1
            raw = u64(0xC07E_CAFE_0000_0000 ^ self._continuation_cookie)
            if raw != xt:
                return raw

    @staticmethod
    def _shape_error(
        operation: str,
        expected: str,
        actual: ReturnEntry,
    ) -> ReturnStackShapeError:
        if isinstance(actual, MachineReturn):
            actual_kind = "machine return"
        else:
            actual_kind = (
                "continuation" if isinstance(actual, Continuation) else "user cell"
            )
        return ReturnStackShapeError(operation, expected, actual_kind)


__all__ = [
    "Continuation",
    "DataStack",
    "MachineReturn",
    "ReturnEntry",
    "ReturnStack",
    "ReturnStackShapeError",
    "STACK_RESERVE",
    "STACK_RESERVE_CELLS",
    "StackError",
    "StackOverflow",
    "StackPointerError",
    "StackUnderflow",
]
