# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Explicit hosted MegaForth compiler and semantic dispatch loop.

The first runtime slice deliberately implements a small real kernel rather
than translating source into Python calls.  Colon continuations remain on the
same ordered return stack as user ``>R`` cells and counted-loop state, and
compiled calls retain the execution token that was bound at compile time.
"""

from __future__ import annotations

import operator
import os
import threading
from collections import deque
from contextlib import contextmanager
from dataclasses import dataclass, field
from enum import Enum, auto
from typing import (
    TYPE_CHECKING,
    Any,
    Callable,
    Iterator,
    NoReturn,
    TypeAlias,
    get_args,
)

from shared.cells import CELL_BYTES, MASK64, s64, u64
from shared.crypto_caps import (
    CRYPTO_CAP_CRC_REFLECT_RAW,
    CRYPTO_CAP_KECCAK_F1600,
    CRYPTO_CAP_SHA3_STREAM,
)
from shared.storage import STORAGE_UNIT_TABLE
from simulator import crc as crc_service
from simulator.clusters import MICROCORES_PER_CLUSTER
from simulator.tasks import SLOT_REGION_BYTES, HostedTasks
from simulator.cores import (
    MAX_FULL_CORES,
    NOT_RUN,
    STACK_ZONE_BYTES,
    TURN_QUANTUM_STEPS,
    HostedCores,
    stack_zone_top,
)
from simulator.crc import GuestIdentity
from simulator.diagnostics import HostedDiagnosticsService
from simulator.dictionary import Dictionary, DictionaryCheckpoint, Word
from simulator.dictionary_index import (
    DictionaryIndexState,
    HostedDictionaryIndex,
)
from simulator.errors import (
    DataStackOverflowFault,
    DataStackUnderflowFault,
    ExecutionBlocked,
    ExecutionError,
    ForthAbort,
    IllegalInstructionFault,
    InstructionFault,
    ReturnStackOverflowFault,
    ReturnStackUnderflowFault,
    SourceError,
    StackFault,
    StepBudgetExceeded,
)
from simulator.field import HostedFieldALUService
from simulator.ir import (
    AbortIf,
    Branch,
    BranchZero,
    Call,
    CallSelf,
    Do,
    Idle,
    IdleUntil,
    InstallDoes,
    Literal,
    Loop,
    Operation,
    PlusLoop,
    PushStringLiteral,
    QuestionDo,
    RestoreDataStackPointer,
    RestoreReturnStackPointer,
    RPeek,
    RPeekPair,
    RPop,
    RPopPair,
    RPush,
    RPushPair,
    StoreValue,
    Return,
    Unloop,
    UartReadAttempt,
    WriteOutput,
)
from simulator.kem import HostedKEMService
from simulator.memory import MMIO_BASE, AddressClass, GuestCell, SparseAddressSpace
from simulator.ntt import HostedNTTService
from simulator.platform import (
    HOSTED_CRYPTO_CAPABILITIES,
    HostedPlatform,
    SYSINFO_CRYPTO_CAPS,
    SYSINFO_EXTERNAL_BASE,
    SYSINFO_EXTERNAL_SIZE,
    SYSINFO_NUM_CORES,
    SYSINFO_NUM_FULL,
)
from simulator.scalar_float import HostedScalarFloatService
from simulator.sha2 import HostedSHA2Service
from simulator.sha3 import HostedSHA3Service
from simulator.tile import HostedTileService
from simulator import spinlocks as spinlock_service
from simulator import storage as storage_service
from simulator import tacc as tacc_service
from simulator.source import (
    ASCII_SPACE,
    SourceBuffer,
    SourceCursor,
    SourceLocation,
)
from simulator.stacks import (
    STACK_RESERVE,
    Continuation,
    DataStack,
    FaultAbort,
    MachineReturn,
    ReturnEntry,
    ReturnStack,
    StackOverflow,
    StackUnderflow,
)
from simulator.timer import HostedTimerService
from simulator.terminal_geometry import HostedTerminalGeometryState

if TYPE_CHECKING:
    # The class loads with the simulator's extension on first use.
    from simulator.storage import HostedStorageService


# A :NONAME definition has no dictionary header.  Diagnostics show it under
# this name.  Its hosted code slot holds this mark under the definition's
# serial, so that the runtime sees compilation over the slot.
_ANONYMOUS_NAME = b"<noname>"
_ANONYMOUS_SLOT_MARK = 0x4E4F_4E41

_BIOS_EVALUATE_MAX_BYTES = 255
_BIOS_EVALUATE_MAX_DEPTH = 16
# TOKEN-REPLAY's number records: opcode -> bytes of the signed value.
_TOKEN_NUMBER_BYTES = {0xF1: 1, 0xF2: 2, 0xF3: 4, 0xF4: 8}
_BIOS_EVAL_TOKEN_CAPACITY = 256
_BIOS_SQUOTE_BUFFER_BYTES = 256
_BIOS_SQUOTE_MAX_PAYLOAD = _BIOS_SQUOTE_BUFFER_BYTES - 1


@dataclass(slots=True)
class ExecutionContext:
    """Per-task semantic stacks for one hosted execution context."""

    data: DataStack = field(default_factory=DataStack)
    returns: ReturnStack = field(default_factory=ReturnStack)
    _host_control_fault: str | None = field(default=None, init=False, repr=False)
    _suspension_sequence: int | None = field(default=None, init=False, repr=False)

    @property
    def reusable(self) -> bool:
        """Whether another public dispatch can safely use this context."""

        return (
            self._host_control_fault is None
            and self._suspension_sequence is None
        )

    @property
    def suspended(self) -> bool:
        """Whether a blocked semantic dispatch currently leases this context."""

        return self._suspension_sequence is not None

    @property
    def host_control_fault(self) -> str | None:
        """Explain why a host escape made this context non-reusable."""

        return self._host_control_fault

    def _require_reusable(self) -> None:
        if self._host_control_fault is not None:
            raise ExecutionError(
                "execution context is not reusable after a host escape across "
                f"an RP@-observing dispatch: {self._host_control_fault}"
            )
        if self._suspension_sequence is not None:
            raise ExecutionError(
                "execution context is leased by suspended dispatch "
                f"{self._suspension_sequence}"
            )

    def _mark_host_control_fault(self, error: BaseException) -> None:
        if (
            isinstance(error, ForthAbort)
            and error.quit_callback_ran
            and error.origin_context is self
        ):
            # BIOS QUIT told the owner of the exception chain that this
            # task's return stack was reset, so no frontier the dispatch
            # observed is still in use.
            return
        if self._host_control_fault is None:
            self._host_control_fault = type(error).__name__

    def _lease_for_suspension(self, sequence: int) -> None:
        if self._suspension_sequence is not None:
            raise AssertionError("execution context already has a suspension lease")
        self._suspension_sequence = sequence

    def _release_suspension(self, sequence: int) -> None:
        if self._suspension_sequence != sequence:
            raise AssertionError("execution context suspension lease is corrupted")
        self._suspension_sequence = None


@dataclass(frozen=True, slots=True)
class Invoke:
    """Primitive request to invoke a dynamic execution token."""

    xt: int

    def __post_init__(self) -> None:
        token = u64(self.xt)
        if token == 0:
            raise ExecutionError("execution token zero is not callable")
        object.__setattr__(self, "xt", token)


class IdleWake(Enum):
    """Host event classes that can release the MP64 ``IDL`` boundary."""

    INTERRUPT = auto()
    DMA = auto()


@dataclass(frozen=True, slots=True)
class ExecutionSuspension:
    """Opaque identity for one runtime-owned blocked dispatch."""

    sequence: int
    _runtime_token: object = field(repr=False)


@dataclass(frozen=True, slots=True)
class IdleWakeReceipt:
    """One-shot runtime receipt for one delivered IDL wake event."""

    kind: IdleWake
    sequence: int
    _suspension_sequence: int = field(repr=False)
    _runtime_token: object = field(repr=False)


PrimitiveCallback: TypeAlias = Callable[[ExecutionContext], Invoke | None]

# A semantic colon accelerator is deliberately an execution overlay, not a
# replacement dictionary definition.  ``applicable`` must be read-only: a
# false result resumes the exact colon body without spending a semantic step.
# A true result lets ``callback`` perform the complete word effect after the
# dispatcher has charged one admitted semantic operation.
ColonAcceleratorPredicate: TypeAlias = Callable[[ExecutionContext], bool]
ColonAcceleratorCallback: TypeAlias = Callable[[ExecutionContext], None]


@dataclass(frozen=True, slots=True)
class PrimitiveDefinition:
    callback: PrimitiveCallback


@dataclass(frozen=True, slots=True)
class ColonDefinition:
    operations: tuple[Operation, ...]
    is_kernel: bool = False


@dataclass(frozen=True, slots=True)
class RoutineDefinition:
    """A declared machine routine, run by the runtime's installed machine owner."""

    routine: object


@dataclass(frozen=True, slots=True)
class _ColonAccelerator:
    """One identity-bound host overlay for an unchanged colon definition."""

    word: Word
    applicable: ColonAcceleratorPredicate
    callback: ColonAcceleratorCallback


@dataclass(frozen=True, slots=True)
class ConstantDefinition:
    value: int

    def __post_init__(self) -> None:
        object.__setattr__(self, "value", u64(self.value))


@dataclass(frozen=True, slots=True)
class ValueDefinition:
    """Marker for a named mutable cell stored in a word's body."""


@dataclass(frozen=True, slots=True)
class DoesBodyRef:
    """Stable entry point for one CREATE-family word's DOES> behavior."""

    source_xt: int
    entry_ip: int

    def __post_init__(self) -> None:
        source_xt = u64(self.source_xt)
        if source_xt == 0:
            raise ValueError("DOES> source execution token must be nonzero")
        if not isinstance(self.entry_ip, int):
            raise TypeError("DOES> entry instruction pointer must be an integer")
        if self.entry_ip < 0:
            raise ValueError("DOES> entry instruction pointer must not be negative")
        object.__setattr__(self, "source_xt", source_xt)


@dataclass(slots=True)
class CreatedDefinition:
    """Mutable runtime metadata for one CREATE-family child."""

    action: DoesBodyRef | None = None

    def __post_init__(self) -> None:
        if self.action is not None and not isinstance(self.action, DoesBodyRef):
            raise TypeError("created-word action must be a DoesBodyRef or None")


class DirectiveKind(Enum):
    COLON = auto()
    SEMICOLON = auto()
    IF = auto()
    ELSE = auto()
    THEN = auto()
    BEGIN = auto()
    UNTIL = auto()
    AGAIN = auto()
    WHILE = auto()
    REPEAT = auto()
    EXIT = auto()
    TO_R = auto()
    R_FROM = auto()
    R_FETCH = auto()
    TWO_TO_R = auto()
    TWO_R_FROM = auto()
    TWO_R_FETCH = auto()
    DO = auto()
    QUESTION_DO = auto()
    LOOP = auto()
    LEAVE = auto()
    UNLOOP = auto()
    BRACKET_TICK = auto()
    DOES = auto()
    SP_STORE = auto()
    RP_STORE = auto()
    PAREN_COMMENT = auto()
    BACKSLASH_COMMENT = auto()
    PROVIDED = auto()
    DOT_QUOTE = auto()
    S_QUOTE = auto()
    ABORT_QUOTE = auto()
    LEFT_BRACKET = auto()
    RIGHT_BRACKET = auto()
    BRACKET_CHAR = auto()
    LITERAL = auto()
    BRACKET_DEFINED = auto()
    BRACKET_UNDEFINED = auto()
    BRACKET_IF = auto()
    BRACKET_ELSE = auto()
    BRACKET_THEN = auto()
    CASE = auto()
    OF = auto()
    ENDOF = auto()
    ENDCASE = auto()
    RECURSE = auto()
    PLUS_LOOP = auto()
    TO = auto()
    NONAME = auto()
    KERNEL_COLON = auto()
    SEMI_KERNEL = auto()


_MAX_CLUSTERS = 3

# Admitted directives inside ``KERNEL: ... ;KERNEL``, matching ``krn_interp_word``
# in ``bios.asm``.
_KERNEL_ADMITTED_DIRECTIVES: frozenset[DirectiveKind] = frozenset({
    DirectiveKind.SEMI_KERNEL,
    DirectiveKind.BACKSLASH_COMMENT,
    DirectiveKind.PAREN_COMMENT,
    DirectiveKind.IF,
    DirectiveKind.ELSE,
    DirectiveKind.THEN,
    DirectiveKind.BEGIN,
    DirectiveKind.UNTIL,
    DirectiveKind.WHILE,
    DirectiveKind.REPEAT,
    DirectiveKind.AGAIN,
    DirectiveKind.DO,
    DirectiveKind.QUESTION_DO,
    DirectiveKind.LOOP,
    DirectiveKind.PLUS_LOOP,
    DirectiveKind.LEAVE,
    DirectiveKind.UNLOOP,
    DirectiveKind.EXIT,
    DirectiveKind.RECURSE,
    DirectiveKind.TO_R,
    DirectiveKind.R_FROM,
    DirectiveKind.R_FETCH,
})

# Admitted primitive words inside ``KERNEL: ... ;KERNEL``, matching
# ``krn_vocab_table`` in ``bios.asm`` (87 words).
_KERNEL_ADMITTED_PRIMITIVES: frozenset[bytes] = frozenset({
    b"DUP", b"DROP", b"SWAP", b"OVER", b"ROT", b"-ROT", b"NIP", b"TUCK",
    b"?DUP", b"2DUP", b"2DROP", b"2SWAP", b"2OVER", b"PICK", b"DEPTH",
    b"+", b"-", b"*", b"/", b"MOD", b"/MOD", b"NEGATE", b"ABS", b"MIN",
    b"MAX", b"1+", b"1-", b"2*", b"2/", b"CELL+", b"CELLS",
    b"AND", b"OR", b"XOR", b"INVERT", b"LSHIFT", b"RSHIFT",
    b"=", b"<>", b"<", b">", b"<=", b">=", b"U<", b"U>",
    b"0=", b"0<>", b"0<", b"0>", b"TRUE", b"FALSE",
    b"@", b"!", b"+!", b"C@", b"C!", b"W@", b"W!", b"L@", b"L!",
    b"SPAD", b"COREID", b"NCORES", b"N-FULL", b"MICRO?",
    b"BARRIER-ARRIVE", b"BARRIER-STATUS", b"SPIN@", b"SPIN!",
    b"CL-PRIV!", b"CL-PRIV@", b"CL-MPU-BASE!", b"CL-MPU-BASE@",
    b"CL-MPU-LIMIT!", b"CL-MPU-LIMIT@",
    b"I", b"J",
    b"KRN-CRC-INIT", b"KRN-CRC-SEED", b"KRN-CRC-B", b"KRN-CRC-Q",
    b"KRN-CRC-FIN", b"KRN-CRC-FINRAW",
    b"KRN-SHA256-INIT", b"KRN-SHA256-BLOCK", b"KRN-SHA256-WORD",
    b"KRN-SHA256-RELEASE",
})


@dataclass(frozen=True, slots=True)
class DirectiveDefinition:
    kind: DirectiveKind


WordImplementation: TypeAlias = (
    PrimitiveDefinition
    | ColonDefinition
    | ConstantDefinition
    | ValueDefinition
    | CreatedDefinition
    | DirectiveDefinition
    | RoutineDefinition
)


@dataclass(frozen=True, slots=True)
class EvaluationResult:
    source_name: str
    line_count: int
    token_count: int
    semantic_steps: int
    definitions: tuple[Word, ...]


@dataclass(frozen=True, slots=True)
class ExecutionResult:
    semantic_steps: int


@dataclass(frozen=True, slots=True)
class BlockedExecution:
    """A semantic dispatch stopped after IDL and awaits an admitted wake."""

    semantic_steps: int
    suspension: ExecutionSuspension


@dataclass(frozen=True, slots=True)
class YieldedExecution:
    """A runnable dispatch returned to its host at a semantic quantum."""

    semantic_steps: int
    suspension: ExecutionSuspension


RunResult: TypeAlias = ExecutionResult | BlockedExecution | YieldedExecution


@dataclass(slots=True)
class _IfFrame:
    branch_index: int
    has_else: bool = False


@dataclass(slots=True)
class _DoFrame:
    body_target: int
    question_index: int | None = None
    leave_indices: list[int] = field(default_factory=list)


@dataclass(frozen=True, slots=True)
class _BeginFrame:
    body_target: int


@dataclass(frozen=True, slots=True)
class _WhileFrame:
    body_target: int
    branch_index: int


@dataclass(slots=True)
class _CaseFrame:
    end_indices: list[int] = field(default_factory=list)


@dataclass(frozen=True, slots=True)
class _OfFrame:
    case: _CaseFrame
    false_index: int


_ControlFrame: TypeAlias = (
    _IfFrame | _DoFrame | _BeginFrame | _WhileFrame | _CaseFrame | _OfFrame
)


@dataclass(slots=True)
class _Compiler:
    name: bytes
    location: SourceLocation
    compile_mode: bool = True
    operations: list[Operation] = field(default_factory=list)
    controls: list[_ControlFrame] = field(default_factory=list)
    literal_pool: bytearray = field(default_factory=bytearray)
    temporary_checkpoint: DictionaryCheckpoint | None = None
    # The execution token :NONAME pushed, for a definition with no header.
    anonymous_xt: int | None = None
    # True while compiling a ``KERNEL: ... ;KERNEL`` microcore kernel word.
    is_kernel: bool = False

    @property
    def temporary(self) -> bool:
        return self.temporary_checkpoint is not None

    @property
    def anonymous(self) -> bool:
        return self.anonymous_xt is not None


@dataclass(slots=True)
class _CompilerState:
    """Persistent source-control state shared across BIOS EVALUATE lines."""

    compiler: _Compiler | None = None
    conditional_skip: _ConditionalSkip | None = None


class _ConditionalSkipKind(Enum):
    IF_BRANCH = auto()
    ELSE_BRANCH = auto()


@dataclass(slots=True)
class _ConditionalSkip:
    kind: _ConditionalSkipKind
    depth: int
    location: SourceLocation


@dataclass(slots=True)
class _EvaluationState:
    context: ExecutionContext
    cursor: SourceCursor
    meter: _StepMeter
    _compiler_state: _CompilerState = field(default_factory=_CompilerState)
    token_count: int = 0
    definitions: list[Word] = field(default_factory=list)
    bios_evaluator: bool = False
    # The token recorder's record of the source file this line belongs to,
    # when one is being recorded (simulator/token_recorder.py).
    recording: object | None = None
    # Whether the words this evaluation executes run in the cores' rounds:
    # the host's own evaluation on a machine with several cores, which is
    # core 0's outer interpreter (HostedCores.run_word).
    rounds: bool = False

    @property
    def compiler(self) -> _Compiler | None:
        return self._compiler_state.compiler

    @compiler.setter
    def compiler(self, value: _Compiler | None) -> None:
        self._compiler_state.compiler = value

    @property
    def conditional_skip(self) -> _ConditionalSkip | None:
        return self._compiler_state.conditional_skip

    @conditional_skip.setter
    def conditional_skip(self, value: _ConditionalSkip | None) -> None:
        self._compiler_state.conditional_skip = value


@dataclass(frozen=True, slots=True)
class _BiosEvaluationFrame:
    """One input context retained until normal return or explicit unwind."""

    context: ExecutionContext


@dataclass(slots=True)
class _GuestTokenRecorder:
    """Guest-initiated on-machine token event log (TOKEN-REC-START / END)."""

    buf: int
    cap: int
    depth: int
    unlinks: int
    pos: int = 0
    overflow: bool = False
    last_line: int = 0

    def _write(self, runtime: MegaForthRuntime, data: bytes) -> None:
        if self.overflow:
            return
        if self.pos + len(data) > self.cap:
            self.overflow = True
            return
        runtime.memory.write_bytes(self.buf + self.pos, data)
        self.pos += len(data)

    def mark_line(self, runtime: MegaForthRuntime, line: int) -> None:
        if line != self.last_line:
            self.last_line = line
            self._write(runtime, b"\x01" + (line & 0xFFFFFFFF).to_bytes(4, "little"))

    def emit_word(
        self,
        runtime: MegaForthRuntime,
        line: int,
        key: int,
        token: bytes,
        text: bytes,
    ) -> None:
        if len(token) > 255 or len(text) > 255:
            self.overflow = True
            return
        self.mark_line(runtime, line)
        header = (
            b"\x02"
            + (key & 0xFFFFFFFFFFFFFFFF).to_bytes(8, "little")
            + bytes((len(token), len(text)))
        )
        self._write(runtime, header + token + text)

    def emit_number(self, runtime: MegaForthRuntime, line: int, value: int) -> None:
        self.mark_line(runtime, line)
        self._write(
            runtime,
            b"\x03" + (value & 0xFFFFFFFFFFFFFFFF).to_bytes(8, "little"),
        )

    def emit_skipped(self, runtime: MegaForthRuntime) -> None:
        self._write(runtime, b"\x04")

    def emit_defined(self, runtime: MegaForthRuntime, key: int) -> None:
        self._write(
            runtime,
            b"\x05" + (key & 0xFFFFFFFFFFFFFFFF).to_bytes(8, "little"),
        )


class _GuestLineTap:
    """Line-scoped recording tap matching RecordedUnit's protocol."""

    __slots__ = ("rec", "line", "runtime")

    def __init__(
        self,
        rec: _GuestTokenRecorder,
        line: int,
        runtime: MegaForthRuntime,
    ) -> None:
        self.rec = rec
        self.line = line
        self.runtime = runtime

    def record_after_word(
        self,
        runtime: MegaForthRuntime,
        word: Word,
        token: bytes,
        state: _EvaluationState,
        cursor: SourceCursor,
        start: int,
        latest: int,
        ran: bool,
    ) -> None:
        if state.bios_evaluator:
            evaluator = runtime._require_bios_evaluator()
            if evaluator.status_cell.read() != 0:
                return
        text = b""
        if ran and state.cursor is cursor:
            impl = word.implementation
            is_comment = (
                isinstance(impl, DirectiveDefinition)
                and impl.kind is DirectiveKind.PAREN_COMMENT
            )
            if not is_comment:
                text = cursor.data[start : cursor.column]
        self.rec.emit_word(runtime, self.line, word.xt, token, text)
        if ran and runtime.dictionary.latest != latest:
            defined = runtime.dictionary.latest_word
            if defined is not None:
                self.rec.emit_defined(runtime, defined.xt)

    def found_word(
        self,
        runtime: MegaForthRuntime,
        word: Word,
        token: bytes,
        state: _EvaluationState,
    ) -> bool:
        cursor = state.cursor
        start = cursor.column
        latest = runtime.dictionary.latest
        ran = runtime._evaluate_found_word(word, state)
        self.record_after_word(
            runtime, word, token, state, cursor, start, latest, ran
        )
        return ran

    def found_number(self, value: int) -> None:
        self.rec.emit_number(self.runtime, self.line, value)

    def skip_ended(self) -> None:
        self.rec.emit_skipped(self.runtime)


class _TeeRecorder:
    """Forwards line taps to both host TokenRecorder and guest TOKEN-REC."""

    __slots__ = ("host", "guest")

    def __init__(self, host: object, guest: _GuestLineTap) -> None:
        self.host = host
        self.guest = guest

    def found_word(
        self,
        runtime: MegaForthRuntime,
        word: Word,
        token: bytes,
        state: _EvaluationState,
    ) -> bool:
        cursor = state.cursor
        start = cursor.column
        latest = runtime.dictionary.latest
        ran = self.host.found_word(runtime, word, token, state)
        self.guest.record_after_word(
            runtime, word, token, state, cursor, start, latest, ran
        )
        return ran

    def found_number(self, value: int) -> None:
        self.host.found_number(value)
        self.guest.found_number(value)

    def skip_ended(self) -> None:
        self.host.skip_ended()
        self.guest.skip_ended()


@dataclass(slots=True)
class _TokenStream:
    """One TOKEN-REPLAY: its records and the replay's place in them."""

    records: bytes
    table: int
    slots: int
    # The dictionary's unlink count when the replay began.
    unlinks: int
    # The words bound to the stream's slots, in slot order: a list, or the
    # native stream's view of them (simulator/native_walker.py).
    words: Any
    # The next record, and the source line the records before it reached.
    index: int = 0
    line: int = 0


@dataclass(slots=True)
class _BiosEvaluatorState:
    """Runtime-owned state behind the mutable semantic BIOS evaluator ABI."""

    status_address: int
    line_address: int
    column_address: int
    depth_address: int
    throw_address: int
    token_address: int
    token_length: int = 0
    compiler_state: _CompilerState = field(default_factory=_CompilerState)
    frames: list[_BiosEvaluationFrame] = field(default_factory=list)
    status_cell: GuestCell | None = None
    line_cell: GuestCell | None = None
    column_cell: GuestCell | None = None
    depth_cell: GuestCell | None = None
    throw_cell: GuestCell | None = None


class _StepMeter:
    def __init__(
        self,
        budget: int | None,
        on_tick: Callable[[], None],
    ) -> None:
        if budget is not None:
            if not isinstance(budget, int):
                raise TypeError("step budget must be an integer or None")
            if budget < 1:
                raise ValueError("step budget must be positive")
        self.budget = budget
        self.steps = 0
        self._on_tick = on_tick

    def tick(self) -> None:
        if self.budget is not None and self.steps >= self.budget:
            raise StepBudgetExceeded(self.budget)
        self.steps += 1
        self._on_tick()


@dataclass(frozen=True, slots=True)
class _DispatchFrame:
    """One nested host boundary participating in semantic dispatch."""

    context: ExecutionContext
    meter: _StepMeter
    root_id: int


@dataclass(frozen=True, slots=True)
class _DispatchCursor:
    """Resume location at an IDL or ordinary host execution boundary."""

    xt: int
    ip: int
    host_yield: bool = False


# A machine routine owner (installed by the hybrid composition) answers each
# call, resume and advance with one of these steps. The dispatcher then runs
# the callback word, continues the routine's caller, or suspends.

@dataclass(frozen=True, slots=True)
class RoutineResume:
    """Continue a colon caller after the machine routine it called returns."""

    caller: Word
    ip: int


@dataclass(frozen=True, slots=True)
class RoutineRoot:
    """Complete the dispatch whose entry word was a machine routine."""

    root_id: int


class _RoutineReturn:
    """Return through whatever the routine's caller left on the return stack."""

    __slots__ = ()


ROUTINE_RETURN = _RoutineReturn()


@dataclass(frozen=True, slots=True)
class MachineCallback:
    """Run ``word`` on the caller's stacks; its arguments and machine return are in place."""

    word: Word


@dataclass(frozen=True, slots=True)
class MachineReturned:
    """A machine routine returned and its outputs are on the data stack."""

    resume: object


@dataclass(frozen=True, slots=True)
class MachineYield:
    """A machine entry used up its host turn and resumes from a suspension."""

    entry: object


@dataclass(frozen=True, slots=True)
class _MachineCursor:
    """Resume location of a yielded machine entry."""

    entry: object
    host_yield: bool = True


class _DispatchDone:
    __slots__ = ()


_DISPATCH_DONE = _DispatchDone()


class _CallAgain:
    __slots__ = ()


# A primitive found the lock it polls for held by another core: the turn
# ends at the call, which runs again at the core's next turn.
_CALL_AGAIN = _CallAgain()


class _RetryAtNextTurn(BaseException):
    """Raised by a primitive, before it consumes anything, whose lock
    another core holds, where the running turn can end and the call run
    again (MegaForthRuntime.acquire_spinlock_polled)."""


# The polls the BIOS's disk_lock_acquire gives lock 2 before it reports a
# timeout; each call made again at a later turn is one poll.
LOCK_POLL_BOUND = 1_048_576
# The spinlock bank's MMIO window: each lock's acquire and release bytes.
_SPINLOCK_OFFSET = 0x600
_SPINLOCK_LIMIT = 0x640


@dataclass(slots=True)
class _SuspendedExecution:
    """Runtime-owned continuation and guard state for one blocked dispatch."""

    handle: ExecutionSuspension
    context: ExecutionContext
    meter: _StepMeter
    starting_steps: int
    root_id: int
    cursor: _DispatchCursor | _MachineCursor
    return_snapshot: tuple[ReturnEntry, ...]
    capture_checkpoint: int
    had_pointer_capture: bool
    blocked_data_snapshot: tuple[int, ...]
    blocked_return_snapshot: tuple[ReturnEntry, ...]
    quantum_steps: int | None = None
    machine_quantum_instructions: int | None = None
    wake_receipt: IdleWakeReceipt | None = None


_DICTIONARY_FAULT_ABORT = FaultAbort(
    b"dictionary overflow\r\n",
    "dictionary fault callback returned",
)


class _GuestFaultRequest(BaseException):
    """Nonlocal request to enter an installed guest fault callback.

    ``xt`` is the ``DICT-FAULT-XT!`` or ``FAULT-XT!`` callback, zero when none
    is installed.  An instruction fault passes its throw ``code`` on the data
    stack.  ``abort`` applies when there is no callback or it returns.
    """

    def __init__(
        self,
        xt: int,
        context: ExecutionContext,
        reason: str,
        abort: FaultAbort,
        code: int | None = None,
        *,
        stack_fault: bool = False,
    ) -> None:
        self.xt = u64(xt)
        self.context = context
        self.reason = reason
        self.abort = abort
        self.code = code
        self.stack_fault = stack_fault
        super().__init__(reason)


class _GuestControlTransfer(BaseException):
    """A nested dispatcher consumed an older public dispatch root."""

    def __init__(self, root_id: int, context: ExecutionContext) -> None:
        self.root_id = u64(root_id)
        self.context = context
        super().__init__(f"guest control transferred to dispatch {self.root_id}")


class _UndefinedWord(SourceError):
    """Narrow source failure translated by the guest checked evaluator."""

    def __init__(self, token: bytes, location: SourceLocation) -> None:
        self.token = token
        super().__init__(f"unknown word {token!r}", location)


class MegaForthRuntime:
    """Hosted dictionary, evaluator, and explicit semantic dispatcher."""

    def __init__(
        self,
        *,
        dictionary_start: int = 0x1000,
        memory: SparseAddressSpace | None = None,
        diagnostics: HostedDiagnosticsService | None = None,
        timer: HostedTimerService | None = None,
        storage: HostedStorageService | None = None,
        settings_storage: HostedStorageService | None = None,
        system_storage: HostedStorageService | None = None,
        user_storage: HostedStorageService | None = None,
        install_core_words: bool = True,
        execution_backend: str | None = None,
        turn_quantum_steps: int = TURN_QUANTUM_STEPS,
        parallel_lanes: int | None = None,
    ) -> None:
        selected_backend = (
            os.environ.get("MEGAFORTH_EXECUTOR", "python")
            if execution_backend is None else execution_backend
        )
        if selected_backend not in ("python", "native", "auto"):
            raise ValueError("execution backend must be python, native, or auto")
        resolved_parallel_lanes = parallel_lanes
        if resolved_parallel_lanes is None:
            env_lanes = os.environ.get("MEGAFORTH_PARALLEL_LANES")
            if env_lanes:
                try:
                    resolved_parallel_lanes = int(env_lanes)
                except ValueError as exc:
                    raise ValueError(
                        "MEGAFORTH_PARALLEL_LANES must be 0, 1, 2, or 4"
                    ) from exc
        if resolved_parallel_lanes is not None and (
            isinstance(resolved_parallel_lanes, bool)
            or not isinstance(resolved_parallel_lanes, int)
            or resolved_parallel_lanes not in (0, 1, 2, 4)
        ):
            raise ValueError("parallel_lanes must be 0, 1, 2, or 4")
        self._native_execution = None
        if memory is not None and not isinstance(memory, SparseAddressSpace):
            raise TypeError("memory must be a SparseAddressSpace or None")
        if diagnostics is not None and not isinstance(
            diagnostics,
            HostedDiagnosticsService,
        ):
            raise TypeError(
                "diagnostics must be a HostedDiagnosticsService or None"
            )
        if timer is not None and not isinstance(timer, HostedTimerService):
            raise TypeError("timer must be a HostedTimerService or None")
        # Each storage unit's disk, in unit order.
        unit_services = (storage, settings_storage, system_storage, user_storage)
        for unit, service in zip(STORAGE_UNIT_TABLE, unit_services, strict=True):
            if service is not None and not isinstance(
                service, storage_service.HostedStorageService
            ):
                raise TypeError(
                    f"{unit.host_name} must be a HostedStorageService or None"
                )
        if memory is None:
            from simulator.platform import create_address_space

            self.memory = create_address_space()
        else:
            self.memory = memory
        num_cores = self.memory.read64(MMIO_BASE + SYSINFO_NUM_CORES)
        num_full = self.memory.read64(MMIO_BASE + SYSINFO_NUM_FULL)
        micro_count = int(num_cores) - int(num_full)
        if (
            not 1 <= num_full <= MAX_FULL_CORES
            or micro_count < 0
            or micro_count % MICROCORES_PER_CLUSTER != 0
            or micro_count // MICROCORES_PER_CLUSTER > _MAX_CLUSTERS
        ):
            raise ValueError(
                "hosted runtime requires one to four advertised full cores "
                "and zero to three four-core microcore clusters"
            )
        clusters = micro_count // MICROCORES_PER_CLUSTER
        self._num_clusters = clusters
        self._num_cores = int(num_cores)
        crypto_capabilities = self.memory.read64(
            MMIO_BASE + SYSINFO_CRYPTO_CAPS
        )
        if crypto_capabilities & ~HOSTED_CRYPTO_CAPABILITIES:
            raise ValueError(
                "hosted runtime cannot admit unknown crypto capabilities"
            )
        platform_mmio = self.memory.mmio
        if not isinstance(platform_mmio, HostedPlatform):
            raise ValueError(
                "hosted runtime requires the hosted platform MMIO"
            )
        crc_capabilities = (
            crypto_capabilities & CRYPTO_CAP_CRC_REFLECT_RAW
        )
        sha_capabilities = crypto_capabilities & (
            CRYPTO_CAP_SHA3_STREAM | CRYPTO_CAP_KECCAK_F1600
        )
        if platform_mmio.sha3.capabilities != sha_capabilities:
            raise ValueError(
                "SysInfo and hosted SHA capabilities do not agree"
            )
        self.crc = crc_service.HostedCRCService(
            crc_capabilities, core_count=num_cores,
        )
        self.aes = platform_mmio.aes
        self.sha3 = platform_mmio.sha3
        if type(self.sha3) is HostedSHA3Service:
            self.sha3.bind_native_permutation(None)
        self.entropy = platform_mmio.entropy
        self.rtc = platform_mmio.rtc
        # The network card a server attached (attach_network), or None for
        # a machine without a network.
        self.network = None
        self.network_mac_address = 0
        # The profile's chiplet ports, or None when it has none.
        self.chiplet_ports = platform_mmio.chiplet
        self.sha2 = HostedSHA2Service(core_count=num_full)
        self._spinlocks = None
        self.spinlocks = spinlock_service.HostedSpinlockBank(core_count=num_cores)
        self.field = HostedFieldALUService(core_count=num_cores)
        self.ntt = HostedNTTService()
        self.kem = HostedKEMService()
        self.diagnostics = (
            HostedDiagnosticsService()
            if diagnostics is None
            else diagnostics.clone()
        )
        self.timer = (
            HostedTimerService()
            if timer is None
            else timer.clone()
        )
        # The storage units' disks, in unit order.  A unit given no service
        # holds no medium.  The host attaches a write-protected unit's medium
        # write-protected.
        self.storage_units: tuple[HostedStorageService, ...] = tuple(
            storage_service.HostedStorageService() if service is None else service
            for service in unit_services
        )
        (
            self.storage,
            self.settings_storage,
            self.system_storage,
            self.user_storage,
        ) = self.storage_units
        # The tile engine with its full-width accumulator. It holds the
        # running core's state; on a machine with several cores each core
        # has its own, which HostedCores swaps in at each turn. A store image
        # goes into a chiplet port's window when the profile has ports.
        chiplet_ports = self.chiplet_ports
        self.tile = HostedTileService(
            self.memory,
            self.field,
            account_operation=self.diagnostics.account_tile_operation,
            tacc=tacc_service.HostedTACCService(
                self.memory,
                None if chiplet_ports is None else chiplet_ports.link,
            ),
        )
        self.scalar_float = HostedScalarFloatService()
        self._runtime_token = object()
        self._session_owner_lock = threading.RLock()
        self._session_owner_token: object | None = None
        self._session_owner_thread: int | None = None
        self._legacy_terminal_geometry = HostedTerminalGeometryState()
        self._session_terminal_geometry: HostedTerminalGeometryState | None = None
        self._next_suspension_sequence = 1
        self._next_wake_sequence = 1
        self._suspended_execution: _SuspendedExecution | None = None
        # The full cores' rounds, on a machine with more than one; see
        # simulator/cores.py.
        self._cores: HostedCores | None = None
        # A refused spinlock acquire ends the running turn at the next
        # boundary where its dispatch can suspend.
        self._turn_end_requested = False
        # Core 0's background task slots (simulator/tasks.py). A slot's
        # TASK-YIELD detaches the slot's dispatch at its next operation in
        # the slot's own frame.
        self._task_yield_requested = False
        self.tasks = HostedTasks(
            self, base=dictionary_start - SLOT_REGION_BYTES,
        )
        # Whether the primitive being called may be called again at the
        # core's next turn, and each core's polls of a held lock so far.
        self._lock_retry_allowed = False
        self._lock_polls = [0] * int(num_cores)
        native_extension = None
        if selected_backend != "python":
            from simulator.native_execution import load_native_extension

            native_extension = load_native_extension(
                required=selected_backend == "native",
            )
        if native_extension is not None and type(self.memory) is SparseAddressSpace:
            # The native backend's dictionary metadata lives in native code;
            # the Python Dictionary remains the reference implementation.
            from simulator.native_dictionary import (
                NativeDictionary,
                NativeDictionaryIndex,
            )

            self.dictionary = NativeDictionary(
                start_address=dictionary_start,
                memory=self.memory,
                mutation_guard=self._require_no_suspension,
            )
            self.dictionary_index = NativeDictionaryIndex(
                self.memory,
                self.dictionary,
            )
        else:
            self.dictionary = Dictionary(
                start_address=dictionary_start,
                memory=self.memory,
                mutation_guard=self._require_no_suspension,
            )
            self.dictionary_index = HostedDictionaryIndex(
                self.memory,
                self.dictionary,
            )
        bank0 = next(
            (
                region
                for region in self.memory.regions
                if region.kind is AddressClass.BANK0
            ),
            None,
        )
        if bank0 is None:
            raise ValueError("hosted runtime requires a mapped Bank 0")
        self._bank0 = bank0
        self._external = next(
            (
                region
                for region in self.memory.regions
                if region.kind is AddressClass.EXTERNAL
            ),
            None,
        )
        self._num_full = int(num_full)
        data_empty = bank0.base + bank0.size // 2
        return_empty = bank0.limit
        return_backing_floor = data_empty
        if num_full > 1 or clusters > 0:
            # The BIOS's layout: core n's 64 KiB zone ends at T - n * 64 KiB,
            # T Bank 0's size or 1 MiB, whichever is smaller. Core 0's data
            # stack starts at T / 2 and its return stack, at T, keeps to its
            # zone, below which core 1's (or microcore cluster 0's) begins.
            return_empty = stack_zone_top(bank0, 0)
            data_empty = return_empty // 2
            return_backing_floor = return_empty - STACK_ZONE_BYTES
        return_floor = return_backing_floor + STACK_RESERVE
        if (
            data_empty <= bank0.base
            or return_empty <= data_empty
            or return_backing_floor < data_empty
            or return_floor >= return_empty
            or data_empty % CELL_BYTES
            or return_empty % CELL_BYTES
        ):
            raise ValueError(
                "Bank 0 must provide cell-aligned data and return stack halves"
            )
        self._fg_ds_floor = u64(self.dictionary.here + STACK_RESERVE)
        self._fg_rs_floor_base = return_floor
        self._fg_rs_floor = return_floor
        self._stack_fault_record_address = 0
        self.main_context = ExecutionContext(
            data=DataStack(
                memory=self.memory,
                floor=bank0.base,
                empty_pointer=data_empty,
                backing_floor=bank0.base,
            ),
            returns=ReturnStack(
                memory=self.memory,
                floor=return_floor,
                empty_pointer=return_empty,
                backing_floor=return_backing_floor,
            ),
        )
        self.main_context.data.set_floor(self._fg_ds_floor)
        self._bootstrap_numeric_base = 10
        self._numeric_base_address: int | None = None
        self._numeric_base_cell: GuestCell | None = None
        # These are the source-visible optional user-dictionary bounds, not
        # Dictionary's ordinary containing-memory ceiling.  Bank-0 source
        # starts with the BIOS interval disabled, represented by two zeros.
        self._dictionary_base = 0
        self._dictionary_limit = 0
        self._dictionary_fault_xt = 0
        self._fault_xt = 0
        self._quit_xt = 0
        self._quit_callback_contexts: list[ExecutionContext] = []
        # The MS@ time that ends the current IDLE-UNTIL wait, if any.
        self._idle_deadline_ms: int | None = None
        # Hardware user mode was removed from MegaPad, but its public BIOS
        # compatibility surface still exposes inert MPU registers.  Preserve
        # their guest-visible state without using it to restrict semantic
        # memory access; PRIV@ therefore remains permanently supervisor (0).
        self._mpu_base = 0
        self._mpu_limit = 0
        self._provided: set[bytes] = set()
        self._active_input_states: list[_EvaluationState] = []
        self._bios_evaluator: _BiosEvaluatorState | None = None
        # A build may record what the interpreter does with each source
        # file, to write the file's token form (simulator/token_recorder.py).
        self.token_recorder = None
        # Guest-initiated bounded output capture (OUT-CAPTURE-START / END).
        self._out_cap_active = False
        self._out_cap_buf = 0
        self._out_cap_max = 0
        self._out_cap_len = 0
        # Guest-initiated on-machine token event log (TOKEN-REC-START / END).
        self._guest_tokrec: _GuestTokenRecorder | None = None
        # The native line walker's binding to TOKEN-REPLAY, made at the first
        # replay when the dictionary is the native one.
        self._native_token_walker: Any = None
        self._native_token_walker_sought = False
        # How often DICT-ROLLBACK and LATEST! have taken words out of the
        # dictionary.  A token replay ends when this moves under it.
        self._dictionary_unlinks = 0
        # The file the BIOS would have loaded first, when an image boot
        # supplied one, and the identity BOOT-ID gives: fixed the first
        # time it is asked for (shared/boot_identity.py).
        self.boot_file: bytes | None = None
        self._boot_identity: int | None = None
        self._active_dispatches: list[_DispatchFrame] = []
        self._transient_words: dict[int, Word] = {}
        # :NONAME definitions by execution token, each with the tag written
        # into its code slot.  They have no header, so the dictionary holds
        # no record of them; see _resolve_dispatch_word.
        self._anonymous_words: dict[int, tuple[Word, int]] = {}
        self._anonymous_serial = 0
        self._anonymous_sweep_size = 0
        self._colon_accelerators: dict[int, _ColonAccelerator] = {}
        # The hybrid composition installs the owner of declared machine routines.
        self._machine_owner = None
        self._next_dispatch_root_id = 1
        self._uart_input: deque[int] = deque()
        # Input the host gives while a round of a machine with several cores
        # is under way, which reaches the RX FIFO at the round's end, so
        # input enters only between rounds (plan section 4.3).
        self._uart_staged = bytearray()
        self._uart_output = bytearray()
        if install_core_words:
            from simulator.core_words import install_core

            install_core(self)
        # BIOS S" interpret mode owns one reusable 255-byte payload plus its
        # terminator. Keep it in the protected Bank-0 prefix rather than at
        # transient HERE, so later definitions cannot change its address.
        self._squote_buffer_address = self.dictionary.here
        self._preflight_dictionary_growth(
            _BIOS_SQUOTE_BUFFER_BYTES,
            self.main_context,
        )
        self.dictionary.allot(_BIOS_SQUOTE_BUFFER_BYTES)
        self.memory.fill(
            self._squote_buffer_address,
            _BIOS_SQUOTE_BUFFER_BYTES,
            0,
        )
        # BIOS per-full-core stack-fault record table in Bank 0 boot arena:
        # +0: num_full; +8 + core*32: {count, first_code, first_addr, first_pc}.
        align_pad = (-self.dictionary.here) & (CELL_BYTES - 1)
        record_bytes = 8 + 32 * self._num_full
        self._preflight_dictionary_growth(
            align_pad + record_bytes,
            self.main_context,
        )
        if align_pad:
            self.dictionary.allot(align_pad)
        self._stack_fault_record_address = self.dictionary.here
        self.dictionary.allot(record_bytes)
        self.memory.fill(self._stack_fault_record_address, record_bytes, 0)
        self.memory.write64(self._stack_fault_record_address, self._num_full)
        self._fg_ds_floor = u64(self.dictionary.here + STACK_RESERVE)
        self.main_context.data.set_floor(self._fg_ds_floor)
        self.dictionary.protect_current_prefix_from_numeric_rollback()
        if native_extension is not None:
            from simulator.native_execution import NativeExecutor

            self._native_execution = NativeExecutor(
                self, native_extension, admit_core=install_core_words,
            )
            if self._native_execution is not None:
                self.scalar_float._native_execute = (
                    self._native_execution.extension.scalar_fp_execute
                )
                if type(self.sha3) is HostedSHA3Service:
                    self.sha3.bind_native_permutation(
                        self._native_execution.extension.keccak_f1600
                    )
                if type(self.tile) is HostedTileService:
                    self.tile.bind_native_values(
                        self._native_execution.extension.tile_execute_values,
                        guard_factory=self._native_execution.extension.TileIdentityGuard,
                    )
        for service in self.storage_units:
            service.claim()
            # The engine's disk words move data through the memory of the
            # runtime that owns the service.
            service.bind_memory(self.memory)
        if num_full > 1 or clusters > 0:
            self._cores = HostedCores(
                self,
                full_cores=num_full,
                clusters=clusters,
                quantum=turn_quantum_steps,
                parallel_lanes=resolved_parallel_lanes,
            )

    @property
    def spinlocks(self):
        """The hardware spinlock bank. SPIN@ and SPIN!, the disk words, the
        checked SHA-3 service's lock 8 and the bank's MMIO window at 0x600
        all take their locks from it."""

        return self._spinlocks

    @spinlocks.setter
    def spinlocks(self, bank) -> None:
        self._spinlocks = bank
        if type(self.sha3) is HostedSHA3Service:
            self.sha3.bind_lock_bank(bank)
        table = self.memory.mmio.table
        if table.name_at(_SPINLOCK_OFFSET) == "spinlocks":
            table.replace("spinlocks", bank)
        else:
            table.attach(
                "spinlocks", bank, ((_SPINLOCK_OFFSET, _SPINLOCK_LIMIT),),
            )

    @property
    def active_core(self) -> int:
        """The core whose turn runs: the core COREID reads and services
        take as their requester."""

        cores = self._cores
        return 0 if cores is None else cores.active

    @property
    def cores(self) -> HostedCores | None:
        """The full cores' rounds, or None on a one-core machine."""

        return self._cores

    @property
    def execution_backend(self) -> str:
        return "native" if self._native_execution is not None else "python"

    @property
    def native_execution_stats(self) -> dict[str, object]:
        """Report native work without changing semantic diagnostic counters."""

        if self._native_execution is None:
            return {"entries": 0, "semantic_steps": 0, "plans": 0}
        return self._native_execution.stats()

    def install_colon_accelerator(
        self,
        word: Word,
        *,
        applicable: ColonAcceleratorPredicate,
        callback: ColonAcceleratorCallback,
    ) -> None:
        """Overlay one exact live colon word without changing its dictionary.

        This is a simulator-internal optimization seam.  The caller must
        validate the source definition before installation.  Dispatch retains
        the exact :class:`Word` identity as well as its XT, so rollback and
        later XT reuse cannot apply an old accelerator to a new definition.
        """

        self._require_session_owner_access("install a colon accelerator")
        self._require_no_suspension("install a colon accelerator")
        if self._active_dispatches or self._active_input_states:
            raise ExecutionError(
                "cannot install a colon accelerator during semantic execution"
            )
        if not isinstance(word, Word):
            raise TypeError("accelerated word must be a Word")
        if not isinstance(word.implementation, ColonDefinition):
            raise ValueError("only a colon definition can be accelerated")
        try:
            live = self.dictionary.resolve(word.xt)
        except KeyError:
            live = None
        if live is not word:
            raise ValueError("accelerated word is not the exact live definition")
        if not callable(applicable) or not callable(callback):
            raise TypeError("colon accelerator hooks must be callable")
        self._colon_accelerators[word.xt] = _ColonAccelerator(
            word=word,
            applicable=applicable,
            callback=callback,
        )
        if self._native_execution is not None:
            self._native_execution.invalidate()

    @property
    def provided_modules(self) -> frozenset[bytes]:
        return frozenset(self._provided)

    def revoke_provided_module(self, module_id: bytes) -> None:
        """Discard one provisional bootstrap publication after load failure.

        This narrow host seam exists because source commonly executes
        ``PROVIDED`` before a later dependency.  The pre-KDOS loader must be
        able to roll back only the failed outer publication while retaining
        dependencies that completed successfully.  KDOS later shadows both
        source words with its ordinary registry implementation.
        """

        self._require_session_owner_access("revoke a provided module")
        if not isinstance(module_id, bytes):
            raise TypeError("module ID must be bytes")
        if not module_id:
            raise ValueError("module ID must not be empty")
        self._provided.discard(module_id)

    @property
    def numeric_base(self) -> int:
        """Current unsigned cell used by the BIOS-compatible number parser."""

        if self._numeric_base_address is None:
            return self._bootstrap_numeric_base
        return self._numeric_base_cell.read()

    @property
    def dictionary_base(self) -> int:
        """Return the active BIOS user-dictionary base, or zero when off."""

        return self._dictionary_base

    @property
    def dictionary_limit(self) -> int:
        """Return the active BIOS user-dictionary limit, or zero when off."""

        return self._dictionary_limit

    @property
    def dictionary_fault_xt(self) -> int:
        """Return the raw callback installed through ``DICT-FAULT-XT!``."""

        return self._dictionary_fault_xt

    @property
    def fault_xt(self) -> int:
        """Return the raw callback installed through ``FAULT-XT!``."""

        return self._fault_xt

    @property
    def quit_xt(self) -> int:
        """Return the raw callback installed through ``QUIT-XT!``."""

        return self._quit_xt

    @property
    def privilege_level(self) -> int:
        """Return the retired hardware privilege level, always supervisor."""

        return 0

    @property
    def mpu_base(self) -> int:
        """Return the inert guest-visible MPU lower-bound register."""

        return self._mpu_base

    @property
    def mpu_limit(self) -> int:
        """Return the inert guest-visible MPU exclusive-limit register."""

        return self._mpu_limit

    @property
    def dictionary_index_state(self) -> DictionaryIndexState:
        """Return stable diagnostics for the caller-backed BIOS index."""

        return self.dictionary_index.state

    @property
    def uart_input(self) -> bytes:
        """Return an immutable snapshot of bytes waiting at the hosted UART."""

        return bytes(self._uart_input)

    @property
    def uart_input_available(self) -> bool:
        """Whether at least one byte is waiting in the hosted UART RX FIFO."""

        return bool(self._uart_input)

    @property
    def idle_deadline_ms(self) -> int | None:
        """Return the ``MS@`` deadline of a blocked IDLE-UNTIL, if any: on a
        machine with several cores, the earliest of the sleeping cores'."""

        cores = self._cores
        if cores is not None:
            return cores.earliest_deadline()
        return self._idle_deadline_ms

    @property
    def idle_wake_due(self) -> bool:
        """Whether a dispatch blocked at IDL may resume: input is waiting, an
        IPI request is pending, or its IDLE-UNTIL deadline has passed. On a
        machine with several cores, whether any core would run."""

        cores = self._cores
        if cores is not None:
            return cores.wake_due()
        if self._uart_input:
            return True
        if self.memory.mmio.mailbox.table.any_pending(0):
            return True
        deadline = self._idle_deadline_ms
        return deadline is not None and self.rtc.uptime_ms >= deadline

    @property
    def idle_wake_delay_s(self) -> float | None:
        """Seconds until a blocked IDLE-UNTIL deadline, or None."""

        deadline = self.idle_deadline_ms
        if deadline is None:
            return None
        return max(deadline - self.rtc.uptime_ms, 0) / 1000

    @property
    def uart_input_pending(self) -> int:
        """Return the number of bytes waiting in the hosted UART RX FIFO,
        with those that reach it at the end of the round under way."""

        return len(self._uart_input) + len(self._uart_staged)

    def inject_uart_input(self, payload: bytes) -> None:
        """Append one validated byte string to the hosted UART RX FIFO."""

        with self._session_owner_lock:
            self._require_unowned_host_access("inject UART input")
            self._append_uart_input(payload)

    def _append_uart_input(self, payload: bytes) -> None:
        if not isinstance(payload, bytes):
            raise TypeError("UART input payload must be bytes")
        cores = self._cores
        if cores is not None and cores.round_open:
            self._uart_staged.extend(payload)
        else:
            self._uart_input.extend(payload)

    def _admit_staged_uart_input(self) -> None:
        """A round has ended: the input the host gave during it reaches the
        RX FIFO."""

        if self._uart_staged:
            self._uart_input.extend(self._uart_staged)
            self._uart_staged.clear()

    def _session_inject_uart_input(self, token: object, payload: bytes) -> None:
        """Append UART input for the exact owning session backend."""

        with self._session_owner_lock:
            self._require_session_owner_token(token)
            self._append_uart_input(payload)

    def discard_uart_input_tail(self, count: int) -> None:
        """Discard exactly ``count`` most-recently queued UART RX bytes."""

        with self._session_owner_lock:
            self._require_unowned_host_access("discard UART input")
            self._discard_uart_input_tail(count)

    def _discard_uart_input_tail(self, count: int) -> None:
        if isinstance(count, bool) or not isinstance(count, int):
            raise TypeError("UART input discard count must be an integer")
        if count < 0:
            raise ValueError("UART input discard count must not be negative")
        if count > len(self._uart_input) + len(self._uart_staged):
            raise ValueError("UART input discard count exceeds pending input")
        staged = min(count, len(self._uart_staged))
        if staged:
            del self._uart_staged[-staged:]
        for _ in range(count - staged):
            self._uart_input.pop()

    def _session_discard_uart_input_tail(
        self,
        token: object,
        count: int,
    ) -> None:
        """Discard an RX suffix for the exact owning session backend."""

        with self._session_owner_lock:
            self._require_session_owner_token(token)
            self._discard_uart_input_tail(count)

    def _take_uart_input_byte(self) -> int | None:
        """Consume one queued UART byte, or report that RX remains empty."""

        if not self._uart_input:
            return None
        return self._uart_input.popleft()

    @property
    def uart_output(self) -> bytes:
        """Return an immutable snapshot of bytes written to the hosted UART."""

        return bytes(self._uart_output)

    def write_uart_bytes(self, payload: bytes) -> None:
        """Append one validated byte string to the hosted UART stream."""

        with self._session_owner_lock:
            self._require_session_owner_access("write UART output")
            if not isinstance(payload, bytes):
                raise TypeError("UART output payload must be bytes")
            if self._out_cap_active:
                rem = self._out_cap_max - self._out_cap_len
                if rem > 0 and payload:
                    chunk = payload[:rem]
                    self.memory.write_bytes(
                        self._out_cap_buf + self._out_cap_len, chunk
                    )
                    self._out_cap_len += len(chunk)
                return
            self._uart_output.extend(payload)

    def bios_out_capture_start(self, context: ExecutionContext) -> None:
        """Execute ``OUT-CAPTURE-START ( buf cap -- )``."""

        with self._session_owner_lock:
            self._require_session_owner_access("start output capture")
            cap = context.data.pop()
            buf = context.data.pop()
            if buf == 0 or cap == 0 or (cap & (1 << 63)):
                self._out_cap_active = False
                return
            self._out_cap_buf = buf
            self._out_cap_max = cap
            self._out_cap_len = 0
            self._out_cap_active = True

    def bios_out_capture_end(self, context: ExecutionContext) -> None:
        """Execute ``OUT-CAPTURE-END ( -- len )``."""

        with self._session_owner_lock:
            self._require_session_owner_access("end output capture")
            self._out_cap_active = False
            context.data.push(self._out_cap_len)

    def bios_token_rec_start(self, context: ExecutionContext) -> None:
        """Execute ``TOKEN-REC-START ( buf cap -- )``."""

        with self._session_owner_lock:
            self._require_session_owner_access("start token recording")
            self.require_core0("the token recorder")
            evaluator = self._require_bios_evaluator()
            cap = context.data.pop()
            buf = context.data.pop()
            if buf == 0 or cap == 0 or (cap & (1 << 63)):
                self._guest_tokrec = None
                return
            self._guest_tokrec = _GuestTokenRecorder(
                buf=buf,
                cap=cap,
                depth=len(evaluator.frames) + 1,
                unlinks=self._dictionary_unlinks,
            )

    def bios_token_rec_end(self, context: ExecutionContext) -> None:
        """Execute ``TOKEN-REC-END ( -- log-len flags )``."""

        with self._session_owner_lock:
            self._require_session_owner_access("end token recording")
            self.require_core0("the token recorder")
            rec = self._guest_tokrec
            self._guest_tokrec = None
            if rec is None:
                context.data.push(0)
                context.data.push(0)
                return
            flags = 1 if rec.overflow else 0
            if self._dictionary_unlinks != rec.unlinks:
                flags |= 2
            context.data.push(rec.pos)
            context.data.push(flags)

    def flush_uart_output(self) -> None:
        """Complete the hosted UART's current output publication.

        Hosted writes enter the runtime-owned byte stream synchronously, so
        there is no lower FIFO or shifter to wait for. Keeping an explicit
        operation preserves the source-visible ``TX-FLUSH`` boundary for a
        later transport adapter without inventing machine timing here.
        """

        with self._session_owner_lock:
            self._require_session_owner_access("flush UART output")

    def drain_uart_output(self) -> bytes:
        """Return all pending UART bytes and clear the runtime-owned buffer."""

        with self._session_owner_lock:
            self._require_unowned_host_access("drain UART output")
            return self._drain_uart_output()

    def _drain_uart_output(self) -> bytes:
        payload = bytes(self._uart_output)
        self._uart_output.clear()
        return payload

    def _session_drain_uart_output(self, token: object) -> bytes:
        """Drain UART output for the exact owning session backend."""

        with self._session_owner_lock:
            self._require_session_owner_token(token)
            return self._drain_uart_output()

    def _claim_session_owner(
        self,
        token: object,
        *,
        terminal_geometry: HostedTerminalGeometryState | None = None,
    ) -> None:
        """Grant one backend exclusive public UART and dispatch ownership."""

        with self._session_owner_lock:
            if token is None:
                raise TypeError("session owner token must not be None")
            if terminal_geometry is not None and not isinstance(
                terminal_geometry,
                HostedTerminalGeometryState,
            ):
                raise TypeError(
                    "terminal_geometry must be HostedTerminalGeometryState or None"
                )
            if self._session_owner_token is not None:
                raise ExecutionError("hosted runtime already has a session owner")
            if (
                self._active_dispatches
                or self._active_input_states
                or self._suspended_execution is not None
            ):
                raise ExecutionError(
                    "cannot acquire session ownership during semantic execution"
                )
            self._session_owner_token = token
            self._session_terminal_geometry = terminal_geometry

    def _release_session_owner(self, token: object) -> None:
        """Release the exact backend's exclusive runtime ownership."""

        with self._session_owner_lock:
            self._require_session_owner_token(token)
            if self._session_owner_thread is not None:
                raise ExecutionError("cannot release an active session boundary")
            if self._suspended_execution is not None:
                raise ExecutionError(
                    "cannot release a suspended semantic dispatch"
                )
            terminal_geometry = self._session_terminal_geometry
            if terminal_geometry is not None:
                self._legacy_terminal_geometry.restore(
                    terminal_geometry.snapshot()
                )
            self._session_terminal_geometry = None
            self._session_owner_token = None

    def _active_terminal_geometry_locked(self) -> HostedTerminalGeometryState:
        geometry = self._session_terminal_geometry
        return self._legacy_terminal_geometry if geometry is None else geometry

    def terminal_columns(self) -> int:
        """Return the public BIOS column count for the active owner boundary."""

        with self._session_owner_lock:
            self._require_session_owner_access("read terminal columns")
            return self._active_terminal_geometry_locked().snapshot().cols

    def terminal_rows(self) -> int:
        """Return the public BIOS row count for the active owner boundary."""

        with self._session_owner_lock:
            self._require_session_owner_access("read terminal rows")
            return self._active_terminal_geometry_locked().snapshot().rows

    def terminal_size(self) -> tuple[int, int]:
        """Return one coherent public BIOS terminal-dimension snapshot."""

        with self._session_owner_lock:
            self._require_session_owner_access("read terminal size")
            snapshot = self._active_terminal_geometry_locked().snapshot()
            return snapshot.cols, snapshot.rows

    def consume_terminal_resized(self) -> bool:
        """Return and clear the public BIOS resize flag for the active owner."""

        with self._session_owner_lock:
            self._require_session_owner_access("read terminal resize state")
            return self._active_terminal_geometry_locked().consume_resized()

    def consume_terminal_resize_denied(self) -> bool:
        """Return and clear the public BIOS request-denied flag."""

        with self._session_owner_lock:
            self._require_session_owner_access(
                "read terminal resize-denied state"
            )
            return self._active_terminal_geometry_locked().consume_resize_denied()

    def request_terminal_resize(self, cols: int, rows: int) -> None:
        """Publish one asynchronous guest resize request to the active host."""

        with self._session_owner_lock:
            self._require_session_owner_access("request a terminal resize")
            self._active_terminal_geometry_locked().request_resize(cols, rows)

    def set_terminal_geometry(self, cols: int, rows: int) -> None:
        """Set fixed legacy geometry while no session backend owns the runtime."""

        with self._session_owner_lock:
            self._require_unowned_host_access("set terminal geometry")
            self._legacy_terminal_geometry.apply(cols, rows)

    @contextmanager
    def _session_owner_scope(self, token: object) -> Iterator[None]:
        """Admit public runtime effects for one backend-owned boundary."""

        with self._session_owner_lock:
            self._require_session_owner_token(token)
            if self._session_owner_thread is not None:
                raise ExecutionError("a runtime session boundary is already active")
            thread_id = threading.get_ident()
            self._session_owner_thread = thread_id
        try:
            yield
        finally:
            with self._session_owner_lock:
                if self._session_owner_thread != thread_id:
                    raise AssertionError(
                        "runtime session boundary ownership changed"
                    )
                self._session_owner_thread = None

    def _require_session_owner_token(self, token: object) -> None:
        with self._session_owner_lock:
            if self._session_owner_token is not token:
                raise ExecutionError(
                    "runtime session owner token is stale or foreign"
                )

    def _require_session_owner_access(self, operation: str) -> None:
        with self._session_owner_lock:
            if (
                self._session_owner_token is not None
                and self._session_owner_thread != threading.get_ident()
            ):
                raise ExecutionError(
                    f"cannot {operation} outside the owning session boundary"
                )

    def _require_unowned_host_access(self, operation: str) -> None:
        """Reject host-side FIFO ownership bypass during an owned session."""

        with self._session_owner_lock:
            if self._session_owner_token is not None:
                raise ExecutionError(
                    f"cannot {operation} outside the owning session boundary"
                )

    def set_numeric_base(self, base: int) -> None:
        """Set the source number base as a wrapped guest cell.

        The BIOS exposes ``BASE`` as a mutable cell and does not constrain its
        contents.  A core-less runtime retains a bootstrap value; the ordinary
        semantic BIOS binds this method to the live guest cell.
        """

        self._require_session_owner_access("change the numeric base")
        value = u64(base)
        if self._numeric_base_address is None:
            self._bootstrap_numeric_base = value
        else:
            self._numeric_base_cell.write(value)

    def set_mpu_base(self, base: int) -> None:
        """Store one wrapped cell in the non-enforcing MPU base register."""

        self._require_session_owner_access("change the MPU base")
        self._mpu_base = u64(base)

    def set_mpu_limit(self, limit: int) -> None:
        """Store one wrapped cell in the non-enforcing MPU limit register."""

        self._require_session_owner_access("change the MPU limit")
        self._mpu_limit = u64(limit)

    def bind_numeric_base_address(self, address: int) -> None:
        """Bind numeric parsing and printers to the semantic BIOS BASE cell."""

        self._require_session_owner_access("bind the numeric base")
        if self._numeric_base_address is not None:
            raise RuntimeError("numeric BASE is already bound")
        self.memory.write64(address, self._bootstrap_numeric_base)
        self._numeric_base_address = address
        self._numeric_base_cell = GuestCell(self.memory, address)

    def bind_bios_evaluator(
        self,
        *,
        status_address: int,
        line_address: int,
        column_address: int,
        depth_address: int,
        throw_address: int,
        token_address: int,
    ) -> None:
        """Bind the runtime-owned evaluator to its protected BIOS storage."""

        self._require_session_owner_access("bind the BIOS evaluator")
        if self._bios_evaluator is not None:
            raise RuntimeError("semantic BIOS evaluator is already bound")
        cell_addresses = (
            status_address,
            line_address,
            column_address,
            depth_address,
            throw_address,
        )
        if any(
            not isinstance(address, int) or not 0 <= address <= MASK64
            for address in (*cell_addresses, token_address)
        ):
            raise ValueError("evaluator storage addresses must be uint64 values")
        if len(set(cell_addresses)) != len(cell_addresses):
            raise ValueError("evaluator diagnostic cells must not alias")
        if token_address > MASK64 - (_BIOS_EVAL_TOKEN_CAPACITY - 1):
            raise ValueError("evaluator token buffer wraps uint64")

        for address in cell_addresses:
            self.memory.write64(address, 0)
        self.memory.fill(token_address, _BIOS_EVAL_TOKEN_CAPACITY, 0)
        self._bios_evaluator = _BiosEvaluatorState(
            status_address=status_address,
            line_address=line_address,
            column_address=column_address,
            depth_address=depth_address,
            throw_address=throw_address,
            token_address=token_address,
            status_cell=GuestCell(self.memory, status_address),
            line_cell=GuestCell(self.memory, line_address),
            column_cell=GuestCell(self.memory, column_address),
            depth_cell=GuestCell(self.memory, depth_address),
            throw_cell=GuestCell(self.memory, throw_address),
        )

    def bios_evaluate(self, context: ExecutionContext) -> None:
        """Execute the legacy guest ``EVALUATE ( addr len -- )`` ABI."""

        with self._session_owner_lock:
            self._require_session_owner_access("run the BIOS evaluator")
            if not isinstance(context, ExecutionContext):
                raise TypeError("context must be an ExecutionContext")
            self.require_core0("the evaluator")
            evaluator = self._require_bios_evaluator()
            try:
                self._bios_evaluate(evaluator, context)
            except (_GuestControlTransfer, _GuestFaultRequest):
                # Both paths have abandoned the Python input cursor while guest
                # control is still entitled to reconstruct logical EVALUATE depth.
                raise
            except BaseException:
                self._fail_closed_bios_evaluator(evaluator)
                raise

    def bios_evaluate_checked(self, context: ExecutionContext) -> None:
        """Run the early BIOS checked wrapper and append its sticky status."""

        self.bios_evaluate(context)
        evaluator = self._require_bios_evaluator()
        context.data.push(evaluator.status_cell.read())

    def bios_evaluate_finish(self, context: ExecutionContext) -> None:
        """Report whether the persistent guest compiler is completely idle."""

        self._require_session_owner_access("finish BIOS evaluation")
        if not isinstance(context, ExecutionContext):
            raise TypeError("context must be an ExecutionContext")
        evaluator = self._require_bios_evaluator()
        self._clear_bios_evaluator_diagnostics(evaluator)
        source_state = evaluator.compiler_state
        status = 4 if (
            source_state.compiler is not None
            or source_state.conditional_skip is not None
        ) else 0
        if status:
            evaluator.status_cell.write(status)
        if self.token_recorder is not None:
            self.token_recorder.finished(len(evaluator.frames), status)
        context.data.push(status)

    def bios_evaluator_reset(self) -> None:
        """Discard only persistent guest compiler bookkeeping."""

        self._require_session_owner_access("reset the BIOS evaluator")
        evaluator = self._require_bios_evaluator()
        compiler = evaluator.compiler_state.compiler
        evaluator.compiler_state.compiler = None
        evaluator.compiler_state.conditional_skip = None
        if compiler is not None and compiler.temporary:
            self._discard_temporary_compiler(compiler)

    def bios_evaluator_unwind(self, context: ExecutionContext) -> None:
        """Discard abandoned logical input frames down to one checkpoint."""

        self._require_session_owner_access("unwind BIOS evaluation")
        if not isinstance(context, ExecutionContext):
            raise TypeError("context must be an ExecutionContext")
        evaluator = self._require_bios_evaluator()
        target_cell = context.data.pop()
        if s64(target_cell) < 0:
            return
        depth = self._validated_bios_evaluator_depth(evaluator)
        if target_cell > depth:
            return
        del evaluator.frames[target_cell:]
        evaluator.depth_cell.write(target_cell)

    def bios_eval_status(self, context: ExecutionContext) -> None:
        """Push the mutable ``EVAL-STATUS`` diagnostic cell address."""

        self._require_session_owner_access("read BIOS evaluator status")
        context.data.push(self._require_bios_evaluator().status_address)

    def bios_eval_line(self, context: ExecutionContext) -> None:
        """Push the caller-owned one-based ``EVAL-LINE`` cell address."""

        self._require_session_owner_access("read BIOS evaluator line")
        context.data.push(self._require_bios_evaluator().line_address)

    def bios_eval_column(self, context: ExecutionContext) -> None:
        """Push the zero-based ``EVAL-COLUMN`` diagnostic cell address."""

        self._require_session_owner_access("read BIOS evaluator column")
        context.data.push(self._require_bios_evaluator().column_address)

    def bios_eval_depth(self, context: ExecutionContext) -> None:
        """Push the mutable logical ``EVAL-DEPTH`` cell address."""

        self._require_session_owner_access("read BIOS evaluator depth")
        context.data.push(self._require_bios_evaluator().depth_address)

    def bios_eval_throw(self, context: ExecutionContext) -> None:
        """Push the KDOS-owned ``EVAL-THROW`` diagnostic cell address."""

        self._require_session_owner_access("read BIOS evaluator throw")
        context.data.push(self._require_bios_evaluator().throw_address)

    def bios_eval_token(self, context: ExecutionContext) -> None:
        """Return the stable first-failure token buffer and current length."""

        self._require_session_owner_access("read the BIOS evaluator token")
        evaluator = self._require_bios_evaluator()
        context.data.push(evaluator.token_address)
        context.data.push(evaluator.token_length)

    def _bios_evaluate(
        self,
        evaluator: _BiosEvaluatorState,
        context: ExecutionContext,
    ) -> None:
        depth = self._validated_bios_evaluator_depth(evaluator)
        if depth == 0:
            self._clear_bios_evaluator_diagnostics(evaluator)

        if depth and evaluator.status_cell.read() != 0:
            context.data.pop()
            context.data.pop()
            return

        if depth >= _BIOS_EVALUATE_MAX_DEPTH:
            context.data.pop()
            context.data.pop()
            evaluator.status_cell.write(3)
            evaluator.column_cell.write(0)
            evaluator.token_length = 0
            self.write_uart_bytes(b"EVALUATE depth limit exceeded\n")
            return

        length = context.data.pop()
        address = context.data.pop()
        if length > _BIOS_EVALUATE_MAX_BYTES:
            evaluator.status_cell.write(2)
            evaluator.column_cell.write(0)
            evaluator.token_length = 0
            self.write_uart_bytes(b"EVALUATE input exceeds 255 bytes\n")
            return

        source = self.memory.read_bytes(address, length)
        cursor = SourceCursor(source, source_name="<EVALUATE>")
        frame = _BiosEvaluationFrame(context)
        evaluator.frames.append(frame)
        evaluator.depth_cell.write(len(evaluator.frames))
        meter, _starting_steps = self._meter_for_public_call(None)
        state = _EvaluationState(
            context,
            cursor,
            meter,
            _compiler_state=evaluator.compiler_state,
            bios_evaluator=True,
        )
        if self.token_recorder is not None:
            state.recording = self.token_recorder.line(
                address,
                length,
                depth,
                evaluator.line_cell.read(),
            )
        if (
            self._guest_tokrec is not None
            and len(evaluator.frames) == self._guest_tokrec.depth
        ):
            guest_tap = _GuestLineTap(
                self._guest_tokrec, evaluator.line_cell.read(), self
            )
            if state.recording is not None:
                state.recording = _TeeRecorder(state.recording, guest_tap)
            else:
                state.recording = guest_tap
        try:
            self._evaluate_line(state)
        except _UndefinedWord as error:
            self._capture_bios_undefined(evaluator, error)
            self._pop_bios_evaluator_frame(evaluator, frame)
        except (_GuestControlTransfer, _GuestFaultRequest):
            # The Python cursor is gone, but the native input frame would
            # remain abandoned until KDOS calls EVALUATOR-UNWIND.
            raise
        else:
            self._pop_bios_evaluator_frame(evaluator, frame)

    def boot_identity(self) -> int:
        """BIOS BOOT-ID: the identity of the BIOS this runtime stands for and
        of the file an image boot loaded first."""

        if self._boot_identity is None:
            from shared.boot_identity import boot_identity

            self._boot_identity = boot_identity(self.boot_file)
        return self._boot_identity

    def bios_token_replay(self, context: ExecutionContext) -> None:
        """Execute ``TOKEN-REPLAY ( rec-addr rec-len tab-addr tab-slots -- )``."""

        with self._session_owner_lock:
            self._require_session_owner_access("replay a token stream")
            if not isinstance(context, ExecutionContext):
                raise TypeError("context must be an ExecutionContext")
            self.require_core0("the token replayer")
            evaluator = self._require_bios_evaluator()
            try:
                self._bios_token_replay(evaluator, context)
            except (_GuestControlTransfer, _GuestFaultRequest):
                raise
            except BaseException:
                self._fail_closed_bios_evaluator(evaluator)
                raise

    def _bios_token_replay(
        self,
        evaluator: _BiosEvaluatorState,
        context: ExecutionContext,
    ) -> None:
        """Replay a recorded token stream; see ``w_token_replay`` in bios.asm.

        The stream is what the interpreter did with a source file.  Each
        found word and number goes through the same two methods a source
        token does, so the definitions that result are the source's.
        """

        depth = self._validated_bios_evaluator_depth(evaluator)
        if depth == 0:
            self._clear_bios_evaluator_diagnostics(evaluator)

        if depth and evaluator.status_cell.read() != 0:
            for _ in range(4):
                context.data.pop()
            return

        if depth >= _BIOS_EVALUATE_MAX_DEPTH:
            for _ in range(4):
                context.data.pop()
            evaluator.status_cell.write(3)
            evaluator.column_cell.write(0)
            evaluator.token_length = 0
            self.write_uart_bytes(b"EVALUATE depth limit exceeded\n")
            return

        slots = context.data.pop()
        table = context.data.pop()
        length = context.data.pop()
        address = context.data.pop()

        frame = _BiosEvaluationFrame(context)
        evaluator.frames.append(frame)
        evaluator.depth_cell.write(len(evaluator.frames))
        meter, _starting_steps = self._meter_for_public_call(None)
        empty = SourceCursor(b"", source_name="<TOKEN-REPLAY>")
        state = _EvaluationState(
            context,
            empty,
            meter,
            _compiler_state=evaluator.compiler_state,
            bios_evaluator=True,
        )

        self._active_input_states.append(state)
        try:
            self._run_token_stream(
                evaluator, state, empty, address, length, table, slots
            )
        except _UndefinedWord as error:
            self._capture_bios_undefined(evaluator, error)
            self._pop_bios_evaluator_frame(evaluator, frame)
        except (_GuestControlTransfer, _GuestFaultRequest):
            # As for EVALUATE: the input frame stays until KDOS unwinds it.
            raise
        else:
            self._pop_bios_evaluator_frame(evaluator, frame)
        finally:
            active = self._active_input_states.pop()
            if active is not state:
                raise AssertionError("active input cursor stack is corrupted")

    def _run_token_stream(
        self,
        evaluator: _BiosEvaluatorState,
        state: _EvaluationState,
        empty: SourceCursor,
        address: int,
        length: int,
        table: int,
        slots: int,
    ) -> None:
        """Run the records of one stream; returns when it ends or fails.

        ``_run_token_records`` is the replay.  Under the native backend the
        line walker evaluates the record lines it can take, and every other
        line, the stream's end and every failure stay with that loop
        (docs/simulator-native-evaluator.md).
        """

        if u64(address + length) < address:
            self._fail_token_stream(evaluator, 6)
            return
        records = bytes(self.memory.read_bytes(address, length))
        walker = self._token_walker()
        stream = _TokenStream(
            records,
            table,
            slots,
            self._dictionary_unlinks,
            [] if walker is None else walker.open(records, table, slots),
        )
        if walker is None:
            self._run_token_records(evaluator, state, empty, stream)
            return
        while True:
            walker.replay(stream, state, empty)
            if not self._run_token_records(
                evaluator, state, empty, stream, one_line=True
            ):
                return

    def _token_walker(self) -> Any:
        """The native line walker's binding to TOKEN-REPLAY, or None."""

        if not self._native_token_walker_sought:
            self._native_token_walker_sought = True
            from simulator.native_dictionary import NativeDictionary

            if isinstance(self.dictionary, NativeDictionary):
                from simulator.native_walker import NativeTokenWalker

                self._native_token_walker = NativeTokenWalker(self)
        return self._native_token_walker

    def _fail_token_stream(
        self,
        evaluator: _BiosEvaluatorState,
        status: int,
    ) -> None:
        """End a replay: the stream is malformed (6) or was recorded on
        another system (7)."""

        evaluator.status_cell.write(status)
        evaluator.column_cell.write(0)
        evaluator.token_length = 0
        self.write_uart_bytes(
            b"token stream is malformed\n"
            if status == 6
            else b"token stream does not match this system\n"
        )

    def _run_token_records(
        self,
        evaluator: _BiosEvaluatorState,
        state: _EvaluationState,
        empty: SourceCursor,
        stream: _TokenStream,
        *,
        one_line: bool = False,
    ) -> bool:
        """Replay STREAM's records from its place: to the stream's end, or
        with ONE_LINE to the next line record.  True when records remain.

        This loop alone judges a stream.  It ends a replay at END, with
        status 1 for a name that is not defined, 6 for a malformed stream and
        7 for one that does not match this system, and it alone checks the
        slot bounds, the skips against the record and the dictionary's unlink
        count.
        """

        def malformed() -> bool:
            self._fail_token_stream(evaluator, 6)
            return False

        def mismatch() -> bool:
            self._fail_token_stream(evaluator, 7)
            return False

        records = stream.records
        size = len(records)
        words = stream.words
        table = stream.table
        slots = stream.slots
        unlinks = stream.unlinks
        index = stream.index
        line = stream.line
        first = True
        try:
            while True:
                if index >= size:
                    return malformed()
                opcode = records[index]
                if one_line and not first and (opcode == 0xF6 or opcode == 0xF7):
                    return True
                first = False
                if opcode < 0xF0:
                    if index + 2 > size:
                        return malformed()
                    slot = (opcode << 8) | records[index + 1]
                    index += 2
                    if slot >= len(words):
                        return malformed()
                    word = words[slot]
                elif opcode == 0xF0:
                    if index + 2 > size:
                        return malformed()
                    count = records[index + 1]
                    limit = index + 2 + count
                    if count == 0 or limit > size:
                        return malformed()
                    name = records[index + 2 : limit]
                    index = limit
                    if len(words) >= slots:
                        return malformed()
                    try:
                        found = self.dictionary.find(name)
                    except ValueError:
                        found = None
                    if found is None:
                        raise _UndefinedWord(name, state.cursor.location)
                    self.memory.write64(
                        u64(table + len(words) * CELL_BYTES),
                        found.header_address,
                    )
                    words.append(found)
                    word = found
                elif opcode in _TOKEN_NUMBER_BYTES:
                    count = _TOKEN_NUMBER_BYTES[opcode]
                    limit = index + 1 + count
                    if limit > size:
                        return malformed()
                    value = int.from_bytes(
                        records[index + 1 : limit], "little", signed=True
                    )
                    index = limit
                    self._evaluate_found_number(u64(value), state)
                    continue
                elif opcode == 0xF5:
                    if index + 2 > size:
                        return malformed()
                    limit = index + 2 + records[index + 1]
                    if limit > size:
                        return malformed()
                    state.cursor = SourceCursor(
                        records[index + 2 : limit],
                        source_name="<TOKEN-REPLAY>",
                    )
                    index = limit
                    continue
                elif opcode == 0xF6:
                    index += 1
                    line += 1
                    evaluator.line_cell.write(line)
                    continue
                elif opcode == 0xF7:
                    if index + 3 > size:
                        return malformed()
                    line += int.from_bytes(records[index + 1 : index + 3], "little")
                    index += 3
                    evaluator.line_cell.write(line)
                    continue
                elif opcode == 0xF9:
                    index += 1
                    defined = self.dictionary.latest_word
                    if len(words) >= slots or defined is None:
                        return malformed()
                    self.memory.write64(
                        u64(table + len(words) * CELL_BYTES),
                        defined.header_address,
                    )
                    words.append(defined)
                    continue
                elif opcode == 0xFF:
                    return False
                elif opcode == 0xF8:
                    return mismatch()
                else:
                    return malformed()

                if not self._evaluate_found_word(word, state):
                    continue
                # The word ran.  Whatever input it was given is spent.
                state.cursor = empty
                if evaluator.status_cell.read() != 0:
                    return False
                if self._dictionary_unlinks != unlinks:
                    return mismatch()
                if state.conditional_skip is not None:
                    if index < size and records[index] == 0xF8:
                        index += 1
                        state.conditional_skip = None
                    else:
                        return mismatch()
        finally:
            stream.index = index
            stream.line = line

    def _capture_bios_undefined(
        self,
        evaluator: _BiosEvaluatorState,
        error: _UndefinedWord,
    ) -> None:
        token = error.token
        if len(token) > _BIOS_EVALUATE_MAX_BYTES:
            raise AssertionError("evaluator token exceeds its admitted input")
        evaluator.status_cell.write(1)
        evaluator.column_cell.write(error.location.column)
        self.memory.write_bytes(evaluator.token_address, token)
        evaluator.token_length = len(token)
        self.write_uart_bytes(token + b" ? (not found)\n")

    def _clear_bios_evaluator_diagnostics(
        self,
        evaluator: _BiosEvaluatorState,
    ) -> None:
        evaluator.status_cell.write(0)
        evaluator.column_cell.write(0)
        evaluator.throw_cell.write(0)
        evaluator.token_length = 0

    def _validated_bios_evaluator_depth(
        self,
        evaluator: _BiosEvaluatorState,
    ) -> int:
        depth = evaluator.depth_cell.read()
        if depth != len(evaluator.frames):
            self._fail_closed_bios_evaluator(evaluator)
            raise ExecutionError(
                "guest EVAL-DEPTH no longer matches hosted input frames"
            )
        return depth

    def _pop_bios_evaluator_frame(
        self,
        evaluator: _BiosEvaluatorState,
        frame: _BiosEvaluationFrame,
    ) -> None:
        if not evaluator.frames or evaluator.frames[-1] is not frame:
            self._fail_closed_bios_evaluator(evaluator)
            raise ExecutionError("hosted EVALUATE frame stack is corrupted")
        evaluator.frames.pop()
        evaluator.depth_cell.write(len(evaluator.frames))

    def _fail_closed_bios_evaluator(
        self,
        evaluator: _BiosEvaluatorState,
    ) -> None:
        evaluator.frames.clear()
        compiler = evaluator.compiler_state.compiler
        evaluator.compiler_state.compiler = None
        evaluator.compiler_state.conditional_skip = None
        if compiler is not None and compiler.temporary:
            self._discard_temporary_compiler(compiler)
        evaluator.depth_cell.write(0)

    def _fail_closed_active_bios_evaluator(self) -> None:
        if self.active_core != 0:
            # The BIOS evaluator is core 0's; a worker's failure leaves it.
            return
        evaluator = self._bios_evaluator
        if evaluator is not None and (
            evaluator.frames
            or evaluator.compiler_state.compiler is not None
            or evaluator.compiler_state.conditional_skip is not None
        ):
            self._fail_closed_bios_evaluator(evaluator)

    def _require_bios_evaluator(self) -> _BiosEvaluatorState:
        evaluator = self._bios_evaluator
        if evaluator is None:
            raise ExecutionError("semantic BIOS evaluator is not installed")
        return evaluator

    def guest_identity(self, context: ExecutionContext) -> GuestIdentity:
        """Return the checked BIOS caller identity for the initial profile."""

        if not isinstance(context, ExecutionContext):
            raise TypeError("context must be an ExecutionContext")
        # Every dispatch runs on the core whose turn it is, and on core 0 in
        # the task slot running there, 0 for the foreground.
        return self.active_core, self.task_id

    @property
    def task_id(self) -> int:
        """TASK-ID: the cooperative slot running on core 0, 0 for its
        foreground; other cores' are always 0."""

        return self.tasks.active if self.active_core == 0 else 0

    # -- the cores' signals and their limits ---------------------------------

    def _signal_pending(self) -> bool:
        """Whether a signal waits for the active core: its IPI line."""

        return self.memory.mmio.mailbox.table.any_pending(self.active_core)

    def _end_sleep(self) -> None:
        """A sleep in IDL ends. Core 0 takes every signal pending for it,
        as the BIOS's ``idle_until`` acknowledges every sender; a worker,
        whose interrupts are enabled again, takes them as its IPI handler
        does."""

        cores = self._cores
        core = self.active_core
        if cores is not None and core != 0:
            cores.take_signals(core)
            return
        table = self.memory.mmio.mailbox.table
        mask = table.pending_mask(core)
        while mask:
            low = mask & -mask
            table.acknowledge(core, low.bit_length() - 1)
            mask ^= low

    def ipi_send(self, message: int, target: int) -> bool:
        """``IPI-SEND``: the active core's mailbox word takes ``message``,
        and the core signals ``target``. Whether the mailbox took the
        signal."""

        mailbox = self.memory.mmio.mailbox
        source = self.active_core
        mailbox.set_data(source, u64(message))
        return bool(mailbox.send(source, target))

    def acquire_spinlock(self, lock_id: int) -> int:
        """Acquire a hardware spinlock as the active core: 0 when it is the
        core's, 1 while another core holds it, which ends the core's turn."""

        result = self.spinlocks.acquire(lock_id, self.active_core)
        if result != 0:
            self._turn_end_requested = True
        return result

    def acquire_spinlock_polled(self, lock_id: int) -> int:
        """Acquire a spinlock that a BIOS service polls for, as the disk
        words poll lock 2: 0 once the active core holds it. While another
        core holds it, a primitive called where the turn can end raises
        _RetryAtNextTurn, before it has consumed anything, so the turn ends
        and the call runs again at the core's next turn, up to the BIOS's
        LOCK_POLL_BOUND polls; elsewhere, and past the bound, 1, which the
        service reports as the BIOS's timeout."""

        result = self.acquire_spinlock(lock_id)
        polls = self._lock_polls
        core = self.active_core
        if result == 0:
            polls[core] = 0
            return 0
        if self._lock_retry_allowed and polls[core] < LOCK_POLL_BOUND:
            polls[core] += 1
            raise _RetryAtNextTurn
        polls[core] = 0
        return result

    def _core0_only(self, what: str) -> str | None:
        """Why ``what`` faults on the active core, or None on core 0.

        The compiler, the evaluator, dictionary growth and rollback, and
        terminal input are core 0's alone (KDOS's concurrency contract,
        decision 9 of docs/multicore-simulator-plan.md); a worker that
        reaches one takes the illegal-operation fault.
        """

        core = self.active_core
        if core == 0:
            return None
        return f"{what} runs on core 0 alone; core {core} reached it"

    def require_core0(self, what: str) -> None:
        """Raise the illegal-operation fault when a worker reaches ``what``."""

        reason = self._core0_only(what)
        if reason is not None:
            raise IllegalInstructionFault(reason)

    def _core0_only_fault(
        self,
        context: ExecutionContext,
        what: str,
    ) -> _GuestFaultRequest:
        fault = IllegalInstructionFault(self._core0_only(what) or what)
        return _GuestFaultRequest(
            self._fault_xt,
            context,
            str(fault),
            FaultAbort(fault.report_for(self.active_core), str(fault)),
            fault.throw_code,
        )

    def take_other_core_steps(self) -> int:
        """The semantic steps cores other than core 0 have run since the
        last call: the machine's work beyond the host dispatch's own."""

        cores = self._cores
        if cores is None:
            return 0
        steps, cores.other_steps = cores.other_steps, 0
        return steps

    def core_status(self, *, core0_steps: int | None = None) -> list[dict[str, object]]:
        """Each full core's state and semantic steps, for host diagnosis.

        On a one-core machine core 0 is awake while its dispatch can run,
        asleep in IDL, or idle with none; ``core0_steps`` gives its steps,
        which the runtime does not count apart there.
        """

        cores = self._cores
        if cores is not None:
            return cores.status()
        suspended = self._suspended_execution
        if suspended is None:
            state = "idle"
        elif suspended.cursor.host_yield:
            state = "awake"
        else:
            state = "asleep"
        return [{
            "core": 0,
            "state": state,
            "semantic_steps": core0_steps,
            "turns": None,
            "job": 0,
            "deadline_ms": self._idle_deadline_ms if state == "asleep" else None,
        }]

    def run_rounds(self, max_rounds: int | None = None) -> int:
        """Run the other cores while core 0 runs no dispatch, until none is
        awake or ``max_rounds`` have run, as the machine runs them while core
        0 waits at its prompt. Returns the rounds run; zero on a one-core
        machine."""

        with self._session_owner_lock:
            self._require_session_owner_access("run the cores")
            cores = self._cores
            if cores is None:
                return 0
            return self._step_chiplets(cores.run_rounds(max_rounds))

    def caller_span_status(
        self,
        context: ExecutionContext,
        address: int,
        length: int,
    ) -> int:
        """Qualify one complete caller-managed ordinary-memory span.

        Results are the protocol-neutral BIOS values: ``0`` for admitted,
        ``2`` for malformed/unmapped/cross-region ranges, and ``3`` for the
        protected Bank-0 prefix or live stack boundary.  As in BIOS, an empty
        span ignores its otherwise-unused address.
        """

        if not isinstance(context, ExecutionContext):
            raise TypeError("context must be an ExecutionContext")
        address = u64(address)
        length = u64(length)
        if length == 0:
            return 0
        if length & (1 << 63) or address == 0 or address & (1 << 63):
            return 2

        end = address + length
        if end > (1 << 64):
            return 2
        region = next(
            (
                candidate
                for candidate in self.memory.regions
                if candidate.base <= address and end <= candidate.limit
            ),
            None,
        )
        if region is None:
            return 2
        if region.kind is not AddressClass.BANK0:
            return 0

        if address < self.dictionary.numeric_rollback_floor:
            return 3
        stack = context.data if context.data.backed else self.main_context.data
        result_boundary = stack.pointer - CELL_BYTES
        if end > result_boundary:
            return 3
        return 0

    def set_dictionary_fault_xt(self, xt: int) -> None:
        """Install a raw guest callback, including zero to disable it."""

        self._require_session_owner_access("change the dictionary fault callback")
        self._require_no_suspension("change the dictionary fault callback")
        self._dictionary_fault_xt = u64(xt)

    def set_fault_xt(self, xt: int) -> None:
        """Install the instruction-fault callback, including zero to remove it."""

        self._require_session_owner_access("change the fault callback")
        self._require_no_suspension("change the fault callback")
        self._fault_xt = u64(xt)

    def set_quit_xt(self, xt: int) -> None:
        """Install the callback QUIT runs, including zero to remove it."""

        self._require_session_owner_access("change the QUIT callback")
        self._require_no_suspension("change the QUIT callback")
        self._quit_xt = u64(xt)

    def abort_task(self, context: ExecutionContext, message: str) -> NoReturn:
        """Perform the BIOS ``ABORT`` for one task and leave to the host.

        Native ABORT resets both stacks and enters QUIT.  QUIT runs the
        callback installed with ``QUIT-XT!`` before it takes the next line,
        and KDOS clears its exception-chain head there, so no CATCH frame's
        address outlives the stack that held it and the task goes on.  With
        no callback installed the dispatch boundaries fail the context
        closed, as before, when the aborted dispatch had observed ``RP@``.
        """

        context.data.set_reserve_active(False)
        context.returns.set_reserve_active(False)
        if context is self.main_context:
            self._out_cap_active = False
            self._guest_tokrec = None
            self._fg_rs_floor = self._fg_rs_floor_base
            if self.main_context.returns.backed:
                self.main_context.returns.set_floor(self._fg_rs_floor_base)
        context.data.clear()
        context.returns.clear()
        raise ForthAbort(
            message,
            origin_context=context,
            quit_callback_ran=self._run_quit_callback(context),
        )

    def quit_task(self, context: ExecutionContext) -> NoReturn:
        """Perform the BIOS ``QUIT`` for one task and leave to the host.

        As ``abort_task``, but the data stack stays, as QUIT keeps it: the
        line ends, the return stack is cleared and the ``QUIT-XT!``
        callback runs. In a task slot the slot ends with the line, and the
        foreground keeps the data stack it had when it paused, as the BIOS's
        QUIT gives it back; a worker's job ends.
        """

        context.data.set_reserve_active(False)
        context.returns.set_reserve_active(False)
        if context is self.main_context:
            self._out_cap_active = False
            self._guest_tokrec = None
            self._fg_rs_floor = self._fg_rs_floor_base
            if self.main_context.returns.backed:
                self.main_context.returns.set_floor(self._fg_rs_floor_base)
        context.returns.clear()
        raise ForthAbort(
            "Forth QUIT",
            origin_context=context,
            quit_callback_ran=self._run_quit_callback(context),
            keeps_data_stack=True,
        )

    def _run_quit_callback(self, context: ExecutionContext) -> bool:
        xt = self._quit_xt
        if xt == 0 or not context.reusable:
            return False
        if any(running is context for running in self._quit_callback_contexts):
            # The callback itself aborted.  The BIOS would run it again
            # without end; here the abort leaves without a second run.
            return False
        try:
            word = self._resolve_dispatch_word(xt)
        except KeyError:
            raise ExecutionError(
                f"QUIT callback is not a live execution token: 0x{xt:016x}"
            ) from None
        meter = next(
            (
                frame.meter
                for frame in reversed(self._active_dispatches)
                if frame.context is context
            ),
            None,
        )
        if meter is None:
            meter = next(
                (
                    state.meter
                    for state in reversed(self._active_input_states)
                    if state.context is context
                ),
                None,
            )
        if meter is None:
            meter = _StepMeter(None, self._account_semantic_step)
        self._quit_callback_contexts.append(context)
        try:
            self._execute_guarded(word, context, meter)
        finally:
            self._quit_callback_contexts.pop()
        return True

    def configure_dictionary_bounds(
        self,
        base: int,
        limit: int,
        context: ExecutionContext,
    ) -> None:
        """Install one checked inclusive/exclusive external dictionary zone."""

        self._require_session_owner_access("change dictionary bounds")
        self._require_no_suspension("change dictionary bounds")
        base = u64(base)
        limit = u64(limit)
        if base == 0 and limit == 0:
            self.disable_dictionary_bounds()
            return

        advertised_base = self.memory.read64(
            MMIO_BASE + SYSINFO_EXTERNAL_BASE
        )
        advertised_size = self.memory.read64(
            MMIO_BASE + SYSINFO_EXTERNAL_SIZE
        )
        advertised_end = advertised_base + advertised_size
        valid = (
            base != 0
            and limit > base
            and advertised_size != 0
            and advertised_end <= MASK64
            and advertised_end > advertised_base
            and base >= advertised_base
            and limit <= advertised_end
            and self._external is not None
            and self._external.base == advertised_base
            and self._external.limit == advertised_end
        )
        if not valid:
            self._request_dictionary_fault(
                context,
                "invalid external dictionary bounds",
            )

        # Limit is the active marker in BIOS.  Disable it before changing the
        # selected physical zone or base, then publish the complete new pair.
        self._dictionary_limit = 0
        active_floor, active_limit = self.dictionary.active_zone
        operating_in_external = (
            self._external is not None
            and self._external.base <= active_floor
            and active_limit <= self._external.limit
        )
        if operating_in_external and base <= self.dictionary.here <= limit:
            self.dictionary.move_here(
                self.dictionary.here,
                floor=base,
                limit=limit,
            )
        self._dictionary_base = base
        self._dictionary_limit = limit

    def disable_dictionary_bounds(self) -> None:
        """Restore guarded Bank-0 dictionary allocation without moving HERE."""

        self._require_session_owner_access("disable dictionary bounds")
        self._require_no_suspension("disable dictionary bounds")
        self._dictionary_limit = 0
        self._dictionary_base = 0

    def configure_dictionary_index(self, base: int, slots: int) -> int:
        """Install, rebuild, or disable the caller-backed BIOS index."""

        self._require_session_owner_access("reconfigure the dictionary index")
        self._require_no_suspension("reconfigure the dictionary index")
        return self.dictionary_index.configure(base, slots)

    def arm_dictionary_index_notification(self, count: int, xt: int) -> None:
        """Implement ``DICT-INDEX-NOTIFY!``; an xt of zero disarms."""

        self._require_session_owner_access("arm the dictionary index notification")
        self.dictionary_index.arm_notification(count, xt)

    def take_dictionary_index_notification(self) -> int:
        """Disarm and return the notification xt when it is due, else zero."""

        return self.dictionary_index.take_notification()

    def _dictionary_context(
        self,
        context: ExecutionContext | None = None,
    ) -> ExecutionContext:
        if context is not None:
            return context
        if self._active_dispatches:
            return self._active_dispatches[-1].context
        if self._active_input_states:
            return self._active_input_states[-1].context
        return self.main_context

    def _has_active_dispatch(self, context: ExecutionContext) -> bool:
        return any(
            frame.context is context for frame in self._active_dispatches
        )

    def _has_active_guest_transfer_target(
        self,
        transfer: _GuestControlTransfer,
    ) -> bool:
        """Whether an internal transfer can still reach its exact guest root."""

        return any(
            frame.context is transfer.context
            and frame.root_id == transfer.root_id
            for frame in self._active_dispatches
        )

    def _has_active_evaluation(self, context: ExecutionContext) -> bool:
        return any(
            state.context is context for state in self._active_input_states
        )

    def _input_allows_detach(self) -> bool:
        """Whether no evaluation waits beneath the outer dispatch with a
        Python continuation that a detached cursor would strand. The one
        exception is the host's evaluation on a machine with several cores,
        whose words run in rounds that keep the dispatch they detach
        (``HostedCores.run_word``)."""

        states = self._active_input_states
        return not states or (len(states) == 1 and states[0].rounds)

    def _has_older_dispatch(self, context: ExecutionContext) -> bool:
        if not self._active_dispatches:
            return False
        current = self._active_dispatches[-1]
        if current.context is not context:
            raise AssertionError("semantic dispatch context stack is corrupted")
        return any(
            frame.context is context for frame in self._active_dispatches[:-1]
        )

    def _allocate_dispatch_root_id(self) -> int:
        root_id = self._next_dispatch_root_id
        self._next_dispatch_root_id += 1
        if root_id > MASK64:
            raise ExecutionError("semantic dispatch identity space exhausted")
        return root_id

    def _allocate_suspension_handle(self) -> ExecutionSuspension:
        sequence = self._next_suspension_sequence
        self._next_suspension_sequence += 1
        if sequence > MASK64:
            raise ExecutionError("semantic suspension identity space exhausted")
        return ExecutionSuspension(sequence, self._runtime_token)

    def _require_no_suspension(self, operation: str) -> None:
        suspended = self._suspended_execution
        if suspended is not None:
            raise ExecutionError(
                f"cannot {operation} while dispatch "
                f"{suspended.handle.sequence} is suspended"
            )

    def _require_suspension(
        self,
        handle: ExecutionSuspension,
    ) -> _SuspendedExecution:
        if not isinstance(handle, ExecutionSuspension):
            raise TypeError("suspension must be an ExecutionSuspension")
        if handle._runtime_token is not self._runtime_token:
            raise ExecutionError("suspension belongs to a different runtime")
        suspended = self._suspended_execution
        if suspended is None or suspended.handle is not handle:
            raise ExecutionError("suspension is stale or already consumed")
        return suspended

    def _request_dictionary_fault(
        self,
        context: ExecutionContext,
        reason: str,
    ) -> NoReturn:
        raise _GuestFaultRequest(
            self._dictionary_fault_xt,
            context,
            reason,
            _DICTIONARY_FAULT_ABORT,
        )

    def refuse_undefined_name(
        self,
        name: bytes,
        context: ExecutionContext,
    ) -> NoReturn:
        """Refuse a name ``'`` or ``[']`` met that the dictionary does not
        hold, or no name at all, as the BIOS does.

        The undefined-word message comes first; the error then takes the
        fault path with -13, the standard code for an undefined word: the
        ``FAULT-XT!`` callback receives it, and with none, or when it
        returns, the task aborts with clean stacks.
        """

        self.write_uart_bytes(bytes(name) + b" ? (not found)\n")
        reason = f"unknown word {bytes(name)!r}"
        raise _GuestFaultRequest(
            self._fault_xt,
            context,
            reason,
            FaultAbort(b"", reason),
            -13,
        )

    @property
    def stack_fault_base(self) -> int:
        """Guest Bank-0 address of the BIOS per-core stack-fault record table."""

        return self._stack_fault_record_address

    def set_stack_floor(self, address: int) -> None:
        """Implement BIOS ``STACK-FLOOR! ( addr -- )`` on the foreground record."""

        floor = u64(address)
        self._fg_ds_floor = floor
        if self.main_context.data.backed:
            self.main_context.data.set_floor(floor)

    def set_foreground_return_floor(self, address: int) -> int:
        """Set core 0 foreground RS_FLOOR (used by FSLOAD); returns previous value."""

        previous = self._fg_rs_floor
        floor = u64(address)
        self._fg_rs_floor = floor
        if self.main_context.returns.backed:
            self.main_context.returns.set_floor(floor)
        return previous

    def stack_bounds(self, context: ExecutionContext) -> tuple[int, int, int, int]:
        """Implement BIOS ``STACK-BOUNDS@ ( -- ds-floor ds-top rs-floor rs-top )``."""

        if context is self.main_context:
            ds_floor = self._fg_ds_floor
            rs_floor = self._fg_rs_floor
        else:
            ds_floor = context.data.reported_floor if context.data.backed else 0
            rs_floor = context.returns.reported_floor if context.returns.backed else 0
        ds_top = context.data.empty_pointer if context.data.backed else MASK64
        rs_top = context.returns.empty_pointer if context.returns.backed else MASK64
        return ds_floor, ds_top, rs_floor, rs_top

    def stack_fault_records(self) -> tuple[dict[str, int], ...]:
        """Read the guest Bank-0 per-full-core stack-fault record table."""

        base = self._stack_fault_record_address
        if not base:
            return ()
        num_full = self.memory.read64(base)
        records: list[dict[str, int]] = []
        for core in range(num_full):
            entry = base + 8 + core * 32
            records.append(
                {
                    "core": core,
                    "count": int(self.memory.read64(entry)),
                    "first_code": int(self.memory.read64(entry + 8)),
                    "first_addr": int(self.memory.read64(entry + 16)),
                    "first_pc": int(self.memory.read64(entry + 24)),
                }
            )
        return tuple(records)

    def stack_peak_depths(self) -> dict[str, object]:
        """Host-only diagnostic: peak DS/RS cell depths per execution context."""

        fg_ds = self.main_context.data
        fg_rs = self.main_context.returns
        fg_info: dict[str, int] = {
            "ds_peak_cells": fg_ds.peak_depth,
            "rs_peak_cells": fg_rs.peak_depth,
        }
        if fg_ds.backed:
            fg_info["ds_min_pointer"] = fg_ds.min_pointer
            fg_info["ds_floor"] = self._fg_ds_floor
            fg_info["ds_top"] = fg_ds.empty_pointer
            fg_info["ds_headroom_cells"] = max(
                0, (fg_ds.min_pointer - fg_ds.floor) // CELL_BYTES
            )
        if fg_rs.backed:
            fg_info["rs_min_pointer"] = fg_rs.min_pointer
            fg_info["rs_floor"] = self._fg_rs_floor
            fg_info["rs_top"] = fg_rs.empty_pointer
            fg_info["rs_headroom_cells"] = max(
                0, (fg_rs.min_pointer - fg_rs.floor) // CELL_BYTES
            )
        return {
            "core0_foreground": fg_info,
            "slots": self.tasks.peak_depths(),
            "workers": {} if self._cores is None else self._cores.peak_depths(),
        }

    def _record_stack_fault(self, fault: StackFault) -> None:
        base = self._stack_fault_record_address
        core = self.active_core
        if not base or core >= self._num_full:
            return
        entry = base + 8 + core * 32
        count = self.memory.read64(entry)
        self.memory.write64(entry, u64(count + 1))
        if count == 0:
            self.memory.write64(entry + 8, u64(fault.throw_code))
            self.memory.write64(entry + 16, u64(fault.address))
            self.memory.write64(entry + 24, u64(fault.pc))

    def _instruction_fault_request(
        self,
        fault: InstructionFault,
        context: ExecutionContext,
    ) -> _GuestFaultRequest:
        is_stack = isinstance(fault, StackFault)
        if is_stack:
            self._record_stack_fault(fault)
        return _GuestFaultRequest(
            self._fault_xt,
            context,
            str(fault),
            FaultAbort(fault.report_for(self.active_core), str(fault)),
            fault.throw_code,
            stack_fault=is_stack,
        )

    def _stack_fault_request(
        self,
        exc: StackOverflow | StackUnderflow,
        context: ExecutionContext,
    ) -> _GuestFaultRequest:
        if isinstance(exc, StackOverflow):
            fault: StackFault = (
                ReturnStackOverflowFault(exc.address, str(exc))
                if exc.stack == "return"
                else DataStackOverflowFault(exc.address, str(exc))
            )
        else:
            fault = (
                ReturnStackUnderflowFault(exc.address, str(exc))
                if exc.stack == "return"
                else DataStackUnderflowFault(exc.address, str(exc))
            )
        return self._instruction_fault_request(fault, context)

    @staticmethod
    def _enter_stack_fault_reserve(context: ExecutionContext) -> None:
        context.data.set_reserve_active(True)
        context.returns.set_reserve_active(True)

    @staticmethod
    def _maybe_clear_stack_fault_reserve(context: ExecutionContext) -> None:
        if not (context.data._reserve_active or context.returns._reserve_active):
            return
        if (
            context.data.in_bounds()
            and context.returns.in_bounds()
            and not context.returns.has_fault_abort_continuation()
        ):
            context.data.set_reserve_active(False)
            context.returns.set_reserve_active(False)

    def _raise_foreground_ds_floor(self, target: int) -> None:
        proposed = u64(target + STACK_RESERVE)
        if proposed > self._fg_ds_floor:
            self._fg_ds_floor = proposed
            if self.main_context.data.backed:
                self.main_context.data.set_floor(proposed)

    def is_kernel_xt(self, xt: int) -> bool:
        """Whether ``xt`` resolves to a live compiled microcore kernel word."""

        word = self.dictionary.live_word(u64(xt))
        return (
            word is not None
            and isinstance(word.implementation, ColonDefinition)
            and word.implementation.is_kernel
        )

    def _invoke_primitive(
        self,
        implementation: PrimitiveDefinition,
        context: ExecutionContext,
    ) -> object:
        """Run a primitive; a machine trap becomes a guest fault request."""

        try:
            return implementation.callback(context)
        except InstructionFault as fault:
            if self.active_core >= self._num_full:
                raise
            raise self._instruction_fault_request(fault, context) from None
        except (StackOverflow, StackUnderflow) as exc:
            if self.active_core >= self._num_full:
                raise
            raise self._stack_fault_request(exc, context) from None

    def _preflight_dictionary_growth(
        self,
        width: int,
        context: ExecutionContext,
    ) -> None:
        self.require_core0("dictionary growth")
        self._require_no_suspension("mutate the dictionary")
        rejection = self._dictionary_growth_rejection(width, context)
        if rejection is not None:
            self._request_dictionary_fault(context, rejection)
        if self._dictionary_limit == 0:
            self._raise_foreground_ds_floor(self.dictionary.here + width)

    def _dictionary_growth_rejection(
        self,
        width: int,
        context: ExecutionContext,
    ) -> str | None:
        """Return the exact preflight rejection without mutating guest state."""

        if not isinstance(width, int) or width < 0:
            raise TypeError("dictionary growth width must be a nonnegative integer")

        start = self.dictionary.here
        if start > MASK64 - width:
            return "dictionary growth wraps uint64"
        target = start + width
        if self._dictionary_limit:
            if (
                start < self._dictionary_base
                or start > self._dictionary_limit
                or target > self._dictionary_limit
            ):
                return "dictionary growth exceeds the active user interval"
            return None

        stack = context.data if context.data.backed else self.main_context.data
        ceiling = stack.pointer - 256
        if (
            start < self._bank0.base
            or start >= self._bank0.limit
            or target > self._bank0.limit
            or target > ceiling
        ):
            return "dictionary growth exceeds the guarded Bank-0 interval"
        return None

    def _preflight_dictionary_target(
        self,
        target: int,
        context: ExecutionContext,
    ) -> None:
        self.require_core0("moving the dictionary frontier")
        self._require_no_suspension("move the dictionary frontier")
        if not 0 <= target <= MASK64:
            self._request_dictionary_fault(context, "dictionary target wraps uint64")
        if self._dictionary_limit:
            if not self._dictionary_base <= target <= self._dictionary_limit:
                self._request_dictionary_fault(
                    context,
                    "dictionary target is outside the active user interval",
                )
            return

        stack = context.data if context.data.backed else self.main_context.data
        ceiling = stack.pointer - 256
        if not self._bank0.base <= target < self._bank0.limit or target > ceiling:
            self._request_dictionary_fault(
                context,
                "dictionary target is outside the guarded Bank-0 interval",
            )
        self._raise_foreground_ds_floor(target)

    def _define_dictionary_word(
        self,
        name: bytes | str,
        implementation: WordImplementation,
        *,
        immediate: bool = False,
        initial_body: bytes = b"",
        context: ExecutionContext | None = None,
    ) -> Word:
        active_context = self._dictionary_context(context)
        width = self.dictionary.definition_size(name, initial_body=initial_body)
        self._preflight_dictionary_growth(width, active_context)
        try:
            word = self.dictionary.define(
                name,
                implementation,
                immediate=immediate,
                initial_body=initial_body,
            )
        except OverflowError as exc:
            self._request_dictionary_fault(active_context, str(exc))
        self.dictionary_index.publish(word)
        return word

    def _route_unhandled_dictionary_fault(
        self,
        request: _GuestFaultRequest,
    ) -> NoReturn:
        """Give direct host definition calls the same fail-closed boundary."""

        if self._has_active_dispatch(request.context) or any(
            state.context is request.context
            for state in self._active_input_states
        ):
            raise request
        self._execute_guest_fault_guarded(
            request,
            request.context,
            _StepMeter(None, self._account_semantic_step),
        )
        raise AssertionError("dictionary fault callback returned to its caller")

    def _define_public_dictionary_word(
        self,
        name: bytes | str,
        implementation: WordImplementation,
        *,
        immediate: bool = False,
        initial_body: bytes = b"",
    ) -> Word:
        try:
            return self._define_dictionary_word(
                name,
                implementation,
                immediate=immediate,
                initial_body=initial_body,
            )
        except _GuestFaultRequest as request:
            self._route_unhandled_dictionary_fault(request)

    def allot_dictionary(
        self,
        delta_cell: int,
        context: ExecutionContext,
    ) -> None:
        self._require_session_owner_access("allot dictionary storage")
        if not isinstance(delta_cell, int):
            self.dictionary.allot(delta_cell)
            return
        target = self.dictionary.here + s64(delta_cell)
        self._preflight_dictionary_target(target, context)
        if self._dictionary_limit:
            floor = self._dictionary_base
            limit = self._dictionary_limit
        else:
            floor = self.dictionary.start_address
            limit = self._bank0.limit
        try:
            self.dictionary.move_here(target, floor=floor, limit=limit)
        except (OverflowError, ValueError) as exc:
            self._request_dictionary_fault(context, str(exc))

    def comma_dictionary(self, cell: int, context: ExecutionContext) -> None:
        self._require_session_owner_access("compile a dictionary cell")
        self._preflight_dictionary_growth(CELL_BYTES, context)
        try:
            self.dictionary.comma(cell)
        except OverflowError as exc:
            self._request_dictionary_fault(context, str(exc))

    def c_comma_dictionary(self, cell: int, context: ExecutionContext) -> None:
        self._require_session_owner_access("compile a dictionary byte")
        if self._active_input_states:
            state = self._active_input_states[-1]
            compiler = state.compiler
            if (
                state.context is context
                and compiler is not None
                and not compiler.compile_mode
            ):
                byte = cell & 0xFF
                if byte != 0:
                    self._compile_error(
                        state,
                        "hosted raw opcode emission supports only MP64 IDL byte 0",
                    )
                compiler.operations.append(Idle())
                return
        self._preflight_dictionary_growth(1, context)
        try:
            self.dictionary.c_comma(cell)
        except OverflowError as exc:
            self._request_dictionary_fault(context, str(exc))

    def tile_align_dictionary(self, context: ExecutionContext) -> None:
        """Apply BIOS ``TALIGN`` growth semantics to the hosted frontier."""

        self._require_session_owner_access("align the dictionary")
        width = (-self.dictionary.here) & 63
        if width == 0:
            return
        self._preflight_dictionary_growth(width, context)
        try:
            self.dictionary.allot(width)
        except OverflowError as exc:
            self._request_dictionary_fault(context, str(exc))

    def rollback_dictionary(
        self,
        saved_here: int,
        saved_latest: int,
        context: ExecutionContext,
    ) -> None:
        self._require_session_owner_access("roll back the dictionary")
        self._preflight_dictionary_target(saved_here, context)
        self._refuse_unlinking_suspended_jobs(here=saved_here)
        try:
            self.dictionary.rollback_to(saved_here, saved_latest)
        except (TypeError, ValueError, RuntimeError) as exc:
            self._request_dictionary_fault(context, str(exc))
        self._dictionary_unlinks += 1
        self.dictionary_index.rebuild()

    def set_dictionary_latest(
        self,
        latest: int,
        context: ExecutionContext,
    ) -> None:
        """Publish one known semantic dictionary ancestor without moving HERE."""

        self._require_session_owner_access("publish the dictionary head")
        self.require_core0("publishing the dictionary head")
        self._require_no_suspension("publish the dictionary head")
        self._refuse_unlinking_suspended_jobs(latest=latest)
        try:
            self.dictionary.set_latest(latest)
        except (TypeError, ValueError, RuntimeError) as exc:
            self._request_dictionary_fault(context, str(exc))
        self._dictionary_unlinks += 1
        self.dictionary_index.rebuild()

    def _refuse_unlinking_suspended_jobs(
        self,
        *,
        here: int | None = None,
        latest: int | None = None,
    ) -> None:
        """Refuse a rollback that would remove a word a worker's suspended
        job or an active task slot runs inside: one whose header lies at or
        above ``here``, or above the header ``latest`` names."""

        chains = [
            (f"task slot {slot}", xts)
            for slot, xts in self.tasks.call_chains()
        ]
        cores = self._cores
        if cores is not None:
            chains.extend(
                (f"core {core}'s suspended job", xts)
                for core, xts in cores.suspended_call_chains()
            )
        for owner, xts in chains:
            for xt in xts:
                word = self.dictionary.live_word(xt)
                if word is None:
                    continue
                if (here is not None and word.header_address >= here) or (
                    latest is not None and word.header_address > u64(latest)
                ):
                    raise ExecutionError(
                        f"the rollback would remove {word.name!r}, in which "
                        f"{owner} runs"
                    )

    def new_context(self) -> ExecutionContext:
        """Return an unbacked host scratch context.

        Core 0's guest stack geometry belongs to :attr:`main_context`, and a
        worker's jobs run on fresh stacks in its own zone
        (``simulator/cores.py``).  Additional guest tasks will require
        explicit, caller-owned stack arenas rather than silently aliasing that
        storage.
        """

        return ExecutionContext()

    def find(self, name: bytes | str) -> Word | None:
        return self.dictionary.find(name)

    def attach_network(self, card) -> None:
        """Give the machine CARD, a simulator.network.NetworkCard, before it
        boots: the BIOS's network words act on it from then on, and NET-MAC@
        reports its address."""

        self._require_unowned_host_access("attach a network card")
        if self.network is not None:
            raise ExecutionError("the machine already has a network card")
        self.memory.write_bytes(self.network_mac_address, card.mac)
        self.network = card

    def define_primitive(
        self,
        name: bytes | str,
        callback: PrimitiveCallback,
        *,
        immediate: bool = False,
        initial_body: bytes = b"",
    ) -> Word:
        self._require_session_owner_access("define a primitive")
        if not callable(callback):
            raise TypeError("primitive callback must be callable")
        return self._define_public_dictionary_word(
            name,
            PrimitiveDefinition(callback),
            immediate=immediate,
            initial_body=initial_body,
        )

    def define_routine(
        self,
        name: bytes | str,
        routine: object,
        *,
        initial_body: bytes = b"",
    ) -> Word:
        """Publish a word whose execution belongs to the installed machine owner."""

        self._require_session_owner_access("define a machine routine")
        return self._define_public_dictionary_word(
            name,
            RoutineDefinition(routine),
            initial_body=initial_body,
        )

    def define_colon(
        self,
        name: bytes | str,
        operations: tuple[Operation, ...],
        *,
        immediate: bool = False,
        literal_pool: bytes = b"",
    ) -> Word:
        """Publish one trusted, complete hosted-IR colon definition."""

        self._require_session_owner_access("define a colon word")
        if not isinstance(operations, tuple):
            raise TypeError("colon operations must be a tuple")
        if not isinstance(literal_pool, bytes):
            raise TypeError("colon literal pool must be bytes")
        if not operations:
            raise ValueError("colon operations must not be empty")
        operation_types = get_args(Operation)
        if any(
            not isinstance(operation, operation_types)
            for operation in operations
        ):
            raise TypeError("colon operations contain an unsupported operation")
        if not isinstance(operations[-1], Return):
            raise ValueError("colon operations must end with Return")
        operation_count = len(operations)
        for operation in operations:
            if isinstance(
                operation,
                (Branch, BranchZero, QuestionDo, Loop, PlusLoop),
            ):
                if operation.target >= operation_count:
                    raise ValueError("colon branch target escapes its definition")
            elif isinstance(operation, InstallDoes):
                if operation.entry_ip >= operation_count:
                    raise ValueError("DOES> entry point escapes its definition")
            elif isinstance(operation, PushStringLiteral):
                terminator = operation.offset + operation.length
                if (
                    terminator >= len(literal_pool)
                    or literal_pool[terminator] != 0
                ):
                    raise ValueError(
                        "colon string literal escapes its NUL-terminated body pool"
                    )
        return self._define_public_dictionary_word(
            name,
            ColonDefinition(operations),
            immediate=immediate,
            initial_body=literal_pool,
        )

    def define_constant(self, name: bytes | str, value: int) -> Word:
        """Publish an executable cell constant under one stable XT.

        Constants created by a defining primitive during :meth:`evaluate` are
        also included in that evaluation's ordered definition ledger.
        """

        self._require_session_owner_access("define a constant")
        word = self._define_public_dictionary_word(
            name,
            ConstantDefinition(value),
        )
        if self._active_input_states:
            self._active_input_states[-1].definitions.append(word)
        return word

    def define_value(self, name: bytes | str, value: int) -> Word:
        """Publish a named mutable cell whose execution fetches its body."""

        self._require_session_owner_access("define a value")
        word = self._define_public_dictionary_word(
            name,
            ValueDefinition(),
            initial_body=u64(value).to_bytes(CELL_BYTES, "little"),
        )
        if self._active_input_states:
            self._active_input_states[-1].definitions.append(word)
        return word

    def define_created(
        self,
        name: bytes | str,
        *,
        initial_body: bytes = b"",
    ) -> Word:
        """Atomically publish one CREATE-family child and initial body bytes."""

        self._require_session_owner_access("define a created word")
        word = self._define_public_dictionary_word(
            name,
            CreatedDefinition(),
            initial_body=initial_body,
        )
        if self._active_input_states:
            self._active_input_states[-1].definitions.append(word)
        return word

    def define_directive(
        self,
        name: bytes | str,
        kind: DirectiveKind,
        *,
        immediate: bool = True,
    ) -> Word:
        self._require_session_owner_access("define a directive")
        if not isinstance(kind, DirectiveKind):
            raise TypeError("directive kind must be a DirectiveKind")
        if not isinstance(immediate, bool):
            raise TypeError("directive immediacy must be a bool")
        return self._define_public_dictionary_word(
            name,
            DirectiveDefinition(kind),
            immediate=immediate,
        )

    def parse_input_word(self) -> bytes:
        """Parse an optional word from the active physical input line."""

        self._require_session_owner_access("parse the active input")
        self.require_core0("parsing the input")
        if not self._active_input_states:
            raise ExecutionError("cannot parse a word without an active input line")
        return self._active_input_states[-1].cursor.parse_word()

    def parse_word_to_dictionary_tail(self, delimiter: int) -> int:
        """Publish one BIOS ``WORD`` value and then commit its input cursor."""

        self._require_session_owner_access("parse into the dictionary")
        self.require_core0("parsing the input")
        if not self._active_input_states:
            raise ExecutionError(
                "cannot parse a delimited word without an active input line"
            )
        cursor = self._active_input_states[-1].cursor
        value, next_column = cursor.preview_delimited_word(delimiter)
        counted = bytes((len(value.data) & 0xFF,)) + value.data + b"\0"
        active_context = self._dictionary_context()
        self._preflight_dictionary_growth(len(counted), active_context)
        try:
            address = self.dictionary.write_transient(counted)
        except OverflowError as exc:
            self._request_dictionary_fault(active_context, str(exc))
        committed = cursor.parse_delimited_word(delimiter)
        if committed != value or cursor.column != next_column:
            raise AssertionError("WORD cursor preview diverged before commit")
        return address

    def parse_required_input_word(self, owner: bytes | str) -> bytes:
        """Consume a required word from the active physical input line.

        This is the source-cursor boundary used by ordinary defining
        primitives.  It deliberately cannot continue onto a later line and
        is unavailable to execution that was not reached from
        :meth:`evaluate`.
        """

        self._require_session_owner_access("parse required input")
        if isinstance(owner, bytes):
            try:
                owner_text = owner.decode("ascii")
            except UnicodeDecodeError as exc:
                raise ValueError("input parser owner must be ASCII") from exc
        elif isinstance(owner, str):
            owner_text = owner
        else:
            raise TypeError("input parser owner must be bytes or str")
        if not owner_text:
            raise ValueError("input parser owner must not be empty")
        value = self.parse_input_word()
        if not value:
            state = self._active_input_states[-1]
            raise SourceError(
                f"{owner_text} requires a following word",
                state.cursor.location,
            )
        return value

    def evaluate(
        self,
        source: bytes | bytearray | memoryview,
        *,
        source_name: str = "<input>",
        context: ExecutionContext | None = None,
        step_budget: int | None = None,
    ) -> EvaluationResult:
        """Interpret and compile one complete byte source buffer.

        ``step_budget`` is shared by every word executed while consuming the
        buffer.  It intentionally does not reset at token boundaries.
        """

        with self._session_owner_lock:
            self._require_session_owner_access("evaluate source")
            try:
                return self._evaluate_source(
                    source,
                    source_name=source_name,
                    context=context,
                    step_budget=step_budget,
                )
            except _GuestControlTransfer as transfer:
                if not self._has_active_guest_transfer_target(transfer):
                    self._fail_closed_active_bios_evaluator()
                raise
            except _GuestFaultRequest as request:
                if not self._has_active_dispatch(request.context):
                    self._fail_closed_active_bios_evaluator()
                raise
            except BaseException:
                self._fail_closed_active_bios_evaluator()
                raise

    def _evaluate_source(
        self,
        source: bytes | bytearray | memoryview,
        *,
        source_name: str,
        context: ExecutionContext | None,
        step_budget: int | None,
    ) -> EvaluationResult:
        """Implement :meth:`evaluate` below its outer host-escape guard."""

        active_context = self.main_context if context is None else context
        if not isinstance(active_context, ExecutionContext):
            raise TypeError("context must be an ExecutionContext")
        self._require_no_suspension("evaluate source")
        active_context._require_reusable()

        meter, starting_steps = self._meter_for_public_call(step_budget)
        capture_checkpoint = (
            active_context.returns.pointer_capture_checkpoint()
        )
        has_enclosing_dispatch = self._has_active_dispatch(active_context)
        rounds = (
            self._cores is not None
            and not self._active_dispatches
            and not self._active_input_states
        )
        state: _EvaluationState | None = None
        line_count = 0
        completed = False
        try:
            for line in SourceBuffer(source, name=source_name):
                line_count += 1
                cursor = line.cursor()
                if state is None:
                    state = _EvaluationState(
                        active_context, cursor, meter, rounds=rounds,
                    )
                else:
                    state.cursor = cursor
                try:
                    self._evaluate_line(state)
                except (StackOverflow, StackUnderflow) as exc:
                    raise self._stack_fault_request(exc, active_context) from None

            if state is None:
                return EvaluationResult(source_name, 0, 0, 0, ())
            if state.compiler is not None:
                if state.compiler.temporary:
                    compiler = state.compiler
                    location = compiler.location
                    state.compiler = None
                    self._discard_temporary_compiler(compiler, state)
                    raise SourceError(
                        "interpret IF has no terminating THEN",
                        location,
                    )
                end_word = ";KERNEL" if state.compiler.is_kernel else ";"
                raise SourceError(
                    f"definition {state.compiler.name!r} has no terminating {end_word}",
                    state.compiler.location,
                )
            if state.conditional_skip is not None:
                raise SourceError(
                    "conditional compilation has no terminating [THEN]",
                    state.conditional_skip.location,
                )
            completed = True
            return EvaluationResult(
                source_name=source_name,
                line_count=line_count,
                token_count=state.token_count,
                semantic_steps=meter.steps - starting_steps,
                definitions=tuple(state.definitions),
            )
        except _GuestFaultRequest as request:
            # Nested evaluation must hand the request back to the suspended
            # semantic dispatcher so guest THROW can discard its fault
            # sentinel and resume the existing CATCH continuation.
            if request.context is not active_context:
                if active_context.returns.has_pointer_captures_after(
                    capture_checkpoint
                ):
                    active_context._mark_host_control_fault(request)
                raise
            if self._has_active_dispatch(active_context):
                raise
            try:
                self._execute_guest_fault_guarded(
                    request,
                    active_context,
                    meter,
                )
            except _GuestControlTransfer as transfer:
                if (
                    transfer.context is not active_context
                    and active_context.returns.has_pointer_captures_after(
                        capture_checkpoint
                    )
                ):
                    active_context._mark_host_control_fault(transfer)
                raise
            except ForthAbort as exc:
                if active_context.returns.has_pointer_captures_after(
                    capture_checkpoint
                ):
                    active_context._mark_host_control_fault(exc)
                exc.reset_origin(active_context)
                raise
            except BaseException as exc:
                if active_context.returns.has_pointer_captures_after(
                    capture_checkpoint
                ):
                    active_context._mark_host_control_fault(exc)
                raise
            raise AssertionError("dictionary fault callback returned to evaluator")
        except _GuestControlTransfer as transfer:
            if (
                transfer.context is not active_context
                and active_context.returns.has_pointer_captures_after(
                    capture_checkpoint
                )
            ):
                active_context._mark_host_control_fault(transfer)
            raise
        except ForthAbort as exc:
            self._fail_closed_active_bios_evaluator()
            if active_context.returns.has_pointer_captures_after(
                capture_checkpoint
            ):
                active_context._mark_host_control_fault(exc)
            exc.reset_origin(active_context)
            raise
        except BaseException as exc:
            self._fail_closed_active_bios_evaluator()
            if active_context.returns.has_pointer_captures_after(
                capture_checkpoint
            ):
                active_context._mark_host_control_fault(exc)
            raise
        finally:
            if state is not None:
                compiler = state.compiler
                if compiler is not None and compiler.temporary:
                    state.compiler = None
                    self._discard_temporary_compiler(compiler, state)
                if state.rounds:
                    self._cores.end_evaluation(meter, completed=completed)
            if not has_enclosing_dispatch:
                active_context.returns.restore_pointer_captures(
                    capture_checkpoint
                )

    def execute(
        self,
        name_or_xt: bytes | str | int,
        *,
        context: ExecutionContext | None = None,
        step_budget: int | None = None,
    ) -> ExecutionResult:
        """Execute one live word to completion or raise ``ExecutionBlocked``."""

        self._require_session_owner_access("execute a semantic word")
        if self._active_dispatches or self._active_input_states:
            active_context = self.main_context if context is None else context
            if not isinstance(active_context, ExecutionContext):
                raise TypeError("context must be an ExecutionContext")
            self._require_no_suspension("execute a nested semantic dispatch")
            active_context._require_reusable()
            word = self._resolve_word(name_or_xt)
            meter, starting_steps = self._meter_for_public_call(step_budget)
            self._execute_guarded(word, active_context, meter)
            return ExecutionResult(meter.steps - starting_steps)

        result = self.run_until_blocked(
            name_or_xt,
            context=context,
            step_budget=step_budget,
        )
        # On a machine with several cores, core 0's turns end at their
        # quantum; the word runs on to completion through them.
        while isinstance(result, YieldedExecution):
            result = self.resume_yielded(result.suspension)
        if isinstance(result, BlockedExecution):
            raise ExecutionBlocked(result.suspension, result.semantic_steps)
        return result

    def _step_chiplets(self, result):
        """Step the attached chiplets as a one-core dispatch returns to its
        host.

        The one-core profile has no scheduler rounds. Its chiplets step here
        and before the guest reads a port register or the mailbox status
        (``simulator/chiplet.py``). On a machine with several cores they
        step at the end of each round instead, and while every core sleeps
        (``HostedCores``), at points that do not depend on where the host
        services the machine.
        """

        ports = self.chiplet_ports
        if ports is not None and self._cores is None:
            ports.step()
        return result

    def run_until_blocked(
        self,
        name_or_xt: bytes | str | int,
        *,
        context: ExecutionContext | None = None,
        step_budget: int | None = None,
        quantum_steps: int | None = None,
        machine_quantum_instructions: int | None = None,
    ) -> RunResult:
        """Run to completion, IDL, or an optional host semantic quantum.

        A quantum returns a runnable continuation without changing guest words,
        delivering an interrupt, or resetting the cumulative ``step_budget``.
        It is checked only between outer explicit IR operations. Synchronous
        primitives, accelerators, and nested source evaluation finish before
        returning to that boundary, so it is not a hard wall-time deadline.
        """

        with self._session_owner_lock:
            self._require_session_owner_access("run a semantic dispatch")
            try:
                return self._step_chiplets(self._run_until_blocked(
                    name_or_xt,
                    context=context,
                    step_budget=step_budget,
                    quantum_steps=quantum_steps,
                    machine_quantum_instructions=machine_quantum_instructions,
                ))
            except BaseException:
                # This entry point rejects nested dispatch before execution, so
                # every exception escaping it is an outer host escape rather than
                # a guest transfer still travelling toward an older CATCH root.
                self._fail_closed_active_bios_evaluator()
                raise

    def _run_until_blocked(
        self,
        name_or_xt: bytes | str | int,
        *,
        context: ExecutionContext | None,
        step_budget: int | None,
        quantum_steps: int | None,
        machine_quantum_instructions: int | None,
    ) -> RunResult:
        """Implement :meth:`run_until_blocked` under its host guard."""

        active_context = self.main_context if context is None else context
        if machine_quantum_instructions is not None and (
                type(machine_quantum_instructions) is not int
                or machine_quantum_instructions < 1):
            raise ValueError("machine_quantum_instructions must be a positive integer or None")
        if quantum_steps is not None:
            if isinstance(quantum_steps, bool):
                raise TypeError("quantum_steps must be an integer or None")
            try:
                quantum_steps = operator.index(quantum_steps)
            except TypeError as exc:
                raise TypeError(
                    "quantum_steps must be an integer or None"
                ) from exc
            if quantum_steps <= 0:
                raise ValueError("quantum_steps must be positive")
        if not isinstance(active_context, ExecutionContext):
            raise TypeError("context must be an ExecutionContext")
        self._require_no_suspension("start another semantic dispatch")
        if self._active_dispatches or self._active_input_states:
            raise ExecutionError(
                "resumable dispatch cannot start inside source evaluation or "
                "another host dispatch"
            )
        active_context._require_reusable()
        word = self._resolve_word(name_or_xt)
        meter, starting_steps = self._meter_for_public_call(step_budget)
        cores = self._cores
        if cores is None:
            suspended = self._execute_guarded(
                word,
                active_context,
                meter,
                allow_idle=True,
                starting_steps=starting_steps,
                quantum_steps=quantum_steps,
                machine_quantum_instructions=machine_quantum_instructions,
            )
        else:
            suspended = cores.start_host(
                lambda budget: self._execute_guarded(
                    word,
                    active_context,
                    meter,
                    allow_idle=True,
                    starting_steps=starting_steps,
                    quantum_steps=budget,
                ),
                meter,
                quantum_steps,
            )
        semantic_steps = meter.steps - starting_steps
        if suspended is None:
            return ExecutionResult(semantic_steps)
        return self._suspension_result(suspended, semantic_steps)

    @staticmethod
    def _suspension_result(
        suspended: _SuspendedExecution,
        semantic_steps: int,
    ) -> BlockedExecution | YieldedExecution:
        result_type = (
            YieldedExecution if suspended.cursor.host_yield else BlockedExecution
        )
        return result_type(semantic_steps, suspended.handle)

    def deliver_idle_wake(
        self,
        suspension: ExecutionSuspension,
        kind: IdleWake,
    ) -> IdleWakeReceipt:
        """Publish one interrupt/DMA wake for an exact blocked dispatch."""

        with self._session_owner_lock:
            self._require_session_owner_access("wake a semantic dispatch")
            return self._deliver_idle_wake_locked(suspension, kind)

    def _deliver_idle_wake_locked(
        self,
        suspension: ExecutionSuspension,
        kind: IdleWake,
    ) -> IdleWakeReceipt:
        blocked = self._require_suspension(suspension)
        if blocked.cursor.host_yield:
            raise ExecutionError("host quantum continuation does not accept an IDL wake")
        if not isinstance(kind, IdleWake):
            raise TypeError("idle wake kind must be an IdleWake")
        if blocked.wake_receipt is not None:
            raise ExecutionError("suspension already has an undelivered wake receipt")
        sequence = self._next_wake_sequence
        self._next_wake_sequence += 1
        if sequence > MASK64:
            raise ExecutionError("idle wake identity space exhausted")
        receipt = IdleWakeReceipt(
            kind,
            sequence,
            suspension.sequence,
            self._runtime_token,
        )
        blocked.wake_receipt = receipt
        return receipt

    def resume(
        self,
        suspension: ExecutionSuspension,
        wake_receipt: IdleWakeReceipt,
    ) -> RunResult:
        """Resume one exact IDL suspension after a runtime-issued wake."""

        with self._session_owner_lock:
            self._require_session_owner_access("resume a semantic dispatch")
            return self._step_chiplets(
                self._resume_locked(suspension, wake_receipt)
            )

    def _resume_locked(
        self,
        suspension: ExecutionSuspension,
        wake_receipt: IdleWakeReceipt,
    ) -> RunResult:
        blocked = self._require_suspension(suspension)
        if blocked.cursor.host_yield:
            raise ExecutionError("host quantum continuation requires resume_yielded")
        if not isinstance(wake_receipt, IdleWakeReceipt):
            raise TypeError("wake receipt must be an IdleWakeReceipt")
        if (
            wake_receipt._runtime_token is not self._runtime_token
            or wake_receipt._suspension_sequence != suspension.sequence
            or blocked.wake_receipt is not wake_receipt
        ):
            raise ExecutionError("wake receipt is stale, foreign, or already consumed")
        self._idle_deadline_ms = None
        if self._cores is not None:
            return self._continue_host_dispatch(blocked, after_sleep=True)
        # The sleep ends: core 0 takes every signal pending for it.
        self._end_sleep()
        return self._continue_suspension_locked(blocked)

    def suspended_call_chain(self) -> tuple[int, ...]:
        """Where the suspended dispatch stands, for host diagnosis.

        The execution token of the word it stopped in, then that of each
        colon word that called it, innermost first; empty when nothing is
        suspended.  Reading it changes nothing.
        """

        with self._session_owner_lock:
            suspended = self._suspended_execution
            if suspended is None:
                return ()
            chain = []
            if isinstance(suspended.cursor, _DispatchCursor):
                chain.append(suspended.cursor.xt)
            # A root continuation marks where a dispatch began, not a caller.
            chain.extend(
                entry.xt
                for entry in reversed(suspended.blocked_return_snapshot)
                if isinstance(entry, Continuation) and not entry.root
            )
            return tuple(chain)

    def resume_yielded(self, suspension: ExecutionSuspension) -> RunResult:
        """Continue one exact host quantum without inventing an IDL wake."""

        with self._session_owner_lock:
            self._require_session_owner_access("resume a semantic dispatch")
            blocked = self._require_suspension(suspension)
            if not blocked.cursor.host_yield:
                raise ExecutionError("IDL suspension requires a runtime-issued wake")
            if self._cores is not None:
                return self._step_chiplets(
                    self._continue_host_dispatch(blocked, after_sleep=False)
                )
            return self._step_chiplets(
                self._continue_suspension_locked(blocked)
            )

    def _stack_snapshot(self, stack):
        """Preserve full suspension evidence through the selected executor."""

        if self._native_execution is not None:
            snapshot = self._native_execution.snapshot_stack(stack)
            if snapshot is not None:
                return snapshot
        return stack.snapshot()

    def _continue_suspension_locked(
        self,
        blocked: _SuspendedExecution,
    ) -> RunResult:
        resumed = self._resume_suspension(blocked)
        semantic_steps = blocked.meter.steps - blocked.starting_steps
        if resumed is None:
            return ExecutionResult(semantic_steps)
        return self._suspension_result(resumed, semantic_steps)

    def _continue_host_dispatch(
        self,
        blocked: _SuspendedExecution,
        *,
        after_sleep: bool,
    ) -> RunResult:
        """Run the machine on from the host's suspended dispatch.

        Core 0 continues when its turn comes: at once after a host quantum,
        and after a sleep once its wake rule holds. A round in which it
        sleeps on gives it a fresh handle for the host to wake.
        """

        cores = self._cores
        assert cores is not None

        def stint(budget: int) -> _SuspendedExecution | None:
            if after_sleep:
                self._end_sleep()
            blocked.quantum_steps = budget
            # Another core may write any memory, a sleeping core's stacks
            # included, as on the machine.
            return self._resume_suspension(
                blocked, check_stacks=not cores.others_ran,
            )

        outcome = cores.run_host(stint, blocked.meter)
        if outcome is NOT_RUN:
            return self._reblock(blocked)
        semantic_steps = blocked.meter.steps - blocked.starting_steps
        if outcome is None:
            return ExecutionResult(semantic_steps)
        return self._suspension_result(outcome, semantic_steps)

    def _reblock(self, blocked: _SuspendedExecution) -> RunResult:
        """Keep the host's dispatch suspended under a fresh handle."""

        blocked.context._release_suspension(blocked.handle.sequence)
        handle = self._allocate_suspension_handle()
        blocked.handle = handle
        blocked.wake_receipt = None
        blocked.context._lease_for_suspension(handle.sequence)
        self._suspended_execution = blocked
        return self._suspension_result(
            blocked, blocked.meter.steps - blocked.starting_steps,
        )

    def _resume_scheduled(
        self,
        blocked: _SuspendedExecution,
        quantum_steps: int | None,
        *,
        task_slot: bool = False,
    ) -> _SuspendedExecution | None:
        """Continue a dispatch the runtime holds, a worker's job for one turn
        or a task slot's run: the scheduler's own switch, which leaves the
        host's suspension alone."""

        blocked.context._release_suspension(blocked.handle.sequence)
        blocked.quantum_steps = quantum_steps
        blocked.wake_receipt = None
        cursor = self._resume_guarded(blocked, task_slot=task_slot)
        if cursor is None:
            return None
        handle = self._allocate_suspension_handle()
        blocked.handle = handle
        blocked.cursor = cursor
        blocked.context._lease_for_suspension(handle.sequence)
        return blocked

    def _abandon_scheduled(self, blocked: _SuspendedExecution) -> None:
        """Unwind a dispatch the core scheduler holds and will not resume,
        and free its context, as cancelling the host's suspension does."""

        blocked.had_pointer_capture = (
            blocked.had_pointer_capture
            or blocked.context.returns.has_pointer_captures_after(
                blocked.capture_checkpoint
            )
        )
        if blocked.had_pointer_capture:
            blocked.context._mark_host_control_fault(
                ExecutionError("semantic suspension abandoned after RP@")
            )
        blocked.context.returns.restore(blocked.return_snapshot)
        blocked.context.returns.restore_pointer_captures(
            blocked.capture_checkpoint
        )
        blocked.context._release_suspension(blocked.handle.sequence)

    def _resume_suspension(
        self,
        blocked: _SuspendedExecution,
        *,
        check_stacks: bool = True,
    ) -> _SuspendedExecution | None:
        """Resume the host's suspended dispatch; its new suspension, or None
        once it completes."""

        suspension = blocked.handle
        if check_stacks:
            if self._stack_snapshot(blocked.context.data) != blocked.blocked_data_snapshot:
                raise ExecutionError("data stack changed while dispatch was suspended")
            if self._stack_snapshot(blocked.context.returns) != blocked.blocked_return_snapshot:
                raise ExecutionError("return stack changed while dispatch was suspended")

        blocked.had_pointer_capture = (
            blocked.had_pointer_capture
            or blocked.context.returns.has_pointer_captures_after(
                blocked.capture_checkpoint
            )
        )

        blocked.wake_receipt = None
        self._suspended_execution = None
        old_sequence = suspension.sequence
        blocked.context._release_suspension(old_sequence)
        cursor = self._resume_guarded(blocked)

        if cursor is None:
            return None

        handle: ExecutionSuspension | None = None
        lease_installed = False
        try:
            handle = self._allocate_suspension_handle()
            blocked.handle = handle
            blocked.cursor = cursor
            blocked.blocked_data_snapshot = self._stack_snapshot(blocked.context.data)
            blocked.blocked_return_snapshot = self._stack_snapshot(blocked.context.returns)
            blocked.context._lease_for_suspension(handle.sequence)
            lease_installed = True
            self._suspended_execution = blocked
        except BaseException as exc:
            if lease_installed:
                assert handle is not None
                blocked.context._release_suspension(handle.sequence)
            if blocked.had_pointer_capture:
                blocked.context._mark_host_control_fault(exc)
            blocked.context.returns.restore(blocked.return_snapshot)
            blocked.context.returns.restore_pointer_captures(
                blocked.capture_checkpoint
            )
            raise
        assert handle is not None
        return blocked

    def cancel_suspension(self, suspension: ExecutionSuspension) -> None:
        """Unwind internal return state and release one blocked context."""

        with self._session_owner_lock:
            self._require_session_owner_access("cancel a semantic dispatch")
            self._cancel_suspension_locked(suspension)

    def _cancel_suspension_locked(
        self,
        suspension: ExecutionSuspension,
    ) -> None:
        blocked = self._require_suspension(suspension)
        blocked.had_pointer_capture = (
            blocked.had_pointer_capture
            or blocked.context.returns.has_pointer_captures_after(
                blocked.capture_checkpoint
            )
        )
        if blocked.had_pointer_capture:
            blocked.context._mark_host_control_fault(
                ExecutionError("semantic suspension canceled after RP@")
            )
        blocked.context.returns.restore(blocked.return_snapshot)
        blocked.context.returns.restore_pointer_captures(
            blocked.capture_checkpoint
        )
        self._suspended_execution = None
        blocked.context._release_suspension(suspension.sequence)
        self._finish_machine_dispatch()

    def _evaluate_line(self, state: _EvaluationState) -> None:
        self._active_input_states.append(state)
        try:
            while True:
                token = state.cursor.parse_word()
                if not token:
                    return
                state.token_count += 1
                if state.conditional_skip is None:
                    may_run_guest = self._evaluate_token(token, state)
                else:
                    self._skip_conditional_token(token, state)
                    may_run_guest = True
                    if (
                        state.recording is not None
                        and state.conditional_skip is None
                    ):
                        state.recording.skip_ended()
                # A nonzero status ends the line.  Only guest code can set it
                # without raising, so a token that ran none leaves it zero.
                if state.bios_evaluator and may_run_guest:
                    evaluator = self._require_bios_evaluator()
                    if evaluator.status_cell.read() != 0:
                        return
        finally:
            active = self._active_input_states.pop()
            if active is not state:
                raise AssertionError("active input cursor stack is corrupted")

    def _skip_conditional_token(
        self,
        token: bytes,
        state: _EvaluationState,
    ) -> None:
        """Consume one raw token while bracketed source is being skipped."""

        skip = state.conditional_skip
        if skip is None:
            raise AssertionError("conditional skip requires active state")
        keyword = token.upper()
        if keyword == b"[IF]":
            skip.depth += 1
            return
        if keyword == b"[ELSE]":
            if (
                skip.kind is _ConditionalSkipKind.IF_BRANCH
                and skip.depth == 1
            ):
                state.conditional_skip = None
            return
        if keyword != b"[THEN]":
            return
        skip.depth -= 1
        if skip.depth == 0:
            state.conditional_skip = None

    def _evaluate_token(self, token: bytes, state: _EvaluationState) -> bool:
        """Evaluate one token; true when it may have run guest code."""

        if token.startswith(b"\\"):
            state.cursor.skip_backslash_comment()
            return False

        try:
            word = self.dictionary.find(token)
        except ValueError:
            if not state.bios_evaluator:
                raise
            # Dictionary header names are ASCII and at most 127 bytes, while
            # the BIOS parser admits any non-space token up to the 255-byte
            # input bound.  Such a token is an ordinary guest lookup miss.
            word = None
        recording = state.recording
        if word is not None:
            if recording is None:
                return self._evaluate_found_word(word, state)
            return recording.found_word(self, word, token, state)

        number = self._parse_number(token)
        if number is not None:
            if recording is not None:
                recording.found_number(number)
            self._evaluate_found_number(number, state)
            return False

        location = self._token_location(state)
        if state.compiler is not None and state.compiler.is_kernel:
            state.compiler = None
        if state.bios_evaluator:
            raise _UndefinedWord(token, location)
        raise SourceError(f"unknown word {token!r}", location)

    def _evaluate_found_word(self, word: Word, state: _EvaluationState) -> bool:
        """What the interpreter does with a word it found.

        While interpreting, and for an immediate word at any time, the word
        runs; otherwise a call to it is compiled.  True when it ran.  Source
        lines and the token replay both come here, as the BIOS's loops both
        go through its ``interp_found_word``.
        """

        if (
            state.compiler is not None
            and state.compiler.compile_mode
            and state.compiler.is_kernel
        ):
            impl = word.implementation
            if isinstance(impl, DirectiveDefinition):
                if impl.kind in _KERNEL_ADMITTED_DIRECTIVES:
                    self._apply_directive(impl.kind, state)
                    return True
                state.compiler = None
                self._compile_error(
                    state,
                    f"kernel forbids directive {word.name.decode('ascii', 'replace')}",
                )
            if word.immediate:
                state.compiler = None
                self._compile_error(
                    state,
                    f"kernel forbids immediate word {word.name.decode('ascii', 'replace')}",
                )
            if isinstance(impl, PrimitiveDefinition):
                if word.name.upper() in _KERNEL_ADMITTED_PRIMITIVES:
                    state.compiler.operations.append(Call(word.xt))
                    return False
            elif isinstance(impl, ColonDefinition) and impl.is_kernel:
                state.compiler.operations.append(Call(word.xt))
                return False
            elif isinstance(impl, ConstantDefinition):
                state.compiler.operations.append(Literal(impl.value))
                return False
            elif isinstance(impl, CreatedDefinition) and impl.action is None:
                state.compiler.operations.append(Literal(word.body_address))
                return False
            state.compiler = None
            self._compile_error(
                state,
                f"kernel forbids word {word.name.decode('ascii', 'replace')}",
            )

        if isinstance(word.implementation, DirectiveDefinition):
            if (
                state.compiler is not None
                and state.compiler.compile_mode
                and not word.immediate
            ):
                if word.implementation.kind is DirectiveKind.RIGHT_BRACKET:
                    self._compile_error(
                        state,
                        "] cannot be compiled until persistent STATE is admitted",
                    )
                self._compile_error(
                    state,
                    f"{word.name.decode('ascii')} is a non-executable "
                    "directive and cannot be compiled",
                )
            else:
                self._apply_directive(word.implementation.kind, state)
            return True

        if (
            state.compiler is not None
            and state.compiler.compile_mode
            and not word.immediate
        ):
            state.compiler.operations.append(Call(word.xt))
            return False
        self._run_evaluated_word(word, state)
        return True

    def _run_evaluated_word(self, word: Word, state: _EvaluationState) -> None:
        """Run a word the evaluator executes: in the cores' rounds when the
        evaluation is the host's own on a machine with several cores, so
        the other cores run beside core 0's interpreter, and otherwise as
        one dispatch."""

        if state.rounds and not self._active_dispatches:
            self._cores.run_word(word, state.context, state.meter)
        else:
            self._execute_guarded(word, state.context, state.meter)

    def _evaluate_found_number(self, number: int, state: _EvaluationState) -> None:
        """What the interpreter does with a number: compile it or push it."""

        if state.compiler is not None and state.compiler.compile_mode:
            state.compiler.operations.append(Literal(number))
        else:
            state.context.data.push(number)

    def _apply_directive(
        self,
        kind: DirectiveKind,
        state: _EvaluationState,
    ) -> None:
        if kind is DirectiveKind.PAREN_COMMENT:
            state.cursor.skip_parenthesis_comment()
            return
        if kind is DirectiveKind.BACKSLASH_COMMENT:
            state.cursor.skip_backslash_comment()
            return
        if kind is DirectiveKind.PROVIDED:
            self._provided.add(self._parse_required_word(state, "PROVIDED"))
            return
        if kind is DirectiveKind.BRACKET_DEFINED:
            name = self.parse_input_word()
            try:
                found = self.dictionary.find(name) if name else None
            except ValueError:
                found = None
            state.context.data.push(
                MASK64 if found is not None else 0
            )
            return
        if kind is DirectiveKind.BRACKET_UNDEFINED:
            name = self.parse_input_word()
            try:
                found = self.dictionary.find(name) if name else None
            except ValueError:
                found = None
            state.context.data.push(
                MASK64 if found is None else 0
            )
            return
        if kind is DirectiveKind.BRACKET_IF:
            flag = state.context.data.pop()
            if flag == 0:
                state.conditional_skip = _ConditionalSkip(
                    _ConditionalSkipKind.IF_BRANCH,
                    1,
                    self._token_location(state),
                )
            return
        if kind is DirectiveKind.BRACKET_ELSE:
            state.conditional_skip = _ConditionalSkip(
                _ConditionalSkipKind.ELSE_BRANCH,
                1,
                self._token_location(state),
            )
            return
        if kind is DirectiveKind.BRACKET_THEN:
            return
        if kind is DirectiveKind.DOT_QUOTE:
            payload = self._parse_quoted_literal(
                state,
                unconditionally_skip_next=True,
            )
            if state.compiler is not None and state.compiler.compile_mode:
                state.compiler.operations.append(WriteOutput(payload))
            else:
                self.write_uart_bytes(payload)
            return
        if kind is DirectiveKind.S_QUOTE:
            compiling = (
                state.compiler is not None
                and state.compiler.compile_mode
            )
            if compiling:
                assert state.compiler is not None
                payload = self._parse_quoted_literal(
                    state,
                    unconditionally_skip_next=False,
                )
                if b"\0" in payload:
                    self._compile_error(
                        state,
                        'compiled S" payload contains an embedded NUL',
                    )
                offset = len(state.compiler.literal_pool)
                state.compiler.literal_pool.extend(payload)
                state.compiler.literal_pool.append(0)
                state.compiler.operations.append(
                    PushStringLiteral(offset, len(payload))
                )
            else:
                payload = self._parse_interpreted_s_quote(state)
                state.context.data.require_push_capacity(2)
                self.memory.write_bytes(
                    self._squote_buffer_address,
                    payload + b"\0",
                )
                state.context.data.push_pair(
                    self._squote_buffer_address,
                    len(payload),
                )
            return
        if kind is DirectiveKind.ABORT_QUOTE:
            payload = self._parse_quoted_literal(
                state,
                unconditionally_skip_next=False,
            )
            if state.compiler is not None and state.compiler.compile_mode:
                state.compiler.operations.append(AbortIf(payload))
                return
            if state.context.data.pop() != 0:
                self.write_uart_bytes(payload)
                self.abort_task(state.context, 'Forth ABORT"')
            return
        if kind is DirectiveKind.COLON:
            if state.compiler is not None:
                self._compile_error(state, "nested : is not supported")
            name = self._parse_required_word(state, ":")
            # Native ':' proves its header span immediately after consuming
            # the name.  Hosted IR remains buffered until ';', but the early
            # preflight prevents later immediate words from running when the
            # definition could not have been opened by BIOS.
            self._preflight_dictionary_growth(
                self.dictionary.definition_size(name),
                state.context,
            )
            state.compiler = _Compiler(name, self._token_location(state))
            return
        if kind is DirectiveKind.KERNEL_COLON:
            self.require_core0("KERNEL:")
            if state.compiler is not None:
                self._compile_error(state, "nested KERNEL: is not supported")
            name = self._parse_required_word(state, "KERNEL:")
            self._preflight_dictionary_growth(
                self.dictionary.definition_size(name),
                state.context,
            )
            state.compiler = _Compiler(
                name,
                self._token_location(state),
                is_kernel=True,
            )
            return
        if kind is DirectiveKind.NONAME:
            if state.compiler is not None:
                self._compile_error(state, "nested : is not supported")
            # Native :NONAME builds no header.  It pushes HERE, which is the
            # definition's execution token, and compiles from there.  Hosted
            # IR stays buffered until ';', which claims the code slot at that
            # same address.
            self._preflight_dictionary_growth(CELL_BYTES, state.context)
            xt = self.dictionary.here
            if self.dictionary.live_word(xt) is not None:
                self._compile_error(
                    state,
                    ":NONAME would overlap a live execution token",
                )
            state.context.data.push(xt)
            state.compiler = _Compiler(
                _ANONYMOUS_NAME,
                self._token_location(state),
                anonymous_xt=xt,
            )
            return

        if kind is DirectiveKind.LEFT_BRACKET:
            if state.compiler is not None:
                state.compiler.compile_mode = False
            return
        if kind is DirectiveKind.RIGHT_BRACKET:
            if state.compiler is None:
                self._compile_error(state, "] requires an open definition")
            state.compiler.compile_mode = True
            return

        if kind is DirectiveKind.BRACKET_CHAR:
            token = self.parse_input_word()
            if not token:
                return
            compiler = state.compiler
            if compiler is None or not compiler.compile_mode:
                self._compile_error(state, "[CHAR] is compile-only")
            compiler.operations.append(Literal(token[0]))
            return

        if kind is DirectiveKind.LITERAL:
            # BIOS LITERAL compiles the top cell into the open definition, so
            # `[ ... ] LITERAL` folds a value computed while interpreting.
            compiler = state.compiler
            if compiler is None or not compiler.compile_mode:
                self._compile_error(state, "LITERAL is compile-only")
            compiler.operations.append(Literal(state.context.data.peek()))
            state.context.data.pop()
            return

        if kind is DirectiveKind.TO:
            name = self._parse_required_word(state, "TO")
            try:
                target = self.dictionary.find(name)
            except ValueError:
                target = None
            if target is None:
                self._compile_error(state, f"TO target {name!r} is undefined")
            if not isinstance(target.implementation, ValueDefinition):
                self._compile_error(
                    state,
                    f"TO requires a VALUE target, got {target.name!r}",
                )
            address = target.body_address
            if state.compiler is not None and state.compiler.compile_mode:
                state.compiler.operations.append(StoreValue(address))
            else:
                value = state.context.data.peek()
                self.memory.write64(address, value)
                state.context.data.pop()
            return

        compiler = state.compiler
        if kind is DirectiveKind.IF and compiler is None:
            compiler = _Compiler(
                b"<interpret-if>",
                self._token_location(state),
                temporary_checkpoint=self.dictionary.checkpoint(),
            )
            state.compiler = compiler
        if compiler is None or not compiler.compile_mode:
            owner = "+LOOP" if kind is DirectiveKind.PLUS_LOOP else kind.name
            self._compile_error(state, f"{owner} is compile-only")

        if kind is DirectiveKind.SEMICOLON:
            if compiler.is_kernel:
                state.compiler = None
                self._compile_error(
                    state,
                    "; cannot terminate KERNEL: (use ;KERNEL)",
                )
            if compiler.temporary:
                self._compile_error(
                    state,
                    "; cannot terminate a temporary interpret IF",
                )
            if compiler.controls:
                self._compile_error(state, "; has unresolved control flow")
            if compiler.anonymous_xt is not None:
                self._publish_anonymous_word(compiler, state)
                return
            operations = tuple((*compiler.operations, Return()))
            word = self._define_dictionary_word(
                compiler.name,
                ColonDefinition(operations),
                initial_body=bytes(compiler.literal_pool),
                context=state.context,
            )
            state.definitions.append(word)
            state.compiler = None
            # As in the BIOS, ``;`` publishes the colon name and makes the
            # index notification check as its last step.
            notification = self.take_dictionary_index_notification()
            if notification:
                self._run_evaluated_word(
                    self.dictionary.resolve(notification), state,
                )
        elif kind is DirectiveKind.SEMI_KERNEL:
            if not compiler.is_kernel:
                self._compile_error(state, ";KERNEL requires an open KERNEL:")
            if compiler.controls:
                state.compiler = None
                self._compile_error(state, ";KERNEL has unresolved control flow")
            operations = tuple((*compiler.operations, Return()))
            word = self._define_dictionary_word(
                compiler.name,
                ColonDefinition(operations, is_kernel=True),
                context=state.context,
            )
            state.definitions.append(word)
            state.compiler = None
            notification = self.take_dictionary_index_notification()
            if notification:
                self._run_evaluated_word(
                    self.dictionary.resolve(notification), state,
                )
        elif kind is DirectiveKind.IF:
            compiler.operations.append(BranchZero(0))
            compiler.controls.append(_IfFrame(len(compiler.operations) - 1))
        elif kind is DirectiveKind.ELSE:
            frame = self._require_if_frame(state, allow_else=False)
            compiler.operations.append(Branch(0))
            else_index = len(compiler.operations) - 1
            compiler.operations[frame.branch_index] = BranchZero(else_index + 1)
            frame.branch_index = else_index
            frame.has_else = True
        elif kind is DirectiveKind.THEN:
            frame = self._require_if_frame(state, allow_else=True)
            target = len(compiler.operations)
            compiler.operations[frame.branch_index] = (
                Branch(target) if frame.has_else else BranchZero(target)
            )
            compiler.controls.pop()
            if compiler.temporary and not compiler.controls:
                self._execute_temporary_compiler(compiler, state)
        elif kind is DirectiveKind.CASE:
            compiler.controls.append(_CaseFrame())
        elif kind is DirectiveKind.OF:
            if not compiler.controls or not isinstance(
                compiler.controls[-1], _CaseFrame
            ):
                self._compile_error(state, "OF has no matching CASE")
            case = compiler.controls[-1]
            assert isinstance(case, _CaseFrame)
            for name in (b"OVER", b"="):
                word = self.dictionary.find(name)
                if word is None:
                    raise AssertionError(f"core word {name!r} is unavailable")
                compiler.operations.append(Call(word.xt))
            compiler.operations.append(BranchZero(0))
            false_index = len(compiler.operations) - 1
            drop = self.dictionary.find(b"DROP")
            if drop is None:
                raise AssertionError("core word b'DROP' is unavailable")
            compiler.operations.append(Call(drop.xt))
            compiler.controls.append(_OfFrame(case, false_index))
        elif kind is DirectiveKind.ENDOF:
            if not compiler.controls or not isinstance(
                compiler.controls[-1], _OfFrame
            ):
                self._compile_error(state, "ENDOF has no matching OF")
            frame = compiler.controls.pop()
            assert isinstance(frame, _OfFrame)
            compiler.operations.append(Branch(0))
            frame.case.end_indices.append(len(compiler.operations) - 1)
            compiler.operations[frame.false_index] = BranchZero(
                len(compiler.operations)
            )
        elif kind is DirectiveKind.ENDCASE:
            if not compiler.controls or not isinstance(
                compiler.controls[-1], _CaseFrame
            ):
                self._compile_error(state, "ENDCASE has no matching CASE")
            frame = compiler.controls.pop()
            assert isinstance(frame, _CaseFrame)
            drop = self.dictionary.find(b"DROP")
            if drop is None:
                raise AssertionError("core word b'DROP' is unavailable")
            compiler.operations.append(Call(drop.xt))
            exit_target = len(compiler.operations)
            for end_index in frame.end_indices:
                compiler.operations[end_index] = Branch(exit_target)
        elif kind is DirectiveKind.RECURSE:
            if compiler.temporary:
                self._compile_error(
                    state,
                    "RECURSE requires a colon definition",
                )
            compiler.operations.append(CallSelf())
        elif kind is DirectiveKind.BEGIN:
            compiler.controls.append(_BeginFrame(len(compiler.operations)))
        elif kind is DirectiveKind.UNTIL:
            frame = self._require_begin_frame(state, owner="UNTIL")
            compiler.controls.pop()
            compiler.operations.append(BranchZero(frame.body_target))
        elif kind is DirectiveKind.AGAIN:
            frame = self._require_begin_frame(state, owner="AGAIN")
            compiler.controls.pop()
            compiler.operations.append(Branch(frame.body_target))
        elif kind is DirectiveKind.WHILE:
            frame = self._require_begin_frame(state, owner="WHILE")
            compiler.controls.pop()
            compiler.operations.append(BranchZero(0))
            compiler.controls.append(
                _WhileFrame(
                    body_target=frame.body_target,
                    branch_index=len(compiler.operations) - 1,
                )
            )
        elif kind is DirectiveKind.REPEAT:
            frame = self._require_while_frame(state)
            compiler.controls.pop()
            compiler.operations.append(Branch(frame.body_target))
            compiler.operations[frame.branch_index] = BranchZero(
                len(compiler.operations)
            )
        elif kind is DirectiveKind.EXIT:
            compiler.operations.append(Return())
        elif kind is DirectiveKind.TO_R:
            compiler.operations.append(RPush())
        elif kind is DirectiveKind.R_FROM:
            compiler.operations.append(RPop())
        elif kind is DirectiveKind.R_FETCH:
            compiler.operations.append(RPeek())
        elif kind is DirectiveKind.TWO_TO_R:
            compiler.operations.append(RPushPair())
        elif kind is DirectiveKind.TWO_R_FROM:
            compiler.operations.append(RPopPair())
        elif kind is DirectiveKind.TWO_R_FETCH:
            compiler.operations.append(RPeekPair())
        elif kind is DirectiveKind.DO:
            compiler.operations.append(Do())
            compiler.controls.append(_DoFrame(len(compiler.operations)))
        elif kind is DirectiveKind.QUESTION_DO:
            compiler.operations.append(QuestionDo(0))
            question_index = len(compiler.operations) - 1
            compiler.controls.append(
                _DoFrame(len(compiler.operations), question_index)
            )
        elif kind in (DirectiveKind.LOOP, DirectiveKind.PLUS_LOOP):
            owner = "LOOP" if kind is DirectiveKind.LOOP else "+LOOP"
            if not compiler.controls or not isinstance(
                compiler.controls[-1], _DoFrame
            ):
                self._compile_error(state, f"{owner} has no matching DO")
            frame = compiler.controls.pop()
            assert isinstance(frame, _DoFrame)
            compiler.operations.append(
                Loop(frame.body_target)
                if kind is DirectiveKind.LOOP
                else PlusLoop(frame.body_target)
            )
            exit_target = len(compiler.operations)
            if frame.question_index is not None:
                compiler.operations[frame.question_index] = QuestionDo(
                    exit_target
                )
            for leave_index in frame.leave_indices:
                compiler.operations[leave_index] = Branch(exit_target)
        elif kind is DirectiveKind.LEAVE:
            frame = next(
                (
                    control
                    for control in reversed(compiler.controls)
                    if isinstance(control, _DoFrame)
                ),
                None,
            )
            if frame is None:
                self._compile_error(state, "LEAVE has no matching DO")
            assert isinstance(frame, _DoFrame)
            compiler.operations.append(Unloop())
            compiler.operations.append(Branch(0))
            frame.leave_indices.append(len(compiler.operations) - 1)
        elif kind is DirectiveKind.UNLOOP:
            compiler.operations.append(Unloop())
        elif kind is DirectiveKind.BRACKET_TICK:
            name = self.parse_input_word()
            word = self.dictionary.find(name) if name else None
            if word is None:
                self.refuse_undefined_name(name, state.context)
            compiler.operations.append(Literal(word.xt))
        elif kind is DirectiveKind.DOES:
            entry_ip = len(compiler.operations) + 2
            compiler.operations.append(InstallDoes(entry_ip))
            compiler.operations.append(Return())
        elif kind is DirectiveKind.SP_STORE:
            compiler.operations.append(RestoreDataStackPointer())
        elif kind is DirectiveKind.RP_STORE:
            compiler.operations.append(RestoreReturnStackPointer())
        else:
            raise AssertionError(f"unhandled directive {kind}")

    def _execute_temporary_compiler(
        self,
        compiler: _Compiler,
        state: _EvaluationState,
    ) -> None:
        """Execute and erase one outer interpret-mode ``IF`` compilation.

        Native BIOS compiles an ordinary interpret-time ``IF`` at the current
        ``HERE``, switches back to interpretation at the outer ``THEN``, calls
        that anonymous code, clears its bytes, and restores ``HERE``.  Hosted
        IR needs no published dictionary header, but it still materializes a
        private code slot and literal pool so ``S"`` addresses and nested
        colon continuations have the same lifetime boundary.
        """

        if state.compiler is not compiler or not compiler.temporary:
            raise AssertionError("temporary compiler is not the active compiler")
        if compiler.controls:
            raise AssertionError("temporary compiler still has open controls")

        checkpoint = compiler.temporary_checkpoint
        assert checkpoint is not None
        state.compiler = None
        scratch_start = self.dictionary.here
        scratch_limit = scratch_start
        transient: Word | None = None
        identity_corrupted = False
        try:
            if scratch_start in self._transient_words:
                raise ExecutionError(
                    "temporary interpret IF overlaps an active anonymous word"
                )
            try:
                self.dictionary.resolve(scratch_start)
            except KeyError:
                pass
            else:
                raise ExecutionError(
                    "temporary interpret IF overlaps a live execution token"
                )

            literal_pool = bytes(compiler.literal_pool)
            width = CELL_BYTES + len(literal_pool)
            self._preflight_dictionary_growth(width, state.context)
            self.dictionary.allot(width)
            scratch_limit = scratch_start + width
            self.memory.fill(scratch_start, width, 0)
            if literal_pool:
                self.memory.write_bytes(scratch_start + CELL_BYTES, literal_pool)

            transient = Word(
                name=b"<interpret-if>",
                header_address=scratch_start,
                xt=scratch_start,
                immediate=False,
                implementation=ColonDefinition(
                    tuple((*compiler.operations, Return()))
                ),
            )
            self._transient_words[scratch_start] = transient
            self._run_evaluated_word(transient, state)
        finally:
            if transient is not None:
                removed = self._transient_words.pop(transient.xt, None)
                if removed is not transient:
                    identity_corrupted = True
            self._discard_temporary_compiler(
                compiler,
                state,
                clear_start=scratch_start,
                clear_limit=scratch_limit,
            )
            if identity_corrupted:
                raise AssertionError(
                    "temporary interpret IF identity was corrupted"
                )

    def _discard_temporary_compiler(
        self,
        compiler: _Compiler,
        state: _EvaluationState | None = None,
        *,
        clear_start: int | None = None,
        clear_limit: int | None = None,
    ) -> None:
        """Roll back one anonymous compiler and optionally erase its bytes."""

        checkpoint = compiler.temporary_checkpoint
        if checkpoint is None:
            return

        observed_here = self.dictionary.here
        erase_start = clear_start
        erase_limit = clear_limit
        if erase_start is not None and erase_limit is not None:
            candidate_limit = max(erase_limit, observed_here)
            for region in self.memory.regions:
                if (
                    region.base <= checkpoint.here
                    and candidate_limit <= region.limit
                ):
                    erase_start = checkpoint.here
                    erase_limit = candidate_limit
                    break

        if self.dictionary.rollback(checkpoint):
            # Removing a word can uncover an older binding of its name, which
            # only a rebuild restores.  With no word removed the bindings, and
            # so the incrementally maintained index, are unchanged, and BIOS
            # THEN likewise only clears the temporary bytes and restores HERE.
            self.dictionary_index.rebuild()
        compiler.temporary_checkpoint = None
        if (
            erase_start is not None
            and erase_limit is not None
            and erase_limit > erase_start
        ):
            self.memory.fill(erase_start, erase_limit - erase_start, 0)
        if state is not None and state.definitions:
            # BIOS gives every physical EVALUATE a fresh result ledger while
            # its compiler persists across calls.  Retain entries by live
            # word identity after rollback instead of applying an opening
            # call's list offset to the closing call's unrelated ledger.
            live_by_xt = {word.xt: word for word in self.dictionary.words}
            state.definitions[:] = [
                word
                for word in state.definitions
                if live_by_xt.get(word.xt) is word
            ]

    def _execute_guarded(
        self,
        word: Word,
        context: ExecutionContext,
        meter: _StepMeter,
        *,
        allow_idle: bool = False,
        starting_steps: int = 0,
        quantum_steps: int | None = None,
        machine_quantum_instructions: int | None = None,
        publish: bool = True,
        task_slot: bool = False,
    ) -> _SuspendedExecution | None:
        """Execute atomically with respect to internal return-stack state.

        A suspension is the host's to resume unless ``publish`` is false,
        as for a worker's job, which the core scheduler holds. A task slot's
        dispatch (``task_slot``) detaches where the slot calls TASK-YIELD.
        """

        context._require_reusable()
        return_snapshot = self._stack_snapshot(context.returns)
        capture_checkpoint = context.returns.pointer_capture_checkpoint()
        root_id = self._allocate_dispatch_root_id()
        frame = _DispatchFrame(context, meter, root_id)
        preserve_capture_evidence = False
        completed_successfully = False
        primary_error: BaseException | None = None
        suspended: _SuspendedExecution | None = None
        machine_outer = not self._active_dispatches
        self._active_dispatches.append(frame)
        try:
            if machine_outer and self._machine_owner is not None:
                self._machine_owner.begin_turn(machine_quantum_instructions)
            cursor = self._execute_top(
                word,
                context,
                meter,
                root_id=root_id,
                allow_idle=allow_idle,
                quantum_limit=(
                    None if quantum_steps is None else meter.steps + quantum_steps
                ),
                task_slot=task_slot,
            )
            if cursor is None:
                completed_successfully = True
            else:
                handle = self._allocate_suspension_handle()
                suspended = _SuspendedExecution(
                    handle=handle,
                    context=context,
                    meter=meter,
                    starting_steps=starting_steps,
                    root_id=root_id,
                    cursor=cursor,
                    return_snapshot=return_snapshot,
                    capture_checkpoint=capture_checkpoint,
                    had_pointer_capture=(
                        context.returns.has_pointer_captures_after(
                            capture_checkpoint
                        )
                    ),
                    blocked_data_snapshot=self._stack_snapshot(context.data),
                    blocked_return_snapshot=self._stack_snapshot(context.returns),
                    quantum_steps=quantum_steps,
                    machine_quantum_instructions=machine_quantum_instructions,
                )
                context._lease_for_suspension(handle.sequence)
                if publish:
                    self._suspended_execution = suspended
                preserve_capture_evidence = True
        except _GuestControlTransfer as transfer:
            primary_error = transfer
            if transfer.context is not context:
                if context.returns.has_pointer_captures_after(
                    capture_checkpoint
                ):
                    context._mark_host_control_fault(transfer)
                context.returns.restore(return_snapshot)
                raise
            if transfer.root_id != root_id:
                preserve_capture_evidence = True
                raise
            primary_error = None
            # A nested public call executed through this frame's exact guest
            # root after RP! discarded its own Python dispatch boundary.  The
            # nested loop has already completed this semantic dispatch.
            completed_successfully = True
        except _GuestFaultRequest as request:
            primary_error = request
            # A nested public execute/evaluate boundary must not install a
            # fresh fault continuation above an older guest CATCH.  Remove
            # only this nested dispatch's internal return state and let the
            # request reach the outer semantic loop that owns that CATCH.
            capture_generation = context.returns.pointer_capture_checkpoint()
            if request.context is not context:
                if context.returns.has_pointer_captures_after(
                    capture_checkpoint
                ):
                    context._mark_host_control_fault(request)
                context.returns.restore(return_snapshot)
                raise
            context.returns.restore(return_snapshot)
            context.returns.restore_pointer_captures(capture_generation)
            preserve_capture_evidence = True
            raise
        except ForthAbort as exc:
            primary_error = exc
            if self.active_core == 0:
                self._fail_closed_active_bios_evaluator()
            if context.returns.has_pointer_captures_after(capture_checkpoint):
                context._mark_host_control_fault(exc)
            # Normalize a direct host primitive ForthAbort to the same
            # complete-task reset as the BIOS word.
            if not exc.reset_origin(context):
                context.returns.restore(return_snapshot)
            raise
        except BaseException as exc:
            primary_error = exc
            if self.active_core == 0:
                self._fail_closed_active_bios_evaluator()
            if context.returns.has_pointer_captures_after(capture_checkpoint):
                context._mark_host_control_fault(exc)
            context.returns.restore(return_snapshot)
            raise
        finally:
            if completed_successfully:
                if self._has_older_dispatch(
                    context
                ) or self._has_active_evaluation(context):
                    preserve_capture_evidence = True
            if not preserve_capture_evidence:
                context.returns.restore_pointer_captures(capture_checkpoint)
            if machine_outer and suspended is None:
                self._finish_machine_dispatch(primary_error)
            active = self._active_dispatches.pop()
            if active is not frame:
                raise AssertionError("active semantic dispatch stack is corrupted")
            self._maybe_clear_stack_fault_reserve(context)
        return suspended

    def _resume_guarded(
        self,
        suspended: _SuspendedExecution,
        *,
        task_slot: bool = False,
    ) -> _DispatchCursor | _MachineCursor | None:
        """Continue a detached dispatch under its original host guard; a
        task slot's runs nested in the foreground's, as PAUSE runs it, so
        the machine owner's turn stays the foreground's."""

        context = suspended.context
        resume_capture_checkpoint = (
            context.returns.pointer_capture_checkpoint()
        )
        frame = _DispatchFrame(context, suspended.meter, suspended.root_id)
        preserve_capture_evidence = False
        completed_successfully = False
        primary_error: BaseException | None = None
        cursor: _DispatchCursor | _MachineCursor | None = None
        machine_outer = not self._active_dispatches
        self._active_dispatches.append(frame)
        try:
            if machine_outer and self._machine_owner is not None:
                self._machine_owner.begin_turn(suspended.machine_quantum_instructions)
            cursor = self._execute_top(
                None,
                context,
                suspended.meter,
                root_id=suspended.root_id,
                resume_cursor=suspended.cursor,
                allow_idle=not task_slot,
                quantum_limit=(
                    None
                    if suspended.quantum_steps is None
                    else suspended.meter.steps + suspended.quantum_steps
                ),
                task_slot=task_slot,
            )
            suspended.had_pointer_capture = (
                suspended.had_pointer_capture
                or context.returns.has_pointer_captures_after(
                    resume_capture_checkpoint
                )
            )
            completed_successfully = cursor is None
            if cursor is not None:
                preserve_capture_evidence = True
        except _GuestControlTransfer as transfer:
            primary_error = transfer
            suspended.had_pointer_capture = (
                suspended.had_pointer_capture
                or context.returns.has_pointer_captures_after(
                    resume_capture_checkpoint
                )
            )
            if transfer.context is not context:
                if suspended.had_pointer_capture:
                    context._mark_host_control_fault(transfer)
                context.returns.restore(suspended.return_snapshot)
                raise
            if transfer.root_id != suspended.root_id:
                if suspended.had_pointer_capture:
                    context._mark_host_control_fault(transfer)
                preserve_capture_evidence = True
                raise
            completed_successfully = True
            primary_error = None
            cursor = None
        except _GuestFaultRequest as request:
            primary_error = request
            suspended.had_pointer_capture = (
                suspended.had_pointer_capture
                or context.returns.has_pointer_captures_after(
                    resume_capture_checkpoint
                )
            )
            if request.context is not context:
                if suspended.had_pointer_capture:
                    context._mark_host_control_fault(request)
                context.returns.restore(suspended.return_snapshot)
                raise
            context.returns.restore(suspended.return_snapshot)
            if suspended.had_pointer_capture:
                context._mark_host_control_fault(request)
            preserve_capture_evidence = True
            raise
        except ForthAbort as exc:
            primary_error = exc
            if self.active_core == 0:
                self._fail_closed_active_bios_evaluator()
            suspended.had_pointer_capture = (
                suspended.had_pointer_capture
                or context.returns.has_pointer_captures_after(
                    resume_capture_checkpoint
                )
            )
            if suspended.had_pointer_capture:
                context._mark_host_control_fault(exc)
            if not exc.reset_origin(context):
                context.returns.restore(suspended.return_snapshot)
            raise
        except BaseException as exc:
            primary_error = exc
            if self.active_core == 0:
                self._fail_closed_active_bios_evaluator()
            suspended.had_pointer_capture = (
                suspended.had_pointer_capture
                or context.returns.has_pointer_captures_after(
                    resume_capture_checkpoint
                )
            )
            if suspended.had_pointer_capture:
                context._mark_host_control_fault(exc)
            context.returns.restore(suspended.return_snapshot)
            raise
        finally:
            if completed_successfully and (
                self._has_older_dispatch(context)
                or self._has_active_evaluation(context)
            ):
                preserve_capture_evidence = True
            if not preserve_capture_evidence:
                context.returns.restore_pointer_captures(
                    suspended.capture_checkpoint
                )
            if machine_outer and (primary_error is not None or cursor is None):
                self._finish_machine_dispatch(primary_error)
            active = self._active_dispatches.pop()
            if active is not frame:
                raise AssertionError("active semantic dispatch stack is corrupted")
            self._maybe_clear_stack_fault_reserve(context)
        return cursor

    def _execute_guest_fault_guarded(
        self,
        request: _GuestFaultRequest,
        context: ExecutionContext,
        meter: _StepMeter,
    ) -> None:
        """Enter a top-level fault callback with ordinary host escape guards."""

        context._require_reusable()
        return_snapshot = context.returns.snapshot()
        capture_checkpoint = context.returns.pointer_capture_checkpoint()
        root_id = self._allocate_dispatch_root_id()
        frame = _DispatchFrame(context, meter, root_id)
        preserve_capture_evidence = False
        self._active_dispatches.append(frame)
        try:
            self._execute_top(
                None,
                context,
                meter,
                root_id=root_id,
                fault_request=request,
            )
        except _GuestControlTransfer as transfer:
            if transfer.context is context:
                preserve_capture_evidence = True
            else:
                if context.returns.has_pointer_captures_after(
                    capture_checkpoint
                ):
                    context._mark_host_control_fault(transfer)
                context.returns.restore(return_snapshot)
            raise
        except ForthAbort as exc:
            self._fail_closed_active_bios_evaluator()
            if context.returns.has_pointer_captures_after(capture_checkpoint):
                context._mark_host_control_fault(exc)
            if not exc.reset_origin(context):
                context.returns.restore(return_snapshot)
            raise
        except BaseException as exc:
            self._fail_closed_active_bios_evaluator()
            if context.returns.has_pointer_captures_after(capture_checkpoint):
                context._mark_host_control_fault(exc)
            context.returns.restore(return_snapshot)
            raise
        finally:
            if not preserve_capture_evidence:
                context.returns.restore_pointer_captures(capture_checkpoint)
            active = self._active_dispatches.pop()
            if active is not frame:
                raise AssertionError("active semantic dispatch stack is corrupted")

    def _abort_guest_fault(
        self,
        abort: FaultAbort,
        context: ExecutionContext,
    ) -> NoReturn:
        self.write_uart_bytes(abort.report)
        self.abort_task(context, abort.message)

    def _begin_guest_fault(
        self,
        request: _GuestFaultRequest,
        context: ExecutionContext,
        meter: _StepMeter,
    ) -> tuple[Word, int]:
        """Enter the callback behind a THROW-discardable fail-closed frame."""

        if request.context is not context:
            raise ExecutionError(
                "guest fault crossed into a different execution context"
            )
        abort = request.abort
        if context.returns.has_fault_abort_continuation():
            self._abort_guest_fault(abort, context)
        if request.xt == 0:
            self._abort_guest_fault(abort, context)
        try:
            target = self._resolve_dispatch_word(request.xt)
        except KeyError:
            raise ExecutionError(
                "guest fault callback is not a live execution token: "
                f"0x{request.xt:016x}"
            ) from None

        if request.stack_fault:
            self._enter_stack_fault_reserve(context)
        try:
            if request.code is not None:
                context.data.push(u64(request.code))
            context.returns.push_continuation(
                target.xt,
                0,
                fault_abort=abort,
            )
            entry_ip = 0
            while True:
                implementation = target.implementation
                if isinstance(implementation, ConstantDefinition):
                    meter.tick()
                    context.data.push(implementation.value)
                    self._abort_guest_fault(abort, context)
                if isinstance(implementation, ValueDefinition):
                    meter.tick()
                    context.data.push(self.memory.read64(target.body_address))
                    self._abort_guest_fault(abort, context)
                if isinstance(implementation, CreatedDefinition):
                    meter.tick()
                    context.data.push(target.body_address)
                    if implementation.action is None:
                        self._abort_guest_fault(abort, context)
                    target, entry_ip = self._resolve_does_entry(implementation.action)
                    break
                if not isinstance(implementation, PrimitiveDefinition):
                    break
                meter.tick()
                try:
                    invocation = self._invoke_primitive(implementation, context)
                except _GuestFaultRequest as nested:
                    self._abort_guest_fault(nested.abort, context)
                if invocation is None:
                    self._abort_guest_fault(abort, context)
                if not isinstance(invocation, Invoke):
                    raise ExecutionError("primitive returned an invalid control result")
                target = self._resolve_dispatch_word(invocation.xt)
        except (StackOverflow, StackUnderflow):
            self._abort_guest_fault(abort, context)

        if not isinstance(target.implementation, ColonDefinition):
            raise ExecutionError(
                f"dictionary fault callback {target.name!r} is not executable"
            )
        return target, entry_ip

    def _execute_top(
        self,
        word: Word | None,
        context: ExecutionContext,
        meter: _StepMeter,
        *,
        root_id: int,
        fault_request: _GuestFaultRequest | None = None,
        resume_cursor: _DispatchCursor | _MachineCursor | None = None,
        allow_idle: bool = False,
        quantum_limit: int | None = None,
        task_slot: bool = False,
    ) -> _DispatchCursor | _MachineCursor | None:
        fault_entry = fault_request is not None
        # A task slot's dispatch detaches where the slot yields, once control
        # is back in the slot's own frame (HostedTasks.task_yield).
        slot_depth = len(self._active_dispatches) if task_slot else None
        # A machine routine may yield its host turn only where an IDL could
        # suspend: the outermost dispatch, outside source evaluation.
        machine_can_yield = (allow_idle and len(self._active_dispatches) == 1
                             and not self._active_input_states)
        # Where a turn of a machine with several cores can end at a call, so
        # that a primitive polling a held lock runs again at the next turn.
        turn_can_end = (
            self._cores is not None
            and allow_idle
            and quantum_limit is not None
            and len(self._active_dispatches) == 1
            and self._input_allows_detach()
        )
        # Where core 0's turn runs in a dispatch that cannot detach, as in a
        # word a guest EVALUATE runs, the turn ends in place: the other
        # cores take their turns there (HostedCores.preempt_inline).
        cores = self._cores
        inline_turns = (
            cores is not None
            and not turn_can_end
            and cores.turn_meter is meter
            and cores.active == 0
        )
        if resume_cursor is not None:
            if word is not None or fault_request is not None:
                raise AssertionError("resumed dispatch cannot have a new entry target")
            if type(resume_cursor) is _MachineCursor:
                owner = self._machine_owner
                flow = self._machine_flow(
                    lambda: owner.advance(resume_cursor.entry, context, meter, machine_can_yield),
                    context, meter, root_id, machine_can_yield)
                if flow is _DISPATCH_DONE:
                    return None
                if type(flow) is _MachineCursor:
                    return flow
                current, ip = flow
            else:
                current = self._resolve_dispatch_word(resume_cursor.xt)
                if not isinstance(current.implementation, ColonDefinition):
                    raise ExecutionError("suspended definition is no longer executable")
                ip = resume_cursor.ip
        else:
            current = None
            ip = 0
        if resume_cursor is None and fault_request is not None:
            target, entry_ip = self._begin_guest_fault(
                fault_request,
                context,
                meter,
            )
        elif resume_cursor is None:
            if word is None:
                raise AssertionError("ordinary dispatch requires a target word")
            target = word
            entry_ip = 0
            try:
                while True:
                    implementation = target.implementation
                    if type(implementation) is RoutineDefinition:
                        meter.tick()
                        flow = self._machine_call(target, context, meter, RoutineRoot(root_id),
                                                  root_id, machine_can_yield)
                        if flow is _DISPATCH_DONE:
                            return None
                        if type(flow) is _MachineCursor:
                            return flow
                        target, entry_ip = flow
                        fault_entry = True
                        break
                    if isinstance(implementation, ConstantDefinition):
                        meter.tick()
                        context.data.push(implementation.value)
                        return
                    if isinstance(implementation, ValueDefinition):
                        meter.tick()
                        context.data.push(self.memory.read64(target.body_address))
                        return
                    if isinstance(implementation, CreatedDefinition):
                        meter.tick()
                        context.data.push(target.body_address)
                        if implementation.action is None:
                            return
                        target, entry_ip = self._resolve_does_entry(
                            implementation.action
                        )
                        break
                    if not isinstance(implementation, PrimitiveDefinition):
                        break
                    meter.tick()
                    try:
                        invocation = self._invoke_primitive(implementation, context)
                    except _GuestFaultRequest as request:
                        if request.context is not context:
                            raise
                        if self._has_older_dispatch(context):
                            raise
                        target, entry_ip = self._begin_guest_fault(
                            request,
                            context,
                            meter,
                        )
                        fault_entry = True
                        break
                    if invocation is None:
                        return
                    if not isinstance(invocation, Invoke):
                        raise ExecutionError("primitive returned an invalid control result")
                    target = self._resolve_dispatch_word(invocation.xt)
            except (StackOverflow, StackUnderflow) as exc:
                if self.active_core >= self._num_full:
                    raise
                request = self._stack_fault_request(exc, context)
                if self._has_older_dispatch(context):
                    raise request from None
                target, entry_ip = self._begin_guest_fault(
                    request,
                    context,
                    meter,
                )
                fault_entry = True

        if resume_cursor is None:
            if not isinstance(target.implementation, ColonDefinition):
                raise ExecutionError(f"word {target.name!r} is not executable")
            if (
                not fault_entry
                and target.implementation.is_kernel
                and self.active_core < self._num_full
            ):
                fault = IllegalInstructionFault(
                    f"microcore kernel {target.name!r} cannot execute on full core {self.active_core}"
                )
                request = self._instruction_fault_request(fault, context)
                if self._has_older_dispatch(context):
                    raise request
                target, entry_ip = self._begin_guest_fault(
                    request,
                    context,
                    meter,
                )
                fault_entry = True
            if not fault_entry:
                try:
                    context.returns.push_continuation(
                        target.xt,
                        entry_ip,
                        root=True,
                        dispatch_id=root_id,
                    )
                except (StackOverflow, StackUnderflow) as exc:
                    if self.active_core >= self._num_full:
                        raise
                    request = self._stack_fault_request(exc, context)
                    if self._has_older_dispatch(context):
                        raise request from None
                    target, entry_ip = self._begin_guest_fault(
                        request,
                        context,
                        meter,
                    )
            current = target
            ip = entry_ip

        assert current is not None

        while True:
            definition = current.implementation
            if not isinstance(definition, ColonDefinition):
                raise ExecutionError("semantic dispatch entered a non-colon word")
            if not 0 <= ip < len(definition.operations):
                raise ExecutionError(
                    f"instruction pointer {ip} escaped definition {current.name!r}"
                )

            # Only this outer dispatcher owns a detachable Python boundary.
            # In particular, do not unwind EVALUATE or an accelerator callback:
            # its parser, checked-loader cleanup, and nested CATCH roots must
            # complete normally before their caller can retain this cursor.
            if (
                allow_idle
                and quantum_limit is not None
                and (meter.steps >= quantum_limit or self._turn_end_requested)
                and len(self._active_dispatches) == 1
                and self._input_allows_detach()
            ):
                return _DispatchCursor(current.xt, ip, host_yield=True)
            if inline_turns and meter.steps >= cores.turn_deadline:
                cores.preempt_inline(meter)
            if (
                slot_depth is not None
                and self._task_yield_requested
                and len(self._active_dispatches) == slot_depth
            ):
                self._task_yield_requested = False
                return _DispatchCursor(current.xt, ip, host_yield=True)

            try:
                if ip == 0 and self._try_colon_accelerator(
                    current,
                    context,
                    meter,
                ):
                    # An accelerator represents the complete colon body, including
                    # its final Return.  Resume through the same continuation that
                    # the unchanged definition would have consumed.
                    flow = self._machine_return_flow(context, meter, root_id, machine_can_yield)
                    if flow is not None:
                        if flow is _DISPATCH_DONE:
                            return None
                        if type(flow) is _MachineCursor:
                            return flow
                        current, ip = flow
                        continue
                    continuation = context.returns.pop_continuation()
                    if continuation.fault_abort is not None:
                        self._abort_guest_fault(continuation.fault_abort, context)
                    if continuation.root:
                        if continuation.dispatch_id != root_id:
                            raise _GuestControlTransfer(
                                continuation.dispatch_id,
                                context,
                            )
                        return
                    caller = self._resolve_dispatch_word(continuation.xt)
                    if not isinstance(caller.implementation, ColonDefinition):
                        raise ExecutionError(
                            "continuation does not name a colon word"
                        )
                    current = caller
                    ip = int(continuation.ip)
                    continue

                if self._native_execution is not None:
                    native_quantum = (
                        quantum_limit if allow_idle
                        and len(self._active_dispatches) == 1
                        and self._input_allows_detach() else None
                    )
                    if native_quantum is None and inline_turns:
                        native_quantum = cores.turn_deadline
                    owner = self._machine_owner
                    progressed = self._native_execution.run(
                        current, ip, context, meter, native_quantum,
                        0 if owner is None else owner.native_allowance(meter, machine_can_yield),
                    )
                    if progressed is not None:
                        current, ip = progressed
                        handoff = self._native_execution.machine_handoff
                        if handoff is not None:
                            flow = self._native_machine_handoff(
                                handoff, current, ip, context, meter, root_id, machine_can_yield)
                            if flow is _DISPATCH_DONE:
                                return None
                            if type(flow) is _MachineCursor:
                                return flow
                            current, ip = flow
                        continue

                operation = definition.operations[ip]
                meter.tick()

                if isinstance(operation, Literal):
                    context.data.push(operation.value)
                    ip += 1
                elif isinstance(operation, Call):
                    called = self._resolve_dispatch_word(operation.xt)
                    entered = self._call_from_colon(
                        called,
                        caller=current,
                        return_ip=ip + 1,
                        context=context,
                        meter=meter,
                        machine_can_yield=machine_can_yield,
                        root_id=root_id,
                        turn_can_end=turn_can_end,
                    )
                    if type(entered) is _MachineCursor:
                        return entered
                    if entered is _DISPATCH_DONE:
                        return None
                    if entered is None:
                        ip += 1
                    elif entered is not _CALL_AGAIN:
                        current, ip = entered
                elif isinstance(operation, CallSelf):
                    entered = self._call_from_colon(
                        current,
                        caller=current,
                        return_ip=ip + 1,
                        context=context,
                        meter=meter,
                        machine_can_yield=machine_can_yield,
                        root_id=root_id,
                        turn_can_end=turn_can_end,
                    )
                    if type(entered) is _MachineCursor:
                        return entered
                    if entered is _DISPATCH_DONE:
                        return None
                    if entered is None:
                        ip += 1
                    elif entered is not _CALL_AGAIN:
                        current, ip = entered
                elif isinstance(operation, StoreValue):
                    value = context.data.peek()
                    self.memory.write64(operation.address, value)
                    context.data.pop()
                    ip += 1
                elif isinstance(operation, Branch):
                    ip = operation.target
                elif isinstance(operation, BranchZero):
                    ip = operation.target if context.data.pop() == 0 else ip + 1
                elif isinstance(operation, Idle):
                    if not allow_idle:
                        raise ExecutionError(
                            "IDL cannot suspend source evaluation or a nested host "
                            "dispatch; use run_until_blocked on a compiled word"
                        )
                    self._idle_deadline_ms = None
                    if self._signal_pending():
                        # A pending IPI request ends IDL at once.
                        self._end_sleep()
                        ip += 1
                        continue
                    return _DispatchCursor(current.xt, ip + 1)
                elif isinstance(operation, IdleUntil):
                    deadline = context.data.pop()
                    ip += 1
                    if (
                        allow_idle
                        and deadline > self.rtc.uptime_ms
                        and not self._signal_pending()
                    ):
                        self._idle_deadline_ms = deadline
                        return _DispatchCursor(current.xt, ip)
                    if deadline != 0:
                        if (
                            inline_turns
                            and deadline > self.rtc.uptime_ms
                            and not self._signal_pending()
                        ):
                            # The sleep cannot suspend here: core 0's turn ends
                            # in place, the other cores take theirs, and the
                            # sleep ends early, as it may.
                            cores.preempt_inline(meter)
                        # The sleep ends at once, at its deadline or at a pending
                        # IPI request, and takes what is pending, as the BIOS's
                        # IDLE-UNTIL does; a zero deadline never sleeps.
                        self._end_sleep()
                elif isinstance(operation, UartReadAttempt):
                    if self.active_core != 0:
                        request = self._core0_only_fault(context, "terminal input")
                        if self._has_older_dispatch(context):
                            raise request
                        current, ip = self._begin_guest_fault(request, context, meter)
                        continue
                    # Native KEY flushes its buffered TX stream before polling.
                    # Hosted UART output is published immediately, so that flush
                    # has no stateful counterpart here.
                    value = self._take_uart_input_byte()
                    if value is None:
                        context.data.push(0)
                    else:
                        context.data.push(value)
                        context.data.push(MASK64)
                    ip += 1
                elif isinstance(operation, RPush):
                    value = context.data.peek()
                    context.returns.push(value)
                    context.data.pop()
                    ip += 1
                elif isinstance(operation, RPop):
                    value = context.returns.peek_for_pop()
                    context.data.require_push_capacity(1)
                    context.returns.pop()
                    context.data.push(value)
                    ip += 1
                elif isinstance(operation, RPeek):
                    context.data.push(context.returns.peek())
                    ip += 1
                elif isinstance(operation, RPushPair):
                    # Preflight both stacks before consuming either source cell.
                    context.returns.require_push_capacity(2)
                    first, second = context.data.pop_pair("2>R")
                    context.returns.push_pair(first, second)
                    ip += 1
                elif isinstance(operation, RPopPair):
                    # Shape and destination checks make the cross-stack transfer
                    # fail without partially consuming the ordered pair.
                    first, second = context.returns.peek_pair("2R>")
                    context.data.require_push_capacity(2)
                    context.returns.pop_pair("2R>")
                    context.data.push_pair(first, second)
                    ip += 1
                elif isinstance(operation, RPeekPair):
                    first, second = context.returns.peek_pair("2R@")
                    context.data.require_push_capacity(2)
                    context.data.push_pair(first, second)
                    ip += 1
                elif isinstance(operation, Do):
                    index = context.data.peek(0)
                    limit = context.data.peek(1)
                    context.returns.require_push_capacity(2)
                    context.data.pop_pair("DO")
                    context.returns.enter_do(limit, index)
                    ip += 1
                elif isinstance(operation, QuestionDo):
                    index = context.data.peek(0)
                    limit = context.data.peek(1)
                    if index == limit:
                        context.data.pop_pair("?DO")
                        ip = operation.target
                    else:
                        context.returns.require_push_capacity(2)
                        context.data.pop_pair("?DO")
                        context.returns.enter_do(limit, index)
                        ip += 1
                elif isinstance(operation, Loop):
                    ip = operation.target if context.returns.loop() else ip + 1
                elif isinstance(operation, PlusLoop):
                    increment = context.data.peek()
                    repeat = context.returns.plus_loop(increment)
                    context.data.pop()
                    ip = operation.target if repeat else ip + 1
                elif isinstance(operation, Unloop):
                    context.returns.unloop()
                    ip += 1
                elif isinstance(operation, InstallDoes):
                    latest = self.dictionary.latest_word
                    if latest is None or not isinstance(
                        latest.implementation,
                        CreatedDefinition,
                    ):
                        raise ExecutionError(
                            "DOES> requires the latest word to be CREATE-family"
                        )
                    latest.implementation.action = DoesBodyRef(
                        source_xt=current.xt,
                        entry_ip=operation.entry_ip,
                    )
                    if self._native_execution is not None:
                        self._native_execution.invalidate()
                    ip += 1
                elif isinstance(operation, RestoreDataStackPointer):
                    context.data.restore_from_top()
                    self._maybe_clear_stack_fault_reserve(context)
                    ip += 1
                elif isinstance(operation, RestoreReturnStackPointer):
                    pointer = context.data.peek()
                    context.returns.set_pointer(pointer)
                    context.data.pop()
                    self._maybe_clear_stack_fault_reserve(context)
                    ip += 1
                elif isinstance(operation, PushStringLiteral):
                    context.data.push_pair(
                        current.body_address + operation.offset,
                        operation.length,
                    )
                    ip += 1
                elif isinstance(operation, WriteOutput):
                    self.write_uart_bytes(operation.payload)
                    ip += 1
                elif isinstance(operation, AbortIf):
                    if context.data.pop() != 0:
                        self.write_uart_bytes(operation.payload)
                        self.abort_task(context, 'Forth ABORT"')
                    ip += 1
                elif isinstance(operation, Return):
                    flow = self._machine_return_flow(context, meter, root_id, machine_can_yield)
                    if flow is not None:
                        if flow is _DISPATCH_DONE:
                            return None
                        if type(flow) is _MachineCursor:
                            return flow
                        current, ip = flow
                        continue
                    continuation = context.returns.pop_continuation()
                    if continuation.fault_abort is not None:
                        self._abort_guest_fault(continuation.fault_abort, context)
                    if continuation.root:
                        if continuation.dispatch_id != root_id:
                            raise _GuestControlTransfer(
                                continuation.dispatch_id,
                                context,
                            )
                        return
                    caller = self._resolve_dispatch_word(continuation.xt)
                    if not isinstance(caller.implementation, ColonDefinition):
                        raise ExecutionError("continuation does not name a colon word")
                    current = caller
                    ip = int(continuation.ip)
                else:
                    raise ExecutionError(f"unknown semantic operation {operation!r}")
            except (StackOverflow, StackUnderflow) as exc:
                if self.active_core >= self._num_full:
                    raise
                request = self._stack_fault_request(exc, context)
                if self._has_older_dispatch(context):
                    raise request from None
                current, ip = self._begin_guest_fault(request, context, meter)
                continue

    def _try_colon_accelerator(
        self,
        word: Word,
        context: ExecutionContext,
        meter: _StepMeter,
    ) -> bool:
        """Run the identity-bound overlay for ``word`` when it admits this call."""

        accelerator = self._colon_accelerators.get(word.xt)
        if accelerator is None:
            return False
        if accelerator.word is not word:
            # Numeric rollback can reclaim and later reuse an XT.  Never let
            # that new word inherit optimization metadata from its predecessor.
            self._colon_accelerators.pop(word.xt, None)
            return False
        if not accelerator.applicable(context):
            return False
        meter.tick()
        accelerator.callback(context)
        return True

    def _call_from_colon(
        self,
        target: Word,
        *,
        caller: Word,
        return_ip: int,
        context: ExecutionContext,
        meter: _StepMeter,
        machine_can_yield: bool = False,
        root_id: int = 0,
        turn_can_end: bool = False,
    ) -> tuple[Word, int] | _MachineCursor | _DispatchDone | _CallAgain | None:
        # Only the call's own target may be called again: after EXECUTE has
        # taken its token, a later target's retry would repeat it.
        may_call_again = turn_can_end
        while True:
            implementation = target.implementation
            if type(implementation) is RoutineDefinition:
                meter.tick()
                return self._machine_call(
                    target, context, meter, RoutineResume(caller, return_ip),
                    root_id, machine_can_yield,
                )
            if isinstance(implementation, ConstantDefinition):
                meter.tick()
                context.data.push(implementation.value)
                return None
            if isinstance(implementation, ValueDefinition):
                meter.tick()
                context.data.push(self.memory.read64(target.body_address))
                return None
            if isinstance(implementation, CreatedDefinition):
                meter.tick()
                context.data.push(target.body_address)
                if implementation.action is None:
                    return None
                entered = self._resolve_does_entry(implementation.action)
                context.returns.push_continuation(caller.xt, return_ip)
                return entered
            if not isinstance(implementation, PrimitiveDefinition):
                break
            meter.tick()
            self._lock_retry_allowed = may_call_again
            may_call_again = False
            try:
                invocation = self._invoke_primitive(implementation, context)
            except _RetryAtNextTurn:
                return _CALL_AGAIN
            except _GuestFaultRequest as request:
                if request.context is not context:
                    raise
                if self._has_older_dispatch(context):
                    raise
                return self._begin_guest_fault(
                    request,
                    context,
                    meter,
                )
            finally:
                self._lock_retry_allowed = False
            if invocation is None:
                return None
            if not isinstance(invocation, Invoke):
                raise ExecutionError("primitive returned an invalid control result")
            target = self._resolve_dispatch_word(invocation.xt)

        if not isinstance(target.implementation, ColonDefinition):
            raise ExecutionError(f"word {target.name!r} is not executable")
        if target.implementation.is_kernel and self.active_core < self._num_full:
            fault = IllegalInstructionFault(
                f"microcore kernel {target.name!r} cannot execute on full core {self.active_core}"
            )
            request = self._instruction_fault_request(fault, context)
            if self._has_older_dispatch(context):
                raise request
            return self._begin_guest_fault(
                request,
                context,
                meter,
            )
        context.returns.push_continuation(caller.xt, return_ip)
        return target, 0

    def _native_machine_handoff(self, handoff, current, ip, context, meter, root_id, can_yield):
        """Adopt the machine entries a native interval left, then take its next step.

        The native executor stopped at ``current``/``ip``. Entries it began and
        did not finish become the owner's, exactly as if this dispatcher had
        begun them. Returns where Forth continues, a cursor, or _DISPATCH_DONE.
        """

        kind, frames, callback = handoff
        owner = self._machine_owner
        if frames:
            owner.adopt_native(context, [
                (routine, RoutineResume(self._resolve_dispatch_word(caller_xt), caller_ip),
                 frontier, in_callback, site_routine, site, slot, raw, depth)
                for (routine, caller_xt, caller_ip, frontier, in_callback,
                     site_routine, site, slot, raw, depth) in frames
            ])
        native = self._native_execution.extension
        if kind == native.MACHINE_STOPPED_CALL:
            # A routine called natively stopped short of returning.
            resume = RoutineResume(current, ip + 1)
            produce = lambda: owner.settle_native(context, meter, resume, can_yield)
        elif kind == native.MACHINE_STOPPED_RESUME:
            produce = lambda: owner.settle_native_resume(context, meter, can_yield)
        elif kind == native.MACHINE_CALLBACK:
            produce = lambda: owner.native_callback(context, callback)
        elif kind == native.MACHINE_RETURN:
            flow = self._machine_return_flow(context, meter, root_id, can_yield)
            if flow is None:
                raise ExecutionError("a native callback returned into no machine entry")
            return flow
        else:
            # The interval stopped inside a callback; Forth continues there.
            return current, ip
        return self._machine_flow(produce, context, meter, root_id, can_yield)

    def _machine_call(self, target, context, meter, resume, root_id, can_yield):
        owner = self._machine_owner
        if owner is None:
            raise ExecutionError(f"machine routine {target.name!r} has no installed owner")
        return self._machine_flow(
            lambda: owner.call(target, context, meter, resume, can_yield),
            context, meter, root_id, can_yield)

    def _machine_return_flow(self, context, meter, root_id, can_yield):
        """Resume the machine when Forth returns into a machine return; else None."""

        owner = self._machine_owner
        if owner is None or not owner.parked:
            return None
        entry = context.returns._peek_entry(0, "return")
        if type(entry) is not MachineReturn:
            return None
        return self._machine_flow(
            lambda: owner.resume(entry, context, meter, can_yield),
            context, meter, root_id, can_yield)

    def _machine_flow(self, produce, context, meter, root_id, can_yield):
        """Follow machine steps until Forth code runs next.

        Returns the ``(word, ip)`` to continue at, a ``_MachineCursor`` to
        suspend at, or ``_DISPATCH_DONE`` when the dispatch's root returned.
        A machine fault enters the guest fault callback like an instruction
        fault in a primitive.
        """

        owner = self._machine_owner
        while True:
            try:
                step = produce()
            except InstructionFault as fault:
                request = self._instruction_fault_request(fault, context)
                if self._has_older_dispatch(context):
                    raise request from None
                return self._begin_guest_fault(request, context, meter)
            except (StackOverflow, StackUnderflow) as exc:
                request = self._stack_fault_request(exc, context)
                if self._has_older_dispatch(context):
                    raise request from None
                return self._begin_guest_fault(request, context, meter)
            kind = type(step)
            if kind is MachineCallback:
                entered = self._enter_machine_callback(step.word, context, meter, root_id, can_yield)
                if entered is not None:
                    return entered
                # The word finished inline, so control returns to the machine.
                produce = lambda: owner.resume(
                    context.returns._peek_entry(0, "return"), context, meter, can_yield)
                continue
            if kind is MachineYield:
                return _MachineCursor(step.entry)
            if kind is not MachineReturned:
                raise ExecutionError("machine owner returned an unknown step")
            resume = step.resume
            if type(resume) is RoutineResume:
                return resume.caller, resume.ip
            if type(resume) is RoutineRoot:
                if resume.root_id != root_id:
                    raise _GuestControlTransfer(resume.root_id, context)
                return _DISPATCH_DONE
            # Return through whatever the routine's caller left on the stack.
            entry = context.returns._peek_entry(0, "return")
            if type(entry) is MachineReturn:
                produce = lambda entry=entry: owner.resume(entry, context, meter, can_yield)
                continue
            continuation = context.returns.pop_continuation()
            if continuation.fault_abort is not None:
                self._abort_guest_fault(continuation.fault_abort, context)
            if continuation.root:
                if continuation.dispatch_id != root_id:
                    raise _GuestControlTransfer(continuation.dispatch_id, context)
                return _DISPATCH_DONE
            caller = self._resolve_dispatch_word(continuation.xt)
            if not isinstance(caller.implementation, ColonDefinition):
                raise ExecutionError("continuation does not name a colon word")
            return caller, int(continuation.ip)

    def _enter_machine_callback(self, target, context, meter, root_id, can_yield):
        """Start a callback word above its machine return.

        Returns where Forth continues, or None when the word finished inline
        and control goes straight back to the machine.
        """

        while True:
            implementation = target.implementation
            if isinstance(implementation, ColonDefinition):
                return target, 0
            meter.tick()
            if type(implementation) is RoutineDefinition:
                return self._machine_call(target, context, meter, ROUTINE_RETURN, root_id, can_yield)
            if isinstance(implementation, ConstantDefinition):
                context.data.push(implementation.value)
                return None
            if isinstance(implementation, ValueDefinition):
                context.data.push(self.memory.read64(target.body_address))
                return None
            if isinstance(implementation, CreatedDefinition):
                context.data.push(target.body_address)
                if implementation.action is None:
                    return None
                return self._resolve_does_entry(implementation.action)
            if not isinstance(implementation, PrimitiveDefinition):
                raise ExecutionError(f"word {target.name!r} is not executable")
            try:
                invocation = self._invoke_primitive(implementation, context)
            except _GuestFaultRequest as request:
                if request.context is not context or self._has_older_dispatch(context):
                    raise
                return self._begin_guest_fault(request, context, meter)
            if invocation is None:
                return None
            if not isinstance(invocation, Invoke):
                raise ExecutionError("primitive returned an invalid control result")
            target = self._resolve_dispatch_word(invocation.xt)

    def _finish_machine_dispatch(self, primary_error=None) -> None:
        """Cancel machine entries left behind by a finished outermost dispatch."""

        owner = self._machine_owner
        if owner is None:
            return
        try:
            owner.finish_dispatch()
        except BaseException as error:
            if primary_error is None:
                raise
            try:
                BaseException.add_note(
                    primary_error, f"machine entry cleanup also failed: {error!r}")
            except BaseException:
                pass

    def _resolve_does_entry(self, action: DoesBodyRef) -> tuple[Word, int]:
        source = self._resolve_dispatch_word(action.source_xt)
        if not isinstance(source.implementation, ColonDefinition):
            raise ExecutionError("DOES> action does not name a colon definition")
        return source, action.entry_ip

    def _resolve_word(self, name_or_xt: bytes | str | int) -> Word:
        if isinstance(name_or_xt, int):
            return self._resolve_dispatch_word(name_or_xt)
        word = self.dictionary.find(name_or_xt)
        if word is None:
            raise KeyError(f"unknown word {name_or_xt!r}")
        return word

    def _resolve_dispatch_word(self, xt: int) -> Word:
        """Resolve a live word, an active interpret-time ``IF`` body or a
        ``:NONAME`` definition."""

        transient = self._transient_words.get(xt)
        if transient is not None:
            return transient
        if self._anonymous_words:
            anonymous = self._anonymous_word(xt)
            if anonymous is not None:
                return anonymous
        return self.dictionary.resolve(xt)

    def _publish_anonymous_word(
        self,
        compiler: _Compiler,
        state: _EvaluationState,
    ) -> None:
        """Finish one ``:NONAME`` definition at the token it pushed.

        Native BIOS compiles the body at ``HERE`` with no header, so the
        definition has an execution token and no name, link or place in the
        search order, and ``LATEST`` does not move.  Hosted IR materializes
        a code slot and the literal pool at that token, as an interpret-time
        ``IF`` does, and the definition is kept here by its token.

        The token stays executable for as long as its code slot holds the
        tag written below, which is how long the native machine code would
        survive: a rollback alone leaves it, and later compilation over it
        ends it.
        """

        xt = compiler.anonymous_xt
        assert xt is not None
        if self.dictionary.here != xt:
            self._compile_error(
                state,
                ":NONAME body moved HERE away from its execution token",
            )
        tag = ((self._anonymous_serial + 1) << 32) | _ANONYMOUS_SLOT_MARK
        body = tag.to_bytes(CELL_BYTES, "little") + bytes(compiler.literal_pool)
        self._preflight_dictionary_growth(len(body), state.context)
        try:
            # Emitted at HERE as compiled data is, so a body allocation the
            # bytes land on is revoked first.
            self.dictionary.write_transient(body)
            self.dictionary.allot(len(body))
        except OverflowError as exc:
            self._request_dictionary_fault(state.context, str(exc))
        self._anonymous_serial += 1
        word = Word(
            name=_ANONYMOUS_NAME,
            header_address=xt,
            xt=xt,
            immediate=False,
            implementation=ColonDefinition(
                tuple((*compiler.operations, Return()))
            ),
        )
        self._anonymous_words[xt] = (word, tag)
        state.compiler = None
        # Definitions that later compilation ended leave the table when they
        # are next looked up.  One pass each time the table doubles drops
        # those nothing looks up again.
        if len(self._anonymous_words) > 2 * self._anonymous_sweep_size:
            for candidate in tuple(self._anonymous_words):
                self._anonymous_word(candidate)
            self._anonymous_sweep_size = len(self._anonymous_words)

    def _anonymous_word(self, xt: int) -> Word | None:
        """The live ``:NONAME`` definition at this token, if there is one."""

        entry = self._anonymous_words.get(xt)
        if entry is None:
            return None
        word, tag = entry
        try:
            live = self.memory.read64(xt) == tag
        except ExecutionError:
            live = False
        if live and self.dictionary.live_word(xt) is None:
            return word
        # Its code slot was compiled over, or a dictionary word now owns the
        # token.
        del self._anonymous_words[xt]
        return None

    def _meter_for_public_call(
        self,
        step_budget: int | None,
    ) -> tuple[_StepMeter, int]:
        """Select one meter without letting nested dispatch reset its budget."""

        if self._active_dispatches:
            if step_budget is not None:
                raise ValueError(
                    "nested evaluation or execution cannot replace the active "
                    "step budget"
                )
            meter = self._active_dispatches[-1].meter
            return meter, meter.steps
        meter = _StepMeter(step_budget, self._account_semantic_step)
        return meter, 0

    def _account_semantic_step(self) -> None:
        """Advance each runtime-local work clock for one admitted step."""

        self.diagnostics.account_work()
        self.timer.advance()

    @staticmethod
    def _parse_quoted_literal(
        state: _EvaluationState,
        *,
        unconditionally_skip_next: bool,
    ) -> bytes:
        """Consume one line-local BIOS quote payload and its closing quote."""

        if unconditionally_skip_next:
            state.cursor.consume_byte()
        else:
            state.cursor.consume_byte(ASCII_SPACE)
        return state.cursor.consume_until(ord('"')).data

    @staticmethod
    def _parse_interpreted_s_quote(state: _EvaluationState) -> bytes:
        """Consume the native one-byte delimiter and bounded transient text."""

        state.cursor.consume_byte()
        payload = bytearray()
        while len(payload) < _BIOS_SQUOTE_MAX_PAYLOAD:
            value = state.cursor.consume_byte()
            if value is None or value == ord('"'):
                break
            payload.append(value)
        return bytes(payload)

    def _parse_number(self, token: bytes) -> int | None:
        """Parse exactly the BIOS ``-``/``0x``/``BASE`` number grammar."""

        if not token:
            return None

        position = 0
        negative = token[0] == ord("-")
        if negative:
            position = 1
            if position == len(token):
                return None

        base = self.numeric_base
        if (
            len(token) - position >= 2
            and token[position] == ord("0")
            and token[position + 1] in (ord("x"), ord("X"))
        ):
            base = 16
            position += 2
            if position == len(token):
                return None

        value = 0
        while position < len(token):
            byte = token[position]
            if ord("0") <= byte <= ord("9"):
                digit = byte - ord("0")
            elif ord("A") <= byte <= ord("Z"):
                digit = byte - ord("A") + 10
            elif ord("a") <= byte <= ord("z"):
                digit = byte - ord("a") + 10
            else:
                return None
            if digit >= base:
                return None
            value = u64(value * base + digit)
            position += 1

        return u64(-value) if negative else value

    @staticmethod
    def _token_location(state: _EvaluationState) -> SourceLocation:
        token = state.cursor.last_token
        return state.cursor.location if token is None else token.location

    def _parse_required_word(self, state: _EvaluationState, owner: str) -> bytes:
        value = state.cursor.parse_word()
        if not value:
            self._compile_error(state, f"{owner} requires a following word")
        return value

    def _require_if_frame(
        self,
        state: _EvaluationState,
        *,
        allow_else: bool,
    ) -> _IfFrame:
        compiler = state.compiler
        assert compiler is not None
        if not compiler.controls or not isinstance(compiler.controls[-1], _IfFrame):
            self._compile_error(state, "control word has no matching IF")
        frame = compiler.controls[-1]
        assert isinstance(frame, _IfFrame)
        if frame.has_else and not allow_else:
            self._compile_error(state, "IF already has an ELSE")
        return frame

    def _require_begin_frame(
        self,
        state: _EvaluationState,
        *,
        owner: str,
    ) -> _BeginFrame:
        compiler = state.compiler
        assert compiler is not None
        if not compiler.controls or not isinstance(
            compiler.controls[-1],
            _BeginFrame,
        ):
            self._compile_error(state, f"{owner} has no matching BEGIN")
        frame = compiler.controls[-1]
        assert isinstance(frame, _BeginFrame)
        return frame

    def _require_while_frame(self, state: _EvaluationState) -> _WhileFrame:
        compiler = state.compiler
        assert compiler is not None
        if not compiler.controls or not isinstance(
            compiler.controls[-1],
            _WhileFrame,
        ):
            self._compile_error(state, "REPEAT has no matching WHILE")
        frame = compiler.controls[-1]
        assert isinstance(frame, _WhileFrame)
        return frame

    def _compile_error(self, state: _EvaluationState, message: str) -> None:
        raise SourceError(message, self._token_location(state))


__all__ = [
    "BlockedExecution",
    "ColonAcceleratorCallback",
    "ColonAcceleratorPredicate",
    "ColonDefinition",
    "ConstantDefinition",
    "CreatedDefinition",
    "DirectiveDefinition",
    "DirectiveKind",
    "DoesBodyRef",
    "EvaluationResult",
    "ExecutionContext",
    "ExecutionResult",
    "ExecutionSuspension",
    "IdleWake",
    "IdleWakeReceipt",
    "Invoke",
    "MegaForthRuntime",
    "PrimitiveCallback",
    "PrimitiveDefinition",
    "RunResult",
    "ValueDefinition",
    "WordImplementation",
    "YieldedExecution",
]
