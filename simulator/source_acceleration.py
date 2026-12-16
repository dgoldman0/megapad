# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Fail-closed semantic acceleration for the ordinary KDOS source path.

The accelerated words remain their exact source-compiled colon definitions in
the guest dictionary.  This module recognizes only pinned IR shapes and asks
the runtime to overlay their execution.  Filesystem lookup, extent reads,
``REQUIRE``/``PROVIDED`` registration, loader transactions, dictionary
rollback, evaluator calls, and allocation release all remain ordinary KDOS.

Only proven orchestration around the existing hosted evaluator and its loader
checksum is collapsed.  A mismatched or absent definition is left completely
untouched and continues through the normal semantic dispatcher.
"""

from __future__ import annotations

import hashlib
from dataclasses import dataclass, fields

from shared.cells import MASK64, s64, u64
from simulator.dictionary import Word
from simulator.ir import Call, Literal, Operation
from simulator.memory import GuestCell
from simulator.runtime import (
    ColonDefinition,
    ConstantDefinition,
    CreatedDefinition,
    DirectiveDefinition,
    DirectiveKind,
    ExecutionContext,
    MegaForthRuntime,
    PrimitiveDefinition,
    RoutineDefinition,
    ValueDefinition,
)
from simulator.source import SourceCursor

# The native walker's answers: the loop ended, or Python runs the next whole
# iteration. simulator.native_walker returns these same objects.
WALK_DONE = "done"
WALK_ITERATION = "iteration"


_SCAN_CHUNK_BYTES = 4096
_FIRST_SCAN_CHUNK_BYTES = 256
_SEC_MEASURE_DIGEST = (
    "ef14ccde633b7f8232fc5b303613133ce0bdd5249b7d8645c3788b690679f3c2"
)
_SEC_ADVANCE_DIGEST = (
    "ce1b43e6121fb2ff09f93dd4d4236339ce0e6f5e6a8657d71f97ea679d804594"
)


# These directives only append or repair IR in an already-open named colon
# definition. They neither execute a guest word nor end the definition.
# Definition boundaries and the few admitted token/string directives are
# handled separately; interpretation-changing and conditional-compilation
# directives deliberately retain the KDOS CATCH path.
_COMPILE_ONLY_DIRECTIVES = frozenset(
    {
        DirectiveKind.IF,
        DirectiveKind.ELSE,
        DirectiveKind.THEN,
        DirectiveKind.BEGIN,
        DirectiveKind.UNTIL,
        DirectiveKind.AGAIN,
        DirectiveKind.WHILE,
        DirectiveKind.REPEAT,
        DirectiveKind.EXIT,
        DirectiveKind.TO_R,
        DirectiveKind.R_FROM,
        DirectiveKind.R_FETCH,
        DirectiveKind.TWO_TO_R,
        DirectiveKind.TWO_R_FROM,
        DirectiveKind.TWO_R_FETCH,
        DirectiveKind.DO,
        DirectiveKind.QUESTION_DO,
        DirectiveKind.LOOP,
        DirectiveKind.PLUS_LOOP,
        DirectiveKind.LEAVE,
        DirectiveKind.UNLOOP,
        DirectiveKind.DOES,
        DirectiveKind.SP_STORE,
        DirectiveKind.RP_STORE,
        DirectiveKind.CASE,
        DirectiveKind.OF,
        DirectiveKind.ENDOF,
        DirectiveKind.ENDCASE,
        DirectiveKind.RECURSE,
    }
)


_INTERPRET_SAFE_PRIMITIVE_NAMES = (
    b"DUP",
    b"DROP",
    b"SWAP",
    b"OVER",
    b"NIP",
    b"TUCK",
    b"ROT",
    b"-ROT",
    b"2DUP",
    b"2DROP",
    b"2OVER",
    b"2SWAP",
    b"?DUP",
    b"PICK",
    b"ROLL",
    b"+",
    b"-",
    b"*",
    b"/",
    b"MOD",
    b"NEGATE",
    b"ABS",
    b"MIN",
    b"MAX",
    b"1+",
    b"1-",
    b"2*",
    b"2/",
    b"AND",
    b"OR",
    b"XOR",
    b"LSHIFT",
    b"RSHIFT",
    b"INVERT",
    b"=",
    b"<>",
    b"0=",
    b"0<>",
    b"0<",
    b"0>",
    b"U<",
    b"U>",
    b"<",
    b"<=",
    b">=",
    b">",
    b"CELLS",
    b"CELL+",
)

_DEFINING_PRIMITIVE_BODY_BYTES = {
    b"CONSTANT": 0,
    b"VARIABLE": 8,
    b"VALUE": 8,
}

# A 255-byte checked line can contain at most 128 one-byte, space-separated
# tokens.  Reserve that complete possible data-stack growth when proving that
# a defining primitive cannot reach the stack-owned dictionary ceiling.
_CHECKED_LINE_STACK_RESERVE = 128 * 8


@dataclass(frozen=True, slots=True)
class SourceAccelerationReport:
    """Definitions accelerated and definitions unavailable to this build."""

    installed: tuple[bytes, ...]
    skipped: tuple[bytes, ...]


@dataclass(frozen=True, slots=True)
class _AccelerationSpec:
    name: bytes
    digest: str


# KDOS states what a physical source line is in two words, which its checked
# evaluator, its loader and its module prescan all call: _LINE-LEN, the bytes
# before the line's LF, found with BIOS SCAN, and _LINE-TEXT, that length
# without one terminal CR.  The overlays below measure lines themselves, so
# each binds both words by digest wherever the word it replaces calls them.
_LINE_LEN_NAME = b"_LINE-LEN"
_LINE_LEN_DIGEST = (
    "63a7b56904d1b08e409e3ae76c37da62a423b081c7492dd592d33a6d0f22032d"
)
_LINE_TEXT_NAME = b"_LINE-TEXT"
_LINE_TEXT_DIGEST = (
    "d2f14030556b22c428a11a1491a8acc533a56a5217772c5d10a5632fb98e7352"
)


# These digests cover the complete normalized IR for the exact KDOS words.
# Call operands include their bound target name, implementation kind, and
# immediacy, while address-specific Call XTs are deliberately excluded.
_SPECS = (
    _AccelerationSpec(
        b"EVALUATE-CHECKED",
        "7bf42fdcd1448a1affb0b556afe4268be6ed70043243b1836267a378c539a25d",
    ),
    _AccelerationSpec(
        b"SOURCE-EVALUATE-CHECKED",
        "bdf5ce4dc6e01bbbb89fbdbae60793030c866576757f90178dcb5e79018ef935",
    ),
    _AccelerationSpec(
        b"_LD-STATUS-THROW",
        "fbd8aab9c2469e7979d2bd17f14e2fb047aa462bfd6d6364417d4d626c1f9669",
    ),
    _AccelerationSpec(
        b"_CRC-BUF-CHECKED",
        "fa1c9da01b4b0e1d3aca19390b9be2981e7410fad21c99eec791fef285814aaf",
    ),
    _AccelerationSpec(
        b"_LD-WALK",
        "fb9d26854bd5ea1c2229cc2a1d9e2b797001364b5d8892669c0078521ccff391",
    ),
    _AccelerationSpec(_LINE_LEN_NAME, _LINE_LEN_DIGEST),
)


# EVALUATE-CHECKED runs BIOS EVALUATE through _EVALUATE-GUARDED, which
# KDOS's EVALUATE shares.  That word hands the primitive to
# _EVALUATION-GUARDED, the one statement of the guard: CATCH around an
# evaluator, and the evaluator's depth given back when an exception passes.
# The checked-line overlay stands for all three bodies, so it binds these
# two by digest as well.
_EVALUATION_GUARDED_NAME = b"_EVALUATION-GUARDED"
_EVALUATION_GUARDED_DIGEST = (
    "f6c51620aa44298f16ffcbffa3d48e7b0d0de31fe939eb7c1f18ed84be832eb4"
)
_EVALUATE_GUARDED_NAME = b"_EVALUATE-GUARDED"
_EVALUATE_GUARDED_DIGEST = (
    "64847366de7f60241ae5d603050a0da8fbad01ac9f3c79482eb2999cf1d6cff5"
)


def normalized_colon_digest(runtime: MegaForthRuntime, word: Word) -> str:
    """Return an address-independent digest of one compiled colon body."""

    implementation = word.implementation
    if not isinstance(implementation, ColonDefinition):
        raise TypeError("normalized colon digest requires a colon definition")

    digest = hashlib.sha256()

    def add(value: bytes) -> None:
        digest.update(len(value).to_bytes(4, "little"))
        digest.update(value)

    add(word.name)
    add(str(len(implementation.operations)).encode("ascii"))
    for operation in implementation.operations:
        add(type(operation).__name__.encode("ascii"))
        if isinstance(operation, Call):
            target = runtime.dictionary.resolve(operation.xt)
            add(target.name)
            target_implementation = target.implementation
            add(_implementation_kind(target_implementation).encode("ascii"))
            if isinstance(target_implementation, ConstantDefinition):
                add(str(target_implementation.value).encode("ascii"))
            elif isinstance(target_implementation, DirectiveDefinition):
                add(target_implementation.kind.name.encode("ascii"))
            add(b"1" if target.immediate else b"0")
            continue
        for descriptor in fields(operation):
            add(descriptor.name.encode("ascii"))
            add(_field_bytes(getattr(operation, descriptor.name)))
    return digest.hexdigest()


_IMPLEMENTATION_KINDS = (
    ColonDefinition,
    ConstantDefinition,
    CreatedDefinition,
    DirectiveDefinition,
    PrimitiveDefinition,
    RoutineDefinition,
    ValueDefinition,
)


def _implementation_kind(implementation: object) -> str:
    """Name an implementation's kind, independent of its dictionary.

    The native dictionary presents a created word through a subclass that
    keeps its action in native state; it is still a created word.
    """

    for kind in _IMPLEMENTATION_KINDS:
        if isinstance(implementation, kind):
            return kind.__name__
    return type(implementation).__name__


def install_kdos_source_accelerators(
    runtime: MegaForthRuntime,
) -> SourceAccelerationReport:
    """Install every exact source-walking overlay available in ``runtime``."""

    installed: list[bytes] = []
    skipped: list[bytes] = []
    primitives = _checked_line_primitives(runtime)
    for spec in _SPECS:
        word = runtime.find(spec.name)
        if (
            word is None
            or not isinstance(word.implementation, ColonDefinition)
            or normalized_colon_digest(runtime, word) != spec.digest
        ):
            skipped.append(spec.name)
            continue

        try:
            if spec.name == b"EVALUATE-CHECKED":
                applicable, callback = _build_checked_line_accelerator(
                    runtime,
                    word,
                    primitives,
                )
            elif spec.name == b"SOURCE-EVALUATE-CHECKED":
                applicable, callback = _build_checked_source_accelerator(
                    runtime,
                    word,
                    primitives,
                )
            elif spec.name == b"_LD-STATUS-THROW":
                applicable, callback = _build_zero_status_translator()
            elif spec.name == b"_CRC-BUF-CHECKED":
                applicable, callback = _build_crc_buffer_accelerator(
                    runtime,
                    word,
                )
            elif spec.name == b"_LD-WALK":
                applicable, callback = _build_loader_walk_accelerator(
                    runtime,
                    word,
                    primitives,
                )
            elif spec.name == _LINE_LEN_NAME:
                applicable, callback = _build_line_length_accelerator(
                    runtime,
                    word,
                )
            else:  # pragma: no cover - the closed spec table makes this impossible.
                raise AssertionError(f"unknown source accelerator {spec.name!r}")
        except (KeyError, ValueError):
            skipped.append(spec.name)
            continue

        runtime.install_colon_accelerator(
            word,
            applicable=applicable,
            callback=callback,
        )
        installed.append(spec.name)

    if runtime.token_recorder is not None:
        # A build is recording the token form of each source file.  The
        # recorder notes where each of the two walks begins, ahead of the
        # overlays installed above.
        runtime.token_recorder.bind_walks()

    return SourceAccelerationReport(tuple(installed), tuple(skipped))


def _checked_line_primitives(
    runtime: MegaForthRuntime,
) -> tuple[frozenset[Word], dict[Word, int]]:
    """The initial primitives a checked line may run while interpreting."""

    interpret_primitives = frozenset(
        primitive
        for name in _INTERPRET_SAFE_PRIMITIVE_NAMES
        if (primitive := _current_initial_primitive(runtime, name)) is not None
    )
    defining_primitives = {
        primitive: _DEFINING_PRIMITIVE_BODY_BYTES[name]
        for name in _DEFINING_PRIMITIVE_BODY_BYTES
        if (primitive := _current_initial_primitive(runtime, name)) is not None
    }
    return interpret_primitives, defining_primitives


def _build_checked_line_accelerator(
    runtime: MegaForthRuntime,
    word: Word,
    primitives: tuple[frozenset[Word], dict[Word, int]],
):
    guarded = _require_call(runtime, word, 0, _EVALUATE_GUARDED_NAME)
    if normalized_colon_digest(runtime, guarded) != _EVALUATE_GUARDED_DIGEST:
        raise ValueError("KDOS _EVALUATE-GUARDED is not the exact guarded body")
    guard = _require_call(runtime, guarded, 1, _EVALUATION_GUARDED_NAME)
    if normalized_colon_digest(runtime, guard) != _EVALUATION_GUARDED_DIGEST:
        raise ValueError("KDOS _EVALUATION-GUARDED is not the exact guard")
    evaluate = _require_literal_word(runtime, guarded, 0, b"EVALUATE")
    if not isinstance(evaluate.implementation, PrimitiveDefinition):
        raise ValueError("KDOS _EVALUATE-GUARDED does not bind primitive EVALUATE")
    eval_status = _require_call(runtime, word, 12, b"EVAL-STATUS").body_address
    eval_status_cell = GuestCell(runtime.memory, eval_status)
    compiler_state = runtime._require_bios_evaluator().compiler_state
    interpret_primitives, defining_primitives = primitives

    def applicable(context: ExecutionContext) -> bool:
        if context.data.depth() < 2:
            return False
        if not _stack_has_room(context.data, 3) or not _stack_has_room(
            context.returns,
            4,
        ):
            return False
        length = context.data.peek()
        address = context.data.peek(1)
        if length > 255 or not _ordinary_span(runtime, address, length):
            return False

        if compiler_state.conditional_skip is not None:
            return False
        return _line_cannot_execute_guest(
            runtime,
            address,
            length,
            compiler_state.compiler,
            context,
            interpret_primitives,
            defining_primitives,
        )

    def callback(context: ExecutionContext) -> None:
        # The outer overlay has already charged the KDOS wrapper operation.
        # Dispatch the exact primitive XT captured by that wrapper so the
        # nested evaluator contributes its ordinary semantic step as well.
        runtime.execute(evaluate.xt, context=context)
        context.data.push(eval_status_cell.read())

    return applicable, callback


def _build_zero_status_translator():
    def applicable(context: ExecutionContext) -> bool:
        return context.data.depth() >= 1 and context.data.peek() == 0

    def callback(context: ExecutionContext) -> None:
        context.data.pop()

    return applicable, callback


def _build_crc_buffer_accelerator(
    runtime: MegaForthRuntime,
    word: Word,
):
    feed_cell = _require_call(runtime, word, 6, b"CRC-FEED")
    feed_byte = _require_call(runtime, word, 26, b"CRC-FEED-BYTE")
    _require_initial_primitive(runtime, feed_cell)
    _require_initial_primitive(runtime, feed_byte)

    def applicable(context: ExecutionContext) -> bool:
        if context.data.depth() < 2:
            return False
        if context.data.backed and context.data.depth() >= context.data.capacity:
            return False
        length = context.data.peek()
        address = context.data.peek(1)
        return _ordinary_span(runtime, address, length)

    def callback(context: ExecutionContext) -> None:
        remaining = context.data.pop()
        address = context.data.pop()
        identity = runtime.guest_identity(context)
        while remaining:
            count = min(_SCAN_CHUNK_BYTES, remaining)
            status = runtime.crc.feed_bytes(
                identity,
                runtime.memory.read_bytes(address, count),
            )
            if status != 0:
                context.data.push(status)
                return
            address = u64(address + count)
            remaining -= count
        context.data.push(0)

    return applicable, callback


def _build_checked_source_accelerator(
    runtime: MegaForthRuntime,
    word: Word,
    primitives: tuple[frozenset[Word], dict[Word, int]],
):
    measure = _require_call(runtime, word, 18, b"_SEC-MEASURE")
    if normalized_colon_digest(runtime, measure) != _SEC_MEASURE_DIGEST:
        raise ValueError("SOURCE-EVALUATE-CHECKED has a changed line measurer")
    evaluator = _require_call(runtime, word, 27, b"EVALUATE-CHECKED")
    advance = _require_call(runtime, word, 34, b"_SEC-ADVANCE")
    if normalized_colon_digest(runtime, advance) != _SEC_ADVANCE_DIGEST:
        raise ValueError("SOURCE-EVALUATE-CHECKED has a changed line advance")
    finish = _require_call(runtime, word, 40, b"EVALUATE-FINISH")

    _require_line_words(runtime, measure, 4, 11)

    cur = _require_call(runtime, word, 2, b"_SEC-CUR").body_address
    rem = _require_call(runtime, word, 0, b"_SEC-REM").body_address
    raw_len = _require_call(runtime, measure, 6, b"_SEC-RAW-LEN").body_address
    eval_len = _require_call(runtime, measure, 12, b"_SEC-EVAL-LEN").body_address
    line = _require_call(runtime, word, 5, b"_SEC-LINE").body_address
    eval_line = _require_call(runtime, word, 16, b"EVAL-LINE").body_address
    cur_cell = GuestCell(runtime.memory, cur)
    rem_cell = GuestCell(runtime.memory, rem)
    raw_len_cell = GuestCell(runtime.memory, raw_len)
    eval_len_cell = GuestCell(runtime.memory, eval_len)
    line_cell = GuestCell(runtime.memory, line)
    eval_line_cell = GuestCell(runtime.memory, eval_line)
    walker = _native_walker(
        runtime,
        loader=False,
        cells=(rem, cur, line, raw_len, eval_len, eval_line),
        evaluate_checked=evaluator,
        status_throw=None,
        primitives=primitives,
    )

    def applicable(context: ExecutionContext) -> bool:
        if context.data.depth() < 2:
            return False
        length = context.data.peek()
        address = context.data.peek(1)
        return s64(length) <= 0 or _ordinary_span(runtime, address, length)

    def measure() -> tuple[int, int]:
        line_number = u64(line_cell.read() + 1)
        line_cell.write(line_number)
        eval_line_cell.write(line_number)

        current = cur_cell.read()
        remaining = rem_cell.read()
        measured = _line_length(runtime, current, remaining)
        raw_len_cell.write(measured)
        eval_len_cell.write(measured)
        evaluated = measured
        if s64(evaluated) > 0 and runtime.memory.read8(
            u64(current + evaluated - 1)
        ) == 13:
            evaluated = u64(evaluated - 1)
            eval_len_cell.write(evaluated)
        return current, evaluated

    def callback(context: ExecutionContext) -> None:
        length = context.data.pop()
        rem_cell.write(length)
        address = context.data.pop()
        cur_cell.write(address)
        line_cell.write(0)

        while s64(rem_cell.read()) > 0:
            # The native walker runs every line it admits, and stops at the
            # first that needs this loop, measured but not yet evaluated.
            line = WALK_ITERATION if walker is None else walker.walk(context)
            if line is WALK_DONE:
                break
            current, evaluated = measure() if line is WALK_ITERATION else line

            if s64(evaluated) > 0:
                context.data.push(current)
                context.data.push(evaluated)
                runtime.execute(evaluator.xt, context=context)
                # Preserve the source DUP's bounded-stack behavior while
                # retaining the original status beneath the comparison.
                context.data.push(context.data.peek())
                status = context.data.pop()
                if status != 0:
                    return
                context.data.pop()

            # Re-read every cell after evaluation.  Nested source evaluation
            # and even ordinary source writes therefore perturb these global
            # walker variables exactly as they do in the KDOS definition.
            measured = raw_len_cell.read()
            cur_cell.write(u64(cur_cell.read() + measured))
            rem_cell.write(u64(rem_cell.read() - measured))
            if s64(rem_cell.read()) > 0:
                cur_cell.write(u64(cur_cell.read() + 1))
                rem_cell.write(u64(rem_cell.read() - 1))

        eval_line_cell.write(line_cell.read())
        runtime.execute(finish.xt, context=context)

    return applicable, callback


def _build_loader_walk_accelerator(
    runtime: MegaForthRuntime,
    word: Word,
    primitives: tuple[frozenset[Word], dict[Word, int]],
):
    evaluator = _require_call(runtime, word, 36, b"EVALUATE-CHECKED")
    status_throw = _require_call(runtime, word, 37, b"_LD-STATUS-THROW")
    finish = _require_call(runtime, word, 59, b"EVALUATE-FINISH")
    if _require_call(runtime, word, 60, b"_LD-STATUS-THROW") is not status_throw:
        raise ValueError("_LD-WALK does not bind one stable status translator")
    _require_line_words(runtime, word, 22, 29)

    buffer = _require_call(runtime, word, 0, b"LD-BUF").body_address
    size = _require_call(runtime, word, 7, b"LD-SZ").body_address
    cur = _require_call(runtime, word, 2, b"LD-CUR").body_address
    line_len = _require_call(runtime, word, 23, b"LD-LEN").body_address
    line = _require_call(runtime, word, 5, b"LD-LINE").body_address
    eval_line = _require_call(runtime, word, 16, b"EVAL-LINE").body_address
    buffer_cell = GuestCell(runtime.memory, buffer)
    size_cell = GuestCell(runtime.memory, size)
    cur_cell = GuestCell(runtime.memory, cur)
    line_len_cell = GuestCell(runtime.memory, line_len)
    line_cell = GuestCell(runtime.memory, line)
    eval_line_cell = GuestCell(runtime.memory, eval_line)
    walker = _native_walker(
        runtime,
        loader=True,
        cells=(size, cur, line, line_len, 0, eval_line),
        evaluate_checked=evaluator,
        status_throw=status_throw,
        primitives=primitives,
    )

    def applicable(_context: ExecutionContext) -> bool:
        remaining = size_cell.read()
        address = buffer_cell.read()
        return s64(remaining) <= 0 or _ordinary_span(
            runtime,
            address,
            remaining,
        )

    def measure() -> tuple[int, int]:
        line_number = u64(line_cell.read() + 1)
        line_cell.write(line_number)
        eval_line_cell.write(line_number)

        current = cur_cell.read()
        remaining = size_cell.read()
        measured = _line_length(runtime, current, remaining)
        line_len_cell.write(measured)
        evaluated = measured
        if s64(evaluated) > 0 and runtime.memory.read8(
            u64(current + evaluated - 1)
        ) == 13:
            evaluated = u64(evaluated - 1)
        return current, evaluated

    def callback(context: ExecutionContext) -> None:
        cur_cell.write(buffer_cell.read())
        line_cell.write(0)

        while s64(size_cell.read()) > 0:
            line = WALK_ITERATION if walker is None else walker.walk(context)
            if line is WALK_DONE:
                break
            current, evaluated = measure() if line is WALK_ITERATION else line

            if s64(evaluated) > 0:
                context.data.push(current)
                context.data.push(evaluated)
                runtime.execute(evaluator.xt, context=context)
                runtime.execute(status_throw.xt, context=context)

            measured = line_len_cell.read()
            cur_cell.write(u64(cur_cell.read() + measured))
            size_cell.write(u64(size_cell.read() - measured))
            if s64(size_cell.read()) > 0:
                cur_cell.write(u64(cur_cell.read() + 1))
                size_cell.write(u64(size_cell.read() - 1))

        runtime.execute(finish.xt, context=context)
        runtime.execute(status_throw.xt, context=context)

    return applicable, callback


def _require_scan(runtime: MegaForthRuntime, line_len: Word) -> None:
    """Require that _LINE-LEN finds its LF with the BIOS's own SCAN."""

    _require_initial_primitive(
        runtime,
        _require_call(runtime, line_len, 2, b"SCAN"),
    )


def _require_line_words(
    runtime: MegaForthRuntime,
    word: Word,
    length_index: int,
    text_index: int,
) -> None:
    """Require that WORD measures its line with KDOS's exact two line words."""

    line_len = _require_call(runtime, word, length_index, _LINE_LEN_NAME)
    if normalized_colon_digest(runtime, line_len) != _LINE_LEN_DIGEST:
        raise ValueError(f"{word.name!r} measures lines with a changed _LINE-LEN")
    _require_scan(runtime, line_len)
    line_text = _require_call(runtime, word, text_index, _LINE_TEXT_NAME)
    if normalized_colon_digest(runtime, line_text) != _LINE_TEXT_DIGEST:
        raise ValueError(f"{word.name!r} trims lines with a changed _LINE-TEXT")


def _build_line_length_accelerator(runtime: MegaForthRuntime, word: Word):
    _require_scan(runtime, word)

    def applicable(context: ExecutionContext) -> bool:
        if context.data.depth() < 2:
            return False
        remaining = context.data.peek()
        address = context.data.peek(1)
        return s64(remaining) <= 0 or _ordinary_span(
            runtime,
            address,
            remaining,
        )

    def callback(context: ExecutionContext) -> None:
        remaining = context.data.pop()
        address = context.data.pop()
        context.data.push(_line_length(runtime, address, remaining))

    return applicable, callback


def _native_walker(runtime: MegaForthRuntime, **binding):
    """The native line walker for one loader overlay, when the backend has one."""

    from simulator.native_dictionary import NativeDictionary

    if not isinstance(runtime.dictionary, NativeDictionary):
        return None
    from simulator.native_walker import NativeSourceWalker

    interpret_primitives, defining_primitives = binding.pop("primitives")
    return NativeSourceWalker(
        runtime,
        interpret_primitives=interpret_primitives,
        defining_primitives=defining_primitives,
        **binding,
    )


def _line_length(
    runtime: MegaForthRuntime,
    address: int,
    remaining: int,
) -> int:
    """Implement the KDOS signed-index LF scan over one admitted RAM span."""

    if s64(remaining) <= 0:
        return 0
    # Source lines are short, so read a small first chunk and double it up
    # to the scan bound rather than copying the full bound for every line.
    # The first LF found is the same either way.
    offset = 0
    chunk = _FIRST_SCAN_CHUNK_BYTES
    while offset < remaining:
        count = min(chunk, remaining - offset)
        payload = runtime.memory.read_bytes(address + offset, count)
        newline = payload.find(b"\n")
        if newline >= 0:
            return offset + newline
        offset += count
        chunk = min(chunk * 2, _SCAN_CHUNK_BYTES)
    return remaining


def _line_cannot_execute_guest(
    runtime: MegaForthRuntime,
    address: int,
    length: int,
    compiler,
    context: ExecutionContext,
    interpret_primitives: frozenset[Word],
    defining_primitives: dict[Word, int],
) -> bool:
    """Prove that one checked line cannot enter arbitrary guest code."""

    cursor = SourceCursor(runtime.memory.read_bytes(address, length))
    compiler_name = None if compiler is None else compiler.name
    compile_mode = compiler is not None and compiler.compile_mode
    temporary = compiler is not None and compiler.temporary
    literal_bytes = 0 if compiler is None else len(compiler.literal_pool)
    while True:
        token = cursor.parse_word()
        if not token:
            return True
        if token.startswith(b"\\"):
            return True

        try:
            word = runtime.dictionary.find(token)
        except ValueError:
            # The evaluator reports an overlong/non-ASCII dictionary token as
            # an ordinary undefined status.  No guest code executes first.
            word = None
        if word is None:
            continue

        implementation = word.implementation
        if isinstance(implementation, DirectiveDefinition):
            kind = implementation.kind
            if kind is DirectiveKind.PAREN_COMMENT:
                cursor.skip_parenthesis_comment()
                continue
            if kind is DirectiveKind.BACKSLASH_COMMENT:
                return True
            if not word.immediate:
                return False
            if kind is DirectiveKind.COLON:
                if compiler_name is not None:
                    return False
                compiler_name = cursor.parse_word()
                if not compiler_name:
                    return False
                try:
                    width = runtime.dictionary.definition_size(compiler_name)
                except (TypeError, ValueError):
                    return False
                if runtime._dictionary_growth_rejection(width, context) is not None:
                    return False
                compile_mode = True
                temporary = False
                literal_bytes = 0
                continue
            if kind is DirectiveKind.SEMICOLON:
                if compiler_name is None or temporary or not compile_mode:
                    return False
                try:
                    width = (
                        runtime.dictionary.definition_size(compiler_name)
                        + literal_bytes
                    )
                except (TypeError, ValueError):
                    return False
                if runtime._dictionary_growth_rejection(width, context) is not None:
                    return False
                return _tail_is_comment_only(runtime, cursor)
            if kind is DirectiveKind.PROVIDED:
                cursor.parse_word()
                continue
            if kind is DirectiveKind.DOT_QUOTE:
                cursor.consume_byte()
                cursor.consume_until(ord('"'))
                continue
            if kind in (DirectiveKind.S_QUOTE, DirectiveKind.ABORT_QUOTE):
                if not compile_mode:
                    return False
                cursor.consume_byte(0x20)
                payload = cursor.consume_until(ord('"')).data
                if kind is DirectiveKind.S_QUOTE:
                    literal_bytes += len(payload) + 1
                continue
            if kind in (
                DirectiveKind.BRACKET_TICK,
                DirectiveKind.BRACKET_CHAR,
                DirectiveKind.TO,
            ):
                if not compile_mode:
                    return False
                cursor.parse_word()
                continue
            if (
                compiler_name is None
                or temporary
                or not compile_mode
                or kind not in _COMPILE_ONLY_DIRECTIVES
            ):
                return False
            continue

        # A normal non-immediate word is appended as one Call while compiling.
        if compiler_name is not None and compile_mode and not word.immediate:
            continue
        if word.immediate:
            return False

        if isinstance(implementation, (ConstantDefinition, ValueDefinition)):
            continue
        if isinstance(implementation, CreatedDefinition):
            if implementation.action is None:
                continue
            return False
        if isinstance(implementation, PrimitiveDefinition):
            body_bytes = defining_primitives.get(word)
            if body_bytes is not None:
                name = cursor.parse_word()
                if not name:
                    return False
                try:
                    width = (
                        runtime.dictionary.definition_size(name)
                        + body_bytes
                    )
                except (TypeError, ValueError):
                    return False
                if runtime._dictionary_growth_rejection(
                    width + _CHECKED_LINE_STACK_RESERVE,
                    context,
                ) is not None:
                    return False
                return _tail_is_comment_only(runtime, cursor)
            if word in interpret_primitives:
                continue
        return False


def _tail_is_comment_only(
    runtime: MegaForthRuntime,
    cursor: SourceCursor,
) -> bool:
    """Admit only comments after a definition publishes a new binding."""

    while True:
        token = cursor.parse_word()
        if not token:
            return True
        if token.startswith(b"\\"):
            return True
        try:
            word = runtime.dictionary.find(token)
        except ValueError:
            return False
        if word is None or not isinstance(
            word.implementation,
            DirectiveDefinition,
        ):
            return False
        kind = word.implementation.kind
        if kind is DirectiveKind.BACKSLASH_COMMENT:
            return True
        if kind is not DirectiveKind.PAREN_COMMENT:
            return False
        cursor.skip_parenthesis_comment()


def _ordinary_span(
    runtime: MegaForthRuntime,
    address: int,
    length: int,
) -> bool:
    if not 0 <= address <= MASK64 or not 0 <= length <= MASK64:
        return False
    if length == 0:
        return True
    if length > MASK64 - address + 1:
        return False
    limit = address + length
    return any(
        region.base <= address and limit <= region.limit
        for region in runtime.memory.regions
    )


def _stack_has_room(stack, count: int) -> bool:
    return not stack.backed or stack.depth() + count <= stack.capacity


def _require_call(
    runtime: MegaForthRuntime,
    word: Word,
    index: int,
    name: bytes,
) -> Word:
    implementation = word.implementation
    if not isinstance(implementation, ColonDefinition):
        raise ValueError(f"source accelerator requires colon word {word.name!r}")
    try:
        operation: Operation = implementation.operations[index]
    except IndexError as exc:
        raise ValueError(
            f"source accelerator call index escaped {word.name!r}"
        ) from exc
    if not isinstance(operation, Call):
        raise ValueError(
            f"source accelerator expected a call in {word.name!r} at {index}"
        )
    target = runtime.dictionary.resolve(operation.xt)
    if target.name != name:
        raise ValueError(
            f"source accelerator expected {name!r} in {word.name!r} at {index}"
        )
    return target


def _require_literal_word(
    runtime: MegaForthRuntime,
    word: Word,
    index: int,
    name: bytes,
) -> Word:
    implementation = word.implementation
    if not isinstance(implementation, ColonDefinition):
        raise ValueError(f"source accelerator requires colon word {word.name!r}")
    try:
        operation: Operation = implementation.operations[index]
    except IndexError as exc:
        raise ValueError(
            f"source accelerator literal index escaped {word.name!r}"
        ) from exc
    if not isinstance(operation, Literal):
        raise ValueError(
            f"source accelerator expected a literal in {word.name!r} at {index}"
        )
    try:
        target = runtime.dictionary.resolve(operation.value)
    except KeyError as exc:
        raise ValueError(
            f"source accelerator literal in {word.name!r} is not a live XT"
        ) from exc
    if target.name != name:
        raise ValueError(
            f"source accelerator expected {name!r} in {word.name!r} at {index}"
        )
    return target


def _require_initial_primitive(
    runtime: MegaForthRuntime,
    word: Word,
) -> None:
    for candidate in runtime.dictionary.words:
        if (
            candidate.name.upper() == word.name.upper()
            and isinstance(candidate.implementation, PrimitiveDefinition)
        ):
            if candidate is not word:
                raise ValueError(
                    f"source accelerator requires initial primitive {word.name!r}"
                )
            return
    raise ValueError(f"source accelerator requires primitive {word.name!r}")


def _current_initial_primitive(
    runtime: MegaForthRuntime,
    name: bytes,
) -> Word | None:
    current = runtime.find(name)
    if current is None or not isinstance(
        current.implementation,
        PrimitiveDefinition,
    ):
        return None
    try:
        _require_initial_primitive(runtime, current)
    except ValueError:
        return None
    return current


def _field_bytes(value: object) -> bytes:
    if isinstance(value, bytes):
        return b"bytes:" + value.hex().encode("ascii")
    if isinstance(value, bool):
        return b"bool:1" if value else b"bool:0"
    if isinstance(value, int):
        return b"int:" + str(value).encode("ascii")
    raise TypeError(f"unsupported semantic operation field {value!r}")


__all__ = [
    "SourceAccelerationReport",
    "install_kdos_source_accelerators",
    "normalized_colon_digest",
]
