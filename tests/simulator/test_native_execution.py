# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Native execution must preserve observable source-level dispatch behavior."""

from __future__ import annotations

import pytest


pytest.importorskip("_megaforth_native")

from shared.cells import MASK64, TRUE  # noqa: E402
from simulator import native_execution  # noqa: E402
from simulator.diagnostics import HostedDiagnosticsService  # noqa: E402
from simulator.dictionary import HEADER_FIXED_BYTES  # noqa: E402
from simulator.errors import ExecutionError, ForthAbort, StepBudgetExceeded  # noqa: E402
from simulator.ir import Branch, BranchZero, Call, Literal, Return  # noqa: E402
from simulator.memory import AddressClass  # noqa: E402
from simulator.platform import create_address_space  # noqa: E402
from simulator.runtime import MegaForthRuntime  # noqa: E402
from simulator.stacks import (  # noqa: E402
    Continuation, DataStack, FaultAbort, ReturnStack, ReturnStackShapeError, StackOverflow,
    StackUnderflow,
)
from simulator.timer import HostedTimerService  # noqa: E402


def _runtimes(source: bytes = b"", *, external_size: int = 0, page_size: int = 4096):
    runtimes = []
    for backend in ("python", "native"):
        runtime = MegaForthRuntime(
            execution_backend=backend,
            memory=create_address_space(
                external_size=external_size, page_size=page_size
            ),
        )
        if source:
            runtime.evaluate(source, source_name="native-equivalence.f")
        runtimes.append(runtime)
    return runtimes


def _observe(runtime, word, *, inputs=(), spans=(), step_budget=None):
    context = runtime.main_context
    for value in inputs:
        context.data.push(value)
    before_steps = runtime.diagnostics.semantic_cycles
    before_native = runtime.native_execution_stats["semantic_steps"]
    result = None
    error = None
    try:
        result = runtime.execute(word, step_budget=step_budget)
    except Exception as caught:
        error = (type(caught), str(caught))
    observation = {
        "result_steps": None if result is None else result.semantic_steps,
        "counted_steps": runtime.diagnostics.semantic_cycles - before_steps,
        "data": context.data.snapshot(),
        "returns": context.returns.snapshot(),
        "sp": context.data.pointer,
        "rp": context.returns.pointer,
        # Popped guest stack bytes remain observable through SP!/RP! and @.
        "data_bytes": runtime.memory.read_bytes(
            context.data.empty_pointer - 128, 128
        ),
        "return_bytes": runtime.memory.read_bytes(
            context.returns.empty_pointer - 128, 128
        ),
        "memory": tuple(runtime.memory.read_bytes(a, n) for a, n in spans),
        "here": runtime.dictionary.here,
        "latest": runtime.dictionary.latest,
        "uart": runtime.uart_output,
        "error": error,
        "reusable": context.reusable,
        "suspended": context.suspended,
        "host_control_fault": context.host_control_fault,
        "clock": (runtime.rtc.uptime_ms, runtime.rtc.epoch_ms),
    }
    native_steps = runtime.native_execution_stats["semantic_steps"] - before_native
    return observation, native_steps


def _compare(runtimes, word, *, require_native=True, **kwargs):
    observed = [_observe(runtime, word, **kwargs) for runtime in runtimes]
    assert observed[1][0] == observed[0][0]
    assert observed[0][1] == 0
    if require_native:
        assert observed[1][1] > 0, "the executed source must reach native work"
    return observed[0][0]


def test_nested_arithmetic_and_branches_preserve_steps_and_backed_stacks():
    runtimes = _runtimes(
        b": STEP DUP 1 AND IF 3 * 1+ ELSE 2/ THEN ; "
        b": RUN 0 64 BEGIN DUP WHILE SWAP OVER STEP + SWAP 1- REPEAT DROP ;"
    )
    result = _compare(runtimes, "RUN")
    assert result["error"] is None
    assert result["data"] == (3632,)
    assert result["returns"] == ()
    assert result["result_steps"] == result["counted_steps"]
    assert result["clock"] == (0, 0)


def test_opt_in_profile_reports_original_exit_boundaries_without_guest_effects(monkeypatch):
    monkeypatch.setenv("MEGAFORTH_NATIVE_PROFILE", "1")
    runtimes = _runtimes(b": RUN 7 >R R@ R> + ;")
    result = _compare(runtimes, "RUN")
    assert result["data"] == (14,)
    profile = runtimes[1].native_execution_stats["profile"]
    assert sum(profile["exits"].values()) >= 1
    assert profile["native_run_ns"] > 0
    assert profile["settlement_ns"] > 0
    assert any(key.endswith("Return") for key in profile["exits"])


@pytest.mark.parametrize("budget", [1, 2, 3])
def test_call_budget_keeps_separate_ir_and_primitive_ticks(budget):
    runtimes = _runtimes(b": RUN DUP ;")
    result = _compare(
        runtimes, "RUN", inputs=(7,), step_budget=budget, require_native=False
    )
    assert result["counted_steps"] == budget
    assert result["data"] == ((7,) if budget == 1 else (7, 7))
    if budget < 3:
        assert result["error"][0] is StepBudgetExceeded
    else:
        assert result["error"] is None
        assert result["result_steps"] == 3
    assert result["returns"] == ()


def test_signed_boundaries_wrapping_and_shift_counts_match_python():
    runtimes = _runtimes(
        b": RUN -1 2 * 0 1- "
        b"0x8000000000000000 0x7FFFFFFFFFFFFFFF < "
        b"0x8000000000000000 63 RSHIFT "
        b"0x8000000000000001 64 RSHIFT "
        b"0x8000000000000000 65 RSHIFT 1 64 LSHIFT -3 2/ ;"
    )
    result = _compare(runtimes, "RUN")
    assert result["error"] is None
    assert result["data"] == (
        MASK64 - 1, MASK64, TRUE, 1, 0x8000000000000001,
        0x4000000000000000, 1, MASK64 - 1,
    )


def test_unaligned_writes_materialize_missing_pages_without_losing_cells():
    runtimes = _runtimes(external_size=3 * 4096)
    addresses = []
    for runtime in runtimes:
        external = next(
            r for r in runtime.memory.regions if r.kind is AddressClass.EXTERNAL
        )
        address = external.base + 4093
        addresses.append(address)
        assert runtime.memory.read_bytes(address, 12) == bytes(12)
        runtime.define_constant("TARGET", address)
        runtime.evaluate(
            b": RUN 0x8877665544332211 TARGET ! TARGET @ "
            b"0x1AB TARGET 8 + C! TARGET 8 + C@ ;"
        )
    assert addresses[0] == addresses[1]
    result = _compare(runtimes, "RUN", spans=((addresses[0], 12),))
    assert result["error"] is None
    assert result["data"] == (0x8877665544332211, 0xAB)
    assert result["memory"] == (bytes.fromhex("1122334455667788ab000000"),)


def test_guest_store_into_the_live_data_stack_is_seen_by_later_arithmetic():
    runtimes = _runtimes(b": RUN 11 22 SP@ 8 + 99 SWAP ! + ;")
    result = _compare(runtimes, "RUN")
    assert result["error"] is None
    assert result["data"] == (121,)


def test_return_pointer_restore_keeps_nonlocal_control_flow():
    runtimes = _runtimes(b": ESCAPE RP! 42 ; : RUN RP@ ESCAPE 99 ;")
    result = _compare(runtimes, "RUN", require_native=False)
    assert result["error"] is None
    assert result["data"] == (42,)
    assert result["returns"] == ()


def test_popped_native_continuations_remain_typed_after_pointer_restore():
    runtimes = _runtimes(b": SAVE 1 2 + DROP RP@ ; : RUN SAVE ;")
    result = _compare(runtimes, "RUN")
    assert result["error"] is None
    restored = []
    for runtime in runtimes:
        context = runtime.main_context
        context.returns.set_pointer(context.data.peek())
        restored.append(context.returns.snapshot())
        assert len(restored[-1]) == 2
        assert all(isinstance(entry, Continuation) for entry in restored[-1])
        context.returns.set_pointer(context.returns.empty_pointer)
    assert restored[0] == restored[1]


def test_raw_return_slot_overwrite_cannot_keep_a_cached_continuation():
    runtimes = _runtimes(
        b": CLOBBER 17 0xBEEF RP@ ! 23 ; : RUN CLOBBER 99 ;"
    )
    result = _compare(runtimes, "RUN")
    assert result["error"][0] is ReturnStackShapeError
    assert result["data"] == (17, 23)
    assert result["returns"] == ()


def test_dictionary_rollback_reuses_an_xt_without_reusing_its_native_body():
    runtimes = _runtimes()
    checkpoints = [runtime.dictionary.checkpoint() for runtime in runtimes]
    old_xt = []
    for runtime in runtimes:
        runtime.evaluate(b": ITEM 10 ; : RUN ITEM 1+ ;")
        old_xt.append(runtime.find("ITEM").xt)
    first = _compare(runtimes, "RUN")
    assert first["error"] is None
    assert first["data"] == (11,)
    for runtime, checkpoint, previous_xt in zip(runtimes, checkpoints, old_xt):
        runtime.main_context.data.clear()
        runtime.dictionary.rollback(checkpoint)
        runtime.evaluate(b": ITEM 20 ; : RUN ITEM 1+ ;")
        assert runtime.find("ITEM").xt == previous_xt
    second = _compare(runtimes, "RUN")
    assert second["error"] is None
    assert second["data"] == (21,)


def test_compiled_calls_keep_their_original_definition_after_shadowing():
    runtimes = _runtimes(b": ITEM 10 ; : RUN ITEM 1+ ;")
    assert _compare(runtimes, "RUN")["data"] == (11,)
    for runtime in runtimes:
        runtime.main_context.data.clear()
        runtime.evaluate(b": ITEM 90 ;")
    result = _compare(runtimes, "RUN")
    assert result["error"] is None
    assert result["data"] == (11,)


def test_cached_created_caller_observes_the_later_does_action():
    runtimes = _runtimes()
    observed_bodies = []
    warmed_steps = []
    for runtime in runtimes:
        bodies = []
        observed_bodies.append(bodies)
        native_steps = []
        warmed_steps.append(native_steps)

        def visit_created(
            context, *, runtime=runtime, bodies=bodies, native_steps=native_steps
        ):
            child = runtime.dictionary.latest_word
            before = runtime.native_execution_stats["semantic_steps"]
            runtime.execute("CACHED", context=context)
            native_steps.append(
                runtime.native_execution_stats["semantic_steps"] - before
            )
            bodies.append(context.data.pop())
            assert bodies[-1] == child.body_address * 2

        runtime.define_primitive("VISIT-CREATED", visit_created)
        runtime.evaluate(
            b": BOX CREATE , VISIT-CREATED DOES> @ 1+ ;"
        )
        # Publish the bound caller before CREATE, so ITEM remains the latest
        # word at DOES>. Its forward XT follows the public header geometry.
        child_header = (
            runtime.dictionary.here + runtime.dictionary.definition_size("CACHED")
        )
        child_xt = child_header + HEADER_FIXED_BYTES + len(b"ITEM")
        runtime.define_colon(
            "CACHED",
            (Call(child_xt), Literal(2), Call(runtime.find("*").xt), Return()),
        )
        assert runtime.dictionary.here == child_header
        runtime.evaluate(b"10 BOX ITEM")
        assert runtime.find("ITEM").xt == child_xt
        # No definition is published after the cache is warmed: the ordinary
        # DOES> action installation itself must invalidate the plain-body call.
    assert observed_bodies[0] == observed_bodies[1]
    assert warmed_steps[0] == [0]
    assert len(warmed_steps[1]) == 1 and warmed_steps[1][0] > 0
    result = _compare(runtimes, "CACHED")
    assert result["error"] is None
    assert result["data"] == (22,)


@pytest.mark.parametrize("hook", ["runtime", "diagnostics", "timer"])
def test_custom_tick_observers_keep_every_tick_on_the_python_path(hook):
    runtimes = _runtimes(
        b": RUN 0 16 BEGIN DUP WHILE SWAP OVER + SWAP 1- REPEAT DROP ;"
    )
    observations = []
    for runtime in runtimes:
        ticks = []
        observations.append(ticks)
        if hook == "runtime":
            original = runtime._account_semantic_step

            def tick(*, runtime=runtime, ticks=ticks, original=original):
                ticks.append(runtime.main_context.data.snapshot())
                original()

            runtime._account_semantic_step = tick
        elif hook == "diagnostics":
            class ObservedDiagnostics(HostedDiagnosticsService):
                def account_work(self, *, runtime=runtime, ticks=ticks):
                    ticks.append(runtime.main_context.data.snapshot())
                    super().account_work()

            runtime.diagnostics = ObservedDiagnostics()
        else:
            class ObservedTimer(HostedTimerService):
                def advance(self, *, runtime=runtime, ticks=ticks):
                    ticks.append(runtime.main_context.data.snapshot())
                    super().advance()

            runtime.timer = ObservedTimer()

    before = runtimes[1].native_execution_stats
    result = _compare(runtimes, "RUN", require_native=False)
    assert result["error"] is None
    assert result["data"] == (136,)
    assert observations[0] == observations[1]
    assert len(observations[0]) == result["counted_steps"]
    after = runtimes[1].native_execution_stats
    assert after["semantic_steps"] == before["semantic_steps"]
    assert after["entries"] == before["entries"]


def test_value_reads_current_storage_and_compiled_to_keeps_its_binding():
    runtimes = _runtimes(
        b"7 VALUE COUNT : READ COUNT 1+ ; : SET TO COUNT ;"
    )
    assert _compare(runtimes, "READ")["data"] == (8,)
    for runtime in runtimes:
        runtime.main_context.data.clear()
        runtime.memory.write64(runtime.find("COUNT").body_address, 41)
    assert _compare(runtimes, "READ")["data"] == (42,)
    for runtime in runtimes:
        runtime.main_context.data.clear()
        runtime.evaluate(b"99 VALUE COUNT")
    changed = _compare(runtimes, "SET", inputs=(50,), require_native=False)
    assert changed["error"] is None
    assert changed["data"] == ()
    assert _compare(runtimes, "READ")["data"] == (51,)
    for runtime in runtimes:
        assert runtime.memory.read64(runtime.find("COUNT").body_address) == 99


def test_memory_fault_preserves_prior_writes_and_python_operand_consumption():
    runtimes = _runtimes(b"VARIABLE MARK : RUN 123 MARK C! 456 -1 @ 999 ;")
    mark = runtimes[0].find("MARK").body_address
    result = _compare(runtimes, "RUN", spans=((mark, 8),))
    assert result["error"] is not None
    assert result["data"] == (456, MASK64)
    assert result["memory"] == (b"\x7b" + bytes(7),)
    assert result["returns"] == ()


def test_unknown_callback_keeps_partial_memory_stack_and_output_effects():
    runtimes = _runtimes(b"VARIABLE MARK")
    calls = [[], []]
    for runtime, records in zip(runtimes, calls):
        address = runtime.find("MARK").body_address

        def callback(context, *, runtime=runtime, records=records, address=address):
            records.append(context.data.snapshot())
            runtime.memory.write8(address + 1, 0x55)
            runtime.write_uart_bytes(b"prefix")
            context.data.push(71)
            raise ExecutionError("callback stopped")

        runtime.define_primitive("CALLBACK", callback)
        runtime.evaluate(b": RUN 11 1+ MARK C! 20 2 + CALLBACK 99 ;")
    mark = runtimes[0].find("MARK").body_address
    result = _compare(runtimes, "RUN", spans=((mark, 8),))
    assert result["error"] == (ExecutionError, "callback stopped")
    assert calls == [[(22,)], [(22,)]]
    assert result["data"] == (22, 71)
    assert result["memory"] == (b"\x0c\x55" + bytes(6),)
    assert result["uart"] == b"prefix"


@pytest.mark.parametrize("returning_callback", [False, True])
def test_modulo_fault_preserves_abort_after_a_returning_colon_callback(
    returning_callback,
):
    runtimes = _runtimes(
        b"VARIABLE MARK "
        b": FAULT-HANDLER DROP 71 MARK ! 65 EMIT 19 ; "
        b": RUN 23 MARK ! 77 1 0 MOD 99 MARK ! ;"
    )
    for runtime in runtimes:
        if returning_callback:
            runtime.set_fault_xt(runtime.find("FAULT-HANDLER").xt)
    mark = runtimes[0].find("MARK").body_address
    observed = _compare(runtimes, "RUN", spans=((mark, 8),))
    assert observed["error"] == (ForthAbort, "signed modulo trapped on zero")
    assert observed["data"] == observed["returns"] == ()
    assert observed["memory"] == ((71 if returning_callback else 23).to_bytes(8, "little"),)
    assert observed["uart"] == (
        (b"A" if returning_callback else b"")
        + b"\r\n*** DIVIDE BY ZERO CORE=00\r\n"
    )
    # The callback's final literal runs natively, but its fault continuation
    # must return to Python for the report/abort instead of resuming RUN.
    assert observed["counted_steps"] == (22 if returning_callback else 10)


def test_return_stack_work_stays_in_one_native_interval():
    runtimes = _runtimes(
        b": INNER 11 >R R@ 2 * R> + ; : RUN 7 >R INNER R> + ;"
    )
    before = runtimes[1].native_execution_stats["entries"]
    result = _compare(runtimes, "RUN")
    assert result["data"] == (40,)
    assert result["error"] is None
    assert runtimes[1].native_execution_stats["entries"] - before == 1


@pytest.mark.parametrize("budget", range(1, 25))
def test_each_return_stack_budget_boundary_matches_python_partial_effects(budget):
    runtimes = _runtimes(b": INNER 7 >R R@ R> + ; : RUN 5 >R INNER R> + ;")
    _compare(runtimes, "RUN", step_budget=budget, require_native=False)


@pytest.mark.parametrize("operation", [b"R@", b"R>"])
def test_return_stack_user_words_still_reject_exposed_continuations(operation):
    runtimes = _runtimes(b": RUN 17 1+ " + operation + b" ;")
    result = _compare(runtimes, "RUN")
    assert result["error"][0] is ReturnStackShapeError


def test_native_return_consumes_a_python_created_nonroot_continuation(monkeypatch):
    monkeypatch.setenv("MEGAFORTH_NATIVE_PROFILE", "1")
    runtimes = _runtimes(b": INNER 1 65 EMIT 2 + ; : RUN ['] INNER EXECUTE 4 + ;")
    result = _compare(runtimes, "RUN")
    assert result["data"] == (7,)
    assert result["uart"] == b"A"
    exits = runtimes[1].native_execution_stats["profile"]["exits"]
    # After the EMIT fallback, INNER returns through the preexisting cookie
    # without another Python return. Only RUN's root return leaves native.
    assert exits["progress:Return"] == 1


@pytest.mark.parametrize("operation", [b">R", b"R>", b"R@"])
def test_scalar_return_stack_overflow_keeps_reference_partial_effects(operation):
    source = b": RUN 17 1+ >R ;" if operation == b">R" else (
        b": RUN 7 >R 17 " + operation + b" ;"
    )
    runtimes = _runtimes(source)
    for runtime in runtimes:
        context = runtime.main_context
        if operation == b">R":
            empty = context.returns.empty_pointer
            context.returns = ReturnStack(memory=runtime.memory, floor=empty - 8,
                                          empty_pointer=empty)
        else:
            empty = context.data.empty_pointer
            context.data = DataStack(memory=runtime.memory, floor=empty - 8,
                                     empty_pointer=empty)
    result = _compare(runtimes, "RUN")
    assert result["error"][0] is ForthAbort
    assert result["data"] == ()


def test_user_push_equal_to_a_popped_cookie_erases_its_continuation_type():
    runtimes = _runtimes(
        b"VARIABLE SLOT : SAVE RP@ SLOT ! ; "
        b": RUN SAVE SLOT @ @ >R R@ R> = ;"
    )
    result = _compare(runtimes, "RUN")
    assert result["data"] == (TRUE,)
    assert result["error"] is None
    for runtime in runtimes:
        address = runtime.memory.read64(runtime.dictionary.find("SLOT").body_address)
        assert address not in runtime.main_context.returns._continuations


def test_native_allowance_preserves_return_cells_and_continuations(monkeypatch):
    # An interval shorter than the loop, so that the run crosses allowances.
    monkeypatch.setattr(native_execution, "UNQUANTIZED_NATIVE_INTERVAL_STEPS", 4096)
    runtimes = _runtimes(
        b": INNER 7 >R 1500 BEGIN DUP WHILE 1- REPEAT DROP R> ; "
        b": RUN INNER 3 + ;"
    )
    before = runtimes[1].native_execution_stats["entries"]
    result = _compare(runtimes, "RUN")
    assert result["data"] == (10,)
    assert result["error"] is None
    assert runtimes[1].native_execution_stats["entries"] - before >= 2


def test_counted_loop_keeps_native_callee_continuations():
    runtimes = _runtimes(b": DOUBLE 2 * ; : RUN 0 8 0 DO I DOUBLE + LOOP ;")
    result = _compare(runtimes, "RUN")
    assert result["error"] is None
    assert result["data"] == (56,)
    assert result["returns"] == ()


@pytest.mark.parametrize("operation,inputs,expected", [
    (b"COREID", (17,), (17, 0)),
    (b"TASK-ID", (17,), (17, 0)),
    (b"CELL+", (17,), (25,)),
    (b"CELL+", (MASK64 - 7,), (0,)),
    (b"CELL+", (MASK64,), (7,)),
    (b"CELL+", (0x7FFFFFFFFFFFFFFF,), (0x8000000000000007,)),
])
def test_pure_identity_and_cell_plus_execute_in_native(operation, inputs, expected):
    # Host-supplied operands leave only this primitive as possible native work.
    # The root Return belongs to the Python dispatcher, so native progress is
    # evidence that the primitive itself was admitted and executed.
    runtimes = _runtimes(b": RUN " + operation + b" ;")
    before = runtimes[1].native_execution_stats["semantic_steps"]
    result = _compare(runtimes, "RUN", inputs=inputs)
    assert result["error"] is None
    assert result["data"] == expected
    assert result["returns"] == ()
    assert result["result_steps"] == result["counted_steps"] == 3
    assert runtimes[1].native_execution_stats["semantic_steps"] - before == 2


@pytest.mark.parametrize("operation,inputs,expected", [
    (b"COREID", (17,), (17, 0)),
    (b"TASK-ID", (17,), (17, 0)),
    (b"CELL+", (MASK64 - 7,), (0,)),
])
@pytest.mark.parametrize("budget", [1, 2, 3])
def test_pure_primitive_call_tick_effect_tick_and_return_boundary(
    operation, inputs, expected, budget
):
    runtimes = _runtimes(b": RUN " + operation + b" ;")
    result = _compare(runtimes, "RUN", inputs=inputs, step_budget=budget,
                      require_native=False)
    assert result["counted_steps"] == budget
    assert result["data"] == (inputs if budget == 1 else expected)
    assert result["returns"] == ()
    if budget < 3:
        assert result["error"][0] is StepBudgetExceeded
    else:
        assert result["error"] is None
        assert result["result_steps"] == 3


def test_cell_plus_empty_stack_preserves_reference_underflow():
    runtimes = _runtimes(b": RUN CELL+ ;")
    result = _compare(runtimes, "RUN", require_native=False)
    assert result["error"] == (
        ForthAbort, "data stack underflow during pop: requires 1 entry, has 0"
    )
    assert result["counted_steps"] == 2
    assert result["data"] == ()
    assert result["returns"] == ()


@pytest.mark.parametrize("operation", [b"COREID", b"TASK-ID"])
@pytest.mark.parametrize("capacity", [1, 4])
def test_pure_identity_full_backed_stack_preserves_reference_overflow(
    operation, capacity
):
    runtimes = _runtimes(b": RUN " + operation + b" ;")
    initial = tuple(range(17, 17 + capacity))
    for runtime in runtimes:
        context = runtime.main_context
        empty = context.data.empty_pointer
        context.data = DataStack(initial, memory=runtime.memory,
                                 floor=empty - capacity * 8, empty_pointer=empty)
    result = _compare(runtimes, "RUN", require_native=False)
    assert result["error"][0] is ForthAbort
    assert result["counted_steps"] == 2
    assert result["data"] == ()
    assert result["returns"] == ()
    assert result["sp"] == runtimes[0].main_context.data.empty_pointer


def test_cell_plus_needs_no_extra_slot_on_a_full_one_cell_backed_stack():
    runtimes = _runtimes(b": RUN CELL+ ;")
    for runtime in runtimes:
        context = runtime.main_context
        empty = context.data.empty_pointer
        context.data = DataStack((MASK64 - 7,), memory=runtime.memory,
                                 floor=empty - 8, empty_pointer=empty)
    result = _compare(runtimes, "RUN")
    assert result["error"] is None
    assert result["data"] == (0,)
    assert result["counted_steps"] == 3
    assert result["sp"] == runtimes[0].main_context.data.floor


@pytest.mark.parametrize("operation", [b"COREID", b"TASK-ID", b"CELL+"])
@pytest.mark.parametrize("shadow_kind", ["colon", "host-primitive"])
@pytest.mark.parametrize("prepare_before_shadow", [False, True])
def test_pure_primitive_admission_and_compiled_binding_survive_shadowing(
    operation, shadow_kind, prepare_before_shadow
):
    runtimes = _runtimes(b": ORIGINAL " + operation + b" ;")
    originals = [runtime.find(operation) for runtime in runtimes]
    expected_original = (25,) if operation == b"CELL+" else (17, 0)
    expected_shadow = (91,) if operation == b"CELL+" else (17, 91)
    callbacks = [[], []]
    if prepare_before_shadow:
        assert _compare(runtimes, "ORIGINAL", inputs=(17,))["data"] == expected_original
        for runtime in runtimes:
            runtime.main_context.data.clear()

    for runtime, original, records in zip(runtimes, originals, callbacks):
        if shadow_kind == "colon":
            body = b"DROP 91" if operation == b"CELL+" else b"91"
            runtime.evaluate(b": " + operation + b" " + body + b" ;")
        else:
            def shadow(context, *, runtime=runtime, records=records,
                       unary=operation == b"CELL+"):
                records.append(context.data.snapshot())
                if unary:
                    context.data.pop()
                context.data.push(91)
                runtime.write_uart_bytes(b"shadow")

            runtime.define_primitive(operation, shadow)
        replacement = runtime.find(operation)
        assert replacement is not original
        assert replacement.xt != original.xt
        runtime.evaluate(b": CURRENT " + operation + b" ;")
        if runtime.execution_backend == "native":
            # Admission is attached to the original installed Word object/XT,
            # never to the latest dictionary spelling or the callback's name.
            admitted = runtime._native_execution.primitives
            assert admitted[original.xt][0] is original
            assert replacement.xt not in admitted

    before = runtimes[1].native_execution_stats["semantic_steps"]
    result = _compare(runtimes, "ORIGINAL", inputs=(17,))
    assert result["error"] is None
    assert result["data"] == expected_original
    assert result["counted_steps"] == 3
    assert runtimes[1].native_execution_stats["semantic_steps"] - before == 2
    assert callbacks == [[], []]
    assert result["uart"] == b""
    for runtime in runtimes:
        runtime.main_context.data.clear()

    result = _compare(runtimes, "CURRENT", inputs=(17,),
                      require_native=shadow_kind == "colon")
    assert result["error"] is None
    assert result["data"] == expected_shadow
    assert result["returns"] == ()
    if shadow_kind == "host-primitive":
        assert callbacks == [[(17,)], [(17,)]]
        assert result["uart"] == b"shadow"
    else:
        assert callbacks == [[], []]
        assert result["uart"] == b""


@pytest.mark.parametrize("page_size", [2, 4, 8, 16, 4096])
def test_hot_scalar_pages_preserve_unaligned_and_fragmented_access(page_size):
    runtimes = _runtimes(external_size=8192, page_size=page_size)
    for runtime in runtimes:
        external = next(r for r in runtime.memory.regions if r.kind is AddressClass.EXTERNAL)
        address = external.base + 4093
        runtime.memory.write_bytes(address - 16, bytes(64))
        runtime.define_constant("TARGET", address)
        runtime.evaluate(
            b": RUN 0x8877665544332211 TARGET ! TARGET @ "
            b"TARGET 1+ C@ TARGET 2 + W@ TARGET 3 + L@ "
            b"0xFFEEDDCC TARGET 1+ L! TARGET @ ;"
        )
    result = _compare(runtimes, "RUN", spans=((address - 16, 64),))
    assert result["error"] is None
    assert result["data"] == (
        0x8877665544332211, 0x22, 0x4433, 0x77665544, 0x887766FFEEDDCC11,
    )


def test_hot_missing_read_page_yields_before_materializing_a_write():
    runtimes = _runtimes(external_size=8192)
    for runtime in runtimes:
        external = next(r for r in runtime.memory.regions if r.kind is AddressClass.EXTERNAL)
        runtime.define_constant("TARGET", external.base + 4096)
        runtime.evaluate(b": RUN TARGET @ 123 TARGET ! TARGET @ ;")
    result = _compare(runtimes, "RUN", spans=((external.base + 4096, 8),))
    assert result["error"] is None
    assert result["data"] == (0, 123)


def test_hot_page_cannot_extend_a_partial_final_region_page():
    runtimes = _runtimes(external_size=4100)
    for runtime in runtimes:
        external = next(r for r in runtime.memory.regions if r.kind is AddressClass.EXTERNAL)
        runtime.memory.write8(external.base + 4096, 7)
        runtime.define_constant("TARGET", external.base + 4096)
        runtime.evaluate(b": RUN TARGET C@ TARGET 3 + C@ TARGET @ ;")
    result = _compare(runtimes, "RUN")
    assert result["error"] is not None
    assert result["data"][:2] == (7, 0)


def test_hot_page_is_not_retained_across_a_python_callback():
    runtimes = _runtimes(external_size=8192)
    for runtime in runtimes:
        external = next(r for r in runtime.memory._regions
                        if r.spec.kind is AddressClass.EXTERNAL)
        runtime.memory.write64(external.spec.base, 11)
        runtime.define_constant("TARGET", external.spec.base)

        def replace_page(context, *, region=external):
            replacement = bytearray(region.page_size)
            replacement[:8] = (91).to_bytes(8, "little")
            region.pages[0] = replacement

        runtime.define_primitive("REPLACE-PAGE", replace_page)
        runtime.evaluate(b": RUN TARGET @ REPLACE-PAGE TARGET @ ;")
    result = _compare(runtimes, "RUN")
    assert result["error"] is None
    assert result["data"] == (11, 91)


def test_stack_scratch_preserves_all_produced_cells_and_byte_swap():
    runtimes = _runtimes(
        b": RUN 1 2 3 4 2OVER 2SWAP ROT -ROT TUCK NIP "
        b"0x8877665544332211 BSWAP 0 BSWAP ;"
    )
    result = _compare(runtimes, "RUN")
    assert result["error"] is None
    assert result["data"][-2:] == (0x1122334455667788, 0)


@pytest.mark.parametrize("operation", [
    b"+", b"-", b"*", b"AND", b"OR", b"XOR", b"LSHIFT", b"RSHIFT",
    b"=", b"<>", b"U<", b"U>", b"<", b"<=", b">", b">=",
])
@pytest.mark.parametrize("operand", [b"65", b"-1", b"0x8000000000000000"])
def test_literal_superinstructions_preserve_signed_and_popped_values(operation, operand):
    runtimes = _runtimes(b": RUN " + operand + b" " + operation + b" ;")
    result = _compare(runtimes, "RUN", inputs=(MASK64 - 7,))
    assert result["error"] is None


@pytest.mark.parametrize("budget", range(1, 15))
@pytest.mark.parametrize("initial", [0, 1])
def test_superinstructions_preserve_every_original_budget_boundary(budget, initial):
    runtimes = _runtimes(
        b"3 CONSTANT SCALE : RUN DUP IF 5 + SCALE * ELSE 7 - THEN ;"
    )
    _compare(runtimes, "RUN", inputs=(initial,), step_budget=budget,
             require_native=False)


@pytest.mark.parametrize("source", [
    b": RUN 7 + ;", b"7 CONSTANT N : RUN N + ;",
    b": RUN DUP IF 9 THEN ;",
])
@pytest.mark.parametrize("initial", [(), (17,)])
def test_superinstruction_fallback_keeps_underflow_and_transient_overflow(source, initial):
    runtimes = _runtimes(source)
    for runtime in runtimes:
        context = runtime.main_context
        empty = context.data.empty_pointer
        context.data = DataStack(initial, memory=runtime.memory,
                                 floor=empty - 8, empty_pointer=empty)
    result = _compare(runtimes, "RUN", require_native=False)
    assert result["error"][0] is ForthAbort


def test_superinstruction_materializes_missing_transient_stack_page_on_reference_path():
    runtimes = _runtimes(b": RUN 7 + DUP IF 3 * THEN ;", external_size=8192)
    for runtime in runtimes:
        external = next(r for r in runtime.memory._regions
                        if r.spec.kind is AddressClass.EXTERNAL)
        runtime.main_context.data = DataStack(
            (11,), memory=runtime.memory, floor=external.spec.base,
            empty_pointer=external.spec.base + 4096 + 8,
        )
        assert 0 not in external.pages
    result = _compare(runtimes, "RUN")
    assert result["error"] is None
    assert result["data"] == (54,)


@pytest.mark.parametrize("page_size", [2, 4, 8, 16])
def test_superinstructions_keep_fragmented_stack_bytes(page_size):
    runtimes = _runtimes(b": RUN 7 + DUP IF 3 * THEN ;", page_size=page_size)
    assert _compare(runtimes, "RUN", inputs=(11,))["data"] == (54,)


@pytest.mark.parametrize("conditional", [False, True])
def test_branch_can_enter_original_second_instruction_of_a_superinstruction(conditional):
    runtimes = _runtimes()
    for runtime in runtimes:
        operations = (
            (Branch(2), Call(runtime.find("DUP").xt), BranchZero(4), Literal(99), Return())
            if conditional else
            (Branch(2), Literal(99), Call(runtime.find("+").xt), Return())
        )
        runtime.define_colon("RUN", operations)
    result = _compare(runtimes, "RUN", inputs=(0,) if conditional else (4, 7))
    assert result["error"] is None
    assert result["data"] == (() if conditional else (11,))


@pytest.mark.parametrize("page_size", [16, 32, 64])
@pytest.mark.parametrize("depth", [4, 5, 6])
def test_cached_stack_spans_check_the_complete_multi_cell_extent(page_size, depth):
    runtimes = _runtimes(
        b": RUN 2OVER 2SWAP ROT -ROT 2DROP 2DUP ;", page_size=page_size
    )
    result = _compare(runtimes, "RUN", inputs=tuple(range(1, depth + 1)))
    assert result["error"] is None


def test_known_python_boundaries_do_not_make_empty_native_round_trips(monkeypatch):
    monkeypatch.setenv("MEGAFORTH_NATIVE_PROFILE", "1")
    runtimes = _runtimes()
    records = [[], []]
    for runtime, calls in zip(runtimes, records):
        def callback(context, *, calls=calls):
            calls.append(context.data.snapshot())
            context.data.push(11)
        runtime.define_primitive("HOST", callback)
        runtime.evaluate(b": RUN 2 3 + HOST 5 6 + ;")
    executor = runtimes[1]._native_execution
    program = executor.program
    entries = []

    class ObservedProgram:
        install = program.install
        clear = program.clear
        snapshot_stack = program.snapshot_stack

        @staticmethod
        def run(xt, ip, *args):
            entries.append((xt, ip))
            return program.run(xt, ip, *args)

    executor.program = ObservedProgram()
    result = _compare(runtimes, "RUN")
    assert result["error"] is None
    assert result["data"] == (5, 11, 11)
    assert records == [[(5,)], [(5,)]]
    word = runtimes[1].find("RUN")
    assert (word.xt, 3) not in entries
    assert (word.xt, 0) in entries and (word.xt, 4) in entries
    assert executor.stats()["profile"]["exits"]["skipped:Call:HOST"] == 1


@pytest.mark.parametrize("definition,operation", [
    (b"", b"DUP"),
    (b"11 CONSTANT ITEM ", b"ITEM"),
    (b"11 VALUE ITEM ", b"ITEM"),
    (b"CREATE ITEM 8 ALLOT ", b"ITEM"),
])
def test_insufficient_primitive_allowance_skips_native_marshalling(definition, operation):
    runtimes = _runtimes(definition + b": RUN 7 " + operation + b" ;")
    executor = runtimes[1]._native_execution
    program = executor.program
    entries = []

    class ObservedProgram:
        def __getattr__(self, name):
            return getattr(program, name)

        def run(self, xt, ip, *args):
            entries.append((xt, ip, args[-1]))
            return program.run(xt, ip, *args)

    executor.program = ObservedProgram()
    result = _compare(runtimes, "RUN", step_budget=2, require_native=False)
    assert result["error"][0] is StepBudgetExceeded
    assert result["counted_steps"] == 2
    assert result["data"] == (7,)
    assert (runtimes[1].find("RUN").xt, 1, 1) not in entries


def test_prepared_dynamic_colon_calls_stay_in_one_native_interval():
    runtimes = _runtimes(
        b": ADD3 3 + ; : DOUBLE 2 * ; "
        b": RUN 1 20 0 DO ['] ADD3 EXECUTE ['] DOUBLE EXECUTE LOOP ;"
    )
    for runtime in runtimes:
        for word in ("ADD3", "DOUBLE"):
            runtime.main_context.data.push(1)
            runtime.execute(word)
            runtime.main_context.data.clear()
    before = runtimes[1].native_execution_stats["entries"]
    result = _compare(runtimes, "RUN")
    assert result["error"] is None
    assert result["data"] == (7340026,)
    assert runtimes[1].native_execution_stats["entries"] - before == 1


def test_one_dynamic_callsite_switches_between_prepared_targets():
    runtimes = _runtimes(
        b": ADD1 1+ ; : DOUBLE 2* ; : APPLY EXECUTE ; "
        b": RUN 1 6 0 DO I 1 AND IF ['] ADD1 ELSE ['] DOUBLE THEN APPLY LOOP ;"
    )
    for runtime in runtimes:
        for name in ("ADD1", "DOUBLE"):
            runtime.main_context.data.push(1)
            runtime.execute(name)
            runtime.main_context.data.clear()
    observed = _compare(runtimes, "RUN")
    assert observed["error"] is None
    assert observed["data"] == (15,)


def test_native_call_target_survives_plan_replacement_rehash_and_clear():
    import _megaforth_native as native

    page = bytearray(4096)
    program = native.NativeProgram([(0, 4096, {0: page})], 4096, Continuation)
    caller = [(native.OP_CALL, 2, 0), (native.OP_STOP, 0, 0)]
    def install_target(value):
        program.install(2, [(native.OP_LITERAL, value, 0), (native.OP_RETURN, 0, 0)])
    def run():
        return program.run(1, 0, (0, 2048, 2048), (3072, 4096, 4096, 0), {}, 20)
    def value():
        return int.from_bytes(page[2040:2048], "little")

    program.install(1, caller)
    install_target(11)
    assert run()[:3] == (1, 1, 3)
    assert value() == 11
    # Replacing the target vector and rehashing the map must not leave a
    # pointer into the old instruction buffer or bucket storage.
    for xt in range(3, 259):
        program.install(xt, [(native.OP_STOP, 0, 0)])
    install_target(22)
    assert run()[:3] == (1, 1, 3)
    assert value() == 22
    program.install(2, [])
    assert run()[:3] == (1, 0, 0)
    install_target(33)
    assert run()[:3] == (1, 1, 3)
    assert value() == 33
    program.clear()
    program.install(1, caller)
    assert run()[:3] == (1, 0, 0)
    install_target(44)
    assert run()[:3] == (1, 1, 3)
    assert value() == 44


def test_native_prefix_stops_before_a_fault_continuation_without_consuming_it():
    import _megaforth_native as native

    page = bytearray(4096)
    program = native.NativeProgram([(0, 4096, {0: page})], 4096, Continuation)
    program.install(1, [(native.OP_LITERAL, 17, 0), (native.OP_RETURN, 0, 0)])
    program.install(2, [(native.OP_LITERAL, 99, 0), (native.OP_STOP, 0, 0)])
    frame = Continuation(2, 0, fault_abort=FaultAbort(b"fault-report", "fault-message"))
    raw = 0xC07ECAFE00000001
    slot = 4088
    page[slot:slot + 8] = raw.to_bytes(8, "little")
    continuations = {slot: (frame, raw)}
    returns = (3072, 4096, slot, 1)

    result = program.run(1, 0, (0, 2048, 2048), returns, continuations,
                         20, fpcsr=0x91)
    # No machine routine ran and no tile state was passed, so there is
    # neither a machine record nor tile state.
    assert result == (1, 1, 1, 2040, slot, 1, [], 0, 0x91, None, None, 2040, slot)
    assert int.from_bytes(page[2040:2048], "little") == 17
    assert int.from_bytes(page[slot:slot + 8], "little") == raw
    assert continuations == {slot: (frame, raw)}
    assert continuations[slot][0] is frame

    # Entering that same original return directly is a zero-work boundary.
    # Neither its backing bytes nor its typed metadata may be retired.
    before = bytes(page)
    assert program.run(1, 1, (0, 2048, 2040), returns, continuations,
                       20, fpcsr=0x91) == (1, 1, 0, 2040, slot, 1, [], 0, 0x91, None, None, 2040, slot)
    assert bytes(page) == before
    assert continuations[slot][0] is frame


@pytest.mark.parametrize("quantum", [7, 53, 8192])
def test_nested_returns_preserve_slots_on_both_sides_of_native_entry(quantum):
    from simulator.runtime import YieldedExecution

    runtimes = _runtimes(
        b": TOUCH 19 >R R> DROP ; "
        b": DESCEND DUP IF 1- RECURSE THEN TOUCH ; : RUN 80 DESCEND ;"
    )
    traces = []
    for runtime in runtimes:
        context = runtime.main_context
        result = runtime.run_until_blocked("RUN", quantum_steps=quantum, step_budget=5000)
        trace = []
        for _ in range(1000):
            trace.append((
                type(result), result.semantic_steps,
                context.data.snapshot(), context.returns.snapshot(),
                context.returns._continuation_cookie,
                dict(context.returns._continuations),
                runtime.memory.read_bytes(context.returns.empty_pointer - 2048, 2048),
            ))
            if not isinstance(result, YieldedExecution):
                break
            result = runtime.resume_yielded(result.suspension)
        else:
            pytest.fail("bounded recursive fixture did not complete")
        assert context.data.snapshot() == (0,)
        assert context.returns.snapshot() == ()
        traces.append(trace)
    assert traces[0] == traces[1]


def test_host_quantum_bounds_native_intervals_above_the_unquantized_interval():
    from simulator.native_execution import UNQUANTIZED_NATIVE_INTERVAL_STEPS
    from simulator.runtime import YieldedExecution

    # About 432,000 steps span two yields and completion. Yield points match
    # the reference, and one native entry covers each whole quantum.
    quantum = 3 * UNQUANTIZED_NATIVE_INTERVAL_STEPS
    traces = []
    for runtime in _runtimes(b": RUN 72000 BEGIN DUP WHILE 1- REPEAT DROP ;"):
        context = runtime.main_context
        before = runtime.native_execution_stats["entries"]
        result = runtime.run_until_blocked("RUN", quantum_steps=quantum)
        trace = []
        while isinstance(result, YieldedExecution):
            trace.append((result.semantic_steps, context.data.snapshot()))
            result = runtime.resume_yielded(result.suspension)
        trace.append((result.semantic_steps, context.data.snapshot()))
        traces.append((trace, runtime.native_execution_stats["entries"] - before))
    (reference, _), (native, entries) = traces
    assert native == reference
    assert len(reference) == 3
    assert reference[-1][1] == ()
    assert entries == len(reference)


@pytest.mark.parametrize("budget", range(1, 14))
def test_dynamic_colon_calls_preserve_each_budget_and_cookie_boundary(budget):
    runtimes = _runtimes(b": ADD2 2 + ; : RUN ['] ADD2 EXECUTE 3 * ;")
    for runtime in runtimes:
        runtime.main_context.data.push(1)
        runtime.execute("ADD2")
        runtime.main_context.data.clear()
    _compare(runtimes, "RUN", inputs=(11,), step_budget=budget, require_native=False)


@pytest.mark.parametrize("source", [
    b": RUN 8 ['] 1+ EXECUTE ;",
    b"11 CONSTANT N : RUN ['] N EXECUTE ;",
    b": COLD 7 + ; : RUN 8 ['] COLD EXECUTE ;",
    b": RUN 17 0 EXECUTE ;",
    b": RUN 17 -1 EXECUTE ;",
    b": RUN EXECUTE ;",
])
def test_dynamic_unprepared_noncolon_and_invalid_targets_keep_reference_effects(source):
    _compare(_runtimes(source), "RUN", require_native=False)


def test_dynamic_call_return_stack_overflow_keeps_consumed_execution_token():
    runtimes = _runtimes(b": TARGET 7 ; : RUN ['] TARGET EXECUTE 9 ;")
    for runtime in runtimes:
        runtime.execute("TARGET")
        runtime.main_context.data.clear()
        context = runtime.main_context
        empty = context.returns.empty_pointer
        context.returns = ReturnStack(memory=runtime.memory,
                                     floor=empty - 8, empty_pointer=empty)
    result = _compare(runtimes, "RUN")
    assert result["error"][0] is ForthAbort
    assert result["data"] == ()


def test_dynamic_call_observes_dictionary_rollback_and_reused_target_token():
    runtimes = _runtimes(b": RUN EXECUTE ;")
    checkpoints = [runtime.dictionary.checkpoint() for runtime in runtimes]
    tokens = []
    for runtime in runtimes:
        runtime.evaluate(b": ITEM 10 ;")
        runtime.execute("ITEM")
        runtime.main_context.data.clear()
        tokens.append(runtime.find("ITEM").xt)
    assert tokens[0] == tokens[1]
    assert _compare(runtimes, "RUN", inputs=(tokens[0],))["data"] == (10,)
    for runtime, checkpoint in zip(runtimes, checkpoints):
        runtime.main_context.data.clear()
        runtime.dictionary.rollback(checkpoint)
        runtime.evaluate(b": ITEM 20 ;")
        assert runtime.find("ITEM").xt == tokens[0]
    assert _compare(runtimes, "RUN", inputs=(tokens[0],),
                    require_native=False)["data"] == (20,)


def test_dynamic_execute_admission_keeps_original_word_binding_after_shadowing():
    runtimes = _runtimes(b": TARGET 7 ; : ORIGINAL EXECUTE ;")
    for runtime in runtimes:
        runtime.execute("TARGET")
        runtime.main_context.data.clear()
        runtime.evaluate(b": EXECUTE DROP 99 ; : SHADOW EXECUTE ;")
    token = runtimes[0].find("TARGET").xt
    # New dictionary publication requires plan preparation again.
    for runtime in runtimes:
        runtime.execute("TARGET")
        runtime.main_context.data.clear()
    assert _compare(runtimes, "ORIGINAL", inputs=(token,))["data"] == (7,)
    for runtime in runtimes:
        runtime.main_context.data.clear()
    assert _compare(runtimes, "SHADOW", inputs=(token,))["data"] == (99,)


def test_evaluator_cell_words_compile_to_their_fixed_cells():
    runtimes = _runtimes(
        b": RUN EVAL-STATUS EVAL-LINE EVAL-COLUMN EVAL-DEPTH EVAL-THROW ;"
    )
    result = _compare(runtimes, "RUN")
    evaluator = runtimes[0]._require_bios_evaluator()
    assert result["data"] == (
        evaluator.status_address, evaluator.line_address,
        evaluator.column_address, evaluator.depth_address,
        evaluator.throw_address,
    )


@pytest.mark.parametrize("flag", (0, 1))
def test_abort_quote_test_runs_natively_and_aborts_through_python(flag):
    runtimes = _runtimes(b': RUN 5 SWAP ABORT" stopped" 6 ;')
    result = _compare(runtimes, "RUN", inputs=(flag,), require_native=flag == 0)
    if flag:
        assert result["error"] is not None
        assert result["uart"].endswith(b"stopped")
    else:
        assert result["error"] is None
        assert result["data"] == (5, 6)


def test_pair_return_words_run_natively_in_reference_order(monkeypatch):
    monkeypatch.setenv("MEGAFORTH_NATIVE_PROFILE", "1")
    runtimes = _runtimes(
        b": RUN 1 2 2>R 3 2R@ 2R> 10 20 2>R 2R@ 2DROP 2R> ;"
    )
    result = _compare(runtimes, "RUN")
    assert result["error"] is None
    assert result["data"] == (3, 1, 2, 1, 2, 10, 20)
    exits = runtimes[1].native_execution_stats["profile"]["exits"]
    assert not [key for key in exits if "Pair" in key]


def test_pair_return_words_observe_a_raw_loop_frame():
    runtimes = _runtimes(b": RUN 0 5 2 DO 2R@ + + LOOP ;")
    result = _compare(runtimes, "RUN")
    assert result["error"] is None


@pytest.mark.parametrize("source", (b": RUN 2R> ;", b": RUN 2R@ ;", b": RUN 1 2>R ;"))
def test_pair_return_words_fail_like_the_reference(source):
    runtimes = _runtimes(source)
    result = _compare(runtimes, "RUN", require_native=False)
    assert result["error"] is not None
