# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Hardware-matching stack bounds, fault reporting, and peak tracking on the simulator.

Verifies that the hosted simulator (both Python and native C++ executors)
enforces the exact BIOS/KDOS stack bounds layout, routes data/return stack
overflow and underflow crossings through FAULT-XT! with Forth codes -3 to -6,
records every stack fault in the BIOS per-core Bank-0 table before invoking
FAULT-XT!, keeps the 16-cell reserve intact, enforces return-stack bounds on
hybrid machine routines, and tracks per-context peak stack depths natively.
"""

from __future__ import annotations

from pathlib import Path

import pytest

from asm import assemble
from hybrid.manifest import RoutineDeclaration
from hybrid.runtime import HybridRuntime
from shared.cells import MASK64, u64
from simulator.errors import ForthAbort
from simulator.platform import Topology, create_address_space
from simulator.runtime import MegaForthRuntime
from simulator.tasks import SLOT_CELLS


REPO_ROOT = Path(__file__).resolve().parents[2]
KDOS_PATH = REPO_ROOT / "kdos.f"
STACK_RESERVE = 128

EXECUTORS = ("python", "native")


def _runtime(executor: str, *, cores: int = 1, kdos: bool = False) -> MegaForthRuntime:
    if cores == 1:
        rt = MegaForthRuntime(execution_backend=executor)
    else:
        memory = create_address_space(topology=Topology(full_cores=cores))
        rt = MegaForthRuntime(
            memory=memory,
            execution_backend=executor,
            turn_quantum_steps=1_000,
        )
    if kdos:
        source = KDOS_PATH.read_bytes()
        # Blank standalone _AUTOEXEC-RUN so KDOS loads cleanly without booting a disk app.
        source = source.replace(b"\n_AUTOEXEC-RUN\n", b"\n             \n")
        rt.evaluate(source, source_name="kdos.f")
        rt.drain_uart_output()
    return rt


def _read_fault_record(runtime: MegaForthRuntime, core: int = 0) -> tuple[int, int, int, int]:
    runtime.evaluate(b"STACK-FAULT-BASE")
    base = runtime.main_context.data.pop()
    num_full = runtime.memory.read64(base)
    assert core < num_full
    entry = base + 8 + core * 32
    return (
        runtime.memory.read64(entry),
        runtime.memory.read64(entry + 8),
        runtime.memory.read64(entry + 16),
        runtime.memory.read64(entry + 24),
    )


@pytest.mark.parametrize("executor", EXECUTORS)
def test_stack_bounds_layout_and_preflight_raise(executor: str) -> None:
    rt = _runtime(executor)
    rt.evaluate(b"STACK-BOUNDS@")
    ds_floor, ds_top, rs_floor, rs_top = rt.main_context.data.snapshot()
    rt.main_context.data.clear()

    assert ds_top == rt.main_context.data.empty_pointer
    assert rs_top == rt.main_context.returns.empty_pointer
    assert ds_floor == rt.dictionary.here + STACK_RESERVE
    assert rs_floor == ds_top + STACK_RESERVE

    # Bank-0 dictionary growth before the heap raises foreground DS_FLOOR.
    rt.evaluate(b"256 ALLOT STACK-BOUNDS@")
    new_ds_floor, new_ds_top, new_rs_floor, new_rs_top = rt.main_context.data.snapshot()
    rt.main_context.data.clear()
    assert new_ds_floor >= ds_floor + 256
    assert new_ds_floor == rt.dictionary.here + STACK_RESERVE
    assert (new_ds_top, new_rs_floor, new_rs_top) == (ds_top, rs_floor, rs_top)

    # STACK-FLOOR! moves foreground DS_FLOOR explicitly without trapping.
    custom = (rt.dictionary.here + 4096) & ~7
    rt.evaluate(f"{custom} STACK-FLOOR! STACK-BOUNDS@".encode())
    got_floor = rt.main_context.data.snapshot()[0]
    rt.main_context.data.clear()
    assert got_floor == custom


@pytest.mark.parametrize("executor", EXECUTORS)
def test_multicore_foreground_and_worker_return_bounds(executor: str) -> None:
    rt = _runtime(executor, cores=2)
    rt.evaluate(b"STACK-BOUNDS@")
    ds_floor, ds_top, rs_floor, rs_top = rt.main_context.data.snapshot()
    rt.main_context.data.clear()
    assert rs_top == rt.main_context.returns.empty_pointer
    assert rs_floor == rs_top - 65536 + STACK_RESERVE
    assert ds_top == rs_top // 2
    assert ds_floor == rt.dictionary.here + STACK_RESERVE


@pytest.mark.parametrize("executor", EXECUTORS)
def test_kdos_catch_recovers_from_ds_overflow_underflow_and_rs_overflow(executor: str) -> None:
    rt = _runtime(executor, kdos=True)
    # Limit foreground DS_FLOOR to 32 cells below DS_TOP so overflow is fast.
    rt.evaluate(b"""
STACK-BOUNDS@ DROP DROP SWAP DROP  ( ds_top )
DUP 256 - STACK-FLOOR!             ( 32 cells of room )
DROP
: OVERFLOW-DS  BEGIN 42 AGAIN ;
: UNDERFLOW-DS DROP ;
: OVERFLOW-RS  RECURSE ;
""")
    # -3 data stack overflow caught at CATCH's own depth
    rt.evaluate(b"111 222 ' OVERFLOW-DS CATCH")
    assert rt.main_context.data.snapshot() == (111, 222, u64(-3))
    rt.main_context.data.clear()
    count, code, addr, _pc = _read_fault_record(rt, 0)
    assert count == 1
    assert code == u64(-3)
    assert addr == rt.main_context.data.floor - 8

    # -4 data stack underflow caught
    rt.evaluate(b"' UNDERFLOW-DS CATCH")
    assert rt.main_context.data.snapshot() == (u64(-4),)
    rt.main_context.data.clear()
    count2, code2, _addr2, _pc2 = _read_fault_record(rt, 0)
    assert count2 == 2
    assert code2 == u64(-3)  # first fault is preserved

    # -5 return stack overflow caught
    rt.evaluate(b"333 ' OVERFLOW-RS CATCH")
    assert rt.main_context.data.snapshot() == (333, u64(-5))
    rt.main_context.data.clear()
    count3, _, _, _ = _read_fault_record(rt, 0)
    assert count3 == 3


@pytest.mark.parametrize("executor", EXECUTORS)
def test_kdos_return_stack_underflow_is_not_thrown_and_aborts_cleanly(executor: str) -> None:
    rt = _runtime(executor, kdos=True)
    rt.evaluate(b": POP-RS STACK-BOUNDS@ NIP NIP NIP RP! R> DROP ;")
    with pytest.raises(ForthAbort):
        rt.evaluate(b"' POP-RS CATCH")
    out = rt.drain_uart_output()
    assert b"*** RETURN STACK UNDERFLOW @" in out
    assert b"CORE=00" in out
    count, code, addr, _pc = _read_fault_record(rt, 0)
    assert count == 1
    assert code == u64(-6)
    assert addr == rt.main_context.returns.empty_pointer + 8
    # Prompt/interpreter still works after recovery.
    rt.evaluate(b"7 8 +")
    assert rt.main_context.data.snapshot() == (15,)


@pytest.mark.parametrize("executor", EXECUTORS)
def test_stack_reserve_pin_leaves_memory_below_floor_minus_reserve_untouched(executor: str) -> None:
    rt = _runtime(executor, kdos=True)
    rt.evaluate(b"STACK-BOUNDS@ DROP DROP SWAP DROP")
    ds_top = rt.main_context.data.pop()
    new_floor = ds_top - 256
    sentinel_start = new_floor - STACK_RESERVE - 64
    sentinel = bytes([0xA5] * 64)
    rt.memory.write_bytes(sentinel_start, sentinel)
    rt.evaluate(f"{new_floor} STACK-FLOOR! : BLOW-DS BEGIN 1 AGAIN ; ' BLOW-DS CATCH".encode())
    assert rt.main_context.data.snapshot() == (u64(-3),)
    rt.main_context.data.clear()
    assert rt.memory.read_bytes(sentinel_start, 64) == sentinel


@pytest.mark.parametrize("executor", EXECUTORS)
def test_slot_overflow_faults_and_foreground_continues(executor: str) -> None:
    rt = _runtime(executor, kdos=True)
    rt.evaluate(b"""
VARIABLE SLOT-CODE  0 SLOT-CODE !
VARIABLE SLOT-DEPTH 0 SLOT-DEPTH !
: SLOT-CHECK  11 22 DEPTH SLOT-DEPTH ! 2DROP ;
: SLOT-BLOW   BEGIN 1 AGAIN ;
: SLOT-CATCH  ['] SLOT-BLOW CATCH SLOT-CODE ! ;
' SLOT-CHECK BACKGROUND PAUSE
' SLOT-CATCH BACKGROUND PAUSE
""")
    assert rt.memory.read64(rt.find("SLOT-DEPTH").body_address) == 2
    assert rt.memory.read64(rt.find("SLOT-CODE").body_address) == u64(-3)

    # Uncaught slot overflow ends the slot with report; foreground continues.
    rt.evaluate(b"' SLOT-BLOW BACKGROUND")
    with pytest.raises(ForthAbort):
        rt.evaluate(b"PAUSE")
    out = rt.drain_uart_output()
    assert b"*** DATA STACK OVERFLOW @" in out
    assert rt.evaluate(b"1 TASK? 99") is not None
    assert rt.main_context.data.snapshot() == (0, 99)


@pytest.mark.parametrize("executor", EXECUTORS)
def test_worker_overflow_reports_and_recovers_for_next_job(executor: str) -> None:
    rt = _runtime(executor, cores=2, kdos=True)
    rt.evaluate(b"""
VARIABLE W-DEPTH 0 W-DEPTH !
VARIABLE W-DONE  0 W-DONE !
: WAIT1 ( -- ) BEGIN 1 CORE-STATUS 0= UNTIL ;
: W-OK   10 20 30 DEPTH W-DEPTH ! 2DROP DROP 77 W-DONE ! ;
: W-BLOW BEGIN 1 AGAIN ;
' W-BLOW 1 WAKE-CORE WAIT1
""")
    out = rt.drain_uart_output()
    assert b"*** DATA STACK OVERFLOW @" in out
    assert b"CORE=01" in out
    count, code, _addr, _pc = _read_fault_record(rt, 1)
    assert count == 1
    assert code == u64(-3)

    # Worker accepts next job and DEPTH is accurate.
    rt.evaluate(b"' W-OK 1 WAKE-CORE WAIT1")
    assert rt.memory.read64(rt.find("W-DEPTH").body_address) == 3
    assert rt.memory.read64(rt.find("W-DONE").body_address) == 77


@pytest.mark.parametrize("executor", EXECUTORS)
def test_kdos_bank0_heap_moves_foreground_ds_floor(executor: str) -> None:
    rt = _runtime(executor, kdos=True)
    rt.evaluate(b"HEAP-SETUP STACK-BOUNDS@ DROP DROP DROP")
    floor_empty = rt.main_context.data.pop()

    rt.evaluate(b"1024 (BANK0-ALLOCATE) DROP STACK-BOUNDS@ DROP DROP DROP")
    floor_alloc = rt.main_context.data.pop()
    assert floor_alloc > floor_empty
    assert floor_alloc - floor_empty >= 1024

    rt.evaluate(b"DUP (BANK0-FREE)")
    rt.evaluate(b"STACK-BOUNDS@ DROP DROP DROP")
    floor_freed = rt.main_context.data.pop()
    assert floor_freed == floor_empty


@pytest.mark.parametrize("executor", EXECUTORS)
def test_hybrid_routine_call_crossing_return_floor_raises_guest_minus_5(executor: str) -> None:
    owner = HybridRuntime.create(
        executor=executor,
        geometry={"bank0_size": 1 << 20, "external_size": 1 << 20},
    )
    try:
        rt = owner.semantic
        source = KDOS_PATH.read_bytes().replace(b"\n_AUTOEXEC-RUN\n", b"\n             \n")
        rt.evaluate(source, source_name="kdos.f")
        rt.drain_uart_output()
        owner.register(
            RoutineDeclaration(
                "HREC",
                bytes(assemble("mov r12, r3\ncall.l r12\nret.l")),
                input_cells=0,
                output_cells=0,
            )
        )
        rt.evaluate(b"' HREC CATCH")
        assert rt.main_context.data.snapshot() == (u64(-5),)
        rt.main_context.data.clear()
        count, code, addr, pc = _read_fault_record(rt, 0)
        assert count == 1
        assert code == u64(-5)
        assert addr < rt.main_context.returns.floor
        assert pc != 0
    finally:
        owner.close()


@pytest.mark.parametrize("executor", EXECUTORS)
def test_peak_depth_tracking_captures_transient_native_and_python_peaks(executor: str) -> None:
    rt = _runtime(executor)
    rt.evaluate(b"""
: RECURSE-RS ( n -- ) DUP 0> IF 1- RECURSE ELSE DROP THEN ;
: PEAK-DS    ( -- )   20 0 DO I LOOP 20 0 DO DROP LOOP ;
""")
    rt.main_context.data.reset_peak_depth()
    rt.main_context.returns.reset_peak_depth()
    rt.evaluate(b"PEAK-DS 12 RECURSE-RS")
    peaks = rt.stack_peak_depths()["core0_foreground"]
    assert peaks["ds_peak_cells"] >= 20
    assert peaks["rs_peak_cells"] >= 13
    assert peaks["ds_headroom_cells"] >= 0
    assert peaks["rs_headroom_cells"] >= 0
