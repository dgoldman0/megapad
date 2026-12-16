# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Stage 8a native worker turns: residency, native MMIO/spinlocks/IDL, and parity."""

from __future__ import annotations

import gc
import weakref

import pytest

from simulator.errors import ExecutionError
from simulator.platform import Topology, create_address_space
from simulator.runtime import MegaForthRuntime


def _make_runtime(
    *,
    full_cores: int = 4,
    clusters: int = 0,
    quantum: int = 256,
    dense_backing: bool = False,
    execution_backend: str = "native",
) -> MegaForthRuntime:
    memory = create_address_space(
        topology=Topology(full_cores=full_cores, clusters=clusters),
        bank0_size=1 << 20,
        dense_backing=True if dense_backing else None,
    )
    return MegaForthRuntime(
        memory=memory,
        execution_backend=execution_backend,
        turn_quantum_steps=quantum,
    )


def _snapshot_state(rt: MegaForthRuntime, addr: int, n_cells: int) -> dict[str, object]:
    return {
        "cells": [rt.memory.read64(addr + 8 * i) for i in range(n_cells)],
        "uart": bytes(rt.uart_output),
        "clock": rt.timer.counter,
        "steps": [rt.cores.steps(c) for c in range(rt.cores.total_cores)],
    }


@pytest.mark.parametrize("dense_backing", [False, True])
def test_multi_turn_worker_residency_and_parity(dense_backing: bool) -> None:
    """Multi-turn compute workers stay resident in C++ and match Python bit-for-bit."""

    program = b"""
    CREATE RES 32 ALLOT
    : WORK ( -- )
      0 200 0 DO I + LOOP
      COREID CELLS RES + ! ;
    : GO ( -- )
      ['] WORK 1 WAKE-CORE
      ['] WORK 2 WAKE-CORE
      ['] WORK 3 WAKE-CORE
      BEGIN 1 CORE-STATUS 2 CORE-STATUS OR 3 CORE-STATUS OR WHILE REPEAT ;
    """
    ref = _make_runtime(quantum=128, dense_backing=dense_backing, execution_backend="python")
    nat = _make_runtime(quantum=128, dense_backing=dense_backing, execution_backend="native")
    for rt in (ref, nat):
        rt.evaluate(program)
        rt.evaluate(b"GO")

    res_addr = nat.dictionary.find(b"RES").body_address
    assert _snapshot_state(nat, res_addr, 4) == _snapshot_state(ref, res_addr, 4)
    expected = sum(range(200))
    for core in (1, 2, 3):
        assert nat.memory.read64(res_addr + 8 * core) == expected
    assert nat._native_execution.native_worker_turns > 0
    # After completion, no worker remains resident or suspended.
    assert all(w is None for w in nat.cores._native_workers)
    assert all(s is None for s in nat.cores._suspensions)


@pytest.mark.parametrize("quantum", [17, 31, 101])
def test_odd_quantum_boundary_exact_step_parity(quantum: int) -> None:
    """Odd quantums where 1 tick remains before a 2-tick op match Python's exact steps."""

    program = b"""
    CREATE OUT 32 ALLOT
    : STEPPER ( -- )
      1 40 0 DO DUP 3 * 1+ XOR LOOP
      COREID CELLS OUT + ! ;
    : RUN-ALL ( -- )
      ['] STEPPER 1 WAKE-CORE
      ['] STEPPER 2 WAKE-CORE
      ['] STEPPER 3 WAKE-CORE
      BEGIN 1 CORE-STATUS 2 CORE-STATUS OR 3 CORE-STATUS OR WHILE REPEAT ;
    """
    ref = _make_runtime(quantum=quantum, dense_backing=True, execution_backend="python")
    nat = _make_runtime(quantum=quantum, dense_backing=True, execution_backend="native")
    for rt in (ref, nat):
        rt.evaluate(program)
        rt.evaluate(b"RUN-ALL")

    out_addr = nat.dictionary.find(b"OUT").body_address
    assert _snapshot_state(nat, out_addr, 4) == _snapshot_state(ref, out_addr, 4)
    assert nat._native_execution.native_worker_turns > 0


def test_native_spinlock_contention_and_invalid_lock() -> None:
    """SPIN@ / SPIN! contend natively across cores and match Python exactly."""

    program = b"""
    VARIABLE ACC
    0 ACC !
    : INC-LOCKED ( -- )
      25 0 DO
        BEGIN 5 SPIN@ WHILE REPEAT
        1 ACC +!
        5 SPIN!
      LOOP ;
    : RUN-LOCK ( -- )
      ['] INC-LOCKED 1 WAKE-CORE
      ['] INC-LOCKED 2 WAKE-CORE
      ['] INC-LOCKED 3 WAKE-CORE
      INC-LOCKED
      BEGIN 1 CORE-STATUS 2 CORE-STATUS OR 3 CORE-STATUS OR WHILE REPEAT ;
    """
    ref = _make_runtime(quantum=64, dense_backing=True, execution_backend="python")
    nat = _make_runtime(quantum=64, dense_backing=True, execution_backend="native")
    for rt in (ref, nat):
        rt.evaluate(program)
        rt.evaluate(b"RUN-LOCK")

    acc_addr = nat.dictionary.find(b"ACC").body_address
    assert _snapshot_state(nat, acc_addr, 1) == _snapshot_state(ref, acc_addr, 1)
    assert nat.memory.read64(acc_addr) == 100
    assert nat._native_execution.native_worker_turns > 0

    # Invalid lock ID declines to Python and raises the canonical ExecutionError.
    nat.evaluate(b": BAD-LOCK 16 SPIN@ DROP ;")
    with pytest.raises(ExecutionError, match="SPIN@"):
        nat.evaluate(b"BAD-LOCK")
    nat.evaluate(b": BAD-UNLOCK 16 SPIN! ;")
    with pytest.raises(ExecutionError, match="SPIN!"):
        nat.evaluate(b"BAD-UNLOCK")


def test_native_idle_sleep_wake_and_pending_signal() -> None:
    """Worker IDL sleeps and wakes natively on IPI and matches Python exactly."""

    program = b"""
    : IDL [ 0 C, ] ;
    VARIABLE FLAG
    VARIABLE HITS
    0 FLAG !
    0 HITS !
    : SLEEPER ( -- )
      BEGIN
        1 HITS +!
        FLAG @ 0=
      WHILE
        IDL
      REPEAT ;
    : GO-IDLE ( -- )
      ['] SLEEPER 1 WAKE-CORE
      BEGIN HITS @ 1 < WHILE REPEAT
      42 1 IPI-SEND
      BEGIN HITS @ 2 < WHILE REPEAT
      1 FLAG !
      99 1 IPI-SEND
      BEGIN 1 CORE-STATUS WHILE REPEAT ;
    """
    ref = _make_runtime(quantum=128, dense_backing=True, execution_backend="python")
    nat = _make_runtime(quantum=128, dense_backing=True, execution_backend="native")
    for rt in (ref, nat):
        rt.evaluate(program)
        rt.evaluate(b"GO-IDLE")

    hits_addr = nat.dictionary.find(b"HITS").body_address
    assert _snapshot_state(nat, hits_addr, 1) == _snapshot_state(ref, hits_addr, 1)
    assert nat.memory.read64(hits_addr) == 3
    assert nat._native_execution.native_worker_turns > 0

    # Verify residency while sleeping in IDL before IPI wake.
    nat2 = _make_runtime(quantum=128, dense_backing=True, execution_backend="native")
    nat2.evaluate(program)
    xt = nat2.dictionary.find(b"SLEEPER").xt
    nat2.cores.wake_core(xt, 1)
    assert nat2.cores.run_rounds(max_rounds=1) == 1
    assert nat2.cores.state(1) == "asleep"
    assert nat2.cores._native_workers[1] is not None
    assert nat2.cores._suspensions[1] is None
    flag_addr = nat2.dictionary.find(b"FLAG").body_address
    nat2.memory.write64(flag_addr, 1)
    nat2.ipi_send(77, 1)
    nat2.cores.run_rounds()
    assert nat2.cores.state(1) == "idle"
    assert nat2.memory.read64(nat2.dictionary.find(b"HITS").body_address) == 2


def test_native_mmio_and_python_device_fallback_readopt() -> None:
    """Native MMIO handles SysInfo/Spinlock/Mailbox; Python devices decline & re-adopt."""

    program = b"""
    CREATE INFO 48 ALLOT
    HEX
    FFFFFF0000000310 CONSTANT REG-NCORES
    FFFFFF000000060C CONSTANT REG-LOCK3-ACQ
    FFFFFF000000060D CONSTANT REG-LOCK3-REL
    FFFFFF0000000800 CONSTANT REG-RTC-UPTIME
    DECIMAL
    : MMIO-WORK ( -- )
      NCORES INFO !
      N-FULL INFO 8 + !
      COREID MICRO? INFO 16 + !
      5 MICRO? INFO 24 + !
      REG-NCORES @ INFO 32 + !
      REG-LOCK3-ACQ C@
      0 REG-LOCK3-REL C!
      DROP
      REG-RTC-UPTIME @ DROP
      0 150 0 DO I + LOOP INFO 40 + ! ;
    : GO-MMIO ( -- )
      ['] MMIO-WORK 1 WAKE-CORE
      BEGIN 1 CORE-STATUS WHILE REPEAT ;
    """
    ref = _make_runtime(full_cores=4, clusters=1, quantum=96, dense_backing=True, execution_backend="python")
    nat = _make_runtime(full_cores=4, clusters=1, quantum=96, dense_backing=True, execution_backend="native")
    for rt in (ref, nat):
        rt.evaluate(program)
        rt.evaluate(b"GO-MMIO")

    info_addr = nat.dictionary.find(b"INFO").body_address
    assert _snapshot_state(nat, info_addr, 6) == _snapshot_state(ref, info_addr, 6)
    assert nat.memory.read64(info_addr) == 8
    assert nat.memory.read64(info_addr + 8) == 4
    assert nat.memory.read64(info_addr + 16) == 0
    assert nat.memory.read64(info_addr + 24) == (1 << 64) - 1
    assert nat.memory.read64(info_addr + 32) == 8
    assert nat.memory.read64(info_addr + 40) == sum(range(150))
    assert nat._native_execution.native_worker_turns > 0


def test_residency_inspection_and_eviction_on_invalidation() -> None:
    """Resident workers expose call chains & peaks and survive dictionary invalidation."""

    program = b"""
    VARIABLE RESULT
    0 RESULT !
    : INNER ( n -- n' ) 1+ ;
    : LONG-JOB ( -- )
      0 300 0 DO INNER LOOP RESULT ! ;
    """
    rt = _make_runtime(quantum=64, dense_backing=True, execution_backend="native")
    rt.evaluate(program)
    xt = rt.dictionary.find(b"LONG-JOB").xt
    rt.cores.wake_core(xt, 1)

    # Run 1 round so worker 1 yields on quantum and stays resident in C++.
    assert rt.cores.run_rounds(max_rounds=1) == 1
    assert rt.cores._native_workers[1] is not None
    assert rt.cores._suspensions[1] is None
    assert rt._native_execution.program.core_resident(1)

    chains = dict(rt.cores.suspended_call_chains())
    assert 1 in chains
    assert xt in chains[1]
    peaks = rt.cores.peak_depths()
    assert peaks[1]["rs_peak_cells"] >= 1

    # Trigger native plan invalidation (as DICT-ROLLBACK / DOES> does) while
    # worker 1 is paused between turns; it must evict cleanly and finish.
    rt._native_execution.invalidate()
    assert rt.cores._native_workers[1] is None
    assert rt.cores._suspensions[1] is not None
    assert not rt._native_execution.program.core_resident(1)

    rt.cores.run_rounds()
    res_addr = rt.dictionary.find(b"RESULT").body_address
    assert rt.memory.read64(res_addr) == 300


def test_microcore_native_turns_mpu_fault_and_cluster_reset() -> None:
    """Microcore kernels run natively, recover MPU faults to -22, and release on reset."""

    program = b"""
    CREATE MOUT 32 ALLOT
    KERNEL: M-ADD ( arg -- sum )
      DUP 80 0 DO I + LOOP ;KERNEL
    : RUN-MICRO ( -- )
      10 ['] M-ADD 4 KERNEL-RUN DROP
      20 ['] M-ADD 5 KERNEL-RUN DROP
      30 ['] M-ADD 6 KERNEL-RUN DROP
      40 ['] M-ADD 7 KERNEL-RUN DROP
      4 KERNEL-WAIT MOUT !
      5 KERNEL-WAIT MOUT 8 + !
      6 KERNEL-WAIT MOUT 16 + !
      7 KERNEL-WAIT MOUT 24 + ! ;
    """
    ref = _make_runtime(full_cores=4, clusters=1, quantum=96, dense_backing=True, execution_backend="python")
    nat = _make_runtime(full_cores=4, clusters=1, quantum=96, dense_backing=True, execution_backend="native")
    for rt in (ref, nat):
        rt.evaluate(program)
        rt.evaluate(b"RUN-MICRO")

    mout_addr = nat.dictionary.find(b"MOUT").body_address
    assert _snapshot_state(nat, mout_addr, 4) == _snapshot_state(ref, mout_addr, 4)
    base = sum(range(80))
    for i, arg in enumerate((10, 20, 30, 40)):
        assert nat.memory.read64(mout_addr + 8 * i) == arg + base
    assert nat._native_execution.native_worker_turns > 0

    # Microcore U-mode MPU fault must decline cleanly from native to Python (-22).
    mpu_program = b"""
    CREATE SAFE 64 ALLOT
    KERNEL: M-FAULT ( addr -- res )
      SAFE CL-MPU-BASE!
      SAFE 64 + CL-MPU-LIMIT!
      1 CL-PRIV!
      0 SWAP ! ;KERNEL
    VARIABLE FRES
    : RUN-FAULT ( -- )
      SAFE 4096 + ['] M-FAULT 4 KERNEL-RUN DROP
      4 KERNEL-WAIT FRES ! ;
    """
    nat.evaluate(mpu_program)
    nat.evaluate(b"RUN-FAULT")
    fres = nat.memory.read64(nat.dictionary.find(b"FRES").body_address)
    assert fres == (1 << 64) - 22
    assert nat.cores.clusters[0].cl_priv_level == 0

    # Disabling a cluster while a microcore is resident releases its C++ slot.
    nat.evaluate(b"KERNEL: M-LONG ( n -- n ) 500 0 DO 1+ LOOP ;KERNEL")
    xt = nat.dictionary.find(b"M-LONG").xt
    assert nat.cores.kernel_run(1, xt, 4) == 0
    assert nat.cores.run_rounds(max_rounds=1) == 1
    assert nat.cores._native_workers[4] is not None
    nat.evaluate(b"0 CLUSTER-EN!")
    assert nat.cores._native_workers[4] is None
    assert not nat._native_execution.program.core_resident(4)


def test_native_turns_runtime_collects_cleanly() -> None:
    """Binding platform/mailbox/spinlocks into NativeProgram creates no GC leak."""

    def build_and_run():
        rt = _make_runtime(full_cores=4, clusters=1, quantum=64, dense_backing=True)
        rt.evaluate(b"VARIABLE X : W 50 0 DO 1 X +! LOOP ;")
        xt = rt.dictionary.find(b"W").xt
        rt.cores.wake_core(xt, 1)
        rt.cores.run_rounds(max_rounds=1)
        assert rt.cores._native_workers[1] is not None
        return weakref.ref(rt)

    ref = build_and_run()
    gc.collect()
    assert ref() is None
