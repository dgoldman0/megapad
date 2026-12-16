# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Stage 8b speculative parallel rounds: 1-, 2-, and 4-lane differential suite."""

from __future__ import annotations

import gc
import hashlib
import random
import weakref

import pytest

from simulator.platform import Topology, create_address_space
from simulator.runtime import MegaForthRuntime


def _make_runtime(
    *,
    full_cores: int = 4,
    clusters: int = 0,
    quantum: int = 256,
    dense_backing: bool = True,
    execution_backend: str = "native",
    parallel_lanes: int | None = None,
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
        parallel_lanes=parallel_lanes,
    )


def _snapshot(rt: MegaForthRuntime, addr: int, n_bytes: int) -> dict[str, object]:
    raw = rt.memory.read_bytes(addr, n_bytes)
    return {
        "mem_sha256": hashlib.sha256(raw).hexdigest(),
        "uart": bytes(rt.uart_output),
        "clock": rt.timer.counter,
        "states": [rt.cores.state(c) for c in range(rt.cores.total_cores)],
        "steps": [rt.cores.steps(c) for c in range(rt.cores.total_cores)],
        "jobs": [rt.cores.job(c) for c in range(rt.cores.total_cores)],
    }


@pytest.mark.parametrize("lanes", [0, 1, 2, 4])
def test_disjoint_four_full_cores_zero_rollbacks(lanes: int) -> None:
    """All 4 full cores (including core 0) compute disjoint arrays with 0 rollbacks."""

    program = b"""
    CREATE BUF 4096 ALLOT
    : WORK ( -- )
      COREID 1024 * BUF +
      128 0 DO
        I COREID 1+ * 17 XOR OVER I CELLS + !
      LOOP
      DROP ;
    : GO ( -- )
      ['] WORK 1 WAKE-CORE
      ['] WORK 2 WAKE-CORE
      ['] WORK 3 WAKE-CORE
      WORK
      BEGIN 1 CORE-STATUS 2 CORE-STATUS OR 3 CORE-STATUS OR WHILE REPEAT ;
    """
    ref = _make_runtime(quantum=128, execution_backend="python")
    ref.evaluate(program)
    ref.evaluate(b"GO")
    buf_addr = ref.dictionary.find(b"BUF").body_address
    expected = _snapshot(ref, buf_addr, 4096)

    nat = _make_runtime(quantum=128, execution_backend="native", parallel_lanes=lanes)
    nat.evaluate(program)
    nat.evaluate(b"GO")
    assert _snapshot(nat, buf_addr, 4096) == expected

    stats = nat._native_execution.parallel_stats()
    if lanes == 0:
        assert stats["parallel_rounds"] == 0
    else:
        assert stats["parallel_rounds"] > 0
        assert stats["speculative_full_commits"] > 0
        assert stats["speculative_rollbacks"] == 0


@pytest.mark.parametrize("lanes", [1, 2, 4])
def test_forced_raw_conflict_triggers_rollback_and_matches_sequential(lanes: int) -> None:
    """Two cores reading and writing one shared cell trigger rollback and match Python."""

    program = b"""
    CREATE SH 64 ALLOT
    0 SH !  0 SH 8 + !  0 SH 16 + !  0 SH 24 + !
    : W1 ( -- )
      50 0 DO I 1+ SH ! LOOP ;
    : W2 ( -- )
      0 50 0 DO SH @ + LOOP SH 8 + ! ;
    : W3 ( -- )
      0 50 0 DO SH @ SH 8 + @ + + LOOP SH 16 + ! ;
    : RUN-CONFLICT ( -- )
      ['] W1 1 WAKE-CORE
      ['] W2 2 WAKE-CORE
      ['] W3 3 WAKE-CORE
      BEGIN 1 CORE-STATUS 2 CORE-STATUS OR 3 CORE-STATUS OR WHILE REPEAT ;
    """
    ref = _make_runtime(quantum=64, execution_backend="python")
    ref.evaluate(program)
    ref.evaluate(b"RUN-CONFLICT")
    sh_addr = ref.dictionary.find(b"SH").body_address
    expected = _snapshot(ref, sh_addr, 64)

    nat = _make_runtime(quantum=64, execution_backend="native", parallel_lanes=lanes)
    nat.evaluate(program)
    nat.evaluate(b"RUN-CONFLICT")
    assert _snapshot(nat, sh_addr, 64) == expected

    stats = nat._native_execution.parallel_stats()
    assert stats["parallel_rounds"] > 0
    assert stats["speculative_rollbacks"] > 0


@pytest.mark.parametrize("lanes", [1, 2, 4])
def test_war_and_waw_without_raw_commit_without_rollback(lanes: int) -> None:
    """Section 4.8 rule: WAR and WAW without RAW commit cleanly in ascending order."""

    program = b"""
    CREATE CELLS2 32 ALLOT
    111 CELLS2 !
    222 CELLS2 8 + !
    : C1 ( -- )
      CELLS2 @ CELLS2 16 + !
      333 CELLS2 8 + ! ;
    : C2 ( -- )
      444 CELLS2 !
      555 CELLS2 8 + ! ;
    """
    ref = _make_runtime(quantum=1024, execution_backend="python")
    ref.evaluate(program)
    ref.cores.wake_core(ref.dictionary.find(b"C1").xt, 1)
    ref.cores.wake_core(ref.dictionary.find(b"C2").xt, 2)
    ref.cores.run_rounds()
    base = ref.dictionary.find(b"CELLS2").body_address
    expected = _snapshot(ref, base, 32)

    nat = _make_runtime(quantum=1024, execution_backend="native", parallel_lanes=lanes)
    nat.evaluate(program)
    nat.cores.wake_core(nat.dictionary.find(b"C1").xt, 1)
    nat.cores.wake_core(nat.dictionary.find(b"C2").xt, 2)
    nat.cores.run_rounds()
    assert _snapshot(nat, base, 32) == expected
    assert nat.memory.read64(base) == 444
    assert nat.memory.read64(base + 8) == 555
    assert nat.memory.read64(base + 16) == 111

    stats = nat._native_execution.parallel_stats()
    assert stats["parallel_rounds"] >= 1
    assert stats["speculative_rollbacks"] == 0


@pytest.mark.parametrize("lanes", [1, 2, 4])
def test_subcell_byte_stores_merge_and_raw_rollback(lanes: int) -> None:
    """Distinct byte stores in the same cell merge byte-exact; sub-cell RAW rolls back."""

    # Case 1: distinct bytes written in the same 8-byte cell, no RAW.
    merge_prog = b"""
    CREATE WORD1 16 ALLOT
    0 WORD1 !
    : B1 ( -- ) 11 WORD1 C! ;
    : B2 ( -- ) 22 WORD1 1+ C! ;
    : B3 ( -- ) 33 WORD1 2 + C! ;
    """
    ref = _make_runtime(quantum=256, execution_backend="python")
    ref.evaluate(merge_prog)
    for c, name in ((1, b"B1"), (2, b"B2"), (3, b"B3")):
        ref.cores.wake_core(ref.dictionary.find(name).xt, c)
    ref.cores.run_rounds()
    addr = ref.dictionary.find(b"WORD1").body_address
    expected = _snapshot(ref, addr, 16)

    nat = _make_runtime(quantum=256, execution_backend="native", parallel_lanes=lanes)
    nat.evaluate(merge_prog)
    for c, name in ((1, b"B1"), (2, b"B2"), (3, b"B3")):
        nat.cores.wake_core(nat.dictionary.find(name).xt, c)
    nat.cores.run_rounds()
    assert _snapshot(nat, addr, 16) == expected
    assert nat.memory.read8(addr) == 11
    assert nat.memory.read8(addr + 1) == 22
    assert nat.memory.read8(addr + 2) == 33
    assert nat._native_execution.parallel_stats()["speculative_rollbacks"] == 0

    # Case 2: core 1 writes byte 0, core 2 reads full cell -> must roll back.
    raw_prog = b"""
    CREATE WORD2 16 ALLOT
    0 WORD2 !  0 WORD2 8 + !
    : WBYTE ( -- ) 77 WORD2 C! ;
    : RWORD ( -- ) WORD2 @ WORD2 8 + ! ;
    """
    ref2 = _make_runtime(quantum=256, execution_backend="python")
    ref2.evaluate(raw_prog)
    ref2.cores.wake_core(ref2.dictionary.find(b"WBYTE").xt, 1)
    ref2.cores.wake_core(ref2.dictionary.find(b"RWORD").xt, 2)
    ref2.cores.run_rounds()
    addr2 = ref2.dictionary.find(b"WORD2").body_address
    expected2 = _snapshot(ref2, addr2, 16)

    nat2 = _make_runtime(quantum=256, execution_backend="native", parallel_lanes=lanes)
    nat2.evaluate(raw_prog)
    nat2.cores.wake_core(nat2.dictionary.find(b"WBYTE").xt, 1)
    nat2.cores.wake_core(nat2.dictionary.find(b"RWORD").xt, 2)
    nat2.cores.run_rounds()
    assert _snapshot(nat2, addr2, 16) == expected2
    assert nat2.memory.read64(addr2 + 8) == 77
    assert nat2._native_execution.parallel_stats()["speculative_rollbacks"] > 0


@pytest.mark.parametrize("lanes", [1, 2, 4])
def test_spinlock_counter_across_four_cores(lanes: int) -> None:
    """Spinlock-protected shared counter matches Python across 1, 2, and 4 lanes."""

    program = b"""
    VARIABLE CNT
    0 CNT !
    : LJOB ( -- )
      30 0 DO
        BEGIN 4 SPIN@ WHILE REPEAT
        1 CNT +!
        4 SPIN!
      LOOP ;
    : GO-LJOB ( -- )
      ['] LJOB 1 WAKE-CORE
      ['] LJOB 2 WAKE-CORE
      ['] LJOB 3 WAKE-CORE
      LJOB
      BEGIN 1 CORE-STATUS 2 CORE-STATUS OR 3 CORE-STATUS OR WHILE REPEAT ;
    """
    ref = _make_runtime(quantum=64, execution_backend="python")
    ref.evaluate(program)
    ref.evaluate(b"GO-LJOB")
    addr = ref.dictionary.find(b"CNT").body_address
    expected = _snapshot(ref, addr, 8)

    nat = _make_runtime(quantum=64, execution_backend="native", parallel_lanes=lanes)
    nat.evaluate(program)
    nat.evaluate(b"GO-LJOB")
    assert _snapshot(nat, addr, 8) == expected
    assert nat.memory.read64(addr) == 120


@pytest.mark.parametrize("lanes", [1, 2, 4])
def test_cross_page_unaligned_scalars(lanes: int) -> None:
    """Unaligned 8-byte reads/writes at every odd cross-page split match Python."""

    program = b"""
    CREATE PAGEBUF 16384 ALLOT
    PAGEBUF 16384 165 FILL
    : CROSS ( -- )
      COREID 1 = IF PAGEBUF 4096 + 1 - THEN
      COREID 2 = IF PAGEBUF 8192 + 3 - THEN
      COREID 3 = IF PAGEBUF 12288 + 5 - THEN
      20 0 DO
        I 1000003 * COREID 777 * + OVER !
        DUP @ 1+ OVER !
      LOOP
      DROP ;
    """
    ref = _make_runtime(quantum=128, execution_backend="python")
    ref.evaluate(program)
    xt_ref = ref.dictionary.find(b"CROSS").xt
    for c in (1, 2, 3):
        ref.cores.wake_core(xt_ref, c)
    ref.cores.run_rounds()
    base = ref.dictionary.find(b"PAGEBUF").body_address
    expected = _snapshot(ref, base, 16384)

    nat = _make_runtime(quantum=128, execution_backend="native", parallel_lanes=lanes)
    nat.evaluate(program)
    xt_nat = nat.dictionary.find(b"CROSS").xt
    for c in (1, 2, 3):
        nat.cores.wake_core(xt_nat, c)
    nat.cores.run_rounds()
    assert _snapshot(nat, base, 16384) == expected
    assert nat._native_execution.parallel_stats()["parallel_rounds"] > 0


def test_kdos_stage3_multicore_cases_all_lanes_bit_exact() -> None:
    """All Stage 3 KDOS multicore cases match Python bit-for-bit on lanes 1, 2, and 4."""

    from pathlib import Path
    from tests.test_multicore_differential import (
        CASES,
        WORKER_SLOTS,
        _definition,
        _memory_digest,
        _report,
        case_word,
    )
    from simulator.runtime import BlockedExecution, IdleWake, YieldedExecution

    kdos = (Path(__file__).resolve().parents[2] / "kdos.f").read_bytes()

    def run_all_cases(*, backend: str, lanes: int | None):
        memory = create_address_space(
            topology=Topology(full_cores=4),
            bank0_size=1 << 20,
            external_size=8 << 20,
            dense_backing=True,
        )
        rt = MegaForthRuntime(
            memory=memory,
            execution_backend=backend,
            parallel_lanes=lanes,
        )
        rt.evaluate(kdos, source_name="kdos.f")
        rt.drain_uart_output()
        results = {}
        for name, (setup, body) in CASES.items():
            word = case_word(name)
            rt.evaluate(setup + b"\n" + _definition(word, body, WORKER_SLOTS))
            rt.drain_uart_output()
            res = rt.run_until_blocked(word)
            steps = res.semantic_steps
            while isinstance(res, (BlockedExecution, YieldedExecution)):
                if isinstance(res, YieldedExecution):
                    res = rt.resume_yielded(res.suspension)
                else:
                    assert rt.idle_wake_due
                    receipt = rt.deliver_idle_wake(res.suspension, IdleWake.INTERRUPT)
                    res = rt.resume(res.suspension, receipt)
                steps += res.semantic_steps
            rt.run_rounds()
            results[name] = (
                _report(rt.drain_uart_output()),
                steps,
                tuple(tuple(core.values()) for core in rt.core_status()),
                rt.timer.counter,
                _memory_digest(rt.memory),
            )
        pstats = None if rt._native_execution is None else rt._native_execution.parallel_stats()
        return results, pstats

    ref_results, _ = run_all_cases(backend="python", lanes=0)
    for lanes in (1, 2, 4):
        nat_results, pstats = run_all_cases(backend="native", lanes=lanes)
        assert nat_results == ref_results, f"KDOS Stage 3 mismatch on lanes={lanes}"
        assert pstats is not None
        assert pstats["parallel_rounds"] > 0
        assert pstats["speculative_commits"] > 0


@pytest.mark.parametrize("lanes", [1, 2, 4])
def test_twelve_microcores_parallel_and_mpu_fault(lanes: int) -> None:
    """12 microcores across 3 clusters execute speculatively in parallel and match Python."""

    program = b"""
    CREATE MRES 96 ALLOT
    CREATE MBUF 96 ALLOT
    KERNEL: MKERN ( arg -- res )
      DUP 120 0 DO I 3 * + LOOP
      DUP COREID 4 - CELLS MBUF + ! ;KERNEL
    : RUN12 ( -- )
      16 4 DO
        I 10 * ['] MKERN I KERNEL-RUN DROP
      LOOP
      16 4 DO
        I KERNEL-WAIT I 4 - CELLS MRES + !
      LOOP ;
    """
    ref = _make_runtime(full_cores=4, clusters=3, quantum=96, execution_backend="python")
    ref.evaluate(program)
    ref.evaluate(b"RUN12")
    mres = ref.dictionary.find(b"MRES").body_address
    expected_mres = _snapshot(ref, mres, 96)

    nat = _make_runtime(
        full_cores=4, clusters=3, quantum=96, execution_backend="native", parallel_lanes=lanes
    )
    nat.evaluate(program)
    nat.evaluate(b"RUN12")
    assert _snapshot(nat, mres, 96) == expected_mres
    stats = nat._native_execution.parallel_stats()
    assert stats["parallel_rounds"] > 0
    assert stats["speculative_full_commits"] > 0
    assert stats["speculative_rollbacks"] == 0

    # Faulting microcore alongside healthy microcores in the same parallel round.
    fault_prog = b"""
    CREATE SAFE 64 ALLOT
    KERNEL: MOK ( n -- n' ) 40 0 DO 1+ LOOP ;KERNEL
    KERNEL: MBAD ( addr -- r )
      SAFE CL-MPU-BASE! SAFE 64 + CL-MPU-LIMIT! 1 CL-PRIV!
      99 SWAP ! ;KERNEL
    VARIABLE R4  VARIABLE R5
    : RUN-MIX ( -- )
      10 ['] MOK 4 KERNEL-RUN DROP
      SAFE 8192 + ['] MBAD 5 KERNEL-RUN DROP
      4 KERNEL-WAIT R4 !
      5 KERNEL-WAIT R5 ! ;
    """
    nat.evaluate(fault_prog)
    nat.evaluate(b"RUN-MIX")
    assert nat.memory.read64(nat.dictionary.find(b"R4").body_address) == 50
    assert nat.memory.read64(nat.dictionary.find(b"R5").body_address) == (1 << 64) - 22


def _generate_multicore_program(seed: int, *, shared_slots: int) -> bytes:
    """Generate a deterministic Forth multicore program mixing compute and sharing."""

    rng = random.Random(seed)
    lines = [
        f"CREATE ARENA {shared_slots * 8} ALLOT",
        f"ARENA {shared_slots * 8} 0 FILL",
        "CREATE PRIV 256 ALLOT",
        "PRIV 256 0 FILL",
        ": MIX ( a b -- c ) OVER + XOR 1+ ;",
    ]
    for c in range(4):
        body = []
        iters = rng.randint(12, 28)
        body.append(f"{iters} 0 DO")
        for _ in range(rng.randint(3, 6)):
            kind = rng.choice(["cell_rw", "byte_w", "priv_acc", "rstack", "locked"])
            slot = rng.randrange(shared_slots)
            if kind == "cell_rw":
                rslot = rng.randrange(shared_slots)
                body.append(
                    f"ARENA {rslot * 8} + @ I {rng.randint(1, 9)} + MIX ARENA {slot * 8} + !"
                )
            elif kind == "byte_w":
                boff = rng.randrange(shared_slots * 8)
                body.append(f"I {c + 1} + 255 AND ARENA {boff} + C!")
            elif kind == "priv_acc":
                pslot = c * 8 + rng.randrange(8)
                body.append(f"I 1+ PRIV {pslot * 8} + +!")
            elif kind == "rstack":
                body.append(f"I >R {rng.randint(2, 7)} R> * PRIV {c * 64} + +!")
            else:
                lock = rng.randint(4, 7)
                body.append(
                    f"BEGIN {lock} SPIN@ WHILE REPEAT "
                    f"1 ARENA {slot * 8} + +! {lock} SPIN!"
                )
        body.append("LOOP")
        lines.append(f": JOB{c} ( -- ) " + " ".join(body) + " ;")
    lines.append(
        ": RUN-GEN ( -- ) "
        "['] JOB1 1 WAKE-CORE ['] JOB2 2 WAKE-CORE ['] JOB3 3 WAKE-CORE "
        "JOB0 "
        "BEGIN 1 CORE-STATUS 2 CORE-STATUS OR 3 CORE-STATUS OR WHILE REPEAT ;"
    )
    return ("\n".join(lines) + "\n").encode("ascii")


@pytest.mark.parametrize(
    ("seed", "shared_slots", "quantum"),
    [
        (101, 4, 37),
        (202, 16, 64),
        (303, 64, 128),
        (404, 8, 53),
    ],
)
def test_generated_multicore_programs_all_lanes_bit_exact(
    seed: int, shared_slots: int, quantum: int
) -> None:
    """Seeded generated programs match Python bit-for-bit on lanes 0, 1, 2, and 4."""

    program = _generate_multicore_program(seed, shared_slots=shared_slots)
    ref = _make_runtime(quantum=quantum, execution_backend="python")
    ref.evaluate(program)
    ref.evaluate(b"RUN-GEN")
    arena = ref.dictionary.find(b"ARENA").body_address
    priv = ref.dictionary.find(b"PRIV").body_address
    expected_arena = _snapshot(ref, arena, shared_slots * 8)
    expected_priv = _snapshot(ref, priv, 256)

    for lanes in (0, 1, 2, 4):
        nat = _make_runtime(
            quantum=quantum, execution_backend="native", parallel_lanes=lanes
        )
        nat.evaluate(program)
        nat.evaluate(b"RUN-GEN")
        assert _snapshot(nat, arena, shared_slots * 8) == expected_arena, (
            f"seed={seed} lanes={lanes} arena mismatch"
        )
        assert _snapshot(nat, priv, 256) == expected_priv, (
            f"seed={seed} lanes={lanes} priv mismatch"
        )


def test_parallel_lanes_env_validation_and_pool_gc(monkeypatch) -> None:
    """MEGAFORTH_PARALLEL_LANES is honored, invalid values fail, and threads join on GC."""

    monkeypatch.setenv("MEGAFORTH_PARALLEL_LANES", "2")
    rt = _make_runtime(parallel_lanes=None)
    assert rt.cores.parallel_lanes == 2

    monkeypatch.setenv("MEGAFORTH_PARALLEL_LANES", "3")
    with pytest.raises(ValueError, match="parallel_lanes"):
        _make_runtime(parallel_lanes=None)
    monkeypatch.delenv("MEGAFORTH_PARALLEL_LANES")

    with pytest.raises(ValueError, match="parallel_lanes"):
        _make_runtime(parallel_lanes=3)

    # Spawn 4-lane thread pool, run parallel rounds, drop reference, confirm clean GC.
    def run_and_drop():
        r = _make_runtime(quantum=64, parallel_lanes=4)
        r.evaluate(b"CREATE T 32 ALLOT : W 100 0 DO I COREID CELLS T + +! LOOP ;")
        xt = r.dictionary.find(b"W").xt
        for c in (1, 2, 3):
            r.cores.wake_core(xt, c)
        r.cores.run_rounds()
        assert r._native_execution.parallel_stats()["parallel_rounds"] > 0
        return weakref.ref(r)

    ref = run_and_drop()
    gc.collect()
    assert ref() is None
