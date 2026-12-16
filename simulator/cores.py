# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""The hosted simulator's full cores and the rounds they run in.

A machine profile with more than one full core runs its cores in rounds
(docs/multicore-simulator-plan.md, sections 4.2 to 4.4). The native
``CoreScheduler`` (``simulator/accel/core_scheduler.h``) decides whose turn
comes next and when a sleeping core wakes. This module is the glue that runs
each turn on the runtime's dispatcher and tells the scheduler what ended it.

Core 0 runs the host's dispatch: the one a session or a caller of
``MegaForthRuntime.run_until_blocked`` started. Its turns end where that
dispatch suspends. A host call returns at the end of a round, or inside
core 0's turn when the host's own quantum is the shorter. The other cores
run the BIOS worker loop: a worker sleeps until a full core sends it a job
through ``WAKE-CORE`` or ``IPI-SEND``, runs the job on fresh stacks, and
sleeps again when the job returns, faults, aborts or quits. Any other signal
is a wake-up, which it acknowledges, as the BIOS's IPI handler does. Workers
take their turns only inside a host call that runs core 0's dispatch, or in
``run_rounds`` while core 0 runs none; host evaluation of source runs no
dispatch and gives them no turn.

Time follows the round: every turn starts with the Timer at the round's
start, and the round's end moves it on by the round's longest turn.
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import TYPE_CHECKING

from shared.cells import u64
from simulator import tacc as tacc_service
from simulator.clusters import (
    MICROCORES_PER_CLUSTER,
    HostedCluster,
)
from simulator.errors import (
    AlignmentFault,
    DivideByZeroFault,
    ExecutionError,
    ForthAbort,
    IllegalInstructionFault,
    PrivilegeFault,
    StackFault,
)
from simulator.memory import MemoryAccessError as GuestMemoryError
from simulator.stacks import (
    STACK_RESERVE,
    DataStack,
    ReturnStack,
    StackOverflow,
    StackUnderflow,
)
from simulator.tile import HostedTileService

if TYPE_CHECKING:
    from simulator.runtime import MegaForthRuntime


MAX_FULL_CORES = 4
# A turn's quantum in semantic steps, fixed in the machine profile and the
# same for both executors (decision 2 of the plan).
TURN_QUANTUM_STEPS = 65_536
# The steps a chiplet may take in one visit while every core sleeps: the
# emulator's IDLE_STEP_LIMIT (emulator/accel/mp64_accel.cpp).
REST_STEP_LIMIT = 4096
# Each full core's stack zone, its return stack in the upper half and its
# data stack in the lower, as bios.asm lays them out.
STACK_ZONE_BYTES = 0x10000
WORKER_DATA_BELOW_TOP = 0x8000
# Each microcore's 4 KiB zone: 2 KiB return stack [Z-0x800, Z) and 2 KiB
# data-stack spill area [Z-0x1000, Z-0x800) below the full-core stack zones.
MICRO_STACK_ZONE_BYTES = 0x1000
MICRO_DATA_BELOW_TOP = 0x800
# The zones lie below Bank 0's top or 1 MiB, whichever is lower.
STACK_ZONES_LIMIT = 1 << 20


class _NotRun:
    __slots__ = ()

    def __repr__(self) -> str:
        return "NOT_RUN"


@dataclass(slots=True)
class _NativeWorker:
    """Host metadata for a worker whose execution state lives in NativeProgram."""

    context: object
    meter: object
    root_id: int
    return_snapshot: tuple
    capture_checkpoint: int
    had_pointer_capture: bool


@dataclass(slots=True)
class _SpecItem:
    """One core prepared for a Stage 8b speculative parallel round."""

    core: int
    fresh: bool
    context: object
    meter: object
    root_id: int
    suspended: object | None = None


# What run_host returns when core 0 slept through the round.
NOT_RUN = _NotRun()


def stack_zone_top(bank0, core: int) -> int:
    """The top of full core ``core``'s stack zone in Bank 0."""

    return min(bank0.limit, STACK_ZONES_LIMIT) - core * STACK_ZONE_BYTES


def micro_stack_zone_top(bank0, full_cores: int, core: int) -> int:
    """The top of microcore ``core``'s 4 KiB stack zone in Bank 0."""

    micro_idx = core - full_cores
    return (
        min(bank0.limit, STACK_ZONES_LIMIT)
        - full_cores * STACK_ZONE_BYTES
        - micro_idx * MICRO_STACK_ZONE_BYTES
    )


class HostedCores:
    """The full cores of one runtime, their worker loop and their rounds."""

    def __init__(
        self,
        runtime: MegaForthRuntime,
        *,
        full_cores: int,
        clusters: int = 0,
        quantum: int,
        parallel_lanes: int | None = None,
    ) -> None:
        from simulator.native_execution import load_native_extension

        if isinstance(quantum, bool) or not isinstance(quantum, int):
            raise TypeError("the turn quantum must be an integer")
        if quantum < 1:
            raise ValueError("the turn quantum must be positive")
        if runtime._machine_owner is not None:
            raise ExecutionError(
                "machine routines run on the one-core profile alone"
            )
        extension = load_native_extension(required=True)
        self.runtime = runtime
        self.full_cores = full_cores
        self.cluster_count = clusters
        self.total_cores = full_cores + MICROCORES_PER_CLUSTER * clusters
        self.clusters: tuple[HostedCluster, ...] = tuple(
            HostedCluster(cid, full_cores + cid * MICROCORES_PER_CLUSTER)
            for cid in range(clusters)
        )
        self.scheduler = extension.CoreScheduler(self.total_cores, quantum)
        self._turn_end = extension.TurnEnd
        self._idle = extension.CoreState.IDLE
        self._turn_python = extension.TURN_PYTHON
        self._turn_quantum = extension.TURN_QUANTUM
        self._turn_spin = extension.TURN_SPIN
        self._turn_idle = extension.TURN_IDLE
        self._turn_done = extension.TURN_DONE
        self._turn_spec_boundary = extension.TURN_SPEC_BOUNDARY
        native = runtime._native_execution
        if parallel_lanes is None:
            if native is not None and native.is_dense and self.total_cores >= 2:
                self._parallel_lanes = 4 if self.total_cores >= 4 else 2
            else:
                self._parallel_lanes = 0
        else:
            if (
                isinstance(parallel_lanes, bool)
                or not isinstance(parallel_lanes, int)
                or parallel_lanes not in (0, 1, 2, 4)
            ):
                raise ValueError("parallel_lanes must be 0, 1, 2, or 4")
            self._parallel_lanes = parallel_lanes
        self.active = 0
        # The worker slots, which CORE-STATUS / KERNEL-STATUS read: the job
        # each core was last given, zero once it ends. Core 0's slot takes a
        # job and keeps it, since core 0 has no worker loop.
        self._jobs = [0] * self.total_cores
        self._micro_args = [0] * self.total_cores
        self._micro_results = [0] * self.total_cores
        # Each worker's job between its turns; core 0's suspension is the
        # host's (MegaForthRuntime._suspended_execution).
        self._suspensions: list[object | None] = [None] * self.total_cores
        # Workers whose execution state stays resident inside NativeProgram
        # across turns without constructing Python suspension objects.
        self._native_workers: list[_NativeWorker | None] = [None] * self.total_cores
        self._peak_ds = [0] * self.total_cores
        self._peak_rs = [0] * self.total_cores
        self._full_mask = (1 << full_cores) - 1
        bank0 = runtime._bank0
        self._zone_tops = [
            stack_zone_top(bank0, core) for core in range(full_cores)
        ] + [
            micro_stack_zone_top(bank0, full_cores, core)
            for core in range(full_cores, self.total_cores)
        ]
        lowest_floor = (
            self._zone_tops[-1] - MICRO_STACK_ZONE_BYTES
            if clusters > 0
            else self._zone_tops[-1] - STACK_ZONE_BYTES
        )
        if lowest_floor <= bank0.base + bank0.size // 4:
            raise ValueError("Bank 0 is too small for every core's stacks")
        platform = runtime.memory.mmio
        self.mailbox = platform.mailbox
        self.table = self.mailbox.table
        self._platform_table = platform.table
        # A worker's IPI handler takes a chiplet's signal as soon as one of
        # the worker's own accesses steps the chiplet into raising it.
        platform.signal_takers.takers = self._full_mask & ~1
        if clusters > 0 and platform.sysinfo is not None:
            platform.sysinfo.set_cluster_en_handler(self._on_cluster_en_change)
        # The engines of the cores whose turn is not running: each full core's
        # tile mode, control and source 1, its TACC and its FPCSR, all as at
        # reset. Each cluster shares one tile engine across its 4 microcores,
        # while every core keeps its own FPCSR.
        ports = runtime.chiplet_ports
        link = None if ports is None else ports.link
        self._tile_states: list[tuple | None] = [None] + [
            (0, 0, 0, tacc_service.HostedTACCService(runtime.memory, link))
            for _core in range(1, full_cores)
        ]
        self._cluster_tile_states: list[tuple] = [
            (0, 0, 0, tacc_service.HostedTACCService(runtime.memory, link))
            for _cluster in range(clusters)
        ]
        self._scalar_float = runtime.scalar_float
        self._fpcsrs = [0] * self.total_cores
        # The host's quantum for core 0's dispatch, kept while it runs.
        self._host_quantum: int | None = None
        # Whether another core has run since core 0's dispatch suspended:
        # its stacks may have changed, as on the machine.
        self.others_ran = False
        # The other cores' steps since the host last took them.
        self.other_steps = 0
        self._round_start_counter: int | None = None
        # The step meter's count when core 0's open turn in a host
        # evaluation last took its steps (run_word).
        self._open_mark: int | None = None
        # While core 0's turn runs: its dispatch's meter, the meter's count
        # when the turn last took its steps, and the count at which the turn
        # ends, where a dispatch that cannot detach to the host lets the
        # other cores take their turns in place (preempt_inline).
        self.turn_meter = None
        self._turn_mark = 0
        self.turn_deadline = 0

    # -- the cores' state -----------------------------------------------------

    def job(self, core: int) -> int:
        return self._jobs[core]

    def state(self, core: int) -> str:
        return self.scheduler.state(core).name.lower()

    def steps(self, core: int) -> int:
        return self.scheduler.steps(core)

    @property
    def parallel_lanes(self) -> int:
        return self._parallel_lanes

    def cluster_for(self, core: int) -> HostedCluster | None:
        """Return the HostedCluster owning ``core``, or None for full cores."""

        if self.full_cores <= core < self.total_cores:
            return self.clusters[(core - self.full_cores) // MICROCORES_PER_CLUSTER]
        return None

    def _on_cluster_en_change(self, mask: int) -> None:
        """Apply a SysInfo CLUSTER_EN mask update (resetting changed clusters)."""

        for cluster in self.clusters:
            want = bool((mask >> cluster.cluster_id) & 1)
            if want == cluster.enabled:
                continue
            cluster.enabled = want
            cluster.reset_shared_state()
            for mc in range(cluster.id_base, cluster.id_base + MICROCORES_PER_CLUSTER):
                native_worker = self._native_workers[mc]
                if native_worker is not None:
                    self._native_workers[mc] = None
                    native = self.runtime._native_execution
                    if native is not None:
                        native.release_core(mc)
                suspended = self._suspensions[mc]
                if suspended is not None:
                    self._suspensions[mc] = None
                    self.runtime._abandon_scheduled(suspended)
                self._jobs[mc] = 0
                self._micro_args[mc] = 0
                self._micro_results[mc] = 0
                self.acknowledge_all(mc)
                if self.scheduler.current != mc:
                    self.scheduler.rest(mc)

    def sync_active_mpu(self) -> None:
        """Synchronize the native executor's MPU filter with the active core."""

        native = self.runtime._native_execution
        if native is None:
            return
        cluster = self.cluster_for(self.active)
        if cluster is not None and cluster.cl_priv_level:
            memory = self.runtime.memory
            native.program.set_mpu(
                True,
                cluster.cl_mpu_base,
                cluster.cl_mpu_limit,
                memory._hbw_base,
                memory._hbw_limit,
            )
        else:
            native.program.set_mpu(False, 0, 0, 0, 0)

    def kernel_run(self, arg: int, xt: int, core: int) -> int:
        """``KERNEL-RUN ( arg xt core -- status )``."""

        cluster = self.cluster_for(core)
        if cluster is None or not cluster.enabled:
            return u64(-1)
        if not self.runtime.is_kernel_xt(xt):
            return u64(-2)
        if self._jobs[core] != 0:
            return u64(-3)
        self._micro_args[core] = u64(arg)
        self._micro_results[core] = 0
        self._jobs[core] = u64(xt)
        self.runtime.ipi_send(xt, core)
        return 0

    def kernel_wait_poll(self, core: int) -> tuple[bool, int]:
        """Poll microcore ``core`` for ``KERNEL-WAIT``. Returns ``(done, result)``."""

        cluster = self.cluster_for(core)
        if cluster is None or not cluster.enabled:
            return (True, u64(-1))
        if self._jobs[core] != 0:
            return (False, 0)
        return (True, self._micro_results[core])

    def kernel_status(self, core: int) -> int:
        if 0 <= core < self.total_cores:
            return self._jobs[core]
        return 0

    def kernel_result(self, core: int) -> int:
        if 0 <= core < self.total_cores:
            return self._micro_results[core]
        return 0

    def status(self) -> list[dict[str, object]]:
        """Each core's state, semantic steps, turns and job, for host
        diagnosis."""

        scheduler = self.scheduler
        return [
            {
                "core": core,
                "state": self.state(core),
                "semantic_steps": scheduler.steps(core),
                "turns": scheduler.turns(core),
                "job": self._jobs[core],
                "deadline_ms": scheduler.deadline(core),
            }
            for core in range(self.total_cores)
        ]

    def _evict_native_worker(self, core: int):
        """Materialize a resident native worker into a Python suspension."""

        worker = self._native_workers[core]
        if worker is None:
            return None
        from simulator.runtime import _DispatchCursor, _SuspendedExecution

        self._native_workers[core] = None
        native = self.runtime._native_execution
        assert native is not None
        xt, ip = native.evict_core(core, worker.context)
        self._record_worker_peaks(core, worker.context)
        handle = self.runtime._allocate_suspension_handle()
        had_capture = (
            worker.had_pointer_capture
            or worker.context.returns.has_pointer_captures_after(
                worker.capture_checkpoint
            )
        )
        suspended = _SuspendedExecution(
            handle=handle,
            context=worker.context,
            meter=worker.meter,
            starting_steps=0,
            root_id=worker.root_id,
            cursor=_DispatchCursor(xt, ip, host_yield=True),
            return_snapshot=worker.return_snapshot,
            capture_checkpoint=worker.capture_checkpoint,
            had_pointer_capture=had_capture,
            blocked_data_snapshot=(),
            blocked_return_snapshot=(),
            quantum_steps=None,
            machine_quantum_instructions=None,
        )
        worker.context._lease_for_suspension(handle.sequence)
        return suspended

    def evict_all_native_workers(self) -> None:
        """Evict every resident native worker before plans are invalidated."""

        for core in range(1, self.total_cores):
            if self._native_workers[core] is not None:
                self._suspensions[core] = self._evict_native_worker(core)

    def suspended_call_chains(self):
        """For each worker whose job is suspended, the execution tokens of
        the words it runs inside: the word it stopped in, then its
        callers'."""

        from simulator.stacks import Continuation

        snapshot = self.runtime._stack_snapshot
        native = self.runtime._native_execution
        for core in range(1, self.total_cores):
            if self._native_workers[core] is not None and native is not None:
                yield core, list(native.core_call_chain(core))
                continue
            suspended = self._suspensions[core]
            if suspended is None:
                continue
            chain = []
            xt = getattr(suspended.cursor, "xt", None)
            if xt is not None:
                chain.append(xt)
            for entry in snapshot(suspended.context.returns):
                if isinstance(entry, Continuation):
                    chain.append(entry.xt)
            yield core, chain

    # -- the mailbox, as the BIOS words use it ---------------------------------

    def ipi_lines(self) -> int:
        """A bit for each core whose IPI line is raised."""

        any_pending = self.table.any_pending
        lines = 0
        for core in range(self.total_cores):
            cluster = self.cluster_for(core)
            if cluster is not None and not cluster.enabled:
                continue
            if any_pending(core):
                lines |= 1 << core
        return lines

    def acknowledge_all(self, core: int) -> None:
        """``core`` takes every signal pending for it."""

        table = self.table
        mask = table.pending_mask(core)
        while mask:
            low = mask & -mask
            table.acknowledge(core, low.bit_length() - 1)
            mask ^= low

    def take_signals(self, core: int) -> None:
        """A worker takes its pending signals as the BIOS's IPI handler does:
        a full core's job enters its slot, and every signal is
        acknowledged."""

        mask = self.table.pending_mask(core)
        if not mask:
            return
        if mask & self._full_mask:
            self._jobs[core] = self.mailbox.data(core)
        self.acknowledge_all(core)

    def wake_core(self, xt: int, core: int) -> None:
        """``WAKE-CORE``: the job enters the core's slot, then goes by IPI."""

        self._jobs[core] = xt
        self.runtime.ipi_send(xt, core)

    # -- turns ---------------------------------------------------------------

    def switch_to(self, core: int) -> None:
        """Make ``core`` the one whose turn runs: the requester of its
        accesses, the core COREID names, and the owner of the tile engine,
        the TACC and FPCSR that its words reach."""

        if core != self.active:
            self._swap_engines(self.active, core)
        self.active = core
        self._platform_table.requester = core
        self.runtime.memory._active_cluster = self.cluster_for(core)
        native = self.runtime._native_execution
        if native is not None:
            native.program.set_core(core)
        self.sync_active_mpu()

    def _swap_engines(self, old: int, new: int) -> None:
        """Each full core has its own tile engine, TACC and FPCSR; each
        microcore cluster shares one tile engine across its 4 microcores
        while every core keeps its own FPCSR."""

        tile = self.runtime.tile
        if isinstance(tile, HostedTileService):
            state = (tile._mode, tile._control, tile._source1, tile._tacc)
            if old < self.full_cores:
                self._tile_states[old] = state
            else:
                self._cluster_tile_states[(old - self.full_cores) // MICROCORES_PER_CLUSTER] = state
            if new < self.full_cores:
                next_state = self._tile_states[new]
            else:
                next_state = self._cluster_tile_states[(new - self.full_cores) // MICROCORES_PER_CLUSTER]
            (tile._mode, tile._control, tile._source1, tile._tacc) = next_state
            tile._core_id = new
        scalar = self._scalar_float
        self._fpcsrs[old] = scalar._fpcsr
        scalar._fpcsr = self._fpcsrs[new]

    def apply_wakes(self) -> None:
        runtime = self.runtime
        lines, terminal = self._wake_sources()
        self.scheduler.apply_wakes(lines, terminal, runtime.rtc.uptime_ms)

    def _wake_sources(self) -> tuple[int, bool]:
        """The IPI lines and terminal input that may wake a core. Core 0
        wakes only while it has a host dispatch to continue."""

        lines = self.ipi_lines()
        terminal = self.runtime.uart_input_available
        if self.scheduler.state(0) == self._idle:
            lines &= ~1
            terminal = False
        return lines, terminal

    def wake_due(self) -> bool:
        """Whether a host call would run anything: an awake core, or a
        sleeping one whose wake rule holds."""

        scheduler = self.scheduler
        if scheduler.any_awake():
            return True
        lines, terminal = self._wake_sources()
        return scheduler.wake_mask(lines, terminal, self.runtime.rtc.uptime_ms) != 0

    def earliest_deadline(self) -> int | None:
        return self.scheduler.earliest_deadline

    def _start_turn(self) -> None:
        timer = self.runtime.timer
        if self._round_start_counter is None:
            self._round_start_counter = timer.counter
        else:
            timer.set_counter(self._round_start_counter)
        self.runtime._turn_end_requested = False

    def _finish_round(self) -> None:
        length = self.scheduler.finish_round()
        start = self._round_start_counter
        self._round_start_counter = None
        if start is not None:
            self.runtime.timer.set_counter(start + length)
        # The chiplets step at the end of each round (plan section 4.7), and
        # the input the host gave during the round arrives.
        ports = self.runtime.chiplet_ports
        if ports is not None:
            ports.step()
        self.runtime._admit_staged_uart_input()

    @property
    def round_open(self) -> bool:
        """Whether a round is under way: a turn runs or the round has
        served one and not yet ended."""

        scheduler = self.scheduler
        return scheduler.current >= 0 or scheduler.round_started

    def _rest_chiplets(self) -> None:
        """While every core sleeps, step the chiplets until they rest or
        ring a core, at most REST_STEP_LIMIT times, as the emulator steps
        them while its cores sleep. Stepping moves no clock, so a deadline
        is no reason to stop."""

        ports = self.runtime.chiplet_ports
        if ports is None:
            return
        raised = self.ipi_lines()
        for _ in range(REST_STEP_LIMIT):
            more = ports.step()
            if self.ipi_lines() & ~raised or not more:
                return

    def start_host(self, stint, meter, quantum_steps: int | None):
        """Begin core 0's host dispatch and run the machine with it.

        ``stint(budget)`` runs core 0's dispatch for at most ``budget`` steps
        and returns its suspension, or None once it completes. Returns what
        the last stint returned.
        """

        self._host_quantum = quantum_steps
        self.scheduler.wake(0)
        return self.run_host(stint, meter)

    def run_host(self, stint, meter):
        """Run turns until core 0's stint reaches a host boundary.

        Returns at the end of the round in which core 0's turn ended, or in
        its turn when the host's quantum ends first, with what the stint
        returned; or NOT_RUN after one round in which core 0 slept.
        """

        scheduler = self.scheduler
        turn_end = self._turn_end
        self.apply_wakes()
        outcome = NOT_RUN
        while True:
            core = scheduler.current
            if core < 0:
                if scheduler.next_core > 0 and self._try_parallel_workers():
                    continue
                core = scheduler.begin_next_turn()
                if core >= 0:
                    self._start_turn()
            if core < 0:
                if scheduler.round_started:
                    self._finish_round()
                if outcome is not NOT_RUN or not scheduler.awake(0):
                    if not scheduler.any_awake():
                        self._rest_chiplets()
                    return outcome
                # Core 0's turn has not come in this call: the next round
                # begins with it.
                continue
            if core > 0:
                self._worker_turn(core)
                self.apply_wakes()
                continue
            if outcome is not NOT_RUN:
                raise AssertionError("core 0 took two turns in one host call")
            budget = scheduler.turn_left
            quantum = self._host_quantum
            if quantum is not None and quantum < budget:
                budget = quantum
            self.switch_to(0)
            self._begin_core0_stint(meter)
            try:
                suspended = stint(budget)
            except BaseException:
                self._end_core0_stint(meter)
                if scheduler.current == 0:
                    scheduler.end_turn(turn_end.DONE)
                self._host_quantum = None
                raise
            self._end_core0_stint(meter)
            self.others_ran = False
            if suspended is None:
                scheduler.end_turn(turn_end.DONE)
                self._host_quantum = None
                outcome = None
            elif suspended.cursor.host_yield:
                spin = self.runtime._turn_end_requested
                if not spin and scheduler.turn_left:
                    # The host's quantum ended inside the turn.
                    return suspended
                scheduler.end_turn(turn_end.SPIN if spin else turn_end.QUANTUM)
                outcome = suspended
            else:
                scheduler.end_turn(
                    turn_end.SLEEP, self.runtime._idle_deadline_ms
                )
                outcome = suspended
            self.apply_wakes()

    def run_word(self, word, context, meter) -> None:
        """Run to its end a word that the host's evaluator executes on core 0.

        The evaluator is core 0's outer interpreter: the words it executes
        run in core 0's turns, and a turn stays open from one word to the
        next, so the other cores take their turns as they would beside the
        BIOS's interpreter. The evaluator cannot suspend to its host, so the
        word's dispatch stays here: a turn that ends at its quantum or at a
        busy spinlock continues in the next round, and core 0 sleeps in IDL
        while another core runs and its own wake rule does not hold. Nothing
        delivers input or moves the clock while the host evaluates, so once
        no other core is awake an IDLE-UNTIL ends early, as it may, and an
        IDL without a deadline fails, since nothing could end it.
        """

        runtime = self.runtime
        scheduler = self.scheduler
        turn_end = self._turn_end
        if scheduler.current == 0:
            # The open turn takes what core 0 ran since the last word.
            self._account_open_turn(meter)
        if scheduler.state(0) == self._idle:
            scheduler.wake(0)
        suspended = None
        after_sleep = False
        try:
            while True:
                core = scheduler.current
                if core == 0 and not scheduler.turn_left:
                    scheduler.end_turn(turn_end.QUANTUM)
                    core = -1
                if core < 0:
                    if (
                        scheduler.next_core == 0
                        and suspended is not None
                        and not after_sleep
                    ):
                        prior_c0, suspended = suspended, None
                        res = self._try_parallel_round(core0_suspended=prior_c0)
                        if res is not None:
                            tag, new_susp, new_after = res
                            if tag == "CORE0_DONE":
                                return
                            suspended = new_susp
                            after_sleep = new_after
                            continue
                        suspended = prior_c0
                    elif scheduler.next_core > 0 and self._try_parallel_workers():
                        continue
                    core = scheduler.begin_next_turn()
                    if core >= 0:
                        self._start_turn()
                if core < 0:
                    if scheduler.round_started:
                        self._finish_round()
                    self.apply_wakes()
                    if not scheduler.any_awake():
                        self._rest_chiplets()
                        self.apply_wakes()
                    if not scheduler.any_awake():
                        if scheduler.deadline(0) is None:
                            raise ExecutionError(
                                "IDL in source evaluation has no other core "
                                "awake to end it; use run_until_blocked on a "
                                "compiled word"
                            )
                        scheduler.wake(0)
                    continue
                if core > 0:
                    self._worker_turn(core)
                    self.apply_wakes()
                    continue
                budget = scheduler.turn_left
                self.switch_to(0)
                self._begin_core0_stint(meter)
                try:
                    if suspended is None:
                        outcome = runtime._execute_guarded(
                            word,
                            context,
                            meter,
                            allow_idle=True,
                            quantum_steps=budget,
                            publish=False,
                        )
                    else:
                        if after_sleep:
                            runtime._end_sleep()
                            after_sleep = False
                        prior, suspended = suspended, None
                        outcome = runtime._resume_scheduled(prior, budget)
                finally:
                    self._end_core0_stint(meter)
                if outcome is None:
                    # The turn stays open for the evaluator's next word.
                    self._open_mark = meter.steps
                    return
                suspended = outcome
                if outcome.cursor.host_yield:
                    scheduler.end_turn(
                        turn_end.SPIN if runtime._turn_end_requested
                        else turn_end.QUANTUM
                    )
                else:
                    scheduler.end_turn(turn_end.SLEEP, runtime._idle_deadline_ms)
                    after_sleep = True
                self.apply_wakes()
        except BaseException:
            if scheduler.current == 0:
                self._open_mark = meter.steps
            if suspended is not None:
                # Core 0's word will not resume: unwind it and free its
                # context, as cancelling the host's suspension does.
                runtime._abandon_scheduled(suspended)
            raise

    def _begin_core0_stint(self, meter) -> None:
        self.turn_meter = meter
        self._turn_mark = meter.steps
        self.turn_deadline = meter.steps + self.scheduler.turn_left

    def _end_core0_stint(self, meter) -> None:
        """Charge core 0's running turn with its steps since it last took
        them."""

        if self.scheduler.current == 0:
            self.scheduler.account(meter.steps - self._turn_mark)
        self._turn_mark = meter.steps
        self.turn_meter = None

    def preempt_inline(self, meter) -> None:
        """Core 0's turn ends inside a dispatch that cannot detach to its
        host, such as a word a guest EVALUATE or the token replayer runs:
        its quantum is used, or it sleeps in IDLE-UNTIL there. The other
        cores take the rest of the round's turns in place, with the
        dispatch stacks of core 0's dispatch put aside, and core 0 goes on
        in the next round's first turn."""

        runtime = self.runtime
        scheduler = self.scheduler
        turn_end = self._turn_end
        scheduler.account(meter.steps - self._turn_mark)
        self._turn_mark = meter.steps
        scheduler.end_turn(
            turn_end.SPIN if runtime._turn_end_requested else turn_end.QUANTUM
        )
        held = (runtime._active_dispatches, runtime._active_input_states)
        runtime._active_dispatches, runtime._active_input_states = [], []
        self.turn_meter = None
        try:
            self.apply_wakes()
            while True:
                if self._try_parallel_workers():
                    continue
                core = scheduler.begin_next_turn()
                if core < 0:
                    break
                self._start_turn()
                self._worker_turn(core)
                self.apply_wakes()
            if scheduler.round_started:
                self._finish_round()
            self.apply_wakes()
        finally:
            runtime._active_dispatches, runtime._active_input_states = held
            self.switch_to(0)
        if scheduler.begin_next_turn() != 0:
            raise AssertionError("core 0's next turn did not come first")
        self._start_turn()
        self.turn_meter = meter
        self.turn_deadline = meter.steps + scheduler.turn_left

    def _account_open_turn(self, meter) -> None:
        """Charge core 0's open turn with what it ran between words, such as
        a callback the evaluator ran itself."""

        mark = self._open_mark
        if mark is not None and meter.steps > mark:
            self.scheduler.account(meter.steps - mark)
        self._open_mark = None

    def end_evaluation(self, meter, *, completed: bool) -> None:
        """The host's evaluation has ended, and core 0's work with it.

        Core 0's turn ends and it goes idle. When the evaluation completed,
        the other cores take the rest of the round's turns; after a failure
        the round only ends, and they take their turns in the next one.
        """

        scheduler = self.scheduler
        if scheduler.current == 0:
            self._account_open_turn(meter)
            scheduler.end_turn(self._turn_end.DONE)
        elif scheduler.state(0) != self._idle:
            scheduler.rest(0)
        self._open_mark = None
        if completed and scheduler.round_started:
            while True:
                if self._try_parallel_workers():
                    continue
                core = scheduler.begin_next_turn()
                if core < 0:
                    break
                self._start_turn()
                self._worker_turn(core)
                self.apply_wakes()
        if scheduler.round_started and scheduler.current < 0:
            self._finish_round()
        self.switch_to(0)
        if completed and not scheduler.any_awake():
            self._rest_chiplets()

    def run_rounds(self, max_rounds: int | None = None) -> int:
        """Run rounds while core 0 runs no host dispatch, until no core is
        awake or ``max_rounds`` have run. Returns the rounds run."""

        runtime = self.runtime
        if runtime._suspended_execution is not None:
            raise ExecutionError(
                "core 0's dispatch is suspended; resume it to run the cores"
            )
        scheduler = self.scheduler
        if scheduler.state(0) != self._idle or scheduler.current >= 0:
            raise ExecutionError("core 0 is running a host dispatch")
        rounds = 0
        self.apply_wakes()
        while max_rounds is None or rounds < max_rounds:
            if not scheduler.any_awake():
                self._rest_chiplets()
                self.apply_wakes()
                if not scheduler.any_awake():
                    break
            while True:
                if self._try_parallel_workers():
                    continue
                core = scheduler.begin_next_turn()
                if core < 0:
                    break
                self._start_turn()
                self._worker_turn(core)
                self.apply_wakes()
            if scheduler.round_started:
                self._finish_round()
            rounds += 1
            self.apply_wakes()
        return rounds

    def _record_worker_peaks(self, core: int, context) -> None:
        if context is None:
            return
        if context.data.peak_depth > self._peak_ds[core]:
            self._peak_ds[core] = context.data.peak_depth
        if context.returns.peak_depth > self._peak_rs[core]:
            self._peak_rs[core] = context.returns.peak_depth

    def _record_native_worker_peaks(self, core: int, native) -> None:
        ds_peak, rs_peak = native.core_peaks(core)
        if ds_peak > self._peak_ds[core]:
            self._peak_ds[core] = ds_peak
        if rs_peak > self._peak_rs[core]:
            self._peak_rs[core] = rs_peak

    def peak_depths(self) -> dict[int, dict[str, int]]:
        result: dict[int, dict[str, int]] = {}
        usable_cells = (WORKER_DATA_BELOW_TOP - STACK_RESERVE) // 8
        native = self.runtime._native_execution
        for core in range(1, self.full_cores):
            if self._native_workers[core] is not None and native is not None:
                self._record_native_worker_peaks(core, native)
            suspended = self._suspensions[core]
            if suspended is not None:
                self._record_worker_peaks(core, suspended.context)
            result[core] = {
                "ds_peak_cells": self._peak_ds[core],
                "rs_peak_cells": self._peak_rs[core],
                "ds_capacity_cells": usable_cells,
                "rs_capacity_cells": usable_cells,
            }
        return result

    # -- the worker loop -----------------------------------------------------

    def _context(self, core: int):
        """Fresh stacks for a job, where bios.asm puts a worker's."""

        from simulator.runtime import ExecutionContext

        memory = self.runtime.memory
        top = self._zone_tops[core]
        zone_base = top - STACK_ZONE_BYTES
        data_top = top - WORKER_DATA_BELOW_TOP
        return ExecutionContext(
            data=DataStack(
                memory=memory,
                floor=zone_base + STACK_RESERVE,
                empty_pointer=data_top,
                backing_floor=zone_base,
            ),
            returns=ReturnStack(
                memory=memory,
                floor=data_top + STACK_RESERVE,
                empty_pointer=top,
                backing_floor=data_top,
            ),
        )

    def _micro_context(self, core: int):
        """Fresh 4 KiB stacks for a microcore kernel, matching bios.asm."""

        from simulator.runtime import ExecutionContext

        memory = self.runtime.memory
        top = self._zone_tops[core]
        data_top = top - MICRO_DATA_BELOW_TOP
        zone_base = top - MICRO_STACK_ZONE_BYTES
        return ExecutionContext(
            data=DataStack(
                memory=memory,
                floor=zone_base,
                empty_pointer=data_top,
                backing_floor=zone_base,
            ),
            returns=ReturnStack(
                memory=memory,
                floor=data_top,
                empty_pointer=top,
                backing_floor=data_top,
            ),
        )

    # -- Stage 8b speculative parallel rounds --------------------------------

    def _try_parallel_workers(self) -> bool:
        """Run a speculative parallel batch over >= 2 remaining awake workers."""

        return self._try_parallel_round(core0_suspended=None) is not None

    def _account_spec_steps(self, core: int, meter, steps: int, native) -> None:
        if steps:
            meter.steps += steps
            self.runtime.diagnostics.account_work_many(steps)
            self.runtime.timer.advance_by(steps)
            native.entries += 1
            native.semantic_steps += steps
            if core > 0:
                native.native_worker_turns += 1
        self.scheduler.account(steps)
        if core > 0:
            self.other_steps += steps

    def _try_parallel_round(self, *, core0_suspended):
        """Run >= 2 consecutive eligible awake cores speculatively in parallel,
        then commit them in ascending core order under the section 4.8 rule.

        Returns ``None`` when parallel execution does not apply (fewer than two
        eligible cores, sparse memory, or ``parallel_lanes == 0``), otherwise
        ``("DONE", None, False)``, ``("CORE0_DONE", None, False)``, or
        ``("UPDATED", suspended, after_sleep)``.
        """

        lanes = self._parallel_lanes
        if lanes <= 0:
            return None
        runtime = self.runtime
        native = runtime._native_execution
        if native is None or not native.is_dense:
            return None
        scheduler = self.scheduler
        if scheduler.current >= 0:
            return None
        if native.generation != runtime.dictionary.execution_generation:
            native.invalidate()

        next_c = scheduler.next_core
        awake = [c for c in range(next_c, self.total_cores) if scheduler.awake(c)]
        if len(awake) < 2:
            return None

        from simulator.runtime import ColonDefinition, _DispatchCursor, _StepMeter

        quantum = scheduler.quantum
        memory = runtime.memory
        platform_mmio = (
            native.platform is not None and memory.mmio is native.platform
        )
        prepared: list[_SpecItem] = []
        task_specs: list[tuple] = []
        core0_adopted = False

        for c in awake:
            fpcsr_c = (
                self._scalar_float._fpcsr if c == self.active else self._fpcsrs[c]
            )
            cluster = self.cluster_for(c)
            if cluster is not None:
                if not cluster.enabled:
                    break
                mpu_active = bool(cluster.cl_priv_level)
                mpu_base = cluster.cl_mpu_base
                mpu_limit = cluster.cl_mpu_limit
            else:
                mpu_active = False
                mpu_base = 0
                mpu_limit = 0
            hbw_base = memory._hbw_base
            hbw_limit = memory._hbw_limit

            if c == 0:
                if core0_suspended is None or core0_suspended.meter.budget is not None:
                    break
                saved_fpcsr = self._scalar_float._fpcsr
                if not native.adopt_core(0, core0_suspended):
                    break
                core0_adopted = True
                prepared.append(
                    _SpecItem(
                        core=0,
                        fresh=False,
                        context=core0_suspended.context,
                        meter=core0_suspended.meter,
                        root_id=core0_suspended.root_id,
                        suspended=core0_suspended,
                    )
                )
                task_specs.append((
                    0, quantum, False, 0, (0, 0, 0), (0, 0, 0, 0),
                    core0_suspended.root_id, False, 0, saved_fpcsr,
                    runtime.task_id, False, 0, 0, hbw_base, hbw_limit,
                    platform_mmio,
                ))
                continue

            worker = self._native_workers[c]
            prior = self._suspensions[c]
            if worker is None and prior is not None:
                # Save/sync active core FPCSR without switching engines.
                saved_fp = self._scalar_float._fpcsr
                self._scalar_float._fpcsr = fpcsr_c
                adopted = native.adopt_core(c, prior)
                self._scalar_float._fpcsr = saved_fp
                if adopted:
                    prior.context._release_suspension(prior.handle.sequence)
                    worker = _NativeWorker(
                        context=prior.context,
                        meter=prior.meter,
                        root_id=prior.root_id,
                        return_snapshot=prior.return_snapshot,
                        capture_checkpoint=prior.capture_checkpoint,
                        had_pointer_capture=prior.had_pointer_capture,
                    )
                    self._suspensions[c] = None
                    self._native_workers[c] = worker
                    prior = None
                else:
                    break

            if worker is not None:
                prepared.append(
                    _SpecItem(
                        core=c,
                        fresh=False,
                        context=worker.context,
                        meter=worker.meter,
                        root_id=worker.root_id,
                    )
                )
                task_specs.append((
                    c, quantum, False, 0, (0, 0, 0), (0, 0, 0, 0),
                    worker.root_id, False, 0, fpcsr_c, 0,
                    mpu_active, mpu_base, mpu_limit, hbw_base, hbw_limit,
                    platform_mmio,
                ))
                continue

            # Fresh worker launch: determine effective XT without mutating
            # mailbox or guest memory until commit.
            mask = self.table.pending_mask(c)
            effective_xt = (
                self.mailbox.data(c) if (mask & self._full_mask) else self._jobs[c]
            )
            if effective_xt == 0:
                break
            is_micro = c >= self.full_cores
            if is_micro and not runtime.is_kernel_xt(effective_xt):
                break
            try:
                word = runtime._resolve_dispatch_word(effective_xt)
            except KeyError:
                break
            if not isinstance(word.implementation, ColonDefinition):
                break
            if not is_micro and word.implementation.is_kernel:
                break
            ctx = self._micro_context(c) if is_micro else self._context(c)
            meter = _StepMeter(None, runtime._account_semantic_step)
            if not native.can_start_core(word, ctx, meter):
                break
            root_id = runtime._allocate_dispatch_root_id()
            prepared.append(
                _SpecItem(
                    core=c,
                    fresh=True,
                    context=ctx,
                    meter=meter,
                    root_id=root_id,
                )
            )
            data = ctx.data
            returns = ctx.returns
            task_specs.append((
                c, quantum, True, word.xt,
                (data._floor, data._empty_pointer, data._pointer),
                (returns._floor, returns._empty_pointer, returns._pointer,
                 returns._continuation_cookie),
                root_id, is_micro, self._micro_args[c] if is_micro else 0,
                fpcsr_c, 0, mpu_active, mpu_base, mpu_limit, hbw_base,
                hbw_limit, platform_mmio,
            ))

        if len(prepared) < 2:
            if core0_adopted:
                native.release_core(0)
            return None

        native.speculate_round(task_specs, lanes)

        turn_end = self._turn_end
        out_core0 = core0_suspended
        out_after_sleep = False
        for idx, item in enumerate(prepared):
            c = item.core
            actual = scheduler.begin_next_turn()
            if actual != c:
                raise AssertionError(
                    f"parallel commit expected core {c}, scheduler chose {actual}"
                )
            self._start_turn()
            if c > 0:
                self.others_ran = True
                self.take_signals(c)

            committed, stop, steps, fpcsr = native.commit_speculated_lane(idx)

            if c == 0:
                susp = item.suspended
                assert susp is not None
                if committed and stop == self._turn_done:
                    self._account_spec_steps(0, item.meter, steps, native)
                    self._scalar_float._fpcsr = fpcsr
                    native.finish_core(0, item.context)
                    susp.context._release_suspension(susp.handle.sequence)
                    self._open_mark = item.meter.steps
                    return ("CORE0_DONE", None, False)
                if committed and stop == self._turn_quantum:
                    self._account_spec_steps(0, item.meter, steps, native)
                    self._scalar_float._fpcsr = fpcsr
                    xt, ip = native.evict_core(0, item.context)
                    susp.cursor = _DispatchCursor(xt, ip, host_yield=True)
                    susp.had_pointer_capture = (
                        susp.had_pointer_capture
                        or item.context.returns.has_pointer_captures_after(
                            susp.capture_checkpoint
                        )
                    )
                    scheduler.end_turn(turn_end.QUANTUM)
                    out_core0 = susp
                    continue
                if committed and stop == self._turn_spec_boundary:
                    self._account_spec_steps(0, item.meter, steps, native)
                    self._scalar_float._fpcsr = fpcsr
                    self.switch_to(0)
                    rem = scheduler.turn_left
                    self._begin_core0_stint(item.meter)
                    try:
                        stop2, _ = native.run_core_turn(
                            0, item.meter, rem, allow_idle=True
                        )
                    finally:
                        self._end_core0_stint(item.meter)
                    if stop2 == self._turn_done:
                        native.finish_core(0, item.context)
                        susp.context._release_suspension(susp.handle.sequence)
                        self._open_mark = item.meter.steps
                        return ("CORE0_DONE", None, False)
                    xt, ip = native.evict_core(0, item.context)
                    susp.cursor = _DispatchCursor(
                        xt, ip, host_yield=(stop2 != self._turn_idle)
                    )
                    susp.had_pointer_capture = (
                        susp.had_pointer_capture
                        or item.context.returns.has_pointer_captures_after(
                            susp.capture_checkpoint
                        )
                    )
                    if stop2 in (
                        self._turn_quantum,
                        self._turn_spin,
                        self._turn_idle,
                    ):
                        if stop2 == self._turn_quantum:
                            scheduler.end_turn(turn_end.QUANTUM)
                        elif stop2 == self._turn_spin:
                            scheduler.end_turn(turn_end.SPIN)
                        else:
                            scheduler.end_turn(turn_end.SLEEP, None)
                            out_after_sleep = True
                        out_core0 = susp
                    else:
                        rem2 = scheduler.turn_left
                        self._begin_core0_stint(item.meter)
                        try:
                            outcome = runtime._resume_scheduled(susp, rem2)
                        finally:
                            self._end_core0_stint(item.meter)
                        if outcome is None:
                            self._open_mark = item.meter.steps
                            return ("CORE0_DONE", None, False)
                        out_core0 = outcome
                        if outcome.cursor.host_yield:
                            scheduler.end_turn(
                                turn_end.SPIN
                                if runtime._turn_end_requested
                                else turn_end.QUANTUM
                            )
                        else:
                            scheduler.end_turn(
                                turn_end.SLEEP, runtime._idle_deadline_ms
                            )
                            out_after_sleep = True
                    self.apply_wakes()
                    native.mark_spec_opaque()
                    return ("UPDATED", out_core0, out_after_sleep)
                # Core 0 fallback (not committed)
                native.release_core(0)
                self.switch_to(0)
                rem = scheduler.turn_left
                self._begin_core0_stint(item.meter)
                try:
                    outcome = runtime._resume_scheduled(susp, rem)
                finally:
                    self._end_core0_stint(item.meter)
                if outcome is None:
                    self._open_mark = item.meter.steps
                    return ("CORE0_DONE", None, False)
                out_core0 = outcome
                if outcome.cursor.host_yield:
                    scheduler.end_turn(
                        turn_end.SPIN
                        if runtime._turn_end_requested
                        else turn_end.QUANTUM
                    )
                else:
                    scheduler.end_turn(turn_end.SLEEP, runtime._idle_deadline_ms)
                    out_after_sleep = True
                self.apply_wakes()
                native.mark_spec_opaque()
                return ("UPDATED", out_core0, out_after_sleep)

            # Worker core (c > 0)
            if committed and stop == self._turn_done:
                self._account_spec_steps(c, item.meter, steps, native)
                if c == self.active:
                    self._scalar_float._fpcsr = fpcsr
                else:
                    self._fpcsrs[c] = fpcsr
                self._native_workers[c] = None
                native.finish_core(c, item.context)
                self._record_worker_peaks(c, item.context)
                if c >= self.full_cores:
                    cluster = self.cluster_for(c)
                    if cluster is not None:
                        cluster.clear_barrier_pending_ack(c)
                    if item.context.data.depth() > 0:
                        self._micro_results[c] = u64(item.context.data.peek())
                    else:
                        self._micro_results[c] = 0
                self._jobs[c] = 0
                scheduler.end_turn(turn_end.DONE)
                continue

            if committed and stop == self._turn_quantum:
                self._account_spec_steps(c, item.meter, steps, native)
                if c == self.active:
                    self._scalar_float._fpcsr = fpcsr
                else:
                    self._fpcsrs[c] = fpcsr
                if item.fresh:
                    self._native_workers[c] = _NativeWorker(
                        context=item.context,
                        meter=item.meter,
                        root_id=item.root_id,
                        return_snapshot=(),
                        capture_checkpoint=0,
                        had_pointer_capture=False,
                    )
                self._record_native_worker_peaks(c, native)
                scheduler.end_turn(turn_end.QUANTUM)
                continue

            if committed and stop == self._turn_spec_boundary:
                self._account_spec_steps(c, item.meter, steps, native)
                if item.fresh:
                    self._native_workers[c] = _NativeWorker(
                        context=item.context,
                        meter=item.meter,
                        root_id=item.root_id,
                        return_snapshot=(),
                        capture_checkpoint=0,
                        had_pointer_capture=False,
                    )
                self._finish_worker_turn_remainder(c, fpcsr)
                self.apply_wakes()
                native.mark_spec_opaque()
                break

            # Conflict rollback (or empty fresh launch): run sequentially.
            self._worker_turn(c, signals_taken=True)
            self.apply_wakes()
            native.mark_spec_opaque()
            break

        if core0_suspended is not None:
            return ("UPDATED", out_core0, out_after_sleep)
        return ("DONE", None, False)

    def _finish_micro_turn_remainder(self, core: int, fpcsr: int) -> None:
        runtime = self.runtime
        scheduler = self.scheduler
        turn_end = self._turn_end
        cluster = self.cluster_for(core)
        assert cluster is not None
        worker = self._native_workers[core]
        assert worker is not None
        native = runtime._native_execution
        assert native is not None
        self.switch_to(core)
        self._scalar_float._fpcsr = fpcsr
        meter = worker.meter
        before = meter.steps
        active_context = worker.context
        suspended = None
        ended = False
        fault_code: int | None = None
        try:
            budget = scheduler.turn_left
            stop, _steps = native.run_core_turn(
                core, meter, budget, allow_idle=True
            )
            if stop == self._turn_done:
                self._native_workers[core] = None
                native.finish_core(core, active_context)
                suspended = None
            elif stop in (self._turn_quantum, self._turn_spin, self._turn_idle):
                self._record_native_worker_peaks(core, native)
                taken = meter.steps - before
                scheduler.account(taken)
                self.other_steps += taken
                if stop == self._turn_quantum:
                    scheduler.end_turn(turn_end.QUANTUM)
                elif stop == self._turn_spin:
                    scheduler.end_turn(turn_end.SPIN)
                else:
                    scheduler.end_turn(turn_end.SLEEP, None)
                ended = True
            else:
                evicted = self._evict_native_worker(core)
                remaining = budget - (meter.steps - before)
                if remaining > 0:
                    suspended = runtime._resume_scheduled(evicted, remaining)
                else:
                    suspended = evicted
        except PrivilegeFault:
            fault_code = -22
            suspended = None
        except DivideByZeroFault:
            fault_code = -10
            suspended = None
        except AlignmentFault:
            fault_code = -23
            suspended = None
        except GuestMemoryError:
            fault_code = -9
            suspended = None
        except (
            StackFault,
            StackOverflow,
            StackUnderflow,
            IllegalInstructionFault,
            ForthAbort,
            ExecutionError,
        ):
            fault_code = -21
            suspended = None
        finally:
            self._record_worker_peaks(core, active_context)
            if not ended:
                taken = meter.steps - before
                scheduler.account(taken)
                self.other_steps += taken
                if fault_code is not None:
                    cluster.set_priv_level(0)
                    cluster.clear_barrier_pending_ack(core)
                    if cluster.crc_owner == core:
                        cluster.crc_owner = None
                    if cluster.sha_owner == core:
                        cluster.sha_owner = None
                    self._micro_results[core] = u64(fault_code)
                    self._jobs[core] = 0
                    scheduler.end_turn(turn_end.DONE)
                elif suspended is None:
                    cluster.clear_barrier_pending_ack(core)
                    if active_context.data.depth() > 0:
                        self._micro_results[core] = u64(active_context.data.peek())
                    else:
                        self._micro_results[core] = 0
                    self._jobs[core] = 0
                    scheduler.end_turn(turn_end.DONE)
                else:
                    self._suspensions[core] = suspended
                    if suspended.cursor.host_yield:
                        scheduler.end_turn(
                            turn_end.SPIN
                            if runtime._turn_end_requested
                            else turn_end.QUANTUM
                        )
                    else:
                        scheduler.end_turn(
                            turn_end.SLEEP, runtime._idle_deadline_ms
                        )
            runtime._turn_end_requested = False
            self.switch_to(0)

    def _finish_worker_turn_remainder(self, core: int, fpcsr: int) -> None:
        if core >= self.full_cores:
            self._finish_micro_turn_remainder(core, fpcsr)
            return
        runtime = self.runtime
        scheduler = self.scheduler
        turn_end = self._turn_end
        worker = self._native_workers[core]
        assert worker is not None
        native = runtime._native_execution
        assert native is not None
        self.switch_to(core)
        self._scalar_float._fpcsr = fpcsr
        meter = worker.meter
        before = meter.steps
        active_context = worker.context
        suspended = None
        ended = False
        try:
            budget = scheduler.turn_left
            stop, _steps = native.run_core_turn(
                core, meter, budget, allow_idle=True
            )
            if stop == self._turn_done:
                self._native_workers[core] = None
                native.finish_core(core, active_context)
                suspended = None
            elif stop in (self._turn_quantum, self._turn_spin, self._turn_idle):
                self._record_native_worker_peaks(core, native)
                taken = meter.steps - before
                scheduler.account(taken)
                self.other_steps += taken
                if stop == self._turn_quantum:
                    scheduler.end_turn(turn_end.QUANTUM)
                elif stop == self._turn_spin:
                    scheduler.end_turn(turn_end.SPIN)
                else:
                    scheduler.end_turn(turn_end.SLEEP, None)
                ended = True
            else:
                evicted = self._evict_native_worker(core)
                remaining = budget - (meter.steps - before)
                if remaining > 0:
                    suspended = runtime._resume_scheduled(evicted, remaining)
                else:
                    suspended = evicted
        except ForthAbort:
            suspended = None
        finally:
            self._record_worker_peaks(core, active_context)
            if not ended:
                taken = meter.steps - before
                scheduler.account(taken)
                self.other_steps += taken
                if suspended is None:
                    self._jobs[core] = 0
                    scheduler.end_turn(turn_end.DONE)
                else:
                    self._suspensions[core] = suspended
                    if suspended.cursor.host_yield:
                        scheduler.end_turn(
                            turn_end.SPIN
                            if runtime._turn_end_requested
                            else turn_end.QUANTUM
                        )
                    else:
                        scheduler.end_turn(
                            turn_end.SLEEP, runtime._idle_deadline_ms
                        )
            runtime._turn_end_requested = False
            self.switch_to(0)

    def _micro_worker_turn(self, core: int, *, signals_taken: bool = False) -> None:
        """Run one turn of a microcore kernel with fault-to-result-code recovery."""

        runtime = self.runtime
        scheduler = self.scheduler
        turn_end = self._turn_end
        cluster = self.cluster_for(core)
        if cluster is None or not cluster.enabled:
            self._jobs[core] = 0
            scheduler.end_turn(turn_end.DONE)
            return
        self.switch_to(core)
        self.others_ran = True
        suspended = None
        meter = None
        before = 0
        ended = False
        active_context = None
        fault_code: int | None = None
        try:
            if not signals_taken:
                self.take_signals(core)
            budget = scheduler.turn_left
            native = runtime._native_execution
            if (
                native is not None
                and native.generation != runtime.dictionary.execution_generation
            ):
                native.invalidate()
            worker = self._native_workers[core]
            prior = self._suspensions[core]
            if worker is None and prior is not None and native is not None:
                if native.adopt_core(core, prior):
                    prior.context._release_suspension(prior.handle.sequence)
                    worker = _NativeWorker(
                        context=prior.context,
                        meter=prior.meter,
                        root_id=prior.root_id,
                        return_snapshot=prior.return_snapshot,
                        capture_checkpoint=prior.capture_checkpoint,
                        had_pointer_capture=prior.had_pointer_capture,
                    )
                    self._suspensions[core] = None
                    self._native_workers[core] = worker
                    prior = None
            if worker is None and prior is None:
                xt = self._jobs[core]
                if xt == 0:
                    scheduler.end_turn(turn_end.DONE)
                    ended = True
                    return
                if not runtime.is_kernel_xt(xt):
                    self._micro_results[core] = u64(-21)
                    self._jobs[core] = 0
                    scheduler.end_turn(turn_end.DONE)
                    ended = True
                    return
                from simulator.runtime import _StepMeter

                meter = _StepMeter(None, runtime._account_semantic_step)
                word = runtime._resolve_dispatch_word(xt)
                active_context = self._micro_context(core)
                active_context.data.push(self._micro_args[core])
                if native is not None and native.can_start_core(word, active_context, meter):
                    root_id = runtime._allocate_dispatch_root_id()
                    if native.start_core(core, word, active_context, meter, root_id):
                        worker = _NativeWorker(
                            context=active_context,
                            meter=meter,
                            root_id=root_id,
                            return_snapshot=(),
                            capture_checkpoint=0,
                            had_pointer_capture=False,
                        )
                        self._native_workers[core] = worker
                if worker is None:
                    suspended = runtime._execute_guarded(
                        word,
                        active_context,
                        meter,
                        allow_idle=True,
                        quantum_steps=budget,
                        publish=False,
                    )
            elif worker is None:
                meter = prior.meter
                before = meter.steps
                active_context = prior.context
                self._suspensions[core] = None
                suspended = runtime._resume_scheduled(prior, budget)

            if worker is not None:
                assert native is not None
                meter = worker.meter
                before = meter.steps
                active_context = worker.context
                stop, _steps = native.run_core_turn(
                    core, meter, budget, allow_idle=True
                )
                if stop == self._turn_done:
                    self._native_workers[core] = None
                    native.finish_core(core, active_context)
                    suspended = None
                elif stop in (self._turn_quantum, self._turn_spin, self._turn_idle):
                    self._record_native_worker_peaks(core, native)
                    taken = meter.steps - before
                    scheduler.account(taken)
                    self.other_steps += taken
                    if stop == self._turn_quantum:
                        scheduler.end_turn(turn_end.QUANTUM)
                    elif stop == self._turn_spin:
                        scheduler.end_turn(turn_end.SPIN)
                    else:
                        scheduler.end_turn(turn_end.SLEEP, None)
                    ended = True
                else:
                    evicted = self._evict_native_worker(core)
                    remaining = budget - (meter.steps - before)
                    if remaining > 0:
                        suspended = runtime._resume_scheduled(evicted, remaining)
                    else:
                        suspended = evicted
        except PrivilegeFault:
            fault_code = -22
            suspended = None
        except DivideByZeroFault:
            fault_code = -10
            suspended = None
        except AlignmentFault:
            fault_code = -23
            suspended = None
        except GuestMemoryError:
            fault_code = -9
            suspended = None
        except (
            StackFault,
            StackOverflow,
            StackUnderflow,
            IllegalInstructionFault,
            ForthAbort,
            ExecutionError,
        ):
            fault_code = -21
            suspended = None
        finally:
            self._record_worker_peaks(core, active_context)
            if not ended:
                if meter is not None:
                    scheduler.account(meter.steps - before)
                    self.other_steps += meter.steps - before
                if fault_code is not None:
                    cluster.set_priv_level(0)
                    cluster.clear_barrier_pending_ack(core)
                    if cluster.crc_owner == core:
                        cluster.crc_owner = None
                    if cluster.sha_owner == core:
                        cluster.sha_owner = None
                    self._micro_results[core] = u64(fault_code)
                    self._jobs[core] = 0
                    scheduler.end_turn(turn_end.DONE)
                elif suspended is None:
                    cluster.clear_barrier_pending_ack(core)
                    if active_context is not None and active_context.data.depth() > 0:
                        self._micro_results[core] = u64(active_context.data.peek())
                    else:
                        self._micro_results[core] = 0
                    self._jobs[core] = 0
                    scheduler.end_turn(turn_end.DONE)
                else:
                    self._suspensions[core] = suspended
                    if suspended.cursor.host_yield:
                        scheduler.end_turn(
                            turn_end.SPIN
                            if runtime._turn_end_requested
                            else turn_end.QUANTUM
                        )
                    else:
                        scheduler.end_turn(
                            turn_end.SLEEP, runtime._idle_deadline_ms
                        )
            runtime._turn_end_requested = False
            self.switch_to(0)

    def _worker_turn(self, core: int, *, signals_taken: bool = False) -> None:
        if core >= self.full_cores:
            self._micro_worker_turn(core, signals_taken=signals_taken)
            return
        runtime = self.runtime
        scheduler = self.scheduler
        turn_end = self._turn_end
        self.switch_to(core)
        self.others_ran = True
        suspended = None
        meter = None
        before = 0
        ended = False
        active_context = None
        try:
            if not signals_taken:
                self.take_signals(core)
            budget = scheduler.turn_left
            native = runtime._native_execution
            if (
                native is not None
                and native.generation != runtime.dictionary.execution_generation
            ):
                native.invalidate()
            worker = self._native_workers[core]
            prior = self._suspensions[core]
            if worker is None and prior is not None and native is not None:
                if native.adopt_core(core, prior):
                    prior.context._release_suspension(prior.handle.sequence)
                    worker = _NativeWorker(
                        context=prior.context,
                        meter=prior.meter,
                        root_id=prior.root_id,
                        return_snapshot=prior.return_snapshot,
                        capture_checkpoint=prior.capture_checkpoint,
                        had_pointer_capture=prior.had_pointer_capture,
                    )
                    self._suspensions[core] = None
                    self._native_workers[core] = worker
                    prior = None
            if worker is None and prior is None:
                xt = self._jobs[core]
                if xt == 0:
                    scheduler.end_turn(turn_end.DONE)
                    ended = True
                    return
                from simulator.runtime import ColonDefinition, _StepMeter

                meter = _StepMeter(None, runtime._account_semantic_step)
                try:
                    word = runtime._resolve_dispatch_word(xt)
                except KeyError:
                    raise ExecutionError(
                        f"core {core}'s job 0x{xt:016x} is not a live "
                        "execution token"
                    ) from None
                active_context = self._context(core)
                if (
                    native is not None
                    and isinstance(word.implementation, ColonDefinition)
                    and not word.implementation.is_kernel
                    and native.can_start_core(word, active_context, meter)
                ):
                    root_id = runtime._allocate_dispatch_root_id()
                    if native.start_core(core, word, active_context, meter, root_id):
                        worker = _NativeWorker(
                            context=active_context,
                            meter=meter,
                            root_id=root_id,
                            return_snapshot=(),
                            capture_checkpoint=0,
                            had_pointer_capture=False,
                        )
                        self._native_workers[core] = worker
                if worker is None:
                    suspended = runtime._execute_guarded(
                        word,
                        active_context,
                        meter,
                        allow_idle=True,
                        quantum_steps=budget,
                        publish=False,
                    )
            elif worker is None:
                meter = prior.meter
                before = meter.steps
                active_context = prior.context
                self._suspensions[core] = None
                suspended = runtime._resume_scheduled(prior, budget)

            if worker is not None:
                assert native is not None
                meter = worker.meter
                before = meter.steps
                active_context = worker.context
                stop, _steps = native.run_core_turn(
                    core, meter, budget, allow_idle=True
                )
                if stop == self._turn_done:
                    self._native_workers[core] = None
                    native.finish_core(core, active_context)
                    suspended = None
                elif stop in (self._turn_quantum, self._turn_spin, self._turn_idle):
                    self._record_native_worker_peaks(core, native)
                    taken = meter.steps - before
                    scheduler.account(taken)
                    self.other_steps += taken
                    if stop == self._turn_quantum:
                        scheduler.end_turn(turn_end.QUANTUM)
                    elif stop == self._turn_spin:
                        scheduler.end_turn(turn_end.SPIN)
                    else:
                        scheduler.end_turn(turn_end.SLEEP, None)
                    ended = True
                else:
                    evicted = self._evict_native_worker(core)
                    remaining = budget - (meter.steps - before)
                    if remaining > 0:
                        suspended = runtime._resume_scheduled(evicted, remaining)
                    else:
                        suspended = evicted
        except ForthAbort:
            # ABORT, ABORT" or QUIT ended the job, or a fault did once
            # reported; the QUIT-XT! callback ran on the job's stacks.
            suspended = None
        finally:
            self._record_worker_peaks(core, active_context)
            if not ended:
                if meter is not None:
                    scheduler.account(meter.steps - before)
                    self.other_steps += meter.steps - before
                if suspended is None:
                    self._jobs[core] = 0
                    scheduler.end_turn(turn_end.DONE)
                else:
                    self._suspensions[core] = suspended
                    if suspended.cursor.host_yield:
                        scheduler.end_turn(
                            turn_end.SPIN
                            if runtime._turn_end_requested
                            else turn_end.QUANTUM
                        )
                    else:
                        scheduler.end_turn(
                            turn_end.SLEEP, runtime._idle_deadline_ms
                        )
            runtime._turn_end_requested = False
            self.switch_to(0)


__all__ = [
    "MAX_FULL_CORES",
    "NOT_RUN",
    "STACK_ZONE_BYTES",
    "TURN_QUANTUM_STEPS",
    "WORKER_DATA_BELOW_TOP",
    "HostedCores",
    "stack_zone_top",
]
