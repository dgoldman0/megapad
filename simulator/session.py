# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Semantic-simulator composition for shared terminal session ownership."""

from __future__ import annotations

import operator
import os
import sys
import threading
import time
from dataclasses import dataclass

from rich_terminal import DriverServiceResult, DriverStatus
from shared.screen_profile import ScreenChangeProfile
from shared.session import TerminalSession, RichTerminalSessionConfig
from shared.session_status import SessionRuntimeDescriptor, terminal_status
from shared_session import SharedSessionOwner
from simulator.rich_terminal_host import (
    SemanticBatchResult,
    SemanticBatchStop,
    SimulatorSessionBackend,
)
from simulator.memory import AddressClass
from simulator.runtime import (
    ConstantDefinition,
    CreatedDefinition,
    MegaForthRuntime,
)


# Semantic steps between host owner boundaries, by the executor that runs,
# when neither the caller nor the environment selects a quantum. Each boundary
# settles UART output, services the terminal driver, and admits queued input.
# Native boundaries last about a millisecond at 65,536 steps; at 8,192 their
# fixed host cost dominated Desktop typing latency. The Python reference runs
# roughly 0.6 to 0.8 million steps per second, so it keeps 8,192-step
# boundaries (10 to 14 ms) rather than holding the owner lock for 90 to
# 110 ms.
DEFAULT_SEMANTIC_QUANTUM_STEPS = {"native": 65_536, "python": 8_192}
SEMANTIC_QUANTUM_ENVIRONMENT = "MEGAFORTH_QUANTUM_STEPS"


def configured_semantic_quantum_steps(value: int | None) -> int | None:
    """Return the caller's quantum, else the environment's, else None."""

    if value is not None:
        return value
    configured = os.environ.get(SEMANTIC_QUANTUM_ENVIRONMENT)
    if configured is None:
        return None
    try:
        steps = int(configured)
    except ValueError:
        steps = 0
    if steps <= 0:
        raise ValueError(
            f"{SEMANTIC_QUANTUM_ENVIRONMENT} must be a positive integer"
        )
    return steps


@dataclass(frozen=True, slots=True)
class SimulatorSessionRun:
    """One host-visible completion, IDL, or semantic-quantum boundary."""

    semantic_steps: int
    external_events_applied: int
    stop_reason: SemanticBatchStop
    terminal_progress: bool


class SimulatorMachineSession(TerminalSession):
    """Bind one hosted Forth runtime to the normal terminal session authority.

    The semantic runtime has no instruction/cycle batch. One owner call runs a
    root entry to completion, IDL, or a configurable semantic host quantum.
    Driver service surrounds that boundary. Host yields resume without an
    interrupt; genuine IDL still waits for admitted UART input.
    """

    def __init__(
        self,
        runtime: MegaForthRuntime,
        entry: bytes | str | int,
        *,
        cols: int = 80,
        rows: int = 30,
        semantic_step_budget: int | None = None,
        semantic_quantum_steps: int | None = None,
        machine_quantum_instructions: int | None = None,
        rich_terminal: RichTerminalSessionConfig | None = None,
        screen_profile: ScreenChangeProfile | None = None,
    ) -> None:
        if not isinstance(runtime, MegaForthRuntime):
            raise TypeError("runtime must be a MegaForthRuntime")
        if screen_profile is not None and not isinstance(
            screen_profile, ScreenChangeProfile
        ):
            raise TypeError("screen_profile must be a ScreenChangeProfile or None")
        if isinstance(entry, bool) or not isinstance(entry, (bytes, str, int)):
            raise TypeError("entry must be a word name or execution token")
        if semantic_step_budget is not None:
            if isinstance(semantic_step_budget, bool):
                raise TypeError("semantic_step_budget must be an integer or None")
            try:
                semantic_step_budget = operator.index(semantic_step_budget)
            except TypeError as exc:
                raise TypeError(
                    "semantic_step_budget must be an integer or None"
                ) from exc
            if semantic_step_budget <= 0:
                raise ValueError("semantic_step_budget must be positive")
        semantic_quantum_steps = configured_semantic_quantum_steps(
            semantic_quantum_steps
        )
        if semantic_quantum_steps is None:
            semantic_quantum_steps = DEFAULT_SEMANTIC_QUANTUM_STEPS[
                runtime.execution_backend
            ]

        self.runtime = runtime
        self.entry = entry
        self.semantic_step_budget = semantic_step_budget
        self._semantic_quantum_steps = semantic_quantum_steps
        self._backend: SimulatorSessionBackend | None = None
        self._booted = False
        self._dispatch_started = False
        self._halted = False
        self._semantic_steps_total = 0
        self._screen_profile = screen_profile
        super().__init__(cols, rows, rich_terminal)

        backend = SimulatorSessionBackend(
            runtime,
            legacy_output_sink=self._receive_batch,
            terminal_cols=cols,
            terminal_rows=rows,
            semantic_quantum_steps=semantic_quantum_steps,
            machine_quantum_instructions=machine_quantum_instructions,
        )
        self._machine_quantum_instructions = backend.machine_quantum_instructions
        self._backend = backend
        try:
            if rich_terminal is None:
                self.resize(cols, rows)
            else:
                self._attach_rich_terminal()
        except BaseException:
            driver = self._rich_terminal_driver
            if driver is not None:
                driver.close()
                self._rich_terminal_driver = None
            backend.close()
            self._backend = None
            raise
        if screen_profile is not None:
            self.observe_presents(screen_profile.record_present)

    @property
    def backend(self) -> SimulatorSessionBackend:
        backend = self._backend
        if backend is None:
            raise RuntimeError("the simulator session is closed")
        return backend

    @property
    def semantic_quantum_steps(self) -> int:
        return self._semantic_quantum_steps

    @property
    def machine_quantum_instructions(self) -> int | None:
        return self._machine_quantum_instructions

    @property
    def booted(self) -> bool:
        return self._booted

    @property
    def halted(self) -> bool:
        return self._halted

    @property
    def idle(self) -> bool:
        backend = self.backend
        return bool(
            not self._halted
            and backend.waiting_for_interrupt
            and not backend.idle_wake_due
            and not self.rich_terminal_work_pending
        )

    @property
    def idle_wake_delay_s(self) -> float | None:
        """Seconds until a blocked IDLE-UNTIL deadline, or None."""
        return self.backend.idle_wake_delay_s

    @property
    def semantic_steps_total(self) -> int:
        return self._semantic_steps_total

    def _terminal_attachment_target(self) -> SimulatorSessionBackend:
        return self.backend

    def _terminal_host_state(self):
        return self.backend.rich_terminal_host

    def _inject_legacy_terminal_input(self, data: bytes) -> None:
        self.backend.inject_legacy_uart_input(data)

    def _set_legacy_terminal_geometry(self, cols: int, rows: int) -> None:
        self.backend.set_legacy_geometry(cols, rows)

    def boot(self, entry: bytes | str | int | None = None) -> None:
        """Arm the already-prepared semantic runtime for its root dispatch."""

        if self._closed:
            raise RuntimeError("the simulator session is closed")
        if self._booted:
            if entry is not None and entry != self.entry:
                raise RuntimeError("the simulator root entry is already armed")
            return
        if entry is not None:
            if isinstance(entry, bool) or not isinstance(entry, (bytes, str, int)):
                raise TypeError("entry must be a word name or execution token")
            self.entry = entry
        self._booted = True

    def run_boundary(self) -> SimulatorSessionRun:
        """Service driver/guest/driver across one semantic owner boundary."""

        if self._closed:
            raise RuntimeError("the simulator session is closed")
        if not self._booted:
            raise RuntimeError("boot the simulator session before running it")

        before = self.service_rich_terminal()
        cadence_before = self._last_cadence_service_progress

        if self._halted:
            semantic = SemanticBatchResult(0, SemanticBatchStop.COMPLETED, 0)
        else:
            backend = self.backend
            if backend.suspended:
                semantic = backend.run_semantic_batch()
            elif not self._dispatch_started:
                semantic = backend.run_semantic_batch(
                    entry=self.entry,
                    step_budget=self.semantic_step_budget,
                )
                if semantic.stop_reason in {
                    SemanticBatchStop.COMPLETED,
                    SemanticBatchStop.IDLE,
                    SemanticBatchStop.YIELDED,
                }:
                    self._dispatch_started = True
            else:
                raise RuntimeError(
                    "the semantic root dispatch is neither suspended nor halted"
                )

        self._semantic_steps_total += semantic.semantic_steps
        self._sample_screen_profile(semantic.semantic_steps)
        if semantic.stop_reason is SemanticBatchStop.COMPLETED:
            self._halted = True
        elif semantic.stop_reason is SemanticBatchStop.TERMINAL_FAILURE:
            reason = self._terminal_host_state().failure_reason
            self._latch_rich_terminal_failure(
                reason or "rich-terminal simulator host failed"
            )

        after = self.service_rich_terminal()
        cadence_after = self._last_cadence_service_progress
        terminal_progress = bool(
            semantic.external_events_applied
            or cadence_before
            or cadence_after
            or self._service_progress(before)
            or self._service_progress(after)
        )
        self._last_batch_rich_terminal_progress = bool(
            semantic.semantic_steps or terminal_progress
            # A machine-only scheduling turn can yield without semantic work.
            # Its runnable result should not trigger the idle/backpressure wait.
            or semantic.stop_reason is SemanticBatchStop.YIELDED
        )
        self._refresh_output_display_boundary()
        return SimulatorSessionRun(
            semantic_steps=semantic.semantic_steps,
            external_events_applied=semantic.external_events_applied,
            stop_reason=semantic.stop_reason,
            terminal_progress=terminal_progress,
        )

    @staticmethod
    def _service_progress(result: DriverServiceResult | None) -> bool:
        return result is not None and result.status is DriverStatus.PROGRESS

    def run_until_idle(
        self,
        *,
        wall_timeout_s: float = 10.0,
        max_boundaries: int = 100_000,
    ) -> SimulatorSessionRun:
        """Advance until the semantic root halts or waits without host work."""

        if wall_timeout_s <= 0:
            raise ValueError("wall_timeout_s must be positive")
        if max_boundaries <= 0:
            raise ValueError("max_boundaries must be positive")
        deadline = time.perf_counter() + wall_timeout_s
        last: SimulatorSessionRun | None = None
        for _ in range(max_boundaries):
            if time.perf_counter() >= deadline:
                raise TimeoutError("simulator session did not become idle")
            last = self.run_boundary()
            if self._halted or self.idle:
                return last
            if not self.last_batch_made_progress:
                return last
        raise RuntimeError("simulator session exceeded its boundary limit")

    def reset(self, *args, **kwargs):
        raise RuntimeError(
            "semantic reset requires rebuilding the prepared runtime and session"
        )

    def step(self) -> int:
        """Advance one semantic boundary and return semantic, not cycle, work."""

        return self.run_boundary().semantic_steps

    def _sample_screen_profile(self, steps: int) -> None:
        """Charge a batch's steps to where the guest stopped, and to each
        colon word that called it."""

        profile = self._screen_profile
        if profile is None or steps <= 0:
            return
        names = []
        for xt in self.runtime.suspended_call_chain():
            try:
                name = self.runtime.dictionary.resolve(xt).name
            except KeyError:
                name = b""
            names.append(name.decode("ascii", "replace") or f"xt:{xt:#x}")
        profile.sample_guest(names, steps)

    def close(self) -> None:
        if self._closed:
            return
        backend = self._backend
        try:
            self._close_terminal_frontend()
        finally:
            try:
                if backend is not None:
                    backend.close()
            finally:
                self._closed = True
                if self._screen_profile is not None:
                    self._screen_profile.close()


class SimulatorSharedMachine(SharedSessionOwner):
    """Expose one semantic session through the shared JSON-session authority.

    Presentation, display acknowledgement, input authorization, and terminal
    mutation are inherited unchanged. The runner and diagnostic surfaces stay
    explicit about semantic boundaries: they never manufacture instructions,
    cycles, cores, clocks, or devices for a runtime that has none.
    """

    def __init__(
        self,
        session: SimulatorMachineSession,
        *,
        idle_sleep_s: float = 0.002,
        host_profile: bool = False,
    ) -> None:
        if not isinstance(session, SimulatorMachineSession):
            raise TypeError("session must be a SimulatorMachineSession")
        if not isinstance(host_profile, bool):
            raise TypeError("host_profile must be a boolean")
        if host_profile:
            raise ValueError("host profiling is unavailable for semantic sessions")
        super().__init__(
            session,
            idle_sleep_s=idle_sleep_s,
            host_profile=False,
        )
        self.total_external_events = 0

    @property
    def semantic_session(self) -> SimulatorMachineSession:
        return self.session

    def start(self) -> None:
        """Boot the prepared root and start its semantic owner thread."""

        with self.lock:
            if self._thread is not None:
                return
            self.semantic_session.boot()
            self._reset_generation += 1
            self._thread = threading.Thread(
                target=self._run_loop,
                name="megapad-simulator-shared-machine",
                daemon=True,
            )
            self._thread.start()

    def _record_boundary_locked(self, result: SimulatorSessionRun) -> None:
        step_lower_bound = self.total_steps
        self.total_steps += result.semantic_steps
        self.total_batches += 1
        self.total_external_events += result.external_events_applied
        self.last_stop_reason = result.stop_reason.value
        # Only guest execution can change the phase cell.
        if result.semantic_steps:
            self._sample_phase_profile(
                step_lower_bound,
                self.total_steps,
                source="semantic_boundary",
                batch_index=self.total_batches,
            )

    def _terminal_failure_locked(self) -> str | None:
        failure = self.semantic_session.rich_terminal_failure
        if failure is not None:
            return failure
        if self.semantic_session.rich_terminal_lost:
            return "rich-terminal attachment lost"
        return None

    def _run_loop(self) -> None:
        # Guest boundaries still run one at a time under the owner lock.
        # Explicit OS handoffs follow Python's host thread-switch interval;
        # yielding after every tiny native batch can dominate useful work.
        next_handoff = time.monotonic() + sys.getswitchinterval()
        while True:
            should_wait = False
            guest_idle = False
            with self.condition:
                if self._stopping:
                    return
                if self.paused:
                    self.condition.wait(timeout=0.1)
                    continue

                failure = self._terminal_failure_locked()
                if failure is not None:
                    self.last_error = f"TerminalSessionError: {failure}"
                    self.paused = True
                    continue

                session = self.semantic_session
                try:
                    if (session.halted or session.idle) and not (
                        session.rich_terminal_work_pending
                    ):
                        should_wait = True
                        guest_idle = True
                    else:
                        result = session.run_boundary()
                        self._record_boundary_locked(result)
                        failure = self._terminal_failure_locked()
                        if failure is not None:
                            self.last_error = f"TerminalSessionError: {failure}"
                            self.paused = True
                        elif not session.last_batch_made_progress:
                            should_wait = True
                except Exception as exc:
                    self.last_error = f"{type(exc).__name__}: {exc}"
                    self.paused = True

            if should_wait:
                with self.condition:
                    timeout = self.idle_sleep_s
                    if guest_idle:
                        # Input notifies the condition; a guest blocked in
                        # IDLE-UNTIL resumes at its deadline.
                        timeout = self.idle_wait_cap_s
                        try:
                            timed_wake = self.semantic_session.idle_wake_delay_s
                        except Exception as exc:
                            self.last_error = f"{type(exc).__name__}: {exc}"
                            self.paused = True
                            continue
                        if timed_wake is not None:
                            timeout = min(timeout, timed_wake)
                    if timeout > 0:
                        self.condition.wait(timeout=timeout)
                next_handoff = time.monotonic() + sys.getswitchinterval()
            elif time.monotonic() >= next_handoff:
                time.sleep(0)
                next_handoff = time.monotonic() + sys.getswitchinterval()

    def status(self, *, detailed: bool = True) -> dict:
        """Return backend-neutral terminal state plus semantic accounting."""

        with self.lock:
            session = self.semantic_session
            rich_terminal_failure = session.rich_terminal_failure
            rich_terminal_pending = session.rich_terminal_work_pending
            operational = rich_terminal_failure is None
            halted = session.halted
            idle = session.idle and operational
            visible_cols, visible_rows = session.visible_geometry
            if session.rich_terminal_lost:
                state = "lost"
            elif rich_terminal_failure is not None:
                state = "terminal_failed"
            elif self.last_error:
                state = "error"
            elif self.paused:
                state = "paused"
            elif halted and not rich_terminal_pending:
                state = "halted"
            elif idle:
                state = "idle"
            elif self.last_stop_reason == SemanticBatchStop.HOST_BACKPRESSURE.value:
                state = "backpressured"
            else:
                state = "running"

            result = {
                "backend": "simulator",
                "runtime": SessionRuntimeDescriptor(
                    mode="simulator",
                    executor=session.runtime.execution_backend,
                    step_unit="semantic_step",
                    step_request_unit="semantic_boundary",
                    batch_unit="semantic_boundary",
                    timer_unit="semantic_step",
                    timing_model="semantic",
                    rtc_mode=session.runtime.rtc.clock_mode,
                    machine_code=False,
                    cpu_diagnostics=False,
                    network_diagnostics=False,
                    reset=False,
                    host_profiling=False,
                ).to_dict(),
                "semantic_execution": {
                    "backend": session.runtime.execution_backend,
                    "quantum_steps": session.semantic_quantum_steps,
                    **session.runtime.native_execution_stats,
                },
                "cores": session.runtime.core_status(
                    core0_steps=session.semantic_steps_total,
                ),
                "generation": self._reset_generation,
                "state": state,
                "paused": self.paused,
                "halted": halted,
                "idle": idle,
                "stop_reason": self.last_stop_reason,
                "step_unit": "semantic_step",
                "steps": self.total_steps,
                "batch_unit": "semantic_boundary",
                "batches": self.total_batches,
                "external_events_applied": self.total_external_events,
                "revision": session.revision,
                "raw_bytes": session.raw_output_end,
                "raw_start": session.raw_output_start,
                "raw_offset": session.raw_output_end,
                "raw_retained_bytes": len(session.raw_output),
                "output_batches": session.output_batches,
                "byte_callbacks": session.output_byte_callbacks,
                "terminal": [visible_cols, visible_rows],
                "uptime_s": time.time() - self.started_at,
                "error": self.last_error,
                "rich_terminal": terminal_status(
                    session,
                    pending=rich_terminal_pending,
                    failure=rich_terminal_failure,
                ),
            }
            if detailed:
                result["simulator"] = {
                    "booted": session.booted,
                    "suspended": session.backend.suspended,
                    "semantic_steps": session.semantic_steps_total,
                    "semantic_boundaries": self.total_batches,
                    "external_events_applied": self.total_external_events,
                    "stack_peaks": session.runtime.stack_peak_depths(),
                }
            return result

    def step(self, count: int = 1) -> dict:
        """Advance at most ``count`` semantic owner boundaries while paused."""

        count = int(count)
        if count <= 0 or count > 1_000_000:
            raise ValueError("step count must be between 1 and 1000000")
        with self.condition:
            if not self.paused:
                raise RuntimeError("machine must be paused before stepping")
            failure = self._terminal_failure_locked()
            if failure is not None:
                self.last_error = f"TerminalSessionError: {failure}"
                raise RuntimeError(
                    "rich terminal failure requires a machine reset: " + failure
                )

            boundaries = 0
            semantic_steps = 0
            external_events = 0
            stop_reason = self.last_stop_reason
            session = self.semantic_session
            for _ in range(count):
                if (session.halted or session.idle) and not (
                    session.rich_terminal_work_pending
                ):
                    stop_reason = (
                        SemanticBatchStop.COMPLETED.value
                        if session.halted
                        else SemanticBatchStop.IDLE.value
                    )
                    break
                try:
                    result = session.run_boundary()
                except Exception as exc:
                    self.last_error = f"{type(exc).__name__}: {exc}"
                    self.paused = True
                    raise
                self._record_boundary_locked(result)
                boundaries += 1
                semantic_steps += result.semantic_steps
                external_events += result.external_events_applied
                stop_reason = result.stop_reason.value
                failure = self._terminal_failure_locked()
                if failure is not None:
                    self.last_error = f"TerminalSessionError: {failure}"
                    self.paused = True
                    break
                if not session.last_batch_made_progress:
                    break

            self.last_stop_reason = stop_reason
            return {
                "boundaries": boundaries,
                "semantic_steps": semantic_steps,
                "external_events_applied": external_events,
                "stop_reason": stop_reason,
                "status": self.status(),
            }

    def reset(self, *, paused: bool | None = None) -> dict:
        """Reject reset until callers can supply a newly prepared runtime."""

        with self.condition:
            if paused is not None and not isinstance(paused, bool):
                raise TypeError("reset paused must be a boolean or null")
            message = (
                "semantic reset requires rebuilding the prepared runtime and session"
            )
            self.last_error = f"RuntimeError: {message}"
            self.paused = True
            self.condition.notify_all()
            raise RuntimeError(message)

    @staticmethod
    def _unsupported_diagnostic(name: str) -> RuntimeError:
        return RuntimeError(
            f"{name} is unavailable without emulator hardware state"
        )

    def network(self) -> dict:
        raise self._unsupported_diagnostic("network diagnostics")

    def forth(self, names: list[str]) -> dict:
        """Resolve newest hosted dictionary bindings without a CPU walk."""

        with self.lock:
            runtime = self.semantic_session.runtime
            found: dict[str, dict] = {}
            for requested in names:
                key = str(requested).upper()
                if key in found:
                    continue
                word = runtime.find(key)
                if word is None:
                    continue
                record = {
                    "name": word.name.decode("ascii", errors="replace"),
                    "header": word.header_address,
                    "code": word.xt,
                }
                if isinstance(word.implementation, CreatedDefinition):
                    record["data_address"] = word.body_address
                    record["value"] = runtime.memory.read64(word.body_address)
                elif isinstance(word.implementation, ConstantDefinition):
                    constant_value = int(word.implementation.value)
                    if any(
                        spec.base <= constant_value
                        and constant_value + 8 <= spec.limit
                        for spec in runtime.memory.regions
                    ):
                        record["data_address"] = constant_value
                        record["value"] = runtime.memory.read64(constant_value)
                found[key] = record
            return {"here": runtime.dictionary.here, "words": found}

    def peek(self, address: int, count: int = 1) -> dict:
        """Read ordinary semantic memory with the shared diagnostic shape."""

        address = int(address)
        count = int(count)
        if address < 0 or not (1 <= count <= 256):
            raise ValueError("peek requires a non-negative address and 1..256 cells")
        with self.lock:
            memory = self.semantic_session.runtime.memory
            return {
                "address": address,
                "cell_size": 8,
                "values": [
                    int(memory.read64(address + index * 8))
                    for index in range(count)
                ],
            }

    # The phase observer is the shared owner's.  Here it samples the packed
    # cell after each semantic boundary, so its bounds count semantic steps,
    # never instructions.  A boundary usually ends at its quantum, but a
    # nested evaluation or accelerated word runs past it, so no interval
    # size is promised; each transition keeps its exact interval instead.
    def _phase_profile_address_valid(self, address: int) -> bool:
        """Admit only a complete Bank 0 or external-memory cell."""

        memory = self.semantic_session.runtime.memory
        return any(
            spec.kind in (AddressClass.BANK0, AddressClass.EXTERNAL)
            and spec.base <= address
            and address + 8 <= spec.base + spec.size
            for spec in memory.regions
        )

    def _phase_profile_read(self, address: int) -> int:
        return int(self.semantic_session.runtime.memory.read64(address))

    def _phase_profile_batch_step_bound(self) -> None:
        return None


__all__ = [
    "SimulatorMachineSession",
    "SimulatorSessionRun",
    "SimulatorSharedMachine",
]
