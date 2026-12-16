# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Identity-bound native plans for the existing semantic instruction stream.

The compiler and uncommon operations remain in the reference dispatcher. Each
native entry returns at an original IR boundary, with shared memory, stack
metadata, and semantic clocks settled before Python resumes that operation.
"""
from __future__ import annotations

from collections import Counter
import os
from time import perf_counter_ns

from shared import scalar_fp
from shared.cells import MASK64
from simulator import field as field_service
from simulator import ir
from simulator import runtime as rt
from simulator import storage
from simulator.diagnostics import HostedDiagnosticsService
from simulator.memory import SparseAddressSpace, native_region_descriptors
from simulator.platform import HostedPlatform
from simulator import spinlocks
from simulator.stacks import (
    Continuation,
    DataStack,
    ReturnStack,
    StackOverflow,
    StackUnderflow,
)
from simulator.timer import HostedTimerService


# Without a host quantum, native work still returns to the same dispatcher at
# this interval. It bounds one native entry, not a guest-visible boundary: the
# engine holds the interpreter lock for an entry, so the interval is how long
# other host threads and a keyboard interrupt can be kept waiting. It is the
# span a native session's quantum already runs without returning. At 8,192
# steps the return itself was a fifth to a third of a compute-bound run.
UNQUANTIZED_NATIVE_INTERVAL_STEPS = 65536
SEMANTIC_API_VERSION = 22

_REFERENCE_FIELD_RAW_METHODS = tuple(
    (name, vars(field_service.HostedFieldALUService)[name])
    for name in (
        "load_accumulator",
        "store_accumulator",
        "set_operand_address",
        "set_result_address",
        "multiply_raw",
        "multiply_add_raw",
        "_state",
        "_cell",
        "_memory",
        "_read_operand",
        "_store_high",
        "_accumulator_value",
        "_replace_accumulator",
    )
)


def load_native_extension(*, required: bool):
    """Return the matching ``_megaforth_native`` build, or None when optional."""

    try:
        import _megaforth_native as extension
    except ImportError:
        if required:
            raise RuntimeError(
                "native semantic execution requires _megaforth_native; "
                "run python setup_simulator_accel.py build_ext --inplace"
            ) from None
        return None
    if (getattr(extension, "SEMANTIC_API_VERSION", None) != SEMANTIC_API_VERSION
            or not hasattr(extension, "scalar_fp_execute")
            or not hasattr(extension, "keccak_f1600")
            or getattr(extension, "TILE_VALUES_API_VERSION", None) != 1
            or not callable(getattr(extension, "tile_execute_values", None))
            or not callable(getattr(extension, "tile_values_supported", None))
            or getattr(extension, "TILE_GUARD_API_VERSION", None) != 1
            or getattr(extension, "STORAGE_FAULTS_API_VERSION", None) != 1
            or not callable(getattr(extension, "TileIdentityGuard", None))
            or not callable(getattr(extension, "NativeDictionary", None))):
        if required:
            raise RuntimeError(
                "native semantic execution requires a matching "
                "_megaforth_native build; run make build"
            )
        return None
    return extension


def native_service(name: str, role: str):
    """The class NAME of the simulator's native extension, for its ROLE.

    Some of the simulator's services are native code, so the simulator
    needs a matching build of its extension whichever executor runs Forth.
    Their modules load the classes here on first use, so that importing the
    simulator, as the command line's help does, needs no build.
    """

    extension = load_native_extension(required=False)
    service = None if extension is None else getattr(extension, name, None)
    if service is None:
        raise RuntimeError(
            f"the simulator's {role} requires _megaforth_native, built to "
            "match this checkout: run make simulator-accel"
        )
    return service


class NativeExecutor:
    @classmethod
    def create(cls, runtime, *, required: bool, admit_core: bool):
        extension = load_native_extension(required=required)
        if extension is None:
            return None
        return cls(runtime, extension, admit_core=admit_core)

    def __init__(self, runtime, extension, *, admit_core: bool):
        self.runtime = runtime
        self.extension = extension
        memory = runtime.memory
        sparse_regions, dense_regions = native_region_descriptors(memory)
        self.program = extension.NativeProgram(
            sparse_regions,
            memory.page_size,
            Continuation,
            dense_regions=dense_regions,
        )
        self.is_dense = self.program.is_dense()
        # Only original installed BIOS callbacks may become native primitives.
        # Later same-named host callbacks and source definitions keep their XT.
        self.primitives = {
            word.xt: (word, extension.PRIMITIVE_OPCODES[word.name])
            for word in runtime.dictionary.words
            if admit_core and isinstance(word.implementation, rt.PrimitiveDefinition)
            and word.name in extension.PRIMITIVE_OPCODES
        }
        # BIOS closures retain this service even if the public runtime
        # attribute is replaced later. Native calls must keep the same owner.
        self.scalar_float = runtime.scalar_float
        scalar_operations = {
            name.encode("ascii"): (
                (extension.OP_FPCSR_FETCH, 0, 0) if shape == "fetch" else
                (extension.OP_FPCSR_STORE, 0, 0) if shape == "store" else
                (extension.OP_SCALAR_FP, operation,
                 {"unary": 1, "binary": 2, "fma": 3}[shape])
            )
            for name, shape, operation in scalar_fp.BIOS_WORDS
        }
        self.scalar_primitives = {
            word.xt: (word, scalar_operations[word.name])
            for word in runtime.dictionary.words
            if admit_core and isinstance(word.implementation, rt.PrimitiveDefinition)
            and word.name in scalar_operations
        }
        # The original BIOS tile words, while the runtime keeps the canonical
        # tile service whose value math is this extension's own kernel. Their
        # closures look the service up on each call, so each run checks it.
        self.tile = runtime.tile
        tile_operations = {
            b"FP16-MODE": (extension.OP_TILE_MODE_SET, 4, 0),
            b"BF16-MODE": (extension.OP_TILE_MODE_SET, 5, 0),
            b"TMODE!": (extension.OP_TILE_MODE_STORE, 0, 0),
            b"TSRC0!": (extension.OP_TILE_SOURCE0_STORE, 0, 0),
            b"TSRC1!": (extension.OP_TILE_SOURCE1_STORE, 0, 0),
            b"TDST!": (extension.OP_TILE_DESTINATION_STORE, 0, 0),
            b"TADD": (extension.OP_TILE_BINARY, extension.TILE_ADD, 0),
            b"TSUB": (extension.OP_TILE_BINARY, extension.TILE_SUBTRACT, 0),
            b"TMUL": (extension.OP_TILE_BINARY, extension.TILE_MULTIPLY, 0),
        }
        self.tile_primitives = {
            word.xt: (word, tile_operations[word.name])
            for word in runtime.dictionary.words
            if admit_core and isinstance(word.implementation, rt.PrimitiveDefinition)
            and word.name in tile_operations
        }
        # The original BIOS CRC words, while the runtime keeps the CRC
        # service they were built over; the program calls that service.
        self.crc = runtime.crc
        self.program.bind_crc(self.crc)
        # The original BIOS disk words, while the runtime keeps the storage
        # services, memory and spinlock bank they were bound to; the program
        # calls those services.  A subclass of the service or the bank runs
        # its own Python, so its words stay in Python.
        op = extension
        disk_operations = {
            b"DISK@": (op.OP_DISK_VALUE, 0, op.DISK_STATUS),
            b"DISK-SECTORS": (op.OP_DISK_VALUE, 0, op.DISK_SECTORS),
            b"DISK-MEDIA-GEN": (op.OP_DISK_VALUE, 0, op.DISK_MEDIA_GENERATION),
            b"DISK-CAPS": (op.OP_DISK_VALUE, 0, op.DISK_CAPABILITIES),
            b"UNIT-DISK@": (op.OP_DISK_VALUE, op.DISK_UNIT, op.DISK_STATUS),
            b"UNIT-DISK-SECTORS": (op.OP_DISK_VALUE, op.DISK_UNIT, op.DISK_SECTORS),
            b"UNIT-DISK-MEDIA-GEN": (
                op.OP_DISK_VALUE, op.DISK_UNIT, op.DISK_MEDIA_GENERATION),
            b"UNIT-DISK-CAPS": (op.OP_DISK_VALUE, op.DISK_UNIT, op.DISK_CAPABILITIES),
            b"DISK-READ-CHECKED": (op.OP_DISK_TRANSFER, 0, 0),
            b"DISK-WRITE-CHECKED": (op.OP_DISK_TRANSFER, op.DISK_WRITE, 0),
            b"DISK-READ-GEN-CHECKED": (op.OP_DISK_TRANSFER, op.DISK_GENERATION, 0),
            b"DISK-WRITE-GEN-CHECKED": (
                op.OP_DISK_TRANSFER, op.DISK_GENERATION | op.DISK_WRITE, 0),
            b"UNIT-DISK-READ-GEN-CHECKED": (
                op.OP_DISK_TRANSFER, op.DISK_UNIT | op.DISK_GENERATION, 0),
            b"UNIT-DISK-WRITE-GEN-CHECKED": (
                op.OP_DISK_TRANSFER, op.DISK_UNIT | op.DISK_GENERATION | op.DISK_WRITE, 0),
            b"DISK-FLUSH-CHECKED": (op.OP_DISK_FLUSH, 0, 0),
            b"DISK-FLUSH-GEN-CHECKED": (op.OP_DISK_FLUSH, op.DISK_GENERATION, 0),
            b"UNIT-DISK-FLUSH-GEN-CHECKED": (
                op.OP_DISK_FLUSH, op.DISK_UNIT | op.DISK_GENERATION, 0),
        }
        self.disks = runtime.storage_units
        self.disk_locks = runtime.spinlocks
        self.disk_primitives = {}
        if (all(type(unit) is storage.HostedStorageService for unit in self.disks)
                and type(self.disk_locks) is spinlocks.HostedSpinlockBank):
            self.program.bind_storage(self.disks, memory, self.disk_locks)
            self.disk_primitives = {
                word.xt: (word, disk_operations[word.name])
                for word in runtime.dictionary.words
                if admit_core and isinstance(word.implementation, rt.PrimitiveDefinition)
                and word.name in disk_operations
            }
        crc_operations = {
            b"CRC-MODE!": extension.OP_CRC_MODE_STORE,
            b"CRC-RESET": extension.OP_CRC_RESET,
            b"CRC-INIT!": extension.OP_CRC_INIT_STORE,
            b"CRC-FEED": extension.OP_CRC_FEED,
            b"CRC-FEED-BYTE": extension.OP_CRC_FEED_BYTE,
            b"CRC@": extension.OP_CRC_FETCH,
            b"CRC-RAW-FINAL@": extension.OP_CRC_RAW_FINAL_FETCH,
            b"CRC-FINAL@": extension.OP_CRC_FINAL_FETCH,
        }
        self.crc_primitives = {
            word.xt: (word, (crc_operations[word.name], 0, 0))
            for word in runtime.dictionary.words
            if admit_core and isinstance(word.implementation, rt.PrimitiveDefinition)
            and word.name in crc_operations
        }
        self.field = runtime.field
        field_raw_operations = {
            b"FMUL-RAW": extension.OP_FIELD_MUL_RAW,
            b"FMUL-ADD-RAW": extension.OP_FIELD_MUL_ADD_RAW,
        }
        self.field_raw_primitives = {
            word.xt: (word, (field_raw_operations[word.name], 0, 0))
            for word in runtime.dictionary.words
            if admit_core and isinstance(word.implementation, rt.PrimitiveDefinition)
            and word.name in field_raw_operations
        }
        self._field_raw_planned = False
        # The original BIOS evaluator words push their own fixed body cells,
        # bound before any source runs, so a compiled call is a constant push.
        self.cell_primitives = {}
        evaluator = runtime._bios_evaluator
        if admit_core and evaluator is not None:
            for name, address in (
                (b"EVAL-STATUS", evaluator.status_address),
                (b"EVAL-LINE", evaluator.line_address),
                (b"EVAL-COLUMN", evaluator.column_address),
                (b"EVAL-DEPTH", evaluator.depth_address),
                (b"EVAL-THROW", evaluator.throw_address),
            ):
                word = runtime.dictionary.find(name)
                if (word is not None
                        and isinstance(word.implementation, rt.PrimitiveDefinition)
                        and word.body_address == address):
                    self.cell_primitives[word.xt] = (
                        word, (extension.OP_PUSH_CELL, address, 0)
                    )
        # The platform MMIO table, mailbox, spinlock bank, and topology counts
        # stay bound so native turns handle SysInfo, mailbox, spinlocks, and
        # chiplets without returning to Python.
        self.platform = memory.mmio if type(memory.mmio) is HostedPlatform else None
        self.spinlocks = (
            runtime.spinlocks
            if type(runtime.spinlocks) is spinlocks.HostedSpinlockBank
            else None
        )
        if self.platform is not None:
            self.program.bind_platform(
                self.platform.table,
                self.platform.mailbox,
                self.spinlocks,
                self.platform.topology.full_cores,
                self.platform.topology.core_count,
            )
        elif self.spinlocks is not None:
            self.program.bind_platform(None, None, self.spinlocks, 0, 0)
        # The service's identity guard is not free, so the program calls it
        # only in a run that reaches a tile word, once.
        tile = self.tile
        self.program.bind_tile_guard(lambda: tile._native_value_executor() is not None)
        self.generation = runtime.dictionary.execution_generation
        # How each kind of IR operation becomes a plan entry: the entry itself
        # where the operation carries nothing, else a function of it. Calls
        # and string literals need their word and are planned in _install.
        op = extension
        self._planned = {
            ir.Literal: lambda i: (op.OP_LITERAL, i.value, 0),
            ir.Branch: lambda i: (op.OP_BRANCH, i.target, 0),
            ir.BranchZero: lambda i: (op.OP_BRANCH_ZERO, i.target, 0),
            ir.Return: (op.OP_RETURN, 0, 0),
            ir.RPush: (op.OP_R_PUSH, 0, 0),
            ir.RPop: (op.OP_R_POP, 0, 0),
            ir.RPeek: (op.OP_R_PEEK, 0, 0),
            ir.Do: (op.OP_DO, 0, 0),
            ir.QuestionDo: lambda i: (op.OP_QUESTION_DO, i.target, 0),
            ir.Loop: lambda i: (op.OP_LOOP, i.target, 0),
            ir.PlusLoop: lambda i: (op.OP_PLUS_LOOP, i.target, 0),
            ir.Unloop: (op.OP_UNLOOP, 0, 0),
            ir.StoreValue: lambda i: (op.OP_STORE_VALUE, i.address, 0),
            ir.AbortIf: (op.OP_ABORT_IF, 0, 0),
            ir.Idle: (op.OP_IDLE, 0, 0),
            ir.RPushPair: (op.OP_R_PUSH_PAIR, 0, 0),
            ir.RPopPair: (op.OP_R_POP_PAIR, 0, 0),
            ir.RPeekPair: (op.OP_R_PEEK_PAIR, 0, 0),
        }
        # What a compiled call to a word becomes, by execution token: the
        # word, its plan entry, and the colon word that entry enters, if any.
        self.call_plans = {}
        self.plans = {}
        self.entry_costs = {}
        self.continuation_frames = {}
        # The program's entry for each DOES>, by defining word and index.
        self.does_entries = {}
        # Machine routines planned for direct calls, by execution token, and
        # the routine words by native index.
        self.routine_owner = None
        self.routine_slots = {}
        self.routine_words = []
        self.routine_count = 0
        # Machine work a native interval left for Python, if any.
        self.machine_handoff = None
        self.entries = 0
        self.semantic_steps = 0
        self.native_worker_turns = 0
        self.profile_enabled = os.environ.get("MEGAFORTH_NATIVE_PROFILE") == "1"
        self.exit_counts = Counter()
        self.native_run_ns = 0
        self.settlement_ns = 0

    def invalidate(self):
        cores = self.runtime._cores
        if cores is not None:
            cores.evict_all_native_workers()
        self.program.clear()
        self.plans.clear()
        self.call_plans.clear()
        self.entry_costs.clear()
        self.continuation_frames.clear()
        self.does_entries.clear()
        self._field_raw_planned = False
        self.unbind_routines()
        self.generation = self.runtime.dictionary.execution_generation

    def unbind_routines(self):
        if self.routine_owner is not None:
            self.program.bind_routines(None)
        self.routine_owner = None
        self.routine_slots.clear()
        self.routine_words.clear()
        self.routine_count = 0

    def _routine_index(self, word, pending):
        """Plan a direct call to a machine routine the owner admits for one."""

        owner = self.runtime._machine_owner
        if owner is None:
            return None
        slot = self.routine_slots.get(word.xt)
        if slot is not None and slot[0] is word and self.routine_owner is owner:
            return slot[2]
        native = owner.native_routine(word)
        if native is None:
            return None
        image, inputs, outputs, rules, sites = native
        if self.routine_owner is None:
            self.program.bind_routines(owner.native_entry())
            self.routine_owner = owner
        elif self.routine_owner is not owner:
            return None
        index = self.routine_count
        self.program.set_routine(index, image.native_handle, inputs, outputs, rules, sites)
        # The slot keeps the image alive while a plan can name its index.
        self.routine_slots[word.xt] = (word, image, index)
        self.routine_words.append(word)
        self.routine_count += 1
        # A site's word is bound by Python when the site is first used; one
        # already bound runs here from now on.
        routine = word.implementation.routine
        for site in range(len(sites)):
            target = owner.bound_target(routine, site)
            if target is not None:
                self.program.set_routine_target(index, site, *self._site_operation(target, pending))
        return index

    def _site_operation(self, target, pending):
        """How native code runs a callback word: OP_CALL or one inline operation."""

        op = self.extension
        operation = self._call(target, pending)
        if operation[0] == op.OP_CALL or (
                operation[0] not in (op.OP_STOP, op.OP_CALL_ROUTINE, op.OP_EXECUTE,
                                     op.OP_I, op.OP_J, op.OP_RP_FETCH)):
            return operation
        return op.OP_STOP, 0, 0

    def routine_target_bound(self, routine, site, target):
        """Run a callback site's newly bound word natively from now on."""

        word = routine.word
        if (word is None or self.generation != self.runtime.dictionary.execution_generation
                or self.routine_owner is not self.runtime._machine_owner):
            return
        slot = self.routine_slots.get(word.xt)
        if slot is None or slot[0] is not word:
            return
        pending = []
        self.program.set_routine_target(slot[2], site, *self._site_operation(target, pending))
        self._install(pending)

    def stats(self):
        result = {"entries": self.entries, "semantic_steps": self.semantic_steps,
                  "plans": len(self.plans),
                  "native_worker_turns": self.native_worker_turns}
        parallel_stats = getattr(self.program, "parallel_stats", None)
        if parallel_stats is not None:
            result["parallel"] = parallel_stats()
        if self.profile_enabled:
            result["profile"] = {
                "exits": dict(self.exit_counts),
                "native_run_ns": self.native_run_ns,
                "settlement_ns": self.settlement_ns,
            }
        return result

    def snapshot_stack(self, stack):
        """Read a complete canonical stack without Python per-cell dispatch."""

        if (
            type(self.runtime.memory) is not SparseAddressSpace
            or type(stack) not in (DataStack, ReturnStack)
            or stack._memory is not self.runtime.memory
        ):
            return None
        return self.program.snapshot_stack(
            (stack._floor, stack._empty_pointer, stack._pointer),
            stack._continuations if type(stack) is ReturnStack else None,
        )

    def _profile_exit(self, xt, ip, steps, allowance, *, skipped=False):
        if steps == allowance:
            reason = "allowance"
        else:
            word = self.runtime._resolve_dispatch_word(xt)
            operations = word.implementation.operations
            if ip >= len(operations):
                reason = "end_of_plan"
            else:
                instruction = operations[ip]
                reason = type(instruction).__name__
                if isinstance(instruction, ir.Call):
                    target = self.runtime.dictionary.live_word(instruction.xt)
                    if target is not None:
                        reason += ":" + target.name.decode("ascii", errors="replace")
        prefix = "skipped:" if skipped else "progress:" if steps else "empty:"
        self.exit_counts[prefix + reason] += 1

    def _tile_state(self):
        """The tile registers a native run may use, or None to leave tiles to Python.

        The tile words run natively only through the service whose value
        math is this extension's kernel, so results match the reference.
        The program confirms the service's identity guard before the first
        tile word it runs.
        """

        tile = self.tile
        if (
            not self.tile_primitives
            or self.runtime.tile is not tile
            or tile._native_values is not self.extension.tile_execute_values
        ):
            return None
        registers = tile._registers._state(tile._core_id)
        return (tile._mode, registers.operand_address, tile._source1,
                registers.result_address)

    def _settle_tile(self, state):
        """Publish a native run's tile registers and completed operations."""

        mode, source0, source1, destination, operations = state
        tile = self.tile
        tile._mode = mode
        tile._source1 = source1
        registers = tile._registers._state(tile._core_id)
        registers.operand_address = source0
        registers.result_address = destination
        if operations:
            account = tile._account_operation
            diagnostics = self.runtime.diagnostics
            if getattr(account, "__self__", None) is diagnostics and (
                getattr(account, "__func__", None)
                is HostedDiagnosticsService.account_tile_operation
            ):
                diagnostics.account_tile_operations(operations)
            elif account is not None:
                for _ in range(operations):
                    account()

    def _field_raw_state(self, tile):
        """Core state for native FMUL-RAW/FMUL-ADD-RAW, or None to use Python."""

        field = self.field
        runtime = self.runtime
        if (
            not self._field_raw_planned
            or not self.field_raw_primitives
            or runtime.field is not field
            or type(field) is not field_service.HostedFieldALUService
            or vars(field) != {"_states": field._states}
            or type(runtime).guest_identity is not rt.MegaForthRuntime.guest_identity
            or "guest_identity" in runtime.__dict__
            or any(
                vars(field_service.HostedFieldALUService).get(name) is not original
                for name, original in _REFERENCE_FIELD_RAW_METHODS
            )
        ):
            return None
        core_id = runtime.active_core
        if not (0 <= core_id < field.core_count):
            return None
        if tile is not None and (
            self.tile._registers is not field or self.tile._core_id != core_id
        ):
            return None
        return field._states[core_id]

    def _settle_field_raw(self, state, tile_settled):
        """Publish raw Field-ALU register updates from a native run."""

        settled = self.program.take_field_raw()
        if settled is None:
            return
        (acc0, acc1, acc2, acc3, hi0, hi1, hi2, hi3,
         operand_address, result_address) = settled
        state.accumulator[:] = [acc0, acc1, acc2, acc3]
        state.previous_low = (
            acc0 | (acc1 << 64) | (acc2 << 128) | (acc3 << 192)
        )
        state.previous_high = (
            hi0 | (hi1 << 64) | (hi2 << 128) | (hi3 << 192)
        )
        if not tile_settled:
            state.operand_address = operand_address
            state.result_address = result_address

    def _admitted_context(self, context, meter):
        runtime = self.runtime
        callback = meter._on_tick
        return (
            type(runtime.memory) is SparseAddressSpace
            and type(runtime.diagnostics) is HostedDiagnosticsService
            and type(runtime.timer) is HostedTimerService
            and type(context.data) is DataStack
            and type(context.returns) is ReturnStack
            and not context.data._reserve_active
            and not context.returns._reserve_active
            and context.data._memory is runtime.memory
            and context.returns._memory is runtime.memory
            and type(meter) is rt._StepMeter
            and "tick" not in meter.__dict__
            and getattr(callback, "__self__", None) is runtime
            and getattr(callback, "__func__", None)
            is rt.MegaForthRuntime._account_semantic_step
        )

    def _call(self, target, pending):
        """The plan entry for a compiled call to ``target``.

        The entry depends only on the word and on what invalidate() clears,
        so it is worked out once for each word. A colon word the entry enters
        goes on ``pending`` until it has a plan.
        """

        known = self.call_plans.get(target.xt)
        if known is None or known[0] is not target:
            op = self.extension
            if isinstance(target.implementation, rt.RoutineDefinition):
                # A routine's entry allocates its index and binds its callback
                # sites as it is planned, so it is not kept here.
                index = self._routine_index(target, pending)
                if index is not None:
                    return op.OP_CALL_ROUTINE, index, 0
                return op.OP_STOP, 0, 0
            entry, entered = self._plan_call(target)
            known = (target, entry, entered)
            self.call_plans[target.xt] = known
        entered = known[2]
        if entered is not None and entered.xt not in self.plans:
            pending.append(entered)
        return known[1]

    def _plan_call(self, target):
        """A call's plan entry, and the colon word the entry enters, if any."""

        op = self.extension
        implementation = target.implementation
        if isinstance(implementation, rt.ConstantDefinition):
            return (op.OP_PUSH_CELL, implementation.value, 0), None
        if isinstance(implementation, rt.ValueDefinition):
            return (op.OP_FETCH_VALUE, target.body_address, 0), None
        if isinstance(implementation, rt.CreatedDefinition):
            action = implementation.action
            if action is None:
                return (op.OP_PUSH_CELL, target.body_address, 0), None
            # A DOES> child pushes its body and continues in its defining
            # word, which is planned like any colon word it calls.
            source = self.runtime.dictionary.live_word(action.source_xt)
            if source is not None and isinstance(source.implementation, rt.ColonDefinition):
                key = (action.source_xt, action.entry_ip)
                entry = self.does_entries.get(key)
                if entry is None:
                    entry = self.program.does_entry(action.source_xt, action.entry_ip)
                    self.does_entries[key] = entry
                return (op.OP_DOES, target.body_address, entry), source
        if isinstance(implementation, rt.PrimitiveDefinition):
            admitted = self.primitives.get(target.xt)
            if admitted is not None and admitted[0] is target:
                return (admitted[1], 0, 0), None
            scalar = self.scalar_primitives.get(target.xt)
            if scalar is not None and scalar[0] is target:
                return scalar[1], None
            tile = self.tile_primitives.get(target.xt)
            if tile is not None and tile[0] is target:
                return tile[1], None
            crc = self.crc_primitives.get(target.xt)
            if crc is not None and crc[0] is target:
                return crc[1], None
            disk = self.disk_primitives.get(target.xt)
            if disk is not None and disk[0] is target:
                return disk[1], None
            field_raw = self.field_raw_primitives.get(target.xt)
            if field_raw is not None and field_raw[0] is target:
                self._field_raw_planned = True
                return field_raw[1], None
            cell = self.cell_primitives.get(target.xt)
            if cell is not None and cell[0] is target:
                return cell[1], None
        if isinstance(implementation, rt.ColonDefinition):
            if target.xt not in self.runtime._colon_accelerators:
                return (op.OP_CALL, target.xt, 0), target
        return (op.OP_STOP, 0, 0), None

    def _prepare(self, initial):
        if self.generation != self.runtime.dictionary.execution_generation:
            self.invalidate()
        if initial.xt in self.plans:
            return
        self._install([initial])

    def _install(self, pending):
        """Plan these colon words and every colon word they reach."""

        runtime = self.runtime
        op = self.extension
        planned = self._planned
        live_word = runtime.dictionary.live_word
        stop = (op.OP_STOP, 0, 0)
        while pending:
            word = pending.pop()
            if word.xt in self.plans:
                continue
            if runtime.dictionary.live_word(word.xt) is not word:
                continue
            if not isinstance(word.implementation, rt.ColonDefinition):
                continue
            # Mark before following recursive calls. Plans keep exact original
            # instruction indices; unsupported operations remain explicit stops.
            self.plans[word.xt] = word
            operations = []
            append = operations.append
            for instruction in word.implementation.operations:
                kind = type(instruction)
                entry = planned.get(kind)
                if entry is not None:
                    append(entry if type(entry) is tuple else entry(instruction))
                elif kind is ir.Call:
                    target = live_word(instruction.xt)
                    if (
                        target is None
                        or (
                            isinstance(target.implementation, rt.ColonDefinition)
                            and target.implementation.is_kernel
                            and not word.implementation.is_kernel
                        )
                    ):
                        append(stop)
                    else:
                        append(self._call(target, pending))
                elif kind is ir.CallSelf:
                    append(self._call(word, pending))
                elif kind is ir.PushStringLiteral:
                    append((op.OP_STRING_LITERAL,
                            word.body_address + instruction.offset,
                            instruction.length))
                else:
                    append(stop)
            # A word with an execution overlay is planned too, for Python to
            # enter after the overlay declines; calls to it stay stops.
            self.program.install(
                word.xt, operations, word.xt in runtime._colon_accelerators
            )
            # Zero marks a Python-owned operation. Other entries match the
            # native cost(): an IR operation costs one tick, while a compiled
            # primitive/constant call also includes its execution tick.
            self.entry_costs[word.xt] = bytes(
                0 if operation[0] == op.OP_STOP else
                1 if op.OP_LITERAL <= operation[0] <= op.OP_IDLE else 2
                for operation in operations
            )

    def can_start_core(self, word, context, meter):
        if not self._admitted_context(context, meter):
            return False
        if not isinstance(word.implementation, rt.ColonDefinition):
            return False
        if word.xt in self.runtime._colon_accelerators:
            return False
        if context.returns._continuation_cookie > (1 << 64) - 1 - 2 * UNQUANTIZED_NATIVE_INTERVAL_STEPS:
            return False
        self._prepare(word)
        costs = self.entry_costs.get(word.xt)
        return bool(costs) and costs[0] != 0

    def start_core(self, core, word, context, meter, root_id):
        if not self.can_start_core(word, context, meter):
            return False
        data = context.data
        returns = context.returns
        if self.program.init_core(
            core,
            word.xt,
            (data._floor, data._empty_pointer, data._pointer),
            (returns._floor, returns._empty_pointer, returns._pointer,
             returns._continuation_cookie),
            root_id,
            self.scalar_float.fpcsr,
        ):
            return True
        # On sparse memory, a worker's first launch may find its return stack's
        # top page unallocated. Allocate it through the canonical push and adopt.
        try:
            returns.push_continuation(word.xt, 0, root=True, dispatch_id=root_id)
        except (StackOverflow, StackUnderflow):
            return False
        if self.program.adopt_core(
            core,
            word.xt,
            0,
            (data._floor, data._empty_pointer, data._pointer),
            (returns._floor, returns._empty_pointer, returns._pointer,
             returns._continuation_cookie),
            returns._continuations,
            root_id,
            self.scalar_float.fpcsr,
        ):
            return True
        returns.pop_continuation()
        return False

    def adopt_core(self, core, suspended):
        cursor = suspended.cursor
        if type(cursor) is not rt._DispatchCursor:
            return False
        context = suspended.context
        meter = suspended.meter
        if not self._admitted_context(context, meter):
            return False
        if context.returns._continuation_cookie > (1 << 64) - 1 - 2 * UNQUANTIZED_NATIVE_INTERVAL_STEPS:
            return False
        try:
            word = self.runtime._resolve_dispatch_word(cursor.xt)
        except KeyError:
            return False
        if not isinstance(word.implementation, rt.ColonDefinition):
            return False
        if word.xt in self.runtime._colon_accelerators:
            return False
        if not (0 <= cursor.ip < len(word.implementation.operations)):
            return False
        self._prepare(word)
        costs = self.entry_costs.get(word.xt)
        if costs is None or cursor.ip >= len(costs) or costs[cursor.ip] == 0:
            return False
        data = context.data
        returns = context.returns
        return bool(
            self.program.adopt_core(
                core,
                word.xt,
                cursor.ip,
                (data._floor, data._empty_pointer, data._pointer),
                (returns._floor, returns._empty_pointer, returns._pointer,
                 returns._continuation_cookie),
                returns._continuations,
                suspended.root_id,
                self.scalar_float.fpcsr,
            )
        )

    def run_core_turn(self, core, meter, budget, *, allow_idle=True):
        runtime = self.runtime
        tile = self._tile_state()
        crc = bool(self.crc_primitives) and runtime.crc is self.crc
        disks = self.disks
        disk = (
            bool(self.disk_primitives)
            and runtime.storage_units is disks
            and runtime.storage is disks[0]
            and runtime.spinlocks is self.disk_locks
        )
        field_raw_state = self._field_raw_state(tile)
        if field_raw_state is not None:
            prev_lo = field_raw_state.previous_low
            prev_hi = field_raw_state.previous_high
            self.program.set_field_raw(
                (prev_lo & MASK64, (prev_lo >> 64) & MASK64,
                 (prev_lo >> 128) & MASK64, (prev_lo >> 192) & MASK64),
                (prev_hi & MASK64, (prev_hi >> 64) & MASK64,
                 (prev_hi >> 128) & MASK64, (prev_hi >> 192) & MASK64),
            )
        use_spinlocks = (
            self.spinlocks is not None and runtime.spinlocks is self.spinlocks
        )
        platform_mmio = (
            self.platform is not None and runtime.memory.mmio is self.platform
        )
        stop, steps, fpcsr, tile_result = self.program.run_core_turn(
            core,
            budget,
            allow_idle,
            tile,
            crc,
            disk,
            field_raw_state is not None,
            use_spinlocks,
            platform_mmio,
        )
        self.scalar_float._fpcsr = fpcsr
        if tile is not None:
            self._settle_tile(tile_result)
        if field_raw_state is not None:
            self._settle_field_raw(field_raw_state, tile is not None)
        if steps:
            meter.steps += steps
            runtime.diagnostics.account_work_many(steps)
            runtime.timer.advance_by(steps)
            self.entries += 1
            self.semantic_steps += steps
            self.native_worker_turns += 1
        return stop, steps

    def evict_core(self, core, context):
        (xt, ip, data_pointer, data_min, return_pointer, return_min,
         cookie, pointer_captures, conts) = self.program.evict_core(core)
        data = context.data
        returns = context.returns
        data._pointer = data_pointer
        data.note_min_pointer(data_min)
        returns._pointer = return_pointer
        returns.note_min_pointer(return_min)
        returns._continuation_cookie = cookie
        if pointer_captures:
            returns._pointer_capture_generation += pointer_captures
        returns._continuations.clear()
        for slot_addr, caller_xt, return_ip, raw, is_root, disp_id in conts:
            if is_root:
                continuation = Continuation(
                    caller_xt, return_ip, root=True, dispatch_id=disp_id
                )
            else:
                key = (caller_xt, return_ip)
                continuation = self.continuation_frames.get(key)
                if continuation is None:
                    continuation = Continuation(caller_xt, return_ip)
                    self.continuation_frames[key] = continuation
            returns._continuations[slot_addr] = (continuation, raw)
        return xt, ip

    def finish_core(self, core, context):
        (data_pointer, data_min, return_pointer, return_min,
         cookie, pointer_captures) = self.program.finish_core(core)
        data = context.data
        returns = context.returns
        data._pointer = data_pointer
        data.note_min_pointer(data_min)
        returns._pointer = return_pointer
        returns.note_min_pointer(return_min)
        returns._continuation_cookie = cookie
        if pointer_captures:
            returns._pointer_capture_generation += pointer_captures
        returns._continuations.clear()

    def release_core(self, core):
        self.program.release_core(core)

    def core_call_chain(self, core):
        return self.program.core_call_chain(core)

    def core_peaks(self, core):
        return self.program.core_peaks(core)

    def speculate_round(self, tasks, lanes):
        self.program.speculate_round(tasks, lanes)

    def commit_speculated_lane(self, lane_idx):
        return self.program.commit_speculated_lane(lane_idx)

    def mark_spec_opaque(self):
        self.program.mark_spec_opaque()

    def parallel_stats(self):
        return self.program.parallel_stats()

    def run(self, current, ip, context, meter, quantum_limit, machine_allowance=0):
        self.machine_handoff = None
        if not self._admitted_context(context, meter):
            return None
        # This is an internal return to the same dispatcher, never a guest
        # watchdog or a new host-service/IDL boundary. A host quantum already
        # bounds the interval, so native work may run up to that boundary.
        allowance = (
            UNQUANTIZED_NATIVE_INTERVAL_STEPS if quantum_limit is None
            else quantum_limit - meter.steps
        )
        if meter.budget is not None:
            allowance = min(allowance, meter.budget - meter.steps)
        if allowance <= 0:
            return None
        if context.returns._continuation_cookie > (1 << 64) - 1 - 2 * allowance:
            return None
        self._prepare(current)
        # Decline known stops and operations that cannot fit this allowance
        # before marshalling state. Python retains the exact partial-budget
        # effects and the existing outer-IR quantum boundary.
        costs = self.entry_costs.get(current.xt)
        if costs is not None and 0 <= ip < len(costs):
            required = costs[ip]
            if required == 0 or required > allowance:
                if self.profile_enabled:
                    self._profile_exit(current.xt, ip, 0, allowance, skipped=True)
                return None
        data = context.data
        returns = context.returns
        tile = self._tile_state()
        # The CRC words run natively while the runtime keeps the service the
        # program was bound to.
        runtime = self.runtime
        crc = bool(self.crc_primitives) and runtime.crc is self.crc
        # So do the disk words while it keeps the storage services, memory
        # and spinlock bank the program was bound to.
        disks = self.disks
        disk = (bool(self.disk_primitives) and runtime.storage_units is disks
                and runtime.storage is disks[0] and runtime.spinlocks is self.disk_locks)
        field_raw_state = self._field_raw_state(tile)
        if field_raw_state is not None:
            prev_lo = field_raw_state.previous_low
            prev_hi = field_raw_state.previous_high
            self.program.set_field_raw(
                (prev_lo & MASK64, (prev_lo >> 64) & MASK64,
                 (prev_lo >> 128) & MASK64, (prev_lo >> 192) & MASK64),
                (prev_hi & MASK64, (prev_hi >> 64) & MASK64,
                 (prev_hi >> 128) & MASK64, (prev_hi >> 192) & MASK64),
            )
        use_spinlocks = (
            self.spinlocks is not None and runtime.spinlocks is self.spinlocks
        )
        platform_mmio = (
            self.platform is not None and runtime.memory.mmio is self.platform
        )
        started = perf_counter_ns() if self.profile_enabled else 0
        result = self.program.run(
            current.xt, ip,
            (data._floor, data._empty_pointer, data._pointer),
            (returns._floor, returns._empty_pointer, returns._pointer,
             returns._continuation_cookie),
            returns._continuations,
            allowance,
            self.scalar_float.fpcsr,
            machine_allowance,
            tile,
            crc,
            disk,
            field_raw_state is not None,
            use_spinlocks,
            platform_mmio,
        )
        (xt, resumed_ip, steps, data_pointer, return_pointer, cookie,
         updates, pointer_captures, fpcsr, machine, tile_result,
         data_min, return_min) = result
        # Publish the completed prefix before clocks, profiling, fallback or
        # any host observer can see the native interval's boundary.
        self.scalar_float._fpcsr = fpcsr
        if tile is not None:
            self._settle_tile(tile_result)
        if field_raw_state is not None:
            self._settle_field_raw(field_raw_state, tile is not None)
        if use_spinlocks:
            last_stop = getattr(self.program, "last_stop_reason", None)
            if last_stop is not None and last_stop() == self.extension.TURN_SPIN:
                runtime._turn_end_requested = True
        if self.profile_enabled:
            self.native_run_ns += perf_counter_ns() - started
            self._profile_exit(xt, resumed_ip, steps, allowance)
            started = perf_counter_ns()
        if not steps:
            return None
        # Native writes include popped slots. Their metadata must survive too:
        # a later RP! may restore a previously captured frontier.
        for slot, caller_xt, return_ip, raw in updates:
            if caller_xt == 0:
                returns._continuations.pop(slot, None)
            else:
                # Ordinary continuation values are immutable and determined
                # by their original call site. The per-slot raw cookie still
                # changes on every call and remains the authority for RP!.
                key = (caller_xt, return_ip)
                continuation = self.continuation_frames.get(key)
                if continuation is None:
                    continuation = Continuation(caller_xt, return_ip)
                    self.continuation_frames[key] = continuation
                returns._continuations[slot] = (
                    continuation, raw
                )
        data._pointer = data_pointer
        data.note_min_pointer(data_min)
        returns._pointer = return_pointer
        returns.note_min_pointer(return_min)
        returns._continuation_cookie = cookie
        if pointer_captures:
            returns._pointer_capture_generation += pointer_captures
        meter.steps += steps
        self.runtime.diagnostics.account_work_many(steps)
        self.runtime.timer.advance_by(steps)
        if machine is not None:
            instructions, calls, callbacks, handoff, frames, callback = machine
            self.routine_owner.account_native(meter, instructions, calls, callbacks)
            if handoff or frames:
                # Entries this interval began and did not finish, oldest first.
                words = self.routine_words
                self.machine_handoff = (handoff, [
                    (words[routine], caller_xt, caller_ip, frontier, in_callback,
                     words[site_routine], site, slot, raw, depth)
                    for (routine, caller_xt, caller_ip, frontier, in_callback,
                         site_routine, site, slot, raw, depth) in frames
                ], callback)
        self.entries += 1
        self.semantic_steps += steps
        if self.profile_enabled:
            self.settlement_ns += perf_counter_ns() - started
        return self.runtime._resolve_dispatch_word(xt), resumed_ip
